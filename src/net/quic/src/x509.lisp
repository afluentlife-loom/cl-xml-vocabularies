;;;; quic/src/x509.lisp — the X.509 a TLS 1.3 server in the womb needs: a
;;;; certificate's public key read from its DER, and a self-signed P-256
;;;; certificate written (a client that pins it, or accepts any, as the
;;;; Mac's Network.framework can be told to). Not a certificate validator.
;;;;
;;;; DER is X.690's: each value its tag, its length (short, or long in as
;;;; few octets as it needs), its contents.

(in-package #:cl-selvedge-quic)

;;; ── Reading ─────────────────────────────────────────────────────────

(defun der-read (octets &optional (start 0))
  "The value at START: (values TAG CONTENTS-START CONTENTS-END)."
  (let* ((tag (aref octets start))
         (first (aref octets (1+ start))))
    (if (< first 128)
        (values tag (+ start 2) (+ start 2 first))
        (let* ((n (- first 128))
               (length (octets-integer octets :start (+ start 2) :end (+ start 2 n))))
          (values tag (+ start 2 n) (+ start 2 n length))))))

(defun der-children (octets start end)
  "The values from START to END, each (TAG CONTENTS-START CONTENTS-END)."
  (loop while (< start end)
        collect (multiple-value-bind (tag cs ce) (der-read octets start)
                  (setf start ce)
                  (list tag cs ce))))

(defun certificate-public-key (der)
  "The subject public key of the certificate DER: (values KIND KEY), KIND
:rsa with KEY (N . E), or :ec with KEY the point's octets."
  (multiple-value-bind (tag cs ce) (der-read der)
    (declare (ignore tag))
    (destructuring-bind (tbs &rest rest) (der-children der cs ce)
      (declare (ignore rest))
      (let* ((fields (der-children der (second tbs) (third tbs)))
             ;; a version [0] first, then serial, signature, issuer,
             ;; validity, subject, subjectPublicKeyInfo
             (fields (if (= (first (first fields)) #xa0) (rest fields) fields))
             (spki (sixth fields)))
        (destructuring-bind (algorithm key) (der-children der (second spki) (third spki))
          (let* ((oid (first (der-children der (second algorithm) (third algorithm))))
                 (oid-octets (subseq der (second oid) (third oid)))
                 ;; a BIT STRING: its first octet, the unused bits, is 0
                 (bits (subseq der (1+ (second key)) (third key))))
            (cond ((equalp oid-octets (hex-octets "2a864886f70d010101")) ; rsaEncryption
                   (destructuring-bind (n e) (multiple-value-bind (tag cs ce) (der-read bits)
                                               (declare (ignore tag))
                                               (der-children bits cs ce))
                     (values :rsa (cons (octets-integer bits :start (second n) :end (third n))
                                        (octets-integer bits :start (second e) :end (third e))))))
                  ((equalp oid-octets (hex-octets "2a8648ce3d0201")) ; id-ecPublicKey
                   (values :ec bits))
                  (t (values :unknown oid-octets)))))))))

(defun certificate-parts (der)
  "The certificate DER's to-be-signed part, whole (what its signature
signs), and its signature's octets."
  (multiple-value-bind (tag cs ce) (der-read der)
    (declare (ignore tag))
    (multiple-value-bind (tbs-tag tbs-cs tbs-ce) (der-read der cs)
      (declare (ignore tbs-tag tbs-cs))
      (let ((signature (third (der-children der cs ce))))
        ;; a BIT STRING: its first octet, the unused bits, is 0
        (values (subseq der cs tbs-ce) (subseq der (1+ (second signature)) (third signature)))))))

(defun base64-octets (text)
  "The octets the base64 TEXT encodes, white space ignored (RFC 4648's
alphabet, = padding)."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (bits 0) (count 0)
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for c across text
          for value = (position c alphabet)
          when value
            do (setf bits (logior (ash bits 6) value))
               (incf count 6)
               (when (>= count 8)
                 (decf count 8)
                 (vector-push-extend (ldb (byte 8 count) bits) out)
                 (setf bits (ldb (byte count 0) bits))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun pem-blocks (text)
  "Each block of the PEM TEXT (RFC 7468) as (LABEL . OCTETS), in order:
\"CERTIFICATE\", \"EC PRIVATE KEY\", \"PRIVATE KEY\" and the rest."
  (let ((blocks '()) (start 0))
    (loop
      (let ((begin (search "-----BEGIN " text :start2 start)))
        (unless begin (return))
        (let* ((label-end (search "-----" text :start2 (+ begin 11)))
               (label (subseq text (+ begin 11) label-end))
               (end-marker (format nil "-----END ~a-----" label))
               (end (search end-marker text :start2 label-end)))
          (unless end (error "A PEM block ~a without its end." label))
          (push (cons label (base64-octets (subseq text (+ label-end 5) end))) blocks)
          (setf start (+ end (length end-marker))))))
    (nreverse blocks)))

(defun read-certificate-chain (path)
  "The certificates in the PEM file PATH, each its DER, in the file's order:
the server's first, then what signs it (as `tailscale cert` and OpenSSL
write a chain)."
  (let ((chain (loop for (label . octets) in (pem-blocks (uiop:read-file-string path))
                     when (string= label "CERTIFICATE") collect octets)))
    (unless chain (error "No certificate in ~a." path))
    chain))

(defun read-p256-private-key (path)
  "The P-256 private key in the PEM file PATH, as its 32-octet scalar: an
\"EC PRIVATE KEY\" (SEC 1's ECPrivateKey, RFC 5915), or a \"PRIVATE KEY\"
(PKCS #8, RFC 5208) holding one."
  (labels ((ec-private-key (der)
             ;; SEQUENCE { INTEGER 1, OCTET STRING privateKey, ... }
             (multiple-value-bind (tag cs ce) (der-read der)
               (declare (ignore tag))
               (destructuring-bind (version key &rest rest) (der-children der cs ce)
                 (declare (ignore version rest))
                 (let ((scalar (subseq der (second key) (third key))))
                   (unless (= (length scalar) 32) (error "~a is not a P-256 key." path))
                   scalar))))
           (pkcs8 (der)
             ;; SEQUENCE { INTEGER 0, AlgorithmIdentifier, OCTET STRING ECPrivateKey }
             (multiple-value-bind (tag cs ce) (der-read der)
               (declare (ignore tag))
               (let ((inner (third (der-children der cs ce))))
                 (ec-private-key (subseq der (second inner) (third inner)))))))
    (loop for (label . octets) in (pem-blocks (uiop:read-file-string path))
          when (string= label "EC PRIVATE KEY") return (ec-private-key octets)
          when (string= label "PRIVATE KEY") return (pkcs8 octets)
          finally (error "No private key in ~a." path))))

;;; ── Writing ─────────────────────────────────────────────────────────

(defun der (tag &rest contents)
  (let ((body (apply #'octets contents)))
    (octets (make-octets 1 tag) (der-length (length body)) body)))

(defun der-oid (hex) (der #x06 (hex-octets hex)))
(defun der-utf8 (string) (der #x0c (sb-ext:string-to-octets string :external-format :utf-8)))
(defun der-utc-time (universal-time)
  (multiple-value-bind (s m h day month year) (decode-universal-time universal-time 0)
    (der #x17 (map '(vector (unsigned-byte 8)) #'char-code
                   (format nil "~2,'0d~2,'0d~2,'0d~2,'0d~2,'0d~2,'0dZ" (mod year 100) month day h m s)))))

(defparameter +ecdsa-with-sha256+ "2a8648ce3d040302" "1.2.840.10045.4.3.2.")

(defun self-signed-certificate (private-key &key (common-name "selvedge") (dns-name "localhost")
                                                 (days 365) (serial (octets-integer (random-octets 8))))
  "A self-signed X.509 v3 certificate for the P-256 PRIVATE-KEY, its
subject and issuer COMMON-NAME, valid from now for DAYS, naming DNS-NAME as
its subject's alternative name; signed with ECDSA and SHA-256. Its DER."
  (let* ((name (der #x30 (der #x31 (der #x30 (der-oid "550403") (der-utf8 common-name)))))
         (algorithm (der #x30 (der-oid +ecdsa-with-sha256+)))
         (now (get-universal-time))
         (tbs (der #x30
                   (der #xa0 (der-integer 2))
                   (der-integer serial)
                   algorithm
                   name
                   (der #x30 (der-utc-time (- now 3600)) (der-utc-time (+ now (* days 86400))))
                   name
                   (der #x30
                        (der #x30 (der-oid "2a8648ce3d0201") (der-oid "2a8648ce3d030107"))
                        (der #x03 (make-octets 1) (ecdsa-p256-public-key private-key)))
                   (der #xa3 (der #x30 (der #x30 (der-oid "551d11") ; subjectAltName
                                            (der #x04 (der #x30 (der #x82 (map '(vector (unsigned-byte 8)) #'char-code dns-name))))))))))
    (der #x30 tbs algorithm (der #x03 (make-octets 1) (ecdsa-p256-sign private-key tbs)))))
