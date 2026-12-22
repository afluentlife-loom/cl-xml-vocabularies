;;;; quic/src/pki.lisp — a client's trust in a server (RFC 5280): its
;;;; certificates read whole, with a strict DER reader since they come from
;;;; whoever answers; each signature checked (RSA as RFC 8017 says, ECDSA on
;;;; P-256 and P-384 as RFC 5758 names them); a path built from the server's
;;;; certificate through what it sent to a trust anchor and validated as
;;;; RFC 5280 §6.1 does; and the server's name matched as RFC 9525 §6.3 says.
;;;; The anchors come from a PEM bundle, the system's on macOS and Linux
;;;; alike, so the trust is the same wherever this runs.

(in-package #:cl-selvedge-quic)

(define-condition pki-error (error)
  ((alert :initarg :alert :reader pki-error-alert)
   (reason :initarg :reason :reader pki-error-reason))
  (:report (lambda (condition stream)
             (format stream "certificate ~a: ~a" (pki-error-alert condition) (pki-error-reason condition))))
  (:documentation "A server's certificates not trusted. ALERT is the TLS
alert it earns (RFC 8446 §6.2): bad_certificate, unsupported_certificate,
certificate_expired, unknown_ca."))

(defun pki-fail (alert control &rest arguments)
  (error 'pki-error :alert alert :reason (apply #'format nil control arguments)))

(defun der-node (octets start end)
  "The DER value at START, within END: (values TAG CONTENTS-START
CONTENTS-END). DER as X.690 clause 10.1 has it: a definite length, in as few octets as
it needs; a value running past END, an indefinite length, a long form for
a short length or with a leading zero octet, a tag of more than one
octet: a bad_certificate."
  (flet ((bad (why) (pki-fail "bad_certificate" "DER at ~d: ~a" start why)))
    (when (> (+ start 2) end) (bad "a value runs past its end"))
    (let ((tag (aref octets start))
          (first (aref octets (1+ start))))
      (when (= (logand tag #x1f) #x1f) (bad "a tag of more than one octet"))
      (if (< first 128)
          (let ((ce (+ start 2 first)))
            (when (> ce end) (bad "a value runs past its end"))
            (values tag (+ start 2) ce))
          (let ((n (- first 128)))
            (when (or (zerop n) (> n 4)) (bad "an indefinite or over-long length"))
            (when (> (+ start 2 n) end) (bad "a length runs past its end"))
            (when (zerop (aref octets (+ start 2))) (bad "a length with a leading zero octet"))
            (let* ((length (octets-integer octets :start (+ start 2) :end (+ start 2 n)))
                   (cs (+ start 2 n)))
              (when (< length 128) (bad "a long form for a short length"))
              (when (> (+ cs length) end) (bad "a value runs past its end"))
              (values tag cs (+ cs length))))))))

(defun der-nodes (octets start end)
  "The DER values filling START to END exactly, each (TAG CS CE)."
  (loop while (< start end)
        collect (multiple-value-bind (tag cs ce) (der-node octets start end)
                  (setf start ce)
                  (list tag cs ce))))

(defun der-time (octets tag cs ce)
  "RFC 5280 §4.1.2.5: a UTCTime (YYMMDDHHMMSSZ, YY under 50 the 2000s) or
GeneralizedTime (YYYYMMDDHHMMSSZ), always in UTC with seconds, as a
universal time."
  (let ((text (map 'string #'code-char (subseq octets cs ce))))
    (multiple-value-bind (year rest)
        (cond ((and (= tag #x17) (= (length text) 13))
               (let ((yy (parse-integer text :end 2)))
                 (values (if (< yy 50) (+ 2000 yy) (+ 1900 yy)) (subseq text 2))))
              ((and (= tag #x18) (= (length text) 15))
               (values (parse-integer text :end 4) (subseq text 4)))
              (t (pki-fail "bad_certificate" "a time ~s not as RFC 5280 §4.1.2.5 allows" text)))
      (unless (and (char= (char rest 10) #\Z) (every #'digit-char-p (subseq rest 0 10)))
        (pki-fail "bad_certificate" "a time ~s not as RFC 5280 §4.1.2.5 allows" text))
      (flet ((field (i) (parse-integer rest :start i :end (+ i 2))))
        (encode-universal-time (field 8) (field 6) (field 4) (field 2) (field 0) year 0)))))

(defstruct (certificate (:conc-name cert-))
  "One certificate read whole (RFC 5280 §4.1): its DER, the to-be-signed
part its signature signs, the signature's algorithm (with its parameters'
DER) and value; the issuer's and subject's names as their DER (compared
whole, as RFC 5280 §7.1 lets a binary comparison stand); the validity as
universal times; the subject's key, :RSA (N . E) or :EC (CURVE . POINT);
and what the extensions say: CA and PATH-LENGTH (basicConstraints),
KEY-USAGE (the bits, as an integer, bit 0 digitalSignature), EXT-KEY-USAGE
(the purposes' OIDs as hex), DNS-NAMES and IP-ADDRESSES
(subjectAltName), NAME-CONSTRAINTS (whether there are any), and the
critical extensions this code does not know."
  der tbs signature-algorithm signature-parameters signature
  issuer subject not-before not-after
  key-type key
  (ca nil) (path-length nil) (key-usage nil) (ext-key-usage nil)
  (dns-names '()) (ip-addresses '()) (name-constraints nil) (unknown-critical '()))

(defparameter +oids+
  '(("2a864886f70d010101" . :rsa-encryption)
    ("2a864886f70d01010b" . :sha256-with-rsa) ("2a864886f70d01010c" . :sha384-with-rsa)
    ("2a864886f70d01010d" . :sha512-with-rsa) ("2a864886f70d01010a" . :rsassa-pss)
    ("2a8648ce3d0201" . :ec-public-key)
    ("2a8648ce3d030107" . :secp256r1) ("2b81040022" . :secp384r1)
    ("2a8648ce3d040302" . :ecdsa-with-sha256) ("2a8648ce3d040303" . :ecdsa-with-sha384)
    ("608648016503040201" . :sha256) ("608648016503040202" . :sha384) ("608648016503040203" . :sha512)
    ("2a864886f70d010108" . :mgf1)
    ("551d13" . :basic-constraints) ("551d0f" . :key-usage) ("551d25" . :ext-key-usage)
    ("551d11" . :subject-alt-name) ("551d1e" . :name-constraints)
    ("551d20" . :certificate-policies) ("551d23" . :authority-key-identifier)
    ("551d0e" . :subject-key-identifier) ("551d1f" . :crl-distribution-points)
    ("551d24" . :policy-constraints) ("551d36" . :inhibit-any-policy) ("551d21" . :policy-mappings)
    ("2b06010505070101" . :authority-info-access) ("2b06010401d679020402" . :signed-certificate-timestamps)
    ("2b06010505070301" . :server-auth) ("551d2500" . :any-extended-key-usage))
  "The OIDs a server's certificates are read for, their contents' octets as
hex: RFC 8017's RSA and its hashes, RFC 5480's EC keys and curves, RFC
5758's ECDSA, RFC 5280 §4.2's extensions and RFC 6962's SCTs.")

(defun oid-name (octets cs ce)
  "The keyword +OIDS+ names the OID whose contents are CS to CE, or its hex."
  (let ((hex (octets-hex (subseq octets cs ce))))
    (or (cdr (assoc hex +oids+ :test #'string=)) hex)))

(defun read-certificate-extensions (cert der cs ce)
  "RFC 5280 §4.2: the extensions from CS to CE, each read into CERT if this
code knows it; a critical one it does not know noted (it makes the
certificate unusable, RFC 5280 §4.2); one twice a bad_certificate."
  (let ((seen '()))
    (dolist (extension (der-nodes der cs ce))
      (let* ((parts (der-nodes der (second extension) (third extension)))
             (name (oid-name der (second (first parts)) (third (first parts))))
             (critical (and (= (length parts) 3) (= (first (second parts)) #x01)
                            (/= 0 (aref der (second (second parts))))))
             (value (car (last parts))))
        (when (member name seen :test #'equal)
          (pki-fail "bad_certificate" "the extension ~a twice (RFC 5280 §4.2)" name))
        (push name seen)
        (multiple-value-bind (vtag vcs vce) (der-node der (second value) (third value))
          (declare (ignorable vtag))
          (case name
            (:basic-constraints
             (dolist (field (der-nodes der vcs vce))
               (case (first field)
                 (#x01 (setf (cert-ca cert) (/= 0 (aref der (second field)))))
                 (#x02 (setf (cert-path-length cert) (octets-integer der :start (second field) :end (third field)))))))
            (:key-usage
             (let ((bits 0))
               (loop for at from (1+ vcs) below vce
                     for i from 0 by 8
                     do (dotimes (b 8)
                          (when (logbitp (- 7 b) (aref der at)) (setf bits (logior bits (ash 1 (+ i b)))))))
               (setf (cert-key-usage cert) bits)))
            (:ext-key-usage
             (setf (cert-ext-key-usage cert)
                   (mapcar (lambda (n) (oid-name der (second n) (third n))) (der-nodes der vcs vce))))
            (:subject-alt-name
             (dolist (general (der-nodes der vcs vce))
               (case (first general)
                 (#x82 (push (map 'string #'code-char (subseq der (second general) (third general)))
                             (cert-dns-names cert)))
                 (#x87 (push (subseq der (second general) (third general)) (cert-ip-addresses cert))))))
            (:name-constraints (setf (cert-name-constraints cert) t))
            ((:certificate-policies :authority-key-identifier :subject-key-identifier :crl-distribution-points
              :policy-constraints :inhibit-any-policy :policy-mappings :authority-info-access
              :signed-certificate-timestamps)
             nil)
            (t (when critical (push name (cert-unknown-critical cert))))))))))

(defun parse-certificate (der)
  "The certificate DER read whole (RFC 5280 §4.1), or a bad_certificate:
exactly a SEQUENCE of the to-be-signed part, the signature algorithm (the
same as the one inside, RFC 5280 §4.1.1.2) and the signature; version 3
when there are extensions; the key RSA, or EC on P-256 or P-384 (else
unsupported_certificate)."
  (handler-case
      (let ((cert (make-certificate :der der)))
        (multiple-value-bind (tag cs ce) (der-node der 0 (length der))
          (unless (and (= tag #x30) (= ce (length der)))
            (pki-fail "bad_certificate" "not one SEQUENCE"))
          (destructuring-bind (tbs algorithm signature) (der-nodes der cs ce)
            (unless (and (= (first tbs) #x30) (= (first algorithm) #x30) (= (first signature) #x03))
              (pki-fail "bad_certificate" "not a to-be-signed part, an algorithm and a signature"))
            ;; the to-be-signed part whole, its header too: the first child
            (setf (cert-tbs cert) (subseq der cs (third tbs)))
            (let ((algorithm-parts (der-nodes der (second algorithm) (third algorithm))))
              (setf (cert-signature-algorithm cert)
                    (oid-name der (second (first algorithm-parts)) (third (first algorithm-parts)))
                    (cert-signature-parameters cert)
                    (and (second algorithm-parts) (subseq der (second (second algorithm-parts)) (third (second algorithm-parts))))))
            ;; a BIT STRING of whole octets
            (unless (zerop (aref der (second signature)))
              (pki-fail "bad_certificate" "a signature with unused bits"))
            (setf (cert-signature cert) (subseq der (1+ (second signature)) (third signature)))
            (let* ((fields (der-nodes der (second tbs) (third tbs)))
                   (version (if (= (first (first fields)) #xa0)
                                (let* ((explicit (pop fields))
                                       (v (first (der-nodes der (second explicit) (third explicit)))))
                                  (octets-integer der :start (second v) :end (third v)))
                                0)))
              (destructuring-bind (serial inner-algorithm issuer validity subject spki &rest optional) fields
                (declare (ignore serial))
                (unless (equalp (subseq der (second inner-algorithm) (third inner-algorithm))
                                (subseq der (second algorithm) (third algorithm)))
                  (pki-fail "bad_certificate" "the signature algorithm inside is not the one outside (RFC 5280 §4.1.1.2)"))
                (setf (cert-issuer cert) (subseq der (second issuer) (third issuer))
                      (cert-subject cert) (subseq der (second subject) (third subject)))
                (destructuring-bind (from to) (der-nodes der (second validity) (third validity))
                  (setf (cert-not-before cert) (apply #'der-time der from)
                        (cert-not-after cert) (apply #'der-time der to)))
                (destructuring-bind (key-algorithm key-bits) (der-nodes der (second spki) (third spki))
                  (let* ((parts (der-nodes der (second key-algorithm) (third key-algorithm)))
                         (kind (oid-name der (second (first parts)) (third (first parts))))
                         (bits (subseq der (1+ (second key-bits)) (third key-bits))))
                    (case kind
                      (:rsa-encryption
                       (destructuring-bind (n e) (multiple-value-bind (tag cs ce) (der-node bits 0 (length bits))
                                                   (declare (ignore tag))
                                                   (der-nodes bits cs ce))
                         (setf (cert-key-type cert) :rsa
                               (cert-key cert) (cons (octets-integer bits :start (second n) :end (third n))
                                                     (octets-integer bits :start (second e) :end (third e))))))
                      (:ec-public-key
                       (let ((curve (oid-name der (second (second parts)) (third (second parts)))))
                         (unless (member curve '(:secp256r1 :secp384r1))
                           (pki-fail "unsupported_certificate" "an EC key on the curve ~a" curve))
                         (setf (cert-key-type cert) :ec (cert-key cert) (cons curve bits))))
                      (t (pki-fail "unsupported_certificate" "a key of kind ~a" kind)))))
                (dolist (field optional)
                  (when (= (first field) #xa3)
                    (unless (= version 2)
                      (pki-fail "bad_certificate" "extensions in a certificate of version ~d" (1+ version)))
                    (multiple-value-bind (tag ecs ece) (der-node der (second field) (third field))
                      (declare (ignore tag))
                      (read-certificate-extensions cert der ecs ece))))))))
        cert)
    (pki-error (e) (error e))
    (error (e) (pki-fail "bad_certificate" "~a" e))))

(defun ecdsa-verify (curve point message der digest)
  "Does DER, an ECDSA-Sig-Value, sign MESSAGE's DIGEST under the public key
POINT (uncompressed) on CURVE, :SECP256R1 or :SECP384R1? R and S each in 1
to the order less one."
  (multiple-value-bind (r s) (ecdsa-signature-integers der)
    (let ((order (ecase curve (:secp256r1 ironclad::+secp256r1-l+) (:secp384r1 ironclad::+secp384r1-l+)))
          (size (ecase curve (:secp256r1 32) (:secp384r1 48))))
      (and r (< 0 r order) (< 0 s order)
           (ignore-errors
            (ironclad:verify-signature (ironclad:make-public-key curve :y point)
                                       (ironclad:digest-sequence digest message)
                                       (octets (integer-octets r size) (integer-octets s size))))))))

(defun pss-parameters (der)
  "RFC 8017 §A.2.3's RSASSA-PSS-params from DER: (values DIGEST SALT-LENGTH),
the hash and MGF1's hash the same, as RFC 4055 §3.1 says certificates use;
only SHA-256, SHA-384 and SHA-512, else NIL."
  (ignore-errors
   (let ((digest nil) (mgf-digest nil) (salt 20))
     (multiple-value-bind (tag cs ce) (der-node der 0 (length der))
       (declare (ignore tag))
       (dolist (field (der-nodes der cs ce))
         (let ((inner (first (der-nodes der (second field) (third field)))))
           (case (first field)
             (#xa0 (let ((oid (first (der-nodes der (second inner) (third inner)))))
                     (setf digest (oid-name der (second oid) (third oid)))))
             (#xa1 (let* ((parts (der-nodes der (second inner) (third inner)))
                          (hash (first (der-nodes der (second (second parts)) (third (second parts))))))
                     (setf mgf-digest (oid-name der (second hash) (third hash)))))
             (#xa2 (setf salt (octets-integer der :start (second inner) :end (third inner))))))))
     (and (member digest '(:sha256 :sha384 :sha512)) (eq digest mgf-digest)
          (values digest salt)))))

(defun signed-by-p (cert issuer)
  "Is CERT's signature over its to-be-signed part made by ISSUER's key, with
the algorithm CERT names (RFC 5280 §6.1.3 (a)(1)): RSA with SHA-256, -384
or -512 (RFC 8017 §8.2), RSASSA-PSS (RFC 8017 §8.1), or ECDSA with
SHA-256 or SHA-384 (RFC 5758 §3.2) on the key's own curve."
  (let ((tbs (cert-tbs cert))
        (signature (cert-signature cert))
        (key (cert-key issuer)))
    (case (cert-signature-algorithm cert)
      ((:sha256-with-rsa :sha384-with-rsa :sha512-with-rsa)
       (and (eq (cert-key-type issuer) :rsa)
            (rsa-pkcs1-verify (car key) (cdr key) tbs signature
                              (ecase (cert-signature-algorithm cert)
                                (:sha256-with-rsa :sha256) (:sha384-with-rsa :sha384) (:sha512-with-rsa :sha512)))))
      (:rsassa-pss
       (multiple-value-bind (digest salt) (pss-parameters (or (cert-signature-parameters cert) (octets)))
         (and digest (eq (cert-key-type issuer) :rsa)
              (rsa-pss-verify (car key) (cdr key) tbs signature :digest digest :salt-length salt))))
      ((:ecdsa-with-sha256 :ecdsa-with-sha384)
       (and (eq (cert-key-type issuer) :ec)
            (ecdsa-verify (car key) (cdr key) tbs signature
                          (if (eq (cert-signature-algorithm cert) :ecdsa-with-sha256) :sha256 :sha384))))
      (t nil))))

(defun dns-name-matches-p (pattern host)
  "RFC 9525 §6.3: does the certificate's DNS-ID PATTERN name HOST? Compared
without regard to case (ASCII, as DNS does); a wildcard only as the whole
leftmost label of a pattern of three labels or more, standing for exactly
one label of HOST and never part of one (RFC 9525 §6.3, rule 2)."
  (let ((pattern (string-right-trim "." (string-downcase pattern)))
        (host (string-right-trim "." (string-downcase host))))
    (if (and (> (length pattern) 2) (string= "*." pattern :end2 2))
        (let ((rest (subseq pattern 2))
              (dot (position #\. host)))
          (and (>= (count #\. rest) 1)
               dot (plusp dot)
               (string= rest (subseq host (1+ dot)))))
        (and (not (find #\* pattern)) (string= pattern host)))))

(defun ip-literal (host)
  "HOST's octets when it is a dotted IPv4 address, else NIL."
  (let ((parts (uiop:split-string host :separator ".")))
    (and (= (length parts) 4)
         (every (lambda (p) (and (plusp (length p)) (every #'digit-char-p p) (<= (parse-integer p) 255))) parts)
         (map 'octets #'parse-integer parts))))

(defun names-host-p (cert host)
  "RFC 9525 §6: does CERT name HOST, an IPv4 address by an iPAddress in
its subjectAltName, a domain name by a dNSName; never by the subject's
common name (RFC 9525 §6.3)."
  (let ((ip (ip-literal host)))
    (if ip
        (some (lambda (a) (equalp a ip)) (cert-ip-addresses cert))
        (some (lambda (pattern) (dns-name-matches-p pattern host)) (cert-dns-names cert)))))

(defparameter *trust-anchor-bundles*
  '("/etc/ssl/cert.pem"                    ; macOS, and the BSDs
    "/etc/ssl/certs/ca-certificates.crt"   ; Debian, Ubuntu, Alpine
    "/etc/pki/tls/certs/ca-bundle.crt")    ; Fedora, RHEL
  "Where a system keeps its trusted roots as one PEM bundle, tried in turn
after SELVEDGE_CA_BUNDLE.")

(defun load-trust-anchors (&optional path)
  "The trust anchors in the PEM bundle PATH, else SELVEDGE_CA_BUNDLE's, else
the first of *TRUST-ANCHOR-BUNDLES* there is: each certificate read, those
this code cannot (a key it does not take) left out. A second value, how
many were left out."
  (let ((file (or path (uiop:getenv "SELVEDGE_CA_BUNDLE")
                  (find-if #'probe-file *trust-anchor-bundles*)
                  (error "No bundle of trusted roots: set SELVEDGE_CA_BUNDLE.")))
        (anchors '()) (skipped 0))
    (dolist (der (read-certificate-chain file))
      (handler-case (push (parse-certificate der) anchors)
        (pki-error () (incf skipped))))
    (values (nreverse anchors) skipped)))

(defun check-usable (cert now)
  "RFC 5280 §6.1.3 (a)(2), RFC 5280 §4.2: CERT within its validity at NOW
(else certificate_expired), and no critical extension this code cannot
honour (else unsupported_certificate): an unknown one, or name
constraints, which it does not apply and so refuses rather than ignore."
  (unless (<= (cert-not-before cert) now (cert-not-after cert))
    (pki-fail "certificate_expired" "~a valid (RFC 5280 §6.1.3)"
              (if (< now (cert-not-before cert)) "not yet" "no longer")))
  (when (cert-unknown-critical cert)
    (pki-fail "unsupported_certificate" "the critical extensions ~a are not known (RFC 5280 §4.2)"
              (cert-unknown-critical cert)))
  (when (cert-name-constraints cert)
    (pki-fail "unsupported_certificate" "name constraints, which this validator does not apply")))

(defun check-issuer (cert below)
  "RFC 5280 §6.1.4 (k), (l), (n): CERT may issue certificates, BELOW of them
CAs between it and the server's: a CA by its basicConstraints, its path
length, when it sets one, no less than BELOW, and keyCertSign (bit 5) in
its keyUsage when it has one."
  (unless (cert-ca cert)
    (pki-fail "bad_certificate" "an issuer that is not a CA (RFC 5280 §6.1.4 (k))"))
  (when (and (cert-path-length cert) (> below (cert-path-length cert)))
    (pki-fail "bad_certificate" "~d CAs below one whose path length is ~d (RFC 5280 §6.1.4 (l))"
              below (cert-path-length cert)))
  (when (and (cert-key-usage cert) (not (logbitp 5 (cert-key-usage cert))))
    (pki-fail "bad_certificate" "an issuer whose key usage lacks keyCertSign (RFC 5280 §6.1.4 (n))")))

(defun verify-chain (chain anchors &key host (now (get-universal-time)) (max-depth 8))
  "Trust the server whose certificates are CHAIN (DER, its own first, then
any it sent to help, in any order) by ANCHORS (certificates, as
LOAD-TRUST-ANCHORS reads), or signal a PKI-ERROR saying why not.
The server's certificate must name HOST (RFC 9525 §6), be usable now,
serve for server authentication if it says what it serves
(RFC 5280 §4.2.1.12) and sign if it says what its key does
(RFC 5280 §4.2.1.3).
Then a path is sought, depth first, from it through what it sent to an
anchor whose subject is the last one's issuer and whose key made its
signature (RFC 5280 §6.1); every certificate on the path but the anchor
usable now and each an issuer it may be (CHECK-ISSUER); the anchor's own
path length honoured. The first path that holds is returned, the
server's certificate first and the anchor last; none: the most telling
failure met, else unknown_ca."
  (let* ((certificates (mapcar #'parse-certificate chain))
         (leaf (first certificates))
         (sent (rest certificates))
         (failure nil))
    (when (null leaf) (pki-fail "bad_certificate" "no certificate"))
    (check-usable leaf now)
    (when (and host (not (names-host-p leaf host)))
      (pki-fail "bad_certificate" "it does not name ~a (RFC 9525 §6)" host))
    (when (and (cert-ext-key-usage leaf)
               (not (intersection '(:server-auth :any-extended-key-usage) (cert-ext-key-usage leaf))))
      (pki-fail "unsupported_certificate" "it is not for server authentication (RFC 5280 §4.2.1.12)"))
    (when (and (cert-key-usage leaf) (not (logbitp 0 (cert-key-usage leaf))))
      (pki-fail "unsupported_certificate" "its key usage lacks digitalSignature (RFC 5280 §4.2.1.3)"))
    (labels ((note-failure (condition)
               (unless (and failure (string/= (pki-error-alert condition) "bad_certificate"))
                 (setf failure condition)))
             (extend (path)
               ;; PATH newest first: its head is the certificate whose
               ;; issuer is sought; below, how many CAs it has under it
               (let* ((current (first path))
                      (below (1- (length path))))
                 (dolist (anchor anchors)
                   (when (and (equalp (cert-subject anchor) (cert-issuer current))
                              (signed-by-p current anchor))
                     (handler-case
                         (progn
                           (when (and (cert-path-length anchor) (> below (cert-path-length anchor)))
                             (pki-fail "bad_certificate" "~d CAs below an anchor whose path length is ~d"
                                       below (cert-path-length anchor)))
                           (return-from verify-chain (reverse (cons anchor path))))
                       (pki-error (e) (note-failure e)))))
                 (when (< (length path) max-depth)
                   (dolist (candidate sent)
                     (when (and (not (member candidate path))
                                (equalp (cert-subject candidate) (cert-issuer current))
                                (signed-by-p current candidate))
                       (handler-case
                           (progn (check-usable candidate now)
                                  (check-issuer candidate below)
                                  (extend (cons candidate path)))
                         (pki-error (e) (note-failure e)))))))))
      ;; the server's certificate may itself be an anchor
      (when (find (cert-der leaf) anchors :key #'cert-der :test #'equalp)
        (return-from verify-chain (list leaf)))
      (extend (list leaf))
      (if failure
          (error failure)
          (pki-fail "unknown_ca" "no path from it to a trusted root (RFC 5280 §6.1)")))))
