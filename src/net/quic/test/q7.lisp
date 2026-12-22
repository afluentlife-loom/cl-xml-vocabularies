;;;; quic/test/q7.lisp — Q7: what a client needs to trust a server, held
;;;; against the RFCs' text, Wycheproof's vectors, and OpenSSL as a second
;;;; judge: RSA signatures (RFC 8017), ECDSA with P-384, certificates read
;;;; whole and paths validated (RFC 5280), and a server's name matched
;;;; (RFC 9525).

(in-package #:cl-selvedge-quic-test)

(defun check-digest-info ()
  (let ((text (cl-ppcre:regex-replace-all "\\s+" (semantic-value 8017 "string(//section[@number = '9.2']/text)") " ")))
    (check "RFC 8017 §9.2, Note 1: the DigestInfo prefixes the source holds for SHA-256, SHA-384 and SHA-512 are the RFC's"
           (loop for name in '("SHA-256" "SHA-384" "SHA-512")
                 collect (cl-ppcre:register-groups-bind (hex) ((format nil "~a: \\(0x\\)((?:[0-9a-f]{2} )+)\\|\\|" name) text)
                           (remove #\Space hex)))
           (mapcar #'cdr selvedge-quic::+digest-info-prefixes+))))

(defun check-wycheproof-signatures (name label verify)
  "Each case of the Wycheproof signature file NAME: VERIFY, called with the
group's public key (its modulus and exponent, or its uncompressed point),
the message and the signature, must say yes to a valid one and no to an
invalid one."
  (let ((wrong '()) (valid 0) (invalid 0))
    (dolist (row (let ((rows (xpath (format nil "for $g in parse-json(unparsed-text('~a'))?testGroups?*,
                                                     $t in $g?tests?*
                                                 return string-join((string(($g?publicKey?modulus, $g?publicKey?uncompressed)[1]),
                                                                     string(($g?publicKey?publicExponent, '')[1]),
                                                                     string($t?tcId), $t?result, $t?msg, $t?sig), '|')"
                                            (file-uri (wycheproof-file name)))
                                    nil)))
                   (if (listp rows) rows (list rows))))
      (destructuring-bind (key exponent id result message signature) (uiop:split-string row :separator '(#\|))
        (let ((ok (ignore-errors (funcall verify key exponent (hex-octets message) (hex-octets signature)))))
          (cond ((string= result "valid") (incf valid) (unless ok (push id wrong)))
                ((string= result "invalid") (incf invalid) (when ok (push id wrong)))))))
    (check (format nil "Wycheproof ~a: ~d valid signatures verified, ~d invalid refused" label valid invalid)
           '() (nreverse wrong))))

(defun check-rsa ()
  (flet ((n-e (modulus exponent) (values (octets-integer (hex-octets modulus)) (octets-integer (hex-octets exponent)))))
    (check-wycheproof-signatures "rsa_signature_2048_sha256_test.json" "RSASSA-PKCS1-v1_5 2048 SHA-256 (RFC 8017 §8.2.2)"
                                 (lambda (modulus exponent message signature)
                                   (multiple-value-bind (n e) (n-e modulus exponent)
                                     (selvedge-quic::rsa-pkcs1-verify n e message signature :sha256))))
    (check-wycheproof-signatures "rsa_pss_2048_sha256_mgf1_32_test.json" "RSASSA-PSS 2048 SHA-256, MGF1, salt 32 (RFC 8017 §8.1.2)"
                                 (lambda (modulus exponent message signature)
                                   (multiple-value-bind (n e) (n-e modulus exponent)
                                     (selvedge-quic::rsa-pss-verify n e message signature :digest :sha256 :salt-length 32))))))

(defun issue-certificate (subject-key issuer-key subject issuer
                          &key ca path-length key-usage ext-key-usage dns-names
                            (not-before (- (get-universal-time) 3600)) (not-after (+ (get-universal-time) 86400))
                            unknown-critical (serial (octets-integer (random-octets 8))))
  "A test certificate: SUBJECT's P-256 key SUBJECT-KEY, signed with ECDSA
and SHA-256 by ISSUER-KEY in ISSUER's name (each a common name), with the
extensions asked for: basicConstraints (CA, PATH-LENGTH), keyUsage (the
bit numbers KEY-USAGE), extKeyUsage (OIDs as hex), subjectAltName
(DNS-NAMES), and a made-up critical extension when UNKNOWN-CRITICAL."
  (flet ((name (cn) (selvedge-quic::der #x30 (selvedge-quic::der #x31 (selvedge-quic::der #x30 (selvedge-quic::der-oid "550403") (selvedge-quic::der-utf8 cn)))))
         (extension (oid critical value)
           (selvedge-quic::der #x30 (selvedge-quic::der-oid oid)
                               (if critical (selvedge-quic::der #x01 (octets #xff)) (octets))
                               (selvedge-quic::der #x04 value)))
         (ascii (s) (map 'octets #'char-code s)))
    (let* ((algorithm (selvedge-quic::der #x30 (selvedge-quic::der-oid "2a8648ce3d040302")))
           (extensions
             (remove nil
                     (list (and (or ca path-length)
                                (extension "551d13" t (selvedge-quic::der #x30 (if ca (selvedge-quic::der #x01 (octets #xff)) (octets))
                                                                          (if path-length (selvedge-quic::der-integer path-length) (octets)))))
                           (and key-usage
                                (let* ((bits (reduce #'logior (mapcar (lambda (b) (ash 1 (- 7 b))) key-usage))))
                                  (extension "551d0f" t (selvedge-quic::der #x03 (octets 0 bits)))))
                           (and ext-key-usage
                                (extension "551d25" nil (apply #'selvedge-quic::der #x30 (mapcar #'selvedge-quic::der-oid ext-key-usage))))
                           (and dns-names
                                (extension "551d11" nil (apply #'selvedge-quic::der #x30
                                                               (mapcar (lambda (d) (selvedge-quic::der #x82 (ascii d))) dns-names))))
                           (and unknown-critical (extension "2a0304" t (selvedge-quic::der #x05))))))
           (tbs (selvedge-quic::der #x30
                                    (selvedge-quic::der #xa0 (selvedge-quic::der-integer 2))
                                    (selvedge-quic::der-integer serial)
                                    algorithm
                                    (name issuer)
                                    (selvedge-quic::der #x30 (selvedge-quic::der-utc-time not-before) (selvedge-quic::der-utc-time not-after))
                                    (name subject)
                                    (selvedge-quic::der #x30
                                                        (selvedge-quic::der #x30 (selvedge-quic::der-oid "2a8648ce3d0201") (selvedge-quic::der-oid "2a8648ce3d030107"))
                                                        (selvedge-quic::der #x03 (octets 0) (selvedge-quic::ecdsa-p256-public-key subject-key)))
                                    (if extensions (selvedge-quic::der #xa3 (apply #'selvedge-quic::der #x30 extensions)) (octets)))))
      (selvedge-quic::der #x30 tbs algorithm (selvedge-quic::der #x03 (octets 0) (selvedge-quic::ecdsa-p256-sign issuer-key tbs))))))

(defun openssl-verdict (leaf intermediates root host now)
  "OpenSSL's judgment of LEAF through INTERMEDIATES to ROOT (DER each) for a
TLS server named HOST at NOW: :ACCEPT or :REJECT; NIL with no OpenSSL 3."
  (let ((openssl (openssl-3)))
    (when openssl
      (uiop:with-temporary-file (:pathname dir :keep t)
        (delete-file dir)
        (let ((base (uiop:native-namestring dir)))
          (flet ((pem (name ders)
                   (let ((file (format nil "~a-~a.pem" base name)))
                     (with-open-file (out file :direction :output :if-exists :supersede)
                       (dolist (der ders)
                         (format out "-----BEGIN CERTIFICATE-----~%~{~a~%~}-----END CERTIFICATE-----~%"
                                 (let ((text (cl-base64:usb8-array-to-base64-string der)))
                                   (loop for i from 0 below (length text) by 64
                                         collect (subseq text i (min (length text) (+ i 64))))))))
                     file)))
            (let ((files (list (pem "root" (list root)) (pem "untrusted" intermediates) (pem "leaf" (list leaf)))))
              (prog1 (if (zerop (nth-value 2 (uiop:run-program
                                              (append (list openssl "verify" "-CAfile" (first files))
                                                      (and intermediates (list "-untrusted" (second files)))
                                                      (list "-purpose" "sslserver" "-verify_hostname" host
                                                            "-attime" (princ-to-string (- now (encode-universal-time 0 0 0 1 1 1970 0)))
                                                            (third files)))
                                              :output nil :error-output nil :ignore-error-status t)))
                         :accept :reject)
                (mapc #'delete-file files)))))))))

(defun check-paths ()
  "Chains made here, each judged by VERIFY-CHAIN and by OpenSSL: both must
give the verdict RFC 5280 and RFC 9525 give."
  (let* ((root-key (random-octets 32)) (inter-key (random-octets 32)) (leaf-key (random-octets 32)) (other-key (random-octets 32))
         (server-auth "2b06010505070301") (client-auth "2b06010505070302")
         (now (get-universal-time))
         (root (issue-certificate root-key root-key "Q7 Root" "Q7 Root" :ca t :key-usage '(5 6)))
         (inter (issue-certificate inter-key root-key "Q7 Inter" "Q7 Root" :ca t :path-length 0 :key-usage '(5 6)))
         (names '("test.example" "*.wild.example")))
    (flet ((leaf (&rest options)
             (apply #'issue-certificate leaf-key inter-key "Q7 Leaf" "Q7 Inter"
                    (append options (list :key-usage '(0) :ext-key-usage (list server-auth) :dns-names names)))))
      (let ((cases
              ;; description, expected, leaf, intermediates, root, host, time
              (list (list "a valid chain, the host its dNSName" :accept (leaf) (list inter) root "test.example" now)
                    (list "a host it does not name (RFC 9525 §6)" :reject (leaf) (list inter) root "other.example" now)
                    (list "a.wild.example under *.wild.example (RFC 9525 §6.3)" :accept (leaf) (list inter) root "a.wild.example" now)
                    (list "a.b.wild.example: a wildcard is one label" :reject (leaf) (list inter) root "a.b.wild.example" now)
                    (list "wild.example: a wildcard is not none" :reject (leaf) (list inter) root "wild.example" now)
                    (list "after the leaf's notAfter (RFC 5280 §6.1.3)" :reject (leaf) (list inter) root "test.example" (+ now (* 3 86400)))
                    (list "before its notBefore" :reject (leaf) (list inter) root "test.example" (- now (* 3 86400)))
                    (list "an intermediate that is not a CA (RFC 5280 §6.1.4 (k))" :reject (leaf)
                          (list (issue-certificate inter-key root-key "Q7 Inter" "Q7 Root" :key-usage '(5))) root "test.example" now)
                    (list "an intermediate whose key usage lacks keyCertSign (RFC 5280 §6.1.4 (n))" :reject (leaf)
                          (list (issue-certificate inter-key root-key "Q7 Inter" "Q7 Root" :ca t :key-usage '(0))) root "test.example" now)
                    (list "a root of path length 0 above an intermediate CA (RFC 5280 §6.1.4 (l))" :reject (leaf) (list inter)
                          (issue-certificate root-key root-key "Q7 Root" "Q7 Root" :ca t :path-length 0 :key-usage '(5 6))
                          "test.example" now)
                    (list "a leaf signed by a key not the intermediate's (RFC 5280 §6.1.3 (a)(1))" :reject
                          (issue-certificate leaf-key other-key "Q7 Leaf" "Q7 Inter" :key-usage '(0) :ext-key-usage (list server-auth) :dns-names names)
                          (list inter) root "test.example" now)
                    (list "an unknown critical extension in the leaf (RFC 5280 §4.2)" :reject (leaf :unknown-critical t)
                          (list inter) root "test.example" now)
                    (list "a leaf for client authentication only (RFC 5280 §4.2.1.12)" :reject
                          (issue-certificate leaf-key inter-key "Q7 Leaf" "Q7 Inter" :key-usage '(0) :ext-key-usage (list client-auth) :dns-names names)
                          (list inter) root "test.example" now)
                    (list "a leaf whose key may only sign certificates (RFC 5280 §4.2.1.3)" :reject
                          (issue-certificate leaf-key inter-key "Q7 Leaf" "Q7 Inter" :key-usage '(5) :ext-key-usage (list server-auth) :dns-names names)
                          (list inter) root "test.example" now)
                    (list "the intermediate not sent (RFC 5280 §6.1)" :reject (leaf) '() root "test.example" now))))
        (dolist (c cases)
          (destructuring-bind (description expected leaf intermediates root host time) c
            (let ((ours (handler-case (progn (selvedge-quic::verify-chain (cons leaf intermediates)
                                                                          (list (selvedge-quic::parse-certificate root))
                                                                          :host host :now time)
                                             :accept)
                          (selvedge-quic::pki-error () :reject)))
                  (openssl (openssl-verdict leaf intermediates root host time)))
              (check (format nil "RFC 5280, RFC 9525: ~a: ~(~a~) (OpenSSL: ~(~a~))" description expected (or openssl "not run"))
                     (list expected expected)
                     (list ours (or openssl expected))))))
        ;; without OpenSSL each case above is judged by VERIFY-CHAIN alone:
        ;; OpenSSL's judgment of them is a skip, said once
        (unless (openssl-3)
          (skip (format nil "OpenSSL's judgment of the ~d paths" (length cases)) "no OpenSSL 3"))))))

(defun check-real-chain ()
  "APNs' own chain, fetched now by OpenSSL, against the system's roots. It
reaches api.push.apple.com, so it runs only when LIVE-NETWORK-P."
  (let* ((openssl (and (live-network-p) (openssl-3)))
         (pem (and openssl
                   (ignore-errors
                    (uiop:run-program (list openssl "s_client" "-connect" "api.push.apple.com:443"
                                            "-servername" "api.push.apple.com" "-showcerts")
                                      :input (make-string-input-stream "") :output :string :error-output nil)))))
    (if (not (and pem (search "BEGIN CERTIFICATE" pem)))
        (skip "APNs' chain" (cond ((not (live-network-p)) "reaches the Internet: CXV_NET_LIVE unset")
                                  ((not openssl) "no OpenSSL 3")
                                  (t "no answer from api.push.apple.com")))
        (let ((chain (uiop:with-temporary-file (:pathname file :stream out :direction :output)
                       (write-string pem out)
                       (finish-output out)
                       (selvedge-quic::read-certificate-chain file)))
              (anchors (selvedge-quic::load-trust-anchors)))
          (flet ((verdict (&rest keys)
                   (handler-case (progn (apply #'selvedge-quic::verify-chain chain anchors keys) :accept)
                     (selvedge-quic::pki-error (e) (selvedge-quic::pki-error-alert e)))))
            (check (format nil "RFC 5280 §6.1, RFC 9525 §6: api.push.apple.com's chain as it serves it (~d certificates) trusted by the system's ~d roots; for another name bad_certificate; in 2030 certificate_expired; without its intermediate unknown_ca"
                           (length chain) (length anchors))
                   (list :accept "bad_certificate" "certificate_expired" "unknown_ca")
                   (list (verdict :host "api.push.apple.com")
                         (verdict :host "www.apple.com")
                         (verdict :host "api.push.apple.com" :now (encode-universal-time 0 0 0 1 1 2030 0))
                         (handler-case (progn (selvedge-quic::verify-chain (list (first chain)) anchors :host "api.push.apple.com") :accept)
                           (selvedge-quic::pki-error (e) (selvedge-quic::pki-error-alert e))))))))))

(defun check-malformed-certificates ()
  (let* ((key (random-octets 32))
         (good (issue-certificate key key "M" "M" :ca t)))
    (flet ((refused (der) (handler-case (progn (selvedge-quic::parse-certificate der) :read)
                            (selvedge-quic::pki-error (e) (selvedge-quic::pki-error-alert e)))))
      (check "X.690 clause 10.1, RFC 5280 §4.1: a certificate read; one cut short, one with an octet over, one whose length runs past the end, one with an indefinite length: each bad_certificate"
             (list :read "bad_certificate" "bad_certificate" "bad_certificate" "bad_certificate")
             (list (refused good)
                   (refused (subseq good 0 (1- (length good))))
                   (refused (octets good 0))
                   (refused (let ((bad (copy-seq good))) (setf (aref bad 3) #xff) bad))
                   (refused (let ((bad (copy-seq good))) (setf (aref bad 1) #x80) bad)))))))

(defun run-q7 ()
  "Q7. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-digest-info #'check-rsa
                      (lambda () (check-wycheproof-signatures "ecdsa_secp384r1_sha384_test.json" "ECDSA P-384 with SHA-384 (RFC 5758 §3.2)"
                                                              (lambda (point exponent message signature)
                                                                (declare (ignore exponent))
                                                                (selvedge-quic::ecdsa-verify :secp384r1 (hex-octets point) message signature :sha384))))
                      #'check-malformed-certificates #'check-paths #'check-real-chain))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q7: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
