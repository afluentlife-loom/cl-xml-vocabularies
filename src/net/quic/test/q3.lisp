;;;; quic/test/q3.lisp — Q3: the TLS 1.3 a QUIC server needs, against
;;;; RFC 8448's traces (§3, a simple 1-RTT handshake: every key pair,
;;;; message and secret printed), read from its semantic form: the key
;;;; exchange, the key schedule secret by secret, each message read and
;;;; written again to the same octets, the server's signature checked
;;;; against its certificate, both Finished messages. Then RFC 9001
;;;; Appendix A.2's ClientHello, which carries QUIC's transport parameters;
;;;; RFC 9000 §22.3's Table 6 against the source's; and Wycheproof's X25519
;;;; and ECDSA P-256 vectors, which try to break what RFC 8448 shows
;;;; working.

(in-package #:cl-selvedge-quic-test)

(defun trace-value (actor action name &key (section "3") (occurrence 1))
  "The value NAME of the OCCURRENCEth step by ACTOR doing ACTION in RFC
8448's section SECTION: its octets."
  (let ((hex (semantic-value 8448 (format nil "string((~a/step[@actor = ~a][@action = ~a])[~d]/value[@name = ~a]/@hex)"
                                           (section-path section) (xpath-string actor) (xpath-string action)
                                           occurrence (xpath-string name)))))
    (when (zerop (length hex))
      (error "RFC 8448 §~a has no ~a ~a: ~a." section actor action name))
    (hex-octets hex)))

(defun message-body (message) (subseq message 4))

(defun check-trace-values-counted ()
  (check "RFC 8448: every traced value whose length the RFC states has that many octets, rejoined across page breaks"
         '()
         (let ((rows (xpath "//value[@octets][@hex][string-length(@hex) ne 2 * xs:integer(@octets)] ! string(@name)"
                            (semantic 8448))))
           (if (listp rows) rows (list rows)))))

(defun check-rfc8448-handshake ()
  (let* ((client-private (trace-value "client" "create an ephemeral x25519 key pair" "private key"))
         (client-public (trace-value "client" "create an ephemeral x25519 key pair" "public key"))
         (server-private (trace-value "server" "create an ephemeral x25519 key pair" "private key"))
         (server-public (trace-value "server" "create an ephemeral x25519 key pair" "public key"))
         (client-hello (trace-value "client" "construct a ClientHello handshake message" "ClientHello"))
         (server-hello (trace-value "server" "construct a ServerHello handshake message" "ServerHello"))
         (encrypted-extensions (trace-value "server" "construct an EncryptedExtensions handshake message" "EncryptedExtensions"))
         (certificate (trace-value "server" "construct a Certificate handshake message" "Certificate"))
         (certificate-verify (trace-value "server" "construct a CertificateVerify handshake message" "CertificateVerify"))
         (server-finished (trace-value "server" "construct a Finished handshake message" "Finished"))
         (client-finished (trace-value "client" "construct a Finished handshake message" "Finished"))
         (schedule (make-key-schedule)))
    ;; the key exchange
    (check "RFC 8448 §3: each x25519 public key is X25519 of its private key and the base point"
           (list client-public server-public)
           (list (x25519-public-key client-private) (x25519-public-key server-private)))
    (check "RFC 8448 §3: the shared secret, the handshake secret's IKM, as either side computes it"
           (list (trace-value "server" "extract secret \"handshake\"" "IKM") (trace-value "server" "extract secret \"handshake\"" "IKM"))
           (list (x25519-shared-secret server-private client-public) (x25519-shared-secret client-private server-public)))
    ;; the ClientHello read
    (destructuring-bind (type body raw) (first (read-handshake-messages client-hello))
      (declare (ignore raw))
      (let* ((hello (read-client-hello body)) (extensions (getf hello :extensions)))
        (check "RFC 8448 §3: the ClientHello read: three cipher suites, TLS 1.3 offered, an x25519 key share of the client's public key"
               (list :client-hello '(#x1301 #x1303 #x1302) t (list (cons #x001d client-public)))
               (list type (getf hello :cipher-suites)
                     (and (member #x0304 (selvedge-quic::client-supported-versions (extension extensions :supported-versions))) t)
                     (selvedge-quic::client-key-shares (extension extensions :key-share))))))
    ;; the ServerHello read, and written again from what it says
    (destructuring-bind (type body raw) (first (read-handshake-messages server-hello))
      (declare (ignore type raw))
      (let ((hello (read-server-hello body)))
        (check "RFC 8448 §3: the ServerHello written from its random, cipher suite and key share is the trace's"
               server-hello
               (handshake-message :server-hello
                                  (server-hello (getf hello :random) (getf hello :legacy-session-id-echo) #x1301
                                                (list (cons :key-share (selvedge-quic::server-key-share #x001d server-public))
                                                      (cons :supported-versions (selvedge-quic::uint #x0304 2))))))))
    ;; the key schedule
    (check "RFC 8448 §3: the early secret" (trace-value "server" "extract secret \"early\"" "secret")
           (early-secret))
    (handshake-secrets schedule (x25519-shared-secret server-private client-public) (octets client-hello server-hello))
    (check "RFC 8448 §3: the handshake secret, and the client's and server's handshake traffic secrets"
           (list (trace-value "server" "extract secret \"handshake\"" "secret")
                 (trace-value "server" "derive secret \"tls13 c hs traffic\"" "expanded")
                 (trace-value "server" "derive secret \"tls13 s hs traffic\"" "expanded"))
           (list (schedule-handshake schedule) (schedule-client-handshake schedule) (schedule-server-handshake schedule)))
    (check "RFC 8448 §3: the server's handshake write key and IV (RFC 8446 §7.3's \"key\" and \"iv\")"
           (list (trace-value "server" "derive write traffic keys for handshake data" "key expanded")
                 (trace-value "server" "derive write traffic keys for handshake data" "iv expanded"))
           (list (hkdf-expand-label (schedule-server-handshake schedule) "key" (selvedge-quic::make-octets 0) 16)
                 (hkdf-expand-label (schedule-server-handshake schedule) "iv" (selvedge-quic::make-octets 0) 12)))
    ;; the server's other messages, read and written again
    (check "RFC 8448 §3: EncryptedExtensions read and written again"
           encrypted-extensions
           (handshake-message :encrypted-extensions
                              (selvedge-quic::encrypted-extensions (selvedge-quic::read-encrypted-extensions (message-body encrypted-extensions)))))
    (multiple-value-bind (certificates context) (selvedge-quic::read-certificate-message (message-body certificate))
      (check "RFC 8448 §3: Certificate read (one certificate, an RSA key) and written again"
             (list 1 :rsa certificate)
             (list (length certificates) (selvedge-quic::certificate-public-key (first certificates))
                   (handshake-message :certificate (selvedge-quic::certificate-message certificates :context context))))
      (let* ((verify (selvedge-quic::read-certificate-verify (message-body certificate-verify)))
             (content (selvedge-quic::certificate-verify-content
                       (selvedge-quic::sha256 client-hello server-hello encrypted-extensions certificate))))
        (destructuring-bind (n . e) (nth-value 1 (selvedge-quic::certificate-public-key (first certificates)))
          (check "RFC 8448 §3: CertificateVerify is rsa_pss_rsae_sha256 (RFC 8446 §4.2.3), and its signature over RFC 8446 §4.4.3's content verifies under the certificate's key"
                 (list #x0804 t)
                 (list (getf verify :algorithm)
                       (and (ironclad:verify-signature (ironclad:make-public-key :rsa :n n :e e)
                                                       content (getf verify :signature) :pss :sha256)
                            t))))))
    (check "RFC 8448 §3: the server's Finished, §4.4.4's HMAC over the transcript through CertificateVerify"
           server-finished
           (handshake-message :finished
                              (finished-verify-data (schedule-server-handshake schedule)
                                                    (octets client-hello server-hello encrypted-extensions
                                                            certificate certificate-verify))))
    (let ((through-server-finished (octets client-hello server-hello encrypted-extensions certificate
                                           certificate-verify server-finished)))
      (application-secrets schedule through-server-finished)
      (check "RFC 8448 §3: the master secret, both application traffic secrets and the exporter master secret"
             (list (trace-value "server" "extract secret \"master\"" "secret")
                   (trace-value "server" "derive secret \"tls13 c ap traffic\"" "expanded")
                   (trace-value "server" "derive secret \"tls13 s ap traffic\"" "expanded")
                   (trace-value "server" "derive secret \"tls13 exp master\"" "expanded"))
             (list (schedule-master schedule) (schedule-client-application schedule)
                   (schedule-server-application schedule) (schedule-exporter schedule)))
      (check "RFC 8448 §3: the client's Finished, over the transcript through the server's"
             client-finished
             (handshake-message :finished
                                (finished-verify-data (schedule-client-handshake schedule) through-server-finished)))
      (check "RFC 8448 §3: the resumption master secret, through the client's Finished"
             (trace-value "client" "derive secret \"tls13 res master\"" "expanded")
             (derive-secret (schedule-master schedule) "res master" (octets through-server-finished client-finished))))))

(defun check-quic-client-hello ()
  (let* ((crypto (figure-octets 9001 "a.2" 1))
         (data (getf (decode-frame crypto) :crypto-data)))
    (destructuring-bind (type body raw) (first (read-handshake-messages data))
      (declare (ignore raw))
      (let* ((hello (read-client-hello body))
             (extensions (getf hello :extensions))
             (parameters (decode-transport-parameters (extension extensions :quic-transport-parameters))))
        (check "RFC 9001 §A.2: the client's CRYPTO data is a ClientHello offering TLS 1.3 and x25519, with QUIC's transport parameters (RFC 9001 §8.2)"
               (list :client-hello t t t)
               (list type
                     (and (member #x0304 (selvedge-quic::client-supported-versions (extension extensions :supported-versions))) t)
                     (and (assoc #x001d (selvedge-quic::client-key-shares (extension extensions :key-share))) t)
                     (and (getf parameters :initial-source-connection-id) t)))
        (check "RFC 9001 §A.2: its transport parameters written again are the same octets"
               (extension extensions :quic-transport-parameters)
               (encode-transport-parameters parameters))))))

(defun check-transport-parameter-table ()
  (check "RFC 9000 §22.3, Table 6: the transport parameters' IDs and names, value for value"
         (mapcar (lambda (row) (list (first row) (second row))) (cells 9000 "iana-tp-table"))
         (mapcar (lambda (e) (list (first e) (second e)))
                 (remove "max_datagram_frame_size" selvedge-quic::+transport-parameter-ids+ :key #'second :test #'string=)))
  (check "RFC 9000 §18.2: refused as TRANSPORT_PARAMETER_ERROR: a parameter twice, max_udp_payload_size below 1200, ack_delay_exponent above 20, a server's parameter from a client"
         (make-list 4 :initial-element "TRANSPORT_PARAMETER_ERROR")
         (mapcar #'error-name
                 (list (lambda () (decode-transport-parameters (hex-octets "010100010100")))
                       (lambda () (decode-transport-parameters (octets (hex-octets "0302") (encode-varint 1199))))
                       (lambda () (decode-transport-parameters (hex-octets "0a0115")))
                       (lambda () (decode-transport-parameters (hex-octets "000101") :from :client))))))

;;; ── Wycheproof ──────────────────────────────────────────────────────

(defun check-wycheproof-x25519 ()
  (let ((wrong '()) (counts (list 0 0)) (zero 0))
    (dolist (case (wycheproof-cases "x25519_test.json" "true()" '("tcId" "result" "public" "private" "shared")))
      (destructuring-bind (id result public private shared) case
        (let ((got (ignore-errors (x25519 (hex-octets private) (hex-octets public))))
              (expected (hex-octets shared)))
          (if (string= result "valid") (incf (first counts)) (incf (second counts)))
          (unless (equalp got expected) (push id wrong))
          ;; RFC 8446 §7.4.2: the all-zero shared secret is refused
          (when (every #'zerop expected)
            (incf zero)
            (unless (string= (error-name (lambda () (x25519-shared-secret (hex-octets private) (hex-octets public))))
                             "CRYPTO_ERROR")
              (push id wrong))))))
    (check (format nil "Wycheproof X25519: ~d valid and ~d acceptable cases computed (~d all-zero secrets refused, RFC 8446 §7.4.2)"
                   (first counts) (second counts) zero)
           '() (nreverse wrong))))

(defun check-wycheproof-ecdsa ()
  (let ((wrong '()) (valid 0) (invalid 0))
    (dolist (row (let ((rows (xpath (format nil "for $g in parse-json(unparsed-text('~a'))?testGroups?*,
                                                     $t in $g?tests?*
                                                 return string-join(($g?publicKey?uncompressed, string($t?tcId), $t?result, $t?msg, $t?sig), '|')"
                                            (file-uri (wycheproof-file "ecdsa_secp256r1_sha256_test.json")))
                                    nil)))
                   (if (listp rows) rows (list rows))))
      (destructuring-bind (key id result message signature) (uiop:split-string row :separator '(#\|))
        (let ((ok (ecdsa-p256-verify (hex-octets key) (hex-octets message) (hex-octets signature))))
          (cond ((string= result "valid") (incf valid) (unless ok (push id wrong)))
                ((string= result "invalid") (incf invalid) (when ok (push id wrong)))))))
    (check (format nil "Wycheproof ECDSA P-256 with SHA-256: ~d valid signatures verified, ~d invalid refused" valid invalid)
           '() (nreverse wrong))))

(defun check-own-certificate ()
  (let* ((key (random-octets 32))
         (der (selvedge-quic::self-signed-certificate key)))
    (check "a self-signed P-256 certificate written: its key read back is the key's public point, and its signature verifies under it"
           (list :ec (selvedge-quic::ecdsa-p256-public-key key) t)
           (multiple-value-bind (kind point) (selvedge-quic::certificate-public-key der)
             (list kind point
                   (multiple-value-bind (tbs signature) (selvedge-quic::certificate-parts der)
                     (and (ecdsa-p256-verify point tbs signature) t)))))))

(defun check-hello-retry-request ()
  "RFC 8448 §5's HelloRetryRequest: the client offered x25519, the server
asked for P-256 with a cookie. Its message, built here from its group and
cookie, is the trace's byte for byte; and the transcript through the
second ServerHello, the first ClientHello standing as its message_hash
(RFC 8446 §4.4.1), hashes to the trace's."
  (flet ((traced (actor action name &optional (occurrence 1))
           (trace-value actor action name :section "5" :occurrence occurrence)))
    (let* ((retry (traced "server" "construct a ServerHello handshake message" "ServerHello"))
           (extensions (getf (read-server-hello (message-body retry)) :extensions))
           (cookie (let ((r (selvedge-quic::tls-reader (extension extensions :cookie))))
                     (selvedge-quic::read-opaque r 2)))
           (group (octets-integer (extension extensions :key-share))))
      (check "RFC 8446 §4.1.4, RFC 8448 §5: a HelloRetryRequest for P-256 with the trace's cookie is the trace's message: the special Random, the session ID and cipher, key_share, cookie, supported_versions"
             retry
             (selvedge-quic::hello-retry-request (octets) selvedge-quic::+tls-aes-128-gcm-sha256+ group :cookie cookie)))
    (check "RFC 8446 §4.4.1, RFC 8448 §5: message_hash of the first ClientHello, the HelloRetryRequest, the second ClientHello and the ServerHello hash to the trace's transcript hash of \"c hs traffic\""
           (traced "server" "derive secret \"tls13 c hs traffic\"" "hash")
           (selvedge-quic::sha256 (selvedge-quic::message-hash (traced "client" "construct a ClientHello handshake message" "ClientHello"))
                                  (traced "server" "construct a ServerHello handshake message" "ServerHello")
                                  (traced "client" "construct a ClientHello handshake message" "ClientHello" 2)
                                  (traced "server" "construct a ServerHello handshake message" "ServerHello" 2)))))

(defun run-q3 ()
  "Q3. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-trace-values-counted #'check-rfc8448-handshake #'check-quic-client-hello
                      #'check-transport-parameter-table #'check-wycheproof-x25519 #'check-wycheproof-ecdsa
                      #'check-own-certificate #'check-hello-retry-request
                      ;; interop.lisp, loaded after this file
                      (lambda () (funcall 'check-network-framework))))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q3: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
