;;;; quic/src/client.lisp — a QUIC client's side of one connection: the
;;;; same connection as a server's (connection.lisp), of role :CLIENT, its
;;;; handshake the client's half of RFC 9001's TLS over QUIC.
;;;;
;;;; The client's first Initial carries its ClientHello (RFC 9001 §4.1.4),
;;;; the Initial keys made from a Destination Connection ID of its own
;;;; choosing (RFC 9001 §5.2); the server's Initial brings the ServerHello,
;;;; its Handshake packets the rest of its flight, each message checked as
;;;; the TLS of selvedge-http2 checks a server's (RFC 8446 §2); the
;;;; client's Finished goes in a Handshake packet, and its 1-RTT data may
;;;; follow at once (RFC 9001 §4.1.1). HANDSHAKE_DONE confirms the
;;;; handshake (RFC 9001 §4.1.2: connection.lisp). Not here: 0-RTT, session
;;;; resumption, a HelloRetryRequest (the one share this client sends is
;;;; the only one it has).

(in-package #:cl-selvedge-quic)

(defparameter +client-signature-schemes+
  '(#x0403 #x0503 #x0804 #x0805 #x0806 #x0401 #x0501 #x0601)
  "RFC 8446 §4.2.3: the signatures a client takes, in preference: ECDSA on
P-256 and P-384, RSASSA-PSS with an rsaEncryption key (SHA-256, -384,
-512), and, for certificates only (RFC 8446 §4.2.3 lets them be listed
here), RSASSA-PKCS1-v1_5.")

(defun certificate-signature-valid-p (certificate scheme content signature)
  "RFC 8446 §4.4.3: does SIGNATURE, of SCHEME, sign CONTENT under
CERTIFICATE's key (as PARSE-CERTIFICATE reads it)? ECDSA on the key's own
curve with its hash, or RSASSA-PSS (rsa_pss_rsae_*, the salt the hash's
length); the PKCS#1 schemes never, TLS 1.3 forbids them here."
  (let ((key (cert-key certificate))
        (type (cert-key-type certificate)))
    (case scheme
      (#x0403 (and (eq type :ec) (eq (car key) :secp256r1) (ecdsa-verify :secp256r1 (cdr key) content signature :sha256)))
      (#x0503 (and (eq type :ec) (eq (car key) :secp384r1) (ecdsa-verify :secp384r1 (cdr key) content signature :sha384)))
      ((#x0804 #x0805 #x0806)
       (let ((digest (ecase scheme (#x0804 :sha256) (#x0805 :sha384) (#x0806 :sha512))))
         (and (eq type :rsa)
              (rsa-pss-verify (car key) (cdr key) content signature
                              :digest digest :salt-length (ironclad:digest-length digest)))))
      (t nil))))

(defun client-hello-message (connection)
  "RFC 8446 §4.1.2: the client's ClientHello, as a whole message: TLS 1.3,
TLS_AES_128_GCM_SHA256, an empty legacy_session_id (RFC 9001 §8.4: QUIC
has no middlebox compatibility mode), the host by server_name (RFC 6066 §3,
never an IP address), x25519 supported and shared, the signatures it
takes, ALPN's protocols in preference (RFC 9001 §8.1), and its transport
parameters (RFC 9001 §8.2)."
  (flet ((ascii (string) (map 'octets #'char-code string)))
    (let ((host (conn-host connection))
          (public (x25519-public-key (conn-private-key connection))))
      (handshake-message
       :client-hello
       (octets (uint #x0303 2) (random-octets 32) (opaque (make-octets 0) 1)
               (opaque (uint +tls-aes-128-gcm-sha256+ 2) 2) (opaque (octets 0) 1)
               (encode-extensions
                (append
                 (and host (not (ip-literal host))
                      (list (cons :server-name (opaque (octets 0 (opaque (ascii host) 2)) 2))))
                 (list (cons :supported-versions (opaque (uint +tls13+ 2) 1))
                       (cons :supported-groups (opaque (uint +x25519+ 2) 2))
                       (cons :key-share (opaque (octets (uint +x25519+ 2) (opaque public 2)) 2))
                       (cons :signature-algorithms (opaque (uint16-list +client-signature-schemes+) 2))
                       (cons :application-layer-protocol-negotiation
                             (opaque (apply #'octets (mapcar (lambda (p) (opaque (ascii p) 1)) (conn-alpn connection))) 2))
                       (cons :quic-transport-parameters (client-transport-parameters connection))))))))))

(defun make-client-connection (&key host alpn anchors (verify t) pin stream-handler datagram-handler reset-handler)
  "A client's connection to HOST, offering ALPN (a list, in preference;
*ALPN* alone when NIL), trusting ANCHORS (as LOAD-TRUST-ANCHORS reads them;
the system's when NIL); VERIFY NIL takes any server's certificate, for
tests against a server of its own only. PIN, the SHA-256 of the server's
certificate (its DER; octets or hex), takes that certificate alone, with no
chain or name to check: a peer told it by a party both trust, as
selvedge-remote's peers are by their server. Its Initial keys made from a
Destination Connection ID of its own (RFC 9001 §5.2) and its ClientHello
waiting to go: OUTGOING-DATAGRAMS sends it. A client's address needs no
validating (RFC 9000 §8.1 limits only a server)."
  (let* ((dcid (random-octets 8))
         (connection (make-connection :role :client :original-dcid dcid :client-scid dcid
                                      :alpn (or alpn (list *alpn*)) :host host :verify verify
                                      :pin (if (stringp pin) (hex-octets pin) pin)
                                      :anchors (and verify (not pin) (or anchors (load-trust-anchors)))
                                      :stream-handler stream-handler :datagram-handler datagram-handler
                                      :reset-handler reset-handler
                                      :address-validated t :tls-state :wait-server-hello)))
    (multiple-value-bind (initial client server) (initial-secrets dcid)
      (declare (ignore initial))
      (setf (space-tx (conn-initial connection)) (derive-packet-keys client)
            (space-rx (conn-initial connection)) (derive-packet-keys server)))
    (let ((hello (client-hello-message connection)))
      (add-to-transcript connection hello)
      (send-crypto connection :initial hello))
    (note connection "ClientHello to ~a, ALPN ~s" host (conn-alpn connection))
    connection))

(defun take-server-parameters (connection data)
  "The server's quic_transport_parameters, DATA, kept as the peer's: RFC 9000 §7.3
requires its original_destination_connection_id to be the ID this client
first sent to and its initial_source_connection_id the one the server's
Initial came from, either absent or different being
TRANSPORT_PARAMETER_ERROR."
  (unless data
    (tls-alert "missing_extension" "no quic_transport_parameters from the server (RFC 9001 §8.2)"))
  (let ((parameters (decode-transport-parameters data :from :server)))
    (flet ((check (name expected)
             (unless (equalp (getf parameters name) expected)
               (error 'quic-error :code (transport-error-code "TRANSPORT_PARAMETER_ERROR")
                                  :reason (format nil "the server's ~(~a~) is ~a, not ~a (RFC 9000 §7.3)" name
                                                  (and (getf parameters name) (octets-hex (getf parameters name)))
                                                  (octets-hex expected))))))
      (check :original-destination-connection-id (conn-original-dcid connection))
      (check :initial-source-connection-id (conn-client-scid connection)))
    (setf (conn-client-parameters connection) parameters
          (conn-send-max-data connection) (getf parameters :initial-max-data 0))))

(defun client-tls-receive (connection level type body raw)
  "A client's handshake, one message at a time (RFC 8446 §2, Figure 1), each
at the encryption level RFC 9001 §4.1.4 gives it: the ServerHello in an
Initial packet (TLS 1.3, its cipher, its x25519 share, the empty session ID
echoed; a HelloRetryRequest refused), and in Handshake packets the
EncryptedExtensions (a protocol this client offered, which QUIC requires,
RFC 9001 §8.1; the server's transport parameters), a CertificateRequest
noted, the Certificate (its chain trusted for HOST, VERIFY-CHAIN's alert
the connection's; or, PINned, its first certificate the pinned one), the CertificateVerify (RFC 8446 §4.4.3), the server's
Finished (RFC 8446 §4.4.4); then the client's flight, an empty Certificate
if one was asked for and its Finished, and the 1-RTT keys. Afterwards a
NewSessionTicket is ignored; a KeyUpdate is unexpected_message, QUIC
having its own (RFC 9001 §6)."
  (flet ((expect (wanted at)
           (unless (eq type wanted)
             (tls-alert "unexpected_message" "a ~(~a~) where a ~(~a~) belongs" type wanted))
           (unless (eq level at)
             (tls-alert "unexpected_message" "a ~(~a~) in a ~(~a~) packet (RFC 9001 §4.1.4)" type level))))
    (let ((schedule (conn-schedule connection)))
      (ecase (conn-tls-state connection)
        (:wait-server-hello
         (expect :server-hello :initial)
         (let* ((hello (read-server-hello body))
                (extensions (getf hello :extensions))
                (versions (extension extensions :supported-versions))
                (share (extension extensions :key-share)))
           (when (equalp (getf hello :random) +hello-retry-request-random+)
             (tls-alert "illegal_parameter" "a HelloRetryRequest, though this client sent the x25519 share it asks for"))
           (unless (and versions (= (octets-integer versions) +tls13+))
             (tls-alert "protocol_version" "the server did not choose TLS 1.3"))
           (unless (= (getf hello :cipher-suite) +tls-aes-128-gcm-sha256+)
             (tls-alert "illegal_parameter" "the server chose a cipher suite this client did not offer"))
           (unless (zerop (length (getf hello :legacy-session-id-echo)))
             (tls-alert "illegal_parameter" "the session ID not echoed (RFC 8446 §4.1.3)"))
           (unless (and share (>= (length share) 4) (= (octets-integer share :start 0 :end 2) +x25519+))
             (tls-alert "illegal_parameter" "no x25519 key share from the server"))
           (add-to-transcript connection raw)
           (handshake-secrets schedule
                              (x25519-shared-secret (conn-private-key connection)
                                                    (subseq share 4 (+ 4 (octets-integer share :start 2 :end 4))))
                              (conn-transcript connection))
           (setf (space-tx (conn-handshake connection)) (derive-packet-keys (schedule-client-handshake schedule))
                 (space-rx (conn-handshake connection)) (derive-packet-keys (schedule-server-handshake schedule))
                 (conn-state connection) :handshake
                 (conn-tls-state connection) :wait-encrypted-extensions)
           (note connection "ServerHello: the Handshake keys")))
        (:wait-encrypted-extensions
         (expect :encrypted-extensions :handshake)
         (let* ((extensions (read-encrypted-extensions body))
                (alpn (extension extensions :application-layer-protocol-negotiation))
                (chosen (and alpn (first (alpn-protocols alpn)))))
           (unless chosen
             (tls-alert "no_application_protocol" "the server chose no application protocol (RFC 9001 §8.1)"))
           (unless (member chosen (conn-alpn connection) :test #'string=)
             (tls-alert "illegal_parameter" "the server chose ~s, which this client did not offer" chosen))
           (setf (conn-protocol connection) chosen)
           (take-server-parameters connection (extension extensions :quic-transport-parameters))
           (add-to-transcript connection raw)
           (setf (conn-tls-state connection) :wait-certificate)))
        (:wait-certificate
         (cond ((and (eq type :certificate-request) (eq level :handshake))
                (add-to-transcript connection raw)
                (setf (conn-certificate-requested connection) t))
               (t
                (expect :certificate :handshake)
                (let ((chain (read-certificate-message body)))
                  (when (null chain)
                    (tls-alert "decode_error" "no certificate from the server (RFC 8446 §4.4.2.4)"))
                  (when (and (conn-pin connection)
                             (not (equalp (sha256 (first chain)) (conn-pin connection))))
                    ;; RFC 8446 §6.2: a certificate that is not the one taken
                    (tls-alert "bad_certificate" "the server's certificate is not the one pinned (its SHA-256 ~a)"
                               (octets-hex (sha256 (first chain)))))
                  (handler-case
                      (progn
                        (when (and (conn-verify connection) (not (conn-pin connection)))
                          (verify-chain chain (conn-anchors connection) :host (conn-host connection)))
                        (setf (conn-server-certificate connection) (parse-certificate (first chain))))
                    (pki-error (e) (tls-alert (pki-error-alert e) "~a" (pki-error-reason e))))
                  (add-to-transcript connection raw)
                  (setf (conn-tls-state connection) :wait-certificate-verify)))))
        (:wait-certificate-verify
         (expect :certificate-verify :handshake)
         (let ((verify (read-certificate-verify body)))
           (unless (certificate-signature-valid-p (conn-server-certificate connection) (getf verify :algorithm)
                                                  (certificate-verify-content (sha256 (conn-transcript connection)))
                                                  (getf verify :signature))
             (tls-alert "decrypt_error" "the server's CertificateVerify does not verify (scheme ~4,'0x)" (getf verify :algorithm)))
           (add-to-transcript connection raw)
           (setf (conn-tls-state connection) :wait-finished)))
        (:wait-finished
         (expect :finished :handshake)
         (unless (equalp body (finished-verify-data (schedule-server-handshake schedule) (conn-transcript connection)))
           (tls-alert "decrypt_error" "the server's Finished does not verify"))
         (add-to-transcript connection raw)
         (application-secrets schedule (conn-transcript connection))
         (when (conn-certificate-requested connection)
           ;; RFC 8446 §4.4.2: no certificate of this client's
           (let ((empty (handshake-message :certificate (certificate-message '()))))
             (add-to-transcript connection empty)
             (send-crypto connection :handshake empty)))
         (let ((finished (handshake-message :finished (finished-verify-data (schedule-client-handshake schedule)
                                                                            (conn-transcript connection)))))
           (add-to-transcript connection finished)
           (send-crypto connection :handshake finished))
         (setf (space-tx (conn-application connection)) (derive-packet-keys (schedule-client-application schedule))
               (space-rx (conn-application connection)) (derive-packet-keys (schedule-server-application schedule))
               (conn-tls-state connection) :connected
               (conn-state connection) :established)
         (note connection "the server's Finished verifies: connected to ~a, ALPN ~s"
               (conn-host connection) (conn-protocol connection)))
        (:connected
         (case type
           (:new-session-ticket nil)
           (t (tls-alert "unexpected_message" "a ~(~a~) after the handshake (RFC 9001 §6)" type))))))))
