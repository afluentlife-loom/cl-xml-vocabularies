;;;; http2/src/tls.lisp — a server's TLS 1.3 over TCP (RFC 8446), without
;;;; I/O: the record layer (RFC 8446 §5) around the handshake selvedge-quic
;;;; already speaks inside QUIC (quic/src/tls.lisp), so HTTP/2 can run over
;;;; it with ALPN "h2" (RFC 9113 §3.2). Records in (TLS-RECEIVE), the
;;;; application's octets out; the application's octets in (TLS-SEND),
;;;; records out (TLS-TAKE-OUTPUT).

(in-package #:cl-selvedge-http2)

(defparameter +tls-alerts+
  '((0 . "close_notify") (10 . "unexpected_message") (20 . "bad_record_mac") (22 . "record_overflow")
    (40 . "handshake_failure") (42 . "bad_certificate") (43 . "unsupported_certificate")
    (45 . "certificate_expired") (47 . "illegal_parameter") (48 . "unknown_ca")
    (50 . "decode_error") (51 . "decrypt_error")
    (70 . "protocol_version") (80 . "internal_error") (109 . "missing_extension")
    (120 . "no_application_protocol"))
  "RFC 8446 §6: the alerts this side sends or names.")

(define-condition tls-failure (error)
  ((alert :initarg :alert :reader tls-failure-alert)
   (reason :initarg :reason :reader tls-failure-reason))
  (:report (lambda (condition stream)
             (format stream "TLS ~a: ~a" (cdr (assoc (tls-failure-alert condition) +tls-alerts+))
                     (tls-failure-reason condition))))
  (:documentation "A TLS connection ended with a fatal alert (RFC 8446 §6.2)."))

(defun tls-fail (name control &rest arguments)
  (error 'tls-failure :alert (car (rassoc name +tls-alerts+ :test #'string=))
                      :reason (apply #'format nil control arguments)))

(defstruct (record-keys (:constructor %make-record-keys (secret key iv)))
  "One direction's protection (RFC 8446 §5.2, RFC 8446 §7.3): its traffic
secret, the key and IV from it, and the next record's sequence number."
  secret key iv (sequence 0))

(defun record-keys (secret)
  "RFC 8446 §7.3: the write key and IV of a traffic SECRET, for
TLS_AES_128_GCM_SHA256 16 and 12 octets."
  (%make-record-keys secret
                     (q:hkdf-expand-label secret "key" (octets) 16)
                     (q:hkdf-expand-label secret "iv" (octets) 12)))

(defun record-nonce (keys)
  "RFC 8446 §5.3: the IV with the record's 64-bit sequence number, padded to
its length, XORed in; the sequence number then moved on."
  (let ((nonce (copy-seq (record-keys-iv keys)))
        (sequence (q:integer-octets (record-keys-sequence keys) 12)))
    (incf (record-keys-sequence keys))
    (map-into nonce #'logxor nonce sequence)))

(defstruct (tls-session (:constructor %make-tls-session))
  "One side of a TLS 1.3 connection, a server's unless ROLE is :client. A
server's STATE is :start (awaiting the ClientHello), :wait-finished (its
flight sent), :connected or :closed; a client's :wait-server-hello,
:wait-encrypted-extensions, :wait-certificate, :wait-certificate-verify,
:wait-server-finished, then :connected or :closed. CERTIFICATES the chain (DER, the server's first) and
CERTIFICATE-KEY its P-256 private key; ALPN the protocols this side speaks,
in preference, and PROTOCOL the one agreed. RX and TX the record keys each
way, NIL while records are plaintext."
  (state :start)
  certificates
  certificate-key
  (alpn '("h2"))
  protocol
  (private-key (q::random-octets 32))
  (schedule (q::make-key-schedule))
  (transcript (octets))
  (input (octets))
  (handshake (octets))
  rx
  tx
  client-application
  ;; RFC 8446 §4.1.4: whether a HelloRetryRequest has been sent (only one is)
  (retried nil)
  ;; a client's (MAKE-TLS-CLIENT): ROLE :client; the HOST it means to reach
  ;; and the ANCHORS it trusts (VERIFY NIL trusts any server, for tests
  ;; only); the session ID it sent (RFC 8446 §D.4); the server's
  ;; certificate, read; whether the server asked for one (RFC 8446 §4.3.2)
  (role :server)
  host
  anchors
  (verify t)
  session-id
  server-certificate
  (certificate-requested nil)
  (output (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (log '()))

(defun make-tls-server (certificates certificate-key &key (alpn '("h2")))
  "A server's TLS session presenting CERTIFICATES (one DER, or a chain) with
CERTIFICATE-KEY, offering ALPN."
  (%make-tls-session :certificates (if (listp certificates) certificates (list certificates))
                     :certificate-key certificate-key :alpn alpn))

(defun write-record (session type content)
  "CONTENT of record TYPE (RFC 8446 §5.1: 20 change_cipher_spec, 21 alert,
22 handshake, 23 application_data) to send, in records of at most 2^14
octets: plaintext while there are no write keys, else protected
(RFC 8446 §5.2), the type inside and application_data outside."
  (let ((out (tls-session-output session))
        (keys (tls-session-tx session)))
    (flet ((put (octets) (loop for o across octets do (vector-push-extend o out))))
      (loop for start from 0 by 16384
            for end = (min (length content) (+ start 16384))
            do (let ((fragment (subseq content start end)))
                 (if (null keys)
                     (put (octets type #x03 #x03 (q:integer-octets (length fragment) 2) fragment))
                     (let* ((inner (octets fragment type))
                            (header (octets 23 #x03 #x03 (q:integer-octets (+ (length inner) 16) 2))))
                       (put header)
                       (put (q:aead-seal :aes-128-gcm (record-keys-key keys) (record-nonce keys) header inner)))))
            while (< end (length content))))))

(defun tls-note (session control &rest arguments)
  (push (apply #'format nil control arguments) (tls-session-log session)))

(defun on-client-hello (session body raw)
  "RFC 8446 §4.1.2's ClientHello answered: TLS 1.3, TLS_AES_128_GCM_SHA256,
x25519, ECDSA with P-256 and SHA-256, the first of this side's ALPN
protocols the client offers (RFC 7301 §3.2). The ServerHello in the
clear; a change_cipher_spec after it when the client sent a session ID
(RFC 8446 §D.4, the middlebox compatibility mode); then, protected, the
EncryptedExtensions, Certificate, CertificateVerify and Finished; and
this side's application keys from then (RFC 8446 §4.4.4)."
  (let* ((hello (handler-case (q:read-client-hello body)
                  (q:quic-error (e) (tls-fail "decode_error" "~a" (q:quic-error-reason e)))))
         (extensions (getf hello :extensions))
         (versions (q:extension extensions :supported-versions))
         (shares (and (q:extension extensions :key-share) (q::client-key-shares (q:extension extensions :key-share))))
         (share (cdr (assoc q::+x25519+ shares)))
         (schemes (and (q:extension extensions :signature-algorithms)
                       (q::read-uint16-list (q:extension extensions :signature-algorithms))))
         (offered (and (q:extension extensions :application-layer-protocol-negotiation)
                       (q::alpn-protocols (q:extension extensions :application-layer-protocol-negotiation))))
         (protocol (find-if (lambda (p) (member p offered :test #'string=)) (tls-session-alpn session))))
    (unless (and versions (member q::+tls13+ (q::client-supported-versions versions)))
      (tls-fail "protocol_version" "the client does not offer TLS 1.3"))
    (unless (member q::+tls-aes-128-gcm-sha256+ (getf hello :cipher-suites))
      (tls-fail "handshake_failure" "the client does not offer TLS_AES_128_GCM_SHA256"))
    (unless (member q::+ecdsa-secp256r1-sha256+ schemes)
      (tls-fail "handshake_failure" "the client does not take ecdsa_secp256r1_sha256"))
    (when (and offered (null protocol))
      (tls-fail "no_application_protocol" "the client offers ~s, not ~s" offered (tls-session-alpn session)))
    (unless share
      ;; RFC 8446 §4.1.4: asked again, once, for an x25519 share; the first
      ;; ClientHello then its hash in the transcript (RFC 8446 §4.4.1), and
      ;; the compatibility change_cipher_spec after this, the server's first
      ;; handshake message (RFC 8446 §D.4)
      (let ((groups (and (q:extension extensions :supported-groups)
                         (q::supported-groups (q:extension extensions :supported-groups)))))
        (cond ((tls-session-retried session)
               (tls-fail "illegal_parameter" "the second ClientHello has no x25519 key share either"))
              ((not (member q::+x25519+ groups))
               (tls-fail "handshake_failure" "the client does not take x25519"))
              (t
               (let ((retry (q::hello-retry-request (getf hello :legacy-session-id) q::+tls-aes-128-gcm-sha256+ q::+x25519+)))
                 (setf (tls-session-transcript session) (octets (q::message-hash raw) retry)
                       (tls-session-retried session) t)
                 (write-record session 22 retry)
                 (when (plusp (length (getf hello :legacy-session-id)))
                   (write-record session 20 (octets 1)))
                 (tls-note session "no x25519 key share: a HelloRetryRequest for one")
                 (return-from on-client-hello))))))
    (setf (tls-session-protocol session) protocol)
    (tls-note session "ClientHello: ALPN ~s, agreed ~s" offered protocol)
    (let ((schedule (tls-session-schedule session))
          (server-hello (q:handshake-message
                         :server-hello
                         (q:server-hello (q::random-octets 32) (getf hello :legacy-session-id) q::+tls-aes-128-gcm-sha256+
                                         (list (cons :key-share (q::server-key-share q::+x25519+ (q:x25519-public-key (tls-session-private-key session))))
                                               (cons :supported-versions (q::uint q::+tls13+ 2)))))))
      (setf (tls-session-transcript session) (octets (tls-session-transcript session) raw server-hello))
      (write-record session 22 server-hello)
      ;; the compatibility change_cipher_spec, unless it followed a
      ;; HelloRetryRequest already
      (when (and (plusp (length (getf hello :legacy-session-id))) (not (tls-session-retried session)))
        (write-record session 20 (octets 1)))
      (q:handshake-secrets schedule (q:x25519-shared-secret (tls-session-private-key session) share)
                           (tls-session-transcript session))
      (setf (tls-session-tx session) (record-keys (q:schedule-server-handshake schedule))
            (tls-session-rx session) (record-keys (q:schedule-client-handshake schedule)))
      (let* ((encrypted-extensions (q:handshake-message
                                    :encrypted-extensions
                                    (q::encrypted-extensions
                                     (and protocol (list (cons :application-layer-protocol-negotiation (q::alpn-extension protocol)))))))
             (certificate (q:handshake-message :certificate (q::certificate-message (tls-session-certificates session))))
             (verify (progn
                       (setf (tls-session-transcript session) (octets (tls-session-transcript session) encrypted-extensions certificate))
                       (q:handshake-message
                        :certificate-verify
                        (q::certificate-verify q::+ecdsa-secp256r1-sha256+
                                               (q:ecdsa-p256-sign (tls-session-certificate-key session)
                                                                  (q::certificate-verify-content (q::sha256 (tls-session-transcript session))))))))
             (finished (progn
                         (setf (tls-session-transcript session) (octets (tls-session-transcript session) verify))
                         (q:handshake-message :finished
                                              (q:finished-verify-data (q:schedule-server-handshake schedule)
                                                                      (tls-session-transcript session))))))
        (setf (tls-session-transcript session) (octets (tls-session-transcript session) finished))
        (write-record session 22 (octets encrypted-extensions certificate verify finished))
        (q:application-secrets schedule (tls-session-transcript session))
        (setf (tls-session-tx session) (record-keys (q:schedule-server-application schedule))
              (tls-session-client-application session) (q:schedule-client-application schedule)
              (tls-session-state session) :wait-finished)))))

(defun on-handshake-message (session type body raw)
  "One handshake message, as the state allows: the ClientHello first, then
the client's Finished (RFC 8446 §4.4.4), checked against the transcript,
after which the client's application keys read; once connected, a
KeyUpdate (RFC 8446 §4.6.3). Anything else is unexpected_message."
  (when (eq (tls-session-role session) :client)
    (return-from on-handshake-message (client-handshake-message session type body raw)))
  (case (tls-session-state session)
    (:start
     (unless (eq type :client-hello)
       (tls-fail "unexpected_message" "a ~(~a~) before the ClientHello" type))
     (on-client-hello session body raw))
    (:wait-finished
     (unless (eq type :finished)
       (tls-fail "unexpected_message" "a ~(~a~) where the client's Finished belongs" type))
     (unless (equalp body (q:finished-verify-data (q:schedule-client-handshake (tls-session-schedule session))
                                                  (tls-session-transcript session)))
       (tls-fail "decrypt_error" "the client's Finished does not verify"))
     (setf (tls-session-transcript session) (octets (tls-session-transcript session) raw)
           (tls-session-rx session) (record-keys (tls-session-client-application session))
           (tls-session-state session) :connected)
     (tls-note session "the client's Finished verifies"))
    (:connected
     (unless (eq type :key-update)
       (tls-fail "unexpected_message" "a ~(~a~) after the handshake" type))
     (unless (and (= (length body) 1) (<= (aref body 0) 1))
       (tls-fail "decode_error" "a KeyUpdate of ~d octets" (length body)))
     ;; RFC 8446 §7.2: the next secret from the current
     (flet ((next (keys) (record-keys (q:hkdf-expand-label (record-keys-secret keys) "traffic upd" (octets) 32))))
       (setf (tls-session-rx session) (next (tls-session-rx session)))
       (when (= (aref body 0) 1)
         ;; update_requested: answered with one not requesting, under the old keys
         (write-record session 22 (q:handshake-message :key-update (octets 0)))
         (setf (tls-session-tx session) (next (tls-session-tx session)))))
     (tls-note session "the client updated its keys"))
    (t (tls-fail "unexpected_message" "a ~(~a~) on a closed connection" type))))

(defun on-content (session type content application)
  "A record's content of TYPE: handshake octets gathered into messages (a
message may span records), an alert (RFC 8446 §6: close_notify answered
in kind and the connection closed, any other closing it), or application
data, only once connected, put on APPLICATION."
  (case type
    (22 (setf (tls-session-handshake session) (octets (tls-session-handshake session) content))
        (multiple-value-bind (messages next)
            (handler-case (q:read-handshake-messages (tls-session-handshake session))
              (q:quic-error (e) (tls-fail "decode_error" "~a" (q:quic-error-reason e))))
          (setf (tls-session-handshake session) (subseq (tls-session-handshake session) next))
          (loop for (message-type body raw) in messages
                do (on-handshake-message session message-type body raw))))
    (21 (unless (= (length content) 2)
          (tls-fail "decode_error" "an alert of ~d octets" (length content)))
        (let ((description (aref content 1)))
          (tls-note session "alert from the client: ~a" (or (cdr (assoc description +tls-alerts+)) description))
          (when (zerop description)
            (write-record session 21 (octets 1 0)))
          (setf (tls-session-state session) :closed)))
    (23 (unless (eq (tls-session-state session) :connected)
          (tls-fail "unexpected_message" "application data before the handshake ends"))
        (loop for o across content do (vector-push-extend o application)))
    (t (tls-fail "unexpected_message" "a record of type ~d" type))))

(defun read-record (session type record application)
  "One record of TYPE whose fragment is RECORD. A change_cipher_spec of 1
during the handshake is ignored (RFC 8446 §5); once there are read keys
every record must be application_data, opened and its inner type found
past the padding (RFC 8446 §5.2, RFC 8446 §5.4)."
  (cond ((= type 20)
         (unless (and (equalp record (octets 1)) (not (member (tls-session-state session) '(:connected :closed))))
           (tls-fail "unexpected_message" "a change_cipher_spec of ~a" record)))
        ((null (tls-session-rx session))
         (when (= type 23)
           (tls-fail "unexpected_message" "application data in the clear"))
         (on-content session type record application))
        (t
         (unless (= type 23)
           (tls-fail "unexpected_message" "a record of type ~d in the clear after the keys" type))
         (let* ((keys (tls-session-rx session))
                (header (octets 23 #x03 #x03 (q:integer-octets (length record) 2)))
                (inner (q:aead-open :aes-128-gcm (record-keys-key keys) (record-nonce keys) header record)))
           (unless inner
             (tls-fail "bad_record_mac" "a record that does not authenticate"))
           (let ((end (position 0 inner :from-end t :test-not #'eql)))
             (unless end
               (tls-fail "unexpected_message" "a record of nothing but padding"))
             (on-content session (aref inner end) (subseq inner 0 end) application))))))

(defun tls-receive (session octets)
  "OCTETS read from the client: each whole record taken (RFC 8446 §5.1, one
over 2^14 octets and its expansion a record_overflow); the application
data they held returned. A fatal error sends its alert, protected once
there are keys, and closes the session (TLS-SESSION-STATE :closed)."
  (let ((application (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (unless (eq (tls-session-state session) :closed)
      (setf (tls-session-input session) (octets (tls-session-input session) octets))
      (handler-case
          (loop
            (let ((input (tls-session-input session)))
              (when (or (< (length input) 5) (eq (tls-session-state session) :closed)) (return))
              (let ((type (aref input 0))
                    (length (q:octets-integer input :start 3 :end 5)))
                (when (> length (+ 16384 256))
                  (tls-fail "record_overflow" "a record of ~d octets" length))
                (when (< (length input) (+ 5 length)) (return))
                (setf (tls-session-input session) (subseq input (+ 5 length)))
                (read-record session type (subseq input 5 (+ 5 length)) application))))
        (tls-failure (e)
          (tls-note session "~a" e)
          (write-record session 21 (octets 2 (tls-failure-alert e)))
          (setf (tls-session-state session) :closed))))
    (coerce application 'octets)))

(defun tls-send (session octets)
  "OCTETS of the application's to send, protected under this side's
application keys, which it has once its Finished is sent (RFC 8446 §4.4.4
lets a server send then)."
  (unless (if (eq (tls-session-role session) :client)
              (eq (tls-session-state session) :connected)
              (member (tls-session-state session) '(:wait-finished :connected)))
    (error "No application data before the handshake, nor after the close."))
  (when (plusp (length octets))
    (write-record session 23 octets)))

(defun tls-take-output (session)
  "The octets to write to the client since last taken."
  (let* ((output (tls-session-output session))
         (octets (coerce output 'octets)))
    (setf (fill-pointer output) 0)
    octets))

(defun tls-close (session)
  "RFC 8446 §6.1: close_notify sent, nothing more written."
  (unless (eq (tls-session-state session) :closed)
    (write-record session 21 (octets 1 0))
    (setf (tls-session-state session) :closed)))

(defparameter +client-signature-schemes+
  '(#x0403 #x0503 #x0804 #x0805 #x0806 #x0401 #x0501 #x0601)
  "RFC 8446 §4.2.3: the signatures a client takes, in preference: ECDSA on
P-256 and P-384, RSASSA-PSS with an rsaEncryption key (SHA-256, -384,
-512), and, for certificates only (RFC 8446 §4.2.3 lets them be listed
here), RSASSA-PKCS1-v1_5.")

(defun client-hello (session)
  "RFC 8446 §4.1.2: the client's ClientHello, as a whole message: TLS 1.3,
TLS_AES_128_GCM_SHA256, a 32-octet session ID (the middlebox compatibility
mode, RFC 8446 §D.4), the host by server_name (RFC 6066 §3, never an IP
address), x25519 supported and shared, the signatures it takes, and
ALPN's protocols in preference."
  (flet ((u (v n) (q::uint v n))
         (opaque (data n) (q::opaque data n)))
    (let ((host (tls-session-host session))
          (public (q:x25519-public-key (tls-session-private-key session))))
      (q:handshake-message
       :client-hello
       (octets (u #x0303 2) (q::random-octets 32) (opaque (tls-session-session-id session) 1)
               (opaque (u q::+tls-aes-128-gcm-sha256+ 2) 2) (opaque (octets 0) 1)
               (q::encode-extensions
                (append
                 (and host (not (q::ip-literal host))
                      (list (cons :server-name (opaque (octets 0 (opaque (string-octets host) 2)) 2))))
                 (list (cons :supported-versions (opaque (u q::+tls13+ 2) 1))
                       (cons :supported-groups (opaque (u q::+x25519+ 2) 2))
                       (cons :key-share (opaque (octets (u q::+x25519+ 2) (opaque public 2)) 2))
                       (cons :signature-algorithms
                             (opaque (apply #'octets (mapcar (lambda (s) (u s 2)) +client-signature-schemes+)) 2)))
                 (and (tls-session-alpn session)
                      (list (cons :application-layer-protocol-negotiation
                                  (opaque (apply #'octets (mapcar (lambda (p) (opaque (string-octets p) 1))
                                                                  (tls-session-alpn session)))
                                          2)))))))))))

(defun make-tls-client (host &key anchors (alpn '("h2")) (verify t))
  "A client's TLS session to HOST, trusting ANCHORS (as
selvedge-quic's LOAD-TRUST-ANCHORS reads them; the system's when NIL),
offering ALPN; its ClientHello already to send. VERIFY NIL takes any
server's certificate, for tests against a server of its own only."
  (let ((session (%make-tls-session :role :client :host host :alpn alpn :verify verify
                                    :anchors (and verify (or anchors (q::load-trust-anchors)))
                                    :session-id (q::random-octets 32)
                                    :state :wait-server-hello)))
    (let ((hello (client-hello session)))
      (setf (tls-session-transcript session) hello)
      (write-record session 22 hello))
    session))

(defun server-signature-valid-p (certificate scheme content signature)
  "RFC 8446 §4.4.3: does SIGNATURE, of SCHEME, sign CONTENT under the
server's CERTIFICATE's key? selvedge-quic's check, which its client shares."
  (q:certificate-signature-valid-p certificate scheme content signature))

(defun client-handshake-message (session type body raw)
  "A client's handshake, one message at a time (RFC 8446 §2, Figure 1):
the ServerHello (TLS 1.3, its cipher, its x25519 share, the session ID
echoed; a HelloRetryRequest refused, the only share this client sends
being the only one it has); the EncryptedExtensions (the protocol ALPN
agreed, one this client offered); a CertificateRequest noted; the
Certificate, its chain trusted for HOST (selvedge-quic's VERIFY-CHAIN, its
alert the session's); the CertificateVerify, the server's key signing the
transcript (RFC 8446 §4.4.3); the server's Finished checked
(RFC 8446 §4.4.4), and the client's flight sent: a change_cipher_spec, an empty
Certificate when one was asked for, its Finished. Once connected,
NewSessionTicket ignored and KeyUpdate taken as a server takes it."
  (flet ((expect (wanted)
           (unless (eq type wanted)
             (tls-fail "unexpected_message" "a ~(~a~) where a ~(~a~) belongs" type wanted)))
         (add (&rest messages)
           (setf (tls-session-transcript session) (apply #'octets (tls-session-transcript session) messages))))
    (let ((schedule (tls-session-schedule session)))
      (ecase (tls-session-state session)
        (:wait-server-hello
         (expect :server-hello)
         (let* ((hello (handler-case (q:read-server-hello body)
                         (q:quic-error (e) (tls-fail "decode_error" "~a" (q:quic-error-reason e)))))
                (extensions (getf hello :extensions))
                (versions (q:extension extensions :supported-versions))
                (share (q:extension extensions :key-share)))
           (when (equalp (getf hello :random) q::+hello-retry-request-random+)
             (tls-fail "illegal_parameter" "a HelloRetryRequest, though this client sent the x25519 share it asks for"))
           (unless (and versions (= (q:octets-integer versions) q::+tls13+))
             (tls-fail "protocol_version" "the server did not choose TLS 1.3"))
           (unless (= (getf hello :cipher-suite) q::+tls-aes-128-gcm-sha256+)
             (tls-fail "illegal_parameter" "the server chose a cipher suite this client did not offer"))
           (unless (equalp (getf hello :legacy-session-id-echo) (tls-session-session-id session))
             (tls-fail "illegal_parameter" "the session ID not echoed (RFC 8446 §4.1.3)"))
           (unless (and share (>= (length share) 4) (= (q:octets-integer share :start 0 :end 2) q::+x25519+))
             (tls-fail "illegal_parameter" "no x25519 key share from the server"))
           (add raw)
           (q:handshake-secrets schedule
                                (q:x25519-shared-secret (tls-session-private-key session)
                                                        (subseq share 4 (+ 4 (q:octets-integer share :start 2 :end 4))))
                                (tls-session-transcript session))
           (setf (tls-session-rx session) (record-keys (q:schedule-server-handshake schedule))
                 (tls-session-state session) :wait-encrypted-extensions)))
        (:wait-encrypted-extensions
         (expect :encrypted-extensions)
         (let* ((extensions (handler-case (q::read-encrypted-extensions body)
                              (q:quic-error (e) (tls-fail "decode_error" "~a" (q:quic-error-reason e)))))
                (alpn (q:extension extensions :application-layer-protocol-negotiation))
                (chosen (and alpn (first (q::alpn-protocols alpn)))))
           (when (and chosen (not (member chosen (tls-session-alpn session) :test #'string=)))
             (tls-fail "illegal_parameter" "the server chose ~s, which this client did not offer" chosen))
           (setf (tls-session-protocol session) chosen)
           (add raw)
           (setf (tls-session-state session) :wait-certificate)))
        (:wait-certificate
         (cond ((eq type :certificate-request)
                (add raw)
                (setf (tls-session-certificate-requested session) t))
               (t
                (expect :certificate)
                (let ((chain (handler-case (q::read-certificate-message body)
                               (q:quic-error (e) (tls-fail "decode_error" "~a" (q:quic-error-reason e))))))
                  (when (null chain)
                    (tls-fail "decode_error" "no certificate from the server (RFC 8446 §4.4.2.4)"))
                  (handler-case
                      (progn
                        (when (tls-session-verify session)
                          (q::verify-chain chain (tls-session-anchors session) :host (tls-session-host session)))
                        (setf (tls-session-server-certificate session) (q::parse-certificate (first chain))))
                    (q::pki-error (e) (tls-fail (q::pki-error-alert e) "~a" (q::pki-error-reason e))))
                  (add raw)
                  (setf (tls-session-state session) :wait-certificate-verify)))))
        (:wait-certificate-verify
         (expect :certificate-verify)
         (let ((verify (handler-case (q::read-certificate-verify body)
                         (q:quic-error (e) (tls-fail "decode_error" "~a" (q:quic-error-reason e))))))
           (unless (server-signature-valid-p (tls-session-server-certificate session) (getf verify :algorithm)
                                             (q::certificate-verify-content (q::sha256 (tls-session-transcript session)))
                                             (getf verify :signature))
             (tls-fail "decrypt_error" "the server's CertificateVerify does not verify (scheme ~4,'0x)" (getf verify :algorithm)))
           (add raw)
           (setf (tls-session-state session) :wait-server-finished)))
        (:wait-server-finished
         (expect :finished)
         (unless (equalp body (q:finished-verify-data (q:schedule-server-handshake schedule) (tls-session-transcript session)))
           (tls-fail "decrypt_error" "the server's Finished does not verify"))
         (add raw)
         (q:application-secrets schedule (tls-session-transcript session))
         (let ((server-application (q:schedule-server-application schedule))
               (handshake-keys (record-keys (q:schedule-client-handshake schedule))))
           ;; RFC 8446 §D.4: a change_cipher_spec, in the clear, before the
           ;; client's first protected record
           (setf (tls-session-tx session) nil)
           (write-record session 20 (octets 1))
           (setf (tls-session-tx session) handshake-keys)
           (when (tls-session-certificate-requested session)
             ;; RFC 8446 §4.4.2: no certificate of this client's
             (let ((empty (q:handshake-message :certificate (q::certificate-message '()))))
               (add empty)
               (write-record session 22 empty)))
           (let ((finished (q:handshake-message :finished (q:finished-verify-data (q:schedule-client-handshake schedule)
                                                                                 (tls-session-transcript session)))))
             (add finished)
             (write-record session 22 finished))
           (setf (tls-session-tx session) (record-keys (q:schedule-client-application schedule))
                 (tls-session-rx session) (record-keys server-application)
                 (tls-session-state session) :connected)
           (tls-note session "connected to ~a, ALPN ~s" (tls-session-host session) (tls-session-protocol session))))
        (:connected
         (case type
           (:new-session-ticket nil)
           (:key-update
            (unless (and (= (length body) 1) (<= (aref body 0) 1))
              (tls-fail "decode_error" "a KeyUpdate of ~d octets" (length body)))
            (flet ((next (keys) (record-keys (q:hkdf-expand-label (record-keys-secret keys) "traffic upd" (octets) 32))))
              (setf (tls-session-rx session) (next (tls-session-rx session)))
              (when (= (aref body 0) 1)
                (write-record session 22 (q:handshake-message :key-update (octets 0)))
                (setf (tls-session-tx session) (next (tls-session-tx session))))))
           (t (tls-fail "unexpected_message" "a ~(~a~) after the handshake" type))))))))
