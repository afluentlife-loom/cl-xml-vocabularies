;;;; quic/test/q6.lisp — Q6: what RFC 9000 requires that the first five
;;;; stages left out: Version Negotiation (RFC 9000 §6), the
;;;; anti-amplification limit (RFC 9000 §8.1), closing and draining (RFC 9000
;;;; §10.2), and MAX_STREAMS raised as streams are used (RFC 9000 §4.6); each
;;;; driven directly, and the first two against a real client too.

(in-package #:cl-selvedge-quic-test)

(defun long-header-datagram (version &key (size 1200) (dcid (random-octets 8)) (scid (random-octets 5)))
  "A datagram of SIZE octets beginning as a long-header packet of VERSION
(RFC 9000 §17.2) from SCID to DCID, the rest zeros."
  (let ((head (octets #xc0 (integer-octets version 4) (length dcid) dcid (length scid) scid)))
    (octets head (selvedge-quic::make-octets (max 0 (- size (length head)))))))

(defun check-version-negotiation ()
  (let* ((dcid (random-octets 8)) (scid (random-octets 5))
         (reply (selvedge-quic::version-negotiation-reply (long-header-datagram #x1a2a3a4a :dcid dcid :scid scid))))
    (check "RFC 9000 §6.1, RFC 9000 §17.2.1: a 1200-octet Initial of version 0x1a2a3a4a answered with Version Negotiation: version 0, the client's connection IDs swapped, listing version 1"
           (list 0 scid dcid '(1))
           (multiple-value-bind (header) (decode-packet-header reply)
             (list (getf header :version) (getf header :destination-connection-id)
                   (getf header :source-connection-id) (getf header :supported-version)))))
  (check "RFC 9000 §5.2.2, RFC 9000 §6.1: no Version Negotiation for a datagram under 1200 octets, for version 1, for a Version Negotiation packet (version 0), nor for a short header"
         '(nil nil nil nil)
         (list (selvedge-quic::version-negotiation-reply (long-header-datagram #x1a2a3a4a :size 1199))
               (selvedge-quic::version-negotiation-reply (long-header-datagram 1))
               (selvedge-quic::version-negotiation-reply (long-header-datagram 0))
               (selvedge-quic::version-negotiation-reply (octets #x40 (selvedge-quic::make-octets 1199)))))
  (let ((endpoint (start-endpoint :port 4442))
        (socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
        (buffer (selvedge-quic::make-octets 2048)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
           (let ((sent (long-header-datagram #x0a0a0a0a)))
             (sb-bsd-sockets:socket-send socket sent (length sent) :address (list #(127 0 0 1) 4442))
             (let ((got (sb-ext:with-timeout 2
                          (handler-case (multiple-value-bind (data length) (sb-bsd-sockets:socket-receive socket buffer nil)
                                          (declare (ignore data))
                                          (subseq buffer 0 length))
                            (sb-ext:timeout () nil)))))
               (check "RFC 9000 §6.1: the endpoint answers a datagram of version 0x0a0a0a0a over UDP with Version Negotiation listing 1, and opens no connection"
                      (list '(1) 0)
                      (list (and got (getf (decode-packet-header got) :supported-version))
                            (hash-table-count (endpoint-connections endpoint)))))))
      (sb-bsd-sockets:socket-close socket)
      (stop-endpoint endpoint))))

(defun check-initial-only (&key (port 4444))
  "Only an Initial begins a connection at a server endpoint (RFC 9000
§5.2.2): a version-1 Handshake or 0-RTT packet from an address it has no
connection for — a client whose connection it let go of after its closing
period (internal record of 2026-12-18 F3) — is dropped; an Initial from another address still
makes one, so the cell can see a connection made."
  (check "RFC 9000 §5.2.2 says it: a Handshake packet before any server response is ignored, and other packets dropped"
         '(t t)
         (let ((prose (section-prose 9000 "5.2.2")))
           (list (and (search "servers SHOULD ignore any such packets" prose) t)
                 (and (search "Servers MUST drop incoming packets under all other circumstances" prose) t))))
  (let ((endpoint (start-endpoint :port port)))
    (flet ((connections-after (first-octet)
             (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
                   (datagram (long-header-datagram 1)))
               (setf (aref datagram 0) first-octet)
               (unwind-protect
                    (progn (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
                           (sb-bsd-sockets:socket-send socket datagram (length datagram)
                                                       :address (list #(127 0 0 1) port))
                           (sleep 0.2)
                           (hash-table-count (endpoint-connections endpoint)))
                 (sb-bsd-sockets:socket-close socket)))))
      (unwind-protect
           (check "RFC 9000 §5.2.2: a 1200-octet version-1 Handshake packet (0xe0), then a 0-RTT one (0xd0), each from an address with no connection, make none; an Initial (0xc0) from a third makes one"
                  '(0 0 1)
                  (list (connections-after #xe0) (connections-after #xd0) (connections-after #xc0)))
        (stop-endpoint endpoint)))))

(defun check-amplification ()
  (let ((connection (application-connection)))
    (setf (selvedge-quic::conn-address-validated connection) nil
          (selvedge-quic::conn-bytes-received connection) 1000)
    (connection-write connection 0 (random-octets 20000))
    (let ((first (selvedge-quic::outgoing-datagrams connection :now 0)))
      (incf (selvedge-quic::conn-bytes-received connection) 1000)
      (let ((second (selvedge-quic::outgoing-datagrams connection :now 0)))
        (setf (selvedge-quic::conn-address-validated connection) t)
        (let ((third (selvedge-quic::outgoing-datagrams connection :now 0)))
          (check "RFC 9000 §8.1: before the address is validated, no more than three times what came: 1,000 octets received lets two datagrams of 1,200 go (3,000 allowed), 1,000 more three more (6,000 allowed, 2,400 gone); validated, the rest of the 20,000 goes"
                 (list 2 3 t)
                 (list (length first) (length second)
                       (> (reduce #'+ (append first second third) :key #'length) 20000))))))))

(defun check-amplification-live (&key (port 4443) (copies 36))
  "Network.framework handshaking with a server whose certificate chain (the
same certificate COPIES times, some 11,000 octets) makes its first flight
larger than three times the client's ClientHello datagrams (2,400 octets):
the limit must hold. (A chain of 20,000 octets holds too, but a packet of
it lost leaves Network.framework more out of order than it buffers, and it
closes with CRYPTO_BUFFER_EXCEEDED.) The limit must hold
the flight until a Handshake packet from the client validates its
address, and the handshake still complete."
  (if (not (mac-swift-p))
      (skip "the amplification limit live" "a Mac with swiftc only")
      (let* ((key (random-octets 32))
             (certificate (selvedge-quic::self-signed-certificate key))
             (endpoint (selvedge-quic::start-endpoint-with port #(127 0 0 1) (make-list copies :initial-element certificate)
                                                            key nil nil)))
        (unwind-protect
             (let* ((status (nth-value 2 (uiop:run-program (list (uiop:native-namestring (interop-client)) "127.0.0.1"
                                                                 (princ-to-string port))
                                                           :output nil :error-output nil :ignore-error-status t)))
                    (log (endpoint-log endpoint))
                    (validated (find-if (lambda (line) (search "address validated" line)) log))
                    (numbers (and validated
                                  (cl-ppcre:register-groups-bind (received sent) ("(\\d+) octets received, (\\d+) sent" validated)
                                    (list (parse-integer received) (parse-integer sent))))))
               (check (format nil "RFC 9000 §8.1: a first flight of ~:d octets of certificates held by the limit (the server says so), the address validated by the client's Handshake packet having sent no more than three times what came (~a), and Network.framework's handshake completing"
                              (* copies (length certificate)) (or validated "never validated"))
                      (list 0 t t)
                      (list status
                            (and (find-if (lambda (line) (search "anti-amplification" line)) log) t)
                            (and (= (length numbers) 2) (<= (second numbers) (* 3 (first numbers)))))))
          (stop-endpoint endpoint)))))

(defun check-closing ()
  (let* ((connection (application-connection))
         (keys (selvedge-quic::space-tx (selvedge-quic::conn-application connection)))
         (datagram (handler-case (progn (selvedge-quic::receive-stream-frame connection (stream-frame 1 (octets 1)))
                                        nil)
                     (quic-error (e) (selvedge-quic::close-with-error connection e :now 0)))))
    (check "RFC 9000 §10.2, RFC 9000 §19.19: an error found (STREAM data on stream 1, the server's, not open: STREAM_STATE_ERROR) answered with CONNECTION_CLOSE of its code, the connection closing three probe timeouts, nothing else sent"
           (list :connection-close "STREAM_STATE_ERROR" :closing t '())
           (let* ((frames (decode-frames (nth-value 1 (unprotect-packet keys datagram 9))))
                  (close (find :connection-close frames :key (lambda (f) (getf f :frame)))))
             (list (getf close :frame) (transport-error-name (getf close :error-code))
                   (selvedge-quic::conn-ending connection)
                   (> (selvedge-quic::conn-ending-until connection) 0)
                   (selvedge-quic::outgoing-datagrams connection :now 1)))))
  (let ((connection (application-connection)))
    (selvedge-quic::receive-packet-frames connection
                                          (list (list :frame :connection-close :type #x1c :error-code 0 :frame-type 0
                                                      :reason-phrase (octets))))
    (connection-write connection 0 (random-octets 100))
    (check "RFC 9000 §10.2.2: the client's CONNECTION_CLOSE puts the connection to draining: closed, and nothing more sent, even data written after"
           (list :draining t '())
           (list (selvedge-quic::conn-ending connection) (selvedge-quic::conn-closed connection)
                 (selvedge-quic::receive-datagram connection (octets #x40 (selvedge-quic::make-octets 40)) :now 0)))))

(defun check-max-streams ()
  (let ((connection (application-connection)))
    (setf (selvedge-quic::conn-stream-handler connection) nil)
    (dotimes (i 9) (selvedge-quic::receive-stream-frame connection (stream-frame (* 4 i) (octets 1))))
    (let ((raised (remove :max-streams (selvedge-quic::conn-control connection)
                          :key (lambda (f) (getf f :frame)) :test-not #'eq)))
      (check "RFC 9000 §4.6, RFC 9000 §19.11: the client's ninth bidirectional stream of the 16 allowed brings MAX_STREAMS of 25 (16 past it), and the 25th stream is then opened; on a connection never raised, the 17th is STREAM_LIMIT_ERROR"
             (list '(25) #x12 :none "STREAM_LIMIT_ERROR")
             (list (mapcar (lambda (f) (getf f :maximum-streams)) raised)
                   (getf (first raised) :type)
                   (error-name (lambda () (selvedge-quic::receive-stream-frame connection (stream-frame (* 4 24) (octets 1)))))
                   (let ((fresh (application-connection)))
                     (setf (selvedge-quic::conn-stream-handler fresh) nil)
                     (error-name (lambda () (selvedge-quic::receive-stream-frame fresh (stream-frame (* 4 16) (octets 1)))))))))))

(defun test-client-hello (share-group share)
  "A QUIC client's ClientHello message (RFC 8446 §4.1.2): TLS 1.3,
TLS_AES_128_GCM_SHA256, P-256 and x25519 supported, its one key share
SHARE for SHARE-GROUP, ECDSA P-256 signatures, ALPN \"selvedge\", and
transport parameters."
  (let ((u (lambda (v n) (selvedge-quic::uint v n)))
        (opaque (lambda (data n) (selvedge-quic::opaque data n))))
    (selvedge-quic:handshake-message
     :client-hello
     (octets (funcall u #x0303 2) (random-octets 32) (funcall opaque (octets) 1)
             (funcall opaque (funcall u #x1301 2) 2) (funcall opaque (octets 0) 1)
             (selvedge-quic::encode-extensions
              (list (cons :supported-versions (funcall opaque (funcall u #x0304 2) 1))
                    (cons :supported-groups (funcall opaque (octets (funcall u #x0017 2) (funcall u #x001d 2)) 2))
                    (cons :key-share (funcall opaque (octets (funcall u share-group 2) (funcall opaque share 2)) 2))
                    (cons :signature-algorithms (funcall opaque (funcall u #x0403 2) 2))
                    (cons :application-layer-protocol-negotiation (selvedge-quic::alpn-extension "selvedge"))
                    (cons :quic-transport-parameters
                          (encode-transport-parameters (list :initial-max-data 100000
                                                             :initial-source-connection-id (random-octets 8))))))))))

(defun check-hello-retry-quic ()
  (let* ((key (random-octets 32))
         (connection (make-connection :client-scid (random-octets 8) :original-dcid (random-octets 8)
                                      :certificate (selvedge-quic::self-signed-certificate key) :certificate-key key))
         (first (test-client-hello #x0017 (random-octets 65)))
         (second (test-client-hello #x001d (x25519-public-key (random-octets 32)))))
    (flet ((hand (message)
             (destructuring-bind (type body raw) (first (read-handshake-messages message))
               (selvedge-quic::tls-receive connection :initial type body raw)))
           (sent () (selvedge-quic::space-crypto-out (selvedge-quic::conn-initial connection))))
      (hand first)
      (let ((retry (sent)))
        (hand second)
        (check "RFC 8446 §4.1.4, RFC 9001 §4.1: a QUIC ClientHello taking x25519 but sharing only P-256 asked again by a HelloRetryRequest (the special Random, naming x25519), the first ClientHello's hash standing in the transcript; the second, with an x25519 share, answered with a ServerHello and the handshake going on"
               (list t #x001d :handshake t)
               (list (equalp (subseq retry 6 38) selvedge-quic::+hello-retry-request-random+)
                     (octets-integer (extension (getf (read-server-hello (subseq retry 4)) :extensions) :key-share))
                     (conn-state connection)
                     (equalp (subseq (selvedge-quic::conn-transcript connection) 0 36)
                             (selvedge-quic::message-hash first))))))
    (let ((again (make-connection :client-scid (random-octets 8) :original-dcid (random-octets 8))))
      (flet ((hand (message)
               (destructuring-bind (type body raw) (first (read-handshake-messages message))
                 (selvedge-quic::tls-receive again :initial type body raw))))
        (hand first)
        (check "RFC 8446 §4.1.4: a second ClientHello still without an x25519 share is illegal_parameter (a CRYPTO_ERROR, 0x100 plus the alert, 47)"
               (+ #x100 47)
               (handler-case (progn (hand first) :none)
                 (quic-error (e) (quic-error-code e))))))))

(defun run-q6 ()
  "Q6. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-version-negotiation #'check-initial-only #'check-amplification #'check-amplification-live
                      #'check-closing #'check-max-streams #'check-hello-retry-quic))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q6: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
