;;;; quic/src/endpoint.lisp — a UDP socket serving QUIC connections
;;;; (connection.lisp), one for each client address. SBCL's sockets; its
;;;; own system (selvedge-quic/endpoint), so the protocol itself depends on
;;;; nothing but ironclad. RFC 9000 §5.2 matches a datagram to its
;;;; connection by Destination Connection ID; this endpoint, which does not
;;;; yet migrate, matches by the client's address and port.

(in-package #:cl-selvedge-quic)

(defstruct (endpoint (:conc-name endpoint-))
  socket thread ticker (connections (make-hash-table :test 'equal)) (addresses (make-hash-table :test 'equal))
  (keys (make-hash-table :test 'eq))
  certificate certificate-key stream-handler datagram-handler (log '()) (lock (sb-thread:make-mutex :name "quic endpoint"))
  ;; the key of its connections' stateless reset tokens (RESET-TOKEN): kept
  ;; across restarts, a client of the endpoint before learns at once that
  ;; its connection is gone
  (reset-key (random-octets 32))
  ;; the application protocols its connections speak (RFC 9001 §8.1), in
  ;; preference: NIL is *ALPN* alone
  (alpn nil)
  ;; true for a client's endpoint (CONNECT-ENDPOINT): datagrams from an
  ;; address it has not connected to are dropped
  (client nil)
  ;; each new connection's READY-HANDLER and RESET-HANDLER (connection.lisp)
  (ready-handler nil) (reset-handler nil)
  ;; how many bidirectional streams each connection lets the client have
  ;; open past the highest it has opened (CONN-STREAM-ALLOWANCE): HTTP/3
  ;; asks for 100 (RFC 9114 §6.1)
  (max-streams 16)
  ;; true once STOP-ENDPOINT has begun: SERVE-ENDPOINT leaves at its next
  ;; return from the socket, whatever it returned (internal record of 2026-12-18)
  (stopping nil))

(defun endpoint-note (endpoint format &rest arguments)
  ;; recursively: it is called from within the endpoint's lock too (an
  ;; error in SEND-OR-CLOSE), where a plain mutex would refuse it
  (sb-thread:with-recursive-lock ((endpoint-lock endpoint))
    (push (apply #'format nil format arguments) (endpoint-log endpoint))))

(defun start-endpoint (&key (port 4433) (address #(127 0 0 1)) certificate-file key-file
                            stream-handler datagram-handler reset-key alpn ready-handler reset-handler
                            (max-streams 16))
  "Serve QUIC on UDP PORT at ADDRESS until STOP-ENDPOINT, each connection's
stream data handed to STREAM-HANDLER (as ECHO is), its datagrams to
DATAGRAM-HANDLER, speaking the first of ALPN's protocols a client offers
(a list; NIL is *ALPN* alone); READY-HANDLER and RESET-HANDLER each
connection's, as the connection takes them; MAX-STREAMS the bidirectional
streams a client may open at first, and past the highest it has opened
(RFC 9000 §4.6). Its certificate: the chain in the PEM CERTIFICATE-FILE
with the P-256 key in KEY-FILE (refused unless the key is the first
certificate's), so a client checks it as it checks any server's; else a
self-signed one made now, which a client must be told to accept. Return
the endpoint."
  (multiple-value-bind (chain key)
      (if certificate-file
          (let ((chain (read-certificate-chain certificate-file))
                (key (read-p256-private-key key-file)))
            (unless (equalp (nth-value 1 (certificate-public-key (first chain))) (ecdsa-p256-public-key key))
              (error "The key in ~a is not the one ~a's certificate names." key-file certificate-file))
            (values chain key))
          (let ((key (random-octets 32)))
            (values (list (self-signed-certificate key)) key)))
    (start-endpoint-with port address chain key stream-handler datagram-handler reset-key alpn
                         ready-handler reset-handler max-streams)))

(defun start-endpoint-with (port address chain key stream-handler datagram-handler
                            &optional reset-key alpn ready-handler reset-handler (max-streams 16))
  "START-ENDPOINT's work, its certificate CHAIN and P-256 KEY in hand.
RESET-KEY, 32 octets kept across restarts, makes its stateless reset
tokens (RFC 9000 §10.3); without one, a key made now."
  (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
         (endpoint (make-endpoint :socket socket :certificate-key key :alpn alpn
                                  :ready-handler ready-handler :reset-handler reset-handler :max-streams max-streams
                                  :stream-handler stream-handler :datagram-handler datagram-handler
                                  :certificate chain :reset-key (or reset-key (random-octets 32)))))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket address port)
    (setf (endpoint-thread endpoint)
          (sb-thread:make-thread (lambda () (serve-endpoint endpoint)) :name "selvedge-quic endpoint")
          (endpoint-ticker endpoint)
          (sb-thread:make-thread (lambda () (tick-endpoint endpoint)) :name "selvedge-quic endpoint timer"))
    endpoint))

(defun new-connection (endpoint key address port)
  "A connection for the client at ADDRESS and PORT, known by KEY: its
address kept to send to, and the connection's key to find it by."
  (let ((connection (make-connection :certificate (endpoint-certificate endpoint)
                                     :certificate-key (endpoint-certificate-key endpoint)
                                     :stream-handler (endpoint-stream-handler endpoint)
                                     :datagram-handler (endpoint-datagram-handler endpoint)
                                     :alpn (endpoint-alpn endpoint)
                                     :ready-handler (endpoint-ready-handler endpoint)
                                     :reset-handler (endpoint-reset-handler endpoint)
                                     :max-streams-bidi (endpoint-max-streams endpoint)
                                     :stream-allowance (endpoint-max-streams endpoint))))
    (setf (conn-reset-token connection) (reset-token (endpoint-reset-key endpoint) (conn-scid connection)))
    (setf (gethash key (endpoint-connections endpoint)) connection
          (gethash key (endpoint-addresses endpoint)) (list (copy-seq address) port)
          (gethash connection (endpoint-keys endpoint)) key)
    connection))

(defun serve-endpoint (endpoint)
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (socket (endpoint-socket endpoint)))
    (loop
      (multiple-value-bind (data length address port)
          (handler-case (sb-bsd-sockets:socket-receive socket buffer nil)
            (error () (return)))
        ;; STOP-ENDPOINT wakes this thread (a datagram of no octets to its
        ;; own address, then a shutdown), and closes the socket only once
        ;; this thread has left (internal record of 2026-12-18, internal record of 2026-12-19)
        (when (or (null data) (endpoint-stopping endpoint)) (return))
        (let* ((datagram (subseq buffer 0 (min length (length buffer))))
               (key (format nil "~{~d~^.~}:~d" (coerce address 'list) port)))
          (sb-thread:with-recursive-lock ((endpoint-lock endpoint))
            (let ((connection (gethash key (endpoint-connections endpoint))))
              (cond ;; a datagram of no octets holds no packet (RFC 9000
                    ;; §12.2: "Every QUIC packet that is coalesced into a
                    ;; single UDP datagram is separate and complete"): dropped,
                    ;; not read past its end; nor does a receive that failed
                    ;; on a live socket, which SBCL 2.6.9 for Windows returns
                    ;; as the length 4294967295 (recvfrom's -1), not a
                    ;; condition — the ICMP port-unreachable of a datagram
                    ;; this endpoint sent to a peer already gone
                    ;; (WSAECONNRESET): dropped, and the reading goes on
                    ;; (internal record of 2026-12-19 H6, H8)
                    ((not (<= 1 length (length buffer))))
                    ((and connection (conn-closed connection))
                     ;; RFC 9000 §10.2.1: closing, the close sent again;
                     ;; RFC 9000 §10.2.2: draining, nothing
                     (when (and (eq (conn-ending connection) :closing) (conn-close-datagram connection))
                       (ignore-errors (sb-bsd-sockets:socket-send socket (conn-close-datagram connection)
                                                                  (length (conn-close-datagram connection))
                                                                  :address (list address port)))))
                    (connection
                     (send-or-close endpoint key connection (lambda () (receive-datagram connection datagram))))
                    ;; a client's endpoint answers no one it has not
                    ;; connected to
                    ((endpoint-client endpoint))
                    ;; a short-header packet for a connection this endpoint
                    ;; does not have (one before a restart): a stateless
                    ;; reset, so the client knows now, not at its idle
                    ;; timeout (RFC 9000 §10.3)
                    ((not (logbitp 7 (aref datagram 0)))
                     (let ((reset (stateless-reset (endpoint-reset-key endpoint) datagram)))
                       (when reset
                         (endpoint-note endpoint "~a: no such connection: a stateless reset" key)
                         (ignore-errors (sb-bsd-sockets:socket-send socket reset (length reset)
                                                                    :address (list address port))))))
                    ;; a version this server does not speak: the versions it
                    ;; does (RFC 9000 §6.1), and no connection; a datagram
                    ;; too small to have opened one is dropped (RFC 9000
                    ;; §5.2.2)
                    ((/= 1 (octets-integer datagram :start 1 :end (min 5 (length datagram))))
                     (let ((reply (version-negotiation-reply datagram)))
                       (when reply
                         (endpoint-note endpoint "~a: version ~8,'0x: Version Negotiation" key
                                        (octets-integer datagram :start 1 :end 5))
                         (ignore-errors (sb-bsd-sockets:socket-send socket reply (length reply)
                                                                    :address (list address port))))))
                    ;; only an Initial begins a connection: a Handshake or
                    ;; 0-RTT packet from an address with none (one let go of
                    ;; after its closing period, RFC 9000 §10.2) is dropped,
                    ;; not made a connection of (RFC 9000 §5.2.2: "Clients
                    ;; are not able to send Handshake packets prior to
                    ;; receiving a server response, so servers SHOULD ignore
                    ;; any such packets. Servers MUST drop incoming packets
                    ;; under all other circumstances."; internal record of 2026-12-18 F3)
                    ((/= 0 (ldb (byte 2 4) (aref datagram 0))))
                    (t
                     (let ((connection (new-connection endpoint key address port)))
                       (send-or-close endpoint key connection
                                      (lambda () (receive-datagram connection datagram)))))))))))))

(defun send-or-close (endpoint key connection thunk)
  "Send the datagrams THUNK makes for CONNECTION to its client; a QUIC
error closes the connection."
  (destructuring-bind (address port) (gethash key (endpoint-addresses endpoint))
    (handler-case
        (unless (conn-closed connection)
          (dolist (reply (funcall thunk))
            (sb-bsd-sockets:socket-send (endpoint-socket endpoint) reply (length reply) :address (list address port))))
      (quic-error (e)
        (endpoint-note endpoint "~a: ~a" key e)
        (push (princ-to-string e) (conn-log connection))
        ;; RFC 9000 §10.2: the client told, not left to its idle timeout
        (let ((close (ignore-errors (close-with-error connection e))))
          (if close
              (ignore-errors (sb-bsd-sockets:socket-send (endpoint-socket endpoint) close (length close)
                                                         :address (list address port)))
              (setf (conn-closed connection) t))))
      (error (e)
        (endpoint-note endpoint "~a: not a QUIC error: ~a" key e)))))

(defun endpoint-send (endpoint connection thunk)
  "Run THUNK on CONNECTION, as from any thread, under the endpoint's lock,
and send what the connection then has to send: how an application writes
outside a handler (a change to tell a client of, say)."
  (sb-thread:with-recursive-lock ((endpoint-lock endpoint))
    (let ((key (gethash connection (endpoint-keys endpoint))))
      (when key
        (send-or-close endpoint key connection
                       (lambda () (funcall thunk) (outgoing-datagrams connection)))))))

(defun endpoint-peer (endpoint connection)
  "CONNECTION's client address, as \"host:port\"."
  (sb-thread:with-recursive-lock ((endpoint-lock endpoint))
    (gethash connection (endpoint-keys endpoint))))

(defun connect-endpoint (address port &key host alpn anchors (verify t) pin stream-handler datagram-handler reset-handler
                                         ready-handler (timeout 5))
  "A client's connection to the QUIC server at ADDRESS (an IPv4 address,
or a name to look up) and UDP PORT, on an endpoint of its own (port 0):
HOST its name for the certificate and server_name (ADDRESS when it is a
name), ALPN, ANCHORS, VERIFY and PIN as MAKE-CLIENT-CONNECTION takes them, its
stream data to STREAM-HANDLER, its datagrams to DATAGRAM-HANDLER, its
streams reset by the server to RESET-HANDLER; READY-HANDLER called once it
can first send 1-RTT data (connection.lisp). Waits up to TIMEOUT seconds
for the handshake. (values CONNECTION ENDPOINT): the connection's
CONN-STATE is :ESTABLISHED or :DONE once connected; otherwise it is closed,
CONN-CLOSE-REASON the server's word on it, or still not connected at
TIMEOUT. STOP-ENDPOINT lets go of it."
  (let* ((ip (if (stringp address)
                 (sb-bsd-sockets:host-ent-address (sb-bsd-sockets:get-host-by-name address))
                 address))
         (socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
         (endpoint (make-endpoint :socket socket :client t :alpn alpn
                                  :stream-handler stream-handler :datagram-handler datagram-handler))
         (key (format nil "~{~d~^.~}:~d" (coerce ip 'list) port))
         (connection (make-client-connection :host (or host (and (stringp address) address)) :alpn alpn
                                             :anchors anchors :verify verify :pin pin :stream-handler stream-handler
                                             :datagram-handler datagram-handler :reset-handler reset-handler)))
    (setf (conn-ready-handler connection) ready-handler)
    (sb-bsd-sockets:socket-bind socket #(0 0 0 0) 0)
    (setf (gethash key (endpoint-connections endpoint)) connection
          (gethash key (endpoint-addresses endpoint)) (list (copy-seq ip) port)
          (gethash connection (endpoint-keys endpoint)) key)
    (setf (endpoint-thread endpoint)
          (sb-thread:make-thread (lambda () (serve-endpoint endpoint)) :name "selvedge-quic client endpoint")
          (endpoint-ticker endpoint)
          (sb-thread:make-thread (lambda () (tick-endpoint endpoint)) :name "selvedge-quic client endpoint timer"))
    ;; the ClientHello
    (endpoint-send endpoint connection (lambda ()))
    (loop with until = (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
          until (or (member (conn-state connection) '(:established :done)) (conn-closed connection)
                    (> (get-internal-real-time) until))
          do (sleep 0.002))
    (values connection endpoint)))

(defun close-connection (endpoint connection code &optional (reason ""))
  "Close CONNECTION, from any thread, with the application's error CODE
and REASON: a CONNECTION_CLOSE of type 0x1d (RFC 9000 §10.2,
RFC 9000 §19.19), as an APPLICATION-ERROR signalled in a handler would."
  (endpoint-send endpoint connection
                 (lambda () (error 'application-error :code code :reason reason))))

(defun tick-endpoint (endpoint &key (interval 0.005))
  "Every INTERVAL seconds, each connection's loss detection timer
(recovery.lisp): what fires sends its probes and its data again. A
connection idle past its timeout is let go of, one closing or draining
once its three probe timeouts are past. It returns once ENDPOINT-STOPPING
is set, for STOP-ENDPOINT to join (internal record of 2026-12-21)."
  (loop
    (sleep interval)
    (when (endpoint-stopping endpoint) (return))
    (sb-thread:with-recursive-lock ((endpoint-lock endpoint))
      (let ((done '()))
        (loop for key being the hash-keys of (endpoint-connections endpoint) using (hash-value connection)
              do (let ((connection connection) (now (now-ms)))
                   (idle-out connection now)
                   (if (conn-closed connection)
                       ;; closing or draining, kept until its time is up
                       ;; (RFC 9000 §10.2); idle, let go of at once
                       (when (or (null (conn-ending-until connection)) (> now (conn-ending-until connection)))
                         (push key done))
                       (send-or-close endpoint key connection
                                      (lambda () (on-loss-detection-timeout connection now))))))
        (dolist (key done)
          (let ((connection (gethash key (endpoint-connections endpoint))))
            ;; its notes kept in the endpoint's log, so what happened to a
            ;; connection can still be read once it is gone
            (dolist (line (reverse (conn-log connection)))
              (push (format nil "~a: ~a" key line) (endpoint-log endpoint)))
            (remhash connection (endpoint-keys endpoint))
            (remhash key (endpoint-connections endpoint))
            (remhash key (endpoint-addresses endpoint))))))))

(defun stop-endpoint (endpoint)
  "Let go of ENDPOINT: its timer stopped, its reading thread woken and gone,
then its socket closed — in that order. Closed first, the descriptor is free
while the reader may still be in recvfrom on it, or about to be; the next
socket made takes the same number, and a recvfrom restarted after a signal
(SBCL's stop-the-world for a GC, under SA_RESTART) reads THAT socket: a
stopped endpoint's reader takes a datagram meant for a later one (internal record of 2026-12-18,
internal record of 2026-12-17 F1). SOCKET-SHUTDOWN of the input wakes a blocked recvfrom on
Linux, also on an unconnected UDP socket, where it reports ENOTCONN after
doing so; on Windows it does not (shutdown SD_RECEIVE woke 0 blocked
receives of 5, and each stop waited out its 2 s join: internal record of 2026-12-19 H3). So
first a datagram of no octets is sent to the endpoint's own address from a
socket made for it, which returns a blocked receive on both (Windows 5 of
5, 0 ms; internal record of 2026-12-19 H7) without a close under the reader; ENDPOINT-STOPPING
sends the woken reader out of SERVE-ENDPOINT.
The timer is never TERMINATE-THREADed: SBCL runs a termination on top of
whatever foreign call its thread is in, and the timer sends (SB-BSD-SOCKETS
mallocs and frees a sockaddr for each send to an address); unwound out of
malloc or free, it leaves libmalloc's lock to a dead thread, and the next
thread to take it aborts the process (internal record of 2026-12-21 F1). ENDPOINT-STOPPING sends
it out of TICK-ENDPOINT after its next sleep, and it is joined."
  (setf (endpoint-stopping endpoint) t)
  (let ((ticker (endpoint-ticker endpoint)))
    (when (and ticker (sb-thread:thread-alive-p ticker))
      (sb-thread:join-thread ticker :default nil :timeout 2)))
  (let ((socket (endpoint-socket endpoint))
        (thread (endpoint-thread endpoint)))
    (ignore-errors
      (multiple-value-bind (address port) (sb-bsd-sockets:socket-name socket)
        (let ((waker (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
          (unwind-protect
               (sb-bsd-sockets:socket-send waker (make-octets 0) 0
                                           ;; an endpoint bound to every address is reached at loopback
                                           :address (list (if (every #'zerop address) #(127 0 0 1) address) port))
            (sb-bsd-sockets:socket-close waker)))))
    (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :input))
    (when (and thread (sb-thread:thread-alive-p thread))
      (sb-thread:join-thread thread :default nil :timeout 2))
    (ignore-errors (sb-bsd-sockets:socket-close socket))
    ;; where a shutdown does not wake a receive, the close does
    (when (and thread (sb-thread:thread-alive-p thread))
      (sb-thread:join-thread thread :default nil :timeout 2))))
