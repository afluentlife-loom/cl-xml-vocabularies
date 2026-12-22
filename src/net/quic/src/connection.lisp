;;;; quic/src/connection.lisp — one side of one QUIC connection, a server's or
;;;; (client.lisp) a client's, through its handshake, as RFC 9001 runs TLS over QUIC: datagrams in,
;;;; datagrams out, no sockets (endpoint.lisp has those), so it can be
;;;; driven by a test as well as by the network.
;;;;
;;;; Q3's subset: the client's Initial packets carry its ClientHello; the
;;;; server answers with an Initial packet (its ServerHello) and Handshake
;;;; packets (EncryptedExtensions, Certificate, CertificateVerify,
;;;; Finished), each in CRYPTO frames at its encryption level (RFC 9001 §4.1.4);
;;;; the client's Finished in a Handshake packet confirms the handshake,
;;;; and the server says so with HANDSHAKE_DONE in a 1-RTT packet (§4.1.2).
;;;; Every ack-eliciting packet is acknowledged. Not yet (Q4): streams,
;;;; loss recovery, retransmission, key updates, connection migration.

(in-package #:cl-selvedge-quic)

(defparameter *alpn* "selvedge"
  "The application protocol this server speaks (RFC 9001 §8.1 requires
one).")

(defparameter *stream-window* 262144
  "How far past what the application has taken the client may send on a
stream (RFC 9000 §4.1): its initial limit, and each update's.")

(defparameter *connection-window* 1048576
  "The same for all the connection's streams together.")

(defstruct (pn-space (:conc-name space-) (:constructor make-space))
  "One packet number space (RFC 9000 §12.3): its keys each way, the next
packet number to send, the packet numbers received, and the CRYPTO stream
each way at its encryption level."
  rx tx (next-pn 0) (received '()) largest (ack-needed nil)
  (crypto-in (make-hash-table)) (crypto-in-offset 0) (crypto-in-data (make-octets 0))
  (crypto-out (make-octets 0)) (crypto-out-offset 0)
  ;; recovery (recovery.lisp, RFC 9002 §A.1): the packets sent and not yet
  ;; acknowledged or lost, by number; the largest acknowledged; when the
  ;; next packet is lost by time; when the last ack-eliciting packet was
  ;; sent; the frames of lost packets, to send again first
  (sent (make-hash-table)) largest-acked loss-time last-ack-eliciting (retransmit '()))

(defstruct (connection (:conc-name conn-))
  "One side of a connection: a server's, or (ROLE :CLIENT, client.lisp) a
client's. Where a slot names the client, it is the peer's on either."
  original-dcid (scid (random-octets 8)) client-scid
  (initial (make-space)) (handshake (make-space)) (application (make-space))
  (transcript (make-octets 0)) (schedule (make-key-schedule))
  (private-key (random-octets 32)) certificate certificate-key
  client-parameters state (log '()) closed
  ;; streams by ID (streams.lisp); the application's handler of data in
  ;; order, (lambda (connection stream-id octets finished)); the control
  ;; frames owed (RESET_STREAM, MAX_DATA, MAX_STREAM_DATA, the BLOCKED
  ;; frames)
  (streams (make-hash-table)) stream-handler (control '())
  ;; connection flow control (RFC 9000 §4.1): the limit announced to the
  ;; client and what it has used of it, the client's limit and what this
  ;; side has used of that, and whether a DATA_BLOCKED is owed at it
  (receive-max-data *connection-window*) (received-data 0)
  (send-max-data 0) (sent-data 0) (data-blocked-at nil)
  ;; RFC 9221: the application's handler of datagrams, (lambda (connection
  ;; octets)), and the datagrams waiting to go
  datagram-handler (datagrams '())
  ;; called with the connection when the client closes it, or it idles out
  close-handler
  ;; when a packet last came from the client (RFC 9000 §10.1)
  last-received
  ;; recovery (recovery.lisp): the RTT estimate, and how many probe
  ;; timeouts in a row
  (rtt (make-rtt)) (pto-count 0)
  ;; congestion control (RFC 9002 §7), made when first wanted (CONGESTION-OF)
  (congestion nil)
  ;; key updates (§6): the key phase each way, the receive keys of the phase
  ;; before (§6.5: for packets that come late), the packet number the current
  ;; receive phase began at, whether this server's own update awaits the
  ;; client's answer (§6.1), and how many updates there have been
  (tx-phase 0) (rx-phase 0) (rx-previous nil) (rx-phase-start 0) (update-pending nil) (key-updates 0)
  ;; RFC 9000 §10.3: the stateless reset token of this server's connection
  ;; ID, given the client in its transport parameters (RESET-TOKEN)
  (reset-token nil)
  ;; RFC 9000 §8.1: the octets received from the client and sent to it, and
  ;; whether its address is validated (a Handshake packet from it
  ;; processed); until it is, no more than three times as many go as came
  (bytes-received 0) (bytes-sent 0) (address-validated nil)
  ;; RFC 9000 §4.6: how many bidirectional and unidirectional streams the
  ;; client may open in all, raised by MAX_STREAMS as it opens them; and
  ;; STREAM-ALLOWANCE, the bidirectional limit at first and how far past
  ;; the highest opened each raise puts it (an endpoint's MAX-STREAMS)
  (max-streams-bidi 16) (max-streams-uni 16) (stream-allowance 16)
  ;; RFC 9000 §10.2: once closed, :CLOSING (this side sent CONNECTION_CLOSE,
  ;; CLOSE-DATAGRAM, and sends it again to what comes) or :DRAINING (the
  ;; client sent it; nothing more goes), until ENDING-UNTIL (three probe
  ;; timeouts on), when the connection is let go of
  (ending nil) (ending-until nil) (close-datagram nil)
  ;; RFC 8446 §4.1.4: whether a HelloRetryRequest has been sent (only one is)
  (retried nil)
  ;; which side this is, :SERVER or :CLIENT (client.lisp). On a client,
  ;; ORIGINAL-DCID is the Destination Connection ID of its first Initial,
  ;; CLIENT-SCID the peer's connection ID it sends to (the server's, once
  ;; PEER-CID-LEARNED from its first Initial, RFC 9000 §7.2), and
  ;; CLIENT-PARAMETERS the server's transport parameters
  (role :server) (peer-cid-learned nil)
  ;; RFC 9001 §8.1: the application protocols this side speaks, in
  ;; preference (NIL: *ALPN* alone), and the one agreed
  (alpn nil) (protocol nil)
  ;; what the application keeps on the connection (an HTTP/3 session, say)
  (application-state nil)
  ;; the peer's CONNECTION_CLOSE (RFC 9000 §19.19), as (:code :frame-type
  ;; :application :reason), once it has come
  (close-reason nil)
  ;; called (lambda (connection stream-id code)) when the peer resets a
  ;; stream (RFC 9000 §19.4)
  (reset-handler nil)
  ;; RFC 9000 §4.6: the streams this side may open, from the peer's
  ;; initial_max_streams_* raised by its MAX_STREAMS, and how many of each
  ;; it has opened
  (peer-max-streams-bidi nil) (peer-max-streams-uni nil) (opened-bidi 0) (opened-uni 0)
  ;; a client's handshake (client.lisp): its state, the server's name and
  ;; the anchors its chain must reach (VERIFY NIL takes any certificate, for
  ;; tests against a server of its own), the server's certificate parsed,
  ;; and whether a CertificateRequest came; PIN, the SHA-256 of the one
  ;; certificate it takes instead of a chain (MAKE-CLIENT-CONNECTION)
  (tls-state nil) (host nil) (anchors nil) (verify t) (server-certificate nil) (certificate-requested nil)
  (pin nil)
  ;; the order streams' data goes in: NIL, each stream as the table holds
  ;; them; else (lambda (stream-ids last)), the ID of those with data to
  ;; send to take a frame from next, LAST the one a frame came from before
  ;; (HTTP/3's priorities, RFC 9218 §10)
  (scheduler nil) (last-scheduled nil)
  ;; called once, (lambda (connection)), when this side may first send
  ;; 1-RTT data, and not again: how an application protocol sends what it
  ;; must as soon as the transport can (HTTP/3's SETTINGS, RFC 9114 §7.2.4.2)
  (ready-handler nil))

(defun conn-space (connection level)
  (ecase level
    (:initial (conn-initial connection))
    (:handshake (conn-handshake connection))
    (:application (conn-application connection))))

(defun note (connection format &rest arguments)
  (push (apply #'format nil format arguments) (conn-log connection)))

;;; ── Receiving ───────────────────────────────────────────────────────

(defun packet-level (type)
  (ecase type (:initial :initial) (:handshake :handshake) (:1-rtt :application) ((:0-rtt :retry :version-negotiation) nil)))

(defvar *now* nil
  "The time, in milliseconds, while a datagram is taken or a timer fires:
when packets are sent, for recovery (recovery.lisp). NIL is the clock's.")

(defvar *ack-only* nil
  "True while the congestion window is full (RFC 9002 §7): a packet then
carries only an ACK, which is not in flight and so is never held.")

(defun receive-datagram (connection datagram &key (now (now-ms)))
  "Take DATAGRAM from the client at NOW: each packet in it unprotected, its
frames acted on. Return the datagrams to send back."
  (let ((*now* now))
    (setf (conn-last-received connection) now)
    (incf (conn-bytes-received connection) (length datagram))
    (dolist (packet (datagram-packets datagram :dcid-length 8))
      (destructuring-bind (type start pn-offset end) packet
        (let ((level (packet-level type)))
          (when (and level pn-offset)
            (when (and (eq level :initial) (null (conn-original-dcid connection)))
              (start-connection connection (subseq datagram start end)))
            ;; RFC 9000 §7.2: a client sends to the Source Connection ID of
            ;; the server's first Initial from then on
            (when (and (eq level :initial) (eq (conn-role connection) :client) (not (conn-peer-cid-learned connection)))
              (setf (conn-client-scid connection)
                    (getf (decode-layout (before-packet-number :initial) (subseq datagram start end)) :source-connection-id)
                    (conn-peer-cid-learned connection) t))
            (receive-packet connection level (subseq datagram start end) (- pn-offset start))))))
    (when (conn-closed connection) (return-from receive-datagram '()))
    (outgoing-datagrams connection :now now)))

(defun start-connection (connection first-initial)
  "The client's first Initial: its Destination Connection ID makes the
Initial keys (§5.2), its Source Connection ID is where this server sends."
  (let ((fields (decode-layout (before-packet-number :initial) first-initial)))
    (setf (conn-original-dcid connection) (getf fields :destination-connection-id)
          (conn-client-scid connection) (getf fields :source-connection-id))
    (multiple-value-bind (initial client server) (initial-secrets (conn-original-dcid connection))
      (declare (ignore initial))
      (setf (space-rx (conn-initial connection)) (derive-packet-keys client)
            (space-tx (conn-initial connection)) (derive-packet-keys server)))
    (note connection "Initial keys from DCID ~a" (octets-hex (conn-original-dcid connection)))))

(defun commit-key-update (connection keys first)
  "§6.2, §6.3: a packet from FIRST on opened under the next receive KEYS: the
receive phase moves on, the keys before kept for packets that come late
(§6.5); if this server did not begin the update, the client did, and its
send keys move on too (§6.2: in answer); if it did, this is the answer."
  (let ((space (conn-application connection)))
    (setf (conn-rx-previous connection) (space-rx space)
          (space-rx space) keys
          (conn-rx-phase connection) (logxor 1 (conn-rx-phase connection))
          (conn-rx-phase-start connection) first)
    (if (= (conn-tx-phase connection) (conn-rx-phase connection))
        (setf (conn-update-pending connection) nil)
        (setf (space-tx space) (next-packet-keys (space-tx space))
              (conn-tx-phase connection) (conn-rx-phase connection)))
    (incf (conn-key-updates connection))
    (note connection "key update ~d: phase ~d from packet ~d" (conn-key-updates connection)
          (conn-rx-phase connection) first)))

(defun initiate-key-update (connection)
  "§6.1: this server begins a key update: its send keys and key phase move
on, and the client answers by moving its own. Only once the handshake is
confirmed, and not while an update of its own still awaits the client's
answer (§6.1, §6.5). True when it began one."
  (when (and (eq (conn-state connection) :done) (not (conn-update-pending connection)))
    (let ((space (conn-application connection)))
      (setf (space-tx space) (next-packet-keys (space-tx space))
            (conn-tx-phase connection) (logxor 1 (conn-tx-phase connection))
            (conn-update-pending connection) t)
      (note connection "key update begun: sending in phase ~d" (conn-tx-phase connection))
      t)))

(defun open-1rtt-packet (connection packet pn-offset)
  "A 1-RTT packet opened under the keys its Key Phase bit names (§6.3):
the current phase's; the phase before's for a packet sent before the current
phase began (§6.5); else the next phase's, which, if they open it, is the
client's key update or its answer to this server's (COMMIT-KEY-UPDATE).
(values HEADER PAYLOAD PACKET-NUMBER), or NIL."
  (let* ((space (conn-application connection))
         (keys (space-rx space))
         (largest (space-largest space)))
    (when (= (packet-key-phase keys packet pn-offset) (conn-rx-phase connection))
      (return-from open-1rtt-packet (unprotect-packet keys packet pn-offset :largest-pn largest)))
    (when (conn-rx-previous connection)
      (multiple-value-bind (header payload number)
          (unprotect-packet (conn-rx-previous connection) packet pn-offset :largest-pn largest)
        (when (and payload (< number (conn-rx-phase-start connection)))
          (return-from open-1rtt-packet (values header payload number)))))
    (let ((next (next-packet-keys keys)))
      (multiple-value-bind (header payload number) (unprotect-packet next packet pn-offset :largest-pn largest)
        (when payload
          (commit-key-update connection next number)
          (values header payload number))))))

(defun receive-packet (connection level packet pn-offset)
  (let* ((space (conn-space connection level))
         (keys (space-rx space)))
    (unless keys
      (note connection "a ~(~a~) packet before its keys: dropped" level)
      (return-from receive-packet))
    (multiple-value-bind (header payload number)
        (if (eq level :application)
            (open-1rtt-packet connection packet pn-offset)
            (unprotect-packet keys packet pn-offset :largest-pn (space-largest space)))
      (declare (ignore header))
      (unless payload
        (note connection "a ~(~a~) packet that does not authenticate: dropped" level)
        (return-from receive-packet))
      (when (member number (space-received space))
        (return-from receive-packet))
      ;; §4.9.1: a server drops its Initial keys when it first takes a
      ;; Handshake packet (a client, when it first sends one:
      ;; OUTGOING-DATAGRAMS)
      (when (and (eq level :handshake) (eq (conn-role connection) :server) (space-tx (conn-initial connection)))
        (discard-space connection :initial))
      ;; RFC 9000 §8.1: a Handshake packet processed validates the address
      (when (and (eq level :handshake) (not (conn-address-validated connection)))
        (note connection "address validated: ~d octets received, ~d sent"
              (conn-bytes-received connection) (conn-bytes-sent connection))
        (setf (conn-address-validated connection) t))
      (push number (space-received space))
      (setf (space-largest space) (max number (or (space-largest space) -1)))
      (let ((frames (check-frames-permitted (decode-frames payload)
                                            (ecase level (:initial :initial) (:handshake :handshake) (:application :1-rtt)))))
        (when (some (lambda (f) (not (member (getf f :frame) '(:ack :padding :connection-close)))) frames)
          (setf (space-ack-needed space) t))
        (receive-packet-frames connection frames level)))))

(defun receive-packet-frames (connection frames &optional (level :application))
  "FRAMES, from a packet of LEVEL, each acted on in order."
  (dolist (frame frames)
    (case (getf frame :frame)
      (:crypto (receive-crypto connection level (getf frame :offset) (getf frame :crypto-data)))
      (:connection-close
       (let ((reason (map 'string #'code-char (getf frame :reason-phrase))))
         (note connection "the ~a closed: error 0x~x ~a" (if (eq (conn-role connection) :server) "client" "server")
               (getf frame :error-code) reason)
         (setf (conn-close-reason connection)
               (list :code (getf frame :error-code) :frame-type (getf frame :frame-type)
                     :application (= (getf frame :type) #x1d) :reason reason)))
       ;; RFC 9000 §10.2.2: draining, sending nothing, for three probe timeouts
       (setf (conn-closed connection) t
             (conn-ending connection) :draining
             (conn-ending-until connection) (+ (or *now* (now-ms)) (* 3 (probe-timeout connection))))
       (when (conn-close-handler connection)
         (funcall (conn-close-handler connection) connection)))
      (:stream (receive-stream-frame connection frame))
      (:reset-stream
       (let ((stream (peer-stream connection (getf frame :stream-id))))
         (stream-receive stream (getf frame :final-size) (make-octets 0) t)
         (setf (stream-reset stream) (getf frame :application-protocol-error-code))
         (note connection "the peer reset stream ~d: error 0x~x" (stream-id stream) (stream-reset stream))
         (when (conn-reset-handler connection)
           (funcall (conn-reset-handler connection) connection (stream-id stream) (stream-reset stream)))))
      (:stop-sending
       ;; RFC 9000 §3.5: answered with RESET_STREAM, the final size what was sent
       (let ((stream (gethash (getf frame :stream-id) (conn-streams connection))))
         (when (and stream (not (stream-send-reset stream)) (not (stream-fin-sent stream)))
           (setf (stream-send-reset stream) t)
           (push (list :frame :reset-stream :type #x04 :stream-id (stream-id stream)
                       :application-protocol-error-code (getf frame :application-protocol-error-code)
                       :final-size (stream-sent stream))
                 (conn-control connection)))))
      ;; RFC 9000 §4.1: the peer's limits raised
      (:max-data
       (setf (conn-send-max-data connection) (max (conn-send-max-data connection) (getf frame :maximum-data))))
      (:max-stream-data
       (let ((stream (gethash (getf frame :stream-id) (conn-streams connection))))
         (when stream
           (setf (stream-send-limit stream) (max (stream-send-limit stream) (getf frame :maximum-stream-data))))))
      ;; RFC 9000 §19.11: more streams this side may open; a smaller limit
      ;; than before is ignored
      (:max-streams
       (if (= (getf frame :type) #x12)
           (setf (conn-peer-max-streams-bidi connection) (max (peer-stream-limit connection :bidi) (getf frame :maximum-streams)))
           (setf (conn-peer-max-streams-uni connection) (max (peer-stream-limit connection :uni) (getf frame :maximum-streams)))))
      ;; RFC 9001 §4.1.2: the handshake confirmed, at a client; a server
      ;; that receives one has a PROTOCOL_VIOLATION (RFC 9000 §19.20)
      (:handshake-done
       (unless (eq (conn-role connection) :client)
         (error 'quic-error :code (transport-error-code "PROTOCOL_VIOLATION") :frame-type #x1e
                            :reason "a client sent HANDSHAKE_DONE (RFC 9000 §19.20)"))
       (unless (eq (conn-state connection) :done)
         (setf (conn-state connection) :done)
         ;; RFC 9001 §4.9.2: confirmed, the Handshake keys go
         (when (space-tx (conn-handshake connection))
           (discard-space connection :handshake))
         (note connection "HANDSHAKE_DONE: the handshake is confirmed")))
      ;; this endpoint does not migrate, so the peer's other connection IDs
      ;; and tokens are not needed
      ((:data-blocked :stream-data-blocked :streams-blocked :new-connection-id :retire-connection-id :new-token) nil)
      (:datagram (receive-datagram-frame connection frame))
      (:ack (on-ack-received connection level frame (or *now* (now-ms))))
      ((:padding :ping) nil)
      (t (note connection "a ~a frame, not yet acted on" (getf frame :frame))))))

(defun open-stream (connection id)
  "A new stream ID, its limits each way from the transport parameters
(RFC 9000 §18.2): on a stream the peer opened, this side may send as far
as the peer's initial_max_stream_data_bidi_local; on one it opened,
bidi_remote, or uni for a unidirectional one. The peer may send as far as
this side's window."
  (let ((parameters (conn-client-parameters connection)))
    (setf (gethash id (conn-streams connection))
          (make-quic-stream :id id :receive-limit *stream-window*
                            :send-limit (getf parameters
                                              (cond ((not (stream-bidirectional-p id)) :initial-max-stream-data-uni)
                                                    ((not (eq (stream-initiator id) (conn-role connection))) :initial-max-stream-data-bidi-local)
                                                    (t :initial-max-stream-data-bidi-remote))
                                              0)))))

(defun peer-stream (connection id)
  "The stream ID the client sends on, opened if it is new. RFC 9000 §19.8:
a stream the server initiates and has not opened, or one only the server
sends on, is STREAM_STATE_ERROR; RFC 9000 §4.6: one past the limit this
server set is STREAM_LIMIT_ERROR. Once the client is within half an
allowance of the limit, the limit moves an allowance past the highest
opened (16 unidirectional, the connection's STREAM-ALLOWANCE
bidirectional), in a MAX_STREAMS frame (RFC 9000 §19.11), so a client
opening a stream a message is never stopped."
  (or (gethash id (conn-streams connection))
      (let* ((bidi (not (logbitp 1 id)))
             (limit (if bidi (conn-max-streams-bidi connection) (conn-max-streams-uni connection))))
        (when (eq (stream-initiator id) (conn-role connection))
          (error 'quic-error :code (transport-error-code "STREAM_STATE_ERROR")
                             :reason (format nil "stream ~d, the ~(~a~)'s, is not open (RFC 9000 §19.8)" id (conn-role connection))))
        (when (stream-limit-reached-p id limit)
          (error 'quic-error :code (transport-error-code "STREAM_LIMIT_ERROR")
                             :reason (format nil "stream ~d is past the limit of ~d (RFC 9000 §4.6)" id limit)))
        (prog1 (open-stream connection id)
          (let ((opened (1+ (floor id 4)))
                (allowance (if bidi (conn-stream-allowance connection) 16)))
            (when (> opened (- limit (floor allowance 2)))
              (let ((raised (+ opened allowance)))
                (if bidi
                    (setf (conn-max-streams-bidi connection) raised)
                    (setf (conn-max-streams-uni connection) raised))
                (push (list :frame :max-streams :type (if bidi #x12 #x13) :maximum-streams raised)
                      (conn-control connection)))))))))

(defun peer-stream-limit (connection kind)
  "RFC 9000 §4.6: how many streams of KIND (:BIDI or :UNI) this side may
open in all: the peer's initial_max_streams_bidi or _uni, raised by its
MAX_STREAMS."
  (ecase kind
    (:bidi (or (conn-peer-max-streams-bidi connection)
               (getf (conn-client-parameters connection) :initial-max-streams-bidi 0)))
    (:uni (or (conn-peer-max-streams-uni connection)
              (getf (conn-client-parameters connection) :initial-max-streams-uni 0)))))

(defun open-local-stream (connection &key unidirectional)
  "A new stream this side initiates (RFC 9000 §2.1: its ID's low bits its
initiator and direction), bidirectional unless UNIDIRECTIONAL: its ID, or
NIL while the peer's limit holds it (RFC 9000 §4.6), when a
STREAMS_BLOCKED is sent (RFC 9000 §19.14)."
  (let* ((kind (if unidirectional :uni :bidi))
         (opened (if unidirectional (conn-opened-uni connection) (conn-opened-bidi connection)))
         (limit (peer-stream-limit connection kind)))
    (cond ((>= opened limit)
           (push (list :frame :streams-blocked :type (if unidirectional #x17 #x16) :maximum-streams limit)
                 (conn-control connection))
           nil)
          (t
           (let ((id (+ (* 4 opened) (if (eq (conn-role connection) :server) 1 0) (if unidirectional 2 0))))
             (if unidirectional (incf (conn-opened-uni connection)) (incf (conn-opened-bidi connection)))
             (open-stream connection id)
             id)))))

(defun receive-stream-frame (connection frame)
  "A STREAM frame: held to the limits this server announced (RFC 9000
§4.1: past either is FLOW_CONTROL_ERROR), its data put in order, what is in
order handed to the stream handler, and the windows raised as it is taken."
  (let* ((stream (peer-stream connection (getf frame :stream-id)))
         (end (+ (or (getf frame :offset) 0) (length (getf frame :stream-data))))
         (more (max 0 (- end (stream-highest stream)))))
    (when (> end (stream-receive-limit stream))
      (error 'quic-error :code (transport-error-code "FLOW_CONTROL_ERROR")
                         :reason (format nil "stream ~d to ~d, past its limit ~d (RFC 9000 §4.1)"
                                         (stream-id stream) end (stream-receive-limit stream))))
    (when (> (+ (conn-received-data connection) more) (conn-receive-max-data connection))
      (error 'quic-error :code (transport-error-code "FLOW_CONTROL_ERROR")
                         :reason (format nil "the connection past its limit ~d (RFC 9000 §4.1)"
                                         (conn-receive-max-data connection))))
    (incf (conn-received-data connection) more)
    (multiple-value-bind (data finished)
        (stream-receive stream (or (getf frame :offset) 0) (getf frame :stream-data) (logtest 1 (getf frame :type)))
      ;; the end handed over once: a frame with FIN sent again (it was
      ;; lost, or the path repeated it) reports it again, and an echo would
      ;; write past its own end
      (let ((ends (and finished (not (stream-fin-handed stream)))))
        (when ends (setf (stream-fin-handed stream) t))
        (when (and (conn-stream-handler connection) (or (plusp (length data)) ends))
          (funcall (conn-stream-handler connection) connection (stream-id stream) data ends)))
      (raise-windows connection stream))))

(defun raise-windows (connection stream)
  "RFC 9000 §4.2: once the application has taken half a window, the limit
moves to a window past what it has taken, sent as MAX_STREAM_DATA (and for
the connection, MAX_DATA). Taken is delivered: a stream handler takes what
it is given."
  (let ((taken (stream-delivered stream)))
    (when (and (not (stream-final-size stream))
               (< (- (stream-receive-limit stream) taken) (/ *stream-window* 2)))
      (setf (stream-receive-limit stream) (+ taken *stream-window*))
      (push (list :frame :max-stream-data :type #x11 :stream-id (stream-id stream)
                  :maximum-stream-data (stream-receive-limit stream))
            (conn-control connection))))
  (let ((taken (loop for s being the hash-values of (conn-streams connection) sum (stream-delivered s))))
    (when (< (- (conn-receive-max-data connection) taken) (/ *connection-window* 2))
      (setf (conn-receive-max-data connection) (+ taken *connection-window*))
      (push (list :frame :max-data :type #x10 :maximum-data (conn-receive-max-data connection))
            (conn-control connection)))))

(defun connection-write (connection stream-id data &key fin)
  "Write DATA on STREAM-ID (opened if it is new), and end it with FIN."
  (stream-write (or (gethash stream-id (conn-streams connection))
                    (open-stream connection stream-id))
                data :fin fin))

(defun connection-reset-stream (connection stream-id code)
  "RFC 9000 §3.2, §19.4: stop sending on STREAM-ID, abruptly: a
RESET_STREAM of the application's CODE, its final size what has been sent.
Nothing more of the stream's data is sent, and a stream already reset or
ended is left as it is."
  (let ((stream (or (gethash stream-id (conn-streams connection)) (open-stream connection stream-id))))
    (unless (or (stream-send-reset stream) (stream-fin-sent stream))
      (setf (stream-send-reset stream) t)
      (push (list :frame :reset-stream :type #x04 :stream-id stream-id
                  :application-protocol-error-code code :final-size (stream-sent stream))
            (conn-control connection)))))

(defun connection-stop-sending (connection stream-id code)
  "RFC 9000 §3.5, §19.5: ask the peer to stop sending on STREAM-ID, with the
application's CODE; it answers with a RESET_STREAM."
  (push (list :frame :stop-sending :type #x05 :stream-id stream-id :application-protocol-error-code code)
        (conn-control connection)))

(defun echo (connection stream-id octets finished)
  "A stream handler that sends each stream's data back on it, ending it when
the client ends it: what Q4's tests talk to."
  (connection-write connection stream-id octets :fin finished))

(defun receive-datagram-frame (connection frame)
  "RFC 9221 §3: a DATAGRAM frame larger than the max_datagram_frame_size
this server announced is PROTOCOL_VIOLATION; else its data goes to the
datagram handler."
  (let ((size (length (encode-frame frame)))
        (limit (getf (decode-transport-parameters (local-transport-parameters connection) :from (conn-role connection))
                     :max-datagram-frame-size 0)))
    (when (> size limit)
      (error 'quic-error :code (transport-error-code "PROTOCOL_VIOLATION") :frame-type (getf frame :type)
                         :reason (format nil "a DATAGRAM frame of ~d octets, over ~d (RFC 9221 §3)" size limit)))
    (when (conn-datagram-handler connection)
      (funcall (conn-datagram-handler connection) connection (getf frame :datagram-data)))))

(defun connection-send-datagram (connection data)
  "Queue DATA as a datagram (RFC 9221). Not sent, and NIL returned, when the
client announced no max_datagram_frame_size, or one the frame would
exceed (§3); else T."
  (let ((limit (getf (conn-client-parameters connection) :max-datagram-frame-size 0))
        (frame (list :frame :datagram :type #x31 :length (length data) :datagram-data data)))
    (when (<= (length (encode-frame frame)) limit)
      (setf (conn-datagrams connection) (append (conn-datagrams connection) (list frame)))
      t)))

(defun echo-datagram (connection octets)
  "A datagram handler that sends each datagram back."
  (connection-send-datagram connection octets))

(defun receive-crypto (connection level offset data)
  "CRYPTO data at OFFSET in LEVEL's stream: kept until what comes before it
has come, then handed to TLS whole messages at a time (RFC 9000 §19.6)."
  (let ((space (conn-space connection level)))
    (when (>= (+ offset (length data)) (space-crypto-in-offset space))
      (setf (gethash offset (space-crypto-in space)) data))
    (loop for next = (loop for start being the hash-keys of (space-crypto-in space) using (hash-value octets)
                           when (and (<= start (space-crypto-in-offset space))
                                     (> (+ start (length octets)) (space-crypto-in-offset space)))
                             return start)
          while next
          do (let ((octets (gethash next (space-crypto-in space))))
               (remhash next (space-crypto-in space))
               (setf (space-crypto-in-data space)
                     (octets (space-crypto-in-data space) (subseq octets (- (space-crypto-in-offset space) next))))
               (setf (space-crypto-in-offset space) (+ next (length octets)))))
    (multiple-value-bind (messages consumed) (read-handshake-messages (space-crypto-in-data space))
      (setf (space-crypto-in-data space) (subseq (space-crypto-in-data space) consumed))
      (dolist (message messages)
        (destructuring-bind (type body raw) message
          (tls-receive connection level type body raw))))))

;;; ── TLS ─────────────────────────────────────────────────────────────

(defun send-crypto (connection level message)
  (let ((space (conn-space connection level)))
    (setf (space-crypto-out space) (octets (space-crypto-out space) message))))

(defun add-to-transcript (connection &rest messages)
  (setf (conn-transcript connection) (apply #'octets (conn-transcript connection) messages)))

(defun reset-token (key connection-id)
  "RFC 9000 §10.3.2: the stateless reset token of CONNECTION-ID, the first
16 octets of an HMAC-SHA256 of it under KEY. The same KEY gives the same
token in another process, so a server restarted with its key can tell a
client of the one before that its connection is gone."
  (subseq (hmac key connection-id) 0 16))

(defun stateless-reset (key datagram &key (cid-length 8))
  "RFC 9000 §10.3: what to send back for DATAGRAM, a short-header packet for
a connection this server does not have: a datagram that looks like one
(0b01 then unpredictable bits) ending in the stateless reset token of the
connection ID it was sent to, at least 21 octets and shorter than what came
(RFC 9000 §10.3.3: so two endpoints cannot loop). NIL when DATAGRAM is too short to
answer, or not a short header."
  (let ((length (length datagram)))
    (when (and (> length 21) (not (logbitp 7 (aref datagram 0))) (> length (+ 1 cid-length)))
      (let* ((size (min (1- length) 43))
             (reset (random-octets size)))
        (setf (aref reset 0) (logior #x40 (logand (aref reset 0) #x3f)))
        (replace reset (reset-token key (subseq datagram 1 (+ 1 cid-length))) :start1 (- size 16))
        reset))))

(defun version-negotiation-reply (datagram &key (versions '(1)))
  "The Version Negotiation packet a server answers DATAGRAM with (RFC 9000
§6.1), or NIL. Only a long-header packet of a version not in VERSIONS gets
one, and only in a datagram big enough to open a connection, 1200 octets
(RFC 9000 §5.2.2, RFC 9000 §14.1); a Version Negotiation packet (version
0) never does (RFC 9000 §6.1). The client's connection IDs are swapped."
  (when (and (>= (length datagram) 1200) (logbitp 7 (aref datagram 0)))
    (let ((version (octets-integer datagram :start 1 :end 5)))
      (unless (or (zerop version) (member version versions))
        (let* ((dcid-length (aref datagram 5))
               (dcid (subseq datagram 6 (+ 6 dcid-length)))
               (scid-length (aref datagram (+ 6 dcid-length)))
               (scid (subseq datagram (+ 7 dcid-length) (+ 7 dcid-length scid-length))))
          (version-negotiation-packet scid dcid versions))))))

(defun server-transport-parameters (connection)
  "What this server tells the client (RFC 9000 §18.2): the client's
original Destination Connection ID and this server's Source Connection ID
(RFC 9000 §7.3, so neither can be tampered with), its limits, and the
stateless reset token of its connection ID when it has one
(RFC 9000 §10.3)."
  (encode-transport-parameters
   (append
    (list :original-destination-connection-id (conn-original-dcid connection)
          :initial-source-connection-id (conn-scid connection)
          :max-idle-timeout 30000
          :max-udp-payload-size 1452
          :initial-max-data *connection-window*
          :initial-max-stream-data-bidi-local *stream-window*
          :initial-max-stream-data-bidi-remote *stream-window*
          :initial-max-stream-data-uni *stream-window*
          :initial-max-streams-bidi (conn-stream-allowance connection)
          :initial-max-streams-uni 16
          :active-connection-id-limit 2
          :max-datagram-frame-size 65535)
    (and (conn-reset-token connection)
         (list :stateless-reset-token (conn-reset-token connection))))))

(defun client-transport-parameters (connection)
  "What a client tells the server (RFC 9000 §18.2): its Source Connection
ID (RFC 9000 §7.3) and the same limits a server gives; never the
parameters only a server may send."
  (encode-transport-parameters
   (list :initial-source-connection-id (conn-scid connection)
         :max-idle-timeout 30000
         :max-udp-payload-size 1452
         :initial-max-data *connection-window*
         :initial-max-stream-data-bidi-local *stream-window*
         :initial-max-stream-data-bidi-remote *stream-window*
         :initial-max-stream-data-uni *stream-window*
         :initial-max-streams-bidi (conn-stream-allowance connection)
         :initial-max-streams-uni 16
         :active-connection-id-limit 2
         :max-datagram-frame-size 65535)))

(defun local-transport-parameters (connection)
  "This side's transport parameters, as its role sends them."
  (if (eq (conn-role connection) :client)
      (client-transport-parameters connection)
      (server-transport-parameters connection)))

(defun tls-receive (connection level type body raw)
  (when (eq (conn-role connection) :client)
    (return-from tls-receive (client-tls-receive connection level type body raw)))
  (ecase type
    (:client-hello
     (unless (eq level :initial) (tls-alert "unexpected_message" "a ClientHello outside Initial packets"))
     (receive-client-hello connection body raw))
    (:finished
     (unless (eq level :handshake) (tls-alert "decode_error" "a Finished outside Handshake packets"))
     (let ((expected (finished-verify-data (schedule-client-handshake (conn-schedule connection))
                                           (conn-transcript connection))))
       (unless (equalp body expected) (tls-alert "decrypt_error" "the client's Finished does not verify"))
       (add-to-transcript connection raw)
       (setf (conn-state connection) :confirmed)
       ;; §4.9.2: the handshake is confirmed, so its keys go
       (discard-space connection :handshake)
       (note connection "the client's Finished verifies: the handshake is confirmed")))))

(defun receive-client-hello (connection body raw)
  "RFC 8446 §4.1.2's ClientHello, answered (RFC 9001 §4.1): TLS 1.3, AES-128-GCM,
x25519, this server's ALPN; the client's transport parameters kept."
  (let* ((hello (read-client-hello body))
         (extensions (getf hello :extensions))
         (versions (extension extensions :supported-versions))
         (shares (and (extension extensions :key-share) (client-key-shares (extension extensions :key-share))))
         (share (cdr (assoc +x25519+ shares)))
         (alpn (and (extension extensions :application-layer-protocol-negotiation)
                    (alpn-protocols (extension extensions :application-layer-protocol-negotiation))))
         (parameters (extension extensions :quic-transport-parameters)))
    (unless (and versions (member +tls13+ (client-supported-versions versions)))
      (tls-alert "protocol_version" "the client does not offer TLS 1.3"))
    (unless (member +tls-aes-128-gcm-sha256+ (getf hello :cipher-suites))
      (tls-alert "handshake_failure" "the client does not offer TLS_AES_128_GCM_SHA256"))
    ;; RFC 7301 §3.2: the first of this server's protocols the client offers
    (let ((ours (or (conn-alpn connection) (list *alpn*))))
      (setf (conn-protocol connection) (find-if (lambda (p) (member p alpn :test #'string=)) ours))
      (unless (conn-protocol connection)
        (tls-alert "no_application_protocol" "the client offers ~s, not one of ~s (RFC 9001 §8.1)" alpn ours)))
    (unless parameters
      (tls-alert "missing_extension" "no quic_transport_parameters (RFC 9001 §8.2)"))
    (unless share
      ;; RFC 8446 §4.1.4: a client that takes x25519 but sent no share for
      ;; it is asked again, once, by a HelloRetryRequest; its first
      ;; ClientHello then stands in the transcript as its hash
      ;; (RFC 8446 §4.4.1)
      (let ((groups (and (extension extensions :supported-groups)
                         (supported-groups (extension extensions :supported-groups)))))
        (cond ((conn-retried connection)
               (tls-alert "illegal_parameter" "the second ClientHello has no x25519 key share either"))
              ((not (member +x25519+ groups))
               (tls-alert "handshake_failure" "the client does not take x25519"))
              (t
               (let ((retry (hello-retry-request (getf hello :legacy-session-id) +tls-aes-128-gcm-sha256+ +x25519+)))
                 (setf (conn-transcript connection) (octets (message-hash raw) retry)
                       (conn-retried connection) t)
                 (send-crypto connection :initial retry)
                 (note connection "no x25519 key share: a HelloRetryRequest for one")
                 (return-from receive-client-hello))))))
    (setf (conn-client-parameters connection) (decode-transport-parameters parameters :from :client)
          (conn-send-max-data connection) (getf (conn-client-parameters connection) :initial-max-data 0))
    (note connection "ClientHello: ALPN ~s, parameters ~s" alpn (conn-client-parameters connection))
    (let* ((server-hello (handshake-message
                          :server-hello
                          (server-hello (random-octets 32) (getf hello :legacy-session-id) +tls-aes-128-gcm-sha256+
                                        (list (cons :key-share (server-key-share +x25519+ (x25519-public-key (conn-private-key connection))))
                                              (cons :supported-versions (uint +tls13+ 2))))))
           (schedule (conn-schedule connection)))
      (add-to-transcript connection raw server-hello)
      (send-crypto connection :initial server-hello)
      (handshake-secrets schedule (x25519-shared-secret (conn-private-key connection) share) (conn-transcript connection))
      (setf (space-tx (conn-handshake connection)) (derive-packet-keys (schedule-server-handshake schedule))
            (space-rx (conn-handshake connection)) (derive-packet-keys (schedule-client-handshake schedule)))
      (let ((encrypted-extensions (handshake-message
                                   :encrypted-extensions
                                   (encrypted-extensions
                                    (list (cons :application-layer-protocol-negotiation (alpn-extension (conn-protocol connection)))
                                          (cons :quic-transport-parameters (server-transport-parameters connection))))))
            (certificate (handshake-message :certificate (certificate-message (let ((certificates (conn-certificate connection)))
                                                                                       ;; a chain, or one certificate
                                                                                       (if (listp certificates) certificates (list certificates)))))))
        (add-to-transcript connection encrypted-extensions certificate)
        (let ((verify (handshake-message
                       :certificate-verify
                       (certificate-verify +ecdsa-secp256r1-sha256+
                                           (ecdsa-p256-sign (conn-certificate-key connection)
                                                            (certificate-verify-content (sha256 (conn-transcript connection))))))))
          (add-to-transcript connection verify)
          (let ((finished (handshake-message :finished
                                             (finished-verify-data (schedule-server-handshake schedule)
                                                                   (conn-transcript connection)))))
            (add-to-transcript connection finished)
            (dolist (message (list encrypted-extensions certificate verify finished))
              (send-crypto connection :handshake message))
            (application-secrets schedule (conn-transcript connection))
            (setf (space-tx (conn-application connection)) (derive-packet-keys (schedule-server-application schedule))
                  (space-rx (conn-application connection)) (derive-packet-keys (schedule-client-application schedule))
                  (conn-state connection) :handshake)
            (note connection "ServerHello and the server's handshake messages sent")))))))

;;; ── Sending ─────────────────────────────────────────────────────────

(defun ack-ranges-of (numbers)
  "NUMBERS received, as ACK ranges (LARGEST . SMALLEST), largest first."
  (let ((ranges '()))
    (dolist (n (sort (copy-list numbers) #'>) (nreverse ranges))
      (if (and ranges (= n (1- (cdr (first ranges)))))
          (setf (cdr (first ranges)) n)
          (push (cons n n) ranges)))))

(defun space-frames (connection level budget)
  "The frames LEVEL has to send now, within BUDGET octets of payload: an
ACK if one is owed, CRYPTO data, and HANDSHAKE_DONE once confirmed."
  (let ((space (conn-space connection level)) (frames '()))
    (when (and (space-ack-needed space) (space-received space))
      (push (ack-frame (ack-ranges-of (space-received space))) frames)
      (setf (space-ack-needed space) nil))
    ;; the window full: the ACK alone (RFC 9002 §7)
    (when *ack-only* (return-from space-frames frames))
    ;; the frames of lost packets first (recovery.lisp), each as it was,
    ;; while they fit
    (loop while (space-retransmit space)
          do (let ((frame (first (space-retransmit space))))
               (if (<= (+ (length (encode-frames frames)) (length (encode-frame frame))) budget)
                   (push (pop (space-retransmit space)) frames)
                   (return))))
    (let* ((pending (- (length (space-crypto-out space)) (space-crypto-out-offset space)))
           (room (- budget (length (encode-frames frames)) 8)))
      (when (and (plusp pending) (plusp room))
        (let ((n (min pending room)) (at (space-crypto-out-offset space)))
          (push (crypto-frame at (subseq (space-crypto-out space) at (+ at n))) frames)
          (setf (space-crypto-out-offset space) (+ at n)))))
    (when (and (eq level :application) (eq (conn-state connection) :confirmed))
      (push (list :frame :handshake-done :type #x1e) frames)
      (setf (conn-state connection) :done))
    ;; a client sends 1-RTT data once its Finished is sent (:ESTABLISHED,
    ;; RFC 9001 §4.1.1), before the server confirms the handshake
    (when (and (eq level :application) (member (conn-state connection) '(:established :done)))
      (loop while (conn-control connection)
            do (push (pop (conn-control connection)) frames))
      ;; datagrams, each whole in a packet or waiting for the next (RFC
      ;; 9221 §5: a DATAGRAM frame is not split)
      (loop while (and (conn-datagrams connection)
                       (<= (+ (length (encode-frames frames)) (length (encode-frame (first (conn-datagrams connection)))))
                           budget))
            do (push (pop (conn-datagrams connection)) frames))
      ;; streams' data, as much as the packet holds and the peer's limits
      ;; allow (RFC 9000 §4.1): each stream in turn, or a frame at a time
      ;; from the stream the connection's scheduler names
      (flet ((take (stream)
               (let* ((room (- budget (length (encode-frames frames))))
                      (before (stream-sent stream))
                      (frame (and (not (stream-send-reset stream)) (> room 16)
                                  (stream-frame-to-send stream room (- (conn-send-max-data connection)
                                                                       (conn-sent-data connection))))))
                 (when frame
                   (incf (conn-sent-data connection) (- (stream-sent stream) before))
                   (push frame frames)
                   t))))
        (if (conn-scheduler connection)
            (let ((spent '()))
              (loop (let* ((ready (loop for stream being the hash-values of (conn-streams connection)
                                        when (and (not (member stream spent :test #'eq)) (not (stream-send-reset stream))
                                                  (or (< (stream-sent stream)
                                                         (min (length (stream-out stream)) (stream-send-limit stream)))
                                                      (and (stream-fin stream) (not (stream-fin-sent stream))
                                                           (= (stream-sent stream) (length (stream-out stream))))))
                                          collect (stream-id stream)))
                           (id (and ready (funcall (conn-scheduler connection) ready (conn-last-scheduled connection))))
                           (stream (and id (gethash id (conn-streams connection)))))
                      (unless stream (return))
                      (if (take stream)
                          (setf (conn-last-scheduled connection) id)
                          (push stream spent)))))
            (loop for stream being the hash-values of (conn-streams connection)
                  do (loop while (take stream)))))
      (loop for stream being the hash-values of (conn-streams connection)
            do ;; §4.1: data waiting on the stream's limit, said once at it
               (when (and (< (stream-sent stream) (length (stream-out stream)))
                          (>= (stream-sent stream) (stream-send-limit stream))
                          (not (eql (stream-blocked-at stream) (stream-send-limit stream))))
                 (setf (stream-blocked-at stream) (stream-send-limit stream))
                 (push (list :frame :stream-data-blocked :type #x15 :stream-id (stream-id stream)
                             :maximum-stream-data (stream-send-limit stream))
                       frames)))
      ;; and on the connection's
      (when (and (>= (conn-sent-data connection) (conn-send-max-data connection))
                 (loop for s being the hash-values of (conn-streams connection)
                       thereis (< (stream-sent s) (length (stream-out s))))
                 (not (eql (conn-data-blocked-at connection) (conn-send-max-data connection))))
        (setf (conn-data-blocked-at connection) (conn-send-max-data connection))
        (push (list :frame :data-blocked :type #x14 :maximum-data (conn-send-max-data connection)) frames)))
    (nreverse frames)))

(defun seal (connection level frames)
  "FRAMES in a protected packet of LEVEL, kept for recovery as sent at
*NOW*."
  (let* ((space (conn-space connection level))
         (pn (space-next-pn space))
         (payload (encode-frames frames))
         (header (if (eq level :application)
                     (short-header :destination-connection-id (conn-client-scid connection) :packet-number pn
                                   :key-phase (conn-tx-phase connection))
                     (long-header (ecase level (:initial :initial) (:handshake :handshake))
                                  :destination-connection-id (conn-client-scid connection)
                                  :source-connection-id (conn-scid connection)
                                  :packet-number pn :payload-length (length payload)))))
    (incf (space-next-pn space))
    (let ((packet (protect-packet (space-tx space) header payload pn)))
      (on-packet-sent connection level pn frames (length packet) (or *now* (now-ms)))
      packet)))

(defun outgoing-datagrams (connection &key (size 1200) (now (or *now* (now-ms))) probe)
  "What the connection has to send, as datagrams of at most SIZE octets,
packets of each level coalesced in order (RFC 9000 §12.2). A datagram with
an ack-eliciting Initial packet is padded to 1200 octets (RFC 9000 §14.1),
with PADDING in its last packet. While the congestion window is full only
ACKs go (RFC 9002 §7); for a PROBE, the first two datagrams go regardless
(RFC 9002 §7.5: a probe is never held). Before the client's address is
validated, nothing beyond three times what it sent (RFC 9000 §8.1). The
first time there are 1-RTT keys to send with, the READY-HANDLER is called,
so what it writes goes with them."
  (let ((datagrams '()) (*now* now) (unheld (if probe 2 0)))
    (let ((ready (conn-ready-handler connection)))
      (when (and ready (space-tx (conn-application connection)) (not (conn-closed connection)))
        (setf (conn-ready-handler connection) nil)
        (funcall ready connection)))
    (loop
      ;; RFC 9000 §8.1: before the address is validated, at most three times
      ;; the octets received, so a datagram of SIZE must fit what is left
      (unless (or (conn-address-validated connection)
                  (>= (- (* 3 (conn-bytes-received connection)) (conn-bytes-sent connection)) size))
        (note connection "the anti-amplification limit holds the sending (~d received, ~d sent)"
              (conn-bytes-received connection) (conn-bytes-sent connection))
        (return))
      (let* ((full (<= (congestion-room connection) 0))
             (*ack-only* (and full (<= unheld 0)))
             (packets '()))
        (when full
          ;; the window, not the application, holds the sending (RFC 9002 §7.8)
          (setf (congestion-limited (congestion-of connection)) t))
        (decf unheld)
        (let ((room (- size 64)))
          (dolist (level '(:initial :handshake :application))
            (when (space-tx (conn-space connection level))
              (let ((frames (space-frames connection level room)))
                (when frames
                  (push (cons level frames) packets)
                  (decf room (+ 64 (length (encode-frames frames)))))))))
        (when (null packets)
          ;; nothing more to send with room left: the application holds it
          (unless full (setf (congestion-limited (congestion-of connection)) nil))
          (return))
        (setf packets (nreverse packets))
        ;; a client pads every datagram with an Initial packet in it, a
        ;; server one whose Initial is ack-eliciting (RFC 9000 §14.1)
        (let* ((pad (some (lambda (p) (and (eq (car p) :initial)
                                           (or (eq (conn-role connection) :client)
                                               (some (lambda (f) (not (member (getf f :frame) '(:ack :padding))))
                                                     (cdr p)))))
                          packets))
               (sealed (mapcar (lambda (p) (seal connection (car p) (cdr p))) (butlast packets)))
               (last (car (last packets)))
               (before (reduce #'+ sealed :key #'length))
               (final (seal connection (car last) (cdr last))))
          (when (and pad (< (+ before (length final)) 1200))
            ;; again with PADDING to fill the datagram: one octet a frame, and
            ;; the Length field may grow by one
            (loop for padding = (- 1200 before (length final)) then (1- padding)
                  do (decf (space-next-pn (conn-space connection (car last))))
                     ;; the packet sealed under this number before is not sent
                     (forget-sent connection (car last) (space-next-pn (conn-space connection (car last))))
                     (let ((padded (seal connection (car last)
                                         (append (cdr last) (list (list :frame :padding :type 0 :count padding))))))
                       (when (<= (+ before (length padded)) size)
                         (setf final padded)
                         (return)))))
          (let ((datagram (apply #'octets (append sealed (list final)))))
            (incf (conn-bytes-sent connection) (length datagram))
            (push datagram datagrams))
          ;; RFC 9001 §4.9.1: a client drops its Initial keys when it first
          ;; sends a Handshake packet
          (when (and (eq (conn-role connection) :client) (assoc :handshake packets)
                     (space-tx (conn-initial connection)))
            (discard-space connection :initial)))))
    (nreverse datagrams)))

(define-condition application-error (quic-error) ()
  (:report (lambda (condition stream)
             (format stream "the application's error 0x~x: ~a"
                     (quic-error-code condition) (quic-error-reason condition))))
  (:documentation "A connection error of the application's (RFC 9000 §20.2): CODE is
its protocol's, sent in a CONNECTION_CLOSE of type 0x1d (RFC 9000 §19.19).
Signalled within ENDPOINT-SEND, or a handler, it closes the connection as a
QUIC-ERROR does."))

(defun close-with-error (connection error &key (now (or *now* (now-ms))))
  "RFC 9000 §10.2: ERROR, a QUIC-ERROR, ends the connection: a
CONNECTION_CLOSE of its code, frame type and reason (RFC 9000 §19.19) in a
packet at each level this side has keys for, coalesced, so a peer that
has not yet the later keys reads it (RFC 9000 §10.2.3); the connection
closing for three probe timeouts. An APPLICATION-ERROR goes as type 0x1d
in 1-RTT packets only; in an Initial or Handshake packet it would show the
application's code before the handshake hides it, so there it is type 0x1c,
APPLICATION_ERROR, with no reason (RFC 9000 §10.2.3). The datagram
returned, kept to send again to what still comes (RFC 9000 §10.2.1)."
  (let* ((reason (let ((text (princ-to-string (quic-error-reason error))))
                   (map 'octets (lambda (c) (min 127 (char-code c))) (subseq text 0 (min 100 (length text))))))
         (application (typep error 'application-error))
         (frame (if application
                    (list :frame :connection-close :type #x1d :error-code (quic-error-code error) :reason-phrase reason)
                    (list :frame :connection-close :type #x1c :error-code (quic-error-code error)
                          :frame-type (or (quic-error-frame-type error) 0) :reason-phrase reason)))
         (hidden (list :frame :connection-close :type #x1c :error-code (transport-error-code "APPLICATION_ERROR")
                       :frame-type 0 :reason-phrase (make-octets 0)))
         (*now* now)
         (datagram (apply #'octets
                          (loop for level in '(:initial :handshake :application)
                                when (space-tx (conn-space connection level))
                                  collect (seal connection level
                                                (list (if (and application (not (eq level :application))) hidden frame)))))))
    (setf (conn-closed connection) t
          (conn-ending connection) :closing
          (conn-ending-until connection) (+ now (* 3 (probe-timeout connection)))
          (conn-close-datagram connection) datagram)
    (note connection "closed: CONNECTION_CLOSE ~a sent"
          (if application
              (format nil "of the application's 0x~x" (quic-error-code error))
              (or (transport-error-name (quic-error-code error)) (quic-error-code error))))
    datagram))
