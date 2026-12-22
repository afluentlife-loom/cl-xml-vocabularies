;;;; http3/src/session.lisp — one HTTP/3 connection (RFC 9114), a server's or
;;;; a client's, kept as the QUIC connection's application state: its
;;;; control stream and SETTINGS (RFC 9114 §6.2.1, RFC 9114 §7.2.4), QPACK's
;;;; encoder and decoder streams (RFC 9204 §4.2), the peer's unidirectional
;;;; streams by type (RFC 9114 §6.2), each request stream's frames
;;;; (RFC 9114 §4.1), GOAWAY (RFC 9114 §5.2), errors (RFC 9114 §8), and the
;;;; priorities of RFC 9218 §7.2 and RFC 9218 §10. Everything here runs
;;;; under the QUIC endpoint's lock, called by the connection's handlers.

(in-package #:cl-selvedge-http3)

(defparameter *qpack-max-table-capacity* 4096
  "The dynamic table this side's QPACK decoder lets the peer's encoder use,
SETTINGS_QPACK_MAX_TABLE_CAPACITY (RFC 9204 §5). This side's encoder uses
none, which RFC 9204 §2.1 allows it.")

(defparameter *qpack-blocked-streams* 16
  "How many streams may wait on the peer's encoder stream at once,
SETTINGS_QPACK_BLOCKED_STREAMS (RFC 9204 §5).")

(defstruct (h3-message (:conc-name message-) (:constructor make-h3-message (id)))
  "One request stream (RFC 9114 §4.1): the message coming on it, a request
at a server, a response at a client. BUFFER holds what has come and is not
yet a whole frame. STATE is :HEADERS until its header section, then
:CONTENT, then :TRAILERS after its trailer section. BLOCKED while a field
section waits on QPACK (RFC 9204 §2.2.1). FINISHED once the peer ended the
stream; DONE once the message is whole and acted on, or the stream ended
in an error, ERROR then its name. REQUEST is the request a client sent on
it; PRIORITY the response's at a server (RFC 9218 §4), as HTTP:NEXT-TO-SEND
takes it; RESPONSE a client's, once whole."
  id (buffer (octets)) (state :headers) (blocked nil) fields (chunks '()) trailers
  (finished nil) (done nil) (error nil) request (priority nil) response)

(defstruct (http3-session (:conc-name session-))
  "An HTTP/3 connection over the QUIC CONNECTION, ROLE :SERVER or :CLIENT;
HANDLER a server's, (lambda (request)) answering a selvedge-http response.
CONTROL, ENCODER-STREAM and DECODER-STREAM are this side's unidirectional
streams (RFC 9114 §6.2.1, RFC 9204 §4.2); CRITICAL the peer's, each
(TYPE . STREAM-ID); UNI the peer's unidirectional streams, each ID's
(TYPE BUFFER), TYPE NIL until its type has come. PEER-SETTINGS once its
SETTINGS has (RFC 9114 §7.2.4). MESSAGES are the request streams, by ID.
GOAWAY-RECEIVED and GOAWAY-SENT the IDs of the last GOAWAY each way
(RFC 9114 §5.2); HIGHEST-REQUEST, at a server, the highest request stream
ID come. UPDATES are the PRIORITY_UPDATEs for streams not yet open
(RFC 9218 §7). MAX-PUSH-ID, at a server, the client's last (RFC 9114 §7.2.7).
ERROR is the name of the error that ended the connection. Our encoder keeps
a dynamic table of capacity 0, inserting nothing, as RFC 9204 §3.2.3 lets
any encoder whatever the peer's SETTINGS_QPACK_MAX_TABLE_CAPACITY."
  connection role handler
  control encoder-stream decoder-stream (critical '()) (uni (make-hash-table))
  (peer-settings nil) (settings-received nil) (max-push-id nil)
  (decoder (make-qpack-decoder :max-capacity *qpack-max-table-capacity* :max-blocked *qpack-blocked-streams*))
  (encoder (make-qpack-encoder))
  (messages (make-hash-table))
  (goaway-received nil) (goaway-sent nil) (highest-request nil)
  (updates (make-hash-table))
  (error nil))

(defun h3-code-name (code)
  "The name of the error CODE (RFC 9114 §8.1, RFC 9204 §6), or its hex: a
reserved code (RFC 9114 §8.1) and one an extension defines have none here."
  (or (car (rassoc code +h3-errors+))
      (car (rassoc code +qpack-errors+))
      (format nil "0x~x" code)))

(defun local-settings ()
  "This side's SETTINGS (RFC 9114 §7.2.4): QPACK's two (RFC 9204 §5), and a
reserved identifier of the form 0x1f * N + 0x21, which RFC 9114 §7.2.4.1
says an endpoint should send so that peers keep ignoring what they do not
know. MAX_FIELD_SECTION_SIZE is left unlimited."
  (list (cons :qpack-max-table-capacity *qpack-max-table-capacity*)
        (cons :qpack-blocked-streams *qpack-blocked-streams*)
        (cons (+ #x21 (* #x1f (q::random-below 64))) (q::random-below 256))))

(defun start-session (connection role handler)
  "CONNECTION's HTTP/3 session begun, as soon as it can send
(RFC 9114 §7.2.4.2: SETTINGS waits on nothing from the peer): the control stream,
SETTINGS its first frame (RFC 9114 §6.2.1), then QPACK's encoder and
decoder streams (RFC 9204 §4.2), each opening with its type
(RFC 9114 §6.2). A server sends its responses' data in the order of their
priorities (SCHEDULE). Return the session."
  (let ((session (make-http3-session :connection connection :role role :handler handler)))
    (setf (q:conn-application-state connection) session)
    (flet ((open-uni (type &optional (payload (octets)))
             (let ((id (q:open-local-stream connection :unidirectional t)))
               ;; RFC 9114 §6.2: the transport parameters must let each side
               ;; open three
               (unless id
                 (h3-fail "H3_STREAM_CREATION_ERROR" nil
                          "the peer's limit leaves no unidirectional stream for the ~(~a~) stream (RFC 9114 §6.2)" type))
               (q:connection-write connection id (octets (q:encode-varint (cdr (assoc type +h3-stream-types+))) payload))
               id)))
      (setf (session-control session)
            (open-uni :control (encode-h3-frame :settings (encode-settings (local-settings))))
            (session-encoder-stream session) (open-uni :qpack-encoder)
            (session-decoder-stream session) (open-uni :qpack-decoder)))
    (when (eq role :server)
      (setf (q:conn-scheduler connection) (lambda (ids last) (schedule session ids last))))
    session))

(defun schedule (session ids last)
  "Of the streams IDS with data to send, the one SESSION's connection takes
a frame from next (Q:CONN-SCHEDULER): a unidirectional stream first, the
control and QPACK streams (RFC 9114 §6.2.1: they manage the others), then
the responses by their priorities, through HTTP:NEXT-TO-SEND
(RFC 9218 §10), LAST the stream a frame came from before."
  (or (let ((uni (remove-if #'q:stream-bidirectional-p ids)))
        (and uni (reduce #'min uni)))
      (http:next-to-send (loop for id in ids
                               for message = (gethash id (session-messages session))
                               collect (cons id (or (and message (message-priority message)) http:+default-priority+)))
                         last)))

(defun end-message (session id name)
  "Request stream ID ended in the error NAME (of +H3-ERRORS+), each way
still open (RFC 9114 §4.1.1, RFC 9114 §8): RESET_STREAM and STOP_SENDING
(RFC 9000 §3.5) with its code. A field section of it not yet decoded is
cancelled with QPACK (RFC 9204 §2.2.2.2)."
  (let ((connection (session-connection session))
        (code (h3-code name))
        (message (gethash id (session-messages session))))
    (q:connection-reset-stream connection id code)
    (unless (and message (message-finished message))
      (q:connection-stop-sending connection id code))
    (when message
      (when (or (message-blocked message) (not (message-finished message)))
        (decoder-cancel-stream (session-decoder session) id))
      (setf (message-error message) name
            (message-done message) t
            (message-blocked message) nil))))

(defun fail-session (session name reason)
  "SESSION's connection closed for the connection error NAME (RFC 9114 §8):
a CONNECTION_CLOSE of the application's type with its code
(RFC 9114 §5.3, RFC 9000 §10.2.3), each message not yet whole left with
the error."
  (setf (session-error session) name)
  (loop for message being the hash-values of (session-messages session)
        unless (message-done message)
          do (setf (message-error message) name (message-done message) t))
  (error 'q:application-error :code (h3-code name) :reason reason))

(defun call-with-session (session thunk)
  "THUNK run for SESSION, what it signals acted on: an H3-ERROR on a stream
ends that stream (END-MESSAGE); one on the connection, or a QPACK-ERROR
(RFC 9204 §6: each a connection error), closes it (FAIL-SESSION). Then the
QPACK decoder's instructions go on the decoder stream (RFC 9204 §4.4)."
  (handler-case (funcall thunk)
    (h3-error (e)
      (if (h3-error-stream-id e)
          (end-message session (h3-error-stream-id e) (h3-error-code e))
          (fail-session session (h3-error-code e) (h3-error-reason e))))
    (qpack-error (e)
      (fail-session session (qpack-error-code e) (qpack-error-reason e))))
  (let ((instructions (decoder-instructions (session-decoder session))))
    (when (plusp (length instructions))
      (q:connection-write (session-connection session) (session-decoder-stream session) instructions))))

(defun uni-stream-type (session id code)
  "What the peer's unidirectional stream ID is, its type CODE come
(RFC 9114 §6.2): :CONTROL, :QPACK-ENCODER or :QPACK-DECODER, each at most
once (RFC 9114 §6.2.1, RFC 9204 §4.2: H3_STREAM_CREATION_ERROR); a push
stream, which a client may not open (RFC 9114 §6.2.2) and a server may not
before a MAX_PUSH_ID we never send (RFC 9114 §4.6: H3_ID_ERROR), an error;
any other type :IGNORED, the stream stopped with H3_STREAM_CREATION_ERROR
(RFC 9114 §6.2, RFC 9114 §9)."
  (let ((type (car (rassoc code +h3-stream-types+))))
    (case type
      ((:control :qpack-encoder :qpack-decoder)
       (when (assoc type (session-critical session))
         (h3-fail "H3_STREAM_CREATION_ERROR" nil "a second ~(~a~) stream, ~d (RFC 9114 §6.2.1)" type id))
       (push (cons type id) (session-critical session))
       type)
      (:push
       (if (eq (session-role session) :server)
           (h3-fail "H3_STREAM_CREATION_ERROR" nil "a push stream from a client (RFC 9114 §6.2.2)")
           (h3-fail "H3_ID_ERROR" nil "a push stream, with no MAX_PUSH_ID sent (RFC 9114 §4.6)")))
      (t
       (q:connection-stop-sending (session-connection session) id (h3-code "H3_STREAM_CREATION_ERROR"))
       :ignored))))

(defun control-frame (session type payload)
  "A frame of TYPE with PAYLOAD on the peer's control stream (RFC 9114 §6.2.1),
acted on."
  (let ((server (eq (session-role session) :server))
        (name (car (rassoc type +h3-frame-types+))))
    (flet ((unexpected (where)
             (h3-fail "H3_FRAME_UNEXPECTED" nil "a ~a frame (0x~x) ~a" (or name "reserved") type where)))
      (unless (or (session-settings-received session) (eq name :settings))
        ;; RFC 9114 §6.2.1
        (h3-fail "H3_MISSING_SETTINGS" nil "the control stream began with frame 0x~x, not SETTINGS (RFC 9114 §6.2.1)" type))
      (case name
        (:settings
         (when (session-settings-received session)
           (unexpected "again on the control stream (RFC 9114 §7.2.4)"))
         (setf (session-peer-settings session) (decode-settings payload)
               (session-settings-received session) t))
        ((:data :headers :push-promise)
         (unexpected "on the control stream (RFC 9114 §7.2.1, RFC 9114 §7.2.2, RFC 9114 §7.2.5)"))
        (:goaway
         (let ((id (first (payload-integers payload 1 "GOAWAY"))))
           ;; RFC 9114 §5.2: a server's names a client-initiated bidirectional stream
           (when (and (not server) (/= (logand id 3) 0))
             (h3-fail "H3_ID_ERROR" nil "a GOAWAY naming stream ~d, not a request stream (RFC 9114 §5.2)" id))
           (when (and (session-goaway-received session) (> id (session-goaway-received session)))
             (h3-fail "H3_ID_ERROR" nil "a GOAWAY of ~d after one of ~d (RFC 9114 §5.2)" id (session-goaway-received session)))
           (setf (session-goaway-received session) id)
           ;; RFC 9114 §5.2: requests at or past it were not processed
           (unless server
             (loop for message being the hash-values of (session-messages session)
                   when (and (>= (message-id message) id) (not (message-done message)))
                     do (setf (message-error message) "H3_REQUEST_REJECTED" (message-done message) t)))))
        (:max-push-id
         (unless server
           (unexpected "at a client (RFC 9114 §7.2.7)"))
         (let ((id (first (payload-integers payload 1 "MAX_PUSH_ID"))))
           (when (and (session-max-push-id session) (< id (session-max-push-id session)))
             (h3-fail "H3_ID_ERROR" nil "a MAX_PUSH_ID of ~d after one of ~d (RFC 9114 §7.2.7)" id (session-max-push-id session)))
           (setf (session-max-push-id session) id)))
        (:cancel-push
         (let ((id (first (payload-integers payload 1 "CANCEL_PUSH"))))
           ;; RFC 9114 §7.2.3: no push was promised, nor allowed
           (h3-fail "H3_ID_ERROR" nil "a CANCEL_PUSH for push ~d, which was never promised (RFC 9114 §7.2.3)" id)))
        ((:priority-update :priority-update-push)
         (unless server
           (unexpected "at a client (RFC 9218 §7.2)"))
         (multiple-value-bind (id value) (decode-priority-update payload)
           (when (eq name :priority-update-push)
             (h3-fail "H3_ID_ERROR" nil "a PRIORITY_UPDATE for push ~d, which was never promised (RFC 9218 §7.2)" id))
           (unless (= (logand id 3) 0)
             (h3-fail "H3_ID_ERROR" nil "a PRIORITY_UPDATE for stream ~d, not a request stream (RFC 9218 §7.2)" id))
           ;; RFC 9218 §7: over the defaults, the latest wins; for a stream
           ;; not yet open, kept until it is
           (let ((priority (http:field-priority value))
                 (message (gethash id (session-messages session))))
             (if message
                 (setf (message-priority message) priority)
                 (setf (gethash id (session-updates session)) priority)))))
        (t
         ;; RFC 9114 §7.2.8: the reserved types of HTTP/2's frames;
         ;; RFC 9114 §9: any other unknown type ignored
         (when (member type +h3-reserved-frame-types+)
           (unexpected "of a type reserved for HTTP/2's (RFC 9114 §7.2.8)")))))))

(defun receive-uni (session id octets finished)
  "OCTETS, more of the peer's unidirectional stream ID, FINISHED when it
ended, acted on: its type first (RFC 9114 §6.2), then the control stream's
frames, or the QPACK streams' instructions (RFC 9204 §4.2), the field
sections they unblock taken up. A critical stream may not end
(RFC 9114 §6.2.1, RFC 9204 §4.2: H3_CLOSED_CRITICAL_STREAM)."
  (let ((entry (or (gethash id (session-uni session))
                   (setf (gethash id (session-uni session)) (list nil (octets))))))
    (setf (second entry) (octets (second entry) octets))
    (unless (first entry)
      (multiple-value-bind (code at) (varint-there (second entry) 0)
        (when code
          (setf (first entry) (uni-stream-type session id code)
                (second entry) (subseq (second entry) at)))))
    (let ((buffer (second entry)))
      (case (first entry)
        (:control
         (loop (multiple-value-bind (type payload next) (read-h3-frame (second entry) 0)
                 (unless type (return))
                 (setf (second entry) (subseq (second entry) next))
                 (control-frame session type payload))))
        (:qpack-encoder
         (setf (second entry) (octets))
         (loop for (stream-id . fields) in (decoder-receive-encoder-stream (session-decoder session) buffer)
               for message = (gethash stream-id (session-messages session))
               when (and message (message-blocked message))
                 do (handler-case
                        (progn (setf (message-blocked message) nil)
                               (take-header-section session message fields)
                               (process-message session message))
                      (h3-error (e)
                        (if (h3-error-stream-id e)
                            (end-message session (h3-error-stream-id e) (h3-error-code e))
                            (error e))))))
        (:qpack-decoder
         (setf (second entry) (octets))
         (encoder-receive-decoder-stream (session-encoder session) buffer))
        (:ignored
         (setf (second entry) (octets)))))
    (when finished
      (when (member (first entry) '(:control :qpack-encoder :qpack-decoder))
        (h3-fail "H3_CLOSED_CRITICAL_STREAM" nil "the peer ended its ~(~a~) stream (RFC 9114 §6.2.1)" (first entry)))
      (remhash id (session-uni session)))))

(defun take-header-section (session message fields)
  "FIELDS, a field section decoded on MESSAGE's stream, taken: its header
section first, then its trailers (RFC 9114 §4.1). A client passes over an
interim response, a 1xx (RFC 9114 §4.1). A section that is malformed
(RFC 9114 §4.1.2) ends the stream in H3_MESSAGE_ERROR."
  (let* ((id (message-id message))
         (kind (cond ((eq (message-state message) :content) :trailers)
                     ((eq (session-role session) :server) :request)
                     (t :response)))
         (problem (field-section-problem fields kind)))
    (when problem
      (h3-fail "H3_MESSAGE_ERROR" id "a malformed ~(~a~) section on stream ~d: ~a (RFC 9114 §4.1.2)" kind id problem))
    (ecase kind
      (:trailers
       (setf (message-trailers message) (regular-fields fields)
             (message-state message) :trailers))
      ((:request :response)
       (let ((status (cdr (assoc ":status" fields :test #'string=))))
         (unless (and (eq kind :response) status (char= (char status 0) #\1))
           (setf (message-fields message) fields
                 (message-state message) :content)))))))

(defun message-frame (session message type payload)
  "A frame of TYPE with PAYLOAD on MESSAGE's request stream, acted on:
HEADERS, then DATA, then HEADERS for trailers (RFC 9114 §4.1), a field
section QPACK must wait for leaving the message BLOCKED (RFC 9204 §2.2.1);
a frame out of that order, or one that belongs on the control stream,
H3_FRAME_UNEXPECTED (RFC 9114 §4.1, RFC 9114 §7.2); one of a type not
known ignored (RFC 9114 §9)."
  (let ((id (message-id message))
        (name (car (rassoc type +h3-frame-types+)))
        (state (message-state message)))
    (flet ((unexpected (where)
             (h3-fail "H3_FRAME_UNEXPECTED" nil "a ~a frame (0x~x) on request stream ~d ~a"
                      (or name "reserved") type id where)))
      (case name
        (:data
         (case state
           (:headers (unexpected "before its HEADERS (RFC 9114 §4.1)"))
           (:trailers (unexpected "after its trailers (RFC 9114 §4.1)")))
         (push payload (message-chunks message)))
        (:headers
         (when (eq state :trailers)
           (unexpected "after its trailers (RFC 9114 §4.1)"))
         (let ((fields (decode-field-section (session-decoder session) id payload)))
           (if (eq fields :blocked)
               (setf (message-blocked message) t)
               (take-header-section session message fields))))
        (:push-promise
         (if (eq (session-role session) :server)
             (unexpected "from a client (RFC 9114 §7.2.5)")
             (h3-fail "H3_ID_ERROR" nil "a PUSH_PROMISE, with no MAX_PUSH_ID sent (RFC 9114 §7.2.5)")))
        ((:cancel-push :settings :goaway :max-push-id :priority-update :priority-update-push)
         (unexpected "off the control stream (RFC 9114 §7.2, RFC 9218 §7.2)"))
        (t
         (when (member type +h3-reserved-frame-types+)
           (unexpected "of a type reserved for HTTP/2's (RFC 9114 §7.2.8)")))))))

(defun join-octets (chunks)
  "CHUNKS, octet vectors newest first, as one vector in the order they came."
  (apply #'octets (reverse chunks)))

(defun respond (session message request response)
  "RESPONSE to REQUEST sent on MESSAGE's stream: HEADERS, DATA when it has
content, HEADERS for its trailers, then the stream's end (RFC 9114 §4.1);
its priority the client's with the response's own over it (RFC 9218 §8),
which SCHEDULE sends by."
  (let* ((id (message-id message))
         (encoder (session-encoder session))
         (content (http:content-octets (http:response-content response)))
         (trailers (outgoing-fields (http:response-trailers response))))
    (setf (message-priority message)
          (http:response-priority (or (message-priority message) (http:request-priority request)) response))
    (q:connection-write (session-connection session) id
                        (octets (encode-h3-frame :headers (encode-field-section encoder id (response-field-section response)))
                                (if (plusp (length content)) (encode-h3-frame :data content) (octets))
                                (if trailers (encode-h3-frame :headers (encode-field-section encoder id trailers)) (octets)))
                        :fin t)))

(defun complete-message (session message)
  "MESSAGE whole, its stream ended after its last frame: at a server the
request answered by the session's handler (HTTP:ANSWER) and the response
sent; at a client the response kept for the request. Either malformed
(RFC 9114 §4.1.2: a Content-Length its content does not match, say) ends
the stream in H3_MESSAGE_ERROR."
  (let ((id (message-id message))
        (content (join-octets (message-chunks message))))
    (flet ((malformed (e)
             (h3-fail "H3_MESSAGE_ERROR" id "a malformed message on stream ~d: ~a (RFC 9114 §4.1.2)"
                      id (http:http-message-error-reason e))))
      (if (eq (session-role session) :server)
          (let ((request (handler-case (http:check-request (request-from-fields (message-fields message) content
                                                                                (message-trailers message)))
                           (http:http-message-error (e) (malformed e)))))
            (setf (message-done message) t
                  (message-fields message) nil (message-chunks message) '())
            (respond session message request (http:answer (session-handler session) request)))
          (let ((response (response-from-fields (message-fields message) content (message-trailers message))))
            (unless response
              (h3-fail "H3_MESSAGE_ERROR" id "a response on stream ~d without a status code (RFC 9114 §4.3.2)" id))
            (handler-case (http:check-response response (http:request-method (message-request message)))
              (http:http-message-error (e) (malformed e)))
            (setf (message-response message) response
                  (message-done message) t))))))

(defun process-message (session message)
  "MESSAGE's frames, as many as have come whole, acted on (MESSAGE-FRAME),
until it waits on QPACK or is done; at the stream's end with no frame left
part-way, the message completed (COMPLETE-MESSAGE). A stream that ends with
no header section is H3_REQUEST_INCOMPLETE at a server (RFC 9114 §4.1.2),
a malformed response at a client; one that ends inside a frame is
H3_FRAME_ERROR (RFC 9114 §7.1)."
  (loop
    (when (or (message-done message) (message-blocked message))
      (return))
    (multiple-value-bind (type payload next) (read-h3-frame (message-buffer message) 0)
      (unless type
        (when (message-finished message)
          (let ((id (message-id message)))
            (cond ((plusp (length (message-buffer message)))
                   (h3-fail "H3_FRAME_ERROR" nil "stream ~d ended inside a frame (RFC 9114 §7.1)" id))
                  ((not (eq (message-state message) :headers))
                   (complete-message session message))
                  ((eq (session-role session) :server)
                   (h3-fail "H3_REQUEST_INCOMPLETE" id "stream ~d ended with no request (RFC 9114 §4.1.2)" id))
                  (t
                   (h3-fail "H3_MESSAGE_ERROR" id "stream ~d ended with no response (RFC 9114 §4.1.2)" id)))))
        (return))
      (setf (message-buffer message) (subseq (message-buffer message) next))
      (message-frame session message type payload))))

(defun receive (session id octets finished)
  "OCTETS, more of stream ID, FINISHED when the peer ended it, acted on.
A unidirectional stream is RECEIVE-UNI's. A bidirectional one is a request
stream, which only a client opens (RFC 9114 §6.1: H3_STREAM_CREATION_ERROR);
at a server a new one is a request, rejected with H3_REQUEST_REJECTED at or
past a GOAWAY sent (RFC 9114 §5.2), its PRIORITY_UPDATE if one came first
taken up (RFC 9218 §7); at a client one not ours, or done, ignored."
  (cond ((not (q:stream-bidirectional-p id))
         (receive-uni session id octets finished))
        ((eq (q:stream-initiator id) :server)
         (h3-fail "H3_STREAM_CREATION_ERROR" nil "a bidirectional stream, ~d, opened by the server (RFC 9114 §6.1)" id))
        (t
         (let ((message (gethash id (session-messages session))))
           (when (and (null message) (eq (session-role session) :server))
             (setf message (make-h3-message id)
                   (gethash id (session-messages session)) message
                   (session-highest-request session) (max id (or (session-highest-request session) 0)))
             (multiple-value-bind (priority present) (gethash id (session-updates session))
               (when present
                 (setf (message-priority message) priority)
                 (remhash id (session-updates session))))
             (when (and (session-goaway-sent session) (>= id (session-goaway-sent session)))
               (end-message session id "H3_REQUEST_REJECTED")))
           (when (and message (not (message-done message)))
             (setf (message-buffer message) (octets (message-buffer message) octets))
             (when finished
               (setf (message-finished message) t))
             (process-message session message))))))

(defun receive-reset (session id code)
  "The peer reset stream ID with CODE (RFC 9000 §19.4). A critical stream's
is H3_CLOSED_CRITICAL_STREAM (RFC 9114 §6.2.1). A request stream's message
not yet whole ends in the error CODE names, its field section dropped from
QPACK's wait (RFC 9204 §2.2.2.2); a server stops its response with
H3_REQUEST_CANCELLED (RFC 9114 §4.1.1). A client keeps a response it had
whole (RFC 9114 §4.1.1)."
  (cond ((rassoc id (session-critical session))
         (h3-fail "H3_CLOSED_CRITICAL_STREAM" nil "the peer reset its ~(~a~) stream with ~a (RFC 9114 §6.2.1)"
                  (car (rassoc id (session-critical session))) (h3-code-name code)))
        ((not (q:stream-bidirectional-p id))
         (remhash id (session-uni session)))
        (t
         (let ((message (gethash id (session-messages session))))
           (when (and message (not (message-done message)))
             (decoder-cancel-stream (session-decoder session) id)
             (when (eq (session-role session) :server)
               (q:connection-reset-stream (session-connection session) id (h3-code "H3_REQUEST_CANCELLED")))
             (setf (message-error message) (h3-code-name code)
                   (message-done message) t
                   (message-blocked message) nil))))))

(defun ensure-session (connection role handler)
  "CONNECTION's HTTP/3 session, begun now (START-SESSION) if this is the first
the application hears of it: whichever comes first of the connection ready
to send, a peer's stream, or a reset. A session that cannot begin closes the
connection with its error, or with H3_INTERNAL_ERROR for any other failure
(RFC 9114 §8.1) rather than going on half begun."
  (or (q:conn-application-state connection)
      (handler-case (start-session connection role handler)
        (h3-error (e)
          (error 'q:application-error :code (h3-code (h3-error-code e)) :reason (h3-error-reason e)))
        (q:application-error (e) (error e))
        (error (e)
          (error 'q:application-error :code (h3-code "H3_INTERNAL_ERROR")
                                      :reason (format nil "the HTTP/3 session could not begin: ~a" e))))))

(defun session-handlers (role handler)
  "The handlers an endpoint of ROLE gives each connection for HTTP/3 (the
server's answering with HANDLER): (values STREAM-HANDLER READY-HANDLER
RESET-HANDLER), as START-ENDPOINT and CONNECT-ENDPOINT take them. Each acts
on the connection's session (ENSURE-SESSION), nothing once it has failed."
  (flet ((on-session (connection function)
           (let ((session (ensure-session connection role handler)))
             (unless (session-error session)
               (call-with-session session (lambda () (funcall function session)))))))
    (values (lambda (connection id octets finished)
              (on-session connection (lambda (session) (receive session id octets finished))))
            (lambda (connection)
              (on-session connection #'identity))
            (lambda (connection id code)
              (on-session connection (lambda (session) (receive-reset session id code)))))))

(defun send-goaway (session &optional id)
  "A GOAWAY on SESSION's control stream (RFC 9114 §5.2): at a server, ID
the first request stream it will not process, by default the one after the
highest come; at a client a push ID, by default 0. Never more than one
sent before (RFC 9114 §5.2). Return the ID."
  (let* ((id (or id (if (eq (session-role session) :server)
                        (if (session-highest-request session) (+ (session-highest-request session) 4) 0)
                        0)))
         (id (if (session-goaway-sent session) (min id (session-goaway-sent session)) id)))
    (setf (session-goaway-sent session) id)
    (q:connection-write (session-connection session) (session-control session)
                        (encode-h3-frame :goaway (q:encode-varint id)))
    id))
