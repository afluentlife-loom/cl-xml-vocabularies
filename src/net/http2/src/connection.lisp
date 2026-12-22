;;;; http2/src/connection.lisp — a server's side of an HTTP/2 connection
;;;; (RFC 9113 §3-8), without I/O: octets read from the peer go in
;;;; (HTTP2-RECEIVE), octets to write come out (TAKE-OUTPUT), so the same
;;;; connection runs over cleartext TCP (prior knowledge, RFC 9113 §3.3) or
;;;; TLS (RFC 9113 §3.2), and a test can drive it directly. Streams and
;;;; their states (RFC 9113 §5.1), settings (RFC 9113 §6.5), flow control
;;;; (RFC 9113 §5.2, RFC 9113 §6.9), field blocks across CONTINUATION
;;;; (RFC 9113 §4.3), requests checked as RFC 9113 §8 says, and errors as
;;;; RFC 9113 §5.4 says: a connection's with GOAWAY, a stream's with
;;;; RST_STREAM.

(in-package #:cl-selvedge-http2)

(defstruct (h2-stream (:constructor make-h2-stream (id send-window recv-window)))
  "One stream (RFC 9113 §5): its state (RFC 9113 §5.1: :open,
:half-closed-remote, :half-closed-local, :closed); the request's fields and
body as they arrive, and its trailers; its windows (RFC 9113 §6.9); and the
response's body still to send, whether the response ends with it, and the
trailers to send after it; RESET :SENT or :RECEIVED when a RST_STREAM
closed it, which decides what a later frame on it is (RFC 9113 §5.1);
PRIORITY its response's (RFC 9218 §4), which orders its DATA among the
others' (RFC 9218 §10)."
  id
  (state :open)
  (fields '())
  (trailers '())
  (body (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  send-window
  recv-window
  (pending nil)
  (pending-end nil)
  (pending-trailers nil)
  (reset nil)
  (priority http:+default-priority+))

(defstruct (http2-connection (:constructor %make-http2-connection))
  "A server's side of one connection. HANDLER answers a request: called
with a selvedge-http request, it returns a selvedge-http response (answered
for by HTTP:ANSWER, RFC 9110 §15.6.1 when it fails). LOCAL are the
settings this side sent, PEER the peer's, each an alist of identifier and
value; LOG notes what happened, newest first. UPDATES holds the latest
PRIORITY_UPDATE for each stream not yet open, (ID . PRIORITY), to apply
when it opens (RFC 9218 §7); LAST-SENT is the stream DATA went on last,
so incremental responses take turns (RFC 9218 §10)."
  handler
  (input (selvedge-quic::make-octets 0))
  (output (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (preface-seen nil)
  (local '())
  (peer '())
  (decoder (make-hpack-context))
  (encoder (make-hpack-context))
  (streams (make-hash-table))
  (last-peer-stream 0)
  (send-window 65535)
  (recv-window 65535)
  (continuation nil)
  (fragment nil)
  (fragment-end-stream nil)
  (closed nil)
  (log '())
  (fragment-self-dependent nil)
  (updates '())
  (last-sent nil))

(defun setting (connection side name)
  "The value of setting NAME (\"SETTINGS_MAX_FRAME_SIZE\") SIDE (:LOCAL or
:PEER) has set, else its initial value (RFC 9113 §6.5.2)."
  (destructuring-bind (identifier initial) (setting-entry name)
    (let ((set (assoc identifier (if (eq side :local) (http2-connection-local connection) (http2-connection-peer connection)))))
      (if set (cdr set) initial))))

(defun note (connection control &rest arguments)
  (push (apply #'format nil control arguments) (http2-connection-log connection)))

(defun emit (connection type &rest fields)
  "A TYPE frame of FIELDS to send."
  (let ((octets (apply #'encode-http2-frame type fields)))
    (loop for octet across octets do (vector-push-extend octet (http2-connection-output connection)))))

(defun take-output (connection)
  "The octets to write to the peer since last taken."
  (let* ((output (http2-connection-output connection))
         (octets (coerce output 'octets)))
    (setf (fill-pointer output) 0)
    octets))

(defparameter *server-settings*
  '(("SETTINGS_MAX_CONCURRENT_STREAMS" . 100)
    ("SETTINGS_ENABLE_PUSH" . 0)
    ("SETTINGS_NO_RFC7540_PRIORITIES" . 1))
  "The settings a server sends first: at most 100 streams at once (no
fewer, RFC 9113 §5.1.2 suggests), no push (a server may send only 0,
RFC 9113 §6.5.2), and RFC 7540's priorities ignored, RFC 9218's used
instead (RFC 9218 §2.1).")

(defun make-server-connection (handler &key (settings *server-settings*))
  "A server's connection answering with HANDLER, its SETTINGS frame (the
server's connection preface, RFC 9113 §3.4) already to send."
  (let ((connection (%make-http2-connection :handler handler)))
    (setf (http2-connection-local connection)
          (loop for (name . value) in settings
                collect (cons (first (setting-entry name)) value)))
    (emit connection :settings
          :setting (loop for (identifier . value) in (http2-connection-local connection)
                         collect (list :identifier identifier :value value)))
    connection))

(defun find-stream (connection id)
  (gethash id (http2-connection-streams connection)))

(defun idle-p (connection id)
  "Stream ID is idle (RFC 9113 §5.1): the peer has not opened it, nor any
higher (RFC 9113 §5.1.1: opening one closes every lower idle one)."
  (and (null (find-stream connection id)) (> id (http2-connection-last-peer-stream connection))))

(defun active-streams (connection)
  "How many streams count against SETTINGS_MAX_CONCURRENT_STREAMS: those
open or half-closed (RFC 9113 §5.1.2)."
  (loop for stream being the hash-values of (http2-connection-streams connection)
        count (member (h2-stream-state stream) '(:open :half-closed-remote :half-closed-local))))

(defun on-settings (connection frame)
  "RFC 9113 §6.5: the peer's settings, each checked and applied in order
and acknowledged (RFC 9113 §6.5.3); an acknowledgment of this side's
noted."
  (if (eql (getf frame :ack-flag) 1)
      (note connection "our settings acknowledged")
      (progn
        (dolist (setting (getf frame :setting))
          (let ((identifier (getf setting :identifier))
                (value (getf setting :value)))
            (case identifier
              (#x02 (when (> value 1)
                      (http2-fail "PROTOCOL_ERROR" nil "SETTINGS_ENABLE_PUSH ~d" value)))
              (#x04 (when (> value #x7fffffff)
                      (http2-fail "FLOW_CONTROL_ERROR" nil "SETTINGS_INITIAL_WINDOW_SIZE ~d, over 2^31-1" value))
                    ;; RFC 9113 §6.9.2: every stream's window moves by the change
                    (let ((delta (- value (setting connection :peer "SETTINGS_INITIAL_WINDOW_SIZE"))))
                      (loop for stream being the hash-values of (http2-connection-streams connection)
                            do (when (> (incf (h2-stream-send-window stream) delta) #x7fffffff)
                                 (http2-fail "FLOW_CONTROL_ERROR" nil "a stream window over 2^31-1")))))
              (#x05 (unless (<= 16384 value 16777215)
                      (http2-fail "PROTOCOL_ERROR" nil "SETTINGS_MAX_FRAME_SIZE ~d, outside 2^14 to 2^24-1" value)))
              ;; RFC 9218 §2.1: 0 or 1, and not changed after the first
              (#x09 (let ((before (assoc #x09 (http2-connection-peer connection))))
                      (cond ((> value 1)
                             (http2-fail "PROTOCOL_ERROR" nil "SETTINGS_NO_RFC7540_PRIORITIES ~d" value))
                            ((and before (/= value (cdr before)))
                             (http2-fail "PROTOCOL_ERROR" nil "SETTINGS_NO_RFC7540_PRIORITIES changed to ~d" value)))))
              (#x01 (let ((size (min value 4096)))
                      ;; RFC 7541 §4.2: the encoder may use any size up to it
                      (unless (= size (hpack-context-max-size (http2-connection-encoder connection)))
                        (change-max-size (http2-connection-encoder connection) size)))))
            (let ((set (assoc identifier (http2-connection-peer connection))))
              (if set
                  (setf (cdr set) value)
                  (push (cons identifier value) (http2-connection-peer connection))))))
        (emit connection :settings :ack-flag 1 :setting '()))))

(defun check-fields (id fields &key trailers)
  "RFC 9113 §8.2, RFC 9113 §8.3.1: a request's fields well formed, or a
stream error PROTOCOL_ERROR (RFC 9113 §8.1.1): names in lower case; no
field specific to a connection (RFC 9113 §8.2.2), nor TE but \"trailers\";
pseudo-header fields first, each known, none twice, :method, :scheme and
:path present (CONNECT apart); TRAILERS none at all."
  (let ((seen-regular nil) (pseudo '()))
    (dolist (field fields)
      (let ((name (car field)))
        (when (some #'upper-case-p name)
          (http2-fail "PROTOCOL_ERROR" id "the field name ~s is not in lower case" name))
        (cond ((and (plusp (length name)) (char= (char name 0) #\:))
               (when (or trailers seen-regular)
                 (http2-fail "PROTOCOL_ERROR" id "the pseudo-header field ~a after a regular one" name))
               (unless (member name '(":method" ":scheme" ":path" ":authority" ":protocol") :test #'string=)
                 (http2-fail "PROTOCOL_ERROR" id "the pseudo-header field ~a is not a request's" name))
               (when (member name pseudo :test #'string=)
                 (http2-fail "PROTOCOL_ERROR" id "the pseudo-header field ~a twice" name))
               (push name pseudo))
              (t
               (setf seen-regular t)
               (when (member name '("connection" "proxy-connection" "keep-alive" "transfer-encoding" "upgrade")
                             :test #'string=)
                 (http2-fail "PROTOCOL_ERROR" id "the connection-specific field ~a" name))
               (when (and (string= name "te") (string/= (cdr field) "trailers"))
                 (http2-fail "PROTOCOL_ERROR" id "TE ~s, not \"trailers\"" (cdr field)))))))
    (unless trailers
      (let ((method (cdr (assoc ":method" fields :test #'string=))))
        (dolist (required (if (equal method "CONNECT") '(":method" ":authority") '(":method" ":scheme" ":path")))
          (unless (member required pseudo :test #'string=)
            (http2-fail "PROTOCOL_ERROR" id "no ~a" required)))))))

(defun frame-on-ended-stream (stream what)
  "WHAT (a frame type's name) has come on STREAM, which the peer can no longer
send on; RFC 9113 §5.1 says what that is. After a RST_STREAM this side sent,
nothing: the frame is ignored (NIL returned), the peer may have sent it
before the reset reached it. After the peer's RST_STREAM, or while this side
is still answering (half-closed (remote)), a stream error STREAM_CLOSED.
Once both sides have ended it with END_STREAM, a connection error
STREAM_CLOSED."
  (let ((id (h2-stream-id stream)))
    (cond ((eq (h2-stream-reset stream) :sent) nil)
          ((or (eq (h2-stream-reset stream) :received) (eq (h2-stream-state stream) :half-closed-remote))
           (http2-fail "STREAM_CLOSED" id "~a on a stream ~(~a~)" what (h2-stream-state stream)))
          (t (http2-fail "STREAM_CLOSED" nil "~a on stream ~d, which both sides ended" what id)))))

(defun on-headers (connection fields)
  "RFC 9113 §6.2: a field block begun, on a new stream or as an open
stream's trailers; finished now, or by CONTINUATION frames (RFC 9113
§6.10). A priority that makes the stream depend on itself is noted, to be
refused once the block is decoded (RFC 9113 §5.3.1)."
  (let ((id (getf fields :stream-identifier))
        (end-headers (eql (getf fields :end_headers-flag) 1)))
    (unless (oddp id)
      (http2-fail "PROTOCOL_ERROR" nil "HEADERS on stream ~d, which a client cannot open (RFC 9113 §5.1.1)" id))
    (let ((stream (find-stream connection id)))
      (when (and (null stream) (<= id (http2-connection-last-peer-stream connection)))
        (http2-fail "PROTOCOL_ERROR" nil "HEADERS opening stream ~d, not above ~d (RFC 9113 §5.1.1)"
                    id (http2-connection-last-peer-stream connection))))
    (setf (http2-connection-fragment connection) (copy-seq (getf fields :field-block-fragment))
          (http2-connection-fragment-end-stream connection) (eql (getf fields :end_stream-flag) 1)
          (http2-connection-fragment-self-dependent connection)
          (and (eql (getf fields :priority-flag) 1) (eql (getf fields :stream-dependency) id)))
    (if end-headers
        (finish-headers connection id)
        (setf (http2-connection-continuation connection) id))))

(defun on-continuation (connection fields)
  "RFC 9113 §6.10: more of the field block begun; one not expected is a
PROTOCOL_ERROR (HANDLE-FRAME holds every other frame back while one is)."
  (let ((id (getf fields :stream-identifier)))
    (unless (eql id (http2-connection-continuation connection))
      (http2-fail "PROTOCOL_ERROR" nil "CONTINUATION on stream ~d, no field block open there" id))
    (setf (http2-connection-fragment connection)
          (octets (http2-connection-fragment connection) (getf fields :field-block-fragment)))
    (when (eql (getf fields :end_headers-flag) 1)
      (setf (http2-connection-continuation connection) nil)
      (finish-headers connection id))))

(defun finish-headers (connection id)
  "A whole field block for stream ID: decoded first, whatever becomes of the
stream, so both sides' tables stay in step (RFC 9113 §4.3); then a new
request, refused when too many are open (RFC 9113 §5.1.2), or an open
stream's trailers, which must end it (RFC 9113 §8.1). A new stream's
priority is its Priority field's (RFC 9218 §5), or a PRIORITY_UPDATE's that
came before it."
  (let ((fields (handler-case (hpack-decode (http2-connection-decoder connection)
                                            (http2-connection-fragment connection))
                  (hpack-error (e)
                    (http2-fail "COMPRESSION_ERROR" nil "~a" (hpack-error-reason e)))))
        (end-stream (http2-connection-fragment-end-stream connection))
        (stream (find-stream connection id)))
    (setf (http2-connection-fragment connection) nil)
    (cond ((and stream (not (eq (h2-stream-state stream) :open)))
           (frame-on-ended-stream stream "HEADERS"))
          (stream
           (unless end-stream
             (http2-fail "PROTOCOL_ERROR" id "trailers without END_STREAM"))
           (check-fields id fields :trailers t)
           (setf (h2-stream-trailers stream) fields
                 (h2-stream-state stream) :half-closed-remote)
           (complete-request connection stream))
          (t
           (setf (http2-connection-last-peer-stream connection) id)
           (let ((new (make-h2-stream id (setting connection :peer "SETTINGS_INITIAL_WINDOW_SIZE")
                                      (setting connection :local "SETTINGS_INITIAL_WINDOW_SIZE")))
                 (limit (setting connection :local "SETTINGS_MAX_CONCURRENT_STREAMS")))
             (when (and limit (>= (active-streams connection) limit))
               (setf (h2-stream-state new) :closed
                     (gethash id (http2-connection-streams connection)) new)
               (http2-fail "REFUSED_STREAM" id "~d streams open already" limit))
             (setf (gethash id (http2-connection-streams connection)) new)
             (when (http2-connection-fragment-self-dependent connection)
               (http2-fail "PROTOCOL_ERROR" id "HEADERS making stream ~d depend on itself (RFC 9113 §5.3.1)" id))
             (check-fields id fields)
             (setf (h2-stream-fields new) fields)
             ;; RFC 9218 §7: a PRIORITY_UPDATE held for it overrides its Priority field
             (let ((update (assoc id (http2-connection-updates connection))))
               (setf (h2-stream-priority new)
                     (if update (cdr update) (http:field-priority (http:field-value fields "priority")))
                     (http2-connection-updates connection) (remove update (http2-connection-updates connection))))
             (when end-stream
               (setf (h2-stream-state new) :half-closed-remote)
               (complete-request connection new)))))))

(defun on-data (connection fields)
  "RFC 9113 §6.1: a request's body, counted against the connection's window
whatever the stream's state (RFC 9113 §6.9), then the stream's; the
windows given back as data is taken (RFC 9113 §6.9.1). DATA on an idle
stream is a connection error, on one the peer has ended what
FRAME-ON-ENDED-STREAM says (RFC 9113 §5.1); past a window,
FLOW_CONTROL_ERROR."
  (let* ((id (getf fields :stream-identifier))
         (length (getf fields :length))
         (stream (find-stream connection id)))
    (when (idle-p connection id)
      (http2-fail "PROTOCOL_ERROR" nil "DATA on idle stream ~d" id))
    (when (minusp (decf (http2-connection-recv-window connection) length))
      (http2-fail "FLOW_CONTROL_ERROR" nil "~d octets past the connection's window" (- (http2-connection-recv-window connection))))
    (when (<= (http2-connection-recv-window connection) 32767)
      (emit connection :window-update :stream-identifier 0
            :window-size-increment (- 65535 (http2-connection-recv-window connection)))
      (setf (http2-connection-recv-window connection) 65535))
    (unless stream
      (http2-fail "STREAM_CLOSED" id "DATA on stream ~d, closed" id))
    (unless (eq (h2-stream-state stream) :open)
      (frame-on-ended-stream stream "DATA")
      (return-from on-data))
    (when (minusp (decf (h2-stream-recv-window stream) length))
      (http2-fail "FLOW_CONTROL_ERROR" id "~d octets past the stream's window" (- (h2-stream-recv-window stream))))
    (loop for octet across (getf fields :data) do (vector-push-extend octet (h2-stream-body stream)))
    (if (eql (getf fields :end_stream-flag) 1)
        (progn (setf (h2-stream-state stream) :half-closed-remote)
               (complete-request connection stream))
        (let ((initial (setting connection :local "SETTINGS_INITIAL_WINDOW_SIZE")))
          (when (<= (h2-stream-recv-window stream) (floor initial 2))
            (emit connection :window-update :stream-identifier id
                  :window-size-increment (- initial (h2-stream-recv-window stream)))
            (setf (h2-stream-recv-window stream) initial))))))

(defun on-window-update (connection fields)
  "RFC 9113 §6.9: a window widened, the connection's (stream 0) or a
stream's. An increment of 0 is a PROTOCOL_ERROR, a window past 2^31-1 a
FLOW_CONTROL_ERROR (RFC 9113 §6.9.1), each the stream's or the
connection's as the frame is; on an idle stream, the connection's."
  (let ((id (getf fields :stream-identifier))
        (increment (getf fields :window-size-increment)))
    (when (zerop increment)
      (http2-fail "PROTOCOL_ERROR" (if (zerop id) nil id) "a WINDOW_UPDATE of 0"))
    (if (zerop id)
        (when (> (incf (http2-connection-send-window connection) increment) #x7fffffff)
          (http2-fail "FLOW_CONTROL_ERROR" nil "the connection's window past 2^31-1"))
        (let ((stream (find-stream connection id)))
          (cond (stream
                 (when (> (incf (h2-stream-send-window stream) increment) #x7fffffff)
                   (http2-fail "FLOW_CONTROL_ERROR" id "the stream's window past 2^31-1")))
                ((idle-p connection id)
                 (http2-fail "PROTOCOL_ERROR" nil "WINDOW_UPDATE on idle stream ~d" id)))))))

(defun on-rst-stream (connection fields)
  "RFC 9113 §6.4: the peer ended a stream; what was still to send is
dropped. On an idle stream, a PROTOCOL_ERROR. On a stream already closed it
changes nothing: RFC 9113 §5.1 has the peer's RST_STREAM cross this side's
END_STREAM or RST_STREAM, and the stream stays closed as it was."
  (let* ((id (getf fields :stream-identifier))
         (stream (find-stream connection id)))
    (when (idle-p connection id)
      (http2-fail "PROTOCOL_ERROR" nil "RST_STREAM on idle stream ~d" id))
    (when (and stream (not (eq (h2-stream-state stream) :closed)))
      (setf (h2-stream-state stream) :closed
            (h2-stream-reset stream) :received
            (h2-stream-pending stream) nil))
    (note connection "stream ~d reset by the peer: ~a" id
          (car (rassoc (getf fields :error-code) +http2-errors+)))))

(defun on-priority-update (connection fields)
  "RFC 9218 §7.1: the client's priority for a stream, all its parameters
(RFC 9218 §7: one left out is its default). For a stream open or idle it is
the stream's from now on, kept for an idle one until it opens, the latest
only (RFC 9218 §7); one closed is ignored. A PROTOCOL_ERROR when the stream
is 0, a push stream (none is ever reserved here, so idle), or one more
prioritized idle stream than SETTINGS_MAX_CONCURRENT_STREAMS less the
active ones allows; and when the value does not parse (RFC 9218 §7 allows
that)."
  (let* ((id (getf fields :prioritized-stream-id))
         (text (map 'string #'code-char (getf fields :priority-field-value)))
         (stream (find-stream connection id)))
    (cond ((zerop id) (http2-fail "PROTOCOL_ERROR" nil "PRIORITY_UPDATE for stream 0"))
          ((evenp id) (http2-fail "PROTOCOL_ERROR" nil "PRIORITY_UPDATE for push stream ~d, idle" id)))
    (handler-case (http:parse-dictionary text)
      (http:http-message-error (e)
        (http2-fail "PROTOCOL_ERROR" nil "PRIORITY_UPDATE: ~a" (http:http-message-error-reason e))))
    (let ((priority (http:field-priority text)))
      (cond ((and stream (not (eq (h2-stream-state stream) :closed)))
             (setf (h2-stream-priority stream) priority))
            ((idle-p connection id)
             (let ((updates (remove id (http2-connection-updates connection) :key #'car))
                   (limit (setting connection :local "SETTINGS_MAX_CONCURRENT_STREAMS")))
               (when (and limit (>= (+ (length updates) (active-streams connection)) limit))
                 (http2-fail "PROTOCOL_ERROR" nil "PRIORITY_UPDATE for ~d streams, over the ~d allowed"
                             (+ (length updates) (active-streams connection) 1) limit))
               (setf (http2-connection-updates connection) (acons id priority updates))))))))

(defun request-from-fields (fields content trailers)
  "The selvedge-http request a field block carries: the method, scheme,
authority and path from its pseudo-header fields (RFC 9113 §8.3.1; the
authority from Host when there is no :authority), its other fields in
order, the cookie's crumbs joined again into one line (RFC 9113 §8.2.3)."
  (flet ((pseudo (name) (cdr (assoc name fields :test #'string=))))
    (let* ((regular (remove-if (lambda (field) (and (plusp (length (car field))) (char= (char (car field) 0) #\:)))
                               fields))
           (crumbs (http:field-values regular "cookie"))
           (regular (if (rest crumbs)
                        (append (remove "cookie" regular :key #'car :test #'string=)
                                (list (cons "cookie" (format nil "~{~a~^; ~}" crumbs))))
                        regular)))
      (http:make-request :method (pseudo ":method") :scheme (pseudo ":scheme")
                         :authority (or (pseudo ":authority") (http:field-value regular "host"))
                         :path (pseudo ":path") :fields regular :content content :trailers trailers))))

(defun complete-request (connection stream)
  "STREAM's request is whole: made a selvedge-http request and checked as
RFC 9110 allows it (a malformed one, its body not as long as its
content-length says, say, a stream PROTOCOL_ERROR, RFC 9113 §8.1.1), then
answered by the handler through HTTP:ANSWER, which answers 500 for a
handler that fails."
  (let* ((id (h2-stream-id stream))
         (request (handler-case
                      (http:check-request
                       (request-from-fields (h2-stream-fields stream) (coerce (h2-stream-body stream) 'octets)
                                            (h2-stream-trailers stream)))
                    (http:http-message-error (e)
                      (http2-fail "PROTOCOL_ERROR" id "~a" (http:http-message-error-reason e))))))
    (multiple-value-bind (response failure) (http:answer (http2-connection-handler connection) request)
      (when failure
        (note connection "the handler failed on stream ~d: ~a" id failure))
      (respond connection stream response))))

(defun send-field-block (connection id fields end-stream)
  "FIELDS on stream ID as one field block: a HEADERS frame and as many
CONTINUATION frames as the peer's SETTINGS_MAX_FRAME_SIZE needs
(RFC 9113 §4.3), END_STREAM on the HEADERS frame when END-STREAM."
  (let ((block (hpack-encode (http2-connection-encoder connection) fields))
        (limit (setting connection :peer "SETTINGS_MAX_FRAME_SIZE")))
    (loop for start from 0 by limit
          for first = t then nil
          for end = (min (length block) (+ start limit))
          for last = (= end (length block))
          do (if first
                 (emit connection :headers :stream-identifier id
                       :end_stream-flag (if end-stream 1 0) :end_headers-flag (if last 1 0)
                       :field-block-fragment (subseq block start end))
                 (emit connection :continuation :stream-identifier id
                       :end_headers-flag (if last 1 0) :field-block-fragment (subseq block start end)))
          until last)))

(defun respond (connection stream response)
  "RESPONSE, a selvedge-http response, on STREAM: its field block, :status
first (RFC 9113 §8.3.2); its content after, as flow control lets
(FLUSH-DATA); its trailers last, a field block that ends the stream
(RFC 9113 §8.1). A response of no content and no trailers ends the stream
with its HEADERS frame."
  (let* ((content (http:response-content response))
         (trailers (http:response-trailers response))
         (id (h2-stream-id stream))
         (empty (zerop (length content))))
    (send-field-block connection id
                      (cons (cons ":status" (princ-to-string (http:response-status response)))
                            (http:response-fields response))
                      (and empty (null trailers)))
    (cond ((and empty (null trailers))
           (setf (h2-stream-state stream) :closed))
          (empty
           (send-field-block connection id trailers t)
           (setf (h2-stream-state stream) :closed))
          (t
           ;; RFC 9218 §8: the handler's Priority field over the client's
           (setf (h2-stream-priority stream) (http:response-priority (h2-stream-priority stream) response))
           (setf (h2-stream-pending stream) content
                 (h2-stream-pending-end stream) t
                 (h2-stream-pending-trailers stream) trailers)))
    (flush-data connection)))

(defun flush-data (connection)
  "What responses still have to send, a DATA frame at a time, each no larger
than the peer's SETTINGS_MAX_FRAME_SIZE (RFC 9113 §4.2) and within the
connection's and its stream's window (RFC 9113 §6.9.1); the last ends its
stream. Which stream's frame goes next, of those whose window lets one,
HTTP:NEXT-TO-SEND decides by their priorities (RFC 9218 §10)."
  (let ((limit (setting connection :peer "SETTINGS_MAX_FRAME_SIZE")))
    (loop while (plusp (http2-connection-send-window connection))
          do (let* ((ready (loop for stream being the hash-values of (http2-connection-streams connection)
                                 when (and (h2-stream-pending stream) (plusp (h2-stream-send-window stream)))
                                   collect (cons (h2-stream-id stream) (h2-stream-priority stream))))
                    (id (http:next-to-send ready (http2-connection-last-sent connection))))
               (unless id (return))
               (let* ((stream (find-stream connection id))
                      (pending (h2-stream-pending stream))
                      (n (min (length pending) limit (http2-connection-send-window connection)
                              (h2-stream-send-window stream)))
                      (last (= n (length pending))))
                 (emit connection :data :stream-identifier id
                       :end_stream-flag (if (and last (h2-stream-pending-end stream)
                                                 (null (h2-stream-pending-trailers stream)))
                                            1 0)
                       :data (subseq pending 0 n))
                 (setf (http2-connection-last-sent connection) id)
                 (decf (http2-connection-send-window connection) n)
                 (decf (h2-stream-send-window stream) n)
                 (setf (h2-stream-pending stream) (if last nil (subseq pending n)))
                 (when (and last (h2-stream-pending-trailers stream))
                   (send-field-block connection id (h2-stream-pending-trailers stream) t)
                   (setf (h2-stream-pending-trailers stream) nil))
                 (when (and last (h2-stream-pending-end stream))
                   (setf (h2-stream-state stream) :closed)))))))

(defun handle-frame (connection type fields)
  "One frame read: while a field block is open only its CONTINUATION may
come (RFC 9113 §4.3, RFC 9113 §6.10); a type not known is ignored
(RFC 9113 §5.5); a client may not push (RFC 9113 §8.4); PRIORITY is read
and ignored (RFC 9113 §5.3.2) but for a stream depending on itself
(RFC 9113 §5.3.1); PRIORITY_UPDATE reprioritizes (RFC 9218 §7.1)."
  (let ((open (http2-connection-continuation connection)))
    (when (and open (not (and (eq type :continuation) (eql (getf fields :stream-identifier) open))))
      (http2-fail "PROTOCOL_ERROR" nil "a ~a frame inside stream ~d's field block" (or type "frame of unknown type") open)))
  (case type
    ((nil) nil)
    (:settings (on-settings connection fields))
    (:ping (unless (eql (getf fields :ack-flag) 1)
             (emit connection :ping :ack-flag 1 :opaque-data (getf fields :opaque-data))))
    (:goaway (note connection "GOAWAY from the peer: ~a, last stream ~d"
                   (car (rassoc (getf fields :error-code) +http2-errors+)) (getf fields :last-stream-id)))
    (:window-update (on-window-update connection fields))
    (:headers (on-headers connection fields))
    (:continuation (on-continuation connection fields))
    (:data (on-data connection fields))
    (:rst-stream (on-rst-stream connection fields))
    (:priority (when (eql (getf fields :stream-dependency) (getf fields :stream-identifier))
                 (http2-fail "PROTOCOL_ERROR" (getf fields :stream-identifier) "a stream depending on itself")))
    (:push-promise (http2-fail "PROTOCOL_ERROR" nil "PUSH_PROMISE from a client"))
    (:priority-update (on-priority-update connection fields))))

(defun fail-stream (connection condition)
  "A stream error (RFC 9113 §5.4.2): RST_STREAM with its code, the stream
closed and what it had to send dropped."
  (let* ((id (http2-error-stream condition))
         (stream (find-stream connection id)))
    (note connection "~a" condition)
    (when stream
      (setf (h2-stream-state stream) :closed
            (h2-stream-reset stream) :sent
            (h2-stream-pending stream) nil))
    (emit connection :rst-stream :stream-identifier id :error-code (http2-error-code condition))))

(defun fail-connection (connection condition)
  "A connection error (RFC 9113 §5.4.1): GOAWAY with the last stream the
peer opened and the code, its reason as debug data, and the connection
closed to anything more."
  (note connection "~a" condition)
  (emit connection :goaway :last-stream-id (http2-connection-last-peer-stream connection)
        :error-code (http2-error-code condition)
        :additional-debug-data (string-octets (remove-if (lambda (c) (> (char-code c) 255))
                                                         (http2-error-reason condition))))
  (setf (http2-connection-closed connection) t))

(defun http2-receive (connection octets)
  "OCTETS read from the peer: first the client's connection preface
(RFC 9113 §3.4), else a PROTOCOL_ERROR; then each whole frame, handled in
order. A stream error resets that stream and the connection goes on; a
connection error ends it (HTTP2-CONNECTION-CLOSED). What to write back is
TAKE-OUTPUT's."
  (unless (http2-connection-closed connection)
    (setf (http2-connection-input connection) (octets (http2-connection-input connection) octets))
    (handler-case
        (progn
          (unless (http2-connection-preface-seen connection)
            (let ((input (http2-connection-input connection))
                  (n (length +client-preface+)))
              (unless (equalp (subseq input 0 (min n (length input))) (subseq +client-preface+ 0 (min n (length input))))
                (http2-fail "PROTOCOL_ERROR" nil "not the client connection preface"))
              (when (< (length input) n)
                (return-from http2-receive))
              (setf (http2-connection-input connection) (subseq input n)
                    (http2-connection-preface-seen connection) t)))
          (loop
            (let* ((input (http2-connection-input connection))
                   (skip (and (>= (length input) 9)
                              (+ 9 (selvedge-quic:octets-integer input :start 0 :end 3)))))
              (handler-case
                  (multiple-value-bind (frame next)
                      (decode-http2-frame input :max-frame-size (setting connection :local "SETTINGS_MAX_FRAME_SIZE"))
                    (unless frame (return))
                    (setf (http2-connection-input connection) (subseq input next))
                    (handle-frame connection (second frame) (cddr frame)))
                (http2-error (e)
                  (unless (http2-error-stream e) (error e))
                  ;; a stream error found reading the frame: past it
                  (when (and skip (<= skip (length (http2-connection-input connection)))
                             (eq input (http2-connection-input connection)))
                    (setf (http2-connection-input connection) (subseq input skip)))
                  (fail-stream connection e))))))
      (http2-error (e) (fail-connection connection e)))
    (unless (http2-connection-closed connection)
      (flush-data connection))))
