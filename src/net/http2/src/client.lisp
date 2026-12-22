;;;; http2/src/client.lisp — a client's side of an HTTP/2 connection
;;;; (RFC 9113), without I/O like the server's (connection.lisp): requests
;;;; made on odd streams from 1 (RFC 9113 §5.1.1), their field blocks over
;;;; HEADERS and CONTINUATION, their bodies within the server's windows;
;;;; responses gathered, their windows given back; settings, PING, GOAWAY
;;;; and RST_STREAM taken as RFC 9113 §6 says. Push is refused in the
;;;; client's first SETTINGS (RFC 9113 §8.4).

(in-package #:cl-selvedge-http2)

(defstruct (client-stream (:constructor make-client-stream (id send-window recv-window)))
  "One request's stream: the response's fields, trailers and body as they
come; the body still to send, whether it ends the stream and the trailers
to send after it; the windows
(RFC 9113 §6.9); DONE once the server ends it, ERROR a reset's code name."
  id
  (fields nil)
  (trailers nil)
  (body (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (pending nil)
  (pending-end nil)
  send-window
  recv-window
  (done nil)
  (error nil)
  (pending-trailers nil))

(defstruct (http2-client (:constructor %make-http2-client))
  "A client's side of one connection: what to send and what has come; its
HPACK contexts; its streams by ID and the next it opens; the server's
settings (an alist of identifier and value) and the connection's windows;
the field block being gathered; GOAWAY the server's error, last stream and
debug data once it sends one (no new stream after it); CLOSED once a
connection error ends the connection, or a GOAWAY's streams are all done."
  (input (selvedge-quic::make-octets 0))
  (output (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (encoder (make-hpack-context))
  (decoder (make-hpack-context))
  (streams (make-hash-table))
  (next-stream 1)
  (peer '())
  (send-window 65535)
  (recv-window 65535)
  (continuation nil)
  (fragment nil)
  (fragment-end-stream nil)
  (closed nil)
  (goaway nil)
  (log '()))

(defun client-emit (client type &rest fields)
  (loop for octet across (apply #'encode-http2-frame type fields)
        do (vector-push-extend octet (http2-client-output client))))

(defun peer-setting (client name)
  "The value of setting NAME the server has set, else its initial value."
  (destructuring-bind (identifier initial) (setting-entry name)
    (let ((set (assoc identifier (http2-client-peer client))))
      (if set (cdr set) initial))))

(defun make-http2-client ()
  "A client's connection, its preface (RFC 9113 §3.4: the fixed octets,
then a SETTINGS frame refusing push, and saying RFC 7540's priorities are
not used, RFC 9218's instead, RFC 9218 §2.1) already to send."
  (let ((client (%make-http2-client)))
    (loop for octet across +client-preface+ do (vector-push-extend octet (http2-client-output client)))
    (client-emit client :settings :setting (list (list :identifier 2 :value 0) (list :identifier 9 :value 1)))
    client))

(defun client-take-output (client)
  "The octets to write to the server since last taken."
  (let* ((output (http2-client-output client))
         (octets (coerce output 'octets)))
    (setf (fill-pointer output) 0)
    octets))

(defun client-send-block (client id fields end-stream)
  "FIELDS on stream ID as one field block: a HEADERS frame and as many
CONTINUATION frames as the server's SETTINGS_MAX_FRAME_SIZE needs
(RFC 9113 §4.3), END_STREAM on the HEADERS frame when END-STREAM."
  (let ((block (hpack-encode (http2-client-encoder client) fields))
        (limit (peer-setting client "SETTINGS_MAX_FRAME_SIZE")))
    (loop for start from 0 by limit
          for first = t then nil
          for end = (min (length block) (+ start limit))
          for last = (= end (length block))
          do (if first
                 (client-emit client :headers :stream-identifier id :end_stream-flag (if end-stream 1 0)
                              :end_headers-flag (if last 1 0) :field-block-fragment (subseq block start end))
                 (client-emit client :continuation :stream-identifier id :end_headers-flag (if last 1 0)
                              :field-block-fragment (subseq block start end)))
          until last)))

(defun client-flush (client)
  "Request bodies still to send, in DATA frames within the server's
SETTINGS_MAX_FRAME_SIZE and the connection's and each stream's window
(RFC 9113 §6.9.1); the last ends its stream, or the trailers after it do."
  (let ((limit (peer-setting client "SETTINGS_MAX_FRAME_SIZE")))
    (loop for stream being the hash-values of (http2-client-streams client)
          do (loop while (and (client-stream-pending stream)
                              (plusp (http2-client-send-window client))
                              (plusp (client-stream-send-window stream)))
                   do (let* ((pending (client-stream-pending stream))
                             (n (min (length pending) limit (http2-client-send-window client)
                                     (client-stream-send-window stream)))
                             (last (= n (length pending))))
                        (client-emit client :data :stream-identifier (client-stream-id stream)
                                     :end_stream-flag (if (and last (client-stream-pending-end stream)
                                                               (null (client-stream-pending-trailers stream)))
                                                          1 0)
                                     :data (subseq pending 0 n))
                        (decf (http2-client-send-window client) n)
                        (decf (client-stream-send-window stream) n)
                        (setf (client-stream-pending stream) (if last nil (subseq pending n)))
                        (when (and last (client-stream-pending-trailers stream))
                          (client-send-block client (client-stream-id stream) (client-stream-pending-trailers stream) t)
                          (setf (client-stream-pending-trailers stream) nil)))))))

(defun http2-send (client request)
  "REQUEST, a selvedge-http request, on the next stream, its ID returned:
:method, :scheme, :authority and :path first (RFC 9113 §8.3.1), then its
fields (names in lower case, RFC 9113 §8.2.1); then its content, as flow
control lets; then its trailers, a field block that ends the stream
(RFC 9113 §8.1)."
  (when (or (http2-client-closed client) (http2-client-goaway client))
    (error "The connection is closed or closing (~a)." (http2-client-goaway client)))
  (let* ((id (http2-client-next-stream client))
         (content (http:request-content request))
         (trailers (http:request-trailers request))
         (empty (zerop (length content)))
         (stream (make-client-stream id (peer-setting client "SETTINGS_INITIAL_WINDOW_SIZE") 65535)))
    (incf (http2-client-next-stream client) 2)
    (setf (gethash id (http2-client-streams client)) stream)
    (client-send-block client id
                       (list* (cons ":method" (http:request-method request))
                              (cons ":scheme" (http:request-scheme request))
                              (cons ":authority" (http:request-authority request))
                              (cons ":path" (http:request-path request))
                              (http:request-fields request))
                       (and empty (null trailers)))
    (cond ((and empty (null trailers)))
          (empty (client-send-block client id trailers t))
          (t (setf (client-stream-pending stream) content
                   (client-stream-pending-end stream) t
                   (client-stream-pending-trailers stream) trailers)
             (client-flush client)))
    id))

(defun http2-reprioritize (client id priority)
  "Ask the server to send stream ID's response at PRIORITY, (URGENCY
INCREMENTAL), from now on: a PRIORITY_UPDATE on stream 0 (RFC 9218 §7.1),
its value the Priority field's (RFC 9218 §5), empty for the defaults
(RFC 9218 §7: a parameter left out is its default). A request asks for its
first priority by its own Priority field. Sent only to a server that set
SETTINGS_NO_RFC7540_PRIORITIES to 1, ID returned; to any other, NIL
(RFC 9218 §2.1.1: such a frame is likely ignored)."
  (when (eql (peer-setting client "SETTINGS_NO_RFC7540_PRIORITIES") 1)
    (client-emit client :priority-update :prioritized-stream-id id
                 :priority-field-value (map 'octets #'char-code (or (http:priority-field-value priority) "")))
    (client-flush client)
    id))

(defun http2-request (client method path authority &key fields body (scheme "https"))
  "HTTP2-SEND of the request METHOD, SCHEME, AUTHORITY, PATH, FIELDS (each
(NAME . VALUE)) and BODY (octets or a string) make; its stream's ID."
  (http2-send client (http:make-request :method method :scheme scheme :authority authority :path path
                                        :fields fields :content body)))

(defun http2-response (client id)
  "What has come on stream ID: (values STATUS FIELDS BODY DONE ERROR),
STATUS an integer once the response's fields have come, FIELDS without the
pseudo-header fields, BODY octets so far, DONE once the server ended the
stream, ERROR the name of a reset's or the connection's error."
  (let ((stream (gethash id (http2-client-streams client))))
    (if (null stream)
        (values nil nil nil nil "no such stream")
        (let ((fields (client-stream-fields stream)))
          (values (let ((status (cdr (assoc ":status" fields :test #'string=)))) (and status (parse-integer status)))
                  (remove-if (lambda (f) (char= (char (car f) 0) #\:)) fields)
                  (coerce (client-stream-body stream) 'octets)
                  (client-stream-done stream)
                  (client-stream-error stream))))))

(defun http2-message (client id)
  "What has come on stream ID as a selvedge-http response: (values RESPONSE
DONE ERROR), RESPONSE NIL until the response's fields have come, its fields
without the pseudo-header fields, its content so far and its trailers; DONE
once the server ended the stream; ERROR the name of a reset's error."
  (let ((stream (gethash id (http2-client-streams client))))
    (if (or (null stream) (null (client-stream-fields stream)))
        (values nil (and stream (client-stream-done stream)) (if stream (client-stream-error stream) "no such stream"))
        (let ((fields (client-stream-fields stream)))
          (values (http:make-response
                   :status (parse-integer (or (cdr (assoc ":status" fields :test #'string=)) "0") :junk-allowed t)
                   :fields (remove-if (lambda (f) (char= (char (car f) 0) #\:)) fields)
                   :content (coerce (client-stream-body stream) 'octets)
                   :trailers (client-stream-trailers stream))
                  (client-stream-done stream)
                  (client-stream-error stream))))))

(defun client-stream-closed-p (stream)
  "STREAM closed in RFC 9113 §5.1's sense: reset, either way, or ended by the
server with nothing of this side's left to send. Ended by the server with
the request still going is half-closed (remote), not closed."
  (and (client-stream-done stream)
       (or (client-stream-error stream)
           (and (null (client-stream-pending stream)) (null (client-stream-pending-trailers stream))))))

(defun client-frame-on-ended-stream (stream what)
  "WHAT (DATA or HEADERS) has come on STREAM: NIL while the server has not
ended it, so the frame is the stream's. Once the server has ended it and
this side is still sending (half-closed (remote)), a stream error
STREAM_CLOSED (RFC 9113 §5.1). Once it is closed, T: the frame, already
counted against the connection's window or its field block decoded, is
discarded (RFC 9113 §5.1: minimally processed, then discarded)."
  (cond ((not (client-stream-done stream)) nil)
        ((not (client-stream-closed-p stream))
         (http2-fail "STREAM_CLOSED" (client-stream-id stream) "~a on stream ~d, which the server ended"
                     what (client-stream-id stream)))
        (t t)))

(defun client-on-rst-stream (stream code)
  "The server's RST_STREAM (RFC 9113 §6.4), error code CODE, on STREAM: it is
closed with that error and what was still to send is dropped. On a stream
already closed it changes nothing (RFC 9113 §5.1: a RST_STREAM may cross
this side's END_STREAM or RST_STREAM)."
  (unless (client-stream-closed-p stream)
    (client-stream-reset stream code)))

(defun client-stream-reset (stream code)
  "STREAM reset, by either side, with error code CODE: done, its error
CODE's name, and nothing more of the request sent (RFC 9113 §5.1: no frame
but PRIORITY on a closed stream)."
  (setf (client-stream-error stream) (car (rassoc code +http2-errors+))
        (client-stream-done stream) t
        (client-stream-pending stream) nil
        (client-stream-pending-trailers stream) nil))

(defun client-check-idle (client type id stream)
  "A frame of TYPE on stream ID (STREAM its record, or NIL) is a connection
error PROTOCOL_ERROR when ID is idle and TYPE may not come there: RFC 9113
§5.1, idle: \"Receiving any frame other than HEADERS or PRIORITY on a stream
in this state MUST be treated as a connection error of type
PROTOCOL_ERROR\"; HEADERS too on a stream the server would initiate, push
being refused (RFC 9113 §5.1.1). An idle ID is one this client has not
opened: even, or not yet reached."
  (when (and id (plusp id) (null stream)
             (member type '(:data :headers :rst-stream :window-update :continuation))
             (or (evenp id) (>= id (http2-client-next-stream client))))
    (http2-fail "PROTOCOL_ERROR" nil "~a on idle stream ~d" type id)))

(defun client-finish-block (client id)
  "A whole field block on stream ID, decoded (COMPRESSION_ERROR when it
cannot be, RFC 9113 §4.3): the response's fields, or a 1xx's to drop
(RFC 9110 §15.2), or its trailers; END_STREAM ends the stream."
  (let ((fields (handler-case (hpack-decode (http2-client-decoder client) (http2-client-fragment client))
                  (hpack-error (e) (http2-fail "COMPRESSION_ERROR" nil "~a" (hpack-error-reason e)))))
        (stream (gethash id (http2-client-streams client))))
    (setf (http2-client-fragment client) nil)
    (when (and stream (not (client-frame-on-ended-stream stream "HEADERS")))
      (let ((status (cdr (assoc ":status" fields :test #'string=))))
        (cond ((and (null (client-stream-fields stream)) status (char= (char status 0) #\1)))
              ((null (client-stream-fields stream)) (setf (client-stream-fields stream) fields))
              (t (setf (client-stream-trailers stream) fields))))
      (when (http2-client-fragment-end-stream client)
        (setf (client-stream-done stream) t)))))

(defun client-handle-frame (client type fields)
  "One frame from the server (RFC 9113 §6), as its type says; a frame other
than the CONTINUATION of an open field block a PROTOCOL_ERROR (RFC 9113
§6.10); PUSH_PROMISE one too, push having been refused, and PRIORITY_UPDATE,
which a server may not send (RFC 9218 §7.1)."
  (let ((id (getf fields :stream-identifier))
        (open (http2-client-continuation client)))
    (when (and open (not (and (eq type :continuation) (eql id open))))
      (http2-fail "PROTOCOL_ERROR" nil "a ~a frame inside stream ~d's field block" (or type "frame") open))
    (let ((stream (and id (gethash id (http2-client-streams client)))))
      (client-check-idle client type id stream)
      (case type
        ((nil) nil)
        (:settings
         (unless (eql (getf fields :ack-flag) 1)
           (dolist (setting (getf fields :setting))
             (let ((identifier (getf setting :identifier)) (value (getf setting :value)))
               (case identifier
                 (#x04 (when (> value #x7fffffff)
                         (http2-fail "FLOW_CONTROL_ERROR" nil "SETTINGS_INITIAL_WINDOW_SIZE ~d" value))
                       (let ((delta (- value (peer-setting client "SETTINGS_INITIAL_WINDOW_SIZE"))))
                         (loop for s being the hash-values of (http2-client-streams client)
                               do (incf (client-stream-send-window s) delta))))
                 (#x05 (unless (<= 16384 value 16777215)
                         (http2-fail "PROTOCOL_ERROR" nil "SETTINGS_MAX_FRAME_SIZE ~d" value)))
                 ;; RFC 9218 §2.1
                 (#x09 (when (> value 1)
                         (http2-fail "PROTOCOL_ERROR" nil "SETTINGS_NO_RFC7540_PRIORITIES ~d" value)))
                 (#x01 (let ((size (min value 4096)))
                         (unless (= size (hpack-context-max-size (http2-client-encoder client)))
                           (change-max-size (http2-client-encoder client) size)))))
               (let ((set (assoc identifier (http2-client-peer client))))
                 (if set (setf (cdr set) value) (push (cons identifier value) (http2-client-peer client))))))
           (client-emit client :settings :ack-flag 1 :setting '())))
        (:ping (unless (eql (getf fields :ack-flag) 1)
                 (client-emit client :ping :ack-flag 1 :opaque-data (getf fields :opaque-data))))
        (:goaway
         (let ((error (car (rassoc (getf fields :error-code) +http2-errors+)))
               (last (getf fields :last-stream-id)))
           ;; RFC 9113 §6.8: no new stream after it, but the streams at or
           ;; below the last may still be answered; the connection closes
           ;; once they are (HTTP2-CLIENT-RECEIVE). Those above it were not
           ;; processed.
           (setf (http2-client-goaway client) (list error last (octets-string (getf fields :additional-debug-data))))
           (loop for s being the hash-values of (http2-client-streams client)
                 do (when (and (> (client-stream-id s) last) (not (client-stream-done s)))
                      (setf (client-stream-error s) (or error "GOAWAY") (client-stream-done s) t)))))
        (:window-update
         (let ((increment (getf fields :window-size-increment)))
           (when (zerop increment)
             (http2-fail "PROTOCOL_ERROR" (if (zerop id) nil id) "a WINDOW_UPDATE of 0"))
           (if (zerop id)
               (incf (http2-client-send-window client) increment)
               (when stream (incf (client-stream-send-window stream) increment)))))
        (:headers
         (setf (http2-client-fragment client) (copy-seq (getf fields :field-block-fragment))
               (http2-client-fragment-end-stream client) (eql (getf fields :end_stream-flag) 1))
         (if (eql (getf fields :end_headers-flag) 1)
             (client-finish-block client id)
             (setf (http2-client-continuation client) id)))
        (:continuation
         (unless (eql id open) (http2-fail "PROTOCOL_ERROR" nil "CONTINUATION with no field block open"))
         (setf (http2-client-fragment client) (octets (http2-client-fragment client) (getf fields :field-block-fragment)))
         (when (eql (getf fields :end_headers-flag) 1)
           (setf (http2-client-continuation client) nil)
           (client-finish-block client id)))
        (:data
         (let ((length (getf fields :length)))
           (when (minusp (decf (http2-client-recv-window client) length))
             (http2-fail "FLOW_CONTROL_ERROR" nil "DATA past the connection's window"))
           (when (<= (http2-client-recv-window client) 32767)
             (client-emit client :window-update :stream-identifier 0
                          :window-size-increment (- 65535 (http2-client-recv-window client)))
             (setf (http2-client-recv-window client) 65535))
           (when (and stream (not (client-frame-on-ended-stream stream "DATA")))
             (loop for o across (getf fields :data) do (vector-push-extend o (client-stream-body stream)))
             (decf (client-stream-recv-window stream) length)
             (cond ((eql (getf fields :end_stream-flag) 1) (setf (client-stream-done stream) t))
                   ((<= (client-stream-recv-window stream) 32767)
                    (client-emit client :window-update :stream-identifier id
                                 :window-size-increment (- 65535 (client-stream-recv-window stream)))
                    (setf (client-stream-recv-window stream) 65535))))))
        (:rst-stream
         (when stream (client-on-rst-stream stream (getf fields :error-code))))
        (:push-promise (http2-fail "PROTOCOL_ERROR" nil "PUSH_PROMISE though push was refused (RFC 9113 §8.4)"))
        (:priority nil)
        (:priority-update (http2-fail "PROTOCOL_ERROR" nil "PRIORITY_UPDATE from a server (RFC 9218 §7.1)"))))))

(defun http2-client-receive (client octets)
  "OCTETS read from the server: each whole frame handled in order; then the
bodies still to send, as the windows now let. A stream error resets the
stream; a connection error sends GOAWAY and closes the connection."
  (unless (http2-client-closed client)
    (setf (http2-client-input client) (octets (http2-client-input client) octets))
    (handler-case
        (loop
          (multiple-value-bind (frame next) (decode-http2-frame (http2-client-input client))
            (unless frame (return))
            (setf (http2-client-input client) (subseq (http2-client-input client) next))
            (handler-case (client-handle-frame client (second frame) (cddr frame))
              (http2-error (e)
                (unless (http2-error-stream e) (error e))
                (client-emit client :rst-stream :stream-identifier (http2-error-stream e) :error-code (http2-error-code e))
                (let ((stream (gethash (http2-error-stream e) (http2-client-streams client))))
                  (when stream (client-stream-reset stream (http2-error-code e))))))))
      (http2-error (e)
        (push (princ-to-string e) (http2-client-log client))
        (client-emit client :goaway :last-stream-id 0 :error-code (http2-error-code e)
                     :additional-debug-data (octets))
        (setf (http2-client-closed client) t
              (http2-client-goaway client) (list (car (rassoc (http2-error-code e) +http2-errors+)) 0 (http2-error-reason e)))))
    (when (and (http2-client-goaway client)
               (loop for s being the hash-values of (http2-client-streams client) always (client-stream-done s)))
      (setf (http2-client-closed client) t))
    (unless (http2-client-closed client)
      (client-flush client))))
