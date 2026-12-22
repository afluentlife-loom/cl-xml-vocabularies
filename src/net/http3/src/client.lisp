;;;; http3/src/client.lisp — an HTTP/3 client (RFC 9114): a selvedge-quic
;;;; client connection speaking "h3" (RFC 9114 §3.1), its session
;;;; (session.lisp) carrying requests, HTTP:FETCH over it as over
;;;; selvedge-http2's links.

(in-package #:cl-selvedge-http3)

(defstruct (http3-client (:constructor %make-http3-client (endpoint connection host)))
  "An HTTP/3 connection to a server: the QUIC ENDPOINT of its own and
CONNECTION, HOST the authority of a request that names none."
  endpoint connection host)

(defun http3-connect (address port &key host anchors (verify t) (timeout 5))
  "An HTTP/3 connection to the server at ADDRESS and UDP PORT, ALPN \"h3\"
(RFC 9114 §3.1); HOST, ANCHORS and VERIFY as CONNECT-ENDPOINT takes them.
Its session's SETTINGS sent at once (RFC 9114 §7.2.4.2). Signals an error
when no connection is made within TIMEOUT seconds."
  (multiple-value-bind (stream-handler ready-handler reset-handler) (session-handlers :client nil)
    (multiple-value-bind (connection endpoint)
        (q:connect-endpoint address port :host host :alpn '("h3") :anchors anchors :verify verify
                                         :stream-handler stream-handler :ready-handler ready-handler
                                         :reset-handler reset-handler :timeout timeout)
      (unless (and (member (q:conn-state connection) '(:established :done)) (not (q:conn-closed connection)))
        (q:stop-endpoint endpoint)
        (error "No HTTP/3 connection to ~a:~d: ~a" address port
               (cond ((q:conn-close-reason connection) (format nil "~s" (q:conn-close-reason connection)))
                     ((q:conn-closed connection) "closed at this end before it was ready")
                     (t (format nil "no answer within ~d s" timeout)))))
      (q:endpoint-send endpoint connection (lambda () (ensure-session connection :client nil)))
      (%make-http3-client endpoint connection (or host (and (stringp address) address)
                                                  (format nil "~{~d~^.~}" (coerce address 'list)))))))

(defun http3-send (client request)
  "REQUEST sent on a new request stream of CLIENT's connection, run under
its endpoint's lock: HEADERS, DATA when it has content, HEADERS for its
trailers, then the stream's end (RFC 9114 §4.1). Return its stream ID, or
NIL while the server's MAX_STREAMS holds it (RFC 9000 §4.6). An error,
before anything is sent, after a GOAWAY (RFC 9114 §5.2: no new requests on
the connection) or for a header section past the server's
SETTINGS_MAX_FIELD_SECTION_SIZE (RFC 9114 §4.2.2)."
  (let* ((connection (http3-client-connection client))
         (session (q:conn-application-state connection))
         (fields (request-field-section request))
         (limit (setting (session-peer-settings session) :max-field-section-size)))
    (when (session-goaway-received session)
      (error 'http:http-exchange-error :code "H3_REQUEST_REJECTED"
                                       :reason "the server sent a GOAWAY: no new requests (RFC 9114 §5.2)"))
    (when (and limit (> (field-section-size fields) limit))
      (error 'http:http-exchange-error
             :reason (format nil "a header section of ~d, past the server's limit of ~d (RFC 9114 §4.2.2)"
                             (field-section-size fields) limit)))
    (let ((id (q:open-local-stream connection)))
      (when id
        (let ((message (make-h3-message id))
              (encoder (session-encoder session))
              (content (http:content-octets (http:request-content request)))
              (trailers (outgoing-fields (http:request-trailers request))))
          (setf (message-request message) request
                (gethash id (session-messages session)) message)
          (q:connection-write connection id
                              (octets (encode-h3-frame :headers (encode-field-section encoder id fields))
                                      (if (plusp (length content)) (encode-h3-frame :data content) (octets))
                                      (if trailers (encode-h3-frame :headers (encode-field-section encoder id trailers)) (octets)))
                              :fin t)))
      id)))

(defun http3-exchange (client request timeout)
  "REQUEST sent on CLIENT (HTTP3-SEND, waiting while the server's stream
limit holds it) and its message waited for, up to TIMEOUT seconds:
(values RESPONSE ERROR), ERROR the name of the error that left it without
one. At TIMEOUT the request is cancelled, H3_REQUEST_CANCELLED each way
(RFC 9114 §4.1.1)."
  (let* ((endpoint (http3-client-endpoint client))
         (connection (http3-client-connection client))
         (session (q:conn-application-state connection))
         (until (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))
         (id nil) (failure nil))
    (flet ((ended ()
             ;; the connection's error, by name
             (or (session-error session)
                 (let ((code (getf (q:conn-close-reason connection) :code)))
                   (if code (h3-code-name code) "the connection closed")))))
      (loop (q:endpoint-send endpoint connection
                             (lambda () (handler-case (setf id (http3-send client request))
                                          (error (e) (setf failure e)))))
            (when failure (error failure))
            (when id (return))
            (when (or (q:conn-closed connection) (> (get-internal-real-time) until))
              (return-from http3-exchange (values nil (if (q:conn-closed connection) (ended) "H3_REQUEST_CANCELLED"))))
            (sleep 0.005))
      (loop (let ((message (sb-thread:with-recursive-lock ((q:endpoint-lock endpoint))
                             (gethash id (session-messages session)))))
              (when (message-done message)
                (sb-thread:with-recursive-lock ((q:endpoint-lock endpoint))
                  (remhash id (session-messages session)))
                (return (values (message-response message) (message-error message))))
              (when (q:conn-closed connection)
                (return (values nil (ended))))
              (when (> (get-internal-real-time) until)
                (q:endpoint-send endpoint connection
                                 (lambda () (unless (message-done message)
                                              (end-message session id "H3_REQUEST_CANCELLED"))))
                (return (values (message-response message) (or (message-error message) "H3_REQUEST_CANCELLED"))))
              (sleep 0.002))))))

(defmethod http:fetch ((client http3-client) request &key (timeout 15))
  "REQUEST on CLIENT (its authority CLIENT's host when it names none), and
its whole response; HTTP:HTTP-EXCHANGE-ERROR, its code the HTTP/3 error's
name, when a reset, a GOAWAY, the connection's end or TIMEOUT leaves it
without one."
  (let ((request (if (http:request-authority request)
                     request
                     (http:make-request :method (http:request-method request) :scheme (http:request-scheme request)
                                        :authority (http3-client-host client) :path (http:request-path request)
                                        :fields (http:request-fields request) :content (http:request-content request)
                                        :trailers (http:request-trailers request)))))
    (multiple-value-bind (response error) (http3-exchange client request timeout)
      (when (or error (null response))
        (error 'http:http-exchange-error
               :code error
               :reason (format nil "~a ~a on ~a" (http:request-method request) (http:request-path request)
                               (http3-client-host client))))
      response)))

(defun http3-reprioritize (client id priority)
  "Ask the server to send stream ID's response at PRIORITY, (URGENCY
INCREMENTAL), from now on: a PRIORITY_UPDATE on the control stream
(RFC 9218 §7.2), its value the Priority field's (RFC 9218 §5), empty for
the defaults (RFC 9218 §7). Return ID."
  (let ((connection (http3-client-connection client)))
    (q:endpoint-send (http3-client-endpoint client) connection
                     (lambda ()
                       (q:connection-write connection (session-control (q:conn-application-state connection))
                                           (encode-h3-frame :priority-update
                                                            (octets (q:encode-varint id)
                                                                    (map 'list #'char-code (or (http:priority-field-value priority) "")))))))
    id))

(defun http3-close (client)
  "CLIENT's connection closed: a GOAWAY (RFC 9114 §5.2), then the
connection closed with H3_NO_ERROR (RFC 9114 §5.3), and its endpoint
stopped."
  (let ((endpoint (http3-client-endpoint client))
        (connection (http3-client-connection client)))
    (q:endpoint-send endpoint connection (lambda () (send-goaway (q:conn-application-state connection) 0)))
    (q:close-connection endpoint connection (h3-code "H3_NO_ERROR"))
    (sleep 0.02)
    (q:stop-endpoint endpoint)
    client))
