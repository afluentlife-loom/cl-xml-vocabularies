;;;; http3/src/server.lisp — an HTTP/3 server (RFC 9114): a selvedge-quic
;;;; endpoint speaking "h3" (RFC 9114 §3.1), each connection's session
;;;; (session.lisp) answering its requests with one handler, as an HTTP/2
;;;; server of selvedge-http2 does.

(in-package #:cl-selvedge-http3)

(defstruct (http3-server (:constructor %make-http3-server (endpoint handler)))
  "An HTTP/3 server: its QUIC ENDPOINT, and the HANDLER answering each
request, (lambda (request)) a selvedge-http response."
  endpoint handler)

(defun start-http3-server (handler &key (port 443) (address #(127 0 0 1)) certificate-file key-file reset-key)
  "An HTTP/3 server on UDP PORT at ADDRESS answering every request with
HANDLER (HTTP:ANSWER: a handler that fails is answered for with 500): ALPN
\"h3\" (RFC 9114 §3.1), its certificate and RESET-KEY as START-ENDPOINT
takes them; a hundred requests open at once on each connection, as
RFC 9114 §6.1 recommends at the least. Return the server."
  (multiple-value-bind (stream-handler ready-handler reset-handler) (session-handlers :server handler)
    (%make-http3-server (q:start-endpoint :port port :address address :certificate-file certificate-file
                                          :key-file key-file :reset-key reset-key :alpn '("h3")
                                          :stream-handler stream-handler :ready-handler ready-handler
                                          :reset-handler reset-handler :max-streams 100)
                        handler)))

(defun server-sessions (server)
  "Each of SERVER's connections still open with its HTTP/3 session, as
(CONNECTION . SESSION)."
  (let ((endpoint (http3-server-endpoint server)))
    (sb-thread:with-recursive-lock ((q:endpoint-lock endpoint))
      (loop for connection being the hash-values of (q:endpoint-connections endpoint)
            for session = (q:conn-application-state connection)
            when (and session (not (q:conn-closed connection)))
              collect (cons connection session)))))

(defun http3-server-goaway (server)
  "A GOAWAY on each of SERVER's connections (RFC 9114 §5.2): the requests
come so far are answered, any after rejected with H3_REQUEST_REJECTED.
Return the IDs sent, a list."
  (let ((endpoint (http3-server-endpoint server)) (ids '()))
    (loop for (connection . session) in (server-sessions server)
          do (q:endpoint-send endpoint connection (lambda () (push (send-goaway session) ids))))
    ids))

(defun stop-http3-server (server &key (grace 1))
  "SERVER shut down gracefully (RFC 9114 §5.2): a GOAWAY on each connection,
up to GRACE seconds for the requests in hand to be answered, then each
connection closed with H3_NO_ERROR (RFC 9114 §5.3) and the endpoint
stopped."
  (let ((endpoint (http3-server-endpoint server)))
    (http3-server-goaway server)
    (loop with until = (+ (get-internal-real-time) (* grace internal-time-units-per-second))
          while (and (< (get-internal-real-time) until)
                     (sb-thread:with-recursive-lock ((q:endpoint-lock endpoint))
                       (loop for (nil . session) in (server-sessions server)
                               thereis (loop for message being the hash-values of (session-messages session)
                                               thereis (not (message-done message))))))
          do (sleep 0.01))
    (loop for (connection . nil) in (server-sessions server)
          do (q:close-connection endpoint connection (h3-code "H3_NO_ERROR") "shutting down"))
    (sleep 0.05)
    (q:stop-endpoint endpoint)
    server))
