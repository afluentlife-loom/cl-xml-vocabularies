;;;; http2/src/link.lisp — a client's HTTP/2 connection over TLS and TCP: a
;;;; socket, a TLS client session (tls.lisp) trusting the server's chain as
;;;; selvedge-quic's VERIFY-CHAIN says, and an HTTP/2 client (client.lisp)
;;;; inside it once ALPN agrees on "h2" (RFC 9113 §3.2). One request at a
;;;; time is waited for; the connection is kept for the next, as APNs asks
;;;; its providers to do.

(in-package #:cl-selvedge-http2)

(defstruct (http2-link (:constructor %make-http2-link))
  "A client's connection to HOST: its SOCKET, TLS session and HTTP/2 client,
and a LOCK so one thread uses it at a time."
  host socket tls client
  (buffer (selvedge-quic::make-octets 65536))
  (lock (sb-thread:make-mutex :name "http2 link")))

(defun link-pump (link done &key (timeout 15))
  "Read from LINK's socket, through TLS, into its HTTP/2 client, writing back
what either says, until DONE (a function of nothing) is true; an error if
the TLS session closes first, the socket ends, or TIMEOUT seconds pass.
The deadline is kept twice. WITH-TIMEOUT around each receive keeps it where
it can interrupt a blocked receive (Linux, macOS); on SBCL for Windows it
never does (internal record of 2026-12-19 F8), so a watchman thread closes the socket a second
past the deadline, which ends the receive there (internal record of 2026-12-19 S4: the probe hung
at 30 s for a 2 s deadline before). The watchman is released at once when
the pump ends, by a semaphore, so it costs a thread, not a wait."
  (let* ((tls (http2-link-tls link))
         (client (http2-link-client link))
         (socket (http2-link-socket link))
         (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))
         (released (sb-thread:make-semaphore))
         (expired nil)
         (watchman (sb-thread:make-thread
                    (lambda ()
                      (unless (sb-thread:wait-on-semaphore released :timeout (1+ timeout))
                        (setf expired t)
                        (ignore-errors (sb-bsd-sockets:socket-close socket))))
                    :name "http2 link deadline")))
    (flet ((flush ()
             (when (and client (eq (tls-session-state tls) :connected))
               (let ((out (client-take-output client)))
                 (when (plusp (length out)) (tls-send tls out))))
             (send-all socket (tls-take-output tls)))
           (no-answer ()
             (error "No answer from ~a in ~d seconds." (http2-link-host link) timeout)))
      (unwind-protect
           (progn
             (flush)
             (loop until (funcall done)
                   do (when (eq (tls-session-state tls) :closed)
                        (error "TLS to ~a closed: ~{~a~^; ~}" (http2-link-host link) (tls-session-log tls)))
                      (when (or expired (> (get-internal-real-time) deadline))
                        (no-answer))
                      (multiple-value-bind (data length)
                          (handler-case (sb-ext:with-timeout (max 1 (ceiling (- deadline (get-internal-real-time))
                                                                             internal-time-units-per-second))
                                          (sb-bsd-sockets:socket-receive socket (http2-link-buffer link) nil))
                            (sb-ext:timeout () (values nil 0))
                            ;; the watchman closed the socket under the receive
                            (error (e) (if expired (values nil 0) (error e))))
                        (declare (ignore data))
                        (when expired (no-answer))
                        (when (null length) (error "The connection to ~a ended." (http2-link-host link)))
                        (when (plusp length)
                          (let ((application (tls-receive tls (subseq (http2-link-buffer link) 0 length))))
                            (when (and client (plusp (length application)))
                              (http2-client-receive client application))))
                        (flush))))
        (sb-thread:signal-semaphore released)
        (sb-thread:join-thread watchman :default nil)))))

(defun open-http2-link (host &key (port 443) anchors (verify t) (timeout 15))
  "A client's HTTP/2 connection to HOST on PORT over TLS: the handshake
done, the server's chain trusted for HOST by ANCHORS (the system's when
NIL), ALPN \"h2\" agreed (else an error, RFC 9113 §3.2), and the
client's preface sent."
  (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
         (address (or (selvedge-quic::ip-literal host)
                      (sb-bsd-sockets:host-ent-address (sb-bsd-sockets:get-host-by-name host))))
         (link (%make-http2-link :host host :socket socket
                                 :tls (make-tls-client host :anchors anchors :verify verify))))
    (handler-bind ((error (lambda (e) (declare (ignore e)) (ignore-errors (sb-bsd-sockets:socket-close socket)))))
      (sb-bsd-sockets:socket-connect socket address port)
      (link-pump link (lambda () (eq (tls-session-state (http2-link-tls link)) :connected)) :timeout timeout)
      (unless (equal (tls-session-protocol (http2-link-tls link)) "h2")
        (error "~a did not agree on HTTP/2 (ALPN ~s)." host (tls-session-protocol (http2-link-tls link))))
      (setf (http2-link-client link) (make-http2-client))
      (link-pump link (constantly t))
      link)))

(defun link-exchange (link request timeout)
  "REQUEST on LINK, waited for: (values RESPONSE ERROR), RESPONSE as
HTTP2-MESSAGE gives it once the server ended the stream (or as far as it
came), ERROR a reset's error or, the connection gone first, the GOAWAY's."
  (sb-thread:with-mutex ((http2-link-lock link))
    (let* ((client (http2-link-client link))
           (id (http2-send client request)))
      (link-pump link (lambda () (or (nth-value 1 (http2-message client id)) (http2-client-closed client)))
                 :timeout timeout)
      (multiple-value-bind (response done error) (http2-message client id)
        (values response
                (or error (and (not done) (http2-client-closed client)
                               (or (first (http2-client-goaway client)) "closed"))))))))

(defun http2-link-fetch (link method path &key fields body (timeout 15))
  "A request on LINK and its whole response: (values STATUS FIELDS BODY
ERROR), as HTTP2-RESPONSE gives them."
  (multiple-value-bind (response error)
      (link-exchange link (http:make-request :method method :authority (http2-link-host link) :path path
                                             :fields fields :content body)
                     timeout)
    (if response
        (values (http:response-status response) (http:response-fields response) (http:response-content response) error)
        (values nil nil (octets) error))))

(defun request-with-authority (request host)
  "REQUEST, or a copy of it naming HOST as its authority when it names none."
  (if (http:request-authority request)
      request
      (http:make-request :method (http:request-method request) :scheme (http:request-scheme request)
                         :authority host :path (http:request-path request)
                         :fields (http:request-fields request) :content (http:request-content request)
                         :trailers (http:request-trailers request))))

(defmethod http:fetch ((link http2-link) request &key (timeout 15))
  "REQUEST on LINK (its authority LINK's host when it names none), and its
whole response; HTTP:HTTP-EXCHANGE-ERROR when a reset or the connection's
end leaves it without one."
  (let ((request (request-with-authority request (http2-link-host link))))
    (multiple-value-bind (response error) (link-exchange link request timeout)
      (when (or error (null response))
        (error 'http:http-exchange-error
               :code error
               :reason (format nil "~a ~a on ~a" (http:request-method request) (http:request-path request)
                               (http2-link-host link))))
      response)))

(defun close-http2-link (link)
  "LINK ended in order: GOAWAY with NO_ERROR (RFC 9113 §6.8), close_notify
(RFC 8446 §6.1), the socket closed."
  (ignore-errors
   (let ((client (http2-link-client link)) (tls (http2-link-tls link)))
     (when (and client (eq (tls-session-state tls) :connected))
       (client-emit client :goaway :last-stream-id 0 :error-code 0 :additional-debug-data (octets))
       (tls-send tls (client-take-output client)))
     (tls-close tls)
     (send-all (http2-link-socket link) (tls-take-output tls))))
  (ignore-errors (sb-bsd-sockets:socket-close (http2-link-socket link)))
  link)

;;; A concurrent link: many requests in flight on one connection, from as
;;; many threads (RFC 9113 §5: streams are independent). It is an
;;; HTTP2-LINK, which only it uses, and a thread reading from it; the
;;; link's lock is held to send and to take what comes, never while
;;; waiting. The serial link above stays as it is for APNs.

(defstruct (http2-concurrent-link (:constructor %make-http2-concurrent-link (link)))
  "LINK, the HTTP2-LINK carrying the connection; READER, the thread reading
from it; READY, the waitqueue its callers wait on; FAILURE, why reading
stopped, once it has; CLOSING, set to stop it."
  link reader
  (ready (sb-thread:make-waitqueue :name "http2 concurrent link"))
  (failure nil)
  (closing nil))

(defun link-flush (link)
  "What LINK's HTTP/2 client has to say, through TLS, onto its socket; the
caller holds LINK's lock."
  (let ((tls (http2-link-tls link)))
    (when (eq (tls-session-state tls) :connected)
      (let ((out (client-take-output (http2-link-client link))))
        (when (plusp (length out)) (tls-send tls out))))
    (send-all (http2-link-socket link) (tls-take-output tls))))

(defun concurrent-reader (clink)
  "CLINK's reading thread: from the socket (the lock not held), through TLS
into the HTTP/2 client and back out (the lock held), every waiter woken
after each read; until CLINK is closing, the client closed, or the
connection ended or failed (FAILURE then saying which)."
  (let* ((link (http2-concurrent-link-link clink))
         (lock (http2-link-lock link))
         (socket (http2-link-socket link))
         (buffer (http2-link-buffer link)))
    (unwind-protect
         (handler-case
             (loop until (or (http2-concurrent-link-closing clink)
                             (http2-client-closed (http2-link-client link)))
                   do (let ((length (handler-case (sb-ext:with-timeout 0.25
                                                    (nth-value 1 (sb-bsd-sockets:socket-receive socket buffer nil)))
                                      (sb-ext:timeout () 0))))
                        (when (null length) (error "The connection to ~a ended." (http2-link-host link)))
                        (when (plusp length)
                          (sb-thread:with-mutex (lock)
                            (let ((application (tls-receive (http2-link-tls link) (subseq buffer 0 length))))
                              (when (eq (tls-session-state (http2-link-tls link)) :closed)
                                (error "TLS to ~a closed: ~{~a~^; ~}" (http2-link-host link)
                                       (tls-session-log (http2-link-tls link))))
                              (when (plusp (length application))
                                (http2-client-receive (http2-link-client link) application))
                              (link-flush link)
                              (sb-thread:condition-broadcast (http2-concurrent-link-ready clink)))))))
           (error (e) (setf (http2-concurrent-link-failure clink) (princ-to-string e))))
      (sb-thread:with-mutex (lock)
        (unless (http2-concurrent-link-failure clink)
          (setf (http2-concurrent-link-failure clink) "closed"))
        (sb-thread:condition-broadcast (http2-concurrent-link-ready clink))))))

(defun open-http2-concurrent-link (host &rest options &key port anchors verify timeout)
  "A concurrent HTTP/2 connection to HOST: opened as OPEN-HTTP2-LINK opens
one (OPTIONS are its), then read by a thread of its own, so that any number
of threads may each have requests in flight on it at once."
  (declare (ignore port anchors verify timeout))
  (let ((clink (%make-http2-concurrent-link (apply #'open-http2-link host options))))
    (setf (http2-concurrent-link-reader clink)
          (sb-thread:make-thread #'concurrent-reader :name (format nil "http2 reader ~a" host)
                                                     :arguments (list clink)))
    clink))

(defun concurrent-exchange (clink request timeout)
  "REQUEST on CLINK, sent on a stream of its own and waited for, other
requests in flight beside it: (values RESPONSE ERROR) as LINK-EXCHANGE
gives them, ERROR also the reader's failure or \"timeout\"."
  (let* ((link (http2-concurrent-link-link clink))
         (client (http2-link-client link))
         (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (sb-thread:with-mutex ((http2-link-lock link))
      (when (http2-concurrent-link-failure clink)
        (return-from concurrent-exchange (values nil (http2-concurrent-link-failure clink))))
      (let ((id (http2-send client request)))
        (link-flush link)
        (loop until (or (nth-value 1 (http2-message client id))
                        (http2-client-closed client)
                        (http2-concurrent-link-failure clink)
                        (>= (get-internal-real-time) deadline))
              do (sb-thread:condition-wait (http2-concurrent-link-ready clink) (http2-link-lock link)
                                           :timeout (max 0.01 (/ (- deadline (get-internal-real-time))
                                                                 internal-time-units-per-second))))
        (multiple-value-bind (response done error) (http2-message client id)
          (values response
                  (or error
                      (and (not done)
                           (cond ((http2-client-closed client) (or (first (http2-client-goaway client)) "closed"))
                                 ((http2-concurrent-link-failure clink))
                                 (t "timeout"))))))))))

(defun close-http2-concurrent-link (clink)
  "CLINK's connection ended in order as CLOSE-HTTP2-LINK ends one (GOAWAY,
close_notify, the socket closed), under the link's lock so the reader is not
mid-flush; then its reader, its receive ended by the close, joined. The close
comes first because on SBCL for Windows the reader's timeout never interrupts
a blocked receive and a shutdown does not end one; only closing the socket
does (internal record of 2026-12-19 F8, the probe's V7)."
  (setf (http2-concurrent-link-closing clink) t)
  (let ((link (http2-concurrent-link-link clink)))
    (sb-thread:with-mutex ((http2-link-lock link))
      (close-http2-link link)))
  (let ((reader (http2-concurrent-link-reader clink)))
    (when reader (sb-thread:join-thread reader :default nil)))
  clink)

(defmethod http:fetch ((clink http2-concurrent-link) request &key (timeout 15))
  "REQUEST on CLINK beside whatever else is in flight on it (its authority
the link's host when it names none), and its whole response;
HTTP:HTTP-EXCHANGE-ERROR when it is left without one."
  (let* ((host (http2-link-host (http2-concurrent-link-link clink)))
         (request (request-with-authority request host)))
    (multiple-value-bind (response error) (concurrent-exchange clink request timeout)
      (when (or error (null response))
        (error 'http:http-exchange-error
               :code error
               :reason (format nil "~a ~a on ~a" (http:request-method request) (http:request-path request) host)))
      response)))

(defun apns-push (link provider device-token payload &key topic (push-type "alert") priority expiration collapse-id id)
  "PAYLOAD (a JSON text, {\"aps\":{\"alert\":\"...\"}} say) pushed to the
device whose token is DEVICE-TOKEN (hex), over LINK to APNs, as PROVIDER
for the app TOPIC (its bundle ID), with the other fields APNS-FIELDS
takes. (values STATUS REASON APNS-ID): 200 when APNs took it, else its
status and the reason its JSON body gives."
  (multiple-value-bind (status fields body)
      (http2-link-fetch link "POST" (format nil "/3/device/~a" device-token)
                        :fields (apns-fields provider topic :push-type push-type :priority priority
                                                            :expiration expiration :collapse-id collapse-id :id id)
                        :body payload)
    (values status (apns-reason body) (cdr (assoc "apns-id" fields :test #'string=)))))
