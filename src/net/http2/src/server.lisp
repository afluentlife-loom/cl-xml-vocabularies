;;;; http2/src/server.lisp — HTTP/2 connections over TCP: a listening
;;;; socket, a thread for each connection reading what comes and writing
;;;; what its connection says to, everything started owned by the server
;;;; and stopped with it. Cleartext here, the peer knowing the server speaks
;;;; HTTP/2 (prior knowledge, RFC 9113 §3.3).

(in-package #:cl-selvedge-http2)

(defstruct (http2-server (:constructor %make-http2-server))
  "A listening socket, its accepting thread, and each connection it took:
(SOCKET THREAD CONNECTION), until it ends. LOG notes connections' ends.
TLS, when given, is (CERTIFICATES . KEY): connections are then TLS 1.3
offering ALPN \"h2\" (RFC 9113 §3.2)."
  listener
  thread
  handler
  tls
  (lock (sb-thread:make-mutex :name "http2 server"))
  (connections '())
  (log '()))

(defun send-all (socket octets)
  (loop with at = 0
        while (< at (length octets))
        do (incf at (sb-bsd-sockets:socket-send socket (subseq octets at) nil))))

(defun serve-connection (server socket)
  "One TCP connection: what is read handed to its HTTP/2 connection and
what that says written back, until the peer closes or the connection
ends; through a TLS session when the server has one, the server's HTTP/2
preface sent as soon as TLS lets it (its own Finished sent)."
  (let* ((connection (make-server-connection (http2-server-handler server)))
         (tls (and (http2-server-tls server)
                   (make-tls-server (car (http2-server-tls server)) (cdr (http2-server-tls server)))))
         (buffer (selvedge-quic::make-octets 65536)))
    (flet ((flush ()
             (if tls
                 (progn
                   (when (member (tls-session-state tls) '(:wait-finished :connected))
                     (tls-send tls (take-output connection)))
                   (send-all socket (tls-take-output tls)))
                 (send-all socket (take-output connection))))
           (ended ()
             (or (http2-connection-closed connection) (and tls (eq (tls-session-state tls) :closed)))))
      (sb-thread:with-mutex ((http2-server-lock server))
        (push (list socket sb-thread:*current-thread* connection) (http2-server-connections server)))
      (unwind-protect
           (handler-case
               (progn
                 (flush)
                 (loop
                   (multiple-value-bind (data length) (sb-bsd-sockets:socket-receive socket buffer nil)
                     (declare (ignore data))
                     (when (or (null length) (zerop length)) (return))
                     (let ((received (subseq buffer 0 length)))
                       (http2-receive connection (if tls (tls-receive tls received) received)))
                     (when (and tls (http2-connection-closed connection))
                       (flush)
                       (tls-close tls))
                     (flush)
                     (when (ended) (return)))))
             (error (e) (note connection "the socket failed: ~a" e)))
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (sb-thread:with-mutex ((http2-server-lock server))
          (setf (http2-server-connections server)
                (remove socket (http2-server-connections server) :key #'first))
          (push (append (and tls (reverse (tls-session-log tls))) (reverse (http2-connection-log connection)))
                (http2-server-log server)))))))

(defun start-http2-server (handler &key (port 0) (address #(127 0 0 1)) tls)
  "A server on ADDRESS and PORT (0: any free port; HTTP2-SERVER-PORT says
which) answering every request with HANDLER (as MAKE-SERVER-CONNECTION's);
over TLS when TLS is (CERTIFICATES . KEY), else in the clear."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
    (sb-bsd-sockets:socket-bind listener address port)
    (sb-bsd-sockets:socket-listen listener 64)
    (let ((server (%make-http2-server :listener listener :handler handler :tls tls)))
      (setf (http2-server-thread server)
            (sb-thread:make-thread
             (lambda ()
               (loop
                 (let ((socket (handler-case (sb-bsd-sockets:socket-accept listener)
                                 (error () (return)))))
                   (when socket
                     (sb-thread:make-thread (lambda () (serve-connection server socket))
                                            :name "http2 connection")))))
             :name "http2 accept"))
      server)))

(defun http2-server-port (server)
  (nth-value 1 (sb-bsd-sockets:socket-name (http2-server-listener server))))

(defun stop-http2-server (server)
  "The listener closed and its thread ended, then every connection's socket
closed and its thread waited for."
  (ignore-errors (sb-bsd-sockets:socket-close (http2-server-listener server)))
  (ignore-errors (sb-thread:join-thread (http2-server-thread server) :default nil :timeout 2))
  (let ((connections (sb-thread:with-mutex ((http2-server-lock server))
                       (copy-list (http2-server-connections server)))))
    (dolist (c connections) (ignore-errors (sb-bsd-sockets:socket-close (first c))))
    (dolist (c connections) (ignore-errors (sb-thread:join-thread (second c) :default nil :timeout 2))))
  server)
