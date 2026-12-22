;;;; quic/test/flow.lisp — Q4's flow control (RFC 9000 §4): a sender held
;;;; at the peer's limits, saying so once, and going on when they rise; a
;;;; receiver refusing data past its own; its windows moving as data is
;;;; taken; and Network.framework echoing more than either side's window,
;;;; so both sides' updates carry it.

(in-package #:cl-selvedge-quic-test)

(defun application-connection (&key (client-max-data 100000) (client-stream-data 30000))
  "A connection past its handshake, its client's limits as given, its
application keys in place, an echo handler. Its congestion window is open:
these checks are of flow control alone, on a connection nothing
acknowledges (Q5's checks hold the window)."
  ;; past its handshake, so its address validated (RFC 9000 §8.1)
  (let ((connection (make-connection :client-scid (random-octets 8) :original-dcid (random-octets 8)
                                     :address-validated t
                                     :stream-handler 'echo
                                     :congestion (selvedge-quic::make-congestion
                                                  :window most-positive-fixnum))))
    (setf (selvedge-quic::conn-client-parameters connection)
          (list :initial-max-data client-max-data :initial-max-stream-data-bidi-local client-stream-data)
          (selvedge-quic::conn-send-max-data connection) client-max-data
          (selvedge-quic::space-tx (selvedge-quic::conn-application connection)) (derive-packet-keys (random-octets 32))
          (selvedge-quic::conn-state connection) :done)
    connection))

(defun frames-sent (connection &key (now 0))
  "Every frame the connection sends now, in order (its 1-RTT packets read
back through its own keys)."
  (let ((space (selvedge-quic::conn-application connection)))
    (selvedge-quic::outgoing-datagrams connection :now now)
    (loop for sent being the hash-values of (selvedge-quic::space-sent space)
          append (selvedge-quic::sent-packet-frames sent) into frames
          finally (clrhash (selvedge-quic::space-sent space))
                  (return frames))))

(defun check-sender-limits ()
  (let* ((connection (application-connection :client-stream-data 30000))
         (data (random-octets 50000)))
    (connection-write connection 0 data :fin t)
    (let* ((first (frames-sent connection))
           (sent (reduce #'+ (remove :stream first :key (lambda (f) (getf f :frame)) :test-not #'eq)
                         :key (lambda (f) (length (getf f :stream-data))))))
      (check "RFC 9000 §4.1: 50,000 octets on a stream the client limits to 30,000: 30,000 sent, no FIN, and one STREAM_DATA_BLOCKED at 30,000"
             (list 30000 nil (list 30000))
             (list sent (some (lambda (f) (and (eq (getf f :frame) :stream) (logtest 1 (getf f :type)))) first)
                   (mapcar (lambda (f) (getf f :maximum-stream-data))
                           (remove :stream-data-blocked first :key (lambda (f) (getf f :frame)) :test-not #'eq))))
      (check "and nothing more, nor another STREAM_DATA_BLOCKED, until the limit rises"
             '() (frames-sent connection))
      (selvedge-quic::receive-packet-frames connection
                                            (list (list :frame :max-stream-data :type #x11 :stream-id 0 :maximum-stream-data 60000)))
      (let ((second (frames-sent connection)))
        (check "MAX_STREAM_DATA to 60,000: the other 20,000 sent, with the FIN"
               (list 20000 t)
               (list (reduce #'+ (remove :stream second :key (lambda (f) (getf f :frame)) :test-not #'eq)
                             :key (lambda (f) (length (getf f :stream-data))))
                     (and (some (lambda (f) (and (eq (getf f :frame) :stream) (logtest 1 (getf f :type)))) second) t)))))))

(defun check-connection-limit ()
  (let* ((connection (application-connection :client-max-data 40000 :client-stream-data 100000)))
    (connection-write connection 0 (random-octets 30000))
    (connection-write connection 4 (random-octets 30000))
    (let ((frames (frames-sent connection)))
      (check "RFC 9000 §4.1: two streams of 30,000 octets under a connection limit of 40,000: 40,000 sent in all, and one DATA_BLOCKED at 40,000"
             (list 40000 (list 40000))
             (list (reduce #'+ (remove :stream frames :key (lambda (f) (getf f :frame)) :test-not #'eq)
                           :key (lambda (f) (length (getf f :stream-data))))
                   (mapcar (lambda (f) (getf f :maximum-data))
                           (remove :data-blocked frames :key (lambda (f) (getf f :frame)) :test-not #'eq)))))))

(defun check-receiver-limits ()
  (flet ((send (connection id offset length)
           (selvedge-quic::receive-stream-frame connection (stream-frame id (random-octets length) :offset offset))))
    (check "RFC 9000 §4.1: data past a stream's window, or past the connection's, is FLOW_CONTROL_ERROR; up to them, none"
           (list "FLOW_CONTROL_ERROR" :none "FLOW_CONTROL_ERROR")
           (list (error-name (lambda () (send (application-connection) 0 (- selvedge-quic::*stream-window* 10) 11)))
                 (error-name (lambda () (send (application-connection) 0 (- selvedge-quic::*stream-window* 10) 10)))
                 (error-name (lambda ()
                               (let ((connection (application-connection))
                                     (selvedge-quic::*connection-window* selvedge-quic::*connection-window*))
                                 ;; the connection's window, over five streams at
                                 ;; their limits, with nothing taken (no handler)
                                 (setf (selvedge-quic::conn-stream-handler connection) nil
                                       (selvedge-quic::conn-receive-max-data connection) (* 4 selvedge-quic::*stream-window*))
                                 (dotimes (i 5)
                                   (send connection (* 4 i) (- selvedge-quic::*stream-window* 1000) 1000)))))))))

(defun check-window-updates ()
  (let* ((connection (application-connection))
         (window selvedge-quic::*stream-window*))
    ;; taking just over half the window moves it
    (selvedge-quic::receive-stream-frame connection (stream-frame 0 (random-octets (1+ (/ window 2)))))
    (let ((updates (remove :max-stream-data (selvedge-quic::conn-control connection)
                           :key (lambda (f) (getf f :frame)) :test-not #'eq)))
      (check "RFC 9000 §4.2: half a stream's window taken, and its limit moves a window past what was taken, as MAX_STREAM_DATA"
             (list (+ 1 (/ window 2) window))
             (mapcar (lambda (f) (getf f :maximum-stream-data)) updates)))))

(defun check-large-echo (&key (port 4438) (size 1500000))
  (if (not (mac-swift-p))
      (skip "a large echo" "a Mac with swiftc only")
      (let ((endpoint (start-endpoint :port port :stream-handler 'echo)))
        (unwind-protect
             (multiple-value-bind (output error status)
                 (uiop:run-program (list (uiop:native-namestring (interop-client)) "127.0.0.1" (princ-to-string port)
                                         "echo-bytes" (princ-to-string size))
                                   :output :string :error-output :string :ignore-error-status t)
               (declare (ignore error))
               (let ((updates (loop for c being the hash-values of (endpoint-connections endpoint)
                                    sum (selvedge-quic::conn-received-data c))))
                 (check (format nil "Network.framework echoes ~:d octets, over ~d times this server's stream window: the same octets back (this server took ~:d)"
                                size (floor size selvedge-quic::*stream-window*) updates)
                        (list 0 t)
                        (list status (and (search (format nil "ECHOED ~d OK" size) output) t)))))
          (stop-endpoint endpoint)))))

(defun run-flow ()
  (dolist (part (list #'check-sender-limits #'check-connection-limit #'check-receiver-limits
                      #'check-window-updates #'check-large-echo))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
