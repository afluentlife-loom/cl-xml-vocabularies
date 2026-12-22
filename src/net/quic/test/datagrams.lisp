;;;; quic/test/datagrams.lisp — Q4's DATAGRAM frames (RFC 9221): one
;;;; larger than this server announced refused, none sent to a client that
;;;; announced none, a lost one never sent again, and Network.framework's
;;;; datagram echoed back to it.

(in-package #:cl-selvedge-quic-test)

(defun datagram-frame (data)
  (list :frame :datagram :type #x31 :length (length data) :datagram-data data))

(defun check-datagram-rules ()
  (check "RFC 9221 §3: a DATAGRAM frame over this server's 65,535 is PROTOCOL_VIOLATION; one within it, none"
         (list "PROTOCOL_VIOLATION" :none)
         (list (error-name (lambda () (selvedge-quic::receive-packet-frames
                                       (application-connection) (list (datagram-frame (random-octets 65535))))))
               (error-name (lambda () (selvedge-quic::receive-packet-frames
                                       (application-connection) (list (datagram-frame (random-octets 1000))))))))
  (let ((silent (application-connection))
        (willing (application-connection)))
    (setf (getf (selvedge-quic::conn-client-parameters willing) :max-datagram-frame-size) 1200)
    (check "RFC 9221 §3: nothing is sent to a client that announced no max_datagram_frame_size, nor a frame over the one it did"
           (list nil t nil)
           (list (connection-send-datagram silent (random-octets 10))
                 (connection-send-datagram willing (random-octets 1000))
                 (connection-send-datagram willing (random-octets 1200)))))
  (let* ((connection (application-connection))
         (space (selvedge-quic::conn-application connection)))
    (setf (getf (selvedge-quic::conn-client-parameters connection) :max-datagram-frame-size) 1200)
    (connection-send-datagram connection (random-octets 100))
    (connection-write connection 0 (random-octets 50) :fin t)
    (selvedge-quic::outgoing-datagrams connection :now 0)
    ;; packets after it acknowledged, far past the packet threshold
    (setf (selvedge-quic::space-largest-acked space) 10)
    (selvedge-quic::detect-lost-packets connection :application 1000)
    (let ((again (selvedge-quic::space-retransmit space)))
      (check "RFC 9221 §5: a lost packet's STREAM frame is sent again, its DATAGRAM frame not"
             (list t nil)
             (list (and (find :stream again :key (lambda (f) (getf f :frame))) t)
                   (find :datagram again :key (lambda (f) (getf f :frame))))))))

(defun check-network-framework-datagram (&key (port 4439))
  (if (not (mac-swift-p))
      (skip "Network.framework datagram" "a Mac with swiftc only")
      (let ((endpoint (start-endpoint :port port :datagram-handler 'echo-datagram))
            (text "a slider at 0.42"))
        (unwind-protect
             (multiple-value-bind (output error status)
                 (uiop:run-program (list (uiop:native-namestring (interop-client)) "127.0.0.1" (princ-to-string port)
                                         "datagram" text)
                                   :output :string :error-output :string :ignore-error-status t)
               (declare (ignore error))
               (check "Network.framework sends a QUIC datagram (RFC 9221); this server sends it back as one"
                      (list 0 t)
                      (list status (and (search (format nil "DATAGRAM ~a" text) output) t))))
          (stop-endpoint endpoint)))))

(defun run-datagrams ()
  (dolist (part (list #'check-datagram-rules #'check-network-framework-datagram))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
