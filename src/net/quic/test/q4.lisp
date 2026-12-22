;;;; quic/test/q4.lisp — Q4: what a connection carries once its handshake is
;;;; done. Streams (RFC 9000 §2, §3): Table 1 against the source's; data cut
;;;; at random, reordered and repeated, put back in order exactly once;
;;;; each of §4.5's final-size refusals; a stream the server never opened,
;;;; or past its limit, refused; what the sender frames read back whole;
;;;; and Network.framework's data echoed back to it.

(in-package #:cl-selvedge-quic-test)

(defun check-stream-table ()
  (check "RFC 9000 §2.1, Table 1: the stream types by their ID's low bits, row for row"
         (cells 9000 "stream-id-types") selvedge-quic::+stream-types+)
  (check "Table 1 applied: IDs 0 to 7 named by their low bits"
         (mapcar #'second (append selvedge-quic::+stream-types+ selvedge-quic::+stream-types+))
         (loop for id below 8 collect (stream-type-name id))))

(defun pieces (data &key (repeat t))
  "DATA cut at random into (OFFSET OCTETS FIN) pieces, shuffled, some sent
twice when REPEAT."
  (let ((pieces '()) (at 0))
    (loop while (< at (length data))
          do (let ((n (min (- (length data) at) (1+ (random 40 *random*)))))
               (push (list at (subseq data at (+ at n)) (= (+ at n) (length data))) pieces)
               (incf at n)))
    (when (zerop (length data)) (push (list 0 (selvedge-quic::make-octets 0) t) pieces))
    (when repeat
      (dolist (p (copy-list pieces))
        (when (zerop (random 3 *random*)) (push p pieces))))
    (let ((v (coerce pieces 'vector)))
      (loop for i from (1- (length v)) downto 1
            do (rotatef (aref v i) (aref v (random (1+ i) *random*))))
      (coerce v 'list))))

(defun check-reassembly ()
  (let ((wrong 0))
    (dotimes (i 300)
      (let* ((data (random-octets (random 600 *random*)))
             (stream (make-quic-stream :id 0))
             (got '()) (finished-count 0))
        (dolist (p (pieces data))
          (multiple-value-bind (octets finished) (destructuring-bind (offset octets fin) p
                                                   (stream-receive stream offset octets fin))
            (push octets got)
            (when finished (incf finished-count))))
        ;; FINISHED is reported once it is true; repeated pieces after it
        ;; report it again, but deliver nothing
        (unless (and (equalp (apply #'octets (nreverse got)) data) (plusp finished-count))
          (incf wrong))))
    (check "300 streams of random data, cut, shuffled and partly repeated: each put back in order, exactly once, and finished"
           0 wrong)))

(defun check-final-size ()
  (check "RFC 9000 §4.5: FINAL_SIZE_ERROR for a final size that changes, one below data already received, and data beyond it"
         (make-list 3 :initial-element "FINAL_SIZE_ERROR")
         (list (error-name (lambda () (let ((s (make-quic-stream :id 0)))
                                        (stream-receive s 0 (random-octets 10) t)
                                        (stream-receive s 0 (random-octets 12) t))))
               (error-name (lambda () (let ((s (make-quic-stream :id 0)))
                                        (stream-receive s 20 (random-octets 10) nil)
                                        (stream-receive s 0 (random-octets 10) t))))
               (error-name (lambda () (let ((s (make-quic-stream :id 0)))
                                        (stream-receive s 0 (random-octets 10) t)
                                        (stream-receive s 8 (random-octets 5) nil)))))))

(defun check-stream-refusals ()
  (flet ((frame-on (id)
           (lambda ()
             (selvedge-quic::receive-stream-frame
              (make-connection) (stream-frame id (random-octets 3))))))
    (check "RFC 9000 §19.8 and §4.6: data on a server-initiated stream the server never opened is STREAM_STATE_ERROR; on client stream 64 (past 16 of them) STREAM_LIMIT_ERROR; on client stream 60, none"
           '("STREAM_STATE_ERROR" "STREAM_STATE_ERROR" "STREAM_LIMIT_ERROR" :none)
           (mapcar #'error-name (list (frame-on 1) (frame-on 3) (frame-on 64) (frame-on 60))))))

(defun check-stream-sending ()
  (let ((wrong 0))
    (dotimes (i 100)
      (let* ((data (random-octets (random 3000 *random*)))
             (out (make-quic-stream :id 4 :send-limit most-positive-fixnum))
             (in (make-quic-stream :id 4))
             (got '()) (done nil))
        (stream-write out data :fin t)
        (loop for frame = (stream-frame-to-send out (+ 20 (random 1200 *random*)))
              while frame
              do (let* ((read (decode-frame (encode-frame frame))))
                   (multiple-value-bind (octets finished)
                       (stream-receive in (or (getf read :offset) 0) (getf read :stream-data) (logtest 1 (getf read :type)))
                     (push octets got)
                     (when finished (setf done t)))))
        (unless (and done (equalp (apply #'octets (nreverse got)) data)) (incf wrong))))
    (check "100 streams written and framed at random packet sizes, the frames encoded, read and reassembled: the same data, finished"
           0 wrong)))

(defun check-network-framework-echo (&key (port 4435))
  (if (not (mac-swift-p))
      (skip "Network.framework echo" "a Mac with swiftc only")
      (let ((endpoint (start-endpoint :port port :stream-handler 'echo))
            (text "Selvedge over QUIC: a stream, echoed"))
        (unwind-protect
             (multiple-value-bind (output error status)
                 (uiop:run-program (list (uiop:native-namestring (interop-client)) "127.0.0.1" (princ-to-string port)
                                         "echo" text)
                                   :output :string :error-output :string :ignore-error-status t)
               (declare (ignore error))
               (check "Network.framework sends a stream's data and ends it; this server echoes it back and ends it too"
                      (list 0 (format nil "ECHO ~a" text))
                      (list status (find-if (lambda (l) (uiop:string-prefix-p "ECHO" l))
                                            (uiop:split-string output :separator '(#\Newline))))))
          (stop-endpoint endpoint)))))

(defun run-q4 ()
  "Q4. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-stream-table #'check-reassembly #'check-final-size #'check-stream-refusals
                      #'check-stream-sending #'check-network-framework-echo
                      ;; recovery.lisp, loaded after this file
                      (lambda () (funcall 'run-recovery))
                      ;; flow.lisp
                      (lambda () (funcall 'run-flow))
                      ;; datagrams.lisp
                      (lambda () (funcall 'run-datagrams))))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q4: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
