;;;; quic/test/recovery.lisp — Q4's loss recovery against RFC 9002: its
;;;; constants (§A.2) read from its prose; its estimator (§5.3) and probe
;;;; timeout (§6.2.1) run as the RFC prints them, line for line, beside the
;;;; source's; packet and time thresholds (§6.1) and the probe's backoff
;;;; (§6.2) on a clock the test drives; and an echo through a relay that
;;;; loses datagrams both ways.

(in-package #:cl-selvedge-quic-test)

;;; ── The RFC's statements, run ───────────────────────────────────────
;;;
;;; RFC 9002 prints its estimator as lines "name = expression", some
;;; behind "if (condition):". These are read and run as they are: numbers
;;; (3/4 a fraction), names (with spaces, as "handshake confirmed"), + - *
;;; /, comparisons, parentheses, abs, min and max.

(defun statement-line (rfc section figure index)
  "Statement INDEX of FIGURE in SECTION of RFC as the RFC prints it: its
name, derivation and value rejoined (the lifter splits at every \"=\", a
\">=\" too)."
  (let ((parts (xpath (format nil "~a/figure[@n = ~d]/statement[~d] ! string-join((@name, @derivation, @value), '=')"
                              (section-path section) figure index)
                      (semantic rfc))))
    (if (listp parts) (first parts) parts)))

(defun statement-lines (rfc section figure)
  (loop for i from 1
        for line = (statement-line rfc section figure i)
        while (and line (plusp (length line)))
        collect line))

(defun tokenize-expression (text)
  (let ((tokens '()) (i 0) (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (cond ((member c '(#\Space #\Tab)) (incf i))
                     ((digit-char-p c)
                      (let ((end (or (position-if-not #'digit-char-p text :start i) n)))
                        (push (parse-integer text :start i :end end) tokens)
                        (setf i end)))
                     ((alpha-char-p c)
                      (let ((end (or (position-if-not (lambda (c) (or (alphanumericp c) (char= c #\_))) text :start i) n)))
                        (push (subseq text i end) tokens)
                        (setf i end)))
                     ((and (< (1+ i) n) (member (subseq text i (+ i 2)) '(">=" "<=") :test #'string=))
                      (push (intern (subseq text i (+ i 2)) :keyword) tokens)
                      (incf i 2))
                     (t (push (intern (string c) :keyword) tokens) (incf i)))))
    (nreverse tokens)))

(defun evaluate-expression (text environment)
  "TEXT, an RFC's arithmetic, in ENVIRONMENT (an alist of name to value; a
run of words, as \"handshake confirmed\", is one name)."
  (let ((tokens (tokenize-expression text)))
    (labels ((peek () (first tokens))
             (next () (pop tokens))
             (value-of (name)
               (let ((entry (assoc name environment :test #'string=)))
                 (unless entry (error "No ~s in the environment." name))
                 (cdr entry)))
             (primary ()
               (let ((token (next)))
                 (cond ((integerp token) token)
                       ((eq token :|(|) (prog1 (comparison) (next)))
                       ((eq token :-) (- (primary)))
                       ((and (stringp token) (eq (peek) :|(|))
                        (next)
                        (let ((arguments (list (comparison))))
                          (loop while (eq (peek) :|,|) do (next) (push (comparison) arguments))
                          (next)
                          (apply (cond ((string= token "abs") #'abs) ((string= token "min") #'min)
                                       ((string= token "max") #'max) (t (error "No function ~s." token)))
                                 (nreverse arguments))))
                       ((stringp token)
                        ;; words run together into one name
                        (let ((name token))
                          (loop while (stringp (peek)) do (setf name (format nil "~a ~a" name (next))))
                          (value-of name)))
                       (t (error "Unexpected ~s in ~s." token text)))))
             (term ()
               (let ((value (primary)))
                 (loop (case (peek)
                         (:* (next) (setf value (* value (primary))))
                         (:/ (next) (setf value (/ value (primary))))
                         (t (return value))))))
             (sum ()
               (let ((value (term)))
                 (loop (case (peek)
                         (:+ (next) (setf value (+ value (term))))
                         (:- (next) (setf value (- value (term))))
                         (t (return value))))))
             (comparison ()
               (let ((value (sum)))
                 (case (peek)
                   (:>= (next) (>= value (sum)))
                   (:> (next) (> value (sum)))
                   (:<= (next) (<= value (sum)))
                   (:< (next) (< value (sum)))
                   (t value)))))
      (comparison))))

(defun run-statements (lines environment &key skip)
  "Each line \"[if (condition):] name = expression\" run in order in
ENVIRONMENT, an alist, which is returned as the lines leave it. Lines
naming one of SKIP (given from outside) are passed over."
  (dolist (line lines environment)
    (multiple-value-bind (match groups)
        (cl-ppcre:scan-to-strings "^\\s*(?:if \\((.*)\\):\\s*)?([A-Za-z_ ]+?)\\s*=\\s*(.*)$" line)
      (unless match (error "Not a statement: ~s." line))
      (let ((condition (aref groups 0)) (name (aref groups 1)) (expression (aref groups 2)))
        (unless (member name skip :test #'string=)
          (when (or (null condition) (evaluate-expression condition environment))
            (let ((value (evaluate-expression expression environment)))
              (setf environment (acons name value (remove name environment :key #'car :test #'string=))))))))))

;;; ── The checks ──────────────────────────────────────────────────────

(defun check-recovery-constants ()
  (let ((prose (semantic-value 9002 (format nil "string-join(~a/block, ' ')" (section-path "a.2")))))
    (flet ((recommended (name)
             (aref (nth-value 1 (cl-ppcre:scan-to-strings
                                 (format nil "~a:.*?The value recommended in Section [0-9.]+ is ([0-9/]+)" name)
                                 prose))
                   0))
           (recommends (name)
             (aref (nth-value 1 (cl-ppcre:scan-to-strings
                                 (format nil "~a:.*?recommends a value of ([0-9]+) ms" name) prose))
                   0)))
      (check "RFC 9002 §A.2: kPacketThreshold, kTimeThreshold, kGranularity and kInitialRtt, as its prose recommends them"
             (list (recommended "kPacketThreshold") (recommended "kTimeThreshold")
                   (recommends "kGranularity") (recommended "kInitialRtt"))
             (list (princ-to-string selvedge-quic::+packet-threshold+) (princ-to-string selvedge-quic::+time-threshold+)
                   (princ-to-string selvedge-quic::+granularity+) (princ-to-string selvedge-quic::+initial-rtt+))))))

(defun update-rtt-pseudocode ()
  "RFC 9002 §A.7's UpdateRtt as statements: (values FIRST REST), the
lines for the first sample and for every one after, each \"[if (c):]
name = expression\", its comments left out."
  (let* ((text (semantic-value 9002 (format nil "string(~a/figure[1])" (section-path "a.7"))))
         (lines (uiop:split-string text :separator '(#\Newline)))
         (body (rest (member-if (lambda (l) (uiop:string-prefix-p "UpdateRtt(" l)) lines)))
         (statements '()) (pending nil))
    (dolist (line body)
      (let ((code (string-trim " " (subseq line 0 (or (search "//" line) (length line))))))
        (cond ((zerop (length code)))
              ((and (uiop:string-prefix-p "if (" code) (uiop:string-suffix-p code ":"))
               (setf pending code))
              (t (push (if pending (format nil "~a ~a" pending code) code) statements)
                 (setf pending nil)))))
    (setf statements (nreverse statements))
    ;; the first sample's block, behind its if, ends at its return
    (let ((return (position "return" statements :test #'search)))
      (values (mapcar (lambda (s) (let ((p (search "): " s))) (if p (subseq s (+ p 3)) s)))
                      (subseq statements 0 return))
              (subseq statements (1+ return))))))

(defun check-rtt-estimator ()
  (multiple-value-bind (first-lines lines) (update-rtt-pseudocode)
    (let ((first-lines (remove-if (lambda (l) (search "now()" l)) first-lines))
          (wrong '()))
      (dotimes (trial 50)
        (let* ((rtt (selvedge-quic::make-rtt :max-ack-delay 25))
               (confirmed (zerop (random 2 *random*)))
               (environment '()))
          (dotimes (i (+ 1 (random 30 *random*)))
            (let ((sample (+ 5 (random 400 *random*))) (ack-delay (random 60 *random*)))
              (selvedge-quic::update-rtt rtt sample ack-delay :handshake-confirmed confirmed)
              (setf environment
                    (run-statements (if (zerop i) first-lines lines)
                                    (list* (cons "latest_rtt" sample) (cons "ack_delay" ack-delay)
                                           (cons "max_ack_delay" 25) (cons "handshake confirmed" confirmed)
                                           (remove-if (lambda (e) (member (car e) '("latest_rtt" "ack_delay")
                                                                          :test #'string=))
                                                      environment))))
              (unless (and (= (cdr (assoc "smoothed_rtt" environment :test #'string=)) (selvedge-quic::rtt-smoothed rtt))
                           (= (cdr (assoc "rttvar" environment :test #'string=)) (selvedge-quic::rtt-variation rtt))
                           (= (cdr (assoc "min_rtt" environment :test #'string=)) (selvedge-quic::rtt-min rtt)))
                (push (list trial i) wrong))))))
      (check (format nil "RFC 9002 §A.7: UpdateRtt's lines (~d, and ~d for the first sample) run as printed, beside UPDATE-RTT, over 50 random runs of samples: min_rtt, smoothed_rtt and rttvar exactly the same"
                     (length lines) (length first-lines))
             '() (subseq wrong 0 (min 3 (length wrong))))
      ;; §5.3's figure prints smoothed_rtt's line before rttvar_sample's,
      ;; which, run in that order, takes the new smoothed_rtt; §A.7 takes
      ;; the old one, as the source does. The figure is not a program.
      (let* ((figure (statement-lines 9002 "5.3" 3))
             (smoothed (position-if (lambda (l) (uiop:string-prefix-p "smoothed_rtt" l)) figure))
             (sample (position-if (lambda (l) (uiop:string-prefix-p "rttvar_sample" l)) figure)))
        (check "RFC 9002 §5.3's figure prints smoothed_rtt before rttvar_sample (so it is not run as a program; §A.7 is)"
               t (and smoothed sample (< smoothed sample) t))))))

(defun check-probe-timeout ()
  (let ((line (first (statement-lines 9002 "6.2.1" 1)))
        (connection (make-connection))
        (wrong '()))
    (dotimes (i 50)
      (let ((rtt (selvedge-quic::conn-rtt connection)))
        (setf (selvedge-quic::rtt-smoothed rtt) (+ 1 (random 500 *random*))
              (selvedge-quic::rtt-variation rtt) (random 300 *random*)
              (selvedge-quic::rtt-max-ack-delay rtt) (random 50 *random*))
        ;; §6.2.1: max_ack_delay counts in the application space only
        (dolist (application '(nil t))
          (let ((rfc (cdr (assoc "PTO" (run-statements (list line)
                                                       (list (cons "smoothed_rtt" (selvedge-quic::rtt-smoothed rtt))
                                                             (cons "rttvar" (selvedge-quic::rtt-variation rtt))
                                                             (cons "kGranularity" selvedge-quic::+granularity+)
                                                             (cons "max_ack_delay" (if application (selvedge-quic::rtt-max-ack-delay rtt) 0))))
                                 :test #'string=)))
                (ours (+ (selvedge-quic::probe-timeout connection)
                         (if application (selvedge-quic::rtt-max-ack-delay rtt) 0))))
            (unless (= rfc ours) (push (list i application rfc ours) wrong))))))
    (check (format nil "RFC 9002 §6.2.1: \"~a\" run as printed, beside the source's, 100 times" line)
           '() wrong)))

(defun test-connection ()
  "A connection with Handshake keys each way and a client to send to, its
handshake under way."
  ;; its address taken as validated (RFC 9000 §8.1): these checks are of
  ;; recovery, not of the amplification limit
  (let ((connection (make-connection :client-scid (random-octets 8) :original-dcid (random-octets 8)
                                     :address-validated t)))
    (setf (selvedge-quic::space-tx (selvedge-quic::conn-handshake connection)) (derive-packet-keys (random-octets 32))
          (selvedge-quic::conn-state connection) :handshake)
    connection))

(defun send-handshake-packets (connection count now)
  "COUNT Handshake packets of 100 octets of CRYPTO data each, sent at NOW."
  (let ((space (selvedge-quic::conn-handshake connection)))
    (dotimes (i count)
      (setf (selvedge-quic::space-crypto-out space) (octets (selvedge-quic::space-crypto-out space) (random-octets 100)))
      (selvedge-quic::outgoing-datagrams connection :now now :size 220))))

(defun check-loss-thresholds ()
  (let* ((connection (test-connection))
         (space (selvedge-quic::conn-handshake connection)))
    (send-handshake-packets connection 10 0)
    (let ((lost (selvedge-quic::on-ack-received connection :handshake (ack-frame '((9 . 9))) 10)))
      (declare (ignore lost))
      (check "RFC 9002 §6.1.1: packets 0-9 sent, 9 acknowledged: 0-6 lost by the packet threshold (3), 7 and 8 kept, a loss time set for them; the lost packets' CRYPTO frames to be sent again"
             (list '(7 8) t 7)
             (list (sort (loop for k being the hash-keys of (selvedge-quic::space-sent space) collect k) #'<)
                   (and (selvedge-quic::space-loss-time space) t)
                   (count :crypto (selvedge-quic::space-retransmit space) :key (lambda (f) (getf f :frame)))))
      (multiple-value-bind (time level kind) (selvedge-quic::loss-detection-timer connection)
        (check "RFC 9002 §6.1.2: the timer is the loss time, 9/8 of the RTT (10 ms, the first sample) after 7 and 8 were sent"
               (list 45/4 :handshake :loss) (list time level kind)))
      (selvedge-quic::on-loss-detection-timeout connection 12)
      (check "RFC 9002 §6.1.2: when it fires, 7 and 8 are lost by time too, and every lost packet's data is sent again in new packets"
             '(nil t)
             (list (gethash 7 (selvedge-quic::space-sent space))
                   (and (null (selvedge-quic::space-retransmit space))
                        (> (selvedge-quic::space-next-pn space) 10)))))))

(defun check-probe-backoff ()
  (let* ((connection (test-connection))
         (space (selvedge-quic::conn-handshake connection)))
    (send-handshake-packets connection 1 0)
    (let ((first (selvedge-quic::loss-detection-timer connection)))
      (selvedge-quic::on-loss-detection-timeout connection first)
      (let ((second (selvedge-quic::loss-detection-timer connection)))
        (selvedge-quic::on-loss-detection-timeout connection second)
        (let ((third (selvedge-quic::loss-detection-timer connection)))
          (check "RFC 9002 §6.2: one packet, never acknowledged: a probe at 999 ms (333 + 4 * 333/2), then each probe timeout twice the last, each probe sending the data again"
                 (list 999 (+ first (* 2 999)) (+ second (* 4 999)) 3)
                 (list first second third (selvedge-quic::space-next-pn space))))))))

;;; ── Through a relay that loses datagrams ────────────────────────────

(defun start-lossy-relay (listen-port server-port loss &key (seed 9002))
  "A UDP relay on LISTEN-PORT to a server on SERVER-PORT, both on
127.0.0.1, dropping each datagram either way with probability LOSS.
Return (values STOP COUNTS), COUNTS a list (passed dropped) as it goes.
STOP is STOP-ENDPOINT's order (internal record of 2026-12-18, internal record of 2026-12-19): the pumps told to
stop, each woken by a datagram of no octets, joined, and only then their
sockets closed. Never a close under a pump in recvfrom and then
TERMINATE-THREAD, as before: the close woke the pump into SOCKET-RECEIVE's
free of its sockaddr just as the termination arrived, and the unwind out of
libmalloc left its lock to a dead thread, so the endpoint reader's next free
aborted the process (internal record of 2026-12-21 F1, F2; internal record of 2026-12-20 F5)."
  (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
         (upstream (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
         (random (sb-ext:seed-random-state seed))
         (counts (list 0 0))
         (client nil)
         (stopping nil)
         (threads '()))
    (sb-bsd-sockets:socket-bind socket #(127 0 0 1) listen-port)
    (sb-bsd-sockets:socket-bind upstream #(127 0 0 1) 0)
    (flet ((pump (from forward)
             (sb-thread:make-thread
              (lambda ()
                (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
                  (loop
                    (multiple-value-bind (data length address port)
                        (handler-case (sb-bsd-sockets:socket-receive from buffer nil) (error () (return)))
                      (when (or (null data) stopping) (return))
                      (when (eq from socket) (setf client (list (copy-seq address) port)))
                      (if (< (random 1.0 random) loss)
                          (incf (second counts))
                          (progn (incf (first counts))
                                 (funcall forward (subseq buffer 0 length))))))))
              :name "lossy relay")))
      (push (pump socket (lambda (d) (sb-bsd-sockets:socket-send upstream d (length d)
                                                                  :address (list #(127 0 0 1) server-port))))
            threads)
      (push (pump upstream (lambda (d) (when client
                                         (sb-bsd-sockets:socket-send socket d (length d) :address client))))
            threads))
    (values (lambda ()
              (setf stopping t)
              (let ((waker (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
                (unwind-protect
                     (dolist (to (list socket upstream))
                       (ignore-errors
                         (sb-bsd-sockets:socket-send waker (make-array 0 :element-type '(unsigned-byte 8)) 0
                                                     :address (list #(127 0 0 1)
                                                                    (nth-value 1 (sb-bsd-sockets:socket-name to))))))
                  (sb-bsd-sockets:socket-close waker)))
              (dolist (thread threads) (sb-thread:join-thread thread :default nil :timeout 2))
              (ignore-errors (sb-bsd-sockets:socket-close socket))
              (ignore-errors (sb-bsd-sockets:socket-close upstream)))
            counts)))

(defun check-lossy-relay-stop ()
  "internal record of 2026-12-21 (internal record of 2026-12-20 F5): the lossy relay's STOP ends its pumps by their
own return and joins them before it closes their sockets; it never
TERMINATE-THREADs them. Closed first, a pump blocked in recvfrom wakes into
SOCKET-RECEIVE's free of its sockaddr just as a termination arrives; the
unwind leaves libmalloc's lock to a dead thread, and the endpoint reader's
next free aborts the process (internal record of 2026-12-21 H1, H2)."
  (multiple-value-bind (stop counts) (start-lossy-relay 0 9 0)
    (declare (ignore counts))
    (let* ((pumps (remove-if-not (lambda (thread) (and (equal (sb-thread:thread-name thread) "lossy relay")
                                                       (sb-thread:thread-alive-p thread)))
                                 (sb-thread:list-all-threads)))
           (terminated (terminations-during stop)))
      (check "internal record of 2026-12-21: the lossy relay's STOP ends both pumps by their own return, never by TERMINATE-THREAD (terminations, pumps, how each ended)"
             '(0 2 (:returned :returned))
             (list terminated (length pumps)
                   (mapcar (lambda (pump)
                             (if (eq (sb-thread:join-thread pump :default :unwound :timeout 2) :unwound) :unwound :returned))
                           pumps))))))

(defun check-lossy-echo (&key (port 4436) (relay-port 4437) (loss 0.15))
  (if (not (mac-swift-p))
      (skip "echo through a lossy relay" "a Mac with swiftc only")
      (let ((endpoint (start-endpoint :port port :stream-handler 'echo))
            (text (with-output-to-string (s)
                    (dotimes (i 1500) (format s "line ~4,'0d of a stream that must arrive whole. " i)))))
        (multiple-value-bind (stop counts) (start-lossy-relay relay-port port loss)
          (unwind-protect
               (multiple-value-bind (output error status)
                   (uiop:run-program (list (uiop:native-namestring (interop-client)) "127.0.0.1"
                                           (princ-to-string relay-port) "echo" text)
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore error))
                 (let ((lost (loop for c being the hash-values of (endpoint-connections endpoint)
                                   sum (count-if (lambda (l) (search "lost" l)) (conn-log c)))))
                   (check (format nil "~:d octets echoed through a relay losing ~d% of datagrams each way (~d passed, ~d dropped; the server declared packets lost ~d times and sent them again): the same text back"
                                  (length text) (round (* 100 loss)) (first counts) (second counts) lost)
                          (list 0 t)
                          (list status (and (search (format nil "ECHO ~a" text) output) t)))))
            (funcall stop)
            (stop-endpoint endpoint))))))

(defun run-recovery ()
  (dolist (part (list #'check-recovery-constants #'check-rtt-estimator #'check-probe-timeout
                      #'check-loss-thresholds #'check-probe-backoff #'check-lossy-relay-stop #'check-lossy-echo))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
