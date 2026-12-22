;;;; quic/src/recovery.lisp — RFC 9002, Loss Detection: which packets were
;;;; lost, and their frames sent again. Shaped as its Appendix A's
;;;; pseudocode: each packet sent is kept (RFC 9002 §A.5) until acknowledged or
;;;; lost; an acknowledgment updates the RTT estimate (§5, §A.7) and
;;;; detects loss by packet and by time thresholds (§6.1, §A.10); a timer
;;;; fires when a packet will be lost by time, or else when a probe is due
;;;; (§6.2, §A.8, §A.9). Congestion control (§7) is Q5's.
;;;;
;;;; Times are in milliseconds, given as NOW, so a test can drive the clock.

(in-package #:cl-selvedge-quic)

;;; §A.2's constants

(defparameter +packet-threshold+ 3 "kPacketThreshold, §6.1.1.")
(defparameter +time-threshold+ 9/8 "kTimeThreshold, §6.1.2.")
(defparameter +granularity+ 1 "kGranularity, §6.1.2: 1 ms.")
(defparameter +initial-rtt+ 333 "kInitialRtt, §6.2.2: 333 ms.")

(defun now-ms () (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defstruct rtt
  "§5's estimate, as §A.4 starts it."
  (latest 0) (smoothed +initial-rtt+) (variation (/ +initial-rtt+ 2)) (min 0) first-sample
  (max-ack-delay 25))

(defstruct sent-packet
  "§A.1.1: a packet sent, kept until acknowledged or lost."
  number time ack-eliciting in-flight size frames)

(defun retransmittable (frames)
  "The frames of a lost packet that are sent again (§6.1's note: data and
control frames are; ACK, PADDING and PING are not, a new one being made
when one is owed; nor DATAGRAM, which RFC 9221 §5 says is not sent
again)."
  (remove-if (lambda (f) (member (getf f :frame) '(:ack :padding :ping :datagram))) frames))

(defun ack-eliciting-p (frames)
  "§2: a packet is ack-eliciting if it has any frame but ACK, PADDING and
CONNECTION_CLOSE."
  (some (lambda (f) (not (member (getf f :frame) '(:ack :padding :connection-close)))) frames))

;;; ── Sending (§A.5) ──────────────────────────────────────────────────

(defun on-packet-sent (connection level number frames size now)
  (let* ((space (conn-space connection level))
         (eliciting (ack-eliciting-p frames))
         (sent (make-sent-packet :number number :time now :ack-eliciting eliciting :in-flight (or eliciting nil)
                                 :size size :frames frames)))
    (setf (gethash number (space-sent space)) sent)
    (on-packet-sent-cc (congestion-of connection) sent)
    (when eliciting (setf (space-last-ack-eliciting space) now))))

(defun forget-sent (connection level number)
  "Packet NUMBER of LEVEL, sealed but not sent after all (sealed again,
padded, under the same number): no longer kept, nor in flight. Without
this, each padded Initial left its first sealing in flight for ever, and
under heavy loss those bytes alone filled the minimum window."
  (let* ((space (conn-space connection level))
         (sent (gethash number (space-sent space))))
    (when sent
      (remhash number (space-sent space))
      (when (sent-packet-in-flight sent)
        (decf (congestion-in-flight (congestion-of connection)) (sent-packet-size sent))))))

;;; ── The RTT (§5.3, §A.7) ────────────────────────────────────────────

(defun update-rtt (rtt sample ack-delay &key handshake-confirmed)
  "§5.3: SAMPLE (latest_rtt) taken into the estimate. The first sample is
the estimate, its variation half it; later, the acknowledgment delay
(capped at max_ack_delay once the handshake is confirmed) comes off a
sample that stays at least min_rtt."
  (setf (rtt-latest rtt) sample)
  (cond ((null (rtt-first-sample rtt))
         (setf (rtt-first-sample rtt) t
               (rtt-min rtt) sample
               (rtt-smoothed rtt) sample
               (rtt-variation rtt) (/ sample 2)))
        (t
         (setf (rtt-min rtt) (min (rtt-min rtt) sample))
         (let* ((delay (if handshake-confirmed (min ack-delay (rtt-max-ack-delay rtt)) ack-delay))
                (adjusted (if (>= sample (+ (rtt-min rtt) delay)) (- sample delay) sample)))
           (setf (rtt-variation rtt) (+ (* 3/4 (rtt-variation rtt)) (* 1/4 (abs (- (rtt-smoothed rtt) adjusted))))
                 (rtt-smoothed rtt) (+ (* 7/8 (rtt-smoothed rtt)) (* 1/8 adjusted))))))
  rtt)

;;; ── Acknowledgments (§A.7) ──────────────────────────────────────────

(defun on-ack-received (connection level frame now)
  "An ACK frame received in LEVEL's space: the packets it acknowledges
forgotten, the RTT sampled when its largest is newly acknowledged and
ack-eliciting, and loss detected. Return the packets newly acknowledged."
  (let* ((space (conn-space connection level))
         (largest (getf frame :largest-acknowledged))
         (newly '()))
    (setf (space-largest-acked space) (max largest (or (space-largest-acked space) -1)))
    (dolist (range (ack-ranges frame))
      (loop for n from (cdr range) to (car range)
            for sent = (gethash n (space-sent space))
            when sent do (push sent newly) (remhash n (space-sent space))))
    (when newly
      (let ((top (find largest newly :key #'sent-packet-number)))
        (when (and top (some #'sent-packet-ack-eliciting newly))
          ;; §5.1: ack_delay is in microseconds, scaled by 2^ack_delay_exponent
          (update-rtt (conn-rtt connection) (- now (sent-packet-time top))
                      (if (eq level :application)
                          (floor (* (getf frame :ack-delay)
                                    (expt 2 (getf (conn-client-parameters connection) :ack-delay-exponent 3)))
                                 1000)
                          0)
                      :handshake-confirmed (member (conn-state connection) '(:confirmed :done)))))
      (detect-lost-packets connection level now)
      ;; §A.7 then §B.5: losses first, then the window grows by what came
      (on-packets-acked (congestion-of connection) newly)
      (setf (conn-pto-count connection) 0))
    newly))

;;; ── Loss (§6.1, §A.10) ──────────────────────────────────────────────

(defun loss-delay (rtt)
  "§6.1.2: kTimeThreshold * max(smoothed_rtt, latest_rtt), at least
kGranularity."
  (max (* +time-threshold+ (max (rtt-smoothed rtt) (rtt-latest rtt))) +granularity+))

(defun detect-lost-packets (connection level now)
  "§A.10: a packet sent before the largest acknowledged is lost when
kPacketThreshold packets after it are acknowledged, or when it was sent the
loss delay before NOW; else the time it will be lost, kept. A lost packet's
frames go to be sent again. Return the packets lost."
  (let* ((space (conn-space connection level))
         (largest (space-largest-acked space))
         (delay (loss-delay (conn-rtt connection)))
         (lost-before (- now delay))
         (lost '()))
    (setf (space-loss-time space) nil)
    (when largest
      (loop for sent being the hash-values of (space-sent space)
            when (<= (sent-packet-number sent) largest)
              do (if (or (<= (sent-packet-time sent) lost-before)
                         (>= largest (+ (sent-packet-number sent) +packet-threshold+)))
                     (push sent lost)
                     (let ((when (+ (sent-packet-time sent) delay)))
                       (setf (space-loss-time space)
                             (if (space-loss-time space) (min (space-loss-time space) when) when))))))
    ;; SORT is destructive: LOST is what it returns, or the old first cell
    ;; may now be mid-list and the packets before it unseen below (they
    ;; were, and stayed in flight for ever)
    (setf lost (sort lost #'< :key #'sent-packet-number))
    (dolist (sent lost)
      (remhash (sent-packet-number sent) (space-sent space))
      (setf (space-retransmit space) (append (space-retransmit space) (retransmittable (sent-packet-frames sent)))))
    (when lost
      (note connection "~d ~(~a~) packet~:p lost: ~{~d~^, ~}" (length lost) level
            (mapcar #'sent-packet-number lost))
      (on-packets-lost connection lost now))
    lost))

;;; ── The timer (§6.2, §A.8, §A.9) ────────────────────────────────────

(defun probe-timeout (connection)
  "§6.2.1: smoothed_rtt + max(4*rttvar, kGranularity), plus max_ack_delay
in the application space, doubled for each probe timeout in a row."
  (let ((rtt (conn-rtt connection)))
    (* (+ (rtt-smoothed rtt) (max (* 4 (rtt-variation rtt)) +granularity+))
       (expt 2 (conn-pto-count connection)))))

(defun ack-eliciting-in-flight-p (space)
  (loop for sent being the hash-values of (space-sent space) thereis (sent-packet-ack-eliciting sent)))

(defun loss-detection-timer (connection)
  "§A.8: (values TIME LEVEL KIND), when the timer next fires: the earliest
loss time (:loss), else the earliest probe timeout of a space with
ack-eliciting packets in flight (:probe); the application space only once
the handshake is confirmed. NIL when nothing is due."
  (let ((loss nil))
    (dolist (level '(:initial :handshake :application))
      (let ((time (and (space-tx (conn-space connection level))
                       (space-loss-time (conn-space connection level)))))
        (when (and time (or (null loss) (< time (car loss))))
          (setf loss (cons time level)))))
    (when loss (return-from loss-detection-timer (values (car loss) (cdr loss) :loss))))
  (let ((best nil))
    (dolist (level '(:initial :handshake :application))
      (let ((space (conn-space connection level)))
        (when (and (space-tx space) (ack-eliciting-in-flight-p space)
                   (or (not (eq level :application)) (member (conn-state connection) '(:confirmed :done))))
          (let ((time (+ (space-last-ack-eliciting space) (probe-timeout connection)
                         (if (eq level :application) (rtt-max-ack-delay (conn-rtt connection)) 0))))
            (when (or (null best) (< time (car best)))
              (setf best (cons time level)))))))
    (and best (values (car best) (cdr best) :probe))))

(defun on-loss-detection-timeout (connection now)
  "§A.9: lost packets detected when it is a loss time; when it is a probe
timeout, the oldest unacknowledged packet's frames sent again as a probe,
or a PING when there are none, and the timeout doubled. Return the
datagrams to send."
  (multiple-value-bind (time level kind) (loss-detection-timer connection)
    (when (and time (<= time now))
      (ecase kind
        (:loss (detect-lost-packets connection level now))
        (:probe
         (incf (conn-pto-count connection))
         (let* ((space (conn-space connection level))
                (oldest (loop for sent being the hash-values of (space-sent space)
                              when (sent-packet-ack-eliciting sent)
                                minimize (sent-packet-number sent))))
           (let ((frames (and oldest (retransmittable (sent-packet-frames (gethash oldest (space-sent space)))))))
             (setf (space-retransmit space)
                   (append (space-retransmit space)
                           (or frames (list (list :frame :ping :type #x01))))))
           (note connection "probe timeout ~d in the ~(~a~) space" (conn-pto-count connection) level))))
      (outgoing-datagrams connection :now now :probe (eq kind :probe)))))

(defun discard-space (connection level)
  "§A.11 (RFC 9001 §4.9): LEVEL's keys dropped, and with them the packets it
had in flight, which will never be acknowledged or lost now, and the
probe count reset."
  (let ((space (conn-space connection level)))
    (setf (space-tx space) nil (space-rx space) nil (space-ack-needed space) nil
          (space-retransmit space) '() (space-loss-time space) nil)
    ;; §B.9, RemoveFromBytesInFlight: what it had in flight no longer is
    (loop for sent being the hash-values of (space-sent space)
          when (sent-packet-in-flight sent)
            do (decf (congestion-in-flight (congestion-of connection)) (sent-packet-size sent)))
    (clrhash (space-sent space))
    (setf (conn-pto-count connection) 0)
    (note connection "~(~a~) keys discarded" level)))

(defun idle-timeout (connection)
  "RFC 9000 §10.1: the lesser of the two max_idle_timeouts announced (0 is
none), and at least three probe timeouts."
  (let* ((ours 30000)
         (theirs (getf (conn-client-parameters connection) :max-idle-timeout 0))
         (timeout (if (plusp theirs) (min ours theirs) ours)))
    (max timeout (* 3 (probe-timeout connection)))))

(defun idle-out (connection now)
  "RFC 9000 §10.1: a connection that has heard nothing for its idle
timeout is closed silently, its close handler told. True when it was."
  (when (and (not (conn-closed connection)) (conn-last-received connection)
             (> (- now (conn-last-received connection)) (idle-timeout connection)))
    (note connection "idle for ~d ms: closed (RFC 9000 §10.1)" (- now (conn-last-received connection)))
    (setf (conn-closed connection) t)
    (when (conn-close-handler connection)
      (funcall (conn-close-handler connection) connection))
    t))

;;; ── Congestion control: NewReno (§7, Appendix B) ────────────────────
;;;
;;; A window of bytes in flight, grown on acknowledgments: by what each
;;; acknowledges while below the slow start threshold (slow start, §7.3.1),
;;; by about one datagram a window above it (congestion avoidance, §7.3.3).
;;; A loss starts a recovery period (§7.3.2): the window halved once, not
;;; again for losses of packets sent before the period began. Persistent
;;; congestion (§7.6) takes it to the minimum. While the window is full only
;;; ACK-only packets go, which never count (§B.2); probes are never held
;;; (§7.5). Explicit Congestion Notification (§7.1) is not used.

(defparameter +loss-reduction-factor+ 1/2
  "kLossReductionFactor, §B.1: the window's scaling on a new loss event.")

(defparameter +persistent-congestion-threshold+ 3
  "kPersistentCongestionThreshold, §B.1: the probe timeouts' worth of time
spanned by lost packets that is persistent congestion (§7.6).")

(defun initial-window (max-datagram-size)
  "kInitialWindow, §7.2: ten datagrams, limited to the larger of 14,720
bytes and two datagrams."
  (min (* 10 max-datagram-size) (max 14720 (* 2 max-datagram-size))))

(defun minimum-window (max-datagram-size)
  "kMinimumWindow, §7.2: two datagrams."
  (* 2 max-datagram-size))

(defstruct congestion
  "§B.2's variables, as §B.3 starts them: the datagram size, the bytes in
flight, the window, the slow start threshold (NIL: infinite), when the
recovery period began (NIL: none); and LIMITED, true while the window, not
the application, last held the sending (§7.8: only then does it grow)."
  (max-datagram-size 1200) (in-flight 0)
  (window (initial-window 1200)) (ssthresh nil) (recovery-start nil) (limited nil))

(defun congestion-of (connection)
  "CONNECTION's congestion controller, made as §B.3 starts it when first
wanted."
  (or (conn-congestion connection)
      (setf (conn-congestion connection) (make-congestion))))

(defun in-congestion-recovery-p (congestion sent-time)
  "§B.4, InCongestionRecovery: a packet sent at SENT-TIME is of the
current recovery period, if there is one."
  (and (congestion-recovery-start congestion)
       (<= sent-time (congestion-recovery-start congestion))))

(defun on-packet-sent-cc (congestion sent)
  "§B.4, OnPacketSentCC: a packet in flight adds to the bytes in flight."
  (when (sent-packet-in-flight sent)
    (incf (congestion-in-flight congestion) (sent-packet-size sent))))

(defun on-packets-acked (congestion packets)
  "§B.5, OnPacketsAcked: each acknowledged packet in flight leaves the bytes
in flight; the window grows unless the application, not the window, held
the sending (§7.8) or the packet is of the recovery period: by its size in
slow start, by about a datagram a window in congestion avoidance."
  (dolist (sent packets)
    (when (sent-packet-in-flight sent)
      (decf (congestion-in-flight congestion) (sent-packet-size sent))
      (when (and (congestion-limited congestion)
                 (not (in-congestion-recovery-p congestion (sent-packet-time sent))))
        (if (or (null (congestion-ssthresh congestion))
                (< (congestion-window congestion) (congestion-ssthresh congestion)))
            (incf (congestion-window congestion) (sent-packet-size sent))
            (incf (congestion-window congestion)
                  (floor (* (congestion-max-datagram-size congestion) (sent-packet-size sent))
                         (congestion-window congestion))))))))

(defun on-congestion-event (connection sent-time now)
  "§B.6, OnCongestionEvent: a loss of a packet sent at SENT-TIME, outside
the recovery period, begins one at NOW: the threshold and window halved,
not below the minimum."
  (let ((congestion (congestion-of connection)))
    (unless (in-congestion-recovery-p congestion sent-time)
      (setf (congestion-recovery-start congestion) now
            (congestion-ssthresh congestion) (floor (* (congestion-window congestion) +loss-reduction-factor+))
            (congestion-window congestion) (max (congestion-ssthresh congestion)
                                                (minimum-window (congestion-max-datagram-size congestion))))
      (note connection "congestion: the window to ~d bytes" (congestion-window congestion)))))

(defun persistent-congestion-p (connection lost)
  "§7.6.2 and §B.8, InPersistentCongestion: the ack-eliciting packets of
LOST span more than kPersistentCongestionThreshold probe timeouts (with
max_ack_delay, not backed off), and there is an RTT sample to say so.
(The RFC also asks that nothing sent between them was acknowledged; the
packets of LOST are those lost at one acknowledgment, so none was.)"
  (let* ((rtt (conn-rtt connection))
         (times (loop for sent in lost when (sent-packet-ack-eliciting sent) collect (sent-packet-time sent)))
         (period (* +persistent-congestion-threshold+
                    (+ (rtt-smoothed rtt) (max (* 4 (rtt-variation rtt)) +granularity+)
                       (rtt-max-ack-delay rtt)))))
    (and (rtt-first-sample rtt) (rest times)
         (> (- (reduce #'max times) (reduce #'min times)) period))))

(defun on-packets-lost (connection lost now)
  "§B.8, OnPacketsLost: the lost packets in flight leave the bytes in
flight; the newest of them is a congestion event; persistent congestion
takes the window to the minimum and ends the recovery period."
  (let ((congestion (congestion-of connection)) (newest nil))
    (dolist (sent lost)
      (when (sent-packet-in-flight sent)
        (decf (congestion-in-flight congestion) (sent-packet-size sent))
        (setf newest (max (sent-packet-time sent) (or newest 0)))))
    (when newest
      (on-congestion-event connection newest now))
    (when (persistent-congestion-p connection lost)
      (setf (congestion-window congestion) (minimum-window (congestion-max-datagram-size congestion))
            (congestion-recovery-start congestion) nil)
      (note connection "persistent congestion: the window to ~d bytes" (congestion-window congestion)))))

(defun congestion-room (connection)
  "The bytes CONNECTION may yet put in flight: §7 lets a packet go while
the bytes in flight are below the window."
  (let ((congestion (congestion-of connection)))
    (- (congestion-window congestion) (congestion-in-flight congestion))))
