;;;; quic/test/q5.lisp — Q5: a connection that survives a hostile path.
;;;; Through the lossy relay (relay.lisp), Network.framework's handshake
;;;; and data get through datagrams lost, delayed, reordered and repeated;
;;;; NewReno (RFC 9002 §7) holds the sending to the path; key updates (RFC
;;;; 9001 §6) roll the 1-RTT keys mid-connection.

(in-package #:cl-selvedge-quic-test)

(defun through-relay (rule arguments &key (port 4435) (relay-port 4440) (handler 'selvedge-quic::echo))
  "Network.framework's client run with ARGUMENTS (as interop/client.swift
takes them) against this server through a relay with RULE: (values the
lines it printed, its exit status, the relay, the server connection's
notes, the connection)."
  (let* ((seen nil)
         ;; the connection kept from its handler: the endpoint lets a closed
         ;; one go before the client's exit is seen here
         (endpoint (start-endpoint :port port
                                   :stream-handler (lambda (connection &rest arguments)
                                                     (setf seen connection)
                                                     (apply handler connection arguments))))
         (relay (start-relay :port relay-port :server-port port :rule rule)))
    (unwind-protect
         (multiple-value-bind (output error status)
             (uiop:run-program (list* (uiop:native-namestring (interop-client)) "127.0.0.1"
                                      (princ-to-string relay-port) arguments)
                               :output :string :error-output :string :ignore-error-status t)
           (declare (ignore error))
           (let ((connection seen))
             (values (remove-if (lambda (l) (or (uiop:string-prefix-p "state" l) (string= l "")))
                                (uiop:split-string output :separator '(#\Newline)))
                     status relay (and connection (reverse (selvedge-quic::conn-log connection))) connection)))
      (stop-relay relay)
      (stop-endpoint endpoint))))

(defun check-handshake-losses ()
  (flet ((echoed (rule text)
           (multiple-value-bind (lines status relay) (through-relay rule (list "echo" text))
             (list status (find (format nil "ECHO ~a" text) lines :test #'string=)
                   (+ (relay-count relay :to-server :drop) (relay-count relay :to-client :drop))))))
    (check "Through a relay that loses nothing, the echo is as without it"
           '(0 "ECHO plain" 0) (echoed (constantly :forward) "plain"))
    (check "The server's first flight lost (its Initial and Handshake): the client's Initial comes again, the flight with it, and the echo completes"
           '(0 "ECHO first flight lost" 1) (echoed (drop-these :to-client 1) "first flight lost"))
    (check "The client's first Initial lost: it sends it again, and the echo completes"
           '(0 "ECHO first Initial lost" 1) (echoed (drop-these :to-server 1) "first Initial lost"))
    (check "The server's first two datagrams lost: its probe timeout sends the flight again (RFC 9002 §6.2.4), and the echo completes"
           '(0 "ECHO two lost" 2) (echoed (drop-these :to-client 1 2) "two lost"))))

(defun check-slow-start-live ()
  (multiple-value-bind (lines status relay notes connection)
      (through-relay (constantly :forward) '("echo-bytes" "1000000"))
    (declare (ignore relay))
    (let ((cc (and connection (selvedge-quic::conn-congestion connection))))
      (check "RFC 9002 §7.3.1 against Network.framework: 1 MB echoed on a clean path: the server's window grows past its initial 12,000 bytes, and nothing cuts it"
             (list 0 "ECHOED 1000000 OK" t 0)
             (list status (find-if (lambda (l) (uiop:string-prefix-p "ECHOED" l)) lines)
                   (and cc (> (selvedge-quic::congestion-window cc) (selvedge-quic::initial-window 1200)))
                   (count-if (lambda (n) (uiop:string-prefix-p "congestion:" n)) notes))))))

(defun in-flight-accounted-p (connection)
  "True when CONNECTION's bytes in flight are exactly its in-flight packets
still kept: none acknowledged, lost or discarded and left counted (a
destructive SORT once left lost packets counted, until the window was full
of nothing and the connection stalled)."
  (= (selvedge-quic::congestion-in-flight (selvedge-quic::congestion-of connection))
     (loop for level in '(:initial :handshake :application)
           sum (loop for sent being the hash-values of (selvedge-quic::space-sent (selvedge-quic::conn-space connection level))
                     when (selvedge-quic::sent-packet-in-flight sent) sum (selvedge-quic::sent-packet-size sent)))))

(defun check-bulk-losses ()
  ;; NewReno on 20% loss crawls by design (its window at the minimum), so
  ;; that path carries less within the client's ten seconds
  (dolist (case '((0.05 0.02 20 1 200000 t) (0.10 0.02 20 7 200000 t) (0.20 0.05 40 3 50000 t)
                  ;; and the handshake not spared: Q4's relay, which found the stall
                  (0.15 0 0 16 69000 nil)))
    (destructuring-bind (loss duplicate jitter seed size spare) case
      (multiple-value-bind (lines status relay notes connection)
          (through-relay (hostile-path :loss loss :duplicate duplicate :jitter jitter :seed seed :spare-handshake spare)
                         (list "echo-bytes" (princ-to-string size)))
        (let ((dropped (list (relay-count relay :to-server :drop) (relay-count relay :to-client :drop)))
              (resent (count-if (lambda (n) (search "lost" n)) notes))
              (congested (count-if (lambda (n) (uiop:string-prefix-p "congestion:" n)) notes)))
          (check (format nil "~d KB echoed through ~d% loss~:[, the handshake's too~;~], ~d% repeated, up to ~d ms of jitter: every octet back in order, after datagrams lost both ways, the server's losses sent again, its window cut (RFC 9002 §7.3.2), and its bytes in flight exactly its packets in flight"
                         (round size 1000) (round (* 100 loss)) spare (round (* 100 duplicate)) jitter)
                 (list 0 (format nil "ECHOED ~d OK" size) t t t t)
                 (list status (find-if (lambda (l) (uiop:string-prefix-p "ECHOED" l)) lines)
                       (every #'plusp dropped) (plusp resent) (plusp congested)
                       (and connection (in-flight-accounted-p connection)))))))))

(defun check-newreno-constants ()
  (let ((prose-7.2 (semantic-value 9002 (format nil "string-join(~a//text(), ' ')" (section-path "7.2"))))
        (prose-b.1 (semantic-value 9002 (format nil "string-join(~a/block, ' ')" (section-path "b.1")))))
    (flet ((match (pattern text)
             (nth-value 1 (cl-ppcre:scan-to-strings pattern text)))
           (number-word (word)
             (or (position word '("zero" "once" "twice" "three" "four" "five" "six" "seven" "eight" "nine" "ten")
                           :test #'string-equal)
                 (parse-integer (remove #\, word)))))
      (let* ((initial (match "initial congestion window of (\\w+) times the maximum datagram size.*?larger of ([0-9,]+) bytes or (\\w+) the maximum datagram size" prose-7.2))
             (minimum (match "RECOMMENDED value is ([0-9]+) \\* max_datagram_size" prose-7.2))
             (times (number-word (aref initial 0)))
             (bytes (number-word (aref initial 1)))
             (floor-times (number-word (aref initial 2))))
        (check "RFC 9002 §7.2: the initial window, as its prose gives it (ten datagrams, limited to the larger of 14,720 bytes or two), for datagrams of 1200, 1472 and 9000 octets"
               (mapcar (lambda (d) (min (* times d) (max bytes (* floor-times d)))) '(1200 1472 9000))
               (mapcar #'selvedge-quic::initial-window '(1200 1472 9000)))
        (check "RFC 9002 §7.2: the minimum window, its RECOMMENDED value"
               (* (parse-integer (aref minimum 0)) 1200) (selvedge-quic::minimum-window 1200))
        (check "RFC 9002 §B.1: kLossReductionFactor and kPersistentCongestionThreshold, as RFC 9002 §7 and §7.6 recommend them"
               (list (aref (match "kLossReductionFactor:.*?recommends a value of ([0-9]+(?:\\.[0-9]+)?)" prose-b.1) 0)
                     (aref (match "kPersistentCongestionThreshold:.*?recommends a value of ([0-9]+)" prose-b.1) 0))
               (list (princ-to-string (float selvedge-quic::+loss-reduction-factor+))
                     (princ-to-string selvedge-quic::+persistent-congestion-threshold+)))))))

(defun check-newreno-behaviour ()
  (flet ((packet (time &optional (size 1200))
           (selvedge-quic::make-sent-packet :number time :time time :ack-eliciting t :in-flight t :size size))
         (fresh (&rest arguments)
           (let ((connection (make-connection :address-validated t)))
             (setf (selvedge-quic::conn-congestion connection) (apply #'selvedge-quic::make-congestion arguments))
             connection)))
    (let* ((connection (fresh :limited t))
           (cc (selvedge-quic::conn-congestion connection))
           (ten (loop for i below 10 collect (packet (* 10 i)))))
      (dolist (p ten) (selvedge-quic::on-packet-sent-cc cc p))
      (let ((in-flight (selvedge-quic::congestion-in-flight cc)))
        (selvedge-quic::on-packets-acked cc ten)
        (check "RFC 9002 §7.3.1, slow start: ten datagrams in flight, all acknowledged: the window grows by every byte, 12,000 to 24,000, and none is in flight"
               '(12000 24000 0) (list in-flight (selvedge-quic::congestion-window cc) (selvedge-quic::congestion-in-flight cc)))))
    (let* ((connection (fresh :limited nil))
           (cc (selvedge-quic::conn-congestion connection)))
      (selvedge-quic::on-packets-acked cc (list (packet 0) (packet 1)))
      (check "RFC 9002 §7.8: the application, not the window, holding the sending: acknowledgments do not grow it"
             12000 (selvedge-quic::congestion-window cc)))
    (let* ((connection (fresh :window 24000 :limited t :in-flight 6000))
           (cc (selvedge-quic::conn-congestion connection))
           (steps '()))
      (selvedge-quic::on-packets-lost connection (list (packet 150)) 200)
      (push (list (selvedge-quic::congestion-window cc) (selvedge-quic::congestion-ssthresh cc)) steps)
      (selvedge-quic::on-packets-lost connection (list (packet 180)) 210)
      (push (selvedge-quic::congestion-window cc) steps)
      (selvedge-quic::on-packets-acked cc (list (packet 190)))
      (push (selvedge-quic::congestion-window cc) steps)
      (selvedge-quic::on-packets-acked cc (list (packet 300)))
      (push (selvedge-quic::congestion-window cc) steps)
      (selvedge-quic::on-packets-lost connection (list (packet 400)) 450)
      (push (selvedge-quic::congestion-window cc) steps)
      (check "RFC 9002 §7.3.2 and §7.3.3: a loss halves the window (24,000 to 12,000, the threshold with it); a loss of a packet sent before the recovery period began does not; nor does an acknowledgment from before it grow it; one after it grows it by a datagram's share (1200 × 1200 / 12,000); a loss after the period, halved again"
             '((12000 12000) 12000 12000 12120 6060) (reverse steps)))
    (let* ((connection (fresh :window 3000 :limited t :in-flight 2400))
           (cc (selvedge-quic::conn-congestion connection)))
      (selvedge-quic::on-packets-lost connection (list (packet 10)) 20)
      (check "RFC 9002 §7.2: halved, the window stays at the minimum, two datagrams"
             2400 (selvedge-quic::congestion-window cc)))
    (let* ((connection (fresh :window 24000 :limited t :in-flight 2400))
           (cc (selvedge-quic::conn-congestion connection))
           (rtt (selvedge-quic::conn-rtt connection)))
      (setf (selvedge-quic::rtt-first-sample rtt) 0 (selvedge-quic::rtt-smoothed rtt) 100
            (selvedge-quic::rtt-variation rtt) 50 (selvedge-quic::rtt-max-ack-delay rtt) 25)
      (selvedge-quic::on-packets-lost connection (list (packet 1000) (packet 1900)) 2000)
      (let ((short (selvedge-quic::congestion-window cc)))
        (setf (selvedge-quic::congestion-window cc) 24000 (selvedge-quic::congestion-recovery-start cc) nil
              (selvedge-quic::congestion-in-flight cc) 2400)
        (selvedge-quic::on-packets-lost connection (list (packet 1000) (packet 2100)) 2200)
        (check "RFC 9002 §7.6: lost packets spanning 900 ms, under three probe timeouts (3 × (100 + 4 × 50 + 25) = 975 ms), are a loss; spanning 1100 ms, persistent congestion: the window to the minimum, the recovery period over"
               '(12000 2400 nil)
               (list short (selvedge-quic::congestion-window cc) (selvedge-quic::congestion-recovery-start cc)))))))

(defun check-window-holds-sending ()
  (let* ((connection (application-connection :client-stream-data 100000))
         (space (selvedge-quic::conn-application connection)))
    (setf (selvedge-quic::conn-congestion connection) (selvedge-quic::make-congestion :window 3000))
    (connection-write connection 0 (random-octets 20000) :fin t)
    (let* ((held (length (selvedge-quic::outgoing-datagrams connection :now 0)))
           (in-flight (selvedge-quic::congestion-in-flight (selvedge-quic::conn-congestion connection)))
           (again (length (selvedge-quic::outgoing-datagrams connection :now 1)))
           (probed (length (selvedge-quic::outgoing-datagrams connection :now 2 :probe t))))
      ;; an ACK owed, the window still full: it goes, alone
      (push 7 (selvedge-quic::space-received space))
      (setf (selvedge-quic::space-ack-needed space) t)
      (clrhash (selvedge-quic::space-sent space))
      (let ((acks (selvedge-quic::outgoing-datagrams connection :now 3)))
        (check "RFC 9002 §7: 20,000 octets to send under a 3,000-byte window: three datagrams go, then nothing until the window opens; a probe sends two regardless (RFC 9002 §7.5); an ACK owed goes alone, not in flight"
               '(3 t 0 2 1 (:ack))
               (list held (>= in-flight 3000) again probed (length acks)
                     (loop for sent being the hash-values of (selvedge-quic::space-sent space)
                           append (mapcar (lambda (f) (getf f :frame)) (selvedge-quic::sent-packet-frames sent)))))))))

(defun check-key-update-derivation ()
  (flet ((at (name) (statement 9001 "a.5" name :figure 1)))
    (let* ((keys (derive-packet-keys (at "secret") :chacha20-poly1305))
           (next (selvedge-quic::next-packet-keys keys))
           (ku (at "ku")))
      (check "RFC 9001 §6.1, from §A.5's secret: the next key phase's key and IV derive from its ku (\"quic key\", \"quic iv\"), its header protection key is §A.5's hp, unchanged, and its own ku the next after"
             (list (selvedge-quic::hkdf-expand-label ku "quic key" (selvedge-quic::make-octets 0) 32)
                   (selvedge-quic::hkdf-expand-label ku "quic iv" (selvedge-quic::make-octets 0) 12)
                   (at "hp")
                   (selvedge-quic::hkdf-expand-label ku "quic ku" (selvedge-quic::make-octets 0) 32))
             (list (selvedge-quic::packet-keys-key next) (selvedge-quic::packet-keys-iv next)
                   (selvedge-quic::packet-keys-hp next) (selvedge-quic::packet-keys-ku next))))))

(defun check-key-update-receiving ()
  (let* ((connection (application-connection))
         (space (selvedge-quic::conn-application connection))
         (client-keys (derive-packet-keys (random-octets 32)))
         (first-tx (selvedge-quic::space-tx space)))
    (setf (selvedge-quic::space-rx space) client-keys)
    (flet ((from-client (keys phase number)
             ;; a client packet: a PING, padded so its sample is there
             (selvedge-quic::receive-datagram
              connection
              (selvedge-quic::protect-packet
               keys (selvedge-quic::short-header :destination-connection-id (selvedge-quic::conn-scid connection)
                                                 :packet-number number :key-phase phase)
               (encode-frames (list (list :frame :ping :type #x01) (list :frame :padding :type 0 :count 30)))
               number)
              :now 0))
           (state ()
             (list (selvedge-quic::conn-rx-phase connection) (selvedge-quic::conn-tx-phase connection)
                   (selvedge-quic::conn-key-updates connection))))
      (from-client client-keys 0 3)
      (let ((before (state))
            (replies (from-client (selvedge-quic::next-packet-keys client-keys) 1 10)))
        (let ((after (state))
              (reply-phase (and replies (selvedge-quic::packet-key-phase
                                         (selvedge-quic::space-tx space) (first replies) 9)))
              (sent-under-next (equalp (selvedge-quic::packet-keys-key (selvedge-quic::space-tx space))
                                       (selvedge-quic::packet-keys-key (selvedge-quic::next-packet-keys first-tx)))))
          (from-client client-keys 0 5)
          (let ((late (and (member 5 (selvedge-quic::space-received space)) t)))
            (from-client client-keys 0 20)
            (check "RFC 9001 §6.2, §6.3, §6.5: the client's packet in phase 1 opens under the next keys: the receive phase moves on, and in answer the send keys and phase (the reply in phase 1, under the next send keys); a late phase-0 packet numbered before the update still opens; a new phase-0 packet does not"
                   (list '(0 0 0) '(1 1 1) 1 t t nil (state))
                   (list before after reply-phase sent-under-next late
                         (and (member 20 (selvedge-quic::space-received space)) t) '(1 1 1)))))))))

(defun check-key-update-live ()
  (dolist (loss '(0 0.05))
    (let ((received 0) (begun 0))
      (multiple-value-bind (lines status relay notes connection)
          (through-relay (if (zerop loss) (constantly :forward) (hostile-path :loss loss :seed 11))
                         '("echo-bytes" "200000")
                         :handler (lambda (connection id octets finished)
                                    (incf received (length octets))
                                    (when (or (and (> received 50000) (= begun 0))
                                              (and (> received 150000) (= begun 1)))
                                      (when (selvedge-quic::initiate-key-update connection) (incf begun)))
                                    (selvedge-quic::echo connection id octets finished)))
        (declare (ignore relay notes))
        (check (format nil "RFC 9001 §6.1 against Network.framework~:[, through 5% loss~;~]: this server begins two key updates during 200 KB echoed; the client answers each (its packets in the new phase), every octet comes back, and nothing is left pending"
                       (zerop loss))
               (list 0 "ECHOED 200000 OK" 2 2 t nil)
               (list status (find-if (lambda (l) (uiop:string-prefix-p "ECHOED" l)) lines)
                     begun (and connection (selvedge-quic::conn-key-updates connection))
                     (and connection (= (selvedge-quic::conn-tx-phase connection)
                                        (selvedge-quic::conn-rx-phase connection)))
                     (and connection (selvedge-quic::conn-update-pending connection))))))))

(defun restart-under-client (&key same-key (port 4441) (restart-after 2) (keep 8))
  "Network.framework keeping a connection busy (KEEP) while this server is
stopped and started again on PORT RESTART-AFTER seconds in, with the same
reset key when SAME-KEY: what the client printed last."
  (let* ((key (random-octets 32))
         (endpoint (start-endpoint :port port :reset-key key :stream-handler (lambda (&rest arguments)
                                                                                 (declare (ignore arguments)))))
         (process (uiop:launch-program (list (uiop:native-namestring (interop-client)) "127.0.0.1"
                                             (princ-to-string port) "keep" (princ-to-string keep))
                                       :output :stream :error-output nil)))
    (sleep restart-after)
    (stop-endpoint endpoint)
    (setf endpoint (start-endpoint :port port :reset-key (if same-key key (random-octets 32))
                                   :stream-handler (lambda (&rest arguments) (declare (ignore arguments)))))
    (unwind-protect
         (progn (uiop:wait-process process)
                (let ((lines (loop for line = (read-line (uiop:process-info-output process) nil)
                                   while line collect line)))
                  (find-if (lambda (l) (or (uiop:string-prefix-p "FAILED" l) (string= l "KEPT"))) lines)))
      (stop-endpoint endpoint))))

(defun check-stateless-reset ()
  (let* ((token-key (random-octets 32))
         (cid (random-octets 8))
         (packet (octets (octets #x43) cid (random-octets 40)))
         (reset (selvedge-quic::stateless-reset token-key packet)))
    (check "RFC 9000 §10.3: a stateless reset for a short-header packet: a short header's first bits (0b01), shorter than what came and at least 21 octets, ending in the token of the connection ID it was sent to; none for a long header or a packet too short"
           (list #b01 t t (selvedge-quic::reset-token token-key cid) nil nil)
           (list (ldb (byte 2 6) (aref reset 0)) (< (length reset) (length packet)) (>= (length reset) 21)
                 (subseq reset (- (length reset) 16))
                 (selvedge-quic::stateless-reset token-key (octets (octets #xc3) (random-octets 40)))
                 (selvedge-quic::stateless-reset token-key (octets (octets #x43) (random-octets 20))))))
  (let ((same (restart-under-client :same-key t))
        (other (restart-under-client :same-key nil)))
    (check "RFC 9000 §10.3 against Network.framework: this server restarted under a busy client with the same reset key, the client's next packets bring a stateless reset it believes, and its connection fails within a second of the restart, not at its idle timeout; restarted with another key, the reset is not believed (the token is not the connection's), and the client keeps on"
           (list t "KEPT")
           (list (and same (uiop:string-prefix-p "FAILED" same)
                      (let ((after (nth-value 1 (cl-ppcre:scan-to-strings "after ([0-9.]+) s" same))))
                        (and after (< (read-from-string (aref after 0)) 3.5))))
                 other))))

(defun run-q5 ()
  "Q5. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-newreno-constants #'check-newreno-behaviour #'check-window-holds-sending
                      #'check-key-update-derivation #'check-key-update-receiving))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (if (not (mac-swift-p))
      (skip "Q5 through the relay (handshake losses, slow start, bulk losses, key update, stateless reset)"
            "a Mac with swiftc only")
      (dolist (part (list #'check-handshake-losses #'check-slow-start-live #'check-bulk-losses
                          #'check-key-update-live #'check-stateless-reset))
        (handler-case (funcall part)
          (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q5: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
