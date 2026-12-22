;;;; quic/test/relay.lisp — Q5's lossy relay: a UDP relay between a client
;;;; and this server that drops, delays, reorders and duplicates datagrams
;;;; on command, so recovery (RFC 9002) and congestion control are seen
;;;; working against a real client (Network.framework), not only against
;;;; the RFC's pseudocode on a clean link.

(in-package #:cl-selvedge-quic-test)

(defstruct relay
  "A relay between a client and a server: FRONT, the socket the client sends
to; BACK, the socket it sends to the server from (SERVER, its address and
port); CLIENT, the client's address and port once it has sent. RULE says
what becomes of each datagram (START-RELAY); QUEUE holds those waiting to
go, as (TIME SOCKET OCTETS ADDRESS PORT); STATS counts each (DIRECTION
ACTION KIND); COUNTS numbers each direction's datagrams."
  front back server client rule
  (queue '()) (stats (make-hash-table :test 'equal)) (counts (list 0 0))
  (running t) thread (lock (sb-thread:make-mutex :name "relay")))

(defun datagram-kind (datagram)
  "What DATAGRAM's first packet is, from its first octet alone
(RFC 9000 §17.2, §17.3: the header form bit, then a long header's type bits), which
protection leaves readable: :INITIAL, :0-RTT, :HANDSHAKE, :RETRY or
:SHORT."
  (let ((first (aref datagram 0)))
    (if (logbitp 7 first)
        (nth (ldb (byte 2 4) first) '(:initial :0-rtt :handshake :retry))
        :short)))

(defun start-relay (&key (port 4440) (server-port 4435) (rule (constantly :forward)))
  "A relay on localhost PORT to a server on localhost SERVER-PORT, running.
RULE is called with the direction (:TO-SERVER or :TO-CLIENT), the datagram,
and its number in that direction from 1; it says :FORWARD, :DROP,
:DUPLICATE, or (:DELAY MILLISECONDS), which reorders what follows."
  (flet ((socket (port)
           (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
             (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
             (sb-bsd-sockets:socket-bind socket #(127 0 0 1) port)
             (setf (sb-bsd-sockets:non-blocking-mode socket) t)
             socket)))
    (let ((relay (make-relay :front (socket port) :back (socket 0)
                             :server (list #(127 0 0 1) server-port) :rule rule)))
      (setf (relay-thread relay)
            (sb-thread:make-thread (lambda () (relay-loop relay)) :name "selvedge-quic relay"))
      relay)))

(defun relay-take (relay direction datagram now)
  "DATAGRAM has come in DIRECTION at NOW: counted, and queued as RULE says."
  (let* ((index (if (eq direction :to-server)
                    (incf (first (relay-counts relay)))
                    (incf (second (relay-counts relay)))))
         (action (funcall (relay-rule relay) direction datagram index))
         (kind (datagram-kind datagram))
         (target (if (eq direction :to-server)
                     (list (relay-back relay) (first (relay-server relay)) (second (relay-server relay)))
                     (list (relay-front relay) (first (relay-client relay)) (second (relay-client relay))))))
    (incf (gethash (list direction (if (consp action) (first action) action) kind) (relay-stats relay) 0))
    (flet ((queue (at)
             (push (list* at (first target) datagram (rest target)) (relay-queue relay))))
      (cond ((eq action :drop))
            ((eq action :duplicate) (queue now) (queue now))
            ((and (consp action) (eq (first action) :delay)) (queue (+ now (second action))))
            (t (queue now))))))

(defun relay-loop (relay)
  "Until stopped: each datagram from the client or the server taken as RULE
says (RELAY-TAKE), and each queued one sent when its time comes, in time
order, so a delayed datagram lets later ones past it."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (flet ((receive (socket)
             (handler-case
                 (multiple-value-bind (data length address port) (sb-bsd-sockets:socket-receive socket buffer nil)
                   (and data (plusp length) (values (subseq buffer 0 length) (copy-seq address) port)))
               (error () nil))))
      (loop while (relay-running relay)
            do (let ((now (selvedge-quic::now-ms)) (busy nil))
                 (sb-thread:with-mutex ((relay-lock relay))
                   (multiple-value-bind (datagram address port) (receive (relay-front relay))
                     (when datagram
                       (setf (relay-client relay) (list address port) busy t)
                       (relay-take relay :to-server datagram now)))
                   (let ((datagram (receive (relay-back relay))))
                     (when (and datagram (relay-client relay))
                       (setf busy t)
                       (relay-take relay :to-client datagram now)))
                   (let ((due (remove-if (lambda (q) (> (first q) now)) (relay-queue relay))))
                     (when due
                       (setf (relay-queue relay) (set-difference (relay-queue relay) due :test #'eq))
                       (dolist (q (stable-sort (reverse due) #'< :key #'first))
                         (destructuring-bind (time socket octets address port) q
                           (declare (ignore time))
                           (ignore-errors (sb-bsd-sockets:socket-send socket octets (length octets)
                                                                      :address (list address port))))))))
                 (unless busy (sleep 0.0005)))))))

(defun stop-relay (relay)
  "Stop RELAY: its thread told to stop, its sockets' input shut down, the
thread joined, and only then the sockets closed (and the thread joined
again, should a RULE have outlasted the first join) — STOP-ENDPOINT's order
(internal record of 2026-12-18 F1). The relay's sockets are non-blocking, so its thread is never
parked in recvfrom and the old order (closed after the join, whatever the
join gave) did no harm here (internal record of 2026-12-19 S2: 20 stops, a datagram for the
socket made after each, on a freed relay descriptor, after a GC, reached it
20 of 20; with the join timed out by a slow RULE, 3 of 3); the order is kept
the same as the endpoint's so neither is copied from the other wrong."
  (setf (relay-running relay) nil)
  (dolist (socket (list (relay-front relay) (relay-back relay)))
    (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :input)))
  (let ((thread (relay-thread relay)))
    (when (and thread (sb-thread:thread-alive-p thread))
      (sb-thread:join-thread thread :default nil :timeout 2))
    (sb-bsd-sockets:socket-close (relay-front relay))
    (sb-bsd-sockets:socket-close (relay-back relay))
    (when (and thread (sb-thread:thread-alive-p thread))
      (sb-thread:join-thread thread :default nil :timeout 2))))

(defun relay-count (relay direction action &optional kind)
  "How many datagrams in DIRECTION RELAY treated as ACTION (:FORWARD, :DROP,
:DUPLICATE, :DELAY), of KIND if given."
  (loop for (d a k) being the hash-keys of (relay-stats relay) using (hash-value n)
        when (and (eq d direction) (eq a action) (or (null kind) (eq k kind)))
          sum n))

(defun hostile-path (&key (loss 0) (duplicate 0) (jitter 0) (seed 1) (spare-handshake t))
  "A RULE for a bad path, the same each run for a SEED: each datagram lost
with probability LOSS, else repeated with probability DUPLICATE, else
delayed up to JITTER milliseconds (so reordered). With SPARE-HANDSHAKE,
long-header datagrams always pass, so the loss falls on the connection's
data."
  (let ((state (sb-ext:seed-random-state seed)))
    (lambda (direction datagram index)
      (declare (ignore direction index))
      (cond ((and spare-handshake (not (eq (datagram-kind datagram) :short))) :forward)
            ((< (random 1.0 state) loss) :drop)
            ((< (random 1.0 state) duplicate) :duplicate)
            ((plusp jitter) (list :delay (random (1+ jitter) state)))
            (t :forward)))))

(defun drop-these (direction &rest indices)
  "A RULE dropping the datagrams numbered INDICES (from 1) in DIRECTION, and
forwarding the rest."
  (lambda (d datagram index)
    (declare (ignore datagram))
    (if (and (eq d direction) (member index indices)) :drop :forward)))
