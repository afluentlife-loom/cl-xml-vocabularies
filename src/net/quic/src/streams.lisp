;;;; quic/src/streams.lisp — RFC 9000 §2 and §3, Streams: their identifiers
;;;; and types (§2.1, Table 1), the data each side sends, put back in order
;;;; as it arrives (§2.2), and the final size that ends it (§4.5). A stream
;;;; is two halves, a sending part and a receiving part (§3.1, §3.2);
;;;; a unidirectional stream has only the one its initiator's side needs.
;;;;
;;;; Data reaches the application in order and once, by the connection's
;;;; stream handler (connection.lisp). Flow control (§4) is the
;;;; connection's.

(in-package #:cl-selvedge-quic)

(defparameter +stream-types+
  '(("0x00" "Client-Initiated, Bidirectional") ("0x01" "Server-Initiated, Bidirectional")
    ("0x02" "Client-Initiated, Unidirectional") ("0x03" "Server-Initiated, Unidirectional"))
  "§2.1's Table 1: a stream ID's two least significant bits, and what they
make it.")

(defun stream-initiator (id) (if (logbitp 0 id) :server :client))
(defun stream-bidirectional-p (id) (not (logbitp 1 id)))

(defun stream-type-name (id)
  "Table 1's name for the stream ID ID's type."
  (second (nth (ldb (byte 2 0) id) +stream-types+)))

(defun stream-limit-reached-p (id limit)
  "§4.6: may a peer open the stream ID when its streams of that type are
limited to LIMIT? Only an ID below LIMIT * 4 plus the type's first."
  (>= id (+ (* limit 4) (ldb (byte 2 0) id))))

(defstruct (quic-stream (:conc-name stream-))
  "One stream: what has come in and what goes out."
  id
  ;; receiving (§3.2): data by offset not yet in order, the offset the
  ;; application has had up to, and the final size once known (§4.5)
  (pending (make-hash-table)) (delivered 0) final-size (highest 0) reset
  ;; whether the application has been told the stream ended: once only,
  ;; however often a frame with FIN comes again (lost, then repeated)
  (fin-handed nil)
  ;; sending (§3.1): all the data written, how much has gone in frames,
  ;; whether the stream ends after it, whether its FIN has gone, a reset
  (out (make-octets 0)) (sent 0) fin fin-sent send-reset
  ;; flow control (§4): how far the peer may send on it (the limit this
  ;; side last announced), how far this side may send (the peer's), and
  ;; whether a STREAM_DATA_BLOCKED is owed at that limit
  (receive-limit 0) (send-limit 0) (blocked-at nil))

(defun final-size-error (format &rest arguments)
  (error 'quic-error :code (transport-error-code "FINAL_SIZE_ERROR") :reason (apply #'format nil format arguments)))

(defun stream-receive (stream offset data fin)
  "A STREAM frame's DATA at OFFSET, FIN if it ends the stream: kept, and
whatever is now in order returned (values OCTETS FINISHED), FINISHED once
everything to the final size has been returned. §4.5: a final size that
changes, or data at or beyond it, is FINAL_SIZE_ERROR."
  (let ((end (+ offset (length data))))
    (when fin
      (when (and (stream-final-size stream) (/= end (stream-final-size stream)))
        (final-size-error "stream ~d's final size changes from ~d to ~d (§4.5)" (stream-id stream)
                          (stream-final-size stream) end))
      (when (< end (stream-highest stream))
        (final-size-error "stream ~d ends at ~d below data already at ~d (§4.5)" (stream-id stream)
                          end (stream-highest stream)))
      (setf (stream-final-size stream) end))
    (when (and (stream-final-size stream) (> end (stream-final-size stream)))
      (final-size-error "stream ~d has data beyond its final size ~d (§4.5)" (stream-id stream)
                        (stream-final-size stream)))
    (setf (stream-highest stream) (max end (stream-highest stream)))
    ;; keep only what has not yet been delivered
    (when (> end (stream-delivered stream))
      (let ((start (max offset (stream-delivered stream))))
        (let ((existing (gethash start (stream-pending stream))))
          (when (or (null existing) (< (length existing) (- end start)))
            (setf (gethash start (stream-pending stream)) (subseq data (- start offset)))))))
    (let ((ready '()))
      (loop
        (let ((next (loop for start being the hash-keys of (stream-pending stream) using (hash-value octets)
                          when (and (<= start (stream-delivered stream))
                                    (> (+ start (length octets)) (stream-delivered stream)))
                            return start)))
          ;; pieces wholly behind what was delivered go
          (loop for start being the hash-keys of (stream-pending stream) using (hash-value octets)
                when (<= (+ start (length octets)) (stream-delivered stream))
                  do (remhash start (stream-pending stream)))
          (unless next (return))
          (let ((octets (gethash next (stream-pending stream))))
            (remhash next (stream-pending stream))
            (push (subseq octets (- (stream-delivered stream) next)) ready)
            (setf (stream-delivered stream) (+ next (length octets))))))
      (values (apply #'octets (nreverse ready))
              (and (stream-final-size stream) (= (stream-delivered stream) (stream-final-size stream)))))))

(defun stream-write (stream data &key fin)
  "Queue DATA on STREAM, and its end with FIN. §4.5: nothing may be
written after the end."
  (when (stream-fin stream) (error "Stream ~d has ended." (stream-id stream)))
  (setf (stream-out stream) (octets (stream-out stream) data)
        (stream-fin stream) fin))

(defun stream-frame-to-send (stream budget &optional (credit most-positive-fixnum))
  "The next STREAM frame STREAM has to send within BUDGET octets, or NIL:
its data from where the last left off, no further than its peer's limit
and CREDIT (what the connection's limit leaves, §4.1), the FIN with its
last data (or alone, when the data has all gone)."
  (let* ((pending (min (- (length (stream-out stream)) (stream-sent stream))
                       (max 0 (- (stream-send-limit stream) (stream-sent stream)))
                       credit))
         (overhead (+ 1 (varint-length (stream-id stream)) (varint-length (stream-sent stream)) 2))
         (n (max 0 (min pending (- budget overhead)))))
    (when (or (plusp n)
              ;; the FIN alone, once every octet before it has gone
              (and (stream-fin stream) (not (stream-fin-sent stream))
                   (= (stream-sent stream) (length (stream-out stream))) (>= budget overhead)))
      (let* ((at (stream-sent stream))
             (fin (and (stream-fin stream) (= (+ at n) (length (stream-out stream))))))
        (setf (stream-sent stream) (+ at n))
        (when fin (setf (stream-fin-sent stream) t))
        (stream-frame (stream-id stream) (subseq (stream-out stream) at (+ at n)) :offset at :fin fin)))))
