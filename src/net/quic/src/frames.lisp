;;;; quic/src/frames.lisp — RFC 9000 §12.4 and §19, Frames; and the DATAGRAM
;;;; frame, an extension's (its layout below cites it).
;;;;
;;;; Each frame is declared as RFC 9000 §19 draws it (layout.lisp), and
;;;; +FRAME-TYPES+ is §12.4's Table 3, row for row: the type values, the
;;;; frame's name and section, the packet types it may be sent in and its
;;;; special handling. test/q2.lisp holds both against the RFC.
;;;;
;;;; A frame is a plist: :FRAME its name as a keyword (:ACK), then its
;;;; fields as its layout reads them (:TYPE 2 :LARGEST-ACKNOWLEDGED 7 ...).
;;;; A run of PADDING frames is one plist, :COUNT long.

(in-package #:cl-selvedge-quic)

(defun type-bit (mask)
  "A :WHEN for a field present when the frame type has a bit of MASK set."
  (lambda (fields context) (declare (ignore context)) (logtest mask (getf fields :type))))

(defun type-is (value)
  (lambda (fields context) (declare (ignore context)) (eql value (getf fields :type))))

(defparameter +ack-range+
  '(("Gap" "i") ("ACK Range Length" "i"))
  "§19.3.1.")

(defparameter +ecn-counts+
  '(("ECT0 Count" "i") ("ECT1 Count" "i") ("ECN-CE Count" "i"))
  "§19.3.2.")

(defparameter +frame-layouts+
  `((:padding ("Type" "i" :value "0x00"))
    (:ping ("Type" "i" :value "0x01"))
    (:ack ("Type" "i" :value "0x02..0x03")
          ("Largest Acknowledged" "i")
          ("ACK Delay" "i")
          ("ACK Range Count" "i")
          ("First ACK Range" "i")
          ("ACK Range" ".." :count "ACK Range Count" :layout +ack-range+)
          ;; type 0x03 carries the ECN counts (§19.3)
          ("ECN Counts" ".." :when ,(type-is #x03) :layout +ecn-counts+))
    (:reset-stream ("Type" "i" :value "0x04")
                   ("Stream ID" "i")
                   ("Application Protocol Error Code" "i")
                   ("Final Size" "i"))
    (:stop-sending ("Type" "i" :value "0x05")
                   ("Stream ID" "i")
                   ("Application Protocol Error Code" "i"))
    (:crypto ("Type" "i" :value "0x06")
             ("Offset" "i")
             ("Length" "i")
             ("Crypto Data" ".." :length "Length"))
    (:new-token ("Type" "i" :value "0x07")
                ("Token Length" "i")
                ("Token" ".." :length "Token Length"))
    ;; the type's OFF bit (0x04) brings the Offset, its LEN bit (0x02) the
    ;; Length, without which the data runs to the end of the packet; its FIN
    ;; bit (0x01) ends the stream (§19.8)
    (:stream ("Type" "i" :value "0x08..0x0f")
             ("Stream ID" "i")
             ("Offset" "i" :when ,(type-bit #x04))
             ("Length" "i" :when ,(type-bit #x02))
             ("Stream Data" ".." :length ,(lambda (fields left context)
                                            (declare (ignore context))
                                            (if (logtest #x02 (getf fields :type)) (getf fields :length) left))))
    (:max-data ("Type" "i" :value "0x10")
               ("Maximum Data" "i"))
    (:max-stream-data ("Type" "i" :value "0x11")
                      ("Stream ID" "i")
                      ("Maximum Stream Data" "i"))
    (:max-streams ("Type" "i" :value "0x12..0x13")
                  ("Maximum Streams" "i"))
    (:data-blocked ("Type" "i" :value "0x14")
                   ("Maximum Data" "i"))
    (:stream-data-blocked ("Type" "i" :value "0x15")
                          ("Stream ID" "i")
                          ("Maximum Stream Data" "i"))
    (:streams-blocked ("Type" "i" :value "0x16..0x17")
                      ("Maximum Streams" "i"))
    (:new-connection-id ("Type" "i" :value "0x18")
                        ("Sequence Number" "i")
                        ("Retire Prior To" "i")
                        ("Length" "8")
                        ("Connection ID" "8..160" :length "Length")
                        ("Stateless Reset Token" "128"))
    (:retire-connection-id ("Type" "i" :value "0x19")
                           ("Sequence Number" "i"))
    (:path-challenge ("Type" "i" :value "0x1a")
                     ("Data" "64"))
    (:path-response ("Type" "i" :value "0x1b")
                    ("Data" "64"))
    ;; type 0x1c, a transport error, names the frame type that caused it;
    ;; 0x1d is the application's (§19.19)
    (:connection-close ("Type" "i" :value "0x1c..0x1d")
                       ("Error Code" "i")
                       ("Frame Type" "i" :when ,(type-is #x1c))
                       ("Reason Phrase Length" "i")
                       ("Reason Phrase" ".." :length "Reason Phrase Length"))
    (:handshake-done ("Type" "i" :value "0x1e"))
    ;; RFC 9221 §4: the LEN bit (0x01) brings the Length
    (:datagram ("Type" "i" :value "0x30..0x31")
               ("Length" "i" :when ,(type-bit #x01))
               ("Datagram Data" ".." :length ,(lambda (fields left context)
                                                (declare (ignore context))
                                                (if (logtest #x01 (getf fields :type)) (getf fields :length) left)))))
  "Each frame's layout, as RFC 9000 §19 (and RFC 9221 §4 for DATAGRAM) draws it.")

(defparameter +frame-types+
  '(("0x00" "PADDING" "Section 19.1" "IH01" "NP")
    ("0x01" "PING" "Section 19.2" "IH01" "")
    ("0x02-0x03" "ACK" "Section 19.3" "IH_1" "NC")
    ("0x04" "RESET_STREAM" "Section 19.4" "__01" "")
    ("0x05" "STOP_SENDING" "Section 19.5" "__01" "")
    ("0x06" "CRYPTO" "Section 19.6" "IH_1" "")
    ("0x07" "NEW_TOKEN" "Section 19.7" "___1" "")
    ("0x08-0x0f" "STREAM" "Section 19.8" "__01" "F")
    ("0x10" "MAX_DATA" "Section 19.9" "__01" "")
    ("0x11" "MAX_STREAM_DATA" "Section 19.10" "__01" "")
    ("0x12-0x13" "MAX_STREAMS" "Section 19.11" "__01" "")
    ("0x14" "DATA_BLOCKED" "Section 19.12" "__01" "")
    ("0x15" "STREAM_DATA_BLOCKED" "Section 19.13" "__01" "")
    ("0x16-0x17" "STREAMS_BLOCKED" "Section 19.14" "__01" "")
    ("0x18" "NEW_CONNECTION_ID" "Section 19.15" "__01" "P")
    ("0x19" "RETIRE_CONNECTION_ID" "Section 19.16" "__01" "")
    ("0x1a" "PATH_CHALLENGE" "Section 19.17" "__01" "P")
    ("0x1b" "PATH_RESPONSE" "Section 19.18" "___1" "P")
    ("0x1c-0x1d" "CONNECTION_CLOSE" "Section 19.19" "ih01" "N")
    ("0x1e" "HANDSHAKE_DONE" "Section 19.20" "___1" ""))
  "§12.4's Table 3: each frame type's values, name, definition, the packet
types it may be in (I Initial, H Handshake, 0 0-RTT, 1 1-RTT; in lower case,
only the first of its values: a CONNECTION_CLOSE of type 0x1c) and its
handling (N not ack-eliciting, C not counted in flight, P probing, F flow
controlled).")

(defparameter +extension-frame-types+
  '(("0x30-0x31" "DATAGRAM" "RFC 9221 Section 4" "__01" ""))
  "Frame types beyond RFC 9000's, in its Table 3's form. RFC 9221 §4: a
DATAGRAM frame is application data, so it goes in 0-RTT and 1-RTT packets
only (§5: it is ack-eliciting, and not flow controlled).")

(defun frame-type-range (text)
  "Table 3's \"0x02-0x03\" as (#x02 . #x03), \"0x06\" as (#x06 . #x06)."
  (let* ((dash (position #\- text))
         (low (parse-integer text :start 2 :end dash :radix 16)))
    (cons low (if dash (parse-integer text :start (+ dash 3) :radix 16) low))))

(defun frame-keyword (name)
  (intern (substitute #\- #\_ name) :keyword))

(defun frame-entry (type)
  "TYPE's row of Table 3 (or of the extensions'), or NIL."
  (find-if (lambda (row) (destructuring-bind (low . high) (frame-type-range (first row)) (<= low type high)))
           (append +frame-types+ +extension-frame-types+)))

(defun frame-layout (name)
  (or (cdr (assoc name +frame-layouts+)) (error "No frame ~s." name)))

;;; ── Reading ─────────────────────────────────────────────────────────

(defun frame-error (type format &rest arguments)
  (error 'quic-error :code (transport-error-code "FRAME_ENCODING_ERROR") :frame-type type
                     :reason (apply #'format nil format arguments)))

(defun decode-frame (octets &key (start 0) (end (length octets)))
  "The frame at START in OCTETS: (values FRAME NEXT). A frame type of no
known frame is FRAME_ENCODING_ERROR, as is one written longer than it need
be (§12.4) or a frame whose fields break §19's rules."
  (multiple-value-bind (type next) (decode-varint octets start)
    (unless (= (- next start) (varint-length type))
      (frame-error type "the frame type is not in its shortest encoding (§12.4)"))
    (let ((row (frame-entry type)))
      (unless row (frame-error type "an unknown frame type (§12.4)"))
      (let ((name (frame-keyword (second row))))
        (if (eq name :padding)
            ;; a run of PADDING is one frame
            (let ((stop (or (position 0 octets :start start :end end :test-not #'eql) end)))
              (values (list :frame :padding :type 0 :count (- stop start)) stop))
            (multiple-value-bind (fields after)
                (handler-bind ((quic-error (lambda (condition)
                                             (unless (quic-error-frame-type condition)
                                               (frame-error type "~a" (quic-error-reason condition))))))
                  (decode-layout (frame-layout name) octets :start start :end end))
              (let ((frame (list* :frame name fields)))
                (check-frame frame)
                (values frame after))))))))

(defun check-frame (frame)
  "§19's rules on a frame's values that its layout cannot say."
  (let ((type (getf frame :type)))
    (case (getf frame :frame)
      (:ack
       ;; §19.3.1: no range may go below packet number 0
       (handler-case (ack-ranges frame)
         (error () (frame-error type "an ACK range below packet number 0 (§19.3.1)"))))
      ((:stream :crypto)
       ;; §19.8, §19.6: the largest offset is 2^62-1
       (when (> (+ (or (getf frame :offset) 0)
                   (length (or (getf frame :stream-data) (getf frame :crypto-data))))
                (1- (expt 2 62)))
         (frame-error type "data beyond offset 2^62-1 (§19.8)")))
      ((:max-streams :streams-blocked)
       ;; §19.11, §19.14: at most 2^60 streams
       (when (> (getf frame :maximum-streams) (expt 2 60))
         (frame-error type "more than 2^60 streams (§19.11)")))
      (:new-token
       ;; §19.7: an empty token
       (when (zerop (length (getf frame :token)))
         (frame-error type "an empty token (§19.7)")))
      (:new-connection-id
       ;; §19.15: Retire Prior To above the Sequence Number
       (when (> (getf frame :retire-prior-to) (getf frame :sequence-number))
         (frame-error type "Retire Prior To above the Sequence Number (§19.15)")))))
  frame)

(defun decode-frames (payload &key (start 0) (end (length payload)))
  "Every frame of a packet's PAYLOAD, in order. §12.4: a packet's payload
holds at least one frame."
  (when (>= start end)
    (quic-error "PROTOCOL_VIOLATION" "a packet with no frames (§12.4)"))
  (loop while (< start end)
        collect (multiple-value-bind (frame next) (decode-frame payload :start start :end end)
                  (setf start next)
                  frame)))

;;; ── Writing ─────────────────────────────────────────────────────────

(defun encode-frame (frame)
  "FRAME's octets."
  (if (eq (getf frame :frame) :padding)
      (make-octets (or (getf frame :count) 1))
      (encode-layout (frame-layout (getf frame :frame)) (cddr frame))))

(defun encode-frames (frames)
  (apply #'octets (mapcar #'encode-frame frames)))

;;; ── Which packets may carry which frames ────────────────────────────

(defun frame-permitted-p (frame packet-type)
  "May FRAME be sent in a packet of PACKET-TYPE (:initial, :handshake,
:0-rtt or :1-rtt)? Table 3's Pkts."
  (let* ((type (getf frame :type))
         (row (frame-entry type))
         (letter (char (fourth row) (ecase packet-type (:initial 0) (:handshake 1) (:0-rtt 2) (:1-rtt 3)))))
    (cond ((char= letter #\_) nil)
          ((lower-case-p letter) (= type (car (frame-type-range (first row)))))
          (t t))))

(defun check-frames-permitted (frames packet-type)
  "§12.4: a frame in a packet type that may not carry it is
PROTOCOL_VIOLATION."
  (dolist (frame frames frames)
    (unless (frame-permitted-p frame packet-type)
      (error 'quic-error :code (transport-error-code "PROTOCOL_VIOLATION") :frame-type (getf frame :type)
                         :reason (format nil "a ~a frame in a~:[~;n~] ~(~a~) packet (§12.4)"
                                         (second (frame-entry (getf frame :type)))
                                         (eq packet-type :initial) packet-type)))))

;;; ── ACK ranges (§19.3.1) ────────────────────────────────────────────

(defun ack-ranges (frame)
  "The packet numbers an ACK frame acknowledges, as ranges (LARGEST .
SMALLEST), largest first: the first range down from Largest Acknowledged,
then each a Gap and a length below the last (§19.3.1)."
  (let* ((largest (getf frame :largest-acknowledged))
         (smallest (- largest (getf frame :first-ack-range)))
         (ranges (list (cons largest smallest))))
    (when (minusp smallest) (error "An ACK range below 0."))
    (dolist (range (getf frame :ack-range) (nreverse ranges))
      (let* ((high (- smallest (getf range :gap) 2))
             (low (- high (getf range :ack-range-length))))
        (when (minusp low) (error "An ACK range below 0."))
        (push (cons high low) ranges)
        (setf smallest low)))))

(defun ack-frame (ranges &key (delay 0) ecn)
  "An ACK frame acknowledging RANGES ((LARGEST . SMALLEST) ..., largest
first, not touching), ACK Delay DELAY; with ECN, a list of the three counts,
of type 0x03."
  (let ((largest (car (first ranges))))
    (append (list :frame :ack :type (if ecn #x03 #x02)
                  :largest-acknowledged largest :ack-delay delay
                  :ack-range-count (1- (length ranges))
                  :first-ack-range (- largest (cdr (first ranges)))
                  :ack-range (loop for (previous next) on ranges
                                   while next
                                   collect (list :gap (- (cdr previous) (car next) 2)
                                                 :ack-range-length (- (car next) (cdr next)))))
            (and ecn (list :ecn-counts (list :ect0-count (first ecn) :ect1-count (second ecn)
                                             :ecn-ce-count (third ecn)))))))

(defun crypto-frame (offset data)
  (list :frame :crypto :type #x06 :offset offset :length (length data) :crypto-data data))

(defun stream-frame (stream-id data &key (offset 0) fin (length t))
  "A STREAM frame of DATA at OFFSET on STREAM-ID (§19.8): its type's OFF bit
set when OFFSET is not 0, its LEN bit when LENGTH (else the data runs to the
end of the packet), its FIN bit when FIN."
  (append (list :frame :stream
                :type (logior #x08 (if (plusp offset) #x04 0) (if length #x02 0) (if fin #x01 0))
                :stream-id stream-id)
          (and (plusp offset) (list :offset offset))
          (and length (list :length (length data)))
          (list :stream-data data)))
