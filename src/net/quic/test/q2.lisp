;;;; quic/test/q2.lisp — Q2: frames and packets against the RFCs, read from
;;;; their semantic forms (specs/semantic/), nothing copied by hand:
;;;;   RFC 9000 §12.4's Table 3 (the frame types and the packets they may
;;;;     go in) and RFC 9000 §20's Table 7 (the transport error codes), against the
;;;;     tables the source holds;
;;;;   every packet and frame RFC 9000 §17 and §19 and RFC 9221 §4 draw,
;;;;     field for field, against the layouts the source reads and writes
;;;;     them by; and every figure of that notation accounted for;
;;;;   RFC 9001 Appendix A's packets: their frames and headers read, and
;;;;     written again to the same octets, coalesced and apart;
;;;; and every frame written and read back, cut short, or broken in each
;;;; way RFC 9000 §19 names.

(in-package #:cl-selvedge-quic-test)

(defun cells (rfc anchor)
  "Each row of the table ANCHOR in RFC's semantic form, its cells' text.
A zero-width space (U+200B, which the RFC Editor's rendering puts in a long
value so it may break: \"0x0100-​0x01ff\") is not content."
  (let ((rows (xpath (format nil "//table[@anchor = ~a]/row ! string-join(cell ! normalize-space(), '|')"
                             (xpath-string anchor))
                     (semantic rfc))))
    (mapcar (lambda (row) (uiop:split-string (remove (code-char #x200b) row) :separator '(#\|)))
            (if (listp rows) rows (list rows)))))

(defun struct-fields (rfc name)
  "The fields of the figure NAME in RFC 9000's notation (§1.3), each (NAME
WIDTH OPTIONAL REPEATED VALUE)."
  (let ((rows (xpath (format nil "//figure[@kind = 'struct'][@name = ~a]/field ! string-join((@name, @width, string(@optional), string(@repeated), string(@value)), '|')"
                             (xpath-string name))
                     (semantic rfc))))
    (mapcar (lambda (row)
              (destructuring-bind (field width optional repeated value) (uiop:split-string row :separator '(#\|))
                (list field width (string= optional "true") (string= repeated "true")
                      (and (plusp (length value)) value))))
            (if (listp rows) rows (list rows)))))

(defun struct-names (rfc)
  (let ((names (xpath "//figure[@kind = 'struct']/@name ! string()" (semantic rfc))))
    (if (listp names) names (list names))))

(defun layout-fields (layout)
  "LAYOUT's fields as STRUCT-FIELDS gives a figure's."
  (mapcar (lambda (field)
            (destructuring-bind (name width &key when count value &allow-other-keys) field
              (list name width (and when t) (and count t) value)))
          layout))

;;; ── The tables ──────────────────────────────────────────────────────

(defun check-tables ()
  (check "RFC 9000 §12.4, Table 3: the frame types, their sections, packets and handling, row for row"
         (cells 9000 "frame-types") selvedge-quic::+frame-types+)
  (check "RFC 9000 §20.1, Table 7: the transport error codes, value for value"
         (mapcar (lambda (row) (list (first row) (second row))) (cells 9000 "iana-error-table"))
         (mapcar (lambda (entry)
                   (destructuring-bind (value name) entry
                     (list (if (consp value)
                               (format nil "0x~4,'0x-0x~4,'0x" (car value) (cdr value))
                               (format nil "0x~2,'0x" value))
                           name)))
                 selvedge-quic::+transport-errors+))
  (check "RFC 9221 §4: DATAGRAM's type values, as its prose gives them"
         '("0x30" "0x31")
         (first (prose-matches "or the values (0x[0-9a-f]+) and (0x[0-9a-f]+)" (section-prose 9221 "4")))))

;;; ── The figures ─────────────────────────────────────────────────────

(defparameter *frame-figures*
  '((9000 "PADDING Frame" :padding) (9000 "PING Frame" :ping) (9000 "ACK Frame" :ack)
    (9000 "RESET_STREAM Frame" :reset-stream) (9000 "STOP_SENDING Frame" :stop-sending)
    (9000 "CRYPTO Frame" :crypto) (9000 "NEW_TOKEN Frame" :new-token) (9000 "STREAM Frame" :stream)
    (9000 "MAX_DATA Frame" :max-data) (9000 "MAX_STREAM_DATA Frame" :max-stream-data)
    (9000 "MAX_STREAMS Frame" :max-streams) (9000 "DATA_BLOCKED Frame" :data-blocked)
    (9000 "STREAM_DATA_BLOCKED Frame" :stream-data-blocked) (9000 "STREAMS_BLOCKED Frame" :streams-blocked)
    (9000 "NEW_CONNECTION_ID Frame" :new-connection-id) (9000 "RETIRE_CONNECTION_ID Frame" :retire-connection-id)
    (9000 "PATH_CHALLENGE Frame" :path-challenge) (9000 "PATH_RESPONSE Frame" :path-response)
    (9000 "CONNECTION_CLOSE Frame" :connection-close) (9000 "HANDSHAKE_DONE Frame" :handshake-done)
    (9221 "DATAGRAM Frame" :datagram)))

(defparameter *part-figures*
  '((9000 "ACK Range" selvedge-quic::+ack-range+) (9000 "ECN Counts" selvedge-quic::+ecn-counts+)))

(defparameter *packet-figures*
  '((9000 "Long Header Packet" :long-header) (9000 "Version Negotiation Packet" :version-negotiation)
    (9000 "Initial Packet" :initial) (9000 "0-RTT Packet" :0-rtt) (9000 "Handshake Packet" :handshake)
    (9000 "Retry Packet" :retry) (9000 "1-RTT Packet" :1-rtt)))

(defparameter *figures-not-declared*
  '((9000 "Example Structure" "RFC 9000 §1.3's notation itself")
    (9000 "Packet Payload" "RFC 9000 §12.4: frames one after another, DECODE-FRAMES")
    (9000 "Frame" "RFC 9000 §12.4: a type and its fields, DECODE-FRAME")
    (9000 "Stateless Reset" "RFC 9000 §10.3: Q4")
    (9000 "Transport Parameters" "RFC 9000 §18: Q3")
    (9000 "Transport Parameter" "RFC 9000 §18: Q3")
    (9000 "Preferred Address" "RFC 9000 §18.2: Q3")
    (9001 "Initial Packet" "RFC 9001 §5.4.1: the packet as header protection sees it, RFC 9000 §17.2.2's again")
    (9001 "Retry Pseudo-Packet" "RFC 9001 §5.8: RETRY-INTEGRITY-TAG")
    (9002 "ACK Frame" "RFC 9002's copy of RFC 9000 §19.3, for its reader"))
  "Each figure of the notation the source does not declare, and why.")

(defun check-figures ()
  (dolist (entry *frame-figures*)
    (destructuring-bind (rfc name frame) entry
      (check (format nil "RFC ~d: the ~a's fields, as drawn, are its layout's" rfc name)
             (struct-fields rfc name) (layout-fields (selvedge-quic::frame-layout frame)))))
  (dolist (entry *part-figures*)
    (destructuring-bind (rfc name layout) entry
      (check (format nil "RFC ~d: the ~a's fields, as drawn, are its layout's" rfc name)
             (struct-fields rfc name) (layout-fields (symbol-value layout)))))
  (dolist (entry *packet-figures*)
    (destructuring-bind (rfc name packet) entry
      (check (format nil "RFC ~d: the ~a's fields, as drawn, are its layout's" rfc name)
             (struct-fields rfc name) (layout-fields (selvedge-quic::packet-layout packet)))))
  (check "every figure in RFC 9000's notation, in RFCs 9000, 9001, 9002 and 9221, is declared or said why not"
         '()
         (loop for rfc in '(9000 9001 9002 9221)
               append (loop for name in (struct-names rfc)
                            unless (or (find-if (lambda (e) (and (= (first e) rfc) (string= (second e) name)))
                                                (append *frame-figures* *part-figures* *packet-figures*
                                                        *figures-not-declared*)))
                              collect (format nil "RFC ~d ~a" rfc name)))))

;;; ── RFC 9001 Appendix A ─────────────────────────────────────────────

(defun frame-summary (frame)
  (list (getf frame :frame)
        (case (getf frame :frame)
          (:crypto (list (getf frame :offset) (length (getf frame :crypto-data))))
          (:ack (ack-ranges frame))
          (:padding (getf frame :count)))))

(defun check-appendix-a-frames ()
  (let* ((client (figure-octets 9001 "a.2" 1))
         (padded (octets client (selvedge-quic::make-octets (- 1162 (length client)))))
         (server (figure-octets 9001 "a.3" 1)))
    (check "RFC 9001 §A.2: the client Initial's frames are a CRYPTO frame from offset 0 of the rest of the figure"
           (list (list :crypto (list 0 (- (length client) 4))))
           (mapcar #'frame-summary (decode-frames client)))
    (check "RFC 9001 §A.2: padded to 1162 octets, then PADDING"
           (list (list :crypto (list 0 (- (length client) 4))) (list :padding (- 1162 (length client))))
           (mapcar #'frame-summary (decode-frames padded)))
    (check "RFC 9001 §A.2: written again, the same octets" padded (encode-frames (decode-frames padded)))
    ;; the ACK frame five octets, the CRYPTO frame's type, offset and
    ;; two-octet length four
    (check "RFC 9001 §A.3: the server Initial's frames are an ACK of packet 0, then a CRYPTO frame from offset 0"
           (list (list :ack '((0 . 0))) (list :crypto (list 0 (- (length server) 9))))
           (mapcar #'frame-summary (decode-frames server)))
    (check "RFC 9001 §A.3: written again, the same octets" server (encode-frames (decode-frames server)))
    (check "RFC 9001 §A.2: an Initial packet may carry them; §A.3's too"
           t (and (check-frames-permitted (decode-frames padded) :initial)
                  (check-frames-permitted (decode-frames server) :initial)
                  t))))

(defun check-appendix-a-headers ()
  (let ((dcid (dcid)))
    (dolist (case '(("a.2" "client Initial" 1162 2) ("a.3" "server Initial" nil 1)))
      (destructuring-bind (section name padded-to number) case
        (let* ((header (figure-octets 9001 section 2))
               (packet (figure-octets 9001 section 4))
               (frames (figure-octets 9001 section 1))
               (payload-length (or padded-to (length frames)))
               (fields (decode-packet-header header)))
          (check (format nil "RFC 9001 §~:@(~a~): the ~a's header read: version 1, its connection IDs, its Length (its packet number, payload and tag) and packet number"
                         section name)
                 (list 1 (if (string= section "a.2") dcid (selvedge-quic::make-octets 0))
                       (+ (1+ (getf fields :packet-number-length)) payload-length 16) number)
                 (list (getf fields :version) (getf fields :destination-connection-id)
                       (getf fields :length) (getf fields :packet-number)))
          (check (format nil "RFC 9001 §~:@(~a~): and written from those fields, the same header" section)
                 header
                 (long-header :initial :destination-connection-id (getf fields :destination-connection-id)
                                       :source-connection-id (getf fields :source-connection-id)
                                       :packet-number (getf fields :packet-number)
                                       :packet-number-length (1+ (getf fields :packet-number-length))
                                       :payload-length payload-length))
          (check (format nil "RFC 9001 §~:@(~a~): the protected packet's bounds, from its layout, as LONG-HEADER-PN-OFFSET finds them" section)
                 (multiple-value-list (long-header-pn-offset packet))
                 (multiple-value-bind (type fields pn-offset end) (packet-bounds packet)
                   (declare (ignore type fields))
                   (list pn-offset end))))))
    (let* ((retry (figure-octets 9001 "a.4" 1))
           (fields (decode-layout (selvedge-quic::packet-layout :retry) retry)))
      (check "RFC 9001 §A.4: the Retry packet read: no Destination Connection ID, its Source, the token \"token\", the tag"
             (list (selvedge-quic::make-octets 0) (hex-octets "f067a5502a4262b5")
                   (map '(vector (unsigned-byte 8)) #'char-code "token") (subseq retry (- (length retry) 16)))
             (list (getf fields :destination-connection-id) (getf fields :source-connection-id)
                   (getf fields :retry-token) (getf fields :retry-integrity-tag)))
      (check "RFC 9001 §A.4: and written again, the same octets"
             retry (encode-layout (selvedge-quic::packet-layout :retry) fields)))
    (flet ((at (figure name) (statement 9001 "a.5" name :figure figure)))
      (let* ((header (at 2 "unprotected header"))
             (fields (decode-packet-header header))
             (pn (parse-integer (at 2 "pn") :junk-allowed t)))
        (check "RFC 9001 §A.5: the short header read: no Destination Connection ID, a 3-octet packet number, its truncated number"
               (list :1-rtt (selvedge-quic::make-octets 0) 2 (ldb (byte 24 0) pn))
               (list (packet-type header) (getf fields :destination-connection-id)
                     (getf fields :packet-number-length) (getf fields :packet-number)))
        (check "RFC 9001 §A.5: and written again, the same header"
               header (short-header :destination-connection-id (selvedge-quic::make-octets 0)
                                    :packet-number (ldb (byte 24 0) pn) :packet-number-length 3))
        (check "RFC 9001 §A.5: its payload is one PING frame"
               '((:ping nil)) (mapcar #'frame-summary (decode-frames (at 2 "payload plaintext"))))))
    (let* ((initial (figure-octets 9001 "a.3" 4))
           (short (statement 9001 "a.5" "packet" :figure 4))
           (datagram (octets initial short)))
      (check "RFC 9000 §12.2: §A.3's Initial and §A.5's 1-RTT packet coalesced, found apart"
             (list (list :initial 0 (length initial)) (list :1-rtt (length initial) (length datagram)))
             (mapcar (lambda (p) (list (first p) (second p) (fourth p))) (datagram-packets datagram))))))

;;; ── Every frame, written and read; broken ───────────────────────────

(defvar *random* (sb-ext:seed-random-state 9000))

(defun random-octets (n) (let ((o (selvedge-quic::make-octets n))) (dotimes (i n o) (setf (aref o i) (random 256 *random*)))))
(defun random-varint () (let ((bits (nth (random 4 *random*) '(6 14 30 62)))) (random (expt 2 bits) *random*)))

(defun random-frame (name)
  "A frame NAME with random values within RFC 9000 §19's rules."
  (ecase name
    (:ping (list :frame :ping :type 1))
    (:ack (let ((ranges '()) (at (+ 1000 (random 100000 *random*))))
            (dotimes (i (random 5 *random*))
              (let ((low (max 0 (- at (random 50 *random*)))))
                (push (cons at low) ranges)
                (setf at (- low 2 (random 50 *random*)))
                (when (< at 0) (return))))
            (ack-frame (or (nreverse ranges) (list (cons 5 0))) :delay (random 1000 *random*)
                       :ecn (and (zerop (random 2 *random*)) (list (random-varint) (random-varint) (random-varint))))))
    (:reset-stream (list :frame :reset-stream :type 4 :stream-id (random-varint)
                         :application-protocol-error-code (random-varint) :final-size (random (expt 2 40) *random*)))
    (:stop-sending (list :frame :stop-sending :type 5 :stream-id (random-varint) :application-protocol-error-code (random-varint)))
    (:crypto (crypto-frame (random 100000 *random*) (random-octets (random 300 *random*))))
    (:new-token (let ((token (random-octets (1+ (random 64 *random*)))))
                  (list :frame :new-token :type 7 :token-length (length token) :token token)))
    (:stream (stream-frame (random-varint) (random-octets (random 200 *random*))
                           :offset (random 100000 *random*) :fin (zerop (random 2 *random*))))
    (:max-data (list :frame :max-data :type #x10 :maximum-data (random-varint)))
    (:max-stream-data (list :frame :max-stream-data :type #x11 :stream-id (random-varint) :maximum-stream-data (random-varint)))
    (:max-streams (list :frame :max-streams :type (+ #x12 (random 2 *random*)) :maximum-streams (random (expt 2 60) *random*)))
    (:data-blocked (list :frame :data-blocked :type #x14 :maximum-data (random-varint)))
    (:stream-data-blocked (list :frame :stream-data-blocked :type #x15 :stream-id (random-varint) :maximum-stream-data (random-varint)))
    (:streams-blocked (list :frame :streams-blocked :type (+ #x16 (random 2 *random*)) :maximum-streams (random (expt 2 60) *random*)))
    (:new-connection-id (let ((sequence (random-varint)) (id (random-octets (1+ (random 20 *random*)))))
                          (list :frame :new-connection-id :type #x18 :sequence-number sequence
                                :retire-prior-to (random (1+ sequence) *random*) :length (length id)
                                :connection-id id :stateless-reset-token (random-octets 16))))
    (:retire-connection-id (list :frame :retire-connection-id :type #x19 :sequence-number (random-varint)))
    (:path-challenge (list :frame :path-challenge :type #x1a :data (random-octets 8)))
    (:path-response (list :frame :path-response :type #x1b :data (random-octets 8)))
    (:connection-close (let ((reason (random-octets (random 40 *random*))) (transport (zerop (random 2 *random*))))
                         (append (list :frame :connection-close :type (if transport #x1c #x1d) :error-code (random-varint))
                                 (and transport (list :frame-type (random 31 *random*)))
                                 (list :reason-phrase-length (length reason) :reason-phrase reason))))
    (:handshake-done (list :frame :handshake-done :type #x1e))
    (:datagram (let ((data (random-octets (random 100 *random*))) (len (zerop (random 2 *random*))))
                 (append (list :frame :datagram :type (if len #x31 #x30))
                         (and len (list :length (length data))) (list :datagram-data data))))))

(defparameter *random-frames*
  '(:ping :ack :reset-stream :stop-sending :crypto :new-token :stream :max-data :max-stream-data :max-streams
    :data-blocked :stream-data-blocked :streams-blocked :new-connection-id :retire-connection-id
    :path-challenge :path-response :connection-close :handshake-done :datagram))

(defun error-name (thunk)
  "The transport error THUNK signals, by name; :NONE when it returns."
  (handler-case (progn (funcall thunk) :none)
    (quic-error (e) (transport-error-name (quic-error-code e)))
    (error (e) (format nil "not a QUIC error: ~a" e))))

(defun check-round-trips ()
  (let ((wrong '()) (count 0))
    (dolist (name *random-frames*)
      (dotimes (i 50)
        (let* ((frame (random-frame name)) (octets (encode-frame frame)))
          (incf count)
          (multiple-value-bind (read next) (decode-frame octets)
            (unless (and (equalp read frame) (= next (length octets)))
              (push (list name frame read) wrong))))))
    (check (format nil "~d random frames, ~d of each of the ~d kinds that carry fields or none, written and read back the same"
                   count (/ count (length *random-frames*)) (length *random-frames*))
           '() wrong)))

(defun check-broken-frames ()
  ;; a frame cut short, at every length; but a STREAM or DATAGRAM frame
  ;; without a Length runs to the end, so is read short, not refused
  (let ((wrong '()))
    (dolist (name (remove-if (lambda (n) (member n '(:ping :handshake-done))) *random-frames*))
      (dotimes (i 5)
        (let* ((frame (random-frame name)) (octets (encode-frame frame)))
          (unless (or (and (eq name :stream) (not (logtest 2 (getf frame :type))))
                      (and (eq name :datagram) (= (getf frame :type) #x30)))
            (loop for cut from 1 below (length octets)
                  for got = (error-name (lambda () (decode-frame octets :end cut)))
                  unless (equal got "FRAME_ENCODING_ERROR")
                    do (push (list name cut got) wrong))))))
    (check "every frame cut short at every length is FRAME_ENCODING_ERROR (RFC 9000 §12.4), never another error or a frame"
           '() (subseq wrong 0 (min 5 (length wrong)))))
  (check "RFC 9000 §19's refusals: a type not in its shortest encoding, an unknown type, a connection ID of 0 or 21 octets, Retire Prior To above the Sequence Number, an empty token, an ACK range below 0, more than 2^60 streams"
         (make-list 8 :initial-element "FRAME_ENCODING_ERROR")
         (mapcar #'error-name
                 (list (lambda () (decode-frame (hex-octets "4001")))
                       (lambda () (decode-frame (hex-octets "1f")))
                       (lambda () (decode-frame (octets (hex-octets "18000000") (selvedge-quic::make-octets 16))))
                       (lambda () (decode-frame (octets (hex-octets "18000015") (selvedge-quic::make-octets 37))))
                       (lambda () (decode-frame (octets (hex-octets "18010201aa") (selvedge-quic::make-octets 16))))
                       (lambda () (decode-frame (hex-octets "0700")))
                       (lambda () (decode-frame (hex-octets "0205000006")))
                       (lambda () (decode-frame (octets (hex-octets "12") (encode-varint (1+ (expt 2 60)))))))))
  (check "RFC 9000 §12.4: a packet with no frames is PROTOCOL_VIOLATION"
         "PROTOCOL_VIOLATION" (error-name (lambda () (decode-frames (selvedge-quic::make-octets 0)))))
  (check "Table 3's Pkts: STREAM not in an Initial, 0x1d CONNECTION_CLOSE not in a Handshake packet but 0x1c is, NEW_TOKEN only in 1-RTT, DATAGRAM in 0-RTT"
         '(nil nil t nil t t)
         (list (frame-permitted-p (stream-frame 0 (selvedge-quic::make-octets 1)) :initial)
               (frame-permitted-p '(:frame :connection-close :type #x1d) :handshake)
               (frame-permitted-p '(:frame :connection-close :type #x1c) :handshake)
               (frame-permitted-p '(:frame :new-token :type 7) :0-rtt)
               (frame-permitted-p '(:frame :new-token :type 7) :1-rtt)
               (frame-permitted-p '(:frame :datagram :type #x30) :0-rtt)))
  (check "RFC 9000 §12.4: a frame a packet type may not carry is PROTOCOL_VIOLATION"
         "PROTOCOL_VIOLATION"
         (error-name (lambda () (check-frames-permitted (list (stream-frame 0 (selvedge-quic::make-octets 1))) :handshake)))))

(defun check-version-negotiation-packet ()
  ;; named apart from Q6's CHECK-VERSION-NEGOTIATION (internal record of 2026-12-17): one package,
  ;; and the later definition, q6.lisp's, had replaced this one, so RUN-Q2
  ;; ran Q6's cells and never this
  (let* ((packet (version-negotiation-packet (hex-octets "0102") (hex-octets "a1a2a3a4") '(1 #x6b3343cf)))
         (fields (decode-layout (selvedge-quic::packet-layout :version-negotiation) packet)))
    (check "RFC 9000 §17.2.1: a Version Negotiation packet, version 0, the IDs swapped as given, its versions read back"
           (list :version-negotiation 0 (hex-octets "0102") (hex-octets "a1a2a3a4") '(1 #x6b3343cf))
           (list (packet-type packet) (getf fields :version) (getf fields :destination-connection-id)
                 (getf fields :source-connection-id) (getf fields :supported-version)))))

;;; ── Run ─────────────────────────────────────────────────────────────

(defun run-q2 ()
  "Q2. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-tables #'check-figures #'check-appendix-a-frames #'check-appendix-a-headers
                      #'check-round-trips #'check-broken-frames #'check-version-negotiation-packet))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q2: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
