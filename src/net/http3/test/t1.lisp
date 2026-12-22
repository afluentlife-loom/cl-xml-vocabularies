;;;; http3/test/t1.lisp — T1: QPACK against RFC 9204's own text, read from
;;;; its semantic form (quic/specs/semantic/rfc9204.xml): the static table
;;;; the source holds against Appendix A, the error codes against RFC 9204
;;;; §8.3's registration, and Appendix B's examples as the series they are,
;;;; one encoder and one decoder: each block's octets, the fields each field
;;;; section carries, the decoder's instructions, and the encoder's table
;;;; after each (entries, references, the Known Received Count and size);
;;;; then the refusals RFC 9204 §2.2.3, RFC 9204 §4.5.1.1 and RFC 9204 §2.1.2
;;;; ask for.

(in-package #:cl-selvedge-http3-test)

(defun qpack-spec (expression)
  "EXPRESSION, an XPath, over RFC 9204's semantic form: its values, a list."
  (let ((value (xpath expression (semantic 9204))))
    (if (listp value) value (list value))))

(defun check-tables ()
  (check "RFC 9204 Appendix A: the static table the source holds is the RFC's, all 99 entries"
         (qpack-spec "for $r in //section[@number = 'appendix.a']/table/row
                      return concat($r/cell[1], ' ', $r/cell[2], ' ', $r/cell[3])")
         (loop for index from 0 for (name . value) across +qpack-static-table+
               collect (format nil "~d ~a ~a" index name value)))
  (check "RFC 9204 §8.3: QPACK's error codes are the registration's"
         (qpack-spec "for $r in //section[@number = '8.3']/table/row return concat($r/cell[1], ' ', $r/cell[2])")
         (loop for (name . code) in +qpack-errors+ collect (format nil "~a 0x~4,'0x" name code))))

(defun example-blocks (number)
  "Appendix B example NUMBER's figure as its blocks, in order, each a plist:
:STREAM (\"Encoder\", \"Decoder\" or a stream's number), :OCTETS (the Data
column), :LINES (the Interpretation column), and the encoder's table drawn
after it: :ROWS, each (ABS REF NAME VALUE), :KNOWN (the Known Received
Count, the absolute index the acknowledged line stands above) and :SIZE."
  (let ((blocks '())
        (block nil))
    (flet ((finish ()
             (when block
               (let* ((rows (reverse (getf block :rows)))
                      (above (getf block :above)))
                 (setf (getf block :rows) rows
                       (getf block :lines) (reverse (getf block :lines))
                       (getf block :known) (cond ((< above (length rows)) (first (nth above rows)))
                                                 (rows (1+ (first (car (last rows)))))
                                                 (t 0)))
                 (remf block :above)
                 (push block blocks)))))
      (dolist (line (uiop:split-string (first (qpack-spec (format nil "string(//section[@number = 'appendix.b.~d']/figure)" number)))
                                       :separator '(#\Newline)))
        (cl-ppcre:register-groups-bind (stream) ("^Stream: (\\S+)" line)
          (finish)
          (setf block (list :stream stream :octets (octets) :lines '() :rows '() :above 0 :size nil)))
        (when block
          (or (cl-ppcre:register-groups-bind (hex text) ("^([0-9a-f]{2}[0-9a-f ]*?)\\s*\\|(.*)$" line)
                (setf (getf block :octets) (octets (getf block :octets) (hex-octets (remove #\Space hex))))
                (push (string-trim " " text) (getf block :lines)))
              (cl-ppcre:register-groups-bind (text) ("^\\s+\\|(.*)$" line)
                (push (string-trim " " text) (getf block :lines)))
              (cl-ppcre:register-groups-bind ((#'parse-integer abs ref) name value)
                  ("^\\s+(\\d+)\\s+(\\d+)\\s+(\\S+)\\s+(\\S+)\\s*$" line)
                (push (list abs ref name value) (getf block :rows)))
              (when (search "^-- acknowledged --^" line)
                (setf (getf block :above) (length (getf block :rows))))
              (cl-ppcre:register-groups-bind ((#'parse-integer size)) ("Size=(\\d+)" line)
                (setf (getf block :size) size)))))
      (finish)
      (nreverse blocks))))

(defun encoder-drawn (encoder)
  "ENCODER's table as Appendix B draws it: (ROWS KNOWN SIZE), each row (ABS
REF NAME VALUE)."
  (let ((table (qpack-encoder-table encoder)))
    (list (loop for absolute from (table-dropped table) below (insert-count table)
                for (name . value) = (dynamic-entry table absolute)
                collect (list absolute (entry-references encoder absolute) name value))
          (qpack-encoder-known-received encoder)
          (table-size table))))

(defun line-fields (lines)
  "The fields LINES name, each \"(NAME=VALUE)\", in order."
  (loop for line in lines
        for field = (cl-ppcre:register-groups-bind (name value) ("^\\((.+?)=(.*)\\)$" line) (cons name value))
        when field collect field))

(defun encoder-block (encoder lines)
  "Carry out on ENCODER the encoder instructions LINES describe: a capacity
set, an insert of the field the line after names, a duplicate by relative
index. The octets written."
  (let ((out (octets)))
    (loop for tail on lines
          for line = (first tail)
          do (cl-ppcre:register-groups-bind ((#'parse-integer capacity)) ("Set Dynamic Table Capacity=(\\d+)" line)
               (setf out (octets out (encoder-set-capacity encoder capacity))))
             (when (cl-ppcre:scan "^Insert With" line)
               ;; the field is the first (NAME=VALUE) after the instruction's name
               (destructuring-bind (name . value)
                   (first (line-fields (rest tail)))
                 (setf out (octets out (encoder-insert encoder name value)))))
             (cl-ppcre:register-groups-bind ((#'parse-integer relative)) ("Duplicate \\(Relative Index = (\\d+)\\)" line)
               (setf out (octets out (encoder-duplicate encoder (- (insert-count (qpack-encoder-table encoder)) relative 1))))))
    out))

(defun check-examples ()
  "RFC 9204 Appendix B.1-B.5 as one series: an encoder (no Huffman coding,
which the examples do not use) and a decoder, each with a maximum capacity
of 220, the capacity the examples set, and blocked streams allowed. The
encoder does what each block's Interpretation says; its octets and its
table after each block are the figure's. The decoder takes the same
octets: a field section's fields are the ones the figure names, and its
decoder stream is the Decoder block's octets. Where the example's text
says the encoder stream's packet is delayed (B.4), the decoder has it only
after the example's last block."
  (let ((encoder (make-qpack-encoder :max-capacity 220 :max-blocked 100 :huffman nil))
        (decoder (make-qpack-decoder :max-capacity 220 :max-blocked 100))
        (held (octets))
        (last-rows '())
        (last-size 0))
    (loop for number from 1 to 5
          for delayed = (cl-ppcre:scan "encoder stream data is delayed"
                                       (first (qpack-spec (format nil "string-join(//section[@number = 'appendix.b.~d']/p, ' ')" number))))
          do (when (plusp (length held))
               (decoder-receive-encoder-stream decoder held)
               (setf held (octets)))
             (dolist (block (example-blocks number))
               (destructuring-bind (&key stream octets lines rows known size) block
                 (let ((drawn (list rows known size))
                       (title (format nil "RFC 9204 Appendix B.~d, ~a ~a" number
                                      (if (digit-char-p (char stream 0)) "stream" "the stream") stream)))
                   (setf last-rows rows last-size size)
                   (cond
                     ((string= stream "Encoder")
                      (check (format nil "~a: the instructions written (~a), and the encoder's table after" title (octets-hex octets))
                             (list octets drawn)
                             (list (encoder-block encoder lines) (encoder-drawn encoder)))
                      (if delayed
                          (setf held (octets held octets))
                          (decoder-receive-encoder-stream decoder octets)))
                     ((string= stream "Decoder")
                      (dolist (line lines)
                        (cl-ppcre:register-groups-bind ((#'parse-integer id)) ("Stream Cancellation \\(Stream=(\\d+)\\)" line)
                          (decoder-cancel-stream decoder id)))
                      (let ((sent (decoder-instructions decoder)))
                        (encoder-receive-decoder-stream encoder octets)
                        (check (format nil "~a: the decoder's instructions (~a), and the encoder's table once it has them" title (octets-hex octets))
                               (list octets drawn)
                               (list sent (encoder-drawn encoder)))))
                     (t
                      (let* ((id (parse-integer stream))
                             (fields (line-fields lines))
                             (base (some (lambda (line) (cl-ppcre:register-groups-bind ((#'parse-integer base)) ("Base = (\\d+)" line) base))
                                         lines)))
                        (check (format nil "~a: the field section written (~a), the encoder's table after, and the decoder's fields ~:[~;(it waits for the delayed inserts)~]"
                                       title (octets-hex octets) delayed)
                               (list octets drawn (if delayed :blocked fields))
                               (list (encode-field-section encoder id fields :base base)
                                     (encoder-drawn encoder)
                                     (decode-field-section decoder id octets))))))))))
    (when (plusp (length held))
      (decoder-receive-encoder-stream decoder held))
    (let ((table (qpack-decoder-table decoder)))
      (check "RFC 9204 Appendix B.5: the decoder's table at the end is the encoder's last drawn, entries and size"
             (list (mapcar (lambda (row) (list (first row) (third row) (fourth row))) last-rows) last-size)
             (list (loop for absolute from (table-dropped table) below (insert-count table)
                         for (name . value) = (dynamic-entry table absolute)
                         collect (list absolute name value))
                   (table-size table))))))

(defun qpack-refusal (thunk)
  "The code of the QPACK-ERROR THUNK signals, or :NONE."
  (handler-case (progn (funcall thunk) :none)
    (qpack-error (e) (qpack-error-code e))))

(defun primed-decoder (&key (max-blocked 0))
  "A decoder of maximum capacity 220 with two entries, abs 0 and 1, from
Appendix B.2's encoder stream, and the octets it took."
  (let ((decoder (make-qpack-decoder :max-capacity 220 :max-blocked max-blocked))
        (stream (getf (first (example-blocks 2)) :octets)))
    (decoder-receive-encoder-stream decoder stream)
    (values decoder stream)))

(defun check-refusals ()
  (let ((failed "QPACK_DECOMPRESSION_FAILED")
        (encoder-error "QPACK_ENCODER_STREAM_ERROR")
        (decoder-error "QPACK_DECODER_STREAM_ERROR"))
    (check "RFC 9204 §3.1: a static index past the table's 99 entries, in a field section and on the encoder stream, refused; index 98 taken"
           (list failed encoder-error '(("x-frame-options" . "sameorigin")))
           (list (qpack-refusal (lambda () (decode-field-section (make-qpack-decoder) 0 (octets 0 0 (h2:encode-hpack-integer 99 6 #xc0)))))
                 (qpack-refusal (lambda () (decoder-receive-encoder-stream (make-qpack-decoder :max-capacity 220)
                                                                           (octets #x3f #xbd 1 (h2:encode-hpack-integer 99 6 #xc0) 1 #x61))))
                 (decode-field-section (make-qpack-decoder) 0 (octets 0 0 (h2:encode-hpack-integer 98 6 #xc0)))))
    (check "RFC 9204 §4.5.1.1: an encoded Required Insert Count past 2 * MaxEntries (12 at 220), or any but 0 at a maximum of 0, refused"
           (list failed failed)
           (list (qpack-refusal (lambda () (decode-field-section (primed-decoder) 0 (octets 13 0 #x80))))
                 (qpack-refusal (lambda () (decode-field-section (make-qpack-decoder) 0 (octets 1 0 #x80))))))
    (check "RFC 9204 §2.2.3: a reference at the Required Insert Count (post-base 1 under a count of 1), or to an evicted entry, refused; one larger than the section needs (2, for entry 0 alone) refused as well"
           (list failed failed failed '((":authority" . "www.example.com")))
           (list (qpack-refusal (lambda () (decode-field-section (primed-decoder) 0 (octets 2 0 #x11))))
                 (qpack-refusal (lambda ()
                                  (let ((decoder (primed-decoder)))
                                    ;; capacity 60 keeps only entry 1 (49 octets); entry 0 is gone
                                    (decoder-receive-encoder-stream decoder (h2:encode-hpack-integer 60 5 #x20))
                                    (decode-field-section decoder 0 (octets 3 #x81 #x10)))))
                 (qpack-refusal (lambda () (decode-field-section (primed-decoder) 0 (octets 3 #x81 #x10))))
                 (decode-field-section (primed-decoder) 0 (octets 2 #x80 #x10))))
    (check "RFC 9204 §2.1.2, RFC 9204 §2.2.1: with SETTINGS_QPACK_BLOCKED_STREAMS 1, a second stream that would block refused; the first waits, then decodes when its insert arrives"
           (list :blocked failed '((4 (":authority" . "www.example.com"))))
           (let ((decoder (make-qpack-decoder :max-capacity 220 :max-blocked 1))
                 (stream (getf (first (example-blocks 2)) :octets)))
             (list (decode-field-section decoder 4 (octets 2 #x80 #x10))
                   (qpack-refusal (lambda () (decode-field-section decoder 8 (octets 2 #x80 #x10))))
                   ;; the capacity and the first insert, and the second's first octet: one entry
                   (decoder-receive-encoder-stream decoder (subseq stream 0 21)))))
    (check "RFC 9204 §4.3.1, RFC 9204 §3.2.2: a capacity over the maximum, and an insert larger than the capacity, refused on the encoder stream; a duplicate of an entry not there too"
           (list encoder-error encoder-error encoder-error)
           (list (qpack-refusal (lambda () (decoder-receive-encoder-stream (make-qpack-decoder :max-capacity 100)
                                                                           (h2:encode-hpack-integer 101 5 #x20))))
                 (qpack-refusal (lambda () (decoder-receive-encoder-stream
                                            (make-qpack-decoder :max-capacity 100)
                                            (octets (h2:encode-hpack-integer 30 5 #x20)
                                                    (encode-qpack-string "a" 5 :flags #x40 :huffman nil)
                                                    (encode-qpack-string "b" 7 :huffman nil)))))
                 (qpack-refusal (lambda () (decoder-receive-encoder-stream (primed-decoder) (octets 2))))))
    (check "RFC 9204 §4.4.1, RFC 9204 §4.4.3: a Section Acknowledgment with nothing outstanding, an Insert Count Increment of 0, and one past the inserts, refused on the decoder stream"
           (list decoder-error decoder-error decoder-error)
           (flet ((encoder-with (n)
                    (let ((encoder (make-qpack-encoder :max-capacity 220)))
                      (encoder-set-capacity encoder 220)
                      (dotimes (i n encoder) (encoder-insert encoder "a" (princ-to-string i))))))
             (list (qpack-refusal (lambda () (encoder-receive-decoder-stream (encoder-with 1) (octets #x84))))
                   (qpack-refusal (lambda () (encoder-receive-decoder-stream (encoder-with 1) (octets 0))))
                   (qpack-refusal (lambda () (encoder-receive-decoder-stream (encoder-with 1) (octets 2)))))))
    (check "RFC 9204 §2.1.1: an insert that would evict an entry still referred to, or not acknowledged, refused by the encoder"
           (list encoder-error encoder-error)
           (flet ((full ()
                    ;; three entries of 66 octets fill a capacity of 200
                    (let ((encoder (make-qpack-encoder :max-capacity 200 :max-blocked 1)))
                      (encoder-set-capacity encoder 200)
                      (dotimes (i 3 encoder) (encoder-insert encoder (format nil "name~d" i) (make-string 29 :initial-element #\v))))))
             (list (qpack-refusal (lambda () (encoder-insert (full) "x" "y")))
                   (qpack-refusal (lambda () (let ((encoder (full)))
                                               (encoder-receive-decoder-stream encoder (octets 3))
                                               (encode-field-section encoder 0 (list (cons "name0" (make-string 29 :initial-element #\v))))
                                               (encoder-insert encoder "x" "y")))))))))

(defun check-streams-and-static ()
  (let ((stream (reduce (lambda (all number)
                          (reduce (lambda (all block)
                                    (if (string= (getf block :stream) "Encoder") (octets all (getf block :octets)) all))
                                  (example-blocks number) :initial-value all))
                        '(2 3 4 5) :initial-value (octets))))
    (check "RFC 9204 §4.2: Appendix B's encoder stream an octet at a time builds the table it builds whole"
           (let ((whole (make-qpack-decoder :max-capacity 220)))
             (decoder-receive-encoder-stream whole stream)
             (coerce (table-entries (qpack-decoder-table whole)) 'list))
           (let ((split (make-qpack-decoder :max-capacity 220)))
             (loop for octet across stream do (decoder-receive-encoder-stream split (octets octet)))
             (coerce (table-entries (qpack-decoder-table split)) 'list))))
  (let* ((fields '((":method" . "GET") (":scheme" . "https") (":authority" . "example.org")
                   (":path" . "/a/long/path/to/something") ("user-agent" . "curl/8.17.0")
                   ("x-custom" . "Value With Capitals") ("accept" . "*/*")))
         (encoder (make-qpack-encoder))
         (section (encode-field-section encoder 0 fields)))
    (check "RFC 9204 §3.2.3: at a peer's maximum capacity of 0 the encoder refers to the static table alone (Required Insert Count 0), Huffman coding what it shortens, and a decoder of capacity 0 reads the fields back"
           (list 0 0 t fields)
           (list (aref section 0) (insert-count (qpack-encoder-table encoder))
                 (< (length section) (reduce #'+ fields :key (lambda (f) (+ (length (car f)) (length (cdr f))))))
                 (decode-field-section (make-qpack-decoder) 0 section)))))

(defun check-insert-count-wrap ()
  ;; Appendix B never inserts past 2 * MaxEntries, so its prefixes read the
  ;; same wrapped or not; here a capacity of 64 (MaxEntries 2) wraps at 4.
  (let ((encoder (make-qpack-encoder :max-capacity 64))
        (decoder (make-qpack-decoder :max-capacity 64))
        (prefixes '()) (expected '()) (decoded '()) (wanted '()))
    (decoder-receive-encoder-stream decoder (encoder-set-capacity encoder 64))
    (loop for i from 0 below 10
          for field = (cons "k" (format nil "v~d" i))
          do (decoder-receive-encoder-stream decoder (encoder-insert encoder (car field) (cdr field)))
             ;; the Insert Count Increment, so that the field refers to it unblocked
             (encoder-receive-decoder-stream encoder (decoder-instructions decoder))
             (let ((section (encode-field-section encoder 0 (list field))))
               (push (aref section 0) prefixes)
               (push (1+ (mod (1+ i) 4)) expected)
               (push (decode-field-section decoder 0 section) decoded)
               (push (list field) wanted))
             (encoder-receive-decoder-stream encoder (decoder-instructions decoder)))
    (check "RFC 9204 §4.5.1.1: past 2 * MaxEntries inserts the Required Insert Count is sent wrapped and read back whole"
           (list (reverse expected) (reverse wanted))
           (list (reverse prefixes) (reverse decoded)))))

(defun run-t1 ()
  "T1: QPACK. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-tables #'check-examples #'check-refusals #'check-streams-and-static #'check-insert-count-wrap
                      ;; every RFC section http3/src cites leads to its text (Q1's check)
                      (lambda () (selvedge-quic-test::check-citations "cl-xml-vocabularies/net-http3"))))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&T1: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
