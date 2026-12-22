;;;; http2/src/hpack.lisp — HPACK (RFC 7541): header fields compressed for
;;;; HTTP/2, by a static table (RFC 7541 Appendix A), a dynamic table each
;;;; side keeps in step (RFC 7541 §2.3.2, §4), integers with a prefix
;;;; (RFC 7541 §5.1), and string literals, Huffman coded or not (RFC 7541
;;;; §5.2, Appendix B).

(in-package #:cl-selvedge-http2)

(define-condition hpack-error (error)
  ((reason :initarg :reason :reader hpack-error-reason))
  (:report (lambda (condition stream)
             (format stream "HPACK: ~a (RFC 9113 §4.3: a connection error of type COMPRESSION_ERROR)"
                     (hpack-error-reason condition))))
  (:documentation "A header block that cannot be decoded (RFC 7541 §2.4, RFC 7541 §5, RFC 7541 §6)."))

(defun hpack-fail (control &rest arguments)
  (error 'hpack-error :reason (apply #'format nil control arguments)))

(defparameter +static-table+
  #((":authority" . "")
    (":method" . "GET")
    (":method" . "POST")
    (":path" . "/")
    (":path" . "/index.html")
    (":scheme" . "http")
    (":scheme" . "https")
    (":status" . "200")
    (":status" . "204")
    (":status" . "206")
    (":status" . "304")
    (":status" . "400")
    (":status" . "404")
    (":status" . "500")
    ("accept-charset" . "")
    ("accept-encoding" . "gzip, deflate")
    ("accept-language" . "")
    ("accept-ranges" . "")
    ("accept" . "")
    ("access-control-allow-origin" . "")
    ("age" . "")
    ("allow" . "")
    ("authorization" . "")
    ("cache-control" . "")
    ("content-disposition" . "")
    ("content-encoding" . "")
    ("content-language" . "")
    ("content-length" . "")
    ("content-location" . "")
    ("content-range" . "")
    ("content-type" . "")
    ("cookie" . "")
    ("date" . "")
    ("etag" . "")
    ("expect" . "")
    ("expires" . "")
    ("from" . "")
    ("host" . "")
    ("if-match" . "")
    ("if-modified-since" . "")
    ("if-none-match" . "")
    ("if-range" . "")
    ("if-unmodified-since" . "")
    ("last-modified" . "")
    ("link" . "")
    ("location" . "")
    ("max-forwards" . "")
    ("proxy-authenticate" . "")
    ("proxy-authorization" . "")
    ("range" . "")
    ("referer" . "")
    ("refresh" . "")
    ("retry-after" . "")
    ("server" . "")
    ("set-cookie" . "")
    ("strict-transport-security" . "")
    ("transfer-encoding" . "")
    ("user-agent" . "")
    ("vary" . "")
    ("via" . "")
    ("www-authenticate" . ""))
  "RFC 7541 Appendix A: the static table, its entries in order, index 1 the
first, each (NAME . VALUE).")

(defparameter +huffman-codes+
  #((#x1ff8 . 13) (#x7fffd8 . 23) (#xfffffe2 . 28) (#xfffffe3 . 28)
    (#xfffffe4 . 28) (#xfffffe5 . 28) (#xfffffe6 . 28) (#xfffffe7 . 28)
    (#xfffffe8 . 28) (#xffffea . 24) (#x3ffffffc . 30) (#xfffffe9 . 28)
    (#xfffffea . 28) (#x3ffffffd . 30) (#xfffffeb . 28) (#xfffffec . 28)
    (#xfffffed . 28) (#xfffffee . 28) (#xfffffef . 28) (#xffffff0 . 28)
    (#xffffff1 . 28) (#xffffff2 . 28) (#x3ffffffe . 30) (#xffffff3 . 28)
    (#xffffff4 . 28) (#xffffff5 . 28) (#xffffff6 . 28) (#xffffff7 . 28)
    (#xffffff8 . 28) (#xffffff9 . 28) (#xffffffa . 28) (#xffffffb . 28)
    (#x14 . 6) (#x3f8 . 10) (#x3f9 . 10) (#xffa . 12)
    (#x1ff9 . 13) (#x15 . 6) (#xf8 . 8) (#x7fa . 11)
    (#x3fa . 10) (#x3fb . 10) (#xf9 . 8) (#x7fb . 11)
    (#xfa . 8) (#x16 . 6) (#x17 . 6) (#x18 . 6)
    (#x0 . 5) (#x1 . 5) (#x2 . 5) (#x19 . 6)
    (#x1a . 6) (#x1b . 6) (#x1c . 6) (#x1d . 6)
    (#x1e . 6) (#x1f . 6) (#x5c . 7) (#xfb . 8)
    (#x7ffc . 15) (#x20 . 6) (#xffb . 12) (#x3fc . 10)
    (#x1ffa . 13) (#x21 . 6) (#x5d . 7) (#x5e . 7)
    (#x5f . 7) (#x60 . 7) (#x61 . 7) (#x62 . 7)
    (#x63 . 7) (#x64 . 7) (#x65 . 7) (#x66 . 7)
    (#x67 . 7) (#x68 . 7) (#x69 . 7) (#x6a . 7)
    (#x6b . 7) (#x6c . 7) (#x6d . 7) (#x6e . 7)
    (#x6f . 7) (#x70 . 7) (#x71 . 7) (#x72 . 7)
    (#xfc . 8) (#x73 . 7) (#xfd . 8) (#x1ffb . 13)
    (#x7fff0 . 19) (#x1ffc . 13) (#x3ffc . 14) (#x22 . 6)
    (#x7ffd . 15) (#x3 . 5) (#x23 . 6) (#x4 . 5)
    (#x24 . 6) (#x5 . 5) (#x25 . 6) (#x26 . 6)
    (#x27 . 6) (#x6 . 5) (#x74 . 7) (#x75 . 7)
    (#x28 . 6) (#x29 . 6) (#x2a . 6) (#x7 . 5)
    (#x2b . 6) (#x76 . 7) (#x2c . 6) (#x8 . 5)
    (#x9 . 5) (#x2d . 6) (#x77 . 7) (#x78 . 7)
    (#x79 . 7) (#x7a . 7) (#x7b . 7) (#x7ffe . 15)
    (#x7fc . 11) (#x3ffd . 14) (#x1ffd . 13) (#xffffffc . 28)
    (#xfffe6 . 20) (#x3fffd2 . 22) (#xfffe7 . 20) (#xfffe8 . 20)
    (#x3fffd3 . 22) (#x3fffd4 . 22) (#x3fffd5 . 22) (#x7fffd9 . 23)
    (#x3fffd6 . 22) (#x7fffda . 23) (#x7fffdb . 23) (#x7fffdc . 23)
    (#x7fffdd . 23) (#x7fffde . 23) (#xffffeb . 24) (#x7fffdf . 23)
    (#xffffec . 24) (#xffffed . 24) (#x3fffd7 . 22) (#x7fffe0 . 23)
    (#xffffee . 24) (#x7fffe1 . 23) (#x7fffe2 . 23) (#x7fffe3 . 23)
    (#x7fffe4 . 23) (#x1fffdc . 21) (#x3fffd8 . 22) (#x7fffe5 . 23)
    (#x3fffd9 . 22) (#x7fffe6 . 23) (#x7fffe7 . 23) (#xffffef . 24)
    (#x3fffda . 22) (#x1fffdd . 21) (#xfffe9 . 20) (#x3fffdb . 22)
    (#x3fffdc . 22) (#x7fffe8 . 23) (#x7fffe9 . 23) (#x1fffde . 21)
    (#x7fffea . 23) (#x3fffdd . 22) (#x3fffde . 22) (#xfffff0 . 24)
    (#x1fffdf . 21) (#x3fffdf . 22) (#x7fffeb . 23) (#x7fffec . 23)
    (#x1fffe0 . 21) (#x1fffe1 . 21) (#x3fffe0 . 22) (#x1fffe2 . 21)
    (#x7fffed . 23) (#x3fffe1 . 22) (#x7fffee . 23) (#x7fffef . 23)
    (#xfffea . 20) (#x3fffe2 . 22) (#x3fffe3 . 22) (#x3fffe4 . 22)
    (#x7ffff0 . 23) (#x3fffe5 . 22) (#x3fffe6 . 22) (#x7ffff1 . 23)
    (#x3ffffe0 . 26) (#x3ffffe1 . 26) (#xfffeb . 20) (#x7fff1 . 19)
    (#x3fffe7 . 22) (#x7ffff2 . 23) (#x3fffe8 . 22) (#x1ffffec . 25)
    (#x3ffffe2 . 26) (#x3ffffe3 . 26) (#x3ffffe4 . 26) (#x7ffffde . 27)
    (#x7ffffdf . 27) (#x3ffffe5 . 26) (#xfffff1 . 24) (#x1ffffed . 25)
    (#x7fff2 . 19) (#x1fffe3 . 21) (#x3ffffe6 . 26) (#x7ffffe0 . 27)
    (#x7ffffe1 . 27) (#x3ffffe7 . 26) (#x7ffffe2 . 27) (#xfffff2 . 24)
    (#x1fffe4 . 21) (#x1fffe5 . 21) (#x3ffffe8 . 26) (#x3ffffe9 . 26)
    (#xffffffd . 28) (#x7ffffe3 . 27) (#x7ffffe4 . 27) (#x7ffffe5 . 27)
    (#xfffec . 20) (#xfffff3 . 24) (#xfffed . 20) (#x1fffe6 . 21)
    (#x3fffe9 . 22) (#x1fffe7 . 21) (#x1fffe8 . 21) (#x7ffff3 . 23)
    (#x3fffea . 22) (#x3fffeb . 22) (#x1ffffee . 25) (#x1ffffef . 25)
    (#xfffff4 . 24) (#xfffff5 . 24) (#x3ffffea . 26) (#x7ffff4 . 23)
    (#x3ffffeb . 26) (#x7ffffe6 . 27) (#x3ffffec . 26) (#x3ffffed . 26)
    (#x7ffffe7 . 27) (#x7ffffe8 . 27) (#x7ffffe9 . 27) (#x7ffffea . 27)
    (#x7ffffeb . 27) (#xffffffe . 28) (#x7ffffec . 27) (#x7ffffed . 27)
    (#x7ffffee . 27) (#x7ffffef . 27) (#x7fffff0 . 27) (#x3ffffee . 26)
    (#x3fffffff . 30))
  "RFC 7541 Appendix B: each symbol's code (its value, aligned to the least
significant bit) and its length in bits, by symbol, 0 to 255 then EOS (256).")

(defun encode-hpack-integer (value prefix &optional (flags 0))
  "RFC 7541 §5.1: VALUE in an N-bit PREFIX of a first octet whose higher
bits are FLAGS; past the prefix, seven bits an octet, least significant
first, the top bit saying more follow."
  (let ((limit (1- (ash 1 prefix))))
    (if (< value limit)
        (octets (logior flags value))
        (let ((rest (- value limit))
              (more '()))
          (loop while (>= rest 128)
                do (push (logior 128 (logand rest 127)) more)
                   (setf rest (ash rest -7)))
          (push rest more)
          (octets (logior flags limit) (nreverse more))))))

(defun decode-hpack-integer (octets start prefix)
  "RFC 7541 §5.1: the integer in an N-bit PREFIX of OCTETS at START, and
where it ends. One that runs past the octets, or past 2^62 (an
implementation's limit, RFC 7541 §5.1), is an HPACK-ERROR."
  (when (>= start (length octets))
    (hpack-fail "an integer begins past the end of the block"))
  (let* ((limit (1- (ash 1 prefix)))
         (value (logand (aref octets start) limit)))
    (if (< value limit)
        (values value (1+ start))
        (loop for at from (1+ start)
              for shift from 0 by 7
              do (when (>= at (length octets))
                   (hpack-fail "an integer runs past the end of the block"))
                 (when (> shift 56)
                   (hpack-fail "an integer longer than this decoder takes"))
                 (let ((octet (aref octets at)))
                   (incf value (ash (logand octet 127) shift))
                   (unless (logtest octet 128)
                     (return (values value (1+ at)))))))))

(defun huffman-length (octets)
  "How many octets OCTETS take Huffman coded (RFC 7541 Appendix B), the
last padded."
  (ceiling (loop for octet across octets sum (cdr (aref +huffman-codes+ octet))) 8))

(defun huffman-encode (octets)
  "OCTETS Huffman coded (RFC 7541 Appendix B), each symbol's code most
significant bit first, the last octet padded with the most significant
bits of EOS's code, which are ones (RFC 7541 §5.2)."
  (let ((out (selvedge-quic::make-octets (huffman-length octets)))
        (buffer 0)
        (bits 0)
        (at 0))
    (loop for octet across octets
          do (destructuring-bind (code . length) (aref +huffman-codes+ octet)
               (setf buffer (logior (ash buffer length) code))
               (incf bits length)
               (loop while (>= bits 8)
                     do (decf bits 8)
                        (setf (aref out at) (ldb (byte 8 bits) buffer))
                        (incf at)
                        (setf buffer (ldb (byte bits 0) buffer)))))
    (when (plusp bits)
      (setf (aref out at) (logior (ash buffer (- 8 bits)) (1- (ash 1 (- 8 bits))))))
    out))

(defun huffman-tree ()
  "The Huffman code as a binary tree for decoding: a node is a vector of
its two branches, bit 0 then bit 1; a leaf is its symbol (256 for EOS)."
  (let ((root (vector nil nil)))
    (loop for symbol from 0
          for (code . length) across +huffman-codes+
          do (let ((node root))
               (loop for i from (1- length) downto 1
                     for bit = (ldb (byte 1 i) code)
                     do (setf node (or (aref node bit) (setf (aref node bit) (vector nil nil)))))
               (setf (aref node (ldb (byte 1 0) code)) symbol)))
    root))

(defun huffman-decode (octets &key (start 0) (end (length octets)))
  "The octets OCTETS from START to END spell, Huffman coded (RFC 7541
Appendix B). RFC 7541 §5.2: padding longer than seven bits, padding that
is not the most significant bits of EOS's code, or EOS itself, is an
HPACK-ERROR."
  (let ((root (load-time-value (huffman-tree) t))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (let ((node root)
          (pending 0)
          (ones t))
      (loop for at from start below end
            for octet = (aref octets at)
            do (loop for i from 7 downto 0
                     for bit = (ldb (byte 1 i) octet)
                     do (let ((next (aref node bit)))
                          (incf pending)
                          (setf ones (and ones (= bit 1)))
                          (cond ((not (integerp next)) (setf node next))
                                ((= next 256) (hpack-fail "EOS in a Huffman-coded string"))
                                (t (vector-push-extend next out)
                                   (setf node root pending 0 ones t))))))
      (when (> pending 7)
        (hpack-fail "Huffman padding of ~d bits, longer than seven" pending))
      (unless ones
        (hpack-fail "Huffman padding that is not EOS's leading ones"))
      (coerce out 'octets))))

(defun string-octets (string)
  "STRING's octets, a character to an octet: a field's name and value are
octets (RFC 9110 §5.5), kept here as the string of ISO-8859-1 characters
they are."
  (map 'octets (lambda (c)
                 (let ((code (char-code c)))
                   (if (< code 256) code (error "~s has a character no octet can be." string))))
       string))

(defun octets-string (octets)
  (map 'string #'code-char octets))

(defun encode-string-literal (string &key (huffman :shorter))
  "RFC 7541 §5.2: STRING as a string literal, its length in a 7-bit prefix
under the H bit, Huffman coded when HUFFMAN is true, or when :SHORTER and
that is shorter."
  (let* ((raw (string-octets string))
         (coded (case huffman
                  ((nil) nil)
                  (:shorter (< (huffman-length raw) (length raw)))
                  (t t)))
         (body (if coded (huffman-encode raw) raw)))
    (octets (encode-hpack-integer (length body) 7 (if coded #x80 0)) body)))

(defun decode-string-literal (octets start)
  "RFC 7541 §5.2: the string literal in OCTETS at START, and where it ends;
one running past the block is an HPACK-ERROR."
  (when (>= start (length octets))
    (hpack-fail "a string literal begins past the end of the block"))
  (let ((coded (logtest (aref octets start) #x80)))
    (multiple-value-bind (length body) (decode-hpack-integer octets start 7)
      (let ((end (+ body length)))
        (when (> end (length octets))
          (hpack-fail "a string literal of ~d octets runs past the end of the block" length))
        (values (octets-string (if coded
                                   (huffman-decode octets :start body :end end)
                                   (subseq octets body end)))
                end)))))

(defstruct (hpack-context (:constructor make-hpack-context (&key (max-size 4096) (limit max-size))))
  "One side's dynamic table (RFC 7541 §2.3.2): its entries newest first,
each (NAME . VALUE); its size (RFC 7541 §4.1); its maximum size (RFC 7541
§4.2); and the limit a decoder holds a size update to, the
SETTINGS_HEADER_TABLE_SIZE it announced (RFC 9113 §6.5.2). An encoder whose
maximum changed owes a size update at its next block's start
(PENDING-UPDATE)."
  (entries '())
  (size 0)
  (max-size 4096)
  (limit 4096)
  (pending-update nil))

(defun field-size (name value)
  "RFC 7541 §4.1: an entry's size, its name's and value's octets and 32."
  (+ 32 (length name) (length value)))

(defun evict (context limit)
  "RFC 7541 §4.4: the oldest entries evicted until the table's size is at
most LIMIT."
  (loop while (and (hpack-context-entries context) (> (hpack-context-size context) limit))
        do (destructuring-bind (name . value) (car (last (hpack-context-entries context)))
             (decf (hpack-context-size context) (field-size name value))
             (setf (hpack-context-entries context) (butlast (hpack-context-entries context))))))

(defun add-entry (context name value)
  "RFC 7541 §4.4: NAME and VALUE added at the table's front, the oldest
evicted first to make room; an entry larger than the maximum empties the
table and is not added."
  (let ((size (field-size name value))
        (max (hpack-context-max-size context)))
    (evict context (max 0 (- max size)))
    (when (<= size max)
      (push (cons name value) (hpack-context-entries context))
      (incf (hpack-context-size context) size))))

(defun table-entry (context index)
  "RFC 7541 §2.3.3: the entry at INDEX, the static table's first (1 to 61),
then the dynamic table's, newest first. Index 0, or one past both, is an
HPACK-ERROR (RFC 7541 §6.1)."
  (let ((static (length +static-table+)))
    (cond ((zerop index) (hpack-fail "index 0"))
          ((<= index static) (aref +static-table+ (1- index)))
          ((nth (- index static 1) (hpack-context-entries context)))
          (t (hpack-fail "index ~d, past the static and dynamic tables" index)))))

(defun set-max-size (context size)
  "RFC 7541 §4.2, RFC 7541 §6.3: the table's maximum size changed to SIZE,
evicting what no longer fits. A size above the decoder's limit is an
HPACK-ERROR."
  (when (> size (hpack-context-limit context))
    (hpack-fail "a table size update to ~d, above the ~d allowed" size (hpack-context-limit context)))
  (setf (hpack-context-max-size context) size)
  (evict context size))

(defun hpack-decode (context octets)
  "RFC 7541 §3, RFC 7541 §6: the header fields the block OCTETS encodes, in
order, each (NAME . VALUE), CONTEXT's dynamic table changed as it says;
and as a second value the fields sent never indexed (RFC 7541 §6.2.3), for
an intermediary to keep so. Anything malformed is an HPACK-ERROR."
  (let ((fields '())
        (never '())
        (at 0))
    (flet ((literal (prefix)
             ;; RFC 7541 §6.2: a name by index, or a literal one when the
             ;; index is 0; then the value
             (multiple-value-bind (index next) (decode-hpack-integer octets at prefix)
               (multiple-value-bind (name next)
                   (if (zerop index)
                       (decode-string-literal octets next)
                       (values (car (table-entry context index)) next))
                 (multiple-value-bind (value next) (decode-string-literal octets next)
                   (setf at next)
                   (cons name value))))))
      (loop while (< at (length octets))
            do (let ((octet (aref octets at)))
                 (cond ((logtest octet #x80)
                        ;; RFC 7541 §6.1: an indexed field
                        (multiple-value-bind (index next) (decode-hpack-integer octets at 7)
                          (let ((entry (table-entry context index)))
                            (push (cons (car entry) (cdr entry)) fields)
                            (setf at next))))
                       ((logtest octet #x40)
                        ;; RFC 7541 §6.2.1: a literal, added to the table
                        (let ((field (literal 6)))
                          (add-entry context (car field) (cdr field))
                          (push field fields)))
                       ((logtest octet #x20)
                        ;; RFC 7541 §6.3, RFC 7541 §4.2: a size update, only
                        ;; before the block's first field
                        (when fields
                          (hpack-fail "a table size update after a header field"))
                        (multiple-value-bind (size next) (decode-hpack-integer octets at 5)
                          (set-max-size context size)
                          (setf at next)))
                       (t
                        ;; RFC 7541 §6.2.2 (0000), RFC 7541 §6.2.3 (0001): a
                        ;; literal not added to the table
                        (let ((field (literal 4)))
                          (when (logtest octet #x10) (push field never))
                          (push field fields)))))))
    (values (nreverse fields) (nreverse never))))

(defun find-entry (context name value)
  "The lowest index whose entry is NAME and VALUE, and the lowest whose
entry has NAME (RFC 7541 §2.3.3: the static table's, then the dynamic
table's), each NIL when there is none."
  (let ((full nil) (named nil))
    (flet ((look (index entry)
             (when (string= (car entry) name)
               (unless named (setf named index))
               (when (and (not full) (string= (cdr entry) value)) (setf full index)))))
      (loop for index from 1 for entry across +static-table+ do (look index entry))
      (loop for index from (1+ (length +static-table+)) for entry in (hpack-context-entries context)
            until full do (look index entry)))
    (values full named)))

(defun hpack-encode (context fields &key (huffman :shorter))
  "RFC 7541 §6: FIELDS encoded as a header block, CONTEXT's dynamic table
changed as the decoder's will be. A field is (NAME . VALUE), added to the
table (RFC 7541 §6.2.1), or (NAME VALUE HOW), HOW :WITHOUT-INDEXING (RFC
7541 §6.2.2) or :NEVER-INDEXED (RFC 7541 §6.2.3, a value an intermediary
must not index either). A field in a table already is sent as its index
(RFC 7541 §6.1), unless never indexed; otherwise its name is by index when
a table has it. HUFFMAN as ENCODE-STRING-LITERAL's. A size update owed
goes first (RFC 7541 §4.2)."
  (let ((parts '()))
    (when (hpack-context-pending-update context)
      (push (encode-hpack-integer (hpack-context-max-size context) 5 #x20) parts)
      (setf (hpack-context-pending-update context) nil))
    (dolist (field fields)
      (destructuring-bind (name value how)
          (if (consp (cdr field)) field (list (car field) (cdr field) :incremental))
        (multiple-value-bind (full named) (find-entry context name value)
          (if (and full (not (eq how :never-indexed)))
              (push (encode-hpack-integer full 7 #x80) parts)
              (let ((flags (ecase how (:incremental #x40) (:without-indexing 0) (:never-indexed #x10))))
                (push (encode-hpack-integer (or named 0) (if (eq how :incremental) 6 4) flags) parts)
                (unless named (push (encode-string-literal name :huffman huffman) parts))
                (push (encode-string-literal value :huffman huffman) parts)
                (when (eq how :incremental) (add-entry context name value)))))))
    (apply #'octets (nreverse parts))))

(defun change-max-size (context size)
  "An encoder's table to be at most SIZE (no more than the peer's
SETTINGS_HEADER_TABLE_SIZE, RFC 9113 §6.5.2): evicting what no longer
fits, and owing the decoder a size update at the next block's start (RFC
7541 §4.2)."
  (setf (hpack-context-max-size context) size
        (hpack-context-pending-update context) t)
  (evict context size))
