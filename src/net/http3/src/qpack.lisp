;;;; http3/src/qpack.lisp — QPACK, HTTP/3's field compression (RFC 9204):
;;;; RFC 9204 §3.1: the static table (its Appendix A);
;;;; RFC 9204 §3.2: the dynamic table, which an encoder fills through its
;;;; encoder stream (RFC 9204 §4.3) and a decoder acknowledges through its
;;;; decoder stream (RFC 9204 §4.4);
;;;; RFC 9204 §4.5: field sections that refer to either.
;;;;
;;;; Its integers and strings are HPACK's (RFC 9204 §4.1.1, RFC 9204 §4.1.2):
;;;; selvedge-http2's ENCODE-HPACK-INTEGER, DECODE-HPACK-INTEGER and Huffman
;;;; code, unchanged. A QPACK string's length prefix may be shorter than
;;;; HPACK's seven bits, its H bit the bit above it.
;;;;
;;;; An encoder here inserts only when told to; ENCODE-FIELD-SECTION refers
;;;; to what the table holds. With a peer's capacity of 0 it never refers to
;;;; the dynamic table at all (RFC 9204 §3.2.3).

(in-package #:cl-selvedge-http3)

(defparameter +qpack-errors+
  '(("QPACK_DECOMPRESSION_FAILED" . #x0200)
    ("QPACK_ENCODER_STREAM_ERROR" . #x0201)
    ("QPACK_DECODER_STREAM_ERROR" . #x0202))
  "RFC 9204 §6: QPACK's error codes, each a connection error of HTTP/3's (RFC 9204 §8.3).")

(define-condition qpack-error (error)
  ((code :initarg :code :reader qpack-error-code)
   (reason :initarg :reason :reader qpack-error-reason))
  (:report (lambda (condition stream)
             (format stream "QPACK: ~a (RFC 9204 §6: a connection error of type ~a)"
                     (qpack-error-reason condition) (qpack-error-code condition))))
  (:documentation "What RFC 9204 §6 makes a connection error: CODE names its type,
one of +QPACK-ERRORS+."))

(defun qpack-fail (code control &rest arguments)
  (error 'qpack-error :code code :reason (apply #'format nil control arguments)))

(define-condition qpack-incomplete (condition) ()
  (:documentation "An instruction that runs past the octets there are: on the encoder or
decoder stream, its rest still to come; in a field section, which its frame
holds whole, an error."))

(defparameter +qpack-static-table+
  #((":authority" . "")
    (":path" . "/")
    ("age" . "0")
    ("content-disposition" . "")
    ("content-length" . "0")
    ("cookie" . "")
    ("date" . "")
    ("etag" . "")
    ("if-modified-since" . "")
    ("if-none-match" . "")
    ("last-modified" . "")
    ("link" . "")
    ("location" . "")
    ("referer" . "")
    ("set-cookie" . "")
    (":method" . "CONNECT")
    (":method" . "DELETE")
    (":method" . "GET")
    (":method" . "HEAD")
    (":method" . "OPTIONS")
    (":method" . "POST")
    (":method" . "PUT")
    (":scheme" . "http")
    (":scheme" . "https")
    (":status" . "103")
    (":status" . "200")
    (":status" . "304")
    (":status" . "404")
    (":status" . "503")
    ("accept" . "*/*")
    ("accept" . "application/dns-message")
    ("accept-encoding" . "gzip, deflate, br")
    ("accept-ranges" . "bytes")
    ("access-control-allow-headers" . "cache-control")
    ("access-control-allow-headers" . "content-type")
    ("access-control-allow-origin" . "*")
    ("cache-control" . "max-age=0")
    ("cache-control" . "max-age=2592000")
    ("cache-control" . "max-age=604800")
    ("cache-control" . "no-cache")
    ("cache-control" . "no-store")
    ("cache-control" . "public, max-age=31536000")
    ("content-encoding" . "br")
    ("content-encoding" . "gzip")
    ("content-type" . "application/dns-message")
    ("content-type" . "application/javascript")
    ("content-type" . "application/json")
    ("content-type" . "application/x-www-form-urlencoded")
    ("content-type" . "image/gif")
    ("content-type" . "image/jpeg")
    ("content-type" . "image/png")
    ("content-type" . "text/css")
    ("content-type" . "text/html; charset=utf-8")
    ("content-type" . "text/plain")
    ("content-type" . "text/plain;charset=utf-8")
    ("range" . "bytes=0-")
    ("strict-transport-security" . "max-age=31536000")
    ("strict-transport-security" . "max-age=31536000; includesubdomains")
    ("strict-transport-security" . "max-age=31536000; includesubdomains; preload")
    ("vary" . "accept-encoding")
    ("vary" . "origin")
    ("x-content-type-options" . "nosniff")
    ("x-xss-protection" . "1; mode=block")
    (":status" . "100")
    (":status" . "204")
    (":status" . "206")
    (":status" . "302")
    (":status" . "400")
    (":status" . "403")
    (":status" . "421")
    (":status" . "425")
    (":status" . "500")
    ("accept-language" . "")
    ("access-control-allow-credentials" . "FALSE")
    ("access-control-allow-credentials" . "TRUE")
    ("access-control-allow-headers" . "*")
    ("access-control-allow-methods" . "get")
    ("access-control-allow-methods" . "get, post, options")
    ("access-control-allow-methods" . "options")
    ("access-control-expose-headers" . "content-length")
    ("access-control-request-headers" . "content-type")
    ("access-control-request-method" . "get")
    ("access-control-request-method" . "post")
    ("alt-svc" . "clear")
    ("authorization" . "")
    ("content-security-policy" . "script-src 'none'; object-src 'none'; base-uri 'none'")
    ("early-data" . "1")
    ("expect-ct" . "")
    ("forwarded" . "")
    ("if-range" . "")
    ("origin" . "")
    ("purpose" . "prefetch")
    ("server" . "")
    ("timing-allow-origin" . "*")
    ("upgrade-insecure-requests" . "1")
    ("user-agent" . "")
    ("x-forwarded-for" . "")
    ("x-frame-options" . "deny")
    ("x-frame-options" . "sameorigin"))
  "RFC 9204 §3.1: the static table, its Appendix A, each entry (NAME . VALUE),
index 0 first. T1 reads it against the RFC's table.")

(defun integer-there-p (octets start prefix)
  "Whether a PREFIX-bit integer (RFC 9204 §4.1.1) at START in OCTETS is all
there: its first octet, and when the prefix is full the octet whose top bit
ends it."
  (and (< start (length octets))
       (let ((limit (1- (ash 1 prefix))))
         (or (< (logand (aref octets start) limit) limit)
             (loop for at from (1+ start) below (length octets)
                   thereis (not (logtest (aref octets at) 128)))))))

(defun read-integer (octets start prefix code)
  "RFC 9204 §4.1.1: the PREFIX-bit integer in OCTETS at START, and where it
ends, by HPACK's DECODE-HPACK-INTEGER. One not all there signals
QPACK-INCOMPLETE; one HPACK refuses (past 2^62) is a QPACK-ERROR of CODE."
  (unless (integer-there-p octets start prefix)
    (signal 'qpack-incomplete)
    (qpack-fail code "an instruction runs past its octets"))
  (handler-case (h2:decode-hpack-integer octets start prefix)
    (h2:hpack-error (e) (qpack-fail code "~a" (h2::hpack-error-reason e)))))

(defun encode-qpack-string (string prefix &key (flags 0) (huffman :shorter))
  "RFC 9204 §4.1.2: STRING as a string literal, its length a PREFIX-bit
integer, the H bit the bit above it and FLAGS the bits above that; Huffman
coded (RFC 7541 §5.2) when HUFFMAN is true, or when :SHORTER and that is
shorter. With a PREFIX of 7 and no FLAGS, HPACK's string literal."
  (let* ((raw (h2::string-octets string))
         (coded (case huffman
                  ((nil) nil)
                  (:shorter (< (h2:huffman-length raw) (length raw)))
                  (t t)))
         (body (if coded (h2:huffman-encode raw) raw)))
    (octets (h2:encode-hpack-integer (length body) prefix (logior flags (if coded (ash 1 prefix) 0)))
            body)))

(defun decode-qpack-string (octets start prefix code)
  "RFC 9204 §4.1.2: the string literal in OCTETS at START, its length a
PREFIX-bit integer under its H bit, and where it ends. One not all there
signals QPACK-INCOMPLETE; a Huffman code HPACK refuses (RFC 7541 §5.2) is a
QPACK-ERROR of CODE."
  (multiple-value-bind (length body) (read-integer octets start prefix code)
    (let ((end (+ body length)))
      (when (> end (length octets))
        (signal 'qpack-incomplete)
        (qpack-fail code "a string literal of ~d octets runs past its octets" length))
      (values (h2::octets-string
               (if (logbitp prefix (aref octets start))
                   (handler-case (h2:huffman-decode octets :start body :end end)
                     (h2:hpack-error (e) (qpack-fail code "~a" (h2::hpack-error-reason e))))
                   (subseq octets body end)))
              end))))

(defun static-entry (index code)
  "RFC 9204 §3.1: the static table's entry INDEX; an index past it is a
QPACK-ERROR of CODE (RFC 9204 §3.1: QPACK_DECOMPRESSION_FAILED in a field
section, QPACK_ENCODER_STREAM_ERROR on the encoder stream)."
  (if (< index (length +qpack-static-table+))
      (aref +qpack-static-table+ index)
      (qpack-fail code "static table index ~d, past its ~d entries" index (length +qpack-static-table+))))

(defstruct (qpack-table (:conc-name table-))
  "RFC 9204 §3.2: a dynamic table. ENTRIES are (NAME . VALUE), oldest first;
DROPPED the number evicted, so that entry I of ENTRIES has the absolute index
DROPPED + I (RFC 9204 §3.2.4)."
  (capacity 0)
  (size 0)
  (dropped 0)
  (entries (make-array 0 :adjustable t :fill-pointer 0)))

(defun insert-count (table)
  "RFC 9204 §3.2.4: the number of entries ever inserted into TABLE."
  (+ (table-dropped table) (fill-pointer (table-entries table))))

(defun dynamic-entry (table absolute)
  "The entry of TABLE at ABSOLUTE index (RFC 9204 §3.2.4), or NIL when it
has been evicted or not yet inserted."
  (let ((at (- absolute (table-dropped table))))
    (and (<= 0 at) (< at (fill-pointer (table-entries table)))
         (aref (table-entries table) at))))

(defun table-evict (table limit &key (evictable (constantly t)) code)
  "RFC 9204 §3.2.2: evict TABLE's oldest entries until its size is at most
LIMIT. When the oldest is not EVICTABLE (called with its absolute index),
evict nothing and, with CODE, fail (RFC 9204 §2.1.1); without, return NIL.
True when the table fits."
  (let ((entries (table-entries table)))
    (let ((count (loop with size = (table-size table)
                       for i from 0 below (fill-pointer entries)
                       while (> size limit)
                       do (unless (funcall evictable (+ (table-dropped table) i))
                            (if code
                                (qpack-fail code "entry ~d would be evicted, but it is not evictable"
                                            (+ (table-dropped table) i))
                                (return-from table-evict nil)))
                          (decf size (h2:field-size (car (aref entries i)) (cdr (aref entries i))))
                       count t)))
      (when (> (- (table-size table)
                  (loop for i below count sum (h2:field-size (car (aref entries i)) (cdr (aref entries i)))))
               limit)
        (if code
            (qpack-fail code "a table of ~d octets cannot fit in ~d" (table-size table) limit)
            (return-from table-evict nil)))
      (loop repeat count
            do (decf (table-size table) (h2:field-size (car (aref entries 0)) (cdr (aref entries 0))))
               (replace entries entries :start2 1)
               (decf (fill-pointer entries))
               (incf (table-dropped table)))
      t)))

(defun table-insert (table name value code &key (evictable (constantly t)))
  "RFC 9204 §3.2.2: add (NAME . VALUE) to TABLE, evicting its oldest entries
until it fits. An entry larger than the capacity, or room made only by
evicting what is not EVICTABLE, is a QPACK-ERROR of CODE. The new entry's
absolute index."
  (let ((size (h2:field-size name value)))
    (table-evict table (- (table-capacity table) size) :evictable evictable :code code)
    (vector-push-extend (cons name value) (table-entries table))
    (incf (table-size table) size)
    (1- (insert-count table))))

(defun table-set-capacity (table capacity maximum code &key (evictable (constantly t)))
  "RFC 9204 §4.3.1: TABLE's capacity set to CAPACITY, evicting what no longer
fits; a CAPACITY over MAXIMUM (RFC 9204 §3.2.3), or an eviction of what is
not EVICTABLE, is a QPACK-ERROR of CODE."
  (when (> capacity maximum)
    (qpack-fail code "a dynamic table capacity of ~d, over the maximum of ~d" capacity maximum))
  (table-evict table capacity :evictable evictable :code code)
  (setf (table-capacity table) capacity))

(defun max-entries (maximum)
  "RFC 9204 §4.5.1.1: MaxEntries for a maximum table capacity MAXIMUM."
  (floor maximum 32))

(defun encode-insert-count (required maximum)
  "RFC 9204 §4.5.1.1: the Encoded Required Insert Count for REQUIRED, under a
decoder's maximum table capacity MAXIMUM."
  (if (zerop required)
      0
      (1+ (mod required (* 2 (max-entries maximum))))))

(defun decode-insert-count (encoded maximum total)
  "RFC 9204 §4.5.1.1: the Required Insert Count ENCODED stands for, the
decoder's maximum table capacity MAXIMUM and TOTAL inserts received; a value
no conformant encoder makes is QPACK_DECOMPRESSION_FAILED."
  (if (zerop encoded)
      0
      (let* ((full-range (* 2 (max-entries maximum)))
             (max-value (+ total (max-entries maximum)))
             (max-wrapped (* (floor max-value (max full-range 1)) full-range))
             (required (+ max-wrapped encoded -1)))
        (when (> encoded full-range)
          (qpack-fail "QPACK_DECOMPRESSION_FAILED" "an encoded Required Insert Count of ~d, past ~d" encoded full-range))
        (when (> required max-value)
          (when (<= required full-range)
            (qpack-fail "QPACK_DECOMPRESSION_FAILED" "an encoded Required Insert Count of ~d no encoder makes" encoded))
          (decf required full-range))
        (when (zerop required)
          (qpack-fail "QPACK_DECOMPRESSION_FAILED" "an encoded Required Insert Count of ~d stands for 0" encoded))
        required)))

(defstruct (qpack-decoder (:constructor make-qpack-decoder (&key (max-capacity 0) (max-blocked 0))))
  "RFC 9204 §2.2: a decoder. MAX-CAPACITY and MAX-BLOCKED are what it
announced, SETTINGS_QPACK_MAX_TABLE_CAPACITY and SETTINGS_QPACK_BLOCKED_STREAMS
(RFC 9204 §5). PENDING holds the encoder stream's octets past its last whole
instruction; ACKNOWLEDGED the insert count the encoder has been told of
(RFC 9204 §2.1.4); BLOCKED the field sections waiting for inserts, each
(STREAM-ID REQUIRED . OCTETS) (RFC 9204 §2.2.1); OUT the decoder stream's
instructions not yet taken."
  max-capacity
  max-blocked
  (table (make-qpack-table))
  (pending (octets))
  (acknowledged 0)
  (blocked '())
  (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))

(defun emit (vector octets)
  (loop for octet across octets do (vector-push-extend octet vector)))

(defun decode-field-lines (table octets start required base)
  "RFC 9204 §4.5.2-§4.5.6: the field lines of OCTETS from START, each
(NAME . VALUE), against TABLE with the section's REQUIRED insert count and
BASE. A reference to an entry evicted, or at or past REQUIRED, and anything
that does not decode, is QPACK_DECOMPRESSION_FAILED (RFC 9204 §2.2.3)."
  (let ((code "QPACK_DECOMPRESSION_FAILED")
        (at start)
        (fields '())
        (largest -1))
    (labels ((entry (static index absolute)
               (if static
                   (static-entry index code)
                   (or (and (< -1 absolute required)
                            (setf largest (max largest absolute))
                            (dynamic-entry table absolute))
                       (qpack-fail code "a reference to dynamic entry ~d, evicted or not below the Required Insert Count ~d"
                                   absolute required))))
             (int (prefix)
               (multiple-value-bind (value end) (read-integer octets at prefix code)
                 (setf at end)
                 value))
             (str (prefix)
               (multiple-value-bind (value end) (decode-qpack-string octets at prefix code)
                 (setf at end)
                 value)))
      (handler-case
          (loop while (< at (length octets))
                do (let ((first (aref octets at)))
                     (push (cond
                             ;; RFC 9204 §4.5.2: 1 T index(6)
                             ((logbitp 7 first)
                              (let ((index (int 6)))
                                (copy-tree (entry (logbitp 6 first) index (- base index 1)))))
                             ;; RFC 9204 §4.5.4: 01 N T index(4), then the value
                             ((logbitp 6 first)
                              (let ((index (int 4)))
                                (cons (car (entry (logbitp 4 first) index (- base index 1))) (str 7))))
                             ;; RFC 9204 §4.5.6: 001 N H length(3) name, then the value
                             ((logbitp 5 first)
                              (let ((name (str 3)))
                                (cons name (str 7))))
                             ;; RFC 9204 §4.5.3: 0001 index(4)
                             ((logbitp 4 first)
                              (copy-tree (entry nil 0 (+ base (int 4)))))
                             ;; RFC 9204 §4.5.5: 0000 N index(3), then the value
                             (t
                              (let ((index (int 3)))
                                (cons (car (entry nil 0 (+ base index))) (str 7)))))
                           fields)))
        (qpack-incomplete ()
          (qpack-fail code "a field line runs past the end of its section")))
      ;; RFC 9204 §2.2.3: a Required Insert Count larger than the section needs
      ;; MAY be an error; this decoder takes it as one
      (unless (= required (1+ largest))
        (qpack-fail code "a Required Insert Count of ~d where the section needs ~d" required (1+ largest)))
      (nreverse fields))))

(defun decode-field-section (decoder stream-id octets)
  "RFC 9204 §4.5: the fields of the encoded field section OCTETS, which came
on STREAM-ID, each (NAME . VALUE). Its prefix (RFC 9204 §4.5.1) gives the
Required Insert Count and the Base; past the inserts DECODER has, the
section waits (RFC 9204 §2.2.1) and this returns :BLOCKED, unless
MAX-BLOCKED streams wait already, which is QPACK_DECOMPRESSION_FAILED.
Decoded with a Required Insert Count past 0, a Section Acknowledgment is
queued for the decoder stream (RFC 9204 §4.4.1)."
  (let ((code "QPACK_DECOMPRESSION_FAILED")
        (table (qpack-decoder-table decoder)))
    (handler-case
        (multiple-value-bind (encoded at) (read-integer octets 0 8 code)
          (let ((required (decode-insert-count encoded (qpack-decoder-max-capacity decoder) (insert-count table))))
            (unless (< at (length octets))
              (qpack-fail code "a field section prefix without its Base"))
            (let ((sign (logbitp 7 (aref octets at))))
              (multiple-value-bind (delta at) (read-integer octets at 7 code)
                ;; RFC 9204 §4.5.1.2
                (let ((base (if sign (- required delta 1) (+ required delta))))
                  (when (minusp base)
                    (qpack-fail code "a Base of ~d" base))
                  (cond ((> required (insert-count table))
                         (when (>= (length (qpack-decoder-blocked decoder)) (qpack-decoder-max-blocked decoder))
                           (qpack-fail code "a field section that would block stream ~d, past the ~d streams SETTINGS_QPACK_BLOCKED_STREAMS allows"
                                       stream-id (qpack-decoder-max-blocked decoder)))
                         (setf (qpack-decoder-blocked decoder)
                               (append (qpack-decoder-blocked decoder) (list (list* stream-id required octets))))
                         :blocked)
                        (t
                         (prog1 (decode-field-lines table octets at required base)
                           (when (plusp required)
                             (emit (qpack-decoder-out decoder) (h2:encode-hpack-integer stream-id 7 #x80))
                             (setf (qpack-decoder-acknowledged decoder)
                                   (max required (qpack-decoder-acknowledged decoder))))))))))))
      (qpack-incomplete ()
        (qpack-fail code "a field section prefix cut short")))))

(defun encoder-instruction (decoder octets at)
  "RFC 9204 §4.3: carry out the encoder instruction in OCTETS at AT on
DECODER's table, and return where it ends; one not all there signals
QPACK-INCOMPLETE before anything changes. Anything wrong is
QPACK_ENCODER_STREAM_ERROR (RFC 9204 §4.3, RFC 9204 §6)."
  (let* ((code "QPACK_ENCODER_STREAM_ERROR")
         (table (qpack-decoder-table decoder))
         (first (aref octets at)))
    (flet ((name-of (static index)
             (if static
                 (car (static-entry index code))
                 (car (or (dynamic-entry table (- (insert-count table) index 1))
                          (qpack-fail code "relative index ~d, not in the dynamic table" index))))))
      (cond
        ;; RFC 9204 §4.3.2: 1 T index(6), then the value
        ((logbitp 7 first)
         (multiple-value-bind (index end) (read-integer octets at 6 code)
           (multiple-value-bind (value end) (decode-qpack-string octets end 7 code)
             (table-insert table (name-of (logbitp 6 first) index) value code)
             end)))
        ;; RFC 9204 §4.3.3: 01 H length(5) name, then the value
        ((logbitp 6 first)
         (multiple-value-bind (name end) (decode-qpack-string octets at 5 code)
           (multiple-value-bind (value end) (decode-qpack-string octets end 7 code)
             (table-insert table name value code)
             end)))
        ;; RFC 9204 §4.3.1: 001 capacity(5)
        ((logbitp 5 first)
         (multiple-value-bind (capacity end) (read-integer octets at 5 code)
           (table-set-capacity table capacity (qpack-decoder-max-capacity decoder) code)
           end))
        ;; RFC 9204 §4.3.4: 000 index(5)
        (t
         (multiple-value-bind (index end) (read-integer octets at 5 code)
           (let ((entry (or (dynamic-entry table (- (insert-count table) index 1))
                            (qpack-fail code "a Duplicate of relative index ~d, not in the dynamic table" index))))
             (table-insert table (car entry) (cdr entry) code)
             end)))))))

(defun decoder-receive-encoder-stream (decoder octets)
  "RFC 9204 §4.2: OCTETS, more of the peer's encoder stream, carried out on
DECODER's table; an instruction cut short waits for the rest. Return the
field sections the inserts unblock (RFC 9204 §2.2.1), each (STREAM-ID .
FIELDS), in the order they blocked."
  (let ((all (octets (qpack-decoder-pending decoder) octets))
        (at 0))
    (loop while (< at (length all))
          do (let ((end (handler-case (encoder-instruction decoder all at)
                          (qpack-incomplete () nil))))
               (if end (setf at end) (loop-finish))))
    (setf (qpack-decoder-pending decoder) (subseq all at))
    (let ((ready (remove-if (lambda (blocked) (> (second blocked) (insert-count (qpack-decoder-table decoder))))
                            (qpack-decoder-blocked decoder))))
      (setf (qpack-decoder-blocked decoder)
            (remove-if (lambda (blocked) (member blocked ready :test #'eq)) (qpack-decoder-blocked decoder)))
      (loop for (stream-id nil . section) in ready
            collect (cons stream-id (decode-field-section decoder stream-id section))))))

(defun decoder-cancel-stream (decoder stream-id)
  "RFC 9204 §2.2.2.2: STREAM-ID reset or abandoned before its field section
was decoded: whatever of it waits is dropped, and with a dynamic table
(RFC 9204 §4.4.2: a decoder whose maximum capacity is 0 may leave it out) a
Stream Cancellation queued for the decoder stream."
  (setf (qpack-decoder-blocked decoder)
        (remove stream-id (qpack-decoder-blocked decoder) :key #'first))
  (when (plusp (qpack-decoder-max-capacity decoder))
    (emit (qpack-decoder-out decoder) (h2:encode-hpack-integer stream-id 6 #x40))))

(defun decoder-instructions (decoder)
  "The decoder stream's octets DECODER has to send (RFC 9204 §4.4): the
Section Acknowledgments and Stream Cancellations queued, then an Insert
Count Increment for inserts no acknowledgment has told the encoder of
(RFC 9204 §4.4.3, RFC 9204 §2.2.2.3). Taken: the queue is then empty."
  (let ((out (qpack-decoder-out decoder))
        (count (insert-count (qpack-decoder-table decoder))))
    (when (> count (qpack-decoder-acknowledged decoder))
      (emit out (h2:encode-hpack-integer (- count (qpack-decoder-acknowledged decoder)) 6 0))
      (setf (qpack-decoder-acknowledged decoder) count))
    (prog1 (coerce out 'octets)
      (setf (fill-pointer out) 0))))

(defstruct (qpack-encoder (:constructor make-qpack-encoder (&key (max-capacity 0) (max-blocked 0) (huffman :shorter))))
  "RFC 9204 §2.1: an encoder. MAX-CAPACITY and MAX-BLOCKED are the peer's
SETTINGS_QPACK_MAX_TABLE_CAPACITY and SETTINGS_QPACK_BLOCKED_STREAMS
(RFC 9204 §5); HUFFMAN is ENCODE-QPACK-STRING's. KNOWN-RECEIVED is the Known
Received Count (RFC 9204 §2.1.4); SECTIONS the field sections not yet
acknowledged that refer to the dynamic table, oldest first, each
(STREAM-ID REQUIRED . ABSOLUTE-INDEXES); PENDING the decoder stream's
octets past its last whole instruction."
  max-capacity
  max-blocked
  huffman
  (table (make-qpack-table))
  (known-received 0)
  (sections '())
  (pending (octets)))

(defun entry-references (encoder absolute)
  "RFC 9204 §2.1.1: the number of ENCODER's unacknowledged field sections
that refer to the entry at ABSOLUTE."
  (count-if (lambda (section) (member absolute (cddr section))) (qpack-encoder-sections encoder)))

(defun evictable (encoder)
  "RFC 9204 §2.1.1: a test of an absolute index, true when its entry's
insertion is acknowledged and no unacknowledged field section refers to it."
  (lambda (absolute)
    (and (< absolute (qpack-encoder-known-received encoder))
         (zerop (entry-references encoder absolute)))))

(defun encoder-set-capacity (encoder capacity)
  "RFC 9204 §4.3.1: the Set Dynamic Table Capacity instruction for CAPACITY,
ENCODER's table set to it. Past the peer's maximum, or evicting an entry
not evictable, is an error of ours."
  (table-set-capacity (qpack-encoder-table encoder) capacity (qpack-encoder-max-capacity encoder)
                      "QPACK_ENCODER_STREAM_ERROR" :evictable (evictable encoder))
  (h2:encode-hpack-integer capacity 5 #x20))

(defun static-match (name value)
  "The static table's index for (NAME . VALUE), and failing that its first
index for NAME alone; the second value true when the first is exact."
  (let ((exact (position-if (lambda (entry) (and (string= name (car entry)) (string= value (cdr entry))))
                            +qpack-static-table+)))
    (if exact
        (values exact t)
        (values (position name +qpack-static-table+ :key #'car :test #'string=) nil))))

(defun dynamic-match (table name value &key (usable (constantly t)))
  "The newest absolute index in TABLE holding (NAME . VALUE) and USABLE, and
failing that the newest holding NAME; the second value true when exact."
  (let ((name-only nil))
    (loop for absolute from (1- (insert-count table)) downto (table-dropped table)
          for entry = (dynamic-entry table absolute)
          when (and (funcall usable absolute) (string= name (car entry)))
            do (if (string= value (cdr entry))
                   (return-from dynamic-match (values absolute t))
                   (unless name-only (setf name-only absolute))))
    (values name-only nil)))

(defun encoder-insert (encoder name value)
  "RFC 9204 §4.3.2, RFC 9204 §4.3.3: the instruction inserting (NAME . VALUE)
into ENCODER's table, its name by reference to the static table when it has
the name, else to the newest dynamic entry with it, else literal; and the
new entry's absolute index. An insertion that would evict an entry not
evictable is an error of ours (RFC 9204 §2.1.1)."
  (let* ((table (qpack-encoder-table encoder))
         (huffman (qpack-encoder-huffman encoder))
         (static (static-match name value))
         (dynamic (and (not static) (dynamic-match table name value)))
         (instruction (octets (cond (static (h2:encode-hpack-integer static 6 #xc0))
                                    (dynamic (h2:encode-hpack-integer (- (insert-count table) dynamic 1) 6 #x80))
                                    (t (encode-qpack-string name 5 :flags #x40 :huffman huffman)))
                              (encode-qpack-string value 7 :huffman huffman))))
    (values instruction
            (table-insert table name value "QPACK_ENCODER_STREAM_ERROR" :evictable (evictable encoder)))))

(defun encoder-duplicate (encoder absolute)
  "RFC 9204 §4.3.4: the Duplicate instruction for ENCODER's entry at
ABSOLUTE, and the copy's absolute index."
  (let* ((table (qpack-encoder-table encoder))
         (entry (or (dynamic-entry table absolute) (error "No dynamic entry ~d to duplicate." absolute)))
         (instruction (h2:encode-hpack-integer (- (insert-count table) absolute 1) 5 0)))
    (values instruction
            (table-insert table (car entry) (cdr entry) "QPACK_ENCODER_STREAM_ERROR" :evictable (evictable encoder)))))

(defun blocking-streams (encoder)
  "RFC 9204 §2.1.2: the streams whose unacknowledged field sections need
inserts the decoder may not have."
  (remove-duplicates
   (loop for (stream-id required) in (qpack-encoder-sections encoder)
         when (> required (qpack-encoder-known-received encoder)) collect stream-id)))

(defun encode-field-section (encoder stream-id fields &key base)
  "RFC 9204 §4.5: FIELDS, each (NAME . VALUE), as an encoded field section
for STREAM-ID. Each field is the static table's entry when it holds it
whole, else the newest dynamic entry that does, else a literal with the
static table's name, else the newest dynamic entry's, else a literal name
(RFC 9204 §4.5.2-§4.5.6). An entry the decoder may not have yet is used only
while fewer than MAX-BLOCKED streams would block (RFC 9204 §2.1.2). BASE,
by default the insert count, is the section's Base (RFC 9204 §4.5.1.2):
entries at or past it are referred to post-base (RFC 9204 §3.2.6). The
encoder never inserts here."
  (let* ((table (qpack-encoder-table encoder))
         (huffman (qpack-encoder-huffman encoder))
         (may-block (or (member stream-id (blocking-streams encoder))
                        (< (length (blocking-streams encoder)) (qpack-encoder-max-blocked encoder))))
         (usable (lambda (absolute) (or may-block (< absolute (qpack-encoder-known-received encoder)))))
         (base (or base (insert-count table)))
         (plan (loop for (name . value) in fields
                     collect (multiple-value-bind (static static-exact) (static-match name value)
                               (multiple-value-bind (dynamic dynamic-exact) (dynamic-match table name value :usable usable)
                                 (cond (static-exact (list :indexed-static static))
                                       (dynamic-exact (list :indexed dynamic))
                                       (static (list :name-static static value))
                                       (dynamic (list :name dynamic value))
                                       (t (list :literal name value)))))))
         (referenced (remove-duplicates (loop for (kind index) in plan
                                              when (member kind '(:indexed :name)) collect index)))
         (required (if referenced (1+ (reduce #'max referenced)) 0))
         (base (if (zerop required) 0 base)))
    (when (plusp required)
      (setf (qpack-encoder-sections encoder)
            (append (qpack-encoder-sections encoder) (list (list* stream-id required referenced)))))
    (apply #'octets
           ;; RFC 9204 §4.5.1
           (h2:encode-hpack-integer (encode-insert-count required (qpack-encoder-max-capacity encoder)) 8)
           (if (>= base required)
               (h2:encode-hpack-integer (- base required) 7 0)
               (h2:encode-hpack-integer (- required base 1) 7 #x80))
           (loop for (kind index value) in plan
                 collect (ecase kind
                           (:indexed-static (h2:encode-hpack-integer index 6 #xc0))
                           (:indexed (if (< index base)
                                         (h2:encode-hpack-integer (- base index 1) 6 #x80)
                                         (h2:encode-hpack-integer (- index base) 4 #x10)))
                           (:name-static (octets (h2:encode-hpack-integer index 4 #x50)
                                                 (encode-qpack-string value 7 :huffman huffman)))
                           (:name (octets (if (< index base)
                                              (h2:encode-hpack-integer (- base index 1) 4 #x40)
                                              (h2:encode-hpack-integer (- index base) 3 0))
                                          (encode-qpack-string value 7 :huffman huffman)))
                           (:literal (octets (encode-qpack-string index 3 :flags #x20 :huffman huffman)
                                             (encode-qpack-string value 7 :huffman huffman))))))))

(defun decoder-instruction (encoder octets at)
  "RFC 9204 §4.4: carry out the decoder instruction in OCTETS at AT on
ENCODER, and return where it ends; one not all there signals
QPACK-INCOMPLETE before anything changes. Anything wrong is
QPACK_DECODER_STREAM_ERROR (RFC 9204 §4.4, RFC 9204 §6)."
  (let ((code "QPACK_DECODER_STREAM_ERROR")
        (first (aref octets at)))
    (cond
      ;; RFC 9204 §4.4.1: 1 stream(7)
      ((logbitp 7 first)
       (multiple-value-bind (stream-id end) (read-integer octets at 7 code)
         (let ((section (or (find stream-id (qpack-encoder-sections encoder) :key #'first)
                            (qpack-fail code "a Section Acknowledgment for stream ~d, which has none outstanding" stream-id))))
           (setf (qpack-encoder-sections encoder) (remove section (qpack-encoder-sections encoder) :test #'eq)
                 (qpack-encoder-known-received encoder) (max (second section) (qpack-encoder-known-received encoder)))
           end)))
      ;; RFC 9204 §4.4.2: 01 stream(6)
      ((logbitp 6 first)
       (multiple-value-bind (stream-id end) (read-integer octets at 6 code)
         (setf (qpack-encoder-sections encoder) (remove stream-id (qpack-encoder-sections encoder) :key #'first))
         end))
      ;; RFC 9204 §4.4.3: 00 increment(6)
      (t
       (multiple-value-bind (increment end) (read-integer octets at 6 code)
         (when (zerop increment)
           (qpack-fail code "an Insert Count Increment of 0"))
         (when (> (+ increment (qpack-encoder-known-received encoder)) (insert-count (qpack-encoder-table encoder)))
           (qpack-fail code "an Insert Count Increment of ~d, past the ~d entries inserted" increment
                       (insert-count (qpack-encoder-table encoder))))
         (incf (qpack-encoder-known-received encoder) increment)
         end)))))

(defun encoder-receive-decoder-stream (encoder octets)
  "RFC 9204 §4.2: OCTETS, more of the peer's decoder stream, carried out on
ENCODER; an instruction cut short waits for the rest."
  (let ((all (octets (qpack-encoder-pending encoder) octets))
        (at 0))
    (loop while (< at (length all))
          do (let ((end (handler-case (decoder-instruction encoder all at)
                          (qpack-incomplete () nil))))
               (if end (setf at end) (loop-finish))))
    (setf (qpack-encoder-pending encoder) (subseq all at))
    encoder))
