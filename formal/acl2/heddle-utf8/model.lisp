; formal/acl2/heddle-utf8/model.lisp — THE MODEL: heddle's UTF-8 decoding,
; transliterated step for step from heddle at c40efc8. Definitions only; the
; theorems are in the other books.
;
;   %UTF8-DECODE (the macro), %UTF8-CHAR-AT, %UTF8-CHAR-AT*   UTF8-DECODE
;   %DECODED-CHAR                                            DECODED-CHAR
;   %UTF8-OCTET-AFTER                                        UTF8-OCTET-AFTER
;   %UTF8-CHAR-COUNT                                         UTF8-CHAR-COUNT
;   %UTF8-STRING (both passes, its ASCII fast path)          UTF8-STRING
;                                    — src/charset.lisp
;   %UTF8-CHAR-BEFORE                                        UTF8-CHAR-BEFORE
;                                    — src/search-dfa.lisp
;   %DECODE-UTF8-INTO (any vector), %DECODE-UTF8-OCTETS      DECODE-UTF8-INTO,
;     (a simple octet vector, its ASCII fast path)           DECODE-UTF8-OCTETS
;                                    — src/thompson.lisp
;
; The changes of spelling, and nothing else:
; - A buffer is a list of octets; (AREF BUFFER K) is (NTH K BUFFER). heddle's
;   %UTF8-CHAR-AT and %UTF8-CHAR-AT* are one macro body over two kinds of
;   vector, so they are one function here (the differential runs both).
; - A character is its code point: (CODE-CHAR C) is C. On SBCL, which the
;   differential runs, CODE-CHAR answers a character for every code below
;   CHAR-CODE-LIMIT, so %DECODED-CHAR's (OR (AND ... (CODE-CHAR CODE)) ...)
;   is its range test alone. (CCL answers NIL for a surrogate; the range
;   test excludes those first, and FORWARD proves the decoder never asks
;   %DECODED-CHAR about one.)
; - (VALUES A B) is (MV A B); a loop is a recursion; a string or scratch
;   filled with characters is the list of their codes, in order.
; - The macro's local NEXT is UTF8-NEXT, its index arithmetic unchanged.

(in-package "ACL2")

(include-book "spec")
(local (include-book "centaur/bitops/ihsext-basics" :dir :system))

(defun octet (buf k)
  (declare (xargs :guard (and (byte-listp buf) (natp k) (< k (len buf)))))
  (nfix (nth k buf)))

(defun decoded-char (code)
  "%DECODED-CHAR: CODE where it is a scalar value, else U+FFFD."
  (declare (xargs :guard (integerp code)))
  (if (or (< code #xD800) (and (< #xDFFF code) (< code #x110000)))
      code
    #xFFFD))

(defun utf8-next (buf i k lo hi end)
  "The macro's NEXT: the octet K after I when it is below END and in
   [LO, HI], else NIL."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp k) (natp lo)
                              (natp hi) (natp end) (<= end (len buf)))))
  (and (< (+ i k) end)
       (let ((o (octet buf (+ i k))))
         (and (<= lo o) (<= o hi) o))))

(defthm utf8-next-type
  (or (null (utf8-next buf i k lo hi end))
      (natp (utf8-next buf i k lo hi end)))
  :rule-classes :type-prescription)

(defthm utf8-next-in-range
  (implies (utf8-next buf i k lo hi end)
           (and (< (+ i k) end)
                (<= lo (utf8-next buf i k lo hi end))
                (<= (utf8-next buf i k lo hi end) hi)
                (equal (utf8-next buf i k lo hi end) (octet buf (+ i k)))))
  :rule-classes :forward-chaining)

(in-theory (disable utf8-next))

(defun utf8-decode (buf i end)
  "%UTF8-DECODE: (mv code width), the character the octets from I read as
   and how many they are, never reading at or past END (I below END)."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (< i end) (<= end (len buf)))))
  (let ((b (octet buf i)))
    (cond ((< b #x80) (mv b 1))
          ((< b #xC2) (mv #xFFFD 1))
          ((< b #xE0)
           (let ((b1 (utf8-next buf i 1 #x80 #xBF end)))
             (if b1
                 (mv (logior (ash (logand b #x1F) 6) (logand b1 #x3F)) 2)
               (mv #xFFFD 1))))
          ((< b #xF0)
           (let ((b1 (utf8-next buf i 1 (if (= b #xE0) #xA0 #x80)
                                (if (= b #xED) #x9F #xBF) end)))
             (if (null b1)
                 (mv #xFFFD 1)
               (let ((b2 (utf8-next buf i 2 #x80 #xBF end)))
                 (if (null b2)
                     (mv #xFFFD 2)
                   (mv (decoded-char (logior (ash (logand b #x0F) 12)
                                             (ash (logand b1 #x3F) 6)
                                             (logand b2 #x3F)))
                       3))))))
          ((< b #xF5)
           (let ((b1 (utf8-next buf i 1 (if (= b #xF0) #x90 #x80)
                                (if (= b #xF4) #x8F #xBF) end)))
             (if (null b1)
                 (mv #xFFFD 1)
               (let ((b2 (utf8-next buf i 2 #x80 #xBF end)))
                 (if (null b2)
                     (mv #xFFFD 2)
                   (let ((b3 (utf8-next buf i 3 #x80 #xBF end)))
                     (if (null b3)
                         (mv #xFFFD 3)
                       (mv (decoded-char (logior (ash (logand b #x07) 18)
                                                 (ash (logand b1 #x3F) 12)
                                                 (ash (logand b2 #x3F) 6)
                                                 (logand b3 #x3F)))
                           4))))))))
          (t (mv #xFFFD 1)))))

(defun utf8-width (buf i end)
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (< i end) (<= end (len buf)))))
  (mv-let (code width) (utf8-decode buf i end)
    (declare (ignore code))
    width))

(defthm utf8-width-bounds
  (and (posp (utf8-width buf i end))
       (<= (utf8-width buf i end) 4)
       (implies (and (natp i) (natp end) (< i end))
                (<= (+ i (utf8-width buf i end)) end)))
  :rule-classes ((:linear :corollary (<= (utf8-width buf i end) 4))
                 (:linear :corollary (implies (and (natp i) (natp end) (< i end))
                                              (<= (+ i (utf8-width buf i end)) end)))
                 (:type-prescription :corollary (posp (utf8-width buf i end)))))

(defthm mv-nth-1-utf8-decode
  (equal (mv-nth 1 (utf8-decode buf i end)) (utf8-width buf i end))
  :hints (("Goal" :in-theory (enable utf8-width))))

(in-theory (disable utf8-width))

; The walks' measure step, proved once. (Admitting the walks below with
; ACL2's full arithmetic made SBCL 2.6.9 take a memory fault inside ACL2's
; linear arithmetic, NEW-VARS-IN-POT-LST, reproducibly; each walk is
; admitted from this lemma in a minimal theory instead.)
(defthm utf8-width-measure
  (implies (and (natp i) (natp end) (< i end))
           (o< (nfix (- end (+ i (utf8-width buf i end))))
               (nfix (- end i))))
  :hints (("Goal" :use utf8-width-bounds
           :in-theory (e/d (o< o-finp) (utf8-width-bounds)))))

(defthm utf8-width-measure-ascii
  (implies (and (natp i) (natp end) (< i end))
           (o< (nfix (- end (+ i 1)))
               (nfix (- end i)))))

; ------------------------------------------------------------- the walks

(defun utf8-octet-after (buf i end chars)
  "%UTF8-OCTET-AFTER: the index past the first CHARS characters read from
   I, not past END. (DOTIMES (K CHARS I) (WHEN (>= I END) (RETURN I))
   (INCF I width))."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (<= end (len buf)) (natp chars))
                  :measure (nfix chars)))
  (cond ((zp chars) i)
        ((>= i end) i)
        (t (utf8-octet-after buf (+ i (utf8-width buf i end)) end (1- chars)))))

(defun utf8-char-count-loop (buf i from end n)
  "%UTF8-CHAR-COUNT's loop: (LOOP WHILE (AND (< I FROM) (< I END)) DO
   (INCF I width) (INCF N)), then N."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp from) (natp end)
                              (<= end (len buf)) (natp n))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp mv-nth-1-utf8-decode)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure)
                                 (:instance utf8-width-measure-ascii))))))
  (if (and (natp i) (natp end) (< i from) (< i end))
      (utf8-char-count-loop buf (+ i (utf8-width buf i end)) from end (1+ n))
    n))

(defun utf8-char-count (buf start from end)
  "%UTF8-CHAR-COUNT: how many characters read from START begin before
   FROM, reading up to END."
  (declare (xargs :guard (and (byte-listp buf) (natp start) (natp from)
                              (natp end) (<= end (len buf)))))
  (utf8-char-count-loop buf start from end 0))

; %UTF8-STRING: a first pass counts, with an ASCII fast path; a second
; fills a string of that length, with the same fast path, reading as many
; characters as the first pass counted and testing nothing else.

(defun utf8-string-count (buf i end n)
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (<= end (len buf)) (natp n))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp mv-nth-1-utf8-decode)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure)
                                 (:instance utf8-width-measure-ascii))))))
  (if (and (natp i) (natp end) (< i end))
      (utf8-string-count buf
                         (if (< (octet buf i) #x80)
                             (+ i 1)
                           (+ i (utf8-width buf i end)))
                         end (1+ n))
    n))

(defun utf8-string-fill (buf i end k)
  "The second pass: K characters from I."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (<= end (len buf)) (natp k))
                  :verify-guards nil
                  :measure (nfix k)))
  (if (zp k)
      nil
    (let ((b (octet buf i)))
      (if (< b #x80)
          (cons b (utf8-string-fill buf (+ i 1) end (1- k)))
        (mv-let (char width) (utf8-decode buf i end)
          (cons char (utf8-string-fill buf (+ i width) end (1- k))))))))

(defun utf8-string (buf start end)
  "%UTF8-STRING: the characters read in BUFFER[START, END)."
  (declare (xargs :guard (and (byte-listp buf) (natp start) (natp end)
                              (<= end (len buf)))
                  :verify-guards nil))
  (utf8-string-fill buf start end (utf8-string-count buf start end 0)))

(defun decode-utf8-into (buf i end)
  "%DECODE-UTF8-INTO's loop for any vector of octets: the characters
   written to the scratch string, in order (their count is its value)."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (<= end (len buf)))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp mv-nth-1-utf8-decode)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure)
                                 (:instance utf8-width-measure-ascii))))))
  (if (and (natp i) (natp end) (< i end))
      (mv-let (char width) (utf8-decode buf i end)
        (cons char (decode-utf8-into buf (+ i width) end)))
    nil))

(defun decode-utf8-octets (buf i end)
  "%DECODE-UTF8-OCTETS: the same for a simple octet vector, with an ASCII
   fast path."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (<= end (len buf)))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp mv-nth-1-utf8-decode)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure)
                                 (:instance utf8-width-measure-ascii))))))
  (if (and (natp i) (natp end) (< i end))
      (let ((b (octet buf i)))
        (if (< b #x80)
            (cons b (decode-utf8-octets buf (+ i 1) end))
          (mv-let (char width) (utf8-decode buf i end)
            (cons char (decode-utf8-octets buf (+ i width) end)))))
    nil))

; ------------------------------------------------------------- the reverse

(defun utf8-back-over (buf i j floor)
  "%UTF8-CHAR-BEFORE's loop: back over continuation octets, three at most,
   to the lead: (LOOP WHILE (AND (> J FLOOR) (= (LOGAND (AREF BUFFER J)
   #xC0) #x80) (< (- I J) 4)) DO (DECF J))."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp j) (natp floor)
                              (< j (len buf)))
                  :measure (nfix (- j floor))))
  (if (and (natp j) (natp floor) (> j floor)
           (= (logand (octet buf j) #xC0) #x80)
           (< (- i j) 4))
      (utf8-back-over buf i (1- j) floor)
    j))

(defthm utf8-back-over-natp
  (implies (natp j) (natp (utf8-back-over buf i j floor)))
  :rule-classes :type-prescription)

(defthm utf8-back-over-bounds
  (implies (natp j)
           (and (<= (utf8-back-over buf i j floor) j)
                (implies (and (natp floor) (<= floor j))
                         (<= floor (utf8-back-over buf i j floor)))))
  :rule-classes :linear)

(defun utf8-lead-length (lead)
  "The COND in %UTF8-CHAR-BEFORE: the length a lead octet announces."
  (declare (xargs :guard (natp lead)))
  (cond ((< lead #xC0) 0) ((< lead #xE0) 2) ((< lead #xF0) 3) (t 4)))

(defun utf8-char-before (buf i floor)
  "%UTF8-CHAR-BEFORE: (mv code start), the character whose UTF-8 encoding
   ends just before I and where it starts, read backwards and not from
   below FLOOR; (mv nil nil) when the octets before I are not one whole
   well-formed sequence."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp floor)
                              (<= i (len buf)))))
  (if (and (natp i) (natp floor) (> i floor))
      (let ((j (1- i)))
        (if (< (octet buf j) #x80)
            (mv (octet buf j) j)
          (let* ((j (utf8-back-over buf i j floor))
                 (lead (octet buf j)))
            (if (= (- i j) (utf8-lead-length lead))
                (mv-let (char width) (utf8-decode buf j i)
                  (if (= width (- i j))
                      (mv char j)
                    (mv nil nil)))
              (mv nil nil)))))
    (mv nil nil)))
