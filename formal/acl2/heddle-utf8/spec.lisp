; formal/acl2/heddle-utf8/spec.lisp — THE SPECIFICATION: well-formed UTF-8
; and maximal subparts, as the Unicode Standard 18.0 chapter 3 defines them
; (the tracked copy, specs/unicode-18-ch03.xml). Written from the tables and
; definitions, never from heddle's decoder: nothing here mentions it.
;
; SOURCE. The Unicode Consortium. The Unicode Standard, Version 18.0.0,
; (South San Francisco: The Unicode Consortium, 2026. ISBN
; 978-1-936213-36-8) https://www.unicode.org/versions/Unicode18.0.0/ —
; chapter 3, and where each point is used here:
;
;   Table 3-7  spec:unicode-18-ch03#G27506         *TABLE-3-7*, WF-CHAR-P
;   Table 3-6  spec:unicode-18-ch03#G27288         SCALAR-OF, ENCODE-SCALAR
;   D85a, 3.9  spec:unicode-18-ch03#G7404          WF-CHAR-LEN
;   D92        spec:unicode-18-ch03#G25702         WF-SEQ-P
;   D93a, 3.9.6 spec:unicode-18-ch03#G66453        UNCONVERTIBLE-P
;   D93b, 3.9.6 spec:unicode-18-ch03#G66453 and
;              spec:unicode-18-ch03#G55472         MAXIMAL-SUBPART-LEN
;   3.9.6      spec:unicode-18-ch03#G66754 and
;              spec:unicode-18-ch03#G66755         CONVERT
;
;   https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G27506
;   https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G66453
;   https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G66754
;
; IN OUR WORDS. Table 3-7 lists, row by row, the lead octets that may begin
; a character and the range each following octet must fall in; an octet
; list that fits no row is not UTF-8 (D92). Table 3-6 places a scalar
; value's bits within those octets. One character's octets are the shortest
; list that fits a row (D85a). An offset is unconvertible when no row fits
; the octets from there (D93a). At such an offset the maximal subpart is the
; longest run of octets from it that could still open some row, or a single
; octet when no longer run could (D93b). The conversion of 3.9.6 reads each
; fitting row as its scalar value and, at an unconvertible offset, gives one
; U+FFFD for the whole maximal subpart and carries on at the octet just past
; it.
;
; CAUTION. This description is ours, not the source's text: to understand,
; check or improve this code, read the cited source itself. (Its own words
; for each point are kept, and verified against the tracked copy, in the
; development tree's docs/restricted-quotations/, which is not published:
; docs/contributing/citing-sources.md.)
;
; A code unit sequence is a list of octets, the sequence starting at the
; offset in question and running to the end of the buffer.

(in-package "ACL2")

(defun byte-listp (l)
  (declare (xargs :guard t))
  (if (consp l)
      (and (natp (car l)) (< (car l) 256) (byte-listp (cdr l)))
    (null l)))

; ------------------------------------------------------------- Table 3-7
; One row per line of the table, in its order: for each byte position, the
; inclusive range (lo . hi) the byte must lie in. Transcribed from the
; tracked copy:
;
;   U+0000..U+007F     00..7F
;   U+0080..U+07FF     C2..DF  80..BF
;   U+0800..U+0FFF     E0      A0..BF  80..BF
;   U+1000..U+CFFF     E1..EC  80..BF  80..BF
;   U+D000..U+D7FF     ED      80..9F  80..BF
;   U+E000..U+FFFF     EE..EF  80..BF  80..BF
;   U+10000..U+3FFFF   F0      90..BF  80..BF  80..BF
;   U+40000..U+FFFFF   F1..F3  80..BF  80..BF  80..BF
;   U+100000..U+10FFFF F4      80..8F  80..BF  80..BF

(defconst *table-3-7*
  '(((#x00 . #x7F))
    ((#xC2 . #xDF) (#x80 . #xBF))
    ((#xE0 . #xE0) (#xA0 . #xBF) (#x80 . #xBF))
    ((#xE1 . #xEC) (#x80 . #xBF) (#x80 . #xBF))
    ((#xED . #xED) (#x80 . #x9F) (#x80 . #xBF))
    ((#xEE . #xEF) (#x80 . #xBF) (#x80 . #xBF))
    ((#xF0 . #xF0) (#x90 . #xBF) (#x80 . #xBF) (#x80 . #xBF))
    ((#xF1 . #xF3) (#x80 . #xBF) (#x80 . #xBF) (#x80 . #xBF))
    ((#xF4 . #xF4) (#x80 . #x8F) (#x80 . #xBF) (#x80 . #xBF))))

(defun ranges-match-p (ranges bytes)
  "BYTES lie, position by position, in the first (len BYTES) of RANGES."
  (declare (xargs :guard t))
  (if (atom bytes)
      t
    (and (consp ranges)
         (consp (car ranges))
         (natp (car bytes))
         (rationalp (car (car ranges)))
         (rationalp (cdr (car ranges)))
         (<= (car (car ranges)) (car bytes))
         (<= (car bytes) (cdr (car ranges)))
         (ranges-match-p (cdr ranges) (cdr bytes)))))

(defun row-match-p (row bytes)
  "BYTES is a whole row of the table."
  (declare (xargs :guard t))
  (and (equal (len bytes) (len row))
       (ranges-match-p row bytes)))

(defun some-row-match-p (rows bytes)
  (declare (xargs :guard t))
  (if (atom rows)
      nil
    (or (row-match-p (car rows) bytes)
        (some-row-match-p (cdr rows) bytes))))

(defun some-row-begins-p (rows bytes)
  (declare (xargs :guard t))
  (if (atom rows)
      nil
    (or (and (<= (len bytes) (len (car rows)))
             (ranges-match-p (car rows) bytes))
        (some-row-begins-p (cdr rows) bytes))))

(defun wf-char-p (bytes)
  "BYTES is one minimal well-formed code unit subsequence (D85a): it
   matches a row of Table 3-7."
  (declare (xargs :guard t))
  (some-row-match-p *table-3-7* bytes))

(defun wf-prefix-p (bytes)
  "BYTES is a non-empty initial subsequence of a well-formed character:
   a prefix of some row of Table 3-7 (D93b a.)."
  (declare (xargs :guard t))
  (and (consp bytes)
       (some-row-begins-p *table-3-7* bytes)))

; Evaluation, not expansion: the table predicates are asked of concrete
; octets by the theorems' own lemmas, never opened in a proof by default.
(in-theory (disable wf-char-p wf-prefix-p))

(defthm byte-listp-true-listp
  (implies (byte-listp l) (true-listp l))
  :rule-classes :forward-chaining)

(defthm len-nthcdr-local
  (implies (and (natp k) (<= k (len l)))
           (equal (len (nthcdr k l)) (- (len l) k))))

; ------------------------------------------------------------- D92, D85a

(defun wf-seq-p (l)
  "L is well-formed UTF-8 (D92): it can be partitioned into minimal
   well-formed subsequences, each a row of Table 3-7 (rows are 1 to 4
   octets long)."
  (declare (xargs :guard (true-listp l) :measure (len l)))
  (if (endp l)
      t
    (or (and (wf-char-p (take 1 l)) (wf-seq-p (nthcdr 1 l)))
        (and (<= 2 (len l)) (wf-char-p (take 2 l)) (wf-seq-p (nthcdr 2 l)))
        (and (<= 3 (len l)) (wf-char-p (take 3 l)) (wf-seq-p (nthcdr 3 l)))
        (and (<= 4 (len l)) (wf-char-p (take 4 l)) (wf-seq-p (nthcdr 4 l))))))

(defun wf-char-len (l)
  "The length of the minimal well-formed subsequence (D85a) L begins
   with, 1 to 4, or 0 if it begins with none."
  (declare (xargs :guard (true-listp l)))
  (cond ((and (<= 1 (len l)) (wf-char-p (take 1 l))) 1)
        ((and (<= 2 (len l)) (wf-char-p (take 2 l))) 2)
        ((and (<= 3 (len l)) (wf-char-p (take 3 l))) 3)
        ((and (<= 4 (len l)) (wf-char-p (take 4 l))) 4)
        (t 0)))

; ------------------------------------------------------------- D93a, D93b

(defun some-wf-prefix-p (l n)
  "Some prefix of L of 1 to N octets is well-formed."
  (declare (xargs :guard (and (true-listp l) (natp n))))
  (if (zp n)
      nil
    (or (and (<= n (len l)) (wf-seq-p (take n l)))
        (some-wf-prefix-p l (1- n)))))

(defun unconvertible-p (l)
  "D93a: the offset L starts at is an unconvertible offset — no code unit
   subsequence starting there is well-formed."
  (declare (xargs :guard (true-listp l)))
  (and (consp l)
       (not (some-wf-prefix-p l (len l)))))

(defun longest-wf-prefix (l n)
  "The longest M in 1..N for which L's first M octets are an initial
   subsequence of a well-formed sequence (D93b a.), or 0."
  (declare (xargs :guard (and (true-listp l) (natp n))))
  (if (zp n)
      0
    (if (and (<= n (len l)) (wf-prefix-p (take n l)))
        n
      (longest-wf-prefix l (1- n)))))

(defun maximal-subpart-len (l)
  "D93b: the length of the maximal subpart at an unconvertible offset: the
   longest run of octets from there that could still open a well-formed
   sequence, or one octet when no longer run could. Cited, and cautioned, in
   the file's header."
  (declare (xargs :guard (true-listp l)))
  (max 1 (longest-wf-prefix l (len l))))

; ------------------------------------------------------------- Table 3-6
; The bit distribution: a scalar value's bits, split across the bytes. The
; payload of a byte is its low bits — 7 of a one-byte sequence; 5, 4 or 3
; of a lead byte (110yyyyy, 1110zzzz, 11110uuu); 6 of a trailing byte
; (10xxxxxx) — read here as the byte modulo 2^bits.

(defun scalar-of (bytes)
  "The scalar value Table 3-6 assigns a sequence of 1 to 4 bytes."
  (declare (xargs :guard (true-listp bytes)))
  (let ((n (len bytes)))
    (cond ((= n 1) (mod (nfix (nth 0 bytes)) 128))
          ((= n 2) (+ (* (mod (nfix (nth 0 bytes)) 32) 64)
                      (mod (nfix (nth 1 bytes)) 64)))
          ((= n 3) (+ (* (mod (nfix (nth 0 bytes)) 16) 4096)
                      (* (mod (nfix (nth 1 bytes)) 64) 64)
                      (mod (nfix (nth 2 bytes)) 64)))
          ((= n 4) (+ (* (mod (nfix (nth 0 bytes)) 8) 262144)
                      (* (mod (nfix (nth 1 bytes)) 64) 4096)
                      (* (mod (nfix (nth 2 bytes)) 64) 64)
                      (mod (nfix (nth 3 bytes)) 64)))
          (t 0))))

(defun scalar-value-p (v)
  "A Unicode scalar value: 0 to 10FFFF, surrogates D800 to DFFF excluded."
  (declare (xargs :guard t))
  (and (natp v)
       (< v #x110000)
       (not (and (<= #xD800 v) (<= v #xDFFF)))))

(defun encode-scalar (v)
  "Table 3-6 read the other way: the bytes of scalar value V, the fewest
   rows that hold its bits."
  (declare (xargs :guard (natp v)))
  (cond ((< v #x80) (list v))
        ((< v #x800) (list (+ #xC0 (floor v 64))
                           (+ #x80 (mod v 64))))
        ((< v #x10000) (list (+ #xE0 (floor v 4096))
                             (+ #x80 (mod (floor v 64) 64))
                             (+ #x80 (mod v 64))))
        (t (list (+ #xF0 (floor v 262144))
                 (+ #x80 (mod (floor v 4096) 64))
                 (+ #x80 (mod (floor v 64) 64))
                 (+ #x80 (mod v 64))))))

; ------------------------------------------------------------- 3.9.6

(defthm longest-wf-prefix-natp
  (natp (longest-wf-prefix l n))
  :rule-classes :type-prescription)

(defthm longest-wf-prefix-bound
  (<= (longest-wf-prefix l n) (nfix n))
  :rule-classes :linear)

(defthm maximal-subpart-len-posp
  (posp (maximal-subpart-len l))
  :rule-classes :type-prescription)

(defthm maximal-subpart-len-bound
  (implies (consp l) (<= (maximal-subpart-len l) (len l)))
  :rule-classes :linear)

(defthm wf-char-len-natp
  (natp (wf-char-len l))
  :rule-classes :type-prescription)

(defthm wf-char-len-bound
  (and (<= (wf-char-len l) (len l))
       (<= (wf-char-len l) 4))
  :rule-classes :linear)

(in-theory (disable maximal-subpart-len wf-char-len unconvertible-p))

(defun convert (l)
  "The conversion 3.9.6 describes, as (code . octets) pairs: at an
   unconvertible offset, one U+FFFD for the maximal subpart there, then on
   after it; otherwise the scalar value of the minimal well-formed
   subsequence there, then on after it."
  (declare (xargs :guard (byte-listp l) :measure (len l)
                  :verify-guards nil))
  (if (endp l)
      nil
    (let ((k (if (unconvertible-p l)
                 (maximal-subpart-len l)
               (max 1 (wf-char-len l)))))
      (cons (cons (if (unconvertible-p l) #xFFFD (scalar-of (take k l))) k)
            (convert (nthcdr k l))))))
