;;;; reader/numeric-lexer.lisp — shared numeric tokenizer.
;;;;
;;;; Consumes a string that MIGHT be numeric and emits a flat list of
;;;; structured tokens. Every numeric target (xs:integer, xs:decimal,
;;;; xs:double, xs:float) classifies the SAME tokens against its own
;;;; reject/require policy — so a lexer fix (e.g. "should we accept a
;;;; trailing decimal point?") lands in ONE place.
;;;;
;;;; Tokens (cons cells `(kind . payload)`):
;;;;
;;;;   (:sign    . -1 | +1)           literal + or - at start
;;;;   (:int     . string-of-digits)  contiguous digit run
;;;;   (:dot     . nil)               literal `.`
;;;;   (:exp     . string)            `e` or `E` + optional sign + digits
;;;;   (:inf     . nil)               literal "INF" (case-sensitive per XS)
;;;;   (:nan     . nil)               literal "NaN" (case-sensitive per XS)
;;;;   (:junk    . string)            anything that didn't fit — target
;;;;                                   validators reject outright when seen
;;;;
;;;; Policy is what follows, NOT what the lexer produces. An xs:decimal
;;;; validator sees (:exp "e2") and rejects it; an xs:double validator
;;;; sees the same token and accepts it. Same lexer, different leaf.

(in-package #:cl-xml-vocabularies/reader)

;;; Accessors + tight helpers — declaimed inline so token walks don't
;;; pay a function-call tax per character.  The cons shape of a token
;;; is implementation detail; callers who go through these accessors
;;; stay correct if we later switch to a struct.

(declaim (inline numeric-token-kind numeric-token-text
                  match-literal-at scan-digits ascii-digit-p))

(defun ascii-digit-p (c)
  "True for #\0 .. #\9 ONLY — XSD's own definition of a digit.

   RELOCATED 2026-08-27. The rule, the production it quotes and the
   whole DO-NOT-\"fix\"-this-toward-Unicode argument now live in
   CL-XML-VOCABULARIES/XNUM:ASCII-DIGIT-P; read it there. This file
   found the defect first (the reject-machine arc, 2026-08-20) and the
   numeric/binary lexical census then found five more sites needing
   the same rule in three other systems, of which /xnum is the common
   ancestor. What is left here is the local NAME, because this
   module's scanners read better with it.

   The relocation is not cosmetic: while the rule lived here, /reader
   was ASCII-strict and every other door in the engine was not, which
   is exactly why READ-XS-DECIMAL was the one decimal edge that
   refused `\"١٢٣\"` on 7f10484."
  (cl-xml-vocabularies/xnum:ascii-digit-p c))

(defun numeric-token-kind (token) (car token))
(defun numeric-token-text (token) (cdr token))

(defun lex-numeric (string)
  "Tokenize STRING as numeric-family input. Returns (values tokens
   condition). TOKENS is a list of (kind . payload) cons cells.
   CONDITION is non-nil when the string is trivially unfit for any
   numeric target (empty, whitespace-only after strip).

   Surrounding ASCII whitespace is stripped — XS lexical forms are
   whitespace-insensitive at the boundaries (XSD 1.1 Part 2 §3, the xs datatypes).
   Internal whitespace yields a :junk token and fails every target."
  (let* ((stripped (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 string))
         (len (length stripped)))
    (cond
      ((zerop len)
       (values nil
               (make-read-type-error
                 :target :numeric
                 :input string
                 :reason "empty string")))
      (t
       (values (scan-numeric-tokens stripped len 0 '()) nil)))))

(defun scan-numeric-tokens (s n i acc)
  "Walk S[i..n) accumulating tokens in reverse; return in order.
   Loop is explicit rather than LOOP so the state transitions are
   legible — each branch advances exactly as much as it consumed and
   makes the new `i` visible at the recursive call."
  (cond
    ((>= i n) (nreverse acc))
    (t
     (let ((c (char s i)))
       (cond
         ;; Sign — only meaningful at position 0 or right after :exp's
         ;; `e`. We emit wherever we see it; policy handles placement.
         ((or (char= c #\+) (char= c #\-))
          (scan-numeric-tokens s n (1+ i)
            (cons (cons :sign (if (char= c #\-) -1 +1)) acc)))
         ;; Digit run.
         ((ascii-digit-p c)
          (multiple-value-bind (end digits) (scan-digits s n i)
            (scan-numeric-tokens s n end
              (cons (cons :int digits) acc))))
         ;; Decimal point.
         ((char= c #\.)
          (scan-numeric-tokens s n (1+ i)
            (cons (cons :dot nil) acc)))
         ;; Exponent marker.
         ((or (char= c #\e) (char= c #\E))
          (multiple-value-bind (end text) (scan-exponent s n i)
            (scan-numeric-tokens s n end
              (cons (cons :exp text) acc))))
         ;; INF / NaN — case-sensitive per XS Part 2 §3.3.4 / §3.3.5.
         ((match-literal-at s i n "INF")
          (scan-numeric-tokens s n (+ i 3)
            (cons (cons :inf nil) acc)))
         ((match-literal-at s i n "NaN")
          (scan-numeric-tokens s n (+ i 3)
            (cons (cons :nan nil) acc)))
         ;; Anything else: capture the run of non-numeric chars as
         ;; a single :junk token so the validator has one thing to
         ;; complain about, not N single-character reports.
         (t
          (multiple-value-bind (end run) (scan-junk s n i)
            (scan-numeric-tokens s n end
              (cons (cons :junk run) acc)))))))))

(defun scan-digits (s n start)
  (let ((i start))
    (loop while (and (< i n) (ascii-digit-p (char s i)))
          do (incf i))
    (values i (subseq s start i))))

(defun scan-exponent (s n start)
  "Consume `[eE][+-]?[0-9]*` as ONE :exp token. The digit count may
   be zero here — that's illegal per spec, but we don't gate it in
   the lexer; target policy checks :exp's payload for `[eE][+-]?\\d+`
   shape so the error message is 'exponent requires digits' rather
   than a generic :junk."
  (let ((i (1+ start)))  ; skip e/E
    (when (and (< i n) (member (char s i) '(#\+ #\-) :test #'char=))
      (incf i))
    (loop while (and (< i n) (ascii-digit-p (char s i)))
          do (incf i))
    (values i (subseq s start i))))

(defun scan-junk (s n start)
  "Collect a contiguous run of characters that aren't recognisable
   numeric tokens. Stops at the first numeric character — the caller
   resumes normal tokenisation from there (so `3abc4` produces
   (:int '3') (:junk 'abc') (:int '4') rather than coalescing)."
  (let ((i start))
    (loop while (and (< i n)
                     (not (ascii-digit-p (char s i)))
                     (not (member (char s i)
                                  '(#\. #\+ #\- #\e #\E) :test #'char=)))
          do (incf i))
    ;; Force progress: if nothing consumed (e.g. `.` at start counted
    ;; as digit-rejecting but was a numeric char itself), advance one.
    (when (= i start) (incf i))
    (values i (subseq s start i))))

(defun match-literal-at (s i n literal)
  "T iff LITERAL sits at S[i..i+len]. Case-sensitive."
  (let ((ll (length literal)))
    (and (<= (+ i ll) n)
         (string= s literal :start1 i :end1 (+ i ll)))))
