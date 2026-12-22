;;;; reader.lisp — XPath-native value reader.
;;;;
;;;; Reads atomic values from strings following XML Schema lexical rules,
;;;; not CL reader rules. Returns (values cl-value type-keyword).
;;;;
;;;; Key differences from CL reader:
;;;;   "1.5"       → (values 3/2 :decimal)      not double-float
;;;;   "1.5e3"     → (values 1500.0d0 :double)   exponent = double
;;;;   "INF"       → (values :+inf :double)       not a symbol
;;;;   "NaN"       → (values :nan :double)         not a symbol
;;;;   "true"      → (values T :boolean)           not a symbol
;;;;   "1999-01-01"→ (values <xpath-date> :date)   not arithmetic
;;;;   "-0"        → (values -0.0d0 :double)       preserves negative zero
;;;;
;;;; Migration audit (2026-04-18): parse-xpath-double migrated to route
;;;; through cl-xml-vocabularies/reader (commit b11bc42). The remaining
;;;; parse-integer calls operate on digit substrings pre-validated by
;;;; the enclosing scan loops — no footgun risk, no migration needed.
;;;; The whole-file pattern (auto-classify by shape, dispatch to target
;;;; parser) is a refactor candidate for a future :xpath-atomic
;;;; auto-classifying reader target. See design_typed_reader_convergence.md
;;;; §"Migration inventory status" for the full rationale.

(in-package #:cl-xml-vocabularies/types)

(defun xpath-read-value (string)
  "Read an XPath atomic value from STRING.
   Returns (values cl-value type-keyword).

   Every digit test in this file and its helpers is
   XN:ASCII-DIGIT-P, never CL:DIGIT-CHAR-P. The reader INFERS a type
   from an unannotated string, so a Unicode Nd character reaching a
   digit test does not produce an error — it produces a confident
   claim: on 7f10484 `(xpath-read-value \"١٢٣\")` returned
   (values 123 :INTEGER), a transliterated value wearing an XSD type
   name, through a door the cast gate never sees.

   The trailing-junk leniency below (\"Anything else: integer (ignore
   trailing junk)\") is a SEPARATE and deliberate property of the `#$`
   literal syntax and is unchanged; the numeric/binary census recorded
   the checked verdict on it rather than repairing it."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string))
         (len (length s)))
    (when (zerop len)
      (return-from xpath-read-value (values "" :string)))
    ;; The numeric digit cap, before any digit is read (PARSE-INTEGER is
    ;; quadratic in them): this is the literal door, the lexer's and the
    ;; XQuery reader's. spec:xpath-31#id-literals: `a dynamic error
    ;; [err:FOAR0002] will generally be raised if the literal is outside
    ;; the range of values supported by the implementation'.
    (xn:check-numeral-digits s "FOAR0002" "FOAR0002" "a numeric literal")
    (let ((ch (char s 0)))
      (cond
        ;; Digits or sign+digit: numeric or date
        ((or (xn:ascii-digit-p ch)
             (and (member ch '(#\+ #\-))
                  (> len 1)
                  (xn:ascii-digit-p (char s 1))))
         (read-xpath-numeric-or-date s))
        ;; .digit: decimal — XPath 3.1 A.2.1 `DecimalLiteral ::= ("."
        ;; Digits) | …`, and XSD decimal's lexical space likewise. This
        ;; arm always existed; until 2026-09-15 it reached
        ;; READ-XPATH-DECIMAL-FROM with an EMPTY integer range and
        ;; PARSE-INTEGER signalled "no non-whitespace characters" — the
        ;; numeric census had `.5` as a cell and filed the signal under
        ;; no-arm. Found by the regex C8 arc pinning lexer streams.
        ;; Signed too — `-.5`, `+.5` — which fell through to :string
        ;; before (the sign arm above wants a digit after the sign).
        ((dot-decimal-start-p s len)
         (read-xpath-decimal s))
        ;; P or -P: duration
        ((char= ch #\P) (read-xpath-duration s))
        ((and (char= ch #\-)
              (> len 1)
              (char= (char s 1) #\P))
         (read-xpath-duration s))
        ;; Boolean
        ((string= s "true")  (values t :boolean))
        ((string= s "false") (values nil :boolean))
        ;; Special doubles
        ((string= s "NaN")   (values xn:+nan+ :double))
        ((string= s "INF")   (values xn:+positive-infinity+ :double))
        ((string= s "+INF")  (values xn:+positive-infinity+ :double))
        ((string= s "-INF")  (values xn:+negative-infinity+ :double))
        ;; Everything else: string
        (t (values s :string))))))

(defun read-xpath-duration (s)
  "Read a duration from S (starts with P or -P), falling back to
   :STRING when S is not in any duration lexical space.

   THE FALLBACK IS THE POINT, and its absence was a live divergence
   until 2026-08-27. These two arms used to be

     (values (dt:parse-duration s) (duration-type-from-string s))

   which takes the VALUE from the parser and the TYPE from a
   string-shape guess, and never asks whether the parser agreed. For a
   lexical form outside the space the parser returns NIL and the guess
   returns a duration keyword regardless, so `#$PT30.S` evaluated to
   (values NIL :dayTimeDuration) — a NIL labelled as a duration, which
   is not a wrong answer so much as a value of the wrong CL type
   wearing the right name.

   READ-XPATH-DATE-OR-DATETIME two forks down had always guarded its
   parse and fallen back to :string. The asymmetry was invisible
   because it lived INSIDE one inference function, between two arms
   that look alike — which is the same shape, one scale smaller, as
   the two xs:date doors the temporal census was built to find.

   Widened, not caused, by that census: the strictness pass added
   `PT30.S` and `PT10M30.S` to the set of forms the parser refuses,
   and every form it refuses is a form this arm mislabelled."
  (let ((v (handler-case (dt:parse-duration s) (error () nil))))
    (if v
        (values v (duration-type-from-string s))
        (values s :string))))

;;; ===================================================================
;;; Numeric or date fork
;;; ===================================================================

(defun read-xpath-numeric-or-date (s)
  "Read numeric value or date/dateTime from S.
   Fork: after digits, '-' at position 4+ could mean date."
  (let ((len (length s))
        (pos 0)
        (sign 1))
    ;; Optional sign
    (when (and (> len 0) (member (char s 0) '(#\+ #\-)))
      (when (char= (char s 0) #\-) (setf sign -1))
      (incf pos))
    ;; Scan integer part
    (let ((int-start pos))
      (loop while (and (< pos len) (xn:ascii-digit-p (char s pos)))
            do (incf pos))
      (let ((int-digits (- pos int-start)))
        (cond
          ;; End of string: integer
          ((>= pos len)
           (values (* sign (parse-integer s :start int-start :end pos)) :integer))
          ;; '-' after exactly 4 digits at start: likely a date
          ((and (char= (char s pos) #\-)
                (= int-digits 4)
                (= int-start (if (= sign -1) 1 0)))
           (read-xpath-date-or-datetime s))
          ;; '.': decimal (may become double if exponent follows)
          ((char= (char s pos) #\.)
           (read-xpath-decimal-from s pos sign int-start))
          ;; 'e' or 'E': double
          ((member (char s pos) '(#\e #\E))
           (values (parse-xpath-double s) :double))
          ;; Anything else: integer (ignore trailing junk)
          (t
           (values (* sign (parse-integer s :start int-start :end pos)) :integer)))))))

(defun read-xpath-decimal-from (s dot-pos sign int-start)
  "Continue reading from dot position — decimal or double."
  (let ((len (length s))
        (pos (1+ dot-pos)))
    ;; Scan fractional digits
    (loop while (and (< pos len) (xn:ascii-digit-p (char s pos)))
          do (incf pos))
    ;; Check for exponent → double
    (when (and (< pos len) (member (char s pos) '(#\e #\E)))
      (return-from read-xpath-decimal-from
        (values (parse-xpath-double s) :double)))
    ;; Decimal: parse as rational for exact representation
    (let* ((int-part (if (= int-start dot-pos)
                         ;; `.5`: no integer digits. PARSE-INTEGER on an
                         ;; empty range signals; 0 is what the spelling
                         ;; means (A.2.1 `"." Digits`).
                         0
                         (parse-integer s :start int-start :end dot-pos)))
           (frac-str (subseq s (1+ dot-pos) pos))
           (frac-digits (length frac-str))
           (frac-part (if (zerop frac-digits) 0
                          (parse-integer frac-str)))
           (denominator (expt 10 frac-digits))
           (value (+ int-part (/ frac-part denominator)))
           (signed (* sign value)))
      ;; An INTEGRAL decimal has to keep its type. In CL the rational
      ;; 2/1 IS the integer 2, so `2.0` came back indistinguishable
      ;; from `2` — and `2.0 instance of xs:integer` answered TRUE,
      ;; which is exactly backwards: xs:integer is a SUBtype of
      ;; xs:decimal, so a decimal is not an integer.
      ;;
      ;; Wrapping only the integral case keeps the change small: 5/2
      ;; is already distinguishable as a ratio and needs no wrapper.
      ;; Found by the Swift parser's differential — its `2.0` was an
      ;; xs:decimal and this engine's was not.
      (values (if (integerp signed)
                  (cl-xml-vocabularies/xnum:make-xpath-decimal signed frac-digits)
                  signed)
              :decimal))))

(defun dot-decimal-start-p (s len)
  "T when S of length LEN begins `.digit` or `sign.digit` — XPath 3.1
   A.2.1's `DecimalLiteral ::= (\".\" Digits) | …`, XSD decimal's
   lexical space likewise. A predicate of its own so that
   XPATH-READ-VALUE's dispatch does not carry the four tests (the CC
   ratchet noticed when they were inline, 2026-09-15)."
  (let ((i (if (and (> len 0) (member (char s 0) '(#\+ #\-))) 1 0)))
    (and (> len (1+ i))
         (char= (char s i) #\.)
         (xn:ascii-digit-p (char s (1+ i))))))

(defun read-xpath-decimal (s)
  "Read a decimal spelled `.5`, `-.5` or `+.5` — DOT-DECIMAL-START-P has
   held. The integer digits are the empty range before the dot, which
   READ-XPATH-DECIMAL-FROM reads as 0."
  (let ((signed (member (char s 0) '(#\+ #\-))))
    (read-xpath-decimal-from s
                             (if signed 1 0)
                             (if (char= (char s 0) #\-) -1 1)
                             (if signed 1 0))))

(defun parse-xpath-double (s)
  "Parse a string as an XPath double (xs:double).
   Routes through cl-xml-vocabularies/reader's :xs-double target —
   no CL reader, no *read-eval*, no ratio footgun, no single→double
   precision loss. The previous read-from-string-based implementation
   was one of the two read-typed-migration targets flagged in
   design_typed_reader_convergence.md.

   Return shape unchanged: a single value — a double-float on
   success, a sentinel keyword (:+inf, :-inf, :nan) for special
   values, or xn:+nan+ on any failure. Legacy callers' `(if (xn:nan-p
   result) ... ...)` idiom continues to work.

   Integer-shaped inputs (\"42\", \"-7\") are accepted and coerced
   to double-float to preserve the legacy contract — xs:double's
   lexical space includes xs:integer, and parse-xpath-double has
   always returned a double specifically.

   Behaviour changes from the legacy impl (see
   test/reader-migration/migration-parse-xpath-double.lisp for the
   exhaustive pinning test):
     \"3.14\"  → 3.14d0          (was 3.140000104904175d0)
     \"1/2\"   → :nan             (was 0.5d0 — CL reader accepted ratio)"
  (multiple-value-bind (val err)
      (cl-xml-vocabularies/reader:read-typed s :target :xs-double)
    (cond
      (err xn:+nan+)
      ;; an integral form's integer, rounded by xnum's own conversion (internal record of 2026-12-08)
      ((rationalp val) (xn:rational-to-float val 'double-float))
      (t val))))                             ; :+inf / :-inf / :nan passthrough

;;; ===================================================================
;;; Date/DateTime fork
;;; ===================================================================

(defun read-xpath-date-or-datetime (s)
  "Read a date or dateTime from S (starts with YYYY-).

   PARSE-DATE/PARSE-DATETIME signal on a lexically malformed string
   but return NIL for one that is lexically valid and still wrong —
   invalid calendar date, or (fixed 2026-08-20) trailing content past
   a valid prefix. Both mean \"not this type\", so both fall through
   the SAME chain as a signalled error; treating only the signal as a
   miss would have re-opened the trailing-content case this fix
   closed in DT:PARSE-DATE itself — a NIL return sailing through
   untested while the handler-case above it looked like protection."
  (cond
    ((find #\T s)
     (let ((v (handler-case (dt:parse-datetime s) (error () nil))))
       (if v (values v :dateTime) (values s :string))))
    ;; Check if it has hours (time component without T — shouldn't happen in valid XML)
    ;; Dates: YYYY-MM-DD with optional timezone
    (t
     (let ((v (handler-case (dt:parse-date s) (error () nil))))
       (if v
           (values v :date)
           ;; Fall back: try as dateTime
           (let ((v2 (handler-case (dt:parse-datetime s) (error () nil))))
             (if v2
                 (values v2 :dateTime)
                 ;; Not a valid date — treat as string
                 (values s :string))))))))

;;; ===================================================================
;;; Duration type from string
;;; ===================================================================

(defun duration-type-from-string (s)
  "Infer duration subtype from lexical form."
  (let ((has-t (find #\T s))
        (has-y-or-m (or (find #\Y s) (and (find #\M s) (not (find #\T s))))))
    (cond
      ((and has-y-or-m (not has-t)) :yearMonthDuration)
      ((and has-t (not has-y-or-m)) :dayTimeDuration)
      ;; M before T is months, M after T is minutes
      ((let ((m-pos (position #\M s))
             (t-pos (position #\T s)))
         (and m-pos t-pos
              ;; If only M after T, it's dayTime. If M before T, it has months
              (< m-pos t-pos)))
       :duration)
      (has-t :dayTimeDuration)
      (t :duration))))

;;; ===================================================================
;;; #$ dispatch macro — XPath-typed literals in CL source
;;; ===================================================================
;;;
;;; Uses #$ (not #X) because CL's #x is the hex literal reader and
;;; dispatch characters are case-insensitive.

(defun xpath-constituent-p (ch)
  "True if CH is a constituent character for XPath token scanning.
   Stops at whitespace, parens, brackets, and CL reader macro chars."
  (not (member ch '(#\Space #\Tab #\Newline #\Return
                    #\( #\) #\[ #\] #\{ #\}
                    #\, #\; #\" #\' #\`)
               :test #'char=)))

(defun read-xpath-literal (stream sub-char arg)
  "Reader dispatch for #$<token>. Reads an XPath-typed literal.

   Scans constituent characters from STREAM, then calls xpath-read-value
   to infer the XPath type from the lexical form.

   Examples:
     #$42          → 42 (integer)
     #$1.5         → 3/2 (decimal, exact rational)
     #$1.5e3       → 1500.0d0 (double)
     #$true        → T (boolean)
     #$2001-09-17  → <xpath-date> (date)
     #$P1Y2M       → <xpath-duration> (yearMonthDuration)
     #$INF         → :+inf (double)"
  (declare (ignore sub-char arg))
  (let ((buf (make-array 32 :element-type 'character
                            :fill-pointer 0 :adjustable t)))
    (loop for ch = (peek-char nil stream nil nil)
          while (and ch (xpath-constituent-p ch))
          do (vector-push-extend (read-char stream) buf))
    (when (zerop (length buf))
      (error "Empty token after #$"))
    (values (xpath-read-value (coerce buf 'simple-string)))))

;;; ===================================================================
;;; Named readtable — opt-in, not global
;;; ===================================================================

(named-readtables:defreadtable :xpath-values
  (:merge :standard)
  (:dispatch-macro-char #\# #\$ #'read-xpath-literal))

;; DO NOT install globally — use (named-readtables:in-readtable :xpath-values)
;; in files that need #$ syntax, or bind *readtable* locally.
