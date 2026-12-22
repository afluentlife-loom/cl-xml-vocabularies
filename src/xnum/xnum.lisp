;;;; xnum.lisp — XPath numeric type with IEEE 754 semantics.
;;;;
;;;; XPath uses IEEE 754 double-precision floating point exclusively.
;;;; CL implementations vary in IEEE 754 support (NaN, infinity,
;;;; division by zero). This module provides a uniform abstraction:
;;;;
;;;;   - Special values as keyword symbols: :nan, :+inf, :-inf
;;;;   - Arithmetic that follows XPath/IEEE 754 rules
;;;;   - A numeric literal reader that handles XPath syntax
;;;;   - Safe wrappers for math functions (return :nan instead of
;;;;     signaling or returning complex numbers)
;;;;
;;;; All normal numbers are CL double-floats.

(in-package #:cl-xml-vocabularies/xnum)

;;; ===================================================================
;;; String dispatch macros
;;; ===================================================================

(defmacro string-case (keyform &body clauses)
  "Dispatch on a string value using STRING= (case-sensitive).
   Like CASE but for strings. Final clause may use T or OTHERWISE."
  (let ((key (gensym "KEY")))
    `(let ((,key ,keyform))
       (cond
         ,@(mapcar (lambda (clause)
                     (if (member (car clause) '(t otherwise))
                         `(t ,@(cdr clause))
                         `((string= ,key ,(car clause)) ,@(cdr clause))))
                   clauses)))))

(defmacro string-case-insensitive (keyform &body clauses)
  "Dispatch on a string value using STRING-EQUAL (case-insensitive).
   Like CASE but for strings. Final clause may use T or OTHERWISE."
  (let ((key (gensym "KEY")))
    `(let ((,key ,keyform))
       (cond
         ,@(mapcar (lambda (clause)
                     (if (member (car clause) '(t otherwise))
                         `(t ,@(cdr clause))
                         `((string-equal ,key ,(car clause)) ,@(cdr clause))))
                   clauses)))))

;;; ===================================================================
;;; Type and special values
;;; ===================================================================

(defconstant +nan+ :nan)
(defconstant +positive-infinity+ :+inf)
(defconstant +negative-infinity+ :-inf)

(deftype xnum () '(or double-float integer rational (member :nan :+inf :-inf)))

(declaim (inline xnum-p nan-p infinite-p finite-p))

(defun xnum-p (x) (typep x 'xnum))

(defvar *typed-value-unwrapper* nil
  "Function to unwrap typed-values. Set by types module after load.
   Avoids circular dependency: xnum loads before types.")

(defun xnum-unwrap (x)
  "Unwrap a typed-value if the types module is loaded, else return X."
  (if *typed-value-unwrapper* (funcall *typed-value-unwrapper* x) x))

(defun nan-p (x)
  "True if X is NaN — handles bare :nan and typed-value wrappers."
  (eq (xnum-unwrap x) :nan))

(defun infinite-p (x)
  "True if X is ±Infinity — handles bare keywords and typed-value wrappers."
  (let ((v (xnum-unwrap x)))
    (or (eq v :+inf) (eq v :-inf))))

(defun finite-p (x)
  (numberp (xnum-unwrap x)))

(defun positive-p (x)
  (or (eq x :+inf) (and (numberp x) (plusp x))))

(defun negative-p (x)
  (or (eq x :-inf) (and (numberp x) (minusp x))))

(defun host-float-xnum (x)
  "X as this engine's number: a host float that is an IEEE 754 infinity or
   NaN — its exponent field all ones — as :+INF / :-INF / :NAN, every
   other value as it is. THE one door a host float takes into the XDM
   numbers (internal record of 2026-12-09, decision of 2026-12-09(f); internal record docs/investigations/plan-1006/
   census.md names the eleven places that call it or WITH-HOST-FLOAT).
   The bits are READ, never compared: a NaN compared signals
   FLOATING-POINT-INVALID-OPERATION where that trap is on (SBCL, Clozure
   CL x86-64), and no trap mode decides the answer. Until internal record of 2026-12-09 the
   trap was the only guard at most doors, so Clozure CL on arm64, which
   traps nothing, printed a raw infinity as 1.797693134862316E308
   (internal record of 2026-12-09 question 10)."
  (typecase x
    (double-float
     (let ((hi (host:double-float-high-bits x)))
       (cond ((/= (ldb (byte 11 20) hi) #x7FF) x)
             ((or (plusp (ldb (byte 20 0) hi)) (plusp (host:double-float-low-bits x))) :nan)
             ((minusp hi) :-inf)
             (t :+inf))))
    (single-float
     (let ((b (host:single-float-bits x)))
       (cond ((/= (ldb (byte 8 23) b) #xFF) x)
             ((plusp (ldb (byte 23 0) b)) :nan)
             ((minusp b) :-inf)
             (t :+inf))))
    (t x)))

(defmacro with-host-float (&body body)
  "BODY, a computation on host floats, under IEEE 754's rules rather than
   the trap: the overflow, invalid, divide-by-zero and inexact traps masked
   (HOST:WITH-FLOAT-TRAPS-MASKED), its value through HOST-FLOAT-XNUM — an
   infinity or NaN it makes is :+INF / :-INF / :NAN whatever the
   implementation's trap mode (internal record of 2026-12-09). Masking switches the modes
   twice: a hot door asks it only when a float is in play."
  `(host-float-xnum (host:with-float-traps-masked (:overflow :inexact :invalid :divide-by-zero)
                      ,@body)))

;;; ===================================================================
;;; xs:decimal — exact arbitrary-precision decimal
;;; ===================================================================

(defstruct (xpath-decimal (:constructor %make-xpath-decimal)
                          (:print-function print-xpath-decimal))
  "XPath xs:decimal with exact precision.
   VALUE is a CL rational (exact). SCALE is the number of fractional
   digits from the lexical form, preserving trailing zeros for round-trip."
  (value 0 :type rational)
  (scale 0 :type fixnum))

(defun print-xpath-decimal (dec stream depth)
  (declare (ignore depth))
  (format stream "#<xs:DECIMAL ~A>" (xpath-decimal-to-string dec)))

(defun decimal-scale-of (r)
  "Smallest scale s such that R × 10^s is an integer — the larger of the
   powers of 2 and 5 in R's denominator, whatever its size. A
   non-terminating R (another prime in the denominator) answers 18, the
   bounded precision decimal division rounds to (%DECIMAL-QUOTIENT).

   Until 2026-09-19 a TERMINATING value past 18 digits answered 18 too,
   so `0.1234567890123456789 div 1` printed 0.123456789012345679 where
   the value — and SaxonJ-HE 13.0 — has nineteen. (Moved here from
   typed-math's INFER-DECIMAL-SCALE, 2026-10-05, so the constructor can
   default to it.)"
  (if (integerp r)
      0
      (let ((d (denominator r)) (twos 0) (fives 0))
        (loop while (evenp d) do (setf d (floor d 2)) (incf twos))
        (loop while (zerop (mod d 5)) do (setf d (floor d 5)) (incf fives))
        (if (= d 1) (max twos fives) 18))))

(defun make-xpath-decimal (value &optional (scale nil scale-p))
  "Public constructor. VALUE is a CL rational, SCALE is fractional digit count.
   An omitted SCALE is DECIMAL-SCALE-OF VALUE, not 0: a scale-0 box of a
   fractional value renders as its numerator (XPATH-DECIMAL-TO-STRING's
   integral branch), so `abs(-3.4201)' over a validated xs:decimal node
   printed 34201 (XSLT30TS type-functions-0201). Seven callers omitted it."
  (let ((v (rational value)))
    (%make-xpath-decimal :value v :scale (if scale-p scale (decimal-scale-of v)))))

(defun decimal-p (x)
  "X is an xs:decimal value. TWO representations: the XPATH-DECIMAL box,
   and a bare non-integer CL RATIO — how the parser reads a fractional
   decimal literal (`1.5' is 3/2). A CL INTEGER is an xs:integer, so an
   integral decimal is ALWAYS boxed; a computation whose decimal operands
   produce a whole value must therefore box its result, or CL's
   normalisation of 3/2 + 3/2 to 3 retypes it as xs:integer (F&O 3.1 §4.2,
   §4.4.1 type preservation; the numeric-result-types census, 2026-10-04).
   The ONE definition: typed-math's operators and fn's rounding
   functions ask it."
  (or (xpath-decimal-p x) (and (rationalp x) (not (integerp x)))))

(declaim (inline ascii-digit-p ascii-digit-weight ascii-hex-weight))

(defun ascii-digit-p (c)
  "True for #\0 .. #\9 ONLY — XSD's own definition of a digit.

   NOT CL:DIGIT-CHAR-P, and the difference is a conformance bug this
   engine shipped in six places until 2026-08-27. SBCL's
   DIGIT-CHAR-P returns a weight for every Unicode Nd character, so
   `\"١٢٣\"` (Arabic-Indic), `\"१२३\"` (Devanagari), `\"๑๒๓\"` (Thai)
   and `\"１２３\"` (fullwidth) all lexed as digit runs.

   XSD 1.1 Part 2 §D.1 gives the production, verbatim:

     [1] digit ::= [0-9]

   Those code points and no others. Every lexical space in that spec
   that mentions digits — decimal, float, double, all thirteen integer
   types, hexBinary's [0-9a-fA-F] — is built from that one production.

   ▶ DO NOT \"fix\" this back toward Unicode by analogy with
   fn:format-number / fn:format-integer / xsl:number. Those DO support
   Unicode decimal digit families — any run of ten consecutive Nd code
   points — but that is a PICTURE STRING for OUTPUT, a different spec
   section answering a different question. Input lexical spaces are
   ASCII; output pictures are not. The two are easy to conflate
   because both say \"decimal digit\", and the engine's numbering paths
   still use CL:DIGIT-CHAR-P deliberately.

   ▶ NOR should it be applied to the Name family. XML's NameStartChar
   is [#x37F-#x1FFF] among other ranges, which CONTAINS the
   Arabic-Indic and Devanagari digits, so `xs:Name(\"١٢\")` is legal.
   Same characters, three answers, three different questions.

   This lived in src/reader/numeric-lexer.lisp from 2026-08-20, where
   the reject-machine arc found it; it moved here 2026-08-27 when the
   numeric/binary judgment census found five more sites that needed
   the same rule and /xnum turned out to be their common ancestor."
  (and (characterp c) (char<= #\0 c) (char<= c #\9)))

(defun ascii-digit-weight (c)
  "0..9 for an ASCII digit, NIL otherwise — the drop-in for
   CL:DIGIT-CHAR-P wherever its RETURN VALUE was being used as the
   digit weight.

   That use is what turned a missing refusal into a wrong VALUE:
   `xs:decimal(\"١٢٣\")` did not error, it returned 123. The parser
   transliterated, because DIGIT-CHAR-P hands back 1, 2, 3 for those
   code points just as readily as for #\1 #\2 #\3."
  (and (characterp c)
       (let ((code (char-code c)))
         (when (<= 48 code 57) (- code 48)))))

(defun ascii-hex-weight (c)
  "0..15 for [0-9a-fA-F] ONLY — XSD 1.1 Part 2 §3.3.15 [24]
   `hexDigit ::= [0-9a-fA-F]`, verbatim.

   The drop-in for `(digit-char-p c 16)`, which is Unicode-aware in
   the same way and for the same reason: on 7f10484
   `xs:hexBinary(\"aa١٢\")` yielded the octets #(170 18) through TWO
   independent implementations that both spelled the check that way."
  (and (characterp c)
       (let ((code (char-code c)))
         (cond ((<= 48 code 57)  (- code 48))     ; 0-9
               ((<= 97 code 102) (- code 87))     ; a-f
               ((<= 65 code 70)  (- code 55))))))  ; A-F

;;; ===================================================================
;;; The numeric digit cap
;;; ===================================================================
;;;
;;; xs:integer is a bignum here and xs:decimal a rational, and the
;;; arithmetic that builds them is not linear: a numeral of N digits is
;;; read in time N², and a product of two N-digit numbers costs N² too.
;;; So a document or query that supplies, or computes, a number of a few
;;; million digits holds a core for minutes. The cap is the
;;; implementation-defined limit the specifications leave room for.
;;; Each door refuses with the code its own specification gives:
;;;
;;;   spec:fn-31#ERRFOAR0002 “This error is raised whenever numeric
;;;   operations result in an overflow or underflow.” — arithmetic, and
;;;   (spec:xpath-31#id-literals) a numeric literal: “a dynamic error
;;;   [err:FOAR0002] will generally be raised if the literal is outside
;;;   the range of values supported by the implementation”.
;;;   spec:fn-31#ERRFOCA0003 “Raised when casting to xs:integer if the
;;;   supplied value exceeds the implementation-defined limits for the
;;;   datatype.” spec:fn-31#ERRFOCA0001 likewise for xs:decimal.
;;;   spec:fn-31#ERRFOCA0006 “Raised when casting a string to xs:decimal
;;;   if the string has more digits of precision than the implementation
;;;   can represent (the implementation also has the option of
;;;   rounding).”
;;;   spec:xpath-31#id-kinds-of-errors “limitations may exist on the
;;;   maximum numbers or sizes of various objects. An error must be
;;;   raised if such a limitation is exceeded [err:XPDY0130].” — a door
;;;   no more particular code names (a numeral read as xs:double).

(defvar *numeric-digit-limit* 100000
  "The most decimal digits an xs:integer or xs:decimal may have, in its
   integer part and in its fraction alike: 100,000 by default, a cell the
   host may raise (or bind to NIL for no limit). A value is within it when
   its integer part is below 10^limit and, as a fraction in lowest terms,
   its denominator is at most 10^limit — so every decimal with at most
   `limit' fraction digits is within it. The W3C suites' largest number
   is under 20,000 digits.")

(define-condition numeric-digit-limit-exceeded (error)
  ((code :initarg :code :reader numeric-digit-limit-code)
   (what :initarg :what :reader numeric-digit-limit-what)
   (digits :initarg :digits :initform nil :reader numeric-digit-limit-digits)
   (limit :initarg :limit :reader numeric-digit-limit-limit))
  (:report
   (lambda (c stream)
     (format stream "err:~a — ~a ~@[of ~:d digits ~]exceeds this processor's ~
                     limit of ~:d decimal digits (*NUMERIC-DIGIT-LIMIT*)"
             (numeric-digit-limit-code c) (numeric-digit-limit-what c)
             (numeric-digit-limit-digits c) (numeric-digit-limit-limit c))))
  (:documentation
   "A number refused by *NUMERIC-DIGIT-LIMIT*, carrying the code of the
    door that refused it. Its own condition type, so that a door which
    turns every other error into its own lexical code (the cast door's
    FORG0001) can let this one through by type."))

(defun refuse-digits (code what &optional digits)
  "Signal NUMERIC-DIGIT-LIMIT-EXCEEDED with CODE for WHAT."
  (error 'numeric-digit-limit-exceeded
         :code code :what what :digits digits :limit *numeric-digit-limit*))

(defvar *ten-to-limit* (cons nil nil)
  "(LIMIT . 10^LIMIT), recomputed when *NUMERIC-DIGIT-LIMIT* changes.")

(defun %ten-to-limit (limit)
  "10^LIMIT, built once per limit."
  (let ((cache *ten-to-limit*))
    (if (eql (car cache) limit)
        (cdr cache)
        (let ((power (expt 10 limit)))
          (setf *ten-to-limit* (cons limit power))
          power))))

(defun %integer-below-power-p (m limit inclusive)
  "True when the non-negative integer M is below 10^LIMIT (at most it,
   when INCLUSIVE). Bit lengths settle all but a narrow band without
   building the power: 2^(3L) < 10^L <= 2^(4L-1)."
  (let ((len (integer-length m)))
    (cond ((<= len (* 3 limit)) t)
          ((> len (* 4 limit)) nil)
          (inclusive (<= m (%ten-to-limit limit)))
          (t (< m (%ten-to-limit limit))))))

(defun within-digit-limit-p (value)
  "True when VALUE — an integer, a ratio, an xpath-decimal, or anything
   else (no number this cap governs) — is within *NUMERIC-DIGIT-LIMIT*."
  (let ((limit *numeric-digit-limit*)
        (v (if (xpath-decimal-p value) (xpath-decimal-value value) value)))
    (cond ((or (null limit) (typep v 'fixnum)) t)
          ((integerp v) (%integer-below-power-p (abs v) limit nil))
          ((typep v 'ratio)
           ;; 2^(3L) < 10^L: a numerator and denominator of at most 3L
           ;; bits are within, with no TRUNCATE built (every decimal the
           ;; arithmetic makes in practice)
           (or (and (<= (integer-length (numerator v)) (* 3 limit))
                    (<= (integer-length (denominator v)) (* 3 limit)))
               (and (%integer-below-power-p (abs (truncate v)) limit nil)
                    (%integer-below-power-p (denominator v) limit t))))
          (t t))))

(declaim (inline within-digit-limit))

(defun within-digit-limit (value &optional (code "FOAR0002") (what "a numeric result"))
  "VALUE, when it is within *NUMERIC-DIGIT-LIMIT*; else refused with CODE.
   The arithmetic doors' check, on a result. Inline: a fixnum or a float
   (no number this cap governs) costs one type test at the call site, and
   only a bignum, a ratio or a decimal calls out (the perf ratchet's
   per-item rows measured the out-of-line call at 1.5-3.5%)."
  (if (or (typep value '(or fixnum float)) (within-digit-limit-p value))
      value
      (refuse-digits code what)))

(defun numeral-digit-counts (s &key (start 0) (end (length s)))
  "The digits the numeral in S between START and END spells, counted in
   one linear pass and before anything is built from them: (values
   INTEGER-DIGITS FRACTION-DIGITS), the integer part's digits after its
   leading zeros and the fraction's digits, stopping at an exponent
   marker. Other characters are passed over; the caller's grammar judges
   them."
  (let ((integer-digits 0) (fraction-digits 0) (leading t) (fraction nil))
    (loop for i from start below end
          for c = (char s i)
          do (cond ((char= c #\.) (setf fraction t))
                   ((or (char= c #\e) (char= c #\E)) (loop-finish))
                   ((not (ascii-digit-p c)))
                   (fraction (incf fraction-digits))
                   ((and leading (char= c #\0)))
                   (t (setf leading nil) (incf integer-digits))))
    (values integer-digits fraction-digits)))

(defun check-numeral-digits (s integer-code fraction-code what
                             &key (start 0) (end (length s)))
  "Refuse the numeral in S (between START and END) before it is read, when
   its integer part has more than *NUMERIC-DIGIT-LIMIT* digits (with
   INTEGER-CODE) or its fraction does (with FRACTION-CODE). Returns S. A
   numeral no longer than the limit is passed without a scan."
  (let ((limit *numeric-digit-limit*))
    (when (and limit (> (- end start) limit))
      (multiple-value-bind (i f) (numeral-digit-counts s :start start :end end)
        (when (> i limit) (refuse-digits integer-code what i))
        (when (> f limit) (refuse-digits fraction-code what f))))
    s))

(defmacro with-digit-limit-code ((code) &body body)
  "Run BODY with any NUMERIC-DIGIT-LIMIT-EXCEEDED it signals re-signalled
   under CODE: the door's own code, for a reader shared by doors whose
   specifications name different ones (a cast to xs:decimal's FOCA0001
   and a literal's FOAR0002 both read through PARSE-DECIMAL-STRING)."
  (let ((c (gensym "C")) (door (gensym "CODE")))
    `(let ((,door ,code))
       (handler-bind ((numeric-digit-limit-exceeded
                        (lambda (,c)
                          (unless (equal (numeric-digit-limit-code ,c) ,door)
                            (refuse-digits ,door (numeric-digit-limit-what ,c)
                                           (numeric-digit-limit-digits ,c))))))
         ,@body))))

(defun parse-integer-string (s)
  "Parse S as an xs:integer lexical form. Returns (values integer t)
   on success, (values nil nil) on failure — the same contract as
   PARSE-DECIMAL-STRING beside it.

   XSD 1.1 Part 2 §3.4.13.3 fixes the pattern facet, verbatim:

     pattern = [\-+]?[0-9]+

   NOT CL:PARSE-INTEGER, which was what three separate doors used and
   which is wrong twice over. It accepts every Unicode Nd character —
   so schema validity assessment against xs:integer passed
   `\"١٢٣\"` while the cast door refused it, on 55 measured cells — and
   it accepts surrounding whitespace of its own accord, which is a
   second, undeclared policy at any door that has not already applied
   whiteSpace=collapse. This requires the WHOLE string to match, so a
   caller that has not collapsed gets a refusal rather than a silent
   second answer.

   ONE HOME because there were three call sites in two systems
   (/xsd's *XS-BUILTIN-PARSERS* table, /sparql's cast, /sparql's
   numeric coercion) and the near-copies could not have been kept in
   step: /xnum is the common ancestor of both.

   Refused before it is read when it has more digits than
   *NUMERIC-DIGIT-LIMIT* (FOCA0003, the cast door's code; a door with
   another binds its own, WITH-DIGIT-LIMIT-CODE)."
  (check-numeral-digits s "FOCA0003" "FOCA0003" "an xs:integer numeral")
  (let* ((n (length s))
         (start (if (and (plusp n) (member (char s 0) '(#\+ #\-))) 1 0)))
    (if (and (> n start)
             (loop for i from start below n always (ascii-digit-p (char s i))))
        (let ((magnitude (loop with acc = 0
                               for i from start below n
                               do (setf acc (+ (* acc 10)
                                               (ascii-digit-weight (char s i))))
                               finally (return acc))))
          (values (if (and (plusp start) (char= (char s 0) #\-))
                      (- magnitude)
                      magnitude)
                  t))
        (values nil nil))))

(defun parse-decimal-string (s)
  "Parse a decimal string to xpath-decimal with exact precision.
   Returns (values xpath-decimal t) on success, (values nil nil) on failure.
   Uses pure integer arithmetic — never touches float.
   Rejects exponent notation (those are xs:double, not xs:decimal).

   Refused before it is read when its integer part has more digits than
   *NUMERIC-DIGIT-LIMIT* (FOCA0001) or its fraction does (FOCA0006): the
   cast door's codes, which a door with others rebinds
   (WITH-DIGIT-LIMIT-CODE)."
  (check-numeral-digits s "FOCA0001" "FOCA0006" "an xs:decimal numeral")
  (let ((len (length s))
        (pos 0)
        (negative nil))
    (when (zerop len)
      (return-from parse-decimal-string (values nil nil)))
    ;; Sign
    (when (member (char s 0) '(#\+ #\-))
      (when (char= (char s 0) #\-) (setf negative t))
      (incf pos))
    (when (>= pos len)
      (return-from parse-decimal-string (values nil nil)))
    ;; Must start with digit or dot
    (unless (or (ascii-digit-p (char s pos)) (char= (char s pos) #\.))
      (return-from parse-decimal-string (values nil nil)))
    ;; Integer part
    (let ((integer-part 0)
          (has-integer nil)
          (has-dot nil)
          (frac-part 0)
          (frac-digits 0))
      ;; Digits before dot
      (loop while (and (< pos len) (ascii-digit-p (char s pos)))
            do (setf has-integer t)
               (setf integer-part (+ (* integer-part 10) (ascii-digit-weight (char s pos))))
               (incf pos))
      ;; Dot
      (when (and (< pos len) (char= (char s pos) #\.))
        (setf has-dot t)
        (incf pos)
        ;; Digits after dot
        (loop while (and (< pos len) (ascii-digit-p (char s pos)))
              do (setf frac-part (+ (* frac-part 10) (ascii-digit-weight (char s pos))))
                 (incf frac-digits)
                 (incf pos)))
      ;; Must have digits, no exponent, consume entire string
      (unless (and (or has-integer (> frac-digits 0)) (= pos len))
        (return-from parse-decimal-string (values nil nil)))
      ;; Reject if there's an exponent marker anywhere (this is double territory)
      (when (find-if (lambda (c) (member c '(#\e #\E))) s)
        (return-from parse-decimal-string (values nil nil)))
      ;; Build exact rational: (integer-part * 10^frac-digits + frac-part) / 10^frac-digits
      (let* ((denom (expt 10 frac-digits))
             (numer (+ (* integer-part denom) frac-part))
             (rational-val (/ numer denom))
             (value (if negative (- rational-val) rational-val)))
        (values (%make-xpath-decimal :value value :scale frac-digits) t)))))

(defun %integer-decimal-string (n &optional negative)
  "The integer N in decimal digits, a minus sign first when N is negative
   or NEGATIVE is true — the characters FORMAT's ~D (and ~:[~;-~]~D) writes,
   without FORMAT: F&O 3.1 §19.1.2.2's canonical xs:integer (casting
   xs:integer to xs:string). A fixnum's digits are written into one buffer;
   a bignum is printed in base 10. XT-Speedo's number strings went through
   FORMAT's directive interpreter (internal record of 2026-12-02 R3)."
  (if (typep n 'fixnum)
      (let ((buffer (make-string 21))
            (i 21)
            (m (abs n)))
        (declare (type (integer 0 21) i) (type (unsigned-byte 63) m))
        (loop (multiple-value-bind (q r) (truncate m 10)
                (decf i)
                (setf (schar buffer i) (code-char (+ 48 r))
                      m q))
              (when (zerop m) (return)))
        (when (or negative (minusp n))
          (decf i)
          (setf (schar buffer i) #\-))
        (subseq buffer i))
      (let ((digits (let ((*print-base* 10) (*print-radix* nil))
                      (princ-to-string n))))
        (if (and negative (not (minusp n)))
            (concatenate 'string "-" digits)
            digits))))

(defun %shortest-float-digits (x)
  "(values K DIGITS) for a finite positive float X (single or double):
   DIGITS the fewest decimal digits that read back as X, X = 0.DIGITS x
   10^K. The engine's own generator (internal record of 2026-12-08, decision of 2026-12-08), not the
   host printer's: Steele and White's free-format algorithm (`How to Print
   Floating-Point Numbers Accurately', PLDI 1990, FPP2) as Burger and
   Dybvig give it (`Printing Floating-Point Numbers Quickly and
   Accurately', PLDI 1996, section 2), on exact integers: R/S is X, and
   M+ and M- reach to the midpoints with X's neighbours — included when
   X's significand is even, as a round-half-even reader takes them. The
   gap below is half the gap above only at a power of two that is not the
   least normal. A subnormal is treated as every other float, so the
   least double is `5' (5.0E-324), not its 17 binary digits (F&O 3.1
   19.1.1: any string that casts back to the value; which one is
   implementation-dependent). Of two shortest strings, the nearer; a tie,
   the larger, as SBCL's printer chooses — for a normal float the digits
   are SB-IMPL::FLONUM-TO-DIGITS's (TEST-GAP-TRANSFORM-ROUND-FIVE)."
  (multiple-value-bind (f e) (integer-decode-float x)
    (let* ((min-e (nth-value 1 (integer-decode-float
                                (if (typep x 'double-float)
                                    least-positive-normalized-double-float
                                    least-positive-normalized-single-float))))
           (unequal (and (= f (ash 1 (1- (float-digits x)))) (> e min-e)))
           (even (evenp f))
           ;; within one of the first digit's position; the loops below fix it
           (k (ceiling (* (+ (integer-length f) e -1) 0.30102999566398120d0)))
           r s m+ m-)
      (if (>= e 0)
          (let ((be (ash 1 e)))
            (if unequal
                (setf r (* f be 4) s 4 m+ (* be 2) m- be)
                (setf r (* f be 2) s 2 m+ be m- be)))
          (if unequal
              (setf r (* f 4) s (ash 1 (- 2 e)) m+ 2 m- 1)
              (setf r (* f 2) s (ash 1 (- 1 e)) m+ 1 m- 1)))
      (if (>= k 0)
          (setf s (* s (expt 10 k)))
          (let ((p (expt 10 (- k))))
            (setf r (* r p) m+ (* m+ p) m- (* m- p))))
      (loop while (if even (>= (+ r m+) s) (> (+ r m+) s))
            do (setf s (* s 10)) (incf k))
      (loop while (if even (< (* 10 (+ r m+)) s) (<= (* 10 (+ r m+)) s))
            do (setf r (* r 10) m+ (* m+ 10) m- (* m- 10)) (decf k))
      (values k
              (with-output-to-string (out)
                (loop
                  (multiple-value-bind (d rem) (floor (* r 10) s)
                    (setf r rem m+ (* m+ 10) m- (* m- 10))
                    (let ((low (if even (<= r m-) (< r m-)))
                          (high (if even (>= (+ r m+) s) (> (+ r m+) s))))
                      (when (or low high)
                        (write-char (digit-char (cond ((not high) d)
                                                      ((not low) (1+ d))
                                                      ((< (* 2 r) s) d)
                                                      (t (1+ d))))
                                    out)
                        (return))
                      (write-char (digit-char d) out)))))))))

(defun %float-decimal-string (x scientific)
  "X, a finite non-zero float, as XNUM-TO-STRING writes it, without FORMAT
   (internal record of 2026-12-02 R3): in SCIENTIFIC notation `D.DDDDEn' (one digit before the
   point, at least one after it, no plus sign in the exponent), else in
   decimal notation with no trailing zero after the point and no point when
   nothing follows it — F&O 3.1 §19.1.2.1 (casting xs:float and xs:double
   to xs:string). The digits are the engine's own, %SHORTEST-FLOAT-DIGITS's
   (internal record of 2026-12-08, decision of 2026-12-08): the shortest that read back as X, a
   subnormal's too (5.0E-324). For a normal float they are the digits
   FORMAT's ~E and ~F print when given no parameters, which is how the base
   wrote these strings, so those strings are the same
   (TEST-GAP-TRANSFORM-ROUND-FIVE holds them to the base's FORMAT path over
   a seeded sample, and every string to SBCL's reader). Until internal record of 2026-12-08 they
   were SBCL's printer's, and a subnormal's moved with the SBCL release
   (every digit before 2.6.10, the shortest after)."
  (multiple-value-bind (k digits) (%shortest-float-digits (abs x))
    (declare (type fixnum k))
    (let* ((n (let ((e (length digits)))
                (loop while (and (> e 1) (char= (char digits (1- e)) #\0))
                      do (decf e))
                e))
           (sign (if (minusp x) "-" "")))
      (cond
        (scientific
         (concatenate 'string sign (subseq digits 0 1) "."
                      (if (= n 1) "0" (subseq digits 1 n))
                      "E" (%integer-decimal-string (1- k))))
        ((<= k 0)
         (concatenate 'string sign "0." (make-string (- k) :initial-element #\0)
                      (subseq digits 0 n)))
        ((< k n)
         (concatenate 'string sign (subseq digits 0 k) "." (subseq digits k n)))
        (t
         (concatenate 'string sign (subseq digits 0 n)
                      (make-string (- k n) :initial-element #\0)))))))

(defun rational-to-float (r format)
  "The float of FORMAT (DOUBLE-FLOAT or SINGLE-FLOAT) nearest the rational
   R, rounded ONCE, ties to the even significand: XSD 1.1 Part 2's
   floatingPointRound(nV, 53, -1074, 971) for a double and (nV, 24, -149,
   104) for a float, on exact integers (internal record of 2026-12-08, decision of 2026-12-08). Its
   steps: e with 2^cWidth x 2^(e-1) <= |nV| < 2^cWidth x 2^e, INF when
   eMax < e, e raised to eMin (underflow), c with (c - 1) x 2^e <= |nV| <
   c x 2^e, the nearer of c and c - 1 (the even one at the midpoint), INF
   when the result reaches 2^cWidth x 2^eMax. The answer is :+INF / :-INF
   past the range; a result of zero keeps R's sign (-0 for a negative R,
   +0 for zero). The bits are built here (HOST:MAKE-DOUBLE-FLOAT /
   MAKE-SINGLE-FLOAT take an IEEE encoding), so no host conversion rounds:
   before 2.6.2 SBCL's ratio->float turned 4.9E-324 into 0 (internal record of 2026-12-08)."
  (declare (type rational r))
  (let* ((double (eq format 'double-float))
         (width (if double 53 24))
         (emin (if double -1074 -149))
         (emax (if double 971 104))
         (p (abs (numerator r)))
         (q (denominator r))
         (inf (if (minusp r) :-inf :+inf)))
    (flet ((bits (b)
             (when (minusp r) (setf b (logior b (ash 1 (if double 63 31)))))
             (if double
                 (let ((hi (ldb (byte 32 32) b)))
                   (host:make-double-float (if (logbitp 31 hi) (- hi (ash 1 32)) hi)
                                           (ldb (byte 32 0) b)))
                 (host:make-single-float (if (logbitp 31 b) (- b (ash 1 32)) b)))))
      (when (zerop p) (return-from rational-to-float (bits 0)))
      ;; |R| lies in (2^(lp-lq-1), 2^(lp-lq+1)): e is this or one less
      (let ((e (- (integer-length p) (integer-length q) width -1)))
        (flet ((below (k)              ; |R| < 2^k, exactly
                 (if (minusp k) (< (ash p (- k)) q) (< p (ash q k)))))
          (when (below (+ width e -1)) (decf e)))
        (when (> e emax) (return-from rational-to-float inf))
        (setf e (max e emin))
        (let ((den (if (minusp e) q (ash q e))))
          (multiple-value-bind (c rem) (floor (if (minusp e) (ash p (- e)) p) den)
            ;; c is the spec's c - 1; past the midpoint, or at it with c odd, c + 1
            (when (or (> (* 2 rem) den) (and (= (* 2 rem) den) (oddp c)))
              (incf c))
            (if (>= c (ash 1 (+ width (- emax e))))
                inf
                ;; the encoding: biased exponent e - eMin (+1 for a normal,
                ;; carried in by c's hidden bit), significand c's low bits
                (bits (+ (ash (- e emin) (1- width)) c)))))))))

(defparameter *exact-powers-of-ten*
  (let ((v (make-array 23 :element-type 'double-float)))
    (dotimes (k 23 v) (setf (aref v k) (rational-to-float (expt 10 k) 'double-float))))
  "10^k as a double, k <= 22: each exact (5^22 < 2^53), built by RATIONAL-TO-FLOAT.")

(defun decimal-to-float (n k format)
  "N x 10^K (N an integer) as RATIONAL-TO-FLOAT rounds it to FORMAT — the
   value of a numeral whose digits are N and whose point and exponent
   come to K (internal record of 2026-12-08, decision of 2026-12-08). Two ways, one answer:
   - FAST (Clinger, `How to Read Floating Point Numbers Accurately', PLDI
     1990): a double with |N| < 2^53 and |K| <= 22. N and 10^|K| are then
     both doubles exactly, and the one IEEE multiply or divide is rounded
     once, to nearest, ties to even — the result is RATIONAL-TO-FLOAT's.
     The quotient is at least 10^-22 and the product below 10^38: no
     subnormal, no overflow.
   - EXACT: the rational N x 10^K through RATIONAL-TO-FLOAT, after a guard
     that answers a value certainly past the range (above 10^310) or
     certainly below half the least subnormal (under 10^-330) without
     building the bignum: (il - 1) x 0.3 <= log10 |N| < il x 0.31."
  (let ((a (abs n)) (double (eq format 'double-float)))
    (cond
      ((and double (< a (ash 1 53)) (<= -22 k 22))
       (let* ((x (float n 1d0)) (p (aref *exact-powers-of-ten* (abs k))))
         (if (minusp k) (/ x p) (* x p))))
      ((zerop a) (if double 0d0 0f0))
      ((> (+ k (floor (* 3 (1- (integer-length a))) 10)) 310) (if (minusp n) :-inf :+inf))
      ((< (+ k (ceiling (* 31 (integer-length a)) 100)) -330)
       (if double (if (minusp n) -0d0 0d0) (if (minusp n) -0f0 0f0)))
      (t (rational-to-float (* n (expt 10 k)) format)))))

(defun promote-to-float (x format)
  "The real X promoted to FORMAT (DOUBLE-FLOAT or SINGLE-FLOAT), as XPath
   3.1 B.1 promotes an xs:decimal or xs:integer to xs:double or xs:float —
   `created by casting the original value to the required type' — in
   arithmetic, comparison, aggregates, function conversion and untyped
   casting: a rational is rounded ONCE by RATIONAL-TO-FLOAT (XSD 1.1
   floatingPointRound; a decimal goes to xs:float in one step, F&O 3.1
   19.1.2.1), never by the host's COERCE (internal record of 2026-12-08, decision of 2026-12-08,
   extending 1973). Past the range the answer is :+INF / :-INF, the
   engine's infinity. A float is COERCEd: widening is exact, and narrowing a
   double is not promotion (open question 2040).
   FAST PATH: an integer of magnitude at most 2^53 (2^24 for a float) IS a
   double (float) — its significand fits — so the host's conversion is
   exact and rounds nothing; integer + double, the hot mixed pair, pays
   one type test for it."
  (if (eq format 'double-float)
      (typecase x
        ((integer #.(- (expt 2 53)) #.(expt 2 53)) (float x 1d0))
        (rational (rational-to-float x 'double-float))
        (t (coerce x 'double-float)))
      (typecase x
        ((integer #.(- (expt 2 24)) #.(expt 2 24)) (float x 1f0))
        (rational (rational-to-float x 'single-float))
        ;; narrowing past the range is ±INF by WITH-HOST-FLOAT, not a trap (internal record of 2026-12-09)
        (t (with-host-float (coerce x 'single-float))))))

(defun xpath-decimal-to-string (dec)
  "Convert xpath-decimal to its CANONICAL XPath lexical
   representation.

   F&O 3.1 §19.1.3 (xs:decimal cast to xs:string): trailing zeros in
   the fractional part are dropped, and if nothing remains the
   decimal point goes too — so xs:decimal(\"2.0\") is the string
   \"2\". This function previously preserved the SCALE it was
   constructed with and returned \"2.0\".

   The scale is still tracked on the value (precision tracking
   depends on it); it just no longer decides the rendering."
  (let* ((val (xpath-decimal-value dec))
         (scale (xpath-decimal-scale dec))
         (neg (minusp val))
         (abs-val (abs val)))
    (if (zerop scale)
        ;; No fractional digits — print as integer
        (%integer-decimal-string (numerator abs-val) neg)
        ;; Has fractional digits — split into integer and fraction parts
        (let* ((denom (expt 10 scale))
               ;; Express as integer over 10^scale
               (total-units (round (* abs-val denom)))
               (int-part (truncate total-units denom))
               (frac-val (- total-units (* int-part denom)))
               ;; The fraction with leading zeros to fill scale width (what
               ;; ~V,'0D wrote; no FORMAT here since internal record of 2026-12-02 R3)
               (frac-str (let ((digits (%integer-decimal-string frac-val)))
                           (if (< (length digits) scale)
                               (concatenate 'string
                                            (make-string (- scale (length digits))
                                                         :initial-element #\0)
                                            digits)
                               digits)))
               ;; Drop trailing zeros; an all-zero fraction drops the
               ;; point with them.
               (frac-str (string-right-trim "0" frac-str)))
          (if (zerop (length frac-str))
              (%integer-decimal-string int-part neg)
              (concatenate 'string (%integer-decimal-string int-part neg) "." frac-str))))))

;;; ===================================================================
;;; Numeric literal reader
;;; ===================================================================

(defvar *parse-xnum-implementation* nil
  "Implementation PARSE-XNUM dispatches to, or NIL to fall back to
   #'%parse-xnum-legacy. The reader module (/reader) installs a wrapper
   here that routes through READ-TYPED :xs-double for validation while
   preserving the legacy (values v t)/(values nil nil) contract — see
   targets-numeric.lisp's install step.

   NIL IS THE LEGACY IMPLEMENTATION, and this file installs nothing at
   load time. That is load-bearing, not a style choice: while xnum.lisp
   ALSO wrote this variable at load time, which of the two
   implementations a process ended up with was decided by which source
   file ASDF happened to load last. Expressing the default as the
   dispatcher's fallback rather than as a second load-time write leaves
   /reader as the only writer, and DEFVAR then carries an installed
   wrapper across any re-load of this file. See PARSE-XNUM and
   INSTALL-PARSE-XNUM-IMPLEMENTATION.

   Callers should always go through the public PARSE-XNUM function.
   DO NOT SETF THIS DIRECTLY — install with
   INSTALL-PARSE-XNUM-IMPLEMENTATION (which keeps
   *PARSE-XNUM-IMPLEMENTATION-NAME* in step, so diagnostics can name
   what is running), and revert with WITH-LEGACY-PARSE-XNUM.")

(defvar *parse-xnum-implementation-name* nil
  "Keyword naming what is installed at *PARSE-XNUM-IMPLEMENTATION*:
   :READER for the /reader module's validated wrapper, :LEGACY for an
   explicitly installed #'%parse-xnum-legacy, NIL when nothing has been
   installed — which means PARSE-XNUM is on its legacy fallback.

   Kept beside the function so a diagnostic can NAME the implementation
   in force. The failure this exists for reads, without it, as nine
   Unicode digit-family strings suddenly parsing as numbers (five
   families × two literals, less one) — a symptom several inference
   steps from its cause.")

(define-condition parse-xnum-downgrade-refused (warning)
  ((from :initarg :from :reader parse-xnum-downgrade-from)
   (to   :initarg :to   :reader parse-xnum-downgrade-to))
  (:report
   (lambda (c s)
     (format s "Refusing to replace the ~S parse-xnum implementation ~
                with the ~S one: taking it would silently re-enable ~
                non-ASCII decimal digit acceptance engine-wide. ~
                Pass :FORCE T, or use WITH-LEGACY-PARSE-XNUM, if the ~
                downgrade is what you meant. Nothing in this system ~
                installs :LEGACY at load time, so an unexpected one ~
                here is a caller, not a load order."
             (parse-xnum-downgrade-from c) (parse-xnum-downgrade-to c))))
  (:documentation
   "Signalled by INSTALL-PARSE-XNUM-IMPLEMENTATION when a :LEGACY
    install would clobber a stricter one that is already installed."))

(defun install-parse-xnum-implementation (function name &key force)
  "Install FUNCTION as what PARSE-XNUM dispatches to, recording NAME
   (a keyword) in *PARSE-XNUM-IMPLEMENTATION-NAME*. Returns the name
   that is installed when this returns — which is NOT always NAME.

   REFUSES a downgrade: installing :LEGACY over an already-installed
   non-:LEGACY implementation signals a PARSE-XNUM-DOWNGRADE-REFUSED
   warning and leaves the incumbent in place. :FORCE T installs anyway.
   Refusal is keyed on the literal name :LEGACY — this refuses exactly
   the one transition * -> :LEGACY and nothing else, so one strict
   implementation may replace another without comment.

   Why this is a protocol and not a SETF. Until 2026-08-26 both the
   legacy and the validated implementation were installed by bare setfs
   run as load-time side effects — this file's and
   src/reader/targets-numeric.lisp's — so which one a process ended up
   with was decided by which file ASDF loaded LAST. Measured that day,
   cold image, registry pinned:

     load :cl-xml-vocabularies/test  -> READER::PARSE-XNUM-VIA-READER
     touch src/xnum/xnum.lisp
     load :cl-xml-vocabularies/typed-math
                                     -> XNUM:%PARSE-XNUM-LEGACY
                                        and Fullwidth `42` parses as 42

   /typed-math depends on /xnum and not /reader, so its plan re-ran
   this file's install with nothing after it to undo the damage. The
   ordinary ASDF cascade does NOT catch that: touching xnum.lisp and
   reloading a system that DOES contain /reader recompiles the reader
   too and restores the wrapper — only the xnum-without-reader plans
   stranded the legacy install, which is why the failure was
   intermittent.

   The race itself is now gone at the root: this file installs nothing,
   the legacy implementation is PARSE-XNUM's fallback when the variable
   is NIL, and /reader is the only writer. What is left for this
   function to refuse is an explicit :LEGACY install by a CALLER —
   including the once-documented bare-setf revert, whose replacement is
   WITH-LEGACY-PARSE-XNUM."
  (check-type name keyword)
  (cond
    ((and (eq name :legacy)
          *parse-xnum-implementation-name*
          (not (eq *parse-xnum-implementation-name* :legacy))
          (not force))
     (warn 'parse-xnum-downgrade-refused
           :from *parse-xnum-implementation-name* :to name)
     *parse-xnum-implementation-name*)
    (t
     (setf *parse-xnum-implementation* function
           *parse-xnum-implementation-name* name)
     name)))

;; PARSE-XNUM's fallback names %PARSE-XNUM-LEGACY, which is defined
;; below it. Declared rather than reordered: the public entry point
;; belongs next to the variable whose contract it implements.
(declaim (ftype (function (t) (values t t)) %parse-xnum-legacy))

(defun parse-xnum (string)
  "Parse a numeric string into an xnum value.
   Returns (values result success-p).
   On success: result is integer, double-float, :nan, :+inf, or :-inf; success-p is T.
   On failure: result is NIL, success-p is NIL.
   Handles XPath/XML Schema numeric syntax:
     Integers: '42', '-7', '+3'
     Decimals: '3.14', '.5', '7.'
     Doubles:  '1.5e3', '2.0E-4', '3e10', '1.5e0'
     Special:  'NaN', 'INF', '+INF', '-INF' — not the Java-style
               'Infinity' (2026-09-24; only %PARSE-XNUM-LEGACY, kept for
               differential runs, still takes it)
   An integral '-0' reads as the INTEGER 0, which is right for a caller
   casting to xs:integer and loses the sign for one casting to
   xs:double: those call PARSE-XNUM-DOUBLE.

   NOTE: the internal implementation (see
   design_typed_reader_convergence.md §Migration) is routed through
   whatever is currently installed at
   `*parse-xnum-implementation*`. This lets the reader module later
   inject a policy-driven implementation while this function retains
   its stable public contract.

   The NIL fallback below is what keeps that injection from depending
   on ASDF load order: expressing the legacy default HERE rather than
   as a second load-time write leaves /reader as the variable's only
   writer. See *PARSE-XNUM-IMPLEMENTATION*."
  (funcall (or *parse-xnum-implementation* #'%parse-xnum-legacy) string))

(defun parse-xnum-double (string)
  "PARSE-XNUM for a caller CASTING TO xs:double — untypedAtomic arithmetic,
   aggregates, comparison, the numeric function-argument conversion, sort
   keys, xml-to-json. The same (values result success-p), except that a
   zero written with a leading `-' is -0.0d0: PARSE-XNUM reads the
   integral `-0' as the integer 0, whose sign is gone, and xs:double('-0')
   is negative zero (XSD's double value space has both zeros; SaxonJ-HE
   13.0 answers -0 for `xs:untypedAtomic('-0') * 1', `sum(<z>-0</z>)',
   `round(<z>-0</z>)'). Measured 2026-09-24. Callers casting to xs:integer
   keep PARSE-XNUM, which must go on answering the integer 0."
  (multiple-value-bind (n ok) (parse-xnum string)
    (if (and ok (numberp n) (zerop n)
             (eql (find-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                               string)
                  #\-))
        (values -0.0d0 t)
        (values n ok))))

(defun parse-xnum-float (string)
  "PARSE-XNUM for a caller CASTING TO xs:float: the same (values result
   success-p), except that a form with a point or an exponent is rounded
   ONCE, straight to the float — XSD 1.1 floatLexicalMap's
   floatingPointRound(nV, 24, -149, 104) (internal record of 2026-12-08, decision of 2026-12-08). Read
   as a double first and then narrowed, it was rounded TWICE, and a value
   just above a float midpoint fell onto it and then to even:
   xs:float('1.00000005960464477539062500001') was 1, not 1.0000001. An
   integral form stays PARSE-XNUM's integer; RATIONAL-TO-FLOAT rounds it."
  (multiple-value-bind (n ok) (parse-xnum string)
    (if (and ok (floatp n))
        (parse-numeric-string (string-trim '(#\Space #\Tab #\Newline #\Return) string)
                              'single-float)
        (values n ok))))

(defun %parse-xnum-legacy (string)
  "Original hand-written implementation of parse-xnum. Called by the
   wrapper when the wrapper hasn't been swapped for a reader-based
   one. Also called directly by the reader's :xs-double target —
   the reader does its own validation, then hands a sanitised string
   here for construction. This split avoids recursion through the
   public parse-xnum wrapper."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    ;; Canonical forms (case-sensitive)
    (string-case s
      (""     (values nil nil))
      ("NaN"  (values :nan t))
      ("INF"  (values :+inf t))
      ("+INF" (values :+inf t))
      ("-INF" (values :-inf t))
      (otherwise
        ;; Non-canonical forms (case-insensitive)
        (string-case-insensitive s
          ("Infinity"  (values :+inf t))
          ("-Infinity" (values :-inf t))
          (otherwise   (parse-numeric-string s)))))))

(defmacro with-legacy-parse-xnum (&body body)
  "Evaluate BODY with PARSE-XNUM routed through #'%PARSE-XNUM-LEGACY,
   restoring whatever was installed on exit — including on a non-local
   exit, since this rebinds rather than assigns.

   This is the supported way to run the legacy implementation, e.g. for
   an A/B comparison. The previous documented revert was a bare
   `(setf *parse-xnum-implementation* #'%parse-xnum-legacy)`, which had
   no unwind, left *PARSE-XNUM-IMPLEMENTATION-NAME* stating something
   that was no longer true, and — being the same form xnum.lisp then ran
   at load time — was indistinguishable from the load-order accident it
   shares its shape with. Guard 21 exercises this macro."
  `(let ((*parse-xnum-implementation* #'%parse-xnum-legacy)
         (*parse-xnum-implementation-name* :legacy))
     ,@body))

;; NO LOAD-TIME INSTALL HERE — deliberately, and this absence is the
;; fix. This file used to end with
;;
;;     (setf *parse-xnum-implementation* #'%parse-xnum-legacy)
;;
;; which made every re-load of xnum.lisp a silent revert of whatever
;; /reader had installed, for any ASDF plan holding /xnum without
;; /reader. The legacy default now lives in PARSE-XNUM as the NIL
;; fallback, so this file writes nothing, /reader is the variable's
;; only writer, and DEFVAR carries an installed wrapper across
;; re-loads. Do not restore a default install here.

(defun parse-numeric-string (s &optional (format 'double-float))
  "Parse a numeric string. Returns (values number t) on success,
   (values nil nil) on failure. A form with a point or an exponent is a
   float of FORMAT (DOUBLE-FLOAT, or SINGLE-FLOAT for xs:float), rounded
   once by DECIMAL-TO-FLOAT (internal record of 2026-12-08, decision of 2026-12-08).

   DELIBERATELY STILL CL:DIGIT-CHAR-P, and this is the one numeric
   parser in the engine where that is correct. It is the LEGACY
   implementation, reachable only through %PARSE-XNUM-LEGACY under
   WITH-LEGACY-PARSE-XNUM — the supported A/B revert for the
   /reader-based PARSE-XNUM — and its Unicode leniency is not an
   oversight but the OBSERVABLE that identifies it: discipline guard 21
   (test/discipline-guards.lisp, `test-guard-ascii-lexical-space`)
   proves the binding works by checking that a fullwidth \"42\" parses
   INSIDE the macro and does not outside. Make this ASCII-strict and
   the A/B stops distinguishing anything, while the guard that watches
   the wiring goes red for a reason unrelated to the wiring.

   Classified 2026-08-27 by the numeric/binary lexical census, which
   tightened it, measured the variant INERT across all 3204 cells, and
   put it back: NO DOOR IN THIS JUDGMENT REACHES IT. Falsifiable — a
   consumer that enters WITH-LEGACY-PARSE-XNUM and then makes an XSD
   lexical judgment would turn this verdict from INDIFFERENT into a
   finding, and there is none today.

   Refused before it is read when either part has more digits than
   *NUMERIC-DIGIT-LIMIT*: XPDY0130, as no more particular code names
   this door (it reads xs:double's lexical space)."
  (check-numeral-digits s "XPDY0130" "XPDY0130" "a numeral")
  (let ((len (length s))
        (pos 0)
        (negative nil))
    ;; Sign
    (when (and (> len 0) (member (char s 0) '(#\+ #\-)))
      (when (char= (char s 0) #\-) (setf negative t))
      (incf pos))
    ;; Check we have digits or a dot
    (when (>= pos len) (return-from parse-numeric-string (values nil nil)))
    (unless (or (digit-char-p (char s pos)) (char= (char s pos) #\.))
      (return-from parse-numeric-string (values nil nil)))
    ;; Integer part
    (let ((integer-part 0)
          (has-integer nil)
          (has-dot nil)
          (frac-part 0)
          (frac-digits 0)
          (has-exp nil)
          (exp-sign 1)
          (exp-val 0))
      ;; Digits before dot
      (loop while (and (< pos len) (digit-char-p (char s pos)))
            do (setf has-integer t)
               (setf integer-part (+ (* integer-part 10)
                                     (digit-char-p (char s pos))))
               (incf pos))
      ;; Dot
      (when (and (< pos len) (char= (char s pos) #\.))
        (setf has-dot t)
        (incf pos)
        ;; Digits after dot
        (loop while (and (< pos len) (digit-char-p (char s pos)))
              do (setf frac-part (+ (* frac-part 10)
                                    (digit-char-p (char s pos))))
                 (incf frac-digits)
                 (incf pos)))
      ;; Must have at least one digit somewhere
      (unless (or has-integer (> frac-digits 0))
        (return-from parse-numeric-string (values nil nil)))
      ;; Exponent
      (when (and (< pos len) (member (char s pos) '(#\e #\E)))
        (setf has-exp t)
        (incf pos)
        ;; Exponent sign
        (when (and (< pos len) (member (char s pos) '(#\+ #\-)))
          (when (char= (char s pos) #\-) (setf exp-sign -1))
          (incf pos))
        ;; Exponent digits (must have at least one)
        (unless (and (< pos len) (digit-char-p (char s pos)))
          (return-from parse-numeric-string (values nil nil)))
        (loop while (and (< pos len) (digit-char-p (char s pos)))
              do (setf exp-val (+ (* exp-val 10)
                                  (digit-char-p (char s pos))))
                 (incf pos)))
      ;; Must have consumed entire string
      (unless (= pos len)
        (return-from parse-numeric-string (values nil nil)))
      ;; Build the number.
      ;;
      ;; EXACTLY, then round ONCE. The obvious construction —
      ;;
      ;;   mantissa = integer-part + frac-part / 10^frac-digits
      ;;   value    = mantissa * 10^exponent
      ;;
      ;; rounds three times (the division, the power of ten, and the
      ;; multiply), and the errors do not cancel: it parses
      ;; -3.4028234663852885E38 one ULP low, to
      ;; 3.4028234663852882e38 rather than 3.4028234663852886e38.
      ;; That is a different xs:double, so `fn:number(xs:float(...)) eq
      ;; -3.4028234663852885E38` — which is true — came out false, in
      ;; both engines, because the Swift port receives its literals
      ;; from this parser through the IR.
      ;;
      ;; The digits and the scale, exact, rounded ONCE by the engine's own
      ;; DECIMAL-TO-FLOAT (internal record of 2026-12-08, decision of 2026-12-08): XSD's
      ;; floatingPointRound. Until then a ratio COERCEd here, which SBCL
      ;; before 2.6.2 rounded to 0 at the subnormals (4.9E-324, internal record of 2026-12-08).
      (let* ((digits (+ (* integer-part (expt 10 frac-digits)) frac-part))
             (scale (- (if has-exp (* exp-sign exp-val) 0) frac-digits))
             (value
               (cond
                 ((not (or has-dot has-exp))
                  (if negative (- integer-part) integer-part))
                 (t (decimal-to-float (if negative (- digits) digits) scale format)))))
        ;; a zero keeps the numeral's sign: XSD's negativeZero when LEX begins `-'
        (when (and negative (floatp value) (zerop value))
          (setf value (- (abs value))))
        (values value t)))))

;;; ===================================================================
;;; Printer
;;; ===================================================================

(defun xnum-to-string (x)
  "Convert an xnum to its XPath string representation.
   Uses E notation (not d) for scientific, trims trailing zeros.
   Handles both single-float and double-float. No number is written
   through FORMAT (%INTEGER-DECIMAL-STRING, %FLOAT-DECIMAL-STRING;
   internal record of 2026-12-02 R3): F&O 3.1 §19.1.2.1 and §19.1.2.2's strings, the base's
   characters. A raw host infinity or NaN is written as the engine's
   (HOST-FLOAT-XNUM; internal record of 2026-12-09): it signalled in SBCL, and Clozure CL wrote
   1.797693134862316E308."
  (setf x (host-float-xnum x))
  (cond
    ((eq x :nan) "NaN")
    ((eq x :+inf) "INF")
    ((eq x :-inf) "-INF")
    ((xpath-decimal-p x) (xpath-decimal-to-string x))
    ((integerp x) (%integer-decimal-string x))
    ;; Rational (xs:decimal) — print as decimal number using exact arithmetic
    ((and (rationalp x) (not (integerp x)))
     (let* ((neg (minusp x))
            (ax (abs x))
            (int-part (truncate ax))
            (frac (- ax int-part)))
       (if (zerop frac)
           (%integer-decimal-string int-part neg)
           ;; Convert fraction to decimal digits using exact integer arithmetic
           (let* ((denom (denominator frac))
                  (numer (numerator frac)))
             ;; Multiply numerator to get decimal digits
             ;; Find enough digits so denom divides evenly, max 30
             (with-output-to-string (out)
               (when neg (write-char #\- out))
               (write-string (%integer-decimal-string int-part) out)
               (write-char #\. out)
               (let ((rem numer))
                 (loop for i from 1 to 30
                       while (not (zerop rem))
                       do (setf rem (* rem 10))
                          (multiple-value-bind (digit new-rem) (truncate rem denom)
                            (write-char (digit-char digit) out)
                            (setf rem new-rem)))))))))
    ((and (floatp x) (zerop x))
     (if (minusp (float-sign x)) "-0" "0"))
    (t
     (let* ((abs-x (abs x))
            ;; F&O 3.1 §19.1.1 (casting to xs:string): decimal
            ;; notation exactly on the window [1e-6, 1e6); scientific
            ;; outside it. Both bounds were previously wrong and in
            ;; opposite directions (1e15 / 1e-5), so xs:double('1E6')
            ;; rendered "1000000" and 1e-6 rendered "1.0E-6". Zero is
            ;; handled by the branch above and never reaches here.
            ;; The bounds are compared IN X'S OWN FORMAT: F&O 3.1 §19.1.1
            ;; compares SV with the decimal 0.000001, and XPath 3.1 §B.1
            ;; Type Promotion makes that decimal an xs:float `by casting
            ;; the original value' when SV is one. Against the double 1d-6
            ;; the xs:float nearest 0.000001 (9.99999997e-7) fell below the
            ;; window and printed "1.0E-6" (2026-10-08; QT3 orderBy45, -55,
            ;; orderbylocal-45, -55, orderbywithout-30, -37).
            (use-sci (or (>= abs-x (float 1d6 x)) (< abs-x (float 1d-6 x)))))
       ;; The digits and their layout without FORMAT (internal record of 2026-12-02 R3): ~E
       ;; and ~F were the same digits through the directive interpreter,
       ;; then an E substituted and a plus sign or trailing zeros removed.
       (%float-decimal-string x use-sci)))))

;;; ===================================================================
;;; Rounding
;;; ===================================================================

(defun xnum-round (x)
  "XPath round(): rounds half toward positive infinity."
  (cond ((or (nan-p x) (infinite-p x)) x)
        ((integerp x) x)
        (t (multiple-value-bind (ceiling rem) (ceiling x)
             (if (= rem -0.5d0) ceiling (values (round x)))))))

(defun xnum-ceiling (x)
  (cond ((or (nan-p x) (infinite-p x)) x)
        ((integerp x) x)
        (t (values (ceiling x)))))

(defun xnum-floor (x)
  (cond ((or (nan-p x) (infinite-p x)) x)
        ((integerp x) x)
        (t (values (floor x)))))

;;; xnum-abs is gone (2026-08-25). Unlike the three comparison
;;; derivatives removed alongside it, it was not orphaned by the
;;; shadow-evaluator deletion — it was already dead before it.
;;; fn:|abs| is a CLOS generic that handles the special values in its
;;; own symbol method and calls cl:abs for the rest (src/fn/abs.lisp),
;;; so nothing ever needed the wrapper's cond.

;;; ===================================================================
;;; Comparison
;;; ===================================================================

(defun xnum= (a b)
  (and (not (nan-p a)) (not (nan-p b))
       (cond ((and (rationalp a) (rationalp b))
              (= a b))  ; exact rational comparison — no float coercion
             ((and (numberp a) (numberp b))
              ;; promoted by the engine (internal record of 2026-12-08); past the range, INF
              (let ((pa (promote-to-float a 'double-float))
                    (pb (promote-to-float b 'double-float)))
                (if (or (keywordp pa) (keywordp pb)) (eq pa pb) (= pa pb))))
             (t (eq a b)))))

(defun xnum< (a b)
  (and (not (nan-p a)) (not (nan-p b))
       (cond ((eq a :-inf) (not (eq b :-inf)))
             ((eq b :+inf) (not (eq a :+inf)))
             ((or (eq a :+inf) (eq b :-inf)) nil)
             ((and (rationalp a) (rationalp b)) (< a b))
             ;; promoted by the engine (internal record of 2026-12-08); an INF it makes is
             ;; ordered by the arms above
             (t (let ((pa (promote-to-float a 'double-float))
                      (pb (promote-to-float b 'double-float)))
                  (if (or (keywordp pa) (keywordp pb)) (xnum< pa pb) (< pa pb)))))))

;;; The derived three — xnum<=, xnum>, xnum>= — went with 0cd4468's
;;; deletion of the QT3 shadow evaluator, which was their only
;;; consumer: `xnum=` and `xnum<` are the primitives the engine
;;; actually reaches (xpath-equal-p / xpath-less-p in src/eval, and
;;; xpath-values-equal in src/fn), and the other three had no caller
;;; anywhere once that evaluator was gone. They were orphaned BY the
;;; deletion rather than found dead by the sweep that preceded it,
;;; which is why they outlived it by one commit.

;;; ===================================================================
;;; Math function wrappers — IEEE 754 safe
;;; ===================================================================

(defmacro with-nan-guard ((&rest args) &body body)
  "Return :nan if any arg is :nan or if body signals an error or
   returns a complex number. BODY runs under WITH-HOST-FLOAT: an overflow
   is the infinity IEEE 754's function gives (math:exp(1000) is INF), not
   a trapped error made NaN, as it was until internal record of 2026-12-09."
  (let ((arg-checks (loop for a in args
                          collect `(nan-p ,a))))
    `(if (or ,@arg-checks)
         :nan
         (let ((result (handler-case (with-host-float ,@body)
                         (arithmetic-error () :nan)
                         (error () :nan))))
           (if (complexp result) :nan result)))))

(defun xnum-real-operand (x)
  "The operand of a math function as a CL real: an xs:decimal (the
   XPATH-DECIMAL struct) becomes its exact rational VALUE; every other
   value passes through unchanged.

   The math:* functions take xs:double (§4.8), so an xs:decimal
   argument reaches them by numeric type promotion. CL:COERCE to
   double-float does that promotion for an integer or a ratio, but not
   for the struct — and WITH-NAN-GUARD turned the resulting type error
   into NaN, so log10, sqrt, exp, log, sin and pow all answered NaN for
   a decimal operand while integer and double were right (found
   2026-09-09 by an independent oracle over a stylesheet, not by the
   engine's own differential). The NUMBERP pre-checks missed the struct
   the same way: math:log(xs:decimal(0)) gave NaN where -INF is due."
  (if (xpath-decimal-p x) (xpath-decimal-value x) x))

(defun xnum-double-operand (x)
  "The operand of a math:* function as the xs:double its signature takes:
   XNUM-REAL-OPERAND's real, a rational (xs:integer, xs:decimal) promoted
   by PROMOTE-TO-FLOAT — the engine's rounding, :+INF / :-INF past the
   range, which each function's own infinity arms then answer (internal record of 2026-12-08,
   decision of 2026-12-08: `math:sqrt' of a 400-digit integer is INF)."
  (let ((r (xnum-real-operand x)))
    (if (rationalp r) (promote-to-float r 'double-float) r)))

(defun xnum-sqrt (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((nan-p x) :nan)
          ((eq x :+inf) :+inf)
          ((and (numberp x) (minusp x)) :nan)
          (t (with-nan-guard (x) (cl:sqrt (coerce x 'double-float)))))))

(defun xnum-exp (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((nan-p x) :nan)
          ((eq x :+inf) :+inf)
          ((eq x :-inf) 0.0d0)
          (t (with-nan-guard (x) (cl:exp (coerce x 'double-float)))))))

(defun xnum-log (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((nan-p x) :nan)
          ((and (numberp x) (minusp x)) :nan)
          ((and (numberp x) (zerop x)) :-inf)
          ((eq x :+inf) :+inf)
          (t (with-nan-guard (x) (cl:log (coerce x 'double-float)))))))

(defun integer-valued-p (y)
  "True if Y is an integer or a float with integer value (e.g., 2.0d0)."
  (or (integerp y)
      (and (floatp y) (= y (cl:round y)))))

(defun odd-integer-valued-p (y)
  "True if Y is an odd integer value (including float like 3.0d0)."
  (and (integer-valued-p y) (oddp (cl:round y))))

(defun negative-zero-p (x)
  "True if X is negative zero."
  (and (numberp x) (zerop x) (floatp x) (minusp (float-sign x))))

(defun pow-of-infinite-base (x y)
  "XNUM-POW's infinite base X (:+INF / :-INF) to a non-zero, non-NaN exponent
   Y, IEEE 754-2008 §9.2.1: pow(+∞, y) is +∞ for y > 0, +0 for y < 0;
   pow(−∞, y) is pow(−0, −y) — −∞ / −0 for an odd integer y, +∞ / +0
   otherwise. XNUM-POW's own two arms until internal record of 2026-12-08 moved them here, to
   keep its complexity under the ratchet when the finite-base arm joined."
  (if (eq x :+inf)
      (if (positive-p y) :+inf 0.0d0)
      (cond ((and (negative-p y) (odd-integer-valued-p y)) -0.0d0)
            ((negative-p y) 0.0d0)
            ((odd-integer-valued-p y) :-inf)
            (t :+inf))))

(defun pow-at-infinity (x y)
  "IEEE 754-2008 §9.2.1's pow of a finite base X — neither zero nor ±1, which
   XNUM-POW answers before — to an infinite exponent Y (:+INF / :-INF):
     pow(x, +∞) = +∞ for |x| > 1, +0 for |x| < 1
     pow(x, −∞) = +0 for |x| > 1, +∞ for |x| < 1
   F&O 3.1 §4.8.6 (math:pow) defers to IEEE's pow; its own examples at the
   infinities, (±1)^±INF = 1, are IEEE's too (decision of 2026-12-08, internal record of 2026-12-08)."
  (if (eq (> (abs x) 1) (eq y :+inf)) :+inf 0.0d0))

(defun xnum-pow (x y)
  "IEEE 754 pow with XPath/IEEE special cases.
   Key rules:
     x^0 = 1 (even NaN^0 = 1)
     1^y = 1 (even 1^NaN = 1)
     (-x)^n where n is integer-valued → computed normally
     (-0)^negative-odd → -INF
     (-0)^negative-even → +INF
   Both operands pass XNUM-REAL-OPERAND first: an xs:decimal in either
   position is the XPATH-DECIMAL struct, which every NUMBERP door below
   and the final COERCE would otherwise miss."
  (let ((x (xnum-double-operand x))
        (y (xnum-double-operand y)))
    (cond ((null x) nil)
          ;; y=0: ALWAYS 1, even for NaN base (IEEE 754-2008 pow rule)
          ((and (numberp y) (zerop y)) 1.0d0)
          ;; x=1: ALWAYS 1, even for NaN exponent (IEEE 754-2008 pow rule)
          ((and (numberp x) (= x 1.0d0)) 1.0d0)
          ;; Now NaN propagates
          ((or (nan-p x) (nan-p y)) :nan)
          ;; (-1)^±INF = 1
          ((and (numberp x) (= x -1.0d0) (infinite-p y)) 1.0d0)
          ;; 0^negative → ±INF (sign depends on oddness and sign of zero)
          ((and (numberp x) (zerop x) (negative-p y))
           (cond
             ;; -0 ^ negative-odd-integer → -INF
             ((and (negative-zero-p x) (odd-integer-valued-p y)) :-inf)
             ;; -0 ^ negative-non-odd → +INF
             ((negative-zero-p x) :+inf)
             ;; +0 ^ negative → +INF
             (t :+inf)))
          ;; 0^positive = ±0
          ((and (numberp x) (zerop x) (positive-p y))
           (if (and (negative-zero-p x) (odd-integer-valued-p y))
               -0.0d0
               0.0d0))
          ;; ±INF to a non-zero exponent
          ((infinite-p x) (pow-of-infinite-base x y))
          ;; a finite base to ±INF (IEEE 754-2008 §9.2.1; internal record of 2026-12-08)
          ((infinite-p y) (pow-at-infinity x y))
          ;; Negative base with non-integer-valued exponent = NaN
          ((and (numberp x) (minusp x) (numberp y) (not (integer-valued-p y)))
           :nan)
          ;; Negative base with integer-valued exponent — compute normally
          ;; (-x)^n = sign * |x|^|n| for positive n, 1/(sign * |x|^|n|) for negative
          ((and (numberp x) (minusp x) (numberp y) (integer-valued-p y))
           (let ((n (cl:round y)))
             ;; an overflow is ±INF (WITH-HOST-FLOAT; internal record of 2026-12-09), not NaN
             (handler-case
                 (with-host-float
                   (let ((magnitude (cl:expt (coerce (cl:abs x) 'double-float)
                                             (coerce (cl:abs n) 'double-float)))
                         (sign (if (oddp n) -1.0d0 1.0d0)))
                     (if (minusp n)
                         (/ sign magnitude)
                         (* sign magnitude))))
               (error () :nan))))
          (t (with-nan-guard (x y)
               (cl:expt (coerce x 'double-float) (coerce y 'double-float)))))))

(defun xnum-sin (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((or (nan-p x) (infinite-p x)) :nan)
          (t (with-nan-guard (x) (cl:sin (coerce x 'double-float)))))))

(defun xnum-cos (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((or (nan-p x) (infinite-p x)) :nan)
          (t (with-nan-guard (x) (cl:cos (coerce x 'double-float)))))))

(defun xnum-tan (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((or (nan-p x) (infinite-p x)) :nan)
          (t (with-nan-guard (x) (cl:tan (coerce x 'double-float)))))))

(defun xnum-asin (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((nan-p x) :nan)
          ((and (numberp x) (> (abs x) 1.0d0)) :nan)
          (t (with-nan-guard (x) (cl:asin (coerce x 'double-float)))))))

(defun xnum-acos (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((nan-p x) :nan)
          ((and (numberp x) (> (abs x) 1.0d0)) :nan)
          (t (with-nan-guard (x) (cl:acos (coerce x 'double-float)))))))

(defun xnum-atan (x)
  (let ((x (xnum-double-operand x)))
    (cond ((null x) nil)
          ((nan-p x) :nan)
          ((eq x :+inf) (/ pi 2.0d0))
          ((eq x :-inf) (/ pi -2.0d0))
          (t (with-nan-guard (x) (cl:atan (coerce x 'double-float)))))))

(defun atan2-at-infinity (y x)
  "IEEE 754-2008 §9.2.1's atan2 when Y or X is infinite (:+INF / :-INF), the
   other a double:
     atan2(±∞, +∞) = ±π/4     atan2(±∞, −∞) = ±3π/4    atan2(±∞, x) = ±π/2
     atan2(±y, +∞) = ±0       atan2(±y, −∞) = ±π       (y finite, zero too)
   Each row is the angle of the unit square's point: an infinity is ±1, the
   finite operand a zero of its own sign, and the host's two-argument ATAN —
   which answers the signed zeros' rows already (F&O 3.1 §4.8.14's examples)
   — gives the angle. F&O defers to IEEE's atan2 (decision of 2026-12-08, internal record of 2026-12-08)."
  (flet ((unit (v)
           (case v
             (:+inf 1.0d0)
             (:-inf -1.0d0)
             (t (float-sign (coerce v 'double-float) 0.0d0)))))
    (cl:atan (unit y) (unit x))))

(defun xnum-atan2 (y x)
  (let ((y (xnum-double-operand y))
        (x (xnum-double-operand x)))
    (cond ((or (nan-p y) (nan-p x)) :nan)
          ((or (infinite-p y) (infinite-p x)) (atan2-at-infinity y x))
          (t (with-nan-guard (y x)
               (cl:atan (coerce y 'double-float)
                        (coerce x 'double-float)))))))
