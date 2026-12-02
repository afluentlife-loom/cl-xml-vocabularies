;;;; round.lisp — fn:round

(in-package #:cl-xml-vocabularies/fn)

(defun %supported-precision (precision)
  "PRECISION moved into the range of decimal places this engine supports
   for a $precision argument, -300 to 300: the bound fn:round and
   fn:round-half-to-even have kept since 2026-08-23 (%ROUND-HUGE-PRECISION),
   now named once. spec:fn-40#func-divide-decimals “fn:divide-decimals” (fn:divide-decimals): \"There may be
   implementation-defined limits on the precision available. If the
   requested $precision is outside this range, it should be adjusted to
   the nearest value supported by the implementation.\" 300 places is
   more than any numeric literal or double carries in either direction,
   so the adjustment changes no answer an operand of ordinary size can
   tell apart; without it, (EXPT 10 PRECISION) for
   divide-decimals(1.1, 100_000, -100_000_000) builds a hundred-million-
   digit bignum and the call does not return (2026-10-12, QT4
   divide-decimals-018: the whole set timed out)."
  (max -300 (min 300 precision)))

(defun %round-huge-precision (x precision was-decimal)
  "ROUND / ROUND-HALF-TO-EVEN's shared answer once |PRECISION|
   exceeds ~300 digits — far more than any representable numeric
   literal has, in either direction. Computing (EXPT 10 PRECISION)
   directly at this scale is the failure this guards against: SBCL
   raises \"exponent too large to fit into memory\" building a
   ~10^20-digit bignum. Caught by tools/fuzz.lisp 2026-08-23:
   round(1, -100000000000000000000).

   POSITIVE precision: X already carries fewer decimal digits than
   PRECISION asks for, so it comes back UNCHANGED — floats and bare
   (unboxed) integers/rationals pass through as-is, matching the
   ordinary rational branch's own exactness a few lines below in
   each caller; a boxed XPATH-DECIMAL is re-boxed so its type
   survives the round trip through X. SCALE is a FIXNUM slot, so
   PRECISION is clamped into range rather than stored raw — 300 is
   already this guard's own threshold for \"more digits than
   anything real\", so the clamp costs nothing X actually carries.

   NEGATIVE precision: PRECISION names a rounding increment
   (10^-PRECISION) vastly larger than any X this engine represents,
   so the correctly-rounded answer is a ZERO — of X's own type, and
   for a float, X's own SIGN (a value that rounds to zero keeps the
   sign its magnitude came in with, the same rule each caller
   already applies to its own ordinary near-zero case)."
  (cond
    ((minusp precision)
     (cond
       (was-decimal (xn:make-xpath-decimal 0 1))
       ((typep x 'single-float) (if (minusp (float-sign x)) -0.0 0.0))
       ((floatp x) (if (minusp (float-sign x)) -0.0d0 0.0d0))
       (t 0)))
    (was-decimal
     (xn:make-xpath-decimal (if (rationalp x) x (rational x))
                            (max (min precision 300) 1)))
    (t x)))

(defun %round-mode (mode)
  "spec:fn-40#func-round “fn:round”'s $mode as a keyword: NIL (absent, or the empty
   sequence — `(:default-on-empty:)') is the 3.1 rule, :HALF-TO-CEILING.
   The declared type is enum('floor', 'ceiling', 'toward-zero',
   'away-from-zero', 'half-to-floor', 'half-to-ceiling',
   'half-toward-zero', 'half-away-from-zero', 'half-to-even'), which the
   call door checks as xs:string (EVAL::%FN-40-CHECKABLE-TYPE); a string
   outside it fails the declared type here: err:XPTY0004 (QT4
   fn-round-493, `42 => round(-2, \"quarter-back\")')."
  (let* ((m (xt:unwrap mode))
         (known (and (stringp m)
                     (assoc m '(("floor" . :floor) ("ceiling" . :ceiling)
                                ("toward-zero" . :toward-zero)
                                ("away-from-zero" . :away-from-zero)
                                ("half-to-floor" . :half-to-floor)
                                ("half-to-ceiling" . :half-to-ceiling)
                                ("half-toward-zero" . :half-toward-zero)
                                ("half-away-from-zero" . :half-away-from-zero)
                                ("half-to-even" . :half-to-even))
                            :test #'string=))))
    (cond ((null m) :half-to-ceiling)
          (known (cdr known))
          (t (coded-error "err:XPTY0004 — fn:round: $mode ~S is not one of the nine rounding modes" m)))))

(defun %round-scaled (scaled mode)
  "SCALED, an exact rational, rounded to an integer under MODE (a
   %ROUND-MODE keyword) — spec:fn-40#func-round “fn:round”'s table: the four directed
   modes, then the five that differ only on an exact half, where every
   other value goes to the nearest integer. :HALF-TO-CEILING is fn:round's
   3.1 rule (`half toward positive infinity'), the one this function
   answered before 2026-10-12; :HALF-TO-EVEN is CL:ROUND's own."
  (let ((half (= (mod scaled 1) 1/2)))
    (values
     (ecase mode
       (:floor (cl:floor scaled))
       (:ceiling (cl:ceiling scaled))
       (:toward-zero (cl:truncate scaled))
       (:away-from-zero (if (minusp scaled) (cl:floor scaled) (cl:ceiling scaled)))
       (:half-to-floor (if half (cl:floor scaled) (cl:round scaled)))
       (:half-to-ceiling (if half (cl:ceiling scaled) (cl:round scaled)))
       (:half-toward-zero (if half (cl:truncate scaled) (cl:round scaled)))
       (:half-away-from-zero
        (if half
            (if (minusp scaled) (cl:floor scaled) (cl:ceiling scaled))
            (cl:round scaled)))
       (:half-to-even (cl:round scaled))))))

(defun fn:|round| (x &optional (precision 0) mode)
  "fn:round($arg as xs:numeric?, $precision as xs:integer) => xs:numeric?

   Per XPath F&O §4.4.4: result type matches input type. xs:integer
   stays xs:integer, xs:decimal stays xs:decimal (even if rounded
   to whole value), xs:float stays xs:float, xs:double stays xs:double.

   spec:fn-40#func-round “fn:round” (2026-10-12): `$precision as xs:integer?
   (:default-on-empty:) := 0' and a third argument, $mode, choosing the
   rounding rule (%ROUND-MODE, %ROUND-SCALED). Both reach here only under
   a 4.0 host — the 3.1 signature refuses fn:round#3 (XPST0017) and an
   empty $precision (XPTY0004) at the call door, before this runs
   (EVAL::+FN-40-SIGNATURES-ADOPTED+). A |precision| past
   %ROUND-HUGE-PRECISION's bound still answers its 3.1 zero for a
   negative precision, whatever the mode."
  (when (null precision) (setf precision 0))
  ;; Capture xpath-decimal-ness BEFORE unwrap so result preserves
  ;; the type tag per XPath F&O type-preservation rule.
  ;; an xs:decimal in EITHER representation (XN:DECIMAL-P): a bare ratio
  ;; rounded to a whole value came back an xs:integer until 2026-10-04
  (let ((was-decimal (xn:decimal-p x))
        (rounding (%round-mode mode)))
    (when (xn:xpath-decimal-p x) (setf x (xn:xpath-decimal-value x)))
    (when (xt:typed-value-p x)
      (return-from fn:|round|
        (numeric-result-in-argument-type x (fn:|round| (xt:tv-value x) precision mode))))
    (cond
      ((null x) nil)
      ((xn:nan-p x) xn:+nan+)
      ((xn:infinite-p x) x)
      ;; $arg as xs:numeric? is enforced at the conversion boundary
      ;; now (eval::coerce-numeric-arg refuses a non-numeric with a
      ;; coded XPTY0004), so the explicit REALP guard that used to sit
      ;; here — and its twin in fn:substring — are gone. What is left
      ;; below assumes a numeric X, which is what it always wanted.
      ;; Integer-typed input and no precision → integer result
      ((and (integerp x) (zerop precision) (not was-decimal)) x)
      ;; |precision| beyond ~300 digits — see %ROUND-HUGE-PRECISION.
      ;; Without this, a huge PRECISION reaches (EXPT 10 PRECISION)
      ;; in the rational branch below and SBCL runs out of memory
      ;; building the bignum, an uncoded crash rather than an answer.
      ((/= precision (%supported-precision precision))
       (%round-huge-precision x precision was-decimal))
      ;; Rational (xs:decimal) — compute exactly to avoid precision loss
      ((rationalp x)
       (let* ((factor (expt 10 precision))
              (scaled (* x factor))
              ;; XPath round: half toward +infinity, unless a 4.0 $mode
              ;; says otherwise
              (result (%round-scaled scaled rounding))
              (final (/ result factor)))
         (cond
           ;; Re-wrap as xpath-decimal to preserve xs:decimal type
           (was-decimal
            (xn:make-xpath-decimal
             (if (rationalp final) final (rational final))
             (max precision 1)))
           ((and (integerp final) (zerop precision)) final)
           (t final))))
    ;; Float — preserve float type (single or double)
    (t
     ;; X * 10^PRECISION can overflow the double range well inside
     ;; the |precision| <= 300 band the guard above admits:
     ;; round(1.0e300, 10) is 1e310. An overflow here means the
     ;; scaling, not the rounding, failed — PRECISION is positive
     ;; (a negative one shrinks), so X already has fewer fractional
     ;; digits than asked for and is its own answer. The same
     ;; handler ROUND-HALF-TO-EVEN has carried all along; FN:ROUND
     ;; never got it (review of 839f093, 2026-08-23).
     ;;
     ;; The rounding is of X's EXACT value (F&O 3.1 §4.4.4 note:
     ;; "round(35.425e0, 2) … is not 35.43 … but 35.42. This is because
     ;; the xs:double written as 35.425e0 has an exact value equal to
     ;; 35.42499999999…"). Scaling in floating point rounded the product
     ;; first — 2.675e0 × 100 is exactly 267.5 as a double — so
     ;; round(2.675e0, 2) was 2.68 until 2026-09-24 (SaxonJ-HE 13.0 and
     ;; the note: 2.67; probe p37 r26). RATIONAL is that exact value;
     ;; the one conversion back is the only rounding the result takes.
     (handler-case
         (let* ((xd (coerce x 'double-float))
                (factor (expt 10 precision))
                (scaled (* (rational xd) factor))
                (result (%round-scaled scaled rounding))
                (final (coerce (/ result factor) 'double-float)))
           (cond
             ;; Negative zero
             ((and (zerop final) (minusp (float-sign xd)))
              (if (typep x 'single-float) -0.0 -0.0d0))
             ;; Preserve single-float
             ((typep x 'single-float) (coerce final 'single-float))
             ;; Double
             (t (coerce final 'double-float))))
       (floating-point-overflow () x))))))

(defun fn:|round-half-to-even| (x &optional (precision 0))
  "fn:round-half-to-even($arg as xs:numeric?, $precision as xs:integer) => xs:numeric?

   Per XPath F&O §4.4.4 type-preservation: xs:decimal stays xs:decimal.

   spec:fn-40#func-round-half-to-even “fn:round-half-to-even” (2026-10-12): `$precision as xs:integer?
   (:default-on-empty:) := 0' — an empty $precision is 0 under a 4.0
   host; the 3.1 signature refuses it at the call door (XPTY0004)."
  (when (null precision) (setf precision 0))
  ;; an xs:decimal in EITHER representation (XN:DECIMAL-P): a bare ratio
  ;; rounded to a whole value came back an xs:integer until 2026-10-04
  (let ((was-decimal (xn:decimal-p x)))
    (when (xn:xpath-decimal-p x) (setf x (xn:xpath-decimal-value x)))
    (when (xt:typed-value-p x)
      (return-from fn:|round-half-to-even|
        (numeric-result-in-argument-type
         x (fn:|round-half-to-even| (xt:tv-value x) precision))))
    (cond
      ((null x) nil)
      ((xn:nan-p x) xn:+nan+)
      ((xn:infinite-p x) x)
      ((and (integerp x) (zerop precision) (not was-decimal)) x)
      ;; |precision| beyond ~300 digits — see %ROUND-HUGE-PRECISION.
      ;; The previous guard here coerced every non-float X (a bare
      ;; integer, a bare rational, or a boxed xs:decimal) to
      ;; DOUBLE-FLOAT, discarding the exact type F&O SS4.5.3 says
      ;; must survive. Caught by tools/fuzz.lisp 2026-08-23:
      ;; round-half-to-even(2, 9223372036854775807) came back 2.0e0.
      ((/= precision (%supported-precision precision))
       (%round-huge-precision x precision was-decimal))
      ;; EXACT, on the value's rational: CL:ROUND of a rational rounds an
      ;; exact half to EVEN, which is the function. Until 2026-09-25 every
      ;; input went through a DOUBLE scaled in floating point — so a double
      ;; lost its exact value (round-half-to-even(2.45e0, 1) was 2.4; the
      ;; double 2.45e0 is 2.4500000000000001776…, so 2.5, as SaxonJ-HE 13.0
      ;; and F&O 3.1 §4.4.5 say, the same fault fn:round had in step 37),
      ;; and a decimal literal (a bare rational) came back a DOUBLE —
      ;; `round-half-to-even(2.5) instance of xs:decimal' was false. Found
      ;; by the Rust tier's step 39 (probe p41 rhe03/rhe08).
      (t
       (let* ((exact (rational x))
              (factor (expt 10 precision))
              (final (/ (cl:round (* exact factor)) factor))
              (negative (and (floatp x) (minusp (float-sign x)))))
         (cond
           ;; xs:decimal stays xs:decimal (F&O type preservation)
           (was-decimal (xn:make-xpath-decimal final (max precision 1)))
           ((typep x 'single-float)
            (if (and (zerop final) negative) -0.0 (coerce final 'single-float)))
           ((floatp x)
            (handler-case
                (if (and (zerop final) negative) -0.0d0 (coerce final 'double-float))
              (floating-point-overflow () x)))
           ;; an integer stays an integer, a bare rational a rational
           (t final)))))))
