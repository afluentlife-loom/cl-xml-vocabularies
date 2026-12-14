;;;; functions.lisp — XPath math function implementations.
;;;;
;;;; Delegates to xnum for IEEE 754 safe arithmetic.

(in-package #:cl-xml-vocabularies/math)

(defun math:|pi| ()    (coerce cl:pi 'double-float))
(defun math:|exp| (x)  (xn:xnum-exp x))
(defun math:|exp10| (x)
  (let ((x (xn:xnum-double-operand x)))
    (cond ((null x) nil)
          ((xn:nan-p x) xn:+nan+)
          ((eq x xn:+positive-infinity+) xn:+positive-infinity+)
          ((eq x xn:+negative-infinity+) 0.0d0)
          (t (xn:xnum-pow 10.0d0 x)))))
(defun math:|log| (x)   (xn:xnum-log x))

(defun %base-10-log (x)
  "The base-10 logarithm of the positive double X, correctly rounded at
   the powers of ten: the C library's log10, the IEEE 754-2008 operation
   F&O 3.1 §4.8.5 names, reached through SBCL's own binding of it
   (SB-KERNEL:%LOG10, exported — the engine already calls exported
   SB-KERNEL internals, %VECTOR-RAW-BITS in the scaffold). A quotient of
   natural logs, CL:LOG with base 10 included, rounds twice and misses by
   the last bit: (log 1d3 10) is 2.9999999999999996d0, (log 1d15 10)
   14.999999999999998d0, (log 0.1d0 10) -0.9999999999999998d0; the libm
   function answers 3, 15 and -1 (measured 2026-10-11, SBCL 2.6.9 on
   macOS/arm64). Every Lisp asks the host layer (internal record of 2026-12-12): Clozure CL's
   backend binds the same libm function (CCL:EXTERNAL-CALL), and the
   quotient it was given here missed QT3's fo-test-math-log10-003..005 on CCL
   (3.0e0, -3.0e0, 0.3010299956639812e0); SBCL reads the form it read."
  (host:%log10 x))

(defun math:|log10| (x)
  "F&O 3.1 §4.8.5 math:log10: `the base-10 logarithm of $arg, as defined
   in the [IEEE 754-2008] specification of the log10 function applied to
   64-bit binary floating point values' — %BASE-10-LOG. Until 2026-10-08
   it was CL:LOG with base 10, a quotient of natural logs, so
   `math:log10(1.0e3)' was 2.9999999999999996 where the REC's own example
   returns 3.0e0, and `math:log10(2)' missed its 0.3010299956639812e0 by
   the last bit (gap report lead L6)."
  ;; An xs:decimal operand is the XPATH-DECIMAL struct; promote it
  ;; before the NUMBERP door and the COERCE, as the xnum wrappers do.
  (let ((x (xn:xnum-double-operand x)))
    (cond ((null x) nil)
          ((xn:nan-p x) xn:+nan+)
          ((and (numberp x) (minusp x)) xn:+nan+)
          ((and (numberp x) (zerop x)) xn:+negative-infinity+)
          ((eq x xn:+positive-infinity+) xn:+positive-infinity+)
          (t (handler-case (xn:with-host-float (%base-10-log (coerce x 'double-float)))
               (error () xn:+nan+))))))
(defun math:|pow| (x y) (xn:xnum-pow x y))
(defun math:|sqrt| (x)  (xn:xnum-sqrt x))
(defun math:|sin| (x)   (xn:xnum-sin x))
(defun math:|cos| (x)   (xn:xnum-cos x))
(defun math:|tan| (x)   (xn:xnum-tan x))
(defun math:|asin| (x)  (xn:xnum-asin x))
(defun math:|acos| (x)  (xn:xnum-acos x))
(defun math:|atan| (x)  (xn:xnum-atan x))
(defun math:|atan2| (y x) (xn:xnum-atan2 y x))

;;; --- F&O 4.0 additions (first slice, 2026-09-21) --------------------
;;;
;;; math:e and the three hyperbolic functions are new in F&O 4.0 (spec:fn-40#func-math-e “math:e”,
;;; §4.10.8, §4.10.15, §4.10.18). They are in the type-system-free
;;; slice because every type they declare — xs:double and xs:double? —
;;; the 3.1 table already uses; the whole of the 4.0 delta here is the
;;; four names.
;;;
;;; ONE PATTERN, THREE TIMES, because the REC states it three times:
;;; the empty sequence in, the empty sequence out; NaN in, NaN out; and
;;; the infinities get an answer each function names for itself. The
;;; xnum wrappers around them exist so that this file never sees a CL
;;; float where the engine has a keyword.

(defun math:|e| ()
  "math:e() as xs:double  (spec:fn-40#func-math-e “math:e”)

   The REC does not say `an approximation to e'; it says the returned
   value is the xs:double `whose lexical representation is
   2.718281828459045e0'. So the constant is written as that literal.

   AND THE REASON IS PROVENANCE, NOT PRECISION — which was measured
   rather than assumed, because the first version of this docstring
   asserted the two could differ in the last bit. On SBCL they do not:
   (exp 1.0d0) is BIT-IDENTICAL to this literal, so a falsification
   that swapped one for the other could not be seen by any cell, and
   the suite correctly stayed green. What the literal buys is that the
   value in the code is the value in the specification, checkable by
   reading; what (exp 1.0d0) would buy is a value that happens to
   agree on this implementation of exp."
  2.718281828459045d0)

(defun math:|sinh| (x)
  "math:sinh($value as xs:double?) as xs:double?  (spec:fn-40#func-math-sinh “math:sinh”)

   Empty in, empty out. NaN in, NaN out. Positive or negative zero
   returns $value — which CL's SINH already gives, signed zero and
   all. Positive or negative INFINITY returns the same infinity: the
   Rules say `the result is the hyperbolic sine of $value as defined in
   the [IEEE 754-2019] specification of the sinh function', and IEEE's
   sinh(±INF) is ±INF. The draft's Notes say `If $value is positive or
   negative infinity, or NaN, the result is NaN', which is what this
   answered until 2026-10-28 (QT4 math-sinh-008/-009 expect INF and
   -INF; internal record of 2026-10-28 S9); spec:fn-40#id-function-signatures-notes “Notes”: `Where the proforma
   includes a section headed Notes, these are non-normative', so the
   Rules decide. cosh (+INF either way) and tanh (±1) agree with IEEE
   and with their notes alike."
  (let ((x (xn:xnum-double-operand x)))
    (cond ((null x) nil)
          ((xn:nan-p x) xn:+nan+)
          ((eq x xn:+positive-infinity+) xn:+positive-infinity+)
          ((eq x xn:+negative-infinity+) xn:+negative-infinity+)
          ;; The REC defers overflow to F&O 3.1 §4.2, which is this engine's
          ;; infinity: XN:WITH-HOST-FLOAT's, not a caught trap (internal record of 2026-12-09).
          (t (handler-case (xn:with-host-float (cl:sinh (coerce x 'double-float)))
               (error () xn:+nan+))))))

(defun math:|cosh| (x)
  "math:cosh($value as xs:double?) as xs:double?  (spec:fn-40#func-math-cosh “math:cosh”)

   Empty in, empty out. NaN in, NaN out. EITHER infinity returns +INF,
   not NaN — cosh is even, which is the whole of the difference from
   sinh above. Zero of either sign returns 1."
  (let ((x (xn:xnum-double-operand x)))
    (cond ((null x) nil)
          ((xn:nan-p x) xn:+nan+)
          ((eq x xn:+positive-infinity+) xn:+positive-infinity+)
          ((eq x xn:+negative-infinity+) xn:+positive-infinity+)
          (t (handler-case (xn:with-host-float (cl:cosh (coerce x 'double-float)))
               (error () xn:+nan+))))))

(defun math:|tanh| (x)
  "math:tanh($value as xs:double?) as xs:double?  (spec:fn-40#func-math-tanh “math:tanh”)

   Empty in, empty out. NaN in, NaN out. The infinities SATURATE
   rather than returning NaN: +INF gives +1.0 and -INF gives -1.0, and
   every other result is inside that range."
  (let ((x (xn:xnum-double-operand x)))
    (cond ((null x) nil)
          ((xn:nan-p x) xn:+nan+)
          ((eq x xn:+positive-infinity+) 1.0d0)
          ((eq x xn:+negative-infinity+) -1.0d0)
          (t (handler-case (xn:with-host-float (cl:tanh (coerce x 'double-float)))
               (error () xn:+nan+))))))
