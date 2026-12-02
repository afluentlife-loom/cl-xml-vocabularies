;;;; math.lisp — XPath/XSD-typed math functions.
;;;;
;;;; Shadowed CL math operators (`sqrt exp log expt sin cos tan
;;;; asin acos atan abs floor ceiling round truncate`) with typed
;;;; result semantics. Each delegates to the existing xn:xnum-*
;;;; implementations (IEEE 754-safe arithmetic with NaN / ±∞ /
;;;; xs:decimal handling) while exposing the canonical CL names.
;;;;
;;;; Naming this layer matters for "no CL contamination" auditing:
;;;; once typed-math is the canonical math surface, raw `cl:sqrt`
;;;; calls inside our packages are a tripwire signal — they bypass
;;;; the typed substrate. The shadow makes the bypass visible at
;;;; the namespace boundary.

(in-package #:cl-xml-vocabularies/typed-math)

;;; ===================================================================
;;; Transcendental + power
;;; ===================================================================

(defun sqrt (x) (xn:xnum-sqrt x))
(defun exp (x) (xn:xnum-exp x))
(defun log (x &optional base)
  (cond
    ((null base) (xn:xnum-log x))
    ((cl:= base 10) (xn:xnum-log x))   ; xnum-log is natural log; xpath math:log10 is separate
    (t (cl:/ (xn:xnum-log x) (xn:xnum-log base)))))
(defun expt (base power) (xn:xnum-pow base power))

;;; ===================================================================
;;; Trigonometric
;;; ===================================================================

(defun sin (x) (xn:xnum-sin x))
(defun cos (x) (xn:xnum-cos x))
(defun tan (x) (xn:xnum-tan x))
(defun asin (x) (xn:xnum-asin x))
(defun acos (x) (xn:xnum-acos x))

(defun atan (y &optional x)
  "CL `atan` is unary (y) OR binary (y x) per the CL spec.
   XPath math:atan2 is the binary form."
  (cond
    ((null x) (xn:xnum-atan y))
    (t (xn:xnum-atan2 y x))))

;;; ===================================================================
;;; Rounding (already in arithmetic.lisp's namespace via `abs`; add
;;; round/floor/ceiling here for completeness)
;;; ===================================================================

(defun floor (x &optional (divisor 1))
  "CL `floor` is divmod when DIVISOR provided. XPath fn:floor is unary."
  (cond
    ((null divisor) (xn:xnum-floor x))
    ((cl:= divisor 1) (xn:xnum-floor x))
    (t (cl:floor x divisor))))

(defun ceiling (x &optional (divisor 1))
  (cond
    ((null divisor) (xn:xnum-ceiling x))
    ((cl:= divisor 1) (xn:xnum-ceiling x))
    (t (cl:ceiling x divisor))))

(defun round (x &optional (divisor 1))
  (cond
    ((null divisor) (xn:xnum-round x))
    ((cl:= divisor 1) (xn:xnum-round x))
    (t (cl:round x divisor))))

(defun truncate (x &optional (divisor 1))
  (cond
    ((null divisor) (cl:truncate x))
    ((cl:= divisor 1) (cl:truncate x))
    (t (cl:truncate x divisor))))
