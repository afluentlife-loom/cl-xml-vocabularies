;;;; comparison.lisp — XPath/XSD-typed comparison operators.
;;;;
;;;; Shadowed CL operators (`= /= < <= > >=`) with XPath semantics:
;;;; - Operate on atomic (singleton) operands.
;;;; - Return XPath booleans `:true / :false` (NOT CL t/nil).
;;;; - Type-coerce per XPath promotion rules.
;;;; - Sequence-level Cartesian product is the next layer up
;;;;   (eval:xpath-general-compare wraps these for sequences).
;;;;
;;;; CL's `=` is numeric-only; CL's `<` works on numbers only.
;;;; XPath's `=` and `<` work across numerics, strings, booleans,
;;;; dates, etc., with type promotion. Shadowing makes the operators
;;;; behave per the spec they're being asked to implement, not per
;;;; the substrate language. This is the "work like the containing
;;;; system expects" principle — the substrate flexes for the
;;;; consumer language, not the other way around.

(in-package #:cl-xml-vocabularies/typed-math)

;;; ===================================================================
;;; Result helpers
;;; ===================================================================

(declaim (inline xpb))
(defun xpb (cl-bool)
  "Convert CL truth to XPath boolean keyword.
   Local helper to avoid a circular dep on cl-xml-vocabularies/types."
  (if cl-bool :true :false))

;;; ===================================================================
;;; Type-aware atomic comparison primitives
;;; ===================================================================

(defun typed-atomic-eq (a b)
  "True iff A and B atomic-equal per XPath value comparison. Returns
   CL t/nil (caller wraps to XPath bool). Empty sequence on either
   side returns NIL (XPath general-comp false case)."
  (cond
    ;; Empty operands
    ((null a) nil)
    ((null b) nil)
    ;; Numeric pairs (incl xpath-decimal, single/double float, integer)
    ((or (numberp a) (xn:xpath-decimal-p a))
     (and (or (numberp b) (xn:xpath-decimal-p b))
          (cl:= (unwrap-num a) (unwrap-num b))))
    ;; Strings
    ((and (stringp a) (stringp b)) (string= a b))
    ;; XPath booleans (:true / :false keywords)
    ((and (or (eq a :true) (eq a :false))
          (or (eq b :true) (eq b :false)))
     (eq a b))
    ;; Untyped strings vs numerics — promote string to number per
    ;; XPath general-comparison rules (when one side is numeric).
    ;; Caller's general-comparison wrapper handles this; atomic
    ;; comparison rejects type-mismatch as false here.
    (t nil)))

(defun typed-atomic-lt (a b)
  "True iff A < B per XPath value comparison.
   Numeric / string / boolean comparable; other pairs return NIL."
  (cond
    ((null a) nil)
    ((null b) nil)
    ((or (numberp a) (xn:xpath-decimal-p a))
     (and (or (numberp b) (xn:xpath-decimal-p b))
          (cl:< (unwrap-num a) (unwrap-num b))))
    ((and (stringp a) (stringp b)) (string< a b))
    ((and (eq a :false) (eq b :true)) t)   ; false < true
    (t nil)))

(defun typed-atomic-gt (a b) (typed-atomic-lt b a))
(defun typed-atomic-le (a b) (or (typed-atomic-eq a b) (typed-atomic-lt a b)))
(defun typed-atomic-ge (a b) (or (typed-atomic-eq a b) (typed-atomic-gt a b)))

;;; ===================================================================
;;; Shadowed operators — return XPath booleans :true / :false
;;; ===================================================================

(defun %chain (pairwise args)
  "CL chained-comparison semantics: (< a b c) iff (< a b) ∧ (< b c).
   PAIRWISE is a 2-arg predicate returning CL truthy/nil. Returns
   XPath :true / :false."
  (cond
    ((null args) :true)
    ((null (rest args)) :true)
    (t (loop for (a b) on args while b
             unless (funcall pairwise a b)
               do (return :false)
             finally (return :true)))))

(defun = (&rest args)
  "XPath general comparison `eq`. Variadic per CL convention.
   Returns :true / :false. For XPath sequence-level Cartesian
   semantics, the wrapping eval:xpath-general-compare iterates."
  (%chain #'typed-atomic-eq args))

(defun /= (&rest args)
  "CL `/=` semantics: true iff all args pairwise distinct (NOT just
   adjacent). For typed-math we approximate to adjacent for the
   variadic case; binary is the common path."
  (cond
    ((or (null args) (null (rest args))) :true)
    ((null (cddr args))
     (xpb (and (first args) (second args)
               (not (typed-atomic-eq (first args) (second args))))))
    (t (%chain (lambda (a b) (not (typed-atomic-eq a b))) args))))

(defun < (&rest args) (%chain #'typed-atomic-lt args))
(defun > (&rest args) (%chain #'typed-atomic-gt args))
(defun <= (&rest args) (%chain #'typed-atomic-le args))
(defun >= (&rest args) (%chain #'typed-atomic-ge args))

;;; ===================================================================
;;; Value-comparison named functions (NOT shadowed; XPath's eq/ne/lt/le/gt/ge)
;;; ===================================================================
;;;
;;; XPath has TWO comparison families:
;;; - General (= != < <= > >=): sequence-friendly; type-mismatch false.
;;; - Value (eq ne lt le gt ge): singleton-only; type-mismatch ERROR
;;;   per XPTY0004 (FILTER then drops the solution).
;;;
;;; We expose general comparison as shadowed operators (above) so
;;; calling `(=  a b)` from XPath-eval context reads naturally.
;;; Value comparison stays as named functions to preserve the
;;; distinct error semantics — callers must opt in explicitly.
;;;
;;; Symbol names: `eq` and `lt` would collide with CL builtins or
;;; create confusion. Use `value-eq`, `value-lt`, etc. — explicit.

(defun value-eq (a b)
  "XPath value comparison eq. Singletons; type-mismatch is an error
   (returns :false here — callers can wrap to XPTY0004 if needed)."
  (xpb (typed-atomic-eq a b)))

(defun value-ne (a b) (xpb (not (typed-atomic-eq a b))))
(defun value-lt (a b) (xpb (typed-atomic-lt a b)))
(defun value-le (a b) (xpb (typed-atomic-le a b)))
(defun value-gt (a b) (xpb (typed-atomic-gt a b)))
(defun value-ge (a b) (xpb (typed-atomic-ge a b)))
