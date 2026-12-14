;;;; floor.lisp — fn:floor as CLOS generic

(in-package #:cl-xml-vocabularies/fn)

(defgeneric fn:|floor| (x)
  (:documentation "fn:floor($arg as xs:numeric?) => xs:numeric?")
  (:method ((x null)) nil)
  (:method ((x integer)) x)
  (:method ((x float))
    (let ((result (cl:floor x)))
      ;; Preserve negative zero: floor(-0.0) = -0.0
      (if (and (zerop result) (minusp (float-sign x)))
          (if (typep x 'single-float) -0.0f0 -0.0d0)
          ;; the engine converts the integer back (internal record of 2026-12-08, decision of 2026-12-08)
          (exact-result-as-float result x))))
  ;; a NON-INTEGER ratio (the integer method above takes the rest) is an
  ;; xs:decimal — its floor must stay one, boxed because it is whole (F&O
  ;; 3.1 §4.4: "if the type of $arg is an instance of type T then the
  ;; result will also be an instance of T"). It returned CL:FLOOR's
  ;; integer until 2026-10-04: `floor(2.5) instance of xs:integer' was true.
  (:method ((x rational)) (xn:make-xpath-decimal (cl:floor x)))
  (:method ((x symbol))
    (cond ((xn:nan-p x) xn:+nan+)
          ((xn:infinite-p x) x)
          (t (error "fn:floor: not numeric: ~S" x))))
  (:method ((x xt:typed-value))
    (numeric-result-in-argument-type x (fn:|floor| (xt:tv-value x))))
  (:method ((x xn:xpath-decimal))
    (xn:make-xpath-decimal (cl:floor (xn:xpath-decimal-value x)))))
