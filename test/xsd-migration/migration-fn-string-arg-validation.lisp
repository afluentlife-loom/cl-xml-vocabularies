;;;; migration-fn-string-arg-validation.lisp — pinning test for the
;;;; first bite of migration #4 (function-arg coercion).
;;;;
;;;; Migration target: F&O functions whose declared parameter type
;;;; is xs:string?, currently silently accepting non-string atomic
;;;; inputs via downstream val-to-string conversion. Spec: XPTY0004.
;;;;
;;;; Bite scope (first cut, three functions):
;;;;
;;;;   fn:string-length($arg as xs:string?) as xs:integer?
;;;;   fn:upper-case($arg as xs:string?) as xs:string
;;;;   fn:lower-case($arg as xs:string?) as xs:string
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   fn:string-length(42)        → 2 (silent val-to-string)
;;;;   fn:string-length('hello')   → 5 (correct)
;;;;   fn:upper-case(42)           → ERROR but wrong message
;;;;                                 ("42 is not a string designator")
;;;;   fn:upper-case('hello')      → 'HELLO' (correct)
;;;;   fn:lower-case(42)           → ERROR similar
;;;;
;;;; Post-migration:
;;;;
;;;;   Non-string atomic inputs raise XPTY0004; string and node
;;;;   inputs preserved (node atomizes to its string-value).
;;;;
;;;; Migration discipline note: this is the first bite of a multi-
;;;; bite thread. After ship, run QT3 implemented sweep to measure
;;;; conformance delta. If significant regression appears, back
;;;; out and reshape; otherwise expand to the next batch of string-
;;;; arg functions (ends-with, starts-with, contains, substring-*,
;;;; etc.). The "scope from observed reality" pattern.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defun probe-xpath-expr (input)
  "INPUT is (XPATH-EXPR-STRING). Run via evaluate-xpath; return
   normalised tuple (:ok value) or (:error code-or-nil). The
   third value carries the structured error code (e.g.,
   :XPTY0004) when the condition is xpath-evaluation-error
   with a code slot populated; NIL for untyped errors. Lets
   pinning cases assert error-code-precise contracts —
   migration #4's bite 1 and beyond can pin (:error :XPTY0004)
   instead of just (:error nil).

   Backwards-compatible: existing cases that assert
   (:error nil) still pass when the error has no code; cases
   that DO want code-precision use (:error :XPTY0004)."
  (destructuring-bind (expr) input
    (handler-case
        (let ((r (cl-xml-vocabularies/eval:evaluate-xpath expr)))
          (values :ok r))
      (cl-xml-vocabularies/eval:xpath-evaluation-error (c)
        (values :error
                (cl-xml-vocabularies/eval:xpath-error-code c)))
      (error () (values :error nil)))))

(defparameter *fn-string-arg-validation-contract*
  '(;; ============================================================
    ;; A. PRESERVED — string + node inputs work today, must stay.
    ;; ============================================================
    ;; fn:string-length
    (:input ("fn:string-length('hello')")        :values (:ok 5))
    (:input ("fn:string-length('')")             :values (:ok 0))
    (:input ("fn:string-length(())")             :values (:ok 0))    ; empty seq
    ;; fn:upper-case
    (:input ("fn:upper-case('hello')")           :values (:ok "HELLO"))
    (:input ("fn:upper-case('')")                :values (:ok ""))
    ;; fn:lower-case
    (:input ("fn:lower-case('HELLO')")           :values (:ok "hello"))
    (:input ("fn:lower-case('')")                :values (:ok ""))

    ;; ============================================================
    ;; B. CHANGES — non-string atomic inputs currently accepted
    ;;    silently; post-migration raise XPTY0004.
    ;; ============================================================
    ;; fn:string-length on integer
    (:input ("fn:string-length(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 2)
     :bug "silent val-to-string accepts integer; spec requires XPTY0004")
    (:input ("fn:string-length(3.14)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 4)
     :bug "silent val-to-string accepts double")
    (:input ("fn:string-length(true())")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 4)
     :bug "silent val-to-string accepts boolean")
    ;; fn:upper-case on integer (currently errors but wrong message)
    (:input ("fn:upper-case(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "wrong error message — 'not a string designator' instead of XPTY0004")
    ;; fn:lower-case on integer (currently errors but wrong message)
    (:input ("fn:lower-case(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "wrong error message")
    ;; fn:string-length on typed-value-wrapped integer
    (:input ("fn:string-length(xs:int(42))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 2)
     :bug "silent val-to-string also unwraps typed-values")))

(defun run-fn-string-arg-validation-migration (&key (mode :strict))
  "Run the fn:string-length / fn:upper-case / fn:lower-case
   string-arg validation pinning case set in MODE."
  (run-case-set "fn-string-arg-validation"
                #'probe-xpath-expr
                *fn-string-arg-validation-contract*
                :mode mode))
