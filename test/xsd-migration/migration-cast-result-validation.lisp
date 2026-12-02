;;;; migration-cast-result-validation.lisp — pinning test for the
;;;; cast-as / castable-as paths through `cast-result-valid-p`.
;;;;
;;;; Migration target: src/eval/eval.lisp `cast-result-valid-p`
;;;; lines ~502-541 — currently checks the post-constructor result
;;;; with integerp / rationalp / stringp / etc., but is BLIND to
;;;; the typed-value wrapping that apply-xs-constructor applies to
;;;; the narrow-integer family. Pre-existing bug: any cast like
;;;; `xs:byte(100) cast as xs:byte` raises FORG0001 because
;;;; (integerp #<xs:BYTE 100>) → nil, so cast-result-valid-p
;;;; rejects the perfectly-valid typed-value.
;;;;
;;;; The bug also propagates to `castable as`, which uses handler-
;;;; case to convert apply-cast-expression's errors to nil — so
;;;; `xs:byte(100) castable as xs:byte` returns :false too.
;;;;
;;;; Migration scope:
;;;;
;;;;   - Unwrap typed-values before the type-check inside
;;;;     cast-result-valid-p. The check is "is the value of the
;;;;     declared type's value-space?" — that question is answered
;;;;     by the unwrapped CL value plus the type tag, not by the
;;;;     wrapped-vs-unwrapped distinction.
;;;;
;;;;   - Out-of-scope this migration: `instance of` / `treat as` use
;;;;     check-item-type / xpath-type-of which have a separate
;;;;     dynamic-type-vs-value-space-membership question. Filed as
;;;;     a follow-up.
;;;;
;;;; Probes against current eval.lisp HEAD (2026-04-27 evening) before
;;;; this migration shipped:
;;;;
;;;;   xs:byte(100) cast as xs:byte
;;;;     → "cast as byte: invalid value #<xs:BYTE 100> (err:FORG0001)"
;;;;   xs:byte(100) castable as xs:byte → :false
;;;;   100 cast as xs:integer → 100  (preserved — bare integer path)
;;;;   100 castable as xs:integer → :true
;;;;
;;;; Migration must flip the typed-value cast cases to :ok / :true
;;;; while preserving the bare-value cases.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defun probe-cast-expression (input)
  "INPUT is (XPATH-EXPRESSION-STRING). Run through evaluate-xpath
   and return (values :ok result) or (values :error nil) tagged
   for value-list comparison."
  (destructuring-bind (expr) input
    (handler-case
        (let ((r (cl-xml-vocabularies/eval:evaluate-xpath expr)))
          (cond
            ((xt:typed-value-p r)
             (values :ok (xt:tv-type r) (xt:tv-value r)))
            (t (values :ok nil r))))
      (error () (values :error nil nil)))))

(defparameter *cast-result-validation-contract*
  '(;; ============================================================
    ;; A. PRESERVED — bare-value casts that work today.
    ;; ============================================================
    (:input ("100 cast as xs:integer")        :values (:ok nil 100))
    (:input ("'100' cast as xs:integer")      :values (:ok nil 100))
    (:input ("100 castable as xs:integer")    :values (:ok nil :true))
    ;; Out-of-range bare values — migration #1 already handles these
    ;; correctly via apply-xs-constructor's range check.
    (:input ("1000 cast as xs:byte")          :values (:error nil nil))
    (:input ("1000 castable as xs:byte")      :values (:ok nil :false))

    ;; ============================================================
    ;; B. CHANGES — narrow-integer casts currently broken.
    ;;    cast-result-valid-p does (integerp result) where result is
    ;;    a typed-value struct. integerp returns nil. FORG0001 fires
    ;;    incorrectly. Bug affects BOTH bare-value-to-narrow-integer
    ;;    casts AND typed-value-to-narrow-integer casts (apply-xs-
    ;;    constructor wraps in both cases).
    ;; ============================================================
    ;; Bare value → narrow integer
    (:input ("100 cast as xs:byte")
     :values        (:ok :byte 100)
     :legacy-values (:error nil nil)
     :bug "(integerp typed-value) → nil; affects bare-value casts too")
    (:input ("100 cast as xs:short")
     :values        (:ok :short 100)
     :legacy-values (:error nil nil)
     :bug "same blindness for short")
    (:input ("100 castable as xs:byte")
     :values        (:ok nil :true)
     :legacy-values (:ok nil :false)
     :bug "castable-as inherits the blindness via handler-case")
    ;; Typed-value → narrow integer
    (:input ("xs:byte(100) cast as xs:byte")
     :values        (:ok :byte 100)
     :legacy-values (:error nil nil)
     :bug "typed-value source — same blindness")
    (:input ("xs:byte(100) castable as xs:byte")
     :values        (:ok nil :true)
     :legacy-values (:ok nil :false)
     :bug "castable-expression-p inherits the typed-value blindness")
    (:input ("xs:short(100) cast as xs:short")
     :values        (:ok :short 100)
     :legacy-values (:error nil nil)
     :bug "same blindness for xs:short")
    (:input ("xs:int(100) cast as xs:int")
     :values        (:ok :int 100)
     :legacy-values (:error nil nil))
    (:input ("xs:positiveInteger(5) cast as xs:positiveInteger")
     :values        (:ok :positiveinteger 5)
     :legacy-values (:error nil nil))
    ;; Cross-type narrow-integer casts — should work both ways
    (:input ("xs:short(100) cast as xs:byte")
     :values        (:ok :byte 100)
     :legacy-values (:error nil nil)
     :bug "downcast through typed-value blindness")
    (:input ("xs:byte(50) cast as xs:short")
     :values        (:ok :short 50)
     :legacy-values (:error nil nil)
     :bug "upcast through typed-value blindness")
    ;; Castable-as on typed-values across types
    (:input ("xs:short(100) castable as xs:byte")
     :values        (:ok nil :true)
     :legacy-values (:ok nil :false)
     :bug "castable-as inherits the cross-type blindness")
    ;; Out-of-range cross-type cast — migration #1 already rejects;
    ;; preserved post-migration-#3.
    (:input ("xs:short(1000) cast as xs:byte")
     :values        (:error nil nil))
    (:input ("xs:short(1000) castable as xs:byte")
     :values        (:ok nil :false))))

(defun run-cast-result-validation-migration (&key (mode :strict))
  "Run the cast-result-valid-p pinning case set in MODE."
  (run-case-set "cast-result-validation"
                #'probe-cast-expression
                *cast-result-validation-contract*
                :mode mode))
