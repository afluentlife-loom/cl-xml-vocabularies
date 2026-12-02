;;;; migration-fn-duration-arg.lisp — bite 10 of migration #4.
;;;;
;;;; Cohort: xs:duration? accessor functions. Six functions; all
;;;; take the parent xs:duration? type per F&O spec (subtypes
;;;; xs:yearMonthDuration and xs:dayTimeDuration also accepted via
;;;; the type hierarchy — they ARE xs:duration per spec, so the
;;;; broader convention applies).
;;;;
;;;;   fn:years-from-duration($arg as xs:duration?)   → xs:integer?
;;;;   fn:months-from-duration($arg as xs:duration?)  → xs:integer?
;;;;   fn:days-from-duration($arg as xs:duration?)    → xs:integer?
;;;;   fn:hours-from-duration($arg as xs:duration?)   → xs:integer?
;;;;   fn:minutes-from-duration($arg as xs:duration?) → xs:integer?
;;;;   fn:seconds-from-duration($arg as xs:duration?) → xs:decimal?
;;;;
;;;; Subtype tolerance per spec: when fn:years-from-duration is
;;;; called with xs:dayTimeDuration, the year component is absent
;;;; from that subtype's value space, so the function returns 0.
;;;; Pre- and post-migration both honour this; the impl already
;;;; uses CLOS inheritance (xpath-year-month-duration and
;;;; xpath-day-time-duration are subclasses of xpath-duration) for
;;;; correct dispatch.
;;;;
;;;; Migration shape: pure message-quality improvement. Non-duration
;;;; arguments errored pre-migration with "no applicable method"
;;;; (the impl's generic-function dispatch failure); post-migration
;;;; raise clean XPTY0004 via coerce-duration-arg. No silent-coerce
;;;; or cross-family permissiveness existed for this cohort —
;;;; reconnaissance confirmed the impl + spec already aligned on
;;;; correctness; only error-message form was off.
;;;;
;;;; Convention table reaches 10 keywords with this bite. The
;;;; convention-table refactor to (:atomic xs-type) tuple shape is
;;;; now load-bearing; bite 11 (adjust-*-to-timezone family with
;;;; xs:dayTimeDuration second arg) likely triggers it.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-duration-arg-contract*
  '(;; ============================================================
    ;; A. PRESERVED — all three duration subtypes accepted; spec-
    ;;    correct subtype-cross-component returns 0
    ;; ============================================================
    (:input ("fn:years-from-duration(xs:duration('P3Y6M'))")          :values (:ok 3))
    (:input ("fn:years-from-duration(xs:yearMonthDuration('P3Y6M'))") :values (:ok 3))
    (:input ("fn:days-from-duration(xs:duration('P5DT12H'))")         :values (:ok 5))
    (:input ("fn:days-from-duration(xs:dayTimeDuration('P5DT12H'))")  :values (:ok 5))
    ;; Cross-subtype returns 0 (component absent in subtype's value space)
    (:input ("fn:years-from-duration(xs:dayTimeDuration('P5D'))")     :values (:ok 0))
    (:input ("fn:days-from-duration(xs:yearMonthDuration('P3Y'))")    :values (:ok 0))
    ;; Empty
    (:input ("fn:years-from-duration(())")                            :values (:ok nil))

    ;; ============================================================
    ;; B. CHANGES — non-duration types: wrong-msg → clean XPTY0004
    ;; ============================================================
    (:input ("fn:days-from-duration(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer arg currently errors with 'no applicable method' (GF dispatch failure)")
    (:input ("fn:years-from-duration('P3Y')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "raw xs:string (unparsed) currently errors with wrong-msg")
    (:input ("fn:days-from-duration(xs:date('2024-01-15'))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "xs:date is not a duration; currently 'no applicable method'")
    (:input ("fn:days-from-duration(xs:dateTime('2024-01-15T00:00:00'))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "xs:dateTime is not a duration; currently 'no applicable method'")
    (:input ("fn:hours-from-duration(true())")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "boolean is not a duration; currently 'no applicable method'")))

(defun run-fn-duration-arg-migration (&key (mode :strict))
  "Run the xs:duration? accessor cohort pinning case set."
  (run-case-set "fn-duration-arg"
                #'probe-xpath-expr
                *fn-duration-arg-contract*
                :mode mode))
