;;;; migration-fn-date-arg.lisp — bite 7 of migration #4.
;;;;
;;;; First date/time function family migration. Cohort: xs:date?
;;;; accessor functions, four functions sharing the same parameter
;;;; signature.
;;;;
;;;;   fn:year-from-date($arg as xs:date?) as xs:integer?
;;;;   fn:month-from-date($arg as xs:date?) as xs:integer?
;;;;   fn:day-from-date($arg as xs:date?) as xs:integer?
;;;;   fn:timezone-from-date($arg as xs:date?) as xs:dayTimeDuration?
;;;;
;;;; Architectural step: introduces :date convention keyword.
;;;; Convention table grows to 7 keywords (5 atomic-shape +
;;;; :integer-list + :date). Approaching cohort exhaustion threshold
;;;; (~5-6); future date-family bites (xs:time, xs:dateTime,
;;;; xs:duration) would push to 10-12. Convention-table refactor to
;;;; (:atomic xs:type) tuple shape filed for when keyword count
;;;; clearly demands it.
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   year-from-date(xs:date('2024-01-15'))    → 2024  ✓
;;;;   year-from-date(())                       → ()    ✓
;;;;   year-from-date(xs:dateTime('2024-01-15T10:00:00')) → 2024
;;;;     (cross-family permissive — should be XPTY0004)
;;;;   year-from-date(42)                       → ERROR (wrong-msg
;;;;                                                     "fell through
;;;;                                                     ETYPECASE")
;;;;   year-from-date('2024-01-15')             → ERROR (wrong-msg)
;;;;
;;;; Post-migration:
;;;;   - Cross-family case raises XPTY0004 (spec-correct)
;;;;   - Wrong-message → clean XPTY0004
;;;;   - Valid xs:date inputs preserved

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-date-arg-contract*
  '(;; ============================================================
    ;; A. PRESERVED — valid xs:date + empty inputs
    ;; ============================================================
    (:input ("fn:year-from-date(xs:date('2024-01-15'))")    :values (:ok 2024))
    (:input ("fn:year-from-date(())")                       :values (:ok nil))
    (:input ("fn:month-from-date(xs:date('2024-03-15'))")   :values (:ok 3))
    (:input ("fn:day-from-date(xs:date('2024-01-25'))")     :values (:ok 25))

    ;; ============================================================
    ;; B. CHANGES — cross-family input (xs:dateTime / xs:time / etc.)
    ;;    currently silently works; spec says XPTY0004 because the
    ;;    parameter is xs:date specifically.
    ;; ============================================================
    (:input ("fn:year-from-date(xs:dateTime('2024-01-15T10:00:00'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 2024)
     :bug "xs:dateTime is NOT xs:date per spec; current impl silently accepts via ETYPECASE")
    (:input ("fn:month-from-date(xs:dateTime('2024-03-15T00:00:00'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 3)
     :bug "cross-family: dateTime accepted where date expected")

    ;; ============================================================
    ;; C. CHANGES — non-date atomic types: wrong-msg → clean XPTY0004
    ;; ============================================================
    (:input ("fn:year-from-date(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer arg currently errors with 'fell through ETYPECASE expression'")
    (:input ("fn:year-from-date('2024-01-15')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "xs:string arg (raw, unparsed) currently errors with wrong-msg")
    (:input ("fn:month-from-date(true())")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "boolean arg currently errors with wrong-msg")
    (:input ("fn:day-from-date(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer arg currently errors with wrong-msg")))

(defun run-fn-date-arg-migration (&key (mode :strict))
  "Run the xs:date? accessor cohort pinning case set."
  (run-case-set "fn-date-arg"
                #'probe-xpath-expr
                *fn-date-arg-contract*
                :mode mode))
