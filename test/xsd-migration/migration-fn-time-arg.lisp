;;;; migration-fn-time-arg.lisp — bite 8 of migration #4.
;;;;
;;;; Cohort: xs:time? accessor functions. Mechanical extension of
;;;; bite 7's :date convention pattern with a sibling :time
;;;; convention.
;;;;
;;;;   fn:hours-from-time($arg as xs:time?)    → xs:integer?
;;;;   fn:minutes-from-time($arg as xs:time?)  → xs:integer?
;;;;   fn:seconds-from-time($arg as xs:time?)  → xs:decimal?
;;;;   fn:timezone-from-time($arg as xs:time?) → xs:dayTimeDuration?
;;;;
;;;; Same shape as bite 7 (xs:date? accessors). Convention table
;;;; reaches 8 keywords. Two more bites (xs:dateTime?, xs:duration?
;;;; families) before the keyword count crosses the refactor
;;;; trigger; convention-table (:atomic xs-type) tuple refactor
;;;; remains filed for when bite 10 confirms the count.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-time-arg-contract*
  '(;; ============================================================
    ;; A. PRESERVED — valid xs:time + empty inputs
    ;; ============================================================
    (:input ("fn:hours-from-time(xs:time('14:30:45'))")    :values (:ok 14))
    (:input ("fn:minutes-from-time(xs:time('14:30:45'))")  :values (:ok 30))
    (:input ("fn:hours-from-time(())")                     :values (:ok nil))

    ;; ============================================================
    ;; B. CHANGES — cross-family input (xs:dateTime) currently
    ;;    silently works; spec says XPTY0004
    ;; ============================================================
    (:input ("fn:hours-from-time(xs:dateTime('2024-01-15T14:30:45'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 14)
     :bug "xs:dateTime is NOT xs:time per spec; impl silently accepts via ETYPECASE")
    (:input ("fn:minutes-from-time(xs:dateTime('2024-01-15T14:30:45'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 30)
     :bug "cross-family: dateTime accepted where time expected")

    ;; ============================================================
    ;; C. CHANGES — non-time atomic types: wrong-msg → clean XPTY0004
    ;; ============================================================
    (:input ("fn:hours-from-time(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer arg currently errors with 'fell through ETYPECASE'")
    (:input ("fn:hours-from-time('14:30:45')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "raw xs:string (unparsed) currently errors with wrong-msg")
    (:input ("fn:hours-from-time(xs:date('2024-01-15'))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "cross-family: xs:date currently errors with wrong-msg too")))

(defun run-fn-time-arg-migration (&key (mode :strict))
  "Run the xs:time? accessor cohort pinning case set."
  (run-case-set "fn-time-arg"
                #'probe-xpath-expr
                *fn-time-arg-contract*
                :mode mode))
