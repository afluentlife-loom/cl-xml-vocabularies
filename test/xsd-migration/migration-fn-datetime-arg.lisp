;;;; migration-fn-datetime-arg.lisp — bite 9 of migration #4.
;;;;
;;;; Cohort: xs:dateTime? accessor functions. Sibling of bites 7
;;;; (:date) and 8 (:time); seven functions sharing the same
;;;; xs:dateTime? signature.
;;;;
;;;;   fn:year-from-dateTime($arg as xs:dateTime?)    → xs:integer?
;;;;   fn:month-from-dateTime($arg as xs:dateTime?)   → xs:integer?
;;;;   fn:day-from-dateTime($arg as xs:dateTime?)     → xs:integer?
;;;;   fn:hours-from-dateTime($arg as xs:dateTime?)   → xs:integer?
;;;;   fn:minutes-from-dateTime($arg as xs:dateTime?) → xs:integer?
;;;;   fn:seconds-from-dateTime($arg as xs:dateTime?) → xs:decimal?
;;;;   fn:timezone-from-dateTime($arg as xs:dateTime?) → xs:dayTimeDuration?
;;;;
;;;; Convention table reaches 9 keywords. Bite 10 (xs:duration?
;;;; family) is the trigger for convention-table refactor to
;;;; (:atomic xs-type) tuple shape.
;;;;
;;;; Cross-family rejection per spec: xs:date is NOT xs:dateTime;
;;;; xs:time is NOT xs:dateTime. Pre-migration ETYPECASE was
;;;; permissive in both directions (year-from-dateTime accepted
;;;; xs:date; hours-from-dateTime accepted xs:time).

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-datetime-arg-contract*
  '(;; ============================================================
    ;; A. PRESERVED — valid xs:dateTime + empty inputs
    ;; ============================================================
    (:input ("fn:year-from-dateTime(xs:dateTime('2024-01-15T10:30:45'))")
     :values (:ok 2024))
    (:input ("fn:month-from-dateTime(xs:dateTime('2024-03-15T00:00:00'))")
     :values (:ok 3))
    (:input ("fn:day-from-dateTime(xs:dateTime('2024-01-25T00:00:00'))")
     :values (:ok 25))
    (:input ("fn:hours-from-dateTime(xs:dateTime('2024-01-15T10:30:45'))")
     :values (:ok 10))
    (:input ("fn:minutes-from-dateTime(xs:dateTime('2024-01-15T10:30:45'))")
     :values (:ok 30))
    (:input ("fn:year-from-dateTime(())")
     :values (:ok nil))

    ;; ============================================================
    ;; B. CHANGES — cross-family input (xs:date or xs:time)
    ;; ============================================================
    (:input ("fn:year-from-dateTime(xs:date('2024-01-15'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 2024)
     :bug "xs:date is NOT xs:dateTime per spec; impl silently accepts via ETYPECASE")
    (:input ("fn:hours-from-dateTime(xs:time('14:30:00'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 14)
     :bug "xs:time accepted where xs:dateTime expected; cross-family permissiveness")
    (:input ("fn:month-from-dateTime(xs:date('2024-03-15'))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok 3)
     :bug "cross-family: xs:date accepted")

    ;; ============================================================
    ;; C. CHANGES — non-datetime atomic types: wrong-msg → clean
    ;; ============================================================
    (:input ("fn:year-from-dateTime(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer arg currently errors with 'fell through ETYPECASE'")
    (:input ("fn:hours-from-dateTime('2024-01-15T10:30:45')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "raw xs:string (unparsed) currently errors with wrong-msg")
    (:input ("fn:year-from-dateTime(true())")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "boolean arg currently errors with wrong-msg")))

(defun run-fn-datetime-arg-migration (&key (mode :strict))
  "Run the xs:dateTime? accessor cohort pinning case set."
  (run-case-set "fn-datetime-arg"
                #'probe-xpath-expr
                *fn-datetime-arg-contract*
                :mode mode))
