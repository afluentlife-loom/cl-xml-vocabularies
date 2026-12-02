;;;; migration-fn-adjust-timezone.lisp — bite 12 of migration #4.
;;;;
;;;; First post-refactor migration. Demonstrates the bite-11
;;;; convention-table refactor's payoff: adding a new XSD atomic
;;;; type is a 1-line registry entry + per-function convention
;;;; lines; no new keyword, no new helper, no new dispatch arm.
;;;;
;;;; Cohort: adjust-*-to-timezone family. Three functions; each
;;;; takes a date-family arg in position 1 and xs:dayTimeDuration
;;;; in position 2.
;;;;
;;;;   fn:adjust-dateTime-to-timezone($arg as xs:dateTime?,
;;;;                                  $tz as xs:dayTimeDuration?)
;;;;     → xs:dateTime?
;;;;   fn:adjust-date-to-timezone($arg as xs:date?,
;;;;                              $tz as xs:dayTimeDuration?)
;;;;     → xs:date?
;;;;   fn:adjust-time-to-timezone($arg as xs:time?,
;;;;                              $tz as xs:dayTimeDuration?)
;;;;     → xs:time?
;;;;
;;;; New registry entry: :xs-day-time-duration → typep against
;;;; xpath-day-time-duration specifically. Cross-subtype rejection:
;;;; xpath-year-month-duration and xpath-duration are NOT accepted
;;;; (xs:dayTimeDuration is a strict subtype, not the parent or a
;;;; sibling).
;;;;
;;;; All cases use fn:string(...) wrapper to flatten struct results
;;;; to comparable strings. Pre-migration the cross-subtype cases
;;;; silently produced struct values; post-migration they raise
;;;; XPTY0004.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-adjust-timezone-contract*
  '(;; ============================================================
    ;; A. PRESERVED — valid combinations (xs:string-wrapped)
    ;; ============================================================
    (:input ("fn:string(fn:adjust-date-to-timezone(xs:date('2024-01-15'), xs:dayTimeDuration('PT2H')))")
     :values (:ok "2024-01-15+02:00"))
    (:input ("fn:string(fn:adjust-time-to-timezone(xs:time('14:00:00'), xs:dayTimeDuration('PT2H')))")
     :values (:ok "14:00:00+02:00"))
    (:input ("fn:string(fn:adjust-dateTime-to-timezone(xs:dateTime('2024-01-15T10:00:00'), xs:dayTimeDuration('PT2H')))")
     :values (:ok "2024-01-15T10:00:00+02:00"))
    ;; Empty tz preserves existing tz state
    (:input ("fn:string(fn:adjust-date-to-timezone(xs:date('2024-01-15'), ()))")
     :values (:ok "2024-01-15"))

    ;; ============================================================
    ;; B. CHANGES — cross-subtype xs:duration / xs:yearMonthDuration
    ;;    in tz position. Pre-migration silently produced a value
    ;;    (struct in some cases, computed nonsense in others); post-
    ;;    migration raises XPTY0004 cleanly.
    ;; ============================================================
    (:input ("fn:adjust-dateTime-to-timezone(xs:dateTime('2024-01-15T10:00:00'), xs:yearMonthDuration('P1Y'))")
     :values        (:error :XPTY0004)
     :bug "xs:yearMonthDuration in tz position; spec wants xs:dayTimeDuration?")
    (:input ("fn:adjust-date-to-timezone(xs:date('2024-01-15'), xs:duration('P1DT2H'))")
     :values        (:error :XPTY0004)
     :bug "xs:duration parent type too broad; spec wants xs:dayTimeDuration?")
    (:input ("fn:adjust-time-to-timezone(xs:time('14:00:00'), xs:yearMonthDuration('P1Y'))")
     :values        (:error :XPTY0004)
     :bug "xs:yearMonthDuration not xs:dayTimeDuration")

    ;; ============================================================
    ;; C. CHANGES — non-duration tz: wrong-msg → clean XPTY0004
    ;; ============================================================
    (:input ("fn:adjust-dateTime-to-timezone(xs:dateTime('2024-01-15T10:00:00'), 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer in tz position currently errors with 'no applicable method'")
    (:input ("fn:adjust-date-to-timezone(xs:date('2024-01-15'), 'PT2H')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "raw xs:string in tz position currently wrong-msg")

    ;; ============================================================
    ;; D. CHANGES — non-date-family arg in position 1:
    ;;    wrong-msg → clean XPTY0004 (existing :xs-dateTime
    ;;    convention catches it; :xs-day-time-duration catches the
    ;;    second arg)
    ;; ============================================================
    (:input ("fn:adjust-dateTime-to-timezone(42, xs:dayTimeDuration('PT0H'))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "integer in dateTime position; existing :xs-dateTime convention catches it")))

(defun run-fn-adjust-timezone-migration (&key (mode :strict))
  "Run the adjust-*-to-timezone cohort pinning case set."
  (run-case-set "fn-adjust-timezone"
                #'probe-xpath-expr
                *fn-adjust-timezone-contract*
                :mode mode))
