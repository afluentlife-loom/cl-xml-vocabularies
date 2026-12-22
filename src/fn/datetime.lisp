;;;; datetime.lisp — XPath date/time/duration component extraction functions.
;;;;
;;;; fn:year-from-dateTime, fn:month-from-date, fn:hours-from-time,
;;;; fn:years-from-duration, fn:seconds-from-duration, etc.
;;;; Also fn:current-dateTime, fn:current-date, fn:current-time, fn:dateTime.

(in-package #:cl-xml-vocabularies/fn)

;;; For brevity
(defun as-dt (x) "Coerce to datetime struct." x)

;;; ================================================================
;;; Component extraction: dateTime
;;; ================================================================

(defun fn:|year-from-dateTime| (dt)
  "fn:year-from-dateTime($value as (xs:dateTime | xs:date | xs:time | xs:gYear
   | xs:gYearMonth | xs:gMonth | xs:gMonthDay | xs:gDay)?) => xs:integer? —
   spec:fn-40#func-year-from-dateTime “fn:year-from-dateTime” (3.1: xs:dateTime? only, which its call door still
   enforces). An absent year is () (DT:GREGORIAN-COMPONENT)."
  (when dt (cl-xml-vocabularies/datetime:gregorian-component dt :year)))

(defun fn:|month-from-dateTime| (dt)
  "fn:month-from-dateTime($value as a Gregorian value?) => xs:integer? —
   spec:fn-40#func-month-from-dateTime “fn:month-from-dateTime”, the eight types of fn:year-from-dateTime's 4.0 signature.
   An absent month is ()."
  (when dt (cl-xml-vocabularies/datetime:gregorian-component dt :month)))

(defun fn:|day-from-dateTime| (dt)
  "fn:day-from-dateTime($value as a Gregorian value?) => xs:integer? —
   spec:fn-40#func-day-from-dateTime “fn:day-from-dateTime”. An absent day is ()."
  (when dt (cl-xml-vocabularies/datetime:gregorian-component dt :day)))

(defun fn:|hours-from-dateTime| (dt)
  "fn:hours-from-dateTime($value as a Gregorian value?) => xs:integer? —
   spec:fn-40#func-hours-from-dateTime “fn:hours-from-dateTime”. An absent hours component is ()."
  (when dt (cl-xml-vocabularies/datetime:gregorian-component dt :hours)))

(defun fn:|minutes-from-dateTime| (dt)
  "fn:minutes-from-dateTime($value as a Gregorian value?) => xs:integer? —
   spec:fn-40#func-minutes-from-dateTime “fn:minutes-from-dateTime”. An absent minutes component is ()."
  (when dt (cl-xml-vocabularies/datetime:gregorian-component dt :minutes)))

(defun fn:|seconds-from-dateTime| (dt)
  "fn:seconds-from-dateTime($value as a Gregorian value?) => xs:decimal? —
   spec:fn-40#func-seconds-from-dateTime “fn:seconds-from-dateTime”. An absent seconds component is ()."
  (when dt (cl-xml-vocabularies/datetime:gregorian-component dt :seconds)))

(defun fn:|timezone-from-dateTime| (dt)
  "fn:timezone-from-dateTime($value as a Gregorian value?) =>
   xs:dayTimeDuration? — spec:fn-40#func-timezone-from-dateTime “fn:timezone-from-dateTime”; DT-TIMEZONE reads all eight types."
  (when dt
    (let ((tz (cl-xml-vocabularies/datetime:dt-timezone dt)))
      (when tz
        (cl-xml-vocabularies/datetime:make-day-time-duration
         :negative-p (minusp tz)
         :hours (truncate (abs tz) 60)
         :minutes (mod (abs tz) 60))))))

;;; ================================================================
;;; Component extraction: date
;;; ================================================================

(defun fn:|year-from-date| (d)
  "fn:year-from-date($arg as xs:date?) => xs:integer?"
  (when d (cl-xml-vocabularies/datetime:dt-year d)))

(defun fn:|month-from-date| (d)
  "fn:month-from-date($arg as xs:date?) => xs:integer?"
  (when d (cl-xml-vocabularies/datetime:dt-month d)))

(defun fn:|day-from-date| (d)
  "fn:day-from-date($arg as xs:date?) => xs:integer?"
  (when d (cl-xml-vocabularies/datetime:dt-day d)))

(defun fn:|timezone-from-date| (d)
  "fn:timezone-from-date($arg as xs:date?) => xs:dayTimeDuration?"
  (when d
    (let ((tz (cl-xml-vocabularies/datetime:dt-timezone d)))
      (when tz
        (cl-xml-vocabularies/datetime:make-day-time-duration
         :negative-p (minusp tz)
         :hours (truncate (abs tz) 60)
         :minutes (mod (abs tz) 60))))))

;;; ================================================================
;;; Component extraction: time
;;; ================================================================

(defun fn:|hours-from-time| (tm)
  "fn:hours-from-time($arg as xs:time?) => xs:integer?"
  (when tm (cl-xml-vocabularies/datetime:dt-hours tm)))

(defun fn:|minutes-from-time| (tm)
  "fn:minutes-from-time($arg as xs:time?) => xs:integer?"
  (when tm (cl-xml-vocabularies/datetime:dt-minutes tm)))

(defun fn:|seconds-from-time| (tm)
  "fn:seconds-from-time($arg as xs:time?) => xs:decimal?"
  (when tm (cl-xml-vocabularies/datetime:dt-seconds tm)))

(defun fn:|timezone-from-time| (tm)
  "fn:timezone-from-time($arg as xs:time?) => xs:dayTimeDuration?"
  (when tm
    (let ((tz (cl-xml-vocabularies/datetime:dt-timezone tm)))
      (when tz
        (cl-xml-vocabularies/datetime:make-day-time-duration
         :negative-p (minusp tz)
         :hours (truncate (abs tz) 60)
         :minutes (mod (abs tz) 60))))))

;;; ================================================================
;;; Component extraction: duration
;;; ================================================================

(defun fn:|years-from-duration| (dur)
  "fn:years-from-duration($arg as xs:duration?) => xs:integer?
   Returns the normalized year component (months overflow into years)."
  (when dur
    (let* ((total-months (+ (* 12 (cl-xml-vocabularies/datetime:dur-years dur))
                            (cl-xml-vocabularies/datetime:dur-months dur)))
           (y (truncate total-months 12)))
      (if (cl-xml-vocabularies/datetime:dur-negative-p dur) (- y) y))))

(defun fn:|months-from-duration| (dur)
  "fn:months-from-duration($arg as xs:duration?) => xs:integer?
   Returns the normalized month component (remainder after years)."
  (when dur
    (let* ((total-months (+ (* 12 (cl-xml-vocabularies/datetime:dur-years dur))
                            (cl-xml-vocabularies/datetime:dur-months dur)))
           (m (mod total-months 12)))
      (if (cl-xml-vocabularies/datetime:dur-negative-p dur) (- m) m))))

(defun fn:|days-from-duration| (dur)
  "fn:days-from-duration($arg as xs:duration?) => xs:integer?
   Returns the normalized day component (hours/minutes/seconds overflow into days)."
  (when dur
    (let* ((total-secs (+ (* 86400 (cl-xml-vocabularies/datetime:dur-days dur))
                          (* 3600 (cl-xml-vocabularies/datetime:dur-hours dur))
                          (* 60 (cl-xml-vocabularies/datetime:dur-minutes dur))
                          (cl-xml-vocabularies/datetime:dur-seconds dur)))
           (d (truncate total-secs 86400)))
      (if (cl-xml-vocabularies/datetime:dur-negative-p dur) (- d) d))))

(defun fn:|hours-from-duration| (dur)
  "fn:hours-from-duration($arg as xs:duration?) => xs:integer?
   Returns the normalized hour component (remainder after days)."
  (when dur
    (let* ((total-secs (+ (* 86400 (cl-xml-vocabularies/datetime:dur-days dur))
                          (* 3600 (cl-xml-vocabularies/datetime:dur-hours dur))
                          (* 60 (cl-xml-vocabularies/datetime:dur-minutes dur))
                          (cl-xml-vocabularies/datetime:dur-seconds dur)))
           (rem-after-days (mod total-secs 86400))
           (h (truncate rem-after-days 3600)))
      (if (cl-xml-vocabularies/datetime:dur-negative-p dur) (- h) h))))

(defun fn:|minutes-from-duration| (dur)
  "fn:minutes-from-duration($arg as xs:duration?) => xs:integer?
   Returns the normalized minute component (remainder after hours)."
  (when dur
    (let* ((total-secs (+ (* 86400 (cl-xml-vocabularies/datetime:dur-days dur))
                          (* 3600 (cl-xml-vocabularies/datetime:dur-hours dur))
                          (* 60 (cl-xml-vocabularies/datetime:dur-minutes dur))
                          (cl-xml-vocabularies/datetime:dur-seconds dur)))
           (rem-after-days (mod total-secs 86400))
           (rem-after-hours (mod rem-after-days 3600))
           (m (truncate rem-after-hours 60)))
      (if (cl-xml-vocabularies/datetime:dur-negative-p dur) (- m) m))))

(defun fn:|seconds-from-duration| (dur)
  "fn:seconds-from-duration($arg as xs:duration?) => xs:decimal?
   Returns the normalized seconds component (remainder after minutes)."
  (when dur
    (let* ((total-secs (+ (* 86400 (cl-xml-vocabularies/datetime:dur-days dur))
                          (* 3600 (cl-xml-vocabularies/datetime:dur-hours dur))
                          (* 60 (cl-xml-vocabularies/datetime:dur-minutes dur))
                          (cl-xml-vocabularies/datetime:dur-seconds dur)))
           (rem-after-days (mod total-secs 86400))
           (rem-after-hours (mod rem-after-days 3600))
           (s (mod rem-after-hours 60)))
      (if (cl-xml-vocabularies/datetime:dur-negative-p dur) (- s) s))))

;;; ================================================================
;;; Current date/time
;;; ================================================================

(defvar *current-datetime-pin* nil
  "A one-element list holding the pinned fn:current-dateTime, or NIL.

   XPath §15.4 requires current-dateTime() to return the SAME value
   for every call in one execution scope — for XSLT, the whole
   transformation, which the corpus tests directly (date-020 burns a
   million iterations between two calls and asserts they are equal).

   A CELL rather than a slot on *xpath-runtime*, because
   WITH-XPATH-CONTEXT rebinds that to a COPY: the first call cached
   its answer into whichever copy happened to be current, that copy
   died with its dynamic extent, and the next call recomputed. The
   docstring said `within one evaluation' and was true for the shape
   it was written for. Worse, EVALUATE-XPATH explicitly reset the slot
   on every top-level evaluation, so in XSLT every `select` started a
   new scope — and the clock ticking between two of them was a
   coin-flip, which is exactly how it presented: date-020 failing in
   five runs out of six on an unchanged build.

   Bound by whoever owns the scope: TRANSFORM for a transformation,
   EVALUATE-XPATH for a standalone evaluation that is not already
   inside one. A copied runtime shares the cell by reference, so a
   write from any depth is visible at every other.")

(defun ensure-current-datetime ()
  "The pinned current-dateTime for this execution scope, computed on
   first call. With no scope established, computes fresh — a bare
   call outside any evaluation has nothing to be stable with respect
   to."
  (let ((cell *current-datetime-pin*))
    (if (and cell (car cell))
        (car cell)
        (let ((now (compute-current-datetime)))
          (when cell (setf (car cell) now))
          now))))

(defvar *fixed-current-datetime* nil
  "When non-NIL, the xs:dateTime every execution scope's current-dateTime
   IS, instead of the clock — an implementation-defined source of the
   current instant (F&O 3.1 §9.7 leaves it to the implementation), set by
   a harness that must compare two runs: the Rust tier's ratchet sets it
   here and hands the same instant to the compiled code (XDM_CURRENT_
   DATETIME), so a transformation that prints current-date() answers the
   same on both sides.")

(defun compute-current-datetime ()
  (or *fixed-current-datetime*
            ;; F&O 3.1 §9.7: the current instant IN THE IMPLICIT TIMEZONE —
            ;; not the host's local wall clock in the host's offset.
            ;; The difference is invisible until something compares
            ;; them, and the corpus does exactly that:
            ;;
            ;;   adjust-date-to-timezone(current-date(),
            ;;                           implicit-timezone())
            ;;     eq current-date()
            ;;
            ;; which is only true when current-date() already carries
            ;; the implicit timezone. It is the invariant test for this
            ;; pairing, and it caught the half-fix that changed
            ;; implicit-timezone() alone.
            ;;
            ;; DECODE-UNIVERSAL-TIME takes hours WEST; the implicit
            ;; timezone is minutes EAST. Passing the offset explicitly
            ;; also sidesteps daylight saving, which XPath timezones
            ;; do not have.
            (let ((implicit (get-implicit-timezone-minutes)))
              (multiple-value-bind (sec min hr day mon yr)
                  (decode-universal-time (get-universal-time)
                                         (/ (- implicit) 60))
                (cl-xml-vocabularies/datetime::%make-datetime
                 :year yr :month mon :day day
                 :hours hr :minutes min :seconds sec
                 :timezone implicit)))))

(defun fn:|current-dateTime| ()
  "fn:current-dateTime() => xs:dateTime
   Returns the same value throughout a single evaluation."
  (ensure-current-datetime))

(defun fn:|current-date| ()
  "fn:current-date() => xs:date
   Derived from current-dateTime for consistency."
  (let ((dt (ensure-current-datetime)))
    (cl-xml-vocabularies/datetime::%make-date
     :year (cl-xml-vocabularies/datetime:dt-year dt)
     :month (cl-xml-vocabularies/datetime:dt-month dt)
     :day (cl-xml-vocabularies/datetime:dt-day dt)
     :timezone (cl-xml-vocabularies/datetime:dt-timezone dt))))

(defun fn:|current-time| ()
  "fn:current-time() => xs:time
   Derived from current-dateTime for consistency."
  (let ((dt (ensure-current-datetime)))
    (cl-xml-vocabularies/datetime::%make-time
     :hours (cl-xml-vocabularies/datetime:dt-hours dt)
     :minutes (cl-xml-vocabularies/datetime:dt-minutes dt)
     :seconds (cl-xml-vocabularies/datetime:dt-seconds dt)
     :timezone (cl-xml-vocabularies/datetime:dt-timezone dt))))

;;; ================================================================
;;; fn:implicit-timezone
;;; ================================================================

(defparameter *default-implicit-timezone-minutes* 0
  "The implicit timezone when the dynamic context does not supply one.

   DECLARED, not discovered. This used to read the HOST machine's
   timezone, which made the engine's answers depend on where it was
   running — a conformance engine whose results move when you fly
   somewhere is not one you can gate on. The spec makes the implicit
   timezone implementation-defined precisely so an implementation can
   fix it; UTC is the value the rest of the engine already assumed.

   That assumption was the actual bug: fn:implicit-timezone() reported
   the host's offset (+08:00 here) while date/time arithmetic placed
   untimezoned values on the timeline as if they were Z. Expressions
   like `$a - $b + implicit-timezone()` — which the corpus writes
   exactly BECAUSE they hold for any implicit timezone — came out
   eight hours wrong. Two answers to one question is worse than either
   answer.

   THE HOST'S ONE SETTING (2026-12-15). A host sets the implicit timezone
   by binding this, in minutes east of UTC; XPath, XQuery, XSLT and SPARQL
   all read it, through GET-IMPLICIT-TIMEZONE-MINUTES, and so does every
   door that places a date or time on the timeline (FN:INSTANT-EQUAL-P,
   FN:INSTANT-LESS-P, subtraction, grouping and map keys through
   DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ). test/implicit-timezone-doors.lisp
   checks each host and each door. An XPath environment's own
   :IMPLICIT-TIMEZONE (EVAL:MAKE-ENVIRONMENT) is copied into the runtime
   slot and wins over this for that environment's evaluations.")

(defun get-implicit-timezone-minutes ()
  "Implicit timezone in minutes east of UTC — from the xpath-runtime
   set by the evaluator on entry, else the declared default."
  (or (xpath-runtime-implicit-timezone *xpath-runtime*)
      *default-implicit-timezone-minutes*))

(defun fn:|implicit-timezone| ()
  "fn:implicit-timezone() => xs:dayTimeDuration
   Returns the implicit timezone from the evaluation environment."
  (let ((tz-minutes (get-implicit-timezone-minutes)))
    (cl-xml-vocabularies/datetime:make-day-time-duration
     :negative-p (minusp tz-minutes)
     :hours (truncate (abs tz-minutes) 60)
     :minutes (mod (abs tz-minutes) 60))))

;;; ================================================================
;;; fn:adjust-*-to-timezone
;;; ================================================================

(defun days-in-month* (year month)
  "Days in MONTH of YEAR (Gregorian)."
  (case month
    (2 (if (or (and (zerop (mod year 4)) (not (zerop (mod year 100))))
               (zerop (mod year 400)))
           29 28))
    ((4 6 9 11) 30)
    (t 31)))

(defun adjust-datetime-tz (dt new-tz-minutes)
  "Adjust a dateTime to a new timezone (in minutes east of UTC).
   If dt has no timezone, just stamp the new timezone.
   If dt has a timezone, convert the time then stamp."
  (let* ((old-tz (cl-xml-vocabularies/datetime:dt-timezone dt))
         (y (cl-xml-vocabularies/datetime:dt-year dt))
         (mo (cl-xml-vocabularies/datetime:dt-month dt))
         (d (cl-xml-vocabularies/datetime:dt-day dt))
         ;; Dates have no time component — default to 0
         (h (if (typep dt 'cl-xml-vocabularies/datetime:xpath-date) 0
                (cl-xml-vocabularies/datetime:dt-hours dt)))
         (mi (if (typep dt 'cl-xml-vocabularies/datetime:xpath-date) 0
                 (cl-xml-vocabularies/datetime:dt-minutes dt)))
         (s (if (typep dt 'cl-xml-vocabularies/datetime:xpath-date) 0
                (cl-xml-vocabularies/datetime:dt-seconds dt))))
    (when old-tz
      ;; Convert: add the difference (new - old) in minutes
      (let* ((diff (- new-tz-minutes old-tz))
             (total-min (+ (* 60 h) mi diff)))
        ;; Normalize minutes → hours → days
        (multiple-value-bind (extra-h rm) (floor total-min 60)
          (setf mi rm h 0)
          (multiple-value-bind (extra-d rh) (floor extra-h 24)
            (setf h rh)
            (incf d extra-d)))
        ;; Normalize day overflow/underflow
        (loop while (> d (days-in-month* y mo))
              do (decf d (days-in-month* y mo))
                 (incf mo) (when (> mo 12) (incf y) (setf mo 1)))
        (loop while (< d 1)
              do (decf mo) (when (< mo 1) (decf y) (setf mo 12))
                 (incf d (days-in-month* y mo)))))
    (if (typep dt 'cl-xml-vocabularies/datetime:xpath-datetime)
        (cl-xml-vocabularies/datetime::%make-datetime
         :year y :month mo :day d :hours h :minutes mi :seconds s
         :timezone new-tz-minutes)
        (cl-xml-vocabularies/datetime::%make-date
         :year y :month mo :day d :timezone new-tz-minutes))))

(defun timezone-duration-minutes (tz-dur)
  "$timezone as a whole number of minutes, or err:FODT0003.

   F&O 3.1 §9.6.1 fn:adjust-dateTime-to-timezone, Error Conditions,
   verbatim — and F&O 3.1 §9.6.2 and F&O 3.1 §9.6.3 carry the same sentence for
   fn:adjust-date-to-timezone and fn:adjust-time-to-timezone:

     \"A dynamic error is raised [err:FODT0003] if $timezone is less
      than -PT14H or greater than PT14H or is not an integral number of
      minutes.\"

   THREE CONDITIONS, and the corpus exercises each: PT14H1M is
   integral and out of range, -PT14H1M likewise below, and
   PT14H0M0.001S is not an integral number of minutes.

   ONE FUNCTION FOR THREE DOORS. Each of the three adjust-* functions
   carried its own copy of

     (truncate (duration-total-seconds tz-dur) 60)

   which is where BOTH failures lived: `truncate' silently discarded
   the sub-minute remainder — `PT13H0M0.001S' became 780 minutes, a
   WRONG ANSWER rather than a missing refusal — and nothing anywhere
   compared the result against ±840. Measured 2026-08-31 on 24893d0,
   all THREE functions accepted all FOUR out-of-domain timezones,
   12 cells of 12.

   ±840 is ±PT14H in minutes. The bound is INCLUSIVE — `PT14H' itself
   is legal and is a positive control, because the spec says `greater
   than PT14H', not `at least'."
  ;; TZ-DUR may arrive RELABELED (internal record of 2026-11-09 S2): fn:build-dateTime's record
  ;; field declares xs:dayTimeDuration?, and an xs:duration with no months
  ;; is relabeled to it by the coercion the call door now hands on — a
  ;; typed value around the duration
  (let ((secs (cl-xml-vocabularies/datetime:duration-total-seconds (xt:unwrap tz-dur))))
    (unless (zerop (mod secs 60))
      (error "err:FODT0003 — timezone duration ~A is not an integral ~
              number of minutes"
             secs))
    (let ((minutes (round secs 60)))
      (unless (<= -840 minutes 840)
        (error "err:FODT0003 — timezone duration is ~D minutes, outside ~
                the range -PT14H to PT14H"
               minutes))
      minutes)))

(defun fn:|adjust-dateTime-to-timezone| (dt &optional (tz-dur nil tz-supplied-p))
  "fn:adjust-dateTime-to-timezone($arg, $timezone?) => xs:dateTime?"
  (when dt
    (let ((new-tz (if tz-supplied-p
                      (when tz-dur
                        (timezone-duration-minutes tz-dur))
                      (get-implicit-timezone-minutes))))
      (if new-tz
          (adjust-datetime-tz dt new-tz)
          ;; nil timezone = strip timezone
          (cl-xml-vocabularies/datetime::%make-datetime
           :year (cl-xml-vocabularies/datetime:dt-year dt)
           :month (cl-xml-vocabularies/datetime:dt-month dt)
           :day (cl-xml-vocabularies/datetime:dt-day dt)
           :hours (cl-xml-vocabularies/datetime:dt-hours dt)
           :minutes (cl-xml-vocabularies/datetime:dt-minutes dt)
           :seconds (cl-xml-vocabularies/datetime:dt-seconds dt)
           :timezone nil)))))

(defun fn:|adjust-date-to-timezone| (dt &optional (tz-dur nil tz-supplied-p))
  "fn:adjust-date-to-timezone($arg, $timezone?) => xs:date?"
  (when dt
    (let ((new-tz (if tz-supplied-p
                      (when tz-dur
                        (timezone-duration-minutes tz-dur))
                      (get-implicit-timezone-minutes))))
      (if new-tz
          (adjust-datetime-tz dt new-tz)
          (cl-xml-vocabularies/datetime::%make-date
           :year (cl-xml-vocabularies/datetime:dt-year dt)
           :month (cl-xml-vocabularies/datetime:dt-month dt)
           :day (cl-xml-vocabularies/datetime:dt-day dt)
           :timezone nil)))))

(defun fn:|adjust-time-to-timezone| (tm &optional (tz-dur nil tz-supplied-p))
  "fn:adjust-time-to-timezone($arg, $timezone?) => xs:time?"
  (when tm
    (let* ((new-tz (if tz-supplied-p
                       (when tz-dur
                        (timezone-duration-minutes tz-dur))
                       (get-implicit-timezone-minutes)))
           (old-tz (cl-xml-vocabularies/datetime:dt-timezone tm))
           (h (cl-xml-vocabularies/datetime:dt-hours tm))
           (mi (cl-xml-vocabularies/datetime:dt-minutes tm))
           (s (cl-xml-vocabularies/datetime:dt-seconds tm)))
      (when (and new-tz old-tz)
        (let* ((diff (- new-tz old-tz))
               (total-min (+ (* 60 h) mi diff)))
          (setf total-min (mod total-min 1440)) ; wrap at 24h
          (setf h (floor total-min 60)
                mi (mod total-min 60))))
      (cl-xml-vocabularies/datetime::%make-time
       :hours h :minutes mi :seconds s
       :timezone new-tz))))

;;; ================================================================
;;; fn:dateTime constructor
;;; ================================================================

(defun fn:|dateTime| (date time)
  "fn:dateTime($arg1 as xs:date, $arg2 as xs:time) => xs:dateTime
   Combines date and time components. Handles overflow (e.g. 24:00:00
   rolls to next day) via modular arithmetic on hours.

   TIMEZONE, F&O 3.1 §9.3.1 verbatim: `If neither argument has a
   timezone, the result has no timezone. If exactly one of the arguments
   has a timezone, or if both arguments have the same timezone, the
   result has this timezone.' And: `A dynamic error is raised
   [err:FORG0008] if the two arguments both have timezones and the
   timezones are different.' Until 2026-09-13 the two were combined with
   OR, so a date in Z and a time in +05:00 silently produced Z — the
   conflict the error exists for. Found from the Swift port, which
   raised the error the REC names while this side returned a value
   (narrative/cl-fn-deviations-2026-09.md)."
  (when (and date time)
    (let* ((h (cl-xml-vocabularies/datetime:dt-hours time))
           (mi (cl-xml-vocabularies/datetime:dt-minutes time))
           (s (cl-xml-vocabularies/datetime:dt-seconds time))
           (y (cl-xml-vocabularies/datetime:dt-year date))
           (mo (cl-xml-vocabularies/datetime:dt-month date))
           (d (cl-xml-vocabularies/datetime:dt-day date)))
      ;; 24:00:00 is end-of-day midnight — normalize to 00:00:00 same day
      (when (= h 24) (setf h 0))
      (let ((date-tz (cl-xml-vocabularies/datetime:dt-timezone date))
            (time-tz (cl-xml-vocabularies/datetime:dt-timezone time)))
        (when (and date-tz time-tz (/= date-tz time-tz))
          (error "err:FORG0008 — fn:dateTime: the date's timezone (~a) and the ~
                  time's (~a) differ"
                 date-tz time-tz))
        (cl-xml-vocabularies/datetime::%make-datetime
          :year y :month mo :day d
          :hours h :minutes mi :seconds s
          :timezone (or date-tz time-tz))))))

;;; ── fn:parse-ietf-date ─────────────────────────────────────────────
;;;
;;; F&O 3.1 §9.9.1. A scanner for the function's own grammar, whose
;;; output is an xs:dateTime LEXICAL form: validity is PARSE-DATETIME's.

(defparameter +ietf-daynames+
  '("monday" "tuesday" "wednesday" "thursday" "friday" "saturday" "sunday"
    "mon" "tue" "wed" "thu" "fri" "sat" "sun")
  "dayname, the long forms first: a match is the longest, and `Mon' is a
prefix of `Monday'.")

(defparameter +ietf-monthnames+
  '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec")
  "monthname, in calendar order: the position is the month.")

(defparameter +ietf-tznames+
  '(("utc" . 0) ("ut" . 0) ("gmt" . 0) ("est" . -300) ("edt" . -240)
    ("cst" . -360) ("cdt" . -300) ("mst" . -420) ("mdt" . -360)
    ("pst" . -480) ("pdt" . -420))
  "tzname → offset in minutes, the table of F&O 3.1 §9.9.1; `UTC' before
`UT', which prefixes it.")

(defstruct (ietf-scan (:constructor %ietf-scan (text)))
  "The scanner's state: the text and how far it has been read."
  (text "" :type string)
  (pos 0 :type fixnum))

(defun %ietf-peek (sc) (and (< (ietf-scan-pos sc) (length (ietf-scan-text sc))) (char (ietf-scan-text sc) (ietf-scan-pos sc))))

(defun %ietf-space (sc)
  "S? — skip whitespace (x09 x0A x0D x20); true when any was skipped."
  (let ((start (ietf-scan-pos sc)))
    (loop while (member (%ietf-peek sc) '(#\Tab #\Newline #\Return #\Space))
          do (incf (ietf-scan-pos sc)))
    (> (ietf-scan-pos sc) start)))

(defun %ietf-literal (sc word)
  "Consume WORD (lower case) when the text has it here, ignoring case."
  (let ((end (+ (ietf-scan-pos sc) (length word))))
    (when (and (<= end (length (ietf-scan-text sc)))
               (string-equal word (ietf-scan-text sc) :start2 (ietf-scan-pos sc) :end2 end))
      (setf (ietf-scan-pos sc) end))))

(defun %ietf-one-of (sc words)
  "The position in WORDS of the first one consumed here, or NIL."
  (loop for w in words for i from 0
        when (%ietf-literal sc w) return i))

(defun %ietf-digits (sc min max)
  "A run of MIN..MAX ASCII digits, as its string; NIL (nothing consumed)
when the run here is shorter or longer."
  (let* ((start (ietf-scan-pos sc))
         (end (or (position-if-not (lambda (c) (char<= #\0 c #\9)) (ietf-scan-text sc) :start start)
                  (length (ietf-scan-text sc)))))
    (when (<= min (- end start) max)
      (setf (ietf-scan-pos sc) end)
      (subseq (ietf-scan-text sc) start end))))

(defun %ietf-dsep (sc)
  "dsep ::= S | (S? \"-\" S?)"
  (let ((space (%ietf-space sc)))
    (cond ((%ietf-literal sc "-") (%ietf-space sc) t)
          (t space))))

(defun %ietf-year (sc)
  "year ::= digit digit (digit digit)? — `A two-digit year must have 1900
added to it'."
  (let ((y (%ietf-digits sc 2 4)))
    (cond ((null y) nil)
          ((= (length y) 2) (+ 1900 (parse-integer y)))
          ((= (length y) 4) (parse-integer y)))))

(defun %ietf-tzoffset (sc)
  "tzoffset ::= (\"+\"|\"-\") hours \":\"? minutes? — as an xs:dateTime
timezone, `±HH:MM'. With a colon it separates the parts; `Otherwise … one
to four digits. These are interpreted as H, HH, HMM, or HHMM respectively'.
The digits are written as found, never added up: `-05:60' must reach
PARSE-DATETIME as 60 minutes, which it refuses, and not as -06:00."
  (let ((sign (cond ((%ietf-literal sc "+") "+") ((%ietf-literal sc "-") "-"))))
    (when sign
      (let ((run (%ietf-digits sc 1 4)))
        (when run
          (multiple-value-bind (h m)
              (if (and (<= (length run) 2) (%ietf-literal sc ":"))
                  (values run (or (%ietf-digits sc 2 2) "0"))
                  (case (length run)
                    ((1 2) (values run "0"))
                    (3 (values (subseq run 0 1) (subseq run 1)))
                    (4 (values (subseq run 0 2) (subseq run 2)))))
            (format nil "~A~2,'0D:~2,'0D" sign (parse-integer h) (parse-integer m))))))))

(defun %ietf-tzname (sc)
  "A tzname's offset from the table, as `±HH:MM'."
  (let ((i (%ietf-one-of sc (mapcar #'car +ietf-tznames+))))
    (when i
      (let ((minutes (cdr (nth i +ietf-tznames+))))
        (format nil "~:[+~;-~]~2,'0D:~2,'0D" (minusp minutes)
                (floor (abs minutes) 60) (mod (abs minutes) 60))))))

(defun %ietf-timezone (sc)
  "timezone ::= tzname | tzoffset (S? \"(\" S? tzname S? \")\")? — `If both
a tzoffset and a tzname are supplied then the tzname is ignored'."
  (or (%ietf-tzname sc)
      (let ((offset (%ietf-tzoffset sc)))
        (when offset
          (let ((save (ietf-scan-pos sc)))
            (%ietf-space sc)
            (unless (and (%ietf-literal sc "(") (progn (%ietf-space sc) (%ietf-tzname sc))
                         (progn (%ietf-space sc) (%ietf-literal sc ")")))
              (setf (ietf-scan-pos sc) save)))
          offset))))

(defun %ietf-time (sc)
  "time ::= hours \":\" minutes (\":\" seconds)? (S? timezone)? — as
(values HH MM SS-STRING TZ), TZ as `±HH:MM', seconds `00' and the
offset +00:00 when absent: `If neither a tzoffset nor tzname is supplied, a timezone offset
of 00:00 is assumed'."
  (let ((h (%ietf-digits sc 1 2)))
    (when (and h (%ietf-literal sc ":"))
      (let ((m (%ietf-digits sc 2 2)) (s "00"))
        (when m
          (when (%ietf-literal sc ":")
            (setf s (%ietf-digits sc 2 2))
            (unless s (return-from %ietf-time nil))
            (when (and (eql (%ietf-peek sc) #\.)
                       (< (1+ (ietf-scan-pos sc)) (length (ietf-scan-text sc)))
                       (digit-char-p (char (ietf-scan-text sc) (1+ (ietf-scan-pos sc)))))
              (incf (ietf-scan-pos sc))
              (setf s (format nil "~A.~A" s (%ietf-digits sc 1 most-positive-fixnum)))))
          (let ((save (ietf-scan-pos sc)) (tz nil))
            (%ietf-space sc)
            (setf tz (%ietf-timezone sc))
            (unless tz (setf (ietf-scan-pos sc) save))
            (values (parse-integer h) (parse-integer m) s (or tz "+00:00"))))))))

(defun %ietf-date-part (sc)
  "((datespec S time) | asctime), as (values YEAR MONTH DAY HH MM SS TZ)."
  (if (digit-char-p (or (%ietf-peek sc) #\x))
      ;; datespec ::= daynum dsep monthname dsep year, then S time
      (let* ((d (%ietf-digits sc 1 2))
             (mo (and d (%ietf-dsep sc) (%ietf-one-of sc +ietf-monthnames+)))
             (y (and mo (%ietf-dsep sc) (%ietf-year sc))))
        (when (and y (%ietf-space sc))
          (multiple-value-bind (hh mm ss tz) (%ietf-time sc)
            (when hh (values y (1+ mo) (parse-integer d) hh mm ss tz)))))
      ;; asctime ::= monthname dsep daynum S time S year
      (let* ((mo (%ietf-one-of sc +ietf-monthnames+))
             (d (and mo (%ietf-dsep sc) (%ietf-digits sc 1 2))))
        (when (and d (%ietf-space sc))
          (multiple-value-bind (hh mm ss tz) (%ietf-time sc)
            (let ((y (and hh (%ietf-space sc) (%ietf-year sc))))
              (when y (values y (1+ mo) (parse-integer d) hh mm ss tz))))))))

(defun %ietf-components (string)
  "STRING read as `input ::= S? (dayname \",\"? S)? ((datespec S time) |
asctime) S?', written as an xs:dateTime lexical form; NIL when it does not
match. `The dayname, if present, is ignored.'"
  (let ((sc (%ietf-scan string)))
    (%ietf-space sc)
    (when (%ietf-one-of sc +ietf-daynames+)
      (%ietf-literal sc ",")
      (unless (%ietf-space sc) (return-from %ietf-components nil)))
    (multiple-value-bind (y mo d hh mm ss tz) (%ietf-date-part sc)
      (when (and y (progn (%ietf-space sc) (= (ietf-scan-pos sc) (length string))))
        (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~A~A" y mo d hh mm ss tz)))))

(defun fn:|parse-ietf-date| (value)
  "fn:parse-ietf-date($value as xs:string?) as xs:dateTime? — F&O 3.1 §9.9.1.

   The string is read against the function's grammar by %IETF-COMPONENTS,
   case-insensitively (`upper-case and lower-case distinctions in the above
   grammar show the conventional usage, but otherwise have no
   significance'). Its components are then written as an xs:dateTime
   lexical form and handed to PARSE-DATETIME, the engine's one door for
   that type: whether `the resulting date/time value is invalid (for
   example, 31 February)' is decided by the calendar, range, end-of-day and
   ±14:00 rules every xs:dateTime meets, not by a second copy of them here.
   Either refusal is err:FORG0010."
  (when value
    (let* ((s (string value))
           (lexical (%ietf-components s))
           (dt (and lexical (cl-xml-vocabularies/datetime:parse-datetime lexical))))
      (or dt
          (error "err:FORG0010 — fn:parse-ietf-date: ~S ~:[does not match the grammar of F&O 3.1 §9.9.1~;is not a valid date/time (~:*~A)~]"
                 s lexical)))))
