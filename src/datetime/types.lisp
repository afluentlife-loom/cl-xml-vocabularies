;;;; types.lisp — XPath date/time/duration types and parsers.
;;;;
;;;; ISO 8601 parsing for:
;;;;   xs:dateTime  — YYYY-MM-DDThh:mm:ss.sss±hh:mm
;;;;   xs:date      — YYYY-MM-DD±hh:mm
;;;;   xs:time      — hh:mm:ss.sss±hh:mm
;;;;   xs:duration  — PnYnMnDTnHnMnS
;;;;   xs:yearMonthDuration — PnYnM
;;;;   xs:dayTimeDuration   — PnDTnHnMnS

(in-package #:cl-xml-vocabularies/datetime)

;;; ===================================================================
;;; Structs
;;; ===================================================================

(defstruct (xpath-datetime (:constructor %make-datetime))
  "XPath dateTime: YYYY-MM-DDThh:mm:ss.sss±hh:mm"
  (year 0 :type integer)
  (month 1 :type (integer 1 12))
  (day 1 :type (integer 1 31))
  (hours 0 :type (integer 0 23))
  (minutes 0 :type (integer 0 59))
  (seconds 0 :type number)           ; rational or float for fractional
  (timezone nil))                     ; nil = no timezone, integer = minutes offset

(defstruct (xpath-date (:constructor %make-date))
  "XPath date: YYYY-MM-DD±hh:mm"
  (year 0 :type integer)
  (month 1 :type (integer 1 12))
  (day 1 :type (integer 1 31))
  (timezone nil))

(defstruct (xpath-time (:constructor %make-time))
  "XPath time: hh:mm:ss.sss±hh:mm"
  (hours 0 :type (integer 0 24))
  (minutes 0 :type (integer 0 59))
  (seconds 0 :type number)
  (timezone nil))

;;; Recurring date types (g* family)

(defstruct (xpath-gday (:constructor %make-gday))
  "XPath gDay: ---DD±hh:mm"
  (day 1 :type (integer 1 31))
  (timezone nil))

(defstruct (xpath-gmonth (:constructor %make-gmonth))
  "XPath gMonth: --MM±hh:mm"
  (month 1 :type (integer 1 12))
  (timezone nil))

(defstruct (xpath-gyear (:constructor %make-gyear))
  "XPath gYear: YYYY±hh:mm"
  (year 0 :type integer)
  (timezone nil))

(defstruct (xpath-gyearmonth (:constructor %make-gyearmonth))
  "XPath gYearMonth: YYYY-MM±hh:mm"
  (year 0 :type integer)
  (month 1 :type (integer 1 12))
  (timezone nil))

(defstruct (xpath-gmonthday (:constructor %make-gmonthday))
  "XPath gMonthDay: --MM-DD±hh:mm"
  (month 1 :type (integer 1 12))
  (day 1 :type (integer 1 31))
  (timezone nil))

(defclass xpath-duration ()
  ((negative-p :initarg :negative-p :initform nil :accessor dur-negative-p)
   (years      :initarg :years      :initform 0  :accessor dur-years)
   (months     :initarg :months     :initform 0  :accessor dur-months)
   (days       :initarg :days       :initform 0  :accessor dur-days)
   (hours      :initarg :hours      :initform 0  :accessor dur-hours)
   (minutes    :initarg :minutes    :initform 0  :accessor dur-minutes)
   (seconds    :initarg :seconds    :initform 0  :accessor dur-seconds))
  (:documentation "XPath duration: PnYnMnDTnHnMnS"))

(defclass xpath-year-month-duration (xpath-duration) ()
  (:documentation "XPath yearMonthDuration — P1Y2M"))

(defclass xpath-day-time-duration (xpath-duration) ()
  (:documentation "XPath dayTimeDuration — P3DT4H"))

(defun make-duration (&rest initargs)
  "Create a generic xpath-duration."
  (apply #'make-instance 'xpath-duration initargs))

(defun make-year-month-duration (&rest initargs)
  "Create an xpath-year-month-duration."
  (apply #'make-instance 'xpath-year-month-duration initargs))

(defun make-day-time-duration (&rest initargs)
  "Create an xpath-day-time-duration."
  (apply #'make-instance 'xpath-day-time-duration initargs))

;; Aliases for yearMonthDuration and dayTimeDuration
;; (same struct, just constrained fields)
(deftype xpath-ym-duration () 'xpath-duration)
(deftype xpath-dt-duration () 'xpath-duration)

;;; Common accessors for dateTime/date/time
(defun dt-year (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-year x))
    (xpath-date (xpath-date-year x))))

(defun dt-month (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-month x))
    (xpath-date (xpath-date-month x))))

(defun dt-day (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-day x))
    (xpath-date (xpath-date-day x))))

(defun dt-hours (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-hours x))
    (xpath-time (xpath-time-hours x))))

(defun dt-minutes (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-minutes x))
    (xpath-time (xpath-time-minutes x))))

(defun dt-seconds (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-seconds x))
    (xpath-time (xpath-time-seconds x))))

(defun dt-timezone (x)
  (etypecase x
    (xpath-datetime (xpath-datetime-timezone x))
    (xpath-date (xpath-date-timezone x))
    (xpath-time (xpath-time-timezone x))
    (xpath-gday (xpath-gday-timezone x))
    (xpath-gmonth (xpath-gmonth-timezone x))
    (xpath-gyear (xpath-gyear-timezone x))
    (xpath-gyearmonth (xpath-gyearmonth-timezone x))
    (xpath-gmonthday (xpath-gmonthday-timezone x))))

(defun gregorian-value-p (x)
  "True when X is one of the eight Gregorian values spec:fn-40#func-year-from-dateTime “fn:year-from-dateTime”'s
   component accessors take: `$value as (xs:dateTime | xs:date | xs:time |
   xs:gYear | xs:gYearMonth | xs:gMonth | xs:gMonthDay | xs:gDay)?'."
  (typep x '(or xpath-datetime xpath-date xpath-time xpath-gyear
             xpath-gyearmonth xpath-gmonth xpath-gmonthday xpath-gday)))

(defun gregorian-component (x component)
  "The COMPONENT of the Gregorian value X — :YEAR :MONTH :DAY :HOURS
   :MINUTES or :SECONDS — or NIL when X's type has no such component.
   spec:fn-40#func-year-from-dateTime “fn:year-from-dateTime”: `If $value is the empty sequence,
   or if the year component is absent, the function returns the empty
   sequence' — and spec:fn-40#func-month-from-dateTime “fn:month-from-dateTime” to spec:fn-40#func-seconds-from-dateTime “fn:seconds-from-dateTime” say the same of their own components,
   so year-from-dateTime(xs:time('12:30:00')) is (). The ONE owner of which
   type carries which component (2026-10-18, afl-q5 Q5B): DT-YEAR and its
   siblings stay as they were, the dateTime/date/time readers whose callers
   rely on them to signal for anything else."
  (flet ((pick (&rest per-type)
           (loop for (type reader) on per-type by #'cddr
                 when (typep x type) return (funcall reader x))))
    (ecase component
      (:year (pick 'xpath-datetime #'xpath-datetime-year 'xpath-date #'xpath-date-year
                   'xpath-gyear #'xpath-gyear-year 'xpath-gyearmonth #'xpath-gyearmonth-year))
      (:month (pick 'xpath-datetime #'xpath-datetime-month 'xpath-date #'xpath-date-month
                    'xpath-gyearmonth #'xpath-gyearmonth-month 'xpath-gmonth #'xpath-gmonth-month
                    'xpath-gmonthday #'xpath-gmonthday-month))
      (:day (pick 'xpath-datetime #'xpath-datetime-day 'xpath-date #'xpath-date-day
                  'xpath-gmonthday #'xpath-gmonthday-day 'xpath-gday #'xpath-gday-day))
      (:hours (pick 'xpath-datetime #'xpath-datetime-hours 'xpath-time #'xpath-time-hours))
      (:minutes (pick 'xpath-datetime #'xpath-datetime-minutes 'xpath-time #'xpath-time-minutes))
      (:seconds (pick 'xpath-datetime #'xpath-datetime-seconds 'xpath-time #'xpath-time-seconds)))))

;; Duration accessors
;; Accessors dur-years, dur-months, etc. are defined by defclass above.

;;; ===================================================================
;;; Parsers
;;; ===================================================================

(declaim (inline %ascii-digit-weight))
(defun %ascii-digit-weight (c)
  "0..9 for #\0..#\9, NIL otherwise — the XSD lexical space's own
   definition of a digit, and deliberately NOT CL:DIGIT-CHAR-P.

   Every XSD date/time lexical space is written in terms of ASCII
   digits (Part 2 §3.3.7 dateTime and friends: `yyyy-mm-dd`, each
   position a #x30-#x39 digit). CL:DIGIT-CHAR-P is wider than that in
   SBCL — it answers for Unicode Nd characters — so this parser used
   to accept \"２０２６-０８-２０\" (fullwidth) as a date.

   ▶ AND IT WAS NOT EVEN CONSISTENTLY WIDE, which is what makes the
   old behaviour indefensible rather than merely lax. Measured
   2026-08-20: SBCL's DIGIT-CHAR-P returns NIL for ARABIC-INDIC DIGIT
   ZERO (U+0660) while returning weights for U+0661-U+0669 — a quirk
   isolated to that one code point; every other family's zero
   (Devanagari, Thai, Fullwidth, Extended Arabic) answers normally. So
   an Arabic-Indic date containing a zero raised a parse ERROR from
   EXPECT-CHAR, one without a zero parsed fine, and the fullwidth
   equivalent parsed fine either way. Three different outcomes for the
   same class of input, decided by which code point happened to be
   present.

   Restricting to ASCII makes the lexical space match the spec AND
   makes the failure mode uniform: any non-ASCII digit is simply not a
   digit, so the parse declines cleanly instead of erroring for some
   inputs and succeeding for others."
  (let ((code (char-code c)))
    (when (<= 48 code 57) (- code 48))))

(defun parse-int-at (s pos end)
  "Parse an integer from S starting at POS up to END. Returns (values int new-pos).

   ▶ NOT for date/time COMPONENTS. This accepts a leading sign and any
   number of digits, which no XSD date/time fragment does — see
   %PARSE-DIGITS. It survives for the duration path, where component
   widths are genuinely unbounded (`P123456D`)."
  (let ((start pos) (neg nil))
    (when (and (< pos end) (char= (char s pos) #\-))
      (setf neg t) (incf pos))
    (when (and (< pos end) (char= (char s pos) #\+))
      (incf pos))
    ;; the numeric digit cap before the quadratic accumulation: a duration
    ;; field's code, spec:fn-31#ERRFODT0002 `Raised when casting to
    ;; duration datatypes … if arithmetic overflow or underflow occurs'
    (cl-xml-vocabularies/xnum:check-numeral-digits
     s "FODT0002" "FODT0002" "a duration field" :start pos
     :end (or (position-if-not #'%ascii-digit-weight s :start pos :end end) end))
    (let ((n 0))
      (loop for w = (and (< pos end) (%ascii-digit-weight (char s pos)))
            while w
            do (setf n (+ (* n 10) w))
               (incf pos))
      (when (= pos start) (return-from parse-int-at (values nil pos)))
      (values (if neg (- n) n) pos))))

(defun expect-char (s pos end ch)
  "Expect character CH at POS. Returns new pos or signals error."
  (if (and (< pos end) (char= (char s pos) ch))
      (1+ pos)
      (error "Expected '~C' at position ~D in ~S" ch pos s)))

;;; ===================================================================
;;; Date/time lexical fragments — XSD 1.1 Part 2 §D.2.2, verbatim
;;; ===================================================================
;;;
;;; Every date/time component in XSD is FIXED WIDTH and UNSIGNED:
;;;
;;;   [57] monthFrag  ::= ('0' [1-9]) | ('1' [0-2])
;;;   [58] dayFrag    ::= ('0' [1-9]) | ([12] digit) | ('3' [01])
;;;   [59] hourFrag   ::= ([01] digit) | ('2' [0-3])
;;;   [60] minuteFrag ::= [0-5] digit
;;;   [61] secondFrag ::= ([0-5] digit) ('.' digit+)?
;;;
;;; PARSE-INT-AT is neither fixed-width nor unsigned, and until
;;; 2026-08-27 every one of these positions was read with it. That one
;;; mismatch is the root of most of the family's leniency:
;;; `xs:date('2002-002-15')`, `xs:time('11:+1:11')`, `xs:gYear('+1999')`
;;; and `xs:gYearMonth('--1999-12')` (read as year MINUS 1999) all
;;; parsed. It is the same defect %PARSE-DURATION-FIELDS was written to
;;; close on the duration side, where it produced `P-1Y` = minus one
;;; year; these are its date/time siblings.

(defun %parse-digits (s pos end n)
  "Exactly N ASCII digits at POS, unsigned. Returns (values int
   new-pos), or (values nil pos) when there are not N digits there.

   A refusal does NOT advance POS, so callers that end-anchor turn it
   into a rejection without needing a separate error channel."
  (let ((v 0))
    (dotimes (i n)
      (let ((w (and (< (+ pos i) end) (%ascii-digit-weight (char s (+ pos i))))))
        (unless w (return-from %parse-digits (values nil pos)))
        (setf v (+ (* v 10) w))))
    (values v (+ pos n))))

(defun %parse-year-frag (s pos end)
  "  [56] yearFrag ::= '-'? (([1-9] digit digit digit+)) | ('0' digit digit digit))

   At least four digits; a leading zero ONLY in the exactly-four form;
   and NO plus sign — XSD 1.0 SE §3.2.7.1 says so in prose as well:
   \"if more than four digits, leading zeros are prohibited ... also
   note that a plus sign is not permitted\".

   Returns (values year new-pos) or (values nil pos)."
  (let* ((neg (and (< pos end) (char= (char s pos) #\-)))
         (start (if neg (1+ pos) pos))
         (p start))
    (loop while (and (< p end) (%ascii-digit-weight (char s p))) do (incf p))
    (let ((width (- p start)))
      (if (or (< width 4)
              (and (> width 4) (char= (char s start) #\0)))
          (values nil pos)
          ;; the numeric digit cap before the quadratic read:
          ;; spec:fn-31#ERRFODT0001 `Raised when casting to date/time
          ;; datatypes … if arithmetic overflow or underflow occurs'
          (progn
            (cl-xml-vocabularies/xnum:check-numeral-digits
             s "FODT0001" "FODT0001" "a year" :start start :end p)
            (values (* (if neg -1 1) (parse-integer s :start start :end p)) p))))))

(defun %parse-fraction (s pos end &optional (code "FODT0001"))
  "('.' digit+)? at POS. Returns (values rational new-pos) — 0 with POS
   UNMOVED both when the fraction is absent and when a dot is not
   followed by a digit.

   Leaving the bare dot unconsumed is what makes `PT30.S` and
   `11:11:11.` fail: the caller's end-anchor (or, for durations, the
   designator lookup) sees a character it cannot use. XSD 1.0 SE
   §3.2.6.1 is explicit — \"at least one digit must follow the decimal
   point if it appears\" — and QT3 CastAs690 rules FORG0001 on
   `xs:duration('PT30.S')` while noting that XSD 1.1's own
   duSecondFrag production appears to contradict its own equivalent
   regular expression, which is believed to be a spec error."
  (if (and (< pos end) (char= (char s pos) #\.))
      (let ((digits (1+ pos)))
        (loop while (and (< digits end) (%ascii-digit-weight (char s digits)))
              do (incf digits))
        ;; the numeric digit cap before the quadratic read, with CODE:
        ;; FODT0001 for a time's seconds, FODT0002 for a duration's
        ;; (PARSE-FRACTIONAL-SECONDS)
        (cl-xml-vocabularies/xnum:check-numeral-digits
         s code code "a fraction of a second" :start pos :end digits)
        (if (= digits (1+ pos))
            (values 0 pos)
            (values (/ (parse-integer s :start (1+ pos) :end digits)
                       (expt 10 (- digits (1+ pos))))
                    digits)))
      (values 0 pos)))

(defun parse-fractional-seconds (s pos end)
  "Integer seconds plus an optional fraction, for the DURATION path
   (unbounded width, hence PARSE-INT-AT). Returns (values number
   new-pos). See %PARSE-FRACTION for why a bare dot is not consumed."
  (multiple-value-bind (int-part p2) (parse-int-at s pos end)
    (if (null int-part)
        (values nil p2)
        (multiple-value-bind (frac p3) (%parse-fraction s p2 end "FODT0002")
          (values (+ int-part frac) p3)))))

(defun %days-in-month (year month)
  "Gregorian days in MONTH of YEAR, or the largest possible when YEAR
   is NIL.

   YEAR NIL is xs:gMonthDay, which has no year: XSD 1.1 Part 2 §3.3.13
   applies the same Day-of-month Values constraint, but with no year to
   test the leap rule against, so `--02-29` is IN the lexical space
   (some year has that day) and `--02-30` is not."
  (case month
    (2 (if (or (null year)
               (and (zerop (mod year 4)) (not (zerop (mod year 100))))
               (zerop (mod year 400)))
           29 28))
    ((4 6 9 11) 30)
    (t 31)))

(defun %roll-forward-one-day (year month day)
  "Advance (YEAR MONTH DAY) by one day, carrying through month and
   year. Returns (values year month day)."
  (if (< day (%days-in-month year month))
      (values year month (1+ day))
      (if (< month 12)
          (values year (1+ month) 1)
          (values (1+ year) 1 1))))

(defun %parse-date-fields (s pos end)
  "yearFrag '-' monthFrag '-' dayFrag, with the Day-of-month
   Representations constraint applied — the calendar run shared by
   xs:date and xs:dateTime.

   Returns (values year month day new-pos), or (values nil nil nil pos)
   when the run is not in the lexical space. The constraint is carried
   here rather than by the caller because XSD states it as part of the
   lexical space (the spec's own equivalent regular expression
   explicitly does NOT enforce it, and says so)."
  (multiple-value-bind (year p1) (%parse-year-frag s pos end)
    (unless (and year (< p1 end) (char= (char s p1) #\-))
      (return-from %parse-date-fields (values nil nil nil pos)))
    (multiple-value-bind (month p2) (%parse-digits s (1+ p1) end 2)
      (unless (and month (<= 1 month 12) (< p2 end) (char= (char s p2) #\-))
        (return-from %parse-date-fields (values nil nil nil pos)))
      (multiple-value-bind (day p3) (%parse-digits s (1+ p2) end 2)
        (if (and day (<= 1 day (%days-in-month year month)))
            (values year month day p3)
            (values nil nil nil pos))))))

(defun %parse-clock-fields (s pos end)
  "The time-of-day run shared by xs:time and xs:dateTime — the sibling
   of %PARSE-DURATION-FIELDS, and here for the same reason: two
   parsers were carrying one machine between them, and only one of
   them had been taught the rules.

     [16]/[17] (hourFrag ':' minuteFrag ':' secondFrag) | endOfDayFrag
     [62]      endOfDayFrag ::= '24:00:00' ('.' '0'+)?

   Returns (values hours minutes seconds new-pos), or
   (values nil nil nil pos).

   Note what endOfDayFrag actually says: a fraction of ZEROS is legal,
   so `24:00:00.000` is in the space and `24:00:00.001` is not — a
   sharper rule than \"24:00 only with zero minutes and seconds\".
   HOURS 24 is returned AS 24; the rollover is the caller's business,
   because the two callers do different things with it (xs:dateTime
   advances the date, xs:time normalises to 00:00:00)."
  (multiple-value-bind (hours p1) (%parse-digits s pos end 2)
    (unless (and hours (<= hours 24) (< p1 end) (char= (char s p1) #\:))
      (return-from %parse-clock-fields (values nil nil nil pos)))
    (multiple-value-bind (minutes p2) (%parse-digits s (1+ p1) end 2)
      (unless (and minutes (<= minutes 59) (< p2 end) (char= (char s p2) #\:))
        (return-from %parse-clock-fields (values nil nil nil pos)))
      (multiple-value-bind (secs p3) (%parse-digits s (1+ p2) end 2)
        (unless (and secs (<= secs 59))
          (return-from %parse-clock-fields (values nil nil nil pos)))
        (multiple-value-bind (frac p4) (%parse-fraction s p3 end)
          (if (and (= hours 24) (not (and (zerop minutes) (zerop secs) (zerop frac))))
              (values nil nil nil pos)
              (values hours minutes (+ secs frac) p4)))))))

(defun %parse-tz-offset (s pos end sign)
  "The (('+'|'-') hh ':' mm) arm of timezoneFrag, POS just past the
   sign. Returns (values minutes new-pos), or NIL."
  (multiple-value-bind (hrs p2) (%parse-digits s pos end 2)
    (when (and hrs (< p2 end) (char= (char s p2) #\:))
      (multiple-value-bind (mins p3) (%parse-digits s (1+ p2) end 2)
        ;; minuteFrag is `[0-5] digit`, so 60 is out of the space on
        ;; its own account — separately from the hour bound. Dropping
        ;; this check leaves `+10:60` accepted while every hh>14 case
        ;; is correctly refused, which is what makes the two rules
        ;; worth spelling separately.
        (when (and mins (<= mins 59)
                   (or (<= hrs 13) (and (= hrs 14) (zerop mins))))
          (values (* sign (+ (* hrs 60) mins)) p3))))))

(defun parse-timezone (s pos end)
  "  [63] timezoneFrag ::= 'Z' | ('+' | '-') (('0' digit | '1' [0-3]) ':' minuteFrag | '14:00')

   XSD 1.0 SE §3.2.7.3 states the same rule in prose: \"the hour
   magnitude limited to at most 14, and the minute magnitude limited to
   at most 59, except that if the hour magnitude is 14, the minute
   value must be 0\". minuteFrag's own `[0-5] digit` is what rejects
   `+10:60`.

   Returns (values tz-minutes new-pos). A MALFORMED offset returns
   (values nil pos) — not advancing — exactly as an ABSENT one does.
   That conflation is safe only because every caller END-ANCHORS: an
   unconsumed `+15:00` leaves pos < end and the caller refuses. It was
   NOT safe before 2026-08-27, because PARSE-TIME-VALUE declared the
   returned position IGNORE, so xs:time accepted every out-of-range
   zone (and every kind of trailing garbage) that xs:date caught. If
   you add a caller, end-anchor it."
  (cond
    ((>= pos end) (values nil pos))
    ((char= (char s pos) #\Z) (values 0 (1+ pos)))
    ((or (char= (char s pos) #\+) (char= (char s pos) #\-))
     (multiple-value-bind (mins p)
         (%parse-tz-offset s (1+ pos) end (if (char= (char s pos) #\-) -1 1))
       (if mins (values mins p) (values nil pos))))
    (t (values nil pos))))

;;; --- xs:dateTime parser ---

(defun parse-datetime (s)
  "Parse an xs:dateTime lexical form, or NIL when S is not one.

     [16] dateTimeLexicalRep ::= yearFrag '-' monthFrag '-' dayFrag 'T'
                                 ((hourFrag ':' minuteFrag ':' secondFrag)
                                  | endOfDayFrag) timezoneFrag?

   The whole production is delegated: %PARSE-DATE-FIELDS carries the
   calendar run and the Day-of-month constraint, %PARSE-CLOCK-FIELDS
   the time-of-day run and the end-of-day rule, PARSE-TIMEZONE the
   offset and its ±14:00 bound. What is left here is the 'T', the
   end-anchor, and the T24 rollover.

   The T24 rollover is load-bearing and is applied only to an ALREADY
   VALID date: `2004-03-31T24:00:00` is `2004-04-01T00:00:00`."
  (when (null s) (return-from parse-datetime nil))
  (let ((end (length s)))
    (multiple-value-bind (year month day p1) (%parse-date-fields s 0 end)
      (when (and year (< p1 end) (char= (char s p1) #\T))
        (multiple-value-bind (hours minutes secs p2) (%parse-clock-fields s (1+ p1) end)
          (when hours
            (multiple-value-bind (tz p3) (parse-timezone s p2 end)
              (when (= p3 end)
                (when (= hours 24)
                  (setf hours 0)
                  (multiple-value-setq (year month day)
                    (%roll-forward-one-day year month day)))
                (%make-datetime :year year :month month :day day
                                :hours hours :minutes minutes
                                :seconds secs :timezone tz)))))))))

;;; --- xs:date parser ---

(defun parse-date (s)
  "Parse an xs:date lexical form, or NIL when S is not one.

     [18] dateLexicalRep ::= yearFrag '-' monthFrag '-' dayFrag timezoneFrag?

   Both historical defect classes are now structural rather than
   remembered: the calendar check (`2002-02-29` is not a date 2002
   has) lives in %PARSE-DATE-FIELDS, and the end-anchor below is what
   stops a valid PREFIX being accepted with the rest discarded — a
   full dateTime string like \"2026-08-20T10:30:00\" is not an xs:date."
  (when (null s) (return-from parse-date nil))
  (let ((end (length s)))
    (multiple-value-bind (year month day p1) (%parse-date-fields s 0 end)
      (when year
        (multiple-value-bind (tz p2) (parse-timezone s p1 end)
          (when (= p2 end)
            (%make-date :year year :month month :day day :timezone tz)))))))

;;; --- xs:time parser ---

(defun parse-time-value (s)
  "Parse an xs:time lexical form, or NIL when S is not one.

     [17] timeLexicalRep ::= ((hourFrag ':' minuteFrag ':' secondFrag)
                              | endOfDayFrag) timezoneFrag?

   END-ANCHORED since 2026-08-27. It was not, and the omission was a
   single `(declare (ignore p4))` on PARSE-TIMEZONE's returned
   position — the same defect PARSE-DATE had fixed on 2026-08-20 and
   this function never received. Everything after a well-formed prefix
   was discarded, so `11:11:1e0`, `11:11:11b33`, `11:11:111` and every
   out-of-range timezone parsed as a time.

   24:00:00 is a legal xs:time denoting midnight; its VALUE is
   00:00:00 (the hours slot's value space stops at 23), so unlike
   xs:dateTime there is no date to roll forward."
  (when (null s) (return-from parse-time-value nil))
  (let ((end (length s)))
    (multiple-value-bind (hours minutes secs p1) (%parse-clock-fields s 0 end)
      (when hours
        (multiple-value-bind (tz p2) (parse-timezone s p1 end)
          (when (= p2 end)
            (when (= hours 24) (setf hours 0))
            (%make-time :hours hours :minutes minutes
                        :seconds secs :timezone tz)))))))

;;; --- xs:duration parser ---

(defun %parse-duration-fields (s pos end table)
  "One ordered-designator section of a duration lexical form — the
   Y/M/D run before the T, or the H/M/S run after it; the two are the
   same machine with different tables, which is why this exists once.

   TABLE is a list of (designator rank fractional-ok). Parses
   number+designator pairs until END. Every component must START with
   a digit (XSD components are unsigned — the only sign in a duration
   is the leading one, and PARSE-INT-AT would happily consume an
   interior sign, so \"P-1Y\" parsed as minus-one years until
   2026-08-27). Designators must appear in strictly increasing rank,
   which enforces ORDER and AT-MOST-ONCE with one check; a fraction is
   legal only where FRACTIONAL-OK says so (seconds).

   Returns (values fields ok). Reaching END cleanly is the only
   success, so the section is end-anchored by construction — the old
   loops parsed a PREFIX and \"P1Yxyz\" was one year. Empty input
   is ok with no fields; the CALLER decides whether empty is legal."
  (let ((rank -1) (fields nil))
    (loop while (< pos end)
          do (unless (%ascii-digit-weight (char s pos))
               (return-from %parse-duration-fields (values nil nil)))
             (multiple-value-bind (n p2) (parse-fractional-seconds s pos end)
               (when (or (null n) (>= p2 end))
                 (return-from %parse-duration-fields (values nil nil)))
               (let ((entry (assoc (char s p2) table)))
                 (when (or (null entry)
                           (<= (second entry) rank)
                           (and (/= n (truncate n)) (not (third entry))))
                   (return-from %parse-duration-fields (values nil nil)))
                 (setf rank (second entry)
                       pos (1+ p2))
                 (push (cons (first entry) n) fields))))
    (values fields t)))

(defun parse-duration (s)
  "Parse xs:duration string: -?PnYnMnDTnHnMn.nS — or NIL when S is not
   in the xs:duration lexical space.

   STRICT since 2026-08-27, when the XSD instance validator became a
   caller (via *XS-BUILTIN-PARSERS*) and probing exposed what the old
   loops let through: unanchored parses (\"P1Yxyz\" = one year,
   tail ignored), zero components (\"P\", \"PT\"), designators
   out of order or repeated, fractions truncated onto H and M, and
   signed components. The rules live in %PARSE-DURATION-FIELDS; this
   function owns the sign, the P, the T boundary, and the two
   shape rules the sections cannot see — at least one component
   overall, and a T followed by at least one time component.

   The XPath cast path never met most of that: +CAST-LEXICAL-TESTS+
   gates yearMonthDuration and dayTimeDuration in /eval — but has no
   entry for plain duration, so `xs:duration(\"P\")` DID take the
   lenient core. One strict core now serves cast, validation, and the
   typed reader alike."
  (when (null s) (return-from parse-duration nil))
  (let ((end (length s)) (pos 0) (neg nil))
    (when (and (< pos end) (char= (char s pos) #\-))
      (setf neg t) (incf pos))
    ;; EXPECT-CHAR signals on a mismatch (pre-existing contract; the
    ;; strict wrappers and the cast path both catch errors)
    (setf pos (expect-char s pos end #\P))
    (let* ((tpos (position #\T s :start pos))
           (ymd-end (or tpos end)))
      (multiple-value-bind (ymd ok)
          (%parse-duration-fields s pos ymd-end
                                  '((#\Y 0 nil) (#\M 1 nil) (#\D 2 nil)))
        (unless ok (return-from parse-duration nil))
        (let ((hms nil))
          (when tpos
            (multiple-value-bind (f ok2)
                (%parse-duration-fields s (1+ tpos) end
                                        '((#\H 0 nil) (#\M 1 nil) (#\S 2 t)))
              ;; a T with no time component is invalid, which also
              ;; covers a trailing bare T
              (unless (and ok2 f) (return-from parse-duration nil))
              (setf hms f)))
          (unless (or ymd hms) (return-from parse-duration nil))
          (flet ((field (c set) (or (cdr (assoc c set)) 0)))
            (make-duration :negative-p neg
                           :years (field #\Y ymd)
                           :months (field #\M ymd)
                           :days (field #\D ymd)
                           :hours (truncate (field #\H hms))
                           :minutes (truncate (field #\M hms))
                           :seconds (field #\S hms))))))))

(defun duration-to-string (dur)
  "Convert a duration to its CANONICAL XPath string representation:
   -?PnYnMnDTnHnMn.nS.

   Canonical means normalised, which the first version of this
   function did not do — it wrote whatever components the lexical
   form happened to carry, so xs:yearMonthDuration(\"P24M\") printed
   \"P24M\" instead of \"P2Y\" and xs:dayTimeDuration(\"PT100M\")
   printed \"PT100M\" instead of \"PT1H40M\". XSD's value space for
   duration is a (months, seconds) PAIR, so the two sides normalise
   INDEPENDENTLY: months carry into years, and seconds carry up
   through minutes and hours into days. Days never carry into
   months — that conversion is not constant.

   Normalising here rather than at construction is deliberate: the
   value space is what the spec constrains, but the stored
   components feed duration arithmetic, and rewriting them at
   construction would be a much broader change than the canonical
   form requires."
  (let* ((total-months (+ (* 12 (dur-years dur)) (dur-months dur)))
         (total-seconds (+ (* 86400 (dur-days dur))
                           (* 3600 (dur-hours dur))
                           (* 60 (dur-minutes dur))
                           ;; The seconds are an xs:decimal, never a
                           ;; float: the scaling operators take a float
                           ;; factor exactly and round the product
                           ;; (internal record of 2026-12-08, decision of 2026-12-08), so the
                           ;; RATIONALIZE that read a float slot here
                           ;; went, and a float is refused.
                           (let ((s (dur-seconds dur)))
                             (unless (rationalp s)
                               (error "internal: a duration's seconds ~S are not an xs:decimal value" s))
                             s)))
         (zero-p (and (zerop total-months) (zerop total-seconds))))
    (multiple-value-bind (y mo) (floor total-months 12)
      (multiple-value-bind (d rem) (floor total-seconds 86400)
        (multiple-value-bind (h rem) (floor rem 3600)
          (multiple-value-bind (mi sec) (floor rem 60)
            (%write-canonical-duration dur y mo d h mi sec zero-p)))))))

(defun %canonical-seconds (sec)
  "The nonnegative seconds SEC of a duration (an exact rational below 60,
   after DURATION-TO-STRING's carry) as XSD 1.1 Part 2's canonical numeral,
   without its 'S' — duSecondCanonicalFragmentMap:
   unsignedNoDecimalPtCanonicalMap(s) when s is an integer, else
   unsignedDecimalPtCanonicalMap(s): the integer part, '.', and
   fractionDigitsCanonicalFragmentMap(s mod 1), the fraction's digits up
   to its LAST SIGNIFICANT one — no trailing zero. EXACT: the digits are
   the rational's own, never a double's through the host's ~F (internal record of 2026-12-08,
   decision of 2026-12-08). A decimal's denominator is 2^a x 5^b, and its fraction
   has max(a, b) places.
   A value that is NOT a finite decimal — a rational with another prime in
   its denominator, or anything not a rational — is REFUSED, an internal
   error: the seconds are an xs:decimal, and the operators that compute
   them round there (internal record of 2026-12-08, decision of 2026-12-08: PT1S div 3 printed through
   a double as PT0.3333333333333333S until then)."
  (unless (rationalp sec)
    (error "internal: a duration's seconds ~S are not an xs:decimal value" sec))
  (multiple-value-bind (int frac) (floor sec)
    (if (zerop frac)
        (format nil "~D" int)
        (let ((d (denominator frac)) (twos 0) (fives 0))
          (loop while (evenp d) do (setf d (ash d -1)) (incf twos))
          (loop while (zerop (mod d 5)) do (setf d (floor d 5)) (incf fives))
          (unless (= d 1)
            (error "internal: a duration's seconds ~S are not a finite decimal" sec))
          (let ((places (max twos fives)))
            (format nil "~D.~v,'0D" int places (* frac (expt 10 places))))))))

(defun %write-canonical-duration (dur y mo d h mi sec zero-p)
  (with-output-to-string (s)
    ;; A zero duration is never negative: xs:dayTimeDuration("-PT0S")
    ;; is canonically "PT0S", not "-PT0S".
    (when (and (dur-negative-p dur) (not zero-p)) (write-char #\- s))
    (write-char #\P s)
    (let ((sec (if (and (rationalp sec) (= sec (truncate sec)))
                   (truncate sec)
                   sec)))
      ;; Date part
      (when (plusp y) (format s "~DY" y))
      (when (plusp mo) (format s "~DM" mo))
      (when (plusp d) (format s "~DD" d))
      ;; Time part
      (when (or (plusp h) (plusp mi) (plusp sec))
        (write-char #\T s)
        (when (plusp h) (format s "~DH" h))
        (when (plusp mi) (format s "~DM" mi))
        ;; exactly, XSD's canonical seconds (internal record of 2026-12-08, decision of 2026-12-08)
        (when (plusp sec)
          (format s "~AS" (%canonical-seconds sec))))
      ;; If nothing was written after P, write zero form based on subtype
      (when (and (zerop y) (zerop mo) (zerop d)
                 (zerop h) (zerop mi) (zerop sec))
        (write-string (if (typep dur 'xpath-year-month-duration) "0M" "T0S") s)))))


(defun %write-seconds-value (stream sec)
  "Write SEC as canonical XPath seconds: two-digit integer part,
   fractional digits with no trailing zeros. Exact rationals render
   exactly (no float round-trip). Replaces a broken ~2,'0,3F
   directive whose comma placement made the decimal-places
   parameter the CHARACTER #\\0 (gap-34: every fractional-seconds
   rendering raised a raw TYPE-ERROR)."
  (multiple-value-bind (int frac) (truncate sec)
    (format stream "~2,'0D" int)
    (when (plusp frac)
      (write-char #\. stream)
      (loop with f = (rational frac)
            for i below 9
            while (plusp f)
            do (setf f (* f 10))
               (multiple-value-bind (d r) (truncate f)
                 (format stream "~D" d)
                 (setf f r))))))

(defun datetime-to-string (dt)
  "Convert an xpath-datetime to XPath string representation."
  (with-output-to-string (s)
    (format s "~A-~2,'0D-~2,'0DT~2,'0D:~2,'0D:"
            (%year-string (xpath-datetime-year dt)) (xpath-datetime-month dt)
            (xpath-datetime-day dt) (xpath-datetime-hours dt)
            (xpath-datetime-minutes dt))
    (%write-seconds-value s (xpath-datetime-seconds dt))
    (let ((tz (xpath-datetime-timezone dt)))
      (when tz
        (if (zerop tz)
            (write-char #\Z s)
            (format s "~C~2,'0D:~2,'0D"
                    (if (minusp tz) #\- #\+)
                    (truncate (abs tz) 60)
                    (mod (abs tz) 60)))))))

(defun %year-string (y)
  "Canonical XSD year: at least four digits, zero-padded, with the
   sign OUTSIDE the padding. ~4,'0D pads to four characters TOTAL,
   so it rendered year -12 as \"-012\"; and gYear/gYearMonth used a
   bare ~A, which rendered year 40 as \"40\" instead of \"0040\".
   Years beyond four digits keep all their digits."
  (if (minusp y)
      (format nil "-~4,'0D" (- y))
      (format nil "~4,'0D" y)))

(defun date-to-string (d)
  "Convert an xpath-date to string."
  (with-output-to-string (s)
    (format s "~A-~2,'0D-~2,'0D"
            (%year-string (xpath-date-year d))
            (xpath-date-month d) (xpath-date-day d))
    (let ((tz (xpath-date-timezone d)))
      (when tz
        (if (zerop tz)
            (write-char #\Z s)
            (format s "~C~2,'0D:~2,'0D"
                    (if (minusp tz) #\- #\+)
                    (truncate (abs tz) 60)
                    (mod (abs tz) 60)))))))

(defun time-to-string (tm)
  "Convert an xpath-time to string."
  (with-output-to-string (s)
    (format s "~2,'0D:~2,'0D:" (xpath-time-hours tm) (xpath-time-minutes tm))
    (%write-seconds-value s (xpath-time-seconds tm))
    (let ((tz (xpath-time-timezone tm)))
      (when tz
        (if (zerop tz)
            (write-char #\Z s)
            (format s "~C~2,'0D:~2,'0D"
                    (if (minusp tz) #\- #\+)
                    (truncate (abs tz) 60)
                    (mod (abs tz) 60)))))))

(defun parse-ym-duration (s)
  "Parse xs:yearMonthDuration: -?PnYnM — or NIL outside that lexical
   space.

   The RESTRICTION is lexical, not value-level, and until 2026-08-27
   this function did not apply it: it parsed a GENERAL duration and
   CHANGE-CLASSed the result, so \"P1DT2H\" came back as a
   yearMonthDuration CARRYING DAYS AND HOURS — a mislabeled value, not
   just a lenient parse. The XPath cast path never saw it
   (+CAST-LEXICAL-TESTS+ gates this type in /eval); the XSD instance
   validator, which has no such gate, did. The check is on the STRING
   because XSD restricts the FORM: \"P0D\" is invalid yMD even
   though its VALUE is zero."
  (when (and s (not (find #\D s)) (not (find #\T s)))
    (let ((dur (parse-duration s)))
      (when dur (change-class dur 'xpath-year-month-duration))
      dur)))

(defun parse-dt-duration (s)
  "Parse xs:dayTimeDuration: -?PnDTnHnMnS — or NIL outside that
   lexical space.

   Same repair as PARSE-YM-DURATION above: no Y designator, and no M
   BEFORE the T (a pre-T M is months; after T it is minutes and
   legal)."
  (when (and s
             (not (find #\Y s))
             (let ((m (position #\M s)) (tpos (position #\T s)))
               (or (null m) (and tpos (> m tpos)))))
    (let ((dur (parse-duration s)))
      (when dur (change-class dur 'xpath-day-time-duration))
      dur)))

;;; ===================================================================
;;; Recurring date parsers (g* family)
;;; ===================================================================

(defun parse-gday (s)
  "  [22] gDayLexicalRep ::= '---' dayFrag timezoneFrag?"
  (let ((end (length s)))
    (when (and (>= end 5) (string= s "---" :end1 3))
      (multiple-value-bind (day p1) (%parse-digits s 3 end 2)
        (when (and day (<= 1 day 31))
          (multiple-value-bind (tz p2) (parse-timezone s p1 end)
            (when (= p2 end)
              (%make-gday :day day :timezone tz))))))))

(defun parse-gmonth (s)
  "  [23] gMonthLexicalRep ::= '--' monthFrag timezoneFrag?

   The gMonthDay rejection is PARSE-TIMEZONE's job, not a lookahead:
   an earlier version rejected on \"char 4 is a dash\", which also
   rejected every gMonth with a NEGATIVE timezone. PARSE-TIMEZONE
   consumes to END only for a well-formed offset, so `--11-13` (a
   gMonthDay) still fails here because `-13` is not one."
  (let ((end (length s)))
    (when (and (>= end 4) (string= s "--" :end1 2))
      (multiple-value-bind (month p1) (%parse-digits s 2 end 2)
        (when (and month (<= 1 month 12))
          (multiple-value-bind (tz p2) (parse-timezone s p1 end)
            (when (= p2 end)
              (%make-gmonth :month month :timezone tz))))))))

(defun parse-gyear (s)
  "  [20] gYearLexicalRep ::= yearFrag timezoneFrag?"
  (let ((end (length s)))
    (multiple-value-bind (year p1) (%parse-year-frag s 0 end)
      (when year
        (multiple-value-bind (tz p2) (parse-timezone s p1 end)
          (when (= p2 end)
            (%make-gyear :year year :timezone tz)))))))

(defun parse-gyearmonth (s)
  "  [19] gYearMonthLexicalRep ::= yearFrag '-' monthFrag timezoneFrag?

   `--1999-12` is outside this space and used to be inside it: the old
   reader took the first `-` as the year's sign and the second as the
   start of a negative number, yielding year MINUS 1999. %PARSE-YEAR-FRAG
   requires four digits after at most one sign, so the second dash now
   has nowhere to go."
  (let ((end (length s)))
    (multiple-value-bind (year p1) (%parse-year-frag s 0 end)
      (when (and year (< p1 end) (char= (char s p1) #\-))
        (multiple-value-bind (month p2) (%parse-digits s (1+ p1) end 2)
          (when (and month (<= 1 month 12))
            (multiple-value-bind (tz p3) (parse-timezone s p2 end)
              (when (= p3 end)
                (%make-gyearmonth :year year :month month :timezone tz)))))))))

(defun parse-gmonthday (s)
  "  [21] gMonthDayLexicalRep ::= '--' monthFrag '-' dayFrag timezoneFrag?
        Constraint: Day-of-month Representations

   The constraint applies here with NO year, so February 29 is in the
   space and February 30 is not — see %DAYS-IN-MONTH's NIL-year arm."
  (let ((end (length s)))
    (when (and (>= end 7) (string= s "--" :end1 2))
      (multiple-value-bind (month p1) (%parse-digits s 2 end 2)
        (when (and month (<= 1 month 12) (< p1 end) (char= (char s p1) #\-))
          (multiple-value-bind (day p2) (%parse-digits s (1+ p1) end 2)
            (when (and day (<= 1 day (%days-in-month nil month)))
              (multiple-value-bind (tz p3) (parse-timezone s p2 end)
                (when (= p3 end)
                  (%make-gmonthday :month month :day day :timezone tz))))))))))

;;; ===================================================================
;;; Recurring date serializers
;;; ===================================================================

(defun tz-to-string (tz)
  "Format timezone for output: nil→\"\", 0→\"Z\", ±N→\"±hh:mm\"."
  (cond ((null tz) "")
        ((zerop tz) "Z")
        (t (let* ((neg (minusp tz))
                  (abs-tz (abs tz))
                  (h (truncate abs-tz 60))
                  (m (mod abs-tz 60)))
             (format nil "~:[+~;-~]~2,'0D:~2,'0D" neg h m)))))

(defun gday-to-string (x)
  (format nil "---~2,'0D~A" (xpath-gday-day x) (tz-to-string (xpath-gday-timezone x))))

(defun gmonth-to-string (x)
  (format nil "--~2,'0D~A" (xpath-gmonth-month x) (tz-to-string (xpath-gmonth-timezone x))))

(defun gyear-to-string (x)
  (format nil "~A~A" (%year-string (xpath-gyear-year x))
          (tz-to-string (xpath-gyear-timezone x))))

(defun gyearmonth-to-string (x)
  (format nil "~A-~2,'0D~A" (%year-string (xpath-gyearmonth-year x))
          (xpath-gyearmonth-month x)
          (tz-to-string (xpath-gyearmonth-timezone x))))

(defun gmonthday-to-string (x)
  (format nil "--~2,'0D-~2,'0D~A" (xpath-gmonthday-month x) (xpath-gmonthday-day x)
          (tz-to-string (xpath-gmonthday-timezone x))))

;;; ===================================================================
;;; Recurring date equality
;;; ===================================================================

;;; ===================================================================
;;; Duration arithmetic
;;; ===================================================================

(defun duration-total-months (dur)
  "Convert year-month portion to total months (signed)."
  (let ((m (+ (* (dur-years dur) 12)
              (dur-months dur))))
    (if (dur-negative-p dur) (- m) m)))

(defun duration-total-seconds (dur)
  "Convert day-time portion to total seconds (signed)."
  (let ((s (+ (* (dur-days dur) 86400)
              (* (dur-hours dur) 3600)
              (* (dur-minutes dur) 60)
              (dur-seconds dur))))
    (if (dur-negative-p dur) (- s) s)))

(defun days-from-civil (year month day)
  "Days from 1970-01-01 for a proleptic Gregorian date (astronomical
   year numbering). Exact for every year an xs:date can express.

   Howard Hinnant's `days_from_civil`, which is the algorithm rather
   than an approximation of it. This engine previously carried THREE
   hand-rolled variants of this calculation, each subtly different:

     * two used `365y + y/4 - y/100 + y/400` with a fixed -1
       correction after February — counting the CURRENT year's leap
       day even for dates before it, and treating every year as a leap
       year. Both errors are a day; they cancel in a leap year and do
       not otherwise, which is why the suite that would have caught it
       was outside the gate.
     * one used a month-offset table with no leap correction at all.
     * `truncate` throughout, which rounds toward zero and so gets the
       leap counts wrong for every BCE year.

   Nothing is delegated to the host's date library here on purpose:
   CL's universal time starts at 1900, carries no absent-timezone
   state, and cannot represent year 25252734927766555 — it is
   competent at ITS calendar, which is not XSD's. The host is used as
   an ORACLE in the tests instead, over the range where the two
   provably agree."
  (let* ((y (if (<= month 2) (1- year) year))
         (era (floor y 400))
         (year-of-era (- y (* era 400)))
         (day-of-year (+ (floor (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5)
                         (1- day)))
         (day-of-era (+ (* year-of-era 365)
                        (floor year-of-era 4)
                        (- (floor year-of-era 100))
                        day-of-year)))
    (+ (* era 146097) day-of-era -719468)))

(defun civil-from-days (days)
  "Inverse of DAYS-FROM-CIVIL. Returns (values year month day) in
   astronomical numbering. Present so the round-trip law is testable."
  (let* ((z (+ days 719468))
         (era (floor z 146097))
         (day-of-era (- z (* era 146097)))
         (year-of-era (floor (- day-of-era
                                (floor day-of-era 1460)
                                (- (floor day-of-era 36524))
                                (floor day-of-era 146096))
                             365))
         (y (+ year-of-era (* era 400)))
         (day-of-year (- day-of-era (+ (* 365 year-of-era)
                                       (floor year-of-era 4)
                                       (- (floor year-of-era 100)))))
         (mp (floor (+ (* 5 day-of-year) 2) 153))
         (d (+ (- day-of-year (floor (+ (* 153 mp) 2) 5)) 1))
         (m (+ mp (if (< mp 10) 3 -9))))
    (values (if (<= m 2) (1+ y) y) m d)))

(defun civil-days (year month day)
  "Days from 1970-01-01 for an xs:date/xs:dateTime YEAR, MONTH, DAY, as
   the TIMELINE counts them: the one door by which comparison,
   subtraction, min/max, map keys, distinct-values, grouping, facets and
   SPARQL order place a value.

   The year is taken AS WRITTEN. XSD 1.1 Part 2, The Seven-property
   Model: `A value of zero in the ·year· property represents the year 1
   BCE; a value of −1 represents the year 2 BCE, −2 is 3 BCE, etc.' —
   which is astronomical numbering, the numbering DAYS-FROM-CIVIL
   already uses, and ·timeOnTimeline· (E.3.4) takes `dt's ·year· − 1'
   for every year with no step at zero. This once went through an XSD
   1.0 conversion (no year zero: −0001 immediately before 0001) while
   parsing, the leap rule, date + duration and format-date took the
   year as written, so −0001-01-01 eq 0000-01-01 was true and a map
   with both as keys refused. F&O leaves crossing year 0000
   implementation-defined; this engine's choice is XSD 1.1, in every
   operation."
  (days-from-civil year month day))

(defun datetime-total-seconds (dt)
  "Total seconds from the epoch for dateTime subtraction.
   Exact: the day count comes from CIVIL-DAYS."
  (let* ((days (civil-days (xpath-datetime-year dt)
                           (xpath-datetime-month dt)
                           (xpath-datetime-day dt))))
    (+ (* days 86400)
       (* (xpath-datetime-hours dt) 3600)
       (* (xpath-datetime-minutes dt) 60)
       (xpath-datetime-seconds dt)
       ;; Timezone offset in seconds (subtract to normalize to UTC)
       (if (xpath-datetime-timezone dt)
           (* -60 (xpath-datetime-timezone dt))
           0))))

(defun date-total-seconds (dt)
  "Total seconds from the epoch for date subtraction."
  (let* ((days (civil-days (xpath-date-year dt)
                           (xpath-date-month dt)
                           (xpath-date-day dt))))
    (+ (* days 86400)
       (if (xpath-date-timezone dt)
           (* -60 (xpath-date-timezone dt))
           0))))

(defun make-duration-from-months (months)
  "Create a yearMonthDuration from total months (signed)."
  (make-year-month-duration
   :negative-p (minusp months)
   :years (truncate (abs months) 12)
   :months (mod (abs months) 12)))

(defun make-duration-from-seconds (seconds)
  "Create a dayTimeDuration from total seconds (signed)."
  (let* ((neg (minusp seconds))
         (s (abs seconds))
         (int-s (if (integerp s) s (truncate s)))
         (frac (if (integerp s) 0 (- s int-s))))
    (make-day-time-duration
     :negative-p neg
     :days (truncate int-s 86400)
     :hours (mod (truncate int-s 3600) 24)
     :minutes (mod (truncate int-s 60) 60)
     :seconds (+ (mod int-s 60) (if (zerop frac) 0 frac)))))

(defun duration-kind-of (d)
  "The SUBTYPE of D as a keyword, or NIL for a bare xs:duration."
  (cond ((typep d 'xpath-year-month-duration) :year-month)
        ((typep d 'xpath-day-time-duration) :day-time)
        (t nil)))

(defun combined-duration-kind (a &optional (b a))
  "The subtype a result built from A and B should carry.

   Asked of the TYPES, not of the values. `duration-add` and friends
   used to decide by \"which total is zero\" — which is right whenever
   some part is non-zero and says NOTHING when everything is zero, so
   P0Y + P0Y produced a dayTimeDuration and a zero dayTimeDuration
   scaled by anything produced a yearMonthDuration. Both are the right
   VALUE with the wrong TYPE, and the corpus asserts the lexical form,
   which is where the type shows."
  (let ((ka (duration-kind-of a)) (kb (duration-kind-of b)))
    (cond ((and ka kb (eq ka kb)) ka)
          ((and ka (null kb)) nil)
          ((and kb (null ka)) nil)
          (t nil))))

(defun duration-over-limit-p (d)
  "T iff duration D is beyond the engine's declared duration limit: its
   total months or its total seconds exceed a signed 64-bit integer in
   magnitude. An IMPLEMENTATION limit, declared rather than discovered:
   F&O 3.1 §9.7.1 Limits and precision lets a processor limit the
   digits of the xs:integer months and xs:decimal seconds a duration's
   value space is made of, and requires err:FODT0002 on overflow. The
   suite probes exactly this edge — P768614336404564651Y is
   (2^63-1)/12 years rounded up, the first year count whose month total
   overflows.

   The ONE judgment of the limit, asked by the cast
   (EVAL::CAST-IMPLEMENTATION-LIMIT, which held it inline as
   +MAX-INT64+ until 2026-10-08) and by every arithmetic result: the
   operators (EVAL::DURATION-ARITHMETIC-RESULT) and fn:sum / fn:avg's
   own adder (FN::XPATH-ADD), which sits below the evaluator in the load
   order — the reason the judgment lives here, beside the value."
  (let ((bound 9223372036854775807))
    (or (> (abs (duration-total-months d)) bound)
        (> (abs (duration-total-seconds d)) bound))))

(defun duration-add (a b)
  "Add two durations of ONE subtype — two xs:yearMonthDuration values or two
   xs:dayTimeDuration values — the result carrying it, even when every
   component is zero: op:add-yearMonthDurations and op:add-dayTimeDurations,
   the only additions of two durations XPath 3.1 B.2 maps.

   Every caller refuses any other pair before it asks: `+' and `-'
   (EVAL::REQUIRE-MATCHED-DURATION-KIND, XPTY0004, `If the types of the
   operands, after evaluation, are not a valid combination for the given
   operator, according to the rules in B.2 Operator Mapping, a type error is
   raised'), fn:sum and fn:avg (FORG0006 for a bare xs:duration or a mix of
   the two subtypes: `Duration values must either all be
   xs:yearMonthDuration values or must all be xs:dayTimeDuration values').
   So the three arms that inferred a subtype from the VALUES of a bare or
   mixed pair had no door, and were deleted on 2026-12-15 after a cell
   proved each refusal came first; such a pair is an error here (ECASE)."
  (ecase (combined-duration-kind a b)
    (:day-time
     (make-duration-from-seconds (+ (duration-total-seconds a)
                                    (duration-total-seconds b))))
    (:year-month
     (make-duration-from-months (+ (duration-total-months a)
                                   (duration-total-months b))))))

(defun round-months-half-toward-positive-infinity (x)
  "Round a month count the way F&O rounds duration scaling.

   Half goes toward +INF — the fn:round rule — which is neither of
   the two obvious choices, and two corpus cases pin it between them:

     P2Y11M * 2.3  =  80.5 months -> 81  (P6Y9M)
     P10Y1M div -2 = -60.5 months -> -60 (-P5Y)

   CL's ROUND is half-to-even and gets the second while missing the
   first; rounding away from zero does the reverse."
  (floor (+ x 1/2)))

(defun duration-divide-by-number (dur n round-seconds)
  "Divide a duration by a number. The result keeps DUR's subtype.
   ROUND-SECONDS, a function of (QUOTIENT DIVIDEND), makes the exact
   seconds quotient the xs:decimal the duration stores: the engine's
   decimal division rounding (TM:ROUND-TO-DECIMAL-DIVISION), which this
   system, below typed-math, is handed rather than calls (internal record of 2026-12-08,
   decision of 2026-12-08: PT1S div 3 stored 1/3, no decimal)."
  (flet ((seconds ()
           (funcall round-seconds (/ (duration-total-seconds dur) n)
                    (duration-total-seconds dur))))
    (cond
      ((eq (duration-kind-of dur) :year-month)
       (make-duration-from-months
        (round-months-half-toward-positive-infinity
         (/ (duration-total-months dur) n))))
      ((eq (duration-kind-of dur) :day-time)
       (make-duration-from-seconds (seconds)))
      ;; yearMonth duration
      ((zerop (duration-total-seconds dur))
       (make-duration-from-months
        (round-months-half-toward-positive-infinity (/ (duration-total-months dur) n))))
      ;; dayTime duration
      ((zerop (duration-total-months dur))
       (make-duration-from-seconds (seconds)))
      ;; Mixed
      (t
       (let ((months (round-months-half-toward-positive-infinity
                       (/ (duration-total-months dur) n)))
             (seconds (seconds)))
         (let ((neg (or (minusp months) (minusp seconds))))
           (make-duration
            :negative-p neg
            :years (truncate (abs months) 12)
            :months (mod (abs months) 12)
            :days (truncate (abs seconds) 86400)
            :hours (mod (truncate (abs seconds) 3600) 24)
            :minutes (mod (truncate (abs seconds) 60) 60)
            :seconds (mod (abs seconds) 60))))))))

(defun duration-multiply (dur n round-seconds)
  "Multiply a duration by a number. The result keeps DUR's subtype.
   ROUND-SECONDS, a function of (PRODUCT DIVIDEND), makes the exact
   seconds product the xs:decimal the duration stores, as
   DURATION-DIVIDE-BY-NUMBER's (internal record of 2026-12-08, decision of 2026-12-08)."
  (flet ((seconds ()
           (funcall round-seconds (* (duration-total-seconds dur) n)
                    (duration-total-seconds dur))))
    (cond
      ((eq (duration-kind-of dur) :year-month)
       (make-duration-from-months
        (round-months-half-toward-positive-infinity
         (* (duration-total-months dur) n))))
      ((eq (duration-kind-of dur) :day-time)
       (make-duration-from-seconds (seconds)))
      ((zerop (duration-total-seconds dur))
       (make-duration-from-months
        (round-months-half-toward-positive-infinity (* (duration-total-months dur) n))))
      ((zerop (duration-total-months dur))
       (make-duration-from-seconds (seconds)))
      (t
       (let ((months (round-months-half-toward-positive-infinity
                       (* (duration-total-months dur) n)))
             (seconds (seconds)))
         (let ((neg (or (minusp months) (minusp seconds))))
           (make-duration
            :negative-p neg
            :years (truncate (abs months) 12)
            :months (mod (abs months) 12)
            :days (truncate (abs seconds) 86400)
            :hours (mod (truncate (abs seconds) 3600) 24)
            :minutes (mod (truncate (abs seconds) 60) 60)
            :seconds (mod (abs seconds) 60))))))))

(defun duration-negate (dur)
  "Negate a duration, preserving subtype."
  (let ((initargs (list :negative-p (not (dur-negative-p dur))
                        :years (dur-years dur) :months (dur-months dur)
                        :days (dur-days dur) :hours (dur-hours dur)
                        :minutes (dur-minutes dur) :seconds (dur-seconds dur))))
    (apply #'make-instance (type-of dur) initargs)))

;;; ===================================================================
;;; Duration / DateTime comparison
;;; ===================================================================

(defun duration-equal-p (a b)
  "True if two durations are equal."
  (and (= (duration-total-months a) (duration-total-months b))
       (= (duration-total-seconds a) (duration-total-seconds b))))

(defun duration-order (a b)
  "-1, 0 or 1 as duration A is below, equal to or above duration B: months
   first, then seconds. THE ONE ORDER OF DURATIONS. F&O 4.0 `Comparing
   durations' orders every pair this way (`the months as the primary key and
   the seconds as the [secondary] key'); for two values of one 3.1 subtype —
   the only pairs 3.1's op:yearMonthDuration-less-than and
   op:dayTimeDuration-less-than order — one of the two keys is zero on both
   sides, so the same comparison is theirs. Asked by DURATION-LESS-P (the
   `lt' operator's duration methods, xsl:sort through it, schema facets) and
   by FN::%COMPARE-ATOMIC-40 (fn:compare, the 4.0 `lt' on other types, the
   sort family and XQuery's order by). Until 2026-12-15 the sort family and
   order by ordered durations by their lexical or printed form, so PT10H
   sorted before PT9H."
  (let ((ma (duration-total-months a)) (mb (duration-total-months b)))
    (cond ((< ma mb) -1)
          ((> ma mb) 1)
          (t (let ((sa (duration-total-seconds a)) (sb (duration-total-seconds b)))
               (cond ((< sa sb) -1) ((> sa sb) 1) (t 0)))))))

(defun duration-less-p (a b)
  "True if duration A is less than duration B, by the one order of durations
   (DURATION-ORDER). Its three arms (yearMonth only, dayTime only, months
   then seconds) were that order case by case until 2026-12-15."
  (minusp (duration-order a b)))

(defun datetime-to-seconds (dt)
  "Convert a dateTime to a canonical seconds value for comparison.
   No leap seconds — XSD has none."
  (let* ((y (xpath-datetime-year dt))
         (m (xpath-datetime-month dt))
         (d (xpath-datetime-day dt))
         (total-days (civil-days y m d))
         (total-secs (+ (* total-days 86400)
                        (* (xpath-datetime-hours dt) 3600)
                        (* (xpath-datetime-minutes dt) 60)
                        (xpath-datetime-seconds dt)))
         (tz (xpath-datetime-timezone dt)))
    ;; Adjust for timezone (convert to UTC)
    (if tz (- total-secs (* tz 60)) total-secs)))

(defun gregorian-starting-seconds (g)
  "The STARTING INSTANT of a Gregorian value G, in seconds, its timezone
   applied (an absent one reads as Z). F&O 3.1 §9.4.10-§9.4.14 define
   op:gYearMonth-equal … op:gDay-equal as op:dateTime-equal over starting
   instants `calculated by supplying the missing components … from the
   xs:dateTime template' xxxx-xx-01T00:00:00 (gYearMonth), xxxx-01-01T00:00:00
   (gYear), 1972-xx-xxT00:00:00 (gMonthDay), 1972-xx-01T00:00:00 (gMonth),
   1972-12-xxT00:00:00 (gDay). Until 2026-10-08 gYear, gYearMonth and
   gMonthDay compared their LEXICAL forms and gMonth and gDay their
   timezone slots, so xs:gYear('2015Z') eq xs:gYear('2015') was false under
   an implicit timezone of Z (QT3 same-key-016..020's distinct-values)."
  (multiple-value-bind (year month day)
      (etypecase g
        (xpath-gyear (values (xpath-gyear-year g) 1 1))
        (xpath-gyearmonth (values (xpath-gyearmonth-year g) (xpath-gyearmonth-month g) 1))
        (xpath-gmonth (values 1972 (xpath-gmonth-month g) 1))
        (xpath-gmonthday (values 1972 (xpath-gmonthday-month g) (xpath-gmonthday-day g)))
        (xpath-gday (values 1972 12 (xpath-gday-day g))))
    (let ((tz (dt-timezone g)))
      (- (* (civil-days year month day) 86400)
         (if tz (* tz 60) 0)))))

(defun any-datetime-to-seconds (dt)
  "Convert any datetime type (dateTime, date, time, and the five Gregorian
   types by their STARTING INSTANT, GREGORIAN-STARTING-SECONDS) to seconds
   for comparison. An absent timezone reads as Z here; the implicit
   timezone is the caller's (XFN:DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ)."
  (etypecase dt
    ((or xpath-gyear xpath-gyearmonth xpath-gmonth xpath-gmonthday xpath-gday)
     (gregorian-starting-seconds dt))
    (xpath-datetime (datetime-to-seconds dt))
    (xpath-date (date-total-seconds dt))
    (xpath-time
     (let ((total (+ (* (xpath-time-hours dt) 3600)
                     (* (xpath-time-minutes dt) 60)
                     (xpath-time-seconds dt)))
           (tz (xpath-time-timezone dt)))
       (if tz (- total (* tz 60)) total)))))
