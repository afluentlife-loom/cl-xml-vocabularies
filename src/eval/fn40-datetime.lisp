;;;; fn40-datetime.lisp — F&O 4.0's date/time additions: fn:seconds
;;;; (spec:fn-40#func-seconds “fn:seconds” @overview), fn:build-dateTime (spec:fn-40#func-build-dateTime “fn:build-dateTime” @overview), fn:unix-dateTime
;;;; (spec:fn-40#func-unix-dateTime “fn:unix-dateTime” @overview), fn:parts-of-dateTime (spec:fn-40#func-parts-of-dateTime) and
;;;; fn:civil-timezone (spec:fn-40#func-civil-timezone “fn:civil-timezone” @overview); fn:duration-to-seconds (
;;;; spec:fn-40#func-duration-to-seconds “fn:duration-to-seconds” @overview) and fn:days-in-month (spec:fn-40#func-days-in-month “fn:days-in-month” @overview), new in the draft of
;;;; 13 October 2026.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026; the last two functions from the draft of
;;;; 13 October 2026.
;;;;
;;;; WHY THIS FILE IS IN src/eval. fn:build-dateTime writes the lexical form
;;;; of the value its fields select and hands it to the engine's ONE
;;;; constructor pipeline (APPLY-XS-CONSTRUCTOR), so a field `outside the
;;;; permitted range specified by the target date/time datatype' is refused
;;;; by the datatype's own rules and not by a second copy of them.
;;;;
;;;; fn:civil-timezone answers from the civil time-zone database tz.lisp
;;;; reads (David's decision, 2026-10-19: "go with the reader over
;;;; zoneinfo, pin tzdata"), through *CIVIL-TIMEZONE-RESOLVER*, which a host
;;;; may rebind. From 2026-10-12 until then no time-zone data was read and
;;;; every place was err:FODT0004.

(in-package #:cl-xml-vocabularies/eval)

;;; ------------------------------------------------------------------
;;; spec:fn-40#func-seconds “fn:seconds” @section
;;; ------------------------------------------------------------------

(defun %fn40-decimal-argument (value function)
  "VALUE, a function's xs:decimal argument, as a rational: an integer or
   a decimal as it is, an untyped value (a string here) by its lexical form, and a finite
   xs:double or xs:float by its value — spec:xpath-40#id-coercion-rules “Coercion Rules”: `The coercion
   rules now allow any numeric type to be implicitly converted to any
   other, for example an xs:double is accepted where the required type is
   xs:decimal.' err:XPTY0004 for anything else, NaN and the infinities
   among them: they have no decimal."
  (let ((v (xt:unwrap value)))
    (cond ((integerp v) v)
          ((xn:xpath-decimal-p v)
           (/ (xn:xpath-decimal-value v) (expt 10 (xn:xpath-decimal-scale v))))
          ((rationalp v) v)
          ((and (floatp v) (xn:finite-p v)) (rational v))
          ((stringp v)
           (%fn40-decimal-argument
            (or (ignore-errors (cast-value v "decimal"))
                (coded-error "err:XPTY0004 — ~a: not an xs:decimal: ~s" function value))
            function))
          (t (coded-error "err:XPTY0004 — ~a: not an xs:decimal: ~s" function value)))))

(defun %fn40-single (value function)
  "VALUE as its one item, NIL for the empty sequence; err:XPTY0004 for a
   longer sequence."
  (cond ((and (consp value) (cdr value))
         (coded-error "err:XPTY0004 — ~a: a sequence of ~d items where one is required" function (length value)))
        ((consp value) (car value))
        (t value)))

(defun fn-ns:|seconds| (value)
  "fn:seconds($value as xs:decimal?) as xs:dayTimeDuration?
   (spec:fn-40#func-seconds “fn:seconds”)

   `If $value is the empty sequence, the function returns the empty
   sequence. Otherwise, the function returns an xs:dayTimeDuration value
   whose length in seconds is equal to $value. If $value is negative then
   the result will be a negative duration.'"
  (let ((item (%fn40-single value "fn:seconds")))
    (when item
      (cl-xml-vocabularies/datetime:make-duration-from-seconds
       (%fn40-decimal-argument item "fn:seconds")))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#func-duration-to-seconds “fn:duration-to-seconds” @section (the draft of 13 October 2026)
;;; ------------------------------------------------------------------

(defun fn-ns:|duration-to-seconds| (value)
  "fn:duration-to-seconds($value as xs:dayTimeDuration?) as xs:decimal?
   (spec:fn-40#func-duration-to-seconds “fn:duration-to-seconds”)

   `If $value is the empty sequence, the function returns the empty
   sequence. Otherwise, the function returns the total number of seconds
   in $value, including any fractional part. If $value is negative, the
   result is negative.' The formal equivalent is `$value div
   xs:dayTimeDuration('PT1S')', an xs:decimal: boxed, so that 90 seconds
   is the decimal 90 and not the integer. The inverse of fn:seconds."
  (let* ((item (%fn40-single value "fn:duration-to-seconds"))
         (duration (and item
                        (xt:unwrap
                         (if (%untyped-atomic-p item)
                             (cast-untyped-for-typed-parameter
                              item "dayTimeDuration" "xs:dayTimeDuration?")
                             item)))))
    (when item
      (unless (typep duration 'cl-xml-vocabularies/datetime:xpath-day-time-duration)
        (coded-error "err:XPTY0004 — fn:duration-to-seconds: not an xs:dayTimeDuration: ~s" item))
      (xn:make-xpath-decimal
       (cl-xml-vocabularies/datetime:duration-total-seconds duration)))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#func-build-dateTime “fn:build-dateTime” @section and spec:fn-40#func-parts-of-dateTime
;;; ------------------------------------------------------------------

(defparameter +datetime-record-fields+
  '("year" "month" "day" "hours" "minutes" "seconds" "timezone")
  "The fields of fn:dateTime-record, in the draft's order.")

(defparameter +datetime-field-sets+
  '((("year" "month" "day" "hours" "minutes" "seconds") . :date-time)
    (("year" "month" "day") . :date)
    (("year") . :year)
    (("year" "month") . :year-month)
    (("month") . :month)
    (("month" "day") . :month-day)
    (("day") . :day)
    (("hours" "minutes" "seconds") . :time))
  "spec:fn-40#func-build-dateTime “fn:build-dateTime”'s eight sets of non-empty fields, each with the kind of
   Gregorian value it delivers; every one takes an `optional timezone'.")

(defparameter +datetime-kind-constructors+
  '((:date-time . "dateTime") (:date . "date") (:year . "gYear")
    (:year-month . "gYearMonth") (:month . "gMonth") (:month-day . "gMonthDay")
    (:day . "gDay") (:time . "time") (:date-time-stamp . "dateTimeStamp"))
  "The constructor APPLY-XS-CONSTRUCTOR is asked for, by kind.
   :DATE-TIME-STAMP is a :DATE-TIME with a timezone: `If all seven
   components are non-empty … then the result will be of type
   xs:dateTimeStamp' (spec:fn-40#func-build-dateTime “fn:build-dateTime”).")

(defun %datetime-integer-field (value name)
  "The integer a year, month, day, hours or minutes field holds. `The
   standard coercion rules apply, so (for example) the integral components
   may be supplied as xs:double values'."
  (let ((v (xt:unwrap value)))
    (cond ((integerp v) v)
          ((and (realp v) (= v (round v))) (round v))
          ;; an untyped value — a field read from a node — is cast
          ((stringp v)
           (or (ignore-errors (xt:unwrap (cast-value v "integer")))
               (coded-error "err:XPTY0004 — fn:build-dateTime: the ~a field is not an integer: ~s" name value)))
          (t (coded-error "err:XPTY0004 — fn:build-dateTime: the ~a field is not an integer: ~s" name value)))))

(defun %datetime-seconds-text (value)
  "The seconds field as a dateTime's lexical seconds: two integer digits
   and the fraction, if any. A value outside 0 to 60 is written as it is
   and refused by the datatype."
  (let* ((seconds (%fn40-decimal-argument value "fn:build-dateTime"))
         (whole (floor (abs seconds)))
         (fraction (- (abs seconds) whole)))
    (with-output-to-string (out)
      (format out "~:[~;-~]~2,'0d" (minusp seconds) whole)
      (unless (zerop fraction)
        (write-char #\. out)
        (loop until (zerop fraction)
              do (multiple-value-bind (digit rest) (floor (* fraction 10))
                   (write-char (digit-char digit) out)
                   (setf fraction rest)))))))

(defun %datetime-timezone-text (value)
  "The timezone field as a lexical timezone. `A dynamic error is raised
   [err:FODT0003] if the timezone component of $value is outside the range
   -PT14H to PT14H' — the check fn:adjust-dateTime-to-timezone makes."
  (let ((minutes (cl-xml-vocabularies/fn::timezone-duration-minutes
                  (if (stringp (xt:unwrap value))
                      (cast-value (xt:unwrap value) "dayTimeDuration")
                      value))))
    (if (zerop minutes)
        "Z"
        (format nil "~:[+~;-~]~2,'0d:~2,'0d" (minusp minutes)
                (floor (abs minutes) 60) (mod (abs minutes) 60)))))

(defun %datetime-lexical (kind fields)
  "The lexical form of the Gregorian KIND whose components FIELDS — an
   alist from field name to value — gives, without its timezone. A year is
   written with four digits at least; `the year before 0001 CE is numbered
   zero'."
  (flet ((int (name) (%datetime-integer-field (cdr (assoc name fields :test #'string=)) name))
         (two (n) (format nil "~:[~;-~]~2,'0d" (minusp n) (abs n))))
    (let ((year (and (assoc "year" fields :test #'string=)
                     (let ((y (int "year"))) (format nil "~:[~;-~]~4,'0d" (minusp y) (abs y)))))
          (time (and (assoc "hours" fields :test #'string=)
                     (format nil "~a:~a:~a" (two (int "hours")) (two (int "minutes"))
                             (%datetime-seconds-text (cdr (assoc "seconds" fields :test #'string=)))))))
      (ecase kind
        (:date-time (format nil "~a-~a-~aT~a" year (two (int "month")) (two (int "day")) time))
        (:date (format nil "~a-~a-~a" year (two (int "month")) (two (int "day"))))
        (:year year)
        (:year-month (format nil "~a-~a" year (two (int "month"))))
        (:month (format nil "--~a" (two (int "month"))))
        (:month-day (format nil "--~a-~a" (two (int "month")) (two (int "day"))))
        (:day (format nil "---~a" (two (int "day"))))
        (:time time)))))

(defun %datetime-record-fields (record)
  "The non-empty fields of the fn:dateTime-record RECORD as an alist, in
   the draft's order: `Components that are not required may either be
   absent from the supplied map, or may be set to the empty sequence.'"
  (loop for name in +datetime-record-fields+
        ;; atomized: the record's fields are atomic, and a field may be
        ;; supplied as a node (QT4 fn-build-dateTime-…-from-nodes)
        for value = (%fn40-single (atomize (%fn40-single (xm:map-lookup record name)
                                                         "fn:build-dateTime"))
                                  "fn:build-dateTime")
        when value collect (cons name value)))

(defun fn-ns:|build-dateTime| (value)
  "fn:build-dateTime($value as fn:dateTime-record?) as (xs:dateTime |
   xs:date | xs:time | xs:gYear | xs:gYearMonth | xs:gMonth | xs:gMonthDay
   | xs:gDay)?  (spec:fn-40#func-build-dateTime “fn:build-dateTime”)

   `If $value is the empty sequence, the function returns the empty
   sequence.' Otherwise `a Gregorian value based on the supplied component
   values': err:FODT0005 `if the set of fields that are non-empty in
   $value is not one of the sets' of +DATETIME-FIELD-SETS+; err:FODT0003
   for the timezone; err:FORG0001 `if any other component of $value is
   outside the permitted range specified by the target date/time
   datatype' — the datatype's own refusal, of the lexical form the fields
   give. `Midnight must be expressed with the hours value set to zero, not
   24.' `If all seven components are non-empty … then the result will be
   of type xs:dateTimeStamp.'"
  (let ((record (%fn40-single value "fn:build-dateTime")))
    (when record
      (unless (xm:xdm-map-p record)
        (coded-error "err:XPTY0004 — fn:build-dateTime: not a dateTime record: ~s" record))
      (let* ((fields (%datetime-record-fields record))
             (timezone (cdr (assoc "timezone" fields :test #'string=)))
             (names (remove "timezone" (mapcar #'car fields) :test #'string=))
             (kind (cdr (assoc names +datetime-field-sets+ :test #'equal))))
        (unless kind
          (error "err:FODT0005 — fn:build-dateTime: the fields ~{~a~^, ~} are not those of a Gregorian type"
                 (mapcar #'car fields)))
        (let ((zone (if timezone (%datetime-timezone-text timezone) ""))
              (hours (cdr (assoc "hours" fields :test #'string=))))
          (when (and hours (eql (%datetime-integer-field hours "hours") 24))
            (error "err:FORG0001 — fn:build-dateTime: midnight is hours 0, not 24"))
          (let ((lexical (concatenate 'string (%datetime-lexical kind fields) zone))
                (constructor (cdr (assoc (if (and timezone (eq kind :date-time)) :date-time-stamp kind)
                                         +datetime-kind-constructors+))))
            ;; the constructor pipeline refuses by signalling or by
            ;; answering nothing; either is the datatype's refusal
            (or (ignore-errors (apply-xs-constructor constructor lexical))
                (error "err:FORG0001 — fn:build-dateTime: ~s is not a valid xs:~a" lexical constructor))))))))

(defun %gregorian-parts (value)
  "The components of the Gregorian VALUE as a plist of the record's
   fields, :TIMEZONE in minutes; NIL when VALUE is no Gregorian value."
  (typecase value
    (cl-xml-vocabularies/datetime:xpath-datetime
     (list :year (cl-xml-vocabularies/datetime:dt-year value)
           :month (cl-xml-vocabularies/datetime:dt-month value)
           :day (cl-xml-vocabularies/datetime:dt-day value)
           :hours (cl-xml-vocabularies/datetime:dt-hours value)
           :minutes (cl-xml-vocabularies/datetime:dt-minutes value)
           :seconds (cl-xml-vocabularies/datetime:dt-seconds value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-date
     (list :year (cl-xml-vocabularies/datetime:dt-year value)
           :month (cl-xml-vocabularies/datetime:dt-month value)
           :day (cl-xml-vocabularies/datetime:dt-day value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-time
     (list :hours (cl-xml-vocabularies/datetime:dt-hours value)
           :minutes (cl-xml-vocabularies/datetime:dt-minutes value)
           :seconds (cl-xml-vocabularies/datetime:dt-seconds value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-gyear
     (list :year (cl-xml-vocabularies/datetime::xpath-gyear-year value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-gyearmonth
     (list :year (cl-xml-vocabularies/datetime::xpath-gyearmonth-year value)
           :month (cl-xml-vocabularies/datetime::xpath-gyearmonth-month value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-gmonth
     (list :month (cl-xml-vocabularies/datetime::xpath-gmonth-month value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-gmonthday
     (list :month (cl-xml-vocabularies/datetime::xpath-gmonthday-month value)
           :day (cl-xml-vocabularies/datetime::xpath-gmonthday-day value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))
    (cl-xml-vocabularies/datetime:xpath-gday
     (list :day (cl-xml-vocabularies/datetime::xpath-gday-day value)
           :timezone (cl-xml-vocabularies/datetime:dt-timezone value)))))

(defun fn-ns:|parts-of-dateTime| (value)
  "fn:parts-of-dateTime($value as (xs:dateTime | xs:date | xs:time |
   xs:gYear | xs:gYearMonth | xs:gMonth | xs:gMonthDay | xs:gDay)?)
   as fn:dateTime-record?  spec:fn-40#func-parts-of-dateTime (implements)

   `If $value is the empty sequence, the function returns the empty
   sequence. Otherwise, the function returns a record whose fields are as
   follows. If a particular component is not present in the value, the
   corresponding field in the returned record will be the empty
   sequence.' All seven fields are present; the timezone is an
   xs:dayTimeDuration, as fn:timezone-from-dateTime gives it."
  (let* ((item (%fn40-single value "fn:parts-of-dateTime"))
         (gregorian (xt:unwrap item))
         (parts (and item (%gregorian-parts gregorian))))
    (when item
      (unless parts
        (coded-error "err:XPTY0004 — fn:parts-of-dateTime: not a Gregorian value: ~s" item))
      (xm:map-from-pairs
       (loop for name in +datetime-record-fields+
             for key in '(:year :month :day :hours :minutes :seconds :timezone)
             for part = (getf parts key)
             collect (cons name
                           (if (and part (string= name "timezone"))
                               (cl-xml-vocabularies/datetime:make-duration-from-seconds (* 60 part))
                               part)))))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#func-days-in-month “fn:days-in-month” @section (the draft of 13 October 2026)
;;; ------------------------------------------------------------------

(defun fn-ns:|days-in-month| (value)
  "fn:days-in-month($value as (xs:dateTime | xs:date | xs:gYearMonth)?)
   as xs:integer?  (spec:fn-40#func-days-in-month “fn:days-in-month”)

   `Otherwise, the function returns the number of days in the month
   identified by the year and month components of the local value of
   $value: 28, 29, 30, or 31.' The year and month are %GREGORIAN-PARTS',
   as the formal equivalent reads them through fn:parts-of-dateTime, and
   the count is the datetime kernel's: `The Gregorian calendar is applied
   to all years, including negative ones', the year 0000 a leap year. Any
   other Gregorian type — one without both a year and a month — is
   err:XPTY0004, as the declared type makes it."
  (let* ((item (%fn40-single value "fn:days-in-month"))
         (gregorian (and item
                         (xt:unwrap
                          ;; an untyped value is cast to each alternative of
                          ;; the choice in order (spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”)
                          (if (%untyped-atomic-p item)
                              (cast-untyped-for-choice-parameter
                               item '("dateTime" "date" "gYearMonth")
                               "(xs:dateTime | xs:date | xs:gYearMonth)?")
                              item)))))
    (when item
      (unless (typep gregorian '(or cl-xml-vocabularies/datetime:xpath-datetime
                                    cl-xml-vocabularies/datetime:xpath-date
                                    cl-xml-vocabularies/datetime:xpath-gyearmonth))
        (coded-error "err:XPTY0004 — fn:days-in-month: not an xs:dateTime, xs:date or xs:gYearMonth: ~s" item))
      (let ((parts (%gregorian-parts gregorian)))
        (cl-xml-vocabularies/datetime::%days-in-month (getf parts :year) (getf parts :month))))))

(defun %civil-from-unix-days (days)
  "(values YEAR MONTH DAY) of the proleptic Gregorian date DAYS days after
   1970-01-01 (DAYS any integer, negative before it). The era arithmetic of
   H. Hinnant's civil_from_days: a 400-year era is 146097 days exactly, and
   a year counted from 1 March puts the leap day last. YEAR 0 is 1 BCE, as
   XSD 1.1 counts it (xs:dateTime's `-0001' is 2 BCE)."
  (let* ((z (+ days 719468))
         (era (floor z 146097))
         (doe (- z (* era 146097)))
         (yoe (floor (- doe (floor doe 1460) (- (floor doe 36524)) (floor doe 146096)) 365))
         (doy (- doe (+ (* 365 yoe) (floor yoe 4) (- (floor yoe 100)))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (day (1+ (- doy (floor (+ (* 153 mp) 2) 5))))
         (month (if (< mp 10) (+ mp 3) (- mp 9)))
         (year (+ yoe (* era 400) (if (<= month 2) 1 0))))
    (values year month day)))

;;; ------------------------------------------------------------------
;;; spec:fn-40#func-unix-dateTime “fn:unix-dateTime” @section
;;; ------------------------------------------------------------------

(defun fn-ns:|unix-dateTime| (&optional value)
  "fn:unix-dateTime($value as xs:integer? := 0)
   as xs:dateTimeStamp  (spec:fn-40#func-unix-dateTime “fn:unix-dateTime”)

   `The function returns a dateTime value in UTC timezone for the Unix
   time specified by $value in milliseconds', the draft's equivalent being
   xs:dateTime('1970-01-01T00:00:00Z') + ($value otherwise 0) *
   seconds(0.001). `Unix time does not account for leap seconds. It
   assumes that every day has 86,400 seconds.' Since the draft of 28
   October 2026 $value is xs:integer, `allowing instants before 1970' (`A
   negative value denotes an instant before 1970-01-01T00:00:00Z'); it was
   xs:nonNegativeInteger, and a negative value XPTY0004, until then
   (internal record of 2026-11-04 S3). The date is %CIVIL-FROM-UNIX-DAYS's, on the proleptic
   Gregorian calendar xs:dateTime is defined on, so neither direction has
   a floor: DECODE-UNIVERSAL-TIME takes no instant before 1900."
  (let* ((item (%fn40-single value "fn:unix-dateTime"))
         (milliseconds (if item (xt:unwrap item) 0)))
    (unless (integerp milliseconds)
      (coded-error "err:XPTY0004 — fn:unix-dateTime: not an xs:integer: ~s" value))
    (multiple-value-bind (seconds fraction) (floor milliseconds 1000)
      (multiple-value-bind (days second-of-day) (floor seconds 86400)
        (multiple-value-bind (year month day) (%civil-from-unix-days days)
          (multiple-value-bind (hour rest) (floor second-of-day 3600)
            (multiple-value-bind (minute second) (floor rest 60)
              (apply-xs-constructor
               "dateTimeStamp"
               (format nil "~:[~;-~]~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d~[~:;.~:*~3,'0d~]Z"
                       (minusp year) (abs year) month day hour minute second fraction)))))))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#func-civil-timezone “fn:civil-timezone” @section
;;; ------------------------------------------------------------------

(defvar *civil-timezone-resolver* 'tz-civil-timezone-resolver
  "The source of civil time zones: a function of an xs:dateTime that HAS a
   timezone and of a place — an IANA timezone name, or NIL for the dynamic
   context's default place — returning the offset from UTC in conventional
   use there and then, in SECONDS east of UTC (a local mean time is not a
   whole number of minutes), or NIL when it has no information for that
   place and time. NIL here means no source at all.

   spec:fn-40#func-civil-timezone “fn:civil-timezone”: `The result of the function is the civil timezone
   offset applicable to the given date/time and place, as determined by
   the IANA timezone database or an alternative authoritative source.'
   The default, TZ-CIVIL-TIMEZONE-RESOLVER, reads that database
   (src/eval/tz.lisp: an override, the system zoneinfo, the pinned
   tzdata); a host binds another for an evaluation, as it binds
   XSLT:*STREAM-SOURCE-RESOLVER*.")

(defun fn-ns:|civil-timezone| (value &optional place)
  "fn:civil-timezone($value as xs:dateTime, $place as xs:string? := ())
   as xs:dayTimeDuration  (spec:fn-40#func-civil-timezone “fn:civil-timezone”)

   The offset *CIVIL-TIMEZONE-RESOLVER* gives for $value and $place. `If
   the supplied $value has no timezone then the implicit timezone from the
   dynamic context is used. This is unrelated to the timezone applicable
   to the requested $place.' `If the $place argument is empty then the
   default place from the dynamic context is used': the resolver is given
   NIL and answers for the host's default place. err:FODT0004 `if no
   timezone information is available for the given date/time and place':
   the resolver raises it for a place it does not hold, and it is raised
   here when the resolver answers NIL or none is bound."
  (let* ((item (xt:unwrap (%fn40-single value "fn:civil-timezone")))
         (place-item (%fn40-single place "fn:civil-timezone"))
         (place-name (and place-item (xt:unwrap place-item))))
    (unless (typep item 'cl-xml-vocabularies/datetime:xpath-datetime)
      (coded-error "err:XPTY0004 — fn:civil-timezone: not an xs:dateTime: ~s" value))
    (unless (or (null place-name) (stringp place-name))
      (coded-error "err:XPTY0004 — fn:civil-timezone: the place is not a string: ~s" place))
    (let* ((instant (if (cl-xml-vocabularies/datetime:dt-timezone item)
                        item
                        (cl-xml-vocabularies/fn::adjust-datetime-tz
                         item (cl-xml-vocabularies/fn::get-implicit-timezone-minutes))))
           (seconds (and *civil-timezone-resolver*
                         (funcall *civil-timezone-resolver* instant place-name))))
      (unless (integerp seconds)
        (error "err:FODT0004 — fn:civil-timezone: no timezone information is available for ~:[the default place~;~:*~a~]~:[ (no time-zone source is bound)~;~]"
               place-name *civil-timezone-resolver*))
      (cl-xml-vocabularies/datetime:make-duration-from-seconds seconds))))
