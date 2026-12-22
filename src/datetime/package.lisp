;;;; package.lisp — XPath date/time/duration types.

(defpackage #:cl-xml-vocabularies/datetime
  (:use #:cl)
  (:export
   ;; Types
   #:xpath-datetime #:xpath-date #:xpath-time
   #:xpath-duration #:xpath-year-month-duration #:xpath-day-time-duration
   ;; Recurring date types (g* family)
   #:xpath-gday #:xpath-gday-p #:xpath-gday-day #:xpath-gday-timezone
   #:xpath-gmonth #:xpath-gmonth-p #:xpath-gmonth-month #:xpath-gmonth-timezone
   #:xpath-gyear #:xpath-gyear-p #:xpath-gyear-year #:xpath-gyear-timezone
   #:xpath-gyearmonth #:xpath-gyearmonth-p #:xpath-gyearmonth-year #:xpath-gyearmonth-month #:xpath-gyearmonth-timezone
   #:xpath-gmonthday #:xpath-gmonthday-p #:xpath-gmonthday-month #:xpath-gmonthday-day #:xpath-gmonthday-timezone
   ;; Duration constructors
   #:make-duration #:make-year-month-duration #:make-day-time-duration
   ;; Parsers
   #:parse-datetime #:parse-date #:parse-time-value
   #:parse-duration #:parse-ym-duration #:parse-dt-duration
   #:parse-gday #:parse-gmonth #:parse-gyear #:parse-gyearmonth #:parse-gmonthday
   ;; Accessors — dateTime
   #:dt-year #:dt-month #:dt-day
   #:dt-hours #:dt-minutes #:dt-seconds #:dt-timezone
   ;; Accessor — any Gregorian value (spec:fn-40#component-extraction-dateTime “Extracting components of dates and times”)
   #:gregorian-value-p #:gregorian-component
   ;; Accessors — duration
   #:dur-years #:dur-months #:dur-days
   #:dur-hours #:dur-minutes #:dur-seconds
   #:dur-negative-p
   ;; String conversion
   #:duration-to-string #:datetime-to-string
   #:date-to-string #:time-to-string
   #:gday-to-string #:gmonth-to-string #:gyear-to-string
   #:gyearmonth-to-string #:gmonthday-to-string
   ;; Duration arithmetic
   #:duration-add #:duration-divide-by-number
   #:duration-multiply #:duration-negate
   #:duration-total-months #:duration-total-seconds
   #:duration-over-limit-p
   ;; Calendar kernel — one exact conversion, everything else on top.
   #:days-from-civil #:civil-from-days #:civil-days
   #:make-duration-from-seconds #:make-duration-from-months
   ;; DateTime/Date/Time total-seconds (for subtraction)
   #:datetime-total-seconds #:date-total-seconds
   ;; Comparison. Instants are compared above this package, where the
   ;; implicit timezone is (CL-XML-VOCABULARIES/FN:INSTANT-EQUAL-P,
   ;; INSTANT-LESS-P); ANY-DATETIME-TO-SECONDS reads an absent one as Z.
   #:duration-equal-p #:duration-less-p #:duration-order
   #:gregorian-starting-seconds
   #:any-datetime-to-seconds))
