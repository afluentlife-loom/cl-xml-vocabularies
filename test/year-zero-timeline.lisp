;;;; year-zero-timeline.lisp — years before 1, numbered as XSD 1.1 numbers
;;;; them, in every operation that places a date or time on the timeline.
;;;;
;;;; THE JUDGMENT. XSD 1.1 Part 2, The Seven-property Model: `A value of
;;;; zero in the ·year· property represents the year 1 BCE; a value of −1
;;;; represents the year 2 BCE, −2 is 3 BCE, etc.' Equality and order are
;;;; by ·timeOnTimeline· (Appendix E, Time on timeline), which takes
;;;; `dt's ·year· − 1' for EVERY year, with no step at zero, and counts
;;;; leap days with ·div· (flooring) and ·daysInMonth· on the year as
;;;; written. So 0000 is a leap year, −0001 and 0000 are two years, and
;;;; −0004 is a leap year while −0005 is not.
;;;;
;;;; WHY THIS SUITE. The engine shipped holding both numberings: parsing,
;;;; the leap rule, date + duration and format-date took the year as
;;;; written; comparison, subtraction, map keys, distinct-values and
;;;; grouping went through an XSD 1.0 conversion (no year zero: −0001 the
;;;; year before 0001). So xs:date('-0001-01-01') eq xs:date('0000-01-01')
;;;; was true and a map with both as keys refused with XQDY0137. The W3C
;;;; suites never paired the two paths. The repair removed the conversion
;;;; at the one function every timeline door reaches (DATETIME:CIVIL-DAYS).
;;;;
;;;; WHERE THE EXPECTATIONS COME FROM. Not from the engine's own day count
;;;; (Hinnant's era arithmetic in DAYS-FROM-CIVIL): from SPEC-TIME-ON-TIMELINE
;;;; and SPEC-DAYS-IN-MONTH below, transcribed step by step from the two
;;;; spec functions as a count of years plus a sum of month lengths — a
;;;; different algorithm for the same answer. Every cell's expected value
;;;; is computed from them; none is typed, except the PROBE table (the
;;;; review's own queries), whose rows are transcribed with their warrant.
;;;;
;;;; THE DOORS, each probed at its own surface: XPath value and general
;;;; comparison, subtraction, min/max, sort, deep-equal, index-of, map
;;;; constructor and map:merge keys, distinct-values, XQuery group by,
;;;; XSLT for-each-group and key(), a schema facet (minInclusive through
;;;; schema-aware XSLT), SPARQL FILTER, and the timezone adjusters.
;;;;
;;;; FALSIFIED. With the XSD 1.0 conversion put back in DATETIME:CIVIL-DAYS
;;;; (tools/falsify.lisp, removal named in this record's results) the
;;;; cells that cross year 0 go red and the rest stay green; the counts
;;;; are in the investigation record that built this suite.

(defpackage #:year-zero-timeline
  (:use #:cl)
  (:export #:check #:run-cells #:spec-time-on-timeline #:spec-days-in-month))

(in-package #:year-zero-timeline)

(defun spec-days-in-month (y m)
  "XSD 1.1 Part 2, auxiliary functions, ·daysInMonth·: `29 when m is 2 and
   y is evenly divisible by 400, or is evenly divisible by 4 but not by
   100', 28 for any other February, 30 for April, June, September and
   November, 31 otherwise. Y as written: year 0 is evenly divisible by 400."
  (cond ((= m 2)
         (if (or (zerop (mod y 400))
                 (and (zerop (mod y 4)) (not (zerop (mod y 100)))))
             29 28))
        ((member m '(4 6 9 11)) 30)
        (t 31)))

(defun spec-time-on-timeline (year &optional month day (hour 0) (minute 0) (second 0) tz)
  "XSD 1.1 Part 2, Appendix E, Time on timeline, step by step: `Let yr be
   1971 when dt's ·year· is absent, and dt's ·year· − 1 otherwise, mo be
   12 or dt's ·month·, similarly, da be ·daysInMonth·(yr+1, mo) − 1 or
   (dt's ·day·) − 1, similarly' ... `Subtract ·timezoneOffset· from mi
   when ·timezoneOffset· is not absent.' `Set ToTl to 31536000 × yr.'
   `Add 86400 × (yr ·div· 400 − yr ·div· 100 + yr ·div· 4) to ToTl.'
   `Add 86400 × Summ < mo ·daysInMonth·(yr + 1, m) to ToTl' `Add 86400 ×
   da to ToTl.' `Add 3600 × hr + 60 × mi + se to ToTl.'
   ·div· floors (CL's FLOOR). TZ is the offset in minutes, or NIL."
  (let* ((yr (if year (1- year) 1971))
         (mo (or month 12))
         (da (if day (1- day) (1- (spec-days-in-month (1+ yr) mo))))
         (mi (if tz (- minute tz) minute))
         (totl (* 31536000 yr)))
    (incf totl (* 86400 (+ (- (floor yr 400) (floor yr 100)) (floor yr 4))))
    (incf totl (* 86400 (loop for m from 1 below mo
                              sum (spec-days-in-month (1+ yr) m))))
    (incf totl (* 86400 da))
    (+ totl (* 3600 hour) (* 60 mi) second)))

(defun spec-civil-from-seconds (s)
  "The inverse of SPEC-TIME-ON-TIMELINE on whole days and seconds, by search
   over the spec model itself (no second calendar algorithm): (values year
   month day hour minute second)."
  (let ((y (1+ (floor s 31556952))))
    (loop while (> (spec-time-on-timeline y 1 1) s) do (decf y))
    (loop while (<= (spec-time-on-timeline (1+ y) 1 1) s) do (incf y))
    (let ((m 1))
      (loop while (and (< m 12) (<= (spec-time-on-timeline y (1+ m) 1) s)) do (incf m))
      (multiple-value-bind (days rest) (floor (- s (spec-time-on-timeline y m 1)) 86400)
        (multiple-value-bind (h rest2) (floor rest 3600)
          (multiple-value-bind (mi se) (floor rest2 60)
            (values y m (1+ days) h mi se)))))))

(defun tz-string (tz)
  "TZ in minutes as XSD writes it: none, Z, or ±hh:mm."
  (cond ((null tz) "")
        ((zerop tz) "Z")
        (t (multiple-value-bind (h m) (floor (abs tz) 60)
             (format nil "~:[+~;-~]~2,'0d:~2,'0d" (minusp tz) h m)))))

(defun lexical (v)
  "The lexical form of a value plist (:type T :y :m :d :h :mi :s :tz)."
  (destructuring-bind (&key type y m d (h 0) (mi 0) (s 0) tz) v
    (let ((yy (format nil "~:[~;-~]~4,'0d" (minusp y) (abs y))))
      (ecase type
        (:date (format nil "~a-~2,'0d-~2,'0d~a" yy m d (tz-string tz)))
        (:datetime (format nil "~a-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d~a"
                           yy m d h mi s (tz-string tz)))
        (:gyear (format nil "~a~a" yy (tz-string tz)))
        (:gyearmonth (format nil "~a-~2,'0d~a" yy m (tz-string tz)))))))

(defun constructor (v)
  "The XPath constructor call for value plist V."
  (format nil "xs:~a('~a')"
          (ecase (getf v :type)
            (:date "date") (:datetime "dateTime") (:gyear "gYear") (:gyearmonth "gYearMonth"))
          (lexical v)))

(defun position-of (v)
  "V's ·timeOnTimeline·, by the spec model."
  (destructuring-bind (&key type y m d (h 0) (mi 0) (s 0) tz) v
    (ecase type
      ((:date :datetime) (spec-time-on-timeline y m d h mi s tz))
      (:gyear (spec-time-on-timeline y nil nil 0 0 0 tz))
      (:gyearmonth (spec-time-on-timeline y m nil 0 0 0 tz)))))

(defun day-time-duration (seconds)
  "The canonical xs:dayTimeDuration for a whole number of SECONDS (F&O's
   canonical form: PT0S for zero, no zero components)."
  (if (zerop seconds)
      "PT0S"
      (multiple-value-bind (days rest) (floor (abs seconds) 86400)
        (multiple-value-bind (h rest2) (floor rest 3600)
          (multiple-value-bind (mi s) (floor rest2 60)
            (with-output-to-string (o)
              (when (minusp seconds) (write-char #\- o))
              (write-char #\P o)
              (when (plusp days) (format o "~dD" days))
              (when (plusp rest)
                (write-char #\T o)
                (when (plusp h) (format o "~dH" h))
                (when (plusp mi) (format o "~dM" mi))
                (when (plusp s) (format o "~dS" s)))))))))

(defparameter +probe-cells+
  '(("xs:double('1e309') eq 1e309" "true")
    ("xs:decimal('1' || string-join((1 to 309) ! '0')) eq xs:double('INF')" "true" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("count(distinct-values((xs:decimal('1' || string-join((1 to 309) ! '0')), xs:double('INF'))))" "2" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("count(distinct-values((xs:float('0.1'), 0.1, xs:double('0.1'))))" "2" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("count(distinct-values((xs:double('0.1'), 0.1, xs:float('0.1'))))" "2" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("count(distinct-values((0.1, xs:double('0.1'), xs:float('0.1'))))" "1" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("map:size(map:merge((map{xs:float('0.1'):1}, map{0.1:2}, map{xs:double('0.1'):3})))" "3" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("map:size(map:merge((map{xs:double('-0'):1}, map{0:2})))" "1")
    ("map:size(map:merge((map{xs:double('INF'):1}, map{xs:float('INF'):2})))" "1")
    ("map:size(map:merge((map{xs:double('NaN'):1}, map{xs:float('NaN'):2})))" "1")
    ("xs:float('16777217') eq 16777217" "true" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("16777217 eq xs:float('16777216')" "true" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("count(distinct-values((16777217, xs:float('16777216'), 16777216)))" "2" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("for $x in (16777217, xs:float('16777216'), 16777216) group by $k := $x return count($x)" "2 | 1" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("for $x in (16777216, xs:float('16777216'), 16777217) group by $k := $x return count($x)" "2 | 1" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("index-of((16777217, 16777216), xs:float('16777216'))" "1 | 2" :unasserted "numeric equality or keys across numeric types: another change's area, and F&O 3.1 and 4.0 differ")
    ("xs:date('2000-02-29') + xs:yearMonthDuration('P1Y')" "2001-02-28")
    ("xs:date('2000-03-31') - xs:yearMonthDuration('P1M')" "2000-02-29")
    ("xs:date('-0001-12-31') + xs:dayTimeDuration('P1D')" "0000-01-01")
    ("xs:date('0001-01-01') - xs:dayTimeDuration('P1D')" "0000-12-31")
    ("xs:date('-0004-02-28') + xs:dayTimeDuration('P1D')" "-0004-02-29")
    ("xs:date('-0005-02-28') + xs:dayTimeDuration('P1D')" "-0005-03-01")
    ("xs:date('0001-01-01') - xs:date('-0001-01-01')" "P731D")
    ("xs:dateTime('2000-01-31T24:00:00')" "2000-02-01T00:00:00")
    ("xs:dateTime('1999-12-31T23:59:59.999Z') + xs:dayTimeDuration('PT0.001S')" "2000-01-01T00:00:00Z")
    ("format-date(xs:date('2006-01-30'), '[w]', (), 'ISO', ())" "5")
    ("format-date(xs:date('2006-01-01'), '[W]', (), 'ISO', ())" "52")
    ("format-date(xs:date('2021-01-03'), '[W]-[F1]', (), 'ISO', ())" "53-7")
    ("format-date(xs:date('-0001-01-01'), '[F1] [d]')" "5 1")
    ("xs:yearMonthDuration('P1M') * 0.5" "P1M")
    ("xs:yearMonthDuration('-P1M') * 0.5" "P0M")
    ("xs:yearMonthDuration('P1M') div 2" "P1M")
    ("xs:dayTimeDuration('PT1S') div 3" "PT0.333333333333333333S")
    ("xs:date('2000-01-01+14:00') eq xs:date('1999-12-31-10:00')" "true")
    ("adjust-date-to-timezone(xs:date('0001-01-01+14:00'), xs:dayTimeDuration('-PT14H'))" "0000-12-30-14:00")
    ("xs:dateTime('2000-01-01T00:00:00') - xs:dateTime('1999-12-31T00:00:00+01:00')" "P1DT1H")
    ("string(xs:double('1e21')), string(xs:double('1e-7')), string(xs:double('123456.7')), string(xs:float('1e6')), string(xs:float('3.4028235e38')), string(xs:double('4.9e-324'))" "1.0E21 | 1.0E-7 | 123456.7 | 1.0E6 | 3.4028235E38 | 5.0E-324")
    ("xs:double('2.2250738585072011e-308') eq xs:double('2.2250738585072014e-308')" "false")
    ("xs:float('1.17549435e-38'), xs:float('1e-46'), xs:float('3.4028236e38')" "1.1754944E-38 | 0 | INF")
    ("round(2.5), round(-2.5), round(xs:double('-0.4')), round-half-to-even(2.5), round-half-to-even(xs:double('0.125'), 2), round(1.005e0, 2), round-half-to-even(xs:float('2.5e0'), 0)" "3 | -2 | -0 | 2 | 0.12 | 1 | 2")
    ("xs:decimal(xs:double('0.1'))" "0.1000000000000000055511151231257827021181583404541015625")
    ("1 div 3" "0.333333333333333333")
    ("xs:integer(xs:double('1e20'))" "100000000000000000000")
    ("-7 idiv 2, -7 mod 2, 7 mod -2, xs:double('-7') mod 2, 5.5 mod -2" "-3 | -1 | 1 | -1 | 1.5")
    ("xs:date('0001-01-01') - xs:date('0000-01-01')" "P366D")
    ("xs:date('0000-01-01') - xs:date('-0001-01-01')" "P365D")
    ("xs:date('-0001-01-01') + xs:dayTimeDuration('P366D')" "0000-01-02")
    ("xs:date('-0001-01-01') + (xs:date('0001-01-01') - xs:date('-0001-01-01'))" "0001-01-01")
    ("xs:date('0001-01-01') - xs:dayTimeDuration('P731D')" "-0001-01-01")
    ("xs:date('0000-03-01') - xs:date('0000-02-28')" "P2D")
    ("xs:date('-0001-03-01') - xs:date('-0001-02-28')" "P1D")
    ("xs:date('-0004-03-01') - xs:date('-0004-02-28')" "P2D")
    ("xs:date('-0004-02-29')" "-0004-02-29")
    ("xs:date('-0001-02-29')" (:error "FORG0001"))
    ("xs:date('0000-02-29')" "0000-02-29")
    ("xs:date('-0001-12-31') lt xs:date('0000-01-01')" "true")
    ("xs:dateTime('0000-01-01T00:00:00Z') - xs:dateTime('-0001-12-31T00:00:00Z')" "P1D")
    ("xs:dateTime('0001-01-01T00:00:00Z') - xs:dateTime('-0001-12-31T00:00:00Z')" "P367D")
    ("year-from-date(xs:date('-0001-12-31') + xs:dayTimeDuration('P1D'))" "0")
    ("xs:date('-0001-06-15') + xs:yearMonthDuration('P1Y')" "0000-06-15")
    ("xs:date('-0001-06-15') + xs:yearMonthDuration('P2Y')" "0001-06-15")
    ("format-date(xs:date('0000-01-01'), '[Y] [F1] [d]')" "0 6 1")
    ("format-date(xs:date('0001-01-01'), '[Y] [F1] [d]')" "1 1 1")
    ("count(distinct-values((xs:date('0000-01-01'), xs:date('-0001-12-31') + xs:dayTimeDuration('P1D'))))" "1")
    ("map:size(map{xs:date('0000-01-01'):1, xs:date('-0001-01-01'):2})" "2")
    ("xs:date('-0001-01-01') eq xs:date('0000-01-01')" "false")
    ("xs:gYear('0000') eq xs:gYear('-0001')" "false")
    ("days-from-duration(xs:date('2000-03-01') - xs:date('1900-03-01'))" "36525")
    ("xs:date('12000-01-01') - xs:date('2000-01-01')" "P3652425D"))
  "The review's own probes, recovered verbatim from its session: the corner
   queries it wrote from laws (two different canonical values are not equal;
   a + (b - a) = b; equality used for keys is transitive), each run as
   string-join((Q) ! string(.), ' | '), the way it ran them.

   WARRANT, row by row. The calendar rows that place a value on the timeline
   are also asserted, with DERIVED expectations, by the generated cells; here
   they hold the answers XSD 1.1 gives (the review's table). The other rows
   hold the answers the review judged right (double and float parsing,
   rounding, idiv and mod signs, month-end clamping, 24:00:00, duration
   scaling, ISO weeks): a regression floor, not a derivation. Rows marked
   :UNASSERTED are run and printed but not counted: numeric equality and
   numeric keys across types, where F&O 3.1 and 4.0 differ and another change
   is working.")

(defun value-sets ()
  "Per type, the values the pair cells range over: the years around zero
   (−5 common, −4 leap, −1 common, 0 leap, 1 common) at the year's ends and
   around February, so every year boundary and leap day near zero is
   crossed; dateTime adds a timezone pair that is ONE instant across the
   year boundary (0000-01-01T05:00:00+10:00 is −0001-12-31T19:00:00Z)."
  (let ((years '(-5 -4 -1 0 1)))
    (list
     (cons :date
           (loop for y in years
                 append (append (list (list :type :date :y y :m 1 :d 1)
                                      (list :type :date :y y :m 2 :d 28))
                                (when (= 29 (spec-days-in-month y 2))
                                  (list (list :type :date :y y :m 2 :d 29)))
                                (list (list :type :date :y y :m 3 :d 1)
                                      (list :type :date :y y :m 12 :d 31)))))
     (cons :datetime
           (append
            (loop for y in '(-1 0 1)
                  append (list (list :type :datetime :y y :m 1 :d 1 :tz 0)
                               (list :type :datetime :y y :m 12 :d 31 :h 23 :mi 59 :s 59 :tz 0)))
            (list (list :type :datetime :y 0 :m 1 :d 1 :h 5 :tz 600)
                  (list :type :datetime :y -1 :m 12 :d 31 :h 19 :tz 0))))
     (cons :gyear (loop for y in years collect (list :type :gyear :y y)))
     (cons :gyearmonth
           (loop for y in '(-1 0 1)
                 append (list (list :type :gyearmonth :y y :m 1)
                              (list :type :gyearmonth :y y :m 12)))))))

(defun pair-cells (type a b)
  "The XQuery cells for values A and B of TYPE, one per door, each expected
   value computed from their ·timeOnTimeline· positions. Order, subtraction,
   min, sort and order by only for the ordered types (date, dateTime)."
  (let* ((ca (constructor a)) (cb (constructor b))
         (pa (position-of a)) (pb (position-of b))
         (same (= pa pb))
         (bool (lambda (x) (if x "true" "false")))
         (cells
           (list
            (list :eq (format nil "~a eq ~a" ca cb) (funcall bool same))
            (list :general (format nil "~a = ~a" ca cb) (funcall bool same))
            (list :deep-equal (format nil "deep-equal(~a, ~a)" ca cb) (funcall bool same))
            (list :index-of (format nil "count(index-of((~a), ~a))" ca cb) (if same "1" "0"))
            (list :map-constructor (format nil "map:size(map{~a:1, ~a:2})" ca cb)
                  (if same '(:error "XQDY0137") "2"))
            (list :map-merge (format nil "map:size(map:merge((map{~a:1}, map{~a:2})))" ca cb)
                  (if same "1" "2"))
            (list :distinct-values (format nil "count(distinct-values((~a, ~a)))" ca cb)
                  (if same "1" "2"))
            (list :group-by (format nil "count(for $x in (~a, ~a) group by $k := $x return $k)" ca cb)
                  (if same "1" "2")))))
    (when (member type '(:date :datetime))
      (let ((earlier (if (< pb pa) b a)))
        (setf cells
              (append cells
                      (list (list :lt (format nil "~a lt ~a" ca cb) (funcall bool (< pa pb)))
                            (list :subtract (format nil "~a - ~a" cb ca) (day-time-duration (- pb pa))))
                      (unless same
                        (list (list :min (format nil "string(min((~a, ~a)))" cb ca) (lexical earlier))
                              (list :sort (format nil "string(sort((~a, ~a))[1])" cb ca) (lexical earlier))
                              (list :order-by (format nil "string((for $x in (~a, ~a) order by $x return $x)[1])" cb ca)
                                    (lexical earlier))))))))
    cells))

(defun adjusted-lexical (v tz)
  "V adjusted to timezone TZ (minutes), by the spec model: the same instant,
   written in TZ. A date is its 00:00:00 instant, adjusted, then its date part
   (F&O fn:adjust-date-to-timezone)."
  (multiple-value-bind (y m d h mi s) (spec-civil-from-seconds (+ (position-of v) (* 60 tz)))
    (lexical (if (eq (getf v :type) :date)
                 (list :type :date :y y :m m :d d :tz tz)
                 (list :type :datetime :y y :m m :d d :h h :mi mi :s s :tz tz)))))

(defun timezone-cells ()
  "fn:adjust-dateTime-to-timezone and fn:adjust-date-to-timezone across year
   boundaries near zero and across leap days, each with its law: the adjusted
   value is EQ the original (one instant). The adjusters take the year as
   written; the law reads the timeline, so it is what separated the two
   numberings."
  (let ((cases
          (list (list (list :type :datetime :y 0 :m 1 :d 1 :h 5 :tz 600) 0)
                (list (list :type :datetime :y -1 :m 12 :d 31 :h 20 :tz -300) 0)
                (list (list :type :datetime :y 1 :m 1 :d 1 :tz 0) -60)
                (list (list :type :datetime :y 0 :m 12 :d 31 :h 23 :tz 0) 120)
                (list (list :type :datetime :y -1 :m 12 :d 31 :h 23 :tz 0) 120)
                (list (list :type :datetime :y 0 :m 2 :d 28 :h 23 :tz 0) 120)
                (list (list :type :datetime :y -1 :m 2 :d 28 :h 23 :tz 0) 120)
                (list (list :type :datetime :y -4 :m 2 :d 28 :h 23 :tz 0) 120)
                (list (list :type :datetime :y -5 :m 2 :d 28 :h 23 :tz 0) 120)
                (list (list :type :date :y 1 :m 1 :d 1 :tz 840) -840)
                (list (list :type :date :y 0 :m 1 :d 1 :tz 600) -600)
                (list (list :type :date :y 0 :m 3 :d 1 :tz 600) -600)
                (list (list :type :date :y -1 :m 3 :d 1 :tz 600) -600)
                (list (list :type :date :y -4 :m 3 :d 1 :tz 600) -600))))
    (loop for (v tz) in cases
          for fn = (if (eq (getf v :type) :date) "adjust-date-to-timezone" "adjust-dateTime-to-timezone")
          for call = (format nil "~a(~a, xs:dayTimeDuration('~a'))" fn (constructor v)
                             (if (zerop tz) "PT0H" (day-time-duration (* 60 tz))))
          collect (list :adjust (format nil "string(~a)" call) (adjusted-lexical v tz))
          when (eq (getf v :type) :datetime)
            collect (list :adjust-law (format nil "~a eq ~a" call (constructor v)) "true"))))

(defun leap-cells ()
  "Leap years before 1, from ·daysInMonth· on the year as written: 0, −4 and
   −400 leap; −1, −5 and −100 common. Four doors per year: the lexical space
   (does Y-02-29 exist), date + duration (the day after Y-02-28), and two
   timeline subtractions (Y-03-01 minus Y-02-28; the length of the year)."
  (loop for y in '(-400 -100 -5 -4 -1 0)
        for leap = (= 29 (spec-days-in-month y 2))
        for d = (lambda (yy m dd) (list :type :date :y yy :m m :d dd))
        append (list
                (list :leap-lexical
                      (format nil "'~a' castable as xs:date" (lexical (funcall d y 2 29)))
                      (if leap "true" "false"))
                (list :leap-add
                      (format nil "string(~a + xs:dayTimeDuration('P1D'))" (constructor (funcall d y 2 28)))
                      (lexical (if leap (funcall d y 2 29) (funcall d y 3 1))))
                (list :leap-subtract
                      (format nil "~a - ~a" (constructor (funcall d y 3 1)) (constructor (funcall d y 2 28)))
                      (day-time-duration (- (position-of (funcall d y 3 1)) (position-of (funcall d y 2 28)))))
                (list :year-length
                      (format nil "~a - ~a" (constructor (funcall d (1+ y) 1 1)) (constructor (funcall d y 1 1)))
                      (day-time-duration (- (position-of (funcall d (1+ y) 1 1))
                                            (position-of (funcall d y 1 1))))))))

(defun cross-zero-pairs ()
  "Pairs of values on either side of year 0 for the doors that cost a
   stylesheet or a query engine per cell: unequal pairs the XSD 1.0 reading
   made equal or misordered, and one equal pair it made unequal."
  (let ((d (lambda (y m dd) (list :type :date :y y :m m :d dd))))
    (list (list (funcall d -1 1 1) (funcall d 0 1 1))
          (list (funcall d -1 12 31) (funcall d 0 12 31))
          (list (funcall d -1 12 31) (funcall d 0 1 1))
          (list (funcall d 0 12 31) (funcall d 1 1 1))
          (list (funcall d -5 3 1) (funcall d -4 2 29))
          (list (list :type :datetime :y 0 :m 1 :d 1 :h 5 :tz 600)
                (list :type :datetime :y -1 :m 12 :d 31 :h 19 :tz 0)))))

(defun stylesheet (body &optional schema)
  "A text-output XSLT 3.0 stylesheet whose initial template writes BODY, with
   SCHEMA (an xs:schema element's text) imported when given."
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:my='urn:year-zero'><xsl:output method='text'/>~@[<xsl:import-schema>~a</xsl:import-schema>~]~a</xsl:stylesheet>"
          schema body))

(defun surface-cells ()
  "Cells for the doors outside XQuery, as (DOOR SURFACE PAYLOAD EXPECTED):
   XSLT xsl:for-each-group and key(), a minInclusive facet through
   schema-aware XSLT, and SPARQL FILTER order and equality. SURFACE is
   :XSLT (PAYLOAD a stylesheet) or :SPARQL (PAYLOAD an ASK query)."
  (let ((cells '())
        (xsd "http://www.w3.org/2001/XMLSchema#"))
    (loop for (a b) in (cross-zero-pairs)
          for ca = (constructor a) and cb = (constructor b)
          for same = (= (position-of a) (position-of b))
          do (push (list :xslt-for-each-group :xslt
                         (stylesheet (format nil "<xsl:template match='/'><xsl:variable name='n' as='xs:integer*'><xsl:for-each-group select=\"(~a, ~a)\" group-by='.'><xsl:sequence select='1'/></xsl:for-each-group></xsl:variable><xsl:value-of select='count($n)'/></xsl:template>" ca cb))
                         (if same "1" "2"))
                   cells)
             (when (eq (getf a :type) :date)
               (push (list :xslt-key :xslt
                           (stylesheet (format nil "<xsl:key name='k' match='d' use='xs:date(.)'/><xsl:template match='/'><xsl:variable name='doc'><a><d>~a</d><d>~a</d></a></xsl:variable><xsl:value-of select=\"count(key('k', ~a, $doc))\"/></xsl:template>"
                                               (lexical a) (lexical b) cb))
                           (if same "2" "1"))
                     cells))
             (let ((la (format nil "\"~a\"^^<~a~a>" (lexical a) xsd
                               (if (eq (getf a :type) :date) "date" "dateTime")))
                   (lb (format nil "\"~a\"^^<~a~a>" (lexical b) xsd
                               (if (eq (getf b :type) :date) "date" "dateTime"))))
               (push (list :sparql-less :sparql (format nil "ASK { FILTER(~a < ~a) }" la lb)
                           (if (< (position-of a) (position-of b)) "true" "false"))
                     cells)
               (push (list :sparql-equal :sparql (format nil "ASK { FILTER(~a = ~a) }" la lb)
                           (if same "true" "false"))
                     cells)))
    (let ((schema "<xs:schema targetNamespace='urn:year-zero'><xs:simpleType name='t'><xs:restriction base='xs:date'><xs:minInclusive value='0000-01-01'/></xs:restriction></xs:simpleType></xs:schema>")
          (bound (spec-time-on-timeline 0 1 1)))
      (dolist (v (list (list :type :date :y -1 :m 12 :d 31) (list :type :date :y -1 :m 1 :d 1)
                       (list :type :date :y 0 :m 1 :d 1) (list :type :date :y 0 :m 12 :d 31)
                       (list :type :date :y -4 :m 2 :d 29)))
        (push (list :facet-min-inclusive :xslt
                    (stylesheet (format nil "<xsl:template match='/'><xsl:value-of select=\"'~a' castable as my:t\"/></xsl:template>" (lexical v))
                                schema)
                    (if (>= (position-of v) bound) "true" "false"))
              cells)))
    (nreverse cells)))

(defun error-code (condition)
  "The eight-character error code a condition's text carries as [CODE], or
   the text itself."
  (let* ((text (princ-to-string condition))
         (open (search "[" text)))
    (if (and open (> (length text) (+ open 9)) (char= #\] (char text (+ open 9))))
        (subseq text (1+ open) (+ open 9))
        text)))

(defun answer (surface payload)
  "What the engine answers PAYLOAD at SURFACE: a string, or (:error CODE).
   :XQUERY runs string-join((PAYLOAD) ! string(.), ' | ') as the review ran
   its probes; :XSLT a text-output stylesheet on <a/>; :SPARQL an ASK."
  (handler-case
      (ecase surface
        (:xquery
         (princ-to-string
          (funcall (find-symbol "EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY")
                   (format nil "string-join((~a) ! string(.), ' | ')" payload))))
        (:xslt
         (string-trim '(#\Space #\Newline #\Return #\Tab)
                      (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")
                               payload "<a/>")))
        (:sparql
         (if (funcall (find-symbol "EVALUATE-SPARQL" "CL-XML-VOCABULARIES/SPARQL") payload)
             "true" "false")))
    (error (e) (list :error (error-code e)))))

(defun all-cells ()
  "Every cell as (DOOR SURFACE PAYLOAD EXPECTED &optional :UNASSERTED WHY):
   the probe table, the pair cells over every type's value set, the
   timezone and leap cells, and the cells of the other surfaces."
  (append
   (loop for (q expected . rest) in +probe-cells+
         collect (list* :probe :xquery q expected rest))
   (loop for (type . values) in (value-sets)
         append (loop for (a . more) on values
                      append (loop for b in more
                                   append (loop for (door q expected) in (pair-cells type a b)
                                                collect (list (intern (format nil "~a-~a" type door) :keyword)
                                                              :xquery q expected)))))
   (loop for (door q expected) in (timezone-cells)
         collect (list door :xquery q expected))
   (loop for (door q expected) in (leap-cells)
         collect (list door :xquery q expected))
   (surface-cells)))

(defun run-cells ()
  "Each cell with the engine's answer: a list of (DOOR PAYLOAD EXPECTED
   ACTUAL VERDICT), VERDICT :PASS, :FAIL or :UNASSERTED. The SPARQL engine
   is not loaded here (the umbrella system the gate loads requires it);
   when it is absent its cells FAIL, naming why, rather than skip."
  (loop for (door surface payload expected . rest) in (all-cells)
        for actual = (if (and (eq surface :sparql)
                              (not (find-package "CL-XML-VOCABULARIES/SPARQL")))
                         '(:error "no SPARQL engine loaded")
                         (answer surface payload))
        collect (list door payload expected actual
                      (cond ((getf rest :unasserted) :unasserted)
                            ((equal actual expected) :pass)
                            (t :fail)))))

(defun check ()
  "The gate's entry: (values PASS FAIL). Each failing cell is printed with
   its door, query, expected and actual answer. It REFUSES (one more FAIL)
   when the generated set is below its floor or lacks the cell the defect
   was found by — the map with -0001-01-01 and 0000-01-01 as keys — so a
   generator that stops producing cells cannot read as a clean run."
  (let* ((results (run-cells))
         (asserted (remove :unasserted results :key #'fifth))
         (pass (count :pass asserted :key #'fifth))
         (fail (count :fail asserted :key #'fifth))
         (named (find "map:size(map{xs:date('-0001-01-01'):1, xs:date('0000-01-01'):2})"
                      results :key #'second :test #'string=)))
    (dolist (r results)
      (when (eq (fifth r) :fail)
        (format t "~&  FAIL ~a: ~a~%    expected ~s~%    actual   ~s~%"
                (first r) (second r) (third r) (fourth r))))
    (format t "~&year-zero-timeline: ~d cells, ~d pass, ~d fail, ~d unasserted (printed, not counted)~%"
            (length results) pass fail (- (length results) (length asserted)))
    (when (< (length asserted) 1500)
      (format t "~&  FAIL the cell set is below its floor of 1500 asserted cells (~d)~%" (length asserted))
      (incf fail))
    (unless (and named (eq (fifth named) :pass))
      (format t "~&  FAIL the named cell (the map keyed by -0001-01-01 and 0000-01-01) is ~:[missing~;not passing~]~%" named)
      (incf fail))
    (values pass fail)))
