;;;; calendar-conformance.lisp — the calendar kernel, checked two ways.
;;;;
;;;; THE DISCIPLINE THIS FILE EXISTS TO STATE.
;;;;
;;;; XSD's calendar is not the host's. It has unbounded years, a year
;;;; zero (XSD 1.1: 0000 is 1 BCE), an ABSENT timezone as a third state, exact decimal seconds,
;;;; no daylight saving and no leap seconds. CL's universal time
;;;; starts at 1900, carries no absent-timezone state, and cannot
;;;; represent year 25252734927766555. So the host library cannot BE
;;;; the implementation — delegating to it would import its calendar's
;;;; decisions wherever the two disagree, silently.
;;;;
;;;; What CAN be delegated is the part every calendar agrees on: the
;;;; proleptic Gregorian civil-date <-> serial-day conversion. That is
;;;; delegated to a published, exact ALGORITHM (Hinnant's
;;;; days_from_civil) held in ONE function, DATETIME:DAYS-FROM-CIVIL,
;;;; with everything else built on top of it.
;;;;
;;;; Verification is then split the same way:
;;;;
;;;;   1. ORACLE, where the host is competent. Over 1900-2100 with an
;;;;      explicit timezone, CL's ENCODE-UNIVERSAL-TIME and XSD agree
;;;;      on what a date means, so the host is a genuine independent
;;;;      check — the same differential trick used between the CL and
;;;;      Swift engines, one level down.
;;;;
;;;;   2. LAWS, where no oracle reaches. Round-trip, step-by-one
;;;;      monotonicity, leap anchors, and the year-zero boundary
;;;;      hold at year 25252734927766555 as well as at 2026, and they
;;;;      are what actually pins the extremes.
;;;;
;;;; The bug that prompted this: three hand-rolled day counts, each
;;;; approximate in a different way, one of them wrong by exactly one
;;;; day for any span that crossed a common year after February.

(defpackage #:calendar-conformance
  (:use #:cl)
  (:local-nicknames (#:dt #:cl-xml-vocabularies/datetime))
  (:export #:run))

(in-package #:calendar-conformance)

(defun check (pass fail label ok)
  (if ok (incf (car pass)) (progn (incf (car fail))
                                  (format t "~&  x  ~a~%" label)))
  ok)

(defun run-oracle (pass fail)
  "Differential against the host, over the host's competent range.

   ENCODE-UNIVERSAL-TIME is exact and independent here, and it knows
   nothing about our algorithm — which is the whole value of it. Its
   epoch differs from ours, so the comparison is of DIFFERENCES, not
   of absolute day numbers: an epoch mistake would cancel and prove
   nothing."
  (let ((epoch-days (dt:days-from-civil 1900 1 1)))
    (loop for year from 1900 to 2100 by 7 do
      (loop for month from 1 to 12 do
        (loop for day in '(1 15 28) do
          (let* ((host-seconds (encode-universal-time 0 0 0 day month year 0))
                 (host-days (floor host-seconds 86400))
                 (ours (- (dt:days-from-civil year month day) epoch-days)))
            (check pass fail
                   (format nil "oracle ~4,'0d-~2,'0d-~2,'0d: host ~a, kernel ~a"
                           year month day host-days ours)
                   (= host-days ours))))))
    ;; Leap years, asked of both sides as a DAY COUNT.
    ;;
    ;; The obvious probe — "does the host accept 29 February?" — is not
    ;; a leap-year test: ENCODE-UNIVERSAL-TIME accepts 1900-02-29 and
    ;; silently normalises it to 1 March, so it answers yes for every
    ;; year and the first version of this check failed 150 times
    ;; against a correct kernel. An oracle is only an oracle for the
    ;; question it actually answers.
    (loop for year from 1900 to 2100 do
      (let ((host-leap (= 2 (floor (- (encode-universal-time 0 0 0 1 3 year 0)
                                      (encode-universal-time 0 0 0 28 2 year 0))
                                   86400)))
            ;; A leap year is one where 29 February EXISTS, i.e. where
            ;; 1 March is two days after 28 February rather than one.
            (ours (= 2 (- (dt:days-from-civil year 3 1)
                          (dt:days-from-civil year 2 28)))))
        (check pass fail (format nil "leap ~d: host ~a, kernel ~a" year host-leap ours)
               (eq host-leap ours))))))

(defun run-laws (pass fail)
  "The properties that hold where no oracle reaches."
  ;; Round trip, including years the host cannot express at all.
  (dolist (date '((2026 8 11) (1970 1 1) (1900 1 1) (2000 2 29) (1999 12 31)
                  (1 1 1) (0 1 1) (-4713 1 1) (25252734927766555 6 7)
                  (-25252734927766555 6 7)))
    (destructuring-bind (y m d) date
      (multiple-value-bind (ry rm rd) (dt:civil-from-days (dt:days-from-civil y m d))
        (check pass fail (format nil "round-trip ~a" date)
               (and (= ry y) (= rm m) (= rd d))))))

  ;; One day is one day, everywhere — including across the month, year
  ;; and era boundaries where the algorithms actually differ.
  (dolist (pair '(((2026 8 11) (2026 8 12))
                  ((2026 2 28) (2026 3 1))     ; common year
                  ((2024 2 28) (2024 2 29))    ; leap year
                  ((1999 12 31) (2000 1 1))
                  ((1900 2 28) (1900 3 1))     ; century, NOT a leap year
                  ((2000 2 28) (2000 2 29))    ; 400-year, IS a leap year
                  ((-1 12 31) (0 1 1))))       ; astronomical era boundary
    (destructuring-bind (a b) pair
      (check pass fail (format nil "step ~a -> ~a" a b)
             (= 1 (- (apply #'dt:days-from-civil b)
                     (apply #'dt:days-from-civil a))))))

  ;; Monotonic and gapless across a stretch that crosses a century.
  (let ((previous nil) (ok t))
    (loop for days from (dt:days-from-civil 1898 6 1)
            to (dt:days-from-civil 1902 6 1) do
              (multiple-value-bind (y m d) (dt:civil-from-days days)
                (unless (= days (dt:days-from-civil y m d)) (setf ok nil))
                (when previous
                  (unless (= 1 (- days previous)) (setf ok nil)))
                (setf previous days)))
    (check pass fail "monotone + gapless 1898-1902" ok))

  ;; THE YEAR-ZERO BOUNDARY. XSD 1.1 Part 2, The Seven-property Model:
  ;; `A value of zero in the ·year· property represents the year 1 BCE;
  ;; a value of −1 represents the year 2 BCE'. So year 0000 exists, the
  ;; day before 0001-01-01 is 0000-12-31, and year 0 (1 BCE) is a leap
  ;; year: XSD years ARE astronomical years, and the timeline (CIVIL-DAYS)
  ;; takes them as written. XSD 1.0 had no year zero; the engine once
  ;; read it that way on the timeline only, so -0001 and 0000 were one
  ;; year there and not elsewhere.
  (check pass fail "XSD 0000-12-31 immediately precedes 0001-01-01"
         (= 1 (- (dt:civil-days 1 1 1) (dt:civil-days 0 12 31))))
  (check pass fail "XSD -0001-12-31 immediately precedes 0000-01-01"
         (= 1 (- (dt:civil-days 0 1 1) (dt:civil-days -1 12 31))))
  (check pass fail "XSD year 0 is a leap year of 366 days, year -1 a common one of 365"
         (and (= 366 (- (dt:civil-days 1 1 1) (dt:civil-days 0 1 1)))
              (= 365 (- (dt:civil-days 0 1 1) (dt:civil-days -1 1 1)))))
  (check pass fail "the timeline takes the XSD year as written"
         (loop for y in '(-401 -400 -5 -4 -1 0 1 4)
               always (= (dt:civil-days y 3 1) (dt:days-from-civil y 3 1))))

  ;; Known anchors, independent of any algorithm.
  (check pass fail "1970-01-01 is day 0" (= 0 (dt:days-from-civil 1970 1 1)))
  (check pass fail "2000-03-01 is day 11017" (= 11017 (dt:days-from-civil 2000 3 1)))
  ;; The span that was wrong by one day, stated as its own regression.
  (check pass fail "0001-01-01 to 2005-07-06 is 732132 days"
         (= 732132 (- (dt:civil-days 2005 7 6) (dt:civil-days 1 1 1))))
  (check pass fail "1998-02-03 to 2000-02-03 is 730 days"
         (= 730 (- (dt:civil-days 2000 2 3) (dt:civil-days 1998 2 3)))))

(defun run ()
  "Returns (values pass fail)."
  (let ((pass (list 0)) (fail (list 0)))
    (run-oracle pass fail)
    (run-laws pass fail)
    (values (car pass) (car fail))))
