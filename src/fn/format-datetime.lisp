;;;; format-datetime.lisp — fn:format-dateTime / format-date /
;;;; format-time (XSLT 3.0 §14.4 / F&O §9.8.4), gap-34 (format-*
;;;; cluster).
;;;;
;;;; The picture is literal text with [variable markers]. A marker is
;;;;   [C P (,width)?]  — component letter, presentation modifier,
;;;;                      optional width. [[ and ]] escape brackets.
;;;; Components: Y year, M month, D day-of-month, d day-of-year,
;;;; F day-of-week, W week-of-year, w week-of-month, H hour-24,
;;;; h hour-12, P am/pm, m minute, s second, f fractional seconds,
;;;; Z/z timezone. Presentations: 1/01/... decimal with padding,
;;;; N/n/Nn names (en), i/I roman, w/W/Ww words (via the
;;;; format-integer machinery — the shared picture substrate).
;;;;
;;;; Components come from the value's own CANONICAL RENDERING sliced
;;;; lexically — the same derive-from-public-surface route as the
;;;; gap-31 cast converters; no reach into datetime struct internals.

(in-package #:cl-xml-vocabularies/fn)

(defparameter +month-names+
  #("January" "February" "March" "April" "May" "June" "July" "August"
    "September" "October" "November" "December"))
(defparameter +day-names+
  #("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"
    "Sunday"))

(defun %dt-components (v)
  "Slice V's canonical rendering into a component plist. Handles
   dateTime, date, and time values; absent components are NIL."
  (let* ((s (cond
              ((typep v 'cl-xml-vocabularies/datetime:xpath-datetime)
               (cl-xml-vocabularies/datetime:datetime-to-string v))
              ((typep v 'cl-xml-vocabularies/datetime:xpath-date)
               (cl-xml-vocabularies/datetime:date-to-string v))
              ((typep v 'cl-xml-vocabularies/datetime:xpath-time)
               (cl-xml-vocabularies/datetime:time-to-string v))
              (t (coded-error "err:XPTY0004 — format-dateTime family: not a date/time value: ~s" v))))
         (n (length s))
         (tz (cond ((and (plusp n) (char= (char s (1- n)) #\Z))
                    (setf s (subseq s 0 (1- n))) "Z")
                   ((and (>= n 6)
                         (member (char s (- n 6)) '(#\+ #\-))
                         (char= (char s (- n 3)) #\:))
                    (prog1 (subseq s (- n 6))
                      (setf s (subseq s 0 (- n 6)))))
                   (t nil)))
         (tpos (position #\T s))
         (date-part (cond (tpos (subseq s 0 tpos))
                          ((position #\: s) nil)
                          (t s)))
         (time-part (cond (tpos (subseq s (1+ tpos)))
                          ((position #\: s) s)
                          (t nil))))
    (append
      (when date-part
        (let* ((dlen (length date-part))
               (day (parse-integer date-part :start (- dlen 2)))
               (month (parse-integer date-part :start (- dlen 5)
                                     :end (- dlen 3)))
               (year (parse-integer date-part :end (- dlen 6))))
          (list :year year :month month :day day)))
      (when time-part
        (let* ((h (parse-integer time-part :end 2))
               (mi (parse-integer time-part :start 3 :end 5))
               (sec-str (subseq time-part 6))
               (dot (position #\. sec-str)))
          (list :hour h :minute mi
                :second (parse-integer sec-str :end dot)
                :fraction (when dot (subseq sec-str (1+ dot))))))
      (list :tz tz))))

(defun %day-number (year month day)
  "Days since 1970-01-01 (may be negative) — for day-of-week /
   day-of-year without touching struct internals."
  (labels ((leap-p (y) (and (zerop (mod y 4))
                            (or (plusp (mod y 100)) (zerop (mod y 400)))))
           (days-in-year (y) (if (leap-p y) 366 365)))
    (let ((days 0)
          (month-days #(31 28 31 30 31 30 31 31 30 31 30 31)))
      (if (>= year 1970)
          (loop for y from 1970 below year do (incf days (days-in-year y)))
          (loop for y from year below 1970 do (decf days (days-in-year y))))
      (loop for m from 1 below month
            do (incf days (aref month-days (1- m)))
            when (and (= m 2) (leap-p year)) do (incf days))
      (+ days (1- day)))))

(defun %day-of-week (year month day)
  "1=Monday .. 7=Sunday (ISO)."
  (1+ (mod (+ 3 (%day-number year month day)) 7)))

(defun %day-of-year (year month day)
  (1+ (- (%day-number year month day) (%day-number year 1 1))))

(defun %digit-family-zero (token)
  "The zero of the ONE Unicode decimal digit family TOKEN is written in
   (`01', `๐๑', `𐒠𐒡'), or NIL when TOKEN is not all decimal digits of one
   family."
  (let ((zeros (loop for c across token
                     for v = (ignore-errors (text:decimal-digit-value (char-code c)))
                     collect (and v (code-char (- (char-code c) v))))))
    (and zeros (every #'identity zeros)
         (every (lambda (z) (char= z (first zeros))) zeros)
         (first zeros))))

;;; ── the variable marker (F&O 3.1 §9.8.4.1-9.8.4.7) ──────────────────
;;;
;;; Rebuilt 2026-10-03 (narrative engine-gaps-2026-10, arc B2) from the
;;; sections' own sentences. The integer-valued components, the year and
;;; the fractional seconds are all defined IN TERMS OF fn:format-integer's
;;; decimal-digit-pattern, so they now go through it — its grammar, digit
;;; families, grouping and FODF1310, re-raised here as FOFD1340.

(defparameter +month-names-de+
  #("Januar" "Februar" "März" "April" "Mai" "Juni" "Juli" "August"
    "September" "Oktober" "November" "Dezember"))
(defparameter +day-names-de+
  #("Montag" "Dienstag" "Mittwoch" "Donnerstag" "Freitag" "Samstag" "Sonntag"))

(defparameter +calendar-designators+
  '("AD" "AH" "AME" "AM" "AP" "AS" "BE" "CB" "CE" "CL" "CS" "EE" "FE" "ISO" "JE"
    "KE" "KY" "ME" "MS" "NS" "OS" "RS" "SE" "SH" "SS" "TE" "VE" "VS")
  "§9.8.4.8's designators — a calendar in no namespace must be one of them.")

(defun %fofd1340 (fmt &rest args)
  (error "err:FOFD1340 — invalid picture: ~?" fmt args))

(defvar *picture-width-limit* 10000
  "The widest a date/time picture's width modifier may ask for, either bound,
   in characters: 10,000 by default, a cell the host may raise (or lower). F&O
   3.1 §9.8.4.2 (spec:fn-31#width-modifier) states no upper bound — FOFD1340 is
   for `min-width ... less than one, or ... max-width ... less than one or less
   than min-width' — so the bound is the processor's; XPath 3.1 §2.3.1
   (spec:xpath-31#id-kinds-of-errors): `limitations may exist on the maximum
   numbers or sizes of various objects. An error must be raised if such a
   limitation is exceeded [err:XPDY0130]'. Until it, a 14-character picture
   ('[Y,999999999]') asked for the padded string in one piece and a 2 GB heap
   was exhausted.")

(defun %width-within-limit (digits)
  "The width DIGITS (a non-empty string of decimal digits) names, as an integer;
   err:XPDY0130 when it is past *PICTURE-WIDTH-LIMIT* — a width too long to be a
   fixnum is decided by its length, unread, so it is the same refusal and not a
   host TYPE-ERROR."
  (let* ((significant (string-left-trim "0" digits))
         (n (and (<= (length significant) 18) (parse-integer digits))))
    (if (and n (<= n *picture-width-limit*))
        n
        (error "err:XPDY0130 — invalid picture: a width of ~a characters exceeds the implementation limit of ~:d (FN:*PICTURE-WIDTH-LIMIT*)"
               (if (> (length significant) 24)
                   (format nil "~a… (~:d digits)" (subseq significant 0 12) (length significant))
                   significant)
               *picture-width-limit*))))

(defun %parse-width (width)
  "§9.8.4.2's width modifier, `min' or `min-max', each a positive integer
or `*' — (values MIN MAX), NIL for `*' or absent; err:FOFD1340 for a zero,
a malformed width, or a maximum below the minimum (millisecs-902..904);
err:XPDY0130 for either bound past *PICTURE-WIDTH-LIMIT* (%WIDTH-WITHIN-LIMIT),
before anything is padded."
  (let* ((dash (position #\- width))
         (lo (if dash (subseq width 0 dash) width))
         (hi (and dash (subseq width (1+ dash)))))
    (flet ((num (s)
             (cond ((string= s "*") nil)
                   ((and (plusp (length s)) (every #'digit-char-p s))
                    (let ((n (%width-within-limit s)))
                      (if (plusp n) n (%fofd1340 "a width must be at least 1: ~s" width))))
                   (t (%fofd1340 "malformed width modifier ~s" width)))))
      (let ((wmin (num lo)) (wmax (and hi (num hi))))
        (when (and wmin wmax (< wmax wmin))
          (%fofd1340 "maximum width ~d is below minimum ~d" wmax wmin))
        (values wmin wmax)))))

(defun %parse-marker (marker)
  "(values COMPONENT FIRST SECOND WMIN WMAX) for a marker with its whitespace
removed. `if a variable marker contains one or more commas, then the last
comma is treated as introducing the width modifier, and all others are
treated as grouping separators' ([Y9,999,*] is 2,008); the second
presentation modifier is a trailing a, t, c or o when there is more than
one character (`if it is valid as a second presentation modifier then it is
treated as such')."
  (when (zerop (length marker)) (%fofd1340 "an empty variable marker"))
  (let* ((comma (position #\, marker :from-end t))
         (body (if comma (subseq marker 0 comma) marker))
         (mods (subseq body 1))
         (last (and (> (length mods) 1) (char mods (1- (length mods)))))
         (second (and last (find last "atco") last)))
    (multiple-value-bind (wmin wmax)
        (if comma (%parse-width (subseq marker (1+ comma))) (values nil nil))
      (values (char body 0) (if second (subseq mods 0 (1- (length mods))) mods)
              second wmin wmax))))

(defun %decimal-pattern-p (token) (find-if #'%nd-p token))

(defun %digit-signs (token)
  (count-if (lambda (c) (or (%nd-p c) (char= c #\#))) token))

(defun %fi (n token ordinal)
  "fn:format-integer of N with TOKEN as the whole primary format token — a
trailing `;' so a `;' inside it is a grouping separator ([Y9;999] is 2;012)
— its FODF1310 re-raised as FOFD1340, the date picture's code."
  (handler-case (fn:|format-integer| n (concatenate 'string token ";" (if ordinal "o" "")))
    (error (e)
      (if (search "FODF1310" (princ-to-string e)) (%fofd1340 "~a" e) (error e)))))

(defun %widen-pattern (token wmin &key from-left)
  "§9.8.4.3: `the number of mandatory-digit-sign characters in the
presentation modifier is increased if necessary. This is done first by
replacing optional-digit-signs with mandatory-digit-signs, starting from the
right, and then prepending mandatory-digit-signs' — in the token's own digit
family, ASCII when it has none. FROM-LEFT is §9.8.4.5's mirror for [f]:
replacing from the left, appending."
  (let* ((digit (find-if #'%nd-p token))
         (zero (if digit (%digit-family-zero (string digit)) #\0))
         (chars (coerce token 'list))
         (count (count-if #'%nd-p token)))
    (let ((hashes (loop for c in chars for i from 0 when (char= c #\#) collect i)))
      (dolist (i (if from-left hashes (reverse hashes)))
        (when (< count wmin) (setf (nth i chars) zero) (incf count))))
    (let ((extra (make-list (max 0 (- wmin count)) :initial-element zero)))
      (coerce (if from-left (append chars extra) (append extra chars)) 'string))))

(defun %present-int (n first second wmin)
  "An integer-valued component (§9.8.4.3). A decimal-digit-pattern goes to
fn:format-integer, widened to the minimum width (the maximum `is ignored');
any other token too, padded with spaces to the minimum width."
  (let ((token (if (zerop (length first)) "1" first))
        (ordinal (eql second #\o)))
    (if (%decimal-pattern-p token)
        (%fi n (if wmin (%widen-pattern token wmin) token) ordinal)
        (let ((s (%fi n token ordinal)))
          (if (and wmin (< (length s) wmin))
              (concatenate 'string s (make-string (- wmin (length s)) :initial-element #\Space))
              s)))))

(defun %present-name (name presentation width-max)
  "Name presentation: N upper, n lower, Nn title. WIDTH-MAX
   truncates (the [MNn,3-3] abbreviation convention)."
  (let ((s (cond ((string= presentation "N") (string-upcase name))
                 ((string= presentation "n") (string-downcase name))
                 (t name))))
    (if (and width-max (> (length s) width-max))
        (subseq s 0 width-max)
        s)))

(defun %name-width (width-min width-max)
  "How many characters an abbreviated name takes under [MNn,MIN-MAX]:
   the MINIMUM when one is given (at least three — `Mon', `Tue'), capped
   by MAX, else MAX. F&O 3.1 §9.8.4.3 leaves the abbreviation to the
   processor; a prefix of the full name is what the catalog accepts
   (XSLT30TS format-date-en-013/014: [FNn,3-4] must be a prefix of Mon,
   Tues, Weds …, and `Mond' is not)."
  (cond ((and width-min width-max) (min width-max (max width-min 3)))
        (width-min nil)
        (t width-max)))

(defun %military-tz (minutes)
  "§9.8.4.6: `Z = +00:00, A = +01:00, B = +02:00, ..., M = +12:00, N =
-01:00, O = -02:00, ... Y = -12:00' (J, local time, is not an offset); an
offset with no letter `as if the format 01:01 had been requested'."
  (multiple-value-bind (h m) (truncate minutes 60)
    (cond ((/= m 0) (%numeric-tz minutes "01:01" nil))
          ((zerop h) "Z")
          ((<= 1 h 12) (string (char "ABCDEFGHIKLM" (1- h))))
          ((<= -12 h -1) (string (char "NOPQRSTUVWXY" (1- (- h)))))
          (t (%numeric-tz minutes "01:01" nil)))))

(defun %numeric-tz (minutes token second)
  "§9.8.4.6's numeric forms, in TOKEN's digit family: with a grouping
separator, hours and minutes separated by it `even if the number of minutes
is zero'; one or two digits, the hours (padded to them) and `:MM' only when
the minutes are not zero; three or four, hours and minutes unseparated. A
second modifier `t' writes UTC as Z."
  (if (and (eql second #\t) (zerop minutes))
      "Z"
      (let* ((sep-pos (position-if-not (lambda (c) (or (%nd-p c) (char= c #\#))) token))
             (digits (%digit-signs token))
             (digit (find-if #'%nd-p token))
             (zero (if digit (%digit-family-zero (string digit)) #\0)))
        (multiple-value-bind (h m) (floor (abs minutes) 60)
          (flet ((d (n width)
                   (map 'string (lambda (c) (code-char (+ (char-code zero) (digit-char-p c))))
                        (format nil "~v,'0D" width n))))
            (concatenate 'string (if (minusp minutes) "-" "+")
                         (cond (sep-pos (concatenate 'string (d h (%digit-signs (subseq token 0 sep-pos)))
                                                     (string (char token sep-pos)) (d m 2)))
                               ((<= digits 2) (concatenate 'string (d h (max 1 digits))
                                                           (if (zerop m) "" (concatenate 'string ":" (d m 2)))))
                               (t (concatenate 'string (d h (- digits 2)) (d m 2))))))))))

(defun %format-tz (tz first second wmax gmt &optional namer)
  "§9.8.4.6. TZ is NIL, \"Z\" or ±HH:MM. No offset is no output — but `J'
for the military form. [z] prefixes GMT. The default presentation is
01:01; a width-only marker narrower than ±HH:MM keeps the short form
([z,2-2] is GMT-14, GMT-13:30 — XSLT30TS format-date-017)."
  (let ((first (if (zerop (length first)) nil first)))
    (if (null tz)
        (if (equal first "Z") "J" "")
        (let* ((minutes (if (equal tz "Z") 0
                            (* (if (char= (char tz 0) #\-) -1 1)
                               (+ (* 60 (parse-integer tz :start 1 :end 3))
                                  (parse-integer tz :start 4 :end 6)))))
               (name (and (member first '("N" "n" "Nn") :test #'equal) namer
                          (funcall namer minutes)))
               (s (cond (name name)
                        ((equal first "Z") (%military-tz minutes))
                        ((and first (%decimal-pattern-p first)) (%numeric-tz minutes first second))
                        ((and (null first) wmax (< wmax 5)) (%numeric-tz minutes "00" second))
                        (t (%numeric-tz minutes "01:01" second)))))
          (if (and gmt (not name) (not (equal first "Z"))) (concatenate 'string "GMT" s) s)))))

(defun %iso-week (year month day)
  "(values WEEK WEEK-YEAR): the ISO 8601 week of the date — weeks begin
   on Monday and week 1 holds the year's first Thursday (F&O 3.1 §9.8.4.3,
   [W] with the ISO calendar; XSLT30TS format-date-009)."
  (let* ((dow (%day-of-week year month day))
         (thursday (+ (%day-number year month day) (- 4 dow)))
         ;; the Thursday is within three days of the date: its year is
         ;; YEAR or a neighbour
         (wy (cond ((< thursday (%day-number year 1 1)) (1- year))
                   ((>= thursday (%day-number (1+ year) 1 1)) (1+ year))
                   (t year)))
         (jan1 (%day-number wy 1 1)))
    (values (1+ (floor (- thursday jan1) 7)) wy)))

(defun %iso-week-of-month (year month day)
  "The week of the month the ISO way: weeks begin on Monday, and week 1
   is the one holding the month's first Thursday; days before it belong
   to the last week of the previous month (XSLT30TS format-date-011)."
  (let* ((dow (%day-of-week year month day))
         (thursday (+ (%day-number year month day) (- 4 dow)))
         (first (%day-number year month 1))
         (first-thursday (+ first (mod (- 4 (%day-of-week year month 1)) 7))))
    (if (< thursday first-thursday)
        (multiple-value-bind (py pm) (if (= month 1) (values (1- year) 12) (values year (1- month)))
          (let ((last-day (- (%day-number (if (= pm 12) (1+ py) py) (if (= pm 12) 1 (1+ pm)) 1)
                             (%day-number py pm 1))))
            (%iso-week-of-month py pm last-day)))
        (1+ (floor (- thursday first-thursday) 7)))))

(defun %check-component (component kind)
  "F&O 3.1 §9.8.4.1: [err:FOFD1340] for a component specifier that is
   none of the defined letters (format-date-019/026/035: `b' fell through
   an ECASE), [err:FOFD1350] for one the value's type cannot supply — a
   time component of a date, a date component of a time (format-date-025/
   034: [f] of a date)."
  (unless (find component "YMDdFWwHhPmsfZzCE")
    (error "err:FOFD1340 — invalid picture: [~a] is not a component specifier" component))
  (when (or (and (eq kind :date) (find component "HhPmsf"))
            (and (eq kind :time) (find component "YMDdFWwE")))
    (error "err:FOFD1350 — format-~(~a~): component [~a] not available in this value"
           kind component)))

(defun %format-year (y first second wmin wmax era-p)
  "§9.8.4.4: `the value of the year as output is the value of the year
component of the supplied value modulo ten to the power N' — N the maximum
width when finite, else the decimal-digit-pattern's digit signs when two or
more ([Y#0 00 0] of 654321 is 54321), else the whole year. ERA-P (an [E]
marker) drops the sign, the era saying BC itself (format-date-en-029)."
  (let* ((token (if (zerop (length first)) "1" first))
         (w (and (%decimal-pattern-p token) (%digit-signs token)))
         (n (cond (wmax wmax) ((and w (>= w 2)) w)))
         (s (%present-int (if n (mod (abs y) (expt 10 n)) (abs y)) first second wmin)))
    (if (and (minusp y) (not era-p)) (concatenate 'string "-" s) s)))

(defun %truncate-digits (s limit)
  "S with digits removed from its right end until it holds LIMIT, and `Any
grouping separator that immediately precedes a removed digit is also
removed' (§9.8.4.5)."
  (let ((chars (coerce s 'list)))
    (loop while (> (count-if #'%nd-p chars) limit)
          do (setf chars (butlast chars))
             (when (and chars (not (%nd-p (car (last chars)))))
               (setf chars (butlast chars))))
    (coerce chars 'string)))

(defun %trim-optional-zeros (s mandatory)
  "S without trailing zero digits beyond its first MANDATORY digits (and a
grouping separator left trailing): an optional position shows no
insignificant zero."
  (let ((chars (coerce s 'list)))
    (loop while (and chars (> (count-if #'%nd-p chars) mandatory)
                     (%nd-p (car (last chars))) (zerop (digit-char-p (car (last chars)))))
          do (setf chars (butlast chars))
             (when (and chars (not (%nd-p (car (last chars)))))
               (setf chars (butlast chars))))
    (coerce chars 'string)))

(defun %format-fraction (digits first wmin wmax)
  "§9.8.4.5's algorithm for [f]: the pattern extended or widened, REVERSED;
the fraction's digits reversed with insignificant zeroes removed, as an
integer; that formatted by fn:format-integer with the reversed pattern; the
result reversed, and excess digits cut from the right — so [f0'0'0] of .135
is 1'3'5 and [f1###,3-3] of .1 is 100. A token with no digit is
implementation-defined: the digits as they are."
  (let ((p (if (zerop (length first)) "1" first)))
    (if (not (%decimal-pattern-p p))
        digits
        (progn
          ;; a single mandatory digit with no finite maximum keeps the
          ;; value's precision — [f1] and [f,1-*] alike (QT3 format-time-013t,
          ;; XSLT30TS format-date-013a: 456 where the bare algorithm gives 4)
          (when (and (null wmax) (= (length p) 1))
            (setf p (concatenate 'string p (make-string (max 0 (1- (length digits))) :initial-element #\#))))
          (when (and wmin (> wmin (count-if #'%nd-p p)))
            (setf p (%widen-pattern p wmin :from-left t)))
          (when (and wmax (< (%digit-signs p) wmax))
            (setf p (concatenate 'string p (make-string (- wmax (%digit-signs p)) :initial-element #\#))))
          (let* ((rev (string-left-trim "0" (reverse digits)))
                 (value (if (zerop (length rev)) 0 (parse-integer rev)))
                 (s (%truncate-digits (reverse (%fi value (reverse p) nil)) (%digit-signs p))))
            ;; what truncation leaves in OPTIONAL positions shows no
            ;; trailing zero: [f,*-2] of .006 is 0, not 00 (format-time-023u)
            (%trim-optional-zeros s (count-if #'%nd-p p)))))))

(defun %component-name (names-en names-de index language)
  (aref (if (eq language :de) names-de names-en) index))

(defun %format-ampm (hour first &optional width-max)
  "§9.8.4.7 leaves P to the implementation: am/pm, in the case the first
modifier names — n lower, N upper, Nn title (format-time-021's am/Am/AM).
A width modifier's MAXIMUM truncates as it does any name
(%PRESENT-NAME): [PNn,1-1] is A, not Am (XSLT30TS date-064, 2026-10-05;
the width was ignored)."
  (let* ((s (if (< hour 12) "am" "pm"))
         (s (cond ((string= first "N") (string-upcase s))
                  ((string= first "Nn") (string-capitalize s))
                  (t s))))
    (if (and width-max (< width-max (length s)))
        (subseq s 0 width-max)
        s)))

(defun %format-date-marker (component first second wmin wmax comp language)
  "A date component's output: M, D, d, F, W, w."
  (flet ((named-p (default) (find (char (if (plusp (length first)) first default) 0) "Nn"))
         (ymd (what) (values (funcall comp :year what) (funcall comp :month what) (funcall comp :day what))))
    (ecase component
      (#\M (let ((m (funcall comp :month "M")))
             (if (named-p "1")
                 (%present-name (%component-name +month-names+ +month-names-de+ (1- m) language)
                                first (%name-width wmin wmax))
                 (%present-int m first second wmin))))
      (#\D (%present-int (funcall comp :day "D") first second wmin))
      (#\d (%present-int (multiple-value-call #'%day-of-year (ymd "d")) first second wmin))
      (#\F (let ((dw (multiple-value-call #'%day-of-week (ymd "F"))))
             (if (named-p "n")
                 (%present-name (%component-name +day-names+ +day-names-de+ (1- dw) language)
                                (if (zerop (length first)) "Nn" first) (%name-width wmin wmax))
                 (%present-int dw first second wmin))))
      (#\W (%present-int (multiple-value-call #'%iso-week (ymd "W")) first second wmin))
      (#\w (%present-int (multiple-value-call #'%iso-week-of-month (ymd "w")) first second wmin)))))

(defun %format-time-marker (component first second wmin wmax comps comp)
  "A time component's output: H, h, P, m, s, f."
  (ecase component
    (#\H (%present-int (funcall comp :hour "H") first second wmin))
    (#\h (let ((h (mod (funcall comp :hour "h") 12))) (%present-int (if (zerop h) 12 h) first second wmin)))
    (#\P (%format-ampm (funcall comp :hour "P") first wmax))
    (#\m (%present-int (funcall comp :minute "m") (if (zerop (length first)) "01" first) second wmin))
    (#\s (%present-int (funcall comp :second "s") (if (zerop (length first)) "01" first) second wmin))
    (#\f (%format-fraction (or (getf comps :fraction) "") first wmin wmax))))

(defun %format-marker (component first second wmin wmax comps comp language era-p)
  "One variable marker's output."
  (cond ((char= component #\Y)
         (%format-year (%era-year comps (funcall comp :year "Y")) first second wmin wmax era-p))
        ((find component "MDdFWw")
         (%format-date-marker component first second wmin wmax comp language))
        ((find component "HhPmsf")
         (%format-time-marker component first second wmin wmax comps comp))
        ((find component "Zz")
         (%format-tz (getf comps :tz) first second wmax (char= component #\z) (getf comps :tz-namer)))
        ((char= component #\C) "AD")
        (t (if (minusp (%era-year comps (or (getf comps :year) 1))) "BC" "AD"))))

(defun %format-datetime-picture (v picture kind &optional language tz-namer no-year-zero)
  "Render PICTURE against value V. KIND (:date :time :date-time)
   gates which components are permitted (FOFD1350 when a picture
   asks a date for a time component and vice versa). NO-YEAR-ZERO, the
   calendar's numbering of the years before 1 where PICTURE writes an era
   (%ERA-YEAR)."
  (let* ((era-p (search "[E" picture))
         (comps (append (%dt-components v)
                        (list :tz-namer tz-namer :no-year-zero (and era-p no-year-zero))))
         (out (make-string-output-stream))
         (i 0) (n (length picture)))
    (flet ((comp (key what)
             (or (getf comps key)
                 (error "err:FOFD1350 — format-~(~a~): component [~a] not available in this value"
                        kind what))))
      (loop while (< i n) do
        (let ((c (char picture i)))
          (cond
            ((and (char= c #\[) (< (1+ i) n) (char= (char picture (1+ i)) #\[))
             (write-char #\[ out) (incf i 2))
            ((and (char= c #\]) (< (1+ i) n) (char= (char picture (1+ i)) #\]))
             (write-char #\] out) (incf i 2))
            ((char= c #\[)
             (let ((close (position #\] picture :start i)))
               (unless close (%fofd1340 "unclosed marker in ~s" picture))
               (multiple-value-bind (component first second wmin wmax)
                   (%parse-marker (remove-if (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return)))
                                             (subseq picture (1+ i) close)))
                 (%check-component component kind)
                 (write-string (%format-marker component first second wmin wmax comps #'comp language era-p)
                               out))
               (setf i (1+ close))))
            (t (write-char c out) (incf i)))))
      (get-output-stream-string out))))

(defun %check-calendar (calendar)
  "§9.8.4.8: `The calendar value if present must be a valid EQName' and, in
no namespace, `must identify a calendar with a designator specified below'
— each err:FOFD1340 (Q{}ZODIAC, ZODIAC, :w, Q{}1). Returns :supported (AD,
ISO, CE), or :fallback (another designator, or a namespaced calendar).
An NCName is context.lisp's %NCNAME-P, the production's own transcription:
this file defined an ALPHA-CHAR-P copy that, loading later, replaced it
engine-wide (the integration gate's ncname-production, 2026-10-03)."
  (multiple-value-bind (uri local)
      (cond ((and (> (length calendar) 2) (string= "Q{" calendar :end2 2))
             (let ((close (position #\} calendar)))
               (unless close (%fofd1340 "calendar ~s is not an EQName" calendar))
               (values (subseq calendar 2 close) (subseq calendar (1+ close)))))
            (t (let ((colon (position #\: calendar)))
                 (if colon
                     (progn (unless (%ncname-p (subseq calendar 0 colon))
                              (%fofd1340 "calendar ~s is not an EQName" calendar))
                            (values "prefixed" (subseq calendar (1+ colon))))
                     (values "" calendar)))))
    (unless (%ncname-p local) (%fofd1340 "calendar ~s is not an EQName" calendar))
    (cond ((plusp (length uri)) :fallback)
          ((not (member local +calendar-designators+ :test #'string=))
           (%fofd1340 "calendar ~s is not one of the designators" calendar))
          ((member local '("AD" "ISO" "CE") :test #'string=) :supported)
          (t :fallback))))

;;; ===================================================================
;;; The $place argument — F&O 3.1 §9.8.4.8 and §9.8.4.6's [ZN]
;;; ===================================================================
;;;
;;; `If the $place argument is supplied in the form of an IANA timezone name
;;; that is recognized by the implementation, then the date or time being
;;; formatted is adjusted to the timezone offset applicable in that timezone
;;; ... This adjustment takes daylight savings time into account where
;;; possible' (§9.8.4.8); `If the first presentation modifier is N, then the
;;; timezone is output (where possible) as a timezone name, for example EST
;;; or CET ... In the absence of this information, the implementation may
;;; apply a default, for example by using the timezone names that are
;;; conventional in North America. If no timezone name can be identified,
;;; the timezone offset is output using the fallback format +01:01'
;;; (§9.8.4.6). The places recognized are implementation-defined: these.
;;; Until 2026-10-09 (K1) $place was ignored and [ZN] was always numeric.

(defparameter +place-zones+
  '(("America/New_York" -300 "EST" -240 "EDT" :us)
    ("America/Chicago" -360 "CST" -300 "CDT" :us)
    ("America/Denver" -420 "MST" -360 "MDT" :us)
    ("America/Phoenix" -420 "MST" nil nil nil)
    ("America/Los_Angeles" -480 "PST" -420 "PDT" :us)
    ("America/Anchorage" -540 "AKST" -480 "AKDT" :us)
    ("Pacific/Honolulu" -600 "HST" nil nil nil)
    ("Europe/London" 0 "GMT" 60 "BST" :eu)
    ("Europe/Paris" 60 "CET" 120 "CEST" :eu)
    ("Europe/Berlin" 60 "CET" 120 "CEST" :eu)
    ("Europe/Rome" 60 "CET" 120 "CEST" :eu)
    ("Europe/Madrid" 60 "CET" 120 "CEST" :eu)
    ("Europe/Amsterdam" 60 "CET" 120 "CEST" :eu)
    ("Europe/Helsinki" 120 "EET" 180 "EEST" :eu)
    ("Asia/Kolkata" 330 "IST" nil nil nil)
    ("Asia/Tokyo" 540 "JST" nil nil nil)
    ("UTC" 0 "UTC" nil nil nil))
  "IANA timezone names this processor recognizes as a $place: (NAME
   STANDARD-MINUTES STANDARD-NAME DAYLIGHT-MINUTES DAYLIGHT-NAME RULE), RULE
   :US or :EU (%DAYLIGHT-P) or NIL for none.")

(defparameter +us-zone-names+
  '((:standard (-600 . "HST") (-540 . "AKST") (-480 . "PST") (-420 . "MST") (-360 . "CST") (-300 . "EST"))
    (:daylight (-600 . "HST") (-480 . "AKDT") (-420 . "PDT") (-360 . "MDT") (-300 . "CDT") (-240 . "EDT"))
    (:anywhere (0 . "GMT") (330 . "IST")))
  "The timezone names conventional in North America by offset and season —
   the country code `us' and the default place — and the two §9.8.4.6's
   table names elsewhere (GMT, IST).")

(defun %utc-minutes (y m d h mi)
  (+ (* 1440 (%day-number y m d)) (* 60 h) mi))

(defun %nth-sunday (y m n)
  "The day of month of the Nth Sunday of Y-M, or of the last when N is :LAST."
  (let ((first (- 7 (mod (1- (%day-of-week y m 1)) 7)))   ; ISO 7 = Sunday
        (days (if (= m 2) 28 (if (member m '(4 6 9 11)) 30 31))))
    (if (eq n :last)
        (loop for d downfrom (+ first 28) by 7 when (<= d days) return d)
        (+ first (* 7 (1- n))))))

(defun %daylight-p (rule utc-minutes y standard daylight)
  "Is the instant UTC-MINUTES in RULE's daylight saving time in year Y?
   US (since 2007): from 02:00 local standard time on the second Sunday of
   March to 02:00 local daylight time on the first Sunday of November. EU
   (since 1996): from 01:00 UTC on the last Sunday of March to 01:00 UTC on
   the last Sunday of October. Before those years, never — `where
   possible', the database this table stands for not being carried."
  (case rule
    (:us (and (>= y 2007)
              (<= (- (%utc-minutes y 3 (%nth-sunday y 3 2) 2 0) standard) utc-minutes)
              (< utc-minutes (- (%utc-minutes y 11 (%nth-sunday y 11 1) 2 0) daylight))))
    (:eu (and (>= y 1996)
              (<= (%utc-minutes y 3 (%nth-sunday y 3 :last) 1 0) utc-minutes)
              (< utc-minutes (%utc-minutes y 10 (%nth-sunday y 10 :last) 1 0))))))

(defun %value-utc-minutes (comps)
  "The UTC instant of a value with a date, from its components (its own
   timezone, or none taken as UTC); NIL for a time with no date."
  (when (getf comps :year)
    (let ((tz (getf comps :tz)))
      (- (%utc-minutes (getf comps :year) (getf comps :month) (getf comps :day)
                       (or (getf comps :hour) 0) (or (getf comps :minute) 0))
         (cond ((or (null tz) (equal tz "Z")) 0)
               (t (* (if (char= (char tz 0) #\-) -1 1)
                     (+ (* 60 (parse-integer tz :start 1 :end 3)) (parse-integer tz :start 4 :end 6)))))))))

(defun %adjust-to-offset (value minutes kind)
  "VALUE adjusted to the timezone offset MINUTES (fn:adjust-*-to-timezone)."
  (let ((dur (cl-xml-vocabularies/datetime:make-day-time-duration
              :negative-p (minusp minutes) :hours (floor (abs minutes) 60) :minutes (mod (abs minutes) 60))))
    (ecase kind
      (:date-time (fn:|adjust-dateTime-to-timezone| value dur))
      (:date (fn:|adjust-date-to-timezone| value dur))
      (:time (fn:|adjust-time-to-timezone| value dur)))))

(defun %apply-place (value kind place)
  "VALUE as $place has it formatted, and the [ZN] namer, as (values VALUE
   NAMER): an IANA zone of +PLACE-ZONES+ adjusts VALUE to its offset at that
   instant (daylight saving where the value has a date) and names its two
   offsets; anything else — the country code `us', no place, a place not
   recognized (`the default place ... is used') — leaves VALUE and names by
   +US-ZONE-NAMES+, the season the value's date's."
  (let ((zone (and place (assoc place +place-zones+ :test #'string-equal))))
    (if zone
        (destructuring-bind (standard standard-name daylight daylight-name rule) (rest zone)
          (let* ((instant (%value-utc-minutes (%dt-components value)))
                 (offset (if (and instant rule
                                  (%daylight-p rule instant (getf (%dt-components value) :year) standard daylight))
                             daylight standard)))
            (values (%adjust-to-offset value offset kind)
                    (lambda (minutes)
                      (cond ((= minutes standard) standard-name)
                            ((and daylight (= minutes daylight)) daylight-name))))))
        (let* ((comps (%dt-components value))
               (instant (%value-utc-minutes comps))
               (season (if (and instant (%daylight-p :us instant (getf comps :year) -300 -240))
                           :daylight :standard)))
          (values value
                  (lambda (minutes)
                    (or (cdr (assoc minutes (cdr (assoc season +us-zone-names+))))
                        (cdr (assoc minutes (cdr (assoc :anywhere +us-zone-names+)))))))))))

(defun %era-year (comps y)
  "Y, the value's year, as a calendar with an era numbers it: under 4.0, in
   the AD calendar (or none given; COMPS' :NO-YEAR-ZERO), there is no year
   zero, so a year below 1 is one less — spec:fn-40#lang-cal-place “The
   language, calendar, and place arguments”, `modern historians generally use
   a numbering system in which there is no year zero (the year before 1 CE is
   thus 1 BCE). This is the convention that should be used when the requested
   calendar is OS (Julian) or AD (Gregorian)', where XSD 1.1 numbers that year
   zero: -0055 is 56 BC. The ISO calendar keeps the year it has, and 3.1 the
   year as XSD 1.0 read it, 55 BC (QT3 format-date-en141) (internal record of 2026-12-04)."
  (if (and (getf comps :no-year-zero) (< y 1)) (1- y) y))

(defun %format-dt-entry (value picture kind &optional language calendar place)
  "F&O 3.1 §9.8.4.8: a language or calendar the processor does not
   support falls back — English, AD — and the output says so, prefixed
   `[Language: en]' / `[Calendar: AD]' (XSLT30TS format-date-en-032/033).
   German (de) names are supported since 2026-10-03."
  (let* ((language (and language (to-xpath-string (xt:unwrap language))))
         (place (and place (let ((p (to-xpath-string (xt:unwrap place)))) (and (plusp (length p)) p))))
         (calendar (and calendar (to-xpath-string (xt:unwrap calendar))))
         (lang (cond ((or (null language) (zerop (length language))) :en)
                     ((string-equal "en" language :end2 (min 2 (length language))) :en)
                     ((string-equal "de" language :end2 (min 2 (length language))) :de)
                     (t :fallback)))
         (cal (and calendar (plusp (length calendar)) (%check-calendar calendar))))
    (cond
      ((null value) nil)
      (t (concatenate 'string
                      (if (eq lang :fallback) "[Language: en]" "")
                      (if (eq cal :fallback) "[Calendar: AD]" "")
                      (multiple-value-bind (v namer)
                          (%apply-place (xt:unwrap (if (and (consp value) (null (cdr value)))
                                                       (car value) value))
                                        kind place)
                        (%format-datetime-picture
                         v (to-xpath-string picture) kind lang namer
                         ;; no year zero, but in ISO's calendar (%ERA-YEAR)
                         (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                              (not (equal calendar "ISO"))))))))))

(defun fn:|format-dateTime| (value picture &optional language calendar place)
  "fn:format-dateTime($value as xs:dateTime?, $picture, $language?,
   $calendar?, $place?) => xs:string?  (F&O §9.8.4)"
  (%format-dt-entry value picture :date-time language calendar place))

(defun fn:|format-date| (value picture &optional language calendar place)
  "fn:format-date($value as xs:date?, ...) => xs:string?"
  (%format-dt-entry value picture :date language calendar place))

(defun fn:|format-time| (value picture &optional language calendar place)
  "fn:format-time($value as xs:time?, ...) => xs:string?"
  (%format-dt-entry value picture :time language calendar place))
