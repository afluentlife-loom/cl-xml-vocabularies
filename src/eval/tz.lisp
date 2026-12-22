;;;; tz.lisp — the civil time-zone database fn:civil-timezone answers from
;;;; (Cloud1 TZ, issue #34): one reader of TZif files, one reader of the tz
;;;; text source, and the chain of sources over them.
;;;;
;;;; THE DECISION. David, 2026-10-19: "go with the reader over zoneinfo, pin
;;;; tzdata". No time-zone library. Until then this tree carried no time-zone
;;;; data and fn:civil-timezone raised err:FODT0004 for every place
;;;; (fn40-datetime.lisp, the 2026-10-12 decision this one replaces).
;;;;
;;;; ONE QUESTION, ONE OWNER. CIVIL-UTC-OFFSET answers `the UTC offset at
;;;; instant T in place P', in seconds east of UTC, and names the source
;;;; that answered. Everything else here serves it.
;;;;
;;;; THE SOURCES, IN ORDER (TIMEZONE-SOURCES). The first that holds the
;;;; place answers:
;;;;   1. an explicit override: the special *TIMEZONE-DATABASE-OVERRIDE*,
;;;;      else the environment variable CL_XML_VOCABULARIES_TZDIR — a
;;;;      directory of TZif files or of tz text source;
;;;;   2. the system zoneinfo: $TZDIR, else /usr/share/zoneinfo;
;;;;   2a. the installed compiled pack of the pinned release (internal record of 2026-12-16, David
;;;;      2026-12-16, "a pinned compiled tz pack": Windows has no zoneinfo):
;;;;      *TIMEZONE-PACK-DIRECTORY*'s tzdata-RELEASE/, TZif files that
;;;;      tools/tz-pack.lisp compiles from 3.'s source, pinned by
;;;;      data/tz-pack.sexp;
;;;;   3. the pinned tzdata: data/corpora.sexp's :TZDATA entry (IANA release
;;;;      2026e at a recorded commit and digest), read as TEXT SOURCE from
;;;;      the corpus cache once tools/corpus.sh has filled it.
;;;; A directory is read as TZif when it holds TZif files (its UTC zone is
;;;; one), else as text source when it holds tzdata.zi or the source files.
;;;;
;;;; THE MACHINE'S OWN PLACE (the default place, spec:fn-40#func-civil-timezone “fn:civil-timezone”): $TZ when
;;;; it names a zone or is a POSIX TZ string, else /etc/localtime, else —
;;;; a reading beyond the REC, warned of and refused under
;;;; DOM:*STRICT-READINGS* — UTC, as glibc reads a machine with no zone.
;;;;
;;;; REFUSALS. A place no source holds is UNKNOWN-TIMEZONE-PLACE, carrying
;;;; err:FODT0004, the draft's code
;;;; (`This includes the case where the given place is not present in the
;;;; timezone database'). No source at all is TIMEZONE-DATABASE-UNAVAILABLE,
;;;; an engine-defined condition that names every source it tried. It is a
;;;; dynamic error carrying FODT0004, so a try/catch on that code still
;;;; catches it, but its own name and message say the database was missing,
;;;; not the place. Neither path ever returns a guessed offset.
;;;;
;;;; WHY THE PINNED SOURCE IS READ AS TEXT, NOT COMPILED TO TZif (TZ2).
;;;; Both forms need the same thing: the rules of the tz source evaluated in
;;;; Lisp (zic's semantics). Compiling to TZif adds a binary encoder and a
;;;; generated tree on top of that evaluator, and its answers can only be
;;;; the evaluator's. So the text is read directly; CLOUD-REPORT.md has the
;;;; measurement against the system TZif files.

(in-package #:cl-xml-vocabularies/eval)

;;; ------------------------------------------------------------------
;;; The calendar (days since 1970-01-01, astronomical years)
;;; ------------------------------------------------------------------

(defun %tz-days (year month day)
  (cl-xml-vocabularies/datetime:days-from-civil year month day))

(defun %tz-year-of (seconds)
  "The year of the instant SECONDS (since 1970-01-01T00:00:00)."
  (values (cl-xml-vocabularies/datetime:civil-from-days (floor seconds 86400))))

(defun %tz-weekday (days)
  "0 for Sunday … 6 for Saturday: 1970-01-01 was a Thursday."
  (mod (+ days 4) 7))

(defun %tz-leap-year-p (year)
  (and (zerop (mod year 4)) (or (plusp (mod year 100)) (zerop (mod year 400)))))

(defun %tz-month-length (year month)
  (- (if (= month 12) (%tz-days (1+ year) 1 1) (%tz-days year (1+ month) 1))
     (%tz-days year month 1)))

(defun %tz-weekday-on-or-after (days weekday)
  (+ days (mod (- weekday (%tz-weekday days)) 7)))

(defun %tz-weekday-on-or-before (days weekday)
  (- days (mod (- (%tz-weekday days) weekday) 7)))

;;; ------------------------------------------------------------------
;;; The POSIX TZ string: a TZif footer, or $TZ
;;; ------------------------------------------------------------------

(defstruct (posix-tz (:constructor %make-posix-tz))
  "A POSIX TZ string read: offsets in seconds EAST of UTC (POSIX writes
   them west), and the two transition rules, each (KIND A B C TIME) with
   KIND :M (month A, week B, weekday C), :J (day A of 1-365, February 29
   never counted) or :N (day A of 0-365), TIME seconds of local time."
  std dst start end)

(defun %posix-parse-name (s pos)
  "The end of the zone abbreviation at POS: `<…>' quoted, else letters."
  (cond ((>= pos (length s)) nil)
        ((char= (char s pos) #\<)
         (let ((close (position #\> s :start pos))) (and close (1+ close))))
        (t (let ((end (or (position-if-not #'alpha-char-p s :start pos) (length s))))
             (and (>= (- end pos) 3) end)))))

(defun %posix-parse-time (s pos)
  "(values SECONDS END) for [+-]hh[:mm[:ss]] at POS, or NIL."
  (let ((sign 1) (p pos) (parts '()))
    (when (and (< p (length s)) (find (char s p) "+-"))
      (when (char= (char s p) #\-) (setf sign -1))
      (incf p))
    (loop
      (let ((end (or (position-if-not #'digit-char-p s :start p) (length s))))
        (when (= end p) (return-from %posix-parse-time nil))
        (push (parse-integer s :start p :end end) parts)
        (setf p end)
        (if (and (< p (length s)) (char= (char s p) #\:) (< (length parts) 3))
            (incf p)
            (return))))
    (destructuring-bind (h &optional (m 0) (sec 0)) (reverse parts)
      (values (* sign (+ (* h 3600) (* m 60) sec)) p))))

(defun %posix-parse-rule (s pos)
  "(values (KIND A B C TIME) END) for one transition rule at POS, or NIL."
  (flet ((int-at (p) (let ((e (or (position-if-not #'digit-char-p s :start p) (length s))))
                       (and (> e p) (values (parse-integer s :start p :end e) e)))))
    (multiple-value-bind (rule p)
        (cond ((>= pos (length s)) nil)
              ((char= (char s pos) #\M)
               (multiple-value-bind (m p1) (int-at (1+ pos))
                 (when (and m (< p1 (length s)) (char= (char s p1) #\.))
                   (multiple-value-bind (w p2) (int-at (1+ p1))
                     (when (and w (< p2 (length s)) (char= (char s p2) #\.))
                       (multiple-value-bind (d p3) (int-at (1+ p2))
                         (and d (values (list :m m w d) p3))))))))
              ((char= (char s pos) #\J)
               (multiple-value-bind (n p1) (int-at (1+ pos)) (and n (values (list :j n 0 0) p1))))
              (t (multiple-value-bind (n p1) (int-at pos) (and n (values (list :n n 0 0) p1)))))
      (when rule
        (if (and (< p (length s)) (char= (char s p) #\/))
            (multiple-value-bind (time p2) (%posix-parse-time s (1+ p))
              (and time (values (append rule (list time)) p2)))
            (values (append rule (list 7200)) p))))))

(defun parse-posix-tz (s)
  "S, a POSIX TZ string (`CET-1CEST,M3.5.0,M10.5.0/3', `<+0530>-5:30'), as
   a POSIX-TZ, or NIL when it is not one. A DST name with no rule takes
   the US rule, as glibc does; zic always writes the rule."
  (let ((p (%posix-parse-name s 0)))
    (when p
      (multiple-value-bind (west p) (%posix-parse-time s p)
        (when west
          (if (= p (length s))
              (%make-posix-tz :std (- west))
              (let ((p2 (%posix-parse-name s p)))
                (when p2
                  (multiple-value-bind (dwest p3) (%posix-parse-time s p2)
                    (let ((dst (if dwest (- dwest) (+ (- west) 3600)))
                          (p (if dwest p3 p2)))
                      (cond ((= p (length s))
                             (%make-posix-tz :std (- west) :dst dst
                                             :start '(:m 3 2 0 7200) :end '(:m 11 1 0 7200)))
                            ((char= (char s p) #\,)
                             (multiple-value-bind (start p) (%posix-parse-rule s (1+ p))
                               (when (and start (< p (length s)) (char= (char s p) #\,))
                                 (multiple-value-bind (end p) (%posix-parse-rule s (1+ p))
                                   (when (and end (= p (length s)))
                                     (%make-posix-tz :std (- west) :dst dst
                                                     :start start :end end)))))))))))))))))

(defun %posix-rule-seconds (rule year)
  "The local time, in seconds since 1970, at which RULE falls in YEAR."
  (destructuring-bind (kind a b c time) rule
    (+ time
       (* 86400
          (ecase kind
            (:m (let* ((first (%tz-weekday-on-or-after (%tz-days year a 1) c))
                       (day (+ first (* 7 (1- b))))
                       (last (+ (%tz-days year a 1) (%tz-month-length year a) -1)))
                  (loop while (> day last) do (decf day 7))
                  day))
            (:j (+ (%tz-days year 1 1) (1- a) (if (and (%tz-leap-year-p year) (>= a 60)) 1 0)))
            (:n (+ (%tz-days year 1 1) a)))))))

(defun posix-tz-offset (tz utc)
  "The offset, seconds east of UTC, the POSIX-TZ TZ gives at the instant UTC."
  (if (null (posix-tz-dst tz))
      (posix-tz-std tz)
      (let* ((std (posix-tz-std tz)) (dst (posix-tz-dst tz))
             (year (%tz-year-of (+ utc std)))
             (start (- (%posix-rule-seconds (posix-tz-start tz) year) std))
             (end (- (%posix-rule-seconds (posix-tz-end tz) year) dst)))
        (if (if (< start end)
                (and (<= start utc) (< utc end))
                (not (and (<= end utc) (< utc start))))
            dst
            std))))

;;; ------------------------------------------------------------------
;;; TZif (RFC 8536)
;;; ------------------------------------------------------------------

(defstruct (tzif (:constructor %make-tzif))
  "A TZif file read: VERSION 1, 2, 3 or 4; TRANSITIONS the transition
   instants, seconds since 1970, ascending; INDICES the local time type of
   each; OFFSETS each type's UT offset, seconds east; FOOTER its POSIX-TZ,
   or NIL."
  version transitions indices offsets footer)

(defun %tzif-integer (octets pos size)
  "The signed big-endian integer of SIZE octets at POS."
  (let ((n 0))
    (dotimes (i size) (setf n (+ (* n 256) (aref octets (+ pos i)))))
    (if (logbitp (1- (* 8 size)) n) (- n (ash 1 (* 8 size))) n)))

(defun %tzif-block (octets pos time-size)
  "(values TRANSITIONS INDICES OFFSETS END) for the data block whose header
   is at POS, with transition times of TIME-SIZE octets (RFC 8536 §3.1-3.2)."
  (destructuring-bind (isutcnt isstdcnt leapcnt timecnt typecnt charcnt)
      (loop for i from 0 below 6 collect (%tzif-integer octets (+ pos 20 (* 4 i)) 4))
    (let* ((p (+ pos 44))
           (transitions (coerce (loop for i below timecnt
                                      collect (%tzif-integer octets (+ p (* i time-size)) time-size))
                                'vector))
           (p (+ p (* timecnt time-size)))
           (indices (subseq octets p (+ p timecnt)))
           (p (+ p timecnt))
           (offsets (coerce (loop for i below typecnt
                                  collect (%tzif-integer octets (+ p (* 6 i)) 4))
                            'vector))
           (end (+ p (* 6 typecnt) charcnt (* leapcnt (+ time-size 4)) isstdcnt isutcnt)))
      (values transitions indices offsets end))))

(defun read-tzif (path)
  "The TZif file at PATH as a TZIF, or NIL when it is not one. Version 2
   and later are read from their 64-bit block and footer (RFC 8536 §3:
   `readers should ignore the version 1 header and data block')."
  (let ((octets (with-open-file (s path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
                  (when s
                    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                      (read-sequence v s)
                      v)))))
    (when (and octets (>= (length octets) 44)
               (equalp (subseq octets 0 4) #(84 90 105 102))) ; "TZif"
      (let ((version (if (zerop (aref octets 4)) 1 (- (aref octets 4) 48))))
        (multiple-value-bind (transitions indices offsets end) (%tzif-block octets 0 4)
          (if (= version 1)
              (%make-tzif :version 1 :transitions transitions :indices indices :offsets offsets)
              (multiple-value-bind (transitions indices offsets end) (%tzif-block octets end 8)
                (let* ((nl (and (< end (length octets)) (= (aref octets end) 10)
                                (position 10 octets :start (1+ end))))
                       (footer (and nl (map 'string #'code-char (subseq octets (1+ end) nl)))))
                  (%make-tzif :version version :transitions transitions :indices indices
                              :offsets offsets
                              :footer (and footer (plusp (length footer)) (parse-posix-tz footer)))))))))))

(defun tzif-offset (tzif utc)
  "The offset, seconds east of UTC, TZIF gives at the instant UTC. RFC 8536
   section 3.2: before the first transition, time type 0; after the last, the
   footer's TZ string when there is one (with no transitions at all, the
   footer alone)."
  (let* ((times (tzif-transitions tzif)) (n (length times)) (footer (tzif-footer tzif)))
    (cond ((and footer (or (zerop n) (> utc (aref times (1- n)))))
           (posix-tz-offset footer utc))
          ((or (zerop n) (< utc (aref times 0)))
           (aref (tzif-offsets tzif) 0))
          (t
           ;; the last transition at or before UTC
           (let ((lo 0) (hi (1- n)))
             (loop while (< lo hi)
                   do (let ((mid (ceiling (+ lo hi) 2)))
                        (if (<= (aref times mid) utc) (setf lo mid) (setf hi (1- mid)))))
             (aref (tzif-offsets tzif) (aref (tzif-indices tzif) lo)))))))

;;; ------------------------------------------------------------------
;;; The tz text source (zic.8's input: the source files, or tzdata.zi)
;;; ------------------------------------------------------------------

(defparameter +tz-source-files+
  '("africa" "antarctica" "asia" "australasia" "europe" "northamerica"
    "southamerica" "etcetera" "backward" "factory")
  "The tz repository's data files zic compiles by default (its Makefile's
   TDATA and BACKWARD): backzone, the pre-1970 alternatives, is not read.")

(defstruct (tz-rule (:constructor %make-tz-rule))
  "One Rule line: FROM and TO years (TO NIL for `max'); MONTH; ON one of
   (:dom D), (:last WD), (:ge WD D), (:le WD D); AT seconds with AT-KIND
   :wall, :standard or :utc; SAVE seconds."
  from to month on at at-kind save)

(defstruct (tz-zone-line (:constructor %make-tz-zone-line))
  "One Zone line or continuation: STDOFF seconds; RULES NIL (`-'), a fixed
   save in seconds, or a rule name; UNTIL NIL or (YEAR MONTH ON AT
   AT-KIND), local time."
  stdoff rules until)

(defstruct (tz-source (:constructor %make-tz-source))
  "A text source read: rule name -> rules, zone name -> lines, link name ->
   target; VERSION from tzdata.zi's `# version' line, when it has one."
  (rules (make-hash-table :test 'equal))
  (zones (make-hash-table :test 'equal))
  (links (make-hash-table :test 'equal))
  version
  ;; zone name -> (HORIZON TRANSITIONS OFFSETS INITIAL PERIODIC-FROM),
  ;; TZ-SOURCE-OFFSET's;
  ;; synchronized, as *TIMEZONE-SOURCE-CACHE* is (TZ-F4)
  (compiled (host:make-hash-table* :test 'equal :synchronized t)))

(defun %tz-abbrev-match (field names)
  "The index in NAMES of the one name FIELD abbreviates, ignoring case
   (zic.8: `Names must be in English and are case insensitive. They appear
   in several contexts … and may be abbreviated'), or NIL."
  (let ((hits (loop for name in names for i from 0
                    when (and (<= 1 (length field) (length name))
                              (string-equal field name :end2 (length field)))
                      collect i)))
    (and (= (length hits) 1) (first hits))))

(defparameter +tz-months+
  '("January" "February" "March" "April" "May" "June" "July" "August"
    "September" "October" "November" "December"))

(defparameter +tz-weekdays+
  '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(defun %tz-month (field)
  (let ((i (%tz-abbrev-match field +tz-months+)))
    (unless i (error "tz source: no month ~s" field))
    (1+ i)))

(defun %tz-weekday-named (field)
  (or (%tz-abbrev-match field +tz-weekdays+) (error "tz source: no weekday ~s" field)))

(defun %tz-time (field)
  "(values SECONDS KIND) for a zic time: [-]h[:mm[:ss[.f]]], `-' for 0,
   then an optional suffix — w wall, s standard, u g z UTC (d and s on a
   SAVE are read past: the value is the same)."
  (let* ((suffix (and (plusp (length field)) (alpha-char-p (char field (1- (length field))))
                      (char-downcase (char field (1- (length field))))))
         (body (if suffix (subseq field 0 (1- (length field))) field))
         (kind (case suffix ((#\s) :standard) ((#\u #\g #\z) :utc) (t :wall))))
    (if (or (string= body "-") (string= body ""))
        (values 0 kind)
        (let* ((sign (if (char= (char body 0) #\-) -1 1))
               (body (string-left-trim "-" body))
               (parts (loop with start = 0
                            for colon = (position #\: body :start start)
                            collect (subseq body start colon)
                            while colon do (setf start (1+ colon)))))
          (destructuring-bind (h &optional (m "0") (sec "0")) parts
            (values (* sign (+ (* 3600 (parse-integer h)) (* 60 (parse-integer m))
                               (floor (let ((dot (position #\. sec)))
                                        (if dot (parse-integer sec :end dot) (parse-integer sec))))))
                    kind))))))

(defun %tz-on (field)
  "A Rule's ON column, or an UNTIL's day: `5', `lastSun', `Sun>=8', `Sun<=25'."
  (cond ((every #'digit-char-p field) (list :dom (parse-integer field)))
        ((and (> (length field) 4) (string-equal "last" field :end2 4))
         (list :last (%tz-weekday-named (subseq field 4))))
        ((search ">=" field)
         (let ((at (search ">=" field)))
           (list :ge (%tz-weekday-named (subseq field 0 at)) (parse-integer field :start (+ at 2)))))
        ((search "<=" field)
         (let ((at (search "<=" field)))
           (list :le (%tz-weekday-named (subseq field 0 at)) (parse-integer field :start (+ at 2)))))
        (t (error "tz source: no day ~s" field))))

(defun %tz-on-days (on year month)
  "The day, as days since 1970, ON names in MONTH of YEAR."
  (ecase (first on)
    (:dom (+ (%tz-days year month 1) (1- (second on))))
    (:last (%tz-weekday-on-or-before (+ (%tz-days year month 1) (%tz-month-length year month) -1)
                                     (second on)))
    (:ge (%tz-weekday-on-or-after (+ (%tz-days year month 1) (1- (third on))) (second on)))
    (:le (%tz-weekday-on-or-before (+ (%tz-days year month 1) (1- (third on))) (second on)))))

(defun %tz-year-field (field &key to)
  "A Rule's FROM or TO year: an integer, `minimum' or `maximum' (NIL, no
   bound), or for TO `only' (the FROM year, :ONLY here)."
  (cond ((every #'digit-char-p field) (parse-integer field))
        ((and to (%tz-abbrev-match field '("only" "maximum" "minimum")))
         (nth (%tz-abbrev-match field '("only" "maximum" "minimum")) '(:only nil nil)))
        ((%tz-abbrev-match field '("maximum" "minimum")) nil)
        (t (error "tz source: no year ~s" field))))

(defun %tz-rules-field (field)
  (cond ((string= field "-") nil)
        ((or (digit-char-p (char field 0))
             (and (> (length field) 1) (char= (char field 0) #\-)))
         (values (%tz-time field)))
        (t field)))

(defun %tz-until (fields)
  "An UNTIL column: YEAR [MONTH [DAY [TIME]]], or NIL when FIELDS is empty."
  (when fields
    (destructuring-bind (year &optional (month "Jan") (day "1") (time "0")) fields
      (multiple-value-bind (at kind) (%tz-time time)
        (list (parse-integer year) (%tz-month month) (%tz-on day) at kind)))))

(defun %tz-fields (line)
  "LINE's whitespace-separated fields, its `#' comment dropped."
  (let ((text (subseq line 0 (or (position #\# line) (length line)))))
    (loop with start = 0
          for b = (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Return))) text :start start)
          while b
          collect (let ((e (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Return))) text :start b)
                               (length text))))
                    (prog1 (subseq text b e) (setf start e))))))

(defun %tz-read-lines (source stream)
  "Read the Rule, Zone (with continuation) and Link lines of STREAM into SOURCE."
  (let ((zone nil))                     ; the zone a continuation line extends
    (loop for line = (read-line stream nil)
          while line
          do (when (and (null (tz-source-version source))
                        (> (length line) 10) (string= "# version " line :end2 10))
               (setf (tz-source-version source) (string-trim " " (subseq line 10))))
             (let ((f (%tz-fields line)))
               (when f
                 (flet ((zone-line (stdoff rules until)
                          (let ((l (%make-tz-zone-line :stdoff (values (%tz-time stdoff))
                                                       :rules (%tz-rules-field rules)
                                                       :until (%tz-until until))))
                            (setf (gethash zone (tz-source-zones source))
                                  (append (gethash zone (tz-source-zones source)) (list l)))
                            (unless (tz-zone-line-until l) (setf zone nil)))))
                   (if zone
                       (destructuring-bind (stdoff rules format &rest until) f
                         (declare (ignore format))
                         (zone-line stdoff rules until))
                       (case (%tz-abbrev-match (first f) '("Rule" "Zone" "Link"))
                         (0 (destructuring-bind (name from to type month on at save &rest letter) (rest f)
                              (declare (ignore type letter))
                              (let ((from (%tz-year-field from)))
                                (multiple-value-bind (at at-kind) (%tz-time at)
                                  (push (%make-tz-rule :from from
                                                       :to (let ((to (%tz-year-field to :to t)))
                                                             (if (eq to :only) from to))
                                                       :month (%tz-month month) :on (%tz-on on)
                                                       :at at :at-kind at-kind
                                                       :save (values (%tz-time save)))
                                        (gethash name (tz-source-rules source)))))))
                         (1 (destructuring-bind (name stdoff rules format &rest until) (rest f)
                              (declare (ignore format))
                              (setf zone name
                                    (gethash name (tz-source-zones source)) nil)
                              (zone-line stdoff rules until)))
                         (2 (destructuring-bind (target name) (rest f)
                              (setf (gethash name (tz-source-links source)) target)))
                         (t nil))))))))
  source)

(defun read-tz-source (directory)
  "The tz text source in DIRECTORY — its tzdata.zi when it has one, else
   the files +TZ-SOURCE-FILES+ — as a TZ-SOURCE, or NIL when it holds
   neither."
  (let* ((zi (probe-file (merge-pathnames "tzdata.zi" directory)))
         (files (if zi
                    (list zi)
                    (remove nil (mapcar (lambda (f) (probe-file (merge-pathnames f directory)))
                                        +tz-source-files+)))))
    (when files
      (let ((source (%make-tz-source)))
        (dolist (f files source)
          (with-open-file (s f :external-format :utf-8)
            (%tz-read-lines source s)))))))

(defun %tz-convert (local kind stdoff wall)
  "The instant of the local time LOCAL read as KIND: :utc as it is,
   :standard against STDOFF, :wall against WALL, the whole UTC offset in
   effect just before it (zic's reading, across a zone line's start too)."
  (ecase kind (:utc local) (:standard (- local stdoff)) (:wall (- local wall))))

(defun %tz-line-candidates (rules start-year end-year)
  "The occurrences of RULES worth reading for a zone line in effect from
   START-YEAR to END-YEAR, as (LOCAL-SECONDS RULE), in local-time order:
   every year in that span, and the last occurrence of a rule that ended
   before it (it sets the save the line starts with)."
  (let ((events '()))
    (dolist (r rules)
      (let ((from (or (tz-rule-from r) start-year))
            (to (or (tz-rule-to r) (1+ end-year))))
        (loop for y from (max from (1- start-year)) to (min to (1+ end-year))
              do (push (list (+ (* 86400 (%tz-on-days (tz-rule-on r) y (tz-rule-month r))) (tz-rule-at r)) r)
                       events))
        (when (and (< to (1- start-year)) (<= from to))
          (push (list (+ (* 86400 (%tz-on-days (tz-rule-on r) to (tz-rule-month r))) (tz-rule-at r)) r)
                events))))
    (sort events #'< :key #'first)))

(defun %tz-until-local (line)
  (destructuring-bind (year month on at kind) (tz-zone-line-until line)
    (values (+ (* 86400 (%tz-on-days on year month)) at) kind)))

(defun %tz-rule-line-events (source line start start-local start-kind save end-year)
  "For TZ-COMPILE-ZONE, a LINE whose RULES name a rule set: (values EVENTS
   START-SAVE SAVE) — its transitions after START as (INSTANT . OFFSET),
   in order; the save it starts with; the save in effect at its end. START
   is the instant the line takes effect (NIL for a zone's first line),
   START-LOCAL and START-KIND the previous UNTIL as written, SAVE the save
   carried over from the previous line."
  (let* ((stdoff (tz-zone-line-stdoff line))
         (carried (+ stdoff save))
         (rule-start (and start (%tz-convert start-local start-kind stdoff carried)))
         (start-year (if start (%tz-year-of (+ start carried)) (min end-year 1800)))
         (start-save 0) (run nil) (events '()))
    (dolist (c (%tz-line-candidates (gethash (tz-zone-line-rules line) (tz-source-rules source))
                                    start-year end-year))
      (destructuring-bind (local r) c
        (if (and start (null run)
                 (<= (%tz-convert local (tz-rule-at-kind r) stdoff carried) rule-start))
            ;; at or before the line's start: the save it starts with
            (setf start-save (tz-rule-save r))
            (let* ((wall-now (+ stdoff (or run start-save)))
                   (utc (%tz-convert local (tz-rule-at-kind r) stdoff wall-now)))
              (when (tz-zone-line-until line)
                (multiple-value-bind (u kind) (%tz-until-local line)
                  (when (>= utc (%tz-convert u kind stdoff wall-now)) (return))))
              (when (or (null start) (> utc start))
                (push (cons utc (+ stdoff (tz-rule-save r))) events)
                (setf run (tz-rule-save r)))))))
    (values (nreverse events) start-save (or run start-save))))

(defun tz-compile-zone (source lines horizon)
  "LINES, one zone's lines, compiled as zic compiles them, to HORIZON (a
   year): (values TRANSITIONS OFFSETS INITIAL) — the instants at which the
   UTC offset changes, ascending, the offset from each, and the offset
   before the first.

   zic's readings, each measured against the system's TZif files: a line
   takes effect at the previous line's UNTIL, read with that line's offsets
   (the save in effect just before it); which of the new line's rules is in
   effect then is judged by reading that same UNTIL with the NEW line's
   standard offset and the save carried over, a rule transition at or
   before it setting the offset the line starts with (America/Indiana/Knox
   2006, Asia/Omsk 1991: a rule and an UNTIL at one local time); a wall
   clock AT is read with the offset in effect just before it; and an UNTIL
   at or before a rule transition ends the line first (America/Chihuahua
   2022)."
  (let ((out '()) (start nil) (start-local nil) (start-kind nil)
        (save 0) (wall nil) (initial nil))
    (dolist (line lines)
      (let* ((stdoff (tz-zone-line-stdoff line))
             (rules (tz-zone-line-rules line))
             (until (tz-zone-line-until line))
             (end-year (if until (first until) horizon))
             (start-save (if (integerp rules) rules 0))
             (events '()))
        (when (stringp rules)
          (multiple-value-setq (events start-save save)
            (%tz-rule-line-events source line start start-local start-kind save end-year)))
        (unless (stringp rules) (setf save start-save))
        (if start
            (push (cons start (+ stdoff start-save)) out)
            (setf initial (+ stdoff start-save)))
        (dolist (e events) (push e out))
        (setf wall (+ stdoff save))
        (if until
            (multiple-value-bind (u kind) (%tz-until-local line)
              (setf start-local u start-kind kind
                    start (%tz-convert u kind stdoff wall)))
            (return))))
    (let ((ordered (nreverse out)))
      (values (map 'vector #'car ordered) (map 'vector #'cdr ordered) initial))))

(defun %tz-resolve-link (source name)
  (loop repeat 8
        while (and (not (gethash name (tz-source-zones source)))
                   (gethash name (tz-source-links source)))
        do (setf name (gethash name (tz-source-links source))))
  name)

(defconstant +tz-gregorian-cycle-seconds+ (* 146097 86400)
  "400 Gregorian years: 146,097 days, a whole number of weeks, so every
   date, weekday and rule falls on the same day of the cycle after it.")

(defun %tz-periodic-from (source lines)
  "The first year from which zone LINES repeat every 400 years: past every
   UNTIL and every finite year of every rule the lines name, with a year to
   spare on each side of a year boundary (a local time on 1 January can be
   UTC's 31 December). From it only `max' rules are in effect."
  (+ 2 (reduce #'max
               (loop for line in lines
                     for until = (tz-zone-line-until line)
                     for rules = (tz-zone-line-rules line)
                     when until collect (first until)
                     when (stringp rules)
                       append (loop for r in (gethash rules (tz-source-rules source))
                                    when (tz-rule-from r) collect (tz-rule-from r)
                                    when (tz-rule-to r) collect (tz-rule-to r)))
               :initial-value 1970)))

(defun tz-source-offset (source name utc)
  "The offset, seconds east of UTC, the text SOURCE gives zone NAME at the
   instant UTC, or NIL when SOURCE has no such zone: zone NAME compiled
   (TZ-COMPILE-ZONE), kept, and read as a TZif's transitions are.

   It is compiled to 2040, and past that ONCE to its periodic window: from
   %TZ-PERIODIC-FROM the zone repeats every 400 Gregorian years, so a later
   instant is moved back by whole cycles into that window (TZ-F1: compiling
   to `the year asked + 2' cost 0.8 s and 448 MB at year 2,000,000,
   exhausted 3 GB at zdump's edge year, and recompiled once a year on an
   ascending scan)."
  (let* ((zone (%tz-resolve-link source name))
         (lines (gethash zone (tz-source-zones source))))
    (when lines
      (let* ((cache (tz-source-compiled source))
             (hit (gethash zone cache))
             (periodic-from (if hit (fifth hit) (%tz-periodic-from source lines)))
             (year (%tz-year-of utc)))
        (when (>= year (+ periodic-from 400))
          (decf utc (* (floor (- year periodic-from) 400) +tz-gregorian-cycle-seconds+))
          (setf year (%tz-year-of utc)))
        (unless (and hit (> (first hit) year))
          (let ((horizon (if (<= (+ year 2) 2040) 2040 (+ periodic-from 402))))
            (multiple-value-bind (times offsets initial) (tz-compile-zone source lines horizon)
              (setf hit (setf (gethash zone cache) (list horizon times offsets initial periodic-from))))))
        (destructuring-bind (horizon times offsets initial periodic-from) hit
          (declare (ignore horizon periodic-from))
          (let ((n (length times)))
            (if (or (zerop n) (< utc (aref times 0)))
                initial
                (let ((lo 0) (hi (1- n)))
                  (loop while (< lo hi)
                        do (let ((mid (ceiling (+ lo hi) 2)))
                             (if (<= (aref times mid) utc) (setf lo mid) (setf hi (1- mid)))))
                  (aref offsets lo)))))))))

;;; ------------------------------------------------------------------
;;; The sources
;;; ------------------------------------------------------------------

(defvar *timezone-database-override* nil
  "An explicit time-zone database, consulted before every other source: a
   directory of TZif files or of tz text source. NIL defers to the
   environment variable CL_XML_VOCABULARIES_TZDIR, and when that is unset
   too there is no override.")

(defvar *timezone-source-cache* (host:make-hash-table* :test 'equal :synchronized t)
  "Directory namestring -> its TZ-SOURCE, and zone file namestring -> its
   TZIF (NIL when it is none): each read once. Synchronized: two threads
   may evaluate fn:civil-timezone at once (TZ-F4).")

(defun %tz-directory (name)
  (and name (plusp (length name))
       (uiop:ensure-directory-pathname name)))

(defun %tz-pinned-directory ()
  "The corpus cache directory of data/corpora.sexp's :TZDATA, when it has
   been filled, and its :RELEASE — asked of tools/corpus-cache.lisp, which
   owns the cache's layout (CACHED-ROOT), rather than rebuilt here. NIL
   when the manifest has no :TZDATA or it is unfilled."
  (let ((dir (ignore-errors (corpus-cache:cached-root :tzdata))))
    (when dir
      (values dir (getf (find :tzdata (corpus-cache:manifest) :key (lambda (e) (getf e :name)))
                        :release)))))

(defvar *timezone-pack-directory*
  (let ((env (uiop:getenv "CL_XML_VOCABULARIES_TZ_PACKS")))
    (if (plusp (length env))
        (uiop:ensure-directory-pathname env)
        (merge-pathnames "cl-xml-vocabularies/tz/" (uiop:xdg-data-home))))
  "Where installed time-zone packs live: tzdata-RELEASE/, a directory of
   TZif files tools/tz-pack.lisp compiles from the pinned tzdata
   (data/corpora.sexp's :TZDATA, its RELEASE the directory's name and its
   +VERSION), with the manifest PACK naming the source commit, its digest,
   the compiler and the tree's own digest (data/tz-pack.sexp pins it); the
   pinned compiled pack David asked for on 2026-12-16 (internal record of 2026-12-16). Data, not cache, as a
   Unicode pack is: set at load from CL_XML_VOCABULARIES_TZ_PACKS, else
   $XDG_DATA_HOME/cl-xml-vocabularies/tz/ — on Windows, which has no
   zoneinfo, %LOCALAPPDATA%\\cl-xml-vocabularies\\tz\\.")

(defun %tz-pack-directory ()
  "The installed pack of the pinned release — *TIMEZONE-PACK-DIRECTORY*'s
   tzdata-RELEASE/, RELEASE data/corpora.sexp's :TZDATA :RELEASE — when it
   exists, else NIL. One release: the pack the manifest pins, never an older
   one left beside it."
  (let ((release (ignore-errors
                  (getf (find :tzdata (corpus-cache:manifest) :key (lambda (e) (getf e :name)))
                        :release))))
    (and release
         (probe-file (merge-pathnames (format nil "tzdata-~a/" release) *timezone-pack-directory*)))))

(defun %tz-directory-form (dir)
  "How DIR is read: :TZIF when its UTC zone is a TZif file, :TEXT when it
   holds tz text source, NIL when it is neither (or absent)."
  (cond ((null dir) nil)
        ((some (lambda (z) (read-tzif (merge-pathnames z dir))) '("UTC" "Etc/UTC")) :tzif)
        ((or (probe-file (merge-pathnames "tzdata.zi" dir))
             (probe-file (merge-pathnames "europe" dir)))
         :text)))

(defun %tz-directory-version (dir)
  "The tzdata version DIR records: its +VERSION file (macOS), else
   tzdata.zi's `# version' line, else NIL."
  (let ((plus (probe-file (merge-pathnames "+VERSION" dir)))
        (zi (probe-file (merge-pathnames "tzdata.zi" dir))))
    (cond (plus (string-trim '(#\Space #\Newline #\Return #\Tab) (uiop:read-file-string plus)))
          (zi (with-open-file (s zi)
                (let ((line (read-line s nil "")))
                  (and (> (length line) 10) (string= "# version " line :end2 10)
                       (string-trim " " (subseq line 10))))))
          ;; a checkout of the tz repository: NEWS opens with its release
          ((probe-file (merge-pathnames "NEWS" dir))
           (with-open-file (s (merge-pathnames "NEWS" dir))
             (loop for line = (read-line s nil) while line
                   when (and (> (length line) 8) (string= "Release " line :end2 8))
                     return (subseq line 8 (position #\Space line :start 8))))))))

(defun %timezone-sources-read (override system)
  "TIMEZONE-SOURCES' list for the OVERRIDE and SYSTEM directories, read
   from the file system: each directory's form and version, the pinned
   tzdata's manifest entry and cache marker."
  (multiple-value-bind (pinned release) (%tz-pinned-directory)
    (remove nil
            (list (and override
                       (let ((dir (uiop:ensure-directory-pathname override)))
                         (list :name :override :directory dir :form (%tz-directory-form dir)
                               :version (%tz-directory-version dir))))
                  (list :name :system :directory system :form (%tz-directory-form system)
                        :version (%tz-directory-version system))
                  ;; internal record of 2026-12-16: the installed compiled pack of the pinned
                  ;; release, after the system's (Linux and macOS answer from
                  ;; their own zoneinfo, as before) and before the text
                  ;; source (on Windows, which has none, the pack answers)
                  (let ((pack (%tz-pack-directory)))
                    (and pack
                         (list :name :pack :directory pack :form (%tz-directory-form pack)
                               :version (%tz-directory-version pack))))
                  (list :name :pinned :directory pinned :form (and pinned (%tz-directory-form pinned))
                        :version release)))))

(defvar *timezone-sources-memo* (host:make-hash-table* :test 'equal :synchronized t)
  "TIMEZONE-SOURCES' answers, keyed by everything that chooses them: the
   override's namestring and the environment variables TZDIR,
   XDG_CACHE_HOME and CL_XML_VOCABULARIES_TZDIR (TZ-F3). A source filled
   or removed while the process runs is seen under a new key only.")

(defun timezone-sources ()
  "The time-zone sources, in the order they are consulted: a plist each,
   :NAME (:override, :system, :pack — when installed — or :pinned), :DIRECTORY, :FORM (:tzif, :text,
   or NIL when it cannot be read) and :VERSION (the tzdata release it
   records, or NIL). TZ3: this is the provenance report.

   Read from the file system once per key of *TIMEZONE-SOURCES-MEMO*, not
   on every call: fn:civil-timezone asks for them twice a call (TZ-F3)."
  (let* ((tzdir (uiop:getenv "TZDIR"))
         (env-override (uiop:getenv "CL_XML_VOCABULARIES_TZDIR"))
         (key (list (and *timezone-database-override* (namestring *timezone-database-override*))
                    tzdir (uiop:getenv "XDG_CACHE_HOME") env-override
                    (namestring *timezone-pack-directory*))))
    (or (gethash key *timezone-sources-memo*)
        (setf (gethash key *timezone-sources-memo*)
              (%timezone-sources-read (or *timezone-database-override* (%tz-directory env-override))
                                      (or (%tz-directory tzdir) #p"/usr/share/zoneinfo/"))))))

(defun %tz-zone-name-p (name)
  "Is NAME shaped as a tz zone name: ASCII letters, digits and `-+_./',
   no empty or `.'/`..' component and no leading `/'?"
  (and (stringp name) (plusp (length name))
       (every (lambda (c) (or (alphanumericp c) (find c "-+_./"))) name)
       (every (lambda (c) (< (char-code c) 128)) name)
       (char/= (char name 0) #\/)
       (notany (lambda (part) (member part '("" "." "..") :test #'string=))
               (uiop:split-string name :separator "/"))))

(defun %tz-listed-names (dir)
  "The zone and link names DIR's tzdata.zi lists (its `Z NAME' and
   `L TARGET NAME' lines), as an EQUAL hash set, or NIL when DIR has no
   tzdata.zi. Read once per directory (*TIMEZONE-SOURCE-CACHE*)."
  (let ((key (list :names (namestring dir))))
    (multiple-value-bind (names hit) (gethash key *timezone-source-cache*)
      (if hit
          names
          (setf (gethash key *timezone-source-cache*)
                (let ((zi (probe-file (merge-pathnames "tzdata.zi" dir))))
                  (when zi
                    (let ((set (make-hash-table :test 'equal)))
                      (with-open-file (s zi :external-format :utf-8)
                        (loop for line = (read-line s nil) while line
                              do (let ((f (and (> (length line) 2) (char= (char line 1) #\Space)
                                               (%tz-fields line))))
                                   (cond ((and f (string= (first f) "Z")) (setf (gethash (second f) set) t))
                                         ((and f (string= (first f) "L")) (setf (gethash (third f) set) t))))))
                      set))))))))

(defun %tz-directory-entries (dir)
  "DIR's entries as two lists of names, (SUBDIRECTORIES . FILES), each
   exactly as the directory spells them. Read once per directory
   (*TIMEZONE-SOURCE-CACHE*), as the zone files and tzdata.zi's names are:
   the exact-entry judgement of a directory with no tzdata.zi listed
   them on every call, 27 MB for 200 calls of CIVIL-UTC-OFFSET on macOS
   12, whose zoneinfo has no tzdata.zi, against a hash lookup on a Linux
   zoneinfo that has one — TZ-F3's bound failed on one host only (intel-gh
   H2, 2026-10-22)."
  (let ((key (list :entries (namestring dir))))
    (multiple-value-bind (entries hit) (gethash key *timezone-source-cache*)
      (if hit
          entries
          (setf (gethash key *timezone-source-cache*)
                (cons (mapcar (lambda (p) (car (last (pathname-directory p)))) (uiop:subdirectories dir))
                      (mapcar #'file-namestring (uiop:directory-files dir))))))))

(defun %tz-tzif-name-p (dir name)
  "Is NAME a zone or link of the TZif directory DIR — judged by the names,
   never by the file system (TZ-F5: on macOS's case-insensitive volume
   `europe/paris' opens Europe/Paris; `posixrules', Linux's `posix/…' and
   `right/…' are files in the directory but no zone of the database). The
   names are DIR's tzdata.zi's; without one, each component must match a
   directory entry exactly, and the trees and files zic adds beside the
   zones are refused by name."
  (let ((listed (%tz-listed-names dir)))
    (if listed
        (values (gethash name listed))
        (let ((parts (uiop:split-string name :separator "/"))
              (here dir))
          (and (not (member (first parts) '("posix" "right" "posixrules" "localtime") :test #'string=))
               (loop for part in (butlast parts)
                     always (find part (car (%tz-directory-entries here)) :test #'string=)
                     do (setf here (merge-pathnames (concatenate 'string part "/") here)))
               (find (car (last parts)) (cdr (%tz-directory-entries here)) :test #'string=)
               t)))))

(defun %tz-source-answer (source name utc)
  "The offset SOURCE (a TIMEZONE-SOURCES plist) gives NAME at UTC, or NIL.
   NAME must be one of the source's zone or link names, exactly (TZ-F5),
   and never `Factory': the tz source's placeholder for an image whose
   zone was never set, whose abbreviation `-00' zic.8 defines as `local
   time should be considered unspecified' — no civil offset is in use."
  (let ((dir (getf source :directory)))
    (unless (string= name "Factory")
      (ecase (getf source :form)
        ((nil) nil)
        (:tzif (when (%tz-tzif-name-p dir name)
                 (let* ((path (namestring (merge-pathnames name dir)))
                        (tzif (multiple-value-bind (v hit) (gethash path *timezone-source-cache*)
                                (if hit v (setf (gethash path *timezone-source-cache*)
                                                (and (not (uiop:directory-exists-p path))
                                                     (read-tzif path)))))))
                   (and tzif (tzif-offset tzif utc)))))
        (:text (let* ((key (namestring dir))
                      (src (or (gethash key *timezone-source-cache*)
                               (setf (gethash key *timezone-source-cache*) (read-tz-source dir)))))
                 (and src (tz-source-offset src name utc))))))))

(define-condition timezone-database-unavailable (xpath-dynamic-error) ()
  (:documentation
   "No time-zone database could be read: the override, the system
    zoneinfo and the pinned tzdata were all absent or unreadable. An
    engine-defined refusal, never a guessed offset; it carries err:FODT0004,
    the code F&O 4.0 gives when `no timezone information is available'."))

(define-condition unknown-timezone-place (xpath-dynamic-error)
  ((place :initarg :place :reader unknown-timezone-place-place))
  (:documentation
   "A place no source of the time-zone database holds — or whose name is
    not a zone name — carrying err:FODT0004 (F&O 4.0: `This includes the
    case where the given place is not present in the timezone
    database'), and the PLACE asked. The sibling of
    TIMEZONE-DATABASE-UNAVAILABLE: that one says the database was missing,
    this one the place."))

(defun %tz-refuse-unavailable (sources)
  (error 'timezone-database-unavailable
         :code :FODT0004
         :format-control "[FODT0004] no time-zone database is available: tried ~{~a~^, ~} ~
                          (set *TIMEZONE-DATABASE-OVERRIDE* or CL_XML_VOCABULARIES_TZDIR, ~
                          or fill the pinned tzdata: tools/corpus.sh fill)"
         :format-arguments (list (mapcar (lambda (s) (format nil "~(~a~) ~a" (getf s :name)
                                                             (or (getf s :directory) "(unfilled)")))
                                         sources))))

(defvar *tz-localtime-file* #p"/etc/localtime"
  "The machine's zone file, read for the default place when $TZ gives
   none. A special so a test can name a machine without one (TZ-F6).")

(define-condition default-place-utc-reading (cl-xml-vocabularies/dom:reading-beyond-the-rec)
  ()
  (:report
   (lambda (c stream)
     (declare (ignore c))
     (format stream "fn:civil-timezone: this machine names no place ($TZ unset, no ~a), so the default ~
                     place was read as UTC, as glibc reads an absent zone — beyond spec:fn-40#func-civil-timezone “fn:civil-timezone”, ~
                     where the default place is the dynamic context's; *STRICT-READINGS* refuses it ~
                     (err:FODT0004)"
             (namestring *tz-localtime-file*))))
  (:documentation
   "Signalled when fn:civil-timezone's default place is asked of a machine
    with neither $TZ nor a zone file (a bare container), and UTC answers
    (TZ-F6: the QT4 cases civil-timezone-001 and -008 expect an answer)."))

(defun %tz-default-place ()
  "(values KIND VALUE) for the machine's own place: (:zone NAME) when $TZ
   names a zone, (:posix POSIX-TZ) when it is a POSIX TZ string, else
   (:tzif TZIF) for *TZ-LOCALTIME-FILE*; NIL when there is none of these."
  (let* ((tz (uiop:getenv "TZ"))
         (tz (and tz (string-left-trim ":" tz))))
    (cond ((and tz (plusp (length tz)) (%tz-zone-name-p tz)
                (some (lambda (s) (and (getf s :form) (%tz-source-answer s tz 0))) (timezone-sources)))
           (values :zone tz))
          ((and tz (plusp (length tz)) (parse-posix-tz tz))
           (values :posix (parse-posix-tz tz)))
          (t (let ((tzif (read-tzif *tz-localtime-file*)))
               (and tzif (values :tzif tzif)))))))

(defun civil-utc-offset (place utc)
  "THE OWNER: (values OFFSET SOURCE) — the UTC offset, seconds east, in
   conventional use at the instant UTC (seconds since 1970-01-01T00:00Z)
   in PLACE, an IANA zone name, or NIL for the machine's own place; SOURCE
   the :NAME of the source that answered (:override, :system or :pinned),
   or :environment / :localtime for the machine's place given by $TZ as a
   POSIX string or by /etc/localtime, or :utc when the machine names no
   place at all and UTC answers — a reading beyond the REC, warned of
   (DEFAULT-PLACE-UTC-READING) and refused, FODT0004, under
   DOM:*STRICT-READINGS* (TZ-F6).

   err:FODT0004 when no source holds PLACE; TIMEZONE-DATABASE-UNAVAILABLE
   when no source can be read at all."
  (let ((sources (timezone-sources)))
    (when (null place)
      (multiple-value-bind (kind value) (%tz-default-place)
        (case kind
          (:zone (setf place value))
          (:posix (return-from civil-utc-offset (values (posix-tz-offset value utc) :environment)))
          (:tzif (return-from civil-utc-offset (values (tzif-offset value utc) :localtime)))
          (t (when cl-xml-vocabularies/dom:*strict-readings*
               (eval-error :FODT0004 "fn:civil-timezone: this machine has no default place ($TZ unset, no ~a), ~
                                      and *STRICT-READINGS* refuses reading it as UTC"
                           (namestring *tz-localtime-file*)))
             (warn 'default-place-utc-reading)
             (return-from civil-utc-offset (values 0 :utc))))))
    (unless (some (lambda (s) (getf s :form)) sources)
      (%tz-refuse-unavailable sources))
    (when (%tz-zone-name-p place)
      (dolist (s sources)
        (let ((offset (and (getf s :form) (%tz-source-answer s place utc))))
          (when offset (return-from civil-utc-offset (values offset (getf s :name)))))))
    (error 'unknown-timezone-place
           :code :FODT0004
           :place place
           :format-control "[FODT0004] fn:civil-timezone: ~s is not a place in the time-zone database (~{~(~a~)~^, ~})"
           :format-arguments (list place (mapcar (lambda (s) (getf s :name))
                                                 (remove nil sources :key (lambda (s) (getf s :form))))))))

(defun timezone-provenance (&optional place (utc 0))
  "TZ3: which source answers PLACE (NIL: the machine's place) and the
   tzdata version it records, as a plist (:SOURCE NAME :DIRECTORY D
   :VERSION V), the version NIL when the source records none."
  (multiple-value-bind (offset name) (civil-utc-offset place utc)
    (declare (ignore offset))
    (let ((s (find name (timezone-sources) :key (lambda (s) (getf s :name)))))
      (list :source name :directory (getf s :directory) :version (getf s :version)))))

(defun tz-civil-timezone-resolver (instant place)
  "*CIVIL-TIMEZONE-RESOLVER*'s default: the offset CIVIL-UTC-OFFSET gives
   for the xs:dateTime INSTANT (which has a timezone) and PLACE, in
   seconds east of UTC."
  (values (civil-utc-offset place (floor (cl-xml-vocabularies/datetime:datetime-total-seconds instant)))))
