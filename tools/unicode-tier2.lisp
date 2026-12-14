;;;; tools/unicode-tier2.lisp — the OCCASIONAL Unicode tier (U3, 2026-10-22).
;;;;
;;;; NEVER IN THE DEFAULT GATE. tools/verify-everything.lisp does not load
;;;; this file, and the tier-1 suite (test-xquery-reader-uv3-tiered-tests)
;;;; holds that true. It is the expensive half of "the support for other
;;;; Unicode versions is architecturally sound" (David, 2026-10-22): run it
;;;; on an idle machine — the test-outcome graph's complement pass names it —
;;;; and RE-RUN IT, unicode-90 included, AFTER ANY CHANGE TO A TABLE SET, THE
;;;; GENERATOR OR THE VERSION SEAM (David's decision of 2026-11-09, internal record of 2026-11-13): the
;;;; gate holds every version's tables only through tier 1's cells and the
;;;; regex-classes set.
;;;;
;;;;   (load "tools/unicode-tier2.lisp")
;;;;   (unicode-tier2:run)                       ; every part, every version
;;;;   (unicode-tier2:run :parts '(:ucd :normalization))
;;;;
;;;; Needs cl-xml-vocabularies/impl, /xquery and /test (it loads them), and
;;;; the pinned UCD files in the source cache (tools/fn40-unicode-tables.sh
;;;; fetches them); a missing file is a refusal naming the script.
;;;;
;;;; THE PARTS, each per shipped version:
;;;;   :ucd            every code point's general category and block, the
;;;;                   seam against UnicodeData.txt and Blocks.txt read HERE
;;;;                   by a parser of this file's own — not the generator's,
;;;;                   so a generator defect is visible
;;;;   :regex          the regex layer at that version: both sides of every
;;;;                   category transition and every block edge, through
;;;;                   heddle (complete for a piecewise-constant property —
;;;;                   tools/unicode-class-boundaries.lisp's argument)
;;;;   :normalization  the whole NormalizationTest.txt: UAX #15's five
;;;;                   invariants per line, and part 1's "every other code
;;;;                   point is its own normal form"
;;;;   :corpus         every Unicode-sensitive case at its declared version:
;;;;                   QT3 and QT4 fn/normalize-unicode, fn/lower-case,
;;;;                   fn/upper-case, and XSLT 3.0 unicode-90 (at 9.0.0,
;;;;                   as written and as intended, each booked apart),
;;;;                   each against +CORPUS-BOOKED+. XSLT 3.0 regex-classes
;;;;                   (at 6.0.0, 120 cases, ~24 s) left this tier for the
;;;;                   gate in internal record of 2026-11-13: xslt30-ceilings runs it under its
;;;;                   own ceiling and books its three failures by name
;;;;                   (*XSLT30-CEILING-CASES*).
;;;;
;;;; COST, measured 2026-10-22 and again 2026-11-13 (internal record of 2026-11-13) on the
;;;; Intel MBP (2.3 GHz i9): :ucd 1.4-2.8 s, :regex 0.5 s and :normalization
;;;; 9 s for all eight versions; :corpus about a minute for QT3/QT4 — and
;;;; XSLT 3.0 unicode-90. Its 1,460 cases took 0.2 s to the driver's 60 s
;;;; timeout each until internal record of 2026-11-13 hashed the general comparison's `. = $c'
;;;; (89% of a timed-out case's time): since then 0.0-57 s, no timeout,
;;;; 4,794 s of case time for the whole set (436 pass, 1,018 fail), except
;;;; that six cases (C and Cn x fn-matches13, -16, -19: a million error
;;;; elements over a 45-54 MB document) exhaust a 3 GB heap and kill the
;;;; image. THE WHOLE RUN, on an idle machine, never during a gate:
;;;;
;;;;   sbcl --dynamic-space-size 16384 --non-interactive \
;;;;     --eval '(load "tools/unicode-tier2.lisp")' \
;;;;     --eval '(print (unicode-tier2::xslt-failures "unicode-90"))'
;;;;
;;;; about 45 minutes on the the Apple M4 Max machine (80 on the x86-64 Intel Mac); should the image still
;;;; die, re-run with :from past the case it died in (each case is
;;;; independent) and book that case as failing. Its list goes into
;;;; data/unicode-90-booked.sexp, which +CORPUS-BOOKED+ reads. Booked
;;;; 2026-11-14 from that run on the the Apple M4 Max machine at e7b64ab2: 37 minutes in one
;;;; 16 GB image, 1,024 failing (the six heap cases finish and fail).
;;;;
;;;; UNICODE-90 INTENDED (decision of 2026-11-09 (b), internal record of 2026-11-15). As written the set
;;;; cannot judge the 9.0 classes: the catalogue never passes
;;;; unicode90-Gen-001.xsl's charclass, so its 1,444 Gen cases all test
;;;; \p{Ll}. The tier also reads it as intended — charclass bound to each
;;;; Gen case's document category through a scratch copy of the catalogue
;;;; (INTENDED-TEST-SET; the corpus is only read) — booked apart, in
;;;; data/unicode-90-intended-booked.sexp (+CORPUS-BOOKED+'s :XSLT30-INTENDED
;;;; row). Measured in 3 GB slices on the x86-64 Intel Mac at ed2d9d06: 1,253 pass, 207
;;;; fail, none exhausting the heap, 4,883 s of case time (max 59.8 s). THE
;;;; WHOLE RUN THAT BOOKS IT, one form, on an idle machine, never during a
;;;; gate:
;;;;
;;;;   sbcl --dynamic-space-size 16384 --non-interactive --eval '(progn (load "tools/unicode-tier2.lisp") (print (uiop:symbol-call :unicode-tier2 :xslt-failures "unicode-90" :intended t)))'
;;;;
;;;; Its list replaces the booking file's :UNBOOKED and empty list.

(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/impl")
  (asdf:load-system "cl-xml-vocabularies/xquery")
  (ql:quickload "cl-xml-vocabularies/test" :silent t))

(unless (fboundp (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST"))
  (load (asdf:system-relative-pathname "cl-xml-vocabularies" "test/gate-40.lisp")))

(defpackage #:unicode-tier2
  (:use #:cl)
  (:local-nicknames (#:text #:cl-xml-vocabularies/text)
                    (#:test #:cl-xml-vocabularies/test))
  (:export #:run #:+corpus-booked+ #:+normalization-booked+))

(in-package #:unicode-tier2)

(defun source (name version)
  "The pinned UCD file NAME of VERSION in the source cache, or a refusal."
  (let ((p (merge-pathnames (format nil "cl-xml-vocabularies/sources/~a-~a.txt" name version)
                            (or (uiop:getenv-absolute-directory "XDG_CACHE_HOME")
                                (merge-pathnames ".cache/" (user-homedir-pathname))))))
    (or (probe-file p)
        (error "unicode-tier2: ~a is not in the source cache — run tools/ucd-tables.sh pack ~a" p version))))

(defun lines (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for l = (read-line in nil) while l collect l)))

(defun fields (line &optional (sep #\;))
  (uiop:split-string line :separator (list sep)))

;;; ── :ucd — the seam against the files, read by this file's own parser ───

(defun file-categories (version)
  "Every code point's two-letter category from VERSION's UnicodeData.txt:
   listed lines, <…, First>/<…, Last> ranges, Cn for the rest."
  (let ((cats (make-array #x110000 :initial-element "Cn")) (first nil))
    (dolist (l (lines (source "UnicodeData" version)) cats)
      (when (plusp (length l))
        (destructuring-bind (cp name cat &rest rest) (fields l)
          (declare (ignore rest))
          (let ((code (parse-integer cp :radix 16)))
            (cond ((search "First>" name) (setf first code))
                  ((search "Last>" name) (fill cats cat :start first :end (1+ code)))
                  (t (setf (aref cats code) cat)))))))))

(defun file-blocks (version)
  "VERSION's Blocks.txt as (START END NAME)."
  (loop for l in (lines (source "Blocks" version))
        for body = (string-trim " " (subseq l 0 (or (position #\# l) (length l))))
        when (plusp (length body))
          collect (destructuring-bind (range name) (fields body)
                    (let ((dots (search ".." range)))
                      (list (parse-integer range :end dots :radix 16)
                            (parse-integer range :start (+ dots 2) :radix 16)
                            (string-trim " " name))))))

(defun check-ucd (version)
  "Mismatches between the seam and VERSION's files over every code point."
  (let ((db (text:unicode-database version)) (cats (file-categories version))
        (blocks (file-blocks version)) (bad '()))
    (dotimes (cp #x110000)
      (unless (string= (aref cats cp) (text:general-category cp db))
        (push (list :category cp (aref cats cp) (text:general-category cp db)) bad)))
    (let ((owner (make-array #x110000 :initial-element nil)))
      (loop for (lo hi name) in blocks do (fill owner name :start lo :end (1+ hi)))
      (dotimes (cp #x110000)
        (unless (equal (aref owner cp) (text:block-of cp db))
          (push (list :block cp (aref owner cp) (text:block-of cp db)) bad))))
    (nreverse bad)))

;;; ── :regex — the regex layer at the version, at every place it changes ──

(defun regex-says (pattern cp)
  "Does PATTERN match code point CP, compiled at the run's version — through
   the version's own compile cache, as the engine's COMPILE-PATTERN does."
  (handler-case
      (heddle:xpath-regex-match-p
       (text:call-with-unicode-regex-cache (lambda () (heddle:compile-xpath-regex pattern)))
       (string (code-char cp)))
    (error () :error)))

(defun check-regex (version)
  "Both sides of every category transition and every block edge, through
   heddle under VERSION."
  (text:with-unicode-version (version)
    (let ((db (text:unicode-database)) (bad '()) (probes 0))
      (flet ((probe (pattern cp expected)
               (unless (<= #xD800 cp #xDFFF)
                 (incf probes)
                 (let ((got (regex-says pattern cp)))
                   (unless (eq (and got (not (eq got :error)) t) expected)
                     (push (list pattern cp expected got) bad))))))
        (loop for cp from 1 below #x110000
              for prev = (text:general-category (1- cp) db)
              for cat = (text:general-category cp db)
              unless (string= prev cat)
                do (probe (format nil "\\p{~a}" cat) cp t)
                   (probe (format nil "\\p{~a}" prev) cp nil)
                   (probe (format nil "\\p{~a}" prev) (1- cp) t)
                   (probe (format nil "\\p{~a}" cat) (1- cp) nil))
        (let ((blocks (file-blocks version)))
          (flet ((in-name-p (cp name)
                   ;; a name may be several rows (3.1.0's three `Private Use')
                   (and (find-if (lambda (b) (and (string= (third b) name) (<= (first b) cp (second b)))) blocks) t)))
            (loop for (lo hi name) in blocks
                  for p = (format nil "\\p{Is~a}" (remove #\Space name))
                  do (probe p lo t) (probe p hi t)
                     (when (> lo 0) (probe p (1- lo) (in-name-p (1- lo) name)))
                     (when (< hi #x10FFFF) (probe p (1+ hi) (in-name-p (1+ hi) name)))))))
      (values (nreverse bad) probes))))

;;; ── :normalization — the whole NormalizationTest.txt ────────────────────

(defparameter +normalization-booked+
  '(("3.1.0" 9
     "NormalizationTest-3.1.0.txt's lines for U+1D185..U+1D18B after U+0315 U+0300 U+05AE: column 2 lists the MUSICAL SYMBOL COMBINING mark TWICE where column 1 has it once (e.g. `0061 0315 0300 05AE 1D185 0062;00E0 05AE 1D185 1D185 0062'), so no normalization of column 1 can equal it — an erratum of that file; 4.1.0's file has the same lines with one."))
  "VERSION, the number of lines expected to fail, and why. Every other
   version's file holds line for line.")

(defun codes (field)
  (map 'string (lambda (h) (code-char (parse-integer h :radix 16)))
       (remove "" (uiop:split-string (string-trim " " field) :separator '(#\Space)) :test #'string=)))

(defun check-normalization (version)
  "UAX #15's NormalizationTest conformance over VERSION's file. Returns
   (values failing-lines line-count)."
  (let ((db (text:unicode-database version)) (bad '()) (n 0) (part1 (make-hash-table)) (in-part1 nil))
    (flet ((nf (s f) (text:normalize s f db)))
      (dolist (l (lines (source "NormalizationTest" version)))
        (cond ((or (zerop (length l)) (char= (char l 0) #\#)))
              ((char= (char l 0) #\@) (setf in-part1 (eql 0 (search "@Part1" l))))
              (t (incf n)
                 (destructuring-bind (c1 c2 c3 c4 c5 &rest rest) (mapcar #'codes (subseq (fields l) 0 5))
                   (declare (ignore rest))
                   (when (and in-part1 (= (length c1) 1)) (setf (gethash (char-code (char c1 0)) part1) t))
                   (unless (and (every (lambda (x) (string= c2 (nf x :nfc))) (list c1 c2 c3))
                                (every (lambda (x) (string= c4 (nf x :nfc))) (list c4 c5))
                                (every (lambda (x) (string= c3 (nf x :nfd))) (list c1 c2 c3))
                                (every (lambda (x) (string= c5 (nf x :nfd))) (list c4 c5))
                                (every (lambda (x) (string= c4 (nf x :nfkc))) (list c1 c2 c3 c4 c5))
                                (every (lambda (x) (string= c5 (nf x :nfkd))) (list c1 c2 c3 c4 c5)))
                     (push l bad))))))
      ;; Part 1: a code point not listed there is its own normal form in all four
      (dotimes (cp #x110000)
        (unless (or (<= #xD800 cp #xDFFF) (gethash cp part1))
          (let ((s (string (code-char cp))))
            (unless (every (lambda (f) (string= s (nf s f))) '(:nfc :nfd :nfkc :nfkd))
              (push (format nil "part 1: U+~4,'0X is not its own normal form" cp) bad))))))
    (values (nreverse bad) n)))

;;; ── :corpus — every Unicode-sensitive case at its declared version ──────

(defparameter +corpus-booked+
  '((:qt3 "fn/normalize-unicode.xml" ())
    (:qt3 "fn/lower-case.xml" ())
    (:qt3 "fn/upper-case.xml" ())
    (:qt4 "fn/normalize-unicode.xml" ())
    (:qt4 "fn/lower-case.xml" ())
    (:qt4 "fn/upper-case.xml" ())
    ;; regex-classes left for the gate (internal record of 2026-11-13): its three booked cases
    ;; are *XSLT30-CEILING-CASES*' now, one owner
    ;; booked 2026-11-14 from the whole run on the the Apple M4 Max machine (decision of 2026-11-09 S3):
    ;; 1,024 of 1,460, the corpus as written; the list is data
    (:xslt30 "unicode-90" (:file "data/unicode-90-booked.sexp"))
    ;; the INTENDED reading (decision of 2026-11-09 (b), internal record of 2026-11-15): charclass bound
    ;; to each Gen case's category, booked apart; :UNBOOKED until the
    ;; occasional machine's whole run (the header's second command)
    (:xslt30-intended "unicode-90" (:file "data/unicode-90-intended-booked.sexp")))
  "(CORPUS SET FAILING-CASES [WHY]) — the cases expected to FAIL at their
   declared version; any other failure, or a booked case passing, is red.
   CORPUS :XSLT30-INTENDED is XSLT 3.0 SET in its intended reading
   (XSLT-FAILURES :INTENDED). FAILING-CASES may be (:FILE PATH), the first
   datum read from that file under the system's root (unicode-90's 1,024
   names are data, not source). A set whose booking is :UNBOOKED — in a
   file, a first datum :UNBOOKED — has its failures printed and reported
   UNJUDGED, never green: (unicode-tier2::xslt-failures \"unicode-90\") is
   the list to book, with :INTENDED T for the intended reading's. unicode-90 was booked from the occasional machine's
   whole run (the header's command) on the the Apple M4 Max machine, 2026-11-14, one 16 GB image
   in 37 minutes: the six heap cases finish and fail. internal record of 2026-11-13 ran it whole on the
   Intel in slices (1,018 failing and 6 that exhaust a 3 GB heap,
   internal record of 2026-11-13) and classed every failure
   by mechanism: the catalogue never passes the stylesheet's charclass, so
   1,444 Gen cases test \\p{Ll} whatever their document, and the rest are
   corpus expectations and two heddle limits (s1-mechanisms.txt). The
   intended reading, measured by internal record of 2026-11-15 in 3 GB slices on the x86-64 Intel Mac
   (internal record of 2026-11-15): 1,253 pass,
   207 fail, none dying — 142 corpus expectations, 45 heddle limits and 20
   an engine defect, E1: a counted repeat past heddle's NFA limit goes to
   its :ppcre backend, which answers \\p{X} outside the version seam
   (internal record of 2026-11-15/s1-mechanisms.txt).")

(defun qt-failures (corpus set)
  "The cases of SET that fail, in CORPUS :qt3 or :qt4, at their versions."
  (flet ((run-it ()
           (let* ((out (make-string-output-stream))
                  (vals (multiple-value-list
                         (let ((*standard-output* out) (test::*qt3-run-xquery-band* t))
                           (test::run-qt3-test-set set :verbose t)))))
             (values (loop for l in (uiop:split-string (get-output-stream-string out) :separator '(#\Newline))
                           when (and (> (length l) 5) (char= (char l 1) #\Space) (member (char l 2) '(#\x #\X)))
                             collect (subseq l 5 (or (position #\Space l :start 5) (length l))))
                     vals))))
    (if (eq corpus :qt4)
        (test::call-with-qt4-corpus #'run-it)
        (run-it))))

(defun intended-catalogue-text (ts-path)
  "unicode-90's catalogue at TS-PATH as text, with each case on
   unicode90-Gen-001.xsl given <param name=\"charclass\" select=\"'X'\"/>
   after its initial-mode, X the category its <source> document is named
   for (docs/unicode-X.xml): the INTENDED reading (decision of 2026-11-09 (b),
   internal record of 2026-11-15). The stylesheet's charclass defaults to 'Ll' and the catalogue
   never passes one, so as written all 1,444 Gen cases test \\p{Ll}. The
   corpus file is only read. Refuses unless every Gen case got exactly one
   binding."
  (let* ((open "<source file=\"docs/unicode-") (class nil) (bound 0) (gen 0)
         (text (with-output-to-string (out)
                 (dolist (l (lines ts-path))
                   (write-line l out)
                   (let ((s (search open l)))
                     (when s
                       (let ((from (+ s (length open))))
                         (setf class (subseq l from (search ".xml" l :start2 from))))))
                   (when (search "\"unicode90-Gen-001.xsl\"" l) (incf gen))
                   (when (and class (search "<initial-mode " l))
                     (format out "~a<param name=\"charclass\" select=\"'~a'\"/>~%"
                             (subseq l 0 (position #\< l)) class)
                     (incf bound)
                     (setf class nil))))))
    (unless (and (plusp gen) (= gen bound))
      (error "unicode-tier2: ~a: ~d Gen case(s), ~d charclass binding(s) — the catalogue's shape moved"
             ts-path gen bound))
    (values text bound)))

(defun intended-test-set (ts-path)
  "The test-set element of INTENDED-CATALOGUE-TEXT's copy of TS-PATH, read
   from a scratch file that is deleted after: the corpus is never written,
   and the cases' files still resolve in TS-PATH's directory (the caller
   passes that as the cases' directory)."
  (uiop:with-temporary-file (:stream out :pathname scratch :type "xml"
                             :prefix "unicode-90-intended" :external-format :utf-8)
    (write-string (intended-catalogue-text ts-path) out)
    :close-stream
    (cl-xml-vocabularies/dom:document-element (test::parse-xml-file scratch))))

(defun xslt-failures (set &key from to intended)
  "The cases of XSLT 3.0 SET that fail at its version, cases FROM below TO
   (all by default), with the occasional tier on. INTENDED: read unicode-90
   in its intended reading, each Gen case's charclass bound to its
   document's category (INTENDED-TEST-SET), not as written."
  (let* ((test::*unicode-tier-2* t)
         (entry (assoc set (test::parse-catalog) :test #'equal))
         (ts-path (cdr entry))
         (ts-root (if intended
                      (intended-test-set ts-path)
                      (cl-xml-vocabularies/dom:document-element (test::parse-xml-file ts-path))))
         (tcs (test::find-children ts-root "test-case"))
         (test::*current-test-set-name* set)
         (text:*unicode-version* (test::xslt30-set-unicode-version set ts-root))
         (failing '()) (run 0))
    (loop for tc in tcs for i from 0
          when (and (>= i (or from 0)) (< i (or to most-positive-fixnum)))
            do (incf run)
               ;; every compiled pattern dropped between cases: a case matching
               ;; its pattern against the whole code space grows each lazy DFA
               ;; state's per-character cache (a plist past ASCII) by a million
               ;; entries, and heddle's global cache kept them — 165 unicode-90
               ;; cases exhausted a 3 GB heap (2026-10-22)
               (text::install-heddle-unicode t)
               ;; and a full collection: without it the slices' heaps grew case
               ;; by case to exhaustion; with it one sits at ~129 MB
               (sb-ext:gc :full t)
               (unless (eq (ignore-errors (test::run-single-test-case ts-root tc (make-pathname :defaults ts-path :name nil :type nil))) :pass)
                 (push (test::attr tc "name") failing)))
    (values (nreverse failing) run)))

(defun check-corpus (&key (booked +corpus-booked+))
  "Each booked set run at its version. Returns (values DIFFERENCES
   UNJUDGED): a set whose failures differ from its booking, and a set with
   no booking yet (its failures, for the booking)."
  (let ((differences '()) (unjudged '()))
    (loop for (corpus set booking) in booked
          for expected = (if (and (consp booking) (eq (first booking) :file))
                             (with-open-file (in (asdf:system-relative-pathname
                                                  "cl-xml-vocabularies" (second booking)))
                               (let ((*read-eval* nil)) (read in)))
                             booking)
          for failing = (case corpus
                          (:xslt30 (xslt-failures set))
                          (:xslt30-intended (xslt-failures set :intended t))
                          (t (qt-failures corpus set)))
          do (cond ((eq expected :unbooked) (push (list corpus set :failing failing) unjudged))
                   ((not (equal (sort (copy-list failing) #'string<) (sort (copy-list expected) #'string<)))
                    (push (list corpus set :expected expected :failing failing) differences))))
    (values (nreverse differences) (nreverse unjudged))))

;;; ── the entry point ─────────────────────────────────────────────────────

(defun run (&key (parts '(:ucd :regex :normalization :corpus))
                 (versions text:+installable-unicode-versions+) (verbose t))
  "The occasional tier. Returns (values PASS FAIL): one check per part per
   version (one per corpus set), red when anything differs from the files
   or the booking."
  (let ((pass 0) (fail 0))
    (flet ((verdict (label bad &optional (allowed 0) extra)
             (if (= (length bad) allowed) (incf pass) (incf fail))
             (when verbose
               (format t "~&  ~:[x~;+~]  ~a: ~d~@[ (~a)~]~%" (= (length bad) allowed) label (length bad) extra)
               (loop for b in bad repeat 5 do (format t "       ~s~%" b)))))
      (dolist (part parts)
        (let ((t0 (get-internal-real-time)))
          (case part
            (:ucd (dolist (v versions) (verdict (format nil "ucd ~a" v) (check-ucd v))))
            (:regex (dolist (v versions)
                      (multiple-value-bind (bad probes) (check-regex v)
                        (verdict (format nil "regex ~a" v) bad 0 (format nil "~d probes" probes)))))
            (:normalization
             (dolist (v versions)
               (multiple-value-bind (bad n) (check-normalization v)
                 (verdict (format nil "normalization ~a" v) bad
                          (or (second (assoc v +normalization-booked+ :test #'string=)) 0)
                          (format nil "~d lines" n)))))
            (:corpus (multiple-value-bind (differences unjudged) (check-corpus)
                       (verdict "corpus, every booked set at its version" differences)
                       ;; never green: a set with no booking is not a pass
                       (dolist (u unjudged)
                         (incf fail)
                         (format t "~&  ?  UNJUDGED ~a ~a: ~d failing, no booking yet~%       ~s~%"
                                 (first u) (second u) (length (getf (cddr u) :failing)) (getf (cddr u) :failing))))))
          (when verbose
            (format t "~&  ~a: ~,1f s~%" part (/ (- (get-internal-real-time) t0) internal-time-units-per-second))))))
    (when verbose (format t "~&unicode-tier2: ~d passed, ~d failed~%" pass fail))
    (values pass fail)))
