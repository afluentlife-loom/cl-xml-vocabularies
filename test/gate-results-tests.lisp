;;;; test/gate-results-tests.lisp — tools/gate-results.lisp, the gate's
;;;; results as an XML event stream (narrative gate-results-stream-2026-10).
;;;;
;;;;   (gate-results-tests:run)  =>  (:pass N :fail M :failures (...))
;;;;
;;;; Each claim the stream makes is a cell, and the grammar's own cell has a
;;;; KNOWN-BAD twin first: a validator that accepts everything would pass
;;;; every other cell here.
;;;;
;;;; The suite binds its OWN *RESULTS*, so a gate run with :RESULTS-FILE —
;;;; whose stream is open while this suite runs — is never written into.

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:gate-results-tests
  (:use #:cl)
  (:local-nicknames (#:gr #:gate-results)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:run))

(in-package #:gate-results-tests)

(defun here (rel) (asdf:system-relative-pathname :cl-xml-vocabularies rel))

(defun grammar ()
  (rng::compile-compact (uiop:read-file-string (here "tools/gate-results/gate-results.rnc"))))

(defun scratch (name)
  (merge-pathnames (format nil "gate-results-tests/~a" name) (uiop:temporary-directory)))

(defun root-of (text) (dom:document-element (dom:parse-xml text)))

(defun write-sample (file &key (between (constantly nil)))
  "A small gate on FILE: two live suites (one with a passing and a failing
   check, the second raising), one summary-only suite, the run's peak,
   totals. BETWEEN is
   called after the first suite closes, with the stream still open.
   Returns the stream (closed)."
  (let ((gr:*results* (gr:open-results file)))
    (gr:start-gate :commit "0123abcd" :host "cells" :lisp "SBCL")
    (gr:start-suite "alpha" :live t)
    (gr:check "passes" t)
    (gr:check (format nil "fails~cwith a NUL" (code-char 0)) nil
              :expected '(:a 1) :actual "x<y&z")
    (gr:end-suite 1 1 :seconds 0.5)
    (funcall between gr:*results*)
    (gr:start-suite "beta" :live t)
    (gr:end-suite 0 1 :error "runner errored")
    (gr:check "outside any suite" t)          ; dropped: no owner
    (gr:start-suite "gamma")
    (gr:end-suite 5 0 :skip 2)
    (gr:peak 2373 3072 77 :samples 5 :interval 0.25)
    (gr:total 6 2 2)
    (gr:close-results)
    gr:*results*))

(defun cells ()
  (let ((start (grammar))
        (out '()))
    (flet ((cell (name ok) (push (list name (and ok t)) out)))
      ;; KNOWN-BAD first: a suite without its <result>, and a check whose
      ;; failure carries no <expected>, must not validate.
      (cell "known-bad: a suite with no <result> is invalid"
            (not (rng:validate start (root-of "<gate xmlns='urn:cl-xml-vocabularies:gate-results' started='2026-10-07T00:00:00Z'><suite name='a' started='2026-10-07T00:00:00Z'/></gate>"))))
      (cell "known-bad: a failing check with no <expected> is invalid"
            (not (rng:validate start (root-of "<gate xmlns='urn:cl-xml-vocabularies:gate-results' started='2026-10-07T00:00:00Z'><suite name='a' started='2026-10-07T00:00:00Z'><check name='c' outcome='fail'/><result pass='0' fail='1'/></suite></gate>"))))
      (let* ((file (scratch "sample.xml"))
             (mid nil) (mid-suites nil)
             (r (write-sample file
                              :between (lambda (r)
                                         (setf mid (uiop:read-file-string file))
                                         (gr:call-with-results-tree
                                          (lambda (doc)
                                            (setf mid-suites
                                                  (count "suite" (dom:child-nodes (dom:document-element doc))
                                                         :key #'dom:local-name :test #'equal)))
                                          r))))
             (text (uiop:read-file-string file))
             (parsed (ignore-errors (root-of text))))
        (cell "the file parses (a NUL in a check name is replaced, not written)"
              (and parsed (not (find (code-char 0) text))))
        (cell "the file validates against gate-results.rnc"
              (and parsed (rng:validate start parsed)))
        (cell "the growing tree validates against gate-results.rnc"
              (gr:call-with-results-tree
               (lambda (doc) (rng:validate start (dom:document-element doc))) r))
        (cell "the tree and the file hold the same nodes"
              (and parsed
                   (equal (dom:node-census parsed)
                          (gr:call-with-results-tree
                           (lambda (doc) (dom:node-census (dom:document-element doc))) r))))
        (cell "LIVE: a suite that closed is on disk while the gate is open"
              (and mid (search "</suite>" mid) (not (search "</gate>" mid))))
        (cell "LIVE: the growing tree holds the closed suite mid-run"
              (eql mid-suites 1))
        (cell "a check outside any suite is dropped"
              (not (search "outside any suite" text)))
        (cell "a summary-only suite is marked live=\"false\", a live one is not"
              (let ((g (search "name=\"gamma\"" text)))
                (and g (search "live=\"false\"" text :start2 g)
                     (not (search "live=" text :end2 g)))))
        (cell "an errored runner's message is on its <result>"
              (search "error=\"runner errored\"" text))
        ;; The run's peak (afl-fd FD2, 2026-10-16): between the last suite
        ;; and <total>, its figures as written.
        (cell "<peak> carries its figures, after the suites and before <total>"
              (let ((p (search "<peak " text)))
                (and p
                     (search "dynamic-mb=\"2373\" heap-mb=\"3072\" percent=\"77\" samples=\"5\" interval=\"0.25\"" text)
                     (< (search "</suite>" text :from-end t) p (search "<total " text))))))
      ;; KNOWN-BAD for <peak>: the grammar must refuse one after <total>,
      ;; and one without the heap it is a share of.
      (cell "known-bad: a <peak> after <total> is invalid"
            (not (rng:validate start (root-of "<gate xmlns='urn:cl-xml-vocabularies:gate-results' started='2026-10-07T00:00:00Z'><total pass='0' fail='0' skip='0' status='GREEN'/><peak dynamic-mb='1' heap-mb='2' percent='50'/></gate>"))))
      (cell "known-bad: a <peak> without heap-mb is invalid"
            (not (rng:validate start (root-of "<gate xmlns='urn:cl-xml-vocabularies:gate-results' started='2026-10-07T00:00:00Z'><peak dynamic-mb='1' percent='50'/><total pass='0' fail='0' skip='0' status='GREEN'/></gate>"))))
      (cell "a <peak> with warning=\"true\" before <total> is valid"
            (rng:validate start (root-of "<gate xmlns='urn:cl-xml-vocabularies:gate-results' started='2026-10-07T00:00:00Z'><peak dynamic-mb='2900' heap-mb='3072' percent='94' warning='true'/><total pass='0' fail='0' skip='0' status='GREEN'/></gate>")))
      ;; An OPEN element reads whole: the running suite's string value
      ;; holds its checks' text while it is still open. Asked of the
      ;; <suite>, not the document — the document record's run was always
      ;; answered; an open element's was [i, i+1) until 2026-10-07.
      (let* ((file (scratch "open.xml"))
             (gr:*results* (gr:open-results file)))
        (gr:start-gate :commit "y")
        (gr:start-suite "running" :live t)
        (gr:check "inside" nil :expected "EXPECTED-TEXT" :actual "ACTUAL-TEXT")
        (cell "LIVE: an open suite's string value holds its checks"
              (gr:call-with-results-tree
               (lambda (doc)
                 (let ((suite (find "suite" (dom:child-nodes (dom:document-element doc))
                                    :key #'dom:local-name :test #'equal :from-end t)))
                   (and suite (search "EXPECTED-TEXT" (dom:string-value suite)))))))
        (gr:end-suite 0 1)
        (gr:total 0 1 0)
        (gr:close-results))
      ;; A sink that fails disables the stream: no condition escapes to the
      ;; gate, and nothing after it is written.
      (let* ((file (scratch "broken.xml"))
             (gr:*results* (gr:open-results file))
             (escaped nil))
        (handler-case
            (progn
              (gr:start-gate :commit "x")
              (close (gr::r-stream gr:*results*))   ; the disk goes away
              (gr:start-suite "after-the-break" :live t)
              (gr:end-suite 1 0))
          (error () (setf escaped t)))
        (cell "a failing sink raises nothing into the gate" (not escaped))
        (cell "a failing sink disables the stream and says why"
              (and (not (gr:results-enabled-p)) (gr:results-disabled-reason)))))
    (nreverse out)))

(defun %verify (name)
  "RUN-ALL's symbol NAME, loading tools/verify-everything.lisp when this
   suite runs outside the gate (inside it, the file is already loaded)."
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (load (here "tools/verify-everything.lisp")))
  (find-symbol name "CL-XML-VOCABULARIES/VERIFY"))

(defun %ledger-peak-sed ()
  "The sed program tools/play-worktree.sh reads the PEAK line with, taken
   from the script itself — so a change to either side is a red cell here."
  (let* ((text (uiop:read-file-string (here "tools/play-worktree.sh")))
         (key "peak_dynamic_mb=$(sed -n '")
         (at (search key text))
         (start (and at (+ at (length key))))
         (end (and start (position #\' text :start start))))
    (and end (subseq text start end))))

(defvar *ballast* nil
  "What the sampler cell allocates for the sampler to see. A special, not a
   local: SBCL flushes an unused MAKE-ARRAY whose length it can fold, and
   then there is nothing to see (measured 2026-10-16: +0.1 MB).")

(defun peak-cells ()
  "The gate's own peak (afl-fd FD2, 2026-10-16): REPORT-PEAK's line, its
   warning threshold, the warning shown for a heap figure too small for the
   peak, the sampler's life, and the ledger's reader against the line."
  (let ((out '())
        (mb (* 1024 1024))
        (report (%verify "REPORT-PEAK"))
        (thread-of (%verify "PEAK-SAMPLER-THREAD"))
        (threshold (symbol-value (%verify "+PEAK-WARNING-PERCENT+"))))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (printed (peak heap)
             (let ((values nil))
               (list (with-output-to-string (s)
                       (setf values (multiple-value-list (funcall report peak heap :stream s))))
                     values))))
      (destructuring-bind (text (percent warned)) (printed (* 2373 mb) (* 3072 mb))
        (cell "PEAK line: `  PEAK: dynamic 2373 MB of 3072 MB (77%)', nothing else at 77%"
              (and (string= text (format nil "  PEAK: dynamic 2373 MB of 3072 MB (77%)~%"))
                   (eql percent 77) (not warned))))
      (cell "the warning threshold is 85%" (eql threshold 85))
      (destructuring-bind (text (percent warned)) (printed 85 100)
        (cell "at exactly the threshold (85%) the WARNING line is shown"
              (and (eql percent 85) warned
                   (search "  WARNING: peak dynamic usage 85% of the heap is at or above 85%" text))))
      (destructuring-bind (text (percent warned)) (printed 84 100)
        (cell "one point under it (84%) there is no WARNING line"
              (and (eql percent 84) (not warned) (not (search "WARNING" text)))))
      ;; The falsification the item asks for: the real peak against a tiny
      ;; fake heap figure must warn.
      (destructuring-bind (text (percent warned)) (printed (* 2373 mb) (* 64 mb))
        (cell "a tiny fake heap (64 MB) under a 2373 MB peak shows the WARNING"
              (and warned (> percent 100) (search "WARNING: peak dynamic usage" text))))
      ;; ABOUT THE SCRIPT: the sed program is play-worktree.sh's own, so sed
      ;; runs it; a POSIX host's cell, no cell elsewhere
      ;; (data/harness-platform.sexp :POSIX-ONLY, internal record of 2026-12-15)
      (let ((sed (and (harness-os:posix-host-p) (%ledger-peak-sed))))
        (funcall (if (harness-os:posix-host-p) #'cell (constantly nil))
              "tools/play-worktree.sh's ledger sed reads 2373 off the PEAK line"
              (and sed
                   (string= (string-trim '(#\Newline)
                                         (uiop:run-program
                                          (list "sed" "-n" sed)
                                          :input (make-string-input-stream
                                                  (format nil "  TOTAL: pass 1, fail 0~%~a  STATUS: GREEN~%"
                                                          (first (printed (* 2373 mb) (* 3072 mb)))))
                                          :output :string))
                            "2373"))))
      ;; *PEAK-SAMPLER* rebound: inside the gate it holds RUN-ALL's own
      ;; sampler, which START-PEAK-SAMPLER would otherwise reap — and the
      ;; gate's PEAK line with it.
      (let ((held (%verify "*PEAK-SAMPLER*")))
        (progv (list held) (list nil)
          ;; A full GC first: a collection between BEFORE and the samples
          ;; would drop the earlier cells' garbage and hide the ballast.
          (sb-ext:gc :full t)
          (let* ((start (%verify "START-PEAK-SAMPLER"))
                 (stop (%verify "STOP-PEAK-SAMPLER"))
                 (sampler (funcall start :interval 0.01))
                 (before (sb-kernel:dynamic-usage)))
            (setf *ballast* (make-array (* 16 mb) :element-type '(unsigned-byte 8)))
            (sleep 0.1)
            (multiple-value-bind (peak samples) (funcall stop sampler)
              (cell "the sampler saw the 16 MB it was given, sampled more than once, and is gone"
                    (and (>= peak (+ before (* 15 mb))) (> samples 2)
                         (null (symbol-value held))
                         (not (sb-thread:thread-alive-p (funcall thread-of sampler))))))
            (cell "a second start reaps a sampler left running"
                  (let* ((left (funcall start)) (next (funcall start)))
                    (prog1 (and (not (eq left next))
                                (not (sb-thread:thread-alive-p (funcall thread-of left))))
                      (funcall stop next))))
            (setf *ballast* nil)))))
    (nreverse out)))

(defvar *planted-retained* nil
  "What the retained cells' planted suite leaves behind, a special so the
   full GC after it cannot collect it.")

(defvar *planted-cache* (make-hash-table :test 'equal)
  "A planted suite-scoped cache: the retained cells name it in their own
   +SUITE-SCOPED-CACHES+.")

(defun retained-cells ()
  "The gate's suite boundary (internal record of 2026-11-06, 2026-11-06): after an outermost
   suite RUN-SUITE-FN empties the suite-scoped caches and prints what the
   suite left behind after a full GC. A planted suite leaves 32 MB in a
   global and the RETAINED line grows by it; one that leaves only garbage
   does not; a planted cache the boundary names is emptied and its 32 MB
   gone, and the same cache NOT named keeps them (the known-bad twin); a
   suite inside a suite has no boundary. Each planted run rebinds the
   gate's own state (depth, readings, caches, sampler, results stream,
   shard), so inside the gate it touches none of it."
  (let* ((out '())
         (mb (* 1024 1024))
         (run (%verify "RUN-SUITE-FN"))
         (readings (%verify "*SUITE-RETAINED*"))
         (caches (%verify "+SUITE-SCOPED-CACHES+"))
         (report (%verify "REPORT-RETAINED-GROWTH"))
         (state (list (%verify "*RESULTS-SUITE-DEPTH*") readings caches
                      (%verify "*PEAK-SAMPLER*") (%verify "*SUITE-TIMES*")
                      (%verify "*SHARD-LABELS*") 'gr:*results*))
         (planted '(("GATE-RESULTS-TESTS" "*PLANTED-CACHE*" "the retained cells' planted cache"))))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (planted-run (label thunk &key (scoped planted) (depth 0))
             ;; (values PRINTED GROWTH-BYTES-OR-NIL)
             (progv state (list depth
                                (list (list nil (progn (sb-ext:gc :full t) (sb-kernel:dynamic-usage)) 0 nil))
                                scoped nil nil nil nil)
               (let ((text (with-output-to-string (*standard-output*) (funcall run label thunk)))
                     (last (first (symbol-value readings))))
                 (values text (and (first last) (third last)))))))
      (multiple-value-bind (text growth)
          (planted-run "plan-0101-leaves"
                       (lambda ()
                         (setf *planted-retained* (make-array (* 32 mb) :element-type '(unsigned-byte 8)))
                         (values 1 0)))
        (setf *planted-retained* nil)
        (cell "a suite leaving 32 MB in a global: `  RETAINED: plan-0101-leaves N MB after a full GC (+32 MB since the last suite)'"
              (and growth (>= growth (* 30 mb))
                   (search "  RETAINED: plan-0101-leaves " text)
                   (search " MB after a full GC (+3" text))))
      (multiple-value-bind (text growth)
          (planted-run "plan-0101-garbage"
                       (lambda ()
                         (setf *planted-retained* (make-array (* 32 mb) :element-type '(unsigned-byte 8)))
                         (setf *planted-retained* nil)
                         (values 1 0)))
        (cell "a suite leaving only 32 MB of garbage grows the RETAINED figure by under 4 MB"
              (and growth (< (abs growth) (* 4 mb)) (search "RETAINED: plan-0101-garbage" text))))
      (multiple-value-bind (text growth)
          (planted-run "plan-0101-cached"
                       (lambda ()
                         (setf (gethash "doc" *planted-cache*)
                               (make-array (* 32 mb) :element-type '(unsigned-byte 8)))
                         (values 1 0)))
        (declare (ignore text))
        (cell "a cache +SUITE-SCOPED-CACHES+ names is emptied at the boundary, its 32 MB not retained"
              (and growth (zerop (hash-table-count *planted-cache*)) (< growth (* 4 mb)))))
      (multiple-value-bind (text growth)
          (planted-run "plan-0101-not-scoped"
                       (lambda ()
                         (setf (gethash "doc" *planted-cache*)
                               (make-array (* 32 mb) :element-type '(unsigned-byte 8)))
                         (values 1 0))
                       :scoped nil)
        (declare (ignore text))
        (cell "known-bad twin: the same cache NOT named keeps its entry and its 32 MB"
              (and growth (= 1 (hash-table-count *planted-cache*)) (>= growth (* 30 mb))))
        (clrhash *planted-cache*))
      (multiple-value-bind (text growth)
          (planted-run "plan-0101-nested" (lambda () (values 1 0)) :depth 1)
        (cell "a suite run inside a suite has no boundary: no RETAINED line"
              (and (null growth) (not (search "RETAINED" text)))))
      ;; internal record of 2026-11-06 measured the first three; i419 (2026-12-06) measured
      ;; spec-links' three after the decisions-register suite (165 MB).
      (cell "the gate's scoped caches are the six measured (internal record of 2026-11-06's three, spec-links' three)"
            (equal (mapcar (lambda (e) (list (first e) (second e))) (symbol-value caches))
                   '(("SPEC-QUERIES" "*DOCUMENTS*")
                     ("CL-XML-VOCABULARIES/SPEC-PROSE" "*STRIPPED-CACHE*")
                     ("CODE-DOCUMENT" "*DOCUMENTS*")
                     ("SPEC-LINKS" "*DOCUMENTS*")
                     ("SPEC-LINKS" "*TEXTS*")
                     ("SPEC-LINKS" "*IDS*"))))
      (let ((text (with-output-to-string (s)
                    (funcall report :stream s :peak-suite "c"
                                    :readings (list (list "c" (* 300 mb) (* 100 mb) nil)
                                                    (list "b" (* 200 mb) (* 150 mb) nil)
                                                    (list "a" (* 50 mb) (* 50 mb) nil)
                                                    (list nil 0 0 nil))))))
        (cell "the summary names the retained figure at the peak suite's start, the largest growth first"
              (and (search "---- retained growth (200 MB retained at c's start) ----" text)
                   (let ((b (search " b " text)) (c (search " c " text)) (a (search " a " text)))
                     (and b c a (< b c a)))
                   (search "+150 MB" text)))))
    (nreverse out)))

(defun count-matches (needle haystack)
  (loop for at = (search needle haystack) then (search needle haystack :start2 (1+ at))
        while at count t))

(defparameter +exit-abort+ "(sb-ext:exit :code 1 :abort t)"
  "A child's death with no unwinding: the falsification of a runtime crash.")

(defparameter +lose+
  "(sb-alien:alien-funcall (sb-alien:extern-alien \"lose\" (function sb-alien:void sb-alien:c-string)) \"injected fatal for the gate\")"
  "A REAL runtime death: SBCL's lose(), whose banner, message and frames are
   what gate m10i's `misuse of mprotect()' printed.")

(defun %frame-zero-printed-p (output)
  "True when OUTPUT carries lose()'s frame 0 as the runner relays it: a line
   `0:' followed by that frame's program counter (` pc=0x'). The frame's
   other columns are the RUNTIME'S, per platform — measured 2026-10-23,
   SBCL 2.6.9: Linux x86-64 prints `0: fp=0x… pc=0x…', macOS arm64 prints
   `0:     0x… pc=0x… {…} NAME' (no `fp=') — so the cell asserts the frame
   number and the pc, which both print, and a gate on either host proves
   the same thing: the frames after the fatal line reached the report."
  (some (lambda (line)
          (let ((s (string-left-trim " " line)))
            (and (eql 0 (search "0:" s))
                 (search " pc=0x" s))))
        (uiop:split-string output :separator (string #\Newline))))

(defun %crashed (preludes &key (entry "RUN") args)
  "RUN-SUITE-IN-CHILD-RETRYING over test/child-death-fixture.lisp, PRELUDES
   per attempt, ENTRY (ARGS…) its entry, inside a scratch results stream's
   open suite: (:VALUES … :OUTPUT … :XML … :ROOT … :LOGS (files left))."
  (let* ((dir (scratch "crash/"))
         (file (scratch "crash.xml"))
         (output nil) (values nil))
    (ensure-directories-exist dir)
    (mapc #'delete-file (directory (merge-pathnames "*.log" dir)))
    (let ((gr:*results* (gr:open-results file)))
      (gr:start-gate :commit "c")
      (gr:start-suite "fixture" :live t)
      (setf output (with-output-to-string (*standard-output*)
                     (setf values (multiple-value-list
                                   (funcall (%verify "RUN-SUITE-IN-CHILD-RETRYING")
                                            "fixture" "test/child-death-fixture.lisp"
                                            "CHILD-DEATH-FIXTURE" '()
                                            :entry entry :args args
                                            :preludes preludes :log-directory dir)))))
      (gr:end-suite (or (first values) 0) (or (second values) 0))
      (gr:total 0 0 0)
      (gr:close-results))
    (let ((xml (uiop:read-file-string file)))
      (list :values values :output output :xml xml :root (ignore-errors (root-of xml))
            :logs (mapcar #'file-namestring (directory (merge-pathnames "*.log" dir)))))))

(defun crash-cells ()
  "A suite's child that dies is retried once, reported verbatim, kept as a
   log, and recorded as <runtime-crash> (the x86-64 Linux machine day9 item 00): each cell is one
   of the item's falsifications, run against a real child SBCL."
  (let ((out '())
        (start (grammar)))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (crashes (r) (count-matches "<runtime-crash " (getf r :xml))))
      (cell "known-bad: a <runtime-crash> without its attempt is invalid"
            (not (rng:validate start (root-of "<gate xmlns='urn:cl-xml-vocabularies:gate-results' started='2026-10-07T00:00:00Z'><suite name='a' started='2026-10-07T00:00:00Z'><runtime-crash>x</runtime-crash><result pass='0' fail='1'/></suite></gate>"))))
      (let ((r (%crashed '())))
        (cell "a child that passes: its values read back whole (a 200-character row, NIL as NIL), no crash recorded, no log kept"
              (and (equal (subseq (getf r :values) 0 2) '(3 0))
                   (equal (third (getf r :values))
                          (list (list (make-string 200 :initial-element #\x) 50 :stream 1 2 nil)))
                   (zerop (crashes r)) (null (getf r :logs))
                   (search "child-death-fixture ran" (getf r :output)))))
      (let ((r (%crashed (list +exit-abort+))))
        (cell "a death then a pass: GREEN, RUNTIME-CRASH-RETRIED printed, one <runtime-crash retried>, attempt 1's log kept"
              (and (equal (subseq (getf r :values) 0 2) '(3 0))
                   (search "RUNTIME-CRASH-RETRIED" (getf r :output))
                   (search "the child SBCL exited 1" (getf r :output))
                   (= 1 (crashes r)) (search "retried=\"true\"" (getf r :xml))
                   (= 1 (length (getf r :logs)))
                   (search "-attempt1.log" (first (getf r :logs)))
                   (getf r :root) (rng:validate start (getf r :root)))))
      (let ((r (%crashed (list +exit-abort+ +exit-abort+))))
        (cell "two deaths: RED (0 1) with the reason, two <runtime-crash> not retried, both logs kept"
              (and (equal (getf r :values) '(0 1))
                   (search "RED — the child died on both attempts" (getf r :output))
                   (= 2 (crashes r)) (not (search "retried=" (getf r :xml)))
                   (= 2 (length (getf r :logs)))
                   (getf r :root) (rng:validate start (getf r :root)))))
      (let ((r (%crashed (list "(sb-ext:exit :code 0)" "(sb-ext:exit :code 0)"))))
        (cell "a child that prints no result form: RED, and the reason says so"
              (and (equal (getf r :values) '(0 1))
                   (search "exited 0 without printing a CHILD-RESULT form" (getf r :output)))))
      ;; internal record of 2026-12-07 (decision of 2026-12-07): an entry that answers ONE plist, as
      ;; code-dom-transform's RUN does, reads as counts, not as a death
      (let ((r (%crashed '() :entry "RUN-PLIST")))
        (cell "a child that answers a plist (:pass 3 :fail 0): counts (3 0 NIL), no crash recorded, no log kept"
              (and (equal (getf r :values) '(3 0 nil))
                   (zerop (crashes r)) (null (getf r :logs))
                   (not (search "RUNTIME CRASH" (getf r :output)))
                   (search "a plist answer" (getf r :output)))))
      (let ((r (%crashed '() :entry "RUN-PLIST" :args '(:fail 2))))
        (cell "a child that answers a plist with 2 failures: counts (3 2 NIL), each failure printed as the gate image prints it, no crash"
              (and (equal (getf r :values) '(3 2 nil))
                   (zerop (crashes r))
                   (search "[fixture FAIL] planted 1 :DETAIL" (getf r :output))
                   (search "[fixture FAIL] planted 2 :DETAIL" (getf r :output)))))
      (let ((r (%crashed (list +lose+))))
        (cell "a real lose(): the fatal line and its message, frames, then the retry passes"
              (and (equal (subseq (getf r :values) 0 2) '(3 0))
                   (search "fatal: fatal error encountered in SBCL" (getf r :output))
                   (search "injected fatal for the gate" (getf r :output))
                   (%frame-zero-printed-p (getf r :output))
                   (search "injected fatal for the gate" (getf r :xml))))))
    (nreverse out)))

(defun %observed-case-sets (thunk &key (observe t))
  "(values SETS VALUES): THUNK's values, run with the harness's
   *CASE-OBSERVER* one that keeps each set as the gate's flush writes it
   (VERIFY::%FLUSH-PENDING-CASES) — (CORPUS SET RECORDS DIGESTS), each record
   in CASE-RECORD's long form with a CONDITION code named by CASE-RAISE-CODE,
   DIGESTS ((NAME . DIGEST) …) of the *CASE-VALUES* it reads in the set's
   extent (CASE-VALUE-DIGEST), by name — or with no observer (OBSERVE NIL).
   No results stream is written meanwhile (internal record of 2026-12-07)."
  (flet ((test-symbol (name) (find-symbol name "CL-XML-VOCABULARIES/TEST")))
    (let* ((case-values (test-symbol "*CASE-VALUES*"))
           (digest (test-symbol "CASE-VALUE-DIGEST"))
           (raise (test-symbol "CASE-RAISE-CODE"))
           (record (test-symbol "CASE-RECORD"))
           (sets '())
           (observer (lambda (corpus set records)
                       (push (list corpus set
                                   (mapcar (lambda (r)
                                             (let ((r (funcall record r)))
                                               (if (typep (third r) 'condition)
                                                   (list* (first r) (second r) (funcall raise (third r))
                                                          (nthcdr 3 r))
                                                   r)))
                                           records)
                                   (sort (mapcar (lambda (v)
                                                   (cons (first v) (funcall digest (second v) (third v))))
                                                 (symbol-value case-values))
                                         #'string< :key #'car))
                             sets)))
           (values (let ((gr:*results* nil))
                     (progv (list (test-symbol "*CASE-OBSERVER*")) (list (and observe observer))
                       (multiple-value-list (funcall thunk))))))
      (values (reverse sets) values))))

(defun %child-case-sets-run (entry &key prelude (observe t))
  "(values SETS VALUES OUTPUT): RUN-SUITE-IN-CHILD-RETRYING over
   test/child-case-sets-fixture.lisp's ENTRY in a real child SBCL with the
   test system, its sets as this image's observer saw them
   (%OBSERVED-CASE-SETS; none when OBSERVE is NIL), its values and the
   output it relayed. PRELUDE, a falsification arm, runs before ENTRY in
   both attempts (internal record of 2026-12-07)."
  (let ((dir (scratch "child-case-sets/"))
        (output ""))
    (ensure-directories-exist dir)
    (multiple-value-bind (sets values)
        (%observed-case-sets
         (lambda ()
           (let ((vs '()))
             (setf output (with-output-to-string (*standard-output*)
                            (setf vs (multiple-value-list
                                      (funcall (%verify "RUN-SUITE-IN-CHILD-RETRYING")
                                               "child-case-sets" "test/child-case-sets-fixture.lisp"
                                               "CHILD-CASE-SETS-FIXTURE" '("cl-xml-vocabularies/test")
                                               :entry entry
                                               :preludes (and prelude (list prelude prelude))
                                               :log-directory dir)))))
             (values-list vs)))
         :observe observe)
      (values sets values output))))

(defun child-case-sets-cells (&key prelude)
  "A suite run in a CHILD hands its case records to the gate's observer as it
   would in the gate's image (internal record of 2026-12-07: gate i420b's case-register lost
   scxml's set when internal record of 2026-12-07 moved it into a child). The fixture's two sets
   run here first, then through RUN-SUITE-IN-CHILD-RETRYING in a real child;
   the observer must see the same sets, the same records and the same
   digests of the failing values. PRELUDE, an arm, is run in each child
   before its entry (internal record of 2026-12-07's instruments/arms.lisp)."
  ;; the gate image has the test system; standalone, through the project's
  ;; helper (loaded by this file's SAXON-PROCESSOR-CELLS block, below)
  (unless (find-package "CL-XML-VOCABULARIES/TEST")
    (funcall (find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/test"))
  (load (here "test/child-case-sets-fixture.lisp"))
  (let ((out '())
        (expected (%observed-case-sets (find-symbol "SETS" "CHILD-CASE-SETS-FIXTURE"))))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (records (sets) (mapcar (lambda (s) (subseq s 0 3)) sets))
           (digests (sets) (mapcar #'fourth sets)))
      (multiple-value-bind (sets values output) (%child-case-sets-run "RUN" :prelude prelude)
        (cell "a child's case sets reach the parent's observer as in-image: both sets, a plain pass, a pass with its code, a :FAIL, a skip whose reason holds a line break, a condition's code named"
              (and (= 2 (length expected))
                   (equal (records sets) (records expected))))
        (cell "a child's :FAIL keeps its value: the parent's digest of `wrong' is the in-image digest"
              (and (assoc "wrong" (fourth (first expected)) :test #'equal)
                   (equal (digests sets) (digests expected))))
        (cell "a child that carries sets answers the values its entry answered, (3 2 1), its line relayed"
              (and (equal values '(3 2 1))
                   (search "child-case-sets-fixture ran" output))))
      (multiple-value-bind (sets values) (%child-case-sets-run "RUN-PLIST" :prelude prelude)
        (cell "a child whose entry answers a plist carries its sets too: counts (3 0 NIL), both sets"
              (and (equal values '(3 0 nil))
                   (equal (records sets) (records expected)))))
      (let ((base (car (last (funcall (%verify "%CHILD-COMMAND") "f.lisp" "P" '("s") :entry "E" :args '(:a 1)))))
            (asked (car (last (funcall (%verify "%CHILD-COMMAND") "f.lisp" "P" '("s") :entry "E" :args '(:a 1)
                                       :case-sets t)))))
        (cell "with no parent observer a child is not asked for its sets (its form names no collector); with one it is"
              (and (not (search "CALL-COLLECTING-CASE-SETS" base))
                   (search "CALL-COLLECTING-CASE-SETS" asked)))))
    (nreverse out)))

(defun %mb-after (needle text)
  "The integer just after NEEDLE in TEXT, or NIL."
  (let ((at (search needle text)))
    (and at (parse-integer text :start (+ at (length needle)) :junk-allowed t))))

(defun child-peak-cells ()
  "A suite run in a CHILD SBCL is reported with the child's OWN peak, not
   the parent's (decision of 2026-11-12, internal record of 2026-11-12): the child samples its heap and
   prints CHILD-PEAK, the gate prints `CHILD PEAK: LABEL N MB of M MB',
   and that suite's RETAINED line says `peak N MB in its child'. Run
   against a real child holding 256 MB (test/child-death-fixture.lisp's
   HOLD-MB) through RUN-SUITE-FN, with the gate's state rebound as the
   retained cells rebind it and a sampler of its own (no thread: the
   suite peak is what NOTE-PEAK-SUITE reads, the parent's)."
  (let* ((out '())
         (run (%verify "RUN-SUITE-FN"))
         (child (%verify "RUN-SUITE-IN-CHILD-RETRYING"))
         (sampler (funcall (%verify "%MAKE-PEAK-SAMPLER")))
         (state (list (%verify "*RESULTS-SUITE-DEPTH*") (%verify "*SUITE-RETAINED*")
                      (%verify "+SUITE-SCOPED-CACHES+") (%verify "*PEAK-SAMPLER*")
                      (%verify "*SUITE-TIMES*") (%verify "*SHARD-LABELS*") 'gr:*results*))
         (dir (scratch "child-peak/")))
    (ensure-directories-exist dir)
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (planted (label thunk)
             (progv state (list 0 (list (list nil (sb-kernel:dynamic-usage) 0 nil)) nil sampler nil nil nil)
               (with-output-to-string (*standard-output*)
                 (funcall run label thunk)))))
      (let* ((values nil)
             (text (planted "plan-0207-child"
                            (lambda ()
                              (values-list
                               (setf values (multiple-value-list
                                             (funcall child "plan-0207-child" "test/child-death-fixture.lisp"
                                                      "CHILD-DEATH-FIXTURE" '()
                                                      :args '(:hold-mb 256) :log-directory dir)))))))
             (peak (%mb-after "CHILD PEAK: plan-0207-child " text))
             (retained (%mb-after "; peak " text)))
        (cell "a child holding 256 MB: its values read back, `child-death-fixture ran holding 256 MB' relayed"
              (and (equal (subseq values 0 2) '(3 0)) (search "child-death-fixture ran holding 256 MB" text)))
        (cell "`CHILD PEAK: plan-0207-child N MB of M MB (P%)', N at least the 256 MB the child held"
              (and peak (>= peak 256) (search " MB of " text)))
        (cell "the child's own CHILD-PEAK line is read, not relayed into the log"
              (not (search (format nil "~%CHILD-PEAK ") (format nil "~%~a" text))))
        (cell "the suite's RETAINED line carries the child's figure first: `peak N MB in its child, M MB in the gate image', N the CHILD PEAK's"
              (and peak retained (= peak retained)
                   (search (format nil "; peak ~d MB in its child, " peak) text)
                   (search " MB in the gate image)" text)
                   (not (search "MB in it)" text)))))
      (let ((text (planted "plan-0207-in-process" (lambda () (values 1 0)))))
        (cell "control: the next suite, run in-process with the same sampler, is the parent's `peak N MB in it' again"
              (and (search "RETAINED: plan-0207-in-process" text)
                   (search "MB in it)" text) (not (search "in its child" text))
                   (not (search "CHILD PEAK" text)))))
      (cell "a child that printed no CHILD-PEAK line (it died first): nothing printed, nothing kept"
            (let ((s (funcall (%verify "%MAKE-PEAK-SAMPLER"))))
              (and (null (funcall (%verify "NOTE-CHILD-PEAK") "dead" '("CHILD-RESULT (0 1)")
                                  :stream (make-broadcast-stream) :sampler s))
                   (null (funcall (%verify "PEAK-SAMPLER-CHILD-PEAK") s))))))
    (nreverse out)))

(defun reload-census-cells ()
  "The reload census (decision of 2026-11-12, internal record of 2026-11-13): a system already loaded in
   the gate image and loaded again is named and makes the suite
   system-reloads red. RELOADED-SYSTEMS on built tables (a reload; a first
   load and a cleared system are not); NOTE-SYSTEM-RELOADS against a
   census in which real loaded systems carry an older time, printing and
   keeping each, and doing nothing outside RUN-ALL; SYSTEM-RELOADS-SUITE's
   verdicts; and a LIVE reload — a throwaway system loaded, then loaded
   again with :FORCE a second later — read by SYSTEM-LOAD-TIMES. The
   throwaway is loaded inside this suite and cleared after, so the gate's
   own census, which compares only systems loaded before a suite, never
   counts it."
  (let ((out '())
        (times (%verify "SYSTEM-LOAD-TIMES"))
        (reloaded (%verify "RELOADED-SYSTEMS"))
        (note (%verify "NOTE-SYSTEM-RELOADS"))
        (suite (%verify "SYSTEM-RELOADS-SUITE"))
        (census (%verify "*SYSTEM-LOAD-CENSUS*"))
        (reloads (%verify "*SYSTEM-RELOADS*")))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (table (&rest pairs)
             (let ((h (make-hash-table :test 'equal)))
               (loop for (k v) on pairs by #'cddr do (setf (gethash k h) v))
               h)))
      (cell "RELOADED-SYSTEMS: a system loaded before with a later LOAD-OP time is a reload; a first load and a cleared system are not"
            (equal '("b") (funcall reloaded (table "a" 1 "b" 2 "gone" 5) (table "a" 1 "b" 3 "c" 4))))
      (cell "RELOADED-SYSTEMS control: the same times, no reload"
            (null (funcall reloaded (table "a" 1 "b" 2) (table "a" 1 "b" 2))))
      (let* ((now (funcall times))
             (stale (let ((h (make-hash-table :test 'equal)))
                      (maphash (lambda (k v) (setf (gethash k h) v)) now)
                      (dolist (name '("heddle" "cl-xml-vocabularies"))
                        (setf (gethash name h) (- (gethash name h 1) 10)))
                      h))
             (text nil) (named nil) (kept nil))
        (progv (list census reloads) (list stale '())
          (setf text (with-output-to-string (s)
                       (setf named (funcall note "in plan-0214-cell" :stream s)))
                kept (symbol-value reloads)))
        (cell "NOTE-SYSTEM-RELOADS: every system whose census time is older is named, printed and kept"
              (and (equal named '("cl-xml-vocabularies" "heddle"))
                   (search "SYSTEM RELOADED: heddle in plan-0214-cell" text)
                   (equal (sort (mapcar #'first kept) #'string<) '("cl-xml-vocabularies" "heddle")))))
      (cell "NOTE-SYSTEM-RELOADS outside RUN-ALL (no census): nothing taken, nothing printed"
            (progv (list census reloads) (list nil '())
              (and (null (funcall note "in x" :stream (make-broadcast-stream)))
                   (null (symbol-value reloads)) (null (symbol-value census)))))
      (let* ((none (multiple-value-list (funcall suite :reloads '() :stream (make-broadcast-stream))))
             (two nil)
             (text (with-output-to-string (s)
                     (setf two (multiple-value-list
                                (funcall suite :reloads '(("b" "in s2") ("a" "before s1")) :stream s))))))
        (cell "SYSTEM-RELOADS-SUITE: none is (1 0); two reloads are (0 2), each named with where"
              (and (equal none '(1 0)) (equal two '(0 2))
                   (search "a before s1" text) (search "b in s2" text))))
      (let* ((dir (scratch "reload-census/"))
             (asd (merge-pathnames "plan-0214-reload-probe.asd" dir)))
        (ensure-directories-exist dir)
        (with-open-file (o asd :direction :output :if-exists :supersede)
          (write-string "(asdf:defsystem \"plan-0214-reload-probe\" :components ((:file \"probe\")))" o))
        (with-open-file (o (merge-pathnames "probe.lisp" dir) :direction :output :if-exists :supersede)
          (write-string "(defvar cl-user::*plan-0214-reload-probe* t)" o))
        (unwind-protect
             (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
               (asdf:load-asd asd)
               (asdf:load-system "plan-0214-reload-probe")
               (let ((before (funcall times)))
                 (sleep 1.1)
                 (asdf:load-system "plan-0214-reload-probe" :force '("plan-0214-reload-probe"))
                 (let ((after (funcall times)))
                   (cell "a LIVE reload: a system loaded, then loaded again with :FORCE, is a reload in SYSTEM-LOAD-TIMES"
                         (equal '("plan-0214-reload-probe")
                                (remove-if-not (lambda (n) (search "plan-0214" n))
                                               (funcall reloaded before after)))))))
          (asdf:clear-system "plan-0214-reload-probe"))))
    (nreverse out)))

(defparameter +child-launch-allowed+
  '(("tools/perf-ratchet.lisp" "defun %other-sbcl-cpu-percent"
     "names sbcl only to find other SBCL processes in ps's output; starts none")
    ("test/source-parse-tests.lisp" "defun call-with-planted-repository"
     "the pre-commit hook's read check (internal record of 2026-12-03): a bare SBCL, --no-userinit and no ASDF, that LOADs two source files and writes no FASL, so there is no translation to own")
    ("tools/external-programs.lisp" ";;;; tools/external-programs.lisp"
     "the census of program call sites (internal record of 2026-12-15): its header names RUN-PROGRAM and the runtime to say what it finds; it starts no SBCL")
    ("test/gate-results-tests.lisp" "defun saxon-processor-cells"
     "the timed children (internal record of 2026-12-15: they were true(1) and sleep(1)): `sbcl --version' and a bare SBCL that sleeps 0.1 s, --no-userinit, loading nothing, writing no FASL"))
  "Forms %SBCL-LAUNCH-FORMS finds that start no SBCL, or one that compiles
   nothing to a FASL: (FILE HEAD WHY).")

(defun %form-spans (text)
  "(values SPANS READ-P): (START . END) of every top-level form in TEXT,
   read with *READ-SUPPRESS* on — no package need exist, nothing is interned
   or evaluated — and whether the whole text read (NIL when a reader error
   stopped it, the forms after it unseen)."
  (with-input-from-string (s text)
    (let ((*read-suppress* t) (spans '()))
      (loop
        (let* ((start (progn (peek-char t s nil nil) (file-position s)))
               (form (handler-case (read s nil :eof) (error () :error))))
          (case form
            (:eof (return (values (nreverse spans) t)))
            (:error (return (values (nreverse spans) nil))))
          (push (cons start (file-position s)) spans))))))

(defun %sbcl-launch-forms (&optional (root (here "")))
  "(values FOUND UNREAD). FOUND, (FILE HEAD OWNER-P) for every top-level
   form of a tracked .lisp file under ROOT's tools/ and test/ that STARTS
   AN SBCL: it names RUN-PROGRAM (UIOP's or SB-EXT's) and the runtime —
   SB-EXT:*RUNTIME-PATHNAME* or the program \"sbcl\" — or it runs
   %CHILD-COMMAND's argv; HEAD its first two tokens (`defun NAME'); OWNER-P
   when the form also names the one owner of a child's FASL translation,
   CALL-WITH-CHILD-FASL-SCRATCH or its CHILD-FASL-ENVIRONMENT (decision of 2026-11-09,
   internal record of 2026-11-14). UNREAD, the files a reader error stopped before their end.
   Tracked files only (git ls-files): test/ also holds links to the W3C
   corpora."
  (let ((found '()) (unread '()))
    (dolist (rel (uiop:run-program (list "git" "-C" (namestring root) "ls-files" "--"
                                         "tools/*.lisp" "test/*.lisp")
                                   :output :lines))
      (let ((text (uiop:read-file-string (merge-pathnames rel root))))
        (multiple-value-bind (spans read-p) (%form-spans text)
          (unless read-p (push rel unread))
          (loop for (start . end) in spans
                for form = (string-downcase (subseq text start end))
                when (and (search "run-program" form)
                          (or (search "*runtime-pathname*" form) (search "\"sbcl\"" form)
                              (search "(%child-command" form)))
                  do (push (list rel
                                 (let* ((a (position-if-not (lambda (c) (member c '(#\( #\Space #\Newline #\Tab))) form))
                                        (b (and a (position-if (lambda (c) (member c '(#\Space #\Newline #\Tab))) form :start a)))
                                        (c (and b (position-if-not (lambda (c) (member c '(#\Space #\Newline #\Tab))) form :start b)))
                                        (d (and c (position-if (lambda (c) (member c '(#\Space #\Newline #\Tab #\( #\)))) form :start c))))
                                   (if d (format nil "~a ~a" (subseq form a b) (subseq form c d)) "?"))
                                 (and (or (search "call-with-child-fasl-scratch" form)
                                          (search "child-fasl-environment" form))
                                      t))
                           found)))))
    (values (nreverse found) (nreverse unread))))

(defun child-scratch-cells ()
  "Every child SBCL the gate starts compiles into a scratch FASL translation
   of its own, never into the parent's cache (decision of 2026-11-09, internal record of 2026-11-14). A
   throwaway system is loaded HERE, in the parent; a child then loads it with
   :FORCE — a child's compile of a system the parent loaded, the case that
   reloaded heddle and 18 systems mid-gate under internal record of 2026-11-13 — through
   RUN-SUITE-IN-CHILD-RETRYING (%CHILD-COMMAND's argv) and through the owner,
   CALL-WITH-CHILD-FASL-SCRATCH, itself, seeded and cold. The parent's FASL
   must keep its write date and the parent's next load of the system must not
   be a reload. And every form in tools/ and test/ that starts an SBCL names
   the owner. The throwaway is cleared after, as RELOAD-CENSUS-CELLS'."
  (let* ((out '())
         (owner (%verify "CALL-WITH-CHILD-FASL-SCRATCH"))
         (times (%verify "SYSTEM-LOAD-TIMES"))
         (reloaded (%verify "RELOADED-SYSTEMS"))
         (dir (scratch "child-scratch/"))
         (asd (merge-pathnames "plan-0225-child-probe.asd" dir))
         (name "plan-0225-child-probe"))
    (ensure-directories-exist dir)
    (with-open-file (o asd :direction :output :if-exists :supersede)
      (write-string "(asdf:defsystem \"plan-0225-child-probe\" :components ((:file \"probe\")))" o))
    (with-open-file (o (merge-pathnames "probe.lisp" dir) :direction :output :if-exists :supersede)
      (write-string "(defvar cl-user::*plan-0225-child-probe* t)" o))
    (flet ((cell (label ok) (push (list label (and ok t)) out))
           (child-form ()
             ;; the child's own FASL for the probe: where it is and whether it
             ;; was there before the child's forced compile
             ;; the .asd as a PATHNAME: a string is read by UIOP as a Unix
             ;; namestring, in which `C:/…' is not absolute (internal record of 2026-12-17, Windows)
             (format nil "(progn (asdf:load-asd (pathname ~s)) (let ((f (first (asdf:output-files 'asdf:compile-op (asdf:find-component ~s \"probe\"))))) (format t \"~~&PLAN-0225-PROBE ~~s ~~s~~%\" (namestring f) (and (probe-file f) t))) (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system ~s :force t)))"
                     (namestring asd) name name))
           (probe-line (text)
             (let ((at (search "PLAN-0225-PROBE " text)))
               (and at (ignore-errors
                        (let ((*read-eval* nil))
                          (read-from-string (format nil "(~a)" (subseq text (+ at 16) (position #\Newline text :start at))))))))))
      (unwind-protect
           (let* ((*error-output* (make-broadcast-stream))
                  (fasl (progn (let ((*standard-output* (make-broadcast-stream)))
                                 (asdf:load-asd asd)
                                 (asdf:load-system name))
                               (namestring (first (asdf:output-files 'asdf:compile-op
                                                                     (asdf:find-component name "probe"))))))
                  (date (file-write-date fasl)))
             (flet ((untouched-p ()
                      ;; the parent's FASL as it was, and its next load no reload
                      (let ((before (funcall times)))
                        (sleep 1.1)
                        (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system name))
                        (and (eql date (file-write-date fasl))
                             (not (member name (funcall reloaded before (funcall times)) :test #'string=))))))
               ;; 1. a suite child (%CHILD-COMMAND, through RUN-SUITE-IN-CHILD-RETRYING)
               (let* ((values nil)
                      (text (with-output-to-string (*standard-output*)
                              (setf values (multiple-value-list
                                            (funcall (%verify "RUN-SUITE-IN-CHILD-RETRYING")
                                                     "plan-0225-child" "test/child-death-fixture.lisp"
                                                     "CHILD-DEATH-FIXTURE" '()
                                                     :preludes (list (child-form)) :log-directory dir)))))
                      (probe (probe-line text)))
                 (cell "a suite child (RUN-SUITE-IN-CHILD-RETRYING) forcing a system the parent loaded compiles it into its own scratch, not the parent's FASL"
                       (and (equal (subseq values 0 2) '(3 0))
                            probe (not (string= (first probe) fasl))
                            (search "/child-fasl-" (first probe))))
                 (cell "after the suite child: the parent's FASL keeps its date, and the parent's next load of the system is no reload"
                       (untouched-p)))
               ;; 2. the owner itself, seeded and cold
               (flet ((owned (&rest keys)
                        (let ((output nil))
                          (apply owner
                                 (lambda (environment scratch)
                                   (declare (ignore scratch))
                                   (setf output (with-output-to-string (s)
                                                  (sb-ext:run-program sb-ext:*runtime-pathname*
                                                                      ;; ASDF loaded by the child itself, not by
                                                                      ;; the host's ~/.sbclrc: a copy without one
                                                                      ;; failed both cells (internal record of 2026-12-17, internal record of 2026-12-17 Q4)
                                                                      (list "--non-interactive" "--eval" "(require :asdf)"
                                                                            "--eval" (child-form))
                                                                      :environment environment :output s :error nil
                                                                      :search nil :wait t))))
                                 keys)
                          (probe-line output))))
                 (let ((probe (owned)))
                   (cell "the owner, seeded: the child finds the parent's FASL already in its scratch (it starts warm), at a path of its own"
                         (and probe (eq t (second probe)) (not (string= (first probe) fasl))))
                   (cell "after the seeded child: the parent's FASL keeps its date, no reload" (untouched-p)))
                 (let ((probe (owned :cold (list dir))))
                   (cell "the owner, COLD for the probe's directory: the child finds no FASL there and compiles it"
                         (and probe (null (second probe)) (not (string= (first probe) fasl))))
                   (cell "after the cold child: the parent's FASL keeps its date, no reload" (untouched-p))))))
        (asdf:clear-system name))
      ;; 3. the census of launch sites
      (multiple-value-bind (forms unread) (%sbcl-launch-forms)
        (let ((bare (remove-if (lambda (f)
                                 (or (third f)
                                     (find-if (lambda (a) (and (string= (first a) (first f))
                                                               (string= (second a) (second f))))
                                              +child-launch-allowed+)))
                               forms)))
          (cell (format nil "every form in tools/ and test/ that starts an SBCL names the owner (~d found~@[; WITHOUT it: ~{~{~a ~a~*~}~^, ~}~]~@[; unread: ~{~a~^, ~}~])"
                        (length forms) bare unread)
                (and (>= (length forms) 9) (null bare) (null unread))))))
    (nreverse out)))

(defun sigchld-cells ()
  "A child's exit is seen at once whatever a suite did to SIGCHLD (internal record of 2026-11-15).
   SaxonC's MAKE-PROCESSOR sets SIGCHLD to SIG_DFL; SBCL's PROCESS-WAIT then
   sees an exit only at its 10 s timeout, and the i121a gate crawled through
   gate-results' children for hours. SIG_DFL is set here as SaxonC sets it
   (no SaxonC needed): the known-bad — a bare launch waits ten seconds — then
   RESTORE-SIGCHLD-HANDLER, the owner (CALL-WITH-CHILD-FASL-SCRATCH) called
   with SIGCHLD clobbered, and a planted suite that clobbers it, whose
   boundary must restore it and name the suite. The planted run rebinds the
   gate's state as RETAINED-CELLS' do. SBCL's handler is back on every exit.
   The children are this runtime (`sbcl --version', and one that sleeps
   0.1 s), not true(1) and sleep(1) (internal record of 2026-12-15). POSIX only: Windows has no
   SIGCHLD, and there these forms are not read (no cells)."
  #+win32 nil
  #-win32
  (let* ((out '())
         (restore (%verify "RESTORE-SIGCHLD-HANDLER"))
         (disposition (%verify "%SIGCHLD-DISPOSITION"))
         (owner (%verify "CALL-WITH-CHILD-FASL-SCRATCH"))
         (run (%verify "RUN-SUITE-FN"))
         (state (list (%verify "*RESULTS-SUITE-DEPTH*") (%verify "*SUITE-RETAINED*")
                      (%verify "+SUITE-SCOPED-CACHES+") (%verify "*PEAK-SAMPLER*")
                      (%verify "*SUITE-TIMES*") (%verify "*SHARD-LABELS*") 'gr:*results*))
         (sbcl (progn (funcall restore) (funcall disposition)))
         (runtime (namestring sb-ext:*runtime-pathname*))
         (quick (list runtime "--version"))
         (sleeper (list runtime "--core" (namestring sb-ext:*core-pathname*) "--noinform"
                        "--non-interactive" "--no-sysinit" "--no-userinit" "--eval" "(sleep 0.1)")))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (clobber () (sb-sys:enable-interrupt sb-unix:sigchld :default))
           (launch-ms (&optional environment)
             (let ((t0 (get-internal-real-time)))
               (if environment
                   (uiop:run-program quick :ignore-error-status t :environment environment)
                   (uiop:run-program quick :ignore-error-status t))
               (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))
      ;; decision of 2026-12-01 (internal record of 2026-12-01 R1): %SIGCHLD-DISPOSITION's buffer holds
      ;; every struct sigaction it is handed — glibc's on x86-64 is 152
      ;; bytes, and a 64-byte buffer faulted every the x86-64 Linux machine image. Read from the
      ;; source, so a Mac (whose struct is 16) still sees a shrunk buffer.
      (let ((size (let* ((text (uiop:read-file-string (here "tools/verify-everything.lisp")))
                         (start (search "(defun %sigchld-disposition" text))
                         (end (and start (search "(defun " text :start2 (1+ start))))
                         (key "(array (sb-alien:unsigned 8) ")
                         (at (and start (search key text :start2 start :end2 end))))
                    (and at (parse-integer text :start (+ at (length key)) :junk-allowed t)))))
        (cell (format nil "%SIGCHLD-DISPOSITION's sigaction buffer is ~a bytes, at least glibc x86-64's 152 (decision of 2026-12-01)" size)
              (and (integerp size) (>= size 152))))
      (unwind-protect
           (progn
             (clobber)
             ;; a child still alive when PROCESS-WAIT first looks: one that
             ;; exits at once may be reaped before it (internal record of 2026-11-16 S1, the
             ;; Intel: 25 ms at SIG_DFL, and 10,030 ms in this suite)
             (let ((ms (let ((t0 (get-internal-real-time)))
                         (uiop:run-program sleeper :ignore-error-status t)
                         (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))
               (cell (format nil "known-bad: SIGCHLD at SIG_DFL, as SaxonC's processor leaves it — a child's exit is seen only at PROCESS-WAIT's 10 s timeout (a child sleeping 0.1 s: ~d ms)" ms)
                     (>= ms 9000)))
             (let* ((replaced (funcall restore)) (ms (launch-ms)))
               (cell (format nil "RESTORE-SIGCHLD-HANDLER: it says what it replaced (#x~x), SBCL's handler is back, `sbcl --version' ~d ms, under 2 s" replaced ms)
                     (and (eql replaced 0) (eql (funcall disposition) sbcl) (< ms 2000))))
             (clobber)
             (let ((ms nil))
               (funcall owner (lambda (environment scratch)
                                (declare (ignore scratch))
                                (setf ms (launch-ms environment))))
               (cell (format nil "the owner called with SIGCHLD at SIG_DFL: SBCL's handler back before its child, `sbcl --version' ~d ms, under 2 s" ms)
                     (and ms (< ms 2000) (eql (funcall disposition) sbcl))))
             (let ((text (progv state (list 0 (list (list nil (sb-kernel:dynamic-usage) 0 nil)) nil nil nil nil nil)
                           (with-output-to-string (*standard-output*)
                             (funcall run "plan-0248-saxon" (lambda () (clobber) (values 1 0)))))))
               (cell "a suite that leaves SIGCHLD at SIG_DFL: its boundary restores SBCL's handler and names it, `SIGCHLD: plan-0248-saxon left SIGCHLD's handler at #x0'"
                     (and (search "SIGCHLD: plan-0248-saxon left SIGCHLD's handler at #x0" text)
                          (eql (funcall disposition) sbcl)))))
        (funcall restore)))
    (nreverse out)))

(defun seed-launch-cells ()
  "A child's scratch is seeded with at most ONE launch, not one per loaded
   system's root (decision of 2026-11-15, internal record of 2026-11-16; at the base, 47 `cp' launches for
   48 roots in an image holding the umbrella and its test system) — and since
   internal record of 2026-12-15 with none: what no clone seeds is copied in Lisp. Every
   process started is counted through SB-EXT:RUN-PROGRAM, which uiop's
   run-program reaches, around one CHILD-FASL-SCRATCH in this image; then
   again with every clone refused (%CLONE-TREE answering NIL, as on a file
   system without clones), when all the roots are copied in Lisp, no launch —
   and that scratch must hold the same files with the same write dates."
  (let* ((out '())
         (seed (%verify "CHILD-FASL-SCRATCH"))
         (roots (length (funcall (%verify "%CHILD-FASL-ROOTS"))))
         (clone (%verify "%CLONE-TREE"))
         (launches nil))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (seeded ()
             ;; (values LAUNCHES MANIFEST): the processes one seeding started,
             ;; and every file of its scratch, relative, with its write date
             (setf launches 0)
             (let* ((scratch (funcall seed))
                    (base (namestring (truename scratch))))
               (unwind-protect
                    (values launches
                            (sort (loop for f in (directory (merge-pathnames "**/*.*" scratch) :resolve-symlinks nil)
                                        for name = (namestring f)
                                        unless (uiop:directory-pathname-p f)
                                          collect (cons (subseq name (min (length base) (length name)))
                                                        (file-write-date f)))
                                  #'string< :key #'car))
                 (setf launches nil)
                 (uiop:delete-directory-tree scratch :validate t)))))
      (sb-ext:without-package-locks
        (sb-int:encapsulate 'sb-ext:run-program 'plan-0312-count
                            (lambda (f &rest args)
                              (when launches (incf launches))
                              (apply f args))))
      (unwind-protect
           (multiple-value-bind (n manifest) (seeded)
             (cell (format nil "the owner's seeding: ~d root~:p, ~d launch~:*~[es~;~:;es~], at most one (decision of 2026-11-15)" roots n)
                   (and (>= roots 2) (<= n 1)))
             (sb-int:encapsulate clone 'plan-0312-refuse (lambda (f &rest args) (declare (ignore f args)) nil))
             (multiple-value-bind (m uncloned)
                 (unwind-protect (seeded) (sb-int:unencapsulate clone 'plan-0312-refuse))
               ;; internal record of 2026-12-15: what no clone seeds is copied in Lisp
               ;; (HARNESS-OS:COPY-TREE), not by the one cp launch it was
               (cell (format nil "every clone refused: ~d launch~:*~[es~;~:;es~] for all the roots (copied in Lisp), and the same ~d file~:p with the same write dates (~d)"
                             m (length manifest) (length uncloned))
                     (and (eql m 0) manifest (equal manifest uncloned)))))
        (sb-ext:without-package-locks
          (sb-int:unencapsulate 'sb-ext:run-program 'plan-0312-count))))
    (nreverse out)))

(defun %saxon-processor-forms (&optional (root (here "")))
  "(values FOUND UNREAD). FOUND, (FILE HEAD RESTORED-P) for every top-level
   form of a tracked .lisp file under ROOT's tools/ and test/ that calls
   SaxonC's MAKE-PROCESSOR (by FIND-SYMBOL of it in SAXON-XSLT, or by its
   qualified name); RESTORED-P when SBCL's SIGCHLD handler is installed
   right after the call, within the next 400 characters (decision of 2026-11-15,
   internal record of 2026-11-16). UNREAD as %SBCL-LAUNCH-FORMS'."
  (let ((found '()) (unread '())
        ;; spelled in pieces, so this form is not a caller of its own
        (calls (list (format nil "~s ~s" "make-processor" (format nil "saxon~a" "-xslt"))
                     (format nil "saxon-xslt~amake-processor" ":")
                     (format nil "saxon-xslt~amake-processor" "::")))
        (restore "(sb-sys:enable-interrupt sb-unix:sigchld #'sb-unix::sigchld-handler)"))
    (dolist (rel (uiop:run-program (list "git" "-C" (namestring root) "ls-files" "--"
                                         "tools/*.lisp" "test/*.lisp")
                                   :output :lines))
      (let ((text (uiop:read-file-string (merge-pathnames rel root))))
        (multiple-value-bind (spans read-p) (%form-spans text)
          (unless read-p (push rel unread))
          (loop for (start . end) in spans
                for form = (string-downcase (subseq text start end))
                for at = (loop for c in calls thereis (search c form))
                when at
                  do (push (list rel
                                 (subseq form 0 (or (position #\Newline form) (min 40 (length form))))
                                 (let ((r (search restore form :start2 at)))
                                   (and r (< (- r at) 400))))
                           found)))))
    (values (nreverse found) (nreverse unread))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun saxon-processor-cells ()
  "SBCL's SIGCHLD handler is back right after every Saxon processor is made
   (decision of 2026-11-15, internal record of 2026-11-16), not at the suite's boundary: a child started in
   the same suite is seen to exit at once. Through SAXON-AVAILABLE-P — the one
   form every gate suite that arbitrates against Saxon makes its processor
   through — inside one planted suite (RUN-SUITE-FN, the gate's state rebound
   as SIGCHLD-CELLS' planted run), with SaxonC REAL where its library loads
   and STOOD IN where not (MAKE-PROCESSOR replaced by what internal record of 2026-11-15 measured
   SaxonC's do to SIGCHLD: set it to SIG_DFL). Timed right after: `true' and
   `sleep 0.1' — a child alive when PROCESS-WAIT first looks, which `true'
   on a slow host is not (internal record of 2026-11-16 S1: 25 ms at SIG_DFL, `sleep 0.05' 10 s).
   The boundary must find nothing to restore. And every form in tools/ and
   test/ that calls MAKE-PROCESSOR restores right after it."
  (let* ((out '())
         (disposition (%verify "%SIGCHLD-DISPOSITION"))
         (restore (%verify "RESTORE-SIGCHLD-HANDLER"))
         (run (%verify "RUN-SUITE-FN"))
         (state (list (%verify "*RESULTS-SUITE-DEPTH*") (%verify "*SUITE-RETAINED*")
                      (%verify "+SUITE-SCOPED-CACHES+") (%verify "*PEAK-SAMPLER*")
                      (%verify "*SUITE-TIMES*") (%verify "*SHARD-LABELS*") 'gr:*results*))
         (sbcl (progn (funcall restore) (funcall disposition))))
    (flet ((cell (name ok) (push (list name (and ok t)) out))
           (ms (argv)
             (let ((t0 (get-internal-real-time)))
               (uiop:run-program argv :ignore-error-status t)
               (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))
      (unless (find-package "SAXON-DIFFERENTIAL")
        (let ((*standard-output* (make-broadcast-stream)))
          (load (here "tools/saxon-differential.lisp"))))
      (ignore-errors (let ((*standard-output* (make-broadcast-stream)))
                       (load-without-reload:load-without-reload :saxon-xslt)))
      (let* ((saxon (find-package "SAXON-XSLT"))
             (libraries (and saxon (find-symbol "LOAD-SAXON-LIBRARIES" saxon)))
             (maker (and saxon (find-symbol "MAKE-PROCESSOR" saxon)))
             (processor (and saxon (find-symbol "*PROCESSOR*" saxon)))
             (available (find-symbol "SAXON-AVAILABLE-P" "SAXON-DIFFERENTIAL"))
             (ready (find-symbol "*SAXON-READY*" "SAXON-DIFFERENTIAL"))
             ;; the backend pinned to SaxonC for the planted suite: SAXON_BACKEND
             ;; =java would otherwise answer without a processor (internal record of 2026-11-20)
             (backend (find-symbol "*BACKEND*" "SAXON-DIFFERENTIAL"))
             (chosen (find-symbol "*SAXON-BACKEND*" "SAXON-DIFFERENTIAL")))
        (if (not (and libraries maker processor (fboundp maker)))
            (cell "a Saxon processor inside one suite: UNREACHED, no saxon-xslt system on this host (the census below still holds every caller)" t)
            (let* ((real (ignore-errors (funcall libraries) t))
                   (made nil) (after nil) (true-ms nil) (sleep-ms nil))
              (unwind-protect
                   (let ((text
                           (progv (append state (list ready processor backend chosen))
                               (list 0 (list (list nil (sb-kernel:dynamic-usage) 0 nil)) nil nil nil nil nil
                                     :unknown (symbol-value processor) :saxonc nil)
                             (unless real
                               (sb-int:encapsulate libraries 'plan-0312-stand-in
                                                   (lambda (f &rest a) (declare (ignore f a)) t))
                               (sb-int:encapsulate maker 'plan-0312-stand-in
                                                   (lambda (f &rest a) (declare (ignore f a))
                                                     ;; no SIGCHLD on Windows: not read there
                                                     #-win32 (sb-sys:enable-interrupt sb-unix:sigchld :default)
                                                     :stood-in)))
                             (with-output-to-string (*standard-output*)
                               (funcall run "plan-0312-saxon"
                                        (lambda ()
                                          (setf made (funcall available)
                                                after (funcall disposition)
                                                ;; this runtime, not true(1) and
                                                ;; sleep(1) (internal record of 2026-12-15)
                                                true-ms (ms (list (namestring sb-ext:*runtime-pathname*) "--version"))
                                                sleep-ms (ms (list (namestring sb-ext:*runtime-pathname*)
                                                                   "--core" (namestring sb-ext:*core-pathname*)
                                                                   "--noinform" "--non-interactive" "--no-sysinit"
                                                                   "--no-userinit" "--eval" "(sleep 0.1)")))
                                          (when (and real made)
                                            (ignore-errors
                                             (funcall (find-symbol "DESTROY-PROCESSOR" saxon))))
                                          (values 1 0)))))))
                     (cell (format nil "a Saxon processor made inside one suite (SaxonC ~:[STOOD IN~;REAL~]): SBCL's handler right after it, `true' ~d ms, `sleep 0.1' ~d ms, both under 2 s"
                                   real true-ms sleep-ms)
                           (and made (eql after sbcl) true-ms sleep-ms (< true-ms 2000) (< sleep-ms 2000)))
                     (cell "its boundary finds nothing to restore: no `SIGCHLD:' line"
                           (and made (not (search "SIGCHLD:" text)))))
                (unless real
                  (sb-int:unencapsulate libraries 'plan-0312-stand-in)
                  (sb-int:unencapsulate maker 'plan-0312-stand-in))
                (funcall restore)))))
      (multiple-value-bind (forms unread) (%saxon-processor-forms)
        (let ((bare (remove-if #'third forms)))
          (cell (format nil "every form in tools/ and test/ that calls MAKE-PROCESSOR restores SBCL's SIGCHLD handler right after it (~d found~@[; WITHOUT it: ~{~{~a ~a~*~}~^, ~}~]~@[; unread: ~{~a~^, ~}~])"
                        (length forms) bare unread)
                ;; three at internal record of 2026-11-16: SAXON-AVAILABLE-P and two SAXON-READY-P
                (and (>= (length forms) 3) (null bare) (null unread))))))
    (nreverse out)))

(defun unreported-cells ()
  "A LABEL ASKED FOR AND NOT REPORTED FAILS, named with what its guarded
   load swallowed (internal record of 2026-11-21, decision of 2026-11-15; internal record of 2026-11-20's R3: a shard whose
   guarded load swallowed spec-rule-conformance's error read TOTAL 0 / 0,
   GREEN). Repair A over a built roster and built results: %ASKED-LABELS (a
   shard's conditional label with its key off, and a pseudo-suite, not
   asked for; a label on no roster entry asked for; a full run asks for the
   expected entries) and REPORT-UNREPORTED (a missing label pushed as (LABEL
   0 1 NIL) under a shard, named with the swallowed error that mentions it;
   a :NOT-THIS-SHARD answer counting as reported; in a full run pushed too
   since internal record of 2026-12-04, with the EXPECTED-SUITES total) and FAIL-STALE-LOADS (a
   suite that ran although its own file's guarded load failed, failed once
   more; internal record of 2026-12-04). Repair B live: verify-everything's package shadows CL:LOAD, and its
   LOAD, under the binding RUN-ALL makes and guarded as RUN-ALL guards it —
   (handler-case (load F) (error () nil)) — keeps the error escaping a
   throwaway file with the file; one the file handles itself, and one
   outside RUN-ALL, are not kept."
  (let ((out '())
        (asked (%verify "%ASKED-LABELS"))
        (report (%verify "REPORT-UNREPORTED"))
        (swallowed (%verify "*SWALLOWED*"))
        (guarded (%verify "LOAD"))
        (roster '(("a") ("b" . :include-qt3) ("c")))
        (pseudo '("crap-load" "suite-roster")))
    (flet ((cell (name ok) (push (list name (and ok t)) out)))
      (cell "%ASKED-LABELS, a shard without :include-qt3: its conditional label and the pseudo-suite are not asked for, a label on no roster entry is"
            (equal (funcall asked '("a" "b" "crap-load" "z") roster '() pseudo) '("a" "z")))
      (cell "%ASKED-LABELS, the same shard with :include-qt3: the conditional label asked for"
            (equal (funcall asked '("a" "b" "crap-load" "z") roster '(:include-qt3 t) pseudo) '("a" "b" "z")))
      (cell "%ASKED-LABELS, a full run: the roster's expected entries"
            (equal (funcall asked '() roster '() pseudo) '("a" "c")))
      (let* ((seen '(("simple-error: internal record of 2026-11-21 cell — the load signals" "/t/tools/z-suite.lisp")
                     ("other: unrelated" "/t/tools/other.lisp")))
             (pushed nil)
             (text (with-output-to-string (s)
                     (setf pushed (funcall report '("a" "q" "z") '(("a" 1 0) ("q" :not-this-shard))
                                           :shard "p.s" :swallowed seen :stream s)))))
        (cell (format nil "REPORT-UNREPORTED, a shard: the missing label alone pushed as a failure (~s)" pushed)
              (equal pushed '(("z" 0 1 nil))))
        (cell "REPORT-UNREPORTED, a shard: its line names the label, the shard and the swallowed error that mentions it, and no other"
              (and (search "[z: asked of shard p.s, reported no result — a guarded load swallowed: simple-error: internal record of 2026-11-21 cell — the load signals (loading /t/tools/z-suite.lisp)]" text)
                   (not (search "unrelated" text))
                   (not (search "[a:" text)) (not (search "[q:" text)))))
      (let* ((pushed :unset)
             (text (with-output-to-string (s)
                     (setf pushed (funcall report '("a" "z") '(("a" 1 0))
                                           :swallowed '(("other: unrelated" "/t/tools/other.lisp")) :stream s)))))
        ;; internal record of 2026-12-04 (decision of 2026-12-04): a whole gate pushes the missing label too —
        ;; until then nothing was pushed here and the roster's one MISSING
        ;; failure stood for every missing label
        (cell (format nil "REPORT-UNREPORTED, a full run: the missing label pushed as a failure of its own (~s); named with every swallowed error when none mentions it" pushed)
              (and (equal pushed '(("z" 0 1 nil)))
                   (search "[z: asked of this run, reported no result — a guarded load swallowed: other: unrelated (loading /t/tools/other.lisp)]" text)))
        (cell "REPORT-UNREPORTED: the EXPECTED-SUITES total — asked, reported, missing"
              (search "EXPECTED-SUITES: 2 asked, 1 reported, 1 missing" text)))
      (let ((text (with-output-to-string (s)
                    (funcall report '("z") '() :swallowed '() :stream s))))
        (cell "REPORT-UNREPORTED: nothing swallowed, the label still named"
              (search "[z: asked of this run, reported no result — no error escaped a guarded load in this run]" text)))
      (let* ((stale (%verify "FAIL-STALE-LOADS"))
             (seen '(("simple-error: internal record of 2026-12-04 cell — the reload signals" "/t/tools/y.lisp")
                     ("simple-error: internal record of 2026-12-04 cell — another file" "/t/tools/other.lisp")))
             (out-results :unset)
             (text (with-output-to-string (s)
                     (setf out-results (funcall stale '(("y" 1 0) ("w" 2 0 nil) ("q" :not-this-shard))
                                                :swallowed seen :stream s)))))
        (cell (format nil "FAIL-STALE-LOADS: a suite that ran although its own file's load failed fails once more, no other (~s)" out-results)
              (equal out-results '(("y" 1 1) ("w" 2 0 nil) ("q" :not-this-shard))))
        (cell "FAIL-STALE-LOADS: its line names the suite, its file and the error"
              (search "[y: ran, but the load of its own file /t/tools/y.lisp failed — simple-error: internal record of 2026-12-04 cell — the reload signals: it ran on what that load left]" text))
        (cell "FAIL-STALE-LOADS: nothing swallowed, nothing failed"
              (equal (funcall stale '(("y" 1 0)) :swallowed '() :stream (make-broadcast-stream)) '(("y" 1 0))))
        (cell "RUN-ALL, as loaded, calls FAIL-STALE-LOADS"
              (progn (require :sb-introspect)
                     (member (fdefinition stale)
                             (funcall (find-symbol "FIND-FUNCTION-CALLEES" "SB-INTROSPECT")
                                      (fdefinition (%verify "RUN-ALL")))))))
      (cell "RUN-ALL, as loaded, calls REPORT-UNREPORTED (repair A wired, read from its compiled callees)"
            (progn (require :sb-introspect)
                   (member (fdefinition report)
                           (funcall (find-symbol "FIND-FUNCTION-CALLEES" "SB-INTROSPECT")
                                    (fdefinition (%verify "RUN-ALL"))))))
      (cell "verify-everything's package shadows CL:LOAD: every (load F) in the file is its LOAD"
            (and guarded (not (eq guarded 'cl:load)) (fboundp guarded)))
      (let* ((dir (scratch "unreported/"))
             (bad (merge-pathnames "plan-0425-throwaway.lisp" dir))
             (handled (merge-pathnames "plan-0425-handled.lisp" dir)))
        (ensure-directories-exist dir)
        (with-open-file (o bad :direction :output :if-exists :supersede)
          (write-string "(error \"internal record of 2026-11-21 throwaway: this load signals\")" o))
        (with-open-file (o handled :direction :output :if-exists :supersede)
          (write-string "(ignore-errors (error \"internal record of 2026-11-21 handled inside the load\"))" o))
        (flet ((guarded-load (file recording)
                 (progv (list swallowed) (list recording)
                   (handler-case (funcall guarded file) (error () nil))
                   (symbol-value swallowed))))
          (let ((kept (guarded-load bad '())))
            (cell (format nil "LOAD: the error escaping a guarded load is kept, with the file (~d kept)" (length kept))
                  (and (= 1 (length kept))
                       (search "internal record of 2026-11-21 throwaway: this load signals" (first (first kept)))
                       (search "plan-0425-throwaway" (second (first kept))))))
          (cell "LOAD: an error the loaded file handles itself is not kept (ASDF's and the compiler's own probing never reaches it)"
                (null (guarded-load handled '())))
          (cell "LOAD: outside RUN-ALL (*SWALLOWED* :OFF) nothing is kept"
                (eq :off (guarded-load bad :off))))))
    (nreverse out)))

(defun live-pin-cells (&key (limit 900))
  "THE LIVE PIN (internal record of 2026-11-15): this suite run as the gate runs it — RUN-ALL
   over the label gate-results with a LIVE :RESULTS-FILE, the stream
   CALL-WITH-GATE-RESULTS opens — in a child SBCL through the owner, with
   SIGCHLD set to SIG_DFL before anything loads, as SaxonC's processor
   leaves it in a gate; killed after LIMIT seconds (about three minutes
   measured; the i121a hang it stands for took hours). A label run of
   gate-results has no live stream and no Saxon before it, so it ran green
   while the i121a gate hung here; this child has both. Inside that child
   (CXV_GATE_RESULTS_LIVE_PIN set) these cells are left out, so the pin does
   not start itself again."
  (when (uiop:getenv "CXV_GATE_RESULTS_LIVE_PIN")
    (return-from live-pin-cells '()))
  (let* ((out '())
         (dir (scratch "live-pin/"))
         (log (merge-pathnames "child.log" dir))
         (results (merge-pathnames "gate-results.xml" dir))
         (forms (list "(sb-sys:enable-interrupt sb-unix:sigchld :default)"
                      ;; ASDF loaded by the child itself, not by the host's
                      ;; ~/.sbclrc (internal record of 2026-12-17, internal record of 2026-12-17 Q4); after SIGCHLD's
                      ;; disposition, which stays the first thing done
                      "(require :asdf)"
                      (format nil "(load ~s)" (namestring (here "tools/verify-everything.lisp")))
                      "(setf (fdefinition 'cl-xml-vocabularies/verify::%shard-labels) (lambda (shard) (declare (ignore shard)) (list \"gate-results\")))"
                      (format nil "(multiple-value-bind (pass fail) (cl-xml-vocabularies/verify:run-all :shard :internal record of 2026-11-15.live-pin :results-file ~s) (format t \"~~&LIVE-PIN-TOTAL ~~a ~~a~~%\" pass fail))"
                              (namestring results))))
         (killed nil) (code nil) (seconds nil))
    (ensure-directories-exist dir)
    (when (probe-file results) (delete-file results))
    (funcall (%verify "CALL-WITH-CHILD-FASL-SCRATCH")
             (lambda (environment scratch)
               (declare (ignore scratch))
               (let* ((start (get-internal-real-time))
                      (deadline (+ start (* limit internal-time-units-per-second)))
                      (process (sb-ext:run-program sb-ext:*runtime-pathname*
                                                   (cons "--non-interactive"
                                                         (loop for f in forms append (list "--eval" f)))
                                                   :output log :if-output-exists :supersede :error :output
                                                   :input nil :wait nil
                                                   :environment (cons "CXV_GATE_RESULTS_LIVE_PIN=1" environment))))
                 (loop while (and (sb-ext:process-alive-p process) (< (get-internal-real-time) deadline))
                       do (sleep 1))
                 (when (sb-ext:process-alive-p process)
                   (setf killed t)
                   (sb-ext:process-kill process 9))
                 (sb-ext:process-wait process)
                 (setf code (sb-ext:process-exit-code process)
                       seconds (round (- (get-internal-real-time) start) internal-time-units-per-second)))))
    (let* ((text (or (ignore-errors (uiop:read-file-string log)) ""))
           (at (search "LIVE-PIN-TOTAL " text))
           (total (and at (ignore-errors
                           (let ((*read-eval* nil))
                             (read-from-string (format nil "(~a)" (subseq text (+ at 15) (position #\Newline text :start at))))))))
           (xml (and (probe-file results) (uiop:read-file-string results)))
           (root (and xml (ignore-errors (root-of xml)))))
      (flet ((cell (name ok) (push (list name (and ok t)) out)))
        (cell (format nil "the child ran gate-results under a live stream, SIGCHLD at SIG_DFL, and finished by itself (~:[exit ~a in ~d s~;KILLED after ~*~d s — the i121a hang's class~])"
                      killed code seconds)
              (and (not killed) (eql code 0)))
        (cell (format nil "its gate-results green: LIVE-PIN-TOTAL ~{~a~^ ~}" total)
              (and (integerp (first total)) (>= (first total) 50) (eql (second total) 0)))
        (cell "its live stream: the gate-results suite and a GREEN <total>, valid against gate-results.rnc"
              (and xml (search "<suite name=\"gate-results\"" xml) (search "status=\"GREEN\"" xml)
                   root (rng:validate (grammar) root)))))
    (nreverse out)))

(defun run ()
  (let* ((cells (append (cells) (peak-cells) (retained-cells) (crash-cells) (child-case-sets-cells) (child-peak-cells)
                        (reload-census-cells) (child-scratch-cells)
                        (sigchld-cells) (seed-launch-cells) (saxon-processor-cells)
                        (unreported-cells) (live-pin-cells)))
         (failures (remove-if #'second cells)))
    (dolist (c cells)
      (format t "~&  ~a  ~a~%" (if (second c) "ok  " "FAIL") (first c)))
    (list :pass (- (length cells) (length failures))
          :fail (length failures)
          :failures failures)))
