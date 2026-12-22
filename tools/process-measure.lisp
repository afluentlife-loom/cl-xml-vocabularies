;;;; tools/process-measure.lisp — THE PROCESS MEASURE (internal record of 2026-12-16; internal record of 2026-12-16
;;;; R6): bookkeeping reds per landing, beside the planted-bug rate.
;;;;
;;;; internal record of 2026-12-16 sorted 65 red events of thirty landings into seven classes:
;;;;   D a derived artefact stale        R a hand-kept declaration missing a member
;;;;   C a merge conflict                P a record or commit-message rule broken
;;;;   W a rule on published prose       F a real defect      H host or environment
;;;; D, R and C are COPY classes — a fact restated somewhere out of step with
;;;; its source — and the gate's planted-bug rate (internal record of 2026-12-15) measures the
;;;; engine where this measures the process: copy reds should fall to zero.
;;;;
;;;; WHAT IS COUNTED, AND FROM WHAT. Per landing:
;;;;   - the land-time shard's first run (STATE/land-shard/land-X/run1-results.xml):
;;;;     each red suite, classed by its label (*SUITE-CLASSES*; a label that
;;;;     fails both ways — a copy or a defect — is AMBIGUOUS, never guessed);
;;;;   - every merge in EXPECTED-MAIN..X replayed with git merge-tree on its two
;;;;     parents: each conflicted file is a C, split into the registered
;;;;     generated pages (which tools/regenerate.sh now resolves) and the rest.
;;;; Not counted HERE: reds a worker's own gate or cells met and repaired
;;;; before the landing (internal record of 2026-12-16 found 9 of 65 there), and reds after
;;;; landing; this row is what reached the landing.
;;;;
;;;; THE MACHINE MEASURE (internal record of 2026-12-16 S4): MACHINE-MEASURE reads a batch's
;;;; landing event log (tools/landing-machine.lisp replays it through
;;;; data/landing-machine.scxml and hands over its events): rounds, the time
;;;; in each state, each refusal by state and red class, and the reds a
;;;; WORKER recorded as worker.red events before landing — internal record of 2026-12-16's blind
;;;; spot, now events of the same kind. RECORD-MACHINE writes it as a
;;;; `landing-machine' row of gate-measures.tsv.
;;;;
;;;;   (process-measure:record-landing :root R :x X :expect E)   ; one TSV row
;;;;
;;;; tools/land.sh calls it after a landing (never failing it); the row goes to
;;;; gate-measures.tsv beside the gate ledger, whose first rows (written once)
;;;; are the planted-bug rate as internal record of 2026-12-15 measured it. CHECK is the cells:
;;;; the classes, the results parser, internal record of 2026-12-16's published counts and
;;;; derived figures, and its window's merges replayed from git.
(defpackage #:process-measure
  (:use #:cl)
  (:export #:suite-class #:red-suites #:conflicted-merges #:tally #:record-landing #:check
           #:machine-measure #:machine-detail #:record-machine))

(in-package #:process-measure)

(defparameter *suite-classes*
  '((:d "generated-pages" "crap-cc-ratchet" "crap-cc-fixpoint" "layered-view" "specials-census"
        "dynamism-census")
    (:r "land-fix" "external-programs" "home-url" "ontology-freshness" "gate-readers")
    (:p "investigation-records" "commit-reasons" "edit-notes" "falsify" "docstring-records"
        "docstring-maps" "citation-commit" "slugs" "name-grammar")
    (:w "audience-lint" "spec-licence")
    (:h "authority-classes")
    (:ambiguous "spec-links" "dependency-pins" "release-scorecard" "citation-targets"))
  "A land-shard red's class by its suite label (internal record of 2026-12-16's classes). Any
   other label is :F, a real defect. :AMBIGUOUS labels fail both ways —
   spec-links on a row its writer was not run for (D) or a citation that does
   not exist (F); dependency-pins on the SBCL census (D, R) or a pin (F);
   citation-targets on a record not yet on the branch (P, internal record of 2026-12-16's
   land-492e1f7c) or a wrong target (F) — and are counted apart, never guessed.")

(defparameter *planted-bug-rate*
  '(:killed 180 :mutants 190 :record "plan-1119"
    :note "non-equivalent planted mutants killed by the gate; survivors closed by internal record of 2026-12-15")
  "The engine's measure, as internal record of 2026-12-15 measured it: the first rows of gate-measures.tsv.")

(defun suite-class (label)
  "LABEL's class: :D :R :P :W :H, :AMBIGUOUS, or :F."
  (or (car (find-if (lambda (row) (member label (rest row) :test #'string=)) *suite-classes*))
      :f))

(defun red-suites (text)
  "The labels of the suites a gate results stream TEXT reports with fail > 0,
   in order (the stream's <suite name=...> ... <result ... fail=\"N\"> pairs,
   as tools/land-shard.sh's FAILING reads them)."
  (let ((reds '()) (start 0))
    (loop
      (let ((s (search "<suite name=\"" text :start2 start)))
        (unless s (return))
        (let* ((n0 (+ s 13)) (n1 (position #\" text :start n0))
               (next (or (search "<suite name=\"" text :start2 n1) (length text)))
               (r (search "<result " text :start2 n1 :end2 next))
               (f (and r (search " fail=\"" text :start2 r :end2 next))))
          (when f
            (let ((v (parse-integer text :start (+ f 7) :junk-allowed t)))
              (when (and v (plusp v)) (push (subseq text n0 n1) reds))))
          (setf start next))))
    (nreverse reds)))

(defun git (root &rest args)
  "(values OUTPUT CODE) of git ARGS in ROOT."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (values out code)))

(defun lines (text)
  (remove "" (uiop:split-string text :separator '(#\Newline)) :test #'string=))

(defun conflicted-merges (root from to &key first-parent)
  "Every merge commit in FROM..TO (on TO's first parent when FIRST-PARENT)
   whose two parents conflict when replayed with git merge-tree: a list of
   (SHA FILE ...), oldest first. A merge of more than two parents is
   replayed on its first two. Replayed with the attributes of its own first
   parent (git --attr-source), as the merge met them: the working tree's
   .gitattributes would mark today's generated pages -merge, and a page both
   sides changed would then conflict where history text-merged it."
  (loop for sha in (reverse (lines (apply #'git root "rev-list" "--merges"
                                          (append (and first-parent '("--first-parent"))
                                                  (list (format nil "~a..~a" from to))))))
        for p1 = (string-trim '(#\Newline) (git root "rev-parse" (format nil "~a^1" sha)))
        for p2 = (string-trim '(#\Newline) (git root "rev-parse" (format nil "~a^2" sha)))
        for (out code) = (multiple-value-list
                          (git root (format nil "--attr-source=~a" p1)
                               "merge-tree" "--write-tree" "--name-only" "--no-messages" p1 p2))
        when (eql code 1)
          collect (cons sha (rest (lines out)))))

(defun tally (classes &key (conflicted-merges 0))
  "A plist of counts from CLASSES (one class keyword per red) and
   CONFLICTED-MERGES (each a C): :D :R :C :P :W :H :F :AMBIGUOUS, :TOTAL, and
   :COPY = D + R + C, the bookkeeping reds."
  (let ((counts (loop for k in '(:d :r :p :w :h :f :ambiguous)
                      append (list k (count k classes)))))
    (setf (getf counts :c) conflicted-merges)
    (let ((total (+ (length classes) conflicted-merges)))
      (list* :total total
             :copy (+ (getf counts :d) (getf counts :r) conflicted-merges)
             counts))))

(defun registered-pages (root)
  "The pages data/generated-pages.sexp registers under ROOT (none when it is absent)."
  (let ((p (merge-pathnames "data/generated-pages.sexp" root)))
    (when (probe-file p)
      (with-open-file (in p :external-format :utf-8)
        (let ((*read-eval* nil)) (mapcar (lambda (e) (getf e :page)) (read in)))))))

(defun record-landing (&key (root (uiop:getcwd)) x expect (shard-name nil)
                            (state-root (merge-pathnames "play/cl-xml-vocabularies/.state/" (user-homedir-pathname)))
                            (out (merge-pathnames "play/gate-measures.tsv" (user-homedir-pathname)))
                            (stream *standard-output*))
  "Append the landing of X onto EXPECT to OUT (gate-measures.tsv), one row:
   its land-time shard's first-run reds by class (STATE-ROOT/land-shard/
   SHARD-NAME/run1-results.xml, SHARD-NAME default land-<X's 8 characters>)
   and the merges in EXPECT..X that conflict. OUT, when new, first gets its
   header and the planted-bug rate's row. Prints one PROCESS-MEASURE line;
   returns the tally."
  (let* ((root (uiop:ensure-directory-pathname root))
         (state-root (uiop:ensure-directory-pathname state-root))
         (xs (subseq (string-trim '(#\Newline) (git root "rev-parse" x)) 0 8))
         (results (merge-pathnames (format nil "land-shard/~a/run1-results.xml" (or shard-name (format nil "land-~a" xs)))
                                   state-root))
         (reds (and (probe-file results) (red-suites (uiop:read-file-string results))))
         (merges (conflicted-merges root expect x))
         (files (reduce #'append merges :key #'rest))
         (pages (registered-pages root))
         (generated (count-if (lambda (f) (member f pages :test #'string=)) files))
         (tally (tally (mapcar #'suite-class reds) :conflicted-merges (length merges)))
         (date (multiple-value-bind (s mi h d mo y) (get-decoded-time)
                 (declare (ignore s mi h))
                 (format nil "~d-~2,'0d-~2,'0d" y mo d)))
         (detail (format nil "~{~a=~d~^ ~} (merges; ~d conflicted file~:p, ~d a registered page) shard=~a~@[ reds=~{~a~^,~}~]"
                         (loop for k in '(:d :r :c :p :w :h :f :ambiguous)
                               append (list (string-downcase k) (getf tally k)))
                         (length files) generated (if (probe-file results) "run1" "none") reds)))
    (unless (probe-file out)
      (ensure-directories-exist out)
      (with-open-file (o out :direction :output :if-does-not-exist :create :external-format :utf-8)
        (format o "date~ameasure~asha~avalue~adetail~%" #\Tab #\Tab #\Tab #\Tab)
        (format o "~a~aplanted-bug-rate~a~a~d/~d~a~a: ~a~%" date #\Tab #\Tab #\Tab
                (getf *planted-bug-rate* :killed) (getf *planted-bug-rate* :mutants) #\Tab
                (getf *planted-bug-rate* :record) (getf *planted-bug-rate* :note))))
    (with-open-file (o out :direction :output :if-exists :append :external-format :utf-8)
      (format o "~a~acopy-reds-at-landing~a~a~a~d~a~a~%" date #\Tab #\Tab xs #\Tab (getf tally :copy) #\Tab detail))
    (format stream "~&PROCESS-MEASURE ~a: ~d copy red~:p at landing (~a) -> ~a~%"
            xs (getf tally :copy) detail (namestring out))
    tally))

;; THE MACHINE MEASURE (internal record of 2026-12-16 S4): what a batch's landing event log says,
;; read through the landing machine (tools/landing-machine.lisp reads the log
;; and replays it through data/landing-machine.scxml; this takes its events).
(defun machine-measure (events)
  "The measure of one batch from EVENTS, its log's events in order — plists
   (:NAME :AT :FROM :TO :REDS ((SUITE . CLASS-OR-NIL) ...)), :AT a universal
   time — as a plist:
     :EVENTS n   :ROUNDS the merges (each a round: X presented, gated, sharded)
     :LANDED t when the last event took the batch to landed
     :STATE-SECONDS ((STATE . SECONDS) ...) the time in each state, from the
        event that entered it to the next (the open last state not counted)
     :REFUSALS ((FROM NAME CLASSES) ...) each refusal, the state it was
        refused in, and the classes of its red suites
     :WORKER-REDS ((SUITE . CLASS) ...) the reds a worker recorded before landing
     :CLASSES a plist of counts by class over the refusals' and workers' reds
   A red's class is the one recorded with it, else its label's (SUITE-CLASS)."
  (flet ((class-of-red (red)
           (if (cdr red)
               (intern (string-upcase (cdr red)) :keyword)
               (suite-class (car red)))))
    (let ((seconds '()) (refusals '()) (worker '()) (classes '()))
      (loop for (e next) on events
            for name = (getf e :name)
            do (when (and next (getf e :at) (getf next :at))
                 (let ((cell (assoc (getf e :to) seconds :test #'string=)))
                   (if cell
                       (incf (cdr cell) (- (getf next :at) (getf e :at)))
                       (setf seconds (append seconds (list (cons (getf e :to) (- (getf next :at) (getf e :at)))))))))
               (cond ((and (>= (length name) 7) (string= "refuse." name :end2 7))
                      (let ((cs (mapcar #'class-of-red (getf e :reds))))
                        (setf classes (append classes cs))
                        (push (list (getf e :from) name cs) refusals)))
                     ((string= name "worker.red")
                      (dolist (r (getf e :reds))
                        (push (cons (car r) (class-of-red r)) worker)
                        (push (class-of-red r) classes)))))
      (list :events (length events)
            :rounds (count "merge" events :key (lambda (e) (getf e :name)) :test #'string=)
            :landed (and events (equal (getf (car (last events)) :to) "landed"))
            :state-seconds seconds
            :refusals (nreverse refusals)
            :worker-reds (nreverse worker)
            :classes (loop for k in '(:d :r :c :p :w :h :f :ambiguous)
                           when (plusp (count k classes)) append (list k (count k classes)))))))

(defun machine-detail (measure)
  "MEASURE (MACHINE-MEASURE's plist) as one line: rounds, the seconds in each
   state, each refusal as FROM:NAME[CLASSES], the worker reds, the classes."
  (format nil "rounds=~d events=~d landed=~:[no~;yes~] time:~{ ~a=~ds~} refusals:~:[ none~;~:*~{ ~a~}~] worker-reds:~:[ none~;~:*~{ ~a~}~] classes:~:[ none~;~:*~{ ~(~a~)=~d~}~]"
          (getf measure :rounds) (getf measure :events) (getf measure :landed)
          (loop for (s . n) in (getf measure :state-seconds) append (list s n))
          (loop for (from name cs) in (getf measure :refusals)
                collect (format nil "~a:~a~@[[~{~a~^,~}]~]" from name cs))
          (loop for (suite . class) in (getf measure :worker-reds)
                collect (format nil "~a[~a]" suite class))
          (getf measure :classes)))

(defun record-machine (batch sha measure &key (out (merge-pathnames "play/gate-measures.tsv" (user-homedir-pathname)))
                                             (stream *standard-output*))
  "Append BATCH's MEASURE (MACHINE-MEASURE's) to OUT, gate-measures.tsv, as
   one `landing-machine' row: the value its rounds, SHA the commit it landed
   (or the last presented), the detail MACHINE-DETAIL's. OUT, when new, first
   gets its header. Prints one PROCESS-MEASURE MACHINE line."
  (let ((date (multiple-value-bind (s mi h d mo y) (get-decoded-time)
                (declare (ignore s mi h))
                (format nil "~d-~2,'0d-~2,'0d" y mo d)))
        (detail (format nil "batch=~a ~a" batch (machine-detail measure))))
    (ensure-directories-exist out)
    (unless (probe-file out)
      (with-open-file (o out :direction :output :if-does-not-exist :create :external-format :utf-8)
        (format o "date~ameasure~asha~avalue~adetail~%" #\Tab #\Tab #\Tab #\Tab)))
    (with-open-file (o out :direction :output :if-exists :append :external-format :utf-8)
      (format o "~a~alanding-machine~a~a~a~d~a~a~%" date #\Tab #\Tab (or sha "") #\Tab
              (getf measure :rounds) #\Tab detail))
    (format stream "~&PROCESS-MEASURE MACHINE ~a: ~a -> ~a~%" batch (machine-detail measure) (namestring out))
    measure))

(defun check (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                   (stream *standard-output*))
  "The cells (the land-fix suite runs them): the classes; the results parser;
   internal record of 2026-12-16's published counts through TALLY, with its derived figures; its
   window's merges replayed from git (02da417df to 7dc554f03, every merge
   reachable: 14 conflicted, 28 files, 8 of them registered pages); and
   RECORD-LANDING on a scratch repository and state directory. (values PASS FAIL)."
  (let ((pass 0) (fail 0) (root (uiop:ensure-directory-pathname root)))
    (flet ((cell (ok fmt &rest args)
             (if ok (incf pass)
                 (progn (incf fail) (format stream "~&  [process-measure FAIL] ~?~%" fmt args)))))
      ;; the classes
      (loop for (label class) in '(("generated-pages" :d) ("crap-cc-ratchet" :d) ("land-fix" :r)
                                   ("home-url" :r) ("investigation-records" :p) ("commit-reasons" :p)
                                   ("audience-lint" :w) ("authority-classes" :h)
                                   ("spec-links" :ambiguous) ("xqueryx-tests" :f))
            do (cell (eq (suite-class label) class) "~a is ~s, not ~s" label (suite-class label) class))
      ;; the results parser: fail > 0 only
      (let ((reds (red-suites "<results><suite name=\"a\"><result pass=\"3\" fail=\"0\"/></suite><suite name=\"b\"><result pass=\"1\" fail=\"2\"/></suite><suite name=\"c\"><error/></suite><suite name=\"d\"><result pass=\"0\" fail=\"11\"/></suite></results>")))
        (cell (equal reds '("b" "d")) "the suites with fail > 0 are read, in order: ~s" reds))
      ;; internal record of 2026-12-16's published class counts (its S2): D 8, R 16, C 14, P 8,
      ;; W 5, F 10, H 4 — 65 events, 38 copy (58%); caught after the author's
      ;; own run 56 of 65 (86%)
      (let* ((classes (append (make-list 8 :initial-element :d) (make-list 16 :initial-element :r)
                              (make-list 8 :initial-element :p) (make-list 5 :initial-element :w)
                              (make-list 10 :initial-element :f) (make-list 4 :initial-element :h)))
             (tl (tally classes :conflicted-merges 14))
             (caught '(:worker 9 :shard 21 :integration 18 :merge 14 :after 3)))
        (cell (= 65 (getf tl :total)) "internal record of 2026-12-16's window: 65 events, not ~d" (getf tl :total))
        (cell (= 38 (getf tl :copy)) "internal record of 2026-12-16's window: 38 copy reds, not ~d" (getf tl :copy))
        (cell (= 58 (round (* 100 (getf tl :copy)) (getf tl :total))) "copy share 58%")
        (cell (= 65 (loop for (nil n) on caught by #'cddr sum n)) "the catching stages sum to the events")
        (cell (= 86 (round (* 100 (- 65 (getf caught :worker))) 65)) "caught after the author's run: 86%"))
      ;; THE MACHINE MEASURE (internal record of 2026-12-16): a planted batch — a worker's red, a
      ;; gate refusal, a second round landed — measured from its events
      (let* ((t0 (encode-universal-time 0 0 10 16 12 2026 0))
             (events (list (list :name "worker.red" :at t0 :from "building" :to "building"
                                 :reds '(("home-url" . nil)))
                           (list :name "merge" :at (+ t0 60) :from "building" :to "merged")
                           (list :name "refuse.gate-red" :at (+ t0 100) :from "merged" :to "refused"
                                 :reds '(("xqueryx-tests" . nil)))
                           (list :name "merge" :at (+ t0 400) :from "refused" :to "merged")
                           (list :name "gate.green" :at (+ t0 460) :from "merged" :to "gated")
                           (list :name "shard.green" :at (+ t0 1060) :from "gated" :to "sharded")
                           (list :name "land" :at (+ t0 1062) :from "sharded" :to "landed")))
             (m (machine-measure events)))
        (cell (= 2 (getf m :rounds)) "machine: two rounds, not ~a" (getf m :rounds))
        (cell (eq t (getf m :landed)) "machine: landed")
        (cell (equal '(("building" . 60) ("merged" . 100) ("refused" . 300) ("gated" . 600) ("sharded" . 2))
                     (getf m :state-seconds))
              "machine: time in each state ~s" (getf m :state-seconds))
        (cell (equal '(("merged" "refuse.gate-red" (:f))) (getf m :refusals))
              "machine: the refusal in merged, an F by its label: ~s" (getf m :refusals))
        (cell (equal '(("home-url" . :r)) (getf m :worker-reds))
              "machine: the worker's red, an R by its label: ~s" (getf m :worker-reds))
        (cell (search "rounds=2 events=7 landed=yes" (machine-detail m)) "machine: the detail ~a" (machine-detail m)))
      ;; the window's merges replayed from git, as each met them
      (if (and (eql 0 (nth-value 1 (git root "cat-file" "-e" "02da417df^{commit}")))
               (eql 0 (nth-value 1 (git root "cat-file" "-e" "7dc554f03^{commit}"))))
          (let* ((merges (conflicted-merges root "02da417df^1" "7dc554f03"))
                 (files (reduce #'append merges :key #'rest))
                 (pages (registered-pages root))
                 (registered (count-if (lambda (f) (member f pages :test #'string=)) files)))
            (cell (= 14 (length merges)) "internal record of 2026-12-16's window: 14 conflicted merges replayed, not ~d" (length merges))
            (cell (= 28 (length files)) "internal record of 2026-12-16's window: 28 conflicted files, not ~d" (length files))
            (cell (= 8 registered) "8 of them registered generated pages (tools/regenerate.sh's), not ~d" registered)
            (cell (= 3 (count-if (lambda (f) (member f '("docs/compatibility-matrix.md" "data/sbcl-dependence.sexp")
                                                     :test #'string=))
                                 files))
                  "internal record of 2026-12-16's other 3 generated files: written by a writer, not registered")
            (cell (= 11 (length (conflicted-merges root "02da417df^1" "7dc554f03" :first-parent t)))
                  "on main's first parent alone, 11 (three were merges into integration branches)"))
          (format stream "~&  [process-measure] internal record of 2026-12-16's window is not in this clone's history: its replay not run~%"))
      ;; RECORD-LANDING: a scratch repository (a merge conflicting on a
      ;; registered page) and a state directory with a red first run
      (let ((dir (uiop:ensure-directory-pathname
                  (format nil "~aprocess-measure-~d/" (uiop:temporary-directory) (random 1000000000 (make-random-state t))))))
        (flet ((g (&rest args) (apply #'git dir args))
               (put (rel text)
                 (let ((p (merge-pathnames rel dir)))
                   (ensure-directories-exist p)
                   (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
                     (write-string text o)))))
          (unwind-protect
               (progn
                 (ensure-directories-exist dir)
                 (g "init" "-q" "-b" "main")
                 (dolist (kv '(("user.name" "pm") ("user.email" "pm@invalid") ("commit.gpgsign" "false")
                               ("core.hooksPath" "/dev/null")))
                   (g "config" (first kv) (second kv)))
                 (put "data/generated-pages.sexp" "((:page \"docs/g.md\" :writer \"tools/w.lisp\"))")
                 (put "docs/g.md" "one") (g "add" "-A") (g "commit" "-q" "-m" "base")
                 (let ((base (string-trim '(#\Newline) (g "rev-parse" "HEAD"))))
                   (g "checkout" "-q" "-b" "side") (put "docs/g.md" "two") (g "commit" "-q" "-am" "side")
                   (g "checkout" "-q" "main") (put "docs/g.md" "three") (g "commit" "-q" "-am" "main")
                   (g "merge" "-q" "-X" "ours" "-m" "merge side" "side")
                   (let* ((x (string-trim '(#\Newline) (g "rev-parse" "HEAD")))
                          (xs (subseq x 0 8))
                          (out (merge-pathnames "gate-measures.tsv" dir)))
                     (put (format nil "state/land-shard/land-~a/run1-results.xml" xs)
                          "<results><suite name=\"generated-pages\"><result pass=\"9\" fail=\"1\"/></suite><suite name=\"investigation-records\"><result pass=\"5\" fail=\"2\"/></suite><suite name=\"home-url\"><result pass=\"1\" fail=\"0\"/></suite></results>")
                     (let* ((line (with-output-to-string (s)
                                    (record-landing :root dir :x x :expect base :state-root (merge-pathnames "state/" dir)
                                                    :out out :stream s)))
                            (rows (lines (uiop:read-file-string out))))
                       (cell (search (format nil "PROCESS-MEASURE ~a: 2 copy reds at landing (d=1 r=0 c=1 p=1 w=0 h=0 f=0 ambiguous=0 (merges; 1 conflicted file, 1 a registered page) shard=run1 reds=generated-pages,investigation-records)" xs) line)
                             "a landing with a red generated-pages, a red record and a conflicted page: ~a" line)
                       (cell (and (= 3 (length rows)) (search "planted-bug-rate" (second rows)) (search "180/190" (second rows)))
                             "a new gate-measures.tsv: header, the planted-bug rate, the landing: ~s" rows))
                     (record-landing :root dir :x x :expect base :state-root (merge-pathnames "state/" dir)
                                     :out out :stream (make-broadcast-stream))
                     (let ((rows (lines (uiop:read-file-string out))))
                       (cell (and (= 4 (length rows)) (= 1 (count-if (lambda (r) (search "planted-bug-rate" r)) rows)))
                             "a second landing appends one row, the planted-bug rate once: ~s" rows))
                     (record-landing :root dir :x x :expect base :shard-name "land-none" :state-root (merge-pathnames "state/" dir)
                                     :out out :stream (make-broadcast-stream))
                     (cell (search "shard=none" (car (last (lines (uiop:read-file-string out)))))
                           "a landing with no shard results says so"))))
            (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))
    (values pass fail)))
