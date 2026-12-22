;;;; tools/verify-everything.lisp — top-level cross-suite verification.
;;;;
;;;; Runs every known test runner and reports aggregated totals plus
;;;; per-suite breakdowns. The point: when a session ships changes,
;;;; this script catches regressions in any suite (not just the one
;;;; the developer happened to remember to invoke).
;;;;
;;;; Usage (cold image):
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/verify-everything.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/verify:run-all :include-qt3 t)'
;;;; OR from a REPL:
;;;;   (load "tools/verify-everything.lisp")
;;;;   (cl-xml-vocabularies/verify:run-all)
;;;;
;;;; THE HEAP IS NOT OPTIONAL WITH :INCLUDE-QT3 (2026-08-18). This gate
;;;; used to run in SBCL's 1 GB default, and it was passing at 99.4% of
;;;; it — `map/for-each.xml` alone allocates 560 MB across 15 tests, and
;;;; several map sets are in that class. At that margin the difference
;;;; between a green run and `Heap exhausted, game over` is which
;;;; objects happen to survive a nursery collection, so ANY change can
;;;; tip it: the one that did (91f274d) allocates 2.8% LESS than the
;;;; commit before it and still tipped it, three runs out of four, while
;;;; its predecessor passed two out of two. A ceiling you pass by 0.6%
;;;; is not a ceiling you are under.
;;;;
;;;; So RUN-ALL refuses in one second, naming the command, rather than
;;;; dying forty minutes in with no partial results — the same shape as
;;;; tools/xslt30-survey.sh's guard and xt-speedo's wrong-tree refusal.
;;;; Raise +MINIMUM-QT3-HEAP-MB+ deliberately, with a measurement, if
;;;; the suites grow; do not lower it to make a refusal go away.
;;;;
;;;; NOTE: `sbcl --script` CANNOT work here — script mode skips
;;;; userinit, so ASDF/quicklisp are absent and this file fails at
;;;; READ time on its first `asdf:` symbol. Auto-run-on-script
;;;; detection is also impossible: SBCL strips processed toplevel
;;;; options (--script/--non-interactive/--load ...) from
;;;; sb-ext:*posix-argv*, so a loaded file cannot see how it was
;;;; invoked. Hence the explicit run-all --eval above; there is
;;;; deliberately no auto-run form in this file. (Verified
;;;; 2026-08-02; see narrative streamable-xpath-2026-08 session 2.)
;;;;
;;;; Skips QT3 by default (slow) — pass :include-qt3 t for the full
;;;; conformance sweep when wall-clock time isn't critical.
;;;;
;;;; FALSIFICATION ARMS: $ARMS (internal record of 2026-12-07, decision of 2026-12-07). A file loaded
;;;; before RUN-ALL — `--load arm.lisp' — is REPLACED by RUN-ALL's own
;;;; umbrella load (SETTLE-UMBRELLA-LOAD recompiles and reloads what the
;;;; file redefined; internal record of 2026-12-07's question 5), so an arm never reached the
;;;; suites. Set the environment variable ARMS to one or more files,
;;;; separated by spaces, each absolute or relative to the project root:
;;;;   ARMS="internal record docs/investigations/plan-N/instruments/arm.lisp" sbcl ... \
;;;;        --eval '(cl-xml-vocabularies/verify:run-all ...)'
;;;; RUN-ALL loads them (CL:LOAD, in order) AFTER the umbrella and the test
;;;; system load and before the first suite, and prints `ARMS: loaded PATH'
;;;; for each (`ARMS: none' when unset), so the log says the run was armed.
;;;; A file that is missing or fails to load REFUSES the run (`ARMS:
;;;; REFUSED'), never a green run without its arm. Reach: every suite run
;;;; IN THIS IMAGE sees the arm; a suite run in a child image (%CHILD-
;;;; COMMAND) does not, and a suite whose own file redefines what the arm
;;;; redefined (LOAD-SUITE of a later test system) replaces it again.

(defpackage #:cl-xml-vocabularies/verify
  (:use #:cl)
  ;; internal record of 2026-11-21 (decision of 2026-11-15): this file's (load F) is LOAD below, CL:LOAD
  ;; that notes an error escaping it, so a guarded load says what it swallowed
  (:shadow #:load)
  (:export #:run-all))

(in-package #:cl-xml-vocabularies/verify)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28). This file is
;; LOADed before RUN-ALL loads the test system, so the helper comes from the
;; harness's text here; CL:LOAD, not this package's LOAD.
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; HARNESS-OS (internal record of 2026-12-15): what the harness asks of its operating system,
;; answered in Lisp (tools/harness-os.lisp) — no rm, cp, env or sh started for
;; it — so this file and the suites it runs read and run where those programs
;; are absent. Loaded at read time: the forms below name its package.
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/harness-os"))

(defun load-suite (system-name)
  "Load SYSTEM-NAME, returning T on success, NIL on failure (with
   the error printed). Doesn't propagate the error so a missing /
   broken suite can't sink the rest of the run."
  (handler-case
      (progn (load-without-reload:load-without-reload system-name) t)
    (error (c)
      (format t "~&  [skip ~A — load failed: ~A]~%" system-name c)
      nil)))

(defun load-arms (&key (arms (uiop:getenv "ARMS")) (stream *standard-output*))
  "Load the falsification arms $ARMS names (space-separated files, absolute
   or relative to the project root), in order, with CL:LOAD; print
   `ARMS: none' or `ARMS: loaded PATH' for each. RUN-ALL calls this after
   the umbrella and the test system load, so an arm's redefinitions survive
   into the suites (an arm loaded before RUN-ALL is replaced by that load:
   internal record of 2026-12-07's question 5, internal record of 2026-12-07). T when the run may go on; NIL, after
   `ARMS: REFUSED ...', when an arm is missing or fails to load — never a
   green run without its arm."
  (let ((paths (remove "" (uiop:split-string (or arms "") :separator '(#\Space #\Tab))
                       :test #'string=))
        (root (asdf:system-source-directory :cl-xml-vocabularies)))
    (when (null paths)
      (format stream "~&ARMS: none~%")
      (return-from load-arms t))
    (dolist (p paths t)
      (let ((path (merge-pathnames p root)))
        (unless (probe-file path)
          (format stream "~&ARMS: REFUSED — no file ~A~%" (namestring path))
          (return-from load-arms nil))
        (handler-case (cl:load path)
          (error (e)
            (format stream "~&ARMS: REFUSED — ~A failed to load: ~A~%" (namestring path) e)
            (return-from load-arms nil)))
        (format stream "~&ARMS: loaded ~A~%" (namestring (truename path)))))))

(defun call-restoring-extensions (thunk)
  "Call THUNK (a suite entry's LOAD-SUITE), then put EVAL::*LOADED-EXTENSIONS*'
   global value back as it was before: a system that depends on an optional
   extension's system turns that extension ON as it loads, and this image's
   other suites measure the core (+QT4-OPTIONAL-EXTENSIONS+, decision of 2026-11-12).
   For an entry whose suite runs in a CHILD, where its own load turns the
   extension on again. Until internal record of 2026-12-07 (decision of 2026-12-07) the statechart entry's
   load left the XQuery Update Facility on for every suite after it —
   spec-rule-conformance among them, where function-lookup of fn:put#2
   answered 1 (internal record of 2026-12-07's question 5). Names no system, so an entry's
   separation guard sees its one LOAD-SUITE where it was."
  (let* ((sym (and (find-package "CL-XML-VOCABULARIES/EVAL")
                   (find-symbol "*LOADED-EXTENSIONS*" "CL-XML-VOCABULARIES/EVAL")))
         (before (and sym (boundp sym) (symbol-value sym))))
    (multiple-value-prog1 (funcall thunk)
      (let ((sym (and (find-package "CL-XML-VOCABULARIES/EVAL")
                      (find-symbol "*LOADED-EXTENSIONS*" "CL-XML-VOCABULARIES/EVAL"))))
        (when (and sym (boundp sym))
          (setf (symbol-value sym) before))))))

(defparameter +minimum-qt3-heap-mb+ 3072
  "Smallest dynamic-space-size RUN-ALL will accept for :INCLUDE-QT3.

   Measured 2026-08-18: the full gate peaks at 99.4% of SBCL's 1 GB
   default, and exhausts it outright on some runs. 3 GB completes with
   room to spare (132,836 pass / 1 fail). 2 GB was the floor this refused
   below — chosen to leave real headroom above the measured peak rather
   than to sit just above it, which is the mistake that produced this
   guard.

   3 GB since 2026-10-16 (afl-fd FD1), when the XSLT 4.0 corpus joined
   this block: the whole gate with it peaked at 2,373 MB sampled
   dynamic usage at 3,072 MB (orchestrator, main 1cf06de9), ABOVE the
   old 2 GB floor. 3,072 is the size every gate script already passes
   (tools/play-worktree.sh, tools/clone-gate.sh), so the floor now
   names it; RUN-ALL's PEAK line shows the margin on every run.")

(defun check-heap-for-qt3 ()
  "Refuse a QT3 run that cannot finish, in one second, naming the fix.

   The failure this replaces is `Heap exhausted, game over` partway
   through the conformance sweep: a fatal SBCL error, no totals, no
   partial results, and a backtrace that says nothing about heap size.
   A refusal that names the command is worth more than a diagnosis the
   reader has to perform."
  (let ((mb (round (sb-ext:dynamic-space-size) (* 1024 1024))))
    (when (< mb +minimum-qt3-heap-mb+)
      (format t "~&~%========================================~%")
      (format t "  REFUSING: dynamic space is ~D MB; the QT3 gate needs~%" mb)
      (format t "  at least ~D MB and will die partway through without it.~%"
              +minimum-qt3-heap-mb+)
      (format t "~%  sbcl --dynamic-space-size 3072 --non-interactive \\~%")
      (format t "       --load ~~/quicklisp/setup.lisp \\~%")
      (format t "       --eval '(load \"tools/verify-everything.lisp\")' \\~%")
      (format t "       --eval '(cl-xml-vocabularies/verify:run-all :include-qt3 t)'~%")
      (format t "========================================~%~%")
      (finish-output)
      t)))

(defparameter +required-corpora+
  '(("test/qt3tests" "https://github.com/w3c/qt3tests.git"
     "qt3-implemented, xqueryx-tests")
    ("test/xslt30-test" "https://github.com/w3c/xslt30-test.git"
     "xslt30-conformance, xslt30-ceilings, c14n-parity, scaffold-differential, streamability-conformance, value-shape-streamability, matches-matrix")
    ("test/rdf-tests" "https://github.com/w3c/rdf-tests.git"
     "rdfxml/turtle/ntriples-conformance, sparql-dawg-curated, discipline-guards")
    ("test/XT-Speedo" "https://github.com/Saxonica/XT-Speedo.git"
     "scanner-source-differential, stream-fold-namespace-dispatch, select-tests-self-check")
    ("test/qt4tests" "https://github.com/qt4cg/qt4tests"
     "qt4-gate, xqueryx-tests (test-xquery-reader-dq6-corpora-40)")
    ("test/xslt40-test" "https://github.com/qt4cg/xslt40-test"
     "xslt40-gate"))
  "The externally-owned corpora RUN-ALL cannot run without, each with
   its upstream and the suites that consume it.

   MEMBERSHIP IS MEASURED, NOT GUESSED. Each entry is here because a
   run with that tree absent degraded exactly those suites — see
   CHECK-CORPORA's docstring for the measurement. These are required
   unconditionally, including under :INCLUDE-QT3 NIL: xqueryx-tests
   reads test/qt3tests/xqueryx/ whether or not the conformance sweep
   runs, and since 2026-10-15 (DQ6) its 4.0-gate cells run a QT4 test
   set under the QT4 corpus's catalogue, as the qt4-gate suite runs
   every set. test/xslt40-test joined 2026-10-16 (afl-fd FD1), when
   xslt40-gate moved from the :INCLUDE-40 opt-in into the :INCLUDE-QT3
   block — the gate every landing runs reads it, as qt4tests joined
   when qt4-gate did. Without it the suite raises (a red suite, not a
   silent zero); this refuses in one second instead of forty minutes.

   Deliberately NOT here: test/xspec is referenced from src/ and tools/
   but no gate suite reads it. If a suite starts depending on it, it
   joins this list with the measurement that put it here.")

(defun %corpus-entry (relative)
  "The data/corpora.sexp entry whose :PATH is RELATIVE, or NIL — also NIL
   on a tree without the manifest, which then keeps the old behaviour."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (when (probe-file (merge-pathnames "data/corpora.sexp" root))
      (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora")
      (find relative (funcall (find-symbol "MANIFEST" "CORPUS-CACHE"))
            :key (lambda (e) (getf e :path)) :test #'equal))))

(defun %corpus-dir (relative)
  "Where the suites READ the corpus at RELATIVE: CORPUS-CACHE:CORPUS-ROOT
   for a manifest corpus (the cache, else the legacy checkout), the path
   under the project otherwise. The guard checks the tree the suites read,
   not a path they no longer use."
  (let ((entry (%corpus-entry relative)))
    (if entry
        (funcall (find-symbol "CORPUS-ROOT" "CORPUS-CACHE") (getf entry :name))
        (merge-pathnames (concatenate 'string relative "/")
                         (asdf:system-source-directory :cl-xml-vocabularies)))))

(defun corpus-state (relative)
  "One of :PRESENT, :ABSENT, :EMPTY for the corpus at RELATIVE.

   :EMPTY is a separate answer from :ABSENT because it is the shape a
   DECLARED BUT UNINITIALISED submodule takes — a directory that
   exists and contains nothing. If these corpora ever become
   submodules, `git worktree add` and a plain `git clone` both leave
   them in exactly that state, so the guard has to fail on it rather
   than read the directory's existence as success.

   PROBE-FILE resolves symlinks, so a corpus symlinked in from
   another checkout (what a git worktree needs, since worktrees carry
   tracked files only) reads :PRESENT — verified against both a real
   directory and a symlink to one, 2026-08-25."
  (let ((dir (probe-file (%corpus-dir relative))))
    (cond ((null dir) :absent)
          ((null (directory (merge-pathnames "*.*" dir))) :empty)
          (t :present))))

(defun corpus-identity (relative)
  "For a :PRESENT corpus at RELATIVE: :PRESENT when it is the tree
   data/corpora.sexp pins — its `.corpus' marker, written when the cache
   was filled and the tree made read-only, carries the manifest's digest —
   else :UNVERIFIED. A corpus the manifest does not name stays :PRESENT.

   WHY THE FILE SET IS CHECKED, not just the directory's existence:
   scaffold-differential and c14n-parity sample every 12th **/*.xml under
   xslt30-test, so a checkout that gained or lost one file runs a
   different 200 and moves the gate total with no code change (measured
   2026-08-29). A plain checkout carries no marker, so it reads
   :UNVERIFIED until it is replaced by the cache (tools/corpus.sh).

   Reads the marker, never re-hashes: `tools/corpus.sh verify' is the
   full recomputation, and the cache is read-only, so the marker is what
   was filled."
  (let ((entry (%corpus-entry relative)))
    (cond ((null entry) :present)
          ((equal (funcall (find-symbol "MARKER-DIGEST" "CORPUS-CACHE") (%corpus-dir relative))
                  (getf entry :digest))
           :present)
          (t :unverified))))

(defun check-corpora (&key (corpora +required-corpora+) (stream *standard-output*))
  "Refuse a run whose corpora are missing, in one second, naming the fix.
   Returns T when it refused.

   THE FAILURE THIS REPLACES, MEASURED 2026-08-25. A gate run in a
   git worktree — which checks out tracked files only, and these
   corpora are all gitignored — reported this:

     rdfxml-conformance    pass 0, fail 0, skip 0
     xslt30-conformance    pass 0, fail 11
     scanner-source-differential  pass 0, fail 0

   Fifteen suites degraded, 123,498 passes silently vanished and 46
   failures appeared, and NOT ONE line of the output said `corpus
   absent`. The two shapes are both traps: `pass 0, fail 0` reads as
   `nothing to do here`, and `pass 0, fail 11` reads as a code
   regression — the session that hit it went looking for the bug in
   its own diff. A zero is indistinguishable from a clean sheet
   unless something says why it is zero.

   This is the same idiom as CHECK-HEAP-FOR-QT3 above, xslt30-survey.sh's
   guard, xt-speedo's wrong-tree refusal and clone-gate.sh's PIN: the
   failure mode is a message rather than a mystery. It runs BEFORE any
   suite loads, because the point is to not spend forty minutes
   producing numbers that describe the corpora rather than the code."
  (let ((missing (loop for (rel url suites) in corpora
                       for state = (let ((s (corpus-state rel)))
                                     (if (eq s :present) (corpus-identity rel) s))
                       unless (eq state :present)
                         collect (list rel url suites state))))
    (when missing
      (format stream "~&~%========================================~%")
      (format stream "  REFUSING: ~D of ~D required test corpora ~
                      cannot be read.~%"
              (length missing) (length corpora))
      (format stream "  These are externally-owned trees, gitignored here, so a~%")
      (format stream "  fresh clone or a git worktree does not carry them.~%")
      (dolist (m missing)
        (destructuring-bind (rel url suites state) m
          (format stream "~%  ~A — ~(~A~)~%" rel state)
          (when (eq state :empty)
            (format stream "    (present but empty — an uninitialised submodule ~
                            looks like this;~%     `git submodule update --init ~
                            -- ~A` if it is one)~%" rel))
          (format stream "    needed by: ~A~%" suites)
          (if (eq state :unverified)
              (format stream "    present, but not the tree data/corpora.sexp pins (no cache ~
                              marker, or another digest);~%    the file set is load-bearing. ~
                              Serve it from the cache:~%    tools/corpus.sh fill && ~
                              tools/corpus.sh link .~%")
              (format stream "    git clone --depth 1 ~A ~A~%" url rel))))
      (format stream "~%  A missing corpus reports as `pass 0, fail 0` or as~%")
      (format stream "  failures against your code. Neither is true; fix the~%")
      (format stream "  corpora and re-run rather than reading those numbers.~%")
      (format stream "========================================~%~%")
      (finish-output stream)
      t)))

(defvar *suite-times* nil
  "Alist of (LABEL . SECONDS), newest first.

   Kept BESIDE the result entries rather than inside them: those are
   destructured positionally in several places, and widening the tuple
   to carry a time would be a change to every reader for the benefit
   of one.")

(defun report-cost-profile (&key (stream *standard-output*))
  "Where the gate's wall time actually goes.

   Added 2026-08-12 because the gate had no cost telemetry at all, and
   the first attempt to speed it up therefore optimised a GUESS: the
   regex backend, which turned out to be 2% of its target set. An
   optimisation instrument that costs one line per suite is cheaper
   than one wrong experiment, and this one is cheaper than the
   experiment it replaces by two orders of magnitude."
  (let* ((times (sort (copy-list *suite-times*) #'> :key #'cdr))
         (total (reduce #'+ times :key #'cdr :initial-value 0.0)))
    (when (plusp total)
      (format stream "~&~%  ---- cost profile (~,1F s measured) ----~%" total)
      (dolist (entry times)
        (let ((share (* 100.0 (/ (cdr entry) total))))
          ;; Below 1% is noise for choosing what to optimise, and a
          ;; profile nobody can read is a profile nobody consults.
          (when (>= share 1.0)
            (format stream "  ~36@< ~A~> ~7,1F s  ~4,1F%~%"
                    (car entry) (cdr entry) share)))))))

(defun %gate-results (name &rest args)
  "Call GATE-RESULTS:NAME when tools/gate-results.lisp is loaded and a
   stream is open; otherwise do nothing. The hooks below go through here so
   a gate run without :RESULTS-FILE pays one FIND-PACKAGE per suite."
  (let* ((package (find-package "GATE-RESULTS"))
         (open (and package (symbol-value (find-symbol "*RESULTS*" package))))
         (fn (and open (find-symbol name package))))
    (when (and fn (fboundp fn))
      (apply fn args))))

(defvar *results-suite-depth* 0
  "How many RUN-SUITE-FN calls are open. Only the OUTERMOST is a <suite>:
   a runner that calls RUN-SUITE-FN for a part of itself would otherwise
   nest a suite inside a suite, which the grammar has no place for — its
   counts are the outer suite's business.")

(defvar *pending-cases* '()
  "The open suite's queued per-set records, newest first, each (CORPUS SET
   RECORDS) — RESULTS-CASE-OBSERVER pushes, %FLUSH-PENDING-CASES writes.")

(defvar *gate-case-rows* '()
  "Every case record this gate wrote, as tools/outcome-oracle.lisp's rows
   (COMMIT STARTED KIND SUITE CORPUS SET CASE OUTCOME CODE REASON CLASS
   CAUSE), for its lower limit (REPORT-LOWER-LIMIT, afl-tog T6). Filled as
   each suite's records are written, so only while a stream is open.")

(defvar *gate-case-register* '()
  "This gate's rows for the case register (test/case-register.lisp;
   internal record of 2026-11-29, decision of 2026-11-29): every record its suites wrote that is not a
   plain pass — any other outcome, or a pass recorded with its code — as
   (SUITE CORPUS SET CASE OUTCOME CODE DIGEST REASON), strings or NIL, each
   as the results stream writes it. Filled by %FLUSH-PENDING-CASES, so only
   while a stream is open; emptied when one opens.")

(defvar *gate-started* nil
  "This gate's start, as its <gate started=> says: the time its outcomes
   are ordered by against the complement pass's (afl-tog T6).")

(defun results-check-observer (name passed expected actual)
  "test/harness.lisp's CHECK, reported as a <check> in the open suite."
  (%gate-results "CHECK" name passed :expected expected :actual actual))

(defun results-case-observer (corpus set records &optional (wrong-values nil wrong-values-p))
  "test/harness.lisp's WITH-CASE-RECORDS: one corpus test set's records,
   QUEUED for the open suite (afl-tog T1, 2026-10-22). They are classed and
   written as <cases> when the suite ends (%FLUSH-PENDING-CASES), not here:
   a set's consing is measured around the set (test/consing-ceilings.lisp),
   and the queue costs it one cons where the classing and the XML would
   cost it their whole allocation. With them, the set's failing cases'
   values (the harness's *CASE-VALUES*, bound inside the extent this is
   called in), digested at the flush too (internal record of 2026-11-29). A runner that takes
   the observer as an ARGUMENT (%SUITE-CASE-OBSERVER: the DAWG, Schematron
   and RELAX NG drivers, which load without the harness) hands its failing
   cases' values itself, WRONG-VALUES, in *CASE-VALUES*' shape, (NAME VALUE RENDERER)
   each (internal record of 2026-12-01, decision of 2026-11-29)."
  (push (list corpus set records
              (if wrong-values-p
                  wrong-values
                  (let ((s (and (find-package "CL-XML-VOCABULARIES/TEST")
                                (find-symbol "*CASE-VALUES*" "CL-XML-VOCABULARIES/TEST"))))
                    (and s (boundp s) (symbol-value s)))))
        *pending-cases*))

(defparameter +suites-without-case-outcomes+ '("xqueryx-tests" "partial-validation-differential"
                                               "validation-differentials" "qt4-extension-pins"
                                               "capability-conformance")
  "The suites whose corpus-driver records are NOT this gate's case outcomes:
   RESULTS-SUITE-START attaches no case observer for them, so their records
   reach neither the stream's <cases> nor *GATE-CASE-ROWS* (the lower
   limit). xqueryx-tests is the pin suite: its cells run inline test sets
   written to temporary files, and corpus sets under a changed reading
   (Q3R-1's ser/method-html.xml under *STRICT-READINGS*), to prove the driver
   FAILS, skips or books them. Classed by a set path no booking can name,
   each was an unbooked gap: 13 causes, 15 cases of i24h's 143 / 259 were
   pins' deliberate outcomes (internal record of 2026-10-28 S2, 2026-10-28). Every corpus case
   those cells run is also run by its corpus suite; a pin that needs the
   records binds *CASE-OBSERVER* itself. partial-validation-differential
   (internal record of 2026-11-09) runs XSLT and QT3 sets their own suites already ran, a second
   time under a validation hook: their outcomes are those suites'.
   validation-differentials (internal record of 2026-12-07) for the same reason: its two XSD
   children run every XSLT 3.0 and QT3 set the XSD validation reaches again
   (tools/xsd-frames-differential.lisp's %RUN-XSLT, %RUN-QT3) to compare the
   validator's readings. Its children never wrote <cases> (in a child since
   it joined the gate, with no observer); since internal record of 2026-12-07 a child carries its
   sets back whenever its parent has an observer, so it is named here to keep
   them out. qt4-extension-pins (internal record of 2026-12-07) for xqueryx-tests' own reason:
   it runs, in a child, a dozen of that suite's pins, whose sets are
   temporary files and corpus sets under a pinned reading — measured, 59
   register findings (fn/transform.xml, upd/*.xml, tmp*.xml) when it was not
   named here. capability-conformance (internal record of 2026-12-07): its child holds the test
   system for the drivers' ledgers and runs no corpus set — internal record of 2026-12-07's
   sweep measured no set collected — so it has no case outcomes, and naming
   it here changes no output. Every child suite whose image holds the
   harness is registered or named here, or discipline-guards'
   TEST-GUARD-CHILD-SUITE-CASE-RECORDS is red.")

(defun %attach-check-observer (fn &key (cases t))
  "Point test/harness.lisp's *CHECK-OBSERVER* at FN (or NIL), and its
   *CASE-OBSERVER* at RESULTS-CASE-OBSERVER with it (or NIL): a stream that
   takes checks takes the corpus drivers' per-case records too (afl-tog T1),
   unless CASES is NIL (a suite of +SUITES-WITHOUT-CASE-OUTCOMES+).
   The test system loads part-way through the gate, so this is re-asserted
   at every suite start rather than once."
  (flet ((attach (name value)
           (let ((s (and (find-package "CL-XML-VOCABULARIES/TEST")
                         (find-symbol name "CL-XML-VOCABULARIES/TEST"))))
             (when (and s (boundp s))
               (setf (symbol-value s) value)))))
    (attach "*CHECK-OBSERVER*" fn)
    (attach "*CASE-OBSERVER*" (and fn cases #'results-case-observer))))

(defun %suite-case-observer ()
  "RESULTS-CASE-OBSERVER while a results stream is open, else NIL: what
   RUN-ALL hands the runners that take the case-observer protocol as an
   ARGUMENT — xsd-test, xsd-migration-test, relaxng-spectest (internal record of 2026-11-11,
   decision of 2026-11-11), sparql-manifest-ceilings, schematron-conformance and
   schematron-2025 (internal record of 2026-12-01, decision of 2026-11-29, with their failing cases'
   values: RESULTS-CASE-OBSERVER's fourth argument). test/harness.lisp's *CASE-OBSERVER* cannot reach them:
   xsd-test's system depends on cl-xml-vocabularies/xsd alone, and in a gate
   both XSD suites run before the test system is loaded. Their records are
   queued, written and kept as rows exactly as a corpus set's."
  (and (%gate-results "RESULTS-ENABLED-P") #'results-case-observer))

(defun results-suite-start (label)
  (when (= 1 (incf *results-suite-depth*))
    (%gate-results "START-SUITE" label :live t)
    ;; Attached only while a stream is open: with none, the harness's CHECK
    ;; keeps its old cost exactly (one NIL test), which matters to the
    ;; allocation-measuring suites.
    (when (%gate-results "RESULTS-ENABLED-P")
      (%attach-check-observer #'results-check-observer
                              :cases (not (member label +suites-without-case-outcomes+
                                                  :test #'string=))))))

(defun %flush-pending-cases (&optional label)
  "Write the open suite's queued records, in run order, each set's non-pass
   records classed first (test/cause-classes.lisp's CLASSIFY-RECORDS, afl-tog
   T2: an unclassable one is kept for the `cause-classes' suite), and keep
   them as rows for the gate's lower limit (*GATE-CASE-ROWS*, T6). Written
   only while a stream is open, as the queue was filled. A failing record
   whose value the set kept carries its digest (the harness's
   CASE-VALUE-DIGEST, taken here, outside the set), and every record that is
   not a plain pass is kept for the case register under LABEL, the suite's
   (*GATE-CASE-REGISTER*; internal record of 2026-11-29). Returns how many of
   the records written itemise a SKIP — outcome skipped, refused or excluded,
   the cases a QT or XSLT driver counts as skipped (RESULTS-SUITE-END keeps
   it beside the suite's skip; internal record of 2026-11-27, decision of 2026-11-27)."
  (let ((pending (reverse *pending-cases*))
        (classify (and (find-package "CL-XML-VOCABULARIES/TEST")
                       (find-symbol "CLASSIFY-RECORDS" "CL-XML-VOCABULARIES/TEST")))
        (digest (and (find-package "CL-XML-VOCABULARIES/TEST")
                     (find-symbol "CASE-VALUE-DIGEST" "CL-XML-VOCABULARIES/TEST")))
        (raise-code (and (find-package "CL-XML-VOCABULARIES/TEST")
                         (find-symbol "CASE-RAISE-CODE" "CL-XML-VOCABULARIES/TEST")))
        (itemised 0))
    (setf *pending-cases* '())
    (flet ((text (s n)
             ;; as the stream writes it (GATE-RESULTS's XML-SAFE)
             (and s (or (%gate-results "XML-SAFE" s n) s))))
      (loop for (corpus set records values) in pending
            for digests = (and values digest (fboundp digest)
                               (mapcar (lambda (v) (cons (first v) (funcall digest (second v) (third v))))
                                       values))
            ;; a record whose code is the CONDITION its case ended in (a
            ;; driver whose suite names no codes, its raises; internal record of 2026-12-01):
            ;; its code as the harness's CASE-RAISE-CODE names it, here,
            ;; outside the set
            for coded = (if (and raise-code (fboundp raise-code)
                                 (some (lambda (r) (and (consp r) (typep (third r) 'condition))) records))
                            (mapcar (lambda (r)
                                      (if (and (consp r) (typep (third r) 'condition))
                                          (list* (first r) (second r) (funcall raise-code (third r))
                                                 (nthcdr 3 r))
                                          r))
                                    records)
                            records)
            for classed = (let ((classed (if (and classify (fboundp classify))
                                             (funcall classify corpus set coded)
                                             coded)))
                            (if digests
                                (mapcar (lambda (r)
                                          (let ((d (and (consp r) (assoc (first r) digests :test #'equal))))
                                            (if d
                                                (destructuring-bind (name outcome &optional code reason class cause) r
                                                  (list name outcome code reason class cause (cdr d)))
                                                r)))
                                        classed)
                                classed))
            do (%gate-results "CASES" corpus set classed)
               (dolist (r classed)
                 ;; a case whose Unicode pack this host has not built is
                 ;; itemised but not a counted skip (internal record of 2026-12-08 slice 3):
                 ;; the drivers count it apart, as not applicable here
                 (when (and (consp r) (member (second r) '(:skipped :refused :excluded))
                            (not (equal (princ-to-string (sixth r)) "unicode-pack-absent")))
                   (incf itemised))
                 (if (stringp r)
                     (push (list nil *gate-started* "gate" nil corpus set r "pass" nil nil nil nil)
                           *gate-case-rows*)
                     (destructuring-bind (name outcome &optional code reason class cause digest) r
                       (let ((reason (and reason (if (symbolp reason) (string-downcase (string reason)) (princ-to-string reason)))))
                         (push (list nil *gate-started* "gate" nil corpus set name
                                     (string-downcase (string outcome)) code
                                     reason
                                     (and class (string-downcase (string class)))
                                     (and cause (princ-to-string cause)))
                               *gate-case-rows*)
                         ;; the case register's row (internal record of 2026-11-29)
                         (unless (and (eq outcome :pass) (null code))
                           (push (list label corpus (text set 400) (text name 400)
                                       (string-downcase (string outcome)) (text code 200)
                                       digest (text reason 400))
                                 *gate-case-register*))))))))
    itemised))

(defun entry-booked (counts)
  "The booked failures a summary entry's COUNTS (pass fail [skip [(:booked
   N)]]) carries, or NIL when its runner books none (%BOOKED; internal record of 2026-11-09)."
  (let ((b (fourth counts)))
    (and (consp b) (eq (first b) :booked) (second b))))

(defvar *suite-skip-itemisation* '()
  "Each outermost suite that ended while a results stream was open, newest
   first, as (LABEL SKIP ITEMISED): SKIP the suite's result's skip (NIL when
   its runner returns none), ITEMISED the records its <cases> wrote with
   outcome skipped, refused or excluded (%FLUSH-PENDING-CASES). Read by the
   qt-skips-itemised suite (SKIP-ITEMISATION-VERDICT; internal record of 2026-11-27, decision
   999); RUN-ALL's stream opening empties it.")

(defun results-suite-end (result seconds error &optional label)
  "RESULT is the runner's values as a list, (pass fail [skip]) — anything
   that is not a count is written as 0, as SUMMARISE-SUITE reads it. LABEL,
   the suite's, keys its row of *SUITE-SKIP-ITEMISATION*."
  (when (zerop (decf *results-suite-depth*))
    (let ((itemised (%flush-pending-cases label)))
      ;; the suite's skip beside what its stream itemised (decision of 2026-11-27)
      (when (and label (%gate-results "RESULTS-ENABLED-P"))
        (push (list label (let ((s (nth 2 result))) (and (integerp s) s)) itemised)
              *suite-skip-itemisation*)))
    (flet ((count-at (n) (let ((v (nth n result))) (if (integerp v) v 0))))
      (%gate-results "END-SUITE" (count-at 0) (count-at 1)
                     :skip (let ((s (nth 2 result))) (and (integerp s) s))
                     :booked (entry-booked result)
                     :seconds seconds :error error))))

(defparameter +skip-itemised-suites+
  '("qt3-implemented" "qt3-xquery-band-booked" "qt3-misc-band" "qt4-gate" "qt4-31-band")
  "The suites whose result's skip must equal the skips their results stream
   itemises, case by case (decision of 2026-11-27, internal record of 2026-11-27): the QT runners' —
   qt3-misc-band since decision of 2026-11-27 and qt4-31-band since decision of 2026-11-27
   (internal record of 2026-11-28). All run in qt-skips-itemised's own block and shard, so one
   that did not end in the stream is red. Judged by SKIP-ITEMISATION-VERDICT,
   the qt-skips-itemised suite.")

(defparameter +skip-itemised-elsewhere+
  '("xslt30-conformance" "xslt30-10-band" "xslt40-30-band" "xslt40-regex20-band")
  "The suites judged as +SKIP-ITEMISED-SUITES+ are, but only when they ended
   in this stream: they run in other shards (xslt30, xslt40) than
   qt-skips-itemised's, so a sharded gate's qt3 image never holds them, and
   in a whole gate they end before it. xslt30-conformance since decision
   1009, the XSLT 4.0 version bands since decision of 2026-11-27 (internal record of 2026-11-28), the
   XSLT 1.0 band, in the xslt30 shard, since decision of 2026-11-29 (internal record of 2026-11-29).")

(defun skip-itemisation-verdict (&key (rows *suite-skip-itemisation*)
                                      (suites +skip-itemised-suites+)
                                      (elsewhere +skip-itemised-elsewhere+)
                                      (stream *standard-output*)
                                      (open (%gate-results "RESULTS-ENABLED-P")))
  "The qt-skips-itemised suite (decision of 2026-11-27, internal record of 2026-11-27): for each of SUITES,
   its result's skip against the records its <cases> itemised with outcome
   skipped, refused or excluded (ROWS, *SUITE-SKIP-ITEMISATION*'s shape).
   (VALUES PASS FAIL SKIP): a PASS per suite whose counts agree; a FAIL per
   suite whose counts differ, whose result carries no skip, or which did not
   end in this stream — each printed. Each of ELSEWHERE is judged the same
   way when it ended in this stream, and said and not judged when it did
   not (another shard's; internal record of 2026-11-28, decision of 2026-11-27). With no results stream
   OPEN nothing is itemised and nothing can be compared: (values 0 0 1),
   said so, neither a pass nor a fail."
  (unless open
    (format stream "~&  qt-skips-itemised: no results stream in this run — nothing itemised, not judged~%")
    (return-from skip-itemisation-verdict (values 0 0 1)))
  (let ((pass 0) (fail 0))
    (dolist (suite (append suites elsewhere))
      (let ((row (assoc suite rows :test #'string=)))
        (destructuring-bind (&optional skip itemised) (rest row)
          (cond ((and (null row) (member suite elsewhere :test #'string=))
                 (format stream "~&  -  ~a: not in this run (another shard's) — not judged~%" suite))
                ((null row)
                 (format stream "~&  x  ~a: did not end in this stream — its skips not judged~%" suite)
                 (incf fail))
                ((not (eql skip itemised))
                 (format stream "~&  x  ~a: result skip ~a, stream itemises ~d — ~
                                 every skip counted is a <case> with its reason~%"
                         suite (or skip "none") itemised)
                 (incf fail))
                (t (format stream "~&  +  ~a: skip ~d, itemised ~d~%" suite skip itemised)
                   (incf pass))))))
    (values pass fail 0)))

(defun %case-register-verdict (&key xslt30)
  "The suites `case-register-xslt30' (XSLT30 true: the XSLT 3.0 suites'
   rows) and `case-register' (every other suite's): this gate's
   *GATE-CASE-REGISTER* rows, and the suites that ended in its results
   stream (*SUITE-SKIP-ITEMISATION*'s labels), judged by
   test/case-register.lisp's RUN-CASE-REGISTER against the tracked register
   (internal record of 2026-11-29, decision of 2026-11-29). (values PASS FAIL SKIP)."
  (let ((runner (find-symbol "RUN-CASE-REGISTER" "CL-XML-VOCABULARIES/TEST"))
        (xslt30-suites (symbol-value (find-symbol "+CASE-REGISTER-XSLT30-SUITES+"
                                                  "CL-XML-VOCABULARIES/TEST"))))
    (funcall runner
             :observed *gate-case-register*
             :suites (and (%gate-results "RESULTS-ENABLED-P")
                          (mapcar #'first *suite-skip-itemisation*))
             (if xslt30 :only :except) xslt30-suites)))

(defun qt3-run-cases (&key (rows *gate-case-rows*)
                           (open (%gate-results "RESULTS-ENABLED-P")))
  "The cases this gate's QT3 suites ran, as a hash table on (SET . CASE) of
   every corpus qt3 row of ROWS (*GATE-CASE-ROWS*' shape) with outcome pass
   or fail — what qt4-31-band judges its candidates against, so that a QT3
   twin its list does not name is red (decision of 2026-11-28, internal record of 2026-11-29). NIL when no
   results stream is OPEN: no rows were kept, and nothing can be judged."
  (when open
    (let ((run (make-hash-table :test #'equal)))
      (dolist (r rows run)
        (destructuring-bind (commit started kind suite corpus set case outcome &rest more) r
          (declare (ignore commit started kind suite more))
          (when (and (equal corpus "qt3") (member outcome '("pass" "fail") :test #'equal))
            (setf (gethash (cons set case) run) t)))))))

(defun results-summary-entry (entry)
  "A summary ENTRY (LABEL pass fail [skip]) that never went through
   RUN-SUITE-FN — a fallback pushed when a suite could not load, say — is
   written now, live=\"false\", so the stream holds every suite the
   summary counts."
  (destructuring-bind (label &rest counts) entry
    (unless (%gate-results "SUITE-EMITTED-P" label)
      (%gate-results "START-SUITE" label)
      (results-suite-end-now counts))))

(defun results-suite-end-now (counts)
  (flet ((count-at (n) (let ((v (nth n counts))) (if (integerp v) v 0))))
    (%gate-results "END-SUITE" (count-at 0) (count-at 1)
                   :skip (let ((s (nth 2 counts))) (and (integerp s) s))
                   :booked (entry-booked counts))))

(defun call-with-gate-results (file thunk)
  "Open the results stream on FILE around THUNK (a RUN-ALL without
   :RESULTS-FILE): the <gate> element first, THUNK's (values pass fail
   skip) as <total> last, the file closed and the check observer detached
   on every exit. A gate that dies inside THUNK leaves a <gate> with no
   <total> — the grammar's way of saying it did not finish."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (load-without-reload:load-without-reload "cl-xml-vocabularies/dom")
    (load (merge-pathnames "tools/gate-results.lisp" root))
    (let ((results-var (find-symbol "*RESULTS*" "GATE-RESULTS"))
          (results (funcall (find-symbol "OPEN-RESULTS" "GATE-RESULTS")
                            (merge-pathnames file))))
      (progv (list results-var) (list results)
        (unwind-protect
             (progn
               ;; this gate's rows and start, for its lower limit (T6)
               (setf *gate-case-rows* '()
                     *gate-case-register* '()
                     *suite-skip-itemisation* '()
                     *gate-started* (funcall (find-symbol "TIMESTAMP" "GATE-RESULTS")))
               (%gate-results "START-GATE"
                              :commit (ignore-errors
                                       (string-trim '(#\Newline)
                                                    (uiop:run-program (list "git" "-C" (namestring root)
                                                                            "rev-parse" "HEAD")
                                                                      :output :string)))
                              :host (machine-instance)
                              :lisp (format nil "~a ~a" (lisp-implementation-type)
                                            (lisp-implementation-version)))
               (multiple-value-bind (pass fail skip booked) (funcall thunk)
                 (%gate-results "TOTAL" (or pass 0) (or fail 0) (or skip 0) :booked booked)
                 (values pass fail skip booked)))
          (%attach-check-observer nil)
          (funcall (find-symbol "CLOSE-RESULTS" "GATE-RESULTS")))))))

(defvar *shard-labels* nil
  "NIL for a whole gate. Under RUN-ALL's :SHARD, the suite labels this shard
   runs (tools/gate-shards.lisp SHARD-LABELS): RUN-SUITE-FN skips any other
   label WITHOUT calling its runner, and RUN-ALL drops those entries before
   the summary — so every system and file still loads (the packages a late
   suite such as crap-cc-ratchet sees are the whole gate's), but only this
   shard's suites run. Defined above RUN-SUITE-FN, which reads it, and RUN-ALL,
   which binds it: a binding compiled before the defvar would be lexical.")

(defvar *land-time-labels* nil
  "NIL under a :SHARD (the shard's labels govern, the land shard's included).
   For a whole BLOCKING gate, RUN-ALL binds it to the LAND-TIME labels
   (tools/gate-shards.lisp LAND-TIME-LABELS; internal record of 2026-11-18, decision of 2026-11-18): the
   process-artefact suites, run once at landing by tools/land-shard.sh.
   RUN-SUITE-FN skips each WITHOUT calling its runner, answering (LABEL
   :LAND-TIME), so the roster still sees it present; RUN-ALL drops those
   entries before TOTAL and says how many it left to landing.")

(defvar *swallowed* :off
  "The errors that escaped a LOAD of this file's while RUN-ALL ran, newest
   first, each (TEXT FILE): the condition's type and text on one line, and
   the file the LOAD was given. :OFF outside RUN-ALL. Kept by LOAD (this
   package's, through %NOTE-SWALLOWED), read by REPORT-UNREPORTED
   (internal record of 2026-11-21, decision of 2026-11-15; internal record of 2026-11-20's R3). RUN-ALL's guarded loads — 125
   of the one shape (handler-case (load F) (error () nil)) — swallow what
   they catch, and a label whose load signalled then reports nothing; this
   is how the line that fails it says what was swallowed. Observed, never
   judged here: the failure is the missing label's.")

(defparameter +swallowed-cap+ 500
  "How many errors *SWALLOWED* keeps, each text cut to 500 characters:
   room for every one of RUN-ALL's guarded loads to fail several times,
   bounded so a load retried in a loop cannot grow it.")

(defun %note-swallowed (condition file)
  "Keep CONDITION, an error about to escape a LOAD of FILE, in *SWALLOWED*
   while RUN-ALL runs (internal record of 2026-11-21, decision of 2026-11-15)."
  (when (and (listp *swallowed*) (< (length *swallowed*) +swallowed-cap+))
    (push (list (let ((text (or (ignore-errors
                                 (format nil "~(~s~): ~a" (type-of condition)
                                         (substitute #\Space #\Newline (princ-to-string condition))))
                                (format nil "~(~s~)" (type-of condition)))))
                  (subseq text 0 (min 500 (length text))))
                (ignore-errors (namestring file)))
          *swallowed*)))

(defun load (file &rest options)
  "CL:LOAD of FILE with OPTIONS, an error ESCAPING it noted first
   (%NOTE-SWALLOWED) and then let go on, unhandled, to whatever guards the
   call. The package shadows CL:LOAD with this, so each of RUN-ALL's 125
   (handler-case (load F) (error () nil)) and 4 (ignore-errors (load F))
   reaches it unchanged (internal record of 2026-11-21, decision of 2026-11-15). It sees only what
   escapes: an error a handler inside the load handles — ASDF's and the
   compiler's own probing, 5,000 of them in one cold image at internal record of 2026-11-21 S2,
   seen by a *BREAK-ON-SIGNALS* observer tried first — is handled before
   this handler, the outermost inside the load, is asked."
  (handler-bind ((error (lambda (condition) (%note-swallowed condition file))))
    (apply #'cl:load file options)))

(defparameter +suite-scoped-caches+
  '(("SPEC-QUERIES" "*DOCUMENTS*"
     "the parsed spec documents (tools/spec-queries.lisp SPEC-DOCUMENT): 418 MB after citation-targets alone, 416 after docstring-records alone, 113 after commit-reasons alone")
    ("CL-XML-VOCABULARIES/SPEC-PROSE" "*STRIPPED-CACHE*"
     "the specs' stripped text (tools/spec-prose.lisp STRIPPED-TEXT): 67 MB after spec-queries alone")
    ("CODE-DOCUMENT" "*DOCUMENTS*"
     "the projected source files (tools/code-document.lisp): 19 MB after code-document alone")
    ("SPEC-LINKS" "*DOCUMENTS*"
     "the raw spec copies a quote is checked against (tools/spec-links.lisp DOCUMENT): with *TEXTS* and *IDS*, 165 MB after decisions-register alone, past this list's other tables (i419, 2026-12-06)")
    ("SPEC-LINKS" "*TEXTS*"
     "the string-values read from those copies (tools/spec-links.lisp TEXTS): counted with *DOCUMENTS*")
    ("SPEC-LINKS" "*IDS*"
     "the id index of those copies (tools/spec-links.lisp UNIQUE-ID): counted with *DOCUMENTS*"))
  "Tool memo tables that live for ONE suite: SUITE-BOUNDARY empties each after
   every outermost suite, so what a suite parsed dies with it. Each entry is
   (PACKAGE SYMBOL WHY), WHY the figure that put it here — measured by
   internal record of 2026-11-06 S1 in a cold image per suite, a full GC after it. A suite reads
   these through a memo that is right within the suite and was never meant
   to outlive it; across suites it cost the gate 946 MB retained at
   xslt40-gate's start (2026-11-06), whose heap the i59 gate exhausted. A
   table whose package is not loaded, or whose symbol is unbound, is
   skipped. A table one suite builds for the next is NOT one of these
   (CODE-GRAPH's, reused by code-document): clearing it costs a rebuild.")

(defun clear-suite-scoped-caches (&optional (caches +suite-scoped-caches+))
  "Empty each hash table CACHES names ((PACKAGE SYMBOL . WHY) …); returns
   how many entries were dropped. A name that does not resolve to a bound
   hash table is skipped."
  (loop for (package name) in caches
        for symbol = (let ((p (find-package package))) (and p (find-symbol name p)))
        for table = (and symbol (boundp symbol) (symbol-value symbol))
        when (hash-table-p table)
          sum (prog1 (hash-table-count table) (clrhash table))))

(defvar *suite-retained* nil
  "NOTE-SUITE-RETAINED's readings, newest first: (LABEL RETAINED GROWTH PEAK),
   bytes. RUN-ALL binds it, seeded with (NIL usage-at-start 0 NIL), so the
   first suite's GROWTH counts from the gate's start.")

(defun %watched-suite-call (label fn)
  "FN's values as a list, FN called inside the harness's reload watch
   (CALL-WATCHING-RELOADS, test/harness.lisp; internal record of 2026-11-27, decision of 2026-11-27)
   when the harness is loaded, else bare. A run that loaded again a system
   loaded when it began is red: one failed check, `XR1 (LABEL) the run
   loaded no system it had loaded before it began', its value the systems'
   names — printed, in the results stream, and one more fail in the list
   returned. A run that reloaded nothing adds no check, so its counts are
   its runner's."
  (let* ((package (find-package "CL-XML-VOCABULARIES/TEST"))
         (watch (and package (find-symbol "CALL-WATCHING-RELOADS" package))))
    (if (not (and watch (fboundp watch)))
        (multiple-value-list (funcall fn))
        (multiple-value-bind (reloaded result) (funcall watch fn)
          (if (null reloaded)
              result
              (let ((name (format nil "XR1 (~a) the run loaded no system it had loaded before it began" label)))
                (format t "~&  x  ~a~%     expected: NIL~%     got:      ~s~%" name reloaded)
                (results-check-observer name nil nil reloaded)
                (if (and (integerp (first result)) (integerp (second result)))
                    (list* (first result) (1+ (second result)) (cddr result))
                    (list 0 1))))))))

(defun run-suite-fn (label fn)
  "Call FN as a thunk, capturing the multiple-value result.
   Returns (LABEL pass fail skip-or-nil). When the runner raises
   an unhandled condition mid-run, we record the partial count
   if the runner's pass/fail counters are accessible to us
   (most runners use *pass* / *fail* dynvars within the package),
   else conservative (0 pass, 1 fail). The crash itself is
   surfaced so the user can see WHICH suite is unhealthy, not
   just that the total has a fail."
  (when (and *shard-labels* (not (member label *shard-labels* :test #'string=)))
    (return-from run-suite-fn (list label :not-this-shard)))
  (when (member label *land-time-labels* :test #'string=)
    (return-from run-suite-fn (list label :land-time)))
  (let ((start (get-internal-real-time))
        ;; only the outermost suite has a boundary (SUITE-BOUNDARY): a part
        ;; of a runner run through here is its suite's business
        (outermost (zerop *results-suite-depth*)))
    ;; the reload census: a system loaded again by RUN-ALL's own loads
    ;; since the last suite (internal record of 2026-11-13, decision of 2026-11-12)
    (when outermost
      (handler-case (note-system-reloads (format nil "before ~a" label))
        (error (e) (format t "~&  [~A: reload census failed — ~A]~%" label e))))
    (results-suite-start label)
    ;; the peak sampler charges what it reads from here to LABEL (afl-fa FA0)
    (note-peak-suite label)
    (flet ((record (&optional result error)
             ;; Recorded on BOTH exits. A suite that dies mid-run is
             ;; the one most likely to be pathologically slow, so
             ;; timing only the happy path would hide the case worth
             ;; seeing.
             (let ((seconds (/ (float (- (get-internal-real-time) start))
                               internal-time-units-per-second)))
               (push (cons label seconds) *suite-times*)
               (results-suite-end result seconds error label))
             ;; internal record of 2026-11-06: the suite's scoped caches emptied, and what it
             ;; left behind printed — on both exits, a dying suite's tables
             ;; being no less retained
             (when outermost
               (suite-boundary label))))
      (handler-case
          ;; an outermost suite runs inside the reload watch: red when it
          ;; loaded again a system it had loaded (internal record of 2026-11-27, decision of 2026-11-27)
          (let ((result (if outermost
                            (%watched-suite-call label fn)
                            (multiple-value-list (funcall fn)))))
            (record result)
            (cons label result))
        ;; Any SERIOUS-CONDITION, not only an ERROR (internal record of 2026-12-16, internal record of 2026-12-15 R3):
        ;; DOM:SYSTEM-IDENTIFIER-UNBASED is serious and not an error BY
        ;; DESIGN (it passes the parse's error-to-fallback handlers), and
        ;; unhandled it ended the whole gate image on Windows — every later
        ;; suite of the block unrun. It is this suite's failure, named, on
        ;; every system. An interactive interrupt still stops the run.
        ((and serious-condition (not sb-sys:interactive-interrupt)) (c)
          (record '(0 1) c)
          ;; The condition WHOLE, its lines folded into this one (internal record of 2026-11-15,
          ;; decision of 2026-11-14). It was cut to 80 characters, and on this
          ;; Intel's temporary path that cut fell inside cxv-PID: `Can't
          ;; create directory …/T/cxv-7457]' read as the process directory
          ;; refusing a subdirectory, when the message went on to name the
          ;; subdirectory and `a file with the same name already exists'.
          (format t "~&  [~A: runner errored mid-run — ~A]~%"
                  label
                  (substitute #\Space #\Newline (princ-to-string c)))
          (list label 0 1 nil))))))

;;; A CHILD'S EXIT (internal record of 2026-11-15). SBCL 2.6.9's PROCESS-WAIT sleeps in
;;; SERVE-ALL-EVENTS until SBCL's SIGCHLD handler reaps the child and wakes
;;; it, and looks for itself only every 10 s. SaxonC's MAKE-PROCESSOR (its
;;; GraalVM isolate) sets SIGCHLD to SIG_DFL, so after saxon-differential —
;;; and every suite that makes a Saxon processor — each child the gate starts
;;; cost ten seconds; with a scratch per child (one `cp' per root) that hung
;;; the i121a gate in gate-results. RESTORE-SIGCHLD-HANDLER puts SBCL's
;;; handler back: at every outermost suite's boundary (SUITE-BOUNDARY), and
;;; before every child the one owner starts (CALL-WITH-CHILD-FASL-SCRATCH).
;;; And every form that makes a Saxon processor puts it back itself, right
;;; after MAKE-PROCESSOR (decision of 2026-11-15, internal record of 2026-11-16: SAXON-AVAILABLE-P in
;;; tools/saxon-differential.lisp, SAXON-READY-P in saxon-real-workload and
;;; xt-speedo), so a child in the same suite is quick and the boundary finds
;;; nothing to restore; test/gate-results-tests.lisp's SAXON-PROCESSOR-CELLS.
(defun %sigchld-disposition ()
  "SIGCHLD's handler as sigaction(2) reports it — the first word of a struct
   sigaction, on Darwin and Linux alike: 0 is SIG_DFL, 1 SIG_IGN, any other
   an address.

   The buffer is 256 bytes, larger than every struct sigaction this runs
   against: Darwin's is 16, glibc's on x86-64 152 (its 128-byte sa_mask).
   It was 64 until 2026-12-01, so on Linux sigaction(2) wrote 88 bytes
   past it and every the x86-64 Linux machine image faulted at its first suite boundary
   (internal record of 2026-12-01 R1, decision of 2026-12-01).

   On Windows, which has no SIGCHLD (a process's exit is no signal there),
   NIL: the form below is not read there (internal record of 2026-12-15), so this file reads on
   SBCL for Windows, whose SB-UNIX has no SIGCHLD."
  #+win32 nil
  #-win32
  (sb-alien:with-alien ((action (array (sb-alien:unsigned 8) 256)))
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "sigaction" (function sb-alien:int sb-alien:int
                                                  sb-sys:system-area-pointer
                                                  sb-sys:system-area-pointer))
     sb-unix:sigchld (sb-sys:int-sap 0) (sb-alien:alien-sap action))
    (sb-sys:sap-ref-word (sb-alien:alien-sap action) 0)))

(defun restore-sigchld-handler ()
  "Install SBCL's own SIGCHLD handler (SB-UNIX::SIGCHLD-HANDLER, as SBCL
   does at start), whatever replaced it. Returns the disposition it replaced
   (%SIGCHLD-DISPOSITION's number) when that was not SBCL's, else NIL.
   On Windows NIL, touching nothing: there is no SIGCHLD to restore, and a
   child's exit is waited for by HARNESS-OS:WAIT-FOR-PROCESS (internal record of 2026-12-15)."
  #+win32 nil
  #-win32
  (let ((before (%sigchld-disposition)))
    (sb-sys:enable-interrupt sb-unix:sigchld #'sb-unix::sigchld-handler)
    (and (/= before (%sigchld-disposition)) before)))

;;; A CHILD'S FASLS (decision of 2026-11-09, internal record of 2026-11-14). Every SBCL the gate starts
;;; compiles into a scratch FASL translation of its own, made here and only
;;; here: CALL-WITH-CHILD-FASL-SCRATCH. A child that shared the parent's
;;; cache wrote where the parent had loaded from whenever it found a FASL
;;; stale or forced a load — guard 49's forced heddle reloaded 19 systems in
;;; every gate (internal record of 2026-11-13) — and four children of a cold gate wrote 162
;;; FASLs there (internal record of 2026-11-14 S1). test/gate-results-tests.lisp's
;;; CHILD-SCRATCH-CELLS hold every launcher in tools/ and test/ to it.
(defun %child-fasl-roots ()
  "The source directories of every system this image has loaded (its
   LOAD-OP time a real number), as ASDF names them, outermost first and
   each nested one left out: it is copied with the directory around it."
  (let ((roots '())
        (op (asdf:make-operation 'asdf:load-op)))
    (asdf:map-systems
     (lambda (system)
       (let ((directory (and (realp (asdf::component-operation-time op system))
                             (ignore-errors (asdf:system-source-directory system)))))
         (when directory
           (pushnew (namestring directory) roots :test #'string=)))))
    (let ((kept '()))
      (dolist (root (sort roots #'< :key #'length) (nreverse kept))
        (unless (some (lambda (k) (eql 0 (search k root))) kept)
          (push root kept))))))

(defun %child-fasl-path (scratch directory)
  "Where a child whose translation is (\"/\" SCRATCH) puts the FASLs of the
   absolute DIRECTORY: SCRATCH followed by DIRECTORY's path, as a string. A
   drive's colon is left out (internal record of 2026-12-15): C:/x/ is SCRATCH's C/x/, as the
   child's drive translation (CHILD-FASL-ENVIRONMENT) sends it — a directory
   named \"C:\" is refused on Windows."
  (let ((relative (string-left-trim "/" (namestring directory))))
    (concatenate 'string (namestring scratch)
                 (if (and (> (length relative) 1) (char= (char relative 1) #\:) (alpha-char-p (char relative 0)))
                     (concatenate 'string (subseq relative 0 1) (subseq relative 2))
                     relative))))

(defun %clone-tree (from to)
  "Clone the directory tree FROM to TO (which must not exist yet) in THIS
   process by clonefile(2) — APFS shares the blocks, and every file keeps
   its write date, as `cp -c -R -p' — with no launch (decision of 2026-11-15,
   internal record of 2026-11-16). NIL, and nothing left at TO, where the system has no
   clonefile (it is looked up at run time, so no undefined alien on Linux)
   or the clone fails (a file system without clones, another volume)."
  (let ((address (sb-sys:find-foreign-symbol-address "clonefile")))
    (or (and address
             ;; CLONE_NOFOLLOW (1): a link is cloned as a link, as cp -R does
             (zerop (sb-alien:alien-funcall
                     (sb-alien:sap-alien (sb-sys:int-sap address)
                                         (function sb-alien:int sb-alien:c-string sb-alien:c-string
                                                   (sb-alien:unsigned 32)))
                     from to 1)))
        (let ((there (probe-file to)))
          (when there
            (uiop:delete-directory-tree (uiop:ensure-directory-pathname there) :validate t))
          nil))))

(defun child-fasl-scratch (&key cold)
  "A fresh directory, child-fasl-<pid>-<n>/ under this process's temporary
   directory, for ONE child SBCL's FASLs (CHILD-FASL-ENVIRONMENT points its
   ASDF there for every source path), SEEDED with this image's: for each
   loaded system's source directory (%CHILD-FASL-ROOTS), the directory ASDF
   translates it to here, copied — an APFS clone made in this process
   (%CLONE-TREE), and every root no clone could seed copied by ONE launch
   for them all (cp -c, a plain copy where the file system has none), so a
   child costs at most one launch to seed, not one per root (decision of 2026-11-15,
   internal record of 2026-11-16) — write dates kept, so the child judges each FASL as this
   image does and starts warm. Since internal record of 2026-12-15 no launch at all: what no
   clone seeded is copied in Lisp (HARNESS-OS:COPY-TREE, cp -R -p's
   behaviour, dates and modes kept). A directory ASDF does not
   translate (compiled in place) is not copied. COLD names directories whose
   FASLs are left out: the child compiles them cold, into the scratch
   (guard 49's heddle, cold-compile-guard's tree). A system the parent never
   loaded is compiled cold by the child, into the scratch."
  (let* ((scratch (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "child-fasl-~d-~d/" (sb-unix:unix-getpid)
                                            (random 1000000000 (make-random-state t)))
                                    (uiop:temporary-directory))))
         ;; by truename, as ASDF names a source directory (/var is
         ;; /private/var on macOS)
         (cold (mapcar (lambda (d)
                         (let ((d (uiop:ensure-directory-pathname d)))
                           (namestring (or (probe-file d) d))))
                       cold)))
    (when (probe-file scratch)
      (uiop:delete-directory-tree scratch :validate t))
    (ensure-directories-exist scratch)
    (let ((uncloned '()))
      (dolist (root (%child-fasl-roots))
        (let ((from (string-right-trim "/" (namestring (asdf:apply-output-translations root))))
              (to (string-right-trim "/" (%child-fasl-path scratch root))))
          (unless (or (string= from (string-right-trim "/" root))
                      (some (lambda (c) (eql 0 (search c root))) cold)
                      (not (probe-file from)))
            (ensure-directories-exist (uiop:pathname-directory-pathname to))
            (unless (%clone-tree from to)
              (push to uncloned)
              (push from uncloned)))))
      ;; what no clone seeded, copied here, in Lisp (internal record of 2026-12-15: it was ONE
      ;; launch of sh running cp -R -p for them all, decision of 2026-11-15), write
      ;; dates and modes kept; a root that cannot be copied is left out, as
      ;; the shell loop's failures were
      (loop for (from to) on uncloned by #'cddr
            do (handler-case (harness-os:copy-tree from to)
                 (error () (ignore-errors (harness-os:delete-tree to))))))
    ;; a cold directory inside a copied root: its FASLs go again
    (dolist (c cold)
      (let ((there (uiop:ensure-directory-pathname (%child-fasl-path scratch c))))
        (when (probe-file there)
          (uiop:delete-directory-tree there :validate t))))
    scratch))

(defun child-fasl-environment (scratch &optional (environment (sb-ext:posix-environ)))
  "ENVIRONMENT (NAME=VALUE strings) with ASDF_OUTPUT_TRANSLATIONS sending
   every FASL a child compiles to SCRATCH, the inherited configuration
   ignored. An environment variable, not a form the child evaluates: ASDF
   reads it before the child's first compile — Quicklisp's setup.lisp's
   included — and the child's own children inherit it. A child that sets
   CL_XML_VOCABULARIES_DEV_RECORDS gets the dev-records cache instead, by
   cl-xml-vocabularies.asd's own rule, which a release gate never loads
   from. On Windows, where a path begins with its drive, one translation per
   drive of this image's systems and the scratch's own, C:/ to SCRATCH's C/
   (%CHILD-FASL-PATH's layout; internal record of 2026-12-15)."
  (cons (let ((*print-pretty* nil))
          (format nil "ASDF_OUTPUT_TRANSLATIONS=(:output-translations ~{(~s ~s) ~}:ignore-inherited-configuration)"
                  (if (member :win32 *features*)
                      (loop for drive in (remove-duplicates
                                          (remove nil (mapcar (lambda (p) (pathname-device (pathname p)))
                                                              (cons (namestring scratch) (%child-fasl-roots))))
                                          :test #'string-equal)
                            append (list (format nil "~a:/" drive)
                                         (namestring (uiop:ensure-directory-pathname
                                                      (merge-pathnames (format nil "~a/" drive) scratch)))))
                      (list "/" (namestring scratch)))))
        (remove-if (lambda (v) (eql 0 (search "ASDF_OUTPUT_TRANSLATIONS=" v))) environment)))

(defun call-with-child-fasl-scratch (function &key cold)
  "THE ONE OWNER of a child SBCL's FASL translation (decision of 2026-11-09,
   internal record of 2026-11-14): call FUNCTION with the environment the child is to run in and
   the scratch directory its FASLs go to (CHILD-FASL-SCRATCH, COLD as there;
   CHILD-FASL-ENVIRONMENT), the scratch removed after, on either exit. Every
   place in tools/ and test/ that starts an SBCL runs it inside this, with
   that environment — never in the parent's, whose FASL cache the parent
   loaded from. SBCL's SIGCHLD handler is put back first
   (RESTORE-SIGCHLD-HANDLER, internal record of 2026-11-15): the scratch's seeding and the child
   each wait on a process, and a suite may have made a Saxon processor
   since its last boundary."
  (restore-sigchld-handler)
  (let ((scratch (child-fasl-scratch :cold cold)))
    (unwind-protect (funcall function (child-fasl-environment scratch) scratch)
      (ignore-errors (uiop:delete-directory-tree scratch :validate t)))))

(defun %child-command (test-file package systems &key (entry "RUN") args prelude case-sets)
  "The argv of a CHILD SBCL that runs (ENTRY ARGS…) of PACKAGE, exported by
   TEST-FILE, and prints its values as one `CHILD-RESULT (…)' line — the
   one shape RUN-SUITE-IN-CHILD and RUN-SUITE-IN-CHILD-RETRYING read back.
   Pinned WITHOUT a hard-coded path: this checkout's source directory, as
   ASDF resolved it here, heads the child's source registry, and the
   child inherits this process's environment (CL_SOURCE_REGISTRY
   included); the parent's dynamic-space size; Quicklisp; SYSTEMS loaded
   quietly. ARGS are literal (keywords, numbers, strings, lists of them).
   PRELUDE, a form as a string, runs just before ENTRY — the seam the
   runtime-crash falsifications inject a death through. CASE-SETS true (its
   runner's parent has a case observer, %PARENT-CASE-OBSERVER-P): ENTRY runs
   inside the harness's CALL-COLLECTING-CASE-SETS when the child has the
   harness, and its answer carries the sets its suite collected
   (%CHILD-CASE-SETS; internal record of 2026-12-07); NIL, the form is the base's, byte for
   byte. The argv only: its
   two runners start it inside CALL-WITH-CHILD-FASL-SCRATCH, with that
   environment (decision of 2026-11-09, internal record of 2026-11-14).

   THE CHILD'S OWN PEAK (decision of 2026-11-12, internal record of 2026-11-12): a thread in the child
   reads its SB-KERNEL:DYNAMIC-USAGE every %CHILD-PEAK-INTERVAL seconds
   from its first form to its result — its systems' load and ENTRY — and
   the child prints the largest as `CHILD-PEAK BYTES HEAP-BYTES' just
   before CHILD-RESULT, for NOTE-CHILD-PEAK to read back."
  (let* ((root (namestring (asdf:system-source-directory :cl-xml-vocabularies)))
         (ql (or (probe-file (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
                 (and (find-package "QUICKLISP") (find-symbol "*QUICKLISP-HOME*" "QUICKLISP")
                      (probe-file (merge-pathnames "setup.lisp" (symbol-value (find-symbol "*QUICKLISP-HOME*" "QUICKLISP")))))))
         (form (let* ((*package* (find-package "KEYWORD"))
                      (call (format nil "(multiple-value-list (apply (find-symbol ~s ~s) '~s))"
                                    entry package args))
                      ;; with CASE-SETS, ENTRY inside the harness's collector
                      ;; when the child has the harness (internal record of 2026-12-07)
                      (values-form (if case-sets
                                       (format nil "(let ((collect (and (find-package ~s) (find-symbol ~s ~s)))) (if (and collect (fboundp collect)) (funcall collect (lambda () ~a)) ~a))"
                                               "CL-XML-VOCABULARIES/TEST" "CALL-COLLECTING-CASE-SETS"
                                               "CL-XML-VOCABULARIES/TEST" call call)
                                       call)))
                 (format nil "(progn (asdf:initialize-source-registry '(:source-registry (:directory ~s) :inherit-configuration)) (let* ((peak (sb-kernel:dynamic-usage)) (stop nil) (sampler (sb-thread:make-thread (lambda () (loop until stop do (setf peak (max peak (sb-kernel:dynamic-usage))) (sleep ~a))) :name \"child peak sampler\"))) (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream))) (ql:quickload '~s :silent t)) (load ~s) ~@[~a ~](let ((values ~a) (*print-pretty* nil)) (setf stop t) (sb-thread:join-thread sampler :default nil) (format t \"~~&CHILD-PEAK ~~d ~~d~~%\" (max peak (sb-kernel:dynamic-usage)) (sb-ext:dynamic-space-size)) (format t \"~~&CHILD-RESULT ~~s~~%\" values))))"
                         root (%child-peak-interval) systems (namestring (merge-pathnames test-file root)) prelude
                         values-form))))
    (list* (namestring sb-ext:*runtime-pathname*)
           "--noinform"
           "--dynamic-space-size" (princ-to-string (round (sb-ext:dynamic-space-size) (* 1024 1024)))
           "--non-interactive"
           (append (and ql (list "--load" (namestring ql)))
                   (list "--eval" form)))))

(defun %child-result (lines)
  "The values a child printed as its last `CHILD-RESULT (…)' line among
   LINES, read back with *READ-EVAL* off, or NIL when it printed none. Read
   in CL-USER, where the child printed it: under KEYWORD, which uses no
   package, a printed NIL read back as :NIL (the x86-64 Linux machine day9 item 00)."
  (let ((result (find-if (lambda (l) (eql 0 (search "CHILD-RESULT " l))) lines :from-end t)))
    (and result
         (let ((*read-eval* nil) (*package* (find-package "CL-USER")))
           (read-from-string result t nil :start (length "CHILD-RESULT "))))))

(defun %child-plist-answer (result)
  "The plist a child's entry answered, when RESULT (the values it printed,
   read back) is exactly ONE proper plist with integer :PASS and :FAIL — the
   shape code-dom-transform's RUN answers, (:PASS P :FAIL F [:SKIP S]
   [:FAILURES ((NAME DETAIL)…)]) — else NIL. Until internal record of 2026-12-07 (decision
   1568; internal record of 2026-12-06 question 5) RUN-SUITE-IN-CHILD-RETRYING read such an
   answer as a death: its first value is not an integer."
  (let ((answer (and (consp result) (null (rest result)) (first result))))
    (and (consp answer)
         (null (cdr (last answer)))
         (evenp (length answer))
         (integerp (getf answer :pass))
         (integerp (getf answer :fail))
         answer)))

(defun %child-counts (result)
  "RESULT as the counts the gate reads: a plist answer (%CHILD-PLIST-ANSWER)
   becomes (PASS FAIL SKIP), SKIP NIL when it names none — the three values
   the gate image's runner for that suite returns, so its summary line reads
   the same in a child (internal record of 2026-12-07); any other RESULT is itself."
  (let ((answer (%child-plist-answer result)))
    (if answer
        (list (getf answer :pass) (getf answer :fail) (getf answer :skip))
        result)))

(defun %parent-case-observer-p ()
  "True when this image's harness has a case observer (test/harness.lisp's
   *CASE-OBSERVER*, attached by RESULTS-SUITE-START unless the suite is one
   of +SUITES-WITHOUT-CASE-OUTCOMES+): a child the runners start then
   collects its suite's case sets for it (%CHILD-COMMAND's CASE-SETS;
   internal record of 2026-12-07). NIL without the harness or a results stream: the child's
   form is the base's."
  (let ((s (and (find-package "CL-XML-VOCABULARIES/TEST")
                (find-symbol "*CASE-OBSERVER*" "CL-XML-VOCABULARIES/TEST"))))
    (and s (boundp s) (symbol-value s) t)))

(defun %child-case-sets (result)
  "(values RESULT' SETS) of a child's RESULT (the values it printed, read
   back): when RESULT is ONE plist carrying :CASE-SETS (the harness's
   CALL-COLLECTING-CASE-SETS), SETS are those sets and RESULT' the answer
   without them — the plist's :VALUES when the entry answered plain values,
   else the entry's own plist in a list — so each runner reads RESULT' as it
   read the base's; any other RESULT is itself, with no sets (internal record of 2026-12-07)."
  (let ((answer (and (consp result) (null (rest result)) (first result))))
    (if (and (consp answer)
             (null (cdr (last answer)))
             (evenp (length answer))
             (getf answer :case-sets))
        (let ((rest (loop for (k v) on answer by #'cddr
                          unless (eq k :case-sets) append (list k v))))
          (values (if (and (= 2 (length rest)) (eq (first rest) :values))
                      (second rest)
                      (list rest))
                  (getf answer :case-sets)))
        (values result nil))))

(defun %replay-child-case-sets (sets)
  "Hand each of a child's case SETS (%CHILD-CASE-SETS) to this image's case
   observer through the harness's REPLAY-CASE-SET — WITH-CASE-RECORDS itself,
   with the set's failing values as *CASE-VALUES* — so the open suite queues
   them exactly as when its suite ran here (internal record of 2026-12-07). Answers how many
   sets were replayed."
  (let ((replay (and sets
                     (find-package "CL-XML-VOCABULARIES/TEST")
                     (find-symbol "REPLAY-CASE-SET" "CL-XML-VOCABULARIES/TEST"))))
    (if (and replay (fboundp replay))
        (progn (dolist (s sets) (apply replay s))
               (length sets))
        0)))

(defun %relay-child-lines (lines)
  "Relay a child's own lines into the gate log (compiler chatter and the
   result and peak lines stay in the child; NOTE-CHILD-PEAK reports the
   peak in the gate's own words)."
  (dolist (l lines)
    (unless (or (eql 0 (search "CHILD-RESULT " l)) (eql 0 (search "CHILD-PEAK " l))
                (eql 0 (search ";" l)))
      (when (plusp (length l)) (write-line l)))))

(defvar *gate-run-id* nil
  "This gate's name in the files it leaves behind: its start time (UTC) and
   process id, made once by GATE-RUN-ID. Defined above its reader.")

(defun gate-run-id ()
  (or *gate-run-id*
      (setf *gate-run-id*
            (multiple-value-bind (s m h day mon yr) (decode-universal-time (get-universal-time) 0)
              (format nil "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d~2,'0dZ-~d"
                      yr mon day h m s (sb-unix:unix-getpid))))))

(defun %process-temporary-directory-name ()
  "The name of this process's own temporary directory: cxv-<pid>."
  (format nil "cxv-~d" (sb-unix:unix-getpid)))

(defun process-temporary-directory-p (&optional (directory (uiop:temporary-directory)))
  "True when DIRECTORY is this process's own temporary directory, the one
   CALL-WITH-PROCESS-TEMPORARY-DIRECTORY makes."
  (equal (car (last (pathname-directory directory)))
         (%process-temporary-directory-name)))

(defun shared-temporary-directory ()
  "The temporary directory every process shares: the one this process's own
   is made in while CALL-WITH-PROCESS-TEMPORARY-DIRECTORY runs, else
   UIOP:TEMPORARY-DIRECTORY. For what must outlive the run."
  (let ((directory (uiop:temporary-directory)))
    (if (process-temporary-directory-p directory)
        (uiop:pathname-parent-directory-pathname directory)
        directory)))

(defun call-with-process-temporary-directory (thunk)
  "Call THUNK with the temporary directory this process's own (decision of 2026-11-10,
   internal record of 2026-11-10): <temporary directory>/cxv-<pid>/, made first and removed
   after, on either exit. Every suite writes its fixtures under
   UIOP:TEMPORARY-DIRECTORY, many under constant names, and two images
   running one suite at once overwrote and deleted each other's (m4-in
   session 3: CLL3 x20, CLL4, element defaults). UIOP answers
   UIOP:*TEMPORARY-DIRECTORY* first, so binding it moves every such site at
   once; TMPDIR is pointed there too for the run, for the sites that read
   it and for the child SBCLs the gate starts, whose UIOP reads it. The
   removal deletes symbolic links, never what they point to. A killed
   image removes nothing, so a directory found already there is a dead
   process's whose pid this one reuses, and is emptied first. Nested, it
   calls THUNK in the directory it is already in."
  (if (process-temporary-directory-p)
      (funcall thunk)
      (let* ((shared (uiop:ensure-directory-pathname (uiop:temporary-directory)))
             (directory (merge-pathnames (format nil "~a/" (%process-temporary-directory-name)) shared))
             (tmpdir (uiop:getenv "TMPDIR")))
        (when (probe-file directory)
          (sb-ext:delete-directory directory :recursive t))
        (ensure-directories-exist directory)
        (unwind-protect
             (let ((uiop:*temporary-directory* directory))
               (setf (uiop:getenv "TMPDIR") (namestring directory))
               (funcall thunk))
          (setf (uiop:getenv "TMPDIR") (or tmpdir (namestring shared)))
          (handler-case (sb-ext:delete-directory directory :recursive t)
            (error (e)
              (format t "~&  [the process temporary directory ~a was not removed: ~a]~%"
                      directory e)))))))

(defun gate-state-directory ()
  "Where the gate leaves evidence: the directory of its results file when
   one is open (tools/play-worktree.sh's per-worktree state directory,
   beside gate.log), else the temporary directory every process shares —
   not this process's own, which is removed when the run ends (internal record of 2026-11-10)."
  (let* ((package (find-package "GATE-RESULTS"))
         (file (and package (funcall (find-symbol "RESULTS-FILE" package)))))
    (if file
        (make-pathname :name nil :type nil :version nil :defaults (merge-pathnames file))
        (shared-temporary-directory))))

(defparameter +child-death-markers+
  '("fatal error encountered in SBCL" "Unhandled " "Heap exhausted" "CORRUPTION WARNING")
  "Line prefixes (after leading space) that name why a child SBCL died: the
   runtime's lose() banner, the debugger-disabled toplevel's report, the
   allocator's. CHILD-DEATH-REPORT quotes the first one found and its next
   line, which carries the message.")

(defun child-death-report (lines)
  "(values FATAL FRAMES) of a dead child's LINES: the first line that names
   a death (+CHILD-DEATH-MARKERS+) and the lines after it up to a blank one,
   at most four, verbatim and joined by ` / ' (lose()'s banner and message;
   the Lisp toplevel's condition, which its thread's printed name splits), or
   NIL; and the first 15 backtrace frames after it (`  N: …', the shape of
   both lose()'s and the Lisp debugger's backtrace)."
  (let* ((at (position-if (lambda (l)
                            (let ((s (string-left-trim " " l)))
                              (some (lambda (m) (eql 0 (search m s))) +child-death-markers+)))
                          lines))
         (fatal (and at (format nil "~{~a~^ / ~}"
                                (loop for l in (nthcdr at lines)
                                      repeat 4
                                      until (zerop (length (string-trim " " l)))
                                      collect (string-trim " " l)))))
         (frames (loop for l in (if at (nthcdr at lines) '())
                       for s = (string-left-trim " " l)
                       when (let ((colon (position #\: s)))
                              (and colon (plusp colon)
                                   (every #'digit-char-p (subseq s 0 colon))))
                         collect l)))
    (values fatal (subseq frames 0 (min 15 (length frames))))))

(defun run-suite-in-child (test-file package systems &key args)
  "(values PASS FAIL) of the suite in TEST-FILE (relative to this checkout),
   whose package PACKAGE exports RUN, run in a CHILD SBCL — a FRESH heap,
   the parent's dynamic-space size, Quicklisp, this checkout's source
   registry, SYSTEMS loaded quietly (%CHILD-COMMAND). The child's output is
   relayed into the gate log as it would have printed in-process.

   For a suite whose cost is the GATE'S heap, not its own work: measured
   2026-10-03, reltable-complete took 501 s here (26.4% of the gate) and
   23 s in a fresh image — two whole-tree complete reltables and a per-file
   oracle are allocation-heavy, and collection in a long-lived multi-GB heap
   (weak tables included) is what cost. cold-compile-guard's RUN-CHILD is
   the precedent. A child that dies without reporting is (0 1), named.

   EVERY VALUE OF RUN is relayed (2026-10-17, afl-pg PG3), read back with
   *READ-EVAL* off: the reltable suites' two are unchanged, and the perf
   ratchet's five (PASS FAIL REASON RAW-PASS RAW-FAIL) arrive whole, so
   %PERF-RATCHET-SUITE can judge a child's run exactly as an in-process one.

   ARGS, literal (keywords, strings, lists of them), are RUN's arguments in
   the child (%CHILD-COMMAND's ARGS): the perf ratchet's :ONLY rows
   (internal record of 2026-12-17)."
  (multiple-value-bind (out err code)
      ;; its FASLs in a scratch of its own (decision of 2026-11-09, internal record of 2026-11-14)
      (call-with-child-fasl-scratch
       (lambda (environment scratch)
         (declare (ignore scratch))
         (uiop:run-program (%child-command test-file package systems
                                           :args args
                                           :case-sets (%parent-case-observer-p))
                           :output :string :error-output :output :ignore-error-status t
                           :environment environment)))
    (declare (ignore err))
    (let* ((lines (uiop:split-string out :separator (string #\Newline)))
           (answer (%child-result lines))
           (result (%child-case-sets answer)))
      (%relay-child-lines lines)
      (note-child-peak nil lines :default-name test-file)
      ;; the child's case sets, to this image's observer (internal record of 2026-12-07)
      (%replay-child-case-sets (nth-value 1 (%child-case-sets answer)))
      (if result
          (values-list result)
          (progn (format t "~&  [~a: the child SBCL exited ~a without a result]~%" test-file code)
                 (values 0 1))))))

(defun run-suite-in-child-retrying (label test-file package systems
                                    &key (entry "RUN") args preludes log-directory)
  "RUN-SUITE-IN-CHILD for a suite whose CHILD MAY DIE OF THE RUNTIME, not of
   its own failure — (values PASS FAIL) of (ENTRY ARGS…) in a fresh child.

   Made for streaming-memory (the x86-64 Linux machine day9 item 00, 2026-10-22): gate m10i
   (the Apple M4 Max machine, SBCL 2.6.9) died with no TOTAL line on `fatal error
   encountered in SBCL … misuse of mprotect() on dynamic space', in the
   suite's 100 MB run, about one run in nine — the suite now runs in a
   child, so the runtime's death is the CHILD'S, and is reported here:

   A child that dies — a fatal runtime error, a signal, or an exit with no
   CHILD-RESULT line — is RETRIED ONCE. Each death is printed verbatim (the
   fatal line, the first 15 frames, the exit status), its full output kept
   as <LOG-DIRECTORY>/<LABEL>-<GATE-RUN-ID>-attempt<N>.log (default
   GATE-STATE-DIRECTORY; a passing attempt's log is deleted), and written to
   the results stream as a <runtime-crash>. A death then a pass is GREEN
   with a `RUNTIME-CRASH-RETRIED' line; two deaths are (0 1) with the
   reason. Never a silent pass, never a dead gate.

   PRELUDES: the falsification seam, one form string per attempt, run in
   that attempt's child before ENTRY (%CHILD-COMMAND's PRELUDE).

   ENTRY may answer integer counts (PASS FAIL …) or ONE plist (:PASS P
   :FAIL F [:SKIP S] [:FAILURES …]), read as (P F S) with each failure
   printed (%CHILD-COUNTS; internal record of 2026-12-07, decision of 2026-12-07: code-dom-transform's
   RUN, which internal record of 2026-12-06 found read here as a death)."
  (let ((dir (or log-directory (gate-state-directory)))
        (deaths '())
        (case-sets (%parent-case-observer-p)))
    (ensure-directories-exist dir)
    (loop for attempt from 1 to 2
          for log = (merge-pathnames (format nil "~a-~a-attempt~d.log" label (gate-run-id) attempt) dir)
          do (let* ((argv (%child-command test-file package systems :entry entry :args args
                                                                    :prelude (nth (1- attempt) preludes)
                                                                    :case-sets case-sets))
                    ;; each attempt's FASLs in a scratch of its own (decision
                    ;; 355, internal record of 2026-11-14)
                    (process (call-with-child-fasl-scratch
                              (lambda (environment scratch)
                                (declare (ignore scratch))
                                ;; the portable wait (internal record of 2026-12-15): the status
                                ;; polled, so no SIGCHLD handler is needed, and
                                ;; Windows waits the same way
                                (let ((p (sb-ext:run-program (first argv) (rest argv) :search nil :wait nil :input nil
                                                             :output log :if-output-exists :supersede
                                                             :error :output :environment environment)))
                                  (harness-os:wait-for-process p)
                                  p))))
                    (status (list (sb-ext:process-status process) (sb-ext:process-exit-code process)))
                    (lines (uiop:split-string (uiop:read-file-string log) :separator (string #\Newline)))
                    (raw (ignore-errors (%child-result lines)))
                    ;; the answer without the case sets it carries (internal record of 2026-12-07)
                    (answer (%child-case-sets raw))
                    (result (%child-counts answer)))
               (sb-ext:process-close process)
               (when (and result (integerp (first result)) (integerp (second result)))
                 (%relay-child-lines lines)
                 ;; a plist answer's failures, as the gate image's runner
                 ;; for such a suite prints them (internal record of 2026-12-07)
                 (dolist (f (getf (%child-plist-answer answer) :failures))
                   (format t "~&  [~A FAIL] ~A ~S~%" label (first f) (second f)))
                 (note-child-peak label lines)
                 ;; the passing attempt's case sets, to this image's
                 ;; observer (internal record of 2026-12-07); a dead attempt answered none
                 (%replay-child-case-sets (nth-value 1 (%child-case-sets raw)))
                 (ignore-errors (delete-file log))
                 (dolist (d (reverse deaths))
                   (format t "~&  RUNTIME-CRASH-RETRIED: ~a's child died on attempt ~d (~a); attempt ~d passed — log ~a~%"
                           label (getf d :attempt) (getf d :reason) attempt (getf d :log))
                   (%gate-results "RUNTIME-CRASH" (getf d :attempt)
                                  :status (getf d :status) :log (getf d :log)
                                  :reason (getf d :reason) :retried t))
                 (return-from run-suite-in-child-retrying (values-list result)))
               (multiple-value-bind (fatal frames) (child-death-report lines)
                 (let ((reason (cond (fatal fatal)
                                     ((eq (first status) :signaled)
                                      (format nil "killed by signal ~d" (second status)))
                                     (t (format nil "exited ~d without printing a CHILD-RESULT form"
                                                (second status))))))
                   (format t "~&  [~a: RUNTIME CRASH, attempt ~d of 2 — the child SBCL ~(~a~) ~d]~%"
                           label attempt (first status) (second status))
                   (format t "    fatal: ~a~%" (or fatal "(no fatal line in the child's output)"))
                   (if frames
                       (dolist (f frames) (format t "    ~a~%" (string-left-trim " " f)))
                       (format t "    (no backtrace frames in the child's output)~%"))
                   (format t "    log: ~a~%" (namestring log))
                   (push (list :attempt attempt :status (format nil "~(~a~) ~d" (first status) (second status))
                               :log (namestring log) :reason reason)
                         deaths)))))
    (let ((deaths (reverse deaths)))
      (format t "~&  [~a: RED — the child died on both attempts: ~{~a~^; ~}]~%"
              label (mapcar (lambda (d) (getf d :reason)) deaths))
      (dolist (d deaths)
        (%gate-results "RUNTIME-CRASH" (getf d :attempt)
                       :status (getf d :status) :log (getf d :log) :reason (getf d :reason)))
      (values 0 1))))

(defun streaming-memory-suite (&key args preludes log-directory)
  "The streaming-memory suite's gate-facing (values PASS FAIL): STREAMING-
   MEMORY:GATE (ARGS…) in a fresh child with the XSLT engine loaded, through
   RUN-SUITE-IN-CHILD-RETRYING (PRELUDES and LOG-DIRECTORY passed on). GATE's
   third value, its rows, is read back from the child's result form and
   summarised here as one line — the most held at each size."
  (multiple-value-bind (pass fail rows)
      (run-suite-in-child-retrying "streaming-memory" "tools/streaming-memory.lisp"
                                   "STREAMING-MEMORY" '("cl-xml-vocabularies/xslt")
                                   :entry "GATE" :args args :preludes preludes
                                   :log-directory log-directory)
    (when (consp rows)
      (format t "~&  streaming memory (child): most held ~{~:d at ~d MB~^, ~}~%"
              (loop for size in (remove-duplicates (mapcar #'second rows))
                    append (list (loop for r in rows when (eql (second r) size) maximize (fifth r))
                                 size))))
    (values pass fail)))

(defun validation-differentials-suite (&key log-directory)
  "The validation-differentials suite's gate-facing (values PASS FAIL): the
   streamed validators' corpus differentials (test/validation-differentials.lisp;
   internal record of 2026-10-29 S4) — the DTD tap against DTD-VALIDATE over xmlconf with the held
   copy in every failure mode and at *safety* 3, the XSD frames and the XSD
   stream against VALIDATE-INSTANCE-REFERENCE, identity constraints over
   events against the tree code — each in a FRESH CHILD through
   RUN-SUITE-IN-CHILD-RETRYING: the XSD differential's suites redefine their
   test vocabularies, so two readings cannot share an image."
  (let ((pass 0) (fail 0))
    (loop for (label entry args systems) in
          '(("validation-differentials-dtd" "DTD" () ("cl-xml-vocabularies/impl" "cl-xml-vocabularies/dom-stp"))
            ("validation-differentials-xsd-frames" "XSD" (:frames)
             ("cl-xml-vocabularies/xquery" "cl-xml-vocabularies/test" "cl-xml-vocabularies/xsd-test"))
            ("validation-differentials-xsd-stream" "XSD" (:stream)
             ("cl-xml-vocabularies/xquery" "cl-xml-vocabularies/test" "cl-xml-vocabularies/xsd-test"))
            ("validation-differentials-ic" "IC" () ("cl-xml-vocabularies/impl")))
          do (multiple-value-bind (p f)
                 (run-suite-in-child-retrying label "test/validation-differentials.lisp"
                                              "VALIDATION-DIFFERENTIALS" systems
                                              :entry entry :args args :log-directory log-directory)
               (incf pass (or p 0))
               (incf fail (or f 0))))
    (values pass fail)))

(defparameter *perf-ratchet-in-child* '("as-items")
  "Where the gate's perf-ratchet suite takes its readings, row by row: NIL
   (every row in the gate's own image), T (every row in a FRESH CHILD SBCL
   with impl and xslt loaded, through RUN-SUITE-IN-CHILD), or a LIST OF ROW
   NAMES (those rows in the child, the rest here). Read by
   %PERF-RATCHET-SUITE and nothing else.

   '(\"as-items\") since internal record of 2026-12-17 (David's #45, \"as recommended\": internal record of 2026-12-16
   Q2 option (a), the per-item rows in a fresh child). The seam was built
   2026-10-17 (afl-pg PG3) for the whole suite and left off. Why: under
   :INSTRUCTIONS a row repeats to 0.03-0.39% across fresh images, but WHICH
   SUITES RAN BEFORE it moves some rows, and *HEADROOM* (3%) is sized
   against that band. as-items' band is the widest: 3.40% on the Apple M4 Max machine at
   aa8301a2f (fresh 0.4012-0.4016, the afl-shard image 0.4148). On the Apple M5 Max machine
   five of six full gates read it over its ceiling, on code that did not
   touch it. A child's heap does not depend on gate order, so for the rows
   named here the band is the fresh-image spread, at the cost of one child's
   load. The other rows stay in the gate image: their bands fit the headroom
   (internal record of 2026-12-17 S1), and moving them would change what their baselines
   describe, which is a re-recording of its own.

   A row named here is read the way +STANDALONE+ was measured (fresh, impl +
   xslt). Its +WORST-IN-GATE+ entry and its baseline (decision of 2026-12-01's top
   over twenty readings, the afl-shard image among them) were taken in the
   gate image and still clear its ceiling. They are loose, not wrong; the
   M4 re-derivation is internal record of 2026-12-17's question.")

(defun %perf-ratchet-suite (runner)
  "The perf-ratchet suite's gate-facing (values PASS FAIL SKIP): RUNNER
   (PERF-RATCHET:RUN) called here, the same RUN in a fresh child, or both,
   split by row as *PERF-RATCHET-IN-CHILD* says — THE ONE PLACE that choice
   is made. A list of rows: RUNNER here with :EXCEPT those rows, then the
   child with :ONLY them (internal record of 2026-12-17), and the two parts' triples summed.

   RUN reports (values PASS FAIL REASON RAW-PASS RAW-FAIL), where REASON is
   :MEASURED or why it declined. A declined run reports the cases it would
   have judged as SKIPS, from the raw pair — RAW-PASS + RAW-FAIL is what it
   counted underneath the override — because truncating to two values made
   every declined run `pass 0, fail 0': a GREEN line for a suite that vouched
   for nothing (measured 2026-09-01 on the primary, 97% foreign sbcl CPU).
   MAX 1: :EVALUATOR-ABSENT declines before any case is counted, so a plain
   sum would report `skip 0'; 1 stands for \"this suite, entire\". A child
   that died reports (0 1) and no REASON, which stays a failure.

   EACH PART IS JUDGED ALONE, then summed: a child that declines (a
   concurrent gate seen from it) makes its rows skips and leaves the gate
   image's verdict on the others standing, and the reverse."
  (flet ((judged (p f &optional reason raw-pass raw-fail)
           (if (eq reason :measured)
               (list p f 0)
               (list p f (max 1 (+ (or raw-pass 0) (or raw-fail 0))))))
         (child (&rest args)
           (run-suite-in-child "tools/perf-ratchet.lisp" "PERF-RATCHET"
                               '("cl-xml-vocabularies/impl" "cl-xml-vocabularies/xslt")
                               :args args)))
    (let ((rows *perf-ratchet-in-child*))
      (values-list
       (cond ((null rows) (multiple-value-call #'judged (funcall runner)))
             ((eq rows t) (multiple-value-call #'judged (child)))
             (t (mapcar #'+
                        (multiple-value-call #'judged (funcall runner :except rows))
                        (multiple-value-call #'judged (child :only rows)))))))))

(defun %booked (thunk)
  "THUNK — a suite whose runner returns (values PASS FAIL SKIP BOOKED) —
   with BOOKED tagged for the summary: (values PASS FAIL SKIP (:booked N)).
   Only a tagged fourth value is read as booked failures (ENTRY-BOOKED), so
   no other runner's extra values can be (internal record of 2026-11-09, review H2: qt4-gate,
   xslt40-gate and qt3-xquery-band-booked, whose booked failures were
   counted in PASS)."
  (multiple-value-bind (pass fail skip booked) (funcall thunk)
    (values pass fail skip (list :booked (or booked 0)))))

(defun %net-suite (label system package runners)
  "The network stack's suite LABEL (internal record of 2026-12-17): SYSTEM loaded, then each of
   RUNNERS (symbol names in PACKAGE) run in turn, each returning (values
   PASSED FAILED) as selvedge wrote them; (values PASS FAIL SKIP (:booked N))
   summed. A runner's skips and booked failures are the :SKIP and :BOOKED
   marks it left in the results its cells share
   (CL-XML-VOCABULARIES/NET-QUIC-TEST::*RESULTS*, which each runner resets):
   a skip is a cell whose program or host is absent, said by name, counted,
   never passed; a booked failure is one an open finding of the record names
   (its *BOOKING*), in the booked column as %BOOKED puts it. A load failure
   is a FAILURE, never an absent suite. Inside the suite's thunk, so a shard
   that does not run LABEL loads nothing."
  (run-suite-fn label
    (lambda ()
      (if (not (load-suite system))
          (progn (format t "~&  FAIL ~a did not load~%" system)
                 (values 0 1 0))
          (let ((pass 0) (fail 0) (skip 0) (booked 0)
                (results (find-symbol "*RESULTS*" "CL-XML-VOCABULARIES/NET-QUIC-TEST")))
            (dolist (name runners (values pass fail skip (list :booked booked)))
              (multiple-value-bind (p f) (funcall (find-symbol name package))
                (incf pass (or p 0))
                (incf fail (or f 0))
                (incf skip (count :skip (symbol-value results)))
                (incf booked (count :booked (symbol-value results))))))))))

(defun summarise-suite (entry)
  "ENTRY is (LABEL pass fail [skip [(:booked N)]]). Print a one-line
   summary; (values pass fail skip booked). BOOKED, the failures a booking
   accounts for, is its own column beside pass (internal record of 2026-11-09, review H2)."
  (destructuring-bind (label &rest counts) entry
    (let ((pass (or (first counts) 0))
          (fail (or (second counts) 0))
          (skip (third counts))
          (booked (entry-booked counts)))
      (format t "  ~36@< ~A~> pass ~D, fail ~D~@[, skip ~D~]~@[, booked ~D~]~%"
              label pass fail (or skip (and booked 0)) booked)
      (values pass fail (or skip 0) (or booked 0)))))

(defun %shard-labels (shard)
  "The labels shard SHARD (\"PLAN.SHARD\" as a keyword or string) runs, from
   tools/gate-shards.lisp and data/gate-shards.sexp in the tree being gated."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (load (merge-pathnames "tools/gate-shards.lisp" root))
    (funcall (find-symbol "SHARD-LABELS" "CL-XML-VOCABULARIES/GATE-SHARDS") root shard)))

(defun %land-time-labels ()
  "The labels a blocking gate leaves to landing (internal record of 2026-11-18, decision of 2026-11-18),
   from tools/gate-shards.lisp and data/gate-shards.sexp in the tree being
   gated."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (load (merge-pathnames "tools/gate-shards.lisp" root))
    (funcall (find-symbol "LAND-TIME-LABELS" "CL-XML-VOCABULARIES/GATE-SHARDS") root)))

(defun %keep-gate-entries (results)
  "RESULTS without the entries of the labels *LAND-TIME-LABELS* names — the
   (LABEL :LAND-TIME) answers and any fallback pushed without RUN-SUITE-FN —
   so no land-time count reaches a blocking gate's TOTAL (internal record of 2026-11-18)."
  (remove-if (lambda (e) (member (car e) *land-time-labels* :test #'string=)) results))

(defparameter +peak-sample-seconds+ 0.25
  "How often RUN-ALL's peak sampler reads SB-KERNEL:DYNAMIC-USAGE. The
   interval the orchestrator's and EL3's hand-built samplers used
   (2026-10-15/16), so the gate's own figure is comparable with theirs.
   A sample between two readings is missed: the PEAK is a lower bound on
   the true maximum, never above it.")

(defun %child-peak-interval ()
  "The interval a child SBCL's own peak sampler reads at (%CHILD-COMMAND):
   the gate's, so a child's peak and the gate's are read alike. A function,
   so %CHILD-COMMAND, defined above +PEAK-SAMPLE-SECONDS+, reads it at run
   time."
  +peak-sample-seconds+)

(defparameter +peak-warning-percent+ 85
  "PEAK at or above this share of the dynamic space prints a WARNING line
   under TOTAL — a warning, not a failure (afl-fd FD2, 2026-10-16). The
   gate with XSLT 4.0 folded in peaked at 77% of 3,072 MB; the 2026-08-18
   gate that ran at 99.4% of 1 GB died on three runs of four. 85% leaves
   room to read the warning, and act, before that.")

(defstruct (peak-sampler (:constructor %make-peak-sampler))
  "One sampling thread and the largest SB-KERNEL:DYNAMIC-USAGE it has
   read. Written by that thread only; read by its owner after the join.
   SUITE is the label of the suite RUN-SUITE-FN last entered (NOTE-PEAK-
   SUITE), PEAK-SUITE the SUITE when PEAK was read: the suite that carries
   the gate's peak, which until 2026-10-17 (afl-fa FA0) the gate could not
   name — the trend 58% → 73% over four landings had to be re-measured
   suite by suite to find it. SUITE-PEAK is the largest reading since SUITE
   was entered (internal record of 2026-11-06): the peak of the suite running now, which
   NOTE-SUITE-RETAINED prints beside what the suite left behind.
   CHILD-PEAK is the largest peak a child SBCL of the suite running now
   reported of ITS OWN heap (NOTE-CHILD-PEAK), or NIL when the suite ran
   no child: for a suite that runs in a child the parent's SUITE-PEAK is
   the gate image's, not the suite's (internal record of 2026-11-11; decision of 2026-11-12,
   internal record of 2026-11-12)."
  (thread nil)
  (child-peak nil)
  (peak 0 :type unsigned-byte)
  (suite-peak 0 :type unsigned-byte)
  (samples 0 :type unsigned-byte)
  (stop nil)
  (suite nil)
  (peak-suite nil))

(defvar *peak-sampler* nil
  "The sampler RUN-ALL started and has not stopped, or NIL. Held here, not
   only in RUN-ALL's frame, so a run that unwinds before its summary (an
   abort at the REPL) leaves a thread the next START-PEAK-SAMPLER reaps:
   at most one sampler is ever alive.")

(defun %peak-sample (sampler)
  (let ((usage (sb-kernel:dynamic-usage)))
    (incf (peak-sampler-samples sampler))
    (when (> usage (peak-sampler-suite-peak sampler))
      (setf (peak-sampler-suite-peak sampler) usage))
    (when (> usage (peak-sampler-peak sampler))
      (setf (peak-sampler-peak sampler) usage
            (peak-sampler-peak-suite sampler) (peak-sampler-suite sampler)))))

(defun note-peak-suite (label &optional (sampler *peak-sampler*))
  "Tell SAMPLER (the gate's, by default; none is a no-op) that the suite
   LABEL has begun, so a peak read from now is charged to it — called by
   RUN-SUITE-FN as each suite starts. A reading between two suites, or in
   a system load before the next, is charged to the suite before it: the
   label is the last suite ENTERED, which is what the PEAK SUITE line says.
   Added 2026-10-17 (afl-fa FA0)."
  (when sampler
    (setf (peak-sampler-suite-peak sampler) (sb-kernel:dynamic-usage)
          (peak-sampler-child-peak sampler) nil
          (peak-sampler-suite sampler) label)))

(defun note-child-peak (label lines &key (stream *standard-output*) (sampler *peak-sampler*) default-name)
  "Read the `CHILD-PEAK BYTES HEAP-BYTES' line a child SBCL printed among
   LINES (%CHILD-COMMAND), print it in the gate's words — named LABEL, or
   when LABEL is NIL the suite SAMPLER is in, else DEFAULT-NAME —

     CHILD PEAK: reltable 312 MB of 3072 MB (10%)

   and keep the largest such figure of the suite running now as SAMPLER's
   CHILD-PEAK, which NOTE-SUITE-RETAINED reports in place of the parent's
   (a suite of several children, validation-differentials', its largest).
   Returns the bytes, or NIL when the child printed no such line (it died
   first): then nothing is printed or kept.

   WHY (decision of 2026-11-12, internal record of 2026-11-12). The gate's per-suite peak is the parent
   image's: for a suite run in a child it measured the gate's heap while
   it waited (internal record of 2026-11-11: clos-navigator `peak 1200 MB', its child 298-403
   MB), and no line read the child's."
  (let* ((line (find-if (lambda (l) (eql 0 (search "CHILD-PEAK " l))) lines :from-end t))
         (figures (and line
                       (ignore-errors
                        (let ((*read-eval* nil))
                          (with-input-from-string (s line :start (length "CHILD-PEAK "))
                            (list (read s) (read s)))))))
         (peak (first figures)))
    (when (and (integerp peak) (integerp (second figures)))
      (multiple-value-bind (peak-mb heap-mb percent) (peak-figures peak (second figures))
        (format stream "~&  CHILD PEAK: ~A ~D MB of ~D MB (~D%)~%"
                (or label (and sampler (peak-sampler-suite sampler)) default-name)
                peak-mb heap-mb percent))
      (when sampler
        (setf (peak-sampler-child-peak sampler)
              (max peak (or (peak-sampler-child-peak sampler) 0))))
      peak)))

(defun stop-peak-sampler (&optional (sampler *peak-sampler*))
  "Stop SAMPLER, join its thread, and take one last reading from here (the
   peak may be the end state). Returns (values PEAK-BYTES SAMPLES
   PEAK-SUITE), PEAK-SUITE the label NOTE-PEAK-SUITE had given when the peak
   was read (NIL before any suite), or NIL when there is no sampler. Safe
   on a sampler already stopped."
  (when sampler
    (setf (peak-sampler-stop sampler) t)
    (let ((thread (peak-sampler-thread sampler)))
      (when thread
        (sb-thread:join-thread thread :default nil)))
    (%peak-sample sampler)
    (when (eq sampler *peak-sampler*)
      (setf *peak-sampler* nil))
    (values (peak-sampler-peak sampler) (peak-sampler-samples sampler)
            (peak-sampler-peak-suite sampler))))

(defun start-peak-sampler (&key (interval +peak-sample-seconds+))
  "Start the gate's peak sampler: a thread reading SB-KERNEL:DYNAMIC-USAGE
   every INTERVAL seconds into a PEAK-SAMPLER, which it returns and holds
   in *PEAK-SAMPLER* (a sampler left by an unwound run is stopped first).

   WHY A THREAD (afl-fd FD2, 2026-10-16). The ledger's peak_rss_mb is the
   process's maximum RSS — pages ever touched, static space, card table —
   which exceeds the heap (3,092 MB on a 3,072 MB gate) and cannot say how
   near exhaustion the Lisp heap came. Dynamic usage is that figure, and
   it is only observable while the run is going: an *AFTER-GC-HOOKS* reading
   sees the heap AFTER collection, the low point. It counts garbage not yet
   collected: the right figure for how near the heap came to full, the
   wrong one for a leak (docs/backlog/gate-heap-footprint.xhtml — force a
   GC, or count bytes consed, for that). Its cost was measured
   against the perf ratchet's rows, sampler off vs on (REPORT.md FD2)."
  (stop-peak-sampler)
  (let ((sampler (%make-peak-sampler)))
    (%peak-sample sampler)
    (setf (peak-sampler-thread sampler)
          (sb-thread:make-thread
           (lambda ()
             (loop until (peak-sampler-stop sampler)
                   do (%peak-sample sampler)
                      (sleep interval)))
           :name "gate peak sampler"))
    (setf *peak-sampler* sampler)))

(defun peak-figures (peak-bytes heap-bytes)
  "(values PEAK-MB HEAP-MB PERCENT), each rounded — the numbers the PEAK
   line, the results stream's <peak> and the ledger column all carry."
  (values (round peak-bytes (* 1024 1024))
          (round heap-bytes (* 1024 1024))
          (if (plusp heap-bytes) (round (* 100 peak-bytes) heap-bytes) 0)))

(defun report-peak (peak-bytes heap-bytes &key (stream *standard-output*)
                                            (threshold +peak-warning-percent+))
  "Print the gate's PEAK line, and a WARNING line under it when PERCENT is
   at or above THRESHOLD. Returns (values PERCENT WARNED-P).

     PEAK: dynamic 2373 MB of 3072 MB (77%)
     WARNING: peak dynamic usage 87% of the heap is at or above 85% ...

   tools/play-worktree.sh reads the first number into the ledger's
   peak_dynamic_mb column: change the line's shape and change that sed."
  (multiple-value-bind (peak-mb heap-mb percent) (peak-figures peak-bytes heap-bytes)
    (format stream "  PEAK: dynamic ~D MB of ~D MB (~D%)~%" peak-mb heap-mb percent)
    (let ((warned (>= percent threshold)))
      (when warned
        (format stream "  WARNING: peak dynamic usage ~D% of the heap is at or above ~D% ~
                        — near exhaustion; measure what grew before it dies~%"
                percent threshold))
      (values percent warned))))

(defun report-peak-suite (suite &key (stream *standard-output*))
  "Print the line naming the suite that carried the gate's peak, under the
   PEAK line and apart from it (the PEAK line's text is read whole by the
   FD2 pins and by tools/play-worktree.sh's ledger sed):

     PEAK SUITE: qt4-gate

   SUITE is STOP-PEAK-SAMPLER's third value — the suite last entered when
   the peak was read (NOTE-PEAK-SUITE) — and no line is printed when it is
   NIL (a peak before the first suite). Added 2026-10-17 (afl-fa FA0): the
   peak went 58% → 61% → 65% → 73% over four landings, and the gate said
   only how high, never where."
  (when suite
    (format stream "  PEAK SUITE: ~A~%" suite)))

(defun settle-after-collection ()
  "Run, on this thread and now, the post-collection work RUN-ALL's own full
   GCs queue (SB-KERNEL:RUN-PENDING-FINALIZERS), so none of it lands in the
   next suite's byte readings. Called once after each full GC RUN-ALL makes
   itself: the seeding GC before the first suite and NOTE-SUITE-RETAINED's
   after every suite. Answers the seconds it took.

   WHY (internal record of 2026-12-06, decision of 2026-12-06). SB-EXT:GET-BYTES-CONSED is
   process-global, and SBCL 2.6.9 hands a collection's after-work to its
   finalizer thread; on x86-64 that includes SB-VM::IMMOBILE-CODE-DEALLOC-1
   for every code object in immobile space that died since the last full GC
   (about 500 bytes consed each). Left to that thread it conses inside
   whatever is measured next: internal record of 2026-12-06 found the XSLT 3.0 `accept' set,
   first after xslt30-conformance's boundary, reading 23.4 MB with 11,901
   deallocations (~5.7 MB) in it against 17.7 MB of its own. Drained here
   the boundary hands the next suite a settled heap, the one TEST-side
   SETTLE-HEAP gives a pin (test/harness.lisp), for every label at once.
   The arm64 Macs have no immobile space and queue little; the call is the
   same there. What a pin's OWN full GC queues is still the pin's to drain
   (SETTLE-HEAP)."
  (let ((start (get-internal-real-time)))
    (sb-kernel:run-pending-finalizers)
    (/ (float (- (get-internal-real-time) start))
       internal-time-units-per-second)))

(defun note-suite-retained (label &key (stream *standard-output*) (sampler *peak-sampler*))
  "After the suite LABEL: a full GC, then the line

     RETAINED: xslt40-gate 980 MB after a full GC (+34 MB since the last suite; peak 2735 MB in it)

   — what the image holds now that nothing the suite dropped is counted,
   what that grew by since the last suite's line (the systems loaded between
   the two included), and the largest dynamic usage SAMPLER read while the
   suite ran (its SUITE-PEAK; no peak clause without a sampler). Returns
   (values RETAINED GROWTH) in bytes and pushes the reading on
   *SUITE-RETAINED*. After RETAINED is read, the work the GC queued is run
   here (SETTLE-AFTER-COLLECTION, internal record of 2026-12-06), so the next suite's byte
   readings are its own.

   WHY (internal record of 2026-11-06, 2026-11-06). The i59 gate exhausted its 3,072 MB heap in
   xslt40-gate, and the PEAK line could only say where. What the suites
   before it LEFT BEHIND — 946 MB at its start, 805 MB of it grown inside
   the suites, most of that their memo tables — took a driver around every
   suite to see, because a suite run alone never carries the others'
   tables. With this line the gate log answers it in one read.

   A SUITE THAT RAN A CHILD SBCL (decision of 2026-11-12, internal record of 2026-11-12): its peak is
   the child's own, the largest NOTE-CHILD-PEAK gave SAMPLER, and the
   clause says so, the gate image's figure after it and named as that —
   `peak 279 MB in its child, 1274 MB in the gate image' — since the
   parent's SUITE-PEAK while it waited is the gate image's heap, not the
   suite's (internal record of 2026-11-11: 1200 MB against the child's 298-403 MB), while a
   suite that runs children for some cells only (gate-results') does its
   other work in the gate image."
  (sb-ext:gc :full t)
  (let* ((retained (sb-kernel:dynamic-usage))
         (last (second (first *suite-retained*)))
         (growth (if last (- retained last) 0))
         (child (and sampler (peak-sampler-child-peak sampler)))
         (image (and sampler (max retained (peak-sampler-suite-peak sampler))))
         (peak (or child image)))
    ;; RETAINED read first; then the GC's queued after-work run on this
    ;; thread, so the next suite's first readings carry none of it (internal record of 2026-12-06)
    (settle-after-collection)
    (push (list label retained growth peak) *suite-retained*)
    (format stream "~&  RETAINED: ~A ~D MB after a full GC (~@D MB since the last suite~@[; peak ~D MB in it~]~@[; peak ~D MB in its child~]~@[, ~D MB in the gate image~])~%"
            label (round retained 1048576) (round growth 1048576)
            (and image (not child) (round image 1048576)) (and child (round child 1048576))
            (and child image (round image 1048576)))
    (values retained growth)))

(defun report-retained-growth (&key (stream *standard-output*) (top 8) (readings *suite-retained*)
                                    (peak-suite (and *peak-sampler* (peak-sampler-peak-suite *peak-sampler*))))
  "The TOP suites by what they left behind (the RETAINED lines' growth,
   NOTE-SUITE-RETAINED), largest first, under the cost profile — the
   question internal record of 2026-11-06 needed a driver for, answered in the log's summary:

     ---- retained growth (946 MB retained at xslt40-gate's start) ----
      citation-targets      +285 MB
      …

   The header names the retained figure at the start of PEAK-SUITE (the
   suite carrying the gate's peak so far) when it is known, else after the
   last suite. Prints nothing with no readings (a run outside RUN-ALL)."
  (let* ((rows (remove nil readings :key #'first))
         (by-growth (sort (copy-list rows) #'> :key #'third))
         (before-peak (and peak-suite
                           (second (second (member peak-suite readings :key #'first :test #'equal))))))
    (when rows
      (if before-peak
          (format stream "~&~%  ---- retained growth (~D MB retained at ~A's start) ----~%"
                  (round before-peak 1048576) peak-suite)
          (format stream "~&~%  ---- retained growth (~D MB retained after the last suite) ----~%"
                  (round (second (first rows)) 1048576)))
      (loop for (label nil growth) in by-growth
            repeat top
            do (format stream "  ~36@< ~A~> ~@D MB~%" label (round growth 1048576))))))

(defvar *system-load-census* nil
  "THE RELOAD CENSUS (internal record of 2026-11-13, decision of 2026-11-12). NIL outside RUN-ALL, which
   binds it to :START; from its first suite, SYSTEM-LOAD-TIMES' table as of
   the last outermost suite's start or end. Every gate until internal record of 2026-11-13
   reloaded 19 core systems mid-gate (heddle … impl, sparql-dawg): guard
   49's cold child forced heddle's recompile into the FASL cache this image
   had loaded it from, and the next LOAD-SYSTEM reaching heddle found every
   LOAD-OP older than its FASL. Nothing said so; the census does.")

(defvar *system-reloads* '()
  "The systems this gate image loaded again since RUN-ALL's first suite,
   newest first, each (SYSTEM WHERE), WHERE `in LABEL' (during the suite)
   or `before LABEL' (RUN-ALL's own loads ahead of it). RUN-ALL binds it;
   the suite system-reloads reads it (SYSTEM-RELOADS-SUITE).")

(defun system-load-times ()
  "A hash table: every ASDF system this image has loaded, by name -> the
   time its LOAD-OP last ran (ASDF's COMPONENT-OPERATION-TIME, a universal
   time). A system loaded again gets a new time; one never loaded is not
   in it, nor one whose time is T — a preloaded or REQUIREd system
   (uiop, sb-cover), which ASDF never loads again."
  (let ((table (make-hash-table :test 'equal))
        (op (asdf:make-operation 'asdf:load-op)))
    (asdf:map-systems
     (lambda (system)
       (let ((time (asdf::component-operation-time op system)))
         (when (realp time)
           (setf (gethash (asdf:component-name system) table) time)))))
    table))

(defun reloaded-systems (before after)
  "The names, sorted, of the systems loaded in BEFORE whose LOAD-OP ran
   again by AFTER (two SYSTEM-LOAD-TIMES tables): in both, with another
   time. A system first loaded since BEFORE is a load, not a reload; one
   no longer in AFTER (cleared) is neither."
  (let ((names '()))
    (maphash (lambda (name time)
               (let ((now (gethash name after)))
                 (when (and now (/= now time))
                   (push name names))))
             before)
    (sort names #'string<)))

(defun note-system-reloads (where &key (stream *standard-output*))
  "At an outermost suite's start (WHERE `before LABEL') or end (`in LABEL'),
   inside RUN-ALL: take the census; print and keep in *SYSTEM-RELOADS* each
   system the last census held that has been loaded again since. Outside
   RUN-ALL (*SYSTEM-LOAD-CENSUS* NIL) it does nothing. Answers the
   reloaded names."
  (when *system-load-census*
    (let* ((now (system-load-times))
           (reloaded (and (hash-table-p *system-load-census*)
                          (reloaded-systems *system-load-census* now))))
      (dolist (name reloaded)
        (push (list name where) *system-reloads*)
        (format stream "~&  SYSTEM RELOADED: ~a ~a — loaded in this gate image before, its LOAD-OP ran again (its FASLs judged newer than its load)~%"
                name where))
      (setf *system-load-census* now)
      reloaded)))

(defun system-reloads-suite (&key (reloads *system-reloads*) (stream *standard-output*))
  "The suite system-reloads (internal record of 2026-11-13, decision of 2026-11-12): (values 1 0) when no
   system loaded in this gate image was loaded again from RUN-ALL's first
   suite on; else (values 0 N), N the reloads, each named with where it
   happened. Its cause is never the reloaded system: something made ASDF
   judge its FASLs newer than its load — a process writing into this
   image's FASL cache, a definition re-read."
  (if (null reloads)
      (values 1 0)
      (progn
        (format stream "~&  system-reloads: ~d system load~:p repeated in this gate image:~%" (length reloads))
        (loop for (name where) in (reverse reloads)
              do (format stream "~&    ~a ~a~%" name where))
        (values 0 (length reloads)))))

(defun optional-extensions-off-suite (&key (stream *standard-output*))
  "The suite optional-extensions-off (internal record of 2026-12-07, decision of 2026-12-07): (values N 0) when
   every optional extension EVAL::+OPTIONAL-EXTENSIONS+ names is OFF in this gate
   image after its last suite — EVAL::EXTENSION-LOADED-P false for each, N their
   number — else (values ON-COUNT-OFF ON-COUNT), each extension left on named. The
   gate image measures the core (decision of 2026-11-12): an extension is on only inside the
   extent that asks for it (CALL-WITH-QT4-CORPUS, CALL-WITH-OPTIONAL-EXTENSIONS,
   the qt4-extension-pins child). A suite entry whose system DEPENDS on an
   extension's system turns it on as it loads; internal record of 2026-12-07 found the statechart
   entry's load leaving the XQuery Update Facility on for the 172 suites after it
   (CALL-RESTORING-EXTENSIONS puts it back). Asked LAST, beside system-reloads,
   because only a check after the last suite sees every entry: xqueryx-tests'
   cell (TEST-PLAN-0214-QT4-EXTENSIONS-ABSENT) runs 35th and a discipline guard
   at its own place in the order, so neither can see a load later than itself.
   An extension the image cannot name (EVAL not loaded) is a failure, not a pass."
  (let* ((pkg (find-package "CL-XML-VOCABULARIES/EVAL"))
         (table (and pkg (find-symbol "+OPTIONAL-EXTENSIONS+" pkg)))
         (loaded-p (and pkg (find-symbol "EXTENSION-LOADED-P" pkg))))
    (if (not (and table (boundp table) loaded-p (fboundp loaded-p)))
        (progn (format stream "~&  optional-extensions-off: EVAL's +OPTIONAL-EXTENSIONS+ or EXTENSION-LOADED-P is not in this image~%")
               (values 0 1))
        (let ((on (loop for (key) in (symbol-value table)
                        when (funcall loaded-p key) collect key)))
          (format stream "~&  optional-extensions-off: ~d optional extension~:p, ~:[none left on~;on after the last suite: ~:*~{~s~^, ~}~]~%"
                  (length (symbol-value table)) on)
          (values (- (length (symbol-value table)) (length on)) (length on))))))

(defun %plan-reloads (plan loaded)
  "The systems whose LOAD-OP PLAN performed (ASDF:OPERATE's second value: the
   actions it planned, i.e. found needed) and that LOADED (a SYSTEM-LOAD-TIMES
   table taken before) held already: the session's reloads, sorted. Read
   from the plan, not from the load times: a reload with no compile can
   leave a system's recorded LOAD-OP time as it was (internal record of 2026-11-14 S2), which
   SYSTEM-LOAD-TIMES then cannot tell from no reload."
  (sort (remove-duplicates
         (loop for (o . c) in (ignore-errors (asdf::plan-actions plan))
               when (and (typep o 'asdf:load-op) (typep c 'asdf:system)
                         (gethash (asdf:component-name c) loaded))
                 collect (asdf:component-name c))
         :test #'string=)
        #'string<))

(defun settle-umbrella-load (&key (system "cl-xml-vocabularies/impl") (limit 5)
                                  (stream *standard-output*))
  "Load SYSTEM, the umbrella (cl-xml-vocabularies.asd: `Umbrella — the full
   XML engine'), before RUN-ALL's first suite, and then a SECOND time, in
   its own ASDF session — and again while the session before reloaded a
   system already loaded (%PLAN-RELOADS), at most LIMIT sessions in all
   (decision of 2026-11-09, internal record of 2026-11-14; internal record of 2026-11-13 Q1). Returns each session's
   (SECONDS RELOADED).

   A COLD cache can leave a dependency's FASLs judged out of date by the
   NEXT session: serapeum compiles one source file, unlocked.lisp, into one
   FASL from two systems (serapeum/iter, serapeum/defining-types), and when
   the second compile lands in a later whole second than iter.lisp's, the
   next session reaching serapeum/iter recompiles iter.lisp and reloads
   every loaded system above it, recompiling unlocked.lisp again as it goes;
   the systems that session does not plan reload at the first later session
   that reaches them. Measured at the base with the race forced (internal record of 2026-11-14
   S1): two waves, the first at CHECK-CORPORA's load, the second at the
   umbrella's load for reader-migration-test, after the reload census's
   first reading — system-reloads RED on dom, sequences and text. Unforced,
   the race came in four cold images of six (internal record of 2026-11-14 S2), and one of them
   recompiled iter.lisp in a second wave too, so a fixed two sessions can
   leave a wave for the suites. Here the waves come before the census, until
   a session reloads nothing. With a warm cache the second session is a
   no-op (0.3 s measured) and the last. Prints `UMBRELLA LOAD: …'; a load
   that fails is printed, never raised (the suites' own LOAD-SUITE then
   reports it)."
  (let ((sessions '()))
    (loop for i from 1 to limit
          for before = (system-load-times)
          for start = (get-internal-real-time)
          for plan = (handler-case (nth-value 1 (asdf:operate 'asdf:load-op system))
                       (error (e)
                         (format stream "~&  [umbrella load ~d of ~a failed: ~a]~%" i system e)
                         nil))
          do (push (list (/ (float (- (get-internal-real-time) start)) internal-time-units-per-second)
                         (length (%plan-reloads plan before)))
                   sessions)
          until (and (> i 1) (zerop (second (first sessions)))))
    (setf sessions (nreverse sessions))
    (format stream "~&  UMBRELLA LOAD: ~a in ~d session~:p before the first suite: ~{~{~,1f s~@[, ~d reloaded~]~}~^; ~}~%"
            system (length sessions)
            (mapcar (lambda (s) (list (first s) (and (plusp (second s)) (second s)))) sessions))
    (when (plusp (second (car (last sessions))))
      (format stream "~&  [umbrella load: still reloading after ~d sessions — the census may name the rest]~%"
              (length sessions)))
    sessions))

(defun preflight-sbcl-dependence (&key (stream *standard-output*))
  "Ask, before anything loads, whether every SBCL name the trees use
   resolves in this SBCL (tools/sbcl-dependence.lisp's PREFLIGHT, internal record of 2026-12-02,
   decision of 2026-12-02): prints `SBCL-DEPENDENCE:' with the running version, and
   one line for each census name that does not resolve, with the files that
   read it — the files whose load fails next, and the suites behind them
   (i389). A report, never a refusal: the dependency-pins label fails on
   the same names. Returns the number of names that do not resolve."
  (let ((tool (merge-pathnames "tools/sbcl-dependence.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (probe-file tool)
        (handler-case
            (progn (load tool)
                   (funcall (find-symbol "PREFLIGHT" "CL-XML-VOCABULARIES/SBCL-DEPENDENCE")
                            :stream stream))
          (error (c)
            (format stream "~&SBCL-DEPENDENCE: the pre-flight could not run: ~a~%" c)
            1))
        0)))

(defun suite-boundary (label)
  "What RUN-SUITE-FN does after an outermost suite: the suite-scoped caches
   emptied (CLEAR-SUITE-SCOPED-CACHES), then the RETAINED line
   (NOTE-SUITE-RETAINED), then the reload census (NOTE-SYSTEM-RELOADS,
   internal record of 2026-11-13). First, SBCL's SIGCHLD handler put back if the suite replaced
   it (RESTORE-SIGCHLD-HANDLER, internal record of 2026-11-15), and the suite named: `SIGCHLD:
   LABEL left …'. Never raises: a failure here is printed, and the suite's
   own result stands."
  (handler-case
      (progn (let ((replaced (restore-sigchld-handler)))
               (when replaced
                 (format t "~&  SIGCHLD: ~a left SIGCHLD's handler at #x~x (SaxonC's processor sets SIG_DFL); SBCL's restored, or every child's exit waits PROCESS-WAIT's 10 s~%"
                         label replaced)))
             (clear-suite-scoped-caches)
             (note-suite-retained label)
             (note-system-reloads (format nil "in ~a" label)))
    (error (e)
      (format t "~&  [~A: suite boundary failed — ~A]~%" label e))))

(defun integration-base (&optional (root (asdf:system-source-directory :cl-xml-vocabularies))
                                   (rev "HEAD"))
  "The commit REV's integration started from, as a full SHA, or NIL when
   git cannot say: REV's first-parent line with the leading merges of one
   integration (`Merge … into the iNN integration', the subject the
   integrations write, all naming REV's iNN) stepped over. REV itself when
   it is no such merge — a queue branch, a play tree, main between
   integrations (internal record of 2026-11-09, review H11)."
  (let ((lines (ignore-errors
                (uiop:run-program (list "git" "-C" (namestring root) "log" "--first-parent"
                                        "--format=%H %s" "-n" "200" rev)
                                  :output :lines :ignore-error-status t)))
        (integration nil))
    (flet ((integration-of (subject)
             (let* ((at (search " integration" subject :from-end t))
                    (into (and at (search "into the i" subject :from-end t :end2 at))))
               (and into (= at (- (length subject) (length " integration")))
                    (subseq subject (+ into (length "into the ")) at)))))
      (dolist (line lines (and lines (subseq (first (last lines)) 0 40)))
        (let* ((sha (subseq line 0 (min 40 (length line))))
               (of (integration-of (subseq line (min 41 (length line))))))
          (cond ((and of (or (null integration) (string= of integration)))
                 (setf integration of))
                (t (return sha))))))))

(defun report-complement-age (complement &key (stream *standard-output*)
                                              (root (asdf:system-source-directory :cl-xml-vocabularies))
                                              (base (integration-base root)))
  "Print the complement pass's commit (the root's commit attribute of
   COMPLEMENT, data/complement-pass.xml) beside the integration base
   (INTEGRATION-BASE), and say STALE when the complement is older: a proper
   ancestor of the base, or no ancestor of it at all. LOWER-LIMIT joins
   this gate's outcomes with the complement's, so an old complement holds
   cases the engine may since have moved (internal record of 2026-11-09, review H11: i69a
   joined b6cd82e5, twelve days old). Returns :CURRENT, :STALE or NIL (no
   complement, or git could not say). An advisory line, never a red."
  (let* ((head (and (probe-file complement)
                    (with-open-file (in complement :external-format :utf-8)
                      (let ((buf (make-string 2048)))
                        (subseq buf 0 (read-sequence buf in))))))
         (at (and head (search "commit=\"" head)))
         (commit (and at (subseq head (+ at 8) (position #\" head :start (+ at 8)))))
         (started (let ((s (and head (search "started=\"" head))))
                    (and s (subseq head (+ s 9) (position #\" head :start (+ s 9)))))))
    (when (and commit base)
      (flet ((git-ok (&rest args)
               (zerop (nth-value 2 (uiop:run-program (list* "git" "-C" (namestring root) args)
                                                     :ignore-error-status t :output nil :error-output nil)))))
        (let* ((same (git-ok "merge-base" "--is-ancestor" base commit))
               (older (git-ok "merge-base" "--is-ancestor" commit base))
               (status (if same :current :stale)))
          (format stream "  LOWER-LIMIT-COMPLEMENT: commit ~a~@[ (~a)~], integration base ~a~:[~; — STALE: ~:[not an ancestor of~;older than~] the integration base; re-run the complement pass~]~%"
                  commit started (subseq base 0 8) (eq status :stale) older)
          status)))))

(defun report-lower-limit (&key (stream *standard-output*)
                                (complement (merge-pathnames "data/complement-pass.xml"
                                                             (asdf:system-source-directory :cl-xml-vocabularies))))
  "The lower limit on engine gaps, from this gate's own outcomes
   (*GATE-CASE-ROWS*) and the latest complement pass (COMPLEMENT,
   data/complement-pass.xml), by tools/outcome-oracle.lisp's
   LOWER-LIMIT-OF-ROWS — the rule the graph's lower-limit.rq states: a case's
   latest measured outcome. Prints the line tools/play-worktree.sh books as
   the ledger's lower_limit_causes / lower_limit_cases columns (afl-tog T6,
   2026-10-22):

     LOWER-LIMIT: gap causes 201, cases 2174 (this gate + complement 2026-10-22T03:08:14Z)

   and writes <lower-limit> to the results stream. Without a results stream
   there are no rows, and it prints nothing: a ledger row then leaves the
   columns empty rather than booking a zero. Returns (values CAUSES CASES)
   or NIL."
  (when *gate-case-rows*
    (handler-case
        (progn
          (unless (find-package "OUTCOME-ORACLE")
            (load (merge-pathnames "tools/outcome-oracle.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (let* ((rows-fn (find-symbol "OUTCOME-ROWS" "OUTCOME-ORACLE"))
                 (limit-fn (find-symbol "LOWER-LIMIT-OF-ROWS" "OUTCOME-ORACLE"))
                 (complement-rows (and (probe-file complement) (funcall rows-fn (list complement))))
                 (complement-started (second (first complement-rows)))
                 (rows (append *gate-case-rows* complement-rows))
                 ;; the CORE figure leaves out the cases that need an
                 ;; optional extension (+OPTIONAL-EXTENSION-SETS+, test/
                 ;; cause-classes.lisp); the figure with them is printed beside
                 (extension-p (find-symbol "OPTIONAL-EXTENSION-CASE-P" "CL-XML-VOCABULARIES/TEST"))
                 (core (if (and extension-p (fboundp extension-p))
                           (remove-if (lambda (r) (funcall extension-p (nth 4 r) (nth 5 r))) rows)
                           rows)))
            (multiple-value-bind (causes cases) (funcall limit-fn core)
              (format stream "  LOWER-LIMIT: gap causes ~D, cases ~D (this gate~@[ + complement ~A~])~%"
                      causes cases complement-started)
              (%gate-results "LOWER-LIMIT" causes cases :complement complement-started)
              ;; …and beside it the figure with the optional extensions in
              ;; scope: their sets' cases, and the decided-scope causes under
              ;; optional-extension/ counted back as gaps (WITH-EXTENSIONS-
              ;; AS-GAPS, intel-ex E4; one figure for the x86-64 Linux machine day12's sets and
              ;; intel-ex's causes, 2026-10-23)
              (multiple-value-bind (all-causes all-cases)
                  (funcall limit-fn
                           (let ((as-gaps (find-symbol "WITH-EXTENSIONS-AS-GAPS" "CL-XML-VOCABULARIES/TEST")))
                             (if (and as-gaps (fboundp as-gaps)) (funcall as-gaps rows) rows)))
                (format stream "  LOWER-LIMIT-WITH-EXTENSIONS: gap causes ~D, cases ~D (the optional extensions' cases too)~%"
                        all-causes all-cases))
              ;; …and the complement's commit, STALE when older than this
              ;; integration's base (internal record of 2026-11-09, review H11)
              (when complement-rows
                (report-complement-age complement :stream stream))
              (values causes cases))))
      (error (e)
        (format stream "  [lower limit not computed: ~A]~%"
                (let ((s (princ-to-string e))) (subseq s 0 (min 120 (length s)))))
        nil))))

(defun %home-url-scan (root &optional git)
  "Run tools/home-url-scan.sh over ROOT, with GIT (a path) as the scan's git
   when given (HOME_URL_GIT). (values KIND OUTPUT COUNTS): KIND :SCANNED, its
   summary's four COUNTS (hits allowed declared violations); :NO-PCRE, the
   scan's exit 4 and its `SKIP' line — this git cannot search with -P, which
   says nothing about the tree; :FAILED, anything else — a missing scan,
   exit 3, output without its summary. internal record of 2026-11-05 S9 (internal record of 2026-11-05 Q6): until
   then a git without PCRE was one failure, like any other refusal."
  (let ((scan (merge-pathnames "tools/home-url-scan.sh" root)))
    (if (not (probe-file scan))
        (values :failed (format nil "~a is missing" scan) nil)
        (multiple-value-bind (out err code)
            ;; HOME_URL_GIT put in the scan's environment here, not by env(1)
            ;; (internal record of 2026-12-15); the scan itself is the shell script under test
            (uiop:run-program (list "sh" (namestring scan) (namestring root))
                              :environment (harness-os:environment-with
                                            (and git (list (format nil "HOME_URL_GIT=~a" git))))
                              :output :string :error-output :output :ignore-error-status t)
          (declare (ignore err))
          (let* ((lines (uiop:split-string out :separator '(#\Newline)))
                 (summary (find-if (lambda (l) (search "home-url-scan " l)) lines))
                 (counts (and summary
                              (remove nil (mapcar (lambda (s) (parse-integer s :junk-allowed t))
                                                  (uiop:split-string summary :separator " "))))))
            (cond ((and (eql code 4) (find-if (lambda (l) (search "home-url-scan: SKIP" l)) lines))
                   (values :no-pcre out nil))
                  ((= (length counts) 4) (values :scanned out counts))
                  (t (values :failed out nil))))))))

(defun home-url-suite (&optional (root (asdf:system-source-directory :cl-xml-vocabularies)))
  "The home-url suite (2026-10-23; David, 2026-10-22: \"make sure urls are
   system agnostic\"): tools/home-url-scan.sh over ROOT. A hosting service,
   organisation or account may be written only on the :homepage /
   :source-control lines of cl-xml-vocabularies.asd, or where
   tools/home-url-allowlist.txt names a third-party source that IS the
   source, with its reason. Returns (values PASSED FAILED SKIPPED): the hits
   declared or allowed, and the violations, each printed FILE:LINE. A missing
   scan, or output without its summary line, is one failure, never a silent
   pass.

   A host whose git has no PCRE cannot run the scan: one SKIP, its reason
   printed, not a failure (internal record of 2026-11-05 S9, internal record of 2026-11-05 Q6; the x86-64 Intel Mac's Apple
   git). Any other refusal is still a failure. Both are asked every run of
   two stub gits (%HOME-URL-SCAN's GIT), so the detection is tested without
   changing this host's git: one that refuses -P as an Apple git does must
   read :NO-PCRE, one that fails otherwise :FAILED; each a pass, or a
   failure naming what it read.

   Then the publication pins (%SNAPSHOT-PINS, internal record of 2026-11-22): the snapshot
   builder's refusals and its NOT_PUBLISHED, over a synthetic repository."
  (let ((passed 0) (failed 0) (skipped 0)
        (stubs (merge-pathnames (format nil "home-url-stubs-~d-~d/" (get-universal-time) (random 1000000))
                                (uiop:temporary-directory))))
    (multiple-value-bind (kind out counts) (%home-url-scan root)
      (ecase kind
        (:scanned (destructuring-bind (hits allowed declared violations) counts
                    (declare (ignore hits))
                    (when (plusp violations) (format t "~&~a" out))
                    (incf passed (+ allowed declared))
                    (incf failed violations)))
        (:no-pcre (format t "~&  home-url: skipped — ~a" (string-trim '(#\Newline) out))
                  (incf skipped))
        (:failed (format t "~&  home-url: no summary from the scan:~%~a" out)
                 (incf failed))))
    (unwind-protect
         (progn
           (ensure-directories-exist stubs)
           (loop for (name script expected) in
                 '(("no-pcre" "#!/bin/sh
for a in \"$@\"; do [ \"$a\" = -P ] && { echo 'fatal: cannot use Perl-compatible regexes when not compiled with USE_LIBPCRE' >&2; exit 128; }; done
exec git \"$@\"
" :no-pcre)
                   ("broken" "#!/bin/sh
echo 'fatal: unable to read index file' >&2; exit 128
" :failed))
                 do (let ((stub (merge-pathnames name stubs)))
                      (with-open-file (s stub :direction :output :if-exists :supersede)
                        (write-string script s))
                      (harness-os:set-executable stub)
                      (let ((got (%home-url-scan root (namestring stub))))
                        (if (eq got expected)
                            (incf passed)
                            (progn (incf failed)
                                   (format t "~&  home-url: a ~a git read ~s, not ~s~%" name got expected)))))))
      (ignore-errors (uiop:delete-directory-tree stubs :validate t)))
    (multiple-value-bind (p f s) (%snapshot-pins root)
      (incf passed p) (incf failed f) (incf skipped s))
    (values passed failed skipped)))

(defun %snapshot-pins (root)
  "The publication pins (internal record of 2026-11-22, internal record of 2026-11-22; decisions of 2026-11-21, 2026-11-21 and 2026-11-22),
   in the home-url suite beside the scan they lean on. (values PASSED
   FAILED SKIPPED). Text: NOT_PUBLISHED in tools/public-snapshot.sh names
   docs/saxon-ee-answers/, internal record docs/investigations/, docs/decisions/ (the
   decisions register, decision of 2026-12-06), internal record docs/rules.md, internal record docs/view/,
   experiments/ and specs/ (decision of 2026-11-30, internal record of 2026-12-01: a planted spec copy,
   top level and a draft, is dropped like the others); the dependents table is not tracked; the vendor-url
   system property is the primary .asd's :homepage (decision of 2026-11-22's other
   pin, the XF2 booking's placeholder host, is in that system's own suite:
   the gate reaches it through one entry). Then the builder itself, over
   a synthetic repository in a temporary directory, its scan's git a stub
   that refuses -P as a git without PCRE does, so every host takes the
   perl fallback: with perl, it builds, dropping exactly the pinned paths
   and the agent file; with SNAPSHOT_PERL naming no perl, it refuses with
   exit 5 and the SKIPPED line, building nothing; with a foreign host URL
   committed, exit 4. A host without perl skips the first. Nothing is
   pushed: the builder configures no remote. internal record of 2026-11-30 (decision of 2026-11-29):
   the builder takes the private pattern list as its third argument — the
   pins' own, in the scratch directory, naming nothing real — and refuses
   (exit 2) without one or with one inside the source tree; a Markdown and
   a Lisp file citing the synthetic record are published with their prose
   citations rewritten to `internal record ID', the Lisp keyword kept and
   the source tree untouched; each hygiene kind planted alone (home path,
   LAN host, credential, and the list's client, host and person) is
   refused, exit 6, its kind named and a private value never shown; an
   allowlist clears a generic hit and one naming a private kind is refused.
   The synthetic record is plan-9001, which no real record is, so the real
   snapshot's rewrite leaves these pins as they are. internal record of 2026-12-14 (decision
   2486): the register is held by default (REGISTER, its own switch beside
   NOT_PUBLISHED); over a planted register with one synthetic row (9001,
   which no real row is) and a page linking it: held, docs/decisions/ is
   dropped and the link reads as the row's date, an HTML anchor to the row
   refuses (exit 8), and a page added under docs/decisions/ refuses (exit
   2); with SNAPSHOT_REGISTER=published the register ships and the link is
   mapped to a published commit holding the row, or refused (exit 8) when
   none does; any other value is a usage refusal (exit 2)."
  (let* ((passed 0) (failed 0) (skipped 0)
         (builder (merge-pathnames "tools/public-snapshot.sh" root))
         (scratch (merge-pathnames (format nil "snapshot-pins-~d-~d/" (get-universal-time) (random 1000000))
                                   (uiop:temporary-directory)))
         (src (merge-pathnames "src/" scratch))
         (stub (merge-pathnames "no-pcre-git" scratch))
         (private (merge-pathnames "private-patterns.txt" scratch))
         (pinned '("docs/saxon-ee-answers/a.answer.txt" "docs/investigations/plan-9001.xml"
                   ;; decision of 2026-12-06 (internal record of 2026-12-06): the decisions register's private
                   ;; page; the register itself publishes (decision of 2026-12-08, internal record of 2026-12-08)
                   "docs/decisions/register.md"
                   "docs/rules.md" "docs/view/index.md" "experiments/lab.lisp" "CLAUDE.md"
                   ;; decision of 2026-11-30 (internal record of 2026-12-01): a spec copy, top level and
                   ;; a draft, never reaches a snapshot
                   "specs/planted-rec.xml" "specs/drafts/planted-draft.xml")))
    (labels ((cell (ok fmt &rest args)
               (if ok
                   (incf passed)
                   (progn (incf failed) (format t "~&  home-url: snapshot pin FAILED — ~?~%" fmt args))))
             (run (env &rest argv)
               (multiple-value-bind (out err code)
                   ;; ENV put in the program's environment here, not by
                   ;; env(1) (internal record of 2026-12-15)
                   (uiop:run-program argv :environment (harness-os:environment-with env)
                                          :output :string :error-output :output :ignore-error-status t)
                 (declare (ignore err))
                 (values out code)))
             (put (rel text)
               (let ((p (if (pathnamep rel) rel (merge-pathnames rel src))))
                 (ensure-directories-exist p)
                 (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
                   (write-string text s))))
             (git (&rest args)
               (apply #'run nil "git" "-C" (namestring src) "-c" "user.name=pins" "-c" "user.email=pins@invalid" args))
             (build (name env &optional (patterns private))
               (apply #'run env (list "sh" (namestring builder) name (namestring src) (namestring patterns)
                                      (namestring (merge-pathnames "pub/" scratch)))))
             (published (name rel)
               (run nil "git" (format nil "--git-dir=~a" (namestring (merge-pathnames (format nil "pub/~a.git" name) scratch)))
                    "show" (format nil "main:~a" rel))))
      (if (not (probe-file builder))
          (cell nil "~a is missing" builder)
          (unwind-protect
               (let ((text (uiop:read-file-string builder))
                     (no-pcre (format nil "HOME_URL_GIT=~a" (namestring stub))))
                 (dolist (glob '("docs/saxon-ee-answers/*" "docs/investigations/*"
                                 ;; the register's private pages and stylesheets only; the
                                 ;; register, its grammar and its render publish (decision of 2026-12-08)
                                 "docs/decisions/register.md" "docs/decisions/*.xsl"
                                 "docs/decisions/queue.md" "docs/decisions/defaults.md"
                                 "docs/rules.md" "docs/view/*" "experiments/*" "specs/*"))
                   (cell (search (format nil "~%~a" glob) text) "NOT_PUBLISHED does not name ~a" glob))
                 (cell (notany (lambda (end) (search (format nil "~%docs/decisions/*~a" end) text))
                               (list #\Newline #\'))
                       "NOT_PUBLISHED names docs/decisions/*: the register would not publish (decision of 2026-12-08)")
                 ;; decision of 2026-12-14 (internal record of 2026-12-14): the register is HELD by
                 ;; default, under its own switch, until David has reviewed
                 ;; its render; releasing it changes this cell (one edit)
                 (cell (and (search (format nil "~%REGISTER=${SNAPSHOT_REGISTER:-held}~%") text)
                            (search (format nil "~%REGISTER_HELD='docs/decisions/*'~%") text))
                       "the builder does not hold the register by default (REGISTER held, REGISTER_HELD docs/decisions/*; decision of 2026-12-14)")
                 (cell (string= "" (run nil "git" "-C" (namestring root) "ls-files" "--"
                                        "data/dependents-smoke.sexp" "data/local/"))
                       "the dependents table is tracked; it is a local file (decision of 2026-11-21)")
                 (let ((props (find-symbol "+XSL-SYSTEM-PROPERTIES+" "CL-XML-VOCABULARIES/FN")))
                   (if (and props (boundp props))
                       (cell (equal (cdr (assoc "vendor-url" (symbol-value props) :test #'equal))
                                    (asdf:system-homepage (asdf:find-system "cl-xml-vocabularies")))
                             "vendor-url is not the primary .asd's :homepage (decision of 2026-11-21)")
                       (incf skipped)))
                 (dolist (rel (list* "cl-xml-vocabularies.asd" "README.md" "docs/kept.md" pinned))
                   (put rel (if (string= rel "cl-xml-vocabularies.asd")
                                (format nil "(defsystem \"cl-xml-vocabularies\")~%")
                                (format nil "~a~%" rel))))
                 (put stub "#!/bin/sh
for a in \"$@\"; do [ \"$a\" = -P ] && { echo 'fatal: cannot use Perl-compatible regexes when not compiled with USE_LIBPCRE' >&2; exit 128; }; done
exec git \"$@\"
")
                 (run nil "chmod" "+x" (namestring stub))
                 ;; the pins' own private list, outside the source tree:
                 ;; names nothing real (internal record of 2026-11-30)
                 (put private (format nil "client~C\\bzzplantclient\\b~%host~C\\bzzplanthost\\b~%person~Czz-planted-person@example\\.invalid~%"
                                      #\Tab #\Tab #\Tab))
                 (run nil "git" "init" "-q" (namestring src))
                 (git "add" "-A")
                 (git "commit" "-q" "-m" "pins")
                 (if (eql 0 (nth-value 1 (run nil "sh" "-c" "command -v perl")))
                     (multiple-value-bind (out code) (build "fallback" (list no-pcre))
                       (cell (and (eql code 0) (search "searching again with perl" out)
                                  (every (lambda (p) (search (format nil "dropped: ~a~%" p) out)) pinned)
                                  (search (format nil "files 3~Cdropped ~d" #\Tab (length pinned)) out))
                             "a no-PCRE git with perl: exit ~a, not a build of 3 files dropping the ~d pinned paths:~%~a"
                             code (length pinned) out))
                     (incf skipped))
                 (multiple-value-bind (out code) (build "noperl" (list no-pcre "SNAPSHOT_PERL=/nonexistent/perl"))
                   (cell (and (eql code 5) (search "HOST-URL SCAN SKIPPED" out)
                              (not (probe-file (merge-pathnames "pub/noperl.git/" scratch))))
                         "no PCRE and no perl: exit ~a, not 5 with nothing built:~%~a" code out))
                 ;; internal record of 2026-11-30: the private list is an argument, never a
                 ;; default, and never a file inside the source tree
                 (multiple-value-bind (out code)
                     (run (list no-pcre) "sh" (namestring builder) "nopriv" (namestring src))
                   (cell (and (eql code 2) (search "usage" out))
                         "no private pattern list: exit ~a, not 2 (usage):~%~a" code out))
                 (let ((inside (merge-pathnames "inside-patterns.txt" src)))
                   (put inside (format nil "client~C\\bzzplantclient\\b~%" #\Tab))
                   (multiple-value-bind (out code) (build "inside" (list no-pcre) inside)
                     (cell (and (eql code 2) (search "REFUSING" out)
                                (not (probe-file (merge-pathnames "pub/inside.git/" scratch))))
                           "a private list inside the source tree: exit ~a, not 2:~%~a" code out))
                   (delete-file inside))
                 (if (eql 0 (nth-value 1 (run nil "sh" "-c" "command -v perl")))
                     (progn
                       ;; the citations: prose rewritten, an identifier
                       ;; kept, the source tree untouched
                       (let ((md (format nil "See plan-9001 and internal record docs/investigations/plan-9001.xml.~%"))
                             (lisp (format nil "(defun f () \"Cites plan-9001 here.\" :plan-9001)~%;; and plan-9001 again~%")))
                         (put "docs/cites.md" md)
                         (put "src/cites.lisp" lisp)
                         (git "add" "-A")
                         (git "commit" "-q" "-m" "cites")
                         (multiple-value-bind (out code) (build "cites" (list no-pcre))
                           (cell (and (eql code 0) (search (format nil "~Crewritten 2~C" #\Tab #\Tab) out)
                                      (string= (published "cites" "docs/cites.md")
                                               (format nil "See internal record plan-9001 and internal record plan-9001.~%"))
                                      (string= (published "cites" "src/cites.lisp")
                                               (format nil "(defun f () \"Cites internal record plan-9001 here.\" :plan-9001)~%;; and internal record plan-9001 again~%"))
                                      (string= (uiop:read-file-string (merge-pathnames "docs/cites.md" src)) md)
                                      (string= (uiop:read-file-string (merge-pathnames "src/cites.lisp" src)) lisp))
                                 "the citations: exit ~a, not a build rewriting the two prose citations (and only them), the source untouched:~%~a"
                                 code out)))
                       ;; decision of 2026-11-30 (internal record of 2026-12-01): SNAPSHOT_ADD adds a
                       ;; file the tip lacks, says so in the output and the
                       ;; commit's message, and never replaces one it has
                       (let ((licence (merge-pathnames "added-licence.txt" scratch))
                             (text (format nil "MIT License (planted)~%")))
                         (put licence text)
                         (multiple-value-bind (out code)
                             (build "added" (list no-pcre (format nil "SNAPSHOT_ADD=LICENSE=~a" (namestring licence))))
                           (cell (and (eql code 0) (search (format nil "  added: LICENSE~%") out)
                                      (string= (published "added" "LICENSE") text)
                                      (search "Added to the source tip: LICENSE."
                                              (run nil "git" (format nil "--git-dir=~a" (namestring (merge-pathnames "pub/added.git/" scratch)))
                                                   "log" "-1" "--format=%B" "main")))
                                 "an added LICENSE: exit ~a, not a build carrying it, printed and named in the commit:~%~a" code out))
                         (multiple-value-bind (out code)
                             (build "replace" (list no-pcre (format nil "SNAPSHOT_ADD=README.md=~a" (namestring licence))))
                           (cell (and (eql code 2) (search "REFUSING" out)
                                      (not (probe-file (merge-pathnames "pub/replace.git/" scratch))))
                                 "an added path the tip has: exit ~a, not 2 with nothing built:~%~a" code out)))
                       ;; decision of 2026-12-14 (internal record of 2026-12-14): the register both ways. Held
                       ;; (the default), docs/decisions/ is dropped and a linked
                       ;; number is written as its row's date; an HTML anchor to
                       ;; the register, which the rewrite leaves, refuses (8); an
                       ;; added page under docs/decisions/ refuses (2). Published,
                       ;; the register ships and the link is mapped to a published
                       ;; commit holding the row, or refused (8) when none does.
                       (let* ((reg (format nil "<register xmlns=\"urn:cl-xml-vocabularies:decisions\">~%  <row n=\"9001\" date=\"2026-01-02\">~%    <question>q9001</question>~%  </row>~%</register>~%"))
                              (pubreg (merge-pathnames "pubreg.git" scratch))
                              (page (merge-pathnames "added-page.md" scratch))
                              (sha (progn (put "docs/decisions/register.xml" reg)
                                          (git "add" "-A")
                                          (git "commit" "-q" "-m" "register")
                                          (string-trim '(#\Newline) (git "rev-parse" "HEAD"))))
                              (uri (format nil "rev:cl-xml-vocabularies@~a/docs/decisions/register.xml#xmlns(d=urn:cl-xml-vocabularies:decisions)xpointer(/d:register/d:row[@n='~d'])" sha 9001)))
                         (put "docs/linked.md" (format nil "As [decision 9001](~a) says.~%" uri))
                         (put page (format nil "# 9001~%"))
                         (git "add" "-A")
                         (git "commit" "-q" "-m" "linked")
                         (run nil "git" "clone" "-q" "--bare" (namestring src) (namestring pubreg))
                         (multiple-value-bind (out code) (build "held" (list no-pcre))
                           (cell (and (eql code 0) (search "the decisions register is held" out)
                                      (search (format nil "dropped: docs/decisions/register.xml~%") out)
                                      (not (eql 0 (nth-value 1 (published "held" "docs/decisions/register.xml"))))
                                      (string= (published "held" "docs/linked.md") (format nil "As decision of 2026-01-02 says.~%")))
                                 "the register held: exit ~a, not a build without docs/decisions/ and the link written as its row's date:~%~a" code out))
                         (multiple-value-bind (out code)
                             (build "held-add" (list no-pcre (format nil "SNAPSHOT_ADD=docs/decisions/9001.md=~a" (namestring page))))
                           (cell (and (eql code 2) (search "REFUSING" out)
                                      (not (probe-file (merge-pathnames "pub/held-add.git/" scratch))))
                                 "the register held, a page added under docs/decisions/: exit ~a, not 2 with nothing built:~%~a" code out))
                         (multiple-value-bind (out code)
                             (build "published" (list no-pcre "SNAPSHOT_REGISTER=published"
                                                      (format nil "SNAPSHOT_REV_REPOS=~a" (namestring pubreg))))
                           (cell (and (eql code 0)
                                      (string= (published "published" "docs/decisions/register.xml") reg)
                                      ;; the newest published commit holding the row: the clone's HEAD
                                      (search (format nil "[decision 9001](rev:pubreg@~a/docs/decisions/register.xml#"
                                                      (string-trim '(#\Newline) (git "rev-parse" "HEAD")))
                                              (published "published" "docs/linked.md")))
                                 "the register published: exit ~a, not a build carrying it with the link mapped to the published commit:~%~a" code out))
                         (multiple-value-bind (out code)
                             (build "unmapped" (list no-pcre "SNAPSHOT_REGISTER=published"
                                                     (format nil "SNAPSHOT_REV_REPOS=~a" (namestring (merge-pathnames "none.git" scratch)))))
                           (cell (and (eql code 8) (search "UNMAPPABLE docs/linked.md: decision 9001" out)
                                      (not (probe-file (merge-pathnames "pub/unmapped.git/" scratch))))
                                 "the register published, no published commit holding the row: exit ~a, not 8 naming the link:~%~a" code out))
                         (multiple-value-bind (out code) (build "badswitch" (list no-pcre "SNAPSHOT_REGISTER=maybe"))
                           (cell (and (eql code 2) (search "SNAPSHOT_REGISTER is held or published" out))
                                 "SNAPSHOT_REGISTER neither held nor published: exit ~a, not 2 (usage):~%~a" code out))
                         (put "docs/anchor.xhtml" (format nil "<p>As <a href=\"~a\">decision 9001</a> says.</p>~%" uri))
                         (git "add" "-A")
                         (git "commit" "-q" "-m" "anchor")
                         (multiple-value-bind (out code) (build "anchor" (list no-pcre))
                           (cell (and (eql code 8) (search "HELD docs/anchor.xhtml: decision 9001" out)
                                      (not (probe-file (merge-pathnames "pub/anchor.git/" scratch))))
                                 "the register held, an HTML anchor to it: exit ~a, not 8 naming it:~%~a" code out))
                         (git "rm" "-q" "docs/decisions/register.xml" "docs/linked.md" "docs/anchor.xhtml")
                         (git "commit" "-q" "-m" "unplanted"))
                       ;; the hygiene scan: each kind planted alone is
                       ;; refused, a private one shown as a count only (every
                       ;; planted text assembled here, so this file holds none)
                       (loop for (kind rel text value)
                               in (list (list "home-path" "zz/home.lisp" (format nil ";; /~a/~a/src/x.lisp~%" "Users" "zzplantuser") nil)
                                        (list "lan-host" "zz/lan.lisp" (format nil ";; built on ~a.~a~%" "zzbox" "local") nil)
                                        (list "credential" "zz/key.pem" (format nil "-----BEGIN ~a PRIVATE KEY-----~%MIIB~%" "RSA") nil)
                                        (list "private:client" "zz/client.lisp" (format nil ";; for the ~a project~%" "zzplantclient") "zzplantclient")
                                        (list "private:host" "zz/host.lisp" (format nil ";; run on ~a~%" "zzplanthost") "zzplanthost")
                                        (list "private:person" "zz/person.txt" (format nil "contact: ~a@~a~%" "zz-planted-person" "example.invalid") "zz-planted-person"))
                             for i from 1
                             do (put rel text)
                                (git "add" "-A")
                                (git "commit" "-q" "-m" kind)
                                (multiple-value-bind (out code) (build (format nil "hygiene-~d" i) (list no-pcre))
                                  (cell (and (eql code 6) (search "HYGIENE FINDING" out) (search kind out)
                                             (or (null value) (not (search value out)))
                                             (not (probe-file (merge-pathnames (format nil "pub/hygiene-~d.git/" i) scratch))))
                                        "a planted ~a: exit ~a, not 6 naming the kind~:[~; and never the value~], nothing built:~%~a"
                                        kind code value out))
                                (git "rm" "-q" rel)
                                (git "commit" "-q" "-m" "unplanted"))
                       ;; the allowlist clears a generic hit, and refuses
                       ;; to name a private kind
                       (let ((allow (merge-pathnames "allow.txt" scratch))
                             (allow-private (merge-pathnames "allow-private.txt" scratch)))
                         (put allow (format nil "lan-host~Czz/*~Czzbox\\.local~Cthe pins' template host~%" #\Tab #\Tab #\Tab))
                         (put allow-private (format nil "client~Czz/*~C.*~Cnever~%" #\Tab #\Tab #\Tab))
                         (put "zz/lan.lisp" (format nil ";; built on ~a.~a~%" "zzbox" "local"))
                         (git "add" "-A")
                         (git "commit" "-q" "-m" "allowed")
                         (multiple-value-bind (out code)
                             (build "allowed" (list no-pcre (format nil "SNAPSHOT_HYGIENE_ALLOW=~a" (namestring allow))))
                           (cell (and (eql code 0) (search "1 allowed, 0 violation" out))
                                 "an allowed generic hit: exit ~a, not a build:~%~a" code out))
                         (multiple-value-bind (out code)
                             (build "allow-private" (list no-pcre (format nil "SNAPSHOT_HYGIENE_ALLOW=~a" (namestring allow-private))))
                           (cell (and (eql code 6) (search "HYGIENE SCAN FAILED" out))
                                 "an allowlist naming a private kind: exit ~a, not 6 (the scan refuses it):~%~a" code out))
                         (git "rm" "-q" "zz/lan.lisp")
                         (git "commit" "-q" "-m" "unplanted")))
                     (incf skipped 17))
                 (put "zz/url.txt" (format nil "https://~a/~a~%" "github.com" "planted-org"))
                 (git "add" "-A")
                 (git "commit" "-q" "-m" "planted")
                 (multiple-value-bind (out code) (build "planted" (list no-pcre))
                   (cell (and (eql code 4) (search "HOST URL OUTSIDE THE DECLARED PLACE" out))
                         "a planted foreign URL: exit ~a, not 4:~%~a" code out)))
            (uiop:delete-directory-tree scratch :validate t :if-does-not-exist :ignore))))
    (values passed failed skipped)))

(defun %harvesting (corpus thunk)
  "THUNK — a corpus suite's body — with the certain argument type errors its
   cases raise at the engine's static check harvested under CORPUS
   (tools/static-arg-probe.lisp CALL-HARVESTING), for the
   static-argument-differential suite after the last corpus suite (internal record of 2026-11-06
   S2: it replaced a classifier-only pass that parsed every case again,
   about 290 s). THUNK alone when the probe is not loaded."
  (let ((harvest (and (find-package "STATIC-ARG-PROBE")
                      (find-symbol "CALL-HARVESTING" "STATIC-ARG-PROBE"))))
    (if (and harvest (fboundp harvest))
        (funcall harvest corpus thunk)
        (funcall thunk))))

(defun %differential-verdict (label disagreements control &key (stream *standard-output*))
  "A differential tool's (values DISAGREEMENTS CONTROL-DISAGREEMENTS) as a
   suite's counts: two cells, `no disagreement' and `the control disagrees'
   (a comparison whose control agrees cannot see what it is for), each a
   pass or a fail, and every disagreement one more fail (internal record of 2026-11-09)."
  (let ((agrees (eql disagreements 0))
        (sees (and (integerp control) (plusp control))))
    (format stream "~&  ~a: ~d disagreement~:p, control ~d~:[ — the CONTROL AGREES: the comparison cannot see a difference~;~]~%"
            label disagreements control sees)
    (values (+ (if agrees 1 0) (if sees 1 0))
            (+ (if (integerp disagreements) disagreements 1) (if sees 0 1)))))

(defun partial-validation-differential-suite (&key log-directory)
  "The partial-validation-differential suite's gate-facing (values PASS
   FAIL): XSD:PARTIAL-VALIDATE against the tree validators
   (tools/partial-validation-differential.lisp; internal record of 2026-11-09), judged by
   %DIFFERENTIAL-VERDICT, its RUN in a FRESH CHILD through
   RUN-SUITE-IN-CHILD-RETRYING (VALIDATION-DIFFERENTIALS:PARTIAL). RUN
   re-runs RUN-XSD-TESTS, and its fixtures redefine test vocabularies whose
   URIs cl-xml-xmlns keeps after the package is deleted: gate i74a, in the
   image that had run xsd-test, was refused `namespace
   \"http://example.com/test/dsv-basic\" already finds package NIL'
   (internal record of 2026-11-09 S4). A child that died answers no :JUDGED, and its (0 1)
   stands."
  (multiple-value-bind (disagreements control judged)
      (run-suite-in-child-retrying "partial-validation-differential" "test/validation-differentials.lisp"
                                   "VALIDATION-DIFFERENTIALS"
                                   '("cl-xml-vocabularies/xquery" "cl-xml-vocabularies/test"
                                     "cl-xml-vocabularies/xsd-test" "cl-xml-vocabularies/dom-stp")
                                   :entry "PARTIAL" :log-directory log-directory)
    (if (eq judged :judged)
        (%differential-verdict "partial-validation-differential" disagreements control)
        (values disagreements control))))

(defparameter +advisory-cap+ 0
  "The most consing and skip advisories (CL-XML-VOCABULARIES/TEST
   *ADVISORIES*: a set under half its consing ceiling, under its skip
   ceiling) a run may leave outstanding before suite advisory-cap is red
   (internal record of 2026-11-09, review G8, David's decision of 2026-11-09: the exact-count ledgers'
   drained lines are red; consing and skips stay advisory, with a cap).
   Chosen from gate i69a's 54 tighten/DRAINED lines: 3 were docstring-records
   DRAINED and the rest of the non-consing ones crap's cc TIGHTEN / gone
   lines, all red now (and re-emitted); what is left is the consing and skip
   advisories, 44 — the count gate i70a (55b8ada9, 2026-11-09) printed: 24
   xslt30 and 7 qt3 consing, 7 qt4 and 6 xslt40 tighten-skip. The cap is the
   count the gate already carries, so no NEW advisory can join without one
   being booked away. A CEILING THAT ONLY FALLS: lower it in the commit that
   books advisories away. Lowered 44 -> 29 by internal record of 2026-11-09 (2026-11-09): the
   function and normalize-unicode consing ceilings re-booked (2) and the 4.0
   skip ceilings booked as measured (13), leaving i71a's 22 xslt30 and 7
   qt3 consing advisories. Lowered 29 -> 2 by integration i75 (2026-11-10):
   gate i75a carried 32: 22 xslt30 and 7 qt3 consing advisories, and three
   skip ceilings that internal record of 2026-11-09 S2 drained. All 32 were re-booked, plus
   construct-node, from a gate-order reading of the repaired tree
   (xquery-tests through advisory-cap in one image). Every consing row
   re-booked read within 10% of gate i75a's figure. That reading still
   carries 2, fn/collection and prod/ContextItemDecl: there a one-time cost
   that the full gate charges to them (4.9 and 7.3 MB) is paid earlier (2.4
   and 1.3 MB), so they are not booked from it. The cap is the count that
   reading carries. Kept at 2 by internal record of 2026-11-10 (2026-11-10, David's decision
   184): with the IR-shape recording out of every set's figure, the
   repaired tree's gate-order reading carried 12 (7 xslt30, 5 qt3 consing);
   every row it printed lower was re-booked (fn/nilled.xml excepted, which
   xqueryx-tests' EL5 pins), and a second gate-order image carries 2, the
   same two, still not booked from gate order, so the cap does not fall.
   Lowered 2 -> 0 (2026-11-11, David's decision of 2026-11-11): internal record of 2026-11-11 warmed the
   one-time costs, so full gates i81a, i81b and i82a read those two as gate
   order does (2.4 and 1.3 MB); both rows are booked from them (4 and 2
   MB), and no advisory is left outstanding.")

(defun judge-advisory-cap (advisories &key (cap +advisory-cap+) (stream *standard-output*))
  "Suite advisory-cap: ADVISORIES, the run's (SUITE TEXT) list, against CAP.
   Prints the count per suite and the total; (values 1 0) when at most CAP
   are outstanding, else (values 0 1) with every one listed."
  (let ((by-suite '()))
    (dolist (a advisories)
      (let ((cell (assoc (first a) by-suite :test #'string=)))
        (if cell (incf (cdr cell)) (push (cons (first a) 1) by-suite))))
    (format stream "~&  advisory-cap: ~d outstanding (cap ~d)~:[~;:~{ ~a ~d~^,~}~]~%"
            (length advisories) cap by-suite
            (loop for (s . n) in (sort by-suite #'string< :key #'car) append (list s n)))
    (cond ((> (length advisories) cap)
           (dolist (a (reverse advisories))
             (format stream "~&    ~a: ~a~%" (first a) (second a)))
           (format stream "~&  advisory-cap: OVER — ~d outstanding, cap ~d. Book the advisories away (re-book the ceiling each names); never raise the cap.~%"
                   (length advisories) cap)
           (values 0 1))
          (t (values 1 0)))))

(defun %asked-labels (shard-labels roster options pseudo)
  "The labels a run must report (internal record of 2026-11-21, decision of 2026-11-15). ROSTER is
   GATE-ROSTER:READ-ROSTER's entries, (NAME . KEY), an entry expected only
   when KEY is NIL or true in OPTIONS (RUN-ALL's keys as a plist); PSEUDO
   the roster's pseudo-suites (crap-load, suite-roster), never asked for.
   SHARD-LABELS NIL, a full run: every expected roster entry. Otherwise the
   shard's labels less the pseudo-suites and those the roster expects only
   under a key OPTIONS lacks; a shard label on no roster entry IS asked
   for. Measured at internal record of 2026-11-21 S1: each real shard's unreported labels are
   exactly its conditional entries and crap-load, so a check against the
   bare label list would fail 21 labels of normal shards."
  (flet ((expected-p (key) (or (null key) (getf options key)))
         (pseudo-p (label) (member label pseudo :test #'string=)))
    (if shard-labels
        (remove-if (lambda (label)
                     (or (pseudo-p label)
                         (let ((entry (assoc label roster :test #'string=)))
                           (and entry (not (expected-p (cdr entry)))))))
                   shard-labels)
        (loop for (name . key) in roster
              when (and (expected-p key) (not (pseudo-p name)))
                collect name))))

(defun %swallowed-for (label swallowed)
  "The entries of SWALLOWED ((TEXT FILE) …, in signal order: errors that
   escaped one of this file's LOADs) that mention LABEL in their text or
   file — a guarded load's file is named after its suite more often than
   not — or, when none does, all of them: what escaped is then said whole
   rather than guessed."
  (or (remove-if-not (lambda (entry)
                       (some (lambda (s) (and s (search label s :test #'char-equal)))
                             entry))
                     swallowed)
      swallowed))

(defun report-unreported (asked results &key shard (swallowed *swallowed*)
                                            (stream *standard-output*) (shown 8))
  "Each label of ASKED (%ASKED-LABELS) with no entry in RESULTS — RUN-ALL's
   entries, a (LABEL :NOT-THIS-SHARD) or (LABEL :LAND-TIME) answer counting
   as one — printed on a line naming it and what escaped this file's
   guarded loads (*SWALLOWED*, at most SHOWN entries, via %SWALLOWED-FOR),
   then the EXPECTED-SUITES total: how many labels were asked for, how many
   reported, how many did not. Returns the entries RUN-ALL pushes: (LABEL 0 1
   NIL) for each missing label, a failure of its own — under a SHARD
   (internal record of 2026-11-21, decision of 2026-11-15; internal record of 2026-11-20's R3: a shard whose guarded load
   swallowed spec-rule-conformance's error read TOTAL 0 / 0, GREEN) and, since
   internal record of 2026-12-04 (decision of 2026-12-04), in a whole gate too, where until then the suite
   roster's one MISSING failure stood for them all and a label the roster
   lacked was asked for by nothing."
  (let ((missing (remove-if (lambda (label) (assoc label results :test #'string=)) asked))
        (swallowed (if (listp swallowed) (reverse swallowed) '())))
    (dolist (label missing)
      (let* ((named (%swallowed-for label swallowed))
             (lines (mapcar (lambda (e) (format nil "~a~@[ (loading ~a)~]" (first e) (second e)))
                            (subseq named 0 (min shown (length named))))))
        (format stream "~&  [~a: asked of ~:[this run~;shard ~:*~a~], reported no result — ~
                        ~:[no error escaped a guarded load in this run~;a guarded load swallowed: ~:*~{~a~^; ~}~]~
                        ~[~:;~:* (and ~d more)~]]~%"
                label shard lines (- (length named) (length lines)))))
    (format stream "~&  EXPECTED-SUITES: ~d asked, ~d reported, ~d missing~%"
            (length asked) (- (length asked) (length missing)) (length missing))
    (mapcar (lambda (label) (list label 0 1 nil)) missing)))

(defun fail-stale-loads (results &key (swallowed *swallowed*) (stream *standard-output*))
  "RESULTS, each suite that RAN although an error escaped a guarded load of
   its own file — the file named as its label, tools/LABEL.lisp — failed once
   more, on a line naming the file and the error. Such a suite ran on what the
   load left: definitions from before the error, or from an earlier load of
   the file in this image; at the base a census whose reload failed after a
   first load ran green on the first load's CHECK (internal record of 2026-12-04 S1, decision
   1277). An entry not counted in integers (:LAND-TIME, :NOT-THIS-SHARD) is
   left as it is."
  (let ((swallowed (if (listp swallowed) swallowed '())))
    (mapcar (lambda (entry)
              (let* ((label (first entry))
                     (own (and (integerp (second entry)) (integerp (third entry))
                               (find-if (lambda (e)
                                          (let ((file (second e)))
                                            (and file (string-equal (pathname-name file) label))))
                                        swallowed))))
                (if (null own)
                    entry
                    (progn
                      (format stream "~&  [~a: ran, but the load of its own file ~a failed — ~a: it ran on what that load left]~%"
                              label (second own) (first own))
                      (list* label (second entry) (1+ (third entry)) (cdddr entry))))))
            results)))

(defun run-all (&key include-qt3 include-graph-differential include-swift include-rust
                     results-file shard)
  "Run every loadable test suite. INCLUDE-QT3 NIL by default
   (skips the slow conformance sweep); pass T for a full check.
   INCLUDE-GRAPH-DIFFERENTIAL NIL by default (needs a Neo4j oracle
   container via Docker); when the oracle is unreachable the stage
   reports a skip rather than a failure.
   INCLUDE-RUST NIL by default, for the same reason as INCLUDE-SWIFT:
   the emitted-Rust drift guard's subject is the nested Rust checkout.

   The 4.0 corpora run with INCLUDE-QT3: QT4 (suite qt4-gate; DQ6,
   2026-10-15) and, since 2026-10-16 (afl-fd FD1), the XSLT 4.0 corpus
   (suite xslt40-gate, test/gate-40.lisp), which was the :INCLUDE-40
   opt-in at 6 GB until EL3 (2026-10-16) stopped a blit retaining its
   source documents and the whole gate with it measured 2,373 MB peak at
   3,072. The key is gone, not kept as a no-op: no script passed it.

   INCLUDE-SWIFT NIL by default — the emitted-Swift drift guard is OUT
   of the gate by decision (2026-09-01, David); see its block below for
   what that costs and how to run it.
   Prints per-suite summary + grand totals; returns
   (values total-pass total-fail total-skip). Beside TOTAL, the run's own
   peak heap (START-PEAK-SAMPLER, REPORT-PEAK; afl-fd FD2, 2026-10-16):
   `PEAK: dynamic N MB of H MB (P%)', with a WARNING line — not a
   failure — at +PEAK-WARNING-PERCENT+.

   RESULTS-FILE: also write the results as an XML event stream there
   (tools/gate-results.lisp, grammar tools/gate-results/gate-results.rnc),
   flushed as each suite finishes, beside the text log — not instead of it.

   SHARD: run only one shard's suites, \"PLAN.SHARD\" as a keyword
   (:MAC-AFL.MAC) or string — data/gate-shards.sexp, tools/gate-shards.lisp.
   Every system still loads; other shards' suites are skipped by label and
   left out of the summary, and the suite roster is NOT run (it judges the
   UNION, in GATE-SHARDS:MERGE-RESULTS). A shard's GREEN is one part of a
   verdict, never the verdict. Without SHARD — a BLOCKING gate — the
   :LAND-TIME suites (the process artefacts; internal record of 2026-11-18, decision of 2026-11-18) are
   skipped unrun and left out of TOTAL; :SHARD :LAND.PROCESS runs exactly
   them, once, at landing (tools/land-shard.sh).

   Every suite runs in this process's own temporary directory
   (CALL-WITH-PROCESS-TEMPORARY-DIRECTORY; decision of 2026-11-10, internal record of 2026-11-10), so two
   images gating at once cannot meet in a fixture."
  ;; What the guarded loads swallow, kept from here to the summary (LOAD;
  ;; internal record of 2026-11-21, decision of 2026-11-15), for the line that fails a label nobody
  ;; reported (REPORT-UNREPORTED, below)
  (when (eq *swallowed* :off)
    (return-from run-all
      (let ((*swallowed* '()))
        (run-all :include-qt3 include-qt3
                 :include-graph-differential include-graph-differential
                 :include-swift include-swift :include-rust include-rust
                 :results-file results-file :shard shard))))
  (unless (process-temporary-directory-p)
    (return-from run-all
      (call-with-process-temporary-directory
       (lambda ()
         (run-all :include-qt3 include-qt3
                  :include-graph-differential include-graph-differential
                  :include-swift include-swift :include-rust include-rust
                  :results-file results-file :shard shard)))))
  (when results-file
    (return-from run-all
      (call-with-gate-results
       results-file
       (lambda ()
         (run-all :include-qt3 include-qt3
                  :include-graph-differential include-graph-differential
                  :include-swift include-swift :include-rust include-rust
                  :shard shard)))))
  (when (and include-qt3 (check-heap-for-qt3))
    (return-from run-all (values 0 1 0)))
  ;; SBCL's names before anything loads (internal record of 2026-12-02): an upgrade that
  ;; dropped one is named here, with the files that read it, ahead of the
  ;; load failures and the missing suites it causes (i389)
  (preflight-sbcl-dependence)
  ;; The umbrella in a second ASDF session (and more while one reloads)
  ;; before anything else loads, so a cold cache's cascade comes here,
  ;; before the reload census's first reading (decision of 2026-11-09, internal record of 2026-11-14;
  ;; SETTLE-UMBRELLA-LOAD)
  (settle-umbrella-load)
  ;; The harness before the first label, so its reload watch
  ;; (CALL-WATCHING-RELOADS) is there for every label RUN-SUITE-FN runs —
  ;; the reader and XSD labels ran before the test system loaded (internal record of 2026-11-27,
  ;; decision of 2026-11-27)
  (load-suite :cl-xml-vocabularies/test)
  ;; Falsification arms ($ARMS) after both loads, so they survive into the
  ;; suites; a missing or failing arm refuses the run (internal record of 2026-12-07, LOAD-ARMS)
  (unless (load-arms)
    (return-from run-all (values 0 1 0)))
  ;; Corpora before suites: both refusals exist to fail in one second
  ;; rather than forty minutes, and this one has to precede LOAD-SUITE
  ;; because the numbers it protects are produced by the suites
  ;; themselves.
  (when (check-corpora)
    (return-from run-all (values 0 1 0)))
  ;; The gate's own memory: sampled from before the first suite loads to
  ;; the summary, printed as PEAK beside TOTAL (afl-fd FD2, 2026-10-16).
  (start-peak-sampler)
  ;; this run's advisories only (advisory-cap, internal record of 2026-11-09): an image that
  ;; ran a gate before starts from none
  (let ((sym (and (find-package "CL-XML-VOCABULARIES/TEST")
                  (find-symbol "*ADVISORIES*" "CL-XML-VOCABULARIES/TEST"))))
    (when sym (set sym '())))
  (format t "~%========================================~%")
  (format t "  cl-xml-vocabularies — verify-everything~%")
  (format t "  (~A include QT3, QT4 and XSLT 4.0)~%"
          (if include-qt3 "DOES" "does NOT"))
  (format t "========================================~%~%")
  (when shard
    (format t "  SHARD ~A: ~D suites~%~%" shard (length (%shard-labels shard))))
  (let ((results '())
        (*suite-times* nil)
        ;; seeded with the image's own retained figure, so the first
        ;; suite's RETAINED growth counts from here (internal record of 2026-11-06); the GC's
        ;; queued work run here, not in the first suite's readings (internal record of 2026-12-06)
        (*suite-retained* (list (list nil (progn (sb-ext:gc :full t)
                                                  (prog1 (sb-kernel:dynamic-usage)
                                                    (settle-after-collection)))
                                      0 nil)))
        (*shard-labels* (and shard (%shard-labels shard)))
        ;; a blocking gate leaves the process-artefact suites to landing
        ;; (internal record of 2026-11-18, decision of 2026-11-18)
        (*land-time-labels* (and (not shard) (%land-time-labels)))
        ;; the reload census from the first suite on (internal record of 2026-11-13, decision of 2026-11-12)
        (*system-load-census* :start)
        (*system-reloads* '())
        (total-pass 0) (total-fail 0) (total-skip 0) (total-booked 0))
    ;; ---- Reader suites ----
    (when (load-suite :cl-xml-vocabularies/reader-test)
      (push (run-suite-fn "reader-test"
              (lambda ()
                (multiple-value-bind (p f)
                    (funcall (find-symbol "RUN-READER-TESTS"
                                          "CL-XML-VOCABULARIES/READER-TEST"))
                  (values p f))))
            results))
    (when (load-suite :cl-xml-vocabularies/reader-migration-test)
      (push (run-suite-fn "reader-migration-test"
              (lambda ()
                (multiple-value-bind (p f)
                    (funcall (find-symbol "RUN-MIGRATION-TESTS"
                                          "CL-XML-VOCABULARIES/READER-MIGRATION-TEST"))
                  (values p f))))
            results))
    ;; ---- XSD suites ----
    (when (load-suite :cl-xml-vocabularies/xsd-test)
      (push (run-suite-fn "xsd-test"
              (lambda ()
                (multiple-value-bind (p f)
                    (funcall (find-symbol "RUN-XSD-TESTS"
                                          "CL-XML-VOCABULARIES/XSD-TEST")
                             :case-observer (%suite-case-observer))
                  (values p f))))
            results))
    (when (load-suite :cl-xml-vocabularies/xsd-migration-test)
      (let* ((pkg (find-package "CL-XML-VOCABULARIES/XSD-MIGRATION-TEST"))
             (runner (and pkg (find-symbol "RUN-MIGRATION-TESTS" pkg))))
        (when runner
          (push (run-suite-fn "xsd-migration-test"
                  (lambda ()
                    (multiple-value-bind (lp lf sp sf)
                        (funcall runner :case-observer (%suite-case-observer))
                      ;; runner returns (legacy-p legacy-f strict-p strict-f);
                      ;; we want post-migration totals — strict mode is the
                      ;; source of truth, legacy is the audit trail.
                      (declare (ignore lp lf))
                      (values sp sf))))
                results))))
    ;; ---- XPath impl coercion-tests ----
    (when (load-suite :cl-xml-vocabularies/test)
      (push (run-suite-fn "coercion-tests"
              (lambda ()
                ;; internal record of 2026-11-09 (review G1): the harness's own counters, and a
                ;; runner error is RED. Until then this booked
                ;; (- 55 failures) after swallowing the runner's error, so a
                ;; runner dead at cell 25 of 57 read `pass 55, fail 0'.
                (let* ((pkg (find-package "CL-XML-VOCABULARIES/TEST"))
                       (run-fn (find-symbol "RUN-COERCION-TESTS" pkg)))
                  (funcall run-fn)
                  (values (symbol-value (find-symbol "*PASS-COUNT*" pkg))
                          (symbol-value (find-symbol "*FAIL-COUNT*" pkg))))))
            results))
    ;; ---- Streamed execution (narrative/streamed-execution-2026-09) ----
    ;; The stream-node backend against the tree, twelve streamable
    ;; stylesheets byte-identical streamed vs non-streamed with ZERO
    ;; degrades, and the guards falsified (a second read refused by
    ;; name, fn:last refused over a streamed focus).
    (when (load-suite :cl-xml-vocabularies/test)
      (let ((runner (find-symbol "RUN-STREAMED-EXECUTION-TESTS"
                                 "CL-XML-VOCABULARIES/TEST")))
        (when runner
          (push (run-suite-fn "streamed-execution"
                  (lambda ()
                    (multiple-value-bind (p f) (funcall runner)
                      (values p f))))
                results))))
    ;; ---- Engine-gap regressions (production-stylesheet dogfooding, 2026-06) ----
    (when (load-suite :cl-xml-vocabularies/test)
      (let ((runner (find-symbol "RUN-ENGINE-GAP-TESTS"
                                 "CL-XML-VOCABULARIES/TEST")))
        (when runner
          (push (run-suite-fn "engine-gap-regressions"
                  (lambda ()
                    (multiple-value-bind (p f) (funcall runner)
                      (values p f))))
                results))))
    ;; ---- An unreadable expected file counts against the gate ----
    ;;
    ;; Added 2026-11-05 (internal record of 2026-11-05 S3; David on internal record of 2026-11-04 Q3): every
    ;; expected-result file the XSLT 3.0 and QT3 drivers read, read as they
    ;; read it (READ-EXPECTED-FILE, its declared encoding). The drivers'
    ;; harness :SKIP stays each case's verdict; this counts them against
    ;; +EXPECTED-FILE-UNREADABLE-CEILING+, 0. Reads files only, no corpus run.
    (when (load-suite :cl-xml-vocabularies/test)
      (let ((runner (find-symbol "EXPECTED-FILE-RATCHET" "CL-XML-VOCABULARIES/TEST")))
        (when runner
          (push (run-suite-fn "expected-file-ratchet" runner) results))))
    ;; ---- Scaffold backend vs cxml-stp (loader differential) ----
    ;;
    ;; A strided SAMPLE of the W3C tree (every 12th file, capped), so
    ;; the subset spans the corpus's variety and fits the default
    ;; heap; the full 2,446-file run is (scaffold-differential:check)
    ;; under the survey's heap, and stood at 2,446/2,446 when wired.
    (let ((cf (merge-pathnames "tools/scaffold-differential.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "SCAFFOLD-DIFFERENTIAL")
                            (find-symbol "CHECK" "SCAFFOLD-DIFFERENTIAL"))))
          (when checker
            (push (run-suite-fn "scaffold-differential"
                    (lambda ()
                      (funcall checker :verbose nil :stride 12 :limit 200)))
                  results)))))
    ;; ---- The engine against SaxonC-HE, canonically ----
    ;;
    ;; The only suite here that compares a whole document against a
    ;; REFERENCE IMPLEMENTATION rather than against ourselves in
    ;; another mode. That distinction is not academic: it is what
    ;; caught FINISH-WRAPPED-DOCUMENT dropping every top-level PI and
    ;; comment, which three green self-differentials had not.
    ;;
    ;; Saxon is optional — it needs a native library — and the suite
    ;; reports zero cases rather than failing when it is absent.
    (let ((cf (merge-pathnames "tools/saxon-differential.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "SAXON-DIFFERENTIAL")
                            (find-symbol "CHECK" "SAXON-DIFFERENTIAL"))))
          (when checker
            (push (run-suite-fn "saxon-differential"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- Canonicalisation: parity, and two implementations ----
    ;;
    ;; Same stride as the scaffold differential, same reason. Guard 1
    ;; compares the SINK's census against the SOURCE document's, which
    ;; a checksum cannot do — an implementation that drops attributes
    ;; still emits plausible XML, and two implementations sharing the
    ;; omission agree with each other. Guard 2 canonicalises one piece
    ;; document through both the event-driven and tree-driven
    ;; canonicalisers and requires identical bytes.
    (let ((cf (merge-pathnames "tools/c14n-parity.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "C14N-PARITY")
                            (find-symbol "CHECK" "C14N-PARITY"))))
          (when checker
            (push (run-suite-fn "c14n-parity"
                    (lambda ()
                      (funcall checker :verbose nil :stride 12 :limit 200)))
                  results)))))
    ;; ---- The piece-table result sink vs the tree builder ----
    ;;
    ;; Every hand-corpus transform through BOTH result sinks (and the
    ;; piece sink again over a scaffold parse, which exercises the
    ;; record-run blit), serialisations compared byte for byte. The
    ;; Swift build's differential found three real defects at exactly
    ;; this seam; this is the same gate on the CL port.
    (let ((cf (merge-pathnames "tools/piece-differential.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "PIECE-DIFFERENTIAL")
                            (find-symbol "CHECK" "PIECE-DIFFERENTIAL"))))
          (when checker
            (push (run-suite-fn "piece-differential"
                    (lambda () (funcall checker)))
                  results)))
        ;; Separate suite because it is a separate corpus, and it is a
        ;; separate corpus because the shared one sets only `method`:
        ;; indent, cdata-section-elements, DOCTYPE and standalone had
        ;; no coverage anywhere until Tier 2 added these. Four of the
        ;; thirteen are recorded divergences where the INCUMBENT proxy
        ;; serialiser is wrong, arbitrated against SaxonC-HE.
        (let ((checker (and (find-package "PIECE-DIFFERENTIAL")
                            (find-symbol "CHECK-OUTPUT-SPEC" "PIECE-DIFFERENTIAL"))))
          (when checker
            (push (run-suite-fn "piece-output-spec"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- The scaffold mutation substrate's laws (spec, no impl) ----
    ;;
    ;; docs/scaffold-mutation-spec.md's executable half: an edit
    ;; script over cxml-stp is the oracle; each law compares a leg of
    ;; the record/buffer substrate against it. Laws whose API does not
    ;; exist yet report SKIP (the third value) with the missing names,
    ;; never a failure; laws whose both legs exist today — the
    ;; oracle's own consistency, the forwarding preconditions the
    ;; spec's flatten decision rests on, the E=0 blit, the transform
    ;; path against the oracle, the static pass's pinned semantics —
    ;; run for real. The skip count is the ratchet: it falls as the
    ;; substrate lands. Posture recorded 2026-08-16 (narrative
    ;; scaffold-mutation-spec-2026-08).
    (let ((cf (merge-pathnames "tools/mutation-differential.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "MUTATION-DIFFERENTIAL")
                            (find-symbol "CHECK" "MUTATION-DIFFERENTIAL"))))
          (when checker
            (push (run-suite-fn "mutation-differential"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- define-record and its owned equality (src/records) ----
    ;;
    ;; docs/backlog/development-records.xhtml; narrative dev-records-2026-10.
    ;;   records-equivalence  one declaration, :release and :dev expansions,
    ;;                        equal behaviour; dev-only slot-change cells
    ;;   records-guard        src/records/equality-guard.sch (Schematron over
    ;;                        the code DOM): no CL:EQUALP / COPY-STRUCTURE in
    ;;                        a file that defines a record
    ;;   records-dev-mode     dev mode picks its own FASL cache by itself, and
    ;;                        a mixed image or FASL is refused (its cells are
    ;;                        fresh child SBCLs)
    ;; Same shape as the code-dom block: RUN returns (:pass :fail :failures).
    (handler-case (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/records")
                         (load-without-reload:load-without-reload "cl-xml-vocabularies/code-dom")
                         (load-without-reload:load-without-reload "cl-xml-vocabularies/schematron"))
      (error () nil))
    (dolist (suite '(("records-equivalence" "test/records-equivalence.lisp" "RECORDS-EQUIVALENCE")
                     ("records-guard" "test/records-guard-tests.lisp" "RECORDS-GUARD-TESTS")
                     ("records-dev-mode" "test/records-dev-mode-tests.lisp" "RECORDS-DEV-MODE-TESTS")))
      (destructuring-bind (label rel package) suite
        (let ((file (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (and (probe-file file) (find-package "CL-XML-VOCABULARIES/RECORDS"))
            (handler-case (load file) (error () nil))
            (let ((runner (and (find-package package) (find-symbol "RUN" package))))
              (when runner
                (push (run-suite-fn label
                        (lambda ()
                          (let ((r (funcall runner)))
                            (dolist (f (getf r :failures))
                              (format t "~&  [~A FAIL] ~A~%" label (first f)))
                            (values (getf r :pass) (getf r :fail) nil))))
                      results)))))))
    ;; ---- The XPath grammar's LALR conflict ceiling ----
    ;;
    ;; grammar.lisp ships with (:muffle-conflicts t), which it must —
    ;; XPath is genuinely LALR-ambiguous. The cost is that the option
    ;; is total: after it, a change that ADDS a conflict is silent, and
    ;; a new reduce/reduce silently deletes a production's reachable
    ;; language. This is the perf-ratchet idiom for that: 16/175 is the
    ;; measured ceiling, and the per-terminal table catches a change
    ;; that trades one conflict for another without moving the totals.
    (let ((cf (merge-pathnames "tools/grammar-conflict-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "GRAMMAR-CONFLICT-GUARD")
                            (find-symbol "CHECK" "GRAMMAR-CONFLICT-GUARD"))))
          (when checker
            (push (run-suite-fn "grammar-conflict-guard"
                    (lambda () (funcall checker :verbose t)))
                  results)))))
    ;; ---- The fuzzer's findings ledger ----
    ;;
    ;; tools/fuzz.lisp generates XPath from the engine's own declared
    ;; signatures and differentials it against SaxonC-HE. GENERATION is
    ;; on demand — the pool is derived from *FN-SIGNATURES*, so it
    ;; moves whenever a function is implemented, and a stage whose
    ;; denominator drifts on unrelated work is not a ratchet. What IS
    ;; gated is the LEDGER: every minimised finding replayed, so a
    ;; finding that is fixed announces itself and one that comes back
    ;; cannot come back quietly. This is the fuzzer's actual product —
    ;; a regression suite nobody hand-wrote.
    (let ((cf (merge-pathnames "tools/fuzz.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "FUZZ")
                            (find-symbol "CHECK" "FUZZ"))))
          (when checker
            (push (run-suite-fn "fuzz-ledger"
                    (lambda () (funcall checker :verbose t)))
                  results)))))
    ;; ---- The type-annotation column's representation laws ----
    ;;
    ;; Schema-aware slice 1 is representation with NO consumer, so no
    ;; conformance suite can see it; this guard pins the declared
    ;; semantics (defaults, lazy column, interning, growth) until the
    ;; consumers in slices 3-4 make them observable.
    (let ((cf (merge-pathnames "tools/type-annotation-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "TYPE-ANNOTATION-GUARD")
                            (find-symbol "CHECK" "TYPE-ANNOTATION-GUARD"))))
          (when checker
            (push (run-suite-fn "type-annotation-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- xsl:import-schema loads what it names (slice 2) ----
    (let ((cf (merge-pathnames "tools/import-schema-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "IMPORT-SCHEMA-GUARD")
                            (find-symbol "CHECK" "IMPORT-SCHEMA-GUARD"))))
          (when checker
            (push (run-suite-fn "import-schema-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- validation=strict|lax does what it says (slice 3) ----
    (let ((cf (merge-pathnames "tools/validation-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "VALIDATION-GUARD")
                            (find-symbol "CHECK" "VALIDATION-GUARD"))))
          (when checker
            (push (run-suite-fn "validation-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- typed data() / instance-of read the annotations (slice 4) ----
    (let ((cf (merge-pathnames "tools/typed-matching-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "TYPED-MATCHING-GUARD")
                            (find-symbol "CHECK" "TYPED-MATCHING-GUARD"))))
          (when checker
            (push (run-suite-fn "typed-matching-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- xsl:accumulator's contract (§18.2) ----
    (let ((cf (merge-pathnames "tools/accumulator-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "ACCUMULATOR-GUARD")
                            (find-symbol "CHECK" "ACCUMULATOR-GUARD"))))
          (when checker
            (push (run-suite-fn "accumulator-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- xsl:evaluate's contract (§10.4) ----
    (let ((cf (merge-pathnames "tools/evaluate-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "EVALUATE-GUARD")
                            (find-symbol "CHECK" "EVALUATE-GUARD"))))
          (when checker
            (push (run-suite-fn "evaluate-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- §9.7's three static-expression contexts, and whether they agree ----
    ;;
    ;; A MATRIX rather than three checks: every existing test asked one
    ;; context at a time and each was green, which is how the
    ;; static-param arm went without WITH-STATIC-NAMESPACES from the
    ;; day the file was written. The claim here is that the three
    ;; answer ALIKE.
    (let ((cf (merge-pathnames "tools/static-expression-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "STATIC-EXPRESSION-GUARD")
                            (find-symbol "CHECK" "STATIC-EXPRESSION-GUARD"))))
          (when checker
            (push (run-suite-fn "static-expression-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- what §10.4.4 requires while xsl:evaluate is DISABLED ----
    ;;
    ;; Separate from evaluate-guard above, which pins what the
    ;; instruction DOES. This one pins what the processor must REPORT
    ;; while the instruction is switched off — eleven cells, plus the
    ;; assertion that every rule it quotes is a substring of
    ;; src/xslt/dynamic-evaluation-30.xml, the artefact
    ;; tools/dynamic-evaluation-rules.xsl copies out of the REC.
    (let ((cf (merge-pathnames "tools/dynamic-evaluation-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "DYNAMIC-EVALUATION-GUARD")
                            (find-symbol "CHECK" "DYNAMIC-EVALUATION-GUARD"))))
          (when checker
            (push (run-suite-fn "dynamic-evaluation-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- the perf ratchet's own degradation classifier ------------
    ;;
    ;; Added 2026-09-01. perf-ratchet refuses to FAIL a case under a
    ;; concurrent sbcl, and its docstring argues the MASKING direction
    ;; matters just as much — but the code did not act on that, and
    ;; went on printing `tighten *CASES*' on runs whose numbers were
    ;; nonsense. That advice is the one output of the suite that
    ;; changes the repository. %DEGRADED-P judges a run from its own
    ;; rows; this pins the classification against all 19 runs recorded
    ;; while the defect was being found, INCLUDING the one at 3.8x
    ;; normal calibration whose ratios were nonetheless fine.
    (let ((cf (merge-pathnames "tools/perf-ratchet-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "PERF-RATCHET-GUARD")
                            (find-symbol "CHECK" "PERF-RATCHET-GUARD"))))
          (when checker
            (push (run-suite-fn "perf-ratchet-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- what an xsl:evaluate RESULT is: a sequence, not a tree ----
    ;;
    ;; The third guard on §10.4 and the first about the RESULT rather
    ;; than the switch. It exists because the W3C insn/evaluate set
    ;; cannot see this: 57 cases, and among their assertions ZERO use
    ;; `instance of', `deep-equal' or count() — every one compares a
    ;; string value or a serialized tree, which is exactly the
    ;; projection under which a merged text node and a three-item
    ;; atomic sequence are identical. Cells assert arity AND item type
    ;; together for that reason, and every quote is checked as a
    ;; substring of src/xslt/sequence-result-30.xml.
    (let ((cf (merge-pathnames "tools/sequence-result-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "SEQUENCE-RESULT-GUARD")
                            (find-symbol "CHECK" "SEQUENCE-RESULT-GUARD"))))
          (when checker
            (push (run-suite-fn "sequence-result-guard"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- Document-order index built once, not per step (drift-guard) ----
    ;;
    ;; A PERFORMANCE property in a correctness gate, deliberately: the
    ;; identity transform was quadratic for want of this, and nothing
    ;; in a conformance suite can see the difference between fast and
    ;; slow. Counted rather than timed, so it asserts on the engine
    ;; instead of on the machine.
    (let ((cf (merge-pathnames "tools/document-order-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "DOCUMENT-ORDER-GUARD")
                            (find-symbol "CHECK" "DOCUMENT-ORDER-GUARD"))))
          (when checker
            (push (run-suite-fn "document-order-index"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- A result text run reaches the tree once (drift-guard) ----
    (let ((cf (merge-pathnames "tools/result-text-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "RESULT-TEXT-GUARD")
                            (find-symbol "CHECK" "RESULT-TEXT-GUARD"))))
          (when checker
            (push (run-suite-fn "result-text-runs" (lambda () (funcall checker)))
                  results)))))
    ;; ---- Secondary results reach their URIs (result-delivery) ----
    (let ((cf (merge-pathnames "tools/result-delivery-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "RESULT-DELIVERY-GUARD")
                            (find-symbol "CHECK" "RESULT-DELIVERY-GUARD"))))
          (when checker
            (push (run-suite-fn "result-delivery" (lambda () (funcall checker)))
                  results)))))
    ;; ---- §13 sorting citations are the REC's (drift-guard) ----
    ;; Every quote in src/xslt/sort-notes.lisp must be a substring of
    ;; the prose tools/xslt-sort.xsl extracted into src/xslt/sort-13.xml,
    ;; and the anchor graph must close. Falsifiable in both directions:
    ;; editing a quote fails it, re-extracting a changed spec fails it.
    (let ((cf (merge-pathnames "tools/sort-prose-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "SORT-PROSE-GUARD")
                            (find-symbol "CHECK" "SORT-PROSE-GUARD"))))
          (when checker
            (push (run-suite-fn "sort-prose-citations" (lambda () (funcall checker)))
                  results)))))
    ;; ---- XQuery s-xquery evaluator (2026-08-17) ----
    ;; XQuery was the only major language surface outside this gate
    ;; from its v0.1 arc (2026-05) until now; the v0.1–v0.4 smoke
    ;; tests lived in the build session and never persisted. The
    ;; third return value counts DECLARED gaps (see PENDING in
    ;; test/xquery-tests.lisp) — skips, not passes.
    (when (load-suite :cl-xml-vocabularies/test)
      (let ((runner (find-symbol "RUN-XQUERY-TESTS"
                                 "CL-XML-VOCABULARIES/TEST")))
        (when runner
          (push (run-suite-fn "xquery-tests"
                  (lambda ()
                    (multiple-value-bind (p f s) (funcall runner)
                      (values p f s))))
                results))))
    ;; ---- XQueryX translator + parser differential (2026-08-18) ----
    ;; Translates the 29,046-file QT3 XQueryX corpus and differentiates
    ;; the result against PARSE-XPATH on the same queries' source text.
    ;; Three things are guarded: that every non-empty corpus file still
    ;; translates (no production silently unhandled), that the
    ;; agree/disagree counts stay within their ratchet, and that the
    ;; translator never fails where the parser succeeds.
    (when (load-suite :cl-xml-vocabularies/test)
      (let ((runner (find-symbol "RUN-XQUERYX-TESTS"
                                 "CL-XML-VOCABULARIES/TEST")))
        (when runner
          (push (run-suite-fn "xqueryx-tests"
                  (lambda ()
                    ;; the third value: SKIP-CHECK's named skips, a cell
                    ;; this host lacks a facility for (intel-gh H1, 2026-10-22)
                    (multiple-value-bind (p f s) (funcall runner)
                      (values p f (or s 0)))))
                results))))
    ;; ---- the contrib clos-navigator: a label of its own (internal record of 2026-11-11) ----
    ;; David's decision of 2026-11-11, 2026-11-11: its pins (plans 0181, 0190) ran
    ;; inside xqueryx-tests, which loaded cl-xml-vocabularies/clos-navigator
    ;; (lwcells and its closure) into the gate image for them. Here IN A
    ;; CHILD SBCL whose only system is the clos-navigator's: under a shard
    ;; this image loads every system regardless, so a child is how the
    ;; suite loads only what it needs, and no gate image holds lwcells.
    (when (probe-file (merge-pathnames "test/clos-navigator-tests.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "clos-navigator"
              (lambda () (run-suite-in-child "test/clos-navigator-tests.lisp" "CLOS-NAVIGATOR-TESTS"
                                             ;; its name since internal record of 2026-12-03 (decision of 2026-12-03)
                                             '("cl-xml-vocabularies-contrib/clos-navigator"))))
            results))
    ;; ---- names as symbols over every navigator backend (internal record of 2026-11-18) ----
    ;; David's decision of 2026-11-18, 2026-11-18: every name a backend answers is a
    ;; symbol homed in a registered namespace package. Each backend the
    ;; protocol's methods name builds one document; each name accessor is
    ;; asked of each named node; the violations are BOOKED, two-sided, so a
    ;; violation that appears or disappears reddens the label. In a CHILD
    ;; SBCL holding every backend's system, as clos-navigator's above: the
    ;; gate image loads dom-cxml and code-dom's document nowhere else.
    (when (probe-file (merge-pathnames "test/navigator-name-symbols.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "navigator-name-symbols"
              (lambda ()
                (%booked
                 (lambda ()
                   ;; xpath-stream for the matcher cells' stream fold (internal record of 2026-11-19)
                   (run-suite-in-child "test/navigator-name-symbols.lisp" "NAVIGATOR-NAME-SYMBOLS"
                                       '("cl-xml-vocabularies/impl" "cl-xml-vocabularies/dom-stp"
                                         "cl-xml-vocabularies/dom-fxml" "cl-xml-vocabularies/dom-cxml"
                                         "cl-xml-vocabularies/dom-html5" "cl-xml-vocabularies/code-dom"
                                         "cl-xml-vocabularies/ooxml" "cl-xml-vocabularies/xpath-stream"))))))
            results))
    ;; ---- foreign trees at the door (internal record of 2026-11-19, decision of 2026-11-19) ----
    ;; A cxml-stp, FXML, cxml or cl-html5-parser document handed in at each
    ;; door, the nodes the evaluator holds asked whether the engine owns
    ;; them: admitted at the API's context item and variables, XSLT's source
    ;; and stylesheet, XQuery's context item, the archive package; the
    ;; resolver's and scheme handler's doors BOOKED as passing the caller's
    ;; nodes through, two-sided. In a CHILD SBCL holding the four backends,
    ;; ooxml and xpointer, as navigator-name-symbols' above.
    (when (probe-file (merge-pathnames "test/foreign-doors.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "foreign-doors"
              (lambda ()
                (%booked
                 (lambda ()
                   (run-suite-in-child "test/foreign-doors.lisp" "FOREIGN-DOORS"
                                       '("cl-xml-vocabularies/impl" "cl-xml-vocabularies/xquery"
                                         "cl-xml-vocabularies/dom-stp" "cl-xml-vocabularies/dom-fxml"
                                         "cl-xml-vocabularies/dom-cxml" "cl-xml-vocabularies/dom-html5"
                                         "cl-xml-vocabularies/ooxml" "cl-xml-vocabularies/xpointer"))))))
            results))
    ;; ---- the QT4 extensions' pins: a label of their own (internal record of 2026-11-13) ----
    ;; David's decision of 2026-11-12, 2026-11-13: DQ6's QT4 corpus and the dozen pins
    ;; that load xquery-update, expath-binary or expath-file ran inside
    ;; xqueryx-tests and left the three in every gate image. Here IN A CHILD
    ;; SBCL holding the test system, as clos-navigator's above; xqueryx-tests'
    ;; last cell proves the image free of them.
    (when (probe-file (merge-pathnames "test/qt4-extension-pins.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "qt4-extension-pins"
              (lambda () (run-suite-in-child "test/qt4-extension-pins.lisp" "QT4-EXTENSION-PINS"
                                             '("cl-xml-vocabularies/test"))))
            results))
    ;; ---- the dependents smoke shard (internal record of 2026-11-19, decision of 2026-11-18) ----
    ;; Every project in local-projects whose .asd names an engine system,
    ;; one cold smoke task each, EACH IN A CHILD SBCL of its own (no
    ;; dependent loads into this image); reds booked by project and cause,
    ;; two-sided, in data/local/dependents-smoke.sexp (local and untracked
    ;; since decision of 2026-11-21: absent, the label says so and skips its census).
    (let ((ds (merge-pathnames "tools/dependents-smoke.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ds)
        (push (run-suite-fn "dependents-smoke"
                (lambda ()
                  (load ds)
                  (%booked (lambda () (funcall (find-symbol "RUN" "CL-XML-VOCABULARIES/DEPENDENTS-SMOKE"))))))
              results)))
    ;; ---- XForms: THE ONE ENTRY (xforms/, a system of its own) ----
    ;; David, 2026-10-15: XForms stays in this repository under xforms/,
    ;; separable later. The gate reaches it only here — one suite, which
    ;; loads the XForms test system and runs its tests, the separation rule's
    ;; guard among them (xforms/README.md). Nothing else in this file names
    ;; it, and the guard checks that. A load failure is a failing suite.
    (if (load-suite :cl-xml-vocabularies-xforms/test)
        (let ((runner (find-symbol "RUN-XFORMS-TESTS" "CL-XML-VOCABULARIES-XFORMS/TEST")))
          (push (if runner
                    (run-suite-fn "xforms"
                      (lambda ()
                        ;; the third value: cells this host lacks a facility
                        ;; for (swiftc, osascript, a corpus), each a named
                        ;; skip, not an absence (intel-gh H1, 2026-10-22)
                        (multiple-value-bind (p f s) (funcall runner)
                          (values p f (or s 0)))))
                    (list "xforms" 0 1 nil))
                results))
        (push (list "xforms" 0 1 nil) results))
    ;; ---- SCXML: THE ONE ENTRY (a system of its own, as XForms is) ----
    ;; internal record of 2026-11-26 (decisions of 2026-11-25, 2026-11-25): SCXML 1.0 as a facade over a
    ;; statechart core, in this repository under its own directory,
    ;; separable later. The gate reaches it only here — one suite, which
    ;; loads the SCXML test system and runs its suites, the separation
    ;; rule's guard among them (its README). Nothing else in this file names
    ;; it, and the guard checks that. A load failure is a failing suite.
    ;; Its RUN-SCXML-TESTS runs in a CHILD (internal record of 2026-12-07, decision of 2026-12-07): in
    ;; this image it retained +109 MB (the x86-64 Linux machine); the load here stays, the
    ;; entry's check that the system loads and the one LOAD-SUITE rule 3
    ;; counts. Its load turns the XQuery Update Facility on (the system
    ;; depends on cl-xml-vocabularies/xquery-update), and the suite runs in
    ;; the child, so the key is put back for the suites after it
    ;; (CALL-RESTORING-EXTENSIONS; internal record of 2026-12-07, decision of 2026-12-07).
    (if (call-restoring-extensions (lambda () (load-suite :cl-xml-vocabularies-scxml/test)))
        (push (run-suite-fn "scxml"
                (lambda ()
                  (run-suite-in-child-retrying "scxml" "scxml/test/run.lisp" "CL-XML-VOCABULARIES-SCXML/TEST"
                                               '("cl-xml-vocabularies-scxml/test")
                                               :entry "RUN-SCXML-TESTS")))
              results)
        (push (list "scxml" 0 1 nil) results))
    ;; ---- XSLT vocabulary ↔ compiler conformance (drift-guard) ----
    (let ((cf (merge-pathnames "tools/xslt-vocab-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "XSLT-VOCAB-CONFORMANCE")
                            (find-symbol "CHECK" "XSLT-VOCAB-CONFORMANCE"))))
          (when checker
            (push (run-suite-fn "xslt-vocab-conformance"
                    (lambda ()
                      (multiple-value-bind (pass report) (funcall checker)
                        ;; Print the report on failure, as the neighbour
                        ;; below does. Ignoring it scored "0/1" and said
                        ;; nothing else — which let a syntax error in
                        ;; the tool survive two gate runs (2026-08-23)
                        ;; and cost the next review a diagnosis round
                        ;; for a stale-fasl failure the report named
                        ;; outright.
                        (unless pass (format t "~&~S~%" report))
                        (if pass (values 1 0) (values 0 1)))))
                  results)))))
    ;; ---- fn arg-convention ↔ F&O signature manifest (drift-guard) ----
    (let ((cf (merge-pathnames "tools/fn-signature-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "FN-SIGNATURE-CONFORMANCE")
                            (find-symbol "CHECK" "FN-SIGNATURE-CONFORMANCE"))))
          (when checker
            (push (run-suite-fn "fn-signature-conformance"
                    (lambda ()
                      (multiple-value-bind (pass report) (funcall checker)
                        (unless pass (format t "~&~A~%" report))
                        (if pass (values 1 0) (values 0 1)))))
                  results)))))
    ;; ---- Static Typing Feature kill floor + calibration ----
    ;;
    ;; The corpus CANNOT hold this pass to account: staticTyping is in
    ;; *QT3-UNSUPPORTED-FEATURES*, so every case that exercises it
    ;; skips, and the whole pass could be deleted with the gate still
    ;; green. Both directions are checked here — the ten that must
    ;; raise (eight XPTY0004 + two XPST0005), and the controls plus
    ;; the feature-off inertness that must not. With no oracle for
    ;; this judgment, "does not regress" is the only calibration there
    ;; is. BOTH raise sites, since 2026-09-01: the first pass of the
    ;; guard covered only XPTY0004, which left the same
    ;; delete-it-and-stay-green hole one level in.
    (let ((cf (merge-pathnames "tools/static-typing-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((checker (and (find-package "STATIC-TYPING-GUARD")
                            (find-symbol "CHECK" "STATIC-TYPING-GUARD"))))
          (when checker
            (push (run-suite-fn "static-typing-guard"
                    (lambda ()
                      (multiple-value-bind (pass report) (funcall checker)
                        (unless pass (format t "~&~A~%" report))
                        (if pass (values 1 0) (values 0 1)))))
                  results)))))
    ;; ---- The static check of built-in arguments (internal record of 2026-11-05 S5) ----
    ;;
    ;; Errors at parse (David, 2026-10-19; internal record of 2026-11-05 Q1): the engine raises
    ;; a built-in's argument that is CERTAINLY a type error at its two
    ;; static-analysis doors (XE:STATIC-CHECK-BUILTIN-ARGUMENTS). Two
    ;; suites from tools/static-arg-probe.lisp. static-argument-controls:
    ;; the 54 hand controls through the real doors, the raise controls,
    ;; and the controls red under both blindings, so they cannot pass
    ;; one-sidedly. Loaded here, ahead of the corpus suites, which it
    ;; harvests (%HARVESTING): static-argument-differential runs after the
    ;; last of them, below the QT3 block (internal record of 2026-11-06 S2).
    (when (load-suite :cl-xml-vocabularies/test)
      (let ((sp (merge-pathnames "tools/static-arg-probe.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file sp)
          (handler-case (load sp) (error () nil))
          (let ((controls (and (find-package "STATIC-ARG-PROBE")
                               (find-symbol "CHECK-CONTROLS" "STATIC-ARG-PROBE"))))
            (when controls
              (push (run-suite-fn "static-argument-controls"
                      (lambda () (funcall controls)))
                    results))))))
    ;; ---- The typing kernel: laws, parity, oracles ----
    ;;
    ;; Added 2026-09-07 (narrative typing-kernel-2026-09). The kernel is
    ;; XML-free and zero-dependency; its laws (lattice, occurrence,
    ;; sequence-type composition) are checked exhaustively over finite
    ;; universes, its PARITY with the engine's own judgments
    ;; (KIND-SUBTYPE-P, SUBTYPE-OF-P, OCCURRENCE-SUBTYPE-P,
    ;; SEQUENCE-TYPE-SUBTYPE-P) on every pair, and the subsumption
    ;; judgment against two external deciders — Z3's regex theory and
    ;; CDuce's semantic subtyping — in both directions. The oracles
    ;; skip, named, when their binaries are absent. The whole suite is
    ;; ~2 s on top of the load; tools/typing-kernel-check.sh --laws is
    ;; the editing loop.
    (when (load-suite :cl-xml-vocabularies/typing-kernel)
      (let ((cf (merge-pathnames "tools/typing-kernel-check.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file cf)
          (handler-case (load cf) (error () nil))
          (let ((checker (and (find-package "TYPING-KERNEL-CHECK")
                              (find-symbol "CHECK" "TYPING-KERNEL-CHECK"))))
            (when checker
              (push (run-suite-fn "typing-kernel"
                      (lambda ()
                        (multiple-value-bind (pass report skips) (funcall checker)
                          (unless pass (format t "~&~A~%" report))
                          (if pass (values 1 0 skips) (values 0 1 skips)))))
                    results))))))
    ;; ---- Coercion kernel: laws (cold) + parity with the XSLT door ----
    ;;
    ;; Added 2026-09-08. The function conversion rules (XPath 3.1
    ;; §3.1.5.2) and type promotion (F&O 3.1 appendix B.1) were
    ;; extracted from COERCE-ITEM-BY-PLAN into an XML-free kernel over
    ;; a nine-operation HOST, after a three-door differential measured
    ;; 0 of 10 decision divergences between the function-argument,
    ;; template-parameter and variable doors. Tier 1 runs the laws
    ;; against a bare-atomic host with no XML loaded at all — that is
    ;; the tier carrying the claim; tier 2 checks the kernel's decision
    ;; against the XSLT door's on every cell both can be asked, so the
    ;; extraction cannot drift back into two judgments: projection ≡
    ;; instrument, the same discipline as typing-kernel above.
    (when (load-suite :cl-xml-vocabularies/coercion-kernel)
      (let ((cf (merge-pathnames "tools/coercion-kernel-check.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file cf)
          (handler-case (load cf) (error () nil))
          (let ((checker (and (find-package "COERCION-KERNEL-CHECK")
                              (find-symbol "CHECK" "COERCION-KERNEL-CHECK"))))
            (when checker
              (push (run-suite-fn "coercion-kernel"
                      (lambda ()
                        (multiple-value-bind (pass report skips) (funcall checker)
                          (unless pass (format t "~&~A~%" report))
                          (if pass (values 1 0 skips) (values 0 1 skips)))))
                    results))))))
    ;; ---- F&O 4.0's function slice, and the gate that hides it ----
    ;;
    ;; Two claims, failing differently: the ANSWERS (every cell taken
    ;; from the REC's own Examples table) and the VISIBILITY (every one
    ;; of them XPST0017 under :3.1). Plus a MEET — every gated name is
    ;; exercised by a cell — so implementing a 4.0 function and writing
    ;; no cell is a red rather than a silence. See tools/fn40-check.lisp.
    (let ((f4 (merge-pathnames "tools/fn40-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file f4)
        (handler-case (load f4) (error () nil))
        (let ((checker (and (find-package "FN40-CHECK")
                            (find-symbol "CHECK" "FN40-CHECK"))))
          (when checker
            (push (run-suite-fn "fn40"
                    (lambda ()
                      ;; SKIPPED: the sub-checks that reached an absent
                      ;; spec copy, each named in REPORT (internal record of 2026-12-01)
                      (multiple-value-bind (pass report skipped) (funcall checker)
                        (when (or (not pass) (plusp (or skipped 0))) (format t "~&~A~%" report))
                        (if pass (values 1 0 (or skipped 0)) (values 0 1 (or skipped 0))))))
                  results)))))
    ;; ---- XDM 4.0 entry order, asserted rather than assumed ----
    ;;
    ;; The engine delivers entry order through the whole map: API, and
    ;; nothing said so — it holds because maps are IMMUTABLE, which is
    ;; a property no cell was pinning. This suite pins it, and pins the
    ;; freed-slot hazard that makes immutability load-bearing. See
    ;; tools/map-order-check.lisp.
    (let ((mo (merge-pathnames "tools/map-order-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file mo)
        (handler-case (load mo) (error () nil))
        (let ((checker (and (find-package "MAP-ORDER-CHECK")
                            (find-symbol "CHECK" "MAP-ORDER-CHECK"))))
          (when checker
            (push (run-suite-fn "map-order"
                    (lambda ()
                      (multiple-value-bind (pass report) (funcall checker)
                        (unless pass (format t "~&~A~%" report))
                        (if pass (values 1 0 0) (values 0 1 0)))))
                  results)))))
    ;; ---- XPath IR manifest <-> EVAL-XPATH-IR dispatch (drift-guard) ----
    ;;
    ;; Added 2026-09-01. src/eval/ir-manifest.lisp was written BECAUSE
    ;; an undeclared vocabulary drifts silently, and then drifted
    ;; silently itself: 67 declared, 68 dispatched, `:namespace`
    ;; never listed. Nothing failed because nothing compared them.
    ;; The neighbours above are the same shape one level out --
    ;; declared data vs the code that consumes it -- and this is the
    ;; one that was missing.
    (let ((cf (merge-pathnames "tools/ir-manifest-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        ;; Two vocabularies, two suite lines (2026-09-17): the XSLT
        ;; instruction heads had the same disease one file over —
        ;; %EXECUTE-INSTRUCTION dispatched 43, streamability.lisp's own
        ;; list said 45, nothing compared them. +XSLT-IR-HEADS+ in
        ;; src/xslt/ir.lisp is now the one declaration; CHECK-XSLT holds
        ;; it to the dispatch. Separate lines so a per-suite diff names
        ;; which vocabulary moved.
        ;; Third line, 2026-09-17: the ESCAPE column — how a value
        ;; produced under each head can outlive its evaluation — total
        ;; over both manifests, and the lazy sequence's producer chain
        ;; closed (backlog_compiler_lessons_to_cl item 2).
        (dolist (pair '(("ir-manifest-conformance" . "CHECK")
                        ("xslt-ir-manifest-conformance" . "CHECK-XSLT")
                        ("escape-doors" . "CHECK-ESCAPE")
                        ;; The SHAPE column is total (2026-09-17, step 0
                        ;; of the Rust arc); whether it is TRUE is the
                        ;; corpus's verdict, in the ir-shape-conformance
                        ;; suites the two drivers feed.
                        ("ir-shapes" . "CHECK-SHAPES")))
          (let ((checker (and (find-package "IR-MANIFEST-CONFORMANCE")
                              (find-symbol (cdr pair) "IR-MANIFEST-CONFORMANCE")))
                (suite (car pair)))
            (when (and checker (fboundp checker))
              (push (run-suite-fn suite
                      (lambda ()
                        (multiple-value-bind (pass report) (funcall checker)
                          (unless pass (format t "~&~A~%" report))
                          (if pass (values 1 0) (values 0 1)))))
                    results))))))
    ;; ---- Specials census: docs/specials-census.md is current (drift-guard) ----
    ;;
    ;; Added 2026-09-17 (backlog_compiler_lessons_to_cl item 1). Every
    ;; special in src/eval + src/xslt, classified by who mentions it —
    ;; the implicit-context count the compiler path needs. Regenerate-
    ;; and-compare, nothing written; the doc is in ontology-freshness's
    ;; *checked-elsewhere* so the closure scan knows it is covered HERE.
    (let ((sc (merge-pathnames "tools/specials-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sc)
        (handler-case (load sc) (error () nil))
        (let ((checker (and (find-package "SPECIALS-CENSUS")
                            (find-symbol "CHECK" "SPECIALS-CENSUS"))))
          (when (and checker (fboundp checker))
            (push (run-suite-fn "specials-census"
                    (lambda ()
                      (multiple-value-bind (pass report) (funcall checker)
                        (unless pass (format t "~&~A~%" report))
                        (if pass (values 1 0) (values 0 1)))))
                  results)))))
    ;; ---- the engine host's isolation test (internal record of 2026-11-19, decision of 2026-11-19) ----
    ;;
    ;; internal record of 2026-11-18's concurrency pin extended: every eval-time special the
    ;; specials census finds written to its global value is written by one
    ;; host request (tools/engine-host.lisp) and read by an overlapping one
    ;; on another thread, through XPath, XQuery and XSLT, and must answer as
    ;; the census judges it — ISOLATED where WITH-ENGINE-SCOPE binds it
    ;; fresh, SEEN where it stays shared — with the pins that hold what a
    ;; shared special is shared for. The host's log goes to a temporary
    ;; directory, the tree untouched.
    (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
      (when (probe-file (merge-pathnames "tools/engine-host-isolation.lisp" root))
        (push (run-suite-fn "engine-host-isolation"
                (lambda ()
                  (dolist (s '("cl-xml-vocabularies/xquery"))
                    (load-without-reload:load-without-reload s))
                  (unless (find-package "SPECIALS-CENSUS")
                    (load (merge-pathnames "tools/specials-census.lisp" root)))
                  (load (merge-pathnames "tools/engine-host.lisp" root))
                  (load (merge-pathnames "tools/engine-host-isolation.lisp" root))
                  (let* ((state (find-symbol "*STATE-DIRECTORY*" "ENGINE-HOST"))
                         (saved (symbol-value state)))
                    ;; the request threads read the GLOBAL value
                    (setf (symbol-value state) (merge-pathnames "engine-host-isolation/" (uiop:temporary-directory)))
                    (unwind-protect
                         (multiple-value-bind (pass report) (funcall (find-symbol "CHECK" "ENGINE-HOST-ISOLATION"))
                           (format t "~&~A~%" report)
                           (if pass (values 1 0) (values 0 1)))
                      (setf (symbol-value state) saved)))))
              results)))
    ;; ---- the engine host's 200-request run, pinned (internal record of 2026-11-19, decision of 2026-11-19) ----
    ;;
    ;; internal record of 2026-11-19 R3: the 200 were rebuilt from directory listings (every
    ;; eighth src/**/*.lisp ...), so a new source file moved them and a
    ;; before/after across commits compared different requests. The driver
    ;; (tools/engine-host-requests.lisp) now reads data/engine-host-requests.sexp;
    ;; the pin holds that the set read is the file's and that a source file
    ;; added to a twin of the tree moves none of it. No engine loaded.
    (let ((ehr (merge-pathnames "tools/engine-host-requests.lisp"
                                (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ehr)
        (push (run-suite-fn "engine-host-requests"
                (lambda ()
                  (load ehr)
                  ;; SKIPPED: its spec targets and twin when the copies
                  ;; are absent (internal record of 2026-12-01); a third value only then
                  (multiple-value-bind (pass report skipped) (funcall (find-symbol "CHECK" "ENGINE-HOST-REQUESTS"))
                    (format t "~&~A~%" report)
                    (let ((p (if pass 1 0)))
                      (if (plusp (or skipped 0)) (values p (- 1 p) skipped) (values p (- 1 p)))))))
              results)))
    ;; ---- Dynamism census: docs/dynamism-census.md is current (drift-guard) ----
    ;;
    ;; Added 2026-09-17 (backlog_compiler_lessons_to_cl item 4). Every
    ;; top-level form in src/eval + src/xslt + src/fn that reaches for a
    ;; name at run time (eval / intern / find-symbol / symbol-function /
    ;; fdefinition / compile / read-from-string), classified — the
    ;; compiler's refusal map. Same shape as the specials census.
    (let ((dc (merge-pathnames "tools/dynamism-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file dc)
        (handler-case (load dc) (error () nil))
        (let ((checker (and (find-package "DYNAMISM-CENSUS")
                            (find-symbol "CHECK" "DYNAMISM-CENSUS"))))
          (when (and checker (fboundp checker))
            (push (run-suite-fn "dynamism-census"
                    (lambda ()
                      (multiple-value-bind (pass report) (funcall checker)
                        (unless pass (format t "~&~A~%" report))
                        (if pass (values 1 0) (values 0 1)))))
                  results)))))
    ;; ---- W3C RDF 1.1 parser conformance (rdfxml / turtle / ntriples) ----
    ;;
    ;; Added 2026-08-18. These suites existed, were fully green, ran in
    ;; 131 ms — and were NOT in the gate, so `src/rdf/` was changeable
    ;; without anything noticing. Found while scoping the cxml-stp
    ;; removal: `src/rdf/rdfxml.lisp` is 44 STP references and the plan
    ;; was to rewrite it, which is exactly the work that must not be
    ;; done without a net.
    ;;
    ;; ▶ The general point, worth more than these three lines: the gate
    ;; is the project's definition of done, so a suite outside it is
    ;; not a safety net — it is a suite someone has to remember. Three
    ;; systems are registered in the .asd and only some are gated;
    ;; whether the rest belong here is a question worth asking once
    ;; rather than rediscovering per subsystem.
    (let ((suite-fns
            (handler-case
                (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/rdf-suite")
                       (let ((pkg (find-package "CL-XML-VOCABULARIES/RDF-SUITE")))
                         (and pkg
                              (remove nil
                                      (mapcar (lambda (spec)
                                                (let ((sym (find-symbol (cdr spec) pkg)))
                                                  (and sym (fboundp sym) (cons (car spec) sym))))
                                              '(("rdfxml-conformance"   . "RUN-RDFXML-SUITE")
                                                ("turtle-conformance"   . "RUN-TURTLE-SUITE")
                                                ("ntriples-conformance" . "RUN-NTRIPLES-SUITE")))))))
              (error () nil))))
      ;; The SPARQL DAWG curated set rides along — same package tree,
      ;; same omission, and it is the only thing in the gate that
      ;; exercises the SPARQL evaluator end to end.
      ;;
      ;; ▶ It is 11 cases and that is THIN — and as of 2026-09-08 it
      ;; is no longer the whole SPARQL net: SPARQL-MANIFEST-CEILINGS
      ;; below runs the FULL W3C manifest tree (1,202 tests across 69
      ;; manifests) in about two seconds. The corpus was already on
      ;; disk and already read by manifest.lisp; only the wiring was
      ;; missing, and src/sparql/CLAUDE.md had named that as the
      ;; outstanding followup.
      ;;
      ;; The stronger net for
      ;; src/sparql/results.lisp is the 443 .srx files in
      ;; test/rdf-tests/: reading all of them and comparing the
      ;; (variables, solutions, kind) triples is a 266 ms differential
      ;; and it is what actually gated the 2026-08-18 migration of
      ;; that reader off cxml-stp. Worth making permanent the next
      ;; time this area is touched; recorded rather than built here so
      ;; the gate addition stays one idea.
      (let ((curated (handler-case
                         (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/sparql-dawg")
                                (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                                  (and pkg (let ((sym (find-symbol "RUN-CURATED" pkg)))
                                             (and sym (fboundp sym) sym)))))
                       (error () nil))))
        (when curated
          (push (cons "sparql-dawg-curated" curated) suite-fns)))
      ;; ---- The FULL W3C SPARQL manifest tree, per-manifest ceilings ----
      ;;
      ;; One check per MANIFEST: it passes when its failures are at or
      ;; under the value measured when the table was written. Booked
      ;; that way rather than as a single pass-rate number so that a
      ;; regression names the manifest it happened in, and so that
      ;; sparql12 (RDF 1.2 triple terms, 156 of the 269 failures, a
      ;; spec this engine has not implemented) can be carried at its
      ;; measured value rather than excluded — implementing any of it
      ;; then SHOWS as a tighten advisory.
      ;;
      ;; A CEILING IS MAX FAILURES. See *MANIFEST-CEILINGS*.
      (let ((ceilings (handler-case
                          (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/sparql-dawg")
                                 (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                                   (and pkg (let ((sym (find-symbol "RUN-MANIFEST-CEILINGS" pkg)))
                                              (and sym (fboundp sym) sym)))))
                        (error () nil))))
        (when ceilings
          ;; every case that is not a plain pass, recorded for the case
          ;; register with its code and wrong value (internal record of 2026-12-01, decision of 2026-11-29)
          (push (run-suite-fn "sparql-manifest-ceilings"
                  (lambda () (funcall ceilings :verbose t :case-observer (%suite-case-observer))))
                results)))
      ;; ---- The RDF 1.2 parser suites, per-leaf ceilings (internal record of 2026-12-08) ----
      ;;
      ;; rdf12 Turtle syntax / eval, N-Triples syntax and TriG syntax, and
      ;; the rdf11 TriG manifest, each held to its max non-passes
      ;; (RDF-SUITE's *RDF12-SUITE-CEILINGS*); the rdf11 suites above stay
      ;; one label each. Until internal record of 2026-12-08 the RDF 1.2 leaves ran in no gate
      ;; label, only in internal record of 2026-12-07's instrument.
      (let ((rdf12 (and (find-package "CL-XML-VOCABULARIES/RDF-SUITE")
                        (let ((sym (find-symbol "RUN-RDF12-CEILINGS" "CL-XML-VOCABULARIES/RDF-SUITE")))
                          (and sym (fboundp sym) sym)))))
        (when rdf12
          (push (run-suite-fn "rdf12-parser-ceilings" (lambda () (funcall rdf12 :verbose t)))
                results)))
      (dolist (entry suite-fns)
        (push (run-suite-fn (car entry)
                (let ((fn (cdr entry)))
                  (lambda ()
                    ;; The runners return a LIST of (:status … :name …)
                    ;; plists rather than counts, so the tallying is
                    ;; here rather than in them.
                    (let ((rs (funcall fn)) (pass 0) (fail 0) (skip 0))
                      (dolist (r rs)
                        (case (getf r :status)
                          (:pass (incf pass))
                          (:skip (incf skip))
                          (t (incf fail)
                             (format t "~&  ~A: ~A~%" (car entry) (getf r :name)))))
                      (values pass fail skip)))))
              results)))

    ;; ---- The XML Name production, and its five consumers ----
    ;;
    ;; XML 1.0 §2.3 [4]/[4a] decide what may be spelled as a name. The
    ;; engine held one verbatim transcription (in /eval, out of reach of
    ;; the lexer that most needs it) and four approximations. The chip
    ;; that opened this named a pair of predicates in the lexer with
    ;; ZERO CALLERS; the live rule beside them was an ASCII regex, and
    ;; `élan` was XPST0003 at position 0. Cells run both directions —
    ;; the old predicates under-accepted 5,038 BMP code points and
    ;; over-accepted exactly three — and the two transcriptions that
    ;; remain (the umbrella's and /regex's independent one) are swept
    ;; against each other over every code point.
    (let ((cf (merge-pathnames "tools/ncname-production.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "NCNAME-PRODUCTION")
                           (find-symbol "RUN" "NCNAME-PRODUCTION"))))
          (when runner
            (push (run-suite-fn "ncname-production"
                    ;; skips third only when a spec copy is absent (internal record of 2026-12-01)
                    (lambda () (multiple-value-bind (p f s) (funcall runner)
                                 (if s (values p f s) (values p f)))))
                  results)))))

    ;; ---- XPointer conformance (the first suite THAT system ever had) ----
    ;;
    ;; 582 lines, no test file, no gate entry. It compiled, which is the
    ;; only reason nobody noticed — a system that loads and is never
    ;; exercised looks exactly like one that works. Cells are anchored to
    ;; specs/xptr-framework-rec03.xml, acquired 2026-08-30; reading the
    ;; code against that document found two conformance gaps (§3.2 and
    ;; §3.3 both make an unresolved pointer an ERROR, where this returned
    ;; NIL) and three false §-citations.
    (let ((cf (merge-pathnames "tools/xpointer-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "XPOINTER-CONFORMANCE")
                           (find-symbol "RUN" "XPOINTER-CONFORMANCE"))))
          (when runner
            (push (run-suite-fn "xpointer-conformance"
                    (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                  results)))))

    ;; ---- XInclude 1.0 conformance (the first suite this system ever had) ----
    ;;
    ;; /xinclude and /xpointer were 954 lines with no test file and no
    ;; gate suite, which is how /xinclude spent twelve days unable to
    ;; compile standalone without anything going red. Nine resolution
    ;; cases plus the htmx rewrite, every expectation either measured
    ;; against the pre-port implementation or taken from XInclude 1.0
    ;; where that implementation was wrong (xi:fallback never ran).
    (let ((cf (merge-pathnames "tools/xinclude-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "XINCLUDE-CONFORMANCE")
                           (find-symbol "RUN" "XINCLUDE-CONFORMANCE"))))
          (when runner
            (push (run-suite-fn "xinclude-conformance"
                    (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                  results)))))
    ;; ---- the W3C XML Conformance Test Suite, its failures booked ----
    ;; (test/xmlconf-ceilings.lisp; internal record of 2026-11-09, review H10): the README's XML
    ;; 1.0 and 1.1 figures, held. About a second. Loaded inside the suite: a
    ;; file that does not load is a red suite, never a vanished one.
    (let ((xc (merge-pathnames "test/xmlconf-ceilings.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file xc)
        (push (run-suite-fn "xmlconf-ceilings"
                (lambda ()
                  (load xc)
                  (funcall (find-symbol "RUN-XMLCONF-CEILINGS" "CL-XML-VOCABULARIES/TEST"))))
              results)))
    ;; ---- docx-splice (test/docx-splice-tests.lisp, 2026-11-14) ----
    ;; src/docx and src/archive had no gate suite; the OfficeCLI trial found
    ;; SPLICE-TEXT-RANGE leaving emptied runs behind. Six cells, milliseconds.
    (let ((ds (merge-pathnames "test/docx-splice-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ds)
        (push (run-suite-fn "docx-splice"
                (lambda ()
                  (load-without-reload:load-without-reload "cl-xml-vocabularies/ooxml")
                  (load ds)
                  (funcall (find-symbol "RUN-DOCX-SPLICE-TESTS" "CL-XML-VOCABULARIES/TEST"))))
              results)))

    ;; ---- dependency guard (the load graph as a checked property) ----
    ;;
    ;; "Loadable but not automatically included" is a property of the
    ;; ASDF closure, not of call sites. This asks ASDF which systems
    ;; reach cxml-stp / fxml and asserts the core dom reaches neither
    ;; and each backend reaches only its own. Cheap — no code is loaded
    ;; to answer it — and it is the only suite here that could catch a
    ;; dependency creeping back in through a .asd edit.
    (let ((cf (merge-pathnames "tools/dependency-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "DEPENDENCY-GUARD")
                           (find-symbol "RUN" "DEPENDENCY-GUARD"))))
          (when runner
            (push (run-suite-fn "dependency-guard"
                    (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                  results)))))

    ;; ---- dependency pins (internal record of 2026-11-22, decision of 2026-11-21) ----
    ;;
    ;; The unpublished dependencies (cl-xml-xmlns, heddle) at the commits
    ;; data/dependency-pins.sexp names: each read where ASDF resolves it and
    ;; refused by name, with both commits, when it is another. A dependency
    ;; with no git metadata (the remote mirror) is judged by the commit
    ;; tools/remote-gate.sh sync recorded beside it, .dependency-head
    ;; (internal record of 2026-11-22, decision of 2026-11-22); with none recorded, a named skip.
    (let ((pf (merge-pathnames "test/dependency-pins.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file pf)
        (push (run-suite-fn "dependency-pins"
                (lambda ()
                  (load pf)
                  (funcall (find-symbol "RUN" "CL-XML-VOCABULARIES/DEPENDENCY-PINS"))))
              results)))

    ;; ---- cold compile: no undefined-variable warning (drift-guard) ----
    ;;
    ;; A working checkout's warm FASL cache hides a whole class: an
    ;; unescaped `"` in a docstring (the rest of it compiles as free
    ;; variables, flushed as dead code, the docstring truncated) and a
    ;; DEFVAR placed after its first reader. Only a cold compile sees
    ;; either, so this runs a child SBCL over the SAME source tree into
    ;; a scratch FASL cache, then compiles each system alone, then LOADs
    ;; every tools/ file this gate LOADs, each in a fresh child of a core
    ;; saved from the cold child's FASLs (internal record of 2026-11-09; forks until internal record of 2026-12-17). Not ~10 s, as this said when it was nine systems: 238 s
    ;; of a 3,938 s gate measured (review, 2026-11-09), the tools/ half
    ;; ~45 s more (internal record of 2026-11-09 S2). Found by verifying a staged state in
    ;; a local clone (31bd40e); sixteen instances were waiting.
    (let ((cf (merge-pathnames "tools/cold-compile-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "COLD-COMPILE-GUARD")
                           (find-symbol "RUN" "COLD-COMPILE-GUARD"))))
          (when runner
            (push (run-suite-fn "cold-compile-guard"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner :verbose nil)
                        (values p f))))
                  results)))))

    ;; ---- the wide build compiles (internal record of 2026-12-08, decision of 2026-12-08) ----
    ;; tools/wide-compile.lisp: a child SBCL builds cl-xml-vocabularies/dom
    ;; COLD from a scratch copy of this tree whose RECORD-INDEX is
    ;; (signed-byte 64), failing on any full WARNING; then internal record of 2026-12-08's
    ;; counterfactual (one site I32SIMPLE) planted in the copy must be
    ;; refused, the WARNING named. A site that spells I32SIMPLE for a record
    ;; index is green everywhere else. 17 s cold on the Apple M5 Max machine (internal record of 2026-12-08 S1).
    (let ((wf (merge-pathnames "tools/wide-compile.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file wf)
        (push (run-suite-fn "wide-compile"
                (lambda ()
                  (load wf)
                  (funcall (find-symbol "RUN" "WIDE-COMPILE"))))
              results)))

    ;; ---- the owned Unicode tables (internal record of 2026-12-08, decisions of 2026-12-08, 2026-12-08, 2026-12-08) ----
    ;; test/owned-unicode-tests.lisp: the generator (tools/ucd-tables.lisp, internal record of 2026-12-08)
    ;; against its manifest, a planted one-byte change refused by name, and
    ;; regeneration byte-identical; the cells reading the untracked UCD
    ;; sources skip where they are not cached.
    (let ((of (merge-pathnames "test/owned-unicode-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file of)
        (push (run-suite-fn "owned-unicode"
                (lambda ()
                  (load of)
                  (funcall (find-symbol "RUN" "OWNED-UNICODE-TESTS"))))
              results)))

    ;; ---- the host layer's hash tables (internal record of 2026-12-11, decision of 2026-12-11) ----
    ;; test/host-hash-tables-tests.lisp: host:make-hash-table*'s weak keys,
    ;; every weakness kind, a bogus kind refused, four threads on one
    ;; synchronized table. It needs the host layer alone, so CCL runs the same
    ;; file (internal record of 2026-12-11 instruments/cells.lisp).
    (let ((hf (merge-pathnames "test/host-hash-tables-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file hf)
        (push (run-suite-fn "host-hash-tables"
                (lambda ()
                  (load hf)
                  (funcall (find-symbol "RUN" "HOST-HASH-TABLES-TESTS"))))
              results)))

    ;; ---- DOM + XPath on Clozure CL (internal record of 2026-12-12; decisions 2365, 2433) ----
    ;; test/ccl-smoke.lisp: a cold CCL child loads /xpath from this image's
    ;; own source registry and evaluates test/ccl-smoke-cells.lisp; each
    ;; cell's value is compared with this image's, so the oracle is this
    ;; run's SBCL. Its two census cells (a possibly-NIL LOAD-TIME-VALUE, an
    ;; SBCL-only character name) run on every host. A host with no CCL
    ;; ($CCL unset, none where the project keeps it) skips the load and the
    ;; cells BY NAME; a host that names one ($CCL) or has one is required.
    (let ((cf (merge-pathnames "test/ccl-smoke.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (push (run-suite-fn "ccl-smoke"
                (lambda ()
                  (load cf)
                  (funcall (find-symbol "RUN" "CCL-SMOKE-TESTS"))))
              results)))

    ;; ---- the W3C QT3 subset on Clozure CL (internal record of 2026-12-12; decision of 2026-12-12) ----
    ;; test/ccl-qt3.lisp: a cold CCL child (a 16 MB thread stack) loads
    ;; cl-xml-vocabularies/test from this image's own source registry and runs
    ;; test/ccl-qt3-sets.lisp's QT3 sets through the gate's driver; this image
    ;; runs the same sets, and each case's outcome and code are compared, so the
    ;; oracle is this run's SBCL. ccl-smoke's absence rule: a host with no CCL
    ;; skips it BY NAME; a host that names one ($CCL) or has one requires it.
    (let ((cf (merge-pathnames "test/ccl-qt3.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (push (run-suite-fn "ccl-qt3"
                (lambda ()
                  (load cf)
                  (funcall (find-symbol "RUN" "CCL-QT3-TESTS"))))
              results)
        ;; ---- the rest of the implemented QT3 list on Clozure CL (internal record of 2026-12-12) ----
        ;; the same comparison of every implemented set ccl-qt3 does not run, a
        ;; label of its own for its minutes; the same absence rule
        (push (run-suite-fn "ccl-qt3-full"
                (lambda ()
                  (load cf)
                  (funcall (find-symbol "RUN-FULL" "CCL-QT3-TESTS"))))
              results)))

    ;; ---- navigator conformance (representation drift-guard) ----
    ;;
    ;; A tree built from a character stream and one built from an event
    ;; stream may differ internally as much as their optimisations
    ;; require; what they owe each other is that NOTHING ABOVE THE
    ;; NAVIGATOR CAN TELL THEM APART. This asserts that, plus the XDM
    ;; invariants a CONSTRUCTED node must satisfy (parentless, its own
    ;; root) — the two facts a 2026-08-18 port got wrong and nothing
    ;; caught until three AxisStep sets left the clean QT3 band.
    (let ((cf (merge-pathnames "tools/navigator-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "NAVIGATOR-CONFORMANCE")
                           (find-symbol "RUN" "NAVIGATOR-CONFORMANCE"))))
          (when runner
            (push (run-suite-fn "navigator-conformance"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner) (values p f))))
                  results)))))

    ;; ---- numeric fast path (agreement + did-it-even-run guard) ----
    ;;
    ;; FAST-PARSE-XNUM shortcuts the common numeric shapes ahead of the
    ;; general reader path, under PARSE-XNUM, which has fourteen call
    ;; sites across eval / fn / xsd / xslt. A wrong ACCEPT there would
    ;; change what a number is in comparisons, casts, sort keys and
    ;; facets simultaneously, so the suite asserts agreement with the
    ;; general path — and a minimum take-up, because a shortcut that
    ;; declines everything agrees perfectly.
    (let ((cf (merge-pathnames "tools/numeric-fast-path-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "NUMERIC-FAST-PATH-GUARD")
                           (find-symbol "RUN" "NUMERIC-FAST-PATH-GUARD"))))
          (when runner
            (push (run-suite-fn "numeric-fast-path-guard"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner) (values p f))))
                  results)))))

    ;; ---- source-octet blit (fidelity + did-it-even-run guard) ----
    ;;
    ;; The octet sink copies an element's children straight out of the
    ;; parse buffer. That trades BYTE equality with the tree serialiser
    ;; for source fidelity (`&#65;` stays `&#65;`), so the property is
    ;; infoset equality, checked by reparsing both outputs. And every
    ;; case declares whether it must blit: the first version of this
    ;; differential passed with the feature switched off, because the
    ;; fast path was gated on a sink TYPE the tee does not have.
    (let ((cf (merge-pathnames "tools/source-blit-guard.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "SOURCE-BLIT-GUARD")
                           (find-symbol "RUN" "SOURCE-BLIT-GUARD"))))
          (when runner
            (push (run-suite-fn "source-blit-guard"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner) (values p f))))
                  results)))))

    ;; ---- W3C spec error codes ↔ raise sites (drift-guard) ----
    ;; Undeclared code => RED; a code smuggled into a message string
    ;; instead of the code slot => RED. The second half is the forcing
    ;; function eval-error's docstring lacked: it described an
    ;; untyped→typed migration and noted both shapes coexist "until
    ;; that migration is complete", and nothing made it complete.
    (let ((cf (merge-pathnames "tools/spec-code-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "SPEC-CODE-CONFORMANCE")
                           (find-symbol "RUN" "SPEC-CODE-CONFORMANCE"))))
          (when runner
            (push (run-suite-fn "spec-code-conformance"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))))
    ;; The SENTENCE half of the same idea: spec-code-conformance above
    ;; checks the declared CODES against their raise sites, this checks
    ;; the declared normative SENTENCES against the local RECs. A quote
    ;; in a docstring is an unchecked claim, and three had drifted by
    ;; the time this was written.
    ;; The spec-rule guard's LINKAGE check consults cg:, so the graph
    ;; substrate is loaded here rather than at boundary-control's site
    ;; 500 lines below. It is the SAME load, moved earlier: the graph is
    ;; built once per image and cached, both suites share this image, so
    ;; boundary-control's own query is free afterwards. Measured
    ;; 2026-08-28: build ~9 s, every query after it sub-millisecond.
    (handler-case
        (progn (load-without-reload:load-without-reload :cl-xml-vocabularies/graph)
               (load (merge-pathnames "tools/code-graph.lisp"
                                      (asdf:system-source-directory
                                        :cl-xml-vocabularies))))
      (error () nil))
    ;; /xquery for the SAME reason and by the same precedent as the
    ;; graph above: a spec rule names a site in it, and this guard runs
    ;; ~90 lines before the XQuery suites load it. Without this the
    ;; rule reports "package CL-XML-VOCABULARIES/XQUERY does not exist"
    ;; and fails — correctly, since a pointer the gate cannot resolve
    ;; is exactly what the liveness check is for. It is the SAME load,
    ;; moved earlier; ASDF makes the later one a no-op.
    (handler-case (load-without-reload:load-without-reload :cl-xml-vocabularies/xquery)
      (error () nil))
    (let ((sr (merge-pathnames "tools/spec-rule-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sr)
        (handler-case (load sr) (error () nil))
        (let ((runner (and (find-package "SPEC-RULE-CONFORMANCE")
                           (find-symbol "RUN" "SPEC-RULE-CONFORMANCE"))))
          (when runner
            (push (run-suite-fn "spec-rule-conformance"
                    (lambda ()
                      ;; a third value only when a cited spec copy is
                      ;; absent: its skips (internal record of 2026-12-01)
                      (multiple-value-bind (p f s) (funcall runner :verbose nil)
                        (if s (values p f s) (values p f)))))
                  results)))))
    ;; ---- The W3C reference corpus, regenerated through this engine ----
    ;;
    ;; specs/to-semantic-xhtml.xsl raises the spec generator's div soup
    ;; to HTML5 sectioning and normalises the function-signature surface
    ;; across three spec generations. This regenerates all nine documents
    ;; THROUGH THIS ENGINE and asserts the transform loses nothing: every
    ;; source id survives exactly once, every heading's text is unchanged,
    ;; every text node is identical, no signature is counted twice.
    ;;
    ;; It ENUMERATES nine named files rather than sampling a walked tree,
    ;; which is the whole difference from the arrangement 679fef7 undid —
    ;; there, acquiring a document reshuffled which 200 files two suites
    ;; ran and moved the total three times in one day. Here a tenth
    ;; document moves the total by a known amount, in this suite, on the
    ;; run you add it.
    ;;
    ;; Compares the DATA MODEL, not bytes: the engine writes <br/> where
    ;; Saxon writes <br />, and Serialization 3.1 requires "minimized tag
    ;; syntax" without requiring the space, so a byte gate would go red
    ;; for a non-defect.
    (let ((sc (merge-pathnames "tools/spec-corpus.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sc)
        (handler-case (load sc) (error () nil))
        (let ((checker (and (find-package "SPEC-CORPUS")
                            (find-symbol "CHECK" "SPEC-CORPUS"))))
          (when checker
            (push (run-suite-fn "spec-corpus"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- the html5 navigator backend: fixtures + the converter differential ----
    ;;
    ;; src/dom/html5-navigator.lisp (2026-09-02) addresses cl-html5-parser's
    ;; DOM directly. Its oracle is tools/spec-convert.lisp's route (same DOM,
    ;; serialised and scaffold-parsed): signature and semantic-transform
    ;; output must agree per retrieved document, and a fixture set pins the
    ;; HTML facts the backend exists for. Skips the differential per
    ;; document when specs/retrieved/ (gitignored) is absent; skips the
    ;; whole suite when cl-html5-parser cannot be loaded.
    (let ((hc (merge-pathnames "tools/html5-navigator-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
          (sc (merge-pathnames "tools/spec-convert.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (and (probe-file hc) (probe-file sc)
                 (load-suite :cl-xml-vocabularies/dom-html5))
        (handler-case (progn (load sc) (load hc)) (error () nil))
        (let ((checker (and (find-package "HTML5-NAVIGATOR-CHECK")
                            (find-symbol "CHECK" "HTML5-NAVIGATOR-CHECK"))))
          (when checker
            (push (run-suite-fn "html5-navigator"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- the curated §-anchor table, checked against the tracked spec ----
    ;;
    ;; Wired the run after tools/spec-corpus.lisp made a SPARQL document
    ;; trackable, which is what made *SECTION-TITLES* checkable at all.
    ;; 41 checks: 2 per entry over the 20 :sparql-query entries, plus one
    ;; per key asserting the key HAS entries — because a suite that
    ;; checks nothing reports `pass 0, fail 0` and shows as green.
    (let ((sa (merge-pathnames "tools/section-anchor-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sa)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load sa) (error () nil))
        (let ((checker (and (find-package "SECTION-ANCHORS")
                            (find-symbol "CHECK" "SECTION-ANCHORS"))))
          (when checker
            (push (run-suite-fn "section-anchors"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- do the spec queries read the markup faithfully? ----
    ;;
    ;; tools/spec-queries.lisp answers spec questions by XPath over the
    ;; tracked documents' markup instead of by substring over stripped
    ;; text. Its CHECK is the automated parity: strip ≡ parse character
    ;; for character (whitespace removed) for every tracked document,
    ;; and every registered query cell's answer both contains its
    ;; expected phrase and occurs in the raw text — transform → raw —
    ;; with a known-bad cell per query. On its first run it found the
    ;; stripper keeping comment text as prose (2026-09-04).
    (let ((sq (merge-pathnames "tools/spec-queries.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sq)
        (handler-case (load sq) (error () nil))
        (let ((checker (and (find-package "SPEC-QUERIES")
                            (find-symbol "CHECK" "SPEC-QUERIES"))))
          (when checker
            (push (run-suite-fn "spec-queries"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- does an anchor citation still mean the same section? ----
    ;;
    ;; tools/spec-continuity.lisp (internal record of 2026-11-04): tier 1, the same anchor with
    ;; the same verbatim title, settles a citation unread; tier 2 compares a
    ;; retitled or gone anchor's own text between revisions, and a section
    ;; continues as its mutual strict nearest neighbour. CHECK runs the pins
    ;; (retitled, successor, overlap, no successor, the two known-moved
    ;; sections, unrelated pairs and twins, @REV and plain citations) and
    ;; re-measures the controls over every pair of held revisions, so the
    ;; successor ceiling it records is the measured one (about 45 s).
    (let ((sc (merge-pathnames "tools/spec-continuity.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sc)
        (handler-case (load sc) (error () nil))
        (let ((checker (and (find-package "SPEC-CONTINUITY")
                            (find-symbol "CHECK" "SPEC-CONTINUITY"))))
          (when checker
            (push (run-suite-fn "spec-continuity"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- is every tracked document's semantic form the one committed? ----
    ;;
    ;; tools/semantic-forms.lisp (internal record of 2026-12-08, decision of 2026-12-08): the
    ;; byte-identical regression over the form every spec reader queries.
    ;; Each tracked document's semantic form (SPEC-QUERIES::SEMANTIC-TEXT)
    ;; against its SHA-256 row in data/semantic-forms.sexp; a form changes
    ;; only where a commit rewrites its row through WRITE-TABLE :EXPECTED,
    ;; which refuses any other change.
    (let ((sf (merge-pathnames "tools/semantic-forms.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sf)
        (handler-case (load sf) (error () nil))
        (let ((checker (and (find-package "SEMANTIC-FORMS")
                            (find-symbol "CHECK" "SEMANTIC-FORMS"))))
          (when checker
            (push (run-suite-fn "semantic-forms"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- is one file's typed projection faithful to its instruments? ----
    ;;
    ;; tools/code-document.lisp projects a source file into an XML
    ;; document — per function its guards (the door), raise-set,
    ;; discharges, dispatch, calls, callers, citations; per macro its
    ;; shape and sites — and answers named XPath queries over it. Its
    ;; CHECK is the parity: function count and cc ≡ crap, raise codes ≡ a
    ;; line scan, called-by ≡ cg, every query documented, celled and with
    ;; a known-bad. Two files enumerated in *checked-files*.
    (let ((cd (merge-pathnames "tools/code-document.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cd)
        (handler-case (load cd) (error () nil))
        (let ((checker (and (find-package "CODE-DOCUMENT")
                            (find-symbol "CHECK" "CODE-DOCUMENT"))))
          (when checker
            (push (run-suite-fn "code-document"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- the CL Code DOM: builder contract and its schema ----
    ;;
    ;; test/code-dom-builder-tests.lisp: the projection is a function of
    ;; the TEXT (no interning, no truncation over src/), every definer
    ;; projects as itself, NCName tags, (setf f) names, stable attribute
    ;; nodes, an XDM document node, and the edit path's reconstruction.
    ;; test/code-dom-schema-tests.lisp: src/code-dom/code-dom.rnc against
    ;; the builder's output over every src file (narrative
    ;; code-dom-builder-defects-2026-10).
    (handler-case (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/code-dom")
                         (load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng"))
      (error () nil))
    (dolist (suite '(("code-dom-builder" "test/code-dom-builder-tests.lisp" "CODE-DOM-BUILDER-TESTS")
                     ("code-dom-schema" "test/code-dom-schema-tests.lisp" "CODE-DOM-SCHEMA-TESTS")))
      (destructuring-bind (label rel package) suite
        (let ((file (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (and (probe-file file) (find-package "CL-XML-VOCABULARIES/CODE-DOM"))
            (handler-case (load file) (error () nil))
            (let ((runner (and (find-package package) (find-symbol "RUN" package))))
              (when runner
                (push (run-suite-fn label
                        (lambda ()
                          (let ((r (funcall runner)))
                            (dolist (f (getf r :failures))
                              (format t "~&  [~A FAIL] ~A~%" label (first f)))
                            (values (getf r :pass) (getf r :fail) nil))))
                      results)))))))
    ;; ---- the gate's results as an XML event stream ----
    ;;
    ;; test/gate-results-tests.lisp: tools/gate-results.lisp's file and
    ;; growing tree both valid against tools/gate-results/gate-results.rnc
    ;; (with known-bad cells first), a closed suite on disk while the gate
    ;; is open, a failing sink disabling the stream without raising
    ;; (narrative gate-results-stream-2026-10).
    (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
      (when (and (find-package "CL-XML-VOCABULARIES/RELAXNG")
                 (probe-file (merge-pathnames "test/gate-results-tests.lisp" root)))
        (unless (find-package "GATE-RESULTS")
          (handler-case (load (merge-pathnames "tools/gate-results.lisp" root)) (error () nil)))
        (handler-case (load (merge-pathnames "test/gate-results-tests.lisp" root)) (error () nil))
        (let ((runner (and (find-package "GATE-RESULTS-TESTS")
                           (find-symbol "RUN" "GATE-RESULTS-TESTS"))))
          (push (if runner
                    (run-suite-fn "gate-results"
                      (lambda ()
                        (let ((r (funcall runner)))
                          (dolist (f (getf r :failures))
                            (format t "~&  [gate-results FAIL] ~A~%" (first f)))
                          (values (getf r :pass) (getf r :fail) nil))))
                    (progn (format t "~&  gate-results: the suite did not load~%")
                           (list "gate-results" 0 1 nil)))
                results))))
    ;; ---- the code DOM as a projection over its file, and its output side ----
    ;;
    ;; test/code-dom-lossless-tests.lisp: the text and comment nodes a
    ;; file's document reaches are the file, byte for byte, over every src
    ;; file — and the one-sided byte law's companions: each element's text
    ;; is its own source, no comment hides in a text node, comment nodes
    ;; against clgrep and a raw line regex, the ownership rule, node
    ;; identity, an edit going stale. test/code-dom-transform-tests.lisp: an
    ;; XSLT identity over each file into a piece document is the file with 0
    ;; bytes copied, and defstruct -> define-record matches an independent
    ;; source-parse edit with every comment kept. One check per cell, then
    ;; one per known-bad that must turn its cell red (narrative
    ;; code-dom-lossless-2026-10; docs/backlog/code-dom-lossless.xhtml).
    ;; A file that will not LOAD is a failing suite here, not a missing one.
    (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/xslt") (error () nil))
    (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/form-address") (error () nil))
    (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/lossless-edit") (error () nil))
    (handler-case (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/citation-document")
                         (unless (find-package "REV-URI")
                           (load (merge-pathnames "tools/rev-uri.lisp"
                                                  (asdf:system-source-directory :cl-xml-vocabularies)))))
      (error () nil))
    ;; test/code-dom-lazy-tests.lisp: queries whose steps can match only
    ;; elements make none of a projected file's text nodes, and every
    ;; battery query answers as the reference engine does
    ;; (narrative code-dom-lazy-descendants-2026-10).
    (dolist (suite '(("code-dom-lossless" "test/code-dom-lossless-tests.lisp" "CODE-DOM-LOSSLESS-TESTS")
                     ;; in a CHILD with these systems (internal record of 2026-12-07, decision
                     ;; 1568): in this image it retained +321 to +335 MB
                     ;; (the x86-64 Linux machine); its RUN's plist answer is read as counts
                     ;; (%CHILD-COUNTS)
                     ("code-dom-transform" "test/code-dom-transform-tests.lisp" "CODE-DOM-TRANSFORM-TESTS"
                      ("cl-xml-vocabularies/xslt" "cl-xml-vocabularies/code-dom"
                       "cl-xml-vocabularies/source-parse" "cl-xml-vocabularies/records"))
                     ("code-dom-lazy" "test/code-dom-lazy-tests.lisp" "CODE-DOM-LAZY-TESTS")
                     ;; test/code-dom-owners-tests.lisp: the code DOM's
                     ;; owners against rev-uri's form scanner and the
                     ;; citation documents (narrative code-dom-heads-2026-10);
                     ;; read with rev-uri:: and citation-document: symbols,
                     ;; so both are loaded above
                     ("code-dom-owners" "test/code-dom-owners-tests.lisp" "CODE-DOM-OWNERS-TESTS")
                     ;; test/form-address-tests.lisp: the editors' form
                     ;; NAMES read through the lossless code DOM — every
                     ;; src definer reached by its written name, its offset
                     ;; its own `(' (narrative editor-form-names-2026-10);
                     ;; needs the form-address system, loaded here
                     ("form-address" "test/form-address-tests.lisp" "FORM-ADDRESS-TESTS")
                     ;; test/lossless-edit-tests.lisp: the editors' checks
                     ;; over the lossless DOM — a moved delimiter named in
                     ;; XPath terms, a text change passing (narrative
                     ;; 2026-10-09-code-dom-editing); needs the
                     ;; lossless-edit system, loaded above
                     ("lossless-edit" "test/lossless-edit-tests.lisp" "LOSSLESS-EDIT-TESTS")))
      (destructuring-bind (label rel package &optional child-systems) suite
        (if child-systems
            ;; nothing of the suite loaded here: its file, its RUN and the
            ;; failures it prints are the child's
            (push (run-suite-fn label
                    (lambda () (run-suite-in-child-retrying label rel package child-systems)))
                  results)
            (let* ((file (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))
                   (load-error (handler-case (progn (load file) nil) (error (e) (princ-to-string e))))
                   (runner (and (find-package package) (find-symbol "RUN" package))))
              (push (run-suite-fn label
                      (lambda ()
                        (if (null runner)
                            (progn (format t "~&  [~A FAIL] did not load: ~A~%" label load-error)
                                   (values 0 1 nil))
                            (let ((r (funcall runner)))
                              (dolist (f (getf r :failures))
                                (format t "~&  [~A FAIL] ~A ~S~%" label (first f) (second f)))
                              (values (getf r :pass) (getf r :fail) (getf r :skip))))))
                    results)))))
    ;; ---- the XLink 1.1 conformance suite ----
    ;;
    ;; test/xlink-test/ is a catalogue any XLink implementation can run
    ;; (its README states the shape); tools/xlink-conformance.lisp is
    ;; this engine's driver. CHECK runs every case through src/xlink
    ;; and verifies the REC's examples in examples/ against a fresh
    ;; extraction from the tracked spec. Step four of the XLink
    ;; ecosystem goal (xlink-conformance-2026-09).
    (let ((xc (merge-pathnames "tools/xlink-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file xc)
        (handler-case (load xc) (error () nil))
        (let ((checker (and (find-package "XLINK-CONFORMANCE")
                            (find-symbol "CHECK" "XLINK-CONFORMANCE"))))
          (when checker
            (push (run-suite-fn "xlink-conformance"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- do the generator scripts pin the tree they act on? ----
    ;;
    ;; A tools/*.sh that runs sbcl cd's to the project root, and that is
    ;; not the same as choosing a TREE: ASDF resolves the paths, so from
    ;; a worktree it reads and WRITES the primary checkout. Four of these
    ;; scripts regenerate tracked artefacts, and the failure is silent —
    ;; spec-convert.sh --check reported a PASS against the wrong tree.
    ;;
    ;; 15 checks: one per sbcl script, one asserting the set is
    ;; non-empty, and TWO per exemption — that its file still exists and
    ;; that neither it nor the Lisp it loads mentions ASDF, so an
    ;; exemption cannot outlive the fact that justified it. Reads files
    ;; only, so it still answers on a tree where the engine will not
    ;; load, which is the tree most likely to be running a generator.
    (let ((sp (merge-pathnames "tools/script-pin-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sp)
        (handler-case (load sp) (error () nil))
        (let ((checker (and (find-package "SCRIPT-PINS")
                            (find-symbol "CHECK" "SCRIPT-PINS"))))
          (when checker
            (push (run-suite-fn "script-pins"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- investigation records: pre-registration proved from git ----
    ;;
    ;; Added 2026-10-24 (internal record of 2026-10-24 S4, internal record docs/investigations/): every record
    ;; validates against investigation.rnc; a record opened as a record
    ;; has each result first appear in a commit LATER than its hypothesis's
    ;; registration; a closed record has a result for every hypothesis; a
    ;; closed recommendation names what closed it. Retrospective records
    ;; count as skips: their order is cited, not provable. The checker
    ;; plants defects in a throwaway git repository first and is red on its
    ;; own instrument if it misses one. Reads files and git only.
    (let ((ic (merge-pathnames "tools/investigation-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ic)
        (push (run-suite-fn "investigation-records"
                (lambda ()
                  (load ic)
                  (funcall (find-symbol "CHECK" "INVESTIGATION-CHECK"))))
              results)))
    ;; ---- commit reasons: every commit names why (internal record of 2026-10-24 S5) ----
    ;;
    ;; Added 2026-10-25: a commit's `Reason: KIND REF' trailers, KIND from
    ;; the record vocabulary; a record reference must resolve. Unattributed
    ;; commits are accepted and marked: their count among the last 100
    ;; non-merge commits is held to data/commit-reasons.sexp's ceiling,
    ;; which only falls. A malformed trailer is red. Self-tests in a
    ;; throwaway repository first. Reads git only.
    (let ((cr (merge-pathnames "tools/commit-reasons.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cr)
        (push (run-suite-fn "commit-reasons"
                (lambda ()
                  (load cr)
                  (funcall (find-symbol "CHECK" "COMMIT-REASONS"))))
              results)))
    ;; ---- edit records: git notes on the commits that hold the edits ----
    ;;
    ;; Added 2026-10-25 (internal record of 2026-10-24 S6a): the notes under refs/notes/edits
    ;; on the last 100 commits validate (internal record docs/investigations/edits.rnc),
    ;; name their own commit, claim only files the commit changed, and
    ;; carry reasons that resolve. Self-tests the post-commit hook in
    ;; throwaway repositories, a note across fetch and merge included.
    (let ((en (merge-pathnames "tools/edit-notes.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file en)
        (push (run-suite-fn "edit-notes"
                (lambda ()
                  (load en)
                  (funcall (find-symbol "CHECK" "EDIT-NOTES"))))
              results)))
    ;; ---- the falsification helper proves itself ----
    ;;
    ;; Added 2026-11-17 (internal record of 2026-11-17, decision of 2026-11-16): tools/falsify.lisp holds
    ;; a repair removed in the image past every later load (internal record of 2026-11-16 R2:
    ;; the corpus warm-up's ASDF rebuild undid a removal). Its self-test, in
    ;; a scratch ASDF system: a removal holds; a plain LOAD undoes it and is
    ;; named; ENSURE mends it, counted; a measurement whose warm-up reloads
    ;; reads the removal; a :force rebuild leaves it in place.
    (let ((fh (merge-pathnames "tools/falsify.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file fh)
        (push (run-suite-fn "falsify"
                (lambda ()
                  (load fh)
                  (funcall (find-symbol "CHECK" "FALSIFY"))))
              results)))
    ;; ---- the land shard's ledger base (internal record of 2026-12-08, decision of 2026-12-08) ----
    ;; tools/land-fix.lisp CHECK: a branch's CC-ledger row booked from a
    ;; before-value other than main's is refused (pure cells, then a planted
    ;; branch in a throwaway repository). Reads git only.
    (let ((lf (merge-pathnames "tools/land-fix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file lf)
        (push (run-suite-fn "land-fix"
                (lambda ()
                  (load lf)
                  (funcall (find-symbol "CHECK" "LAND-FIX"))))
              results)))
    ;; ---- a worker's lifecycle and the landings rebuilt (internal record of 2026-12-17 S6-S8) ----
    ;; tools/worker-machine.lisp CHECK: data/worker-machine.scxml run by the
    ;; engine over a scratch event store — every state reachable, events out
    ;; of order refused with nothing written, a retried step a no-op, the
    ;; full-gate guard on report (a scratch git repository). tools/landing-
    ;; baseline.lisp CHECK: a planted landing rebuilt from planted ledger rows,
    ;; taken by the landing chart, written once. Process tools: land-time.
    (let ((wm (merge-pathnames "tools/worker-machine.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file wm)
        (push (run-suite-fn "worker-machine"
                (lambda ()
                  (load wm)
                  (funcall (find-symbol "CHECK" "WORKER-MACHINE") :stream *standard-output*)))
              results)))
    (let ((lb (merge-pathnames "tools/landing-baseline.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file lb)
        (push (run-suite-fn "landing-baseline"
                (lambda ()
                  (load lb)
                  (funcall (find-symbol "CHECK" "LANDING-BASELINE") :stream *standard-output*)))
              results)))
    ;; ---- the name grammar: new names REPORTED, never failed ----
    ;;
    ;; Added 2026-11-21 (internal record of 2026-11-21, decisions of 2026-11-20 and 2026-11-20): data/name-grammar.sexp
    ;; is the declared grammar of src/'s names, a read-only ability for
    ;; instruments; tools/name-grammar.lisp parses every name a src/ form
    ;; defines by it against a frozen base (data/name-grammar-base.sexp), in
    ;; the crap-cc-ratchet mould, and REPORTS each new name it does not read
    ;; as regular, per subsystem. It fails only on itself: the data file
    ;; malformed or naming a file that does not exist, the base missing, a
    ;; tree it cannot see — and, as crap-load, a load failure is a FAILED
    ;; suite, never a vanished one.
    (let ((ng (merge-pathnames "tools/name-grammar.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ng)
        (push (run-suite-fn "name-grammar"
                (lambda ()
                  (if (handler-case (progn (load ng) t)
                        (error (e)
                          (format t "~&  tools/name-grammar.lisp failed to load: ~A~%" e)
                          nil))
                      (funcall (find-symbol "CHECK" "NAME-GRAMMAR"))
                      (values 0 1))))
              results)))
    ;; ---- the promise check: every promise read again at landing, REPORTED ----
    ;;
    ;; Added 2026-12-13 (decision of 2026-12-13): tools/perception/promise-check.lisp
    ;; reads each promise decided.xml makes on a mapped door against the code
    ;; and the boundary at the last landing (the merge base with main), and
    ;; says kept or at risk, naming the cause — the code or the boundary. It
    ;; reports and never refuses (decision of 2026-12-13: only a decision withdraws a
    ;; promise); tools/land-shard.sh passes its PROMISE lines on. It fails only
    ;; on itself: its cells, the documents, a src/ tree it cannot see.
    (let ((pc (merge-pathnames "tools/perception/promise-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file pc)
        (push (run-suite-fn "promise-check"
                (lambda ()
                  (if (handler-case (progn (load pc) t)
                        (error (e)
                          (format t "~&  tools/perception/promise-check.lisp failed to load: ~A~%" e)
                          nil))
                      (funcall (find-symbol "CHECK" "PROMISE-CHECK"))
                      (values 0 1))))
              results)))
    ;; ---- the layered view: the agents' bootstrap, generated (W) ----
    ;;
    ;; Added 2026-11-10 (internal record of 2026-11-10, decision of 2026-11-10): CLAUDE.md (the L0) and
    ;; internal record docs/view/ are generated by tools/layered-view.lisp from the tree;
    ;; this regenerates them with the committed load state and is red on any
    ;; byte that differs (a stale page, L0 or hook message), on the tree's
    ;; lint (an instrument with no page, a bad prefix, a counting instrument
    ;; with no Unit: in its docstring, a rule with no Rule: line, a hook that
    ;; disagrees) and on a memory-derived file tracked. It plants each fault
    ;; in a scratch tree and a synthetic memory first. The real memory is not
    ;; in the commit: where it is, its lint prints as advisories (one skip).
    (let ((lv (merge-pathnames "tools/layered-view.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file lv)
        (push (run-suite-fn "layered-view"
                (lambda ()
                  (load lv)
                  (funcall (find-symbol "CHECK" "LAYERED-VIEW"))))
              results)))
    ;; ---- the audience lint: the published pages' internal identifiers ----
    ;;
    ;; Added 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-06; internal record of 2026-12-06 design b):
    ;; tools/audience-lint-scan.lisp (a Perl script until internal record of 2026-12-16) counts,
    ;; per published page, the internal
    ;; identifiers in prose (record ids, decision numbers, host, worker,
    ;; agent and branch names, unpublished paths, the maintainer's name);
    ;; red when a page's count grows past data/audience-ledger.tsv, which only
    ;; falls. The lint proves itself on a scratch tree first. Reads files only.
    (let ((al (merge-pathnames "tools/audience-lint.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file al)
        (push (run-suite-fn "audience-lint"
                (lambda ()
                  (load al)
                  (funcall (find-symbol "CHECK" "AUDIENCE-LINT"))))
              results)))
    ;; ---- the generated pages: each committed page is its writer's render ----
    ;;
    ;; internal record of 2026-12-08 (decision of 2026-12-08; docs/contributing/writing-standard.md rule
    ;; 8): data/generated-pages.sexp names each generated page, its writer
    ;; and its inputs; tools/generated-pages.lisp renders each one again and
    ;; compares, so a page edited by hand is red by name. It proves itself
    ;; on a scratch tree first. Writes nothing.
    (let ((gp (merge-pathnames "tools/generated-pages.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file gp)
        (push (run-suite-fn "generated-pages"
                (lambda ()
                  (load gp)
                  (funcall (find-symbol "CHECK" "GENERATED-PAGES"))))
              results)))
    ;; ---- the authority controller's gated classes (internal record of 2026-11-18, decision of 2026-11-18) ----
    ;;
    ;; data/authority-gated-classes.sexp, the rule in internal record docs/rules.md that names
    ;; it, and the controller (cl-authority-controller, read only) agree; the
    ;; controller arm SKIPS where ASDF does not find it. Land-time.
    (let ((ac (merge-pathnames "tools/authority-classes-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ac)
        (push (run-suite-fn "authority-classes"
                (lambda ()
                  (load ac)
                  (funcall (find-symbol "CHECK" "AUTHORITY-CLASSES"))))
              results)))
    ;; ---- licensed copies still carry the notice their licence requires ----
    ;;
    ;; Added 2026-09-30 with the RELAX NG acquisition: the OASIS Committee
    ;; Specifications may be copied only "provided that the above copyright
    ;; notice and this paragraph are included". Nothing in the corpus had
    ;; checked a notice before. XPath over each licensed tracked document.
    ;; Generalized 2026-10-09 to every licence in specs/ (W3C document, QT4
    ;; CG, W3C software-and-document, IETF BCP 78, OASIS) plus COMPLETENESS:
    ;; a file in specs/ neither licensed nor exempt fails. Extended
    ;; 2026-10-22 (the public-release pre-flight) to the third-party
    ;; material outside specs/ (*THIRD-PARTY*) and to the corpora NOTICE
    ;; must list (every one data/corpora.sexp pins).
    (let ((lc (merge-pathnames "tools/spec-licence-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file lc)
        (handler-case (load lc) (error () nil))
        (let ((checker (and (find-package "SPEC-LICENCE-CHECK")
                            (find-symbol "CHECK" "SPEC-LICENCE-CHECK"))))
          (when checker
            (push (run-suite-fn "spec-licence"
                    ;; skips third only when a spec copy is absent (internal record of 2026-12-01)
                    (lambda () (multiple-value-bind (p f s) (funcall checker)
                                 (if s (values p f s) (values p f)))))
                  results)))))
    ;; ---- one place per repository names its home ----
    ;;
    ;; Added 2026-10-23 (the release's last mile; David, 2026-10-22: "make
    ;; sure urls are system agnostic"). tools/home-url-scan.sh: a hosting
    ;; service, organisation or account is written only on the :homepage /
    ;; :source-control lines of cl-xml-vocabularies.asd, or where
    ;; tools/home-url-allowlist.txt names a third-party source that IS the
    ;; source, with its reason (HOME-URL-SUITE). Falsified: a link to heddle
    ;; under its former organisation, appended to README.md, failed it,
    ;; naming README.md and its line.
    (push (run-suite-fn "home-url" #'home-url-suite) results)
    ;; ---- external programs: every one the Lisp starts, declared ----
    ;;
    ;; internal record of 2026-12-15: the harness runs from Lisp — tools/harness-os.lisp does
    ;; what rm, cp, ln, chmod, env, mktemp, shasum, patch and sh -c did. The
    ;; census (tools/external-programs.lisp, code-query over every tracked
    ;; .lisp file) finds each call that starts a program, and each must be
    ;; declared in data/harness-platform.sexp with its class (git, an SBCL
    ;; child, an oracle, a script that is the suite's subject, outside the
    ;; gate) and why: an undeclared one, or a declaration whose site is gone,
    ;; is one failure each. Then the POSIX-only list: each a gate label.
    (let ((ep (merge-pathnames "tools/external-programs.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (push (run-suite-fn "external-programs"
              (lambda ()
                (load ep)
                ;; the guard's self-test cells, then one check for the tree
                (multiple-value-bind (ok problems cells) (uiop:symbol-call "EXTERNAL-PROGRAMS" "CHECK")
                  (let ((sites (length (uiop:symbol-call "EXTERNAL-PROGRAMS" "DECLARED-SITES"))))
                    (format t "~&  external-programs: ~d self-test cell~:p passed; ~d declared site~:p, ~:[~d problem~:p~;none undeclared~]~%"
                            cells sites ok (length problems))
                    (values (+ cells (if ok 1 0)) (length problems))))))
            results))
    ;; ---- RELAX NG: James Clark's spectest ----
    ;;
    ;; Added 2026-09-30 (narrative schematron-relaxng-2026-09). 385 test
    ;; cases: incorrect schemas must be rejected, correct ones compile, and
    ;; their valid/invalid instances accepted/rejected — scored four ways,
    ;; failures reported by spec section. Falsified by three mutants (no
    ;; validation, no §7.1, no §7.3/7.4 overlap checks), each failing exactly
    ;; the cases of the sections it disabled.
    (when (load-suite :cl-xml-vocabularies/relaxng)
      (let ((driver (merge-pathnames "test/relaxng/driver.lisp"
                                     (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file driver)
          (handler-case (load driver) (error () nil))
          (let ((runner (and (find-package "RELAXNG-SPECTEST") (find-symbol "RUN" "RELAXNG-SPECTEST"))))
            (when runner
              (push (run-suite-fn "relaxng-spectest"
                      (lambda () (multiple-value-bind (p f)
                                     (funcall runner :case-observer (%suite-case-observer))
                                   (values p f))))
                    results)))
          ;; The compact syntax (jing-trang's compacttest.xml, 87 cases):
          ;; incorrect texts rejected, correct ones translated, and each
          ;; translation EQUAL to its XML-syntax twin by simplified signature
          ;; (or, for the ten that are syntax but not schemas, by parsed IR).
          ;; Falsified: `*' read as oneOrMore fails 4 equivalent + 1
          ;; parse-equivalent; `|=' read as `=' fails 1 parse-equivalent.
          ;; Loaded after the spectest driver, whose path normalizer it uses.
          (let ((compact (merge-pathnames "test/relaxng/compact-driver.lisp"
                                          (asdf:system-source-directory :cl-xml-vocabularies))))
            (when (probe-file compact)
              (handler-case (load compact) (error () nil))
              (let ((runner (and (find-package "RELAXNG-COMPACTTEST") (find-symbol "RUN" "RELAXNG-COMPACTTEST"))))
                (when runner
                  (push (run-suite-fn "relaxng-compacttest"
                          (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                        results))))))))
    ;; ---- Schematron: the conformance suite ----
    ;;
    ;; Added 2026-09-30 (narrative schematron-relaxng-2026-09). 50 testcases
    ;; (test/schematron/conformance/, MIT): valid / invalid / error, SVRL
    ;; expectations for the svrl group. One contradiction and one defect in
    ;; the suite are reported apart (the driver's *contradictions* and
    ;; *defects*), so the count is 48. Falsified by four compiler mutants:
    ;; equal rule priorities (4 red), no attribute walk (1), no let-collision
    ;; check (3), report compiled as assert (11).
    (when (load-suite :cl-xml-vocabularies/schematron)
      (let ((driver (merge-pathnames "test/schematron/driver.lisp"
                                     (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file driver)
          (handler-case (load driver) (error () nil))
          (let ((runner (and (find-package "SCHEMATRON-CONFORMANCE") (find-symbol "RUN" "SCHEMATRON-CONFORMANCE"))))
            (when runner
              ;; each case's record for the case register (internal record of 2026-12-01)
              (push (run-suite-fn "schematron-conformance"
                      (lambda () (multiple-value-bind (p f)
                                     (funcall runner :case-observer (%suite-case-observer))
                                   (values p f))))
                    results)
              ;; this implementation's own cases for the 2025 deltas
              (push (run-suite-fn "schematron-2025"
                      (lambda () (multiple-value-bind (p f)
                                     (funcall runner :dir (merge-pathnames "test/schematron/cases-2025/"
                                                                           (asdf:system-source-directory :cl-xml-vocabularies))
                                                     :case-observer (%suite-case-observer))
                                   (values p f))))
                    results)))))
      ;; The edition-delta ledger (src/schematron/deltas.xml): every
      ;; element whose content model changed between the 2016, 2020 and
      ;; 2025 schemas (read by the RELAX NG compact reader) is claimed by a
      ;; delta, every claim is a change, every "implemented" names test
      ;; cases that exist. Falsified: a dropped claim, a false claim and a
      ;; missing test case each fail exactly one check.
      (when (load-suite :cl-xml-vocabularies/relaxng)
        (let ((editions (merge-pathnames "test/schematron/editions.lisp"
                                         (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (probe-file editions)
            (handler-case (load editions) (error () nil))
            (let ((checker (and (find-package "SCHEMATRON-EDITIONS") (find-symbol "CHECK" "SCHEMATRON-EDITIONS"))))
              (when checker
                (push (run-suite-fn "schematron-edition-deltas"
                        (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                      results)))))))
    ;; ---- literate source: every managed .lisp is its XHTML's tangle ----
    ;;
    ;; A .lisp with a sibling .xhtml is MANAGED (tools/literate.lisp,
    ;; docs/design-structured-documentation.md): the XHTML is the source
    ;; of truth and the .lisp its projection. The structure editors keep
    ;; the two together (absorb, or refuse and undo) and a PreToolUse hook
    ;; denies raw Edit/Write to the .lisp; this is the backstop for every
    ;; path neither sees — a shell write, a merge, an editor outside this
    ;; tooling. Reports `no managed files' rather than a silent pass 0.
    (when (load-suite :cl-xml-vocabularies/literate)
      (let ((checker (find-symbol "CHECK" "LITERATE")))
        (when checker
          (push (run-suite-fn "literate-parity"
                  (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                results))))
    ;; ---- revision URIs: rev:<repo>@<commit>/<path>#<xpointer> ----
    ;;
    ;; Added 2026-10-01 (narrative revision-uris-2026-10;
    ;; docs/design-revision-uris.md). A hostile fixture (every scheme, a
    ;; Lisp-2 pair, #. never evaluated, comments holding definitions), the
    ;; LEXICAL scanner's extents against the Lisp reader on real files, this
    ;; repository's own history, fn:doc / fn:unparsed-text, and definition
    ;; history on a throwaway repository with known commits. Falsified by
    ;; mutants: comments not skipped (8 red), namespaces collapsed (2),
    ;; in-package ignored (22), no fallback (1), the rev: handler
    ;; unregistered (8), file history counted as definition history (4).
    (when (and (load-suite :cl-xml-vocabularies/rev-uri) (load-suite :cl-xml-vocabularies/literate))
      (let ((tf (merge-pathnames "test/rev-uri/tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "REV-URI-TESTS") (find-symbol "RUN" "REV-URI-TESTS"))))
            (when runner
              (push (run-suite-fn "rev-uri"
                      (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- the reltable: every source file's related links ----
    ;;
    ;; Added 2026-10-03 (narrative reltable-2026-10; docs/design-reltable.md).
    ;; data/reltable.xml — an XLink linkbase laid out as a DITA relationship
    ;; table — must be the one the tree builds (the pre-commit hook rebuilds
    ;; it from the staged content), and is checked against oracles that are
    ;; not itself: ASDF's own component pathnames, reltable.rnc, XLink's
    ;; constraints, rev-uri, the DITA projection; the hook's index reader on
    ;; a throwaway repository. Falsified by run-time mutants: :pathname
    ;; ignored 3, static files dropped 3, index read as the worktree 3, an
    ;; arc naming an absent label 2, in-package ignored 4, an unescaped
    ;; href 2.
    ;; IN A CHILD SBCL (2026-10-03): 234 s in this heap (11.9% of the gate),
    ;; a fraction of that fresh — the same allocation-heavy-in-a-big-heap
    ;; cost as reltable-complete's; see RUN-SUITE-IN-CHILD.
    (when (and (load-suite :cl-xml-vocabularies/reltable) (load-suite :cl-xml-vocabularies/relaxng)
               (load-suite :cl-xml-vocabularies/xlink))
      (when (probe-file (merge-pathnames "test/reltable/tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))
        (push (run-suite-fn "reltable"
                (lambda () (run-suite-in-child "test/reltable/tests.lisp" "RELTABLE-TESTS"
                                               '("cl-xml-vocabularies/reltable" "cl-xml-vocabularies/relaxng"
                                                 "cl-xml-vocabularies/xlink" "cl-xml-vocabularies/impl"
                                                 ;; capability rows: the spec-key registry (2026-10-04)
                                                 "cl-xml-vocabularies/spec-cohesion"
                                                 ;; a path into an absent spec copy (internal record of 2026-12-01)
                                                 "cl-xml-vocabularies/spec-copies"))))
              results)))
    ;; ---- the COMPLETE reltable: derived rows, on demand ----
    ;;
    ;; Added 2026-10-03 (narrative reltable-2026-10). Nothing derived is
    ;; stored: the complete table is tools/reltable-complete.xsl over the
    ;; declared one, citations reached through doc() (citations:, spec-
    ;; sections:). Checked against each file's citation document read
    ;; directly, rev-uri, the derived section tables, a commit.
    ;; literate: the tangler is the oracle for the literate rows (2026-10-03)
    ;; IN A CHILD SBCL (2026-10-03): 501 s in this heap, 23 s in a fresh one
    ;; — see RUN-SUITE-IN-CHILD. The systems are loaded here first only as
    ;; the gate's usual load check (a broken system is a skip, as before).
    (when (and (load-suite :cl-xml-vocabularies/reltable-complete) (load-suite :cl-xml-vocabularies/relaxng)
               (load-suite :cl-xml-vocabularies/xlink) (load-suite :cl-xml-vocabularies/literate))
      (when (probe-file (merge-pathnames "test/reltable/complete-tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))
        (push (run-suite-fn "reltable-complete"
                (lambda () (run-suite-in-child "test/reltable/complete-tests.lisp" "RELTABLE-COMPLETE-TESTS"
                                               '("cl-xml-vocabularies/reltable-complete" "cl-xml-vocabularies/relaxng"
                                                 "cl-xml-vocabularies/xlink" "cl-xml-vocabularies/literate"
                                                 ;; r:href's parity oracle (2026-10-04)
                                                 "cl-xml-vocabularies/iri"))))
              results)))
    ;; ---- capability evidence against the loaded drivers ----
    ;;
    ;; Added 2026-10-04 (narrative capabilities-2026-10). The complete table
    ;; DERIVES each implementation row's status from the conformance ledgers
    ;; it points at, read as TEXT at the commit; this holds that reading to
    ;; the values the gate runs with, and every evidence scope to the suite's
    ;; own set population. Its OWN child: the drivers' system in the complete
    ;; child made that suite 447.6 s against ~21 s (measured 2026-10-04).
    (when (probe-file (merge-pathnames "test/reltable/capability-conformance-tests.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "capability-conformance"
              (lambda () (run-suite-in-child "test/reltable/capability-conformance-tests.lisp" "CAPABILITY-CONFORMANCE-TESTS"
                                             '("cl-xml-vocabularies/reltable-complete" "cl-xml-vocabularies/test"
                                               "cl-xml-vocabularies/sparql-dawg"))))
            results))
    ;; ---- changesets between sessions: typed references as the message ----
    ;;
    ;; Added 2026-10-03 (narrative changesets-2026-10;
    ;; docs/design-changesets.md). On a throwaway repository with TWO
    ;; worktrees sharing one object store: the changeset (changed / added /
    ;; removed / file), its linkbase resolving and valid XLink, the
    ;; three-way per-definition plan (take / already / conflict, by tokens),
    ;; apply by identity, a literate refusal, a snapshot resolved from the
    ;; other worktree. Falsified by run-time mutants: text not tokens 4,
    ;; ours ignored 3, anchor ignored 1, snapshot as HEAD 3, literate
    ;; refusal removed 1.
    (when (and (load-suite :cl-xml-vocabularies/changeset) (load-suite :cl-xml-vocabularies/xlink))
      (let ((tf (merge-pathnames "test/changeset/tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "CHANGESET-TESTS") (find-symbol "RUN" "CHANGESET-TESTS"))))
            (when runner
              (push (run-suite-fn "changeset"
                      (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- typed ids: a definition's identity as an xml:id ----
    ;;
    ;; Added 2026-10-03 (narrative reltable-2026-10). rev-uri:encode-pointer
    ;; / decode-pointer and tools/typed-id/typed-id.{rnc,sch}: cells; the Lisp
    ;; and the XPath encoder (the Schematron's) agreeing on every pointer in
    ;; the tree, round-trip, injective; the grammar (ordinals excluded); the
    ;; rules (identity, id mirrors xml:id, unique, a version as
    ;; pointer@digest). Falsified: _ kept 3, hex 10, decode lenient 1,
    ;; ordinals allowed 1, digest ignored 1.
    (when (and (load-suite :cl-xml-vocabularies/rev-uri) (load-suite :cl-xml-vocabularies/relaxng)
               (load-suite :cl-xml-vocabularies/schematron))
      (let ((tf (merge-pathnames "test/typed-id/tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "TYPED-ID-TESTS") (find-symbol "RUN" "TYPED-ID-TESTS"))))
            (when runner
              (push (run-suite-fn "typed-id"
                      (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- iri: the one place an IRI is minted (2026-10-04) ----
    ;;
    ;; cl-xml-vocabularies/iri, narrative iri-minting-2026-10. Cells for the
    ;; encoding (non-ASCII kept — fn:iri-to-uri's output refused); every href
    ;; of the complete reltable and of a changeset render a FIXPOINT of the
    ;; rule (the two other implementations, r:href and changeset's %rev); and
    ;; the SPARQL probe's joins as IRI EQUALITY — J2 sections, J3 pattern
    ;; files (with a no-base known-bad), J4 citation sites against a ledger
    ;; of the reltable's own coverage gaps that fails both ways; J5 project-
    ;; document sections (:citesDocumentAnchor ≡ the reltable's doc-section
    ;; targets, both ways; a document outside the tree has no IRI).
    (when (and (load-suite :cl-xml-vocabularies/iri) (load-suite :cl-xml-vocabularies/spec-cohesion)
               (load-suite :cl-xml-vocabularies/citation-graph) (load-suite :cl-xml-vocabularies/reltable-complete)
               (load-suite :cl-xml-vocabularies/changeset))
      (let ((tf (merge-pathnames "test/iri/tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "IRI-TESTS") (find-symbol "RUN" "IRI-TESTS"))))
            (when runner
              (push (run-suite-fn "iri"
                      (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- #R: definition references in the reader ----
    ;;
    ;; Added 2026-10-04 (narrative reader-reference-2026-10): #R"path#pointer"
    ;; refused at read without the tree (bare pointer, empty path, not
    ;; scheme(...), non-string); #nR still radix and the global readtable
    ;; untouched; a nickname pointer read canonical; print/read round trip
    ;; through iri:definition-ref; a missing file still reads; and checked
    ;; at LOAD, never at compile (a compiled fixture: clean compile, one
    ;; warning on load). Each claim falsified.
    (when (and (load-suite :cl-xml-vocabularies/reference)
               ;; its uses: the citation graph's +SECTION-SKELETON+, and
               ;; reltable-complete's +SECTION-SKELETON+ / +TRANSFORM-STRING+
               (load-suite :cl-xml-vocabularies/citation-graph)
               (load-suite :cl-xml-vocabularies/reltable-complete))
      (let ((tf (merge-pathnames "test/reference/tests.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "REFERENCE-TESTS") (find-symbol "RUN" "REFERENCE-TESTS"))))
            (when runner
              (push (run-suite-fn "reference"
                      (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- Lisp source as text: the non-interning parser ----
    ;;
    ;; Added 2026-10-02 (narrative citation-graph-on-edit-2026-10): the
    ;; raw-source projection a citation graph built on demand reads, so it
    ;; must be a function of the text — the CST it replaces refused four
    ;; files, 379 citations, on the IMAGE's state. Hand cells (the hard
    ;; ones first), then every tracked file's spans cover its text. Parity
    ;; with the CL reader runs cold: tools/source-parse-parity.lisp.
    ;; Since internal record of 2026-12-03 (decision of 2026-12-03) each file must read to its end, a
    ;; closer too many included, and the pre-commit hook's read check
    ;; (tools/read-check.lisp), which asks the same judgment of the index,
    ;; is run on planted files in a throwaway repository.
    ;; Falsified by mutants: #\ dispatch removed (3 cells, 82 files red),
    ;; comment span cut short (3 cells, 571 files), the governed form of a
    ;; #+ split off (2 cells), ; not ending a token (1 cell — the only
    ;; oracle that sees it; no file in the tree glues one).
    (when (load-suite :cl-xml-vocabularies/source-parse)
      (let ((tf (merge-pathnames "test/source-parse-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "CL-XML-VOCABULARIES/SOURCE-PARSE-TESTS")
                             (find-symbol "RUN-ALL" "CL-XML-VOCABULARIES/SOURCE-PARSE-TESTS"))))
            (when runner
              (push (run-suite-fn "source-parse"
                      (lambda () (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- spec citations: graphable, by schema ----
    ;;
    ;; Added 2026-10-02 (narrative citation-graph-on-edit-2026-10): each
    ;; source file's citations as a document, every citation inside the
    ;; definition holding it; parity with spec-cohesion's edges, every
    ;; document valid against tools/citation/citations.rnc, a fixture per
    ;; thing the grammar refuses and per citations.sch assertion, and the
    ;; assertions' failure counts held to tools/citation/ledger.sexp — a
    ;; RATCHET: the repair worklist may shrink, never grow. Falsified: a
    ;; ledger entry lowered by one (1 red), file-level citations dropped
    ;; from the document (parity red), comments' carrier made a symbol
    ;; (grammar red on every file with one).
    (when (and (load-suite :cl-xml-vocabularies/citation-document)
               (load-suite :cl-xml-vocabularies/relaxng) (load-suite :cl-xml-vocabularies/schematron))
      (let ((tf (merge-pathnames "test/citation-document-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((checker (and (find-package "CITATION-DOCUMENT-TESTS")
                              (find-symbol "CHECK" "CITATION-DOCUMENT-TESTS"))))
            (when checker
              (push (run-suite-fn "citation-document"
                      (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                    results))))))
    ;; ---- the literate code server (internal record of 2026-11-30, decision of 2026-11-30) ----
    ;;
    ;; test/literate-server-tests.lisp over a fixture tree: a form moved in
    ;; its file keeps its address and its page; the file and form views; the
    ;; linkbase valid XLink with an anchor's page its arcs; the published
    ;; view links no record, spec copy or absent file; the spec cache refuses
    ;; a download and a planted byte; a note is one ledger row on its page.
    ;; Loaded only where the label runs: the system brings Clack in, which no
    ;; other suite needs in its image.
    (when (and (or (null *shard-labels*) (member "literate-server" *shard-labels* :test #'string=))
               (load-suite :cl-xml-vocabularies/literate-server))
      (let ((tf (merge-pathnames "test/literate-server-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((checker (and (find-package "LITERATE-SERVER-TESTS")
                              (find-symbol "CHECK" "LITERATE-SERVER-TESTS"))))
            (when checker
              (push (run-suite-fn "literate-server"
                      ;; skips third only when a spec copy is absent (internal record of 2026-12-01)
                      (lambda () (multiple-value-bind (p f s) (funcall checker)
                                   (if s (values p f s) (values p f)))))
                    results))))))
    ;; ---- live-includes: change told through XInclude (internal record of 2026-12-04) ----
    ;;
    ;; Which includes an edit touches, by cells and by an oracle that
    ;; serialises every fragment again after every change set of a seeded
    ;; corpus; the event stream that names them, over a socket of its own.
    ;; Loaded only where the label runs, as literate-server is: Clack.
    (when (and (or (null *shard-labels*) (member "live-includes" *shard-labels* :test #'string=))
               (load-suite :cl-xml-vocabularies-contrib/web)
               (load-suite :clack-handler-hunchentoot))
      (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
        (when (probe-file (merge-pathnames "test/live-includes-tests.lisp" root))
          (push (run-suite-fn "live-includes"
                  (lambda ()
                    (load (merge-pathnames "test/live-includes-corpus.lisp" root))
                    (load (merge-pathnames "test/live-includes-tests.lisp" root))
                    ;; another editor's edits of a live document (internal record of 2026-12-04)
                    (load (merge-pathnames "test/live-includes-editors.lisp" root))
                    (funcall (find-symbol "RUN" "LIVE-INCLUDES-EDITORS"))))
                results))))
    ;; ---- the citation graph, built on demand from the documents ----
    ;;
    ;; Added 2026-10-02 (narrative citation-graph-on-edit-2026-10): the
    ;; documents read back into edges pair one to one with the line scan's,
    ;; every field equal but the definition, and no definition merely
    ;; renamed; SPARQL counts over the graph equal the edges' own (Turtle
    ;; emitter, reader and query engine between them); every named query
    ;; runs; the committed cohesion.ttl is untouched by the new properties.
    (when (load-suite :cl-xml-vocabularies/citation-graph)
      (let ((tf (merge-pathnames "test/citation-graph-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((checker (and (find-package "CITATION-GRAPH-TESTS")
                              (find-symbol "CHECK" "CITATION-GRAPH-TESTS"))))
            (when checker
              (push (run-suite-fn "citation-graph"
                      (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                    results))))))
    ;; ---- the post-edit citation report ----
    ;;
    ;; Added 2026-10-02 (narrative citation-graph-on-edit-2026-10): the
    ;; report ai-interact-mcp's post-edit protocol shows after an edit —
    ;; on a throwaway project root, never this tree. Silent for a file
    ;; that cites nothing or is not walked; a rule's rise named with the
    ;; Schematron's repair message; a repair named as one; a failure only
    ;; moved down the file not reported as new. Falsified: line numbers
    ;; not normalised (1 red), the before-text ignored (2 red).
    (when (load-suite :cl-xml-vocabularies/citation-hook)
      (let ((tf (merge-pathnames "test/citation-hook-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((checker (and (find-package "CITATION-HOOK-TESTS")
                              (find-symbol "CHECK" "CITATION-HOOK-TESTS"))))
            (when checker
              (push (run-suite-fn "citation-hook"
                      (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                    results))))))
    ;; ---- the commit-time citation backstop ----
    ;;
    ;; Added 2026-10-02 (narrative citation-graph-on-edit-2026-10):
    ;; tools/citation-commit-check.lisp, which tools/githooks/pre-commit
    ;; and pre-merge-commit run, in a throwaway git repository — nothing
    ;; cited staged (allowed), a citation moved out of its definition
    ;; (refused, the repair named), put back (allowed), moved between two
    ;; staged files (summed, allowed), a merge bringing in the other
    ;; side's gated failure (allowed) and the same file plainly (refused).
    ;; Falsified: MERGE_HEAD ignored (1 red), no baseline (2 red).
    (when (load-suite :cl-xml-vocabularies/citation-hook)
      (let ((hf (merge-pathnames "test/citation-hook-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies)))
            (tf (merge-pathnames "test/citation-commit-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (and (probe-file hf) (probe-file tf))
          (handler-case (progn (load hf) (load tf)) (error () nil))
          (let ((checker (and (find-package "CITATION-COMMIT-TESTS")
                              (find-symbol "CHECK" "CITATION-COMMIT-TESTS"))))
            (when checker
              (push (run-suite-fn "citation-commit"
                      (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                    results))))))
    ;; ---- literate source: every managed file valid in BOTH schemas ----
    ;;
    ;; Added 2026-10-01 (narrative schematron-relaxng-2026-09): the format's
    ;; grammar (tools/literate/literate.rnc) and rules (literate.sch),
    ;; checked with this engine's own RELAX NG and Schematron. Also a valid
    ;; base file (positive control) and one invalid fixture per rule
    ;; (test/literate/invalid/), each required to fail EXACTLY its
    ;; assertion — so every rule is shown able to fail, alone.
    (when (and (load-suite :cl-xml-vocabularies/relaxng) (load-suite :cl-xml-vocabularies/schematron))
      (let ((lc (merge-pathnames "test/literate/schema-check.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file lc)
          (handler-case (load lc) (error () nil))
          (let ((checker (and (find-package "LITERATE-SCHEMA") (find-symbol "CHECK" "LITERATE-SCHEMA"))))
            (when checker
              (push (run-suite-fn "literate-schema"
                      (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                    results))))))
    ;; ---- do citations point at sections that EXIST? ----
    ;;
    ;; section-anchors above asserts the derived table against the
    ;; documents — is the TABLE right. This asserts the CODE against the
    ;; table: does a §-citation name a section the document it resolves
    ;; to actually has. A table can be perfectly derived and still be
    ;; cited by numbers out of another specification entirely, which is
    ;; the state it found — 324 of 1,454 checkable citations, 22%.
    ;;
    ;; A RATCHET, so it is 142 checks and not 324 failures: one per
    ;; ledger entry asserting the pair has not grown, plus no-new-pairs,
    ;; ledger-non-empty and citations-found. The class may shrink freely
    ;; and may not grow, and draining a pair DELETES its ledger line, so
    ;; the count here goes down by one as the total goes up elsewhere.
    ;; 11 skips are spec keys with no derived section table, named every
    ;; run with the reason — and two of those name a repair rather than
    ;; an absence: XML 1.0 and XML Names are TRACKED documents missing
    ;; from the section-table generator's list.
    (let ((ct (merge-pathnames "tools/citation-target-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ct)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load ct) (error () nil))
        (let ((checker (and (find-package "CITATION-TARGETS")
                            (find-symbol "CHECK" "CITATION-TARGETS"))))
          (when checker
            (push (run-suite-fn "citation-targets"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- slugs: the names a locator uses to separate two citations ----
    ;;
    ;; Three checks, and deliberately not a fourth. A slug must be
    ;; well-formed and must not COLLIDE — two citations at one
    ;; (file, function, section) sharing a name would be fused into one
    ;; locator, which reads as a smaller corpus rather than an error.
    ;; The authorship queue (sites still addressed by an ordinal) is
    ;; REPORTED and never failed: making it a failure would turn a few
    ;; hundred groups into a wall that forces a mass migration or a
    ;; ceiling nobody reads. See tools/slug.lisp.
    (let ((sf (merge-pathnames "tools/slug.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sf)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load sf) (error () nil))
        (let ((checker (and (find-package "SLUG")
                            (find-symbol "CHECK" "SLUG"))))
          (when checker
            (push (run-suite-fn "slugs"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- does a `name` in a docstring name something that exists? ----
    ;;
    ;; The sibling of citation-targets, one level in: docrecord reads
    ;; every docstring in src/ as a typed record (backtick = definition
    ;; reference, UPPER = parameter iff in the lambda list, § = citation,
    ;; docs/x.md, [[x]], Measured <date>), and this asserts that every
    ;; backticked Lisp-shaped name resolves — in the image, in the source
    ;; definition set, or as a package — beyond a ledgered floor. Written
    ;; 2026-09-03; measured that day, 81% of backticked names resolved
    ;; before any grammar existed, which is why the sigil is the one the
    ;; tree already used. Needs the code DOM, hence the engine.
    (let ((dc (merge-pathnames "tools/docrecord-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file dc)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/docrecord")
          (error () nil))
        (handler-case (load dc) (error () nil))
        (let ((checker (and (find-package "DOCRECORD-CHECK")
                            (find-symbol "CHECK" "DOCRECORD-CHECK")))
              (maps (and (find-package "DOCRECORD-CHECK")
                         (find-symbol "CHECK-MAPS" "DOCRECORD-CHECK"))))
          (when checker
            (push (run-suite-fn "docstring-records"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results))
          ;; maps: each docs/maps/*.md owns its gap ceiling — the
          ;; ratchet lives in the document, next to what it governs
          (when (and maps (fboundp maps))
            (push (run-suite-fn "docstring-maps"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall maps :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- generated artefacts are actually generated ----
    ;;
    ;; docs/ontology/{specs,cohesion}.ttl + audit-report.md each say
    ;; GENERATED FILE, DO NOT HAND-EDIT and name the function to re-run.
    ;; Nothing ran it between a64fd95 (2026-07-03) and b32ee10: the
    ;; tracked files recorded 475 citation edges where the truth was
    ;; 1518, in three places that agreed with each other and none with
    ;; the source. 10 checks: one per generated artefact (6), one
    ;; asserting the set is non-empty (because a suite that checks
    ;; nothing reports `pass 0, fail 0` and shows as green), one
    ;; asserting the ENUMERATION is closed, and two ENTAILMENTS over
    ;; anchors.ttl — its edge and node counts recomputed from the tracked
    ;; spec document by XPath and compared against the tracked triples
    ;; read by the RDF parser. The entailments are what replaced the
    ;; retired XML artefact's `closure="ok"` root attribute: a file
    ;; asserting about itself is worth what its generator is worth, and
    ;; that one once said `ok` over two EMPTY key sets.
    ;;
    ;; 7 -> 10 on 2026-08-30. The suite began scoped to docs/ontology/
    ;; and could not see one directory up, where `docs/spec-coverage.md`
    ;; — same generator package, same self-declared DO-NOT-HAND-EDIT
    ;; header — drifted 3,643 lines over the same two months and was
    ;; checked by nothing. The enumeration is now the thing under test
    ;; too: a scan for files that DECLARE themselves generated, asserted
    ;; against the list. It found `docs/as-attribute-domain.xml` on its
    ;; first run — an artefact whose regenerate-and-compare script
    ;; existed, said in its own comment that it was there "so the
    ;; artefact and the spec cannot drift apart silently", and was
    ;; invoked from nowhere.
    ;;
    ;; 10 -> 12, AND SKIP 0 -> 4, on 2026-08-31, when the scan widened
    ;; from docs/ to src/. The two new checks are the derived tables in
    ;; src/spec-cohesion/, whose shell generators used to ASSEMBLE the
    ;; artefact from `echo` lines; header, enumeration and footer moved
    ;; into tools/derived-tables.lisp so the generator and this check
    ;; read ONE definition rather than the check restating what it
    ;; guards. The FOUR SKIPS are the honest part: src/xquery/grammar-31
    ;; .lisp and three collation tables are generated from GITIGNORED
    ;; inputs, so they cannot get a regenerate-and-compare that runs on a
    ;; fresh clone. They are named every run with the reason, and counted
    ;; as skips — never dropped (a closure assertion claiming coverage it
    ;; lacks is the exact defect this arc corrected) and never failed (a
    ;; red gate about a fact no edit can change).
    (let ((of (merge-pathnames "tools/ontology-freshness-check.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file of)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load of) (error () nil))
        (let ((checker (and (find-package "ONTOLOGY-FRESHNESS")
                            (find-symbol "CHECK" "ONTOLOGY-FRESHNESS"))))
          (when checker
            (push (run-suite-fn "ontology-freshness"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- spec-links: the public link and the durable key agree ----
    ;;
    ;; internal record of 2026-12-02 (decision of 2026-12-02): data/spec-links.sexp holds, per verified
    ;; quote, a durable key (copy digest, XPath, quote hash) and a public
    ;; link (canonical URL, #id, text directive); every row is re-judged
    ;; against the tracked copy and the citations. A row whose copy this
    ;; tree lacks skips by copy name (internal record of 2026-12-01).
    (let ((sl (merge-pathnames "test/spec-links-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sl)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load sl) (error () nil))
        (let ((checker (and (find-package "SPEC-LINKS-TESTS")
                            (find-symbol "CHECK" "SPEC-LINKS-TESTS"))))
          (when checker
            (push (run-suite-fn "spec-links"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- spec-geometry: the spec geometry's read part and hand rows ----
    ;;
    ;; internal record of 2026-12-07 (decision of 2026-12-07): tools/spec-geometry.lisp derives the
    ;; specifications' terms, error codes and uses from the eleven tracked
    ;; copies on demand (B1, internal record of 2026-12-07 S1's figures its cells, pinned to the
    ;; copies' digests: a moved copy is a report, not red), and
    ;; data/spec-geometry.sexp holds the 18 layerings (B2), each anchor's
    ;; quote held to its copy by spec-links' durable key and named when it
    ;; moves. A copy this tree lacks skips by name (internal record of 2026-12-01).
    (let ((sg (merge-pathnames "test/spec-geometry-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sg)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load sg) (error () nil))
        (let ((checker (and (find-package "SPEC-GEOMETRY-TESTS")
                            (find-symbol "CHECK" "SPEC-GEOMETRY-TESTS"))))
          (when checker
            (push (run-suite-fn "spec-geometry"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- spec-test-edges: the spec section -> test case edge ----
    ;;
    ;; internal record of 2026-12-05 (decision of 2026-12-05): tools/spec-test-edges.lisp links a section
    ;; to the test cases that test it, from three sources kept apart — the
    ;; error codes a case expects (data/spec-test-edges/error-codes.sexp,
    ;; re-derived here), the public conformance catalogue's anchors, and a
    ;; hand table of test sets (data/spec-test-edges/test-sets.sexp). Red
    ;; when a section is renamed under an edge or a code moves; a suite whose
    ;; corpus this tree lacks skips by name.
    (let ((ste (merge-pathnames "test/spec-test-edges-tests.lisp"
                                (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ste)
        (handler-case (load ste) (error () nil))
        (let ((checker (and (find-package "SPEC-TEST-EDGES-TESTS")
                            (find-symbol "CHECK" "SPEC-TEST-EDGES-TESTS"))))
          (when checker
            (push (run-suite-fn "spec-test-edges"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- sbcl-architecture: the SBCL guide's pages against its anchors ----
    ;;
    ;; internal record of 2026-12-06 (decision of 2026-12-06): docs/sbcl-architecture/ explains SBCL 2.6.9's
    ;; internals, every claim anchored to a quoted line range of SBCL's source
    ;; (data/sbcl-architecture-anchors.sexp, tools/sbcl-anchors.lisp). The gate
    ;; holds no SBCL source: the quotes are checked against a tree by hand
    ;; (SBCL-ANCHORS:CHECK-TREE), and here the pages and the table are held
    ;; to each other, and part 6 to data/sbcl-dependence.sexp's internal names.
    (let ((sa (merge-pathnames "test/sbcl-architecture-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sa)
        (handler-case (load sa) (error () nil))
        (let ((checker (and (find-package "SBCL-ARCHITECTURE-TESTS")
                            (find-symbol "CHECK" "SBCL-ARCHITECTURE-TESTS"))))
          (when checker
            (push (run-suite-fn "sbcl-architecture"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- decisions-register: the register, its reasons, its pages ----
    ;;
    ;; internal record of 2026-12-06 (decisions of 2026-12-06, 2026-12-06, 2026-12-06): docs/decisions/register.xml,
    ;; one row per question put to David, private; the label holds it to its
    ;; grammar, every decision a Reason trailer names to a row, every quote
    ;; of a spec-reading entry to its copy (as spec-links' rows), and the
    ;; public page docs/where-the-specifications-leave-a-choice.md and the
    ;; private page to their renders. A tree without the register skips.
    (let ((dr (merge-pathnames "test/decisions-register-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file dr)
        (handler-case (load dr) (error () nil))
        (let ((checker (and (find-package "DECISIONS-REGISTER-TESTS")
                            (find-symbol "CHECK" "DECISIONS-REGISTER-TESTS"))))
          (when checker
            (push (run-suite-fn "decisions-register"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- register-render: the register's public render ----
    ;;
    ;; internal record of 2026-12-08 (decision of 2026-12-08): the render's cells (internal record of 2026-12-08; decisions
    ;; 1916, 1921, 1922, 2069), a label of their own beside the register's:
    ;; private rows withheld and the hard check, the pages, reversal pairs,
    ;; stepping-off points, roles, made: markers and doors, each over a
    ;; planted register. Writes only to scratch directories.
    (let ((rr (merge-pathnames "test/register-render-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file rr)
        (handler-case (load rr) (error () nil))
        (let ((checker (and (find-package "REGISTER-RENDER-TESTS")
                            (find-symbol "CHECK" "REGISTER-RENDER-TESTS"))))
          (when checker
            (push (run-suite-fn "register-render"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall checker :verbose nil)
                        (values p f))))
                  results)))))
    ;; ---- port-citations: a port's citations, by the same judge ----
    ;;
    ;; internal record of 2026-12-03 (decision of 2026-12-02): tools/port-citations.lisp reads a Rust or
    ;; Swift port's sources as text and judges what they cite with
    ;; citation-targets' judge; each port runs it from its own
    ;; tools/citations.sh, and here it is held on a planted port.
    (let ((pc (merge-pathnames "test/port-citations-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file pc)
        (handler-case (load pc) (error () nil))
        (let ((checker (and (find-package "PORT-CITATIONS-TESTS")
                            (find-symbol "CHECK" "PORT-CITATIONS-TESTS"))))
          (when checker
            (push (run-suite-fn "port-citations"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall checker :verbose nil)
                        (values p f s))))
                  results)))))
    ;; ---- XSLT 3.0 conformance (the sets that hold green) ----
    ;;
    ;; The W3C suite is 15813 cases and mostly NOT green; this runs
    ;; the subset with zero failures, as a ratchet. It grows by fixing
    ;; failures, never by lowering the bar.
    (let ((driver (merge-pathnames "test/xslt30-driver.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file driver)
        (handler-case (load driver) (error () nil))
        (let ((runner (and (find-package "CL-XML-VOCABULARIES/TEST")
                           (find-symbol "RUN-XSLT30-GATE" "CL-XML-VOCABULARIES/TEST"))))
          (when (and runner (fboundp runner))
            ;; …with its skip, the cases its stream itemises (decision
            ;; 1009, internal record of 2026-11-28: 7 at its base, uncounted until then)
            (push (run-suite-fn "xslt30-conformance"
                    (lambda ()
                      (%harvesting "xslt30"
                                   (lambda ()
                                     (multiple-value-bind (p f s) (funcall runner)
                                       (values p f s))))))
                  results))
        ;; The red sets the green list cannot see, under a per-set
        ;; failure CEILING — see *XSLT30-CEILING-SETS* for the
        ;; regression that made the case.
        (let ((ceilings (and (find-package "CL-XML-VOCABULARIES/TEST")
                             (find-symbol "RUN-XSLT30-CEILINGS" "CL-XML-VOCABULARIES/TEST"))))
          (when (and ceilings (fboundp ceilings))
            (push (run-suite-fn "xslt30-ceilings"
                    (lambda ()
                      (%harvesting "xslt30"
                                   (lambda ()
                                     (multiple-value-bind (p f) (funcall ceilings)
                                       (values p f))))))
                  results)))
        ;; Bytes consed per set, against a booked ceiling — read from
        ;; the recordings the two runners above just made, so no
        ;; second corpus pass (test/consing-ceilings.lisp, 2026-09-17;
        ;; backlog_gate_heap_footprint's missing guard).
        (let ((cc (merge-pathnames "test/consing-ceilings.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (probe-file cc)
            (handler-case (load cc) (error () nil))
            (let ((consing (find-symbol "RUN-XSLT30-CONSING-CEILINGS" "CL-XML-VOCABULARIES/TEST")))
              (when (and consing (fboundp consing))
                (push (run-suite-fn "xslt30-consing-ceilings"
                        (lambda () (funcall consing)))
                      results)))))
        ;; Cases SKIPPED per set, against a booked ceiling — the same
        ;; recordings, no second pass (test/skip-ceilings.lisp,
        ;; 2026-10-09: eight passes became skips under a fail-0 gate).
        (let ((sc (merge-pathnames "test/skip-ceilings.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          ;; Loaded INSIDE the suite (internal record of 2026-11-09, review G3): a file that
          ;; does not load, or a runner it no longer defines, is a red
          ;; suite. Until 2026-11-09 the load's error was swallowed and the
          ;; suite simply did not appear, and the roster did not list it.
          (when (probe-file sc)
            (push (run-suite-fn "xslt30-skip-ceilings"
                    (lambda ()
                      (load sc)
                      (funcall (find-symbol "RUN-XSLT30-SKIP-CEILINGS" "CL-XML-VOCABULARIES/TEST"))))
                  results)))
        ;; The case register, for the two XSLT 3.0 suites above: each
        ;; record that is not a plain pass against its registered outcome,
        ;; code, wrong-value digest and reason (test/case-register.lisp;
        ;; internal record of 2026-11-29, decision of 2026-11-29). Here, in the xslt30 block, because a
        ;; sharded gate runs that block in an image of its own; every other
        ;; suite's records are `case-register''s, after cause-classes
        (push (run-suite-fn "case-register-xslt30"
                (lambda () (%case-register-verdict :xslt30 t)))
              results)
        ;; The IR shape column against every stylesheet the two XSLT30
        ;; runners just compiled (test/ir-shape-suite.lisp, 2026-09-17,
        ;; step 0 of the Rust arc): read from the driver's recording,
        ;; no second pass. FAIL = heads with a violation; SKIP = heads
        ;; the corpus never produced, printed by name.
        (let ((is (merge-pathnames "test/ir-shape-suite.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (probe-file is)
            (handler-case (load is) (error () nil))
            (let ((shape (find-symbol "RUN-XSLT30-IR-SHAPE-CONFORMANCE" "CL-XML-VOCABULARIES/TEST")))
              (when (and shape (fboundp shape))
                (push (run-suite-fn "xslt30-ir-shape-conformance"
                        (lambda () (funcall shape)))
                      results)))))
        ;; …and its XSLT 1.0 band (internal record of 2026-11-29, David's decision of 2026-11-29): the
        ;; spec=XSLT10 cases the gate skips, run at 3.0 under XSLT 3.0
        ;; §3.9's backwards-compatible processing and booked as the
        ;; version bands are (test/gate-40.lisp). LAST in the block: the
        ;; consing and IR-shape suites above read the two runners'
        ;; recordings, which this one's must not join. Not harvested.
        (push (run-suite-fn "xslt30-10-band"
                (lambda ()
                  (load (merge-pathnames "test/gate-40.lisp"
                                         (asdf:system-source-directory :cl-xml-vocabularies)))
                  (%booked (find-symbol "RUN-XSLT30-10-BAND" "CL-XML-VOCABULARIES/TEST"))))
              results))))
    ;; ---- the W3C XSLT 3.0 suite on Clozure CL (decision of 2026-12-12) ----
    ;; test/ccl-xslt30.lisp: ccl-qt3's machinery with test/ccl-xslt30-sets.lisp's
    ;; sets. ccl-xslt30 compares the gate's green XSLT list in a cold CCL child
    ;; with this image's run of it; ccl-xslt30-full the rest of the catalog, its
    ;; SBCL side a cold SBCL child of its own heap (the whole suite needs more
    ;; than the gate's), only when $CCL_XSLT30_FULL is set (about 32 minutes of
    ;; CCL), else skipped by name. ccl-smoke's absence rule.
    ;; After the XSLT 3.0 block, so this image's run of the sets cannot reach
    ;; that block's consing, skip and IR-shape recordings.
    (let ((cf (merge-pathnames "test/ccl-xslt30.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (push (run-suite-fn "ccl-xslt30"
                (lambda ()
                  (load cf)
                  (funcall (find-symbol "RUN" "CCL-XSLT30-TESTS"))))
              results)
        (push (run-suite-fn "ccl-xslt30-full"
                (lambda ()
                  (load cf)
                  (funcall (find-symbol "RUN-FULL" "CCL-XSLT30-TESTS"))))
              results)))
    ;; ---- XSLT 4.0 (:INCLUDE-QT3; DQ6 2026-10-15, folded in 2026-10-16) ----
    ;; The xslt40-test corpus under each stylesheet's own version, every
    ;; set judged against its measured booking (test/gate-40.lisp,
    ;; test/xslt40-gate.sexp). After the whole XSLT 3.0 block, so its
    ;; compiles cannot reach that block's recordings, and in this order
    ;; because this order was measured (2026-10-15: 0 red after the XSLT
    ;; 3.0 gate and ceilings; 2026-10-16, the whole gate in one image at
    ;; 3,072 MB: GREEN, 166 s, peak 2,373 MB). It was the :INCLUDE-40
    ;; opt-in at 6 GB until then; it rides with QT3 because it is a
    ;; conformance sweep of the same cost class (afl-fd FD1, David: "fold
    ;; it in").
    (when include-qt3
      (push (run-suite-fn "xslt40-gate"
              (lambda ()
                (load (merge-pathnames "test/gate-40.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
                (%booked (lambda ()
                           (%harvesting "xslt40" (find-symbol "RUN-XSLT40-GATE" "CL-XML-VOCABULARIES/TEST"))))))
            results)
      ;; …and its version bands (internal record of 2026-11-28, David's decision of 2026-11-27), each
      ;; booked as the gate books its sets (test/gate-40.lisp): its 3.0-only
      ;; cases at XSLT 3.0, and regex-syntax-xslt20 under the XPath 2.0
      ;; regex dialect its own declaration names. Not harvested: the
      ;; static-argument differential reads the 4.0 gate's own cases
      (push (run-suite-fn "xslt40-30-band"
              (lambda ()
                (load (merge-pathnames "test/gate-40.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
                (%booked (find-symbol "RUN-XSLT40-30-BAND" "CL-XML-VOCABULARIES/TEST"))))
            results)
      (push (run-suite-fn "xslt40-regex20-band"
              (lambda ()
                (load (merge-pathnames "test/gate-40.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
                (%booked (find-symbol "RUN-XSLT40-REGEX20-BAND" "CL-XML-VOCABULARIES/TEST"))))
            results)
      ;; …and the public conformance catalogue (internal record of 2026-12-06, decisions
      ;; 1383-1385): the census plans' text-derived cells as W3C-format
      ;; cases (data/conformance-catalogue/), through the XSLT 3.0 driver and
      ;; the QT driver at 3.1 and 4.0, every failure booked with its reason
      ;; (test/conformance-catalogue.sexp). Not harvested; it writes no case
      ;; records (its own *CASE-OBSERVER* NIL)
      (push (run-suite-fn "conformance-catalogue"
              (lambda ()
                (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
                  (load (merge-pathnames "test/gate-40.lisp" root))
                  (load (merge-pathnames "test/conformance-catalogue-tests.lisp" root)))
                (%booked (find-symbol "RUN-CONFORMANCE-CATALOGUE" "CL-XML-VOCABULARIES/TEST"))))
            results)
      ;; …and the export of its QT half the ports read (internal record of 2026-12-06, decisions
      ;; 1383 and 1464): tools/emit-qt3-cases.lisp's EXPORT-CATALOGUE-CASES,
      ;; every case with the catalogue's own answer, held to its pin
      ;; (test/conformance-catalogue-export.sexp), which the Swift port's copy
      ;; is pinned to
      (push (run-suite-fn "conformance-catalogue-export"
              (lambda ()
                (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
                  (load (merge-pathnames "test/gate-40.lisp" root))
                  (load (merge-pathnames "test/conformance-catalogue-tests.lisp" root)))
                (funcall (find-symbol "RUN-CONFORMANCE-CATALOGUE-EXPORT" "CL-XML-VOCABULARIES/TEST"))))
            results))
    ;; ---- Accumulator parity: one fold tap, two drivers (afl-sw SW2) ----
    ;; David's parity check on both machineries (docs/backlog/streamed-
    ;; validation.xhtml, Layer T): every case of the `accumulator' sets run
    ;; streamed and on a tree, the same value at every node, with a CONTROL
    ;; cell that plants one difference and must see it. After both XSLT
    ;; blocks, whose recordings its compiles must not reach. The XSLT 4.0
    ;; set rides with :INCLUDE-QT3, as the 4.0 gate does.
    (let ((ap (merge-pathnames "tools/accumulator-parity.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ap)
        (handler-case (load ap) (error () nil))
        (let ((checker (and (find-package "ACCUMULATOR-PARITY")
                            (find-symbol "CHECK" "ACCUMULATOR-PARITY"))))
          (when checker
            (push (run-suite-fn "accumulator-parity"
                    (lambda ()
                      (funcall checker :sets (if include-qt3
                                                 '(("accumulator" . "3.0") ("accumulator" . "4.0"))
                                                 '(("accumulator" . "3.0"))))))
                  results)))))
    ;; ---- The validated-streaming differential (intel-fs FV) ----
    ;; What a stylesheet observes of validated input, streamed against the
    ;; tree route: the census's validating cases, generated stylesheets over
    ;; every schema/source pair of the XSLT 3.0 catalogue and their invalid
    ;; mutants, xmlconf's valid documents; a broken stream frame must show
    ;; (tools/validated-stream-differential.lisp). 18 s measured.
    (let ((vsd (merge-pathnames "tools/validated-stream-differential.lisp"
                                (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file vsd)
        (push (run-suite-fn "validated-stream-differential"
                (lambda ()
                  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
                    (dolist (f '("tools/corpus-cache.lisp" "tools/xmlconf.lisp" "test/streaming-census.lisp"))
                      (load (merge-pathnames f root))))
                  (load vsd)
                  (funcall (find-symbol "CHECK" "VALIDATED-STREAM-DIFFERENTIAL"))))
              results)))
    ;; ---- The schema-compiled pass against the frames (internal record of 2026-12-01) ----
    ;; The default validation of a scaffold document (src/xsd/schema-compiled.lisp)
    ;; held to the frames alone over every schema-bearing corpus pair on the host:
    ;; verdict, annotation column, white-space marks and typed value, with a
    ;; control that must see a broken pass and floors on the pairs judged and
    ;; answered (tools/schema-compiled-differential.lisp; internal record of 2026-11-30's differential,
    ;; decision of 2026-11-30).
    (let ((scd (merge-pathnames "tools/schema-compiled-differential.lisp"
                                (asdf:system-source-directory :cl-xml-vocabularies))))
      ;; in a CHILD (internal record of 2026-12-07, decision of 2026-12-07): in this image it retained
      ;; +209 to +332 MB (the x86-64 Linux machine), the last of it to the gate's end
      (when (probe-file scd)
        (push (run-suite-fn "schema-compiled-differential"
                (lambda ()
                  (run-suite-in-child-retrying "schema-compiled-differential"
                                               "tools/schema-compiled-differential.lisp"
                                               "SCHEMA-COMPILED-DIFFERENTIAL"
                                               '("cl-xml-vocabularies/impl" "cl-xml-vocabularies/corpora")
                                               :entry "CHECK")))
              results)))
    ;; ---- The streamed validators' corpus differentials (internal record of 2026-10-29 S4) ----
    ;; Steps D, X and K's own oracles over their corpora: the DTD tap against
    ;; DTD-VALIDATE over xmlconf (and the held copy in every failure mode, at
    ;; *safety* 3 too), the XSD frames and stream against the reference walk,
    ;; identity constraints over events against the tree code — each with its
    ;; control and a floor (test/validation-differentials.lisp). Until
    ;; 2026-10-29 none ran here, and a broken XSD stream (221 disagreements)
    ;; passed every pin and FV. Four fresh children: 53 s on the x86-64 Intel Mac MBP.
    (when (probe-file (merge-pathnames "test/validation-differentials.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "validation-differentials" #'validation-differentials-suite) results))
    ;; ---- Bounded memory: what a streamed construct holds (intel-bi G1) ----
    ;; Live data, the INPUT'S OCTETS COUNTED (a stream reads its input
    ;; through a bounded window since G1), for the constructs that stream,
    ;; over generated documents of 50 and 100 MB: under a ceiling and flat
    ;; between the sizes, with a tree-route control that must grow
    ;; (tools/streaming-memory.lisp GATE; XSLT 3.0 §19.10). 339 s in the
    ;; day8 gate image at 322ed696, 133 s in a child (2026-10-22).
    ;; In a FRESH CHILD SBCL (the x86-64 Linux machine day9 item 00): the gate's image no longer
    ;; streams 100 MB documents itself, its heap is not in the baseline, and
    ;; a runtime death in the run (m10i: `misuse of mprotect()', about one
    ;; run in nine) is the child's — retried once, reported, never the
    ;; gate's (RUN-SUITE-IN-CHILD-RETRYING).
    (when (probe-file (merge-pathnames "tools/streaming-memory.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies)))
      (push (run-suite-fn "streaming-memory" #'streaming-memory-suite) results))
    ;; ---- The streaming census: degrade ceilings by reason (intel-fs F0) ----
    ;; Every case the XSLT 3.0 catalogue declares a streaming case, run with
    ;; the stream counters reset per case and judged against test/streaming-
    ;; census.sexp: each reason's case and event counts may fall, never rise;
    ;; a new reason is red; a booked pass that fails is red (docs/backlog/
    ;; full-streaming.xhtml). A corpus sweep (4.5 min measured), so it rides
    ;; with :INCLUDE-QT3, after the XSLT blocks whose recordings it must not
    ;; reach.
    (when include-qt3
      (let ((sc (merge-pathnames "test/streaming-census.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file sc)
          (push (run-suite-fn "streaming-census"
                  (lambda ()
                    (load sc)
                    (funcall (find-symbol "RUN-STREAMING-CENSUS-GATE" "CL-XML-VOCABULARIES/TEST"))))
                results))))
    ;; ---- Full streaming's DONE, as a report (afl-mp M3, 2026-10-24) ----
    ;; The four conditions (David, 2026-10-21) computed by STREAMING-DONE-
    ;; CHECK (test/streaming-census.lisp) from the booked census, the memory
    ;; gate's tables and this run's streaming-memory and validated-stream-
    ;; differential results, printed with their counts. A REPORT, never a
    ;; red: the integration where it reads `MET' is the one that flips
    ;; supports-streaming. After those two suites, so their results are in.
    (let ((sc (merge-pathnames "test/streaming-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sc)
        (push (run-suite-fn "streaming-done"
                (let ((so-far results))
                  (lambda ()
                    (load sc)
                    (funcall (find-symbol "RUN-STREAMING-DONE-REPORT" "CL-XML-VOCABULARIES/TEST")
                             :results so-far))))
              results)))
    ;; ---- Discipline guards: Swift's type system, as CL tests ----
    ;; Six CL defects were found by the Swift port, every one at a
    ;; place this engine PERMITS an unanswered question and that type
    ;; system does not. The detector belonged here, not in a port that
    ;; happens to exist and happens to be under active development.
    (let ((guards (merge-pathnames "test/discipline-guards.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file guards)
        ;; engine-gaps first: the guards use its harness helpers.
        (handler-case
            (load (merge-pathnames "test/engine-gaps.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies)))
          (error () nil))
        ;; Guard 20 (reject machine) degrades to a 1-check stub when
        ;; /xpath-stream is absent — correct behaviour for ad-hoc
        ;; contexts, VACUOUS in the gate, which is exactly the context
        ;; the guard exists for. Found 2026-08-20 by a 3-check count
        ;; discrepancy between a standalone guard run (223) and the
        ;; gate's (220); load the system here so the gate runs the
        ;; real checks, and let a load failure surface as a guard
        ;; count regression rather than be swallowed.
        (handler-case (load-without-reload:load-without-reload :cl-xml-vocabularies/xpath-stream)
          (error () nil))
        (handler-case (load guards) (error () nil))
        (let ((runner (and (find-package "CL-XML-VOCABULARIES/TEST")
                           (find-symbol "RUN-DISCIPLINE-GUARDS"
                                        "CL-XML-VOCABULARIES/TEST"))))
          (when (and runner (fboundp runner))
            (push (run-suite-fn "discipline-guards"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))))
    ;; ---- XQuery context table: the model-vs-engine agreement check ----
    ;; src/xquery/context-table.lisp declares the XQuery 3.1 §2.1.1 /
    ;; §2.1.2 evaluation-context components and names, per component,
    ;; the code that CARRIES it and the file:line that READS it. That
    ;; is a MODEL of the engine, and the standing hazard of every model
    ;; in this codebase is drifting from what it claims to describe.
    ;;
    ;; THREE SIBLING SUITES, deliberately un-nested (Fable review of
    ;; c941e43): they were chained inside each other's (when
    ;; (probe-file …)) guards, so a missing context-table-guard.lisp
    ;; silently dropped all three from the totals and a missing
    ;; accessors test dropped the matrix — three suites over three
    ;; DIFFERENT artifacts, vanishing on the wrong file's absence.
    ;; Each now guards only on its own file. /xquery is loaded once
    ;; here for all three.
    (handler-case (load-without-reload:load-without-reload :cl-xml-vocabularies/xquery)
      (error () nil))
    (let ((ctg (merge-pathnames "test/context-table-guard.lisp"
                                (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ctg)
        (handler-case (load ctg) (error () nil))
        (let ((runner (and (find-package "CL-XML-VOCABULARIES/TEST")
                           (find-symbol "RUN-CONTEXT-TABLE-GUARDS"
                                        "CL-XML-VOCABULARIES/TEST"))))
          (when (and runner (fboundp runner))
            (push (run-suite-fn "xquery-context-table"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))))
    ;; ---- XQuery context ACCESSORS: cells + corpus differentials ----
    ;; Pure functions over the XQueryX tree, checked against the
    ;; corpus: every varRef and every prefixed name in 29,046 files.
    (let ((cat (merge-pathnames "test/context-accessors-test.lisp"
                                (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cat)
        (handler-case (load cat) (error () nil))
        (let ((arunner (and (find-package "CL-XML-VOCABULARIES/TEST")
                            (find-symbol "RUN-CONTEXT-ACCESSOR-TESTS"
                                         "CL-XML-VOCABULARIES/TEST"))))
          (when (and arunner (fboundp arunner))
            (push (run-suite-fn "xquery-context-accessors"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall arunner)
                        (values p f))))
                  results)))))
    ;; ---- Scope ORACLE: a second implementation, and its pin ----
    ;; test/scope.xsl computes the same in-scope-variables judgment as
    ;; src/xquery/context-accessors.lisp, as an xsl:accumulator walk.
    ;; The differential asserts AGREEMENT per reference over the whole
    ;; corpus; the motionlessness pin asserts the rules stay
    ;; streamable per XSLT 3.0 §18.2. The oracle earned its place by
    ;; catching a scope leak (a35c528) that had survived every
    ;; single-implementation instrument in this arc.
    (let ((so (merge-pathnames "test/scope-oracle.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file so)
        (handler-case (load so) (error () nil))
        (let ((sorunner (and (find-package "CL-XML-VOCABULARIES/TEST")
                             (find-symbol "RUN-SCOPE-ORACLE"
                                          "CL-XML-VOCABULARIES/TEST"))))
          (when (and sorunner (fboundp sorunner))
            (push (run-suite-fn "xquery-scope-oracle"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall sorunner)
                        (values p f))))
                  results)))))
    ;; ---- Collation comparator vs PostgreSQL/ICU (oracle) ----
    ;; F&O 3.1 §5.3.3 makes UTS #35 normative for the UCA family, and
    ;; ICU implements it; PostgreSQL exposes ICU. The suite SKIPS its
    ;; whole cell count when no psql reaches an ICU-built server — an
    ;; unarbitrated cell is not a pass. Version-pinned in the output.
    (let ((po (merge-pathnames "tools/pg-collation-oracle.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file po)
        (handler-case (load po) (error () nil))
        (let ((porunner (and (find-package "PG-COLLATION-ORACLE")
                             (find-symbol "RUN-PG-COLLATION-ORACLE" "PG-COLLATION-ORACLE"))))
          (when (and porunner (fboundp porunner))
            (push (run-suite-fn "pg-collation-oracle"
                    (lambda ()
                      (multiple-value-bind (p f s) (funcall porunner)
                        (values p f s))))
                  results)))))
    ;; ---- XQuery context MATRIX: the permissive direction ----
    ;; The accessor differentials detect UNDER-resolution only, so a
    ;; permissive leak RAISES their rates. This suite is the other
    ;; direction: must-refuse cells asserting BOTH implementations
    ;; refuse, and an engine-vs-accessor agreement check over two
    ;; populations -- selector-chosen bound-nowhere files, plus a
    ;; pinned 39-file manifest of scope-boundary refusals the selector
    ;; structurally cannot see.
    (let ((cm (merge-pathnames "test/context-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cm)
        (handler-case (load cm) (error () nil))
        (let ((mrunner (and (find-package "CL-XML-VOCABULARIES/TEST")
                            (find-symbol "RUN-CONTEXT-MATRIX"
                                         "CL-XML-VOCABULARIES/TEST"))))
          (when (and mrunner (fboundp mrunner))
            (push (run-suite-fn "xquery-context-matrix"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall mrunner)
                        (values p f))))
                  results)))))
    ;; ---- Performance ratchet: a CEILING on the per-call paths ----
    ;;
    ;; Correctness has had a ratchet since the beginning. This is the
    ;; same instrument for COST, and it exists because three changes
    ;; on a per-item path shipped green and slower during the
    ;; names-as-symbols conversion — the gate cannot see a slowdown,
    ;; because conformance counts do not move when the engine merely
    ;; gets slower. See tools/perf-ratchet.lisp for the three.
    (let ((pr (merge-pathnames "tools/perf-ratchet.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file pr)
        (handler-case (load pr) (error () nil))
        (let ((runner (and (find-package "PERF-RATCHET")
                           (find-symbol "RUN" "PERF-RATCHET"))))
          (when (and runner (fboundp runner))
            (push (run-suite-fn "perf-ratchet"
                    (lambda ()
                      ;; RUN reports `(values PASS FAIL REASON RAW-PASS
                      ;; RAW-FAIL)' as of 4b1c711, where REASON is
                      ;; :MEASURED or why it declined. That commit left
                      ;; both callers taking two values on purpose — it
                      ;; was changing the ratchet, not its readers — so
                      ;; the REASON existed and reached nobody.
                      ;;
                      ;; This is the reader. A refusal zeroes PASS/FAIL,
                      ;; so truncating to two turns every declined run
                      ;; into `perf-ratchet pass 0, fail 0': a GREEN line
                      ;; for a suite that vouched for nothing, in the one
                      ;; place the project's own discipline says to diff.
                      ;; Measured 2026-09-01 on the primary — 97% foreign
                      ;; sbcl CPU, nine cases declined, per-suite line
                      ;; indistinguishable from a clean run. The refusal
                      ;; was in the log body, thousands of lines up.
                      ;;
                      ;; So: a declined run reports the cases it would
                      ;; have judged as SKIPS, and the raw pair is where
                      ;; that count comes from — RAW-PASS + RAW-FAIL is
                      ;; what it counted underneath the override. A skip
                      ;; column reading 9 where it normally reads 0 is
                      ;; the refusal arriving where refusals are looked
                      ;; for.
                      ;;
                      ;; MAX 1 (see %PERF-RATCHET-SUITE): :EVALUATOR-ABSENT
                      ;; declines before any case is counted — found by
                      ;; probing all five REASON values rather than the two
                      ;; that were interesting. The reading, and WHERE it is
                      ;; taken (*PERF-RATCHET-IN-CHILD*, off), moved to that
                      ;; owner 2026-10-17 (afl-pg PG3).
                      (%perf-ratchet-suite runner)))
                  results)))))
    ;; ---- Streamability classifier vs the W3C posture/sweep sets ----
    ;; The module was 455 shipped lines with no tests and no gate
    ;; entry; the material to test it was on disk and unread, because
    ;; the W3C catalog ships those sets COMMENTED OUT and the XSLT30
    ;; driver skips streaming anyway. Failure here means UNSOUNDNESS
    ;; (accepting an expression the spec analyses as roaming /
    ;; free-ranging), never narrowness.
    (let ((driver (merge-pathnames "test/streamability-driver.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file driver)
        ;; The driver reads xpath-stream symbols at READ time, so the
        ;; system has to be present before the load — a plain (load)
        ;; fails with "package does not exist", which reads like a
        ;; missing file rather than a missing system.
        (handler-case (load-without-reload:load-without-reload :cl-xml-vocabularies/xpath-stream)
          (error () nil))
        (handler-case (load driver) (error () nil))
        (let ((runner (and (find-package "CL-XML-VOCABULARIES/TEST")
                           (find-symbol "RUN-STREAMABILITY-CONFORMANCE"
                                        "CL-XML-VOCABULARIES/TEST"))))
          (when (and runner (fboundp runner))
            ;; ---- posture × sweep, EXACTLY: stream-type-of (§19) ----
            ;;
            ;; Added 2026-09-07 (narrative streamability-typing-2026-09).
            ;; The suite below scores the path-fragment classifier on the
            ;; guaranteed/not bridge; this one scores STREAM-TYPE-OF — the
            ;; typing kernel's third instantiation — on the posture AND
            ;; sweep every one of the 66,643 rows asserts, plus the REC's
            ;; own worked examples as a kill floor. Disagreements ratchet
            ;; down from a declared number.
            (let ((st (merge-pathnames "test/stream-type-driver.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies))))
              (when (probe-file st)
                (handler-case (load st) (error () nil))
                (let ((r (find-symbol "RUN-STREAM-TYPE-CONFORMANCE" "CL-XML-VOCABULARIES/TEST")))
                  (when (and r (fboundp r))
                    (push (run-suite-fn "stream-type-conformance"
                            (lambda ()
                              (multiple-value-bind (p f) (funcall r)
                                (values p f))))
                          results)))))
            (push (run-suite-fn "streamability-conformance"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))))
    ;; ---- kind-test NAME resolution, BOTH doors (2.5.5.3) ----
    ;; test/matches-matrix.lisp was in NEITHER this gate nor the .asd
    ;; until 2026-08-27 -- an orphan suite. That mattered: the
    ;; instance-of half of the kind-test prefix fix (9ef92f2, merged
    ;; 762dc12) put its 11 cells THERE, so the evidence for that fix
    ;; was never executed by the gate at all. Registered now, with the
    ;; PATH door's cells alongside, so one judgment's two doors are
    ;; checked by one suite that actually runs.
    (let ((mm (merge-pathnames "test/matches-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file mm)
        (handler-case (load mm) (error () nil))
        (let ((mmrunner (and (find-package "MATCHES-MATRIX")
                             (find-symbol "CHECK" "MATCHES-MATRIX"))))
          (when (and mmrunner (fboundp mmrunner))
            (push (run-suite-fn "matches-matrix"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall mmrunner)
                        (values p f))))
                  results)))))
    ;; ---- COMPOSITION: the tables as a GRAPH, not a set ----
    ;; Every other matrix here is single-node (one table's own domain,
    ;; predicted, arbitrated, frozen). The 2026-08-27 door-census arcs
    ;; found FIVE defects and every one was an EDGE defect — two paths
    ;; into one shared judgment, disagreeing — which leak and
    ;; starvation, both WITHIN-table obligations, are structurally
    ;; blind to. This suite carries the third obligation (DIVERGENCE)
    ;; plus its own kill floor: it must refuse the d171e8d trim
    ;; regression FROM THE DECLARATION ALONE, and must accept the
    ;; shipped one, or its other answers are not evidence.
    (let ((cm (merge-pathnames "test/composition-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cm)
        (handler-case (load cm) (error () nil))
        (let ((cmrunner (and (find-package "COMPOSITION-MATRIX")
                             (find-symbol "CHECK" "COMPOSITION-MATRIX"))))
          (when (and cmrunner (fboundp cmrunner))
            (push (run-suite-fn "composition-matrix"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall cmrunner)
                        (values p f))))
                  results)))))
    ;; ---- TEMPORAL LEXICAL SPACES: one judgment, eight types ----
    ;; The composition matrix above checks that the DECLARED regimes
    ;; compose; this one checks that the temporal parsers actually
    ;; implement the space XSD declares, through every door that
    ;; reaches them. Its cells are MINED from the QT3 corpus at run
    ;; time and its expectations DERIVED from the spec's own published
    ;; regular expressions, so neither can drift into agreement with a
    ;; bug. It refuses (as a FAILURE) rather than reporting zero if the
    ;; corpus is missing.
    (let ((tc (merge-pathnames "test/temporal-lexical-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file tc)
        (handler-case (load tc) (error () nil))
        (let ((tcrunner (and (find-package "TEMPORAL-LEXICAL-CENSUS")
                             (find-symbol "CHECK" "TEMPORAL-LEXICAL-CENSUS"))))
          (when (and tcrunner (fboundp tcrunner))
            (push (run-suite-fn "temporal-lexical-census"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall tcrunner)
                        (values p f))))
                  results)))))
    ;; ---- NUMERIC / BINARY / NAME LEXICAL SPACES ----
    ;; The sibling of the temporal census above, and between them they
    ;; close the builtin registry: 12 temporal types there, the 25 with
    ;; a constrained lexical space here (16 numeric, 2 binary, 7
    ;; Name-family), plus boolean and the four unconstrained ones that
    ;; need no lexical judgment at all. Its cells are MINED by the same
    ;; shared miner and its expectations DERIVED from XSD's own
    ;; published regular expressions.
    ;;
    ;; IT IS THE ONLY THING IN THIS GATE THAT READS prod/CastExpr.xml.
    ;; That set is not in *QT3-IMPLEMENTED-SETS*, so the QT3 leg never
    ;; runs it; without this suite the corpus's own base64 lexical
    ;; cases are unexercised.
    (let ((nb (merge-pathnames "test/numeric-binary-lexical-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file nb)
        (handler-case (load nb) (error () nil))
        (let ((nbrunner (and (find-package "NUMERIC-BINARY-LEXICAL-CENSUS")
                             (find-symbol "CHECK" "NUMERIC-BINARY-LEXICAL-CENSUS"))))
          (when (and nbrunner (fboundp nbrunner))
            (push (run-suite-fn "numeric-binary-lexical-census"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall nbrunner)
                        (values p f))))
                  results)))))
    ;; The THIRD judgment census, and a different judgment from the two
    ;; above: they decide WHEN a cast refuses (lexical-space
    ;; membership), this one decides WHICH CODE it raises once it has.
    ;; Both halves of the "FORG0001 pair" in
    ;; docs/history/tractability-datasheet.md are closed only with this one
    ;; running. It carries the corpus leg the QT3 driver cannot: the
    ;; driver SKIPS a case whose mismatch is declared in
    ;; *qt3-known-code-mismatch-skips*, so a declared cell is invisible
    ;; to it, and `misc/CombinedErrorCodes.xml`'s FOCA0002_1 was exactly
    ;; that for as long as the mechanism went unfixed.
    (let ((ce (merge-pathnames "test/cast-error-code-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ce)
        (handler-case (load ce) (error () nil))
        (let ((cerunner (and (find-package "CAST-ERROR-CODE-CENSUS")
                             (find-symbol "CHECK" "CAST-ERROR-CODE-CENSUS"))))
          (when (and cerunner (fboundp cerunner))
            (push (run-suite-fn "cast-error-code-census"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall cerunner)
                        (values p f))))
                  results)))))
    ;; The FIFTH judgment census, and the first whose subject is a
    ;; whole PIPELINE rather than one decision inside one: §3.1.5.2's
    ;; function conversion rules, which turn (argument value, declared
    ;; SequenceType) into a converted value or err:XPTY0004.
    ;;
    ;; It carries three legs the QT3 driver structurally cannot. The
    ;; CLOSURE leg checks the derived signature artefact's own
    ;; arithmetic, so a document or stylesheet change that lost rows
    ;; says so rather than shipping a short table. The ACCEPT leg checks
    ;; the VALUES conversions still produce, which is the direction this
    ;; judgment fails in — every corpus cell here expects a refusal, so
    ;; an engine that refused everything would pass the corpus leg
    ;; outright. And the COMPAT leg falsifies the P1 gate: under XPath
    ;; 1.0 compatibility mode every refusal must go back to answering,
    ;; or the leniency has been deleted rather than gated.
    (let ((fc (merge-pathnames "test/fn-conversion-census.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file fc)
        (handler-case (load fc) (error () nil))
        (let ((fcrunner (and (find-package "FN-CONVERSION-CENSUS")
                             (find-symbol "CHECK" "FN-CONVERSION-CENSUS"))))
          (when (and fcrunner (fboundp fcrunner))
            (push (run-suite-fn "fn-conversion-census"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall fcrunner)
                        (values p f))))
                  results)))))
    ;; The sibling of the cast-error-code census, and a DIFFERENT
    ;; question: that one decides which code a FAILING cast owes, this
    ;; one decides which integer a SUCCEEDING one produces when more
    ;; than one decimal names the same double. Gated because the answer
    ;; is user-visible across the whole integer family. Since internal record of 2026-10-28
    ;; (2026-10-28) it is the exact value, which QT4 xs-double-006/-007
    ;; and xs-float-005/-006 also pin; this suite holds the boundary and
    ;; the derived types they do not.
    (let ((nc (merge-pathnames "test/numeric-cast-representative.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file nc)
        (handler-case (load nc) (error () nil))
        (let ((ncrunner (and (find-package "NUMERIC-CAST-REPRESENTATIVE")
                             (find-symbol "CHECK" "NUMERIC-CAST-REPRESENTATIVE"))))
          (when (and ncrunner (fboundp ncrunner))
            (push (run-suite-fn "numeric-cast-representative"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall ncrunner)
                        (values p f))))
                  results)))))
    ;; ---- The VALUE-shaped fragment (v0.2) ----
    ;; A SIBLING of streamability-conformance, not a subset, and the
    ;; reason is measured: all 66,643 striding rows of the W3C
    ;; posture/sweep sets are PATH expressions, so that suite returns
    ;; bit-identical numbers whether the value fragment is correct,
    ;; absent, or accepts everything handed to it. It pins the path side
    ;; and is blind here. These cells are the only ones that can see the
    ;; value fragment at all -- especially the must-REJECT ones, since an
    ;; accept-everything classifier keeps the W3C suite green at 20,632
    ;; and the ratchet unmoved at 46,011.
    (let ((vs (merge-pathnames "test/value-shape-streamability.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file vs)
        (handler-case (load-without-reload:load-without-reload :cl-xml-vocabularies/xpath-stream)
          (error () nil))
        (handler-case (load vs) (error () nil))
        (let ((vsrunner (and (find-package "CL-XML-VOCABULARIES/TEST")
                             (find-symbol "RUN-VALUE-SHAPE-STREAMABILITY"
                                          "CL-XML-VOCABULARIES/TEST"))))
          (when (and vsrunner (fboundp vsrunner))
            (push (run-suite-fn "value-shape-streamability"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall vsrunner)
                        (values p f))))
                  results)))))
    ;; ---- Scanner event source + demand-routed typed delivery ----
    ;; Two oracles: the tree event source (same query, same document,
    ;; strings instead of borrowed bytes) and XN:PARSE-XNUM (the fast
    ;; byte path may only answer what the slow path answers). The
    ;; second is not redundant — both event sources share the
    ;; conversion code, so they agree with each other about a
    ;; conversion bug. See the driver's header.
    (let ((driver (merge-pathnames "test/scanner-source-driver.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file driver)
        (handler-case (load-without-reload:load-without-reload :cl-xml-vocabularies/xpath-stream)
          (error () nil))
        (handler-case (load driver) (error () nil))
        (let ((runner (and (find-package "CL-XML-VOCABULARIES/TEST")
                           (find-symbol "RUN-SCANNER-SOURCE-CONFORMANCE"
                                        "CL-XML-VOCABULARIES/TEST"))))
          (when (and runner (fboundp runner))
            (push (run-suite-fn "scanner-source-differential"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))
        ;; ---- Stream fold: strict/lenient namespace dispatch ----
        ;; stream-fold-symbols-2026-08: RUN-STREAM-QUERY's node-test
        ;; matching ported APPLY-STEP's own strict/lenient dispatch
        ;; (a symbol-EQ / string=+URI-memo split keyed on whether the
        ;; test carries a namespace) so the fold and the tree
        ;; evaluator agree on Q{uri}local / resolved-prefix / stamped-
        ;; default-element-namespace queries, which the fold rejected
        ;; outright before this — pure new coverage, not a behaviour
        ;; change for any query it already accepted. Checked against
        ;; a corpus (all-test-xsl.xml) where local name `template`
        ;; genuinely occurs in nine distinct namespaces, so bare vs
        ;; strict are REQUIRED to disagree (9094 vs 9078) — a corpus
        ;; without that property could not distinguish a correct
        ;; split from a fold that still ignores namespaces entirely.
        (let ((runner (and (find-package "CL-XML-VOCABULARIES/TEST")
                           (find-symbol "RUN-STREAM-NAMESPACE-CONFORMANCE"
                                        "CL-XML-VOCABULARIES/TEST"))))
          (when (and runner (fboundp runner))
            (push (run-suite-fn "stream-fold-namespace-dispatch"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))))
    ;; ---- Calendar kernel: host-as-oracle + laws ----
    (let ((cf (merge-pathnames "tools/calendar-conformance.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((runner (and (find-package "CALENDAR-CONFORMANCE")
                           (find-symbol "RUN" "CALENDAR-CONFORMANCE"))))
          (when runner
            (push (run-suite-fn "calendar-conformance"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall runner)
                        (values p f))))
                  results)))))
    ;; ---- Years before 1 on the timeline (XSD 1.1 numbering) ----
    ;; The calendar kernel above checks the day count; this checks every
    ;; door that places a date or time on the timeline (comparison,
    ;; subtraction, map keys, distinct-values, grouping, sort, XSLT keys,
    ;; a schema facet, SPARQL) against XSD 1.1's own timeOnTimeline,
    ;; transcribed in the suite. The engine once read negative years the
    ;; XSD 1.0 way there and the XSD 1.1 way everywhere else. A load
    ;; failure is a FAILURE here, not a silent skip.
    (let ((yz (merge-pathnames "test/year-zero-timeline.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file yz)
        (let ((loaded (handler-case (progn (load yz) t) (error () nil))))
          (push (run-suite-fn "year-zero-timeline"
                  (lambda ()
                    (let ((runner (and loaded (find-package "YEAR-ZERO-TIMELINE")
                                       (find-symbol "CHECK" "YEAR-ZERO-TIMELINE"))))
                      (if (and runner (fboundp runner))
                          (multiple-value-bind (p f) (funcall runner)
                            (values p f))
                          (progn (format t "~&  FAIL test/year-zero-timeline.lisp did not load~%")
                                 (values 0 1))))))
                results))))
    ;; ---- One instant under every implicit timezone ----
    ;; Every door that places a date or time on the timeline, across implicit
    ;; timezones from -14:00 to +14:00 and across year zero, against
    ;; expectations the investigation's generator computed outside the engine;
    ;; and every host (XPath, XQuery, XSLT, SPARQL) reading the one setting,
    ;; FN:*DEFAULT-IMPLICIT-TIMEZONE-MINUTES*. eq and lt once read an absent
    ;; timezone as Z where subtraction and grouping applied the implicit one,
    ;; which no W3C case at timezone zero shows. A load failure is a FAILURE.
    (let ((it (merge-pathnames "test/implicit-timezone-doors.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file it)
        (let ((loaded (handler-case (progn (load it) t) (error () nil))))
          (push (run-suite-fn "implicit-timezone-doors"
                  (lambda ()
                    (let ((runner (and loaded (find-package "IMPLICIT-TIMEZONE-DOORS")
                                       (find-symbol "CHECK" "IMPLICIT-TIMEZONE-DOORS"))))
                      (if (and runner (fboundp runner))
                          (multiple-value-bind (p f) (funcall runner)
                            (values p f))
                          (progn (format t "~&  FAIL test/implicit-timezone-doors.lisp did not load~%")
                                 (values 0 1))))))
                results))))
    ;; ---- Hostile input at every door (internal record of 2026-12-16) ----
    ;; Every door where outside text enters, one hostile input per cell, each in
    ;; its own child image under the profile it names: the outcome is a value,
    ;; a spec error or the engine's own refusal within the cell's bound — never
    ;; a dead image, a stack exhaustion that is not an ERROR, or a read the
    ;; profile does not allow. The booked cells, when their file is present,
    ;; count booked; one that passes is red until its booking is removed. A
    ;; load failure is a FAILURE.
    (let ((it (merge-pathnames "test/hostile-input-corpus.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file it)
        (let ((loaded (handler-case (progn (load it) t) (error () nil))))
          (push (run-suite-fn "hostile-input-corpus"
                  (lambda ()
                    (%booked
                     (lambda ()
                       (let ((runner (and loaded (find-package "HOSTILE-INPUT-CORPUS")
                                          (find-symbol "CHECK" "HOSTILE-INPUT-CORPUS"))))
                         (if (and runner (fboundp runner))
                             (funcall runner)
                             (progn (format t "~&  FAIL test/hostile-input-corpus.lisp did not load~%")
                                    (values 0 1 0 0))))))))
                results))))
    ;; ---- the append-only XML event store (internal record of 2026-12-17 S1-S5) ----
    ;; tools/event-store.lisp CHECK, in scratch directories: a torn tail at
    ;; every byte, expected-version conflicts and idempotent retries, writers
    ;; in several child SBCLs at once, upcasting, checkpoints, follow across
    ;; rotation, the events: URI views at a cut (doc() and XInclude), and the
    ;; lifecycle fold streamed by xsl:accumulator equal to the Lisp fold with
    ;; no degrade. A load failure is a FAILURE.
    (let ((es (merge-pathnames "tools/event-store.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file es)
        (push (run-suite-fn "event-store"
                (lambda ()
                  (load es)
                  (funcall (find-symbol "CHECK" "EVENT-STORE") :stream *standard-output*)))
              results)))
    ;; ---- The network stack (internal record of 2026-12-17) ----
    ;; QUIC, TLS 1.3, X.509 and PKI; HTTP's semantics; HTTP/2 and HPACK;
    ;; HTTP/3 and QPACK — from selvedge, each against its RFCs' own text and
    ;; Wycheproof's vectors, then its live cells on loopback. A cell whose
    ;; program is absent (swiftc on a Mac; curl, OpenSSL 3, nghttp2's tools,
    ;; caddy; a POSIX shell) is a counted, named skip; the cells that reach
    ;; Apple's servers run only with CXV_NET_LIVE set, which no gate sets.
    (push (%net-suite "net-quic" "cl-xml-vocabularies/net-quic-test" "CL-XML-VOCABULARIES/NET-QUIC-TEST"
                      '("RUN" "RUN-Q2" "RUN-Q3" "RUN-Q4" "RUN-Q5" "RUN-Q6" "RUN-Q7" "RUN-Q8"))
          results)
    (push (%net-suite "net-http" "cl-xml-vocabularies/net-http-test" "CL-XML-VOCABULARIES/NET-HTTP-TEST"
                      '("RUN-M1" "RUN-M2"))
          results)
    (push (%net-suite "net-http2" "cl-xml-vocabularies/net-http2-test" "CL-XML-VOCABULARIES/NET-HTTP2-TEST"
                      '("RUN-H1" "RUN-H2" "RUN-H3" "RUN-H4" "RUN-H5" "RUN-H6" "RUN-H7" "RUN-H8"))
          results)
    (push (%net-suite "net-http3" "cl-xml-vocabularies/net-http3-test" "CL-XML-VOCABULARIES/NET-HTTP3-TEST"
                      '("RUN-T1" "RUN-T2" "RUN-T3" "RUN-NAMES"))
          results)
    ;; internal record of 2026-12-19: the outside judges, h2spec 2.6.0 against the HTTP/2
    ;; server in the clear and h3spec 0.1.15 against the HTTP/3 server, on
    ;; ports of their own (4490, 4492); each case a cell, the failures
    ;; booked to internal record of 2026-12-19's findings; a judge absent a counted, named skip
    (push (%net-suite "net-h2spec" "cl-xml-vocabularies/net-http3-test" "CL-XML-VOCABULARIES/NET-HTTP3-TEST"
                      '("RUN-JUDGES"))
          results)
    ;; ---- Attributes legal but unread (drift-guard) ----
    ;; Three times in one day an attribute was RECOGNISED by the
    ;; schema-derived models and IGNORED by the compiler — the
    ;; stylesheet compiles clean and silently does nothing. A ratchet
    ;; on the population makes a new one fail the gate.
    (let ((af (merge-pathnames "tools/attribute-implementation-audit.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file af)
        (handler-case (load af) (error () nil))
        (let ((runner (and (find-package "ATTRIBUTE-AUDIT")
                           (find-symbol "RUN" "ATTRIBUTE-AUDIT"))))
          (when runner
            (push (run-suite-fn "attribute-implementation-audit"
                    (lambda () (funcall runner :verbose nil)))
                  results)))))
    ;; ---- Unicode class boundaries (requisite variety) ----
    ;; The corpus tests character classes by ENUMERATION: unicode-90 is
    ;; ~1.6 billion character tests, about 11 hours, and has never
    ;; completed here. A general category is piecewise constant, so
    ;; probing both sides of every transition is EQUIVALENT to probing
    ;; every codepoint — 15,494 probes, 0.16 s, in the gate rather than
    ;; in a nightly job that nobody reads.
    (let ((uf (merge-pathnames "tools/unicode-class-boundaries.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file uf)
        (handler-case (load uf) (error () nil))
        (let ((runner (and (find-package "UCLASS")
                           (find-symbol "RUN" "UCLASS"))))
          (when runner
            (push (run-suite-fn "unicode-class-boundaries"
                    (lambda () (funcall runner :verbose nil)))
                  results)))))
    ;; ---- Test selector self-check (drift-guard) ----
    ;; The selector decides which sets a change can be narrowed to, so
    ;; when it silently stops selecting something the failure mode is a
    ;; GREEN inner loop over the wrong sets. Its self-check has already
    ;; caught two under-selections; unwired, it was a check nobody ran.
    (let ((sf (merge-pathnames "tools/select-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file sf)
        (handler-case (load sf) (error () nil))
        (let ((checker (and (find-package "SELECT-TESTS")
                            (find-symbol "SELF-CHECK" "SELECT-TESTS"))))
          (when checker
            (push (run-suite-fn "select-tests-self-check"
                    (lambda () (funcall checker)))
                  results)))))
    ;; ---- Swift anchors: an address keyed on compiler-enforced identity ----
    ;; IN the default gate, unlike the oracle suite just below, and the split
    ;; is the point: anchoring is pure CL over a COMMITTED canonical XML
    ;; fixture, so only the PARSE needs the Swift toolchain. Checking the
    ;; half that can be checked on every change, on every change, is what
    ;; keeps `outside every gated system' from happening to this code the way
    ;; it happened to src/swift-dom itself.
    ;;
    ;; What it asserts: every scheme mints what the compiler keeps unique
    ;; (the eleven swiftc -typecheck probes are in the narrative); a member
    ;; of an extension anchors on the TYPE, so `extension Counter.Inner' and
    ;; a nested `struct Inner' normalise to one owner; the return-type
    ;; overload argument labels cannot separate is DISAMBIGUATED, and an
    ;; ambiguous pointer is REFUSED rather than resolved to the first hit;
    ;; the reason set is TOTAL; and §3.3 parts fall back left to right.
    ;;
    ;; Falsified by mutants, 3 red each: the owner path reversed; %WITHIN
    ;; searching direct children only, so no conformance mints at all;
    ;; ANCHOR-FOR never disambiguating; RESOLVE-ANCHOR taking the first hit
    ;; instead of refusing. Narrative review-layer-anchoring-2026-10.
    (when (load-suite :cl-xml-vocabularies/swift-dom)
      (let ((tf (merge-pathnames "test/swift-dom/anchor-tests.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file tf)
          (handler-case (load tf) (error () nil))
          (let ((runner (and (find-package "SWIFT-DOM-ANCHOR-TESTS")
                             (find-symbol "RUN" "SWIFT-DOM-ANCHOR-TESTS"))))
            (when runner
              (push (run-suite-fn "swift-dom-anchor"
                      (lambda ()
                        (multiple-value-bind (p f) (funcall runner) (values p f))))
                    results))))))
    ;; ---- swift-dom reference ↔ the Swift package's committed oracle ----
    ;; OUT OF THE GATE BY DECISION, under the SAME 2026-09-01 rule as
    ;; swift-emit-drift below: the subject is `swift-xml-vocabularies/', a
    ;; separate repository nested here that no clone or worktree can see.
    ;; It needs one thing more than that suite does — a BUILT
    ;; swift-syntax-xml, since this image has no Swift parser — so it has
    ;; an extra NOT CHECKED arm. Opt in with :INCLUDE-SWIFT T.
    ;;
    ;; WHAT IT ASSERTS, and why it is not redundant with the Swift tests.
    ;; src/swift-dom is the REFERENCE the Swift SwiftSyntaxEditor was ported
    ;; from, and the Swift package's EditorDifferentialTests pins its
    ;; behaviour over a 29-step script as
    ;; Resources/swift-dom-sample/expected.xml. But that test compares Swift
    ;; against the COMMITTED FILE, never against the reference — so if the
    ;; reference drifts, the Swift suite stays green and nothing anywhere
    ;; notices. This is the other half of that differential: the reference
    ;; still produces the file Swift is held to.
    ;;
    ;; Added 2026-10-17 with src/swift-dom itself (narrative
    ;; review-layer-anchoring-2026-10). Landing that system immediately
    ;; found it did not load at all from a cold cache.
    ;; Falsified: one NodeID added to a step's changed= list -> STALE,
    ;; naming line 4 column 118; expected.xml removed -> MISSING.
    (if (not include-swift)
        (format t "~&  [swift-dom-oracle: NOT RUN — out of the gate by decision. Its subject~
                   ~%   is a separate repo nested here that no clone or worktree can see, and~
                   ~%   it needs a built swift-syntax-xml. Opt in with~
                   ~%   (cl-xml-vocabularies/verify:run-all :include-swift t).]~%")
        (let* ((sw (asdf:system-relative-pathname "cl-xml-vocabularies"
                                                  "swift-xml-vocabularies/"))
               (of (merge-pathnames "tools/swift-dom-oracle.lisp" sw))
               (dir (merge-pathnames
                     "Tests/SwiftSyntaxDOMTests/Resources/swift-dom-sample/" sw)))
          (push
           (run-suite-fn "swift-dom-oracle"
             (lambda ()
               ;; Every arm that examines nothing says so and returns a SKIP,
               ;; never a pass: `pass 1, fail 0' for a suite that looked at
               ;; nothing is the failure swift-emit-drift was opened on.
               (cond
                 ((not (probe-file of))
                  (format t "~&  [swift-dom-oracle: NOT CHECKED — no Swift checkout at ~A.~
                             ~%   This suite examined NOTHING; it is not evidence that the~
                             ~%   reference still matches its oracle.]~%"
                          (namestring sw))
                  (values 0 0 1))
                 ((not (load-suite :cl-xml-vocabularies/swift-dom))
                  (format t "~&  [swift-dom-oracle: NOT CHECKED — cl-xml-vocabularies/swift-dom~
                             ~%   would not load, for the reason printed above. Examined~
                             ~%   NOTHING.]~%")
                  (values 0 0 1))
                 ((not (ignore-errors
                        (funcall (find-symbol "SWIFT-SYNTAX-XML-PROGRAM"
                                              "CL-XML-VOCABULARIES/SWIFT-DOM"))))
                  (format t "~&  [swift-dom-oracle: NOT CHECKED — no built swift-syntax-xml, so~
                             ~%   this image cannot read Swift at all. Build it with, in ~A:~
                             ~%     swift build --product swift-syntax-xml~
                             ~%   Examined NOTHING.]~%"
                          (namestring sw))
                  (values 0 0 1))
                 (t
                  (handler-case (load of) (error () nil))
                  (let ((checker (and (find-package "SWIFT-DOM-ORACLE")
                                      (find-symbol "CHECK" "SWIFT-DOM-ORACLE"))))
                    (if (not checker)
                        (progn
                          (format t "~&  [swift-dom-oracle: NOT CHECKED — ~A defined no~
                                     ~%   SWIFT-DOM-ORACLE:CHECK. Examined NOTHING.]~%"
                                  (namestring of))
                          (values 0 0 1))
                        (multiple-value-bind (verdict detail) (funcall checker dir)
                          (case verdict
                            (:ok (values 1 0 0))
                            (:missing
                             (format t "~&  [swift-dom-oracle: NOT CHECKED — ~A. Examined~
                                        ~%   NOTHING.]~%" detail)
                             (values 0 0 1))
                            (t
                             (format t "~&  STALE swift-dom oracle — the reference no longer~
                                        ~%  produces the committed expected.xml:~%  ~A~
                                        ~%  Regenerate with, from the Swift package:~
                                        ~%    tools/swift-dom-oracle.sh ~A~%"
                                     detail
                                     (namestring (asdf:system-source-directory
                                                  :cl-xml-vocabularies)))
                             (values 0 1 0))))))))))
           results)))
    ;; ---- Emitted Swift ↔ engine declared data (drift-guard) ----
    ;; OUT OF THE GATE BY DECISION, 2026-09-01. Opt in with
    ;; :INCLUDE-SWIFT T. The subject is `swift-xml-vocabularies/\', a
    ;; SEPARATE git repository nested inside this one and tracked by
    ;; neither — so no clone and no worktree can see it, and on the
    ;; primary tree it is currently STALE in a way whose repair is a
    ;; decision about the Swift repo, not about this one
    ;; (backlog_swift_generated_sync). Gating on a subject this repo
    ;; cannot reach or fix is what put the question here.
    ;;
    ;; WHAT THIS BLOCK USED TO DO, because it is the reason the line
    ;; below is printed rather than the block simply deleted. It
    ;; returned `(values 1 0)\' for BOTH the all-current case and the
    ;; no-checkout case, so the per-suite table read `swift-emit-drift
    ;; pass 1, fail 0\' whether it had compared nine files or examined
    ;; nothing; the word "skipped" went into the log body thousands of
    ;; lines from the summary. Measured: `pass 1, fail 0\' in a worktree
    ;; and `pass 0, fail 1\' on the primary AT THE SAME COMMIT, and the
    ;; generated Swift drifted five weeks behind unnoticed.
    ;;
    ;; So the failure this arc was opened on was SILENCE ABOUT AN
    ;; UNEXAMINED SUBJECT. Deleting the block outright would be the same
    ;; silence with better manners — the guard would still exist, still
    ;; be the only thing watching that emitter, and now be invoked by
    ;; nothing, which is the shape this repo has repeatedly caught
    ;; (`emit-ontology-ttl\' called from NOWHERE for 561 commits;
    ;; `as-attribute-domain.sh --check\' likewise). One line, every run,
    ;; costs nothing and keeps the suite findable. Drop the FORMAT if
    ;; even that is unwanted; the opt-in is what matters.
    (if (not include-swift)
        (format t "~&  [swift-emit-drift: NOT RUN — out of the gate by decision. Its subject is a~
                   ~%   separate repo nested here that no clone or worktree can see, and it is~
                   ~%   NOT evidence about the generated Swift either way. Opt in with~
                   ~%   (cl-xml-vocabularies/verify:run-all :include-swift t).]~%")
        (let ((cf (merge-pathnames "tools/emit-swift.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (probe-file cf)
            (handler-case (load cf) (error () nil))
            (let ((checker (and (find-package "SWIFT-EMIT")
                                (find-symbol "CHECK-DRIFT" "SWIFT-EMIT"))))
              (when checker
                (push (run-suite-fn "swift-emit-drift"
                        (lambda ()
                          (let* ((verdict (funcall checker :verbose nil))
                                 (root (symbol-value
                                        (find-symbol "*DEFAULT-OUTPUT-ROOT*"
                                                     "CL-XML-VOCABULARIES/SWIFT-EMIT")))
                                 ;; ONE definition of the repair, and not
                                 ;; the `(swift-emit:emit-all)\' this used
                                 ;; to print: a second copy of a string
                                 ;; corrected in tools/emit-swift.lisp,
                                 ;; and one that dies at READ time in any
                                 ;; REPL that has not loaded the file.
                                 (repair "sbcl --non-interactive --eval '(load \"tools/emit-swift.lisp\")' --eval '(cl-xml-vocabularies/swift-emit:emit-all)'"))
                            (cond
                              ;; NOT a pass: the two arms below examined
                              ;; something and this one did not, and the
                              ;; totals have to tell them apart. Reachable
                              ;; even under :INCLUDE-SWIFT T, since asking
                              ;; for the suite does not conjure the repo.
                              ((eq verdict :missing-checkout)
                               (format t "~&  [swift-emit-drift: NOT CHECKED — no Swift checkout at ~A.~
                                          ~%   This suite examined NOTHING; it is not evidence the~
                                          ~%   generated Swift is current.]~%"
                                       root)
                               (values 0 0 1))
                              ((eq verdict :ok) (values 1 0 0))
                              (t (format t "~&  STALE generated Swift: ~{~a~^, ~}~
                                            ~%  regenerate with, from the project root: ~A~%"
                                         verdict repair)
                                 (values 0 1 0))))))
                      results))))))
    ;; ---- Emitted Rust ↔ engine declared data (drift-guard) ----
    ;; The Rust twin of the block above, under the SAME decision
    ;; (2026-09-17, step 2 of the Rust arc): its subject is
    ;; `rust-xml-vocabularies/', a separate repository nested here that
    ;; no clone or worktree can see, so it is opt-in with :INCLUDE-RUST T
    ;; and prints one line otherwise. Same three-way verdict — a missing
    ;; checkout is a SKIP, never a pass.
    (if (not include-rust)
        (format t "~&  [rust-emit-drift: NOT RUN — out of the gate by decision, as swift-emit-drift.~
                   ~%   Opt in with (cl-xml-vocabularies/verify:run-all :include-rust t).]~%")
        (let ((cf (merge-pathnames "tools/emit-rust.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (probe-file cf)
            (handler-case (load cf) (error () nil))
            (let ((checker (and (find-package "RUST-EMIT")
                                (find-symbol "CHECK-DRIFT" "RUST-EMIT"))))
              (when checker
                (push (run-suite-fn "rust-emit-drift"
                        (lambda ()
                          (let* ((verdict (funcall checker :verbose nil))
                                 (root (symbol-value
                                        (find-symbol "*DEFAULT-OUTPUT-ROOT*"
                                                     "CL-XML-VOCABULARIES/RUST-EMIT")))
                                 (repair "sbcl --non-interactive --eval '(load \"tools/emit-rust.lisp\")' --eval '(cl-xml-vocabularies/rust-emit:emit-all)'"))
                            (cond
                              ((eq verdict :missing-checkout)
                               (format t "~&  [rust-emit-drift: NOT CHECKED — no Rust checkout at ~A.~
                                          ~%   This suite examined NOTHING; it is not evidence the~
                                          ~%   generated Rust is current.]~%"
                                       root)
                               (values 0 0 1))
                              ((eq verdict :ok) (values 1 0 0))
                              (t (format t "~&  STALE generated Rust: ~{~a~^, ~}~
                                            ~%  regenerate with, from the project root: ~A~%"
                                         verdict repair)
                                 (values 0 1 0))))))
                      results))))))
    ;; ---- The SVG path parser the port carries ↔ its generator (drift-guard) ----
    ;; internal record of 2026-11-14 (decision of 2026-11-14): internal record of 2026-11-14's regeneration check — is every
    ;; file tools/svg-path-grammar.lisp generates into the port's
    ;; crates/svg-syntax/ (path_grammar.rs, the example and oracle cells)
    ;; byte-for-byte what a run makes now? — held where the port is held,
    ;; on rust-emit-drift's terms: opt-in with :INCLUDE-RUST T (its subject
    ;; is the separate Rust repository), a checkout without the crate a
    ;; SKIP that says it examined nothing. The port is discovered as
    ;; RUST-TREE discovers it (RUST_XML_VOCABULARIES, else nested, else
    ;; beside).
    (if (not include-rust)
        (format t "~&  [svg-path-grammar-drift: NOT RUN — out of the gate by decision, as rust-emit-drift.~
                   ~%   Opt in with (cl-xml-vocabularies/verify:run-all :include-rust t).]~%")
        (let ((gf (merge-pathnames "tools/svg-path-grammar.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (when (probe-file gf)
            (handler-case (load gf) (error () nil))
            (let ((checker (and (find-package "SVG-PATH-GRAMMAR")
                                (find-symbol "CHECK-DRIFT" "SVG-PATH-GRAMMAR"))))
              (when checker
                (push (run-suite-fn "svg-path-grammar-drift"
                        (lambda ()
                          (let ((verdict (funcall checker))
                                (repair "sbcl --non-interactive --eval '(asdf:load-system \"cl-xml-vocabularies/xpath\")' --load tools/svg-path-grammar.lisp --eval '(svg-path-grammar:generate (svg-path-grammar:crate-dir))'"))
                            (cond
                              ((eq verdict :missing-checkout)
                               (format t "~&  [svg-path-grammar-drift: NOT CHECKED — no Rust checkout with crates/svg-syntax~
                                          ~%   (RUST_XML_VOCABULARIES, or rust-xml-vocabularies/ nested or beside).~
                                          ~%   This suite examined NOTHING; it is not evidence the generated path parser is current.]~%")
                               (values 0 0 1))
                              ((eq verdict :ok) (values 1 0 0))
                              (t (format t "~&  STALE generated SVG path parser:~{~%    ~a~}~
                                            ~%  regenerate with, from the project root: ~A~%"
                                         verdict repair)
                                 (values 0 1 0))))))
                      results))))))
    ;; ---- M2 channel-coverage audit (boundary-membrane instrument) ----
    ;; Body-derived: a node-using parameter whose convention does not
    ;; admit a node is a breach (the fn:key class). Complements the
    ;; manifest above — the manifest catches declared-vs-table drift,
    ;; this catches what the manifest never listed.
    (let ((cf (merge-pathnames "tools/boundary-audit.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((gate (and (find-package "BOUNDARY-AUDIT")
                         (find-symbol "GATE" "BOUNDARY-AUDIT"))))
          (when gate
            (push (run-suite-fn "m2-channel-coverage"
                    (lambda ()
                      (multiple-value-bind (pass fail) (funcall gate)
                        (when (plusp fail)
                          (funcall (find-symbol "REPORT" "BOUNDARY-AUDIT")))
                        (values pass fail))))
                  results)))))
    ;; ---- Boundary-control DSL (perception compiled from the
    ;; declared boundary: vectorp lint, boolean-producer probes,
    ;; door/seam citation coherence — gap-36) ----
    ;; the boundary DSL's inverse-door check consults cg:, so the
    ;; graph substrate must be loaded before it runs
    (handler-case
        (progn (load-without-reload:load-without-reload :cl-xml-vocabularies/graph)
               (load (merge-pathnames "tools/code-graph.lisp"
                                      (asdf:system-source-directory
                                        :cl-xml-vocabularies))))
      (error () nil))
    (let ((bf (merge-pathnames "tools/boundary-control.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file bf)
        (handler-case (load bf) (error () nil))
        (let ((check (and (find-package "BOUNDARY-CONTROL")
                          (find-symbol "CHECK" "BOUNDARY-CONTROL"))))
          (when check
            (push (run-suite-fn "boundary-control"
                    (lambda ()
                      (multiple-value-bind (pass fail report)
                          (funcall check)
                        (when (plusp fail)
                          (format t "~a~%" report))
                        (values pass fail))))
                  results)))))
    ;; ---- the code graph's evaluation roots and door edges ----
    ;;
    ;; internal record of 2026-11-25 (decision of 2026-11-24): every evaluation entry the systems define
    ;; is a root (CG:*EVALUATION-ENTRIES*), SPARQL's builtins a function
    ;; library home, and a dependency's call into the project — an
    ;; encapsulation, a hook it holds — an edge (the heddle doors), so a
    ;; writer reached only that way is reached. The suite loads Schematron
    ;; and builds the graph again itself.
    (let ((tf (merge-pathnames "test/code-graph-roots-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file tf)
        (handler-case (load tf) (error () nil))
        (let ((checker (and (find-package "CODE-GRAPH-ROOTS-TESTS")
                            (find-symbol "CHECK" "CODE-GRAPH-ROOTS-TESTS"))))
          (when checker
            (push (run-suite-fn "code-graph-roots"
                    (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                  results)))))
    ;; ---- what a reader is shown: the scorecard and the matrix ----
    ;;
    ;; internal record of 2026-11-29 (decision of 2026-11-29): docs/release-scorecard.md is rendered from
    ;; data/release-scorecard.sexp (one gate's results stream, summarised),
    ;; docs/compatibility-matrix.md from docs/declined-features.md and the
    ;; booking files, and the generator refuses a stream that does not add
    ;; up (tools/release-scorecard.lisp). Reads tracked files only.
    (let ((tf (merge-pathnames "test/release-scorecard-tests.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file tf)
        (handler-case (load tf) (error () nil))
        (let ((checker (and (find-package "RELEASE-SCORECARD-TESTS")
                            (find-symbol "CHECK" "RELEASE-SCORECARD-TESTS"))))
          (when checker
            (push (run-suite-fn "release-scorecard"
                    (lambda () (multiple-value-bind (p f) (funcall checker) (values p f))))
                  results)))))
    ;; ---- M1 derivation-clone audit (boundary-membrane instrument) ----
    ;; Guards the derived-once invariant: walking the parent axis to a
    ;; terminal IS `root`, so the ({parent-node}, :fixpoint) cluster
    ;; must be a singleton. Found two extra root reimplementations
    ;; (pattern-root-of-node, %document-of) on first run.
    (let ((cf (merge-pathnames "tools/derivation-clones.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cf)
        (handler-case (load cf) (error () nil))
        (let ((gate (and (find-package "DERIVATION-CLONES")
                         (find-symbol "GATE" "DERIVATION-CLONES")))
              (m3 (and (find-package "DERIVATION-CLONES")
                       (find-symbol "PROVENANCE-GATE" "DERIVATION-CLONES"))))
          (when gate
            (push (run-suite-fn "m1-derivation-clones"
                    (lambda ()
                      (multiple-value-bind (pass fail) (funcall gate)
                        (when (plusp fail)
                          (funcall (find-symbol "REPORT" "DERIVATION-CLONES")))
                        (values pass fail))))
                  results))
          ;; ---- M3 provenance drift-guard (boundary-membrane) ----
          ;; M3 is healthy (no leak class); this freezes the privileged-
          ;; source consumer set to the spec-mandated defaults so a NEW
          ;; fallback surfaces for review.
          (when m3
            (push (run-suite-fn "m3-provenance"
                    (lambda ()
                      (multiple-value-bind (pass fail) (funcall m3)
                        (when (plusp fail)
                          (format t "~&M3: unexpected privileged-source consumer(s): ~{~A~^ ~}~%"
                                  (set-difference
                                    (funcall (find-symbol "PROVENANCE-CONSUMERS" "DERIVATION-CLONES"))
                                    (symbol-value (find-symbol "*ALLOWED-PROVENANCE-CONSUMERS*" "DERIVATION-CLONES"))
                                    :test #'equal)))
                        (values pass fail))))
                  results)))))
    ;; ---- Membrane-audit COVERAGE (parser recall check) ----
    ;; The membrane audits read source via the LENIENT reader, which is
    ;; load-independent — so a coverage gap no longer means "system not
    ;; loaded" (that whole class is gone); it means a genuinely MALFORMED
    ;; region the reader had to recover past. Any gap fails the gate: the
    ;; audits are reading the entire tree, or we hear about exactly where
    ;; they couldn't.
    ;; The gaps are computed INSIDE the suite (2026-10-08): computed outside
    ;; RUN-SUITE-FN, an error there was unhandled and killed the whole image
    ;; — a shard died that way, taking every later suite and its <total>
    ;; with it. Now it is this suite's failure, named, and the run goes on.
    (when (find-package "SOURCE-FORMS")
      (progn
        (push (run-suite-fn "membrane-coverage"
                (lambda (&aux (gaps (funcall (find-symbol "COVERAGE-GAPS" "SOURCE-FORMS"))))
                  (when gaps
                    (format t "~&PARSER GAPS (malformed regions — audit is partial there):~%")
                    (dolist (row gaps)
                      (format t "  ~A  [~A]  ~D recovery/ies~%"
                              (car row) (getf (cdr row) :declared-package)
                              (getf (cdr row) :recoveries))))
                  (if (null gaps) (values 1 0) (values 0 (length gaps)))))
              results)))
    ;; ---- Graph substrate unit tests (algebra, projections, fact log) ----
    (when (load-suite :cl-xml-vocabularies/graph-test)
      (push (run-suite-fn "graph-test"
              (lambda ()
                (multiple-value-bind (p f)
                    (funcall (find-symbol "RUN-GRAPH-TESTS"
                                          "CL-XML-VOCABULARIES/GRAPH-TEST"))
                  (values p f))))
            results))
    ;; ---- Graph three-way differential (opt-in; needs Neo4j via Docker) ----
    ;; cgd:verify checks native pgraph queries vs the Neo4j Cypher oracle
    ;; vs the RDF/SPARQL witness over the project's own call graph. Skips
    ;; cleanly (reported, not failed) when no oracle container is up.
    (when include-graph-differential
      (if (not (load-suite :cl-xml-vocabularies/code-tools/differential))
          (format t "~&  [skip graph-differential — system did not load]~%")
          (let ((verify (find-symbol "VERIFY" "CL-XML-VOCABULARIES/CODE-TOOLS/DIFFERENTIAL")))
            (push (run-suite-fn "graph-differential"
                    (lambda ()
                      (handler-case
                          (let ((report (funcall verify)))
                            (if (getf report :pass) (values 1 0) (values 0 1)))
                        (error (c)
                          (format t "~&  [graph-differential: oracle unavailable — ~A]~%"
                                  (let ((s (princ-to-string c)))
                                    (subseq s 0 (min 100 (length s)))))
                          (values 0 0 1)))))
                  results))))
    ;; ---- QT3 conformance (slow; opt-in) ----
    ;; RUN-QT3-RATCHET-REPORT wraps RUN-QT3-ALL-IMPLEMENTED in ONE
    ;; pass (not three — the corpus is ~12,000 cases): the ordinary
    ;; run/pass/fail/skip totals feed the "qt3-implemented" suite
    ;; exactly as before, and the SAME pass's two census logs each
    ;; feed a cheap ledger suite that only checks bookkeeping — that
    ;; the declared ledger has no STALE entries (a case that no
    ;; longer reaches the shape it declares but is still listed,
    ;; silently understating the ledger's own honesty). A case NEWLY
    ;; hitting either gap is not these suites' job to report: it
    ;; already reddens "qt3-implemented" as an ordinary :FAIL, named
    ;; in that suite's own log line
    ;; (QT3-EXPECTED-ERROR-OUTCOME / QT3-RAISE-PATH-OUTCOME).
    ;;
    ;; TWO LEDGERS, TWO GAPS IN THE SAME BLIND SPOT. QT3-DRIVER.LISP's
    ;; `<error>` assertion only ever asks "did SOMETHING satisfy the
    ;; corpus", never "did the RIGHT thing" — task_cc6f6ace closed the
    ;; value-path half (expected an error, got a VALUE);
    ;; task_b55fa495 closed the raise-path half (expected error X,
    ;; RAISED error Y) the same way, reusing the same corpus pass.
    ;;
    ;; EACH STALE CHECK IS ALSO ITS LEDGER'S INERTNESS TRIPWIRE, and
    ;; that is why neither suite may be dropped as mere bookkeeping.
    ;; Both censuses are written at the FINAL VERDICT (inside
    ;; QT3-EXPECTED-ERROR-OUTCOME / QT3-RAISE-PATH-OUTCOME), so a
    ;; regression anywhere upstream — the assertion-tree walk, the
    ;; all-of/any-of combinators (whose first version silently PASSED
    ;; 304 expected-error cases: :skip is truthy), or the outcome
    ;; dispatch itself — leaves declared entries never reaching a
    ;; verdict, which is exactly what STALE detects. Verified for the
    ;; expected-error ledger by falsification 2026-08-25, both
    ;; directions in one corpus pass: a fake entry (simulating the
    ;; propagation-regression signature) surfaced as precisely that
    ;; stale entry, and a removed real entry surfaced as precisely
    ;; that undeclared :FAIL, with skip down by exactly one.
    (when (and include-qt3
               (find-package "CL-XML-VOCABULARIES/TEST"))
      (let ((runner (find-symbol "RUN-QT3-RATCHET-REPORT"
                                 "CL-XML-VOCABULARIES/TEST")))
        (when runner
          ;; :NOT-RUN, not NIL, for both ledgers. `run-suite-fn`
          ;; CATCHES a mid-run crash and returns (0 pass, 1 fail) for
          ;; the "qt3-implemented" suite — which would leave a
          ;; NIL-initialised STALE indistinguishable from "audited,
          ;; nothing stale", reporting GREEN having checked nothing.
          ;; That is the zero-information-as-zero-failures
          ;; antipattern guard 33 refuses by hand and the crap-ratchet
          ;; shipped once (95 ledger entries matching nothing).
          (let ((ee-stale :not-run) (cm-stale :not-run) (at-stale :not-run) (as-stale :not-run))
            (push (run-suite-fn "qt3-implemented"
                    (lambda ()
                      (multiple-value-bind (run pass fail skip ee-u ee-s cm-u cm-s
                                            at-u at-s as-u as-s)
                          (%harvesting "qt3" (lambda () (funcall runner :verbose nil)))
                        (declare (ignore run ee-u cm-u at-u as-u))
                        (setf ee-stale ee-s cm-stale cm-s at-stale at-s as-stale as-s)
                        (values pass fail skip))))
                  results)
            ;; Bytes consed per QT3 set against the booked ceiling,
            ;; from the recordings the runner just made
            ;; (test/consing-ceilings.lisp, loaded by the XSLT30 block
            ;; above; loaded here too for an XSLT30-less run).
            (let ((cc (merge-pathnames "test/consing-ceilings.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies))))
              (when (probe-file cc)
                (unless (find-symbol "RUN-QT3-CONSING-CEILINGS" "CL-XML-VOCABULARIES/TEST")
                  (handler-case (load cc) (error () nil)))
                (let ((consing (find-symbol "RUN-QT3-CONSING-CEILINGS" "CL-XML-VOCABULARIES/TEST")))
                  (when (and consing (fboundp consing))
                    (push (run-suite-fn "qt3-consing-ceilings"
                            (lambda () (funcall consing)))
                          results)))))
            ;; Cases SKIPPED per QT3 set, against a booked ceiling
            ;; (test/skip-ceilings.lisp): the same recordings.
            (let ((sc (merge-pathnames "test/skip-ceilings.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies))))
              ;; loaded inside the suite, as xslt30-skip-ceilings is
              ;; (internal record of 2026-11-09): a load failure is a red suite
              (when (probe-file sc)
                (push (run-suite-fn "qt3-skip-ceilings"
                        (lambda ()
                          (unless (fboundp (find-symbol "RUN-QT3-SKIP-CEILINGS" "CL-XML-VOCABULARIES/TEST"))
                            (load sc))
                          (funcall (find-symbol "RUN-QT3-SKIP-CEILINGS" "CL-XML-VOCABULARIES/TEST"))))
                      results)))
            ;; The IR shape column against every QT3 expression the
            ;; runner just parsed (test/ir-shape-suite.lisp): the
            ;; XPath half of the corpus verdict.
            (let ((is (merge-pathnames "test/ir-shape-suite.lisp"
                                       (asdf:system-source-directory :cl-xml-vocabularies))))
              (when (probe-file is)
                (unless (find-symbol "RUN-QT3-IR-SHAPE-CONFORMANCE" "CL-XML-VOCABULARIES/TEST")
                  (handler-case (load is) (error () nil)))
                (let ((shape (find-symbol "RUN-QT3-IR-SHAPE-CONFORMANCE" "CL-XML-VOCABULARIES/TEST")))
                  (when (and shape (fboundp shape))
                    (push (run-suite-fn "qt3-ir-shape-conformance"
                            (lambda () (funcall shape)))
                          results)))))
            (flet ((report-stale (stale ledger-name)
                     (cond
                       ((eq stale :not-run)
                        (format t "~&  the QT3 runner did not complete — ledger NOT audited.~%")
                        (values 0 1))
                       (stale
                        (format t "~&  now matching (or no longer reached) — remove from ~A:~%" ledger-name)
                        (dolist (s (sort (mapcar (lambda (p) (format nil "~A / ~A" (first p) (second p)))
                                                  stale)
                                         #'string<))
                          (format t "    ~A~%" s))
                        (values 0 (length stale)))
                       (t (values 1 0)))))
              (push (run-suite-fn "qt3-expected-error-ledger"
                      (lambda () (report-stale ee-stale "*QT3-KNOWN-EXPECTED-ERROR-SKIPS*")))
                    results)
              (push (run-suite-fn "qt3-code-mismatch-ledger"
                      (lambda () (report-stale cm-stale "*QT3-KNOWN-CODE-MISMATCH-SKIPS*")))
                    results)
              ;; Third ledger, wired 2026-08-26. Its entries are cases
              ;; where a value's type identity does not survive the
              ;; function that produced it; a STALE one means the
              ;; identity now survives and the declaration is a claim
              ;; of coverage the ledger no longer needs.
              (push (run-suite-fn "qt3-assert-type-ledger"
                      (lambda () (report-stale at-stale "*QT3-KNOWN-ASSERT-TYPE-FAILURES*")))
                    results)
              ;; Fourth ledger, wired 2026-10-08, when a plain `assert'
              ;; stopped being an unsupported skip: a STALE entry is a
              ;; case whose assertion now holds.
              (push (run-suite-fn "qt3-assert-ledger"
                      (lambda () (report-stale as-stale "*QT3-KNOWN-ASSERT-FAILURES*")))
                    results)
              ;; The XQuery band for sets WITH failures, each failure
              ;; booked by name (*QT3-XQUERY-BAND-BOOKED*, 2026-10-08): the
              ;; zero-failure band list never ran the prolog / module-import
              ;; sets an arc was changing. Its own pass, band on, after the
              ;; main corpus pass; a new failure AND a booked case that now
              ;; passes are both red.
              (let ((booked (find-symbol "RUN-QT3-XQUERY-BAND-BOOKED" "CL-XML-VOCABULARIES/TEST")))
                (when (and booked (fboundp booked))
                  (push (run-suite-fn "qt3-xquery-band-booked"
                          (lambda () (%booked (lambda () (funcall booked :verbose nil)))))
                        results)))
              ;; The MISCELLANEOUS band (DQ5, 2026-10-15, David's D12): the
              ;; XPath route of the booked-only sets that have one
              ;; (*QT3-MISC-SETS*), after the booked band. A pass -> fail is
              ;; red unless YIELDED to a more specific claim
              ;; (+QT3-MISC-YIELDS+); a stale booking or yield is red.
              (let ((misc (find-symbol "RUN-QT3-MISC-BAND" "CL-XML-VOCABULARIES/TEST")))
                (when (and misc (fboundp misc))
                  (push (run-suite-fn "qt3-misc-band"
                          (lambda () (funcall misc :verbose nil)))
                        results)))
              ;; QT4 (DQ6, 2026-10-15, David's D15): the QT4 catalogue through
              ;; this driver under :4.0, every set judged against its
              ;; measured booking (test/gate-40.lisp, test/qt4-gate.sexp).
              ;; Here, after the QT3 suites, because it fits their heap
              ;; (~133 s, peak RSS 1.6 GB at 3,072 MB). A load failure is
              ;; a FAILED suite, never a vanished one.
              (push (run-suite-fn "qt4-gate"
                      (lambda ()
                        (load (merge-pathnames "test/gate-40.lisp"
                                               (asdf:system-source-directory :cl-xml-vocabularies)))
                        (%booked (lambda ()
                                   (%harvesting "qt4" (find-symbol "RUN-QT4-GATE" "CL-XML-VOCABULARIES/TEST"))))))
                    results)
              ;; …and its 3.1 band (internal record of 2026-11-28, David's decision of 2026-11-27): QT4's
              ;; 3.1-only cases at the engine's 3.1, booked as qt4-gate books
              ;; its sets (test/qt4-31-band.sexp); the ones QT3's bands run
              ;; skipped as a route, so none is counted twice — and a twin
              ;; the list does not name is red, judged against the QT3
              ;; suites' rows above (QT3-RUN-CASES; decision of 2026-11-28). Before
              ;; qt-skips-itemised, which judges its skip
              (push (run-suite-fn "qt4-31-band"
                      (lambda ()
                        (load (merge-pathnames "test/gate-40.lisp"
                                               (asdf:system-source-directory :cl-xml-vocabularies)))
                        (%booked (lambda ()
                                   (funcall (find-symbol "RUN-QT4-31-BAND" "CL-XML-VOCABULARIES/TEST")
                                            :qt3-run (qt3-run-cases))))))
                    results)
              ;; Every skip the QT runners count, itemised (decision of 2026-11-27,
              ;; internal record of 2026-11-27): each of qt3-implemented, qt3-xquery-band-booked
              ;; and qt4-gate's result skip against the <case> records its
              ;; stream wrote as skipped, refused or excluded — here, after
              ;; the last of the three
              (push (run-suite-fn "qt-skips-itemised" #'skip-itemisation-verdict)
                    results)
              ;; …and what those skips decline, per corpus: the tracked table
              ;; docs/declined-features.md against this gate's rows, every
              ;; corpus it ran (tools/declined-features.lisp; internal record of 2026-11-27 (c)).
              ;; Loaded inside the suite: a load failure is a red suite
              (push (run-suite-fn "declined-features"
                      (lambda ()
                        (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
                          (unless (find-package "DECLINED-FEATURES")
                            (load (merge-pathnames "tools/declined-features.lisp" root)))
                          (funcall (find-symbol "CHECK" "DECLINED-FEATURES")
                                   *gate-case-rows*
                                   (merge-pathnames "docs/declined-features.md" root)))))
                    results)
              ;; Which cases apply at all: named cases pinned to their
              ;; QT3-CASE-APPLICABILITY answer (*QT3-APPLICABILITY-PINS*,
              ;; 2026-10-08) — the dependency `satisfied' attribute and the
              ;; XQuery-only route decided last.
              (let ((pins (find-symbol "RUN-QT3-APPLICABILITY-PINS" "CL-XML-VOCABULARIES/TEST")))
                (when (and pins (fboundp pins))
                  (push (run-suite-fn "qt3-applicability-pins" pins) results))))))))
    ;; ---- The static check's certain errors, harvested (internal record of 2026-11-06 S2) ----
    ;;
    ;; internal record of 2026-11-05 S5's differential, without a pass of its own: the corpus
    ;; suites above (xslt30-conformance, xslt30-ceilings, xslt40-gate,
    ;; qt3-implemented, qt4-gate) ran under %HARVESTING, so every certain
    ;; error the engine's check raised in a case's own expression is in the
    ;; image; this compares them with test/static-argument-certain-errors.tsv
    ;; — a row new or lost red. HERE, after the last corpus suite, and in
    ;; data/gate-shards.sexp's qt3 block beside cause-classes, which judges
    ;; that block's records the same way. A tracked row whose corpus or set
    ;; did not run in this image (no :include-qt3, a shard without the
    ;; corpus) is SKIPPED, counted by corpus, never lost. Until internal record of 2026-11-06 S2
    ;; it re-parsed the four corpora: ~290 s on the x86-64 Intel Mac.
    (let ((differential (and (find-package "STATIC-ARG-PROBE")
                             (find-symbol "CHECK-DIFFERENTIAL" "STATIC-ARG-PROBE"))))
      (when differential
        (push (run-suite-fn "static-argument-differential"
                (lambda () (funcall differential)))
              results)))
    ;; ---- QT3 gap anchors: the ledgers' join to the tracked documents ----
    ;;
    ;; HERE, after the three ledger suites, because it needs the same
    ;; ledgers loaded and it is about the same objects: those suites ask
    ;; whether a declaration is still EARNED, this one asks what the
    ;; declaration POINTS AT. Wired at the point where both questions
    ;; can be asked of one loaded corpus.
    ;;
    ;; Ten checks — see tools/qt3-gap-anchors.lisp. Two of them run
    ;; backwards (a declared unanchorable identifier that becomes
    ;; anchorable FAILS), which is the direction a ratchet cannot see on
    ;; its own.
    (let ((ga (merge-pathnames "tools/qt3-gap-anchors.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file ga)
        (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
          (error () nil))
        (handler-case (load ga) (error () nil))
        (let ((checker (and (find-package "QT3-GAP-ANCHORS")
                            (find-symbol "CHECK" "QT3-GAP-ANCHORS"))))
          (if checker
              (push (run-suite-fn "qt3-gap-anchors"
                      (lambda ()
                        (multiple-value-bind (p f s) (funcall checker :verbose nil)
                          (values p f s))))
                    results)
              ;; Not silently absent: a file that will not load takes its
              ;; checks out of the gate while STATUS stays green, which
              ;; this gate has shipped once already.
              (format t "~&  [skip qt3-gap-anchors — tools/qt3-gap-anchors.lisp did not load]~%")))))
    ;; ---- cause classes: every booked, skipped or excluded entry classed ----
    ;;
    ;; HERE, after every corpus suite, because half of it reads what they
    ;; ran: each non-pass record the results stream wrote was classed as its
    ;; suite closed, and one nothing classed is red here (afl-tog T2,
    ;; 2026-10-22, test/cause-classes.lisp). The other half is static: every
    ;; booking table, ceiling, declined feature and exclusion has a class.
    (let ((runner (find-symbol "RUN-CAUSE-CLASSES" "CL-XML-VOCABULARIES/TEST")))
      (when (and runner (fboundp runner))
        (push (run-suite-fn "cause-classes" runner) results)))
    ;; ---- the case register: every non-pass record against its row ----
    ;;
    ;; HERE, after every corpus suite but the XSLT 3.0 two (their own
    ;; `case-register-xslt30', in their block): each record a suite wrote
    ;; that is not a plain pass, against its registered outcome, code,
    ;; wrong-value digest and reason (test/case-register.lisp; internal record of 2026-11-29,
    ;; decision of 2026-11-29). A booking names which cases fail and a ceiling how
    ;; many skip; this is what registers HOW.
    (push (run-suite-fn "case-register" (lambda () (%case-register-verdict :xslt30 nil)))
          results)
    ;; ---- CRAP: complexity rule table + ratchet ----
    ;; LAST ON PURPOSE. Both read src/ with the CL reader, so what they
    ;; can see depends on which packages exist — which grows as earlier
    ;; suites load their systems. Run mid-gate the ratchet reached 213
    ;; of 229 files; run here, after everything has loaded, it reaches
    ;; 216, and 216 is what the ledger was measured over. A ratchet
    ;; whose reach depends on where it sits in the run is one that
    ;; silently stops watching things when suite order changes.
    ;; ---- CRAP metric: the rule table, pinned ----
    ;; tools/crap.lisp scores change risk as CC^2 (1-cov)^3 + CC. Its
    ;; complexity walker is a rule table over CL's conditional forms,
    ;; and the table IS the metric: its first version dropped every
    ;; AND/OR/IF inside a LET binding value and produced an entirely
    ;; plausible distribution. The self-test is hand-counted forms;
    ;; the coverage half is a cold instrumented run and is not gated.
    (let ((cr (merge-pathnames "tools/crap.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file cr)
        ;; A load failure is a FAILED SUITE, not a skipped one. The
        ;; sibling blocks above swallow the error and simply find no
        ;; runner — which for a guard means a syntax error in the tool
        ;; turns the gate GREEN by removing the suite. A ratchet that
        ;; can be silenced by breaking its own file is not a ratchet.
        (handler-case (load cr)
          (error (e)
            (push (run-suite-fn "crap-load"
                    (lambda ()
                      (format t "~&  tools/crap.lisp failed to load: ~A~%" e)
                      (values 0 1)))
                  results)))
        (let ((runner (and (find-package "CRAP")
                           (find-symbol "SELF-TEST" "CRAP"))))
          (when (and runner (fboundp runner))
            (push (run-suite-fn "crap-rule-table"
                    (lambda ()
                      (multiple-value-bind (p f)
                          (funcall runner :stream (make-broadcast-stream))
                        (values p f))))
                  results)))
        ;; The complexity RATCHET. Only this half of CRAP can live in
        ;; the gate: the other half needs per-function coverage, which
        ;; needs an instrumented run of a workload, and the workload is
        ;; run-all — so it is checked at the end of
        ;; (crap:collect-coverage) instead. No function may cross CC 20
        ;; unaccepted, and no accepted function may grow.
        (let ((ratchet (and (find-package "CRAP")
                            (find-symbol "CC-RATCHET" "CRAP"))))
          (when (and ratchet (fboundp ratchet))
            (push (run-suite-fn "crap-cc-ratchet"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall ratchet)
                        (values p f))))
                  results)))
        ;; The ledger's EMITTER holds its fixpoint (internal record of 2026-11-10, decision
        ;; 167): emitted twice into a temp copy, each equal to the
        ;; committed ledger outside its provenance. Its own suite, not a
        ;; check inside the ratchet: the ratchet's count is its rows (81
        ;; passes, 81 functions), and a red here is the generator's, not
        ;; the code's. Here because only this image emits the committed
        ;; rows: every system loaded, as the ratchet needs.
        (let ((fixpoint (and (find-package "CRAP")
                             (find-symbol "CC-LEDGER-FIXPOINT" "CRAP"))))
          (when (and fixpoint (fboundp fixpoint))
            (push (run-suite-fn "crap-cc-fixpoint"
                    (lambda ()
                      (multiple-value-bind (p f) (funcall fixpoint)
                        (values p f))))
                  results)))))
    ;; ---- the form partial-validation differentials (:INCLUDE-QT3) ----
    ;; internal record of 2026-11-09 (review G6, David's decision of 2026-11-09): XSD:PARTIAL-VALIDATE
    ;; against the tree validators over the corpora
    ;; (tools/partial-validation-differential.lisp, P3) and XSD:REJUDGE after
    ;; seeded edits against PARTIAL-VALIDATE afresh
    ;; (tools/partial-rejudge-differential.lisp, P4), each with a control
    ;; that must disagree. Measured cold 2026-11-09: 3.4 s and 0.3 s. On the
    ;; QT3 tier because the first re-runs QT3 sets; after every corpus suite
    ;; and its ceilings, so nothing it runs again is recorded twice. The
    ;; first in a CHILD (internal record of 2026-11-09 S4): it re-runs xsd-test's fixtures,
    ;; which cannot define their vocabularies twice in one image.
    (when include-qt3
      (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
        (flet ((tool (file package)
                 (unless (find-package package) (load (merge-pathnames file root)))))
          (push (run-suite-fn "partial-validation-differential"
                  #'partial-validation-differential-suite)
                results)
          (push (run-suite-fn "partial-rejudge-differential"
                  (lambda ()
                    (tool "tools/partial-rejudge-differential.lisp" "PARTIAL-REJUDGE-DIFFERENTIAL")
                    (multiple-value-bind (disagreements control)
                        (funcall (find-symbol "RUN" "PARTIAL-REJUDGE-DIFFERENTIAL"))
                      (%differential-verdict "partial-rejudge-differential" disagreements control))))
                results))))
    ;; ---- the advisory cap (internal record of 2026-11-09, review G8; +ADVISORY-CAP+) ----
    ;; ---- Every run-time name lookup resolves (internal record of 2026-12-04, decision of 2026-12-04) ----
    ;; tools/name-lookups.lisp: every find-symbol, intern, symbol-function …
    ;; of src/ and of the contrib systems the gate loads, found by the code
    ;; DOM and resolved in the image the gate has loaded by now — late, so
    ;; it is the gate's: a file no loaded system compiles is listed, not
    ;; resolved, and a target in an optional system is checked when that
    ;; system is loaded. It loads no system itself: loading the gate's others
    ;; here reloaded sixteen loaded ones (XR1, internal record of 2026-12-04 S2). The file is
    ;; loaded INSIDE the runner: a load that fails is this suite's failure,
    ;; never its absence.
    (let ((nl (merge-pathnames "tools/name-lookups.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (push (run-suite-fn "name-lookups-resolve"
              (lambda ()
                (load nl)
                (funcall (find-symbol "CHECK" "NAME-LOOKUPS"))))
            results))
    ;; The consing and skip ratchets' tighten lines, registered as they
    ;; print (NOTE-ADVISORY), counted against a cap that only falls.
    (let ((sym (and (find-package "CL-XML-VOCABULARIES/TEST")
                    (find-symbol "*ADVISORIES*" "CL-XML-VOCABULARIES/TEST"))))
      (when sym
        (push (run-suite-fn "advisory-cap"
                (lambda () (judge-advisory-cap (symbol-value sym))))
              results)))
    ;; ---- the suite roster: a run whose suite set shrank is refused ----
    ;; (tools/gate-roster.lisp, data/gate-roster.sexp; narrative
    ;; gate-roster-2026-10). A runner found by name and guarded against
    ;; NIL drops its suite silently; this names each one missing. Its own
    ;; file or runner missing is a FAILURE here, never a vanished suite.
    (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
      (when (ignore-errors (load (merge-pathnames "tools/gate-roster.lisp" root))
                           (load (merge-pathnames "test/gate-roster-tests.lisp" root)))
        (let ((runner (find-symbol "RUN" "GATE-ROSTER-TESTS")))
          (when runner
            (push (run-suite-fn "gate-roster-cells" runner) results)))))
    ;; The shard table's guard (tools/gate-shards.lisp): every roster suite
    ;; in exactly one block, every block in exactly one shard of each plan.
    ;; Asked of the WHOLE roster, conditions and all, so a suite added to
    ;; the gate cannot fall between the shards.
    (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
           (gs (merge-pathnames "tools/gate-shards.lisp" root))
           (gr (merge-pathnames "tools/gate-roster.lisp" root)))
      (when (and (probe-file gs) (probe-file gr))
        (push (run-suite-fn "gate-shards"
                (lambda ()
                  (load gs) (load gr)
                  (funcall (find-symbol "CHECK-PARTITION" "CL-XML-VOCABULARIES/GATE-SHARDS")
                           root
                           (remove "suite-roster"
                                   (mapcar #'car (funcall (find-symbol "READ-ROSTER" "CL-XML-VOCABULARIES/GATE-ROSTER") root))
                                   :test #'string=))))
              results)))
    ;; ---- no optional extension left on (internal record of 2026-12-07, decision of 2026-12-07) ----
    ;; After the last suite that can load one: every key of
    ;; EVAL::+OPTIONAL-EXTENSIONS+ off (OPTIONAL-EXTENSIONS-OFF-SUITE), so
    ;; the next dependency edge like scxml -> xquery-update is caught
    ;; wherever its entry sits in this order.
    (push (run-suite-fn "optional-extensions-off" #'optional-extensions-off-suite) results)
    ;; ---- the reload census (internal record of 2026-11-13, decision of 2026-11-12) ----
    ;; Red when any system this image had loaded was loaded again from the
    ;; first suite on (NOTE-SYSTEM-RELOADS at every outermost suite's start
    ;; and end): last but the roster, so every suite before it is counted.
    (push (run-suite-fn "system-reloads" #'system-reloads-suite) results)
    (push (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
                 (gr (merge-pathnames "tools/gate-roster.lisp" root))
                 (report (and (probe-file gr) (ignore-errors (load gr))
                              (find-symbol "REPORT" "CL-XML-VOCABULARIES/GATE-ROSTER"))))
            (if report
                (run-suite-fn "suite-roster"
                  (lambda ()
                    (funcall report (mapcar #'car results) root
                             (list :include-qt3 include-qt3 :include-graph-differential include-graph-differential
                                   :include-swift include-swift :include-rust include-rust))))
                (progn (format t "~&  suite-roster: tools/gate-roster.lisp did not load~%")
                       (list "suite-roster" 0 1 nil))))
          results)
    ;; ---- A label asked for and not reported FAILS (internal record of 2026-11-21) ----
    ;; internal record of 2026-11-20's R3 (decision of 2026-11-15): a guarded load swallowed
    ;; spec-rule-conformance's error, nothing pushed its label, and the shard
    ;; — which runs no roster — read TOTAL 0 / 0, GREEN. A shard is asked for
    ;; its labels the roster expects under this run's keys (%ASKED-LABELS);
    ;; each with no entry is pushed here as a failure, named with what was
    ;; swallowed. A full run's roster (suite-roster, above) fails it already:
    ;; there it is only named. A roster that cannot be read asks for every
    ;; shard label but the pseudo-suites, conditions unknown.
    (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
           (gr (merge-pathnames "tools/gate-roster.lisp" root))
           (package (and (probe-file gr) (ignore-errors (load gr))
                         (find-package "CL-XML-VOCABULARIES/GATE-ROSTER")))
           (pseudo (let ((s (and package (find-symbol "+PSEUDO-SUITES+" package))))
                     (if (and s (boundp s)) (symbol-value s) '("crap-load" "suite-roster"))))
           (roster (let ((read (and package (find-symbol "READ-ROSTER" package))))
                     (and read (ignore-errors (funcall read root)))))
           (asked (%asked-labels *shard-labels* roster
                                 (list :include-qt3 include-qt3
                                       :include-graph-differential include-graph-differential
                                       :include-swift include-swift :include-rust include-rust)
                                 pseudo)))
      (unless roster
        (format t "~&  [unreported labels: ~a did not read — every shard label asked for]~%" gr))
      ;; ---- A suite that ran on a failed load of its own file FAILS ----
      ;; (internal record of 2026-12-04, decision of 2026-12-04): its CHECK was there from before the
      ;; error or from an earlier load, so it neither failed nor went
      ;; missing. Asked BEFORE the missing labels' rows are pushed: those
      ;; did not run, and their row is their one failure.
      (setf results (fail-stale-loads results))
      (dolist (entry (report-unreported asked results :shard (and *shard-labels* shard)))
        (push entry results)))
    ;; ---- A shard keeps its own suites only ----
    ;; Skipped labels came back as (LABEL :NOT-THIS-SHARD); a fallback entry
    ;; pushed without RUN-SUITE-FN (a suite that could not load) is kept only
    ;; when its label is this shard's, so it is counted exactly once overall.
    (when *shard-labels*
      (setf results (remove-if-not (lambda (e) (member (car e) *shard-labels* :test #'string=))
                                   results))
      (setf results (remove :not-this-shard results :key #'second)))
    ;; ---- A blocking gate counts no land-time suite (internal record of 2026-11-18) ----
    (when *land-time-labels*
      (setf results (%keep-gate-entries results))
      (format t "~&  LAND-TIME: ~D process-artefact suites left to landing, unrun and ~
                 out of TOTAL (run-all :shard :land.process; tools/land-shard.sh)~%"
              (length *land-time-labels*)))
    ;; ---- Summarise ----
    (format t "~%---- Per-suite results ----~%")
    (dolist (entry (nreverse results))
      (results-summary-entry entry)
      (multiple-value-bind (p f s b) (summarise-suite entry)
        (incf total-pass p) (incf total-fail f) (incf total-skip s) (incf total-booked b)))
    (report-cost-profile)
    (report-retained-growth)
    (format t "~%========================================~%")
    ;; BOOKED apart from pass (internal record of 2026-11-09, review H2): the failures a booking
    ;; accounts for. pass + booked is what TOTAL's pass was until 2026-11-09;
    ;; the ledger's pass column keeps that sum (tools/play-worktree.sh).
    (format t "  TOTAL: pass ~D, fail ~D~@[, skip ~D~]~@[, booked ~D~]~%"
            total-pass total-fail
            (when (plusp total-skip) total-skip)
            (when (plusp total-booked) total-booked))
    ;; the lower limit on engine gaps: this gate's outcomes and the latest
    ;; complement pass (afl-tog T6); a ledger column, so it has a trend
    (report-lower-limit)
    (let ((heap (sb-ext:dynamic-space-size)))
      (multiple-value-bind (peak samples peak-suite) (stop-peak-sampler)
        (when peak
          (multiple-value-bind (percent warned) (report-peak peak heap)
            (report-peak-suite peak-suite)
            (multiple-value-bind (peak-mb heap-mb) (peak-figures peak heap)
              (%gate-results "PEAK" peak-mb heap-mb percent
                             :samples samples :interval +peak-sample-seconds+
                             :warning warned))))))
    (format t "  STATUS: ~A~%"
            (if (zerop total-fail) "GREEN" "RED"))
    (format t "========================================~%")
    ;; ---- Boundary map status line (make the membranes visible) ----
    (let ((bm (merge-pathnames "tools/boundary-map.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (when (probe-file bm)
        (handler-case
            (progn (load bm)
                   (format t "  ~A~%"
                           (funcall (find-symbol "STATUS-LINE" "BOUNDARY-MAP"))))
          (error () nil))))
    (format t "~%")
    (values total-pass total-fail total-skip total-booked)))

;;; No auto-run form, deliberately. SBCL strips processed toplevel
;;; options from sb-ext:*posix-argv* (only argv[0] survives), so a
;;; loaded file cannot detect script/non-interactive invocation —
;;; the previous guard here keyed on argv contents and could never
;;; fire. Run explicitly per the usage header.
;;;
;;; That silence is exactly what let two gate "runs" happen with
;;; nothing behind them (2026-09-04, xsd-11-1-acquisition): `sbcl
;;; --load tools/verify-everything.lisp` alone defines RUN-ALL and
;;; exits 0 with only the SBCL banner in the log. Print an unmissable
;;; line at the end of LOAD itself, so that log reads as what it is
;;; rather than as a quiet success.
(format *standard-output*
        "~&[verify-everything: LOADED, NOT RUN — evaluate ~
         (cl-xml-vocabularies/verify:run-all :include-qt3 t); a gate ~
         log without a TOTAL: line ran nothing]~%")
(finish-output *standard-output*)
