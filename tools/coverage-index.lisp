;;;; coverage-index.lisp — which conformance sets EXECUTE a function.
;;;;
;;;; THE GAP THIS CLOSES, named in tools/crap.lisp's own preamble:
;;;;
;;;;   "select-tests says which conformance sets a change can REACH
;;;;    by name — not whether those sets execute a line of it."
;;;;
;;;; select-tests answers by NAMING (QT3 names its sets after the
;;;; functions they test, XSLT30TS after instructions), which is
;;;; derived, cheap and deliberately over-selecting. crap answers
;;;; WHETHER a definition is covered, from one gate run. Neither
;;;; answers WHICH SETS cover it — the join that makes "what do the
;;;; tests pin about this function?" a question with an answer, and
;;;; makes targeted mutation testing affordable (perturb F, run only
;;;; the sets that execute it, instead of the whole gate).
;;;;
;;;; THE LADDER. name-reach (select-tests) -> execution-reach (here)
;;;; -> semantic pinning (mutation, which this makes cheap). Each rung
;;;; over-approximates the one above it: a set that cannot reach F by
;;;; name cannot execute it; a set that does not execute F cannot pin
;;;; it. Over-selection is the safe direction, and is select-tests'
;;;; standing rule.
;;;;
;;;; HOW IT WORKS, and the five facts it rests on — all MEASURED
;;;; 2026-09-21 in the MCP image against a five-form throwaway file,
;;;; not recalled. Re-run `self-test` to re-establish them.
;;;;
;;;;   1. (sb-cover:save-coverage) returns one entry per instrumented
;;;;      file, shaped (NAMESTRING #(records) . #*bits) — a dotted
;;;;      pair whose cadr is a simple-vector of record paths and whose
;;;;      cddr is a simple-bit-vector of the same length. LENGTH on
;;;;      the cdr signals; that is the shape telling you so.
;;;;
;;;;   2. Each record path's LAST element is the top-level-form index.
;;;;      This is crap.lisp's trick and this file inherits it whole,
;;;;      including its refusal: a file whose TLF indices crap cannot
;;;;      confirm is :UNJOINABLE, listed and never attributed.
;;;;
;;;;   3. SNAPSHOTS ARE COPIES. A snapshot taken before a
;;;;      reset-coverage still reads the same bits afterwards. Without
;;;;      this the whole design is unsound, because every per-set
;;;;      snapshot would be retroactively zeroed by the next set's
;;;;      reset. Checked explicitly rather than assumed.
;;;;
;;;;   4. reset + save round trip: ~1 microsecond on one small file.
;;;;      The per-set cost scales with instrumented RECORD count, not
;;;;      with test count, so it is paid ~1000 times (once per set)
;;;;      and not 310,000 times (once per case).
;;;;
;;;;   5. (restore-coverage A) then (merge-coverage B) reproduces the
;;;;      union BIT-IDENTICALLY to what an uninterrupted run would
;;;;      have recorded. THIS IS WHAT MAKES THE INDEX FREE: the
;;;;      per-set resets are undone at the end, so crap's own artifact
;;;;      comes out exactly as it would have without this file.
;;;;
;;;; WHY IT ADVISES RATHER THAN EDITS THE DRIVERS. The two per-set
;;;; entry points (`run-qt3-test-set`, `run-xslt30-test-set`) made no
;;;; agreement to be observed, which is precisely the case
;;;; tools/advice.lisp exists for. Editing them would put coverage
;;;; bookkeeping in the conformance drivers, where it would be read by
;;;; everyone who ever debugs a test failure and maintained by anyone
;;;; who touches the drivers. This file is additive and removable:
;;;; nothing in test/ knows it exists.
;;;;
;;;; WHY IT DOES NOT DUPLICATE collect-coverage. crap's cold-load
;;;; machinery — the private fasl cache, the :around method that
;;;; scopes instrumentation by component, keeping *instrumenting* on
;;;; through the workload — is careful and was expensive to get right.
;;;; `collect-coverage` already accepts a raw form as its workload
;;;; ("(if (consp workload) workload"), so this file supplies a form
;;;; and inherits all of it.
;;;;
;;;; Usage (COLD — instrumentation means recompiling, and recompiling
;;;; warm is the defstruct-layout hazard CLAUDE.md refuses):
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;     --eval '(load "tools/crap.lisp")' \
;;;;     --eval '(load "tools/coverage-index.lisp")' \
;;;;     --eval '(coverage-index:collect)'
;;;;
;;;; Then, in any image (the artifact is plain data):
;;;;
;;;;   (coverage-index:pins "ATOMIZE")        ; -> sets that execute it
;;;;   (coverage-index:reaches "fn/abs")      ; -> definitions it runs
;;;;   (coverage-index:report)                ; -> the unpinned list

(defpackage #:coverage-index
  (:use #:cl)
  (:nicknames #:covidx)
  (:export #:collect #:pins #:reaches #:report #:self-test
           #:*default-artifact* #:*set-entry-points*
           #:load-index #:index-sets #:index-files
           #:run-gate-with-attribution))

(in-package #:coverage-index)

(defparameter *default-artifact* "coverage-index.sexp"
  "Written beside crap-data.sexp, at the project root.")

(defparameter *set-entry-points*
  '(("CL-XML-VOCABULARIES/TEST" "RUN-QT3-TEST-SET"    :qt3    :path)
    ("CL-XML-VOCABULARIES/TEST" "RUN-XSLT30-TEST-SET" :xslt30 :name))
  "(PACKAGE FUNCTION CORPUS ARG-KIND) per per-set entry point.

   ARG-KIND says how to name the set from the first argument: :PATH
   takes the file's basename (QT3 passes a test-set file path), :NAME
   takes it verbatim (XSLT30TS passes the set name).

   THE PACKAGE IS LOOKED UP AT CALL TIME, never at load time, so this
   file loads into a bare SBCL where the drivers do not exist — the
   SYM pattern tools/spec-queries.lisp uses for the same reason. An
   entry whose package or function is absent is SKIPPED AND REPORTED,
   never silently dropped: a corpus that stopped being attributed
   because someone renamed its driver is exactly the kind of quiet
   narrowing select-tests' rule 1 is about.")

;;; ------------------------------------------------------------------
;;; Collection state
;;; ------------------------------------------------------------------

(defvar *sets* nil
  "Reversed list of (NAME . TLF-ALIST) for sets seen so far, where
   TLF-ALIST is ((namestring . (tlf ...)) ...).")

(defvar *snapshots* nil
  "Reversed list of raw save-coverage results, kept so the union can
   be restored at the end (fact 5). Held rather than merged eagerly
   because merging is destructive of the live map and the live map is
   what the NEXT set is about to reset.")

(defvar *depth* 0
  "Re-entrancy guard. A set function that calls another (or itself)
   must not reset mid-flight; only the OUTERMOST call attributes.
   Without this a nested call's reset would silently discard its
   caller's coverage and attribute it to the inner set.")

(defvar *skipped* nil "Entry points that were absent, for the report.")

(defun sym (package name)
  "The function named NAME in PACKAGE, or NIL if either is absent."
  (let ((p (find-package package)))
    (when p
      (multiple-value-bind (s status) (find-symbol name p)
        (when (and s status (fboundp s)) s)))))

(defun sym-value (package name)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun set-name-from-arg (corpus arg-kind arg)
  (let ((base (ecase arg-kind
                (:name (princ-to-string arg))
                (:path (pathname-name (pathname arg))))))
    (format nil "~(~A~):~A" corpus base)))

;;; ------------------------------------------------------------------
;;; The rollup: bits -> touched top-level forms
;;; ------------------------------------------------------------------

(defun touched-tlfs (snapshot)
  "SNAPSHOT (a save-coverage result) rolled up to ((namestring . (tlf
   ...)) ...), keeping only files with at least one hit.

   Fact 2 is the whole of this function: the TLF index is the LAST
   element of a record's path, so a rollup is a filter and there are
   no line maps anywhere in this file."
  (let ((out '()))
    (dolist (entry snapshot (nreverse out))
      (let* ((path (car entry))
             (records (cadr entry))
             (bits (cddr entry)))
        (when (and (vectorp records) (bit-vector-p bits)
                   (= (length records) (length bits)))
          (let ((tlfs '()))
            (dotimes (i (length bits))
              (when (= 1 (sbit bits i))
                (let ((tlf (car (last (aref records i)))))
                  (when (integerp tlf) (pushnew tlf tlfs)))))
            (when tlfs (push (cons path (sort tlfs #'<)) out))))))))

;;; ------------------------------------------------------------------
;;; Advice, and why it must be SELF-HEALING
;;; ------------------------------------------------------------------
;;;
;;; MEASURED 2026-09-21, after a full instrumented run produced 234 QT3
;;; sets and ZERO XSLT30 sets. tools/verify-everything.lisp:1621 does
;;;
;;;     (handler-case (load driver) (error () nil))
;;;
;;; on test/xslt30-driver.lisp AS A SOURCE FILE, immediately before the
;;; two XSLT30 stages. That re-evaluates every DEFUN in the file, so a
;;; one-shot (setf fdefinition) installed before RUN-ALL is silently
;;; discarded — for THAT DRIVER ONLY, which is exactly why QT3 survived
;;; and XSLT30 did not.
;;;
;;; TWO THINGS MADE THIS EXPENSIVE TO FIND, and both are warnings for
;;; anyone advising anything in this gate:
;;;
;;;   - A `load` of an already-compiled file leaves NO "compiling file"
;;;     line, so nothing in the gate log says the redefinition happened.
;;;   - The run completed, green, with a well-formed artifact. Half the
;;;     corpus was missing and no guard fired, because the guard asked
;;;     whether the entry points EXISTED. They did. They were simply
;;;     never called. Existence is not use.
;;;
;;; The diagnosis finally came from the same reload hitting a DIFFERENT
;;; special: a PROGV binding of *XSLT30-CEILING-SETS* to two sets came
;;; back as all 199, because DEFPARAMETER re-ran inside the extent.
;;;
;;; So: advice is re-asserted at every suite boundary, through
;;; RUN-SUITE-FN — which lives in verify-everything (loaded once by
;;; crap::load-tool, never reloaded) and is called once per suite,
;;; AFTER that load. And FIRING COUNTS are kept, so an entry point that
;;; is advised but never called is reported rather than assumed well.

(defparameter *excluded-suites*
  '("qt3-consing-ceilings" "xslt30-consing-ceilings" "perf-ratchet")
  "Suite labels skipped while collecting coverage, by RUN-SUITE-FN label.

   THESE CANNOT PASS UNDER INSTRUMENTATION, and reporting them as
   failures every run trains the reader to ignore the failure count —
   which is the only number that would show a REAL regression.

   MEASURED on the first full instrumented run, 2026-09-21:
   `qt3-consing-ceilings` 125 fail, `perf-ratchet` 4 fail, together
   the whole of that run's 129. The consing log says why in its own
   words — `fn/abs.xml consed 25.0 MB, ceiling 6.0 MB — REGRESSION`,
   and the same 21-25 MB against ceilings of 2-11 MB for every set.
   Coverage allocates a record per branch; crap's own header measures
   instrumented fasls 12-26% slower. An allocation ceiling and a
   timing ratchet are measuring the instrumentation, not the engine.

   NOT the same as deleting them: they are the gate's job and the gate
   still runs them uninstrumented. This only removes them from the
   COVERAGE workload. `perf-ratchet-guard` is deliberately NOT here —
   it checks the ratchet's discipline rather than timing anything, and
   it passed under instrumentation.

   Rebind to NIL to collect coverage of the ratchets themselves.")

(defvar *excluded* nil "Labels actually skipped, for the report.")

(defvar *state* nil
  "Per entry point: (SYMBOL CORPUS ARG-KIND WRAPPER ORIGINAL). WRAPPER
   is what we last installed; a FDEFINITION that is no longer EQ to it
   means something redefined the function underneath us.")

(defvar *fired* nil "Alist CORPUS -> times the wrapper actually ran.")

(defun note-firing (corpus)
  (let ((cell (assoc corpus *fired*)))
    (if cell (incf (cdr cell)) (push (cons corpus 1) *fired*))))

(defun attributing-wrapper (corpus arg-kind original)
  "ORIGINAL, wrapped so the coverage accrued during one call is
   snapshotted and attributed to the set that call names.

   UNWIND-PROTECT, and the snapshot taken in the CLEANUP: a set that
   signals still executed the lines it executed before signalling, and
   the gate does run sets that fail. Attributing only clean sets would
   bias the index away from exactly the code under repair."
  (lambda (&rest args)
    (if (plusp *depth*)
        (apply original args)                       ; nested: caller owns it
        (let ((name (set-name-from-arg corpus arg-kind (first args)))
              (*depth* 1))
          (note-firing corpus)
          (sb-cover:reset-coverage)
          (unwind-protect (apply original args)
            (let ((snap (sb-cover:save-coverage)))
              (push snap *snapshots*)
              (push (cons name (touched-tlfs snap)) *sets*)))))))

(defun ensure-advice ()
  "Install, or RE-install, the wrapper on every entry point whose
   current fdefinition is not the one we put there. Returns the number
   of (re)installations performed — 0 on the common path.

   Re-capturing ORIGINAL each time is the point: after a reload the
   original is the freshly-loaded definition, and restoring the stale
   one would put a pre-reload function back into a post-reload image."
  (let ((n 0))
    (dolist (spec *set-entry-points* n)
      (destructuring-bind (pkg fn corpus arg-kind) spec
        (let ((s (sym pkg fn)))
          (cond
            ((null s)
             (pushnew (format nil "~A::~A absent" pkg fn) *skipped* :test #'equal))
            (t
             (let* ((entry (assoc s *state*))
                    (current (fdefinition s)))
               (unless (and entry (eq current (fourth entry)))
                 (let ((wrapper (attributing-wrapper corpus arg-kind current)))
                   (setf (fdefinition s) wrapper)
                   (if entry
                       (setf (fourth entry) wrapper (fifth entry) current)
                       (push (list s corpus arg-kind wrapper current) *state*))
                   (incf n)))))))))))

(defun install-advice ()
  "First installation. Returns *STATE*, non-NIL iff anything was advised."
  (ensure-advice)
  *state*)

(defun remove-advice ()
  "Restore each entry point to the definition that was under our
   wrapper — but ONLY where our wrapper is still installed. If
   something redefined it after us, that definition is newer than
   anything we hold and putting ours back would be a regression."
  (dolist (entry *state*)
    (destructuring-bind (s corpus arg-kind wrapper original) entry
      (declare (ignore corpus arg-kind))
      (when (eq (fdefinition s) wrapper)
        (setf (fdefinition s) original)))))

(defun install-reassert-hook ()
  "Advise RUN-SUITE-FN so advice is re-asserted at every suite
   boundary. Returns the restorer, or NIL when the hook is absent (in
   which case a reload mid-run goes undetected and the firing report
   is what catches it)."
  (let ((s (sym "CL-XML-VOCABULARIES/VERIFY" "RUN-SUITE-FN")))
    (when s
      (let ((original (fdefinition s)))
        (setf (fdefinition s)
              (lambda (&rest args)
                ;; Heal first, for EVERY suite: the reload this exists
                ;; to survive happens between suites, not inside one.
                (let ((n (ensure-advice)))
                  (when (plusp n)
                    (format t "~&  [coverage-index: re-asserted advice on ~D entry ~
                               point(s) — something reloaded a driver]~%" n)))
                (let ((label (first args)))
                  (cond
                    ((and (stringp label)
                          (member label *excluded-suites* :test #'string-equal))
                     (pushnew label *excluded* :test #'equal)
                     (format t "~&  [coverage-index: SKIPPING ~A — an allocation/timing ~
                                ratchet cannot pass under instrumentation]~%" label)
                     ;; RUN-SUITE-FN's shape: (LABEL pass fail skip...)
                     (list label 0 0 0))
                    (t (apply original args))))))
        (lambda () (setf (fdefinition s) original))))))

(defun report-firings (stream)
  "Say what actually ran. An entry point that was advised and never
   fired is the failure this whole section exists to surface."
  (when *excluded*
    (format stream "~&  coverage-index: skipped under instrumentation: ~{~A~^, ~}~%"
            (reverse *excluded*)))
  (format stream "~&  coverage-index firings:~{ ~(~A~)=~D~}~%"
          (loop for (c . n) in (reverse *fired*) collect c collect n))
  (let ((silent (loop for entry in *state*
                      for corpus = (second entry)
                      unless (assoc corpus *fired*) collect corpus)))
    (when silent
      (format stream "~&  *** coverage-index: ADVISED BUT NEVER CALLED: ~{~(~A~)~^, ~}~%~
                        ***   Those corpora are UNATTRIBUTED. The usual cause is a~%~
                        ***   `load` of the driver source mid-run (verify-everything~%~
                        ***   does this for xslt30-driver.lisp), which replaces the~%~
                        ***   advised definition. See this file's Advice section.~%"
              silent))
    silent))

;;; ------------------------------------------------------------------
;;; Artifact
;;; ------------------------------------------------------------------

(defun project-root ()
  (or (ignore-errors (funcall (sym "CRAP" "PROJECT-ROOT")))
      *default-pathname-defaults*))

(defun relativise (namestring root)
  "NAMESTRING as a repo-relative path, to match crap's :FILE.

   MEASURED 2026-09-21: crap stores :FILE \"src/archive/classes.lisp\"
   while sb-cover reports the absolute path. Keying the index on the
   absolute form makes every join silently return nothing — a
   confident empty answer, which is the one failure mode select-tests'
   rule 1 exists to forbid. Normalising here, at the single point
   where coverage paths enter the artifact, is why the join is not a
   string-munging exercise at every call site."
  (let ((n (namestring namestring)) (r (namestring root)))
    (if (and (>= (length n) (length r)) (string= r n :end2 (length r)))
        (subseq n (length r))
        n)))

(defun partial-name (out)
  "OUT with a .partial before its type: coverage-index.partial.sexp."
  (let* ((n (namestring out)) (dot (position #\. n :from-end t)))
    (if dot (concatenate 'string (subseq n 0 dot) ".partial" (subseq n dot))
        (concatenate 'string n ".partial"))))

(defun write-index (sets &optional (out *default-artifact*) (complete t))
  "Write the INVERTED index: per file, per TLF, which set ids touched
   it. Inverted because every question asked of this artifact is
   'which sets pin F', and storing it set-major would make that a scan.

   Set ids rather than names: ~1000 sets x ~30,000 definitions is a
   lot of repeated strings, and the names live once in :SETS."
  (let* ((names (map 'vector #'car sets))
         (ids (let ((h (make-hash-table :test #'equal)))
                (loop for n across names for i from 0 do (setf (gethash n h) i))
                h))
         (by-file (make-hash-table :test #'equal)))
    (loop for (name . files) in sets
          for id = (gethash name ids)
          do (loop for (abs . tlfs) in files
                   for path = (relativise abs (project-root))
                   do (let ((tbl (or (gethash path by-file)
                                     (setf (gethash path by-file)
                                           (make-hash-table :test #'eql)))))
                        (dolist (tlf tlfs) (push id (gethash tlf tbl))))))
    (let ((path (merge-pathnames out (project-root))))
      (with-open-file (s path :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
        (let ((*print-readably* nil) (*print-pretty* nil) (*print-length* nil)
              (*print-level* nil) (*print-circle* nil))
          (format s "~&;;;; coverage-index.sexp — generated by tools/coverage-index.lisp.~%")
          (format s ";;;; Which conformance sets EXECUTE each top-level form.~%")
          (format s ";;;; Join to definitions through crap's :DEFS (:TLF is the key).~%")
          (prin1 (list :coverage-index 1
                       :complete (and complete t)
                       :firings (reverse *fired*)
                       :excluded (reverse *excluded*)
                       :universal-time (get-universal-time)
                       :root (namestring (project-root))
                       :set-count (length names)
                       :sets names
                       :files (let ((acc '()))
                                (maphash
                                 (lambda (p tbl)
                                   (let ((rows '()))
                                     (maphash (lambda (tlf idlist)
                                                (push (cons tlf (sort (remove-duplicates idlist) #'<))
                                                      rows))
                                              tbl)
                                     (push (cons p (sort rows #'< :key #'car)) acc)))
                                 by-file)
                                acc))
                 s)
          (terpri s)))
      (format t "~&  coverage-index: ~D sets, ~D files -> ~A~%"
              (length names) (hash-table-count by-file) path)
      path)))

;;; ------------------------------------------------------------------
;;; The workload form crap:collect-coverage runs
;;; ------------------------------------------------------------------

(defun run-gate-with-attribution (&key (include-qt3 t))
  "Run the gate with per-set attribution, then RESTORE THE UNION so
   crap's own save-coverage sees exactly what an uninterrupted run
   would have produced (fact 5).

   THE ORDER OF THE FIRST THREE STEPS IS LOAD-BEARING, and each was
   got wrong first.

   (1) verify-everything.lisp is a SCRIPT, not a system; crap's :gate
   workload loads it before calling RUN-ALL and so must this. Without
   it RUN-ALL is simply not there.

   (2) The test system is loaded EAGERLY here even though RUN-ALL
   would load it anyway, because RUN-ALL loads suites LAZILY
   (`load-suite` -> `asdf:load-system`, one per suite as it reaches
   them). The drivers therefore do not exist at the moment advice
   would be installed, and every lookup would miss — producing a
   complete, well-formed, entirely UNATTRIBUTED index after forty
   minutes. Loading first is what makes the advice findable.

   (3) The PROLOGUE snapshot is taken after both loads, so load-time
   coverage belongs to `prologue:load` rather than to whichever set
   happens to run first.

   INCLUDE-QT3 defaults to T, against RUN-ALL's own default of NIL.
   QT3 is the corpus whose sets are named after the functions they
   test — the entire basis of select-tests — so an index built without
   it would omit exactly the attribution this tool exists to provide."
  (let ((*sets* nil) (*snapshots* nil) (*depth* 0) (*skipped* nil)
        (*state* nil) (*fired* nil) (*excluded* nil) (unhook nil)
        (completed nil))
    (unwind-protect
         (progn
           (funcall (or (sym "CRAP" "LOAD-TOOL")
                        (error "crap not loaded — (load \"tools/crap.lisp\") first."))
                    "verify-everything.lisp")
           (asdf:load-system "cl-xml-vocabularies/test")
           (let ((pro (sb-cover:save-coverage)))
             (push pro *snapshots*)
             (push (cons "prologue:load" (touched-tlfs pro)) *sets*))
           (install-advice)
           (setf unhook (install-reassert-hook))
           ;; Refuse in one second rather than die forty minutes in —
           ;; verify-everything's idiom, and the reason (2) above is a
           ;; paragraph rather than a comment.
           (when (null *state*)
             (error "coverage-index: NO per-set entry point could be advised~
                     ~{~%    ~A~}~%  The index would be complete, well-formed ~
                     and entirely unattributed. Refusing." *skipped*))
           (when *skipped*
             (format t "~&  *** coverage-index: ~D of ~D entry point(s) ABSENT — ~
                        those corpora will be UNATTRIBUTED:~%~{      ~A~%~}"
                     (length *skipped*)
                     (+ (length *state*) (length *skipped*)) *skipped*))
           (funcall (or (sym "CL-XML-VOCABULARIES/VERIFY" "RUN-ALL")
                        (error "RUN-ALL absent after loading verify-everything.lisp."))
                    :include-qt3 include-qt3)
           (setf completed t))
      (when unhook (funcall unhook))
      (remove-advice)
      (report-firings *standard-output*)
      ;; Rebuild the union for crap (fact 5). Order is irrelevant: OR
      ;; is commutative, and merge-coverage is an OR.
      (sb-cover:reset-coverage)
      (let ((snaps (reverse *snapshots*)))
        (when snaps
          (sb-cover:restore-coverage (first snaps))
          (dolist (sn (rest snaps)) (sb-cover:merge-coverage sn))))
      ;; A RUN THAT DIED MUST NOT CLOBBER A GOOD INDEX.
      ;;
      ;; This cleanup runs on every exit, including SIGTERM and a
      ;; workload that signalled — and MEASURED 2026-09-21, by killing
      ;; a run mid-load: it wrote a perfectly well-formed artifact
      ;; holding one set (the prologue) over a good one holding 234.
      ;; Nothing in the file said it was partial. crap keeps
      ;; *workload-error* for the same hazard, "for what now stops
      ;; that being mistaken for" a real artifact; this is that.
      ;;
      ;; So a partial run writes BESIDE the artifact, never over it,
      ;; and both files say which they are.
      (write-index (reverse *sets*)
                   (if completed *default-artifact* (partial-name *default-artifact*))
                   completed))))

(defun check-heap ()
  "crap:check-heap refuses the gate under coverage below 4 GB. It keys
   on the WORKLOAD KEYWORD (:gate / :gate-qt3), and this file passes a
   raw FORM — so that guard computes a requirement of zero and does not
   fire. Re-stating it here rather than relying on it is the whole
   point of the guard: dying forty minutes in with no totals is the
   failure it exists to prevent, and a guard that silently does not run
   is worse than no guard, because the run looks sanctioned.

   MEASURED 2026-09-21: snapshot retention is NOT the reason for the
   ceiling. save-coverage shares the records vector between snapshots
   (checked with EQ) and copies only the bit-vector, so ~1000 per-set
   snapshots cost tens of MB. The 4 GB is crap's: the gate needs 3 GB
   and instrumentation added 25% RSS."
  (let ((need (* 4 1024 1024 1024))
        (have (sb-ext:dynamic-space-size)))
    (when (> need have)
      (format t "~&~%  REFUSING: the gate under coverage needs ~D GB of dynamic ~
                 space; this image has ~,1F GB.~%"
              (round need (* 1024 1024 1024)) (/ have 1024.0 1024 1024))
      (format t "  Run:  sbcl --dynamic-space-size 4096 --non-interactive \\~%")
      (format t "          --load ~~/quicklisp/setup.lisp \\~%")
      (format t "          --load tools/crap.lisp --load tools/coverage-index.lisp \\~%")
      (format t "          --eval '(coverage-index:collect)'~%~%")
      t)))

(defun collect (&key (out *default-artifact*)
                     (crap-out (and (find-package "CRAP")
                                    (symbol-value (sym-value "CRAP" "*DEFAULT-ARTIFACT*")))))
  "STAGE 2a', beside crap:collect-coverage. Cold, instrumented,
   expensive — and it produces BOTH artifacts from ONE run, because
   the union is restored before crap takes its own snapshot."
  (when (check-heap) (return-from collect nil))
  (let ((cc (sym "CRAP" "COLLECT-COVERAGE")))
    (unless cc (error "crap not loaded — (load \"tools/crap.lisp\") first."))
    (let ((*default-artifact* out))
      (apply cc :workload '(coverage-index:run-gate-with-attribution)
             (when crap-out (list :out crap-out))))))


;;; ------------------------------------------------------------------
;;; Query surface
;;; ------------------------------------------------------------------

(defvar *index* nil "Cached parsed artifact.")

(defun load-index (&optional (from *default-artifact*))
  (let ((path (merge-pathnames from (project-root))))
    (with-open-file (s path :if-does-not-exist nil)
      (unless s (error "No coverage index at ~A — run (coverage-index:collect)." path))
      (let* ((*read-eval* nil) (idx (read s)))
        ;; ABSENT and NIL are different answers. An artifact written
        ;; before :COMPLETE existed cannot say either way, and warning
        ;; on it would train the reader to ignore the warning that
        ;; matters — the same reflex the excluded ratchets were
        ;; removed to protect.
        (let ((flag (getf idx :complete :absent)))
          (cond ((eq flag :absent))          ; pre-marker format; say nothing
                ((null flag)
                 (warn "~A is from a run that did NOT complete: ~D set(s). Every ~
                        'covered by nothing' answer from it is meaningless. Re-run ~
                        (coverage-index:collect)." path (length (getf idx :sets))))))
        (setf *index* idx)))))

(defun index-sets (&optional (idx (or *index* (load-index))))
  (getf idx :sets))

(defun index-files (&optional (idx (or *index* (load-index))))
  (getf idx :files))

(defun crap-defs-by-name (name &optional (crap-data "crap-data.sexp"))
  "((namestring . tlf) ...) for definitions called NAME, read out of
   crap's artifact. Case-insensitive on the name, because crap stores
   symbol-names and callers type source case."
  (unless (find-package "CRAP")
    (error "crap-data.sexp holds CRAP:: symbols in its :WORKLOAD-FORM, ~
            so reading it needs that package. (load \"tools/crap.lisp\") ~
            first -- it loads cold, into a bare SBCL, in ~~200 ms."))
  (let ((path (merge-pathnames crap-data (project-root))))
    (with-open-file (s path :if-does-not-exist nil)
      (unless s (error "No crap data at ~A." path))
      (let* ((*read-eval* nil)
             (data (read s))
             (want (string-upcase (string name)))
             (out '()))
        (dolist (f (getf data :files) (nreverse out))
          ;; ONE MISMATCH CONDEMNS THE FILE -- crap's rule, inherited.
          ;; A file whose TLF indices could not be confirmed cannot be
          ;; attributed, and saying so beats answering from it.
          (unless (plusp (or (getf f :mismatched) 0))
            (let ((fpath (getf f :file)))
              (dolist (d (getf f :defs))
                (let* ((full (string (getf d :name)))
                       (bare (let ((sp (position #\Space full)))
                               (if sp (subseq full 0 sp) full))))
                  (when (string-equal want bare)
                    (push (list fpath (getf d :tlf) full) out)))))))))))

(defun pins (name &key (idx (or *index* (load-index))) (crap-data "crap-data.sexp"))
  "The set names that EXECUTE the definition called NAME.

   Joins through crap's artifact, which owns the TLF -> definition
   map and the :UNJOINABLE refusal. A definition in a file crap could
   not verify is reported as such rather than answered: a confident
   empty answer is the failure mode select-tests' rule 1 names."
  (declare (ignorable crap-data))
  (let* ((sets (index-sets idx))
         (defs (crap-defs-by-name name crap-data))
         (hits '()))
    (when (null defs)
      (return-from pins (values nil :no-such-definition)))
    (dolist (d defs)
      (destructuring-bind (path tlf full) d
        (declare (ignorable full))
        (let ((rows (cdr (assoc path (index-files idx) :test #'equal))))
          (dolist (id (cdr (assoc tlf rows)))
            (pushnew (aref sets id) hits :test #'equal)))))
    (values (sort hits #'string<) (if hits :ok :covered-by-nothing))))

(defun reaches (set-name &key (idx (or *index* (load-index))))
  "The (FILE . TLF) pairs SET-NAME executes. The inverse of `pins`."
  (let* ((sets (index-sets idx))
         (id (position set-name sets :test #'equal)))
    (unless id (error "No such set ~S in the index." set-name))
    (let ((out '()))
      (loop for (path . rows) in (index-files idx)
            do (loop for (tlf . ids) in rows
                     when (member id ids) do (push (cons path tlf) out)))
      (nreverse out))))


(defun report (&key (idx (or *index* (load-index))) (limit 40))
  "The list this exists to produce: definitions crap says are COVERED
   but that no NAMED set executes — covered only by the prologue, i.e.
   by loading. Those are the ones where a change is least likely to be
   caught, and where the coverage number is most misleading."
  (let* ((sets (index-sets idx))
         (prologue (position "prologue:load" sets :test #'equal))
         (only-prologue '()))
    (loop for (path . rows) in (index-files idx)
          do (loop for (tlf . ids) in rows
                   when (and prologue (equal ids (list prologue)))
                     do (push (cons path tlf) only-prologue)))
    (format t "~&~%  coverage-index: ~D sets, ~D definitions executed by LOAD ONLY~%"
            (length sets) (length only-prologue))
    (loop for (p . tlf) in only-prologue repeat limit
          do (format t "    ~A  tlf ~D~%" (file-namestring p) tlf))
    only-prologue))

;;; ------------------------------------------------------------------
;;; Self-test — the five facts, re-established rather than trusted
;;; ------------------------------------------------------------------

(defun self-test (&optional (stream *standard-output*))
  "Re-establishes facts 1, 3 and 5 on a throwaway file. Facts 2 and 4
   are crap's and are checked there. Returns T on success.

   These are the facts the design rests on; if SBCL's sb-cover ever
   changes them this file is wrong in a way no artifact would show."
  (require :sb-cover)
  (let* ((tmp (merge-pathnames "covidx-self-test.lisp"
                               (or *default-pathname-defaults* #p"/tmp/")))
         (pass 0) (fail 0))
    (flet ((chk (name ok)
             (if ok (incf pass) (incf fail))
             (format stream "~&    ~:[FAIL~;ok  ~] ~A~%" ok name)))
      (with-open-file (s tmp :direction :output :if-exists :supersede)
        (write-string "(defpackage #:covidx-st (:use #:cl) (:export #:g1 #:g2))
(in-package #:covidx-st)
(defun g1 (x) (if (> x 0) :pos :neg))
(defun g2 (x) (if (null x) :nil :some))
" s))
      (proclaim '(optimize sb-cover:store-coverage-data))
      (let ((fasl (compile-file tmp :verbose nil :print nil)))
        (proclaim '(optimize (sb-cover:store-coverage-data 0)))
        (load fasl))
      (let ((g1 (sym "COVIDX-ST" "G1")) (g2 (sym "COVIDX-ST" "G2")))
        (sb-cover:reset-coverage)
        (funcall g1 5)
        (let* ((a (sb-cover:save-coverage))
               (a-bits (princ-to-string (cddr (first a)))))
          ;; fact 1 — shape
          (chk "fact 1: (namestring #(records) . #*bits)"
               (and (stringp (car (first a)))
                    (simple-vector-p (cadr (first a)))
                    (bit-vector-p (cddr (first a)))
                    (= (length (cadr (first a))) (length (cddr (first a))))))
          (sb-cover:reset-coverage)
          (funcall g2 nil)
          (let ((b (sb-cover:save-coverage)))
            ;; fact 3 — snapshots are copies
            (chk "fact 3: snapshot survives a later reset-coverage"
                 (string= a-bits (princ-to-string (cddr (first a)))))
            ;; fact 5 — restore+merge == uninterrupted run
            (sb-cover:reset-coverage)
            (funcall g1 5) (funcall g2 nil)
            (let ((truth (princ-to-string (cddr (first (sb-cover:save-coverage))))))
              (sb-cover:reset-coverage)
              (sb-cover:restore-coverage a)
              (sb-cover:merge-coverage b)
              (chk "fact 5: restore+merge reproduces the union exactly"
                   (string= truth (princ-to-string
                                   (cddr (first (sb-cover:save-coverage)))))))
            ;; rollup sanity: g1 and g2 land on DIFFERENT tlfs
            (let ((ta (touched-tlfs a)) (tb (touched-tlfs b)))
              (chk "rollup: two functions attribute to different TLFs"
                   (and ta tb (not (equal (cdr (first ta)) (cdr (first tb)))))))))))
    (ignore-errors (delete-file tmp))
    (format stream "~&  coverage-index self-test: ~D pass, ~D fail~%" pass fail)
    (zerop fail)))
