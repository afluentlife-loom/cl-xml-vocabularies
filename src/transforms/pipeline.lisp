;;;; pipeline.lisp — define-pipeline + run-pipeline + run-fix.
;;;;
;;;; A pipeline is an ordered list of fix names. Running a pipeline
;;;; applies each fix in order against the document root. Each fix
;;;; walks the tree, applies its predicate, and dispatches its action
;;;; on every matching cursor.
;;;;
;;;; The pipeline keeps an errata register accumulating per-fix
;;;; results, suitable for non-programmer review.

(in-package #:cl-xml-vocabularies/transforms)

(defstruct pipeline
  "An ordered sequence of fixes plus surrounding metadata."
  name
  description
  fixes  ; list of fix-name symbols, in execution order
  ;; Maximum quiescence passes. Default 1 = single-pass (the historical
  ;; contract: each fix applied once, in order). A pipeline opts into
  ;; run-to-quiescence by declaring :max-passes > 1 in define-pipeline —
  ;; only safe once its fixes are known idempotent (their :where must not
  ;; re-match their own output), so it is per-pipeline, never global.
  (max-passes 1))

(defvar *pipeline-registry* (make-hash-table :test 'eq))

(define-condition undefined-pipeline-error (fix-error)
  ((name :initarg :name :reader undefined-pipeline-name))
  (:report
   (lambda (c stream)
     (format stream "No pipeline named ~S registered."
             (undefined-pipeline-name c)))))

(defun register-pipeline (pipeline)
  (setf (gethash (pipeline-name pipeline) *pipeline-registry*) pipeline)
  pipeline)

(defun find-pipeline (name &key (errorp t))
  (or (gethash name *pipeline-registry*)
      (and errorp (error 'undefined-pipeline-error :name name))))

(defun all-pipelines ()
  (let ((result nil))
    (maphash (lambda (k v) (declare (ignore k)) (push v result))
             *pipeline-registry*)
    result))

(defmacro define-pipeline (name &key description fixes (max-passes 1))
  "Define and register an ordered pipeline of fixes.

   :DESCRIPTION (string) — non-programmer-readable explanation of
   what the pipeline accomplishes overall.

   :FIXES — a list of fix-name symbols, in execution order.

   :MAX-PASSES (integer, default 1) — opt in to run-to-quiescence by
   setting this above 1. Leave it at 1 (single pass) unless every fix
   is idempotent — a fix whose :where re-matches its own output will be
   re-applied each pass and corrupt the document. See run-pipeline.

   Example:

     (define-pipeline volume-3-repair
       :description \"Repair the structural defects in volume 3:
                     outline-level corrections, heading
                     normalisation, misclassification flagging.\"
       :fixes (promote-ldclauseheading-to-outline-3
               normalise-heading-3-text
               flag-ldclause-misclassifications))"
  `(register-pipeline
     (make-pipeline
       :name ',name
       :description ,description
       :fixes ',fixes
       :max-passes ,max-passes)))

;;; -------------------------------------------------------------------
;;; Execution
;;; -------------------------------------------------------------------

(defun run-fix (fix-or-name root &key errata (record-flags t) (pass 0))
  "Apply FIX-OR-NAME to ROOT (a CLOS instance — typically a
   CT_Document). Walks the tree via the navigator; for every
   cursor where the fix's :where predicate is true, calls the
   :action function and records the result.

   :ERRATA — an existing ERRATA struct to accumulate into. When
   NIL, a fresh one is created. Returns the (possibly newly-created)
   errata.

   :RECORD-FLAGS — when NIL, :flag results are still counted but not
   pushed to the errata's flagged register. run-pipeline uses this to
   keep only the final (quiescent) pass's flags.

   :PASS — the quiescence pass index, attributed to any recorded errors.

   Collect-then-mutate: a READ-ONLY walk first collects every matching
   cursor, THEN actions are applied to the collected set. The traversal
   never sees a mutating tree, so no node is skipped or revisited within
   a pass. (An action that structurally relocates *siblings* can still
   stale a later cursor in the batch; actions should mutate at or below
   their own cursor, and the quiescence loop catches any residue on the
   next pass.)

   Sensor honesty: a predicate or action that SIGNALS is recorded in the
   errata's error register — never silently dropped — but aggregated per
   (phase, message) with a count, so one broken predicate over N cursors
   is one entry, not N. The walk continues; one bad cursor must not
   abort the fix.

   Returns: the errata."
  (let* ((fix (etypecase fix-or-name
                (fix fix-or-name)
                (symbol (find-fix fix-or-name))))
         (errata (or errata (make-errata)))
         (pred (fix-where-fn fix))
         (action (fix-action-fn fix))
         (root-cursor (nav:enter root))
         (matches 0)
         (changes 0)
         (flags 0)
         (err-counts (make-hash-table :test 'equal))
         (targets nil))
    ;; Phase 1 — read-only walk: collect matching cursors.
    (nav:descendants-do
      root-cursor
      (lambda (cursor)
        (when (handler-case (funcall pred cursor)
                (error (e)
                  (incf (gethash (cons :predicate (princ-to-string e)) err-counts 0))
                  nil))
          (incf matches)
          (push cursor targets))))
    (setf targets (nreverse targets))
    ;; Phase 2 — apply actions to the collected set.
    (dolist (cursor targets)
      (let ((result (handler-case (funcall action cursor)
                      (error (e)
                        (incf (gethash (cons :action (princ-to-string e)) err-counts 0))
                        nil))))
        (when result
          (cond
            ((and (consp result) (eq (car result) :flag))
             (incf flags)
             (when record-flags
               (errata-record-flag errata (fix-name fix) result)))
            (t
             (incf changes)
             (errata-record-change errata (fix-name fix) result))))))
    ;; Record aggregated errors (one entry per distinct failure this pass).
    (maphash (lambda (phase.msg n)
               (errata-record-error errata (fix-name fix)
                                    (car phase.msg) (cdr phase.msg)
                                    :pass pass :count n))
             err-counts)
    ;; Record per-fix tallies for the summary
    (errata-record-fix-summary
      errata (fix-name fix)
      :matched matches :changed changes :flagged flags)
    errata))

;; Forward reference: run-pipeline's post-validation step calls
;; dry-run-fix, which is defined in the Dry-run section below.
(declaim (ftype function dry-run-fix))

(defun run-pipeline (pipeline-or-name root &key errata max-passes)
  "Apply PIPELINE-OR-NAME's fixes against ROOT and verify the result.

   By default a pipeline runs SINGLE-PASS (each fix once, in order — the
   historical contract). A pipeline opts into run-to-quiescence by
   declaring :MAX-PASSES > 1 in define-pipeline (safe only when its fixes
   are idempotent); the :MAX-PASSES keyword here overrides that per call.
   Quiescence re-runs the whole sequence until a pass makes no further
   changes, so a fix that creates a match for an EARLIER fix is caught on
   a later pass.

   Regardless of pass count, after the run every fix is re-checked
   READ-ONLY and any still-matching counts are recorded as the
   convergence RESIDUAL — the escalation signal (an unrepaired
   invariant, or a flagger awaiting review). The re-check records its own
   predicate errors (phase :post-validation) so the signal is never
   computed through a blind sensor. Convergence STATUS is one of
   :converged (a verifying zero-change pass ran), :single-pass-unverified
   (max-passes 1 and changes were made — not re-verified by design), or
   :not-converged (hit the bound while still changing — a likely
   functional resonance; the loop records and escalates rather than
   spinning). Returns the errata."
  (let* ((pipeline (etypecase pipeline-or-name
                     (pipeline pipeline-or-name)
                     (symbol (find-pipeline pipeline-or-name))))
         (errata (or errata (make-errata
                              :pipeline-name (pipeline-name pipeline))))
         (limit (max 1 (or max-passes (pipeline-max-passes pipeline))))
         (passes 0)
         (converged nil))
    ;; Run to quiescence, bounded by LIMIT (LIMIT 1 = single pass).
    ;; Quiescence is sensed by the navigator's VERSION CELLS — actual
    ;; mutations — not by action return values. Flags are recorded every
    ;; pass, but non-final passes are rolled back, so the review register
    ;; reflects only the settled (final-pass) tree.
    (loop
      (let ((before (nav:versions-snapshot))
            (flag-mark (length (errata-flagged errata))))
        (dolist (fix-name (pipeline-fixes pipeline))
          (run-fix fix-name root :errata errata :pass passes))
        (incf passes)
        (cond
          ((equal before (nav:versions-snapshot))   ; nothing mutated → quiescent
           (setf converged t)
           (return))
          ((>= passes limit)
           (return))
          (t
           ;; Not the final pass: discard the flags it recorded (they
           ;; describe an intermediate, unsettled tree).
           (setf (errata-flagged errata)
                 (nthcdr (- (length (errata-flagged errata)) flag-mark)
                         (errata-flagged errata)))))))
    ;; Collapse per-fix summaries to the latest pass (keeps
    ;; errata-write-lisp's diff format stable across pass counts).
    (setf (errata-fix-summaries errata)
          (let ((seen (make-hash-table :test 'eq)) (out nil))
            (dolist (s (errata-fix-summaries errata) (nreverse out))
              (unless (gethash (car s) seen)
                (setf (gethash (car s) seen) t)
                (push s out)))))
    ;; Post-validation: re-check every fix read-only, recording predicate
    ;; failures rather than failing dark. Split the residual by intent —
    ;; a flagger matching is expected (awaiting review); a repairer still
    ;; matching is a genuine unrepaired violation (escalate). A fix that
    ;; produced flags this run is treated as a flagger even if it never
    ;; declared :intent :flag (backward-compat heuristic).
    (flet ((flagged-this-run-p (fix-name)
             (let ((s (assoc fix-name (errata-fix-summaries errata))))
               (and s (plusp (or (getf (cdr s) :flagged) 0))))))
      (let ((residual
              (loop for fix-name in (pipeline-fixes pipeline)
                    for fix = (find-fix fix-name)
                    for dr = (dry-run-fix fix root
                                          :errata errata :phase :post-validation)
                    when (plusp (getf dr :matched))
                      collect (list fix-name
                                    :matched (getf dr :matched)
                                    :intent (if (or (eq (fix-intent fix) :flag)
                                                    (flagged-this-run-p fix-name))
                                                :flag :repair)))))
        (errata-record-convergence errata
          :status (cond (converged :converged)
                        ((= limit 1) :single-pass-unverified)
                        (t :not-converged))
          :passes passes
          :residual residual)))
    errata))

;;; -------------------------------------------------------------------
;;; Dry-run — count matches without mutating
;;; -------------------------------------------------------------------

(defun dry-run-fix (fix-or-name root &key (sample-size 5) errata (phase :dry-run))
  "Count how many cursors a fix's :where predicate matches against
   ROOT, without applying the action. Returns a plist:

     (:fix NAME :matched N :samples (TEXT...))

   The samples are short text excerpts from the first SAMPLE-SIZE
   matches — useful for non-programmer review (see what would be
   touched before deciding to apply).

   :ERRATA — when supplied, a predicate that SIGNALS is recorded in the
   errata's error register (with PHASE, default :DRY-RUN) rather than
   swallowed. run-pipeline passes an errata with PHASE :POST-VALIDATION
   so the residual (escalation) signal is not computed through a blind
   sensor.

   Per the navigator architecture: read-only, no mutations, no
   version-cell bumps."
  (let* ((fix (etypecase fix-or-name
                (fix fix-or-name)
                (symbol (find-fix fix-or-name))))
         (pred (fix-where-fn fix))
         (root-cursor (nav:enter root))
         (matched 0)
         (samples nil))
    (nav:descendants-do
      root-cursor
      (lambda (cursor)
        (when (handler-case (funcall pred cursor)
                (error (e)
                  (when errata
                    (errata-record-error errata (fix-name fix)
                                         phase (princ-to-string e)))
                  nil))
          (incf matched)
          (when (< (length samples) sample-size)
            (let ((text (nav:text cursor)))
              (when text
                (push (subseq text 0 (min 80 (length text)))
                      samples)))))))
    (list :fix (fix-name fix)
          :description (fix-description fix)
          :affects (fix-affects fix)
          :matched matched
          :samples (reverse samples))))

(defun dry-run-pipeline (pipeline-or-name root &key (sample-size 3))
  "Run dry-run-fix for every fix in the pipeline. Returns a list
   of plists, one per fix, in pipeline order — suitable for
   pretty-printing as a pre-flight report."
  (let ((pipeline (etypecase pipeline-or-name
                    (pipeline pipeline-or-name)
                    (symbol (find-pipeline pipeline-or-name)))))
    (loop for fix-name in (pipeline-fixes pipeline)
          collect (dry-run-fix fix-name root :sample-size sample-size))))
