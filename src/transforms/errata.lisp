;;;; errata.lisp — Errata register: accumulate per-fix results,
;;;;               render to human-readable / Lisp-data formats.
;;;;
;;;; The errata register is the artefact non-programmers consult to
;;;; review what a pipeline run did or proposes to do. Two output
;;;; flavours:
;;;;
;;;;   - SUMMARY (text): a structured human-readable report
;;;;     suitable for printing at the end of a run or sharing with
;;;;     authority for review.
;;;;
;;;;   - LISP DATA: a sexp-encoded record file useful for
;;;;     diff-comparison across pipeline runs and for downstream
;;;;     tools (e.g. dashboards, change-tracking).

(in-package #:cl-xml-vocabularies/transforms)

(defstruct errata
  (pipeline-name nil)
  ;; List of (fix-name . record) pairs, recording every change
  ;; made by an action's mutation.
  (changes nil :type list)
  ;; Flagged-for-review items (for surveys/audits).
  (flagged nil :type list)
  ;; Per-fix summaries: (fix-name :matched N :changed N :flagged N)
  (fix-summaries nil :type list)
  ;; Sensor/actuator failures: (fix-name PHASE message), PHASE ∈
  ;; {:predicate :action}. A closed loop must not fail dark — an
  ;; errored predicate or action is recorded here rather than
  ;; silently treated as "no match / no change".
  (errors nil :type list)
  ;; Convergence record for a run-to-quiescence pipeline run:
  ;; (:passes N :converged BOOL :residual ((fix-name :matched N) ...)).
  ;; RESIDUAL is what still matches after the run — the escalation
  ;; signal (unrepaired violations, or flaggers awaiting review).
  (convergence nil)
  ;; Timestamp / metadata
  (created-at (get-universal-time)))

(defun errata-record-change (errata fix-name record)
  (push (cons fix-name record) (errata-changes errata)))

(defun errata-record-flag (errata fix-name record)
  (push (cons fix-name record) (errata-flagged errata)))

(defun errata-record-fix-summary (errata fix-name &key matched changed flagged)
  (push (list fix-name :matched matched :changed changed :flagged flagged)
        (errata-fix-summaries errata)))

(defun errata-record-error (errata fix-name phase message &key (pass 0) (count 1))
  "Record a sensor/actuator failure. PHASE is :PREDICATE, :ACTION, or
:POST-VALIDATION. COUNT aggregates identical failures within one pass;
PASS attributes it — so one broken predicate over 500 cursors across 12
passes records 12 entries with :count 500, not 6000 duplicates."
  (push (list fix-name phase message :pass pass :count count)
        (errata-errors errata)))

(defun errata-record-convergence (errata &key status passes residual)
  "Record the outcome of a pipeline run. STATUS is :CONVERGED,
:SINGLE-PASS-UNVERIFIED, or :NOT-CONVERGED."
  (setf (errata-convergence errata)
        (list :status status :passes passes :residual residual)))

(defun errata-summary (errata &key (stream *standard-output*))
  "Print a human-readable summary of ERRATA to STREAM. Suitable
   for end-of-run reporting and for sharing with non-programmer
   reviewers."
  (format stream "~%=== Errata Register ===~%")
  (when (errata-pipeline-name errata)
    (format stream "Pipeline: ~A~%" (errata-pipeline-name errata)))
  (multiple-value-bind (sec min hr d m y) (decode-universal-time
                                            (errata-created-at errata))
    (declare (ignore sec))
    (format stream "Run at:   ~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D~%"
            y m d hr min))
  (terpri stream)
  (format stream "Per-fix summary:~%")
  (let ((sums (reverse (errata-fix-summaries errata))))
    (loop for s in sums do
          (destructuring-bind (name &key matched changed flagged) s
            (format stream "  ~A~%" name)
            (format stream "    matched: ~D~@[, changed: ~D~]~@[, flagged: ~D~]~%"
                    matched
                    (and (plusp (or changed 0)) changed)
                    (and (plusp (or flagged 0)) flagged)))))
  (terpri stream)
  (format stream "Total changes: ~D~%" (length (errata-changes errata)))
  (format stream "Total flagged: ~D~%" (length (errata-flagged errata)))
  (when (errata-flagged errata)
    (terpri stream)
    (format stream "Flagged items (sample):~%")
    (loop for entry in (subseq (reverse (errata-flagged errata))
                                0 (min 5 (length (errata-flagged errata))))
          do (let* ((fix-name (car entry))
                    (record (cdr entry))
                    ;; Records have shape (:flag :kind X :recommendation Y
                    ;; :text Z :style W) — leading :flag is a discriminator
                    ;; tag, not a plist key. Drop it before getf.
                    (plist (cdr record))
                    (kind (getf plist :kind))
                    (text (getf plist :text)))
               (format stream "  [~A:~A] ~A~%" fix-name kind
                       (if (and text (> (length text) 80))
                           (concatenate 'string (subseq text 0 80) "…")
                           text)))))
  ;; Sensor/actuator failures — a closed loop surfaces these instead of
  ;; failing dark.
  (when (errata-errors errata)
    (terpri stream)
    (format stream "Errors: ~D (sensor/actuator failures)~%"
            (length (errata-errors errata)))
    (loop for e in (subseq (reverse (errata-errors errata))
                           0 (min 5 (length (errata-errors errata))))
          do (destructuring-bind (fix-name phase message &key pass count) e
               (format stream "  [~A:~A]~@[ ×~D~]~@[ (pass ~D)~] ~A~%"
                       fix-name phase
                       (and count (> count 1) count)
                       (and pass (plusp pass) pass)
                       (if (> (length message) 80)
                           (concatenate 'string (subseq message 0 80) "…")
                           message)))))
  ;; Convergence + residual — the feedback signal for escalation.
  (let ((c (errata-convergence errata)))
    (when c
      (terpri stream)
      (format stream "Convergence: ~A in ~D ~:[passes~;pass~]~%"
              (case (getf c :status)
                (:converged "converged")
                (:single-pass-unverified "single pass (not re-verified)")
                (:not-converged "did NOT converge (hit pass bound)")
                (t (getf c :status)))
              (getf c :passes) (eql (getf c :passes) 1))
      (let* ((residual (getf c :residual))
             (unrepaired (remove :flag residual
                                 :key (lambda (r) (getf (cdr r) :intent))))
             (awaiting (remove :flag residual :test-not #'eq
                               :key (lambda (r) (getf (cdr r) :intent)))))
        (cond
          ((null residual)
           (format stream "Residual: none — all fix predicates clear.~%"))
          (t
           ;; Unrepaired violations are the real alarm — empty on a
           ;; healthy run, so any content here demands escalation.
           (when unrepaired
             (format stream "UNREPAIRED — escalate:~%")
             (loop for r in unrepaired do
                   (format stream "  ~A: ~D still matching~%"
                           (car r) (getf (cdr r) :matched))))
           ;; Flaggers match by design — expected, for human review.
           (when awaiting
             (format stream "Awaiting review (flaggers, expected):~%")
             (loop for r in awaiting do
                   (format stream "  ~A: ~D~%"
                           (car r) (getf (cdr r) :matched))))))))))

(defun errata-write-lisp (errata path)
  "Write ERRATA to PATH as a sexp data file. Produces a stable
   reproducible format useful for diffing across runs."
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :if-exists :supersede)
    (let ((*print-pretty* t)
          (*print-case* :downcase))
      (multiple-value-bind (sec min hr d m y)
          (decode-universal-time (errata-created-at errata))
        (declare (ignore sec))
        (prin1
          `(:errata
             :pipeline ,(errata-pipeline-name errata)
             :run-at ,(format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
                              y m d hr min)
             :fix-summaries ,(reverse (errata-fix-summaries errata))
             :changes ,(reverse (errata-changes errata))
             :flagged ,(reverse (errata-flagged errata))
             :errors ,(reverse (errata-errors errata))
             :convergence ,(errata-convergence errata))
          s))
      (terpri s)))
  path)
