;;;; meta-monitor.lisp
;;;; ==================
;;;; A specific-signature meta-monitor. Watches for concrete, observable
;;;; signatures of drift / conflict / failure modes across the codebase
;;;; and memory substrate. Not involved in solving problems — just
;;;; surfaces findings with evidence so the working agent or human can
;;;; decide whether to attend.
;;;;
;;;; Crude Implementation Option E from design_attention_as_control_effort.md:
;;;;
;;;;   "All we have is proxies anyway. The question isn't proxy vs
;;;;   direct measurement but which proxies are reliable, specific, and
;;;;   cheap enough to be worth running."
;;;;
;;;; Each detector is concrete ("as in the brace case"): ≥5 close-brackets
;;;; on a line, commits without narrative-log updates, design docs
;;;; not referenced from MEMORY.md. Vague monitoring produces noise;
;;;; specific monitoring produces signal.
;;;;
;;;; Design:
;;;;   - Detectors are plain functions (context) -> list-of-findings
;;;;   - Registry pairs each detector with a name + one-line description
;;;;   - Runner invokes all registered detectors, aggregates findings,
;;;;     formats a structured report
;;;;   - Adding a new detector is a DEFREGISTRATION — no runner change
;;;;
;;;; Usage:
;;;;   (meta-monitor:run)                   ; runs all detectors with
;;;;                                        ; default context
;;;;   (meta-monitor:run :detectors '(:code-depth))  ; subset only
;;;;   (meta-monitor:report findings)       ; format as text
;;;;
;;;; Separation of monitoring from problem-solving is PCT-theoretical:
;;;; this file's controllers have monitor-references only, uncorrupted
;;;; by solve-references. See feedback_mol_collaboration_pattern.md
;;;; and design_attention_as_control_effort.md for the theoretical
;;;; grounding.

(defpackage #:meta-monitor
  (:use #:cl)
  (:local-nicknames (#:depth #:depth-lint))
  (:export
   ;; Finding record
   #:finding
   #:make-finding
   #:finding-detector
   #:finding-severity
   #:finding-location
   #:finding-evidence
   #:finding-message
   #:finding-suggestion
   ;; Registry
   #:register-detector
   #:*registry*
   #:list-detectors
   ;; Context + runner
   #:make-context
   #:run
   #:report
   ;; Included detectors (public for composition)
   #:detect-code-depth
   #:detect-commits-without-narrative
   #:detect-design-doc-orphans
   #:detect-evaluative-language))

(in-package #:meta-monitor)

;;; -------------------------------------------------------------------
;;; Finding record
;;; -------------------------------------------------------------------

(defstruct finding
  "One detector's finding about one location in the substrate.

   DETECTOR   — keyword naming the detector that produced this finding
   SEVERITY   — :info, :warning, or :alert
   LOCATION   — plist (:file \"...\" :line N) or plist (:source :git
                :ref \"commit-hash\") — whatever identifies where the
                signature was observed
   EVIDENCE   — short string snapshot of what the detector matched
                (first few chars of the line, commit subject, etc.)
   MESSAGE    — human-readable description of the signature
   SUGGESTION — optional hint at a next action (nil if none)"
  detector
  severity
  location
  evidence
  message
  suggestion)

;;; -------------------------------------------------------------------
;;; Registry
;;; -------------------------------------------------------------------

(defparameter *registry* (make-hash-table :test 'eq)
  "Hash-table of DETECTOR-NAME (keyword) -> plist
   (:function F :description STR). REGISTER-DETECTOR populates;
   LIST-DETECTORS enumerates.")

(defun register-detector (name function description)
  "Register a detector under NAME (a keyword). FUNCTION takes a
   context plist and returns a list of FINDING structs. DESCRIPTION
   is a one-line string for reporting and UIs."
  (check-type name keyword)
  (check-type function (or function symbol))
  (check-type description string)
  (setf (gethash name *registry*)
        (list :function function :description description))
  name)

(defun list-detectors ()
  "Return an alist (name . description) of all registered detectors,
   sorted by name for stable enumeration."
  (let ((entries '()))
    (maphash (lambda (k v) (push (cons k (getf v :description)) entries))
             *registry*)
    (sort entries #'string< :key (lambda (p) (symbol-name (car p))))))

;;; -------------------------------------------------------------------
;;; Context
;;; -------------------------------------------------------------------

(defun claude-memory-directory (root)
  "Claude's auto-memory for the checkout at ROOT: ~/.claude/projects/SLUG/
   memory/, SLUG being the truename of ROOT's PRIMARY checkout with every
   character that is not alphanumeric replaced by a hyphen — Claude's own
   encoding of a session's working directory. A linked worktree's memory is
   its primary's, found through git's common directory; ROOT itself when git
   cannot say. The same derivation as cl-xml-vocabularies/docrecord's, which
   this tool does not load."
  (let* ((root (uiop:ensure-directory-pathname (truename root)))
         (common (ignore-errors
                  (string-trim '(#\Newline #\Space)
                               (uiop:run-program
                                (list "git" "-C" (namestring root) "rev-parse"
                                      "--path-format=absolute" "--git-common-dir")
                                :output :string))))
         (primary (or (and common (plusp (length common))
                           (ignore-errors
                            (truename (uiop:pathname-parent-directory-pathname
                                       (uiop:ensure-directory-pathname common)))))
                      root))
         (slug (substitute-if #\- (lambda (c) (not (alphanumericp c)))
                              (string-right-trim "/" (namestring primary)))))
    (merge-pathnames (format nil ".claude/projects/~A/memory/" slug)
                     (user-homedir-pathname))))

(defun make-context (&key
                       (project-root
                         (asdf:system-source-directory
                           (asdf:find-system :cl-xml-vocabularies)))
                       (memory-root (claude-memory-directory project-root))
                       (git-since "1 week ago")
                       (code-depth-threshold 5))
  "Build a context plist for detectors. Each detector consumes the
   fields it cares about and ignores the rest.

   PROJECT-ROOT         — pathname; root of the code under monitoring
   MEMORY-ROOT          — pathname; root of the memory/ directory
   GIT-SINCE            — git --since argument for time-range detectors
   CODE-DEPTH-THRESHOLD — binding-close count triggering a finding"
  (list :project-root project-root
        :memory-root memory-root
        :git-since git-since
        :code-depth-threshold code-depth-threshold))

;;; -------------------------------------------------------------------
;;; Runner
;;; -------------------------------------------------------------------

(defun run (&key (context (make-context)) detectors)
  "Run registered detectors against CONTEXT. Returns a list of
   FINDING structs aggregated across all detectors.

   DETECTORS (list of keywords) restricts to a subset; NIL runs all.
   Each detector is isolated in HANDLER-CASE so a crashing detector
   doesn't take down the run — its failure surfaces as an :alert
   finding with the condition's report."
  (let ((results '())
        (names (or detectors
                   (loop for k being the hash-keys of *registry*
                         collect k))))
    (dolist (name names)
      (let ((entry (gethash name *registry*)))
        (cond
          ((null entry)
           (push (make-finding
                   :detector name
                   :severity :alert
                   :location (list :source :registry)
                   :evidence (format nil "~A" name)
                   :message "detector not registered"
                   :suggestion "check name spelling or REGISTER-DETECTOR")
                 results))
          (t
           (handler-case
               (let ((ds (funcall (getf entry :function) context)))
                 (dolist (d ds) (push d results)))
             (error (c)
               (push (make-finding
                       :detector name
                       :severity :alert
                       :location (list :source :detector-error)
                       :evidence (princ-to-string c)
                       :message "detector raised an error"
                       :suggestion "fix the detector or remove it from the run")
                     results)))))))
    (nreverse results)))

(defun severity-order (s)
  (case s (:alert 0) (:warning 1) (:info 2) (t 3)))

(defun report (findings &key (stream *standard-output*))
  "Format FINDINGS as a human-readable report on STREAM. Groups by
   detector, sorts within each group by severity then location.
   Returns the number of findings reported."
  (let ((by-detector (make-hash-table :test 'eq)))
    (dolist (f findings)
      (push f (gethash (finding-detector f) by-detector)))
    (let ((detector-names
            (sort (loop for k being the hash-keys of by-detector collect k)
                  #'string< :key #'symbol-name)))
      (format stream "~&Meta-monitor report: ~D finding~:P across ~D detector~:P~%~%"
              (length findings) (length detector-names))
      (dolist (name detector-names)
        (let* ((group (gethash name by-detector))
               (sorted (sort (copy-list group) #'<
                             :key (lambda (f) (severity-order (finding-severity f))))))
          (format stream "=== ~A (~D) ===~%" name (length group))
          (let ((entry (gethash name *registry*)))
            (when entry
              (format stream "    ~A~%" (getf entry :description))))
          (dolist (f sorted)
            (format stream "  [~A] ~A~%" (finding-severity f) (finding-message f))
            (when (getf (finding-location f) :file)
              (format stream "       at ~A~@[:~D~]~%"
                      (getf (finding-location f) :file)
                      (getf (finding-location f) :line)))
            (when (finding-evidence f)
              (format stream "       evidence: ~A~%" (finding-evidence f)))
            (when (finding-suggestion f)
              (format stream "       suggest : ~A~%" (finding-suggestion f))))
          (format stream "~%")))))
  (length findings))

;;; -------------------------------------------------------------------
;;; Detector: code-depth
;;; -------------------------------------------------------------------
;;;
;;; Wraps the existing depth-lint tool. Scans all .lisp files under
;;; project-root/src and flags lines with binding-close counts at or
;;; above the threshold.

(defun detect-code-depth (context)
  "Lines with >= threshold binding closes (from depth-lint)."
  (let* ((root (getf context :project-root))
         (threshold (getf context :code-depth-threshold))
         (findings '()))
    (dolist (file (directory (merge-pathnames "src/**/*.lisp" root)))
      (dolist (hit (depth:file-hotspots file :threshold threshold))
        (push (make-finding
                :detector :code-depth
                :severity (cond
                            ((>= (cdr hit) 7) :alert)
                            ((>= (cdr hit) 5) :warning)
                            (t :info))
                :location (list :file (namestring file) :line (car hit))
                :evidence (format nil "~D binding closes" (cdr hit))
                :message (format nil "~D binding-close cluster on one line"
                                 (cdr hit))
                :suggestion "extract a helper or refactor to shallower nesting")
              findings)))
    (nreverse findings)))

;;; -------------------------------------------------------------------
;;; Detector: commits-without-narrative
;;; -------------------------------------------------------------------
;;;
;;; Recent commits to the code repo whose message doesn't reference a
;;; narrative-log file or a design doc. Not a hard rule — small hygiene
;;; commits legitimately don't need narrative entries — but useful as a
;;; drift indicator: a run of code commits with no narrative trace is
;;; worth surfacing for review.

(defun %git-log-subjects (repo-root since)
  "Return a list of (hash . subject) pairs from REPO-ROOT git log since
   SINCE. Returns NIL on any error (missing repo, no git, etc.)."
  (ignore-errors
    (let ((output
            (with-output-to-string (out)
              (uiop:run-program
                (list "git" "log" (format nil "--since=~A" since)
                      "--pretty=format:%H %s")
                :directory repo-root
                :output out
                :error-output nil
                :ignore-error-status t))))
      (loop for line in (uiop:split-string output :separator '(#\Newline))
            for trimmed = (string-trim '(#\Space #\Tab) line)
            when (plusp (length trimmed))
            collect (let ((space (position #\Space trimmed)))
                      (if space
                          (cons (subseq trimmed 0 space)
                                (subseq trimmed (1+ space)))
                          (cons trimmed "")))))))

(defun %subject-references-narrative-p (subject)
  "True if the commit subject mentions narrative / design / memory /
   doc concepts, suggesting the commit has accompanying non-code work."
  (loop for term in '("narrative" "design" "memory" "doc" "commit:" "note:")
        thereis (search term subject :test #'char-equal)))

(defun detect-commits-without-narrative (context)
  "Recent commits whose subject doesn't mention narrative / design /
   memory / doc work. Informational — not all commits need narrative
   updates — but useful for surfacing long code-only runs."
  (let* ((root (getf context :project-root))
         (since (getf context :git-since))
         (commits (%git-log-subjects root since))
         (flagged '()))
    (dolist (c commits)
      (unless (%subject-references-narrative-p (cdr c))
        (push (make-finding
                :detector :commits-without-narrative
                :severity :info
                :location (list :source :git :ref (car c))
                :evidence (cdr c)
                :message "commit subject doesn't reference narrative / design / memory"
                :suggestion "if substantive, consider whether a narrative-log entry is warranted")
              flagged)))
    (nreverse flagged)))

;;; -------------------------------------------------------------------
;;; Detector: design-doc-orphans
;;; -------------------------------------------------------------------
;;;
;;; Design and feedback docs under memory/ that aren't referenced from
;;; MEMORY.md. An orphan doc is either stale (should be deleted) or
;;; forgotten (should be indexed). Either way it's surfaceable.

(defun %memory-index-path (memory-root)
  (merge-pathnames "MEMORY.md" memory-root))

(defun %read-file-to-string (path)
  (with-open-file (s path :direction :input)
    (with-output-to-string (out)
      (loop for ch = (read-char s nil nil)
            while ch do (write-char ch out)))))

(defun detect-design-doc-orphans (context)
  "Design and feedback docs under MEMORY-ROOT that MEMORY.md doesn't
   reference. Orphan docs are either stale or forgotten — both worth
   surfacing."
  (let* ((root (getf context :memory-root))
         (index-path (%memory-index-path root))
         (findings '()))
    (unless (probe-file index-path)
      (return-from detect-design-doc-orphans
        (list (make-finding
                :detector :design-doc-orphans
                :severity :warning
                :location (list :file (namestring index-path))
                :evidence nil
                :message "MEMORY.md not found"
                :suggestion "check memory-root path in context"))))
    (let ((index-text (%read-file-to-string index-path)))
      (dolist (md (directory (merge-pathnames "*.md" root)))
        (let ((name (file-namestring md)))
          (unless (or (string= name "MEMORY.md")
                      (search name index-text :test #'char-equal))
            (push (make-finding
                    :detector :design-doc-orphans
                    :severity :info
                    :location (list :file (namestring md))
                    :evidence name
                    :message "doc under memory/ not referenced from MEMORY.md"
                    :suggestion "add an index entry, delete if stale")
                  findings)))))
    (nreverse findings)))

;;; -------------------------------------------------------------------
;;; Detector: evaluative-language
;;; -------------------------------------------------------------------
;;;
;;; Scans a path (file or directory) for phrases that signal evaluative
;;; rather than descriptive register. MOL-drift indicator per
;;; feedback_mol_collaboration_pattern.md. Context key :evaluative-scan
;;; supplies the path; NIL skips this detector.

(defparameter *evaluative-phrases*
  '("that's a good idea"
    "you're absolutely right"
    "you're right"
    "great point"
    "excellent point"
    "fantastic"
    "you make a valid point"
    "that's exactly right"
    "that is correct"
    "well done"
    "i couldn't agree more"
    "brilliant"
    "spot on")
  "Phrases that indicate evaluative rather than descriptive register.
   Not all sycophancy is caught by this list; extend via observation.")

(defun %scan-file-for-evaluative-phrases (file)
  "Scan one FILE for evaluative phrases; return a list of findings."
  (let ((findings '()))
    (ignore-errors
      (let* ((content (%read-file-to-string file))
             (lower (string-downcase content)))
        (dolist (phrase *evaluative-phrases*)
          (let ((pos 0))
            (loop for hit = (search phrase lower :start2 pos)
                  while hit
                  do (push (make-finding
                             :detector :evaluative-language
                             :severity :warning
                             :location (list :file (namestring file))
                             :evidence phrase
                             :message "evaluative phrase detected"
                             :suggestion "replace with descriptive framing; see feedback_mol_collaboration_pattern.md")
                           findings)
                     (setf pos (+ hit (length phrase))))))))
    findings))

(defun detect-evaluative-language (context)
  "Scan context :EVALUATIVE-SCAN path for evaluative phrases. NIL
   path skips this detector (common for runs that don't have
   transcript access)."
  (let ((path (getf context :evaluative-scan)))
    (unless (and path (probe-file path))
      (return-from detect-evaluative-language nil))
    (let ((findings '())
          (files (if (uiop:directory-pathname-p path)
                     (directory (merge-pathnames "**/*" path))
                     (list path))))
      (dolist (file files)
        (when (and (pathname-name file)
                   (member (pathname-type file)
                           '("txt" "md" "log" "jsonl")
                           :test #'string-equal))
          (dolist (f (%scan-file-for-evaluative-phrases file))
            (push f findings))))
      (nreverse findings))))

;;; -------------------------------------------------------------------
;;; Register the built-in detectors
;;; -------------------------------------------------------------------

(register-detector :code-depth
  'detect-code-depth
  "Binding-close clusters on single lines (>= threshold). Signature of complexity drift.")

(register-detector :commits-without-narrative
  'detect-commits-without-narrative
  "Recent commits whose subject doesn't reference narrative / design / memory work.")

(register-detector :design-doc-orphans
  'detect-design-doc-orphans
  "Design / feedback docs under memory/ not referenced from MEMORY.md.")

(register-detector :evaluative-language
  'detect-evaluative-language
  "Evaluative phrases in a supplied scan path. MOL-drift indicator.")
