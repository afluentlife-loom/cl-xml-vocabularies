;;;; tools/citation-commit-check.lisp — the commit-time backstop: a commit
;;;; may not make the source less graphable.
;;;;
;;;; WHY (narrative citation-graph-on-edit-2026-10). The structure editors
;;;; report what an edit did to a file's citations (tools/citation-hook.lisp)
;;;; but only for edits they make; a shell write, a text tool, a merge goes
;;;; around them. The gate's ratchet (tools/citation/ledger.sexp) sees those
;;;; a branch later. This sees them at the commit, while the change is still
;;;; the committer's.
;;;;
;;;; WHAT. For the STAGED cited source files (src/ or spec-cohesion's extra
;;;; cited files, added, changed or deleted), each citations.sch rule's
;;;; failure count summed over those files, staged against the baseline —
;;;; HEAD, or for a merge, per file the larger of HEAD and MERGE_HEAD (each
;;;; side was gated on its own). A rule whose sum RISES refuses the commit,
;;;; naming each failure introduced with the Schematron's repair message.
;;;; Summed, so a citation moved from one staged file to another nets out.
;;;; The rules are citation-hook:check-text's, so the edit, the commit and
;;;; the gate judge by one definition.
;;;;
;;;; tools/githooks/pre-commit and pre-merge-commit run it; they are enabled
;;;; with `git config core.hooksPath tools/githooks`. `git commit
;;;; --no-verify` passes over it, and the gate's ratchet still sees what it
;;;; would have said.

(defpackage #:citation-commit-check
  (:use #:cl)
  (:local-nicknames (#:ch #:citation-hook)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion))
  (:export #:check #:main))

(in-package #:citation-commit-check)

(defun git (root &rest args)
  "ARGS run by git in ROOT: (values OUTPUT-STRING SUCCESS-P)."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (values out (zerop code))))

(defun blob (root spec)
  "The text of git object SPEC (HEAD:path, :path …), or \"\" when absent."
  (multiple-value-bind (out ok) (git root "show" spec)
    (if ok out "")))

(defun staged-cited-files (root)
  (remove-if-not #'ch:cited-path-p
                 (uiop:split-string (string-right-trim '(#\Newline) (git root "diff" "--cached" "--name-only"
                                                                        "--diff-filter=ACMRD"))
                                    :separator '(#\Newline))))

(defun failures (text rel root)
  "Failed assertions of TEXT as (id . message); none for an empty text."
  (if (string= text "")
      '()
      (nth-value 2 (ch:check-text text rel root))))

(defun tally (fs)
  (let ((h (make-hash-table :test 'equal)))
    (dolist (f fs h) (incf (gethash (car f) h 0)))))

(defun check (&key (root (uiop:getcwd)) (stream *standard-output*))
  "T when the staged change makes no citations.sch rule's count rise over
the staged cited files; else NIL, having said why on STREAM."
  (let* ((root (uiop:ensure-directory-pathname root))
         (merging (nth-value 1 (git root "rev-parse" "-q" "--verify" "MERGE_HEAD")))
         (files (staged-cited-files root))
         (base (make-hash-table :test 'equal))
         (now (make-hash-table :test 'equal))
         (introduced '()))
    (dolist (rel files)
      (let* ((head (failures (blob root (format nil "HEAD:~A" rel)) rel root))
             (theirs (when merging (failures (blob root (format nil "MERGE_HEAD:~A" rel)) rel root)))
             (staged (failures (blob root (format nil ":~A" rel)) rel root))
             (th (tally head)) (tm (tally theirs)) (ts (tally staged))
             (seen (mapcar (lambda (f) (cons (car f) (ch::normalise (cdr f)))) (append head theirs))))
        (maphash (lambda (id n) (declare (ignore n))
                   (incf (gethash id base 0) (max (gethash id th 0) (gethash id tm 0))))
                 (let ((ids (make-hash-table :test 'equal)))
                   (dolist (h (list th tm ts) ids)
                     (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k ids) t)) h))))
        (maphash (lambda (id n) (incf (gethash id now 0) n)) ts)
        (dolist (f staged)
          (unless (member (cons (car f) (ch::normalise (cdr f))) seen :test #'equal)
            (push (cons rel f) introduced)))))
    (let ((risen (loop for id being the hash-keys of now using (hash-value n)
                       when (> n (gethash id base 0)) collect (list id (gethash id base 0) n))))
      (cond
        ((null files) t)
        ((null risen)
         (format stream "~&citations: ~D staged source file~:P, no rule rises~%" (length files))
         t)
        (t
         (format stream "~&citations: this commit makes the source LESS GRAPHABLE~%")
         (loop for (id b n) in (sort risen #'string< :key #'first)
               do (format stream "  ~A: ~D → ~D~%" id b n))
         (loop for (rel id . message) in (reverse introduced)
               for i from 0 below 10
               do (format stream "  NEW ~A ~A: ~A~%" rel id message))
         (format stream "~&Repair the above and stage it, or commit with --no-verify — the gate's~%~
                         ratchet (tools/citation/ledger.sexp) will still count it.~%")
         nil)))))

(defun main ()
  "The git hook's entry: exit 0 to allow the commit, 1 to refuse it."
  (uiop:quit (if (check) 0 1)))
