;;;; tools/record-check.lisp — the commit-time record check: a commit may not
;;;; hold an investigation record its grammar refuses (internal record of 2026-12-08, decision of 2026-12-06).
;;;;
;;;; WHY. Two review lanes (plans 0881 and 0883) committed records in an
;;;; <outcome> shape internal record docs/investigations/investigation.rnc does not have; each
;;;; was found only by a later plan's investigation-records run (internal record of 2026-12-07,
;;;; question for David 2).
;;;;
;;;; WHAT. Every internal record docs/investigations/plan-*.xml staged as added or changed,
;;;; read FROM THE INDEX (what the commit will hold), validated with
;;;; RNG:VALIDATE against the STAGED investigation.rnc, compiled as the
;;;; investigation-records suite compiles it (tools/investigation-check.lisp,
;;;; CHECK). A record that does not parse or does not validate is printed with
;;;; the validator's first failure — RNG:VALIDATE's second value's :MESSAGE,
;;;; which names the element, what it found and what the grammar allowed
;;;; there: enough to repair the record directly (internal record of 2026-12-07 S2). Only the
;;;; grammar: the suite's other per-record checks (results naming hypotheses,
;;;; pre-registration order from git) stay the gate's.
;;;;
;;;; CHEAP. tools/githooks/pre-commit starts ONE image for all the staged
;;;; records, and none when no record is staged.
;;;;
;;;; EXIT. MAIN exits 0 when every staged record validates, 10 to refuse; any
;;;; other status means the check itself did not run, and the hook lets the
;;;; commit through with a warning (the gate's investigation-records judges).

(in-package #:cl-user)

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, as tools/investigation-check.lisp
  ;; takes it: the validator loaded, nothing loaded reloaded (the direct-load
  ;; census, discipline-guards; internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng")

(defpackage #:record-check
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:main #:staged-records #:record-failure))

(in-package #:record-check)

(defconstant +refused+ 10)

(defparameter *grammar* "docs/investigations/investigation.rnc"
  "The grammar a record is validated against, as the index holds it.")

(defparameter *records* ":(glob)docs/investigations/plan-*.xml"
  "The records checked: a plan's record, in internal record docs/investigations/ itself (not
   the files under a plan's own directory).")

(defun git (root &rest args)
  "What git ARGS, run in ROOT, prints, as UTF-8 text; an error unless git
   exits 0."
  (uiop:run-program (list* "git" "-C" (namestring root) args)
                    :output :string :error-output nil :external-format :utf-8))

(defun staged-records (root)
  "The records (*RECORDS*) staged in ROOT as added, copied, changed or
   renamed: relative paths."
  (remove "" (uiop:split-string
              (git root "diff" "--cached" "--name-only" "-z" "--diff-filter=ACMR" "--" *records*)
              :separator (string (code-char 0)))
          :test #'string=))

(defun record-failure (grammar text)
  "NIL when TEXT, a record, validates against GRAMMAR (compiled); else the
   first failure as a sentence: the parser's error, or RNG:VALIDATE's second
   value's :MESSAGE."
  (let ((root (handler-case
                  (find :element (dom:child-nodes (dom:parse-xml text)) :key #'dom:node-type)
                (error (e) (return-from record-failure (format nil "it does not parse: ~A" e))))))
    (cond ((null root) "it has no document element")
          (t (multiple-value-bind (ok why)
                 (handler-case (rng:validate grammar root)
                   (error (e) (values nil (list :message (format nil "the validator signalled: ~A" e)))))
               (and (not ok)
                    (or (getf why :message) "it does not validate (the validator named no failure)")))))))

(defun main (&key (root (string-right-trim '(#\Newline) (git *default-pathname-defaults* "rev-parse" "--show-toplevel"))))
  "Validate every staged record of ROOT (STAGED-RECORDS), each and the
   grammar read from the index; print one line a record and exit 0, or
   +REFUSED+ when any does not validate. A failure of the check itself
   exits 2."
  (handler-case
      (let* ((records (staged-records root))
             (grammar (rng::compile-compact (git root "show" (format nil ":~A" *grammar*))))
             (bad 0))
        (dolist (rel records)
          (let ((failure (record-failure grammar (git root "show" (format nil ":~A" rel)))))
            (when failure
              (incf bad)
              (format t "~&record-check: ~A does not validate against ~A —~%  ~A~%" rel *grammar* failure))))
        (cond ((plusp bad)
               (format t "~&record-check: ~D of ~D staged record~:P refused; repair ~:*~[~;it~:;them~] and stage again~%"
                       bad (length records))
               (finish-output)
               (uiop:quit +refused+))
              (t
               (format t "~&record-check: ~D staged record~:P, each valid against ~A~%"
                       (length records) *grammar*)
               (finish-output)
               (uiop:quit 0))))
    (error (e)
      (format t "~&record-check: the check did not run (~A)~%" e)
      (finish-output)
      (uiop:quit 2))))
