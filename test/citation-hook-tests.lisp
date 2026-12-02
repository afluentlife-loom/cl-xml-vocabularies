;;;; test/citation-hook-tests.lisp — the post-edit citation report
;;;; (tools/citation-hook.lisp), on a THROWAWAY project root: a marker
;;;; cl-xml-vocabularies.asd, the two citation schemas copied in, and one
;;;; source file — so the suite never writes into the tree it judges.
;;;;
;;;; Each cell is an edit — the file's text before and after — and what the
;;;; report must say: nothing for a file that cites nothing or is not a
;;;; cited source; a rule's count rising with a NEW line carrying the
;;;; Schematron's repair message; a repair named as one; a citation merely
;;;; MOVED down the file not reported as introduced; a § the cited
;;;; document's section table lacks flagged at the edit, and one whose
;;;; document has no table left unjudged.

(defpackage #:citation-hook-tests
  (:use #:cl)
  (:export #:check))

(in-package #:citation-hook-tests)

(defparameter +doc-cite+
  "(defun f (x)
  \"Implements XQuery 3.1 §3.18.2 for X.\"
  x)
")

(defparameter +detached+
  "(defun f (x) x)

;; see XQuery 3.1 §3.18.2

(defun g (y) y)
")

(defparameter +plain+ "(defun f (x) x)
")

(defparameter +ghost+
  "(defun f (x)
  \"Implements XQuery 3.1 §99.9 for X.\"
  x)
"
  "A section XQuery 3.1 does not have: its table is derived, and lacks it.")

(defparameter +untabled+
  "(defun f (x)
  \"Implements RFC 7303 §9.1 for X.\"
  x)
"
  "A specification with no derived section table: not judged, never flagged.")

(defun make-root ()
  (let* ((root (uiop:ensure-directory-pathname
                (format nil "~A/citation-hook-~D/" (string-right-trim "/" (namestring (uiop:temporary-directory)))
                        (random 100000000))))
         (here (asdf:system-source-directory :cl-xml-vocabularies)))
    (ensure-directories-exist (merge-pathnames "tools/citation/" root))
    (ensure-directories-exist (merge-pathnames "src/" root))
    (with-open-file (o (merge-pathnames "cl-xml-vocabularies.asd" root) :direction :output)
      (write-line ";; marker: the project root" o))
    (dolist (f '("citations.rnc" "citations.sch"))
      (uiop:copy-file (merge-pathnames (format nil "tools/citation/~A" f) here)
                      (merge-pathnames (format nil "tools/citation/~A" f) root)))
    root))

(defun edit-report (root rel before after)
  "Write AFTER at ROOT/REL and return the report for an edit from BEFORE."
  (let ((file (merge-pathnames rel root)))
    (ensure-directories-exist file)
    (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string after o))
    (citation-hook:report file before)))

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let ((pass 0) (fail 0) (root (make-root)))
    (flet ((note (ok label report)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;ok  ~] ~A~@[~%        ~A~]~%" ok label
                       (and report (substitute #\Space #\Newline report))))))
      (unwind-protect
           (progn
             (let ((r (edit-report root "src/a.lisp" +plain+ +plain+)))
               (note (null r) "a file that cites nothing either side: no report" r))
             (let ((r (edit-report root "tools/a.lisp" +plain+ +detached+)))
               (note (null r) "a file spec-cohesion does not walk: no report" r))
             (let ((r (edit-report root "src/spec-cohesion/a.lisp" +plain+ +ghost+)))
               (note (null r) "spec-cohesion's own directory, which quotes citations as examples: no report" r))
             (let ((r (edit-report root "src/a.lisp" +plain+ +doc-cite+)))
               (note (and r (search "1 citation" r) (search "graphable shape" r)
                          (not (search "NEW" r)) (not (search "ADDED" r)))
                     "a declared citation in a docstring: reported, nothing introduced" r))
             (let ((r (edit-report root "src/a.lisp" +doc-cite+ +detached+)))
               (note (and r (search "attached: 0 → 1 (the edit ADDED 1)" r)
                          (search "NEW attached:" r) (search "outside every" r))
                     "a citation moved out of its definition: the rule rises, the repair message shown" r))
             (let ((r (edit-report root "src/a.lisp" +detached+ +doc-cite+)))
               (note (and r (search "attached: 1 → 0 (the edit repaired 1)" r) (not (search "NEW" r)))
                     "the citation put back: a repair, named as one" r))
             (let ((r (edit-report root "src/a.lisp" +detached+
                                   (concatenate 'string ";;; a header line
" +detached+))))
               (note (and r (not (search "NEW" r)) (not (search "→" r)))
                     "a failure merely moved down the file: not introduced" r))
             (let ((r (edit-report root "src/a.lisp" +doc-cite+ +ghost+)))
               (note (and r (search "unresolved-section: 0 → 1 (the edit ADDED 1)" r)
                          (search "NEW unresolved-section:" r) (search "§99.9" r))
                     "a section the document lacks: flagged at the edit" r))
             (let ((r (edit-report root "src/a.lisp" +ghost+ +doc-cite+)))
               (note (and r (search "unresolved-section: 1 → 0 (the edit repaired 1)" r) (not (search "NEW" r)))
                     "the section corrected: a repair, named as one" r))
             (let ((r (edit-report root "src/a.lisp" +plain+ +untabled+)))
               (note (and r (search "1 citation" r) (not (search "unresolved-section" r)))
                     "a section of a specification with no table: not judged" r)))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
    (format t "~&  citation hook: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
