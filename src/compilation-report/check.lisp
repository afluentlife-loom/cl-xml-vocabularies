;;;; check.lisp — the CHECK's door (internal record of 2026-12-11; decision of 2026-12-10): check.xsl, run by the
;;;; engine, over a compilation report and a reference LOAD-REFERENCE has loaded. Its
;;;; output is observations — above or within each effective limit — never pass or fail.

(in-package #:cl-xml-vocabularies/compilation-report)

(defvar *check-stylesheet* nil
  "check.xsl, parsed once (CHECK-STYLESHEET).")

(defun check-stylesheet ()
  "check.xsl parsed (once per image); TRANSFORM-TO-STRING compiles it."
  (or *check-stylesheet*
      (setf *check-stylesheet* (xslt:parse-stylesheet-file (system-file "check.xsl")))))

(defun check-report (report reference)
  "The observations of REPORT (a report's text, or its document node) against REFERENCE
   (anything LOAD-REFERENCE takes; loaded through it, so a reference that loosens an
   ancestor's limit is refused before any observation is made), as the text of an
   observations document (urn:cl-xml-vocabularies:compilation-observations)."
  (let ((reference (load-reference reference))
        (report (if (stringp report) (nav:parse-xml report) report)))
    (xslt:transform-to-string (check-stylesheet) report
                              :parameters (list (cons "reference" reference)))))
