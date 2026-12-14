;;;; package.lisp — the compilation report's writer, reference loader and check
;;;; (internal record of 2026-12-11; decisions of 2026-12-11, 2026-12-11, 2026-12-11; the design is internal record of 2026-12-11's design.md).
;;;;
;;;; OUTSIDE THE COMPILER. Nothing here is on src/xslt's compile path: the
;;;; compiler only calls XSLT:*COMPILATION-OBSERVER* when something binds it,
;;;; and this system is what binds it. Loaded by nothing in the default graph.

(defpackage #:cl-xml-vocabularies/compilation-report
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:xe #:cl-xml-vocabularies/eval)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:eqname #:cl-xml-vocabularies/eqname)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export
   ;; the report (writer.lisp)
   #:+report-namespace+ #:+report-version+
   #:compile-with-report #:report-stylesheet #:report-observer #:harvest-state
   #:write-report #:report-package-text #:report-grammar #:report-problem
   ;; the reference (reference.lisp): tighten-only, a looser child refused
   #:+reference-namespace+ #:load-reference #:reference-loosens
   #:reference-loosens-subsystem #:reference-loosens-aspect
   #:reference-loosens-child-max #:reference-loosens-ancestor
   #:reference-loosens-ancestor-max #:reference-invalid
   ;; the check (check.xsl, run by the engine): observations, never verdicts
   #:check-report))

(in-package #:cl-xml-vocabularies/compilation-report)

(defparameter +report-namespace+ "urn:cl-xml-vocabularies:compilation-report"
  "The report's namespace: the package registered for it is vocabulary.lisp's.")

(defparameter +report-version+ "0.1"
  "The grammar version the writer writes, on the root's @version.")

(defun system-file (name)
  "NAME, a file of this system's directory, as a pathname."
  (asdf:system-relative-pathname "cl-xml-vocabularies/compilation-report"
                                 (concatenate 'string "src/compilation-report/" name)))

(defvar *report-grammar* nil
  "compilation-report.rnc, compiled once (REPORT-GRAMMAR).")

(defun report-grammar ()
  "The report grammar, compilation-report.rnc, compiled (once per image)."
  (or *report-grammar*
      (setf *report-grammar*
            (rng::compile-compact (uiop:read-file-string (system-file "compilation-report.rnc"))))))

(defun report-problem (text)
  "NIL when TEXT, a report, parses and validates against the report grammar;
   else the first failure, as a sentence."
  (let ((root (handler-case (find :element (nav:child-nodes (nav:parse-xml text))
                                  :key #'nav:node-type)
                (error (e) (return-from report-problem (format nil "it does not parse: ~a" e))))))
    (if (null root)
        "it has no document element"
        (multiple-value-bind (ok why) (rng:validate (report-grammar) root)
          (and (not ok) (or (getf why :message) "it does not validate"))))))
