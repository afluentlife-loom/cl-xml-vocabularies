;;;; scxml/test/run.lisp — the SCXML suites, run as the gate's one entry.

(in-package #:cl-xml-vocabularies-scxml/test)

(defun run-scxml-tests ()
  "Run every SCXML suite; (values pass fail). The gate's suite \"scxml\"
   (tools/verify-everything.lisp) calls this and nothing else of SCXML."
  (reset-counts)
  (format t "~%========================================~%")
  (format t "  SCXML (scxml/)~%")
  (format t "========================================~%")
  (test-separation)
  (test-core-builder)
  (test-census-charts)
  (test-long-session)
  (test-null-datamodel)
  (test-engine-state)
  (test-host-in-time)
  (test-form-instance)
  (test-machine)
  (test-machine-regions)
  (let ((results (test-w3c-suite)))
    (test-golden-traces results))
  (format t "~%========================================~%")
  (report))
