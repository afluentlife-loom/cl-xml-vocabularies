;;;; scxml/test/package.lisp — the SCXML suites' package.
;;;;
;;;; The harness is the engine test system's, imported by name, as the
;;;; XForms suites import it: the list below is what a separated SCXML
;;;; system would bring along.

(defpackage #:cl-xml-vocabularies-scxml/test
  (:use #:cl #:cl-xml-vocabularies-scxml/core #:cl-xml-vocabularies-scxml)
  (:local-nicknames
   (#:nav  #:cl-xml-vocabularies/dom)
   (#:eval #:cl-xml-vocabularies/eval)
   (#:xslt #:cl-xml-vocabularies/xslt)
   (#:cd   #:cl-xml-vocabularies/code-dom))
  (:import-from #:cl-xml-vocabularies/test
                #:check #:skip-check #:reset-counts #:report
                ;; the W3C tests' records for the gate's case register (internal record of 2026-12-01)
                #:with-case-records #:note-case #:note-case-value)
  (:export #:run-scxml-tests
           ;; the W3C IRP suite (w3c.lisp)
           #:run-w3c-test #:run-w3c-suite #:w3c-tally
           ;; the golden traces (golden.lisp)
           #:emit-golden-traces #:write-golden-traces #:golden-traces-path))
