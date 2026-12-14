;;;; src/schematron/package.lisp — ISO Schematron, compiled to XSLT 3.0 and
;;;; run on this engine; reports are SVRL.

(defpackage #:cl-xml-vocabularies/schematron
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:host #:cl-xml-vocabularies/host))
  (:export #:schematron-error #:schematron-error-stage
           #:schematron->xslt #:compile-schematron #:validate #:svrl-valid-p))
