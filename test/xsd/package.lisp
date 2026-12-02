;;;; test/xsd/package.lisp — standalone tests for the XSD module.

(defpackage #:cl-xml-vocabularies/xsd-test
  (:use #:cl)
  (:local-nicknames
    (#:xsd #:cl-xml-vocabularies/xsd))
  (:export
    #:run-xsd-tests))
