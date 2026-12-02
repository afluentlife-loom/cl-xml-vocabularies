;;;; object-xml/src/package.lisp

(defpackage #:cl-xml-vocabularies/object-xml
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export
   ;; the view an object gives of itself
   #:xml-kind #:xml-name #:xml-attributes #:xml-children #:xml-text
   #:xml-namespace-declarations
   ;; its nodes
   #:object-document #:object-node #:node-object #:object-graph-cycle
   ;; writing
   #:write-object-xml #:object-xml-string
   ;; the default view of a standard object, and reading one back
   #:package-namespace #:namespace-package #:+lisp-namespace+
   #:read-object #:read-object-string
   ;; XPath (cl-xml-vocabularies-object-xml/xpath)
   #:object-xpath))
