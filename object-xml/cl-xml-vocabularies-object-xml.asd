;;;; object-xml/cl-xml-vocabularies-object-xml.asd — any Lisp object with an
;;;; XML view, navigated as XML (XPath, XSLT, Schematron) and written as XML.
;;;;
;;;; In this repository but not of the engine, as xforms/ and
;;;; interface-builder/ are: it is one more backend of the DOM's navigator
;;;; protocol, defined from outside, and the engine depends on nothing here.

(asdf:defsystem #:cl-xml-vocabularies-object-xml
  :description "Any object with an XML view — by methods of its own, or a standard object by the default mapping — navigated through the DOM's navigator protocol and written as XML; a standard object read back."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies/dom #:closer-mop #:cl-ppcre)
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; what an object says of itself as XML
                 (:file "protocol")
                 ;; that view as nodes of the navigator protocol
                 (:file "navigator")
                 ;; that view written as XML text
                 (:file "write")
                 ;; any standard object's view, and reading one back
                 (:file "standard-object")))))

(asdf:defsystem #:cl-xml-vocabularies-object-xml/xpath
  :description "XPath over objects: the engine's evaluator with an object's document as the context."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on ((:require #:cl-xml-vocabularies-object-xml) #:cl-xml-vocabularies/xpath)
  :components ((:module "src" :components ((:file "xpath")))))

(asdf:defsystem #:cl-xml-vocabularies-object-xml/test
  :description "OX1: standard objects as XML — XPath over them, written, read back."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies-object-xml/xpath)
  :components ((:module "test" :components ((:file "ox1-standard-objects")))))
