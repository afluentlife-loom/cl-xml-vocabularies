;;;; object-xml/src/protocol.lisp — what an object says of itself as XML.
;;;;
;;;; Any object that answers these generics can be navigated as an XML tree
;;;; (navigator.lisp: XPath, XSLT, Schematron through the DOM's navigator
;;;; protocol) and written as XML (write.lisp). A class whose instances
;;;; already are XML (an Interface Builder element, a schema-derived class)
;;;; answers them from what it holds; any other standard object has the
;;;; default view (standard-object.lisp). A string is text.

(in-package #:cl-xml-vocabularies/object-xml)

(defgeneric xml-kind (object)
  (:documentation "What OBJECT is in the tree: :DOCUMENT, :ELEMENT, :TEXT,
:COMMENT or :PROCESSING-INSTRUCTION.")
  (:method ((object string)) :text))

(defgeneric xml-name (object)
  (:documentation "OBJECT's name, an element's or a processing instruction's:
(values LOCAL-NAME NAMESPACE-URI PREFIX), the URI \"\" for none, the
PREFIX NIL to leave it to the writer.")
  (:method ((object t)) (values "" "" nil)))

(defgeneric xml-attributes (object)
  (:documentation "OBJECT's attributes in order, each (LOCAL-NAME
NAMESPACE-URI VALUE PREFIX): VALUE a string, the URI \"\" for none, the
PREFIX NIL to leave it to the namespaces in scope.")
  (:method ((object t)) '()))

(defgeneric xml-children (object)
  (:documentation "OBJECT's children in order: objects answering this
protocol, strings for text.")
  (:method ((object t)) '()))

(defgeneric xml-text (object)
  (:documentation "The text of OBJECT, a text node, comment or processing
instruction.")
  (:method ((object string)) object)
  (:method ((object t)) ""))

(defgeneric xml-namespace-declarations (object)
  (:documentation "The namespaces OBJECT, an element, declares: (PREFIX . URI)
in order, PREFIX \"\" for the default namespace.")
  (:method ((object t)) '()))
