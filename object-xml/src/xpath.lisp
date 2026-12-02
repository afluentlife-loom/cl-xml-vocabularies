;;;; object-xml/src/xpath.lisp — XPath over objects.

(in-package #:cl-xml-vocabularies/object-xml)

(defun object-xpath (expression object &key namespaces)
  "EXPRESSION, an XPath, evaluated with OBJECT's view as the context: OBJECT
an object (its document is made, OBJECT-DOCUMENT) or a node of a view.
NAMESPACES binds prefixes for EXPRESSION's names, (PREFIX . URI)."
  (cl-xml-vocabularies/eval:evaluate-xpath
   (coerce expression '(simple-array character (*)))
   :environment (cl-xml-vocabularies/eval:make-environment
                 :context-item (if (onode-p object) object (object-document object))
                 :namespace-bindings namespaces)))
