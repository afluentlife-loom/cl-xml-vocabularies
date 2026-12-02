;;;; xml-namespace.lisp — The XML namespace (xml:lang, xml:space, etc.)
;;;;
;;;; URI: http://www.w3.org/XML/1998/namespace
;;;; Conventional prefix: xml

(cl-xml-xmlns:define-xml-vocabulary xml
  :full-name "com.afluentlife.xml"
  :uri "http://www.w3.org/XML/1998/namespace"
  :exports ("lang" "space" "base" "id"))
