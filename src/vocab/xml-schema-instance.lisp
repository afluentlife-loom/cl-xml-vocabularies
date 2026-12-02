;;;; xml-schema-instance.lisp — XML Schema Instance namespace
;;;;
;;;; URI: http://www.w3.org/2001/XMLSchema-instance
;;;; Conventional prefix: xsi

(cl-xml-xmlns:define-xml-vocabulary xsi
  :full-name "com.afluentlife.xsi"
  :uri "http://www.w3.org/2001/XMLSchema-instance"
  :exports ("type" "nil" "schemaLocation" "noNamespaceSchemaLocation"))
