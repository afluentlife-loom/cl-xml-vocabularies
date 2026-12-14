;;;; import-schema-guard.lisp — xsl:import-schema loads what it names.
;;;;
;;;; Schema-aware slice 2 (narrative/schema-aware-2026-08): the
;;;; compiler recognises xsl:import-schema, loads the schema through
;;;; the XSD walker, and records the resulting vocabularies on the
;;;; compiled stylesheet. Slices 3-4 consume them; until then this
;;;; guard pins the seam: both forms load (inline xs:schema and
;;;; schema-location), declarations resolve through BOTH lookup paths
;;;; (the vocabulary tables and the parented registry), a repeated
;;;; import deduplicates, and an unresolvable location is XTSE0220 —
;;;; a named stylesheet error, not a filesystem condition.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(defpackage #:import-schema-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:xsd #:cl-xml-vocabularies/xsd))
  (:export #:check))

(in-package #:import-schema-guard)

(defparameter *inline-sheet*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
     <xsl:import-schema>
       <xs:schema targetNamespace=\"urn:import-schema-guard\"
                  xmlns:g=\"urn:import-schema-guard\">
         <xs:element name=\"order\" type=\"g:orderType\"/>
         <xs:complexType name=\"orderType\">
           <xs:sequence><xs:element name=\"when\" type=\"xs:date\"/></xs:sequence>
         </xs:complexType>
       </xs:schema>
     </xsl:import-schema>
     <xsl:import-schema>
       <xs:schema targetNamespace=\"urn:import-schema-guard\"/>
     </xsl:import-schema>
     <xsl:template match=\"/\"><o/></xsl:template>
   </xsl:stylesheet>")

(defun compile-sheet (text &rest args)
  ;; The coercion transform-string documents: cxml:parse's rod
  ;; dispatch matches (simple-array character (*)); a base string
  ;; falls through to the octet path and TYPE-ERRORs on characters.
  (apply #'xslt::compile-stylesheet
         (cxml:parse (coerce text '(simple-array character (*)))
                     (cxml-stp:make-builder))
         args))

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (flet ((is (label ok)
             (if ok (incf pass)
                 (progn (incf fail)
                        (format t "~&  IMPORT-SCHEMA ~A failed~%" label)))))
      ;; Inline form, plus dedup of the repeated namespace.
      (let* ((compiled (compile-sheet *inline-sheet*))
             (schemas (xslt::xslt-stylesheet-imported-schemas compiled))
             (vocab (first schemas)))
        (is "one vocabulary after duplicate import" (= (length schemas) 1))
        (is "target namespace"
            (equal (and vocab (xsd:xsd-vocabulary-uri vocab))
                   "urn:import-schema-guard"))
        (is "element decl via vocabulary table"
            (and vocab (gethash "order" (xsd:xsd-vocabulary-elements vocab)) t))
        (is "type via vocabulary table"
            (and vocab (gethash "orderType"
                                (xsd:xsd-vocabulary-complex-types vocab))
                 t))
        (is "built-in reachable through the parented registry"
            (and vocab
                 (xsd:find-type (xsd:xsd-vocabulary-registry vocab)
                                (xsd:make-qname
                                 "http://www.w3.org/2001/XMLSchema" "date"))
                 t)))
      ;; schema-location form, resolved against base-uri.
      (let* ((dir (uiop:ensure-directory-pathname
                   (merge-pathnames "import-schema-guard-tmp/"
                                    (uiop:temporary-directory))))
             (xsd-path (merge-pathnames "guard.xsd" dir)))
        (ensure-directories-exist dir)
        (with-open-file (out xsd-path :direction :output :if-exists :supersede)
          (write-string
           "<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"
              targetNamespace=\"urn:import-schema-guard-file\">
              <xs:element name=\"invoice\" type=\"xs:string\"/>
            </xs:schema>"
           out))
        (let* ((sheet (format nil
                        "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
                           <xsl:import-schema namespace=\"urn:import-schema-guard-file\"
                                              schema-location=\"guard.xsd\"/>
                           <xsl:template match=\"/\"><o/></xsl:template>
                         </xsl:stylesheet>"))
               (compiled (compile-sheet sheet :base-uri dir))
               (vocab (first (xslt::xslt-stylesheet-imported-schemas compiled))))
          (is "schema-location resolves against base-uri"
              (and vocab
                   (equal (xsd:xsd-vocabulary-uri vocab)
                          "urn:import-schema-guard-file")
                   (gethash "invoice" (xsd:xsd-vocabulary-elements vocab))
                   t))))
      ;; The failure leg carries the spec's name.
      (is "unresolvable location is XTSE0220"
          (handler-case
              (progn (compile-sheet
                      "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
                         <xsl:import-schema schema-location=\"no-such-schema.xsd\"/>
                         <xsl:template match=\"/\"><o/></xsl:template>
                       </xsl:stylesheet>")
                     nil)
            (error (c) (search "XTSE0220" (princ-to-string c))))))
    (format t "~&import-schema-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
