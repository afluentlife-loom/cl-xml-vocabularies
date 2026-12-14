;;;; validation-guard.lisp — validation=strict|lax does what it says.
;;;;
;;;; Schema-aware slice 3 (narrative/schema-aware-2026-08): the
;;;; instance validator consuming slice 2's imported schemas and
;;;; writing slice 1's annotations. The guard pins the seam until
;;;; the W3C schema-aware sets (and, when the trial licence lands,
;;;; Saxon-EE arbitration) take over as the evidence:
;;;;
;;;;   strict + valid       → passes, and the PSVI persists in the
;;;;                          piece column on the raw exit
;;;;   strict + invalid     → XTTE1510, naming the offending path
;;;;   strict + undeclared  → XTTE1512 (no top-level declaration —
;;;;                          the REC's own anchor; this guard's v1
;;;;                          pinned 1510 here, baking in the code
;;;;                          collapse arc 2 flagged and arc 3 fixed)
;;;;   lax + undeclared     → passes (skip is lax's meaning)
;;;;   lax + declared+bad   → XTTE1515 (v1 wrongly pinned 1512,
;;;;                          which is a STRICT-mode code)
;;;;   result-document      → @validation applies to the secondary
;;;;   no validation        → unchanged behaviour, invalid and all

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

(defpackage #:validation-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:nav #:cl-xml-vocabularies/dom))
  (:export #:check))

(in-package #:validation-guard)

(defparameter *sheet*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
     <xsl:import-schema>
       <xs:schema>
         <xs:element name=\"order\">
           <xs:complexType>
             <xs:sequence><xs:element name=\"when\" type=\"xs:date\"/></xs:sequence>
             <xs:attribute name=\"id\" type=\"xs:integer\" use=\"required\"/>
           </xs:complexType>
         </xs:element>
       </xs:schema>
     </xsl:import-schema>
     <xsl:template match=\"/d\">
       <order id=\"{@n}\"><when><xsl:value-of select=\"w\"/></when></order>
     </xsl:template>
     <xsl:template match=\"/u\">
       <undeclared/>
     </xsl:template>
   </xsl:stylesheet>")

(defparameter *rd-sheet*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
     <xsl:import-schema>
       <xs:schema><xs:element name=\"n\" type=\"xs:integer\"/></xs:schema>
     </xsl:import-schema>
     <xsl:template match=\"/d\">
       <xsl:result-document href=\"out.xml\" validation=\"strict\">
         <n><xsl:value-of select=\".\"/></n>
       </xsl:result-document>
       <main/>
     </xsl:template>
   </xsl:stylesheet>")

(defun run (sheet src &rest args)
  "(values result-or-nil error-string-or-nil)"
  (handler-case
      (values (apply #'xslt:transform
                     (cxml:parse (coerce sheet '(simple-array character (*)))
                                 (cxml-stp:make-builder))
                     (nav:parse-xml src)
                     args)
              nil)
    (error (c) (values nil (princ-to-string c)))))

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (flet ((is (label ok)
             (if ok (incf pass)
                 (progn (incf fail)
                        (format t "~&  VALIDATION ~A failed~%" label)))))
      (multiple-value-bind (r e) (run *sheet* "<d n='7'><w>2026-08-14</w></d>"
                                      :validation :strict)
        (is "strict + valid passes" (and r (null e))))
      (multiple-value-bind (r e) (run *sheet* "<d n='7'><w>nope</w></d>"
                                      :validation :strict)
        (is "strict + invalid content is XTTE1510"
            (and (null r) e (search "XTTE1510" e))))
      (multiple-value-bind (r e) (run *sheet* "<d n='x'><w>2026-08-14</w></d>"
                                      :validation :strict)
        (is "strict + invalid attribute is XTTE1510"
            (and (null r) e (search "XTTE1510" e))))
      (multiple-value-bind (r e) (run *sheet* "<u/>" :validation :strict)
        (is "strict + undeclared root is XTTE1512"
            (and (null r) e (search "XTTE1512" e))))
      (multiple-value-bind (r e) (run *sheet* "<u/>" :validation :lax)
        (is "lax + undeclared root passes" (and r (null e))))
      (multiple-value-bind (r e) (run *sheet* "<d n='7'><w>nope</w></d>"
                                      :validation :lax)
        (is "lax + declared-but-invalid is XTTE1515"
            (and (null r) e (search "XTTE1515" e))))
      (multiple-value-bind (r e) (run *sheet* "<d n='x'><w>nope</w></d>")
        (is "no validation leaves invalid results alone" (and r (null e))))
      ;; PSVI persistence through the raw piece exit.
      (multiple-value-bind (root e)
          (run *sheet* "<d n='7'><w>2026-08-14</w></d>"
               :validation :strict :result-sink :pieces :finish :raw)
        (let* ((order (and root (first (nav:child-nodes root))))
               (when-node (and order
                               (find :element (nav:child-nodes order)
                                     :key #'nav:node-type))))
          (is "piece annotations persist"
              (and (null e) when-node
                   (equal (nav:type-annotation when-node)
                          (cons "http://www.w3.org/2001/XMLSchema" "date"))
                   (equal (nav:type-annotation
                           (first (nav:attributes order)))
                          (cons "http://www.w3.org/2001/XMLSchema"
                                "integer"))))))
      ;; xsl:result-document/@validation.
      (multiple-value-bind (r e) (run *rd-sheet* "<d>42</d>")
        (is "result-document strict + valid passes" (and r (null e))))
      (multiple-value-bind (r e) (run *rd-sheet* "<d>forty-two</d>")
        (is "result-document strict + invalid is XTTE1510"
            (and (null r) e (search "XTTE1510" e)))))
    (format t "~&validation-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
