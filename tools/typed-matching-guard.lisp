;;;; typed-matching-guard.lisp — typed data() and instance-of read
;;;; the annotations.
;;;;
;;;; Schema-aware slice 4 (narrative/schema-aware-2026-08), the arc's
;;;; last verse: atomization consults the type column through the
;;;; typed-value hook, and element(name?, type?) / attribute() kind
;;;; tests match annotations with XS derivation through the same
;;;; keyword hierarchy `instance of xs:T` uses. The guard covers the
;;;; typed side AND the untyped side — an unvalidated document must
;;;; behave exactly as before, which is the differential-neutrality
;;;; half of the claim.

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

(defpackage #:typed-matching-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:xeval #:cl-xml-vocabularies/eval))
  (:export #:check))

(in-package #:typed-matching-guard)

(defparameter *sheet*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
     <xsl:import-schema>
       <xs:schema>
         <xs:element name=\"order\">
           <xs:complexType>
             <xs:sequence><xs:element name=\"when\" type=\"xs:date\"/>
                          <xs:element name=\"qty\" type=\"xs:integer\"/></xs:sequence>
           </xs:complexType>
         </xs:element>
       </xs:schema>
     </xsl:import-schema>
     <xsl:template match=\"/d\">
       <order><when><xsl:value-of select=\"w\"/></when><qty><xsl:value-of select=\"q\"/></qty></order>
     </xsl:template>
   </xsl:stylesheet>")

(defun typed-root ()
  (xslt:transform
   (cxml:parse (coerce *sheet* '(simple-array character (*)))
               (cxml-stp:make-builder))
   (nav:parse-xml "<d><w>2026-08-14</w><q>3</q></d>")
   :result-sink :pieces :finish :raw :validation :strict))

(defun q (context expr)
  (handler-case
      (princ-to-string
       (xeval:evaluate-xpath
        expr :environment (xeval::make-environment :context-item context)))
    (error (c) (format nil "ERROR ~a" c))))

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (flet ((is (label got want)
             (if (equal got want) (incf pass)
                 (progn (incf fail)
                        (format t "~&  TYPED-MATCHING ~A: got ~S, want ~S~%"
                                label got want)))))
      (let ((root (typed-root)))
        (is "typed data() feeds date arithmetic"
            (q root "string(data(/order/when) + xs:dayTimeDuration('P1D'))")
            "2026-08-15")
        (is "data() answers the annotated type"
            (q root "data(/order/when) instance of xs:date") "TRUE")
        (is "element(name, type) exact"
            (q root "/order/when instance of element(when, xs:date)") "TRUE")
        (is "element(*, type) with derivation (integer under decimal)"
            (q root "/order/qty instance of element(*, xs:decimal)") "TRUE")
        (is "wrong type refuses"
            (q root "/order/when instance of element(when, xs:integer)")
            "FALSE")
        (is "xs:anyType admits the anonymous complex type"
            (q root "/order instance of element(order, xs:anyType)") "TRUE")
        (is "typed integer arithmetic"
            (q root "string(/order/qty * 2)") "6"))
      ;; The untyped half: an unvalidated document is UNCHANGED.
      (let ((udoc (nav:parse-xml "<a>5</a>")))
        (is "untyped data() stays untypedAtomic"
            (q udoc "data(/a) instance of xs:untypedAtomic") "TRUE")
        (is "untyped data() is not xs:integer"
            (q udoc "data(/a) instance of xs:integer") "FALSE")
        (is "element(a, xs:untyped) matches unvalidated"
            (q udoc "/a instance of element(a, xs:untyped)") "TRUE")
        (is "element(a, xs:date) refuses unvalidated"
            (q udoc "/a instance of element(a, xs:date)") "FALSE")
        (is "untyped arithmetic still coerces"
            (q udoc "string(/a * 2)") "10")))
    (format t "~&typed-matching-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
