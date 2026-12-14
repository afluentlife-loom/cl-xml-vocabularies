;;;; fn40-system-properties.lisp — fn:system-properties (spec:fn-40#func-system-properties “fn:system-properties”).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Every answer is read from an owner already
;;;; there — the XSLT system-property table (FN::+XSL-SYSTEM-PROPERTIES+,
;;;; FN::FN-SCHEMA-AWARE-P), the fn:doc option reader's refusals, and
;;;; whether a function is defined — so that this map cannot claim what
;;;; fn:system-property or the functions themselves deny.

(in-package #:cl-xml-vocabularies/eval)

(defparameter +system-properties-booleans+
  '(("schema-aware" . :schema-aware)
    ("accepts-typed-data" . :schema-aware)
    ("supports-xinclude" . :xinclude)
    ("supports-dtd-validation" . :dtd-validation)
    ("supports-dtd-attribute-typing" . :dtd-validation)
    ("supports-invisible-xml" . nil)
    ("supports-dynamic-xquery" . :load-xquery-module)
    ("supports-dynamic-xslt" . :transform)
    ("supports-binary-library" . "http://expath.org/ns/binary")
    ("supports-file-library" . "http://expath.org/ns/file"))
  "The boolean properties spec:fn-40#func-system-properties “fn:system-properties” requires, each with the owner of
   its answer: :SCHEMA-AWARE the XSLT table's `is-schema-aware' (a
   processor that imports schemas validates, and so handles typed nodes);
   :LOAD-XQUERY-MODULE and :TRANSFORM whether that fn: function is defined
   in this image (fn:transform is the XSLT system's, fn:load-xquery-module
   the XQuery system's); :DTD-VALIDATION whether the validating reader
   DOM:DTD-INVALIDITY is defined, which fn:doc and fn:parse-xml ask for the
   dtd-validation option (DTD validation V4, 2026-10-18) — and which gives
   the attributes a DTD declares ID or IDREF their is-id and is-idref, the
   dtd-attribute-typing property's `recognizes ID and IDREF attributes when
   processing a source document with DTD-based validation enabled'; :XINCLUDE
   whether an XInclude processor is installed (FN::*XINCLUDE-HOOK*, the
   XInclude system's), which fn:doc and fn:parse-xml ask for the xinclude
   option — true however the trust a call has restricts what it may include,
   as the draft's note asks (internal record of 2026-11-26; NIL, false, until then); a namespace
   URI whether that function library is registered (FUNCTION-LIBRARY), `true
   if the static context includes implementations of the functions defined
   in [EXPath Binary Module 4.0]' and File the same — the optional extension
   systems register theirs when loaded (internal record of 2026-12-04: all three were NIL,
   false, until then); NIL false — this engine has no fn:invisible-xml.")

(defun %system-property-boolean (owner)
  (xt:xpath-bool
   (case owner
     (:schema-aware (equal (cl-xml-vocabularies/fn::fn-schema-aware-p) "yes"))
     (:load-xquery-module (fboundp 'fn-ns:|load-xquery-module|))
     (:transform (fboundp 'fn-ns:|transform|))
     (:dtd-validation (fboundp 'cl-xml-vocabularies/dom:dtd-invalidity))
     (:xinclude (and cl-xml-vocabularies/fn::*xinclude-hook* t))
     (t (and (stringp owner) (function-library owner) t)))))

(defun %xsl-system-property (name)
  "The XSLT table's answer for NAME, a string."
  (cdr (assoc name cl-xml-vocabularies/fn::+xsl-system-properties+ :test #'equal)))

(defun %xslt-system-properties ()
  "The XSLT namespace's properties as entries: `The property names, and
   their meaning, are the same as the properties defined for the XSLT
   function fn:system-property … but properties where fn:system-property is
   defined to return the string \"yes\" or \"no\" instead return the
   xs:boolean value true or false.'"
  (mapcar (lambda (entry)
            (destructuring-bind (name . value) entry
              (cons (fn-ns:|QName|
                     cl-xml-vocabularies/fn::+xsl-namespace-uri+ (concatenate 'string "xsl:" name))
                    (let ((answer (if (string= name "supports-dynamic-evaluation")
                                      (fn-ns:|system-property| "xsl:supports-dynamic-evaluation")
                                      ;; the version properties follow the
                                      ;; processor's level (internal record of 2026-10-26 S10)
                                      (or (cl-xml-vocabularies/fn::xsl-system-property-value name) value))))
                      (cond ((string= answer "yes") (xt:xpath-bool t))
                            ((string= answer "no") (xt:xpath-bool nil))
                            (t answer))))))
          cl-xml-vocabularies/fn::+xsl-system-properties+))

(defun fn-ns:|system-properties| ()
  "fn:system-properties() as map(xs:QName, xs:anyAtomicType)  (spec:fn-40#func-system-properties “fn:system-properties”)

   `The function returns information about the processor, in the form of a
   map whose keys are QNames identifying the required property.' The
   no-namespace properties `must be available in all implementations';
   `In XSLT, these built-in properties are augmented with property names in
   the XSLT namespace' — when the host is XSLT, *XSLT-FUNCTIONS-VISIBLE*."
  (xm:map-from-pairs
   (append
    (list (cons (fn-ns:|QName| "" "xpath-version") (apply-xs-constructor "decimal" "4.0"))
          (cons (fn-ns:|QName| "" "xsd-version")
                (apply-xs-constructor "decimal" (%xsl-system-property "xsd-version")))
          (cons (fn-ns:|QName| "" "product-name") (%xsl-system-property "product-name"))
          (cons (fn-ns:|QName| "" "product-version") (%xsl-system-property "product-version")))
    (mapcar (lambda (entry)
              (cons (fn-ns:|QName| "" (car entry)) (%system-property-boolean (cdr entry))))
            +system-properties-booleans+)
    (and *xslt-functions-visible* (%xslt-system-properties)))))
