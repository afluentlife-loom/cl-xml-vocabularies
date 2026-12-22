;;;; xforms/test/xf3-xqueryx.lisp — XF Q3: xfc:xqueryx, the engine's XQueryX
;;;; emitter as an extension function, and its sidecar fallback.
;;;;
;;;; MOVED 2026-10-16 (XL2) from test/xqueryx-tests.lisp, every cell kept,
;;;; with the provider it pins (xforms/src/xqueryx-function.lisp).

(in-package #:cl-xml-vocabularies-xforms/test)

;;; ── XF Q3 (2026-10-15): xfc:xqueryx — the XQueryX emitter as an extension
;;; function for stylesheets, the sidecar fallback, and the twelve bind
;;; expressions of the design note's section 4.3 ──

(defparameter +reader-xf3-cells+
  '(;; XPath 3.1 §3.5 Arithmetic Expressions over a path (XPath 3.1
    ;; §3.3.1.1 Path operator); `..' is
    ;; parent::node() (XPath 3.1 §3.3.5 Abbreviated Syntax)
    ("../amount * 0.1" (:* (:path (:parent :node) (:child "amount")) (:number 1/10)))
    ;; XPath 3.1 §3.7.2 General Comparisons
    ("../amount > 1000" (:> (:path (:parent :node) (:child "amount")) (:number 1000)))
    (". > ../from" (:> (:context-item) (:path (:parent :node) (:child "from"))))
    ;; XPath 3.1 §3.1.5 Static Function Calls
    ("count(item)" (:call "count" (:child "item")))
    ;; XPath 3.1 §3.9 For Expressions
    ("sum(for $i in item return $i/price * $i/qty)"
     (:call "sum" (:for ((:binding "i" (:child "item")))
                   (:* (:path (:variable "i") (:child "price"))
                       (:path (:variable "i") (:child "qty"))))))
    ;; a call as a path's first step: XPath 3.1 §3.3.1.1 Path operator
    ("instance('meta')/version" (:path (:call "instance" (:literal "meta")) (:child "version")))
    ;; XPath 3.1 §3.12 Conditional Expressions
    ("if (../kind = 'module') then 'M' else 'F'"
     (:if (:= (:path (:parent :node) (:child "kind")) (:literal "module"))
          (:literal "M") (:literal "F")))
    ;; XPath 3.1 §3.3.3 Predicates within Steps — the XForms 1.1 §7.3
    ;; example
    ("a[@attr='X']/b[@attr='X']/c"
     (:path (:child "a" (:= (:attribute "attr") (:literal "X")))
            (:child "b" (:= (:attribute "attr") (:literal "X")))
            (:child "c")))
    ("string-length(@value) > 0" (:> (:call "string-length" (:attribute "value")) (:number 0)))
    ("matches(@value, '^[0-9]+(\\.[0-9]+)*$')"
     (:call "matches" (:attribute "value") (:literal "^[0-9]+(\\.[0-9]+)*$")))
    ("index('deps')" (:call "index" (:literal "deps")))
    ;; XPath 3.1 §3.4.2 Combining Node Sequences, as a step
    ("following-sibling::*[1]/(head|symbol|string)"
     (:path (:following-sibling * (:number 1))
            (:union (:union (:child "head") (:child "symbol")) (:child "string")))))
  "XF Q3 (2026-10-15): (TEXT EXPECTED-IR) — the twelve representative bind
   expressions of the design note's section 4.3, each read by BOTH front
   ends xfc:xqueryx can use (the XQuery reader and PARSE-XPATH). EXPECTED-IR
   written LITERALLY from the XPath 3.1 productions named, never from either
   front end — the two share no reader, but they share the emitter after
   them, which a differential cannot see.")

(defparameter +xqueryx-xf3-documents+
  '(("count(item)"
     "<xqx:module xmlns:xqx='http://www.w3.org/2005/XQueryX'><xqx:mainModule><xqx:queryBody><xqx:functionCallExpr><xqx:functionName>count</xqx:functionName><xqx:arguments><xqx:pathExpr><xqx:stepExpr><xqx:xpathAxis>child</xqx:xpathAxis><xqx:nameTest>item</xqx:nameTest></xqx:stepExpr></xqx:pathExpr></xqx:arguments></xqx:functionCallExpr></xqx:queryBody></xqx:mainModule></xqx:module>")
    ("index('deps')"
     "<xqx:module xmlns:xqx='http://www.w3.org/2005/XQueryX'><xqx:mainModule><xqx:queryBody><xqx:functionCallExpr><xqx:functionName>index</xqx:functionName><xqx:arguments><xqx:stringConstantExpr><xqx:value>deps</xqx:value></xqx:stringConstantExpr></xqx:arguments></xqx:functionCallExpr></xqx:queryBody></xqx:mainModule></xqx:module>")
    (". > ../from"
     "<xqx:module xmlns:xqx='http://www.w3.org/2005/XQueryX'><xqx:mainModule><xqx:queryBody><xqx:greaterThanOp><xqx:firstOperand><xqx:contextItemExpr/></xqx:firstOperand><xqx:secondOperand><xqx:pathExpr><xqx:stepExpr><xqx:xpathAxis>parent</xqx:xpathAxis><xqx:anyKindTest/></xqx:stepExpr><xqx:stepExpr><xqx:xpathAxis>child</xqx:xpathAxis><xqx:nameTest>from</xqx:nameTest></xqx:stepExpr></xqx:pathExpr></xqx:secondOperand></xqx:greaterThanOp></xqx:queryBody></xqx:mainModule></xqx:module>"))
  "XF Q3 (2026-10-15): (TEXT XQUERYX) — three of the twelve written as
   XQueryX documents by hand, from the element names of specs/xqueryx-31.xsd
   (functionCallExpr, stringConstantExpr, greaterThanOp, contextItemExpr,
   anyKindTest). The translator must read each to TEXT's expected IR in
   +READER-XF3-CELLS+, as xfc:xqueryx's own output must.")

(defparameter +xf3-name-test-cells+
  '(("../amount * 0.1" "amount") ("../amount > 1000" "amount") (". > ../from" "from")
    ("count(item)" "item") ("sum(for $i in item return $i/price * $i/qty)" "item|price|qty")
    ("instance('meta')/version" "version") ("if (../kind = 'module') then 'M' else 'F'" "kind")
    ("a[@attr='X']/b[@attr='X']/c" "a|attr|b|attr|c") ("string-length(@value) > 0" "value")
    ("matches(@value, '^[0-9]+(\\.[0-9]+)*$')" "value") ("index('deps')" "")
    ("following-sibling::*[1]/(head|symbol|string)" "head|symbol|string"))
  "XF Q3 (2026-10-15): (TEXT NAMES) — the xqx:nameTest elements of TEXT's
   XQueryX, in document order, `|'-joined: what the compiler's depend pass
   reads off a bind expression. Written from the XQueryX 3.1 schema (a
   NameTest step's name; `*' is an xqx:Wildcard, `..' an xqx:anyKindTest,
   so neither is a nameTest).")

(defun xf3-without-xfc (thunk)
  "THUNK's value in a processor WITHOUT xfc:xqueryx: the optional-extension
   function channel bound without the :XFC provider, the one door the
   function enters by (XF:REGISTER-XFC-FUNCTIONS; on that channel since
   2026-10-25, the declared one before) — so a stylesheet compiled and run
   here sees what another processor would. The declared channel is bound
   without :XFC too, so an image that still has the old row hides it."
  (let ((cl-xml-vocabularies/eval::*extension-function-providers*
          (remove :xfc cl-xml-vocabularies/eval::*extension-function-providers* :key #'car))
        (cl-xml-vocabularies/eval::*declared-function-providers*
          (remove :xfc cl-xml-vocabularies/eval::*declared-function-providers* :key #'car)))
    (funcall thunk)))

(defun xf3-xslt-outcome (expression body &key nested (sidecar ""))
  "A version='3.0' stylesheet run from its template `main', with $e bound
   to EXPRESSION and $sidecar to the URI SIDECAR, whose output is BODY — or,
   NESTED, the value of f:g($e), a stylesheet function whose body is BODY.
   xfc, xqx and f are bound. The text output, or (:error MESSAGE)."
  (let ((escaped (cl-ppcre:regex-replace-all
                  ">" (cl-ppcre:regex-replace-all
                       "<" (cl-ppcre:regex-replace-all "&" expression "&amp;") "&lt;")
                  "&gt;")))
    (handler-case
        (cl-xml-vocabularies/xslt:transform-to-string
         (nav:parse-xml
          (coerce (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:xfc='urn:cl-xml-vocabularies:xforms-compiler' xmlns:xqx='http://www.w3.org/2005/XQueryX' xmlns:f='urn:intel-xq-f' version='3.0' exclude-result-prefixes='#all'><xsl:output method='text'/><xsl:variable name='sidecar' select=\"'~a'\"/><xsl:function name='f:g' as='xs:string'><xsl:param name='e' as='xs:string'/><xsl:value-of>~a</xsl:value-of></xsl:function><xsl:template name='main'><xsl:variable name='e' as='xs:string'>~a</xsl:variable>~a</xsl:template></xsl:stylesheet>"
                          sidecar body escaped
                          (if nested "<xsl:value-of select='f:g($e)'/>" body))
                  '(simple-array character (*))))
         nil :initial-template "main")
      (error (e) (list :error (princ-to-string e))))))

(defun xf3-xquery-outcome (expression body &key nested ir)
  "An XQuery main module with xfc and xqx declared, $e bound to EXPRESSION
   (a let at top level; NESTED, the parameter of local:f, whose body is
   BODY) — by text through XQ:EVALUATE-XQUERY, or IR, through
   XQ:EVAL-S-XQUERY on the reader's IR. The value, or (:error MESSAGE)."
  (let ((query (concatenate
                'string
                "declare namespace xfc = 'urn:cl-xml-vocabularies:xforms-compiler'; "
                "declare namespace xqx = 'http://www.w3.org/2005/XQueryX'; "
                (if nested
                    (format nil "declare function local:f($e as xs:string) { ~a }; local:f(\"~a\")"
                            body expression)
                    (format nil "let $e := \"~a\" return ~a" expression body)))))
    (handler-case (if ir
                      ;; the prolog's namespaces are the reader's SECOND value
                      (multiple-value-bind (form namespaces) (xq:parse-xquery query)
                        (xq:eval-s-xquery form :environment (xeval:make-environment
                                                             :namespace-bindings namespaces)))
                      (xq:evaluate-xquery query))
      (error (e) (list :error (princ-to-string e))))))

(defparameter +xf3-fallback-body+
  "<xsl:variable name='m' as='element()?'><xsl:sequence use-when=\"function-available('xfc:xqueryx', 1)\" select='xfc:xqueryx($e)/xqx:module'/><xsl:sequence use-when=\"not(function-available('xfc:xqueryx', 1))\" select='doc($sidecar)/xfc:sidecar/xfc:expression[@text = $e]/xqx:module'/></xsl:variable><xsl:value-of use-when=\"function-available('xfc:xqueryx', 1)\" select=\"'function'\"/><xsl:value-of use-when=\"not(function-available('xfc:xqueryx', 1))\" select=\"'sidecar'\"/><xsl:value-of select=\"'|' || string-join($m//xqx:nameTest, '|')\"/>"
  "XF Q3 (2026-10-15): the compiler's ONE seam, as a stylesheet writes it —
   XSLT 3.0 §24.1.2: outside XSLT 1.0 behaviour a call to an unavailable
   extension function `is a static error [ERR XPST0017]', so the choice is
   made by use-when (XSLT 3.0 §3.13.1 Conditional Element Inclusion), never
   by a run-time branch around the call. The expression's module comes from
   xfc:xqueryx where it is available, else from the SIDECAR selected by its
   text; the output names the rung taken, then the module's name tests.")

(defun test-xquery-reader-xf3-xqueryx ()
  "XF Q3 (2026-10-15): xfc:xqueryx — the XQueryX emitter lent to
   stylesheets (and queries) as an extension function through the
   declared-function channel — and its SIDECAR fallback. The twelve bind
   expressions of the design note's section 4.3 by both front ends, to IR
   written literally and back from xfc's XQueryX through the translator;
   hand-written XQueryX through the translator; evaluation through XSLT and
   XQuery (text and IR), top level and nested; function-available with the
   provider present and hidden; the refusals; and the use-when fallback
   taking the sidecar rung in a processor without the function."
  (format t "~%--- XF Q3: xfc:xqueryx and its sidecar ---~%")
  (flet ((guarded (thunk)
           (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))))
    ;; the twelve: two front ends, literal IR; xfc's XQueryX read back
    (loop for (text expected) in +reader-xf3-cells+
          do (check (format nil "xf3 reader IR: ~a" text) expected (reader-cell-ir text) :test #'ir-equal)
             (check (format nil "xf3 parse-xpath IR: ~a" text) expected
                    (guarded (lambda () (cl-xml-vocabularies/parser:parse-xpath text))) :test #'ir-equal)
             (dolist (front-end '(:xpath :xquery))
               (check (format nil "xf3 xfc XQueryX by ~(~a~), translated back: ~a" front-end text) expected
                      (guarded (lambda ()
                                 (xqx:translate-document
                                  (cl-xml-vocabularies/dom:parse-xml
                                   (xf:xfc-xqueryx-text text :front-end front-end)))))
                      :test #'ir-equal))
             (check (format nil "xf3 both front ends give one XQueryX text: ~a" text) t
                    (guarded (lambda () (string= (xf:xfc-xqueryx-text text :front-end :xpath)
                                                 (xf:xfc-xqueryx-text text :front-end :xquery))))))
    ;; hand-written XQueryX through the translator
    (loop for (text document) in +xqueryx-xf3-documents+
          for expected = (second (assoc text +reader-xf3-cells+ :test #'string=))
          do (check (format nil "xf3 translator, hand-written XQueryX: ~a" text) expected
                    (guarded (lambda () (xqx:translate-document (cl-xml-vocabularies/dom:parse-xml document))))
                    :test #'ir-equal))
    ;; evaluation: the depend pass's reading, through every door
    (loop for (text names) in +xf3-name-test-cells+
          do (dolist (nested '(nil t))
               (let ((where (if nested " (nested)" "")))
                 (check (format nil "xf3 XSLT~a name tests: ~a" where text) names
                        (xf3-xslt-outcome text "<xsl:value-of select=\"string-join(xfc:xqueryx($e)//xqx:nameTest, '|')\"/>"
                                          :nested nested)
                        :test #'equal)
                 (dolist (ir '(nil t))
                   (check (format nil "xf3 XQuery ~:[text~;IR~]~a name tests: ~a" ir where text) names
                          (xf3-xquery-outcome text "string-join(xfc:xqueryx($e)//xqx:nameTest, '|')"
                                              :nested nested :ir ir)
                          :test #'equal)))))
    ;; function-available, present and hidden; and the refusals
    (dolist (cell '(("function-available('xfc:xqueryx')" "true" "false")
                    ("function-available('xfc:xqueryx', 1)" "true" "false")
                    ("function-available('xfc:xqueryx', 2)" "true" "false")
                    ("function-available('xfc:xqueryx', 3)" "false" "false")
                    ("function-available('Q{urn:cl-xml-vocabularies:xforms-compiler}xqueryx', 2)" "true" "false")
                    ("function-available('xfc:other')" "false" "false")
                    ("string-join(xfc:xqueryx('f:a', map{'f': 'urn:intel-xq-f'})//xqx:uri, '|')" "urn:intel-xq-f" (:error "XPST0017"))
                    ("xfc:xqueryx($e, map{}, 3)" (:error "XPST0017") (:error "XPST0017"))
                    ("xfc:xqueryx(1)" (:error "XPTY0004") (:error "XPST0017"))
                    ("xfc:xqueryx($e, 'f')" (:error "XPTY0004") (:error "XPST0017"))
                    ("xfc:xqueryx('a +')" (:error "XPST0003") (:error "XPST0017"))))
      (destructuring-bind (select present hidden) cell
        (dolist (nested '(nil t))
          (let ((body (format nil "<xsl:value-of select=\"~a\"/>" select))
                (where (if nested " (nested)" "")))
            (check (format nil "xf3 XSLT~a, xfc present: ~a" where select) t
                   (pf1-error-or-value-matches-p present (xf3-xslt-outcome "a/b" body :nested nested)))
            (check (format nil "xf3 XSLT~a, xfc hidden: ~a" where select) t
                   (pf1-error-or-value-matches-p
                    hidden (xf3-without-xfc (lambda () (xf3-xslt-outcome "a/b" body :nested nested)))))))))
    (dolist (cell '(("xfc:xqueryx($e, map{}, 3)" "XPST0017") ("xfc:xqueryx(1)" "XPTY0004")
                    ("xfc:xqueryx('a +')" "XPST0003")))
      (destructuring-bind (call code) cell
        (dolist (nested '(nil t))
          (check (format nil "xf3 XQuery~a refuses: ~a" (if nested " (nested)" "") call) t
                 (pf1-error-or-value-matches-p (list :error code)
                                               (xf3-xquery-outcome "a/b" call :nested nested))))))
    ;; the fallback: the same stylesheet takes the function rung here and
    ;; the sidecar rung without it, and the two read the same module
    (uiop:with-temporary-file (:pathname path :type "xml" :stream out :direction :output
                               :element-type 'character :external-format :utf-8)
      (let ((sidecar (xf:xfc-sidecar-text (mapcar #'first +reader-xf3-cells+))))
        (write-string sidecar out)
        (finish-output out)
        (close out)
        (loop for (text names) in +xf3-name-test-cells+
              do (check (format nil "xf3 the sidecar holds xfc's own XQueryX: ~a" text) t
                        (guarded (lambda () (and (search (xf:xfc-xqueryx-text text) sidecar) t))))
                 (dolist (nested '(nil t))
                   (let ((where (if nested " (nested)" ""))
                         ;; the engine's rendering (internal record of 2026-12-16): on Windows
                         ;; file:///C:/…, never the drive as an authority
                         (uri (cl-xml-vocabularies/fn::path-to-file-uri path)))
                     (check (format nil "xf3 fallback~a, xfc present: the function rung: ~a" where text)
                            (format nil "function|~a" names)
                            (xf3-xslt-outcome text +xf3-fallback-body+ :nested nested :sidecar uri)
                            :test #'equal)
                     (check (format nil "xf3 fallback~a, xfc hidden: the sidecar rung: ~a" where text)
                            (format nil "sidecar|~a" names)
                            (xf3-without-xfc
                             (lambda () (xf3-xslt-outcome text +xf3-fallback-body+ :nested nested :sidecar uri)))
                            :test #'equal))))
        ;; control: an expression the sidecar does not hold reads as nothing
        (check "xf3 fallback, xfc hidden, an expression not in the sidecar: no module" "sidecar|"
               (xf3-without-xfc
                (lambda () (xf3-xslt-outcome "not/in/it" +xf3-fallback-body+
                                             :sidecar (cl-xml-vocabularies/fn::path-to-file-uri path))))
               :test #'equal)))))
