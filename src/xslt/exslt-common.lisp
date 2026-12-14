;;;; exslt-common.lisp — exsl:node-set, the one function of EXSLT common
;;;; this engine provides (David's decision of 2026-10-06, internal record of 2026-11-29; internal record of 2026-11-29 F4),
;;;; and exsl:document, its one extension element (decision of 2026-11-29,
;;;; internal record of 2026-11-29; internal record of 2026-11-29 R1).
;;;;
;;;; THE DECLINE STANDS FOR THE REST. EXSLT is not implemented (David,
;;;; 2026-10-06): of the 84 EXSLT and libxslt extension names internal record of 2026-11-28
;;;; probed, decision of 2026-10-06 takes exsl:node-set out of that decline,
;;;; decision of 2026-11-29 exsl:document, and the other 82 stay declined —
;;;; exsl:object-type; the math, sets, strings, dates-and-times, dynamic,
;;;; functions, regular-expressions and crypto modules; the saxon:,
;;;; libxslt: and xt: names. Each is still unknown: XTDE1425 when called
;;;; under XSLT 1.0 behaviour, XPST0017 otherwise, function-available()
;;;; false. exsl:node-set is the one extension Blink and WebKit register
;;;; beside libxslt's own, and the DocBook stylesheets branch on it
;;;; (XSLT30TS docbook-001 / -002); DocBook's chunker writes its chunks with
;;;; exsl:document (docbook-001), which no browser ships — the browser
;;;; profile withholds it (FN::*EXTENSION-ELEMENTS-WITHHELD*).
;;;;
;;;; exsl:document IS xsl:result-document under another name: compiled to
;;;; the same IR (COMPILE-EXSL-DOCUMENT), so its href, its output
;;;; definition and every error are result-document's — the href resolved
;;;; against the base output URI (XSLT 3.0 §25.1, Creating Secondary
;;;; Results), XTDE1480 in temporary output state (XSLT 3.0 §25.2), XTDE1490
;;;; and XTDE1500 as there. EXSLT's own model of subsidiary documents
;;;; (a document made in a variable kept with it, its relative href resolved
;;;; against its parent document's output URI) is not followed where it
;;;; differs; the EXSLT text quoted is internal record docs/investigations/plan-0643/
;;;; exslt-document.txt.
;;;;
;;;; The namespace http://exslt.org/common is put in the static context
;;;; through EVAL:REGISTER-FUNCTION-LIBRARY, the door the optional EXPath
;;;; systems use, so a call is resolved and its arity checked, and
;;;; function-available() answers it, as for any registered function.
;;;; Citations name the module in words ("EXSLT common, exsl:node-set"):
;;;; EXSLT is not a registered specification of spec-cohesion.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl-xml-vocabularies/eqname:scaffold-namespace-package "http://exslt.org/common"))

(in-package #:cl-xml-vocabularies/xslt)

(defparameter +exslt-common-namespace+ "http://exslt.org/common"
  "EXSLT common's namespace, whose one function here is node-set (decision
   1064) and whose one element document (decision of 2026-11-29); its other
   function, object-type, stays declined.")

(defun exsl-node-set (value)
  "EXSLT common, exsl:node-set: `returns a node-set from a result tree
   fragment ... If the argument is a node-set already, it is simply
   returned as is. If the argument to exsl:node-set is not a node-set or a
   result tree fragment, then it is converted to a string as by the string()
   function, and the function returns a node-set consisting of a single
   text node with that string value.' A result tree fragment is a temporary
   tree's document node at XSLT 3.0 (its implicit document node), a node
   already, so
   VALUE, a sequence of nodes (or none), is returned as it is; any other
   value is the text node of its first item's string value, the child of a
   document node of its own (as libxslt's fragment holds it)."
  (let ((items (if (listp value) value (list value))))
    (if (every (lambda (item) (nav:node-p (xt:unwrap item))) items)
        value
        (let ((builder (nav:make-piece-builder)))
          (nav:pb-append-text-node builder (fn-ns:|string| (first items)))
          (list (first (nav:child-nodes (nav:piece-builder-root builder))))))))

(defparameter +exsl-document-serialization-attributes+
  '("method" "version" "encoding" "omit-xml-declaration" "standalone"
    "doctype-public" "doctype-system" "cdata-section-elements" "indent"
    "media-type")
  "EXSLT common, exsl:document, its Element Syntax less href:
   `href = { uri-reference } method = { \"xml\" | \"html\" | \"text\" |
   qname-but-not-ncname } version = { nmtoken } encoding = { string }
   omit-xml-declaration = { \"yes\" | \"no\" } standalone = { \"yes\" | \"no\" }
   doctype-public = { string } doctype-system = { string }
   cdata-section-elements = { qnames } indent = { \"yes\" | \"no\" }
   media-type = { string }' — every one an attribute value template — and
   `With the exception of the href attribute which is allowed only on
   exsl:document, the attributes on exsl:document are applied to a
   subsidiary result document in the same way that the attributes on
   xsl:output are applied to the main result document.' So each is the
   serialization parameter of its own name, as xsl:result-document's are
   (+RESULT-DOCUMENT-SERIALIZATION-ATTRIBUTES+, XSLT 3.0 §25.1), version
   included — which xsl:result-document spells output-version. Any other
   attribute (format=, html-version=, ...) is not EXSLT's, and is not
   read.")

(defun %exsl-document-serialization-avts (elem)
  "The serialization attributes present on an exsl:document ELEM as the
   alist (parameter . AVT) xsl:result-document's IR carries
   (%RESULT-DOCUMENT-SERIALIZATION-AVTS), in that table's order; a FIXED
   value judged now against its lexical space by the same door
   (%CHECK-RESULT-DOCUMENT-ATTRIBUTE-VALUES: XTSE0020), as there."
  (flet ((exslt-p (name) (member name +exsl-document-serialization-attributes+ :test #'string=)))
    (%check-result-document-attribute-values
     (loop for name in +result-document-serialization-attributes+
           for raw = (and (exslt-p name) (attr-value elem nil name))
           when (and raw (not (find #\{ raw)))
             collect (cons name raw)))
    (loop for name in +result-document-serialization-attributes+
          for avt = (and (exslt-p name) (attr-avt elem nil name))
          when avt collect (cons name avt))))

(defun compile-exsl-document (elem)
  "EXSLT common, exsl:document, compiled as xsl:result-document: the
   (:result-document HREF-AVT FORMAT-S METHOD-S BODY VALIDATION TYPE
   SER-AVTS FORMAT-AVT NAMESPACES CHARACTER-MAPS BASE-URI) form
   EXEC-RESULT-DOCUMENT runs, with no format=, type= or use-character-maps
   (EXSLT has none) and the in-scope [xsl:]default-validation an
   xsl:result-document with neither validation= nor type= takes.
   `The content of the exsl:document element is a template; this is
   instantiated to create a sequence of nodes; a root node is created with
   this sequence of nodes as its children; the tree with this root node
   represents the subsidiary result document. The href attribute specifies
   where the subsidiary document should be stored' — so the content is the
   document's sequence constructor (an xsl:fallback child of an implemented
   instruction a no-op, as everywhere), and the href resolves against the
   base output URI as result-document's does (XSLT 3.0 §25.1)."
  (let ((validation (effective-validation-s elem nil nil)))
    (list :result-document
          (attr-avt elem nil "href")
          nil nil
          (compile-sequence-constructor elem)
          (and validation (intern (string-upcase validation) :keyword))
          nil
          (%exsl-document-serialization-avts elem)
          nil
          (result-document-namespace-bindings elem)
          nil
          (nav:base-uri elem))))

(defun register-exslt-common ()
  "Put exsl:node-set in the static context: EXSLT-NODE-SET installed as the
   function of node-set in the namespace's registered home, and the library
   registered through EVAL:REGISTER-FUNCTION-LIBRARY with its one signature
   (item()* to node()*) and an :ITEM* argument, so the value arrives whole
   and unconverted under XSLT 1.0 behaviour too; and exsl:document in
   FN::*EXTENSION-ELEMENTS*, compiled by COMPILE-EXSL-DOCUMENT (named by its
   symbol, so a redefinition is the one called). Called when this file
   loads; callable again after an unregister."
  (let ((home (or (cl-xml-xmlns:find-namespace-package +exslt-common-namespace+)
                  (error "register-exslt-common: no namespace home is registered for ~a"
                         +exslt-common-namespace+))))
    (setf (symbol-function (intern "node-set" home)) #'exsl-node-set)
    (xeval:register-function-library +exslt-common-namespace+ (package-name home)
                                     :signatures '(("node-set" ("item()*") "node()*"))
                                     :conventions '(("node-set" :item*))
                                     :system "cl-xml-vocabularies/xslt")
    (pushnew (list +exslt-common-namespace+ "document" 'compile-exsl-document)
             cl-xml-vocabularies/fn::*extension-elements* :test #'equal)))

(register-exslt-common)
