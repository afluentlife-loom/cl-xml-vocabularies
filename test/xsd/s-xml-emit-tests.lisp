;;;; s-xml-emit-tests.lisp — S-XML-TO-XML-STRING and the s-xml form's
;;;; namespace declarations (internal record of 2026-11-09): an element's declaration keys
;;;; (xmlns-package symbols, as cl-xml-xmlns's EMIT-SEXP keeps them) are
;;;; written on it and decide the prefixes of the names below them; a
;;;; string-named element is written; the XML namespace is xml; a form
;;;; with no declarations is written as before. And ATTR-VALUE matches a
;;;; string key. The forms are built by hand, so these pin this tree's
;;;; half whatever cl-xml-xmlns emits.

(in-package #:cl-xml-vocabularies/xsd-test)

(defun emitted-xml (form &rest keys)
  "S-XML-TO-XML-STRING of FORM without the XML declaration."
  (apply #'xsd:s-xml-to-xml-string form :xml-declaration nil keys))

(defun test-s-xml-emit-namespace-declarations ()
  (format t "~%=== s-xml-to-xml-string: the form's namespace declarations (internal record of 2026-11-09) ===~%")
  (let ((xslt-uri "http://www.w3.org/1999/XSL/Transform")
        (xml-pkg (cl-xml-xmlns:find-namespace-package "http://www.w3.org/XML/1998/namespace")))
    (check "a prefix used only in an attribute value is declared"
           (emitted-xml `("r" ((,(xmlns-sym "q") . "urn:q") ("type" . "q:t"))))
           "<r xmlns:q=\"urn:q\" type=\"q:t\"/>")
    (check "an unused declaration is declared"
           (emitted-xml `("r" ((,(xmlns-sym "u") . "urn:u")) ("c")))
           "<r xmlns:u=\"urn:u\"><c/></r>")
    (check "a declared default namespace serves its elements, no generated prefix"
           (emitted-xml `(,(xs "schema") ((,(xmlns-sym "xmlns") . ,+xs-uri+) ("targetNamespace" . "urn:t"))
                          (,(xs "element") (("name" . "e")))))
           (format nil "<schema xmlns=\"~a\" targetNamespace=\"urn:t\"><element name=\"e\"/></schema>" +xs-uri+))
    (check "a declared prefix serves its elements, over prefix-map's"
           (emitted-xml `(,(xs "schema") ((,(xmlns-sym "s") . ,+xs-uri+)) (,(xs "element")))
                        :prefix-map `((,+xs-uri+ . "xs")))
           (format nil "<s:schema xmlns:s=\"~a\"><s:element/></s:schema>" +xs-uri+))
    (check "a prefix redeclared on a child: names below it in the outer URI take a root prefix"
           (emitted-xml `(,(xs "schema") ((,(xmlns-sym "s") . ,+xs-uri+))
                          (,(xs "annotation") ((,(xmlns-sym "s") . ,xslt-uri)) (,(xs "appinfo")))))
           (format nil "<s:schema xmlns:ns0=\"~a\" xmlns:s=\"~:*~a\"><ns0:annotation xmlns:s=\"~a\"><ns0:appinfo/></ns0:annotation></s:schema>"
                   +xs-uri+ xslt-uri))
    (check "an undeclared default namespace (xmlns=\"\") is written"
           (emitted-xml `("r" ((,(xmlns-sym "xmlns") . "urn:d")) ("c" ((,(xmlns-sym "xmlns") . "")))))
           "<r xmlns=\"urn:d\"><c xmlns=\"\"/></r>")
    (check "a prefixed undeclaration makes the document XML 1.1"
           (let ((xml (xsd:s-xml-to-xml-string
                       `("r" ((,(xmlns-sym "p") . "urn:p")) ("c" ((,(xmlns-sym "p") . "")))))))
             (subseq xml 0 (search "?>" xml)))
           "<?xml version=\"1.1\" encoding=\"UTF-8\" standalone=\"yes\"")
    (check "a string-named element is written, not an unconvertible comment"
           (emitted-xml '("r" (("a" . "1")) ("c" "t")))
           "<r a=\"1\"><c>t</c></r>")
    (check "the XML namespace is the prefix xml, undeclared, without a prefix-map"
           (emitted-xml `("r" ((,(intern "space" xml-pkg) . "preserve"))))
           "<r xml:space=\"preserve\"/>")
    (check "the XML namespace named by prefix-map (cl-ooxml's): declared on the root as before"
           (emitted-xml `(,(xs "schema") ((,(intern "space" xml-pkg) . "preserve")))
                        :prefix-map `(("http://www.w3.org/XML/1998/namespace" . "xml")))
           (format nil "<ns0:schema xmlns:xml=\"http://www.w3.org/XML/1998/namespace\" xmlns:ns0=\"~a\" xml:space=\"preserve\"/>"
                   +xs-uri+))
    (check "a form with no declarations: as before (root declarations, ns0)"
           (emitted-xml `(,(xs "schema") (("targetNamespace" . "urn:t")) (,(xs "element") (("name" . "e")))))
           (format nil "<ns0:schema xmlns:ns0=\"~a\" targetNamespace=\"urn:t\"><ns0:element name=\"e\"/></ns0:schema>" +xs-uri+))
    (check "ATTR-VALUE: a string needle matches a string key"
           (xsd::attr-value '(("targetNamespace" . "urn:t")) "targetNamespace")
           "urn:t")
    (check "ATTR-VALUE: a string needle never matches a declaration key"
           (xsd::attr-value `((,(xmlns-sym "targetNamespace") . "urn:x")) "targetNamespace")
           nil)
    (check "EXTRACT-TARGET-NAMESPACE of a schema with a string targetNamespace key"
           (xsd::extract-target-namespace
            `(,(xs "schema") ((,(xmlns-sym "xs") . ,+xs-uri+) ("targetNamespace" . "urn:t"))))
           "urn:t")
    (check "EXTRACT-TARGET-NAMESPACE with a symbol key, as before"
           (xsd::extract-target-namespace
            `(,(xs "schema") ((,(xs "targetNamespace") . "urn:t"))))
           "urn:t")))

(defun test-s-xml-emit-round-trip ()
  "internal record of 2026-11-11: what the round trip form -> S-XML-TO-XML-STRING -> parse ->
   EMIT-SEXP loses and what it only rearranges. THE LOSSES, repaired: TAB,
   LF, CR (and NEL, LS) in an attribute value and CR (NEL, LS) in text are
   written as character references, so the re-read value is the same. THE
   ARTIFACTS, named: S-XML-FORM-EQUIVALENT-P forgives attribute order and
   the split of a text run, and nothing else. The written XML is re-read
   from its UTF-8 octets, as a written file would be: FXML parsing a Lisp
   string skips end-of-line handling."
  (format t "~%=== s-xml-to-xml-string: the round trip's losses and artifacts (internal record of 2026-11-11) ===~%")
  (flet ((s (&rest parts) (format nil "~{~a~}" parts))
         (re-read (form)
           (cl-xml-xmlns:emit-sexp
            (fxml:parse (babel:string-to-octets (xsd:s-xml-to-xml-string form) :encoding :utf-8)
                        (cl-xml-xmlns:make-sax-builder)))))
    (let ((tab (string #\Tab)) (lf (string #\Newline)) (cr (string #\Return))
          (nel (string (code-char #x85))) (ls (string (code-char #x2028))))
      (check "an attribute value's TAB, LF, CR are character references"
             (emitted-xml `("r" (("a" . ,(s "x" tab "y" lf "z" cr)))))
             "<r a=\"x&#x9;y&#xA;z&#xD;\"/>")
      (check "an attribute value's NEL and LS are character references"
             (emitted-xml `("r" (("a" . ,(s nel ls)))))
             "<r a=\"&#x85;&#x2028;\"/>")
      (check "text's CR, NEL and LS are character references; TAB and LF stay"
             (emitted-xml `("r" ,(s "a" cr "b" tab "c" lf "d" nel ls)))
             (s "<r>a&#xD;b" tab "c" lf "d&#x85;&#x2028;</r>"))
      (check "re-read: attribute TAB, LF, CR survive (until internal record of 2026-11-11 spaces)"
             (re-read `("r" (("a" . ,(s "x" tab "y" lf "z" cr)))))
             `("r" (("a" . ,(s "x" tab "y" lf "z" cr)))))
      (check "re-read: text CR and CR LF survive (until internal record of 2026-11-11 a LF each)"
             (xsd:s-xml-form-equivalent-p (re-read `("r" ,(s "a" cr "b" cr lf "c")))
                                          `("r" ,(s "a" cr "b" cr lf "c")))
             t)
      (check "equivalent: attribute pairs in another order, declarations among them"
             (xsd:s-xml-form-equivalent-p
              `("r" ((,(xmlns-sym "p") . "urn:p") ("a" . "1") ("b" . "2")))
              `("r" (("b" . "2") ("a" . "1") (,(xmlns-sym "p") . "urn:p"))))
             t)
      (check "equivalent: a text run split otherwise (a comment's, a CDATA section's)"
             (xsd:s-xml-form-equivalent-p '("r" "a" "b" ("c") "d") '("r" "ab" ("c") "d"))
             t)
      (check "equivalent: the reader's own round trip of attributes, comment, PI, CDATA, references"
             (let ((form (cl-xml-xmlns:emit-sexp
                          (fxml:parse "<r xmlns:p='urn:p' xmlns:q='urn:q' a='1' b='2' c='3'>x<!--c-->y<?t d?>z &gt; <![CDATA[<&]]>&#160;</r>"
                                      (cl-xml-xmlns:make-sax-builder)))))
               (xsd:s-xml-form-equivalent-p form (re-read form)))
             t)
      (check "not equivalent: an attribute value's LF as a space (a loss, not an artifact)"
             (xsd:s-xml-form-equivalent-p `("r" (("a" . ,(s "x" lf "y")))) '("r" (("a" . "x y"))))
             nil)
      (check "not equivalent: text across an element is not one run"
             (xsd:s-xml-form-equivalent-p '("r" "a" ("c") "b") '("r" "ab" ("c")))
             nil)
      (check "not equivalent: a whitespace-only string dropped"
             (xsd:s-xml-form-equivalent-p '("r" ("c") " " ("d")) '("r" ("c") ("d")))
             nil)
      (check "not equivalent: an attribute dropped, or a name changed"
             (list (xsd:s-xml-form-equivalent-p '("r" (("a" . "1") ("b" . "2"))) '("r" (("a" . "1"))))
                   (xsd:s-xml-form-equivalent-p '("r" ("c")) '("r" (("urn:u" . "c")))))
             '(nil nil)))))

(defun test-sxml-navigator-namespaces ()
  "The s-xml navigator answers an EMIT-SEXP form's declarations as the FXML
   and STP navigators answer the same document (internal record of 2026-11-09; the expected
   values are their columns in internal record of 2026-11-09):
   a declaration is not an attribute, and is an in-scope binding of its
   element and every descendant, the nearest winning, an undeclaration
   hiding the outer default; NAMESPACE-URI-FOR-PREFIX with STP's raw
   answers. Forms built by hand, as EMIT-SEXP gives them."
  (format t "~%=== the s-xml navigator's namespaces (internal record of 2026-11-09) ===~%")
  (flet ((wrap (form) (cl-xml-vocabularies/dom:wrap-sxml-tree form))
         (kids (n) (remove :text (cl-xml-vocabularies/dom:child-nodes n)
                           :key #'cl-xml-vocabularies/dom:node-type))
         (names (nodes) (mapcar #'cl-xml-vocabularies/dom:local-name nodes))
         (scope (n) (sort (copy-list (cl-xml-vocabularies/dom:in-scope-namespace-bindings n))
                          #'string< :key #'car))
         (nufp (n p) (cl-xml-vocabularies/dom:namespace-uri-for-prefix n p)))
    (let* ((schema (wrap `(,(xs "schema") ((,(xmlns-sym "xs") . ,+xs-uri+) ("a" . "1"))
                           (,(xs "keyref") ((,(xmlns-sym "q") . "urn:p152:t") ("refer" . "q:k"))))))
           (keyref (first (kids schema)))
           (refer (first (cl-xml-vocabularies/dom:attributes keyref)))
           (doc (wrap `("r" ((,(xmlns-sym "xmlns") . "urn:p152:d") ("type" . "T"))
                        ("c" ((,(xmlns-sym "xmlns") . "")) ("e")))))
           (c (first (kids doc)))
           (e (first (kids c)))
           (redeclared (wrap `("r" ((,(xmlns-sym "p") . "urn:p152:p") (,(xmlns-sym "s") . "urn:p152:s"))
                               ("c" ((,(xmlns-sym "p") . "urn:p152:p2")))))))
      (check "@* leaves the declarations out" (names (cl-xml-vocabularies/dom:attributes schema)) '("a"))
      (check "@* of an element with a declaration and an attribute: the attribute"
             (names (cl-xml-vocabularies/dom:attributes keyref)) '("refer"))
      (check "the root's in-scope bindings: its declaration" (scope schema) `(("xs" . ,+xs-uri+)))
      (check "a child's in-scope bindings: its own and the inherited"
             (scope keyref) `(("q" . "urn:p152:t") ("xs" . ,+xs-uri+)))
      (check "a redeclaration on a child wins"
             (scope (first (kids redeclared))) '(("p" . "urn:p152:p2") ("s" . "urn:p152:s")))
      (check "a default namespace is the prefix \"\"" (scope doc) '(("" . "urn:p152:d")))
      (check "an undeclared default is not in scope, nor below it" (list (scope c) (scope e)) '(nil nil))
      (check "an attribute node has no in-scope bindings of its own" (scope refer) nil)
      (check "NAMESPACE-URI-FOR-PREFIX: declared, inherited, unbound"
             (list (nufp keyref "q") (nufp keyref "xs") (nufp keyref "z"))
             `("urn:p152:t" ,+xs-uri+ nil))
      (check "NAMESPACE-URI-FOR-PREFIX of an attribute: its element's"
             (nufp refer "q") "urn:p152:t")
      (check "NAMESPACE-URI-FOR-PREFIX \"\": the default, \"\" undeclared or undeclared-below, \"\" where none (STP's raw answers)"
             (list (nufp doc "") (nufp c "") (nufp e "") (nufp schema ""))
             '("urn:p152:d" "" "" ""))
      (check "NAMESPACE-URI-FOR-PREFIX xml: the XML namespace"
             (nufp keyref "xml") "http://www.w3.org/XML/1998/namespace")
      (check "EXTRACT-XMLNS-BINDINGS reads the declarations through the in-scope path"
             (xsd::extract-xmlns-bindings schema) `(("xs" . ,+xs-uri+)))
      (check "IC-REFER-QNAME resolves a prefix declared on the keyref itself"
             (let ((xsd::*document-bindings* (xsd::extract-xmlns-bindings schema)))
               (xsd::ic-refer-qname keyref (xsd::make-xsd-vocabulary :uri "urn:p152:walker")))
             '("urn:p152:t" . "k")))))

(defun test-sxml-unregistered-names ()
  "A name in an unregistered namespace as cl-xml-xmlns's EMIT-SEXP now
   gives it, the (URI . LOCAL) cons (internal record of 2026-11-10), read by this tree's
   readers as FXML reads the same document: the s-xml navigator names an
   element or attribute so in its namespace; the empty attribute list NIL
   before a first child so named is the attribute place, for the
   navigator, the writer and dom-to-clos alike; S-XML-TO-XML-STRING writes
   the names under their declared prefix. Forms built by hand."
  (format t "~%=== a (URI . LOCAL) name: the navigator, the writer, dom-to-clos (internal record of 2026-11-10) ===~%")
  (let* ((u "urn:p153:h")
         (form `("r" ((,(xmlns-sym "h") . ,u))
                 ("m" nil ((,u . "c") (((,u . "a") . "1") ("d" . "2")) "t") ("n"))
                 ((,u . "e"))))
         (root (cl-xml-vocabularies/dom:wrap-sxml-tree form)))
    (labels ((elements (n) (remove :text (cl-xml-vocabularies/dom:child-nodes n)
                                   :key #'cl-xml-vocabularies/dom:node-type))
             (qn (n) (format nil "Q{~a}~a" (cl-xml-vocabularies/dom:namespace-uri n)
                             (cl-xml-vocabularies/dom:local-name n))))
      (let* ((m (first (elements root)))
             (c (first (elements m)))
             (e (second (elements root))))
        (check "the navigator: the children, a (URI . LOCAL) element among them"
               (list (mapcar #'qn (elements root)) (mapcar #'qn (elements m)))
               (list (list "Q{}m" (format nil "Q{~a}e" u)) (list (format nil "Q{~a}c" u) "Q{}n")))
        (check "the navigator: NIL is the attribute place, not a child"
               (list (cl-xml-vocabularies/dom:attributes m) (length (cl-xml-vocabularies/dom:child-nodes m)))
               '(nil 2))
        (check "the navigator: a (URI . LOCAL) attribute in its namespace"
               (sort (mapcar #'qn (cl-xml-vocabularies/dom:attributes c)) #'string<)
               (sort (list (format nil "Q{~a}a" u) "Q{}d") #'string<))
        (check "the navigator: string-value reaches the element's text" (cl-xml-vocabularies/dom:string-value m) "t")
        (check "the navigator: NAME of a (URI . LOCAL) element is the URI's symbol, as the default derives it"
               (let ((s (cl-xml-vocabularies/dom:name e)))
                 (list (symbol-name s) (eq s (cl-xml-vocabularies/dom:name (cl-xml-vocabularies/dom:wrap-sxml-tree `((,u . "e")))))))
               '("e" t))
        (check "the navigator: a (URI . LOCAL) root is an element"
               (cl-xml-vocabularies/dom:node-type (cl-xml-vocabularies/dom:wrap-sxml-tree `((,u . "z") (("a" . "1")) "t")))
               :element)
        (check "S-XML-TO-XML-STRING: the names under their declared prefix, the NIL cell no attribute"
               (emitted-xml form)
               (format nil "<r xmlns:h=\"~a\"><m><h:c h:a=\"1\" d=\"2\">t</h:c><n/></m><h:e/></r>" u))
        (check "dom-to-clos: S-XML-ATTRS of the NIL cell is empty, the children follow it"
               (list (xsd::s-xml-attrs (third form)) (mapcar #'car (xsd::s-xml-children (third form))))
               (list nil (list (cons u "c") "n")))
        (check "ELEMENT-ATTRS of the NIL cell: none"
               (xsd::element-attrs (third form)) nil)))))

(defun test-sxml-refused-names ()
  "WRAP-SXML-TREE, the s-xml backend's door, refuses a tree naming an element
   or attribute by a keyword or by a symbol homed in a package no namespace
   is registered for — the one NAV:NAME that broke the invariant (internal record of 2026-11-18
   H1) — with SXML-NAME-REFUSED, which names the symbol and carries no W3C
   code; it takes every name EMIT-SEXP writes: a registered home's symbol,
   a string, a (URI . LOCAL) cons, an xmlns declaration key (internal record of 2026-11-19)."
  (format t "~%=== s-xml names homed nowhere: refused at WRAP-SXML-TREE (internal record of 2026-11-19) ===~%")
  (let* ((foreign (or (find-package "PLAN-0382-FOREIGN") (make-package "PLAN-0382-FOREIGN" :use '())))
         (stranger (intern "x" foreign))
         (homed (intern "x" cl-xml-vocabularies/eqname:*no-namespace-package*)))
    (flet ((refusal (form)
             (handler-case (progn (cl-xml-vocabularies/dom:wrap-sxml-tree form) (list :taken ""))
               (cl-xml-vocabularies/dom:sxml-name-refused (c)
                 (list (cl-xml-vocabularies/dom::sxml-name-refused-name c)
                       (princ-to-string c))))))
      (check "a keyword element name: refused, naming it"
             (first (refusal '(:k))) :k)
      (check "a foreign-homed attribute name, deep in the tree: refused, naming it"
             (first (refusal `("r" nil ("m" ((,stranger . "1")))))) stranger)
      (check "the refusal names the symbol's package and carries no W3C code"
             (let ((text (second (refusal `(,stranger)))))
               (list (and (search "PLAN-0382-FOREIGN" text) t) (search "err:" text)))
             '(t nil))
      (check "every name EMIT-SEXP writes: taken"
             (refusal `(,homed ((,(xmlns-sym "p") . "urn:p382") ("a" . "1") (("urn:p382" . "b") . "2"))
                               ("s") (("urn:p382" . "c"))))
             '(:taken "")))))
