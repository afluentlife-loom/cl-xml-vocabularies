;;;; html5-navigator.lisp — Navigator protocol backend over cl-html5-parser's DOM.
;;;;
;;;; WHAT THIS IS. The fifth navigator backend (after fxml, sxml, the
;;;; scaffold and the piece table), and the first over a tree that was
;;;; never XML: cl-html5-parser builds the DOM a browser would from an
;;;; HTML document — implicit end tags, synthesised tbody, entities
;;;; resolved, SVG attribute names re-cased — and this file lets XPath
;;;; and XSLT address that DOM DIRECTLY. Until 2026-09-02 an HTML
;;;; document reached the engine only by tools/spec-convert.lisp
;;;; serialising the DOM to XML and the scaffold parsing it back; that
;;;; round trip is still the right thing for a TRACKED artefact (the
;;;; bytes are what citations are checked against), and the wrong
;;;; thing for a query at hand.
;;;;
;;;; THE SHAPE. cl-html5-parser's nodes are CLOS instances (ELEMENT,
;;;; TEXT-NODE, COMMENT-NODE, DOCUMENT, DOCUMENT-TYPE, all subclasses of
;;;; NODE), so the protocol's generics specialise on them with no
;;;; wrapper: node identity is the parser's own object identity, which
;;;; is what `is`, `union` and DOCUMENT-ORDER-INDEX's EQ table need.
;;;; The one XDM node kind the parser does not materialise is the
;;;; attribute — an element carries them as name/namespace/value
;;;; triples — so HTML5-ATTRIBUTE is synthesised, ONCE per element, and
;;;; cached weakly on the element: `@id is @id` must hold, and a
;;;; document-order index built over one traversal must cover the
;;;; attribute nodes of the next.
;;;;
;;;; WHAT IS NOT A NODE. DOCUMENT-TYPE has no XDM counterpart and is
;;;; skipped by CHILD-NODES. xmlns and xmlns:* attributes are declarations,
;;;; not attribute nodes (the fxml backend filters them the same way);
;;;; they feed IN-SCOPE-NAMESPACE-BINDINGS instead, together with the
;;;; element namespaces the parser assigns (XHTML, SVG, MathML), which
;;;; is where an HTML document's bindings actually come from.
;;;;
;;;; NAMES. The parser assigns element names already in their XDM form:
;;;; HTML and SVG local names, SVG's camelCase restored, the namespace
;;;; on the node. Attribute names on HTML elements are plain strings —
;;;; the parser leaves `xml:lang` as the name "xml:lang" with no
;;;; namespace, and only in foreign content splits xlink:/xml:/xmlns:
;;;; into prefix + namespace. This backend gives both spellings the
;;;; same XDM answer (prefix xml → the XML namespace, local-name "lang"),
;;;; so a stylesheet written against the converter's XML sees the same
;;;; attribute here. Any other colon in an HTML attribute name is just a
;;;; character of a no-namespace local name, which is what HTML says.
;;;;
;;;; ENTRY. PARSE-HTML takes a string, or a pathname read under an
;;;; encoding you DECLARE (the default is UTF-8; nothing is sniffed —
;;;; see tools/spec-convert.lisp for why that is the whole point), and
;;;; returns the document node with its base URI recorded, so fn:doc-
;;;; relative resolution and xsl:include work as for any other backend.

(in-package #:cl-xml-vocabularies/dom)

;;; ===================================================================
;;; Attribute nodes — synthesised, cached per element
;;; ===================================================================

(defstruct (html5-attribute
             (:constructor %make-html5-attribute (owner qname local uri value))
             (:print-object print-html5-attribute))
  "An attribute of an HTML5 element as an XDM node. OWNER is the parser's
   element; QNAME the name as the parser holds it; LOCAL and URI the XDM
   expanded name; VALUE the string."
  (owner nil)
  (qname "" :type string)
  (local "" :type string)
  (uri "" :type string)
  (value "" :type string))

(defun print-html5-attribute (a stream)
  (print-unreadable-object (a stream :type t)
    (format stream "~A=~S" (html5-attribute-qname a) (html5-attribute-value a))))

(defparameter +html5-xml-ns+ "http://www.w3.org/XML/1998/namespace")
(defparameter +html5-xlink-ns+ "http://www.w3.org/1999/xlink")
(defparameter +html5-xmlns-ns+ "http://www.w3.org/2000/xmlns/")

(defvar *html5-attribute-cache* (host:make-hash-table* :test 'eq :weakness :key)
  "Element → its list of HTML5-ATTRIBUTE nodes, built on first request.
   Weak on the element so a discarded document does not pin its
   attributes; EQ so the same element always answers the same nodes.")

(defun %html5-attribute-xdm-name (qname ns)
  "The XDM (local . uri) of an attribute the parser holds as QNAME in
   namespace NS (NIL for none). Foreign content arrives split; HTML
   content arrives as one string, and the two well-known prefixes are
   given the namespace HTML itself assigns them."
  (let ((colon (position #\: qname)))
    (cond
      (ns (values (if colon (subseq qname (1+ colon)) qname) ns))
      ((null colon) (values qname ""))
      (t (let ((prefix (subseq qname 0 colon)))
           (cond ((string= prefix "xml") (values (subseq qname (1+ colon)) +html5-xml-ns+))
                 ((string= prefix "xlink") (values (subseq qname (1+ colon)) +html5-xlink-ns+))
                 ((string= prefix "xmlns") (values (subseq qname (1+ colon)) +html5-xmlns-ns+))
                 (t (values qname ""))))))))

(defun %html5-declaration-p (qname ns)
  "T for an xmlns / xmlns:* attribute — a namespace declaration, which
   is not on the attribute axis."
  (or (equal ns +html5-xmlns-ns+)
      (string= qname "xmlns")
      (and (> (length qname) 6) (string= (subseq qname 0 6) "xmlns:"))))

(defun %html5-raw-attributes (element)
  "(qname ns value) triples in SOURCE order — the parser hands them back
   newest-first."
  (let ((acc '()))
    (html5-parser:element-map-attributes
     (lambda (qname ns value) (push (list qname ns value) acc)) element)
    acc))

(defun %html5-attributes (element)
  (or (gethash element *html5-attribute-cache*)
      (setf (gethash element *html5-attribute-cache*)
            (loop for (qname ns value) in (%html5-raw-attributes element)
                  unless (%html5-declaration-p qname ns)
                    collect (multiple-value-bind (local uri) (%html5-attribute-xdm-name qname ns)
                              (%make-html5-attribute element qname local uri value))))))

;;; ===================================================================
;;; The protocol on the parser's classes
;;; ===================================================================

(defmethod node-p ((n html5-parser::node)) t)
(defmethod node-p ((n html5-parser::document-type)) nil)
(defmethod node-p ((n html5-attribute)) t)

(defmethod node-type ((n html5-parser::element)) :element)
(defmethod node-type ((n html5-parser::text-node)) :text)
(defmethod node-type ((n html5-parser::comment-node)) :comment)
(defmethod node-type ((n html5-parser::document)) :document)
(defmethod node-type ((n html5-attribute)) :attribute)

(defmethod local-name ((n html5-parser::node)) nil)
(defmethod local-name ((n html5-parser::element)) (html5-parser:node-name n))
(defmethod local-name ((n html5-attribute)) (html5-attribute-local n))

(defmethod namespace-uri ((n html5-parser::node)) "")
(defmethod namespace-uri ((n html5-parser::element)) (or (html5-parser:node-namespace n) ""))
(defmethod namespace-uri ((n html5-attribute)) (html5-attribute-uri n))

(defmethod qualified-name ((n html5-parser::node)) "")
(defmethod qualified-name ((n html5-parser::element)) (html5-parser:node-name n))
(defmethod qualified-name ((n html5-attribute)) (html5-attribute-qname n))

(defmethod parent-node ((n html5-parser::node)) (html5-parser:node-parent n))
(defmethod parent-node ((n html5-attribute)) (html5-attribute-owner n))

(defmethod child-nodes ((n html5-parser::node))
  (let ((acc '()))
    (html5-parser:element-map-children
     (lambda (c) (unless (typep c 'html5-parser::document-type) (push c acc))) n)
    (nreverse acc)))
(defmethod child-nodes ((n html5-attribute)) nil)

(defmethod attributes ((n html5-parser::node)) nil)
(defmethod attributes ((n html5-parser::element)) (%html5-attributes n))
(defmethod attributes ((n html5-attribute)) nil)

(defmethod document-element ((n html5-parser::document))
  (find :element (child-nodes n) :key #'node-type))

(defun %html5-collect-text (node stream)
  (html5-parser:element-map-children
   (lambda (c)
     (typecase c
       (html5-parser::text-node (write-string (html5-parser:node-value c) stream))
       (html5-parser::element (%html5-collect-text c stream))))
   node))

(defmethod string-value ((n html5-parser::text-node)) (html5-parser:node-value n))
(defmethod string-value ((n html5-parser::comment-node)) (html5-parser:node-value n))
(defmethod string-value ((n html5-parser::element))
  (with-output-to-string (s) (%html5-collect-text n s)))
(defmethod string-value ((n html5-parser::document))
  (with-output-to-string (s) (%html5-collect-text n s)))
(defmethod string-value ((n html5-attribute)) (html5-attribute-value n))

;;; ---- namespaces in scope ------------------------------------------
;;;
;;; An HTML document declares nothing and still has bindings: the
;;; parser puts every html element in XHTML, every svg element in SVG,
;;; and so on, so the DEFAULT binding at an element is its own
;;; namespace, and a source's xmlns:p attributes (kept on the element
;;; by the parser, filtered from the attribute axis above) bind
;;; prefixes below them. Nearest declaration wins, as the protocol says.

(defun %html5-scope (element)
  (let ((bindings '()))
    (loop for e = element then (html5-parser:node-parent e)
          while (typep e 'html5-parser::element)
          do (loop for (qname ns value) in (%html5-raw-attributes e)
                   when (%html5-declaration-p qname ns)
                     ;; A default declaration in FOREIGN content comes back
                     ;; from the parser spelled "xmlns:xmlns" (its adjusted
                     ;; form: local "xmlns", prefix "xmlns"); in HTML content
                     ;; it is the plain "xmlns". Both bind the DEFAULT. Found
                     ;; on XSLT 3.0's inline svg, where the first draft of this
                     ;; walk answered a prefix named "xmlns" and the semantic
                     ;; transform copied it out as xmlns:xmlns="…" — the one
                     ;; byte-level difference between the live route and the
                     ;; converter route over all ten documents.
                     do (let ((prefix (if (or (string= qname "xmlns") (string= qname "xmlns:xmlns"))
                                          ""
                                          (subseq qname 6))))
                          (unless (assoc prefix bindings :test #'string=)
                            (push (cons prefix value) bindings))))
             (unless (assoc "" bindings :test #'string=)
               (push (cons "" (or (html5-parser:node-namespace e) "")) bindings)))
    (nreverse bindings)))

(defmethod in-scope-namespace-bindings ((n html5-parser::element))
  (%html5-scope n))

(defmethod namespace-uri-for-prefix ((n html5-parser::element) prefix)
  ;; The contract's raw answer over the scope alist (internal record of 2026-11-11): the
  ;; nearest binding — %HTML5-SCOPE always carries "" — else xml and
  ;; xmlns by definition. Until then xml by its own line and NIL for
  ;; xmlns and for NIL, the default prefix.
  (raw-namespace-uri-for-prefix prefix (%html5-scope n)))

;;; ===================================================================
;;; Entry
;;; ===================================================================

(defun %html5-read-file (path encoding)
  (with-open-file (in path :external-format encoding :element-type 'character)
    (let* ((buf (make-string (file-length in)))
           (n (read-sequence buf in)))
      (subseq buf 0 n))))

(defun parse-html (source &key (encoding :utf-8) base-uri)
  "Parse HTML into a document node the navigator protocol addresses.

   SOURCE is a STRING of already-decoded HTML, or a PATHNAME read under
   ENCODING — declared by the caller, never sniffed from a meta charset
   (libxml2's sniffing decoded two W3C RECs as Latin-1 with zero
   warnings; tools/spec-convert.lisp records the measurement). The
   document's base URI is BASE-URI, or the file's own name, so that
   fn:base-uri, fn:doc and xsl:include resolve against it like any
   other backend's document. A parse that runs out of control stack is an
   ERROR carrying XPDY0130 (CALL-CONVERTING-STACK-EXHAUSTION), as at
   HTML-PARSER-PARSE (internal record of 2026-12-15, internal record of 2026-12-17)."
  (let* ((text (if (stringp source) source (%html5-read-file source encoding)))
         (doc (call-converting-stack-exhaustion
               (lambda () (html5-parser:parse-html5 text)))))
    (setf (base-uri doc) (or base-uri (and (not (stringp source))
                                           (namestring (merge-pathnames source)))))
    doc))
