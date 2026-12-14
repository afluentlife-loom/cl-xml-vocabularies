;;;; stp-navigator.lisp — Navigator protocol methods for cxml-stp nodes.
;;;;
;;;; STP is a BOUNDARY format: a caller's tree handed in (a sibling
;;;; project's doc() answer, a test oracle), or a result tree a caller
;;;; asked for with `:result-sink :tree' (the optional xslt-stp system).
;;;; The engine's own result trees are piece documents and its
;;;; stylesheets scaffold documents; this optional system (dom-stp) lets
;;;; XPath traverse an STP tree when one arrives. STP has its own class
;;;; hierarchy (stp:node etc.); these methods mirror the FXML/CXML
;;;; navigator implementations.

(defpackage #:cl-xml-vocabularies/dom/stp
  (:use #:cl)
  (:local-nicknames
    (#:nav #:cl-xml-vocabularies/dom)
    (#:stp #:cxml-stp)
    (#:host #:cl-xml-vocabularies/host)))

(in-package #:cl-xml-vocabularies/dom/stp)

;;; Node identity -----------------------------------------------------


;;; NAV:IN-SCOPE-NAMESPACE-BINDINGS is declared with the rest of the
;;; navigator protocol in navigator.lisp; the STP method is here.

(defvar nav:*non-inheriting-elements*
  (host:make-hash-table* :test 'eq :weakness :key)
  "Result-tree elements built with `inherit-namespaces=\"no\"`.

   XSLT 3.0 §11.7 lets a constructed element withhold its namespace
   nodes from its descendants. XML has no way to represent that — a
   declaration on an ancestor is in scope for the subtree, full stop,
   and only the DEFAULT namespace can be undeclared — so it cannot be
   expressed in the STP tree itself. It is a property of the CONSTRUCTED
   element, recorded here at build time and honoured by the in-scope
   walk below, which is the only reader of the relation.

   Weak on the key: an entry must not keep a discarded result tree
   alive, and a tree with no entries costs nothing. Serialization is
   the known limitation — round-tripping through XML reinstates the
   inheritance, as the spec itself notes.")

(defun nav:mark-non-inheriting (element)
  "Record that ELEMENT's namespace nodes are not inherited by its
   descendants. See NAV:*NON-INHERITING-ELEMENTS*."
  (when element
    (setf (gethash element nav:*non-inheriting-elements*) t))
  element)

(defun nav:mark-local-namespaces (element &optional (mark :local))
  "Record that ELEMENT's OWN namespace nodes are not inherited by its
   descendants, while what it inherited still passes through — the
   value :LOCAL or, the stylesheet's, :WITHHELD beside the boundary's T in
   NAV:*NON-INHERITING-ELEMENTS*. The STP twin of PB-MARK-LOCAL-NAMESPACES,
   which says how the two differ."
  (when element
    (setf (gethash element nav:*non-inheriting-elements*) mark))
  element)

(defun %note-attribute-prefixes (note element)
  "Call NOTE with the (prefix uri) of each prefixed attribute of ELEMENT.

   cxml-stp keeps a declaration as an EXTRA namespace only when nothing on
   the element implies it; a prefix that an attribute of the element uses
   is implied, so <h xmlns:q=\"u\" q:x=\"1\"/> has no extra namespace and
   the walk never saw q. Its binding is in the element's [in-scope
   namespaces] all the same, and XDM 3.1 §6.2.3 makes the namespace nodes
   from that property, so fn:in-scope-prefixes and the namespace axis
   missed q on the STP backend (found 2026-10-22 by the canonical piece
   document's writer, afl-pm P4). The xml prefix stays out, as everywhere
   in this alist."
  (stp:map-attributes
   nil
   (lambda (a)
     (let ((prefix (stp:namespace-prefix a)))
       (when (and prefix (plusp (length prefix)) (string/= prefix "xml"))
         (funcall note prefix (stp:namespace-uri a)))))
   element))

(defmethod nav:in-scope-namespace-bindings ((node stp:element))
  (let ((bindings '())
        (seen (make-hash-table :test 'equal))
        ;; the ancestor walked keeps its bindings from its descendants, and
        ;; each still stops an outer one of its name (PB-MARK-LOCAL-NAMESPACES)
        (withheld nil))
    (flet ((note (prefix uri)
             ;; Nearest declaration wins, so the first sighting of a
             ;; prefix walking OUTWARDS is the binding — and it wins
             ;; even when it is an UNDECLARATION. `xmlns=""` binds the
             ;; default prefix to no namespace, which is not a binding
             ;; to report but does shadow any outer `xmlns=`.
             (when (and prefix uri (not (gethash prefix seen)))
               (setf (gethash prefix seen) t)
               (when (and (plusp (length uri)) (not withheld))
                 (push (cons prefix uri) bindings)))))
      (loop for e = node then (stp:parent e)
            while (and e (typep e 'stp:element))
            ;; Stepping INTO a non-inheriting ancestor ends the walk:
            ;; its namespace nodes, and everything it inherited, are
            ;; withheld from the subtree below it. Its own in-scope set
            ;; is unaffected, which is why the test is on the step
            ;; rather than on the element.
            until (and (not (eq e node))
                       (member (gethash e nav:*non-inheriting-elements*) '(t :local-root)))
            ;; a :LOCAL ancestor's own bindings stay its own; the walk
            ;; goes on past it (NAV:MARK-LOCAL-NAMESPACES)
            unless (and (not (eq e node))
                        (eq (gethash e nav:*non-inheriting-elements*) :local))
            do (setf withheld (and (not (eq e node))
                                   (eq (gethash e nav:*non-inheriting-elements*) :withheld)))
               (stp:map-extra-namespaces #'note e)
               ;; The element's OWN prefix is in scope too, and is not
               ;; an extra-namespace: <p:a xmlns:p="uri"/> declares p by
               ;; being named with it, and <a xmlns="uri"/> declares the
               ;; DEFAULT prefix the same way. The default is reported —
               ;; fn:in-scope-prefixes returns "" for it (F&O 14.1.2),
               ;; and xsl:copy copies it like any other namespace node.
               (note (or (stp:namespace-prefix e) "")
                     (or (stp:namespace-uri e) ""))
               ;; So is each ATTRIBUTE's prefix (%NOTE-ATTRIBUTE-PREFIXES).
               (%note-attribute-prefixes #'note e)
            ;; a scope root inherits nothing: the walk ends after it
            ;; (DOM:PB-MARK-COPY-NOT-INHERITING)
            until (member (gethash e nav:*non-inheriting-elements*) '(:root :local-root))))
    (nreverse bindings)))

;;; STP carries a base URI on the node itself; answer from it.
(defmethod nav:base-uri ((n stp:node))
  (let ((u (ignore-errors (stp:base-uri n))))
    (and u (plusp (length u)) u)))

(defun %merge-adjacent-text (node)
  "Combine NODE's adjacent text children, and its descendants', into one
   text node each: XDM 3.1 §6.7 says `Text Nodes that would be adjacent
   must be combined into a single Text Node'. cxml-stp's builder makes a
   text node per SAX characters event, and a CDATA section is its own
   event, so `a<![CDATA[b]]>c' was three text nodes and text()[2] found
   the middle one (found 2026-10-22 by the canonical piece document's
   writer, afl-pm P4)."
  (let ((previous nil))
    (dolist (child (stp:list-children node))
      (cond ((and previous (typep child 'stp:text))
             (setf (stp:data previous) (concatenate 'string (stp:data previous) (stp:data child)))
             (stp:delete-child child node))
            ((typep child 'stp:text) (setf previous child))
            (t (setf previous nil)
               (when (typep child 'stp:element)
                 (%merge-adjacent-text child)))))
    node))

(defun nav:parse-file-to-stp (path)
  "Parse PATH into an STP document that REMEMBERS where it came from.

   Until 2026-08-19 this was PARSE-FILE-WITH-BASE-URI, and it was the
   ONLY file parse in the core, so everything that wanted a document
   with provenance got an STP one — fn:doc included. That name now
   belongs to the scaffold parse in navigator.lisp; this is the STP
   spelling, defined only when dom-stp is loaded, for the callers that
   go on to use STP's own API on the result (the conformance drivers,
   which read results with stp: calls — see stp-removal-2026-08 for
   why they are a deliberate later increment).

   `cxml:parse-file` returns a document whose `stp:base-uri` is the
   empty string, so anything that later resolves a relative reference
   against it — xsl:include, fn:doc — silently resolves against the
   WORKING DIRECTORY. Setting it here is the whole reason this exists.

   It is also the one place an STP tree is made from a file, so it is
   where the tree's adjacent text is combined (%MERGE-ADJACENT-TEXT,
   2026-10-22).

   A HOST's door: an external subset or entity is fetched only under the
   trust a DOM:PARSE-XML caller grants, DOM:*TRUST-EXTERNAL* (NIL by
   default; NAV:TRUSTED-ENTITY-RESOLVER), and a refusal reaches the caller
   as err:FODC0016, an ERROR (NAV:CALL-WITH-REFUSAL-AS-ERROR). Until
   internal record of 2026-11-22 (decision of 2026-11-21) cxml fetched whatever the trust said."
  (nav:call-with-refusal-as-error
   "nav:parse-file-to-stp"
   (lambda ()
     (let ((doc (cxml:parse-file (namestring path) (stp:make-builder)
                                 :entity-resolver #'nav:trusted-entity-resolver)))
       (setf (stp:base-uri doc) (namestring (merge-pathnames path)))
       (%merge-adjacent-text doc)))))

(defmethod nav:node-p ((x stp:node)) t)

;;; Node type ---------------------------------------------------------

(defmethod nav:node-type ((n stp:document))               :document)
(defmethod nav:node-type ((n stp:element))                :element)
(defmethod nav:node-type ((n stp:attribute))              :attribute)
(defmethod nav:node-type ((n stp:text))                   :text)
(defmethod nav:node-type ((n stp:comment))                :comment)
(defmethod nav:node-type ((n stp:processing-instruction)) :processing-instruction)
(defmethod nav:node-type ((n stp:node))                   :unknown)

;;; Names & namespaces ------------------------------------------------

(defmethod nav:local-name ((n stp:node))       nil)
(defmethod nav:local-name ((n stp:element))    (or (stp:local-name n) ""))
(defmethod nav:local-name ((n stp:attribute))  (or (stp:local-name n) ""))
(defmethod nav:local-name ((n stp:processing-instruction))
  (or (stp:target n) ""))

(defmethod nav:namespace-uri ((n stp:node)) "")
(defmethod nav:namespace-uri ((n stp:element))   (or (stp:namespace-uri n) ""))
(defmethod nav:namespace-uri ((n stp:attribute)) (or (stp:namespace-uri n) ""))

;;; In-scope namespace bindings. STP reconstructs these by walking to
;;; the root, which is exactly the lookup a name test needs and the
;;; reason this is a per-backend method rather than shared code.
(defmethod nav:namespace-uri-for-prefix ((n stp:element) prefix)
  (stp:find-namespace prefix n))

(defmethod nav:namespace-uri-for-prefix ((n stp:attribute) prefix)
  ;; An attribute's bindings are its parent element's: STP scopes
  ;; namespace lookup to elements, and an attribute name test still
  ;; has to resolve its prefix somewhere.
  (let ((parent (stp:parent n)))
    (when parent (stp:find-namespace prefix parent))))

(defmethod nav:namespace-uri-for-prefix ((n stp:document) prefix)
  (let ((de (stp:document-element n)))
    (when de (stp:find-namespace prefix de))))

(defmethod nav:qualified-name ((n stp:node)) "")
(defmethod nav:qualified-name ((n stp:element))
  (or (stp:qualified-name n) ""))
(defmethod nav:qualified-name ((n stp:attribute))
  (or (stp:qualified-name n) ""))

;; A processing instruction's name is its target (XDM 3.1 §6.6.3: its
;; node-name is an xs:QName whose local part is the target, in no
;; namespace), as LOCAL-NAME answers above; the STP:NODE method's "" made
;; name() of a cxml-stp PI "" (internal record of 2026-11-19 S1, internal record of 2026-11-19 R-PI).
(defmethod nav:qualified-name ((n stp:processing-instruction))
  (or (stp:target n) ""))

;;; Tree navigation ---------------------------------------------------

(defmethod nav:parent-node ((n stp:node)) (stp:parent n))
(defmethod nav:parent-node ((n stp:attribute)) (stp:parent n))

(defmethod nav:document-element ((doc stp:document))
  (stp:document-element doc))

(defmethod nav:child-nodes ((n stp:node)) nil)
(defmethod nav:child-nodes ((n stp:element)) (stp:list-children n))
(defmethod nav:child-nodes ((n stp:document))
  (let ((de (stp:document-element n)))
    (cond
      ((null de) nil)
      ;; XSLT RTF wrapper (see xslt/builder.lisp). Treat the document
      ;; as transparently containing the fragment's children so
      ;; `$rtf/foo` works without the caller peeling it.
      ((equal (stp:local-name de) "_xsl-rtf-fragment")
       (stp:list-children de))
      ;; A document node's children are ALL its top-level nodes, not
      ;; just the element: XDM §6.1 puts comments and processing
      ;; instructions that sit before or after the root element here,
      ;; and nowhere else. Returning only the element made them
      ;; unreachable from any expression — `//processing-instruction()`
      ;; found none in a document that has one, and `count(//node())`
      ;; was short by exactly the top-level trivia.
      ;;
      ;; The doctype is excluded because XDM has no node for it: STP
      ;; models it as a child, the data model does not.
      (t (remove-if (lambda (c) (typep c 'stp:document-type))
                    (stp:list-children n))))))

;;; Attributes --------------------------------------------------------

(defmethod nav:attributes ((n stp:node)) nil)
(defmethod nav:attributes ((n stp:element))
  (stp:list-attributes n))

;;; String value ------------------------------------------------------
;;;
;;; stp:string-value already does the recursive text collection per
;;; XPath semantics, so we delegate straight to it.

(defmethod nav:string-value ((n stp:node))
  (stp:string-value n))
(defmethod nav:string-value ((n stp:attribute))
  (stp:value n))


;;; ===================================================================
;;; The piece → STP exit, and the STP canonicaliser
;;; ===================================================================
;;;
;;; Moved here from piece.lisp and canonical.lisp on 2026-08-19, when
;;; the core system stopped depending on cxml-stp. They are read in the
;;; CORE package on purpose — they are the core's own functions
;;; (PIECE-MATERIALIZE-STP is exported from it and has five callers in
;;; src/xslt), and their symbol identity must not change. What changed
;;; is WHEN they are defined: only when the dom-stp system is loaded.
;;; A caller who never materialises to STP never loads it.

(in-package #:cl-xml-vocabularies/dom)

(defun piece-materialize-stp (root)
  "ROOT (the document piece-node) as a fresh STP document rooted at an
   `_xsl-result` wrapper — the same shape builder-finish receives from
   the tree builder."
  (let* ((wrapper (cxml-stp:make-element "_xsl-result"))
         (doc (cxml-stp:make-document wrapper))
         (pd (pn-document root)))
    (dolist (child (child-nodes root))
      (let ((converted (piece-record-to-stp pd child)))
        (when converted (cxml-stp:append-child wrapper converted))))
    doc))

(defun piece-record-to-stp (pd node)
  (ecase (node-type node)
    (:element
     (let* ((name (pn-name node))
            (prefix (first name)) (local (second name)) (uri (third name))
            (element (if (plusp (length uri))
                         (cxml-stp:make-element
                          (if (plusp (length prefix))
                              (concatenate 'string prefix ":" local)
                              local)
                          uri)
                         (cxml-stp:make-element local))))
       (dolist (binding (gethash (pn-index node) (pd-ns-declarations pd)))
         ;; A declaration the element's own name already makes is
         ;; STP's to reject; skip it the way append-namespace's
         ;; callers do.
         (unless (equal (car binding) prefix)
           (ignore-errors
            (cxml-stp:add-extra-namespace element
                                          (car binding) (cdr binding)))))
       (dolist (attribute (attributes node))
         (let* ((a-name (pn-name attribute))
                (a-prefix (first a-name)) (a-local (second a-name))
                (a-uri (third a-name))
                (value (string-value attribute)))
           (cxml-stp:add-attribute
            element
            (if (plusp (length a-uri))
                (cxml-stp:make-attribute value
                                         (if (plusp (length a-prefix))
                                             (concatenate 'string a-prefix
                                                          ":" a-local)
                                             a-local)
                                         a-uri)
                (cxml-stp:make-attribute value a-local)))))
       (let ((mark (gethash (pn-index node) (pd-non-inheriting pd))))
         (case mark
           ((t) (mark-non-inheriting element))
           ((:local :withheld) (mark-local-namespaces element mark))
           ;; a copy that inherits nothing (PB-MARK-COPY-NOT-INHERITING):
           ;; the same value in the STP table, read by its walk
           ((:root :local-root)
            (setf (gethash element *non-inheriting-elements*) mark))))
       (dolist (child (child-nodes node))
         (let ((converted (piece-record-to-stp pd child)))
           (when converted (cxml-stp:append-child element converted))))
       element))
    (:text (cxml-stp:make-text (string-value node)))
    (:comment (cxml-stp:make-comment (string-value node)))
    (:processing-instruction
     (cxml-stp:make-processing-instruction (or (local-name node) "")
                                           (string-value node)))
    ((:attribute :namespace :document) nil)))

(defun stp-emit-events (node handler)
  "Drive HANDLER from an STP node. The one dependency-carrying function
   here; everything above is substrate-neutral."
  (etypecase node
    (stp:document
     (xml-start-document handler)
     (stp:do-children (child node) (stp-emit-events child handler))
     (xml-end-document handler))
    (stp:element
     (let ((prefix (stp:namespace-prefix node))
           (local (stp:local-name node))
           (uri (stp:namespace-uri node))
           (namespaces '())
           (attributes '()))
       (stp:map-extra-namespaces
        (lambda (p u) (push (cons p u) namespaces)) node)
       (dolist (a (stp:list-attributes node))
         (push (list (stp:namespace-prefix a) (stp:local-name a)
                     (stp:namespace-uri a) (stp:value a))
               attributes))
       (xml-start-element handler prefix local uri
                          (nreverse namespaces) (nreverse attributes))
       (stp:do-children (child node) (stp-emit-events child handler))
       (xml-end-element handler prefix local uri)))
    (stp:text (xml-text handler (stp:data node)))
    (stp:comment (xml-comment handler (stp:data node)))
    (stp:processing-instruction
     (xml-processing-instruction handler (stp:target node) (stp:data node)))
    (stp:node nil)))

(defun stp-to-c14n-octets (node &key with-comments)
  "An STP node in Canonical XML 1.0 form, as octets — the independent
   counterpart to PIECE-TO-C14N-OCTETS."
  (let ((h (make-c14n-handler :with-comments with-comments)))
    (stp-emit-events node h)
    (c14n-result h)))

(defun stp-to-c14n-string (node &key with-comments)
  (cl-xml-vocabularies/text:decode-octets (stp-to-c14n-octets node :with-comments with-comments)))