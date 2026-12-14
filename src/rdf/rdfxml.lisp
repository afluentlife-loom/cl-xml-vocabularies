;;;; rdfxml.lisp — RDF/XML 1.1 parser (RDF Phase 3).
;;;;
;;;; W3C Recommendation: https://www.w3.org/TR/rdf-syntax-grammar/
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Strategy
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The document is parsed into a DOM and we walk that DOM emitting
;;;; triples. The grammar is a tree-walk rather than a flat tokeniser
;;;; like Turtle — RDF/XML is genuinely XML-shaped, so XML parsing is
;;;; the right substrate.
;;;;
;;;; That DOM is OURS since 2026-08-18: `nav:parse-xml` (the scaffold
;;;; reader) and the navigator protocol, not `cxml:parse` into
;;;; cxml-stp. The walk never depended on STP's REPRESENTATION — only
;;;; on its accessors, and the navigator has the same ones — so this
;;;; is an accessor swap, not a rewrite of the grammar.
;;;;
;;;; Two places needed more than a rename, and both are recorded in
;;;; the shim below: an element's PREFIX (the navigator answers
;;;; `qualified-name`, not `namespace-prefix`) and the namespaces
;;;; DECLARED ON one element as opposed to in scope at it (the
;;;; navigator answers the latter; the former is the difference
;;;; against the parent).
;;;;
;;;; The reader handles the common production rules:
;;;;
;;;;   - rdf:RDF root with xmlns declarations
;;;;   - rdf:Description with rdf:about / rdf:nodeID / rdf:ID, and
;;;;     plain (anonymous bnode) form
;;;;   - typed-node element: `<ex:Foo rdf:about="...">`
;;;;     emits `<subject> rdf:type ex:Foo`
;;;;   - Property elements with rdf:resource / rdf:nodeID / text /
;;;;     nested subject
;;;;   - rdf:datatype / xml:lang on property elements
;;;;   - rdf:parseType="Resource" — anonymous bnode for the property's
;;;;     value, with the property element's children as its properties
;;;;   - rdf:parseType="Collection" — RDF-list expansion
;;;;   - Property attribute shortcut: `<ex:Foo ex:p="literal">`
;;;;
;;;; Deferred (would warrant a v3.5):
;;;;
;;;;   - rdf:parseType="Literal" (XML literal)
;;;;   - rdf:li / Containers (Bag / Seq / Alt)
;;;;   - Reification (rdf:bagID, rdf:Statement)
;;;;
;;;; The first three account for the most-common production patterns
;;;; in real-world RDF/XML; the deferred features are rarer.

(in-package #:cl-xml-vocabularies/rdf)

;;; ===================================================================
;;; Navigator shim
;;; ===================================================================
;;;
;;; Three accessors STP has and the navigator spells differently, kept
;;; here rather than pushed into src/dom: they are this reader's
;;; convenience, and two of them are RDF/XML-specific readings of a
;;; general question. If a third consumer wants them, that is the
;;; moment to promote them, not before.

(declaim (inline rx-element-p rx-text-p))

(defun rx-element-p (node)
  (eq :element (nav:node-type node)))

(defun rx-text-p (node)
  (eq :text (nav:node-type node)))

(defun rx-prefix (node)
  "NODE's namespace prefix, or \"\" — STP's NAMESPACE-PREFIX.

   The navigator does not expose a prefix directly; it exposes
   QUALIFIED-NAME, which carries it. Deriving it here rather than
   adding a protocol method because the two agree exactly, including
   the empty-prefix case (`plain` → \"\", matching STP)."
  (let* ((qn (nav:qualified-name node))
         (colon (and qn (position #\: qn))))
    (if colon (subseq qn 0 colon) "")))

(defun rx-attribute-value (element local-name namespace-uri)
  "ELEMENT's attribute named LOCAL-NAME in NAMESPACE-URI, or NIL —
   STP's ATTRIBUTE-VALUE."
  (let ((attr (find-if (lambda (a)
                         (and (string= (nav:local-name a) local-name)
                              (equal (or (nav:namespace-uri a) "")
                                     (or namespace-uri ""))))
                       (nav:axis-attribute element))))
    (and attr (nav:string-value attr))))

(defun rx-declared-namespaces (element)
  "The namespace bindings DECLARED ON ELEMENT — the prefixes in scope
   here that were not already in scope at its parent.

   STP stores declarations per element, so the old code could read
   them straight off (NAMESPACE-PREFIX for the element's own, plus
   MAP-EXTRA-NAMESPACES for the rest). The navigator answers the more
   useful general question — what is IN SCOPE — from which
   declared-here is the difference against the parent. Exact, and it
   needs no addition to the protocol.

   ▶ Order matters here and is not incidental: IN-SCOPE-NAMESPACES
   depends on it, and through it the W3C XMLLiteral canonicalisation
   tests (xml-canon-test001/002), which pin the order prefixes appear
   in a serialised literal."
  (let* ((parent (nav:parent-node element))
         (outer (and parent (rx-element-p parent)
                     (nav:in-scope-namespace-bindings parent))))
    (remove-if (lambda (binding)
                 (let ((prior (assoc (car binding) outer :test #'equal)))
                   (and prior (equal (cdr prior) (cdr binding)))))
               (nav:in-scope-namespace-bindings element))))

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition rdfxml-syntax-error (rdf-error)
  ((source :initarg :source :reader rdfxml-syntax-error-source :initform nil))
  (:report (lambda (c s)
             (format s "RDF/XML syntax error~@[ in ~A~]: ~A"
                     (rdfxml-syntax-error-source c)
                     (rdf-error-message c)))))

;;; ===================================================================
;;; Reader entry points
;;; ===================================================================

(defvar *rdfxml-seen-ids* nil
  "Per-parse table mapping `base#id` IRI strings → T. Populated by
   subject-from-element when a rdf:ID attribute appears; the second
   occurrence raises rdfxml-syntax-error per §6.1.3 (rdf:ID values
   must be unique within a document).")

(defun read-rdfxml (source &key base-iri)
  "Read RDF/XML from SOURCE; return an rdf:graph.

   SOURCE may be any of:
   - a pathname / namestring — cxml will open it as a binary stream.
   - a binary input stream — passed through.
   - a character input stream — drained to a string at this seam
     before handing to cxml. This lets callers `with-open-file` a
     character stream uniformly across all RDF readers (Turtle, NT,
     RDF/XML) without special-casing element-type by parser identity
     at the call site. Symmetric with read-turtle's signature;
     retires the rdf-suite v0.5 driver band-aid that dispatched on
     parser identity.
   - a string — passed through.

   BASE-IRI is the resolution base for relative IRIs."
  (let* ((normalized
           (cond
             ((and (streamp source)
                   (subtypep (stream-element-type source) 'character))
              (with-output-to-string (out)
                (loop for ch = (read-char source nil nil)
                      while ch do (write-char ch out))))
             (t source)))
         (doc (nav:parse-xml normalized))
         (root (nav:document-element doc))
         (graph (make-graph))
         (*rdfxml-seen-ids* (make-hash-table :test 'equal)))
    (parse-rdf-root root graph base-iri)
    graph))

(defun read-rdfxml-from-string (string &key base-iri)
  "Convenience: parse RDF/XML from a string."
  (let ((doc (nav:parse-xml string))
        (*rdfxml-seen-ids* (make-hash-table :test 'equal)))
    (let ((graph (make-graph)))
      (parse-rdf-root (nav:document-element doc) graph base-iri)
      graph)))

;;; ===================================================================
;;; Namespace constants
;;; ===================================================================

(defparameter +rdfxml-rdf-ns+
  "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

(defparameter +xml-ns+ "http://www.w3.org/XML/1998/namespace")

(defun rdf-syntax-iri (local) (concatenate 'string +rdfxml-rdf-ns+ local))

;;; ===================================================================
;;; DOM walking
;;; ===================================================================

;;; ===================================================================
;;; RDF/XML §5.1 — forbidden vocabulary terms by position
;;; ===================================================================
;;;
;;; coreSyntaxTerms: never allowed as element type (subject OR
;;;   property). They're attributes / syntax markers only.
;;; syntaxTerms = coreSyntaxTerms + Description + li. Description
;;;   can only be a node-element; li can only be a property-element.
;;; oldTerms: removed from RDF/XML 1.1 — must produce error.

(defparameter +rdfxml-core-syntax-terms+
  '("RDF" "ID" "about" "parseType" "resource" "nodeID" "datatype"))

(defparameter +rdfxml-old-terms+
  '("aboutEach" "aboutEachPrefix" "bagID"))

(defun rdfxml-forbidden-as-node-element-p (local)
  "Per §5.1: coreSyntaxTerms + 'li' + oldTerms are forbidden as
   node-element types. ('Description' IS allowed as a node-element.)"
  (or (member local +rdfxml-core-syntax-terms+ :test #'string=)
      (string= local "li")
      (member local +rdfxml-old-terms+ :test #'string=)))

(defun rdfxml-forbidden-as-property-element-p (local)
  "Per §5.1: coreSyntaxTerms + 'Description' + oldTerms are forbidden
   as property-element types. ('li' IS allowed as a property-element
   — it's how Container membership is expressed.)"
  (or (member local +rdfxml-core-syntax-terms+ :test #'string=)
      (string= local "Description")
      (member local +rdfxml-old-terms+ :test #'string=)))

(defun rdfxml-forbidden-as-attribute-p (local)
  "Per §5.1: oldTerms + rdf:li are forbidden as RDF-namespace
   attributes (e.g. rdf:aboutEach='...' or rdf:li='1' is an error).
   Within the RDF namespace, only the recognised attribute terms are
   valid; we permit the rdf:_n container membership predicate names
   (rdf:_1, rdf:_2, ...) per §5.1."
  (or (member local +rdfxml-old-terms+ :test #'string=)
      (string= local "li")))

(define-condition rdfxml-vocabulary-misuse-error (rdfxml-syntax-error)
  ((term :initarg :term :reader rdfxml-vocabulary-misuse-error-term)
   (position :initarg :position :reader rdfxml-vocabulary-misuse-error-position))
  (:report (lambda (c s)
             (format s "RDF/XML §5.1 violation: rdf:~A not allowed as ~A"
                     (rdfxml-vocabulary-misuse-error-term c)
                     (rdfxml-vocabulary-misuse-error-position c)))))

(defun rdfxml-vocabulary-error (term position)
  (error 'rdfxml-vocabulary-misuse-error
         :term term :position position
         :message (format nil "rdf:~A in ~A position" term position)))

(defun effective-base-iri (elt base-iri)
  "Per XML Base / RDF/XML §5.3: if ELT carries `xml:base`, resolve
   it against BASE-IRI (RFC 3986 §5.3) and return the result.
   Otherwise return BASE-IRI unchanged. Applied at every element
   visit so descendants inherit the closest enclosing xml:base."
  (let ((xb (rx-attribute-value elt "base" +xml-ns+)))
    (cond
      ((null xb) base-iri)
      ((null base-iri) xb)
      (t (resolve-iri-reference xb base-iri)))))

(defun parse-rdf-root (root graph base-iri)
  "Process the document element. The standard form is `<rdf:RDF>`,
   but RDF/XML §7.2.10 allows omitting the wrapper when there's a
   single subject element — handle both."
  (let ((base (effective-base-iri root base-iri)))
    (cond
      ((rdf-element-p root "RDF")
       (dolist (child (nav:child-nodes root))
         (when (rx-element-p child)
           (parse-subject-element child graph base))))
      (t
       ;; Single-element form: the root IS the subject.
       (parse-subject-element root graph base)))))

(defun parse-subject-element (elt graph base-iri)
  "Parse a node-element (subject element). Returns the SUBJECT term.

   The element's local-name + namespace determines its type:
     - rdf:Description → no type assertion
     - any other → emits `<subject> rdf:type <element-iri>`

   The subject is resolved from rdf:about / rdf:nodeID / rdf:ID, or
   defaulting to a fresh anonymous bnode if none are present.

   Property attributes (those NOT in rdf core) become literal-valued
   property triples — RDF/XML §7.2.21 @property-triples.

   §5.1 @subject-vocabulary-check vocabulary check: certain RDF terms are forbidden as
   node-element types (coreSyntaxTerms + 'li' + oldTerms)."
  ;; §5.1 @forbidden-node-types — forbidden node-element types.
  (when (string= (nav:namespace-uri elt) +rdfxml-rdf-ns+)
    (let ((local (nav:local-name elt)))
      (when (rdfxml-forbidden-as-node-element-p local)
        (rdfxml-vocabulary-error local "node-element"))))
  ;; §5.1 @forbidden-oldterm-attributes — forbidden attributes (oldTerms used as rdf: attributes).
  (dolist (attr (nav:axis-attribute elt))
    (when (and (string= (nav:namespace-uri attr) +rdfxml-rdf-ns+)
               (rdfxml-forbidden-as-attribute-p (nav:local-name attr)))
      (rdfxml-vocabulary-error (nav:local-name attr) "attribute")))
  (let* ((base-iri (effective-base-iri elt base-iri))
         (subject (subject-from-element elt base-iri))
         (elt-iri (element-name-iri elt)))
    ;; If element is not rdf:Description, emit rdf:type triple
    (unless (rdf-element-p elt "Description")
      (graph-add-triple graph subject (rdf-syntax-iri "type") elt-iri))
    ;; Property attributes (other than rdf core).
    ;; Special case: `rdf:type="iri"` is a propAttr per §7.2.25
    ;; — produces `subject rdf:type <iri>` (IRI object, not literal).
    ;; rdf-attribute-skipped-p excludes "type" from the generic literal
    ;; emission; we handle it explicitly here.
    (dolist (attr (nav:axis-attribute elt))
      (cond
        ((and (string= (nav:namespace-uri attr) +rdfxml-rdf-ns+)
              (string= (nav:local-name attr) "type"))
         (graph-add-triple graph subject
                           (rdf-syntax-iri "type")
                           (nav:string-value attr)))
        (t
         (let ((attr-iri (attribute-iri attr)))
           (when (and attr-iri (not (rdf-attribute-skipped-p attr)))
             (let ((lex (nav:string-value attr))
                   (lang (element-xml-lang elt)))
               (graph-add-triple graph subject attr-iri
                                 (cond
                                   (lang (lang-literal lex lang))
                                   (t (plain-literal lex))))))))))
    ;; Property elements. Track li-counter per subject — each
    ;; <rdf:li> child becomes rdf:_N where N is its position among
    ;; siblings (1-indexed). Per RDF/XML §7.2.13 / §7.2.21 @sibling-index.
    (let ((li-counter 0))
      (dolist (child (nav:child-nodes elt))
        (when (rx-element-p child)
          (let ((li-pos (when (rdf-element-p child "li")
                          (incf li-counter))))
            (parse-property-element child subject graph base-iri li-pos)))))
    subject))

(defun parse-property-element (elt parent-subject graph base-iri
                               &optional li-pos)
  "Parse one property element child of a subject. The element name
   becomes the predicate IRI. The value comes from one of:
     - rdf:resource attribute     → IRI object
     - rdf:nodeID attribute       → bnode object
     - rdf:parseType=\"Resource\" → fresh anonymous bnode subject for
                                    the property's children
     - rdf:parseType=\"Collection\" → RDF-list expansion
     - nested subject element     → that subject as object
     - text content (with rdf:datatype / xml:lang)  → literal object

   §7.2.18 'Production parseTypeResourcePropertyElt' is the source.

   §5.1 @property-vocabulary-check vocabulary check: certain RDF terms are forbidden as
   property-element types (coreSyntaxTerms + 'Description' + oldTerms).

   LI-POS: when ELT is `<rdf:li>`, this is its 1-indexed position
   among `<rdf:li>` siblings. The predicate is rewritten to
   `rdf:_<LI-POS>` per §7.2.13."
  ;; §5.1 @forbidden-property-types — forbidden property-element types.
  (when (string= (nav:namespace-uri elt) +rdfxml-rdf-ns+)
    (let ((local (nav:local-name elt)))
      (when (rdfxml-forbidden-as-property-element-p local)
        (rdfxml-vocabulary-error local "property-element"))))
  ;; §5.1 @forbidden-property-attributes — forbidden attributes on property elements too.
  (dolist (attr (nav:axis-attribute elt))
    (when (and (string= (nav:namespace-uri attr) +rdfxml-rdf-ns+)
               (rdfxml-forbidden-as-attribute-p (nav:local-name attr)))
      (rdfxml-vocabulary-error (nav:local-name attr) "attribute")))
  (let* ((base-iri (effective-base-iri elt base-iri))
         (predicate (if li-pos
                        (rdf-syntax-iri (format nil "_~D" li-pos))
                        (element-name-iri elt)))
         (resource (rdf-attribute-value elt "resource"))
         (node-id (rdf-attribute-value elt "nodeID"))
         (datatype (rdf-attribute-value elt "datatype"))
         (parse-type (rdf-attribute-value elt "parseType"))
         (rdf-id (rdf-attribute-value elt "ID"))
         (lang (element-xml-lang elt))
         (children-elements (loop for c in (nav:child-nodes elt)
                                   when (rx-element-p c)
                                   collect c))
         (text (text-content-of elt)))
    ;; §5.4: property element can have at most one of rdf:resource /
    ;; rdf:nodeID / rdf:parseType (and rdf:datatype is exclusive with
    ;; parseType).
    (when (> (count-if-not #'null (list resource node-id parse-type)) 1)
      (error 'rdfxml-syntax-error
             :message "property element has more than one of rdf:resource/rdf:nodeID/rdf:parseType"))
    ;; §6.1.3: rdf:nodeID / rdf:ID must be valid NCNames at this level too.
    (when (and node-id (not (valid-xml-ncname-p node-id)))
      (error 'rdfxml-syntax-error
             :message (format nil "rdf:nodeID '~A' is not a valid XML NCName" node-id)))
    (when (and rdf-id (not (valid-xml-ncname-p rdf-id)))
      (error 'rdfxml-syntax-error
             :message (format nil "rdf:ID '~A' is not a valid XML NCName" rdf-id)))
    (cond
      ;; rdf:resource — IRI object
      (resource
       (let ((obj (resolve-iri-string resource base-iri)))
         (graph-add-triple graph parent-subject predicate obj)
         (parse-property-attributes elt parent-subject predicate obj graph)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate obj)))
      ;; rdf:nodeID — bnode object
      (node-id
       (let ((obj (make-blank-node :label node-id)))
         (graph-add-triple graph parent-subject predicate obj)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate obj)))
      ;; parseType="Resource" — anonymous bnode + property element's
      ;; children become its properties
      ((and parse-type (string= parse-type "Resource"))
       (let ((bnode (new-blank-node "rdfxml"))
             (li-counter 0))
         (graph-add-triple graph parent-subject predicate bnode)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate bnode)
         (dolist (gc (nav:child-nodes elt))
           (when (rx-element-p gc)
             (let ((li-pos (when (rdf-element-p gc "li")
                             (incf li-counter))))
               (parse-property-element gc bnode graph base-iri li-pos))))))
      ;; parseType="Literal" — element content is treated as an XML
      ;; literal (datatype rdf:XMLLiteral). For simple text-only
      ;; content we emit the text as-is; nested-element content
      ;; should be exclusive-canonicalised per XC14N (TODO — see
      ;; xml-canon-test001/002). Pure-text suffices for §7.2.25
      ;; rdf:li / containers test004.
      ((and parse-type (string= parse-type "Literal"))
       (let* ((xml-content (xml-literal-content elt))
              (obj (typed-literal xml-content
                                  (rdf-syntax-iri "XMLLiteral"))))
         (graph-add-triple graph parent-subject predicate obj)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate obj)))
      ;; parseType="Collection" — RDF-list of nested subjects
      ((and parse-type (string= parse-type "Collection"))
       (let* ((items (mapcar (lambda (c) (parse-subject-element c graph base-iri))
                             children-elements))
              (list-head (build-rdf-list items graph)))
         (graph-add-triple graph parent-subject predicate list-head)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate list-head)))
      ;; Nested subject element(s)
      (children-elements
       ;; If multiple children, they all become objects of the same
       ;; predicate (RDF/XML §7.2.16)
       (dolist (child children-elements)
         (let ((obj (parse-subject-element child graph base-iri)))
           (graph-add-triple graph parent-subject predicate obj)
           (maybe-emit-reification graph rdf-id base-iri
                                   parent-subject predicate obj))))
      ;; Property attributes without nested children/resource/nodeID:
      ;; §7.2.21 — `<pred attr1="v1" attr2="v2"/>` creates a fresh
      ;; bnode object with the attributes as its properties.
      ((and (null children-elements)
            (zerop (length text))
            (some (lambda (a)
                    (let ((iri (attribute-iri a)))
                      (and iri (not (rdf-attribute-skipped-p a)))))
                  (nav:axis-attribute elt)))
       (let ((obj (new-blank-node "rdfxml")))
         (graph-add-triple graph parent-subject predicate obj)
         (parse-property-attributes elt parent-subject predicate obj graph)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate obj)))
      ;; Otherwise a literal — text content with optional datatype/lang
      (t
       (let ((obj (cond
                    (datatype (typed-literal text datatype))
                    (lang (lang-literal text lang))
                    (t (plain-literal text)))))
         (graph-add-triple graph parent-subject predicate obj)
         (maybe-emit-reification graph rdf-id base-iri
                                 parent-subject predicate obj))))))

(defun maybe-emit-reification (graph rdf-id base-iri subj pred obj)
  "RDF/XML §7.2.13: if a property element carries `rdf:ID='foo'`,
   emit 4 additional triples that reify the statement under
   `<base#foo>`:
     <base#foo> rdf:type rdf:Statement
     <base#foo> rdf:subject <subj>
     <base#foo> rdf:predicate <pred>
     <base#foo> rdf:object <obj>
   No-op when RDF-ID is NIL."
  (when rdf-id
    (let ((stmt (resolve-iri-string (concatenate 'string "#" rdf-id) base-iri)))
      (graph-add-triple graph stmt (rdf-syntax-iri "type")
                        (rdf-syntax-iri "Statement"))
      (graph-add-triple graph stmt (rdf-syntax-iri "subject") subj)
      (graph-add-triple graph stmt (rdf-syntax-iri "predicate") pred)
      (graph-add-triple graph stmt (rdf-syntax-iri "object") obj))))

(defun parse-property-attributes (elt subject predicate object graph)
  "Property attributes on a property element (§7.2.21) attach to the
   *object*, not the parent subject. Used for `<ex:p rdf:resource=...
   ex:q=\"value\"/>` patterns. Each non-rdf-core attribute becomes
   `<object> attr-iri \"value\"` ."
  (declare (ignore subject predicate))
  (dolist (attr (nav:axis-attribute elt))
    (let ((attr-iri (attribute-iri attr)))
      (when (and attr-iri (not (rdf-attribute-skipped-p attr)))
        (graph-add-triple graph object attr-iri
                          (plain-literal (nav:string-value attr)))))))

;;; ===================================================================
;;; Subject / IRI / attribute helpers
;;; ===================================================================

(defun xml-ncname-start-char-p (c)
  "XML 1.0 NCName start char: Letter | '_'. Same Unicode ranges as
   Turtle PN_CHARS_BASE (which we already have); excludes combining
   marks (which can be later NameChars but not starts)."
  (turtle-name-start-char-p c))

(defun xml-ncname-char-p (c)
  "XML 1.0 NameChar (excluding ':'): start-char | digit | '.' | '-'
   | combining-mark | #x00B7 | extender. Same as Turtle PN_CHARS
   plus '.'."
  (and c (or (turtle-name-char-p c) (eql c #\.))))

(defun valid-xml-ncname-p (str)
  "Validate that STR is a syntactically valid XML 1.0 NCName: starts
   with NameStartChar (no `:`), continues with NameChar (no `:`)."
  (and str (plusp (length str))
       (xml-ncname-start-char-p (char str 0))
       (loop for i from 1 below (length str)
             always (xml-ncname-char-p (char str i)))
       (not (find #\: str))))

(defun subject-from-element (elt base-iri)
  "Determine the subject term of a node element. Per §7.2.11:
     rdf:about='X'       → IRI X (resolved against base if relative)
     rdf:nodeID='label'  → blank-node with that label
     rdf:ID='id'         → IRI base#id (fragment-relative)
     none                → fresh anonymous bnode

   §6.1.3 @rdf-id-is-ncname / 7.2.16: rdf:ID's value must be a valid XML NCName.
   Per RDF/XML §5.4 @at-most-one-identifier: a Description can carry at most ONE of rdf:about /
   rdf:nodeID / rdf:ID."
  (let ((about (rdf-attribute-value elt "about"))
        (node-id (rdf-attribute-value elt "nodeID"))
        (rdf-id (rdf-attribute-value elt "ID")))
    ;; RDF/XML §5.4 @identifier-check: at most one identifier attribute.
    (when (> (count-if-not #'null (list about node-id rdf-id)) 1)
      (error 'rdfxml-syntax-error
             :message "node-element has more than one of rdf:about/rdf:nodeID/rdf:ID"))
    ;; §6.1.3 @check-rdf-id: rdf:ID must be a valid NCName.
    (when (and rdf-id (not (valid-xml-ncname-p rdf-id)))
      (error 'rdfxml-syntax-error
             :message (format nil "rdf:ID '~A' is not a valid XML NCName" rdf-id)))
    ;; §6.1.3 @check-rdf-nodeid: rdf:nodeID must be a valid NCName (blank-node labels follow NCName).
    (when (and node-id (not (valid-xml-ncname-p node-id)))
      (error 'rdfxml-syntax-error
             :message (format nil "rdf:nodeID '~A' is not a valid XML NCName" node-id)))
    (cond
      (about (resolve-iri-string about base-iri))
      (node-id (make-blank-node :label node-id))
      (rdf-id
       ;; §6.1.3 @rdf-id-unique: rdf:ID values must be UNIQUE within a document.
       ;; Track resolved-IRI strings in *rdfxml-seen-ids* and error
       ;; on second occurrence (W3C rdfms-difference-between-ID-and-
       ;; about-error1 negative-syntax test).
       (let ((iri (resolve-iri-string (concatenate 'string "#" rdf-id) base-iri)))
         (when (and *rdfxml-seen-ids* (gethash iri *rdfxml-seen-ids*))
           (error 'rdfxml-syntax-error
                  :message (format nil "duplicate rdf:ID '~A' (resolved to ~A)"
                                   rdf-id iri)))
         (when *rdfxml-seen-ids*
           (setf (gethash iri *rdfxml-seen-ids*) t))
         iri))
      (t (new-blank-node "rdfxml")))))

(defun rdf-attribute-value (elt local-name)
  "Read an attribute on ELT in the rdf: namespace by local-name."
  (rx-attribute-value elt local-name +rdfxml-rdf-ns+))

(defun element-name-iri (elt)
  "The element's full IRI = namespace-uri + local-name."
  (concatenate 'string
               (or (nav:namespace-uri elt) "")
               (nav:local-name elt)))

(defun attribute-iri (attr)
  "Full IRI of an attribute. Returns NIL if attribute has no
   namespace (e.g. `xmlns` itself)."
  (let ((ns (nav:namespace-uri attr)))
    (when (and ns (plusp (length ns)))
      (concatenate 'string ns (nav:local-name attr)))))

(defun rdf-element-p (elt local-name)
  "True iff ELT is in the rdf: namespace and has the given local-name."
  (and (rx-element-p elt)
       (string= (nav:local-name elt) local-name)
       (string= (nav:namespace-uri elt) +rdfxml-rdf-ns+)))

(defun rdf-attribute-skipped-p (attr)
  "True iff ATTR is one we should NOT emit as a property triple —
   structural attributes (rdf:about / rdf:resource / rdf:nodeID /
   rdf:ID / rdf:datatype / rdf:parseType) and xml:lang / xmlns:*."
  (let ((ns (nav:namespace-uri attr))
        (local (nav:local-name attr)))
    (or
     ;; xmlns declarations
     (string= ns "http://www.w3.org/2000/xmlns/")
     (string= local "xmlns")
     ;; xml:lang / xml:base / xml:*
     (string= ns +xml-ns+)
     ;; rdf:* structural attributes
     (and (string= ns +rdfxml-rdf-ns+)
          (member local '("about" "resource" "nodeID" "ID"
                           "datatype" "parseType" "type")
                  :test #'string=)))))

(defun element-xml-lang (elt)
  "Return the xml:lang in effect for ELT — explicit on the element,
   or inherited from any ancestor."
  (let ((lang nil)
        (cursor elt))
    (loop while (and cursor (rx-element-p cursor))
          for attr = (rx-attribute-value cursor "lang" +xml-ns+)
          do (when attr (setf lang attr) (return))
             (setf cursor (nav:parent-node cursor)))
    (and lang (plusp (length lang)) lang)))

(defun text-content-of (elt)
  "Concatenate all text-node children of ELT into a single string."
  (with-output-to-string (s)
    (dolist (c (nav:child-nodes elt))
      (when (rx-text-p c)
        (write-string (nav:string-value c) s)))))

(defun in-scope-namespaces (elt)
  "Walk parent chain of ELT and collect every xmlns:prefix declaration
   in scope. Returns an alist of (prefix . uri), source-document order
   preserved (outermost ancestor's declarations first).

   The per-ancestor walk survives the move off cxml-stp even though
   the navigator could answer the whole question in one call, and the
   reason is ORDER. `nav:in-scope-namespace-bindings` on ELT alone
   gives the right SET, but this function's contract is a sequence —
   outermost ancestor's declarations first — and the W3C XMLLiteral
   canonicalisation tests (xml-canon-test001/002) assert on it:
   they expect rdf before eg because rdf was declared first on
   rdf:RDF. Collapsing the walk would have kept every test that
   checks membership passing and broken exactly those two."
  (let ((seen (make-hash-table :test 'equal))
        (per-ancestor nil)
        (cursor elt))
    (loop while (and cursor (rx-element-p cursor))
          do (let ((this-decls nil))
               ;; Element's own namespace (rdf:RDF uses prefix=rdf)
               (let ((prefix (rx-prefix cursor))
                     (uri (nav:namespace-uri cursor)))
                 (when (and prefix uri (plusp (length prefix))
                            (not (gethash prefix seen)))
                   (setf (gethash prefix seen) t)
                   (push (cons prefix uri) this-decls)))
               ;; Everything else DECLARED on this element — including
               ;; the declared-but-not-used-by-this-element case
               ;; (xmlns:eg on rdf:RDF when only the element itself
               ;; uses rdf:), which was STP's MAP-EXTRA-NAMESPACES.
               (dolist (binding (rx-declared-namespaces cursor))
                 (let ((prefix (car binding)) (uri (cdr binding)))
                   (when (and (stringp prefix) (plusp (length prefix))
                              (not (gethash prefix seen)))
                     (setf (gethash prefix seen) t)
                     (push (cons prefix uri) this-decls))))
               (push (nreverse this-decls) per-ancestor))
             (setf cursor (nav:parent-node cursor)))
    ;; per-ancestor is built via push, so its head is the LAST iter
    ;; (outermost ancestor). That's already the order we want — outer-
    ;; first matches source-document declaration order, which is what
    ;; the W3C XMLLiteral tests expect (xml-canon-test001/002 list rdf
    ;; before eg because rdf was declared first on rdf:RDF).
    (apply #'append per-ancestor)))

(defun xml-literal-content (elt)
  "Serialise ELT's children as an XML literal per rdf:parseType=Literal.
   For pure-text content we emit the text directly. Element-bearing
   content gets in-scope ancestor namespaces inlined on the top
   serialised element — matches the W3C test expectations (xml-canon-
   test001/002) which were written against the SAX-1.0 inclusive-C14N
   convention. That is not what the RDF 1.1 text specifies: RDF/XML §7.2.17
   (parseTypeLiteralPropertyElt) makes the literal's lexical form
   fn:serialize of the content, not a canonical XML form."
  (let ((inherited (in-scope-namespaces elt)))
    (with-output-to-string (s)
      (dolist (c (nav:child-nodes elt))
        (cond
          ((rx-text-p c) (write-string (nav:string-value c) s))
          ((rx-element-p c)
           (emit-literal-element-into s c inherited)))))))

(defun emit-literal-element-into (s elt &optional inherited-namespaces)
  "Emit ELT into S as XML. If INHERITED-NAMESPACES is non-NIL, those
   xmlns:prefix=\"uri\" decls are inlined on this element's open tag
   (used for the top element of an XMLLiteral)."
  (let* ((qname (nav:local-name elt))
         (prefix (rx-prefix elt))
         (open (if (and prefix (plusp (length prefix)))
                   (format nil "~A:~A" prefix qname)
                   qname)))
    (write-string "<" s) (write-string open s)
    ;; Inherited namespaces FIRST, in declaration order. They precede
    ;; the element's own attributes per the test expectations.
    (dolist (ns inherited-namespaces)
      (format s " xmlns:~A=\"~A\"" (car ns) (cdr ns)))
    (dolist (attr (nav:axis-attribute elt))
      ;; Skip xmlns:* attrs to avoid double-emission when this element
      ;; declares one inherited (rare but handles re-declaration).
      (unless (string= (or (nav:namespace-uri attr) "")
                       "http://www.w3.org/2000/xmlns/")
        (let ((aname (nav:local-name attr))
              (aprefix (rx-prefix attr)))
          (write-string " " s)
          (if (and aprefix (plusp (length aprefix)))
              (format s "~A:~A" aprefix aname)
              (write-string aname s))
          (write-string "=\"" s)
          (loop for ch across (nav:string-value attr) do
            (case ch
              (#\& (write-string "&amp;" s))
              (#\" (write-string "&quot;" s))
              (#\< (write-string "&lt;" s))
              (#\> (write-string "&gt;" s))
              (t (write-char ch s))))
          (write-string "\"" s))))
    (let ((children (nav:child-nodes elt)))
      (cond
        ((null children)
         (write-string "></" s) (write-string open s) (write-string ">" s))
        (t
         (write-string ">" s)
         (dolist (c children)
           (cond
             ((rx-text-p c)
              (loop for ch across (nav:string-value c) do
                (case ch
                  (#\& (write-string "&amp;" s))
                  (#\< (write-string "&lt;" s))
                  (#\> (write-string "&gt;" s))
                  (t (write-char ch s)))))
             ((rx-element-p c)
              ;; Inner elements don't re-inherit — only top of literal
              (emit-literal-element-into s c nil))))
         (write-string "</" s) (write-string open s) (write-string ">" s))))))

(defun resolve-iri-string (iri base)
  "Resolve a possibly-relative IRI against BASE per RFC 3986 §5.3
   (Transform References) — same algorithm used by the Turtle
   parser. Replaces the previous naive concat which failed for any
   non-trivial base + reference combination (fragment-only refs,
   absolute paths, dot segments)."
  (cond
    ((null iri) nil)
    ((null base) iri)
    (t (resolve-iri-reference iri base))))

;;; ===================================================================
;;; RDF list construction (parseType="Collection")
;;; ===================================================================

(defun build-rdf-list (items graph)
  "Build a chain of fresh bnodes connected by rdf:first / rdf:rest /
   rdf:nil for an RDF list of ITEMS. Emits the list's triples into
   GRAPH; returns the head node (or rdf:nil for an empty list)."
  (cond
    ((null items) (rdf-syntax-iri "nil"))
    (t
     (let ((head (new-blank-node "list"))
           (rest-tail (build-rdf-list (rest items) graph)))
       (graph-add-triple graph head (rdf-syntax-iri "first") (first items))
       (graph-add-triple graph head (rdf-syntax-iri "rest") rest-tail)
       head))))
