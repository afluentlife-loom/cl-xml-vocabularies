;;;; symbol-tree-builder.lisp — Phase 2 of the schema-aware SAX
;;;; builder roadmap. SAX consumer that produces s-xml-form trees
;;;; with symbols at element/attribute keys, using the
;;;; xsd-vocabulary registry (populated by symbol-walker) for the
;;;; URI → package mapping.
;;;;
;;;; Output shape matches the cl-xml-xmlns canonical s-xml form:
;;;;   (NAME-SYMBOL ((ATTR-SYM . "value") ...) child child ...)
;;;; where NAME-SYMBOL is interned in the namespace package when the
;;;; URI is registered, or remains a string otherwise (the
;;;; document-scoped temporary-package fallback is phase-8 work; for
;;;; now an unregistered URI degrades to string keys, still useful
;;;; for debugging).
;;;;
;;;; Tests-just-ahead discipline: the only behaviour pinned here is
;;;; "produce s-xml-form with symbols when the namespace is
;;;; registered." Simple-type strictness, schema-aware CLOS
;;;; instantiation, security hardening, etc. are downstream phases
;;;; with their own tests.

(in-package #:cl-xml-vocabularies/xsd)

(defclass symbol-tree-builder (sax:default-handler)
  ((stack :initform nil :accessor stb-stack
          :documentation "Stack of in-progress nodes. Each entry is
           a list (NAME-SYMBOL ATTRS-ALIST CHILDREN-REVERSE
           TYPE-REF VOCAB URI LOCAL-NAME). TYPE-REF and VOCAB are
           captured at start-element so that end-element can
           dispatch simple-type strictness without re-resolving
           the URI. URI / LOCAL-NAME (phase 3.6) project into
           xsd-sax-validation-error's element-path slot for
           receiver-side error messaging. CHILDREN-REVERSE
           accumulates in reverse order until end-element
           finalises.")
   (text-buffer :initform nil :accessor stb-text-buffer
                :documentation "Pending characters for the current
                 element, accumulated as a list of strings; flushed
                 to the children-reverse list before any non-text
                 event.")
   (strict-types-p :initform t :initarg :strict-types-p
                   :accessor stb-strict-types-p
                   :documentation "When true (default), text content
                    of elements with a registered simple-type
                    type-ref is parsed at end-element via
                    parse-typed-content. When false, content stays
                    as strings — useful for diagnostic dumps that
                    want to see the lexical form unchanged.")
   (parser :initform nil :accessor stb-parser
           :documentation "The cxml SAX parser, captured via
            sax:register-sax-parser. Phase 3.6 reads
            sax:line-number / sax:column-number off it at
            error-raise time to populate xsd-sax-validation-
            error's location slot.")
   (no-namespace-vocab
    :initform nil :initarg :no-namespace-vocab
    :accessor stb-no-namespace-vocab
    :documentation "Optional explicit binding for the no-target-
     namespace case. Schemas that lack targetNamespace (S1000D,
     DocBook, JATS) register their vocabulary under a synthesised
     URN keyed off the package's full name (see synthesise-no-
     target-ns-uri). Instance documents declare the empty URI for
     unprefixed elements — find-vocabulary(\"\") returns NIL by
     design (the security framing: no-name namespaces must not
     pollute each other; multiple no-tns vocabs in the same image
     stay isolated). This slot lets a caller pass the specific
     no-tns vocab to use FOR THIS PARSE — explicit binding rather
     than global registration. NIL means \"the empty URI is
     genuinely unbound\" (string-fallback behaviour).")
   (namespace-rewrites
    :initform nil :initarg :namespace-rewrites
    :accessor stb-namespace-rewrites
    :documentation "Alist of (FROM-URI . TO-URI) namespace
     rewrites applied at SAX-event time, before vocabulary
     resolution. Used when the document's namespace URIs differ
     from the URIs under which our vocabularies were registered.

     The canonical use case is OOXML's Strict ↔ Transitional
     namespace split:

       Real .docx files use:
         http://schemas.openxmlformats.org/wordprocessingml/2006/main
         (Transitional — what Microsoft Word writes by default)

       ECMA-376 schemas declare:
         http://purl.oclc.org/ooxml/wordprocessingml/main
         (Strict — what the published standard uses)

       Both refer to the same element/type definitions.

     With NAMESPACE-REWRITES bound to the Transitional → Strict
     alist, a SAX event for w:p in the Transitional namespace
     resolves to the wml vocabulary registered under the Strict
     URI. The same package, the same CLOS classes, the same
     symbols.

     Rewrite is one-way at parse time. Serialisation back to
     docx applies the reverse mapping separately. NIL (default)
     means no rewriting — namespaces resolve as-is.")
   (root :initform nil :accessor stb-root
         :documentation "Set on end-document to the finalised tree."))
  (:documentation
   "SAX consumer that builds s-xml-form trees with namespace-aware
    symbol interning. Element and attribute names are interned in
    their namespace package via the xsd-vocabulary registry. Text
    content remains as CL strings; phase-3 (simple-type strictness)
    layers content-type parsing on top."))

(defun make-symbol-tree-builder (&key (strict-types-p t)
                                      no-namespace-vocab
                                      namespace-rewrites)
  "Create a SAX builder.

   STRICT-TYPES-P (default T): parse text content of simple-typed
     elements via parse-typed-content at end-element.

   NO-NAMESPACE-VOCAB (default NIL): an xsd-vocabulary instance
     whose elements should resolve when the SAX URI is empty.
     Used for documents whose schemas have no targetNamespace
     (S1000D, DocBook, etc.) — see the slot's docstring on the
     class for the security rationale.

   NAMESPACE-REWRITES (default NIL): alist of (FROM-URI . TO-URI)
     applied at SAX-event time before vocabulary resolution. The
     canonical use case is OOXML Strict ↔ Transitional namespace
     mapping; see the slot's docstring on the class for details."
  (make-instance 'symbol-tree-builder
                 :strict-types-p strict-types-p
                 :no-namespace-vocab no-namespace-vocab
                 :namespace-rewrites namespace-rewrites))

(defun stb-rewrite-uri (builder uri)
  "Apply BUILDER's namespace-rewrites to URI. Returns the rewritten
   URI when a rewrite matches; otherwise URI unchanged. Empty / NIL
   URIs pass through unchanged (those go through the no-namespace-
   vocab path, not the rewrite path)."
  (cond
    ((or (null uri) (string= uri "")) uri)
    (t
     (let ((entry (assoc uri (stb-namespace-rewrites builder)
                         :test #'equal)))
       (if entry (cdr entry) uri)))))

(defun stb-flush-text (builder)
  "Concatenate any buffered text into a single string and push it
   onto the current node's children-reverse list."
  (let ((buffer (stb-text-buffer builder)))
    (when buffer
      (let ((text (with-output-to-string (s)
                    (dolist (chunk (nreverse buffer))
                      (write-string chunk s)))))
        (when (and (plusp (length text))
                   (stb-stack builder))
          (let ((top (first (stb-stack builder))))
            (setf (third top) (cons text (third top))))))
      (setf (stb-text-buffer builder) nil))))

(defun stb-resolve-vocab (builder uri)
  "Resolve URI to an xsd-vocabulary, taking the builder's
   no-namespace-vocab override AND namespace-rewrites into account.

   - Empty / NIL URI + builder has no-namespace-vocab → that vocab.
   - Non-empty URI → apply namespace-rewrites, then find-vocabulary.
   - Empty URI without override → NIL (string-fallback at caller).

   Rewrites apply only to non-empty URIs — the empty-URI case is
   handled by no-namespace-vocab; mixing the two would be ambiguous."
  (cond
    ((or (null uri) (string= uri ""))
     (stb-no-namespace-vocab builder))
    (t (find-vocabulary (stb-rewrite-uri builder uri)))))

(defun resolve-name (uri local-name &optional builder)
  "Look up URI in the xsd-vocabulary registry and intern LOCAL-NAME
   in the resolved package. When BUILDER is supplied, the empty-URI
   case consults its no-namespace-vocab binding (used for instance
   documents of schemas that lack targetNamespace) AND any
   namespace-rewrites apply. Returns a symbol when the URI
   resolves; the local-name string otherwise."
  (let ((vocab (if builder
                   (stb-resolve-vocab builder uri)
                   (find-vocabulary (or uri "")))))
    (cond
      (vocab
       (let ((pkg (xsd-vocabulary-package vocab)))
         (or (find-symbol local-name pkg)
             (let ((sym (intern local-name pkg)))
               (export sym pkg)
               sym))))
      (t local-name))))

(defun resolve-element-name (uri local-name &optional builder)
  "Like RESOLVE-NAME, but preserves URI on fallback for element
   tags. When the URI doesn't resolve to a registered vocabulary
   AND is non-empty, returns a cons (URI . LOCAL-NAME) so the
   serialiser can re-emit the foreign-namespace element under
   the right prefix.

   - URI resolves to a vocab → interned symbol (typical case).
   - URI non-empty, no vocab → (URI . LOCAL-NAME) cons.
     Foreign-namespace child elements (w14:ligatures, mc:Choice,
     OLE wrappers, …) without a walked vocab; preserves enough
     for round-trip emission.
   - URI empty / NIL with no override → plain LOCAL-NAME string."
  (let ((vocab (if builder
                   (stb-resolve-vocab builder uri)
                   (find-vocabulary (or uri "")))))
    (cond
      (vocab
       (let ((pkg (xsd-vocabulary-package vocab)))
         (or (find-symbol local-name pkg)
             (let ((sym (intern local-name pkg)))
               (export sym pkg)
               sym))))
      ((and uri (not (string= uri "")))
       (cons uri local-name))
      (t local-name))))

(defun resolve-attr-name (uri local-name &optional builder)
  "Like RESOLVE-NAME, but preserves URI on fallback. Used for
   attribute keys: when the URI doesn't resolve to a registered
   vocabulary AND is non-empty, returns a cons (URI . LOCAL-NAME)
   so the round-trip serialiser can re-emit the attribute under
   the right xmlns prefix.

   - URI resolves to a vocab → interned symbol (same as resolve-name).
   - URI non-empty, no vocab → (URI . LOCAL-NAME) cons.
   - URI empty / NIL with no override → plain LOCAL-NAME string
     (matches resolve-name's degenerate case)."
  (let ((vocab (if builder
                   (stb-resolve-vocab builder uri)
                   (find-vocabulary (or uri "")))))
    (cond
      (vocab
       (let ((pkg (xsd-vocabulary-package vocab)))
         (or (find-symbol local-name pkg)
             (let ((sym (intern local-name pkg)))
               (export sym pkg)
               sym))))
      ((and uri (not (string= uri "")))
       (cons uri local-name))
      (t local-name))))

(defmethod sax:register-sax-parser ((builder symbol-tree-builder) parser)
  "cxml calls this once before parsing starts, passing the parser
   instance. We capture it so subsequent error-raise sites can read
   sax:line-number / sax:column-number off it for receiver-side
   location reporting."
  (setf (stb-parser builder) parser))

(defun stb-current-element-path (builder)
  "Project BUILDER's stack into an ordered list (root first) of
   (URI . LOCAL-NAME) pairs. Used by end-element to pass the path
   into parse-typed-content's xsd-sax-validation-error site."
  (loop for entry in (reverse (stb-stack builder))
        collect (cons (or (sixth entry) "")
                      (or (seventh entry) ""))))

(defun stb-current-location (builder)
  "Return (LINE COLUMN) from the captured SAX parser, or NIL when
   no parser was registered."
  (let ((parser (stb-parser builder)))
    (when parser
      (list (sax:line-number parser)
            (sax:column-number parser)))))

(defmethod sax:start-element ((builder symbol-tree-builder)
                              uri local-name qname attrs)
  (declare (ignore qname))
  (stb-flush-text builder)
  (let* ((name-sym (resolve-element-name uri local-name builder))
         (attrs-alist
          (loop for a in attrs
                ;; Skip xmlns declarations — package system encodes
                ;; namespace info; xmlns attributes are XML
                ;; machinery, not data.
                for a-uri = (sax:attribute-namespace-uri a)
                for a-local = (sax:attribute-local-name a)
                for a-qname = (sax:attribute-qname a)
                unless (or (and a-qname
                                (or (string= a-qname "xmlns")
                                    (alexandria:starts-with-subseq
                                     "xmlns:" a-qname)))
                           (equal a-uri
                                  "http://www.w3.org/2000/xmlns/"))
                  collect (cons (resolve-attr-name (or a-uri "") a-local builder)
                                (sax:attribute-value a))))
         ;; Resolve schema-context for phase-3 strictness: vocab
         ;; gives us the parser table, type-ref tells us which entry
         ;; to use at end-element. Both NIL when the URI isn't
         ;; registered or the element has no top-level decl — the
         ;; element falls through to the string-content path.
         (vocab (stb-resolve-vocab builder uri))
         (type-ref (and vocab
                        (let ((decl (gethash local-name
                                             (xsd-vocabulary-elements
                                              vocab))))
                          (and decl
                               (xsd-vocab-element-type-ref decl)))))
         ;; Node accumulator: (name attrs reverse-children type-ref vocab uri local-name)
         (node (list name-sym attrs-alist nil type-ref vocab
                     (or uri "") local-name)))
    (push node (stb-stack builder))))

(defun stb-whitespace-only-p (s)
  "True iff S is a string consisting entirely of XML whitespace
   (space, tab, CR, LF). Used by the :element-only / :empty
   filter at end-element to drop formatting indents that would
   otherwise pollute the tree."
  (and (stringp s)
       (every (lambda (c)
                (or (char= c #\Space) (char= c #\Tab)
                    (char= c #\Newline) (char= c #\Return)))
              s)))

(defun stb-resolve-complex-content-type (type-ref vocab)
  "Resolve TYPE-REF to its canonical complex type via VOCAB and
   return its content-type keyword (:empty :simple :element-only
   :mixed). Returns NIL when the ref doesn't resolve, or resolves
   to a simple type rather than complex.

   Used at end-element to decide whether to keep formatting
   whitespace as part of the tree (mixed: yes; element-only /
   empty: no — strip it as noise)."
  (when (and type-ref vocab)
    (let ((resolved (resolve-base-to-canonical-type type-ref vocab)))
      (and (typep resolved 'xsd-complex-type)
           (xsd-complex-type-content-type resolved)))))

(defmethod sax:end-element ((builder symbol-tree-builder)
                            uri local-name qname)
  (declare (ignore uri local-name qname))
  (stb-flush-text builder)
  (let* ((node (pop (stb-stack builder)))
         (name (first node))
         (attrs (second node))
         (children (nreverse (third node)))
         (type-ref (fourth node))
         (vocab (fifth node))
         ;; Phase 3 simple-type strictness: when the element has a
         ;; registered type-ref AND its children consist of exactly
         ;; one string (text-only content), parse the string into a
         ;; native CL value via the vocabulary's parser table.
         ;; Element-content (children that are themselves elements)
         ;; gets the simple-content rule skipped — phase-7 complex
         ;; types handle structured content.
         (children
          (cond
            ((and (stb-strict-types-p builder)
                  type-ref vocab
                  (= (length children) 1)
                  (stringp (first children)))
             ;; Pass receiver-side context (element-path, location)
             ;; into parse-typed-content. The path includes the
             ;; element being closed — its stack entry is in NODE,
             ;; not in (stb-stack builder) anymore (popped). Build
             ;; the path including this final entry.
             (let* ((path (append (stb-current-element-path builder)
                                  (list (cons (or (sixth node) "")
                                              (or (seventh node) "")))))
                    (location (stb-current-location builder))
                    (parsed (parse-typed-content
                             (first children) type-ref vocab
                             :element-path path
                             :location location)))
               (list parsed)))
            ;; Complex-content semantic enrichment: when the
            ;; canonical complex type's content-type is
            ;; :element-only or :empty, drop whitespace-only
            ;; strings (formatting indents between child
            ;; elements). For :mixed content, whitespace is
            ;; data-bearing — keep it. For :simple, this branch
            ;; doesn't fire because the simple-string clause
            ;; above already handled the typed-content path.
            ((and (stb-strict-types-p builder)
                  type-ref vocab
                  (let ((ct (stb-resolve-complex-content-type
                             type-ref vocab)))
                    (member ct '(:element-only :empty))))
             (remove-if #'stb-whitespace-only-p children))
            (t children)))
         ;; s-xml-form per cl-xml-xmlns: (name attrs children...) when
         ;; both attrs and children are present; thinner forms when
         ;; attrs or children are absent. Here we always emit
         ;; (name attrs children...) for shape consistency at this
         ;; phase — attrs may be NIL, children may be empty.
         (result (cons name (cons attrs children))))
    (cond
      ((null (stb-stack builder))
       (setf (stb-root builder) result))
      (t
       (let ((parent (first (stb-stack builder))))
         (setf (third parent) (cons result (third parent))))))))

(defmethod sax:characters ((builder symbol-tree-builder) data)
  (push data (stb-text-buffer builder)))

(defmethod sax:end-document ((builder symbol-tree-builder))
  (stb-root builder))

;;; ===================================================================
;;; Convenience: parse a file or stream into an s-xml tree
;;; ===================================================================

(defun parse-to-symbol-tree (source &key no-namespace-vocab
                                         namespace-rewrites
                                         (strict-types-p t))
  "Parse XML from SOURCE using the symbol-tree-builder against the
   currently-registered xsd-vocabulary registry. Returns the
   s-xml-form tree.

   SOURCE may be:
     - a string whose first non-blank character is `<' → the document's
       text, read before any file test (internal record of 2026-11-15), as its
       DOM:STRING-DOCUMENT-OCTETS
     - a pathname or namestring → parse the file at that path
     - an (unsigned-byte 8) vector → parse the bytes in memory
       (no disk I/O — preferred when the bytes are already in hand,
       e.g. when extracted from a zip archive)
     - a stream → parse from the stream
     - any other string → the document's text, parsed as its UTF-8
       octets (internal record of 2026-11-14)

   NO-NAMESPACE-VOCAB binds an xsd-vocabulary to use for the empty
   URI — needed for instance documents whose schema lacks a
   targetNamespace (S1000D, DocBook, JATS). NIL means fall back
   to string keys for unprefixed elements.

   NAMESPACE-REWRITES is an alist of (FROM-URI . TO-URI) applied
   at SAX-event time before vocabulary resolution. Canonical use:
   OOXML Strict ↔ Transitional mapping when the document declares
   Transitional URIs but vocabularies are registered under Strict.

   STRICT-TYPES-P (default T): when NIL, skips simple-content
   typed parsing — useful for diagnostic dumps that want the
   lexical form unchanged.

   A HOST's door: an external subset or entity is fetched only under the
   trust a DOM:PARSE-XML caller grants, DOM:*TRUST-EXTERNAL* (NIL by
   default; %PARSE-TO-SYMBOL-TREE), and a refusal reaches the caller as
   err:FODC0016, an ERROR (NAV:CALL-WITH-REFUSAL-AS-ERROR; internal record of 2026-11-22,
   decision of 2026-11-21)."
  (nav:call-with-refusal-as-error
   "xsd:parse-to-symbol-tree"
   (lambda () (%parse-to-symbol-tree source no-namespace-vocab namespace-rewrites strict-types-p))))

(defun %parse-to-symbol-tree (source no-namespace-vocab namespace-rewrites strict-types-p)
  "PARSE-TO-SYMBOL-TREE's parse, behind its door: SOURCE dispatched by its
   kind to cxml, every call taking NAV:TRUSTED-ENTITY-RESOLVER, so an
   external subset or entity is fetched only under the trust a
   DOM:PARSE-XML caller grants (DOM:*TRUST-EXTERNAL*; internal record of 2026-11-22, decision
   726: cxml fetched whatever the trust said)."
  (let ((builder
          (make-symbol-tree-builder
            :strict-types-p strict-types-p
            :no-namespace-vocab no-namespace-vocab
            :namespace-rewrites namespace-rewrites))
        (resolver #'nav:trusted-entity-resolver))
    (cond
      ;; A string whose first non-blank character is `<' is a DOCUMENT,
      ;; judged before the file test (internal record of 2026-11-15, decision of 2026-11-14): PROBE-FILE
      ;; parses its argument as a pathname, and SBCL reads `?', `*' and `['
      ;; as wildcards, so `<?xml …' (or a PI, or a `?' in the text) signalled
      ;; `Can't find the TRUENAME of wild pathname' and was never read. A
      ;; U+FEFF before the `<' is blank here, the byte-order mark it encodes
      ;; (written #\UFEFF, which every Lisp's reader knows; SBCL's name for
      ;; it is SBCL's alone, internal record of 2026-12-12).
      ((and (stringp source)
            (let ((i (position-if-not (lambda (c)
                                        (member c '(#\Space #\Tab #\Newline #\Return #\UFEFF)))
                                      source)))
              (and i (char= (char source i) #\<))))
       (cxml:parse (nav:string-document-octets source) builder :entity-resolver resolver))
      ;; A FILE and an OCTET VECTOR are octets as written: their declared
      ;; encoding is judged as the scaffold judges it before cxml reads
      ;; them (internal record of 2026-11-16, decision of 2026-11-15), DOM:REQUIRE-DECLARED-ENCODING —
      ;; cxml read UTF-8 octets declaring UTF-16 or EUC-JP as UTF-8, where
      ;; XML 1.0 §4.3.3 makes an entity presented in an encoding other than
      ;; its declaration's a fatal error. A string has no such encoding:
      ;; DOM:STRING-DOCUMENT-OCTETS rewrites its declaration.
      ;; And they are READ by their declaration as the scaffold reads them
      ;; (internal record of 2026-11-16, decision of 2026-11-16), DOM:TRANSCODE-DECLARED-ENCODING, the
      ;; judgment's owner: a declared ISO-8859-1 is handed to cxml as UTF-8,
      ;; since cxml refused UTF-8 octets declaring ISO-8859-1 (`Bad nesting')
      ;; that the scaffold reads as Latin-1. A file nothing transcodes is
      ;; still cxml's to open; one that is transcoded keeps its pathname, the
      ;; base its relative references resolve against.
      ;; The file's HEAD is asked first — its first 400 octets, all the
      ;; judgment and the decision read — and the whole file is read only
      ;; when the head is transcoded, a declared ISO-8859-1 (internal record of 2026-11-16,
      ;; decision of 2026-11-16): until then every file was read whole to be asked.
      ((or (pathnamep source) (and (stringp source)
                                    (or (probe-file source)
                                        (eql (char source 0) #\/))))
       (flet ((octets (limit)
                (with-open-file (in source :element-type '(unsigned-byte 8))
                  (let ((v (make-array (min limit (file-length in)) :element-type '(unsigned-byte 8))))
                    (read-sequence v in)
                    v))))
         (let ((head (octets 400)))
           (if (eq (nav:transcode-declared-encoding head (namestring source)) head)
               (cxml:parse-file (namestring source) builder :entity-resolver resolver)
               (cxml:parse (runes:make-octet-input-stream
                            (nav:transcode-declared-encoding (octets array-dimension-limit)
                                                             (namestring source)))
                           builder
                           :pathname (pathname source)
                           :entity-resolver resolver)))))
      ((and (vectorp source)
            (subtypep (array-element-type source) '(unsigned-byte 8)))
       (cxml:parse (nav:transcode-declared-encoding source) builder :entity-resolver resolver))
      ;; A string that names no file is a document: its OCTETS are parsed,
      ;; as DOM:SCAFFOLD-PARSE reads a string (internal record of 2026-11-14, decision of 2026-11-13) —
      ;; DOM:STRING-DOCUMENT-OCTETS', its declared encoding rewritten to the
      ;; UTF-8 they are (internal record of 2026-11-15, decision of 2026-11-14). cxml's octet path applies
      ;; XML 1.0 §2.11 (a CR LF or a lone CR becomes a LF); its parse of a
      ;; Lisp string applies none, and sends a base string to its octet
      ;; dispatch, which fails on it.
      ((stringp source)
       (cxml:parse (nav:string-document-octets source) builder :entity-resolver resolver))
      ((streamp source)
       (cxml:parse source builder :entity-resolver resolver))
      (t (cxml:parse source builder :entity-resolver resolver)))
    (stb-root builder)))
