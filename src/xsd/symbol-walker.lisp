;;;; symbol-walker.lisp — Minimal XSD walker producing the
;;;; schema-metadata registry described in design_schema_aware_sax_
;;;; builder.md §4.
;;;;
;;;; Phase 1 of the schema-aware SAX builder roadmap (path 2 — fresh
;;;; minimal walker, not factored from the existing
;;;; define-schema-vocabulary MOP machinery).
;;;;
;;;; Scope:
;;;;   - Read an XSD file through the scaffold reader
;;;;     (DOM:PARSE-FILE-WITH-BASE-URI; a cxml-stp parse until 2026-08-19)
;;;;   - Walk its element tree extracting top-level declarations
;;;;     (xs:element, xs:attribute, xs:simpleType, xs:complexType,
;;;;     xs:group, xs:attributeGroup)
;;;;   - Intern element / attribute / type names as symbols in the
;;;;     namespace package; populate registry hash tables
;;;;   - Recurse on xs:include (same target namespace) and xs:import
;;;;     (different target namespace, recorded as a dependency)
;;;;   - Track visited paths to break cycles
;;;;
;;;; Out of scope (deferred to later phases per design_schema_aware_sax_builder.md §12):
;;;;   - Facet validators on simple types
;;;;   - Anonymous-type expansion (the body s-exp is captured but
;;;;     not analysed)
;;;;   - CLOS class generation from complex types
;;;;   - xs:redefine, xs:any wildcard model handling
;;;;
;;;; The structs defined here are intentionally separate from the
;;;; existing xsd-element-decl / xsd-attribute-decl in model.lisp.
;;;; Those are full type-model entities the MOP-based path consumes;
;;;; ours are minimal symbol-aware records the SAX builder consumes.
;;;; Both can coexist; phase-7 work in the design doc reconciles them.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Data structures — the interrogation surface
;;; ===================================================================

(defstruct xsd-vocabulary
  "Schema-derived namespace metadata. Populated by walk-xsd-file
   and consumed by the SAX builder, audit tools, future class
   generators. The hash tables are queryable artefacts: one source
   of truth for the schema's shape; many consumers.

   The REGISTRY slot (Step C bite 3, sub-arc 1) is an xsd-registry
   parented at *builtin-registry*. As vocab-types build their
   canonical xsd-atomic-type objects (see ensure-vocab-atomic-type
   in simple-type-strictness.lisp), those types register here under
   their proper namespaced QName. This makes types reachable via
   the canonical find-type lookup path AND via the interned
   namespace symbol (`(get sym 'xsd-type)`) — the same object
   reachable three ways."
  (uri "" :type string)
  (package nil)                                     ; CL package object
  (registry nil)                                    ; xsd-registry, parented at *builtin-registry*
  (elements (make-hash-table :test 'equal))         ; local-name → xsd-vocab-element
  (attributes (make-hash-table :test 'equal))       ; local-name → xsd-vocab-attribute
  (simple-types (make-hash-table :test 'equal))     ; local-name → xsd-vocab-type
  (complex-types (make-hash-table :test 'equal))    ; local-name → xsd-vocab-type
  (groups (make-hash-table :test 'equal))           ; local-name → xsd-vocab-group
  (attribute-groups (make-hash-table :test 'equal)) ; local-name → xsd-vocab-group
  (imports nil :type list)                          ; URIs of imported namespaces
  ;; Step C bite 7.8 (sub-arc 4 prerequisite): prefix → URI bindings
  ;; declared on the schema root via xmlns:* attributes. Used by
  ;; build-element-decl's cross-namespace ref resolution to map
  ;; prefixed refs (e.g. "dc:title") to the right vocabulary.
  ;; Alist of (prefix-string . uri-string); empty string key means
  ;; the default (bare xmlns) namespace.
  (prefix-bindings nil :type list)
  ;; elementFormDefault / attributeFormDefault from the schema root
  ;; (arc 3, 2026-08-20). XSD's DEFAULT for both is :unqualified —
  ;; a local declaration is in NO namespace unless the schema (or a
  ;; per-declaration form=) says otherwise. Canonicalisation was
  ;; qualifying every local decl with the target namespace
  ;; unconditionally, the same decide-by-assumption family as the
  ;; prefix-spelling bug arc 1 fixed in type-ref-is-xs-p.
  ;;
  ;; Recorded approximation: XSD scopes these PER SCHEMA DOCUMENT,
  ;; and an xs:include walks its included document into this same
  ;; vocab — so with includes whose documents disagree on form
  ;; defaults, last-walked wins. No suite schema exercises that
  ;; disagreement; stamping per-declaration provenance is the honest
  ;; fix if one ever does.
  (element-form-default :unqualified)
  (attribute-form-default :unqualified)
  ;; blockDefault from the schema root, as a block set (PARSE-BLOCK-SET):
  ;; the {disallowed substitutions} of an element, and the {prohibited
  ;; substitutions} of a complex type, that declare no block= of their
  ;; own (XSD 1.1 Part 1 §3.3.2.2, §3.4.2). Same per-document caveat
  ;; as the form defaults above. Added 2026-10-02 for schema-element().
  (block-default nil :type list)
  ;; T once FINALISE-VOCABULARY has run: the registry holds the model's
  ;; declarations. A vocabulary only walked (WALK-XSD-FILE, WALK-XSD-TREE)
  ;; has walker tables and an EMPTY registry, so every lookup in it finds
  ;; nothing, silently (KF2, 2026-10-20). REQUIRE-FINALISED-VOCABULARIES
  ;; refuses such a vocabulary by name.
  (finalised-p nil)
  ;; The names of the xs:key and xs:unique declarations of every schema
  ;; document walked into this vocabulary, recorded before the document's
  ;; components are (RECORD-IDENTITY-CONSTRAINT-NAMES): the identity-
  ;; constraint definitions of this namespace a keyref's refer may name
  ;; (XSD 1.1 Part 1 §3.11.2 {referenced key}; internal record of 2026-11-12, decision of 2026-11-12).
  ;; Read only through a SCOPE that holds this vocabulary (IC-REFER-NAMES-
  ;; KEY-P): a registry vocabulary's names accumulate over unrelated walks
  ;; (internal record of 2026-11-13, decision of 2026-11-09).
  (identity-constraint-names nil :type list)
  ;; The schema document set this vocabulary was last walked in, which a
  ;; keyref's refer is judged against (internal record of 2026-11-13, decisions of 2026-11-09, 2026-11-09): the
  ;; bound *VOCABULARY-SCOPE* (a hash table) for a walk under one, else the
  ;; IC-DOCUMENT-SET of the one walk that made it.
  (identity-constraint-set nil)
  ;; The keyrefs walked into this vocabulary whose refer is not yet judged,
  ;; newest first, each (CONSTRAINT ELEMENT REFER-TEXT SET):
  ;; FINALISE-VOCABULARY judges them (JUDGE-PENDING-KEYREFS).
  (pending-keyrefs nil :type list))

;;; -------------------------------------------------------------------
;;; Document-scoped prefix bindings (2026-09-03)
;;;
;;; A QName in a schema document is resolved against the namespace
;;; declarations of THAT document: Namespaces in XML §6.1, `The scope
;;; of a namespace declaration declaring a prefix extends from the
;;; beginning of the start-tag in which it appears to the end of the
;;; corresponding end-tag, excluding the scope of any inner
;;; declarations with the same NSAttName part' (the tracked Third
;;; Edition, specs/xml-names-rec3e.xml; Namespaces in XML §5's Prefix Declared constraint
;;; is the same scope stated for the prefix), and XSD 1.1 Part 1
;;; §3.17.6.2 resolves a ·QName· within `the schema document within
;;; which the ·QName· appears'. The vocabulary is one object per target namespace for
;;; the life of the image, and every walked document used to merge its
;;; xmlns bindings into it — so one no-namespace document that made
;;; XSD its default namespace left ("" . XSD) on the shared vocabulary
;;; and every later no-namespace schema resolved its unprefixed names
;;; in XSD (two gate guards RED, passing cold; bisected 2026-09-03).
;;;
;;; Each walker record now carries the bindings of the document it
;;; came from; the walk binds *DOCUMENT-BINDINGS* to the document's
;;; own, and canonicalisation binds it to the record's whenever it
;;; resolves on a record's behalf. EFFECTIVE-BINDINGS is the one
;;; reader; the vocabulary's merged table is its FALLBACK for the
;;; record-less callers (dom-to-clos, symbol-tree-builder), which
;;; still see the union.
;;; -------------------------------------------------------------------

(defvar *document-bindings* :unbound
  "The xmlns bindings (alist of prefix-string . uri-string, \"\" for the
   default namespace) of the schema document whose references are
   being resolved — bound by WALK-XSD-TREE during a walk and by
   WITH-DOCUMENT-BINDINGS around any resolution made for a record.
   :UNBOUND (not NIL — NIL is a document with no declarations) means
   no document is in hand and EFFECTIVE-BINDINGS falls back to the
   vocabulary's merged table.")

(defun effective-bindings (vocab)
  "The prefix bindings a reference is resolved against: the current
   document's when one is in hand, else VOCAB's merged table."
  (if (eq *document-bindings* :unbound)
      (xsd-vocabulary-prefix-bindings vocab)
      *document-bindings*))

(defun reference-bindings (owner vocab)
  "The prefix bindings a QName reference written on the schema element
   OWNER is resolved with, XSD 1.1 Part 1 §3.17.6.2 (QName resolution
   (Schema Document)): OWNER's in-scope namespaces — a declaration on OWNER
   itself or on any ancestor, not the xs:schema element's alone — before
   EFFECTIVE-BINDINGS; and, when OWNER's schema document has a
   targetNamespace and nothing binds the default namespace, the default
   bound to no namespace (\"\" . \"\"): an unprefixed reference there has an
   ·absent· namespace name, which RESOLVE-REF-TARGET-VOCAB and
   TYPE-REF-NAMESPACE-URI then read as a declared binding. A document with
   no targetNamespace (a chameleon include, a no-namespace schema) is left
   without one, and an unprefixed reference stays in the vocabulary in
   hand — XSD's reading there too. Until internal record of 2026-11-24 (decision of 2026-11-24) a
   reference was resolved by the xs:schema element's bindings alone and an
   unprefixed one with no default namespace in its own vocabulary, so a
   reference XSD resolves dropped its particle in silence (the W3C XSD
   suite's ms particlesZ003, particlesJs001; saxon open034)."
  (let ((bindings (append (loop for (prefix . uri)
                                  in (cl-xml-vocabularies/dom:in-scope-namespace-bindings owner)
                                collect (cons (or prefix "") uri))
                          (effective-bindings vocab))))
    (if (and (not (assoc "" bindings :test #'equal))
             (if (xs-element-p owner "schema")
                 (schema-attr owner "targetNamespace")
                 (%ic-schema-target-namespace owner)))
        (acons "" "" bindings)
        bindings)))

(defstruct xsd-vocab-element
  "An xs:element declaration recorded at minimal resolution.
   Phase 1 fills name, symbol, type-ref. Anonymous-type-body
   captures inline xs:complexType / xs:simpleType bodies for
   later expansion."
  (name "" :type string)
  (bindings nil :type list) ; xmlns bindings of the document it came from
  (symbol nil)              ; interned symbol in the namespace package
  (type-ref nil)            ; QName string or NIL when anonymous
  (anonymous-type-body nil) ; raw cxml-stp element if anonymous
  (default nil)
  (fixed nil)
  (nillable nil :type boolean)
  ;; abstract= and the effective block= (its own, else the schema's
  ;; blockDefault) as a block set — what schema-element() needs to know
  ;; about the declaration (XPath 3.1 §2.5.5.4; 2026-10-02).
  (abstract nil :type boolean)
  (block nil :type list)
  ;; substitutionGroup= as the raw QName string (arc 3, 2026-08-20).
  ;; Resolved lazily at validation time into the per-run substitution
  ;; table — the walker records, the validator interprets, same
  ;; division as every other slot here.
  (substitution-group-ref nil)
  ;; xs:unique / xs:key / xs:keyref constraints declared ON this element
  ;; (arc 3, 2026-08-21). Each entry: (KIND NAME SELECTORS FIELDS) with KIND
  ;; :unique or :key, SELECTORS a list of step-lists (the selector's
  ;; |-alternatives), FIELDS one entry per xs:field, each ITS list of
  ;; |-alternatives (2026-10-19), and each step list optionally opening
  ;; with (:descendant) for a leading `.//', then (:child URI LOCAL) and,
  ;; last in a field, (:attr URI LOCAL), URI or LOCAL :any for a wildcard
  ;; — XSD 1.1 Part 1 §3.11.6's restricted XPath (PARSE-IC-STEPS).
  ;; Prefixes are resolved at capture against the schema's own bindings,
  ;; since they are gone by validation time. A selector or field outside
  ;; that grammar leaves the WHOLE constraint out, and says so
  ;; (UNREAD-IDENTITY-CONSTRAINT; SV0a). An xs:keyref (2026-10-14)
  ;; is (:keyref NAME SELECTORS FIELDS (URI . LOCAL) NAMESPACE), the
  ;; fifth its refer — checked in identity-constraints.lisp. Since
  ;; internal record of 2026-11-12 (decision of 2026-11-12) every entry carries a sixth, NAMESPACE, its
  ;; {target namespace}, and a unique or key a NIL fifth: a refer is
  ;; matched to (NAMESPACE . NAME), IC-QNAME."
  (identity-constraints nil :type list)
  ;; XSD 1.1 xs:alternative children, in order: (TEST . TYPE-REF) with
  ;; TEST the XPath string or NIL (the default alternative) and
  ;; TYPE-REF the type= QName or the synthesised name of an inline
  ;; type, or NIL. Resolved into the decl's {type table} by
  ;; canonicalisation (2026-09-06).
  (type-alternatives nil :type list))

(defstruct xsd-vocab-attribute
  "An xs:attribute declaration."
  (name "" :type string)
  (bindings nil :type list) ; xmlns bindings of the document it came from
  (symbol nil)
  (type-ref nil)
  (anonymous-type-body nil)
  (use :optional)           ; :required / :optional / :prohibited
  (default nil)
  (fixed nil))

(defstruct xsd-vocab-type
  "An xs:simpleType or xs:complexType declaration. Phase 1 records
   name, symbol, base-ref, and the raw body s-exp; later phases
   parse facets / content models from the body. Phase 3.5 caches a
   lazily-built canonical xsd-atomic-type object on first SAX-time
   use (Step C bite 1 — symbol-walker reuses the model.lisp +
   facet-compiler.lisp machinery rather than re-implementing facet
   plumbing); phase 3.6 captures xs:annotation/xs:documentation text
   for receiver-side error messaging."
  (name "" :type string)
  (bindings nil :type list) ; xmlns bindings of the document it came from
  (symbol nil)
  (base-ref nil)            ; QName of base type
  (variety nil)             ; :simple-atomic / :simple-list /
                            ;  :simple-union / :complex
  (body-element nil)        ; raw cxml-stp element body
  (canonical-type :unset)   ; :unset / :building / NIL / xsd-type instance
                            ; (canonical model object built lazily on
                            ;  first query — xsd-atomic-type for
                            ;  :simple-atomic variety, xsd-list-type for
                            ;  :simple-list, xsd-union-type for
                            ;  :simple-union. Step C bite 4 (sub-arc 3)
                            ;  generalised the slot from atomic-only to
                            ;  any canonical xsd-type subclass — the
                            ;  rename signals the broader role).
  (annotation nil))         ; concatenated xs:documentation text or NIL

(defstruct xsd-vocab-group
  "An xs:group or xs:attributeGroup declaration."
  (name "" :type string)
  (bindings nil :type list) ; xmlns bindings of the document it came from
  (symbol nil)
  (kind nil)                ; :group / :attribute-group
  (body-element nil))

(defun record-bindings (record)
  "The xmlns bindings of the schema document RECORD was walked from."
  (etypecase record
    (xsd-vocab-type (xsd-vocab-type-bindings record))
    (xsd-vocab-element (xsd-vocab-element-bindings record))
    (xsd-vocab-attribute (xsd-vocab-attribute-bindings record))
    (xsd-vocab-group (xsd-vocab-group-bindings record))))

(defmacro with-document-bindings ((record) &body body)
  "Resolve references in BODY against the document RECORD came from."
  `(let ((*document-bindings* (record-bindings ,record)))
     ,@body))

(defmacro with-reference-bindings ((owner vocab) &body body)
  "Resolve references in BODY as XSD reads those written on the schema
   element OWNER (REFERENCE-BINDINGS)."
  `(let ((*document-bindings* (reference-bindings ,owner ,vocab)))
     ,@body))

;;; ===================================================================
;;; Vocabulary registry — top-level URI → vocabulary map
;;; ===================================================================

(defvar *xsd-vocabulary-registry* (make-hash-table :test 'equal)
  "Maps target-namespace URI → xsd-vocabulary. The registry
   accumulates as schemas are walked; xs:import recurses adding to
   the registry rather than producing a fresh per-walk result.")

(defvar *vocabulary-scope* nil
  "A vocabulary SCOPE: a hash table (namespace URI → xsd-vocabulary)
   layered over *XSD-VOCABULARY-REGISTRY*, or NIL for the registry
   alone. FIND-VOCABULARY reads the scope first, then the registry;
   ENSURE-VOCABULARY creates INTO the scope while one is bound, never
   into the registry — so every walk made under a scope merges into
   that scope's vocabularies and leaves the image's untouched.

   The compiler binds a fresh scope for each stylesheet compilation and
   keeps it on the compiled stylesheet; the transform rebinds it. That
   is XSLT 3.0 §3.14's in-scope schema components as the stylesheet's
   OWN: until 2026-09-06 every compile merged into the namespace's one
   image-wide vocabulary, so compiling a second stylesheet mutated what
   an already-compiled first one saw at run time (schema-type-identity
   arc, the lead it recorded). Image-level vocabularies —
   DEFINE-SCHEMA-VOCABULARY's, a test driver's environment schemas
   walked before any compile, the xml namespace once walked bare —
   stay in the registry and are found through the fall-through, and a
   namespace-only xsl:import-schema still finds them.

   A scope never copies a registry vocabulary: a compile that walks a
   schema file the image already holds walks it AGAIN into a fresh
   scoped vocabulary (walks are re-done on every import already; see
   WALK-XSD-FILE), and %EXISTING-ANONYMOUS-TYPE-NAME's per-document
   naming makes the fresh walk mint the same anonymous names a
   validated source carries.")

(defvar *engine-schema-vocabularies* (host:make-hash-table* :test 'equal :synchronized t)
  "Schema file namestring → the vocabulary ENGINE-SCHEMA-VOCABULARY
   (canonicalisation.lisp) walked from it, each in a scope of its own:
   the schemas the engine validates its own results against. Not in
   *XSD-VOCABULARY-REGISTRY*, by design; ALL-VOCABULARIES lists them
   beside it. Synchronized because evaluations on several threads ask
   for them at once (internal record of 2026-11-24).")

(defun find-vocabulary (uri)
  "Return the xsd-vocabulary registered for URI, or NIL: the bound
   *VOCABULARY-SCOPE*'s first, else the image registry's."
  (let ((key (or uri "")))
    (or (and *vocabulary-scope* (gethash key *vocabulary-scope*))
        (gethash key *xsd-vocabulary-registry*))))

(defun ensure-vocabulary (uri)
  "Return the vocabulary for URI, creating one if absent. Its package is
   URI's registered home (CL-XML-XMLNS) when it has one, else a fresh one
   made by the registry's own door, EQNAME:FRESH-NAMESPACE-PACKAGE — named
   by the URI, or Q{uri} — and registered :PROVISIONAL (internal record of 2026-11-07): the
   URI's own vocabulary, loaded later, adopts it (cl-xml-xmlns
   DEFINE-XML-VOCABULARY renames it to the vocabulary's name), so the names
   this walk interns there are that vocabulary's names whichever loads
   first. The no-namespace key \"\" gets a fresh Q{} package of its own per
   vocabulary, unregistered, as before. Until internal record of 2026-11-19 (decision of 2026-11-19) this
   was a second package door beside the registry's, gensym-named XSD-NS-n,
   and took an optional PACKAGE-NAME no caller passed.

   Under a bound *VOCABULARY-SCOPE* the question is asked of the SCOPE
   alone: a vocabulary the scope lacks is created into the scope even
   when the image registry holds one for URI — a walk under a scope
   must not merge into the image's vocabulary (see *VOCABULARY-SCOPE*).
   Without a scope, the registry, as always.

   Step C bite 3 (sub-arc 1): each fresh vocabulary also gets a
   per-namespace xsd-registry whose parent is *builtin-registry*.
   Vocab-built canonical xsd-atomic-types register here, making
   them reachable via the canonical find-type API in addition to
   the vocab.simple-types hash table.

   THE LIFETIMES (internal record of 2026-11-20, decision of 2026-11-19): the vocabulary is a schema's
   compiled unit, so it pins its home for its life (EQNAME:PIN-HOMES); a
   home made here is made on sight, :PROVISIONAL, and DEFINED once its
   vocabulary adopts it; and the home is noted as read by the compile in
   progress, if any — a stylesheet's xsl:import-schema pins what its
   schemas read."
  (let ((key (or uri ""))
        (table (or *vocabulary-scope* *xsd-vocabulary-registry*)))
    (or (let ((found (gethash key table)))
          (and found
               (progn (cl-xml-vocabularies/eqname:note-home-read (xsd-vocabulary-package found))
                      found)))
        (let* ((package (or (cl-xml-xmlns:find-namespace-package uri)
                            ;; a name no package has, by the URI (internal record of 2026-11-06:
                            ;; never a name an earlier walk's home holds)
                            (cl-xml-vocabularies/eqname:fresh-namespace-package key)))
               (vocab (make-xsd-vocabulary
                        :uri key
                        :package package
                        :registry (make-registry :parent *builtin-registry*))))
          ;; Register in cl-xml-xmlns if URI is non-empty and not yet there,
          ;; PROVISIONAL: a walk that reaches a namespace (through
          ;; xs:import) before its own vocabulary loads holds the home for
          ;; that vocabulary, whose DEFINE-XML-VOCABULARY adopts it by
          ;; renaming it instead of being refused (internal record of 2026-11-07)
          (when (and uri (not (equal uri ""))
                     (not (cl-xml-xmlns:find-namespace-package uri)))
            (cl-xml-xmlns:register-namespace uri package :provisional t)
            (cl-xml-vocabularies/eqname:mark-sighted-home package :provisional))
          (cl-xml-vocabularies/eqname:pin-homes
           vocab (list (cl-xml-vocabularies/eqname:note-home-read package)))
          (setf (gethash key table) vocab)
          vocab))))

(defun make-vocabulary-scope ()
  "A fresh, empty *VOCABULARY-SCOPE* — bind it around a stylesheet
   compilation and keep it with the compiled stylesheet."
  (make-hash-table :test 'equal))

(defun all-vocabularies ()
  "Return all registered vocabularies as a list, and with them the
   engine's own (*ENGINE-SCHEMA-VOCABULARIES*), which are walked outside
   the registry: a caller asking what the image has declared — the Swift
   emitter telling a schema's element symbol from an unimplemented
   function's — is asking about those too."
  (let ((result '()))
    (maphash (lambda (k v) (declare (ignore k)) (push v result))
             *xsd-vocabulary-registry*)
    (maphash (lambda (k v) (declare (ignore k)) (pushnew v result))
             *engine-schema-vocabularies*)
    result))

(defun clear-vocabulary-registry ()
  "Wipe the entire vocabulary registry. Test infrastructure uses
   this between runs to ensure walks don't accumulate stale state.
   Does NOT delete the underlying packages — those persist for any
   retained symbols.

   Production callers should prefer unregister-vocabulary (URI-
   targeted) — clearing globally would clobber other vocabularies
   that the image legitimately needs to keep around (e.g. when
   loading several S1000D document-type schemas in sequence)."
  (clrhash *xsd-vocabulary-registry*))

(defun unregister-vocabulary (uri)
  "Remove the vocabulary keyed at URI from the registry, leaving
   every other vocab in the image intact. Used by define-schema-
   vocabulary's load-time stage so re-evaluating one schema doesn't
   drop the registrations of other schemas that share the image."
  (remhash (or uri "") *xsd-vocabulary-registry*))

;;; ===================================================================
;;; XSD namespace constant
;;; ===================================================================

(defparameter +xsd-namespace+
  "http://www.w3.org/2001/XMLSchema"
  "The XML Schema 1.0/1.1 namespace URI. xs: declarations live here.")

;;; The walker drives tree access through the navigator protocol
;;; (cl-xml-vocabularies/dom). After Step B refactor the symbol-
;;; walker accepts ANY tree shape implementing the protocol — cxml-
;;; stp DOM (existing backend), rune-dom DOM (existing backend),
;;; s-xml-form via wrap-sxml-tree (Step A backend), fxml when
;;; bridged, programmatically-constructed test trees, etc. The
;;; cxml-stp coupling that was hard-coded into these helpers
;;; pre-refactor (commit a014b5a) dissolves here.

(defun xs-element-p (element local-name)
  "T iff ELEMENT is an XSD-namespace element with the given
   local-name. Tree-shape-agnostic via the navigator protocol —
   accepts any node implementing nav:node-type / nav:namespace-uri
   / nav:local-name."
  (and (cl-xml-vocabularies/dom:node-p element)
       (eq (cl-xml-vocabularies/dom:node-type element) :element)
       (equal (cl-xml-vocabularies/dom:namespace-uri element) +xsd-namespace+)
       (equal (cl-xml-vocabularies/dom:local-name element) local-name)))

(defun schema-attr (element name)
  "Return the value of attribute NAME on ELEMENT, or NIL. NAME is
   the local-name; we don't try to match namespace here because
   schema-level attributes (name, type, ref, etc.) live in the
   no-namespace per the XSD spec.

   Reads through the navigator protocol (nav:attributes), so it takes
   any tree the protocol serves, the scaffold a schema document is
   parsed into included. It handles both attribute shapes the protocol
   allows: list-of-attr-nodes (the scaffold, cxml-stp, rune-dom) and
   alist-of-cons (s-xml-form). Named STP-ATTR until internal record of 2026-12-07: the name
   outlived the cxml-stp implementation."
  (loop for attr in (cl-xml-vocabularies/dom:attributes element)
        thereis (cond
                  ;; Attribute-as-node case (the scaffold, cxml-stp,
                  ;; rune-dom): the attr is itself a node; use its local-name.
                  ((cl-xml-vocabularies/dom:node-p attr)
                   (and (equal (cl-xml-vocabularies/dom:local-name attr) name)
                        (cl-xml-vocabularies/dom:string-value attr)))
                  ;; Attribute-as-cons case (s-xml-form): (sym . value).
                  ((and (consp attr) (symbolp (car attr)))
                   (and (equal (symbol-name (car attr)) name)
                        (cdr attr))))))

(defun schema-children (element)
  "Return a list of element children of ELEMENT (skipping text /
   comments / PIs), read through the navigator protocol. Named
   STP-CHILDREN until internal record of 2026-12-07: the name outlived the cxml-stp
   implementation."
  (loop for child in (cl-xml-vocabularies/dom:child-nodes element)
        when (and (cl-xml-vocabularies/dom:node-p child)
                  (eq (cl-xml-vocabularies/dom:node-type child) :element))
          collect child))

;;; ===================================================================
;;; Symbol interning
;;; ===================================================================

(defun intern-vocab-symbol (vocab name)
  "Intern NAME in VOCAB's package, export it, and return the symbol.
   The export step makes find-symbol from external callers work."
  (let* ((pkg (xsd-vocabulary-package vocab))
         ;; Use case-preserving intern so XSD's case-sensitive names
         ;; (often camelCase) come through as written. The packages
         ;; created via cl-xml-xmlns:register-namespace are already
         ;; case-sensitive per the existing infrastructure.
         (sym (intern name pkg)))
    (export sym pkg)
    sym))

;;; ===================================================================
;;; Walker — top-level entry
;;; ===================================================================

(defvar *visited-schemas* nil
  "Bound during a walk to the list of namestrings of schema files
   already processed in this traversal. Prevents include/import
   cycles. Each walk-xsd-file call rebinds.")

(defvar *schema-walk-documents* :none
  "The schema documents the outermost walk in progress has read, newest
   first, each (ROOT VOCAB BINDINGS): its xs:schema element, the vocabulary
   it was walked into and its xmlns bindings; :NONE outside a walk.
   WALK-XSD-TREE binds it for the outermost walk and, when that walk ends,
   hands it to JUDGE-SCHEMA-REFERENCES (internal record of 2026-11-24, decision of 2026-11-23): the
   references judged are this walk's documents' own, never a record an
   earlier walk left in a vocabulary.")

(defclass override-walk ()
  ((elements :initform (make-hash-table :test 'eq) :reader override-walk-elements
             :documentation "Each override child and each component it replaced,
              by EQ, to :UNREAD (an override child that has replaced nothing
              yet), :READ (one that has) or :REPLACED (an original).")
   (visited :initform '() :accessor override-walk-visited
            :documentation "(NAMESTRING . ELEMENTS) for every target walked
             under the override children ELEMENTS: reached again, the
             walk has closed.")
   (components :initform (make-hash-table :test 'equal) :reader override-walk-components
               :documentation "(URI SPACE NAME), a top-level component this
                walk declared, to (ELEMENT . OVERRIDING-P)."))
  (:documentation
   "What the outermost schema walk knows of the xs:override elements it
   has read (XSD 1.1 Part 1 §4.2.5, Overriding component definitions;
   internal record of 2026-11-25, decision of 2026-11-25): which override children replaced a component
   and which components were replaced — the src-resolve judge reads
   neither an unread child nor a replaced original, since neither is a
   component of the schema — which targets were walked under which
   children, so a cycle closes, and which declaration each component
   name had, so a conflicting second one is refused."))

(defvar *override-walk* nil
  "The outermost schema walk's OVERRIDE-WALK, bound with
   *SCHEMA-WALK-DOCUMENTS* (WALK-XSD-TREE, CALL-WITH-ONE-SCHEMA-WALK); NIL
   outside a walk.")

(defvar *override-children* '()
  "The override children in force for the schema document being walked,
   each (LOCAL-NAME NAME ELEMENT): XSD 1.1 Part 1 Appendix F.2's O1 — a
   top-level child of its xs:schema or xs:redefine with that element type
   and name is read AS ELEMENT (clause 1). Bound by PROCESS-OVERRIDE for
   its target set; NIL elsewhere, and rebound NIL for an import or a
   redefinition's document, which are not in the target set.")

(defun walk-xsd-file (pathname &key (target-namespace-override nil))
  "Walk the XSD at PATHNAME. Convenience wrapper that parses the
   file with the scaffold reader (DOM:PARSE-FILE-WITH-BASE-URI) and
   delegates to walk-xsd-tree.
   For a tree already built (s-xml-form Lisp literals, an STP or
   rune-dom DOM through its navigator backend, etc.), call
   walk-xsd-tree directly with a navigator-protocol-compliant root.
   Returns the xsd-vocabulary for the schema's target namespace.
   Recurses on xs:include / xs:import declarations, filling the WALKER's
   tables transitively.

   THE WALK PHASE ALONE: the vocabulary is not finalised, so its registry
   holds no declarations (XSD-VOCABULARY-FINALISED-P is NIL) and a lookup
   in it finds nothing. To read a schema to validate against, use
   WALK-XSD-PATHNAME (a file) or WALK-XSD-ELEMENT (a node), which run the
   post-walk pipeline (FINALISE-VOCABULARY); consumers of the model refuse
   an unfinalised vocabulary by name (REQUIRE-FINALISED-VOCABULARIES; KF2,
   2026-10-20). This function is the walker's own recursion over
   includes and imports, where finishing a document before its includer
   would be wrong. TARGET-NAMESPACE-OVERRIDE is for the
   chameleon-include case where the included schema has no
   targetNamespace and inherits the includer's; internal —
   top-level callers leave it NIL.

   Every call parses and walks afresh, merging into the namespace's
   registered vocabulary. A per-file cache that returned the earlier
   vocabulary without re-walking was tried on 2026-09-06 and cost
   fifteen validation and import-schema cases in one run (`GEDCOM:
   expected at least 1 occurrence of sequence group, got 0' — a
   content model the skipped walk would have rebuilt); what a second
   walk of the same file must NOT do is re-mint anonymous type names,
   which canonicalisation's %EXISTING-ANONYMOUS-TYPE-NAME now prevents."
  (let* ((path (truename pathname))
         (namestring (namestring path))
         (*visited-schemas* (cons namestring (or *visited-schemas* '())))
         ;; The scaffold reader — ours — since 2026-08-19; before that
         ;; cxml into an STP builder. The walker reads through nav:
         ;; either way, so nothing below this line knows the difference.
         ;; WITH its base URI (2026-09-06): the anonymous-type identity
         ;; a second walk of the same file relies on is (base URI,
         ;; document path) — see canonicalisation's
         ;; %EXISTING-ANONYMOUS-TYPE-NAME — and a tree that does not know
         ;; its file cannot be recognised as the same place.
         (doc (cl-xml-vocabularies/dom:parse-file-with-base-uri path))
         (root (cl-xml-vocabularies/dom:document-element doc)))
    (walk-xsd-tree root
                   :base-path path
                   :target-namespace-override target-namespace-override)))

(defun check-unique-top-level-names (root)
  "Refuse a schema document declaring two top-level components of one
   kind with one name — XML Schema Part 1's sch-props-correct (\"two or
   more [components] of the same kind with the same name\"); type
   definitions, simple and complex, share one symbol space. Per
   DOCUMENT, not per vocabulary: ENSURE-VOCABULARY hands every walk of a
   namespace the same object, so the registry would see a re-walk as a
   duplicate. Two xs:element name=\"temp\" loaded silently until
   2026-10-05 (XSLT30TS error-0220a, XTSE0220 at xsl:import-schema)."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (c (schema-children root))
      (let* ((kind (cond ((xs-element-p c "element") :element)
                         ((xs-element-p c "attribute") :attribute)
                         ((or (xs-element-p c "complexType") (xs-element-p c "simpleType")) :type)
                         ((xs-element-p c "group") :group)
                         ((xs-element-p c "attributeGroup") :attribute-group)
                         ((xs-element-p c "notation") :notation)))
             (name (and kind (schema-attr c "name"))))
        (when name
          (when (gethash (cons kind name) seen)
            (error "schema declares two top-level ~(~a~) components named ~s (sch-props-correct)"
                   kind name))
          (setf (gethash (cons kind name) seen) t))))))

(defun vocabulary-top-level-names (vocabulary)
  "(SYMBOL-SPACE . LOCAL) for every top-level component VOCABULARY
   declares, its namespace being VOCABULARY's: types (simple and complex
   share one symbol space), elements, attributes, groups, attribute
   groups. Moved here from the XSLT compiler's schema roles (internal record of 2026-12-05),
   where it was %VOCABULARY-TOP-LEVEL-NAMES, so the one comparison
   (INCOMPATIBLE-VOCABULARY-COMPONENTS) serves XQuery's modules too."
  (let ((names '()))
    (flet ((space (kind table)
             (maphash (lambda (local v) (declare (ignore v)) (push (cons kind local) names)) table)))
      (space :type (xsd-vocabulary-simple-types vocabulary))
      (space :type (xsd-vocabulary-complex-types vocabulary))
      (space :element (xsd-vocabulary-elements vocabulary))
      (space :attribute (xsd-vocabulary-attributes vocabulary))
      (space :group (xsd-vocabulary-groups vocabulary))
      (space :attribute-group (xsd-vocabulary-attribute-groups vocabulary)))
    names))

(defun incompatible-vocabulary-components (vocabularies-a vocabularies-b one-set-p)
  "The first (SPACE NAMESPACE LOCAL) that a vocabulary of VOCABULARIES-A and
   one of VOCABULARIES-B both declare when they are not one set of
   components, or NIL: the union of the two is then not a valid schema.
   Two vocabularies are one set when they are one object, or when ONE-SET-P
   (called with the two) says so — the host's identity of the schema
   documents walked into each: one document walked twice is still one set
   of components.

   THE REGISTRY CHECK, one rule for both hosts (internal record of 2026-12-05, decision of 2026-12-05):
   the XSLT compiler's schema roles (XTSE0220; XSLT 4.0's
   spec:xslt-40#multiple-schemas “Multiple Schemas” keeps `the requirement that all schemas used in a transformation
   must be compatible') and XQuery's modules, whose participating ISSDs
   XQuery 3.1 §2.2.5 Consistency Constraints requires to be equivalent
   without defining a result when they are not. A definition from another
   document is taken as incompatible without further analysis, which XDM
   permits (the schema roles' reading since internal record of 2026-10-29)."
  (dolist (a vocabularies-a)
    (dolist (b vocabularies-b)
      (when (and (not (eq a b))
                 (equal (xsd-vocabulary-uri a) (xsd-vocabulary-uri b))
                 (not (funcall one-set-p a b)))
        (let ((shared (intersection (vocabulary-top-level-names a)
                                    (vocabulary-top-level-names b)
                                    :test #'equal)))
          (when shared
            (return-from incompatible-vocabulary-components
              (list (car (first shared)) (xsd-vocabulary-uri a) (cdr (first shared))))))))))

(define-condition unread-identity-constraint (cl-xml-vocabularies/dom:skipped-rec-feature)
  ((kind :initarg :kind :reader unread-identity-constraint-kind)
   (name :initarg :name :reader unread-identity-constraint-name)
   (element :initarg :element :reader unread-identity-constraint-element)
   (why :initarg :why :reader unread-identity-constraint-why))
  (:report
   (lambda (c stream)
     (format stream "the xs:~(~a~) ~@[~a ~]on element ~@[~a~] is not checked: ~a — XSD 1.1 Part 1 §3.11.6 ~
                     Selector Value OK / Fields Value OK; instances are validated as if it were absent"
             (unread-identity-constraint-kind c) (unread-identity-constraint-name c)
             (unread-identity-constraint-element c) (unread-identity-constraint-why c))))
  ;; its row of DOM:+SKIPPED-REC-FEATURES+
  (:default-initargs :key :xsd-identity-constraint-paths)
  (:documentation
   "Signalled for each identity constraint (xs:unique, xs:key, xs:keyref)
    the walker cannot read (PARSE-IDENTITY-CONSTRAINT): a selector or field
    outside the restricted XPath of XSD 1.1 Part 1 §3.11.6, an unresolved
    prefix or refer, a keyref's refer that names no key or unique
    (src-resolve; internal record of 2026-11-12, decision of 2026-11-12), no name. Such a schema breaks a
    schema component constraint (Selector Value OK, Fields Value OK) or
    QName resolution. A step in the xmlns namespace was this family's from
    internal record of 2026-11-12 until internal record of 2026-11-12 (decision of 2026-11-12): it is read now, and said by
    XMLNS-IDENTITY-CONSTRAINT-STEP. Until 2026-10-19 the
    constraint was dropped with no message, and an instance it refuses
    validated in silence. Handle or muffle this class. Under
    DOM:*STRICT-READINGS* the schema is refused instead
    (DOM:SKIPPED-REC-FEATURE-REFUSED, code CXSR0002; SV0a)."))

(define-condition xmlns-identity-constraint-step (cl-xml-vocabularies/dom:skipped-rec-feature)
  ((kind :initarg :kind :reader xmlns-identity-constraint-step-kind)
   (name :initarg :name :reader xmlns-identity-constraint-step-name)
   (element :initarg :element :reader xmlns-identity-constraint-step-element)
   (why :initarg :why :reader xmlns-identity-constraint-step-why))
  (:report
   (lambda (c stream)
     (format stream "the xs:~(~a~) ~@[~a ~]on element ~@[~a~] is checked as written, and ~a — ~
                     Namespaces in XML §3, the prefix xmlns only declares; XSD 1.1 Part 1 §3.11.4"
             (xmlns-identity-constraint-step-kind c) (xmlns-identity-constraint-step-name c)
             (xmlns-identity-constraint-step-element c) (xmlns-identity-constraint-step-why c))))
  ;; its row of DOM:+SKIPPED-REC-FEATURES+
  (:default-initargs :key :xsd-identity-constraint-xmlns-steps)
  (:documentation
   "Signalled for each identity constraint (xs:unique, xs:key, xs:keyref)
    whose selector or field has a step in the xmlns namespace (%IC-XMLNS-WHY):
    by prefix, wildcard, attribute:: or an xpathDefaultNamespace. No node is
    in that namespace, so the step selects nothing; the constraint is KEPT
    and checked as written, the REC's answer — an xs:key whose field is
    @xmlns:a finds every selected element lacking its field, and a field
    `@xmlns:a | @k' still checks @k (internal record of 2026-11-12, decision of 2026-11-12). From internal record of 2026-11-12
    until then the constraint was left out (UNREAD-IDENTITY-CONSTRAINT, `not
    checked'). A warning, the words `selects nothing'; handle or muffle this
    class. Under DOM:*STRICT-READINGS* the schema is refused instead
    (DOM:SKIPPED-REC-FEATURE-REFUSED, code CXSR0003)."))

(defstruct ic-document-set
  "The SCHEMA DOCUMENT SET of one walk made with no *VOCABULARY-SCOPE*
   bound: the vocabularies it walked, and the (URI . LOCAL) of every xs:key
   and xs:unique in its documents — what a keyref's refer in them is judged
   against (IC-REFER-NAMES-KEY-P). Such a walk merges into the image
   registry's vocabularies, whose names accumulate over every walk the
   image has made, so until internal record of 2026-11-13 (decision of 2026-11-09) a no-namespace key K
   one schema declared answered a refer K in an unrelated schema walked
   later. Under a scope the set is the scope itself."
  (vocabularies nil :type list)
  (names nil :type list))

(defvar *identity-constraint-walk-set* nil
  "The IC-DOCUMENT-SET of the walk in progress when no *VOCABULARY-SCOPE*
   is bound: made by the outermost WALK-XSD-TREE, so that every document
   it includes and imports joins the same set; NIL outside a walk, and
   under a scope, whose set is the scope (internal record of 2026-11-13, decision of 2026-11-09).")

(defun record-identity-constraint-names (root vocab)
  "Record on VOCAB the name of every xs:key and xs:unique in the schema
   document whose xs:schema is ROOT (outside xs:annotation, whose content
   is no component), before WALK-XSD-TREE walks its components — so a
   keyref read before the declaration that holds its key, a local one or
   one later in the document, finds it (IC-REFER-NAMES-KEY-P). They are
   identity-constraint definitions of VOCAB's namespace: XSD 1.1 Part 1
   §3.11.2, {target namespace} `The ·actual value· of the targetNamespace
   [attribute] of the <schema> ancestor element information item if
   present, otherwise ·absent·', which a chameleon include and the
   no-target-namespace convention give as VOCAB's (internal record of 2026-11-12, decision
   299). A walk with no scope records each also on its IC-DOCUMENT-SET as
   (URI . NAME), what its refers are judged against (internal record of 2026-11-13, decision
   325)."
  (let ((pending (list root))
        (set (xsd-vocabulary-identity-constraint-set vocab)))
    (loop while pending
          do (let ((e (pop pending)))
               (cond ((xs-element-p e "annotation"))
                     ((or (xs-element-p e "key") (xs-element-p e "unique"))
                      (let ((name (schema-attr e "name")))
                        (when name
                          (pushnew name (xsd-vocabulary-identity-constraint-names vocab) :test #'equal)
                          (when (ic-document-set-p set)
                            (pushnew (cons (xsd-vocabulary-uri vocab) name) (ic-document-set-names set)
                                     :test #'equal)))))
                     (t (setf pending (append (schema-children e) pending))))))))

(defun walk-xsd-tree (root &key base-path target-namespace-override)
  "Walk an already-parsed XSD tree whose root is ROOT (any node
   implementing the navigator protocol — cxml-stp DOM, rune-dom
   DOM, s-xml-form via wrap-sxml-tree, etc.). BASE-PATH is the
   filesystem path used to resolve xs:include / xs:import
   schemaLocation references; pass NIL when the tree was
   constructed in-memory (in which case includes/imports without
   absolute schemaLocation values can't be resolved).

   Returns the xsd-vocabulary for the schema's target namespace.
   The walker's tree access is fully navigator-driven — the
   cxml-stp coupling that was hard-coded pre-refactor (Step B,
   commit TBD) lives now only in walk-xsd-file's parse step,
   which feeds walk-xsd-tree.

   Step C bite 7.8 (sub-arc 4 prerequisite): xmlns:* prefix
   bindings on the schema root are extracted into vocab.prefix-
   bindings so cross-namespace element refs (e.g. ref='dc:title')
   can resolve their prefix to a namespace URI and find the
   right vocabulary in *xsd-vocabulary-registry*.

   The OUTERMOST walk (no other in progress) collects every document it
   reads, its includes, imports and redefinitions with it, and when the
   last is in judges their component references
   (JUDGE-SCHEMA-REFERENCES, src-resolve; internal record of 2026-11-24, decision of 2026-11-23) —
   after the whole walk, since a reference may name what a later
   document declares."
  (if (eq *schema-walk-documents* :none)
      (let ((*schema-walk-documents* '())
            (*override-walk* (make-instance 'override-walk)))
        (prog1 (%walk-xsd-document root :base-path base-path
                                        :target-namespace-override target-namespace-override)
          (judge-schema-references *schema-walk-documents*)))
      (%walk-xsd-document root :base-path base-path
                               :target-namespace-override target-namespace-override)))

(defun call-with-one-schema-walk (thunk)
  "THUNK's values, every schema walk it makes ONE outermost walk: the
   documents of all of them are judged together, once the last is in
   (JUDGE-SCHEMA-REFERENCES), and every vocabulary they were walked into
   is finished again then (FINALISE-VOCABULARY), since each walk THUNK
   made was finished before the next was read and a type that names what
   a later document declares had nothing to be built from — for a door
   that assembles one schema from several resources, XQuery's location
   hints (XQuery 3.1 §4.11, `multiple physical resources to be assembled to
   form the schema') and fn:xsd-validator's schema roots. Until internal record of 2026-11-24
   (decision of 2026-11-24) each was an outermost walk of its own, so a document
   naming what a LATER one declares was refused alone (QT3 qischema042's
   first hint). Inside a walk already, THUNK is simply called."
  (if (eq *schema-walk-documents* :none)
      (let ((*schema-walk-documents* '())
            (*override-walk* (make-instance 'override-walk)))
        (multiple-value-prog1 (funcall thunk)
          (judge-schema-references *schema-walk-documents*)
          (when (cdr *schema-walk-documents*)
            (dolist (vocab (reverse (remove-duplicates (mapcar #'second *schema-walk-documents*))))
              ;; a type that resolved to nothing when its document was
              ;; finished is tried again: its base may be a later one's
              (dolist (table (list (xsd-vocabulary-simple-types vocab)
                                   (xsd-vocabulary-complex-types vocab)))
                (maphash (lambda (name record)
                           (declare (ignore name))
                           (when (and (xsd-vocab-type-p record)
                                      (null (xsd-vocab-type-canonical-type record)))
                             (setf (xsd-vocab-type-canonical-type record) :unset)))
                         table))
              (finalise-vocabulary vocab)))))
      (funcall thunk)))

(defun %walk-xsd-document (root &key base-path target-namespace-override)
  "WALK-XSD-TREE's walk of the one schema document ROOT, its includes and
   imports recursing through WALK-XSD-TREE; the document noted in
   *SCHEMA-WALK-DOCUMENTS* (NOTE-WALKED-SCHEMA-DOCUMENT)."
  (unless (xs-element-p root "schema")
    (error "walk-xsd-tree: root is not <xs:schema>: ~S" root))
  (check-unique-top-level-names root)
  ;; no assertion is read past any longer: canonicalisation reads each into
  ;; its type and the validator evaluates it (internal record of 2026-11-24), so the warning
  ;; UNEVALUATED-ASSERTIONS that stood here (2026-10-18) is retired
  (let* ((*identity-constraint-walk-set*
           (or *identity-constraint-walk-set*
               (and (null *vocabulary-scope*) (make-ic-document-set))))
         (tns (or (schema-attr root "targetNamespace")
                  target-namespace-override
                  ""))
         (vocab (ensure-vocabulary tns))
         ;; the schema document set this walk is part of (internal record of 2026-11-13,
         ;; decision of 2026-11-09): the scope, else the outermost walk's own
         (set (or *vocabulary-scope* *identity-constraint-walk-set*)))
    (setf (xsd-vocabulary-identity-constraint-set vocab) set)
    (when (ic-document-set-p set)
      (pushnew vocab (ic-document-set-vocabularies set)))
    ;; Form defaults (arc 3): spec default is unqualified for both.
    ;; See the struct slots' own comment for the include caveat.
    (setf (xsd-vocabulary-element-form-default vocab)
          (if (equal (schema-attr root "elementFormDefault") "qualified")
              :qualified :unqualified)
          (xsd-vocabulary-attribute-form-default vocab)
          (if (equal (schema-attr root "attributeFormDefault") "qualified")
              :qualified :unqualified)
          (xsd-vocabulary-block-default vocab)
          (parse-block-set (schema-attr root "blockDefault")))
    (record-identity-constraint-names root vocab)
    ;; Extract xmlns prefix bindings before walking children. Merge
    ;; with any existing bindings (an xs:include reuses the same
    ;; vocab and may add bindings from the included schema's root).
    (let ((bindings (extract-xmlns-bindings root)))
      ;; The merged table is the FALLBACK for record-less callers
      ;; (see *DOCUMENT-BINDINGS*); the walk itself, and every record
      ;; it makes, resolve against THIS document's bindings.
      (when bindings
        (setf (xsd-vocabulary-prefix-bindings vocab)
              (union bindings (xsd-vocabulary-prefix-bindings vocab)
                     :key #'car :test #'equal)))
      (let ((*document-bindings* bindings))
        (walk-schema-children root vocab base-path))
      (note-walked-schema-document root vocab bindings))
    vocab))

(defun note-walked-schema-document (root vocab bindings)
  "ROOT, walked into VOCAB with BINDINGS, onto the outermost walk's
   *SCHEMA-WALK-DOCUMENTS*."
  (unless (eq *schema-walk-documents* :none)
    (push (list root vocab bindings) *schema-walk-documents*)))

(defparameter +schema-reference-attributes+
  '(("element" ("ref" . :element) ("type" . :type) ("substitutionGroup" . :elements))
    ("attribute" ("ref" . :attribute) ("type" . :type))
    ("group" ("ref" . :group))
    ("attributeGroup" ("ref" . :attribute-group))
    ("restriction" ("base" . :type))
    ("extension" ("base" . :type))
    ("list" ("itemType" . :type))
    ("union" ("memberTypes" . :types))
    ("alternative" ("type" . :type)))
  "Each schema element whose attributes are QName references to components,
   with the attribute and the kind of component it names (:ELEMENTS and
   :TYPES a list of such QNames) — the kinds of XSD 1.1 Part 1 §3.17.6.2
   (QName resolution (Schema Document), src-resolve) the reader resolves.
   A keyref's refer is judged apart (JUDGE-PENDING-KEYREFS).")

(defun %schema-element-references (element)
  "(ATTRIBUTE QNAME KIND) for each component reference ELEMENT's own
   attributes hold (+SCHEMA-REFERENCE-ATTRIBUTES+), a list attribute's
   QNames one by one."
  (when (equal (cl-xml-vocabularies/dom:namespace-uri element) +xsd-namespace+)
    (loop for (attribute . kind) in (cdr (assoc (cl-xml-vocabularies/dom:local-name element)
                                                +schema-reference-attributes+ :test #'equal))
          for value = (schema-attr element attribute)
          when value
            nconc (case kind
                    (:elements (mapcar (lambda (q) (list attribute q :element)) (split-whitespace value)))
                    (:types (mapcar (lambda (q) (list attribute q :type)) (split-whitespace value)))
                    (t (list (list attribute value kind)))))))

(defun %schema-document-references (root)
  "(OWNER ATTRIBUTE QNAME KIND) for every component reference the schema
   document ROOT holds, in document order. xs:annotation is not entered:
   nothing in it is a component. Nor is what an xs:override made no
   component of the schema (%OVERRIDE-UNREAD-P): a child of one that
   replaced nothing — `It is not an error for an <override> element to
   contain a source declaration which matches nothing in the target set,
   but it will be ignored' (XSD 1.1 Part 1 §4.2.5) — and an original one
   replaced."
  (let ((out '()))
    (labels ((walk (e)
               (unless (or (xs-element-p e "annotation") (%override-unread-p e))
                 (dolist (r (%schema-element-references e)) (push (cons e r) out))
                 (dolist (c (schema-children e)) (walk c)))))
      (walk root))
    (nreverse out)))

(defun %vocabulary-declares-p (vocab local kind)
  "Does VOCAB hold a top-level component of KIND named LOCAL — the walker's
   tables, which src-resolve's `appropriate property of the schema' is (XSD
   1.1 Part 1 §3.17.6.2 clause 1)?"
  (some (lambda (table) (gethash local table))
        (ecase kind
          (:element (list (xsd-vocabulary-elements vocab)))
          (:attribute (list (xsd-vocabulary-attributes vocab)))
          (:group (list (xsd-vocabulary-groups vocab)))
          (:attribute-group (list (xsd-vocabulary-attribute-groups vocab)))
          (:type (list (xsd-vocabulary-simple-types vocab) (xsd-vocabulary-complex-types vocab))))))

(defun %xs-component-p (local kind vocab walked)
  "Does the XSD namespace hold a component of KIND named LOCAL, as far as
   this walk can say? A built-in type does; otherwise the schema for
   schemas is asked when it is one of WALKED, this walk's vocabularies
   (VOCAB itself when it is the one walked). Without it a type is a
   built-in or nothing, and any other kind is not judged (T): its
   component would be the schema for schemas', which no document of the
   walk provides (QT3's tools/schema-for-xslt30.xsd, `ref=\"xs:schema\"')."
  (let ((xs (if (equal (xsd-vocabulary-uri vocab) +xsd-namespace+)
                vocab
                (find (find-vocabulary +xsd-namespace+) walked))))
    (cond ((and (eq kind :type) (find-type *builtin-registry* (xs-qname local))) t)
          (xs (and (%vocabulary-declares-p xs local kind) t))
          (t (not (eq kind :type))))))

(defun %unresolved-reference (qname kind vocab walked owner)
  "NIL when QNAME, a reference to a component of KIND written on the schema
   element OWNER (walked into VOCAB), resolves; else the expanded name it
   names, a string. XSD's reading alone (%REFERENCE-NAMESPACE, OWNER's
   in-scope namespaces, an unprefixed name with no default namespace in no
   namespace when OWNER's document has a targetNamespace) — the reader's
   own since internal record of 2026-11-24 (decision of 2026-11-24; REFERENCE-BINDINGS). Until then the
   reader's older reading was asked too and either resolving was enough, so
   a reference XSD reads as {}a loaded when the document declared its own
   `a'. A namespace no schema document of WALKED, this walk's, provides —
   an import with no usable location, one another xsl:import-schema may
   yet supply — is not judged, but an absent one in a document that has a
   targetNamespace and imports no absent namespace names nothing, walked
   or not: XSD 1.1 Part 1 §3.17.6.2 clause 4.1. An XSD-namespace type is a
   built-in or the schema for schemas'; a prefix bound nowhere names
   nothing. The QName's whitespace is collapsed first, as xs:QName's
   whiteSpace facet does."
  (multiple-value-bind (prefix local)
      (split-qname (string-trim '(#\Space #\Tab #\Newline #\Return) qname))
    (let* ((ns (%reference-namespace prefix vocab owner))
           (target (and ns (if (equal ns (xsd-vocabulary-uri vocab))
                               vocab
                               (find-vocabulary ns)))))
      (flet ((names (uri)
               (format nil "names {~a}~a, which no schema document declares as ~(~a~)"
                       uri local (substitute #\Space #\- (string kind)))))
        (cond ((equal ns +xsd-namespace+)
               (unless (%xs-component-p local kind vocab walked) (names +xsd-namespace+)))
              ((null ns)
               (format nil "names nothing: its prefix ~s is bound to no namespace" prefix))
              ((and (equal ns "")
                    (%ic-schema-target-namespace owner)
                    (not (%ic-no-namespace-import-p (%ic-schema-element owner))))
               (format nil "names {}~a, in no namespace, which its document — it has a targetNamespace — does not import (clause 4.1)"
                       local))
              ((and target (member target walked)
                    (not (%vocabulary-declares-p target local kind)))
               (names ns)))))))

(define-condition unresolved-schema-references (error)
  ((references :initarg :references :reader unresolved-schema-references-references))
  (:report
   (lambda (c stream)
     (let ((named (unresolved-schema-references-references c)))
       (format stream "the schema references ~d component~:p it does not declare (XSD 1.1 Part 1 §3.17.6.2, src-resolve): ~{~a~^; ~}"
               (length named) named))))
  (:documentation
   "JUDGE-SCHEMA-REFERENCES' refusal: REFERENCES, each a reference that
   names no component, in words. Its own class since internal record of 2026-11-24 (decision
   845), so a door that assembles one schema from several location hints
   can answer it as a schema that is not valid (XQuery 3.1 §4.11,
   err:XQST0012)."))

(defun judge-schema-references (documents)
  "src-resolve over the schema DOCUMENTS one walk read (WALK-XSD-TREE's
   *SCHEMA-WALK-DOCUMENTS*, each (ROOT VOCAB BINDINGS)): every component
   reference in them (%SCHEMA-DOCUMENT-REFERENCES) must name a component
   of its kind, XSD 1.1 Part 1 §3.17.6.2 (QName resolution (Schema
   Document)) clause 1, `That component is a member of the value of the
   appropriate property of the schema'. One that names none
   (%UNRESOLVED-REFERENCE) refuses the schema, every such reference named
   in one error, UNRESOLVED-SCHEMA-REFERENCES. Until internal record of 2026-11-24 (decision
   816) the reader dropped it in silence — BUILD-ELEMENT-DECL answered NIL
   and the particle was gone, so XQUF 3.0 Appendix E.1's schema text, whose
   transformWithExpr writes `ref=\"pathExpr\"' with no default namespace,
   loaded and refused every transformWithExpr (internal record of 2026-11-23 F2). A walk
   holding an xs:override is judged on what the override made the schema
   (%SCHEMA-DOCUMENT-REFERENCES; internal record of 2026-11-25, decision of 2026-11-25)."
  (let ((walked (remove-duplicates (mapcar #'second documents)))
        (unresolved '()))
    (dolist (document (reverse documents))
      (destructuring-bind (root vocab bindings) document
        (let ((*document-bindings* bindings))
          (loop for (owner attribute qname kind) in (%schema-document-references root)
                for missing = (%unresolved-reference qname kind vocab walked owner)
                when missing
                  do (push (format nil "xs:~a/@~a ~s ~a"
                                   (cl-xml-vocabularies/dom:local-name owner) attribute qname missing)
                           unresolved)))))
    (when unresolved
      (error 'unresolved-schema-references
             :references (remove-duplicates (nreverse unresolved) :test #'equal :from-end t)))))

(defun extract-xmlns-bindings (root)
  "Return an alist of (prefix-string . uri-string) extracted from
   ROOT's xmlns:* declarations. Default xmlns (bare `xmlns`)
   uses the empty string as key. Tree-shape-aware:

   - s-xml-form: attribute keys are symbols in the
     cl-xml-xmlns package with the prefix as symbol-name.
   - cxml-stp DOM: xmlns declarations don't appear in
     nav:attributes; cxml-stp:map-extra-namespaces enumerates
     them from the element's namespace context.

   The two extractions union; calling code merges results into
   vocab.prefix-bindings."
  (let ((xmlns-pkg (find-package "com.afluentlife.xmlns"))
        (bindings '()))
    ;; nav:attributes path — handles s-xml-form, also handles
    ;; rune-dom (which exposes xmlns via the xmlns namespace) if
    ;; we encounter it.
    (dolist (attr (cl-xml-vocabularies/dom:attributes root))
      (cond
        ((and (consp attr) (symbolp (car attr))
              xmlns-pkg
              (eq (symbol-package (car attr)) xmlns-pkg))
         (let ((name (symbol-name (car attr))))
           (cond
             ((string= name "xmlns")
              (push (cons "" (cdr attr)) bindings))
             (t
              (push (cons name (cdr attr)) bindings)))))
        ((cl-xml-vocabularies/dom:node-p attr)
         (let ((ns-uri (cl-xml-vocabularies/dom:namespace-uri attr))
               (local (cl-xml-vocabularies/dom:local-name attr)))
           (cond
             ((equal ns-uri "http://www.w3.org/2000/xmlns/")
              ;; Default xmlns has local-name "xmlns" — its binding
              ;; key is the empty prefix, matching the cons-branch
              ;; and cxml-stp's map-extra-namespaces convention.
              (push (cons (if (equal local "xmlns") "" local)
                          (cl-xml-vocabularies/dom:string-value attr))
                    bindings))
             ((equal local "xmlns")
              (push (cons ""
                          (cl-xml-vocabularies/dom:string-value attr))
                    bindings)))))))
    ;; Namespace declarations through the navigator, so this works for
    ;; every backend. Until 2026-08-19 it read STP's map-extra-namespaces
    ;; behind a `typep cxml-stp:element` guard, and its own comment
    ;; admitted the consequence: "for other shapes … a no-op" — a schema
    ;; parsed by anything but STP silently lost its xmlns:* prefixes.
    (dolist (b (cl-xml-vocabularies/dom:in-scope-namespace-bindings root))
      (push (cons (car b) (cdr b)) bindings))
    ;; Dedup by prefix — if both extraction paths yielded the same
    ;; binding, keep one. Order doesn't matter for resolution.
    (delete-duplicates (nreverse bindings) :key #'car :test #'equal)))

(define-condition override-not-read (error)
  ((location :initarg :location :initform nil :reader override-not-read-location)
   (document :initarg :document :initform nil :reader override-not-read-document)
   (what :initarg :what :initform nil :reader override-not-read-what))
  (:report
   (lambda (c stream)
     (format stream "xs:override~@[ of ~s~] is not read by this processor~@[: ~a~] (XSD 1.1 Part 1 §4.2.5, Overriding component definitions): the schema~@[ document ~a~] is refused, not read as if the override were absent"
             (override-not-read-location c) (override-not-read-what c) (override-not-read-document c))))
  (:documentation
   "The reader's refusal, by name, of an xs:override it cannot read as
   XSD 1.1 Part 1 §4.2.5 asks — WHAT says which part. Since internal record of 2026-11-25
   (decision of 2026-11-25) the reader reads xs:override (PROCESS-OVERRIDE); what
   is left is a child matching a group or attributeGroup child of an
   xs:redefine in the target set, which Appendix F.2 replaces and the
   reader does not redefine (PROCESS-REDEFINE). From internal record of 2026-11-24 (decision
   844) until then every xs:override was refused so, and before that it
   was read as nothing. Each door answers its standard code for a schema it
   cannot use: XQuery import schema err:XQST0059 (XQuery 3.1 §4.11),
   xsl:import-schema XTSE0220 (XSLT 3.0 §3.14), fn:xsd-validator
   err:FODC0015 (F&O 4.0 fn:xsd-validator)."))

(define-condition circular-schema-component (error)
  ((kind :initarg :kind :reader circular-schema-component-kind)
   (names :initarg :names :reader circular-schema-component-names)
   (clause :initarg :clause :reader circular-schema-component-clause))
  (:report
   (lambda (c stream)
     (format stream "the ~a ~{~a~^ → ~} is circular (~a): the schema is refused"
             (circular-schema-component-kind c) (circular-schema-component-names c)
             (circular-schema-component-clause c))))
  (:documentation
   "The reader's refusal of a schema component that reaches itself where the
   spec says it must not, found at the first return to it and before it is
   built again: KIND names the component kind, NAMES the expanded names of
   the cycle in order (its first again last, when the cycle is known), and
   CLAUSE the constraint with its spec. A model group definition, XSD 1.1
   Part 1 §3.8.6.1 clause 2 (BUILD-GROUP-REF-PARTICLE); a complex type
   definition, XSD 1.1 Part 1 §3.4.6.1 clause 3 (%ENSURE-COMPLEX-CANONICAL-
   TYPE); an element declaration's substitution group, XSD 1.1 Part 1
   §3.3.6.1 clause 5 (JUDGE-SUBSTITUTION-GROUP-CYCLES). Until internal record of 2026-11-25
   (decision of 2026-11-25) the first two recursed until the control stack was
   exhausted, which killed an image under the W3C XSD suite's ms groupB012,
   and the third loaded."))

(defun %override-unread-p (element)
  "Is ELEMENT no component of the schema because of an xs:override — a
   child of one that has replaced nothing, or an original one replaced
   (OVERRIDE-WALK's elements)?"
  (and *override-walk*
       (member (gethash element (override-walk-elements *override-walk*)) '(:unread :replaced))))

(defun %override-entries (override-elt)
  "OVERRIDE-ELT's children as override entries, (LOCAL-NAME NAME ELEMENT)
   for each named simpleType, complexType, group, attributeGroup, element,
   attribute or notation, each noted :UNREAD until it replaces something.
   Two of one element type and name are refused: Appendix F.2 clause 1
   replaces a component by `a child E1 with the same element type and the
   same value for its name attribute', and with two the transformation
   names no result (the W3C XSD suite's saxon over021)."
  (let ((entries '()))
    (dolist (c (schema-children override-elt) (nreverse entries))
      (let ((local (cl-xml-vocabularies/dom:local-name c))
            (name (schema-attr c "name")))
        (when (and name
                   (member local '("simpleType" "complexType" "group" "attributeGroup"
                                   "element" "attribute" "notation")
                           :test #'equal)
                   (equal (cl-xml-vocabularies/dom:namespace-uri c) +xsd-namespace+))
          (when (find-if (lambda (e) (and (equal (first e) local) (equal (second e) name))) entries)
            (error "xs:override of ~s holds two xs:~a children named ~s: XSD 1.1 Part 1 Appendix F.2 clause 1 (Transformation for xs:override) replaces a component by the one child of its element type and name"
                   (schema-attr override-elt "schemaLocation") local name))
          (when *override-walk*
            (let ((table (override-walk-elements *override-walk*)))
              (unless (gethash c table) (setf (gethash c table) :unread))))
          (push (list local name c) entries))))))

(defun %overriding-child (child)
  "CHILD, a child of an xs:schema or xs:redefine being walked, as the
   override children in force (*OVERRIDE-CHILDREN*) leave it: the one of
   its element type and name that replaces it (XSD 1.1 Part 1 Appendix F.2
   clause 1), noted :READ and CHILD :REPLACED; else CHILD itself (clause
   2)."
  (let* ((name (and *override-children* (schema-attr child "name")))
         (entry (and name
                     (equal (cl-xml-vocabularies/dom:namespace-uri child) +xsd-namespace+)
                     (find-if (lambda (e)
                                (and (equal (first e) (cl-xml-vocabularies/dom:local-name child))
                                     (equal (second e) name)))
                              *override-children*))))
    (cond ((null entry) child)
          (t (when *override-walk*
               (let ((table (override-walk-elements *override-walk*)))
                 (setf (gethash (third entry) table) :read
                       (gethash child table) :replaced)))
             (third entry)))))

(defun %note-override-component (vocab element overriding-p)
  "ELEMENT, a top-level component read into VOCAB in this walk —
   OVERRIDING-P when an xs:override put it there — noted under its name
   (type definitions one symbol space). A second, different declaration of
   the name where either came through an override is refused:
   XSD 1.1 Part 1 §4.2.5's note on a document both included and non-vacuously
   overridden, or overridden twice in different ways — `the resulting
   schema will have duplicate and conflicting versions of some components
   and will not be conforming' (saxon over022). The same declaration
   walked again (SAME-SCHEMA-PLACE-P) is no conflict, and a walk without
   an override refuses nothing here."
  (let ((name (schema-attr element "name"))
        (local (cl-xml-vocabularies/dom:local-name element)))
    (when (and *override-walk* name)
      (let* ((space (if (member local '("simpleType" "complexType") :test #'equal) "type" local))
             (key (list (xsd-vocabulary-uri vocab) space name))
             (table (override-walk-components *override-walk*))
             (seen (gethash key table)))
        (cond ((null seen) (setf (gethash key table) (cons element overriding-p)))
              ((same-schema-place-p (car seen) element)
               (when overriding-p (setf (cdr (gethash key table)) t)))
              ((or overriding-p (cdr seen))
               (error "xs:override gives the ~a {~a}~a two conflicting declarations (XSD 1.1 Part 1 §4.2.5, Overriding component definitions: `duplicate and conflicting versions of some components'): a schema document both included and overridden, or overridden twice in different ways"
                      space (xsd-vocabulary-uri vocab) name)))))))

(defun %refuse-self-deriving-override (element vocab)
  "Refuse ELEMENT, an override child read as a top-level simpleType or
   complexType of VOCAB, when its derivation's base names itself:
   XSD 1.1 Part 1 §4.2.5, `In <redefine>, components are allowed or required to
   refer to themselves. There is no similar special treatment in
   <override>. Overriding components are constructed as if the overridden
   components had never existed' — so the base is the type being defined, a
   circular definition (XSD 1.1 Part 1 §3.16.6.1 Simple Type Definition
   Properties Correct and XSD 1.1 Part 1 §3.4.6.1 Complex Type Definition Properties
   Correct, `no circular definitions'; saxon over011, over014)."
  (let* ((deriv (%first-derivation element))
         (base (and deriv (schema-attr deriv "base")))
         (name (schema-attr element "name")))
    (when (and base (%self-derivation-p (string-trim " " base) name))
      (multiple-value-bind (prefix local) (split-qname (string-trim " " base))
        (declare (ignore local))
        (when (equal (%reference-namespace prefix vocab deriv) (xsd-vocabulary-uri vocab))
          (error "xs:override: the ~a ~s derives from ~s, itself — an overriding component is constructed as if the overridden one had never existed (XSD 1.1 Part 1 §4.2.5), so its definition is circular"
                 (cl-xml-vocabularies/dom:local-name element) name base))))))

(defun %judge-override-component (vocab child original)
  "CHILD, a top-level child of an xs:schema being walked into VOCAB as the
   override children in force leave ORIGINAL (%OVERRIDING-CHILD): a named
   component is noted for the conflicts an override can make
   (%NOTE-OVERRIDE-COMPONENT), and an overriding type definition refused
   when it derives from itself (%REFUSE-SELF-DERIVING-OVERRIDE)."
  (when (some (lambda (local) (xs-element-p child local))
              '("element" "attribute" "simpleType" "complexType" "group" "attributeGroup"))
    (%note-override-component vocab child (not (eq child original)))
    (when (and (not (eq child original))
               (or (xs-element-p child "simpleType") (xs-element-p child "complexType")))
      (%refuse-self-deriving-override child vocab))))

(defun %walk-override-target (location base-path vocab children)
  "Walk the schema document LOCATION (resolved against BASE-PATH) into
   VOCAB as override(E, Dold): CHILDREN in force (*OVERRIDE-CHILDREN*) for
   it and every document an include or override in it reaches — the
   target set, XSD 1.1 Part 1 §4.2.5 — a document with no targetNamespace
   taking VOCAB's (chameleon(tns(Dnew), Dold), clause 2.3). An unresolvable
   location contributes nothing, as an include's does. src-override clause
   2: a targetNamespace, when Dold has one, must be Dnew's. A target
   reached again under the same children has closed (`it is possible to
   terminate as soon as … further computation will have no effect')."
  (let ((resolved (resolve-schema-location location base-path)))
    (when (and resolved (probe-file resolved))
      (let* ((path (truename resolved))
             (key (cons (namestring path) (mapcar #'third children))))
        (unless (and *override-walk* (member key (override-walk-visited *override-walk*) :test #'equal))
          (when *override-walk* (push key (override-walk-visited *override-walk*)))
          (let* ((root (cl-xml-vocabularies/dom:document-element
                        (cl-xml-vocabularies/dom:parse-file-with-base-uri path)))
                 (old (schema-attr root "targetNamespace")))
            (when (and old (not (equal old (xsd-vocabulary-uri vocab))))
              (error "xs:override of ~s: its targetNamespace ~s is not the overriding document's ~:[(none)~;~:*~s~] (XSD 1.1 Part 1 §4.2.5, src-override clause 2)"
                     location old (let ((new (xsd-vocabulary-uri vocab))) (and (plusp (length new)) new))))
            (let ((*override-children* children)
                  (*visited-schemas* (cons (namestring path) *visited-schemas*)))
              (walk-xsd-tree root :base-path path
                                  :target-namespace-override (xsd-vocabulary-uri vocab)))))))))

(defun %node-base-path (node)
  "The file NODE's document was read from, as a pathname, or NIL: its base
   URI, a file: URI or a native path. A schema walked as a node (WALK-XSD-
   ELEMENT: fn:xsd-validator's roots, read as fn:doc reads them) has no
   BASE-PATH, and an override's relative schemaLocation is resolved against
   this instead."
  (let ((uri (cl-xml-vocabularies/dom:base-uri (cl-xml-vocabularies/dom:root node))))
    (cond ((or (null uri) (equal uri "")) nil)
          ;; the rule's inverse (internal record of 2026-12-17): (subseq uri 7) left Windows'
          ;; /C:/… with no drive, merged as C:/C:/… (867's override)
          ((and (> (length uri) 5) (string-equal "file:" uri :end2 5))
           (pathname (cl-xml-vocabularies/dom:file-uri-native-path-string uri)))
          ;; a native absolute path: on Windows the base URI of a document
          ;; read from a drive path is that path, `C:/…' (internal record of 2026-12-17,
          ;; measured: 867's fn:xsd-validator found no base there)
          ((cl-xml-vocabularies/dom:native-absolute-path-string-p uri) (pathname uri)))))

(defun process-override (override-elt vocab base-path)
  "<xs:override schemaLocation=\"...\"> — XSD 1.1 Part 1 §4.2.5
   (Overriding component definitions): `schema(Dnew) contains not only the
   components in immed(Dnew), but also the components in
   schema(override(E,Dold))'. Dold is walked into VOCAB with E's children
   in force (%WALK-OVERRIDE-TARGET), each replacing the top-level component
   of its element type and name (%OVERRIDING-CHILD) — Appendix F.2
   (Transformation for xs:override) clause 1. Inside a target already, E is
   the override E2 of clause 4: the children in force (O1's) first, then
   E2's own that match none of them (clauses 4.1-4.3). A child that matches
   nothing stays no component (`it will be ignored'). Until internal record of 2026-11-25
   (decision of 2026-11-25) every xs:override was refused, OVERRIDE-NOT-READ
   (internal record of 2026-11-24, decision of 2026-11-24); before that it was read as nothing."
  (let* ((own (%override-entries override-elt))
         (children (append *override-children*
                           (remove-if (lambda (e)
                                        (find-if (lambda (o) (and (equal (first o) (first e))
                                                                  (equal (second o) (second e))))
                                                 *override-children*))
                                      own))))
    (%walk-override-target (schema-attr override-elt "schemaLocation")
                           (or base-path (%node-base-path override-elt))
                           vocab children)))

(defun walk-schema-children (schema-elt vocab base-path)
  "Walk the top-level children of <xs:schema> dispatching by tag — each
   named component as the override children in force leave it
   (%OVERRIDING-CHILD; XSD 1.1 Part 1 Appendix F.2 clause 1), and judged
   for what an override can make wrong (%JUDGE-OVERRIDE-COMPONENT)."
  (dolist (original (schema-children schema-elt))
    (let ((child (%overriding-child original)))
      (%judge-override-component vocab child original)
      (cond
        ((xs-element-p child "include")
         (process-include child vocab base-path))
        ((xs-element-p child "import")
         (process-import child vocab base-path))
        ((xs-element-p child "redefine")
         (process-redefine child vocab base-path))
        ((xs-element-p child "override")
         (process-override child vocab base-path))
        ((xs-element-p child "element")
         (process-top-level-element child vocab))
        ((xs-element-p child "attribute")
         (process-top-level-attribute child vocab))
        ((xs-element-p child "simpleType")
         (process-simple-type child vocab))
        ((xs-element-p child "complexType")
         (process-complex-type child vocab))
        ((xs-element-p child "group")
         (process-group child vocab))
        ((xs-element-p child "attributeGroup")
         (process-attribute-group child vocab))
        ((xs-element-p child "annotation")
         ;; Skip; documentation only.
         nil)
        ((xs-element-p child "notation")
         ;; Phase 1 deferral.
         nil)
        (t
         ;; Unknown element at top level — record a warning so the
         ;; caller can see what we skipped.
         (warn "walk-schema-children: unrecognised top-level {~A}~A in ~A"
               (cl-xml-vocabularies/dom:namespace-uri child)
               (cl-xml-vocabularies/dom:local-name child)
               base-path))))))

;;; ===================================================================
;;; Include / import
;;; ===================================================================

(defun resolve-schema-location (location base-path)
  "Resolve a schema-location URI relative to BASE-PATH. Phase 1
   handles file-relative paths only; URL fetching deferred.

   A file: URI is the path the one rule's inverse names
   (DOM:FILE-URI-NATIVE-PATH-STRING; internal record of 2026-12-17): until then anything with
   `://' was given to PATHNAME as written, so `file:///d/a.xsd' was a
   pathname whose directory began `file:' and no file: URI resolved on any
   host. Any other `://' is still attempted as a pathname, as before.
   spec:xsd-11-1#compound-schema (implements) “Their schemaLocation
   attributes, consisting of a URI reference, identify other ·schema
   documents·, that is <schema> information items.”"
  (cond
    ((null location) nil)
    ((and (>= (length location) 5) (string-equal "file:" location :end2 5))
     (pathname (cl-xml-vocabularies/dom:file-uri-native-path-string location)))
    ((or (search "://" location)
         (and (> (length location) 0) (char= (char location 0) #\/)))
     ;; Absolute URI or absolute path — just attempt as pathname
     (pathname location))
    (t (merge-pathnames location base-path))))

(defun process-include (include-elt vocab base-path)
  "<xs:include schemaLocation=\"...\"/> — recurse with same target
   namespace. The included schema MAY omit targetNamespace (the
   chameleon pattern), in which case it inherits the includer's. Inside an
   xs:override's target set the include is an override with the children
   in force (XSD 1.1 Part 1 Appendix F.2 clause 3; %WALK-OVERRIDE-TARGET)."
  (let* ((location (schema-attr include-elt "schemaLocation"))
         (resolved (resolve-schema-location location base-path)))
    (cond (*override-children*
           (%walk-override-target location base-path vocab *override-children*))
          ((and resolved
                (probe-file resolved)
                (not (member (namestring (truename resolved))
                             *visited-schemas* :test #'equal)))
           (walk-xsd-file resolved
                          :target-namespace-override
                          (xsd-vocabulary-uri vocab))))))

(defun %redefined-hidden-name (name table)
  "The local name under which a redefined component's ORIGINAL lives
   once a <xs:redefine> has replaced it: only the redefinition's own
   self-derivation names it. NAME__redefined, or with a count when TABLE
   already hides one under it: a redefine of a document that itself
   redefines NAME hides a second original, and until internal record of 2026-11-25 (decision
   914) it took the first's name, so the inner redefinition's base named
   itself and recursed without end (the W3C XSD suite's ms addB007,
   expected valid)."
  (loop for n from 1
        for hidden = (format nil "~a__redefined~:[~;~:*~d~]" name (and (> n 1) n))
        unless (gethash hidden table) return hidden))

(defun %redefine-hide-original (name table vocab)
  "Move TABLE's entry for NAME to its hidden name, renaming the entry's
   own name and symbol so the canonical registry keeps one type object
   per expanded name. Returns the hidden name, or NIL when the
   redefined document declared no such component."
  (let ((original (gethash name table)))
    (when original
      (let ((hidden (%redefined-hidden-name name table)))
        (setf (xsd-vocab-type-name original) hidden
              (xsd-vocab-type-symbol original) (intern-vocab-symbol vocab hidden))
        ;; The included walk has already canonicalised and REGISTERED
        ;; the original under the public expanded name (measured
        ;; 2026-09-03: both records carried a cached canonical type
        ;; straight after the walk, and the redefinition's ENSURE then
        ;; answered NIL). Drop that entry and the cache, so the
        ;; original rebuilds under its hidden name and the
        ;; redefinition takes the public one, each on demand.
        (remhash (make-qname (xsd-vocabulary-uri vocab) name)
                 (registry-types (xsd-vocabulary-registry vocab)))
        ;; :UNSET, not NIL — NIL is ENSURE-VOCAB-CANONICAL-TYPE's cached
        ;; "could not be resolved", and it is honoured.
        (setf (xsd-vocab-type-canonical-type original) :unset)
        (setf (gethash hidden table) original)
        (remhash name table)
        hidden))))

(defun %ref-in-own-namespace (vocab local)
  "A QName string naming LOCAL in VOCAB's own target namespace, in the
   form the base resolver reads: prefixed with a binding for that
   namespace when one is in scope, since an UNPREFIXED reference goes
   to whatever the default namespace binding names — and schema
   documents routinely make that the XSD namespace itself."
  (let ((binding (find (xsd-vocabulary-uri vocab)
                       (effective-bindings vocab)
                       :key #'cdr :test #'equal)))
    (if (and binding (plusp (length (car binding))))
        (format nil "~a:~a" (car binding) local)
        local)))

(defun %self-derivation-p (base-ref name)
  "Is BASE-REF (a QName string, any prefix) a reference to NAME?"
  (and base-ref
       (let ((colon (position #\: base-ref)))
         (equal (if colon (subseq base-ref (1+ colon)) base-ref) name))))

(defun %first-derivation (element)
  "The first xs:restriction or xs:extension below ELEMENT, depth first, or
   NIL: the derivation a type definition makes."
  (dolist (c (schema-children element))
    (if (or (xs-element-p c "restriction")
            (xs-element-p c "extension"))
        (return c)
        (let ((d (%first-derivation c)))
          (when d (return d))))))

(defun %redefinition-base-ref (record)
  "The base= of the first xs:restriction or xs:extension in the body of the
   type RECORD (%FIRST-DERIVATION), or NIL — the derivation a redefinition
   must make of itself (%REDEFINE-TYPE)."
  (let* ((body (xsd-vocab-type-body-element record))
         (deriv (and body (%first-derivation body))))
    (and deriv (schema-attr deriv "base"))))

(defun %redefine-type (elt vocab table processor)
  "One simpleType / complexType child of <xs:redefine>: the original
   goes under its hidden name, the redefinition is processed as a
   top-level definition under NAME, and its self-derivation — `Type
   definitions must use themselves as their base type definition' —
   is redirected to the hidden original through the record's BASE-REF
   slot, which canonicalisation consults ahead of the body's own
   `base=' (the parsed schema tree is never written to: the walker is
   backend-neutral and has no write port).

   A redefinition whose derivation's base is not itself is refused: XSD
   1.1 Part 1 §4.2.4 (Redefinition Constraints and Semantics, src-redefine)
   clause 5, `each <simpleType> must have a <restriction> among its
   [children] and each <complexType> must have a restriction or extension
   among its grand-[children] the ·actual value· of whose base [attribute]
   must be the same as the ·actual value· of its own name attribute plus
   target namespace' — the name compared as %SELF-DERIVATION-P compares it.
   Until internal record of 2026-11-24 (decision of 2026-11-23) such a redefinition replaced the original
   in silence (XQUF 3.0 Appendix E.1's simpleMapExpr, extending `expr')."
  (let* ((name (schema-attr elt "name"))
         (hidden (and name (%redefine-hide-original name table vocab))))
    (funcall processor elt vocab)
    (let* ((new (and name (gethash name table)))
           (base-ref (and new (%redefinition-base-ref new))))
      (unless (%self-derivation-p base-ref name)
        (error "xs:redefine of the ~a ~s: its derivation's base is ~:[absent~;~:*~s~], not itself (XSD 1.1 Part 1 §4.2.4, src-redefine clause 5)"
               (cl-xml-vocabularies/dom:local-name elt) name base-ref))
      (when hidden
        (setf (xsd-vocab-type-base-ref new)
              (%ref-in-own-namespace vocab hidden))))))

(defun process-redefine (redefine-elt vocab base-path)
  "<xs:redefine schemaLocation=\"...\"> — XSD 1.1 Part 1 §4.2.4,
   include-then-override. The redefined document is walked into this
   vocabulary exactly as an xs:include would walk it (`redefinition
   pre-processing is applied … to the schema corresponding to the
   schema document chameleon(tns(D1), D2)' — a redefined document
   without a targetNamespace takes the redefining one's). Then each
   type definition child replaces the same-named component: `Type
   definitions must use themselves as their base type definition' —
   so the ORIGINAL is kept under a hidden name that only the
   redefinition's self-derivation names, and every other reference to
   NAME resolves to the redefinition. Group and attribute-group
   redefinitions (`supersets or subsets of their original definitions,
   … including exactly one reference to themselves') are NOT yet
   supported: the original is kept and a warning names the gap — a
   refusal, not a silent skip. Until 2026-09-03 the walker warned and
   skipped the whole element, so a redefined document contributed
   nothing (XSLT30TS import-schema-189/190).

   In an xs:override's target set, each child is first as the override
   children in force leave it (Appendix F.2 replaces the children of an
   xs:redefine as of an xs:schema; %OVERRIDING-CHILD); one replacing a
   group or attributeGroup child, which is not redefined here, is refused
   by name (OVERRIDE-NOT-READ). The redefined document itself is in no
   override's target set (XSD 1.1 Part 1 §4.2.5)."
  (let* ((location (schema-attr redefine-elt "schemaLocation"))
         (resolved (resolve-schema-location location base-path)))
    (when (and resolved
               (probe-file resolved)
               (not (member (namestring (truename resolved))
                            *visited-schemas* :test #'equal)))
      (let ((*override-children* '()))
        (walk-xsd-file resolved
                       :target-namespace-override (xsd-vocabulary-uri vocab))))
    (dolist (original (schema-children redefine-elt))
      (let ((child (%overriding-child original)))
        (cond
          ((xs-element-p child "simpleType")
           (%redefine-type child vocab (xsd-vocabulary-simple-types vocab)
                           #'process-simple-type))
          ((xs-element-p child "complexType")
           (%redefine-type child vocab (xsd-vocabulary-complex-types vocab)
                           #'process-complex-type))
          ((and (not (eq child original))
                (or (xs-element-p child "group") (xs-element-p child "attributeGroup")))
           (error 'override-not-read
                  :what (format nil "it replaces the ~a ~s of an xs:redefine of ~s, which this processor does not redefine"
                                (cl-xml-vocabularies/dom:local-name child) (schema-attr child "name") location)
                  :document (and base-path (namestring base-path))))
          ((or (xs-element-p child "group") (xs-element-p child "attributeGroup"))
           (warn "xs:redefine of ~a ~s in ~a is not yet supported; the original definition is kept"
                 (if (xs-element-p child "group") "group" "attributeGroup")
                 (schema-attr child "name") base-path)))))))

(defparameter +xml-namespace-uri+ "http://www.w3.org/XML/1998/namespace"
  "The namespace the prefix xml is bound to by definition (XML Namespaces
   1.0 section 3): its prefix is always xml, and it need not, and under
   any other prefix may not, be declared. Defined once for the package,
   here: this file loads before canonicalisation.lisp and s-xml-emit.lisp,
   which read it (internal record of 2026-11-25).")

(defun %reference-namespace (prefix vocab owner)
  "The namespace name XSD 1.1 Part 1 §3.17.6.2 gives a reference whose
   PREFIX (NIL unprefixed) is written on the schema element OWNER: the
   namespace OWNER's in-scope namespaces bind it to (a declaration on OWNER
   itself or any ancestor, not the xs:schema element's alone); unprefixed
   with no default namespace, none (\"\") when OWNER's schema document has a
   targetNamespace (`absent') and VOCAB's when it has none (the chameleon
   case); NIL for a prefix bound nowhere. %UNRESOLVED-REFERENCE's."
  (let* ((in-scope (cl-xml-vocabularies/dom:in-scope-namespace-bindings owner))
         (bound (if prefix
                    (assoc prefix in-scope :test #'equal)
                    (find-if (lambda (b) (or (null (car b)) (equal (car b) ""))) in-scope))))
    (cond (bound (cdr bound))
          ((equal prefix "xml") +xml-namespace-uri+)
          (prefix nil)
          ((%ic-schema-target-namespace owner) "")
          (t (xsd-vocabulary-uri vocab)))))

(defun parse-block-set (value)
  "A block= / blockDefault= / final= attribute VALUE as a list of
   :SUBSTITUTION :EXTENSION :RESTRICTION — `#all' all three, an absent
   or empty VALUE none (XSD 1.1 Part 1 §3.3.2.2)."
  (cond ((null value) nil)
        ((string= (string-trim " " value) "#all") (list :substitution :extension :restriction))
        (t (loop for token in (split-whitespace value)
                 when (string= token "substitution") collect :substitution
                 when (string= token "extension") collect :extension
                 when (string= token "restriction") collect :restriction))))

(defun xml-namespace-schema-pathname ()
  "The W3C schema document for the XML namespace (xml.xsd, the 2009
   edition, byte-identical to the copies the QT3 and XSLT30TS corpora
   carry), shipped in src/xsd/. Schemas import that namespace WITHOUT
   a schemaLocation as a matter of course — the XSLT 3.0 REC's own
   H.1 schema does, with the location left in a comment — so a
   processor is expected to know it. Until 2026-09-03 it did not:
   `<xs:attribute ref=\"xml:lang\"/>' resolved to no vocabulary, the
   attribute use was dropped without a word, and a strict assessment
   of any element carrying xml:lang failed as `attribute is not
   declared' (XSLT30TS si-lre-101/102/105/111/112/115)."
  (asdf:system-relative-pathname :cl-xml-vocabularies "src/xsd/xml.xsd"))

(defun builtin-schema-pathname (namespace)
  "The schema document the processor ships for NAMESPACE, or NIL: the
   XML namespace's (XML-NAMESPACE-SCHEMA-PATHNAME), and the fn
   namespace's — F&O 3.1 C.2's schema for fn:json-to-xml's result,
   extracted from the REC by tools/emit-builtin-schemas.lisp. A query
   imports these with no location as a matter of course (`import schema
   default element namespace \"http://www.w3.org/2005/xpath-functions\"',
   QT3 json-to-xml / xml-to-json); added 2026-10-02."
  (cond ((equal namespace +xml-namespace-uri+) (xml-namespace-schema-pathname))
        ((equal namespace "http://www.w3.org/2005/xpath-functions")
         (asdf:system-relative-pathname :cl-xml-vocabularies "src/xsd/schema-for-json.xsd"))))

(defun analyze-string-schema-pathname (&optional (version :|3.1|))
  "The schema document F&O 3.1 §5.6.6 publishes for fn:analyze-string's
   result — `The result of the function will always be such that
   validation against this schema would succeed' — extracted from the
   REC by tools/emit-builtin-schemas.lisp. In the F&O namespace, as the
   schema for fn:json-to-xml's result is; BUILTIN-SCHEMA-PATHNAME names
   that one for an import with no location, and this one is the
   engine's own (ENGINE-SCHEMA-VOCABULARY).

   Under VERSION :|4.0|, the draft's: F&O 4.0 D.1 Schema for the result of
   fn:analyze-string, whose match-type admits the fn:lookahead-group a 4.0
   result carries (spec:fn-40#func-analyze-string “fn:analyze-string”) and whose group-type
   requires nr. Until 2026-10-29 a 4.0 result was annotated and validated
   against the REC's, which refuses fn:lookahead-group (QT4
   analyzeString-036, -037)."
  (asdf:system-relative-pathname :cl-xml-vocabularies
                                 (if (eq version :|4.0|)
                                     "src/xsd/schema-for-analyze-string-40.xsd"
                                     "src/xsd/schema-for-analyze-string.xsd")))

(defun csv-schema-pathname ()
  "The schema document F&O 4.0 (the QT4 CG draft of 15 September 2026)
   publishes for fn:csv-to-xml's result, appendix D.3 Schema for the
   result of fn:csv-to-xml — `The result of the function will always be
   such that validation against this schema would succeed' (
   spec:fn-40#func-csv-to-xml “fn:csv-to-xml”) —
   extracted from the draft by tools/emit-builtin-schemas.lisp. In the
   F&O namespace, like the other two; the engine's own
   (ENGINE-SCHEMA-VOCABULARY), and NOT among SPECIFIED-SCHEMA-VOCABULARIES:
   the draft's appendix D still opens `Two functions in this
   specification, fn:analyze-string and fn:json-to-xml' and describes an
   umbrella document that `includes the other two', so whether an import
   of the namespace brings D.3 in is not yet said."
  (asdf:system-relative-pathname :cl-xml-vocabularies "src/xsd/schema-for-csv.xsd"))

(defun ensure-xml-namespace-vocabulary ()
  "The XML namespace's vocabulary, loading the shipped xml.xsd if the
   image does not already hold one. Returns it, or NIL if the document
   cannot be read.

   THE XML NAMESPACE IS BUILT IN, and a schema-aware processor is
   expected to know it without being told where it lives — which is
   why XML-NAMESPACE-SCHEMA-PATHNAME exists and why PROCESS-IMPORT
   already falls back to it for `<xs:import namespace=\"…\"/>` with no
   resolvable schemaLocation.

   THE STYLESHEET-LEVEL DOOR DID NOT, and the asymmetry was measurable
   as ORDER DEPENDENCE. `xsl:import-schema namespace=\"…\"` with no
   schema-location is implementation-defined discovery, and
   PROCESS-IMPORT-SCHEMA answered it with FIND-VOCABULARY alone — i.e.
   with whatever some earlier transformation happened to leave in the
   image registry. So XSLT30TS `attribute` read 14 failures run on its
   own and 10 after the `validation` set had run: attribute-1502/1503/
   1504 import this namespace and validate xml:lang / xml:space /
   xml:id strictly, and they passed only when something else had
   already loaded the schema (bisected to `validation` alone,
   2026-09-08).

   The four cases were not passing because the engine knew the XML
   namespace. They were passing because a NEIGHBOUR did. Making the
   answer built-in makes it the same in both orders, and makes it the
   RIGHT answer rather than the lucky one."
  (or (let ((path (xml-namespace-schema-pathname)))
        ;; THE SHIPPED EDITION WINS, and it must, because the registry's
        ;; entry for this namespace is not necessarily the W3C's.
        ;; Measured 2026-09-08: XSLT30TS carries FOUR documents with
        ;; targetNamespace="…XML/1998/namespace", and
        ;; tests/attr/validation/xml.xsd is the 2001 edition, which
        ;; declares `<xs:attribute name="lang" type="xs:language"/>` —
        ;; no union, no empty-string branch. Loaded as the `validation'
        ;; set's environment schema it merges into the image-wide
        ;; vocabulary and CLOBBERS the 2009 declaration, so
        ;; attribute-1501 then failed `value "" violates PATTERN` —
        ;; xs:language's pattern talking, because the union's second
        ;; member was gone. The declaration seen was
        ;; type-ref "xs:language" / anonymous-type-body NIL where the
        ;; shipped one gives "__anon-lang" / the inline simpleType.
        ;;
        ;; Re-walking the shipped document merges the W3C declarations
        ;; back over whatever else claimed the namespace. This is not a
        ;; general rule about imports — it is the one namespace whose
        ;; content a processor is entitled to know, and being told
        ;; otherwise by a neighbouring test's environment is not a
        ;; redefinition anyone intended.
        (when (probe-file path)
          (handler-case
              (progn
                (walk-xsd-file path)
                (let ((v (find-vocabulary +xml-namespace-uri+)))
                  ;; THE FULL PIPELINE, NOT JUST THE WALK. Measured
                  ;; 2026-09-08: with the walk alone the vocabulary is
                  ;; in the registry and `attribute` STILL read 14 —
                  ;; the validator answered `no top-level attribute
                  ;; declaration for lang` (XTTE1512) for a namespace
                  ;; it had just been handed. PROCESS-IMPORT-SCHEMA's
                  ;; inline branch already says why: "a vocabulary
                  ;; without canonical types and registry declarations
                  ;; is unconsumable by the validator". WALK-XSD-FILE
                  ;; is half the loader; FINALISE-VOCABULARY is the
                  ;; other half, and PROCESS-IMPORT never needed it
                  ;; because a schema-level xs:import only has to
                  ;; RESOLVE references, not validate instances.
                  (when v (finalise-vocabulary v))
                  v))
            (error () nil))))))

(defun process-import (import-elt vocab base-path)
  "<xs:import namespace=\"...\" schemaLocation=\"...\"/> — recurse
   with a different target namespace. The imported namespace is
   recorded in the importer's `imports` list whether or not the
   schema-location resolves. An import of the XML namespace with no
   resolvable location resolves to the shipped xml.xsd (see
   XML-NAMESPACE-SCHEMA-PATHNAME). RESOLVABLE means a file is there: an
   http: location becomes a pathname nothing can read, and until
   2026-10-11 that non-NIL pathname kept the fallback from firing —
   MusicXML 3.0's musicxml.xsd imports the namespace from
   http://www.musicxml.org/xsd/xml.xsd, and every xml:lang in a MusicXML
   score was an undeclared attribute (XT-Speedo musicxml-tests-101).

   The fallback is BUILTIN-SCHEMA-PATHNAME, every namespace the processor
   ships a schema for: the fn namespace too (F&O 3.1 C.2's schema). Until
   2026-10-08 it named the XML namespace alone, so the stylesheet-level
   door (`xsl:import-schema namespace=fn') knew fn:number and a schema's
   own `<xs:import namespace=fn/>' did not: XSLT 4.0 import-schema-204's
   `ref=\"fn:number\"' left the content model refusing fn:number,
   XTTE1510 (internal record of 2026-10-26 S2)."
  (let* ((ns (schema-attr import-elt "namespace"))
         (location (schema-attr import-elt "schemaLocation"))
         (named (resolve-schema-location location base-path))
         (resolved (or (and named (probe-file named) named)
                       (and ns (builtin-schema-pathname ns)))))
    (when ns
      (pushnew ns (xsd-vocabulary-imports vocab) :test #'equal))
    (when (and resolved
               (probe-file resolved)
               (not (member (namestring (truename resolved))
                            *visited-schemas* :test #'equal)))
      ;; an imported document is in no override's target set
      ;; (XSD 1.1 Part 1 §4.2.5)
      (let ((*override-children* '()))
        (walk-xsd-file resolved)))))

;;; ===================================================================
;;; Per-declaration processors
;;; ===================================================================

(defun parse-type-alternatives (elt vocab name)
  "The xs:alternative children of the xs:element ELT — XSD 1.1
   §3.3.2.2's {type table} as written: a list of entries in
   document order, TEST the test= XPath string or NIL for an
   alternative without one (the default), TYPE-REF the type= QName, or
   the name synthesised for an inline xs:complexType / xs:simpleType
   body (`<NAME>-alt<n>', through the same helpers every other inline
   body uses), or NIL when the alternative names no type at all.
   Recorded, not interpreted: the validator asks the hook to evaluate
   TEST (SELECTED-ALTERNATIVE-TYPE). Each entry is (TEST TYPE-REF .
   BINDINGS), BINDINGS what TYPE-REF, written on its xs:alternative, is
   resolved with (REFERENCE-BINDINGS; internal record of 2026-11-24, decision of 2026-11-24)."
  (loop for c in (schema-children elt)
        for i from 1
        when (xs-element-p c "alternative")
          collect (list* (schema-attr c "test")
                        (or (schema-attr c "type")
                            (let ((body (find-if (lambda (b)
                                                   (or (xs-element-p b "complexType")
                                                       (xs-element-p b "simpleType")))
                                                 (schema-children c))))
                              (cond
                                ((null body) nil)
                                ((xs-element-p body "complexType")
                                 (synthesise-anonymous-complex-vocab-type
                                  vocab body (format nil "~a-alt~d" name i)))
                                (t
                                 (synthesise-anonymous-simple-vocab-type
                                  vocab body (format nil "~a-alt~d" name i))))))
                         (reference-bindings c vocab))))

(defun process-top-level-element (elt vocab)
  "Top-level <xs:element name='X' [type='Y'] [...]>. Anonymous-type
   bodies (inline xs:simpleType / xs:complexType children) are
   captured in anonymous-type-body AND, when no `type=` is
   declared, synthesised into a vocab-type entry under a
   `__anon-<element-name>` synthetic name. The element's type-ref
   slot is set to the synthetic name so downstream resolution
   finds the inline-defined type.

   Both complex (bite 7.5) and simple (this bite) inline bodies
   synthesise. The recursive-particle case (build-element-decl)
   handles inline bodies inside content models."
  (let* ((name (schema-attr elt "name"))
         (declared-type-ref (schema-attr elt "type"))
         (default (schema-attr elt "default"))
         (fixed (schema-attr elt "fixed"))
         (nillable (equal (schema-attr elt "nillable") "true"))
         (anon-body (find-if
                     (lambda (c) (or (xs-element-p c "simpleType")
                                     (xs-element-p c "complexType")))
                     (schema-children elt))))
    (when name
      (let* ((sym (intern-vocab-symbol vocab name))
             ;; Synthesise an anonymous vocab-type when there's an
             ;; inline body and no declared type-ref. Both complex
             ;; and simple bodies are routed through their
             ;; respective synthesis helpers (canonicalisation.lisp).
             (anon-name
               (cond
                 ((or declared-type-ref (null anon-body)) nil)
                 ((xs-element-p anon-body "complexType")
                  (synthesise-anonymous-complex-vocab-type
                    vocab anon-body name))
                 ((xs-element-p anon-body "simpleType")
                  (synthesise-anonymous-simple-vocab-type
                    vocab anon-body name))))
             (effective-type-ref (or declared-type-ref anon-name)))
        (setf (gethash name (xsd-vocabulary-elements vocab))
              (make-xsd-vocab-element
               :name name :symbol sym :type-ref effective-type-ref
               :bindings (reference-bindings elt vocab)
               :anonymous-type-body anon-body
               :default default :fixed fixed :nillable nillable
               :abstract (equal (schema-attr elt "abstract") "true")
               :block (let ((own (schema-attr elt "block")))
                        (if own (parse-block-set own) (xsd-vocabulary-block-default vocab)))
               :substitution-group-ref (schema-attr elt "substitutionGroup")
               :type-alternatives (parse-type-alternatives elt vocab name)
               :identity-constraints (element-identity-constraints elt vocab)))))))

(defun element-identity-constraints (elt vocab)
  "The xs:unique / xs:key / xs:keyref children of the xs:element ELT,
   parsed (PARSE-IDENTITY-CONSTRAINT). One reading for a top-level
   declaration (here) and a local one (canonicalisation's
   BUILD-ELEMENT-DECL), which until 2026-10-14 captured none. One that
   cannot be read is left out, and said: UNREAD-IDENTITY-CONSTRAINT, a
   warning, or under DOM:*STRICT-READINGS* the refusal of the schema
   (SV0a, 2026-10-19). One read with a step in the xmlns namespace is kept
   and said: XMLNS-IDENTITY-CONSTRAINT-STEP, a warning that the step
   selects nothing, or under strictness the refusal (internal record of 2026-11-12, decision
   298). A keyref whose refer is not yet known to name a key or unique of
   its schema document set is kept PENDING on VOCAB, judged by
   FINALISE-VOCABULARY (JUDGE-PENDING-KEYREFS; internal record of 2026-11-13, decision of 2026-11-09)."
  (loop for c in (schema-children elt)
        for kind = (cond ((xs-element-p c "unique") :unique)
                         ((xs-element-p c "key") :key)
                         ((xs-element-p c "keyref") :keyref))
        for parsed = (and kind
                          (multiple-value-bind (constraint why) (parse-identity-constraint c kind vocab)
                            (when why
                              (cl-xml-vocabularies/dom:signal-skipped-rec-feature
                               (if constraint 'xmlns-identity-constraint-step 'unread-identity-constraint)
                               :kind kind :name (schema-attr c "name") :element (schema-attr elt "name") :why why))
                            (when (and constraint (eq (seventh constraint) :pending))
                              (push (list constraint (schema-attr elt "name") (schema-attr c "refer")
                                          (xsd-vocabulary-identity-constraint-set vocab)
                                          ;; whether its document imports no namespace
                                          ;; (clause 4.1.2), which JUDGE-PENDING-KEYREFS
                                          ;; reads as XSD-VOCABULARY-IMPORTS (internal record of 2026-11-14)
                                          (%ic-no-namespace-import-p (%ic-schema-element c)))
                                    (xsd-vocabulary-pending-keyrefs vocab)))
                            constraint))
        when parsed collect parsed))

(defun parse-identity-constraint (elt kind vocab)
  "Parse one xs:unique / xs:key / xs:keyref ELT into (KIND NAME SELECTORS
   FIELDS REFER NAMESPACE), a keyref's with a seventh, its refer's STATUS —
   :READ, or :PENDING until FINALISE-VOCABULARY judges whether it names a
   key or unique of its schema document set, :LEFT-OUT when it names none
   (JUDGE-PENDING-KEYREFS; internal record of 2026-11-13, decision of 2026-11-09) — with prefixes resolved NOW against ELT's and
   VOCAB's bindings: SELECTORS the selector's alternatives, each a step list
   (PARSE-IC-STEPS); FIELDS one entry per xs:field, each ITS list of
   alternatives; REFER a keyref's (URI . LOCAL), NIL for a unique or key;
   NAMESPACE the constraint's {target namespace}, VOCAB's (so its QName is
   (NAMESPACE . NAME), IC-QNAME, which a refer is matched against since
   internal record of 2026-11-12, decision of 2026-11-12). Returns (values CONSTRAINT NIL); (values
   CONSTRAINT WHY) when it is read but a selector or field step is in the
   xmlns namespace and selects nothing (%IC-XMLNS-WHY; kept, decision of 2026-11-12,
   where from internal record of 2026-11-12 it was left out); or (values NIL WHY) when the
   constraint cannot be read — a selector or field outside XSD 1.1 Part 1
   §3.11.6's restricted XPath (Selector Value OK, Fields Value OK), an
   unresolved prefix, no name, or a keyref's refer that does not resolve,
   or resolves into a namespace src-resolve clause 4.2 does not license its
   document to name (IC-REFER-NAMESPACE-LICENSED-P; internal record of 2026-11-14, decision
   360: in either walk order, where until then it was read when the schema
   of that namespace was walked first), or into no namespace where clause
   4.1 does not license it (internal record of 2026-11-14, decision of 2026-11-14) —
   which ELEMENT-IDENTITY-CONSTRAINTS reports
   (UNREAD-IDENTITY-CONSTRAINT) rather than dropping it in silence, as it
   did until 2026-10-19 (SV0a). From internal record of 2026-11-12 (decision of 2026-11-12) until
   internal record of 2026-11-13 a keyref whose refer named no key or unique was answered
   here, at walk time, (values NIL WHY) — before a key in a schema walked
   later was known (decision of 2026-11-09)."
  (let* ((name (schema-attr elt "name"))
         (selector-elt (find-if (lambda (c) (xs-element-p c "selector"))
                                (schema-children elt)))
         (field-elts (remove-if-not (lambda (c) (xs-element-p c "field"))
                                    (schema-children elt)))
         (selector-path (and selector-elt (schema-attr selector-elt "xpath")))
         (selectors (parse-ic-alternatives selector-path vocab selector-elt))
         (fields (loop for f in field-elts
                       collect (parse-ic-alternatives (schema-attr f "xpath") vocab f t)))
         (bad-field (position :invalid fields))
         (xmlns-why (%ic-xmlns-why selector-path selectors field-elts fields))
         (namespace (xsd-vocabulary-uri vocab)))
    (cond
      ((null name) (values nil "it has no name"))
      ((eq selectors :invalid)
       (values nil (format nil "its selector ~s is not in the restricted XPath of identity constraints"
                           selector-path)))
      ((null fields) (values nil "it has no field"))
      (bad-field
       (values nil (format nil "its field ~s is not in the restricted XPath of identity constraints"
                           (schema-attr (nth bad-field field-elts) "xpath"))))
      ((eq kind :keyref)
       ;; a keyref names the key or unique it refers to: its refer QName,
       ;; resolved now as the paths' prefixes are, to (URI . LOCAL); whether
       ;; it names a key or unique of its schema document set is its seventh
       ;; element, :READ when it already does, else :PENDING until
       ;; FINALISE-VOCABULARY judges it (internal record of 2026-11-13, decision of 2026-11-09)
       ;; — unless its namespace is one src-resolve clause 4.2 does not
       ;; license its document to name (IC-REFER-NAMESPACE-LICENSED-P), an
       ;; error in either walk order, said here (internal record of 2026-11-14, decision of 2026-11-09)
       (let ((refer (ic-refer-qname elt vocab)))
         (cond ((null refer)
                (values nil (format nil "its refer ~s does not resolve" (schema-attr elt "refer"))))
               ((not (ic-refer-namespace-licensed-p refer elt vocab))
                (values nil (if (equal (car refer) "")
                                (format nil "its refer ~s, {}~a, is in no namespace, and its schema document has a targetNamespace and no xs:import with no namespace (src-resolve clause 4.1)"
                                        (schema-attr elt "refer") (cdr refer))
                                (format nil "its refer ~s, {~a}~a, is in a namespace its schema document does not import (src-resolve clause 4.2)"
                                        (schema-attr elt "refer") (car refer) (cdr refer)))))
               (t
                (values (list kind name selectors fields refer namespace
                              (if (ic-refer-names-key-p refer (xsd-vocabulary-identity-constraint-set vocab) vocab)
                                  :read
                                  :pending))
                        xmlns-why)))))
      (t (values (list kind name selectors fields nil namespace) xmlns-why)))))

(defun ic-refer-qname (elt vocab)
  "The xs:keyref ELT's refer attribute as (URI . LOCAL), its prefix
   resolved in ELT's in-scope namespaces, then VOCAB's, then as Namespaces
   in XML binds xml and xmlns by definition (RAW-PREFIX-DEFAULT, as
   %IC-NAME-TEST reads a path's prefix); NIL when it does not resolve (the
   keyref is dropped, as an unparseable path drops its constraint). Until
   internal record of 2026-11-12 the two ASSOCs alone, so refer=\"xml:K\" in a schema whose
   targetNamespace is the XML namespace did not resolve and its keyref was
   dropped. An UNPREFIXED refer is in ELT's in-scope default namespace,
   then VOCAB's, as XSD 1.1 Part 1 §3.17.6.2 resolves a QName in a schema
   document; with none, in no namespace — which, in a document with no
   targetNamespace walked into a namespace (a chameleon include, the
   no-target-namespace convention), is VOCAB's, as RESOLVE-REF-TARGET-VOCAB
   reads an unprefixed reference. Until internal record of 2026-11-12 (decision of 2026-11-12) an
   unprefixed refer was in no namespace whatever the default.
   THAT LAST IS OUR READING, NOT A REC SENTENCE, for a document walked into
   a namespace with no xs:include (DEFINE-SCHEMA-VOCABULARY's synthesised
   URN, TARGET-NAMESPACE-OVERRIDE): David, 2026-11-13, decision of 2026-11-09;
   internal record of 2026-11-13. The nearest REC text is the chameleon transformation, which
   for a document D2 with no targetNamespace included by one with a
   targetNamespace (and so for a chameleon include it is the REC's rule)
   matches xs:keyref/@refer among the references it rewrites:
   spec:xsd-11-1#chameleon-xslt (cites) “Update all QName references in D2 that do not have a namespace name”.
   spec:xml-names#ns-decl (implements) “The prefix xml is by definition bound to the namespace name http://www.w3.org/XML/1998/namespace.”"
  (let ((refer (schema-attr elt "refer")))
    (when refer
      (multiple-value-bind (prefix local) (split-qname refer)
        (let ((uri (if prefix
                       (or (cdr (assoc prefix (cl-xml-vocabularies/dom:in-scope-namespace-bindings elt)
                                       :test #'equal))
                           (cdr (assoc prefix (effective-bindings vocab) :test #'equal))
                           (cl-xml-vocabularies/dom::raw-prefix-default prefix))
                       (let ((default (or (cdr (find-if (lambda (b) (or (null (car b)) (equal (car b) "")))
                                                        (cl-xml-vocabularies/dom:in-scope-namespace-bindings elt)))
                                          (cdr (assoc "" (effective-bindings vocab) :test #'equal)))))
                         (cond ((and default (plusp (length default))) default)
                               ((%ic-schema-target-namespace elt) "")
                               (t (xsd-vocabulary-uri vocab)))))))
          (and uri local (cons uri local)))))))

(defun ic-refer-namespace-licensed-p (refer elt vocab)
  "May the schema document holding the xs:keyref ELT name a component in
   the namespace of REFER, its refer's (URI . LOCAL) (IC-REFER-QNAME)? XSD
   1.1 Part 1 §3.17.6.2 QName resolution (Schema Document), clause 4. An
   ABSENT namespace name (clause 4.1) resolves only when the document's
   xs:schema has no targetNamespace (4.1.1) or holds an xs:import with no
   namespace attribute (4.1.2; %IC-NO-NAMESPACE-IMPORT-P); with no
   xs:schema element above ELT, nothing is known against it. Any other
   (clause 4.2) only when that name is the document's targetNamespace
   (4.2.1) — here VOCAB's, which is also a no-targetNamespace document's
   once walked into a namespace (decision of 2026-11-09) — the namespace of an
   xs:import of that document (4.2.2; with no xs:schema element above ELT,
   an import of VOCAB's), the XSD namespace (4.2.3) or the XSI namespace
   (4.2.4). A refer outside them is an error whichever schemas the set
   holds, so PARSE-IDENTITY-CONSTRAINT leaves its keyref out at walk time,
   in either walk order: clause 4.2 since internal record of 2026-11-14 (decision of 2026-11-09), clause
   4.1 since internal record of 2026-11-14 (decision of 2026-11-14) — until then a refer in no namespace
   under a targetNamespace was judged as any other refer, and read when a
   no-namespace schema holding its key was walked before it. Not asked
   here: the xmlns namespace, in which no schema declares components, so
   its refer names no key or unique in either order (JUDGE-PENDING-KEYREFS;
   internal record of 2026-11-12, decision of 2026-11-12, kept by decision of 2026-11-14).
   spec:xsd-11-1#sec-src-resolve (implements) “element information item of that schema document”
   spec:xsd-11-1#sec-src-resolve (implements) “element information item with no namespace”"
  (let ((uri (car refer))
        (schema (%ic-schema-element elt)))
    (if (equal uri "")
        (and (or (null schema)
                 (null (schema-attr schema "targetNamespace"))
                 (%ic-no-namespace-import-p schema))
             t)
        (and (or (equal uri (xsd-vocabulary-uri vocab))
                 (equal uri (%ic-schema-target-namespace elt))
                 (member uri '("http://www.w3.org/2001/XMLSchema"
                               "http://www.w3.org/2001/XMLSchema-instance"
                               "http://www.w3.org/2000/xmlns/")
                         :test #'equal)
                 (if schema
                     (some (lambda (c) (and (xs-element-p c "import") (equal (schema-attr c "namespace") uri)))
                           (schema-children schema))
                     (member uri (xsd-vocabulary-imports vocab) :test #'equal)))
             t))))

(defun ic-refer-names-key-p (refer set &optional vocab)
  "Does REFER, a keyref's (URI . LOCAL) (IC-REFER-QNAME), name an xs:key or
   xs:unique of SET, the schema document set its keyref was walked in
   (XSD-VOCABULARY-IDENTITY-CONSTRAINT-SET)? Under a scope (a hash table),
   one recorded on the scope's own vocabulary of URI
   (RECORD-IDENTITY-CONSTRAINT-NAMES) — never the image registry's, which
   FIND-VOCABULARY falls through to; for a walk with no scope (an
   IC-DOCUMENT-SET), one that walk recorded; with no set (a vocabulary no
   walk made), one of VOCAB's own namespace. XSD 1.1 Part 1 §3.11.2:
   {referenced key} is `the identity-constraint definition ·resolved· to
   by the ·actual value· of the refer [attribute]', and XSD 1.1 Part 1
   §3.11.6.1 Identity-constraint Definition Properties Correct: `If the
   {identity-constraint category} is keyref, then the {referenced key} has
   an {identity-constraint category} of key or unique'; a QName that
   resolves to none is a schema error (src-resolve). A refer in the xmlns
   namespace names none: no schema declares components in it. Until
   internal record of 2026-11-12 (decision of 2026-11-12) nothing asked, and a refer naming no key read
   every value as `no value of the key'; until internal record of 2026-11-13 (decision of 2026-11-09) it
   asked FIND-VOCABULARY, so the names an unrelated walk left in the image
   registry answered it."
  (cond ((ic-document-set-p set)
         (and (member refer (ic-document-set-names set) :test #'equal) t))
        (set
         (let ((v (gethash (car refer) set)))
           (and v (member (cdr refer) (xsd-vocabulary-identity-constraint-names v) :test #'equal) t)))
        (t (and vocab (equal (car refer) (xsd-vocabulary-uri vocab))
                (member (cdr refer) (xsd-vocabulary-identity-constraint-names vocab) :test #'equal)
                t))))

(defun %ic-set-vocabularies (set vocab)
  "The vocabularies of the schema document set SET (a scope's, or an
   IC-DOCUMENT-SET's), VOCAB among them."
  (adjoin vocab (cond ((ic-document-set-p set) (ic-document-set-vocabularies set))
                      (set (loop for v being the hash-values of set collect v)))))

(defun judge-pending-keyrefs (vocab)
  "The src-resolve check of a keyref's refer, made when VOCAB is finalised
   (FINALISE-VOCABULARY) over every keyref still pending in VOCAB's schema
   document set — not only VOCAB's, so a keyref finalised before the
   schema holding its key was walked is judged again when that schema is
   finalised (internal record of 2026-11-13, decision of 2026-11-09: A then B answers as B then A). A
   pending keyref whose refer names a key or unique of the set
   (IC-REFER-NAMES-KEY-P) is :READ. One whose refer is in the xmlns
   namespace, or in a namespace the set has a vocabulary of, or in one its
   own document does not import, names none: it is :LEFT-OUT and said,
   UNREAD-IDENTITY-CONSTRAINT through DOM:SIGNAL-SKIPPED-REC-FEATURE — a
   warning, or under DOM:*STRICT-READINGS* the refusal of the schema
   (CXSR0002), the words internal record of 2026-11-12 (decision of 2026-11-12) gave at walk time. One
   whose refer is in a namespace the document imports and no schema of the
   set has yet stays pending — no namespace too when the document holds an
   xs:import with no namespace (src-resolve clause 4.1.2, the entry's fifth
   element; internal record of 2026-11-14, decision of 2026-11-14: until then it was left out at the
   finalisation before the no-namespace schema came, judged in walk
   order) — judged at the finalisation that brings it;
   the checkers skip it meanwhile (IC-CHECKED-CONSTRAINTS), and the doors
   judge it for good when they hand the vocabularies over to validation
   (JUDGE-HANDED-OVER-KEYREFS; internal record of 2026-11-14, decision of 2026-11-09). A refer in a
   foreign namespace its document does not import never reaches here, nor
   (since internal record of 2026-11-14, decision of 2026-11-14) one in no namespace that clause 4.1
   does not license — but one in the xmlns namespace still does
   (IC-REFER-NAMESPACE-LICENSED-P; decisions of 2026-11-09, 2026-11-14). An entry made
   in another set (a registry vocabulary walked again by an unrelated walk)
   is that set's to judge."
  (let ((set (xsd-vocabulary-identity-constraint-set vocab)))
    (dolist (v (%ic-set-vocabularies set vocab))
      (let ((entries (reverse (xsd-vocabulary-pending-keyrefs v))))
        (setf (xsd-vocabulary-pending-keyrefs v) '())
        (dolist (entry entries)
          (destructuring-bind (constraint element refer-text entry-set &optional no-namespace-imported) entry
            (let ((refer (fifth constraint)))
              (cond ((not (eq entry-set set))
                     (push entry (xsd-vocabulary-pending-keyrefs v)))
                    ((ic-refer-names-key-p refer set v)
                     (setf (seventh constraint) :read))
                    ((and (not (equal (car refer) "http://www.w3.org/2000/xmlns/"))
                          (notany (lambda (w) (equal (xsd-vocabulary-uri w) (car refer)))
                                  (%ic-set-vocabularies set v))
                          (or (member (car refer) (xsd-vocabulary-imports v) :test #'equal)
                              (and no-namespace-imported (equal (car refer) ""))))
                     (push entry (xsd-vocabulary-pending-keyrefs v)))
                    (t
                     (setf (seventh constraint) :left-out)
                     (cl-xml-vocabularies/dom:signal-skipped-rec-feature
                      'unread-identity-constraint
                      :kind :keyref :name (second constraint) :element element
                      :why (format nil "its refer ~s, {~a}~a, names no key or unique (src-resolve)"
                                   refer-text (car refer) (cdr refer))))))))))))

(defun judge-handed-over-keyrefs (vocabularies)
  "VOCABULARIES, handed over to validation, with every keyref still pending
   on them or on a vocabulary they import (VOCABULARY-IMPORT-CLOSURE)
   judged for good, against its own schema document set — at the CONSUMER
   (internal record of 2026-11-14, decision of 2026-11-09, option b of internal record of 2026-11-13's Q1). A keyref pending
   there has its refer in a namespace its document imports that no schema
   of its set had when the set was finalised (JUDGE-PENDING-KEYREFS), and
   no later finalisation may come: no point at which a set is complete is
   known, so the doors judge it when they hand the vocabularies over —
   every validation's entry (VALIDATE-INSTANCE, VALIDATE-INSTANCE-REFERENCE,
   %XSD-PARTIAL-VALIDATE, MAKE-XSD-VALIDATING-TAP, MAKE-IC-VALIDATOR),
   fn:xsd-validator when it assembles its schema, the stylesheet compiler
   once every xsl:import-schema is in. Naming a key or unique of its set
   (IC-REFER-NAMES-KEY-P), it is :READ; otherwise :LEFT-OUT and said as
   JUDGE-PENDING-KEYREFS says it — UNREAD-IDENTITY-CONSTRAINT through
   DOM:SIGNAL-SKIPPED-REC-FEATURE, a warning, or under
   DOM:*STRICT-READINGS* the refusal (CXSR0002). Oldest first, each taken
   off its list before it is judged, so a refusal leaves the rest pending.
   A keyref judged here stays judged: a schema of its namespace walked
   into the set after the handover does not reopen it. From internal record of 2026-11-13
   until internal record of 2026-11-14 such a keyref was left out with no word and never
   refused."
  (dolist (v (vocabulary-import-closure vocabularies))
    (loop while (xsd-vocabulary-pending-keyrefs v)
          do (let ((entry (car (last (xsd-vocabulary-pending-keyrefs v)))))
               (setf (xsd-vocabulary-pending-keyrefs v) (butlast (xsd-vocabulary-pending-keyrefs v)))
               (destructuring-bind (constraint element refer-text set &rest more) entry
                 (declare (ignore more))
                 (let ((refer (fifth constraint)))
                   (cond ((ic-refer-names-key-p refer set v)
                          (setf (seventh constraint) :read))
                         (t
                          (setf (seventh constraint) :left-out)
                          (cl-xml-vocabularies/dom:signal-skipped-rec-feature
                           'unread-identity-constraint
                           :kind :keyref :name (second constraint) :element element
                           :why (format nil "its refer ~s, {~a}~a, names no key or unique (src-resolve)"
                                        refer-text (car refer) (cdr refer))))))))))
  vocabularies)

(defun %ic-schema-target-namespace (element)
  "The targetNamespace attribute of ELEMENT's xs:schema ancestor, or NIL
   when the schema document has none."
  (loop for n = (cl-xml-vocabularies/dom:parent-node element)
          then (cl-xml-vocabularies/dom:parent-node n)
        while n
        when (and (eq (cl-xml-vocabularies/dom:node-type n) :element)
                  (equal (cl-xml-vocabularies/dom:local-name n) "schema")
                  (equal (cl-xml-vocabularies/dom:namespace-uri n) "http://www.w3.org/2001/XMLSchema"))
          return (schema-attr n "targetNamespace")))

(defun %ic-schema-element (element)
  "The xs:schema element above ELEMENT — the schema document holding it —
   or NIL when there is none (IC-REFER-NAMESPACE-LICENSED-P reads its
   xs:import children)."
  (loop for n = (cl-xml-vocabularies/dom:parent-node element)
          then (cl-xml-vocabularies/dom:parent-node n)
        while n
        when (and (eq (cl-xml-vocabularies/dom:node-type n) :element)
                  (equal (cl-xml-vocabularies/dom:local-name n) "schema")
                  (equal (cl-xml-vocabularies/dom:namespace-uri n) "http://www.w3.org/2001/XMLSchema"))
          return n))

(defun %ic-no-namespace-import-p (schema)
  "Does the xs:schema element SCHEMA (or NIL) hold an xs:import with no
   namespace attribute — src-resolve clause 4.1.2, which licenses its
   document to name components in no namespace
   (IC-REFER-NAMESPACE-LICENSED-P; internal record of 2026-11-14, decision of 2026-11-14)?"
  (and schema
       (some (lambda (c) (and (xs-element-p c "import") (null (schema-attr c "namespace"))))
             (schema-children schema))
       t))

(defun %ic-xmlns-why (selector-path selectors field-elts fields)
  "What to say of a constraint whose selector or field has a step in the
   xmlns namespace — SELECTORS and FIELDS as PARSE-IC-ALTERNATIVES returns
   them, SELECTOR-PATH and FIELD-ELTS their text — or NIL. No node is in
   that namespace: the prefix xmlns only declares, and a declaration is a
   namespace node, not an attribute, so such a step selects nothing.
   PARSE-IDENTITY-CONSTRAINT keeps the constraint, checked as written, and
   answers this beside it (XMLNS-IDENTITY-CONSTRAINT-STEP; under
   DOM:*STRICT-READINGS* the schema is refused): decision of 2026-11-12, internal record of 2026-11-12.
   From internal record of 2026-11-12 (decision of 2026-11-12) until then the constraint was left out
   (UNREAD-IDENTITY-CONSTRAINT); before internal record of 2026-11-12, since internal record of 2026-11-11 xmlns
   resolved by definition, such a step was read with no word.
   spec:xml-names#ns-decl (implements) “The prefix xmlns is used only to declare namespace bindings and is by definition bound to the namespace name http://www.w3.org/2000/xmlns/.”"
  (flet ((names-xmlns-p (alternatives)
           (and (listp alternatives)
                (some (lambda (steps)
                        (and (listp steps)
                             (some (lambda (step) (equal (second step) "http://www.w3.org/2000/xmlns/"))
                                   steps)))
                      alternatives))))
    (if (names-xmlns-p selectors)
        (format nil "its selector ~s names the xmlns namespace, in which no node is, and selects nothing"
                selector-path)
        (loop for f in field-elts
              for alternatives in fields
              when (names-xmlns-p alternatives)
                return (format nil "its field ~s names the xmlns namespace, in which no node is, and selects nothing"
                               (schema-attr f "xpath"))))))

(defun parse-ic-alternatives (path vocab &optional element field)
  "PATH split on `|' — XSD 1.1 Part 1 §3.11.6.2 [1] Selector ::= Path ( '|'
   Path )*, a field's the same with its own Path [7] — as the list of its
   alternatives' step lists (PARSE-IC-STEPS), or :INVALID when PATH is
   absent or any alternative is outside the grammar."
  (if (and path (plusp (length (string-trim " " path))))
      (let ((alternatives (loop for alt in (split-sequence-on path #\|)
                                collect (parse-ic-steps alt vocab element field))))
        (if (member :invalid alternatives) :invalid alternatives))
      :invalid))

(defun split-sequence-on (string char)
  (loop with start = 0
        for pos = (position char string :start start)
        collect (subseq string start (or pos (length string)))
        while pos
        do (setf start (1+ pos))))

(defun %ic-default-namespace (element)
  "The {default namespace} of the XPath expression on ELEMENT (an
   xs:selector or xs:field), \"\" when it is absent — XSD 1.1 Part 1, the XML
   Mapping Summary for XPath Expression Property Record: `Let D be the
   actual value of the xpathDefaultNamespace [attribute], if present on the
   host element, otherwise that of the xpathDefaultNamespace [attribute] of
   the <schema> ancestor'; ##defaultNamespace is the host element's
   in-scope default namespace, ##targetNamespace the <schema>'s
   targetNamespace, ##local absent, and any other D itself. The attribute's
   default on <schema> is ##local. It names the namespace of an UNPREFIXED
   element name test only (XPath's default element namespace): an attribute
   step's unprefixed name is in no namespace."
  (let* ((schema (and element
                      (loop for n = (cl-xml-vocabularies/dom:parent-node element)
                              then (cl-xml-vocabularies/dom:parent-node n)
                            while n
                            when (and (eq (cl-xml-vocabularies/dom:node-type n) :element)
                                      (equal (cl-xml-vocabularies/dom:local-name n) "schema")
                                      (equal (cl-xml-vocabularies/dom:namespace-uri n)
                                             "http://www.w3.org/2001/XMLSchema"))
                              return n)))
         (d (string-trim " " (or (and element (schema-attr element "xpathDefaultNamespace"))
                                 (and schema (schema-attr schema "xpathDefaultNamespace"))
                                 "##local"))))
    (cond ((equal d "##local") "")
          ((equal d "##targetNamespace") (or (and schema (schema-attr schema "targetNamespace")) ""))
          ((equal d "##defaultNamespace")
           (or (cdr (find-if (lambda (b) (or (null (car b)) (equal (car b) "")))
                             (cl-xml-vocabularies/dom:in-scope-namespace-bindings element)))
               ""))
          (t d))))

(defun %ic-ncname-p (s)
  "Is S an NCName, by the character classes an identity constraint's
   names use in practice (letters, digits, `-', `_', `.')?"
  (and (plusp (length s))
       (every (lambda (ch) (or (alphanumericp ch) (member ch '(#\- #\_ #\.)))) s)
       (not (digit-char-p (char s 0)))
       (not (member (char s 0) '(#\- #\.)))))

(defun %ic-name-test (name element vocab &optional (default ""))
  "NAME, a NameTest (XSD 1.1 Part 1 §3.11.6 [4] NameTest ::= QName | '*' |
   NCName ':*'), as (values URI LOCAL), either :ANY for a wildcard part, or
   NIL when it is no NameTest or its prefix does not resolve — in ELEMENT's
   in-scope namespaces first, then VOCAB's, then as Namespaces in XML binds
   xml and xmlns by definition, which no schema document need declare
   (RAW-PREFIX-DEFAULT, as the navigators' raw NAMESPACE-URI-FOR-PREFIX
   reads them). Until internal record of 2026-11-11 the two ASSOCs alone, so `@xml:lang' in an
   xs:field did not resolve and its constraint was dropped. An unprefixed
   name is in DEFAULT's namespace (%IC-DEFAULT-NAMESPACE, for an element
   step; no namespace for an attribute step).
   spec:xml-names#ns-decl (implements) “The prefix xml is by definition bound to the namespace name http://www.w3.org/XML/1998/namespace.”"
  (let* ((colon (position #\: name))
         (prefix (and colon (subseq name 0 colon)))
         (local (if colon (subseq name (1+ colon)) name))
         (uri (cond ((equal name "*") :any)
                    ((null prefix) default)
                    ((%ic-ncname-p prefix)
                     (or (and element
                              (cdr (assoc prefix (cl-xml-vocabularies/dom:in-scope-namespace-bindings element)
                                          :test #'equal)))
                         (cdr (assoc prefix (effective-bindings vocab) :test #'equal))
                         (cl-xml-vocabularies/dom::raw-prefix-default prefix)))))
         (local-test (cond ((equal local "*") :any)
                           ((%ic-ncname-p local) local))))
    (when (and uri local-test (or (equal name "*") (not (eq uri :any))))
      (values uri local-test))))

(defun %ic-step (token attribute-allowed element vocab &optional (default ""))
  "One step TOKEN of an identity-constraint path as (:CHILD URI LOCAL) or
   (:ATTR URI LOCAL), :SELF for `.', or :INVALID. ATTRIBUTE-ALLOWED is true
   only for a field's last step (XSD 1.1 Part 1 §3.11.6 [7]); `child::' and
   `attribute::' are the axes clause 2.2 admits spelled out."
  (let ((attr-p nil) (name token))
    (cond ((equal token ".") (setf name nil))
          ((and (> (length token) 7) (string= "child::" token :end2 7)) (setf name (subseq token 7)))
          ((and (> (length token) 11) (string= "attribute::" token :end2 11))
           (setf attr-p t name (subseq token 11)))
          ((and (plusp (length token)) (char= (char token 0) #\@))
           (setf attr-p t name (subseq token 1))))
    (cond ((null name) :self)
          ((and attr-p (not attribute-allowed)) :invalid)
          (t (multiple-value-bind (uri local) (%ic-name-test name element vocab (if attr-p "" default))
               (if uri (list (if attr-p :attr :child) uri local) :invalid))))))

(defun parse-ic-steps (path vocab &optional element field)
  "One selector or field path -> its step list (NIL for `.', the context
   node itself), or :INVALID when PATH is not in the restricted XPath of
   XSD 1.1 Part 1 §3.11.6. The grammar (XSD 1.1 Part 1 §3.11.6.2, Selector
   Value OK, and XSD 1.1 Part 1 §3.11.6.3, Fields Value OK):

     [2] Path ::= ('.' '//')? Step ( '/' Step )*
     [3] Step ::= '.' | NameTest
     [4] NameTest ::= QName | '*' | NCName ':*'
     [7] Path ::= ('.' '//')? ( Step '/' )* ( Step | '@' NameTest )

   [7] is a FIELD's path: `allowing the final step to match an attribute
   node'. Clause 2.2 also admits `an XPath expression involving the child
   axis whose abbreviated form is as given above' (and for a field the
   attribute axis): `child::' and `attribute::' spelled out. `whitespace
   may be freely added within patterns before or after any token', and no
   token holds white space, so it is removed first.

   Steps: (:DESCENDANT) first for a leading `.//' (descendant-or-self),
   then (:CHILD URI LOCAL) and, last in a field, (:ATTR URI LOCAL); URI or
   LOCAL is :ANY for a wildcard. `.' is no step. A prefix resolves in
   ELEMENT's in-scope namespaces first — the xs:selector or xs:field it is
   written on — then in VOCAB's, xml and xmlns by definition (%IC-NAME-TEST,
   internal record of 2026-11-11); an unresolved one is :INVALID, as is anything
   the grammar does not produce (a predicate, another axis, `//' after the
   start). An unprefixed ELEMENT name is in the expression's {default
   namespace}, from xpathDefaultNamespace (%IC-DEFAULT-NAMESPACE; KF1,
   2026-10-20 — until then always no namespace); an unprefixed attribute
   name is in no namespace. Until 2026-10-19 only the child-and-attribute subset was read,
   and `.//', `*' and `p:*' dropped their constraint (SV0a)."
  (let* ((path (remove-if (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return))) path))
         (descendant (and (>= (length path) 3) (string= ".//" path :end2 3)))
         (default (%ic-default-namespace element))
         (steps (loop for (token . more) on (split-sequence-on (if descendant (subseq path 3) path) #\/)
                      for step = (%ic-step token (and field (null more)) element vocab default)
                      when (eq step :invalid) do (return-from parse-ic-steps :invalid)
                      unless (eq step :self) collect step)))
    (if descendant (cons (list :descendant) steps) steps)))

(defun process-top-level-attribute (elt vocab)
  "Top-level <xs:attribute name='X' [type='Y'] ...>. Anonymous
   inline xs:simpleType bodies are synthesised into vocab.simple-
   types under a `__anon-<attribute-name>` synthetic name (parallel
   to the element-side handling). The attribute's type-ref slot
   is set to the synthetic name so downstream resolution finds
   the inline-defined type."
  (let* ((name (schema-attr elt "name"))
         (declared-type-ref (schema-attr elt "type"))
         (use (let ((u (schema-attr elt "use")))
                (cond ((equal u "required")   :required)
                      ((equal u "prohibited") :prohibited)
                      (t                      :optional))))
         (default (schema-attr elt "default"))
         (fixed (schema-attr elt "fixed"))
         (anon-body (find-if (lambda (c) (xs-element-p c "simpleType"))
                             (schema-children elt))))
    (when name
      (let* ((sym (intern-vocab-symbol vocab name))
             (anon-name
               (when (and (null declared-type-ref) anon-body)
                 (synthesise-anonymous-simple-vocab-type
                   vocab anon-body name)))
             (effective-type-ref (or declared-type-ref anon-name)))
        (setf (gethash name (xsd-vocabulary-attributes vocab))
              (make-xsd-vocab-attribute
               :name name :symbol sym :type-ref effective-type-ref
               :bindings (reference-bindings elt vocab)
               :anonymous-type-body anon-body
               :use use :default default :fixed fixed))))))

(defun extract-annotation-text (elt)
  "Walk ELT's children for xs:annotation / xs:documentation and
   concatenate their text content. Returns a single string with all
   documentation text joined by spaces, or NIL when no annotation
   is declared. Used by symbol-walker to capture schema-author
   intent for receiver-side error messages."
  (let ((parts '()))
    (dolist (annotation (schema-children elt))
      (when (xs-element-p annotation "annotation")
        (dolist (doc (schema-children annotation))
          (when (xs-element-p doc "documentation")
            ;; Concatenate the text children of the documentation
            ;; element. Tree-shape-agnostic via the navigator
            ;; protocol: nav:string-value of the doc element gives
            ;; the concatenated text content directly.
            (let ((text (cl-xml-vocabularies/dom:string-value doc)))
              (when (and text (plusp (length text)))
                (push (string-trim '(#\Space #\Tab #\Newline) text)
                      parts)))))))
    (and parts (format nil "~{~A~^ ~}" (nreverse parts)))))

(defun same-schema-place-p (a b)
  "True when schema nodes A and B are the same declaration: the same node
   by EQ, or — the same schema file walked AGAIN, which parses afresh — a
   node at the same document path in a tree with the same base URI. Only a
   tree that KNOWS its file (a non-NIL base URI; WALK-XSD-FILE parses with
   one) can be the same place as another parse of it: an in-memory schema
   form has none, and two of those merged into one namespace's vocabulary
   put unrelated bodies at equal paths. The one identity a re-walk keeps,
   asked by %EXISTING-ANONYMOUS-TYPE-NAME for anonymous types and by
   REGISTER-TOP-LEVEL-TYPE for named ones."
  (or (eq a b)
      (let ((ua (cl-xml-vocabularies/dom:base-uri (cl-xml-vocabularies/dom:root a))))
        (and ua
             (equal ua (cl-xml-vocabularies/dom:base-uri (cl-xml-vocabularies/dom:root b)))
             (equal (cl-xml-vocabularies/dom:node-document-path a)
                    (cl-xml-vocabularies/dom:node-document-path b))))))

(defun claim-type-name (vocab name table)
  "A top-level type NAME is being declared into TABLE (VOCAB's
   simple-types or complex-types): retire any declaration of the same
   name in the OTHER table. XSD 1.0 Part 1 §3.15.3 (Schema Properties
   Correct, clause 2): simple and complex type definitions share ONE
   symbol space, so a namespace holds at most one type of a given
   name. The walker keeps that space — a second walk into the same
   namespace's vocabulary (every walk MERGES; see WALK-XSD-FILE) that
   declares NAME with the other variety supersedes the first, exactly
   as a second declaration of the same variety already did by
   overwriting the table entry.

   Measured 2026-09-06 (schema-type-identity arc): two stylesheets in
   one process, each importing a no-namespace inline schema, the first
   with simpleType R and the second with complexType R — the second's
   `<r b=\"1\"/>' failed strict validation with `value \"\" violates
   LEXICAL-FORM of R', because RESOLVE-BASE-TO-CANONICAL-TYPE reads
   simple-types before complex-types and the first walk's R was still
   there. The per-vocab registry and the symbol's `xsd-type' property
   had both already been overwritten by name; only the tables kept the
   ghost. Returns NAME."
  (let ((other (if (eq table (xsd-vocabulary-simple-types vocab))
                   (xsd-vocabulary-complex-types vocab)
                   (xsd-vocabulary-simple-types vocab))))
    (remhash name other)
    name))

(defun register-top-level-type (vocab name table record)
  "Install RECORD, a fresh XSD-VOCAB-TYPE for the top-level type NAME, in
   TABLE (VOCAB's simple- or complex-types), keeping ONE type object per
   expanded name across walks. Every walk parses afresh and MERGES into the
   namespace's vocabulary (WALK-XSD-FILE), so a second walk of the same
   schema file used to install a new record whose canonical type was built
   anew — a second object for the same name. Values validated or cast under
   the first walk carry the first object as their type stamp, and
   SCHEMA-TYPE-INSTANCE-OF-P compares stamps by EQ (canonicalisation's
   `one type object per expanded name'): QT3 cbcl-module-001 passed in a
   fresh image and counted 4 of 5 `instance of cd:shortString' once an
   earlier case had imported complexData.xsd (2026-10-08).

   So when the record being replaced is the SAME declaration
   (SAME-SCHEMA-PLACE-P: same file, same document path) and its canonical
   type is built, the new record inherits that object. The walk itself
   still happens — a per-file cache that skipped re-walks lost rebuilt
   content models (2026-09-06) — only the canonical type's identity is
   kept. A different declaration of NAME (another file, another place)
   supersedes as before."
  (claim-type-name vocab name table)
  (let ((old (gethash name table)))
    (when (and old
               (xsd-vocab-type-p old)
               (typep (xsd-vocab-type-canonical-type old) 'xsd-type)
               (xsd-vocab-type-body-element old)
               (xsd-vocab-type-body-element record)
               (same-schema-place-p (xsd-vocab-type-body-element old)
                                    (xsd-vocab-type-body-element record)))
      (setf (xsd-vocab-type-canonical-type record) (xsd-vocab-type-canonical-type old))))
  (setf (gethash name table) record))

(defun process-simple-type (elt vocab)
  "Top-level <xs:simpleType name='X'>...</xs:simpleType>."
  (let* ((name (schema-attr elt "name"))
         (variety-elt (find-if (lambda (c)
                                 (or (xs-element-p c "restriction")
                                     (xs-element-p c "list")
                                     (xs-element-p c "union")))
                               (schema-children elt)))
         (variety (cond ((null variety-elt) nil)
                        ((xs-element-p variety-elt "restriction")
                         :simple-atomic)
                        ((xs-element-p variety-elt "list") :simple-list)
                        ((xs-element-p variety-elt "union") :simple-union)))
         (base-ref (and (eq variety :simple-atomic) variety-elt
                        (schema-attr variety-elt "base")))
         ;; XSD 1.1 Part 2 §4.1.2: `<restriction>' names its base either
         ;; by `base=' or by an inline `<simpleType>' child — the two are
         ;; the one-of the XML representation offers. The inline form
         ;; (a restriction of an anonymous list, say: `list10int' in
         ;; XSLT30TS import-schema-034) was recorded with NO base, so the
         ;; type never canonicalised and a type= naming it raised
         ;; XTSE1520 for a type the schema plainly declares (2026-09-03).
         ;; The inline base is synthesised like every other anonymous
         ;; simple type, and its `__anon-' name becomes the base-ref.
         (inline-base (and (eq variety :simple-atomic) variety-elt
                           (null base-ref)
                           (find-if (lambda (c) (xs-element-p c "simpleType"))
                                    (schema-children variety-elt))))
         (annotation (extract-annotation-text elt)))
    (when name
      (let ((sym (intern-vocab-symbol vocab name))
            (base-ref (or base-ref
                          (and inline-base
                               (synthesise-anonymous-simple-vocab-type
                                vocab inline-base (format nil "~a-base" name))))))
        (register-top-level-type vocab name (xsd-vocabulary-simple-types vocab)
                                 (make-xsd-vocab-type :name name :symbol sym
                                                      ;; its base, itemType or memberTypes is
                                                      ;; written on the variety element
                                                      :bindings (reference-bindings (or variety-elt elt) vocab)
                                                      :base-ref base-ref :variety variety
                                                      :body-element elt
                                                      :annotation annotation))))))

(defun process-complex-type (elt vocab)
  "Top-level <xs:complexType name='X'>...</xs:complexType>."
  (let* ((name (schema-attr elt "name")))
    (when name
      (let ((sym (intern-vocab-symbol vocab name)))
        (register-top-level-type vocab name (xsd-vocabulary-complex-types vocab)
                                 (make-xsd-vocab-type :name name :symbol sym
                                                      :bindings (reference-bindings elt vocab)
                                                      :variety :complex
                                                      :body-element elt))))))

(defun process-group (elt vocab)
  "Top-level <xs:group name='X'>...</xs:group>."
  (let ((name (schema-attr elt "name")))
    (when name
      (let ((sym (intern-vocab-symbol vocab name)))
        (setf (gethash name (xsd-vocabulary-groups vocab))
              (make-xsd-vocab-group :name name :symbol sym
                                    :bindings (reference-bindings elt vocab)
                                    :kind :group :body-element elt))))))

(defun process-attribute-group (elt vocab)
  "Top-level <xs:attributeGroup name='X'>...</xs:attributeGroup>."
  (let ((name (schema-attr elt "name")))
    (when name
      (let ((sym (intern-vocab-symbol vocab name)))
        (setf (gethash name (xsd-vocabulary-attribute-groups vocab))
              (make-xsd-vocab-group :name name :symbol sym
                                    :bindings (reference-bindings elt vocab)
                                    :kind :attribute-group
                                    :body-element elt))))))

;;; ===================================================================
;;; Convenience queries — the interrogation surface in action
;;; ===================================================================

(defun vocab-element-names (vocab)
  "Return all top-level element local-names declared in VOCAB."
  (loop for k being the hash-keys of (xsd-vocabulary-elements vocab)
        collect k))

(defun vocab-attribute-names (vocab)
  "Return all top-level attribute local-names declared in VOCAB."
  (loop for k being the hash-keys of (xsd-vocabulary-attributes vocab)
        collect k))

(defun vocab-element-symbol (vocab name)
  "Return the interned symbol for the named element, or NIL."
  (let ((decl (gethash name (xsd-vocabulary-elements vocab))))
    (and decl (xsd-vocab-element-symbol decl))))

(defun vocab-element-type-ref (vocab name)
  "Return the type-ref string for the named element, or NIL."
  (let ((decl (gethash name (xsd-vocabulary-elements vocab))))
    (and decl (xsd-vocab-element-type-ref decl))))

(defun vocab-imports-of (vocab)
  "Return the URIs this vocab imports (its dependency declarations)."
  (xsd-vocabulary-imports vocab))
