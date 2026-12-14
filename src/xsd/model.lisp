;;;; model.lisp — CLOS class hierarchy for XSD types + QName helper.
;;;;
;;;; Intentionally narrow scope for this first cut: simple types only
;;;; (atomic / list / union). Complex types land in a follow-up; the
;;;; xsd-type root class is already abstract enough to be the shared
;;;; parent when they do.
;;;;
;;;; Facets are held as an alist on xsd-atomic-type rather than their
;;;; own class. Simple to construct, simple to inspect; if facet
;;;; validation logic grows to need dispatch (e.g. method per facet
;;;; kind), promote to a class then. YAGNI for now.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Expanded QName
;;; ===================================================================
;;;
;;; An expanded QName is (namespace-uri, local-name). We store it as
;;; a cons cell of two strings — simple, EQUAL-comparable, prints
;;; readably. Later (per design_typed_uris_and_atoms.md) URIs may
;;; become interned symbols; at that point the QName-equality
;;; predicate is what shields call sites from the representation
;;; change.

(defun make-qname (namespace local)
  "Build an expanded QName from a namespace URI string and a local
   name string. Either part may be NIL for the no-namespace case;
   LOCAL must be a non-empty string."
  (check-type local string)
  (assert (plusp (length local)) ()
          "QName local name must be non-empty")
  (cons namespace local))

(deftype qname () '(cons (or string null) string))

(defun qname-namespace (qn) (car qn))
(defun qname-local (qn) (cdr qn))

(defun qname= (a b)
  "EQUAL-style comparison for expanded QNames."
  (and (equal (qname-namespace a) (qname-namespace b))
       (string= (qname-local a) (qname-local b))))

(defparameter +xs-uri+ "http://www.w3.org/2001/XMLSchema"
  "XSD namespace URI. Copy rather than reach for xs:*uri* at every
   call site; this module intentionally doesn't depend on namespace
   machinery beyond the string.")

(defun xs-qname (local)
  "Shortcut — expanded QName in the XSD namespace for LOCAL. Used
   heavily when seeding built-ins."
  (make-qname +xs-uri+ local))

;;; ===================================================================
;;; Type class hierarchy
;;; ===================================================================
;;;
;;;   xsd-type
;;;     └── xsd-simple-type
;;;           ├── xsd-atomic-type
;;;           ├── xsd-list-type
;;;           └── xsd-union-type
;;;
;;; Complex types slot in under xsd-type when that work lands:
;;;
;;;   xsd-type
;;;     ├── xsd-simple-type ...
;;;     └── xsd-complex-type
;;;
;;; BASE is the parent type in the derivation lattice. For xs:anyType
;;; itself BASE is NIL (it's the root). For primitives it's xs:anyType
;;; (or xs:anySimpleType). For derived types it's whatever was
;;; declared as the restriction/extension base.

(defclass xsd-type ()
  ((qname      :initarg :qname      :reader xsd-type-qname
               :documentation "Expanded QName — (namespace . local).")
   (base       :initarg :base       :reader xsd-type-base
               :initform nil
               :documentation "Parent type, or NIL for xs:anyType.")
   (final      :initarg :final      :reader xsd-type-final
               :initform nil
               :documentation "Derivation methods forbidden on this type — list of :restriction :extension :list :union.")
   (annotation :initarg :annotation :reader xsd-type-annotation
               :initform nil
               :documentation "xs:documentation text, if any.")
   (assertions :initarg :assertions :accessor xsd-type-assertions
               :initform nil
               :documentation "The type's OWN Assertion components (XSD-ASSERTION),
                               in document order: a complex type's xs:assert
                               children (XSD 1.1 Part 1 §3.13.2), a simple type's
                               assertions facet, its restriction's xs:assertion
                               children (XSD 1.1 Part 2 §4.3.13.2). The
                               {assertions} the spec gives the type begin with
                               its base's: XSD-EFFECTIVE-ASSERTIONS composes
                               them, as the validator composes a content model
                               (added internal record of 2026-11-24).")))

(defmethod print-object ((type xsd-type) stream)
  (print-unreadable-object (type stream :type t :identity nil)
    (format stream "~A" (qname-local (xsd-type-qname type)))))

(defclass xsd-simple-type (xsd-type)
  ((variety :initarg :variety :reader xsd-simple-type-variety
            :documentation "One of :atomic :list :union."))
  (:documentation
   "Simple type — value is a CL atom (or list of atoms for
    variety=:list). Parent of xsd-atomic-type / xsd-list-type /
    xsd-union-type."))

(defclass xsd-atomic-type (xsd-simple-type)
  ((primitive  :initarg :primitive  :reader xsd-atomic-type-primitive
               :documentation
               "The xs:* primitive this type ultimately derives from —
                xs:string, xs:decimal, xs:boolean, etc. For primitive
                types themselves the value is the type itself (or NIL
                for the special xs:anyAtomicType).")
   (facets     :initarg :facets     :accessor xsd-atomic-type-facets
               :initform nil
               :documentation
               "Alist of (facet-kind . value). Facet-kind is one of
                :min-inclusive :max-inclusive :min-exclusive
                :max-exclusive :length :min-length :max-length
                :pattern :enumeration :white-space :total-digits
                :fraction-digits :explicit-timezone :assertion.
                Raw lexical form — the facet-compiler produces
                executable validators from these at type-construction
                time. Effective facets are inherited from BASE unless
                overridden; see XSD-FACET-EFFECTIVE.")
   (validators :initarg :validators :accessor xsd-atomic-type-validators
               :initform nil
               :documentation
               "Alist of (facet-kind . closure) — compiled validators
                for each facet. One entry per kind (enumeration's
                multiple raw entries collapse into a single membership
                validator). Populated by compile-facets-for-type at
                type-construction time; effective validator sets
                inherited through the base chain via
                VALIDATE-AGAINST-TYPE."))
  (:default-initargs :variety :atomic))

(defclass xsd-list-type (xsd-simple-type)
  ((item-type :initarg :item-type :reader xsd-list-type-item-type
              :documentation "The xsd-atomic-type each list entry must satisfy.")
   ;; Facets on a LIST type constrain the ITEM COUNT (length /
   ;; minLength / maxLength count items, not characters — XSD Part 2
   ;; §4.3.1). They arrive via a restriction whose base is a list
   ;; type; a plain <xs:list> declares none. Added arc 3 (2026-08-20)
   ;; when list restrictions started resolving at all — the compiled
   ;; validators run against the parsed ITEM LIST, whose CL length IS
   ;; the item count, so compile-single-facet's closures apply as-is.
   (facets     :initarg :facets     :reader xsd-list-type-facets
               :initform nil)
   (validators :initarg :validators :reader xsd-list-type-validators
               :initform nil))
  (:default-initargs :variety :list))

(defclass xsd-union-type (xsd-simple-type)
  ((member-types :initarg :member-types :reader xsd-union-type-member-types
                 :documentation "List of xsd-simple-types the value may satisfy.")
   ;; A restriction whose base is a union is itself a union with the
   ;; base's members (XSD 1.1 Part 2 §4.1.2, {member type definitions}
   ;; clause 2), and may carry facets of its own — §4.1.5: "If {variety}
   ;; is union, then the applicable facets are pattern, enumeration, and
   ;; assertions." Both are LEXICAL: a pattern constrains the literal
   ;; and a union has no single value space to compare an enumeration
   ;; member in, so the compiled closures run against the lexical form
   ;; after a member type has accepted it (VALIDATE-VALUE-AGAINST-TYPE).
   ;; Empty for a union declared by <xs:union>. Added 2026-09-06
   ;; (union-restriction): until then `<xs:restriction base='u'/>' of a
   ;; union built NO type at all (XSLT30TS match-211).
   (facets     :initarg :facets     :reader xsd-union-type-facets
               :initform nil)
   (validators :initarg :validators :reader xsd-union-type-validators
               :initform nil))
  (:default-initargs :variety :union))

;;; ===================================================================
;;; Subtype query
;;; ===================================================================

(defun xsd-base-chain (type)
  "Return TYPE followed by each successive base, ending at xs:anyType
   (or NIL beyond it). Useful for dev introspection and for walking
   inherited facets — XSD-FACET-EFFECTIVE does exactly that."
  (loop for cur = type then (xsd-type-base cur)
        while cur collect cur))

(defun xsd-subtype-p (sub super)
  "True if SUB is the same type as SUPER, or derives (directly or
   transitively) from SUPER.

   Identity test is EQL on the type objects — the registry interns
   each built-in type exactly once, so two lookups of xs:integer
   return the same object and EQL works. User-defined types follow
   the same convention."
  (loop for cur = sub then (xsd-type-base cur)
        while cur
        when (eql cur super) return t))

(defun xsd-simple-type-derived-ok-p (d b &optional blocking)
  "True iff the simple type D is validly derived from the type B subject to
   the blocking keywords BLOCKING (:restriction is the only one that
   matters) — XSD 1.1 Part 1 §3.16.6.3, Type Derivation OK (Simple): `1 They
   are the same type definition. 2 All of the following are true: 2.1
   restriction is not in S, or in D.{base type definition}.{final}; 2.2 One
   or more of the following is true: 2.2.1 D.{base type definition} = B.
   2.2.2 D.{base type definition} is not xs:anyType and is validly derived
   from B given S [...] 2.2.3 D.{variety} = list or union and B is
   xs:anySimpleType. 2.2.4 [...] B.{variety} = union. [...] D is validly
   derived from a type definition M in B's transitive membership given S
   [...] The {facets} property of B and of any intervening union datatypes
   is empty.'

   So a member of a union derives from it unless the union (or a union
   between) restricts by facets, and a list derives from another list only
   along its base chain: the spec has no clause relating two lists by
   their item types. Clause 2.2.4 recurses through a member union with its
   own facet test, which is the `intervening' condition. Added 2026-10-08
   for the xsi:type override check (NOTE-XSI-TYPE-OVERRIDE), which until
   then asked only the both-complex branch."
  (flet ((builtin-p (ty local)
           (let ((q (and ty (xsd-type-qname ty))))
             (and q (equal (qname-namespace q) "http://www.w3.org/2001/XMLSchema")
                  (equal (qname-local q) local)))))
    (or (eq d b)
        (let ((base (xsd-type-base d)))
          (and base
               (not (member :restriction blocking))
               (not (member :restriction (xsd-type-final base)))
               (or (eq base b)
                   (and (not (builtin-p base "anyType"))
                        (xsd-simple-type-derived-ok-p base b blocking))
                   (and (typep d '(or xsd-list-type xsd-union-type))
                        (builtin-p b "anySimpleType"))
                   (and (typep b 'xsd-union-type)
                        (null (xsd-union-type-facets b))
                        (some (lambda (m) (xsd-simple-type-derived-ok-p d m blocking))
                              (xsd-union-type-member-types b)))))))))

(defun xsd-simple-content-type (type)
  "The simple type in which a node annotated TYPE carries its typed
   value: TYPE itself when it is a simple type; for a COMPLEX type with
   simple content, the first simple type on its base chain (an
   extension of a simple type reaches it in one step, a restriction of
   another simple-content complex type in more); NIL for a complex type
   whose content is empty, element-only or mixed, and for xs:anyType.
   spec:xdm-31#TypedValueDetermination (implements) “If the schema type of the node itself, as represented in the PSVI, is a complex type with simple content, then T is the {content type} of the schema type of the node; otherwise, T is the schema type of the node itself”
   Added 2026-09-06: a validated GEDCOM Date (DateType = simpleContent
   extending a union) answered `data(.) instance of StandardDate' false
   because the annotation-value parser declined every complex type
   (XSLT30TS validation-0201)."
  (typecase type
    (xsd-simple-type type)
    (xsd-complex-type
     (and (eq (xsd-complex-type-content-type type) :simple)
          (loop for base = (xsd-type-base type) then (xsd-type-base base)
                while base
                when (typep base 'xsd-simple-type) return base)))
    (t nil)))

(defun xsd-facet-effective (type facet-kind)
  "Walk the base chain and return the first value for FACET-KIND.
   NIL if no ancestor defines one.

   Facets in XSD are inherited unless overridden. `xs:positiveInteger`
   declares min-inclusive=1 and inherits fraction-digits=0 from
   xs:integer. An effective-facet query walks up until it finds a
   declaration; this function implements that walk without
   materialising the full effective facet set."
  (loop for cur = type then (xsd-type-base cur)
        while cur
        when (typep cur 'xsd-atomic-type)
          do (let ((entry (assoc facet-kind (xsd-atomic-type-facets cur))))
               (when entry (return (cdr entry))))))

;;; ===================================================================
;;; Complex types
;;; ===================================================================
;;;
;;;   xsd-complex-type
;;;     content-type      — :empty :simple :element-only :mixed
;;;     content-model     — xsd-particle or NIL
;;;     attribute-uses    — list of xsd-attribute-use
;;;     derivation-method — :extension :restriction
;;;
;;; Extension semantics: the derived type's content-model + attribute-
;;; uses hold the LOCAL additions. Downstream consumers walking for
;;; the effective content walk UP through XSD-TYPE-BASE. This avoids
;;; materialising combined models at walk time — schema changes stay
;;; local — at the cost of one level of traversal per query.

(defclass xsd-complex-type (xsd-type)
  ((content-type      :initarg :content-type
                      :reader xsd-complex-type-content-type
                      :initform :empty
                      :documentation ":empty :simple :element-only :mixed")
   (content-model     :initarg :content-model
                      :reader xsd-complex-type-content-model
                      :initform nil
                      :documentation "xsd-particle, or NIL for :empty / :simple.")
   (attribute-uses    :initarg :attribute-uses
                      :reader xsd-complex-type-attribute-uses
                      :initform nil
                      :documentation "List of xsd-attribute-use.")
   (prohibited-substitutions :initarg :prohibited-substitutions
                       :reader xsd-complex-type-prohibited-substitutions
                       :initform nil
                       :documentation "{prohibited substitutions} (XSD 1.1 Part 1
                                       §3.4.1): the type's block=, else the
                                       schema's blockDefault, as a block set.")
   (attribute-wildcard :initarg :attribute-wildcard
                       :reader xsd-complex-type-attribute-wildcard
                       :initform nil
                       :documentation "The type's OWN xs:anyAttribute as an
                                       xsd-wildcard, or NIL (added 2026-10-02:
                                       until then attribute wildcards were
                                       not modelled, and every attribute one
                                       admits read \"not declared\").")
   (simple-content-type :initarg :simple-content-type
                        :reader xsd-complex-type-simple-content-type
                        :initform nil
                        :documentation "For a <simpleContent><restriction> with
                                        facets, the {content type}'s simple type
                                        definition (XSD 1.1 Part 1 §3.4.2.2): an
                                        atomic type restricting the base's
                                        content type by those facets. NIL
                                        otherwise — the content type is then the
                                        base chain's (XSD-SIMPLE-CONTENT-TYPE).
                                        Until 2026-10-08 the facets were
                                        dropped (QT3 qischema90631-err).")
   (derivation-method :initarg :derivation-method
                      :reader xsd-complex-type-derivation-method
                      :initform :extension
                      :documentation ":extension (default — 'bare' complex types
                                      implicitly extend xs:anyType) or :restriction.")))

;;; ===================================================================
;;; Assertions (XSD 1.1)
;;; ===================================================================

(defclass xsd-assertion ()
  ((test :initarg :test :reader xsd-assertion-test
         :documentation "{test}'s {expression}: the XPath string.")
   (namespace-bindings :initarg :namespace-bindings :initform nil
                       :reader xsd-assertion-namespace-bindings
                       :documentation "{test}'s {namespace bindings}: the host
                                       element's in-scope PREFIXED namespaces,
                                       as (prefix . uri).")
   (default-namespace :initarg :default-namespace :initform ""
                      :reader xsd-assertion-default-namespace
                      :documentation "{test}'s {default namespace}, \"\" when
                                      absent: the xpathDefaultNamespace
                                      mapping.")
   (compiled :initform nil :accessor xsd-assertion-compiled
             :documentation "The evaluator's parse of TEST, kept here by the
                             layer that evaluates it (*ASSERTION-TEST-FN*'s
                             owner); NIL until first asked."))
  (:documentation
   "An Assertion component — XSD 1.1 Part 1 §3.13.1: {test}, an XPath
    Expression property record ({namespace bindings}, {default namespace},
    {expression}). One per xs:assert (a complex type's) or xs:assertion (a
    simple type's assertions facet). Added internal record of 2026-11-24."))

(defvar *assertion-types-built* 0
  "How many Assertion components (XSD-ASSERTION) this image has read into a
   type: zero until a schema with an xs:assert or xs:assertion is
   canonicalised, so a validation in an image without one keeps no
   *ASSERTION-NODE-TYPES* table (internal record of 2026-11-24).")

(defun xsd-effective-assertions (type)
  "TYPE's {assertions}, base first: XSD 1.1 Part 1 §3.4.2's mapping for a
   complex type — `the {assertions} of the {base type definition}' then
   the type's own, whether by restriction or by extension — and XSD 1.1
   Part 2 §4.3.13.2's for the assertions facet — `If the {base type
   definition} of the owner has an assertions facet among its {facets},
   then the Assertions which appear in the {value} of that assertions
   facet' then the restriction's own. A complex type's walk stops at the
   first simple type on its chain: that type's facets are the content
   type's, judged with the content (VALIDATE-VALUE-AGAINST-TYPE)."
  (let ((complex-p (typep type 'xsd-complex-type)))
    (reduce #'append
            (nreverse (loop for current = type then (xsd-type-base current)
                            while (and current (eq complex-p (typep current 'xsd-complex-type)))
                            when (xsd-type-assertions current)
                              collect (xsd-type-assertions current)))
            :from-end t)))

;;; ===================================================================
;;; Content model — particles, model groups, element declarations
;;; ===================================================================
;;;
;;; A particle wraps an inner TERM (element decl / model group /
;;; wildcard) with occurrence bounds. The content model of a complex
;;; type is a single top-level particle whose TERM is a model group.
;;; Nested sequences / choices / alls form a tree of particles.

(defclass xsd-particle ()
  ((term       :initarg :term       :reader particle-term
               :documentation "Inner term: xsd-element-decl, xsd-model-group, or wildcard.")
   (min-occurs :initarg :min-occurs :reader particle-min-occurs :initform 1
               :documentation "Integer ≥ 0.")
   (max-occurs :initarg :max-occurs :reader particle-max-occurs :initform 1
               :documentation "Integer ≥ 0, or :unbounded.")))

(defmethod print-object ((p xsd-particle) stream)
  (print-unreadable-object (p stream :type t :identity nil)
    (format stream "~A{~A,~A}"
            (particle-term p)
            (particle-min-occurs p)
            (particle-max-occurs p))))

(defclass xsd-model-group ()
  ((compositor :initarg :compositor :reader model-group-compositor
               :documentation ":sequence :choice :all")
   (particles  :initarg :particles  :reader model-group-particles
               :documentation "Ordered list of xsd-particle.")))

(defmethod print-object ((g xsd-model-group) stream)
  (print-unreadable-object (g stream :type t :identity nil)
    (format stream "~A ~D particles"
            (model-group-compositor g)
            (length (model-group-particles g)))))

;;; ===================================================================
;;; Wildcards — xs:any in particle position
;;; ===================================================================
;;;
;;; xs:any is the XSD extensibility point — "any element in the
;;; specified namespace(s) is allowed here." It appears as a
;;; particle term alongside xsd-element-decl and xsd-model-group.
;;;
;;; Spec attributes:
;;;   namespace        — which namespaces are permitted. One of:
;;;                      "##any"            — any namespace
;;;                      "##other"          — any except targetNamespace
;;;                      "##targetNamespace" — only targetNamespace
;;;                      "##local"          — unqualified
;;;                      explicit URI list  — listed URIs only
;;;   processContents  — :strict / :lax / :skip
;;;                      strict: validate, fail on unknown
;;;                      lax: validate if known, allow if not
;;;                      skip: don't validate
;;;
;;; Stored as raw strings / keyword (the canonical model captures
;;; what the schema declares; consumers interpret).

(defclass xsd-wildcard ()
  ((namespace        :initarg :namespace
                     :reader wildcard-namespace
                     :initform "##any"
                     :documentation
                     "Namespace constraint string from the xs:any
                      `namespace` attribute. Default \"##any\" matches
                      the XSD spec default. A composed attribute
                      wildcard (an intersection or union,
                      XSD 1.1 Part 1 §3.6.2.2, XSD 1.1 Part 1 §3.4.2.5) holds its constraint resolved
                      instead: (:ENUMERATION . URIS) or (:NOT . URIS),
                      absent spelled \"\" (internal record of 2026-11-25,
                      NAMESPACE-CONSTRAINT-ADMITS-P).")
   (process-contents :initarg :process-contents
                     :reader wildcard-process-contents
                     :initform :strict
                     :documentation
                     "Keyword :strict / :lax / :skip from the xs:any
                      `processContents` attribute. Default :strict
                      matches the XSD spec default.")
   (annotation       :initarg :annotation
                     :reader wildcard-annotation
                     :initform nil
                     :documentation
                     "Concatenated xs:annotation/xs:documentation text,
                      if any.")
   (target-namespace :initarg :target-namespace
                     :reader wildcard-target-namespace
                     :initform nil
                     :documentation
                     "The target namespace of the schema document that
                      DECLARED the wildcard, which ##other and
                      ##targetNamespace are relative to (XSD 1.1 Part 1
                      §3.10.2). NIL: judge against the caller's target
                      namespace, as element wildcards always have.")))

(defmethod print-object ((w xsd-wildcard) stream)
  (print-unreadable-object (w stream :type t :identity nil)
    (format stream "~A ~A"
            (wildcard-namespace w)
            (wildcard-process-contents w))))

;;; ===================================================================
;;; Element declarations
;;; ===================================================================
;;;
;;; Top-level element declarations go into registry-elements under
;;; their QName. Local element declarations (inside complex type
;;; content models) are transient — they live as particle terms.
;;; Both share the same class.

(defclass xsd-element-decl ()
  ((qname     :initarg :qname     :reader element-decl-qname)
   (type      :initarg :type      :reader element-decl-type
              :documentation "The xsd-type of this element's content.")
   (default   :initarg :default   :reader element-decl-default :initform nil)
   (fixed     :initarg :fixed     :reader element-decl-fixed   :initform nil)
   (nillable  :initarg :nillable  :reader element-decl-nillable :initform nil)
   ;; {abstract} and {disallowed substitutions} (XSD 1.1 Part 1 §3.3.1),
   ;; the latter a block set (:substitution :extension :restriction).
   ;; Read by schema-element() — XPath 3.1 §2.5.5.4 (2026-10-02).
   (abstract  :initarg :abstract  :reader element-decl-abstract :initform nil)
   (block     :initarg :block     :reader element-decl-block    :initform nil)
   (scope     :initarg :scope     :reader element-decl-scope   :initform :global
              :documentation ":global for top-level, or the enclosing complex-type
                              object for local declarations.")
   (type-alternatives
              :initarg :type-alternatives
              :reader element-decl-type-alternatives
              :initform nil
              :documentation "XSD 1.1 {type table}: a list of (TEST REF
               TYPE) in declaration order — the xs:alternative children,
               TEST the XPath string (NIL for the default alternative),
               REF the type reference as written or synthesised, TYPE
               its canonical resolution. Consumed by
               SELECTED-ALTERNATIVE-TYPE (2026-09-06).")
   (identity-constraints
              :initarg :identity-constraints
              :reader element-decl-identity-constraints
              :initform nil
              :documentation "Parsed xs:unique/xs:key entries from the
               walker (see xsd-vocab-element's slot comment for the
               shape). Arc 3, 2026-08-21.")))

(defmethod print-object ((e xsd-element-decl) stream)
  (print-unreadable-object (e stream :type t :identity nil)
    (format stream "~A" (qname-local (element-decl-qname e)))))

;;; ===================================================================
;;; Attribute declarations and uses
;;; ===================================================================
;;;
;;; An xsd-attribute-decl is the "what" — a named attribute with a
;;; simple type. An xsd-attribute-use is the "how it's used in a
;;; specific complex type" — wraps a decl with required/optional,
;;; default, and fixed.

(defclass xsd-attribute-decl ()
  ((qname :initarg :qname :reader attribute-decl-qname)
   (type  :initarg :type  :reader attribute-decl-type
          :documentation "The xsd-simple-type.")
   (scope :initarg :scope :reader attribute-decl-scope :initform :global)
   (fixed :initarg :fixed :reader attribute-decl-fixed :initform nil
          :documentation
          "The lexical form of the declaration's own {value constraint} of
           variety fixed, or NIL. An attribute USE carries its own
           (ATTRIBUTE-USE-FIXED); this is for an attribute no use governs
           — one a wildcard admitted, or one met in lax descent — whose
           governing declaration is the global one (2026-10-11), and for a use
           by reference that gives none (ATTRIBUTE-USE-EFFECTIVE-CONSTRAINT;
           internal record of 2026-12-04).")
   (default :initarg :default :reader attribute-decl-default :initform nil
            :documentation
            "As FIXED, of variety default (internal record of 2026-12-04).")))

(defmethod print-object ((a xsd-attribute-decl) stream)
  (print-unreadable-object (a stream :type t :identity nil)
    (format stream "~A" (qname-local (attribute-decl-qname a)))))

(defclass xsd-attribute-use ()
  ((decl       :initarg :decl       :reader attribute-use-decl
               :documentation "The xsd-attribute-decl referenced.")
   (required-p :initarg :required-p :reader attribute-use-required-p :initform nil)
   (default    :initarg :default    :reader attribute-use-default    :initform nil)
   (fixed      :initarg :fixed      :reader attribute-use-fixed      :initform nil)
   (value-constraint :accessor %attribute-use-value-constraint :initform :unasked
                     :documentation
                     "ATTRIBUTE-USE-VALUE-CONSTRAINT's answer, the {lexical form} an
                      absent attribute has or NIL, once asked: the use's schema is
                      built and changes no more, and every reading of a typed
                      element's attributes asks it of each use (internal record of 2026-12-04).")
   (ref-prefix :initarg :ref-prefix :reader attribute-use-ref-prefix :initform nil
               :documentation
               "The prefix the schema DOCUMENT wrote in this use's ref=
                (`p' of ref=\"p:foo\"), NIL for a local declaration or an
                unprefixed ref. Not a component property — XSD 1.1 Part 1
                §3.4.5.1 leaves the [prefix] of a DEFAULTED attribute in a
                namespace nothing in scope binds implementation-dependent
                (namespace fixup), and the schema author's own prefix is
                the one a reader expects (XSLT30TS import-schema-164:
                ref='p:foo' defaults as p:foo). Added 2026-09-06.")
   (prohibited-p :initarg :prohibited-p :reader attribute-use-prohibited-p :initform nil
                 :documentation
                 "use=\"prohibited\" — XSD 1.0 Part 1 §3.4.2 {attribute uses}
                  clause 3.2: a REMOVAL of the base's same-named use in a
                  restriction, never a member of the derived type's own
                  set. EFFECTIVE-ATTRIBUTE-USES drops the base's use it
                  names AND the prohibited use itself; an instance carrying
                  the attribute then reads \"not declared\", which is what
                  {attribute uses} says of it. Unmodelled until 2026-09-06
                  (the only \"prohibited\" in src/xsd was explicitTimezone's
                  facet value).")))

(defmethod print-object ((u xsd-attribute-use) stream)
  (print-unreadable-object (u stream :type t :identity nil)
    (format stream "~A~:[?~;~]" (attribute-use-decl u) (attribute-use-required-p u))))

;;; ===================================================================
;;; Reusable groups — attribute groups and model groups
;;; ===================================================================
;;;
;;; XSD lets you name and reuse clusters of attributes (xs:attribute-
;;; Group) or content-model fragments (xs:group). These are DECLAR-
;;; ATIONS that live at schema top-level and get referenced from
;;; complex types:
;;;
;;;   <xs:attributeGroup name="...">    — declaration, stored in
;;;      <xs:attribute .../>...            registry-attribute-groups
;;;   </xs:attributeGroup>
;;;
;;;   <xs:complexType name="...">      — reference splices the
;;;      <xs:attributeGroup ref="..."/>    group's uses into the
;;;      ...                               complex type's flat list
;;;   </xs:complexType>
;;;
;;; Model groups (xs:group) work analogously but wrap a single
;;; sequence/choice/all particle, and references become particles
;;; sharing the declared group's model-group object.

(defclass xsd-attribute-group ()
  ((qname           :initarg :qname :reader attribute-group-qname)
   (attribute-uses  :initarg :attribute-uses
                    :reader attribute-group-attribute-uses
                    :initform nil
                    :documentation
                    "List of xsd-attribute-use. Nested xs:attributeGroup
                     refs inside this declaration are flattened into
                     this list at walk time — consumers always see a
                     flat view of what attributes this group contributes."))
  (:documentation
   "A named cluster of attribute uses. Registered under its QName
    in registry-attribute-groups. Consumed by complex types via
    <xs:attributeGroup ref=\"...\"> — resolution splices this
    list of uses into the complex type."))

(defmethod print-object ((ag xsd-attribute-group) stream)
  (print-unreadable-object (ag stream :type t :identity nil)
    (format stream "~A ~D uses"
            (qname-local (attribute-group-qname ag))
            (length (attribute-group-attribute-uses ag)))))

(defclass xsd-group-decl ()
  ((qname    :initarg :qname    :reader group-decl-qname)
   (particle :initarg :particle :reader group-decl-particle
             :documentation
             "The declared model-group wrapped as a particle with
              occurrence (1,1). Users of xs:group ref= produce
              particles that share the same inner model-group but
              layer their own occurrence bounds on top."))
  (:documentation
   "A named content-model fragment. Registered in registry-groups
    under its QName. Referenced from xs:group ref=\"...\" in a
    compositor context."))

(defmethod print-object ((gd xsd-group-decl) stream)
  (print-unreadable-object (gd stream :type t :identity nil)
    (format stream "~A" (qname-local (group-decl-qname gd)))))
