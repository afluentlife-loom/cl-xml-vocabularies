;;;; canonicalisation.lisp — Build canonical xsd-type instances
;;;; (model.lisp's CLOS hierarchy) from xsd-vocabulary entries
;;;; (symbol-walker.lisp's struct hierarchy).
;;;;
;;;; This file is the result of Step C bite 10's split: most of the
;;;; canonicalisation infrastructure originally accumulated in
;;;; simple-type-strictness.lisp (where it grew from Phase 3.5+ work
;;;; through Step C's many bites) lives here. simple-type-strictness.
;;;; lisp now focuses solely on its original Phase 3 concern:
;;;; SAX-time string→value parsing.
;;;;
;;;; Public surface (exported from package.lisp):
;;;;
;;;;   walk-xsd-form          — entry point: s-xsd Lisp tree → vocab
;;;;                            with canonical types fully populated
;;;;   walk-schema            — bite-9 compatibility wrapper around
;;;;                            walk-xsd-form, returning vocab.registry
;;;;   ensure-vocab-canonical-type — lazy canonical-type build per
;;;;                            vocab-type, with cycle protection
;;;;   ensure-vocab-atomic-type — pre-bite-4 wrapper (atomic-only)
;;;;   find-type-by-symbol    — third reachability path
;;;;   eagerly-populate-canonical-types — iterate vocab and build
;;;;                            every declared type
;;;;
;;;; Internal landscape (the bulk of the file): the build-vocab-*
;;;; family (atomic / list / union / complex), the resolve-* helpers,
;;;; content-model parsing (build-content-model + particle/group
;;;; builders + element-decl construction), attribute parsing
;;;; (collect-attribute-uses + build-attribute-use + splice-attribute-
;;;; group-ref), anonymous-type synthesis, and the post-walk
;;;; population helpers (populate-vocab-*-into-registry).
;;;;
;;;; Cross-file references: this file uses split-qname and
;;;; type-ref-is-xs-p from simple-type-strictness.lisp (loaded
;;;; first per the asd order). simple-type-strictness's parse-typed-
;;;; content forward-references vocab-type-effective-validator
;;;; defined here — Lisp's late binding handles this.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Facet extraction from vocab-type bodies
;;; ===================================================================

(defparameter +xs-facet-kinds+
  '(("minInclusive"  . :min-inclusive)
    ("maxInclusive"  . :max-inclusive)
    ("minExclusive"  . :min-exclusive)
    ("maxExclusive"  . :max-exclusive)
    ("length"        . :length)
    ("minLength"     . :min-length)
    ("maxLength"     . :max-length)
    ("enumeration"   . :enumeration)
    ("pattern"       . :pattern)
    ("fractionDigits". :fraction-digits)
    ("totalDigits"   . :total-digits)
    ("whiteSpace"    . :white-space))
  "Map xs:facet-element local-name → compile-single-facet keyword.

   whiteSpace is read like the others: a type's own facet is what
   XSD-FACET-EFFECTIVE finds first, and spec:xsd-11-2#rf-whiteSpace
   “whiteSpace” lets `any type ·derived· by ·facet-based restriction· from
   string' carry `any of the three legal values'. Until internal record of 2026-11-09 it was
   missing here, so a schema's restriction of xs:string with whiteSpace
   collapse kept its ancestor's preserve: its casts, its relabeling and its
   element validation all judged the string unnormalized.")

(defun restriction-raw-facets (restriction owner-name)
  "The facet children of the <xs:restriction> element RESTRICTION as a raw
   facet alist for compile-facets-for-type: (kind . raw-string) pairs in
   document order. OWNER-NAME names the type in the refusal. Shared by a
   simple type's restriction (EXTRACT-VOCAB-TYPE-FACETS) and a
   simpleContent restriction (SIMPLE-CONTENT-RESTRICTION-TYPE)."
  (let ((pairs '()))
    (dolist (c (schema-children restriction))
      (let ((cell (assoc (cl-xml-vocabularies/dom:local-name c)
                         +xs-facet-kinds+ :test #'equal)))
        (when cell
          (let ((value (schema-attr c "value")))
            ;; Every constraining facet's XML representation has a
            ;; REQUIRED `value' (XSD 1.1 Part 2 §4.3.x); a facet
            ;; written without one — `<xs:enumeration values="yes"/>'
            ;; — is a schema construction error, not an empty
            ;; facet. Until 2026-09-06 it was skipped in silence and
            ;; the invalid schema loaded (XSLT30TS import-schema-155,
            ;; which wants XTSE0220).
            (unless value
              (error "facet ~a on ~a has no value attribute"
                     (cl-xml-vocabularies/dom:local-name c) owner-name))
            (push (cons (cdr cell) value) pairs)))))
    (nreverse pairs)))

(defun assertion-components (parent local)
  "The Assertion components (XSD-ASSERTION) of PARENT's children named
   xs:LOCAL — xs:assert (XSD 1.1 Part 1 §3.13.2) or xs:assertion (XSD 1.1
   Part 2 §4.3.13.2) — in document order. Each {test} is an XPath
   Expression property record with the child as its host element: its
   {namespace bindings} the host's in-scope prefixed namespaces, its
   {default namespace} the xpathDefaultNamespace mapping
   (%IC-DEFAULT-NAMESPACE, which identity constraints share), its
   {expression} the test attribute, which is required."
  (loop for c in (schema-children parent)
        when (xs-element-p c local)
          collect (let ((test (schema-attr c "test")))
                    (unless test
                      (error "xs:~a has no test attribute" local))
                    (incf *assertion-types-built*)
                    (make-instance 'xsd-assertion
                                   :test test
                                   :namespace-bindings
                                   (remove-if-not (lambda (b) (and (stringp (car b)) (plusp (length (car b)))))
                                                  (cl-xml-vocabularies/dom:in-scope-namespace-bindings c))
                                   :default-namespace (%ic-default-namespace c)))))

(defun complex-type-assertion-components (body)
  "The type's own xs:assert children of the xs:complexType BODY — XSD 1.1
   Part 1 §3.4.2's XML representation puts them last among BODY's
   children (the shorthand form), or among the children of its
   complexContent's or simpleContent's restriction or extension."
  (append (assertion-components body "assert")
          (loop for content in (schema-children body)
                when (or (xs-element-p content "complexContent")
                         (xs-element-p content "simpleContent"))
                  append (loop for derivation in (schema-children content)
                               when (or (xs-element-p derivation "restriction")
                                        (xs-element-p derivation "extension"))
                                 append (assertion-components derivation "assert")))))

(defun extract-vocab-type-facets (vocab-type)
  "Walk VOCAB-TYPE's captured body-element and produce a raw facet
   alist suitable for compile-facets-for-type. Returns a list of
   (kind . raw-string) pairs in document order. NIL when the body
   has no restriction child or is missing."
  (let ((body (xsd-vocab-type-body-element vocab-type)))
    (unless body (return-from extract-vocab-type-facets nil))
    ;; Body is the simpleType element; find its restriction child.
    (let ((restriction
            (find-if (lambda (c) (xs-element-p c "restriction"))
                     (schema-children body))))
      (and restriction
           (restriction-raw-facets restriction (xsd-vocab-type-name vocab-type))))))

(defun extract-vocab-type-assertions (vocab-type)
  "The xs:assertion children of VOCAB-TYPE's restriction — the type's own
   share of its assertions facet (XSD 1.1 Part 2 §4.3.13.2) — or NIL."
  (let* ((body (xsd-vocab-type-body-element vocab-type))
         (restriction (and body (find-if (lambda (c) (xs-element-p c "restriction"))
                                         (schema-children body)))))
    (and restriction (assertion-components restriction "assertion"))))

(defun vocab-type-restriction-base-ref (vocab-type)
  "Return the raw base type-ref string from VOCAB-TYPE's body
   <xs:restriction base='...'> attribute, or NIL when the type has
   no restriction child or no base attribute."
  (let ((body (xsd-vocab-type-body-element vocab-type)))
    (cond
      ;; The record's own BASE-REF wins: the walker fills it from the
      ;; body for every simple type, and an <xs:redefine>d type has it
      ;; redirected to the hidden original (PROCESS-REDEFINE) — the
      ;; body's `base=' still names the type itself there.
      ((xsd-vocab-type-base-ref vocab-type))
      (body
       (let ((restriction
               (find-if (lambda (c) (xs-element-p c "restriction"))
                        (schema-children body))))
         (and restriction (schema-attr restriction "base"))))
      (t nil))))

(defvar *complex-types-in-derivation* '()
  "The complex types whose skeletons are resolving their {base type
   definition}, innermost first, each (VOCAB-TYPE . EXPANDED-NAME): one
   reached again along the chain is a circular derivation, XSD 1.1 Part 1
   §3.4.6.1 clause 3, refused (%ENSURE-COMPLEX-CANONICAL-TYPE).
   POPULATE-VOCAB-COMPLEX-TYPE-SLOTS binds it empty: a base built in full
   may hold content that names the type being derived from it (XMLSchema.xsd's
   realGroup and groupRef; ms groupB018's redefined complexType), and that
   is no derivation (internal record of 2026-11-25, decision of 2026-11-25).")

;;; ===================================================================
;;; Lazy canonical-type build with cycle protection
;;; ===================================================================

(defun ensure-vocab-canonical-type (vocab-type vocab)
  "Lazily build and cache the canonical xsd-type object for
   VOCAB-TYPE, resolving every reference its body makes against the
   bindings of the DOCUMENT it was walked from (see
   *DOCUMENT-BINDINGS*): a type included from another document, or
   walked into this vocabulary from a later one, keeps its own
   prefixes. The work is %ENSURE-VOCAB-CANONICAL-TYPE's."
  (with-document-bindings (vocab-type)
    (%ensure-vocab-canonical-type vocab-type vocab)))

(defun %ensure-vocab-canonical-type (vocab-type vocab)
  "Lazily build and cache the canonical xsd-type object for
   VOCAB-TYPE. Variety-dispatched:
     :simple-atomic → xsd-atomic-type with base-chain validators
     :simple-list   → xsd-list-type with item-type resolved
     :simple-union  → xsd-union-type with member-types resolved
     :complex       → xsd-complex-type with content-model + attrs

   Returns the xsd-type object, or NIL when the chain can't be
   resolved (unknown base/item/member, non-buildable variety, or
   a cyclic schema). NIL is cached so the resolution attempt
   isn't repeated.

   Cycle protection: while building, the slot is set to :building.
   If recursive resolution re-enters this function on the same
   vocab-type, it sees :building, warns, and returns NIL. A complex type
   is never :building: its circular derivation is found by
   %ENSURE-COMPLEX-CANONICAL-TYPE (internal record of 2026-11-25). The unwind-protect ensures
   abnormal exits don't strand the slot in :building state — a retry can
   succeed."
  (let ((cached (xsd-vocab-type-canonical-type vocab-type)))
    (case cached
      (:unset
       (let ((variety (xsd-vocab-type-variety vocab-type)))
         (cond
           ;; Complex types can be (and commonly are) recursive — a
           ;; CT_Tbl contains CT_Row contains CT_Cell contains
           ;; particles that include CT_Tbl, etc. We use tie-the-knot
           ;; construction: allocate the xsd-complex-type with its
           ;; non-recursive slots (qname, base, content-type, derivation),
           ;; install it in the cache immediately, THEN populate the
           ;; recursive slots (content-model, attribute-uses). Recursive
           ;; lookups during phase 2 find the partially-built instance
           ;; in the cache and resolve to it cleanly.
           ((eq variety :complex)
            (%ensure-complex-canonical-type vocab-type vocab))
           ;; Simple types (atomic / list / union) shouldn't recurse —
           ;; XSD doesn't allow self-referential simple types. Keep
           ;; the cycle-detect-and-warn behaviour for those.
           (t
            (setf (xsd-vocab-type-canonical-type vocab-type) :building)
            (unwind-protect
                (let ((built (build-vocab-canonical-type vocab-type vocab)))
                  (setf (xsd-vocab-type-canonical-type vocab-type) built)
                  built)
              (when (eq (xsd-vocab-type-canonical-type vocab-type)
                        :building)
                (setf (xsd-vocab-type-canonical-type vocab-type)
                      :unset)))))))
      (:building
       ;; Only reachable for simple-type cycles now (complex types
       ;; cache their skeleton on entry, never see :building).
       (warn "Cyclic simpleType chain at ~S; treating as unresolvable"
             (xsd-vocab-type-name vocab-type))
       nil)
      (t cached))))

(defun %ensure-complex-canonical-type (vocab-type vocab)
  "%ENSURE-VOCAB-CANONICAL-TYPE's arm for a complex VOCAB-TYPE, two
   phases: the skeleton (BUILD-VOCAB-COMPLEX-TYPE-SKELETON, which resolves
   the {base type definition}) is cached, then its recursive slots are
   populated, so a reference to the type from its own content finds the
   skeleton. While the skeleton resolves the base the type is noted
   (*COMPLEX-TYPES-IN-DERIVATION*), and a base chain that comes back to it
   is refused before its skeleton is built again — XSD 1.1 Part 1 §3.4.6.1
   clause 3, `There are no circular definitions, except for that of
   ·xs:anyType·' — CIRCULAR-SCHEMA-COMPONENT, naming the chain. Until
   internal record of 2026-11-25 (decision of 2026-11-25) it recursed until the control stack was
   exhausted (sun xsd007.e, ms addB101)."
  (let* ((name (format nil "{~a}~a" (xsd-vocabulary-uri vocab) (xsd-vocab-type-name vocab-type)))
         (stack *complex-types-in-derivation*)
         (inside (member vocab-type stack :key #'car)))
    (when inside
      (error 'circular-schema-component
             :kind "complex type definition"
             :names (append (reverse (mapcar #'cdr (ldiff stack (cdr inside)))) (list name))
             :clause "XSD 1.1 Part 1 §3.4.6.1, Complex Type Definition Properties Correct, clause 3: `There are no circular definitions, except for that of ·xs:anyType·'"))
    (let ((skeleton (let ((*complex-types-in-derivation* (acons vocab-type name stack)))
                      (build-vocab-complex-type-skeleton vocab-type vocab))))
      (setf (xsd-vocab-type-canonical-type vocab-type) skeleton)
      (when skeleton
        (register-and-bind skeleton vocab-type vocab)
        (populate-vocab-complex-type-slots skeleton vocab-type vocab))
      skeleton)))

(defun ensure-vocab-atomic-type (vocab-type vocab)
  "Step C bite 3 entry point — preserved as a wrapper over
   ensure-vocab-canonical-type. Returns the xsd-atomic-type when
   VOCAB-TYPE is :simple-atomic; NIL for non-atomic varieties
   (where the bite-3 contract was \"NIL means no atomic type\")."
  (let ((c (ensure-vocab-canonical-type vocab-type vocab)))
    (and (typep c 'xsd-atomic-type) c)))

;;; ===================================================================
;;; Variety dispatcher and per-variety builders
;;; ===================================================================

(defun build-vocab-canonical-type (vocab-type vocab)
  "Variety-dispatched constructor for VOCAB-TYPE's canonical
   xsd-type object. Internal — callers go through
   ensure-vocab-canonical-type for caching + cycle protection.

   Each builder shares three closing steps:
   - Construct the right xsd-type subclass with VOCAB's URI as
     namespace component of the QName.
   - Register into the per-vocab xsd-registry so canonical
     find-type can reach the type.
   - Attach to the interned namespace symbol via property, so
     `(get sym 'xsd-type)` returns the same EQ instance.

   Returns NIL when construction can't proceed (unknown base /
   item / member, non-atomic ancestor on a restriction, etc.)."
  (let ((built
          (case (xsd-vocab-type-variety vocab-type)
            (:simple-atomic (build-vocab-atomic-type  vocab-type vocab))
            (:simple-list   (build-vocab-list-type    vocab-type vocab))
            (:simple-union  (build-vocab-union-type   vocab-type vocab))
            (:complex       (build-vocab-complex-type vocab-type vocab))
            (t              nil))))
    (when built
      (register-and-bind built vocab-type vocab))
    built))

(defun register-and-bind (canonical-type vocab-type vocab)
  "Common closing logic for every variety builder: register the
   constructed type in VOCAB's per-namespace registry AND attach
   it to VOCAB-TYPE's interned symbol via the xsd-type property."
  (when (xsd-vocabulary-registry vocab)
    (register-type (xsd-vocabulary-registry vocab) canonical-type))
  (let ((sym (xsd-vocab-type-symbol vocab-type)))
    (when sym
      (setf (get sym 'xsd-type) canonical-type))))

(defun clark-name (uri local)
  "The expanded name {URI, LOCAL} as one string, `Q{uri}local' — the
   representation qualified-name values take inside the XSD layer,
   where the FN layer's QName carrier is out of reach: enumeration
   members and validated literals meet here, and EQUAL on two such
   strings is exactly XDM's equality of qualified names (namespace
   name and local part, never the prefix).
   spec:xdm-31#qnames-and-notations (implements) “two qualified names are equal if their local names and namespace URIs match, regardless whether they have the same prefix”"
  (format nil "Q{~A}~A" (or uri "") local))

(defun clark-name-of-literal (literal bindings)
  "LITERAL (a lexical QName, `prefix:local' or `local') as a Clark
   name, its prefix resolved through BINDINGS — an alist of
   (prefix . uri) with the empty string for the default namespace,
   the shape EFFECTIVE-BINDINGS answers for a schema document. The
   prefix is read as the navigators' raw NAMESPACE-URI-FOR-PREFIX reads
   it (RAW-NAMESPACE-URI-FOR-PREFIX): the nearest entry, else \"\" for
   the default and the XML and xmlns namespaces for xml and xmlns, which
   no schema document need declare — until internal record of 2026-11-11 an ASSOC alone, so
   an enumeration member xml:lang had no value. NIL when the prefix is
   bound to nothing: such a literal has no value, and an enumeration
   member without a value matches nothing.
   spec:xsd-11-2#QName (implements) “The mapping from lexical space to value space for a particular QName ·literal· depends on the namespace bindings in scope where the literal occurs”"
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) literal))
         (colon (position #\: s))
         (prefix (if colon (subseq s 0 colon) ""))
         (local (if colon (subseq s (1+ colon)) s))
         (uri (cl-xml-vocabularies/dom::raw-namespace-uri-for-prefix prefix bindings)))
    (and uri (clark-name uri local))))

(defun facet-member-parser (base-type vocab)
  "The parser COMPILE-FACETS-FOR-TYPE compares enumeration members
   through, for a type restricting BASE-TYPE: the builtin ancestor's
   lexical parser, so members meet validated values in the value
   space — except for the QUALIFIED NAMES (xs:QName, xs:NOTATION and
   their restrictions), which have no lexical parser and whose members
   are QName literals written in the SCHEMA DOCUMENT's namespace
   context: those resolve through the document's bindings, captured
   here at build time, to Clark names. Until 2026-09-05 the members
   stayed raw strings, so `smokey:mp3' in the schema never equalled
   `one:mp3' in an instance bound to the same namespace, and the
   eval layer's cast reached a numeric parser instead (XSLT30TS
   notation set, 22 of 23).
   spec:xsd-11-2#NOTATION (implements) “only datatypes ·derived· from NOTATION by specifying a value for ·enumeration· can be used to validate literals”"
  (if (type-derived-from-qname-or-notation-p base-type)
      (let ((bindings (effective-bindings vocab)))
        (lambda (raw) (clark-name-of-literal raw bindings)))
      (let ((builtin (xsd-builtin-ancestor-local-name base-type)))
        (and builtin (xs-builtin-parser builtin)))))

(defun build-vocab-atomic-type (vocab-type vocab)
  "Construct an xsd-atomic-type for a :simple-atomic vocab-type.
   Resolves the base through resolve-base-to-canonical-type
   (chases user-defined intermediates per Step C bite 2).
   Returns NIL when the base doesn't resolve to a simple type.

   A restriction is tagged :simple-atomic by the walker whatever its
   base's variety; the base decides what is built. A LIST base yields a
   list type (arc 3) and, since 2026-09-06 (union-restriction), a UNION
   base yields a union type with the base's members and the
   restriction's own facets:
   spec:xsd-11-2#xr-defn (implements) “otherwise (that is, the {base type definition} is not ·anySimpleType·), the {member type definitions} of the {base type definition}”
   spec:xsd-11-2#defn-coss (implements) “If {variety} is union, then the applicable facets are pattern, enumeration, and assertions.”
   Until then the cond below had no union arm, so `<xs:restriction
   base='my:string-int-type'/>' built NOTHING, the type was cached as
   NIL, and an attribute declared of it had no type to be annotated
   with (XSLT30TS match-211: attribute(my:string-int-derived,
   my:string-int-type) never matched)."
  (let* ((base-ref (vocab-type-restriction-base-ref vocab-type))
         (raw-facets (extract-vocab-type-facets vocab-type))
         ;; the assertions facet's own share, kept apart from RAW-FACETS:
         ;; the facet chain keeps the most derived facet of a kind, and
         ;; every assertion on the chain holds (XSD-EFFECTIVE-ASSERTIONS)
         (assertions (extract-vocab-type-assertions vocab-type))
         ;; no base attribute: the inline <xs:simpleType> child IS the base
         (base-type (if base-ref
                        (resolve-base-to-canonical-type base-ref vocab)
                        (inline-restriction-base-type vocab-type vocab))))
    (cond
      ((typep base-type 'xsd-atomic-type)
       (make-instance 'xsd-atomic-type
                      :qname (make-qname (xsd-vocabulary-uri vocab)
                                         (xsd-vocab-type-name vocab-type))
                      :base base-type
                      :primitive (xsd-atomic-type-primitive base-type)
                      :facets raw-facets
                      :assertions assertions
                      :validators (compile-facets-for-type
                                   raw-facets
                                   ;; the builtin ancestor's parser, so
                                   ;; enumeration members are compared in
                                   ;; the value space the validated value
                                   ;; is parsed into
                                   (facet-member-parser base-type vocab))))
      ;; A restriction whose base is a LIST type is itself a list
      ;; type (arc 3, 2026-08-20): the walker tags variety by the
      ;; restriction child's own tag, so `<xs:restriction
      ;; base='s:listInt'><xs:length value='10'/>` arrived here as
      ;; :simple-atomic, found a non-atomic base, and answered NIL —
      ;; the whole type silently didn't exist (import-schema-033/034's
      ;; XTSE1520). The derived type inherits the base's item-type;
      ;; its facets constrain the ITEM COUNT (see the model class's
      ;; own comment).
      ((typep base-type 'xsd-list-type)
       (make-instance 'xsd-list-type
                      :qname (make-qname (xsd-vocabulary-uri vocab)
                                         (xsd-vocab-type-name vocab-type))
                      :base base-type
                      :item-type (xsd-list-type-item-type base-type)
                      :facets raw-facets
                      :assertions assertions
                      :validators (compile-facets-for-type raw-facets)))
      ;; A restriction whose base is a UNION is a union with the base's
      ;; member types (see the docstring). Its facets are lexical — no
      ;; parser: a pattern constrains the literal and an enumeration
      ;; member is compared as written — and the base chain carries
      ;; derives-from to the union (XPath 3.1 §2.5.5 condition 2).
      ((typep base-type 'xsd-union-type)
       (make-instance 'xsd-union-type
                      :qname (make-qname (xsd-vocabulary-uri vocab)
                                         (xsd-vocab-type-name vocab-type))
                      :base base-type
                      :member-types (xsd-union-type-member-types base-type)
                      :facets raw-facets
                      :assertions assertions
                      :validators (compile-facets-for-type raw-facets))))))

(defun inline-restriction-base-type (vocab-type vocab)
  "The base of a <xs:restriction> that carries NO base attribute: the
   inline <xs:simpleType> among its children, synthesised as an
   anonymous vocab type (the union-member idiom) and canonicalised.
   NIL when the restriction has neither — a schema error the walker
   reports elsewhere.
   spec:xsd-11-1#map.std.common (implements) “otherwise the type definition corresponding to the <simpleType> among the [children] of <restriction>”

   Until 2026-09-04 a base-less restriction resolved to NIL and the
   whole type silently did not exist. The schema-for-xslt's `modes'
   (xsl:template/@mode) is a union whose FIRST member is exactly this
   shape — a restriction (minLength 1) of an inline list of a union of
   EQName and #default/#unnamed — so the member vanished, the union
   kept only its `#all' enumeration, and every real mode name was
   `violates ENUMERATION' (XSLT30TS validation-0601; gap 97)."
  (let* ((body (xsd-vocab-type-body-element vocab-type))
         (restriction (and body (find-if (lambda (c) (xs-element-p c "restriction"))
                                         (schema-children body))))
         (inline (and restriction
                      (find-if (lambda (c) (xs-element-p c "simpleType"))
                               (schema-children restriction)))))
    (when inline
      (let* ((anon-name (synthesise-anonymous-simple-vocab-type
                         vocab inline (format nil "~A-base" (xsd-vocab-type-name vocab-type))))
             (anon-vt (gethash anon-name (xsd-vocabulary-simple-types vocab))))
        (and anon-vt (ensure-vocab-canonical-type anon-vt vocab))))))

(defun build-vocab-list-type (vocab-type vocab)
  "Construct an xsd-list-type for a :simple-list vocab-type.
   List declaration shape: <xs:list itemType='...'>. Returns NIL
   when the item-type can't be resolved or isn't atomic — list of
   list / list of union are out of scope."
  (let* ((body (xsd-vocab-type-body-element vocab-type))
         (list-elt (and body
                        (find-if (lambda (c) (xs-element-p c "list"))
                                 (schema-children body))))
         (item-type-ref (and list-elt (schema-attr list-elt "itemType")))
         ;; No itemType attribute: the inline <xs:simpleType> child of
         ;; <xs:list> IS the item type — the second base-less shape the
         ;; schema-for-xslt's `modes' type carries (its list's item is an
         ;; inline union of EQName and the #default/#unnamed keywords);
         ;; until 2026-09-04 it resolved to NIL and the list, and the
         ;; union member restricting it, vanished (gap 97).
         ;; spec:xsd-11-1#map.std.list (implements) “corresponding to the <simpleType> among the [children] of <list>, whichever is present”
         (inline-item (and list-elt (null item-type-ref)
                           (find-if (lambda (c) (xs-element-p c "simpleType"))
                                    (schema-children list-elt))))
         (item-type (if inline-item
                        (let* ((anon-name (synthesise-anonymous-simple-vocab-type
                                           vocab inline-item
                                           (format nil "~A-item" (xsd-vocab-type-name vocab-type))))
                               (anon-vt (gethash anon-name (xsd-vocabulary-simple-types vocab))))
                          (and anon-vt (ensure-vocab-canonical-type anon-vt vocab)))
                        (resolve-base-to-canonical-type item-type-ref vocab)))
         (any-simple (find-type *builtin-registry*
                                (xs-qname "anySimpleType"))))
    ;; XSD 1.1 Part 2 §4.1.2 (the list representation): the item type is `an atomic or
    ;; union simple type definition'. A list whose items are a union
    ;; (`methods', a list of xs:union `method' — XSLT30TS
    ;; import-schema-037/038) was refused here and never
    ;; canonicalised, so a type= naming it raised XTSE1520 (2026-09-03).
    (when (typep item-type '(or xsd-atomic-type xsd-union-type))
      (make-instance 'xsd-list-type
                     :qname (make-qname (xsd-vocabulary-uri vocab)
                                        (xsd-vocab-type-name vocab-type))
                     :base any-simple
                     :item-type item-type))))

(defun build-vocab-union-type (vocab-type vocab)
  "Construct an xsd-union-type for a :simple-union vocab-type.
   Two declaration shapes (combinable):
   - memberTypes attribute: space-separated QNames of named types.
   - inline <xs:simpleType> children: anonymous types declared
     directly inside <xs:union>. Each inline child synthesises
     into vocab.simple-types under __anon-<union-name>-<n>
     (collision-suffix because multiple anonymous members in the
     same union would clash on a single base name).

   Both attribute-form and inline-children-form members appear
   in the resulting union's member-types list, in document order
   (inline-after-attribute mirrors how a reader sees them).

   Returns NIL when no member types resolve at all."
  (let* ((body (xsd-vocab-type-body-element vocab-type))
         (union-elt (and body
                         (find-if (lambda (c) (xs-element-p c "union"))
                                  (schema-children body))))
         (member-attr (and union-elt
                           (schema-attr union-elt "memberTypes")))
         (member-refs (and member-attr (split-whitespace member-attr)))
         (named-members
           (loop for ref in member-refs
                 for resolved = (resolve-base-to-canonical-type ref vocab)
                 when resolved collect resolved))
         (inline-simple-bodies
           (and union-elt
                (loop for c in (schema-children union-elt)
                      when (xs-element-p c "simpleType") collect c)))
         (anonymous-members
           (loop with parent-name = (xsd-vocab-type-name vocab-type)
                 for body in inline-simple-bodies
                 for i from 1
                 for synth-base = (format nil "~A-member~D" parent-name i)
                 for anon-name = (synthesise-anonymous-simple-vocab-type
                                    vocab body synth-base)
                 for anon-vt = (gethash anon-name
                                        (xsd-vocabulary-simple-types vocab))
                 for canonical = (and anon-vt
                                      (ensure-vocab-canonical-type
                                        anon-vt vocab))
                 when canonical collect canonical))
         (member-types (append named-members anonymous-members))
         (any-simple (find-type *builtin-registry*
                                (xs-qname "anySimpleType"))))
    (when member-types
      (make-instance 'xsd-union-type
                     :qname (make-qname (xsd-vocabulary-uri vocab)
                                        (xsd-vocab-type-name vocab-type))
                     :base any-simple
                     :member-types member-types))))

(defun simple-content-restriction-type (type body vocab)
  "The {content type}'s simple type definition of the complex TYPE whose
   source declaration is BODY, when BODY is a <simpleContent><restriction>
   with facets (XSD 1.1 Part 1 §3.4.2.2 Mapping Rules for Complex Types
   with Simple Content): an atomic type restricting the BASE's content
   type — the base's own such type, else its base chain's
   (XSD-SIMPLE-CONTENT-TYPE) — by the restriction's facets, named as TYPE
   is for its complaints. NIL for an extension, a restriction with no
   facets, or a base whose content type is not atomic.

   Until 2026-10-08 nothing carried those facets: the validator checked
   the content against the base, so `<z:a xsi:type=\"z:positive-money-
   amount\">-1234</z:a>' was valid although positive-money-amount
   restricts money-amount by minInclusive 0 (QT3 qischema90631-err,
   XQDY0027)."
  (let* ((sc (find-if (lambda (c) (xs-element-p c "simpleContent")) (schema-children body)))
         (restriction (and sc (find-if (lambda (c) (xs-element-p c "restriction"))
                                       (schema-children sc))))
         (facets (and restriction
                      (restriction-raw-facets restriction (qname-local (xsd-type-qname type)))))
         ;; its xs:assertion children are facets of the content type too
         ;; (XSD 1.1 Part 2 §4.3.13.2; internal record of 2026-11-24)
         (assertions (and restriction (assertion-components restriction "assertion")))
         (base (xsd-type-base type))
         (base-content (and (or facets assertions)
                            (or (and (typep base 'xsd-complex-type)
                                     (xsd-complex-type-simple-content-type base))
                                (xsd-simple-content-type base)))))
    (when (typep base-content 'xsd-atomic-type)
      (make-instance 'xsd-atomic-type
                     :qname (xsd-type-qname type)
                     :base base-content
                     :primitive (xsd-atomic-type-primitive base-content)
                     :facets facets
                     :assertions assertions
                     :validators (compile-facets-for-type
                                  facets (facet-member-parser base-content vocab))))))

(defun build-vocab-complex-type-skeleton (vocab-type vocab)
  "Phase 1 of two-phase complex-type construction. Creates the
   xsd-complex-type with non-recursive slots populated (qname, base,
   content-type, derivation-method) but leaves content-model and
   attribute-uses empty for now. Returns the skeleton instance, or
   NIL when the body is missing.

   The skeleton is suitable for installation in the canonical-type
   cache before recursive children are resolved — enabling tie-the-
   knot construction for recursive markup types like CT_Tbl, CT_OMath,
   CT_RunTrackChange, etc."
  (let ((body (xsd-vocab-type-body-element vocab-type)))
    (unless body (return-from build-vocab-complex-type-skeleton nil))
    (multiple-value-bind (base-type derivation)
        (resolve-complex-base body vocab (xsd-vocab-type-base-ref vocab-type))
      (let ((type (make-instance 'xsd-complex-type
                                 :qname (make-qname (xsd-vocabulary-uri vocab)
                                                    (xsd-vocab-type-name vocab-type))
                                 :base (or base-type
                                           (find-type *builtin-registry*
                                                      (xs-qname "anyType")))
                                 :content-type (derived-content-type
                                                (detect-complex-content-type body)
                                                body base-type derivation)
                                 :derivation-method derivation)))
        (setf (slot-value type 'simple-content-type)
              (simple-content-restriction-type type body vocab))
        type))))

(defun populate-vocab-complex-type-slots (skeleton vocab-type vocab)
  "Phase 2 of two-phase complex-type construction. Populates the
   recursive slots (content-model, attribute-uses) on SKELETON.
   The skeleton must already be installed in the canonical-type
   cache so recursive references resolve to it.

   The slots hold the type's OWN (local) particles and attribute
   uses ONLY — a pinned contract (xsd-test's Employee/Car cases;
   defclass-emit and dom-to-clos both read `content-model` as `the
   local additions`, with -WITH-BASE variants for composition). An
   extension's EFFECTIVE model — SEQUENCE(base's, own's), XSD Part 1
   XSD 1.1 Part 1 §3.4.2 — is composed by the CONSUMER that needs it: the instance
   validator's effective-content-model / effective-attribute-uses
   (arc 3, 2026-08-21). The first arc-3 draft composed HERE and the
   gate's xsd-test caught the contract break within the hour —
   import-schema-101's missing-base-particles bug was real, but its
   fix belonged in the validator, not in the stored model."
  (let ((body (xsd-vocab-type-body-element vocab-type))
        ;; a type's content and attributes are no step of a derivation
        (*complex-types-in-derivation* '()))
    (when body
      (setf (slot-value skeleton 'content-model)
            (build-content-model body vocab))
      (setf (slot-value skeleton 'attribute-uses)
            (collect-attribute-uses body vocab))
      (setf (slot-value skeleton 'attribute-wildcard)
            (build-attribute-wildcard body vocab))
      ;; its own xs:assert children; the base's are composed by the
      ;; consumer, as the content model is (XSD-EFFECTIVE-ASSERTIONS)
      (setf (xsd-type-assertions skeleton)
            (complex-type-assertion-components body))
      (setf (slot-value skeleton 'prohibited-substitutions)
            (let ((own (schema-attr body "block")))
              (if own (parse-block-set own) (xsd-vocabulary-block-default vocab)))))))

(defun build-vocab-complex-type (vocab-type vocab)
  "Legacy single-phase entry point. Retained for any callers that
   reach in directly (rather than via ensure-vocab-canonical-type),
   though the recursive-reference safety only applies to the
   two-phase path used by ensure-vocab-canonical-type. Prefer the
   ensure path."
  (let ((skeleton (build-vocab-complex-type-skeleton vocab-type vocab)))
    (when skeleton
      (populate-vocab-complex-type-slots skeleton vocab-type vocab))
    skeleton))

;;; ===================================================================
;;; Complex-type structural decomposition
;;; ===================================================================

(defun schema-attr-true-p (elt name)
  "Is ELT's schema attribute NAME — an xs:boolean, as `mixed' is in the
   schema for schema documents — true? Read by the xs:boolean lexical
   mapping (XSD 1.1 Part 2 §3.3.2.2: booleanRep is `true', `false', `1'
   or `0'), its whitespace collapsed, so `mixed=\"1\"' is mixed. Until
   2026-10-09 only the literal `true' was: QT3's perverse.xsd says
   mixed=\"1\", and its p:mixed content was refused as text in an
   element-only type (K2-SeqDeepEqualFunc-39). An absent attribute is
   false."
  (let ((v (schema-attr elt name)))
    (and v (eq (parse-xsd-boolean (string-trim '(#\Space #\Tab #\Newline #\Return) v))
               :true))))

(defun explicit-content-particle-child (children)
  "The <all>, <choice>, <group> or <sequence> among CHILDREN that is a
   complex type's explicit content, or NIL when the explicit content is
   EMPTY — XSD 1.1 Part 1 §3.4.2.3.3 clause 2.1:

     `2.1.2 There is an <all> or <sequence> among the [children] with no
      [children] of its own excluding <annotation>; 2.1.3 There is among
      the [children] a <choice> element whose minOccurs [attribute] has
      the ·actual value· 0 and which has no [children] of its own except
      for <annotation>; 2.1.4 The <group>, <all>, <choice> or <sequence>
      element among the [children] has a maxOccurs [attribute] with an
      ·actual value· of 0; then empty'

   Until 2026-10-09 any compositor counted, so `<xs:sequence/>' made a
   type ELEMENT-ONLY where the spec makes it empty, and fn:deep-equal
   could not tell the two apart (QT3 K2-SeqDeepEqualFunc-38)."
  (let ((c (find-if #'explicit-content-child-p children)))
    (flet ((occurs (name) (let ((v (schema-attr c name)))
                            (and v (string-trim '(#\Space #\Tab #\Newline #\Return) v))))
           (no-particles-p ()
             (notany (lambda (k) (not (xs-element-p k "annotation"))) (schema-children c))))
      (cond ((null c) nil)
            ((equal (occurs "maxOccurs") "0") nil)
            ((and (or (xs-element-p c "sequence") (xs-element-p c "all")) (no-particles-p)) nil)
            ((and (xs-element-p c "choice") (equal (occurs "minOccurs") "0") (no-particles-p)) nil)
            (t c)))))

(defun detect-complex-content-type (body)
  "Determine the content-type keyword (:empty, :simple,
   :element-only, :mixed) for a complex-type body element."
  (let ((children (schema-children body)))
    (cond
      ((find-if (lambda (c) (xs-element-p c "simpleContent")) children)
       :simple)
      ((explicit-content-particle-child children)
       (if (schema-attr-true-p body "mixed")
           :mixed
           :element-only))
      ((find-if (lambda (c) (xs-element-p c "complexContent")) children)
       (let* ((cc (find-if (lambda (c) (xs-element-p c "complexContent"))
                           children))
              (deriv (find-if (lambda (c) (or (xs-element-p c "extension")
                                              (xs-element-p c "restriction")))
                              (schema-children cc)))
              (mixed (and cc (schema-attr-true-p cc "mixed")))
              (has-particle
                (and deriv
                     (explicit-content-particle-child (schema-children deriv)))))
         (cond
           ((and has-particle mixed) :mixed)
           (has-particle             :element-only)
           (t                        :empty))))
      (t :empty))))

(defun derived-content-type (explicit body base-type derivation)
  "The content type of a complex type with complex content whose
   EXPLICIT content is empty — XSD 1.1 Part 1 §3.4.2.3.3, Mapping
   Rules for Content Type Property of Complex Content, read from the
   REC (2012-04-05) and quoted:
   spec:xsd-11-1#dcl.ctd.ctcc.common (implements) “then {base type definition}.{content type}”

   3.1  `If the ·explicit content· is empty , then the appropriate case
        among the following: 3.1.1 If the ·effective mixed· is true,
        then A particle whose properties are as follows: … a model
        group whose {compositor} is sequence and whose {particles} is
        empty. 3.1.2 otherwise empty'
   4.1.1 (restriction) `If the ·effective content· is empty , then a
        Content Type as follows: {variety} empty'
   4.2.1 (extension) `If the {base type definition} is a simple type
        definition or is a complex type definition whose {content
        type}.{variety} = empty or simple, then a Content Type as per
        clause 4.1.1 and clause 4.1.2 above'
   4.2.2 (extension) `If the {base type definition} is a complex type
        definition whose {content type}.{variety} = element-only or
        mixed and the ·effective content· is empty, then {base type
        definition}.{content type}'

   So: a mixed derivation with nothing of its own is mixed (3.1.1 makes
   the effective content non-empty, and 4.1.2 / 4.2.3 then say mixed);
   an extension of an element-only or mixed base inherits the base's
   content type; everything else with empty effective content is
   empty. XSD 1.1 Part 1 became a tracked document 2026-09-04
   (specs/xmlschema11-1-rec.xml); the spec:xsd-11-1 citation above is
   checked by the citation guard against it, and this quote is no
   longer eye-checked against a retrieved copy outside the repo.

   DETECT-COMPLEX-CONTENT-TYPE reads the body alone, so until
   2026-09-04 every extension that added only attributes — 38 of the
   schema-for-xslt's complex types, xsl:copy among them — was EMPTY,
   and strict validation refused `element content in an empty type'
   for content the base type mandates (XSLT30TS validation-0501 …
   1002). Worse than the refusal: the empty door never reached the
   content model, so a REQUIRED base particle missing under such a
   type passed. EXPLICIT is the body-only answer; BASE-TYPE and
   DERIVATION are the skeleton's, resolved beside it. Gap 96 in
   test/engine-gaps.lisp holds the cells."
  (cond
    ((not (eq explicit :empty)) explicit)
    ((complex-body-mixed-p body) :mixed)
    ((and (eq derivation :extension) (typep base-type 'xsd-complex-type)
          (member (xsd-complex-type-content-type base-type) '(:element-only :mixed)))
     (xsd-complex-type-content-type base-type))
    (t :empty)))

(defun complex-body-mixed-p (body)
  "Is the effective mixed of a complexType body true — `mixed' on the
   complexType, or on its complexContent child (XSD 1.1 Part 1
   §3.4.2.3.3 clause 1:
   the complexContent's [attribute] wins when present)."
  (let ((cc (find-if (lambda (c) (xs-element-p c "complexContent"))
                     (schema-children body))))
    (if (and cc (schema-attr cc "mixed"))
        (schema-attr-true-p cc "mixed")
        (schema-attr-true-p body "mixed"))))

(defun resolve-complex-base (body vocab &optional base-override)
  "Return (values BASE-TYPE DERIVATION-METHOD) for a complex-type
   body. Defaults to (NIL :extension) when no wrapper is present.
   BASE-OVERRIDE, when given, replaces the body's `base=' — an
   <xs:redefine>d complex type derives from its hidden original
   (PROCESS-REDEFINE), which the parsed tree cannot say."
  (let* ((children (schema-children body))
         (sc (find-if (lambda (c) (xs-element-p c "simpleContent"))
                      children))
         (cc (find-if (lambda (c) (xs-element-p c "complexContent"))
                      children))
         (wrapper (or sc cc)))
    (if wrapper
        (let* ((deriv (find-if (lambda (c) (or (xs-element-p c "extension")
                                               (xs-element-p c "restriction")))
                               (schema-children wrapper)))
               (base-ref (or base-override (and deriv (schema-attr deriv "base"))))
               (method (cond ((null deriv) :extension)
                             ((xs-element-p deriv "extension") :extension)
                             ((xs-element-p deriv "restriction") :restriction)
                             (t :extension))))
          (values (and base-ref
                       (if deriv
                           (with-reference-bindings (deriv vocab)
                             (resolve-base-to-canonical-type base-ref vocab))
                           (resolve-base-to-canonical-type base-ref vocab)))
                  method))
        (values nil :extension))))

;;; ===================================================================
;;; Attribute uses — direct + attributeGroup ref splicing
;;; ===================================================================

(defun collect-attribute-uses (body vocab)
  "Walk BODY's structural children for direct xs:attribute
   declarations + xs:attributeGroup ref splicing. Returns a list
   of xsd-attribute-use objects. effective-attribute-scope
   descends into simpleContent/complexContent wrappers."
  (let ((scope-children (effective-attribute-scope body))
        (uses '()))
    (dolist (c scope-children)
      (cond
        ((xs-element-p c "attribute")
         (let ((built (with-reference-bindings (c vocab) (build-attribute-use c vocab))))
           (when built (push built uses))))
        ((xs-element-p c "attributeGroup")
         (let ((ref (schema-attr c "ref")))
           (when ref
             (dolist (spliced (with-reference-bindings (c vocab)
                                (splice-attribute-group-ref ref vocab)))
               (when spliced (push spliced uses))))))))
    (nreverse uses)))

(defun build-attribute-wildcard (body vocab)
  "BODY's complete wildcard as an xsd-wildcard, or NIL:
   XSD 1.1 Part 1 §3.6.2.2 (Common Rules for Attribute Wildcards) over the children
   EFFECTIVE-ATTRIBUTE-SCOPE gives (directly, or inside its simpleContent /
   complexContent derivation) — its own xs:anyAttribute, intersected with
   the {attribute wildcard} of every attribute group it references
   (%COMPLETE-ATTRIBUTE-WILDCARD). Until internal record of 2026-11-25 (decision of 2026-11-25) the
   body's own xs:anyAttribute alone, so a wildcard reached through an
   attribute group was not collected (ms wildZ013b, wildZ013c: `attribute
   is not declared'). The union with a base's wildcard under extension
   (XSD 1.1 Part 1 §3.4.2.5) is the consumer's, as the content model's is
   (EFFECTIVE-ATTRIBUTE-WILDCARD)."
  (%complete-attribute-wildcard (effective-attribute-scope body) vocab '()))

(defun %complete-attribute-wildcard (children vocab seen)
  "XSD 1.1 Part 1 §3.6.2.2's mapping over CHILDREN, an attribute group's or
   a complex type's attribute-bearing children in VOCAB: with L the local
   wildcard (an xs:anyAttribute among them) and W the non-absent {attribute
   wildcard}s of the attribute groups they reference, in document order —
   `If W is empty, then the local wildcard L'; else, L present, L's
   {process contents} and `the wildcard intersection of L.{namespace
   constraint} and of the {namespace constraint}s of all the wildcards in
   W'; else `The {process contents} of the first wildcard in W' and the
   intersection of theirs (XSD 1.1 Part 1 §3.10.6.4). A lone wildcard is
   the xs:anyAttribute as written (%ANY-ATTRIBUTE-WILDCARD); a composed one
   carries its constraint in the 1.1 form (%COMPOSED-WILDCARD). SEEN, the
   attribute groups being expanded, breaks a reference cycle as
   SPLICE-ATTRIBUTE-GROUP-REF does."
  (let* ((local-elt (find-if (lambda (c) (xs-element-p c "anyAttribute")) children))
         (local (and local-elt (%any-attribute-wildcard local-elt vocab)))
         (groups (loop for c in children
                       for ref = (and (xs-element-p c "attributeGroup") (schema-attr c "ref"))
                       for w = (and ref (with-reference-bindings (c vocab)
                                          (%referenced-attribute-group-wildcard ref vocab seen)))
                       when w collect w)))
    (if (null groups)
        local
        (let ((all (if local (cons local groups) groups)))
          (%composed-wildcard (reduce #'%constraint-intersection (mapcar #'%wildcard-constraint all))
                              (wildcard-process-contents (first all))
                              vocab)))))

(defun %referenced-attribute-group-wildcard (ref vocab seen)
  "The {attribute wildcard} of the attribute group REF (a QName string,
   resolved as SPLICE-ATTRIBUTE-GROUP-REF resolves it) names, or NIL: the
   group's own XSD 1.1 Part 1 §3.6.2.2 mapping over its body, read in the group's
   vocabulary and with its record's bindings, so a namespace constraint is
   relative to the document that DECLARED it. NIL for a group already in
   SEEN, or none."
  (multiple-value-bind (prefix local) (split-qname ref)
    (let* ((target-vocab (resolve-ref-target-vocab prefix vocab))
           (vocab-group (and target-vocab
                             (gethash local (xsd-vocabulary-attribute-groups target-vocab)))))
      (when (and vocab-group (not (member vocab-group seen :test #'eq)))
        (with-document-bindings (vocab-group)
          (%complete-attribute-wildcard (schema-children (xsd-vocab-group-body-element vocab-group))
                                        target-vocab
                                        (cons vocab-group seen)))))))

(defun %any-attribute-wildcard (elt vocab)
  "The xs:anyAttribute ELT as an xsd-wildcard: namespace and
   processContents as written (as for xs:any, BUILD-WILDCARD-PARTICLE),
   and VOCAB's target namespace, which ##other and ##targetNamespace are
   relative to."
  (let ((pc (schema-attr elt "processContents")))
    (make-instance 'xsd-wildcard
                   :namespace (or (schema-attr elt "namespace") "##any")
                   :process-contents (cond ((equal pc "lax") :lax)
                                           ((equal pc "skip") :skip)
                                           (t :strict))
                   :target-namespace (or (xsd-vocabulary-uri vocab) ""))))

(defun %wildcard-constraint (w)
  "W's {namespace constraint} in the XSD 1.1 form: (:ANY), (:ENUMERATION
   . URIS) or (:NOT . URIS), an absent namespace spelled \"\"
   (XSD 1.1 Part 1 §3.10.2.2, the mapping of the namespace attribute: ##any is any;
   ##other is not, of the targetNamespace and absent — absent alone when
   there is none; a list is an enumeration, ##targetNamespace and ##local
   read as the target namespace and absent). A composed wildcard
   (%COMPOSED-WILDCARD) holds the form already."
  (let ((namespace (wildcard-namespace w))
        (tns (or (wildcard-target-namespace w) "")))
    (cond ((consp namespace) namespace)
          ((equal namespace "##any") (list :any))
          ((equal namespace "##other")
           (if (equal tns "") (list :not "") (list :not tns "")))
          (t (cons :enumeration
                   (remove-duplicates
                    (mapcar (lambda (token)
                              (cond ((equal token "##targetNamespace") tns)
                                    ((equal token "##local") "")
                                    (t token)))
                            (split-whitespace namespace))
                    :test #'equal))))))

(defun %constraint-intersection (a b)
  "The wildcard intersection of the namespace constraints A and B
   (%WILDCARD-CONSTRAINT's form), XSD 1.1 Part 1 §3.10.6.4 (Attribute
   Wildcard Intersection): with any, the other (clause 2); two
   enumerations, the intersection of their namespaces (clause 3); two
   nots, the union (clause 4); a not S1 and an enumeration S2, the
   enumeration S2 minus S1 (clause 5)."
  (let ((sa (cdr a)) (sb (cdr b)))
    (cond ((eq (car a) :any) b)
          ((eq (car b) :any) a)
          ((and (eq (car a) :enumeration) (eq (car b) :enumeration))
           (cons :enumeration (intersection sa sb :test #'equal)))
          ((and (eq (car a) :not) (eq (car b) :not))
           (cons :not (union sa sb :test #'equal)))
          ((eq (car a) :not) (cons :enumeration (set-difference sb sa :test #'equal)))
          (t (cons :enumeration (set-difference sa sb :test #'equal))))))

(defun %constraint-union (a b)
  "The wildcard union of the namespace constraints A and B
   (%WILDCARD-CONSTRAINT's form), XSD 1.1 Part 1 §3.10.6.3 (Attribute
   Wildcard Union): with any, any (clause 2); two enumerations, the union of
   their namespaces (clause 3); two nots, any when their namespaces are
   disjoint, else the not of the intersection (clause 4); a not S1 and an
   enumeration S2, any when S1 minus S2 is empty, else the not of it
   (clause 5)."
  (let ((sa (cdr a)) (sb (cdr b)))
    (flet ((not-or-any (set) (if set (cons :not set) (list :any))))
      (cond ((or (eq (car a) :any) (eq (car b) :any)) (list :any))
            ((and (eq (car a) :enumeration) (eq (car b) :enumeration))
             (cons :enumeration (union sa sb :test #'equal)))
            ((and (eq (car a) :not) (eq (car b) :not))
             (not-or-any (intersection sa sb :test #'equal)))
            ((eq (car a) :not) (not-or-any (set-difference sa sb :test #'equal)))
            (t (not-or-any (set-difference sb sa :test #'equal)))))))

(defun %composed-wildcard (constraint process-contents vocab)
  "An xsd-wildcard of PROCESS-CONTENTS whose namespace is CONSTRAINT, a
   composed namespace constraint (%WILDCARD-CONSTRAINT's form): \"##any\"
   for any, else the form itself, which NAMESPACE-CONSTRAINT-ADMITS-P
   reads."
  (make-instance 'xsd-wildcard
                 :namespace (if (eq (car constraint) :any) "##any" constraint)
                 :process-contents process-contents
                 :target-namespace (or (xsd-vocabulary-uri vocab) "")))

(defun namespace-constraint-admits-p (constraint uri)
  "Does the composed namespace CONSTRAINT ((:ANY), (:ENUMERATION . URIS) or
   (:NOT . URIS), absent spelled \"\") allow URI (\"\" for none)?
   XSD 1.1 Part 1 §3.10.4.3 (Wildcard allows Namespace Name), clause 1: any; an
   enumeration holding it; a not that does not."
  (ecase (car constraint)
    (:any t)
    (:enumeration (and (member uri (cdr constraint) :test #'equal) t))
    (:not (not (member uri (cdr constraint) :test #'equal)))))

(defun attribute-wildcard-union (complete base)
  "XSD 1.1 Part 1 §3.4.2.5 clause 2.2.2.3: the wildcard of an extension
   whose complete wildcard COMPLETE and base wildcard BASE are both present
   — COMPLETE's {process contents}, and `the wildcard union of the
   {namespace constraint} of the complete wildcard and of the base
   wildcard' (%CONSTRAINT-UNION)."
  (let ((constraint (%constraint-union (%wildcard-constraint complete) (%wildcard-constraint base))))
    (make-instance 'xsd-wildcard
                   :namespace (if (eq (car constraint) :any) "##any" constraint)
                   :process-contents (wildcard-process-contents complete)
                   :target-namespace (wildcard-target-namespace complete))))

(defun splice-attribute-group-ref (ref vocab &optional seen)
  "Resolve REF (a QName string) to a vocab-group and return its
   contributed xsd-attribute-use list. Handles prefixed refs via
   vocab.prefix-bindings (bite 7.8).

   SEEN is the list of vocab-groups currently being expanded
   (mutually-recursive splice walk). When REF would re-enter a
   group already in SEEN, the splice short-circuits to NIL —
   silent cycle break. Cyclic attributeGroups are malformed
   per XSD; we degrade gracefully rather than blowing the
   stack."
  (multiple-value-bind (prefix local) (split-qname ref)
    (let* ((target-vocab (resolve-ref-target-vocab prefix vocab))
           (vocab-group (and target-vocab
                             (gethash local
                                      (xsd-vocabulary-attribute-groups
                                        target-vocab)))))
      (cond
        ((null vocab-group) nil)
        ((member vocab-group seen :test #'eq) nil)
        (t (with-document-bindings (vocab-group)
             (build-uses-from-attribute-group-body
              vocab-group target-vocab
              (cons vocab-group seen))))))))

(defun build-uses-from-attribute-group-body (vocab-group vocab &optional seen)
  "Walk VOCAB-GROUP's body-element building xsd-attribute-use
   objects from direct xs:attribute children. Nested xs:attribute-
   Group refs splice transitively. SEEN threads the cycle-detection
   set down through recursive splice-attribute-group-ref calls.

   Self-seeds VOCAB-GROUP into SEEN before recursing so the
   top-level seed call (populate-vocab-attribute-groups-into-
   registry, which always passes nil for SEEN) is also protected
   against direct or indirect self-cycles."
  (let ((body (xsd-vocab-group-body-element vocab-group))
        (uses '())
        (seen* (if (member vocab-group seen :test #'eq)
                   seen
                   (cons vocab-group seen))))
    (dolist (c (schema-children body))
      (cond
        ((xs-element-p c "attribute")
         (let ((built (with-reference-bindings (c vocab) (build-attribute-use c vocab))))
           (when built (push built uses))))
        ((xs-element-p c "attributeGroup")
         (let ((nested-ref (schema-attr c "ref")))
           (when nested-ref
             (dolist (spliced (with-reference-bindings (c vocab)
                                (splice-attribute-group-ref
                                 nested-ref vocab seen*)))
               (when spliced (push spliced uses))))))))
    (nreverse uses)))

(defun effective-attribute-scope (body)
  "Return the list of children that hold direct xs:attribute
   declarations for BODY. Reused by build-content-model for the
   compositor lookup — both attribute and content-model concerns
   share the same wrapper-aware scope walk."
  (let* ((kids (schema-children body))
         (wrapper (find-if (lambda (c) (or (xs-element-p c "simpleContent")
                                           (xs-element-p c "complexContent")))
                           kids)))
    (if wrapper
        (let ((deriv (find-if (lambda (c) (or (xs-element-p c "extension")
                                              (xs-element-p c "restriction")))
                              (schema-children wrapper))))
          (and deriv (schema-children deriv)))
        kids)))

(defun build-attribute-use (attr-elt vocab)
  "Build an xsd-attribute-use from an <xs:attribute> element.
   Three declaration shapes (plus inline-simple variant):
   - name='X' type='Y': local attribute decl with type-ref.
   - name='X' with inline <xs:simpleType> body (no type-ref):
     synthesises an anonymous simple-type into vocab.simple-types
     and wires it as the attribute's type. Parallel to bite 7.6's
     element-decl handling.
   - ref='X': reference to a top-level attribute decl. Resolves
     prefix via vocab.prefix-bindings, mirrors as fresh decl.
   - Neither name nor ref: malformed; returns NIL silently.

   `use' is read at every shape: \"required\" → REQUIRED-P, and since
   2026-09-06 \"prohibited\" → PROHIBITED-P (XSD 1.0 Part 1 §3.4.2
   {attribute uses} clause 3.2 — a removal of the base's use of that
   name in a restriction, which EFFECTIVE-ATTRIBUTE-USES applies; the
   use is built with whatever type the shape resolves so its NAME can
   be matched, and is never itself a member of the effective set)."
  (let* ((name (schema-attr attr-elt "name"))
         (ref  (schema-attr attr-elt "ref"))
         (type-ref (schema-attr attr-elt "type"))
         (use (schema-attr attr-elt "use"))
         (required (equal use "required"))
         (prohibited (equal use "prohibited"))
         (default (schema-attr attr-elt "default"))
         (fixed (schema-attr attr-elt "fixed"))
         (inline-simple
           (and name (null type-ref)
                (find-if (lambda (c) (xs-element-p c "simpleType"))
                         (schema-children attr-elt)))))
    (cond
      (inline-simple
       (let* ((anon-name (synthesise-anonymous-simple-vocab-type
                           vocab inline-simple name))
              (anon-vt (gethash anon-name
                                (xsd-vocabulary-simple-types vocab)))
              (canonical (and anon-vt
                              (ensure-vocab-canonical-type anon-vt vocab)))
              (decl (make-instance 'xsd-attribute-decl
                                   :qname (make-qname
                                            (local-decl-namespace
                                              attr-elt vocab :attribute)
                                            name)
                                   :type canonical
                                   :scope :local)))
         (make-instance 'xsd-attribute-use
                        :decl decl
                        :required-p required
                        :prohibited-p prohibited
                        :default default
                        :fixed fixed)))
      (name
       (let* ((type (and type-ref
                         (resolve-base-to-canonical-type type-ref vocab)))
              (decl (make-instance 'xsd-attribute-decl
                                   :qname (make-qname
                                            (local-decl-namespace
                                              attr-elt vocab :attribute)
                                            name)
                                   :type type
                                   :scope :local)))
         (make-instance 'xsd-attribute-use
                        :decl decl
                        :required-p required
                        :prohibited-p prohibited
                        :default default
                        :fixed fixed)))
      (ref
       (multiple-value-bind (prefix local) (split-qname ref)
         (let* ((target-vocab (resolve-ref-target-vocab prefix vocab))
                (vocab-attr (and target-vocab
                                 (gethash local
                                          (xsd-vocabulary-attributes
                                            target-vocab)))))
           (when vocab-attr
             (let* ((tref (xsd-vocab-attribute-type-ref vocab-attr))
                    (type (and tref
                               (with-document-bindings (vocab-attr)
                                 (resolve-base-to-canonical-type
                                   tref target-vocab))))
                    (decl (make-instance 'xsd-attribute-decl
                                         :qname (make-qname
                                                  (xsd-vocabulary-uri target-vocab)
                                                  local)
                                         :type type
                                         :scope :global
                                         ;; its own {value constraint}, the
                                         ;; effective one of a use that gives
                                         ;; none (internal record of 2026-12-04)
                                         :default (xsd-vocab-attribute-default vocab-attr)
                                         :fixed (xsd-vocab-attribute-fixed vocab-attr))))
               (make-instance 'xsd-attribute-use
                              :decl decl
                              :required-p required
                              :prohibited-p prohibited
                              :default default
                              :fixed fixed
                              ;; The document's own prefix, kept for
                              ;; namespace fixup of a DEFAULTED use
                              ;; (see the slot).
                              :ref-prefix prefix)))))))))

;;; ===================================================================
;;; Anonymous-type synthesis (inline complexType bodies)
;;; ===================================================================

(defun %existing-anonymous-type-name (body-element table)
  "The synthetic name TABLE (a vocabulary's simple- or complex-types)
   already holds for BODY-ELEMENT, or NIL: the SAME node by EQ, or —
   the same schema file walked AGAIN into the namespace's vocabulary,
   which parses afresh — a node at the same document path in a tree
   with the same base URI. What makes a second walk (the test
   environment importing gedSchema.xsd, then the stylesheet importing
   it) name each anonymous type as the first did, instead of minting
   `__anon-X-2' beside `__anon-X' for one body: the element
   declarations were rebuilt against the second name while nodes
   validated under the first kept it, and schema-element(IndividualRec)
   over a strictly validated GEDCOM answered false to derives-from(AT,
   ET) (XSLT30TS validation-0202, 2026-09-06). Two distinct elements
   sharing a local name in one file sit at different paths and are
   still told apart."
  ;; Only a tree that KNOWS its file (a non-NIL base URI — WALK-XSD-FILE
  ;; parses with one) can be the same place as another parse of it; an
  ;; in-memory schema form has none, and two of those merged into one
  ;; namespace's vocabulary put unrelated bodies at equal paths (the
  ;; gate's xsd-test and gap 89/90/91 fixtures, measured 2026-09-06:
  ;; eight and thirteen cells red on exactly that).
  ;; The identity is SAME-SCHEMA-PLACE-P's, which REGISTER-TOP-LEVEL-TYPE
  ;; asks too for named types (2026-10-08: one predicate, two askers).
  (loop for name being the hash-keys of table using (hash-value vt)
        for existing = (xsd-vocab-type-body-element vt)
        when (and existing (same-schema-place-p existing body-element))
          return name))

(defun synthesise-anonymous-simple-vocab-type (vocab body-element local-name)
  "Create an xsd-vocab-type for an inline anonymous <xs:simpleType>
   body, register it in VOCAB.simple-types under a unique
   synthetic name, and return that name as a string. Synthetic
   pattern: `__anon-<local-name>` for the first occurrence,
   `__anon-<local-name>-<n>` for subsequent collisions.

   Variety determined by the body's restriction/list/union child
   (parallel to process-simple-type's logic). Used by
   process-top-level-element, process-top-level-attribute,
   build-element-decl, and build-attribute-use when an inline
   xs:simpleType body appears without a declared type-ref."
  ;; The same body again (a cached vocabulary's second finish) keeps
  ;; its name — see the complex twin below for the measured case.
  (let ((existing (%existing-anonymous-type-name
                    body-element (xsd-vocabulary-simple-types vocab))))
    (when existing (return-from synthesise-anonymous-simple-vocab-type existing)))
  (let* ((base (format nil "__anon-~A" local-name))
         (unique-name
           (if (gethash base (xsd-vocabulary-simple-types vocab))
               (loop for i from 2
                     for candidate = (format nil "~A-~D" base i)
                     when (null (gethash candidate
                                         (xsd-vocabulary-simple-types vocab)))
                       return candidate)
               base))
         (variety-elt
           (find-if (lambda (c)
                      (or (xs-element-p c "restriction")
                          (xs-element-p c "list")
                          (xs-element-p c "union")))
                    (schema-children body-element)))
         (variety (cond ((null variety-elt) nil)
                        ((xs-element-p variety-elt "restriction")
                         :simple-atomic)
                        ((xs-element-p variety-elt "list") :simple-list)
                        ((xs-element-p variety-elt "union") :simple-union)))
         (base-ref (and (eq variety :simple-atomic)
                        variety-elt
                        (schema-attr variety-elt "base"))))
    (setf (gethash unique-name (xsd-vocabulary-simple-types vocab))
          (make-xsd-vocab-type
            :name unique-name
            :bindings (reference-bindings (or variety-elt body-element) vocab)
            :symbol nil
            :variety variety
            :base-ref base-ref
            :body-element body-element))
    unique-name))

(defun synthesise-anonymous-complex-vocab-type (vocab body-element local-name)
  "Create an xsd-vocab-type for an inline anonymous <xs:complexType>
   body, register it in VOCAB.complex-types under a unique
   synthetic name, and return that name as a string. Synthetic
   pattern: `__anon-<local-name>` for the first occurrence,
   `__anon-<local-name>-<n>` for subsequent collisions.

   Used by both process-top-level-element (top-level anonymous
   complex types — bite 7.5) and build-element-decl (recursive
   inline types in content models — bite 7.6)."
  ;; The SAME body seen again — the walk cache handed this vocabulary
  ;; back for a second finish (the test environment's import, then the
  ;; stylesheet's) — answers the name it already has. Minting
  ;; `__anon-IndividualRec-2' for it rebuilt the element declaration
  ;; against a name no validated node carried, and schema-element
  ;; (IndividualRec) over a strictly validated source answered false
  ;; the moment derives-from(AT, ET) was asked (XSLT30TS
  ;; validation-0202, 2026-09-06). Two DIFFERENT bodies sharing a
  ;; local name still take `-2', `-3', … as before.
  (let ((existing (%existing-anonymous-type-name
                    body-element (xsd-vocabulary-complex-types vocab))))
    (when existing (return-from synthesise-anonymous-complex-vocab-type existing)))
  (let* ((base (format nil "__anon-~A" local-name))
         (unique-name
           (if (gethash base (xsd-vocabulary-complex-types vocab))
               (loop for i from 2
                     for candidate = (format nil "~A-~D" base i)
                     when (null (gethash candidate
                                         (xsd-vocabulary-complex-types vocab)))
                       return candidate)
               base)))
    (setf (gethash unique-name (xsd-vocabulary-complex-types vocab))
          (make-xsd-vocab-type
            :name unique-name
            :bindings (reference-bindings body-element vocab)
            :symbol nil
            :variety :complex
            :body-element body-element))
    unique-name))

;;; ===================================================================
;;; Content-model parsing — particles, model-groups, element-decls
;;; ===================================================================

(defun explicit-content-child-p (c)
  "Is C the particle child a complexType body (or its complexContent
   extension/restriction) may carry? XSD 1.1 Part 1 §3.4.2's content
   is `(group | all | choice | sequence)?' — FOUR alternatives, and
   XSD 1.1 Part 1 §3.4.2.3.3's explicit content (clause 2.2) is `the particle
   corresponding to the <all>, <choice>, <group> or <sequence> among
   the [children]'. Until 2026-09-04 the three compositors were
   the only ones looked for, so a complexType whose whole content is
   a group reference built NO content model and strict validation
   refused everything but empty content: 169 such complexTypes across
   24 XSLT30TS schemas (schema-for-xslt20/30, XMLSchema.xsd, the
   DocBook slides set)."
  (or (xs-element-p c "sequence")
      (xs-element-p c "choice")
      (xs-element-p c "all")
      (xs-element-p c "group")))

(defvar *model-groups-in-construction* '()
  "The top-level model group definitions whose bodies BUILD-GROUP-REF-
   PARTICLE is building, innermost first, each (VOCAB-GROUP . EXPANDED-NAME):
   a reference to one of them is a group among its own particles, XSD 1.1
   Part 1 §3.8.6.1 (Model Group Correct) clause 2, `There are no circular
   groups', refused before its body is built again (%BUILD-GROUP-BODY).
   BUILD-CONTENT-MODEL binds it empty: a type's content is not among the
   particles of the group an element of that type sits in, so recursion
   through an element's type (ms particlesZ010) is no cycle. Until internal record of 2026-11-25
   (decision of 2026-11-25) there was no note, and a circular group recursed until
   the control stack was exhausted.")

(defun build-content-model (body vocab)
  "Find the explicit-content particle child (xs:sequence / xs:choice /
   xs:all / xs:group ref — EXPLICIT-CONTENT-CHILD-P) in BODY and build
   the xsd-particle for it. Returns NIL when there is none. No group is
   being built inside it (*MODEL-GROUPS-IN-CONSTRUCTION*): a type's content
   is not the particles of a group an element of the type sits in."
  (let* ((scope (effective-attribute-scope body))
         (particle-elt (find-if #'explicit-content-child-p scope))
         (*model-groups-in-construction* '()))
    (and particle-elt
         (build-particle-for-element particle-elt vocab))))

(defun build-particle-for-element (elt vocab)
  "Build an xsd-particle for a particle-position element. Handles
   xs:sequence / xs:choice / xs:all (compositor → model-group),
   xs:element with name (local element decl), xs:element with
   ref (reference to a top-level vocab-element), xs:group with
   ref (reference to a top-level group decl), and xs:any
   (wildcard). Returns NIL for unhandled kinds."
  (cond
    ((or (xs-element-p elt "sequence")
         (xs-element-p elt "choice")
         (xs-element-p elt "all"))
     (make-instance 'xsd-particle
                    :term (build-model-group elt vocab)
                    :min-occurs (parse-occurs (schema-attr elt "minOccurs") 1)
                    :max-occurs (parse-occurs (schema-attr elt "maxOccurs") 1)))
    ((xs-element-p elt "element")
     ;; its ref= or type= as XSD reads a QName written on ELT (decision of 2026-11-24)
     (let ((decl (with-reference-bindings (elt vocab) (build-element-decl elt vocab))))
       (and decl
            (make-instance 'xsd-particle
                           :term decl
                           :min-occurs (parse-occurs (schema-attr elt "minOccurs") 1)
                           :max-occurs (parse-occurs (schema-attr elt "maxOccurs") 1)))))
    ((xs-element-p elt "group")
     (with-reference-bindings (elt vocab) (build-group-ref-particle elt vocab)))
    ((xs-element-p elt "any")
     (build-wildcard-particle elt))
    (t nil)))

(defun build-wildcard-particle (elt)
  "Build an xsd-particle whose term is an xsd-wildcard for an
   <xs:any …/> appearance. Reads namespace and processContents
   attributes from ELT; defaults to spec defaults (\"##any\" and
   :strict). Occurrence bounds come from minOccurs/maxOccurs at
   the xs:any element itself."
  (let ((namespace (or (schema-attr elt "namespace") "##any"))
        (pc-raw (schema-attr elt "processContents"))
        (annotation (extract-annotation-text elt)))
    (let ((process-contents
            (cond
              ((null pc-raw) :strict)
              ((equal pc-raw "strict") :strict)
              ((equal pc-raw "lax") :lax)
              ((equal pc-raw "skip") :skip)
              (t :strict))))
      (make-instance 'xsd-particle
                     :term (make-instance 'xsd-wildcard
                                          :namespace namespace
                                          :process-contents process-contents
                                          :annotation annotation)
                     :min-occurs (parse-occurs (schema-attr elt "minOccurs") 1)
                     :max-occurs (parse-occurs (schema-attr elt "maxOccurs") 1)))))

(defun build-group-ref-particle (elt vocab)
  "Build an xsd-particle for an <xs:group ref='...'/> appearance.
   The ref's local-name resolves to a vocab-group (kind=:group)
   in vocab.groups (same- or cross-namespace via prefix-bindings).
   The resolved group's body is walked into a fresh model-group;
   the particle's occurrence bounds come from the REF site
   (overriding the decl's defaults — XSD spec: ref-site
   occurrence wins).

   Returns NIL when the named group can't be resolved (unknown
   group, prefix not bound, or imported vocab not walked).

   Mirror semantics (parallel to build-element-decl's ref handling):
   each ref site builds a fresh model-group from the resolved
   group's body, rather than EQ-sharing one cached instance.
   Walker.lisp's old behaviour shared by EQ; the migration to
   walk-xsd-form swapped that for mirror at bite 9b. A group among its own
   particles is refused before its body is built again
   (%BUILD-GROUP-BODY; XSD 1.1 Part 1 §3.8.6.1 clause 2, internal record of 2026-11-25)."
  (let ((ref (schema-attr elt "ref")))
    (when ref
      (multiple-value-bind (prefix local) (split-qname ref)
        (let* ((target-vocab (resolve-ref-target-vocab prefix vocab))
               (vocab-group (and target-vocab
                                 (gethash local
                                          (xsd-vocabulary-groups
                                            target-vocab))))
               (body (and vocab-group
                          (xsd-vocab-group-body-element vocab-group)))
               (compositor-elt
                 (and body
                      (find-if (lambda (c)
                                 (or (xs-element-p c "sequence")
                                     (xs-element-p c "choice")
                                     (xs-element-p c "all")))
                               (schema-children body)))))
          (when compositor-elt
            (make-instance 'xsd-particle
                           :term (%build-group-body vocab-group local compositor-elt target-vocab)
                           :min-occurs (parse-occurs
                                         (schema-attr elt "minOccurs") 1)
                           :max-occurs (parse-occurs
                                         (schema-attr elt "maxOccurs") 1))))))))

(defun %build-group-body (vocab-group local compositor-elt target-vocab)
  "The model group COMPOSITOR-ELT, the body of the top-level group
   VOCAB-GROUP named LOCAL in TARGET-VOCAB, built with VOCAB-GROUP noted as
   in construction (*MODEL-GROUPS-IN-CONSTRUCTION*). A group already noted
   is refused before its body is built again: XSD 1.1 Part 1 §3.8.6.1
   (Model Group Correct) clause 2, `within the {particles} of a group there
   is no particle at any depth whose {term} is the group itself' —
   CIRCULAR-SCHEMA-COMPONENT, naming the cycle from the group to itself."
  (let* ((name (format nil "{~a}~a" (xsd-vocabulary-uri target-vocab) local))
         (stack *model-groups-in-construction*)
         (inside (member vocab-group stack :key #'car)))
    (when inside
      (error 'circular-schema-component
             :kind "model group definition"
             :names (append (reverse (mapcar #'cdr (ldiff stack (cdr inside)))) (list name))
             :clause "XSD 1.1 Part 1 §3.8.6.1, Model Group Correct, clause 2: `There are no circular groups'"))
    (let ((*model-groups-in-construction* (acons vocab-group name stack)))
      (with-document-bindings (vocab-group)
        (build-model-group compositor-elt target-vocab)))))

(defun build-model-group (elt vocab)
  "Build an xsd-model-group from xs:sequence / xs:choice / xs:all."
  (let ((compositor (cond ((xs-element-p elt "sequence") :sequence)
                          ((xs-element-p elt "choice")   :choice)
                          ((xs-element-p elt "all")      :all))))
    (make-instance 'xsd-model-group
                   :compositor compositor
                   :particles (loop for c in (schema-children elt)
                                    for p = (build-particle-for-element c vocab)
                                    when p collect p))))

(defun local-decl-namespace (elt vocab kind)
  "The namespace URI a LOCAL element/attribute declaration's name
   lives in — \"\" (no namespace) or VOCAB's target namespace,
   decided the way XSD actually decides it (arc 3, 2026-08-20):
   a per-declaration form= attribute wins; otherwise the schema
   root's elementFormDefault / attributeFormDefault (KIND :element
   or :attribute); and the spec DEFAULT for both is unqualified.
   Every caller used to qualify unconditionally — wrong for any
   schema that leaves the defaults alone, and the reason a
   form=\"unqualified\" attribute inside an attributeFormDefault=
   \"qualified\" schema (import-schema-051/056's zip) reported both
   'not declared' and 'required missing' at once."
  (let ((form (schema-attr elt "form")))
    (if (cond
          ((equal form "qualified") t)
          ((equal form "unqualified") nil)
          (t (eq (ecase kind
                   (:element (xsd-vocabulary-element-form-default vocab))
                   (:attribute (xsd-vocabulary-attribute-form-default vocab)))
                 :qualified)))
        (xsd-vocabulary-uri vocab)
        "")))

(defun anytype-canonical ()
  "xs:anyType from the builtin registry — the type XSD gives every
   element declaration that names none (arc 3). The validator's
   anyType arm accepts any content laxly; annotating with it is
   what makes `instance of element(*, xs:anyType)` answer honestly."
  (find-type *builtin-registry* (xs-qname "anyType")))

(defun build-element-decl (elt vocab)
  "Build an xsd-element-decl from an <xs:element> particle child.
   Three declaration shapes:
   - name='X' [type='Y' …]: a local element decl with type-ref.
   - name='X' with inline <xs:complexType> body (no type-ref):
     synthesises the anonymous type, recursively canonicalises
     it, wires the resulting xsd-complex-type to :type slot.
   - ref='X': reference to a top-level element decl; mirrors as
     fresh decl. Cross-namespace via vocab.prefix-bindings."
  (let* ((name (schema-attr elt "name"))
         (ref  (schema-attr elt "ref"))
         (type-ref (schema-attr elt "type"))
         (default  (schema-attr elt "default"))
         (fixed    (schema-attr elt "fixed"))
         (nillable (equal (schema-attr elt "nillable") "true"))
         (inline-complex
           (and name (null type-ref)
                (find-if (lambda (c) (xs-element-p c "complexType"))
                         (schema-children elt))))
         (inline-simple
           (and name (null type-ref) (null inline-complex)
                (find-if (lambda (c) (xs-element-p c "simpleType"))
                         (schema-children elt)))))
    (cond
      (inline-complex
       (let* ((anon-name (synthesise-anonymous-complex-vocab-type
                           vocab inline-complex name))
              (anon-vt (gethash anon-name
                                (xsd-vocabulary-complex-types vocab)))
              (canonical (and anon-vt
                              (ensure-vocab-canonical-type anon-vt vocab))))
         (make-instance 'xsd-element-decl
                        :qname (make-qname (local-decl-namespace elt vocab :element) name)
                        :type canonical
                        :default default
                        :fixed fixed
                        :nillable nillable
                        :identity-constraints (element-identity-constraints elt vocab)
                        :scope :local)))
      (inline-simple
       (let* ((anon-name (synthesise-anonymous-simple-vocab-type
                           vocab inline-simple name))
              (anon-vt (gethash anon-name
                                (xsd-vocabulary-simple-types vocab)))
              (canonical (and anon-vt
                              (ensure-vocab-canonical-type anon-vt vocab))))
         (make-instance 'xsd-element-decl
                        :qname (make-qname (local-decl-namespace elt vocab :element) name)
                        :type canonical
                        :default default
                        :fixed fixed
                        :nillable nillable
                        :identity-constraints (element-identity-constraints elt vocab)
                        :scope :local)))
      (name
       (make-instance 'xsd-element-decl
                      :qname (make-qname (local-decl-namespace elt vocab :element) name)
                      ;; No type=, no inline body -> xs:anyType, per
                      ;; the XSD default (arc 3). A type-ref that FAILS
                      ;; to resolve stays NIL: that is a broken schema,
                      ;; and the validator's honest complaint stands.
                      :type (if type-ref
                                (resolve-base-to-canonical-type type-ref vocab)
                                (anytype-canonical))
                      :default default
                      :fixed fixed
                      :nillable nillable
                      ;; A local declaration's xs:alternative children
                      ;; (XSD 1.1), parsed here since the walker never
                      ;; sees local elements.
                      :type-alternatives
                        (resolve-type-alternatives
                         (parse-type-alternatives elt vocab name) vocab)
                      :identity-constraints (element-identity-constraints elt vocab)
                      :scope :local))
      (ref
       (multiple-value-bind (prefix local) (split-qname ref)
         (let* ((target-vocab (resolve-ref-target-vocab prefix vocab))
                (vocab-elt (and target-vocab
                                (gethash local
                                         (xsd-vocabulary-elements
                                           target-vocab)))))
           (when vocab-elt
             (let ((tref (xsd-vocab-element-type-ref vocab-elt)))
               (make-instance 'xsd-element-decl
                              :qname (make-qname
                                       (xsd-vocabulary-uri target-vocab)
                                       local)
                              :type (if tref
                                        (with-document-bindings (vocab-elt)
                                          (resolve-base-to-canonical-type
                                            tref target-vocab))
                                        (anytype-canonical))
                              :default (xsd-vocab-element-default vocab-elt)
                              :fixed   (xsd-vocab-element-fixed   vocab-elt)
                              :nillable (xsd-vocab-element-nillable vocab-elt)
                              ;; …and its {abstract} and {disallowed
                              ;; substitutions} (internal record of 2026-12-01 F-ref: the copy
                              ;; took neither, so an abstract element, or an
                              ;; xsi:type its block= forbids, validated
                              ;; through a ref). XSD 1.1 Part 1 §3.3.1
                              ;; @Element_Declaration_details: “Element
                              ;; declarations for which {abstract} is true can
                              ;; appear in content models only when
                              ;; substitution is allowed; such declarations
                              ;; must not themselves ever be used to
                              ;; ·validate· element content.” — XSD 1.1 Part 1
                              ;; §3.3.4.3 cvc-elt clauses 2 and 4.3
                              :abstract (xsd-vocab-element-abstract vocab-elt)
                              :block (xsd-vocab-element-block vocab-elt)
                              ;; the referenced declaration's own identity
                              ;; constraints (2026-10-14: a ref dropped them)
                              :identity-constraints
                                (xsd-vocab-element-identity-constraints vocab-elt)
                              :type-alternatives
                                (with-document-bindings (vocab-elt)
                                  (resolve-type-alternatives
                                   (xsd-vocab-element-type-alternatives vocab-elt)
                                   target-vocab))
                              :scope :global)))))))))

;;; ===================================================================
;;; Type-ref resolution — utilities for canonical resolution
;;; ===================================================================

(defun resolve-ref-target-vocab (prefix vocab)
  "Resolve PREFIX (a string, possibly NIL for unprefixed refs) to
   the target xsd-vocabulary. Prefix lookup goes through the
   EFFECTIVE-BINDINGS — the document in hand, else VOCAB's merged
   table — to find the bound URI, then find-vocabulary on
   the global *xsd-vocabulary-registry*. Returns VOCAB itself for
   unprefixed refs (the same-namespace case). Returns NIL when the
   prefix isn't bound or the bound URI's vocab hasn't been walked."
  (let ((uri (or (cdr (assoc (or prefix "")
                             (effective-bindings vocab)
                             :test #'equal))
                 ;; Namespaces in XML §3: `The prefix xml is by
                 ;; definition bound to the namespace name
                 ;; http://www.w3.org/XML/1998/namespace' — no
                 ;; declaration is needed, so none may be found.
                 (and (equal prefix "xml") +xml-namespace-uri+))))
    (cond
      ;; A declared binding decides it, prefixed or default alike —
      ;; an unprefixed ref in a schema whose default namespace is
      ;; some OTHER namespace does not mean "this vocabulary".
      ;; …and when it names VOCAB's own namespace the target is VOCAB,
      ;; the vocabulary in hand, not whatever FIND-VOCABULARY holds for
      ;; that namespace where the question happens to be asked. A
      ;; substitution group's head is resolved when an instance is
      ;; validated (%SG-BUILD-INDEX), long after the walk and possibly
      ;; outside the scope it was made in: until 2026-10-11 a schema
      ;; walked into a scope validated its own substitution groups only
      ;; while that scope was bound, or while the image registry held
      ;; SOME vocabulary for the namespace (`element spec is not
      ;; permitted by the content model', XSLT30TS catalog-001, -005,
      ;; once the driver stopped leaving its schemas in the registry).
      ((equal uri (xsd-vocabulary-uri vocab)) vocab)
      (uri (find-vocabulary uri))
      ;; Nothing bound: unprefixed keeps the historical
      ;; same-vocabulary reading (the chameleon / no-default case);
      ;; a prefix bound nowhere resolves to nothing.
      ((null prefix) vocab)
      (t nil))))

(defun parse-occurs (s default)
  "Parse a minOccurs / maxOccurs attribute value. NIL or absent →
   DEFAULT (1 for both per the XSD spec). 'unbounded' → :unbounded.
   Otherwise parse as a non-negative integer."
  (cond
    ((null s) default)
    ((equal s "unbounded") :unbounded)
    (t (parse-integer s))))

(defun split-whitespace (s)
  "Split S on runs of whitespace, returning a list of non-empty
   substrings. Used for xs:union memberTypes (space-separated
   QNames) and other whitespace-separated XSD attribute lists."
  (loop with len = (length s)
        with start = 0
        with parts = '()
        for i from 0 to len
        for at-end-p = (= i len)
        for ch = (and (not at-end-p) (char s i))
        when (or at-end-p
                 (member ch '(#\Space #\Tab #\Newline #\Return)))
          do (when (> i start)
               (push (subseq s start i) parts))
             (setf start (1+ i))
        finally (return (nreverse parts))))

(defun resolve-base-to-canonical-type (type-ref vocab)
  "Resolve TYPE-REF (a QName string) to a canonical xsd-type
   instance (any subclass — atomic, list, union, or complex),
   chasing through user-defined intermediate types until the
   chain bottoms out at an xs: builtin in *builtin-registry*.

   Three cases:
   - xs:-prefixed → direct lookup in *builtin-registry*.
   - Otherwise-prefixed → resolve prefix via vocab.prefix-bindings
     to find target vocab; look up in target's simple-types or
     complex-types.
   - Unprefixed → look up in current vocab's simple-types or
     complex-types.

   Both unprefixed and prefixed paths consult simple-types AND
   complex-types because element type-refs may point at either.
   Atomic-only callers filter by typep at their call site.

   Returns NIL when the chain breaks."
  (cond
    ((null type-ref) nil)
    ((type-ref-is-xs-p type-ref vocab)
     (multiple-value-bind (prefix local) (split-qname type-ref)
       (declare (ignore prefix))
       (or (find-type *builtin-registry* (xs-qname local))
           ;; …and the SCHEMA FOR SCHEMAS' own types (xs:topLevelElement,
           ;; xs:openAttrs …) when the processor holds that vocabulary:
           ;; they are in the XSD namespace but are no built-ins. Until
           ;; 2026-10-06 a ref to one resolved to nothing, so validating
           ;; an xs:schema against XMLSchema.xsd reported every
           ;; declaration as having no resolvable type (XSLT30TS
           ;; catalog-005b's last 43, catalog-009).
           (let* ((xs-vocab (find-vocabulary "http://www.w3.org/2001/XMLSchema"))
                  (intermediate
                    (and xs-vocab
                         (or (gethash local (xsd-vocabulary-simple-types xs-vocab))
                             (gethash local (xsd-vocabulary-complex-types xs-vocab))))))
             (and intermediate (ensure-vocab-canonical-type intermediate xs-vocab))))))
    (t
     (multiple-value-bind (prefix local) (split-qname type-ref)
       ;; A synthesised `__anon-' name lives in the vocabulary that
       ;; synthesised it and is never written by a schema author, so
       ;; it does not go through the prefix bindings: an unprefixed
       ;; reference would otherwise follow the DEFAULT binding, which
       ;; schema documents routinely make the XSD namespace itself.
       (let* ((target-vocab (if (and (null prefix)
                                     (anonymous-synthetic-name-p local))
                                vocab
                                (resolve-ref-target-vocab prefix vocab)))
              (intermediate
                (and target-vocab
                     (or (gethash local
                                  (xsd-vocabulary-simple-types target-vocab))
                         (gethash local
                                  (xsd-vocabulary-complex-types
                                    target-vocab))))))
         (and intermediate
              (ensure-vocab-canonical-type intermediate target-vocab)))))))

(defun resolve-base-to-atomic-type (type-ref vocab)
  "Step C bite 2 entry point — preserved as a wrapper. Returns the
   canonical type only when it's an xsd-atomic-type, NIL otherwise."
  (let ((c (resolve-base-to-canonical-type type-ref vocab)))
    (and (typep c 'xsd-atomic-type) c)))

;;; ===================================================================
;;; Validator closure for SAX-time facet checking
;;; ===================================================================
;;;
;;; Used by simple-type-strictness.lisp's parse-typed-content.

(defun vocab-type-effective-validator (vocab-type vocab)
  "Return a 1-arg validator closure for VOCAB-TYPE in VOCAB, or
   NIL when no canonical atomic-type is available. The closure
   returns (values pass-p kind raw-bound). Internally delegates
   to validate-against-type, which walks the full base chain."
  (let ((atom (ensure-vocab-atomic-type vocab-type vocab)))
    (and atom
         (lambda (value)
           (multiple-value-bind (pass-p kind failure-type)
               (validate-against-type value atom)
             (if pass-p
                 (values t nil nil)
                 (values nil kind
                         (xsd-facet-effective failure-type kind))))))))

;;; ===================================================================
;;; Symbol-keyed canonical lookup
;;; ===================================================================

(defun find-type-by-symbol (sym)
  "Return the canonical xsd-type associated with the namespace-
   package symbol SYM, or NIL when SYM has no type property
   attached. Pairs with register-and-bind's
   `(setf (get sym 'xsd-type) canonical)`.

   The third reachability path: vocab.simple-types[name] (string),
   per-vocab registry.find-type (QName), and SYM's `xsd-type`
   property (EQ on symbol). All three return the same object after
   the type's canonical-type has been ensured."
  (and (symbolp sym) (get sym 'xsd-type)))

;;; ===================================================================
;;; Eager population — types, elements, attributes, attribute groups
;;; ===================================================================

(defun canonicalise-table-to-fixpoint (table vocab)
  "Ensure a canonical type for every entry of TABLE, INCLUDING the
   entries that building those types adds to it.

   Iterating with MAPHASH here was a latent crash, not a style
   preference: canonicalising a union type synthesises an
   xsd-vocab-type for each of its INLINE members and registers it in
   this very table (see SYNTHESISE-ANONYMOUS-SIMPLE-VOCAB-TYPE), and
   adding a key to a hash table that is being MAPHASHed is undefined
   behaviour in CL. SBCL's observable form was the callback receiving
   a raw 0 in place of a struct — `The value 0 is not of type
   XSD-VOCAB-TYPE` — which aborted the whole schema load and every
   sibling type with it. Two W3C schemas (schema-for-xslt20.xsd,
   gedSchema.xsd) had been failing this way; found 2026-08-20, and
   confirmed pre-existing by stash A/B rather than assumed.

   So: snapshot, process, then pick up whatever the processing added,
   until a pass adds nothing."
  (let ((done (make-hash-table :test 'equal)))
    (loop for pending = (loop for k being the hash-keys of table
                              using (hash-value v)
                              unless (gethash k done)
                                collect (cons k v))
          while pending
          do (loop for (k . vt) in pending
                   do (setf (gethash k done) t)
                      ;; A table this loop is not iterating may still be
                      ;; grown by the call; only DONE decides progress.
                      (when (typep vt 'xsd-vocab-type)
                        (ensure-vocab-canonical-type vt vocab))))))

(defun eagerly-populate-canonical-types (vocab)
  "Walk VOCAB's simple-types and complex-types hashtables, calling
   ensure-vocab-canonical-type on each entry. After this call the
   per-vocab xsd-registry contains canonical instances for every
   declared type. Order: simples first, then complexes."
  (canonicalise-table-to-fixpoint (xsd-vocabulary-simple-types vocab) vocab)
  (canonicalise-table-to-fixpoint (xsd-vocabulary-complex-types vocab) vocab)
  ;; A complex type's attribute uses can synthesise further anonymous
  ;; SIMPLE types, so the simple table gets a second look once the
  ;; complexes are done.
  (canonicalise-table-to-fixpoint (xsd-vocabulary-simple-types vocab) vocab)
  vocab)

(defun %substitution-head-canonical-type (vocab-elt vocab &optional (depth 0))
  "The canonical type of a top-level element declared with NO type=
   and no inline body. XSD 1.0 Part 1 (Second Edition) §3.3.2, the
   {type definition} mapping, verbatim: \"The type definition
   corresponding to the <simpleType> or <complexType> element
   information item in the [children], if either is present, otherwise
   the type definition ·resolved· to by the ·actual value· of the type
   [attribute], otherwise the {type definition} of the element
   declaration ·resolved· to by the ·actual value· of the
   substitutionGroup [attribute], if present, otherwise the ·ur-type
   definition·.\" (Part 1 is not in the tracked spec corpus; the quote
   was taken from the REC's HTML on 2026-09-06 and is checkable there.) `<xs:element name=\"stylesheet\"
   substitutionGroup=\"xsl:transform\"/>' in the XSLT 2.0 schema is
   the shape: a member whose whole declaration is its head's. Until
   2026-09-06 such a member was xs:anyType, so a validated
   xsl:stylesheet answered false to schema-element(xsl:transform) as
   soon as derives-from(AT, ET) was asked (XSLT30TS validation-0701).
   The head may itself defer to ITS head; DEPTH bounds a cyclic
   schema."
  ;; The FIRST QName of the list: XSD 1.1 makes substitutionGroup a list,
  ;; and the default type is the first head's (until 2026-10-06 the
  ;; whole list was read as one QName — xsl:variable's
  ;; `xsl:declaration xsl:instruction', XSLT30TS catalog-005b/009).
  (let ((sg (first (split-whitespace
                    (or (xsd-vocab-element-substitution-group-ref vocab-elt) "")))))
    (if (or (null sg) (> depth 16))
        (anytype-canonical)
        (multiple-value-bind (prefix local) (split-qname sg)
          (let* ((target-vocab (with-document-bindings (vocab-elt)
                                 (resolve-ref-target-vocab prefix vocab)))
                 (head (and target-vocab
                            (gethash local (xsd-vocabulary-elements target-vocab)))))
            (cond
              ((null head) (anytype-canonical))
              ((xsd-vocab-element-type-ref head)
               (or (with-document-bindings (head)
                     (resolve-base-to-canonical-type
                       (xsd-vocab-element-type-ref head) target-vocab))
                   (anytype-canonical)))
              (t (%substitution-head-canonical-type head target-vocab (1+ depth)))))))))

(defun %substitution-heads (vocab-elt vocab)
  "(HEAD HEAD-VOCAB EXPANDED-NAME) for each head the top-level element
   VOCAB-ELT of VOCAB names in its substitutionGroup — every QName of the
   list, resolved with the bindings of its own document as %SG-BUILD-INDEX
   resolves them; a head no walked vocabulary declares is left out."
  (loop for token in (split-whitespace (or (xsd-vocab-element-substitution-group-ref vocab-elt) ""))
        for (prefix local) = (multiple-value-list (split-qname token))
        for head-vocab = (with-document-bindings (vocab-elt)
                           (resolve-ref-target-vocab prefix vocab))
        for head = (and head-vocab (gethash local (xsd-vocabulary-elements head-vocab)))
        when head
          collect (list head head-vocab (format nil "{~a}~a" (xsd-vocabulary-uri head-vocab) local))))

(defun %substitution-cycle (start vocab name)
  "The expanded names of a way from the element START (named NAME in
   VOCAB) back to itself by repeatedly following a substitutionGroup head
   (%SUBSTITUTION-HEADS), START's name first and last, or NIL when there
   is none. Each element is entered once."
  (let ((seen '()))
    (labels ((visit (elt elt-vocab path)
               (loop for (head head-vocab head-name) in (%substitution-heads elt elt-vocab)
                     do (cond ((eq head start)
                               (return-from %substitution-cycle (reverse (cons head-name path))))
                              ((not (member head seen))
                               (push head seen)
                               (visit head head-vocab (cons head-name path)))))))
      (visit start vocab (list (format nil "{~a}~a" (xsd-vocabulary-uri vocab) name)))
      nil)))

(defun judge-substitution-group-cycles (vocab)
  "Refuse VOCAB when one of its top-level element declarations returns to
   itself by its substitution group heads: XSD 1.1 Part 1 §3.3.6.1
   (Element Declaration Properties Correct) clause 5, `There are no
   circular substitution groups. That is, it is not possible to return to E
   by repeatedly following any member of the {substitution group
   affiliations} property' — CIRCULAR-SCHEMA-COMPONENT, naming the way
   round (%SUBSTITUTION-CYCLE). Made by FINALISE-VOCABULARY before it
   builds anything. Until internal record of 2026-11-25 (decision of 2026-11-25) such a schema loaded:
   %SG-BUILD-INDEX closes its graph in at most table-size passes and
   %SUBSTITUTION-HEAD-CANONICAL-TYPE stops at depth 16, so nothing
   recursed without bound and nothing refused (sun xsd009.e, xsd010.e; ibm
   s2_2_2si01)."
  (maphash (lambda (name vocab-elt)
             (let ((cycle (%substitution-cycle vocab-elt vocab name)))
               (when cycle
                 (error 'circular-schema-component
                        :kind "element declaration"
                        :names cycle
                        :clause "XSD 1.1 Part 1 §3.3.6.1, Element Declaration Properties Correct, clause 5: `There are no circular substitution groups'"))))
           (xsd-vocabulary-elements vocab)))

(defun resolve-type-alternatives (alternatives vocab)
  "The walker's (TEST TYPE-REF . BINDINGS) alternatives as the decl's
   {type table} entries (TEST REF TYPE): each TYPE-REF resolved to its
   canonical type against VOCAB with the bindings of the xs:alternative
   it was written on (PARSE-TYPE-ALTERNATIVES), NIL when it names
   nothing."
  (loop for (test ref . bindings) in alternatives
        collect (list test ref (and ref (let ((*document-bindings* (or bindings *document-bindings*)))
                                          (resolve-base-to-canonical-type ref vocab))))))

(defun populate-vocab-elements-into-registry (vocab)
  "Build xsd-element-decl objects from VOCAB's top-level
   vocab-elements and register them in the per-vocab xsd-registry's
   registry-elements. Needed so install-element-functions
   (consumed by define-schema-vocabulary) finds element decls."
  (when (xsd-vocabulary-registry vocab)
    (maphash (lambda (name vocab-elt)
               (declare (ignore name))
               (let* ((type-ref (xsd-vocab-element-type-ref vocab-elt))
                      ;; No type= and no inline body (the walker sets
                      ;; type-ref to the synthetic name when there IS
                      ;; one) -> xs:anyType, the XSD default (arc 3).
                      (type (if type-ref
                                (with-document-bindings (vocab-elt)
                                  (resolve-base-to-canonical-type
                                    type-ref vocab))
                                ;; …unless the element names a
                                ;; substitution group HEAD, whose type
                                ;; it then takes (2026-09-06; see
                                ;; %SUBSTITUTION-HEAD-CANONICAL-TYPE).
                                (%substitution-head-canonical-type
                                  vocab-elt vocab)))
                      (decl (make-instance 'xsd-element-decl
                                           :qname (make-qname
                                                    (xsd-vocabulary-uri vocab)
                                                    (xsd-vocab-element-name
                                                      vocab-elt))
                                           :type type
                                           :default
                                             (xsd-vocab-element-default vocab-elt)
                                           :fixed
                                             (xsd-vocab-element-fixed vocab-elt)
                                           :nillable
                                             (xsd-vocab-element-nillable vocab-elt)
                                           :abstract
                                             (xsd-vocab-element-abstract vocab-elt)
                                           :block
                                             (xsd-vocab-element-block vocab-elt)
                                           :identity-constraints
                                             (xsd-vocab-element-identity-constraints
                                               vocab-elt)
                                           :type-alternatives
                                             (with-document-bindings (vocab-elt)
                                               (resolve-type-alternatives
                                                (xsd-vocab-element-type-alternatives vocab-elt)
                                                vocab))
                                           :scope :global)))
                 (register-element (xsd-vocabulary-registry vocab) decl)))
             (xsd-vocabulary-elements vocab)))
  vocab)

(defun populate-vocab-groups-into-registry (vocab)
  "Build xsd-group-decl objects from VOCAB's vocab-groups
   (those tagged :group, NOT :attribute-group) and register them
   in the per-vocab xsd-registry's registry-groups hashtable.

   Each group-decl wraps a particle whose term is the
   model-group built from the group's body. The group-decl's
   particle gets default 1/1 occurrence — actual occurrence
   bounds at usage live on the ref-site particle (built lazily
   via build-group-ref-particle). Mirrors the attribute-groups
   helper in shape; distinct hashtables because xs:group
   declarations and xs:attributeGroup declarations are different
   model elements."
  (when (xsd-vocabulary-registry vocab)
    (maphash (lambda (name vocab-group)
               (declare (ignore name))
               (when (eq (xsd-vocab-group-kind vocab-group) :group)
                 (let* ((body (xsd-vocab-group-body-element vocab-group))
                        (compositor-elt
                          (and body
                               (find-if (lambda (c)
                                          (or (xs-element-p c "sequence")
                                              (xs-element-p c "choice")
                                              (xs-element-p c "all")))
                                        (schema-children body)))))
                   (when compositor-elt
                     (let* ((mg (with-document-bindings (vocab-group)
                                             (build-model-group compositor-elt vocab)))
                            (particle (make-instance 'xsd-particle
                                                     :term mg
                                                     :min-occurs 1
                                                     :max-occurs 1))
                            (decl (make-instance 'xsd-group-decl
                                                 :qname (make-qname
                                                          (xsd-vocabulary-uri
                                                            vocab)
                                                          (xsd-vocab-group-name
                                                            vocab-group))
                                                 :particle particle)))
                       (register-group (xsd-vocabulary-registry vocab)
                                       decl))))))
             (xsd-vocabulary-groups vocab)))
  vocab)

(defun populate-vocab-attribute-groups-into-registry (vocab)
  "Build xsd-attribute-group objects from VOCAB's vocab-groups
   and register them in registry-attribute-groups. Bite 9b
   addition — needed for find-attribute-group on the wrapper-
   produced registry."
  (when (xsd-vocabulary-registry vocab)
    (maphash (lambda (name vocab-group)
               (declare (ignore name))
               (let ((ag (make-instance 'xsd-attribute-group
                                        :qname (make-qname
                                                 (xsd-vocabulary-uri vocab)
                                                 (xsd-vocab-group-name
                                                   vocab-group))
                                        :attribute-uses
                                        (with-document-bindings (vocab-group)
                                          (build-uses-from-attribute-group-body
                                            vocab-group vocab)))))
                 (register-attribute-group
                   (xsd-vocabulary-registry vocab) ag)))
             (xsd-vocabulary-attribute-groups vocab)))
  vocab)

(defun populate-vocab-attributes-into-registry (vocab)
  "Build xsd-attribute-decl objects from VOCAB's top-level
   vocab-attributes and register them in registry-attributes."
  (when (xsd-vocabulary-registry vocab)
    (maphash (lambda (name vocab-attr)
               (declare (ignore name))
               (let* ((type-ref (xsd-vocab-attribute-type-ref vocab-attr))
                      (type (and type-ref
                                 (with-document-bindings (vocab-attr)
                                   (resolve-base-to-canonical-type
                                     type-ref vocab))))
                      (decl (make-instance 'xsd-attribute-decl
                                           :qname (make-qname
                                                    (xsd-vocabulary-uri vocab)
                                                    (xsd-vocab-attribute-name
                                                      vocab-attr))
                                           :type type
                                           :scope :global
                                           :default (xsd-vocab-attribute-default vocab-attr)
                                           :fixed (xsd-vocab-attribute-fixed vocab-attr))))
                 (register-attribute (xsd-vocabulary-registry vocab) decl)))
             (xsd-vocabulary-attributes vocab)))
  vocab)

;;; ===================================================================
;;; Top-level entry points: walk-xsd-form + walk-schema wrapper
;;; ===================================================================

(defun walk-schema (tree &key parent-registry)
  "Walk an s-xsd Lisp tree and return its xsd-registry. Step C
   bite 9 compatibility wrapper around walk-xsd-form, preserved
   for tests and any downstream caller pre-dating the bite-8
   consumer migration.

   PARENT-REGISTRY is accepted for backward compatibility but
   ignored — walk-xsd-form's per-vocab registry is always parented
   at *builtin-registry*."
  (declare (ignore parent-registry))
  (xsd-vocabulary-registry (walk-xsd-form tree)))

(defun walk-xsd-pathname (pathname &key target-namespace-override)
  "Walk a real XSD file at PATHNAME via cxml-stp parsing, then
   run the same post-walk canonicalisation + registry-population
   pipeline as walk-xsd-form. Returns the populated vocabulary.

   This is the entry point for XSD-on-disk schemas (S1000D,
   DocBook, JATS, etc.) — the s-xml-form-via-#X path through
   walk-xsd-form is for Lisp-literal schemas (test fixtures,
   inline declarations). Both paths run the identical post-walk
   pipeline; only the initial parse differs.

   TARGET-NAMESPACE-OVERRIDE supplies a URI when the schema's
   root xs:schema lacks a targetNamespace attribute (the
   no-target-ns convention; see define-schema-vocabulary).

   Every vocabulary the walk reached through xs:import is finalised too,
   AFTER the whole walk (a circular import must not be finished while
   its importer is half-built). PROCESS-IMPORT walks an imported
   document but never finished it, so its top-level declarations never
   reached its registry: `<res:resource/>', declared in a schema the
   environment's schema imports, had \"no top-level declaration\" (QT3
   qischema032b/c, 2026-10-02)."
  (finalise-walked-vocabulary
   (walk-xsd-file pathname :target-namespace-override target-namespace-override)))

(defun finalise-walked-vocabulary (vocab)
  "VOCAB, just walked, finalised with every vocabulary the walk reached
   through xs:import (see WALK-XSD-PATHNAME, whose second half this was
   until 2026-10-14); answers VOCAB."
  (finalise-vocabulary vocab)
  (let ((seen (list vocab)))
    (labels ((finish-imports (v)
               (dolist (uri (xsd-vocabulary-imports v))
                 (let ((imported (find-vocabulary uri)))
                   (when (and imported (not (member imported seen)))
                     (push imported seen)
                     (finalise-vocabulary imported)
                     (finish-imports imported))))))
      (finish-imports vocab)))
  vocab)

(defun walk-xsd-element (root &key base-path)
  "Walk the schema document whose xs:schema element is the node ROOT — one
   a query built or read, not a file this layer parses — and run
   WALK-XSD-PATHNAME's post-walk pipeline. BASE-PATH as WALK-XSD-TREE
   takes it. Returns the populated vocabulary. fn:xsd-validator's `schema'
   option (spec:fn-40#func-xsd-validator “fn:xsd-validator”): `one or more xs:schema element nodes holding
   source schema documents'."
  (finalise-walked-vocabulary (walk-xsd-tree root :base-path base-path)))

(defun engine-schema-vocabulary (pathname)
  "The vocabulary of a schema the ENGINE validates its own results
   against — fn:analyze-string's (ANALYZE-STRING-SCHEMA-PATHNAME) and
   fn:json-to-xml's (BUILTIN-SCHEMA-PATHNAME of the fn namespace) —
   walked from the shipped file at PATHNAME once, and IN A SCOPE OF ITS
   OWN: a fresh *VOCABULARY-SCOPE*, neither the image registry nor
   whatever scope the first caller happens to be running under.

   WHY. A walk merges into the vocabulary its namespace already has
   where it lands (ENSURE-VOCABULARY). Both results are in the F&O
   namespace, and so is any schema a query or stylesheet imports for it,
   so where the first call landed decided what later code saw:
   - called first from a stylesheet, the vocabulary was created into
     that compilation's scope and kept by its cache, an orphan once the
     transformation ended;
   - called first from a query, it was walked INTO the registry's
     vocabulary for the namespace — re-declaring `fn:match' over the
     declaration a query had imported from its own file.
   QT3 analyzeString-024 and -025 answered false after XSLT30TS
   analyze-string-097a and true before it (2026-10-10). Here the
   engine's declarations touch nobody else's, and nobody else's touch
   them.

   The result is annotated by TYPE NAME, and these are the schemas the
   REC publishes, with the REC's type names; so an importer of the same
   schema from any file finds the annotation among its own in-scope
   types, in whichever order the two were loaded."
  (let ((key (namestring pathname)))
    (or (gethash key *engine-schema-vocabularies*)
        (setf (gethash key *engine-schema-vocabularies*)
              (let ((*vocabulary-scope* (make-hash-table :test 'equal)))
                (walk-xsd-pathname pathname))))))

(defun forget-engine-schema-vocabularies ()
  "Drop every vocabulary ENGINE-SCHEMA-VOCABULARY holds, so the next
   call walks its file again — for a test that must see the first call
   happen where it puts it."
  (clrhash *engine-schema-vocabularies*))

(defun specified-schema-vocabularies (namespace &optional (version :|3.1|))
  "The vocabularies an import of NAMESPACE brings in when the
   SPECIFICATION, not the importer, says which schema that is; NIL for a
   namespace the importer may locate for itself. One namespace today, the
   F&O one, and both hosts say the same of it:

   XQuery 3.1 §4.11 Schema Import: `If the target namespace is
   http://www.w3.org/2005/xpath-functions then the schema described in
   Section C Schemas FO31 is imported; any location hints are ignored.'
   XSLT 3.0 §3.15 Importing Schema Components: `If such a declaration is
   present, then the schema that is imported is the schema defined in the
   specification of these functions: the schemaLocation attribute has no
   effect.'

   F&O 3.1 C Schemas: `The schema for this namespace is organized as
   three schema documents. The first is a simple umbrella document that
   includes the other two' — C.1, for fn:analyze-string's result, and C.2,
   for fn:json-to-xml's. So BOTH, each the engine's own vocabulary
   (ENGINE-SCHEMA-VOCABULARY), which is what the two functions annotate
   their results against: an importer's declarations and a result's
   annotations are then the same objects, with or without a hint, and
   nothing is walked into the image registry. Until 2026-10-11 a query's
   bare import was C.2 alone, so `schema-element(fn:match)' was XPST0008,
   and a hint replaced the schema altogether (XQ:EVAL-IMPORT-SCHEMAS,
   XSLT:PROCESS-IMPORT-SCHEMA).

   VERSION, the importer's language version, picks the analyze-string
   document: the REC's under 3.1, F&O 4.0 D.1's under :|4.0|
   (ANALYZE-STRING-SCHEMA-PATHNAME, 2026-10-29)."
  (when (equal namespace "http://www.w3.org/2005/xpath-functions")
    (list (engine-schema-vocabulary (analyze-string-schema-pathname version))
          (engine-schema-vocabulary (builtin-schema-pathname namespace)))))

(defun finalise-vocabulary (vocab)
  "The post-walk pipeline, callable on ANY freshly-walked vocabulary:
   canonical types built eagerly, declarations registered into the
   per-vocab registry. Extracted from walk-xsd-pathname (schema-aware
   slice 3) because xsl:import-schema's INLINE xs:schema arrives as a
   navigator tree through walk-xsd-tree and needs the identical
   finish — a vocabulary that has been walked but not finalised has
   walker tables and no model-level declarations, which is exactly
   the half-loaded state a validator cannot consume.

   Runs AGAIN on a vocabulary the walk cache hands back a second time
   (the same file imported by the test environment and then by the
   stylesheet), and must: a later import can merge declarations into
   the namespace's vocabulary. A once-only guard was tried on
   2026-09-06 and cost 19 match cases and 26 as cases in one run. What
   a second finish must NOT do is re-mint anonymous type names for the
   same bodies — see SYNTHESISE-ANONYMOUS-COMPLEX-VOCAB-TYPE, which now
   answers the existing name for an EQ body.

   Last, the src-resolve check of every keyref still pending in VOCAB's
   schema document set (JUDGE-PENDING-KEYREFS): made here, once the
   local declarations' keyrefs are parsed too and the vocabularies walked
   so far are known, and remade at each later finalisation in the set
   (internal record of 2026-11-13, decision of 2026-11-09; at walk time from internal record of 2026-11-12 until then).

   First, before anything is built, a circular substitution group is
   refused (JUDGE-SUBSTITUTION-GROUP-CYCLES; internal record of 2026-11-25, decision of 2026-11-25)."
  (judge-substitution-group-cycles vocab)
  (eagerly-populate-canonical-types vocab)
  (populate-vocab-elements-into-registry vocab)
  (populate-vocab-attributes-into-registry vocab)
  (populate-vocab-attribute-groups-into-registry vocab)
  (populate-vocab-groups-into-registry vocab)
  (judge-pending-keyrefs vocab)
  (setf (xsd-vocabulary-finalised-p vocab) t)
  vocab)

(defun require-finalised-vocabularies (vocabularies who)
  "VOCABULARIES, each finalised (FINALISE-VOCABULARY): a consumer of the
   model's declarations calls this first, so a vocabulary only WALKED, whose
   registry is empty, is refused by name rather than found to declare
   nothing. WHO names the caller. KF2, 2026-10-20: tools/ic-stream-
   differential.lisp read its schemas with WALK-XSD-FILE, the walk phase
   alone, and its first run judged 318 cases against empty registries."
  (dolist (v vocabularies vocabularies)
    (unless (xsd-vocabulary-finalised-p v)
      (error "~a: the vocabulary for ~s was walked but not finalised, so its registry holds no declarations; ~
              read a schema with WALK-XSD-PATHNAME (a file) or WALK-XSD-ELEMENT (a node), not WALK-XSD-FILE, ~
              which is the walk phase alone"
             who (xsd-vocabulary-uri v)))))

(defun walk-xsd-form (s-xsd-tree &key target-namespace-override)
  "Walk an s-xsd Lisp tree (the form produced by reading an
   `#X(xs:schema ...)` source) and return the populated vocabulary.

   TARGET-NAMESPACE-OVERRIDE: when the schema's root xs:schema has
   no targetNamespace attribute, this URI is used in its place.
   Threads through to walk-xsd-tree's existing parameter of the
   same name. The framework's no-target-ns convention (see
   define-schema-vocabulary) supplies a synthesised URN here.

   Pipeline:
     1. Wrap the s-xsd tree as a navigator-protocol root via
        wrap-sxml-tree (Step A's s-xml-form backend).
     2. Call walk-xsd-tree (Step B's tree-shape-agnostic walker)
        to populate the vocab struct + per-vocab registry shells.
     3. Eagerly canonicalise every declared type so the registry
        is fully populated by walk-completion time.
     4. Build xsd-element-decl / xsd-attribute-decl / xsd-attribute-
        group objects from the vocab's top-level structs and
        register them in the per-vocab registry.

   Sub-arc 4 deliverable: walk-xsd-form is the canonical entry
   point that bite 8's define-schema-vocabulary uses. walker.lisp
   was deleted in bite 9; walk-schema (above) is a thin wrapper."
  (let* ((root (cl-xml-vocabularies/dom:wrap-sxml-tree s-xsd-tree))
         (vocab (walk-xsd-tree
                  root
                  :target-namespace-override target-namespace-override)))
    (eagerly-populate-canonical-types vocab)
    (populate-vocab-elements-into-registry vocab)
    (populate-vocab-attributes-into-registry vocab)
    (populate-vocab-attribute-groups-into-registry vocab)
    (populate-vocab-groups-into-registry vocab)
    vocab))
