;;;; package.lisp — XSD type model, registry, built-in types.
;;;;
;;;; Defines the structural representation of XML Schema types and a
;;;; registry keyed by expanded QName. Populated at load time with
;;;; the built-in XSD 1.1 types so other code can query subtype
;;;; relationships, base types, and facets without needing a schema
;;;; document to be loaded first.
;;;;
;;;; User-defined types arrive later via the s-xsd walker (this
;;;; module holds the model; a separate module will consume s-xsd
;;;; trees into registry entries).
;;;;
;;;; See design_typed_reader_convergence.md for the forward-compat
;;;; story — facets in this registry become compiled validators
;;;; pluggable into read-typed during Phase B.

(defpackage #:cl-xml-vocabularies/xsd
  (:use #:cl)
  (:local-nicknames
    (#:xs #:|com.afluentlife.xs|)
    (#:nav #:cl-xml-vocabularies/dom)
    (#:re #:heddle)
    (#:host #:cl-xml-vocabularies/host))
  ;; partial validation's records are the DOM package's (dtd-partial.lisp),
  ;; one owner for the XSD and DTD halves; imported here and re-exported
  ;; below with PARTIAL-VALIDATE, so the API is one package's (afl-fp,
  ;; 2026-10-21)
  (:import-from #:cl-xml-vocabularies/dom
   #:finding #:finding-p #:make-finding #:finding-code #:finding-message #:finding-path
   #:finding-node #:finding-unit #:finding-disposition #:finding-subject
   #:unit-state #:unit-state-p #:unit-node #:unit-path #:unit-parent #:unit-findings
   #:unit-recoveries #:unit-completion #:unit-value #:unit-typed-value
   #:judgement #:judgement-p #:make-judgement #:judgement-kind #:judgement-schema #:judgement-node
   #:judgement-mode #:judgement-type #:judgement-recovery #:judgement-units #:judgement-findings
   #:judgement-data #:judgement-verdict #:judgement-unit #:judgement-attach
   #:findings-verdict #:unit-verdict #:subtree-verdict
   #:recovery #:recovery-p #:recovery-reading #:recovery-child #:recovery-assumed #:recovery-finding
   #:recovery-choice #:recovery-choice-p #:recovery-choice-child #:recovery-choice-unit
   #:recovery-choice-readings #:recovery-keeping-most-siblings #:choose-recovery #:note-recovery)
  (:export
   ;; QName representation
   #:qname
   #:make-qname
   #:qname-namespace
   #:qname-local
   #:qname=
   #:xs-qname                             ; shortcut for xs:LOCAL

   ;; Type hierarchy — classes
   #:xsd-type
   #:xsd-simple-type
   #:xsd-atomic-type
   #:xsd-list-type
   #:xsd-union-type
   #:xsd-complex-type

   ;; Content model
   #:xsd-particle
   #:particle-term
   #:particle-min-occurs
   #:particle-max-occurs
   #:xsd-model-group
   #:model-group-compositor
   #:model-group-particles
   #:xsd-wildcard
   #:wildcard-namespace
   #:wildcard-process-contents
   #:wildcard-annotation

   ;; Element & attribute declarations
   #:xsd-element-decl
   #:element-decl-qname
   #:element-decl-type
   #:element-decl-default
   #:element-decl-fixed
   #:*element-value-constraint-hook*
   #:element-decl-nillable
   #:element-decl-scope
   #:element-decl-identity-constraints
   #:xsd-attribute-decl
   #:attribute-decl-qname
   #:attribute-decl-type
   #:attribute-decl-fixed
   #:attribute-decl-default
   #:attribute-decl-scope
   #:xsd-attribute-use
   #:attribute-use-decl
   #:attribute-use-required-p
   #:attribute-use-default
   #:attribute-use-fixed
   #:attribute-use-ref-prefix
   #:attribute-use-prohibited-p
   #:*type-alternative-test-fn*
   #:element-decl-type-alternatives
   #:effective-attribute-uses
   ;; {attribute wildcard} through the base chain — read for the
   ;; $noAttributes of spec:fn-40#id-schema-based-conversion “Schema-based conversion” (src/eval/fn40-element-map.lisp)
   #:effective-attribute-wildcard

   ;; Complex type accessors
   #:xsd-complex-type-content-type
   #:xsd-complex-type-content-model
   #:xsd-complex-type-attribute-uses
   #:xsd-complex-type-derivation-method

   ;; Registry accessors for element/attribute globals
   #:find-element
   #:find-attribute
   #:register-element
   #:register-attribute
   #:find-attribute-group
   #:register-attribute-group
   #:find-group
   #:register-group
   #:registry-attribute-groups
   #:registry-groups

   ;; Attribute groups and model-group declarations
   #:xsd-attribute-group
   #:attribute-group-qname
   #:attribute-group-attribute-uses
   #:xsd-group-decl
   #:group-decl-qname
   #:group-decl-particle

   ;; Type accessors
   #:xsd-type-qname
   #:xsd-type-base
   #:xsd-simple-content-type
   #:xsd-type-final
   #:xsd-type-annotation
   #:xsd-simple-type-variety              ; :atomic :list :union
   #:xsd-atomic-type-primitive            ; xs:* primitive this derives from
   #:xsd-atomic-type-facets               ; alist (kind . value)
   #:xsd-list-type-item-type
   #:xsd-union-type-member-types

   ;; Queries
   #:xsd-subtype-p
   #:xsd-base-chain                       ; from type up to xs:anyType
   #:xsd-facet-effective                  ; resolve facet through base chain

   ;; Registry
   #:xsd-registry
   #:make-registry
   #:register-type
   #:find-type
   #:all-types
   #:*builtin-registry*

   ;; Reload hook (exported so tests / dev tooling can force rebuild)
   #:populate-builtin-types

   ;; s-xsd walker — bite 9 deleted walker.lisp; walk-schema lives
   ;; on as a wrapper in simple-type-strictness.lisp routing through
   ;; walk-xsd-form. xsd-walk-error / walk-error-message /
   ;; walk-error-context removed alongside walker.lisp's deep-walk
   ;; internals.
   #:walk-schema
   #:read-schema

   ;; Schema-driven vocabulary definition
   #:define-schema-vocabulary

   ;; Facet compilation and validation
   #:xsd-atomic-type-validators
   #:compile-single-facet
   #:compile-facets-for-type
   #:validate-against-type
   #:collect-type-violations
   #:collect-document-violations

   ;; MOP-based XSD types (MVP.1 — see design_xsd_via_clos_mop.md)
   #:xsd-complex-class
   #:class-target-namespace
   #:class-content-model
   #:class-xsd-type
   #:class-xsd-annotation
   #:xsd-direct-slot-definition
   #:xsd-effective-slot-definition
   #:slot-facets
   #:slot-xsd-name
   #:slot-required-p
   #:slot-compiled-validator
   #:xsd-slot-validation-error
   #:xsd-required-slot-missing
   #:xsd-unknown-initarg

   ;; Walker → CLOS installation (MVP.3 + MVP.4)
   #:install-xsd-clos-classes
   #:install-complex-class
   #:collect-type-facets-for-slot
   #:install-element-functions
   ;; the engine's slots on every installed class, named HERE, not in the
   ;; vocabulary's home, where an element or attribute of the same local
   ;; name is (internal record of 2026-11-19, decision of 2026-11-19)
   #:content
   #:simple-content
   #:extension-attrs

   ;; Symbol-aware XSD walker (phase 1 of design_schema_aware_sax_builder.md)
   #:xsd-vocabulary
   #:xsd-vocabulary-uri
   #:xsd-vocabulary-package
   #:xsd-vocabulary-registry              ; per-namespace xsd-registry, parented at *builtin-registry*
   #:xsd-vocabulary-elements
   #:xsd-vocabulary-attributes
   #:xsd-vocabulary-simple-types
   #:xsd-vocabulary-complex-types
   #:xsd-vocabulary-groups
   #:xsd-vocabulary-attribute-groups
   #:xsd-vocabulary-imports
   #:xsd-vocabulary-prefix-bindings       ; bite 7.8: xmlns:* prefix → URI map
   #:xsd-vocab-element
   #:xsd-vocab-element-name
   #:xsd-vocab-element-symbol
   #:xsd-vocab-element-type-ref
   #:xsd-vocab-element-anonymous-type-body
   #:xsd-vocab-attribute
   #:xsd-vocab-attribute-name
   #:xsd-vocab-attribute-symbol
   #:xsd-vocab-attribute-type-ref
   #:xsd-vocab-attribute-use
   #:xsd-vocab-type
   #:xsd-vocab-type-name
   #:xsd-vocab-type-symbol
   #:xsd-vocab-type-base-ref
   #:xsd-vocab-type-variety
   #:xsd-vocab-group
   #:xsd-vocab-group-name
   #:xsd-vocab-group-symbol
   #:xsd-vocab-group-kind
   #:walk-xsd-file
   #:walk-xsd-pathname
   #:walk-xsd-element
   #:call-with-one-schema-walk
   ;; the schema registry's comparison, one rule for XSLT's schema roles
   ;; and XQuery's modules (internal record of 2026-12-05)
   #:vocabulary-top-level-names
   #:incompatible-vocabulary-components
   #:unresolved-schema-references
   #:override-not-read
   #:circular-schema-component
   #:builtin-schema-pathname
   #:analyze-string-schema-pathname
   #:csv-schema-pathname
   #:engine-schema-vocabulary
   #:forget-engine-schema-vocabularies
   #:specified-schema-vocabularies
   #:schema-element-test-admits-p
   #:validate-instance
   ;; substitution-groups: the shared transitive index (schema-aware
   ;; arc 8) — validator, instance-of, and pattern matching all query
   ;; through these three.
   #:subst-group-index
   #:subst-group-heads-of
   #:element-in-substitution-group-p
   #:xsd-builtin-ancestor-local-name
   #:type-derived-from-qname-or-notation-p
   #:validate-value-against-type
   #:schema-normalized-value
   #:attribute-use-value-constraint
   #:*settle-by-octets*
   #:find-attribute-declaration
   #:find-element-declaration
   #:xsd-list-type-facets
   #:xsd-list-type-validators
   #:xsd-union-type-facets                ; a restriction of a union's own
   #:xsd-union-type-validators            ; pattern / enumeration (lexical)
   ;; lexical-classifier: one-pass type inference / validation
   #:classify-lexical
   #:lexical-type
   #:lexical-type-of-string
   #:lexical-type-reference
   #:+lex-integer+ #:+lex-decimal+ #:+lex-date+ #:+lex-time+
   #:+lex-true+ #:+lex-false+ #:+lex-boolean+ #:+lex-any+
   ;; lexical-patterns: the same lexical spaces stated as regex
   ;; patterns, for the stepper classifier (typed delivery stage B).
   #:+lex-pattern-integer+ #:+lex-pattern-decimal+
   #:+lex-pattern-true+ #:+lex-pattern-false+ #:+lex-pattern-date+
   #:+lex-patterns+
   #:finalise-vocabulary
   #:walk-xsd-tree
   ;; XSD 1.1 assertions, read and evaluated (internal record of 2026-11-24; until then read
   ;; past with the UNEVALUATED-ASSERTIONS warning, 2026-10-18)
   #:*assertion-test-fn*
   #:xsd-assertion
   #:xsd-assertion-test
   #:xsd-assertion-namespace-bindings
   #:xsd-assertion-default-namespace
   #:xsd-assertion-compiled
   #:xsd-type-assertions
   #:xsd-effective-assertions
   ;; an identity constraint the walker cannot read (SV0a, 2026-10-19)
   #:unread-identity-constraint
   #:unread-identity-constraint-kind
   #:unread-identity-constraint-name
   #:unread-identity-constraint-element
   #:unread-identity-constraint-why
   ;; an identity constraint with a step in the xmlns namespace, kept and
   ;; said to select nothing (internal record of 2026-11-12, decision of 2026-11-12)
   #:xmlns-identity-constraint-step
   #:xmlns-identity-constraint-step-kind
   #:xmlns-identity-constraint-step-name
   #:xmlns-identity-constraint-step-element
   #:xmlns-identity-constraint-step-why
   ;; a keyref still pending judged where its vocabularies are handed to
   ;; validation (internal record of 2026-11-14, decision of 2026-11-09)
   #:judge-handed-over-keyrefs
   ;; step U: each element declaration's streamed-validation obligations
   #:declaration-unit
   #:schema-declaration-units
   ;; step K: identity constraints over events
   #:ic-validator #:make-ic-validator #:default-ic-resolver
   #:ic-check-tree #:ic-check-stream
   #:find-vocabulary
   #:ensure-xml-namespace-vocabulary
   #:*vocabulary-scope*
   ;; lax descent's notKnown element as xs:anyType (internal record of 2026-12-06)
   #:*annotate-not-known-elements*
   #:make-vocabulary-scope
   #:ensure-vocabulary
   #:all-vocabularies
   #:clear-vocabulary-registry
   #:unregister-vocabulary
   #:vocab-element-names
   #:vocab-attribute-names
   #:vocab-element-symbol
   #:vocab-element-type-ref
   #:vocab-imports-of

   ;; Phase 2: symbol-tree-builder
   #:symbol-tree-builder
   #:make-symbol-tree-builder
   #:parse-to-symbol-tree

   ;; Phase 4: s-xml → CLOS instance conversion
   #:s-xml-tree-to-clos
   #:s-xml-element-to-clos
   #:clos-to-s-xml
   #:*skip-slot-validation*

   ;; Phase 5: s-xml → XML text emitter
   #:s-xml-to-xml-string
   #:s-xml-form-equivalent-p
   #:s-xml-unrepresentable-character
   #:s-xml-unrepresentable-character-code
   #:s-xml-unrepresentable-character-context

   ;; Phase 3: simple-type strictness
   #:parse-xsd-date
   #:parse-xsd-boolean
   #:*xs-builtin-parsers*
   #:xs-builtin-parser
   #:resolve-simple-type-base
   #:parse-typed-content
   #:lookup-element-type-ref

   ;; Phase 3.5: facet validation at SAX boundary
   #:xsd-sax-validation-error
   #:sax-validation-error-type-name
   #:sax-validation-error-value
   #:sax-validation-error-lexical
   #:sax-validation-error-kind
   #:extract-vocab-type-facets
   #:vocab-type-effective-validator

   ;; Phase 3.6: receiver-codable validation errors
   #:sax-validation-error-limit
   #:sax-validation-error-element-path
   #:sax-validation-error-location
   #:sax-validation-error-annotation
   #:xsd-vocab-type-annotation
   #:extract-annotation-text

   ;; Step C bite 3 (sub-arc 1) — symbol-keyed canonical type lookup
   #:find-type-by-symbol
   #:ensure-vocab-atomic-type             ; bite 3 atomic-only API; preserved as wrapper
   ;; Step C bite 4 (sub-arc 3) — variety-dispatched canonical types
   #:ensure-vocab-canonical-type

   ;; Step C bite 7 (sub-arc 4) — walker subsumption entry point
   #:walk-xsd-form
   #:eagerly-populate-canonical-types

   ;; Plain-defclass emission (defclass-emit.lisp)
   #:defclass-form-for
   #:defun-form-for-element
   #:xsd-cl-type-of
   #:xsd-cl-type-with-facets

   ;; Partial validation (partial-validation.lisp; afl-fp, 2026-10-21):
   ;; the entry, the co-reachability tables, and the records it imports
   #:partial-validate #:rejudge #:judgement-ids
   #:cm-reach-tables #:cm-completion #:cm-insertion #:cm-term-item
   #:finding #:finding-p #:finding-code #:finding-message #:finding-path
   #:finding-node #:finding-unit #:finding-disposition #:finding-subject
   #:unit-state #:unit-state-p #:unit-node #:unit-path #:unit-parent #:unit-findings
   #:unit-recoveries #:unit-completion #:unit-value #:unit-typed-value
   #:judgement #:judgement-p #:judgement-kind #:judgement-node #:judgement-findings #:judgement-units
   #:judgement-verdict #:findings-verdict #:unit-verdict #:subtree-verdict
   #:recovery #:recovery-p #:recovery-reading #:recovery-child #:recovery-assumed #:recovery-finding
   #:recovery-choice #:recovery-choice-p #:recovery-choice-child #:recovery-choice-unit
   #:recovery-choice-readings #:recovery-keeping-most-siblings))
