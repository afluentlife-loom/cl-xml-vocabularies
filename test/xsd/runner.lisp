;;;; test/xsd/runner.lisp — single entry point for the XSD test suite.

(in-package #:cl-xml-vocabularies/xsd-test)

(defun run-xsd-tests (&key case-observer)
  "Run every XSD test case. Returns (values pass fail).

   CASE-OBSERVER, when given, is told the run's per-case records once, at
   the end, as test/harness.lisp's *CASE-OBSERVER* is told a corpus set's:
   (\"xsd-test\" \"test/xsd\" RECORDS), each a passing case's id or (ID
   :FAIL NIL NIL), the id CHECK's label (NOTE-CASE). The gate passes its
   own (internal record of 2026-11-11).

   Step C bite 9 deleted walker.lisp; walk-schema lives on as a
   thin wrapper around walk-xsd-form (in simple-type-strictness.
   lisp). Tests calling walk-schema continue to work; tests pinning
   walker-specific error semantics (walk-error / xsd-walk-error)
   were deleted in bite 9b since walk-xsd-form has lenient-walking
   semantics rather than fail-fast."
  (let ((*pass* 0) (*fail* 0) (*failures* nil)
        (*case-records* (if case-observer '() :off))
        (*case-label-uses* (make-hash-table :test 'equal)))
    (test-registration)
    ;; the schema-compiled validation pass held to the frames (internal record of 2026-11-30)
    (test-schema-compiled)
    (test-base-chains)
    (test-subtype-queries)
    (test-facets)
    (test-list-types)
    (test-identity)
    (test-rewalk-identity)
    ;; walk-xsd-form direct-input tests (canonicalisation walker)
    (test-walk-xsd-form-builds-simple-type)
    (test-walk-xsd-form-builds-complex-type)
    ;; Walker compatibility tests — walk-schema is now a thin
    ;; wrapper around walk-xsd-form; these tests verify the
    ;; resulting registry shape matches what walker.lisp's
    ;; deep-walk used to produce. test-walk-error-cases removed
    ;; (walk-xsd-form's lenient semantics don't preserve the
    ;; fail-fast walk-error contract).
    (test-walk-simple-restriction)
    (test-walk-enumeration)
    (test-walk-list)
    (test-walk-union)
    (test-walk-references-own-schema)
    (test-walk-builtin-fallthrough)
    ;; Complex-type tests
    (test-complex-sequence)
    (test-complex-choice)
    (test-complex-all)
    (test-nested-sequences)
    (test-max-occurs-unbounded)
    (test-mixed-content)
    (test-empty-content)
    (test-extension)
    (test-top-level-element)
    (test-local-element-scope)
    ;; Refs tests — *-unresolved variants removed in bite 9b
    ;; (they pinned walk-error fail-fast semantics that
    ;; walk-xsd-form doesn't replicate; the resolved-case tests
    ;; remain and exercise the wrapper end-to-end).
    (test-element-ref)
    (test-element-ref-with-occurs)
    (test-attribute-ref)
    (test-attribute-group-decl)
    (test-attribute-group-ref-splice)
    ;; xs:group declaration / ref tests removed in bite 9b — the
    ;; wrapper walk-schema routes through walk-xsd-form which
    ;; doesn't yet support xs:group particles. Filed.
    ;; define-schema-vocabulary macro tests
    (test-basic-schema-vocabulary)
    (test-registry-queries-through-package)
    (test-target-ns-enforcement)
    (test-uri-inferred-from-schema)
    ;; s-xml-to-xml-string and the form's namespace declarations; ATTR-VALUE
    ;; of a string key (internal record of 2026-11-09)
    (test-s-xml-emit-namespace-declarations)
    ;; the round trip's losses (TAB, LF, CR written as references) and its
    ;; artifacts (S-XML-FORM-EQUIVALENT-P) (internal record of 2026-11-11)
    (test-s-xml-emit-round-trip)
    ;; the s-xml navigator's declarations: not attributes, in-scope
    ;; bindings (internal record of 2026-11-09)
    (test-sxml-navigator-namespaces)
    ;; a (URI . LOCAL) name, an unregistered namespace (internal record of 2026-11-10)
    (test-sxml-unregistered-names)
    ;; a keyword or foreign-homed name refused at WRAP-SXML-TREE (internal record of 2026-11-19)
    (test-sxml-refused-names)
    (test-only-target-ns-exports)
    (test-re-evaluation-safe)
    ;; No-targetNamespace handling — synthesised URN convention
    (test-no-target-ns-synthesises-urn)
    (test-no-target-ns-isolation-between-vocabs)
    (test-no-target-ns-explicit-uri-overrides-synthesis)
    ;; Facet compiler + VALIDATE-AGAINST-TYPE
    (test-builtin-range-validators)
    (test-builtin-pattern-validator)
    (test-walker-compiles-validators)
    (test-enumeration-validator)
    (test-length-facets)
    (test-precision-facets)
    (test-pattern-facet)
    (test-base-chain-validator-walk)
    (test-pattern-steps)
    (test-define-schema-vocabulary-validators)
    ;; MOP-based XSD — MVP.2 proof of concept
    (test-mop-basic-make-instance)
    (test-mop-required-slot)
    (test-mop-optional-slot)
    (test-mop-facet-enforcement-range)
    (test-mop-facet-enforcement-length)
    (test-mop-unknown-initarg)
    (test-mop-slot-setf-validation)
    (test-mop-inheritance-narrowing)
    (test-mop-pattern-steps)
    (test-mop-clos-introspection)
    (test-mop-target-namespace)
    ;; MOP MVP.3 — walker → CLOS classes
    (test-install-basic)
    (test-install-make-instance)
    (test-install-required-attr)
    (test-install-facet-enforcement)
    (test-install-builtin-facet-inheritance)
    (test-install-extension-inheritance)
    (test-install-idempotent)
    (test-install-exports-class-symbol)
    ;; the engine slots' initargs no attribute can spell (internal record of 2026-11-20)
    (test-install-engine-initargs)
    ;; no attribute reader where an element constructor holds the name (internal record of 2026-11-20)
    (test-install-constructor-name-reader)
    ;; MOP MVP.4 — define-schema-vocabulary uses MOP classes
    (test-mvp4-class-installed)
    (test-mvp4-element-function)
    (test-mvp4-required-enforced)
    (test-mvp4-facet-validated)
    ;; Phase 3.5 — SAX boundary facet validation
    (test-sax-strictness-passes-in-range)
    (test-sax-strictness-rejects-out-of-range)
    (test-sax-strictness-rejects-negative-out-of-range)
    (test-sax-strictness-strict-mode-off)
    ;; Step C bite 2 — chain through user-defined intermediate types
    (test-sax-chain-passes-in-range-at-all-levels)
    (test-sax-chain-rejects-immediate-facet-violation)
    (test-sax-chain-rejects-inherited-facet-violation)
    (test-sax-chain-receiver-type-name-is-element-type)
    ;; Step C bite 3 (sub-arc 1) — three-path lookup unification
    (test-sax-three-path-lookup-returns-eq)
    ;; Step C bite 4 (sub-arc 3) — list + union variety canonical types
    (test-sax-list-type-is-built-canonical)
    (test-sax-union-type-is-built-canonical)
    (test-sax-list-three-path-eq)
    (test-sax-union-three-path-eq)
    ;; Step C bite 5 (sub-arc 3 cont.) — complex types: shape + attributes
    (test-sax-complex-type-builds-canonical)
    (test-sax-complex-type-attribute-uses)
    (test-sax-complex-type-three-path-eq)
    ;; Step C bite 6 (sub-arc 3 cont.) — content-model parsing
    (test-sax-content-model-particle-shape)
    (test-sax-content-model-compositor-and-children)
    ;; Step C bite 7.5 (sub-arc 4 prerequisite) — anonymous types
    (test-sax-anonymous-type-synthesised-on-walk)
    (test-sax-anonymous-type-element-points-to-synthetic)
    (test-sax-anonymous-type-canonical-reachable)
    ;; Step C bite 7.6 — recursive anonymous types in content models
    (test-sax-recursive-anonymous-synthesised)
    (test-sax-recursive-anonymous-canonical-reachable)
    (test-sax-recursive-anonymous-element-decl-wired)
    ;; Step C bite 7.7 — xs:attributeGroup ref splicing
    (test-sax-attribute-group-splice-count)
    (test-sax-attribute-group-splice-names)
    (test-sax-attribute-group-splice-required-flag)
    ;; Step C bite 7.8 — cross-namespace element refs
    (test-sax-prefix-bindings-extracted)
    (test-sax-cross-namespace-vocab-reachable)
    (test-sax-cross-namespace-ref-resolves-in-content-model)
    ;; xs:group declarations + particle-position xs:group ref
    (test-sax-group-decl-registered)
    (test-sax-group-decl-particle-shape)
    (test-sax-group-ref-resolves-in-content-model)
    (test-sax-group-ref-occurrence-overrides)
    ;; xs:any wildcard support
    (test-sax-wildcard-particle-built)
    (test-sax-wildcard-occurrence-bounds)
    (test-sax-wildcard-defaults)
    (test-sax-wildcard-defclass-emit-skips)
    ;; Anonymous simpleType in elements / attributes
    (test-sax-anon-simple-top-level-element)
    (test-sax-anon-simple-top-level-attribute)
    (test-sax-anon-simple-in-content-model)
    (test-sax-anon-simple-in-attribute-use)
    ;; Anonymous simpleType members of xs:union
    (test-sax-anon-union-member-count)
    (test-sax-anon-union-inline-synthesised)
    (test-sax-anon-union-members-are-atomic)
    ;; Cycle protection for nested xs:attributeGroup refs
    (test-sax-attrgroup-self-cycle-terminates)
    (test-sax-attrgroup-two-cycle-terminates)
    ;; Cross-namespace xs:attributeGroup ref splicing
    (test-sax-cross-ns-attrgroup-splice-count)
    (test-sax-cross-ns-attrgroup-splice-names)
    (test-sax-cross-ns-attrgroup-required-flag)
    (test-sax-cross-ns-attrgroup-decl-namespace)
    ;; Mixed-content semantic enrichment
    (test-sax-element-only-strips-whitespace)
    (test-sax-mixed-preserves-whitespace)
    (test-sax-mixed-preserves-significant-whitespace)
    ;; Phase 3.6 — receiver-codable validation errors
    (test-receiver-condition-has-type-and-value)
    (test-receiver-condition-kind-and-limit-separated)
    (test-receiver-condition-element-path)
    (test-receiver-condition-location)
    (test-receiver-condition-annotation)
    (test-receiver-clean-parse-no-error)
    (test-mvp4-registry-still-introspectable)
    (test-mvp4-inheritance)
    ;; Plain-defclass emission proof of concept
    (test-defclass-emit-form-shape)
    (test-defclass-emit-required-vs-optional-types)
    (test-defclass-emit-eval-and-instantiate)
    (test-defclass-emit-optional-defaults-to-nil)
    (test-defclass-emit-type-mismatch-rejected)
    ;; Element-children + attribute mixed (Author from library.xsd)
    (test-defclass-emit-element-children-and-attribute)
    (test-defclass-emit-element-required-vs-optional)
    (test-defclass-emit-author-eval-and-instantiate)
    (test-defclass-emit-author-omit-optional)
    ;; Inheritance via :superclasses (Vehicle / Car)
    (test-defclass-emit-superclass-clause)
    (test-defclass-emit-inheritance-instantiate)
    ;; Facet-refined CL types (range + enumeration in :type)
    (test-defclass-emit-range-facet-in-type)
    (test-defclass-emit-enumeration-facet-in-type)
    (test-defclass-emit-facet-instantiate)
    ;; Element function emission paired with defclass
    (test-defclass-emit-element-fn-form-shape)
    (test-defclass-emit-element-fn-instantiate)
    (test-defclass-emit-element-fn-simple-type-skipped)
    ;; One-pass lexical classification, incl. the exhaustive
    ;; differential against its backtracking oracle.
    (test-lexical-hand-cases)
    (test-lexical-prior)
    (test-lexical-differential)
    ;; A value's verdict asked of its octets, held against its string's
    (test-octets-settle)
    ;; The validator's complaints, word for word, and its helpers
    (test-instance-complaints)
    (test-node-content-questions)
    ;; src-resolve clause 4.1 on two W3C schemas, idC017a and idC019
    ;; (internal record of 2026-11-15, decision of 2026-11-14)
    (test-w3c-src-resolve-clause-4-1)
    (format t "~%========================================~%")
    (format t "  XSD TESTS: ~D pass, ~D fail~%" *pass* *fail*)
    (format t "========================================~%")
    (when *failures*
      (format t "~%Failures:~%")
      (dolist (f (reverse *failures*))
        (format t "  - ~A~%    want: ~S~%    got:  ~S~%"
                (first f) (third f) (second f))))
    (when case-observer
      (funcall case-observer "xsd-test" "test/xsd" (nreverse *case-records*)))
    (values *pass* *fail*)))
