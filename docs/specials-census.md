<!-- made: generated -->
# Specials census — src/eval, src/xslt, src/fn, src/dom, src/xquery, src/xquery-update, src/parser

GENERATED FILE — do not hand-edit. Regenerate with, from the project root:

    sbcl --non-interactive --load ~/quicklisp/setup.lisp \
         --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
         --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
         --eval '(load "tools/specials-census.lisp")' \
         --eval '(specials-census:emit)'

Every `defvar` / `defparameter` in `src/eval/` and `src/xslt/` and `src/fn/` and `src/dom/` and `src/xquery/` and `src/xquery-update/` and `src/parser/`, with every top-level form that mentions it and a class; every eval-time `*special*` also carries a ROLE, the compiler's judgment, declared in `tools/specials-census.lisp` (`*roles*`) and held closed by the gate's `specials-census` suite. See that file's header for what the classes and roles mean and what a mention is.

With them, the 21 specials defined in other directories that those directories mention (`*named-specials*`, held closed by the same suite): `src/coercion-kernel/convert.lisp` `*language-version*`; `src/collation/compare.lisp` `*default-collation*`, `*relative-collation-base*`; `src/protocol/sequences.lisp` `*materialize-limit*`; `src/text/heddle-unicode.lisp` `*pattern-memo-clearer*`; `src/unicode/unicode-database.lisp` `*unicode-version*`; `src/types/registry.lisp` `*ebv-node-predicate*`, `*ebv-sequence-view*`, `*schema-type-labeller*`; `src/vocab/eqname.lisp` `*no-namespace-package*`; `src/vocab/error-kind.lisp` `*code-condition-class-finder*`; `src/xdm-map/hamt.lisp` `*map-key-test*`, `*map-key-canonical*`; `src/xsd/instance-validator.lisp` `*annotating-vocabularies*`, `*element-value-constraint-hook*`, `*type-alternative-test-fn*`, `*assertion-test-fn*`, `*annotate-not-known-elements*`; `src/xsd/registry.lisp` `*builtin-registry*`; `src/xsd/symbol-walker.lisp` `*vocabulary-scope*`; `src/xnum/xnum.lisp` `*numeric-digit-limit*`.

## Summary

| class | count |
|---|---|
| eval-time | 438 |
| compile-time | 61 |
| analysis | 27 |
| memo | 45 |
| declared-constant | 277 |
| unmentioned | 1 |
| **total** | **849** |

Classification lists: analysis files `streamability`, `stream-type`, `static-type`, `stream-usages-derived`; compile-time files `compiler`, `vocabulary`, `attribute-models`, `static-exclusion`, `validate`, `sort-notes`, `ir`, `ir-manifest`, `fn-signatures-derived`, `b2-arith-derived`.

## Roles of the eval-time specials

| role | count | specials |
|---|---|---|
| context-field | 111 | `*adaptive-omit-declaration*`, `*as-conversion-code*`, `*bc-v1-by-declared-type*`, `*boundary-space-preserve*`, `*builtin-with-params*`, `*cdata-text*`, `*cl-qualified-names*`, `*clear-group-at-entry*`, `*construction-mode*`, `*construction-strips-annotations*`, `*copy-element-default-text*`, `*copy-landing*`, `*copy-namespaces*`, `*copy-namespaces-mode*`, `*copy-strips-annotations*`, `*csv-function*`, `*current-component*`, `*current-datetime-pin*`, `*current-instruction*`, `*current-output-uri*`, `*decimal-formats-registry*`, `*deep-equal-collation-strength*`, `*deep-equal-options*`, `*deep-equal-pending*`, `*default-collation*`, `*default-element-namespace*`, `*default-function-namespace*`, `*default-order-empty*`, `*df-internal-frame*`, `*df-standalone*`, `*disable-output-escaping*`, `*displaced-current-value*`, `*document-content*`, `*dtd-id-declarations-sink*`, `*dtd-model*`, `*dtd-validation-sink*`, `*edit-set*`, `*element-namespace-fixed*`, `*element-value-constraint-hook*`, `*enclosing-namespace-declarations*`, `*environment*`, `*final-output-sink*`, `*for-expression-name*`, `*furthest*`, `*furthest-expecting*`, `*generate-prefix*`, `*grammar*`, `*html5-whatwg-corrections*`, `*implicit-namespace-bindings*`, `*in-engine-scope*`, `*in-scope-schema-vocabularies*`, `*in-static-expression*`, `*item-separator*`, `*item-separator-sink*`, `*json-canonical*`, `*json-character-map*`, `*json-duplicates*`, `*json-escape-mode*`, `*json-escape-solidus*`, `*json-fallback-fn*`, `*json-normalization*`, `*json-null*`, `*json-number-format*`, `*json-repertoire*`, `*json-to-xml-duplicates*`, `*language-version*`, `*lazy-function-locals*`, `*ledger*`, `*length*`, `*lexical*`, `*matching-item*`, `*message-namespace-role*`, `*meter*`, `*module-namespaces*`, `*output-xml-version*`, `*pattern-productions*`, `*pending-update-list*`, `*reader-namespaces*`, `*reading-library-file*`, `*reading-profile*`, `*record-type-origin*`, `*revalidation-mode*`, `*scan-decoded-limit*`, `*scan-standalone*`, `*scan-xml-version*`, `*schema-role-scope*`, `*sink*`, `*source*`, `*static-namespace-bindings*`, `*stream-precomputed*`, `*stream-tap-event*`, `*stream-tap-pending*`, `*stream-usage*`, `*streamed-trust*`, `*stylesheet-namespace-nodes*`, `*supplied-value-type-error*`, `*template-call-depth*`, `*template-rule-supplied-params*`, `*temporary-output-state*`, `*try-scope*`, `*undeclared-entities-resolved*`, `*unicode-version*`, `*update-attribute-names*`, `*user-functions*`, `*xpath-1.0-compat*`, `*xpath-runtime*`, `*xqxuf-declared*`, `*xsl-function-depth*`, `*xsl-tail-call-sites*`, `*xslt-current-context*`, `*xslt-functions-visible*` |
| transform-state | 53 | `*annotate-not-known-elements*`, `*annotating-vocabularies*`, `*base-output-uri*`, `*conformance-collector*`, `*constructed-document-p*`, `*cycle-exempt-globals*`, `*defer-global-errors*`, `*dispatch-frames*`, `*document-base-uris*`, `*document-creation-counter*`, `*document-unparsed-entities*`, `*document-uris*`, `*documents-by-uri*`, `*edit-histories*`, `*fxml-tree-creation-orders*`, `*generate-id-documents*`, `*globals-in-progress*`, `*host-guard*`, `*initial-selection-accumulators*`, `*installed-record-types*`, `*instruction-read-documents*`, `*keys-in-flight*`, `*merge-document-accumulators*`, `*module-context-decls*`, `*module-force-queue*`, `*module-instances*`, `*mounted-documents*`, `*non-inheriting-elements*`, `*packages-evaluating-globals*`, `*pending-atomic*`, `*principal-output-spec-override*`, `*principal-uri-claim*`, `*query-schema-registry*`, `*read-borrows*`, `*readings-decided*`, `*result-output-specs*`, `*retrieved-documents*`, `*revalidation-marks*`, `*slice-entity-bases*`, `*snapshot-origins*`, `*source-document-preprocess*`, `*source-document-scope*`, `*stream-has-children*`, `*stream-snapshots*`, `*stylesheet-namespace-scope*`, `*suppress-indentation-case-warned*`, `*synthesised-ns-counter*`, `*top-level-item-seen*`, `*transformation-schemas*`, `*variable-evaluation-errors*`, `*vocabulary-scope*`, `*written-result-uris*`, `*xslt-global-vars*` |
| configuration | 67 | `*arithmetic-strict-mode*`, `*available-collections*`, `*compile-xpath-ir*`, `*configured-schemas*`, `*conformance-location*`, `*default-implicit-timezone-minutes*`, `*default-language*`, `*default-output-version*`, `*document-depth-limit*`, `*document-empty-base-resolves-nothing*`, `*document-failures-ignored*`, `*document-new-name-limit*`, `*document-new-namespace-limit*`, `*dtd-expansion-limit*`, `*dynamic-evaluation-enabled*`, `*edit-history-window*`, `*element-only-paths*`, `*engine-refusal-door*`, `*environment-variables*`, `*evaluation-quota*`, `*extension-elements-withheld*`, `*external-trust-door*`, `*fixed-current-datetime*`, `*fixed-current-value-p*`, `*function-available-xslt10-set*`, `*host-hard-line*`, `*host-language-id-rule*`, `*host-refuse-line*`, `*html-uri-escape-space*`, `*in-memory-tree-byte-limit*`, `*in-memory-tree-record-limit*`, `*internal-size-contract-policy*`, `*interpreter*`, `*materialize-limit*`, `*module-locations*`, `*numeric-digit-limit*`, `*octet-input-enabled*`, `*picture-width-limit*`, `*recursion-stack-reserve*`, `*regex-capture-group-limit*`, `*regex-pattern-length-limit*`, `*safety*`, `*static-error-policy*`, `*stream-execution*`, `*stream-extensions*`, `*stream-producer-timeout*`, `*stream-queue-capacity*`, `*stream-window-octets*`, `*strict-readings*`, `*string-value-arguments-enabled*`, `*template-call-max-depth*`, `*timezone-database-override*`, `*timezone-pack-directory*`, `*trust-environment*`, `*trust-expath-file*`, `*trust-external*`, `*trust-local-files*`, `*tz-localtime-file*`, `*undeclared-entities*`, `*uri-resource-overrides*`, `*warn-on-non-xsd-typed-operand*`, `*xml-character-version*`, `*xsl-assertions-enabled*`, `*xsl-function-max-depth*`, `*xslt-host-language-version*`, `*xslt-processor-version*`, `*xslt10-host-forwards-compatible*` |
| extension-seam | 71 | `*accumulator-hook*`, `*analyze-string-result-annotator*`, `*annotation-content-variety-hook*`, `*annotation-id-kind-hook*`, `*annotation-value-parser*`, `*assertion-test-fn*`, `*attribute-id-kind-fn*`, `*change-recorder*`, `*civil-timezone-resolver*`, `*code-condition-class-finder*`, `*declaration-annotation-readers*`, `*declared-function-providers*`, `*default-attribute-materializer*`, `*document-validation-hook*`, `*dtd-mark-hook*`, `*dynamic-evaluation-reader*`, `*ebv-node-predicate*`, `*ebv-sequence-view*`, `*evaluator-loaded-p*`, `*extension-elements*`, `*extension-function-providers*`, `*external-variable-value*`, `*function-invoke-hook*`, `*function-item-scope*`, `*function-libraries*`, `*function-lookup-hook*`, `*grammar-extensions*`, `*html-parser*`, `*inline-function-static-context*`, `*ir-extension-forms*`, `*json-to-xml-validator*`, `*kind-test-annotation-derives-from-p*`, `*literal-predicates*`, `*loaded-extensions*`, `*map-key-canonical*`, `*map-key-test*`, `*map-or-array-caller*`, `*module-default-settings*`, `*named-function-lookup*`, `*node-atomizer*`, `*option-value-converter*`, `*partial-argument-hook*`, `*processor-version-reader*`, `*profile-closed-cells*`, `*prolog-declaration-readers*`, `*query-extensions*`, `*record-field-converter*`, `*relative-collation-base*`, `*result-delivery-schemes*`, `*safety-reader*`, `*schema-declaration-type-fn*`, `*schema-type-finder*`, `*schema-type-labeller*`, `*serialize-hook*`, `*setter-emitters*`, `*setter-readers*`, `*sourced-document-validator*`, `*stream-source-resolver*`, `*substitution-group-heads-fn*`, `*text-fragment-interpreters*`, `*type-alternative-test-fn*`, `*uri-scheme-handlers*`, `*xinclude-hook*`, `*xpath-1.0-compat-reader*`, `*xsd-validation-hook*`, `*xsl-dynamic-function-filter*`, `*xsl-message-sink*`, `*xsl-original-resolver*`, `*xsl-warning-sink*`, `*xslt-40-function-use-hook*`, `*xslt-only-functions*` |
| debug-hook | 5 | `*discharge-log*`, `*document-order-index-builds*`, `*focus-observer*`, `*stream-degrades*`, `*stream-door-counts*` |
| analysis-state | 12 | `*dynamic-function-reference*`, `*static-argument-check-suppressed*`, `*static-default-function-prefix*`, `*stream-current-group*`, `*stream-inlining*`, `*stream-kernel-head-extra*`, `*stream-normalize-stamps*`, `*stream-type-declines*`, `*stream-under-higher-order*`, `*stream-user-function-rule*`, `*stream-user-function-rule-hook*`, `*stream-user-functions*` |
| compile-time-only | 7 | `*abbreviated-document-node-axis*`, `*compile-element*`, `*extended-lists*`, `*pattern-irs*`, `*static-stylesheet-document*`, `*union-node-test-members*`, `*union-node-test-steps*` |
| registration | 1 | `*reading-switches*` |
| declared-table | 79 | `*actions*`, `*adopted-40-productions*`, `*adopted-xpath-40-productions*`, `*anchor-graph*`, `*array-arg-conventions*`, `*binary-operator-levels*`, `*builtin-allocations*`, `*builtin-item-signatures*`, `*builtin-registry*`, `*charclasses*`, `*clauses*`, `*conformance-causes*`, `*constructor-emitters*`, `*core-flwor-emitter*`, `*default-decimal-format*`, `*derived-fn-options-40*`, `*derived-fn-records-40*`, `*derived-fn-signatures*`, `*derived-fn-signatures-40*`, `*emitters*`, `*engine-fn-arg-conventions*`, `*engine-scope-specials*`, `*findings*`, `*fn-arg-conventions*`, `*fn-signatures*`, `*fn-variadic-signatures*`, `*function-optional-defaults*`, `*globals-in-own-scope*`, `*grammar-notes*`, `*grammar-prose*`, `*grammar-xpath-31*`, `*grammar-xpath-40*`, `*html-boolean-attributes*`, `*html-boolean-global-attributes*`, `*html-empty-content-model-names*`, `*html-formatted-element-names*`, `*html-inline-element-names*`, `*html-raw-text-element-names*`, `*html-uri-attribute-names*`, `*html-void-element-names*`, `*iri-to-uri-safe-punctuation*`, `*map-arg-conventions*`, `*math-arg-conventions*`, `*no-namespace-package*`, `*note-implementations*`, `*number-format-zero-pairings*`, `*octet-input-functions*`, `*operator-preceding-tokens*`, `*overrides*`, `*pd-empty-cards*`, `*pd-empty-eq-table*`, `*pd-empty-eql-table*`, `*pd-empty-equal-table*`, `*pd-empty-type-names*`, `*placeholder-hole*`, `*plural-rules*`, `*printers*`, `*production-order*`, `*productions*`, `*productions-40*`, `*productions-xpath-31*`, `*productions-xpath-40*`, `*prose-order*`, `*rbnf-locales*`, `*rbnf-rule-set-order*`, `*reserved-function-names*`, `*reserved-function-names-40*`, `*spec-rules*`, `*static-global-sources*`, `*terminal-classes*`, `*terminal-classes-40*`, `*unreserved-name-keywords-40*`, `*xmlns-package*`, `*xpath-axis-keywords*`, `*xsd-type-predicates*`, `*xslt-coercion-host*`, `*xslt-element-names*`, `*xslt-fn-signatures*`, `*xslt-instruction-names*` |
| memo | 32 | `*admitted-documents*`, `*as-plan-recent*`, `*as-plan-recent-next*`, `*builtin-record-entries*`, `*builtin-record-references*`, `*cast-target-family-table*`, `*compiled-ir-front*`, `*derived-table-prefixes*`, `*document-order-index*`, `*document-variants*`, `*dtd-valid-documents*`, `*empty-binds-default-positions*`, `*fn-40-only-symbols*`, `*fn-40-only-table*`, `*fn-40-return-types*`, `*fn-signature-index*`, `*fn-signature-index-40*`, `*foreign-origins*`, `*interned-variables-last*`, `*key-index-representatives*`, `*namespace-nodes*`, `*number-symbols*`, `*sequence-vector-last*`, `*stream-focus-bodies*`, `*stream-group-map-ctors*`, `*stream-group-plans*`, `*stream-kernel-plans*`, `*stream-snapshot-irs*`, `*xdm-empty-scope*`, `*xsd-validated-documents*`, `*xslt-40-declared-versions*`, `*xslt-40-functions-reported*` |
| **unroled** | **0** |  |

The `context-field` row is the implicit context a compiled stylesheet must pass explicitly, beside the 16 slots of `xpath-runtime`.

## The engine scope (`with-engine-scope`)

The 102 eval-time specials a run writes to their GLOBAL value — nothing binds them anywhere, and a definition sets them (`setf-global`) or writes into their value (`mutated-global`) — and the judgment `*engine-scope*` in `tools/specials-census.lisp` makes of each (internal record of 2026-11-19): `fresh`, bound to a fresh value at the outermost engine entry by `with-engine-scope` (`src/dom/engine-scope.lisp`), or SHARED for the reason named — `registration` (written at load, read by every request), `memo` (contents a function of the key), `object-keyed` (a property of an object that outlives the call), `compile-to-run` (filed by a compile, read by a later transform), `caller-owned` (bound by the caller, read after the call), `identity-allocator` (the creation counter tree order comes from). The suite holds the list closed and the `fresh` rows equal to the macro's table.

| judgment | count |
|---|---|
| fresh | 5 |
| registration | 44 |
| memo | 24 |
| object-keyed | 18 |
| compile-to-run | 5 |
| caller-owned | 5 |
| identity-allocator | 1 |

| special | written | judgment |
|---|---|---|
| `*actions*` | mutated-global | registration |
| `*admitted-documents*` | mutated-global | object-keyed |
| `*adopted-40-productions*` | mutated-global | registration |
| `*adopted-xpath-40-productions*` | mutated-global | registration |
| `*anchor-graph*` | mutated-global | registration |
| `*as-plan-recent-next*` | setf-global | memo |
| `*builtin-item-signatures*` | mutated-global | memo |
| `*builtin-record-entries*` | setf-global | memo |
| `*cast-target-family-table*` | setf-global | memo |
| `*charclasses*` | mutated-global | memo |
| `*clauses*` | mutated-global | registration |
| `*constructed-document-p*` | mutated-global | object-keyed |
| `*current-instruction*` | setf-global | fresh |
| `*declaration-annotation-readers*` | setf-global | registration |
| `*declared-function-providers*` | setf-global | registration |
| `*derived-table-prefixes*` | setf-global | memo |
| `*document-base-uris*` | mutated-global | object-keyed |
| `*document-creation-counter*` | setf-global | identity-allocator |
| `*document-order-index-builds*` | setf-global | caller-owned |
| `*document-unparsed-entities*` | mutated-global | object-keyed |
| `*document-uris*` | mutated-global | object-keyed |
| `*dtd-valid-documents*` | mutated-global | object-keyed |
| `*edit-histories*` | mutated-global | object-keyed |
| `*emitters*` | mutated-global | registration |
| `*empty-binds-default-positions*` | mutated-global | memo |
| `*extension-elements*` | setf-global | registration |
| `*extension-function-providers*` | setf-global | registration |
| `*findings*` | setf-global | registration |
| `*fn-40-only-symbols*` | setf-global | memo |
| `*fn-40-only-table*` | setf-global | memo |
| `*fn-40-return-types*` | setf-global | memo |
| `*fn-signature-index*` | setf-global | memo |
| `*fn-signature-index-40*` | setf-global | memo |
| `*fn-signatures*` | setf-global | registration |
| `*fn-variadic-signatures*` | setf-global | registration |
| `*foreign-origins*` | mutated-global | object-keyed |
| `*function-libraries*` | setf-global | registration |
| `*function-optional-defaults*` | mutated-global | compile-to-run |
| `*fxml-tree-creation-orders*` | mutated-global | object-keyed |
| `*globals-in-own-scope*` | mutated-global | compile-to-run |
| `*grammar-extensions*` | setf-global | registration |
| `*grammar-notes*` | setf-global | registration |
| `*grammar-prose*` | mutated-global | registration |
| `*grammar-xpath-40*` | mutated-global | registration |
| `*inline-function-static-context*` | setf-global | registration |
| `*interned-variables-last*` | setf-global | memo |
| `*ir-extension-forms*` | mutated-global | registration |
| `*key-index-representatives*` | mutated-global | object-keyed |
| `*module-default-settings*` | setf-global | registration |
| `*mounted-documents*` | setf-global | object-keyed |
| `*namespace-nodes*` | mutated-global | object-keyed |
| `*non-inheriting-elements*` | mutated-global | object-keyed |
| `*note-implementations*` | setf-global | registration |
| `*number-symbols*` | setf-global | memo |
| `*overrides*` | mutated-global | registration |
| `*pending-atomic*` | mutated-global | fresh |
| `*plural-rules*` | mutated-global | memo |
| `*printers*` | mutated-global | registration |
| `*production-order*` | setf-global | registration |
| `*productions*` | mutated-global | registration |
| `*productions-40*` | mutated-global | registration |
| `*productions-xpath-31*` | mutated-global | registration |
| `*productions-xpath-40*` | mutated-global | registration |
| `*prolog-declaration-readers*` | setf-global | registration |
| `*prose-order*` | setf-global | registration |
| `*query-extensions*` | setf-global | registration |
| `*rbnf-locales*` | mutated-global | memo |
| `*rbnf-rule-set-order*` | mutated-global | memo |
| `*reading-switches*` | setf-global | registration |
| `*reserved-function-names*` | setf-global | registration |
| `*reserved-function-names-40*` | setf-global | registration |
| `*result-delivery-schemes*` | mutated-global | registration |
| `*result-output-specs*` | mutated-global | object-keyed |
| `*sequence-vector-last*` | setf-global | memo |
| `*setter-emitters*` | setf-global | registration |
| `*setter-readers*` | setf-global | registration |
| `*slice-entity-bases*` | mutated-global | object-keyed |
| `*spec-rules*` | mutated-global | registration |
| `*static-global-sources*` | mutated-global | compile-to-run |
| `*stream-degrades*` | mutated-global | caller-owned |
| `*stream-door-counts*` | mutated-global | caller-owned |
| `*stream-focus-bodies*` | mutated-global | memo |
| `*stream-group-map-ctors*` | mutated-global | memo |
| `*stream-group-plans*` | mutated-global | memo |
| `*stream-has-children*` | mutated-global | object-keyed |
| `*stream-kernel-plans*` | mutated-global | memo |
| `*stream-snapshot-irs*` | mutated-global | memo |
| `*stream-snapshots*` | mutated-global | object-keyed |
| `*suppress-indentation-case-warned*` | mutated-global | fresh |
| `*terminal-classes*` | mutated-global | registration |
| `*terminal-classes-40*` | setf-global | registration |
| `*text-fragment-interpreters*` | mutated-global | registration |
| `*top-level-item-seen*` | mutated-global | fresh |
| `*unreserved-name-keywords-40*` | setf-global | registration |
| `*uri-scheme-handlers*` | mutated-global | registration |
| `*variable-evaluation-errors*` | mutated-global | fresh |
| `*xdm-empty-scope*` | setf-global | memo |
| `*xsd-validated-documents*` | mutated-global | object-keyed |
| `*xsl-message-sink*` | mutated-global | caller-owned |
| `*xsl-warning-sink*` | mutated-global | caller-owned |
| `*xslt-40-declared-versions*` | mutated-global | compile-to-run |
| `*xslt-40-functions-reported*` | mutated-global | compile-to-run |

## Reach of the eval-time specials

How far each eval-time special reaches: `readers`, `binders` and `setters` are the functions the compiler's cross-reference data records as referencing, binding or setting it (a local function or lambda counted as the definition it lives in); `directories` are the src/ directories of the forms that mention it; `depth` is the longest of the shortest call distances from a binder to a reader it reaches over the compiler's call edges (up to 8 calls), with how many readers a binder reaches. Only functions defined in the files this census reads, and that its systems (`*reach-systems*`) hold, count, so the page is the same in every image that can run it: a reader in another directory, or in an optional extension such as src/xquery-update, is not seen. By role, as `*roles*` gives it.

| special | role | readers | binders | setters | directories | depth (readers reached) |
|---|---|---:|---:|---:|---|---|
| `*adaptive-omit-declaration*` | context-field | 1 | 1 | 0 | 1: src/xslt | 3 (1) |
| `*as-conversion-code*` | context-field | 3 | 11 | 0 | 1: src/xslt | 2 (2) |
| `*bc-v1-by-declared-type*` | context-field | 1 | 1 | 0 | 1: src/eval | 2 (1) |
| `*boundary-space-preserve*` | context-field | 1 | 0 | 0 | 1: src/xquery | — |
| `*builtin-with-params*` | context-field | 1 | 2 | 0 | 1: src/xslt | — |
| `*cdata-text*` | context-field | 1 | 1 | 0 | 1: src/xslt | 3 (1) |
| `*cl-qualified-names*` | context-field | 1 | 0 | 0 | 1: src/parser | — |
| `*clear-group-at-entry*` | context-field | 2 | 3 | 0 | 1: src/xslt | 1 (1) |
| `*construction-mode*` | context-field | 4 | 1 | 0 | 2: src/xquery, src/xquery-update | 7 (4) |
| `*construction-strips-annotations*` | context-field | 10 | 19 | 0 | 4: src/dom, src/fn, src/xquery, src/xslt | 8 (8) |
| `*copy-element-default-text*` | context-field | 3 | 1 | 0 | 2: src/dom, src/xslt | 6 (3) |
| `*copy-landing*` | context-field | 5 | 3 | 0 | 3: src/dom, src/xquery, src/xquery-update | 4 (3) |
| `*copy-namespaces*` | context-field | 4 | 4 | 0 | 1: src/xslt | 3 (3) |
| `*copy-namespaces-mode*` | context-field | 3 | 1 | 0 | 2: src/xquery, src/xquery-update | 5 (3) |
| `*copy-strips-annotations*` | context-field | 6 | 6 | 0 | 4: src/dom, src/fn, src/xquery, src/xslt | 5 (6) |
| `*csv-function*` | context-field | 3 | 3 | 0 | 1: src/fn | 3 (1) |
| `*current-component*` | context-field | 4 | 5 | 0 | 1: src/xslt | 5 (1) |
| `*current-datetime-pin*` | context-field | 3 | 3 | 0 | 4: src/eval, src/fn, src/xquery, src/xslt | — |
| `*current-instruction*` | context-field | 2 | 0 | 1 | 1: src/xslt | — |
| `*current-output-uri*` | context-field | 1 | 8 | 0 | 3: src/eval, src/fn, src/xslt | — |
| `*decimal-formats-registry*` | context-field | 1 | 2 | 0 | 3: src/fn, src/xquery, src/xslt | — |
| `*deep-equal-collation-strength*` | context-field | 3 | 1 | 0 | 1: src/fn | 5 (3) |
| `*deep-equal-options*` | context-field | 13 | 1 | 0 | 1: src/fn | 7 (13) |
| `*deep-equal-pending*` | context-field | 1 | 2 | 0 | 1: src/fn | — |
| `*default-collation*` | context-field | 3 | 8 | 0 | 4: src/eval, src/fn, src/xquery, src/xslt | 1 (1) |
| `*default-element-namespace*` | context-field | 30 | 15 | 0 | 4: src/dom, src/eval, src/xquery, src/xslt | 8 (15) |
| `*default-function-namespace*` | context-field | 2 | 3 | 0 | 1: src/xquery | 5 (1) |
| `*default-order-empty*` | context-field | 1 | 1 | 0 | 1: src/xquery | 5 (1) |
| `*df-internal-frame*` | context-field | 3 | 1 | 0 | 1: src/dom | 2 (3) |
| `*df-standalone*` | context-field | 1 | 1 | 0 | 1: src/dom | 3 (1) |
| `*disable-output-escaping*` | context-field | 1 | 2 | 0 | 1: src/xslt | 1 (1) |
| `*displaced-current-value*` | context-field | 1 | 1 | 0 | 1: src/xquery | 1 (1) |
| `*document-content*` | context-field | 1 | 5 | 0 | 1: src/xslt | 2 (1) |
| `*dtd-id-declarations-sink*` | context-field | 1 | 1 | 0 | 1: src/dom | 2 (1) |
| `*dtd-model*` | context-field | 25 | 4 | 0 | 1: src/dom | 8 (23) |
| `*dtd-validation-sink*` | context-field | 1 | 3 | 0 | 2: src/dom, src/fn | — |
| `*edit-set*` | context-field | 26 | 1 | 0 | 1: src/dom | 1 (2) |
| `*element-namespace-fixed*` | context-field | 2 | 2 | 0 | 1: src/xquery | 5 (2) |
| `*element-value-constraint-hook*` | context-field | 0 | 1 | 0 | 1: src/xslt | — |
| `*enclosing-namespace-declarations*` | context-field | 3 | 2 | 0 | 1: src/xquery | 1 (2) |
| `*environment*` | context-field | 8 | 1 | 0 | 4: src/eval, src/xquery, src/xquery-update, src/xslt | — |
| `*final-output-sink*` | context-field | 1 | 3 | 0 | 1: src/xslt | 5 (1) |
| `*for-expression-name*` | context-field | 1 | 3 | 0 | 3: src/eval, src/xquery, src/xslt | 4 (1) |
| `*furthest*` | context-field | 2 | 2 | 1 | 1: src/xquery | 3 (1) |
| `*furthest-expecting*` | context-field | 2 | 2 | 1 | 1: src/xquery | 3 (1) |
| `*generate-prefix*` | context-field | 1 | 2 | 0 | 2: src/eval, src/fn | — |
| `*grammar*` | context-field | 9 | 2 | 0 | 1: src/xquery | 6 (3) |
| `*html5-whatwg-corrections*` | context-field | 2 | 1 | 0 | 1: src/dom | — |
| `*implicit-namespace-bindings*` | context-field | 1 | 3 | 0 | 2: src/dom, src/xslt | 4 (1) |
| `*in-engine-scope*` | context-field | 10 | 1 | 0 | 1: src/dom | — |
| `*in-scope-schema-vocabularies*` | context-field | 17 | 11 | 0 | 4: src/eval, src/xquery, src/xquery-update, src/xslt | 8 (10) |
| `*in-static-expression*` | context-field | 4 | 3 | 0 | 3: src/eval, src/fn, src/xslt | 6 (2) |
| `*item-separator*` | context-field | 4 | 3 | 0 | 1: src/xslt | 5 (3) |
| `*item-separator-sink*` | context-field | 4 | 3 | 0 | 1: src/xslt | 5 (3) |
| `*json-canonical*` | context-field | 4 | 1 | 0 | 1: src/xslt | 4 (4) |
| `*json-character-map*` | context-field | 1 | 1 | 0 | 1: src/xslt | 2 (1) |
| `*json-duplicates*` | context-field | 1 | 1 | 0 | 1: src/fn | 2 (1) |
| `*json-escape-mode*` | context-field | 2 | 2 | 0 | 1: src/fn | 3 (2) |
| `*json-escape-solidus*` | context-field | 1 | 2 | 0 | 2: src/fn, src/xslt | 2 (1) |
| `*json-fallback-fn*` | context-field | 1 | 2 | 0 | 1: src/fn | 4 (1) |
| `*json-normalization*` | context-field | 1 | 1 | 0 | 1: src/xslt | 2 (1) |
| `*json-null*` | context-field | 1 | 1 | 0 | 1: src/fn | 2 (1) |
| `*json-number-format*` | context-field | 2 | 1 | 0 | 1: src/fn | 4 (2) |
| `*json-repertoire*` | context-field | 1 | 1 | 0 | 1: src/xslt | 2 (1) |
| `*json-to-xml-duplicates*` | context-field | 1 | 1 | 0 | 1: src/fn | 3 (1) |
| `*language-version*` | context-field | 165 | 39 | 0 | 5: src/eval, src/fn, src/parser, src/xquery, src/xslt | 8 (110) |
| `*lazy-function-locals*` | context-field | 1 | 3 | 0 | 1: src/xslt | 2 (1) |
| `*ledger*` | context-field | 39 | 2 | 0 | 3: src/dom, src/eval, src/xslt | 8 (20) |
| `*length*` | context-field | 18 | 3 | 0 | 1: src/xquery | 4 (5) |
| `*lexical*` | context-field | 2 | 4 | 0 | 1: src/xquery | 3 (1) |
| `*matching-item*` | context-field | 3 | 1 | 0 | 1: src/xslt | 1 (2) |
| `*message-namespace-role*` | context-field | 1 | 3 | 0 | 3: src/eval, src/fn, src/xquery | 2 (1) |
| `*meter*` | context-field | 19 | 2 | 0 | 3: src/dom, src/eval, src/xslt | 8 (13) |
| `*module-namespaces*` | context-field | 9 | 2 | 0 | 1: src/xquery | — |
| `*output-xml-version*` | context-field | 5 | 1 | 0 | 1: src/dom | 4 (5) |
| `*pattern-productions*` | context-field | 1 | 1 | 0 | 1: src/xquery | 4 (1) |
| `*pending-update-list*` | context-field | 0 | 0 | 0 | 1: src/xquery-update | — |
| `*reader-namespaces*` | context-field | 15 | 6 | 0 | 1: src/xquery | 2 (5) |
| `*reading-library-file*` | context-field | 1 | 3 | 0 | 1: src/xquery | 3 (1) |
| `*reading-profile*` | context-field | 6 | 1 | 0 | 2: src/dom, src/xslt | — |
| `*record-type-origin*` | context-field | 1 | 1 | 0 | 2: src/parser, src/xquery | — |
| `*revalidation-mode*` | context-field | 0 | 0 | 0 | 1: src/xquery-update | — |
| `*scan-decoded-limit*` | context-field | 1 | 2 | 0 | 1: src/dom | 2 (1) |
| `*scan-standalone*` | context-field | 1 | 1 | 1 | 1: src/dom | — |
| `*scan-xml-version*` | context-field | 5 | 2 | 0 | 1: src/dom | 5 (4) |
| `*schema-role-scope*` | context-field | 5 | 2 | 0 | 1: src/xslt | — |
| `*sink*` | context-field | 57 | 42 | 0 | 5: src/dom, src/eval, src/fn, src/xquery, src/xslt | 6 (42) |
| `*source*` | context-field | 26 | 7 | 0 | 1: src/xquery | 4 (8) |
| `*static-namespace-bindings*` | context-field | 47 | 35 | 0 | 6: src/dom, src/eval, src/fn, src/xquery, src/xquery-update, src/xslt | 6 (11) |
| `*stream-precomputed*` | context-field | 3 | 2 | 0 | 1: src/xslt | 6 (3) |
| `*stream-tap-event*` | context-field | 1 | 1 | 0 | 1: src/dom | — |
| `*stream-tap-pending*` | context-field | 2 | 1 | 2 | 1: src/dom | — |
| `*stream-usage*` | context-field | 3 | 15 | 0 | 1: src/xslt | 2 (2) |
| `*streamed-trust*` | context-field | 2 | 1 | 0 | 1: src/dom | 7 (1) |
| `*stylesheet-namespace-nodes*` | context-field | 5 | 2 | 0 | 2: src/dom, src/xslt | 5 (5) |
| `*supplied-value-type-error*` | context-field | 3 | 1 | 0 | 1: src/xquery | 5 (3) |
| `*template-call-depth*` | context-field | 4 | 3 | 0 | 1: src/xslt | 3 (1) |
| `*template-rule-supplied-params*` | context-field | 1 | 1 | 0 | 1: src/xslt | 8 (1) |
| `*temporary-output-state*` | context-field | 2 | 6 | 0 | 1: src/xslt | 6 (2) |
| `*try-scope*` | context-field | 5 | 8 | 0 | 2: src/xquery, src/xslt | — |
| `*undeclared-entities-resolved*` | context-field | 2 | 1 | 0 | 1: src/dom | — |
| `*unicode-version*` | context-field | 1 | 0 | 0 | 1: src/fn | — |
| `*update-attribute-names*` | context-field | 1 | 2 | 0 | 1: src/fn | 3 (1) |
| `*user-functions*` | context-field | 7 | 8 | 0 | 1: src/xquery | 2 (1) |
| `*xpath-1.0-compat*` | context-field | 18 | 5 | 0 | 1: src/eval | 7 (16) |
| `*xpath-runtime*` | context-field | 101 | 56 | 0 | 4: src/eval, src/fn, src/xquery, src/xslt | 6 (20) |
| `*xqxuf-declared*` | context-field | 0 | 0 | 0 | 1: src/xquery-update | — |
| `*xsl-function-depth*` | context-field | 1 | 1 | 0 | 1: src/xslt | — |
| `*xsl-tail-call-sites*` | context-field | 0 | 1 | 0 | 2: src/eval, src/xslt | — |
| `*xslt-current-context*` | context-field | 1 | 1 | 0 | 2: src/fn, src/xslt | — |
| `*xslt-functions-visible*` | context-field | 6 | 3 | 0 | 3: src/eval, src/xquery, src/xslt | 7 (5) |
| `*annotate-not-known-elements*` | transform-state | 0 | 4 | 0 | 2: src/xquery, src/xslt | — |
| `*annotating-vocabularies*` | transform-state | 1 | 0 | 0 | 1: src/eval | — |
| `*base-output-uri*` | transform-state | 5 | 2 | 0 | 1: src/xslt | 8 (5) |
| `*conformance-collector*` | transform-state | 4 | 1 | 0 | 1: src/dom | — |
| `*constructed-document-p*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*cycle-exempt-globals*` | transform-state | 2 | 1 | 0 | 1: src/xslt | 1 (1) |
| `*defer-global-errors*` | transform-state | 2 | 2 | 0 | 1: src/xslt | 1 (1) |
| `*dispatch-frames*` | transform-state | 1 | 1 | 1 | 1: src/xslt | — |
| `*document-base-uris*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*document-creation-counter*` | transform-state | 8 | 0 | 7 | 2: src/dom, src/fn | — |
| `*document-unparsed-entities*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*document-uris*` | transform-state | 3 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*documents-by-uri*` | transform-state | 7 | 4 | 0 | 4: src/eval, src/fn, src/xquery, src/xslt | 4 (3) |
| `*edit-histories*` | transform-state | 2 | 0 | 0 | 1: src/dom | — |
| `*fxml-tree-creation-orders*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*generate-id-documents*` | transform-state | 3 | 3 | 0 | 4: src/eval, src/fn, src/xquery, src/xslt | — |
| `*globals-in-progress*` | transform-state | 2 | 1 | 0 | 1: src/xslt | 1 (1) |
| `*host-guard*` | transform-state | 8 | 0 | 0 | 1: src/dom | — |
| `*initial-selection-accumulators*` | transform-state | 4 | 3 | 1 | 1: src/xslt | 4 (1) |
| `*installed-record-types*` | transform-state | 3 | 2 | 0 | 2: src/eval, src/xquery | 8 (2) |
| `*instruction-read-documents*` | transform-state | 1 | 1 | 0 | 1: src/xslt | — |
| `*keys-in-flight*` | transform-state | 1 | 1 | 0 | 1: src/fn | — |
| `*merge-document-accumulators*` | transform-state | 2 | 1 | 1 | 1: src/xslt | 1 (1) |
| `*module-context-decls*` | transform-state | 2 | 1 | 1 | 1: src/xquery | 2 (2) |
| `*module-force-queue*` | transform-state | 2 | 2 | 1 | 1: src/xquery | — |
| `*module-instances*` | transform-state | 2 | 2 | 0 | 1: src/xquery | 1 (1) |
| `*mounted-documents*` | transform-state | 2 | 0 | 1 | 1: src/dom | — |
| `*non-inheriting-elements*` | transform-state | 4 | 0 | 0 | 1: src/dom | — |
| `*packages-evaluating-globals*` | transform-state | 4 | 1 | 0 | 1: src/xslt | 8 (1) |
| `*pending-atomic*` | transform-state | 3 | 0 | 0 | 1: src/xslt | — |
| `*principal-output-spec-override*` | transform-state | 2 | 2 | 2 | 1: src/xslt | 8 (2) |
| `*principal-uri-claim*` | transform-state | 4 | 2 | 0 | 1: src/xslt | 7 (4) |
| `*query-schema-registry*` | transform-state | 3 | 1 | 0 | 1: src/xquery | — |
| `*read-borrows*` | transform-state | 2 | 1 | 0 | 2: src/dom, src/xquery-update | — |
| `*readings-decided*` | transform-state | 1 | 1 | 0 | 1: src/dom | — |
| `*result-output-specs*` | transform-state | 2 | 0 | 0 | 1: src/xslt | — |
| `*retrieved-documents*` | transform-state | 2 | 3 | 0 | 2: src/fn, src/xslt | 4 (1) |
| `*revalidation-marks*` | transform-state | 0 | 0 | 0 | 1: src/xquery-update | — |
| `*slice-entity-bases*` | transform-state | 3 | 0 | 0 | 1: src/dom | — |
| `*snapshot-origins*` | transform-state | 7 | 2 | 0 | 2: src/fn, src/xslt | 1 (2) |
| `*source-document-preprocess*` | transform-state | 2 | 2 | 0 | 2: src/fn, src/xslt | 4 (1) |
| `*source-document-scope*` | transform-state | 3 | 3 | 0 | 2: src/fn, src/xslt | 2 (1) |
| `*stream-has-children*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*stream-snapshots*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*stylesheet-namespace-scope*` | transform-state | 1 | 1 | 0 | 2: src/dom, src/xslt | 3 (1) |
| `*suppress-indentation-case-warned*` | transform-state | 1 | 0 | 0 | 1: src/dom | — |
| `*synthesised-ns-counter*` | transform-state | 1 | 1 | 1 | 1: src/xslt | 7 (1) |
| `*top-level-item-seen*` | transform-state | 1 | 0 | 0 | 1: src/xslt | — |
| `*transformation-schemas*` | transform-state | 1 | 1 | 0 | 1: src/xslt | 5 (1) |
| `*variable-evaluation-errors*` | transform-state | 4 | 0 | 0 | 1: src/xslt | — |
| `*vocabulary-scope*` | transform-state | 9 | 10 | 0 | 2: src/xquery, src/xslt | 3 (3) |
| `*written-result-uris*` | transform-state | 2 | 1 | 0 | 2: src/fn, src/xslt | — |
| `*xslt-global-vars*` | transform-state | 12 | 7 | 0 | 1: src/xslt | 6 (5) |
| `*arithmetic-strict-mode*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*available-collections*` | configuration | 4 | 0 | 0 | 1: src/fn | — |
| `*compile-xpath-ir*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*configured-schemas*` | configuration | 4 | 0 | 0 | 1: src/xslt | — |
| `*conformance-location*` | configuration | 2 | 1 | 0 | 1: src/dom | — |
| `*default-implicit-timezone-minutes*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*default-language*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*default-output-version*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*document-depth-limit*` | configuration | 5 | 1 | 0 | 2: src/dom, src/fn | — |
| `*document-empty-base-resolves-nothing*` | configuration | 2 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*document-failures-ignored*` | configuration | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*document-new-name-limit*` | configuration | 2 | 1 | 0 | 2: src/dom, src/fn | — |
| `*document-new-namespace-limit*` | configuration | 2 | 1 | 0 | 2: src/dom, src/fn | — |
| `*dtd-expansion-limit*` | configuration | 2 | 0 | 0 | 1: src/dom | — |
| `*dynamic-evaluation-enabled*` | configuration | 6 | 3 | 0 | 1: src/xslt | 7 (3) |
| `*edit-history-window*` | configuration | 2 | 0 | 0 | 1: src/dom | — |
| `*element-only-paths*` | configuration | 4 | 0 | 0 | 2: src/dom, src/eval | — |
| `*engine-refusal-door*` | configuration | 1 | 3 | 0 | 3: src/dom, src/fn, src/xslt | 3 (1) |
| `*environment-variables*` | configuration | 2 | 0 | 0 | 1: src/fn | — |
| `*evaluation-quota*` | configuration | 5 | 1 | 0 | 3: src/dom, src/fn, src/xquery-update | — |
| `*extension-elements-withheld*` | configuration | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*external-trust-door*` | configuration | 1 | 2 | 0 | 1: src/fn | — |
| `*fixed-current-datetime*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*fixed-current-value-p*` | configuration | 3 | 3 | 0 | 4: src/eval, src/fn, src/xquery, src/xslt | 3 (1) |
| `*function-available-xslt10-set*` | configuration | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*host-hard-line*` | configuration | 1 | 0 | 0 | 1: src/dom | — |
| `*host-language-id-rule*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*host-refuse-line*` | configuration | 1 | 0 | 0 | 1: src/dom | — |
| `*html-uri-escape-space*` | configuration | 3 | 0 | 0 | 2: src/dom, src/xslt | — |
| `*in-memory-tree-byte-limit*` | configuration | 4 | 0 | 0 | 1: src/dom | — |
| `*in-memory-tree-record-limit*` | configuration | 4 | 0 | 0 | 1: src/dom | — |
| `*internal-size-contract-policy*` | configuration | 1 | 0 | 0 | 1: src/dom | — |
| `*interpreter*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*materialize-limit*` | configuration | 3 | 0 | 0 | 1: src/eval | — |
| `*module-locations*` | configuration | 1 | 0 | 0 | 1: src/xquery | — |
| `*numeric-digit-limit*` | configuration | 3 | 1 | 0 | 2: src/fn, src/parser | — |
| `*octet-input-enabled*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*picture-width-limit*` | configuration | 2 | 1 | 0 | 1: src/fn | — |
| `*recursion-stack-reserve*` | configuration | 4 | 0 | 0 | 3: src/dom, src/eval, src/xquery | — |
| `*regex-capture-group-limit*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*regex-pattern-length-limit*` | configuration | 1 | 0 | 0 | 1: src/fn | — |
| `*safety*` | configuration | 2 | 0 | 0 | 1: src/eval | — |
| `*static-error-policy*` | configuration | 7 | 1 | 0 | 1: src/xslt | 8 (7) |
| `*stream-execution*` | configuration | 8 | 2 | 0 | 1: src/xslt | 7 (3) |
| `*stream-extensions*` | configuration | 4 | 5 | 0 | 2: src/eval, src/xslt | 2 (1) |
| `*stream-producer-timeout*` | configuration | 1 | 0 | 0 | 1: src/dom | — |
| `*stream-queue-capacity*` | configuration | 2 | 0 | 0 | 1: src/dom | — |
| `*stream-window-octets*` | configuration | 3 | 0 | 0 | 1: src/dom | — |
| `*strict-readings*` | configuration | 9 | 2 | 0 | 3: src/dom, src/eval, src/fn | 5 (3) |
| `*string-value-arguments-enabled*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*template-call-max-depth*` | configuration | 3 | 0 | 0 | 1: src/xslt | — |
| `*timezone-database-override*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*timezone-pack-directory*` | configuration | 2 | 0 | 0 | 1: src/eval | — |
| `*trust-environment*` | configuration | 3 | 3 | 0 | 2: src/dom, src/fn | — |
| `*trust-expath-file*` | configuration | 1 | 3 | 0 | 3: src/dom, src/fn, src/xquery-update | — |
| `*trust-external*` | configuration | 6 | 6 | 0 | 2: src/dom, src/fn | 7 (1) |
| `*trust-local-files*` | configuration | 7 | 3 | 0 | 3: src/dom, src/fn, src/xslt | — |
| `*tz-localtime-file*` | configuration | 3 | 0 | 0 | 1: src/eval | — |
| `*undeclared-entities*` | configuration | 2 | 1 | 0 | 1: src/dom | 3 (1) |
| `*uri-resource-overrides*` | configuration | 2 | 0 | 0 | 2: src/fn, src/xquery | — |
| `*warn-on-non-xsd-typed-operand*` | configuration | 1 | 0 | 0 | 1: src/eval | — |
| `*xml-character-version*` | configuration | 7 | 4 | 0 | 3: src/fn, src/xquery, src/xslt | 7 (6) |
| `*xsl-assertions-enabled*` | configuration | 1 | 1 | 0 | 1: src/xslt | 7 (1) |
| `*xsl-function-max-depth*` | configuration | 1 | 0 | 0 | 1: src/xslt | — |
| `*xslt-host-language-version*` | configuration | 2 | 2 | 0 | 1: src/xslt | 5 (1) |
| `*xslt-processor-version*` | configuration | 8 | 1 | 0 | 2: src/eval, src/xslt | 7 (5) |
| `*xslt10-host-forwards-compatible*` | configuration | 1 | 0 | 0 | 1: src/xslt | — |
| `*accumulator-hook*` | extension-seam | 1 | 1 | 0 | 2: src/fn, src/xslt | — |
| `*analyze-string-result-annotator*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*annotation-content-variety-hook*` | extension-seam | 1 | 0 | 0 | 2: src/dom, src/eval | — |
| `*annotation-id-kind-hook*` | extension-seam | 1 | 0 | 0 | 2: src/dom, src/eval | — |
| `*annotation-value-parser*` | extension-seam | 2 | 0 | 0 | 2: src/dom, src/eval | — |
| `*assertion-test-fn*` | extension-seam | 1 | 0 | 0 | 1: src/eval | — |
| `*attribute-id-kind-fn*` | extension-seam | 4 | 0 | 0 | 2: src/eval, src/fn | — |
| `*change-recorder*` | extension-seam | 7 | 0 | 0 | 1: src/dom | — |
| `*civil-timezone-resolver*` | extension-seam | 1 | 0 | 0 | 1: src/eval | — |
| `*code-condition-class-finder*` | extension-seam | 0 | 0 | 0 | 1: src/eval | — |
| `*declaration-annotation-readers*` | extension-seam | 2 | 0 | 1 | 1: src/xquery | — |
| `*declared-function-providers*` | extension-seam | 5 | 0 | 2 | 1: src/eval | — |
| `*default-attribute-materializer*` | extension-seam | 3 | 0 | 0 | 2: src/dom, src/eval | — |
| `*document-validation-hook*` | extension-seam | 1 | 1 | 0 | 2: src/fn, src/xslt | — |
| `*dtd-mark-hook*` | extension-seam | 2 | 2 | 0 | 1: src/dom | 4 (2) |
| `*dynamic-evaluation-reader*` | extension-seam | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*ebv-node-predicate*` | extension-seam | 0 | 0 | 0 | 1: src/fn | — |
| `*ebv-sequence-view*` | extension-seam | 0 | 0 | 0 | 1: src/fn | — |
| `*evaluator-loaded-p*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*extension-elements*` | extension-seam | 2 | 0 | 1 | 2: src/fn, src/xslt | — |
| `*extension-function-providers*` | extension-seam | 4 | 0 | 1 | 1: src/eval | — |
| `*external-variable-value*` | extension-seam | 3 | 2 | 0 | 1: src/xquery | 4 (3) |
| `*function-invoke-hook*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*function-item-scope*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*function-libraries*` | extension-seam | 4 | 0 | 2 | 1: src/eval | — |
| `*function-lookup-hook*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*grammar-extensions*` | extension-seam | 3 | 0 | 1 | 1: src/xquery | — |
| `*html-parser*` | extension-seam | 1 | 0 | 0 | 1: src/dom | — |
| `*inline-function-static-context*` | extension-seam | 2 | 0 | 1 | 1: src/eval | — |
| `*ir-extension-forms*` | extension-seam | 3 | 0 | 0 | 1: src/eval | — |
| `*json-to-xml-validator*` | extension-seam | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*kind-test-annotation-derives-from-p*` | extension-seam | 2 | 0 | 0 | 2: src/dom, src/eval | — |
| `*literal-predicates*` | extension-seam | 2 | 0 | 0 | 1: src/eval | — |
| `*loaded-extensions*` | extension-seam | 4 | 0 | 0 | 3: src/eval, src/xquery, src/xquery-update | — |
| `*map-key-canonical*` | extension-seam | 1 | 0 | 0 | 1: src/fn | — |
| `*map-key-test*` | extension-seam | 6 | 0 | 0 | 2: src/eval, src/fn | — |
| `*map-or-array-caller*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*module-default-settings*` | extension-seam | 3 | 0 | 1 | 1: src/xquery | — |
| `*named-function-lookup*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*node-atomizer*` | extension-seam | 3 | 0 | 0 | 2: src/eval, src/fn | — |
| `*option-value-converter*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*partial-argument-hook*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*processor-version-reader*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*profile-closed-cells*` | extension-seam | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*prolog-declaration-readers*` | extension-seam | 2 | 0 | 1 | 1: src/xquery | — |
| `*query-extensions*` | extension-seam | 2 | 0 | 1 | 1: src/xquery | — |
| `*record-field-converter*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*relative-collation-base*` | extension-seam | 0 | 0 | 0 | 1: src/fn | — |
| `*result-delivery-schemes*` | extension-seam | 2 | 0 | 0 | 1: src/xslt | — |
| `*safety-reader*` | extension-seam | 1 | 0 | 0 | 2: src/dom, src/eval | — |
| `*schema-declaration-type-fn*` | extension-seam | 1 | 0 | 0 | 2: src/dom, src/eval | — |
| `*schema-type-finder*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*schema-type-labeller*` | extension-seam | 0 | 0 | 0 | 1: src/eval | — |
| `*serialize-hook*` | extension-seam | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*setter-emitters*` | extension-seam | 5 | 0 | 1 | 1: src/xquery | — |
| `*setter-readers*` | extension-seam | 3 | 0 | 1 | 1: src/xquery | — |
| `*sourced-document-validator*` | extension-seam | 2 | 3 | 0 | 2: src/fn, src/xslt | 4 (1) |
| `*stream-source-resolver*` | extension-seam | 1 | 0 | 0 | 1: src/xslt | — |
| `*substitution-group-heads-fn*` | extension-seam | 1 | 0 | 0 | 2: src/dom, src/eval | — |
| `*text-fragment-interpreters*` | extension-seam | 2 | 0 | 0 | 1: src/fn | — |
| `*type-alternative-test-fn*` | extension-seam | 0 | 0 | 0 | 1: src/eval | — |
| `*uri-scheme-handlers*` | extension-seam | 3 | 0 | 0 | 1: src/fn | — |
| `*xinclude-hook*` | extension-seam | 2 | 0 | 0 | 2: src/eval, src/fn | — |
| `*xpath-1.0-compat-reader*` | extension-seam | 2 | 0 | 0 | 2: src/eval, src/fn | — |
| `*xsd-validation-hook*` | extension-seam | 3 | 0 | 0 | 2: src/fn, src/xquery | — |
| `*xsl-dynamic-function-filter*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/xslt | — |
| `*xsl-message-sink*` | extension-seam | 1 | 0 | 0 | 1: src/xslt | — |
| `*xsl-original-resolver*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/xslt | — |
| `*xsl-warning-sink*` | extension-seam | 1 | 0 | 0 | 1: src/xslt | — |
| `*xslt-40-function-use-hook*` | extension-seam | 2 | 2 | 0 | 2: src/eval, src/xslt | 7 (2) |
| `*xslt-only-functions*` | extension-seam | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*discharge-log*` | debug-hook | 1 | 2 | 0 | 1: src/eval | 6 (1) |
| `*document-order-index-builds*` | debug-hook | 2 | 0 | 2 | 1: src/dom | — |
| `*focus-observer*` | debug-hook | 3 | 1 | 0 | 1: src/xslt | 8 (3) |
| `*stream-degrades*` | debug-hook | 3 | 0 | 0 | 1: src/xslt | — |
| `*stream-door-counts*` | debug-hook | 3 | 0 | 0 | 1: src/xslt | — |
| `*dynamic-function-reference*` | analysis-state | 1 | 1 | 0 | 1: src/eval | 3 (1) |
| `*static-argument-check-suppressed*` | analysis-state | 1 | 2 | 0 | 2: src/eval, src/xslt | 2 (1) |
| `*static-default-function-prefix*` | analysis-state | 1 | 3 | 0 | 2: src/eval, src/xslt | 1 (1) |
| `*stream-current-group*` | analysis-state | 8 | 5 | 0 | 2: src/eval, src/xslt | 1 (1) |
| `*stream-inlining*` | analysis-state | 2 | 1 | 0 | 1: src/xslt | 1 (1) |
| `*stream-kernel-head-extra*` | analysis-state | 1 | 1 | 0 | 1: src/xslt | — |
| `*stream-normalize-stamps*` | analysis-state | 3 | 1 | 0 | 1: src/xslt | 3 (2) |
| `*stream-type-declines*` | analysis-state | 4 | 6 | 2 | 2: src/eval, src/xslt | 3 (2) |
| `*stream-under-higher-order*` | analysis-state | 4 | 4 | 0 | 2: src/eval, src/xslt | 3 (1) |
| `*stream-user-function-rule*` | analysis-state | 3 | 3 | 0 | 2: src/eval, src/xslt | 2 (1) |
| `*stream-user-function-rule-hook*` | analysis-state | 2 | 0 | 0 | 1: src/xslt | — |
| `*stream-user-functions*` | analysis-state | 1 | 2 | 0 | 1: src/xslt | 8 (1) |
| `*abbreviated-document-node-axis*` | compile-time-only | 1 | 1 | 0 | 2: src/parser, src/xslt | — |
| `*compile-element*` | compile-time-only | 20 | 27 | 0 | 1: src/xslt | 8 (10) |
| `*extended-lists*` | compile-time-only | 2 | 1 | 0 | 1: src/parser | — |
| `*pattern-irs*` | compile-time-only | 3 | 1 | 0 | 1: src/xslt | 4 (3) |
| `*static-stylesheet-document*` | compile-time-only | 1 | 1 | 0 | 2: src/fn, src/xslt | — |
| `*union-node-test-members*` | compile-time-only | 1 | 1 | 0 | 1: src/xslt | 2 (1) |
| `*union-node-test-steps*` | compile-time-only | 1 | 1 | 0 | 2: src/parser, src/xslt | — |
| `*reading-switches*` | registration | 3 | 0 | 1 | 1: src/dom | — |
| `*actions*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*adopted-40-productions*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*adopted-xpath-40-productions*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*anchor-graph*` | declared-table | 5 | 0 | 0 | 1: src/xquery | — |
| `*array-arg-conventions*` | declared-table | 2 | 0 | 0 | 1: src/eval | — |
| `*binary-operator-levels*` | declared-table | 1 | 0 | 0 | 1: src/parser | — |
| `*builtin-allocations*` | declared-table | 1 | 0 | 0 | 1: src/eval | — |
| `*builtin-item-signatures*` | declared-table | 1 | 0 | 0 | 1: src/eval | — |
| `*builtin-registry*` | declared-table | 15 | 0 | 0 | 3: src/eval, src/xquery, src/xslt | — |
| `*charclasses*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*clauses*` | declared-table | 3 | 0 | 0 | 1: src/xquery | — |
| `*conformance-causes*` | declared-table | 2 | 1 | 0 | 1: src/dom | 1 (1) |
| `*constructor-emitters*` | declared-table | 0 | 0 | 0 | 1: src/xquery | — |
| `*core-flwor-emitter*` | declared-table | 0 | 0 | 0 | 1: src/xquery-update | — |
| `*default-decimal-format*` | declared-table | 1 | 0 | 0 | 1: src/fn | — |
| `*derived-fn-options-40*` | declared-table | 1 | 0 | 0 | 1: src/fn | — |
| `*derived-fn-records-40*` | declared-table | 2 | 0 | 0 | 1: src/eval | — |
| `*derived-fn-signatures*` | declared-table | 8 | 0 | 0 | 1: src/eval | — |
| `*derived-fn-signatures-40*` | declared-table | 8 | 0 | 0 | 1: src/eval | — |
| `*emitters*` | declared-table | 2 | 0 | 0 | 2: src/xquery, src/xquery-update | — |
| `*engine-fn-arg-conventions*` | declared-table | 2 | 0 | 0 | 1: src/eval | — |
| `*engine-scope-specials*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*findings*` | declared-table | 3 | 0 | 0 | 1: src/xquery | — |
| `*fn-arg-conventions*` | declared-table | 4 | 0 | 0 | 1: src/eval | — |
| `*fn-signatures*` | declared-table | 2 | 0 | 1 | 2: src/eval, src/fn | — |
| `*fn-variadic-signatures*` | declared-table | 1 | 0 | 1 | 2: src/eval, src/fn | — |
| `*function-optional-defaults*` | declared-table | 4 | 0 | 0 | 1: src/xslt | — |
| `*globals-in-own-scope*` | declared-table | 2 | 0 | 0 | 1: src/xslt | — |
| `*grammar-notes*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*grammar-prose*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*grammar-xpath-31*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*grammar-xpath-40*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*html-boolean-attributes*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-boolean-global-attributes*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-empty-content-model-names*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-formatted-element-names*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-inline-element-names*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-raw-text-element-names*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-uri-attribute-names*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*html-void-element-names*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*iri-to-uri-safe-punctuation*` | declared-table | 1 | 0 | 0 | 1: src/fn | — |
| `*map-arg-conventions*` | declared-table | 2 | 0 | 0 | 1: src/eval | — |
| `*math-arg-conventions*` | declared-table | 2 | 0 | 0 | 1: src/eval | — |
| `*no-namespace-package*` | declared-table | 5 | 0 | 0 | 3: src/dom, src/xquery-update, src/xslt | — |
| `*note-implementations*` | declared-table | 4 | 0 | 0 | 1: src/xquery | — |
| `*number-format-zero-pairings*` | declared-table | 1 | 0 | 0 | 1: src/xslt | — |
| `*octet-input-functions*` | declared-table | 1 | 0 | 0 | 1: src/eval | — |
| `*operator-preceding-tokens*` | declared-table | 1 | 0 | 0 | 1: src/parser | — |
| `*overrides*` | declared-table | 6 | 0 | 0 | 1: src/xquery | — |
| `*pd-empty-cards*` | declared-table | 4 | 0 | 0 | 1: src/dom | — |
| `*pd-empty-eq-table*` | declared-table | 11 | 0 | 0 | 1: src/dom | — |
| `*pd-empty-eql-table*` | declared-table | 11 | 0 | 0 | 1: src/dom | — |
| `*pd-empty-equal-table*` | declared-table | 12 | 0 | 0 | 1: src/dom | — |
| `*pd-empty-type-names*` | declared-table | 4 | 0 | 0 | 1: src/dom | — |
| `*placeholder-hole*` | declared-table | 5 | 0 | 0 | 1: src/eval | — |
| `*plural-rules*` | declared-table | 2 | 0 | 0 | 1: src/fn | — |
| `*printers*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*production-order*` | declared-table | 0 | 0 | 0 | 1: src/xquery | — |
| `*productions*` | declared-table | 6 | 0 | 0 | 1: src/xquery | — |
| `*productions-40*` | declared-table | 4 | 0 | 0 | 1: src/xquery | — |
| `*productions-xpath-31*` | declared-table | 2 | 0 | 0 | 1: src/xquery | — |
| `*productions-xpath-40*` | declared-table | 3 | 0 | 0 | 1: src/xquery | — |
| `*prose-order*` | declared-table | 0 | 0 | 0 | 1: src/xquery | — |
| `*rbnf-locales*` | declared-table | 1 | 0 | 0 | 1: src/fn | — |
| `*rbnf-rule-set-order*` | declared-table | 2 | 0 | 0 | 1: src/fn | — |
| `*reserved-function-names*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*reserved-function-names-40*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*spec-rules*` | declared-table | 1 | 0 | 0 | 1: src/eval | — |
| `*static-global-sources*` | declared-table | 2 | 0 | 0 | 1: src/xslt | — |
| `*terminal-classes*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*terminal-classes-40*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*unreserved-name-keywords-40*` | declared-table | 1 | 0 | 0 | 1: src/xquery | — |
| `*xmlns-package*` | declared-table | 1 | 0 | 0 | 1: src/dom | — |
| `*xpath-axis-keywords*` | declared-table | 1 | 0 | 0 | 1: src/eval | — |
| `*xsd-type-predicates*` | declared-table | 2 | 0 | 0 | 1: src/eval | — |
| `*xslt-coercion-host*` | declared-table | 1 | 0 | 0 | 1: src/xslt | — |
| `*xslt-element-names*` | declared-table | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*xslt-fn-signatures*` | declared-table | 1 | 0 | 0 | 2: src/eval, src/fn | — |
| `*xslt-instruction-names*` | declared-table | 1 | 0 | 0 | 2: src/fn, src/xslt | — |
| `*admitted-documents*` | memo | 2 | 0 | 0 | 1: src/dom | — |
| `*as-plan-recent*` | memo | 1 | 0 | 0 | 1: src/xslt | — |
| `*as-plan-recent-next*` | memo | 1 | 0 | 1 | 1: src/xslt | — |
| `*builtin-record-entries*` | memo | 1 | 0 | 1 | 1: src/eval | — |
| `*builtin-record-references*` | memo | 1 | 0 | 0 | 1: src/eval | — |
| `*cast-target-family-table*` | memo | 1 | 0 | 1 | 1: src/eval | — |
| `*compiled-ir-front*` | memo | 1 | 0 | 0 | 1: src/eval | — |
| `*derived-table-prefixes*` | memo | 1 | 0 | 1 | 1: src/eval | — |
| `*document-order-index*` | memo | 4 | 3 | 0 | 5: src/dom, src/eval, src/xquery, src/xquery-update, src/xslt | 5 (1) |
| `*document-variants*` | memo | 2 | 0 | 0 | 1: src/fn | — |
| `*dtd-valid-documents*` | memo | 1 | 0 | 0 | 1: src/fn | — |
| `*empty-binds-default-positions*` | memo | 1 | 0 | 0 | 1: src/eval | — |
| `*fn-40-only-symbols*` | memo | 1 | 0 | 2 | 1: src/eval | — |
| `*fn-40-only-table*` | memo | 1 | 0 | 2 | 1: src/eval | — |
| `*fn-40-return-types*` | memo | 1 | 0 | 1 | 1: src/eval | — |
| `*fn-signature-index*` | memo | 1 | 0 | 2 | 1: src/eval | — |
| `*fn-signature-index-40*` | memo | 1 | 0 | 2 | 1: src/eval | — |
| `*foreign-origins*` | memo | 3 | 0 | 0 | 1: src/dom | — |
| `*interned-variables-last*` | memo | 1 | 0 | 1 | 1: src/eval | — |
| `*key-index-representatives*` | memo | 2 | 0 | 0 | 1: src/fn | — |
| `*namespace-nodes*` | memo | 1 | 0 | 0 | 1: src/dom | — |
| `*number-symbols*` | memo | 1 | 0 | 1 | 1: src/fn | — |
| `*sequence-vector-last*` | memo | 1 | 0 | 1 | 1: src/eval | — |
| `*stream-focus-bodies*` | memo | 1 | 0 | 0 | 1: src/xslt | — |
| `*stream-group-map-ctors*` | memo | 2 | 0 | 0 | 1: src/xslt | — |
| `*stream-group-plans*` | memo | 1 | 0 | 0 | 1: src/xslt | — |
| `*stream-kernel-plans*` | memo | 1 | 0 | 0 | 1: src/xslt | — |
| `*stream-snapshot-irs*` | memo | 1 | 0 | 0 | 1: src/xslt | — |
| `*xdm-empty-scope*` | memo | 1 | 0 | 1 | 1: src/dom | — |
| `*xsd-validated-documents*` | memo | 1 | 0 | 0 | 1: src/xquery | — |
| `*xslt-40-declared-versions*` | memo | 2 | 0 | 0 | 1: src/xslt | — |
| `*xslt-40-functions-reported*` | memo | 3 | 0 | 0 | 1: src/xslt | — |

## eval-time (438)

| special | role | defined in | mentioned from (file: forms) | doc |
|---|---|---|---|---|
| `*abbreviated-document-node-axis*` | compile-time-only | grammar | grammar: 1, patterns: 1 | The axis an abbreviated `document-node()` step takes: :child for an |
| `*accumulator-hook*` | extension-seam | context | context: 1, xslt: 1 | Bound by the XSLT transform to (lambda (name phase node) value). |
| `*actions*` | declared-table | actions | actions: 5 | Production name -> (lambda (pnode) -> s-xquery). |
| `*adaptive-omit-declaration*` | context-field | builder | builder: 2 | Bound by SERIALIZE-ADAPTIVE-ITEMS: the omit-xml-declaration parameter |
| `*admitted-documents*` | memo | foreign-door | foreign-door: 2 | A foreign tree's root (its document node, or a parentless element) → the |
| `*adopted-40-productions*` | declared-table | peg | peg: 2 | The names whose XQuery 4.0 production the reader reads under :4.0 — a |
| `*adopted-xpath-40-productions*` | declared-table | peg | peg: 2 | The names whose XPath 4.0 draft production the reader's XPath mode reads |
| `*analyze-string-result-annotator*` | extension-seam | runtime | eval: 1, json: 1 | When bound (a function of one document node), FN:ANALYZE-STRING's |
| `*anchor-graph*` | declared-table | peg | peg: 6 | Anchor -> a plist: :section (where it lives), :inbound (count), |
| `*annotate-not-known-elements*` | transform-state | instance-validator | eval: 1, fn40-xsd-validator: 1, instructions: 1, xslt: 1 | Whether lax descent annotates an element no declaration governs xs:anyType (T) |
| `*annotating-vocabularies*` | transform-state | instance-validator | eval: 1 | Every vocabulary VALIDATE-INSTANCE has annotated a document with, |
| `*annotation-content-variety-hook*` | extension-seam | navigator | eval: 1, navigator: 1 | Function (URI LOCAL) -> :SIMPLE, :ELEMENT-ONLY, :MIXED, :EMPTY or NIL — |
| `*annotation-id-kind-hook*` | extension-seam | navigator | eval: 1, navigator: 1 | Function (URI LOCAL &optional NODE LEXICAL) -> :ID, :IDREF, :BY-VALUE |
| `*annotation-value-parser*` | extension-seam | navigator | eval: 2, navigator: 1 | When bound, (string uri local &optional node) → the typed value for |
| `*arithmetic-strict-mode*` | configuration | eval | eval: 1 | When T, atomize-for-arithmetic raises XPTY0004 on string operands |
| `*array-arg-conventions*` | declared-table | eval | eval: 2 | Per-position argument conventions for the array: namespace. |
| `*as-conversion-code*` | context-field | instructions | accumulators: 1, instructions: 13, xslt: 1 | The error code an `as=` conversion failure owes AT THIS DOOR. |
| `*as-plan-recent*` | memo | instructions | instructions: 1 | The (STRING . PLAN) pairs AS-PLAN-FOR found last, checked by EQ before |
| `*as-plan-recent-next*` | memo | instructions | instructions: 1 | The slot of *AS-PLAN-RECENT* AS-PLAN-FOR wrote last. |
| `*assertion-test-fn*` | extension-seam | instance-validator | eval: 2 | XSD 1.1 assertions are XPath: a function of (ASSERTIONS NODE VALUE |
| `*attribute-id-kind-fn*` | extension-seam | context | context: 4, eval: 1 | Function (ATTRIBUTE-NODE) -> :ID, :IDREF, or NIL — does this |
| `*available-collections*` | configuration | runtime | uri-schemes: 4 | Alist of (uri-string . member-uris) — collections a harness or host |
| `*base-output-uri*` | transform-state | runtime | instructions: 5, xslt: 2 | The BASE OUTPUT URI the transformation was invoked with (XSLT 3.0 |
| `*bc-v1-by-declared-type*` | context-field | eval | eval: 2 | True while COERCE-FN-ARG-BC converts an argument whose position has a |
| `*binary-operator-levels*` | declared-table | operators | operators: 1 | Binary operators by binding power: (power associativity (entry …)), |
| `*boundary-space-preserve*` | context-field | actions | actions: 3 | True while transforming a module whose prolog says `declare |
| `*builtin-allocations*` | declared-table | eval | eval: 1 | The census in code (internal record of 2026-11-22; the port's ALLOCATION, internal record of 2026-11-22 and |
| `*builtin-item-signatures*` | declared-table | eval | eval: 1 | (LANGUAGE-VERSION PREFIX LOCAL ARITY) -> (PARAMS RETURN KNOWN-P), what |
| `*builtin-record-entries*` | memo | eval | eval: 1 | ((URI . LOCAL) . (:record-ref NAMED)) for every built-in record type, or |
| `*builtin-record-references*` | memo | eval | eval: 1 | The one PARSER:NAMED-RECORD-TYPE of each built-in record type, by |
| `*builtin-registry*` | declared-table | registry | compiler: 1, eval: 7, fn40-schema-types: 3, fn40-xsd-validator: 1, instructions: 1, patterns: 1, vocabulary: 1 | System-wide registry holding the XSD built-in types. Populated |
| `*builtin-with-params*` | context-field | instructions | instructions: 2 | The non-tunnel parameters a BUILT-IN template rule was invoked with, |
| `*cast-target-family-table*` | memo | eval | eval: 1 | (ALIST . TABLE): +CAST-TARGET-FAMILIES+ as an EQUAL hash table from a |
| `*cdata-text*` | context-field | builder | builder: 1, instructions: 1 | True while an XSLT 4.0 xsl:text or xsl:value-of whose cdata attribute's |
| `*change-recorder*` | extension-seam | change | change: 7, edit-set: 1 | The CHANGE-RECORDER told the edits made in this extent, or NIL: no one, and |
| `*charclasses*` | declared-table | peg | peg: 1 | Character-class source -> its compiled ranges (COMPILE-CHARCLASS). |
| `*civil-timezone-resolver*` | extension-seam | fn40-datetime | fn40-datetime: 1 | The source of civil time zones: a function of an xs:dateTime that HAS a |
| `*cl-qualified-names*` | context-field | lexer | lexer: 1 | True only inside CODE-DOM:CODE-QUERY, the code DOM's door: there the |
| `*clauses*` | declared-table | xqueryx | xqueryx: 6 | Local element name -> (function (node) -> form). |
| `*clear-group-at-entry*` | context-field | instructions | instructions: 3, streamed: 1 | True while an invocation construct the running stylesheet marks |
| `*code-condition-class-finder*` | extension-seam | error-kind | environment: 1 | src/eval's CODE-CONDITION-CLASS, a code to the condition class it raises: |
| `*compile-element*` | compile-time-only | package | compiler: 35, patterns: 5 | The stylesheet element whose expressions are being compiled. |
| `*compile-xpath-ir*` | configuration | closures | closures: 1 | Whether the doors (EVALUATE-IR) evaluate an expression by its compiled |
| `*compiled-ir-front*` | memo | closures | closures: 1 | *COMPILED-IR-MEMO*'s front: 256 entries (IR . CLOSURE), the |
| `*configured-schemas*` | configuration | package | compiler: 1, instructions: 3 | Schema vocabularies (XSD:WALK-XSD-PATHNAME's) the processor holds |
| `*conformance-causes*` | declared-table | conformance-notices | conformance-notices: 2 | Each cause, (KEYWORD NAME SPEC WHAT): what a site names, what a notice |
| `*conformance-collector*` | transform-state | conformance-notices | conformance-notices: 4 | NIL, or the open collection: a cons whose CAR is its notices, newest first. |
| `*conformance-location*` | configuration | conformance-notices | conformance-notices: 2 | The module a notice is at, when its site knows no nearer place. |
| `*constructed-document-p*` | transform-state | navigator | navigator: 2 | Document node → T for a temporary tree built by an XSLT instruction |
| `*construction-mode*` | context-field | eval | eval: 6 | The static context's construction mode (XQuery 3.1 §4.6), bound by a |
| `*construction-strips-annotations*` | context-field | piece | context: 1, eval: 2, instructions: 18, piece: 1, sink: 1, streamed: 4 | Bound true for the dynamic extent of a constructing instruction — |
| `*constructor-emitters*` | declared-table | xqueryx-emit | xqueryx-emit: 3 | The two heads an axis shares with a computed constructor — :ATTRIBUTE |
| `*copy-element-default-text*` | context-field | piece | instructions: 1, piece: 3 | NIL, or a function of a source ELEMENT answering the string a deep copy |
| `*copy-landing*` | context-field | piece | eval: 2, piece: 4, pul: 1 | Where the copy being made lands, for each copied element whose original lacks |
| `*copy-namespaces*` | context-field | builder | builder: 2, instructions: 4, streamed: 2 | Whether a deep copy carries the source's namespace NODES. |
| `*copy-namespaces-mode*` | context-field | eval | eval: 5 | The static context's copy-namespaces mode, (PRESERVE INHERIT) as |
| `*copy-strips-annotations*` | context-field | piece | context: 1, eval: 1, instructions: 3, piece: 1, sink: 1, streamed: 5 | Bound true by a copy made under XSLT validation="strip" — or under |
| `*core-flwor-emitter*` | declared-table | xqueryx | xqueryx: 1 | The core's :FLWOR emitter, taken once when the facility loads: a FLWOR |
| `*csv-function*` | context-field | fn40-csv | fn40-csv: 3, fn40-resources: 1 | The CSV function whose options are being read — "fn:parse-csv", "fn:csv-doc" or |
| `*current-component*` | context-field | instructions | instructions: 7, xslt: 1 | The component whose body is running — an xslt-template, an |
| `*current-datetime-pin*` | context-field | datetime | datetime: 1, eval: 2, xslt: 1 | A one-element list holding the pinned fn:current-dateTime, or NIL. |
| `*current-instruction*` | context-field | builder | instructions: 2, streamed: 1 | The XSLT instruction currently executing, bound by |
| `*current-output-uri*` | context-field | runtime | context: 1, eval: 1, instructions: 2, patterns: 1, runtime: 1, xslt: 3 | The CURRENT OUTPUT URI (XSLT 3.0 §25.3.1) — an absolute URI string, |
| `*cycle-exempt-globals*` | transform-state | xslt | xslt: 2 | Bound per transform; see CYCLE-EXEMPT-GLOBAL-NAMES. |
| `*decimal-formats-registry*` | context-field | format-number | eval: 1, format-number: 1, xslt: 1 | Hash table of decimal-format-name → fn:decimal-format, populated |
| `*declaration-annotation-readers*` | extension-seam | actions | actions: 2 | (PRODUCTION-NAME . READER): an optional extension's annotation-like |
| `*declared-function-providers*` | extension-seam | eval | eval: 5 | Ordered alist of (KEY RESOLVER APPLIER ITEM-MAKER PARAMETER-LISTER) — the host languages that |
| `*deep-equal-collation-strength*` | context-field | sequences | sequences: 4 | Collation strength in effect for the current deep-equal call, or NIL |
| `*deep-equal-options*` | context-field | sequences | sequences: 14 | The DEEP-EQUAL-OPTIONS of the fn:deep-equal call in progress when it was |
| `*deep-equal-pending*` | context-field | sequences | sequences: 3 | The collector of the DEEP-EQUAL-WALK in progress — a cons whose car |
| `*default-attribute-materializer*` | extension-seam | navigator | eval: 1, navigator: 1, scaffold: 2 | Hook: function (ELEMENT REAL-ATTRIBUTES) -> list of extra |
| `*default-collation*` | context-field | compare | context: 1, eval: 3, instructions: 3, streamed: 2 | The static context's DEFAULT COLLATION (XPath 3.1 §2.1.1) in force |
| `*default-decimal-format*` | declared-table | format-number | format-number: 1 | Used when no xsl:decimal-format is in scope. Instance is |
| `*default-element-namespace*` | context-field | navigator | closures: 1, eval: 23, fn40-xsd-validator: 1, instructions: 3, navigator: 1, patterns: 3, static-exclusion: 1, streamed: 1 | The static context's default element/type namespace — the URI an |
| `*default-function-namespace*` | context-field | ast | actions: 4, ast: 2, xqueryx: 1 | The module's default function namespace as its prolog's `declare |
| `*default-implicit-timezone-minutes*` | configuration | datetime | datetime: 1 | The implicit timezone when the dynamic context does not supply one. |
| `*default-language*` | configuration | context | context: 1 | The dynamic context's default language, an xs:language lexical form — |
| `*default-order-empty*` | context-field | eval | eval: 2 | The static context's `default order for empty sequences'. |
| `*default-output-version*` | configuration | json | json: 1 | THE DEFAULT OUTPUT VERSION — the XML version a door writes its result as |
| `*defer-global-errors*` | transform-state | instructions | instructions: 1, xslt: 2 | True while EVALUATE-GLOBALS runs for a USED package on another |
| `*derived-fn-options-40*` | declared-table | fn40-options-derived | fn40-options: 1 | F&O 4.0's described option names, per function: (LOCAL-NAME KEY …). |
| `*derived-fn-records-40*` | declared-table | fn-records-40-derived | eval: 2 | Alist of spec-key -> list of (PREFIX LOCAL SECTION-ANCHOR ((FIELD |
| `*derived-fn-signatures*` | declared-table | fn-signatures-derived | environment: 1, eval: 6, static-type: 1 | Alist of spec-key -> list of (PREFIX LOCAL ARITY VARARGS-P RETURN-TYPE |
| `*derived-fn-signatures-40*` | declared-table | fn-signatures-40-derived | environment: 2, eval: 6 | Alist of spec-key -> list of (PREFIX LOCAL DECLARED-ARITY MIN-ARITY |
| `*derived-table-prefixes*` | memo | eval | eval: 1 | (PREFIXES . BY-URI), read from the two derived signature tables once: |
| `*df-internal-frame*` | context-field | dtd | dtd: 4 | The bottom frame of %DF-RUN while it reads the INTERNAL subset, else |
| `*df-standalone*` | context-field | dtd | dtd: 2 | True while %DTD-FLATTEN rewrites the DOCTYPE of a document whose XML |
| `*disable-output-escaping*` | context-field | builder | builder: 2, instructions: 1 | True while an xsl:text or xsl:value-of with disable-output-escaping= |
| `*discharge-log*` | debug-hook | environment | environment: 2 | When non-NIL, a collector for errors swallowed by discharge sites. |
| `*dispatch-frames*` | transform-state | instructions | instructions: 1, xslt: 1 | The template dispatch's frames of one transform, by dispatch depth |
| `*displaced-current-value*` | context-field | eval | eval: 2 | The current value a parameter default's evaluation displaced — the |
| `*document-base-uris*` | transform-state | navigator | navigator: 2 | Document node → base-URI string, for backends that do not carry one. |
| `*document-content*` | context-field | builder | builder: 1, instructions: 5 | Where the content of a DOCUMENT node is being written: (SINK . |
| `*document-creation-counter*` | transform-state | scaffold | fn40: 1, fxml-navigator: 1, jnode: 1, navigator: 1, piece: 1, scaffold: 2, stream-source: 1 | Every document this engine builds — a scaffold parse, a piece |
| `*document-depth-limit*` | configuration | scaffold | scaffold: 2, uri-schemes: 1 | The deepest an element may nest in a document the scaffold reader parses |
| `*document-empty-base-resolves-nothing*` | configuration | context | context: 2, xslt: 1 | Whether fn:document given an EMPTY second argument answers no nodes, as |
| `*document-failures-ignored*` | configuration | context | context: 1, xslt: 1 | Whether fn:document recovers from a failed retrieval by ignoring it. |
| `*document-new-name-limit*` | configuration | scaffold | scaffold: 1, uri-schemes: 1 | The most names — a local name in its namespace — one parse may meet that |
| `*document-new-namespace-limit*` | configuration | scaffold | scaffold: 1, uri-schemes: 1 | The most namespace names one parse may meet that the image has not met |
| `*document-order-index*` | memo | navigator | eval: 2, mutation: 1, navigator: 1, pul: 1, xslt: 1 | Cached document-order numbering, or NIL for no caching. |
| `*document-order-index-builds*` | debug-hook | navigator | navigator: 2 | How many times an index has been BUILT rather than reused. |
| `*document-unparsed-entities*` | transform-state | navigator | navigator: 2 | Document node → its unparsed entities, the data of XDM's |
| `*document-uris*` | transform-state | runtime | builder: 1, context: 1, runtime: 1 | document node -> the URI it was retrieved from. fn:document-uri |
| `*document-validation-hook*` | extension-seam | context | uri-schemes: 1, xslt: 1 | Bound by the XSLT transform to (lambda (doc xsd-validation) doc'): DOC as |
| `*document-variants*` | memo | uri-schemes | uri-schemes: 2 | A document fn:doc returned -> plist of the variants its options ask for |
| `*documents-by-uri*` | transform-state | runtime | context: 1, eval: 2, instructions: 1, uri-schemes: 4, xslt: 1 | When bound to an EQUAL hash table (by the XSLT transform scope), the |
| `*dtd-expansion-limit*` | configuration | dtd | dtd: 2 | Characters of parameter-entity replacement text one DOCTYPE may |
| `*dtd-id-declarations-sink*` | context-field | scaffold | scaffold: 1, stream-source: 1 | NIL, or a function SCAFFOLD-SCAN calls, once its tree is built, with the |
| `*dtd-mark-hook*` | extension-seam | dtd-model | dtd-model: 1, dtd-stream: 1, scaffold: 1, stream-source: 1 | NIL, or a function of a MARK that %DTD-MODEL-MARK calls as well as |
| `*dtd-model*` | context-field | dtd-model | dtd: 7, dtd-model: 7, dtd-stream: 1, scaffold: 10, stream-source: 2 | The DTD-MODEL the parse in progress records its declarations into, or |
| `*dtd-valid-documents*` | memo | uri-schemes | uri-schemes: 1 | The documents a validating fetch (%WITH-DTD-VALIDATION) read and judged |
| `*dtd-validation-sink*` | context-field | dtd-model | scaffold: 1, uri-schemes: 2 | NIL, or a function of a list of DTD-VIOLATIONs: while it is bound, the |
| `*dynamic-evaluation-enabled*` | configuration | package | fn-transform: 1, instructions: 3, package: 2, xslt: 3 | Whether xsl:evaluate may run. DEFAULT NIL — dynamic evaluation is |
| `*dynamic-evaluation-reader*` | extension-seam | context | context: 1, package: 1 | A function of no arguments answering whether xsl:evaluate is enabled |
| `*dynamic-function-reference*` | analysis-state | eval | eval: 2 | True while fn:function-lookup resolves a name: a DYNAMIC reference to |
| `*ebv-node-predicate*` | extension-seam | registry | boolean: 1 | Function of one argument answering "is this item an XDM NODE?", or |
| `*ebv-sequence-view*` | extension-seam | registry | boolean: 1 | Function of one argument returning (values SEQUENCE-P FIRST MULTI-P) |
| `*edit-histories*` | transform-state | edit-set | edit-set: 2 | Each piece document an edit set has committed changes of → (REVISION . SETS), |
| `*edit-history-window*` | configuration | edit-set | edit-set: 2 | How many committed sets each document's edit history keeps, newest first |
| `*edit-set*` | context-field | edit-journal | change: 1, edit-journal: 3, edit-set: 3, mutation: 2, piece: 1 | The innermost open EDIT-SET (WITH-EDIT-SET), or NIL: an in-place write is |
| `*element-namespace-fixed*` | context-field | eval | eval: 4 | Is the default namespace for elements and types FIXED in the module |
| `*element-only-paths*` | configuration | navigator | eval: 3, navigator: 1 | When true, steps that can only reach elements walk ELEMENT-CHILDREN |
| `*element-value-constraint-hook*` | context-field | instance-validator | instructions: 1 | NIL, or a function of an ELEMENT and a string, called for each element |
| `*emitters*` | declared-table | xqueryx-emit | xqueryx: 1, xqueryx-emit: 6 | IR head keyword -> (function (form stream)) writing its XQueryX. |
| `*empty-binds-default-positions*` | memo | eval | eval: 1 | FN-SYM -> ((ARITY . EMPTY-BINDS-DEFAULT-POSITIONS's answer) …), each |
| `*enclosing-namespace-declarations*` | context-field | eval | eval: 4 | The namespace declaration attributes of the direct element constructors |
| `*engine-fn-arg-conventions*` | declared-table | eval | eval: 2 | The rows of *FN-ARG-CONVENTIONS* the engine declares: the table's value |
| `*engine-refusal-door*` | configuration | scaffold | compiler: 1, scaffold: 1, uri-schemes: 2 | True inside an ENGINE door that turns a refused fetch |
| `*engine-scope-specials*` | declared-table | engine-scope | engine-scope: 1 | (PACKAGE-NAME SYMBOL-NAME) of each special WITH-ENGINE-SCOPE binds fresh: |
| `*environment*` | context-field | environment | compiler: 1, eval: 7, reader: 1 | Current XPath evaluation environment. |
| `*environment-variables*` | configuration | context | context: 2 | The dynamic context's available environment variables (F&O 3.1 |
| `*evaluation-quota*` | configuration | engine-scope | engine-scope: 5, eval: 1, uri-schemes: 1 | The host's limits on each evaluation it runs: an EVALUATION-QUOTA, or NIL |
| `*evaluator-loaded-p*` | extension-seam | runtime | eval: 1, runtime: 1 | True once the evaluator (cl-xml-vocabularies/xpath-eval), which loads after |
| `*extended-lists*` | compile-time-only | grammar | grammar: 2, parse: 1 | While a parse runs (PARSE-XPATH binds a fresh one), an EQ table: a list a |
| `*extension-elements*` | extension-seam | context | context: 1, exslt-common: 1 | The extension elements this processor IMPLEMENTS, each (URI LOCAL |
| `*extension-elements-withheld*` | configuration | context | context: 1, xslt: 1 | Whether the host withholds every implemented extension element: under it |
| `*extension-function-providers*` | extension-seam | eval | eval: 4 | Ordered alist of rows of *DECLARED-FUNCTION-PROVIDERS*' shape for an |
| `*external-trust-door*` | configuration | uri-schemes | uri-schemes: 2 | True inside a door %WITH-EXTERNAL-TRUST has opened: a door entered from |
| `*external-variable-value*` | extension-seam | eval | eval: 5 | NIL, or a function of an external variable's NAME answering (values |
| `*final-output-sink*` | context-field | builder | builder: 1, instructions: 2, xslt: 1 | The sink currently receiving a FINAL result tree — XSLT 3.0's |
| `*findings*` | declared-table | findings | findings: 4 | Newest first. Each is a plist; see DEFINE-FINDING. |
| `*fixed-current-datetime*` | configuration | datetime | datetime: 1 | When non-NIL, the xs:dateTime every execution scope's current-dateTime |
| `*fixed-current-value-p*` | configuration | runtime | context: 1, eval: 3, fn-transform: 1 | Is the host one whose CURRENT VALUE is fixed when evaluation starts — |
| `*fn-40-only-symbols*` | memo | environment | environment: 2 | The symbols naming functions F&O 4.0 declares and F&O 3.1 does not |
| `*fn-40-only-table*` | memo | environment | environment: 2 | FN-40-ONLY-SYMBOLS as an EQ hash table — the form the GATE asks. |
| `*fn-40-return-types*` | memo | eval | eval: 1 | (PREFIX LOCAL) -> ((MIN-ARITY DECLARED-ARITY RETURN-TYPE) …) over |
| `*fn-arg-conventions*` | declared-table | eval | eval: 5 | Per-function argument-coercion table. See the section comment |
| `*fn-signature-index*` | memo | eval | eval: 2 | (ARG-TABLE CONTEXT-TABLE ARITY-TABLE), built once from |
| `*fn-signature-index-40*` | memo | eval | eval: 2 | FN-SIGNATURE-INDEX's view under CK:*LANGUAGE-VERSION* :4.0: the 3.1 |
| `*fn-signatures*` | declared-table | signatures | eval: 1, signatures: 1 | Declared signatures: (local-name arity (parameter-types…) return-type), |
| `*fn-variadic-signatures*` | declared-table | signatures | eval: 1, signatures: 1 | Variadic functions: (local-name minimum-arity parameter-type return-type). |
| `*focus-observer*` | debug-hook | instructions | instructions: 3, xslt: 1 | NIL (the overwhelmingly common case), or a closure |
| `*for-expression-name*` | context-field | environment | eval: 3, fn-transform: 1 | The name EVAL-FOR asks the ledger by for the results it holds: `a for |
| `*foreign-origins*` | memo | foreign-door | foreign-door: 3 | The root of a piece copy ADMIT-NODE made → the foreign root it copies: |
| `*function-available-xslt10-set*` | configuration | context | context: 1, xslt: 1 | Whether function-available(), asked under XSLT 1.0 behaviour (XPath 1.0 |
| `*function-invoke-hook*` | extension-seam | runtime | eval: 1, runtime: 1 | Late-bound dispatcher installed by the eval package. Takes |
| `*function-item-scope*` | extension-seam | runtime | eval: 1, runtime: 1 | NIL, or a function of no arguments the eval package installs (as it does |
| `*function-libraries*` | extension-seam | environment | environment: 1, eval: 3 | The function libraries an optional system has REGISTERED, each a plist |
| `*function-lookup-hook*` | extension-seam | sequences | eval: 1, sequences: 1 | Late-bound dispatcher installed by the eval package. Takes a |
| `*function-optional-defaults*` | declared-table | instructions | compiler: 2, instructions: 2 | XSLT-FUNCTION → the DEFAULTS of its optional parameters, one per |
| `*furthest*` | context-field | peg | peg: 2, reader: 1 | Furthest position any match reached, for the error message. |
| `*furthest-expecting*` | context-field | peg | peg: 2, reader: 1 |  |
| `*fxml-tree-creation-orders*` | transform-state | fxml-navigator | fxml-navigator: 1 | fxml document → its creation order, a value from |
| `*generate-id-documents*` | transform-state | context | context: 1, eval: 2, xslt: 1 | fn:generate-id's registry: an EQ table from a NODE to the integer |
| `*generate-prefix*` | context-field | fn40 | eval: 1, fn40: 1 | When an integer N, how many items of its result the ONE fn:generate |
| `*globals-in-own-scope*` | declared-table | xslt | xslt: 2 | A global declaration's compiled SOURCE (the fourth element of its |
| `*globals-in-progress*` | transform-state | xslt | xslt: 2 | Global variables whose initialisers are currently being evaluated. |
| `*grammar*` | context-field | peg | actions: 5, notes: 2, peg: 3, reader: 2 | The named grammar a parse reads: :XQUERY — the XQuery 3.1 REC's |
| `*grammar-extensions*` | extension-seam | peg | peg: 3 | (KEY . GRAMMAR-EXTENSION) for every optional extension whose system |
| `*grammar-notes*` | declared-table | peg | actions: 1, notes: 1, peg: 1 | The REC's note catalogue: (:anchor :label :governs). THE AUDIT |
| `*grammar-prose*` | declared-table | peg | findings: 2, notes: 1, peg: 1 | Anchor -> (label . text), the specification's own words. notes.lisp |
| `*grammar-xpath-31*` | declared-table | peg | notes: 1, peg: 1 | The XPath 3.1 REC's registrations as grammar-xpath-31.lisp makes them: a |
| `*grammar-xpath-40*` | declared-table | peg | notes: 1, peg: 4 | The XPath 4.0 draft's registrations as grammar-xpath-40.lisp makes them: |
| `*host-guard*` | transform-state | engine-scope | engine-scope: 8 | The image's HOST-GUARD: read at every arming and armed window, written by |
| `*host-hard-line*` | configuration | engine-scope | engine-scope: 1 | The host's HARD line, in bytes of the image's level, past which the armed |
| `*host-language-id-rule*` | configuration | context | context: 1 | Alist of (element-namespace-URI . id-attribute-local-name) used by |
| `*host-refuse-line*` | configuration | engine-scope | engine-scope: 1 | The host's REFUSE line, in bytes of the image's level, past which a new |
| `*html-boolean-attributes*` | declared-table | piece-xml | piece-xml: 1 | (element attribute…), every row probed against SaxonC-HE. |
| `*html-boolean-global-attributes*` | declared-table | piece-xml | piece-xml: 1 | Minimised on ANY element. `hidden` on div, p and input all |
| `*html-empty-content-model-names*` | declared-table | piece-xml | piece-xml: 1 | The elements with an EMPTY content model, which is NOT the void list |
| `*html-formatted-element-names*` | declared-table | piece-xml | piece-xml: 1 | Elements INSIDE which the html and xhtml output methods add no |
| `*html-inline-element-names*` | declared-table | piece-xml | piece-xml: 1 | Elements the html and xhtml output methods must not indent BESIDE |
| `*html-parser*` | extension-seam | html-parser | html-parser: 1, html5-xdm: 1 | The HTML parser PARSE-HTML-DOCUMENT dispatches HTML-PARSER-PARSE on: an |
| `*html-raw-text-element-names*` | declared-table | piece-xml | piece-xml: 1 | Elements whose CONTENT the html output method must not escape |
| `*html-uri-attribute-names*` | declared-table | piece-xml | piece-xml: 1 | The HTML attributes whose values are URIs — HTML 4.01's %URI-typed |
| `*html-uri-escape-space*` | configuration | piece-xml | octet-sink: 1, piece-xml: 2, xslt: 1 | Whether the html and xhtml methods' URI attributes, under |
| `*html-void-element-names*` | declared-table | piece-xml | piece-xml: 1 | HTML5 void elements. Deliberately a SECOND copy of the list in |
| `*html5-whatwg-corrections*` | context-field | html5-xdm | html5-xdm: 5 | True while this backend parses for fn:parse-html: the library's phase |
| `*implicit-namespace-bindings*` | context-field | navigator | navigator: 1, static-exclusion: 1 | The prefixes RESOLVE-NAME-TEST-PREFIX finds when neither the static |
| `*in-engine-scope*` | context-field | engine-scope | engine-scope: 2 | True inside the outermost WITH-ENGINE-SCOPE of this thread: an inner |
| `*in-memory-tree-byte-limit*` | configuration | scaffold | scaffold: 4 | The most bytes one parsed tree's source, and its decoded side buffer, may |
| `*in-memory-tree-record-limit*` | configuration | scaffold | piece: 1, scaffold: 3 | The most records one in-memory tree (a parsed scaffold, a constructed |
| `*in-scope-schema-vocabularies*` | context-field | eval | eval: 16, fn40-xsd-validator: 2, instructions: 7, pul: 3, xslt: 1 | XSD-VOCABULARY objects whose types are in scope for type names in |
| `*in-static-expression*` | context-field | context | context: 3, environment: 1, static-exclusion: 1 | True while a STATIC EXPRESSION is being evaluated (XSLT 3.0 §9.7 @static-expression-flag). |
| `*initial-selection-accumulators*` | transform-state | instructions | accumulators: 1, instructions: 2, streamed: 1, xslt: 1 | The accumulators APPLICABLE to each tree the initial match |
| `*inline-function-static-context*` | extension-seam | eval | eval: 2 | (EXTENSION HEAD READER): a setting of the static context an inline |
| `*installed-record-types*` | transform-state | eval | eval: 4 | NIL outside a query's module processing; inside it, a hash table from a |
| `*instruction-read-documents*` | transform-state | instructions | instructions: 1, xslt: 1 | NIL, or (bound per transformation, beside fn:doc's pool) an EQUAL hash table: |
| `*internal-size-contract-policy*` | configuration | size-contracts | size-contracts: 1 | The failure dial at the engine's INTERNAL size-contract boundaries: |
| `*interned-variables-last*` | memo | environment | environment: 1 | The last variable alist %INTERNED-VARIABLES found to hold symbols alone, |
| `*interpreter*` | configuration | closures | closures: 1 | EVAL-XPATH-IR's definition when this file was last loaded (a |
| `*ir-extension-forms*` | extension-seam | eval | eval: 3 | IR head keyword → (lambda (ir env)). |
| `*iri-to-uri-safe-punctuation*` | declared-table | string | string: 1 | The non-alphanumeric ASCII characters fn:iri-to-uri leaves alone. |
| `*item-separator*` | context-field | builder | builder: 2, instructions: 3, xslt: 1 | Sequence normalization's item-separator for the final result tree |
| `*item-separator-sink*` | context-field | builder | builder: 2, instructions: 3, xslt: 1 | The ONE sink *ITEM-SEPARATOR* applies to — the result tree's own |
| `*json-canonical*` | context-field | builder | builder: 5 | True while SERIALIZE-JSON-ITEMS writes under spec:ser-40#JSON_CANONICAL “JSON Output Method: ca… |
| `*json-character-map*` | context-field | builder | builder: 2 | The character map (a character → replacement table) SERIALIZE-JSON- |
| `*json-duplicates*` | context-field | json | json: 2 | Duplicate-key policy for the JSON reader, bound per parse-json |
| `*json-escape-mode*` | context-field | json | json: 4 | When true, parse-json RETAINS escape sequences in result strings |
| `*json-escape-solidus*` | context-field | json | builder: 1, json: 2 | Whether a JSON string escape writes U+002F as `\/' — THE ONE SWITCH for |
| `*json-fallback-fn*` | context-field | json | json: 3 | parse-json's `fallback`: called with the ESCAPE TEXT of an |
| `*json-normalization*` | context-field | builder | builder: 2 | The normalization-form keyword (DOM::%NORMALIZATION-KEYWORD) the JSON |
| `*json-null*` | context-field | json | json: 2 | parse-json's `null' option (spec:fn-40#func-parse-json “fn:parse-json”): the item that represen… |
| `*json-number-format*` | context-field | json | json: 3 | parse-json's `number-format' option (spec:fn-40#func-parse-json “fn:parse-json”) as a keyword: |
| `*json-repertoire*` | context-field | builder | builder: 2 | What the JSON output method's encoding can represent (DOM::%ENCODING- |
| `*json-to-xml-duplicates*` | context-field | json | json: 2 | fn:json-to-xml's duplicate-key policy (F&O 3.1 §17.5.3): reject, |
| `*json-to-xml-validator*` | extension-seam | json | instructions: 1, json: 1 | A function of one argument — fn:json-to-xml's result document — that |
| `*key-index-representatives*` | memo | context | context: 2 | Each key index (BUILD-KEY-INDEX's hash table) to its REPRESENTATIVES: |
| `*keys-in-flight*` | transform-state | context | context: 1 | (name . doc-root) conses for key indexes currently being BUILT. |
| `*kind-test-annotation-derives-from-p*` | extension-seam | navigator | eval: 1, navigator: 2 | Function (node resolved-type) -> boolean, or NIL. |
| `*language-version*` | context-field | convert | actions: 5, ast: 4, builder: 7, closures: 1, codepoints: 4, compiler: 16, context: 4, environment: 2, eval: 80, fn-transform: 2, fn40-options: 1, fn40-schema-types: 1, format-datetime: 1, format-integer: 1, format-number: 1, grammar: 2, instructions: 6, json: 8, lexer: 2, notes: 7, number: 1, parse: 1, patterns: 2, peg: 3, reader: 7, regex: 3, runtime: 1, sequences: 10, static-exclusion: 1, static-type: 2, stream-type: 2, uri-schemes: 5, xslt: 3 | The XPath/XQuery/XSLT language version whose rules are in force, as |
| `*lazy-function-locals*` | context-field | instructions | instructions: 4 | True while a stylesheet function's body runs (%APPLY-USER-XSL- |
| `*ledger*` | context-field | engine-scope | compiler: 1, engine-scope: 5, eval: 7, patterns: 1 | The meter the ledger's asks on this thread are made to — *METER* when it |
| `*length*` | context-field | peg | actions: 1, notes: 14, peg: 3, reader: 1 |  |
| `*lexical*` | context-field | peg | peg: 4, reader: 1 | True while matching a production carrying ws:explicit. NOT inherited |
| `*literal-predicates*` | extension-seam | eval | eval: 2 | Plist (:literal-p PRED :literal-lex LEX) registered by the rdf |
| `*loaded-extensions*` | extension-seam | eval | eval: 3, grammar: 1, peg: 2 | The keys of +OPTIONAL-EXTENSIONS+ whose system is loaded and on: an |
| `*map-arg-conventions*` | declared-table | eval | eval: 2 | Per-position argument conventions for the map: namespace. |
| `*map-key-canonical*` | extension-seam | hamt | context: 1 | A map key's canonical form, EQUAL exactly when *MAP-KEY-TEST* says the |
| `*map-key-test*` | extension-seam | hamt | eval: 5, sequences: 1 | The equality of two map keys: op:same-key (F&O 3.1 §17.1.1), which the |
| `*map-or-array-caller*` | extension-seam | sequences | eval: 1, sequences: 1 | The evaluator's EVAL::CALL-MAP-OR-ARRAY, (TARGET ARG) to map:get or |
| `*matching-item*` | context-field | patterns | patterns: 3, streamed: 1 | The item being matched against the pattern, for the duration of one |
| `*materialize-limit*` | configuration | sequences | eval: 3 | Upper bound on the number of items a range will materialize into a |
| `*math-arg-conventions*` | declared-table | eval | eval: 2 | Per-position conventions for the math: namespace — see the comment |
| `*merge-document-accumulators*` | transform-state | instructions | instructions: 2 | During EXEC-MERGE's input phase, (root . accumulators) for every |
| `*message-namespace-role*` | context-field | navigator | eval: 4, string: 1 | The role of +STANDARD-NAMESPACES+ whose prefixes an error message writes |
| `*meter*` | context-field | engine-scope | compiler: 1, engine-scope: 5, eval: 6, patterns: 1 | The EVALUATION-METER of the evaluation running on this thread, or NIL — |
| `*module-context-decls*` | transform-state | eval | eval: 3 | Inside a query's module processing, (SCOPE . SPEC) for each library module |
| `*module-default-settings*` | extension-seam | ast | ast: 3 | (EXTENSION KEY VALUE): a setting an optional extension gives the static |
| `*module-force-queue*` | transform-state | eval | eval: 2 | :NONE outside a query's module processing; inside it, the SCOPEs of the |
| `*module-instances*` | transform-state | eval | eval: 3 | NIL outside a query's module processing; inside it, a hash table from a |
| `*module-locations*` | configuration | eval | eval: 1 | Where library modules live: ((TARGET-NAMESPACE . PATHNAMES) …), or a |
| `*module-namespaces*` | context-field | xqueryx | xqueryx: 9 | The `(prefix . uri)' bindings of the module being translated (see |
| `*mounted-documents*` | transform-state | navigator | navigator: 2, piece: 1 | How many piece documents are MOUNTED (MOUNT-PIECE-DOCUMENT), counting |
| `*named-function-lookup*` | extension-seam | context | context: 1, eval: 1 | The evaluator's named-function lookup, (QNAME ARITY) to a function item or |
| `*namespace-nodes*` | memo | navigator | navigator: 1 | Element -> the namespace nodes the axis has made for it, so that one |
| `*no-namespace-package*` | declared-table | eqname | actions: 1, compiler: 1, dtd-stream: 1, eval: 1, navigator: 2, static-exclusion: 1, sxml-navigator: 1 | Home for names in NO namespace. |
| `*node-atomizer*` | extension-seam | context | context: 3, eval: 1 | The evaluator's ATOMIZE, which loads after this layer: the symbol, so a |
| `*non-inheriting-elements*` | transform-state | stp-navigator | stp-navigator: 4 | Result-tree elements built with `inherit-namespaces="no"`. |
| `*note-implementations*` | declared-table | notes | actions: 1, notes: 4 | Anchor -> the plist recorded by DEFINE-GRAMMAR-NOTE, newest first. |
| `*number-format-zero-pairings*` | declared-table | instructions | instructions: 1 | Zero → positives pairing for numbering sequences whose zero isn't |
| `*number-symbols*` | memo | rbnf | rbnf: 1 | Locale → (grouping-separator . ten-digits), from |
| `*numeric-digit-limit*` | configuration | xnum | fn40: 1, lexer: 1, uri-schemes: 1 | The most decimal digits an xs:integer or xs:decimal may have, in its |
| `*octet-input-enabled*` | configuration | eval | eval: 1 | When true, a built-in listed in *OCTET-INPUT-FUNCTIONS* is handed a |
| `*octet-input-functions*` | declared-table | eval | eval: 1 | Built-ins that can read their FIRST argument as UTF-8 octets, each with |
| `*operator-preceding-tokens*` | declared-table | lexer | lexer: 1 |  |
| `*option-value-converter*` | extension-seam | fn40-options | eval: 1, fn40-options: 1 | The evaluator's EVAL::CONVERT-OPTION-VALUE, (VALUE DECLARED &optional FUNCTION OPTION) to |
| `*output-xml-version*` | context-field | piece-xml | piece-xml: 6 | The XML version being serialized (the `version' parameter; PIECE-TO- |
| `*overrides*` | declared-table | peg | notes: 8, peg: 1 | Production name -> (lambda (pos) ...) installed by a grammar note. |
| `*packages-evaluating-globals*` | transform-state | instructions | instructions: 3, xslt: 1 | The packages whose global variables EVALUATE-GLOBALS is computing |
| `*partial-argument-hook*` | extension-seam | runtime | eval: 1, fn40: 1 | (FUNCTION TARGET POSITION VALUE) => VALUE converted to TARGET's declared |
| `*pattern-irs*` | compile-time-only | patterns | compiler: 1, patterns: 3 | Per compilation (bound by %COMPILE-STYLESHEET): an EQ table from each |
| `*pattern-productions*` | context-field | peg | actions: 1, peg: 1, reader: 1 | A pattern grammar's productions table (*PRODUCTIONS-XSLT-PATTERNS-30*), |
| `*pd-empty-cards*` | declared-table | piece | mutation: 1, piece: 3 |  |
| `*pd-empty-eq-table*` | declared-table | piece | mutation: 1, piece: 3 |  |
| `*pd-empty-eql-table*` | declared-table | piece | mutation: 1, piece: 3 |  |
| `*pd-empty-equal-table*` | declared-table | piece | mutation: 1, piece: 4 |  |
| `*pd-empty-type-names*` | declared-table | piece | mutation: 1, piece: 3 |  |
| `*pending-atomic*` | transform-state | builder | builder: 2, instructions: 1 | EQ-weak table sink → T: present iff that sink's last append was an |
| `*pending-update-list*` | context-field | pul | eval: 3, pul: 2 | The pending update list in force: NIL outside a snapshot, else a cell |
| `*picture-width-limit*` | configuration | format-datetime | format-datetime: 1, uri-schemes: 1 | The widest a date/time picture's width modifier may ask for, either bound, |
| `*placeholder-hole*` | declared-table | eval | eval: 5 | Unique sentinel marking a `?` argument slot in a partial |
| `*plural-rules*` | declared-table | rbnf | rbnf: 2 | (type . locale) → ((category . tokens) …), from CLDR's plural data, |
| `*principal-output-spec-override*` | transform-state | builder | instructions: 2, xslt: 3 | Bound per transform (TRANSFORM, TRANSFORM-PREPARED): the output |
| `*principal-uri-claim*` | transform-state | instructions | instructions: 4, xslt: 2 | Per transform: (BUILDER CLAIMED-P . MARK) for the PRINCIPAL result's |
| `*printers*` | declared-table | print | print: 5 | IR head keyword -> (function (form stream)) writing its XQuery text. |
| `*processor-version-reader*` | extension-seam | context | context: 1, environment: 1 | A function of no arguments answering the processor's level, the |
| `*production-order*` | declared-table | peg | peg: 1 | Production names in specification order (reversed while loading). |
| `*productions*` | declared-table | peg | actions: 2, notes: 2, peg: 4 | Production name -> PRODUCTION. Populated by grammar-31.lisp. |
| `*productions-40*` | declared-table | peg | actions: 1, notes: 2, peg: 3 | Production name -> PRODUCTION, the XQuery 4.0 draft's appendix A.1 (the |
| `*productions-xpath-31*` | declared-table | peg | actions: 1, peg: 3 | Production name -> PRODUCTION, the XPath 3.1 REC's appendix A.1, all of |
| `*productions-xpath-40*` | declared-table | peg | notes: 1, peg: 3 | Production name -> PRODUCTION, the XPath 4.0 draft's appendix A.1, all |
| `*profile-closed-cells*` | extension-seam | uri-schemes | package: 1, uri-schemes: 1 | Specials of layers that load after this file, each a capability the |
| `*prolog-declaration-readers*` | extension-seam | actions | actions: 2 | (PRODUCTION-NAME . READER): an optional extension's prolog declaration, |
| `*prose-order*` | declared-table | peg | peg: 1 | Anchors in the order the artefact carries them. A hash table has no |
| `*query-extensions*` | extension-seam | eval | eval: 2 | (KEY . WRAPPER) for each optional extension that wraps a whole query's |
| `*query-schema-registry*` | transform-state | eval | eval: 3 | The schema registry of the query being processed, or :NONE outside one: |
| `*rbnf-locales*` | declared-table | rbnf | rbnf: 1 | Locale ("de", "de_CH") → its rule sets by name (an EQUAL hash |
| `*rbnf-rule-set-order*` | declared-table | rbnf | rbnf: 2 | Locale → its rule-set names in CLDR's document order: what breaks a |
| `*read-borrows*` | transform-state | mutation | mutation: 2, pul: 1 | Live read borrows, innermost first. Each is a node whose LOGICAL |
| `*reader-namespaces*` | context-field | actions | actions: 18, reader: 2 | The prefixes the module being transformed binds — its module |
| `*reading-library-file*` | context-field | eval | actions: 3, eval: 1 | The truename of the library module FILE whose text is being read, or NIL |
| `*reading-profile*` | context-field | reading-profiles | compiler: 1, conformance-notices: 2, reading-profiles: 4 | The READING-PROFILE in force, or NIL: none asked for, every switch at the default |
| `*reading-switches*` | registration | reading-profiles | reading-profiles: 3 | THE REGISTRY: every READING-SWITCH, in the order defined (DEFINE-READING-SWITCH). |
| `*readings-decided*` | transform-state | reading-profiles | conformance-notices: 1, reading-profiles: 1 | NIL, or the API door's record of the readings that decided part of its run: a cons whose |
| `*record-field-converter*` | extension-seam | runtime | eval: 1, runtime: 1 | The evaluator's EVAL::CONVERT-RECORD-FIELD-ARGUMENTS, (RECORD FIELD ARGS) |
| `*record-type-origin*` | context-field | grammar | eval: 1, grammar: 1 | The identity of the module instance labeled record types are being |
| `*recursion-stack-reserve*` | configuration | engine-scope | engine-scope: 1, eval: 1, peg: 1, xqueryx: 1 | Bytes of control stack kept free under the recursion the engine bounds |
| `*regex-capture-group-limit*` | configuration | regex | regex: 1 | The most capturing groups a regular expression COMPILE-PATTERN hands the |
| `*regex-pattern-length-limit*` | configuration | regex | regex: 1 | The longest regular expression, in characters, COMPILE-PATTERN hands the |
| `*relative-collation-base*` | extension-seam | compare | uri-schemes: 1 | A function of no arguments answering the static context's base URI |
| `*reserved-function-names*` | declared-table | peg | notes: 1, peg: 1 | A.3, copied from the REC. |
| `*reserved-function-names-40*` | declared-table | peg | notes: 1, peg: 1 | XQuery 4.0 A.4 Reserved Function Names, copied from the draft by |
| `*result-delivery-schemes*` | extension-seam | result-delivery | result-delivery: 2 | URI scheme (lowercase string) → the RESULT-DELIVERY-HANDLER class |
| `*result-output-specs*` | transform-state | builder | builder: 2 | Result document → the xslt-output-spec that governs its serialization, |
| `*retrieved-documents*` | transform-state | runtime | context: 2, instructions: 2, xslt: 1 | URI string -> the document node fn:document / fn:doc returned for it, |
| `*revalidation-marks*` | transform-state | pul | pul: 2 | Inside APPLY-UPDATES, a cell whose CAR is the nodes marked for |
| `*revalidation-mode*` | context-field | pul | eval: 4, pul: 1 | The revalidation mode in the static context (XQUF 3.0 §3.1): :STRICT, |
| `*safety*` | configuration | eval | eval: 2 | How much the engine checks what it can otherwise trust, after Common |
| `*safety-reader*` | extension-seam | sink | eval: 1, sink: 1 | A function of no arguments answering the evaluator's *SAFETY* in force |
| `*scan-decoded-limit*` | context-field | scaffold | scaffold: 3 | The bytes the decoded side buffer of the tree being built may hold, or NIL |
| `*scan-standalone*` | context-field | scaffold | scaffold: 2 | True when the XML declaration of the document SCAFFOLD-SCAN is reading |
| `*scan-xml-version*` | context-field | scaffold | scaffold: 6 | The XML version of the document being read, "1.0" or "1.1" — bound |
| `*schema-declaration-type-fn*` | extension-seam | navigator | eval: 1, navigator: 1 | Function (KIND uri local) -> (type-uri . type-local), or NIL. |
| `*schema-role-scope*` | context-field | instructions | instructions: 6 | The SCHEMA-ROLE-SCOPE whose schemas the running instruction validates |
| `*schema-type-finder*` | extension-seam | context | context: 1, eval: 1 | The evaluator's FIND-IN-SCOPE-SCHEMA-TYPE, (URI LOCAL) to the schema type |
| `*schema-type-labeller*` | extension-seam | registry | eval: 1 | Set by the XSD layer to a function of one XSD-TYPE returning a |
| `*sequence-vector-last*` | memo | eval | eval: 1 | The last list SEQUENCE-ITEM-AT read through *SEQUENCE-VECTOR-MEMO* and |
| `*serialize-hook*` | extension-seam | json | json: 1, xslt: 1 | Function (nodes params-plist) => string, installed by the xslt |
| `*setter-emitters*` | extension-seam | xqueryx-emit | print: 1, xqueryx-emit: 4 | The prolog setters an EXTENSION carries as inner stamps, ((HEAD . |
| `*setter-readers*` | extension-seam | xqueryx | xqueryx: 3 | The prolog setters an EXTENSION's XQueryX carries, ((LOCAL-NAME HEAD . |
| `*sink*` | context-field | sink | builder: 8, context: 2, eval: 6, fn40-element-map: 1, fn40-update: 2, foreign-door: 1, html5-xdm: 2, instructions: 25, sink: 16, streamed: 12, uri-schemes: 1, xslt: 4 | The environment's event sink — the piece builder, text sink, item |
| `*slice-entity-bases*` | transform-state | scaffold | scaffold: 3 | Scaffold document → (record index → absolute URI) for each element or |
| `*snapshot-origins*` | transform-state | context | context: 4, streamed: 4 | Copy → origin, for every node a snapshot creates: the spine copies |
| `*source*` | context-field | peg | actions: 5, notes: 17, peg: 5, reader: 6 |  |
| `*source-document-preprocess*` | transform-state | runtime | runtime: 1, uri-schemes: 1, xslt: 1 | A function of one document node, or NIL — the PREPROCESSING XSLT 3.0 |
| `*source-document-scope*` | transform-state | runtime | context: 1, instructions: 1, runtime: 1, xslt: 1 | NIL, or a function of no arguments naming the PREPROCESSING in force |
| `*sourced-document-validator*` | extension-seam | runtime | context: 1, instructions: 1, runtime: 1, xslt: 1 | When bound (a function of one document node), every document |
| `*spec-rules*` | declared-table | spec-rules | spec-rules: 1 | ID -> SPEC-RULE. Began as a one-rule pilot; now carries five shapes |
| `*static-argument-check-suppressed*` | analysis-state | static-type | compiler: 1, fn-transform: 1, static-type: 1 | True while the expressions being analysed are ones the argument check |
| `*static-default-function-prefix*` | analysis-state | static-type | compiler: 1, static-type: 2, streamed: 1 | The prefix whose namespace an UNPREFIXED function call resolves in, |
| `*static-error-policy*` | configuration | package | package: 1, xslt: 1 | How static errors are reported. :FIRST — the first one detected |
| `*static-global-sources*` | declared-table | xslt | xslt: 2 | A global declaration's compiled SOURCE (the fourth element of its |
| `*static-namespace-bindings*` | context-field | navigator | closures: 1, compiler: 1, context: 1, environment: 1, eval: 26, fn40-element-map: 1, instructions: 3, navigator: 2, patterns: 2, static: 2, static-exclusion: 1, static-type: 1, stream-type: 2, streamability: 1, streamed: 4, xslt: 1 | Prefix→URI alist forming the static context's in-scope namespaces. |
| `*static-stylesheet-document*` | compile-time-only | context | compiler: 1, context: 1 | The stylesheet's own parsed document DURING the XSLT static pass. |
| `*stream-current-group*` | analysis-state | stream-type | stream-type: 5, streamability: 1, streamed: 6 | XSLT 3.0 §19.8.9.4: while the body of an xsl:for-each-group F is |
| `*stream-degrades*` | debug-hook | streamed | streamed: 3 | Reason string -> count of consuming operands evaluated on a subtree |
| `*stream-door-counts*` | debug-hook | streamed | streamed: 3 | Door keyword -> count of consuming operands that streamed. |
| `*stream-execution*` | configuration | instructions | accumulators: 1, instructions: 3, streamed: 2, xslt: 2 | When true, an xsl:source-document declared streamable="yes" is READ |
| `*stream-extensions*` | configuration | stream-type | stream-type: 4, streamability: 1, streamed: 3 | T when XSLT 3.0 §19.10's `processor extensions to the streamability |
| `*stream-focus-bodies*` | memo | streamed | streamed: 1 | A stylesheet function -> an alist (INDEX . BODY), its focus body for its |
| `*stream-group-map-ctors*` | memo | streamed | streamed: 2 | A group body's map-constructor operand IR → (PART-OPS PARTS), its |
| `*stream-group-plans*` | memo | streamed | streamed: 1 | A group body's operand IR → (PLAN . GROUP-ROOTED-P), see |
| `*stream-has-children*` | transform-state | stream-source | stream-source: 1 | Stream node → whether it has a child, as STREAM-HAS-CHILDREN-P answered |
| `*stream-inlining*` | analysis-state | streamed | streamed: 2 | The stylesheet functions whose bodies %STREAM-INLINED-CALL is inlining, |
| `*stream-kernel-head-extra*` | analysis-state | streamed | streamed: 2 | NIL, or a predicate on IR naming one more kernel head for FIND-STREAM- |
| `*stream-kernel-plans*` | memo | streamed | streamed: 1 | IR object -> its STREAM-KERNEL-PLAN. A property of the IR. |
| `*stream-normalize-stamps*` | analysis-state | streamed | streamed: 3 | The static-context stamps %STREAM-NORMALIZE-FOCUS-CALLS has crossed on |
| `*stream-precomputed*` | context-field | instructions | instructions: 1, streamed: 4 | NIL, or the table (XPath IR → value, EQ) a FAN-OUT filled: xsl:fork's |
| `*stream-producer-timeout*` | configuration | stream-source | stream-source: 1 | Seconds the consumer waits for the producer's next batch before |
| `*stream-queue-capacity*` | configuration | stream-source | stream-source: 2 | Batches the producer may run ahead. Measured indistinguishable at 2 |
| `*stream-snapshot-irs*` | memo | streamed | streamed: 1 | A select's IR → its snapshot(select) IR (%STREAM-SNAPSHOT-IR), one per |
| `*stream-snapshots*` | transform-state | stream-source | stream-source: 2 | Stream node → the tree copy a DEGRADE took of its subtree (XSLT |
| `*stream-source-resolver*` | extension-seam | instructions | streamed: 1 | A function of an xsl:source-document href returning the PATHNAME to |
| `*stream-tap-event*` | context-field | stream-source | stream-source: 2 | (PHASE . NODE) of the event %SS-FIRE is firing, NIL between events. |
| `*stream-tap-pending*` | context-field | stream-source | stream-source: 2 | The taps not yet run for the event %SS-FIRE is firing. |
| `*stream-type-declines*` | analysis-state | stream-type | stream-type: 3, streamability: 2, streamed: 3 | Coverage declines recorded during one STREAM-TYPE-OF: each is a |
| `*stream-under-higher-order*` | analysis-state | stream-type | stream-type: 3, streamability: 2, streamed: 1 | True while assessing a HIGHER-ORDER operand (XSLT 3.0 §19.8.1) or a |
| `*stream-usage*` | context-field | instructions | instructions: 14, streamed: 3 | The usage a caller of EVAL-XPATH-IN-CONTEXT has for a consuming |
| `*stream-user-function-rule*` | analysis-state | stream-type | stream-type: 1, streamability: 1, streamed: 2 | XSLT 3.0 §19.8.5: a function of one argument, the call IR, answering |
| `*stream-user-function-rule-hook*` | analysis-state | streamed | streamability: 1, streamed: 2 | XSLT 3.0 §19.8.5's rule for a call on a stylesheet function, as |
| `*stream-user-functions*` | analysis-state | streamed | streamability: 1, streamed: 1, xslt: 1 | The running stylesheet's user-function table while the door classifies |
| `*stream-window-octets*` | configuration | scaffold | scaffold: 2, stream-source: 1 | Octets a bounded reader (OCTET-WINDOW) reads per refill: the size its |
| `*streamed-trust*` | context-field | streamed-violations | dtd-stream: 1, size-contracts: 1 | The trust a streamed validator's restarts are offered under: T at top |
| `*strict-readings*` | configuration | readings | fn40-options: 2, piece-xml: 1, reading-profiles: 1, readings: 1, size-contracts: 2, stream-source: 1, tz: 1, undeclared-entities: 1 | NIL (the default): a reading beyond the REC that a test suite or real |
| `*string-value-arguments-enabled*` | configuration | eval | eval: 1 | When true, CONVERT-FN-ARGS hands an unvalidated node supplied to a |
| `*stylesheet-namespace-nodes*` | context-field | piece | builder: 2, octet-sink: 1, piece: 4 | Bound true where a STYLESHEET gives an element its namespaces: a list of |
| `*stylesheet-namespace-scope*` | transform-state | navigator | navigator: 1, xslt: 1 | The transform-wide value of *STATIC-NAMESPACE-BINDINGS* — the very list |
| `*substitution-group-heads-fn*` | extension-seam | navigator | eval: 1, navigator: 1 | Function (uri local) -> list of "uri\|local" TRANSITIVE |
| `*supplied-value-type-error*` | context-field | eval | eval: 4 | NIL, or the error code for a SUPPLIED value — an external variable's or the |
| `*suppress-indentation-case-warned*` | transform-state | piece-xml | piece-xml: 1 | NAMES lists (a serialization's suppress-indentation value) already |
| `*synthesised-ns-counter*` | transform-state | instructions | instructions: 1, xslt: 1 | Monotonically-increasing counter for synthesised namespace prefixes. |
| `*template-call-depth*` | context-field | instructions | instructions: 4 | Current depth of nested xsl:call-template + xsl:apply-templates |
| `*template-call-max-depth*` | configuration | instructions | instructions: 3 | An optional HARD cap on a template-call chain (xsl:call-template, |
| `*template-rule-supplied-params*` | context-field | instructions | instructions: 2 | The non-tunnel parameters supplied in the invocation of the template |
| `*temporary-output-state*` | context-field | instructions | fn-transform: 1, instructions: 7 | True while instructions evaluate in TEMPORARY output state — XSLT 3.0 |
| `*terminal-classes*` | declared-table | peg | peg: 2 | A.2.2's "delimiting" and "non-delimiting" lists, copied from the |
| `*terminal-classes-40*` | declared-table | peg | peg: 2 | XQuery 4.0 A.3.2 Terminal Delimitation's two lists, (("delimiting" . |
| `*text-fragment-interpreters*` | extension-seam | text-fragments | text-fragments: 2 | Media type (lowercase, no parameters) -> function (TEXT FRAGMENT) -> the |
| `*timezone-database-override*` | configuration | tz | tz: 1 | An explicit time-zone database, consulted before every other source: a |
| `*timezone-pack-directory*` | configuration | tz | tz: 2 | Where installed time-zone packs live: tzdata-RELEASE/, a directory of |
| `*top-level-item-seen*` | transform-state | builder | builder: 1 | EQ-weak table sink → T once a top-level ITEM has been appended to |
| `*transformation-schemas*` | transform-state | instructions | instructions: 1, xslt: 1 | The schema components of the whole transformation — the principal |
| `*trust-environment*` | configuration | scaffold | context: 2, scaffold: 3, uri-schemes: 1 | Whether the executing code may read the environment variables — |
| `*trust-expath-file*` | configuration | scaffold | eval: 1, scaffold: 3, uri-schemes: 1 | Whether the optional EXPath File module (cl-xml-vocabularies/expath-file) |
| `*trust-external*` | configuration | scaffold | rbnf: 1, scaffold: 5, stream-source: 1, uri-schemes: 3 | Whether a parse may FETCH an external resource its document names: an |
| `*trust-local-files*` | configuration | scaffold | scaffold: 3, streamed: 1, uri-schemes: 7 | Whether a stylesheet or query may READ the local file system, and where |
| `*try-scope*` | context-field | instructions | eval: 1, instructions: 4, xslt: 1 | The try/catch context running here (XSLT 3.0 §8.3 Try/Catch): a list whose |
| `*type-alternative-test-fn*` | extension-seam | instance-validator | eval: 1 | Hook: function (TEST-STRING ELEMENT) -> generalized boolean — does |
| `*tz-localtime-file*` | configuration | tz | tz: 3 | The machine's zone file, read for the default place when $TZ gives |
| `*undeclared-entities*` | configuration | undeclared-entities | stream-source: 1, undeclared-entities: 1 | What the XML reader does with a reference to an undeclared general |
| `*undeclared-entities-resolved*` | context-field | undeclared-entities | undeclared-entities: 2 | Bound by CALL-NOTING-UNDECLARED-ENTITIES to a cons (PUBLIC-ID . NAMES) |
| `*unicode-version*` | context-field | unicode-database | regex: 1 | The Unicode version this run answers from: the stock version or an |
| `*union-node-test-members*` | compile-time-only | patterns | patterns: 2 | While COMPILE-PATTERN compiles a pattern: the IR of each member step of |
| `*union-node-test-steps*` | compile-time-only | grammar | grammar: 1, patterns: 1 | NIL, or an EQ hash table AXIS-STEP-FORM enters each step it writes for |
| `*unreserved-name-keywords-40*` | declared-table | peg | notes: 1, peg: 1 | XQuery 4.0 A.1.2 Constraint: unreserved-name's list, copied from the |
| `*update-attribute-names*` | context-field | fn40-update | fn40-update: 3 | A cell holding the (URI . LOCAL) of every attribute written so far to |
| `*uri-resource-overrides*` | configuration | runtime | eval: 1, uri-schemes: 1 | Alist of (uri-string . pathname) consulted BEFORE scheme dispatch |
| `*uri-scheme-handlers*` | extension-seam | uri-schemes | uri-schemes: 3 | Maps scheme string (lowercase, no trailing colon) to a |
| `*user-functions*` | context-field | eval | eval: 11 | Active user-function registry. Bound dynamically around module |
| `*variable-evaluation-errors*` | transform-state | instructions | instructions: 4 | Each condition that ESCAPED a lazily evaluated variable's evaluation, to the |
| `*vocabulary-scope*` | transform-state | symbol-walker | compiler: 4, eval: 4, fn40-xsd-validator: 3, instructions: 1, xslt: 1 | A vocabulary SCOPE: a hash table (namespace URI → xsd-vocabulary) |
| `*warn-on-non-xsd-typed-operand*` | configuration | eval | eval: 1 | When non-NIL, xpath arithmetic / comparison ops emit a CL warning |
| `*written-result-uris*` | transform-state | runtime | instructions: 1, uri-schemes: 1, xslt: 1 | The resources this transformation's xsl:result-document instructions |
| `*xdm-empty-scope*` | memo | navigator | navigator: 1 | The derived scope of a node with NO raw bindings, computed once on |
| `*xinclude-hook*` | extension-seam | context | fn40-system-properties: 1, uri-schemes: 1 | Installed by the XInclude system (XINCLUDE::EXPAND-FOR-FN-OPTION, the |
| `*xml-character-version*` | configuration | codepoints | actions: 1, codepoints: 3, eval: 1, json: 1, reader: 2, xslt: 3 | THE RUN'S XML VERSION — one binding, read by every door: whose Char |
| `*xmlns-package*` | declared-table | navigator | navigator: 1 | The reserved prefix package — see its own :documentation. |
| `*xpath-1.0-compat*` | context-field | eval | closures: 1, eval: 20, static-type: 1 | True while evaluating an expression compiled from XSLT |
| `*xpath-1.0-compat-reader*` | extension-seam | context | context: 2, eval: 1 | A function of no arguments answering whether XPath 1.0 compatibility |
| `*xpath-axis-keywords*` | declared-table | eval | eval: 1 | Keywords that head a traditional (axis test &rest predicates) |
| `*xpath-runtime*` | context-field | runtime | accumulators: 1, context: 15, datetime: 1, eval: 7, fn-transform: 1, format-number: 1, instructions: 9, patterns: 1, runtime: 6, streamed: 4, uri-schemes: 4, xslt: 5 | The currently-active evaluator environment. Every fn: function and |
| `*xqxuf-declared*` | context-field | xqueryx | xqueryx: 1 | True while an element being written is inside one that declares the |
| `*xsd-type-predicates*` | declared-table | eval | eval: 2 | Registry mapping XSD-TYPE keywords to validation quadruples |
| `*xsd-validated-documents*` | memo | fn40-xsd-validator | fn40-xsd-validator: 1 | A parsed document -> ((KEY . COPY) …), the validated copies |
| `*xsd-validation-hook*` | extension-seam | context | fn40-xsd-validator: 1, uri-schemes: 3 | Installed by the XQuery layer (XQ::PARSED-DOCUMENT-XSD-VALIDATED, beside |
| `*xsl-assertions-enabled*` | configuration | instructions | fn-transform: 1, instructions: 1 | Whether xsl:assert asserts. XSLT 3.0 §23.2 Assertions: `if the value |
| `*xsl-dynamic-function-filter*` | extension-seam | eval | eval: 1, instructions: 1 | Hook: function (FN) → the stylesheet function a DYNAMIC reference that |
| `*xsl-function-depth*` | context-field | instructions | instructions: 1 | Current depth of nested xsl:function calls. Guarded against runaway |
| `*xsl-function-max-depth*` | configuration | instructions | instructions: 1 | An optional HARD cap on an xsl:function chain: NIL, the default, |
| `*xsl-message-sink*` | extension-seam | instructions | instructions: 1 | When non-NIL, xsl:message content is COLLECTED here instead of being |
| `*xsl-original-resolver*` | extension-seam | eval | eval: 1, instructions: 1 | Hook: function (ARITY) → the xslt-function the symbolic reference |
| `*xsl-tail-call-sites*` | context-field | eval | eval: 1, instructions: 2 | The argument lists of the calls in tail position of the stylesheet |
| `*xsl-warning-sink*` | extension-seam | templates | templates: 1 | When non-NIL (an adjustable vector), the processor's WARNINGS are |
| `*xslt-40-declared-versions*` | memo | compiler | compiler: 1, xslt: 1 | Compiled stylesheet -> the version its principal module declares, as |
| `*xslt-40-function-use-hook*` | extension-seam | environment | compiler: 2, environment: 1, xslt: 1 | Called with the function's symbol each time *XSLT-PROCESSOR-VERSION* |
| `*xslt-40-functions-reported*` | memo | compiler | compiler: 2, xslt: 1 | Compiled stylesheet -> EQ table of the F&O 4.0 function symbols already |
| `*xslt-coercion-host*` | declared-table | instructions | instructions: 1 | The XSLT face of the coercion kernel: the operations CK cannot perform |
| `*xslt-current-context*` | context-field | runtime | context: 1, instructions: 1 | The XSLT transform context an XPath expression is being evaluated in — |
| `*xslt-element-names*` | declared-table | context | compiler: 1, context: 1 | Local names of every xsl: element this processor IMPLEMENTS — |
| `*xslt-fn-signatures*` | declared-table | signatures | eval: 1, signatures: 1 | The signatures of the fn-namespace functions XSLT 3.0 declares and no F&O |
| `*xslt-functions-visible*` | context-field | environment | environment: 2, eval: 5, fn-transform: 1, fn40-system-properties: 1 | Is the host XSLT, so that +XSLT-ONLY-FUNCTIONS+ are in the static |
| `*xslt-global-vars*` | transform-state | package | accumulators: 1, instructions: 10, patterns: 2, xslt: 3 | The stylesheet's global xsl:variable / xsl:param bindings (the alist |
| `*xslt-host-language-version*` | configuration | compiler | compiler: 2, xslt: 1 | The XPath language version the HOST asked for, before any stylesheet's |
| `*xslt-instruction-names*` | declared-table | context | compiler: 1, context: 1 | Local names of the xsl: elements usable as INSTRUCTIONS, set by the |
| `*xslt-only-functions*` | extension-seam | context | context: 1, environment: 1 | The evaluator's +XSLT-ONLY-FUNCTIONS+ (XSLT 3.0 appendix G.2 less F&O |
| `*xslt-processor-version*` | configuration | environment | compiler: 5, environment: 2, fn-transform: 2 | The XSLT processor's language level — :3.0, the default, or :4.0 — an |
| `*xslt10-host-forwards-compatible*` | configuration | compiler | compiler: 1, xslt: 1 | Whether a stylesheet region whose effective version is above 1.0 and |

## compile-time (61)

| special | defined in | mentioned from (file: forms) | doc |
|---|---|---|---|
| `*accumulator-precedences*` | compiler | compiler: 3 | Per-package ledger, the shape of *FUNCTION-PRECEDENCES*: accumulator |
| `*alias-decls*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every xsl:namespace-alias, |
| `*attribute-set-decls*` | compiler | compiler: 5 | Per-compilation `name` → list of (precedence . XSLT-ATTRIBUTE-SET), |
| `*attribute-set-references*` | compiler | compiler: 4 | Per compilation (bound by %COMPILE-STYLESHEET): every attribute-set |
| `*character-map-precedences*` | compiler | compiler: 3 | Per compilation: character-map name → (precedence . clash-p) for the |
| `*character-map-references*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every character-map name |
| `*collected-static-errors*` | package | compiler: 2 | Under *STATIC-ERROR-POLICY* :ALL, the errors recorded so far — |
| `*compilation-observer*` | compiler | compiler: 1 | The compilation report's EXTENSION SEAM (internal record of 2026-12-11, decision of 2026-12-11): NIL, or a |
| `*compile-effective-version*` | compiler | compiler: 16 | The effective version in scope at the current compilation point. |
| `*compile-state*` | compiler | compiler: 11 | The compile-state of the module currently being compiled. Bound |
| `*component-conflicts*` | compiler | compiler: 3 | Per-compilation ledger of equal-precedence duplicate declarations: |
| `*component-declaring-packages*` | ir | ir: 2 | Component → the package whose CODE it is, where that is not its HOME. |
| `*component-originals*` | ir | ir: 2 | Overriding component → the component it overrides: §3.5.3.3's |
| `*decimal-format-decls*` | compiler | compiler: 4 | Per compilation (bound by %COMPILE-STYLESHEET): every xsl:decimal-format |
| `*declaration-patterns*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): the patterns and |
| `*declarations-complete*` | compiler | compiler: 3 | True while %COMPILE-STYLESHEET drains the deferred bodies: every |
| `*defer-bodies*` | compiler | compiler: 1 | When true, the declaration walk compiles a declaration's header at once |
| `*deferred-bodies*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): the declaration bodies |
| `*enclosing-mode-ledger*` | compiler | compiler: 4 | Per compilation (%COMPILE-STYLESHEET binds it): the facts |
| `*function-new-each-time*` | compiler | compiler: 2 | XSLT-FUNCTION → the effective value of its new-each-time attribute |
| `*function-precedences*` | compiler | compiler: 4 | Per-compilation `name/arity` → import precedence of the |
| `*function-references*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every PREFIXED |
| `*global-declarations*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every top-level |
| `*global-precedences*` | compiler | compiler: 2 | A global's list (DECLARE-GLOBAL's) → the import precedence of the |
| `*hidden-accepted-functions*` | compiler | compiler: 3 | Per-package ledger (bound by %COMPILE-STYLESHEET): `name/arity' (EQNAME:FUNCTION-KEY) of |
| `*import-cursor*` | compiler | compiler: 3 | The module being walked's allocation cell for its imports' import |
| `*inherited-static-bindings*` | compiler | compiler: 2, static-exclusion: 2 | The static variables in scope where the module being walked was |
| `*iterate-param-names*` | compiler | compiler: 3 | While the body of an xsl:iterate compiles: the resolved names of its |
| `*key-composites*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every xsl:key |
| `*language-stamps*` | compiler | compiler: 3 | Whether the compilation stamps each expression with its language. |
| `*mode-attribute-ledger*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): (mode-key . attribute) |
| `*mode-references*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every mode key the |
| `*module-below-principal-level*` | compiler | compiler: 3 | True while a stylesheet module reached through xsl:import — or |
| `*module-fixed-namespaces*` | compiler | compiler: 1 | A stylesheet module's outermost element → its fixed namespace bindings |
| `*module-namespace-bindings*` | compiler | compiler: 2 | Per compilation (bound by %COMPILE-STYLESHEET): the prefix→URI |
| `*named-item-types*` | compiler | compiler: 7 | spec:xslt-40#named-item-types “Named Item Types” during one stylesheet compile: an |
| `*output-decls*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every xsl:output |
| `*package-library*` | compiler | compiler: 5 | The engine's package library (§3.5.1): package NAME → alist of |
| `*prefix-references*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every namespace PREFIX |
| `*principal-language-version*` | compiler | compiler: 2 | The language COMPILE-STYLESHEET binds CK:*LANGUAGE-VERSION* to for the |
| `*principal-module-document*` | compiler | compiler: 4 | The document node of the PRINCIPAL stylesheet module while its walk |
| `*prolog-namespace-bindings*` | compiler | compiler: 2 | The namespace declarations of the XPath 4.0 namespace prologs enclosing |
| `*sort-findings*` | sort-notes | sort-notes: 1 | Newest first. Each is a plist; see DEFINE-SORT-FINDING. |
| `*sort-notes*` | sort-notes | sort-notes: 1 | Anchor -> the plist recorded by DEFINE-SORT-NOTE, newest first. |
| `*static-bindings-record*` | compiler | compiler: 2 | Within one COMPILE-STYLESHEET, a module ROOT → (xsl:include/xsl:import |
| `*static-context-item-type*` | static-type | compiler: 1 | The context item's declared ITEM TYPE for the expression under |
| `*static-declarations*` | static-exclusion | static-exclusion: 2 | Every static declaration the current tree-order walk has met, newest |
| `*static-parameter-overrides*` | compiler | compiler: 2, static-exclusion: 1 | Alist of (name-string . value) supplied by the CALLER for static |
| `*static-precedence-group*` | static-exclusion | static-exclusion: 3 | The import precedence of the module being walked, as (PATH . (N)): |
| `*static-variable-types*` | static-type | compiler: 1, static-type: 1, stream-type: 2 | Alist (VARIABLE-SYMBOL . TYPE) of variables whose static type the |
| `*static-walk-ancestry*` | static-exclusion | static-exclusion: 3 | Truenames (with any #fragment) of the modules the static walk is |
| `*streaming-fallback*` | compiler | compiler: 1 | The STREAMING FALLBACK configuration (XSLT 3.0 §19.10): when true, a |
| `*streaming-fallback-stylesheets*` | compiler | compiler: 2 | Compiled stylesheets that fell back from streaming (*STREAMING- |
| `*streaming-fallback-taken*` | compiler | compiler: 2 | Within one COMPILE-STYLESHEET: T once %CHECK-STREAMABILITY-OR-FALL- |
| `*template-references*` | compiler | compiler: 3 | Per compilation (bound by %COMPILE-STYLESHEET): every xsl:call-template |
| `*type-references*` | compiler | compiler: 4 | Per compilation (bound by %COMPILE-STYLESHEET): every prefixed ATOMIC |
| `*validating-version*` | validate | validate: 4 | Effective XSLT version in scope during the walk. |
| `*validation-rule-index*` | validate | validate: 1 | (CODE APPLIES-TO NAME) → the rule DEFINE-VALIDATION-RULE filed under |
| `*validation-rules*` | validate | validate: 3 | Every declared rule. Populated by DEFINE-VALIDATION-RULE below. |
| `*xsl-vocabulary-package*` | vocabulary | compiler: 2, vocabulary: 2 | The `xsl` vocabulary package — the namespace, as an object. |
| `*xslt-defined-elements*` | vocabulary | compiler: 1, vocabulary: 2 | The local names of every element XSLT 3.0 DEFINES, whether or not |

## analysis (27)

| special | defined in | mentioned from (file: forms) | doc |
|---|---|---|---|
| `*derived-stream-usages*` | stream-usages-derived | stream-type: 2 | XSLT 3.0 §19.8.9, every built-in function's operand usages — |
| `*derived-stream-usages-40*` | stream-usages-40-derived | stream-type: 2 | spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions”… |
| `*fn-return-type-index*` | static-type | static-type: 1 |  |
| `*sa-construct*` | streamability | streamability: 8 | The declared-streamable construct under check, named for the |
| `*sa-depth*` | streamability | streamability: 1 | Nesting depth of SA-INSTRUCTION, for *SA-TRACE*'s indentation. |
| `*sa-enclosing-group-posture*` | streamability | streamability: 3 | The posture of the nearest enclosing xsl:for-each-group's select, |
| `*sa-in-fork*` | streamability | streamability: 3 | T while the immediate children of an xsl:fork are assessed — |
| `*sa-iterate-params*` | streamability | streamability: 3 | Inside an xsl:iterate body: an alist of its parameters' names to |
| `*sa-outside*` | streamability | streamability: 3 | T while an expression or body that is NOT part of a sequence |
| `*sa-phase*` | streamability | streamability: 2 | :START or :END while an xsl:accumulator-rule of that phase is |
| `*sa-rules*` | streamability | streamability: 3 |  |
| `*sa-state*` | streamability | streamability: 6 | The COMPILE-STATE under analysis: modes, named templates, functions |
| `*sa-trace*` | streamability | streamability: 4 | A stream, or NIL: when bound, every instruction's verdict is written |
| `*static-in-scope-namespaces*` | static-type | static-type: 3 | Alist (PREFIX . URI) in scope for the expression under analysis — the |
| `*static-typing-enabled*` | static-type | static-type: 1 | True when this processor claims the XPath 3.1 Static Typing Feature |
| `*stream-accumulator-after-context*` | stream-type | stream-type: 4, streamability: 3 | XSLT 3.0 §19.8.9.1: where a call on accumulator-after stands — :BODY |
| `*stream-context-posture*` | stream-type | stream-type: 7, streamability: 4 | XSLT 3.0 §19.5: the posture of the construct that establishes the context. |
| `*stream-context-type*` | stream-type | stream-type: 6, streamability: 5 | XSLT 3.0 §19.2: the context item type, a U-type. U{N} when nothing narrows it; |
| `*stream-declared-variable-types*` | stream-type | stream-type: 1, streamability: 6 | XSLT 3.0 §19.1 Determining the Static Type of a Construct's VarRef row |
| `*stream-expression-root*` | stream-type | stream-type: 1, streamability: 1 | XSLT 3.0 §19.8.9.3: *STREAM-UNDER-HIGHER-ORDER*'s value at the root of |
| `*stream-in-pattern*` | stream-type | stream-type: 1, streamability: 1 | T while a pattern's predicate is assessed (XSLT 3.0 §19.8.10, through |
| `*stream-preceding-consuming*` | stream-type | stream-type: 1, streamability: 1 | XSLT 3.0 §19.8.9.1 rule 8: T once some preceding sibling of an |
| `*stream-repeated*` | stream-type | stream-type: 1 | T while the right operand of `!' is assessed: it is evaluated once |
| `*stream-user-function-param-types*` | stream-type | stream-type: 1, streamability: 1 | NIL, or a function of a function reference's (:qfunc …) HEAD and its |
| `*stream-variable-postures*` | stream-type | stream-type: 2, streamability: 2 | XSLT 3.0 §19.8.8.12 / XSLT 3.0 §19.8.5: the variables bound to a |
| `*stream-variable-types*` | stream-type | stream-type: 1, streamability: 6 | The DECLARED types of the variables in scope — an alist of (SYMBOL . |
| `*xpath-item-type-system*` | static-type | static-type: 1 | XPath's item types as a typing-kernel TYPE-SYSTEM. The kernel owns |

## memo (45)

| special | defined in | mentioned from (file: forms) | doc |
|---|---|---|---|
| `*accumulator-caches*` | accumulators | accumulators: 2, xslt: 1 | Per-transformation: accumulator declaration → eq-table (document root → |
| `*arg-conventions-memo*` | eval | eval: 1 | Name-IR object -> convention list. The name of a call site is the |
| `*arity-memo*` | eval | eval: 1 | Function object -> ((arity . accepts-p) ...). The lambda-list |
| `*as-item-type-identity-memo*` | instructions | instructions: 1 | as= item-type NAME string -> (bindings default . keyword). |
| `*as-item-type-plan-memo*` | instructions | instructions: 1 | as= item-type string -> (bindings default identity . name-shaped). |
| `*as-plan-memo*` | instructions | instructions: 2 | as= string OBJECT -> its AS-PLAN. Keyed by identity, as |
| `*atomic-type-memo*` | eval | eval: 1 | LOCAL string object (from the parser IR) -> (prefix bindings . keyword). |
| `*call-site-memo*` | eval | eval: 2 | Call IR (NAME . ARGS), by identity -> its CALL-SITE. Weak on the key, |
| `*call-site-memo-front*` | eval | eval: 2 | *CALL-SITE-MEMO*'s last eight answers (%MEMO-FRONT-GET), read before the |
| `*compile-pattern-memo*` | regex | regex: 2 | Pattern string OBJECT -> ((flags backend captures dialect version unicode . compiled) ...) — |
| `*compiled-ir-memo*` | closures | closures: 1 | An expression's IR, by identity -> its compiled closure (COMPILE-IR), or |
| `*doc-by-uri-cache*` | runtime | uri-schemes: 1 | fn:doc stability cache: uri -> document node, so doc($u) is |
| `*engine-scope-symbols-cache*` | engine-scope | engine-scope: 1 | *ENGINE-SCOPE-SPECIALS* resolved, once every one of them is: their |
| `*fn-arity-memo*` | eval | eval: 2 | Function symbol -> ((arity admitted . decided) ...). The lookup below |
| `*fn-arity-memo-40*` | eval | eval: 2 | *FN-ARITY-MEMO*'s twin under CK:*LANGUAGE-VERSION* :4.0, where |
| `*fn-seq-type-memo*` | eval | eval: 1 | SequenceType string -> CHECK PLAN. F&O's whole argument population is |
| `*fn-signature-cache*` | signatures | eval: 1, signatures: 1 | name/arity -> (parameter-seq-types . return-seq-type), parsed once. |
| `*foreign-class-memo*` | foreign-door | foreign-door: 1 | CLASS → T or :NO, whether a node of that class is FOREIGN (FOREIGN-NODE-P): |
| `*function-memo*` | instructions | instructions: 1, xslt: 1 | Per transform (CALL-WITH-TRANSFORM-SCOPE binds it): a cell (TABLES), |
| `*function-memoizable*` | instructions | compiler: 1, instructions: 2 | XSLT-FUNCTION → T when its calls may be answered from a memo: the |
| `*html5-attribute-cache*` | html5-navigator | html5-navigator: 1 | Element → its list of HTML5-ATTRIBUTE nodes, built on first request. |
| `*identity-copy-memo*` | instructions | instructions: 1, xslt: 1 | Per-transform memo: (node . mode) → :yes / :no. Bound by TRANSFORM; |
| `*integer-set-memo*` | eval | eval: 1 | Sequence (a list) -> (SET . LAST-CONS), SET an EQL hash set of its |
| `*join-index-memo*` | eval | eval: 1 | Scaffold document -> (predicate IR -> (slot -> ENTRY)), the implicit |
| `*memo*` | peg | peg: 2, reader: 1 |  |
| `*navigational-step-memo*` | eval | eval: 1 | IR object -> T or NIL, NAVIGATIONAL-STEP-IR-P's verdict on it. Whether an |
| `*package-globals-cache*` | instructions | instructions: 1, xslt: 1 | Per-transformation memo: compiled package → its evaluated global |
| `*pattern-memo-clearer*` | heddle-unicode | regex: 1 | A function of no arguments that empties the function library's compiled |
| `*predicate-invariance-memo*` | eval | eval: 1 | Predicate IR object -> :free / :document / :none. The verdict is a |
| `*production-memo*` | peg | peg: 2, reader: 1 | Production name -> #(PRODUCTION OVERRIDE LEXICAL-P INDEX), what |
| `*sd-line-index-cache*` | scaffold | scaffold: 1 | SCAFFOLD-DOCUMENT → sorted vector of byte offsets, one past each |
| `*sd-local-id-memo*` | scaffold | — | Scaffold document -> (EQUAL table: local name -> id or :none). The |
| `*sequence-vector-memo*` | eval | eval: 1 | List object -> the same items as a simple-vector. Sequences are |
| `*static-module-cache*` | compiler | compiler: 2, static-exclusion: 2 | Within one COMPILE-STYLESHEET, KEY (truename, with any #fragment) → |
| `*stream-sweep-memo*` | streamed | streamed: 2 | IR object -> a plist, the context node's kind -> (POSTURE . SWEEP) |
| `*sub-picture-cache*` | format-number | format-number: 1 | Parsed sub-pictures, keyed on (PICTURE-STRING . DECIMAL-FORMAT) — |
| `*sub-picture-cache-limit*` | format-number | format-number: 1 | Entries past which *SUB-PICTURE-CACHE* is cleared rather than grown. |
| `*timezone-source-cache*` | tz | tz: 3 | Directory namestring -> its TZ-SOURCE, and zone file namestring -> its |
| `*timezone-sources-memo*` | tz | tz: 1 | TIMEZONE-SOURCES' answers, keyed by everything that chooses them: the |
| `*type-alternative-ir-memo*` | eval | eval: 1 | Parsed XPath per xs:alternative test string — a schema's alternatives |
| `*xdm-scope-cache*` | navigator | navigator: 1 | Shared raw scope object → derived XDM scope. The backends share |
| `*xsl-function-memo*` | eval | eval: 1 | Name-IR object -> (stylesheet fns count . ((arity fn . found-p) ...)). |
| `*xsl-function-memo-front*` | eval | eval: 1 | *XSL-FUNCTION-MEMO*'s last eight answers, read before the table |
| `*xsl-number-count-memo*` | instructions | instructions: 3, xslt: 1 | NIL, or (bound per transformation by TRANSFORM, from its TRANSFORM-SCOPE) the |
| `*xslt-declared-element-memo*` | vocabulary | vocabulary: 1 | A symbol of the xsl vocabulary package -> which declared tables list its |

## declared-constant (277)

| special | defined in | mentioned from (file: forms) | doc |
|---|---|---|---|
| `+absent+` | runtime | eval: 2, instructions: 1, runtime: 1, string: 1 | Sentinel for an absent XPath context item. Distinct from NIL (the |
| `+adaptive-prefixed-namespaces+` | builder | builder: 1 | Serialization 3.1 §10: a function item's name `is output as a lexical |
| `+alphabetic-token-letters+` | instructions | instructions: 1 | Format tokens that name an ALPHABET beyond a / A — XSLT 3.0 §12.4: |
| `+apply-order+` | pul | pul: 1 | XQUF 3.0 §8.2.3: `First, all upd:insertInto, upd:insertAttributes, |
| `+archive-part-schemes+` | uri-schemes | result-delivery: 1, uri-schemes: 2 | The schemes naming a PART inside a zip archive: `zip:' and `jar:' |
| `+arith-b2-rows+` | eval | eval: 1 | Each binary arithmetic operator's XPath 3.1 appendix B.2 row name (the |
| `+array-function-parameter+` | eval | eval: 1 | The parameter of an array treated as a function: `function(xs:integer) |
| `+as-memo-bound+` | instructions | instructions: 1 | Entries a content-keyed as= memo may hold before it is cleared. |
| `+ascii-name-class+` | scaffold | scaffold: 3 | One byte per ASCII code: bit 0 NameStartChar, bit 1 NameChar. |
| `+attribute-escape-octets+` | piece-xml | piece-xml: 2 | The bytes that may start what an attribute value escapes: text's, and |
| `+axes+` | xqueryx | xqueryx: 1, xqueryx-emit: 3 | XQueryX axis name -> IR axis keyword. |
| `+axis-empty-from+` | static-type | static-type: 1 | AXIS -> the node kinds from which it provably selects NOTHING. |
| `+axis-heads+` | stream-type | stream-type: 4, streamability: 1, streamed: 20 | The thirteen axes, as the IR spells them. `@x' parses to |
| `+axis-ir+` | actions | actions: 1, print: 3 | [113] ForwardAxis and [116] ReverseAxis, in the engine's IR spelling; |
| `+axis-step-table+` | stream-type | stream-type: 1 | XSLT 3.0 §19.8.8.9's table `Streamability of Axis Steps Based on Context |
| `+axis-yield+` | static-type | static-type: 1 | AXIS -> what it yields where it is not empty. Declared rather than |
| `+binary-ops+` | xqueryx | xqueryx: 1, xqueryx-emit: 1 | XQueryX binary-operator element -> IR head. |
| `+builtin-record-errata+` | eval | eval: 1 | Draft errata in F&O 4.0's Appendix C field types, each read by its evident |
| `+calendar-designators+` | format-datetime | format-datetime: 1 | §9.8.4.8's designators — a calendar in no namespace must be one of them. |
| `+cast-lexical-tests+` | eval | eval: 1 | Target type name -> predicate on the whitespace-processed lexical |
| `+cast-matrix+` | eval | eval: 1 |  |
| `+cast-target-families+` | eval | eval: 2 |  |
| `+cast-whitespace-facets+` | eval | eval: 1 | whiteSpace facet for the cast targets that are NOT :collapse. Every |
| `+compile-stamp-operand-positions+` | compiler | compiler: 2 | Compile-time stamp head -> the 1-based position of its wrapped IR |
| `+complex-variety-names+` | fn40-schema-types | fn40-schema-types: 1 | A complex type's content-type keyword (XSD:XSD-COMPLEX-TYPE-CONTENT-TYPE) |
| `+conflict-exempt-component-names+` | compiler | compiler: 1 | Synthetic bucket names RECORD-VISIBILITY files that are NOT |
| `+conformance-error-namespace+` | conformance-notices | conformance-notices: 1 | The namespace of the strict mode's error code, NONCONFORMING: this |
| `+container-function-key-types+` | eval | eval: 3 | The parameter type of the function an array (spec:xpath-40#id-item-subtype-arrays “Subtyping Ar… |
| `+corpus-option-aliases+` | fn40-options | fn40-options: 1 | Option keys the test suites use where the draft has another, each with |
| `+csv-get-return-type+` | fn40-csv | fn40-csv: 1 | xs:string, the type the record's get function returns. |
| `+csv-option-types+` | fn40-csv | fn40-csv: 1 | Each option's required type, the `Type:' of its row in spec:fn-40#func-parse-csv |
| `+csv-scanner-options+` | fn40-csv | fn40-csv: 1 | The options spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays” describes for fn:csv-to… |
| `+csv-table-options+` | fn40-csv | fn40-csv: 2 | The options spec:fn-40#func-parse-csv “fn:parse-csv” describes for fn:parse-csv, which |
| `+datetime-field-sets+` | fn40-datetime | fn40-datetime: 1 | spec:fn-40#func-build-dateTime “fn:build-dateTime”'s eight sets of non-empty fields, each with … |
| `+datetime-kind-constructors+` | fn40-datetime | fn40-datetime: 1 | The constructor APPLY-XS-CONSTRUCTOR is asked for, by kind. |
| `+datetime-record-fields+` | fn40-datetime | fn40-datetime: 2 | The fields of fn:dateTime-record, in the draft's order. |
| `+day-names+` | format-datetime | format-datetime: 1 |  |
| `+day-names-de+` | format-datetime | format-datetime: 1 |  |
| `+decimal-format-rendition-properties+` | format-number | ast: 1, format-number: 2 | The properties spec:fn-40#func-format-number “fn:format-number” types `xs:string (: matching '.… |
| `+default-namespace-packages+` | environment | environment: 2, static-exclusion: 1 | Prefix → function namespace URI for function resolution, as every |
| `+default-validation-scope+` | compiler | compiler: 1 | The instructions an in-scope `[xsl:]default-validation' reaches, as the |
| `+direct-content-productions+` | notes | notes: 1 | The direct-constructor content productions whose terminals match |
| `+e2m-content-types+` | fn40-element-map | fn40-element-map: 2 | The type enumeration of fn:element-conversion-plan-record; an |
| `+e2m-layouts+` | fn40-element-map | fn40-element-map: 1 | The layout enumeration of fn:element-conversion-plan-record |
| `+e2m-name-formats+` | fn40-element-map | fn40-element-map: 1 | The values of the name-format option (spec:fn-40#element-and-attribute-names “Element and Attri… |
| `+e2m-option-names+` | fn40-element-map | fn40-element-map: 1 | The options spec:fn-40#func-element-to-map “fn:element-to-map” describes for fn:element-to-map,… |
| `+e2m-xml-namespace+` | fn40-element-map | fn40-element-map: 2 |  |
| `+e2m-xsi-namespace+` | fn40-element-map | fn40-element-map: 2 |  |
| `+edit-set-slots+` | edit-set | edit-set: 1 | The piece-document slots an edit set puts back on rollback: every one an edit |
| `+element-bearing-kinds+` | static-type | static-type: 1 | What a child:: step can yield — the kinds that live under an |
| `+empty-static-context+` | environment | environment: 2, instructions: 2, patterns: 1 | The static context every default environment shares. Immutable by |
| `+exsl-document-serialization-attributes+` | exslt-common | exslt-common: 1 | EXSLT common, exsl:document, its Element Syntax less href: |
| `+exslt-common-namespace+` | exslt-common | exslt-common: 1 | EXSLT common's namespace, whose one function here is node-set (decision |
| `+extended-pictographic-ranges+` | fn40-unicode-tables | fn40: 1 | Unicode 15.1.0 Extended_Pictographic: START END pairs. |
| `+finding-kinds+` | findings | findings: 2 |  |
| `+fixed-namespaces-conventional-prefixes+` | compiler | compiler: 1 | The :xslt-standard rows of DOM's one table of standard namespaces |
| `+fn-31-rule-door-types+` | eval | eval: 1 | ((PREFIX LOCAL ARITY) POSITION TYPE-STRING): an F&O 3.1 parameter whose |
| `+fn-40-arg-conventions+` | eval | eval: 1 | The fn: functions whose argument CONVENTIONS differ under a 4.0 host, |
| `+fn-40-declared-by-another-spec+` | environment | environment: 2 | Names F&O 4.0 declares that this engine ALREADY answered before 4.0, |
| `+fn-40-signatures-adopted+` | eval | eval: 3 | (PREFIX . LOCAL) of the functions F&O 3.1 AND 4.0 both declare whose |
| `+fn-namespace-uri+` | eval | ast: 1, eval: 4 | The standard function namespace, where F&O 4.0's built-in record types |
| `+fn-retired-by-draft+` | environment | environment: 1 | Functions an earlier F&O 4.0 draft declared and the tracked one (the draft |
| `+fn-signature-namespaces+` | eval | eval: 3, static-type: 1 | (URI . PREFIX) for the :functions rows of DOM's one table of standard |
| `+fn-signature-notation-section+` | eval | eval: 3 | F&O §1.4, `Function Signatures`, is the section that EXPLAINS the |
| `+fn-transform-options-40+` | fn-transform | fn-transform: 1 | The option names spec:fn-40#func-transform “fn:transform”'s fn:transform table describes (read … |
| `+fn-transform-stylesheet-options+` | fn-transform | fn-transform: 1 | The options that name the stylesheet; exactly one may be supplied |
| `+fn40-option-delegations+` | fn40-options | fn40-options: 1 | F&O 4.0 functions whose section has no options table of its own but takes |
| `+fn40-options-undescribed+` | fn40-options | fn40-options: 1 | F&O 4.0 functions with an $options parameter whose section describes no |
| `+generate-byte-limit+` | fn40 | fn40: 1 | How many bytes the items one fn:generate delivers may hold, by |
| `+generate-bytes-per-node+` | fn40 | fn40: 1 | The bytes %GENERATE-ITEM-BYTES charges each node of a tree fn:generate's |
| `+generate-item-limit+` | fn40 | fn40: 1 | How many items one fn:generate may deliver when its whole result is |
| `+grapheme-cluster-break-ranges+` | fn40-unicode-tables | fn40: 1 | Unicode 15.1.0 Grapheme_Cluster_Break: START END CLASS, every codepoint |
| `+hash-algorithms+` | fn40-hash | fn40-hash: 1 | The effective $algorithm values this engine supports — the five |
| `+host-profiles+` | xslt | xslt: 1 | THE NAMED HOST PROFILES (decision of 2026-11-29, internal record of 2026-11-29): each an alist of |
| `+html5-character-references+` | html5-character-references | fn40: 1, undeclared-entities: 1 | WHATWG's named character references as (NAME CODEPOINT...), NAME |
| `+html5-normalized-namespaces+` | piece-xml | piece-xml: 1 | Serialization 3.1 §6, verbatim: `During prefix normalization, any |
| `+html5-reference-strings+` | fn40 | fn40: 1 | +HTML5-CHARACTER-REFERENCES+ as an EQUAL hash table, name -> the string |
| `+html5-xlink-ns+` | html5-navigator | html5-navigator: 1 |  |
| `+html5-xml-ns+` | html5-navigator | html5-navigator: 1 |  |
| `+html5-xmlns-ns+` | html5-navigator | html5-navigator: 2 |  |
| `+ietf-daynames+` | datetime | datetime: 1 | dayname, the long forms first: a match is the longest, and `Mon' is a |
| `+ietf-monthnames+` | datetime | datetime: 1 | monthname, in calendar order: the position is the month. |
| `+ietf-tznames+` | datetime | datetime: 1 | tzname → offset in minutes, the table of F&O 3.1 §9.9.1; `UTC' before |
| `+implicit-namespace-bindings+` | navigator | ast: 1, navigator: 1 | The statically known namespaces of every XPath static context: the |
| `+implicit-variable+` | grammar | grammar: 5 | The name of the variable a focus function and a mapping arrow bind — |
| `+indic-conjunct-break-ranges+` | fn40-unicode-tables | fn40: 1 | Unicode 15.1.0 Indic_Conjunct_Break: START END CLASS (:consonant, |
| `+inner-stamps+` | xqueryx-emit | xqueryx-emit: 1 |  |
| `+integer-family-type-names+` | eval | eval: 3 | The thirteen built-in types whose value space is the integers. |
| `+ir-binders+` | eval | eval: 1 | The IR heads that bind a variable, each with how its subforms are walked |
| `+ir-escape-classes+` | ir-manifest | — | The ESCAPE classes — how a value produced under an IR head can |
| `+ir-opaque-forms+` | ir-shape | ir-shape: 2 | Forms the walk does NOT descend: sequence types and their parts. |
| `+iv+` | blake3 | blake3: 2, blake3-reference: 2 | BLAKE3 specification, section 2.2, Table 1: `Constants IV_0 … IV_7 used in the initialization of |
| `+json-boolean-options+` | json | json: 2 | The $options keys F&O 3.1 types as xs:boolean. |
| `+json-fn-namespace+` | json | json: 2 | The namespace of the XML representation of JSON (F&O 3.1 §17.4.2). |
| `+kind-test-spellings+` | print | print: 1 | The argument-less kind tests. |
| `+kind-tests+` | xqueryx | xqueryx: 1, xqueryx-emit: 1 | Kind tests with no arguments -> IR kind keyword. |
| `+lazy-sequence-chain+` | ir-manifest | — | The producer chain of the ONE lazy sequence carrier, declared: |
| `+lre-xsl-attributes+` | validate | validate: 1 | The attributes in the XSLT namespace XSLT 3.0 defines for a literal |
| `+map-function-parameter+` | eval | eval: 1 | The parameter of a map treated as a function: `function(xs:anyAtomicType) |
| `+map-new-function-name+` | eval | eval: 1 | The expanded name of map:new, the XSLT 3.0 drafts' map constructor |
| `+meter-check-every+` | engine-scope | engine-scope: 1 | Steps between two reads of the deadline and the host guard (the port's |
| `+module-stamp-heads+` | eval | eval: 1, static: 1 | The module static-context stamps EVAL-FORM hands to EVAL-MODULE-STAMP: |
| `+month-names+` | format-datetime | format-datetime: 1 |  |
| `+month-names-de+` | format-datetime | format-datetime: 1 |  |
| `+msg-permutation+` | blake3 | blake3: 1, blake3-reference: 1 | BLAKE3 specification, section 2.2, Table 2: the permutation applied to the message words after |
| `+name-octet-class+` | scaffold | scaffold: 2 | One octet's place in a tag's name, for %SCAN-QNAME-END: 0 ends it, 1 |
| `+node-kinds+` | stream-type | stream-type: 6, streamability: 9, streamed: 5 | The seven node kinds of the 28 fundamental item types (XSLT 3.0 §19.1). A |
| `+non-associative+` | print | print: 1 | Levels whose operator is not associative: `a = b = c' and `1 to 2 to 3' |
| `+non-constructor-target-types+` | eval | eval: 2 | The three xs: type names F&O 3.6.9 gives NO constructor function |
| `+number-format-sequence-ends+` | instructions | instructions: 1 | Start codepoint → the last value of its numbering sequence, where the |
| `+number-words-ordinal-units+` | format-integer | format-integer: 1 |  |
| `+number-words-tens+` | format-integer | format-integer: 1 |  |
| `+number-words-units+` | format-integer | format-integer: 1 |  |
| `+numbering-sequences+` | format-integer | format-integer: 1 | Supported numbering sequences: circled digits (zero to 50, the range the |
| `+operand-closing-tokens+` | lexer | lexer: 1 | The tokens that cannot BEGIN an operand or a sequence type: the end of |
| `+operand-opening-tokens+` | lexer | lexer: 1 | The tokens after which an operand must begin and which never END one: a |
| `+operator-keywords-40+` | lexer | lexer: 1 | The binary operator keywords XPath 4.0 adds, each with the token it |
| `+operator-spellings+` | print | print: 1 | Each binary IR head's operator as XQuery writes it. |
| `+optional-extensions+` | environment | environment: 1, eval: 4 | THE ONE TABLE of the optional extensions this engine knows the shape |
| `+optional-function-libraries+` | environment | — | Namespace URI -> the OPTIONAL ASDF system whose loading registers that |
| `+optional-navigator-backends+` | navigator | navigator: 1 | (PACKAGE-NAME-PREFIX . SYSTEM) for the host-tree libraries whose |
| `+or-self-axes+` | lexer | actions: 1, grammar: 1, lexer: 1 | The four axes XPath 4.0 adds, each (AXIS BASE DIRECTION): the 3.1 axis |
| `+outer-stamps+` | xqueryx-emit | print: 1, xqueryx-emit: 1 |  |
| `+output-declaration-names+` | ast | ast: 1 | The local names an output declaration may have: the serialization |
| `+output-spec-attribute-accessors+` | builder | builder: 1, compiler: 1 | The serialization attributes an output definition holds a parameter |
| `+parse-html-options+` | fn40-html | fn40-html: 1 | The options spec:fn-40#func-parse-html “fn:parse-html” describes for fn:parse-html. |
| `+pattern-rooting-functions+` | patterns | patterns: 1 | The functions XSLT 3.0 §5.5.3 @allowed-rooting-functions allows to root a pattern AND that this |
| `+place-zones+` | format-datetime | format-datetime: 1 | IANA timezone names this processor recognizes as a $place: (NAME |
| `+postfix-elements+` | xqueryx | xqueryx: 2 | Elements that may follow the primary or node test inside a |
| `+posture-lattice+` | stream-type | stream-type: 1 |  |
| `+postures+` | stream-type | stream-type: 1 | XSLT 3.0 §19.4, bottom first. Only the order matters to the kernel: a choice |
| `+primary-heads+` | xqueryx-emit | xqueryx-emit: 1 | The IR heads whose XQueryX element is in the schema's filterExpr group — |
| `+print-precedence+` | print | print: 2 | XQuery 3.1's operator levels, lowest first, as (NAME LEVEL HEAD…): [40] |
| `+public-dtd-entity-replacements+` | undeclared-entities | undeclared-entities: 1 | +HTML5-CHARACTER-REFERENCES+ as the replacement text HTML's XML DTD |
| `+raw-prefix-defaults+` | navigator | navigator: 1 | What NAMESPACE-URI-FOR-PREFIX answers for a prefix NO declaration in |
| `+rbnf-recursion-limit+` | rbnf | rbnf: 1 | ICU's RECURSION_LIMIT: a rule set that recurses deeper is in error. |
| `+reading-bundles+` | reading-profiles | reading-profiles: 2 | The three bundles, and no more: default, strict-text and suite-compatible. |
| `+readings-namespace+` | reading-profiles | context: 2, reading-profiles: 1 | The namespace of the reading profile's engine codes (UNKNOWN-READING, INCOMPLETE-SWITCH, |
| `+recognized-dropped-options+` | fn40-options | fn40-options: 1 | (NAME KEY …): option keys a draft once described for the function NAME |
| `+refused-package-module-code+` | compiler | compiler: 1 | The code an xsl:use-package answers when the package it names was offered to the library as a |
| `+regex-dialect-by-language-version+` | regex | regex: 1 | Language version -> the heddle dialect tiers its regular expressions |
| `+reserved-namespaces+` | ast | ast: 3 | The reserved namespaces, the eight XQuery 3.1 §4.18 Function |
| `+reserved-namespaces+` | compiler | compiler: 2, validate: 1 | XSLT 3.0 §5.1.3 Reserved Namespaces, in the order the section lists |
| `+result-document-attribute-value-types+` | instructions | instructions: 1 | The lexical spaces of xsl:result-document's attributes that XSLT's own |
| `+result-document-serialization-attributes+` | compiler | compiler: 1, exslt-common: 1 | The serialization attributes of xsl:result-document this engine's |
| `+reverse-axes+` | lexer | grammar: 1 | The reverse axes of XPath 3.1 (its ReverseAxis production; XPath 3.1 |
| `+rng-item*+` | number | number: 1 | item()*, as a function item's parameter and return type. |
| `+rng-map-type+` | number | number: 1 | map(xs:string, item()), the type `next' returns. |
| `+sa-instruction-heads+` | streamability | streamability: 1 | Every instruction head %EXECUTE-INSTRUCTION dispatches, plus the two |
| `+schedule+` | blake3 | blake3: 1 | The 7 rounds' message schedule, derived from +MSG-PERMUTATION+. |
| `+serialization-40-parameter-types+` | json | ast: 1, builder: 1, json: 1 | THE ONE LIST of the serialization parameters Serialization 4.0 adds that |
| `+serialization-namespace+` | xqueryx-emit | xqueryx-emit: 1 |  |
| `+serialization-parameter-lexical-domains+` | json | json: 1 | (NAME . PREDICATE) for each Serialization 3.1 parameter whose value type |
| `+serialization-parameter-types+` | json | json: 1 | F&O 3.1 §14.7.3's table: each serialization parameter's required type |
| `+serialization-parameters-namespace+` | builder | builder: 1 | The `output' namespace of Serialization 3.1 §3.1's |
| `+singleton-result-functions+` | stream-type | stream-type: 1 | XSLT 3.0 §19.8.1: the built-ins whose return type has maximum cardinality one |
| `+size-conventions+` | size-contracts | size-contracts: 2 | (PROFILE VERSION VARIANTS) per convention a producer here can honour. |
| `+size-quantities+` | size-contracts | size-contracts: 6 | The quantities convention xdm-nodes/1 can claim exact: nodes of each of |
| `+skipped-rec-features+` | readings | readings: 1 | THE TABLE of REC features the engine skips while still answering: one row |
| `+sort-finding-kinds+` | sort-notes | sort-notes: 1 |  |
| `+spec-error-codes+` | spec-codes | spec-codes: 4 | Every W3C error code this engine raises, declared once. |
| `+special-usage-handlers+` | stream-type | stream-type: 2 | XSLT 3.0 §19.8.9.N: the functions whose row in the derived table |
| `+standard-namespaces+` | navigator | navigator: 1 | THE ONE TABLE of the standard namespaces and their conventional |
| `+static-argument-error-tail+` | static-type | static-type: 1 | The last sentence of the static check's message |
| `+static-compile-stamps+` | static-type | static-type: 1 | The compile stamps a host wraps an expression in. Each is transparent |
| `+static-implicit-casts-40+` | static-type | static-type: 1 | XPath 4.0's implicit casts as (REQUIRED-IDENTITIES SOURCE RELATION WHY): |
| `+static-never-function-node-kinds+` | static-type | static-type: 3 | The node kinds that are never a function, a map or an array, in either |
| `+static-type-category-rules+` | static-type | static-type: 1 | Default rule per manifest category. Overridden per head below. |
| `+static-type-head-rules+` | static-type | static-type: 1 | Per-head overrides. A head absent here uses its category default. |
| `+static-type-rules+` | static-type | static-type: 2 | The two tables above as ONE kernel rule table keyed by the |
| `+stream-beyond-subtree-functions+` | streamed | streamed: 1 | fn: functions whose answer on a node is not a function of the node's |
| `+stream-constant-functions+` | streamed | streamed: 1 | fn: functions a constant let binding may call (%STREAM-CONSTANT-P): each |
| `+stream-fan-out-refused-heads+` | streamed | streamed: 1 | Instructions a fan-out branch cannot carry: they change the focus or |
| `+stream-fan-out-usages+` | streamed | streamed: 1 | The usage an instruction gives an operand that is its whole |
| `+stream-focus-absorbers+` | streamed | streamed: 1 | Zero-argument calls that read the context item by absorption |
| `+stream-focus-reading-functions+` | streamed | streamed: 2 | Functions that read the focus at any arity (F&O 3.1: fn:lang($t) and |
| `+stream-focus-string-readers+` | streamed | streamed: 1 | The +STREAM-FOCUS-ABSORBERS+ whose zero-argument form reads the context |
| `+stream-stamp-heads+` | streamed | streamed: 5 | COMPILE-XPATH's stamps: a sub-form of an instruction with one of these |
| `+stream-type-category-rules+` | stream-type | stream-type: 1 | Per-category defaults: XSLT 3.0 §19.8.8's proformas for the categories that |
| `+stream-type-head-rules+` | stream-type | stream-type: 1 | Per-head rules citing their XSLT 3.0 §19 section; a head absent here uses |
| `+stream-type-rules+` | stream-type | stream-type: 2 |  |
| `+streamed-violation-classes+` | streamed-violations | streamed-violations: 1 | Code → class, one per code the streamed validators raise (step W1). Each |
| `+sweep-lattice+` | stream-type | stream-type: 1 |  |
| `+sweeps+` | stream-type | stream-type: 1 | XSLT 3.0 §19.6: `a free-ranging expression has wider sweep than a consuming |
| `+system-properties-booleans+` | fn40-system-properties | fn40-system-properties: 1 | The boolean properties spec:fn-40#func-system-properties “fn:system-properties” requires, each … |
| `+text-escape-octets+` | piece-xml | piece-xml: 2 | The bytes that may start what text content escapes (%ESCAPE-SCAN-P; |
| `+text-stop-octets+` | scaffold | scaffold: 3 | The octets SCAFFOLD-SCAN's character-data loop must look at: `<' ends |
| `+transform-error-namespace+` | xslt | xslt: 1 | The namespace of the error codes this engine defines for TRANSFORM's own |
| `+two-token-keywords+` | lexer | lexer: 1 | The keywords whose grammar is two tokens, each (FIRST . SECOND): XPath |
| `+type-determined-refinements+` | stream-type | stream-type: 1 | The built-ins whose proforma NAVIGATION on a sequence argument is |
| `+tz-months+` | tz | tz: 1 |  |
| `+tz-source-files+` | tz | tz: 1 | The tz repository's data files zic compiles by default (its Makefile's |
| `+tz-weekdays+` | tz | tz: 1 |  |
| `+uca-collation-uri+` | fn40-collation | fn40-collation: 1 | spec:fn-40#func-collation (implements) “the scheme and path http://www.w3.org/2013/collation/UC… |
| `+unique-attributes-pairwise-limit+` | scaffold | scaffold: 2 | The most attributes, or namespace declarations, one start tag's uniqueness |
| `+unparsed-text-xml-extensions+` | uri-schemes | uri-schemes: 1 | File extensions read as an XML media type (text/xml, application/xml, |
| `+uri-default-ports+` | fn40-uri | fn40-uri: 1 | spec:fn-40#func-parse-uri “fn:parse-uri”: `Implementations should recognize the default ports |
| `+uri-hierarchical-schemes+` | fn40-uri | fn40-uri: 1 | Schemes this implementation knows to be hierarchical. spec:fn-40#func-parse-uri “fn:parse-uri” |
| `+uri-non-hierarchical-schemes+` | fn40-uri | fn40-uri: 1 | Schemes this implementation knows NOT to be hierarchical (see |
| `+us-zone-names+` | format-datetime | format-datetime: 1 | The timezone names conventional in North America by offset and season — |
| `+whatwg-entity-public-ids+` | html5-character-references | undeclared-entities: 1 | HTML Standard §14.2's public identifiers, in the Standard's order: a document |
| `+xml-namespace-uri+` | navigator | navigator: 2 |  |
| `+xml-namespace-uri+` | context | context: 4 | The xml: namespace URI per the XML 1.0 Namespaces spec. |
| `+xml-production-matchers+` | notes | notes: 2 | The six productions XQuery imports rather than defines, as DATA — |
| `+xml-space+` | notes | notes: 4 | S, from XML 1.0 — the definition A.2.4.1 points at for `whitespace |
| `+xpath-40-reserved-function-names+` | lexer | lexer: 1 | The XPath 4.0 draft's reserved function names, in its order — its |
| `+xpath-ir-escape+` | ir-manifest | — | HEAD → escape class (+IR-ESCAPE-CLASSES+) for every head of |
| `+xpath-ir-heads+` | ir-manifest | ir-manifest: 2, static-type: 1, stream-type: 1 | The core XPath IR vocabulary: (head category description). |
| `+xpath-ir-shapes+` | ir-shape | ir-shape: 1 | (HEAD MIN MAX STRICT) for every head of +XPATH-IR-HEADS+ — see the |
| `+xpath-reserved-function-names+` | lexer | lexer: 1 | XPath 3.1 §A.3 Reserved Function Names, in the REC's order: “The |
| `+xqt-error-variable-names+` | eval | eval: 1 | The variables a catch clause binds. XQuery 3.1 §3.17 Try/Catch |
| `+xqt-error-variable-names-40+` | eval | eval: 1 | The two catch-clause variables XQuery 4.0 adds (spec:xquery-40#id-try-catch “Try/Catch Expressi… |
| `+xqt-errors-uri+` | context | compiler: 2, eval: 1, instructions: 2, xslt: 1 | Namespace of every W3C-defined error code. |
| `+xquery-40-predeclared-namespaces+` | ast | ast: 1 | The :xquery-40 rows of DOM's one table of standard namespaces that are |
| `+xquery-context-components+` | context-table | context-table: 4 | All 39 declared components. No summary count of what is carried is |
| `+xquery-dynamic-context-components+` | context-table | context-table: 1 | XQuery 3.1 §2.1.2 dynamic context components — the ones ADDITIONAL |
| `+xquery-predeclared-namespaces+` | ast | ast: 1 | The :xquery rows of DOM's one table of standard namespaces that are not |
| `+xquery-static-context-components+` | context-table | context-table: 1 | XQuery 3.1 §2.1.1 static context components, joined to the engine. |
| `+xquf-basic-updating-heads+` | static | static: 1 | XQUF 3.0 §2.2's basic updating expressions: `Basic updating expression are |
| `+xquf-category-rules+` | static | static: 1 | IR head -> the rule classifying a form with it, each (F FNS). A head |
| `+xquf-grammar-deltas+` | grammar | grammar: 1 | What XQUF 3.0 does to base productions, in REGISTER-GRAMMAR-EXTENSION's |
| `+xquf-module-wrapper-heads+` | static | static: 2 | The heads of the stamps EVAL-FORM passes through before it reaches a |
| `+xquf-productions+` | grammar | grammar: 1 | The productions XQUF 3.0 adds, (NUMBER NAME TERM), numbered as its |
| `+xquf-transparent-heads+` | static | static: 1 | Heads whose category is the OR of their operands', none prohibited: the |
| `+xqx-binders+` | context-accessors | context-accessors: 2 | Every XQueryX element that extends the in-scope variable set. |
| `+xqx-binding-containers+` | context-accessors | context-accessors: 1 | Elements whose DESCENDANTS bind, and whose bindings must reach the |
| `+xqx-name-shapes+` | context-accessors | context-accessors: 1 | Shape keyword -> extractor. |
| `+xqx-namespace-declaration-sites+` | context-accessors | — | EVERY XQueryX element this accessor treats as adding to statically |
| `+xqx-predeclared-namespaces+` | context-accessors | actions: 5, context-accessors: 3, xqueryx: 2 | The :xquery rows of DOM's one table of standard namespaces (internal record of 2026-11-05 |
| `+xqx-prolog-namespace-sites+` | context-accessors | context-accessors: 1 | The prolog elements that add to statically known namespaces, and |
| `+xqx-scope-boundaries+` | context-accessors | context-accessors: 1 | Elements NOTHING escapes: a construct whose bindings are scoped to |
| `+xqx-variable-declaration-sites+` | context-accessors | — | Every XQueryX element the VARIABLES accessor treats as declaring or |
| `+xqxuf-insert-positions+` | xqueryx | xqueryx: 2 | An :XQUF-INSERT POSITION (XQUF 3.0 §5.1's InsertExprTargetChoice) -> |
| `+xqxuf-namespace+` | xqueryx | xqueryx: 1 | XQUF 3.0 Appendix E.1's target namespace, written with the prefix xqxuf. |
| `+xs-uri+` | navigator | navigator: 7, patterns: 1, piece: 1 | The XML Schema namespace — the home of every built-in annotation. |
| `+xsd-list-types+` | eval | eval: 1 | XSD LIST types, mapped to their item type. |
| `+xsd-namespace-uri+` | eval | eval: 10, fn40-xsd-validator: 1, instructions: 1 | The XML Schema namespace, which `xs:` conventionally abbreviates. |
| `+xsd-type-namespace+` | compiler | compiler: 2 |  |
| `+xsd-type-prefix+` | eval | eval: 8, static-type: 1, stream-type: 1 | The prefix designator the ENGINE's own type names carry: the XSD |
| `+xsd-validator-modes+` | fn40-xsd-validator | fn40-xsd-validator: 1 | The values of `validation-mode' (spec:fn-40#func-xsd-validator “fn:xsd-validator”). |
| `+xsd-validator-options+` | fn40-xsd-validator | fn40-xsd-validator: 1 | The options spec:fn-40#func-xsd-validator “fn:xsd-validator” describes. |
| `+xsl-elements-stripped-before+` | compiler | compiler: 1 | XSLT 3.0 §4.3: "Any whitespace text node whose immediate |
| `+xsl-elements-stripped-regardless-of-xml-space+` | compiler | compiler: 1 | XSLT 3.0 §4.3: "Any whitespace text node whose parent is one of the |
| `+xsl-namespace+` | package | builder: 1, compiler: 24, ir: 1, static-exclusion: 3, validate: 11, vocabulary: 1, xslt: 1 |  |
| `+xsl-namespace-uri+` | context | context: 4, fn40-system-properties: 1 |  |
| `+xsl-original-function-name+` | eval | eval: 2 | The expanded name of xsl:original (XSLT 3.0 §3.5.3.4), as |
| `+xsl-original-name+` | ir | compiler: 6, instructions: 2 | The expanded name of the symbolic reference xsl:original (§3.5.3.4), |
| `+xsl-sort-attribute-roles+` | vocabulary | vocabulary: 1 | The six attribute names §13.1 declares on xsl:sort, and the keyword |
| `+xsl-sort-value-spaces+` | vocabulary | vocabulary: 2 | The value space each of xsl:sort's attributes admits, by role. |
| `+xsl-system-properties+` | context | context: 3, fn40-system-properties: 2 | The system properties in the XSLT namespace, and this engine's |
| `+xslt-30-serialization-attributes+` | builder | builder: 1, compiler: 1 | The serialization attributes XSLT 3.0 §26 Serialization gives xsl:output |
| `+xslt-40-attribute-additions+` | attribute-models | validate: 1 | Per XSLT element, the unqualified attributes the XSLT 4.0 schema permits beyond the XSLT |
| `+xslt-40-declaration-additions+` | attribute-models | validate: 1 | The declarations XSLT 4.0 adds to +XSLT-DECLARATION-ELEMENTS+: xsl:item-type (the tracked |
| `+xslt-40-declared-defaults+` | stream-type | stream-type: 1 | The default values XSLT 4.0 declares for its own fn-namespace functions' |
| `+xslt-40-defined-elements+` | vocabulary | vocabulary: 1 | The local names of every element the tracked XSLT 4.0 draft |
| `+xslt-40-empty-elements+` | attribute-models | validate: 1 | The XSLT 4.0 elements whose element syntax declares no content (the tracked draft's |
| `+xslt-40-instruction-elements+` | compiler | compiler: 1 | The XSLT 4.0 elements whose element syntax says `Category: instruction' |
| `+xslt-40-lre-attribute-additions+` | attribute-models | validate: 1 | The attributes in the XSLT namespace XSLT 4.0 adds to a literal result element's |
| `+xslt-40-only-functions+` | environment | environment: 1 | Standard-namespace functions XSLT 4.0 defines and XSLT 3.0 did not — |
| `+xslt-40-relaxed-attribute-values+` | attribute-models | validate: 1 | (ELEMENT (ATTRIBUTE . TYPE) …): the attributes of +XSLT-ATTRIBUTE-VALUE-TYPES+ whose value |
| `+xslt-40-relaxed-content-models+` | attribute-models | validate: 1 | (ELEMENT . MODEL): the elements of +XSLT-CONTENT-MODELS+ whose content XSLT 4.0's schema |
| `+xslt-attribute-model-gaps+` | attribute-models | validate: 1 | Elements NOT enforced — now two, and for a different reason than |
| `+xslt-attribute-value-types+` | attribute-models | validate: 1 | (element (attribute . type) …) for the attributes whose VALUE this |
| `+xslt-content-models+` | attribute-models | validate: 1 | (element kind [:mixed] particles) — see XTSE0010 in validate.lisp. |
| `+xslt-declaration-elements+` | attribute-models | static-exclusion: 1, validate: 1 | xsl: elements that may be children of xsl:stylesheet — see XTSE0010 |
| `+xslt-element-attributes+` | attribute-models | validate: 1 | Unqualified attributes each XSLT element permits, per the W3C schema. |
| `+xslt-empty-elements+` | validate | validate: 1 | The XSLT 3.0 elements whose element syntax declares no content. |
| `+xslt-enumerated-value-types+` | attribute-models | validate: 1 |  |
| `+xslt-instruction-elements+` | compiler | compiler: 1 | The XSLT 3.0 elements whose element syntax says `Category: |
| `+xslt-instruction-names+` | compiler | compiler: 1 | The xsl: elements usable as INSTRUCTIONS — what fn:element-available |
| `+xslt-ir-escape+` | ir | — | HEAD → escape class (see +IR-ESCAPE-CLASSES+ in src/eval/ir-manifest.lisp) |
| `+xslt-ir-heads+` | ir | streamability: 1 | The XSLT IR head vocabulary, declared — the XSLT half of what |
| `+xslt-ir-shapes+` | ir-shapes | ir-shapes: 1 | (HEAD MIN MAX STRICT) for every head of +XSLT-IR-HEADS+. |
| `+xslt-only-functions+` | environment | environment: 2, instructions: 2 | The functions of XSLT 3.0 appendix G.2 that exist ONLY in XSLT — the |
| `+xslt-operand-forms+` | ir-shapes | ir-shapes: 1 | The operand FORMS instructions carry — not instructions themselves, |
| `+xslt-streamability-categories+` | ir | streamability: 1, validate: 1 | The streamability categories XSLT 3.0 §19.8.5 @categories-defined defines, written once. |
| `+xslt10-functions+` | context | context: 1 | The 36 functions of an XSLT 1.0 processor's default function namespace, |

## unmentioned (1)

| special | defined in | mentioned from (file: forms) | doc |
|---|---|---|---|
| `*type-operator-spellings*` | operators | — | Postfix operators taking a SEQUENCE TYPE on the right, in binding |

