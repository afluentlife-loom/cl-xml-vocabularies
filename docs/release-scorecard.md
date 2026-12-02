# Scorecard: one gate, suite by suite

Every number on this page is read from one gate's results stream (its
grammar is tools/gate-results/gate-results.rnc), none written by hand.
The gate ran commit e269c07708ad590573cf4310efced6e78d876a5d
(SBCL 2.6.9), starting 2026-11-29T18:49:09Z; the stream is i372-results.xml, 8,186,138 bytes,
SHA-256 73cdea25d96cda57ecab48335a5ad09e1dc6408748d21acb163ba91512563e6f.

tools/release-scorecard.lisp reads the stream (READ-STREAM) into
data/release-scorecard.sexp and renders this page from it
(RENDER-SCORECARD); the gate suite release-scorecard holds the page to the
data. A suite's pass, fail, skip and booked are its `<result>`: booked counts
the failures the tree books by name or ceiling, which keep the gate green;
fail, the failures nothing books; skip, what the suite did not run. Each
suite counts its own unit — a corpus driver its cases, a guard its checks.

## The gate

| pass | fail | skip | booked | status |
|---:|---:|---:|---:|---|
| 454,019 | 0 | 8,032 | 588 | GREEN |

## The four W3C test corpora, case by case

From the stream's case records, each case once per corpus: pass when a
suite passed it, fail when one failed it and none passed, not run when no
suite of the corpus ran it. Declined is that corpus's total in
docs/declined-features.md's terms: the cases not run that no suite of the
gate ran (a QT4 case a QT3 band ran is not run in QT4 and not declined).

| corpus | cases | pass | fail | not run | declined |
|---|---:|---:|---:|---:|---:|
| qt3 | 31,821 | 31,505 | 5 | 311 | 311 |
| qt4 | 50,156 | 48,247 | 323 | 1,586 | 1,090 |
| xslt30 | 11,720 | 11,512 | 31 | 177 | 177 |
| xslt40 | 13,793 | 13,334 | 248 | 211 | 211 |

## The corpora's suites

The gate labels that run each upstream suite, with their own counts.

| corpus | suite | pass | fail | skip | booked |
|---|---|---:|---:|---:|---:|
| QT3 (XPath and XQuery 3.1) | qt3-implemented (the XPath band) | 25,538 | 0 | 3,822 | — |
| QT3 (XPath and XQuery 3.1) | qt3-xquery-band-booked (the XQuery band) | 5,760 | 0 | 163 | 3 |
| QT3 (XPath and XQuery 3.1) | qt3-misc-band | 209 | 0 | 137 | — |
| QT4 (XPath and XQuery 4.0 drafts) | qt4-gate | 48,178 | 0 | 1,660 | 319 |
| QT4 (XPath and XQuery 4.0 drafts) | qt4-31-band (QT4's 3.1-only cases at 3.1) | 70 | 0 | 507 | 4 |
| XSLT 3.0 | xslt30-ceilings | 11,409 | 0 | — | — |
| XSLT 3.0 | xslt30-conformance | 1,729 | 0 | 7 | — |
| XSLT 3.0 | xslt30-10-band | 10 | 0 | 0 | 12 |
| XSLT 4.0 (draft) | xslt40-gate | 12,274 | 0 | 1,292 | 227 |
| XSLT 4.0 (draft) | xslt40-30-band | 79 | 0 | 0 | 19 |
| XSLT 4.0 (draft) | xslt40-regex20-band | 981 | 0 | 4 | 2 |
| W3C XML Conformance Test Suite | xmlconf-ceilings | 2,239 | 0 | 327 | — |
| RDF 1.1 syntaxes | rdfxml-conformance | 166 | 0 | 0 | — |
| RDF 1.1 syntaxes | turtle-conformance | 313 | 0 | 0 | — |
| RDF 1.1 syntaxes | ntriples-conformance | 70 | 0 | 0 | — |
| SPARQL 1.1 | sparql-manifest-ceilings | 89 | 0 | — | — |
| SPARQL 1.1 | sparql-dawg-curated | 11 | 0 | 0 | — |
| RELAX NG | relaxng-spectest | 966 | 0 | — | — |
| RELAX NG | relaxng-compacttest | 87 | 0 | — | — |
| ISO Schematron | schematron-conformance | 48 | 0 | — | — |
| ISO Schematron | schematron-2025 | 31 | 0 | — | — |
| ISO Schematron | schematron-edition-deltas | 43 | 0 | — | — |
| XLink, XPointer, XInclude | xlink-conformance | 158 | 0 | 0 | — |
| XLink, XPointer, XInclude | xpointer-conformance | 13 | 0 | — | — |
| XLink, XPointer, XInclude | xinclude-conformance | 42 | 0 | — | — |
| XForms 1.1 | xforms | 2,278 | 0 | 0 | — |
| SCXML 1.0 | scxml | 316 | 0 | — | — |

## What the gate declines, per corpus

The cases each corpus skips that no suite of the gate ran, by verdict
(docs/declined-features.md has them cause by cause; principled, a spec
option, version or implementation-defined choice taken on purpose;
harness, a choice about what the gate runs; gap, the engine cannot do it).
Rebuilt from this stream, the table equals
docs/declined-features.md for every corpus the stream ran.

| corpus | declined | principled | harness | gap |
|---|---:|---:|---:|---:|
| qt3 | 311 | 306 | 2 | 3 |
| qt4 | 1,090 | 1,086 | 2 | 2 |
| xslt30 | 177 | 176 | 1 | 0 |
| xslt40 | 211 | 209 | 1 | 1 |

## Every suite

In the stream's order.

| suite | pass | fail | skip | booked |
|---|---:|---:|---:|---:|
| reader-test | 65 | 0 | — | — |
| reader-migration-test | 95 | 0 | — | — |
| xsd-test | 775 | 0 | — | — |
| xsd-migration-test | 237 | 0 | — | — |
| coercion-tests | 55 | 0 | — | — |
| streamed-execution | 166 | 0 | — | — |
| engine-gap-regressions | 5,978 | 0 | — | — |
| expected-file-ratchet | 645 | 0 | 0 | — |
| scaffold-differential | 284 | 0 | — | — |
| saxon-differential | 70 | 0 | — | — |
| c14n-parity | 198 | 0 | — | — |
| piece-differential | 213 | 0 | — | — |
| piece-output-spec | 37 | 0 | 4 | — |
| mutation-differential | 785 | 0 | 1 | — |
| records-equivalence | 59 | 0 | — | — |
| records-guard | 12 | 0 | — | — |
| records-dev-mode | 10 | 0 | — | — |
| grammar-conflict-guard | 3 | 0 | — | — |
| fuzz-ledger | 27 | 0 | 0 | — |
| type-annotation-guard | 10 | 0 | — | — |
| import-schema-guard | 7 | 0 | — | — |
| validation-guard | 10 | 0 | — | — |
| typed-matching-guard | 12 | 0 | — | — |
| accumulator-guard | 4 | 0 | — | — |
| evaluate-guard | 7 | 0 | — | — |
| static-expression-guard | 20 | 0 | — | — |
| dynamic-evaluation-guard | 46 | 0 | — | — |
| perf-ratchet-guard | 106 | 0 | 0 | — |
| sequence-result-guard | 65 | 0 | — | — |
| document-order-index | 1 | 0 | — | — |
| result-text-runs | 1 | 0 | — | — |
| result-delivery | 38 | 0 | — | — |
| xquery-tests | 96 | 0 | 0 | — |
| xqueryx-tests | 31,955 | 0 | 0 | — |
| clos-navigator | 5 | 0 | — | — |
| navigator-name-symbols | 190 | 0 | 0 | 1 |
| foreign-doors | 45 | 0 | 0 | 1 |
| qt4-extension-pins | 1,571 | 0 | — | — |
| dependents-smoke | 11 | 0 | 1 | 0 |
| xforms | 2,278 | 0 | 0 | — |
| scxml | 316 | 0 | — | — |
| xslt-vocab-conformance | 1 | 0 | — | — |
| fn-signature-conformance | 1 | 0 | — | — |
| static-typing-guard | 1 | 0 | — | — |
| static-argument-controls | 68 | 0 | 0 | — |
| typing-kernel | 1 | 0 | 0 | — |
| coercion-kernel | 1 | 0 | 0 | — |
| fn40 | 1 | 0 | 0 | — |
| map-order | 1 | 0 | 0 | — |
| ir-manifest-conformance | 1 | 0 | — | — |
| xslt-ir-manifest-conformance | 1 | 0 | — | — |
| escape-doors | 1 | 0 | — | — |
| ir-shapes | 1 | 0 | — | — |
| specials-census | 1 | 0 | — | — |
| engine-host-isolation | 1 | 0 | — | — |
| engine-host-requests | 1 | 0 | — | — |
| dynamism-census | 1 | 0 | — | — |
| sparql-manifest-ceilings | 89 | 0 | — | — |
| sparql-dawg-curated | 11 | 0 | 0 | — |
| rdfxml-conformance | 166 | 0 | 0 | — |
| turtle-conformance | 313 | 0 | 0 | — |
| ntriples-conformance | 70 | 0 | 0 | — |
| ncname-production | 98 | 0 | — | — |
| xpointer-conformance | 13 | 0 | — | — |
| xinclude-conformance | 42 | 0 | — | — |
| xmlconf-ceilings | 2,239 | 0 | 327 | — |
| docx-splice | 10 | 0 | — | — |
| dependency-guard | 31 | 0 | — | — |
| dependency-pins | 22 | 0 | 0 | — |
| cold-compile-guard | 298 | 0 | — | — |
| navigator-conformance | 34 | 0 | — | — |
| numeric-fast-path-guard | 80,271 | 0 | — | — |
| source-blit-guard | 32 | 0 | — | — |
| spec-code-conformance | 1 | 0 | — | — |
| spec-rule-conformance | 405 | 0 | — | — |
| spec-corpus | 232 | 0 | 0 | — |
| html5-navigator | 59 | 0 | 3 | — |
| section-anchors | 218 | 0 | 0 | — |
| spec-queries | 623 | 0 | 0 | — |
| spec-continuity | 21 | 0 | 0 | — |
| code-document | 100 | 0 | 0 | — |
| code-dom-builder | 65 | 0 | — | — |
| code-dom-schema | 8 | 0 | — | — |
| gate-results | 82 | 0 | — | — |
| code-dom-lossless | 24 | 0 | 3 | — |
| code-dom-transform | 10 | 0 | — | — |
| code-dom-lazy | 10 | 0 | — | — |
| code-dom-owners | 6 | 0 | — | — |
| form-address | 50 | 0 | 33 | — |
| lossless-edit | 35 | 0 | 0 | — |
| xlink-conformance | 158 | 0 | 0 | — |
| relaxng-spectest | 966 | 0 | — | — |
| relaxng-compacttest | 87 | 0 | — | — |
| schematron-conformance | 48 | 0 | — | — |
| schematron-2025 | 31 | 0 | — | — |
| schematron-edition-deltas | 43 | 0 | — | — |
| literate-parity | 1 | 0 | — | — |
| rev-uri | 107 | 0 | — | — |
| reltable | 53 | 0 | — | — |
| reltable-complete | 48 | 0 | — | — |
| capability-conformance | 3 | 0 | — | — |
| changeset | 21 | 0 | — | — |
| typed-id | 14 | 0 | — | — |
| iri | 31 | 0 | — | — |
| reference | 34 | 0 | — | — |
| source-parse | 1,778 | 0 | — | — |
| literate-schema | 32 | 0 | — | — |
| ontology-freshness | 23 | 0 | 38 | — |
| xslt30-conformance | 1,729 | 0 | 7 | — |
| xslt30-ceilings | 11,409 | 0 | — | — |
| xslt30-consing-ceilings | 212 | 0 | 0 | — |
| xslt30-skip-ceilings | 212 | 0 | 0 | — |
| xslt30-ir-shape-conformance | 126 | 0 | 15 | — |
| xslt30-10-band | 10 | 0 | 0 | 12 |
| xslt40-gate | 12,274 | 0 | 1,292 | 227 |
| xslt40-30-band | 79 | 0 | 0 | 19 |
| xslt40-regex20-band | 981 | 0 | 4 | 2 |
| accumulator-parity | 7 | 0 | — | — |
| validated-stream-differential | 4 | 0 | — | — |
| validation-differentials | 15 | 0 | — | — |
| streaming-memory | 196 | 0 | — | — |
| streaming-census | 134 | 0 | — | — |
| streaming-done | 0 | 0 | 1 | — |
| discipline-guards | 819 | 0 | — | — |
| xquery-context-table | 28 | 0 | — | — |
| xquery-context-accessors | 37 | 0 | — | — |
| xquery-scope-oracle | 10 | 0 | — | — |
| pg-collation-oracle | 33 | 0 | 0 | — |
| xquery-context-matrix | 19 | 0 | — | — |
| perf-ratchet | 11 | 0 | 0 | — |
| stream-type-conformance | 63,986 | 0 | — | — |
| streamability-conformance | 20,632 | 0 | — | — |
| matches-matrix | 87 | 0 | — | — |
| composition-matrix | 109 | 0 | — | — |
| temporal-lexical-census | 1,227 | 0 | — | — |
| numeric-binary-lexical-census | 3,215 | 0 | — | — |
| cast-error-code-census | 1,519 | 0 | — | — |
| fn-conversion-census | 64 | 0 | — | — |
| numeric-cast-representative | 43 | 0 | — | — |
| value-shape-streamability | 77 | 0 | — | — |
| scanner-source-differential | 90,471 | 0 | — | — |
| stream-fold-namespace-dispatch | 14 | 0 | — | — |
| calendar-conformance | 1,269 | 0 | — | — |
| attribute-implementation-audit | 1 | 0 | — | — |
| unicode-class-boundaries | 16,026 | 0 | — | — |
| select-tests-self-check | 9 | 0 | — | — |
| swift-dom-anchor | 51 | 0 | — | — |
| m2-channel-coverage | 1 | 0 | — | — |
| boundary-control | 1 | 0 | — | — |
| code-graph-roots | 14 | 0 | — | — |
| release-scorecard | 14 | 0 | — | — |
| m1-derivation-clones | 1 | 0 | — | — |
| m3-provenance | 1 | 0 | — | — |
| membrane-coverage | 1 | 0 | — | — |
| graph-test | 33 | 0 | — | — |
| qt3-implemented | 25,538 | 0 | 3,822 | — |
| qt3-consing-ceilings | 288 | 0 | 0 | — |
| qt3-skip-ceilings | 394 | 0 | 0 | — |
| qt3-ir-shape-conformance | 67 | 0 | 14 | — |
| qt3-expected-error-ledger | 1 | 0 | — | — |
| qt3-code-mismatch-ledger | 1 | 0 | — | — |
| qt3-assert-type-ledger | 1 | 0 | — | — |
| qt3-assert-ledger | 1 | 0 | — | — |
| qt3-xquery-band-booked | 5,760 | 0 | 163 | 3 |
| qt3-misc-band | 209 | 0 | 137 | — |
| qt4-gate | 48,178 | 0 | 1,660 | 319 |
| qt4-31-band | 70 | 0 | 507 | 4 |
| qt-skips-itemised | 9 | 0 | 0 | — |
| declined-features | 4 | 0 | 0 | — |
| qt3-applicability-pins | 75 | 0 | — | — |
| static-argument-differential | 277 | 0 | 0 | — |
| qt3-gap-anchors | 12 | 0 | 0 | — |
| cause-classes | 9,727 | 0 | — | — |
| partial-validation-differential | 2 | 0 | — | — |
| partial-rejudge-differential | 2 | 0 | — | — |
| advisory-cap | 1 | 0 | — | — |
| gate-shards | 233 | 0 | — | — |
| system-reloads | 1 | 0 | — | — |
| suite-roster | 200 | 0 | — | — |
| **179 suites** | **454,019** | **0** | **8,032** | **588** |
