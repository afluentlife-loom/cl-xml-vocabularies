;;;; data/gate-roster.sexp — every suite a full gate run is expected to report
;;;; (tools/gate-roster.lisp; narrative gate-roster-2026-10). A NAME is always
;;;; expected; (NAME :when KEY) only when run-all was given KEY. (… :band B) marks
;;;; the suite that holds the QT band B, which test/complement-pass.lisp requires
;;;; of its inputs (internal record plan-0214, decision 323). A suite missing
;;;; from a run FAILS the gate; a suite not listed here is an advisory — add it.
;;;;
;;;; Seeded 2026-10-04 from the PER-SUITE SUMMARY of the full QT3 gate of
;;;; b8c01ea4 (main 46da22a4 + the roster): 135 suites, the six of run-all's
;;;; include-qt3 block marked :include-qt3, and the three opt-ins marked with
;;;; their keys. ONLY the summary section names suites: a first seed read every
;;;; `name  pass N, fail M` line above TOTAL and took mutation-differential's
;;;; 15-row law table (oracle-consistency, nested-insertion, …) for suites —
;;;; the roster's first gate reported all 15 MISSING, correctly.
(
 "accumulator-guard"
 "accumulator-parity"   ; afl-sw SW2, 2026-10-19: the stream vs tree driver differential
 "advisory-cap"   ; internal record plan-0144, 2026-11-09: the consing and skip advisories against +ADVISORY-CAP+
 "attribute-implementation-audit"
 "boundary-control"
 "c14n-parity"
 "calendar-conformance"
 "capability-conformance"
 "cast-error-code-census"
 "changeset"
 "citation-commit"
 "citation-document"
 "citation-graph"
 "citation-hook"
 "citation-targets"
 "clos-navigator"   ; internal record plan-0194, 2026-11-11: the contrib clos-navigator's pins, out of xqueryx-tests, in a child
 "code-document"
 "code-dom-builder"
 "code-dom-lazy"
 "code-dom-lossless"
 "code-dom-owners"
 "code-dom-schema"
 "code-dom-transform"
 "code-graph-roots"   ; internal record plan-0747 S1, 2026-12-04: a label RUN-ALL reported, in a shard block, on no roster entry until then
 "coercion-kernel"
 "coercion-tests"
 "cold-compile-guard"
 "commit-reasons"   ; internal record plan-0001 S5, 2026-10-25: every commit names its reason; unattributed held to a ceiling
 "composition-matrix"
 "crap-cc-ratchet"
 "crap-cc-fixpoint"   ; internal record plan-0174 S2, 2026-11-10: the CC ledger's emitter reproduces the committed ledger outside its provenance
 "crap-rule-table"
 "dependency-guard"
 "dependency-pins"   ; internal record plan-0451, decision 724, 2026-11-22: the loaded cl-xml-xmlns and heddle at the commits data/dependency-pins.sexp names
 "dependents-smoke"   ; internal record plan-0372, 2026-11-19: the projects that depend on the engine, one cold child each, reds booked
 "discipline-guards"
 "docx-splice"   ; 2026-11-14: DOCX:SPLICE-TEXT-RANGE, the first suite over src/docx (empty runs a splice leaves are removed)
 "docstring-maps"
 "docstring-records"
 "document-order-index"
 "dynamic-evaluation-guard"
 "dynamism-census"
 "edit-notes"   ; internal record plan-0001 S6a, 2026-10-25: edit records as git notes on their commits
 "engine-gap-regressions"
 "engine-host-isolation"   ; internal record plan-0384, 2026-11-19: every globally written eval-time special written by one host request and read by an overlapping one, against the census's engine-scope judgment, and the pins
 "engine-host-requests"   ; internal record plan-0391, 2026-11-19: the engine host's 200-request run read from data/engine-host-requests.sexp, and a source file added to a twin tree moves none of it
 "escape-doors"
 "expected-file-ratchet"   ; internal record plan-0084 S3, 2026-11-05: an unreadable expected file counts against the gate; ceiling 0
 "evaluate-guard"
 "falsify"   ; internal record plan-0350, 2026-11-17: the falsification helper proves it holds a removal past a later load
 "fn-conversion-census"
 "fn-signature-conformance"
 "fn40"
 "foreign-doors"   ; internal record plan-0382, 2026-11-19: a foreign tree admitted where it enters, door x backend, the resolver's doors booked two-sided, in a child
 "form-address"
 "fuzz-ledger"
 "gate-roster-cells"
 "gate-results"   ; internal record plan-0144 (review G3): ran in every gate, listed nowhere until 2026-11-09
 "gate-shards"
 "grammar-conflict-guard"
 "graph-test"
 "home-url"
 "html5-navigator"
 "import-schema-guard"
 "investigation-records"   ; internal record plan-0001 S4, 2026-10-24: records' pre-registration proved from git
 "ir-manifest-conformance"
 "ir-shapes"
 "iri"
 "layered-view"   ; internal record plan-0170, 2026-11-10: the generated bootstrap (W) against a regeneration, and its lint
 "authority-classes"   ; internal record plan-0376 (decision 627): the gated classes, their rule and the controller agree
 "literate-parity"
 "literate-schema"
 "literate-server"   ; internal record plan-0674 (decision 1151): the literate code server's cells
 "live-includes"   ; internal record plan-0734 (decision 1259): which includes an edit touches, and the event stream that names them
 "lossless-edit"
 "m1-derivation-clones"
 "m2-channel-coverage"
 "m3-provenance"
 "map-order"
 "matches-matrix"
 "membrane-coverage"
 "mutation-differential"
 "name-grammar"   ; internal record plan-0412, 2026-11-21: data/name-grammar.sexp checked on load; new names not regular REPORTED against a frozen base, never failed
 "name-lookups-resolve"   ; internal record plan-0747, 2026-12-04: every run-time name lookup of src/ resolved after the gate's full load
 "navigator-conformance"
 "navigator-name-symbols"   ; internal record plan-0370, 2026-11-18: every backend's names against NAMESPACE-HOME-P, 144 booked two-sided (132 since internal record plan-0382 struck the refused s-xml row), in a child
 "ncname-production"
 "ntriples-conformance"
 "numeric-binary-lexical-census"
 "numeric-cast-representative"
 "numeric-fast-path-guard"
 "ontology-freshness"
 "perf-ratchet"
 "perf-ratchet-guard"
 ("partial-rejudge-differential" :when :include-qt3)   ; internal record plan-0146 (review G6): REJUDGE against PARTIAL-VALIDATE afresh
 ("partial-validation-differential" :when :include-qt3)   ; internal record plan-0146 (review G6): PARTIAL-VALIDATE against the tree validators
 "pg-collation-oracle"
 "piece-differential"
 "piece-output-spec"
 "port-citations"   ; internal record plan-0716, 2026-12-03: a port's citations by the engine's judge, over a planted port
 ("qt3-applicability-pins" :when :include-qt3)
 ("qt3-assert-ledger" :when :include-qt3)
 ("qt3-assert-type-ledger" :when :include-qt3)
 ("qt3-code-mismatch-ledger" :when :include-qt3)
 ("qt3-consing-ceilings" :when :include-qt3)
 ("qt3-expected-error-ledger" :when :include-qt3)
 "qt3-gap-anchors"
 "cause-classes"   ; afl-tog T2, 2026-10-22: every booked, skipped or excluded entry classed
 "case-register"   ; internal record plan-0638 (decision 1077): every corpus case not a plain pass against test/case-register.sexp
 ("qt3-implemented" :when :include-qt3 :band "qt3's XPath band")   ; internal record plan-0214 (decision 323): a band the complement pass requires
 ("qt3-ir-shape-conformance" :when :include-qt3)
 ("qt3-skip-ceilings" :when :include-qt3)   ; internal record plan-0144 (review G3): its parent, the QT3 pass, is :include-qt3
 ("qt3-misc-band" :when :include-qt3)
 ("qt3-xquery-band-booked" :when :include-qt3 :band "qt3's XQuery band")   ; internal record plan-0214 (decision 323)
 ("qt4-gate" :when :include-qt3 :band "qt4")   ; internal record plan-0214 (decision 323)
 ("qt4-31-band" :when :include-qt3)   ; internal record plan-0595 (decision 1003): QT4's 3.1-only cases at 3.1, booked
 ("qt-skips-itemised" :when :include-qt3)   ; internal record plan-0591 (decision 999): every QT skip counted is a <case> in the stream
 ("declined-features" :when :include-qt3)   ; internal record plan-0591 (c): docs/declined-features.md against the gate's skip rows
 "qt4-extension-pins"   ; internal record plan-0214 (decision 321): the QT4 extensions' pins, out of xqueryx-tests, in a child
 "system-reloads"   ; internal record plan-0214 (decision 320): no system loaded before a suite is loaded again in the gate image
 ("xslt40-gate" :when :include-qt3)   ; :include-40 until 2026-10-16 (afl-fd FD1)
 ("xslt40-30-band" :when :include-qt3)   ; internal record plan-0595 (decision 1004): XSLT 4.0's 3.0-only cases at 3.0, booked
 ("xslt40-regex20-band" :when :include-qt3)   ; internal record plan-0595 (decision 1004): regex-syntax-xslt20 at the 2.0 regex dialect, booked
 ("streaming-census" :when :include-qt3)   ; intel-fs F0, 2026-10-21: degrade ceilings by reason
 "rdfxml-conformance"
 "reader-migration-test"
 "reader-test"
 "records-dev-mode"
 "records-equivalence"
 "records-guard"
 "reference"
 "relaxng-compacttest"
 "relaxng-spectest"
 "release-scorecard"
 "reltable"
 "reltable-complete"
 "result-delivery"
 "result-text-runs"
 "rev-uri"
 "saxon-differential"
 "scaffold-differential"
 "scanner-source-differential"
 "schema-compiled-differential"   ; internal record plan-0682 (decision 1166): the default scaffold validation (the schema-compiled pass) against the frames, every corpus pair
 "scxml"   ; internal record plan-0560 (decisions 923, 924): SCXML 1.0's one entry — the IRP suite, the census charts, the golden traces, the separation guard
 "schematron-2025"
 "schematron-conformance"
 "schematron-edition-deltas"
 "script-pins"
 "section-anchors"
 "select-tests-self-check"
 "sequence-result-guard"
 "slugs"
 "sort-prose-citations"
 "source-blit-guard"
 "source-parse"
 "sparql-dawg-curated"
 "sparql-manifest-ceilings"
 "spec-code-conformance"
 "spec-continuity"
 "spec-corpus"
 "spec-licence"
 "spec-links"   ; internal record plan-0708, 2026-12-02: the public link and the durable key agree
 "spec-queries"
 "spec-rule-conformance"
 "specials-census"
 "static-argument-controls"   ; internal record plan-0087 S5: the static argument check's 54 controls, raise controls, blindings
 "static-argument-differential"   ; internal record plan-0087 S5: the classifier-only corpus pass against test/static-argument-certain-errors.tsv
 "static-expression-guard"
 "static-typing-guard"
 "stream-fold-namespace-dispatch"
 "stream-type-conformance"
 "streamability-conformance"
 "streamed-execution"
 "streaming-done"   ; afl-mp M3, 2026-10-24: full streaming's four done conditions, a report
 "streaming-memory"   ; intel-bi G1, 2026-10-21: bounded memory, input octets counted, 50 and 100 MB
 "temporal-lexical-census"
 "turtle-conformance"
 "type-annotation-guard"
 "typed-id"
 "typed-matching-guard"
 "typing-kernel"
 "unicode-class-boundaries"
 "validated-stream-differential"   ; intel-fs FV, 2026-10-21: streamed validation against the tree route
 "validation-differentials"   ; internal record plan-0044 S4, 2026-10-29: the D, X and K corpus differentials
 "validation-guard"
 "value-shape-streamability"
 "xinclude-conformance"
 "xforms"
 "xlink-conformance"
 "xmlconf-ceilings"   ; internal record plan-0145 (review H10): the W3C XML Conformance Test Suite, failures booked
 "xpointer-conformance"
 "xquery-context-accessors"
 "xquery-context-matrix"
 "xquery-context-table"
 "xquery-scope-oracle"
 "xquery-tests"
 "xqueryx-tests"
 "xsd-migration-test"
 "xsd-test"
 "xslt-ir-manifest-conformance"
 "xslt-vocab-conformance"
 "xslt30-10-band"   ; internal record plan-0632 (decision 1065): XSLT 3.0's XSLT 1.0 cases at 3.0, booked
 "xslt30-ceilings"
 "xslt30-conformance"
 "xslt30-consing-ceilings"
 "xslt30-ir-shape-conformance"
 "xslt30-skip-ceilings"   ; internal record plan-0144 (review G3): unconditional, as xslt30-ceilings is
 "case-register-xslt30"   ; internal record plan-0638: the XSLT 3.0 suites' rows of the register
 ("graph-differential" :when :include-graph-differential)
 ("rust-emit-drift" :when :include-rust)
 ("svg-path-grammar-drift" :when :include-rust)   ; internal record plan-0244 (decision 429): the generated SVG path parser in the port
 "swift-dom-anchor"
 ("swift-dom-oracle" :when :include-swift)
 ("swift-emit-drift" :when :include-swift))
