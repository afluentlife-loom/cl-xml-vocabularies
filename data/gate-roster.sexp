;;;; data/gate-roster.sexp — every suite a full gate run is expected to report
;;;; (tools/gate-roster.lisp; narrative gate-roster-2026-10). A NAME is always
;;;; expected; (NAME :when KEY) only when run-all was given KEY. (… :band B) marks
;;;; the suite that holds the QT band B, which test/complement-pass.lisp requires
;;;; of its inputs (internal record of 2026-11-13, decision of 2026-11-12). A suite missing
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
 "advisory-cap"   ; internal record of 2026-11-09, 2026-11-09: the consing and skip advisories against +ADVISORY-CAP+
 "attribute-implementation-audit"
 "audience-lint"   ; internal record of 2026-12-08, 2026-12-08 (decision of 2026-12-06): the published pages' internal identifiers held to data/audience-ledger.tsv
 "boundary-control"
 "c14n-parity"
 "calendar-conformance"
 "capability-conformance"
 "ccl-smoke"   ; internal record of 2026-12-12, 2026-12-12 (decisions 2365, 2433): DOM + XPath in a cold CCL answer as this run's SBCL does; always reported — the load and cells skip by name on a host with no CCL, its census cells run everywhere
 "ccl-qt3"   ; internal record of 2026-12-12, 2026-12-12 (decision of 2026-12-12): the QT3 subset in a cold CCL, each case's outcome and code as this run's SBCL's; always reported — skipped by name on a host with no CCL
 "ccl-qt3-full"   ; internal record of 2026-12-12, 2026-12-12 (decision of 2026-12-12): the rest of the implemented QT3 list in a cold CCL, each case's outcome and code as this run's SBCL's; always reported — skipped by name on a host with no CCL
 "ccl-xslt30"   ; internal record of 2026-12-13, 2026-12-13 (decision of 2026-12-12): the gate's green XSLT 3.0 list in a cold CCL, each case's outcome and code as this run's SBCL's; always reported — skipped by name on a host with no CCL
 "ccl-xslt30-full"   ; internal record of 2026-12-13, 2026-12-13 (decision of 2026-12-12): the rest of the XSLT 3.0 catalog in a cold CCL against a cold SBCL child, case by case, three timing cases booked; always reported — run only when $CCL_XSLT30_FULL is set (about 32 minutes of CCL), else skipped by name, as on a host with no CCL
 "cast-error-code-census"
 "changeset"
 "citation-commit"
 "citation-document"
 "citation-graph"
 "citation-hook"
 "citation-targets"
 "clos-navigator"   ; internal record of 2026-11-11, 2026-11-11: the contrib clos-navigator's pins, out of xqueryx-tests, in a child
 "code-document"
 "code-dom-builder"
 "code-dom-lazy"
 "code-dom-lossless"
 "code-dom-owners"
 "code-dom-schema"
 "code-dom-transform"
 "code-graph-roots"   ; internal record of 2026-12-04 S1, 2026-12-04: a label RUN-ALL reported, in a shard block, on no roster entry until then
 "coercion-kernel"
 "coercion-tests"
 "cold-compile-guard"
 "commit-reasons"   ; internal record of 2026-10-24 S5, 2026-10-25: every commit names its reason; unattributed held to a ceiling
 "composition-matrix"
 ("conformance-catalogue" :when :include-qt3)   ; internal record of 2026-12-06 (decisions 1383-1385): the public conformance catalogue, booked
 ("conformance-catalogue-export" :when :include-qt3)   ; internal record of 2026-12-06 (decisions of 2026-12-05, 2026-12-06): the catalogue's QT half as the ports read it, pinned
 "crap-cc-ratchet"
 "crap-cc-fixpoint"   ; internal record of 2026-11-10 S2, 2026-11-10: the CC ledger's emitter reproduces the committed ledger outside its provenance
 "crap-rule-table"
 "decisions-register"   ; internal record of 2026-12-06, 2026-12-06: the decisions register — grammar, every trailer's decision a row, quotes, both pages
 "dependency-guard"
 "dependency-pins"   ; internal record of 2026-11-22, decision of 2026-11-21, 2026-11-22: the loaded cl-xml-xmlns and heddle at the commits data/dependency-pins.sexp names
 "dependents-smoke"   ; internal record of 2026-11-19, 2026-11-19: the projects that depend on the engine, one cold child each, reds booked
 "discipline-guards"
 "docx-splice"   ; 2026-11-14: DOCX:SPLICE-TEXT-RANGE, the first suite over src/docx (empty runs a splice leaves are removed)
 "docstring-maps"
 "docstring-records"
 "document-order-index"
 "dynamic-evaluation-guard"
 "dynamism-census"
 "edit-notes"   ; internal record of 2026-10-24 S6a, 2026-10-25: edit records as git notes on their commits
 "engine-gap-regressions"
 "engine-host-isolation"   ; internal record of 2026-11-19, 2026-11-19: every globally written eval-time special written by one host request and read by an overlapping one, against the census's engine-scope judgment, and the pins
 "engine-host-requests"   ; internal record of 2026-11-19, 2026-11-19: the engine host's 200-request run read from data/engine-host-requests.sexp, and a source file added to a twin tree moves none of it
 "escape-doors"
 "expected-file-ratchet"   ; internal record of 2026-11-05 S3, 2026-11-05: an unreadable expected file counts against the gate; ceiling 0
 "evaluate-guard"
 "external-programs"   ; internal record of 2026-12-15, 2026-12-15: every program the project's Lisp starts is declared in data/harness-platform.sexp with its class and why; a new one outside the list is red
 "falsify"  ; internal record of 2026-11-17, 2026-11-17: the falsification helper proves it holds a removal past a later load
 "fn-conversion-census"
 "fn-signature-conformance"
 "fn40"
 "foreign-doors"   ; internal record of 2026-11-19, 2026-11-19: a foreign tree admitted where it enters, door x backend, the resolver's doors booked two-sided, in a child
 "form-address"
 "fuzz-ledger"
 "gate-roster-cells"
 "gate-results"   ; internal record of 2026-11-09 (review G3): ran in every gate, listed nowhere until 2026-11-09
 "gate-shards"
 "generated-pages"   ; internal record of 2026-12-08, 2026-12-08 (decision of 2026-12-08): each registered generated page is its writer's render (data/generated-pages.sexp)
 "grammar-conflict-guard"
 "graph-test"
 "home-url"
 "host-hash-tables"   ; internal record of 2026-12-11, 2026-12-11 (decision of 2026-12-11): host:make-hash-table*'s semantics, the cells run on SBCL here and on CCL by internal record of 2026-12-11's instruments
 "html5-navigator"
 "import-schema-guard"
 "investigation-records"   ; internal record of 2026-10-24 S4, 2026-10-24: records' pre-registration proved from git
 "ir-manifest-conformance"
 "ir-shapes"
 "iri"
 "land-fix"   ; internal record of 2026-12-08, 2026-12-08 (decision of 2026-12-08): a CC-ledger row booked from a stale before-value is refused at landing
 "layered-view"   ; internal record of 2026-11-10, 2026-11-10: the generated bootstrap (W) against a regeneration, and its lint
 "authority-classes"   ; internal record of 2026-11-18 (decision of 2026-11-18): the gated classes, their rule and the controller agree
 "literate-parity"
 "literate-schema"
 "literate-server"   ; internal record of 2026-11-30 (decision of 2026-11-30): the literate code server's cells
 "live-includes"   ; internal record of 2026-12-04 (decision of 2026-12-03): which includes an edit touches, and the event stream that names them
 "lossless-edit"
 "m1-derivation-clones"
 "m2-channel-coverage"
 "m3-provenance"
 "map-order"
 "matches-matrix"
 "membrane-coverage"
 "mutation-differential"
 "name-grammar"   ; internal record of 2026-11-21, 2026-11-21: data/name-grammar.sexp checked on load; new names not regular REPORTED against a frozen base, never failed
 "name-lookups-resolve"   ; internal record of 2026-12-04, 2026-12-04: every run-time name lookup of src/ resolved after the gate's full load
 "navigator-conformance"
 "navigator-name-symbols"   ; internal record of 2026-11-18, 2026-11-18: every backend's names against NAMESPACE-HOME-P, 144 booked two-sided (132 since internal record of 2026-11-19 struck the refused s-xml row), in a child
 "ncname-production"
 "ntriples-conformance"
 "numeric-binary-lexical-census"
 "numeric-cast-representative"
 "numeric-fast-path-guard"
 "ontology-freshness"
 "optional-extensions-off"   ; internal record of 2026-12-07 (decision of 2026-12-07): no optional extension (EVAL::+OPTIONAL-EXTENSIONS+) on after the last suite
 "owned-unicode"   ; internal record of 2026-12-08, 2026-12-08 (decisions of 2026-12-08, 2026-12-08, 2026-12-08): the owned Unicode 18.0.0 case and normalisation tables, their generator and the load-time choice
 "perf-ratchet"
 "perf-ratchet-guard"
 ("partial-rejudge-differential" :when :include-qt3)   ; internal record of 2026-11-09 (review G6): REJUDGE against PARTIAL-VALIDATE afresh
 ("partial-validation-differential" :when :include-qt3)   ; internal record of 2026-11-09 (review G6): PARTIAL-VALIDATE against the tree validators
 "pg-collation-oracle"
 "piece-differential"
 "piece-output-spec"
 "port-citations"   ; internal record of 2026-12-03, 2026-12-03: a port's citations by the engine's judge, over a planted port
 "promise-check"   ; 2026-12-13 (decision of 2026-12-13): at landing, each promise on a mapped door read again against the code and the boundary, an at-risk one REPORTED naming its cause, never failed
 ("qt3-applicability-pins" :when :include-qt3)
 ("qt3-assert-ledger" :when :include-qt3)
 ("qt3-assert-type-ledger" :when :include-qt3)
 ("qt3-code-mismatch-ledger" :when :include-qt3)
 ("qt3-consing-ceilings" :when :include-qt3)
 ("qt3-expected-error-ledger" :when :include-qt3)
 "qt3-gap-anchors"
 "cause-classes"   ; afl-tog T2, 2026-10-22: every booked, skipped or excluded entry classed
 "case-register"   ; internal record of 2026-11-29 (decision of 2026-11-29): every corpus case not a plain pass against test/case-register.sexp
 ("qt3-implemented" :when :include-qt3 :band "qt3's XPath band")   ; internal record of 2026-11-13 (decision of 2026-11-12): a band the complement pass requires
 ("qt3-ir-shape-conformance" :when :include-qt3)
 ("qt3-skip-ceilings" :when :include-qt3)   ; internal record of 2026-11-09 (review G3): its parent, the QT3 pass, is :include-qt3
 ("qt3-misc-band" :when :include-qt3)
 ("qt3-xquery-band-booked" :when :include-qt3 :band "qt3's XQuery band")   ; internal record of 2026-11-13 (decision of 2026-11-12)
 ("qt4-gate" :when :include-qt3 :band "qt4")   ; internal record of 2026-11-13 (decision of 2026-11-12)
 ("qt4-31-band" :when :include-qt3)   ; internal record of 2026-11-28 (decision of 2026-11-27): QT4's 3.1-only cases at 3.1, booked
 ("qt-skips-itemised" :when :include-qt3)   ; internal record of 2026-11-27 (decision of 2026-11-27): every QT skip counted is a <case> in the stream
 ("declined-features" :when :include-qt3)   ; internal record of 2026-11-27 (c): docs/declined-features.md against the gate's skip rows
 "qt4-extension-pins"   ; internal record of 2026-11-13 (decision of 2026-11-12): the QT4 extensions' pins, out of xqueryx-tests, in a child
 "system-reloads"   ; internal record of 2026-11-13 (decision of 2026-11-12): no system loaded before a suite is loaded again in the gate image
 ("xslt40-gate" :when :include-qt3)   ; :include-40 until 2026-10-16 (afl-fd FD1)
 ("xslt40-30-band" :when :include-qt3)   ; internal record of 2026-11-28 (decision of 2026-11-27): XSLT 4.0's 3.0-only cases at 3.0, booked
 ("xslt40-regex20-band" :when :include-qt3)   ; internal record of 2026-11-28 (decision of 2026-11-27): regex-syntax-xslt20 at the 2.0 regex dialect, booked
 ("streaming-census" :when :include-qt3)   ; intel-fs F0, 2026-10-21: degrade ceilings by reason
 "rdf12-parser-ceilings"   ; internal record of 2026-12-08, 2026-12-08: the RDF 1.2 parser leaves and rdf11 TriG, per-leaf ceilings
 "rdfxml-conformance"
 "reader-migration-test"
 "reader-test"
 "records-dev-mode"
 "records-equivalence"
 "records-guard"
 "reference"
 "register-render"   ; internal record of 2026-12-08, 2026-12-08 (decision of 2026-12-08): the register's public render — private rows, pages, roles, made: markers, doors — its cells out of decisions-register
 "relaxng-compacttest"
 "relaxng-spectest"
 "release-scorecard"
 "reltable"
 "reltable-complete"
 "result-delivery"
 "result-text-runs"
 "rev-uri"
 "saxon-differential"
 "sbcl-architecture"   ; internal record of 2026-12-06, 2026-12-06: the SBCL architecture guide's pages against its anchor table
 "scaffold-differential"
 "scanner-source-differential"
 "schema-compiled-differential"   ; internal record of 2026-12-01 (decision of 2026-11-30): the default scaffold validation (the schema-compiled pass) against the frames, every corpus pair
 "scxml"   ; internal record of 2026-11-26 (decisions of 2026-11-25, 2026-11-25): SCXML 1.0's one entry — the IRP suite, the census charts, the golden traces, the separation guard
 "schematron-2025"
 "schematron-conformance"
 "schematron-edition-deltas"
 "script-pins"
 "section-anchors"
 "select-tests-self-check"
 "semantic-forms"   ; internal record of 2026-12-08 (decision of 2026-12-08): every tracked document's semantic form byte-identical to its row in data/semantic-forms.sexp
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
 "spec-geometry"   ; internal record of 2026-12-07, 2026-12-07: the spec geometry — B1 read part's figures and arms, B2 hand rows against the copies
 "spec-licence"
 "spec-links"   ; internal record of 2026-12-02, 2026-12-02: the public link and the durable key agree
 "spec-queries"
 "spec-rule-conformance"
 "spec-test-edges"   ; internal record of 2026-12-05, 2026-12-06: the spec section -> test case edge, three sources apart
 "specials-census"
 "static-argument-controls"   ; internal record of 2026-11-05 S5: the static argument check's 54 controls, raise controls, blindings
 "static-argument-differential"   ; internal record of 2026-11-05 S5: the classifier-only corpus pass against test/static-argument-certain-errors.tsv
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
 "validation-differentials"   ; internal record of 2026-10-29 S4, 2026-10-29: the D, X and K corpus differentials
 "validation-guard"
 "value-shape-streamability"
 "wide-compile"   ; internal record of 2026-12-08, 2026-12-08 (decision of 2026-12-08): the wide build (RECORD-INDEX 64 bits) compiles cold with no full WARNING
 "xinclude-conformance"
 "xforms"
 "xlink-conformance"
 "xmlconf-ceilings"   ; internal record of 2026-11-09 (review H10): the W3C XML Conformance Test Suite, failures booked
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
 "xslt30-10-band"   ; internal record of 2026-11-29 (decision of 2026-11-29): XSLT 3.0's XSLT 1.0 cases at 3.0, booked
 "xslt30-ceilings"
 "xslt30-conformance"
 "xslt30-consing-ceilings"
 "xslt30-ir-shape-conformance"
 "xslt30-skip-ceilings"   ; internal record of 2026-11-09 (review G3): unconditional, as xslt30-ceilings is
 "year-zero-timeline"   ; internal record of 2026-12-15, 2026-12-15: years before 1 as XSD 1.1 numbers them, at every timeline door
 "implicit-timezone-doors"   ; internal record of 2026-12-15, 2026-12-15: one instant under every implicit timezone at every timeline door, and every host reading the one setting
 "event-store"   ; internal record of 2026-12-17, 2026-12-17: the append-only XML event store: torn tail, concurrency, retries, checkpoints, follow, URI views, the streamed lifecycle fold
 "worker-machine"   ; internal record of 2026-12-17, 2026-12-17: a worker's lifecycle statechart over the event store, and the full-gate guard on report (land-time)
 "landing-baseline"   ; internal record of 2026-12-17, 2026-12-17: landings rebuilt from git and the ledger, checked by the landing chart (land-time)
 "hostile-input-corpus"   ; internal record of 2026-12-16, 2026-12-16: one hostile input per cell at every door, each in its own child image under its profile; open findings booked
 "net-quic"   ; internal record of 2026-12-17, 2026-12-17: QUIC, TLS 1.3, X.509 and PKI from selvedge, against the RFCs' own text and Wycheproof; absent programs counted skips
 "net-http"   ; internal record of 2026-12-17: HTTP's semantics (RFC 9110), priorities and Structured Fields
 "net-http2"   ; internal record of 2026-12-17: HTTP/2 and HPACK, TLS 1.3 over TCP; curl and OpenSSL where found
 "net-http3"   ; internal record of 2026-12-17: HTTP/3 and QPACK over QUIC; and the cl-selvedge-* and selvedge-* names as transition systems
 "net-h2spec"   ; internal record of 2026-12-19, 2026-12-19: h2spec and h3spec, outside judges of the HTTP/2 and HTTP/3 servers; absent judges counted skips, failures booked to internal record of 2026-12-19's findings
 "case-register-xslt30"   ; internal record of 2026-11-29: the XSLT 3.0 suites' rows of the register
 ("graph-differential" :when :include-graph-differential)
 ("rust-emit-drift" :when :include-rust)
 ("svg-path-grammar-drift" :when :include-rust)   ; internal record of 2026-11-14 (decision of 2026-11-14): the generated SVG path parser in the port
 "swift-dom-anchor"
 ("swift-dom-oracle" :when :include-swift)
 ("swift-emit-drift" :when :include-swift))
