;;;; data/gate-shards.sexp — the gate split into SHARDS (narrative sharded-gate-2026-10).
;;;; :BLOCKS partition every suite label run-all can report (suite-roster aside:
;;;; it runs once, on the union, in tools/gate-shards.lisp). A block keeps suites
;;;; that share state together — the QT3 ledgers with the QT3 pass, the XSLT 3.0
;;;; consing/ir-shape suites with their runners — so no dependency crosses a shard.
;;;; :PLANS name shards of blocks; every block in exactly one shard of each plan
;;;; — but a :LAND-TIME block, which only plan "land" runs, and it runs only
;;;; those (internal record of 2026-11-18, decision of 2026-11-18).
;;;; tools/gate-shards.lisp CHECK-PARTITION is the guard (suite gate-shards).
;;;; Plan mac-afl, balanced 2026-10-08 on measured block seconds (the Apple M4 Max machine
;;;; gate ef98a106, Mac gate f7f0ef74) under :TOGETHER: ~546 s each. code-dom stays on the Mac
;;;; (code-dom-lossless needs clgrep, which the Apple M4 Max machine's closure lacks).
;;;; 2026-10-16 (afl-fd FD1): block xslt40 now runs under :include-qt3 (it was
;;;; the :include-40 opt-in), adding ~166 s to the afl shard. Kept there, apart
;;;; from xslt30 on the Mac: it needs no state that block leaves, and the afl
;;;; image is the one whose 3,072 MB peak was measured. Not rebalanced — the
;;;; next balance wants the measured block seconds of a sharded run with it.
(:blocks
 (("core-test"
  "reader-test"
  "reader-migration-test"
  "xsd-test"
  "xsd-migration-test"
  "coercion-tests"
  "streamed-execution"
  "engine-gap-regressions"
  "expected-file-ratchet")
 ("differentials"
  "scaffold-differential"
  "saxon-differential"
  "c14n-parity"
  "piece-differential"
  "piece-output-spec"
  "mutation-differential")
 ("records"
  "records-equivalence"
  "records-guard"
  "records-dev-mode")
 ("guards"
  "grammar-conflict-guard"
  "fuzz-ledger"
  "type-annotation-guard"
  "import-schema-guard"
  "validation-guard"
  "typed-matching-guard"
  "accumulator-guard"
  "evaluate-guard"
  "static-expression-guard"
  "dynamic-evaluation-guard"
  "perf-ratchet-guard"
  "sequence-result-guard"
  "document-order-index"
  "result-text-runs"
  "result-delivery"
  ;; internal record of 2026-12-15: every program the Lisp starts declared (code-query census)
  "external-programs")
 ("xquery-drift"
  "xquery-tests"
  "xqueryx-tests"
  ;; internal record of 2026-11-11: the clos-navigator's pins, beside the suite they moved out
  ;; of (a child SBCL: it adds no state to this block's image)
  "clos-navigator"
  ;; internal record of 2026-11-13 (decision of 2026-11-12): the QT4 extensions' pins, likewise
  "qt4-extension-pins"
  ;; xforms/'s one entry (2026-10-16): beside the suite its XF2 / XF3 cells
  ;; moved out of
  "xforms"
  ;; scxml/'s one entry (internal record of 2026-11-26): a system of its own as xforms/ is,
  ;; beside it
  "scxml"
  "xslt-vocab-conformance"
  "fn-signature-conformance"
  "static-typing-guard"
  ;; internal record of 2026-11-05 S5: the static check of built-in arguments — its 54 controls
  ;; (its corpus differential is the qt3 block's since internal record of 2026-11-06 S2)
  "static-argument-controls")
 ("kernels"
  "typing-kernel"
  "coercion-kernel"
  "fn40"
  "map-order")
 ("manifests"
  "ir-manifest-conformance"
  "xslt-ir-manifest-conformance"
  "escape-doors"
  "ir-shapes"
  "specials-census"
  "engine-host-isolation"
  "engine-host-requests"
  "dynamism-census"
  "name-lookups-resolve"
  "sparql-manifest-ceilings")
 ("rdf-sparql"
  "sparql-dawg-curated"
  "rdfxml-conformance"
  "rdf12-parser-ceilings"   ; internal record of 2026-12-08
  "turtle-conformance"
  "ntriples-conformance")
 ("small-conformance"
  "ncname-production"
  "xpointer-conformance"
  "xinclude-conformance"
  "xmlconf-ceilings"   ; internal record of 2026-11-09
  "docx-splice"   ; 2026-11-14: src/docx splice cells, no shared state
  "dependency-guard"
  "dependency-pins"   ; internal record of 2026-11-22: reads the dependencies' checkouts, no shared state
  "cold-compile-guard"
  "wide-compile"   ; internal record of 2026-12-08 (decision of 2026-12-08): the wide build compiles; a child SBCL, no shared state
  "owned-unicode"   ; internal record of 2026-12-08 (decisions of 2026-12-08, 2026-12-08, 2026-12-08): the owned Unicode tables; reads the UCD cache, no shared state
  "host-hash-tables"   ; internal record of 2026-12-11 (decision of 2026-12-11): host:make-hash-table*'s semantics; its own tables and threads, no shared state
  "ccl-smoke"   ; internal record of 2026-12-12 (decisions 2365, 2433): DOM + XPath in a cold CCL child against this image's answers; a child CCL and its own FASL cache, no shared state
  "ccl-qt3"   ; internal record of 2026-12-12 (decision of 2026-12-12): the QT3 subset in a cold CCL child against this image's run of it; the driver's image-wide records bound for its run, so no shared state
  "ccl-qt3-full"   ; internal record of 2026-12-12 (decision of 2026-12-12): the rest of the implemented QT3 list in a cold CCL child against this image's run of it; as ccl-qt3, no shared state
  "ccl-xslt30"   ; internal record of 2026-12-13 (decision of 2026-12-12): the gate's green XSLT 3.0 list in a cold CCL child against this image's run of it; the driver's image-wide records bound for its run, so no shared state
  "ccl-xslt30-full"   ; internal record of 2026-12-13 (decision of 2026-12-12): the rest of the XSLT 3.0 catalog in a cold CCL child against a cold SBCL child; two children, no state in this image; only when $CCL_XSLT30_FULL is set
  "navigator-conformance"
  ;; internal record of 2026-11-18: the name invariant over every backend, beside the backends'
  ;; agreement (a child SBCL: it adds no state to this block's image)
  "navigator-name-symbols"
  ;; internal record of 2026-11-19: foreign trees at the door, beside them (a child SBCL too)
  "foreign-doors"
  "numeric-fast-path-guard"
  "source-blit-guard"
  "spec-code-conformance"
  ;; internal record of 2026-12-17: the network stack from selvedge, against its RFCs and
  ;; Wycheproof; its live cells on loopback ports of their own, no state
  ;; shared with the block
  "net-quic"
  "net-http"
  "net-http2"
  "net-http3"
  ;; internal record of 2026-12-19: h2spec and h3spec against the servers, on ports of their own
  "net-h2spec")
 ("spec-rule"
  "spec-rule-conformance")
 ("spec-docs"
  "spec-corpus"
  "html5-navigator"
  "section-anchors"
  "spec-queries"
  "spec-continuity"
  ;; internal record of 2026-12-08 (decision of 2026-12-08): the byte-identical regression over every
  ;; tracked document's semantic form, beside the readers of that form
  "semantic-forms"
  "code-document")
 ("code-dom"
  "code-dom-builder"
  "code-dom-schema"
  "gate-results"
  "code-dom-lossless"
  "code-dom-transform"
  "code-dom-lazy"
  "code-dom-owners"
  "form-address"
  "lossless-edit")
 ("schemas"
  "xlink-conformance"
  "relaxng-spectest"
  "relaxng-compacttest"
  "schematron-conformance"
  "schematron-2025"
  "schematron-edition-deltas"
  "literate-parity")
 ("citation"
  "rev-uri"
  "reltable"
  "reltable-complete"
  "capability-conformance"
  "changeset"
  "typed-id"
  "iri"
  "reference"
  "source-parse"
  "literate-schema"
  "ontology-freshness"
  "literate-server"   ; internal record of 2026-11-30: the literate code server's cells
  "live-includes"     ; internal record of 2026-12-04: beside it, both bring Clack in
  "spec-links"        ; internal record of 2026-12-02: each verified quote's public link against its durable key
  "spec-geometry"     ; internal record of 2026-12-07: the spec geometry's hand rows, beside the spec links whose durable key they reuse
  "spec-test-edges"   ; internal record of 2026-12-05: the spec section -> test case edge, three sources apart
  "sbcl-architecture" ; internal record of 2026-12-06: the SBCL guide's pages against its anchor table
  "decisions-register"   ; internal record of 2026-12-06: the decisions register beside the spec links it keys its quotes by
  "register-render"      ; internal record of 2026-12-08 (decision of 2026-12-08): the register's public render, beside the register its cells read
  "port-citations")   ; internal record of 2026-12-03: a port's citations by the same judge, over a planted port
 ("xslt30"
  "xslt30-conformance"
  "xslt30-ceilings"
  "xslt30-consing-ceilings"
  "xslt30-skip-ceilings"
  ;; internal record of 2026-11-29 (decision of 2026-11-29): the two XSLT 3.0 suites' records against
  ;; the case register, in their own block's image
  "case-register-xslt30"
  "advisory-cap"   ; internal record of 2026-11-09: after the ratchets it counts; a shard counts its own
  "xslt30-ir-shape-conformance"
  "xslt30-10-band")   ; internal record of 2026-11-29 (decision of 2026-11-29): after the runners whose recordings the block reads
 ("discipline"
  "discipline-guards")
 ("xquery-context"
  "xquery-context-table"
  "xquery-context-accessors"
  "xquery-scope-oracle"
  "pg-collation-oracle"
  "xquery-context-matrix")
 ("perf"
  "perf-ratchet")
 ("streaming"
  "accumulator-parity"
  "streaming-census"
  "streaming-done"
  "validated-stream-differential"
  "schema-compiled-differential"   ; internal record of 2026-12-01: the default scaffold validation against the frames
  "validation-differentials"
  "partial-validation-differential"   ; internal record of 2026-11-09
  "partial-rejudge-differential"   ; internal record of 2026-11-09
  "streaming-memory"
  "stream-type-conformance"
  "streamability-conformance"
  "matches-matrix"
  "composition-matrix"
  "temporal-lexical-census"
  "numeric-binary-lexical-census"
  "cast-error-code-census"
  "fn-conversion-census"
  "numeric-cast-representative"
  "value-shape-streamability"
  "scanner-source-differential"
  "stream-fold-namespace-dispatch"
  "calendar-conformance"
  "year-zero-timeline"
  "implicit-timezone-doors"
  "hostile-input-corpus"
  "event-store"            ; internal record of 2026-12-17: the event store and its streamed fold
  "attribute-implementation-audit"
  "unicode-class-boundaries"
  "select-tests-self-check"
  "swift-dom-anchor"
  "swift-dom-oracle"
  "swift-emit-drift"
  "rust-emit-drift"
  "svg-path-grammar-drift")
 ("membranes"
  "m2-channel-coverage"
  "boundary-control"
  "code-graph-roots"
  ;; internal record of 2026-11-29: the scorecard and matrix against their records
  "release-scorecard"
  "m1-derivation-clones"
  "m3-provenance"
  "membrane-coverage")
 ("graph"
  "graph-test"
  "graph-differential")
 ;; internal record of 2026-11-19: the dependents' smoke, each in a child of its own — no state
 ;; shared with any block
 ("dependents"
  "dependents-smoke")
 ("qt3"
  "qt3-implemented"
  "qt3-consing-ceilings"
  "qt3-skip-ceilings"
  "qt3-ir-shape-conformance"
  "qt3-expected-error-ledger"
  "qt3-code-mismatch-ledger"
  "qt3-assert-type-ledger"
  "qt3-assert-ledger"
  "qt3-xquery-band-booked"
  "qt3-misc-band"
  "qt3-applicability-pins"
  "qt4-gate"
  ;; internal record of 2026-11-28 (decision of 2026-11-27): QT4's 3.1-only cases at 3.1, before the
  ;; skip pin that judges its skip
  "qt4-31-band"
  ;; internal record of 2026-11-27 (decision of 2026-11-27): the three QT suites' skips against their
  ;; stream's itemised records, after the last of them
  "qt-skips-itemised"
  ;; internal record of 2026-11-27 (c): docs/declined-features.md against the skip rows of the
  ;; corpora this shard ran (qt3, qt4; a whole gate all four)
  "declined-features"
  ;; afl-tog T2's (2026-10-22), placed 2026-10-23: its static half reads
  ;; the booking files and tables this block judges against (qt4-gate.sexp,
  ;; *qt3-xquery-band-booked*, +qt3-misc-booked+, the kept-out cases), its
  ;; dynamic half the records this block's corpus suites write as they close
  ;; — the bulk of a gate's (QT3, QT4; xslt40, the same shard's, too). A
  ;; shard without it leaves its own records' classes unjudged: xslt30's
  ;; in mac-afl, until a plan puts the corpora in one shard
  "cause-classes"
  ;; internal record of 2026-11-29 (decision of 2026-11-29): every other corpus suite's records against
  ;; the case register — outcome, code, wrong-value digest, reason; a shard
  ;; without a suite SKIPS its rows, as cause-classes does
  "case-register"
  ;; internal record of 2026-11-06 S2: the static check's certain errors, harvested from the
  ;; corpus suites as they run and compared after the last (qt4-gate); like
  ;; cause-classes, a shard without a corpus SKIPS that corpus's rows —
  ;; xslt30's in mac-afl — and a full gate judges all four
  "static-argument-differential")
 ("xslt40"
  "xslt40-gate"
  ;; internal record of 2026-11-28 (decision of 2026-11-27): its version bands
  "xslt40-30-band"
  "xslt40-regex20-band"
  ;; internal record of 2026-12-06 (decisions 1383-1385): the public conformance catalogue
  ;; through the same drivers
  "conformance-catalogue"
  ;; internal record of 2026-12-06 (decisions of 2026-12-05, 2026-12-06): its QT half as the ports read it
  "conformance-catalogue-export")
 ("qt3-anchors"
  "qt3-gap-anchors")
 ("tail"
  "gate-shards"
  ;; internal record of 2026-12-07 (decision of 2026-12-07): a shard judges its own image's extensions
  "optional-extensions-off"
  "system-reloads")   ; internal record of 2026-11-13 (decision of 2026-11-12): a shard judges its own image's reloads
 ;; internal record of 2026-11-18 (decision of 2026-11-18): the PROCESS-ARTEFACT suites, run once at
 ;; landing (:LAND-TIME below; tools/land-shard.sh), never in a blocking
 ;; gate. A failure here says a record, message, note, document or ledger
 ;; is out of shape, or that the instrument checking one is broken — never
 ;; that the engine computes something wrong. Why each one is process, and
 ;; what stayed in the gate and why: internal record of 2026-11-18.
 ("process"
  "sort-prose-citations"   ; spec quotes in src/xslt/sort-notes.lisp (from guards)
  "script-pins"            ; from schemas …
  "investigation-records"
  "commit-reasons"
  "edit-notes"
  "falsify"
  "land-fix"               ; internal record of 2026-12-08 (decision of 2026-12-08): the land shard's ledger-base cells
  "worker-machine"         ; internal record of 2026-12-17: a worker's lifecycle and the full-gate guard
  "landing-baseline"       ; internal record of 2026-12-17: the landings rebuilt as events
  "layered-view"           ; AUTO-FIX at landing: tools/layered-view.sh regen
  "spec-licence"
  "home-url"
  "audience-lint"          ; internal record of 2026-12-08 (decision of 2026-12-06): the published pages' internal identifiers; placed by internal record of 2026-12-08 (decision of 2026-12-08)
  "generated-pages"        ; internal record of 2026-12-08 (decision of 2026-12-08): each registered generated page is its writer's render
  "authority-classes"      ; internal record of 2026-11-18 (decision of 2026-11-18)
  "citation-document"      ; from citation …
  "citation-graph"
  "citation-hook"
  "citation-commit"
  "citation-targets"
  "slugs"
  "docstring-records"
  "docstring-maps"
  "crap-rule-table"        ; from tail …
  "crap-cc-ratchet"        ; AUTO-FIX at landing when every change tightens
  "crap-cc-fixpoint"       ;   (tools/land-shard.lisp, CRAP:EMIT-CC-CEILINGS)
  "name-grammar"           ; internal record of 2026-11-21: report-only over new names; red only on its own data file or base
  "promise-check"          ; decision of 2026-12-13: each promise read again at landing, REPORTED with its cause (code or boundary); red only on itself
  "gate-roster-cells"
  "crap-load"))
 :together
 ;; Blocks a plan must keep in ONE shard because a measurement in the later
 ;; one assumes the earlier one warmed the image. EMPTY since 2026-10-08:
 ;; the one group, (citation xslt30), existed because xslt30 set base-uri
 ;; consed 29.5 MB cold vs 16 MB after the citation block — SBCL's lazy PCL
 ;; dispatch for fxml's DOM/SAX built on the first XIncluded parse. The
 ;; consing harnesses now do their one-time initialisations before measuring
 ;; (XSLT30-WARM-ONE-TIME-STATE, QT3-WARM-ONE-TIME-STATE), so no ceiling
 ;; depends on suite order. Kept, and guarded, for the next such finding.
 ()
 :land-time
 ;; Blocks no BLOCKING gate runs (internal record of 2026-11-18, decision of 2026-11-18): RUN-ALL without
 ;; :SHARD skips their labels unrun and leaves them out of TOTAL, a gate plan
 ;; must not name them, and plan "land" runs exactly them, once, at landing
 ;; (tools/land-shard.sh, from tools/land.sh). CHECK-PARTITION is the guard.
 ("process")
 :plans
 (("land"
   ("process" "process"))
  ("mac-afl"
   ("mac" "differentials" "xquery-drift" "spec-rule" "code-dom" "citation" "xslt30" "graph" "dependents" "qt3-anchors")
   ("afl" "core-test" "records" "guards" "kernels" "manifests" "rdf-sparql" "small-conformance" "spec-docs" "schemas" "discipline" "xquery-context" "perf" "streaming" "membranes" "qt3" "xslt40" "tail"))))
