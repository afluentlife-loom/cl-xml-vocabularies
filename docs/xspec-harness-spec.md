# XSpec Harness — Specification

<!-- audience: contributor -->

Session A of the protocol, 2026-08-21; rescoped same day for both
engines on David's correction (the first cut was Swift-only and
lived in the Swift repo). Fronted by `docs/xspec-harness-brief.md`
(facts, roles, gates, path convention — read it first; facts stated
here without a re-verify command carry one there). XSpec clone:
`test/xspec` at `v4.0.3-46-g6309b9ca`. Namespace prefix `x:`
throughout = `http://www.jenitennison.com/xslt/xspec`.

## 0. The one-paragraph version

One fixture corpus (`test/xspec-cases/`, a defined subset of the
`.xspec` format), one golden set, three implementations. The goldens
are produced by the genuine XSpec pipeline under SaxonC HE
(compile → `-it:x:main` → `x:report` XML), checked in, and
regenerated only by the documented command. Two native runners then
judge each engine against the same goldens: `XSpecKit` (Swift
library + `Tests/XSpecTests`) and `test/xspec-driver.lisp` (CL,
sibling of `qt3-driver.lisp`). Neither runner ever executes any of
XSpec's own XSLT. The one engine change anywhere is a Swift
`TransformInvocation` API — the CL engine's entry surface already
has everything the runner needs (measured: brief §4). Anything
outside the subset becomes a `pending` entry carrying a reason,
never a verdict. Self-hosting XSpec's own 50-file compiler is a
named, staged, separately-gated milestone — not part of this arc.

## 1. Scope

**In:** `Sources/XSpecKit` (parser, runner, report writer, report
comparator) and `Tests/XSpecTests` (the XCTest driver);
`test/xspec-driver.lisp` (the CL runner — driver only, zero CL
engine changes needed); the `TransformInvocation` API on the Swift
engine (the one engine change in the arc); a `callTemplate` addition
to the Benchmarks `SaxonXSLT` wrapper (oracle side); the shared
fixture corpus + goldens at `test/xspec-cases/`; the v1 `.xspec`
subset of §4.

**Out, named in §11–§12:** self-hosting stages S1–S3; XQuery /
Schematron / XProc bindings; coverage instrumentation; HTML and
JUnit report formats; XSpec's 780-file self-test corpus; any change
to either engine beyond `TransformInvocation`.

## 2. The ground, measured

(Full table with re-verify commands: brief §4.)

1. The Swift engine has no way to start a transform except from a
   source document in the default mode — `x:call function=` /
   `x:call template=` / `x:context mode=` are inexpressible today.
   The invocation API is therefore not a convenience but the
   enabling change. The CL engine, by contrast, already exposes
   `:initial-function :function-arguments` / `:initial-mode` with
   `:initial-match-selection` distinct from the mode — the §2.3.1
   lesson, already paid for and fixed there — and, as of 2026-08-21,
   a purpose-built `x:call template=` + `x:context` seam
   (`invoke-template-scenario`, §4.2/§9) that `:initial-template`
   itself cannot correctly express: `TRANSFORM`'s named-template
   entry always seeds the source root as context item, which is
   right for §2.3.2's invocation form but wrong for a scenario with
   no `x:context` at all.
2. The reference XSpec implementation is pure XSLT 3.0 (101 files,
   no Saxon extensions), so a future self-host needs no
   extension-element work — but its compiler closure uses 7 elements
   the Swift engine lacks and ~7 names the CL vocabulary lacks, so
   self-hosting TODAY is not available to either engine, and the
   harness must not depend on it.
3. SaxonC HE is already in-process in Benchmarks; the oracle can be
   run without Java, network, or shell-out to `bin/xspec.sh` —
   `xspec.sh`'s three Saxon invocations (compile, run, format) are
   each a plain XSLT operation the wrapper can perform, given
   `callTemplate`.
4. **Superseding fact, measured 2026-08-21 (post-A, same day):** a
   genuine command-line Saxon is now on this machine — Saxon EE 12.3,
   the Oxygen-patched jar under `/Applications/Oxygen XML
   Editor/lib/`, run via Oxygen's own bundled JRE and licensed by
   `licenses/saxon-license.lic` (30-day eval, `ProductCode=EE-EVAL`,
   issued 2026-08-14, ~24 days left as of this writing). Already
   wired up in `tools/saxon-ee-oracle.lisp` for the schema-aware
   conformance arc (a different consumer). Hand-verified for THIS
   arc by running the real two-stage XSpec pipeline against it —
   `compile-xslt-tests.xsl` over `escape-for-regex.xspec`, then the
   compiled sheet via `-it:{http://www.jenitennison.com/xslt/xspec}main`
   — end to end, no engine code, producing the exact `x:report` XML
   §6 describes, including the tutorial's deliberately-failing
   scenario reported correctly as `FAILED`. Point 3's "no Java
   Saxon anywhere" premise no longer holds; see §6 for what this
   changes.
5. Homebrew carries TWO packages named similarly: `saxon-b`
   (installed on this machine) is Saxon-B 9.1.0.8 — XSLT 2.0 only, a
   dead end, cannot run `compile-xslt-tests.xsl` (`version="3.0"`).
   `saxon` is a DIFFERENT, current package: Saxon HE 13.0, free, no
   license file, `bin/saxon` jar-script wrapping the same
   `net.sf.saxon.Transform` entry point used above. **Verified
   2026-08-21 (installed and run, same day as item 4):** the genuine
   `bin/xspec.sh` (not our own runners) over `escape-for-regex.xspec`
   via this jar — `SAXON_CP=.../saxon-he-13.0.jar`,
   `JAVA_HOME=$(brew --prefix openjdk)/libexec/openjdk.jdk/Contents/Home`
   (no system `java`; homebrew's `openjdk` keg supplies it) — compiled
   and ran cleanly, `passed: 5 / pending: 0 / failed: 1 / total: 6`,
   identical to item 4's EE run including the same deliberate failure.
   `-c` (XSpec's own coverage flag) also worked unmodified, producing
   `escape-for-regex-coverage.html`. Confirms XSpec needs no EE
   feature for this pipeline, exactly as §2.2 predicted. **This is now
   the recommended standing oracle for §6 Path 2** — free, no expiry,
   over the EE eval.
6. Precedents for every moving part exist: `qt3-driver.lisp` (native
   CL driver over a foreign catalog format), `W3CSuiteTests`
   (`#filePath`-relative source-tree corpus with guard-skip), the
   function-space golden transcript (checked-in machine-produced
   goldens judged by a rule).

## 3. The model

### 3.1 Three judges, one artifact

A `.xspec` fixture is judged three times:

- **oracle side** (authoring time, and on demand): genuine XSpec
  compiled and run by a real Saxon processor → `report.golden.xml`,
  checked in next to the fixture. Originally planned as SaxonC HE
  in-process (§7); as of 2026-08-21 a command-line Saxon EE is also
  available and directly verified against this exact pipeline (§2.4,
  §6) — either satisfies this row, and §6 covers the tradeoff.
  Regenerated only by the documented command; never hand-edited (a
  hand-edited golden is a finding).
- **Swift engine side** (`swift test`, every run): `XSpecKit` runs
  the fixture against the Swift engine → in-memory report, compared
  structurally to the golden.
- **CL engine side** (the CL gate): `test/xspec-driver.lisp` runs
  the same fixture against the CL engine → `x:report`, compared to
  the same golden.

**Why native, why not run XSpec's XSLT through our engines:** the
harness judges the engine, so the engine must not be load-bearing
for the harness — a compiler bug would corrupt the verdicts of the
very instrument meant to catch it. And practically, both engines
measurably cannot run XSpec's compiler today (§2.2). Precedent:
`qt3-driver.lisp` reads QT3's catalog natively rather than through
any W3C tooling.

**What the differential catches:** each runner re-implements
XSpec's comparison semantics (§5); the golden comparison is what
catches a runner's own misreadings — and because there are TWO
independent implementations of §5 arbitrated by ONE golden set, a
divergence between the runners themselves surfaces as one of them
disagreeing with a golden the other matches. A wrong engine result
must evade its runner's comparison AND still produce a report
matching Saxon's — the coincidence the design makes required.

### 3.2 Where results can disagree, what each means

Per runner, per test:

| ours vs golden | meaning |
|---|---|
| pass = pass, fail = fail | engine agrees with Saxon on this behaviour — the desired state, including agreed FAILURES (a fixture may encode a deliberately failing expectation, as the tutorial does; agreement on failure is a pass of the HARNESS) |
| ours fail, golden pass | engine bug (or comparison-semantics divergence — the report carries the actual/expected serializations so the two are distinguishable by reading) |
| ours pass, golden fail | suspect the RUNNER first (lenient comparison), then the fixture, then Saxon — in that order; never silently accept |
| ours pending, golden anything | subset gap, counted and listed, never a verdict |

And across runners: Swift and CL disagreeing on a test while both
claiming to match the golden means the normalization list (§6) is
hiding the difference — a finding against the scrub, the highest-
value kind (brief §6.4).

### 3.3 Placement

- `test/xspec-cases/` — the shared corpus: `<name>.xspec` fixtures,
  each with `<name>.golden.xml` and any fixture stylesheets beside
  it. In the parent repo because both engines consume it and the
  XSpec clone it exercises lives here.
- `Sources/XSpecKit` — Swift library, no XCTest dependency, so a
  CLI or the Benchmarks package can drive it later.
- `Tests/XSpecTests` — one XCTest case per fixture (discovery over
  `test/xspec-cases/` via a `#filePath`-relative path, guard-skip
  when the corpus is absent — the `W3CSuiteTests.corpusURL()`
  pattern), asserting report-matches-golden; plus unit tests of the
  comparator itself.
- `test/xspec-driver.lisp` — the CL runner: parse fixtures with the
  CL DOM, execute via `TRANSFORM`'s existing entry keywords, emit
  `x:report`, compare to the golden with the same declared
  normalization. Loaded and run the way the other `test/*-driver`
  files are; wired into the gate by D.
- Oracle tooling — `Benchmarks/Sources/oracle` gains a mode (name
  it `MODE=xspec-golden`) that (re)generates goldens; Benchmarks
  because that is where SaxonC already lives, and both test runs
  stay hermetic (goldens are inputs; Saxon is not invoked by
  `swift test` or the CL gate). **This is no longer the only path
  to a golden, and no longer a prerequisite for B** (§2.4, §6): a
  small CL-side script — sibling of `tools/saxon-ee-oracle.lisp`,
  same classpath convention — can shell out to a command-line Saxon
  and produce goldens today, decoupled from D's Swift
  `TransformInvocation` work. Both paths must still write the SAME
  place (`test/xspec-cases/`) through the SAME normalization (§6),
  so only one may be the DOCUMENTED regeneration command per fixture
  — D picks which, per §6.

## 4. The v1 `.xspec` subset

Drawn to cover `test/xspec/tutorial/escape-for-regex.xspec`
completely plus the constructs B will need to express engine laws.
Everything else: `pending(reason:)` in the report (§4.4). The
subset is a property of the FORMAT both runners implement
identically; a construct one runner supported and the other refused
would break §8.11, so the subset definition here is the single
source of truth.

### 4.1 Supported

- `x:description` — `@stylesheet` (resolved against the `.xspec`
  file's base URI), `@xslt-version` (accepted: `3.0`; others
  pending). Global `x:param` and `x:variable` with `@select` or
  literal content.
- `x:scenario` — `@label`, arbitrary nesting, `@pending` /
  `<x:pending>` (propagates to descendants), `@focus` (runs only
  focused scenarios; presence of any focus marks the whole REPORT
  as focused, as XSpec does, so a focused run can never be mistaken
  for a full one).
- `x:call` with **merge semantics**: a child scenario's `x:call`
  merges over its ancestors' (the tutorial declares
  `function="er:escape-for-regex"` on the parent and supplies
  `x:param` in children). `@function` (EQName resolved by the
  `.xspec` file's in-scope namespaces), `@template`. `x:param`:
  `@name`, `@select`, or literal children; `@position` for
  function-call argument order.
- `x:context` — literal children (wrapped in a document node, per
  XSpec), `@href` (a document), `@select` (focus subselection),
  `@mode`. Merge semantics with ancestor `x:context` as for
  `x:call`. `x:call` and `x:context` in the same scenario is the
  same error XSpec raises.
- `x:expect` — `@label`; and exactly XSpec's decision ladder:
  1. `@test` present: evaluate with the scenario RESULT as context
     item (so `string-length(.)` works) and `$x:result` bound; if
     the value is a single `xs:boolean`, it IS the verdict;
     otherwise the `@test` value is compared (§5) against the
     expected content (`@select` or literal children).
  2. no `@test`: the result itself is compared against `@select` /
     literal children / `@href`.
- `x:expect-assert`-style shorthands (`x:expect-not-assert`, etc.,
  if present in v4 fixtures B writes) — pending in v1; the ladder
  above covers the tutorial and the laws.

### 4.2 The invocation each scenario performs

One stylesheet compile per `x:description` (Swift: the
compiled-once-transform-many capability, `swift:c0f228e`; CL:
`transform-prepared`). Then per scenario: function / apply-templates
entry — Swift via §7's `TransformInvocation`, CL via `TRANSFORM`'s
existing `:initial-function :function-arguments`, `:initial-mode
:initial-match-selection` keywords. Global `x:param` values are
supplied as stylesheet parameters at transform creation.

**Named-template entry, CL side — updated 2026-08-21 (context-
constructor arc, stage D):** `TRANSFORM`'s `:initial-template` is
NOT the right seam for this scenario shape and the runner must not
use it. Its own docstring is explicit that an initial-template
invocation seeds "context item = the source root" — correct for
`§2.3.2`'s actual invocation form, but wrong for `x:call template=`
WITHOUT a sibling `x:context`: per §7's own `TransformInvocation`
design (below), that scenario has NO context item at all, and a body
that reads `.` must see the real `XPDY0002`/`XTTE3090` Saxon would
report, not a silently-substituted source root. `TRANSFORM` has no
way to express "no context item" for a named-template entry — it was
never asked to. The CL engine now has the seam that does:
`INVOKE-TEMPLATE-SCENARIO` (`src/xslt/xslt.lisp`), built directly
against this spec's own §4.2/§7 language as the natural first
consumer of the context-constructor arc (`narrative/
context-constructor-2026-08.md`). It runs the named template's body
against an explicitly-supplied (or, by default, ABSENT) context item,
binds `x:param`-shaped values the same way `xsl:with-param` does
(`XTDE0700` on a missing required param, full tunnel-param support),
and returns the constructed XDM sequence via the same item-preserving
collector `xsl:where-populated`/`xsl:perform-sort` share — not an RTF,
which would silently space-join an atomic sequence into one string.
`test/xspec-driver.lisp`'s named-template scenario path should call
this rather than hand-rolling `TRANSFORM` with a synthesized
`:initial-template`.

### 4.3 Result capture

The scenario result is an XDM value (function calls can return
atomics, sequences, maps), not necessarily a tree. Each runner
serializes it the way XSpec does (whitespace-separated atomics,
serialized nodes) so golden comparison sees the same shapes Saxon
reports.

### 4.4 Refusal discipline

Any element, attribute, or combination outside §4.1 produces an
unsupported-feature refusal at PARSE of the `.xspec` file, and the
affected scenario enters the report as pending with that reason.
The failure mode is a message, not a mystery — and never a verdict:
a harness's one unacceptable output is a wrong pass/fail. The parse
is total: one unsupported scenario must not take down the file.
Both runners refuse the SAME constructs (§4 preamble).

## 5. Comparison semantics

The rules both runners implement; the golden differential
arbitrates them (§5.3).

1. **Node comparison** is XSpec's, not raw `fn:deep-equal`:
   expected literal content is compared to actual with
   whitespace-only text nodes ignored between elements (per XSpec's
   default; `@x:ws` refinements are pending in v1), attribute order
   ignored, namespace DECLARATIONS ignored but namespace NAMES
   significant, and the `...` placeholder (an `x:text`-less literal
   `...` content) matching any content of the element carrying it.
2. **Atomic/sequence comparison**: `fn:deep-equal` with the
   codepoint collation, after the result-shape normalization of
   §4.3.
3. **`@test` truthiness**: only a SINGLE `xs:boolean` is a verdict;
   any other value routes to comparison — this is XSpec's rule and
   it differs from effective-boolean-value; getting it wrong flips
   verdicts silently, so it is stated here and B writes a law for
   both branches.

### 5.3 Arbitration

Where this section's reading of XSpec's documentation and Saxon's
actual report disagree, **Saxon's report wins**: the runners change,
and a finding records the divergence. The executable oracle is the
normative reference; the docs are commentary. (C is pointed at the
whitespace and `...` rules specifically — brief §6.)

## 6. The oracle pipeline and goldens

**Two paths now exist; both produce the same artifact, neither is
built yet as a repeatable command.**

**Path 1 — SaxonC HE in-process (originally planned).** `SaxonXSLT`
gains `callTemplate(_ name: QName, parameters:) throws -> String`
(SaxonC's `XsltExecutable` supports initial-template invocation; the
wrapper simply does not expose it). Durable: no license, no external
install beyond what Benchmarks already vendors. Oracle-only —
nothing in `Sources/` or `src/` depends on Saxon.

**Path 2 — command-line Java Saxon (available now, measured
2026-08-21).** Shell to `net.sf.saxon.Transform` twice per fixture —
compile then `-it:x:main` — exactly the manual run in §2.4. Two
candidate jars, NEITHER yet wired into a documented golden-generation
command:

- Saxon EE 12.3 (Oxygen's jar + `licenses/saxon-license.lic`) —
  verified end-to-end against this exact pipeline, but the license is
  a 30-day eval expiring ~2026-09-13. Fine for a first golden set
  authored well inside that window; wrong to depend on as the
  standing regeneration path.
- Saxon HE 13.0 via `brew install saxon` — free, no expiry,
  **verified 2026-08-21 (§2.5)**: ran the genuine `bin/xspec.sh`
  over the tutorial fixture end to end, identical result to the EE
  run (5/6 passed, the same deliberate failure), `-c` coverage report
  generated too. The better standing choice; Path 1 (SaxonC HE) is
  now belt-and-suspenders rather than load-bearing.

D (or whoever generates the first golden set) resolves this to ONE
documented command per the golden-discipline law (§8.10) — Saxon HE
13.0 is that command: it is free, verified, and keeps the license
clock off the critical path entirely.

- Golden generation, per fixture: compile
  (`compile-xslt-tests.xsl`, source = the fixture) → run compiled
  sheet via `callTemplate(x:main)` (Path 1) or `-it:x:main` (Path 2)
  → the `x:report` XML → **scrub** the run-dependent attributes
  (`@date`, absolute `@href`s, XSpec version strings) by a declared
  normalization list → write `<fixture>.golden.xml` beside the
  fixture in `test/xspec-cases/`.
- Both report comparators use the same normalization list. The list
  is data in ONE place — a file in `test/xspec-cases/`
  (`report-normalization.xml` or equivalent) that both runners READ,
  not two hand-synchronized copies — because every silent scrub is
  a place a divergence can hide (§3.2), and two copies of the list
  is how the copies drift. Each runner prints the list into its
  report header so a reader sees what was ignored.
- Comparison is per-test: identity of the
  (scenario-path, expect-label) tree, and equality of
  `@successful`. Counts (passed/failed/pending) are derived, not
  compared — comparing counts hides WHICH test moved.

## 7. `TransformInvocation` — the Swift engine change

The single engine change in the arc, and Swift-only — the CL
surface it mirrors already exists (§2.1), which is itself the
design review: the API below is the CL keyword surface, typed.

```swift
public enum TransformInvocation {
  case sourceDocument(XDMNode, mode: QName? = nil)      // today's path, explicit
  case applyTemplates(XDMValue, mode: QName? = nil)     // §2.3.1: SELECTION is the value, mode is just the mode
  case template(QName, parameters: [QName: XDMValue])   // -it equivalent; XTDE0040 if absent
  case function(QName, arguments: [XDMValue])           // XSLT 3.0 §2.3.4; unknown name/arity XPST0017 via FunctionSpace
}
```

- `applyTemplates` carries the initial match SELECTION as a value,
  distinct from the mode — encoding the lesson the CL side paid for
  in `initial-match-selection-2026-08` (its `:initial-mode` carried
  only the mode; 22 catalog cases ran against the wrong input; the
  CL fix added `:initial-match-selection`, which this API mirrors).
- `template` and `function` have NO context item unless one is
  supplied explicitly (XSLT 3.0 §2.1.1 global context item is a
  separate, optional parameter) — `x:context` alongside `x:call
  template=` supplies it; absent means absent, and a body that
  touches it gets the standard dynamic error, not a default.
- Existing `transform(source)` becomes a trivial forwarder to
  `.sourceDocument`; no call site is broken.
- Errors surface through the existing diagnostic types; the one new
  code is XTDE0040 (named initial template does not exist).

Three consumers, one API: the XSpec runner, stage S3 self-hosting
(`-it:x:main`), and the W3C XSLT30 catalog's `initial-template` /
`initial-function` cases — the reason it goes in the engine now
rather than as a harness-private hack.

## 8. Laws — what B's fixtures must express

Each law = one or more `.xspec` fixtures + its Saxon golden, and
**every law binds both runners** — the XCTest suite and the CL
driver each assert report-matches-golden over the same corpus. The
fixture stylesheets are tiny and purpose-built (B writes them; they
are fixtures, not engine features).

1. **Known-agreement**: a fixture whose tests all pass, and one with
   a deliberate failure — report matches golden in both, including
   the failure (§3.2 row 1).
2. **Call forms**: function with `@select` params; function with
   positional params; named template with params; template with
   `x:context` supplying the context item; `applyTemplates` with and
   without `@mode`.
3. **Call/context merge**: the tutorial's pattern — `x:call` at the
   parent, `x:param` in children; a child overriding a parent's
   param.
4. **Expect ladder**: `@test` boolean true/false; `@test`
   NON-boolean value routed to comparison (§5.3 law — both
   branches); `@select` comparison of atomics; literal-tree
   comparison; multiple `x:expect` on one scenario reported
   independently.
5. **Comparison edges**: attribute order; namespace prefix differing
   with same URI; whitespace-only text nodes; `...` placeholder; a
   sequence result vs a single-item result.
6. **Pending**: `@pending` scenario appears as pending in both
   reports; an unsupported construct (e.g. `x:variable` with
   `@href`, or a Schematron attribute) yields OUR pending-with-reason
   and does not abort the file (golden comparison for such fixtures
   asserts only our report's shape — the golden may legitimately
   differ, and the fixture says so in a comment).
7. **Focus**: `@focus` runs the focused scenario only and marks the
   report focused; a focused report never matches a full golden (the
   guard against accidentally-narrowed runs).
8. **Result shapes**: function returning an atomic, a sequence of
   atomics, a map, a node — serialization in the report matches
   golden.
9. **Error surfaces**: SUT stylesheet that fails to compile →
   suite-level error entry naming the diagnostic, a failed run (exit
   nonzero / gate red), no partial verdicts; an `x:expect` whose
   `@test` raises a dynamic error → that test failed-with-error, the
   remaining tests still run (matching XSpec's per-test catch).
10. **Golden discipline**: every golden regenerates byte-identically
    from the documented oracle command (a law about the repo, tested
    by regenerating one and diffing).
11. **Cross-runner agreement**: for every fixture, the Swift report
    and the CL report are identical after the shared normalization —
    asserted directly (report-to-report), not only via both matching
    the golden, so a scrub-hidden divergence (§3.2) has a second
    chance to surface.

Fixtures for behaviour an engine lacks until D lands sit behind the
skip idiom (brief §5). B records which laws are runnable pre-D per
engine (parser/comparator laws are; Swift invocation laws are not;
CL invocation laws mostly ARE, since the CL entry surface exists —
B should say which, per fixture).

## 9. API table (what B tests against)

Swift:

| name | signature | errors |
|---|---|---|
| `XSpecSuite.parse` | `(URL) throws -> XSpecSuite` | `XSpecParseError` (malformed XML, x:call+x:context clash); unsupported constructs do NOT throw — they become the scenario's pending reason |
| `XSpecSuite.scenarios` | tree of `XSpecScenario` (label, path, call/context after merge, expects, pending?) | — |
| `XSpecRunner.run` | `(XSpecSuite, engine: XSLTEngine) -> XSpecReport` (total — never throws; errors become report entries) | — |
| `XSpecReport.serialize` | `() -> String` (x:report-namespace XML) | — |
| `XSpecReportNorm` | loaded from the shared list in `test/xspec-cases/` (§6); `apply(XMLDocument) -> XMLDocument` | — |
| `XSpecReportDiff.compare` | `(ours: XSpecReport, golden: XMLDocument) -> [Divergence]` (per-test, §6) | — |
| `TransformInvocation` | §7 | XTDE0040; XPST0017; existing diagnostics |
| `SaxonXSLT.callTemplate` | `(QName, parameters: [String: String]) throws -> String` (Benchmarks only) — Path 1 of §6; no longer the only route to a golden, see Path 2 | wrapped SaxonC error |

CL (`test/xspec-driver.lisp`; names follow the driver idiom of
`qt3-driver.lisp` — final spellings are D's, these are the
contract):

| name | contract |
|---|---|
| `run-xspec-suite` | pathname → report document; total; unsupported → pending entries; engine errors → per-test failed-with-error entries |
| `run-xspec-cases` | directory → per-fixture golden comparison, one summary line per fixture, red on any divergence; this is what the gate wires in |
| report normalization | READS the same shared list as Swift (§6); no second copy |
| `invoke-template-scenario` | **BUILT 2026-08-21**, `src/xslt/xslt.lisp` — `(stylesheet-node source-node template &key item with-params global-parameters base-uri static-parameters)` → the XDM sequence TEMPLATE's body constructs. `ITEM` defaults to NO context item (§4.2's correction); `WITH-PARAMS` is `x:param`-shaped `(name . value)` conses. `run-xspec-suite`'s named-template scenario path calls this, not `TRANSFORM :initial-template` — see §4.2. |
| `inspect-contexts` | `src/xslt/xslt.lisp`, same arc, stage C — `(stylesheet-node source-node &key template item …)` → `(values static-context dynamic-context)`, previewing (never discharging) the same checks `invoke-template-scenario` runs for real. Not part of the runner's hot path; useful for diagnosing a scenario the driver reports wrong, and for authoring B's fixtures against a known-correct context before writing the `.xspec`. |

## 10. Open questions (findings territory for C)

1. ~~Whether SaxonC HE's report is attribute-identical to Java
   Saxon's~~ — **dissolved 2026-08-21**: a command-line Java Saxon
   (EE 12.3) is now directly available and was run against this
   pipeline, so where Path 2 (§6) is used there is no HE/Java
   attribute-identity question — it IS Java Saxon, the normative
   reference itself (§5.3). The question only re-surfaces if D
   chooses Path 1 (SaxonC HE) as the standing generator: does SaxonC
   HE's report match a Java-Saxon-produced golden closely enough for
   §5.3's normalization list, or does it need entries of its own?
   Still unmeasured for THAT direction — C should check it if Path 1
   is chosen.
2. The exact `...` placeholder semantics (element-level wildcards
   interact with attribute comparison) — §5.3 arbitration applies,
   but C should force the case.
3. Whether `x:variable` scoping across nested scenarios is in the
   v1 subset or pending — A drew the line at "supported at
   description level, pending inside scenarios" to keep the runners'
   evaluation model flat; if B's laws need scenario-level variables,
   that is a finding, not a silent extension.
4. The shared-normalization-list format (§6): one file both a Swift
   and a CL reader parse — A specified the constraint (one copy),
   not the format; D picks it, C checks it stayed one copy.

## 11. Self-hosting — staged, gated, not this arc

- **S1 — CL compiles the XSpec compiler.** Gap measured at ≤7
  vocabulary names (brief §4). Gate: `compile-xslt-tests.xsl` over
  the tutorial `.xspec` produces a compiled suite; the S1 arc
  defines equivalence against Saxon's compiled output.
- **S2 — CL runs the compiled suite** via its existing
  `:initial-template` and the report matches Saxon's.
- **S3 — Swift self-hosts both steps.** Needs S1's elements in Swift
  (7 measured) plus §7 (already built by then).
- Each stage opens its own brief; the numbers that justify starting
  are the gap lists above, re-measured at open. The milestone's
  value: XSpec's compiler is a REAL 50-file XSLT 3.0 program —
  combination coverage the W3C suite's unit tests do not give.

## 12. Not built, named

Coverage instrumentation (XSpec's `-T` trace path), HTML reports
(use XSpec's reporter under Saxon when a human wants one), JUnit
output (CI will want it; it is a report-format module away),
XQuery/Schematron/XProc bindings, the 780-file self-test corpus
(S3-adjacent), any `.xspec` authoring DSL, any Swift-side
abstraction for driving the CL engine (dissolved: the CL engine has
its own native runner instead — §3.3).

## 13. Vocabulary

- **fixture** — a `.xspec` file B authors to express a law, in
  `test/xspec-cases/`.
- **golden** — the Saxon-produced, normalized `x:report` for a
  fixture, checked in beside it, machine-regenerated only.
- **runner** — one of the two native implementations (`XSpecKit`,
  `xspec-driver.lisp`) of the subset + comparison semantics.
- **subset / pending / refusal** — §4.4's discipline: outside-subset
  constructs report as pending-with-reason, never as verdicts.
- **oracle side / engine side** — §3.1's judges.
- **S1–S3** — the self-hosting stages of §11.
