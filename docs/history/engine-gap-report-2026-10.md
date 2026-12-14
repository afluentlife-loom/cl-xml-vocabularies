# Engine gap report, 2026-10

<!-- audience: history -->

Every conformance corpus the project holds, measured on one base: what
passes, what fails and why, what is booked and why, what is skipped and
whose skip it is, and the decisions the failures wait on.

- **Base:** `1314c0b7` (branch `play/afl-gr`), SBCL 2.6.9, arm64 macOS,
  each run a pinned cold image (`play-worktree.sh sbcl afl-gr …`).
- **Corpora:** the read-only cache named by `data/corpora.sexp`: qt3tests
  `83993587`, xslt30-test `6f8fd9e9`, qt4tests `c459fa05`, xslt40-test
  `6e8fd81c`, rdf-tests `f84b940c`, xt-speedo `5465a748`, xspec `6309b9ca`.
- **Provenance:** every number below comes from a run made for this
  report, on this base. Each table names the script that produced it. The
  scripts, the raw logs and the per-case TSVs live in the report's state
  directory (`state/afl-gr/scripts`, `raw`, `tsv`), so the next report can
  be a diff. A figure quoted from an older document names that document
  and its date.
- **Vocabulary:**
  - A **fail** ran and was wrong.
  - A **booked** fail is known and named in a ledger or booking, with the
    reason the booking records.
  - A **skip** did not run. Each skip has an owner: the **driver** (the
    engine has the feature and the harness does not run it), the
    **engine** (it lacks the feature), or the **corpus** (the case is for
    another spec version, or it is the twin for a processor without a
    feature this engine has).
- **Cause classes:**
  - an engine defect;
  - a design call waiting on David;
  - the corpus's own conversion being stale or empty;
  - a feature not implemented;
  - an arbitrated disagreement with the catalogue;
  - environment (XSLT only: the case needs a network resource);
  - unclassified, counted where it occurs.

  A failure's row names the spec sentence it fails, found with
  `tools/spec-queries.lisp`.
- **Out of scope:** this report changes no engine code and fixes nothing.
  A defect found on the way is a lead in section 7, with its reproduction.

## Summary

| corpus | sets | cases | pass | fail (unbooked) | booked | skip: driver | skip: engine | skip: corpus | other |
|---|---|---|---|---|---|---|---|---|---|
| QT3 (XPath/XQuery 3.1) | 428 | 31,821 | 30,956 | 63 | 13 | 403 | 149 | 235 | 2 timeouts (app sets) |
| XSLT 3.0 | 234 | 14,600 | 11,814 | 3 | 16 (by ceiling count) | 0 | 2 | 2,765 | — |
| QT4 (4.0 drafts), run B† | 645 | 44,786 | 31,721 | 8,377 | 0 | 366 | 3,485 | 824 | 13 not run (set timed out) |
| XSLT 4.0 drafts | 250 | 13,793 | 11,824 | 660 | 0 | 0 | 20 | 1,289 | — |
| rdf-tests: RDF/XML, Turtle, N-Triples 1.1 | 3 manifests | 549 | 549 | 0 | 0 | — | — | — | 21 manifests no suite reads (section 4) |
| rdf-tests: SPARQL (DAWG) | 69 manifests + curated | 1,213 | 951 | 0 | 262 (by manifest ceiling) | — | — | — | 7 manifests no suite reads (section 4) |
| XT-Speedo | 1 catalogue | 130 | 105 | 25 (3 wrong answer, 22 failure) | — | — | — | — | not gated |
| XSpec | 820 files | 3,485 scenarios | parse only | — | — | — | — | — | 154 scenarios pending; no runner exists |
| project suites (xsd, RELAX NG, Schematron, heddle) | 7 suites | 2,221 checks | 2,221 | 0 | — | — | — | — | — |

† QT4 has two measured runs. **Run A** is the driver as it is, with only
version switches bound. **Run B** also reads each set's own spec
dependency, a switch bound in the scratch script and not in the driver
(section 3.1). Run A: 29,561 pass, 7,277 fail, 7,935 skip, 13 not run.

**The five largest causes of non-passing cases across all corpora**

| # | cause | cases | what it would take |
|---|---|---|---|
| 1 | F&O 4.0 functions the engine does not define | 5,746 (QT4 5,689, XSLT 4.0 57) | defining 81 F&O 4.0 fn:/map:/array:/math: functions. The catalogue calls 80 of them; fn:parse-html (1,398 calling cases) and fn:graphemes (1,197) are the largest (section 3.3). |
| 2 | cases for another spec version, or for a processor without a feature this engine has (corpus skips) | 5,113 (XSLT 3.0 2,765, XSLT 4.0 1,289, QT4 824, QT3 235) | nothing: they are not this engine's cases. 1,460 of them are one XSLT 3.0 set pinned to Unicode 9.0. |
| 3 | 4.0 syntax both front ends refuse | 3,056 (QT4 2,937, XSLT 4.0 119) | the 4.0 grammar in the XPath parser and the XQuery reader. The largest constructs are keyword arguments (594), braceless map constructors (498), `=!>` (159), `fn(...)` (140), the `xquery version "4.0"` declaration (113) and record types (112) (section 3.3). |
| 4 | EXPath Binary and File module functions in QT4 | 875 (bin: 642, file: 233) | implementing two modules that are not part of F&O 4.0 |
| 5 | XQuery Update Facility syntax in QT4 | 754 | the Update Facility, a separate specification |

For the two 3.1 corpora alone, the largest causes are:
1. corpus skips: 3,000;
2. QT3 XQuery cases in gated sets that no list runs: 388 driver skips;
   372 of them pass when run (section 1.4);
3. features the engine lacks: 151 (section 1.4);
4. failures in the XPath route of the 60 QT3 sets that are only booked,
   which no gate judges: 45 (section 1.1);
5. ser/method-html: 17 (section 1.3).

## 1. QT3 (XPath/XQuery 3.1), the whole catalogue

**How it was run.** `scripts/gr1-qt3.lisp` ran three passes in one image
with a 3,072 MB heap:
1. the gate's main pass, `run-qt3-ratchet-report :verbose t`;
2. the booked suite, `run-qt3-xquery-band-booked :verbose t`;
3. every set in no list, with `*qt3-run-xquery-band*` T.

`scripts/qt3-record.lisp` records each case's applicability verdict and
route outcome, by `sb-int:encapsulate` around the driver's own functions;
it changes no decision. `scripts/gr1-analyse.lisp` turns the records into
`tsv/qt3-cases.tsv` and `tsv/qt3-sets.tsv`. app/Demos and app/CatalogCheck
were run one case at a time (section 1.5).

**The gate's own figures, in this run:**
- RATCHET: run 21,820, pass 21,820, fail 0, skip 3,516.
- The four ledgers report nothing undeclared and nothing stale. Every one
  is EMPTY on this base:
  - `*qt3-known-expected-error-skips*` 0 entries;
  - `*qt3-known-code-mismatch-skips*` 0;
  - `*qt3-known-assert-type-failures*` 0;
  - `*qt3-known-assert-failures*` 0.
- Booked suite: (5466 0).

The gate's 21,820 counts 15 cases twice: `*qt3-implemented-sets*` lists
map/keys.xml (14 cases) and xs/hexBinary.xml (1) twice each (lead L1).
The distinct cases of the main pass are 21,805.

Earlier figures for comparison: the 2026-10-07 frontier notes (main
`e4bd34e5`) gated 311 sets with 17,135 passes. `docs/history/full-survey-2026-09.md`
(2026-09-01, `2dbe459`) measured the ungated frontier at 11,337 run,
1,241 fail.

### 1.1 Every set, and where it is judged

Appendix A lists all 428 sets once, with their numbers. By listing:

| listing | sets | run | pass | fail | booked | skip: driver | skip: engine | skip: corpus | ran, judged nowhere |
|---|---|---|---|---|---|---|---|---|---|
| main pass + XQuery band list | 179 | 15,478 | 15,478 | 0 | 0 | 21 | 41 | 63 | 0 |
| main pass only | 138 | 4,828 | 4,828 | 0 | 0 | 362 | 77 | 29 | 0 |
| main pass + booked | 48 | 4,314 | 4,305 | 0 | 9 | 7 | 9 | 92 | 0 |
| booked only | 60 | 6,331 | 6,282 | 45 | 4 | 13 | 22 | 51 | 3,680 |
| no list (ser/method-html) | 1 | 64 | 47 | 17 | 0 | 0 | 0 | 0 | 64 |
| no list, cannot run in a gate (app/Demos, app/CatalogCheck) | 2 | 17 | 16 | 1 | 0 | 0 | 0 | 0 | 17, plus 2 timeouts |

How each listing is judged:
- The main pass judges the XPath route of `*qt3-implemented-sets*`, and
  the XQuery route of a set that is also in `*qt3-xquery-band-sets*`.
- The booked suite runs every set in `*qt3-xquery-band-booked*` with the
  band on, but it judges only the XQuery-route (band) cases.
- So the XPath route of a set that is **only** booked runs and is judged
  nowhere. That is 3,680 cases in 60 sets: 3,631 pass, 45 fail, 4 booked.
  The 45 are classified in section 1.3.

A set in the band list is always also in the implemented list (179 of
179), and no set is in both the band list and the booking.

### 1.2 Every booked case

`*qt3-xquery-band-booked*` names 108 sets and 13 cases. All 13 failed in
this run, so no booking is stale. The "reason recorded" column quotes the
comment beside each entry in `test/qt3-driver.lisp`.

The "reader route" column is a measurement made for this report.
`scripts/gr1-reader-route.lisp` re-runs the booked sets and
ser/method-html with `*qt3-xqueryx-root*` bound to an empty directory, so
every XQuery case is read from its own text ([xr]).

| set | case | reason recorded | class | reader route |
|---|---|---|---|---|
| fn/transform | fn-transform-19 | "a missing refusal (any-of expected error)" | engine defect, unclassified (F&O 3.1 §16.3.2 fn:transform) | fails |
| fn/xml-to-json | xml-to-json-065 | FOJS0006 raised for an `escaped` attribute on a map. "A SPEC QUESTION, not a defect": the F&O 3.1 C.2 schema against bug 30077's resolution. | design call waiting (section 5 D3) | fails |
| prod/AxisStep.ancestor-or-self | K2-ancestor-or-selfAxis-1, -2, -4 | "the CORPUS XQueryX is a stale conversion (no `<out>` wrapper)" | corpus conversion stale | **passes** (all three) |
| prod/CastExpr.derived | cbcl-cast-derived-001 | FORG0001: the ordered facets refuse every Gregorian type by design | design call waiting (section 5 D3) | fails |
| prod/CompAttrConstructor | K2-ComputeConAttr-55, -56 | an unprefixed QName in the XML namespace is XQDY0044 here. XQDY0044 names "Its namespace prefix is other than xml and its namespace URI is http://www.w3.org/XML/1998/namespace", and the cases ask for the generated prefix to be xml. | engine defect (XQuery 3.1 error XQDY0044, as quoted) | -55 not read on the XPath route (skip); -56 fails |
| prod/CompNamespaceConstructor | nscons-040 | "a missing XQDY0027 refusal" | design call waiting (section 5 D3) | skip (the XPath parser refuses it, and the case is not marked XQuery-only) |
| prod/ForClause | ForExprType057 | "text nodes kept apart" | **contradicted by measurement**: the case's own text passes on the reader route, so the [xq] failure comes from the corpus conversion (lead L4) | **passes** |
| prod/InstanceofExpr | instanceof117 | two static errors; the catalogue lists XPST0051, the engine raises XPST0017. XQuery 3.1 §2.3.1: "any non-empty subset of these errors may be reported". | arbitrated disagreement with the catalogue | fails (same code) |
| ser/method-text | Serialization-text-15 | "the DOCUMENT CONSTRUCTOR joins the atomic values without the separating space" | engine defect, but **not the recorded one**: `document { 1 to 5 }` serializes as the text "(1 to 5)" (lead L3). XQuery 3.1 §3.9.1.3 Content: "a new text node is constructed, containing the result of casting each atomic value to a string, with a single space character inserted between adjacent values". | skip (not marked XQuery-only, so the reader is never tried) |
| ser/method-xml | K2-Serialization-15 | the same document-constructor class | engine defect, as Serialization-text-15 (lead L3) | fails, serializing `(1 to 5)` |

By class: 4 engine defects, 3 design calls, 4 stale corpus conversions
(including ForExprType057), 1 arbitrated disagreement, and the
fn-transform-19 defect, whose sentence is unclassified.

### 1.3 Every failing case outside the gate, by cause

63 failures: 62 in the XPath route of booked-only sets and in
ser/method-html, plus app/Demos currencysvg.

| cause | spec sentence (by spec-queries) | cases | class |
|---|---|---|---|
| fn:transform, XPath route of a booked-only set | F&O 3.1 §16.3.2 fn:transform; no single sentence assigned | 26: fn-transform-18, -20, -21, -27, -29, -30, -32, -36, -41, -42, -64, -65, -66, -67, -69, -71, -73, -75, -80, -82b, -82c, -82d, -err-6, -err-16, -err-17, -err-18 | unclassified (26) |
| ser/method-html, [xq] route serializes "" while the case's own text passes on the reader | — | 10: Serialization-html-7, -8, -12, -13, -14, -15, -16, -17, -43, -44 | corpus conversion empty |
| ser/method-html, script content escaped | Serialization 3.1 §7.1 Markup for Elements: "The HTML output method MUST NOT perform escaping for any text node descendant, nor for any attribute of an element node descendant, of a script or style element." | 2: -9; -10 (upper-case `HTML`/`SCRIPT`) | engine defect (reader route; [xq] also serializes "") |
| ser/method-html, `&{` in an attribute escaped | Serialization 3.1 §7.2 Writing Attributes: "The HTML output method MUST NOT escape a & character occurring in an attribute value immediately followed by a { character" | 1: -11 | engine defect |
| ser/method-html, an element in a non-XHTML namespace written with an end tag | Serialization 3.1 §7.1; no sentence found by query | 2: -5, -6 | unclassified (2) |
| ser/method-html, case-insensitive suppress-indentation / MathML | Serialization 3.1 §7.4.3 HTML Output Method: the indent and suppress-indentation Parameters | 2: -56, -57 | design call waiting (section 5 D1) |
| fn:head, fn:tail and fn:reverse treat an array argument as a sequence | F&O 3.1 §14.1.3 fn:head: "The expression fn:head([1,2,3]) returns [1,2,3]."; F&O 3.1 §14.1.4 fn:tail: "fn:tail([1,2,3]) returns ()."; F&O 3.1 §14.1.7 fn:reverse: "fn:reverse([1,2,3]) returns [1,2,3]." | 3: fo-test-fn-head-004, fo-test-fn-tail-005, fo-test-fn-reverse-004 | engine defect (lead L5) |
| math:log10 is not the IEEE 754 log10 | F&O 3.1 §4.8.5 math:log10: "the result is the base-10 logarithm of $arg, as defined in the [IEEE 754-2008] specification of the log10 function" | 3: fo-test-math-log10-003, -004, -005 | engine defect (lead L6) |
| UCA `alternate=blanked` in fn:substring-after | F&O 3.1 §5.3.3 The Unicode Collation Algorithm (the alternate parameter) | 2: fo-test-fn-substring-after-005, -006 | engine defect |
| the environment's default collation not in effect | F&O 3.1 §1.7.4 Properties of functions: the default collation is a property of the static context. Evaluated directly with the collation, both answer as expected (0, 1). | 2: fo-test-fn-compare-002, -004 | driver defect (lead L7) |
| XPath 1.0 compatibility mode not set for a case that depends on it | XPath 3.1 §3.1.5.2 Function Conversion Rules: "In a static function call, if XPath 1.0 compatibility mode is true and an argument of a static function is not of the expected type, then the following conversions are applied" | 5: numberformat15, -38, -41, -42, generate-id-018 | driver (section 5 D9) |
| castable over a map or an array | XPath 3.1 §3.14.3 Castable: "If evaluation of E fails with a dynamic error or if the value of E cannot be atomized, the castable expression as a whole fails." XPath 3.1 §2.4.2 Atomization: "If the item is an array $a, atomization is defined as $a?* ! fn:data(.)" | 3: CastableAs666, -668 (a map: FOTY0013 due, the engine answers false); -667 (an array, atomized to one integer: true due, the engine answers false) | engine defect (lead L8) |
| fn:sort, assert-xml over a whitespace text node | — | 1: app/Walmsley d1e74610 | unclassified (1) |
| app/Demos currencysvg | — (this run did not capture the failure line) | 1 | unclassified (1) |

**Unclassified: 30 of 63.**

### 1.4 Skips by reason and owner

The method is Intel G4's, re-run: each case is classified by the
driver's own decision. That decision is the `qt3-case-applicability`
verdict and the dependency it rests on, then the band switch, then the
XQueryX or reader source, then a runtime SKIP line. The classification
reconciles exactly: the per-case skips sum to the per-set skip counts.

"Gated" means the case's set is judged by the main pass or the booked
suite; "ungated" means judged nowhere. Source: `scripts/summary.py` over
`tsv/qt3-cases.tsv`.

| owner | reason | gated | ungated |
|---|---|---|---|
| driver | XQuery-only case, set in no band list | 251 | 0 |
| driver | the XPath parser refuses, no XQueryX, and the reader is not tried | 136 | 1 |
| corpus | spec XQ10 | 110 | 7 |
| engine | feature staticTyping | 72 | 3 |
| corpus | xsd-version 1.0 | 21 | 16 |
| engine | feature namespace-axis | 32 | 4 |
| engine | xml-version 1.1 | 20 | 13 |
| corpus | satisfied="false" twin: fn-load-xquery-module | 0 | 16 |
| corpus | other XPath versions (8 spec values) | 33 | 3 |
| driver | runtime: an assertion inside all-of could not be evaluated | 0 | 12 |
| corpus | spec XQ10 XQ30 / XQ30 | 9 | 3 |
| corpus | satisfied="false" twins: fn-transform-XSLT 3, serialization 2, typedData 2, collection-stability 2, fn-transform-XSLT30 1 | 4 | 6 |
| corpus | xml-version 1.0:4- | 2 | 0 |
| corpus | unicode-version 7.0 2, 6.0 1, 6.2 1, 5.2 1 | 5 | 0 |
| engine | runtime: memory limit (misc/JsonTestSuite, deep nesting) | 2 | 0 |
| engine | unicode-normalization-form FULLY-NORMALIZED | 2 | 0 |
| driver | feature remote_http, declined by the harness (no network in a gate) | 2 | 0 |
| driver | empty query text (prod/Literal K-Literals-29, which expects XPST0003 for an empty query) | 1 | 0 |
| engine | default-language fr-CA (the default language is a fixed constant) | 1 | 0 |
| **totals** | driver 390 / 13, engine 129 / 20, corpus 184 / 51 | **703** | **84** |

The gate's main pass counts 3,516 skips; it also counts as skips the
XQuery cases of booked sets, which run in the booked suite. In the
combined view those are outcomes, not skips.

**The 388 driver skips, run.** These are 251 + 136 + 1 cases in 13 gated
sets. `scripts/gr1-bandon.lisp` ran those sets with the band on, and for
this measurement only it routed any case the XPath parser refuses but the
reader reads to the reader. Result: **372 pass, 16 fail**. By set:

| set | pass | fail |
|---|---|---|
| misc/CombinedErrorCodes | 237 | 5 |
| prod/AxisStep | 333 | 3 |
| prod/ValidateExpr | 79 | 6 |
| prod/BoundarySpaceDecl | 26 | 2 |
| prod/TryCatchExpr | 172 | 1 |
| fn/id, prod/StringConstructor, SwitchExpr, ContextItemDecl, GroupByClause, WhereClause, DirAttributeList, AllowingEmpty | all | 0 |

The 16 fail cases:
- XQST0068 refusals missing: XQST0068, boundaryspacedeclerr-1,
  K-BoundarySpaceProlog-3;
- XQST0085, XQST0134 (Axes112) and XQDY0084 (cbcl-validateexpr-6)
  refusals missing;
- wrong codes: XPTY0019_3, XQST0088_2, cbcl-validateexpr-5 and -7;
- K2-Axes-68 and -70: a stale [xq] conversion shape;
- validateexpr-34 and cbcl-validateexpr-17 (section 5 D11);
- validate-constraints-3 (xs:keyref, section 5 D4);
- try-021 (XPST0008).

typeswitch-in-xpath is a 17th failure that the scratch routing caused:
the case asks the XPath route for XPST0003.

### 1.5 The sets that cannot run inside a gate

`scripts/gr1-app.lisp` narrowed each set's case list to one case by
encapsulating `qt3-children`, ran it band on under
`sb-ext:with-timeout 120`, and recorded seconds and bytes consed. This is
Intel G0's method.

| case | outcome | s | MB consed |
|---|---|---|---|
| Demos sudoku | pass | 0.8 | 460 |
| Demos currencysvg | fail | 1.3 | 2,590 |
| Demos itunes | timeout | 120 | 670,629 |
| Demos raytracer | pass | 4.3 | 2,189 |
| Demos RexParser | pass | 0.1 | 45 |
| CatalogCheck Catalog001 | timeout | 120 | 201,512 |
| CatalogCheck Catalog002–014 (13) | all pass | 0.2–3.5 each | 204–1,819 each |

itunes allocates about 5.6 GB a second and does not finish. Catalog001
allocates about 1.7 GB a second and does not finish. Without those two,
the other 17 cases allocate about 12 GB. A gate would need a per-case
skip to run either set, which the driver does not have (section 5 D13).

## 2. XSLT 3.0, the whole suite

**How it was run.** `tools/xslt30-survey.sh` uses a 24,576 MB heap and
one image for all 234 sets. A run of it takes longer than this report's
10-minute bound per image, so `scripts/gr2-xslt.sh` ran the same per-set
call, `run-xslt30-test-set NAME :verbose t`, under the same heap and
warm-up, in four images by catalogue index: 1–60, 61–214, 215–222 and
223–234. The 61–234 image was stopped by its timeout after set 214 had
completed; no set was cut short. A dependence between sets in one image
would not be seen by this split; the x86-64 Linux machine's single-image census is the
instrument for that.

`scripts/parse_xslt.py` writes `tsv/xslt30-cases.tsv` and
`tsv/xslt30-sets.tsv`.

**Totals: 14,600 cases, 11,814 pass, 19 fail, 2,767 skip.** Earlier
figures for comparison: on 2026-09-01, `docs/history/full-survey-2026-09.md`
measured 8,253 pass and 2,460 fail. The 2026-10-06 skip notes measured
14,600 run, 11,643 pass, 19 fail and 2,938 skip on `c610f28e`.

### 2.1 What the gate runs, against what the survey runs

| listing | sets | cases | pass | fail | skip | ceiling sum | slack (ceiling − measured) | sets with slack |
|---|---|---|---|---|---|---|---|---|
| `*xslt30-gate-sets*` (fail 0 required) | 35 | 1,879 | 1,751 | 0 | 128 | — | — | — |
| `*xslt30-ceiling-sets*` (each with a failure count) | 168 | 9,474 | 9,266 | 16 | 192 | 172 | 156 | 43 |
| survey only | 31 | 3,247 | 797 | 3 | 2,447 | — | — | — |

The ceilings book counts, not cases. 43 ceilings are above the measured
failures, together by 156 failures. The largest gaps (ceiling/measured):
error 67/1, source-document 9/0, format-number 8/0, declared-modes 6/0,
maps 5/0, sx-UnionExpr 5/0, snapshot 4/0. `run-xslt30-ceilings` prints
"tighten" for a ceiling above its measure, which is not red (lead L9).

The 31 survey-only sets hold 2,447 skips: unicode-90 (1,460),
regex-syntax-xslt20 (987) and the case-level skips of the others. Their
3 failures are load-xquery-module-001, docbook-001 and docbook-002.

Four named membership verdicts (`*xslt30-membership-verdicts*`:
package-022err, package-200, key-092, iterate-024) score as OK
(membership).

### 2.2 Every failing case, by cause

All 19 are the 19 the 2026-10-06 re-verification notes classified on
`4d5d43a0`. This run measures the same names failing, and the classes
below are the notes' arbitration. The sentences are this report's
queries.

| case | measured | spec sentence (spec-queries) | class | booked? |
|---|---|---|---|---|
| si-fork-814, sx-MapExpr-007 | XQDY0137 where XTDE3365 is expected | XQuery 3.1 error XQDY0137: "No two keys in a map may have the same key value."; XSLT 3.0 error XTDE3365 is xsl:map's: "if the set of keys in the maps resulting from evaluating the sequence constructor contains duplicates" | arbitrated disagreement (the expression is an XPath map constructor) | ceiling |
| static-013 | XTTE0590 where XTDE0050 is expected | XSLT 3.0 error XTDE0050: "explicitly or implicitly mandatory"; XTTE0590: "the conversion of the supplied value of a parameter to its required type fails" | arbitrated disagreement | ceiling |
| extension-functions-0105 | XTSE0085 | XSLT 3.0 error XTSE0085: "a static error to use a prefix bound to a reserved namespace in the [xsl:]extension-element-prefixes attribute" | arbitrated disagreement | ceiling |
| load-xquery-module-001 | FOQM0002 where XQST0059 or FOQM0006 is expected | F&O 3.1 error FOQM0006: "if no XQuery processor is available supporting the requested XQuery version" | arbitrated disagreement | **no** (a survey-only set) |
| expose-927 | XTSE0280 where XTSE0020 is expected | XSLT 3.0 error XTSE0280 (prefix not bound) | the suite is inconsistent with strip-space-002 | ceiling |
| package-021err | XTSE0020 where XTSE3050 is expected | XSLT 3.0 §2.14 Error Handling: "It is implementation-dependent which of the several errors is signaled." | arbitrated disagreement (the used package's own invalid name) | ceiling |
| static-027, type-functions-0503, strip-space-009 | a value; a missing XTSE0770; `/ok` absent | XSLT 3.0 error XTSE0770 (type-functions-0503) | the test says the spec is unclear or silent | ceiling |
| sf-reverse-001, si-fork-953, si-copy-023, si-element-023 | order; a missing XTSE3430; `xs:untyped` | XSLT 3.0 error XTSE3430 "…unless the user has indicated that the processor is to handle this situation by processing the stylesheet without streaming" (si-fork-953) | arbitrated against Saxon-EE streaming | ceiling |
| evaluate-048, error-1160a | FODC0002: https:/http: URIs are not retrieved | XSLT 3.0 errors XTDE3160 and XTDE1160 | environment (network) | ceiling |
| merge-077 | XTDE2220 where XTDE3490 is expected | XSLT 3.0 error XTDE2220: "any input sequence to an xsl:merge instruction contains two items that are not correctly sorted" | decided by David (2026-10-06 notes) | ceiling |
| docbook-001, docbook-002 | XTDE1425 (exsl:node-set); a count | — | decided by David (EXSLT not needed) | **no** (a survey-only set) |

### 2.3 Skips by reason and owner

The owner of every XSLT 3.0 skip is the corpus, except two: the engine
has no switch for the two processor options these cases ask for.

| owner | reason | cases |
|---|---|---|
| corpus | set: unicode-version 9.0 (unicode-90) | 1,460 |
| corpus | set: spec XSLT20 (regex-syntax-xslt20) | 987 |
| corpus | set: unicode-version 6.0 (regex-classes) | 120 |
| corpus | spec XSLT20 / XSLT10 XSLT20 / XSLT10 | 111 + 21 + 1 |
| corpus | satisfied="false" twins: schema_aware 22, backwards_compatibility 6, disabling_output_escaping 5, XSD_1.1 5, dynamic_evaluation 2, XML_1.1 2, streaming 1, XPath_3.1 1 | 44 |
| corpus | year_component_values for a processor without them: above 9999 7, negative 6, zero 2 | 15 |
| corpus | an implementation-defined choice this engine makes the other way: package_version_resolution lowest_version 4, default_html_version 4 2 | 6 |
| engine | "requires assertions disabled (not implemented)" (assert-007) | 1 |
| engine | "requires document() failures ignored (not implemented)" (error-FODC0002a-ignore) | 1 |

The driver's `*unsupported-features*` holds only "fn-transform-XSLT".
namespace_axis, disabling_output_escaping and XML_1.1, which the
2026-10-06 notes recorded as skipped, run on this base.

## 3. The 4.0 corpora

**What can run them today.** No gate list holds either corpus
(`tools/verify-everything.lisp`, `+required-corpora+`'s docstring). No
driver file was edited. Both drivers were pointed at the 4.0 catalogues
by switches bound in the scratch scripts:

- **QT4** (`scripts/gr3-qt4.lisp`, 8,192 MB heap): the QT3 driver with
  - `*qt3-base-path*` set to the qt4tests cache;
  - `*qt3-xqueryx-root*` set to an empty directory, since QT4 ships no
    XQueryX and every XQuery case therefore takes the reader;
  - `+engine-xpath-version+` and `+engine-xquery-version+` set to 40;
  - `*qt3-run-xquery-band*` T;
  - a 120 s timeout per set.
- **XSLT 4.0** (`scripts/gr2-xslt.sh 40 …`, 24,576 MB heap, images for
  sets 1–228 and 229–250): the XSLT 3.0 driver with `*xslt30-root*` set
  to the xslt40-test cache and `+engine-xslt-version+` set to 40.
- **The engine's 4.0 switch** is `ck:*language-version*`, bound to `:4.0`
  in both runs. It is the opt-in `ck:language-version-for` describes. It
  makes the F&O-4.0-only functions visible (`env-resolve-function`,
  `fn-40-only-symbols`), and it selects the two 4.0 rules
  `ck:*implemented-40-rules*` lists: XPath 4.0 §4.11.1 exact value
  comparison and XPath 4.0 §4.11.2 untypedAtomic against a numeric. The
  XPath 4.0 relabeling rule (`%relabel-candidate-p`, XPath 4.0 §3.4.2)
  also reads it. A stylesheet's `version="4.0"` does not select 4.0; it
  keeps XSLT's forwards-compatible meaning.

**Draft versions.**
- The qt4tests checkout is commit `c459fa05`, dated 2026-08-19. Its
  catalogue says only `version="4.0"`.
- The xslt40-test checkout is `6e8fd81c`, dated 2026-08-05.
- specs/ holds the QT4CG Editor's Drafts of **15 September 2026**,
  retrieved 2026-09-20 (the `{xml-fix}` header of `specs/xpath-40.xml`).

The corpus is about a month older than the drafts, and the mismatch
shows. 46 QT4 cases call fn: functions the tracked F&O 4.0 does not
declare: fn:dateTime-record 17, fn:put 15, fn:function-identity 11 (8
prefixed, 3 unprefixed),
fn:sort-key-record 1, fn:validation-result-record 1,
fn:array-sort-key-record 1. Each is a cause of its own.

### 3.1 QT4: per family

Two runs. **A**, the driver as it is: 29,561 pass, 7,277 fail, 7,935
skip, 13 not run. **B** is the same, plus the set's own spec dependency.

Why B: the driver reads only FEATURE dependencies at set level (a
2026-10-07 choice for QT3). QT4 states XQ-only specs at set level and
ships no XQueryX, so in A, 6,643 cases of XQuery-only sets went down the
XPath route and were skipped as parse errors. The reader reads 2,575 of
those.

B binds `qt3-set-feature-dependencies` (encapsulated) to also return the
set's spec dependencies: 31,721 pass, 8,377 fail, 4,675 skip, 13 not run.
Per family, run B:

| family | sets | cases | pass | fail | skip | not run |
|---|---|---|---|---|---|---|
| fn | 236 | 16,382 | 11,179 | 3,360 | 1,843 | 0 |
| prod | 131 | 14,294 | 11,950 | 837 | 1,507 | 0 |
| op | 85 | 4,692 | 4,314 | 166 | 212 | 0 |
| misc | 15 | 3,026 | 842 | 1,662 | 522 | 0 |
| app | 21 | 2,983 | 2,211 | 409 | 350 | 13 (CatalogCheck timed out) |
| upd (XQuery Update) | 40 | 815 | 5 | 783 | 27 | 0 |
| bin (EXPath Binary) | 31 | 646 | 0 | 643 | 3 | 0 |
| array | 31 | 494 | 315 | 97 | 82 | 0 |
| ser | 7 | 463 | 310 | 96 | 57 | 0 |
| map | 15 | 347 | 233 | 65 | 49 | 0 |
| file (EXPath File) | 1 | 250 | 0 | 237 | 13 | 0 |
| xs | 14 | 213 | 184 | 20 | 9 | 0 |
| math | 18 | 181 | 178 | 2 | 1 | 0 |

Skips in run B by owner:

| owner | cases | what they are |
|---|---|---|
| engine | 3,485 | 3,031 parse-refused by both front ends (classified as syntax in section 3.3), and the features the engine lacks: XML 1.1 309, staticTyping 104, namespace-axis 36, FULLY-NORMALIZED 2, memory limit 2 |
| driver | 366 | 352 cases the reader reads but the driver does not route to it (not marked XQuery-only), 13 unevaluable assertions, 1 more |
| corpus | 824 | 3.x-only cases and twins |

Per-set figures are in `tsv/qt4-b-cases.tsv` and `tsv/qt4-cases.tsv`.

### 3.2 XSLT 4.0

**13,793 cases, 11,824 pass, 660 fail, 1,309 skip.**

Skips:
- **corpus 1,289**: the XSLT 2.0 set, 987; XSLT 2.0-only 111; XSLT
  3.0-only 55; XSLT 2.0/3.0 49; the twins and implementation-defined
  choices as in section 2.3.
- **engine 20**: "unimplemented: xsl:select is not implemented yet" 18,
  plus the two processor options.

Failures by kind:

| kind | cases |
|---|---|
| runs, wrong answer | 273 |
| XPath 4.0 syntax (in expressions and patterns) | 119 |
| new XSLT 4.0 elements (xsl:array 23, xsl:record 16, xsl:note 12, xsl:switch 8, xsl:select 7, xsl:array-member 2) | 68 |
| F&O 4.0 functions | 57 |
| new attributes and values (optional xsl:function parameters 28, xsl:map/@duplicates 7, xsl:mode/@on-no-match values 6, …) | 49 |
| missing 4.0 refusals | 33 |
| extension instruction without fallback | 27 |
| 4.0 regex syntax | 26 |
| XTSE0280 under fixed-namespaces | 8 |

### 3.3 Failures and skips by the 4.0 feature they need

**Method.** `scripts/gr3_features.py` classifies each non-passing QT4
case in run B by the first rule that applies:
1. a failure message naming an unknown function;
2. a call, in the query text, to an F&O 4.0 function the engine does not
   resolve under `:4.0`;
3. a front-end refusal, attributed to a syntax construct by a pattern
   over the query text. This is a heuristic: the first matching pattern
   wins, and the rest are counted as "syntax: other";
4. the version declaration;
5. a regex compile error;
6. otherwise, "runs, wrong answer" by set.

Each case's full text, and both front ends' refusals under `:4.0`, are
in `raw/qt4-queries-full.tsv`. The engine's answer for every F&O 4.0
signature is in `raw/qt4-fn40.tsv`.

The 13,065 non-passing QT4 cases (run B) by kind:

| kind | cases |
|---|---|
| F&O 4.0 function not defined | 5,689 |
| 4.0 syntax refused (including XQuery Update, 754) | 3,691 |
| not a 4.0 feature: version and feature skips | 1,293 |
| runs, wrong answer: a changed 3.1 behaviour or a new function's semantics | 1,214 |
| not in F&O 4.0: EXPath bin:/file: and draft-renamed fn: names | 923 |
| a 3.1 function whose 4.0 arity or signature is refused | 242 |
| not run (app/CatalogCheck timed out) | 13 |

The tables follow, generated from the TSVs by `scripts/gr3_tables.py`.

#### QT4 syntax the readers refuse (heuristic construct, first match)

|  construct | cases | e.g.  |
|---|---|---|
|  XQuery Update Facility (insert/delete/replace/rename/copy-modify) | 754 | JSONiq-1.1.5, variable-declaration-001  |
|  syntax: other | 661 | compare-boolean-05, compare-double-12  |
|  keyword argument name := value | 594 | collation-key-401, collation-key-402  |
|  map constructor without the map keyword | 498 | deep-equal-40-map-order-001, deep-equal-40-map-order-002  |
|  mapping arrow =!> | 159 | fn-round-401, fn-round-402  |
|  inline function with keyword fn(...) | 140 | deep-equal-40-items-equal-001, deep-equal-40-items-equal-002  |
|  xquery version "4.0" declaration refused (XQST0031) | 113 | named-function-ref-reserved-function-names-019, subtyping-001  |
|  record type / declare record | 112 | fn-dateTime-record-dateTime-with-timezone-using-keywords, fn-dateTime-record-dateTime-sans-timezone-using-keywords  |
|  focus function fn { } / function { } | 97 | deep-equal-40-functions-005, deep-equal-40-functions-006  |
|  for member / for key / for value | 97 | for-map-key-001, for-map-key-002  |
|  string template `...{}...` | 72 | compare-gYear-05, compare-gYearMonth-05  |
|  QName literal #name | 71 | compare-QName-01, compare-QName-02  |
|  pipeline -> / thin arrow | 62 | fn-base-uri-44, fn-document-uri-38  |
|  enum type | 58 | JAxes-324, union-type-011  |
|  hex / binary / underscored numeric literal | 41 | compare-integer-04, compare-integer-05  |
|  named item type (declare type / type(...)) | 41 | itemTypeDecl-001, itemTypeDecl-002  |
|  choice item type ( A \| B ) / union type | 37 | union-type-003, union-type-004  |
|  multiplication × / division ÷ | 30 | divide-dayTimeDuration-401, divide-dayTimeDuration-402  |
|  method call =?> | 13 | method-001, method-002  |
|  try ... finally | 12 | try-finally-001, try-finally-002  |
|  otherwise | 11 | fn-transform-401, fn-transform-402  |
|  lookup with expression / other ? form | 7 | Lookup-025, Lookup-046  |
|  while clause | 7 | WhileExpr008, WhileExpr022  |
|  braced if / braced switch / braced typeswitch | 3 | switch-405, switch-406  |
|  deep lookup ?? | 1 | parse-xml-438  |

#### QT4 functions defined in 3.1 whose 4.0 arity or signature is refused

|  function | cases | e.g.  |
|---|---|---|
|  fn:round | 25 | fn-round-490, fn-round-491  |
|  xs:untypedAtomic | 22 | K-SeqExprCast-411a, focus-constructor-87  |
|  xs:string | 22 | K-SeqExprCast-425a, focus-constructor-75  |
|  fn:concat | 13 | K4-concat-01, K4-concat-02  |
|  xs:nonPositiveInteger | 11 | focus-constructor-1, focus-constructor-13  |
|  xs:language | 9 | focus-constructor-117, focus-constructor-118  |
|  array:get | 8 | array-get-400, array-get-401  |
|  xs:nonNegativeInteger | 7 | focus-constructor-7, focus-constructor-19  |
|  xs:unsignedLong | 7 | focus-constructor-8, focus-constructor-20  |
|  xs:unsignedInt | 7 | focus-constructor-9, focus-constructor-21  |
|  xs:unsignedByte | 7 | focus-constructor-10, focus-constructor-23  |
|  xs:unsignedShort | 7 | focus-constructor-11, focus-constructor-22  |
|  xs:hexBinary | 6 | xs-hexBinary-401, xs-hexBinary-402  |
|  xs:positiveInteger | 6 | focus-constructor-12, focus-constructor-24  |
|  map:get | 5 | map-get-400, map-get-401  |
|  xs:boolean | 5 | K-SeqExprCast-1209a, focus-constructor-141  |
|  xs:long | 5 | focus-constructor-3, focus-constructor-15  |
|  xs:int | 5 | focus-constructor-4, focus-constructor-16  |
|  xs:short | 5 | focus-constructor-5, focus-constructor-17  |
|  xs:byte | 5 | focus-constructor-6, focus-constructor-18  |
|  xs:anyURI | 4 | xs-anyURI-401, K-SeqExprCast-1365a  |
|  xs:base64Binary | 4 | xs-base64Binary-401, K-SeqExprCast-1261a  |
|  xs:negativeInteger | 4 | focus-constructor-2, focus-constructor-14  |
|  xs:double | 3 | xs-double-401, xs-double-402  |
|  xs:time | 3 | K-SeqExprCast-845a, focus-constructor-128  |
|  xs:gYearMonth | 3 | K-SeqExprCast-949a, focus-constructor-133  |
|  xs:gYear | 3 | K-SeqExprCast-1001a, focus-constructor-131  |
|  xs:gMonthDay | 3 | K-SeqExprCast-1053a, focus-constructor-137  |
|  xs:gDay | 3 | K-SeqExprCast-1105a, focus-constructor-139  |
|  xs:gMonth | 3 | K-SeqExprCast-1157a, focus-constructor-135  |
|  fn:doc | 2 | fn-doc-2a, fn-doc-40-001  |
|  fn:doc-available | 2 | fn-doc-available-1a, fn-doc-available-40-001  |
|  xs:error | 2 | xs-error-001a, xs-error-002a  |
|  xs:float | 2 | xs-float-401, K-SeqExprCast-437a  |
|  xs:date | 2 | K-SeqExprCast-897a, focus-constructor-130  |
|  fn:format-date | 1 | format-date-inpt-er4a  |
|  fn:format-dateTime | 1 | format-dateTime-inpt-er4a  |
|  fn:format-time | 1 | format-time-inpt-er4a  |
|  xs:decimal | 1 | K-SeqExprCast-533a  |
|  xs:integer | 1 | K-SeqExprCast-585a  |
|  xs:duration | 1 | K-SeqExprCast-637a  |
|  xs:yearMonthDuration | 1 | K-SeqExprCast-689a  |
|  xs:dayTimeDuration | 1 | K-SeqExprCast-741a  |
|  xs:dateTime | 1 | K-SeqExprCast-793a  |
|  xs:QName | 1 | K-SeqExprCast-1417a  |
|  xs:Name | 1 | focus-constructor-73  |
|  xs:normalizedString | 1 | focus-constructor-74  |

#### QT4 cases that run and answer wrongly, by set (largest 25)

|  set | cases | e.g.  |
|---|---|---|
|  4.0 regex syntax (FORX0002 on a 4.0 pattern) | 121 | analyzeString-032, analyzeString-033  |
|  fn/compare.xml | 117 | compare-011a, compare-402  |
|  fn/deep-equal.xml | 58 | K-SeqDeepEqualFunc-24a, K2-SeqDeepEqualFunc-20a  |
|  app/fo-spec-examples.xml | 55 | fo-test-fn-format-integer-011, fo-test-fn-format-integer-012  |
|  prod/PathExpr.J.xml | 43 | PathExpr-J-001, PathExpr-J-002  |
|  op/duration-equal.xml | 32 | K-DurationEQ-11a, K-DurationEQ-12a  |
|  fn/transform.xml | 30 | fn-transform-18, fn-transform-19  |
|  fn/replace.xml | 29 | fn-replace-6a, cbcl-fn-replace-002a  |
|  fn/serialize.xml | 21 | serialize-xml-107-40, serialize-xml-120-40  |
|  fn/min.xml | 21 | K-SeqMINFunc-14a, K-SeqMINFunc-18a  |
|  prod/ValueComp.xml | 20 | value-comp-duration-001, value-comp-duration-002  |
|  prod/GeneralComp.gt.xml | 20 | general-comp-duration-001, general-comp-duration-002  |
|  ser/method-xml.xml | 19 | K2-Serialization-15, Serialization-xml-05  |
|  fn/max.xml | 19 | K-SeqMAXFunc-14a, K-SeqMAXFunc-18a  |
|  ser/method-csv.xml | 18 | Serialization-csv-1, Serialization-csv-7  |
|  fn/xml-to-json.xml | 15 | xml-to-json-060a, xml-to-json-065  |
|  prod/Predicate.xml | 14 | predicate-400, predicate-401  |
|  fn/timezone-from-dateTime.xml | 14 | fn-timezone-from-dateTime-40-01, fn-timezone-from-dateTime-40-02  |
|  fn/format-integer.xml | 14 | format-integer-40-001, format-integer-40-002  |
|  ser/method-html.xml | 13 | Serialization-html-5, Serialization-html-6  |
|  prod/FunctionDecl.xml | 13 | function-declaration-023a, function-declaration-025a  |
|  prod/FunctionCall.xml | 12 | FunctionCall-030a, FunctionCall-030b  |
|  prod/AxisStep.following-sibling-or-self.xml | 12 | following-sibling-or-self-3, following-sibling-or-self-4  |
|  op/dayTimeDuration-greater-than.xml | 12 | cbcl-value-greater-equal-002a, cbcl-value-greater-equal-004a  |
|  ser/method-adaptive.xml | 11 | Serialization-adaptive-02a, Serialization-adaptive-19a  |
(157 labels, 1214 cases in all.)

#### QT4 calls to functions F&O 4.0 does not declare

|  prefix | cases | functions  |
|---|---|---|
|  bin | 642 | bin:decode-string (79), bin:to-octets (60), bin:infer-encoding (37), bin:unpack-unsigned-integer (37), bin:unpack-integer (34), bin:pack-integer (26), bin:unpack-double (25), bin:unpack-float (25), bin:hex (21), bin:shift (21), bin:rotate (20), bin:bin (19), bin:octal (18), bin:pack-double (18), bin:insert-before (16), bin:is-bit-set (16), bin:pack-float (16), bin:set-bits (16), bin:part (15), bin:encode-string (14), bin:find (13), bin:pad-left (12), bin:pad-right (12), bin:xor (12), bin:and (11), bin:or (11), bin:count-bits-set (10), bin:join (9), bin:from-octets (9), bin:length (5), bin:not (5)  |
|  file | 233 | file:delete (113), file:exists (17), file:write-text (13), file:write (8), file:write-text-lines (8), file:is-dir (7), file:is-file (6), file:append-text (6), file:read-text-lines (5), file:name (5), file:path-to-native (5), file:append-text-lines (3), file:create-temp-dir (3), file:write-binary (3), file:parent (3), file:read-text (3), file:is-absolute (2), file:size (2), file:append-binary (2), file:create-temp-file (2), file:list (2), file:list-roots (2), file:path-to-uri (2), file:path-separator (2), file:last-modified (1), file:append (1), file:create-dir (1), file:resolve-path (1), file:dir-separator (1), file:line-separator (1), file:temp-dir (1), file:base-dir (1), file:current-dir (1)  |
|  fn | 43 | fn:dateTime-record (17), fn:put (15), fn:function-identity (8), fn:sort-key-record (1), fn:validation-result-record (1), fn:array-sort-key-record (1)  |
|  (no prefix) | 4 | function-identity (3), record (1)  |
|  s | 1 | s:gYearMonth (1)  |

#### Every F&O 4.0 fn:/map:/array:/math: function that does not resolve under :4.0, with the catalogue cases whose query calls it

Calls = cases whose query text calls it by name or reference; not passing = of those, the cases that did not pass in run B. declared and unresolved: 81  called by the catalogue: 80; never called: fn:median.

|  function | calls | not passing | \| function | calls | not passing  |
|---|---|---|---|---|---|---|
|  fn:parse-html | 1398 | 1398 | \| fn:pad-string | 33 | 33  |
|  fn:graphemes | 1197 | 1197 | \| fn:characters | 32 | 32  |
|  fn:char | 254 | 254 | \| fn:partition | 32 | 32  |
|  fn:jtree | 172 | 170 | \| fn:seconds | 30 | 28  |
|  fn:element-to-map | 171 | 171 | \| fn:sort-with | 30 | 30  |
|  fn:map-to-element | 164 | 164 | \| array:sort-with | 30 | 30  |
|  fn:duplicate-values | 135 | 133 | \| fn:element-to-map-plan | 29 | 29  |
|  fn:jvalue | 128 | 127 | \| fn:divide-decimals | 28 | 28  |
|  fn:parse-uri | 104 | 104 | \| fn:function-annotations | 28 | 24  |
|  fn:collation | 103 | 102 | \| fn:take-while | 28 | 28  |
|  fn:build-dateTime | 100 | 98 | \| array:index-where | 28 | 28  |
|  fn:parse-csv | 100 | 100 | \| fn:do-until | 26 | 26  |
|  fn:subsequence-where | 95 | 95 | \| fn:index-where | 26 | 26  |
|  fn:op | 93 | 92 | \| fn:parts-of-dateTime | 25 | 23  |
|  map:build | 82 | 81 | \| fn:unparsed-binary | 25 | 21  |
|  fn:csv-to-xml | 81 | 81 | \| fn:siblings | 22 | 22  |
|  fn:csv-to-arrays | 79 | 79 | \| map:filter | 22 | 22  |
|  fn:sort-by | 72 | 72 | \| fn:schema-type | 21 | 21  |
|  fn:xsd-validator | 72 | 72 | \| fn:unix-dateTime | 20 | 20  |
|  fn:hash | 69 | 69 | \| fn:atomic-type-annotation | 19 | 19  |
|  array:sort-by | 59 | 59 | \| fn:in-scope-namespaces | 19 | 18  |
|  fn:matching-segments | 53 | 53 | \| fn:jposition | 19 | 19  |
|  fn:atomic-equal | 52 | 52 | \| fn:partial-apply | 19 | 19  |
|  fn:type-of | 51 | 51 | \| array:index-of | 18 | 18  |
|  fn:every | 50 | 49 | \| fn:invisible-xml | 16 | 16  |
|  fn:build-uri | 50 | 50 | \| array:build | 15 | 15  |
|  fn:jkey | 48 | 46 | \| fn:scan | 15 | 15  |
|  fn:parse-integer | 47 | 47 | \| fn:node-type-annotation | 14 | 14  |
|  fn:ends-with-subsequence | 46 | 46 | \| fn:expanded-QName | 13 | 13  |
|  fn:all-equal | 45 | 45 | \| fn:civil-timezone | 12 | 12  |
|  fn:contains-subsequence | 45 | 45 | \| fn:distinct-ordered-nodes | 12 | 12  |
|  fn:all-different | 44 | 44 | \| fn:transitive-closure | 12 | 12  |
|  fn:starts-with-subsequence | 44 | 44 | \| array:of-members | 12 | 12  |
|  fn:some | 43 | 42 | \| array:members | 12 | 12  |
|  fn:parse-QName | 41 | 41 | \| fn:collation-available | 11 | 11  |
|  fn:highest | 41 | 41 | \| fn:html-doc | 11 | 11  |
|  fn:lowest | 40 | 40 | \| fn:csv-doc | 7 | 7  |
|  fn:regex | 35 | 35 | \| fn:message | 5 | 5  |
|  fn:decode-from-uri | 34 | 34 | \| fn:system-properties | 4 | 4  |
|  fn:while-do | 34 | 34 | \| fn:location | 1 | 1  |

#### XSLT 4.0 failures by the feature their message names (every label with 4 or more cases)

|  feature | cases | e.g.  |
|---|---|---|
|  XPath 4.0 syntax (parser stops at :LBRACE) | 30 | match-407, match-408  |
|  runs, wrong answer: set priority | 29 | priority-010, priority-012  |
|  xsl:function optional parameters (xsl:param/@required="no") | 28 | function-40-001, function-40-002  |
|  4.0 SequenceType syntax in as= (record/enum/union/choice) | 28 | record-001, record-002  |
|  extension instruction without fallback | 27 | call-template-ext-0108, call-template-ext-0109  |
|  F&O 4.0 function distinct-ordered-nodes | 25 | sf-distinct-ordered-nodes-002, sf-distinct-ordered-nodes-010  |
|  new XSLT element xsl:array | 23 | variable-4903, array-002  |
|  4.0 regex syntax (FORX0002 on a 4.0 pattern) | 22 | analyze-string-405, analyze-string-406  |
|  runs, wrong answer: set record | 18 | record-010, record-011  |
|  new XSLT element xsl:record | 16 | xsl-record-001, xsl-record-002  |
|  runs, wrong answer: set next-match | 14 | next-match-021a, next-match-023a  |
|  runs, wrong answer: set text | 14 | text-001, text-002  |
|  new XSLT element xsl:note | 12 | note-002, note-003  |
|  XPath 4.0 syntax (parser stops at :NCNAME) | 11 | shadow-010, expression-0202  |
|  XPath 4.0 syntax (parser stops at :HASH) | 11 | accumulator-101, accumulator-102  |
|  runs, wrong answer: set merge | 11 | merge-001a, merge-021  |
|  runs, wrong answer: set si-if | 10 | si-if-001, si-if-002  |
|  runs, wrong answer: set type-alias | 10 | type-alias-006, type-alias-008  |
|  XPath 4.0 syntax (parser stops at :LPAREN) | 9 | snapshot-0401, snapshot-0402  |
|  XTSE0280: prefix not bound (4.0 fixed-namespaces / default namespaces) | 8 | fixed-namespaces-001, fixed-namespaces-005  |
|  runs, wrong answer: set output | 8 | output-0731, output-0733  |
|  runs, wrong answer: set snapshot | 8 | snapshot-0301, snapshot-0302  |
|  new XSLT element xsl:switch | 8 | iterate-401, iterate-402  |
|  runs, wrong answer: set capture | 7 | capture-201, capture-202  |
|  XPath 4.0 syntax in a pattern (parser stops at :LBRACE) | 7 | match-410, match-411  |
|  new XSLT element xsl:select | 7 | function-40-018, function-40-019  |
|  F&O 4.0 function array:members | 7 | array-020, array-021  |
|  runs, wrong answer: set value-of | 7 | value-of-009, value-of-010  |
|  new attribute xsl:map/@duplicates | 7 | maps-402, maps-403  |
|  XPath 4.0 syntax in a pattern (parser stops at :LPAREN) | 6 | match-401, match-402  |
|  new attribute value xsl:mode/@on-no-match | 6 | mode-4002, mode-4003  |
|  runs, wrong answer: set import-schema | 6 | import-schema-077, import-schema-167  |
|  runs, wrong answer: set package-location | 6 | package-location-001, package-location-002  |
|  runs, wrong answer: set format-number | 6 | format-number-071, format-number-401  |
|  runs, wrong answer: set for-each-group | 6 | for-each-group-078b, for-each-group-090a  |
|  runs, wrong answer: set sx-GeneralComp-eq | 6 | sx-gc-eq-016, sx-gc-eq-020  |
|  missing refusal XPTY0004 (a 4.0 static/dynamic rule) | 5 | mode-4007, mode-4013  |
|  runs, wrong answer: set embedded-stylesheet | 5 | simplified-401, simplified-402  |
|  runs, wrong answer: set mode.enclosing | 4 | enclosing-001, enclosing-002  |
|  runs, wrong answer: set xml-to-json | 4 | xml-to-json-D202-40, xml-to-json-D203-40  |
|  runs, wrong answer: set analyze-string | 4 | analyze-string-101, analyze-string-401  |
|  runs, wrong answer: set choose | 4 | choose-4001, choose-4002  |
|  missing refusal XTSE0010 (a 4.0 static/dynamic rule) | 4 | choose-4004, choose-4502  |
|  F&O 4.0 function jvalue | 4 | for-each-map-002, maps-117  |
|  F&O 4.0 function current-merge-key-array | 4 | merge-202, merge-203  |
|  runs, wrong answer: set result-document | 4 | result-document-1412, result-document-1413  |
|  runs, wrong answer: set regex | 4 | regex-043a, regex-044a  |
|  XPath 4.0 syntax in a pattern (parser stops at :NS-NAME) | 4 | wildcard-type-003, wildcard-type-004  |
(146 further cases under 92 labels of 1–3 cases each; all 660 in tsv/xslt40-features.tsv.)

## 4. The other corpora and the conformance-like suites

**How they were run.**
- `scripts/gr4-other.lisp` calls each suite exactly as
  `tools/verify-everything.lisp` does, each in its own handler.
- `scripts/gr4-speedo-xspec.lisp` runs `(xt-speedo:run :without-saxon t
  :runs 1 :timeout 60)`. The figures are outcomes, not timings.
- `scripts/gr4-xspec.lisp` loads `test/xspec-driver.lisp` by path; no
  system holds it.

| corpus / suite | what it is | how it is run | outcome | gate |
|---|---|---|---|---|
| rdf-tests RDF/XML 1.1 | W3C rdf11/rdf-xml manifest | `rdf-suite:run-rdfxml-suite` | 166 pass, 0 fail | yes (rdfxml-conformance) |
| rdf-tests Turtle 1.1 | rdf11/rdf-turtle | `run-turtle-suite` | 313 pass, 0 fail | yes |
| rdf-tests N-Triples 1.1 | rdf11/rdf-n-triples | `run-ntriples-suite` | 70 pass, 0 fail | yes |
| rdf-tests SPARQL, curated | 11 named DAWG tests | `sparql-dawg:run-curated` | 11 pass | yes (sparql-dawg-curated) |
| rdf-tests SPARQL, manifests | 69 DAWG manifests (SPARQL 1.0, 1.1, 1.2) | `sparql-dawg:run-manifest-ceilings` | 1,202 tests: 940 pass, 210 fail, 52 error. Every manifest is exactly at its ceiling (69/0); the per-manifest table is `tsv/other-sparql-manifests.tsv`. The largest: sparql12 syntax-triple-terms-positive 92 of 95, eval-triple-terms 37 of 37 (errors), sparql11 entailment 32 of 70, sparql10 syntax-sparql3 21 of 51, sparql11 syntax-query 19 of 92. | yes, by manifest ceiling |
| rdf-tests, not read by any suite | rdf11: rdf-n-quads (87 mf:action), rdf-trig (356), rdf-mt (51 + 14). rdf12: every manifest, n-quads, n-triples, trig, turtle, rdf-xml, semantics (318 mf:action in all). SPARQL 1.1: protocol (34), http-rdf-update, service-description. SPARQL 1.2: syntax (2). | — | not run | no |
| XT-Speedo | 130 XSLT transformations, one assertion each | `tools/xt-speedo.lisp`, ours only | 105 success, 3 wrong answer (map-wordmap4-1, -4-4, -5-1), 22 failure. Of the 22: 15 are XPST0003 on `:=` (XPath 4.0 keyword-argument syntax, the map-* cases), 2 XTMM9000 "Input has not been validated!", 2 XTSE0010 on xsl:iterate, 2 XTDE3365, 1 FOUT1170. | no |
| XSpec | 820 `.xspec` files | `parse-xspec-file`: the driver is a parser only, and no runner exists | 820 parse, 3,485 scenarios, 154 pending | no |
| xsd suite | the project's XSD unit suite | `xsd-test:run-xsd-tests` | 708 pass, 0 fail | yes (xsd-test) |
| RELAX NG | jing-trang spectest / compacttest | `relaxng-spectest:run`, `relaxng-compacttest:run` | 965 / 0, 87 / 0 | yes |
| Schematron | the conformance cases, the 2025 cases, the edition deltas | `schematron-conformance:run` (two directories), `schematron-editions:check` | 48 / 0, 31 / 0, 43 / 0 | yes |
| regex | — | the conformance cases live with the engine: QT3 fn/matches.re (1,006 run, gated, 3 skip) and its sibling sets in section 1, and XSLT 3.0 regex, regex-syntax and regex-classes in section 2. heddle's own suite (`heddle-tests:run`, run read-only) is unit-level. | heddle: 339 pass, 0 fail | QT3/XSLT sets: yes; heddle: its own |

## 5. Decisions waiting on David

Each entry gives the question, the cases it blocks, the options with what
each changes, and where the fuller discussion is. The list starts from
the brief's and adds what section 1–section 4 surfaced. The status column is this
run's measurement.

| # | question | cases blocked (status on this base) | options and what each changes | fuller discussion |
|---|---|---|---|---|
| D1 | Serialization 3.1 §7.4.3: match suppress-indentation / cdata-section-elements names case-insensitively for the HTML method? Serialization-html-57 (MathML) asks for more than the Recommendation's matching rules. | ser/method-html Serialization-html-56, -57 (both fail, [xr]) | (a) case-insensitive matching for HTML-method names: -56 can pass; (b) also -57's MathML reading: goes beyond the REC; (c) leave both | test/qt3-driver.lisp; this report section 1.3 |
| D2 | The empty or stale corpus XQueryX conversions: route those cases to the text reader, or leave them? | ser/method-html: 15 [xq] cases serialize "" (-5 … -17, -43, -44); on the reader route 10 of the 15 pass and 5 fail (-5, -6, -9, -10, -11, section 1.3). AxisStep.ancestor-or-self K2-…-1, -2, -4 and ForClause ForExprType057 are booked; all four pass on the reader route. AxisStep K2-Axes-68, -70 (section 1.4). | (a) a per-case catalogue revision in `+reader-corpus-catalogue-revisions+` (the shape the driver already has) routes each named case to the reader: 4 bookings retire, method-html goes 47/17 → 57/7; (b) the driver prefers the reader wherever both exist: changes the reader-vs-translator differential's role; (c) leave them | `*qt3-xquery-band-booked*` comments; this report section 1.2 |
| D3 | Five named cases, each a reading of the spec: nscons-040; the gDay ordered facet (cbcl-cast-derived-001); xml-to-json-065 (which F&O version the case is for); the computed-constructor IR mark; the NameTest XPST0008 cases left by the static-phase work. | nscons-040, cbcl-cast-derived-001, xml-to-json-065: booked, failing. The IR mark: this report found no case or ledger entry naming it. The NameTest cases: none on this base (prod/NameTest has no failing and no booked case), so **that item is removed**. | each case: book as arbitrated (the booking's reason stands), or change the owner it names: XSD::PARSE-TEMPORAL-BOUND-LIKE for gDay, F&O 3.1 §17.5.4's schema for xml-to-json-065 | the booking comments in `*qt3-xquery-band-booked*` |
| D4 | xs:keyref is not enforced by the validator. | validate-constraints-3: fails when run (section 1.4), and is judged nowhere today (prod/ValidateExpr's XQuery cases are skips of the main pass) | (a) implement keyref (XSD 1.1 Part 1 §3.11.4 Identity-constraint Definition Validation Rules); (b) book it | the x86-64 Linux machine O-queue report (O2, class D) |
| D5 | A validated document as byte slices: NODE-CONTENT-OCTETS answers nothing for a piece node. | no corpus case: every piece-node octet call (QT3 12, XSLT 3.0 gate 18) is on fresh-buffer content | the four options in the narrative | narrative 2026-10-10-qt3-scaffold-sources (QS4) |
| D6 | The scaffold scanner's per-attribute allocation: the representation of an attribute entry. | no corpus case; a performance question | the narrative's levers | narratives 2026-10-10-scaffold-simd (SX0, SX4) and 2026-10-10-per-value-overhead |
| D7 | Claiming enumeration, ID and IDREF values on the validator's octet route. | no corpus case; measured reach small (0.36 µs + 96 B a value) | enumeration: members as octets in the facet compiler; ID/IDREF: an octet-keyed ID table | narrative 2026-10-10-per-value-overhead (PF5) |
| D8 | Features the engine lacks: claim them or keep skipping? | QT3: staticTyping 75, namespace axis 36, XML 1.1 33, FULLY-NORMALIZED 2, a default language other than the constant 1. QT4 run B: XML 1.1 309, staticTyping 104, namespace axis 36, FULLY-NORMALIZED 2. XSLT 3.0: none (namespace_axis was lifted 2026-10-06). | per feature: implement it, or keep it in `*qt3-unsupported-features*` (staticTyping, namespace-axis) or the dependency judgments | docs/static-typing-scope.md; QT3-UNMET-DEPENDENCY's docstring |
| D9 | Bind XPath 1.0 compatibility mode for a case whose dependency asks for it (a one-binding driver change, measured by Intel G3). | numberformat15, -38, -41, -42, generate-id-018: all fail on this base, XPath route, judged nowhere | (a) bind `eval:*xpath-1.0-compat*` per case: 5 fail → pass (Intel G3's measurement); (b) leave | Intel G-queue report, G3 |
| D10 | Import the F&O-namespace schemas for `import schema` (XQuery 3.1 §4.11 Schema Import). | none fails today; fn/analyze-string's XQ40+ case states the requirement | the x86-64 Linux machine's three options: import both and ignore hints; import both when no hint; leave | the x86-64 Linux machine O-queue report, O4 |
| D11 | An xsi:type whose prefix is not in scope: make XQuery's validate strict on the shared validator. | validateexpr-34, cbcl-validateexpr-17: fail when run (section 1.4); judged nowhere today | a host switch on the validator; or book | the x86-64 Linux machine O-queue report, O2 class C |
| D12 | Judge the XPath route of the 60 sets that are only booked. | 3,680 cases run and judged by nothing: 3,631 pass, 45 fail (section 1.1, section 1.3) | (a) add the clean sets to `*qt3-implemented-sets*` and book the 45 (the four ledgers are empty, so each would need a ledger entry or a fix); (b) leave them unjudged | this report section 1.1 |
| D13 | Run the 388 XQuery cases of gated sets that no list judges. | 251 + 136 + 1 driver skips: 372 pass, 16 fail when run (section 1.4) | (a) add those sets' bands, and let the reader route take a case the XPath parser refuses; (b) leave | Intel G4; this report section 1.4 |
| D14 | app/Demos and app/CatalogCheck: a per-case skip so the other 17 cases can be gated. | itunes and Catalog001 time out; the 17 others: 16 pass, 1 fail | (a) a per-case skip in the driver; (b) leave both sets ungated | Intel G0; this report section 1.5 |
| D15 | The 4.0 corpora: gate them, and read the set-level spec dependency for them. | QT4 run A against run B: 2,160 more passes when the set-level spec is read (section 3.1) | (a) a gate list for 4.0 sets that pass, under `:4.0`; (b) a driver switch that reads the set's spec dependency when the catalogue is QT4; (c) leave them ungated | this report section 3 |
| D16 | Tooling: the structure editor's whole-form replace drops a `#+` line above a defun, and cannot address an unnamed top-level `(setf …)` form, so workers fall back to text scripts. | — (not measured by this report) | fix the editors; or keep the text-script fallback | the queue brief; the x86-64 Linux machine O-queue process notes |
| D17 | The gate: the performance ratchet is skipped whenever a gate host is loaded; code-dom-lossless's clgrep cells do not run on this host; the sharded gate never runs its suites in one image, which is how three order dependences went unseen until a single-image census found them. | — (not measured by this report; the XSLT runs here were themselves split across images, section 2) | per item | the queue brief; the x86-64 Linux machine O1 report |

Decided, so not listed:
- merge-077 and docbook-001/-002 (the 2026-10-06 notes record David's
  calls).
- fn-doc-37: "normalise at parse", 2026-10-07; it passes on this base.
- remote_http: declined by the harness (Intel C3).

## 6. Leads: defects found, with their reproductions

| # | lead | reproduction | owner |
|---|---|---|---|
| L1 | `*qt3-implemented-sets*` lists map/keys.xml and xs/hexBinary.xml twice. The main pass runs both twice, and its run total counts 15 cases twice (21,820 against 21,805 distinct). | `(count "map/keys.xml" cl-xml-vocabularies/test::*qt3-implemented-sets* :test #'string=)` → 2; the same for "xs/hexBinary.xml" | test/qt3-driver.lisp |
| L2 | The XPath route of the 60 booked-only sets is judged by no suite. | `tsv/qt3-cases.tsv`, `judged` = "nowhere(xpath route of a booked-only set)": 3,680 rows | driver (D12) |
| L3 | A computed constructor whose content is a range writes the range's printed form. | `xq:evaluate-xquery "string(document { 1 to 5 })"` → "(1 to 5)". The same holds for `element e { 1 to 5 }` and for `let $s := 1 to 5 return string(document { $s })`; `document { (1, 2, 3) }` → "1 2 3". XQuery 3.1 §3.9.1.3 Content. Serialization-text-15's and K2-Serialization-15's bookings record a different cause. | src/xquery constructors |
| L4 | ForExprType057's booking says the engine keeps text nodes apart, but the case's own text passes on the reader route: the failure is the corpus conversion's. | `scripts/gr1-reader-route.lisp` → `+  ForExprType057 [xr]` | booking comment |
| L5 | fn:head, fn:tail and fn:reverse treat an array as a sequence. | `fn:head([1,2,3]) instance of array(*)` → false (due: true); `count(fn:tail([1,2,3]))` → 1 (due: 0); `array:size(fn:reverse([1,2,3]))` → 3, with the members reversed (due: the array unchanged) | src/fn sequence functions |
| L6 | math:log10 is computed as a quotient of logs. | `math:log10(1.0e3)` → 2.9999999999999996 (due: 3, F&O 3.1 §4.8.5) | src/fn math |
| L7 | The QT3 driver does not put an environment's `<collation default="true">` into effect. | fo-test-fn-compare-002 fails in the driver (got -1); `fn:compare('Strasse', 'Straße', 'http://www.w3.org/2013/collation/UCA?lang=de;strength=primary')` → 0, as the case expects | test/qt3-driver.lisp |
| L8 | castable does not atomize: a map answers false where FOTY0013 is due, and an array answers false where its one atomized member casts. | `map{} castable as xs:integer` → false; `[[], (), [[3, ()]]] castable as xs:integer` → false (due: true) | src/eval cast |
| L9 | 43 XSLT 3.0 ceilings sit above their measured failures, by 156 in all. A regression inside that slack is invisible. | section 2.1; `run-xslt30-ceilings` prints "tighten" lines | test/xslt30-driver.lisp |
| L10 | A case whose query is empty is skipped, not judged. | prod/Literal K-Literals-29 (`<test/>`, expects XPST0003) | test/qt3-driver.lisp |
| L11 | ser/method-html's 15 [xq] conversions serialize "". | `scripts/gr1-qt3.lisp` against `scripts/gr1-reader-route.lisp`: method-html 47/17 against 57/7 | corpus (D2) |
| L12 | Demos itunes and CatalogCheck Catalog001 do not finish, consing about 5.6 and 1.7 GB a second. | section 1.5 | engine (unprofiled) |
| L13 | QT4's XQuery-only sets state their spec at set level, which the driver does not read. | run A against run B (section 3.1) | driver (D15) |

## 7. The runs, their commands, and the gate they overlapped

Every run is `sh <remote-gate>/bin/play-worktree.sh
sbcl afl-gr --dynamic-space-size N --non-interactive --load SCRIPT`,
with the pinned environment in `scripts/env.sh`. The `isolation:` line
reported "this run wrote nothing to the primary cache or linked inputs"
for every run. No two corpus passes ran at once.

| run | script | heap MB | wall (AWST, 2026-10-10) | output |
|---|---|---|---|---|
| QT3 gate order + ungated | scripts/gr1-qt3.sh (gr1-qt3.lisp) | 3,072 | 20:38:33–20:38:57 | raw/qt3-main.log, qt3-booked.log, qt3-ungated.log, qt3-results.sexp |
| QT3 per-case analysis | scripts/gr1-analyse.lisp | 3,072 | after | tsv/qt3-cases.tsv, tsv/qt3-sets.tsv |
| QT3 app sets, one case at a time | scripts/gr1-app.lisp (GR_TIMEOUT=120) | 3,072 | 20:41:11–20:45:32 | tsv/qt3-app.tsv |
| QT3 reader route | scripts/gr1-reader-route.lisp | 3,072 | about 20:46 | raw/qt3-reader-route.log |
| QT3 band-off sets, band on | scripts/gr1-bandon.lisp | 3,072 | after 21:30 | raw/qt3-bandon.log |
| XSLT 3.0 survey | scripts/gr2-xslt.sh 30 1 60, 61 234, 215 222, 223 234 | 24,576 | 20:48:33–21:04 (four images in sequence) | raw/xslt30-survey.log; tsv/xslt30-*.tsv |
| QT4 run A | scripts/gr3-qt4.lisp (GR_FROM 1..100, 101..645) | 8,192 | 21:04:24–21:09:14 | raw/qt4-1.log, qt4-101.log; tsv/qt4-cases.tsv |
| XSLT 4.0 survey | scripts/gr2-xslt.sh 40 1 278, 229 250 | 24,576 | 21:09:20–21:22 (two images in sequence) | raw/xslt40-survey.log; tsv/xslt40-*.tsv |
| QT4 queries and refusals | scripts/gr3-queries.lisp | 4,096 | after 21:20 | raw/qt4-queries-full.tsv |
| QT4 run B | scripts/gr3-qt4.lisp (GR_SETSPEC=1) | 8,192 | 21:24:18–21:29:01 | raw/qt4-b-1.log; tsv/qt4-b-cases.tsv |
| QT4 / XSLT 4.0 features | scripts/gr3-analyse.lisp, gr3_features.py, gr3_xslt40.py, gr3_tables.py | — | after | tsv/qt4*-features.tsv, tsv/xslt40-features.tsv |
| other corpora | scripts/gr4-other.lisp; gr4-speedo-xspec.lisp; gr4-xspec.lisp | 4,096 / 12,288 / 4,096 | 21:32–21:36 | raw/gr4-*.out; tsv/other-*.tsv |
| lead probes, spec sentences | scripts/leads-probe.lisp; spec-probe*.lisp | 4,096 | after | raw/leads-probe.out, raw/spec-probe*.out |
| summary tables | scripts/summary.py, appendices.py | — | — | raw/summary.md, raw/appendices.md |

**Gate overlap.** A gate (play state `o-f3deb3d6`) ran on this host from
20:21:16 to 20:44:19. The QT3 gate-order run and most of the
app-set run overlapped it; they are outcome counts. Every later run
started after it ended.

## Appendix A — QT3, every catalogue set

Listing: `main` = `*qt3-implemented-sets*` (the gate's main pass), `+band` = also in `*qt3-xquery-band-sets*`, `+booked` / `booked` = in `*qt3-xquery-band-booked*` (judged by the booked suite, band on), `nowhere` = in no list. "unjudged" counts cases that RAN but that no gate suite judges (the XPath route of a set that is only booked; the one ungated set). Skips: d = driver, e = engine, c = corpus. Source: tsv/qt3-sets.tsv, tsv/qt3-app.tsv.

| set | listing | run | pass | fail | booked | skip d | skip e | skip c | unjudged |
|---|---|---|---|---|---|---|---|---|---|
| fn/abs.xml | main+band | 188 | 188 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/adjust-date-to-timezone.xml | main | 41 | 41 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/adjust-dateTime-to-timezone.xml | main | 48 | 48 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/adjust-time-to-timezone.xml | main | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/analyze-string.xml | main+booked | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/apply.xml | booked | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 14 |
| fn/available-environment-variables.xml | main+band | 11 | 11 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/avg.xml | main+band | 239 | 239 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/base-uri.xml | main+booked | 82 | 82 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/boolean.xml | main+band | 143 | 143 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/ceiling.xml | main+booked | 94 | 94 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/codepoint-equal.xml | main+band | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/codepoints-to-string.xml | main+band | 73 | 73 | 0 | 0 | 0 | 3 | 3 | 0 |
| fn/collation-key.xml | main | 28 | 28 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/collection.xml | main+booked | 31 | 31 | 0 | 0 | 0 | 0 | 2 | 0 |
| fn/compare.xml | main | 96 | 96 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/concat.xml | main | 96 | 96 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/contains.xml | main+band | 75 | 75 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/contains-token.xml | main+band | 43 | 43 | 0 | 0 | 0 | 2 | 0 | 0 |
| fn/count.xml | main+band | 316 | 316 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/current-date.xml | main | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/current-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/current-time.xml | main | 24 | 24 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/data.xml | booked | 63 | 63 | 0 | 0 | 0 | 1 | 1 | 53 |
| fn/dateTime.xml | main | 52 | 52 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/day-from-date.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/day-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/days-from-duration.xml | main | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/deep-equal.xml | main+booked | 263 | 263 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/default-collation.xml | main | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/default-language.xml | main | 5 | 5 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/distinct-values.xml | main+band | 105 | 105 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/doc.xml | booked | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 39 |
| fn/doc-available.xml | main | 16 | 16 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/document-uri.xml | main+booked | 53 | 53 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/element-with-id.xml | main | 5 | 5 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/empty.xml | main+band | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/encode-for-uri.xml | main | 29 | 29 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/ends-with.xml | main | 55 | 55 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/environment-variable.xml | main | 12 | 12 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/error.xml | main+band | 97 | 97 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/escape-html-uri.xml | main | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/exactly-one.xml | main+band | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/exists.xml | main+band | 58 | 58 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/false.xml | main | 25 | 25 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/filter.xml | main+band | 27 | 27 | 0 | 0 | 0 | 8 | 0 | 0 |
| fn/floor.xml | main | 88 | 88 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/fold-left.xml | main+band | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/fold-right.xml | main+band | 25 | 25 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/for-each.xml | main+band | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/for-each-pair.xml | main | 47 | 47 | 0 | 0 | 0 | 2 | 0 | 0 |
| fn/format-date.xml | main+band | 132 | 132 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/format-dateTime.xml | booked | 92 | 92 | 0 | 0 | 0 | 0 | 0 | 87 |
| fn/format-integer.xml | main | 77 | 77 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/format-number.xml | booked | 267 | 263 | 4 | 0 | 0 | 0 | 2 | 252 |
| fn/format-time.xml | main+band | 91 | 91 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/function-lookup.xml | booked | 669 | 669 | 0 | 0 | 0 | 2 | 3 | 661 |
| fn/function-arity.xml | main+band | 21 | 21 | 0 | 0 | 0 | 2 | 0 | 0 |
| fn/function-name.xml | main+band | 25 | 25 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/generate-id.xml | booked | 27 | 26 | 1 | 0 | 0 | 2 | 0 | 19 |
| fn/has-children.xml | main | 33 | 33 | 0 | 0 | 0 | 4 | 0 | 0 |
| fn/head.xml | main | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/hours-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/hours-from-duration.xml | main | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/hours-from-time.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/id.xml | main | 30 | 30 | 0 | 0 | 31 | 0 | 0 | 0 |
| fn/idref.xml | main+booked | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/implicit-timezone.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/innermost.xml | main+band | 51 | 51 | 0 | 0 | 0 | 8 | 0 | 0 |
| fn/index-of.xml | main | 53 | 53 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/insert-before.xml | main | 43 | 43 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/in-scope-prefixes.xml | main+booked | 58 | 58 | 0 | 0 | 0 | 4 | 0 | 0 |
| fn/iri-to-uri.xml | main+band | 47 | 47 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/json-doc.xml | main | 68 | 68 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/json-to-xml.xml | booked | 82 | 82 | 0 | 0 | 11 | 1 | 0 | 75 |
| fn/lang.xml | booked | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 38 |
| fn/last.xml | main+band | 69 | 69 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/load-xquery-module.xml | booked | 69 | 69 | 0 | 0 | 0 | 0 | 14 | 56 |
| fn/local-name.xml | booked | 59 | 59 | 0 | 0 | 0 | 1 | 0 | 40 |
| fn/local-name-from-QName.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/lower-case.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/max.xml | main+band | 208 | 208 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/matches.xml | main+band | 164 | 164 | 0 | 0 | 0 | 0 | 2 | 0 |
| fn/matches.re.xml | main+band | 1006 | 1006 | 0 | 0 | 0 | 0 | 3 | 0 |
| fn/min.xml | main+band | 207 | 207 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/minutes-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/minutes-from-duration.xml | main | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/minutes-from-time.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/month-from-date.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/months-from-duration.xml | main | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/month-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/name.xml | booked | 33 | 33 | 0 | 0 | 0 | 1 | 0 | 31 |
| fn/namespace-uri.xml | main+band | 33 | 33 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/namespace-uri-for-prefix.xml | main+band | 29 | 29 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/namespace-uri-from-QName.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 2 | 0 |
| fn/nilled.xml | main+band | 63 | 63 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/node-name.xml | main+booked | 43 | 43 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/normalize-space.xml | main | 39 | 39 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/normalize-unicode.xml | main | 43 | 43 | 0 | 0 | 0 | 2 | 3 | 0 |
| fn/not.xml | main+band | 83 | 83 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/number.xml | main | 66 | 66 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/one-or-more.xml | main+band | 56 | 56 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/outermost.xml | main+band | 51 | 51 | 0 | 0 | 0 | 8 | 0 | 0 |
| fn/parse-ietf-date.xml | main | 105 | 105 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/parse-json.xml | booked | 154 | 154 | 0 | 0 | 0 | 0 | 0 | 147 |
| fn/parse-xml.xml | main | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/parse-xml-fragment.xml | main | 25 | 25 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/path.xml | main+band | 17 | 17 | 0 | 0 | 0 | 3 | 0 | 0 |
| fn/position.xml | main | 67 | 67 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/prefix-from-QName.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/QName.xml | booked | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 25 |
| fn/random-number-generator.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/remove.xml | main | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/replace.xml | main+band | 91 | 91 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/resolve-QName.xml | main+band | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/resolve-uri.xml | booked | 39 | 39 | 0 | 0 | 0 | 0 | 0 | 38 |
| fn/reverse.xml | main+band | 70 | 70 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/root.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/round.xml | main | 262 | 262 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/round-half-to-even.xml | main | 128 | 128 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/seconds-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/seconds-from-duration.xml | main | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/seconds-from-time.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/serialize.xml | booked | 162 | 162 | 0 | 0 | 0 | 6 | 0 | 119 |
| fn/sort.xml | main+booked | 47 | 47 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/starts-with.xml | main | 64 | 64 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/static-base-uri.xml | main+band | 18 | 18 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/string.xml | main | 70 | 70 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/string-join.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 2 | 0 |
| fn/string-length.xml | main | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/string-to-codepoints.xml | main | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/subsequence.xml | main+band | 107 | 107 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/substring.xml | main | 48 | 48 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/substring-after.xml | main | 55 | 55 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/substring-before.xml | main | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/sum.xml | main | 222 | 222 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/tail.xml | main+band | 6 | 6 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/timezone-from-date.xml | main+band | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/timezone-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/timezone-from-time.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/tokenize.xml | main+band | 65 | 65 | 0 | 0 | 0 | 1 | 1 | 0 |
| fn/trace.xml | main | 29 | 29 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/transform.xml | booked | 120 | 93 | 26 | 1 | 1 | 0 | 3 | 118 |
| fn/translate.xml | main | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/true.xml | main | 25 | 25 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/unordered.xml | main+band | 43 | 43 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/unparsed-text.xml | main | 52 | 52 | 0 | 0 | 2 | 3 | 0 | 0 |
| fn/unparsed-text-available.xml | main | 51 | 51 | 0 | 0 | 0 | 3 | 0 | 0 |
| fn/unparsed-text-lines.xml | main | 52 | 52 | 0 | 0 | 0 | 3 | 0 | 0 |
| fn/upper-case.xml | main | 28 | 28 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/uri-collection.xml | main | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/xml-to-json.xml | main+booked | 141 | 140 | 0 | 1 | 0 | 3 | 0 | 0 |
| fn/year-from-date.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/years-from-duration.xml | main | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/year-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/zero-or-one.xml | main+band | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-acos.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-asin.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-atan.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-atan2.xml | main | 10 | 10 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-cos.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-exp.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-exp10.xml | main | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-log.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-log10.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-pi.xml | main | 5 | 5 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-pow.xml | main | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-sin.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-sqrt.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| math/math-tan.xml | main | 11 | 11 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/merge.xml | main | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/contains.xml | main | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/find.xml | main | 12 | 12 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/get.xml | main | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/entry.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/size.xml | main | 15 | 15 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/keys.xml | main | 14 | 14 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/put.xml | main | 19 | 19 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/remove.xml | main | 18 | 18 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/for-each.xml | main+band | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 0 |
| map/call.xml | main | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/append.xml | main | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/filter.xml | main | 12 | 12 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/flatten.xml | main+band | 10 | 10 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/fold-left.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/fold-right.xml | main | 10 | 10 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/for-each.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/for-each-pair.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/get.xml | main+band | 10 | 10 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/head.xml | main+band | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/insert-before.xml | main+band | 11 | 11 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/join.xml | main+band | 11 | 11 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/put.xml | main+band | 13 | 13 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/remove.xml | main+band | 16 | 16 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/reverse.xml | main | 4 | 4 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/size.xml | main | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/sort.xml | main+booked | 37 | 37 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/subarray.xml | main+band | 18 | 18 | 0 | 0 | 0 | 0 | 0 | 0 |
| array/tail.xml | main+band | 6 | 6 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/anyURI.xml | main+band | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/base64Binary.xml | main | 39 | 39 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/dateTimeStamp.xml | main | 6 | 6 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/double.xml | main | 3 | 3 | 0 | 0 | 0 | 0 | 2 | 0 |
| xs/error.xml | main+band | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/float.xml | main | 5 | 5 | 0 | 0 | 0 | 0 | 1 | 0 |
| xs/hexBinary.xml | main | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/normalizedString.xml | main+band | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/numeric.xml | main+band | 22 | 22 | 0 | 0 | 0 | 0 | 0 | 0 |
| xs/token.xml | main+band | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-dayTimeDurations.xml | main+band | 61 | 61 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-dayTimeDuration-to-date.xml | main+band | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-dayTimeDuration-to-dateTime.xml | main+band | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-dayTimeDuration-to-time.xml | main+band | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-yearMonthDurations.xml | main+band | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-yearMonthDuration-to-date.xml | main+band | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/add-yearMonthDuration-to-dateTime.xml | main+band | 29 | 29 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/anyURI-equal.xml | main | 22 | 22 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/anyURI-greater-than.xml | main | 10 | 10 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/anyURI-less-than.xml | main | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/bang.xml | main | 14 | 14 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/base64Binary-equal.xml | main+band | 30 | 30 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/base64Binary-less-than.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/base64Binary-greater-than.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/boolean-equal.xml | main+band | 57 | 57 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/boolean-greater-than.xml | main+band | 49 | 49 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/boolean-less-than.xml | main+band | 49 | 49 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/concat.xml | main | 92 | 92 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/concatenate.xml | main | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/date-equal.xml | main+band | 47 | 47 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/date-greater-than.xml | main+band | 48 | 48 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/date-less-than.xml | main+band | 48 | 48 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/dateTime-equal.xml | main+band | 73 | 73 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/dateTime-greater-than.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/dateTime-less-than.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/dayTimeDuration-greater-than.xml | main+band | 58 | 58 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/dayTimeDuration-less-than.xml | main+band | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/divide-dayTimeDuration.xml | main+band | 55 | 55 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/divide-dayTimeDuration-by-dayTimeDuration.xml | main | 25 | 25 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/divide-yearMonthDuration.xml | main+band | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/divide-yearMonthDuration-by-yearMonthDuration.xml | main | 23 | 23 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/duration-equal.xml | main+band | 158 | 158 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/except.xml | main+band | 72 | 72 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gDay-equal.xml | booked | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 45 |
| op/gMonth-equal.xml | main+band | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gMonthDay-equal.xml | booked | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 45 |
| op/gYear-equal.xml | main+band | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gYearMonth-equal.xml | main+band | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/hexBinary-equal.xml | main+band | 35 | 35 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/hexBinary-greater-than.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/hexBinary-less-than.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/intersect.xml | main+band | 75 | 75 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/is-same-node.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/multiply-dayTimeDuration.xml | main+band | 47 | 47 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/multiply-yearMonthDuration.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/node-after.xml | booked | 35 | 35 | 0 | 0 | 0 | 0 | 0 | 26 |
| op/node-before.xml | booked | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 26 |
| op/NOTATION-equal.xml | booked | 22 | 22 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-add.xml | main+band | 155 | 155 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-equal.xml | main+band | 202 | 202 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-divide.xml | main+band | 140 | 140 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-greater-than.xml | main+band | 118 | 118 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-integer-divide.xml | main+booked | 136 | 136 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-less-than.xml | main+band | 183 | 183 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-mod.xml | main+band | 124 | 124 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-multiply.xml | main+band | 109 | 109 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-subtract.xml | main+band | 119 | 119 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-unary-minus.xml | main+band | 66 | 66 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/numeric-unary-plus.xml | main+band | 55 | 55 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/QName-equal.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/string-equal.xml | main+band | 15 | 15 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/string-greater-than.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/string-less-than.xml | main | 10 | 10 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-dates.xml | main | 30 | 30 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-dateTimes.xml | main | 30 | 30 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-dayTimeDuration-from-date.xml | main+band | 23 | 23 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-dayTimeDuration-from-dateTime.xml | main+band | 22 | 22 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-dayTimeDuration-from-time.xml | main+band | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-dayTimeDurations.xml | main+band | 69 | 69 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-times.xml | main | 33 | 33 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-yearMonthDuration-from-date.xml | main+band | 25 | 25 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-yearMonthDuration-from-dateTime.xml | main+band | 23 | 23 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/subtract-yearMonthDurations.xml | main+band | 33 | 33 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/time-equal.xml | main+band | 58 | 58 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/time-greater-than.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/time-less-than.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/to.xml | main+band | 168 | 168 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/union.xml | main+band | 82 | 82 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/yearMonthDuration-greater-than.xml | main+band | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/yearMonthDuration-less-than.xml | main+band | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/same-key.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AllowingEmpty.xml | booked | 18 | 18 | 0 | 0 | 1 | 0 | 0 | 0 |
| prod/Annotation.xml | booked | 58 | 58 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ArrayTest.xml | booked | 55 | 55 | 0 | 0 | 0 | 0 | 0 | 47 |
| prod/ArrowPostfix.xml | main | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.xml | main | 224 | 224 | 0 | 0 | 112 | 12 | 1 | 0 |
| prod/AxisStep.abbr.xml | main+band | 23 | 23 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.ancestor.xml | main+booked | 43 | 43 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.ancestor-or-self.xml | main+booked | 31 | 28 | 0 | 3 | 0 | 0 | 0 | 0 |
| prod/AxisStep.following.xml | main+band | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.following-sibling.xml | main+band | 33 | 33 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.preceding.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.preceding-sibling.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.static-typing.xml | main | 0 | 0 | 0 | 0 | 0 | 15 | 0 | 0 |
| prod/AxisStep.unabbr.xml | main | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/BaseURIDecl.xml | main+booked | 38 | 38 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/BoundarySpaceDecl.xml | main+band | 26 | 26 | 0 | 0 | 2 | 0 | 0 | 0 |
| prod/CastableExpr.xml | booked | 951 | 948 | 3 | 0 | 0 | 0 | 8 | 846 |
| prod/CastExpr.xml | main+band | 2757 | 2757 | 0 | 0 | 0 | 0 | 21 | 0 |
| prod/CastExpr.derived.xml | main+booked | 156 | 155 | 0 | 1 | 0 | 0 | 3 | 0 |
| prod/CastExpr.schema.xml | main+booked | 130 | 130 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Comment.xml | main+band | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompAttrConstructor.xml | main+booked | 132 | 130 | 0 | 2 | 0 | 0 | 0 | 0 |
| prod/CompDocConstructor.xml | main+booked | 59 | 59 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompCommentConstructor.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/CompElemConstructor.xml | main+booked | 96 | 96 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompNamespaceConstructor.xml | booked | 44 | 43 | 0 | 1 | 0 | 0 | 0 | 0 |
| prod/CompPIConstructor.xml | main+booked | 57 | 57 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompTextConstructor.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/ConstructionDecl.xml | main+booked | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ConstructionDecl.schema.xml | booked | 4 | 4 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ContextItemDecl.xml | main+booked | 39 | 39 | 0 | 0 | 5 | 0 | 0 | 0 |
| prod/ContextItemExpr.xml | main+band | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CopyNamespacesDecl.xml | main+booked | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CountClause.xml | booked | 13 | 13 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CurlyArrayConstructor.xml | main+band | 5 | 5 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DecimalFormatDecl.xml | main+booked | 41 | 41 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DefaultCollationDecl.xml | main+booked | 12 | 12 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DefaultNamespaceDecl.xml | main+booked | 59 | 59 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/DirAttributeList.xml | main+booked | 132 | 132 | 0 | 0 | 1 | 0 | 3 | 0 |
| prod/DirectConstructor.xml | main+booked | 91 | 91 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DirElemConstructor.xml | main+booked | 69 | 69 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/DirElemContent.xml | main+booked | 132 | 132 | 0 | 0 | 0 | 0 | 3 | 0 |
| prod/DirElemContent.namespace.xml | booked | 133 | 133 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DirElemContent.whitespace.xml | booked | 83 | 83 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/EmptyOrderDecl.xml | booked | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/EQName.xml | main+booked | 47 | 47 | 0 | 0 | 0 | 2 | 0 | 0 |
| prod/ExtensionExpr.xml | main+band | 56 | 56 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/FLWORExpr.xml | booked | 21 | 21 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/FLWORExpr.static-typing.xml | main | 0 | 0 | 0 | 0 | 0 | 28 | 0 | 0 |
| prod/ForClause.xml | main+booked | 189 | 188 | 0 | 1 | 0 | 0 | 0 | 0 |
| prod/FunctionCall.xml | main+booked | 133 | 133 | 0 | 0 | 0 | 0 | 19 | 0 |
| prod/FunctionDecl.xml | main+booked | 155 | 155 | 0 | 0 | 0 | 0 | 18 | 0 |
| prod/GeneralComp.eq.xml | main+band | 193 | 193 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/GeneralComp.ge.xml | main+band | 112 | 112 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/GeneralComp.gt.xml | main+band | 118 | 118 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/GeneralComp.le.xml | main+band | 108 | 108 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/GeneralComp.lt.xml | main+band | 133 | 133 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/GeneralComp.ne.xml | main+band | 140 | 140 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/GroupByClause.xml | main+band | 32 | 32 | 0 | 0 | 4 | 0 | 0 | 0 |
| prod/IfExpr.xml | main+band | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/InlineFunctionExpr.xml | main+band | 37 | 37 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/InstanceofExpr.xml | main+booked | 309 | 308 | 0 | 1 | 0 | 0 | 0 | 0 |
| prod/LetClause.xml | main+band | 89 | 89 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Literal.xml | main+band | 173 | 173 | 0 | 0 | 1 | 0 | 0 | 0 |
| prod/Lookup.xml | main+band | 108 | 108 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/MapConstructor.xml | main+band | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/MapTest.xml | booked | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 44 |
| prod/ModuleImport.xml | main+booked | 112 | 112 | 0 | 0 | 0 | 0 | 16 | 0 |
| prod/NamedFunctionRef.xml | main+band | 556 | 556 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/NamespaceDecl.xml | main+booked | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/NameTest.xml | main+booked | 127 | 127 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/NodeTest.xml | main+band | 68 | 68 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/OptionDecl.xml | main+booked | 8 | 8 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/OptionDecl.serialization.xml | booked | 37 | 37 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/OrExpr.xml | main+band | 371 | 371 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/OrderByClause.xml | main+booked | 205 | 205 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/OrderingModeDecl.xml | main+booked | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/PathExpr.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ParenthesizedExpr.xml | main+band | 20 | 20 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/PositionalVar.xml | main+band | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Predicate.xml | main+band | 205 | 205 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/QuantifiedExpr.xml | main+band | 203 | 203 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ReturnClause.xml | main+band | 21 | 21 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/SchemaImport.xml | booked | 124 | 124 | 0 | 0 | 0 | 0 | 16 | 0 |
| prod/SequenceType.xml | main | 21 | 21 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/SquareArrayConstructor.xml | main+band | 6 | 6 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/StepExpr.xml | main+band | 58 | 58 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/StringConstructor.xml | main+band | 44 | 44 | 0 | 0 | 8 | 0 | 0 | 0 |
| prod/SwitchExpr.xml | main+band | 22 | 22 | 0 | 0 | 5 | 0 | 0 | 0 |
| prod/TreatExpr.xml | main+band | 71 | 71 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/TryCatchExpr.xml | main+booked | 172 | 172 | 0 | 0 | 1 | 0 | 0 | 0 |
| prod/TypeswitchExpr.xml | main+booked | 72 | 72 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/UnorderedExpr.xml | booked | 26 | 26 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/UnaryLookup.xml | main+band | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ValidateExpr.xml | main | 1 | 1 | 0 | 0 | 84 | 0 | 1 | 0 |
| prod/ValueComp.xml | booked | 101 | 101 | 0 | 0 | 0 | 0 | 0 | 96 |
| prod/VarDecl.xml | main+booked | 128 | 128 | 0 | 0 | 0 | 0 | 19 | 0 |
| prod/VarDecl.external.xml | main+booked | 97 | 97 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/VarDefaultValue.xml | main+booked | 37 | 37 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/VersionDecl.xml | main+band | 35 | 35 | 0 | 0 | 0 | 0 | 15 | 0 |
| prod/WhereClause.xml | main+band | 81 | 81 | 0 | 0 | 1 | 0 | 3 | 0 |
| prod/WindowClause.xml | booked | 135 | 135 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/CombinedErrorCodes.xml | main | 109 | 109 | 0 | 0 | 133 | 2 | 15 | 0 |
| misc/AnnexE.xml | booked | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/AppendixA4.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/ErrorsAndOptimization.xml | main+band | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/HigherOrderFunctions.xml | booked | 129 | 129 | 0 | 0 | 0 | 0 | 0 | 48 |
| misc/JsonTestSuite.xml | booked | 316 | 316 | 0 | 0 | 0 | 2 | 0 | 0 |
| misc/StaticContext.xml | booked | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/Surrogates.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/UCACollation.xml | main | 89 | 89 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/XMLEdition.xml | main+band | 12 | 12 | 0 | 0 | 0 | 5 | 2 | 0 |
| ser/method-adaptive.xml | booked | 89 | 89 | 0 | 0 | 0 | 0 | 0 | 0 |
| ser/method-html.xml | nowhere | 64 | 47 | 17 | 0 | 0 | 0 | 0 | 64 |
| ser/method-json.xml | booked | 74 | 74 | 0 | 0 | 0 | 0 | 0 | 0 |
| ser/method-text.xml | booked | 18 | 17 | 0 | 1 | 0 | 2 | 0 | 0 |
| ser/method-xhtml.xml | main+band | 49 | 49 | 0 | 0 | 0 | 0 | 0 | 0 |
| ser/method-xml.xml | booked | 43 | 42 | 0 | 1 | 0 | 4 | 0 | 0 |
| app/CatalogCheck.xml | nowhere | 13 | 13 | 0 | 0 | 0 | 0 | 0 | 13 (+1 timeout) |
| app/Demos.xml | nowhere | 4 | 3 | 1 | 0 | 0 | 0 | 0 | 4 (+1 timeout) |
| app/Duplicates.xml | booked | 14 | 14 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/FunctxFn.xml | main+band | 502 | 502 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/FunctxFunctx.xml | booked | 627 | 627 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseCompoundValues.xml | booked | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseJSON.xml | booked | 13 | 13 | 0 | 0 | 0 | 0 | 0 | 4 |
| app/UseCaseNLP.xml | main+band | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseNS.xml | booked | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCasePARTS.xml | booked | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseR.xml | booked | 18 | 18 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseR31.xml | booked | 25 | 25 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseSEQ.xml | main+band | 5 | 5 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseSGML.xml | booked | 11 | 11 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseSTRING.xml | main+band | 4 | 4 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseTREE.xml | booked | 6 | 6 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseXMP.xml | booked | 12 | 12 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/Walmsley.xml | booked | 222 | 221 | 1 | 0 | 0 | 0 | 0 | 91 |
| app/XMark.xml | main+band | 21 | 21 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/fo-spec-examples.xml | booked | 641 | 631 | 10 | 0 | 0 | 0 | 0 | 550 |

## Appendix B — XSLT 3.0, every catalogue set

Listing: `gate` = `*xslt30-gate-sets*` (fail 0 required), `ceiling N` = `*xslt30-ceiling-sets*` with its booked failure count, `survey` = run only by tools/xslt30-survey.sh. "run" is the driver's count, skips included. Source: tsv/xslt30-sets.tsv.

| set | listing | run | pass | fail | skip |
|---|---|---|---|---|---|
| as | ceiling 0 | 204 | 197 | 0 | 7 |
| avt | ceiling 0 | 35 | 35 | 0 | 0 |
| declared-modes | ceiling 6 | 14 | 14 | 0 | 0 |
| disable-output-escaping | gate | 32 | 28 | 0 | 4 |
| expand-text | ceiling 1 | 62 | 62 | 0 | 0 |
| match | ceiling 0 | 294 | 286 | 0 | 8 |
| mode | ceiling 1 | 169 | 167 | 0 | 2 |
| package-version | ceiling 1 | 37 | 35 | 0 | 2 |
| select | ceiling 0 | 158 | 157 | 0 | 1 |
| shadow | ceiling 2 | 8 | 8 | 0 | 0 |
| static | ceiling 2 | 49 | 47 | 2 | 0 |
| streamable | ceiling 1 | 139 | 139 | 0 | 0 |
| strip-type-annotations | ceiling 0 | 27 | 24 | 0 | 3 |
| tunnel | ceiling 2 | 58 | 58 | 0 | 0 |
| use-when | ceiling 0 | 102 | 99 | 0 | 3 |
| validation | ceiling 1 | 67 | 57 | 0 | 10 |
| version | ceiling 0 | 35 | 33 | 0 | 2 |
| xpath-default-namespace | ceiling 0 | 26 | 26 | 0 | 0 |
| accept | ceiling 0 | 50 | 50 | 0 | 0 |
| accumulator | ceiling 0 | 107 | 107 | 0 | 0 |
| attribute-set | ceiling 0 | 50 | 49 | 0 | 1 |
| character-map | ceiling 0 | 29 | 29 | 0 | 0 |
| context-item | ceiling 1 | 31 | 31 | 0 | 0 |
| expose | ceiling 1 | 42 | 41 | 1 | 0 |
| function | ceiling 2 | 110 | 104 | 0 | 6 |
| global-context-item | ceiling 2 | 14 | 14 | 0 | 0 |
| import | ceiling 0 | 42 | 38 | 0 | 4 |
| import-schema | ceiling 0 | 205 | 204 | 0 | 1 |
| include | ceiling 0 | 16 | 14 | 0 | 2 |
| namespace-alias | ceiling 0 | 26 | 26 | 0 | 0 |
| output | ceiling 0 | 232 | 224 | 0 | 8 |
| override | ceiling 0 | 103 | 103 | 0 | 0 |
| package | ceiling 1 | 72 | 71 | 1 | 0 |
| param | ceiling 0 | 31 | 31 | 0 | 0 |
| strip-space | ceiling 2 | 30 | 28 | 1 | 1 |
| template | gate | 6 | 6 | 0 | 0 |
| use-package | ceiling 0 | 54 | 50 | 0 | 4 |
| variable | ceiling 0 | 108 | 108 | 0 | 0 |
| axes | ceiling 0 | 202 | 202 | 0 | 0 |
| castable | gate | 9 | 9 | 0 | 0 |
| data-manipulation | gate | 28 | 28 | 0 | 0 |
| expression | ceiling 0 | 105 | 105 | 0 | 0 |
| for | gate | 4 | 4 | 0 | 0 |
| higher-order-functions | ceiling 0 | 76 | 76 | 0 | 0 |
| math | ceiling 3 | 159 | 158 | 0 | 1 |
| nodetest | ceiling 0 | 38 | 38 | 0 | 0 |
| path | gate | 10 | 10 | 0 | 0 |
| predicate | ceiling 0 | 57 | 57 | 0 | 0 |
| treat-as | ceiling 0 | 4 | 4 | 0 | 0 |
| type-expr | ceiling 0 | 4 | 4 | 0 | 0 |
| type-functions | ceiling 1 | 12 | 10 | 1 | 1 |
| xpath-compat | ceiling 0 | 18 | 18 | 0 | 0 |
| accessor | ceiling 0 | 53 | 52 | 0 | 1 |
| available-system-properties | ceiling 0 | 29 | 29 | 0 | 0 |
| base-uri | ceiling 0 | 55 | 55 | 0 | 0 |
| collection | ceiling 0 | 6 | 6 | 0 | 0 |
| core-function | gate | 90 | 90 | 0 | 0 |
| copy-of | ceiling 1 | 13 | 13 | 0 | 0 |
| current | ceiling 0 | 1 | 1 | 0 | 0 |
| current-output-uri | ceiling 0 | 17 | 17 | 0 | 0 |
| deep-equal | ceiling 0 | 2 | 2 | 0 | 0 |
| document | ceiling 0 | 64 | 64 | 0 | 0 |
| extension-functions | ceiling 2 | 7 | 6 | 1 | 0 |
| format-date | ceiling 0 | 40 | 37 | 0 | 3 |
| format-date-en | ceiling 0 | 33 | 33 | 0 | 0 |
| format-number | ceiling 8 | 74 | 69 | 0 | 5 |
| function-available | ceiling 0 | 10 | 10 | 0 | 0 |
| function-lookup | ceiling 3 | 8 | 8 | 0 | 0 |
| id | survey | 43 | 43 | 0 | 0 |
| innermost | gate | 2 | 2 | 0 | 0 |
| json-to-xml | ceiling 0 | 60 | 59 | 0 | 1 |
| key | ceiling 0 | 99 | 99 | 0 | 0 |
| load-xquery-module | survey | 4 | 3 | 1 | 0 |
| normalize-unicode | ceiling 1 | 18 | 18 | 0 | 0 |
| outermost | ceiling 0 | 26 | 26 | 0 | 0 |
| position | ceiling 1 | 211 | 211 | 0 | 0 |
| resolve-uri | ceiling 0 | 24 | 24 | 0 | 0 |
| root | ceiling 0 | 10 | 10 | 0 | 0 |
| snapshot | ceiling 4 | 19 | 19 | 0 | 0 |
| stream-available | survey | 6 | 6 | 0 | 0 |
| system-property | ceiling 1 | 27 | 23 | 0 | 4 |
| transform | survey | 9 | 9 | 0 | 0 |
| type-available | ceiling 0 | 7 | 5 | 0 | 2 |
| unparsed-entity-uri | survey | 12 | 12 | 0 | 0 |
| unparsed-text | ceiling 0 | 6 | 6 | 0 | 0 |
| unparsed-text-lines | survey | 6 | 6 | 0 | 0 |
| xml-to-json | ceiling 0 | 153 | 153 | 0 | 0 |
| analyze-string | ceiling 1 | 58 | 53 | 0 | 5 |
| apply-imports | gate | 1 | 1 | 0 | 0 |
| apply-templates | ceiling 0 | 50 | 38 | 0 | 12 |
| assert | gate | 10 | 9 | 0 | 1 |
| attribute | ceiling 0 | 30 | 30 | 0 | 0 |
| call-template | ceiling 0 | 42 | 41 | 0 | 1 |
| choose | ceiling 0 | 55 | 55 | 0 | 0 |
| xsl-document | ceiling 0 | 25 | 25 | 0 | 0 |
| element | ceiling 0 | 29 | 29 | 0 | 0 |
| where-populated | ceiling 1 | 27 | 27 | 0 | 0 |
| construct-node | ceiling 0 | 34 | 34 | 0 | 0 |
| copy | ceiling 1 | 148 | 148 | 0 | 0 |
| evaluate | ceiling 1 | 57 | 56 | 1 | 0 |
| for-each-group | ceiling 3 | 85 | 81 | 0 | 4 |
| iterate | ceiling 0 | 44 | 44 | 0 | 0 |
| lre | ceiling 0 | 35 | 35 | 0 | 0 |
| merge | ceiling 1 | 106 | 105 | 1 | 0 |
| message | ceiling 3 | 45 | 45 | 0 | 0 |
| next-match | ceiling 0 | 40 | 40 | 0 | 0 |
| number | ceiling 0 | 271 | 271 | 0 | 0 |
| on-empty | gate | 72 | 72 | 0 | 0 |
| on-non-empty | ceiling 0 | 14 | 14 | 0 | 0 |
| result-document | ceiling 0 | 154 | 142 | 0 | 12 |
| sequence | ceiling 0 | 92 | 88 | 0 | 4 |
| sort | gate | 80 | 80 | 0 | 0 |
| source-document | ceiling 9 | 59 | 59 | 0 | 0 |
| try | ceiling 0 | 42 | 37 | 0 | 5 |
| aspiring | survey | 0 | 0 | 0 | 0 |
| backwards | ceiling 1 | 47 | 47 | 0 | 0 |
| bug | ceiling 0 | 86 | 83 | 0 | 3 |
| built-in-templates | ceiling 0 | 6 | 5 | 0 | 1 |
| catalog | ceiling 0 | 13 | 11 | 0 | 2 |
| collations | gate | 43 | 43 | 0 | 0 |
| docbook | survey | 4 | 2 | 2 | 0 |
| embedded-stylesheet | ceiling 0 | 18 | 18 | 0 | 0 |
| error | ceiling 67 | 579 | 534 | 1 | 44 |
| forwards | gate | 23 | 23 | 0 | 0 |
| initial-function | ceiling 0 | 35 | 35 | 0 | 0 |
| initial-mode | ceiling 0 | 5 | 5 | 0 | 0 |
| initial-template | ceiling 0 | 11 | 6 | 0 | 5 |
| regex-classes | gate | 120 | 0 | 0 | 120 |
| regex | gate | 65 | 65 | 0 | 0 |
| regex-syntax | gate | 990 | 987 | 0 | 3 |
| regex-syntax-xslt20 | survey | 987 | 0 | 0 | 987 |
| seqtor | ceiling 0 | 72 | 72 | 0 | 0 |
| unicode-90 | survey | 1460 | 0 | 0 | 1460 |
| streaming-fallback | survey | 6 | 6 | 0 | 0 |
| whitespace | ceiling 1 | 28 | 28 | 0 | 0 |
| xml-version | survey | 42 | 42 | 0 | 0 |
| xslt-compat | ceiling 1 | 13 | 13 | 0 | 0 |
| sf-avg | survey | 34 | 34 | 0 | 0 |
| sf-boolean | survey | 34 | 34 | 0 | 0 |
| sf-codepoints-to-string | gate | 4 | 4 | 0 | 0 |
| sf-copy-of | ceiling 0 | 10 | 10 | 0 | 0 |
| sf-count | survey | 29 | 29 | 0 | 0 |
| sf-current | ceiling 0 | 12 | 12 | 0 | 0 |
| sf-deep-equal | survey | 35 | 35 | 0 | 0 |
| sf-distinct-values | survey | 12 | 12 | 0 | 0 |
| sf-empty | gate | 29 | 29 | 0 | 0 |
| sf-exists | gate | 29 | 29 | 0 | 0 |
| sf-exactly-one | ceiling 0 | 8 | 8 | 0 | 0 |
| sf-filter | ceiling 0 | 3 | 3 | 0 | 0 |
| sf-fold-left | survey | 20 | 20 | 0 | 0 |
| sf-fold-right | gate | 1 | 1 | 0 | 0 |
| sf-has-children | gate | 1 | 1 | 0 | 0 |
| sf-head | ceiling 0 | 22 | 22 | 0 | 0 |
| sf-innermost | gate | 2 | 2 | 0 | 0 |
| sf-index-of | survey | 9 | 9 | 0 | 0 |
| sf-insert-before | ceiling 0 | 52 | 52 | 0 | 0 |
| sf-max | ceiling 0 | 38 | 38 | 0 | 0 |
| sf-min | ceiling 0 | 38 | 38 | 0 | 0 |
| sf-not | survey | 34 | 34 | 0 | 0 |
| sf-one-or-more | ceiling 0 | 30 | 30 | 0 | 0 |
| sf-outermost | ceiling 0 | 26 | 26 | 0 | 0 |
| sf-remove | ceiling 0 | 22 | 22 | 0 | 0 |
| sf-reverse | ceiling 1 | 2 | 1 | 1 | 0 |
| sf-snapshot | gate | 24 | 24 | 0 | 0 |
| sf-string-join | gate | 3 | 3 | 0 | 0 |
| sf-subsequence | ceiling 0 | 44 | 44 | 0 | 0 |
| sf-sum | survey | 38 | 38 | 0 | 0 |
| sf-tail | ceiling 0 | 22 | 22 | 0 | 0 |
| sf-trace | ceiling 0 | 22 | 22 | 0 | 0 |
| sf-unordered | ceiling 0 | 22 | 22 | 0 | 0 |
| sf-unparsed-entity-uri | survey | 8 | 8 | 0 | 0 |
| sf-xml-to-json | ceiling 0 | 7 | 7 | 0 | 0 |
| sf-zero-or-one | ceiling 0 | 7 | 7 | 0 | 0 |
| si-apply-imports | gate | 3 | 3 | 0 | 0 |
| si-apply-templates | ceiling 0 | 13 | 13 | 0 | 0 |
| si-assert | ceiling 1 | 13 | 13 | 0 | 0 |
| si-attribute | ceiling 2 | 45 | 45 | 0 | 0 |
| si-call-template | ceiling 0 | 2 | 2 | 0 | 0 |
| si-choose | ceiling 0 | 12 | 12 | 0 | 0 |
| si-copy | ceiling 2 | 65 | 64 | 1 | 0 |
| si-copy-of | ceiling 1 | 45 | 45 | 0 | 0 |
| si-document | ceiling 0 | 39 | 39 | 0 | 0 |
| si-element | ceiling 3 | 93 | 92 | 1 | 0 |
| si-for-each | ceiling 1 | 20 | 20 | 0 | 0 |
| si-for-each-group | ceiling 3 | 114 | 114 | 0 | 0 |
| si-fork | ceiling 3 | 55 | 53 | 2 | 0 |
| si-iterate | ceiling 2 | 35 | 35 | 0 | 0 |
| si-map | ceiling 0 | 12 | 12 | 0 | 0 |
| si-merge | survey | 7 | 7 | 0 | 0 |
| si-message | gate | 11 | 11 | 0 | 0 |
| si-next-match | gate | 2 | 2 | 0 | 0 |
| si-on-empty | ceiling 0 | 33 | 33 | 0 | 0 |
| si-on-non-empty | ceiling 0 | 42 | 42 | 0 | 0 |
| si-perform-sort | ceiling 0 | 2 | 2 | 0 | 0 |
| si-result-document | ceiling 0 | 43 | 43 | 0 | 0 |
| si-try | survey | 47 | 47 | 0 | 0 |
| si-value-of | ceiling 0 | 39 | 39 | 0 | 0 |
| si-where-populated | ceiling 0 | 21 | 21 | 0 | 0 |
| si-LRE | gate | 90 | 90 | 0 | 0 |
| su-absorbing | ceiling 0 | 35 | 35 | 0 | 0 |
| su-ascent | gate | 6 | 6 | 0 | 0 |
| su-filter | ceiling 0 | 10 | 10 | 0 | 0 |
| su-inspection | gate | 8 | 8 | 0 | 0 |
| su-shallow-descent | ceiling 0 | 12 | 12 | 0 | 0 |
| su-unclassified | gate | 6 | 6 | 0 | 0 |
| sx-ArithmeticExpr | gate | 8 | 8 | 0 | 0 |
| sx-CommaExpr | ceiling 0 | 55 | 55 | 0 | 0 |
| sx-ForExpr | ceiling 0 | 5 | 5 | 0 | 0 |
| sx-ExceptExpr | ceiling 0 | 66 | 66 | 0 | 0 |
| sx-FunctionCall | ceiling 0 | 2 | 2 | 0 | 0 |
| sx-GeneralComp-eq | survey | 55 | 55 | 0 | 0 |
| sx-GeneralComp-ge | survey | 54 | 54 | 0 | 0 |
| sx-GeneralComp-gt | survey | 54 | 54 | 0 | 0 |
| sx-GeneralComp-le | survey | 54 | 54 | 0 | 0 |
| sx-GeneralComp-lt | survey | 54 | 54 | 0 | 0 |
| sx-GeneralComp-ne | survey | 54 | 54 | 0 | 0 |
| sx-IfExpr | ceiling 0 | 67 | 67 | 0 | 0 |
| sx-IntersectExpr | ceiling 0 | 64 | 64 | 0 | 0 |
| sx-InstanceofExpr | gate | 35 | 35 | 0 | 0 |
| sx-MapExpr | ceiling 1 | 15 | 14 | 1 | 0 |
| sx-QuantifiedExpr | ceiling 0 | 10 | 10 | 0 | 0 |
| sx-SimpleMappingExpr | ceiling 0 | 11 | 11 | 0 | 0 |
| sx-SquareArrayConstructor | ceiling 0 | 56 | 56 | 0 | 0 |
| sx-TreatExpr | survey | 36 | 36 | 0 | 0 |
| sx-UnionExpr | ceiling 5 | 74 | 74 | 0 | 0 |
| arrays | ceiling 1 | 62 | 62 | 0 | 0 |
| boolean | ceiling 0 | 112 | 112 | 0 | 0 |
| date | ceiling 0 | 138 | 130 | 0 | 8 |
| maps | ceiling 5 | 50 | 50 | 0 | 0 |
| namespace | ceiling 0 | 224 | 224 | 0 | 0 |
| node | gate | 32 | 32 | 0 | 0 |
| notation | ceiling 0 | 23 | 23 | 0 | 0 |
| string | ceiling 0 | 136 | 136 | 0 | 0 |
| type | ceiling 0 | 79 | 76 | 0 | 3 |
