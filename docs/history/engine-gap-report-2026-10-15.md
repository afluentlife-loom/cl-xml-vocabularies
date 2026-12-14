# Engine gap report, 2026-10-15

<!-- audience: history -->

Every conformance corpus the project holds, measured again on a newer
base: what passes, what fails and why, what is booked and why, what is
skipped and whose skip it is, and the decisions the failures wait on.
Section 0 sets each figure beside the 11 October report's
(`docs/history/engine-gap-report-2026-10.md`, which stays in place).

- **Base:** `10c1bef1` (branch `play/mac-gr`), SBCL 2.6.9, arm64 macOS
  (the Apple M5 Max machine Mac, 48 GB, 18 cores). Each run is a pinned cold image
  (`tools/play-worktree.sh sbcl mac-gr …`).
- **Corpora:** the read-only cache named by `data/corpora.sexp`, the same
  commits as on 11 October: qt3tests `83993587`, xslt30-test `6f8fd9e9`,
  qt4tests `c459fa05`, xslt40-test `6e8fd81c`, rdf-tests `f84b940c`,
  xt-speedo `5465a748`, xspec `6309b9ca`. A difference between the two
  reports is therefore the engine's and the drivers', not the corpora's.
- **Provenance:** every number below comes from a run made for this
  report, on this base. Each table names the script that produced it.
  The scripts, the raw logs and the per-case TSVs are in the report's
  state directory (`.state/mac-gr-work/scripts`, `raw`, `tsv`). A figure
  from the 11 October report is named as such; its runs were on
  `1314c0b7` on the Apple M4 Max machine.
- **Vocabulary and cause classes:** as in the 11 October report.
  - A **fail** ran and was wrong.
  - A **booked** fail is known and named in a ledger, a booking or a
    ceiling, with the reason that ledger records.
  - A **skip** did not run. Its owner is the **driver** (the engine has
    the feature and the harness does not run it), the **engine** (it
    lacks the feature), or the **corpus** (the case is for another spec
    version, or is the twin for a processor without a feature this
    engine has).
  - Classes: an engine defect; a driver defect; a design call waiting on
    David; a decision David has made (with its date); the corpus's own
    conversion stale or empty; a feature not implemented; an arbitrated
    disagreement with the catalogue; environment; unclassified, counted
    where it occurs. A failure's row names the spec sentence it fails,
    found with `tools/spec-queries.lisp`.
- **Out of scope:** this report changes no engine or test code and fixes
  nothing. A defect found on the way is a lead in section 6, with its
  reproduction.

## 0. What moved since 2026-10-11

Old figures are the 11 October report's own tables; new figures are this
report's. Each row's cause is the one named in the section the row points
to.

### 0.1 Per corpus

| corpus | measure | 2026-10-11 (`1314c0b7`) | 2026-10-15 (`10c1bef1`) |
|---|---|---|---|
| QT3 | cases / pass | 31,821 / 30,956 | 31,821 / 31,394 |
| QT3 | fail (unbooked) | 63 | 21 |
| QT3 | booked | 13 | 8 |
| QT3 | skip: driver / engine / corpus | 403 / 149 / 235 | 14 / 149 / 235 |
| QT3 | app sets: timeouts | 2 (itunes, Catalog001) | 0 (all 19 cases pass) |
| QT3 | the gate's main pass (`run-qt3-ratchet-report`): run / fail / skip | 21,820 / 0 / 3,516 | 25,463 / 0 / 3,878 |
| QT3 | the booked suite: pass / fail | 5,466 / 0 | 5,668 / 0 |
| QT3 | sets: main+band / main / main+booked / booked only / no list | 179 / 138 / 48 / 60 / 1 (+2 app) | 183 / 134 / 75 / 33 / 1 (+2 app) |
| QT3 | cases run and judged by no suite | 3,680 + 64 + 17 | 209 + 64 + 19 |
| XSLT 3.0 | cases / pass / fail / skip | 14,600 / 11,814 / 19 / 2,767 | 14,600 / 11,814 / 19 / 2,767 |
| XSLT 3.0 | fail outside any ceiling | 3 | 0 |
| XSLT 3.0 | ceiling slack (ceiling − measured), sets with slack | 156, 43 | 0, 0 |
| QT4 (run B) | pass / fail / skip / not run | 31,721 / 8,377 / 4,675 / 13 | 40,198 / 3,276 / 1,312 / 0 |
| QT4 (run A) | pass / fail / skip / not run | 29,561 / 7,277 / 7,935 / 13 | 40,200 / 3,274 / 1,312 / 0 |
| QT4 (run B) | skip: engine / driver / corpus | 3,485 / 366 / 824 | 454 / 34 / 824 |
| XSLT 4.0 | pass / fail / skip | 11,824 / 660 / 1,309 | 12,036 / 459 / 1,298 |
| XSLT 4.0 | of the fails, booked | 0 | 143 |
| rdf-tests RDF/XML, Turtle, N-Triples 1.1 | pass of 549 | 549 | 549 |
| rdf-tests SPARQL manifests | pass / fail / error of 1,202 | 940 / 210 / 52 | 940 / 210 / 52 |
| XT-Speedo | success / wrong answer / failure of 130 | 105 / 3 / 22 | 107 / 3 / 20 |
| XSpec | files parsed / scenarios / pending | 820 / 3,485 / 154 | 820 / 3,485 / 154 |
| project suites | xsd / RELAX NG spec, compact / Schematron conf., 2025, editions / heddle | 708 / 965, 87 / 48, 31, 43 / 339 | 708 / 965, 87 / 48, 31, 43 / 549 |

The XSLT 4.0 rows are not measured the same way: on 11 October the run
bound `ck:*language-version*` to `:4.0` for every stylesheet; this run
leaves it unbound, because since 2026-10-14 a stylesheet's own version
selects 4.0 (section 3, "What can run them today").

### 0.2 Per cause

| corpus | cause | 2026-10-11 | 2026-10-15 | where |
|---|---|---|---|---|
| QT3 | XQuery cases of gated sets that no band list ran (driver skips) | 388 | 0 | 1.4 |
| QT3 | fn:transform, XPath route of a booked-only set | 26 | 3 | 1.3 |
| QT3 | ser/method-html, [xq] conversion serializes "" | 10 (+5 shared with engine defects) | 15 | 1.3 |
| QT3 | ser/method-html engine defects (script escaping, `&{`, non-XHTML end tag), reader route | 5 | 0 | 1.3 |
| QT3 | ser/method-html, case-insensitive names (D1) | 2 | 2 | 1.3, 5 |
| QT3 | fn:head / fn:tail / fn:reverse over an array | 3 | 0 | 1.3 |
| QT3 | math:log10 | 3 | 0 | 1.3 |
| QT3 | UCA alternate=blanked | 2 | 0 | 1.3 |
| QT3 | environment default collation (driver) | 2 | 0 | 1.3 |
| QT3 | XPath 1.0 compatibility mode (driver, D9) | 5 | 0 | 1.3 |
| QT3 | castable over a map or array | 3 | 0 | 1.3 |
| QT3 | app/Walmsley d1e74610 (fn:sort, assert-xml) | 1 | 1 | 1.3 |
| QT3 | app/Demos currencysvg | 1 | 0 | 1.5 |
| QT3 | booked: stale corpus conversion | 4 | 4 | 1.2 |
| QT3 | booked: design call (nscons-040, cbcl-cast-derived-001, xml-to-json-065) | 3 | 2 (nscons-040 passes) | 1.2 |
| QT3 | booked: engine defects (fn-transform-19, K2-ComputeConAttr-55/-56, Serialization-text-15, K2-Serialization-15) | 5 | 0 | 1.2 |
| QT3 | booked: arbitrated (instanceof117; XPTY0019_3 booked 2026-10-10) | 1 | 2 | 1.2 |
| QT3 | skip, engine: staticTyping / namespace-axis / XML 1.1 / FULLY-NORMALIZED / default language / memory limit | 75 / 36 / 33 / 2 / 1 / 2 | 75 / 36 / 33 / 2 / 1 / 2 | 1.4 |
| QT3 | skip, driver: an assertion the driver cannot evaluate | 12 | 12 | 1.4, lead L1 |
| QT3 | skip, driver: empty query text (K-Literals-29) | 1 | 0 | 1.4 |
| XSLT 3.0 | each of the 19 failing cases | 19 | the same 19 names | 2.2 |
| XSLT 3.0 | skip, engine: two processor options | 2 | 2 | 2.3 |
| QT4 | F&O 4.0 function not defined (cases) | 5,689 | 61 | 3.3 |
| QT4 | F&O 4.0 fn:/map:/array:/math: functions that do not resolve under `:4.0` | 81 | 6 | 3.3 |
| QT4 | 4.0 syntax refused, XQuery Update excluded | 2,937 | 147 | 3.3 |
| QT4 | XQuery Update Facility syntax | 754 | 753 | 3.3 |
| QT4 | a 3.1 function whose 4.0 arity or signature is refused | 242 | 3 | 3.3 |
| QT4 | runs, wrong answer | 1,214 | 1,271 | 3.3 |
| QT4 | functions F&O 4.0 does not declare (EXPath bin:/file:, record constructors, test-local) | 923 | 1,041 | 3.3 |
| QT4 | skip, engine: XML 1.1 / staticTyping / namespace-axis | 309 / 104 / 36 | 309 / 104 / 36 | 3.1 |
| QT4 | parse-refused cases counted as engine skips | 3,031 | 0 | 3.1 |
| XSLT 4.0 | runs, wrong answer | 273 | 290 (77 booked) | 3.2 |
| XSLT 4.0 | XPath 4.0 syntax | 119 | 33 (9 booked) | 3.2 |
| XSLT 4.0 | new XSLT 4.0 elements | 68 | 36 (7 booked) | 3.2 |
| XSLT 4.0 | a function in the fn namespace not found | 57 | 42 (10 booked) | 3.2 |
| XSLT 4.0 | new attributes and values | 49 | 15 (13 booked) | 3.2 |
| XSLT 4.0 | missing 4.0 refusals | 33 | 16 (1 booked) | 3.2 |
| XSLT 4.0 | extension instruction without fallback | 27 | 1 | 3.2 |
| XSLT 4.0 | 4.0 regex syntax | 26 | 26 (all booked) | 3.2 |
| XSLT 4.0 | XTSE0280 under fixed-namespaces | 8 | 0 | 3.2 |
| XSLT 4.0 | skip, engine: xsl:select / xsl:array not implemented | 18 / 0 | 0 / 6 | 3.2 |
| XT-Speedo | XTMM9000 / FOUT1170 failures | 2 / 1 | 0 / 0 | 4 |
| XT-Speedo | xquery-lexer-test: recursion depth limit | — (not listed) | 1 | 4, lead L6 |

### 0.3 Leads and decisions of 11 October

- Leads L1 (a set listed twice), L3 (a constructor's range content), L5
  (head/tail/reverse), L6 (log10), L7 (default collation), L8
  (castable), L9 (ceiling slack) and L10 (an empty query skipped): each
  case they name passes, or each figure they name is now 0, on this base.
- L4 (ForExprType057's booking reason) is resolved: the booking now
  records the corpus conversion as the cause.
- L2, L11, L12 and L13 changed size: L2 (the XPath route of booked-only
  sets, judged nowhere) went from 3,680 cases to 209; L11 (method-html's
  empty conversions) from 15 to 15; L12 (two app cases do not finish)
  to none; L13 (QT4's set-level spec) to a 2-case difference, now
  through the driver's own switch.
- Decisions: section 5 lists each 11 October decision as decided (with
  its date), resolved by a change, or still open.

## Summary

| corpus | sets | cases | pass | fail (unbooked) | booked | skip: driver | skip: engine | skip: corpus | other |
|---|---|---|---|---|---|---|---|---|---|
| QT3 (XPath/XQuery 3.1) | 428 | 31,821 | 31,394 | 21 | 8 | 14 | 149 | 235 | — |
| XSLT 3.0 | 234 | 14,600 | 11,814 | 0 | 19 (by ceiling count) | 0 | 2 | 2,765 | — |
| QT4 (4.0 drafts), run B† | 645 | 44,786 | 40,198 | 3,276 | 0 | 34 | 454 | 824 | — |
| XSLT 4.0 drafts | 250 | 13,793 | 12,036 | 316 | 143 | 1 | 8 | 1,289 | — |
| rdf-tests: RDF/XML, Turtle, N-Triples 1.1 | 3 manifests | 549 | 549 | 0 | 0 | — | — | — | the manifests no suite reads (section 4) |
| rdf-tests: SPARQL (DAWG) | 69 manifests + curated | 1,213 | 951 | 0 | 262 (by manifest ceiling) | — | — | — | the manifests no suite reads (section 4) |
| XT-Speedo | 1 catalogue | 130 | 107 | 23 (3 wrong answer, 20 failure) | — | — | — | — | not gated |
| XSpec | 820 files | 3,485 scenarios | parse only | — | — | — | — | — | 154 scenarios pending; no runner exists |
| project suites (xsd, RELAX NG, Schematron, heddle) | 7 suites | 2,431 checks | 2,431 | 0 | — | — | — | — | — |

† QT4 has two runs (section 3.1). **Run A** is the driver with only the
version switches bound: 40,200 pass, 3,274 fail, 1,312 skip. **Run B**
also binds the driver's `*qt3-set-spec-dependencies*`; it differs from A
in 2 cases (lead L5).

Two QT3 skip counts move between owners when measured (section 1.4): the
36 namespace-axis cases, skipped as the engine's, all pass when the
driver's decline is lifted, so by this report's own definition they are
the driver's skips (driver 50, engine 113). The table keeps the driver's
own classification, as on 11 October, so that the two reports compare.

**The five largest causes of non-passing cases across all corpora**

| # | cause | cases | what it would take |
|---|---|---|---|
| 1 | cases for another spec version, or for a processor without a feature this engine has (corpus skips) | 5,113 (XSLT 3.0 2,765, XSLT 4.0 1,289, QT4 824, QT3 235) | nothing: they are not this engine's cases. 1,460 are one XSLT 3.0 set pinned to Unicode 9.0, and 987 each in XSLT 3.0 and 4.0 are the XSLT 2.0 regex set. |
| 2 | 4.0 cases that run and answer wrongly | 1,561 (QT4 1,271 under 164 set labels, XSLT 4.0 290 of which 77 are booked) | not one cause. Three QT4 shapes account for 313: fn:deep-equal given a 4.0 options map raises FOTY0013 (134 cases); fn:load-xquery-module's 4.0 `content` option is not honoured (misc/Subtyping, 112); fn:replace given a function replacement raises FOTY0013 (67). Section 3.3. |
| 3 | EXPath Binary and File module functions in QT4 | 891 (bin: 645, file: 246) | implementing two modules that are not part of F&O 4.0 |
| 4 | XQuery Update Facility syntax in QT4 | 753 | the Update Facility, a separate specification |
| 5 | XML 1.1 | 342 (QT4 309, QT3 33) | XML 1.1 is claimed (David, 2026-10-14); the x86-64 Linux machine is measuring it against the W3C XML Conformance Test Suite. |

For the two 3.1 corpora alone:
1. corpus skips: 3,000;
2. features the engine lacks, by the drivers' own classification: 151
   (QT3 149, XSLT 3.0 2), of which 36 pass when run (section 1.4);
3. XSLT 3.0 failures under a ceiling: 19, each classified (section 2.2);
4. ser/method-html, a set in no list: 17 (section 1.3);
5. QT3 driver skips: 14 (section 1.4).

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
- RATCHET: run 25,463, pass 25,463, fail 0, skip 3,878.
- The four ledgers report nothing undeclared and nothing stale. Each is
  empty on this base: `*qt3-known-expected-error-skips*`,
  `*qt3-known-code-mismatch-skips*`, `*qt3-known-assert-type-failures*`,
  `*qt3-known-assert-failures*`, 0 entries each.
- Booked suite: (5668 0).
- `*qt3-implemented-sets*` holds 392 sets, 392 distinct.

### 1.1 Every set, and where it is judged

Appendix A lists all 428 sets once, with their numbers. By listing
(`scripts/summary.py` over `tsv/qt3-sets.tsv`):

| listing | sets | run | pass | fail | booked | skip: driver | skip: engine | skip: corpus | ran, judged nowhere |
|---|---|---|---|---|---|---|---|---|---|
| main pass + XQuery band list | 183 | 16,190 | 16,190 | 0 | 0 | 0 | 55 | 66 | 0 |
| main pass only | 134 | 4,464 | 4,464 | 0 | 0 | 2 | 63 | 12 | 0 |
| main pass + booked | 75 | 8,321 | 8,313 | 0 | 8 | 11 | 23 | 134 | 0 |
| booked only | 33 | 2,365 | 2,361 | 4 | 0 | 1 | 8 | 23 | 209 |
| no list (ser/method-html) | 1 | 64 | 47 | 17 | 0 | 0 | 0 | 0 | 64 |
| no list, outside the gate (app/Demos, app/CatalogCheck) | 2 | 19 | 19 | 0 | 0 | 0 | 0 | 0 | 19 |

How each listing is judged:
- The main pass judges the XPath route of `*qt3-implemented-sets*`, and
  the XQuery route of a set that is also in `*qt3-xquery-band-sets*`.
- The booked suite runs every set in `*qt3-xquery-band-booked*` with the
  band on, and judges the XQuery-route cases.
- The XPath route of a set that is **only** booked runs and is judged
  nowhere: 209 cases in 33 sets, of which 205 pass and 4 fail
  (section 1.3).

### 1.2 Every booked case

`*qt3-xquery-band-booked*` names 108 sets and 8 cases. All 8 failed in
this run, so no booking is stale. The "reason recorded" column quotes the
comment beside each entry in `test/qt3-driver.lisp`. The "reader route"
column is `scripts/gr1-reader-route.lisp`: the booked sets and
ser/method-html re-run with `*qt3-xqueryx-root*` bound to an empty
directory, so each XQuery case is read from its own text ([xr]).

| set | case | reason recorded | class | reader route |
|---|---|---|---|---|
| fn/xml-to-json | xml-to-json-065 | FOJS0006 raised for an `escaped` attribute on a map: "A SPEC QUESTION, not a defect (U2, 2026-10-09)": the F&O 3.1 C.2 schema's mapType against bug 30077's later resolution | design call waiting (section 5 D3) | fails |
| prod/AxisStep.ancestor-or-self | K2-ancestor-or-selfAxis-1, -2, -4 | "the CORPUS XQueryX is a stale conversion (no <out> wrapper) — the case's own text passes on the reader route" | corpus conversion stale | passes (all three) |
| prod/CastExpr.derived | cbcl-cast-derived-001 | FORG0001: "the ordered facets refuse every gregorian type by design (XSD::PARSE-TEMPORAL-BOUND-LIKE)" | design call waiting (D3) | fails |
| prod/ForClause | ForExprType057 | the case was changed to wrap its FLWOR in `document{…}`; "the conversion predates that and returns the three text nodes bare" | corpus conversion stale | passes |
| prod/InstanceofExpr | instanceof117 | two static errors, XPST0017 and XPST0051; the catalogue lists XPST0051 alone. XQuery 3.1 §2.3.1 Kinds of Errors (id-kinds-of-errors): "If more than one error is present, or if an error condition comes within the scope of more than one error defined in this specification, then any non-empty subset of these errors may be reported." | arbitrated disagreement with the catalogue | fails (same code) |
| misc/CombinedErrorCodes | XPTY0019_3 | booked 2026-10-10 (H2): the engine raises XPTY0018, "If the multiple evaluations of E2 return at least one node and at least one non-node, a type error is raised [err:XPTY0018]"; the catalogue lists XPTY0019 only | arbitrated disagreement (the same XQuery 3.1 §2.3.1 sentence) | fails (same code) |

The spec sentences of the two codes, by `:error-definition`: XQuery 3.1
XPTY0018 "It is a type error if the result of a path operator contains
both nodes and non-nodes."; XPTY0019 "It is a type error if E1 in a path
expression E1/E2 does not evaluate to a sequence of nodes."

By class: 4 stale corpus conversions, 2 design calls, 2 arbitrated
disagreements. No booked engine defect remains: the five of 11 October
(fn-transform-19, K2-ComputeConAttr-55, -56, Serialization-text-15,
K2-Serialization-15) pass, and nscons-040 passes.

### 1.3 Every failing case outside the gate, by cause

21 failures: 4 in the XPath route of booked-only sets, 17 in
ser/method-html.

| cause | spec sentence (by spec-queries) | cases | class |
|---|---|---|---|
| ser/method-html, [xq] route serializes "" | — | 15: Serialization-html-5, -6, -7, -8, -9, -10, -11, -12, -13, -14, -15, -16, -17, -43, -44. On the reader route all 15 pass (`scripts/gr1-reader-route.lisp`: method-html 62 pass, 2 fail). | corpus conversion empty (D2) |
| ser/method-html, case-insensitive suppress-indentation / MathML | Serialization 3.1 §7.4.3 HTML Output Method: the indent and suppress-indentation Parameters | 2: -56, -57 ([xr]) | design call waiting (D1) |
| fn:transform, XPath route of a booked-only set | F&O 3.1 §16.3.2 fn:transform; no single sentence assigned | 3: fn-transform-27 (assert-false, got true), -42 (static base URI assert), -err-6 (FOXT0002 missing) | unclassified (3) |
| fn:sort, assert-xml over a whitespace text node | — | 1: app/Walmsley d1e74610 (expected 5 children, got 4) | unclassified (1) |

**Unclassified: 4 of 21.**

### 1.4 Skips by reason and owner

The method is Intel G4's, re-run as on 11 October: each case is
classified by the driver's own decision (the `qt3-case-applicability`
verdict and the dependency it rests on, then the band switch, then the
XQueryX or reader source, then a runtime SKIP line). The per-case skips
sum to the per-set skip counts. "Gated" means judged by the main pass or
the booked suite. Source: `scripts/summary.py` over `tsv/qt3-cases.tsv`.

| owner | reason | gated | ungated |
|---|---|---|---|
| corpus | spec XQ10 | 115 | 2 |
| engine | feature staticTyping | 75 | 0 |
| corpus | xsd-version 1.0 | 23 | 14 |
| engine | feature namespace-axis (36 pass when run, below) | 36 | 0 |
| engine | xml-version 1.1 | 27 | 6 |
| corpus | satisfied="false" twin: fn-load-xquery-module | 16 | 0 |
| corpus | other XPath versions (8 spec values) | 36 | 0 |
| driver | runtime: an assertion inside all-of could not be evaluated | 11 | 1 |
| corpus | spec XQ10 XQ30 / XQ30 | 10 | 2 |
| corpus | satisfied="false" twins: fn-transform-XSLT 3, typedData 2, collection-stability 2, serialization 2, fn-transform-XSLT30 1 | 5 | 5 |
| driver | feature remote_http, declined by the harness | 2 | 0 |
| engine | unicode-normalization-form FULLY-NORMALIZED | 2 | 0 |
| engine | runtime: memory limit (misc/JsonTestSuite, deep nesting) | 2 | 0 |
| corpus | xml-version 1.0:4- | 2 | 0 |
| corpus | unicode-version 7.0 2, 6.2 1, 6.0 1, 5.2 1 | 5 | 0 |
| engine | default-language fr-CA (the default language is a fixed constant) | 1 | 0 |
| **totals** | driver 13 / 1, engine 143 / 6, corpus 212 / 23 | **368** | **30** |

The 388 driver skips of 11 October (XQuery cases of gated sets that no
band list ran, and cases the XPath parser refused with the reader not
tried) are 0 on this base: no case is skipped for either reason, so the
11 October `scripts/gr1-bandon.lisp` measurement had nothing to run.

**The 12 driver runtime skips.** 11 are fn/json-to-xml cases (-003 to
-009, -012, -013, -014, -016), a gated set. `scripts/leads-probe3.lisp`
shows the conjunct the driver cannot evaluate: `assert-type
document-node(element(j:array))` "type not resolvable", and `assert
$result/*/*[1] instance of element(j:number,xs:untyped)` an
XPATH-STATIC-ERROR. The case's environment `json-ns` declares the prefix
`j`. Evaluated directly with `j` declared (`scripts/leads-probe2.lisp`),
every conjunct of json-to-xml-003 answers as the case expects. XPath 3.1
defines the static context's namespaces: "Statically known namespaces.
This is a mapping from prefix to namespace URI that defines all the
namespaces that are known during static processing of a given
expression." (XPath 3.1, static_context.) Lead L1. The twelfth, fn-transform-43 (ungated), fails
inside `parse-xml($result?($key))` with a SIMPLE-ERROR: unclassified.

**The 36 namespace-axis skips, run.** `scripts/gr1-nsaxis.lisp` ran the
10 sets holding them with "namespace-axis" removed from
`*qt3-unsupported-features*` (a scratch binding; no driver edit), band
on: **36 pass, 0 fail** (`raw/gr1-nsaxis.out`). The engine has the
feature; the decline is the driver's. This is what the backlog item
`docs/backlog/namespace-axis-declarations.xhtml` asks to measure (section
5 D8).

### 1.5 The sets outside the gate

`scripts/gr1-app.lisp` narrowed each set's case list to one case by
encapsulating `qt3-children`, ran it band on under
`sb-ext:with-timeout 120`, and recorded bytes consed (Intel G0's method).
Seconds are recorded in `tsv/qt3-app.tsv` but are not reported as
timings.

| case | outcome | MB consed |
|---|---|---|
| Demos sudoku | pass | 481 |
| Demos currencysvg | pass | 11,374 |
| Demos itunes | pass | 105,603 |
| Demos raytracer | pass | 2,238 |
| Demos RexParser | pass | 45 |
| CatalogCheck Catalog001 | pass | 1,085 |
| CatalogCheck Catalog002–014 (13) | all pass | 200–1,578 each |

On 11 October itunes and Catalog001 did not finish inside the same
120 s limit. On this run itunes finished in 89.7 s of the 120 and
allocated 105,603 MB; it is the case a gate would weigh before listing
app/Demos (D14).

## 2. XSLT 3.0, the whole suite

**How it was run.** `tools/xslt30-survey.sh` uses a 24,576 MB heap and one
image for all 234 sets. `scripts/gr2.sh 30 1` ran the same per-set call,
`run-xslt30-test-set NAME :verbose t`, under the same heap and warm-up,
in **one** image for all 234 sets (184 s; 11 October needed four images).
A dependence between sets in one image would therefore be in these
figures. `scripts/parse_xslt.py` writes `tsv/xslt30-cases.tsv` and
`tsv/xslt30-sets.tsv`.

**Totals: 14,600 cases, 11,814 pass, 19 fail, 2,767 skip** — the 11
October figures exactly.

### 2.1 What the gate runs, against what the survey runs

| listing | sets | cases | pass | fail | skip | ceiling sum | slack (ceiling − measured) |
|---|---|---|---|---|---|---|---|
| `*xslt30-gate-sets*` (fail 0 required) | 35 | 1,879 | 1,751 | 0 | 128 | — | — |
| `*xslt30-ceiling-sets*` only | 170 | 9,482 | 9,271 | 19 | 192 | 19 | 0 |
| survey only | 29 | 3,239 | 792 | 0 | 2,447 | — | — |

`*xslt30-ceiling-sets*` has 201 entries: the 170 above, and 31 sets that
are also gate sets, each with ceiling 0. 16 ceilings are above 0, and
each equals its set's measured failures (expose 1, evaluate 1,
extension-functions 1, merge 1, package 1, sf-reverse 1, si-copy 1,
si-element 1, si-fork 2, static 2, strip-space 1, sx-MapExpr 1,
type-functions 1, error 1, load-xquery-module 1, docbook 2). The 29
survey-only sets hold 2,447 skips: unicode-90 (1,460), regex-syntax-xslt20
(987).

### 2.2 Every failing case, by cause

The same 19 names as on 11 October; each is now under a ceiling. The
sentences are this report's queries (`scripts/spec-probe.lisp`).

| case | measured | spec sentence (spec-queries) | class |
|---|---|---|---|
| si-fork-814, sx-MapExpr-007 | XQDY0137 where XTDE3365 is expected | XQuery 3.1 error XQDY0137: "No two keys in a map may have the same key value."; XSLT 3.0 error XTDE3365: "A dynamic error occurs if the set of keys in the maps resulting from evaluating the sequence constructor contains duplicates." | arbitrated (the expression is an XPath map constructor) |
| static-013 | XTTE0590 where XTDE0050 is expected | XSLT 3.0 XTDE0050: "…declares a visible stylesheet parameter that is explicitly or implicitly mandatory, and no value for this parameter is supplied…"; XTTE0590: "the conversion of the supplied value of a parameter to its required type fails" | arbitrated |
| extension-functions-0105 | XTSE0085 where XTSE0800 is expected | XSLT 3.0 XTSE0085: "It is a static error to use a prefix bound to a reserved namespace in the [xsl:]extension-element-prefixes attribute" | arbitrated |
| load-xquery-module-001 | FOQM0002 where XQST0059 or FOQM0006 is expected | F&O 3.1 FOQM0006: "Raised by fn:load-xquery-module if no XQuery processor is available supporting the requested XQuery version (or if none is available at all)." | arbitrated |
| expose-927 | XTSE0280 where XTSE0020 is expected | XSLT 3.0 XTSE0280 (a prefix with no namespace node) | the suite is inconsistent with strip-space-002 |
| package-021err | XTSE0020 where XTSE3050 is expected | XSLT 3.0 XTSE3050 (homonymous components accepted twice) | arbitrated (the used package's own invalid name) |
| static-027, type-functions-0503, strip-space-009 | a value; a missing XTSE0770; `/ok` absent | XSLT 3.0 XTSE0770 (two xsl:function declarations, same name, arity and precedence) | the test says the spec is unclear or silent |
| sf-reverse-001, si-fork-953, si-copy-023, si-element-023 | order; a missing XTSE3430; `xs:untyped` | XSLT 3.0 XTSE3430: "…unless the user has indicated that the processor is to handle this situation by processing the stylesheet without streaming…" | arbitrated against Saxon-EE streaming |
| evaluate-048, error-1160a | FODC0002: https:/http: URIs are not retrieved | XSLT 3.0 XTDE3160, XTDE1160 | environment (network) |
| merge-077 | XTDE2220 where XTDE3490 is expected | XSLT 3.0 XTDE2220: "…contains two items that are not correctly sorted according to the merge key values…" | decided by David (2026-10-06 notes) |
| docbook-001, docbook-002 | XTDE1425 (exsl:node-set); a count | — | decided by David (EXSLT not needed) |

### 2.3 Skips by reason and owner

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

## 3. The 4.0 corpora

**What can run them today.** No gate list holds either corpus
(`tools/verify-everything.lisp`, `+required-corpora+`'s docstring). No
driver file was edited; each switch is bound in the scratch scripts.

- **QT4** (`scripts/gr3-qt4.lisp`, 8,192 MB heap, all 645 sets in one
  image, 271 s): the QT3 driver with
  - `*qt3-base-path*` set to the qt4tests cache;
  - `*qt3-xqueryx-root*` set to an empty directory (QT4 ships no
    XQueryX, so each XQuery case takes the reader);
  - `+engine-xpath-version+` and `+engine-xquery-version+` set to 40;
  - `ck:*language-version*` bound to `:4.0`, the host opt-in for 4.0
    (`ck:language-version-for`: "Either selects 4.0 and neither
    deselects it"), so the 4.0 functions resolve and the XPath cases,
    which carry no version declaration, run as 4.0;
  - `*qt3-run-xquery-band*` T, and a 120 s limit per set (no set reached
    it).
  - Run B also binds `*qt3-set-spec-dependencies*` T. The driver has had
    this switch since 2026-10-10 (K7); on 11 October run B encapsulated
    `qt3-set-feature-dependencies` instead. The switch differs in one
    rule: a case's own spec replaces its set's.
- **XSLT 4.0** (`scripts/gr2.sh 40 1`, 24,576 MB heap, all 250 sets in
  one image, 198 s): the XSLT 3.0 driver with `*xslt30-root*` set to the
  xslt40-test cache and `+engine-xslt-version+` set to 40.
  `ck:*language-version*` is **not** bound, which is the change from 11
  October: since 2026-10-14 a stylesheet's own version selects 4.0
  (`ck:language-version-for`, `xslt-40-compile-p`), and binding `:4.0`
  would force 4.0 on version="3.0" stylesheets. This is how
  `intel-x6-version-bookings-report` (test/xqueryx-tests.lisp) runs the
  corpus. The failures that decision causes are booked in
  `+intel-x6-version-bookings+` (143 rows), reason "the corpus assumes a
  processor-level 4.0; this engine honours the stylesheet's version
  (David, 2026-10-14)". `scripts/x6-bookings.lisp` dumps the rows to
  `tsv/xslt40-x6-bookings.tsv`; all 143 failed in this run (none stale).

**Draft versions.** The qt4tests checkout is commit `c459fa05`, dated
2026-08-19; its catalogue says only `version="4.0"`. The xslt40-test
checkout is `6e8fd81c`, dated 2026-08-05. specs/ holds the QT4CG
Editor's Drafts of **15 September 2026**, retrieved 2026-09-20 (the
`{xml-fix}` header of `specs/xpath-40.xml`). These are the same three as
on 11 October. The mismatch still shows as a cause of its own: 92 QT4
cases call built-in record constructors (`fn:dateTime-record` 85,
`fn:sort-key-record` 3, `fn:array-sort-key-record` 2,
`fn:division-record` 1, `fn:validation-result-record` 1), 15 call
`fn:put` and 11 `fn:function-identity`, none of which the tracked F&O
4.0 declares.

### 3.1 QT4: per family

Run A: 40,200 pass, 3,274 fail, 1,312 skip. Run B: 40,198 pass, 3,276
fail, 1,312 skip. They differ in K2-ExtensionExpression-9 and -10, which
pass in A through the XPath parser's XPST0003 and fail in B on the
reader, which raises XPST0081 (lead L5). Per family, run B, with 11
October's run B beside it (pass / fail / skip):

| family | sets | cases | 2026-10-11 | 2026-10-15 |
|---|---|---|---|---|
| fn | 236 | 16,382 | 11,179 / 3,360 / 1,843 | 14,917 / 850 / 615 |
| prod | 131 | 14,294 | 11,950 / 837 / 1,507 | 13,540 / 334 / 420 |
| op | 85 | 4,692 | 4,314 / 166 / 212 | 4,570 / 25 / 97 |
| misc | 15 | 3,026 | 842 / 1,662 / 522 | 2,771 / 173 / 82 |
| app | 21 | 2,983 | 2,211 / 409 / 350 (+13 not run) | 2,878 / 104 / 1 |
| upd (XQuery Update) | 40 | 815 | 5 / 783 / 27 | 5 / 783 / 27 |
| bin (EXPath Binary) | 31 | 646 | 0 / 643 / 3 | 0 / 646 / 0 |
| array | 31 | 494 | 315 / 97 / 82 | 469 / 22 / 3 |
| ser | 7 | 463 | 310 / 96 / 57 | 327 / 79 / 57 |
| map | 15 | 347 | 233 / 65 / 49 | 342 / 2 / 3 |
| file (EXPath File) | 1 | 250 | 0 / 237 / 13 | 0 / 250 / 0 |
| xs | 14 | 213 | 184 / 20 / 9 | 200 / 6 / 7 |
| math | 18 | 181 | 178 / 2 / 1 | 179 / 2 / 0 |

Skips in run B by owner:

| owner | cases | what they are |
|---|---|---|
| engine | 454 | XML 1.1 309, staticTyping 104, namespace-axis 36, FULLY-NORMALIZED 2, memory limit 2, default language 1. No case is now skipped as parse-refused by both front ends (3,031 on 11 October): such a case runs on the reader and fails. |
| driver | 34 | an assertion inside all-of the driver cannot evaluate 31 (fn/parts-of-dateTime 12, fn/json-to-xml 11, prod/ChoiceItemType 4, fn/parse-html 3, fn/transform 1); an assert-type naming a 4.0 built-in record type the driver cannot resolve 3 (fn:compiled-regex-record 2, fn:division-record 1) |
| corpus | 824 | 3.x-only cases and satisfied="false" twins |

Per-case figures: `tsv/qt4-cases.tsv` (A), `tsv/qt4-b-cases.tsv` (B).

### 3.2 XSLT 4.0

**13,793 cases, 12,036 pass, 459 fail (143 booked, 316 unbooked), 1,298
skip.**

Skips:
- **corpus 1,289**: the XSLT 2.0 set 987; XSLT 2.0-only 111; XSLT
  3.0-only 55; XSLT 2.0/3.0 49; XSLT 1.0/2.0 21, 1.0 1; the twins and
  implementation-defined choices as in section 2.3.
- **engine 8**: "unimplemented: xsl:array is not implemented yet" 6, plus
  the two processor options.
- **driver 1**: document-4045, whose assertion `.out = 'false'` the
  driver's parser refuses (XPATH-PARSE-ERROR).

Failures by kind (`scripts/gr3_xslt40.py`, `tsv/xslt40-features.tsv`;
the first rule over the failure message wins):

| kind | cases | booked (version decision) | unbooked |
|---|---|---|---|
| runs, wrong answer | 290 | 77 | 213 |
| a function in the fn namespace not found | 42 | 10 | 32 |
| new XSLT 4.0 elements (xsl:array 18, xsl:record 16, xsl:array-member 2) | 36 | 7 | 29 |
| XPath 4.0 syntax (in expressions and patterns) | 33 | 9 | 24 |
| 4.0 regex syntax (FORX0002 on a 4.0 pattern) | 26 | 26 | 0 |
| missing 4.0 refusals | 16 | 1 | 15 |
| new attributes and values (xsl:map/@duplicates 7, xsl:text/@select 2, xsl:map/@select 2, …) | 15 | 13 | 2 |
| extension instruction without fallback | 1 | 0 | 1 |

The functions the "not found" messages name are fn:map-for-key 8, array:members 7, fn:apply-templates 5,
fn:current-merge-key-array 4, fn:character-map 3, fn:divide 3,
fn:triple 2, fn:regex-groups 2, fn:code 1, fn:sum (arity 3) 1,
fn:count-elements 1, and others of 1–3 cases (all in
`tsv/xslt40-features.tsv`). Some are XSLT 4.0 functions
(fn:apply-templates, fn:character-map, fn:current-merge-key-array); the
rest were not checked against a catalogue of F&O 4.0 and XSLT 4.0
functions and are unclassified.

### 3.3 Failures and skips by the 4.0 feature they need

**Method.** `scripts/gr3_features.py` classifies each non-passing QT4
case in run B by the first rule that applies:
1. a failure message naming an unknown function;
2. a call, in the query text, to an F&O 4.0 function the engine does not
   resolve under `:4.0`;
3. a front-end refusal, attributed to a syntax construct by a pattern
   over the query text (a heuristic: the first matching pattern wins,
   and the rest are "syntax: other");
4. the version declaration;
5. a regex compile error;
6. otherwise, "runs, wrong answer" by set.

Each case's full text, and both front ends' refusals under `:4.0`, are
in `raw/qt4-queries-full.tsv`. The engine's answer for every F&O 4.0
signature is in `raw/qt4-fn40.tsv`.

The 4,588 non-passing QT4 cases (run B) by kind:

| kind | 2026-10-11 | 2026-10-15 |
|---|---|---|
| version and feature skips (not 4.0 features) | 1,293 | 1,312 |
| runs, wrong answer: a changed 3.1 behaviour or a new function's semantics | 1,214 | 1,271 |
| functions F&O 4.0 does not declare (EXPath bin:/file:, record constructors, test-local) | 923 | 1,041 |
| 4.0 syntax refused (including XQuery Update) | 3,691 | 900 |
| F&O 4.0 function not defined | 5,689 | 61 |
| a 3.1 function whose 4.0 arity or signature is refused | 242 | 3 |
| not run | 13 | 0 |

#### QT4 syntax the readers refuse (heuristic construct, first match)

| construct | cases | e.g. |
|---|---|---|
| XQuery Update Facility (insert/delete/replace/rename/copy-modify) | 753 | variable-declaration-001, variable-declaration-002 |
| syntax: other | 66 | path103, path111 |
| mapping arrow =!> | 17 | fn-innermost-100, fn-outermost-100 |
| method call =?> | 13 | method-001, method-002 |
| try ... finally | 12 | try-finally-001, try-finally-002 |
| QName literal #name | 11 | compare-QName-05, JAxes-327 |
| keyword argument name := value | 11 | JAxes-325, JAxes-326 |
| enum type | 5 | JAxes-320, JAxes-321 |
| map constructor without the map keyword | 4 | fn-jposition-009, nscons-046 |
| record type / declare record | 4 | JAxes-310, JAxes-311 |
| inline function with keyword fn(...) | 2 | trans-closure-025, Keywords-fn-transitive-closure-1 |
| lookup with expression / other ? form | 1 | Lookup-413 |
| string template `...{}...` | 1 | fo-test-map-build-013 |

#### QT4 functions defined in 3.1 whose 4.0 arity or signature is refused

| function | cases | e.g. |
|---|---|---|
| fn:format-date | 1 | format-date-inpt-er4a |
| fn:format-dateTime | 1 | format-dateTime-inpt-er4a |
| fn:format-time | 1 | format-time-inpt-er4a |

The rule above sees only a refusal that names the function. Two changed
signatures surface as "runs, wrong answer" instead (next table):
fn:deep-equal's third argument as an options map (134 cases of
fn/deep-equal raise "[FOTY0013] a map has no typed value; it cannot be
atomized") and fn:replace's replacement as a function (67 cases of
fn/replace raise "[FOTY0013] a function item has no typed value").

#### QT4 cases that run and answer wrongly, by set (largest 25)

| set | cases | e.g. |
|---|---|---|
| fn/deep-equal.xml | 161 | K2-SeqDeepEqualFunc-20a, K2-SeqDeepEqualFunc-22a |
| misc/Subtyping.xml | 112 | subtyping-001, subtyping-002 |
| fn/serialize.xml | 73 | serialize-xml-107-40, serialize-xml-120-40 |
| fn/replace.xml | 69 | fn-replace-100, fn-replace-101 |
| app/fo-spec-examples.xml | 61 | fo-test-fn-format-integer-011, fo-test-fn-format-integer-012 |
| ser/method-csv.xml | 26 | Serialization-csv-1, Serialization-csv-2 |
| fn/parse-xml.xml | 26 | parse-xml-008a, parse-xml-008b |
| ser/method-xml.xml | 22 | Serialization-xml-05, Serialization-xml-06 |
| fn/unparsed-text.xml | 22 | fn-unparsed-text-040a, fn-unparsed-text-040b |
| prod/SequenceType.xml | 20 | built-in-record-type-002, built-in-record-type-003 |
| fn/format-number.xml | 20 | numberformat-40-87, numberformat-40-88 |
| misc/BuiltInKeywords.xml | 19 | Keywords-fn-divide-decimals-1, Keywords-fn-matching-segments-1 |
| prod/MapConstructor.xml | 18 | MapConstructor-010a, MapConstructor-011a |
| prod/ItemTypeDecl.xml | 18 | itemTypeDecl-024, itemTypeDecl-029 |
| misc/HtmlTestSuite.xml | 18 | html-test-0077, html-test-0443 |
| fn/path.xml | 18 | path065, path100 |
| fn/xml-to-json.xml | 17 | xml-to-json-018, xml-to-json-019 |
| fn/doc.xml | 17 | fn-doc-40-010, fn-doc-40-011 |
| fn/parse-json.xml | 16 | fn-parse-json-065a, fn-parse-json-709 |
| fn/format-integer.xml | 15 | format-integer-40-001, format-integer-40-002 |
| ser/method-adaptive.xml | 14 | Serialization-adaptive-02a, Serialization-adaptive-19a |
| prod/Predicate.xml | 14 | predicate-400, predicate-401 |
| fn/timezone-from-dateTime.xml | 14 | fn-timezone-from-dateTime-40-01, fn-timezone-from-dateTime-40-02 |
| fn/xsd-validator.xml | 13 | xsd-validator-016, xsd-validator-025 |
| fn/doc-available.xml | 12 | fn-doc-available-40-010, fn-doc-available-40-013 |

(164 labels, 1,271 cases in all.) Four sets have one dominant message:
- fn/deep-equal: 134 of 161 raise FOTY0013 on a map (the 4.0 options
  argument).
- misc/Subtyping: all 112 raise FOQM0002 "no library module with target
  namespace http://www.w3.org/qt4cg/compare-inline": the corpus module
  `misc/Subtyping/compareTypes.xquery` calls
  `load-xquery-module('http://www.w3.org/qt4cg/compare-inline',
  map{'content': $final-module})`, the 4.0 `content` option.
- fn/replace: 67 of 69 raise FOTY0013 on a function item (the 4.0
  function replacement).
- fn/serialize: 24 of 73 call bin:unpack-double, an EXPath Binary
  function.

#### QT4 calls to functions F&O 4.0 does not declare

| kind | cases | functions |
|---|---|---|
| EXPath Binary | 645 | bin:decode-string (79), bin:to-octets (60), bin:infer-encoding (37), bin:unpack-unsigned-integer (37), bin:unpack-integer (34), bin:pack-integer (26), bin:unpack-double (25), bin:unpack-float (25), bin:rotate (22), … (all in `tsv/qt4-b-features.tsv`) |
| EXPath File | 246 | file:delete (126), file:exists (17), file:write-text (13), file:write (8), file:write-text-lines (8), … |
| built-in record constructors (names not in the tracked F&O 4.0) | 92 | fn:dateTime-record (85), fn:sort-key-record (3), fn:array-sort-key-record (2), fn:division-record (1), fn:validation-result-record (1) |
| a record constructor the query declares (`declare record`) | 16 | local:info (8), person (3), local:point (2), coord (2), local:R (1) |
| fn: names not in the tracked F&O 4.0 | 26 | fn:put (15), fn:function-identity (11) |
| other names the engine does not find | 16 | function-identity (4), local:x-type (3), local:continent (2), local:count (2), local:city (1), local:num (1), color (1), gnode (1), s:gYearMonth (1) — unclassified |

#### Every F&O 4.0 fn:/map:/array:/math: function that does not resolve under :4.0

Declared and unresolved: 6. Called by the catalogue: 5; never called:
fn:median. Calls = cases whose query text calls it by name or reference;
not passing = of those, the cases that did not pass in run B.

| function | calls | not passing |
|---|---|---|
| fn:function-annotations | 28 | 24 |
| fn:invisible-xml | 16 | 16 |
| array:of-members | 12 | 12 |
| array:members | 12 | 12 |
| fn:location | 1 | 1 |

fn:function-annotations is approved and waits for a warm-image restart
(David, 2026-10-15).

## 4. The other corpora and the conformance-like suites

**How they were run.**
- `scripts/gr4-other.lisp` calls each suite exactly as
  `tools/verify-everything.lisp` does, each in its own handler.
- `scripts/gr4-sparql.lisp` runs each manifest of `*manifest-ceilings*`
  as `run-manifest-ceilings` does and records it by name
  (`tsv/other-sparql-manifests.tsv`).
- `scripts/gr4-speedo-xspec.lisp` runs `(xt-speedo:run :without-saxon t
  :runs 1 :timeout 60)`: outcomes, not timings.
- `scripts/gr4-xspec.lisp` loads `test/xspec-driver.lisp` by path; no
  system holds it.

| corpus / suite | what it is | how it is run | outcome | gate |
|---|---|---|---|---|
| rdf-tests RDF/XML 1.1 | W3C rdf11/rdf-xml manifest | `rdf-suite:run-rdfxml-suite` | 166 pass, 0 fail | yes (rdfxml-conformance) |
| rdf-tests Turtle 1.1 | rdf11/rdf-turtle | `run-turtle-suite` | 313 pass, 0 fail | yes |
| rdf-tests N-Triples 1.1 | rdf11/rdf-n-triples | `run-ntriples-suite` | 70 pass, 0 fail | yes |
| rdf-tests SPARQL, curated | 11 named DAWG tests | `sparql-dawg:run-curated` | 11 pass | yes (sparql-dawg-curated) |
| rdf-tests SPARQL, manifests | 69 DAWG manifests (SPARQL 1.0, 1.1, 1.2) | `sparql-dawg:run-manifest-ceilings` | 1,202 tests: 940 pass, 210 fail, 52 error; every manifest exactly at its ceiling (69/0). The 17 manifests with a failure or error: sparql12 syntax-triple-terms-positive 92 of 95 fail, eval-triple-terms 37 of 37 error, sparql11 entailment 32 of 70, sparql10 syntax-sparql3 21 of 51, sparql11 syntax-query 19 of 92, sparql12 lang-basedir 9 of 11, sparql10 syntax-sparql4 8 of 12, sparql11 service 7 of 7 (error), syntax-update-1 7 of 54, sparql12 codepoint-escapes 6 of 8, version 6 of 9, expression 5 of 5 (error), sparql10 syntax-sparql1 4 of 81, sparql11 csv-tsv-res 3 of 3 (error), syntax-fed 3 of 3, functions 2 of 68, sparql12 rdf11 1 of 3. | yes, by manifest ceiling |
| rdf-tests, not read by any suite | rdf11: rdf-n-quads, rdf-trig, rdf-mt; rdf12: every manifest; SPARQL 1.1: protocol, http-rdf-update, service-description; SPARQL 1.2: syntax. (Not re-counted: the 11 October enumeration of their mf:action entries stands as that report's figure.) | — | not run | no |
| XT-Speedo | 130 XSLT transformations, one assertion each | `tools/xt-speedo.lisp`, ours only | 107 success, 3 wrong answer (map-wordmap4-1, -4-4, -5-1), 20 failure. Of the 20: 15 are XPST0003 on `:=` inside `map{ … := … }`, alongside `map:new` — the map syntax of the XSLT 3.0 drafts before the Recommendation, in version="3.0" stylesheets (the 11 October report called this XPath 4.0 keyword-argument syntax; it is not); 2 XTDE3365 (map-datemap2-1, -2-4), 2 XTSE0010 on xsl:iterate's xsl:on-completion position (map-datemap3-1, -3-4), 1 "recursion depth limit (1454) exceeded" in xquery-lexer-test (lead L6). | no |
| XSpec | 820 `.xspec` files | `parse-xspec-file`: the driver is a parser only, and no runner exists | 820 parse, 3,485 scenarios, 154 pending | no |
| xsd suite | the project's XSD unit suite | `xsd-test:run-xsd-tests` | 708 pass, 0 fail | yes (xsd-test) |
| RELAX NG | jing-trang spectest / compacttest | `relaxng-spectest:run`, `relaxng-compacttest:run` | 965 / 0, 87 / 0 | yes |
| Schematron | the conformance cases, the 2025 cases, the edition deltas | `schematron-conformance:run` (two directories), `schematron-editions:check` | 48 / 0, 31 / 0, 43 / 0 | yes |
| regex | — | the conformance cases live with the engine: QT3 fn/matches.re and its sibling sets (section 1), XSLT 3.0 regex, regex-syntax and regex-classes (section 2). heddle's own suite (`heddle-tests:run`, run read-only) is unit-level. | heddle: 549 passed, 0 failed | QT3/XSLT sets: yes; heddle: its own |

## 5. Decisions waiting on David

Each entry gives the question, the cases it blocks, the options with what
each changes, and where the fuller discussion is. The status column is
this run's measurement.

### 5.1 Open

| # | question | cases blocked (status on this base) | options and what each changes | fuller discussion |
|---|---|---|---|---|
| D1 | Serialization 3.1 §7.4.3 HTML Output Method: the indent and suppress-indentation Parameters — match suppress-indentation / cdata-section-elements names case-insensitively for the HTML method? -57 (MathML) asks for more than the Recommendation's matching rules. Being answered now. | ser/method-html Serialization-html-56, -57: both fail ([xr]) | (a) case-insensitive matching for HTML-method names: -56 can pass; (b) also -57's MathML reading: goes beyond the REC; (c) leave both | test/qt3-driver.lisp; section 1.3 |
| D2 | The empty or stale corpus XQueryX conversions: route those cases to the text reader, or leave them? | ser/method-html: 15 [xq] cases serialize "" (-5 … -17, -43, -44); on the reader route all 15 pass (method-html 47/17 → 62/2). Booked: AxisStep.ancestor-or-self K2-…-1, -2, -4 and ForClause ForExprType057, all four passing on the reader route. | (a) a per-case catalogue revision routing each named case to the reader: 4 bookings retire, method-html goes 47/17 → 62/2; (b) the driver prefers the reader wherever both exist: changes the reader-vs-translator differential's role; (c) leave them | `*qt3-xquery-band-booked*` comments; sections 1.2, 1.3 |
| D3 | Two named cases, each a reading of the spec: the gDay ordered facet (cbcl-cast-derived-001); xml-to-json-065 (which F&O version the case is for). The computed-constructor IR mark: no case or ledger entry names it on this base. | cbcl-cast-derived-001, xml-to-json-065: booked, failing. nscons-040 (11 October's third case) passes. | each case: book as arbitrated (the booking's reason stands), or change the owner it names: XSD::PARSE-TEMPORAL-BOUND-LIKE for gDay; F&O 3.1 §17.5.4's schema for xml-to-json-065 | the booking comments |
| D5 | A validated document as byte slices: NODE-CONTENT-OCTETS answers nothing for a piece node. | no corpus case | the four options written in the narrative | narrative 2026-10-10-qt3-scaffold-sources (QS4) |
| D6 | The scaffold scanner's per-attribute allocation: the representation of an attribute entry. | no corpus case; a performance question | the narrative's levers | narratives 2026-10-10-scaffold-simd, 2026-10-10-per-value-overhead |
| D7 | Claiming enumeration, ID and IDREF values on the validator's octet route. | no corpus case; measured reach small | enumeration: members as octets in the facet compiler; ID/IDREF: an octet-keyed ID table | narrative 2026-10-10-per-value-overhead (PF5) |
| D8 | Features the engine lacks, other than XML 1.1 (decided, 5.2): claim them or keep skipping? | **namespace axis**: QT3 36 skipped, and all 36 pass when the driver's decline is lifted (section 1.4); QT4 36 skipped. **staticTyping**: QT3 75, QT4 104 (the flag is off for a measured reason). **FULLY-NORMALIZED**: QT3 2, QT4 2. **A default language other than the constant**: QT3 1, QT4 1. | namespace axis: drop "namespace-axis" from `*qt3-unsupported-features*` (36 QT3 skips become 36 passes, and the driver agrees with the engine's own declaration); the others: implement, or keep the skip | docs/backlog/namespace-axis-declarations.xhtml; docs/backlog/static-typing-feature.xhtml; docs/static-typing-scope.md |
| D10 | Import the F&O-namespace schemas for `import schema` (XQuery 3.1 §4.11 Schema Import). | none fails today | the x86-64 Linux machine's three options: import both and ignore hints; import both when no hint; leave | the x86-64 Linux machine O-queue report, O4 |
| D12 | Judge the XPath route of the sets that are only booked. | 209 cases in 33 sets run and judged by nothing: 205 pass, 4 fail (fn-transform-27, -42, -err-6; app/Walmsley d1e74610) | (a) add the clean sets to `*qt3-implemented-sets*` and book or fix the 4; (b) leave them unjudged | section 1.1 |
| D14 | app/Demos and app/CatalogCheck: list them? | all 19 cases pass; itunes allocates 105,603 MB and finished in 89.7 s of a 120 s limit | (a) list both sets; (b) a per-case skip for itunes; (c) leave both ungated | section 1.5 |
| D15 | The 4.0 corpora: gate them? | QT4: 40,198 pass of 44,786; XSLT 4.0: 12,036 of 13,793. Reading the set-level spec dependency (`*qt3-set-spec-dependencies*`) now changes 2 cases (section 3.1). | (a) a gate list of 4.0 sets that pass, under `:4.0` for QT4 and under the stylesheet's version for XSLT 4.0 (with the 143 version bookings); (b) leave them ungated | sections 3.1, 3.2 |
| D16 | Tooling: the structure editor's whole-form replace dropping a `#+` line above a defun, and its not addressing an unnamed top-level `(setf …)` form. | — (not measured by this report) | fix the editors; or keep the text-script fallback | the queue brief |
| D17 | The gate: the performance ratchet skipped whenever a gate host is loaded; code-dom-lossless's clgrep cells not running on one host; the sharded gate never running its suites in one image. | — (not measured by this report). This report's XSLT 3.0 survey did run in one image (section 2). | per item | the queue brief; the x86-64 Linux machine O1 report |
| D18 | (new) The QT3 driver's assertion context: give assertions the environment's declared namespaces? | QT3 fn/json-to-xml: 11 gated cases skip as "an assert could not be evaluated"; QT4 31 skip the same way (section 3.1) | a driver change (lead L1): the 11 QT3 cases run and are judged; or leave them as skips | section 1.4 |

### 5.2 Decided since 11 October (not waiting)

| decision | date | what it settles here |
|---|---|---|
| XML 1.1 is claimed | 2026-10-14 | the 33 QT3 and 309 QT4 xml-version 1.1 skips are a feature to build, not a choice; the x86-64 Linux machine is measuring it with the W3C XML Conformance Test Suite (1.0 and 1.1) |
| XSLT 4.0 behaviour follows the stylesheet's version | 2026-10-14 | the 143 XSLT 4.0 cases that assume a processor-level 4.0 are booked (`+intel-x6-version-bookings+`); this report's XSLT 4.0 run honours the decision |
| JNodes by the note's recommendations (docs/backlog/jnodes.xhtml) | 2026-10-14 | fn:jtree, fn:jkey, fn:jvalue, fn:jposition resolve under `:4.0` (none is in the unresolved list of section 3.3) |
| records and `for member` built | 2026-10-14 | the record and `for member / key / value` syntax rows of 11 October (112 and 97 cases) are 4 and 0 here |
| parameter defaults by the draft's reading | 2026-10-14 | — |
| HTML5 / XHTML5 by default, and fn:parse-html | 2026-10-14 | fn:parse-html resolves (1,398 calling cases on 11 October, none unresolved now) |
| xs:keyref built | 2026-10-14 | validate-constraints-3 passes (11 October's D4) |
| undeclared HTML entities resolved leniently, with a warning, under a listed public DOCTYPE | 2026-10-14 | — |
| fn:function-annotations approved, waiting for a warm-image restart | 2026-10-15 | 24 of the 28 QT4 cases that call it do not pass on this base (section 3.3) |
| merge-077; docbook-001/-002 (EXSLT not needed) | 2026-10-06 | under XSLT 3.0 ceilings |
| fn-doc-37: normalise at parse | 2026-10-07 | passes |
| remote_http declined by the harness | 2026-10-10 | 2 QT3 driver skips |

### 5.3 Resolved by a change since 11 October (removed from the list)

- D4 (xs:keyref): built; validate-constraints-3 passes.
- D9 (XPath 1.0 compatibility mode): numberformat15, -38, -41, -42 and
  generate-id-018 pass.
- D11 (xsi:type prefix out of scope): validateexpr-34 and
  cbcl-validateexpr-17 pass.
- D13 (the 388 XQuery cases of gated sets no list judged): 0 such
  skips.
- D3's nscons-040 and its NameTest item: nscons-040 passes; prod/NameTest
  has no failing and no booked case.

## 6. Leads: defects found, with their reproductions

| # | lead | reproduction | owner |
|---|---|---|---|
| L1 | The QT3 driver evaluates assertions without the namespaces the case's environment declares. 11 gated fn/json-to-xml cases and 31 QT4 cases skip as "an assert could not be evaluated". | `scripts/leads-probe3.lisp`: json-to-xml-003's `assert-type document-node(element(j:array))` → "type not resolvable"; environment `json-ns` declares `j`. `scripts/leads-probe2.lisp`: with `declare namespace j = 'http://www.w3.org/2005/xpath-functions'`, each conjunct of the case answers as expected. | test/qt3-driver.lisp (D18) |
| L2 | `*qt3-unsupported-features*` declines namespace-axis, while the engine declares the axis supported; the 36 QT3 cases pass when run. | `scripts/gr1-nsaxis.lisp` → `raw/gr1-nsaxis.out`: 36 lines, 36 `+` | test/qt3-driver.lisp (D8) |
| L3 | ser/method-html's 15 [xq] conversions serialize "". | `scripts/gr1-qt3.lisp` against `scripts/gr1-reader-route.lisp`: method-html 47/17 against 62/2 | corpus (D2) |
| L4 | The XPath route of the 33 booked-only sets is judged by no suite; 4 of its 209 cases fail. | `tsv/qt3-cases.tsv`, `judged` = "nowhere(xpath route of a booked-only set)" | driver (D12) |
| L5 | QT4 K2-ExtensionExpression-9 and -10: the reader raises XPST0081 where the case expects XPST0003 for a pragma whose QName follows a comment. | run B (`tsv/qt4-b-cases.tsv`): "expected error ("XPST0003"), raised XPST0081 … namespace prefix `(' of (:comment:)ex:myExtensio…"; run A passes them on the XPath parser | src/xquery reader |
| L6 | XT-Speedo xquery-lexer-test fails: "xsl:function Q{urn:xq.internal-function}tagStart: recursion depth limit (1454) exceeded". | `scripts/gr4-speedo-xspec.lisp` → `tsv/other-xt-speedo.tsv` | src/xslt (unprofiled) |
| L7 | fn:load-xquery-module does not honour the 4.0 `content` option; all 112 cases of QT4 misc/Subtyping fail on it. | `misc/Subtyping/compareTypes.xquery`: `load-xquery-module('http://www.w3.org/qt4cg/compare-inline', map{'content': $final-module})` → FOQM0002 | src/fn (a 4.0 feature) |
| L8 | The QT4 driver cannot resolve an assert-type naming a 4.0 built-in record type (fn:compiled-regex-record, fn:division-record). | fn-regex-001, fn-regex-003, divide-decimals-019: "assert-type fn:compiled-regex-record (type not resolvable)" | test/qt3-driver.lisp |
| L9 | The XSLT 4.0 driver cannot parse the assertion `.out = 'false'` of document-4045, and skips the case. | `tsv/xslt40-cases.tsv`: "assert .out = 'false': XPATH-PARSE-ERROR" | test/xslt30-driver.lisp |
| L10 | The 11 October report classed XT-Speedo's 15 `:=` failures as XPath 4.0 keyword arguments; they are the pre-Recommendation XSLT 3.0 map syntax (`map{. := .}`, `map:new`). | `data/map-tests/wordmap8.xsl` in the XT-Speedo cache | the 11 October report |

## 7. The runs, their commands, and the machine

Every run is `scripts/run.sh NAME TLIMIT HEAP SCRIPT`: a pinned cold
image, `<primary-checkout>/tools/play-worktree.sh
sbcl mac-gr --dynamic-space-size HEAP --non-interactive --load SCRIPT`,
under `scripts/capped.sh`. capped.sh sums the RSS of the process and all
its descendants every 2 s and kills the tree past 30,720 MB or the time
limit (590 s for every run here). It was falsified both ways before the
first run (`raw/caps-falsify.log`): a 4 s limit killed `sleep 30`
(KILLED-TIME), a 200 MB cap killed a 600 MB allocation (KILLED-RSS), and
a short command finished with status 0. Every run printed "isolation:
this run wrote nothing to the primary cache or linked inputs". The runs
were sequential: no two images ran at once. Times are the Mac's local
time on 2026-10-15; peak RSS is capped.sh's (`raw/caps.log`).

| run | script | heap MB | start | peak RSS MB | output |
|---|---|---|---|---|---|
| lists and corpus roots | scripts/probe.lisp | 3,072 | 10:50:49 | 374 | raw/probe.out |
| QT3 gate order + ungated | scripts/gr1-qt3.lisp | 3,072 | 10:51:34 | 629 | raw/qt3-main.log, qt3-booked.log, qt3-ungated.log, qt3-results.sexp |
| QT3 per-case analysis | scripts/gr1-analyse.lisp | 3,072 | 10:52:03 | 440 | tsv/qt3-cases.tsv, tsv/qt3-sets.tsv |
| QT3 reader route | scripts/gr1-reader-route.lisp | 3,072 | 10:52:30 | 264 | raw/qt3-reader-route.log |
| QT3 app sets, one case at a time | scripts/gr1-app.lisp (GR_TIMEOUT=120) | 3,072 | 10:52:47 | 586 | tsv/qt3-app.tsv |
| XSLT 3.0 survey, one image | scripts/gr2.sh 30 1 (gr2-xslt.lisp) | 24,576 | 10:55:10 | 2,406 | raw/xslt30-survey.log; tsv/xslt30-*.tsv |
| QT4 run A | scripts/gr3-qt4.lisp | 8,192 | 10:59:12 | 1,795 | raw/qt4-1.log, qt4-results-1.sexp, qt4-fn40.tsv |
| QT4 run B | scripts/gr3-qt4.lisp (GR_SETSPEC=1) | 8,192 | 11:03:49 | 1,472 | raw/qt4-b-1.log, qt4-b-results-1.sexp |
| QT4 queries and refusals | scripts/gr3-queries.lisp | 4,096 | 11:08:27 | 859 | raw/qt4-queries-full.tsv |
| QT4 per-case analysis, A and B | scripts/gr3-analyse.lisp (GR_TAG= / b-) | 3,072 | 11:09:03 | 334 | tsv/qt4-cases.tsv, tsv/qt4-b-cases.tsv |
| XSLT 4.0 survey, one image, alone | scripts/gr2.sh 40 1 | 24,576 | 11:09:37 | 3,644 | raw/xslt40-survey.log; tsv/xslt40-*.tsv |
| XSLT 4.0 version bookings | scripts/x6-bookings.lisp | 4,096 | 11:13:06 | 367 | tsv/xslt40-x6-bookings.tsv |
| other corpora and suites | scripts/gr4-other.lisp | 4,096 | 11:13:37 | 572 | raw/gr4-other.out; tsv/other-*.tsv |
| SPARQL by manifest | scripts/gr4-sparql.lisp | 4,096 | 11:14:44 | 371 | tsv/other-sparql-manifests.tsv |
| XT-Speedo | scripts/gr4-speedo-xspec.lisp | 12,288 | 11:15:00 | 5,067 | tsv/other-xt-speedo.tsv |
| XSpec | scripts/gr4-xspec.lisp | 4,096 | 11:16:31 | 366 | tsv/other-xspec.tsv |
| lead probes | scripts/leads-probe2.lisp, leads-probe3.lisp | 3,072 | 11:17:10–11:17:51 | 372 | raw/leads-probe2.out, leads-probe3.out |
| spec sentences | scripts/spec-probe.lisp | 3,072 | 11:18:11 | 570 | raw/spec-probe.out |
| QT3 namespace-axis cases, decline lifted | scripts/gr1-nsaxis.lisp | 3,072 | 11:20:06 | 372 | raw/gr1-nsaxis.out |
| QT4 / XSLT 4.0 features; summary tables | scripts/gr3_features.py, gr3_xslt40.py, gr3_tables.py, summary.py, appendices.py | — | after | — | tsv/qt4*-features.tsv, tsv/xslt40-features.tsv, raw/gr3-tables.md, raw/summary.md, raw/appendices.md |

**Adaptations of the 11 October scripts** (copied from
`scripts-2026-10-11/`):
- every path: the afl-gr state directory and worktree became
  `.state/mac-gr-work/` and the `mac-gr` worktree; `env.sh` was
  rewritten for this machine (no environment prefix), and `run.sh` and
  `gr2.sh` replace `gr1-qt3.sh` and `gr2-xslt.sh`;
- each run goes through `capped.sh` (copied from the Swift worker's,
  unchanged);
- `gr2-xslt.lisp` and `gr3-qt4.lisp` gained `GR_BUDGET`, which stops an
  image between sets and prints the next index; no run reached it, so
  each corpus ran in one image;
- `gr3-qt4.lisp` run B binds the driver's `*qt3-set-spec-dependencies*`
  in place of the 11 October encapsulation;
- `gr2-xslt.lisp` no longer binds `ck:*language-version*` for the XSLT
  4.0 corpus (section 3);
- `gr3-analyse.lisp` reads one log per run (11 October had two images
  for run A);
- `gr3_xslt40.py` marks the cases `+intel-x6-version-bookings+` names;
- new: `probe.lisp`, `x6-bookings.lisp`, `gr4-sparql.lisp`,
  `leads-probe2.lisp`, `leads-probe3.lisp`, `gr1-nsaxis.lisp`;
  `spec-probe.lisp` gained seven queries. `gr1-bandon.lisp` was not run:
  it had no case to run (section 1.4).

**The machine.** No gate ran on this host during these runs (gates run
on the Apple M4 Max machine). The machine also ran one engine worker (JNodes J5 /
J6) and the orchestrating session throughout; their images were small
(under 1 GB each, `ps` at 10:54) and none of this report's figures is a
timing.

## Appendix A — QT3, every catalogue set

Listing: `main` = `*qt3-implemented-sets*` (the gate's main pass), `+band` = also in `*qt3-xquery-band-sets*`, `+booked` / `booked` = in `*qt3-xquery-band-booked*` (judged by the booked suite, band on), `nowhere` = in no list. "unjudged" counts cases that RAN but that no gate suite judges (the XPath route of a set that is only booked; the one ungated set). Skips: d = driver, e = engine, c = corpus. Source: tsv/qt3-sets.tsv, tsv/qt3-app.tsv.

| set | listing | run | pass | fail | booked | skip d | skip e | skip c | unjudged |
|---|---|---|---|---|---|---|---|---|---|
| fn/abs.xml | main+band | 188 | 188 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/adjust-date-to-timezone.xml | main | 41 | 41 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/adjust-dateTime-to-timezone.xml | main | 48 | 48 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/adjust-time-to-timezone.xml | main | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/analyze-string.xml | main+booked | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/apply.xml | main+booked | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 0 |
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
| fn/data.xml | main+booked | 63 | 63 | 0 | 0 | 0 | 1 | 1 | 0 |
| fn/dateTime.xml | main | 52 | 52 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/day-from-date.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/day-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/days-from-duration.xml | main | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/deep-equal.xml | main+booked | 263 | 263 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/default-collation.xml | main | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/default-language.xml | main | 5 | 5 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/distinct-values.xml | main+band | 105 | 105 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/doc.xml | main+booked | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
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
| fn/format-dateTime.xml | main+booked | 92 | 92 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/format-integer.xml | main | 77 | 77 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/format-number.xml | main+band | 267 | 267 | 0 | 0 | 0 | 0 | 2 | 0 |
| fn/format-time.xml | main+band | 91 | 91 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/function-lookup.xml | main+booked | 669 | 669 | 0 | 0 | 0 | 2 | 3 | 0 |
| fn/function-arity.xml | main+band | 21 | 21 | 0 | 0 | 0 | 2 | 0 | 0 |
| fn/function-name.xml | main+band | 25 | 25 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/generate-id.xml | main+band | 27 | 27 | 0 | 0 | 0 | 2 | 0 | 0 |
| fn/has-children.xml | main | 33 | 33 | 0 | 0 | 0 | 4 | 0 | 0 |
| fn/head.xml | main | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/hours-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/hours-from-duration.xml | main | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/hours-from-time.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/id.xml | main+band | 61 | 61 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/idref.xml | main+booked | 54 | 54 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/implicit-timezone.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/innermost.xml | main+band | 51 | 51 | 0 | 0 | 0 | 8 | 0 | 0 |
| fn/index-of.xml | main | 53 | 53 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/insert-before.xml | main | 43 | 43 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/in-scope-prefixes.xml | main+booked | 58 | 58 | 0 | 0 | 0 | 4 | 0 | 0 |
| fn/iri-to-uri.xml | main+band | 47 | 47 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/json-doc.xml | main | 68 | 68 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/json-to-xml.xml | main+booked | 82 | 82 | 0 | 0 | 11 | 1 | 0 | 0 |
| fn/lang.xml | main+booked | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/last.xml | main+band | 69 | 69 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/load-xquery-module.xml | main+booked | 69 | 69 | 0 | 0 | 0 | 0 | 14 | 0 |
| fn/local-name.xml | main+booked | 59 | 59 | 0 | 0 | 0 | 1 | 0 | 0 |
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
| fn/name.xml | main+booked | 33 | 33 | 0 | 0 | 0 | 1 | 0 | 0 |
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
| fn/parse-json.xml | main+booked | 154 | 154 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/parse-xml.xml | main | 17 | 17 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/parse-xml-fragment.xml | main | 25 | 25 | 0 | 0 | 0 | 1 | 0 | 0 |
| fn/path.xml | main+band | 17 | 17 | 0 | 0 | 0 | 3 | 0 | 0 |
| fn/position.xml | main | 67 | 67 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/prefix-from-QName.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/QName.xml | main+booked | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/random-number-generator.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/remove.xml | main | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/replace.xml | main+band | 91 | 91 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/resolve-QName.xml | main+band | 31 | 31 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/resolve-uri.xml | main+booked | 39 | 39 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/reverse.xml | main+band | 70 | 70 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/root.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/round.xml | main | 262 | 262 | 0 | 0 | 0 | 0 | 1 | 0 |
| fn/round-half-to-even.xml | main | 128 | 128 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/seconds-from-dateTime.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/seconds-from-duration.xml | main | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/seconds-from-time.xml | main | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| fn/serialize.xml | main+booked | 162 | 162 | 0 | 0 | 0 | 6 | 0 | 0 |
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
| fn/transform.xml | booked | 120 | 117 | 3 | 0 | 1 | 0 | 3 | 118 |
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
| op/gDay-equal.xml | main+booked | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gMonth-equal.xml | main+band | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gMonthDay-equal.xml | main+booked | 51 | 51 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gYear-equal.xml | main+band | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/gYearMonth-equal.xml | main+band | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/hexBinary-equal.xml | main+band | 35 | 35 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/hexBinary-greater-than.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/hexBinary-less-than.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/intersect.xml | main+band | 75 | 75 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/is-same-node.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/multiply-dayTimeDuration.xml | main+band | 47 | 47 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/multiply-yearMonthDuration.xml | main+band | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/node-after.xml | main+booked | 35 | 35 | 0 | 0 | 0 | 0 | 0 | 0 |
| op/node-before.xml | main+booked | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 0 |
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
| prod/AllowingEmpty.xml | booked | 19 | 19 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Annotation.xml | booked | 58 | 58 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ArrayTest.xml | main+booked | 55 | 55 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ArrowPostfix.xml | main | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/AxisStep.xml | main+band | 336 | 336 | 0 | 0 | 0 | 12 | 1 | 0 |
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
| prod/BoundarySpaceDecl.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CastableExpr.xml | main+booked | 951 | 951 | 0 | 0 | 0 | 0 | 8 | 0 |
| prod/CastExpr.xml | main+band | 2757 | 2757 | 0 | 0 | 0 | 0 | 21 | 0 |
| prod/CastExpr.derived.xml | main+booked | 156 | 155 | 0 | 1 | 0 | 0 | 3 | 0 |
| prod/CastExpr.schema.xml | main+booked | 130 | 130 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Comment.xml | main+band | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompAttrConstructor.xml | main+booked | 132 | 132 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompDocConstructor.xml | main+booked | 59 | 59 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompCommentConstructor.xml | main+band | 28 | 28 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/CompElemConstructor.xml | main+booked | 96 | 96 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompNamespaceConstructor.xml | booked | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompPIConstructor.xml | main+booked | 57 | 57 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CompTextConstructor.xml | main+band | 38 | 38 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/ConstructionDecl.xml | main+booked | 26 | 26 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ConstructionDecl.schema.xml | booked | 4 | 4 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ContextItemDecl.xml | main+booked | 44 | 44 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ContextItemExpr.xml | main+band | 45 | 45 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CopyNamespacesDecl.xml | main+booked | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CountClause.xml | booked | 13 | 13 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/CurlyArrayConstructor.xml | main+band | 5 | 5 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DecimalFormatDecl.xml | main+booked | 41 | 41 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DefaultCollationDecl.xml | main+booked | 12 | 12 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/DefaultNamespaceDecl.xml | main+booked | 59 | 59 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/DirAttributeList.xml | main+booked | 133 | 133 | 0 | 0 | 0 | 0 | 3 | 0 |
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
| prod/GroupByClause.xml | main+band | 36 | 36 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/IfExpr.xml | main+band | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/InlineFunctionExpr.xml | main+band | 37 | 37 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/InstanceofExpr.xml | main+booked | 309 | 308 | 0 | 1 | 0 | 0 | 0 | 0 |
| prod/LetClause.xml | main+band | 89 | 89 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Literal.xml | main+band | 174 | 174 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/Lookup.xml | main+band | 108 | 108 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/MapConstructor.xml | main+band | 42 | 42 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/MapTest.xml | main+booked | 46 | 46 | 0 | 0 | 0 | 0 | 0 | 0 |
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
| prod/StringConstructor.xml | main+band | 52 | 52 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/SwitchExpr.xml | main+band | 27 | 27 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/TreatExpr.xml | main+band | 71 | 71 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/TryCatchExpr.xml | main+booked | 173 | 173 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/TypeswitchExpr.xml | main+booked | 72 | 72 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/UnorderedExpr.xml | booked | 26 | 26 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/UnaryLookup.xml | main+band | 34 | 34 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/ValidateExpr.xml | main+booked | 85 | 85 | 0 | 0 | 0 | 0 | 1 | 0 |
| prod/ValueComp.xml | main+booked | 101 | 101 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/VarDecl.xml | main+booked | 128 | 128 | 0 | 0 | 0 | 0 | 19 | 0 |
| prod/VarDecl.external.xml | main+booked | 97 | 97 | 0 | 0 | 0 | 0 | 2 | 0 |
| prod/VarDefaultValue.xml | main+booked | 37 | 37 | 0 | 0 | 0 | 0 | 0 | 0 |
| prod/VersionDecl.xml | main+band | 35 | 35 | 0 | 0 | 0 | 0 | 15 | 0 |
| prod/WhereClause.xml | main+band | 82 | 82 | 0 | 0 | 0 | 0 | 3 | 0 |
| prod/WindowClause.xml | booked | 135 | 135 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/CombinedErrorCodes.xml | main+booked | 242 | 241 | 0 | 1 | 0 | 2 | 15 | 0 |
| misc/AnnexE.xml | booked | 8 | 8 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/AppendixA4.xml | main | 9 | 9 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/ErrorsAndOptimization.xml | main+band | 7 | 7 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/HigherOrderFunctions.xml | main+booked | 129 | 129 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/JsonTestSuite.xml | booked | 316 | 316 | 0 | 0 | 0 | 2 | 0 | 0 |
| misc/StaticContext.xml | booked | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/Surrogates.xml | main+band | 32 | 32 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/UCACollation.xml | main | 89 | 89 | 0 | 0 | 0 | 0 | 0 | 0 |
| misc/XMLEdition.xml | main+band | 12 | 12 | 0 | 0 | 0 | 5 | 2 | 0 |
| ser/method-adaptive.xml | booked | 89 | 89 | 0 | 0 | 0 | 0 | 0 | 0 |
| ser/method-html.xml | nowhere | 64 | 47 | 17 | 0 | 0 | 0 | 0 | 64 |
| ser/method-json.xml | booked | 74 | 74 | 0 | 0 | 0 | 0 | 0 | 0 |
| ser/method-text.xml | booked | 18 | 18 | 0 | 0 | 0 | 2 | 0 | 0 |
| ser/method-xhtml.xml | main+band | 49 | 49 | 0 | 0 | 0 | 0 | 0 | 0 |
| ser/method-xml.xml | booked | 43 | 43 | 0 | 0 | 0 | 4 | 0 | 0 |
| app/CatalogCheck.xml | nowhere | 14 | 14 | 0 | 0 | 0 | 0 | 0 | 14 (+0 timeout) |
| app/Demos.xml | nowhere | 5 | 5 | 0 | 0 | 0 | 0 | 0 | 5 (+0 timeout) |
| app/Duplicates.xml | booked | 14 | 14 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/FunctxFn.xml | main+band | 502 | 502 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/FunctxFunctx.xml | booked | 627 | 627 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseCompoundValues.xml | booked | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 |
| app/UseCaseJSON.xml | main+booked | 13 | 13 | 0 | 0 | 0 | 0 | 0 | 0 |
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
| app/fo-spec-examples.xml | main+booked | 641 | 641 | 0 | 0 | 0 | 0 | 0 | 0 |

## Appendix B — XSLT 3.0, every catalogue set

Listing: `gate` = `*xslt30-gate-sets*` (fail 0 required), `ceiling N` = `*xslt30-ceiling-sets*` with its booked failure count, `survey` = run only by tools/xslt30-survey.sh. "run" is the driver's count, skips included. Source: tsv/xslt30-sets.tsv.

| set | listing | run | pass | fail | skip |
|---|---|---|---|---|---|
| as | ceiling 0 | 204 | 197 | 0 | 7 |
| avt | ceiling 0 | 35 | 35 | 0 | 0 |
| declared-modes | ceiling 0 | 14 | 14 | 0 | 0 |
| disable-output-escaping | gate | 32 | 28 | 0 | 4 |
| expand-text | ceiling 0 | 62 | 62 | 0 | 0 |
| match | ceiling 0 | 294 | 286 | 0 | 8 |
| mode | ceiling 0 | 169 | 167 | 0 | 2 |
| package-version | ceiling 0 | 37 | 35 | 0 | 2 |
| select | ceiling 0 | 158 | 157 | 0 | 1 |
| shadow | ceiling 0 | 8 | 8 | 0 | 0 |
| static | ceiling 2 | 49 | 47 | 2 | 0 |
| streamable | ceiling 0 | 139 | 139 | 0 | 0 |
| strip-type-annotations | ceiling 0 | 27 | 24 | 0 | 3 |
| tunnel | ceiling 0 | 58 | 58 | 0 | 0 |
| use-when | ceiling 0 | 102 | 99 | 0 | 3 |
| validation | ceiling 0 | 67 | 57 | 0 | 10 |
| version | ceiling 0 | 35 | 33 | 0 | 2 |
| xpath-default-namespace | ceiling 0 | 26 | 26 | 0 | 0 |
| accept | ceiling 0 | 50 | 50 | 0 | 0 |
| accumulator | ceiling 0 | 107 | 107 | 0 | 0 |
| attribute-set | ceiling 0 | 50 | 49 | 0 | 1 |
| character-map | ceiling 0 | 29 | 29 | 0 | 0 |
| context-item | ceiling 0 | 31 | 31 | 0 | 0 |
| expose | ceiling 1 | 42 | 41 | 1 | 0 |
| function | ceiling 0 | 110 | 104 | 0 | 6 |
| global-context-item | ceiling 0 | 14 | 14 | 0 | 0 |
| import | ceiling 0 | 42 | 38 | 0 | 4 |
| import-schema | ceiling 0 | 205 | 204 | 0 | 1 |
| include | ceiling 0 | 16 | 14 | 0 | 2 |
| namespace-alias | ceiling 0 | 26 | 26 | 0 | 0 |
| output | ceiling 0 | 232 | 224 | 0 | 8 |
| override | ceiling 0 | 103 | 103 | 0 | 0 |
| package | ceiling 1 | 72 | 71 | 1 | 0 |
| param | ceiling 0 | 31 | 31 | 0 | 0 |
| strip-space | ceiling 1 | 30 | 28 | 1 | 1 |
| template | gate | 6 | 6 | 0 | 0 |
| use-package | ceiling 0 | 54 | 50 | 0 | 4 |
| variable | ceiling 0 | 108 | 108 | 0 | 0 |
| axes | ceiling 0 | 202 | 202 | 0 | 0 |
| castable | gate | 9 | 9 | 0 | 0 |
| data-manipulation | gate | 28 | 28 | 0 | 0 |
| expression | ceiling 0 | 105 | 105 | 0 | 0 |
| for | gate | 4 | 4 | 0 | 0 |
| higher-order-functions | ceiling 0 | 76 | 76 | 0 | 0 |
| math | ceiling 0 | 159 | 158 | 0 | 1 |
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
| copy-of | ceiling 0 | 13 | 13 | 0 | 0 |
| current | ceiling 0 | 1 | 1 | 0 | 0 |
| current-output-uri | ceiling 0 | 17 | 17 | 0 | 0 |
| deep-equal | ceiling 0 | 2 | 2 | 0 | 0 |
| document | ceiling 0 | 64 | 64 | 0 | 0 |
| extension-functions | ceiling 1 | 7 | 6 | 1 | 0 |
| format-date | ceiling 0 | 40 | 37 | 0 | 3 |
| format-date-en | ceiling 0 | 33 | 33 | 0 | 0 |
| format-number | ceiling 0 | 74 | 69 | 0 | 5 |
| function-available | ceiling 0 | 10 | 10 | 0 | 0 |
| function-lookup | ceiling 0 | 8 | 8 | 0 | 0 |
| id | survey | 43 | 43 | 0 | 0 |
| innermost | gate | 2 | 2 | 0 | 0 |
| json-to-xml | ceiling 0 | 60 | 59 | 0 | 1 |
| key | ceiling 0 | 99 | 99 | 0 | 0 |
| load-xquery-module | ceiling 1 | 4 | 3 | 1 | 0 |
| normalize-unicode | ceiling 0 | 18 | 18 | 0 | 0 |
| outermost | ceiling 0 | 26 | 26 | 0 | 0 |
| position | ceiling 0 | 211 | 211 | 0 | 0 |
| resolve-uri | ceiling 0 | 24 | 24 | 0 | 0 |
| root | ceiling 0 | 10 | 10 | 0 | 0 |
| snapshot | ceiling 0 | 19 | 19 | 0 | 0 |
| stream-available | survey | 6 | 6 | 0 | 0 |
| system-property | ceiling 0 | 27 | 23 | 0 | 4 |
| transform | survey | 9 | 9 | 0 | 0 |
| type-available | ceiling 0 | 7 | 5 | 0 | 2 |
| unparsed-entity-uri | survey | 12 | 12 | 0 | 0 |
| unparsed-text | ceiling 0 | 6 | 6 | 0 | 0 |
| unparsed-text-lines | survey | 6 | 6 | 0 | 0 |
| xml-to-json | ceiling 0 | 153 | 153 | 0 | 0 |
| analyze-string | ceiling 0 | 58 | 53 | 0 | 5 |
| apply-imports | gate | 1 | 1 | 0 | 0 |
| apply-templates | ceiling 0 | 50 | 38 | 0 | 12 |
| assert | gate | 10 | 9 | 0 | 1 |
| attribute | ceiling 0 | 30 | 30 | 0 | 0 |
| call-template | ceiling 0 | 42 | 41 | 0 | 1 |
| choose | ceiling 0 | 55 | 55 | 0 | 0 |
| xsl-document | ceiling 0 | 25 | 25 | 0 | 0 |
| element | ceiling 0 | 29 | 29 | 0 | 0 |
| where-populated | ceiling 0 | 27 | 27 | 0 | 0 |
| construct-node | ceiling 0 | 34 | 34 | 0 | 0 |
| copy | ceiling 0 | 148 | 148 | 0 | 0 |
| evaluate | ceiling 1 | 57 | 56 | 1 | 0 |
| for-each-group | ceiling 0 | 85 | 81 | 0 | 4 |
| iterate | ceiling 0 | 44 | 44 | 0 | 0 |
| lre | ceiling 0 | 35 | 35 | 0 | 0 |
| merge | ceiling 1 | 106 | 105 | 1 | 0 |
| message | ceiling 0 | 45 | 45 | 0 | 0 |
| next-match | ceiling 0 | 40 | 40 | 0 | 0 |
| number | ceiling 0 | 271 | 271 | 0 | 0 |
| on-empty | gate | 72 | 72 | 0 | 0 |
| on-non-empty | ceiling 0 | 14 | 14 | 0 | 0 |
| result-document | ceiling 0 | 154 | 142 | 0 | 12 |
| sequence | ceiling 0 | 92 | 88 | 0 | 4 |
| sort | gate | 80 | 80 | 0 | 0 |
| source-document | ceiling 0 | 59 | 59 | 0 | 0 |
| try | ceiling 0 | 42 | 37 | 0 | 5 |
| aspiring | survey | 0 | 0 | 0 | 0 |
| backwards | ceiling 0 | 47 | 47 | 0 | 0 |
| bug | ceiling 0 | 86 | 83 | 0 | 3 |
| built-in-templates | ceiling 0 | 6 | 5 | 0 | 1 |
| catalog | ceiling 0 | 13 | 11 | 0 | 2 |
| collations | gate | 43 | 43 | 0 | 0 |
| docbook | ceiling 2 | 4 | 2 | 2 | 0 |
| embedded-stylesheet | ceiling 0 | 18 | 18 | 0 | 0 |
| error | ceiling 1 | 579 | 534 | 1 | 44 |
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
| whitespace | ceiling 0 | 28 | 28 | 0 | 0 |
| xml-version | survey | 42 | 42 | 0 | 0 |
| xslt-compat | ceiling 0 | 13 | 13 | 0 | 0 |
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
| si-assert | ceiling 0 | 13 | 13 | 0 | 0 |
| si-attribute | ceiling 0 | 45 | 45 | 0 | 0 |
| si-call-template | ceiling 0 | 2 | 2 | 0 | 0 |
| si-choose | ceiling 0 | 12 | 12 | 0 | 0 |
| si-copy | ceiling 1 | 65 | 64 | 1 | 0 |
| si-copy-of | ceiling 0 | 45 | 45 | 0 | 0 |
| si-document | ceiling 0 | 39 | 39 | 0 | 0 |
| si-element | ceiling 1 | 93 | 92 | 1 | 0 |
| si-for-each | ceiling 0 | 20 | 20 | 0 | 0 |
| si-for-each-group | ceiling 0 | 114 | 114 | 0 | 0 |
| si-fork | ceiling 2 | 55 | 53 | 2 | 0 |
| si-iterate | ceiling 0 | 35 | 35 | 0 | 0 |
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
| sx-UnionExpr | ceiling 0 | 74 | 74 | 0 | 0 |
| arrays | ceiling 0 | 62 | 62 | 0 | 0 |
| boolean | ceiling 0 | 112 | 112 | 0 | 0 |
| date | ceiling 0 | 138 | 130 | 0 | 8 |
| maps | ceiling 0 | 50 | 50 | 0 | 0 |
| namespace | ceiling 0 | 224 | 224 | 0 | 0 |
| node | gate | 32 | 32 | 0 | 0 |
| notation | ceiling 0 | 23 | 23 | 0 | 0 |
| string | ceiling 0 | 136 | 136 | 0 | 0 |
| type | ceiling 0 | 79 | 76 | 0 | 3 |
