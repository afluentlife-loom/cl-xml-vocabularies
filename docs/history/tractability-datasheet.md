# Tractability datasheet

<!-- audience: history -->

Which remaining conformance failures are reachable by which instrument.
Measured 2026-08-27 against the post-19b8bc7 / post-73546ed frontier.

> **The largest row in this sheet was mis-bucketed, and the mechanism
> is worth more than the row.** `code-mismatch -> raised XTDE0000` was
> 256 rows classified T1 with the rationale "the single best
> cases-per-fix ratio visible anywhere in either corpus". Measured
> 2026-08-28 on `88bc29b` by binding `*qt3-code-mismatch-log*` and
> reading its `:class` field: **160 of the frontier's 204 are
> `UNDEFINED-FUNCTION`** — absent features — and only 44 are the
> untyped-raise defect the row claimed. `XTDE0000` is
> `error-code-qname`'s LAST-RESORT FALLBACK for a condition outside the
> engine's error hierarchy, so the key names *what the reporter could
> not determine*, not what the engine decided. **Where a cluster key
> can be a fallback, the cluster is a question, not an answer.**
> The sibling fallback is the control on that reading: `XPDY0000` is 17
> of 17 `XPATH-EVALUATION-ERROR`, exactly the untyped-raise class, so
> the two fallbacks separate the two populations cleanly.
> `test/qt3-driver.lisp` now prints the condition class on the
> code-mismatch line, so this is checkable from a transcript rather
> than by binding a special.

> **The two FORG0001 rows were never one grid read from two sides**, though
> this sheet described them that way. They are TWO JUDGMENTS: *when* a cast
> refuses (lexical-space membership) and *which code* it raises. The temporal
> and numeric/binary lexical censuses closed the first — 109 -> 11, and the 11
> survivors are general-comparison coercion, not cast doors — and the
> cast-error-code census closed the second, 93 -> 0. Neither touched the
> other, because neither could. Recorded 2026-08-28: a mechanism table that
> merges two judgments on a shared error code will keep proposing one fix for
> two problems.

## The rule

Applied in order, per MECHANISM, not per failure:

0. **H harness** — the driver's failure. Screened first, removed from the denominator.
1. **N build** — the feature is absent. Building, not measuring.
2. **T1 table** — a declared domain table reaches it.
3. **T2 structural** — a second implementation over a tree reaches it.

A T1 row is invalid without a named enumeration; a T2 row without a named
second implementation. `classify` signals an error rather than recording one,
so every claim below is checkable by construction.

**Honesty clause.** T1/T2 means the instrument converts a cluster into an
enumerated, falsifiable, gate-checkable surface. It does *not* mean the fixes
are cheap. The instrument finds and pins; S3 measures whether it also pays.

## QT3 / XPath / XQuery

| mechanism | rows | bucket | named enumeration / second implementation |
|---|---:|---|---|
| code-mismatch -> raised XTDE0000 | ~~256~~ **44** | T1 table | **RECOUNTED 2026-08-28 against a live census.** Was 256 rows classified T1 as "the single best cases-per-fix ratio visible anywhere in either corpus". `XTDE0000` is `error-code-qname`'s LAST-RESORT fallback for a condition outside the engine's error hierarchy, so the key recorded what the REPORTER could not determine: **160 of the frontier's 204 were absent FUNCTIONS**, which now key as `absent -> fn:X` and appear in the N rows below. What remains is what the row always described — a site letting a raw CL condition escape where a spec-coded one is owed. TYPE-ERROR 14 and SIMPLE-ERROR 12 are two thirds; CASE-FAILURE 7 is the sharpest (an `ecase` fell through, so a domain the code believed closed is not). Two independent instruments agree on the 44. |
| missing refusal -> expected XPTY0004 | 134 | T1 table | The declared function-signature table (*FN-SIGNATURES* +      the three arg-convention tables, already guarded by      fn-signature-conformance and th… |
| missing refusal -> expected FORG0001 | 109 (**11** on feeeffb, and NOT cast-door: 10 general-comparison coercion + xs-dateTimeStamp-3) | T1 table | F&O 19 casting matrix -- already engine data (CAST-VALUE's arms,      emitted to CastMatrix.generated.swift). FORG0001 is 'invalid value      for cast… |
| ~~code-mismatch -> raised FORG0001~~ | ~~93~~ **0 — ROW RETIRED** | **CLOSED 2026-08-28** | Closed by the cast-error-code judgment census (eaf2fbd). Re-measured over the full survey on both builds: the mechanism is GONE, and it is the ONLY row that moved (1,581 -> 1,488 failures, 172 -> 171 mechanisms). The named enumeration was right but not the one in this cell: it is not the casting matrix, it is F&O 18.1.2.3/18.1.2.4's closed set {NaN, INF, -INF} x {float, double} x {decimal + the 13 integer types}, now enumerated and gated by `test/cast-error-code-census.lisp`. |
| missing refusal -> expected XPST0017 | 69 | T1 table | The function-lookup surface against the declared signature table:      XPST0017 is 'no function of this name and arity in scope'. The      enumeration… |
| ~~op-logical-and: value/shape mismatch~~ | ~~44~~ **0 — ROW RETIRED** | **CLOSED, found 2026-08-28** | Returns ZERO rows in a live census: the EBV disagreement it named (`and` answering TRUE for `xs:nonPositiveInteger(0)` where `fn:boolean` answers FALSE) has been fixed since this sheet was written. Retired on the measurement. It was the sheet's ONLY T3 row, so QT3's T2/T3 total is now 0. |
| absent -> fn:transform | ~~84~~ ~~120~~ **121** | N build | Counts roughly DOUBLED on 2026-08-28, and nothing regressed. Each missing function was producing TWO mechanisms — one for cases expecting a VALUE, one inside the XTDE0000 row for cases expecting an ERROR — split by what the CASE wanted rather than by anything about the engine. 84 + 36. |
| absent -> fn:parse-ietf-date | ~~78~~ **115** | N build | 78 + 37. |
| absent -> fn:load-xquery-module | ~~33~~ **70** | N build | 33 + 37. |
| **absent -> fn:unparsed-text-lines** | **52** | N build | **NOT IN THIS SHEET BEFORE 2026-08-28**, and the fourth-largest build item in the corpus. 39 of its 52 cases expect an error, so only 13 ever reached an N row while the rest sat in the T1 cluster. An absent feature whose cases mostly expect errors was systematically understated here. |
| absent -> fn:collation-key | ~~25~~ **27** | N build | 25 + 2. |
| ~~absent -> fn:parse-xml-fragment~~ | ~~27~~ **0 — ROW RETIRED** | **CLOSED, built 2026-08-28 (b322ca1)** | The function is IMPLEMENTED, so its cases left the `absent` mechanism entirely — `count-drift` reported the label UNRECONCILED, which is the right signal for a mechanism that ceased to exist rather than one that changed size. **23 of 27 now pass.** The surviving 4 are a different mechanism and a defect in what was built: `-016/-017/-020` expect err:FODC0006 and get a document node (the fragment parser accepts input §14.9.2 requires it to refuse), plus `-022-st` expecting XPST0005. Chipped as task_9bfc5c4a [observed =ab1f273], not re-labelled — guessing a mechanism without measuring it is what put the earlier rows 78 cases out. |
| absent -> fn:random-number-generator | 24 | N build | The only one of the seven whose count did NOT move — all 24 of its cases expect a value, so it was never split. |

**T1 253 · T2 0 · N 409** of 1454 scored — recomputed 2026-08-28 on
`ab1f273`, against a live frontier survey, with `count-drift` reporting
**zero drifted rows and zero unreconciled labels**.

> Previously **T1 258 · T2 0 · N 435 of 1485** on `99bf486`. Three rows
> moved and every one is accounted for:
>
> - **`absent -> fn:parse-xml-fragment` 27 → RETIRED.** The function was
>   built (b322ca1); 23 of its 27 cases now pass. This is the whole of
>   the N drop bar one.
> - **`code-mismatch -> raised XTDE0000` 44 → 39.** The five that left
>   are parse-xml-fragment's error-expecting cases, which used to
>   surface as an untyped raise and now get FODC0006 — the same split
>   the 2026-08-28 recount established, running in reverse as the
>   feature landed.
> - **`absent -> fn:transform` 120 → 121.** One case ENTERED, and the
>   cause is **not established**. Recorded as an unexplained +1 rather
>   than absorbed: a row that quietly swallows drift is precisely what
>   `count-drift` exists to catch, and it would be self-defeating to
>   launder one through the note that announces the tool.
>
> The survey itself read 1,485 → 1,454 failures. Two of those 31 are a
> HARNESS fix, not an engine one: `fn/normalize-unicode.xml`'s four
> `FULLY-NORMALIZED` cases carry a `unicode-normalization-form`
> dependency the driver did not screen, so a correct refusal was being
> scored as a failure of an engine the case does not apply to. Four
> cases left the denominator (2 had been passing, 2 failing), which is
> why `scored` drops by more than the failures do.

> It read **T1 661 · T2 44 · N 244 of 1801 scored**. What moved, and why
> none of it is a regression:
>
> - **T1 661 → 258.** The XTDE0000 row 256 → 44 (160 of it was absent
>   features); `code-mismatch -> raised FORG0001` 93 → 0, RETIRED, closed
>   by the cast-error-code census; `missing refusal -> expected FORG0001`
>   109 → 11.
> - **T2/T3 44 → 0.** `op-logical-and: value/shape mismatch` returns zero
>   rows in a live census — the EBV disagreement it named has been fixed
>   since this sheet was written. Retired on the measurement.
> - **N 244 → 435.** The absent rows merged their two halves and gained
>   two functions that had never appeared here at all.
>
> **N IS NOW THE LARGEST BUCKET, and by a distance.** The sheet's whole
> shape — that the declared-table instrument reaches most of what is
> left — does not survive its own numbers being recounted. Most of the
> remaining frontier is features that are not built.
>
> Two of the three retired/recounted rows were asserting failures that
> DO NOT EXIST (93 + 44 = 137 rows). `count-drift` had been reporting
> them all along, in its `unreconciled` list — where they were
> indistinguishable from the hand-written N labels that are unmatchable
> BY DESIGN. Rekeying those labels removed the camouflage, and an
> unreconciled row now means STALE.

## XSLT 3.0

| mechanism | rows | bucket | named enumeration / second implementation |
|---|---:|---|---|
| match: value/shape mismatch | 85 | T2 structural | XSLT 3.0 5.5.3 defines pattern matching BY REDUCTION to path      evaluation: P matches N iff N is in the result of evaluating the      equivalent pat… |
| accumulator: value/shape mismatch | 33 | T2 structural | The accumulator-scope-oracle arc's machinery, reused: accumulator      semantics as a MOTIONLESS fold over the stylesheet tree      (test/scope.xsl's … |
| mode: value/shape mismatch | 27 | T2 structural | Template dispatch as a declarative fold over the stylesheet tree:      for (node, mode) compute the winning template by the spec's      precedence ord… |
| number: value/shape mismatch | 73 | T1 table | The xsl:number / format-number PICTURE grammar (XSLT 3.0 12.3 and      F&O 4.7) plus the decimal-format property set. Both are finite      enumeration… |
| as: value/shape mismatch | 32 | T1 table | SequenceType matching, 2.5.5 -- the SAME enumeration      test/matches-matrix.lisp already holds as 80 cells. This is an      extension of a live tabl… |
| collations: value/shape mismatch | 28 | T1 table | The declared collation URI set and their capabilities -- engine      data already (PARSE-COLLATION-URI, CollationCapabilities.      generated.swift). |
| absent -> fn:copy-of | 146 | N build | Largest absent-feature item in either corpus, 146 rows across 53 sets. Count did NOT move when the absent screen was wired in — unlike the QT3 rows, all 146 were already keyed together. |
| absent -> fn:current-output-uri | **11** | N build | New to this sheet 2026-08-28. |
| absent -> fn:stream-available | **6** | N build | New to this sheet 2026-08-28. |
| absent -> fn:transform | **6** | N build | The same missing function as the 120-row QT3 row, seen from the XSLT corpus. |
| absent -> fn:unparsed-text-lines | **5** | N build | 52 more in QT3. |
| absent -> map:collation | **3** | N build | New. Prints as an INTERNAL symbol and wraps across lines — the two shapes that produced a malformed key until the XSLT corpus was run against an extractor designed on QT3. |
| absent -> fn:parse-xml-fragment | **1** | N build | 27 more in QT3. |
| square-array + sx-square-array | 78 | N build | **Deliberately unreconciled** — the only such row left. This label SUMS two live mechanisms (`square-array` 39 + `sx-square-array` 39) because they are one build item. `count-drift` will always report it, and that is correct: it is a human judgment about what constitutes one item, not a census key. |
| import-schema: value/shape mismatch | 41 | N build | — |

**T1 133 · T2 145 · N 297** of 2540 scored — recomputed 2026-08-28 on
`99bf486` against a live XSLT 3.0 survey (2,558 failures logged), with
`count-drift` reporting zero drift and ONE unreconciled row, that one
deliberate and documented above.

> It read **T1 133 · T2 145 · N 265 of 2564**. Only N moved, by +32: six
> absent functions that had never appeared in this sheet. T1 and T2 are
> unchanged and now reconcile row-for-row against the census.

## Resolved but not classified

The census names and sizes these; reason plus identity cannot say which
declared domain they belong to. Closing them needs the case's test
expression joined from the corpus — a capture enrichment, not a better key.

| mechanism | rows | why not classified |
|---|---:|---|
| format-date / format-dateTime | 48 | Picture-string driven and probably one table with numberformat,       but the reasons show both value mismatches AND coercion refusals;       splitting them needs the case expression. |

## What this says

**The two instruments partition by corpus — with one measured refinement.**
No QT3 mechanism is tree-structural (T2); every candidate named at scoping —
match, accumulator, mode — appears in XSLT and only there. QT3's single
dual-instrument entry (op-logical-and, T3) was an EXPRESSION-level
differential — `boolean(E)` against `E and true()`, two doors the spec
defines as one function — not a tree fold. **That row is now retired
(fixed), so QT3 has NO T2/T3 entry at all**, which strengthens rather
than weakens the claim. So the sharper statement:
tree-structural oracles belong to XSLT; declared tables own XPath's
error-code, signature, cast and EBV domains; and where XPath needs a
differential at all, the second implementation is another door of the
same engine rather than a second tree walk.

**Every QT3 T1 extends a table the engine already has.** None requires a new
instrument — `+spec-error-codes+`, `*fn-signatures*`, the F&O §19 cast grid
and `matches-matrix` are all live and gated. What is missing from them is
the refusal column, not the table.

**The largest single item in either corpus is neither.** `fn:copy-of`
undefined: 146 rows across 53 XSLT sets, one absent function.

## Reconciliation

Every MATCHED row count above was re-checked against a live census
at emission and agrees.

**Rows the census could not reconcile.** As of 2026-08-28 there is
exactly ONE, and that is the point of the change that day:

- square-array + sx-square-array — this label deliberately SUMS two
  live mechanisms (39 + 39) because they are one build item. It is a
  human judgment about what constitutes an item, not a census key, so
  it will always be reported here.

The seven rows that used to sit in this list were hand-written labels
(`fn:transform undefined`) that no key could match — **and that is
where two genuinely STALE rows were hiding**, asserting 137 failures
that no longer existed (`code-mismatch -> raised FORG0001`, 93;
`op-logical-and`, 44). A ledger's honest "I cannot check this" bucket
is exactly where a stale entry hides. Rekeying the labels removed the
camouflage; an unreconciled row now means STALE.
