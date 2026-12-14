# Full-corpus survey, 2026-09-01 — schema-aware item 7's honest denominator

<!-- audience: history -->

Both corpora whole, cold, correct heap idiom. Raw logs were session
artifacts; this file is the measurement of record. Engine at `2dbe459`.

## XSLT30TS — all 234 sets (tools/xslt30-survey.sh, 13:30 wall, 24GB)

**TOTAL 14,600 run / 8,253 pass / 2,460 fail / 3,887 skip (27% skipped),
184 failing sets.** Top by fail count:

| fails | set | run | pass | | fails | set | run | pass |
|---:|---|---:|---:|---|---:|---|---:|---:|
| 182 | error | 579 | 326 | | 46 | mode | 169 | 120 |
| 123 | match | 294 | 159 | | 45 | result-document | 154 | 66 |
| 91 | import-schema | 205 | 113 | | 37 | output | 232 | 131 |
| 83 | number | 271 | 186 | | 35 | package | 72 | 35 |
| 58 | accumulator | 107 | 42 | | 35 | for-each-group | 85 | 46 |
| 57 | arrays | 62 | 4 | | 31 | initial-function | 35 | 4 |
| 53 | as | 204 | 150 | | 30 | collations | 43 | 13 |
| 52 | sx-SquareArrayConstructor | 56 | 3 | | 29 | xml-to-json / key / copy | | |
| 49 | override | 103 | 54 | | 27 | evaluate | 57 | 30 |

The schema-aware six (Saxon answers frozen at `2dbe459`) total **300
of the 2,460** — 12%. The single biggest bucket corpus-wide is the
`error` set (static-error refusals), and several non-schema masses
(number, accumulator, arrays 4-of-62, override, initial-function
4-of-35, collations) were invisible before this run.

## Schema-aware six, bucketed by cause (verbose re-run, per-case)

300 FAIL/ERR lines, reconciling exactly with the survey row counts.

| cause class | ≈count | reading |
|---|---:|---|
| WRONG OUTPUT — typed behavior (patterns select nothing, typed values differ) | ~130 | arc 8 FEATURE work; dominated by `match` (65+) |
| Value asserts `=> :FALSE` (incl. the `"true * true"` import-schema-166 cluster) | ~40 | item 9 atomic user-type identity + assorted |
| MISSING REFUSALS (XTTE1510/1540/1550/0505, XTSE0265, FODT0001×7, XPTY0004) | ~35 | mostly refusals only a built validation feature can raise |
| SIGNALED engine conditions | ~30 | real bug leads, below |
| WRONG CODE raises | ~5 | |

Signaled-condition leads worth naming (all in the verbose log):
- `match`: **template dispatch depth limit (500) exceeded — likely
  infinite recursion** ×2 — a crash class, not a wrong answer.
- `match`: XTTE0570 "as=… requires exactly one item; got 0" ×9 —
  typed patterns matching nothing, then the `as=` raising downstream.
- `as`: FORG0001 on enumeration-facet casts ×6.
- `import-schema`: XTSE0220 "inline schema is not valid" ×3.
- `id`: scaffold gaps (parameter entities in DTD internal subset;
  fragment-id `doc("f.xml#a")` resolution).

Feature-vs-error split within the six: roughly **2/3 typed-behavior
(feature) vs 1/3 refusal/code** — and most of the refusal third is
XTTE15xx validation-time codes that presuppose the feature anyway.

## QT3 frontier — every non-gated catalog set (8GB)

**11,337 run / 10,096 pass / 1,241 fail / 6,587 skip.** Rollup: fn 931
fails of 3,994 run (51 sets) · prod 168/5,220 (72 sets, heavy
XQuery-only skips) · app 58/1,010 · op 57/886 · xs 16/66 · misc 9/135 ·
map 2/26. NOTE the deliberate strictness: for non-gated sets BOTH
refusal ledgers are undeclared, so missing-refusal and wrong-code
cases count as FAILS — these totals are honest, not comparable to
gate figures.

**24 CLEAN promotion candidates** (zero fails, ≥1 run; promotion still
means measuring their ledger entries first, per run-qt3-survey's
docstring): prod/VarDecl.external, prod/ValidateExpr, prod/Predicate,
prod/OrderingModeDecl, prod/OrExpr, prod/ModuleImport, prod/Literal,
prod/IfExpr, prod/GeneralComp.{le,gt,ge}, prod/DefaultNamespaceDecl,
prod/CopyNamespacesDecl, prod/ConstructionDecl, prod/BoundarySpaceDecl,
prod/BaseURIDecl, op/is-same-node, op/concatenate, op/QName-equal,
fn/parse-xml-fragment, fn/outermost, fn/normalize-unicode,
fn/innermost, fn/adjust-dateTime-to-timezone.

(`run-qt3-survey` now prints per-set rows and the CLEAN names — this
run found the list existed only in an uncaptured return value.)

## Open policy questions (item 7's second half — David's call)

1. Which of the 184 failing XSLT30 sets enter the gate, and is the
   per-set known-fail ratchet ("≤ N fails") the mechanism for
   close-but-not-zero sets vs the leave-the-gate precedent?
2. Which of the 24 QT3 CLEAN sets get ledger-measured and promoted?
3. Whether the two crash-class leads (match dispatch recursion,
   scaffold DTD gaps) get chipped now or folded into arc 8.
