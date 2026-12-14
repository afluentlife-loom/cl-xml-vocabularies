# CRAP-metric scope — which functions are both branchy and untested

<!-- audience: contributor -->

Scoped 2026-08-23; **stages 1 and 2 BUILT the same day** as
`tools/crap.lisp`, **REVIEWED** (§11), **and stage 3 BUILT** (§12 —
the ratchet, which turned out not to fit inside the gate), **REVIEWED** (§13),
and **packaged as a skill with its workflow question left open** (§14). What the build changed in this
document is marked §10; the scoping numbers below are left as written,
including the two that turned out wrong. Narrative:
`memory/narrative/crap-metric-2026-08.md`. Source: getotterwise.com,
"Understanding CRAP and cyclomatic complexity metrics".

    CRAP(f) = CC(f)² × (1 − cov(f)/100)³ + CC(f)

A function with CC 10 and 0% coverage scores 110; the same function
at 100% scores 10; at 50% it scores 22.5. The article's thresholds:
CC 1–6 low, 7–9 moderate, 10–20 high, 20+ very complex; CRAP 0–30
acceptable, 30–60 needs attention, 60+ high risk.

## 0. Why this, why now

The project has three ratchets and a linter, and none of them answers
"which function would hurt most to change":

| Instrument | Answers | Blind to |
|---|---|---|
| the gate (`verify-everything`) | is it right | how branchy, how covered |
| `perf-ratchet` | is it slower | same |
| `depth-lint` | how many environments close at once | branches, coverage |
| `select-tests` | which SETS a change can reach (by name) | whether those sets EXECUTE the changed lines |

CRAP is the product of two things this repo has never measured: a
per-function branch count and a per-function coverage figure. The
scoping run found **56 functions over CC 20** (max 305) in `src/`;
which of those the gate actually exercises is unknown today.

## 1. Inventory — what already exists (read and run, not assumed)

| Need | Have | Where | Measured |
|---|---|---|---|
| Top-level forms with structure | `code-dom:read-code-file` + `file-to-dom` (tags `if`/`cond`/`case` with `clause`/`then`/`else` children) | `src/code-dom/builder.lisp` | 229 files, 3,596 defs, **161 ms** with a raw-form walker |
| Load-independent reader | `source-forms` (`sf:defuns`, lenient reader) | `tools/source-forms.lisp` | def plist has `:name :package :lambda-list :body :file` — **no TLF index**; excludes `defmethod` |
| Coverage instrumentation | `sb-cover` (SBCL 2.6.7): `store-coverage-data` policy, `save-coverage`, `reset-coverage`, `lcov-report` | contrib | present in the MCP image; `(require :sb-cover)` works |
| Per-function attribution | `save-coverage` returns per file `(source-paths . bit-vector)`; **every source-path ends in the top-level-form index** | sb-cover representation | verified on a 3-defun probe: `(3 . (2))` = subform 3 of TLF 2 |
| Branch marks | `(:THEN . path)` / `(:ELSE . path)` records, one pair per compiled `if` | same | present; see §2.2 for what they do and do not count |
| Gate posture precedents | `perf-ratchet` (ratio ceilings, 35% headroom), `spec-prose:audit-codes` (REPORT, not gate — Deming's funnel) | `tools/` | — |
| Cold-run discipline | every instrumented build must be cold (`CLAUDE.md`: warm-image recompiles are hazards) | — | cold `impl` compile+load **28.7 s** baseline |

Nothing needs inventing below the metric itself. The work is a
~250-line `tools/crap.lisp` joining two existing data sources on one
key, plus the rule table in §2.1.

## 2. Decision of 2026-11-06 — cyclomatic complexity counted at SOURCE level

CRAP is a change-risk score, and the thing a person changes is the
source form, not the macroexpansion. So CC is counted over the form
as written. The compiler's view is kept as a cross-check (§2.2), not
as the number.

### 2.1 The rule table (what adds a decision point)

Base 1 per definition, then:

| Form | Adds | Rationale |
|---|---|---|
| `if`, `when`, `unless` | +1 | one predicate |
| `cond` | +1 per clause whose test is not `t` | each test is a predicate; the `t` clause is the fall-through |
| `case`/`ecase`/`ccase`, `typecase`/`etypecase`/`ctypecase` | +1 per clause that is not `t`/`otherwise` | as `switch` |
| `handler-case`, `restart-case` | +1 per clause | as `catch` in Java CC |
| `ignore-errors` | +1 | an implicit handler clause |
| `loop` | +1, plus +1 per `while`/`until`/`when`/`if`/`unless`/`always`/`never`/`thereis`/`repeat` keyword in its own clause list | the iteration, then each embedded predicate |
| `do`/`do*`/`dolist`/`dotimes`/`do-symbols`… | +1 | the iteration |
| `and`/`or` with n args | +(n−1) — **ON by default, switchable** | short-circuit evaluation IS a branch; most CC tools count `&&`/`\|\|` |
| nested `lambda`/`flet`/`labels` bodies | counted into the enclosing definition | the reader changes them with the function |
| `mapcar`/`mapc`/`maphash`/`reduce`/`some`/`every`/`find-if`/`remove-if` | 0 | a call; the branch lives in the callee or the lambda, which is counted |
| `assert`/`check-type` | 0 | Java CC doesn't count `assert` either |
| quoted data | 0 | not code |

**Measured sensitivity of the one real policy knob.** Over all of
`src/`: with `and`/`or` counted, mean 4.38, 57 functions > 20, 262
> 10; without, mean 3.60, 35 > 20, 177 > 10. `scaffold-scan` is 305
vs 245. *(All six of these numbers are UNDER-COUNTS — see §10.1. The
ratio between the two policies survives; the absolute figures do
not.)* The default is ON because a 1,590-use `and` and an 843-use
`or` are how this codebase writes most of its predicates; turning it
off hides that. The switch exists so the report can show both.

**Macro coverage is complete for the project as it stands.** A walk
(not a grep) over every readable file found NO `aif`/`awhen`/
`if-let`/`when-let`/`cond-let` uses and one each of `switch` and
`string-case`. The table is a `defparameter`; a new conditional macro
is one line. The cross-check in §2.2 is what catches one that was not
added.

### 2.2 The compiler's branch count as a cross-check

Counting `:THEN` records per TLF in the coverage map gives
`1 + #if-after-macroexpansion-and-optimisation` for free, with no
walker at all. Measured on the probe: it **matched** the source count
for `classify` (5 = 3 `cond` tests + 1 `and`) and **under-counted** for
`untouched` (2 vs 4): the compiler folded `(if x … (when (null x)))`
and a constant-bound `loop`. So it is a lower bound after
optimisation, and inflates the other way wherever `case` on a key
list expands to chained `eql`s. Its use: a function whose compiler
count EXCEEDS its source count by more than the `case`-expansion
explanation has a conditional macro the table does not know. That
check runs on every report and lists the outliers.

## 3. Decision of 2026-11-06 — coverage joined on the top-level-form index

`save-coverage` keys every record by source-path, and the last element
of every path is the TLF index in the file. The per-function figure
is therefore:

    records(f) = { r ∈ records(file) : (car (last (path r))) = tlf(f) }
    expr-cov(f)   = hit(records(f)) / |records(f)|
    branch-cov(f) = hit(:THEN/:ELSE ∈ records(f)) / |:THEN/:ELSE ∈ records(f)|

Both are reported; **branch coverage is the one in the CRAP formula**
(the formula's authors mean line coverage; branch is the stricter and
the more honest partner for a branch-count numerator). A function
with zero branch marks (straight-line code) uses expression coverage.

### 3.1 The join hazard, measured, and its closure

The CL reader in `code-dom:read-code-file` **fails on 47 of 229
files** cold (package-dependent reads, e.g. `Package XSD does not
exist`) and resyncs by skipping a line, so its TLF index DRIFTS in
those files. It also filters out a top-level `nil`. A drifted index
silently joins a function to its neighbour's coverage — the worst
kind of wrong, because the numbers look fine.

Closure, in order of preference:

1. **Self-check on every file**: the number of top-level forms the
   reader saw must equal `1 + max TLF index` in that file's coverage
   records, AND the form at each index must be a definer whose name
   the compiler agrees with (sb-cover records the path; the definer
   name is read from the form at that path). A file that fails the
   check is reported as `:unjoinable`, never scored. This is the
   `select-tests` rule — never return an empty selection as good
   news — applied to the join.
2. Read in a **loaded** image (the coverage run already has the
   engine loaded, so the reader resolves every package). The CC walker
   runs in the same cold process as the coverage collection; both
   sides read the same file with the same reader in the same image.
3. Give `sf`'s lenient reader a `:tlf-index` (a counter in
   `%read-defuns`) so the CC half can also run with nothing loaded —
   a small, separate change; not on this arc's path.

### 3.2 Definitions that are not `defun`

`defmethod` gets its own TLF and its own score (one method, one
number — the generic's dispatch is not this method's complexity).
A definer macro (`defcomponent`, `define-…`) is scored as the form
at its TLF, named by its second element; the walker counts whatever
branches appear in the macro CALL, not in the expansion. Reported
with the form's operator so a reader can tell them apart.

## 4. Decision of 2026-11-18 — the coverage workload is named in the report

A coverage figure is relative to what was run. The report header
carries the workload (`run-all` without QT3; `run-all :include-qt3 t`;
a `select-tests` selection; a single suite). Default for the tool is
whatever `verify-everything` runs without QT3, because that is the
run every change already pays for. The full gate figure is the
authoritative one and is run on demand.

The coverage run is always **cold**: `store-coverage-data` requires
recompiling the engine, which the warm image must not do.
`tools/crap.lisp` therefore has two entry points that can run apart:

- `(crap:collect-coverage &key workload out)` — cold; proclaims the
  policy, redirects fasls to a scratch cache (so the real cache stays
  uninstrumented), loads, runs the workload, writes
  `save-coverage` to `out` as a readable sexp (`*print-circle*`).
- `(crap:report &key coverage-file top (and-or t))` — anywhere, 161 ms
  for the CC half; reads the saved coverage, joins, scores, prints.

## 5. Cost — measured cold, same machine, 3 GB heap

| | baseline | instrumented | ratio |
|---|---|---|---|
| `impl` compile + load (clean fasl cache) | 28.7 s | 31.0 s | 1.08 |
| fasl footprint | 32 MB | 40 MB | 1.25 |
| max RSS after load | 655 MB | 816 MB | 1.25 |
| runtime — `perf-ratchet` whole run | 3.60 s | 4.43 s | 1.23 |

### 5.1 Runtime overhead — `perf-ratchet` cases, cold, cached fasls

`perf-ratchet` is the right instrument here because it already reports
each case as a ratio to a pure-CL calibration (19 ms in both runs), so
the instrumentation's cost shows as the ratio moving:

| case | baseline | instrumented | slowdown |
|---|---|---|---|
| var-for | 1.79× | 2.26× | 1.26 |
| var-let-for | 2.68× | 3.26× | 1.22 |
| fn-string | 4.79× | 5.47× | 1.14 |
| fn-strings | 6.95× | 7.89× | 1.14 |
| fn-numeric | 2.95× | 3.63× | 1.23 |
| xslt-vars | 2.58× | 2.89× | 1.12 |
| xslt-params | 0.84× | 0.95× | 1.13 |
| whole ratchet | 3.60 s | 4.43 s | 1.23 |

**12–26% slower, not the 2–5× of folklore.** Five of seven cases tripped
their ceilings under instrumentation — expected, and the reason the
coverage run must never be the run whose ratchet numbers count. A
40-minute full gate becomes ~50 minutes. The instrumented workload can
be the full gate.

Two more things the same run measured:

- **The proclaim is global**: 711 files instrumented, of which 177 are
  under `src/` — every Quicklisp dependency was instrumented too,
  paying compile time and RSS for records nobody reads. Stage 2 loads
  the dependencies first, then proclaims, then loads `impl`; only the
  project's files are then compiled under the policy.
- **52 `src/` files are absent from the map because `impl` does not
  load them** (clos-navigator, graph, form-schema, spec-cohesion,
  `dom/stp-navigator.lisp`, the collation tables). A file on disk with
  definitions and no coverage records is `:not-loaded`, reported as
  such — NEVER as 0% coverage, which would put every function in it at
  the top of the CRAP table for the wrong reason. The workload's
  system set is part of the workload's name (§4).
- The ratchet workload touched 16,052 of 286,999 records (5.6%) — a
  reminder that the figure is meaningless without the workload named.

The gate already runs at `--dynamic-space-size 3072` after nearly
exhausting 1 GB; +25% RSS from instrumentation is the number to watch
when the instrumented workload is the full gate. The heap-check
refusal idiom (`check-heap-for-qt3`) gains a coverage arm: refuse with
a message below 4 GB when instrumented.

## 6. Output and posture

**Report, not gate, in the first cut.** `spec-prose`'s argument
applies: ratcheting a number whose right value nobody has seen yet is
Deming's funnel. The report is a table sorted by CRAP descending:

    file  tlf  operator  name  cc  cc-compiler  expr-cov  branch-cov  crap  band

plus the three lists that make it actionable: (a) top-N by CRAP, (b)
functions with CC > 20 and branch-cov < 50% — the "add tests or
split" list, (c) §2.2 outliers where the compiler count exceeds the
source count — the "rule table is missing a macro" list.

**Ratchet, second cut, once the first report has been read**: a
ceiling on the COUNT of functions in the 60+ band (not the sum — one
305-CC function would dominate any sum), with the `perf-ratchet`
idiom of a named baseline and headroom. A function may not ENTER the
band; functions already in it are listed, not failed, until someone
takes one out.

## 7. Risks, each with the probe that settles it before the build

1. **TLF drift joins the wrong function** — §3.1. Probe: the
   self-check, run over all 229 files; the build is not done until
   every file is either joined-and-verified or `:unjoinable` with a
   reason. Prediction: ≥ 182 join cleanly in a loaded image (the 182
   that read cold today); the remainder are the `XSD`-style PLN cases
   and should resolve once loaded.
2. **Instrumented runtime is too slow for the full gate** — §5.1
   measures the ratio on `perf-ratchet`'s cases. If it is > 3×, the
   default workload stays `run-all` without QT3 and the full figure
   is an overnight run, which is still a number the project has never
   had.
3. **A file is absent from the map and gets scored as 0%.** Measured:
   52/229 absent under `impl`, all because their system is not loaded
   (§5.1), none because of an in-file policy override. Closure: absent
   files are `:not-loaded`, listed, never scored. A file-level
   `(declaim (optimize (speed 3)))` does not touch `store-coverage-data`;
   an explicit `(sb-cover:store-coverage-data 0)` would, and the same
   listing catches it.
4. **The compiler-count cross-check is noisy** (`case` expansion,
   constant folding). It is a list of outliers for a person, never a
   number in the score. If it lists more than ~5% of functions it is
   retired rather than tuned.
5. **`and`/`or` default changes the headline.** Both columns are in
   the report; the band uses the ON count; the README states which.

## 8. Stages and estimate

| Stage | Deliverable | Size |
|---|---|---|
| 1 | `tools/crap.lisp`: rule table + walker (the scoping prototype, hardened), `sf`-independent; `crap:cc-report` over `src/` | ~120 lines, half a session |
| 2 | `collect-coverage` cold driver + saved-sexp format + TLF self-check + join + `crap:report` | ~150 lines, one session, including one full instrumented gate run for the first real table |
| 3 | read the table; decide the ratchet shape; wire `crap:band-60-count` into `verify-everything` as a ceiling | small, after the table has been seen |

Model: Sonnet for stages 1–2 (mechanical, the decisions are made
here); the first reading of the table is a design conversation.

## 9. Prediction ledger (per feedback_prediction_ledger)

| Prediction | Basis | Outcome |
|---|---|---|
| sb-cover records can be attributed to a function without line maps | read the representation | **held** — source-paths end in the TLF index |
| `1 + #:THEN` equals source CC | reasoning about expansion | **held once, failed once** — optimisation folds branches; demoted to cross-check |
| the CL reader handles all of `src/` cold | assumed | **failed** — 47/229 files; became §3.1 |
| instrumented compile is "much slower" | folklore | **failed** — +8% |
| runtime overhead 2–5× | folklore | **failed** — 1.12–1.26× on `perf-ratchet`'s cases; the full gate is instrumentable |
| every `src/` file will be in the coverage map | assumed | **failed** — 52/229 absent because `impl` does not load them; became the `:not-loaded` rule |
| the project has conditional macros the table must learn | assumed | **failed** — none in `src/` today |


## 10. As built (stages 1 and 2, `tools/crap.lisp`)

Both stages built and run. `(crap:self-test)` pins the rule table at
26 hand-counted cases; `(crap:cc-report)` runs in a bare SBCL;
`(crap:collect-coverage)` + `(crap:report)` produce the joined table.

### 10.1 The scoping prototype under-counted, and the self-test found it

The walker skipped the CAR of any form whose head was itself a cons —
so every `and`, `or` or `if` inside a **`let` binding value or a
`cond` test list** was invisible. `(let ((a (and p q))) a)` scored 1
instead of 2.

This is the arc's own lesson repeating: the prototype produced a
plausible distribution and a plausible top-15, and nothing about the
output looked wrong. It was found by the twentieth line of a
hand-counted test table, written because the rule table IS the metric
and deserved pinning rather than trusting. Corrected, over the same
cold read of `src/`:

| | prototype | corrected |
|---|---|---|
| mean CC | 4.12 | **4.59** |
| CC > 20 | 19 | **36** |
| max (`scaffold-scan`) | 305 | **337** |

Every CC figure in §0 and §2.1 above is therefore low. The *ratio*
between the `and`/`or` policies, which is what that section argues
from, is unaffected.

### 10.2 The self-check found eight files, and all eight were its own fault

§3.1's per-file check was replaced by something stronger before it
ran: `sb-introspect:definition-source-form-path` gives the compiler's
OWN top-level-form index per definition, so the check is per-function.

Its first run condemned 8 files. Every one was a **false alarm**: a
name defined twice in one file, in two namespaces, at two indices —
`(define-condition xpointer-syntax-error)` at form 2 and
`(defun xpointer-syntax-error)` at form 4; `(defun same-key-p)` at 2
and `(define-hash-table-test same-key-p)` at 4; `(defun xsl-element-p)`
at 6 and `(define-compiler-macro xsl-element-p)` at 7. The indices
were right in all eight; the *question* was wrong, because it asked
whether some function of that name lived at that index rather than
whether the thing this definer defines does.

Fixed by mapping each definer to the sb-introspect types it should be
checked against (`*introspect-types-by-definer*`). A definer with no
entry is UNVERIFIABLE, never mismatched — "I cannot check this" and
"this is wrong" are different answers and only one should condemn a
file. **Result: 0 unjoinable, 0 partial, 177/177 loaded files
scored.** Risk 1's prediction ("≥182 join cleanly") was pessimistic in
the right direction: every file the workload loads now joins, verified
per definition.

### 10.3 Two collection defects, both found by running it

- **Redirecting fasls after loading the dependencies defeats the
  redirect.** ASDF finds no fasl at the new location and rebuilds all
  167 dependency systems — under the coverage policy, which is exactly
  what loading them first was meant to avoid. Order is now: redirect,
  then deps, then proclaim, then the project.
- **The dependency walk reached ASDF and UIOP themselves** and
  recompiled them mid-run (hundreds of `redefining UIOP/PACKAGE:...`
  warnings, rebuilding the machinery doing the loading). Systems
  already in the image are now skipped.

Together these took the instrumented set from **711 files to 177, all
of them under `src/`** — §5.1's recommendation, measured as done.

### 10.4 The first real table (`:workload :gate`, 2026-08-23)

Gate under instrumentation: 214,713 pass / 3 fail / 5 skip in 171 s —
much faster than the 40 minutes §5.1 assumed, because the gate skips
QT3 by default. 3,232 definitions scored, 177/177 loaded files joined,
0 unjoinable, 0 partial.

| band | count |
|---|---|
| 0–30 acceptable | 2,704 |
| 30–60 attention | 289 |
| 60+ high risk | 239 |

Top of the table:

| CRAP | CC | cov | definition |
|---|---|---|---|
| 10936 | 206 | 36.8% | `xsd/instance-validator.lisp:163` validate-instance |
| 10506 | 102 | 0.0% | `sparql/dispatch/equality.lisp:183` %rdf-compare |
| 1892 | 43 | 0.0% | `sparql/parser/main.lisp:171` sl-next-token |
| 1640 | 40 | 0.0% | `xnum/xnum.lisp:736` xnum-pow |
| 1491 | 337 | 78.3% | `dom/scaffold.lisp:1070` scaffold-scan |

**The metric immediately did its job on its own top row.** `scaffold-scan`
is the most complex function in the codebase by a factor of three and
is nowhere near the top by risk — the gate drives it hard (78.3%).
`validate-instance`, half its complexity, outranks it. That is the
whole argument for CRAP over CC alone, visible in the first table.

**Two instrumentation caveats, both measured, both real:**

- **An instrumented gate run cannot judge `perf-ratchet`.** It goes
  7 pass / 0 fail → 4 pass / 3 fail, because the 12–26% slowdown trips
  ceilings carrying ~35% headroom (var-for 2.11 vs 2.00, var-let-for
  3.16 vs 3.08, fn-string 5.47 vs 5.38). Confirmed against an
  uninstrumented control on the same HEAD: 214,714 / 2 fail. The
  remaining failures (`narrow-integer-constructors`) are present in
  BOTH runs and belong to neither this tool nor instrumentation.
- **The `:ratchet` workload produces a valid but nearly meaningless
  table** — a perf benchmark does not validate XSD instances, so
  `validate-instance` reads 0% there and `scaffold-scan` 24%. §4's
  point made concrete, and why the workload is printed above every
  table.

### 10.4.1 The first finding, and how it was checked before being believed

`src/sparql/parser/main.lisp` reads **0% under the full gate** while
the gate's SPARQL suites pass 11/11. That looked like a tool bug and
was treated as one until three probes said otherwise:

1. Calling `sparql:parse-sparql` directly in an instrumented image
   registers **818 hits** in that file — the machinery works.
2. The join discriminates: in the same gate artifact `eval/eval.lisp`
   is 74.7% and `dom/scaffold.lisp` 86.0%.
3. Running the curated SPARQL suite alone as a workload covers
   `sparql/ast.lisp` (28%), `eval/algebra.lisp` (41%),
   `results.lisp` (73%), `solution-compare.lisp` (71%) — and still 0%
   for the parser.

The curated tests build ASTs **programmatically** and never parse
query text; the text parser is exercised only by the DAWG corpus,
which is `.gitignore`d and cloned separately. So the SPARQL text
parser — 116 top-level forms, `sl-next-token` at CC 43 — has no
coverage in the run every change pays for. That is a real blind spot,
found by the tool on its first authoritative run, and it is a finding
about the gate rather than about the tool.

### 10.5 Deviations from this scope, and what is still not built

- The reader is `crap`'s own, not `code-dom`'s — `read-tlfs` never
  resyncs, so a file is `:partial` rather than silently drifted. In a
  bare SBCL this stops at the first package-dependent read (129 of 229
  files, worse than code-dom's 47, and deliberately so: a short honest
  prefix beats a long wrong list). In the loaded image, where the real
  collection runs, 0 files are partial.
- `sf`'s lenient reader was NOT given a TLF index (§3.1 option 3). It
  was not needed: `collect-coverage` reads in the loaded image.
- §2.2's compiler-branch cross-check is NOT built. The `:THEN` count is
  available in the artifact but nothing reports it yet; the
  `*introspect-types-by-definer*` check turned out to be the stronger
  instrument for the same worry (an unknown conditional macro), and
  shipping a second noisy one was not justified before the first table
  has been read.
- Stage 3 (the gate ratchet) is untouched, as scoped.


## 11. Review of the build (same day, Fable) — what the instruments missed

Posture: findings measured before anything was touched; fixes where
the fix was smaller than the finding; everything pinned. Gate after:
`crap-rule-table` 36/0 (now wired into `verify-everything`), plain
gate 214,751 with the only failures belonging to another session's
in-flight arc (§11.4).

### 11.1 Four silent omissions in the DENOMINATOR of the coverage half

The build's own lesson ("the wrong output is indistinguishable from the
right one") had been applied to the *numbers*; the review applied it to
*what was counted at all*. Four classes of definition were missing
from the table with nothing saying so:

| Omission | Measured | Fix |
|---|---|---|
| **Files instrumented by TIME, not by component.** The gate's test systems lazily load `src/` files *after* the policy was off — `xslt/serializer/*`, `xpath-stream/*`, `graph/*`, `stp-sink` — which compiled clean and were reported `:not-loaded` though the gate drives them hard (xpath-stream is a 21 s suite). | **21 of the "52 not loaded" were this tool's own doing** | Instrumentation is now an ASDF `perform :around` on `compile-op`, keyed on *the file being under `src/`*. No pre-load dance, no `dependency-closure` (40 lines retired), and a file is instrumented whoever loads it, whenever. 198 scored, 31 not loaded, 198 instrumented = 198 under `src/`. (The first cut of *this* method keyed on the system name and instrumented 27 test-suite files too — the test systems are project systems.) |
| **Function-bodied project definers under `:other`.** `define-xqx` and `define-validation-rule` both take `&body` and wrap it in a function. | **65 functions** outside the default table | `*project-function-definers*`; and the report now prints the `:other` histogram by operator, so the next such definer is a visible count rather than a silent absence. |
| **Definitions inside wrapper top-level forms** — `(let ((n 0)) (defun next …))`, `(eval-when … (defmacro …))`, macrolet-generated definers. | **17 definitions in 7 wrappers** never scored | `definitions-in` descends `*wrapper-forms*` and gives each definition a top-down PATH `(tlf sub …)`. sb-cover's record paths carry the inner position, so a nested definition is scored **exactly** by path prefix — not by its wrapper's coverage. (sb-introspect records only the TLF for a nested definition, so the compiler check verifies the outer index and nothing finer.) Pinned. |
| **`*root*` captured at load time** — a fasl loaded out of an ASDF cache would compute the repository root from the *cache* path. | latent (not hit — the file is always `load`ed as source today) | `#.` read-time capture. |

### 11.2 Two rule-table corrections, both pinned

- **`loop while (p)` scored 3; every other CC tool scores a while-loop
  2.** The first cut counted the loop *and* its `while`. Now: a loop's
  iteration costs `max(1, #for/as/repeat/while/until)` — each driver
  carries one termination test — plus 1 per `when/if/unless/always/
  never/thereis`. `(loop for x in xs while (p x))` is 3 (two tests),
  `(loop while (p))` is 2, bare `(loop …)` is 2 (Java's `while(true)`),
  `(loop repeat 3)` is 2. `scaffold-scan` moved 337 → 316.
- **Type specifiers are not code.** `(declare (type (or null string)
  x))`, `(the (or a b) v)`, `(check-type x (or a b))` all contain an
  `or` that is a union, not a branch. Measured **absent** in `src/`
  today (0 sites in `declare`/`the`; 15 `(or null …)` anywhere), fixed
  and pinned anyway — it is the cheapest wrong answer the table could
  give, and the table is the metric.

### 11.3 Smaller

- Loading `crap.lisp` as source warned on a forward reference
  (`collect-coverage` → `report`); `compile-file` had hidden it. Declaimed.
- The header claimed "3,596 definitions in ~160 ms" — the prototype's
  number, from code-dom's resyncing reader. A bare SBCL reads 1,398
  honestly (129 files stop at their first unloaded-package prefix); a
  loaded image reads all 3,529. Header corrected.
- `perf-ratchet` under instrumentation tripped 3 ceilings in one run
  and 4 in the next — noise at the ceiling, as the scope predicted;
  the tool says so inline.

### 11.4 Not this arc's, and left alone

The plain gate's 4 failures after the review are `engine-gap-regressions`
(`narrow-integer-constructors`, `string-subtype-constructors "language"`)
and `cold-compile-guard` (`+xsd-type-namespace+` undefined — introduced
by `cc7324d`, another session's typing-rung commit that landed during
this review; green on the HEAD the control ran against). Reported to
David, not touched: a path-limited commit from a second session is the
right instrument here, not a fix across arcs.

### 11.5 The first real table, corrected (gate, 214,748 / 4 / 5, 165 s)

3,529 definitions scored; bands 2,977 / 303 / 249. Top five unchanged
in order — `validate-instance` (207, 36.8%), `%rdf-compare` (102, 0%),
`sl-next-token` (43, 0%), `xnum-pow` (40, 0%), `scaffold-scan` (316,
78.3%) — and 28 functions on the "CC > 20 and coverage < 50%" list.
The SPARQL text-parser blind spot (§10.4.1) stands.


## 12. Stage 3 as built — and why CRAP cannot be gated in the gate

The scope's stage 3 was one line: "wire `crap:band-60-count` into
`verify-everything` as a ceiling." Building it hit a circularity that
reading the scope again would never have shown:

> CRAP needs per-function **coverage**.
> Coverage needs an instrumented build running a **workload**.
> The workload **is `run-all`**.

A CRAP suite inside `run-all` would need `run-all`'s coverage before
`run-all` has run. The alternative — gating against a stored artifact
— is worse than nothing: it passes green against whatever code the
artifact was built from, so the one change it is guarding is the one
change it cannot see.

So stage 3 splits along the line of **what each half can actually
see**:

| | where | cost | what it asserts |
|---|---|---|---|
| `cc-ratchet` | **in the gate**, last suite | ~700 ms, no coverage, no instrumentation | no function crosses CC 20 unaccepted; no accepted function grows |
| `risk-ratchet` | end of `collect-coverage` | free (the data is already there) | nothing new enters "CC > 20 and coverage < 50%" |

Both follow `*XSLT30-CEILING-SETS*`: a ledger measured on the
committed tree, moving one way, saying TIGHTEN when something
improves. Neither carries headroom — CC is an integer read off the
source and coverage from a fixed workload is reproducible, so unlike
`perf-ratchet` there is nothing to absorb. Ledgers as committed:
**97 CC ceilings**, **28 risk entries**. Gate after: **214,858 pass,
0 fail, 5 skip**; `crap-cc-ratchet` 97/0, `crap-rule-table` 42/0.

### 12.1 The first cc-ratchet passed green having checked nothing

Run in a bare SBCL it reported **0 failures**. It had read 100 of 229
files — everything else stops at the first symbol of an unloaded
package — so **0 of 95 ledger entries matched**, and every unmatched
entry was reported as a function that had *improved out of the band*.
Healthy-looking output; no information in it.

The bug was conflating two reasons an entry finds no function: it
improved (good news, drop the entry) or **its file was never read**
(it was not checked). Split, and unchecked entries now make the
ratchet **REFUSE** — naming the count, 63 of 95 in a bare SBCL —
rather than agree with you. Counted against *the ledger*, not against
a file total: what matters is not how much of the tree an image could
read but how much of what the ledger promises to watch actually got
watched.

Six synthetic cases now pin that the ratchet **can go red** — growth,
new arrival, two-at-once, and unreadable-is-unchecked-not-gone. A
ratchet nobody has watched fail is an assumption.

### 12.2 Reach depends on load order, so the suite runs last

The ledger was first generated with only `cl-xml-vocabularies/impl`
loaded (209 files readable). The gate immediately failed it with two
entrants in `src/xpath-stream/xpath-stream.lisp` — `run-stream-query`
(CC 41) and `compile-stream-query` (CC 25). **Neither was a
regression**: both had been over the threshold all along, in a file
the streamability suite loads and `impl` does not, so the generating
image could not read it.

That is a general hazard for any source-reading gate suite: what it
can see grows as earlier suites load their systems. Mid-gate the
ratchet reached 213 files; at the end, 216. So the suite is **last in
`run-all` on purpose**, and the ledger is generated the same way
(`run-all`, then `emit-cc-ceilings`) — otherwise a change in suite
order would silently narrow what is watched. 13 files remain out of
reach (clos-navigator, graph, form-schema, web): systems nothing in
the gate loads, so their complexity is unratcheted exactly as their
correctness is ungated.

### 12.3 Smaller

- `compile-file` caught a `return-from cc-ratchet` that a
  search-and-replace had also pasted into `emit-cc-ceilings`. Loading
  as source had not: SBCL compiles each toplevel form alone there, so
  the unknown block only surfaces when the whole unit is compiled.
  Worth remembering — `(compile-file "tools/crap.lisp")` is a cheap
  check the source-load path does not give you.
- `risk-ratchet` is skipped, loudly, when the workload failed:
  everything reads 0% covered then, so every risky function would look
  like a new arrival.

### 12.4 What stage 3 does NOT do

No ratchet on the 60+ CRAP band count, as the scope originally
sketched. The band is 249 functions and its membership moves with
coverage; the **28-entry risk list** (CC > 20 *and* coverage < 50%) is
the same signal with a named, reviewable ledger, and entering it is
precisely the anti-pattern the metric is named for. The band counts
stay in the report, where a person reads them.


## 13. Review of stage 3 — what the ratchet could be silenced by

Posture as before: measure first, fix what is smaller than the
finding, pin everything. Self-test 42 → 45. Gate after: **215,087 /
0 / 5**, `crap-cc-ratchet` 97/0, `crap-rule-table` 45/0.

The stage-3 theme was "a ratchet nobody has watched fail is an
assumption". The review asked the next question: **what would silence
this ratchet without anyone noticing?** Four answers, all real:

| How it could go quiet | Measured | Fix |
|---|---|---|
| **Break `crap.lisp` and the gate turns green.** The gate wiring (copied from `perf-ratchet`'s block) swallowed a load error and simply found no runner — no suite, no failure. | Verified: append garbage to the file → both suites vanish from the run. | A load failure is now a failed suite, `crap-load`. Verified red (`pass 0, fail 1`) on a deliberately broken file. |
| **Run `risk-ratchet` under a different workload.** The ledger was measured under `:gate`; under `:ratchet` every entry is a "new arrival", under a wider one entries are "gone". Neither is information about the code. | `:ratchet` would produce hundreds of failures; a file the workload does not load would report its entries as *improved out* (green). | The ledger records its workload; the ratchet declines a foreign one and **refuses** when entries sit in files the run did not load (same unchecked-not-gone rule as the CC side). Both pinned. |
| **Two definitions, one key.** `ledger-key` was file + name; a `defun` and its `define-compiler-macro`, or four `define-validation-rule XTSE0010` forms, shared one key — one function's ceiling silently covering another's. | **3 collisions** in `src/` (none in the ledger today). | Repeats in a file get `#2`, `#3` in file order; the first keeps the plain key, so **no existing entry changed**. Pinned. |
| **Paste the ledger wrong.** The two ledgers were data pasted into `crap.lisp`; both pastes broke the read (parens eaten, then fused into a docstring). | 2 of 2. | Ledgers are **generated files** — `tools/crap-cc-ledger.lisp`, `tools/crap-risk-ledger.lisp` — written by `emit-*-ledger :write t`, with provenance (date, commit, files-read / workload) as data. The ratchet prints both provenances every run, so a ledger nobody has regenerated shows as a date rather than being discovered as a surprise. |

Smaller: the forward-reference style-warning the last review fixed
for `report` had returned for `risk-ratchet` (and `join`,
`read-artifact`) — source-load compiles each form alone, `compile-file`
does not warn, so only one check path sees it; the declaim now names
every such call. Reader conditionals were checked as a determinism
risk to the CC ledger: 7 sites, all `sbcl`/`ccl` features, so the
count is the same in every SBCL image.

### 13.1 What the review confirmed rather than changed

- The 13 unreachable files are all in systems nothing in the gate
  loads; where a file is *partial* (e.g. `web/editor-server.lisp`
  stops at form 38) the 37 definitions before the stop are checked.
- Regenerating both ledgers after a full `run-all` reproduced exactly
  the committed 97 and 28 entries with no ordinals needed.

### 13.2 Standing limit, not fixed

Nothing schedules `collect-coverage`. The CC ledger is checked on
every gate run; the risk ledger only when a person runs the
instrumented collection, and it will age. The provenance line in
every gate run is the mitigation.

**Kept deliberately open** (David, 2026-08-23): scheduling it is a
cost decision that needs usage data we do not have, so it stays a
documented limit rather than an automated fix. See §14 and
`docs/crap-workflow-experiments.md`.


## 14. Packaged as a skill; the workflow question left open

David, 2026-08-23, pointing at **unclebob/crap4go**: *"It also comes
with a skill and perhaps we structure it that way — the tool is
reported to be very useful for AI but we haven't yet learnt how to use
it in our workflow yet — will take some deliberate experimentation so
let's keep the standing limit as part of its documentation and decide
when we have better data."*

Delivered: `.claude/skills/crap-metric/SKILL.md`, and
`docs/crap-workflow-experiments.md` as the log that will answer the
open question.

### 14.1 What crap4go's skill gave us, and where ours had to differ

Its SKILL.md is ~90 lines: frontmatter, Setup, Usage, Output,
Interpreting Scores, How It Works. A manual for a tool that is **one
command** — `go test -coverprofile` and analysis in a single shot.

Ours cannot be that, and the skill says so in its second section: the
circularity of §12 means there is no single command here, so the skill
is a **router by question shape** (the house form —
`engine-debug`, and CLAUDE.md's "route by the shape of the question")
rather than a manual. The cheap half answers most questions; the
expensive half is named with its cost so nobody reaches for it by
accident.

### 14.2 A real difference in the bands, measured

crap4go uses **1–5 clean / 5–30 moderate / 30+ crappy**. This repo's
report, built from the getotterwise article, uses **0–30 / 30–60 /
60+**.

Both call 30 a line, and it is not arbitrary — verified by
computation: a function with **CC 5 and no coverage scores exactly
30**, and so does one with **CC 30 that is fully covered**. That is
the threshold from the original Csallner & Smaragdakis paper, which
crap4go follows and the article loosens.

Measured over the same 3,529 functions:

| | 1–5 | 5–30 | 30+ |
|---|---|---|---|
| crap4go / original | 1,732 | 1,351 | **446** |

| | 0–30 | 30–60 | 60+ |
|---|---|---|---|
| this report | 2,979 | 301 | **249** |

Not changed. The bands are labels on a continuous number and the
report prints CC and coverage beside every score, so the label carries
the least information in the row. Whether to adopt the stricter
reading is listed in the experiment log's decision list, to be settled
with the same data as the rest.

### 14.3 The open question, stated as such

The skill does **not** prescribe a workflow, because we do not have
one. It names four candidate uses as falsifiable predictions (check
before changing; the coverage half as a post-change check; the
28-entry risk list as a refactoring queue; a review prompt), predicts
that **#3 pays first** — it needs no fresh run and its cost is already
paid — and defines what would count as evidence: **a decision that
changed because of a CRAP number**, not "the report looked
interesting".

The log asks for null results explicitly. A tool that is only recorded
when it helps will always look like it helps.

Review at ten rows, or at the next arc touching a function in the risk
ledger. Three decisions wait on that data: which use to promote into
the skill as prescribed, whether `collect-coverage` is worth
scheduling, and whether to adopt the stricter bands.
