# Census target: function conversion rules — the XPTY0004 the engine never raises

Consumed by `.claude/skills/judgment-census`. Scoped 2026-08-31 on
`32dfb6b` (the raise-sites arc landed as `d9bfe4e`), routed here from
that arc's close: the 106-case XPTY0004 skip bucket, largest in
`*qt3-known-expected-error-skips*`, now anchored to its raise sections
by the qt3-gap-anchors join (`qt3-gap-anchors:emit`, a tracked doc until 2026-10-02) §2. The forg0006-ebv-domain merge landed
(`b118e05`) between scoping and commit and took the bucket's one EBV
cell with it (`FORG0006_01`, the "+1 its audit named" — exactly as
routed below), so the bucket is **105** at commit. Re-mine the ledger
at run time regardless.

**David's scoping instruction, which this file obeys:** *"this might
not be a simple transform to algebra — the algebra may need to be
further developed. It may involve a series of judgment-census."*
Measured, both halves are right. The bucket is NOT one judgment; it is
**four judgments plus three residues**, two of which already have
instruments. This file is the census target for the one genuinely NEW
judgment — the §3.1.5.2 conversion pipeline — and the routing table
for everything else, so no later arc re-derives the split.

## The decomposition — where each of the 106 cells goes

Classified 2026-08-31 from the corpus `<test>` expressions (DOM over
`test/qt3tests/`, all 106 extracted before classifying). **The counts
are a starting claim, not a result** — per the census method the
target is data; Phase 0 re-derives this table and writes back what it
got wrong. Two `fn/remove.xml` cells were never displayed during
classification (output truncation) and are counted as UNSEEN rather
than guessed.

| door | cells | instrument | status |
|---|---:|---|---|
| **function conversion rules** (argument type + cardinality, context-item-as-argument, function-test args) | ~42 | **THIS census** + the signature table below | new |
| function coercion of callback RESULTS (§3.1.5.3) | 3 | already refuses correctly — measured today: `fn:filter(1 to 3, function($a){0})` → coded XPTY0004 with the fn:filter arc's message | done; cells become regression pins |
| value comparison dispatch (§3.7.1 via B.2) | ~30 | **typing-rung item 24, buckets 4+6** — `src/types/compare-table.lisp` + the 1,444-cell Saxon-arbitrated matrix + `test/compare-matrix-divergences.lisp` (636 entries, double-ratcheted). Bucket 6 (632 × "answers false where XPTY0004 is required") is scoped, instrumented, **undrained since 2026-08-24** | scoped, not run |
| arithmetic operator mapping (§3.5 via B.2's arith rows) | ~20 | second instance of the declared-domain pattern (`design_declared_domain_tables`); B.2's `+`/`-` rows transcribed the way the eq/ord rows were. Probe: `xs:date + xs:duration` ANSWERS (adds a day) where B.2 names no entry | pattern exists, instance does not |
| sort-key comparability (fn:sort / array:sort) | 6 | the same B.2 `ord` algebra consulted as a PREDICATE rather than evaluated | after item 24 |
| map constructor key rule (XQuery §3.11.1.1) | 2 | small; alongside this census | new |
| EBV (`fn:boolean(xs:date(…))`, case FORG0006_01) | 1 | the FORG0006 arc (`narrative/forg0006-ebv-domain-2026-08.md`) — all 31 drained +1, this cell among them; LANDED `b118e05`, row gone from the ledger | **drained** |
| UNSEEN (`fn/remove.xml`, 2 cells) | 2 | classify in Phase 0 | — |

Order recommended, cheapest QT3 yield first: **item 24 buckets 4+6**
(instrument already built and arbitrated; the build plan with its two
pre-pinned premises is `docs/typing-rung-scope.md` §20) → **this
census** → **the B.2 arithmetic instance** → sort + map-constructor
residues.

## Judgment

Given a value V and an expected SequenceType ST (a function
parameter's declared type), the function conversion rules either
produce the converted value or raise a type error — **which one, and
which converted value?** One pipeline (§3.1.5.2), reached from every
function-call door in the engine.

## Spec quotes (verbatim, with section numbers)

From `specs/xpath-rec31.xml` (the tracked REC), string value, id
`id-function-conversion-rules`:

> "[Definition: The function conversion rules are used to convert an
> argument value to its expected type; that is, to the declared type
> of the function parameter.]"

The pipeline, for a generalized atomic expected type: atomization →
each `xs:untypedAtomic` item **cast** to the expected type (XPTY0117
if namespace-sensitive) → numeric items **promoted** → anyURI
promotion → and for function-typed expected types, **function
coercion** (§3.1.5.3). Then the terminal sentence, already held to
the document by the `rule-delegation-quote` gate check:

> "If, after the above conversions, the resulting value does not match
> the expected type according to the rules for SequenceType Matching,
> a type error is raised [err:XPTY0004]."

XPath-1.0-compatibility mode prepends `V[1]` / `fn:string` /
`fn:number` leniencies for STATIC calls only — the same P1 premise
item 24 pre-pinned: **compat-gate the strictness, never delete the
leniency**.

Context-item-as-argument: F&O 3.1 states per function (fn:base-uri,
fn:node-name, fn:nilled, fn:has-children, fn:namespace-uri, …) that a
zero-arity call takes the context item, with two refusals — XPDY0002
absent context, XPTY0004 non-node context. These per-function
sentences are instances of one rule; the raise-site table
(`*derived-error-raise-sites*`) lists every carrier section.

## Domain + closure argument

The domain is (dynamic type of V) × ST. Open in general; **closed in
use by the F&O signature table**: F&O 3.1 carries **493 `class="proto"`
divs**, each a fully structured signature —

    <div class="proto"><code class="function">fn:has-children</code>
      (<code class="arg">$node</code><code class="as"> as </code>
       <code class="type">node()?</code>)
      <code class="as"> as </code><code class="return-type">xs:boolean</code></div>

so (function × arity → per-position SequenceType, return type) is
extractable by stylesheet, structurally, with a closure count. The ST
population in use is whatever appears in those 493 protos plus map/
array signatures — finite, enumerated by the artefact, not by hand.

**This is the algebra that needs developing, and the census must
refuse to hand-fix cells instead of building it.** Today the engine's
argument handling is `*fn-arg-conventions*` — a hand-curated
convention table defaulting every unregistered function to `:atomic`,
guarded by `tools/fn-signature-conformance.lisp`, whose own header
records TWO bug classes that regenerate because the table is
hand-curated (node-atomization 2026-06-12; :atomic-doesn't-cast
2026-08-26, where a manifest row that stops short "does not read as a
gap; it reads as a pass"). The derived signature table retires the
class: expected outcomes DERIVE from signature × pipeline, and the 42
refusals follow from data. New artefact set:

- `tools/fn-signatures.xsl` + `.sh` over the semantic F&O document →
  a tracked signature table (spec-cohesion component, like
  `error-raise-sites-derived.lisp`), with proto-count closure asserted
  in the transform (493 or terminate).
- One conversion core: per-position convert+check implementing the
  pipeline, consuming the table; `check-instance-of` /
  `check-item-type` (`src/eval/eval.lisp:6781/6628`) are the terminal
  match step and already exist. Numeric promotion machinery exists in
  the aggregate path (see skill `xpath-type-promotion`); reuse, don't
  re-derive.

## Edges

| edge | surface (how a value arrives) | site(s) | regime today | observes |
|---|---|---|---|---|
| built-in static call, per position | XPath `fn:f(args)` | `convert-fn-item` eval.lisp:5209 driven by `*fn-arg-conventions*` | LENIENT — `:atomic` default converts, never refuses | XPTY0004 owed |
| context item, zero-arity forms | `(1)[fn:has-children()]` | per-function context fetch | returns ()/false on non-node | XPTY0004 owed (XPDY0002 when absent) |
| dynamic call | `$f(args)`, `f#n` | §3.1.5.1 door | arity/non-function check — state unknown, probe in Phase 0 | XPTY0004 |
| function coercion, args + results | HOF callbacks | fn:filter arc's wrapper | **CORRECT** — refuses with coded XPTY0004 | regression pins |
| user function args (XSLT) | `xsl:function` call | `COERCE-FUNCTION-ARG-FOR-AS` instructions.lisp:5490 | the edge the as-conversion census EXPELLED as "probably XPTY0004"; now confirmed — it belongs HERE | XPTY0004, not XTTE |
| user function args (XQuery) | `declare function` call | XQuery call path — locate in Phase 0 | unknown | XPTY0004 |
| map/array function args | `map:get($m, $k)` etc. | same convention table | LENIENT | XPTY0004 |

**Write the expelled-edge confirmation back into
`as-conversion-error-code-assignment.md` when this census runs** — its
RUN 1 section left "function ARGUMENT" as *probably* not that family.

## Cell sources (mined, not invented)

- The 42+2 ledger rows (set, case) — mined at RUN TIME from
  `*qt3-known-expected-error-skips*` filtered to this door's
  classification, so the cells cannot drift from the ledger.
- The signature table's own boundary forms: for each distinct ST in
  the 493 protos, one conforming and one near-miss value per
  occurrence indicator.
- Named payoff cell for the miner check: **`K-SeqRemoveFunc-25`**
  (`remove(1 to 10, 1.0)`) must be in the mined set.
- Author additions on top only. Mind the polarity count: nearly every
  mined cell expects REFUSAL, so a positive companion set (arguments
  that must keep converting: untypedAtomic→expected, integer→double
  promotion, V[1] under compat) is REQUIRED, each entry also
  satisfying the derived oracle.

## Oracles, per edge, with warrant

Saxon-HE arbitrates every edge (`/opt/homebrew/opt/openjdk/bin/java`,
per the as-conversion target — not `/usr/bin/java`'s stub). The QT3
expectations cover the mined 42; beyond the corpus edge, Saxon is THE
oracle, agreement strong evidence, disagreement an investigation with
an internal-consistency leg. Unavailable = UNARBITRATED, counted.

## Kill floor

Measured 2026-08-31, warm image on the xpty0004-raise-sites tree
(cold verification required at census time):

    fn:has-children(1)          → :FALSE        (Saxon: XPTY0004)
    node-name("string")         → ()            (Saxon: XPTY0004)
    remove((1,2,3), 1.0)        → (2 3)         (Saxon: XPTY0004) ← the double ACTED as a position
    string-join("a string", ()) → "a string"    (Saxon: XPTY0004, $arg2 cardinality)
    (1)[fn:has-children()]      → ()            (Saxon: XPTY0004)

The instrument must rediscover all five unaided. Note the shape: these
are **silent wrong VALUES, not wrong error codes** — the worst class,
per the method's own history ("a wrong value beats an error for
staying invisible"). And the CONTROL the other way:
`fn:filter(1 to 3, function($a){0})` already raises coded XPTY0004 —
an instrument that indicts every door has found nothing.

## Ledgers to check first

- `*qt3-known-expected-error-skips*` — the 106 rows themselves; each
  cell this census fixes retires its row IN the same change, on the
  measurement.
- `*fn-arg-conventions*` + `fn-signature-conformance`'s manifest —
  the tables the derived signature artefact subsumes; decide their
  fate explicitly (the manifest's guard may survive as the
  table-vs-table agreement check).
- `*qt3-known-code-mismatch-skips*` — cells that will start raising
  may raise the WRONG code first.
- `*XSLT30-CEILING-SETS*` — XSLT function sets sharing the argument
  door.

## Expected friction

- **P1 everywhere**: XPath 1.0 compatibility mode legitimately wants
  the lenient conversions at STATIC calls; every strictness must be
  compat-gated. The `backwards`/`version` set counts are the watch.
- The `:atomic` convention is load-bearing for functions whose F&O
  type really is `xs:string`/atomizing — the derived table must
  reproduce today's correct conversions bit-identically before any
  refusal is added (phase-1-mechanism-only, as item 24 did it).
- `convert-fn-item` sits in eval.lisp near CC-ratchet pressure;
  design the extraction before the strictness, per the skill.
- 45 QT3 cells moving from SKIP to PASS changes gate totals; the
  per-suite diff must attribute every one.

---

# RUN 1 — 2026-08-31, on `cc41ec5`

Run per `.claude/skills/judgment-census`. This section is what the
target got WRONG or could not know, written back per the skill's rule
that *the target is data, not authority*. Where a claim held, it is
recorded as held — a target that is only ever corrected teaches nothing
about which of its claims to trust.

## The central number is wrong: the population is 402, not 493

The target says F&O 3.1 carries "**493 `class="proto"` divs**, each a
fully structured function signature". Measured:

    //div[@class='proto']    402
    //table[@class='proto']   91      all 91 nested INSIDE a wrapper div
    //*[@class='proto']      493      = 402 + 91, double-counting

A table is the layout a LONG signature gets, not a signature of its
own. **The closure population is 402.** The error matters in both
directions: a `//div` stylesheet reports 402 and is right by accident,
a `//*` one reports 493 and double-counts, and neither looks wrong.

**And 493-vs-402 is only the first of three silent ways this one markup
convention loses rows**, each measured while scoping and each now an
assertion in `tools/fn-signatures.xsl` rather than a comment:

| # | trap | what it costs | assertion |
|---|---|---|---|
| 1 | outermost vs all proto-classed elements | 91 double or 0 | outermost + nested = all |
| 2 | `code[@class=…]` on the CHILD axis | the 91 table-form signatures come back NAMELESS, args=0, types empty — `fn:error/3` emits as one plausible row in 402 | every emitted row has a name |
| 3 | `@class` is MULTI-VALUED (`class="small function"` for long names) | 9 more nameless rows, with descendant axes already in place | every emitted row's arg count = its type count |

Assertions 2 and 3 had to be moved INSIDE the row loop, onto the very
variables the row is built from. Written above the loop with their own
independent `descendant::` selects they passed the falsification
variant that moved the row's `$args` to the child axis — *an assertion
that re-derives its own operand does not guard the emission; it guards
a second expression that happens to agree today.*

## The domain, and the closure argument that actually works

Partition of the 402 by prefix: **fn 230, op 66, xs 50, array 21,
math 14, map 11, eg 10.** XPath 3.1 and XQuery 3.1 carry **ZERO**
protos, so F&O is the whole source.

Callable-by-name — the population subject to §3.1.5.2 — is
fn+math+map+array (276) less §1.4's **three notation examples**
(`fn:function-name` with a literal `parameter-type`, twice, and an
`fn:median` this specification does not define) = **273**. `op:` is the
arithmetic door's, `xs:` is the cast door's, `eg:` is §14's
non-normative examples.

**The ST population in use is 43 distinct SequenceTypes** — 20
generalized-atomic forms, `item()*`/`item()?`, four node forms, the
four map/array forms, and 11 distinct `function(...)` types. *That
enumeration IS the closure argument: (V × ST) is open in general and
finite in use, because ST ranges over a set the artefact counts.*

## The cell count: the target said ~42 and was RIGHT

Re-mined at run time (the ledger is 73 XPTY0004 rows at `cc41ec5`, not
the 105/106 the target was written against), every `<test>` extracted
from the corpus and classified BY EXPRESSION:

| door | cells |
|---|---:|
| **function conversion rules — THIS census** | **42** |
| callback-RESULT coercion (§3.1.5.3) | 3 |
| sort-key comparability | 6 |
| arithmetic operator mapping | 20 |
| map constructor key rule | 2 |

42 + 3 + 6 + 20 + 2 = 73, exactly. The target's routing table is
confirmed in every row, including its two UNSEEN `fn/remove.xml` cells:
one is `K-SeqRemoveFunc-25` (this door), the other was a
value-comparison cell item 24 retired.

**The ledger history the target asserts is also confirmed**, and my own
first inference from the arithmetic was the thing that was wrong:
106 (`d04613a`) → **105** (`b118e05`, the EBV arc taking `FORG0006_01`,
exactly as routed) → **73** (item 24 retiring 32 XPTY0004 rows plus one
of another code).

## The kill floor: 5/5 rediscovered, and 7 cells are not this engine's

All five named cells were reproduced cold before any fix, and all five
now raise XPTY0004 — Saxon-arbitrated, with known-good controls.

**35 of the 42 drained.** The other 7 are accounted for, not
outstanding:

- **Six are STATIC type errors by construction.** They use the corpus
  idiom `if (current-dateTime() eq dateTime(current-date(),
  current-time())) then <legal> else <illegal>` — a condition TRUE at
  run time, so the illegal branch is never evaluated. They exist to
  make a static analyser report an error no dynamic evaluation reaches.
  (`fn-filter-007`, `fn-for-each-pair-032`, `fn-function-arity-010/012`,
  `fn-has-children-012/013`.)
- **One is XPDY0002's judgment**: `fn-has-children-006` is
  `fn:has-children(.)` with an ABSENT context item.

## What the target could not know: the pipeline was STARVED, not missing

The target frames the work as building "ONE conversion pipeline core".
`CONVERT-FN-VALUE` / `CONVERT-FN-ITEM` (`src/eval/eval.lisp`) have
implemented §3.1.5.2 — cardinality check included — since 2026-08-06.
**What never existed was the EXPECTED TYPE for a built-in call.** So
the arc is: supply the data the pipeline was waiting for, and route the
three starved doors (`eval-function-call`, `apply-named-function`,
`eval-named-fn-ref`) through it.

Two consequences the target's framing would have missed:

- **P1 needed no gate built.** `coerce-fn-arg` has branched on
  `*xpath-1.0-compat*` into `-bc`/`-strict` since long before this arc;
  both new checks sit inside the strict arm. Nothing to re-derive from
  `docs/typing-rung-scope.md` §20.
- **One spec step had to be ADDED to the shared core**: §3.1.5.2's
  untypedAtomic clause (step 2b). Absent, it was harmless while only
  declared functions reached `convert-fn-item`; the moment the built-in
  doors did, every `xs:untypedAtomic` argument would have been REFUSED.

## The context-item edge cost three tries at ONE question

Which words in F&O identify the functions whose omitted argument
defaults to the context item.

1. `"defaults to the context item"` — matches **8 of the 33** zero-arity
   sections. A paraphrase test UNDER-counts, and an under-count here is
   a refusal silently not made.
2. `"context item"` anywhere in the section — separates all 33
   correctly and is **still wrong, because it is a proxy.** It typed
   `fn:string-length()`'s context item as that function's 1-arity
   argument, `xs:string?`, and `fn:string-length()` is
   `fn:string-length(fn:string(.))` — so `1 ! fn:string-length()`
   started raising XPTY0004 for a call the specification defines.
   **No refusal cell could see it. The positive companion set caught it
   on the first run.** *A proxy that separates the set you looked at can
   still be about the wrong thing.*
3. The sentence that STATES THE REFUSAL, which is what shipped:
   *"If the context item is not a node, type error [err:XPTY0004]."*
   **Fifteen sections carry it verbatim, with no variation.** It
   excludes exactly the five the proxy got wrong (fn:string,
   fn:string-length, fn:normalize-space, fn:number, fn:data) and the
   four whose extra argument has nothing to do with the focus (fn:error,
   fn:collection, fn:uri-collection, fn:random-number-generator).

## Yield, and one the target did not predict

QT3 (gate sets), baseline `cc41ec5` vs branch, both run to completion
with engine pinned and `SYSDIR` printed:

    cc41ec5   10,627 run / 10,627 pass / 0 fail / 2,942 skip
    branch    10,662 run / 10,662 pass / 0 fail / 2,907 skip

**+35 pass / −35 skip. 17 sets changed, every one upward, ZERO
regressed sets.**

**22 CODE-MISMATCH rows also went stale, which the target did not
predict** — cases raising the WRONG code that now raise the expected
one, because the signature check refuses at the argument door before
the implementation reaches its own less specific code
(`fn/function-arity` ×6, `fn/for-each-pair` ×9, `fn/filter` ×3, plus
matches/replace/tokenize/for-each/CombinedErrorCodes). *A door audit's
yield is not only the refusals it adds; it is also the refusals it
moves upstream of a worse answer.*

## Expected friction, scored

| the target predicted | measured |
|---|---|
| "P1 everywhere; every strictness must be compat-gated" | TRUE, and free — the gate already existed at `coerce-fn-arg` |
| "the derived table must reproduce today's correct conversions bit-identically before any refusal is added" | HONOURED by construction: the check runs for its REFUSAL only and discards the converted value, so the legacy coercion still runs on the original |
| "`convert-fn-item` sits near CC-ratchet pressure; design the extraction before the strictness" | PAID — `convert-fn-args` replaced three copies of one loop in the three doors, so the strictness went in once |
| "45 QT3 cells moving from SKIP to PASS" | 35, plus 22 code-mismatch rows; every one attributed |

## Still open, and routed

- **the arithmetic door (20 cells)** — B.2's arithmetic rows as the
  declared-domain pattern's second instance. Untouched here.
- **sort-key comparability (6)** and **map constructor keys (2)**.
- **the 3 callback-RESULT coercion cells** already refuse correctly and
  are this census's known-good control, exactly as the target says.
