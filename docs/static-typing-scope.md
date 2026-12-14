# The XPath Static Typing Feature — scope

<!-- audience: contributor -->

*Scoped 2026-08-31 (Fable 5) on `a56dd43`, from measurements against
the tracked spec (`specs/xpath-rec31.xml`), the QT3 corpus
(`test/qt3tests/`) and the harness (`test/qt3-driver.lisp`).
Narrative: `memory/narrative/static-typing-scope-2026-08.md`.*

*Decision probes run 2026-09-01 on `cc0360e` — §5 below. The three
probes §3 asks for are answered; **the recommendation is DEFER
option B**, and the reason is that no oracle exists. Option B's
substrate is measured and ready; its correctness is uncheckable.*

## 0. The assumption this scope corrects

The opening assumption was that implementing static typing would mean
implementing "many, if not all, of the remaining missing refusals".
Measured, it is the reverse: **static typing drains exactly 9 of the
60 declared missing refusals, and none of the other 51.**

The ledger (`*qt3-known-expected-error-skips*`, rendered in
the qt3-gap-anchors join, `qt3-gap-anchors:emit`, §1) holds 60 cases across 16 codes. The 9
XPTY0004 rows — fn-filter-{007,016,019,022}, fn-for-each-pair-032,
fn-function-arity-{010,012}, fn-has-children-{012,013} — every one
carries `<dependency type="feature" value="staticTyping"/>` in the
corpus, and the XPTY0004 partition
(`docs/census-targets/xpty0004-partition.md`, sub-buckets P2a/P2b)
measured that their **dynamic answers are correct**: the offending
branch is never taken, so only a static analysis of the two branch
types raises. The driver already records the verdict
(qt3-driver.lisp, the ledger's headnote): *"THE NINE XPTY0004 ROWS
THAT REMAIN ARE NOT A GAP IN THIS ENGINE … Retire these only if
static typing is ever implemented."*

The other 51 rows are dynamic refusals — FODT0002 ×7, FORG0008 ×5,
FORX0003 ×5, FORX0002 ×4, FOCA0002 ×4, FODC0002 ×2, the FOTY
function-item family ×15, XQST0031/0087 ×6, XPST0003 ×1, XPST0081 ×1,
XQDY0137 ×1 — drainable now, by the established spec-driven-repair /
judgment-census method, with no static machinery. FOTY0012–15 are
*type* errors but the corpus asserts them dynamically; they do not
wait on this feature either.

## 1. What the specification actually requires

All line references are into the tracked `specs/xpath-rec31.xml`;
quotes landed into any artefact must go through an extraction
stylesheet per `feedback_spec_prose_extraction`, not be retyped.

- **§4.1 (line 11670), the definition:** the Static Typing Feature is
  an **optional** feature "and requires implementations to detect and
  report type errors during the static analysis phase."
- **§2.2.3.1 (lines 2047, 2073):** with the feature in effect, a
  processor *must* raise type errors during static analysis; "all
  type errors are detected during static analysis and serve to
  inhibit the dynamic evaluation phase." Line 2099: static analysis
  may raise a type error "even though execution of the expression on
  certain inputs would be successful" — pessimism is licensed.
- **XPST0005 (line 2244):** with the feature in effect, an inferred
  static type of `empty-sequence()` for an expression other than `()`
  or `data(())` is a static error.
- **§4.1 ¶2, the MAY clause:** *without* the feature, an
  implementation MAY still raise, at analysis time, an error the
  expression would necessarily raise at evaluation time —
  implementation-dependent.

**XPath 3.1 gives no inference rules.** The XPath 2.0 Formal
Semantics (which normatively defined the static rules) was dropped
from the 3.x line; the corpus's own set description says
"(pessimistic) static typing". The calibration of pessimism is
implementation-dependent — which makes the oracle question (§3,
risk 1) load-bearing.

## 2. The corpus footprint (measured 2026-08-31)

- **35 `staticTyping` dependency declarations in 15 files.** Two are
  set-level: `prod/AxisStep.static-typing.xml` (15 cases,
  XPath-applicable) and `prod/FLWORExpr.static-typing.xml` (28 cases,
  XQuery). ~33 are case-level, across fn/filter, fn/for-each-pair,
  fn/function-arity, fn/has-children, fn/data, fn/innermost,
  fn/outermost, fn/function-lookup, fn/function-name,
  fn/unparsed-text{,-available,-lines}, fn/parse-xml-fragment.
  **Maximum corpus prize ≈ 76 cases**, of which 9 are in today's
  gate (the ledger rows) and 43 sit in the two unimplemented sets.

  ▶ **CORRECTED 2026-09-01 by measurement (§5.3): the XPath-applicable
  prize is 38, not 76.** The 76 counted `prod/FLWORExpr.static-typing`'s
  28 cases, which are XQuery FLWOR syntax and not reachable through the
  XPath front end at all, and it counted declarations rather than cases
  the feature would actually turn. Of the 48 XPath-applicable cases,
  38 would be drained by the feature; the other 10 are already passing
  (5), raising the wrong code (4) or already correct (1). Sizing a
  feature by *declarations* over-counts it — the question is how many
  cases CHANGE ANSWER, and only running them says.
- **266 `code="XPST0005"` expectations across 60 files** — almost all
  `any-of` *alternatives*, the corpus's accommodation for ST
  processors. They are not prize; they are the calibration surface: a
  claimed feature must raise inside that envelope and must NOT refuse
  a plain-asserted passing test.
- **Neither dedicated static-typing set is in
  `*qt3-implemented-sets*`**, and — as measured on 2026-08-31 —
  `staticTyping` was NOT in `*qt3-unsupported-features*`, so the
  harness ran the case-level cases, holding the 9 as ledger rows.

  ▶ **SUPERSEDED by `649e99d` (option A, landed the same day):**
  `staticTyping` IS now in `*qt3-unsupported-features*`, so all 33
  case-level cases skip as not-applicable and **0 of the prize sits in
  the gate today**. This is why §5.6 notes that B buys no gate
  movement on its own.

  Note, still live: `qt3-case-applicability` reads **case-level**
  dependencies only; if the two set-level sets are ever added to the
  implemented list, set-level dependency reading must be added with
  them. `tools/static-typing-probe.lisp` reads both, which is why it
  can see `AxisStep.static-typing`'s 15 cases at all.

## 3. Options, sized

**A — Reclassify the 9 into the corpus's feature channel (small,
behaviour-neutral, do regardless of B).** Add `"staticTyping"` to
`*qt3-unsupported-features*` (carrying the retire-condition comment),
delete the 9 ledger rows (the qt3-gap-anchors join renders from the
ledger on demand; it was a tracked doc to regenerate until 2026-10-02).
Ledger 60/16 → 51/15, and the missing-refusals bucket then holds only
genuine gaps. This is the harness's own taxonomy —
`qt3-case-applicability` exists for exactly this, and the partition's
recorded lesson is "mine the DEPENDENCIES" — the corpus had already
priced the question. Watch: any currently-RUN staticTyping case that
PASSES dynamically flips pass → not-applicable, so per-suite totals
move; diff per suite, don't eyeball the total.

**B — Claim the feature (the real arc; a decision, not a default).**
A static-type inference pass over the compiled IR: a SequenceType
(item-type × occurrence) inferred per IR head, pessimistically;
XPTY0004/XPST0005 raised at analysis time; all type errors moved
ahead of evaluation (§2.2.3.1's "all"). Substrate already in place
from the typing-rung arcs: the sequence-type parser
(`parse-sequence-type`), the atype spine + symbol plists, both halves
of appendix B.2 as data (`compare-table.lisp`,
`b2-arith-derived.lisp`), the derived function-signature table
(`fn-signature-admits-arity-p`), and the naming rung's resolver. The
new work is the inference judgment itself and the per-IR-head rules —
size unknown until the IR-head count is measured (decision probe).
Prize: ≈76 corpus cases max, 9 in the current gate. Risks below.

**C — the §4.1 MAY clause (partial static analysis, no claim).**
Raise only errors that *necessarily* occur. **C does not drain the
9** — their evaluations succeed, so nothing is "necessary" — and it
wins no corpus case that B doesn't. Recorded to close the door: C is
not a path to the ledger rows.

### Risks on B, each with its probe

1. **No oracle may exist.** Saxon-HE does not claim the QT3
   staticTyping feature; Saxon-EE has an optional static
   type-checking mode (verify — and the EE evaluation licence
   expires ~2026-09-13). If no oracle answers, the whole arc runs
   PREDICTION-ONLY against a corpus whose expected pessimism is
   implementation-defined. Probe first; this can kill the arc.
2. **Calibration.** Too little pessimism fails the 76; too much
   refuses plain-asserted passing tests (a regression the 266 any-of
   alternatives only partly absorb). The corpus is the only
   normative-adjacent calibration that exists.
3. **The judgment must be born closed.** XPTY0004 has 13 raise
   sections and failed the census precondition; the *static-type-of*
   judgment must not repeat that — ONE inference surface (one generic
   over IR heads), so the census holds by construction. Every IR head
   is a door; a second inference site is the defect class.
4. **Schema-awareness.** `AxisStep.static-typing` pessimism interacts
   with element declarations in scope; the schema-aware arcs make
   this reachable but it widens the rules.

## 4. Discipline carried forward (the point of this scope)

Whichever option runs:

- **Spec attribution:** §2.2.3.1, §4.1 and ERRXPST0005 quotes enter
  tracked artefacts by extraction stylesheet only
  (`feedback_spec_prose_extraction`); the qt3-gap-anchors join is
  GENERATED on demand — change the ledger, never a copy of the join.
- **Judgment-census:** before B builds, write
  `docs/census-targets/static-type-xpst0005.md` from the TEMPLATE —
  the XPST0005 raise rule is a single spec sentence with a closed
  domain, a clean census candidate; the inference surface is designed
  so the door enumeration is the IR-head list.
- **Measure cold first** (spec-driven-repair): run the two dedicated
  sets + the ~33 case-level cases against the engine before any code;
  the truth table is the arc's opening artefact.
- **On completion of B:** retire the driver headnote sentence and the
  feature-gating entry together — they are one claim in two places.


## 5. Decision probes — measured 2026-09-01 on `cc0360e`

Run per §3's "each with its probe". Instruments landed with this
section: `tools/static-typing-probe.lisp` (truth table + the
differential harness generator) and, for the risk-3 precondition,
`tools/ir-manifest-conformance.lisp` (now in the gate).

### 5.1 Probe 1 — the oracle. **NONE EXISTS.** (risk 1, arc-deciding)

Saxon-EE 12 (licence live, 13 days remaining) was given all nine
former ledger rows. **It returned values for all nine — it does not
raise, statically or dynamically.**

This is not a licence problem, and that distinction is the whole
finding. The same harness proves Saxon's static leg *works*:

| control | Saxon-EE | this engine |
|---|---|---|
| `fn:filter(1 to 10, 1)` | **static `XPTY0004`, uncatchable in `xsl:try`** | dynamic `XPTY0004`, caught |
| `fn:count(1) + xs:date(…)` | **static `XPTY0004`, uncatchable** | dynamic `XPTY0004`, caught |
| `xs:integer("abc")` | dynamic `FORG0001` | dynamic `FORG0001` |
| `1 idiv 0` | dynamic `FOAR0001` | dynamic `FOAR0001` |
| `1 + 1` | value | value |
| **the nine ledger rows** | **value** | **value** |

Saxon exposes no `staticTyping` switch (`-XYZ:?` lists none; the
config-feature list mentions it zero times). It raises only what is
*necessarily* wrong — which is **exactly option C, the §4.1 MAY
clause**, the option §3 already recorded as draining none of the nine.
So Saxon is not an unreachable static-typing oracle; it is an oracle
for the option that wins nothing.

Note the second column: on the two necessarily-wrong controls **this
engine already emits the same code Saxon does, just later** — dynamic
rather than static. Both conform (§4.1 permits the early raise;
neither claims the feature). Option C is therefore substantially
*already ours* at the code level, which is one more reason it is not
a path to the nine.

**Consequence: option B would run PREDICTION-ONLY.** XPath 3.1 gives
no inference rules (§1), the corpus's expected pessimism is
implementation-defined, and no reachable processor implements the
feature to arbitrate against.

### 5.2 Probe 2 — the inference surface. **67 declared heads → ~25–30 rules.**

`src/eval/ir-manifest.lisp` already declares the vocabulary. The rule
count is well below the head count because categories collapse to one
rule each:

| category | heads | rules | note |
|---|---|---|---|
| `:axis` | 11 | 1 | `node()*`, refined by node test |
| `:arithmetic` | 8 | 1 | `b2-arith-derived.lisp` already IS this table |
| value/general/node comparison + `:logical` | 17 | 1 | all `xs:boolean` |
| `:stamp` | 3 | 1 | transparent; pass the child's type through |
| everything else | ~28 | ~20 | mostly distinct |

Plus one door the manifest's own header flags as open: an
unrecognised head falls through to a function call, where
`fn-signature-admits-arity-p` and the derived signature table do the
work.

**The sharp fact: `:control` has exactly one head, `:if`, and every
one of the nine former ledger rows is that head's branch-union rule.**
The whole ledger prize sits behind one inference rule over an
already-declared vocabulary.

### 5.3 Probe 3 — the cold truth table. **38 is the prize.**

`(static-typing-probe:report)`, feature gate bypassed, 48
XPath-applicable cases:

| classification | n | meaning |
|---|---|---|
| **prize** | **38** | expected an error, we return a value — the feature would drain these |
| already passing | 5 | we already raise the expected `XPTY0004` |
| **wrong code** | **4** | `fn-unparsed-text-lines-{007,009,011}` raise `XTDE0000` where `XPTY0004` is expected; `ST-Data001` raises `XPST0003` where `FOTY0012` is expected |
| already correct | 1 | `parse-xml-fragment-022` expects no error |

**Four of the 48 are ordinary gaps that need no feature at all** —
they are drainable today by the established spec-driven-repair method,
and they were invisible while the whole bucket sat behind a feature
gate. That is the reusable lesson: a feature gate hides *unrelated*
defects that happen to share its cases.

### 5.4 Risk 3's precondition — **the manifest had already drifted.**

§3 risk 3 requires the inference judgment be "born closed", with the
IR-head list as the door enumeration. Measured: **the manifest
declared 67 heads; `EVAL-XPATH-IR` dispatches 68.** `:namespace` (the
namespace axis) rides the same grouped `case` arm as the other axes
and had never been declared. Nothing in the tree compared the two.

This is drift in the file whose *subject* is drift — `ir-manifest.lisp`
opens by explaining that an undeclared vocabulary drifts silently, and
then did so. A total walk generated from that manifest would have had
a silent hole on exactly the input nobody tested, which is precisely
risk 3's defect class: an unenumerated door.

Settled with this section: `:namespace` declared, and
`tools/ir-manifest-conformance.lisp` added to the gate, checking set
equality both directions against the top-level `(car ir)` dispatch
only. Falsified in both directions before landing (removing
`:namespace` fails it; declaring a bogus head fails it) per
[[feedback_falsify_the_guard]].

### 5.5 The instrument, and why it outlives the decision

`(static-typing-probe:write-differential-harness DIR)` emits a **pure
XSLT 3.0** harness — no vendor, no jar, no licence — that runs on
Saxon's CLI, inside oXygen, or through this engine's own
`transform-string`. It exists because `xsl:catch` catches *dynamic*
errors only, so the three outcomes are a feature detector rather than
error handling:

- stylesheet will not compile → **static** (feature in effect)
- `xsl:catch` fires with a code → **dynamic** (feature not in effect)
- a value comes back → no error at all

The `xsl:evaluate` variant (§10.4: its XPath compiles at run time, so
its static errors surface as catchable dynamic ones) trades that
discrimination for many expressions per compile and for errors
attributable to the expression under test.

**This is the calibration rail risk 2 asks for.** If B is ever built,
every expression that moves `VALUE → error` is either one of the 38 or
a regression, and this measures exactly that transition across the
corpus without a licence.

Two costs, both paid in this session and both recorded in the tool:
an undeclared `fn:` prefix (XSLT does not predeclare it as XQuery
does) made 10 of 14 cells report a static error for the wrong reason,
and only the 4 cells that still answered correctly revealed it; and a
uniform `XTDE3175` across every cell meant dynamic evaluation was
disabled, not that the engine was broken. **The controls are what make
a `VALUE` result mean something** — see
[[feedback_uniform_probe_answer_is_harness]].

### 5.6 The recommendation

**Defer option B.** Cheap prize, ready substrate, no way to check
correctness:

- **oracle** — none, confirmed from three directions
- **prize** — 38 cases, and **0 currently in the gate**, since
  `649e99d` retired `staticTyping` into `*qt3-unsupported-features*`;
  B buys no gate movement unless the two dedicated sets are enabled too
- **cost** — ~25–30 rules; all nine former ledger rows behind one head
- **calibration** — 266 `XPST0005` any-of alternatives are the
  envelope, with nothing to calibrate against

The asymmetry is the argument: the cost is knowable and the
correctness is not. Revisit if a processor implementing the feature
becomes reachable, or if the two dedicated sets are being promoted for
other reasons.

**Drainable now, without any of this:** the 4 wrong-code cases in
§5.3, and (unrelated to the feature, found by the same harness) the
`xsl:evaluate` defect where multi-item ATOMIC sequences collapse to a
single text node — `(1,2,3)` returns 1 item, `/cases/case` correctly
returns 6. Its error legs are conformant and agree with Saxon on all
five codes.

**Model tier if B is ever built:** Opus for the inference-rule
derivation — spec reasoning over a closed vocabulary where the
single-surface constraint is a design property that must hold by
construction; Sonnet is adequate for filling in per-head rules once
the generic exists.


## 6. Option B — BUILT 2026-09-01 (partial: 28 of 48)

David authorised the build over §5.6's DEFER recommendation. The
recommendation is not withdrawn — no oracle appeared — so the arc runs
prediction-only and "does not regress" is the binding constraint.
Narrative: `memory/narrative/static-typing-build-2026-09.md`.

### What landed

- **`src/eval/static-type.lisp`** — ONE inference surface,
  `static-type-of`, keyed on the manifest's CATEGORY with per-head
  overrides, **checked TOTAL against `+XPATH-IR-HEADS+` at load time**
  (a head with no rule is a LOAD ERROR). 19 heads DECLINE explicitly,
  spelled `:UNKNOWN`; declining is countable, an absent rule is a bug.
- Wired into `eval-ir-with-environment` BEFORE `eval-xpath-ir`, since
  §2.2.3.1 makes static errors "inhibit the dynamic evaluation phase".
- **`*static-typing-enabled*` defaults to NIL.** §4.1 makes the
  feature optional; inert-by-default is what makes over-pessimism
  unable to move a currently-passing test.
- **`tools/static-typing-guard.lisp`** — 38 checks, gated, falsified
  seven ways (three when it was built, four more when the XPST0005
  coverage was added). It covers BOTH raise sites: the first pass guarded only
  the XPTY0004 path (`%check-call-arguments`), so the XPST0005 block
  in `static-check-ir`'s own walk could be deleted with the gate still
  green — measured 2026-09-01, deleting it reds exactly the 2 new
  checks and none of the original 26. One of the 38 checks asks
  `%xpst0005-exempt-p` directly rather than an outcome: the exemption
  is a name match (`()` and `data(())` BY NAME), and an unrecognised
  function infers `:UNKNOWN`, which suppresses the raise — so a
  wrongly-exempt `Q{other}data(())` and a correctly-non-exempt one
  produce the same outcome, and only the predicate separates them.

### Measured

| | first pass | **after the path prover** |
|---|---|---|
| corpus cases turning | 28 of 48 | **43 of 48** |
| of which already passed dynamically | 5 | 5 |
| **prize actually turned** | 23 of 38 | **38 of 38** |
| spurious raises across the 48 | 0 | **0** |
| gate impact (feature off) | none by construction | none by construction |

▶ **The 38-case prize of §5.3 is fully turned.** The 5 that remain of
the 48 are: `fn-filter-023` (function coercion), `fn-has-children-012`
(`:simple-map` context), `parse-xml-fragment-022-st` (XPST0005 on a
call result), `ST-Data001` (XPST0003 vs an expected FOTY0012, not this
feature), and one already-correct case that expects no error.

### ARBITRATED 2026-09-08 — the oracle §5.1 says does not exist, does

§5.1's "no oracle exists" was measured against Saxon only, and is
narrower than it reads: Saxon never claimed the feature, but XmlPrime
did, and its Pedantic mode implements the dropped XPath 2.0 Formal
Semantics. Of the refusals it can judge, **it confirms one and accepts
54**. See `docs/static-typing-arbitration.md`; the 93 below is the
number that prompted the question, and the arbitration is the answer to
it. The feature gate stays shut — now for a measured reason.

### The calibration number, stated plainly

Run with the feature forced ON across the whole gate corpus (10,342
expressions the XPath front end parses):

| | |
|---|---|
| static pass raises on | 165 |
| of which the corpus EXPECTS that code | 72 |
| **would newly refuse a case the corpus does not fail** | **93** |

**These are not regressions** — the feature is off, so nothing in the
gate can move — but they ARE the honest cost of ever CLAIMING it, and
they are the reason §6's feature gate stays shut. They are dominated
by cardinality pessimism (an inferred `?` where the signature declares
exactly one) and by the `item()` context-item choice below. Cardinality
is NOT relaxed, because `fn-for-each-pair-032` turns on exactly it.

*The corpus's 266 `XPST0005` any-of alternatives absorb some of this
and clearly not all of it, which is what §3 risk 2 predicted.*

### Why the feature gate STAYS

`staticTyping` remains in `*qt3-unsupported-features*` and the driver
headnote stands. 20 of 48 still fail; retiring the gate now would turn
20 skips into 20 failures. §4's "headnote and feature-gate entry
retire together on completion" is a COMPLETION condition, and 28/48 is
not completion.

### The remaining 20, by what each needs

- ~~**15 × `ST-Axes` (XPST0005)**~~ — **DONE.** One model, not
  fifteen cases: track a static node-kind + name through the path
  steps and detect a provably empty intersection. Three facts carry
  it — the principal node kind of every axis but `attribute`/
  `namespace` is ELEMENT (§3.3.1.1); attributes and text nodes have no
  children; a document node has no attributes, no parent, and is not
  an element. Predicates are ignored, which is sound for an emptiness
  proof because a predicate can only remove nodes.
- **`fn-filter-023`** — the function-coercion rule (declared param
  `xs:integer` against `xs:string+` arguments).
- **`fn-has-children-012`** — `:simple-map` checking its LHS against
  the RHS's declared context-item type.
- **`parse-xml-fragment-022-st`** — XPST0005 on a call result.
- **`ST-Data001`** — NOT this feature: raises XPST0003 against an
  expected FOTY0012, and predates the arc.

### The one aggressive choice, named

`:context-item` infers `item()` (§2.1.1's context item static type,
undeclared). This makes **`fn:has-children(.)` a static type error** —
correct under the feature, licensed by §2.2.3.1's "even though
execution of the expression on certain inputs would be successful",
and the clearest single illustration of why the feature is optional.
Two kill-floor cases are unreachable without it. When a context item
type IS declared (`xsl:global-context-item`, a QT3 environment), the
rule should read it; that narrowing is NOT built.


## 7. What the second increment taught (2026-09-01)

Two defects, both of which LOOKED like honest declines, and neither
found by re-reading:

1. **`:root` is absolute and was being treated as relative.**
   `%axis-reachable-kinds` short-circuited on an unknown input kind
   before reaching its `:root` case — and a path's first step always
   starts from unknown — so all five `/…` cases silently declined.
2. **A raw subtype check is the WRONG QUESTION for a function
   argument.** §3.1.5.2 converts before it tests: atomization,
   untypedAtomic cast, numeric promotion, anyURI→xs:string. Without
   those the pass produced **167 spurious refusals**, `math:exp(0)`
   among them, because `xs:integer` is not a subtype of `xs:double?`.
   Wiring the conversion rules in took 167 → 93.

And two mistakes INSIDE that fix, each caught by re-measuring rather
than by reading:

- `:exactly-one` was passed where `occurrence-subtype-p` spells
  exactly-one as `NIL`; it fell through that function's final
  `(eq a b)` clause and reported every exactly-one argument as a
  cardinality failure — **64 of the spurious**.
- `:item` was included in the "it's a node, so abstain" set. `item()`
  is the TOP type, not a node, and it is exactly what the `:if` union
  produces when branches disagree — so abstaining on it abstained on
  the nine. **43/48 → 34/48**, while the spurious count barely moved.

*The common shape: in an inference pass, "I don't know" is a legal
answer, so a defect that turns knowledge into ignorance raises nothing
and reads as caution. Only a score that should have moved and didn't
reveals it.*
