# Census target: the inferred static type of an expression, and XPST0005

Consumed by `.claude/skills/judgment-census`. Written 2026-09-01 as the
precondition `docs/static-typing-scope.md` §4 requires before option B
builds.

## Judgment

**What SequenceType does an expression have, inferred statically and
pessimistically — and is that type `empty-sequence()` for an expression
that is not `()` or `data(())`?**

Two errors ride on one inference. XPST0005 is the narrow, closed one
(a single spec sentence over the inferred type); XPTY0004 is the wide
one (inferred type is not a subtype of a required type). **They share a
single inference surface, which is the whole design constraint** — see
Domain, below.

## Spec quotes (verbatim, with section numbers)

All from the tracked `specs/xpath-rec31.xml`. To be re-extracted by
stylesheet (`tools/spec-prose.lisp`) into this file before the build
lands, per [[feedback_spec_prose_extraction]] — the lines below are
POSITIONS, and the quoted fragments are checked against them, not
retyped from memory.

- **§4.1, line 11670** — the Static Typing Feature is *optional*, and
  "requires implementations to detect and report type errors during
  the static analysis phase."
- **§2.2.3.1, lines 2047 / 2073** — "all type errors are detected
  during static analysis and serve to inhibit the dynamic evaluation
  phase."
- **§2.2.3.1, line 2099** — static analysis may raise a type error
  "even though execution of the expression on certain inputs would be
  successful." *Pessimism is licensed; this sentence is the warrant
  for every over-approximation below.*
- **XPST0005, line 2244** — with the feature in effect, an inferred
  static type of `empty-sequence()` for an expression other than `()`
  or `data(())` is a static error.
- **§4.1 ¶2, the MAY clause** — without the feature, an implementation
  MAY still raise at analysis time an error the expression would
  NECESSARILY raise at evaluation time.

▶ **XPath 3.1 supplies NO inference rules.** The XPath 2.0 Formal
Semantics, which defined them normatively, was dropped from the 3.x
line. Every rule in the Edges table below is therefore DERIVED, not
quoted, and that is the single largest warrant weakness in this file.

## Domain + closure argument

**The domain is the set of IR heads the compiled XPath IR can
produce**, because `static-type-of` is a total function over exactly
that set.

**It is closed, and closed BY CONSTRUCTION rather than by inspection:**

- `src/eval/ir-manifest.lisp` declares the vocabulary — **68 heads**
  as of `278ba88`.
- `tools/ir-manifest-conformance.lisp` (gated) asserts set equality
  between that declaration and `EVAL-XPATH-IR`'s top-level `(car ir)`
  dispatch, both directions.
- The inference table must therefore be keyed on the manifest and
  checked total against it at load time, so a head without a rule is
  a LOAD ERROR, not a silent fallthrough.

That chain is the closure argument. It is worth stating why it is
load-bearing: **this manifest was measured drifted on 2026-09-01** —
67 declared against 68 dispatched, `:namespace` never listed — in the
file whose stated subject is drift. A total walk generated from the
pre-fix manifest had a silent hole on the one input nobody tested.
*The closure argument is only as good as the guard that re-derives it,
which is why the guard landed before this build began.*

**One door that is NOT closed, and is declared open:** the manifest's
own header records that an unrecognised head falls through to a
function call. Until `(:call …)` is an explicit head, "total over the
manifest" and "total over the IR" are different claims. This file
asserts only the first.

## Edges

One row per path by which a type arrives at the judgment. Surfaces,
not functions.

| edge | surface (how a value arrives) | regime | preprocess | refusal | observes | separator |
|---|---|---|---|---|---|---|
| E1 literal/constructor | `:literal :number :map-ctor :square-array :curly-array :inline-fn :named-fn-ref` | exact | none | none | the syntactic form alone | type is known exactly; no approximation |
| E2 axis step | the 12 `:axis` heads + `:attribute` | over-approx | node test refines | none | axis + node test | all collapse to `node()*`-ish; refinement is optional |
| E3 arithmetic | `:+ :- :* :div :idiv :mod :neg :pos` | derived table | operand types | XPTY0004 | `b2-arith-derived.lisp` — **already a table** | the B.2 result-type column IS the rule |
| E4 comparison/logical | 6 value + 6 general + 3 node + `:and :or` | exact | none | none | nothing — always `xs:boolean` | 17 heads, one rule |
| E5 conditional | **`:if`** | **union** | both branches inferred | XPST0005 iff both empty | least common supertype of the two branches | **the head all 9 former ledger rows sit behind** |
| E6 sequence | `:sequence :to :union :intersect :except` | union / fixed | member types | XPST0005 | union over members; `:to` is `xs:integer*` | occurrence arithmetic, not just item-type |
| E7 binding | `:for :let` (value) vs `:some :every` (boolean) | mixed | body inferred under binding | — | two rules, not one | quantifiers are E4 in disguise |
| E8 type operators | `:cast :castable :treat :instance-of` | exact | the declared type | XPTY0004 on `treat` | the type argument is written down | `castable`/`instance-of` are `xs:boolean` |
| E9 function call | the fallthrough door | **checked** | arg types inferred | **XPTY0004** | F&O signature table via `fn-seq-type-ir` | the door the 38 are actually won at |
| E10 path/filter/map | `:path :filter :simple-map :string-concat` | over-approx | last step / operand | — | last step's type; `\|\|` is `xs:string` | filter never widens, may narrow occurrence |
| E11 compile stamps | `:xpath-1.0-compat :in-scope-namespaces :default-element-namespace` | transparent | — | — | the child's type, unchanged | 3 heads, one pass-through rule |

## Cell sources (mined, not invented)

- **The 48 XPath-applicable `staticTyping` corpus cases**, enumerated
  and run cold 2026-09-01 (`tools/static-typing-probe.lisp`; truth
  table in `docs/static-typing-scope.md` §5.3). 38 are the prize; 5
  already pass; 4 raise a wrong code for unrelated reasons; 1 is
  already correct.
- **The 266 `code="XPST0005"` expectations across 60 corpus files** —
  almost all `any-of` ALTERNATIVES. These are not prize; they are the
  calibration envelope, and they are the source of the negative cells.
- **The 15 `ST-Axes001…015`** cases carry the E2 rules; the set-level
  dependency means `qt3-case-applicability` cannot see them
  (it reads case-level only), which the probe works around.
- Author additions allowed only on top, and only for heads the corpus
  does not exercise — which, per the Kill floor below, is most of them.

## Oracles, per edge, with warrant

**▶ STOP AND READ. There is NO strong oracle for this judgment, and
this is the field the template exists to make impossible to skip.**

Measured 2026-09-01 against Saxon-EE 12 (licence live):

- **Saxon does NOT implement the Static Typing Feature.** It returned
  VALUES for all nine former ledger rows, statically and dynamically.
  No `staticTyping` switch exists (`-XYZ:?`, config features: zero
  mentions).
- Its static leg demonstrably WORKS on the same harness in the same
  run — `fn:filter(1 to 10, 1)` raises static `XPTY0004`, uncatchable
  inside `xsl:try` — so this is a measurement, not an absence of
  evidence.
- What Saxon implements is the **§4.1 MAY clause**: it raises only the
  NECESSARILY wrong. That is option C, which drains none of the nine.

Warrants, honestly graded, **never blended**:

| edge | oracle | warrant |
|---|---|---|
| E9 (function call), E3 (arith) | the F&O signature table + `b2-arith-derived.lisp`, both already DERIVED FROM SPEC and gated | **frozen-from-spec — the strongest available here** |
| E1, E4, E8, E11 | frozen-from-spec; the type is written down or fixed | frozen-from-spec |
| E5, E6, E7, E10 | **the gated corpus only**, and only where a case exists | gated corpus — weak; most heads have NO case |
| E2 (axis steps) | `ST-Axes001…015` — 15 cases, all currently `value` | gated corpus, single set |
| **calibration (must NOT raise)** | the 266 `XPST0005` any-of alternatives + the whole gate | gated corpus — **this is the binding constraint** |

**Saxon can still arbitrate ONE thing, and it is worth using for
exactly that:** whether a raise is *necessary* (option C). If our pass
raises where Saxon does not, that is not automatically wrong — the
feature licenses pessimism — but if Saxon raises where we do NOT, we
are under-approximating and that IS a defect. *The oracle is one-sided;
design the cells accordingly* ([[feedback_one_sided_oracle]]).

## Kill floor

**The instrument must rediscover, before any novel finding is
trusted:** the nine former ledger rows —
`fn-filter-{007,016,019,022}`, `fn-for-each-pair-032`,
`fn-function-arity-{010,012}`, `fn-has-children-{012,013}` — all of
which are `value` today on this engine AND on Saxon
(`cc0360e`/`278ba88`, `docs/static-typing-scope.md` §5.1).

Every one is the SAME shape: `if (always-true) then <function-item>
else <non-function>`, whose dynamic answer is correct because the
offending branch is never taken. So the kill floor is precisely **E5's
union rule feeding E9's argument check**, and a pass that does not
turn all nine has not implemented the judgment.

**The second, harsher floor — the one that catches a pass that cheats:**
`fn-filter-{006,008,009,023}` and `fn-function-lookup-711` already
raise `XPTY0004` DYNAMICALLY today. A static pass must not change
their code, and must not start reporting them at a different phase in
a way the driver counts differently. A pass that turns the nine by
being indiscriminately pessimistic will also break these five, and the
266 alternatives, and much of the gate.

## Ledgers to check first

- `*qt3-known-expected-error-skips*` — the 9 rows were RETIRED into
  `*qt3-unsupported-features*` by `649e99d`; they are no longer here.
- **`*qt3-unsupported-features*` — `staticTyping` lives here now.** On
  completion this entry and the driver's headnote sentence retire
  TOGETHER; they are one claim in two places (scope §4).
- `*qt3-known-code-mismatch-skips*` — the 4 wrong-code cases from
  §5.3 (`fn-unparsed-text-lines-{007,009,011}` → `XTDE0000`;
  `ST-Data001` → `XPST0003`) belong here or fixed, and neither is a
  static-typing question.
- `docs/census-targets/xpty0004-partition.md` — sub-buckets P2a/P2b
  already recorded that these nine have correct dynamic answers.

## Expected friction

- **`XPTY0004` has 13 raise sections and FAILED this census's own
  precondition** — it is the named anti-pattern in scope §3 risk 3.
  This build must not add a 14th. One inference surface, one raise
  site per code.
- **Default OFF.** The feature is optional (§4.1). Gating the pass
  behind a flag that defaults to NIL makes over-pessimism unable to
  regress a single currently-passing test, which converts risk 2 from
  a calibration problem into a measurement problem. The corpus's own
  model is the same: cases DECLARE the dependency.
- `sequence-type-subtype-p` returns `T` for any comparison involving
  `NIL` or `:none` — "an undeclared or never-returning end cannot be
  judged". An inference that returns NIL for an unknown head will
  therefore SILENTLY PASS every check. **That is the failure mode most
  likely to make this build look correct while doing nothing**, and it
  is the reason the table must be total at load time rather than
  falling back to NIL.
- Two sequence-type representations exist and must not be confused:
  the XSLT compiler's `parse-sequence-type` → `(ITEM-TYPE .
  OCCURRENCE)` with `:exactly-one` etc., and eval's `(:seq-type
  ITEM-TYPE [:? :* :+])`. This build uses the EVAL one, because
  `sequence-type-subtype-p` and the F&O signature table already speak
  it.
