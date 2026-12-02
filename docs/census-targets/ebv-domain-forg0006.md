# Census target: the Effective Boolean Value DOMAIN (FORG0006)

Written 2026-08-30, against `d04613a`. Consumed by
`.claude/skills/judgment-census`.

**Read `docs/ebv-door-census.md` first.** The 2026-08-27 arc censused
the same judgment along a different axis and this target is the
complement, not a repeat:

| | 2026-08-27 (`ebv-door-census.md`) | this target |
|---|---|---|
| question | **routing** — *which* door | **domain** — what the one door *accepts* |
| defect | typed-value unwrap lived in the fn-layer wrapper; `and`/`or`/`some`/`every`/`xsl:if` reached the `/types` core directly | the core's `(t t)` "silently true" default and its `(listp x) → some` fold |
| result | twelve doors closed onto one core | *(this arc)* |

Census 1's repair is *why* every door now answers identically. It
never asked whether the answer they agree on is correct.

## Judgment

Given an XDM value, does it HAVE an effective boolean value — and if
not, the processor must raise `err:FORG0006` rather than invent one.

## Spec quotes (verbatim, with section numbers)

Extracted by stylesheet from the tracked `specs/xpath-rec31.xml`
(via `specs/to-semantic-xhtml.xsl`, which puts the section id on the
section), section `id-ebv`. Not paraphrased, not typed from memory.

**XPath 3.1 §2.4.3 Effective Boolean Value:**

> [Definition: The effective boolean value of a value is defined as
> the result of applying the fn:boolean function to the value, as
> defined in Section 7.3.1 fn:boolean FO31.]

> The dynamic semantics of fn:boolean are repeated here for
> convenience:

> If its operand is an empty sequence, fn:boolean returns false.

> If its operand is a sequence whose first item is a node, fn:boolean
> returns true.

> If its operand is a singleton value of type xs:boolean or derived
> from xs:boolean, fn:boolean returns the value of its operand
> unchanged.

> If its operand is a singleton value of type xs:string, xs:anyURI,
> xs:untypedAtomic, or a type derived from one of these, fn:boolean
> returns false if the operand value has zero length; otherwise it
> returns true.

> If its operand is a singleton value of any numeric type or derived
> from a numeric type, fn:boolean returns false if the operand value
> is NaN or is numerically equal to zero; otherwise it returns true.

> In all other cases, fn:boolean raises a type error [err:FORG0006]FO31.

> Note: For instance, fn:boolean raises a type error if the operand is
> a function, a map, or an array.

**The same section enumerates the implicit doors** — this is the spec's
own edge list, not one assembled by grep:

> The effective boolean value of a sequence is computed implicitly
> during processing of the following types of expressions:
> Logical expressions (and, or) / The fn:not function / Certain types
> of predicates, such as a[b] / Conditional expressions (if) /
> Quantified expressions (some, every) / General comparisons, in
> XPath 1.0 compatibility mode.

**And its closing note EXCLUDES a door census 1 listed:**

> The definition of effective boolean value is not used when casting a
> value to the type xs:boolean, for example in a cast expression or
> when passing a value to a function whose expected parameter is of
> type xs:boolean.

That sentence is why **`fn:filter` is not an edge of this judgment**:
its callback is declared `as xs:boolean`, so the conversion is
function coercion (XPTY0004), not EBV.

**Correction to this target, written after reading the guard rather
than the census document.** The draft above said "census 1 listed
`fn:filter` as a door and that was wrong for this arc". Census 1's
door TABLE does list it — and census 1 *already caught and reverted
that*, on the same day. `test-gap64-ebv-doors` carries the ruling with
F&O 3.0 §16.2.2 quoted by name — *"there is no conversion to an
effective boolean value"* — and the note that those cells "said
`(:value "0")` for one day, 2026-08-27, when the EBV door repair
over-reached to a site the spec excludes". So this arc did not find
that; it re-derived it independently from the XPath side and agrees.
The document is the stale artefact, the guard is the record — which is
the same lesson in miniature as the array arm below, where a comment
said no test distinguished a case that three gated tests did.

Measured cost of not knowing it here: `fn:filter` scored 43/45 "wrong"
in this arc's first probe run — a uniform column, i.e. the harness-bug
signature, not a finding.

## Domain + closure argument

**Closed, and closed BY CONSTRUCTION rather than by enumeration.** The
six rules above partition the whole XDM value space: five positive arms
plus a total "in all other cases" arm. There is no value for which the
judgment is undefined, so the domain needs no lattice and no
membership check — the closure is the sixth rule.

The partition, restated as the decision the code must make:

| # | condition | answer |
|---|---|---|
| 1 | empty sequence | `false` |
| 2 | sequence whose FIRST item is a node | `true` (length irrelevant) |
| 3 | singleton `xs:boolean` or derived | that value |
| 4 | singleton `xs:string` / `xs:anyURI` / `xs:untypedAtomic` or derived | length > 0 |
| 5 | singleton numeric or derived | not (NaN or zero) |
| 6 | **everything else** | **`err:FORG0006`** |

Two consequences worth stating because the corpus tests both and they
are easy to get backwards:

- Rule 2 beats length. `(node, 93.7, 'x')` is `true`, not an error.
- **An empty ARRAY is rule 6, not rule 1.** `fn:boolean([])` is one
  item that happens to have zero members — `boolean-010b` asserts
  FORG0006. Same for `array{}` and `map{}`.

## Edges

Surfaces, one row per way a value can arrive at the judgment. The
first six are the spec's own list; the rest are this engine's
additional language surfaces reaching the same core.

| edge | surface | regime | refusal | observes | separator |
|---|---|---|---|---|---|
| `fn:boolean` | explicit call | XPath 3.1 §2.4.3 | FORG0006 | value | direct |
| `fn:not` | explicit call | same | FORG0006 | inverted value | direct |
| `and` / `or` | logical expr | same | FORG0006 | value | direct |
| `if` | conditional | same | FORG0006 | branch taken | branch |
| `some` / `every` | quantified | same | FORG0006 | value | direct |
| predicate `a[b]` | filter step | same (positional when numeric) | FORG0006 | selection | `count()` |
| XQuery `if` / `where` / quantified | XQuery 3.1 §2.4.3 | same | FORG0006 | value | direct |
| `xsl:if` / `xsl:when` `test=` | XSLT | same | FORG0006 | content emitted | Y/N marker |
| SPARQL `FILTER` | SPARQL §17.2 | **DELIBERATELY DIFFERENT** | drops the solution | — | — |

**SPARQL FILTER is an edge that must NOT be converged.** The core
dispatches on `*ebv-mode*`; §17.2 gives an empty sequence / unbound a
type-error where XPath gives `false`, and FILTER's `handler-case`
turns that into "drop the solution". Census 1 probed this and recorded
it as a real, intended divergence. Any tightening here must be gated
on `:xpath` mode or it silently rewrites SPARQL semantics.

**`fn:filter` is NOT an edge** — see the spec note quoted above.

## Cell sources (mined, not invented)

1. **The corpus's own 31 named cases**, read through the DOM
   (`parse-qt3-file` / `qt3-children`), never grep: `fn/boolean.xml`
   16, `prod/QuantifiedExpr.xml` 11, `fn/not.xml` 2,
   `fn/one-or-more.xml` 1, `misc/CombinedErrorCodes.xml` 1.
2. **Both sides of every rule in the partition** — for each of rules
   1-5 a truthy and a falsy representative, so the instrument cannot
   score well by refusing everything.
3. **Rule 6 by TYPE FAMILY**, not by the families the bucket happens
   to name: temporal (`dateTime` `date` `time` `gYear`), durations
   (`dayTimeDuration` `yearMonthDuration`), `QName`, binary
   (`hexBinary` `base64Binary`), and the three §2.4.3 note calls out
   (function, map, array).
4. **Axes the rule does not mention, one near-miss control each** —
   because a cell set blind along an unnamed axis looks exhaustive:
   - *emptiness of a non-string* — `xs:hexBinary('')`,
     `xs:base64Binary('')`, `array{}`, `map{}`. These separate "the
     leak is the silently-true default" from "the leak is a length
     rule applied to the wrong types". **This axis paid: `array{}` is
     the one input in the whole set where the engine's doors DISAGREE
     with each other.**
   - *sequence length and first-item kind* — `(1,2)` vs `(node,93.7)`
     vs `(93.7,node)`, the last being the corpus's `boolean-004`.
   - *all-falsy sequences* — `(false(),false())`, `(1,0)`. A `some`
     fold answers `false` here, which LOOKS correct and is a refusal
     the oracle would otherwise never see missing.
   - *derived types* — `xs:nonPositiveInteger('0')`, census 1's own
     cell, kept as the regression floor for that repair.

**A named cell that must be in the set:** `boolean-010b`,
`fn:boolean([])`. It is the empty-array trap; if the mine does not
contain it, the mine is broken.

## Baseline, measured cold before any repair

45 inputs x 15 doors = 675 cells (10 doors also arbitrated by Saxon).

- **All 31 corpus cases return a VALUE. Zero raise FORG0006.** The
  bucket is entirely live; nothing in it is stale.
- The 16 permitted-input rows are **correct at all 15 doors** —
  census 1's routing repair holds.
- The 26 forbidden-input rows are **wrong at all 15 doors**, and 22 of
  them give ONE answer at every door. The single-core hypothesis
  measured, not assumed.

## Oracles, per edge, with warrant

- **Saxon HE 12.9** (`SaxonXSLT/.build/.../saxon-xslt`, the SaxonC
  bridge — the Java route is unusable, there is no JRE on this host)
  arbitrates the 10 XPath/XSLT doors. **446 of 450 cells; agrees with
  the spec-derived expectation on all 446.**
- **4 cells UNARBITRATED, not passed**: `some`/`every` over
  `(node,93.7)` and `(93.7,node)`. Saxon collapses
  `some $q in <singleton> satisfies E` to `E` and returns the operand
  rather than a boolean, so those cells measure its optimizer. Making
  the operand depend on `$q` did not defeat it.
- **Two probe shapes that must be got right, both caught by controls
  rather than by inspection:**
  1. Saxon rejects most rule-6 cells at COMPILE time, which `xsl:try`
     cannot catch and which fails the whole stylesheet. Wrapping the
     value as `subsequence((E), $one)` with `$one` read from the
     source document defers the check to run time — *except* for
     `some`/`every`, where that same wrapper triggers the collapse
     above; those are run one cell per stylesheet, where a compile
     failure IS the refusal.
  2. The ENGINE signals FORG0006 from two different mechanisms — an
     `xpath-evaluation-error` carrying the code in a slot, and a plain
     `simple-error` carrying `err:FORG0006` in the MESSAGE. A probe
     reading only the slot scores every one of the latter as a crash,
     i.e. it is blind to the code being censused. Read both.
- Corpus expectations arbitrate the 31 named cases (W3C warrant).

## Kill floor

The instrument must rediscover, on `d04613a` before any repair:

- all 31 corpus cases returning a value (it does: 31/31);
- `fn:boolean(xs:hexBinary('03'))` → `true`, want FORG0006;
- `fn:boolean((1,2))` → `true`, want FORG0006;
- `boolean-010b` `fn:boolean([])` → `false`, want FORG0006;
- and it must come back CLEAN on the 16 permitted-input rows, which it
  does at all 15 doors — a check that fires everywhere has found
  nothing.

**Polarity warning.** 26 of 45 inputs expect a refusal, so an
instrument that refused everything would score 26/45 and read as a
large improvement. The 19 positive rows are not decoration; they are
the half that catches an over-tightening, and `dayTimeDur-zero`,
`double-nan`, `float-0`, `boxed-nonPos-0` and `seq-2-false` are there
specifically because a naive "refuse anything not obviously true"
would take them.

## Ledgers to check first

- `*qt3-known-expected-error-skips*` — the 31. **Check for entries
  that go stale in OTHER buckets too**: fifteen `fn:sum/avg/min/max`
  FORG0006 entries already went stale at `1ee4286` and were pruned, so
  this bucket is purely the boolean/quantified side, and the
  `qt3-expected-error-ledger` suite fails the gate on survivors.
- `*qt3-known-assert-type-failures*`.
- `+GUARD33-DECLARED-FAILURES+` (SPARQL) — because the repair touches
  a core SPARQL FILTER reaches on purpose.
- `test-gap64-ebv-doors` / `test-xquery-ebv-doors` — census 1's
  standing guards, 58 assertions that assert the CURRENT answers.
  Some of them encode "silently true" and will have to move; each move
  is a claim to justify, not a number to fix.

## Expected friction

- The `(listp x)` arm is reached by internal callers that may be
  passing multi-item sequences and relying on the `some` fold. The
  gate is the instrument that will say which.
- `(1 to 5)` is an `XPATH-RANGE`, **not** a `listp` — it never reaches
  the sequence arm at all and falls to the silently-true default. A
  repair that only fixes the list arm will leave every range leaking.
- Arrays are `SIMPLE-VECTOR`s and CL strings are vectors too; the
  fn-layer's `(vectorp x)` arm is ordered after `(stringp x)` for
  exactly that reason. Anything added near it inherits that ordering
  constraint.
- `xs:hexBinary` / `xs:base64Binary` are their own structs, NOT typed
  values wrapping strings, so they reach the default arm rather than
  the string arm. Verified by probe, because the opposite would have
  made `xs:hexBinary('')` answer `false` and look like a length rule.

---

# Outcome — 2026-08-30/31

## What the target got right, and what it got wrong

**Right:** the closure argument (six rules, the sixth total, so no
lattice needed); the single-core prediction (one edit moved all
fifteen doors); the `array{}` axis, which was the one input where the
doors disagreed with each other; the ledger warning (one MORE stale
entry turned up beyond the 31 — `FORG0006_01`, ledger-coded XPTY0004);
and the expected friction (`crap-cc-ratchet` refused the core at cc 24
and the extraction it forced improved the code).

**Wrong, and both found by the GATE rather than by the census:**

1. **The numeric axis had no INFINITY on it.** It had zero, NaN, a
   decimal zero, a float zero and a boxed derived zero — and rule 5
   turns on *NaN or numerically zero*, so infinity is the other side of
   that same rule and it was simply absent. Both infinities are KEYWORD
   sentinels, not CL numbers, so they had been reaching the
   silently-true default and getting the right answer for the wrong
   reason. Four corpus cases and three strictness laws went red.
2. **Every node cell arrived WRAPPED.** All of them came through a path
   expression, so all of them were one-element lists, and rule 2 got
   implemented for "a node at the head of a list" rather than "a node".
   An XSLT `test=` on a piece tree hands EBV the node itself. gap57
   went red on a `PIECE-NODE`.

Both are the same failure of the cell set, not of the rule: *an axis
you did not name is an axis you assumed*, and here the unnamed axes
were "how many kinds of numeric sentinel are there" and "in how many
shapes does a node arrive".

## Falsification

Seven parts, seven fresh-copy variants, 743 files recompiled in each.
All seven live. **P5 (the sequence-view hook) was INERT at first**, and
the reason belongs in this target because it will recur: removing the
hook does not make a range ACCEPTED, it makes it unrecognisable, and an
unrecognised value is refused anyway. Refusal-vs-refusal is invisible
to a cell that only asks whether an error was raised. The separating
cells are a range of ZERO or ONE item reaching `and`/`or`/`if`, where
the hook is the difference between `true` and FORG0006.

Three cells are inert and reported as such: `P5-range-one`,
`P5-range-empty` (both go through `fn:boolean`, which materialises its
argument, so they never take the carrier path) and `P5-sep-empty-or`.

## Result

- Gate **GREEN: pass 233983, fail 0, skip 2981** against a baseline of
  233862 / 1 / 3013 on `d04613a`. The whole +121 is attributed.
- **All 32 ledger entries retired** (the 31 plus `FORG0006_01`), and
  `qt3-implemented` moved +32 pass / −32 skip exactly — every retired
  entry became a PASS, none became a fail.
- 450/450 census cells agree with the spec (190 before).
- Saxon HE 12.9 arbitrates 446 of them and agrees on all 446.
