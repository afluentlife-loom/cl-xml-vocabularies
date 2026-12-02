# Census target: a path step returned nodes and non-nodes (err:XPTY0018)

Consumed by `.claude/skills/judgment-census`. Written 2026-08-31 after
Phase 0/1 were executed — the declarations below are measured.

## Judgment

**One decision: did the right-hand side of `/` produce a mixture of
nodes and non-nodes?**

## Spec quote (verbatim, `specs/xpath-rec31.xml`)

**XPath 3.1 §3.3.1.1 Path operator (/) — the ONLY section that raises
this code** (XQuery 3.1 §3.3.1.1 is the same section):

> Each operation E1/E2 is evaluated as follows: Expression E1 is
> evaluated, and if the result is not a (possibly empty) sequence S of
> nodes, a type error is raised [err:XPTY0019]. Each node in S then
> serves in turn to provide an inner focus … for an evaluation of E2 …
> The sequences resulting from all the evaluations of E2 are combined
> as follows:

> **If the multiple evaluations of E2 return at least one node and at
> least one non-node, a type error is raised [err:XPTY0018].**

Note the quantifier: the judgment is over the **combined** results of
*all* evaluations of E2, not over any single one.

## Domain + closure argument

The domain is the two-element partition {node, non-node} over the
combined result of one `E1/E2`. Closed by construction — every XDM
item is one or the other.

The DOORS are the arrows `eval-path` folds a step through, and there
are exactly two (the function's own docstring enumerates them, from
the 2026-07 cleanroom audit):

| arrow | used for | can it mix? |
|---|---|---|
| `apply-step` (node-set monad) | axis steps | **no** — yields nodes by construction |
| `eval-expression-step` (sequence monad) | non-axis steps (`(1, <e/>)`, `$v`, filters) | **yes** — this is the door |

`eval-simple-map` is a THIRD arrow and is deliberately outside the
domain: `!` exists precisely to compose without this constraint
(§3.16). That is why the check can sit in `eval-expression-step`
unguarded, and why `r ! (1, a)` is the control that matters.

## The finding

**The check had simply never been written.** `eval-expression-step`
concatenates every evaluation of E2 and returns; nothing looked at the
combined set. Measured on `7f21aaa`, `<e/>/(1, <e/>)` answered the
two-item mixed sequence, and so did all ten corpus cases — which are
that same shape wrapped in a function body, a variable declaration, a
`let`, a `for`, and up to four levels of nesting. The corpus is
checking that the refusal survives each wrapper.

Repair: one predicate at the combine point, before the `nreverse`.

## A MEASUREMENT ERROR WORTH RECORDING

The first baseline read **0/11 after the repair was already in place**,
and the repair looked inert. It was not: I had measured in an image
loading only `cl-xml-vocabularies/impl`, and
**`cl-xml-vocabularies/dom-stp` is an OPTIONAL navigator backend** —
the engine core depends on no host-tree library, by design
(`+optional-navigator-backends+` in `src/dom/navigator.lisp`). Without
it, `nav:node-p` answers NIL for the `CXML-STP:ELEMENT` that XQuery's
direct element constructor produces, so nothing looked like a node and
nothing could mix.

`cl-xml-vocabularies/test` declares `dom-stp`, so the gate has it and
the corpus cases exercise the real configuration. **Measure in the
configuration the gate uses**; an optional backend is part of the
configuration, and its absence presents as a clean, plausible zero.

Diagnostic value of the wrong run: it is also why
`<e><a/></e>/a` reported `XPTY0020 context item for axis step is not a
node` in that image — same cause, one symptom apart.

## A separate, pre-existing defect found in passing (NOT fixed here)

`<e><a/><b/></e>` builds an element whose only child is a **text node
containing the literal string `"<a/><b/>"`** — XQuery's direct element
constructor does not parse nested constructors. Unrelated to
XPTY0018, and none of the ten corpus cells depend on it (they all use
empty `<e/>` constructors with parenthesised right-hand sides).
Recorded rather than fixed.

## Cell sources (mined)

The 10 rows of `*qt3-known-expected-error-skips*`:
`K2-NodeTest-{31,33,34,35,36,37,38,39,40}` and
`K2-following-siblingAxis-6`. Author additions: `<e/>/(1, <e/>)` and
`<e/>/(<e/>, 2)` (the bare shape the ten wrap), plus the parsed-document
pair `./(1, .)` and `r/(1, a)` — which matter because they exercise the
judgment through the engine's OWN node type (`slice-node`) rather than
through the constructor's `stp:element`.

**`K2-NodeTest-32` is deliberately NOT in the bucket** and is the
corpus's own near-miss: `…/(if(position() = 10) then (<e/>, .) else 4)`
never takes the node branch, so its combined result is all-atomic and
it must NOT raise. This engine rejects it at parse time (XPST0003) for
an unrelated reason, so it is inert as a control here — stated rather
than counted.

## Oracle

The corpus for the 10. §3.3.1.1's sentence is unambiguous and the
judgment is structural, so no Saxon arbitration was needed; the
controls below carry the risk instead.

## Positive controls (the polarity check)

All 10 mined cells expect a refusal, so refusing every path step
scores 10/10. Measured on a PARSED document, byte-identical before and
after the repair:

| control | must answer |
|---|---|
| `r/(a, b)` | both nodes |
| `./(1, 2)` | `(1 2)` — all atomics |
| `r/a` | the node |
| **`r ! (1, a)`** | **`(1 <node>)` — the simple map is exempt** |
| `r/(a)[1]` | the node |
| `count(r/a)` | `1` |
| `r/string(a)` | `("")` — an atomic-only expression step |
| `//a` | the node |
| `r/()` | `()` |

The `!` row is the one that carries the risk: a repair placed one
level up — in `eval-path`'s fold rather than in the sequence arrow —
would take the simple map with it, and no refusal cell could see that.

## Kill floor (on `7f21aaa`, with `dom-stp` loaded)

`<e/>/(1, <e/>)` → `(1 <element e>)` · `<e/>/(<e/>, 2)` →
`(<element e> 2)` · `./(1, .)` → `(1 <slice-node>)` · `r/(1, a)` →
`(1 <slice-node a>)`. All four answer a mixed sequence; none refuses.
