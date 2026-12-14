# Fuzzer scope — generated input the gate never thought of

<!-- audience: contributor -->

Scoped 2026-08-23; **Stage 0 BUILT the same day** (`tools/fuzz.lisp`,
gate GREEN 224,211/0/2,759). Narrative, including the six findings and
the four harness bugs that had to be cleared first:
`memory/narrative/fuzzer-2026-08.md`. Stages 1–3 remain scope only.

**Three predictions in this document were wrong, and the corrections
are the useful part:**

1. *"Saxon COMPILES a stylesheet per call. If it is ~10 ms, 10k
   expressions is minutes."* Measured: **0.19 ms**, full classify
   0.28 ms, 10k seeds ~3 s. Batching is unnecessary; the gate-posture
   argument now rests on determinism alone, not cost.
2. *"Known noise: double formatting, implementation-defined limits,
   collation ordering."* The allowlist is still **empty**. The actual
   `:DISAGREE` cases were type errors (`idiv`/`mod` returning the
   wrong type) and a lost sign of zero — real defects, not noise. The
   one genuine candidate is decimal-division precision.
3. *"Risk: noise swamps signal — if one-sided refusals exceed 50% the
   generator is too untyped."* Measured over 1000 seeds: 74% agree,
   6% saxon-only, 0.6% ours-only. Typed generation held.

A fourth prediction was right and load-bearing: *"an unparser that
fixes up the IR is a second parser with its own opinions."* It came
true from the other side — the GENERATOR left the parser's image
(negative literals, one-item sequences) and 21 of the first 40 seeds
reported `:ROUNDTRIP`. The fix went in the generator; the unparser was
correct both times.

## Why this, why now

pgrust (malisper/pgrust, 2026-06) passed all 46,066 PostgreSQL
regression queries, Kani-verified 1,000 functions, ran differential
fuzzing against Postgres and an Antithesis engagement — and SQLsmith
segfaulted it on `SELECT numrange_subdiff(1,1);` within days of
release, then found MERGE internal errors, planner invariant
violations and missing `bytea` validation. A verification stack
stronger than ours in three dimensions was defeated in days by one
grammar-driven generator nobody on the project ran.

Every instrument in our gate runs CURATED input — the W3C corpus,
the hand corpus, the real-workload volumes — or a differential over
curated input. Nothing generates an expression nobody thought of.
That is the one failure class with no instrument, and it is the
class with the highest demonstrated yield per unit cost.

The output of a fuzzer is not a pass count. It is REPRODUCIBLE
FAILURES, each a rule the corpus does not encode (vonng: "the
successor to the pull request may be the failing test"). The ledger
is the deliverable; the generator is how it gets filled.

## Inventory — what already exists (read, not assumed)

| Need | Have | Where |
|---|---|---|
| Grammar as data | cl-yacc, 70 nonterminals / 230 alternatives, readable as a source form. The parser OBJECT keeps only states/goto/action, so the generator reads the `define-parser` FORM, not the parser. Keyword spellings live in the lexer. | `src/parser/grammar.lisp`, `lexer.lisp` |
| Function signatures (SQLsmith introspects `pg_catalog` for these) | `fn::*fn-signatures*`: 93 entries of `(name arity arg-types return-type)`, e.g. `("node-name" 1 ("node()?") "xs:QName?")`; +1 variadic | `src/fn/` |
| Argument coercion rules | `eval::*fn-arg-conventions*`: 109 entries | `src/eval/` |
| Cast legality | `eval::+cast-matrix+`: 17 source families → permitted targets; `+cast-target-families+`, `+cast-whitespace-facets+` | `src/eval/` |
| Reference implementation | SaxonC-HE via `saxon-xslt:transform-string` — the ONLY entry point; no XPath API in the shim. Errors carry a code (`saxon-error-code`). | `~/quicklisp/local-projects/saxon-xslt` |
| Differential harness | `ours` / `theirs` / `canonical` + the four-way tally (agree / disagree / both refused / one-sided) | `tools/saxon-differential.lisp` |
| Our error identity | `eval:xpath-evaluation-error` has a `code` slot; `parser:xpath-parse-error` carries XPST0003 | `src/eval`, `src/parser` |
| Failure taxonomy | `:no-error-raised / :uncoded / :same-family / :cross-family` | `tools/error-triage.lisp` |
| Second examiner | The Swift evaluator consumes IR JSON `{"h": head, "a": args}`; the CL parser is its front end | `tools/emit-qt3-cases.lisp`, `swift-xml-vocabularies/Tests/XPathTests/QT3ConformanceTests.swift` |
| Reproducible random generation precedent | `mutation-differential:random-script` — `sb-ext:seed-random-state` from an integer seed; the seed IS the case | `tools/mutation-differential.lisp` |
| Context documents | The hand corpus has THREE distinct sources, all tiny | `tools/emit-xslt-cases.lisp` |
| IR → text unparser | **Does not exist.** | — |

## Decision of 2026-11-06 — generate IR, not text

SQLsmith generates an AST, not a string, and that is the right
choice here too, for four reasons that each stand alone:

1. **Typed generation needs the signatures.** A grammar walker
   produces `substring(true(), "a")`; a typed walker consults
   `*fn-signatures*` and `+cast-matrix+` and produces expressions
   that are mostly WELL-TYPED, so the oracle compares answers, not
   error codes. Both regimes are wanted (see mode B), but the
   interesting one needs types, and types live on the IR.
2. **Minimisation is subtree replacement on the IR.** Delta-debugging
   a string re-parses every candidate; shrinking a tree does not.
3. **The Swift examiner takes IR.** `emit-qt3-cases` already bridges
   it; a generated case reaches the third vote for free.
4. **`parse(unparse(ir)) ≡ ir` is a parser differential we do not
   have.** The unparser is the cost of this decision, and it pays
   for itself the first time a precedence or keyword-as-name case
   fails to round-trip.

The cost is the unparser: one function per IR head, with
precedence-driven parenthesisation. The IR head vocabulary is
declared data (the Swift side's `IRCoverage` is checked against it),
so the unparser's completeness is checkable the same way.

**Mode B — grammar-level text generation — is kept, as the cheap
second instrument.** A walker over the read `define-parser` form with
the lexer's spellings is ~60 lines, and it targets a different
question: does the PARSER agree with Saxon on what is syntactically
XPath (XPST0003 on both sides, or on neither)? It also reaches the
lexer's fixup rules (operator-as-name, `*` ambiguity), which IR
generation never does.

## Decision of 2026-11-06 — the oracle is a wrapper stylesheet

Saxon has no XPath entry point here, so every generated expression
is embedded:

```xml
<xsl:template match="/"><r><xsl:copy-of select="EXPR"/></r></xsl:template>
```

Nodes are copied; atomics serialise as text. Both sides go through
`saxon-differential`'s `ours`/`theirs`/`canonical` unchanged. For
atomic-only expressions (Stage 0) a SECOND leg evaluates
`eval:evaluate-xpath` directly and compares to our own stylesheet
path — an internal-consistency oracle that costs nothing.

**Outcome classes**, in severity order:

| Class | Meaning |
|---|---|
| `:internal` | OUR side raised a condition that is not an XPath/XSLT error (type-error, SB-KERNEL, stack/heap exhaustion). **The segfault analogue. Always a finding.** |
| `:disagree` | Both produced output; canonical forms differ. |
| `:code-mismatch` | Both refused; error codes differ (compared by code, not phase — Saxon reports XPST at compile, we may at parse). `error-triage`'s piles apply. |
| `:ours-only`, `:saxon-only` | One-sided refusal. TALLIED, not failed — the hand corpus taught that a gate that reddens on a feature gap stops being read. Drift in the ratio is the signal. |
| `:agree` | Both produced output, canonical forms equal. |

**Known noise, handled by an allowlist that ratchets** (the I2
idiom from the gate's rung 4): double/float formatting at the
serialisation boundary; implementation-defined limits (precision,
depth); collation-dependent ordering. Each allowlist entry names its
reason; an entry with no reason is a finding in disguise.

## Decision of 2026-11-18 — Saxon cost shapes the batch

`transform-string` COMPILES a stylesheet per call. Per-expression
compile cost is unmeasured; if it is ~10 ms, 10k expressions is
minutes, which is fine on demand and wrong in the gate. The
measurement comes first in the build. If batching is needed: one
stylesheet carrying N expressions in `<r n="k">` wrappers, one
compile per batch, bisect a batch that refuses.

## Stages

**Stage 0 — atomics, no context.** Literals, arithmetic, casts,
comparisons, `if`/`for`/`let`, and the 93 signed functions over
generated atomic arguments. The space is `+cast-matrix+` ×
`*fn-signatures*` and the generator is driven by both. No document
needed. One session, including the unparser for the heads this
stage uses, and the FIRST findings — atomics are where
`numrange_subdiff(1,1)` lives.

**Stage 1 — paths over a generated document.** A small random tree
generator (elements, attributes, text, a namespace or two, ids),
the context node chosen from it, axes/node-tests/predicates
generated against it. The 3 hand-corpus sources are too few to be
the context corpus.

**Stage 2 — XSLT-level.** SQLsmith's level: templates, modes,
variables, `apply-templates`/`call-template`, keys. The xsl:
vocabulary just became declared data (`src/xslt/vocabulary.lisp`,
2026-08-23) and `attribute-models.lisp` declares which attributes
each element takes — the XSLT generator reads those the way Stage 0
reads the signatures. Scoped later; stated now so the vocabulary
work is seen as the hook it is.

**Stage 3 — the third vote.** Emit generated IR to the Swift
evaluator through the existing bridge. A 2-of-3 majority distinguishes
"we are wrong" from "Saxon and the spec disagree" without a human
reading the spec every time. Evaluator-only — the parser is shared.

## The ledger — the actual deliverable

Every `:internal`, `:disagree` and `:code-mismatch` case is
MINIMISED (subtree shrinking on the IR while the class holds) and
recorded in `data/fuzz-findings/` as: seed, generator version, SBCL
version, IR, unparsed text, both outputs or both codes, class. A
guard REPLAYS the ledger — a finding that is fixed becomes a
regression test, unattended; a finding that is triaged as
"Saxon is wrong" or "implementation-defined" stays in the ledger
with its reason and the allowlist grows by one named line.

The seed is the case. `random-script` set the precedent; this
follows it. Findings must say which SBCL produced them, since
`seed-random-state` is stable within a version, not across.

## Run posture

On demand, like `saxon-real-workload`: `(fuzz:run :seeds 10000)`.
A SMOKE of pinned seeds belongs in the gate only if Stage 0
measures at seconds — to be decided by the measurement, not
assumed. The ledger replay guard is in the gate from the first
finding.

## What SQLsmith does that maps, and what does not

| SQLsmith | Here |
|---|---|
| introspects catalog for functions/types | `*fn-signatures*`, `+cast-matrix+` |
| schema-aware column references | Stage 1's generated document |
| depth budget against runaway recursion | same; a depth parameter, and the IR's own nesting limit |
| crash = signal 11 | `:internal` — any non-spec condition |
| "planner invariant violation" | our static phase's own invariants: streamability analysis, the naming truth table's static checks — a generated stylesheet that makes the analyser disagree with itself |
| differential vs Postgres | differential vs Saxon, majority with Swift |

Not in scope: mutation fuzzing of XML INPUT (agarri's 2013 work on
XSLT engines). The scaffold differential already covers 2,446 W3C
documents and the reader has its own conformance; a separate
instrument if wanted.

## Estimate

Stage 0 with unparser, harness, classes and ledger: one build
session + one review. Stage 1: one session. Stage 2: scoped
separately after Stage 0's findings say whether the XPath layer is
already productive enough. Build with Opus, review with Fable — the
arc pattern every rung of symbol-conversion used.

## Risks named

- **Noise swamps signal.** The one-sided refusal ratio from the hand
  corpus is the prior; if generated expressions refuse one-sided at
  >50% the generator is too untyped and Stage 0 tightens before
  scaling seeds.
- **The unparser hides bugs.** An unparser that "fixes up" the IR to
  make it print is a second parser with its own opinions. It must
  print what it is given and let the round-trip differential judge.
- **Saxon is one examiner.** A disagreement is a QUESTION until
  arbitrated; Stage 3 is the cheapest arbitration we have, and the
  QT3 expectation files are the second (a generated expression that
  matches a QT3 case form can borrow its assertion).
- **Generator bias.** A generator that never emits `()` or NaN or
  the empty string never finds the bugs there. The generator's
  atomic pool is declared data too, and reviewed as such.
