# Census target: does an integral xs:decimal satisfy an xs:integer parameter?

Consumed by `.claude/skills/judgment-census`. Scoped 2026-10-04 on
`8c356ed1`, routed here from the engine-gaps gap-closure arcs
(narrative `engine-gaps-2026-10`, arc B residue): QT3 Lookup-019/119 and
UnaryLookup-019 (`?(1.0)` on an array) answer a member where XPTY0004 is
due, and the lookup door now delegates to the array call, so the defect
is not the lookup's — it is COERCE-INTEGER-ARG's, and every `:integer`
parameter shares it. Not covered by `function-conversion-rules.md`
(measured: that target never mentions decimal, integer coercion or the
boxed arm).

## Judgment

When a function parameter is declared `xs:integer` (or `xs:integer*`),
does an xs:decimal argument whose value happens to be integral (`1.0`,
`xs:decimal(2)`, `1.5 + 0.5`) satisfy it?

## Spec quotes (verbatim, with section numbers)

From `xpath-31` through `tools/spec-queries.lisp` (`:section-text`), the
tracked REC's markup, not memory:

- §3.1.5.2 Function Conversion Rules (`id-function-conversion-rules`):
  "For each numeric item in the atomic sequence that can be promoted to
  the expected atomic type using numeric promotion as described in B.1
  Type Promotion, the promotion is done." … "If, after the above
  conversions, the resulting value does not match the expected type
  according to the rules for SequenceType Matching, a type error is
  raised [err:XPTY0004]. Note that the rules for SequenceType Matching
  permit a value of a derived type to be substituted for a value of its
  base type."
- B.1 Type Promotion (`promotion`): "A value of type xs:decimal (or any
  type derived by restriction from xs:decimal) can be promoted to either
  of the types xs:float or xs:double."

So: xs:decimal promotes to float/double ONLY; substitution runs derived →
base (xs:integer → xs:decimal), never base → derived. An xs:decimal is
not an xs:integer whatever its VALUE: the judgment is on the TYPE.
Expected: XPTY0004.

## Domain + closure argument

The judgment's input is one atomized item's TYPE against `xs:integer`.
The engine's representations of an atomic value reaching an `:integer`
door, enumerated from COERCE-INTEGER-ARG's own arms (every arm is a
representation it distinguishes) plus the XDM types they carry:

| class | representation | XDM type | REC says |
|---|---|---|---|
| I | CL integer | xs:integer | accept |
| S | typed-value, integer value, integer-derived type (xs:byte …) | subtype | accept (substitution) |
| D | xpath-decimal, integral value | xs:decimal | **XPTY0004** |
| Df | xpath-decimal, fractional | xs:decimal | XPTY0004 |
| T | typed-value, integer value, NON-integer type (a decimal-typed node's typed value?) | xs:decimal … | **XPTY0004, IF REACHED** |
| F | double/float | xs:double/xs:float | XPTY0004 |
| U | untypedAtomic, integer lexical | xs:untypedAtomic | cast → accept |
| Uf | untypedAtomic, non-integer lexical | xs:untypedAtomic | cast fails → FORG0001 |
| N | untyped node | → U/Uf | as U/Uf |
| X | string, boolean, other atomic | — | XPTY0004 |

Closed because the arms of COERCE-INTEGER-ARG partition its input and
each row is one arm × one type; the T row is a question about whether
the representation exists (Phase 0 probe), not an open set.

## Edges

From the convention tables (`*fn-arg-conventions*`,
`*array-arg-conventions*`, DATA, so an empty `cg:callers` would mislead)
and the direct callers, at 8c356ed1:

| edge | surface | regime | observes |
|---|---|---|---|
| fn:insert-before $position | static call | :integer | value |
| fn:remove $position | static call | :integer | value |
| fn:function-lookup $arity | static call | :integer | value |
| fn:format-integer $value | static call | :integer | value |
| fn:round / round-half-to-even $precision | static call | :integer | value |
| fn:codepoints-to-string | static call | :integer-list (twin: COERCE-INTEGER-LIST-ARG) | value |
| fn:items-at / replicate / slice (4.0) | static call | :integer / :integer-list | value |
| array:get / insert-before / put / slice / subarray | static call | :integer | value |
| array:remove | static call | :integer-list | value |
| array as function `$a(k)` | dynamic call (APPLY-DYNAMIC-TARGET) | COERCE-INTEGER-ARG | value |
| lookup `?(k)` on an array | the dynamic call, since 8c356ed1's lookup door | same | value (kill floor) |
| XSLT `as="xs:integer"` (COERCE-ITEM-BY-PLAN) | conversion | TO CLASSIFY in Phase 0 | value |

## Cell sources (mined, not invented)

The QT3 corpus's own cases for these doors (Lookup-019/119,
UnaryLookup-019 named; mine the fn/array sets for decimal-literal
arguments at run time, floor > 0, and NAME Lookup-019 as a cell that
must be in the mined set). Author additions on top: each class above ×
each edge, plus the producers (below).

## Oracles, per edge, with warrant

Saxon-HE 13.0 for every cell (two independent readings of §3.1.5.2);
the corpus where gated. Unavailable → UNARBITRATED, counted.

## Kill floor

Lookup-019 (`?(1.0)` on an array → XPTY0004) on 8c356ed1, declared in
`*qt3-known-expected-error-skips*`. The instrument must find it; the
shipped (post-fix) declaration must come back clean.

## Ledgers to check first

`*qt3-known-expected-error-skips*` (Lookup-019/119, UnaryLookup-019 —
declared 2026-10-04 with their sets' promotion), the code-mismatch
ledger, the function-conversion census's divergence list.

## Expected friction

THE "ARRIVED BOXED" RATIONALE is the load-bearing question. The arm's
docstring says "an exact whole number that arrived boxed is still an
xs:integer". If any engine PRODUCER represents a genuine xs:integer as
an xpath-decimal, removing the arm breaks real code; if none does, the
arm only ever admits genuine decimals and is plainly the defect. Probe
the producers (count, position, last, string-length, integer + - *,
idiv, sum of integers, abs/floor/ceiling/round of integers, xs:integer
casts, map/array sizes) for `instance of xs:integer` × representation
BEFORE touching the arm. Note also floor/ceiling/round of a DECIMAL are
decimals by F&O, so `remove($s, floor(2.5))` is XPTY0004 by the REC — a
realistic idiom that will start refusing.

## What the census got wrong (measured 2026-10-04, cold on the Apple M4 Max machine at 8c356ed1; Saxon-HE 13.0)

**1. "Every :integer parameter shares it" — WRONG.** The baseline
(12 doors × 10 classes) shows every STATIC door already refuses D and Dx
(`2.0`, `xs:decimal(2)`) with XPTY0004: static calls are checked against
F&O's declared signatures (CHECK-FN-ARG-SIGNATURE, the function-conversion
census's pipeline) BEFORE the convention runs, so COERCE-INTEGER-ARG's
decimal arm is never the deciding arm there. It decides only where no
signature check precedes it: the DYNAMIC array call (APPLY-DYNAMIC-TARGET)
and — since 8c356ed1 — the lookup operator that delegates to it. Two
doors, not sixteen. The kill floor (Lookup-019) is one of them.

**2. The "arrived boxed" rationale is INVERTED.** No producer boxes a
genuine xs:integer as an xpath-decimal (28 producers probed: count,
position, string-length, + - * idiv on integers, sum, abs, floor/ceiling/
round of integers, sizes, index-of, codepoints, component extractors —
all CL integers). The opposite happens: integral DECIMAL results are
UNBOXED to integers — `1.5 + 0.5`, `floor(2.5)`, `round(2.5)`,
`sum((1.0, 1.0))` all answer `instance of xs:integer` TRUE where Saxon
answers false (F&O: decimal op decimal → xs:decimal; floor/round of a
decimal → xs:decimal). Consequence at this judgment's doors:
`remove((7,8,9), 1.5 + 0.5)` SUCCEEDS where Saxon raises XPTY0004 —
through the static door, with no arm involved, because the value already
lies about its type. That is a DIFFERENT judgment (numeric result types,
F&O §4.2 op:numeric-* and §4.4 rounding) with a much wider reach —
routed to its own census target, not repaired here.

**3. CORRECTED 2026-10-04 by the untyped-cast census: this finding was
mostly a PROBE ARTIFACT.** The cells wrapped the argument in arithmetic
(`~a - 1`, `64 + ~a`), which converts an untypedAtomic to xs:double before
the door — the double was rightly refused. Probed at their own doors,
function-lookup and codepoints-to-string cast untypedAtomic correctly; only
the :integer-list doors' untyped NODE case is real
(`untyped-atomic-cast.md`). The original text, kept as written:
**Two neighbouring defects the cells found, outside the target's
question:** fn:function-lookup and fn:codepoints-to-string refuse an
xs:untypedAtomic `2`/`65` and an untyped node with XPTY0004 where
§3.1.5.2 casts them (Saxon: `true`, `A`); array:remove (the integer-list
twin) refuses an untyped node (Saxon: 2) while accepting the atomic.
Same pipeline, a different arm (the untypedAtomic cast) — recorded here,
repaired with this census only if the fix is at the same meet.

**4. Class T** (a typed-value carrying an integer under a non-integer
type) — unprobed so far: `xs:decimal(2)` is an xpath-decimal, not a
typed-value, so T exists only if a schema-typed node yields one. IF
REACHED.
