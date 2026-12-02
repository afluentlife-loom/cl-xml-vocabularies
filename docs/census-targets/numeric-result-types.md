# Census target: the result type of a numeric operation on decimals

Consumed by `.claude/skills/judgment-census`. Scoped 2026-10-04 on
`8c356ed1`, routed out of `integral-decimal-integer-parameter.md` (its
finding 2): integral DECIMAL results came back as xs:integer.

## Judgment

What is the TYPE of the result of an arithmetic operator, a rounding
function, or an aggregate, given its operands' types — in particular,
when the operands are xs:decimal and the result VALUE is whole?

## Spec quotes (verbatim, with section numbers)

From `fn-31` via `tools/spec-queries.lisp`:

- F&O 3.1 §4.2 (`op.numeric`): "In general the two-argument functions
  require that both arguments are of the same primitive type, and they
  return a value of this same type. The exceptions are
  op:numeric-divide, which returns an xs:decimal if called with two
  xs:integer operands, and op:numeric-integer-divide which always returns
  an xs:integer." Table: "op:operation(xs:decimal, xs:decimal) xs:decimal"
  … "op:operation(xs:decimal) xs:decimal".
- §4.4.1 fn:abs (and, in the same words, §4.4.2 ceiling, §4.4.3 floor,
  §4.4.4 round, §4.4.5 round-half-to-even): "For the four types
  xs:float, xs:double, xs:decimal and xs:integer, it is guaranteed that
  if the type of $arg is an instance of type T then the result will also
  be an instance of T."

The judgment is on TYPE; the VALUE being whole is irrelevant.

## Domain + closure argument

Operations: + - * div idiv mod, unary + -, abs ceiling floor round
round-half-to-even, sum avg min max — F&O §4.2's operator table and §4.4
are the complete list of numeric operations returning a computed number.
Operand types: integer, decimal, float, double (subtypes substitute).
The ENGINE'S REPRESENTATIONS, measured: xs:integer = CL integer;
xs:decimal = a bare CL RATIO when non-integral (how the parser reads
`1.5`: 3/2) OR an XPATH-DECIMAL box (integral literals `1.0`, and some
results); float/double = CL floats. Closed: every (operation × operand
type pair) is one cell.

## Edges

| edge | where | decides decimal-ness by |
|---|---|---|
| + - * | typed-math BINARY+/-/* | DECIMAL-SHAPED-P — BOXED form only |
| mod | typed-math MOD | DECIMAL-SHAPED-P plus its OWN ratio arm (fuzz fix, 2026-08-23) — a near-copy |
| div | typed-math BINARY/ | always boxes a rational quotient (correct) |
| unary - | typed-math UNARY- | boxed form keeps its box; a ratio negates to a ratio (never whole) |
| floor ceiling round round-half-to-even | src/fn/*.lisp generics | a RATIONAL method returning CL:FLOOR etc. — an integer |
| abs | fn generic / typed-math ABS | abs of a non-integral ratio is non-integral: safe |
| sum avg | fn/sequences XPATH-ADD → typed-math + | inherits + |
| min max | return an operand | inherit the operand |

## Cell sources

95 cells (operations × {I, D, Dh=1.5, F, B} pairs, rounding × {2.0, 2.5,
-2.5, 2, float}, aggregates, casts, division). The corpus does not pin
this edge: QT3 asserts `instance of xs:decimal` (true of an integer too)
and `not(1.1 instance of xs:integer)` (fractional only) — measured.

## Oracles, per edge, with warrant

Saxon-HE 13.0 for all 95 cells. 75 agree with the engine. Of the 20
disagreements:
- 15 Saxon + the REC against the engine: integral results of decimal
  + - *, floor/ceiling/round/round-half-to-even of a decimal, sums with a
  decimal operand. STRONG warrant (two readings + the table).
- 5 the engine + the REC against Saxon: `2 div 2`, `10 div 5`, `4 div 2`,
  `avg((1, 3))`, `xs:decimal('2')` — Saxon answers `instance of
  xs:integer` TRUE. Saxon is INTERNALLY INCONSISTENT here: `xs:decimal('2')
  instance of xs:integer` is true while `(1.5 + 1.5) instance of
  xs:integer` is false — a value-based answer for casts and division, a
  type-based one for addition. The REC's table is unambiguous (divide of
  integers returns xs:decimal; a cast to xs:decimal is an xs:decimal).
  DECLARED DIVERGENCE: not followed.

## Kill floor

`1.5 + 0.5` and `floor(2.5)` answer xs:integer on 8c356ed1; both must
come back xs:decimal. The converse: integer + integer, idiv, floor of an
integer stay xs:integer (controls).

## Ledgers to check first

The QT3 ledgers (no entry expected — the corpus does not pin the edge);
the cast-error census; fuzz.lisp (it found the mod near-copy).

## Expected friction

Representation: boxing an integral decimal changes the CL object a
consumer receives (an XPATH-DECIMAL rather than a fixnum). Consumers that
test `integerp` to mean "is an xs:integer" are correct after; consumers
that test it to mean "is whole" will start missing (find them — the
rounding functions' :integer methods and any position/count consumer
that accepts a decimal — that is exactly the integral-decimal census's
door, now refusing). The perf ratchet's 300,000-addition row adds
integers: DECIMAL-SHAPED-P gains one RATIONALP test per call.

## What the census got wrong (measured 2026-10-04)

**1. The suspected mechanism was right in kind, wrong in place.** The
target guessed "decimal arithmetic done in CL rationals". Measured: the
arithmetic DOES re-box (BINARY+ calls WRAP-DECIMAL-RESULT) — but only
when DECIMAL-SHAPED-P says an operand is a decimal, and it recognised
only the BOX, never the bare RATIO the parser makes of `1.5'. MOD had
already been patched for this exact leak with its own ratio arm (fuzz,
2026-08-23) — a near-copy, now converged into one predicate,
XN:DECIMAL-P, owned by the representation's package.

**2. fn:sum was a separate door, and the first repair of it was in the
wrong place.** FN:SUM promotes every item (unboxing `1.0' to 1) BEFORE
folding with XPATH-ADD, so a fix inside XPATH-ADD saw boxed decimals as
integers and repaired only the ratio sums (measured: 1 of 3 cells).
Reverted; decimal-ness is read from the atomized items in FN:SUM itself.

**3. Saxon is not an oracle on half of this edge.** It answers by VALUE
for casts and integer division (`xs:decimal('2') instance of xs:integer`
true) and by TYPE for addition (`1.5 + 1.5`: false). The REC's table
decides; 5 cells declared, not followed.

**Result:** 95 cells — before 20 differ from Saxon, after 5 (all
declared); exactly the 15 defective cells changed. Partition: P1
XN:DECIMAL-P (10 cells), P2 floor/ceiling ratio methods (4), P4
%DECIMAL-SUM (3); `sum((1.5, 0.5))` needs P1 AND P4 (P4 asks P1's
predicate) — multi-part. `1.5 mod 1.5` was right before and after: a
regression guard for the convergence, not evidence.

**Instrument gap logged:** the structure editors could not address
`fn:|sum|' by form-name, nor by pointer with the resolver loaded — the
fn:sum edit fell back to an exact-once scripted edit.
