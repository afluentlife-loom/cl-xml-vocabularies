# Census target: which error code a failing cast owes

Scoped 2026-08-28 on `feeeffb` from a full QT3 frontier survey
(1,581 failures, 172 mechanisms) plus a 996-cell grid probe and an
84-cell designed sweep.

## THE "FORG0001 PAIR" IS NO LONGER A PAIR — read this before planning

`docs/history/tractability-datasheet.md` records two mirrored mechanisms,
"missing refusal -> expected FORG0001" (109) and "code-mismatch ->
raised FORG0001" (93), and calls them the same grid read from two
sides. **That was true when measured; it is not true now.** Re-measured
on `feeeffb`:

| mechanism | datasheet | **measured `feeeffb`** |
|---|---:|---:|
| missing refusal -> expected FORG0001 | 109 | **11** |
| code-mismatch -> raised FORG0001 | 93 | **93** |

The temporal and numeric/binary lexical censuses closed the first half
and did not touch the second, which is exactly what they should have
done: they decided **when** a cast refuses (lexical-space membership)
and never **which code** it raises. Those are two judgments, and only
the second is left.

**The 11 survivors are not cast-door failures and are OUT OF SCOPE
here.** Ten are general-comparison coercion (`K-GenCompEq-51/54/56/57`,
`GenCompEq-4/6`, `K-GenCompNE-31/32/35/39` — an untypedAtomic operand
whose cast should fail, answering `:FALSE`/`:TRUE` instead) and one is
`xs-dateTimeStamp-3` (answering `:NAN`). A target that swept them in
would be scoping by error code again — the mistake this file exists to
avoid.

## Judgment

When a cast expression or constructor function FAILS, which of the
declared error codes does it owe? F&O 3.0 §18 assigns them by the KIND
of failure, not by the site:

- the (ST, TT) pair is not supported at all → **XPTY0004**
- the target is NOTATION / anySimpleType / anyAtomicType → **XPST0080**
- the value is not in the target's **lexical space** → **FORG0001**
- the value is well-formed but has no image in the target's **value
  space** → **FOCA0002**
- the result exceeds the implementation's declared magnitude limits →
  **FODT0001** / **FOAR0002**

The engine collapses the middle two. That collapse is the target.

## Spec quotes (verbatim, `tools/spec-prose.lisp`, `:fo30`)

> If casting is attempted from an ST to a TT for which casting is not
> supported, as defined in the table below, a type error is raised
> [ err:XPTY0004 ]

> Casting to xs:NOTATION from any other type including xs:NOTATION is
> not permitted and raises a static error [ err:XPST0080 ] … Casting is
> not supported to or from xs:anySimpleType … Similarly, casting is not
> supported to or from xs:anyAtomicType and will raise a static error :
> [ err:XPST0080 ]

> If the value passed to a constructor is not in the lexical space of
> the datatype to be constructed, **and cannot be converted to a value
> in the value space of the datatype** under the rules in this
> specification, then an dynamic error is raised [ err:FORG0001 ].

That last sentence is the one the code's shape depends on, and the
emphasised clause is the distinction the engine drops. `xs:double("NaN")`
IS in xs:double's lexical space; the failure casting it to xs:integer is
that NaN has no image in the integer VALUE space. Blaming the lexical
form is the wrong category, and F&O §18.1.2 assigns that case FOCA0002.

**XSD Part 2 is not in this tree** (only the two XSLT and two F&O
documents are) — the same hole both previous targets hit. Everything
above is F&O and IS local; anything requiring XSD's value-space prose
is a single voter, so Saxon arbitrates.

## Domain + closure

**Closed, small, and completely enumerable — the strongest closure of
the three targets so far.** The 93 are ONE rule:

    {NaN, INF, -INF} x {float, double} x {decimal + the 13-member
                                          integer family}
    = 3 x 2 x 14 = 84 cells

Measured, not assumed: every one of the 93 expects **FOCA0002** — 92
expect exactly `("FOCA0002")` and one (`K2-SeqExprCast-299`) expects
`("XPST0005" "FOCA0002")`. They are the contiguous block
`K2-SeqExprCast-242`…`-331` (90 cases, shape `xs:T(xs:S("v"))`) plus
`CastAs180`, `CastAs217`, `CastAs218` (shape `xs:S("v") cast as xs:T`).

**The corpus covers 78 of the 84 and the 6 it misses are nameable in
advance.** Mining the corpus yields exactly 78 distinct triples over 94
cases (16 duplicates across the two shapes), and the missing target is
`positiveInteger` — absent from the corpus entirely, present in the
spec's domain. Probed directly: `xs:positiveInteger(xs:double('NaN'))`
raises FORG0001 like every other cell, so it is a corpus gap and not an
engine difference. Those 6 are the authored cells this target REQUIRES
on top of the mined ones.

The other three arms are much smaller and are scoped in deliberately
because they are the same judgment:

- **XPTY0004 arm — 1 corpus case, and worse than it looks.**
  `K-SeqExprCast-422` expects XPTY0004 for
  `xs:untypedAtomic("…") cast as xs:QName` and gets FORG0001. But the
  code mismatch is the mild symptom: with a lexically VALID NCName,
  `xs:untypedAtomic('foo') cast as xs:QName` **silently returns a
  QName**. A missing refusal that yields a plausible value.
- **FODT0001 arm — 7 cells**, e.g. `CastAs423/426/429`
  (`xs:date("-0012-12-03-05:00")` cast to `gYear`/`gMonthDay`/`gMonth`)
  and `CastAs676`; expected FODT0001, got a VALUE.
- **FOAR0002 arm — 2 cells**, `CastAs169`/`CastAs204` (float underflow);
  expected FOAR0002, got a VALUE.

## Edges

**MEASURED OUTCOMES, labelled as such.** The previous target claimed a
"repair precedent" from an outcome (a door refused) and the run refuted
it — the door delegated straight to the leaking core and refused for an
unrelated reason. So: the rows below record what each door ANSWERED. Do
not promote any of them to a mechanism without reading the code.

| edge | surface | answer on `xs:integer(xs:double('NaN'))` |
|---|---|---|
| xpath-constructor | `xs:integer(xs:double('NaN'))` | `[FORG0001] cast as integer: invalid value :NAN` |
| xpath-cast | `… cast as xs:integer` | FORG0001 |
| xpath-castable | `… castable as xs:integer` | false (correct — castable never raises) |
| sparql-cast | `xsd:integer(...)` in FILTER | delegates to `eval:cast-value` since `feeeffb` |

All **84** designed cells answer FORG0001 — uniform. Uniformity is
normally the harness tell, so the probe was controlled: the same probe
function returns `:VALUE` for `xs:float(xs:double('5.4321E-1001'))` and
`err:XPST0080` for `'foo' cast as xs:anyAtomicType`, so it is live and
the uniformity is the engine's.

**The raise site is one line.** `src/eval/eval.lisp:3157-3160` —
`cast-result-valid-p` fails and the site raises `:FORG0001`
unconditionally ("cast as ~A: invalid value ~S", which is the message
the probe above returned). Note the SIBLING raise four lines earlier at
`eval.lisp:3153` is the genuinely lexical one ("invalid lexical form"),
and it is correct: keeping the two apart is what the repair is FOR.
Sitting immediately below, called at `eval.lisp:3161-3166` and defined
at `eval.lisp:3180`, is `cast-implementation-limit`: *"NIL if RESULT is within the engine's
declared magnitude limits, else the spec error code for exceeding
them."* That is a function whose whole job is to SELECT a code, already
wired into this exact path, already returning `:FODT0001`. The repair
shape is its sibling. Its docstring even states the principle the
FOCA0002 arm needs — "a value can be lexically PERFECT and still be
unrepresentable" — which is the lexical/value-space distinction under a
different name.

## THE DECLARATION IS NARROWED TO ITS FIRST CONSUMER

This is the finding to carry forward, and it explains why nobody
noticed the cast door owed FOCA0002.

FOCA0002 IS implemented — in `fn:QName`, and nowhere else
(`src/fn/context.lisp:1097,1099`). And `+SPEC-ERROR-CODES+`
(`src/eval/spec-codes.lisp:47`) declares it as:

> `("FOCA0002" :FO "Invalid lexical value (fn:QName's second argument is
> a lexical QName; a prefix also needs a namespace URI to bind it).")`

**The table records one caller's use as the code's definition.** Every
neighbouring entry is a general statement of the code — "Division by
zero", "Numeric operation overflow or underflow", "Unsupported
collation". FOCA0002 is the outlier, and a table that says FOCA0002 is
a QName concern is a table in which the cast door's obligation is
invisible.

**`FOCA0001` and `FOCA0003` are absent from the table entirely** ("input
value too large for decimal" / "for integer") — both cast obligations.

Phase 1 must therefore audit `+SPEC-ERROR-CODES+` for OTHER
descriptions narrowed to a first consumer, because that is a mechanism
for hiding owed codes generally, not a one-off. It is a checkable claim:
compare each description against the code's F&O definition.

## Cell sources

Mine at run time from `prod/CastExpr.xml`, reusing
`test/temporal-lexical-census.lisp`'s miner **after** the two scoring
bugs recorded in `numeric-binary-lexical-spaces.md` are repaired.

**TWO SHAPES, and a name filter will lose one.** The 93 split across
`xs:T(xs:S("v"))` (90) and `xs:S("v") cast as xs:T` (3). A miner
matching only the second finds 3 of 93 and reports a plausible number —
this is precisely how the numeric/binary run's cast leg went green over
a set its payoff case was not in. Match both shapes, and use
`[A-Za-z0-9]+` for type names, never `[A-Za-z]+`.

NAMED-CELL CHECK (the rule that run paid for): assert
`K2-SeqExprCast-242`, `CastAs180` and a `positiveInteger` cell are all
in the generated set before scoring anything.

Required authored cells: the 6 `positiveInteger` cells; a `-0.0`/`0`
boundary; and MUST-ACCEPT controls, since 84 of 84 cells expect an
error and an instrument that raised FOCA0002 for everything would look
perfect. `xs:integer(xs:double('3.7'))` → 3, and
`xs:decimal(xs:double('1.5'))` → 1.5 must keep working.

## Oracles

- **Gated corpus** — 94 cases carry the expectation directly, with
  `xsd-version`/`spec` dependencies read (not doing so manufactured 4
  phantom `+INF` failures in the last target).
- **F&O §18, local and verbatim** — stronger here than in either
  lexical target, because the load-bearing sentences ARE in
  `functions-and-operators-rec30.xml`.
- **SaxonC for the 6 `positiveInteger` cells and every authored cell**,
  which are beyond the corpus by construction.

## Kill floor

Measured on `feeeffb`, cold survey + in-image probes:

| # | mechanism | fires |
|---|---|---|
| K1 | NaN/±INF from float/double cast to decimal or the integer family raises FORG0001 where F&O assigns FOCA0002 | **84** designed / **93** corpus |
| K2 | `xs:untypedAtomic(…) cast as xs:QName` is attempted at all: FORG0001 on a bad NCName, **and a silent QName on a good one** | 1 corpus + 1 designed |
| K3 | date→g\* year-magnitude overflow returns a value where FODT0001 is owed | 7 |
| K4 | float underflow returns a value where FOAR0002 is owed | 2 |

Controls that must NOT move: `'foo' cast as xs:NOTATION`,
`cast as xs:anyAtomicType`, `cast as xs:anySimpleType` all correctly
raise XPST0080 today; the 996-cell cast grid is 983 correct and only
the 13 above may change.

## Ledgers to check first

`*qt3-known-code-mismatch-skips*` is **83 entries, 4-tuples of (set,
case, expected, raised)**. Read it with the reader, not a shell filter —
scoping this target, a `paste`-based tally mis-parsed it into nonsense
before `read` gave the real shape. Of the 83, exactly **one** has
FORG0001 as the raised code, so this target's 93 are almost entirely
UNDECLARED and will surface as new ledger churn. Expect to ADD entries
before removing any.

## Expected friction

- **`cast-source-kind` cannot represent the K2 distinction.** It returns
  `:STRING` for both `xs:untypedAtomic('foo')` and `xs:string('foo')` —
  measured. So K2 is not "add a row to `+cast-matrix+`"; the value
  representation does not carry untypedAtomic's identity at this door.
  Scope K2 honestly or split it out; do not assume the matrix is the fix.
- **That function's docstring is already stale** and will mislead:
  *"Strings subsume untypedAtomic and anyURI (indistinguishable in this
  value representation …)"*. anyURI is no longer subsumed — there is an
  explicit `:any-uri` early return at `eval.lisp:2138`. The untypedAtomic
  half is still true, and is K2.
- `+cast-matrix+` is kind×family where the spec's table is type×type.
  It has been wrong twice before (both recorded in its own comments,
  both anyURI). K1 does not need it; resist widening scope into it.
- CC ratchet: `APPLY-XS-CONSTRUCTOR` and the cast path have been
  extracted twice this month and sit near their ceilings. A
  `cast-failure-code` sibling ADDS a function rather than growing one,
  which is the cheap direction — take it.
- K1 changes an error code on 84 cells. Anything gated on FORG0001 from
  a cast — XSLT `xsl:try/@catch` selectors, SPARQL FILTER error
  handling — could shift. `clgrep` for FORG0001 before landing.

---

# WHAT THE RUN MEASURED, AND WHERE THIS TARGET WAS WRONG

Added 2026-08-28 by the `judgment-census` run this file scoped, on
`2f8bf9b`. The skill's rule is that where the target and a measurement
disagree the measurement wins and the disagreement is a deliverable —
written back here rather than quietly corrected, because the next
author needs the failure mode and not just the fix.

**The good news first: K1 was exactly right, and the fix landed on it.**
84 designed cells, 84 answering FORG0001 where FOCA0002 is owed; SaxonC
answers FOCA0002 to all 84; the repair takes all 84. Everything below is
about the other three quarters of this file.

## 1. THREE OF THE FOUR KILL-FLOOR MECHANISMS ARE NOT DEFECTS

| # | this file says | measured on `feeeffb`/`2f8bf9b` |
|---|---|---|
| K1 | 84/93, FORG0001 where FOCA0002 owed | **CONFIRMED** — 84/84, Saxon agrees 84/84 |
| K2 | `untypedAtomic → QName` owes XPTY0004 | **REFUTED** — 3.0 removed that rule |
| K3 | 7 cells owe FODT0001 | **REFUTED** — all 7 PASS today |
| K4 | 2 cells owe FOAR0002 | **REFUTED** — both PASS today |

### K2 is an XPath 2.0 reading applied to a 3.0 engine

F&O 3.0 §18.2 says it in terms:

> Note: This version of the specification allows casting between
> xs:QName and xs:NOTATION in either direction; this was not permitted
> in the previous Recommendation. **This version also removes the rule
> that only a string literal (rather than a dynamic string) may be cast
> to an xs:QName**

So `xs:untypedAtomic('foo') cast as xs:QName` returning a QName is not
"a missing refusal that yields a plausible value" — it is the specified
behaviour. SaxonC returns `foo`. We return `foo`. We agree on the whole
neighbourhood: `a:b` → FONS0004 in both, the invalid NCName → FORG0001
in both, `castable` → true in both.

And the corpus said so all along, in the shape this file's own
instrument warnings should have caught. `K-SeqExprCast-422` carries
`spec="XQ10 XP20"` and expects XPTY0004; **`K-SeqExprCast-422a` carries
`spec="XQ30+ XP30+"` and expects FORG0001**, which is what we raise, and
it PASSES. The suffixed sibling is the corpus telling you which era
each expectation belongs to. This file read the 2.0 case as an
indictment of a 3.1 engine.

*The general lesson: a `spec` dependency is part of a case's
expectation exactly as an `xsd-version` dependency is.* The shared
miner already read the latter — because the numeric/binary run was
burned by it — and did not read the former. It now reads both.

### K3 and K4 are `<any-of>` cases whose value branch we take

Every one of the nine has an assert branch AND an error branch:

    CastAs169  any-of[ assert-eq: 0            | error FOAR0002 ]
    CastAs423  any-of[ assert-string-value: -0012-05:00 | error FODT0001 ]
    CastAs426  any-of[ assert-string-value: --12-03-05:00 | error FODT0001 ]
    CastAs676  any-of[ assert: starts-with(…'…59.999') | error FODT0001 ]

The corpus is saying *either answer conforms*. We return the value; the
value matches; the cases pass. Run the set: they are not among the 156
baseline failures. And SaxonC returns the identical values —
`-0012-05:00`, `--12-03-05:00`, `--12-05:00`, `0`, `0`.

The spec backs the value branch on both:

- **K4.** §4.2 makes float/double underflow an implementation CHOICE —
  "Raising a dynamic error [err:FOAR0002] via an underflow trap.
  **Returning 0.0E0 or +/- 2\*\*Emin or a denormalized value**" — and
  for the CAST path §18.1.2.1 is a MUST the other way: "if E is less
  than -149 … then TV is the xs:float value positive or negative zero".
- **K3.** §18.1.4 defines date→gMonth as
  `xs:gMonth(concat('--', SMO, STZ))`. The year is never carried into
  the result, so a year-magnitude error has nothing to overflow.

**This file's own control refutes it here.** It offers
`xs:float(xs:double('5.4321E-1001'))` returning `:VALUE` as evidence
the probe is live — and that expression IS `CastAs204`, one of the two
K4 cells. The probe was live; the cell was never a defect; the same
line was read as both at once.

*The general lesson, and it is the same one the shared miner already
carried in its own header: `<any-of>` with an assert branch is not a
cell. Both of the mechanisms this file invented came from scoring the
survey's failure classification instead of the corpus's `<result>`.*

## 2. THE DOMAIN IS 95 CASES IN TWO SETS, NOT 93 IN ONE

- **`CastAs213`** (`xs:double("INF") cast as xs:decimal`) permits
  **both** `FOCA0002` and `FORG0001`. This file states that "every one
  of the 93 expects FOCA0002 — 92 expect exactly (\"FOCA0002\") and one
  expects (\"XPST0005\" \"FOCA0002\")". There is a fourth `cast as`
  case, not three, and it is the one that makes 94 corpus cases yield
  93 survey failures. The arithmetic here closed by accident.
- **`misc/CombinedErrorCodes.xml` holds a 95th**, `FOCA0002_1` =
  `xs:float('INF') cast as xs:integer`. This file names one set;
  `lcm:+default-cast-sets+` reads two; neither is that one.

**And this is the sharp part.** This file hands the executor a
NAMED-CELL CHECK — assert `K2-SeqExprCast-242`, `CastAs180` and a
positiveInteger cell are in the generated set — as the guard the
numeric/binary run paid for. All three are in `prod/CastExpr.xml`. The
check passes with `FOCA0002_1` entirely outside the mine.

> *Naming a cell you know must be present guards the FILTER. It does
> not guard the CORPUS.* The check that finds a whole missing set is to
> sweep the entire corpus for the concept — here, `grep -rl FOCA0002`
> over `test/qt3tests`, seven files, four of them test-sets — BEFORE
> deciding which sets carry the judgment.

`FOCA0002_1` was also the single FORG0001-raised entry in
`*qt3-known-code-mismatch-skips*` that this file correctly counted.
That entry was the mechanism's only declaration anywhere, sitting in a
set the scoping never opened, for a mechanism with 94 other instances.

## 3. "FIX THE SHARED MINER FIRST" WAS ALREADY DONE

This file says to reuse `test/temporal-lexical-census.lisp`'s miner
"after the two scoring bugs recorded in `numeric-binary-lexical-spaces.md`
are repaired". Both were repaired at **`c573442`**, an ancestor of this
file's own base commit, and the miner was extracted to
`test/lexical-census-miner.lisp` in the same change — with four bugs
fixed, not two. An instruction to repair something already repaired is
cheap to follow and cheap to check; it is recorded only because the
same sentence also sent the reader to a file that no longer owns the
code.

## 4. THE REPAIR IS NOT AT THE SITE THIS FILE NOMINATES

This file locates the whole defect at `eval.lisp:3157-3160` and
prescribes a `cast-implementation-limit` sibling there. Built exactly
that way, **12 of the 84 cells moved.** The other 72 never reach that
line: `apply-xs-constructor` runs first, and its facet validator
refuses `:NAN` as violating `xs:positiveInteger`'s `:MIN-INCLUSIVE` —

    [FORG0001] cast to xs:positiveInteger: value :NAN violates :MIN-INCLUSIVE

F&O §18.3.4 fixes the order and the engine has it backwards:

> Casting across the type hierarchy is logically equivalent to three
> separate steps performed in order. … Cast the value to the primitive
> type of TT , as described in 18.1 … Cast the value down to the TT , as
> described in 18.3.3

Step two is §18.1.2.4, where NaN/INF owes FOCA0002. Step three is where
the facets live. The engine was running step three's check first, and
it answers — meaninglessly, since comparing NaN to a bound is not a
test — before step two can speak. So the refusal goes BEFORE
`apply-xs-constructor`, not after `cast-result-valid-p`.

The shape this file recommends was still right: a NEW function
(`refuse-special-numeric-cast`), called bare so `cast-value` gains no
decision, in the idiom `refuse-cast-of-untypable` and
`signal-cast-family-refusal` already established. Only the line number
was wrong. **Two doors, one judgment, and the target had found one** —
the recurring shape of this method, three targets running.

## 5. §18.1.2.4 IS THE MISSING CITATION, AND W3C'S OWN SUMMARY IS NARROWED TOO

This file cites §18.1.2 and the FORG0001 sentence. The load-bearing
text is narrower and doubled — §18.1.2.3 for decimal and §18.1.2.4 for
integer, word for word — plus §18.3.4 to carry it to the thirteen
derived types without ever mentioning FOCA0002 itself. All three are
local and verbatim-extractable.

Worth recording beside this file's central finding: **F&O's own
appendix B is narrowed the same way `+SPEC-ERROR-CODES+` was.** Its
gloss reads "…and when casting to **decimal**, if the supplied value is
NaN or Infinity" — omitting §18.1.2.4's identical rule for integer. The
mechanism this file identifies is not local to our table.

## 6. PHASE 1 AUDIT: THE CLAIM IS TRUE, BOUNDED, AND MEASURED THE OTHER WAY ROUND

The instruction was to audit `+SPEC-ERROR-CODES+` for other
descriptions narrowed to a first consumer. Done, and:

- **`spec-prose:audit-codes` already existed and does not flag
  FOCA0002.** It cannot: it ranks by keyword overlap with the spec's
  own sentence, and F&O's summary for FOCA0002 ALSO names `fn:QName` —
  so the narrowed gloss scored BETTER than a correct general one would.
  *A keyword-overlap metric rewards consumer-narrowing precisely when
  the spec's summary names that consumer.* That is a better answer to
  "why did nobody notice" than "nobody looked".
- A structural check — spec definition enumerates several raising
  conditions, gloss pins one named consumer — flags 28 of 171. Read
  individually, **27 are intended abbreviations of one instruction's
  multi-clause rule** (XTSE1080, XTDE1260, XTDE0920…). Exactly **one**
  records a caller's use as the code's definition: FOCA0002. The claim
  holds; the pattern is not widespread.
- **The larger hole is absence, not narrowing.** F&O 3.0 appendix B
  defines 48 codes; the table declares 34. Fourteen are missing, and
  three are obligations of this very door: FOCA0001, FOCA0003,
  FOCA0006. *A code hides by being absent far more readily than by
  being mis-glossed, because absence has no gloss to audit.*
- FOCA0001/FOCA0003 turn out to be **unowed by this engine**, and that
  is now recorded in the table rather than left silent: both fire only
  "if the supplied value exceeds the implementation-defined limits",
  and xs:decimal is a rational and xs:integer a bignum here. There is
  no finite double large enough; one that overflows is INF, which is
  FOCA0002. SaxonC confirms — `xs:decimal(xs:double('1e400'))` →
  FOCA0002, not FOCA0001.

## 7. WHAT THIS FILE GOT RIGHT, AND IT WAS THE EXPENSIVE PART

The instrument warnings earned their keep even where the findings did
not. Two corpus shapes: real, and the `[A-Za-z0-9]+` warning is why
`base64Binary`-shaped names are matched. `cast-source-kind` returning
`:STRING` for both `xs:untypedAtomic('foo')` and `xs:string('foo')`:
measured and true, and the honest scoping it demanded is what turned
K2 into a spec question instead of a matrix edit. The CC warning: right,
and following it cost nothing. The `clgrep FORG0001` warning: run, and
the answer is that **no site in `src/` branches on FORG0001** — every
occurrence is a raise site or a comment — so changing the code on 84
cells could not shift internal control flow, which is worth knowing
rather than assuming.

## 8. THE DECLARED RESIDUE

Not fixed here, declared in `test/cast-error-code-census.lisp`'s
`+DECLARED-UNCODED+` under a triple ratchet:

- `xs:duration("")`, `xs:duration("+P1Y2M123DT10H30M99S")`,
  `xs:duration("1Y2M123DT10H30M99S")` fail with **no error code at
  all** where FORG0001 is owed. The CONSTRUCTOR door does not run
  inside `with-cast-lexical-errors`; the `cast as` door does. That gap
  is already named from the other side in
  `cast-untyped-for-typed-parameter`'s docstring. A different mechanism
  from this census's, and folding it in would make one change two.
- `("a","b","c") cast as xs:ENTITY` and `(1, 2) cast as xs:integer`
  fail uncoded where XPTY0004 is owed — a cardinality judgment, not
  this one.
