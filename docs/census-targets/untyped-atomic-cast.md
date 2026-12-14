# Census target: does every atomic-typed parameter cast an xs:untypedAtomic argument?

Consumed by `.claude/skills/judgment-census`. Scoped 2026-10-04 on
`7b77bbe0`, routed out of `integral-decimal-integer-parameter.md` (its
finding 3), where three doors measured refusing what §3.1.5.2 casts.

## Judgment

When an argument atomizes to an xs:untypedAtomic (a literal
`xs:untypedAtomic('2')`, or an untyped node), and the parameter's
declared type is a generalized atomic type T, is the value CAST to T —
accepted when castable, FORG0001 when not — at every door?

## Spec quotes (verbatim, with section numbers)

XPath 3.1 §3.1.5.2 Function Conversion Rules (`id-function-conversion-rules`,
via `tools/spec-queries.lisp`): "If the expected type is a sequence of a
generalized atomic type (possibly with an occurrence indicator *, +, or
?), the following conversions are applied: Atomization is applied to the
given value, resulting in a sequence of atomic values. Each item in the
atomic sequence that is of type xs:untypedAtomic is cast to the expected
generalized atomic type." … "If, after the above conversions, the
resulting value does not match the expected type … a type error is raised
[err:XPTY0004]."

For an xs:numeric parameter there is NO special rule: the cast is to the
union, and F&O 3.1 (`numeric-types`, via spec-queries) fixes its order:
"The type xs:numeric is defined as a union type whose member types are (in
order) xs:double, xs:float, and xs:decimal." So an untypedAtomic `2` cast
to xs:numeric is the xs:double 2 — by the union cast, not by a
compatibility rule. (F&O `properties-of-functions` notes the member order
matters exactly "when invoked with an argument of type xs:untypedAtomic".)

## Domain + closure argument

Values: U (untypedAtomic, castable to T), Uf (untypedAtomic, NOT castable
→ FORG0001), N (an untyped element node whose string value is castable),
Nf (an untyped node, not castable), plus controls T (a value already of
type T) and X (an xs:string of the same lexical form → XPTY0004, no cast
on offer). Closed: atomization yields untypedAtomic exactly for these
two sources (XDM §5.14), and castability splits each in two.

Doors: the CONVENTIONS of `*fn-arg-conventions*` / `*array-arg-conventions*`
that declare an atomic type (measured at 7b77bbe0): :integer,
:integer-list, :numeric, :xs-date, :xs-dateTime, :xs-time, :xs-duration,
:xs-day-time-duration, :xs-string, :atomic, :anyatomic* (where the tag
must SURVIVE, not be cast) — plus the static F&O signature check
(CHECK-FN-ARG-SIGNATURE) that runs before them, and any function that
validates its own argument (fn:function-lookup — to confirm).

## Edges

One representative function per convention, the untyped value in that
position (Phase 2 builds the cells from the table, not by hand):
remove/insert-before (:integer), codepoints-to-string and array:remove
(:integer-list), subsequence and abs (:numeric), year-from-date,
year-from-dateTime, hours-from-time, years-from-duration,
adjust-date-to-timezone's timezone (:xs-day-time-duration), upper-case
(:atomic / :xs-string), sum (:anyatomic*), function-lookup's arity.

## Cell sources

The three measured failures (named cells: function-lookup U/N,
codepoints-to-string U/N, array:remove N); QT3 cases passing untypedAtomic
or untyped nodes to these functions (mine at run time, floor > 0);
author cells on top, per the domain above.

## Oracles, per edge, with warrant

Saxon-HE 13.0 for every cell; unavailable = UNARBITRATED, counted.

## Kill floor

`codepoints-to-string(xs:untypedAtomic('65'))` → "A" (engine: XPTY0004 at
7b77bbe0) and `array:size(array:remove([7,8,9], parse-xml('<k>2</k>')/k))`
→ 2 (engine: XPTY0004).

## Ledgers to check first

`*qt3-known-expected-error-skips*` / code-mismatch for these functions;
the function-conversion census's divergence list; `+compat-exempt+`.

## Expected friction

The fn-conversion census's P1 compat leg (it caught the decimal census);
the specials census (a new special read changes its generated doc); the
cast-error-code census (FORG0001 vs XPTY0004 assignment for Uf cells).

## What the census got wrong (measured 2026-10-04, engine cells cold on the Apple M4 Max machine)

**1. The kill floor was a PROBE ARTIFACT, and so was most of the finding
that routed here.** The integral-decimal census's probe wrapped the
argument in arithmetic — `function-lookup(…, ~a - 1)`,
`codepoints-to-string((64 + ~a))` — and arithmetic converts an
untypedAtomic to xs:double BEFORE the function sees it; the double was
then rightly refused (XPTY0004). Probed at the function's own door
(this grid), fn:function-lookup accepts U and N, and
fn:codepoints-to-string accepts U. The skill's rule — probe each edge at
ITS OWN SURFACE with type-compatible arguments — broken by the very
census that scoped this one.

**2. The real population is ONE convention, ONE class.** Of 19 doors × up
to 6 classes (108 cells), the only answers off the REC's reading are the
two :integer-list doors given an untyped NODE: codepoints-to-string(N) and
array:remove(N) → XPTY0004, while both accept the untypedAtomic ATOMIC.
Every other convention handles U, N, Uf and Nf (FORG0001) correctly.
Mechanism to confirm: COERCE-INTEGER-LIST-ARG does not atomize a node
before its untypedAtomic test — the same ordering trap COERCE-INTEGER-ARG
documents and fixed (its "A NODE IS THE ORDINARY SOURCE OF AN
untypedAtomic" comment).

**3. The Saxon column's error cells, re-extracted (2026-10-04).** The first
extraction took Saxon's first output line, which for the Uf and X classes
was a WARNING or a "Type error on line …" header rather than the code. Re-run
with the code taken first: Uf → FORG0001 at every door (17), X → XPTY0004
(15), plus two X cells that are right by other rules — `sum('2')` FORG0006
(F&O fn:sum's own error for a non-numeric item) and `max('2')` `2` (a string
is a legal max operand). The non-error cells came back byte-identical. Against
this column the engine before the fix differs on exactly the two :integer-list
N cells, and after it on none (108/108).
