# Fuzz findings — scoped against the in-flight architecture work

<!-- audience: contributor -->

Scoped 2026-08-23 from the Stage 0 ledger (`data/fuzz-findings/`, 27
entries, commit 409ad80). Every mechanism below was verified in a
COLD image; see "The warm image lied" for why that matters.

## The answer to the question asked

The obvious dependency turned out not to exist, and a less obvious
one does.

**None of the six defects touches what the Symbol/XML redesign
owns.** The names-as-symbols / symbol-conversion arcs (closed at
233cda3) and the xsl-vocabulary-dispatch sub-arc (closed at 80165c3)
are about NAMES: QName representation, component-table keys, `eq`
dispatch on interned xsl: symbols. The six defects are about VALUES
and ERRORS: numeric promotion, the sign of zero, one lexer rule, and
how a function refuses a bad argument. Disjoint files, disjoint
concepts.

**Four of the six belong to a DIFFERENT open arc** —
[fn-conversion-errors-2026-08](../../.claude/projects/-Users-davidhart-quicklisp-local-projects-cl-xml-vocabularies/memory/narrative/fn-conversion-errors-2026-08.md),
the "error-first" arc — and are its explicitly deferred work, now
made visible by an instrument that arc did not have. That arc chose
(its own words) "scrape channel over wholesale migration": raise
sites keep `(error "XPTY0004 …")` and `error-code-qname` SCRAPES the
code out of the message, so try/catch and the XSLT30 driver see a
code either way. The fuzzer's `:INTERNAL` class is the first
instrument in the repo that distinguishes a coded condition from a
crash — and it found that the scrape channel had been hiding
exactly the class SQLsmith found in pgrust.

**One adjacency with the symbol arc exists and is an ORDERING
constraint, not a conflict**: F1's fix lands in `coerce-numeric-arg`,
called from the vocabulary-call site that `arg-conventions-for-symbol`
(phase C's memo) feeds and that §7d's scoped-not-built per-arity
function table would rewrite. Same forty lines. Land F1 first; §7d
rebases over one small hunk rather than the reverse.

## The findings, each with its mechanism

### F6 — sign of zero lost in division · `src/typed-math/arithmetic.lisp` · XS

`0.1 div xs:double('-INF')` → ours `0`, Saxon `-0`. `binary/` has
`((xn:infinite-p b) 0.0d0)` — a hard-coded positive zero. IEEE: the
sign is dividend XOR divisor. Same file already fixes this exact
class for `mod` and for division BY zero (math-0103, 2026-08-19); the
divide-by-infinity arm was the one left. One line. Owner: typed-math
(settled design, no arc). Test: the ledger entry replays.

### F5b — `mod` returns xs:integer for decimal operands · same file · S

`1.5 mod 0.5` → ours `0` as integer, Saxon `0` as decimal;
`9223372036854775808 mod 0.5` likewise. `tm:mod`'s
`decimal-shaped-p` is true only for the `xpath-decimal` STRUCT; the
parser emits a decimal LITERAL as a bare ratio (`0.5` → `1/2`), so
the pair falls to `promote-pair` + `cl:rem`, and `(rem 3/2 1/2)` is
the integer 0. `binary/` handles the same case one function up
("integer/integer → xpath-decimal with scale inferred"); `mod` never
got that branch. Fix: the rational arm of `mod` wraps through
`wrap-decimal-result` when either operand is a non-integer rational.
Owner: typed-math. The type ladder in the fuzz wrapper is the only
instrument that sees this — string values agree.

### F5a — `round-half-to-even` at large precision changes type · `src/fn/round.lisp` · XS

`round-half-to-even(2, 9223372036854775807)` → `2.0e0`, Saxon `2`.
The `(> (abs precision) 300)` guard returns
`(if (floatp x) x (coerce x 'double-float))` — an integer goes out a
double. Return `x` unchanged for exact types. Also wrong for LARGE
NEGATIVE precision (should be zero, with the dividend's sign for
floats), which the fuzzer did not reach because the pool's largest
negative integer is 10²⁰ and that branch catches it — fix both arms
while there.

### F2 — `round` at huge precision trips the float unit · same file · S

`round(1, -100000000000000000000)` → cold: SIMPLE-ERROR "Exponent
too large to fit into memory"; under the fuzz run's FPU state,
FLOATING-POINT-INVALID-OPERATION. `fn:round` has no large-precision
guard at all; `round-half-to-even` has the broken one above. Give
both the same CORRECT guard (one helper, two callers). Same commit
as F5a.

### F4 — `cast as xs:T? * 2` fails to parse · `src/parser/lexer.lisp`, `grammar.lisp` · S–M

Saxon parses and returns `2`; we raise XPST0003. Mechanism, read
from the lexer: the base `*` rule emits `:star` (wildcard) when the
previous token is `:question`, because `?*` is the XPath 3.1 lookup
wildcard (`$map?*`). After an occurrence indicator the same two
characters are `?` then multiply, and the lexer cannot tell the two
`?`s apart. The fixup lexer's wildcard list does not contain
`:question`, so the fix is: emit `:star-or-multiply` after
`:question` in the base lexer (the fixup then rewrites it to
`:multiply`), and let the `lookup` production accept
`(:question :multiply)` alongside `(:question :star)`. The PARSER
state — postfix position vs sequence-type position — then
disambiguates, which is how the spec's grammar does it.
`occurrence-indicator` already accepts `:multiply` for the same
reason (2026-08-11 fix, documented in place).

Two things make this M rather than S:
- The grammar runs with `:muffle-conflicts t`. A new alternative can
  add a silent LALR conflict; check the conflict count before/after,
  not just the tests.
- This is a named OPEN THREAD of the error-first arc
  ("occurrence-indicator-as-:multiply parser residue (3+)"), so its
  QT3 cases are known and should be unskipped as the pin.
- The Swift side has its OWN parser. `emit-qt3-cases` exports our
  parse, so Swift never sees this expression string; a text-level
  case must be added to the XSLT differential corpus
  (`tools/emit-xslt-cases.lisp`) so Swift's parser is asked too.

### F1 — bad arguments crash instead of refusing · `src/eval/eval.lisp` `coerce-numeric-arg` · S code, M verification

Cold: `substring('abc', 1, true())` → TYPE-ERROR;
`round-half-to-even('a', 0)` → TYPE-ERROR; `abs('1')` →
NO-APPLICABLE-METHOD-ERROR; `round('a')` → SIMPLE-ERROR (F3 shape).
Four functions, four different faces, one cause — and the cause is
DOCUMENTED AS POLICY in `coerce-numeric-arg`'s docstring:

> bare strings reach the function and surface as XPTY0004-shaped
> errors at the dispatch boundary … we surface it as the receiving
> function's no-applicable-method error, which the harness treats
> correctly when the test specifies an expected error.

That is: the `:numeric` convention deliberately passes non-numerics
through and relies on each function body to refuse them, and relies
on the harness not minding HOW. The harness does not mind — QT3's
driver SKIPS every expected-error assertion (`(values :skip "error
~A (skipped)")`, 2,754 skips in the gate), and XSLT30's scrapes the
message. So a TYPE-ERROR, a no-applicable-method and a coded
condition were indistinguishable to every instrument until the
fuzzer's `:INTERNAL` class.

Fix: `coerce-numeric-arg` refuses a non-numeric, non-untypedAtomic
atomic with a coded XPTY0004 naming the function and position — the
"conversion rules as TOTAL arrows into the error codomain" the
error-first arc designed and built for HOF calls
(`invoke-inline-function`) but never applied to the vocabulary-call
path. One site; the per-function guards (`round`'s `realp` check,
`substring`'s `numeric-or-die`, `abs`'s absent one) become dead and
are removed in the same change so the rule has one home.

Why M verification: this is ON THE PER-CALL PATH of every numeric
function. `perf-ratchet`'s `fn-numeric` row exists for exactly this
change; run it. And XPath 1.0 compatibility mode (`bc-number`) is a
separate arm and must stay lenient — the truth table and xslt30
`backwards-compat` sets pin it.

### F3 — coded errors raised as bare SIMPLE-ERROR · 49 sites · M

`round('a')`: `err:XPTY0004 — …`; `codepoints-to-string(1)`:
`FOCH0001: …`; `1 to 2147483648` materialised: `XPDY0130: …` — three
message formats, none the house `[CODE] …`, none a
`xpath-evaluation-error`, so nothing dispatching on the condition
CLASS sees them and `error-triage`'s `[CODE]` parser cannot.
clgrep count: **49 sites**, 43 of them under `src/fn/`
(format-number 9, context 9, json 8, uri-schemes 5, …), plus
regex 2, map 2, array 1, protocol 1.

The cause is STRUCTURAL, not carelessness: `xpath-evaluation-error`
and `eval-error` live in `src/eval/environment.lisp`, and
`cl-xml-vocabularies/xpath-fn` loads BEFORE `xpath-eval` (eval
depends on fn, not the reverse). A function in `fn/` has no coded
condition it can signal. The scrape channel was the workaround that
let the error-first arc defer this; the deferral is what the fuzzer
surfaced.

Fix, in the order the layering forces:
1. Move `xpath-evaluation-error` (and the dynamic/type/static
   subclasses) plus ONE signaller down to a layer both `fn/` and
   `eval/` depend on — `protocol/` is the natural home (it already
   has a bare site of its own, `*materialize-limit*`); `eval/`
   re-exports so no caller changes. Same shape as the rung-2 review's
   move of `*no-namespace-package*` into `navigator.lisp`
   ("protocol-level by its own docstring").
2. Migrate the 49 sites mechanically — `tools/error-audit.lisp`
   (erra) already lists them.
3. A discipline guard: no `(error "CODE` / `(error "err:CODE` under
   `src/`. The cold-compile guard is the shape. Without it the count
   regrows — the error-first arc's own queue pin proved that.

Owner: the error-first arc (David's, OPEN). This is that arc's
"wholesale migration" option, which it declined in favour of the
scrape channel at the time. The decision is David's; the scope is
here.

## What keeps them fixed

The ledger replay flips each entry from "reproducing" to "changed
class" (reported as SKIP with the name) — that is the first
confirmation, and the entry is then removed or re-recorded. But the
ledger is 27 cases. The conformance instrument that SHOULD have
caught F1/F3 is QT3's expected-error assertion, and it is a `:skip`.
XSLT30's driver got the real check in the error-first arc's phase 2b
(`expected-error-codes` / `raised-code-matches-p`); QT3 never did.

**Recommended as item 6: port phase 2b to the QT3 driver**, gated on
the sets already in the gate. The error-first arc measured what
that does — "2 pass / 159 fail / 418 skip → 16 / 355 / 208"; the
fail count becomes the true map. It is the instrument that makes
F1 and F3 stay fixed after the ledger entries are gone.

## Items 1–3 BUILT, COMMITTED — 2026-08-23

F6, F5a/F2, F5b all fixed as scoped. One dependency surfaced during
verification and was fixed alongside rather than shipped as a known
regression: `mod`'s fix (like `div`, unchanged here) returns a
BOXED `xpath-decimal` for a decimal-shaped whole-number result, and
`:TO` (`src/eval/eval.lisp`) required bare `integerp` on both range
bounds — so `1 to (2 mod 0.5)` went from the correct
`(-2147483647 to 0)` to a silently WRONG empty sequence the moment
`mod` started boxing. Verified via `div` (unchanged by this build)
that `1 to (4 div 2)` was ALREADY silently empty on `main` before
this session — pre-existing, not introduced, but F5b measurably
widened its reach from "reachable via div/xs:decimal() casts" to
"also reachable via mod". Fixed at `:TO`'s own boundary: unwrap an
`xpath-decimal` bound before the `integerp` check. A whole-number
decimal bound now converts and works; a genuinely fractional bound
still falls through unchanged (unrelated open question, F3's
territory — should that raise a coded error rather than silently
empty?  Not decided here).

Full detail, including the discovery sequence: `narrative/
fuzzer-2026-08.md`, "Items 1-3 BUILT".

## Review of 839f093 (items 1–3) — 2026-08-23, Fable 5

Three findings, all remediated in the follow-up commit; one measured
surprise about the instrument; two new facts for items 4 and 5.

**R1 — the `:TO` remediation was leniency, not the spec.** 839f093
unwrapped a boxed `xpath-decimal` bound and accepted it when whole,
so `1 to (4 div 2)` answered `1 to 2`. XPath 3.1 §3.4.1 is explicit:
after atomization and the untypedAtomic cast, an operand that is not
an instance of xs:integer is XPTY0004 — and xs:decimal is not
promotable to xs:integer, whole-valued or not. Both the pre-839f093
behaviour (silent empty sequence) and 839f093's (silent acceptance)
were wrong answers in place of a refusal. Remediated: `:TO` raises a
coded XPTY0004 for any non-integer operand. Saxon agrees on every
shape probed (`xs:decimal(3)`, `3e0`, `2.5`, `untypedAtomic('3.5')`)
except one — it accepts a whole-valued decimal that came out of `div`
(`let $d := 4 div 2 return 1 to $d` → 1, 2) while refusing
`for $d in xs:decimal(3) return 1 to $d` in the identical position.
That is an artefact of Saxon's static typing of integer `div`, not a
reading of §3.4.1; it tallies as `:ours-only` and is deliberately NOT
allowlisted, so it stays visible.

**R2 — `fn:round`'s float branch overflowed inside the band the new
guard admits.** `round(1.0e300, 10)` → FLOATING-POINT-OVERFLOW: the
scaling `x * 10^p` leaves the double range well under |p| ≤ 300.
Pre-existing, but in the function the commit claimed to guard "in
either direction". `round-half-to-even` had carried the overflow
handler all along; `fn:round` now has the same one (overflow on a
positive precision means x is already its own answer).

**R3 — the ledger's "fixed" state was a permanent skip, not a
regression test.** `CHECK` reported the seven fixed entries as SKIP
forever, which is the opposite of what a fixed finding should become.
Entries now carry `:expected-class` alongside `:class`; `replay-ledger`
checks against the expected class; `fuzz:promote` is the human step
that rewrites it, with a `:note` for a promotion that is not a fix. A
promoted finding passes while the fix holds and reports a change if
the bug returns — the regression suite the Stage 0 commit message
promised and had not actually built. Eight entries promoted: six as
fixed; two with notes — `internal-21XMAVI3` (we now accept an
xs:double `$precision`, an F1-class leniency, open) and
`internal-AFZKABM4` (we answer 0 correctly; **SaxonC-HE throws
`ArithmeticException: BigInteger divide by zero` out of
`BigIntegerValue.round`** — a reproducible failure in the oracle,
now its own class `:saxon-internal` so Saxon's crashes are not
counted as our refusals).

**Surprise, measured.** Review of a four-hunk commit found three
remediations, two of them in the commit's own stated scope (R1, R2).
That is a high surprise rate for a mechanical build, and the shared
cause is instructive: the build verified each fix against Saxon's
ANSWER and stopped there; the review verified against the SPEC TEXT
and against Saxon's behaviour on neighbouring shapes. "Saxon agrees"
is a weaker oracle than it looks when Saxon is itself lenient (R1)
or when the probe set stays inside the band the bug lives outside
(R2). For the remaining items the verification step should include
at least one probe per branch boundary, not one per finding.

## Items 4 and 5 — build-ready scope (2026-08-23)

### Item 4 · F4 · the lexer's `?` followed by `*`

**Measured baseline for the conflict check**: with `:muffle-conflicts`
off, the grammar reports **16 shift-reduce and 175 reduce-reduce
conflicts** (191 individual warnings). The build's acceptance test is
not "tests pass" — it is "the count after the change is ≤ the count
before, and no conflict on a NEW terminal appears". A probe script
that flips the option on the read `define-parser` form and counts
`yacc:conflict-warning`s by (kind, terminal) exists in this session's
scratchpad and should become `tools/grammar-conflict-guard.lisp`
BEFORE the grammar is touched, pinning 16/175 as the ceiling.

**QT3 coverage**: zero cases with an occurrence indicator followed by
`*` (grep over `prod/` and `fn/`); three cases use `?*` as the lookup
wildcard (`prod/Lookup.xml` shapes `…?*`, `…?*?*`, `…[.?* = 3]`).
So the pin for the fix is the two fuzz ledger entries
(`roundtrip-5LR697QY`, `roundtrip-6Y7HKROS`) plus the three lookup
cases that must NOT regress. The error-first arc's "occurrence-
indicator-as-:multiply parser residue (3+)" should be re-read for
its case names; it may be the same three.

**The change**, two sites:
1. `src/parser/lexer.lisp`, base `*` rule: remove `:question` from
   the list that forces `:star`, so after `?` the lexer emits
   `:star-or-multiply` and the fixup rewrites it to `:multiply`
   (`:question` is not in the fixup's wildcard list).
2. `src/parser/grammar.lisp`, `lookup`: add `(:question :multiply)`
   alongside `(:question :star)`, both yielding `(:lookup-op *)`.
   `occurrence-indicator` already accepts `:multiply`.
The parser state then decides: in postfix position `? *` is a
wildcard lookup; in a sequence-type, `?` closes the type and `*` is
the operator. That is the spec grammar's own disambiguation.

**Verification**: conflict guard ≤ 16/175; the two roundtrip ledger
entries promote to `:agree` (or `:both-refused-uncoded`, since
`'a' castable as xs:integer? * 2` is a type error on both sides);
QT3 `prod/Lookup` unchanged; and a text-level case added to
`tools/emit-xslt-cases.lisp` so the Swift parser — a separate
implementation that never sees our IR — is asked the same question.
Size S–M; one commit; any model with the guard in place first.

### Item 5 · F1 · strict `:numeric` at the conversion boundary

**What carries the convention today**: 7 functions —
`substring`, `abs`, `ceiling`, `floor`, `round`, `round-half-to-even`,
`format-number`. **What guards by hand today**: 12 sites across
`abs.lisp`, `ceiling.lisp`, `floor.lisp`, `format-number.lisp` (2),
`round.lisp` (3), `string.lisp` (4) — each a different face
(`realp`, `numeric-or-die`, a NO-APPLICABLE-METHOD fall-through),
none a coded condition.

**One convention position is MISSING**: `round`/`round-half-to-even`
declare `(:numeric)` only; `$precision` defaults to `:atomic`, which
is how `round(1, -round-half-to-even(1.0e100))` accepts a double
where Saxon raises XPTY0004 (ledger `internal-21XMAVI3`, promoted
with that note). The conventions need an `:integer` position for it.

**The change** (`src/eval/eval.lisp`):
- `coerce-numeric-arg`: after the node/untypedAtomic arms, an atomic
  that is not numeric (`numberp`, `xpath-decimal-p`, NaN/INF
  keywords, or a typed-value wrapping one) raises
  `(eval-error :XPTY0004 "~A: argument ~D is ~A, not xs:numeric" …)`.
  The docstring's current policy paragraph — that non-numerics fall
  through to surface as the callee's crash — is deleted, since it
  documents the defect.
- `*fn-arg-conventions*`: `round`/`round-half-to-even` gain an
  `:integer` second position (a new convention kind if none exists;
  `codepoints-to-string` has `:integer-list`, so the family is
  nearly there).
- The 12 hand guards are removed in the same commit so the rule has
  one home; each removal is verified by the ledger (`round('a')` is
  `internal-…`'s minimised text) and by a direct probe per function.

**Ordering constraint, restated**: this lands BEFORE §7d's per-arity
function table, which rewrites `arg-conventions-for-symbol` forty
lines from here. Land F1, then §7d rebases over one small hunk.

**Verification**: `perf-ratchet`'s `fn-numeric` row (this is on the
per-call path of every numeric function; 35% headroom, three
regressions of exactly this shape caught there before); the truth
table and `backwards-compat` xslt30 sets for XPath 1.0 mode
(`bc-number` is a separate arm and must stay lenient); QT3's
expected-error assertions are still SKIPPED, so item 6 (port XSLT30's
phase 2b to the QT3 driver) is what makes this stay fixed — the
ledger's `internal-*` entries are the only pin until then.

Size S code, M verification; one commit; Opus build, Fable review.

## Items 4 and 5 BUILT — 2026-08-23 (Opus 5)

Gate GREEN **224,219 / 0 / 2,757**; grammar-conflict-guard 3/0;
perf-ratchet 7/0; ledger 27 as expected / 0 changed, and every entry
now a REGRESSION test rather than an open finding.

**Item 4 shipped as scoped**, two sites: `:question` removed from the
lexer's force-`:star` list, and `lookup` taught to accept
`(:question :multiply)`. All four sequence-type operators now parse
`T? * 2` (`cast`, `castable`, `instance of`, `treat`); all eight
probed `?*` lookup shapes are unchanged. `tools/grammar-conflict-
guard.lisp` went in FIRST, as the scope required, and is now a gate
stage.

**Item 5 shipped as scoped plus one arm the scope did not name.**
`coerce-numeric-arg` refuses a non-numeric with a coded XPTY0004
naming function and argument position; `:integer` is a new convention
and `$precision` declares it; `substring`'s `numeric-or-die` and
`round`'s `realp` guard are retired.

### Three things the build learned that the scope had wrong

**1. `atomize-for-function` destroys the evidence.** The scope said
add an untypedAtomic arm; the obvious placement — after atomization,
alongside the numeric test — cannot work, because
`atomize-for-function` unwraps an `xs:untypedAtomic` typed-value down
to its bare lexical STRING, and xs:string is exactly what must not
promote. Asking after atomization refused every untypedAtomic:
`abs(xs:untypedAtomic('-3'))` answered XPTY0004 for a value F&O §3.4
says is 3. Both coercers now test the pre-atomization value. (The
pre-existing behaviour was a NO-APPLICABLE-METHOD crash, so this arm
fixes a bug the fuzzer never reached — typed generation only ever
supplies well-typed arguments.)

**2. Only 2 of the 12 hand guards were retired, not all 12.** The
scope said all. `cg:callers` returns NIL for `fn:abs`, `ceiling`,
`floor`, `round` and `substring` — they are reached by NAME through
the dispatch table, so the graph cannot prove any guard dead. The two
retired (`substring`, `round`) are plain `defun`s whose guards
duplicated the boundary exactly. The `(t (error …))` arms in
`abs`/`ceiling`/`floor` are `defgeneric` methods that also serve as
the catch-all for a symbol reaching them from a DIRECT Lisp call, and
removing them would convert a coded error into a
no-applicable-method on a path nobody has enumerated. Language-
visible behaviour has one home; defence-in-depth for direct callers
stays.

**3. Three gate instruments fired, and all three were right.**
- `discipline-guards` Guard 2: `:integer` declared in the table but
  not registered in `*implemented-convention-keys*`. That guard
  exists for precisely this and caught it on the first run.
- `xqueryx-tests`: agreements 20473 → 20474, translator-only
  8247 → 8246. Item 4 taught the parser one QT3 query it could not
  read before, so it left the XQuery-only band for agreement — the
  movement `+differential-min-translator-only+`'s own docstring
  predicts. Re-based, along with the disagreement ceiling the run
  had already flagged as loose (265 → 263).
- `xsd-migration` bite 13: `format-number('abc','0.00')` was pinned
  `:ok "NaN"` with the note *"filed for per-fn impl tightening;
  convention can't reject this"*. The convention now can. **Arbitrated
  against Saxon before changing the pin** — SaxonC-HE refuses that
  call at compile time and accepts
  `format-number(xs:untypedAtomic('12'),'0.00')` → 12.00, the same
  pair this engine now gives. The old "NaN" recorded what the
  implementation did, not what F&O §4.7.4 says.

### A defect this build found in the previous commit

`fuzz:check`'s docstring in 11e374a contained unescaped double
quotes, which broke it into code — five free variables compiled into
the function body. Fixed here. **The gate could not see it**:
`tools/cold-compile-guard.lisp` compiles ASDF SYSTEMS, and `tools/`
scripts are `load`ed, not system components. That gap is real and is
scoped below as item 8; it is the same docstring-quote class the
symbol-conversion arc hit twice inside `src/`, where the guard does
look.

### Item 8 (new) · extend the cold-compile guard to `tools/`

Every `tools/*.lisp` is `load`ed by the gate or by hand, and none is
compiled under the guard that fails on `undefined variable`. A
docstring-quote slip in any of them is invisible until the function
runs. The guard already has the machinery (child SBCL, scratch FASL
cache, zero-expected-warnings assert); it needs a second pass over
`tools/` with the same assert. Size S. Not built here — a new gate
stage is its own commit.

## Order

| # | Finding | Size | Depends on | Blocks |
|---|---|---|---|---|
| 1 | F6 sign of zero | XS | — | — |
| 2 | F5a/F2 round guards | S | — | — |
| 3 | F5b mod type | S | — | — |
| 4 | F4 lexer `?*` | S–M | conflict count; Swift parser case | — |
| 5 | F1 strict :numeric at the boundary | S + M verify | perf-ratchet | **§7d per-arity table** (land F1 first) |
| 6 | QT3 expected-error assertions | M | — | keeps 5 & 7 fixed |
| 7 | F3 condition relocation + 49 sites + guard | M | David's call on the error-first arc | — |

1–3 are one commit (typed-math + round.lisp, three ledger entries
flip), mechanical, any model. 4 is one commit with the conflict
check as its verification. 5 is one commit and the one that needs
the ratchet read. 6 and 7 are each a session; 7 is a decision
first.

## Instrument findings — about the fuzzer, not the engine

**The warm image lied.** Probing `let $b := 2 return $b + 1` in the
MCP image raised a TYPE-ERROR on the variable's NAME SYMBOL —
`eval-let` calling `resolve-lexical-qname` on
`|com.afluentlife.no-namespace|::|b|`. Cold: `3`, correct. The image
holds a parser from after symbol-conversion phase A (IR carries
interned symbols) and an `eval-let` from before it (expects a
string). The CLAUDE.md warm-image hazard, in a new costume: not a
defstruct layout this time, but two halves of one interface loaded
from different commits. Consequences:
- Every finding in this document was re-verified cold. Two earlier
  warm probes (F1's shapes) happened to agree with cold; the
  `let` one did not.
- **`fuzz:run` must be a cold run.** It already is by its TO RUN
  header; this is the reason to never relax that.
- The false positive is also a true reading of WHERE the symbol arc
  is fragile: the variable path is the arc's own residue. Stage 1 of
  the fuzzer should generate `let`/`for`/`some`/`every`, which Stage
  0 does not, so that path is under generated load before the next
  rung touches it.

**The pool is blind to argument-type bugs by construction.** Typed
generation gives each function the types its signature asks for,
so `abs('1')` was found by a hand probe, not by a seed. A
deliberate ILL-TYPED mode — each argument with probability p drawn
from the wrong family — is the cheap complement, and F1 is what it
would find in bulk. One flag on `gen-expr`; Stage 1 work.
