# EBV door census — Tier 1

Measured 2026-08-27. The first run of the **door census**: find judgments
the spec declares *singular*, enumerate their implementation sites
statically, and probe every site that does not go through the canonical
one.

It exists to answer a question the conformance survey structurally
cannot: **which working, green, passing code is nonetheless mis-homed** —
solving a judgment in the wrong domain, in a way no test distinguishes.

## The result, first

Eight confirmed defects, none of which any test in the gate catches.
The sets that own them are green:

| set | gate result | yet |
|---|---|---|
| `fn/filter.xml` | **17 pass, 0 fail** | `filter(1 to 3, function($x){0})` → **3**, want 0 |
| `prod/QuantifiedExpr.xml` | **141 pass, 0 fail** | `some $x in (1) satisfies 0` → **true**, want false |
| `fn/boolean.xml` | 121 pass, 0 fail | correct — this is the canonical door |

## The judgment

XPath 3.1 §2.4.3 defines the Effective Boolean Value and states that
every construct needing one behaves *"as if by a call to fn:boolean"*.
The spec names one door. The engine has three functions in the
neighbourhood, and only one of them is EBV:

```lisp
;; src/types/registry.lisp
(defun xpath-truthy (x)                       ; NOT EBV — CL truthiness
  (and (not (eq x :false)) x))                ; 0, "", NaN all pass

(defun xpath-effective-boolean-value (x)      ; EBV core, INCOMPLETE
  (cond ((null x) nil) ((eq x :false) nil) ...
        ((numberp x) (not (zerop x))) ...))   ; no typed-value unwrap

;; src/fn/boolean.lisp
(defun effective-boolean-value (x)            ; the COMPLETE door
  (when (xt:typed-value-p x) (setf x (xt:tv-value x)))      ; ← unwraps
  (when (xn:xpath-decimal-p x) (setf x (xn:xpath-decimal-value x)))
  (... (xt:xpath-effective-boolean-value x)))
```

**The normalization lives in the wrapper, not in the shared core.** Any
caller reaching the core directly gets the right answer for a plain
`0` and the wrong answer for a boxed `xs:nonPositiveInteger(0)`, which
falls past every `cond` arm to the silently-true default. Any caller
reaching `xpath-truthy` gets the wrong answer for *every* falsy value,
boxed or not.

That two-tier split is why the defect survived: the common cases work.

## Confirmed doors

Static enumeration, then a probe per site. `ok` = correct, `DOOR` =
confirmed wrong.

```
== canonical door ==
ok   boolean(xs:nonPositiveInteger(0))                    -> :FALSE
ok   not(xs:nonPositiveInteger(0))                        -> :TRUE

== plain values: the core handles these, so they pass ==
ok   0 and true()                                         -> :FALSE

== typed/boxed values past the core ==
DOOR xs:nonPositiveInteger(0) and true()                  -> :TRUE
DOOR xs:nonPositiveInteger(0) or false()                  -> :TRUE
DOOR some $x in (1) satisfies xs:nonPositiveInteger(0)    -> :TRUE
DOOR every $x in (1) satisfies xs:nonPositiveInteger(0)   -> :TRUE
DOOR count(filter(1 to 3, function($x){xs:nonPositiveInteger(0)})) -> 3
DOOR if (xs:nonPositiveInteger(0)) then 'T' else 'F'      -> "T"

== xpath-truthy doors: even PLAIN falsy values are wrong ==
DOOR some $x in (1) satisfies 0                           -> :TRUE
DOOR count(filter(1 to 3, function($x){0}))               -> 3
DOOR count(filter(1 to 3, function($x){''}))              -> 3
```

## Sites

Callers of `xt:xpath-truthy` in EBV-shaped positions — each one is a
judgment made by the wrong function:

| site | construct |
|---|---|
| `src/eval/eval.lisp:5186,5192` | `eval-quantified` — `some` / `every` |
| `src/fn/sequences.lisp:1381` | `fn:filter` |
| `src/eval/eval.lisp:3365` | `apply-xs-constructor` — `xs:boolean(…)` |
| `src/xquery/eval.lisp:896,1237` | XQuery `where` clause, `when` predicate |
| `src/types/registry.lisp:189` | `xpath-not` (note `fn:not` uses the correct door) |
| `src/types/registry.lisp:105,109,113` | `xpath-if` / `xpath-when` / `xpath-unless` macros |

Callers of the incomplete core, bypassing the unwrapping wrapper:
`xpath-and`, `xpath-or` (`src/types/registry.lisp:179,183`), reached by
the `:AND` / `:OR` IR arms.

## Why no test catches it

The QT3 corpus exercises EBV overwhelmingly through `fn:boolean` and
through predicates, both of which take the correct door. The cases that
would distinguish the doors — a falsy value flowing into `some`,
`filter`, or a typed zero into `and` — exist, and 44 of them fail as
`op-logical-and`, but they were classified as an *and/or* problem
because the failing set is named for `and`. **The census found the same
defect from the other end and showed it is not about `and` at all.**

## Method (repeatable)

1. Name a judgment the spec declares singular; quote the sentence.
2. Find the canonical implementation.
3. Enumerate every site making the same decision without calling it
   (`clgrep` for the idiom, then callers-of for the delegation check).
4. **Probe each site.** A static finding is a candidate; only a probe
   makes it a defect.
5. Report the sites whose owning tests are green — those are the
   mis-homed ones, and they are invisible to the conformance frontier
   by construction.

## Review addendum (Fable, same day)

The census's site table was assembled from one grep over *callers* and
missed the **wrapper family**: four `xpath-truthy-p` functions exist
(eval, xquery, sparql, xslt), and completeness requires enumerating
wrappers as well as call sites. Auditing the three the table omitted:

**XSLT (`src/xslt/instructions.lisp:423`) — correct, and it is
PRECEDENT.** It delegates to the complete fn-layer door, and its
docstring records this exact defect class being repaired there on
2026-06-12: a local cond whose NaN promise was false, replaced with
"Do not re-derive XDM value dispatch locally." Probed to confirm
rather than trusted: `<xsl:if test='0'>`, `<xsl:if
test='xs:nonPositiveInteger(0)'>` and `<xsl:if test='1'>` all answer
correctly. So `xsl:if`/`xsl:when`/`xsl:where-populated` are healthy —
and the proposed repair has already been performed once in this tree,
successfully, on one of these very doors.

**SPARQL (`src/sparql/eval/eval.lisp:1965`) — inherits the core's
defect by design.** It deliberately calls the CORE rather than the
fn wrapper so `*ebv-mode*` dispatch applies (§17.2 unbound/unknown
semantics). That routing is right; it also means the missing
typed-value unwrap applies to FILTER. Whether a boxed typed value can
actually reach a FILTER boundary is unestablished — recorded as
*suspected, unprobed* rather than confirmed. Moving the unwrap into
the core repairs this door automatically, which is an argument for
that repair shape over routing callers through the fn layer.

**eval (`src/eval/eval.lisp:6653`) — no in-tree callers found.** An
exported utility wrapper; low risk, listed for completeness.

Method correction folded back: step 3 must enumerate *wrapper
definitions* (`defun *-truthy-p`, `defun *-ebv*`) in addition to call
sites, or a healthy-looking census under-counts its own doors.

## Falsification

The census was required to rediscover a defect already known by other
means before its novel findings were trusted: `op-logical-and`'s 44 QT3
failures, found by the tractability survey and classified T3 hours
earlier. It recovered that defect **and** localised it more precisely
than the survey had — the survey said "and/or table or EBV rule,
undecidable"; the census says "the unwrap is in the wrapper, and here
are the other seven doors."

## Scope

Only EBV. The other §-singular judgments named as tier-1 candidates —
atomization, prefix resolution, string-value, kind-test naming — are
uncensused. Kind-test naming was closed by hand this session and had
**three** doors, which is the prior for what a census of the rest is
likely to find.

---

# Repair — 2026-08-27

All eight doors closed, plus four the census did not record. The repair
shape is the one the review argued for: **the typed-value unwrap moved
INTO the core** (`src/types/registry.lisp`'s
`xpath-effective-boolean-value`), where it runs before the `cond` as a
normalization rather than as another arm.

## The layering caution did not bind

The brief allowed for an unwrap hook (a special the higher layer
registers, like the existing `*ebv-extension*`) if `/types` could not
see `xt:typed-value-p` / `xn:xpath-decimal-p`. It can: `typed-value` is
`defstruct`ed in `registry.lisp` **itself**, and `xn:xpath-decimal-p`
was already being called from the core's own `cond`. No hook, no
dependency change.

## Sites

| site | disposition |
|---|---|
| `types/registry.lisp` `xpath-effective-boolean-value` | unwrap moved in — repairs `xpath-and`, `xpath-or` and SPARQL's core call at once |
| `types/registry.lisp` `xpath-not` | → EBV. **Zero callers**; `fn:not` takes the correct door, which is why `not(0)` always answered `:TRUE`. Repaired as a contract, not as a bug |
| `types/registry.lisp` `xpath-if`/`-when`/`-unless` | left as CL-truthiness macros, with a note saying they are NOT the EBV door |
| `eval/eval.lisp` `:IF` IR arm | → `fn:effective-boolean-value` |
| `eval/eval.lisp` `eval-quantified` | → `fn:effective-boolean-value` |
| `eval/eval.lisp` `apply-xs-constructor` | unwrap, **not** EBV — see below |
| `eval/eval.lisp` `xpath-truthy-p` | left; docstring now warns it is the one wrapper that is not the door |
| `fn/sequences.lisp` `fn:filter` | → `effective-boolean-value` |
| `xquery/eval.lisp` `xpath-truthy-p` (the `where` door) | → `fn:effective-boolean-value` |
| `xquery/eval.lisp` window `when` | → `fn:effective-boolean-value` |
| `xquery/eval.lisp` `typeswitch-type-matches-p` (was in `eval-typeswitch`, moved 2026-10-07) | left — mis-labelled in the census; an `:instance-of` result is `:true`/`:false` by construction, so truthiness and EBV agree on its whole range |
| `fn/boolean.lisp` | docstring only; its two unwraps stay because the `(vectorp x)` arm must see the unwrapped value |

**`xs:boolean` is a CAST (§19.1), not an EBV site**, so it did not get
the EBV door: casting `xs:normalizedString("false")` must be `:FALSE`,
where EBV of a non-empty string is true. It got the unwrap instead,
which routes a boxed value to the arm its CONTENT belongs in and is
right for a boxed `"false"` as well as a boxed `0`. Probed: it was
**never a live door** — `xs:boolean(xs:nonPositiveInteger(0))` already
answered `:FALSE`, because the constructor's argument is atomized
before it arrives. The change is deliberate belt-and-braces.

## What the census missed, and why

The site table came from a **case-sensitive** grep. `eval.lisp`'s IR
dispatcher is written in upper case, so `(XT:XPATH-IF ...)` at
`eval.lisp:3819` never appeared — and with it the census's "particular
care" note about the macros having "BOTH kinds of caller". Between
them they have **one** caller, and `xpath-when` / `xpath-unless` have
**none**.

That one caller was worse than the typed cell the census recorded:

```
DOOR if (0) then 'T' else 'F'                            -> "T"
DOOR if ('') then 'T' else 'F'                           -> "T"
DOOR if (xs:double('NaN')) then 'T' else 'F'             -> "T"
DOOR every $x in (1) satisfies 0                         -> :TRUE
DOOR count(filter(1 to 3, function($x){xs:double('NaN')})) -> 3
DOOR <xsl:if test="if (0) then 1 else 0">                -> TAKEN
```

*Step 3 of the method needs a third clause: enumerate wrapper
definitions AND call sites AND do it case-insensitively over a tree
that contains upper-case source.*

## Two review claims corrected by probing

**SPARQL FILTER — suspected, now REFUTED at the language boundary.**
The review reasoned that FILTER calls the core and the core lacked the
unwrap, so FILTER inherits the defect. Both premises are true; the
conclusion is not. Measured on the base build,
`FILTER(xsd:nonPositiveInteger("0"))`, `FILTER(xsd:long("0"))`,
`FILTER(0)` and `FILTER("")` **already returned zero rows** — SPARQL's
constructors yield rdf:literals and plain numbers, so a `TYPED-VALUE`
never reaches that boundary. One level down the defect was real:
called directly under `*ebv-mode* :sparql`, the core answered `:TRUE`
for a typed zero before and `:FALSE` after. *The repair is
load-bearing at the function boundary and inert at the language
boundary; only probing both says which you have.*

**XSLT — healthy for the cells the review probed.** `xsl:if` over
`0`, over `xs:nonPositiveInteger(0)` and over `1` were correct then and
are correct now. `<xsl:if test="if (0) then 1 else 0">` was **taken**,
because the XPath `:IF` inside it was the broken door. A door audited
at its own frame can still be wrong about what walks through it.

## Falsification

Two-part repairs are exactly where one part can be inert while the
other carries it, so the 67-cell probe table (XPath + XSLT + XQuery +
SPARQL; **42 of the 67 are controls**) was run against four builds —
each an independent `git archive` clone with its own FASL cache and a
printed `system-source-directory` pin:

| build | cells failing |
|---|---|
| base (86c9857) | 25 |
| **A** — the core unwrap alone | 20 |
| **B** — every site edit, core unwrap surgically removed | 5 |
| full repair | **0** |

A fixes 5 cells, B fixes the other 20, **the intersection is empty**.
Neither half is inert, neither is redundant, no cell is repaired twice.
The 5 only the core can reach are exactly those entering through
`/types`: `and` / `or` over a typed zero, and the three
`*ebv-mode* :sparql` core cells. All 42 controls hold in every build.

## Conformance

QT3 frontier survey (`run-qt3-survey`, all default families), cold,
worktree-pinned, before and after:

```
BEFORE  run=11360  pass=9559  fail=1801  skip=6564
AFTER   run=11360  pass=9620  fail=1740  skip=6564
```

**−61 failures. No set regressed.** Exactly two sets moved:

| set | before | after |
|---|---|---|
| `prod/OrExpr.xml` | 67 fail | **7 fail** |
| `prod/IfExpr.xml` | 2 fail | **1 fail** |

`op-logical-and` 44 → 0 and `op-logical-or` 11 → 0, which is the
census's own prediction measured. `prod/IfExpr.xml` is the door the
census did not record.

## Standing guards

The probes above would otherwise have lived only in a scratchpad,
which is the wrong place for them: the census's own finding is that
these doors are invisible to the gate, so a repair with no gated guard
is one refactor away from being reopened in silence.

- `test-gap64-ebv-doors` (`test/engine-gaps.lisp`) — 48 assertions: the XPath doors; the `xs:boolean` cast cells that must stay NOT-EBV; and the `/types` core called the way SPARQL FILTER calls it (`*ebv-mode*` bound to `:sparql`, on real `TYPED-VALUE`s), which is the level at which that defect actually lived.
- `test-xquery-ebv-doors` (`test/xquery-tests.lisp`) — 10 assertions on the FLWOR `where` clause.

Every falsy cell is paired with a truthy control, because a door stuck
**shut** and a door repaired look identical if you only ever push one
way.

Both suites were run against the pristine base clone before being
trusted: **27 cells fire on the broken build**, all pass on the
repaired one. That run also caught a defect in the guard itself — the
first draft asserted `xt:xpath-not(0)` → `:FALSE`, which is the
*pre-repair* answer. It passed on the base and would have failed on
the fix. *A guard written from the behaviour in front of you, rather
than from the rule, agrees with the bug.*

## Gate

`tools/verify-everything.lisp`, `--dynamic-space-size 3072`, quiet
machine, cold, worktree-pinned:

```
  TOTAL: pass 226658, fail 0, skip 3022
  STATUS: GREEN
```

The base's recorded total was 226,600 / 0 / 3,022. The delta is
**+58 and nothing else** — exactly the 48 + 10 new assertions, with
`skip` constant and every other suite's count unchanged.
`sparql-dawg-curated` held at 11 / 0 / 0.

**No gated case moved in either direction**, which is the census's
thesis restated as a measurement: the eight doors were invisible to
this gate before the repair and would have stayed invisible after it.
All the conformance movement is in the frontier survey above.

Two intermediate gate runs are part of the record. The first was
**RED at 226,597 / 3 / 3,022** — `pass+fail` and `skip` both constant,
so exactly three cases had flipped:

- **Four stale reader citations** (`xquery-context-table`), from the line-number churn. `tools/check-context-citations.sh --fix` relocated them by content in 1.1 s. Worth recording: the guard prints an `:ACTUALLY` line beside each finding, and on **two of the four that number landed on a docstring line**, not the carrier. Relocating by `:ACTUALLY` would have produced a green on a false join.
- **Two CC-ratchet ceilings** — `EVAL-XPATH-IR` 86 → 87, `APPLY-XS-CONSTRUCTOR` 69 → 71. The ratchet counts decisions in the SOURCE form, so replacing a macro *call* (zero decisions at the call site) with a literal `IF` costs +1 even though the expansion is identical. Neither ceiling was raised; both were extracted — `EVAL-IF-EXPRESSION`, which makes the `:IF` arm match every sibling arm, and `XT:UNWRAP-BOXED-ATOMIC`, which names the typed-value + decimal unwrap **once** instead of copying it a third time. That last one is this census's finding turned into code: the defect was that this normalization had been copied to some doors and not others.

*Fix citations LAST.* The CC extraction moved `eval.lisp` again, so the
citations repaired an hour earlier went stale a second time — and the
tool correctly REFUSED to auto-relocate, because the line just written
existed in no commit.

---

# Correction — 2026-08-27, later the same day

**`fn:filter` is not an EBV door, and the repair above put it through
one.** This section reverses that decision and records how a wrong
ruling survived a green gate, a 67-cell probe table, a four-way
falsification partition and a signed-off commit.

## The ruling

F&O 3.0 §16.2.2 (`fn:filter`), **Error Conditions**, verbatim:

> "As a consequence of the function signature and the function calling
> rules, a type error occurs if the supplied function `$f` returns
> anything other than a single `xs:boolean` item; **there is no
> conversion to an effective boolean value**."

and the **Notes**, in case the first sentence left room:

> "the function `$F` is required to return a boolean; there is no
> special treatment for numeric predicate values, and no conversion to
> an effective boolean value."

The signature is `function(item()) as xs:boolean` — exactly one, no
`?`. So `filter(1 to 3, function($x){0})` is **err:XPTY0004**. It kept
three items before 2026-08-27, returned zero after the repair above,
and raises now. Three readings of one site in eight days; the spec
names and rejects the middle one.

What the sentence does NOT rule out is the rest of the function
conversion rules, and QT3 names that explicitly: `filter-006`,
described as *"Filter returns an untyped node that can be cast to
boolean"*, requires that a returned node be atomized and an
`xs:untypedAtomic` result CAST to `xs:boolean`. Only untypedAtomic is
cast — `xs:string` is not (`filter-901`, `normalize-space#1`, is
XPTY0004) — and no numeric promotion reaches `xs:boolean`.

## How the wrong ruling survived

The commit above shipped with an in-code comment saying *"no QT3 case
in fn/filter.xml distinguishes"*, and a chip repeating it. **Six do**,
and all six were already declared in
`*QT3-KNOWN-EXPECTED-ERROR-SKIPS*` at the time — `filter-901`,
`filter-902`, `filter-903`, `fn-filter-015`, `fn-filter-018`,
`fn-filter-021`, plus `array-filter-007` for the array sibling. Each
entry says, in the ledger's own words, *this case expects an error and
we return a value*.

So the census's headline table —

| set | gate result |
|---|---|
| `fn/filter.xml` | **17 pass, 0 fail** |

— was true and was not evidence. That set has **18 skips** beside its
17 passes, and six of the skips are the cases that would have settled
the question. **A ledger of declared failures is a list of things the
suite already knows are broken; a green count over the complement is
not a finding about them.** `feedback_reading_a_gate_result` already
says *QT3-pins-it ≠ gate-checks-it*; this is the same rule one level
in — *the corpus contains a case ≠ the corpus RUNS it*, and the ledger
is exactly where the difference is written down.

The cheapest available check would have found it: `grep filter
*qt3-known-expected-error-skips*`. It was never run, because the
census's expected column was treated as the authority on what the
answer should be — and that column was written by the same person
reading the same set the same way.

## What was built

The declared return type is enforced by the **function conversion
rules**, at the chokepoint that already carried the *arity* half of
the same rules:

- `xt:xsd-boolean-lexical` (`/types`) — the xs:boolean lexical space, for the cast step. Its docstring names the four other XPath-side readers of that space found while looking for it, and says why they were not unified here.
- `fn:function-result-as-boolean` (`/fn`) — atomize, require exactly one item, cast untypedAtomic, accept xs:boolean, XPTY0004 otherwise.
- `coerce-to-xpath-function` gains an `expected-return` parameter. **Enumerated, not assumed**: exactly TWO functions in this engine declare an `xs:boolean` function-return — `fn:filter` and `array:filter`. Every other HOF takes `as item()*` (for-each, for-each-pair, fold-left, fold-right, map:for-each) or `as xs:anyAtomicType*` (fn:sort, array:sort). The chip's "same question applies to fn:for-each-pair-style HOFs" resolves to: it does not.

The conversion is applied **per call**, not to the function's declared
type. `fn-filter-017` returns `0` from a branch that is never taken
and expects all ten items; `fn-filter-018` takes the same branch once
and expects XPTY0004. A static check fails both or neither. (The pair
that does want the static answer — `fn-filter-016/019/022` — carries
`feature="staticTyping"`, which this engine does not claim, and those
three stay in the ledger.)

## Three independent witnesses

| witness | verdict |
|---|---|
| F&O 3.0 §16.2.2 text | names EBV and rejects it |
| QT3 | 7 ledgered cases now pass: `fn/filter.xml` 17 run → **23 run, 23 pass**, skips 18 → 12; `array/filter.xml` **12 run, 12 pass, 0 skip** |
| SaxonC-HE | **15 of 15** cells agree — same errors, same values, including the never-taken-branch control. Saxon's message names the mechanism: *"used where the required type is (function(item()) as xs:boolean)"* |

## Falsification

`test-gap64-ebv-doors` grew from 48 to 56 assertions and its six
`filter` cells were **corrected, not extended** — they asserted the
EBV answer. Run against the previous commit (41bbc75, the EBV build):
**10 cells fire**, 46 pass. On this build: 56/0.

One cell had to be replaced during that run. `filter(1 to 3,
normalize-space#1)` passed on BOTH builds, because it raises XPTY0004
from `normalize-space`'s own `xs:string?` argument check firing on the
integer — nothing to do with the return type.
`COERCE-TO-XPATH-FUNCTION`'s docstring already records that exact trap
for the arity half, and it caught this one for the return half:
*a probe whose arguments are type-incompatible tests the argument
door, not the door you meant.* Replaced with
`filter(('a','b'), normalize-space#1)`, which fires on the old build
and passes on the new.

---

# Census 2 — the xs:boolean lexical space, 2026-08-27

Second run of the method, on the judgment found in passing while
settling `fn:filter` and chipped rather than drive-by-unified
(`task_f369f7d9`). It is a useful second data point because **the
chip's headline claim was wrong**, and the thing that showed it was
wrong was step 4.

## 1. The judgment, and its sentences

XSD 1.1 Part 2 §3.3.2.1 gives `xs:boolean` one lexical space: `true`,
`false`, `1`, `0` — case-**sensitively**.

F&O 3.0 §17 (Constructor functions):

> "If the value passed to a constructor is not in the lexical space of
> the datatype to be constructed ... then an dynamic error is raised
> [err:FORG0001]." — and — "The semantics of the constructor function
> `xs:TYPE(arg)` are identical to the semantics of `arg cast as
> xs:TYPE?`."

F&O 3.0 §18.2 (Casting from xs:string and xs:untypedAtomic):

> "**Whitespace normalization is applied as indicated by the whiteSpace
> facet for the datatype. The resulting whitespace-normalized string
> must be a valid lexical form for the datatype.**"

`xs:boolean` is `whiteSpace=collapse`, so `"  true "` is a valid true.
That second claim was **not in the chip** and turned out to be where
three of the five defects lived.

## 2/3. The readers — nine of them

Enumerated case-insensitively over `src/`, wrapper definitions as well
as call sites:

| reader | layer | verdict |
|---|---|---|
| `+cast-lexical-tests+` → `lex-boolean-p` | /eval | **canonical for XPath**, correct |
| `apply-xs-constructor`'s `xs:boolean` arm | /eval | **not a door** — see below |
| `xt:xsd-boolean-lexical` | /types | the shared function; **did not collapse whitespace** |
| ×5 `/sparql` rdf:literal readers | /sparql | **DOORS** — case-insensitive |
| `nav:node-xsi-nil-p` | /dom | **DOOR** — no whitespace collapse |
| `xsd:parse-xsd-boolean` | /xsd | **candidate, unconfirmed** — see §5 |
| `xt:xpath-read-value` | /types | not a copy: it *infers* a type, so `"1"` is correctly an integer |
| XSLT `xsl-yes-p` / `attribute-value-valid-p` | /xslt | not this space — XSLT's `yes-or-no` type is a **larger** space by definition |
| `form-schema`'s `("true" "yes" "y" "1" "on")` | /form-schema | not this space — deliberate application-level leniency |

## 4. Probe — 41 cells, and the chip refuted

**The chip said `apply-xs-constructor` "does NOT raise on an invalid
form — it answers `:FALSE`". It does raise.** That permissive-looking
arm stands behind a **gate**: `cast-lexical-valid-p` consults
`+cast-lexical-tests+` → `lex-boolean-p`, which enumerates the space
exactly and case-sensitively, and raises FORG0001 before the arm is
reached. The arm's `t` branch is therefore only ever reached for
`"false"` and `"0"`. All 18 cast and castable cells are correct,
including QT3's `CastAs070` and `CastAs152` by name, and including
whitespace.

*Reading an arm without the gate in front of it finds doors that are
not there.* This is the same over-count shape as census 1's
`xpath-not` — and both times the static reading was mine.

Five cells did fail, in three sites:

```
DOOR SPARQL FILTER("TRUE"^^xsd:boolean)      want 0 rows, got 1
DOOR SPARQL FILTER("True"^^xsd:boolean)      want 0 rows, got 1
DOOR xsi:nil="  true "                       want nilled, got not
DOOR xt:xsd-boolean-lexical "  true "        want :TRUE, got NIL
DOOR xsd:parse-xsd-boolean "  true "         want :TRUE, got raise
```

The SPARQL five spelled the **word** forms with `string-equal` and the
**digit** forms with `string=` — in the same `cond`. Nobody chooses
that; `string-equal` is just the reflex spelling in CL. The comment
above one of them reads "check the lex form is valid", which is a
claim the code did not keep.

## 5. What the census does NOT claim

`xsd:parse-xsd-boolean` failed only a **direct call**, and a direct
call is not a surface. Its real surface is the XSD instance validator,
which may whitespace-process upstream exactly as the XPath cast path
does — which is precisely how the `apply-xs-constructor` false
positive arose one hour earlier. It is recorded as a **candidate**,
not a defect. *A static finding is a candidate; only a probe at the
site's own surface makes it a defect* — and "its own surface" is doing
real work in that sentence.

## 6. Repair, and a layering finding

The five `/sparql` readers now call `xt:xsd-boolean-lexical`, each
keeping its own consequence for an invalid form — a type error, a NIL,
an unchanged term, or a cast error. That difference is why the shared
function returns `:true`/`:false`/`NIL` and does not raise: the
lexical space is shared, the consequence is not.

`xsd-boolean-lexical` now trims. **Trim is exactly equivalent to
collapse here**, because no valid xs:boolean lexical form contains
internal whitespace — collapsing `"tr  ue"` to `"tr ue"` and leaving
it alone both land outside the space.

**`nav:node-xsi-nil-p` and `xsd:parse-xsd-boolean` cannot adopt the
shared function**: neither `/dom` nor `/xsd` depends on `/types`.
Measured, not assumed. So:

> *A canonical door serves only the layers at or above the one it
> lives in.*

`node-xsi-nil-p` got a local trim with that recorded in its docstring,
rather than an inverted dependency for four string comparisons. If a
third below-`/types` consumer appears, the answer is to move the
function down, not to copy it a third time.

## 7. Falsification, and a one-sided oracle caught in the act

`test-gap65-boolean-lexical-space` — 52 assertions, of which the 19
cast cells exist to pin a door that is **not** there, so that nobody
"repairs" it and so that removing the gate would fire them.

Against the pre-census build (2250e70): **7 cells fire**.

Two of those seven only exist because the first draft's controls were
inert. `FILTER("FALSE"^^xsd:boolean)` **passed on the broken build**:
a FILTER over an ill-typed literal drops the row, and so does a FILTER
over a legitimate false — on the false side the correct and the broken
readings are observationally identical. Under `!`, a type error still
drops the row while a false becomes true and keeps it. Adding the
negated cells took the guard from 5 firing cells to 7.

That is `feedback_one_sided_oracle` in one test, and it also explains
why the DAWG corpus could never have caught this: it carries `"z"` and
`"yes"`, which the fallthrough already rejected, and **no case variant
at all**.

## 8. Result

Gate **GREEN 226,723 / 0 / 3,015**, from 226,673: **+52 gap65
assertions, −2 CC-ratchet entries**, nothing else in either direction.

The −2 is the repair showing up in a second instrument. Routing five
duplicated `cond`s through one function took `ATOMIZE-FOR-XPATH` 33→30
and `sparql cast` 27→25, and dropped `%RDF-PRE-COERCE-VALUE-MODE` and
`SPARQL-EBV-EXTENSION` **out of the CC>20 band entirely** — so the
ratchet stops checking them and its pass count falls. Ceilings
tightened and band-exits removed in the same commit, because a ledger
entry left standing after the thing it describes has moved is how the
`fn:filter` defect stayed hidden for eight days.

## Scoreboard, two censuses

| | census 1 (EBV) | census 2 (xs:boolean lexical) |
|---|---|---|
| sites enumerated | 12 | 9 |
| **not this judgment** | 1 (typeswitch) | 3 (XSLT `yes-or-no`, form-schema, type inference) |
| **false positives** (static finding, probes clean) | 1 (`xpath-not`, zero callers) | 1 (`apply-xs-constructor`, gated) |
| doors confirmed | 8 + 4 unrecorded | 5 |
| **unconfirmable without a surface probe** | 0 | 1 (`xsd:parse-xsd-boolean`) |

Both censuses produced a false positive from a **static reading of an
arm**, and both times it was the same mistake: an arm judged without
the control flow in front of it. The method's step 4 already catches
it. The correction to the method is in how step 3 states a candidate —
not "this arm is permissive" but "this arm is permissive **if
reached**", so that "is it reached" is the first thing step 4 asks.

---

# Review of census 2 (Fable, same day)

The census's repair contained a defect of its own, and the guard's
first draft both caused it and hid it.

## The trim was one regime imposed on five callers

`d171e8d` put a whitespace trim inside `xt:xsd-boolean-lexical`,
justified by F&O §18.2's collapse rule. That rule is real — and it is
**XPath casting's** rule. RDF 1.1 Concepts judges a typed literal
ill-typed by membership in the **raw** lexical space; a Turtle literal
has no facet-processing step. So the trim made
`"  true "^^xsd:boolean` well-typed in FILTER — a regression the
pre-census build did not have (it rejected whitespace via the
fallthrough), invisible to every corpus, introduced by the very commit
that closed the case-sensitivity doors. Measured on both builds before
fixing; the pre-census build's answer for the cast builtin
(`xsd:boolean("  true ")` → rejected) was meanwhile *wrong*, so the
same stroke had silently fixed one reader and broken four.

Repair: the door is now **pure** — the four strings, nothing else,
which is what XSD defines as the space — and each trim lives at the
caller whose regime wants it (the SPARQL cast builtin per §17.5→F&O
18.2; `xsi:nil` locally in /dom for the schema context). *The judgment
is shared; the whitespace regime is not, and a purer door serves more
regimes.*

**How the trim got in**: the gap65 draft carried door-direct cells
asserting `"  true "` → `:TRUE`, written from F&O §18.2 — one
caller's regime — and the shared function was then changed to satisfy
them. *A guard cell at the wrong surface does not merely miss defects;
it can cause one.*

## The guard's SPARQL cells were at the wrong surface

The FILTER cells used **query-text** literals — and the expression
compiler renders those as *constructor calls*
(`src/sparql/parser/main.lisp` ~2646), so they exercised the cast
door twice and the four literal readers never. The literal readers'
surface is a literal arriving **from data**, bound to `?o`. Cells
rewritten to Turtle-borne literals; against the `d171e8d` build the
five whitespace cells fire through that surface, and the fixed build
is green. *A query-text literal is not a data-borne literal, the same
way a direct call is not a surface.*

That wrong-surface probe also exposed a real, pre-existing divergence,
now chipped (`task_68ba44cf`): query-text typed literals take the cast
regime, so `FILTER("  true "^^xsd:boolean)` keeps the row where
§17.2's raw-form EBV rule drops it — and the same conflation covers
numerics. gap65 pins the current behaviour with the divergence named
in a comment, rather than pinning the spec answer red or the wrong
answer silently.

## Two guard gaps in gap64, closed

Truthy non-booleans (`function($x){1}`, `{'a'}`) raised XPTY0004
correctly and **no cell pinned it** — an implementation that EBV'd the
truthy side and erred only on falsy values would have passed every
existing cell. The FORG0001 cast-failure path
(`xs:untypedAtomic('xyz')`) was likewise correct-and-unpinned. Four
cells added; `fn:data`'s missing array flattening (which makes
`function($x){[true()]}` err where 3.1 atomization accepts) is
pre-existing and chipped (`task_82b26139`).

## The pattern across the three arcs

Each arc of this file shipped one defect that the next pass caught:
the EBV repair over-reached into `fn:filter`; the filter correction's
chip mis-stated `apply-xs-constructor`; the census repair's trim broke
the literal readers. In every case the defect was in the part written
**last** — the chip text at close, the trim added to satisfy the
day's own new cells — and the author was the only reviewer on the day.
The instruments (spec text, second implementation, the other build,
the ledgers) caught all three, but only when pointed; none fired
unprompted.

---

# The three outstanding chips — 2026-08-27

All three came out of the reviews above, and all three were probed
before being believed. Two of the three confirmed; the third confirmed
and turned out to be bigger than the chip said.

## Chip A — `xsd:parse-xsd-boolean` (census 2's *candidate*)

Census 2 recorded it unconfirmed on the grounds that *a direct call is
not a surface*. Probed at its surfaces: **all four callers of
`validate-value-against-type` pass raw text, and the validator does
not normalize either** — so `<e flag='  true '/>` against a declared
`xs:boolean` failed schema validity assessment. **Confirmed.**

The root cause was one layer up and was already labelled: XSD's
`whiteSpace` facet compiles to a **no-op validator**, correctly (the
facet never rejects, it rewrites) with a note saying the transform is
deferred and *"the practical effect is mostly on xs:string and
friends"* because *"numeric / date / etc. parsers collapse
implicitly"*.

Measured, that estimate is wrong in **both** directions:

| type | facet | parser tolerant? | verdict |
|---|---|---|---|
| `xs:string` | preserve | — | the one family where doing nothing is RIGHT |
| `xs:integer`, `xs:int` | collapse | yes (`PARSE-INTEGER` skips whitespace) | fine |
| `xs:double`, `xs:float`, `xs:date` | collapse | yes | fine |
| **`xs:boolean`** | collapse | **no** (exact `STRING=` ×4) | **rejected padded valid forms** |
| **`xs:decimal`** | collapse | **no** | **rejected padded valid forms** |

Two types, not a family — *which is why an implicit convention is
worse than a facet honoured explicitly*. `APPLY-WHITE-SPACE-FACET`
now implements the transform (preserve / replace / collapse) in
`validate-value-against-type`, the one place lexical text meets a
type. `xs:dateTime` and `xs:time` have **no** entry in
`*XS-BUILTIN-PARSERS*` and answer `:no-lexical-parser` — a separate
pre-existing gap, and `gap66` pins it as itself rather than letting it
look like a whitespace result.

## Chip B — `fn:data` and arrays

`fn:data` had no array arm: an array fell to the `(t item)` default
and came back whole. QT3 `fn/data.xml` carried the cases the whole
time — `fn-data-2` … `fn-data-7` — in a **frontier** set at 7
failures, so nothing gated looked at them.

The rule already existed one file over: `ATOMIZE-TO-SEQUENCE` flattens
arrays for `fn:sum` / `fn:avg` / `fn:min` / `fn:max`. Two atomizers,
one of which knew about arrays — and `fn:data`'s own docstring already
called itself *"the SECOND node→atomic path"*. They stay separate
(different jobs) but now agree. Maps and function items raise
`FOTY0013`, with the **array arm ordered first** because an array *is*
a function item in 3.1 and atomization gives it its own rule —
`fn-data-7` is the case that pins the ordering.

`fn/data.xml` **7 fail → 1** (the remainder is `FOTY0012` for
complex-typed nodes, a different gap).

The downstream half matters as much: the function conversion rules
must **atomize, then count**. `[true()]` is one item before
atomization and one atomic value after; `[(1,2)]` is one before and
**two** after. Counting first counted array *wrappers*, so a filter
predicate returning `[true()]` was rejected with a diagnosis that
named the wrapper.

## Chip C — SPARQL query-text typed literals

A typed literal written in a query compiled to a **constructor call**,
so it took XPath's casting rules where RDF's literal rule applies.
Now emitted as `sparql:literal`, which routes through
`ATOMIZE-FOR-XPATH` — *the function a solution BINDING goes through* —
so the same literal behaves the same way whether it is written in the
query or read from the data. Genuine `xsd:Foo(arg)` **calls** still
route to `sparql:cast`, which is correct and unchanged.

**The first attempt was wrong and the probe caught it.** Returning the
bare term fixed the whitespace divergence and created an arithmetic
one: `"1"^^xsd:integer + 1 = 2` dropped the row while the same literal
bound to `?o` computed 2. One divergence traded for another. *The test
of "takes the same doors" is a probe of BOTH forms at EVERY operator,
not just the one that motivated the change* — `gap65` now runs the two
columns side by side for exactly that reason.

**Oracle.** The gate watches SPARQL with 11 curated cases, which this
module's own `CLAUDE.md` calls thin and un-gated beyond that. So the
change was measured against the **full DAWG tree**: 69 manifests,
1202 tests. Baseline 933 pass / 269 fail; after, **identical — and
identical per manifest**, checked against a clone carrying chips A and
B but not C, so no cancelling ±1 could hide in the total. The corpus
carries no whitespace-padded literals, so it cannot see the fix; what
it can see is that nothing regressed.

## Guards

`gap65` grew to 83 assertions (the two regimes side by side, plus the
data-borne column), `gap66` is 33, `gap67` is 15. Each was run against
a clone of the build it was written to catch: **4 cells fire** for A,
**9** for B, **2** for C.

## Review of the chips (Fable, same day)

No shipped defect this time. What the review found instead: **both
repairs shipped unmeasured spec improvements**, and each deserved a
pin before someone "fixes" it back.

**A rode ahead of its own measurement.** The whiteSpace transform runs
before the pattern facet — XSD applies facets to the normalized form —
so a padded `xs:language` moved rejected→accepted while `"en US"`
still fails `:PATTERN` after collapse. Correct, silent, untested;
gap66 now pins the interaction (fires on the pre-transform build). The
builtins table was checked while suspecting the opposite defect:
`normalizedString`=replace and `token`=collapse ARE declared, and the
effective-facet walk carries collapse down the token family — the
suspected gap was not there.

**C fixed BIND too, and the BIND contrast is sharper than the FILTER
one.** BIND shares the expression pipeline, so under the old cast
rendering `BIND("x"^^xsd:integer AS ?v)` errored and left `?v`
unbound. An ill-typed literal is still a valid RDF **term**, and a
constant expression evaluates to itself — so it must BIND. Meanwhile
`BIND(xsd:integer("x"))`, a genuine failed cast, is an expression
error and stays unbound (§18.6). Same lexical form, two constructs,
opposite bindings, both correct — gap65 pins the pair, and the
ill-typed-literal cell fires on both pre-C builds.

**B held under its edges** — nodes through the atomize-then-count path
are covered by the gated `fn/filter` set, the array-before-function-item
ordering is pinned by `fn-data-7`, and the DAWG and gate sweeps hold.

Two review-pass patterns worth keeping: *when a fix changes a shared
pipeline, enumerate the OTHER constructs on that pipeline and probe
one of each* (FILTER was measured; BIND was reachable from the same
rewrite and was not); and *an unmeasured improvement is a regression
waiting for a refactor* — pin the accidental wins with the same care
as the intended ones.

---

# The temporal family joins the parser table — 2026-08-27

David's call on the open item: *"xs:dateTime/xs:time … both genuinely
need environmental context and I have seen issues related to not
having that … likely yes to built-in parsers."* Resolved — with the
environmental-context point split into its two halves, because they
land in different layers:

- The **lexical space is context-free**: a parser needs no
  environment, and the accept-anything hole closes with one.
- The **value semantics need the timezone story**: comparison under an
  implicit timezone belongs to the XPath dynamic context, and the
  validation layer's share is the `explicitTimezone` facet — a
  *presence* check on the lexical form, which needs no environment
  either. The parsers record timezone presence precisely so that
  check (and future value work) has it.

## The census first: twelve holes, not two

`gap66` had pinned dateTime/time as `:no-parser`. Probing the whole
table: **twelve** builtins answered `:no-lexical-parser` — the three
durations, dateTime/time/dateTimeStamp, all five g\* types, both
binaries, and QName. (`string`/`anyURI`/`token` passing garbage is
correct — unconstrained lexical spaces.)

## The fix, and where each piece went

The parsers existed all along in `/datetime` — **a leaf module
(deps: cl-ppcre only)**; the missing piece was the dependency edge,
the same layering story as `parse-xsd-boolean` and `node-xsi-nil-p` in
census 2. Ten strict wrappers (`error` where the core answers NIL) join
`*XS-BUILTIN-PARSERS*`; the binaries get small local checks; **QName
stays `:no-parser`, named as the one genuinely environmental member**
— its resolution needs namespace bindings a lexical parser cannot
carry (XTTE1545 already guards the attribute path).

`explicitTimezone` went from documented no-op to a three-line check on
the parsed value's timezone slot. **`xs:dateTimeStamp` is the payoff**:
it is declared as `xs:dateTime` + `explicitTimezone="required"` and
nothing else, so it needed no table entry — the ancestor walk finds
`dateTime`'s parser, and `1999-05-31T13:20:00` (no zone) now validates
as dateTime and fails as dateTimeStamp on `:EXPLICIT-TIMEZONE`. The
type exists *because* of the facet.

## What the probe found in the cores

Wiring validation to the `/datetime` parsers exposed leniencies the
XPath cast path had been gated away from
(`+cast-lexical-tests+` covers yMD/dTD — but has **no entry for plain
`duration` or the g\* types**, so those casts took the lenient cores
too):

| input | old core behaviour |
|---|---|
| `P1Yxyz` as duration | **one year, tail ignored** — neither loop required reaching the end (every g\* parser checks `(= p2 end)`; this one didn't) |
| `P`, `PT` | zero-component duration accepted |
| `P1M1Y` | out-of-order/repeated designators accepted |
| `PT1.5H` | fraction truncated onto hours (legal only on seconds) |
| `P1DT2H` as yearMonthDuration | **CHANGE-CLASSed general parse — a yMD carrying days and hours**, a mislabeled value, not just a lenient parse |
| `P1Y` as dayTimeDuration | same, carrying years |
| `199`, `02004` as gYear | no 4-digit minimum, no leading-zero rule |
| `1999-5`, `--5-31`, `---031` | no digit-width checks |

All tightened **in the core** — the door-discipline answer, one strict
source serving cast, validation, and the typed reader alike, rather
than growing `/xsd`-side near-copies of the `/eval` gates. The derived
durations' restriction is applied to the **string** (`P0D` is invalid
yMD even though its value is zero — XSD restricts the form).

## Measured

- 76-cell `gap66`, **41 firing** on the pre-change build (landed main, 9378abd).
- The cast side inherits: `xs:duration("P")` and `xs:gYear("199")` now raise FORG0001, `castable as` answers false.
- **QT3 `prod/CastExpr.xml`: 303 → 290 failures** (−13, same run count) — the strict cores convert real frontier cases; `CastableExpr` steady at 3.

## The ratchet caught the strictness pass, and the fix found two more forms

The first gate run came back RED on `crap-cc-ratchet`:
**`PARSE-DURATION` entered the CC>20 band at 35** — my strict rewrite
had added its checks as inline decision points. The session's
precedent is extract, not accept, and the function was asking for it:
the two loops are the same ordered-designator machine with different
tables. `%PARSE-DURATION-FIELDS` now runs one section (Y/M/D or
H/M/S); order, at-most-once, fraction placement and end-anchoring live
there once; `parse-duration` owns the sign, the P, the T boundary and
the two shape rules the sections cannot see.

Writing the helper surfaced two more accepted-today forms:
`PARSE-INT-AT` consumes a leading sign, so **`P-1Y` parsed as
minus-one years** and `P+1Y` passed too — XSD's only sign is the
leading one. Components now must start with a digit. Both pinned,
both firing on the pre-change build (44 of 79 cells now fire), and
the two rejections converted two more `CastExpr` frontier cases:
**303 → 288** total.

The same gate run also showed `xslt30-ceilings` 714 → **716** — two
gated XSLT cases converted by the strictness, inside the gate, in the
right direction.

---

# The composition matrix — 2026-08-27

The censuses in this file found five defects and **every one was an
EDGE defect**: two paths into one shared judgment, disagreeing. Leak
and starvation are both *within-table* obligations, so every guard we
own is structurally blind to that shape — which is why
`fn/filter.xml 17/17` and "the gate could not see it" kept recurring.

`test/composition-matrix.lisp` is the prototype instrument for the
third obligation.

## DIVERGENCE, and why it is checkable before anything runs

A shared judgment node has an implementation regime (does it collapse
whitespace? is it case-sensitive?). Each in-edge declares the regime
*its* spec demands, and what the caller does before delegating:

```
effective(edge) = preprocess(edge) ∘ regime(node)
OBLIGATION:      effective(edge) ≡ declared(edge)
```

When two edges demand different regimes and neither preprocesses, **no
single implementation satisfies both** — a contradiction in the
*declaration*, visible with no engine, no corpus and no oracle.

## Three legs, and the run that showed the third was missing

| check | question | catches |
|---|---|---|
| `check-composition` | is the declaration self-consistent? | two edges demanding incompatible regimes of one node |
| `check-node-regime` | does the code have the regime it declares? | declaration-vs-implementation **drift** |
| generated cells | does each path behave as declared? | leak and starvation, per edge |

The middle one was added *after* the first run against the `d171e8d`
clone, which passed the static check while the engine was wrong —
because the static check compares the declaration against **itself**.
The cells caught the drift indirectly; nothing named it at its source
until this leg existed.

## Kill floor

The house rule is that an instrument must rediscover a known defect
before its novel findings are trusted. Re-declaring the node with
`d171e8d`'s regime, the static check answers:

```
+ kill floor: the d171e8d regime is REFUSED statically
  (SPARQL-LITERAL on :whitespace — declared :RAW, effective :COLLAPSE)
+ kill floor converse: the shipped declaration is clean
```

The converse matters as much: a check that fires on everything has
found nothing.

## Generated cells against the build they indict

84 cells over 6 edges. On the current build, 0 failing. On the
`d171e8d` clone, **9** — and in *both directions at once*:

```
x xsd-boolean-lexical: DECLARATION DRIFT — declared :RAW, implementation is :COLLAPSE
x sparql-literal/true+ws:   want :OUTSIDE got :TRUE     ← LEAK
x sparql-literal/1+ws:      want :OUTSIDE got :TRUE
x xsd-validation/true+ws:   want :TRUE    got :OUTSIDE  ← STARVATION
x xsd-validation/1+ws:      want :TRUE    got :OUTSIDE
```

Two separate defects — the trim regression and the missing whiteSpace
facet — each of which cost an arc to find by hand, recovered from one
generated cell set. **The cells are derived from the declaration, not
written from belief**, which is the point: hand-written cells encode
the author's model of the composition, and in these arcs that model
was wrong twice and once *caused* the defect.

## Honest limits

- **One judgment, six edges.** Whether the edge vocabulary
  (`:whitespace`, `:case`, `:preprocess`, `:refusal`) generalises past
  lexical spaces is untested. Atomization and EBV are the obvious next
  nodes and would exercise a different axis.
- **Combinatorics are unaddressed.** 84 cells for one node is fine;
  a general DAG walk is not, and the pruning rule (only paths where
  two or more nodes constrain the same value) is designed but unbuilt.
- **Oracle coverage is uneven.** Saxon can arbitrate the XPath edges;
  nothing arbitrates the SPARQL ones, so those expectations are frozen
  from spec text — a weaker warrant, and the ledger should say so
  rather than blending them.
- **Two-valued surfaces score WEAK, not PASS.** `xsi:nil` cannot
  distinguish "false" from "outside", so 10 cells confirm only that
  the path did not answer true. Counted and reported, not hidden.

## Sharpening it: the algebra, and what the lossy edges were hiding

### The meet theorem

Composition of regimes is JOIN in a lattice ordered by how much they
normalise (`raw ⊑ replace ⊑ collapse`). Solving `ρ̂_e ⊔ ν = ρ_e` across
all in-edges collapses to one inequality:

```
ν  ⊑  ⋀_{e ∈ in(J)} ρ_e
```

**The shared node's regime must be at most the meet of its edges'
regimes** — "a purer door serves more regimes", computable before the
door is written. Corollary: the edges permitted to delegate *without*
preprocessing are exactly those sitting AT the meet.

Verified against the shipped declaration: `⋀ρ_e = :raw`, `ν = :raw`,
**tight**; the sole raw-delegating edge (`sparql-literal`) sits exactly
at the meet; `d171e8d`'s `ν = :collapse` violates it. The check now
reports meet-first — one finding that names the repair — with the
per-edge squares as secondary evidence.

### Lattice membership is a PRECONDITION, not an assumption

whiteSpace happens to be a chain. Regimes that *conflict* rather than
order (NFC vs NFD) have no join; the semilattice breaks and the word
problem in the free monoid on transformations is undecidable in
general. So `regime-lattice-ok-p` runs first and **refuses** rather
than computing a meaningless meet: with no meet the question is not
unanswered, it is ill-posed. That is the closed-set discipline the
whole instrument rests on — it is decidable exactly to the extent the
regime algebra is closed and finite.

### Where the obligations live — why there are four legs

| leg | quantifies over | needs |
|---|---|---|
| `check-composition` | the **model** `(ν, {ρ̂_e}, {ρ_e})` | nothing — no engine, no corpus |
| `check-node-regime` | model **vs code** | one probe per node |
| `check-observability` | the model's **observation maps** | nothing |
| generated cells | code **vs spec**, per edge | the cells |

The static legs prove things about a *model*; DRIFT is the obligation
that the model is faithful to the code. Without it the static check
happily proves a fiction consistent — which is exactly what it did on
the `d171e8d` clone before that leg existed.

### The lossy edges were diagnostic

An edge's observation map has a kernel. `xsi:nil` cannot tell *false*
from *outside*; a SPARQL `FILTER` cannot tell *false* from a *type
error*, since both drop the row. That is not automatically a weakness
— it can mean the edge genuinely does not care. The question that
makes it diagnostic is: **does a context exist that separates them,
and do we implement it?**

- `FILTER` → `!(·)` re-splits false from error. Separator **implemented**; the probes use it, and the cells are exact. (This is the one-sided-oracle finding from the boolean census, discharged rather than restated.)
- `xsi:nil` → XSD declares the attribute `type="xs:boolean"`, so schema validity *should* separate them. Measured against a nillable `xs:string` element — content chosen so empty is legal and only the attribute's own type can object:

```
xsi:nil="true"     -> valid     (correct)
xsi:nil="garbage"  -> valid     WRONG — cvc-attribute
xsi:nil="TRUE"     -> valid     WRONG — xs:boolean is case-sensitive
xsi:nil=""         -> valid     WRONG
CONTROL xsi:type='bogus' -> correctly errors
```

The separator exists **in the spec and not in the engine** — so this
was first recorded as a *missing edge* and chipped.

### …and then the classification was wrong, which is the sharper lesson

Asked whether the fix was still needed, the answer came out **no, not
as chipped**, on two measurements:

**Nothing exercises it.** Every `xsi:nil` in every corpus in this tree
is already valid — `true` (33), `false` (14), `1` (2), `0` (1), plus
AVTs. Zero invalid ones. Closing the gap converts no conformance
failures and would ship a new strictness *with no oracle* — which is
precisely how the trim regression landed one commit earlier.

**The edge is INDIFFERENT, not blind.** Enumerating the accessor's
consumers settles it: `nav:annotation-typed-value`,
`nav:%kind-test-type-ok-p`, `xe:check-item-type` and `fn:nilled` all
take the **boolean and nothing else**. So a value the accessor calls
not-nilled behaves identically whether it is `false` or `garbage`; a
defect moving something *within* that set has no observable
consequence on this path, and one moving something *into* true is
caught by the truthy cells. Closing the validity gap would not make
this edge any less two-valued, because **validity is a different
edge**.

So `:separator-status` is now `:indifferent` — a *checked* claim
(consumers enumerated) rather than the absence of one — and
`*known-blind-spots*` is empty. The emptying is the finding.

### …and then it was smoothed anyway, and the smoothing found a defect

The verdict above weighed conformance movement and oracle
availability. David's correction: it left out the **recurring
attention cost**. A rough edge that is harmless still costs something
every time someone trips over it, and re-deriving *"this is fine"* is
a tax that documentation only partly pays — the doc has to be found
first. *Rough edges don't have to be dysfunctional to be worth
smoothing; the question is only whether smoothing breaks something.*

Risk, measured rather than argued: **nothing anywhere carries an
invalid `xsi:nil`** (every instance in every corpus and in production
data is `true`/`false`/`1`/`0`), no AVT forms reach a validated
instance, and the `xsi:` namespace already has a *standing exemption*
at the "must be declared" check — correct for declaredness, and it was
silently exempting these attributes from their TYPES too. So the fix
is narrow and nothing currently-passing can break.

**And the harmlessness argument turned out to be locally true and
globally wrong.** Reading the value through
`validate-value-against-type` closed a defect the argument had missed,
because the argument was about ONE edge and the defect lived BETWEEN
two: the validator tested `(member nil-value '("true" "1"))` on the
**raw** string, while `nav:node-xsi-nil-p` — the accessor every XPath
consumer reads — trims. Measured:

```
value          accessor    validator
"  true  "     nilled      NOT nilled     <-- DISAGREE
" 1 "          nilled      NOT nilled     <-- DISAGREE
```

Two doors on one attribute, disagreeing — the exact shape the
composition matrix exists to refuse, introduced by the accessor trim
three commits earlier and invisible to every corpus. Both closed in
one stroke: the value is validated, and collapsed before the
membership test so the doors agree.

The matrix gained an edge for it (`:xsi-nil-validity`), which is
**exact** where the accessor is two-valued — it tells `false` (valid,
not nilled) from `garbage` (invalid). Seven edges, 98 cells; six fire
on the pre-fix build.

*The harmlessness of an edge is a claim about that edge. It says
nothing about the edges it shares an attribute with — and "this is
fine" is exactly the belief that stops you looking.*

*A lossy edge is a question about the engine — and here the answer was
"the engine is right not to care." The formalism earned its keep by
making that answer checkable, not by making every loss a defect.*

### The cost of smoothing, paid explicitly

`VALIDATE-INSTANCE` went 207 → 210. Extracting `XSI-NIL-EFFECTIVE` to
top level took back two of the three; the residual **+1** is the
`when` that reports a new class of violation, and there is no way to
report a new violation class without a branch at the reporting site.
Two ways to satisfy the walker were available and both rejected:
restructuring a 207-CC function I do not fully understand, for one
point, on a change whose whole justification is *tidiness*; and
spelling the branch as `(map nil …)` so the rule table stops counting
it — which the CRAP doc forecloses by saying the rule table **is** the
metric.

So the ceiling moved, by the sanctioned route. The ledger's first line
says *"GENERATED — do not edit numbers upward by hand"*, and
`crap:emit-cc-ceilings` wants to run *"where the gate runs — after a
full RUN-ALL"*. Done in one image, and the diff is worth reading:

```
provenance   2026-08-25 8d86617 files-read 219  →  2026-08-27 66a0f9c files-read 221
VALIDATE-INSTANCE          207 → 208     ← the deliberate raise
CHECK-ITEM-TYPE             55 → 47      ┐
RUN-STREAM-QUERY            41 → 40      │ four TIGHTENINGS the ratchet
KIND-TEST-TYPE-MATCHES-P    23 → 22      │ had been asking for all session
CAST-VALUE                  22 → 21      ┘
COMPILE-NODE-TEST           removed (left the band)
```

Every movement but one is a tightening, `files-read` went **up** (221
vs 219, so the staleness guard did not fire), and the one raise is
visible in a diff with its measurement attached. *A ratchet's job is
not to make growth impossible — it is to make growth impossible to do
quietly.*

---

# The temporal lexical spaces — the method as a skill, run once — 2026-08-27

The first exercise of `.claude/skills/judgment-census` against its first
target, `docs/census-targets/temporal-lexical-spaces.md`. Two
deliverables: the census, and an account of where the skill was
insufficient.

## Result

Gate **227,959 / 0 / 3,014** (base 226,968 / 0 / 3,014). The +991 is
the new suite and nothing else: both gates were run to completion and
diffed PER SUITE — 82 suites before, 83 after, **every pre-existing
suite bit-identical**. QT3 `prod/CastExpr.xml` **288 → 157 failures**,
run and skip constant. `crap-cc-ratchet` 100/0, no ceiling moved.

## What the census found that the target did not

The target's central claim was that "both doors are lenient TOGETHER,
so one core fix serves both". True for the seven types that delegate to
`/datetime`. False for `xs:date`, which had its own parser in `/xsd` —
and the divergence leg measured the two doors disagreeing in **both
directions on the same string**:

```
2003-02-29             cast REFUSES     validation ACCEPTS
2002-02-15T08:12:12    cast REFUSES     validation ACCEPTS
2004-8-01              cast ACCEPTS     validation REFUSES
2002-002-15            cast ACCEPTS     validation REFUSES
```

February 29th of a non-leap year passed schema validity assessment, and
so did an entire `xs:dateTime` presented as a date. The target had
filed the two date representations under *Expected friction*, as a seam
to "decide about deliberately". It was not a seam. It was a live
two-door divergence, and no within-door guard we owned could see it.

*A deferral note is a claim about blast radius. This one said "separate,
deliberate change" and meant "two judgments, disagreeing, untested".*

## Where the leniency actually lived

Six root causes in the cores, not the twelve symptoms the target listed:

1. `parse-int-at` **consumed a leading sign** — the same defect
   `%parse-duration-fields` was written to close on the duration side
   (`P-1Y` = minus one year), still live in every date/time component.
2. `parse-int-at` had **no width constraint**.
3. `parse-timezone` had **no range check at all**.
4. `parse-fractional-seconds` **accepted a dot with no digits** — one
   root cause serving both `PT30.S` and `11:11:11.`.
5. `parse-time-value` **discarded the timezone end position** — a
   single `(declare (ignore p4))`, the exact trailing-content defect
   fixed in `parse-date` on 2026-08-20 and never carried across.
6. **Range enforcement lived in `defstruct` slot types**, so it
   SIGNALLED instead of refusing and was silently absent wherever a
   slot was loose. `seconds :type number` is why `21:01:60` leaked
   while `25:99:00` was caught.

(6) is the one worth keeping: *a judgment implemented as a value-space
type declaration is not implemented at the door.* The repair moves it
to the door rather than tightening the slot — which also avoids the
image restart a defstruct slot change costs.

## The instrument

Cells **mined at run time** from the QT3 corpus (233 simple
`xs:T("lex")` cases), expectations **derived** from the spec's own
published equivalent regular expressions, and the two oracles —
spec-derived and gated-corpus — **cross-checked against each other**,
0 disagreements over 210 cells on both builds.

Kill floor: **96 firings on the 1a4adb0 clone**, engine pinned,
84 cast leaks + 12 divergences, 0 starvations.

## Three things the run got wrong before it got them right

**A part of the fix was INERT and the partition falsification said so.**
`no-fraction-rule` fired zero. The rule was live and the corpus knew
about it — but the miner filtered cells by the `K*-SeqExprCast` name
families, and `xs:duration('PT30.S')` is `CastAs690`. Widened to select
by SHAPE; cells 210 → 233; the variant now fires. *Filter by what you
can interpret, never by a naming convention.*

**The partition was incomplete.** Seven variants left 28 kill-floor
cells unexplained: three more rules were hiding inside what I had
called single parts. *An unexplained kill-floor cell is a part you did
not know you wrote.* Twelve variants later, 88 of 91 cells are
attributable to a named part or named two-part combination; the last
three are attributable only to the primitive substitution as such.

**The boundary probe caught a live bug in the fix.** 45 of 46: `+10:60`
still accepted, because the `minuteFrag` `[0-5] digit` bound was
dropped during a refactor while every `hh > 14` case stayed correctly
refused. *The hour bound and the minute bound are two rules, and a
probe that only varies the hour cannot tell you that.*

## And one prediction that was simply wrong

The target predicted a tz-range fix would convert nine gated FODT0003
cases and strand their ledger entries. Measured: all five affected sets
**bit-identical** before and after. Those entries are about a duration
ARGUMENT to `adjust-*-to-timezone` being outside ±PT14H — a different
door from a lexical zone in a literal. Making the prediction was cheap
and refuting it was cheap. *Retiring a declaration on the strength of a
prediction is what would have cost something.*

## The ratchet did not fire, and that is the finding

The target expected CC friction and prescribed the remedy: design the
`%parse-clock-fields` extraction before the walker forces it. Done —
six helpers factored out before a single strictness check was written —
and the ratchet came back 100/0 with no ceiling moved. The precedent
from the previous pass was *extraction forced BY a refusal*. The
sharper form: **a strictness pass IS a factoring pass, and the CC
refusal is only what happens when you notice second.**

## Second pass — the two edges the first pass assumed

The self-assessment's sharpest point was that the run had enumerated
five edges and probed three. Probing the other two, cold:

**`sparql-literal` is clean, and it makes the meet TIGHT.** It
delegates with no preprocessing at all; its one disagreement with the
cast door (`"  1999-05-31  "`) is correct, because an RDF literal is
not whitespace-collapsed. Counting it and the typed reader (`:trim`),
`⋀ρ_e = :raw = ν` — so the first pass's "ν sits strictly below the
meet" was wrong, and the corollary is satisfied exactly: the sole
raw-delegating edge sits AT the meet.

**`typed-reader` had a live defect the census had just pronounced the
build clean of.** Its duration arms were

```lisp
(values (dt:parse-duration s) (duration-type-from-string s))
```

— value from the parser, type from an independent string-shape guess,
no check that the two agree. Outside the lexical space the parser
returns NIL and the guess returns a duration keyword regardless, so
`#$PT30.S` was **a NIL wearing a duration's name**. Two forks down in
the same function, `read-xpath-date-or-datetime` had always guarded
its parse. *The asymmetry lived inside one inference function, between
two arms that look alike* — the same shape as the two `xs:date` doors,
one scale smaller. Pre-existing since 4e2419e; widened here, because
every form the parser newly refuses is a form that arm newly
mislabelled.

Both new legs falsified: `no-reader-guard` fires 13 times on the
reader leg and nothing else, `break-sparql-door` 27 times on the
sparql leg and nothing else. Against the 1a4adb0 clone the extended
census fires **108** (84 cast + 12 divergence + **12 reader**) — so
the reader leg was never inert, only never run. The sparql leg fires
zero there, because that door was lenient in lockstep with the cast
door; it is a standing divergence guard, and the broken-door variant
is what shows it can fire at all.

*An edge you enumerate but do not probe is an edge you assumed. The
first pass's own report said those two "inherit the fix through the
shared cores" — which is the identical assumption the whole method
exists to distrust, made about the method's own coverage.*

## Third pass — Saxon, and what it is actually for

David's correction: *a reference implementation is the oracle for
adversarial testing beyond the corpus; agreement is strong evidence of
correctness, disagreement should motivate a strong investigation.*

The first pass had ranked Saxon top in the target and then talked
itself out of using it, on the argument that the derived and corpus
oracles were independent and agreed 210/210. That is true of the
**mined** cells and says nothing about the 139 beyond them — the
must-accept table and the generated boundary forms, whose only warrant
was this project's own transcription of the spec. One voter, and the
one most likely to encode the author's model: the mined-not-invented
failure reappearing one level up, in the EXPECTATIONS rather than the
values.

Asked, Saxon agreed on 130 of 139 and disagreed on 9 — all one rule.
It accepts a `+14:01` timezone, which `timezoneFrag` does not admit:

```
[63] timezoneFrag ::= 'Z' | ('+'|'-') (('0' digit | '1' [0-3]) ':' minuteFrag | '14:00')
```

**The leg that settled it was not the spec quote.** Both editions state
the rule, but a spec argument against a battle-tested implementation is
just one reading against another. The decisive measurement was internal
consistency:

```
xs:date('1999-12-01+14:01')                    -> 1999-12-01+14:01
adjust-date-to-timezone(<that date's zone>)    -> ERROR Timezone out of range (-14:00 to +14:00)
timezone-from-date(xs:date('...+14:01'))       -> PT14H1M
CONTROL +15:00 / +20:00 / +99:00 / +10:60      -> correctly refused
CONTROL '!!garbage!!'                          -> correctly refused
```

Saxon manufactures a timezone value its own `adjust-*-to-timezone`
refuses as out of range — **two doors on one rule, disagreeing, in the
reference implementation**, which is the exact shape this whole arc has
been chasing. The controls establish that Saxon does enforce the hour
and minute bounds and that the probe works; what it misses is the
narrow clause that makes 14 special.

The corpus is silent here: every timezone in every QT3 case is `±14:00`
or smaller, so the boundary was never tested rather than settled
against us. That silence is both why Saxon was needed and why Saxon
alone would not have been enough.

Landed as a standing leg over the beyond-corpus cells, with the nine
cells DECLARED and argued, on a double ratchet — an undeclared
divergence fails, and a declared one that stops diverging fails too.
Both directions falsified. And an unavailable SaxonC reports the cells
as UNARBITRATED rather than passing, because a silent skip reads
exactly like agreement.

*The oracle you can skip because two others agree is the oracle for the
cells those two do not cover.*
