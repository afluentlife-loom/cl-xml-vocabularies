# Census target: the context item is absent (err:XPDY0002)

Consumed by `.claude/skills/judgment-census`. Written 2026-08-31 from
the qt3-gap-anchors join (`qt3-gap-anchors:emit`, a tracked doc until 2026-10-02) §2, which lists XPDY0002 as the
second-largest declared missing-refusal bucket (21 cases) across
**31 raise sections in three specs**.

> **Target-vs-measurement note.** Phase 0 was executed BEFORE this
> file was finalised, so the declarations below are measured, not
> predicted. Where a later phase refutes one, correct it *in its own
> section* rather than silently — see the skill's "the target is
> DATA" rule.

## Judgment

**One decision: is the context item present?** XPath 3.1 §2.1.2
makes the focus a component of the dynamic context that can be
*absent* — a third state, distinct both from "a value" and from "the
empty sequence" — and every expression that reads it must refuse when
it is absent.

## Spec quotes (verbatim, extracted from `specs/xpath-rec31.xhtml`
## and `specs/xquery-rec31.xml`, never from memory)

**The general rule — XPath 3.1 / XQuery 3.1 §2.1.2 Dynamic Context:**

> If evaluation of an expression relies on some part of the dynamic
> context that is absent, a dynamic error is raised [err:XPDY0002].

**The context item expression — §3.1.4 (and §3.1.3, identically):**

> If the context item is absent, a context item expression raises a
> dynamic error [err:XPDY0002].

**The function-body rule — XPath 3.1 §3.1.5.1 Evaluating Static and
Dynamic Function Calls:**

> The dynamic context for this evaluation is obtained by taking the
> dynamic context of the InlineFunctionExpr that contains the
> FunctionBody, and making the following changes: **The focus
> (context item, context position, and context size) is absent.**

**Instance Of — §3.14.1 (XQuery §3.18.1):**

> If the context item is absent, a dynamic error is raised
> [err:XPDY0002].

**XQuery-only, §3.1.2 Variable References and §4.16 Variable
Declaration** — a *different* absence (an unbound external variable),
sharing the code:

> A reference to a variable that was declared external, but was not
> bound to a value by the external environment, raises a dynamic
> error [err:XPDY0002].

### The negative quote that closes the domain — §3.3.2 Steps

> If the context item is a node, an axis step returns a sequence of
> zero or more nodes; otherwise, a type error is raised
> [err:XPTY0020].

**§3.3.2 never mentions absence.** This matters more than any of the
positive quotes: **13 of the 21 corpus cases are bare axis steps**,
and there is no per-section sentence to anchor them to. Their only
normative source is §2.1.2's general rule. The gap-anchors §2 table
therefore has *no row* for the largest slice of its own bucket — the
table lists sections that MENTION the code, and the section that
governs 13 cases mentions it once, generically, at §2.1.2.

*That is the general rule that predicts the special cases:* §3.1.4,
§3.14.1 and the twenty-one F&O function sections are all §2.1.2
applied to one particular reader of the focus. The engine needs ONE
guard at the point where the focus is read, not twenty-three.

## Domain + closure argument

The domain is the three-valued state of the focus slot:

| state | meaning | correct behaviour |
|---|---|---|
| an item | present | evaluate |
| absent | no focus in this dynamic context | **XPDY0002** |
| *(the empty sequence)* | **not in the domain** | — |

**Closure argument.** XPath 3.1 §2.1.2 defines the context item as
"the item currently being processed" — singular. The empty sequence
is *not* a possible context item value: a focus is either one item or
absent. So the slot is a two-state domain plus a value, and the
enumeration is complete by the data model's own definition rather
than by inspection. Nothing else can be in the slot.

Because the empty sequence is not in the domain, NIL in the slot is
an unambiguous encoding of absence — which is what makes the defect a
**missing check**, not a missing representation. (This sentence
originally claimed the opposite; see "What this target got WRONG".)

## Edges

| # | edge (surface) | how the value arrives | reads | current refusal | correct refusal |
|---|---|---|---|---|---|
| A | **bare axis step / relative path** (`person`, `child::element`, `element()`, `_`) | `eval-path`'s relative branch | `environment-context-item` | none — empty node set | XPDY0002 (§2.1.2) |
| B | **context item expression `.`** (incl. `./foo`, `fn:string(.)`) | `eval-path`'s `(:context-item)` branch | `environment-context-item` | none — NIL | XPDY0002 (§3.1.4) |
| C | **inline / anonymous function body** | `invoke-function-item` | the *enclosing* focus | none — outer focus leaks in | XPDY0002 (§3.1.5.1) |
| D | **absolute path `/foo`** | `eval-path`'s `(:root :node)` branch | `environment-context-item` | none — empty | XPDY0002 (§2.1.2) |
| E | **zero-arity `fn:` builtins** (`fn:string()`, `fn:position()`) | `focus-item-required` → `ensure-focus` | `xpath-runtime-context-item` | **XPDY0002 — correct** | XPDY0002 |
| F | **XSLT `xsl:context-item use="absent"`** | `resolve-context-item-checks` | the `:absent` sentinel | **XPDY0002 — correct** | XPDY0002 |
| G | **XQuery external variable, unbound** | variable reference | variable bindings | *unmeasured* | XPDY0002 (§3.1.2/§4.16) |

Edge G is a **different absence sharing one code** and is out of
scope for the focus judgment; it is listed so the bucket's 21 cases
are fully accounted for, and none of them exercise it.

## What this target got WRONG (corrected on measurement, 2026-08-31)

Per the skill's "the target is DATA" rule, the refutation is recorded
here rather than silently patched.

1. **"Only one representation can express absence."** False, and the
   closure argument is what refutes it: the empty sequence is not a
   possible context item, so **NIL is a *sound* encoding of absence**.
   The defect is not an inexpressible state — it is a sound encoding
   that nothing ever checked. The XPTY0004 arc's "two-protocol split"
   analogy is therefore only half right: two encodings, both
   expressive, one unenforced.
2. **"Repair belongs in the representation."** Narrower than that:
   measured by encapsulating `resolve-context-item-checks` and
   counting calls, **every** edge routes through that one function
   exactly (`.`=1, `(.)`=1, `. instance of xs:integer`=1, `person`=1,
   `/foo`=1, `let…return .`=1, `fn:string(.)`=1, `some…satisfies .`=2,
   `for…return .`=2). One node, not a representation migration.
3. **"31 raise sections."** That is the count of sections that
   *mention* the code. The governing rule for 13 of 21 cases —
   §3.3.2 Steps — does not mention it at all (see below).

## The finding, stated as the meet theorem

**Absence is encoded TWICE in this engine, and only one of the two
encodings is ever checked.**

- `xpath-runtime-context-item` uses the `+absent+` sentinel
  (`:absent`), which `focus-present-p` / `ensure-focus` read
  correctly. This is why edge E already refuses — measured, all six
  of `fn:position() fn:last() fn:string() fn:namespace-uri()
  fn:root() fn:number()` raise XPDY0002 with no focus.
- `environment-context-item` uses **NIL**, which is
  indistinguishable from "no nodes". `eval-path` reads it through
  three branches that each say `(when ctx (setf nodes (list ctx)))`
  — so absence silently becomes the empty result at edges A, B and D.

The meet is **`resolve-context-item-checks`** — already the single
unwrap point for the environment slot, already enumerating the other
absent-ish states (`:absent`, `:required-context-item-absent`), and
measured to be on every edge's path. Repair is one clause there, not
twenty-three per-reader guards and not a representation migration.

Edge C does not pass through it and needs its own repair in
`invoke-inline-function`, where `call-env` is the *captured closure
environment* — which is precisely why the enclosing focus survives.

## Cell sources (mined, not invented)

The 21 declared cases in `*qt3-known-expected-error-skips*`, read from
the corpus at `test/qt3tests/`, plus positive controls (below).
**Named payoff cells that MUST be in any generated set** —
`XPDY0002_01` (edge B, the bare `.`), `K2-NameTest-83` (edge A),
`inline-fn-005` and `context-item-1` (edge C). If a mined set does not
contain all four, the miner is broken; refuse rather than report a
count.

Note `K2-ForExprWithout-45` is an `any-of` (`1` **or** XPDY0002) — it
passes either way and is inert as evidence.

## Oracles, per edge, with warrant

- **Edges A, B, C, D** — Saxon HE 12.9 (`Saxon-HE-main/12/Java/`,
  `JAVA_HOME=/opt/homebrew/opt/openjdk`; the system `java` shim is
  broken and reports no runtime). **Measured 2026-08-31: 18/18
  agreement** with the corpus, every one `XPDY0002 The context item is
  absent`. For the two edge-C cases Saxon additionally emits
  `SXWN9027 Evaluation will always fail: there is no context item`,
  which is a second, *static* confirmation that the function body's
  focus is absent. Strongest available warrant: two independent
  implementations plus the corpus.
- **Edge E** — already gated green; corpus arbitrates.
- **Edge F** — gated (`context-item-017`); corpus arbitrates.
- **Edge G** — **unarbitrated, and unprobed.** Say so; do not report
  it as passing.

## Beyond-corpus cells (Saxon-arbitrated, 2026-08-31)

The corpus names 21; the meet's call-count probe surfaced five more
surfaces reaching the same node, plus the absolute-path edge. All
measured on `00dcc2e` and all arbitrated by Saxon HE 12.9:

| cell | engine (00dcc2e) | Saxon | spec |
|---|---|---|---|
| `(.)` | `NIL` | XPDY0002 | §3.1.3 |
| `. instance of xs:integer` | `:FALSE` | XPDY0002 | §3.14.1 |
| `let $a := 1 return .` | `NIL` | XPDY0002 | §3.1.4 |
| `for $x in (1,2) return .` | `NIL` | XPDY0002 | §3.1.4 |
| `some $x in (1,2) satisfies . = 1` | `:FALSE` | XPDY0002 | §3.1.4 |
| `/foo` | `NIL` | XPDY0002 | §2.1.2 |
| `(1 to 4) ! (function(){ fn:position() }())` | `(1 2 3 4)` | XPDY0002 | §3.1.5.1 |

**Oracle totals: 25/25 refusal cells agree, 4/4 positive controls
agree. Zero disagreements, so no divergence to declare.**

The `. instance of xs:integer` row is worth its own note: it answers
`:FALSE`, not the empty sequence. That is a *wrong answer*, not a
missing refusal — the same class as the XPTY0004 arc's
`(1)[fn:has-children()]`, and invisible to any test asserting a
boolean.

## Positive controls (the polarity check)

All 21 mined cells expect a refusal, so an engine that refused
*every* path expression would score 21/21. A positive companion table
is mandatory:

| control | must answer | why |
|---|---|---|
| `.` with context item `42` | `42` | edge B, focus present |
| `fn:position()` with item `42` | `1` | edge E, focus present |
| `child::foo` with item `42` | **XPTY0020**, not XPDY0002 | separates *absent* from *not a node* |
| `1 ! fn:string-length()` | `1` | the XPTY0004 arc's regression cell — a focus supplied by `!` |
| `for $x in (1,2) return $x` | `(1 2)` | a `for` whose sequence needs no focus must not refuse |
| `$v/foo` where `$v` is bound | evaluates | `eval-path`'s non-axis seed branch must stay focus-free |

The third row is the one that matters: XPTY0020 is the sibling
judgment on the same slot, and it is **already correct** (measured:
`child::foo` with item 42 raises `[XPTY0020] context item for axis
step is not a node`). A repair that turns absent-focus into XPTY0020,
or not-a-node into XPDY0002, is a regression the mined cells cannot
see.

## Kill floor

The instrument must rediscover, on `00dcc2e`:

1. `.` with no focus answers `NIL` instead of raising (edge B).
2. `person` with no focus answers `NIL` instead of raising (edge A).
3. `(1 to 4) ! (function(){ . }())` answers `(1 2 3 4)` instead of
   raising (edge C) — and `(1 to 4) ! (function(){ fn:position() }())`
   answers `(1 2 3 4)`, which proves the leak is the whole focus
   triple, not just the item.

And the converse: after repair, all six positive controls above must
still pass.

## Ledgers to check first

- `*qt3-known-expected-error-skips*` (`test/qt3-driver.lisp`) — the 21
  rows; retire on measurement only.
- `*qt3-known-code-mismatch-skips*` — the XPTY0004 arc found +22
  unpredicted rows here; expect movement, do not predict it.
- `*derived-error-raise-sites*` (`src/spec-cohesion/`) — regenerate if
  the section set changes.

## Expected friction (honest, unverified)

`eval-path`'s three ctx branches carry the comment "when called from
`xsl:function` where no `.` is set", so **some caller is relying on
NIL-as-absent being silent**. Finding that caller is the first
question of Phase 1, not an afterthought: if XSLT global variables or
`xsl:function` bodies evaluate relative paths with a NIL focus, the
repair will make them refuse, and whether that is *correct* (XSLT 3.0
says a function body has no context item, so it should) or a
regression is a per-caller question. Expect the XSLT suites to move,
and account for every moved case.
