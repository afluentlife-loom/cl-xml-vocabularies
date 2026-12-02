# Census target: no signature matches this name and arity (err:XPST0017)

Consumed by `.claude/skills/judgment-census`. Written 2026-08-31,
after Phase 0/1 were executed — the declarations below are measured,
not predicted.

## Judgment

**One decision: does a function signature with this expanded QName and
this arity exist in the static context?** If not, XPST0017.

## Spec quotes (verbatim, `specs/xpath-rec31.xhtml`)

**§3.1.5 Static Function Calls — the CALL door:**

> If the expanded QName and number of arguments in a static function
> call do not match the name and arity of a function signature in the
> static context, a static error is raised [err:XPST0017].

**§3.1.6 Named Function References — the REFERENCE door:**

> If the expanded QName and arity in a named function reference do not
> match the name and arity of a function signature in the static
> context, a static error is raised [err:XPST0017].

Two sentences, one judgment, one per door — which is why the domain is
closed by the doors rather than by a value set.

**§2.2.3.1, the phase:**

> If a name of one of these kinds in the operation tree is not found in
> the static context, a static error ([err:XPST0008] or
> [err:XPST0017]) …

## Domain + closure argument

The domain is the set of (expanded QName, arity) pairs a query can
name. It is not finite, but the JUDGMENT's domain is: for a given
name, the set of arities F&O declares. That set is a **finite table in
this repository** — `src/eval/fn-signatures-derived.lisp`, 402
signatures extracted from F&O 3.1 by stylesheet (`tools/fn-signatures.sh`),
of which 276 are in the four callable-by-name namespaces
(`+fn-signature-namespaces+`).

So closure holds *per name*, from a tracked artefact rather than from
inspection, and the only open direction is names the table does not
know — extension functions and user-declared functions, which must
NOT be refused (see Edges, and §18.2 below).

**The one irregularity, and the table states it rather than me.**
Exactly one real signature is variadic: `("fn" "concat" 2 T …)` — the
`T` is VARARGS-P. (A second `T` row, `fn:function-name`, sits in
section `func-signatures`, F&O §1.4's NOTATION prose, and
`build-fn-signature-index` already excludes that section.) So the
membership rule is:

> arity N matches iff (prefix, local, N) is declared, **or** some
> declared (prefix, local, M) has VARARGS-P and N ≥ M.

Written as a downward scan over declared arities, never by naming
`fn:concat` — the idiom `fn-declared-arg-type-string` already uses, so
a second variadic function needs no code.

## Edges

| # | edge (surface) | site | oracle it uses today | verdict |
|---|---|---|---|---|
| A | **static function call** `f(...)` | `eval-function-call` | `cl-function-accepts-arity-p` — the **CL lambda list** | **PROXY, under-refuses** |
| B | **named function reference** `f#n` | `eval-named-fn-ref` | none — "named refs stay permissive by design" | **absent** |
| C | **`fn:function-lookup`** | `lookup-named-function-as-item` | `cl-function-accepts-arity-p` | **PROXY, under-refuses** |
| D | **arrow** `x => f()` | desugars to edge A | — | inherits A |
| E | user `xsl:function` / declared function | `resolve-xsl-function`, `resolve-declared-function` | name only, no arity | out of scope, **unprobed** |
| F | `xs:` constructor `#1` | `eval-named-fn-ref`'s constructor arm | `xs-type-constructor-p` + `= arity 1` | already correct |

## The finding

**The judgment IS implemented at two of the three doors — against a
PROXY for the signature rather than the signature.**
`cl-function-accepts-arity-p` asks the CL lambda list, and the lambda
list is lenient exactly where the implementation used `&rest` or
`&optional` for its own convenience. This is the third instance of the
failure class `build-fn-signature-index`'s own docstring names: *"a
PROXY for the judgment rather than the judgment"*.

Measured 2026-08-31, the two oracles side by side:

| cell | lambda list | F&O table | Saxon / corpus |
|---|---|---|---|
| `fn:filter#0`, `#1` | empty | absent | XPST0017 |
| `fn:for-each-pair#2` | empty | absent | XPST0017 |
| `fn:function-arity#0`, `#2` | empty | absent | XPST0017 |
| `fn:has-children#2` | empty | absent | XPST0017 |
| **`fn:concat#0`, `#1`** | **FOUND** | absent | **XPST0017** |
| **`fn:in-scope-prefixes#0`** | **FOUND** | absent | **XPST0017** |
| **`fn:concat#5`** | FOUND | **absent** | **OK — varargs** |

The last row is why the table alone is not the rule either: read
without VARARGS-P it OVER-refuses. The rule is the table *plus* the
flag the table carries.

Edge B is not a proxy but an absence, and the source says so:
`resolve-function-with-fake-env` carries `(declare (ignore arity))` and
the comment *"arity-based overload resolution isn't yet wired through
that path"*, while `eval-named-fn-ref` says *"named refs stay
permissive by design; the strict/permissive split lives at the
lookup"*. That split is what the corpus contradicts: §3.1.6 puts the
refusal on the reference.

## The load-bearing constraint the repair must not break

`eval-function-call`'s XPST0017 arm carries a warrant for reporting at
EVALUATION time rather than statically:

> an extension function in a foreign namespace is allowed to be absent
> until it is actually called (XSLT 3.0 §18.2, which is what the
> `function-available` guard is for), so refusing at compile time
> would reject the very stylesheets that check before calling.

So this repair adds no static pass. It replaces the oracle at the
existing sites, and only for names the derived table knows — a name
the table does not know keeps exactly its current behaviour. That is
the same LENIENT-NIL discipline `fn-declared-arg-type-string`
documents.

## Cell sources (mined, not invented)

The 12 declared rows of `*qt3-known-expected-error-skips*`, read from
`test/qt3tests/`. **Named payoff cells that must be in any generated
set** — `K-ConcatFunc-1` (`concat()`, edge A + varargs floor),
`fn-filter-002` (`fn:filter#0`, edge B), `ArrowPostfix-010`
(`"…"=>concat()`, edge D), `K-InScopePrefixesFunc-1`
(`in-scope-prefixes()`, edge A where the lambda list is `&optional`).
If a mined set lacks all four, refuse rather than report a count.

## Oracles

- **Saxon HE 12.9** (`JAVA_HOME=/opt/homebrew/opt/openjdk`; the macOS
  system `java` shim reports no runtime). **Measured: 12/12 refusal
  cells XPST0017, 9/9 positive controls OK, zero divergences** —
  including `fn:concat#5` OK against `fn:concat#1` XPST0017, which
  arbitrates the varargs rule independently of my reading.
- The corpus for the 12.
- **Edge E unprobed and therefore unarbitrated.** Say so.

## Positive controls (the polarity check)

All 12 mined cells expect a refusal, so refusing everything scores
12/12.

| control | must answer |
|---|---|
| `concat('a','b')`, `concat('a','b','c','d','e')` | OK — the varargs floor |
| `fn:concat#2`, `fn:concat#5` | a function item |
| `fn:filter#2`, `fn:function-arity#1` | a function item |
| `fn:has-children#0`, `fn:has-children#1` | both — two declared arities |
| `fn:for-each-pair#3` | a function item |
| `fn:function-lookup(fn:QName('…','concat'), 3)` | non-empty |
| a user `xsl:function` at its declared arity | unchanged |
| an extension function in a foreign namespace | unchanged (§18.2) |

`fn:has-children#0` and `#1` are the sharpest: one name, two declared
arities, and a repair that keys on "the" arity breaks one of them.

## Kill floor

On `f1698cc` the instrument must rediscover:

1. `concat()` answers `""` and `concat("a string")` answers
   `"a string"` — no refusal (edge A, lambda-list proxy).
2. `in-scope-prefixes()` answers `("xml")` (edge A).
3. `fn:filter#0` yields a function item with `ARITY 0`,
   `PARAM-TYPES NIL` (edge B).
4. `"first second third"=>concat()` answers `"first second third"`
   (edge D).

And the converse: every positive control above must still pass.

## Ledgers to check first

`*qt3-known-expected-error-skips*` (12 rows) ·
`*qt3-known-code-mismatch-skips*` · `discipline-guards.lisp`
`*error-discharge-sites*`, which names
`eval::cl-function-accepts-arity-p, %lookup-named-function-as-item` as
a declared discharge site — changing that oracle must keep the
declaration true.

## Expected friction (honest, unverified)

- `build-fn-signature-index` returns `(cons args ctx)` and has exactly
  two consumers (`car` in `fn-declared-arg-type-string`, `cdr` in
  `fn-context-item-plan`). Adding a per-name arity view means either a
  third element or a second builder; **one builder is the property
  worth keeping**, so extend the shape and fix the two consumers.
- The XPTY0004 arc gated its strictness to non-`*xpath-1.0-compat*`
  mode. XPST0017 is not a type error and 1.0 does not relax arity, so
  the expectation is NO compat gate — but that is a prediction, and
  the XSLT suites are where it would show.
