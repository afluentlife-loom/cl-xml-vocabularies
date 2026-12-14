# The typing rung — scope

<!-- audience: contributor -->

*The rung between naming and programming. Scoped 2026-08-23 (Fable 5)
from measurements, not recollection; narrative:
`memory/narrative/typing-rung-2026-08.md`. Nothing built.*

## 0. The framing, and the test it yields

David's ladder: lexing → naming (context-sensitive) → typing →
programming, read against the hyperoperations (each rung is the one
below it iterated): naming is lexing under CONTEXT, typing is naming
under EXPECTATION (the consumer's demand), programming is typing under
COMPOSITION. The ladder yields an ordering test — rung n+1 is not
sound while rung n is open — and a measure: at each rung, the number
of places the engine RE-DERIVES that rung's classification from a
lower rung's representation. That count is the zeroth-order version
of "entropy above the token stream" (log2 of distinct re-derivation
sites is an entropy; the count is what a ratchet can hold). Guard 26
already measures it for the naming rung: 41 identity + 62 vocabulary
comparisons of a NAME by its STRING. This document scopes the same
for types, and the work that drives both counts down.

## 1. What is being claimed, and what the evidence now is

**The claim:** a type name is a symbol (the naming rung, already
built: `xs:integer` is an external of `com.afluentlife.xs`, one
object per expanded name), and the TYPE is what that symbol names —
reached from the symbol, never re-derived from its spelling or from a
parallel tag. Today the engine carries THREE representations of one
atomic-type identity and converts between them at the boundaries:

| Representation | Where | What it is for |
|---|---|---|
| keyword `:integer` | `src/types/registry.lisp` (`xpath-type-of`, `typed-value` tag, `xpath-subtype-p`); 276 keyword literals in eval.lisp alone | runtime dispatch |
| `atype` struct (name, base, primitive, keyword) | `src/atomic-types` — "the single source of truth for XDM atomic type identity" | derivation walks |
| symbol `xs:integer` | `src/vocab/xml-schema-datatypes.lisp`, 144 externals, **zero plists, zero classes** (measured in-image 2026-08-23) | the NAME only — nothing hangs off it |

and a fourth for user-defined schema types, which is the one that
already does it right: `canonicalisation.lisp` keys schema types on
the type-name SYMBOL (`find-type-by-symbol`, `register-and-bind`,
`(get sym 'xsd-type)` — 7 sites). **Row B of the naming spec
("builtin keywords become the xs: symbols — decide at rung 3") was
never decided, and the decision is: do for the built-ins what
import-schema already does for user types.**

Correction to the record: `design_xpath_xsd_type_unification` says
the XPath types should "be the same CLOS classes that
`define-xml-vocabulary xs` already creates". It creates symbols, not
classes; the XSD module's classes (`xsd-complex-class`, MOP path) are
schema-derived COMPLEX types. The unification's direction stands; its
premise is corrected here.

**The evidence that the jump costs something** (each a defect the
typing rung's absence admitted, all in the record):

| Finding | Class |
|---|---|
| `nosuch:integer` accepted as `xs:integer` (`resolve-atomic-type-keyword`'s docstring) | prefix dropped — the type NAME re-derived from its local part |
| `1 instance of integer` raised XPST0051 while `'1' cast as integer` returned 1 (`extract-single-type`) | two resolution paths for one name kind |
| `xs:hexBinary(…) instance of xs:hexBinary` FALSE — value right, type report missing (`xpath-type-of`) | value→type derived by a cond that must enumerate every carrier |
| `1 instance of text()` TRUE (`check-item-type`) | a `(t t)` catch-all where a refusal belonged |
| the fuzzer's six open engine defects (`data/fuzz-findings/`) | **to classify** — risk §5.1 |

**The place the codebase does NOT jump is the reference design.** The
stream path has a typing rung already: `typed-delivery.lisp` (the
consumer's demand known at COMPILE time, routed to bytes; a SOUND
accept machine: 3.2× time, 73× garbage saved on numeric runs) and
`reject-machine.lisp` (a COMPLETE reject machine, stage C SHIPPED and
wired — `capture-typed` → `definitely-not-p`; the file header's "NOT
WIRED" is stale). Two machines verified in opposite directions,
bracketing the slow path, with a differential as the load-bearing
verification. That is what "a formal treatment of access" means
here, and it is built.

## 2. The representation

- **The type's identity is its name-symbol.** `xs:integer` (the
  symbol in the namespace's package) carries its `atype` on its
  plist — `(get 'xs:integer 'atype)` — the precedent being the
  arg-conventions memo on function symbols (rung 3C), chosen over a
  hash table for the same reason (short EQ walk, no lock). User
  schema types already carry `'xsd-type`; the two properties are the
  same idea for simple and complex types and are documented side by
  side.
- **Resolution returns the symbol, once.** `resolve-atomic-type-
  keyword (prefix local)` becomes `resolve-atomic-type` returning the
  symbol, at the existing chokepoints (3 definitions: `check-item-
  type`, `extract-single-type`, `kind-test-type-matches-p`); the IR
  `(:atomic-type prefix local)` is resolved at first evaluation and
  memoised on the node (precedent `*xsl-function-memo*`). Unprefixed
  type names follow R-E (default element/type namespace) — the rule
  the naming rung already owns.
- **The keyword survives as a TAG, transitionally.** `xpath-subtype-p`
  and `xpath-type-of` accept keyword or symbol (the accept-both
  bridge that rung 3 measured as the only safe way across a wide
  boundary — 1,743 checks broke the one time it was skipped);
  `atype` is the join (`keyword->atype`, and the plist for symbols).
  Retiring the keyword is §4 phase T-D, last and optional.
- **Demand is a first-class value.** A SequenceType (`as=`, `instance
  of`, `cast as`, `treat as`) resolves to (symbol, occurrence) — the
  tree-path analogue of typed-delivery's demand. The accept/reject
  arrow applies unchanged: a fast check may only say yes when the
  slow check would; a reject may only say no when it is definite.

## 3. Inventory (measured 2026-08-23, clgrep over `src/`)

**Tree access** (`src/eval` + `src/xslt`): 571 call lines through
`nav:`, 83 bypass it (76 in `stp-sink`, a backend). Access IS
funnelled; the width is the finding — **88 distinct generics**, head
of seven (`node-type` 90, `local-name` 67, `child-nodes` 51,
`namespace-uri` 51, `string-value` 45, `node-p` 33, `parent-node` 16
≈ 350 lines), a tail of sinks/builders (construction, not access),
and two kinds of leak:
- **Pairs:** 29 definitions call BOTH `local-name` and
  `namespace-uri` (validate.lisp ×7, compiler ×7, stp-sink ×4,
  static-exclusion ×3, instructions ×3, patterns, builder ×2, eval
  ×2) — these are Guard 26's 41 identity comparisons, and `nav:name`
  (zero engine callers) is their replacement.
- **Backend identity:** 58 lines name a backend (`slice-node-p`,
  `piece-node-p`, `sn-`/`pn-`/`pb-`/`sd-` accessors). ~20 are
  `apply-step`/`apply-descendant-qname-step`'s slice fast path —
  deliberate, measured, and to be ADMITTED as a boundary (§4-style
  list), not removed. The rest (`serialize-result`, `validate-result-
  or-fail`, the three schema-validation hooks, `register-instruction-
  location`, `exec-result-document`) are `cond`s on backend
  predicates that are generic dispatch written by hand.

**Token access:** one struct `xpath-token` (name value start end
synthetic); a cl-yacc grammar whose terminal set is the formal
treatment; `tok-name`/`tok-value` read from 3 functions. The
context-sensitive step is the fixup lexer (two-token lookahead) —
the naming rung on the token side, already separate. No work here.

**Type identity sites:** `resolve-atomic-type-keyword` 3 callers;
`keyword->atype`/`atype-keyword`/`find-atype` 13 sites (all but 2
inside the spine and registry); `typed-value` wrapping 19 make + 15
read sites (`apply-xs-constructor` 6, the fn: numeric family ~10);
`xpath-type-of` one 30-arm cond; `(get sym 'xsd-type)` 7 sites. The
boundary is NARROW — 3 resolution callers — which is the measured
reason this can be phased without a big bang.

**Type-keyword dispatch** (the typing twin of Guard 26): a first
regex found 37 `case`/`ecase` sites across 36 definitions, but it
conflates node-kind dispatch with type dispatch and an exact count
needs a reader, not a regex — Guard 26's lesson, so **the count is
generated by the guard's own scanner in T-C, not estimated here.**

## 4. Phases — one boundary per phase, the resolver first

**T-A — decide row B and build the bridge** (the deciding phase).
`(get sym 'atype)` populated from the spine at load; `resolve-atomic-
type` returns the symbol at the 3 chokepoints; IR memo; `xpath-
subtype-p`/`xpath-type-of` accept-both; XSLT `as=` through the same
resolver (probe §5.3 first). Truth-table extension (§6). Perf rows
for cast/instance-of added BEFORE the change and ceilinged on the
pre-change tree.

**T-B — `nav:name` acquires its callers.** The 29 pair definitions →
`(eq (nav:name n) sym)` or `xsl-element-p`; Guard 26 identity 41 →
its new floor, ratcheted; backend-identity leaks classified: the
slice fast path ADMITTED in a named list with its measured reason,
the hand-written dispatch converted to methods; an access-WIDTH
ratchet (distinct `nav:` generics called by the engine, 88 → the
post-T-B number) joins the gate. Mechanical once T-A's pattern
exists.

**T-C — the typing twin of Guard 26 and the entropy ledger.** A
scanner (the same reader-based shape as the vocabulary conformance
tool, self-tested) generates the allowlist of definitions that
dispatch on a type keyword literal outside the admitted type modules;
Guard 27 ratchets it. `docs/entropy-ledger.md`: per rung, the
re-derivation count, its instrument, and the measured history —
naming (Guard 26: 41/62), typing (Guard 27: n), access width (88).
This is the measure David asked for, stated as counts with the
entropy reading attached, so it can be held by a gate today and
refined into bits when a distribution is worth having.

**T-D — retire keyword tags where the symbol suffices** (optional,
last). `typed-value` wrapping at the 19 sites replaced by the symbol
where the CL carrier cannot name the XPath type (xs:short vs
xs:integer is the case that forces a wrapper to exist at all).
Only if T-A's ratchet says the symbol path is not slower.

**Out of scope, with the criterion for bringing it in:** Coalton /
cl-algebraic-data-type. Under CLOS a class IS a constructor-tagged
variant and `subtypep` the match, so the unification is already the
ADT move; a static checker earns its second type system only if it
would have caught a defect class the truth table or fuzzer found
(risk §5.1 decides).

## 5. Risks, each with the probe that settles it before the build

1. **Would the rung have prevented anything?** Classify the fuzzer's
   six open defects and the four findings in §1 by cause: is the
   cause a type re-derived from a spelling or tag? If none is, T-A is
   hygiene; if most are, T-A is the fix. Probe: read
   `data/fuzz-findings/` — one session, no code.
2. **The per-value hot path.** `xpath-type-of` runs per operand in
   typed arithmetic. Keyword vs symbol is `eq` either way, but `case`
   on keywords may compile to a jump table SBCL won't build for
   arbitrary symbols. Probe: microbench `case` over 20 keywords vs 20
   `xs:` symbols; perf rows `fn-numeric` and a new `cast-chain` /
   `instance-of` row measured BEFORE T-A.
3. **Where XSLT parses `as=`.** `compile-variable`'s SequenceType —
   through `parse-xpath` of a type string, or a second parser? If a
   second, it is a second resolution path (the `instance of` vs `cast`
   split again). Probe: cg:callers of the SequenceType IR heads from
   the compiler.
4. **Types outside `xs`.** A user type is a symbol in ITS schema's
   target-namespace package — already true (`find-type-by-symbol`).
   Probe: confirm `import-schema` + `instance of my:type` resolves
   through the same chokepoint after T-A, with a truth-table cell.
5. **The spine and the symbol disagreeing.** Two sources of type
   identity (spine table; symbol plist) must be ONE: the plist is
   populated FROM the spine and a guard asserts every spine entry has
   its symbol and every `xs:` type-name export has its atype (the
   vocabulary-conformance pattern: data ⊆ vocabulary, both ways).
6. **Stale-fasl restores in falsification loops** — now twice
   measured (reject-machine arc, xsl-vocabulary review). Every
   falsification in this arc `touch`es after restore and verifies at
   the VALUE level.

## 6. Verification plan (the builder's own)

- **Typing truth table:** extend `test/naming/truth-table.lisp` with
  a type axis — lexical type-name form (`xs:integer`, `Q{…}integer`,
  `integer` under a default type namespace, `my:type` after import-
  schema) × position (`instance of`, `cast as`, `castable as`, `treat
  as`, `as=` on variable/param/function) — predicted from spec
  sentences, Saxon-arbitrated, engine measured last; ratcheted like
  the naming table.
- **Name-diff** against a dbed762-era clone on the qt3 sets
  prod/CastExpr, CastableExpr, InstanceofExpr, TreatExpr, SeqTypes,
  and the XSLT30 sets `as`, `type`, `variable`, `function` — names,
  not counts; run on the STAGED clone.
- **Perf ratchet** rows added before the change; clone-gate every
  phase with `CLONE_GATE_DIR` set (its PIN assert needs it).
- **Guards:** spine↔symbol agreement (risk 5); Guard 26 re-ratcheted
  at T-B; Guard 27 + width ratchet at T-C; each falsified on two
  distinct rows before it counts.

## 7. Size and model

T-A: 3 resolver callers, 1 plist population, 1 IR memo, 2 accept-both
functions, truth-table cells, 2 perf rows — one commit, the deciding
one (Opus to build, Fable to review). T-B: 29 definitions + leak
classification + width ratchet — one commit, mechanical (Sonnet-grade
build). T-C: one scanner + one guard + one ledger doc — one commit
(Opus; instrument design is where this arc's reviews have found the
most). T-D optional. Risk probes 1–3 first, in one session, no code.

## 8. T-A as built (a0d03ff) and reviewed — what moved to T-A2

T-A shipped the identity layer (`(get 'xs:integer 'atype)`) and the
`as=` canonicaliser; the review (same day) completed the
canonicaliser on the COMPARING side (check-override-signature's four
raw reads), unified the two copies of the sequence-type split, and
narrowed two pins that would have enshrined leniency. §4's other T-A
items were NOT built and are T-A2, in this order:

1. `resolve-atomic-type` returns the SYMBOL at the 3 chokepoints
   (check-item-type, extract-single-type, kind-test-type-matches-p),
   with `xpath-subtype-p` / `xpath-type-of` accepting symbol or
   keyword (the bridge) — this is what gives `type-symbol-atype` its
   first engine caller; today it has none (rung 2's `nav:name` shape).
2. The IR memo on `(:atomic-type prefix local)`.
3. The `as=` carrier becomes the symbol + occurrence, retiring the
   string through its 26 threading definitions; `parse-as-sequence-
   type` and `named-kind-test` stop doing character surgery.
4. The truth-table type axis (§6) — T-A pinned the defect with gap 57
   instead; the Saxon-arbitrated table is still the instrument that
   would have found it without a probe.

Scoped, not remediated, found on the way: a function override is not
applied to calls from the using package in the minimal shape (14 of
29 `override-f-*` fail at base); and an `as=` naming no type passes
the value through where the spec wants a static error.

## 9. T-A2 as built (54f3f96) and reviewed — found by the review, scoped

The resolver was one of FIVE sites deciding type identity by
spelling; the review fixed four (the resolver's memo; the constructor
designator's prefix order; the constructor's case; type-available's
case) and confirmed the fifth (`%resolve-static-prefix`) already had
the right shape. Remaining, scoped:

- `kind-test-type-matches-p` resolves an unprefixed type name in XS
  where the atomic resolver says no-namespace → XPST0051: two answers
  to one question (`element(*, integer)` vs `1 instance of integer`).
  Decide once, in the spec's row B, and make both consult it.
- `element(*, xs:INTEGER)` answers false where XPST0008 is due.
- `xs:numeric` has no export in the `xs` vocabulary; named literally
  at two sites. Add the export or record why not.
- `xs:NOTATION(…)` and `xs:anyAtomicType(…)` still construct; §18.1
  gives them no constructor. `xs:error` unverified.
- The atomic-type memo's validity under a shared IR evaluated in two
  static contexts is argued (eq on the bindings object), not pinned;
  a pin needs a compiled-expression entry point.
- T-A2 item 3 (the `as=` carrier becomes the symbol across its 26
  threading definitions) and item 4 (the truth-table type axis)
  remain as scoped in §8.

## 10. T-A2 item 3 as built and reviewed (one commit)

Item 3 was mis-sized: the 26 definitions THREAD the `as=` value; the
inspection surface is four functions, and the defect lived in one
chain (`normalize-sequence-type` → `same-sequence-type-p` →
`check-override-signature`). Built: `parse-sequence-type`, the parser
`normalize-sequence-type`'s docstring had asked for, comparing
structure not spelling. Reviewed in the same commit: names INSIDE
kind tests were still compared by spelling (T-A's defect one paren
deeper) — the canonicaliser now tokenises the whole string, and
arguments parse recursively. The carrier is still a string, canonical
but a string; `coerce-param-value-for-as` still decomposes it by
character. Retiring the string carrier is now a SMALL item (four
sites), listed here rather than pretended done.

## 11. T-A2 item 4 — the type axis, built

162 cells (9 lexical forms x 3 namespace contexts x 6 positions),
universe read from the atomic-type spine. Table 236 -> 398; guard 23
ratcheted at 398. Saxon refuted two rule assignments (the constructor
is R-F, type-available's QName is R-0) and the engine was right both
times. Ten arbitrated engine gaps are now LISTED in
*known-divergences*, in two mechanisms:

- (E) CLOSED 2026-08-23. The scope was wrong about the shape: the
  "static-context feature" already existed — the naming rung's
  phase 1 built NAV:*DEFAULT-ELEMENT-NAMESPACE* and the compiler's
  (:default-element-namespace uri ir) stamp for element name tests,
  and a type name is the same grammar production. The resolver
  gained one clause (+ a memo-key term); `as=`, which never meets the
  stamp, gained %APPLY-DEFAULT-TYPE-NAMESPACE at compile time. Six
  cells; the typing rung's divergence list is now empty.
- (F) CLOSED 2026-08-23. %STATIC-QNAME-PARTS now accepts Q{uri}local
  (the same already-resolved shape RESOLVE-ATOMIC-TYPE-KEYWORD uses),
  which fixed all FOUR functions sharing the helper —
  type-available, function-available, element-available,
  system-property — at once, not only the one row the table probed.

Both are ratcheted in BOTH directions: fixing one without deleting
its lines fails the gate.

Reviewed the same day: the six rows were all XPath positions and
could not see the a0d03ff family (`as=`). Added `:type-as-variable`
and a camelCase row; 452 cells, ratchet 452; 28 listed divergences.
The review found a THIRD mechanism:

- (G) CLOSED 2026-08-23. `%AS-TYPE-NAMES-SOMETHING-P` at
  COERCE-SINGLE-ITEM-FOR-TYPE's fallback, reusing item 3's parser and
  the naming rung's type-symbol / schema-type identity checks.
  Falsified both ways (five real uncoerced types still pass through;
  the check removed fails exactly its 12 cells).

And it settled a spec question: R-E applies to the `as=` attribute
(Saxon resolves a bare type name there via xpath-default-namespace),
so mechanism (E)'s fix covers both the XPath and the XSLT positions.

## 12. The next cut — scoped 2026-08-23 after the G/F/E review

Every mechanism the type axis named is closed and its divergence list
is empty. What the closing review found is therefore the guide: G's
regression (every imported-schema type in `as=` refused) survived
three green gates because (a) the W3C `as` and `import-schema` sets
are in neither the green list nor the ceilings, (b) the truth table's
type universe is the XSD spine, so no cell names a user type, and
(c) the defect was a definition deciding type identity by SPELLING
outside the resolver — exactly what T-C's Guard 27 was scoped to
flag, and it does not exist yet. The next cut is those three
instruments, in that order of cost, then the mechanical residue.

**Cut 1 — instruments (one commit, reviewed).**

1. Ceilings for `as` (94 failures at 695cb3d) and `import-schema`
   (98) in `*xslt30-ceiling-sets*`. Two lines; the gate then sees
   the two sets where this rung's `as=` work lands. Measure on the
   committed tree first (the ceiling is a property of what is
   committed — the xslt30 driver's own docstring).
2. A user-type position in the truth table: `type-sheet` gains an
   inline `xsl:import-schema` declaring `Q{urn:nt:t}t` (simpleType,
   restriction of xs:string), the universe becomes spine ∪ that one
   type, and a `:t-user` lexeme (`my:t`, bound in the sheet) joins
   the nine — 6 rows × 3 contexts = 18 cells, Saxon-arbitrated
   (SaxonC-HE is schema-aware for inline schemas; verify before
   predicting, and if it is not, the row runs PREDICTION-ONLY and
   says so). A `:t-user-bare` lexeme under a `:default-user` context
   pins E for user types too.
3. **Guard 27** (T-C's first half): a reader-based scanner, the shape
   of Guard 26's, that lists every definition in src/ which tests a
   type name against a STRING literal or an UPCASED keyword outside
   the admitted modules (the resolver, the spine, the registry, the
   coercer's three literal arms). Generated by its own scanner, then
   allowlisted per (file, definition) with a reason; ratcheted. G's
   first cut would have been a NEW entry. Self-test on literal probe
   forms, as the vocabulary conformance tool does.

**Cut 2 — the mechanical residue (one commit, reviewed).**

4. §10's string carrier, now four sites: `coerce-single-item-for-
   type`'s literal arms (`"xs:boolean"`, `"xs:integer"`, `"xs:double"`,
   `"xs:string"`/`"xs:anyURI"`) become `eq` on the type symbol via the
   resolver's answer, which Guard 27 will otherwise list;
   `string-return-type-p`; `parse-as-sequence-type`'s character
   split; `named-kind-test` (XQueryX path, may stay).
5. §9: `kind-test-type-matches-p`'s unprefixed default is hardcoded
   to XS — and since E, the resolver has a REAL default, so the two
   now disagree in the other direction (`element(*, integer)` under
   xpath-default-namespace="urn:x" resolves in XS; the resolver says
   urn:x). Make it consult `nav:*default-element-namespace*` the
   same way; one cell in the table pins it. `element(*, xs:INTEGER)`
   → XPST0008 not false. `xs:numeric` gets its vocabulary export.
   `xs:NOTATION(...)` / `xs:anyAtomicType(...)` stop constructing.

**Cut 3 — the checkout is shared (tooling, own commit).**

6. `tools/clone-gate.sh` builds the clone from `git diff --cached
   --name-only`, i.e. whatever the SHARED index holds; with two
   sessions in one checkout that verified a mixed state twice today.
   Take an explicit pathspec (default: the index, with a warning
   naming every staged file not in the pathspec) and PIN-assert as
   now.
7. The perf ratchet's 15% headroom assumed one gate at a time: a
   foreign gate pushed fn-numeric from 2.9x to 3.4x (ceiling 3.27).
   Either detect a concurrent sbcl over N% CPU and report
   UNMEASURED rather than RED, or re-sample on failure before
   reporting. Not "raise the ceilings".

**Not next:** T-B (`nav:name` acquires its 29 pair-definitions,
access-width ratchet) and T-D (retire the keyword tag) stay as
scoped in §4/§8; the entropy ledger (T-C's second half) follows
Guard 27, since the ledger's typing row is Guard 27's count.

**Size and model.** Cut 1: ~120 lines of test/tool code, one session,
Opus to build (Guard 27 is instrument design, where this arc's reviews
have found the most), Fable to review. Cut 2: mechanical once Guard 27
names the sites, Sonnet-grade. Cut 3: shell + one Lisp check, small.

## 13. Review of cuts 1–3 (2026-08-23, Fable) — findings, fixes, and what stays scoped

Every cut had at least one defect its own verification did not see.
Fixed in the review commit:

- **Cut 2 shipped a 12.8× per-item regression** (`as="xs:integer*"`
  over 200k items: 6 → 77 ms) and 2.5× per typed function call —
  `%as-item-type-identity` built fresh key objects, so the resolver's
  identity-keyed memo never hit, and the coercer called it per ITEM.
  T-A2's regression shape, at the one site T-A2's memo could not
  reach. The perf-ratchet passed because none of its cases declared
  `as=`. Fixed (resolution hoisted to once per binding; content-keyed,
  bounded memos on the resolver's contract) and two ratchet cases
  added, `as-items` and `as-calls`, which read 22.6× and 3.4× on cut 2
  as committed.
- **Guard 28 could not see the bare `"xs:"` literal** — `(> (length s)
  3)` where the predicate's own definition of type-shaped uses exactly
  `(string= "xs:" s :end2 3)`. Widened; `%as-item-type-identity-1`
  is the one new entry, allowlisted as the as= side's resolver.
- **The user-type `as=` row pinned a wrong answer.** It bound `'x'`
  (xs:string) to `as="my:t"` and predicted `"x"`; the function
  conversion rules do not cast a string to a type derived from it, so
  that is XTTE0570 — Saxon-EE says so on all seven cells, and this
  engine said `"x"` through the permissive floor. The probe is now
  `xs:untypedAtomic('x')`, which the rules do cast; EE and the twelve
  predictions agree.
- **`as="nope:t"` reported XPST0051, EE reports XPST0081** — cut 2's
  `ignore-errors` collapsed the resolver's two codes. Unbound-prefix
  now propagates.
- **`clone-gate.sh`'s PIN hard-coded `"scratchpad/clone/"`** — under
  its own documented default directory the PIN fails. Now asserts the
  clone's real path. And **untracked FILES were symlinked into the
  clone** (`??` entries), so a staged `.asd` naming an untracked file
  verified GREEN and would commit broken — the class the tool exists
  for. Untracked directories (corpora) still link; files warn.
- **perf-ratchet sampled contention once, after calibration**, and
  counted passes under load. A loaded calibration inflates the
  denominator, so under contention the instrument is blind in the
  MASKING direction too. Now: sampled before calibration, re-sampled
  on any case over ceiling, and a contended run is wholly UNMEASURED
  `(values 0 0)` with every ratio printed for the record.

Scoped, not built:

14. **Saxon-EE as the table's second oracle.** `tools/saxon-ee-oracle.lisp`
    (untracked; the schema-aware narrative's tool) IS schema-aware and
    answered all 24 user-type cells in this review. Cut 1's "no
    oracle" was true of SaxonC-HE only. Wire `:arbitrated :ee` so the
    row runs arbitrated when `ee-available-p` and PREDICTION-ONLY
    otherwise — after that file is committed by its own arc, and
    noting its licence is a 30-day evaluation (expires ~2026-09-13).
    CLOSED 2026-08-23. `type-user-position`'s `:arbitrated` is now
    `:ee`; `run` dispatches it to `theirs-ee`
    (`saxon-ee-oracle:transform`) via a new `ee-oracle-available-p`,
    and `check`'s "unarbitrated" count tracks whether an oracle
    answered THIS run, not the position's static declaration — the
    licence-lapse degradation this item named is itself falsified,
    not just handled: forcing `ee-oracle-available-p` NIL reports
    "24 of them PREDICTION-ONLY" honestly rather than silently
    claiming arbitration.
15. **XTTE0570 for a value that is not an instance of a user `as=`
    type.** `coerce-item-by-plan`'s `(identity value)` floor passes any
    value through for any type it has no coercion for; for a schema-
    type identity that means `'x'` binds to `my:t` where EE raises.
    The right shape is the function conversion rules on the typed
    value — untypedAtomic casts, numerics promote, everything else
    must already be an instance — and it touches every as= consumer,
    so it is its own cut with its own ceilings (`as`, `import-schema`,
    `function`) measured first.
16. **Saxon reports XQST0052 where we report XPST0051** for `castable
    as` an undefined type in XSLT. XPath 3.1's code is XPST0051; Saxon
    uses the XQuery code for both hosts. The table compares error-ness
    so it does not see this; recorded, not acted on.
17. **Guard 5 cannot see `ignore-errors`.** It counts the `(error () `
    and `(error (c) ` spellings; `src/` holds 47 `ignore-errors`
    forms it does not count, and cut 2's catch-all at the as=
    identity site was one of them — the review's replacement
    `(error () nil)` fired the guard at once. Either count the
    spelling and classify the 47, or keep the blind spot on record.
    Its own cut; the classification is the work.
    CLOSED 2026-08-24. `+discharge-handler-shapes+` now includes
    `ignore-errors`; `*discharge-source-files*` widened to the two
    other files that actually raise a spec-coded error
    (`compiler.lisp`, `xslt.lisp`, `validate.lisp` — measured by
    grepping every call site, not the guessed 47/`src/`-wide figure).
    26 new sites, all read and classified in the guard's own
    docstring: mostly TRANSLATION (catch, re-signal a spec code) or
    DECLINE-ON-FAILURE already documented at the site. One was wrong:
    `analyze-string-result-vocabulary` cached a build failure as NIL
    forever, degrading every future `fn:analyze-string` call silently
    — the same class `optional-backend-silence` closed a day earlier
    for a different site. Fixed to WARN once; falsified (a genuinely
    new `ignore-errors` site is caught, 55 vs 54 declared).

18. **A value constructed via a schema type's OWN constructor
    function (`my:t(...)`) is not recognised as already an instance
    of `as="my:t"`.** Item 15's fix made `coerce-item-by-plan` check
    "is VALUE already an instance" for schema types via
    `schema-type-instance-of-p`, which — by its own docstring —
    can never answer TRUE for a genuine user-derived type: this
    engine's atomic values carry only a type KEYWORD, with no room
    for a user type name, so a value that IS one (the result of
    `cast as hat:hatsize`, or of calling `my:t(...)` directly) cannot
    say so. Before item 15 this never mattered, because `as=` never
    actually checked; now it does, and ~13 W3C cases across `as` and
    `import-schema` (all binding a `TYPE(...)` constructor-call result
    back to `as="TYPE"`) hit it. Same root cause as `instance of`'s
    own recorded limitation; fixed properly by the same project,
    `design_xpath_xsd_type_unification`.
    CLOSED 2026-08-24, and the "blocked on the whole project" scoping
    was wrong — measured, not argued. `tv-type` has 16 references in
    `src/`, 6 of them comparisons, and every one tests
    `:untypedatomic` / `:ANYURI` / `:float`; §1's "276 keyword
    literals" counts keyword literals generally, not consumers of the
    carrier. `cast-to-schema-type` already returned a wrapped
    typed-value for narrow numerics. So the fix is one ADDITIVE slot:
    `tv-schema-type` holds the user type, `tv-type` keeps the
    built-in ANCESTOR keyword (which preserves subtype substitution
    and leaves all 6 comparisons untouched), and
    `schema-type-instance-of-p` reads the stamp and its base chain by
    EQ. `instance of my:t` is TRUE for `my:t(...)` and still FALSE
    for a bare `'x'` — the EE-arbitrated truth-table cells hold.
    ▶ **The prize was 4 cases, not 13.** All 13 did hit item 18, but
    nine cleared it and stopped at the NEXT barrier — `xsl:type` on a
    literal result element, `xsl:attribute/@type`, complex-type
    validity — none of which are item 18's. Ceilings `as` 74→73,
    `import-schema` 97→94. Counting the cases a fix UNBLOCKS as the
    cases it WINS is the estimating error to remember here.
    ▶ Still the unification's first slice only: built-in types carry
    a keyword rather than their name-symbol, and nothing hangs off
    the `xs:` symbols yet.
19. **General comparison between an untyped node value and a typed
    value raises XPTY0004 when the untyped operand's context was
    reached via template-rule matching (`apply-templates`), but not
    when reached via a plain `xsl:variable` select from the document
    root.** Found chasing what looked like an item-15 regression in
    W3C accumulator-089 (`@date < $value` inside an accumulator rule):
    item 15 made the accumulator's `as="xs:date"` value genuinely
    typed for the first time, and the comparison that then ran had
    never run meaningfully before (the accumulator's value was always
    untyped, so lexical string comparison "happened" to agree with
    date comparison for that test's specific dates). Reproduced with
    NO accumulator at all — `<xsl:template match="block"><xsl:value-of
    select="@date &lt; xs:date('2019-06-01')"/></xsl:template>` — and
    confirmed present already at f3d2a2d, before any typing-rung work
    this session. Pre-existing, unrelated to `as=` coercion; scoped
    on its own, not investigated further here.
    CLOSED 2026-08-24, and **the diagnosis above is wrong on both
    counts.** Reproduced across all four routes to the context node —
    `match=`, `for-each`, a plain `xsl:variable select`, and a direct
    path with no binding — and every one raises the identical
    XPTY0004: the route is irrelevant. The probe that suggested
    otherwise used an `as="xs:date"` variable, which COERCES before
    the comparison runs. And the reproducer straddles two DIFFERENT
    bugs pointing in OPPOSITE directions:
    ▶ **(a) GENERAL comparison was too strict — BUILT.** §3.7.2 casts
    an untypedAtomic operand to the OTHER operand's dynamic type.
    Numerics and strings already worked; the date/time family and
    booleans did not, so `@date < xs:date(…)` raised XPTY0004 and
    `@date = xs:date('2020-01-01')` answered **false** for a date
    that IS 2020-01-01 — silently wrong, worse than the error.
    `xpath-general-compare` delegates to `xpath-value-compare`, one
    implementation for two rules, which is why the arm was missing.
    Fixed with a GENERAL flag; accumulator 59→58 (accumulator-089,
    the case the item was filed from), 31/31 agreement with Saxon-HE.
    ▶ **(b) VALUE comparison is too lenient — NOT built, item 24.**
    ▶ The item's own reproducer, `@date lt xs:date(…)`, is a case
    where OUR ERROR IS CORRECT: §3.7.1 step 2 casts the untypedAtomic
    to xs:string, and string-vs-date is a type error. Saxon raises it
    too. It was filed as a bug because the accumulator case around it
    looked broken.

## 14. Review of item 15 (2026-08-23, Fable)

Fixed in the review commit: the untypedAtomic arm called the BARE
constructor (lenient: `boolean` of "maybe" is :FALSE, `NMTOKENS` of
"a b" is NaN) under a bare catch-all that turned every failure and
any bug into XTTE0570 — now `cast-value` through the XPath side's own
perception layer, so a failed cast is FORG0001 and a non-instance is
XTTE0570, both as Saxon-HE reports them. Guard 5 had not seen that
catch-all: it was spelt `(error ()` at the end of a line, and the
scan's shapes end in a space — widened, and the widening surfaced TEN
pre-existing handlers it had never counted (all translation sites;
registered, 18 → 28). The "numeric interconversion" arm was a
narrowing the spec does not have (Saxon-HE: 1.5e0 into
`as="xs:decimal"` is a type error) and rescued nothing — removed;
promotion to xs:float is the only numeric conversion left. XPTY0117
for untypedAtomic → QName/NOTATION, verbatim from §3.1.5.2. A tagged
untypedAtomic now casts through the validating pipeline for EVERY
keyword type, ahead of the four dedicated arms, so `as="xs:boolean"`
no longer binds "maybe" through its own floor. And routing real casts
through the real pipeline exposed `xs:double("5.4321E-1001")` → "-0":
the negative-zero check matched a minus ANYWHERE in the lexical form,
the exponent's included — fixed in both the double and float
constructors.

Scoped, not built:

20. **The four dedicated arms' bare-value floors.** `as="xs:string"`
    stringifies an integer 5 (Saxon-HE: type error); `as="xs:boolean"`
    /`xs:integer`/`xs:double` read a BARE string through their own
    lexical tests and pass anything else through. The bare-string
    path is the untypedAtomic/xs:string conflation — a body-default
    RTF's string-value arrives as a plain string and the arms exist
    to read it — so tightening them needs node atomization to carry
    the untypedAtomic tag end-to-end first (design_xpath_xsd_type_
    unification), or the arms lose the RTF case. Measured, recorded,
    not changed.
    CLOSED 2026-08-24, and **the blocker had already been removed —
    by item 15's own review, three items earlier.** That review put a
    TAGGED-untypedAtomic arm ahead of the four, casting through the
    validating pipeline for every keyword type; `atomize` marks a
    node's typed value; so a body-default RTF reaches that arm and
    never reaches these. Measured before touching anything: every
    RTF/body and node-sourced case already agreed with Saxon, and
    still does with the arms deleted. The four arms were simply dead
    weight for the case they were kept for, and permissive for every
    case they were not.
    ▶ Saxon-EE calls all fourteen `select=` shapes XTTE0570 ("the
    required item type of the value of variable $v is xs:string; the
    supplied value is …") — `as="xs:string" select="5"`,
    `as="xs:boolean" select="'true'"`, `as="xs:integer" select="'5'"`,
    and so on. The arms are gone; everything goes through the floor,
    which is the function conversion rules entire, with B.1's
    promotions completed there (decimal-family → xs:float AND
    xs:double, xs:float → xs:double, xs:anyURI → xs:string).
    ▶ **as 73 → 60, function 27 → 26: fourteen cases won by DELETING
    code.** The item predicted a cost and there was none. Guard 5
    49 → 48 (the :integer arm's lexical `parse-integer` guess went
    with it — the conversion rules do not guess at a lexical form).
21. **List types are accepted as `as=` item types.** `as="xs:NMTOKENS"`
    resolves (the resolver answers a keyword), and the value is then
    cast; Saxon-HE refuses statically — a list type is not an
    AtomicOrUnionType, so it is XPST0051 at compile time. Belongs in
    the resolver (it affects `instance of` and `cast as` too), with
    the QT3 cast tests measured first.

## 15. Review of item 14 (2026-08-23, Fable)

Item 14 tested the degradation it named — `ee-available-p` NIL — and
not the one that occurs. The probe reads Saxon's licence banner once;
the evaluation server then SUSPENDS the licence mid-session (it did,
during the item-15 review), so every transform fails while the probe
still says T. Under that, item 14 as committed read the oracle's own
failure as Saxon's verdict: fourteen SPEC-WRONG cells ("our reading
of the spec is wrong, fix the table") and ten error-predicted cells
counted as ARBITRATED AGREEMENT — a red gate with the wrong diagnosis
and a false arbitration, from a rate limit. Fixed: `theirs-ee`
classifies the diagnostic through the engine's own `scrape-error-
code` (a Saxon verdict carries a W3C code; a licence/JVM failure
carries none) and answers :UNAVAILABLE, which `run` treats as no
oracle for that cell and `check` reports by name. Simulated the
suspension (probe T, every transform failing): 476/0 with "24 of
them asked an oracle that FAILED TO ANSWER". Falsified the live
path both ways (a wrong value-prediction and a wrong error-
prediction each reported SPEC-WRONG against EE's real answer).
Cost measured: 11.5 s per gate for the 24 JVM launches, 0.1 s
without — under 1%, recorded.

## 16. Review of item 17 (2026-08-24, Fable)

Item 17's file-scope criterion was stated the wrong way round —
"files that raise a spec-coded error" — when what a catch-all
swallows is what its BODY signals. It reached the right answer
anyway: every `ignore-errors` body in the 11 excluded files wraps a
local, non-engine operation (read, 25 sites). The docstring now
states the body criterion, and that reading is the admission test
for the next file.

Four of the 26 "benign" sites were not. The three `version` parses
(compiler.lisp ×2, validate.lisp) and the as= `:double` arm read
untrusted stylesheet text with `read-from-string` under
`ignore-errors`, and the Lisp reader INTERNS a token into `*package*`
on its way to failing: measured, `version="ITEM17PROBESYM"` and
`select="'ITEM17DOUBLEPROBE'"` each left their symbol in
COMMON-LISP-USER. Replaced by the engine's own parsers
(`parse-version-decimal` over `xn:parse-decimal-string`;
`xn:parse-xnum`), which intern nothing and need no handler — four
sites retired, Guard 5 54 → 50. And the reader was wrong as well as
leaky: `xsl:version="+1.999999999"` read as a SINGLE-FLOAT rounds to
2.0, so backwards-compatible mode was refused for a 1.x stylesheet
(W3C backwards-037, fixed: backwards 20 → 19). `analyze-string-
result-vocabulary`'s WARN, the :integer arm's floor and the
remaining 21 classifications stand.

## 17. Review of item 18 (2026-08-24, Fable)

The risk the build named — string-derived user types returning a
struct where they returned a bare string — was tested by a 37-case
consumer battery (string functions, comparisons, arithmetic on
decimal/integer/date-derived types, distinct-values, sort, maps,
arrays, higher-order functions, casts, serialize) arbitrated by
Saxon-EE, whose licence was back: 37/37 agree. The engine's unwrap
discipline carries the wrapper everywhere. Base chain (`my:small(3)
instance of my:n` true, the reverse false), union membership, and
same-shape-different-name (`my:t` vs `my:t2`: not instances of each
other, `eq` as values) all agree too; the stamp survives `let`,
`for`, `as=` bindings, subsequence-by-index and `exactly-one`.

Fixed in the review commit: **map constructor keys lost their type.**
`eval-map-ctor` unwrapped the key before storing while its own
comment claimed "stored AS GIVEN"; the same-key hash already unwraps
for addressing, so the explicit unwrap was redundant and lossy — and
pre-existing: `map:keys(map{xs:short(1): 1}) instance of xs:short`
was false before item 18 too. Item 18 made it visible for user types.
One token removed; all seven map cases agree with EE.

Recorded, not acted on:

22. **Saxon-EE disagrees with itself on `instance of` through
    `tail`/`remove`/two-arg `subsequence`** over user-typed values:
    `tail((my:t('a'), my:t('b'))) instance of my:t` → false, while
    `(…)[2]`, `exactly-one(…)`, `subsequence(…, 2, 1)` and the same
    `subsequence(…, 2)` over PLAIN strings → true. XPath 3.1 §3.11.1
    is unambiguous that the value is one `my:t` item; ours answers
    true. An oracle inconsistent with itself cannot arbitrate the
    cell; not a remediation here.
23. **`serialize` with a JSON or adaptive method** prints the raw
    hash table / drops adaptive's string quotes — for plain values,
    nothing to do with types. A serializer feature gap; belongs with
    the serializer, measured against the QT3 `fn/serialize` set
    first.

24. **Value comparison does not cast untypedAtomic to xs:string.**
    XPath 3.1 §3.7.1 step 2 is unconditional: an untypedAtomic
    operand of `eq`/`ne`/`lt`/`le`/`gt`/`ge` becomes an xs:string.
    Ours instead applies the GENERAL rule's numeric promotion, so
    `@n lt 9` answers true where Saxon-HE raises XPTY0004 ("Values
    are not comparable"), and `@date eq xs:date('2020-01-01')`
    answers false where Saxon raises. Split out of item 19
    (2026-08-24), whose (a) half is built.
    ▶ Why it was not built with (a): the promotion is deliberately
    NOT gated on untypedness today, and `xpath-value-compare`'s own
    comment records the measurement — "the gate measured -4: an RTF's
    value and a variable bound to a sequence constructor are
    xs:untypedAtomic too, and they still arrive as bare strings".
    Enforcing §3.7.1 needs those untypedAtomic PRODUCERS marked
    first, which is the same unmarked-untypedAtomic arc item 20
    waits on. Two halves of one representational gap; they should be
    built together, measured against the survey.
    ▶ A second, separable half: `eq` on genuinely incomparable types
    answers FALSE rather than raising, because `xpath-equal-p` has a
    fallback method — the gap-31 shape already recorded in
    `xpath-value-compare` for the g-family.

## 18. Review of item 20 (2026-08-24, Fable) — requisite complexity, measured with the CRAP tool

The deletion's premise, checked with the instrument built for it: was
what item 20 removed EXCESS variety, or variety the domain requires,
and is the complexity that remains actually exercised?

**The removed variety was excess.** The four arms' lexical guessing
is behaviour the function conversion rules forbid — 14/14 Saxon-EE
arbitration on the promotion clauses (including the refusal
directions: double NOT down to float, decimal NOT into integer,
string NOT up to anyURI), and the survey's zero-sets-rose showed no
W3C case relied on it. The B.1 promotions item 20 completed in the
floor had shipped from spec reading alone — the arbitration those
clauses were owed is now pinned permanently as **gap 60** (11
checks, both directions, in the gate).

**The remaining variety is exercised.** Fresh coverage artifact
(cold instrumented image, :gate workload, same workload as the
2bc1dc8 baseline): no typing-rung function is in the risk band
(CC>20 ∧ coverage<0.5). COERCE-ITEM-BY-PLAN: CC 32, coverage 0.94,
CRAP 32.2 — the floor's complexity is nearly fully driven by the
gate. KIND-TEST-TYPE-MATCHES-P 23/0.83/25.4, STAMP-SCHEMA-TYPE
4/0.75, UNTYPED-CAST-FOR-GENERAL 5/0.91, SCHEMA-TYPE-INSTANCE-OF-P
8/0.92. Risk ledger regenerated per the tool's own protocol: the
only change is VALIDATE-INSTANCE LEAVING the band (coverage rose —
the schema-aware and import-schema work now exercises it), and no
typing-rung function entered.

**The one number to watch: XPATH-VALUE-COMPARE, CC 63, coverage
0.80, CRAP 96.1** — the group's highest, from item 19's second spec
clause. The uncovered fifth is the special-eq arms (g-family,
binary, QName pairs) and promotion corners. Item 24 (the value-
comparison rewrite) inherits a coverage target alongside its
semantic one: that function should come OUT of its rewrite with the
special-eq arms exercised, not just the new cast rule.

## 19. The comparison matrix — requisite complexity, enumerated (2026-08-24)

David, closing §18's review: "the permutations of parameters possible
for xpath-value-compare should be enumerable, which would give a
precise value for requisite complexity." They are, and the
enumeration is the spec's own: **XPath 3.1 appendix B.2**, the
operator mapping table. `test/compare-matrix.lisp` transcribes it as
data and generates every cell — 19 atomic families², × {value,
general} × {eq, ord} = **1,444 cells, 148 defined, 1,296 XPTY0004**
— predicts each from the transcription, and freezes the predictions
only after a full Saxon arbitration read **zero spec-wrong cells**.
The requisite-variety number: **36 rules** (22 B.2 eq rows + 12 ord
rows + the two untypedAtomic clauses). `xpath-value-compare`'s CC of
63 now has its denominator.

The matrix's own build ate three of its own findings first (the
spec-wrong column catching the harness, exactly as the naming
table's did in its day): raw `<` unescaped in the Saxon probe sheet;
a lo/hi ordering convention that broke across the string↔anyURI
promotion; and a destructive-NREVERSE truncation in the ledger
emitter.

**The engine's 658 divergences, declared and bucketed** (generated
ledger `test/compare-matrix-divergences.lisp`, double-ratcheted;
Guard 29 runs the matrix unarbitrated in the gate). **ALL DRAINED —
2026-08-31, §20 phases 2–7; ledger is `'()`, 636 declared at the
time of the build (22 had already drained between this section and
build start).**

- **632 × answers `false` where XPTY0004 is required** — the
  eq-fallback (`xpath-equal-p`'s no-method arm) and the untyped
  leniencies, item 24's known bucket, now with an exact size.
- **4 × boolean⇄numeric answers** (`1 eq true()` → true) — the
  unconditional boolean→numeric promotion; silently WRONG, the worst
  kind.
- **10 × xs:duration accepts an order it does not have**
  (`P1Y1D lt P2Y1D` → true; the spec orders only yMD and dTD).
- **8 × binary order missing** — XPath 3.1 gave hexBinary and
  base64Binary `lt`/`gt` (op:hexBinary-less-than); Saxon answers,
  we refuse. A FEATURE gap, split out as item 25.
- 4 × untypedAtomic ord leniency under value comparison (item 24).

Item 24 is hereby re-scoped from "cast untypedAtomic to xs:string"
to: drain the matrix's declared divergences, in buckets, with the
survey per bucket — and bring XPATH-VALUE-COMPARE out of it with the
special-eq arms exercised (§18's CRAP target) and a CC answerable to
the 36.

25. **Binary order (XPath 3.1 F&O op:hexBinary-less-than /
    op:base64Binary-less-than).** 8 matrix cells; octet-sequence
    lexicographic comparison; touches the special-eq block in
    xpath-value-compare, so it belongs inside item 24's rewrite
    rather than before it.

## 20. Item 24 build plan — full build before review, and why that is sound here (scoped 2026-08-24)

**The advisability call first.** A full multi-commit build with the
review deferred is normally this arc's anti-pattern — every review
found a defect the build's verification missed. It is sound HERE for
one reason: the comparison matrix is a continuous, review-grade
instrument for exactly the function being changed. Its 1,444
predictions are frozen Saxon-arbitrated truth; every commit of the
build must keep guard 29 green against them, and the divergence
ledger's double ratchet means the ONLY legal change per bucket is
deleting that bucket's declared lines. What the deferred review
normally catches — the wrong premise — is pre-pinned below as the
two premises a review would interrogate, each turned into a
measurable requirement of the build itself. The review then audits a
finished, fully-instrumented arc at leisure.

**The two premises, pre-pinned:**

- **P1 — 1.0-compat needs the leniency.** The boolean→numeric
  promotion and the number-coercion the buckets remove are XPath 1.0
  behaviour, and `*xpath-1.0-compat*` / the `backwards` sets depend
  on them. Every bucket that removes a leniency must GATE it on
  compat, not delete it — and the `backwards`/`forwards`/`version`
  set counts are the per-bucket check (survey covers them; watch
  them by name).
- **P2 — general `=` over an incomparable pair is XPTY0004, not
  false.** §3.7.2 reduces general comparison to value comparison
  after conversion, so an undefined pair errors. This is the 632-
  cell bucket's spec reading, already Saxon-arbitrated cell-by-cell
  in the matrix — the arbitration IS the review of P2.

**Phase 0 — instruments (DONE):** matrix + guard 29 + ledger
(e7f9ee0), survey10 baseline, CRAP artifact + §18 numbers, the
requisite figure (36).

**Phase 1 — mechanism, zero behaviour change.** Move the B.2
transcription into the ENGINE (src/types or src/eval) as the one
table; `test/compare-matrix.lisp` imports it instead of holding a
copy (one transcription, or two that drift — the naming lesson).
Rewrite `xpath-value-compare`'s dispatch to consult it: op-class ×
(effective-family, effective-family) → handler. Exit criterion:
guard 29 still reports EXACTLY 658 declared divergences (zero
behaviour change), ceilings unchanged, survey delta zero-rose, CC
of the rewritten function reported against the 36. This phase
carries no semantic risk by construction.
▶ **Correction, measured at phase 1's end (2026-08-24):** this
section originally said phase 1 "is where the CC-63 collapses
toward the requisite number". It is not, and cannot be. The legacy
arms ARE the excess complexity, and zero-behaviour-change means
every one of them stays — CC came out of phase 1 at **63,
unchanged**, with the mechanism costing 10 more in two small named
helpers (B2-OPERAND-FAMILY 6, B2-COMPARABLE-P 4). The collapse is a
phase-6 outcome, banked only when bucket 6 lets the fallback arms
go. Phase 1's real deliverable is the ANSWERABILITY: the table is
now one object the engine dispatches on and the matrix measures
against, and guard 29 checks every gate that the two read it
identically.

**Phases 2–6 — the buckets, smallest blast radius first, one commit
each:**

| # | Bucket | Cells | Change |
|---|--------|-------|--------|
| 2 | duration order over-acceptance | 16 (§20 said 10 — a truncated sample, corrected by the ledger's own count) | refuse ord on xs:duration and cross-duration pairs — DRAINED |
| 3 | untyped ord leniency (value) | 4 | §3.7.1: untypedAtomic → xs:string in VALUE comparison's ord path |
| 4 | boolean⇄numeric silent answers | 4 | gate the boolean→numeric promotion on `*xpath-1.0-compat*` (P1) |
| 5 | binary order (item 25) | 8 | op:hexBinary-less-than / op:base64Binary-less-than, octet-lexicographic |
| 6 | eq-answers-false fallback | 632 | no-method eq → XPTY0004 (P2), compat-gated (P1) |

Per-bucket protocol, no exceptions: regenerate the divergence ledger
and READ the diff — it must ONLY delete that bucket's lines;
falsify by restoring the old arm and watching those exact cells
diverge; fast loop; **full survey with per-set delta vs the previous
commit's baseline** (each bucket's survey is its predecessor's
baseline, so a regression is attributed to ONE bucket); gate;
commit. Bucket 6 is last because its 632 cells have the widest
consumer surface (predicates, EBV, keys, sort) — by then buckets
2–5 have proven the mechanism and the survey cadence.

**Phase 7 — close-out, still pre-review:** re-run the CRAP coverage
(guard 29 already exercises the special-eq arms in-gate, so the §18
coverage target should be met by measurement, not assertion);
report final CC vs 36; update §19's buckets to DRAINED; MEMORY +
narrative.

▶ **Phase 7, run 2026-08-31.** Buckets 2 and 5 were found ALREADY
DRAINED at build start — zero declared divergences for either in the
matrix, confirmed by direct probe (`xs:duration('P1Y1D') lt
xs:duration('P2Y1D')` → `:error`; `xs:hexBinary('00') lt
xs:hexBinary('FF')` → `true`) — so phases 2 and 5 shipped no code,
just this record. Buckets 3, 4, 6 landed as three commits
(`406a3e5`, `35a04dd`, `6220e85`); the divergence ledger went
636 → 0. Two defects the matrix could not see (its `:numeric` family
literals are plain integers, and it never generates a function-item
or map cell) surfaced only in the QT3 survey and are fixed in the
bucket 6 commit: `%XNUM-COMPARABLE-P`'s first cut used `XN:XNUM-P`,
whose type excludes `SINGLE-FLOAT`, so every `xs:float` comparison
XPTY0004'd; and a map/function-item operand needs FOTY0013, not the
generic XPTY0004. A THIRD defect was the bucket 6 fix ITSELF, caught
before commit: routing the (T T) `XPATH-EQUAL-P` fallback through
`XPATH-SPECIAL-EQ` alone leaked `LE`/`GE` past their own `B2-LEAK`
guard for g-family/QName-vs-untypedAtomic pairs (12 cells) — fixed by
mirroring the EARLY gate's full eq/ne/ord dispatch a second time,
post-promotion, rather than patching one method.

One pinned test needed correcting, not preserving:
`test/engine-gaps.lisp` gap27's `("3.0" "true() &lt; 2" (:value
"true"))` row asserted boolean→numeric promotion happens
"independently" under strict mode — contradicted by B.2's own
transcription (no numeric/boolean row at all) and by every sibling
`[C] strict untouched` row in the same differential. Corrected to
expect XPTY0004, landed with bucket 4.

CC: phase 1 measured 63 (unchanged from before item 24, by
construction — phase 1 added a mechanism without removing an arm).
Final measurement (`tools/crap-cc-ledger.lisp`, regenerated after
this arc): **`XPATH-VALUE-COMPARE` is 60** against the ceiling of 48
it inherited from an earlier, lower-complexity snapshot — a
reduction of 3 from phase 1, not the collapse toward the requisite
36 this section originally hoped bucket 6 would bank. The reason:
bucket 6 did not delete the legacy permissive arms so much as ADD a
correctness gate in front of them (`%XNUM-COMPARABLE-P`, the FOTY0013
refusal, the second special-eq/order dispatch) — each a genuine
behaviour the now-36-rule dispatch must still encode, so the
REQUISITE variety did not shrink, only the WRONG variety
(`b2-comparable`, still `(declare (ignorable …))`, remains unused —
the one further collapse this arc left on the table: routing the
final dispatch through it directly, instead of the parallel
special-eq/numeric-gate structure built here, is the next CC-shrink
candidate). Ceiling regenerated to 60 alongside this commit — same
"a floor/ceiling only ever catches drift in one direction" lesson
guard 30's card already recorded.

Coverage: not separately captured with a dedicated instrumented run
this session (the standing coverage instrument costs ~4 minutes cold
and four `--include-qt3 t` gate runs were already spent verifying
this arc's correctness). Guard 29 exercises every arm this arc
touched on every gate — 1,570 matrix cells plus the 10,627-case QT3
survey, both green — which is measurement of BEHAVIOUR, not of
instrumented line coverage; the latter is left for the deferred
Fable review to pull if it wants the number.

QT3: 33 rows of `*qt3-known-expected-error-skips*` retired on the
measurement (a fourth commit, alongside the ontology/coverage docs
and `qt3-gap-anchors.md` regeneration `emit-cc-ceilings` and
`qt3-gap-anchors:emit` need after any change to that ledger or to
`src/`'s citation count) — full list and routing in
`memory/narrative/xpty0004-raise-sites-2026-08.md`.

**Model and budget.** Build phases: Opus for phase 1 and bucket 6
(the premise-carrying phases), Sonnet adequate for buckets 2–5
(mechanical against a frozen oracle) — David switches. The Fable
review happens ONCE, after phase 7, and can wait out the 28-hour
window: the matrix keeps the tree honest in the meantime, and a
deferred review of a finished arc reads seven commits with the
instruments' history intact, which is a better audit position than
seven interleaved reviews at 16% budget.

26. **`xpath-type-of` infers a duration's subtype from its FIELDS, not
    its constructed type.** `duration-subtype` (src/types/registry.lisp)
    reads "no years/months ⇒ dayTimeDuration", so every ZERO-LENGTH
    duration reports as `xs:dayTimeDuration` whatever it was built as.
    Saxon-EE arbitrated, three answers INVERTED:
    `xs:yearMonthDuration('P0Y') instance of xs:yearMonthDuration` is
    **false** here and true in Saxon; `… instance of xs:dayTimeDuration`
    is **true** here and false there; `xs:duration('PT0S') instance of
    xs:dayTimeDuration` likewise. The XDM type of a value is the type it
    was CONSTRUCTED as, and the three CLOS classes already carry it
    exactly — the inference is answering a question the class already
    answers correctly.
    ▶ Found while reviewing bucket 2, by guard 29's engine-vs-matrix
    agreement check (the comparison route was patched at
    `b2-operand-family` to classify by class, which restored 1570/0).
    NOT fixed here: `xpath-type-of` feeds `instance of`, casting, `as=`
    coercion and `treat as`, so it is its own item with its own survey,
    not a rider on a comparison bucket. Blast radius is the reason to
    separate it, not a reason to defer it indefinitely.

27. **`fn:min`/`fn:max` accept unordered families.**
    `max((xs:duration('P1Y'), xs:duration('P2Y')))` answers a duration
    where Saxon-EE says FORG0006 — the same "xs:duration has no
    order" fact the comparison algebra's B.2 table already encodes,
    unconsulted here. `XPATH-MIN-MAX-IMPL` (src/fn/sequences.lisp) is
    a FOLD with its own type-promotion-rank machinery, not a flat
    pair dispatch — it does not fit compare-table.lisp's shape
    directly, but its comparability QUESTION (is this family pair
    :ord-defined?) is exactly `xt:b2-defined-p`, reusable without
    rebuilding the fold. `min((true(),false()))` also diverges (ours
    promotes to 0/1, Saxon returns the original boolean) — likely the
    same 1.0-compat gate item 20 bucket 4 already scoped for
    comparison. Measured, not built: reuses `[[design_declared_domain_tables]]`'s item 4 slot.

28. **`CANONICAL-KEY` (src/map/functions.lisp) misses the entire
    g-family and both binary types.** The inverse of item 4's gap: it
    HAS QName/dates/durations/NaN handling, and its own comment
    documents finding and fixing exactly this failure mode for those
    — then stopped. `map:contains(map{xs:gYear('2020'):1},
    xs:gYear('2020'))` and the hexBinary/base64Binary equivalents
    answer FALSE; `map:merge` on two maps keyed by the same gYear
    keeps both entries instead of merging. Found by the Opus review of
    item 4 (2026-08-24), measured end-to-end, not built.
29. **`KEY-TO-HASH-KEY` (src/xslt/instructions.lisp,
    `xsl:for-each-group group-by`/`group-adjacent`) is broken for
    every g-family value, QName, binary, and date/duration.** Measured
    with real stylesheets: grouping three equal gYears produces three
    groups instead of one. Found by the Opus review of item 4.
30. **XQuery `switch` and `group by` have the same identity-fallback
    gap.** `SWITCH-VALUES-EQUAL-P` (src/xquery/eval.lisp) falls to
    `(equal a b)` for anything outside number/string, its own
    docstring admitting it. `APPLY-GROUP-BY-CLAUSE` is worse — it
    hashes the raw key with NO normalisation at all, so even `1` and
    `1.0e0` group apart. Found by the Opus review of item 4.
31. **`STRINGIFY-KEY-VALUE` (src/fn/context.lisp, `fn:key`/`xsl:key`)
    leaks the QName prefix into the stringified key.** Two QNames
    written with different prefixes for the same namespace — which
    `xpath-special-eq` and every other consumer treat as the same
    value — produce different `fn:key` lookups, because the printed
    form (which the prefix is part of) is used as the hash key rather
    than the (namespace, local) pair. Found by the Opus review of
    item 4.

▶ **Item 28 widened (Fable review of the Opus fixes, 2026-08-24):**
the same-map-key-p / canonical-key fix built for the timezone-
PRESENCE exception (both must have a timezone, or neither) is only
HALF of F&O §17.1.1's op:same-key rule for date/time. The other half:
when BOTH sides carry an explicit timezone at DIFFERENT offsets that
denote the same instant (`xs:dateTime('2014-01-01T12:00:00Z')` vs
`xs:dateTime('2014-01-01T13:00:00+01:00')`), they ARE the same key —
measured, both SAME-MAP-KEY-P and CANONICAL-KEY answer FALSE where
the spec requires TRUE, for all three of dateTime/date/time. Not
caught by QT3 (maps-16/17 test presence-mismatch only). Both
functions share this defect — one implementation duplicating the
other's gap, not confirming it — so the item-28 unification should
land the FULL rule (presence-match AND instant-equal-when-both-
present), not just the presence half already built.
▶ Also folded in: XPATH-SPECIAL-EQ's g-family arms (gYear/gYearMonth/
gMonthDay) inherited the SAME implicit-timezone gap at the VALUE
level from the code they were extracted out of —
`xs:gYear('2020') eq xs:gYear('2020Z')` should be TRUE under the
processor's implicit UTC timezone and answers FALSE here; uncovered
by QT3 because op/gYear-equal.xml's fixtures all use uniform-Z
literals. GDAY-EQUAL-P/GMONTH-EQUAL-P's docstrings claimed this
normalization already happened and did not; docstrings corrected,
2026-08-24, the behaviour itself deferred to this same item.

**Items 28–31 share one shape**: each is a hand-rolled equality/
hashing dispatch outside the three (now four) already unified by
XPATH-SPECIAL-EQ, each with its own PARTIAL family coverage that
drifted independently. `test/compare-matrix.lisp` cannot see any of
them — it drives only XPath comparison-operator expressions. The
declared-domain-tables card notes this: the next instrument
investment is a second cell-shape reaching these consumers (map keys,
grouping keys, `xsl:key`), not more rows in the existing comparison
table.

32. **NaN against min-side ordered facets.** Measured while fixing
    item 2's F7 (INF/NaN as a facet VALUE, not just a bound):
    `'NaN' castable as` a type restricting xs:double with
    minInclusive/minExclusive answers TRUE in Saxon-EE, while
    maxInclusive/maxExclusive answer FALSE — asymmetric, not "NaN is
    exempt from ordered facets" uniformly. This engine currently
    treats NaN-as-value as failing all four (defensible — NaN is
    unordered — and matches Saxon on the max* half), which is
    RIGHT for max*, unmeasured-against-spec-text for min*. Not
    hard-coded on a Saxon quirk without checking XSD 1.1 Part 2's
    own wording first; scoped rather than guessed.

33. **`fn:data`/`fn:string` share cast-value's map/array FOTY0013 gap
    (found while fixing item 2's F2, not fixed here).** `fn:|data|`
    (src/fn/context.lisp) and `fn:string` both fall through to
    `(t item)`/similar for maps and arrays, leaking raw Lisp print
    representations the same way CAST-VALUE did:
    `data(map{1:2})`/`string(map{1:2})` → the hash-table object,
    where Saxon-HE raises FOTY0013/"a map has no string value";
    `string([1,2])` similarly, where Saxon raises "an array has no
    string value"; `data([1,2])` should FLATTEN to the sequence
    `(1, 2)`, not print the raw vector. This is the SAME root defect
    (maps/arrays never got the atomization-boundary treatment nodes
    did) reaching much further than casting — `fn:data`/`fn:string`
    are used everywhere. Deliberately NOT fixed alongside item 2:
    the blast radius belongs to its own change, not a casting-
    matrix commit. CAST-VALUE's atomize-array/raise-FOTY0013 logic
    (item 2's F2 fix) is the template to reuse.

34. **The enumeration facet compares PARSED values against RAW
    STRING entries via bare `equal` (src/xsd/facet-compiler.lisp,
    `compile-enumeration-validator`).** `(equal 7 "7")` is NIL --
    every numeric-typed `xs:enumeration` facet has been silently
    broken since it was written, for any value that reaches it
    already parsed as a number. Invisible until item 2's F1 fix gave
    decimal/float/double their first-ever `*xs-builtin-parsers*`
    entry (src/xsd/simple-type-strictness.lisp): before that, any
    union member restricting one of those three primitives failed at
    :no-lexical-parser before the enumeration facet was ever reached,
    so the comparison bug had no numeric input to fail on. Measured
    causing exactly one regression, `as-3102e` (W3C xslt30-test): a
    union member `derived-float-Type` (float, enumeration includes
    "7") now successfully PARSES "7" as the integer 7, then the
    enumeration facet rejects it comparing `7` against the string
    `"7"` -- where the union's OTHER, non-numeric member also
    legitimately fails, so the whole union now (wrongly) rejects a
    value XSD accepts. docs/xslt30-driver.lisp's `as` ceiling raised
    60->61 for this one, explained case; `import-schema` ceiling
    LOWERED 94->93 in the same commit (import-schema-147, which
    EXPECTS the XTTE1510 this same fix now correctly raises) -- net
    zero across the two sets, both explained, not a wash assumed.
    Fix (not built here, scope only): thread each type's own
    `xs-builtin-parser` through `compile-enumeration-validator` so
    raw enumeration values are parsed ONCE at compile time and
    compared with type-appropriate equality (`=` for numerics,
    `string=` for strings, etc.), not left as raw strings compared
    via `equal` against whatever representation validation happens
    to hand it.
    ▶ **Correction (Fable's final assessment of item 2, 2026-08-24):**
    "invisible until F1" is wrong for the INTEGER family specifically
    -- `("integer" . parse-integer)` was in `*xs-builtin-parsers*`
    long before this session, so integer-typed enumerations have
    ALWAYS reached this same broken comparison, with no dependency on
    F1 at all. Measured directly: `(compile-enumeration-validator
    '("1" "22" "333"))` answers NIL for the integer `22` and T for
    the string `"22"`; end to end, `'22' castable as` a type
    restricting xs:integer to `{1,22}` answers **false** where
    Saxon-EE answers **true**, and `xsl:attribute` validation of a
    valid integer-enum value errors. Longstanding, not a regression
    from this session's work -- but the fix and its test coverage
    must span every family with a real `*xs-builtin-parsers*` entry
    (integer included), not only decimal/float/double.

## §21. Declared-domain-tables item 1: SPARQL comparison (%RDF-COMPARE)

Built 2026-08-24 on branch `typing-rung-item24`. Full account in the
narrative (`narrative/typing-rung-2026-08.md`, "Item 1 build: SPARQL
comparison"); this section is the pointer + headline numbers.

- `src/sparql/dispatch/rdf-compare-table.lisp` (NEW): the docstring
  decision table in `equality.lisp` transcribed as data. 21 declared
  rows (20 as built; the Opus review below added `:IDENTITY`) = the
  requisite variety CC 102 is answerable to (vs. B.2's 36
  at CC 63, casting's 477 cells at CC 69 — the smallest requisite
  count of the three built so far, consistent with %RDF-COMPARE
  having no operator-composition algebra: one dispatcher, three thin
  entry-point shims, not six composed operators).
- `test/rdf-compare-matrix.lisp` (NEW), guard 31: 52 cells, 52/52,
  21/21 row coverage (47/20 as built). NO LIVE ORACLE (no Jena/rdflib on this host) —
  an engine-vs-table agreement check backstopped by the DAWG suite,
  not a Saxon-style arbitration; documented explicitly so this isn't
  read as the stronger guarantee guard 29/30 carry.
- **Bug found and fixed**: `XNUM:XPATH-DECIMAL` (the atomized
  xsd:decimal wrapper) fails `NUMBERP`; `%RDF-COMPARE`'s numeric hot
  path never recognised it. `?x = ?y` over one signalled
  `SPARQL-TYPE-ERROR` instead of answering — for a decimal literal, a
  decimal cast, and any division result. Fixed in
  `NUMERIC-TYPED-LITERAL->NUMBER` (equality.lisp); required a new
  `xnum` local-nickname in `src/sparql/package.lisp`.
- Side finding, not fixed: the gate's SPARQL DAWG coverage is 11
  cases (the gate's own comment calls this "THIN"); the module's
  CLAUDE.md claims "410/410" — a full W3C manifest tree exists on
  disk (`test/rdf-tests/sparql/sparql11/`) but isn't wired to the
  gate's runner. Candidate followup, not built.

### Opus review of f5de599 (2026-08-24)

Findings, all reproduced in a live image before being fixed:

- **`:IDENTITY` was an undeclared row.** `%RDF-COMPARE` line 251's
  `(eq a b)` short-circuit is the only arm that answers for a value
  no other arm recognises — an `xnum` `:NAN` / `:+INF` keyword, an
  `XT:TYPED-VALUE`, an `XNUM:XPATH-DECIMAL` under `:rdfterm`. A
  differential sweep of 3042 shape-pairs found engine `:EQUAL` vs
  declared `:INCOMP` on all six. Declared as row 21, in the cond
  ladder's own position (after `:NUMERIC`, before `:NUMERIC-MIXED`).
- **`RDF-TERM-SHAPE` classified `XNUM:XPATH-DECIMAL` as `:NUMBER` in
  both modes.** In `:rdfterm` mode `%RDF-COMPARE` does no coercion
  and `NUMBERP` is false for a struct, so the walker called `CL:=` on
  it: `TYPE-ERROR` on 28 of those 3042 pairs. Shape classification
  must model what the dispatcher recognises, not what the value means.
- **The atomized-cell exclusion from `RDFTERM-EQUAL-P` was a coverage
  gap, not a scoping decision.** Its stated ground — sameTerm's
  `!term` shadow args are never atomized — is false: `SHADOW-ARG-IF-
  VARIABLE` guards on `(stringp (second arg))` while `PARSE-XPATH`
  emits `(:variable SYMBOL)`, so the term-shadow rewrite never fires
  on the string-parse path. All four entry points now run on all cells.
- **The matrix's own `KIND-RANK` did not mirror `%KIND-RANK`**, though
  its docstring said so: it classified in `:value` mode where
  `SPARQL-ORDER-COMPARE` hands `%CROSS-KIND-ORDER` the RAW term. The
  `:NUMERIC-MIXED` cell passed only because its two operands' print
  forms happen to order the way the wrong ranks do.
- **The independently re-derived pre-coercion dropped an `or`.**
  `%RDF-PRE-COERCE-VALUE-MODE` returned the date parser's result
  directly; `%RDF-COMPARE` runs `DATE-FAMILY-LITERAL->STRUCT`'s through
  `(or … a)`. `PARSE-DATE` answers NIL *without signalling* for
  `"2024-13-45"` (its dateTime and time siblings signal instead), so
  the term classified `:UNBOUND` and the table predicted `:INCOMP`
  where the engine answers `:EQUAL` (same lex) or `:LESS` (against a
  well-formed date). Independent re-derivation has to mean the same
  contract re-derived, not a different one.
- **`+RDF-COMPARE-SHAPES+` claimed to be exhaustive and was not** —
  `RDF-TERM-SHAPE` returns `:UNRECOGNISED`, which the list omitted.
- **The decimal bug was wider than reported.** Not only an
  integer-valued decimal literal: a `xsd:decimal(...)` cast and — far
  more commonly — DIVISION produce the same wrapper, so plain
  `FILTER(?x/2 = ?y/2)` was a type error on every solution. Verified
  by restoring the pre-fix definition in a live image.

Guard 31: 52 cells, 52/52, 21/21 rows. Not fixed, logged as followups:
the inert term-shadow rewrite (two real `sameTerm` bugs follow from it
— `"5"^^xsd:integer` vs `"05"^^xsd:integer` answers TRUE, two equal
`xsd:decimal` bindings answer FALSE), and `"NaN"^^xsd:double =
"NaN"^^xsd:double` answering TRUE — a §17.3 bug the table AGREES with
rather than catches, and the sharpest illustration of what the missing
oracle costs.

### Fable closing assessment (2026-08-24)

Verified independently (live image, cold-loadable state):

- **Instrument reproduces.** `check` 52/52, `check-coverage` 21/21,
  requisite variety 21. My OWN differential sweep — a 64-value pool I
  chose independently of Opus's (bignums, negative rationals, non-finite
  double lexicals `NaN`/`INF`/`-INF`, malformed dates, empty strings,
  case-varied lang tags and bnode labels, atomized shapes, two custom
  datatype IRIs) — crossed with itself in both modes: 8192 core-dispatcher
  pairs, **0 diffs, 0 crashes**; a second sweep across all three real
  entry points (`sparql-order-compare`, `rdfterm-equal-p`,
  `sparql-value-equal` incl. type-error translation), 4096 pairs, **0
  diffs**. Opus fixed the CLASS, not the six instances.
- **All six Opus fixes hold.** Finding 1 (`:IDENTITY` position): analysed
  — `eq` ⟹ same object ⟹ every verdict reflexive ⟹ `:equal`, which is
  always correct; the only non-reflexive verdict (`lang-diff` → `:less`)
  requires two distinct objects, so the row can never mask a
  different-answer arm; engine and table short-circuit identically, so
  the agreement check is undisturbed. Solid. Finding 3 (inert shadow
  rewrite): reproduced by parsing a real `sameTerm(?x,?y)` FILTER — the
  AST carries `(VARIABLE x)` with a SYMBOL second element, so
  `(stringp (second arg))` is false and the rewrite never fires. Opus's
  causal story is correct, not merely correlated. Finding 6 (division):
  `FILTER(?x/2 = ?y/2)` over equal decimals returns 1 row, no
  type-error, against the current post-fix code. Solid.
- **The three logged followups are all real** (reproduced end-to-end
  through `read-turtle-from-string` + `eval-s-sparql`):
  `sameTerm("5"^^int,"05"^^int)` → 1 row (TRUE; must be FALSE);
  `sameTerm` over two equal `xsd:decimal` → 0 rows (FALSE; must be
  TRUE); `"NaN"^^double = "NaN"^^double` → 1 row (TRUE; must be FALSE).
  Scoping upheld: the two sameTerm bugs share one root (the inert
  term-shadow rewrite) whose fix changes behaviour for EVERY term-aware
  builtin (`+sparql-term-aware-builtins+`), so it is genuinely a separate
  parser arc; the NaN bug needs new declared rows for non-finite doubles
  plus its own falsify/gate cycle. Correctly out of item 1.

**NEW — critical, and the reason a second pass earns its keep here.**
`numeric-typed-literal->number` (equality.lisp) — the very function this
item edited, and the widest of ~13 SPARQL sites doing the same — calls
`read-from-string` on the literal's lexical form WITHOUT binding
`*read-eval*` to nil. With `*read-eval*` at its default T, a `#.` reader
form in the lexical value EXECUTES. Confirmed end-to-end: a Turtle
document

```
ex:s ex:p "#.(setf cl-user::*pwned* :RCE-VIA-TURTLE)"^^xsd:integer ; ex:q "5"^^xsd:integer .
```

parsed with `read-turtle-from-string` and queried with
`FILTER(?x = ?y)` set `*pwned*` — arbitrary code execution from
untrusted RDF data, no privilege required. The same class is reachable
via arithmetic (`eval.lisp`), ORDER BY, `str`/numeric builtins
(`builtins.lisp`), EBV (`ebv.lisp`), and DISTINCT keying
(`solution-compare.lisp`). The codebase already KNOWS this footgun —
`src/graph/facts.lisp` and `src/form-schema/validator.lisp` bind
`*read-eval* nil`, and `design_typed_reader_convergence.md` governs it —
the SPARQL lexical-form parsers simply fell through it. Pre-existing (the
`read-from-string` predates item 1; f5de599 edited the arm above it),
NOT introduced here, and NOT folded into item 1: it is an engine-wide
security sweep with its own required guard/fuzz proof that `#.` is inert,
and it should be prioritised. **Filed as a followup; belongs with
`backlog_security_hardening`.**

This is the sharpest possible confirmation of the confidence caveat Opus
raised. Item 1's instrument is an engine-vs-table AGREEMENT check, not a
conformance oracle and not a safety audit: by construction it cannot see
the NaN conformance bug (table and engine agree while both are wrong) OR
the RCE (which lives in the pre-coercion's use of `read-from-string`,
below the table's abstraction). Its claims must be read more sceptically
than items 4/2's Saxon-arbitrated ones — and the "410 / 410" figure the
module README carried was doing quiet work propping up a confidence the
real 11-case backstop does not earn, so it is corrected as part of this
close (README now states the gate runs 11 curated cases; the full
manifest tree is present but unwired).

**Verdict: item 1 CLOSED.** The transcription is faithful and
independently re-verified; the six fixes hold; the three deferred
conformance bugs are real and correctly scoped out; the correctness
guarantee is honestly documented as weaker than the Saxon-arbitrated
items. Closing carries three documentation/followup obligations, all now
discharged or filed: README corrected, RCE filed as a high-priority
security arc, NaN + sameTerm bugs remain the ranked SPARQL followups.
The branch stays open for items 3 (arithmetic) and 5.

## §22. Followup fix: the term-shadow rewrite was inert

Fixed 2026-08-24, off the ranked order (item 1's own followup
task_e40da78a, handed back to this session fully diagnosed). Full
account in the narrative ("Followup fix: the term-shadow rewrite was
inert").

`SHADOW-ARG-IF-VARIABLE` (`src/sparql/parser/main.lisp`) and
`COLLECT-VARIABLE-REFERENCES` (`src/sparql/eval/eval.lisp`) both
guarded on `(stringp (second arg))` for a `(:variable NAME)` IR node;
every real (unprefixed) SPARQL variable interns to a SYMBOL at lex
time, so the guard never matched and the shadow rewrite was dead code
for the whole lifetime of the mechanism — `sameTerm` and every other
`+SPARQL-TERM-AWARE-BUILTINS+` call received the ATOMIZED binding,
not the raw RDF term. Fixed both sites; stamped
`@grammar/SPARQL-term-shadow` per the parser module's anchor
convention.

Fixing it surfaced a second, previously-masked bug: raw xsd:boolean
literals had no dedicated shape in `%RDF-COMPARE` (only
`ATOMIZE-FOR-XPATH`'s pre-atomized keyword did), so `"0"` and
`"false"` — the same boolean value — compared unequal once EQ/NE
started receiving the raw term. Fixed with a third independent
pre-coercion (`BOOLEAN-TYPED-LITERAL->KEYWORD`), mirrored in
`rdf-compare-table.lisp` after guard 31 caught the table falling out
of step. `%RDF-COMPARE`'s CC moved 102 → 104 (ledger regenerated);
guard 31's cell count moved 52 → 53, rows unchanged at 21.

Verified against the W3C open-eq family
(`sparql/sparql10/open-world/manifest.ttl`, run via `RUN-MANIFEST`
with `:only-approved nil` — not wired to the gate): 13/18 before the
fixes, 17/18 after (confirmed via `git stash`, not assumed). The one
remaining failure, `date-1`, is `mf:requires mf:XsdDateOperations` (an
explicitly optional xs:date timezone-comparison feature) and was
identically broken before this fix — pre-existing, logged as a
candidate followup, not chased here.

Also measured, not fixed: `RUN-MANIFEST` has no `mf:include` support,
so the top-level `sparql/sparql11/manifest-all.ttl` silently reads 0
entries. Sharper than §21's "full manifest tree present but unwired"
— it is not just unwired, the entry point that would wire it cannot
follow the top-level manifest's own include structure. Same followup,
now more precisely scoped.

Gate: 224773/0/2706 GREEN.

## §23. Followup fix: NaN / INF SPARQL equality

Fixed 2026-08-24, off the ranked order (item 1's second followup,
task_b2e04911, handed back fully diagnosed). Full account in the
narrative ("Followup fix: NaN/INF SPARQL equality").

`"NaN"^^xsd:double = "NaN"^^xsd:double` answered TRUE — §17.3 routes
two xsd:doubles to op:numeric-equal, for which NaN=NaN is FALSE
(F&O 10.4). `NUMERIC-TYPED-LITERAL->NUMBER`'s `READ-FROM-STRING`
cannot read "NaN" / "INF" / "-INF" (valid XSD 1.1 lexical forms), so
the literal stayed opaque and compared by lex. **The declared table
had the identical gap and agreed with the wrong engine answer** —
guard 31's 52/52 green never saw it, exactly the blind spot this
file's own "NO LIVE ORACLE" section names.

Fixed with `XNUM:PARSE-XNUM` (reused directly, not re-implemented —
general infrastructure, not the buggy coercion under audit) at all
three implicated sites: `equality.lisp`'s pre-coercion + a new
IEEE-754-aware comparator; `eval.lisp`'s `ATOMIZE-FOR-XPATH`
double/float branches (the user asked explicitly; same bug, same
fix); `rdf-compare-table.lisp`'s independent re-derivation + a new
declared row `:NUMERIC-NAN` (F&O 10.4.4's NaN carve-out is its own
normative sentence). Side effect: also removes one instance of the
`READ-FROM-STRING` + unbound `*read-eval*` pattern the RCE followup
(task_554873af) is about — that followup's remaining ~12 sites are
unaffected, still open.

Verified against the full reproduction (eq/ne/order over NaN, INF,
-INF); guard 31 now 62 cells / 22 rows, 22/22 covered; falsified by
stubbing the new comparator (not the table) under `UNWIND-PROTECT`.

Gate: 224774/0/2706 GREEN.

## §24. Followup fix: RCE via READ-FROM-STRING (security)

Fixed 2026-08-24, off the ranked order — the most important followup
from item 1's close (task_554873af), handed back fully diagnosed and
reproducible. Full account in the narrative ("Followup fix: RCE via
READ-FROM-STRING") and `backlog_security_hardening.md`'s "Done
(2026-08-24)" section.

Untrusted RDF/Turtle data containing a typed literal like
`"#.(setf ...)"^^xsd:integer` executed arbitrary Lisp the moment it
reached an equality comparison, aggregate, `ORDER BY`, EBV check, or
numeric cast — `read-from-string` on the literal's lexical form with
`*read-eval*` at its CL default of T, across ~10 remaining SPARQL call
sites (two of the originally-reported sites were already fixed as a
side effect of the NaN/INF followup, §23). All switched to
`XNUM:PARSE-XNUM` — immune by construction, no CL reader involved —
except one JSON-number site fixed with a direct `*read-eval*` binding.
Audited five non-SPARQL sites; two are real but process only the
project's own trusted source/schema files, documented as such.

**Durable fix**: guard 32 feeds a `#.`-bearing literal through every
fixed coercion function directly plus two full SPARQL-query paths,
with `*read-eval*` at its ordinary value — deliberately not bound to
NIL by the guard itself, so a regressed site's payload would actually
fire and get caught. Falsified by reverting one site under
`unwind-protect`; confirmed the guard catches it.

Found and filed separately (not fixed here): `SUM`/`AVG` silently
exclude `xsd:decimal` values from aggregation (`task_2178bf17`) — a
correctness bug surfaced while testing, unrelated to the RCE.

Gate: 224788/0/2706 GREEN.

## §25. Review of the three followup commits

Reviewed 2026-08-24 (aca1260 term-shadow, f18c6ca NaN/INF, 4b0ac4b
RCE — all three built in the same session, so reviewed with the arc's
standing assumption that a build's own verification misses something).
Full account in the narrative ("Review of the three followup
commits").

Two real defects found, both in the review's own subject matter:

- **`"Infinity"` over-accepted.** Swapping `READ-FROM-STRING` for bare
  `XNUM:PARSE-XNUM` in the security sweep silently widened the lexical
  space at ~10 sites: `PARSE-XNUM` accepts the Java-style `Infinity`
  spelling, XSD 1.1 §3.3.5 does not, and `READ-FROM-STRING` had been
  *accidentally strict* (it can read no non-finite spelling at all).
  Third recurrence of this exact leniency. Fixed with one shared
  narrowing wrapper, `PARSE-XSD-NUMERIC-LEXICAL`; the declared table
  re-derives the rule independently, as its discipline requires.
- **NaN ordering was inconsistent, not arbitrary.** `COMPARE(a,b)` and
  `COMPARE(b,a)` both answered `-1` for two NaNs — undefined behaviour
  for `CL:SORT`, observable as `ORDER BY` returning NaN rows in
  reverse input order. Fixed by making the walker return the
  `:UNORDERED` verdict the table had already been *declaring* for
  `:NUMERIC-NAN` (equal→NIL, `!=`→T, order→0 tie).

One suspicion investigated and dismissed: the float-type change from
`PARSE-XNUM` is real but not observable — type-closure through
`DATATYPE(ABS(?f))` is intact.

**The measurement that mattered.** Sweeping all 24 sparql10 leaf
manifests at three commits (via `git stash` + checkout, not assumed):
261 pass before the arc → 280 after → 280 with the review fixes,
identical failure set. The three commits fixed **19 W3C conformance
tests**, including the whole term-aware-builtin family, and the gate
saw none of it.

**Guard 33** now wires those 24 manifests (283 cases, 267 ms) with a
two-directional ratchet and three pre-existing failures declared by
name — closing the thin-backstop weakness (11 gated cases, not the
410 the README once claimed) that item 1's whole correctness argument
rested on. Falsified by neutering `RDFTERM-EQUAL-P`; it fired and
named the three `sameTerm` cases. Does **not** cover sparql11:
`RUN-MANIFEST` still cannot follow `mf:include`.

Gate: 224791/0/2706 GREEN.

## §26. Followup fix: SPARQL aggregates dropped every simple-variable binding (task_2178bf17)

Reported as "`NUMERIC-COERCE-ONE` doesn't recognize `XNUM:XPATH-DECIMAL`,
so `SUM`/`AVG` silently exclude `xsd:decimal`" with a live repro
(`SUM("3.5"^^xsd:decimal)` = 0). The diagnosed mechanism was wrong:
`ATOMIZE-FOR-XPATH` does not wrap `"3.5"` in `xpath-decimal` at all
(`PARSE-XNUM` returns a double-float, which fails the struct's
`RATIONALP` wrapping gate), and `NUMERIC-COERCE-ONE` already parsed
the raw literal correctly (`7/2`, confirmed directly).

The real bug, traced upstream through `compute-aggregate`: shared
helper `EVAL-FORM-ON-SOLUTION`'s `(:variable form)` fast path
consulted the solution alist with `(second form)` unnormalized — a
SYMBOL (`parse-xpath` interns unprefixed SPARQL variables via
`EQNAME:NAME-SYMBOL`, the same class of gap
`@grammar/SPARQL-term-shadow` fixed for term-aware builtins) against
an alist keyed by STRINGS, under `equal`. Every simple-variable
aggregate was broken: SUM=0, AVG=0.0, MIN/MAX=NIL, COUNT(?x)=0,
GROUP_CONCAT="". Plain `ORDER BY ?x` was accidentally spared (its
parser path builds the string form directly, bypassing `parse-xpath`
for the bare-var case) — `ORDER BY (?x)`/`ASC(?x)` were not.

Invisible to guard 33: SPARQL 1.0 has no aggregates. Fixed three
things, each falsified under `unwind-protect` (revert, reproduce,
restore, reconfirm): `EVAL-FORM-ON-SOLUTION`'s normalization (root
cause), plus the originally-requested `xpath-decimal-p` clauses in
`NUMERIC-COERCE-ONE` and `NUMERIC-LESS-P` — real, but for a narrower
case than reported (integer-valued decimal lexicals reaching a
*compound* aggregate expression like `SUM(?x + 0)`, not the simple
`SUM(?x)` case in the original repro).

**Guard 34**: `sparql11/aggregates/manifest.ttl` turned out to be a
reachable leaf despite sparql11 being otherwise unwired. Measured
11/47 pass pre-fix, 38/47 post-fix (unwind-protect, not assumed) — a
27-test jump the gate had never seen. Wired with the same
declared-failure ratchet shape as guard 33 (9 pre-existing COUNT/
GROUP-BY gaps, out of scope here).

Guard 33 caught its own stale entry as a side effect: `expr-ops/Unary
Plus with various datatype` now passes (the `NUMERIC-LESS-P` clause),
so it was removed from `+GUARD33-DECLARED-FAILURES+` per the ratchet's
own rule — not chased deliberately.

Full account: narrative `typing-rung-2026-08.md`, "task_2178bf17".

Gate: 224794/0/2706 GREEN (fresh cold run + clone-gate staged-state
verification, identical totals). Commit 5d3c902.

## §27. Review of §26 — the declared list's labels were wrong for 7 of 9

Reviewed 2026-08-25 under the arc's standing assumption. The fix held:
every other consumer of the solution-alist boundary
(`ALGEBRA-EVAL-GRAPH`, `EVAL-CONSTRUCT-QUERY`, `GROUP-KEY-BINDING`,
`BUILD-AGGREGATED-SOLUTION`) takes its variable name from a
parser-native `(:var "x")` form — strings throughout — so only
`EVAL-FORM-ON-SOLUTION` sat on the `parse-xpath` symbol boundary and
the blast radius was correctly bounded. The asserted-but-untested
`ORDER BY (?x)` / `ASC(?x)` / `DESC(?x)` claim was verified live (all
sort correctly).

The defect: `+GUARD34-DECLARED-FAILURES+`'s docstring — and §26's
"9 pre-existing COUNT/GROUP-BY gaps" line above — labeled all nine
entries as aggregate-semantics gaps without examining them. They are
three unrelated classes: **five** are `mf:NegativeSyntaxTest11`
(deliberately-illegal queries our parser fails to REJECT — §18.2.4.1
projection restriction); **two** error on a missing SPARQL Results
JSON (`.srj`) reader in `results.lisp` — infrastructure, not
semantics; only **two** ("GROUP BY with a function",
"COUNT(DISTINCT *) with GROUP BY") are genuine evaluation failures,
and `GROUP BY (expr AS ?var)` works on simple data, so those are
data-specific and remain unexamined. Docstring corrected (data
unchanged); both actionable classes filed as task chips. The
mislabel is the "410/410" failure mode in miniature: a declared list
whose labels imply understanding nobody had.

## §28. Declared-domain-tables item 3 scope — arithmetic (scoped 2026-08-25)

Scoped after the 2026-08-25 review found items 3/5 ranked, not
scoped. Measurement first, and the measurements overturned the card.

**The card's CC arithmetic was wrong.** It claimed 92 CC
(`BINARY/` 28 + `XNUM-POW` 40 + `XNUM/` 24). Measured:

- **`XNUM/` was dead — conclusion right, method wrong, and the
  review's own "correction" of it was wrong too.** Three passes,
  recorded because the sequence is the lesson:

  1. *Scoping (original):* "dead — zero callers anywhere in src/".
     The sweep covered `src/` only; the sentence stated an
     unqualified conclusion. Right answer, insufficient evidence.
  2. *Review:* found `XNUM/` and `XNUM-MOD` referenced from
     `test/qt3-driver.lisp:521/533` and concluded the claim was
     false — "the QT3 driver evaluates div/mod through the legacy
     layer". **Also wrong.** It checked whether the symbols were
     REFERENCED without checking whether the referencing function
     was REACHABLE — the same assert-without-deriving failure the
     review was itself cataloguing.
  3. *Verified (task_5f1e1859 / 0cd4468, re-confirmed independently
     against the pre-deletion tree):* those references sit inside
     `qt3-driver.lisp`'s own ~325-line `eval-xpath-ir`, a legacy IR
     evaluator predating the real path (`eval-qt3-test-expr` →
     `xeval:evaluate-xpath`), with **zero references outside its own
     recursive body**. Dead code, holding dead code alive by
     compile-time reference only. Nothing ever evaluated through it.
  4. *The sweep orphaned its own neighbours (160e6aa, d361a6b).*
     Deleting the shadow evaluator made `XNUM<=`, `XNUM>` and
     `XNUM>=` dead — they had been reachable only from it. The
     original sweep enumerated the family it was told to check
     (`xnum+ - * / mod`) and never re-derived reachability on the
     POST-deletion tree, so three functions went from live to dead
     inside the commit that was removing dead code, and survived it.
     One step past pass 2's lesson: not only is "referenced" ≠
     "reachable", but **"reachable before" ≠ "reachable after"** —
     a deletion rewrites the graph it was derived from, so the
     question has to be asked again on the result. `XNUM-ABS` fell
     out alongside, dead before the sweep rather than orphaned by
     it. `XNUM=` / `XNUM<` stay: `src/eval` and `src/fn` reach them.
  5. *Assessment (2026-08-25, later the same day):* 0cd4468 was
     **stranded on its worktree branch** (`claude/wizardly-lewin-*`)
     and never reached `typing-rung-item24` — while this section,
     the design card, and MEMORY all recorded the deletion as done.
     `xnum/` and the shadow evaluator were still in the primary
     branch's tree. Re-landed as cherry-pick **1c22277** (clean
     apply; its base 842b081 predates the 1f0d87e/5768d40 arithmetic
     fixes, so the combination needed its own full verification —
     cold gate GREEN 224,822/0/2,688; the pass+skip total differs
     from 5768d40's record by exactly the one deleted XNUM/ ledger
     check). A distinct failure from the three before it: the work
     was right, the verification was right, and the RECORDING outran
     the merge.
  6. *Pulled complete (2026-08-25):* the branch's remaining three
     commits — 160e6aa, d361a6b, and the corpora-refusal gate guard
     d851031 — cherry-picked as 08e39d9 / c7c5585 / 609c9b9. Cold
     gate on the combination (their first run alongside b75ecf4's
     arithmetic gating) GREEN 224,822/0/2,688: pass+skip identical
     to the pre-pull total, so no coverage was traded. Deletions
     re-verified independently post-pull — `XNUM-ABS` / `XNUM<=` /
     `XNUM>` hold zero references (the package.lisp hits are the
     explanatory comment), `XNUM=` / `XNUM<` still reached from
     `src/eval` and `src/fn`.

  The durable finding is the MECHANISM, not the verdict: a dead
  subsystem can keep another alive against a reference sweep, so
  "is it referenced?" and "is it reachable?" are different questions
  and only the second one answers "is it dead?". Both layers deleted
  together in 0cd4468 (554 lines), which also retired the
  deprecation-tripwire scaffolding that existed to catch callers
  that had already all gone. Live ENGINE surface: 68 CC.
- **The 68 live CC is ~90% SPECIAL-VALUE handling, not family-pair
  dispatch.** `XNUM-POW` is near-entirely a transcription of F&O
  math:pow's IEEE special-case rule list (its docstring is already a
  prose table) — with one genuine computation branch, negative base
  with integer-valued exponent computing `sign × |x|^|n|`, so
  "pure transcription" (original wording) overstated it. `BINARY/`'s
  ladder is NaN/INF pairs, signed zeros, per-type div-by-zero; the
  promotion "lattice" (`PROMOTE-PAIR`) is three cond arms.
- **The actual B.2 family-pair dispatch is ledger-invisible**: CLOS
  generics in src/eval/eval.lisp — `XPATH-ADD` (8 methods, the only
  one with the type-closure tripwire), `XPATH-SUB` (7), `XPATH-MUL`
  (3), `XPATH-DIV` (4) — split across two homes 2,000 lines apart
  (mul/div at ~3343, add/sub at ~5470). Measured CC (crap:file-defs,
  2026-08-25): ADD 1, SUB 1, MUL 1, **DIV 8** — total 12, all below
  the ledger's threshold of 20, which is WHY they are invisible. The
  original text's "each method CC≈1" was wrong for DIV, whose 8 sits
  almost entirely in the duration÷duration method (the one whose own
  comment records it was answering NaN for every yearMonth ratio
  while outside the gate). 68 special-value vs 12 pair-dispatch is
  the sharper form of this finding, not a weaker one.

**Defect history confirms the re-ranking.** Six known bugs in this
space: math-0103 ×2 (signed zeros in div and mod), fuzz 2026-08-23
×2 (finite÷INF sign, decimal mod falling to the integer branch),
duration÷duration always-NaN (recorded in XPATH-DIV's own method
comment: "the whole set that tests this was outside the gate"), and
one found LIVE BY THIS SCOPING in a 30-second probe of the
fallthrough — see below. **All six sit in special-value or
fallthrough cells; zero in the family-pair happy path** (which QT3's
op/* sets already point-cover: numeric-mod 118, multiply 101,
add-dayTimeDuration-to-date 27, ...).

**The live leak (found 2026-08-25 by this scoping; FIXED same day
in 1f0d87e):** `xs:date('2024-01-01') * 2` → `:-INF`. So did
`2 * date`, `true() * true()`, `xs:QName('a') * 2` — every struct
operand pair under `*`. Mechanism: XPATH-MUL's `(t t)` method falls
to `TM:*`, and BINARY*'s final cond arm was literally `(t :-inf)` —
an operand that is neither finite-numeric nor sign-classifiable
became negative infinity. The first fix (1f0d87e) gated that
catch-all on genuine `infinite-p`, and its own review (5768d40)
found the gate was too narrow and its accompanying claim false.

**Correction (2026-08-25, review of 1f0d87e).** Two sentences above
were wrong, both because the probe set behind them used a FINITE
second operand throughout:

- **"only `*` leaked" is false.** It holds only while the numeric
  operand is finite. Measured: `date + INF` → `:+INF`,
  `date - INF` → `:-INF`, `date + NaN` → `:NAN`, `INF div date` →
  `:-INF`, `date idiv INF` → `0`, and `date mod INF` returns **the
  date itself**. The general defect is broader than a bad catch-all:
  *every* special-value short-circuit tests whether ONE operand is
  special and never validates the TYPE of the other. `*` was simply
  the one whose ELSE branch carried a value dangerous enough to
  notice.
- **Gating only the catch-all is insufficient.** `date * INF`
  survived 1f0d87e — it reaches the sign-of-infinity arm
  legitimately, since one operand really is infinite — and
  `date * NaN` never reached the catch-all at all, being caught by
  the FIRST cond arm. The type question must be settled BEFORE any
  value question: 5768d40 puts the refusal
  (`%REQUIRE-ARITH-OPERANDS`) ahead of the whole cond in `BINARY*`
  and `BINARY/`.

A third defect surfaced on the way, a wrong VALUE in ordinary
arithmetic rather than a missing refusal:
`xs:double('INF') * xs:decimal('2.5')` → `:-INF` (and likewise
`INF div decimal('2.5')`). `XN:POSITIVE-P`/`XN:NEGATIVE-P` test the
raw object and never unwrap, so BOTH are false for a boxed
`xpath-decimal` — its sign is not unknown, merely unread. Written
with the bare literal `2.5` (a ratio, never boxed) the same
expression was correct, which is why it survived. Fixed via
`%SIGN-POSITIVE-P`/`%SIGN-NEGATIVE-P`; same class as the math-0103
signed-zero findings, which makes **seven** known bugs in this
space, not six.

`+ - mod idiv` are left leaking on purpose, filed as task_eab71e23:
`src/fn/sequences.lisp:274` deliberately routes special-value pairs
to `TM:+` for fn:sum/fn:avg, so gating those changes fn:sum's
semantics and wants its own FORG0006-vs-NaN analysis rather than a
reflex fix inside a review. Note also that `XN:XNUM-P` is NOT a
usable guard here — measured NIL for both `single-float` (xs:float)
and `xpath-decimal`.

This is the leak/starvation obligation catching a real conformance
bug BEFORE the table exists — the argument for building 3a, made
by one 30-second probe of a fallthrough it would derive. That the
first fix for it was itself wrong in two ways, and needed the same
probing discipline turned on the fix, is the sharper form of the
argument: the cells a table would derive are exactly the cells
hand-fixing keeps missing.

**An eighth bug, found by the assessment probing the DURATION cells
(2026-08-25, filed as task_28c44be0):**
`xs:yearMonthDuration('P1Y') + xs:dayTimeDuration('P1D')` returns a
combined duration; so does generic
`xs:duration('P1Y1D') + xs:duration('P2D')`. B.2 defines duration
addition only as op:add-yearMonthDurations(yMD,yMD) and
op:add-dayTimeDurations(dTD,dTD) — mixed and generic pairs have no
row and are XPTY0004. Mechanism: XPATH-ADD's
`(xpath-duration, xpath-duration)` CLOS method calls `duration-add`
unconditionally — the method's SIGNATURE admits a pair the declared
table does not, the method-level twin of BINARY*'s catch-all.
XPATH-SUB's duration method (add-of-negate) shares it. Notably
XPATH-DIV's duration÷duration method already carries exactly the
kind-check this needs — the rule exists in the codebase, one
operator over. Every leak so far has been found by probing a
different region of the pair space (structs under `*`; specials as
the second operand; boxed decimals; now duration kinds) — each
probe is a hand-computed row of the closure 3a would derive
mechanically, which is the cost argument for 3a in miniature.

**FIXED 2026-08-25 — commit fe3b102** (`require-matched-duration-kind`
in src/eval/eval.lisp, called from both the XPATH-ADD and XPATH-SUB
duration methods; the identical gap was also found and fixed in
src/fn/sequences.lisp's separate `XPATH-ADD`, the fn:sum/fn:avg fold
function, which raises FORG0006 there per F&O's same-primitive-type
rule). **And the fix falsifies this section's own coverage claim.**

The B.2 reading needed no Saxon oracle: the normative W3C corpus
pins these cells directly, including the bare-`xs:duration` operands
this section was least sure about —

    K-YearMonthDurationSubtract-6:  xs:duration("P3D") + xs:yearMonthDuration("P3Y3M")   -> XPTY0004
    K-YearMonthDurationSubtract-9:  xs:duration("P3Y3M") + xs:dayTimeDuration("P3D")     -> XPTY0004
    K-DayTimeDurationSubtract-6:    xs:duration("P3D") - xs:yearMonthDuration("P3Y3M")   -> XPTY0004

**The gate had these tests all along and could not fail them.**
Before/after cold gate: `qt3-implemented` went 9635 run / 2683 skip →
9665 / 2653, +30 passes converted from skips, every other suite
byte-identical. The 30 are `K-DayTimeDurationSubtract-4..9` and
`K-YearMonthDurationSubtract-4..9` across op/subtract-dayTimeDurations,
op/add-dayTimeDurations and op/subtract-yearMonthDurations.

Mechanism, and it generalises far past this bug:
`test/qt3-driver.lisp:401-403` returns **`:skip`** for an `<error>`
assertion — and that branch is reached only when the expression
returned a VALUE (an expression that raises is matched on the error
path upstream and PASSES). So "spec demands an error, engine returned
a value" is scored `:skip`, never `:fail`. **Every missing-refusal
bug in the engine is therefore invisible to the gate by
construction** — a silent-failure channel currently sized at 2,653
skips.

This means the line repeated three times in this cluster — *"the gate
could not have caught any of it"*, offered as the closure argument
for building 3a — is **false as stated for the refusal-shaped bugs**,
which is most of them. The corpus covers these cells; the driver
cannot report them. That does not weaken the case for 3a, it
relocates it: the missing thing was never test coverage, it was a
harness that fails when coverage disagrees with us. Filed as
task_cc6f6ace (make that branch fail, or ratchet it against a
declared expected-fail ledger, after censusing how many of the 2,653
skips are this case — that census is itself a ranked worklist of
invisible conformance gaps).

**task_cc6f6ace CLOSED 2026-08-25.** Census first, as filed: binding a
new `*qt3-expected-error-log*` around a full `*qt3-implemented-sets*`
run (`run-qt3-expected-error-ratchet-report`, test/qt3-driver.lisp)
found **340 (set, case, code) triples across 69 sets** — the rest of
the 2,653-skip channel is genuine harness limits (unsupported
assertion kinds, unmet dependencies, parse errors, memory limits),
left untouched. By code: 126 XPTY0004, 70 FORG0006, 21 XPDY0002, 13
XPST0017, 12 FORG0001, then a long tail.

Shape chosen: an allowlist (`*qt3-known-expected-error-skips*`,
guard33/34's own idiom, scaled up), not a bare count — a count ratchet
can't name which case regressed, and naming was an explicit
requirement. `check-qt3-assertion-element`'s `error` branch now
returns a third value, `(:expected-error . CODE)`, distinguishing
this case from every other skip reason at the point of dispatch;
`run-one-qt3-test-v2` / `run-one-qt3-xquery-test` score a declared
(set, case) pair `:skip` exactly as before and anything undeclared a
hard `:fail`, named inline (`qt3-expected-error-outcome`) — no
`verbose` flag required to see which test regressed.
`verify-everything.lisp`'s existing `qt3-implemented` suite absorbed
the change directly (a regression is already an ordinary `:fail`
there); a second, cheap `qt3-expected-error-ledger` suite reuses the
SAME corpus pass (not a second ~12,000-case run) to flag ledger
entries that stop being reached — the guard33-style stale-entry
check, without a second full sweep to pay for it.

**The review of the first draft is the part worth keeping, and it
found a bug strictly worse than the one being fixed.** The first cut
declared 436 entries, verified them as a clean no-op against their
own ledger, and passed a full cold gate. All three of those facts
were true and none of them was evidence, because a no-op is exactly
what an INERT ratchet also looks like. Falsifying it — dropping one
entry and asserting the case moves skip→fail — found:

- **`any-of` was scoring missing refusals as outright PASSES.**
  `:skip` is truthy in CL, and `any-of`'s old `(when pass ...)`
  inspected only the first value, so an unmet `<error>` disjunct
  counted as a satisfied alternative. 304 gate cases nest their
  `<error>` in an `any-of`; every one passed regardless of what the
  engine returned. A silent PASS is worse than the silent SKIP this
  task was filed to close, and it sat one layer under it.
- **26% of the first ledger (115 of 436) was therefore inert** — the
  kind never propagated out of the wrapper, so those entries gated
  nothing while claiming to.
- **96 of the 436 were not missing refusals at all.** The census
  logged at the `error` assertion rather than at the verdict, so it
  recorded cases an enclosing `any-of` went on to pass legitimately
  through a sibling disjunct (`fn:contains`'s collation cases accept
  `true` OR FOCH0004). Logging moved to
  `qt3-expected-error-outcome`, where the verdict is final.

Corrected: 436 → 340 real entries, and 19 cases that had been
counted as passes now correctly do not pass (`qt3-implemented`
9665/2653 → 9646/2672). The ratchet is now falsified rather than
assumed — 7 probes, 4 top-level and 3 `any-of`-nested, each dropped
from the ledger in turn, each moving exactly one skip to one fail.
The probe asserts its own premise too: its first draft reported
INERT for a case that was simply not in the ledger, an instrument
defect reading as a defect in the thing measured.

Two smaller holes closed in the same pass: the ledger audit used a
NIL-initialised variable that a mid-run crash left indistinguishable
from "audited, nothing stale" (it now starts `:not-run` and fails
loudly — the zero-information-as-zero-failures shape guard 33
refuses by hand); and the raise path's hand-rolled "direct child, or
one level inside `any-of`" lookup became a full descent, so it
cannot go stale when the corpus grows a wrapper.

**A third evaluation pass reviewed the review** and found two more
things, one in the review's own fix:

- The full-descent raise lookup claimed "a wider search only ever
  converts a FAIL into a PASS, so widening is safe" — wrong as a
  semantics argument: against `all-of(assert-count, error)` a raise
  does NOT satisfy the conjunction, and the flat
  contains-an-error-anywhere walk would wrongly pass it. Rewritten
  as compositional satisfiability (`error`→t; `any-of`→some;
  `all-of`→every; else nil) in `qt3-result-admits-error-p`. Zero
  such conjunctions exist in the corpus today — behavior-identical,
  confirmed by a full-corpus run whose totals moved only by the one
  deliberately perturbed ledger entry.
- The falsification probes lived only in session scratchpad, so the
  durable question was: what catches an inertness REGRESSION after
  this session? Answer, verified by breaking it in both directions
  in one corpus pass: **the stale audit is the inertness tripwire.**
  Because the census is written at the final verdict, a regression
  anywhere in the kind-propagation chain leaves declared entries
  never reaching a verdict — which is exactly what STALE detects. A
  fake entry (that signature, simulated) surfaced as precisely that
  stale entry; a removed real entry surfaced as precisely that
  undeclared :FAIL, skip down by exactly one (9646/1/2671).

The remaining silent channel in this family — "expected error X,
RAISED error Y" passes, because the raise path never compares
codes — is filed as task_b55fa495 with the same
census-then-ratchet-then-falsify method.

Not fixed: none of the 340. That was explicitly out of scope — this
arc built the instrument, not the individual conformance fixes it
now makes visible and rankable. `fn/avg.xml`'s FORG0006
concentration was checked against ed61cd9's single-item
`%REQUIRE-SUMMABLE` fix on the assumption it was the same arity gap;
it is NOT (`fn:avg((concat('hi',' all')))` still returns a value
post-ed61cd9) — an unverified causal guess caught before it became a
comment asserting a diagnosis nobody had done.

One consequence to know about: `run-qt3-survey`'s CLEAN list is now
stricter, because the ledger is measured over the gate sets only and
a survey set's expected-error cases are all undeclared. A set
carrying missing refusals no longer reads as a promotion candidate —
which is the point, since promotion used to hide them until after
the set joined the gate.

Verification: cold gate, this worktree's own tree pinned via
`CL_SOURCE_REGISTRY` (not the shared lisp-eval image — see
[[feedback_worktree_gate_registry_trap]]), `sbcl
--dynamic-space-size 3072`, `tools/verify-everything.lisp`'s
`run-all :include-qt3 t`. **GREEN, 224,860 / 0 / 2,677.** Diffed
per-suite against the first cut rather than inferred from the total:
every suite byte-identical except `qt3-implemented`, 9665/2653 →
9646/2672, with pass+skip conserved exactly at 227,537 — the 19
spurious passes becoming declared skips and nothing else moving.
(A conserved sum is necessary, not sufficient; the per-suite diff is
what makes it evidence — see
[[feedback_gate_total_under_contention]].)

**task_b55fa495 CLOSED 2026-08-25 (same day, Sonnet)** — the sibling
channel this section flagged above: "expected error X, RAISED error
Y" passes today, because `qt3-result-admits-error-p` only asks
whether SOMETHING satisfies the assertion tree, never WHICH code did.
Same method as task_cc6f6ace: census, then ratchet, then falsify.

Extraction reused rather than reinvented — `xsl:try`/`xsl:catch`
already had a production-tested channel for exactly this question,
`error-code-qname` in src/xslt/instructions.lisp. It already unifies
the engine's three condition families (the typed `xpath-fn-error`
family's string `SPEC-CODE`, `xpath-evaluation-error`'s
keyword-or-string `CODE` slot, and a message-scrape fallback for
untyped legacy raises), so the new `qt3-raised-code` is a two-line
wrapper stripping the `err:` prefix, not a fourth extractor.

**The census's first run was itself a false positive at 1093
entries, caught by spot-checking before trusting it — the same
discipline this section's own review already demanded of its own
findings.** The bug: `qt3-collect-error-codes` walked from
`result-elem` itself instead of `result-elem`'s children, so it
tested the wrong tag on every top-level `<error>` case and silently
returned "expected: nothing" for the overwhelming majority of the
corpus — a level-skip identical in SHAPE to `qt3-result-admits-error-p`'s
own earlier over-approximation bug, independently reintroduced one
function later. Fixed by refactoring both functions onto ONE shared
recursive core, `qt3-node-error-satisfaction`, so satisfiability and
code-collection can no longer walk the tree two different ways —
exactly [[feedback_falsify_the_guard]]'s newest lesson turned into a
structural guarantee instead of a discipline to remember. Corrected
census: **131 → 130 unique entries across 43 sets** (one exact
duplicate line, harmless).

Spot-checked two entries for realness rather than trusting the
numbers: `array/filter.xml array-filter-008` (expects XPTY0004)
raises a RAW `SB-INT:SIMPLE-PROGRAM-ERROR "invalid number of
arguments: 1"` — a Lisp-level arity mismatch calling a function
reference, not an XPath error at all, escaping uncaught.
`prod/TryCatchExpr.xml try-catch-fn-error-1` expects the Clark form
`Q{http://www.example.com/}EXER3141` from `fn:error(fn:QName(uri,
"example:EXER3141"))`; the engine's fn:error/QName channel surfaces
the PREFIX:LOCAL lexical form instead — a real rendering defect in
how `error-code-qname`'s user-error channel renders the code, not a
scrape artifact.

**The characterisation written from those spot-checks was itself
wrong, and a fourth pass caught it — by measuring the condition
CLASS instead of the code string it degraded to.** The first
write-up said "dominated by XTDE0000 (72 of 130) and XPDY0000 (15),
the remaining ~40 genuine typed-vs-typed mismatches"; all three
counts came from eyeballing the head of a sorted by-code table
rather than summing it, and all three are wrong (75 / 27 / 29). The
`:class` field now recorded in the census makes the claim checkable
rather than asserted. Measured:

- **85 of 131 rows are conditions OUTSIDE the
  `xpath-evaluation-error` hierarchy** — 84 of them belonging to no
  engine condition class at all (41 bare `cl:error` SIMPLE-ERRORs,
  and **43 RAW CL RUNTIME CRASHES**: 14 TYPE-ERROR, 9
  INVALID-ARRAY-INDEX-ERROR, 7 UNDEFINED-FUNCTION, 7
  SIMPLE-PROGRAM-ERROR, 6 BOUNDING-INDICES-BAD-ERROR), plus 1
  legitimately-typed `XPATH-USER-ERROR` from fn:error.
- 46 inside it — 27 untyped legacy `eval-error` (no code slot, hence
  XPDY0000), 8 XPATH-TYPE-ERROR, 7 XPATH-DYNAMIC-ERROR, 4
  XPATH-STATIC-ERROR.

So only ~20 entries are the "precision gap" this ledger sounds like.
**The larger half is a ROBUSTNESS class**: 43 gate cases pass because
the engine BROKE rather than refused, and the corpus happened to
expect some error. That is the identical escape b75ecf4/ed61cd9
treated as a serious defect on finding ONE instance
(`fn:avg((true()))` reaching `cl:/`); here are 43 more, invisible
until something compared codes. Filed as task_8c75f7f5 — the census
already records the per-class case lists needed to work it.

Ratchet shape differs from task_cc6f6ace's in one respect: the raise
path's BASELINE outcome is already `:pass` (an error was expected and
one arrived), not `:skip`. Demoting all 130 currently-green cases to
failing on the day the ratchet lands would not reflect any code
change, so declared mismatches stay `:pass` (visible in the ledger,
uncounted as new information); only an UNDECLARED mismatch — a
future regression that starts raising the wrong specific code — is a
hard `:fail`. `run-qt3-ratchet-report` (renamed from
`run-qt3-expected-error-ratchet-report`, since it now audits two
ledgers in the one corpus pass rather than one) returns both ledgers'
undeclared/stale sets together.

Falsified, not assumed, both ledgers: 7 probes for the code-mismatch
ratchet across four structural shapes (the XTDE0000/XPDY0000
fallback-code shape that dominates the ledger, a genuine typed-vs-
typed mismatch, a multi-code EXPECTED list, the fn:error Clark-
notation case) — 7/7 bit cleanly, each moving exactly one pass to one
fail. The stale-audit inertness tripwire was independently verified
for this ledger too, both directions in one corpus pass: a fake entry
surfaced as precisely that stale entry, a removed real entry
surfaced as precisely that undeclared fail (9645/1/2672).

Not fixed: any of the 130 code-mismatch entries, same reasoning as
task_cc6f6ace — the ledger is the instrument, not a promise the gaps
are closed.

Verification: same cold-gate discipline as above. **GREEN,
224,861 / 0 / 2,677.** Diffed per-suite against the prior run, not
inferred from the total: every suite identical except `perf-ratchet`
(0→9 pass — its documented contention abstention clearing as other
sessions' concurrent gates finished, unrelated to this change) and
the new `qt3-code-mismatch-ledger` (1 pass). `qt3-implemented`
itself unchanged at 9646/0/2672 — the code-mismatch ratchet moves
nothing in today's pass/fail counts, since every one of the 130
mismatches is declared. Total delta (+10) reconciles exactly:
9 (perf-ratchet) + 1 (new ledger).

## task_8c75f7f5: 43 raw CL crashes fixed at their raise sites (2026-08-25, same day, Sonnet)

The census's own robustness finding, chipped rather than fixed
inline: 43 of the 130 code-mismatch entries were the engine BREAKING
(a raw, uncaught CL condition) rather than refusing, invisible until
codes were compared. Traced every one to its raise site via a
per-class case listing (`:class` on the census entry, added for
exactly this) and fixed at the site with the correct F&O code —
never a blanket `handler-case` at `evaluate-xpath`, which would have
converted genuine bugs into plausible-looking XPath errors and
destroyed the diagnostic. Four independent gaps:

- **`src/array/functions.lisp` had ZERO bounds or type checking.**
  `array:get`/`put`/`head`/`tail`/`insert-before`/`subarray` called
  `AREF`/`SUBSEQ` directly on an unvalidated `$position`/`$length`.
  Three shared guards (`%require-array`, `%require-single-integer`,
  `%require-array-bounds`) now raise err:XPTY0004 for a wrong-typed
  position (a decimal, a range, an empty sequence) and err:FOAY0001
  / err:FOAY0002 for one that is out of range — mirroring the same
  file's own `coerce-to-xpath-function` chokepoint idiom rather than
  inventing a new one. 21 entries.
- **`map:contains`/`map:get` called `gethash` on an unvalidated first
  argument** — a sequence of strings, an empty sequence, or a
  function item all reached `gethash` directly. One guard,
  `%require-map`, raising err:XPTY0004. 8 entries.
- **No HOF ever checked a function ITEM's own arity against what it
  was about to be called with.** `for-each(seq, starts-with#2)`
  reached `(funcall f x)` with the 2-arg `starts-with#2` directly.
  F&O types every HOF's function parameter with a FIXED arity, so
  this is err:XPTY0004, not a Lisp funcall crash. Fixed with an
  optional `expected-arity` on `coerce-to-xpath-function` — the ONE
  chokepoint every caller already routes through; a map or array
  used AS the function item is checked too, at its well-defined
  implicit arity of 1 (so `for-each-pair(s1, s2, a-map)` is caught,
  a case the census hadn't itemised by class but which shares the
  defect). 7 entries.

  **A review pass caught this fix stopping at the five call sites
  the corpus happened to exercise.** Probing the SIBLING sites found
  five more still raw-crashing on the identical defect —
  `fn:fold-left`, `fn:fold-right`, `array:fold-left`,
  `array:fold-right` and `map:for-each` all reached a wrong-arity
  funcall and raised SB-INT:SIMPLE-PROGRAM-ERROR. No QT3 case covers
  any of them, which is exactly why fixing only what the census
  listed would have left the bug class half-closed at a chokepoint I
  was already editing — the neighbour check 0cd4468's lesson demands.
  Now ten call sites; `fn:filter`, `fn:sort` and `array:sort` were
  probed too and appeared already correct by another path.

  **"Another path" was a coincidence, and a third pass caught it by
  asking WHICH mechanism raised the right code.** Those probes
  passed INTEGER items to string-typed functions, so the callee's
  own parameter conversion (`starts-with expects xs:string?; got
  BIT`) fired before the missing arity check could matter — the
  right code, from the wrong complaint, and the complaint was
  sitting unread in the probe output. Re-probed with
  type-compatible items: `fn:filter(("a","b"), starts-with#2)`,
  `fn:sort(("c","a"), (), starts-with#2)` and `array:sort` alike
  crashed raw (SIMPLE-PROGRAM-ERROR), and `fn:sort(("c","a"), (),
  concat#3)` was worse — concat's native is variadic, so the
  arity-3 key "worked" and returned a silently garbage-keyed VALUE.
  All three sites now carry the hint: **thirteen call sites.**
  Verified: the four falsified cells refuse XPTY0004 naming the
  arity; six happy paths including the documented map-as-sort-key
  and map-as-predicate uses unchanged; both ledgers re-audited 0/0
  with totals identical — no QT3 case covers any of the three, same
  blind spot as the fold siblings.
- **`fn:uri-collection` had no function bound at all** — every call
  raised `SB-KERNEL:UNDEFINED-FUNCTION`. Implemented, mirroring the
  existing `fn:collection`, raising err:FODC0002 for the unconfigured
  default collection rather than `fn:collection`'s own silent `NIL`
  — a second, undemonstrated defect in the sibling function this fix
  does not reach into. 7 entries.

Each of the 43 verified individually before touching the ledger: a
direct probe per cluster confirming the SPECIFIC expected code (not
merely that *some* error now raises), plus happy-path probes on the
same functions confirming no regression (58 checks total, 0 failing).
The full-corpus stale audit then independently confirmed exactly 43
code-mismatch entries went stale with **0 new undeclared entries
anywhere** — no collateral damage, every fixed case individually
named by the audit rather than assumed fixed. Pruned; re-verified 0
undeclared / 0 stale on both ledgers.

**An unplanned side effect, caught by the same audit rather than
assumed:** the arity-check fix also made TWO `fn/for-each-pair.xml`
cases in the SIBLING expected-error ledger go stale
(`for-each-pair-901`, `fn-for-each-pair-037`) — cases that used to
silently return a wrong VALUE (not raise at all) now correctly
refuse. Pruned there too. `*qt3-known-expected-error-skips*`:
325→323; `*qt3-known-code-mismatch-skips*`: 130→87.

Two non-QT3 gate suites broke on first full-corpus verification, both
fixed, neither a QT3 regression:

- `spec-code-conformance` flagged `FODC0004` as raised-but-undeclared
  — a false positive from the scanner reading a bare code-shaped
  token out of this fix's own DOCSTRING prose (the corpus's `any-of`
  accepts FODC0002 or FODC0004; only FODC0002 is actually raised).
  Reworded to avoid the token match rather than declaring a code
  nothing raises.
- `swift-emit-drift` went red, and the first response — running
  `(swift-emit:emit-all)` — was WRONG in a way worth recording,
  because the guard is downstream of a SEPARATE, concurrently-edited
  repository. `emit-all` regenerates everything, so it swept five
  other sessions' spec codes (XPTY0117, XTDE0820/0850,
  XTSE0550/3440) and an unrelated `round`/`round-half-to-even`
  argument-convention change into one uncommitted blob in
  `swift-xml-vocabularies` alongside this task's two
  `fn:uri-collection` rows — cross-session contamination authored
  under one session's name, the shared-checkout hazard
  [[feedback_shared_index_contention]] describes, one repository
  over.

  Then the measurement that settled it: running `check-drift` from
  the PRIMARY checkout, which has no `fn:uri-collection` at all,
  reports the SAME three files stale. **The drift is pre-existing
  and not this task's** — other sessions' engine changes had already
  desynced the bindings, and Swift work being paused pending
  architecture is why nobody had regenerated. Reverted the
  regeneration (all nine files are generated output, reproducible by
  one command) and removed the `swift-xml-vocabularies` symlink this
  session had itself added during the initial corpus setup, which
  restores the Lisp-only configuration the guard explicitly handles:
  *\"SKIPS when the Swift checkout is absent, which is the normal
  case … cloning the Lisp side alone leaves nothing to compare
  against.\"* That is not silencing a red — the red is real, older
  than this work, and belongs to whoever resumes the Swift port.

Full cold gate, after the review pass above: **GREEN,
224,875 / 0 / 2,660.** Diffed per-suite against the last LANDED
baseline (05775eb, before this task started), and the signature is
about as clean as this kind of work gets — **exactly one suite moved:
`qt3-implemented` 9661/2657 → 9663/2655.** Every other suite,
including `spec-code-conformance` and `swift-emit-drift`, is
byte-identical to the landed baseline.

That +2/−2 IS the whole gate-visible effect of fixing 43 raw crashes
plus five sibling sites, and it is the thesis of this entire §28
confirming itself one last time: the 43 crash cases were ALREADY
passing — on the wrong error — so correcting them moves no total at
all. The only movement comes from the two `fn/for-each-pair` cases
that were silently returning a wrong VALUE and now refuse. A change
this large being nearly invisible to the totals is precisely why the
two ledgers, not the totals, are the instrument here.

Neighbour check per 0cd4468's lesson: duration COMPARISON carries the
same generic `(xpath-duration, xpath-duration)` catch-alls on `<=`
and `>=`, and they are already correct — `eq` across kinds answers
FALSE (F&O defines `op:duration-equal` over generic `xs:duration`, so
equality is a legal row) while `lt`/`le`/`gt`/`ge` across kinds and
over bare `xs:duration` all raise XPTY0004 (F&O defines only the
yearMonth and dayTime ordering operators). Nothing orphaned.

**Composition structure — the card's claim is FALSE as stated.**
"Natural extension of compare-table.lisp" implied the :or/:swap
eq/lt algebra transfers. It does not — arithmetic has no boolean
composition. What it HAS is a thinner, real algebra with three
combinators, all already present in both spec and code:
`:commute` (B.2's own swapped rows; XPATH-MUL's duration methods
delegate arg-swapped), `:via-negate` (XPATH-SUB's duration method IS
`add(a, negate(b))`, and B.2 defines the subtract-duration ops that
way), and `:promote` (the numeric lattice). A composition table with
these three combinators supports the same natural-domain derivation.

**Two tables, not one:**

- **3a — B.2 operator-mapping pair table.** ~31 op functions in the
  arithmetic half (8 numeric, 10 duration, 13 dateTime) counted from
  `src/vocab/xpath-operators.lisp` — **counted against OUR
  vocabulary file, not the spec text**; confirming that file is
  itself complete against F&O App B.2 is step one of the build, not
  an assumption (model-implementation correspondence is the standing
  MBT hazard the design card names). ~40 declared rows with commutes.
  Agreement check: declared rows vs the CLOS method inventory (~22
  methods + the `(t t)` fallthroughs, which are exactly the leak
  surface).

  **Cell count (corrected 2026-08-25 — the original numbers here
  were wrong and internally inconsistent: "14 families × 14 × 6"
  is 1,176, which did not reconcile with the "~600–800" it was
  offered as support for).** Derived from `+b2-families+` in
  compare-table.lisp rather than estimated:

  - Comparison declares **19** families, with `:numeric` as ONE row.
    Arithmetic must SPLIT it — integer/decimal/float/double — because
    the result-TYPE column is the whole point (`integer div integer`
    → decimal). That gives **11 legal** operand families: integer,
    decimal, float, double, untypedAtomic, yearMonthDuration,
    dayTimeDuration, duration, date, time, dateTime.
  - **11 illegal**: string, anyURI, boolean, QName, hexBinary,
    base64Binary, gYear, gYearMonth, gMonth, gMonthDay, gDay. The
    original text named three of these as "illegal probes" and
    omitted eight — but a table asserting XPTY0004 CLOSURE cannot
    sample its illegal side; sampling 3 of 11 is exactly the
    "QT3 tests points" weakness this item exists to fix.
  - **22 × 22 × 6 binary ops (`+ - * div idiv mod`; unary-plus/minus
    are a separate 22-cell strip) = 2,904 cells.** Legal×legal alone
    is 726 — already above the original estimate for the entire
    table. So 3a is **~6× item 2 (477), not "the same order"**.

  Of the 2,904: 726 legal×legal need real oracle arbitration
  (result types, not just definedness); 1,452 legal×illegal and
  726 illegal×illegal are DERIVED XPTY0004, arbitrated by sample.
  That derivation is the leak/starvation obligation — and it is
  what caught the `*` leak below.
- **3b — special-value tables.** Per-op IEEE/F&O rule lists:
  div/idiv/mod zero-and-sign (~150 cells over {±0, ±INF, NaN, ±finite}
  pairs), math:pow's rule list (~90 cells over base×exponent value
  classes), add/sub/mul INF-propagation (~150, mostly derivable from
  a sign algebra). Oracle: Saxon + tools/fuzz.lisp, which is ALREADY
  wired for exactly this space and has the two catches to show.

**What the tables add over QT3/fuzzer**: pair-space CLOSURE (QT3
tests points; nobody tests that date×2 errors — measured, it
doesn't), leak/starvation obligations over the fallthroughs, and
equal/special-value cells the point suites skip.

**Layering**: the table lives in src/types/ as an instrument MODEL
(compare-table.lisp precedent) with an agreement guard; the engine
does not read it. If engine-reads-table is ever wanted, the home
must drop to /xnum — /typed-math depends only on /xnum (the
TYPED-ATOMIC-EQ constraint already on the design card).

**Build order recommendation**: 3b first (all six measured defects
live there; fuzzer oracle already wired), then 3a (the leak closure;
one live leak already found and fixed). Fold in during 3a: the
missing type-closure tripwire on XPATH-SUB/MUL/DIV (only XPATH-ADD
has it) and the two-homes split. Prerequisite DONE — on the
branch as of 1c22277 (0cd4468 cherry-picked; the original was
stranded on its worktree branch, see the four-pass account above):
the legacy XNUM//XNUM-MOD layer and the dead QT3 shadow evaluator
are deleted, so 3a's agreement check faces one arithmetic
implementation rather than a live one and a fossil.

**Review of this section, 2026-08-25** (same-day, own-work review
under the arc's standing assumption). Corrections applied inline
above rather than appended:

- **Cell count** — 2,904, not "~600–800". The original was also
  internally inconsistent ("14 × 14 × 6" is 1,176, offered in
  support of 600–800). 3a is ~6× item 2 (477), not "the same order".
- **Illegal-family set** — 11, not the 3 originally named. A table
  asserting XPTY0004 CLOSURE cannot sample its illegal side.
- **`each method CC≈1`** — DIV is 8; total pair-dispatch CC is 12.
- **Leak status** — fixed (1f0d87e), was recorded as open.
- **The "dead XNUM/" claim** — see the three-pass account above.
  The original conclusion was right on insufficient evidence; the
  review's correction of it was itself wrong; the verified answer
  came from a reachability check neither pass had run.
- **Flagged, not fixed** — the op-function count is measured against
  `src/vocab/xpath-operators.lisp`, not the spec text.

One cause under most of them: a claim pitched at the right order of
magnitude, or the right shape, without the derivation that would
have tested it. The design card says the algebra exists to stop
exactly that for CELLS; it applies to the scoping's own estimates
and to its caller sweeps. Note that the review committed the same
error while naming it — which is the argument for the third pass
being a MEASUREMENT (0cd4468's reachability check) rather than a
fourth opinion.

## §29. Declared-domain-tables item 5 scope — sequence-type matching (scoped 2026-08-25)

Scoped to the post-§28 standard: every number below is measured or
derived, and the cells were probed while scoping.

**The card named one CC-23 function; the surface is thirteen
functions totalling ~160 CC** (crap:file-defs, 2026-08-25):
`CHECK-ITEM-TYPE` **47** is the center of gravity (it just absorbed
the map/array arms in 16c138f), then `KIND-TEST-TYPE-MATCHES-P` 23
(the card's function — the element(*, TYPE) annotation walk only),
`CHECK-INSTANCE-OF` 20 (occurrence logic), `KIND-TEST-NAME-MATCHES-P`
16, `ITEM-TYPE-SUBTYPE-P` 14, `SEQUENCE-TYPE-SUBTYPE-P` 8,
`SCHEMA-TYPE-INSTANCE-OF-P` 8, `FUNCTION-ITEM-MATCHES-TEST-P` 7,
`MAP-MATCHES-TEST-P` 5, `ARRAY-MATCHES-TEST-P` 4, plus three ≤3s.
Beside these, the XSLT `as=` COERCION family (~33 CC:
`AS-ITEM-TYPE-PLAN` 9, `NAMED-KIND-TEST` 10, the `%AS-ITEM-TYPE-*`
memo splitters) and two front-ends (xqueryx `ITEM-TYPE` 16,
patterns `KIND-TEST-PRIORITY` 16) sit on the same grammar.

**The real shape: THREE JUDGMENTS over ONE ItemType grammar.**
`matches(item, ItemType)` (§2.5.5.2, instance of / treat as),
`subtype(A, B)` (§2.5.6.2 — the most literally table-shaped judgment
in the whole spec, ~25 enumerated rules; consumers XTSE3070
SequenceType comparison and function-coercion contravariance), and
`coerce(value, SeqType)` (§3.1.5.2 function conversion rules — the
XSLT as= path). They share the atomic-leaf lattice
(`xpath-subtype-p`), the resolver, and `cast-value`, but each
carries its OWN ItemType-kind dispatch — the item-4 "eight sites"
shape at the judgment level rather than rogue twins. One declared
grammar enumeration can govern all three; the agreement guard
checks each judgment's dispatch against its own rule set.

**The structure-space exclusion does NOT bite — with reasoning,
since the ranked card never ran the test.** Parameterized tests
recurse (`document-node(element(a))`, `array(array(xs:integer))`,
typed map values), but the recursion is over the TYPE AST — finite,
shallow, grammar-bounded — with the same flat rule table applied at
each level. `VALIDATE-INSTANCE` stays excluded because it recurses
over VALUES. Item 5 is value-space dispatch iterated over a small
type tree.

**Failure-mode INVERSION — the finding that reshapes the
instrument.** Arithmetic's dispatch leaked (catch-alls answering
values for undefined pairs); this dispatch REFUSES what it cannot
read (`check-item-type` ends `(t nil)`), so its defect mode is the
silent FALSE: starvation, not leak. The history proves it — the
map(*)/array(*) gap, and item 26's inversions. The TRUE-asserting
cells are the load-bearing half here, the exact opposite of §28.

**Item 26 reproduced live while scoping** (still open):
`xs:yearMonthDuration('P0Y') instance of xs:yearMonthDuration` →
FALSE, `… instance of xs:dayTimeDuration` → TRUE,
`xs:duration('PT0S') instance of xs:dayTimeDuration` → TRUE — all
three inverted vs Saxon-EE, because `duration-subtype` infers from
FIELDS ("no months ⇒ dayTime") instead of the constructed class.
The matrix's construction-identity cells pin the fix by design;
item 26 lands WITH the build, as the card already said. Also
surfaced, recorded for build-time arbitration rather than chipped:
`1 instance of xs:error` raises XPST0051 here; XPath 3.1 §2.5.5.4
reads as wanting FALSE (xs:error is an ItemType matching nothing).
Twenty other probed cells — lattice, g-family, binaries, QName,
NaN, empty-sequence, treat-as both directions — all answered
correctly.

**Cell arithmetic, derived not estimated.** Value kinds ≈ 12
(7 node kinds, atomic-delegating, function, map, array, empty via
occurrence). ItemType kinds ≈ 17 (item(), ~12 kind-test forms,
atomic EQName, function/map/array tests, empty-sequence(),
xs:error). Matches core ≈ 200 + parameterized depth ≈ 150 → ~350.
Subtype judgment 17×17 ≈ 289, nearly all DERIVED from the spec's
~25 rules. Occurrence algebra 4×{0,1,n} = 12, fully derived.
Coercion ≈ 60–80. **Total ≈ 700–750 arbitrated cells from ~40–50
declared rules** — the card's "~500" was the right order for ONE
judgment; the surface is three.

**Delimitation against existing instruments**: guard 23's type axis
(216+24 cells) covers name RESOLUTION, not matching; guards 29/30
cover atomic comparison/casting; QT3 prod/SequenceType (21) and
TreatExpr (58) are point coverage; xslt30's XTTE sets exercise as=.
The atomic derivation lattice itself (`*subtype-parents*`) has no
declared table — the build should assert its ~50 edges against XSD
Part 2's hierarchy as a cheap side-table.

**Layering**: model in src/types/ beside compare-table.lisp;
judgments stay where they live (/eval, /xslt); the guard reads all
three. No engine-reads-table pressure identified.

**Build recommendation**: subtype-judgment table FIRST (§2.5.6.2 is
already a spec table — highest rule-to-cell leverage, pins XTSE3070
and coercion contravariance), then matches-matrix with item 26's
fix, then coercion rows. Effort comparable to item 2 (477 cells)
despite the larger cell count, because ~two-thirds derive from rules.

## §30. Declared-domain-tables item 5, judgment 1 — the subtype table, built (2026-08-25)

Built the first of item 5's three judgments (§29): `subtype(A, B)`,
XPath 3.1 §2.5.6.2. `src/types/subtype-table.lisp` declares the
ItemType KIND hierarchy — 14 edges, XDM §2.5.3's diagram transcribed
as a parent-pointer table — plus `item-type-kind` (classifies a
parsed ItemType IR into its coarse kind) and `kind-subtype-p` (the
edges' reflexive-transitive closure). `test/subtype-matrix.lisp`
expands it into 256 kind-pair cells (every declared kind × every
declared kind, via one bare representative per kind — a genuine
integration check, not circular: the prediction comes from calling
`kind-subtype-p` on the keyword directly, the answer from
`item-type-subtype-p` re-deriving the kind from the representative's
parsed IR, so a misclassifying `item-type-kind` arm shows up as a
cell disagreement) plus 36 hand-transcribed same-kind REFINEMENT
cells plus 7 value-level cells. **299/299, 0 fail.**

**Correction to §29's own claim, caught while wiring the guard**:
the atomic-type leaf lattice does NOT lack a declared table — that
was already wrong when §29 said it (`registry.lisp`'s own comment
records `*subtype-parents*` retired in favor of `*builtin-spine*`,
47 rows, ported from `/xsd`, before §29 was ever written). The kind
lattice below treats `:atomic-type` as one node and delegates
entirely to that existing spine, exactly as `item-type-subtype-p`
already did before this build. A second §29 claim also needed
correcting: XTSE3070 does not consume `sequence-type-subtype-p` at
all — reading `src/xslt/compiler.lisp` directly shows it calls
`same-sequence-type-p`, a type-EQUALITY judgment (correct for
signature-override *compatibility*, which the spec defines as
sameness, not variance) with no relation to this table. The subtype
judgment's one real consumer is function-item coercion
contravariance (`function-test-subtype-p`) — §29's other named
consumer, confirmed correct.

**Two real bugs found in `item-type-subtype-p`, both starvation —
the failure-mode inversion §29 predicted, now demonstrated rather
than argued.** (1) No arms at all for `:map-test`/`:array-test`: a
map compared to ITSELF answered NIL (`map(*) <: map(*)` = NIL before
the fix) — invisible to `check-item-type`'s MATCHES judgment (which
has its own, already-correct map/array support from 16c138f) but
live for function coercion, where a function parameter typed
`map(*)` could never be judged to accept another `map(*)`. (2) The
node-kind arm compared ONLY the bare kind keyword — `element(foo)
⊑ element(bar)` answered T for any two names, ignoring name, type,
and nillable refinement entirely. Fixed with five new refinement
functions (`item-type-name-subtype-p`, `-element-or-attribute-`,
`-document-node-`, `-map-`, `-array-subtype-p`), each documented
with the specific spec rule and, for element/attribute, the honest
approximation the engine's own no-PSVI boundary requires (a typed
target requires exact type-name match, not a derivation the engine
cannot compute). Falsified by reinstating the OLD body under
`unwind-protect`: 24 of 299 cells failed; restored, 0/299.

**Item 26 landed with this build**, as §29 said it would:
`duration-subtype` (`src/types/registry.lisp`) now `typecase`s the
CLOS class directly instead of inferring from zero/nonzero fields —
the fields-based guess could not distinguish a zero-length
`xs:yearMonthDuration` from a zero-length `xs:dayTimeDuration` from
a zero-length generic `xs:duration`, three different constructed
types sharing one all-zero field shape. All three Saxon-arbitrated
cells (`docs/typing-rung-scope.md`'s item 26 entry) now correct,
pinned as `subtype-matrix.lisp`'s value-level cells.

**One dead-code byproduct caught and reverted mid-edit**: rewriting
`item-type-subtype-p` orphaned `node-kind-test-p` (genuinely dead,
zero references anywhere — deleted) but a first pass also deleted
`kind-test-of-p`, which `sequence-type-subtype-p` — a function this
build did NOT touch — still calls twice. Caught by re-grepping
before trusting the first clgrep read, which had reported both as
dead; restored before it reached compilation. Recorded because it is
this session's own `feedback_stranded_branch_audit` lesson one level
down: a reachability claim needs checking against the CURRENT tree,
not trusted from a single search whose scope wasn't verified.

Guard 36 wired (asserted green, not ratcheted — §2.5.6.2 is a literal
enumeration, not something needing Saxon arbitration the way B.2's
comparison table did, so there is no divergence ledger, only a
shrink floor at 299).

Remaining for item 5: judgment 2 (matches, §2.5.5.2 — largely already
correct per §29's probes, chiefly needs consolidating `check-item-
type`'s existing dispatch onto this table's kind classification) and
judgment 3 (coerce, §3.1.5.2, the XSLT `as=` path).

## §31. Declared-domain-tables item 5, judgment 2 — the matches judgment, built (2026-08-25)

Built the second of item 5's three judgments (§29): `matches(value,
ItemType)`, XPath 3.1 §2.5.5.2 — the chokepoint behind `instance of`,
`treat as`, and (confirmed by call-site sweep, no twin dispatch found
anywhere: `CHECK-INSTANCE-OF`/`CHECK-ITEM-TYPE` are the sole
consumer at every site checked) function-item coercion's type check.
Unlike judgment 1's subtype relation, matches does not reduce to a
lattice — it is VALUE inspection, not two-ItemType comparison — so
`test/matches-matrix.lisp` is 45 cells transcribed from live probes
and the spec text, not a declared table with its own cross-check.
Guard 1 already covers the 7 bare node kinds exhaustively in both
directions (§2.5.5's own precedent for this shape); this covers what
guard 1 does not: parameterized forms, the non-node kinds, schema-
element/schema-attribute, `xs:error`, and `check-instance-of`'s
occurrence/empty-sequence composition. **45/45, 0 fail.**

**Extensive probing before touching anything found the dispatch
solid.** Nilled-element exclusion, document-node cardinality (single-
root requirement, recursive nesting), typed function-test's
documented permissive approximation, map/array wrong-type rejection,
occurrence composition (`?`/`*`/`+` against 0/1/2-item sequences) —
every one already correct. The value here was CONFIRMING that,
live, rather than assuming §30's "largely already correct"
characterization — which held, this time, unlike §29's own two wrong
claims about judgment 1's consumers.

**Two real bugs found, both starvation — judgment 1's own failure-
mode inversion, not independently rediscovered.**

1. **`check-item-type` had NO arm at all for `:schema-attribute`.**
   The grammar parses `schema-attribute(name)` fine; the dispatch had
   nowhere to send it except the `(t nil)` catch-all — it never
   matched anything, for any attribute, validated or not. The
   pre-existing `:schema-element` arm was NOT a template to copy
   verbatim: an unvalidated ELEMENT defaults to `xs:untyped`, an
   unvalidated ATTRIBUTE defaults to `xs:untypedAtomic`
   (`default-type-annotation`, `src/dom/navigator.lisp` — different
   XDM defaults per §2.6.3). A verbatim copy would have shipped a
   SECOND bug arriving with the fix for the first: checking for
   `"untyped"` on an attribute excludes nothing (no unvalidated
   attribute is ever annotated exactly that), so every unvalidated
   attribute would have spuriously MATCHED.
2. **`xs:error` (XPath 3.1 §2.5.5.4, the deliberately EMPTY type)
   raised XPST0051** instead of resolving and answering FALSE — this
   was §29's own already-recorded finding from scoping, closed here
   as promised. Fixed at the one point of resolution
   (`%resolve-atomic-type-keyword-1`), same idiom as the pre-existing
   `xs:numeric` special case (a name with neither a symbol nor a
   spine entry, so it is named literally rather than looked up). No
   separate FALSE-forcing logic was needed downstream: `:error` is
   deliberately absent from `atomic-types:*builtin-spine*`, so
   `keyword->atype` already returns NIL for it and
   `xpath-subtype-p`'s existing `(and a b ...)` guard already answers
   NIL whenever either side resolves to nothing recognised — the
   empty type stays empty because the spine never claims it, not
   because of a special case bolted onto `check-item-type`.

Falsified independently for both, by symbol-function swap under
`unwind-protect` (not code inspection alone): reinstating the pre-fix
`xs:error` resolution fails 3/45; reinstating the missing
`schema-attribute` arm fails 1/45 — the one constructible cell, since
a POSITIVE schema-attribute match needs a live schema import this
harness does not wire, the same honest limitation the pre-existing
`schema-element` arm's own comment already states.

**One side effect found and deliberately NOT fixed here, filed as
task_30fc27db**: making `xs:error` resolve successfully newly exposed
that item 2's closed cast-matrix has no distinct family for it —
`castable as xs:error` answers TRUE and `cast as xs:error` succeeds,
both wrong per the same spec section (`castable` must always answer
FALSE, `cast` must always raise). Unobservable before this build:
XPST0051 used to short-circuit before the cast matrix was ever
reached. Item 2's territory, not judgment 2's — chipped rather than
pulled in.

**One guard-28 interaction, resolved rather than routed around**: the
new `xs:error` line and the `:schema-attribute` arm's
`"untypedAtomic"` comparison both tripped guard 28 ("no definition
decides a type by spelling outside the allowlist") on first run —
correctly, in the second case: `"untypedAtomic"` genuinely IS a
spine-registered name, unlike the sibling `schema-element` arm's
`"untyped"`, which only ever escaped the scanner by vocabulary
accident (it isn't in the spine). Both allowlisted with the reasoning
recorded inline, rather than restructured to dodge the lint.

Guard 37 wired (asserted green, not ratcheted — same reasoning as
guard 36: these are probed/transcribed cells, no oracle-arbitration
loop to re-run).

Remaining for item 5: judgment 3, coerce (§3.1.5.2, the XSLT `as=`
path — `AS-ITEM-TYPE-PLAN`/`COERCE-ITEM-BY-PLAN`,
`src/xslt/instructions.lisp`).

## §32. Declared-domain-tables item 5, judgment 3 — the coerce judgment, built (2026-08-25)

Built the third and last of item 5's three judgments (§29): `coerce
(value, SeqType)`, XPath 3.1 §3.1.5.2's function conversion rules,
reached from XSLT's `as=` attribute (`AS-ITEM-TYPE-PLAN`/`COERCE-
ITEM-BY-PLAN`, `src/xslt/instructions.lisp`). Like judgment 2, this
does not reduce to a lattice — §3.1.5.2 is a short, fixed rule list
(untypedAtomic casting, numeric promotion, anyURI promotion, function
coercion) applied to whichever ItemType the `as=` string names — so
`test/coerce-matrix.lisp` is 19 cells transcribed from live probes,
not a table with its own cross-check. **19/19, 0 fail.**

**One real bug found — the SAME starvation shape judgments 1 and 2
each found in their own dispatch, one level down in a third
mechanism.** Before this build, `COERCE-ITEM-BY-PLAN` was correct for
atomic types (the four numeric/URI promotion rules plus untypedAtomic
casting, already carefully reviewed across cuts 1-3, item 15, item
20) but had NO instance-of check at all for `map(*)`, `array(*)`,
`function(*)`: all three fell straight through to the permissive
`(t value)` floor, so `as="map(*)" select="1"` bound `1` unchanged
instead of raising XTTE0570. Fixed by threading a fifth
`AS-ITEM-TYPE-PLAN` return value, `KIND-SHAPE`, through to
`COERCE-ITEM-BY-PLAN` — computed once per binding (the plan/memo
idiom this path already used for the four atomic-identity cases, not
duplicated per item).

**The fix's own first draft repeated the pattern one level further
down.** Its new `:FUNCTION` arm checked only
`XPATH-FUNCTION-ITEM-P`/`FUNCTIONP`, forgetting maps and arrays ARE
function items too (§2.5.5.3) — a fact the fix's own docstring
already stated but the code did not implement. Caught by the
matrix's own regression cells, not by re-reading the diff: "function
(*) admits a map"/"admits an array" both failed on the first run
(16/19). Fixed to match `CHECK-ITEM-TYPE`'s existing
`FUNCTION-ITEM-MATCHES-TEST-P` predicate exactly (adds `HASH-TABLE-P`
and the vectorp-not-string alternative) rather than a narrower hand-
rolled version — the judgment-2 predicate was already right; this
one just needed to reuse it.

**A second first-run failure was the test harness, not the fix.**
`%RUN`'s stylesheet template used single-quote XML attribute
delimiters; a single-quoted XPath string literal inside a `select=`
value (`xs:untypedAtomic('5')`) truncates the attribute early — a
self-inflicted, silent XML-well-formedness failure that reads as
`:ERROR` for the wrong reason. Confirmed via a standalone live probe
that the underlying coercion logic was already correct before
touching anything; fixed in the matrix file (double-quote
delimiters), not in production code.

**Deliberately NOT extended to node kinds**
(`element()`/`attribute()`/`document-node()`/...): the code's own
pre-existing comment records why checking those needs a companion fix
in `EVALUATE-BINDING-SOURCE` first — a body-valued XSLT variable
produces a Result Tree Fragment wrapped in a document node, so
checking e.g. `element(x)` against the RTF's representation would
incorrectly reject valid content. This is a documented, pre-existing,
already-tracked deferral (XSLT30TS variable-0116/0117), not a gap
introduced or left open by this build — confirmed live that even
SELECT-valued (non-RTF) element()/document-node() checks are
currently unchecked too, but left as a continuation of that already-
scoped item rather than folded into this narrower fix. Nor extended
to TYPED `map(K,V)`/`array(ST)`/function signatures, which would need
this file's own `(:kind LOCAL ARGS)` IR bridged to the XPath-side IR
`CHECK-ITEM-TYPE` reads — a second ItemType representation this
build does not touch.

Falsified independently (symbol-function swap under
`unwind-protect`, not code inspection alone): suppressing `KIND-
SHAPE` so `COERCE-ITEM-BY-PLAN` never sees it reproduces the pre-fix
permissive floor and fails 4/19; restoring passes 19/19.

Guard 38 wired (asserted green, same reasoning as guards 36/37: these
are probed/transcribed cells, no oracle-arbitration loop to re-run).
Guard 28 (type-spelling) unaffected — the new arm is runtime
predicate dispatch (`hash-table-p`/`vectorp`/`functionp`), not a
string comparison deciding a type by spelling.

`COERCE-ITEM-BY-PLAN`'s CC moved 32 → 42 (the new `KIND-SHAPE` cond
arm plus its case dispatch); CC ledger regenerated
(`crap:emit-cc-ceilings :write t`) in an isolated clone (HEAD + only
this judgment's three files overlaid, never the shared working tree,
since a concurrent session had uncommitted edits to `src/eval/
eval.lisp`/`test/discipline-guards.lisp`/`test/cast-matrix.lisp` at
the time) and reconfirmed green on a second fresh cold run in the
same clone. Full cold gate green: 224884 pass, 0 fail, 2658 skip.

**Completes all three judgments of declared-domain-tables item 5**
(subtype §30, matches §31, coerce §32) — every judgment found at
least one genuine starvation bug (a missing dispatch arm answering
silently rather than a wrong-but-present answer), and every judgment's
OWN regression matrix caught at least one bug in that judgment's own
first-draft fix, including — for judgment 3 — a bug in a fact the
fix's own docstring had already stated correctly. Landed as `a5c52a9`
via private-index git plumbing (`feedback_shared_index_contention`),
staging only the four files this judgment touched from a shared
checkout with concurrent uncommitted work in three of the four
adjacent files.

## §33. Review of declared-domain-tables items 3 and 5 (2026-08-25)

Review pass over item 3 (arithmetic — SCOPED in §28, tables 3a/3b
never built; four fix commits landed) and item 5 (typing — all three
judgments BUILT, §30/§31/§32). Probed live throughout, per this
arc's own throughline: every prior review here found real defects by
measuring, and twice a review's own correction was itself wrong for
want of a derivation.

**Item 5: no defects found.** The three judgments were probed
against each other and against the spec, and they agree:

- The kind lattice is a genuine partial order — reflexive,
  antisymmetric, transitive, every kind under `:item`, checked
  exhaustively over all 16 kinds (256 pairs, 4,096 triples). Guard
  36's 299 cells are transcribed cells, not algebraic laws, so this
  was a new question rather than a re-run of one.
- subtype / matches / coerce AGREE on every kind pair probed:
  `map ⊑ function` in the lattice, `map{} instance of function(*)`
  true at runtime, `as="function(*)"` admits a map. No judgment
  contradicts another.
- One apparent gap — `xsl:function`'s return type `as="map(*)"`
  accepting `1` — was a HARNESS ERROR, not a defect: the probe
  declared the function and never called it, so nothing was coerced.
  Called properly, every as= site (variable, stylesheet param,
  template param, function param, function RETURN) raises XTTE0570.
  This is the THIRD harness bug in this cluster of work (after
  judgment 3's quote-nesting and this review's own wrong-arglist
  probe, which reported `SIMPLE-PROGRAM-ERROR` for all 21 cells and
  briefly looked like a uniform engine failure). The pattern is now
  explicit enough to state: **a probe that reports the same answer
  for every cell is evidence about the probe, not the engine.**

**Item 3: four defects found, all in the region the fixes claimed to
have closed, all corpus-arbitrated, all invisible to the gate.**
Region B (`+ - mod idiv` with struct operands), which §28 records as
"left leaking on purpose" under task_eab71e23, is in fact CLOSED —
every probe raises XPTY0004, and fn:sum/fn:avg's special-value
semantics survive. That much of §28 is stale in the safe direction.

The defects are all one shape: **a guard that runs AFTER the
promotion that destroys the evidence it needs, or a single-item path
that reaches no guard at all.**

1. **`fn:sum`/`fn:avg` admit `xs:anyURI` → NaN.** Corpus:
   `K-SeqSUMFunc-24`, and `-25`/`-26` mixing anyURI into a numeric
   sequence, all FORG0006. `PROMOTE-FOR-ARITHMETIC` casts any string
   to xs:double (NaN on failure) and runs BEFORE `%SUMMABLE-P`, so
   the FORG0006 guard never sees a non-numeric — by then it is a
   perfectly summable NaN.
2. **`fn:sum`/`fn:avg` admit a bare generic `xs:duration`.** Corpus:
   `fn-sum-9`/`fn-sum-10`. fe3b102 added the duration kind-check to
   XPATH-ADD's PAIR ladder; a sequence of ONE never reaches a pair,
   and `%REQUIRE-SUMMABLE`'s coarser `%SUMMABLE-P` admits any
   xpath-duration. The pair fix left the single-item path behind —
   0cd4468's "reachable before ≠ reachable after", one function over.
3. **`fn:min`/`fn:max` admit bare and MIXED-KIND durations.**
   Corpus: `fn-min-9`/`fn-max-9`, `cbcl-min-008/016/017` and the max
   twins, all FORG0006. Unchecked, the reduce orders mixed durations
   by `months × 2629800 + seconds` — an averaging fiction F&O does
   not define. §28's own neighbour check looked at duration
   COMPARISON OPERATORS (`lt`/`gt`, correctly raising) and stopped
   there; it never checked the comparison-DERIVED functions one
   layer up.
4. **`fn:min`/`fn:max`'s single-item short-circuit reaches no guard
   at all** — the same bypass as (2). `min((true()))`,
   `min((xs:QName('a')))`, `min((xs:hexBinary('FF')))` all return
   their argument.

Fixed here: 1, 2, and 3 — plus 4 for the DURATION types only, via
`%REQUIRE-ORDERABLE-DURATIONS` called deliberately BEFORE the
single-item short-circuit. Falsified by making each screen inert
under `unwind-protect`: 0/5 and 0/5 cells refuse with the screens
suppressed, 5/5 and 5/5 with them live.

**Three findings deliberately NOT fixed, chipped with their
measurements** — each is a different item's territory or needs a
prerequisite this review will not smuggle in:

- `sum("a string")` (`K-SeqSUMFunc-23`) still answers NaN.
  Instrumenting `ATOMIZE-TO-SEQUENCE` showed node atomization yields
  BARE CL strings — `sum(/r/n)` hands fn:sum `"3"`, the identical
  representation `xs:string('3')` has — so refusing bare strings
  would refuse every node sum. This is the SAME collision
  `ATOMIZE-FOR-ARITHMETIC` already documents in eval.lisp: it could
  only enforce the xs:string type error once untypedAtomic became a
  distinct typed-value, and on this path it has not. Needs that
  representation change first (task_34326e91).
- Arithmetic on an unparseable untypedAtomic answers NaN where
  `op-numeric-addmix2args-8/9` demand FORG0001 — reachable through
  the plain node path, not just XQuery constructors (`1 + /a` over
  `<a> x </a>` → NaN). The NaN is deliberate and documented as
  "matching fn:number's behavior", an XPath 1.0 carryover; the
  engine's own `xs:double('abc')` already raises FORG0001, so the
  two paths disagree. Hot path, wide blast radius (task_4897c364).
- `fn:min`/`fn:max` over QName / hexBinary / base64Binary / boolean
  return NIL or a bogus value instead of FORG0006 — item 4's
  territory ("comparison-derived F&O functions"), not item 3's
  (task_4823c69c).

**What this says about the gate, again.** All four defects sit in
the silent-failure channel §28 identified: `test/qt3-driver.lisp`
scores "spec demands an error, engine returned a value" as `:skip`,
never `:fail`. The corpus has had every one of these cells all
along. Three separate reviews of this item have now found real bugs
the suite already covered and could not report — which is the
argument for task_cc6f6ace's ratchet, restated by a third
independent instance.
