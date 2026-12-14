# The symbol conversion — scope

<!-- audience: contributor -->

*Rung 3 of names-as-symbols, the part every phase deferred. Scoped
2026-08-22 after the meta review; not built.* Companion to
[naming-substrate-spec.md](naming-substrate-spec.md) (the rules) and
[naming-truth-table-modularity-scope.md](naming-truth-table-modularity-scope.md)
(the second measurement cut).

## 1. What is being claimed, and what the evidence now is

The hypothesis: inside the engine a name IS a symbol (invariant I1 of
the substrate spec). Today that holds at the navigator layer
(`nav:name`, rung 2) and not at the XPath/XSLT/XQuery component and
variable layer, where three phases of rung 3 built a consistent
STRING representation instead — `Q{uri}local`, canonical per
component kind, raw for variables.

What the string work produced is the evidence for the conversion:

| Finding | Where | Class |
|---|---|---|
| `x` declared, `Q{}x` referenced (and reverse) — mechanism D | truth table, 24→6 cells | two spellings, one name |
| `(URI u):f` built as a function key | phase 2 | formatter applied to a resolved form |
| variable visibility key canonical, binding raw (accept-003) | phase 3 review | two spellings |
| override target / signature compared across spellings (XTSE3058/3070 spurious) | phase 3 review | two spellings |
| `mode\|m` looked up in a table keyed `mode\|Q{}m` (XTDE0045 lost) | phase 3 review | two spellings |
| `Q{}*` tested `(null uri)` against `""` | phase 3 review | two spellings of "no namespace" |
| function-lookup turned URI back into a prefix; arg conventions keyed by written prefix | phase 3 review | behaviour keyed on LEXICAL form |

Every row is a spelling-equality defect. Under symbol identity the
first six cannot be written: there is one object per expanded name
and `eq` is the only comparison. The seventh is deeper — a behaviour
table keyed on how the reference was *written* — and symbols force
it to key on the function's identity (its symbol's package), which
is the correct key.

The measured cost of NOT converting: phase 1 canonicalising one
resolver broke 42 cells; phase 2 canonicalising both broke 1,743 gate
checks. Those numbers are not "the string approach needs more care";
they are the size of the boundary the representation has to cross in
one move, and they are the design constraint for §4.

## 2. The representation

A name is a symbol interned in the package that represents its
namespace URI — `(scaffold-namespace-package uri)`, or
`*no-namespace-package*` for no namespace — i.e. **the same symbol
`nav:name` already produces for a node with that expanded name.** A
variable `$x` and an element `<x/>` in the same namespace ARE the same
symbol; what distinguishes them is the TABLE they are looked up in
(variables: the environment; components: the per-kind tables), which
is the spec's own identity model — a component is (kind, name[,
arity]) — and CL's own Lisp-2 model, as David put it: XPath maps to a
Lisp-2.

Consequences, each one a simplification:

- `env-lookup-variable`: `assoc … :test #'eq` (today `string=`).
- Component tables: keyed by symbol, or `(symbol . arity)` for
  functions. `canonical-component-name` and `mode-name-key` (which
  already interns — into KEYWORD, a package that cannot carry the
  namespace) are replaced by interning into the namespace package.
- "No namespace" has one representation, the no-namespace package;
  `(null uri)` vs `""` cannot recur.
- The lexical form (`$a:x`, `Q{u}x`, `x`) is consumed ONCE, at
  resolution, and never compared again.

What is NOT proposed: interning in the lexer. A prefix cannot be
resolved without the static context (in-scope namespaces, default
namespaces per R-E/R-F), and the XPath lexer has none. The parser IR
keeps carrying the lexical form; **resolution returns a symbol** —
one site per language (§3, column "resolves"). This is the same
factoring the engine already has (`nav:resolve-lexical-qname` is
that site for XPath today; it returns a string), so the conversion
is a change of return type at the existing chokepoints, not a new
pass.

## 3. Inventory (measured 2026-08-22)

Producers — where a lexical name enters:

| Language | Lexeme shapes | Resolves at | Sites |
|---|---|---|---|
| XPath | `$Q{u}l` (lexer emits canonical string), `$p:l`, `$l` (raw) | evaluator `:VARIABLE` arm, eval.lisp:2740, via `nav:resolve-lexical-qname` | 1 arm; 6 resolve calls in eval.lisp |
| XSLT | `name=` attributes, AVTs | `resolve-variable-name` / `resolve-component-name` / `%resolve-component-name` (compiler.lisp) | 33 call sites in compiler.lisp, 3 in xslt.lisp |
| XQuery | own lexer; group-by keys are a string OR `(new-var expr)` | `resolve-group-key`, FLWOR binders | ~20 bind, 2 lookup (xquery/eval.lisp) |
| SPARQL | `?x` / `$x` — a different namespace model (no prefixes) | its own evaluator | 4 env sites (sparql/eval/eval.lisp) |
| Runtime values | `xs:QName` / `fn:QName` structs (uri, prefix, local) | function-lookup, fn:key, error codes | eval.lisp, fn/context.lisp |

Binders of the shared environment (`env-bind-variable`): XPath 5
(for, let, quantified ×2, for-generator); XQuery ~20 (FLWOR, window
clauses ×6, group-by, function params, library variables); XSLT
static-exclusion 3. XSLT's own binding store is
`transform-context-vars` (47 mentions in src/xslt; the alist is
handed to `make-environment :variables` at every XPath call) plus
`*xslt-global-vars*`, appended at pattern evaluation.

Consumers of name identity beyond lookup: `check-override-target`,
`check-override-signature`, `record-visibility`, the accept/expose
wildcard tiers (`component-name-match-tier`), `*xsl-function-memo*`
keys, `named-fn-key` (reflection: `function-name()` must produce a
QName VALUE, so this is a boundary, §5), error messages.

Tests that bind by string name: test/discipline-guards.lisp,
test/naming/truth-table.lisp (the table drives the engine through
stylesheets, so only its harness helpers bind directly).

Instrument notes from the inventory, recorded so the builder does not
repeat them: clgrep's regex anchored on `(env-bind-variable` missed
every package-prefixed call (`eval:env-bind-variable`) — 20 of 28
sites; and the evaluator's variable arm is written in UPPERCASE, so
every case-sensitive search for `:variable` missed the one arm that
matters.

## 4. Phases — one boundary per phase, the environment first

The constraint from §1: a representation cannot be half-crossed. The
way to convert without a 1,743-check big bang is a **transitional
interning helper that accepts both**: `(eval:name-symbol x)` returns
`x` if it is already a symbol and resolves-and-interns if it is a
string. Both sides of any boundary then agree by construction — the
interning IS the canonicalisation, done once, idempotent — and sites
migrate one at a time while the gate stays green. The string case
does not get patched again; it gets interned at the door and is gone
behind it. The helper is removed in phase D.

**Phase A — the variable environment.** `env-bind-variable` and
`env-lookup-variable` intern their NAME through the helper and compare
with `eq`; the `:VARIABLE` arm interns its resolved name (memoised
per IR node — see risk 3). All ~30 binders keep passing strings and
work unchanged; then each is converted to pass the symbol its own
resolution produced, and the helper's string arm becomes a
`check-type` (the contract is testable: a string reaching the
environment is a gate failure). XSLT's `transform-context-vars` and
`*xslt-global-vars*` are converted with it — they are the same alist.
Closes the truth table's two variable cells (ratchet 6→4) and the
`$a:x`/`$b:x` same-namespace case, which is raw-lexeme-equal today.

**Phase B — component tables.** `resolve-component-name` returns a
symbol; `canonical-component-name` and `mode-name-key` retire; each
per-kind table (template, mode, key, attribute-set, function ×arity,
character-map, output, accumulator, decimal-format) is keyed by it.
The phase-3 per-kind sites are exactly this list — phase 3 was the
reconnaissance for this phase. `component-name-match-tier` tests
`(symbol-package s)` against the no-namespace package for `Q{}*`.
Mechanism D closes entirely (ratchet 4→~2: A and E remain, neither
is a naming-identity mechanism).

### Phase B as built (2026-08-23)

Two corrections for phase C and D to inherit:

- **A string key is a serialisation.** Stage 1 (structured keys, names
  still strings) was meant to be a no-op and took five attempts,
  because six sites read the key's TEXT — splitting `kind|name` on
  `|`, splitting `name/arity` on `/` with an all-digits guess, sorting
  and printing keys into messages. Before changing what a key MEANS,
  find everything that reads what it SAYS.
- **A pattern is not a name.** The `@names` tokens of xsl:accept and
  xsl:expose carry wildcards (`p:*`, `Q{}*`) and `#arity`; they stay
  lexical and must NOT be interned. Phase C's boundary list should
  name them explicitly as a non-boundary.

**Phase C — boundaries (spec §B1–B7).** Where a symbol must become a
lexical or value form again: `function-name()` / `named-fn-key`,
`xs:QName` ↔ symbol at function-lookup and fn:key (the struct's
(uri, local) is exactly (package, symbol-name)), `xsl:message` and
error text, the Swift emit (names as symbols is what the Swift side
already wants — its dictionary representation), the serialiser's
prefix choice (unchanged: prefixes live on the qname `(symbol .
prefix)` pair, spec §2). Behaviour tables keyed by prefix
(`arg-conventions-for-fn`, `+function-namespace-uri-packages+`) key
by package.

**Phase D — rung 4.** Collect XQuery's `typeswitch` operand variable
(minted today as `(format nil "_ts_~D" (random 1000000))` — a `gensym`
is unique by construction, cannot collide with a user name, and does
not grow a package; found by phase A's probe). Remove the transitional
helper's string arm,
unexport the string name generics the spec's §7 lists, delete
`eqname.lisp`'s `canonical-component-name`. The spec's invariant I1
becomes a discipline guard: no `string=` on a name anywhere in src/
(enforceable with code-query over `//call[@name='string=']` whose
argument is a name-producing call — union the node shapes).

Phase A is the hypothesis test. If A lands green with the table at 4
and the ceilings holding, the rest is mechanical; if A cannot land,
the reason is the finding.

## 4a. What phase A actually did (built 2026-08-23)

Two corrections to §4, both measured rather than reasoned:

**The seam is the environment boundary, not the resolver.** Interning
in `resolve-variable-name` — one line, and every variable-ish IR slot
becomes a symbol for free — was tried first and is wrong: that name is
also a COMPONENT IDENTITY (the visibility table's `kind|name` key, the
list an xsl:override is checked against, the globals list
`apply-overrides` removes by), and the accept path looks a global's
BINDING up by its visibility key. The two sides cannot move
separately; doing so reproduced the phase-3 review's five failures
exactly (accept 30→25, override 54→51, mode 120→111, 25 spurious
XTSE3050, `$p:f-ref` unbound). **Phase B must therefore move the
component tables and the IR together, in one commit** — that is now a
measured constraint on B, not a preference.

**The boundary is diffuse on the XSLT side.** §3 predicted binding
sites; it missed that the transform context's alist is also written
directly by `establish-focus`'s `extra-vars` (an accumulator rule's
`$value` — 9 mode cases), by xsl:iterate's two binding paths, by
xsl:evaluate's map keys, and by `env-with-bindings` (function-item
params bypass `env-bind-variable` entirely). The rule that would have
found them all up front: **enumerate writers of the alist, not callers
of the binder.**

Phase A did NOT convert XQuery's ~20 binders or SPARQL's 4 — they pass
strings through `env-bind-variable`, which interns. That is the
transitional arm working as designed, and it is what keeps A small.

**Where the intern is paid (from the review, 2026-08-23).** Phase A's
first cut interned on the REFERENCE side per evaluation and was 5–25%
slower than the `string=` alist on every benchmark row; the review
moved the intern into the LEXER for `$x` and `$Q{u}x` (context-free:
R-0, expanded URI) so the IR carries the symbol and a reference costs
one `symbolp` — now 9–25% faster than base. The identity layer
(`*no-namespace-package*`, `scaffold-namespace-package`, `name-symbol`)
lives in the base `eqname` package for that reason, re-exported by
`nav:` and `eval:`. The same logic is phase B's performance case: the
XSLT IR still carries STRINGS for `xsl:variable`/param names, so
`exec-variable` and the param binders intern per execution (neutral on
the for-each row, 47 → 47); when B's IR carries symbols those interns
vanish. Measure the call-template row then.

## 5. Risks, each with the probe that settles it before the build

1. **XQuery's key shapes.** `resolve-group-key` accepts a string or
   `(new-var expr)`; window clauses bind six names per iteration.
   Probe: list every `env-bind-variable` call in xquery/eval.lisp
   with the expression that produced NAME — are any built by
   `format`/concatenation (a name minted at runtime must still be
   interned, never compared as a string)?
2. **SPARQL's namespace model.** `?x` has no namespace; it interns
   into the no-namespace package and cannot collide with an XSLT
   `$x` because they never share an environment — verify that claim
   (4 sites) rather than assume it.
3. **Interning on the hot path.** The `:VARIABLE` arm runs per
   reference evaluation; `for` calls `env-bind-variable` per
   iteration. `intern` costs a hash lookup; memoise the resolved
   symbol on the IR node (precedent: `*xsl-function-memo*`), and
   measure on the qt3 `for`/`let` sets and the stream fold before and
   after. Expected: `eq` assoc beats `string=` assoc; the scan-perf
   ledger's "do not build" verdict on eq-vs-string= was about node
   NAME comparison under the dictionary representation, a different
   regime, and is not re-litigated here.
4. **The default-namespace rules at resolution.** R-E vs R-F vs R-0:
   a variable is R-0 (no default namespace applies — `$x` is always
   no-namespace), a function is R-F, an element test R-E. Today the
   string resolvers encode this by which function is called; the
   symbol resolvers must too, and the truth table's position axis
   already exercises all three. No new cells needed; the existing 236
   are the acceptance test.
5. **Tests that inspect keys.** gap-55/56 drive through stylesheets;
   the discipline guards and the truth-table harness bind directly —
   two files to update, counted.
6. **Warm-image hazard.** Changing what the environment holds is a
   representation change, not a defstruct slot change, so the live
   image survives a reload; but every verification is cold
   (`tools/clone-gate.sh`) per the build brief.

## 6. Verification plan (the builder's own, per feedback_build_self_verification)

- Truth table: 236 cells, ratchet 6 → 4 after A, → 2 after B. Both
  directions declared.
- Gate with the ceiling suite; `tools/clone-gate.sh` on the staged
  state; the pinned-clone name-diff on the five package sets and on
  the qt3 `for`, `let`, `prod/VarRef`, `prod/EQName` sets, reported
  by case name.
- A new discipline guard at phase A: `(check-type name symbol)` in
  the environment's two entry points, so the contract is a test.
- Performance: the `for` sets and the stream fold, before/after, in
  the narrative.

## 7. Size

Phase A touches 2 environment functions, 1 evaluator arm, ~30 binder
sites (mechanical once the helper exists), the XSLT context alist,
2 test files. Phase B is the phase-3 site list (≈36 calls in
compiler.lisp/xslt.lisp) plus ~6 in eval/fn. Phase C ≈ 8 boundary
sites. Each phase is one commit with a review; A is the one that
decides.
