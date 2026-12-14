# Naming substrate — the name-kind table

<!-- audience: contributor -->

**Status 2026-08-22: rung 1 (this table) DRAFT and §7 RESOLVED; rung 2
(`nav:name` as a new primary generic, 11 backends, I1 contract test)
BUILT and REVIEWED — Guard 22 at 13 checks (slice, piece, cxml-stp,
fxml, sxml symbol-car and string-car, namespace-axis node, PI
targets); `*no-namespace-package*` / `scaffold-namespace-package` now
live in navigator.lisp ahead of the generic (a cold compile had a
forward reference the warm FASL cache hid); gate numbers in the
narrative:
[names-as-symbols-2026-08](~/.claude/projects/…/memory/narrative/names-as-symbols-2026-08.md).**
Rungs 3–4 (symbol-keyed `qname` + registries; unexport the string
generics) still consume this table and nothing else — if a rung needs
a fact that is not here, the fact goes here first.

## 0. The invariant

> Inside the engine, a name IS a symbol. A string that names something
> is admitted only at a boundary listed in §4, where it is resolved
> exactly once, against the namespace context the spec assigns to that
> boundary, into the symbol. Two names are the same name iff their
> symbols are `eq`.

What the invariant buys, stated as the two things a string
representation permits that a symbol forbids:

- **Deferred resolution.** A string `template` can wait to be asked
  "which namespace?" and be answered differently by two consumers
  (measured: `//template` over the XSLT30 report corpus answers 9,094
  namespace-blind and 9,078 namespace-keyed; the tree and stream
  evaluators currently disagree). A symbol carries its package.
- **Prefix-as-identity.** A string key `f:square` makes two modules
  that bind different prefixes to the same URI disagree (the
  `someweirdprefixtest` family; `lookup-function-by-expanded-name`
  carries a second-chance expansion scan precisely because the table
  is keyed "as WRITTEN"). A symbol has no prefix.

## 1. The identity layer (kind-independent)

| Spec concept | CL carrier | Notes |
|---|---|---|
| expanded name (URI, local) | **symbol** interned in the namespace's package | `eq` is name equality. Print form for humans/serialisation: `Q{uri}local` (the EQName lexical form); the package-qualified `pkg:\|local\|` form is the s-xml round-trip form. |
| namespace URI | **package**, named by the URI string; the URI itself is a symbol in that package (`#U`, `read-uri-literal`) | `cl-xml-xmlns` registry: URI ↔ package. Registered vocabularies (xsl, fn, xs, …) have fixed packages; an unregistered URI gets a package named by the URI on first sight (`scaffold-namespace-package`) and is registered so the next document agrees. **Open (§7c): the `cl-xml-uris` fallback package in `design_typed_uris_and_atoms` is a second convention for the same case; one must go.** |
| no namespace | `*no-namespace-package*` | One designated package. An unprefixed attribute, variable, component name, PI target lands here. |
| `http://www.w3.org/2000/xmlns/` | the xmlns meta-package (`com.afluentlife.xmlns`) | Namespace *declarations* are names in this package on EVERY backend (level-catalogue contract). |
| `http://www.w3.org/XML/1998/namespace` | the `xml` package | Prefix `xml` is bound by definition, never declared. |
| prefix | a **lexical binding** prefix→package, per element / per static context | Never part of identity. In s-xml it is a package-local nickname on the reading package. |
| `xs:QName` VALUE | struct `qname` = (symbol, prefix-or-nil) | The only place a prefix is *retained*: `fn:prefix-from-QName`, serialisation of constructed names, `xs:QName` casts. Equality of two values = `eq` on the symbol (XPath `eq` on QName ignores prefix). Replaces `xpath-qname` (namespace local-name prefix — three strings). |
| function identity | (symbol, arity) | Arity is part of the key for stylesheet functions, builtins and `function-lookup`. |
| XSLT **symbolic identifier** | (kind, symbol[, arity]) | "comprises the kind of component (stylesheet function, named template, accumulator, attribute set, global variable, key, or mode), the expanded QName …, and in the case of stylesheet functions, the arity." Kind is the generalised Lisp-2 cell. |

## 2. The table

Column key — **Scope**: *global* (one binding per image, may live on
the symbol itself) · *package* (per XSLT package / compile-state) ·
*module* (per stylesheet module) · *lexical* (per element or
expression). **Cross-unit**: what `xsl:include` / `xsl:import` /
`xsl:use-package` do to it — *splice* (include: one level, declaration
order), *precedence* (import: post-order import tree, overridden stays
reachable), *visibility* (use-package: private/public/abstract/final/
hidden + expose/accept/override), *n.a.*. **Shape**: *single* (one
binding per key) · *set* (a key denotes the collection of all
declarations with that name) · *ordered-set*. **Unprefixed**: which
§3 rule resolves a bare name. **Today**: measured 2026-08-22.
**Target**: the representation under the invariant.

### A. Names in documents / XDM

| Kind | Key | Scope | Cross-unit | Shape | Unprefixed | Today | Target |
|---|---|---|---|---|---|---|---|
| element name | symbol | global | n.a. | — | R-E (document's default ns) | `nav:local-name`/`nav:namespace-uri` strings on 11 backends; scaffold/piece also `sn-name-symbol`/`pn-name-symbol` (dictionary, ~0.36 ns) | `nav:name` → symbol, PRIMARY; local-name/namespace-uri DERIVED |
| attribute name | symbol | global | n.a. | — | R-0 | same | same |
| namespace node | (prefix NCName → package) | lexical to its element | n.a. | — | default ns = prefix "" | `in-scope-namespace-bindings` alist of strings (`equal` seen-table per call) | alist prefix-string → package (unchanged); the SYNTHESISED axis node's own *name* (§2 XSLT-component-adjacent row below) is its bare prefix in `*no-namespace-package*`, per XPath's own definition — **not** the xmlns meta-package, corrected 2026-08-22 after reading `navigator.lisp`'s existing `local-name`/`namespace-uri` methods for `namespace-node`, which already implement exactly this and needed no override |
| PI target | NCName, **no namespace** | global | n.a. | — | R-0 always (PI targets are never namespaced) | string | symbol in `*no-namespace-package*` |
| `xs:QName` value | (symbol . prefix) | value | n.a. | — | per constructor (§4 B4) | `xpath-qname` three strings | `qname` struct (§1) |
| namespace URI as a value (`xs:anyURI` from `namespace-uri()`, `xmlns=`) | URI symbol / package | global | n.a. | — | — | strings; `#U` exists in cl-xml-xmlns | the package's URI symbol |

### B. XPath static names

| Kind | Key | Scope | Cross-unit | Shape | Unprefixed | Today | Target |
|---|---|---|---|---|---|---|---|
| variable reference `$p:x` | symbol | lexical (let/for/quantified) or package (global) | globals: precedence + visibility | single | R-0 | `env-lookup-variable`: alist `:test #'string=` on the name as written; parser IR `(:variable "x")` | alist/plist keyed symbol, `eq`; IR carries the symbol |
| function call `p:f(…)` | (symbol, arity) | global for builtins; package for `xsl:function` | builtins n.a.; stylesheet fns: precedence + visibility | single per arity | R-F (default function namespace = `fn`) | builtins: `env-resolve-function` → `find-symbol` in the prefix's package, i.e. ALREADY a symbol (the Lisp-2 in use); stylesheet fns: `equal` table keyed "as WRITTEN" + expanded-name rescan | builtins unchanged (symbol-function IS the cell); stylesheet fns: `eq` table symbol → per-arity alist |
| atomic / schema type name (`cast as`, `instance of`, `as=`, `type=`) | symbol | global (a type name is global by expanded QName — `find-class` semantics match XSD's) | n.a. | single | R-E (default element/type ns; `xpath-default-namespace` in XSLT) | builtins → **keywords** (`resolve-atomic-type-keyword`, `typed-value-type`); schema types → `(get sym 'xsd-type)` — ALREADY a symbol property, with two string paths beside it | one path: the symbol's `xsd-type` property; builtin keywords become the `xs:` symbols (or keep the keyword as the *typed-value tag* only, never as the name — decide at rung 3) |
| name test `p:local`, `Q{u}l`, `*:local`, `p:*`, `*` | symbol, or (package, *) / (*, local-string) pattern | lexical | n.a. | — | R-E for element axis (`xpath-default-namespace`), R-0 for attribute axis | `slice-name-test-symbol` → symbol for scaffold/piece; `string=` on local + memoised URI for the other backends (`compile-node-test`, `apply-step`) | symbol `eq` on every backend via `nav:name`; wildcards stay patterns over symbols |
| `function-lookup(QName, arity)`, named function ref `p:f#2` | (symbol, arity) | dynamic | — | — | R-F | via `resolve-function-with-fake-env` strings | symbol + arity |

### C. XSLT components (carry a symbolic identifier + visibility)

| Kind | Key | Scope | Cross-unit | Shape | Unprefixed | Today | Target |
|---|---|---|---|---|---|---|---|
| named template | (template, symbol) | package | precedence (equal ⇒ XTSE0660 unless superseded) + visibility | single | R-0 (`resolve-component-name`: bare stays bare) | `compile-state-named`: `equal` table keyed `"Q{uri}local"` string; visibility key `"kind\|Q{uri}local"`; conflicts ledger same | `eq` table symbol → template; visibility keyed (kind . symbol) |
| stylesheet function | (function, symbol, arity) | package | precedence + visibility | single per arity | must be prefixed (XTSE0740) | `compile-state-user-functions` keyed as written; `*function-precedences*` | `eq` table symbol → per-arity entries |
| global variable / param | (variable, symbol) | package | precedence (equal ⇒ XTSE0630, **not yet implemented**) + visibility | single | R-0 | not located this pass (registration site not found by the probe) — **measure at rung 3** | `eq` table |
| attribute set | (attribute-set, symbol) | package | precedence + visibility; **merged** per §10.2 | ordered-set | R-0 | `compile-state-attribute-sets` `equal` on `Q{}` string; `*attribute-set-decls*` ordered list per name (built 2026-08-22) | `eq` table symbol → ordered list |
| mode | (mode, symbol) | package | visibility; all `xsl:mode` decls with one name "grouped into a named mode definition" | set | R-0; tokens `#default` `#unnamed` `#current` `#all` are NOT names | named modes → `(intern "Q{uri}local" :keyword)`; unnamed → `:default`; `compile-state-modes` keyed `mode-key` | named mode = the symbol itself; unnamed = one designated non-QName marker (keep `:default`); `#current`/`#all` resolved at compile time, never stored |
| accumulator | (accumulator, symbol) | package, **always private** | hidden across use-package | single (rules are a set inside it) | R-0 | `resolve-runtime-accumulator-name` → string key into `xslt-stylesheet-accumulators` | symbol; §4 B4 boundary for the runtime string |
| key | (key, symbol) | package, **always private** | hidden | **set** ("a set of xsl:key declarations in the same package that share the same name") | R-0 | not located this pass — **measure at rung 3** | `eq` table symbol → list of key decls; §4 B4 boundary |

### D. XSLT declarations that are NOT components, and other XSLT names

| Kind | Key | Scope | Cross-unit | Shape | Unprefixed | Today | Target |
|---|---|---|---|---|---|---|---|
| decimal-format | symbol (unnamed = default) | package | precedence; duplicates must agree (XTSE1290) | single | R-0 | `compile-state-decimal-formats` `equal` on string | `eq` table |
| character-map | symbol | package | precedence; composed via `use-character-maps` | single (composition is a graph) | R-0 | `equal` table; `resolve-character-maps` visited-set `equal` | `eq` |
| output definition | symbol (unnamed = default) | package | precedence-**merged** attribute by attribute | set | R-0 | `compile-output-spec` via `resolve-component-name` string | `eq` |
| template parameter (`xsl:param` ↔ `xsl:with-param`, tunnel) | symbol | lexical to the template / call | n.a. | single | R-0 | name strings matched per call (not measured here) | symbol `eq` |
| static variable / param (`static="yes"`) | symbol | **module**; no forward references; one execution scope per module | visible to modules included/imported AFTER the declaration | single | R-0 | — | symbol; module-scoped table |
| package name (`xsl:package name=`, `xsl:use-package`) | **URI** (not a QName) + version | global library | n.a. | single per (name, version) | — | `*package-library*` `equal` on the URI string | URI symbol (the package's own `#U` symbol) |
| `xsl:expose` / `xsl:accept` `names=` tokens | (kind, symbol-or-wildcard[, arity-or-*]) | package manifest | — | — | R-0 per token | `resolve-expose-accept-token` strings | patterns over symbols |
| `xsl:namespace-alias` | package → package (stylesheet-prefix's URI → result-prefix's URI), applied to literal result element/attribute NAMES | module | precedence | single per source package | `#default` = the module's default ns | `namespace-aliases` `equal` on URI strings | alist package → package, applied by re-interning the local name in the target package |
| `exclude-result-prefixes`, `xsl:strip-space elements=` | packages / name tests | module / package | — | — | — | strings | packages / name-test patterns |
| error code (`xsl:assert error-code=`, `fn:error`, `xsl:catch errors=`) | symbol (`err:` package by default) | value | — | — | R-0 ("a bare name simply means no namespace") | `message-error-code-spec` → `xpath-qname` | `qname` struct (§1) |
| collation | URI | global | — | — | — | URI strings (`parse-collation-uri`) | URI symbol |
| `xsl:import-schema namespace=` | URI → schema | package | precedence | — | — | strings | package |
| constructed names (`xsl:element name=` AVT, `xsl:attribute`, `xsl:namespace`) | symbol built at runtime | dynamic | — | — | R-E for element (the INSTRUCTION's in-scope default ns, or `namespace=`), R-0 for attribute | `resolve-element-name` / `resolve-attr-name` strings | §4 B4 boundary → symbol |
| initial template / initial mode / stylesheet params (external API) | symbol | invocation | — | — | as supplied (`Q{}` or prefix + caller's bindings) | strings | §4 B5 boundary |

### E. XSD schema components (each its own symbol space)

| Kind | Key | Scope | Shape | Today | Target |
|---|---|---|---|---|---|
| type (simple/complex) | symbol | global by expanded QName within the in-scope schema | single | `(get sym 'xsd-type)` + `vocab.simple-types[name]` string + per-vocab `find-type` QName — three paths to one object | the symbol property ONLY; the CLOS class named by the symbol (`design_xsd_via_clos_mop`) |
| element declaration | symbol | global | single (substitution groups = a set on the head) | define-schema-vocabulary symbols | symbol property `xsd-element` |
| attribute declaration | symbol | global | single | — | `xsd-attribute` property |
| group / attributeGroup / notation / identity-constraint | symbol | global | single | — | one property per space |

The XSD symbol spaces are disjoint by *kind*, not by package: a type
and an element may share a QName. That is again (kind, symbol) — the
symbol's plist is the natural per-kind cell and is ALREADY the
representation for types.

### F. XQuery (light; the same substrate, noted for completeness)

| Kind | Key | Scope | Today | Target |
|---|---|---|---|---|
| module namespace | package | per module (`declare namespace`, `module namespace`) | strings | package |
| `local:` functions / variables | (symbol, arity) in `http://www.w3.org/2005/xquery-local-functions` | module | — | symbol, per-module `eq` table |
| imported module functions | (symbol, arity) | module, via `import module` | — | same |

Out of scope here: SPARQL/RDF IRIs (their own identity model, already
symbol/typed-URI based in `src/rdf`), OOXML relationship ids (strings
by spec: `r:id` values are document-local tokens, not names).

## 3. Resolution rules for unprefixed names (the ONLY rules)

| Rule | Applies to | Resolves against |
|---|---|---|
| **R-E** (element/type) | element names in documents; element-axis name tests in XPath and patterns; type names; `xsl:element name=` | documents: the in-scope default namespace (`xmlns=`). XPath/patterns/type names: `xpath-default-namespace` (XSLT) / default element/type namespace (XQuery). `xsl:element`: the instruction's in-scope default namespace unless `namespace=`. |
| **R-F** (function) | unprefixed function calls and function references | the default function namespace (`fn`; XQuery may redeclare) |
| **R-0** (none) | attribute names; attribute-axis name tests; variables; PI targets; EVERY XSLT component and declaration name (template, mode, key, attribute-set, accumulator, decimal-format, character-map, output, param); error codes | `*no-namespace-package*`, unconditionally |
| reserved | `xml:` bound by definition; `xmlns`/`xmlns:p` are declarations, not names; `#default` `#unnamed` `#current` `#all` are mode tokens; `#default` in namespace-alias/exclude-result-prefixes means "the default namespace" | — |

Exception worth its own line: `xsl:function name=` unprefixed is a
static error (XTSE0740) — R-0 would make it a no-namespace function,
which the spec forbids.

## 4. Admitted string boundaries (complete list)

Every string→name conversion the engine performs. Each names the
namespace context the spec assigns; each is the ONE place a
`resolve-*` runs for that kind. Anything else comparing a name as a
string is drift (invariant I2 below).

| # | Boundary | Context it resolves against | Today |
|---|---|---|---|
| B1 | document parse: lexical QName in markup | the element's in-scope declarations (parser-maintained) | scaffold parser interns once per distinct name into the document dictionary (`scaffold-intern-names`); stp/fxml/sxml builders keep strings |
| B2 | stylesheet attribute lexical names (`name=`, `mode=`, `use-attribute-sets=`, `as=`, `type=`, `error-code=`, `names=`, `stylesheet-prefix=`, …) | the STYLESHEET ELEMENT's in-scope namespaces (§5.1.1) — not the principal's, not the user's | `resolve-component-name` (→ **SYMBOL**, phase B), `resolve-accumulator-name` (→ symbol), `eqname-uri-and-local-for-type`, `compile-error-code-eqname`. **NOT** `resolve-expose-accept-token`: an `@names` token is a PATTERN (`p:*`, `Q{}*`, `f#2`), stays lexical — interning it broke expose (phase B) |
| B3 | XPath / pattern lexical names (`p:l`, `Q{u}l`, wildcards) | the STATIC context of the expression (in-scope namespaces + `xpath-default-namespace` + default function namespace) | `env-resolve-function` (symbol), `resolve-atomic-type-keyword` (keyword), `slice-name-test-symbol` (symbol), parser IR `(:qfunc prefix local)`; `(:variable x)` carries a **SYMBOL** for `$x` / `$Q{u}x` — interned in the LEXER, which is context-free for a variable (R-0) — and a string only for `$p:x`, which needs the static context (phase A review) |
| B4 | runtime name strings: `key('n')`, `accumulator-before('n')`, `xsl:element/xsl:attribute name=` AVTs, `fn:QName(uri,lex)`, `fn:resolve-QName`, `xs:QName('p:l')`, `function-lookup`, `xsl:evaluate` | the STATIC in-scope namespaces of the CALL SITE, captured at compile time (spec: the binding "is generally made dynamically … by virtue of a string") — never the runtime document's | `resolve-runtime-accumulator-name`, `resolve-element-name`, `resolve-attr-name`, the `fn:` QName constructors |
| B5 | external API: initial template / mode / stylesheet params / `-it:` | `Q{}` form, or a prefix with caller-supplied bindings | strings through `transform`'s keywords, interned on arrival (`name-symbol`); a caller's `:parameters` alist is interned per lookup by `%assoc-name`, since its keys are written outside the compiler |
| B6 | **serialisation** (the reverse direction): symbol → `prefix:local` | the RESULT tree's namespace nodes; the `qname` wrapper's retained prefix; `xsl:namespace-alias` | serializer chain (`src/xslt/serializer/`, STP/fxml-shaped) and `piece-to-xml-octets` |
| B7 | namespace URI strings (`xmlns=`, `#U`, `register-namespace`, `xsl:import-schema`) | the registry | `find-namespace-package` (`equal` table), `scaffold-namespace-package` (register-on-first-sight) |

### 4a. What each boundary became (rungs 3A–3C, 2026-08-23)

Inside the boundary a name is a SYMBOL: `EQNAME:NAME-SYMBOL` interns
it into the package of its namespace URI, so one expanded name is one
object and comparison is `eq`. The boundaries are where it stops
being one, and after phases A–C they divide into three kinds:

**Interning boundaries** (text in, identity out) — the XPath lexer for
`$x`/`$Q{u}x`, `NAV:RESOLVE-LEXICAL-QNAME` for a prefixed reference,
the XSLT compiler's `RESOLVE-COMPONENT-NAME` / `RESOLVE-ACCUMULATOR-NAME`,
the external API (B5), and `ENV-BIND-VARIABLE`'s accept-both door for
the ~30 binding sites in XQuery and SPARQL that still pass strings.

**Rendering boundaries** (identity in, text out) — `EQNAME:NAME-STRING`
for every error message that names a component, and the serialiser
(B6), which chooses a prefix from the result tree's namespace nodes
and never from the symbol.

**Non-boundaries — text that must NOT be interned.** An `@names`
token in xsl:accept/xsl:expose is a pattern, not a name. A prefixed
variable reference `$p:x` in the parser IR is unresolved by
construction. Both were interned once, and both broke (phase B; phase
A review).

One measured exception to "identity everywhere": matching a node's
name by `NAV:NAME` costs an intern per node on a backend with no name
dictionary (STP/fxml/sxml), measured at 4 ms against the string path's
1 ms over 80,000 elements. The name-test sites therefore keep a
backend dispatch — dictionary symbol where there is one, local-name +
URI otherwise. Identity is the right model for a name; it is not free
where the dictionary was never built.

## 5. Storage decision — global cells vs per-unit tables

| Scope | Where the binding lives | Rationale |
|---|---|---|
| global: namespaces | the package | already |
| global: builtin functions | the symbol's function cell (`fn:concat` IS a CL function) | already — `env-resolve-function` finds the symbol; the call is a funcall |
| global: schema types / elements / attributes | the symbol's plist, one property per XSD symbol space | already for types (`xsd-type`); `find-class` semantics match XSD's global-by-QName identity |
| package (XSLT compile-state): the seven component kinds + non-component declarations | per-kind `eq` hash tables keyed by symbol; functions' values are per-arity | a symbol is shared by every stylesheet in the image; the global cells are one environment, stylesheets are environments over the shared symbol space — storage must be per unit |
| package: visibility / precedence / conflict ledgers | the same tables' entries (or parallel `eq` tables keyed by the same symbol) | today's `"kind\|Q{}name#arity"` string keys become (kind, symbol, arity) |
| module: static variables, namespace-alias, exclude-result-prefixes | per-module records on the compile-state | spec scope is the module |
| lexical: variables, namespace nodes, with-param | alists keyed symbol, `eq` | today `string=` |

## 6. Invariants (each one a test; feedback_contract_claims_are_testable)

- **I1 backend agreement.** For one document parsed into every
  backend, `nav:name` returns `eq` symbols node-for-node. Strike:
  level-catalogue "navigator polymorphism" row; extend the existing
  xmlns-on-every-backend contract test.
- **I2 no string comparison of names outside §4.** Drift guard in
  `tools/verify-everything.lisp`: clgrep `(string=|equal) …
  (local-name|namespace-uri|name|uri)` over `src/eval src/xslt
  src/xpath-stream src/dom`, allowlist = the §4 functions, expected
  count 0. Today's count: 52 name-shaped `string=` in `src/`, 76
  `(equal (nav:local-name …))` in `src/xslt`.
- **I3 prefix independence.** `someweirdprefixtest:myfunction` and
  its template/mode/attribute-set siblings pass with NO second-chance
  rescan in `lookup-function-by-expanded-name` (the rescan is
  deleted, not bypassed).
- **I4 one answer to the namespace question.** `//template` over
  `test/xslt30-test/report/all-test-xsl.xml` = 9,078 on the tree
  evaluator AND the stream fold; `evaluate-hybrid` cannot route to a
  different answer.
- **I5 prefix retention.** `xs:QName('p:l')` round-trips its prefix
  through `prefix-from-QName` and through serialisation of a
  constructed element; two QName values with different prefixes and
  the same symbol are `eq`-equal under XPath `eq`.
- **I6 one package per URI.** A URI first seen in a document, then
  read as `#U`, then `register-namespace`d, yields one package and
  `eq` symbols throughout — which forces §7c to be decided.
- **I7 gate.** 223,630/0 stays 223,630/0 (XTSE0630 may ADD passes).

## 6a. The truth table (built 2026-08-22)

`test/naming/truth-table.lisp` generates every (lexeme x context x
position) cell of §3, PREDICTS each mechanically from the rules in
this document, has Saxon arbitrate the prediction, and only then
measures the engine. 208 cells (184 at first cut; +24 on 2026-08-22 when the rung-3 review added explicit `namespace=` contexts to the two computed-name positions and a prefix-without-namespace flag to the constructor probe), 14 positions, discipline Guard 23.
Predicted-vs-Saxon disagreement is a defect in THIS DOCUMENT and is
fixed here first; two corrections already came back that way, both
recorded in the position docstrings:

- **`xsl:element/@name` and `xsl:attribute/@name` take a LEXICAL
  QNAME, not an EQName** — XSLT 3.0 §11.2 verbatim: "The name
  attribute is interpreted as an attribute value template, whose
  effective value must be a lexical QName." The §2D rows for these
  positions previously implied the Q{} form was available there. It
  is not, at any spelling.
- **They are ATTRIBUTE VALUE TEMPLATES**, so `Q{uri}local` written
  literally is consumed as a brace expression (Saxon builds an
  element named `Qe`). An EQName reaching an AVT must be written
  `Q{{uri}}local`. Boundary B2 in §4 now has this as a sub-case:
  the lexical form admitted at an AVT-valued name attribute is the
  POST-EXPANSION string, and expansion happens before the name is
  read at all.

The engine's divergences (24 at first cut, 16 after rung 3 phase 1) are declared in that file's
`*known-divergences*`, sorted into four mechanisms, and ratcheted in
both directions. They are the rung-3 worklist; three of the four are
squarely in the tables rung 3 rekeys.

The second cut — the Cross-unit column of §2 (include / import /
use-package) as a fourth axis — is scoped in
`docs/naming-truth-table-modularity-scope.md`, sequenced after rung 3.

## 6b. Rung 3 — what is built, and the measured shape of what is not

**Phase 1 BUILT 2026-08-22.** Mechanisms B and C of the truth table
(8 cells) are closed in the COMPUTED-NAME path: the in-scope default
namespace is a separate IR slot applied only to an unprefixed
effective name (it used to be passed as the instruction's `namespace`
AVT, which made prefix resolution unreachable whenever any `xmlns=`
was in scope), and the effective value is now required to be a
lexical QName (XTDE0820 / XTDE0850). Boundary B4 of §4 accordingly
gains a rule: **at an AVT-valued name attribute the admitted lexical
form is a QName, never an EQName, and it is the POST-EXPANSION
string.**

**Phase 2 NOT BUILT, and the reason sharpens §5.** Mechanism D — one
expanded name getting two table keys because a bare component name is
stored verbatim while a `Q{}local` reference is stored canonically —
was attempted as a one-line canonicalisation in
`resolve-component-name`. It broke 42 passing cells (XPST0008),
because `compile-variable` resolves through the same function: the
BINDING moved to the canonical form while the XPath side still looked
`$v` up by the bare string.

The consequence for this document is a fact §5 did not previously
state: **the component-name canonical form spans the XSLT↔XPath
boundary, and the crossing point is the variable environment.** A
string canonicalisation must therefore run inside
`env-lookup-variable`, whose docstring records it as the hot path
("a `for` loop calls it once per iteration"). Interning once into a
symbol and comparing with `eq` is not merely the tidier option there;
it is the only one that does not put string work in that loop. Rung 3
phase 2 is therefore the symbol conversion proper, and its scope is:

| Site class | Count (measured 2026-08-22) |
|---|---|
| `resolve-component-name` call sites | 15 by regex, **at least 16** — the count itself was wrong, `compile-variable`'s call spans lines and was missed until it failed |
| component-table `gethash` sites | ~17 across 8 functions |
| string-shaped consumers needing rework | `component-name-match-tier`, `resolve-expose-accept-token`, `expanded-function-name`, `lookup-function-by-expanded-name` (and its second-chance rescan, which the conversion DELETES — invariant I3) |
| parallel identity schemes to fold in | modes are `(intern "Q{uri}local" :keyword)`; accumulators keep their own `uri|local` form |
| the XPath side | `env-bind-variable` / `env-lookup-variable` keys, and the parser IR `(:variable "x")` |

## 7. Open decisions — RESOLVED 2026-08-22 (David accepted the recommendations)

- **a. RESOLVED: keyword stays the dispatch TAG; the `xs:` symbol is
  the NAME.** No `apply-xs-constructor`/`typed-value` churn forced by
  naming alone — the 22-branch `string=` dispatch there still becomes
  a rung-3 `case`/`gethash` over the SYMBOL (that part of the finding
  stands), it just doesn't need the keyword retired to do it. Kept
  separate because they answer different questions: the keyword is
  "which typed-value shape", the symbol is "which name" — collapsing
  them would make the tag carry namespace weight it doesn't need.
- **b. RESOLVED, confirmed by rung 2.** `:default` stays the keyword
  marker for the unnamed mode; a *named* mode's `nav:name`-shaped key
  is a real symbol. `#current`/`#all` remain compile-time tokens,
  resolved to a mode reference before anything is stored — nothing in
  rung 2 needed to represent them as data.
- **c. RESOLVED: scaffold's register-on-first-sight is the ONE
  convention; the `cl-xml-uris` holding pen from
  `design_typed_uris_and_atoms.md` is superseded, not built.**
  Confirmed empirically in rung 2, not just recommended: the I1
  contract test interns the SAME URI through three independent paths
  — `scaffold-namespace-package` (scaffold/slice), the default
  `nav:name` method's own call to it (cxml-stp), and an already-
  interned symbol reused as-is (sxml) — and all three land in `eq`
  packages. A second fallback convention would only ever be a way to
  accidentally defeat that.
- **d. RESOLVED: `eq` on symbol → per-arity alist.** Not yet built
  (rung 3 — `compile-state-user-functions` and the builtin function
  registry).
- **e. RESOLVED, and the resolution is narrower than either option
  offered: `nav:local-name`/`nav:namespace-uri` are UNCHANGED,
  full stop — not derived, not replaced, not deprecated.** Building
  rung 2 surfaced why "derived default methods" (the original framing
  of this decision) was the wrong shape to even offer: for every
  backend but the three overrides, `nav:name`'s OWN default method
  is `(intern (local-name n) (namespace-uri n))`-shaped — it consumes
  the strings, it does not produce them. Turning `local-name` around
  to derive FROM `name` would mean unwinding a symbol back into a
  string (`symbol-name` plus a package→URI lookup) at sites like
  `stp:element` that already have the string sitting in a struct
  slot — strictly slower, for no reader. `local-name`/`namespace-uri`
  stay the string API (serialisation boundary B6 needs them
  regardless); `nav:name` is the identity API; I2's rung-4 allowlist
  names call sites that need the STRING deliberately (error messages,
  `qualified-name`, the serializer), not these two generics
  themselves.
