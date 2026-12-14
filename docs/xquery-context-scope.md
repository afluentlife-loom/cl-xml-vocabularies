# XQuery evaluation context — Phase 0 enumeration

<!-- audience: contributor -->

**Arc:** xquery-environment-layer (narrative entry
`xquery-environment-layer-2026-08.md`).
**Phase 0 deliverable:** enumerate and measure. No engine code.
**Base:** branch `xquery-env-layer` off `main` @ `f35c918`.
**Measured:** 2026-08-26, Opus 5 build.

> **Base correction, recorded because it voided a first pass.** The
> session's opening measurements were taken on `typing-rung-item24`
> @ `aba0358`, seven commits behind main and WITHOUT `7727ea4`. On
> that tree nothing in `src/xquery/` emitted the
> `(:default-element-namespace …)` stamp, and the conclusion "the
> XQueryX path starves where the XSLT path does not" looked solid and
> was FALSE. Re-measured on main: the translator emits it from four
> sites. Every number below is from the post-switch tree.
> ([[feedback_reading_a_gate_result]], stale-base clause.)

---

## 1. The declared components (XQuery 3.1 §2.1.1, §2.1.2)

Source: W3C XQuery 3.1 Recommendation, fetched to scratchpad and
extracted by definition anchor (`dt-*`). Definitional sentences are
quoted verbatim per [[feedback_spec_prose_in_docstrings]]; the full
extraction is `context-components-verbatim.txt` (23 KB) and should be
copied beside the table when Phase 1 builds it.

**Count: 22 static + 17 dynamic-additional = 39 components.**

The containment relation is declared, and it governs the table's
shape — §2.1.2, verbatim:

> "The dynamic context consists of all the components of the static
> context, and the additional components listed below."

So there is ONE component set with a static/dynamic partition, not
two sets. An engine may legitimately hold a "static" component in a
runtime object; what it may not do is lose the distinction between
*declared statically* and *available dynamically*.

Anchors excluded as terminology rather than components: `collation`,
`substitution-group`, `focus`, `singleton-focus`, `context-node`,
`initial-context-item`, `external-function`,
`implementation-defined-function`, and the two container definitions
`static-context` / `dynamic-context`. `issd` (in-scope schema
definitions) is a generic term whose three parts are counted
separately, as the spec directs ("It includes the following three
parts").

### 1.1 Scoping algebras — FIVE, not three

The narrative's scoping estimated three algebras (prolog / lexical
with shadowing / import-derived). Classifying all 39 gives **five**.
Recording the correction here rather than quietly widening it, since
this arc's own memory says scoping estimates have been wrong in this
direction four times.

| # | Algebra | Shape | Components |
|---|---------|-------|-----------|
| A | **Prolog-scoped** | one declaration site, module-wide, no composition | XPath 1.0 compat mode (XQuery fixes it `false`), default function namespace, static base URI, construction mode, ordering mode, default empty order, boundary-space policy, copy-namespaces mode, default collation, statically known collations, statically known decimal formats |
| B | **Lexical with shadowing** | accumulates along an ancestor/preceding-sibling path; inner shadows outer | statically known namespaces, default element/type namespace, in-scope variables, context item static type |
| C | **Import/external-derived** | NOT tree-derivable; needs an external input document | in-scope schema types / element declarations / attribute declarations, statically known documents, statically known collections, statically known default collection type, statically known function signatures (A+C — see below) |
| D | **Focus (evaluation-varying)** | changes per item during evaluation; the only algebra that is not a function of the program text | context item, context position, context size, variable values |
| E | **Fixed-per-execution** | constant across one query run, supplied by the environment | current dateTime, implicit timezone, default language, default calendar, default place, named functions, available documents / text resources / collections / URI collections, default collection, default URI collection, environment variables |

**Correction (Fable review).** *Statically known function signatures*
was first classified B, on the assumption that inline function
expressions extend it lexically. The verbatim text refutes this: its
sources are "the built-in functions, functions declared in the current
module …, module imports …, constructor functions for user-defined
types" (verbatim.txt:149–171), and an inline function extends
*in-scope variables* with its parameters (verbatim.txt:135–141), not
the signature map. No lexical construct extends it in XQuery 3.1, so
it is prolog + import derived (A+C), a module-wide lookup. This
matters exactly where §1.1 says algebra matters — B is the only
algebra with composition, so the first classification would have sent
Phase 2 to build a shadowing fold for a flat lookup.

Two consequences for the build:

- **D is the algebra the accessor idea does not reach.** A/B/C/E are
  functions of (program text, external input). D is a function of
  evaluation state, so "the context at a node" is well-defined for 35
  of 39 components and undefined for 4. Phase 2's accessors should
  cover A, B and C and *declare* D as out of the accessor model rather
  than pretend to compute it. This is the boundary question from the
  scoping, answered earlier and more cheaply than expected — but see
  §6, it is answered for the WRONG reason to call the boundary closed.
- **B is the only algebra with composition**, so it is the only one
  where a leak/starvation obligation in the compare-table sense can be
  derived at all. A, C and E are lookups.

---

## 2. XQueryX contributors, and what the translator does with them

### 2.1 The vocabulary is finite and enumerated

The W3C's own XQueryX→XQuery serialiser
(`test/qt3tests/tools/xqueryx.xsl`, 1,983 lines) carries one template
per element; its `match="xqx:…"` patterns are an authoritative
vocabulary census: **196 element names**, of which **16 are prolog
declarations** plus 7 module-structure elements.

### 2.2 Corpus census (measured over all 29,046 XQueryX files)

Files containing a `<xqx:prolog>`: **4,562** (15.7%). Per-declaration
file counts:

| declaration | files | translator | component it feeds |
|---|---|---|---|
| `functionDecl` | 2,075 | **translated** | statically known function signatures |
| `namespaceDecl` | 1,731 | **channel** (2nd value) | statically known namespaces |
| `varDecl` | 792 | **translated** | in-scope variables / variable values |
| `schemaImport` | 630 | dropped | in-scope schema definitions (all 3) |
| `optionDecl` | 308 | dropped | (implementation-defined; no §2.1.1 component) |
| `defaultNamespaceDecl` | 228 | **IR stamp** | default element/type ns, default function ns |
| `moduleImport` | 140 | dropped | known function signatures, known namespaces |
| `baseUriDecl` | 91 | dropped | static base URI |
| `constructionDecl` | 78 | dropped | construction mode |
| `versionDecl` | 56 | dropped (correctly — no component) | — |
| `copyNamespacesDecl` | 56 | dropped | copy-namespaces mode |
| `decimalFormatDecl` | 52 | dropped | statically known decimal formats |
| `emptyOrderingDecl` | 41 | **IR stamp** (2026-08-26) | default order for empty sequences |
| `contextItemDecl` | 36 | dropped | context item static type + initial context item |
| `orderingModeDecl` | 33 | dropped | ordering mode |
| `defaultCollationDecl` | 20 | dropped | default collation |
| `moduleDecl` | 2 | — | statically known namespaces |
| `boundarySpaceDecl` | **0** | dropped | boundary-space policy |

Two findings that only a census gives:

- **`boundarySpaceDecl` occurs in ZERO of 29,046 files — and the
  reason is worse than "no corpus case exercises it".** The count is
  right; the first diagnosis here was wrong, and the Fable review
  found why. **27 XQueryX twins exist** under
  `test/qt3tests/xqueryx/prod/prod-BoundarySpaceDecl/` whose source
  queries DO declare boundary-space (e.g. boundary-space-002's
  `<test>` in `prod/BoundarySpaceDecl.xml` contains `declare
  boundary-space preserve`) — and whose `<xqx:prolog>` elements are
  **empty**. The W3C converter dropped the declaration silently; only
  2 cases are recorded in `tools/xqx-conversion-failures.properties`.

  So these rows are not *unarbitrable*, they are **poisoned**: the
  twins translate cleanly and assert the wrong thing. The set is in
  neither `*qt3-implemented-sets*` nor `*qt3-xquery-band-sets*` today,
  so nothing is currently wrong — but the moment it enters the band,
  corpus defects present as engine failures. **Phase 3's remedy is
  exclusion or a text-parse fallback for this set, not a
  "no-corpus-case" marker.** This is
  [[feedback_uniform_probe_answer_is_harness]] in its most expensive
  form: a uniform zero that reads as "nothing to test" and actually
  means "the oracle lost the input".
- **The drop list is ranked backwards from impact.** `schemaImport`
  (630 files) and `defaultCollationDecl` (20 files) are both "dropped",
  but the second changes the answer of every collation-sensitive
  comparison while the first mostly changes types. The translator's
  own docstring already says two of the dropped set carry real
  runtime consequence; the census says which ones are actually reached.

### 2.3 The translator's docstring is already the declared table

`prolog-decls` (src/xquery/xqueryx.lisp:1553) enumerates the dropped
set in prose, distinguishes the two that now have channels, and flags
the two whose absence is behavioural rather than a no-op. It also
records that an earlier version of this same docstring claimed all of
them were lost — i.e. the prose has already drifted once and been
corrected once.

**This is the Phase 1 argument in miniature.** The knowledge exists,
is correct today, is written where only a reader of this one function
will find it, and has a demonstrated drift rate. Phase 1 does not
discover it; Phase 1 moves it somewhere a guard can check it.

---

## 3. How the engine actually carries context — four mechanisms

> **This section has been wrong three times.** v1 claimed the engine
> models 9 of 39 components across three mechanisms. It is **at least
> 22**, across **four** mechanisms — and the mechanism v1 missed is
> the largest one. The successive errors are kept visible (§3.3, §3.4)
> rather than quietly corrected, because Phase 1 was about to
> transcribe this census into a table as declared truth, which is the
> exact failure this instrument family exists to prevent. **The
> mechanism taxonomy below is sound; the component census in §3.3 is
> marked UNVERIFIED and must be rebuilt, not copied.**

There is no single *named* context object, but the engine has
something much closer to one than the first census reported. Four
mechanisms:

**(a) `xpath-runtime` — the de-facto dynamic context**
(`src/fn/runtime.lisp:24–69`). A **16-slot struct** (counted via
`sb-mop:class-slots`, not read off the source — the "15" first
written here was transcribed from the review report without
measurement, which is the same error one level down: *a number
inherited from a reviewer is inherited, not verified*) whose own
docstring reads *"Dynamic environment for XPath (and XSLT)
evaluation"* under a section comment `--- XPath dynamic context
(§2.1.2) ---`. It carries **context item, context position, context
size, variables, implicit timezone**, plus `xslt-base-uri` (read by
`fn:static-base-uri`) and `document-resolver` (available documents).
Bound via `fn:with-xpath-context`. The first census saw only the
macro and never looked at the struct behind it — so it described the
engine's principal dynamic-context object as "a special variable".

One slot is self-documented dead: `current-datetime`, "Superseded by
`*CURRENT-DATETIME-PIN*` … nothing reads it."

**(b) Struct slots** — `src/eval/environment.lisp`:

- `static-context` (4 slots): `namespace-packages` (prefix →
  implementation package for *function* resolution — an engine
  mechanism, not a §2.1.1 component), `namespace-bindings`
  (= statically known namespaces), `implicit-timezone`,
  `max-range-size` (not a spec component; an implementation safety
  limit).
- `environment` (3 slots): `variables` (= variable values),
  `context-item`, `static`.

**(c) Special variables** — context-carrying specials across six
files: `dom:*default-element-namespace*` (navigator.lisp:367),
`dom:*static-namespace-bindings*` (navigator.lisp:358),
`*xpath-1.0-compat*` (eval.lisp:1441),
`*copy-namespaces*` (xslt/builder.lisp:709), `*current-datetime-pin*`
(datetime.lisp:177), `*default-implicit-timezone-minutes*`
(datetime.lisp:271), `*decimal-formats-registry*`
(format-number.lisp:53), `*uri-resource-overrides*` (runtime.lisp:238).

**Two entries from the first census are withdrawn**, both put there by
name-pattern rather than by what reads them:

- `*collation-table*` (collation/compare.lisp:9) — a codepoint→weights
  hash consumed by `char-weights` as `(gethash cp *collation-table*)`.
  Part of one collation's implementation, not a URI→collation mapping.
- `*document-base-uris*` (navigator.lisp:776) — read by `dom:base-uri`
  (navigator.lisp:785) as a per-document map. That is the **data-model
  node property** `base-uri` (`fn:base-uri` of a node), a different
  concept from the static context's *Static Base URI* component
  (row 11). Same name, different question.

**(d) IR stamps** — `(:default-element-namespace uri ir)`, a declared
IR head (`ir-manifest.lisp:59`, with a compile-stamp operand position
registered at compiler.lisp:287), emitted by the XSLT compiler
(compiler.lisp:346) and by the XQueryX translator from four sites
(xqueryx.lisp:1490, 1550, 1620, 1644), consumed by rebinding the
special in (c) at xquery/eval.lisp:147. XPath 1.0 compatibility mode
is carried the same way from XSLT backwards-compatible scope.

### 3.1 Multiple carriers — but mostly CHAINS, not rival authorities

The first version of this section claimed three components had "two
carriers each" with "different readers consulting different carriers".
Reviewed and re-measured: **that is true of exactly one of the three.**
The distinction it missed is between a *precedence chain* (a
documented fallback, one authority) and *parallel authorities* (two
places a reader might legitimately consult, no declared winner). Only
the second is a defect; the first is a design.

| component | shape | verdict |
|---|---|---|
| **context item** | `(setf (environment-context-item step-env) node)` **and** `fn:with-xpath-context (:context-item node …)`, in the same `let` (eval.lisp:7277–7283) | **PARALLEL — confirmed.** The docstring at eval.lisp:7261–7266 states both channels are read by different consumers, with QT3 `reverse-003` as the proving bug. The one real row. |
| statically known namespaces | `(or (environment-namespace-bindings env) nav:*static-namespace-bindings*)` at both binding sites (eval.lisp:41–43, 7328–7330) | **CHAIN.** Two cells, one authority, `or`-ordered; all component readers read the special. Not the defect the first version described. |
| implicit timezone | `static-context` slot → `xpath-runtime` slot → `*default-implicit-timezone-minutes*`; `get-implicit-timezone-minutes` is literally `(or (xpath-runtime-implicit-timezone *xpath-runtime*) *default-implicit-timezone-minutes*)` (datetime.lisp:294–295) | **CHAIN — row withdrawn.** The special is the declared DEFAULT, its docstring says so, and the struct slot feeds the runtime slot at eval.lisp:53. |
| variable values | `environment-variables` **and** `xpath-runtime-variables`, copied at eval.lisp:52 | **NEITHER — the runtime cell is WRITE-ONLY.** `clgrep` across src/test/tools finds `xpath-runtime-variables` only as a package export (fn/package.lisp:44): nothing reads it back. The copy on every eval entry is dead weight, the same class as the self-documented dead `current-datetime` slot beside it. v2 called this "a fourth instance of the same pattern" — a classification standing in for a measurement, which is the trap this document keeps falling into. |

**A real defect found on the way — chipped when this section was
written, FIXED 2026-08-26:** `env-implicit-timezone` fell back to
`default-implicit-timezone` — the **server's host timezone** — while
the `fn` path falls back to a declared UTC-0. Two different defaults
for one component, and the host-derived one is the behaviour
datetime.lisp's docstring says was deliberately removed.

`clgrep` found no callers. That was **re-verified through a second
substrate** before acting — SBCL's compiled-code xrefs
(`sb-introspect:who-calls`), which read the FASL graph rather than the
source text, with two non-empty controls to prove the probe was not
simply answering NIL to everything (`get-implicit-timezone-minutes` →
6 callers, `environment-implicit-timezone` → 2).

The xref pass corrected the SCOPE: it is **two functions, not one**.
`default-implicit-timezone` — the one that actually calls
`get-decoded-time` — was separately exported and its *sole* caller was
`env-implicit-timezone`. Removing only the wrapper would have left the
host-clock derivation exported and reachable, i.e. the reported defect
intact. Both were removed; a tombstone comment at the old site records
why, so it is not re-added.

`environment-implicit-timezone`, the struct SLOT, is untouched and
stays: it is the live chain this table classifies as CHAIN, feeding the
`xpath-runtime` slot at eval.lisp:53.

**The gate could not have caught this, and that is worth recording.**
Measured while removing it: severing the implicit-timezone code path
fails 27 QT3 cases, so the suite observes the *path* — but moving the
declared default from 0 to +08:00 fails **none**. The corpus writes
those assertions to be timezone-invariant on purpose
(`adjust-date-to-timezone(current-date(), implicit-timezone()) eq
current-date()`; differences and comparisons that shift equally on both
sides). So conformance testing is structurally blind to the VALUE of
this component. Having exactly one declared default is not a tidiness
preference here — it is the only guard that exists.

The **"eight sites, not three"** analogy to
[[design_declared_domain_tables]] is therefore **weaker than first
claimed** and is retained only for the context-item row. What
generalises is smaller and more precise: *the engine has no vocabulary
for distinguishing a fallback chain from a rival authority, so both
look identical in the source* — which is why the table's carrier
column must express precedence, not a binary pick (§6).

### 3.2 Placement divergence

`implicit-timezone` lives in the engine's **static**-context struct.
The spec declares it a **dynamic** component (§2.1.2, `dt-timezone`).
Defensible as an implementation choice — it does not vary during
evaluation, and §2.1.2's containment sentence means every static
component is also dynamically available — but it is a divergence the
table must record rather than launder, because the reverse direction
(a dynamic component parked in a static object shared *by pointer*
between sibling environments — see the struct's own immutability
docstring) is where a real aliasing bug would hide.

This is a *placement* question, distinct from the *carrier* question
§3.1 withdrew. The chain there (struct slot → runtime slot → declared
default) is well-formed; what §3.2 observes is that its HEAD is a
spec-dynamic component living in an object the engine shares by
pointer between sibling environments. The chain being sound is what
makes the placement worth recording rather than alarming: nothing is
broken today, and the table should say where the component sits so
that a future writer to that slot cannot reach a sibling silently.

### 3.3 Starvation surface — **UNVERIFIED. DO NOT TRANSCRIBE.**

> **This census has been wrong three times and is now marked
> unverified rather than corrected a fourth.** v1: "9 modelled, ~30
> starved." v2 (after review): 17. v3 (self-correction): 18. The
> sign-off review then found **four more** (rows 19–22 below), one of
> them directly contradicting a "confirmed starved by direct search"
> claim added in v3 — that is, the correction introduced a false
> measurement of its own.
>
> The rows below are individually true — each names a carrier that
> exists. **The TOTAL is not established**, and no row-set assembled
> this way should be treated as complete. Phase 1 must BUILD this
> column by the spec-keyed join (§3.4), with a reader citation per
> row, and must not transcribe the table below as declared truth.
> That is the whole reason [[design_declared_domain_tables]] exists:
> a model that drifts from the code it claims to describe is the
> standing hazard, and here the model drifted three times before
> anything was built on it.

Rows below are evidence, not a census. Each is falsifiable
individually ([[feedback_enumerate_before_quantifying]] — a bare count
promises a set you must have listed, and three attempts have not):

| # | component | carrier |
|---|---|---|
| 1 | statically known namespaces | struct slot → special (chain) |
| 2 | default element/type namespace | special + IR stamp |
| 3a | variable values (dynamic) | `environment-variables` — **FULL** |
| 3b | in-scope variables (static: QName→**type**) | **PARTIAL — name-set only.** The engine's alist carries names and values; the spec's component is a map from name to *static type* (verbatim.txt:125–132). v2 credited this on the evidence of the value alist, conflating two components under one slash. The `coverage` column exists for exactly this and the row was not using it. |
| 4 | context item | environment slot + runtime slot (parallel) |
| 5 | context position | `xpath-runtime-context-position` |
| 6 | context size | `xpath-runtime-context-size` |
| 7 | implicit timezone | struct → runtime → default (chain) |
| 8 | current dateTime | `*current-datetime-pin*` |
| 9 | statically known decimal formats | `*decimal-formats-registry*` |
| 10 | XPath 1.0 compatibility mode | `*xpath-1.0-compat*` + IR stamp |
| 11 | static base URI | `xpath-runtime-xslt-base-uri`, read by `fn:static-base-uri` |
| 12 | named functions | `env-resolve-function`, `xpath-function-item`, `lookup-named-function-as-item` |
| 13 | available documents | `xpath-runtime-document-resolver`, `*uri-resource-overrides*` |
| 14 | available text resources | `*uri-resource-overrides*` (fn:unparsed-text) |
| 15 | available collections | `dispatch-uri-collection` handler registry |
| 16 | environment variables | `fn:environment-variable` → `uiop:getenvp` |
| 17 | default collation | fixed constant — `fn:default-collation` (uri-schemes.lisp:370–374) returns the codepoint collation URI, with a docstring stating the static context carries no override. The weakest credit in this table: a declared constant, not a context read. |
| 18 | default language | fixed constant — `fn:default-language` (context.lisp:1329–1331) returns `"en"`, docstring "implementation-defined" |
| 19 | available URI collections | `fn:uri-collection` (uri-schemes.lisp:446+), same `dispatch-uri-collection` registry as row 15. **v3 asserted this had "no carrier of any kind" — false.** |
| 20 | in-scope schema types | `*in-scope-schema-vocabularies*` (eval.lisp:2474), read by `find-in-scope-schema-type` (2480–2491); bound from `xsl:import-schema` and the QT3 driver's `<schema>`. The pointer sits **verbatim in the qt3-environment-spec docstring this arc read during Phase 0** and was walked past. |
| 21 | default function namespace | **PARTIAL** — `+default-namespace-packages+` (environment.lisp:141–150), whose `(nil . "com.afluentlife.fn")` entry the source comments *"default function namespace"*. Fixed default, no prolog write path. **v2/v3 listed `namespace-packages` as a NON-component** — it partly carries a real one. |
| 22 | statically known collations | **PARTIAL** — `collation:parse-collation-uri`, consulted by `fn:compare` (codepoints.lisp:68). Patchy: several consumers `(declare (ignore collation))`. |
| (—) | copy-namespaces mode | **PARTIAL**: `*copy-namespaces*` is XSLT's boolean, where XQuery's component has two parts (preserve/no-preserve **and** inherit/no-inherit). Half a carrier. |

**Count deliberately omitted.** At least 22 components have some
carrier; four or more are partial; and the boundary between "modelled"
and "starved" is not stable, because it depends on a rule this
document never stated — see below. Only 1 non-component remains
credited to the static-context struct (`max-range-size`).

**An unstated rule the table applies inconsistently.** Row 17 credits
`fn:default-collation`'s hardcoded return as a carrier. But
`fn:collection`'s no-arg branch returns NIL with a docstring declaring
"we don't have one configured", and `fn:uri-collection`'s raises a
*declared* FODC0002 — the same evidence shape, not credited. Either
declared-answer constants count (and default-collection and
default-URI-collection join) or they do not (and rows 17, 18 and 21
leave). **Phase 1 must state the rule before applying it**; the
current table applies it both ways, which is how a census produces two
different answers from one body of evidence.

The claim v3 made about schema-awareness is also withdrawn: row 20
shows the engine is **partially schema-aware**, so "a non-schema-aware
engine has no in-scope schema definitions" was false. Whether element
and attribute declarations ride in the same vocabularies is a separate
measurement nobody has taken.

The starvation surface is still substantial and the argument for
declaring it is unchanged: many absences are *legitimate*, and
absent-by-design is
indistinguishable from absent-by-omission in the code today. But the
first count overstated the gap by roughly 8 components, which would
have made the table's `declared-absent?` column claim absences that
are not absent.

### 3.4 Why the first census was wrong — worth keeping

The error was not arithmetic. It came from **choosing the search
instrument before knowing the shape of the answer**: the census was
built by pattern-matching *names* (`defvar \*…context…\*`,
`defstruct …context…`) rather than by asking, per declared component,
"what reads this at evaluation time?". Name-matching found
`*collation-table*` (not a context carrier) and missed `xpath-runtime`
(the principal one) — because that struct is named for its role in
evaluation, not for the spec concept it holds. Every component the
recount added was reachable from the *function that implements it*
(`fn:static-base-uri`, `fn:environment-variable`, `fn:collection`),
which is the direction the first pass never ran.

The generalisable form, and the reason this arc exists: *a census
keyed on how the code is spelled measures the spelling.* The declared
table has to be keyed on the spec's component list and joined to the
code, never assembled from the code and compared to the spec.

**Demonstrated three times, each time inside the previous fix.** This
is the part worth carrying out of Phase 0:

- **v1 → v2**: name-matching credited `*collation-table*` (spelling
  matched, concept didn't) and missed `xpath-runtime` (concept
  matched, spelling didn't). Both directions, one cause.
- **v2 → v3**: the self-correction found row 18 by reading
  *neighbours* of a function it was already looking at — still not the
  spec-keyed walk.
- **v3 → v4 (this pass)**: the sign-off walk — the only pass that
  actually asked, per spec component, "what function implements this
  and what does it read?" — found four more, including one
  (`fn:uri-collection`) that **v3 had explicitly certified absent by
  "direct search"**. A search for carrier-shaped *names* cannot find a
  carrier that is a *function*, which is precisely what v3's negative
  claim asserted it had ruled out.

The pattern is not "the author was careless." Each pass used a
reasonable instrument and each instrument had a blind spot congruent
with its own key. **The only method that has not yet produced a false
negative is the spec-keyed join**, and it has been run exactly once,
by a reviewer, and is therefore also unconfirmed as exhaustive — its
own author declined to certify it. Phase 1 should run it as the build
step, with a reader citation per row, and expect that to be the first
version worth guarding.

---

## 4. The external input (0d) — QT3 `<environment>`

245 test-set files carry an `<environment>`. Child-element census, and
what `qt3-environment-spec` (test/qt3-driver.lisp:1984) parses:

| child | files | driver parses? |
|---|---|---|
| `source` | 103 | yes |
| `schema` | 40 | yes |
| `param` | 24 | yes |
| `namespace` | 22 | yes |
| `static-base-uri` | **13** | **no** |
| `resource` | 12 | yes |
| `collation` | **12** | **no** |
| `decimal-format` | 3 | yes |
| `collection` | ~5 | **no** |
| `context-item` | **1** | **no** |

`<collection>` was missed by the first census, which searched a
closed list of nine child names — an enumeration that assumed its own
completeness. It appears as `<environment name="collection">
<collection uri="…">` in fn/collection.xml, fn/generate-id.xml,
fn/function-lookup.xml, prod/NamedFunctionRef.xml and
app/UseCaseR31.xml, and is also unparsed. It strengthens §4's point,
but the point had been stated as if the list were complete.

The import-derived input is **roughly two-thirds built**. Four kinds
are unparsed, and they are not arbitrary: `static-base-uri` and
`collation` are the two the translator ALSO drops (§2.2), so those two
components starve on both the program side and the environment side.
Neither half alone would show it; the two enumerations crossed do.

`run-one-qt3-xquery-test` already threads seven channels
(`context-item`, `variables`, `uri-map`, `base-dir`, `namespaces`,
`decimal-formats`, `schemas`) — the shape of a context-passing
interface exists; it is a keyword list rather than a declared object.

---

## 5. Static-error observability — measured, and worse than assumed

The scoping proposed static error codes (XPST0008/0081, XQST0033/0049)
as a probe channel needing no evaluation semantics. Measurement:
**XPST0008 is raised from `EVAL-XPATH-IR` (src/eval/eval.lisp:3464,
3474)** — at evaluation time, in the evaluator, not in any static
analysis pass. The engine has **no static analysis phase for XQuery**.

> Those two line numbers were first cited as 3299/3309, which are the
> stale base's lines — in a document whose header banner promises every
> number is post-switch. The claim survives (the raise is inside
> `EVAL-XPATH-IR` at both commits); the citations did not. An arc that
> opens by catching a stale base still shipped stale line numbers,
> which says the correction has to be applied to the artifact, not
> just noticed in the narrative.

Consequences, stated before Phase 3 can be surprised by them:

1. A "static" error probe is really a dynamic-evaluation probe, so it
   is only reachable when the offending expression is actually
   evaluated. `if (true()) then 1 else $undeclared` must raise
   XPST0008 statically per the spec, and cannot in this engine.
2. That is a **genuine conformance divergence**, not merely a
   probe-design inconvenience, and it is the kind the ledgers exist
   for. It is out of scope to fix here and should be declared, not
   folded in.
3. The probe channel still works for the majority of cases (the corpus
   overwhelmingly puts the offending construct on the evaluated path),
   but Phase 3 must not report "N static-error cells pass" without
   saying which of them are testing static analysis (none) versus
   dynamic detection (all).

---

## 6. Findings, and what they mean for Phase 1

1. **Five algebras, not three** (§1.1). The scoping's estimate was
   wrong in the familiar direction.
2. **Component D — the focus — is outside the accessor model.** 35 of
   39 components are functions of (program text, external input); 4
   are functions of evaluation state.
3. **The boundary question is NOT answered.** §1.1 makes it look
   cheap, and that reading is wrong: the question was whether the
   declared-table pattern extends into *structure-space recursion*,
   and the answer depends on algebra B's fold (in-scope variables over
   FLWOR clause visibility) actually being expressible as a fixed-axis
   accumulation. Nothing in Phase 0 tested that. Classifying B as
   "lexical with shadowing" is a *label*, not a measurement — and the
   kill criterion is written against the measurement. **Phase 2 must
   build the in-scope-variables accessor before anyone treats the
   boundary as settled.**
4. **The target moved, and then moved again.** Phase 1 was scoped as
   "transcribe the spec into a table". The measurement says the more
   valuable half is the *carrier* column: which mechanism holds each
   component, and in what precedence order where several do (§3.1). A
   table without that column would be a spec restatement; with it, it
   is a map of the engine nobody currently has — and each review round
   made that case *stronger*, finding more undeclared carrier
   structure, never less. But §3.3's census cannot be the source:
   Phase 1 must **build** the column by the spec-keyed join, treating
   §3.3's rows as leads to re-verify rather than findings to copy.
5. **The oracle has two different holes, and they need different
   remedies.** `static-base-uri`, `collation`, `collection` and
   `context-item` environments exist in the corpus but are unparsed by
   the driver (§4) — *unarbitrable* until the driver is extended, a
   Phase 3 prerequisite rather than a Phase 3 finding. The
   `boundarySpaceDecl` set is **not** that: its 27 twins exist with
   the declaration silently stripped (§2.2), so it is *poisoned* and
   needs exclusion or a text-parse fallback. Marking both "no corpus
   case" — as the first version did — would have let the poisoned set
   into the band and reported corpus damage as engine failure.

6. **The census instrument mattered more than the census — and this
   is Phase 0's most durable result.** §3.4: a carrier census keyed on
   how the code is *spelled* measures the spelling. Three successive
   passes under-counted (9 → 17/18 → at least 22), each one erring
   *inside the previous fix*, and the third explicitly certified a
   carrier absent that the fourth found in nine lines. Phase 1 must
   key the table on the spec's component list and join to the code —
   never assemble from the code and diff against the spec. **§3.3's
   count is stamped UNVERIFIED for this reason and must not be
   transcribed.**

7. **A census needs a stated rule before it needs a total.** §3.3
   credits a hardcoded `fn:default-collation` return as a carrier
   while not crediting `fn:collection`'s declared "none configured" —
   the same evidence shape, judged both ways, because no rule for
   "does a declared constant count?" was ever written down. That
   single unstated rule moves the total by several components in
   either direction, which is why the total was never the useful
   artifact.

### Recommendation: proceed to Phase 1 — building the carrier column, not copying it

**Sign-off status: §1, §1.1, §2, §3.1, §3.2, §4, §5 and this column
design are reviewed and confirmed. §3.3's census is NOT signed off and
is stamped UNVERIFIED.** Phase 1 proceeds on that basis: its first
build step is the spec-keyed join that produces the carrier column
correctly, treating §3.3 as leads.

Phase 1's build order, revised by what the review cost:

1. **State the counting rule first** (does a declared constant count
   as a carrier?) — §6 finding 7. Without it the census has no
   determinate answer.
2. **Walk the spec's 39 components**, and for each ask *what function
   implements this component, and what does it read?* — recording a
   **reader citation (file:line of the read)** per row. A row without
   one is not a finding.
3. Only then fill `carrier`, `carrier-precedence` and `coverage`.
4. Guard the table against the engine (the guard-29 agreement check) —
   which is what finally makes the census self-correcting instead of
   needing a fourth manual pass.

Build `src/xquery/context-table.lisp` (home confirmed — the XQueryX
translator and the XQuery evaluator are both in `/xquery`, and
`/eval`'s `environment.lisp` is a *consumer*, so the table cannot live
below its own contributors) with columns:

    component · spec-section · algebra(A–E) · XQueryX contributor(s)
      · corpus-count
      · carrier(runtime-slot | struct-slot | special | IR-stamp
                | handler-registry | ambient-OS | fixed-constant | none)
      · carrier-precedence (an ORDERED chain, not a binary pick)
      · coverage(full | partial+what-is-missing | none)
      · declared-absent?(+reason)
      · static-error-codes
      · oracle-status(arbitrable | no-corpus-case | poisoned-corpus
                      | driver-gap)

The enum is wider than first scoped, and every widening came from the
review rather than from the spec: **runtime-slot** (the mechanism the
first census missed entirely), **handler-registry** (fn:collection),
**ambient-OS** (fn:environment-variable → getenvp), **fixed-constant**
(default collation). `carrier-precedence` replaces the first version's
`authoritative-carrier-when-two`, because §3.1 showed the common case
is an `(or …)` fallback chain and a binary "which one wins" cannot
express it. `coverage` exists because `*copy-namespaces*` carries half
a component. `poisoned-corpus` exists because of §2.2.

`declared-absent?` is what converts the genuinely missing components
from an embarrassment into a manifest — and it is the column most
exposed to §3.3's unreliability, since every false "starved" reading
becomes a false declared-absence. It must be filled from the
spec-keyed walk, never from §3.3.

### Kill criteria — status after Phase 0

- *"in-scope-variables not expressible as a fixed-axis fold → stop."*
  **NOT triggered, NOT cleared.** Untested; Phase 2 tests it. See
  finding 3 — do not let §1.1's tidy classification stand in for the
  measurement.
- *"translator too thin AND text IR lacks node identity → re-scope."*
  **Not triggered — measured, not quoted.** `run-one-qt3-xquery-test`'s
  docstring claims the translator's suite "asserts zero unsupported
  productions across all 29,027 files". Re-running the translation over
  the corpus directly rather than trusting the claim
  ([[feedback_contract_claims_are_testable]]): **29,046 files, 29,027
  translated, 0 `xqueryx-unsupported`, 19 other errors — all 19 the
  known zero-byte W3C files** (the same 19 `scaffold-scan` records at
  src/dom/scaffold.lisp:2327), failing as "no document element at byte
  0". The claim holds exactly. The translator supports 110 productions
  against the vocabulary's 196 names, and the 86-name difference costs
  nothing on this corpus.

  Prolog handling is live for 4,562 files. Substrate is sound; no
  fallback to the text-parse path is needed.
