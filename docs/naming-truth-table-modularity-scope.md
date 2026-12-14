# Naming truth table — second cut: the full name architecture across units

<!-- audience: contributor -->

**Status: SCOPED 2026-08-22, not built.** Extends
`test/naming/truth-table.lisp` (first cut, commit 2f2296a: 184 cells,
one stylesheet module, 14 positions) with the axis the spec table
calls **Cross-unit** — `docs/naming-substrate-spec.md` §2, columns
*splice* (include) / *precedence* (import) / *visibility*
(use-package). Same design: every cell PREDICTED from spec sentences,
Saxon arbitrating the prediction, the engine measured last.

## 0. What "the full name architecture" adds to the first cut

The first cut answers: *given one module, does a lexical form in a
position resolve to the right expanded name?* It holds the unit fixed.
The second cut varies the unit, and the questions become:

1. **Which namespace context does a name resolve against when the
   declaration and the reference live in different modules?** The
   spec's answer is "each against its own" — prefixes are
   element-scoped, never inherited across `xsl:include`/`xsl:import`
   — and the first cut could not ask it. This is the `someweirdprefix`
   family (different prefix, same URI ⇒ same component; same prefix,
   different URI ⇒ different components), and the declaring-vs-using
   distinction that `default-mode`, `namespace-alias` and `expose`
   names hit this month.
2. **What does the unit relation do to a homonymous component?**
   Include: splice, same precedence, equal-precedence duplicates are
   errors (XTSE0660 templates / XTSE0770 functions / XTSE0630
   variables / XTSE1210 keys-with-incompatible-attrs, …) *unless a
   higher-precedence declaration legitimises both*. Import:
   post-order precedence, higher wins, the overridden stays reachable
   (`apply-imports`, `next-match`). Use-package: the visibility
   table.
3. **Which names are SETS rather than bindings, and in what order?**
   attribute-sets merge (§10.2, ordered), keys union, `xsl:mode`
   declarations group, output definitions merge by precedence,
   decimal-formats must agree. Order across modules is declaration
   order (include = "inserted textually in place of").
4. **The symbolic identifier.** (kind, expanded QName, arity) — so a
   template `a:x` and a function `a:x#0` never conflict, `a:x#0` and
   `a:x#1` never conflict, and `a:x` vs `b:x` differ only if the
   packages differ.

## 1. Axes

| Axis | Values | Notes |
|---|---|---|
| **U** — unit relation between the REFERENCE site and the DECLARATION | `same` · `include↓` (ref in includer, decl in includee) · `include↑` (decl in includer, ref in includee) · `import↓` · `import↑` · `use-package` × visibility ∈ {public, private, final, abstract} · `use-package+accept` (visibility lowered/raised per the §3.5.3.2 table) · `use-package+override` | The ↑ cases test that a global name is visible stylesheet-wide regardless of which module declares it; `include` vs `import` differ only in precedence. |
| **K** — component kind | template · function(arity 0, 1) · variable · attribute-set · mode · key · accumulator · decimal-format · character-map · output | The seven symbolic-identifier kinds plus the three non-component declarations whose cross-unit rule differs (merge / must-agree). |
| **P** — prefix relation between the two modules | same prefix, same URI · different prefix, same URI · same prefix, **different** URI · prefix bound in the declaring module only | The last one's reference is a static error (XTSE0280 / XPST0081) when used lexically in the other module, and that error is itself a predictable cell. |
| **D** — duplicate shape | none · equal-precedence twin (include) · higher-precedence twin (import) · twin legitimised by a third, higher declaration · `xsl:override` twin | Predicts *which marker binds*, or *which error code*. |
| **L** — lexical form at the reference | the first cut's lexemes minus wildcards: bare · `a:x` · `b:x` · `Q{uri}x` · `Q{}x` | `Q{}` cells inherit mechanism (D) from the first cut until rung 3 closes it — they are listed, not skipped, so the ratchet moves when it does. |

Pruning: visibility values apply only to `use-package`; `D` twins
apply only where the kind is a *binding* (for set-kinds the twin is
the normal case and the prediction is the merged set in declaration
order); arity applies only to functions. Estimated 350–450 cells.

## 2. Predictions — from the spec, independently of the engine

Every prediction is generated from a rule, never written per cell. The
rules are the sentences already quoted in
`memory/narrative/names-as-symbols-2026-08.md` ("Visibility between
stylesheets…"), plus §10.2 (attribute-set merge), §3.12.2 (include as
textual insertion; same module via two paths is legal at two
precedences), §3.12.3 (import precedence, post-order), and the
§3.5.3.2 accept/visibility table.

**Independence requirement.** The engine already transcribes the
§3.5.3.2 table (`accepted-visibility-permitted-p` in
src/xslt/compiler.lisp). The second cut must transcribe it *again*
from the spec text into the table's own prediction code and then
compare the two transcriptions — agreement is evidence, a shared
table is not.

## 3. Probe shape

The first cut's marker probe carries over: each declaration emits a
marker naming its unit and namespace (`P1-A`, `LIB-B`, …); the
reference reports which marker bound. Two additions:

- **Order-sensitive output for set-kinds**: attribute-sets report the
  full ordered attribute list; keys report the expanded names of all
  indexed nodes; modes report the marker of the template that fired
  plus `next-match` fall-through.
- **Error code as a value.** Many cells' correct answer *is* an error
  code (XTSE0660, XTSE0770, XTSE3050 homonymous acceptance, XTSE3060
  override of final, XTSE3080 abstract not overridden, XTSE0180 /
  XTSE0210 circularity, XTSE0280 unbound prefix). The first cut's
  `:error` is too coarse here.

## 4. Harness requirements — measured 2026-08-22

| Need | Ours | Saxon (SaxonC-HE, in-process) |
|---|---|---|
| Multi-module stylesheets (`href`) | `xslt:transform-to-string … :base-uri` / `nav:parse-file-with-base-uri`: write modules to a scratch directory, sibling hrefs | `saxon-xslt:transform-file stylesheet-path source-path` — same scratch directory |
| Error **outcome** (error vs value) | condition signalled; fine | condition signalled; fine |
| Error **code** | **in the message text only** — `xslt-compilation-error` is a simple-condition with no code slot (`"XTSE0660 — more than one template named t…"`); extractable by regex `XT[SD]E\d{4}` / `XP[SD]?T[YE]\d{4}` | **not available from HE.** `saxon-error-code` returns NIL and the message is the generic *"Errors were reported during stylesheet compilation"* for every static error; dynamic errors carry a message (`Key 'nope' has not been defined`) but still no code. SaxonC collapses the compile error list; the CFFI shim does not surface `getErrorCode(i)`. |

Consequences for the build:

- **Remediation worth doing in the engine first (small):** give
  `xslt-compilation-error` / `xslt-error` a `code` slot populated at
  every `xslt-static-error`/`xslt-compile-error` site. The regex works
  today, but a code that is data rather than prose is what the
  conformance drivers want too (`expected-error-codes` in the xslt30
  driver already matches on text).
- **Code arbitration is two-tier.** HE arbitrates *outcomes* for every
  cell (fast, no licence). Cells whose predicted value is a code are
  additionally arbitrated against the **EE subprocess**
  (`tools/saxon-ee-oracle.lisp`, java prints codes on stderr) while
  the EE-EVAL licence lasts (~2026-09-13). After that, either the
  SaxonC shim is extended to expose the error list (a C change in the
  sibling `saxon-xslt` system: `XsltProcessor::getErrorCode(i)`), or
  code cells fall back to prediction-only with the table reporting
  itself unarbitrated for them — never silently.
- **Scratch I/O.** One directory per cell, under the session
  scratchpad, removed after the run; modules are tiny, and file writes
  are not the cost (SaxonC compile per cell is).

## 5. First-cut gaps to fold into the same build (from the review)

Found reviewing the first cut; none changes its results, all narrow
what it covers:

- The **context** axis was two-valued (none / one default) at
  stylesheet scope. CLOSED 2026-08-22 for the computed-name positions:
  explicit `namespace=` (non-empty and empty) contexts added, and the
  probe now flags a prefix carried by a no-namespace node — the
  rung-3 review found exactly that defect (`<a:e/>` with an empty URI)
  sitting behind a correct expanded name. Still to add: the default declared at *instruction* scope;
  `xmlns=` on the stylesheet root (must not touch component names);
  a prefix **rebound** at instruction scope (shadowing); the
  declaring-vs-using element for `default-mode` and
  `[xsl:]xpath-default-namespace` on the element that *uses* a name
  vs the one that *declares* it.
- Positions absent from the first cut that need no schema: the
  SequenceType name test (`. instance of element(t)`, R-E via
  `xpath-default-namespace`); `xsl:strip-space elements=` (name
  tests, R-E); `xsl:namespace-alias` (URI→URI on literal result
  names); `xsl:assert error-code=` / `xsl:catch errors=` (R-0);
  decimal-format and accumulator names (R-0); the B4 runtime
  constructors `xs:QName('a:x')` / `fn:resolve-QName` / `fn:QName`
  (resolved against the *static* context of the call site).
- The `:unbound` LRE cells (`<z:e/>`) test XML well-formedness, not
  resolution; keep them but do not count them as coverage of XTSE0280.
- The ratchet pins *that* a listed cell diverges, not its wrong value.
  A listed cell whose wrong answer *changes* passes silently; if that
  ever matters, pin the value too.

## 6. Relation to the W3C suites (why this is not redundant with them)

Measured 2026-08-22 on the naming-subject XSLT30 sets (pass/fail):
include 9/5, import 28/10, use-package 39/13, expose 35/7, accept
30/20, override 53/50, apply-imports 1/0, si-apply-imports 3/0. Those
failures mix naming with package *semantics* (override targets, xsl:original,
mode declaration properties). The table separates them: a green
second cut says every cross-unit *name* question is right, so what
remains in `override` is override.

## 6a. ORACLE DECIDED 2026-08-22: Saxon **EE** for the modularity cut

David: "SaxonEE oracle for modularity." This settles §4's two-tier
question in EE's favour for this cut, and the reason is that the
modularity axes are exactly where HE stops being an oracle at all:

- **Codes are the answer, not a detail.** A large share of U×D cells
  predict an ERROR CODE (XTSE0660/0770/0630 duplicate at equal
  precedence, XTSE3050 homonymous acceptance, XTSE3060 override of
  final, XTSE3080 abstract not overridden, XTSE0180/0210 include vs
  import circularity, XTSE0280 unbound prefix). Measured: SaxonC-HE
  returns `saxon-error-code` NIL and the single message *"Errors were
  reported during stylesheet compilation"* for every static error, so
  it cannot distinguish XTSE0660 from XTSE3050 — it would arbitrate
  "both are errors", which is not arbitration.
- EE runs as a subprocess (`tools/saxon-ee-oracle.lisp`,
  `transform-file`) and prints the real diagnostics.

Consequences, to build with rather than discover later:

1. **The licence is the schedule.** EE-EVAL expires ~2026-09-13
   (`licenses/saxon-license.lic`, ProductCode=EE-EVAL).
   `ee-available-p` degrades to NIL with no code change. So the
   modularity cut must **record each cell's arbitrated answer as
   DATA** — a checked-in expectations file, written while EE is
   available and thereafter replayed — rather than re-deriving truth
   from a live oracle every run. That inverts the first cut's design
   (which arbitrates live because HE is free and permanent) and is
   the right trade here: the gate must stay green after the licence
   lapses, and an arbitration that silently stops arbitrating is the
   failure mode the first cut's "reported, never skipped" rule exists
   to prevent.
2. **Cost.** EE is a JVM subprocess per invocation, ~1s each; 350–450
   cells is minutes, not milliseconds. So: EE runs in a GENERATOR
   pass (offline, writes the expectations file), and the gate replays
   predictions vs expectations vs ours with no Saxon in the loop.
   That also makes the suite runnable on a machine with no Oxygen.
3. **Two oracles, one table.** Keep HE for the first cut's live
   arbitration (fast, permanent, outcome-level) and use EE only for
   the modularity cells. Where both can answer, they must agree —
   worth one assertion in the generator, since a disagreement is
   either a Saxon version difference or a harness bug, and both are
   worth knowing.
4. **The engine `code` slot is now a prerequisite, not a nicety.** If
   the expectations file records codes, our side must produce codes
   as DATA to compare — regex-scraping our own error prose into a
   checked-in file would bake the prose into the fixture.

## 7. Sequencing

Build after rung 3 of names-as-symbols-2026-08 has rekeyed the
component registries by symbol — the (D) mechanism (Q{} in component
references) and the "keyed as written" second-chance rescan in
`lookup-function-by-expanded-name` are exactly what the `P` axis
would otherwise report as 40-odd identical cells. Build the engine
`code` slot first regardless; it is independent and small.
