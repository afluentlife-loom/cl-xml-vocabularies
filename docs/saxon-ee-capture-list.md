# Saxon-EE oracle capture list — what to ask before 2026-09-13

The EE-EVAL licence behind `tools/saxon-ee-oracle.lisp` (ProductCode
EE-EVAL, issued 2026-08-14) expires around **2026-09-13**. After that
the oracle degrades to unavailable and every schema-aware arbitration
question becomes a human-in-the-loop Oxygen handoff. This document
enumerates the questions worth asking while it is alive, so a capture
session is a mechanical run over a closed list rather than an
open-ended interrogation.

**The discipline: capture-and-freeze.** Answers are recorded
VERBATIM (result document or full stderr diagnostic, plus the
`Using license serial number` banner line proving EE was actually
licensed for that run), in `docs/saxon-ee-answers/`, with the probe
inputs committed beside them. A frozen answer is citable both ways
(probe → answer, disagreement → probe) per the spec-prose-extraction
discipline. Nothing here is an implementation commitment — arcs 8/9
consume these answers when authorized.

**Sources.** narrative/schema-aware-2026-08.md open items (7)–(11)
and its standing residue; the castable-006 diagnosis (2 of 18
sub-cases, constructor return shape); backlog_static_typing_feature's
context-item/PSVI questions. The arc's close-out instruction:
"arbitration corners in arcs 7–8 … should be run against it WHILE IT
IS ALIVE and the verdicts recorded."

**Explicitly out of scope: the Static Typing Feature (§4.1).**
Measured during static-typing-scope (docs/static-typing-scope.md §5):
Saxon-EE returns VALUES for all nine staticTyping kill-floor cases —
it implements the MAY clause, not the feature. It is not an oracle
for static inference and no capture changes that.

---

## Part A — batch corpus capture (mechanical, ~245 runs)

Run each corpus case through `saxon-ee-oracle:transform-file` with
the case's own catalogue inputs (`-val:lax` where the case imports a
schema, NIL otherwise — the tool's documented convention), recording
output-or-error verbatim, keyed by case name. No judgment during
capture; the value is that arcs 7–8 can consult the oracle AFTER it
is gone.

| id | input set | size | serves |
|----|-----------|-----:|--------|
| A1 | XSLT30TS `attr/as` | 92 | item (8) typed `as=` (XTTE0505/0570 refinement) |
| A2 | XSLT30TS `attr/match` | 103 | item (8) typed match patterns — the arc named "attr/match disagreements" as THE arbitration corner |
| A3 | XSLT30TS `fn/id` + `fn/idref` | 41 | item (8) schema-declared xs:ID/IDREF |
| A4 | item (10)'s named cases: import-schema-166, import-schema-168, validation-147, validation-0004 + gedSchema walker refusals, the xsi:type derivation-validity cases, input-type-annotations/XTSE0265 cases | ~9 | item (10) backlog tail |
| A5 | castable-005 / castable-006 full stylesheets (all 18 sub-cases of -006, both current failures included) | 2 | 6a residue / item (9) |

**Deliberately NOT batch-captured:** QT3 sets outside
`*QT3-IMPLEMENTED-SETS*` with schema dependencies — unbounded cost,
no arc currently pointed at them. If arc 7's full survey is
authorized before expiry, its RED buckets become an A6 addendum;
otherwise the loss is accepted and logged here.

## Part B — targeted synthetic probes (7 families, ~40 probes)

Each probe is a SELF-CONTAINED stylesheet: inline `xs:schema` in an
`xsl:import-schema`, entry `-it:main`, no source document, output a
small report element whose attributes answer the question (values,
instance-of ladder results, or the error code Saxon raises). Where
our engine already answers, the probe row records OUR answer too, so
disagreement is visible at capture time, not at consumption time.

### B1 — union cast retagging (6a residue; the rule cast-to-schema-type needs)

The scoped rule: "casting to a union with a non-string atomic source
= if the source type IS a member type or derives from one, retag;
else try members in order." Never arbitrated.

| probe | expression shape | record |
|-------|------------------|--------|
| B1.1 | `xs:date` value cast to union(xs:date, xs:dateTime) | succeeds? result `instance of` each member |
| B1.2 | `xs:integer` value cast to union(xs:string, xs:decimal) — source derives from a member's base, is not a member | which member tags? or error code |
| B1.3 | `xs:double` value cast to union(xs:integer, xs:string) — member-order trial required | first-accepting member? error? |
| B1.4 | value already carrying a USER atomic type cast to a union containing that type | identity preserved or re-derived? |
| B1.5 | each of B1.1–B1.4 as `castable as` | boolean (must mirror the cast, per the handler-wrap rule) |

### B2 — list-type constructor return shape (castable-006's mechanism)

Diagnosed: our `s:intListType1("1 2 3")` returns the lexical STRING
(1 item); spec reading says a SEQUENCE of 3 atomics. The fix is
scoped but the reading was never oracle-confirmed.

| probe | expression | record |
|-------|-----------|--------|
| B2.1 | `count(s:intListType1("1 2 3"))` | 3 expected under our reading |
| B2.2 | `s:intListType1("1 2 3") instance of xs:integer*` | true expected |
| B2.3 | `s:intListType1("1 2 3") castable as s:intListType1` | FALSE expected (the two failing sub-cases) |
| B2.4 | `data(s:intListType1("1 2 3"))` item types | per-item annotation: xs:integer or the list's item type? |

### B3 — atomic user-type identity in the value space (item (9), LARGE, blocked on type-unification)

The import-schema-166 "true * true" cluster and every
`instance of hat:hatsize` on a cast-produced value. These answers
are the SPEC INPUT to the type-unification design cycle.

| probe | expression | record |
|-------|-----------|--------|
| B3.1 | `hat:hatsize(7) instance of hat:hatsize` | true expected |
| B3.2 | `hat:hatsize(7) instance of xs:integer` | true expected (derivation) |
| B3.3 | `(hat:hatsize(7) + 1) instance of hat:hatsize` | false expected — arithmetic result type per B.2 is the base primitive; confirm |
| B3.4 | `hat:hatsize(7) eq 7` | true expected |
| B3.5 | `data($validated-elem-of-type-hatsize) instance of hat:hatsize` | annotation identity from VALIDATION vs from the constructor — must agree |
| B3.6 | user type derived from user type (two-step chain): instance-of at each level | base-chain walk |

### B4 — PSVI type annotations (static-typing synergy; context-item narrowing input)

What annotation a validated node actually carries — the answers the
`:context-item`/`:path` static-inference rows would consume, and the
6b/6d ground truth beyond the corpus cases already passing.

| probe | setup | record |
|-------|-------|--------|
| B4.1 | strict-validated element with simple xs:integer content | `. instance of element(*, xs:integer)`; `data(.) instance of xs:integer` |
| B4.2 | element with UNION type, instance lexically matching one member | annotation = the MEMBER that validated (spec) or the union type? both instance-of checks |
| B4.3 | schema attribute DEFAULT under strict validation | does the defaulted attribute exist post-validation? its annotation? |
| B4.4 | nilled element (`xsi:nil="true"`, nillable decl) | `nilled(.)`; `data(.)` empty; `instance of element(t, tType?)` vs without `?` |
| B4.5 | list-typed ATTRIBUTE | `count(data(@a))`; per-item annotation |
| B4.6 | lax validation, no matching declaration | annotation xs:untyped / xs:untypedAtomic confirmed |
| B4.7 | xsi:type naming a DERIVED type | annotation = derived type; `instance of element(*, baseType)` still true |

### B5 — typed patterns, substitution groups, prefixed Names (item (8) + standing residue)

The residue: our kind-test Name half matches LOCAL NAME ONLY —
`element(t:test, …)` never resolves `t:` against the static context.
And subst-group matching in patterns is unbuilt.

| probe | question | record |
|-------|----------|--------|
| B5.1 | `match="element(t:test, t:testType)"` with two namespaces both binding local `test` | does the WRONG-namespace element match? (our bug would say yes) |
| B5.2 | `schema-element(t:head)` in a MATCH PATTERN against a substitution-group member of `t:head` | matches expected |
| B5.3 | `$member-elem instance of schema-element(t:head)` (instance-of, not pattern) | same answer both doors — the census discipline's question |
| B5.4 | `element(t:test, t:baseType)` against an xsi:type-derived instance | matches (derivation-ok) expected |
| B5.5 | `element(t:test, t:derivedType)` against the base-typed instance | must NOT match |
| B5.6 | `fn:id()` over a document whose IDs are SCHEMA-declared xs:ID (no DTD), validated | finds them? and unvalidated: does not? |

### B6 — typed `as=` error codes (item (8) refinement)

The corpus asserts codes; where OUR reading of which code
(XTTE0505 vs 0570 vs 0780) differs mid-arc, these clean probes
disambiguate without corpus noise.

| probe | setup | record |
|-------|-------|--------|
| B6.1 | `xsl:variable as="element(t:test, t:testType)"` bound to an UNVALIDATED element | error code verbatim |
| B6.2 | same, bound to a validated element of the WRONG type | code |
| B6.3 | `xsl:function` with `as=` returning a non-conforming value | code |
| B6.4 | template param `as=` mismatch on apply-templates | code |

### B7 — XQuery schema-awareness decision inputs (item (11))

Item 11 is a DECISION not an arc; these captures inform it. Requires
the oracle's missing `query` entry point (`net.sf.saxon.Query` — a
small extension to saxon-ee-oracle.lisp, same classpath/licence).

| probe | query shape | record |
|-------|-------------|--------|
| B7.1 | prolog `import schema` + typed `instance of` over validated doc | works under the same licence? answers |
| B7.2 | `validate strict { <constructed/> }` | annotation of the result |
| B7.3 | `validate lax` over a doc with partial declarations | mixed annotations |
| B7.4 | one representative QT3 schemaImport case verbatim | output |

---

## Tooling prerequisites — BUILT 2026-09-01, and Part B is CAPTURED

1. **`query` entry point** — DONE: `saxon-ee-oracle:query`/`query-file`
   (net.sf.saxon.Query, same classpath/licence). `transform-file` also
   now accepts a NIL source for `-it:` entry points.
2. **Banner capture** — DONE: every run passes `-t`; `banner-line` is
   returned as a third value from both entry points; the runner
   records a bannerless run as `unlicensed`, never as an answer.
3. **Probes** — built as STATIC files under `tools/saxon-ee-probes/`
   (13 probe files + 2 schemas) rather than a generator: reviewable
   and diffable, the rows above are their spec. Runner:
   `tools/saxon-ee-probes.lisp` (`saxon-ee-probes:run-all`), which
   refuses outright on a dead oracle.

**Part B answers are FROZEN under `docs/saxon-ee-answers/`** (verifying
the tooling was the capture): 13/13 licensed runs, banner in every
file. Notable verdicts: B2 confirms the castable-006 reading wholesale
(constructor yields 3 atomics; castable-back FALSE); B1.2 — "derives
from a member" retags by KEEPING the source type (xs:integer survives);
B1.3 — member-order trial CONVERTS (double 1.5 → xs:integer 1); B3.5 —
validation identity agrees with constructor identity; B4.2 — union
annotation is the UNION on the element, the MEMBER on the value; B6 —
XTTE0570 / XTTE0570 / XTTE0780 / XTTE0590; B7 — XQuery schema-awareness
mirrors the XSLT answers exactly. One Saxon 12.3 quirk logged in
b7-1's comment: an ElementTest inside a direct-constructor attribute
value template raises a spurious XPST0003 naming the saxon.sf.net
namespace — let-bind the test instead.

## Part A — CAPTURED 2026-09-01 (whole sets, a superset of A1–A5)

`tools/saxon-ee-part-a.lisp` (`saxon-ee-part-a:capture-all`, idempotent
`:resume`) over the six FULL sets — 822 answers frozen under
`docs/saxon-ee-answers/part-a/<set>/`, every one banner-verified, zero
unlicensed runs. FINAL after three by-cause re-captures:

| set | answers | ok | error | note |
|-----|--------:|---:|------:|------|
| as | 204 | 200 | 4 | all 4 corpus-expected |
| match | 294 | 279 | 15 | all 15 corpus-expected |
| id | 43 | 42 | 0 | 1 skip: id-043's `select=` source shape, documented in its answer file |
| validation | 67 | 52 | 15 | all 15 corpus-expected |
| import-schema | 205 | 121 | 84 | 83 corpus-expected + import-schema-202, a CORPUS DEFECT: its stylesheet imports `lc-simple.xsd`, absent from the suite — unrunnable by any processor as shipped |
| castable | 9 | 9 | 0 | incl. castable-006: `<out/>`, arbitrating our 2 residual sub-cases |

STATUS: error is a CAPTURED VERDICT (Saxon's verbatim diagnostic —
those cases expect errors). Cross-tab against each case's `<result>`
confirms zero unexplained errors remain.

Harness artifacts caught by the uniform-answer tell during capture,
each repaired by CAUSE (delete + re-capture), never by symptom:
(1) inline `<content>` sources read as "no source" — 486 wrong
invocations, including plausible "ok"s; (2) iso-8859-1 output
(validation-147's family, named by item 10 above) killed the UTF-8
result read — latin-1 fallback added to the oracle; (3) environment
`<schema role="stylesheet-import">` declarations ignored — 225
re-captured with `-xsd`, whose separator on this Oxygen-patched build
is COLON, not the documented semicolon (";" and " " parse as one
filename; a repeated -xsd is refused). Note for any future Oxygen-GUI
run: `-outval` must stay OFF for capture — 117 of the 118 errors are
answers the corpus asserts, and recovery would suppress exactly those.

Hard deadline stands ~2026-09-13 only for questions NOT in this freeze.
