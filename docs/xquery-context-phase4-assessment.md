# XQuery environment layer — Phase 4 assessment and go/no-go

**Arc:** xquery-environment-layer. Phases 0–3 merged to main at
`0de1de0`; gate on the merge commit GREEN 225,276/0/2,667.
**This phase:** assessment only. No engine change.
**Measured:** 2026-08-26, against the merged tree.

---

## 1. Success criteria, answered

The scoping declared three. All three are now answered by measurement
rather than by assertion — which is itself the arc's recurring theme,
since every one of them was at some point asserted before it was true.

### 1.1 "Three accessors pass their cells; falsification shows every cell set live"

**MET.** All three context suites run clean at the merged state
(26 + 31 + 19), and every accessor is falsifiable in both directions.
Eleven deliberate mutations, all caught, clean baseline before and
after:

| accessor | mutation | failures raised |
|---|---|---|
| variables | binding-expression exclusion removed | 9 |
| variables | clause exports removed (the synthesized half) | 12 |
| variables | a binder row deleted (catchClause) | 1 |
| variables | **made fully permissive** | 14 |
| namespaces | constructor xmlns as a DIRECT child (the shipped bug) | 1 |
| namespaces | schemaImport/moduleImport dropped as sites | 2 |
| namespaces | predeclared namespaces removed | 2 |
| namespaces | **constructor xmlns leaks module-wide** | 2 |
| boundary-space | always answers `:default` | 2 |
| boundary-space | always answers `:preserve` | 2 |
| the table | in-scope-variables reclassified `:lexical` | 2 |

The two rows in bold are the permissive direction — the one both
corpus differentials are structurally blind to. They are caught only
because Phase 3 built for them deliberately
([[feedback_one_sided_oracle]]).

### 1.2 "≥1 genuine starvation finding"

**MET, and the count is the story.** Not one finding but a sequence,
each found by a different instrument, and several found only *after*
the previous instrument had declared the area clean:

- `catchClause` binds seven implicit `err:*` variables with no
  `varName` child — invisible to a name-keyed enumeration (167 files).
- typeswitch spells its binding `<variableBinding>` as element text:
  **132 case + 25 default occurrences, ZERO `varName`** — both table
  rows matched nothing.
- `countClause` spells its *binding* as a `<varRef>`, so the binding
  was being counted as an unresolved *reference* (24 files).
- `%element-constructor-namespaces` searched the wrong parent element
  and returned nothing for **719 occurrences** — the whole lexical
  half of an accessor, dead, through a build, a falsification round
  and a full adversarial review.
- `order by … empty greatest` is documented in the AST, emitted by
  nobody, read by nobody, and hardcoded the opposite way
  (task_45413ec7).
- The engine has **no static analysis phase for XQuery**: XPST0008 is
  raised from `EVAL-XPATH-IR`, so a spec-mandated static error cannot
  be raised statically. Pinned as a declared divergence.

### 1.3 "The boundary claim answered either way"

**MET — and this was the kill criterion.** In-scope-variables IS
expressible as a fixed-axis fold, so the declared-domain-table pattern
DOES extend from value-space into structure-space. The qualification is
the actual result:

- It needs **two** attributes, not one: an INHERITED one passed down
  and a SYNTHESIZED one passed up. "Ancestors and preceding siblings"
  understates it, because what a preceding sibling contributes is
  computed from that sibling's own descendants. The grammar is
  **L-attributed**, hence one-pass *expressible*; the shipped
  implementation is O(n·d) and says so.
- In-scope-variables is a **HYBRID**, not lexical — a module-wide
  prolog set unioned with a lexical fold — and the same criterion
  moved two sibling rows.

**Kill criterion 1: NOT triggered.**

---

## 2. What extending would actually cost

Costed by querying the declared table itself, which is what it is for.

**Only 15 of 39 components are tree-derivable** (`:prolog`,
`:lexical`, `:hybrid`); `:fixed` 13, `:import` 7 and `:focus` 4 are
outside a TREE-ONLY accessor by construction.

> **Review correction (Fable).** The first version called 38% "the
> idea's ceiling… a property of the spec". That conflates the tree-only
> accessor with the arc's own declared model, whose signature has been
> **(environment document, tree, node)** since the original scoping —
> "both inputs trees". Under the declared signature the 7 `:import`
> rows and the environment-supplied `:fixed` rows (available
> documents/collections/resources, decimal formats, collations, static
> base URI — the QT3 `<environment>` children the driver already
> parses 6 of 10 of) are IN model. 38% is the ceiling of the
> *tree-only* reading; the model's reach is substantially higher. The
> HOLD verdict is unaffected, because every component the second input
> adds is a LOOKUP in that document — the same triviality argument —
> but the reason had to be corrected before it hardened into a fact
> about the spec that the spec does not state. Only `:focus` (4) is
> out of the model absolutely.

Three are built. The remaining twelve:

| component | algebra | coverage | oracle |
|---|---|---|---|
| xpath-1.0-compatibility-mode | prolog | **full** | none |
| default-element-type-namespace | hybrid | **full** | arbitrable |
| default-function-namespace | prolog | partial | none |
| context-item-static-type | lexical | partial | none |
| statically-known-collations | prolog | partial | none |
| default-collation | prolog | constant | driver-gap |
| construction-mode | prolog | none | none |
| ordering-mode | prolog | constant | none |
| default-order-for-empty-sequences | prolog | none | none |
| copy-namespaces-mode | prolog | partial | none |
| static-base-uri | prolog | partial | driver-gap |
| statically-known-decimal-formats | prolog | partial | arbitrable |

Three facts decide the recommendation:

1. **Ten of the twelve are `:prolog`** — which the table itself defines
   as *one declaration site, module-wide, no composition*. An accessor
   for one of those is `(el prolog "someDecl")`: three lines with
   nothing to get wrong. There is no algebra to discover, no fold, no
   exclusion rule. The two with real structure are one `:lexical` and
   one `:hybrid` — and the `:hybrid` one is already `:full`.
2. Two are already at `:full` coverage — and the honest reason not to
   build them now is **consumer absence**, nothing else.

   > **Review correction (Fable).** The first version argued an
   > accessor there "duplicates a working carrier — the eight-sites
   > disease". That INVERTS the arc's thesis: the accessors
   > deliberately consult no engine carrier precisely so they can be
   > the specification the engine is checked AGAINST
   > (context-accessors.lisp's own header). A `:full` carrier is where
   > an agreement check is cheapest and most meaningful, not where it
   > is redundant. The eight-sites disease is two implementations both
   > CONSULTED by production code; an accessor is consulted by tests.
3. **Eight of the twelve have no corpus-arbitration channel**, so hand
   cells would carry their entire evidential load.

   > **Review correction (Fable).** The first version said "an accessor
   > that cannot be arbitrated is an unfalsifiable artifact" — refuted
   > by this assessment's OWN falsification table three sections up:
   > boundary-space has ZERO corpus occurrences and was falsified 2/2
   > through hand cells with a serialiser-confirmed content model. No
   > corpus oracle means the cells carry the whole load; it does not
   > mean unfalsifiable. What the namespaces bug demonstrated was the
   > cost of an accessor with NO probes of any kind, which is a
   > different (and avoidable) condition.

**The value was concentrated in the components with composition, and
there were three. Phase 2 built all three.** That — plus consumer
absence and the triviality of every remaining row under either input —
is the whole case for HOLD, and it stands without the two corrected
arguments above.

---

## 3. Recommendation: HOLD. Do not extend by building more accessors.

Extending means twelve more accessors of which ten are trivial
lookups, two duplicate working carriers, and eight cannot be checked.
That is effort spent to lower the average quality of the artifact.

**Keep and maintain** (they are cheap and they have already earned it):

- `src/xquery/context-table.lisp` + its guard. The guard caught its own
  author three times before any reviewer read it, caught a merge-time
  citation hazard, and is what makes the table a map rather than a
  claim.
- The two corpus differentials and the permissive matrix. They cost
  ~11 s of gate time and they are load-bearing: the differentials found
  four wrong binder rows, and the matrix is the only thing that can see
  a permissive leak.

**Do NOT build** the ten prolog lookups. If a specific one is ever
needed by a consumer, build that one, with its oracle, at that time —
the table already says exactly what it would take.

### The two directions that ARE worth taking

Both were raised during the arc and neither is "more components":

1. **The compiler as consumer.** The table declares 8 components
   `:none` and 11 `:partial`. Nothing currently checks that the XQuery
   compiler's behaviour matches those declarations — Phase 3's
   agreement check does this for *variables only*. Generalising it is
   the natural next instrument, and it is the thing that would make the
   table govern rather than describe.
2. **David's `xsl:key` question — accessors expressed AS XSLT over the
   XQueryX tree.** XQueryX is XML and this engine has XSLT, so the
   accessor could be a stylesheet in the same vocabulary as its
   subject, rather than Lisp walking a DOM. That is a genuinely
   different artifact, not a bigger one, and it is much closer to the
   "testable compiler environment layer" the arc was opened to explore.

### What this arc is worth independently of the layer

The instruments were the smaller half of the value. The larger half is
a set of measured lessons that generalise past XQuery entirely, now
carried in the auto-memory: *a search for carrier-shaped NAMES cannot
find a carrier that is a FUNCTION*; *a census needs a stated RULE
before a total*; *an obligation with one direction checked is not
discharged*; *a label reads as a measurement once written down*; and
the one this arc paid the most for —

> **The direction an oracle cannot see is the direction in which a
> defect is rewarded.**

---

## 4. Residue, chipped rather than absorbed

- `task_45413ec7` — `order by … empty greatest` ignored end to end.
- `task_b8bd5d43` — recover the ~14% XSLT variable-path regression,
  then lower the re-based ratchet ceiling again.
- `task_c284669e` — the perf-ratchet work (landed; chip superseded).
- Driver gaps: QT3 `<environment>`'s `static-base-uri`, `collation`,
  `collection` and `context-item` children are unparsed, so four
  components cannot be arbitrated until the driver is extended.
- `prod-BoundarySpaceDecl`'s 27 twins are **poisoned** (the W3C
  converter stripped the declaration); the set must be excluded or
  text-parsed, not merely marked no-corpus-case.
