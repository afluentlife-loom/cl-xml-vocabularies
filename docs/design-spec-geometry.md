# The spec geometry: a concept-and-rule graph over the tracked specifications

<!-- audience: contributor -->

**Status:** this is a design only (internal record of 2026-12-07, decision of 2026-12-07). Nothing in it is
built yet. The evidence for every claim is in the record
`internal record of 2026-12-07` and in its files under
`internal record docs/investigations/plan-0859/`. The report written for David is
`internal record of 2026-12-07/REPORT.md`.

## The question, and why the answer is "not yet, and here is the shape"

David asked whether we are building a structure that mirrors the "geometry"
behind the specifications. The specifications are not fully coherent, because
many hands wrote them.

**What we have today records the specifications one document, or one quote, at
a time:**

- `spec-queries` answers per document and per anchor.
- `data/spec-links.sexp` holds verified quotes.
- `data/spec-test-edges/` links error codes to test sets.
- `data/conformance-catalogue/` holds the cases we answer from the text.
- The 65 declared rules (`src/eval/spec-rules.lisp`) and the 18 census targets
  (`docs/census-targets/`) group sentences for the engine.
- The register's reference-level rows record our readings where the text is
  silent.
- The codebase ontology (`docs/ontology/`) is the nearest thing to a graph:
  `specs.ttl` has `:Spec`, `:SpecSection` and `:Quote`, and `anchors.ttl` has
  `:SpecAnchor` with `:crossReferences` — but for **one** specification, SPARQL
  1.1 Query.

**Nothing records the relations *between* concepts and rules across the
specifications.** S1 measured what that leaves out:

- 75 terms are defined in more than one of the seven 4.0 documents (outside
  the XPath/XQuery pair, which share one source). **55** of them are defined in
  different words, and **54** keep the same `dt-` id while changing the text.
- *Context position* is "the position of the context **value** within the
  series of **values**" in XPath 4.0. In XSLT 4.0 it is "the position of the
  context **item** within the sequence of **items**".
- XSLT 4.0's *collation* definition still says "Facilities in XSLT 3.0 and
  XPath 3.0".
- XSLT 4.0 references three error codes that no tracked copy defines:
  XTDC0016, XTDE0770 and XTTY0570.

This design **joins** the existing pieces. It replaces none of them.

## 1. Nodes and edges

### Nodes

Every node is addressed the way spec-links addresses a quote: by the spec key,
the copy's digest, an XPath into the copy, and a hash of the text. A node is
therefore held against the tracked copy, and it goes stale *by name* when the
copy moves.

| Node | What it is | How it is found | Measured (S1) |
|---|---|---|---|
| **Term** | One definition in one document: `a[@id]` holding the opening `span.definition` "[Definition: ", whose text runs to the closing "]". Keyed by its title. | Read from the markup. | xslt-40: 222; xpath-40: 210. The seven 4.0 copies hold 926. |
| **Rule** | **One normative sentence at one anchor**, the unit a spec-links row already is. | Read when it defines an error. By hand or by census otherwise. | xslt-40 has 240 error-defining sentences. |
| **Error code** | A code and its defining sentence (which is also a Rule). | Read: `a[@id^='err-']` holding `span.error` (XSLT). XPath, XQuery and F&O define theirs in an appendix. | xslt-40: 240 codes; 544 markers. |
| **Section** | `div.divN`, whose id sits on the empty `a` that opens its heading. | Read. | xslt-40: 409; xpath-40: 247. |
| **Grouping** | A *declared rule* (a set of Rule nodes, plus the choice and the function the engine calls), or a *census target* (a set of Rule nodes behind one judgment). | Pointed to, not moved: they stay where they are. | 65 declared rules (95 quotes). 18 census targets (47 blockquoted quotes). They **share 2 sentences**. |
| **Reading** | A register row of kind reference-level: our reading where the text is silent or uneven. | By hand: the row is the authority, and the graph points to it. | 114 reference-level rows. Row 1589 is the worked example. |

**Reconciling "rule".** A declared rule and a census target are both
*groupings* of sentences, made by two different arcs for two purposes. The
declared rules are the choices the engine makes and the sentences it calls. The
census targets are judgments with many doors. Neither is the atom.

The atom is the sentence at its anchor, the thing spec-links already verifies:
87 of the declared rules' 95 quotes have a row there, and the other 8 differ
only by a spacing artefact. Making the sentence the node means both groupings
hang off the same atoms, and their 2-sentence overlap becomes visible.

The **20 "unlocated"** declared rules are choices with no single code site. In
the graph they are ordinary Rule nodes with a Grouping and no `implemented-by`
edge: nothing is lost.

The **6 "outside declared options"** rules each state their choice in their own
`:ours` and `:notes` in `src/eval/spec-rules.lisp`. None is declared elsewhere.
Each of them names an edge the graph needs:

- **refines**: five pick a concrete value inside an option set the rule wrote as
  one open placeholder, such as `:some-language-and-calendar-set` →
  `:english-gregorian-only`.
- **depends-on**: `FO30-D-DECIMAL-ROUNDING-OR-ERROR` is `:neither-arises`,
  because `FO30-D-DECIMAL-PRECISION`'s `:unbounded` empties its antecedent.
- **cross-spec default**: `FO30-D-UNNAMED-DECIMAL-FORMAT` fills F&O's open
  choice with XSLT's `xsl:decimal-format` defaults.

### Edges

| Edge | From → to | Read or hand | Records |
|---|---|---|---|
| `defines` | Section → Term | read | — |
| `uses` | Rule or Term → Term | read, **derived on demand, not stored** | local `a.termref`. Across documents: a **plain link** to the other document's URL. Seven URL shapes map the family. |
| `same-name` | Term ↔ Term in another document | read (title folded) | `identical` / `by-reference` ("The term X is defined in [XDM 4.0]") / `own-words` |
| `edition` | 3.1 node ↔ 4.0 node | read for Terms and error codes (same id); hand for Rules | `same` / `changed` / `new` / `removed` |
| `refines` | Rule → Rule, or a choice → an option set | hand | the quote of each end |
| `excepts` | Rule → Rule | hand, *nominated* by cue phrases | the quote of each end |
| `defaults` | Rule → Rule (also across specifications) | hand | which document supplies the default |
| `depends-on` | choice → choice | hand | the antecedent emptied |
| `conflicts-with` | Rule ↔ Rule | hand | **the tie rule**: error code / `use-last` / "unless a nearer layer hides both" |
| `occludes` | a layering: (component, **property**) → ordered layers | hand, from the table in §2 | **axis** (import precedence, priority, declaration order, package-use, nesting, list position), **coverage** (whole by name / whole by arity range / per property), **tie rule**, **look-through** (`xsl:next-match`, `xsl:apply-imports` over the import *tree*, `xsl:original`, or none) |
| `sibling-of` | Rule ↔ Rule in one **family** | hand-declared family; members found by query | the family's qualifier columns (see §3) |
| `fills` | Reading → the node(s) whose gap it fills | hand (the register row names the nodes) | the register row number |
| `implemented-by`, `tested-by`, `answered-by` | Rule or error code → function / test set / catalogue case | derived from `spec-rules.lisp`, `spec-test-edges`, the conformance catalogue | — |

**Every edge records** the spec key and edition (3.1 or 4.0), and the anchor of
each end (key, digest, XPath, hash). Its provenance is one of `read`, `hand`,
`census` or `register`. A hand edge also carries the quote or quotes it rests
on.

### What the markup gives, and what it does not

The read part is clean *within* a document:

- 1 of 3,976 local term references in xslt-40 is dangling (an empty `href`),
  and 0 of 1,562 in xpath-40.
- No id is defined twice in either copy.

Across documents, 99.7% of xslt-40's 886 links into the tracked 4.0 copies
resolve, and 100% of xpath-40's 377. The three misses are an empty fragment
and two grammar productions.

**Two markup facts a reader must not get wrong:**

- A definition is not "a `dt-` id". XPath 4.0 has 22 definitions on other ids,
  among them *must*, *may* and the eleven `id-static-decimal-format-*`
  properties. A reader keyed on the prefix loses them.
- Four definitions open a bracket and never close it.

`refines`, `excepts`, `defaults` and `conflicts-with` have **no markup at
all**. A cue-phrase scan over xslt-40 nominates 858 sentences. Read by hand,
**7 of a seeded 20** are an edge between two distinct rules. So the cue scan is
a reading list, not an edge reader. The hand part is a reading job of a few
hundred edges for XSLT.

## 2. David's occlusion lens: where it fits and where it stops

The lens was tested against 18 layering cases in the specifications
(`internal record of 2026-12-07/s2-occlusion.md`, each case anchored to a verbatim sentence). A case
*fits* when it has three things:

- a **depth** that totally orders the layers,
- **whole occlusion**, and
- a named **look-through**, or a stated absence of one.

**9 cases fit cleanly:**

- template rules;
- `xsl:next-match`;
- named components by import precedence: variables, named templates,
  functions and accumulators;
- namespace aliases;
- `xsl:strip-space` / `xsl:preserve-space`;
- character maps;
- the static-context defaults (implementation < host language < prolog);
- nested standard attributes;
- variable shadowing.

**2 cases fit, with limits the metaphor does not predict:**

- **`xsl:apply-imports`.** Its look-through follows the import **tree**, which
  the precedence order flattens away.
- **`xsl:override`.** It lies on a second axis, the package graph: XTSE3055
  says "regardless of import precedence". It also **rebinds the references of
  the layer behind it**: "the hidden component's references are bound to the
  overriding components". In a picture, the foreground cannot change the
  background. Here it does.

**7 cases stop:**

- **Four merge property by property:** attribute sets, `xsl:output`, decimal
  formats and mode declarations.
- **One is a union:** `xsl:key`.
- **One is a mask:** `xsl:expose` / `xsl:accept` visibility. Register row 1589
  lives here.
- **One is a repair:** namespace fixup.

**What the design takes from this:**

- **The analogue is the CSS cascade, and it cascades per property.** CSS
  decides by origin, then specificity, then order of appearance. In XSLT, origin
  is import precedence, specificity is priority (a pattern's *default* priority
  is computed from its shape, as CSS specificity is computed from a selector),
  and order is declaration order.

  The four "merges" are occlusion applied one attribute at a time. So the
  graph keys a layering by **(component, property)**, not by declaration.
  Template rules are the case where the whole rule is the property.
- **Equal depth ("z-fighting") is a first-class idea.** Seven cases name what
  happens at a tie:
  - an error;
  - `on-multiple-match="use-last"`, which is painter's order;
  - "not an error if a nearer layer hides both".

  The tie rule is therefore an attribute of the `occludes` edge. It is also
  where the specifications vary.
- **The specification names occlusion itself.** XSLT 4.0 defines *eclipsed*:
  a function is eclipsed when a higher-precedence function with the same name
  covers **the totality** of its arity range. Ranges that overlap only in part
  are an error. This is partial occlusion, decided. Hence the **coverage**
  attribute.
- **A list is enough when** there is one axis, the order is total, and a tie is
  an error or last-wins. Nested scope is a list per path. **A list is not
  enough** in three situations:
  - the look-through follows a tree (`xsl:apply-imports`);
  - there are two axes (`xsl:override` × import precedence);
  - a layer rebinds the references of the layer behind it.
- **Where the metaphor must not go.** Masks, unions and repairs have no depth.
  To call a visibility rule "an object in front" would invent an order the text
  does not have.

## 3. The asymmetry finder

**What it is:** a query over **families**, which are rules of one repeated
shape, laid out qualifier by qualifier. It also has two helpers:

- an **alignment finder**, which pairs error sentences whose words line up and
  prints the words that differ;
- an **exclusion finder**, which finds two sentences in one section that both
  say an element does *not* apply, in two vocabularies ("never matches" against
  "unaffected"), where an error is triggered by one of the two words.

The prototype is `internal record of 2026-12-07/instruments/asymmetry.py`, read-only. Every hit is a
**candidate**: the text may differ on purpose.

**What it found** (`internal record of 2026-12-07/s3-candidates.md`, 10 read by hand):

- **Register row 1589's pair** (keyed by XTSE3020). xsl:param "never
  matches", while an accepted or overridden component's visibility is
  "unaffected". The 3.0 note spells out the error for parameters, and for
  accepted components says nothing. Its arm: restate the param sentence in
  memory as "unaffected", and the pair leaves the list.
- **The "non-hidden" qualifier** in the family "equal import precedence is an
  error unless a higher one hides it". The qualifier is present for variables
  and named templates. It is absent for functions in 3.0 and 4.0, and it was
  present for accumulators in 3.0 but **dropped in 4.0**, with no change note
  found.
- XTSE0270 (strip/preserve-space) and XTSE4025 (4.0 enclosing modes) are the
  only family members with **no "unless" clause**. Both are probably on purpose.
- Seven others are on purpose or wording drift, and one is a false positive: a
  type "match" read as a name match. A word list cannot tell these apart, so
  the exclusion finder needs a reader.

**What pays:** the family view. A family is declared once by hand: a sentence
shape, plus its qualifier columns. Its members and the gaps in its table are
then found by query. The alignment finder alone is mostly renamings
(`current-group` against `current-grouping-key`).

## 4. Where it lives and how it is asked

**The read part is not stored; it is built on demand,** as the citation graph is
(`tools/citation-graph.lisp`). Two things favour this:

- It costs about half a second for seven copies in the throwaway prototype.
- The ontology README already records the lesson behind it: committed,
  generated graphs age quietly, and `cohesion.ttl` was retired for that reason.

It is emitted as triples in the codebase ontology's vocabulary. The new terms,
each defined once with its emitter in spec-cohesion's `*LINK-VOCABULARY*` (so
`specs.ttl`'s TBox stays the single definition), are:

- the classes `:SpecTerm`, `:SpecRule` and `:ErrorCode`;
- the edges `:defines`, `:usesTerm`, `:sameNameAs` and `:editionOf`.

`anchors.ttl`'s `:SpecAnchor` and `:crossReferences` are the precedent. Today
they cover only one specification, and the read part generalises them to the
QT family. Because the project's own SPARQL evaluator and OWL-RL saturator run
over them, the graph is queryable both ways.

**The hand part is one data file,** `data/spec-geometry.sexp`. It holds a row
per hand edge (`refines`, `excepts`, `defaults`, `depends-on`,
`conflicts-with`, `occludes`, `sibling-of` families, `fills`). Each row has the
same durable anchor columns as spec-links (`:key :digest :xpath :hash :quote`)
for each end, plus the edge's own attributes (axis, coverage, tie rule,
look-through). The S2 table is its first content: 18 layerings.

**The door** is `tools/spec-geometry.lisp`, named queries in the manner of
spec-queries, with a USAGE header so that its page,
`internal record docs/view/instruments/spec-geometry.md`, is generated by the layered view. The
first queries:

- `:term TITLE`: every definition of a term across the family. Each comes with
  `identical` / `by-reference` / `own-words`, and the 3.1 ↔ 4.0 edition edge.
- `:term-drift`: the 55 own-words terms. Filter by document pair.
- `:undefined`: references to an error code or term that no tracked copy
  defines (today: XTDC0016, XTDE0770, XTTY0570).
- `:layers COMPONENT [PROPERTY]`: the ordered layers, axis, coverage, tie rule
  and look-through.
- `:family NAME`: the family's table of members × qualifiers, with its gaps.
- `:gaps`: every Reading and the nodes it fills. The inverse, `:readings-of
  NODE`, gives what we decided where the text is silent.
- `:siblings RULE`: the rule's family and how its wording differs from each
  sibling.

**How a register reading attaches.** The register row stays the authority for
the decision. A `fills` row in `data/spec-geometry.sexp` names the row number
and the anchored node(s) whose gap it fills. For 1589 that is the two sentences
of §3.5.3.1 and XTSE3020. The gate checks that:

- the register row exists;
- it is of kind reference-level;
- its anchors still resolve.

The register is not edited to carry graph ids. The graph points into the
register, as `spec-links` points into src/.

**What the gate checks** (one label, `spec-geometry`):

1. Every hand row's quote is found, by its hash, at its XPath in the copy with
   its digest. A moved copy makes the row stale, and the failure names the row.
   This is spec-links' mechanism, reused.
2. Every `fills` row names a register row that exists and is reference-level.
3. Every family's declared qualifier columns still match at least one member.
4. The read part's figures (definitions, termrefs, dangling, cross-document
   resolution) are reported, not ratcheted. A copy update that adds a dangling
   reference is a line in the report, not a red gate. The text is upstream's,
   not ours.
5. Arms: each check has one, as here. Remove an id and the dangling count moves
   by its uses. Move a quote and its row fails by name.

**UI.** None in a first build. A query door comes first. When a view is wanted,
decision of 2026-11-25 applies: start from the warp catalogue
(`~/quicklisp/local-projects/warp`) — a layering is a stack and a family is a
table, both shapes the catalogue already holds — and list any shortfall in
warp's gaps ledger rather than reaching for a toolkit.

## 5. Cost and order: a first build plan

| Step | What | Cost | Done when |
|---|---|---|---|
| B1 | The door over the **read part**, derived on demand: `:term`, `:term-drift`, `:undefined`, cross-document `uses`, over the seven 4.0 copies and XSLT/XPath/XQuery/F&O 3.1. The vocabulary terms are added to `*LINK-VOCABULARY*`. The page is generated. | One plan. The prototype's figures are its expected answers (222 / 210 definitions, 75 / 55 / 54, 99.7% / 100%). | Its cells reproduce S1's figures, and each arm fires. |
| B2 | `data/spec-geometry.sexp` with the **18 layerings** of S2 as `occludes` rows (axis, coverage, tie rule, look-through), plus the `spec-geometry` label's staleness check. Also `:layers`. | One plan, mostly reading. The anchors are found (`s2-anchors.txt`). | Every row is held against its copy, and a moved quote fails by name. |
| B3 | **Families**: the precedence-conflict family first (11 members in 4.0), then others nominated by the alignment finder. Also `:family` and `:siblings`. | Small. | The F1 gap ("non-hidden") is shown by the query, not by hand. |
| B4 | **Readings**: `fills` rows for the reference-level register rows that have a textual gap. 1589 comes first; the remaining 113 are triaged, since not every one has a gap in the text. | Reading, row by row. | `:gaps` lists them, and the gate holds them. |
| B5 | **Joins**: declared rules and census targets become Groupings over Rule nodes. The census quotes become spec-links rows: only 2 of 47 are held against a copy today. | Small, plus the spec-links rows. | Both groupings resolve to anchored sentences. |

**What a first build does NOT do:**

- It does not change the engine.
- It does not replace spec-queries, spec-links, the declared rules, the census
  targets or the register.
- It does not commit a generated graph file.
- It does not turn cue phrases into edges automatically. They nominate; a hand
  decides.
- It does not align every 3.1 rule with its 4.0 counterpart. Edition edges
  cover Terms and error codes only, at first.
- It does not cover specifications outside the QT family and XSLT.
- It does not build a UI.
- It does not file anything upstream. Candidates such as the three undefined
  error codes, or "non-hidden", are questions for David first.
