# SPARQL evaluator

A SPARQL 1.1 query evaluator over the in-memory RDF data model in
`src/rdf/`. Sibling to `src/xquery/` in the orient-stage tooling
layer — SPARQL composes RDF graphs the way XQuery composes XML trees.

## Conformance

- **What the gate actually runs: 11 hand-translated DAWG cases**
  (`test/sparql-dawg/curated.lisp`, `RUN-CURATED`, wired into
  `tools/verify-everything.lisp`). This is thin — the gate's own
  comment says so — and it is the only end-to-end exercise of the
  SPARQL evaluator in the gate. The full W3C SPARQL 1.1 manifest tree
  is present on disk (`test/rdf-tests/sparql/sparql11/`, read by
  `manifest.lisp`'s `read-manifest` / `run-manifest`) but is NOT wired
  to the gate runner, so its pass rate is not gated and drifts unseen.
  (An earlier version of this line claimed "410 / 410 on the curated
  DAWG subset"; nothing in the tree substantiates that number —
  corrected 2026-08-24 during the closing assessment of
  declared-domain-tables item 1, whose correctness backstop is exactly
  this 11-case set. Wiring the full manifest tree, or the 443 `.srx`
  differential the gate comment names, is the outstanding followup.)
- 549 / 549 on the W3C RDF 1.1 corpus (Turtle + NT + RDF/XML)

## Files at this level

| File | Role |
|---|---|
| `package.lisp` | Public API + nicknames + condition hierarchy |
| `ast.lisp` | AST constructors + predicates (`select`, `construct`, `bgp`, …) |
| `builtins.lisp` | SPARQL function library (org-package `sparql-fn`) |
| `results.lisp` | SRX (XML) + SRJ (JSON, on `fn:parse-json`) Results readers, and the rs: result-set vocabulary (Turtle, RDF/XML), whose rs:index orders and marks a result ordered (internal record of 2026-11-28); TSV is still a stub |
| `solution-compare.lisp` | Multiset equality with blank-node bijection; in-order equality (`SOLUTIONS-IN-ORDER=`) where an expected result marks its order relevant (rs:index, internal record of 2026-11-28) |

## Subdirectories — topic boundaries

- **`parser/`** — string syntax → AST. Lexer, recursive-descent
  grammar, declarative token-rewriter DSL.
- **`dispatch/`** — value-level decision tables. One file per
  semantic concern (equality, EBV). New tables (Update operations,
  entailment regimes, RDF 1.2 triple terms) land here.
- **`eval/`** — query evaluation. Linear walker + algebra-based
  bottom-up evaluator; the algebra path is the spec-conformant one.

Each subdirectory has its own README with the per-topic conventions.

## Two-level navigation convention

This module uses two co-operating navigation patterns:

1. **Directory-level orientation** — this file and the per-
   subdirectory READMEs. Tells you what's housed in each tree.

2. **Per-grammar-production anchors** — `@grammar/<topic>` comments
   stamped at every site implementing a single grammar production.
   For topics that span layers (parser + AST + eval — the common
   case), grep for the anchor recovers the full site set.

   Currently anchored topics (each with its canonical SITES list at
   the primary site):

   - `@grammar/CONSTRUCT-WHERE-shortcut` — §16.2.2 short form
   - `@grammar/CONSTRUCT-from-datasets` — `CONSTRUCT FROM <iri>`
   - `@grammar/InlineData-paren-disambig` — `VALUES` shapes
   - `@grammar/SubSelect-at-group-top` — `{ SELECT … }` as a group
   - `@grammar/FILTER-EXISTS-in-expr-body` — inline `EXISTS` /
     `NOT EXISTS` inside FILTER expressions
   - `@grammar/Scope-of-AS-in-projection` — lexical scope across
     chained `AS` projections
   - `@grammar/SolutionModifier-every-form` — SPARQL 1.1 Query [18]
     after ASK, CONSTRUCT and DESCRIBE as after SELECT (internal record of 2026-11-27)
   - `@grammar/trailing-ValuesClause` — SPARQL 1.1 Query [2] Query's
     [28] ValuesClause after every query form, joined after Group and
     HAVING (SPARQL 1.1 Query, section 18.2.4.3; internal record of 2026-11-27)
   - `@grammar/Aggregate-projection-validity` — §18.2.4.1, what an
     aggregate query may project (reads the scope rule above)
   - `@grammar/Per-load-bnode-relabeling` — bnode-label scoping per
     loaded document

## When to add what

**New grammar production (parser-shaped fix):**
- Add to `parser/` (extending `main.lisp` or adding a topic file)
- Stamp `@grammar/<topic>` at every site touched (parser + AST + eval)
- The first stamp carries the canonical SITES list

**New value-level dispatcher (e.g. new equality variety, new EBV mode):**
- Add to the existing `dispatch/<topic>.lisp` as a new row in its
  decision table — single-file edit

**New value-level concern (e.g. Update operations as a family):**
- Add `dispatch/<new-topic>.lisp` with a decision table at the top
- Same shape as `equality.lisp` / `ebv.lisp` already established

## Architecture notes

The `dispatch/equality.lisp` and `dispatch/ebv.lisp` files are
canonical examples of the table-shaped consolidation pattern in this
codebase. The full decision table lives in a docstring comment at
the top of each file; the hot path is the first cond arm; mode
keywords distinguish variants of the same concept.

When a refactor target is "scattered logic that should be in one
window," the test is whether the logic forms a *decision table*. If
it does, consolidate. If it doesn't (e.g. parser grammar productions
that genuinely span lexer / grammar / IR / eval), use the anchor-
stamp convention instead.
