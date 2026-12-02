# Eval engine

Query evaluation. Two paths over the same AST: a linear walker and
an algebra-based bottom-up evaluator.

## Files

| File | Role |
|---|---|
| `eval.lisp` | Linear walker (left-to-right group-pattern eval); the original v0.1-v0.17 path. Also the home of after-WHERE pipeline functions (projection, aggregation, ORDER BY, DISTINCT) shared by both paths. |
| `algebra.lisp` | Algebra translator (`translate-group-graph-pattern`) + bottom-up evaluator (`eval-algebra`). Spec-conformant route per §18.2.2.6. |

## Path selection

`*sparql-use-algebra*` (default T) selects which path queries take:

- **T** — `eval-where-via-algebra` translates the WHERE clauses into
  an algebra tree, then `eval-algebra` walks it bottom-up. This is
  the spec-conformant evaluation path.
- **NIL** — `eval-group-pattern` walks clauses left-to-right with
  ad-hoc FILTER hoisting. Retained for comparison; some quirks the
  spec deliberately fixes (e.g. OPTIONAL+FILTER scoping) are subtle
  here.

The after-WHERE pipeline runs the same under both:

```
WHERE solutions
   │
   ▼  apply-aggregation (if GROUP BY / HAVING / aggregate projection;
   │    the trailing VALUES joined per group before the SELECT
   │    expressions extend it) — else join-trailing-values
   ▼  apply-order-by, then the projection (project-aggregated-solutions,
   │    or order-then-project-solutions: ORDER BY sees what the
   │    projection drops; SPARQL 1.1 Query, sections 18.2.5.1, 18.2.5.2)
   ▼  eval-having (post-projection for non-aggregation HAVING)
   ▼  solutions-distinct (if DISTINCT)
   ▼  apply-solution-modifiers (OFFSET / LIMIT)
```

## Per-grammar-production anchors visible from here

Topics whose primary site is in this directory:

| Anchor | Primary site |
|---|---|
| `@grammar/Scope-of-AS-in-projection` | `eval.lisp` `project-solutions` |

Topics with sites here but primary elsewhere:

| Anchor | Primary | This dir's sites |
|---|---|---|
| `@grammar/SubSelect-at-group-top` | `parser/main.lisp` | `algebra.lisp` `algebra-eval-subquery` |
| `@grammar/CONSTRUCT-from-datasets` | `ast.lisp` | `eval.lisp` `eval-construct-query` |
| `@grammar/FILTER-EXISTS-in-expr-body` | `parser/main.lisp` | `eval.lisp` `resolve-embedded-exists`, `*filter-passes-dataset*`, `filter-passes-p`; `algebra.lisp` `algebra-eval-filter` |
| `@grammar/Per-load-bnode-relabeling` | `test/sparql-dawg/driver.lisp` | `eval.lisp` `*from-load-counter*`, `try-load-iri-as-graph` |

Grep `@grammar/<topic>` in this directory to find the local sites;
grep across the whole tree for the full set.

## Strict-mode dynamic vars consulted here

Several SPARQL boundary checks bind dynamic vars that the underlying
XPath / typed-math layer reads:

- `cl-xml-vocabularies/eval:*arithmetic-strict-mode*` — `t` during
  SPARQL filter eval so non-numeric arithmetic operands raise
  XPTY0004 instead of silently producing NaN (W3C projexp02).
- `cl-xml-vocabularies/types:*ebv-mode*` — `:sparql` during SPARQL
  filter eval so unbound (NIL) becomes a type-error per §17.2 (W3C
  bev-6). Routed through the SPARQL EBV extension in
  `dispatch/ebv.lisp`.
- `*filter-passes-dataset*` — bound by the algebra path so embedded
  `EXISTS` sentinels in FILTER expressions can resolve their inner
  group-pattern against the active dataset
  (`@grammar/FILTER-EXISTS-in-expr-body`).

All three are bound at `filter-passes-p` (and the algebra path's
`algebra-eval-filter`) and unwound on return; they don't leak into
non-SPARQL XPath consumers.

## Where to add things

- **New algebra operator** (e.g. a new join shape): add to
  `algebra.lisp`'s `eval-algebra` dispatch + `translate-group-graph-pattern`.
- **New top-level form** (CONSTRUCT-shaped variant, ASK variant):
  add an `eval-FOO-query` in `eval.lisp` alongside the existing
  `eval-select-query` / `eval-ask-query` / `eval-construct-query`.
- **New strict-mode toggle**: define the dynamic var (in `types/`
  or `eval/` package, depending on which layer it affects), bind
  from `filter-passes-p` / `eval-form-on-solution`, consult it
  wherever the affected operation lives.
