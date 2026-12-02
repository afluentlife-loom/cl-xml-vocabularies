# Patterns

Architectural patterns the codebase uses repeatedly. Each pattern is
documented with its shape, when-to-apply, instances, and composition
with other patterns.

The bar for inclusion: ≥ 3 instances in the codebase. Single-instance
techniques are documented inline in the introducing file; they become
patterns when a second instance lands.

## The four patterns

| Pattern | Instances | Family |
|---|---|---|
| [Decision-Table Consolidation](decision-table-consolidation.md) | 3 | Spec/code alignment |
| [Strict-Mode Toggle](strict-mode-toggle.md) | 3 | Cross-layer coupling |
| [Layered Hook Registration](layered-hook-registration.md) | 3 | Cross-layer coupling |
| [Bisectable Refactor Chain](bisectable-refactor-chain.md) | 3 | Refactor methodology |

## Composition graph

```
Bisectable Refactor Chain  ─────┬──┐
   (methodology — applies        │  │ produces
    when consolidating)          │  │
                                 ▼  ▼
Decision-Table Consolidation ◄──────┼─ targets ─► one consolidated file
   (artifact — the table in       │              with a decision table
    one file)                     │
                                  │
                       often hosts │
                                  ▼
                       Strict-Mode Toggle ◄── alternative ─► Layered Hook Registration
                          (mode keyword                       (hook function)
                           differentiates                     (when shape-specific
                           variants)                           dispatch is needed)
```

Common compositions:

- **Consolidation arc**: `Bisectable Refactor Chain` (methodology) lands a `Decision-Table Consolidation` (artifact). The table often has a `:mode` keyword (`Strict-Mode Toggle`).

- **Cross-layer policy**: when the upper layer has stricter semantics than the lower layer on the same value shape → `Strict-Mode Toggle`. When the upper layer introduces shapes the lower layer can't recognise → `Layered Hook Registration`.

- **The three SPARQL/XPath strict-mode toggles** (`*arithmetic-strict-mode*`, `*ebv-mode*`, `*filter-passes-dataset*`) all crossing the XPATH-EVAL ↔ SPARQL boundary make the cross-citation visible in the spec-cohesion graph. The graph confirms the pattern is applied consistently.

## How to use these docs

When facing a refactor or new feature:

1. **Identify the spec shape** — is this a decision table? An open-ended algorithm? A state machine? Different shapes call for different patterns.
2. **Check instance count** — if the codebase has 0 prior instances, the pattern docs are *prescriptive* (here's how to do it). If there are existing instances, they're *descriptive* (here's how we've done it; match the convention).
3. **Read the when-NOT-to-apply section** — most pattern failures are misapplication, not miss-application. The anti-pattern sections are the most useful part on first read.
4. **Follow the methodology** — `Bisectable Refactor Chain` is the methodology pattern; the others are artifact patterns. Apply methodology to land an artifact.

## Single-instance techniques (candidate patterns)

These appear once but might promote to patterns if a second instance lands. Documented inline in their introducing file rather than here.

| Technique | Where | What |
|---|---|---|
| Placeholder + Post-Resolve | `parser/main.lisp:*sparql-exists-slots*` | Parser emits sentinel, post-pass resolver swaps real form |
| Iterative Refinement to Fixed Point | `test/sparql-dawg/driver.lisp:refine-bnode-buckets` | Hopcroft-style partition refinement |
| Canonical-Order Pairing | `test/sparql-dawg/driver.lisp:graphs-equal-by-signature-p` | Walk two lists in same canonical order, not key-pair-and-zip |
| Per-Document Identifier Scoping | `driver.lisp:*graph-load-counter*` + `eval.lisp:*from-load-counter*` | Per-load bnode label prefix |
| Path-Context Resolution | `spec-cohesion/corpus.lisp:resolve-spec-id` | Same key, different meaning per file-path |
| Image-Lifetime Lazy Cache | `spec-cohesion/query.lisp:*cached-edges*` | Defvar populated on first call, manual refresh |
| Tiered Fallback Rendering | `spec-cohesion/emit.lisp` + `dispatch/equality.lisp` | N decoration levels, each degrades cleanly |

If you find yourself using one of these a second time, lift to a top-level pattern doc.

## Methodology cross-cuts

A few practices that aren't artifact patterns but are conventions worth following:

### Per-directory topic READMEs

Each top-level concern (parser, dispatch, eval, spec-cohesion) has its own README + symlinked CLAUDE.md and AGENTS.md. The directory IS the topic boundary. See `src/sparql/README.md` for the top-level orientation.

### `@grammar/<topic>` anchors

When a grammar production necessarily spans parser + AST + eval layers, stamp `@grammar/<topic>` at every site. The first site carries the canonical SITES list; others reference back. See `src/sparql/parser/README.md` for the convention and the seven existing topics.

### Spec citations as edges

Comments cite `§N.N.N`, `@grammar/<topic>`, `W3C <test-id>`. These form a queryable graph via `spec-cohesion:build-index`. The graph is generated from the conventions, not maintained alongside them — adopt the conventions and the graph appears.

## What this exercise validates

The cohesion-graph data confirmed that:

1. **Three of the four patterns are recurrent enough** to deserve top-level names (≥3 instances).
2. **The cross-citation evidence** between SPARQL-eval and XPath-eval modules is the `Strict-Mode Toggle` pattern operating correctly, not a coupling problem.
3. **The pattern composition graph is real** — `Bisectable Refactor Chain` lands `Decision-Table Consolidation`s which often host `Strict-Mode Toggle`s; this isn't coincidence, it's a stable architectural shape.

These docs are the seeded version. Pattern utility is proven by future use; time will tell which of these become operational vocabulary vs which fade.
