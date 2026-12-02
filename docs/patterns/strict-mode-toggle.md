# Strict-Mode Toggle

> When one layer needs stricter semantics than the layer it sits on,
> bind a dynamic variable at the layer boundary. Read it at the leaf
> where the strict-vs-lenient choice actually matters.

## The shape

```
┌─ Upper layer (caller) ─────────────────────────────┐
│ (defun upper-boundary-function (...)              │
│   ...                                              │
│   (handler-case                                    │
│       (let ((upstream:*mode-var* :strict))        │
│         (upstream:do-thing ...))                   │
│     (strict-error () nil)))   ; drop / fallback   │
└────────────────────────────────────────────────────┘
                  │
                  ▼ binds dynamic var
┌─ Lower layer (callee, lenient by default) ────────┐
│ (defvar *mode-var* :lenient)                       │
│                                                    │
│ (defun do-thing (...)                              │
│   (cond                                            │
│     ;; lenient default path                        │
│     ((some-condition) (lenient-result))           │
│     ((other-condition) ...)                       │
│     ;; strict-mode signals at the leaf            │
│     ((edge-case)                                   │
│      (case *mode-var*                              │
│        (:strict (signal-strict-error))            │
│        (t (lenient-fallback))))))                  │
└────────────────────────────────────────────────────┘
```

Properties:
- Dynamic var defined in the lower (foundation) layer
- Default value preserves the lower layer's semantics (lenient)
- Upper layer binds the var at the boundary call site (boundary = function that begins the stricter-semantics region)
- Leaf functions read the var to choose between lenient and strict branches
- Strict errors signal at the leaf; upper layer's `handler-case` catches them

## When to apply

- The upper layer's spec is stricter than the lower layer's spec on the same operand shape (SPARQL §17.x vs XPath F&O §3.x is the canonical case).
- Threading a parameter through every call would touch too many functions; the dynamic-var lets you bind once at the boundary.
- The strict-mode behaviour is well-localised — one or two leaf functions need to know about it.

## When NOT to apply

- The strict-mode behaviour pervades the entire upper layer — at that point an explicit parameter or a separate API is cleaner.
- Multiple concurrent strict-mode contexts in one image — dynamic-var binding is per-thread; per-context isolation needs different mechanics.
- The "strictness" isn't binary — if multiple strict modes interact, a single keyword toggle becomes a combinatorial mess.

## Instances in this codebase

| Toggle | Lower layer | Upper layer binding site | What changes |
|---|---|---|---|
| `eval:*arithmetic-strict-mode*` | `src/eval/eval.lisp:atomize-for-arithmetic` | `src/sparql/eval/eval.lisp:eval-form-on-solution` (filter-passes-p path) | NIL → false (XPath) vs NIL → signal XPTY0004 (SPARQL §17.3) |
| `xt:*ebv-mode*` | `src/types/registry.lisp:xpath-effective-boolean-value` | `src/sparql/eval/eval.lisp:filter-passes-p` | NIL → false (F&O §3.5) vs NIL → signal sparql-type-error (§17.2) |
| `sparql::*filter-passes-dataset*` | `src/sparql/eval/eval.lisp:resolve-embedded-exists` | `src/sparql/eval/algebra.lisp:algebra-eval-filter` | NIL (no inner-EXISTS support) vs DS (resolve inner-EXISTS against dataset) |

The first two are strict-mode toggles in the classical sense. The third is a *context-data* toggle with the same shape — a piece of context the leaf needs that's bound at the boundary.

## Composition with other patterns

- **Often paired with `Decision-Table Consolidation`** — when the table has a SPARQL-vs-XPath axis, the `:mode` keyword in the dispatcher and the `*foo-mode*` dynamic var are the same flag, threaded through one consolidation.
- **`Layered Hook Registration`** is the alternative when the lower layer needs to call back into the upper layer for shape-specific behaviour. Toggle is for "lower layer's behaviour changes per context"; hook is for "lower layer can't know about this shape at all."
- **Cohesion-graph visible** — toggles create cross-module spec citations (the upper layer cites the lower layer's spec section as a *reason* for the boundary binding). These cross-citations are evidence the pattern is threaded correctly, not problem signals.

## Origin / narrative

The first instance (`*arithmetic-strict-mode*`) emerged from W3C projexp02: SPARQL §17.3 says non-numeric arithmetic is a type error, but XPath F&O `atomize-for-arithmetic` returned NaN. The naive fix was "make atomize-for-arithmetic always strict" — but that would have broken XPath's untypedAtomic semantics. The toggle pattern preserved both behaviours.

The second instance (`*ebv-mode*`) was a deliberate copy of the first — bev-6 needed §17.2's unbound-is-type-error behaviour, XPath F&O §3.5 wants empty-is-false. Same shape: dynamic var, bound at SPARQL filter eval boundary, read in the EBV dispatcher.

The third instance (`*filter-passes-dataset*`) repeated the boundary-binding mechanism for context-data rather than strict-mode — confirming that the shape generalises beyond just strictness toggles.

## Anti-pattern: the sentinel trap

When designing the EBV toggle, the first proposal was a sentinel value (`:sparql-unbound`) replacing NIL for unbound variables. That would have required updating ~7 sites that check `(null term)` to also check the sentinel.

The toggle pattern avoided all of those: the existing NIL representation stays, the leaf function consults `*ebv-mode*`, and the boundary binds. ~7 sites of change replaced by ~3 (one boundary, one leaf, one defvar).

**Heuristic**: when tempted to introduce a sentinel, first ask whether a mode flag at the boundary suffices. The toggle pattern is the answer more often than not.

## See also

- `decision-table-consolidation.md` — the table-shaped consolidation that often hosts the mode keyword.
- `layered-hook-registration.md` — when the lower layer needs the upper layer to provide behaviour, not just decide policy.
- `src/types/registry.lisp` — the canonical `*ebv-mode*` dynamic-var declaration and dispatch logic.
