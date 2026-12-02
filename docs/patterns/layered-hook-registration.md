# Layered Hook Registration

> When the upper layer needs the lower layer to behave differently
> on the upper layer's value shapes — but the lower layer can't
> import the upper layer (circular) — the lower layer publishes a
> hook variable, the upper layer registers a function at load time.

## The shape

```
┌─ Lower layer (no knowledge of upper) ──────────────┐
│ (defvar *foo-extension* nil                       │
│   "Hook for downstream layers to extend behaviour  │
│    with their own value shapes. Should return     │
│    :result-1 / :result-2 / :unknown.")             │
│                                                    │
│ (defun do-thing (x)                                │
│   (cond                                            │
│     ;; Known shapes inline                         │
│     ((known-shape-1 x) ...)                        │
│     ((known-shape-2 x) ...)                        │
│     ;; Unknown shapes via the hook                 │
│     (*foo-extension*                               │
│      (case (funcall *foo-extension* x)             │
│        (:result-1 ...)                             │
│        (:result-2 ...)                             │
│        (t default)))                               │
│     (t default)))                                  │
└────────────────────────────────────────────────────┘
                  ▲ called from below
                  │
┌─ Upper layer (knows about its own shapes) ────────┐
│ (defun my-extension-handler (x)                    │
│   (cond                                            │
│     ((my-shape-p x) (analyse x))                   │
│     (t :unknown)))                                 │
│                                                    │
│ ;; Registered at load time:                        │
│ (setf lower:*foo-extension* #'my-extension-handler)│
└────────────────────────────────────────────────────┘
```

Properties:
- Hook is a `defvar` in the lower layer with default `NIL`
- Lower layer falls back to its own default behaviour when hook is unset
- Upper layer registers via `setf` at load time (`.lisp` file body, not a function call from an init routine)
- Hook function may signal errors (those propagate up through the lower layer, caught by the upper layer's `handler-case`)
- A `:unknown` return lets the upper layer say "this isn't a shape I recognise; lower layer's default policy applies"

## When to apply

- The upper layer introduces value shapes (structs, alternate representations) that the lower layer can't know about without depending on the upper layer.
- The lower layer's default behaviour on unknown shapes is sometimes correct, sometimes not — the upper layer needs to override per-shape.
- Compile-time dependency from lower to upper would be wrong-direction (circular).

## When NOT to apply

- The behaviour difference is *binary* (lenient vs strict) and doesn't need shape-specific dispatch — `Strict-Mode Toggle` is simpler.
- The upper layer's shapes ARE the lower layer's domain — at that point the shapes belong in the lower layer, not as an extension.
- Multiple competing extensions could be registered at the same hook — last-setter-wins becomes a fragility source.

## Instances in this codebase

| Hook | Lower layer | Upper layer registrant | What the hook does |
|---|---|---|---|
| `xt:*ebv-extension*` | `src/types/registry.lisp` | `src/sparql/dispatch/ebv.lisp:sparql-ebv-extension` | Compute EBV for RDF terms (literal / blank-node) the types layer doesn't know about |
| `eval:*literal-predicates*` | `src/eval/eval.lisp:xpath-equal-p` / `xpath-less-p` | `src/sparql/builtins.lisp` (load-time setf) | Recognise rdf:literal struct + extract lex form (eval can't depend on rdf) |
| `sparql::*token-rewriter-rules*` | `src/sparql/parser/token-rewriter.lisp` | `src/sparql/parser/token-rewriter-rules.lisp` | Rule definitions registered at load time; rewriter applies them in order |

The first two are classical hooks across module boundaries. The third is the same shape used *within* a module to separate the rule engine from the rules.

## Composition with other patterns

- **Strict-Mode Toggle** is the simpler alternative when behaviour differs by mode (not by shape). Use hook when shape-specific dispatch is needed.
- **Decision-Table Consolidation** at the upper layer can produce the hook function — the table walks shapes the lower layer doesn't know.
- **Cohesion-graph cross-citation** between the two layers (upper-layer file cites lower-layer's spec section + vice versa) is the evidence the hook is wired correctly.

## Origin / narrative

The first instance (`*ebv-extension*`) was driven by the SPARQL→XPath dependency direction. SPARQL depends on XPath (uses XPath for FILTER expression eval); XPath can't depend on SPARQL. But SPARQL's EBV rule is stricter than XPath's (§17.2 vs F&O §3.5) and applies to RDF-term shapes XPath doesn't recognise.

Naively the choice was either:
- Make the XPath layer EBV know about rdf:literal (wrong-direction dependency)
- Re-implement EBV at the SPARQL level (duplicates the table; drifts)

The hook approach gave a third path: XPath publishes a "I don't recognise this shape; ask the extension" callback. SPARQL registers its EBV-on-RDF-terms function. Each layer stays in its own dependency tier.

The `*literal-predicates*` hook followed the same logic: XPath's general comparison needs to recognise rdf:literal structs to compare two SAMPLE() results (one ends up as rdf:literal, one as bare CL value). Same dependency-direction problem, same solution.

## Anti-patterns

**Multiple registrants competing for one hook.** If three modules all `setf` the same `*foo-extension*`, last-load wins. This silently breaks all but one. Either:
- Make the hook a list (registry), iterate all entries
- Make the hook take a `:shape` parameter and dispatch internally
- Keep it single-registrant + document who owns it

**Hook called during compile-time / load-time.** If the lower layer calls the hook *during* its own module load, registration order matters. Keep hooks usable only at runtime (after all `setf` registrations have happened).

**Implicit registration.** A registrant that doesn't make it obvious it's setting a hook is a maintenance hazard. Convention: the `(setf lower:*foo-extension* ...)` form lives at the bottom of the registering file, with a clear comment.

## See also

- `strict-mode-toggle.md` — the boundary-binding alternative for mode-not-shape-specific behaviour.
- `decision-table-consolidation.md` — what the upper-layer hook function typically looks like.
- `src/sparql/dispatch/ebv.lisp` — the canonical hook registrant with full decision table.
