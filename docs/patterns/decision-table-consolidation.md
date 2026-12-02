# Decision-Table Consolidation

> When the spec defines a decision as a table, the code should *be* that
> table. Scattered sites implementing one spec-shape get hoisted into a
> single file with the decision table at the top.

## The shape

```
┌─ One file ─────────────────────────────────────────┐
│ ;;;; Decision table (cited spec §):                │
│ ;;;;   LHS \ RHS  | A     | B      | C            │
│ ;;;;   --------- | ----- | ------ | ---           │
│ ;;;;   X         | f(x)  | INCOMP | INCOMP        │
│ ;;;;   ...                                         │
│                                                    │
│ (defun %dispatcher (a b &key (mode :default))     │
│   (cond                                            │
│     ;; Hot path first                              │
│     ((and (atomic-p a) (atomic-p b)) ...)         │
│     ...                                            │
│     (t :incomp)))                                  │
│                                                    │
│ (defun public-entry-1 (...)                        │
│   (translate-result (%dispatcher ...)))            │
│ (defun public-entry-2 (...)                        │
│   ...)                                             │
└────────────────────────────────────────────────────┘
```

Properties:
- Decision table is a comment at the top of the file
- A single private dispatcher (`%foo-compare` / `%bar-dispatch`) walks the table
- Public entry points are thin shims translating the dispatcher's result
- Hot-path arms first in the cond ladder

## When to apply

Four preconditions, all required:

1. **The decision has a clear shape in the spec** — table, switch on an enum, state machine, operator-mapping rows.
2. **The decision is currently scattered across ≥ 3 implementation sites** — otherwise consolidation is a no-op.
3. **The decision is self-contained** — doesn't deeply intertwine with surrounding logic; can extract without dragging unrelated context.
4. **The table fits in working memory** — roughly ≤ 30 rows / one screen. If the table requires scrolling, the consolidation creates a new god-file rather than a cohesive unit.

## When NOT to apply

- The "decision" is open-ended (full type-system reasoning, entailment closure). Forcing it into a table produces a god-function that can't be tightened later.
- Sites genuinely diverge structurally — forcing them together loses important per-site context.
- The decision is small enough that one file already houses it.

## Instances in this codebase

| File | Spec | Variants |
|---|---|---|
| `src/sparql/dispatch/equality.lisp` | §17.3 + §17.4.1.7 + §15.1 | `:rdfterm` / `:value` / `:order` modes; 6 entry points consolidated |
| `src/sparql/dispatch/ebv.lisp` | §17.2 + F&O §3.5 | `:xpath` / `:sparql` modes; XPath baseline + SPARQL extension |
| `src/sparql/eval/update.lisp` | §3.1 + §3.2 (SPARQL Update) | 12 update operations consolidated; primitives shared (`wipe-graph`, `resolve-graph-target`, etc.) |

Each consolidation collapsed 4-7 previously-separate functions into one decision table + thin entry shims.

## Composition with other patterns

- **Pairs naturally with `Strict-Mode Toggle`** when the decision has a SPARQL-strict vs XPath-lenient axis. The `:mode` keyword in the dispatcher is the same flag as the dynamic-var toggle elsewhere.
- **Triggers `Thin-Shim Entry Point` pattern** for public-facing function names that should keep working after consolidation.
- **Used inside `Bisectable Refactor Chain`** methodology — step 1 (extract, no callers) verifies behaviour parity before any consumer is rerouted.

## Origin / narrative

Three instances of the pattern emerged in one session (v0.18.17, v0.18.18, v0.18.24). The first (equality) was the slow, deliberate exploration; the second (EBV) used the now-named pattern explicitly; the third (Update) replicated the shape in 2 hours instead of 4.

The triggering observation was that scattered equality logic (`rdf:term=`, `sparql:sameTerm`, `sparql:eq`, `sparql-term-compare`, `solution-canonical-key`, `literal-compare`) was six approximations of the same §17.3 + §17.4.1.7 table. Each had drifted from the others. The consolidation surfaced and fixed five distinct spec-conformance bugs while collapsing the implementation to ~340 LOC including the decision table.

## Verification discipline

Three properties to check after a Decision-Table Consolidation lands:

1. **The table at the file's top is exhaustive** — every operand combination accounted for, either by an explicit cond arm or by an explicit fall-through. No silent "default" semantics.
2. **The hot path is the first cond arm** — the common case shouldn't traverse to the end of the table.
3. **Mode-keyword semantics are documented** — what does `:incomp` mean for each mode? What does each entry-point shim do with the dispatcher's result?

## See also

- `strict-mode-toggle.md` — the mode-keyword variant gets its own pattern when it crosses module boundaries.
- `bisectable-refactor-chain.md` — the methodology that landed the three consolidations safely.
- `src/sparql/dispatch/README.md` — directory-level documentation for the dispatch family.
