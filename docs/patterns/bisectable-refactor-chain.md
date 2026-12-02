# Bisectable Refactor Chain

> Big consolidations execute in 5-7 atomic steps. Each step preserves
> a measurable invariant (typically the conformance-suite pass count).
> Any regression is bisectable to a single step.

## The shape

```
   ┌─ Step 0 ─┐    ┌─ Step 1 ─┐    ┌─ Step N ─┐
   │  baseline│ →  │ extract  │ →  │ tighten  │
   │  410/410 │    │ 410/410  │    │ 415/410  │
   └──────────┘    └──────────┘    └──────────┘
        │                │               │
     stash@{a}      stash@{b}       stash@{c}
        │                │               │
        └── git stash apply <N> rolls back to that step
```

Properties:
- Each step is committable / stashable as a checkpoint
- Each step preserves the measurable invariant — usually conformance-suite identity, sometimes parse-only test parity
- Steps land in dependency order: extract first (no callers), wire one consumer, wire next consumer, ..., only tighten semantics in the final step
- The semantics-tightening step is the only one that *changes* the invariant; every prior step has the invariant unchanged

## When to apply

- The refactor touches > 3 files OR > 2 logical concerns.
- A fast invariant check exists (DAWG conformance, RDF suite, parser tests, custom invariant test).
- The work is "consolidation" or "restructuring," not "new feature" — the goal is to end with the same behaviour, just better-organised.

## When NOT to apply

- The refactor IS the behaviour change (new feature, bug fix). Bisectability isn't useful when there's no invariant to preserve.
- The invariant check is slow (minutes per run) — bisectable steps become costly to verify; the methodology breaks down.
- The work fits in one obvious step. Forcing it through artificial sub-steps adds ceremony without payoff.

## The seven-step shape (typical for Decision-Table Consolidation)

| Step | Action | Invariant |
|---|---|---|
| 0 | Reset point: `git stash push -u -m "RESET-POINT: pre-X"` | Baseline measurement |
| 1 | Write new consolidated file; **no callers yet** | unchanged |
| 2 | Wire one consumer (smallest entry point) | unchanged |
| 3 | Wire next consumer | unchanged |
| 4 | Wire remaining consumers | unchanged |
| 5 | Strip dead per-consumer code from origin files | unchanged |
| 6 | Tighten semantics (if any) | **measurably improves** |

Some consolidations skip step 6 (Update consolidation: pure restructure). Some have only one step 2 (EBV: single consumer). The shape adapts to the work.

## Instances in this codebase

| Arc | Steps | Baseline → end | Where |
|---|---|---|---|
| Equality consolidation | 6 | 401 → 406 | `dispatch/equality.lisp` + 6 entry-point rewires |
| EBV consolidation | 3 | 406 → 407 | `dispatch/ebv.lisp` + types-layer routing + filter-passes-p binding |
| Update consolidation | 4 | 472 → 477 | `eval/update.lisp` + dispatcher rerouting + dead-code stripping + INSERT-create-if-missing tightening |

Three arcs in one session, each with stash-point chain intact.

## Composition with other patterns

- **`Stash-Chain Reset Points`** is the companion mechanism — every step's checkpoint is a git stash entry. The stash list IS the bisection graph.
- **`Decision-Table Consolidation`** is the most common refactor target this methodology applies to. Step 1 writes the table; steps 2-N rewire; step 6 tightens.
- **The invariant check is part of the pattern** — without a fast check, the methodology breaks down. Conformance suites are the natural invariant; if none exists, the first preparatory work is building one.

## Origin / narrative

The methodology emerged from the equality consolidation:

1. Step 2 (route `sparql:eq` / `sparql:ne` through `sparql-value-equal`) initially regressed 18 tests. The cause was a one-line bug (`tm:=` returning `:true`/`:false` keywords both truthy in CL `cond`). Because the regression was isolated to one step, the bisection took 30 seconds — read the failure, identify the step's edit, fix.

2. Without the step-by-step structure, the same bug would have hidden inside a 200-line patch that touched 7 functions. Finding it would have taken an hour of git-bisect-by-hand.

The pattern was deliberately re-applied for EBV (3 steps, clean) and Update (4 steps, with the INSERT-create-if-missing tightening as step 6 fixing 5 more tests).

By the third application, the methodology was instinctive — and the time-cost per consolidation arc dropped from ~3 hours (equality) to ~90 minutes (Update) despite Update being similar-sized work.

## Verification discipline

Three properties to enforce per step:

1. **The invariant is checked between each step** — the discipline only works if the check runs. Skipping the check defeats the bisectability.
2. **Each step has a single concern** — multiple concerns per step makes bisection coarser. "Wire eq + wire ne" is one step (related); "wire eq + delete old function" is two.
3. **The reset-point stash is named with the invariant value** — `RESET-POINT: 406/410 pre-EBV` is informative; `RESET-POINT` alone forces reading the diff to remember.

## Anti-patterns

**Pre-tightening.** Tempting to fix a known bug while doing the consolidation. Don't — split into "consolidate (invariant preserved)" + "fix bug (invariant improves)" steps. If both happen in one commit and a regression appears, you can't tell which caused it.

**Skipping the no-callers step.** Tempting to start by rewiring the first consumer. Don't — write the consolidated file with NO callers first, verify it compiles and the API shape is right. Step 2 is the first behavioural test.

**Stash-with-no-message.** `git stash push -u` without `-m "RESET-POINT: ..."` produces a chain that requires diffing to identify. Always name the checkpoint.

## See also

- `decision-table-consolidation.md` — the most common target.
- `strict-mode-toggle.md` — often emerges as part of a consolidation's semantics-tightening step.
- The session's stash list (`git stash list`) is itself the canonical example.
