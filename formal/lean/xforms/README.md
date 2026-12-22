<!-- made: ai-drafted -->
<!-- audience: contributor -->
# XForms recalculation and streamed forms: a Lean model, and the engine tested against it

Proved for the model; the Lisp tested against it. Nothing here makes the engine
"proved". The theorems hold for a small Lean 4 model of XForms 1.1 recalculation
(Appendix C). This engine's FormModel (`xforms/src/form-model.lisp`) is compared with
that model by a seeded, generated differential. The model is core Lean only: no
Mathlib, no `sorry`, and `Axioms.lean` lists the axioms each claim uses.

## The claim

A streamed form arrives as **chunks**. Each chunk carries its controls together with
the model update they need: an instance fragment and its binds.

- **Rule 1 (local targets).** A chunk's binds apply only to nodes that chunk
  introduces. A later chunk never re-binds an earlier node.
- **Rule 2 (backward references, closed through calculates).** For relevant,
  required, readonly and constraint, every node the expression reads must be in the
  same chunk or an earlier one. Where it reads a calculated node, the same holds for
  everything that calculate reads, and so on back. Calculated values themselves (a
  total, say) may read forward. The UI binds to the model, so they update as the
  model grows. That is recalculation, not retraction.
- Submission waits until the stream is complete.

**(A)** At the end, building chunk by chunk gives the same store as building the
whole form at once: the same instance values and the same property states.

**(B)** Along the way, under rules 1 and 2, a later chunk never changes a value the
user entered, nor the relevant, required, readonly or constraint state of a control
already shown. A calculated value may change, as it would under any recalculation.

**(C)** The one-writer base case. After a value change, incremental recalculation
equals full recalculation. This needs a **dependency rule**: each expression's
reference set must be *sufficient*, meaning its value is a function of the values of
the nodes it references. In practice, an expression that atomizes an element
references that element's descendants too.

### Rule 2 needed the closure

The first statement of rule 2 counted only an expression's *direct* reads. That is
not enough. Take a control whose relevance reads a total in the same chunk, where the
total sums an amount that arrives later. The relevance reads backward, but it still
flips when the amount arrives. `Witness.lean` checks this case
(`direct_rule_holds`, `closed_rule_fails`, `relevance_retracted`). The differential
found 18 such arrivals among 1,064 generated ones (below).

### The dependency rule (C) needs

XForms 1.1 §7.3 defines a reference by selection:

> An XPath expression references a node of instance data if the node is selected
> during the evaluation of the expression.

Appendix C.1 builds each vertex's depList from "the vertices other than v whose
computational expressions reference v". So `string-length(/r/p)` references `p`,
but not the text child `c` that holds p's value. A write to `c` never reaches the
calculate. That literal reference set is not sufficient
(`literal_insufficient`). The model reproduces the stale value the design note
measured: incremental 2, full 5 (`literal_incremental_stale`,
`literal_full_fresh`). Under the stated rule (`refs := [p, c]`), incremental equals
full (`closed_incremental_fresh`, an instance of `incr_eq_full`).

## Proved (Lean)

| Theorem | File | Says |
|---|---|---|
| `incr_eq_full` | `XForms/Model.lean` | **(C)**: from a consistent store, writes to non-calculated keys `L`, sufficient reference sets, one writer per vertex: Appendix C.2's subgraph from `L`, evaluated in list order, equals full recalculation. No topological order is needed for this equality. |
| `incr_fix` | Model | With a topological order the incremental result is consistent again, so a sequence of incremental recalculations never drifts. |
| `full_fix`, `fix_unique`, `full_perm` | Model | Full recalculation in a topological order gives a consistent store. That store is determined by its inputs, and any two topological orders give the same one. |
| `coalesce` | Model | Two batches recalculated once from the joint change list give what recalculating after each batch gives. |
| `no_retraction`, `no_retraction_full` | `XForms/Stream.lean` | **(B)** under rule 1, fresh nodes and rule 2 (closed): no arrived input and no arrived MIP state changes when a chunk arrives. |
| `streamed_eq_whole` | Stream | **(A)** for any valid stream: fresh nodes, writes only to arrived nodes, a topological order at each arrival. Rule 2 is not needed. |
| `literal_*`, `closed_*` | `XForms/Witness.lean` | The stale ancestor under the literal reference rule, and its repair. |
| `direct_rule_holds`, `closed_rule_fails`, `relevance_retracted` | Witness | Rule 2 on direct reads does not give (B). |
| `sibling_topo`, `sibling_values`, `bind_level_self_loop` | Witness | The sibling-dependency form: the per-node graph is acyclic and evaluates to 1, 2, 2; a bind-level graph that drops predicates has a self-loop. |

The model. A **key** is one Appendix C vertex: a node's value, or one of its
properties. A **compute** is one vertex's expression for one node: the key it writes,
the keys it references, and a pure function of the store. A bind over several nodes
is several computes, which gives the per-node graph. XPath is not modelled.

## Tested (the differential)

`xfdiff SEED N DIR` is the Lean executable built from `Main.lean`. It writes `N`
seeded forms to `DIR/cases.sexp`: 2 to 8 nodes; inputs; group elements whose value
lives in a text child; calculates (a constant, a node plus one, a sum of two nodes,
a string length); about two nodes in five with a relevant, readonly, required or
constraint property; a random chunking in document order; and value changes
interleaved with arrivals. Calculates read only lower-ranked nodes, with the ranks
independent of document order. The per-node graph is therefore acyclic, and
calculates do read forward.

It also writes the model's state after every event, under two reference rules:

- `model-closed.txt`: the stated rule. By `incr_eq_full`, this is also the full
  answer.
- `model-literal.txt`: the literal §7.3 rule, plus the engine's own-node dirt. When a
  node is written, the engine recomputes every property of that node's bind.

`driver/engine-driver.lisp` runs the same cases through the FormModel (the
driver itself is the XForms test system's, in
`xforms/test/xf17-recalculation-repairs.lisp`; the file here loads it). An
arrival loads the form so far, with the inputs already shown keeping their current
values, then dispatches `xforms-rebuild`, `xforms-recalculate` and
`xforms-revalidate`, as after an insert. A value change goes through
`form-model-set-value`. The driver writes two files:

- `engine-inc.txt`: the engine's own incremental path.
- `engine-full.txt`: the same, with a forced full recalculation after every write.

### Results before the repairs (seed 1115, 600 cases, 3,645 events, 1,064 arrivals)

| Comparison | Result |
|---|---|
| `engine-full.txt` against `model-closed.txt` | **identical** (cmp) |
| `engine-inc.txt` against `model-literal.txt` | **identical** (cmp) |
| `engine-inc.txt` against `model-closed.txt` | 106 lines in 62 cases differ: all of the atomization class (a group element read through its text child) |
| (B) at arrivals where rule 2 (closed) holds | model-closed and engine-full: 590 of 590 kept every shown state; engine-inc: 4 changed, each a property left stale by atomization and corrected by the arrival's rebuild |
| (B) where only direct rule 2 holds | 18 of 58 arrivals changed a shown state, in the model and the engine alike |
| Planted fault: `CLOSE-OVER-EDGES` returning the seed unclosed (scratch image only) | caught: 103 lines in 57 cases differ from `model-literal.txt`; the forced-full path still agrees |
| Sibling form `x[position() > 1]` calculating `../x[1] + 1` | engine: `xforms-compute-exception` at load; model: acyclic, 1, 2, 2 |

No disagreement of a new class was found. The engine's incremental path is the
literal reading, and its full path is the stated rule.

### Two findings for the engine (since repaired; below)

1. **Bind-level cycle detection.** The compiled graph has one vertex per bind, and
   its paths drop predicates. So a bind whose nodes read a sibling under the same
   bind gets an edge to itself, and the form does not load. Appendix C.3 throws only
   when the per-node subgraph has vertices "but none have an inDegree of 0". The
   model's per-node graph (`sibling_topo`) is the reference.
2. **Atomization.** The incremental path follows §7.3 literally, so a write below an
   atomized element leaves calculates and properties stale until something
   recomputes them. That can be a later write to the property's own node, a rebuild,
   or a chunk's arrival. Along a stream, the late correction looks like a
   retraction.

### After the repairs (seed 1115, 600 cases)

Both findings are repaired in the engine. A change inside an element is a change to
the element, by default: the compiler marks the reads an expression atomizes, and a
changed node's element ancestors are matched against those (the reading switch
`:xforms-change-marking`, default `:ancestors`). The literal XForms 1.1 change marking
stays available as `:literal`. Where the bind-level graph has a cycle, the calculates
are ordered over (calculate, node) vertices.

| Comparison | Result |
|---|---|
| `engine-inc.txt` (default) against `model-closed.txt` | **identical** (cmp; sha256 `e07432b6…`) |
| `engine-full.txt` (default) against `model-closed.txt` | **identical** |
| `engine-inc.txt` under `:literal` against `model-literal.txt` | **identical** (sha256 `a893c4f1…`): the opt-in reading is the engine as it was |
| (B) at the 590 arrivals where rule 2 (closed) holds, engine-inc | 0 changed a shown state (4 before) |
| Planted fault (`CLOSE-OVER-EDGES` returning the seed) against `model-closed.txt` | caught: 112 lines in 61 cases differ; the forced-full path still agrees |
| Sibling form `x[position() > 1]` calculating `../x[1] + 1` | `1,2,2`, as `sibling_values` |
| `A\|B` calculating `../A + ../B`; two binds calculating from each other | `xforms-compute-exception`, as before |

The gate holds the first and third rows: the XForms suite's XF17 runs the engine over
`xforms/data/recalculation-differential-1115.sexp` (this seed's `cases.sexp`) and
compares the SHA-256 of its answers with the model's. That costs about 2.5 minutes.
The model's answers are not committed. On a mismatch, regenerate them with `xfdiff`
and `cmp` as below to see the lines.

## Re-run

```sh
cd formal/lean/xforms
~/.elan/bin/lake build                          # the proofs and the xfdiff executable
~/.elan/bin/lake env ~/.elan/bin/lean Axioms.lean   # axioms per claim; no sorryAx
.lake/build/bin/xfdiff 1115 600 OUT              # cases and model answers, 0.6 s

cd ../../..                                     # the worktree root
CL_SOURCE_REGISTRY="$PWD/:$PWD/xforms/:" sbcl --dynamic-space-size 3072 --non-interactive \
  --load formal/lean/xforms/driver/engine-driver.lisp \
  --eval '(cl-xml-vocabularies-xforms/test::xfd-run "OUT")' \
  --eval '(print (cl-xml-vocabularies-xforms/test::xfd-sibling))'   # about 2.5 minutes
cmp OUT/engine-full.txt OUT/model-closed.txt && cmp OUT/engine-inc.txt OUT/model-closed.txt
# the literal reading: wrap the run in
#   (cl-xml-vocabularies/dom:with-readings ('(:xforms-change-marking :literal)) ...)
# into another directory, and cmp its engine-inc.txt against model-literal.txt
```

`OUT/model-checks.txt` gives each arrival's rule 2 flags (closed and direct) and
whether (B) held in the model. To plant the fault, load a file that redefines
`CLOSE-OVER-EDGES` to return its `PERTINENT` argument, after the driver and before
`xfd-run`. Keep it outside the repository.

## Open

- The note's theorem 3: a bind-level graph without a cycle implies a per-node graph
  without one. It is not proved. Its converse's counterexample is checked
  (`bind_level_self_loop`, `sibling_topo`).
- (A) assumes a topological order at every arrival. Deriving that from the whole
  form's per-node acyclicity is not proved.
- Relevance and readonly inheritance from ancestors are not modelled. The generated
  forms have no properties on ancestors.
- The differential does not exercise insert, delete or repeats. The engine
  recalculates fully after those anyway.

## Cost

About 30 minutes end to end, against the note's estimate of one to three hours. From
the record's commit, the proofs of (A), (B) and (C) took about 5 minutes of wall
clock. The generator, the driver, and two corrections on the measuring side took
about 20.
