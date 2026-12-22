<!-- made: ai-drafted -->
<!-- audience: contributor -->
# Generated UI over a verified model: XForms underneath, checkers deciding

A design note, written 2026-12-15. It asks what XForms is good for when a
language model writes the user interface, as generative-UI frameworks such as
OpenUI assume. It also asks what changes when the model's data arrives as a
stream of changes from several places, and where machine-checked proofs
(Lean, ACL2) would attach. The note tests these questions against this
repository's XForms system and the catalogue of declarative ideas it is
designed from. It ends with one proposed experiment, costed and **not run**.
Nothing outside this note was changed. Two short probes of the unedited
engine were run, and their results are below. **Since then** (the same
day) the experiment ran and both divergences of section 4.3 were repaired
in the engine; each finding there ends with what changed.

**About OpenUI.** This note was written without fetching anything. What it
says about OpenUI comes from one summary: OpenUI is an open-source
generative-UI framework; a model emits a compact streaming language,
restricted to a declared library of components with typed properties; and
per-platform runtimes render it progressively. Its README is said to claim
about 50% fewer tokens than JSON formats. Anything about OpenUI beyond that
summary is marked *unverified*. **Later the same day** OpenUI's public
pages were read, and section 9 replaces that summary. Two things in it were
wrong: the token figure is "up to 67%", and OpenUI does check input, though
only per control (section 9.1).

## The short answer

1. **XForms as the language the model emits: too restrictive.** It is
   verbose XML, it is shaped like a form, and its model must be complete
   before anything can be recalculated. That is the wrong shape for tokens
   that arrive one at a time.
2. **XForms as the layer underneath: additive.** A generated surface can
   compile into an instance plus binds (calculate, constraint, relevant,
   required, readonly, type). An engine then checks those rules on every
   change, instead of trusting the model to have written a correct UI. This
   repository already has almost all of that layer (section 2).
3. **The property worth proving is that incremental recalculation equals
   full recalculation.** The engine already recalculates incrementally,
   nothing tests that against a full recalculation, and **the two already
   disagree** on a one-writer form with no distribution involved
   (section 4.3). One disagreement is the XForms 1.1 text's own; the other
   is this engine's. Both are now repaired, the first as the engine's
   default reading with the text's own available on request.
4. **"Distributed streaming" mostly reduces to that property.** The
   repository's remote-model contract already makes one server the only
   evaluator. It totally orders writes and rejects a write made against a
   superseded revision. Under that contract the multi-writer question
   becomes the one-writer question (section 4).
5. **Voting between independent implementations would not have caught
   either disagreement.** Every faithful implementation of the XForms 1.1
   algorithm gives the same stale answer. That is the Knight and Leveson
   warning made concrete. A proved model of what "the same end result"
   should mean would catch it (section 6).
6. **The experiment:** a small Lean model of the recalculation of a bind
   graph, with a generated differential against this engine (section 7).
   It is estimated at one to three hours.

## 1. The idea

Generative-UI frameworks let a model write the interface, but restrict what
it may write: a declared component library, typed properties, a runtime per
platform. The restriction is the safety mechanism. The model cannot emit a
component that does not exist.

That restriction checks *shape*. It does not check *behaviour*: whether a
total is computed from its lines, whether a field is required only while
another is ticked, whether submission is impossible while the data is
invalid. In a generated UI those rules are code the model wrote, or rules it
left out.

XForms separates the two. A form's *model* is an XML instance plus binds,
and each bind attaches XPath rules to nodes. The *controls* (input, select1,
trigger, repeat, switch) declare intent, not widgets. A processor owns the
processing model: rebuild, recalculate, revalidate, refresh, in a defined
order. The rules are data, evaluated by an engine. A model that writes
XForms writes rules but never executes them.

So the proposal is:

- the generator emits a UI description in whatever compact syntax streams
  well;
- that description compiles to an XForms model and abstract controls;
- the model is checked by an engine, the controls are emitted per platform,
  and properties of the engine itself are proved once, by a small checker,
  not trusted from the generator.

## 2. What this repository's XForms already has

XForms 1.1 lives in `xforms/` as a system of its own on the engine. The
pieces the idea needs, with where they are:

| Piece | Where | What it does |
|---|---|---|
| The model, run by its text | `xforms/src/form-model.lisp` | Initialization, the deferred update and its flags, then rebuild (`REBUILD`), recalculate (`RECALCULATE`), revalidate (`REVALIDATE`). Instance edits go through the engine's change records. |
| A compiled dependency graph | `xforms/xsl/depend.xsl`, `xforms/xsl/graph.xsl` | Each expression's reads, as node paths (`depend.xsl`). The edges between binds (`xfc:edges`), and a compile-time warning per bind in a cycle of calculates (`xfc:cycle-warnings`). The model never re-derives these: it reads them from the compiled form. |
| Incremental recalculation | `form-model.lisp`: `NOTE-VALUE-CHANGE`, `CHANGED-PATHS`, `SEEDED-P`, `CLOSE-OVER-EDGES`, `ORDER-CALCULATES`, `PERTINENT-COMPUTES` | A write puts the node in the change list. The next recalculation seeds the computes whose reads match a changed node, closes that set over the compiled calculate edges, and orders the calculates with Kahn's algorithm. After a rebuild, or an insert or delete, it recomputes everything. |
| Three-valued validity | `form-model.lisp`: `COMPUTE-VALIDITY-STATE`; `xforms/test/xp5-partial-validity.lisp` | A node is valid, invalid or *pending*. Pending is distinct from invalid in every emitter, and submission counts it as not valid. A field that has not arrived yet is a state, not an error. |
| A change feed | `xforms/src/form-feed.lisp`: `CLOSE-BATCH`, `PUBLISH-BATCH` | One batch per host operation, never split across the deferred update. Batches carry consecutive revisions and reach every subscriber in that order. A subscriber can catch up from a revision. Batches inside an edit set are held, and dropped if the set rolls back. |
| Abstract controls, many renderers | `xforms/emit/`: `appkit.xsl`, `uikit.xsl`, `swiftui.xsl`, `html.xsl`, `compose.xsl` | One compiled form, emitted per platform. Each emitter reports what it covers, and `xforms/src/conformance.lisp` generates the control-by-target table from those reports. |
| Only the components allowed | `xforms/xsl/compiled-form.rnc`; the lens seam (`xforms/xsl/lens.xsl`) | The compiled form has a grammar. An unknown value lens halts the compile, and a bind the model cannot serve is refused (`lens-refused`). |
| Truth, declared effects, substrate | `xforms/README.md`; `xforms/xsl/hints.xsl`; `xforms/substrate/` | The model is truth. Presentation hints are declared effects. A platform's look is a substrate document that can never change either. |
| A remote contract | `docs/backlog/xforms-compiler.xhtml`, §2.2 "FormBackend" | Designed, not built. Total order by server revision. Pushed batches, coalesced only as whole action sequences. Writes carry their base revision, and a conflicting stale write is rejected (`staleBase`). "Calculated values and MIP states come ONLY from the server." |

Two things are missing for a generated UI. The compiler takes a *complete*
form, so nothing compiles or renders a form while it is still arriving
(section 3). And nothing checks the recalculation itself: the XForms suites
hold each step to a sentence of the specification, but no test compares an
incremental recalculation with a full one on the same state (section 4.3).

## 3. The catalogue, compared with OpenUI

Application and UI design in this project starts from the catalogue of
declarative ideas. Conventional frameworks enter only as a named comparison,
and where a declarative piece falls short the shortfall goes in the
catalogue's gaps ledger. Here OpenUI is the named comparison.

| OpenUI, as summarised | The catalogue's idea | Where it stands |
|---|---|---|
| A declared component library with typed properties | *An XForms compiler with emitters for each platform*: the compiled form's grammar and the generated conformance table | Built. The library is XForms 1.1's controls, which declare intent rather than widgets. |
| Per-platform runtimes rendering one output | The same idea's emitters, plus *Truth, declared effects, render substrate* | Built for AppKit, UIKit, SwiftUI and HTML; a first slice for Jetpack Compose; the scene is played rather than emitted. Layer 2 (declared effects) has no vocabulary of its own yet. |
| A model writes the UI | *Headless first*: the AI user sees the model | Partial. AI users work against the headless model, but nothing in the catalogue has a model *writing* the form. |
| The runtime holds no truth | *The native client draws, measures and lays out*, and FormBackend's "the client never evaluates XPath in remote mode" | Built and designed. |
| Behaviour checked, not trusted | *Behaviour in pure XForms*; *Three engines, one oracle* | Built. Neither has an OpenUI counterpart in the summary. |
| Rendered progressively while the output streams | — | **No home.** No idea covers rendering a form before it is complete, and no ledger entry records it. |
| Compact, fewer tokens than JSON | — | Not a catalogue concern. XForms's XML is the opposite. |

**The gap.** XForms 1.1 initializes a model once the whole model element has
been read, and this compiler runs its passes over the whole form, so neither
can render half a form. The declarative answer, not yet tried, is to have the
generator emit in a fixed order: the model (instance and binds, usually
small) first and complete, then the controls one by one. Once the model is
complete it can be compiled and initialized. Each control after that is
independent of the others given the model, so it can be emitted and rendered
as it arrives, with any field still empty reported as pending. A gaps-ledger
entry for this is drafted for the catalogue's owner. It is not added here,
because the catalogue is outside this repository.

**The syntax.** The compact language the model emits need not be XForms. This
engine already keeps XPath text and its XML form (XQueryX) as two syntaxes of
one tree. A compact generative syntax compiled to an XForms model would be
the same arrangement: what streams well is decided by the surface, and what
is checkable by the model underneath. Whether OpenUI's language could serve
as that surface is *unverified*: it depends on its grammar, which this note
has not read.

## 4. A distributed, streaming world

### 4.1 Changes as deltas

The repository already treats a form's life as a stream of deltas *out* of
the model. Each host operation yields one batch, totally ordered by revision
(section 2). What the idea adds is deltas *in* from several places: other
users, other devices, an agent, a server-side process.

### 4.2 What XForms 1.1 says, and what it leaves open

Quoted from the tracked copy of the XForms 1.1 Recommendation:

- **One model, one change list.** Appendix C (Recalculation Sequence
  Algorithm) builds a "pertinent dependency subgraph" from "a list of
  changed instance data nodes since the last recalculation" (C.2), and
  orders it by topological sort (C.3).
- **Changes from outside enter as actions.** §11.10 (Replacing Data with the
  Submission Response): an asynchronous submission's replacement "is an
  outermost action handler, so the deferred update behavior occurs at the
  end of the action". The replacement is performed by setvalue, or by insert
  and delete. An outside change is therefore serialized into the model's own
  action sequence.
- **Concurrency is addressed once.** §11.2 (The xforms-submit Event): "Under
  no circumstances can more than a single concurrent submit process be under
  way for a particular XForms submission."
- **Optimization is allowed if the result is unchanged.** Appendix C:
  "XForms Processors are free (and encouraged) to skip or optimize any steps
  in this algorithm, as long as the end result is the same."

A search of the text for concurrent writers, conflicts, several users or
another process finds nothing else. XForms 1.1 is silent on several writers
to one instance. It has one model, and anything from outside arrives as one
of that model's actions.

### 4.3 Incremental against full, measured

The brief's open question was whether incremental recalculation equals full
recalculation when changes arrive from several places. It turns out it
already does not equal it when they arrive from one. Two probes of the
unedited engine show this, each forcing a full recalculation of the same
state with the specification's own events (`xforms-rebuild`, then
`xforms-recalculate`).

**An ancestor's value, written below it.** The instance is
`<r><p><c>ab</c></p><n/><m/></r>`, where `n` calculates
`string-length(/r/p)` and `m` calculates `string-length(/r/p/c)`. After a
setvalue of `c` to `abcde`:

| | `n` | `m` |
|---|---|---|
| Initial | 2 | 2 |
| Incremental, after the write | **2** | 5 |
| Full, same state | 5 | 5 |

The incremental result is stale. This is not an engine defect: it is the
text. §7.3 (References, Dependencies, and Dynamic Dependencies) defines "An
XPath expression references a node of instance data if the node is selected
during the evaluation of the expression". `n`'s expression selects `p`, never
`c`. Appendix C.1 gives a vertex's depList as "the vertices other than v
whose computational expressions reference v". So C.2's subgraph, built from
the changed node `c`, never reaches `n`. The engine reads the text as written
(`depend.xsl` records `/r/p`; `CHANGED-PATHS` matches the written node only).
"The same end result" in Appendix C means the same as that algorithm, which
here is not the same as recomputing everything.

**Since then: a change inside an element is a change to the element.**
An element's string value is made from its descendants, so when `c`
changes, `p`'s value has changed too. That is now the engine's default
(the reading switch `:xforms-change-marking`, value `:ancestors`). Marking
`p` as changed in the ordinary way is not enough on its own. Every
compiled read list also holds its path's leading steps (`/r` for
`/r/p`), so a changed `r` would seed every expression in the form. The
compiler therefore marks which reads an expression *atomizes*
(`depend.xsl`'s value reads: a node set consumed by an operator, a
function argument, a predicate, a condition, or the expression's own
result). A changed node's element ancestors are matched only against
those reads. A calculate whose nodes lie below such a read also gets an
edge to it (`graph.xsl`, `via="ancestor"`). After the repair `n` is 5
incrementally. The engine's incremental path equals the Lean model's
stated rule on all 600 generated streamed forms, line for line. Along a
stream, a property that met the closed streaming rule is no longer
corrected late: 0 of 590 such arrivals changed, against 4 before.

The text's own change marking is kept as an opt-in reading (`:literal`,
also what the `strict-text` reading bundle selects). Under it `n` stays 2,
and the engine matches the model's literal rule line for line, exactly as
before the repair.

**The XForms 1.1 gap.** As written, XForms 1.1's incremental recalculation
does not equal full recalculation whenever an expression atomizes an
element and something inside that element changes. §7.3 counts only the
nodes an expression *selects*, and Appendix C.1 and C.2 build the change
propagation from those. Appendix C's licence to optimize ("as long as the
end result is the same") is measured against that algorithm, so it does
not close the gap. Recalculation that never changes values on its own
(the incremental result equals a full one) needs the reference list to
cover what an expression's value is made from, which includes the
descendants of every element it atomizes.

**A bind whose nodes depend on a sibling.** The instance is
`<r><x>1</x><x/><x/></r>`, with one bind over `x[position() > 1]` that
calculates `../x[1] + 1`.

| Form | Compile | Run |
|---|---|---|
| As above | cycle warning on the bind; one edge from the bind to itself | **`xforms-compute-exception`**: the form does not load |
| The spec's own circular case, a bind over `A\|B` calculating `../A + ../B` (§4.3.2) | cycle warning | `xforms-compute-exception`, rightly |
| The same per-node dependencies, the first node renamed `x0` | no warning | `1,2,2` |

In Appendix C there is one vertex per instance node and property, so `x[2]`
and `x[3]` depend on `x[1]` and the graph has no loop. C.3 throws only "If
the pertinent dependency subgraph contains vertices, but none have an
inDegree of 0". The compiled graph's vertices are binds, and paths drop
predicates. So the bind's read `../x` overlaps its own nodeset, the bind
gets an edge to itself, and the engine raises the exception where the text
says compute. **This one is the engine's**: a coarsening that is sound for
missing nothing but wrong for cycles.

**Since then: the order is decided over nodes where the bind-level graph
has a cycle.** The bind-level order is kept where it has no cycle. The
calculates it leaves over are ordered again over (calculate, node)
vertices, as Appendix C has them, and a node never depends on itself
(C.1). A vertex's references are found by evaluating, from its own node,
each outermost path of its expression whose predicates read no node
(only `position()`, `last()`, literals and arithmetic). So `x[2]` and
`x[3]` each reference `x[1]` alone, the per-node graph has no loop, and
the form loads with `1,2,2`, as the Lean model's `sibling_topo` says.
An expression whose predicates read a value, or that reads a variable,
keeps the bind-level edges for its vertices, so it is refused as before.
That is conservative, not a cycle found. A true cycle is still
`xforms-compute-exception`: the spec's `A|B` case, and two binds that
calculate from each other. One sentence of §7.3 points the other way:
"Once selected, a node is considered to be referenced even if a filter
expression subsequently excludes the node". Read literally, `x[2]` and
`x[3]` both reference every `x`, so they reference each other and the
literal per-node graph *does* have a loop. The engine follows the model's
reference set instead (what a value is made from), as with the first
finding.

### 4.4 What a distributed backend changes, and what it does not

Under the remote contract already designed (section 2, last row), one server
evaluates everything. Every write carries the revision it was made against,
a conflicting stale write is rejected, and the server applies writes one at
a time in revision order. Several writers then become one serialized
sequence of actions, which is exactly how §11.10 admits an asynchronous
response. The questions that remain are all one-model questions:

1. **Coalescing.** If the server applies two writes and recalculates once,
   is the result the same as recalculating after each? Calculates are
   functions of the instance's other nodes, so with an acyclic graph a full
   recalculation gives the same answer either way. An incremental one does
   only if incremental equals full for every change list. That is the
   property of section 4.3, which is false as the text stands.
2. **What "conflicting" means.** FormBackend's `staleBase` rejects "a write
   made against a revision the server has superseded in a conflicting way",
   and "conflicting" is not defined. The compiled graph can give a
   definition: two writes conflict when one dirties anything the other
   reads. That definition is only as good as the reads. Section 4.3's first
   probe shows a write that changes what an expression sees without being
   among its reads.
3. **Replicated evaluation**, where several nodes each recalculate, is what
   the contract deliberately avoids: "The client never evaluates XPath in
   remote mode, so the two can never disagree about semantics." Section 6
   returns to whether to reverse that.

Merging (operational transformation, CRDTs) is not needed under a
one-server design, and is out of scope (section 8).

## 5. Verification coupling: where Lean and ACL2 attach

Rules declared once, as XPath over an instance, mean the same thing wherever
they are evaluated, *provided the evaluators agree on XPath and on the
processing model*. The first is what this repository's conformance work
holds: the W3C suites, with the Rust and Swift ports held to this engine
case by case. The second is the gap section 4.3 found. Proof attaches at
three levels, and they cost very different amounts:

| Level | What is checked | Checker | Status |
|---|---|---|---|
| Per form, decidable | The compiled form fits its grammar; no calculate cycle; every control has a renderer on the target; lenses are known | The compiler's own passes, in seconds, no prover | Built. A generated form is checked like any other. |
| The engine, once | Recalculation is ordered correctly, incremental equals full, and no change is missed, *under a stated reference rule* | Lean (or ACL2) proves the laws of a small model; the engine is tested against the model by a generated differential | Proposed: section 7 |
| Per form, semantic | "The total is never negative"; "submission is unreachable while a required field is empty" | A model checker over a finite abstraction, or a prover over the XPath | Out of scope (section 8): heavy, and XPath over unbounded data is not decidable in general |

The claim shape is the one this project's earlier Lean pilots settled on:
the theorems are proved for the model, and the engine is tested against the
model. Nothing here makes the engine "proved". A review of where Lean and
ACL2 would help the engine (written the same day, not yet on the main line)
lists "streaming" among the targets not worth it. It means streamed XSLT
evaluation, not a stream of instance changes, and its other warnings apply
here: "a model aimed at code that is already careful and already well tested
confirms it", and the one clear win so far has been arbitration between
readings. Section 4.3 shows the recalculation is not already-confirmed
territory: there are two readings and one defect.

Lean fits better than ACL2 for this target. It is a relation over graphs
(acyclicity, reachability, topological order), and the earlier Lean pilot's
strength was stating competing readings and proving which one a suite
satisfies. ACL2 would do it too. Lean is installed on the host this note was
written on, and ACL2 is not.

## 6. The generator writes, small checkers decide; independence

### 6.1 Proof-carrying code

George C. Necula, "Proof-Carrying Code", in *Proceedings of the 24th ACM
SIGPLAN-SIGACT Symposium on Principles of Programming Languages (POPL '97)*,
Paris, January 1997. In proof-carrying code an untrusted producer ships code
with a proof that it meets a safety policy, and the consumer checks the
proof with a small checker before running it. The producer is never
trusted. (Cited from memory: the page numbers, which I recall as 106–119,
are unverified.)

The analogy holds with one correction to the way the brief put it ("the
generator emits UI + model + properties"). **In proof-carrying code the
consumer fixes the policy, not the producer.** If the generator writes the
properties as well as the UI, it can write vacuous ones. The trustworthy
arrangement is:

- the **policy** is the host's, fixed in advance: the grammar of the
  compiled form; no calculate cycle; only declared controls; submission only
  when valid; the processing model's own laws;
- the **generator** emits a UI description (and, later, perhaps proofs of
  form-specific properties the host asks for);
- the **checkers** are the compiler's passes (per form) and a kernel-checked
  model of the processing model (once), with the engine tested against it.

The generator then sits outside the trusted base entirely: a bad form is
refused or behaves as the rules say, never as the generator intended.

### 6.2 Dissimilar redundancy, and its limit

Avionics practice runs independently developed computers and acts on
agreement. This repository has some of the ingredients. There are three XPath
implementations (this Common Lisp engine and the Rust and Swift ports), and
the XForms compiler runs on any XSLT 3.0 processor, including Saxon as a
black box. A backend could evaluate each rule in two of them and act only
when they agree.

The ingredients are less independent than they look:

- **The ports are held to this engine**, case by case. By the catalogue's
  record, the Rust port's XForms processing model is checked by trace replay
  against this engine's FormModel. That is agreement by construction, the
  opposite of independent development. (The port's own repository was not on
  this host, so this rests on the catalogue's record.)
- **Saxon evaluates XPath and XSLT, not the XForms processing model.**
  Compiling a form on Saxon and here would compare two XSLT processors
  running the *same* `graph.xsl`, not two readings of Appendix C.
- **No second XForms processing model in the project was written from the
  text alone.**

John C. Knight and Nancy G. Leveson, "An Experimental Evaluation of the
Assumption of Independence in Multiversion Programming", *IEEE Transactions
on Software Engineering*, vol. SE-12, no. 1, January 1986. Twenty-seven
versions of one program, written independently from one specification,
failed together far more often than independence would predict, and the
experiment rejected the independence assumption statistically. (Cited from
memory; the page numbers, which I recall as 96–109, are unverified.)

**A caution on how the brief cited it.** The brief says the coincident
failures came "mostly where the spec is ambiguous". As I recall, the paper
and its authors' later analysis of the faults put them in the parts of the
problem that are hard to get right, not mainly in ambiguous specification
text. I could not check this here, so treat that attribution as unverified.
The claim that model-written versions correlate *more*, through shared
training data, is a reasonable conjecture with no source behind it in this
note.

Section 4.3 makes the limit concrete either way. Any implementation that
follows Appendix C faithfully leaves `n` at 2, whoever wrote it. Two such
implementations voting would agree on the stale value. Voting removes
independent faults. It cannot remove a fault that every implementation
shares because the text, or the common reading of it, has it. Only a
statement of what the answer *should* be catches that, and a proved model of
recalculation is such a statement. So the order is: first a model that
settles what "the same end result" means; then, if wanted, redundancy
checked against it. Redundancy alone comes second.

## 7. One proposed experiment: recalculation, modelled and tested

**Question.** Under which reference rule does incremental recalculation
equal full recalculation, and does this engine meet it apart from the two
divergences already found?

**The model (Lean 4).** About 300–500 lines, by the earlier pilots' ratio.

- An instance as a finite tree of nodes. A bind as a node set plus one
  calculate, whose expression is abstracted as a function of the values of
  a set of nodes it *depends on*, with a separate *reference list* (what
  §7.3 counts).
- **Full recalculation:** the per-node graph of Appendix C.1, topologically
  ordered, each vertex evaluated once.
- **Incremental recalculation:** C.2's subgraph from a change list, then the
  same order.
- **Theorems.** (1) If the per-node graph is acyclic and every expression's
  reference list covers everything it depends on, incremental equals full
  for every change list that contains every written node. (2) The literal
  §7.3 reference rule does not satisfy (1)'s premise for an expression that
  atomizes an element with descendants: section 4.3's first probe, as a
  checked witness. (3) A bind-level graph without a cycle implies a
  per-node graph without one, so the compiler's warning never misses a
  cycle. The converse is false: section 4.3's second probe, as a witness.
  (4) Coalescing: under (1)'s premise, recalculating after two writes
  equals recalculating after each.

**The differential.** This follows the review's driver contract: one case
per line, one answer per line, compared with `cmp`.

- A seeded generator of small forms: at most four binds over at most eight
  nodes, calculates drawn from a small menu (a sibling's value plus one, a
  sum over siblings, an ancestor's string length, a constant), and a random
  sequence of setvalues.
- For each case the Lean model's full answer is compared with this engine's
  incremental answer and with its forced-full answer.
- Every disagreement is classified as the atomization class, the
  bind-granularity class, or new.
- Include the planted-fault check both earlier pilots used: break
  `CLOSE-OVER-EDGES` in a scratch copy and confirm that the differential
  goes red.

**Cost.** Lean is installed; ACL2 is not needed. The earlier Lean pilots
took 17 and 24 minutes against predictions of hours. This one has a form
generator and a Lisp driver as well, so the estimate is **one to three
hours**, with a stop at four. Nothing in the engine is changed. Its output
is a record, the model, the generator, the answers file, and a
recommendation for each class.

**What it would decide.**

- Whether to keep the literal §7.3 reading (and document that incremental
  is not full), or adopt a stronger one in which an expression that atomizes
  an element also depends on its descendants. That would be a reading
  switch: the compiled reads already distinguish a value path from a
  navigated one (`depend.xsl`'s `v` and `r`).
- Whether the compiled graph should carry per-node vertices for calculates
  whose read overlaps their own nodeset.
- What `staleBase`'s "conflicting" should mean.

## 8. Out of scope

- Any build: a compact generative syntax, a streaming compiler, the remote
  backend, replicated evaluation. All wait for a decision.
- Fixing either divergence of section 4.3. Each needs its own investigation
  and a decision on the reading. (Both were since decided and repaired;
  see section 4.3.)
- Per-form semantic properties (section 5, last row), and any proof about
  XPath itself.
- Merging concurrent edits (operational transformation, CRDTs). The
  one-server contract does not need it.
- XForms 2.0's changes to the processing model. This note reads XForms 1.1
  only.
- Anything about OpenUI beyond the summary quoted at the top. (Section 9
  has since read its pages.)

## 9. OpenUI, verified (2026-12-15, later)

This section was written after OpenUI's public pages were read: the
introduction to OpenUI Lang, its 1.0 specification, the pages on reactive
state, interactivity, patterns and incremental editing, the repository's
README, and one of its benchmark samples. Nothing was installed or run. "Not
found" below means not found on those pages. The renderer, surfaces and
component-definition pages were not read. The question this section answers
is the one raised for Selvedge Studio: how OpenUI and this XForms work fit
together.

### 9.1 What OpenUI is

OpenUI is an MIT-licensed generative-UI framework from Thesys. At its centre
is **OpenUI Lang 1.0**, a line-oriented language. A program is one statement
per line, `name = Expression`, and its entry is the statement named `root`.
Positional arguments are mapped to a component's props in the key order of
its Zod schema, and a statement may refer to a name defined later. Components
are Zod schemas, exported as JSON Schema, and the system prompt is generated
from them. The README claims "up to 67% fewer tokens than JSON".

- **Rendering.** There are first-party renderers for React, Vue, Svelte,
  Angular, SwiftUI (iOS and macOS) and Jetpack Compose. A channels package
  compiles the same output to Slack, Teams, Discord, Telegram and WhatsApp
  messages.
- **Streaming.** The renderer parses each line as it arrives. Structure
  comes first, because `root` is written first and names what follows. The
  specification promises that when the stream ends, "the result equals a
  parse of the full text".
- **State.** `$variables` hold state. A variable bound to an input's value
  stays in step with it. Any expression may read one, using ternaries,
  arithmetic and pure built-in or custom `@functions`. When a variable
  changes, the renderer re-evaluates every expression that reads it.
  `Query` and `Mutation` call tools on the host.
- **Actions** are `@Set`, `@Reset`, `@Run`, `@ToAssistant` (back to the
  model), `@OpenUrl`, and custom `@Name` events to the host. Several actions
  run in order inside `Action([...])`. Each event carries the form state as
  it was when the action ran.
- **Validation exists, but per control.** The form component has validators
  (required, minLength, maxLength, min, max, pattern, email), written as a
  literal on one control: `Input("title", "Ticket title", "text",
  {required: true}, $title)`. The form's validity is a boolean.
- **Incremental editing.** The model can send only the statements that
  changed. They are merged into the previous program by name, and every
  `$variable` keeps its value.

### 9.2 OpenUI Lang against XForms

| XForms | OpenUI Lang | Gap |
|---|---|---|
| instance | `$variables`, flat, each typed only by its default; a Query's rows as read-only host data | no tree, no namespaces, no attributes |
| bind `type` | a control's `type` prop and `pattern` rule | the type sits on the control, not the data |
| bind `calculate` | an expression in a prop, re-evaluated when its inputs change | shown, never stored; stored only by an action's `@Set`; no stated order or cycle rule |
| bind `constraint` | field rules (min, max, lengths, pattern, email) | static and field-local: `. > ../from` has no home |
| bind `required` | `{required: true}` | a literal: "required while ticked" has no home |
| bind `relevant` | `x = $c ? Component : null` | hides the control, not the data: a hidden value is still sent |
| bind `readonly` | not found | — |
| valid / invalid / **pending** | an error per field, a boolean per form | no per-field pending; the stream-wide hold on errors is the nearest thing |
| controls | Input, TextArea, Select, Button, TextContent, Card or Stack, a ternary or Modal for a switch, `@Each` for a read-only repeat | range, upload, select-many and an editable repeat not found |
| actions | `@Set`, `@Reset`, `@Run`, `@OpenUrl`, custom `@Name`, in order in `Action([...])` | insert and delete only through a host Mutation |
| submission | a Mutation (a host tool call) | gating on validity, serialization and relevance pruning not found |
| the change feed | `onStateUpdate` (every change, opaque) and the state carried by each event | no revisions, no catch-up, no push from the host into a live `$variable` |

What **OpenUI lacks** is not validation. It lacks a *model*: properties
attached to data, given by expressions, evaluated by one evaluator in a
stated order, with three-valued validity. Its `$variables` and the
expressions that read them already make an implicit dataflow model, but
every renderer evaluates it for itself.

What **XForms lacks** is everything about how the form is *written*:
streaming by line with forward references, a parse that drops what is
invalid and renders the rest, compact positional syntax, merge-by-name
patches, a system prompt generated from the component library, and
renderers this project has none of (the web frameworks, the chat
channels).

### 9.3 One form, translated by hand

The probe was the person form from the compiler-targets suite, nested in its
group with its inline schema. It has a required name, an age that the schema
types `xs:integer`, and a submit that is enabled only when the form can be
submitted. The age was left empty. The translation uses the signatures that
OpenUI's own pages use. It was not parsed by OpenUI, and two spellings in it
are inferred: the pattern rule and the field type.

```
root = Card([CardHeader("Person"), person])
$name = "Ann"
$age = ""
person = Form("person", sendBtn, [nameField, ageField])
nameField = FormControl("Name", Input("name", null, "text", {required: true}, $name))
ageField = FormControl("Age", Input("age", null, "text", {pattern: "^[+-]?[0-9]+$"}, $age))
send = Mutation("submit_person", {name: $name, age: $age})
sendBtn = Button("Send", @Run(send), "primary")
```

The labels, the inputs, the value bindings, the required name and the submit
all have a home. These did not:

1. **Pending.** In XForms the empty age is pending, so the form cannot be
   submitted (the suite pins this). In OpenUI an empty optional field has no
   error, so Send runs with an empty age.
2. **The type held by the data.** The schema types the age node, so every
   control on it agrees. In OpenUI the pattern belongs to this control, and it
   checks only the lexical form.
3. **The submit's gating.** The pages read do not say whether a form blocks
   `@Run` while it is invalid.
4. **The instance tree and its namespace.** It becomes two flat variables,
   and the host tool has to rebuild the XML.
5. **The bind as something apart from its controls, the schema itself, and
   the submission's method, serialization and replace.**

### 9.4 Streaming: the same promise, minus one

OpenUI's end-of-stream promise has the same shape as the first property of
the recalculation model (sections 4.3 and 7): a form built as it arrives ends
where the whole form would. OpenUI states nothing like the model's second
property, that nothing already shown is retracted when a later piece
arrives. The model gets that property from a rule that can be checked on
each arrival. A property may be shown once everything it reads has arrived,
counting what any calculate it reads reads in turn.

OpenUI's structure-first order, with forward references, does not conflict
with that rule. Section 3 proposed sending the model first. It is enough
instead to *hold back* any statement whose rule or condition reads a
variable that has not arrived yet. In OpenUI's own published programs that
almost never happens: the CRUD pattern declares all its variables first, the
reactive-state example declares `$days` before anything reads it, and the
forward references are to components. Section 3's model-first order is then
a preference, not a requirement.

### 9.5 Two directions

**(A) OpenUI Lang as the surface the model writes, compiled to XForms and
checked.** The model writes statements. A reader turns each one into
instance nodes (`$variables`), binds (rules, plus the expressions that sit
behind conditions and computed text), controls and actions. The compiler and
the FormModel then check and run the form, and the existing emitters draw it.
OpenUI's own expressions are translated to XPath, never evaluated by OpenUI.
A variable's type comes from its default. That matters for `+`, which joins
strings in OpenUI and only adds in XPath. The statement-by-statement hold of
section 9.4 replaces the model-first order. Merge-by-name patches become
recompiles that keep the instance's values by name.

*Experiment, costed, not run.*

1. A Lisp reader for the 1.0 statement grammar: calls with positional and
   named arguments, literals, arrays, objects, `$variables`, ternaries,
   operators, `@` calls, `Action([...])`. Two to three hours.
2. A translator from a fixed library subset to an XForms document. The
   subset is Card, CardHeader, Stack, Form, FormControl, Input, Select,
   TextArea, Button and TextContent, plus ternaries as `relevant` on
   synthesized nodes, a Mutation as a submission, and `@Set`, `@Reset` and
   `@Run`. Three to four hours.
3. A line-by-line harness. It compiles what has arrived, applies the hold of
   section 9.4, and checks two things: the end state equals the whole text
   compiled at once, and nothing shown is retracted. Two hours.
4. A corpus: OpenUI's published programs (the contact form, the CRUD pattern,
   the reactive-state example), the person form above, and selvedge-remote's
   booking form translated by hand. One hour.

The experiment measures the share of statements that have a home, the forms
that compile, the statements held back, and the checks the engine makes that
the renderer would not (the empty age, for one). Total: one to one and a half
days, with a stop at two. It would decide whether the surface can be OpenUI
Lang as it stands, with a library of XForms-shaped components, or needs a
statement of its own for properties that belong to the data. A calculated
`$variable` is the first candidate.

**(B) An emitter from the compiled form to OpenUI Lang, so a checked model
drives OpenUI's renderers.** The compiled form is complete, so the emitter is
straightforward. Keeping the model checked is harder. Under the remote
contract (section 4.4), the client never evaluates. So every calculated value
and property state would have to come from one host Query, whose arguments
are all the inputs and whose host tool runs the FormModel. Props would then
read only that Query's result.

*Experiment, costed, not run.*

1. An XSLT emitter. Two to three hours.
2. A pinned text check of its output for the conformance forms. One hour.
3. A parse and a live render with OpenUI's React runtime. Three to four
   hours, after a decision to install it.

That is about a day, half of it behind the install. Its open risk is the
push gap: no page read shows a way for the host to put another writer's
change into a running renderer.

**Which serves Selvedge Studio: (A).**

- The Studio's problem is on the writing side. Its assistant builds the
  stage by evaluating Lisp that makes AppKit views, and nothing checks what
  it builds. (A) puts the compiler and the FormModel between the assistant
  and the stage. (B) leaves that path as it is.
- Selvedge already has the renderers (B) would bring. The UIKit storyboard is
  served live to the iPad and the browser with no app build, and the AppKit
  and Compose emitters exist. (B) would add web frameworks and chat
  channels, which the Studio does not need today.
- (B) would either move evaluation into OpenUI's runtime, against the remote
  contract, or route it through a Query that can only be pulled. Selvedge's
  shared model (several people on one form, presence) needs a push.
- (A) is a reader and a translator in Lisp. That is the Studio's own
  language, in the same image that can load the FormModel, with no JavaScript
  dependency.
- OpenUI's merge-by-name patches fit the Studio's way of working (small
  steps, look, continue).

(A) covers stages that are forms. A stage that draws freely stays with
evaluated Lisp. How (A) draws on the Studio's own stage is open. The AppKit
emitter writes a `.xib` and a class manifest, and the Studio can define
classes at run time, but loading an emitted form live on the stage has not
been tried. The other way is for the stage to show the form as one more
selvedge-remote client.

### 9.6 The catalogue

The catalogue still has no idea that covers a model writing a form, and no
gaps-ledger entry for rendering a form before it is complete. The entry
drafted with section 3 was never added. A replacement is drafted for the
catalogue's owner. It names OpenUI as the comparison and records the gap as
XForms's: no compact surface a model can stream, and no rendering of a form
before it is complete. Section 9.5's (A) is the proposed declarative answer.
