# Observation Boundaries — reactive projection of XML into SwiftData

**Status:** design note, 2026-09-21. **No implementation, no spec.**
Arrived at in conversation; written up so the decisions and the two
corrections survive the session. Narrative:
`memory/narrative/observation-boundaries-2026-09.md`.

**Scope is cross-engine, deliberately.** SwiftData is the motivating
consumer and the only Swift-specific sections are §3 and §9. Everything
else — the mutation substrate, the XInclude extraction duals, the model
contract of §8, the round-trip law — binds both engines. Filing this in
the subrepo would have narrowed it to Swift by accident
(`feedback_doc_location_is_scope_claim`, the XSpec harness, 2026-08-21).

**Re-verify rather than trust.** Every factual claim carries the
command or citation that re-establishes it. This project's prediction
ledger records 0/8 correct from recollection versus 5/5 from
measurement (`feedback_prediction_ledger`). The 4.0 claims in §2 were
read out of the tracked drafts with `spec-queries`, not recalled.

---

## 0. The one-paragraph version

XPath/XSLT/XQuery carry the *operator algebra* of a reactive system and
none of its *temporality*: pure combinators over a frozen snapshot, with
`fn:doc` stability explicitly forbidding what `@Query` needs. That is an
asset, not a deficit, because it means the time dimension can live
entirely outside the spec surface — where there is nothing to diverge
from. The substrate for it is already built: the piece-document's record
table is an append-ordered log with a cursor, `xpath-stream` already
admits a Loom log as an event source, and `docs/scaffold-mutation-spec.md`
already specifies identity-preserving in-place edits and a borrow
discipline that enforces XDM stability mechanically. The remaining design
is: **observation boundaries expressed as deferred XInclude points**, with
the requirement that any observable node be deterministically convertible
to one — which makes the include graph *be* the dependency graph, and
retires the read-set instrumentation that would otherwise be needed.

**Read §1bis before the rest.** That paragraph describes ONE of three
observation models, and the first consumer does not want it.

---

## 1. The question

Two, asked together: is "Adapter" the name of the pattern that gives
swift-xml-vocabularies a SwiftData interface, and are the F&O functions
"sufficiently reactive" to serve it.

The second is the load-bearing one, and it conflates two things the
function library genuinely does make look alike (§2).

## 1bis. Three observation models, not one

**Added 2026-09-22, and it reframes everything after it.** The first
draft of this document had one observation model and wrote as though the
consumers shared it. They do not. Three distinct shapes want three
distinct mechanisms, and most of the disagreement about what to build
first dissolves once they are named:

| model | the unit observed | mechanism | consumer |
|---|---|---|---|
| **fold** | ONE value derived from many events | a projection re-run on cursor advance | a log-based downstream app |
| **row** | a property bag with an identity | `DataStore` + snapshots | anything with `@Query` |
| **fragment** | a subtree behind a named seam | deferred include points (§7–§8) | a document-authoring app |

What follows from the split:

- **§7–§8 are the FRAGMENT model only.** The include-graph-as-dependency-
  graph idea (§8) is this document's strongest, and it applies to
  documents presented as documents. It has nothing to say about rows.
- **§8's "every observable boundary must be an element" does not bind the
  ROW model.** `DefaultSnapshot` is a map keyed by `PersistentIdentifier`;
  a row has no include point and needs none. A stylesheet feeding the
  store should emit `map(*)`, not elements with ids.
- **The FOLD model needs neither.** One value, no rows, no fragments, no
  mutation — an append-only log and a projection over it. That is the
  first consumer, and §13.1 is four steps long because of it.

The mislabelling was concrete, not cosmetic: §10's workloads (legislative-document
extraction, manuals, training matrices) and the whole mutation/XInclude
apparatus are for the SECOND consumer, while the document named the
first. §13 now carries a sequence for each.

## 2. Reactive-shaped, temporally inert

### 2.1 Two senses of "reactive"

**The operator algebra.** `fn:for-each`, `fn:filter`,
`fn:fold-left`/`fold-right`, `fn:for-each-pair`, `fn:sort`, `fn:apply`,
`map:for-each`, plus XQuery 3.0 tumbling/sliding windows. All present in
the Swift kernel — `grep -o 'fn:fold-left' Sources/XPath/Functions.swift`.
This really is Rx/Combine's vocabulary, and not by coincidence: both are
catamorphisms over a sequence.

**Reactivity proper** needs three things the stack does not have:
mutation, a notification channel, and dependency tracking. The
resemblance is a shared algebra, not shared semantics — `map`/`filter`/
`reduce` appear identically on `Sequence` and on `Publisher`, which tells
you nothing about whether values arrive over time.

`fn:doc` stability — same URI, same nodes, for the lifetime of the query
— is the spec explicitly outlawing the thing `@Query` needs. Mutation
lives in a separate, barely-adopted spec (XQuery Update Facility), not in
this engine and not in the 4.0 family (`ls specs/ | grep -i update`
returns only SPARQL Update).

### 2.2 The near-misses, and why each misses

- **XSLT streaming** is genuinely push, but forward-only, once, over one
  document: a stream over *extent*, not over *time*.
- **XQuery windowing** likewise operates over a fixed sequence.
- **Accumulators** look most reactive — running state threaded through a
  document — and are a *scan over a frozen snapshot with a cache*. The
  Swift implementation is explicit: one document-order walk per
  `(accumulator, tree)` on first ask, memoised by node identity
  (`Sources/XSLT/Accumulators.swift`).

### 2.3 What the 4.0 drafts do, measured

Asked of the tracked drafts rather than recalled:

```lisp
(spec-queries:evaluate
  "string-join(//section[matches((h1|h2|h3|h4|h5)[1],'ccumulator')]
     /concat(@id,' :: ',normalize-space((h1|h2|h3|h4|h5)[1])),'&#10;')"
  (spec-queries:spec-document :xslt-40))
```

| XSLT 3.0 | XSLT 4.0 |
|---|---|
| §18.2 Accumulators (a subsection) | §19 Accumulators (its own chapter) |
| §18.2.9 Streamability of Accumulators | *gone* |
| — | §19.9 **Capturing Accumulators** (new) |

Section-for-section identical otherwise. The one new concept states its
own purpose:

> "The principal effect of specifying `capture="yes"` is to relax the
> rules for streamability."

The mechanism is a *snapshot copy* of the matched element so a
`phase="end"` rule can read a subtree the one-pass walk has gone past.
§19.2 applicability is unchanged and still per-tree: "if an accumulator
is not applicable to the tree containing the context item... dynamic
error."

**4.0 moves accumulators further INTO streaming — further into one
forward pass over a fixed document — which is the opposite direction
from change propagation.**

### 2.4 Decisions

- **Do not prioritise accumulator work for reactivity.** They are already
  ported (`Sources/XSLT/Accumulators.swift`, 120 lines, one documented
  simplification against the CL 365: error caching per `(accumulator,
  tree)` rather than per value). Porting the 4.0 delta earns conformance
  and zero reactivity.
- **There is no divergence risk in building the reactive layer**, because
  what it needs is outside all six drafts. The real divergence risk is the
  opposite move: bending accumulators into a push mechanism, which breaks
  the determinism §19.4's formal model requires.
- **`fn:snapshot` is NOT a 4.0 item.** An earlier draft of this document
  called it "the one 4.0 item that pays into both". It is **XSLT 3.0
  §18.4** (4.0 renumbers it §20.4), and the CL engine already has it
  (`src/fn/signatures.lisp:50`, arities 0 and 1). Corrected 2026-09-22
  after a consult caught it; re-check with the §14 query.

  The claim was wrong twice over, and the second error is the
  instructive one: a snapshot is a **deep copy with ancestors**,
  O(subtree). The revision primitive is a **cursor**. Calling a copy the
  closest thing in the spec to a cursor is a category error, and §0's
  own thesis says why — the cursor is outside the spec *on purpose*.
  There is no 4.0 item on this path; see §13.1's fold-consumer sequence
  for what that leaves.

## 3. The pattern name *(Swift-specific)*

**Not GoF Adapter.** That converts interfaces when the underlying model
already matches. Here it does not:

| | XDM | SwiftData |
|---|---|---|
| collection | ordered sequence; document order is semantic | unordered set; order is a sort you ask for |
| identity | within one data model instance only | persistent, survives launches |
| mutation | none in-spec | in place, tracked |
| content | mixed content, text between elements | typed properties |

And `@Model` is a macro over classes SwiftData controls: you cannot make
`TreeNode` a `PersistentModel` by wrapping it.

**Hexagonal/ports-and-adapters Adapter, yes** — and SwiftData supplies a
real port: the `DataStore` protocol (custom data stores, iOS 18 /
macOS 15). Note the package floor is iOS 16 / macOS 13
(`swift-xml-vocabularies/Package.swift`), so this wants an
availability-gated target, not a floor raise.

### 3.1 The port is bespoke to the STORAGE TECHNOLOGY, not to the model

Checked against Apple's documentation and WWDC24 session 10138 rather
than recalled:

```swift
func fetch<T>(_ request: DataStoreFetchRequest<T>)
    throws -> DataStoreFetchResult<T, DefaultSnapshot> where T: PersistentModel

func save(_ request: DataStoreSaveChangesRequest<DefaultSnapshot>)
    throws -> DataStoreSaveChangesResult<DefaultSnapshot>
```

Three things make it model-agnostic by construction: `fetch` is generic
over `T: PersistentModel`, so the store never names a `@Model` type;
`var schema: Schema` is handed to the store AS DATA rather than compiled
in; and snapshots are sendable, codable property bags keyed by
`PersistentIdentifier`, so what crosses the boundary is values, not
typed objects. **One store per backend, serving any number of models** —
Apple's own sample is a JSON store that works for any schema.

**But the genericity is shallow, and the three places model-specific
work reappears are the three things this document is about.**

1. **Predicates and sorting arrive UNEVALUATED.** `request.descriptor`
   carries `Predicate<T>`, `sortBy` and `fetchLimit`, and the store must
   evaluate them or ignore them. Apple's sample ignores them outright —
   it filters by entity name (`$0.persistentIdentifier.entityName`) and
   returns everything. "Generic" there means *generic because it does no
   query work*. That Apple punts is the measure of how hard §12.2 is.
2. **`Schema.Entity` → storage shape.** Trivial for JSON; the whole ACL
   for XML — which entity is an element, which property is an attribute
   versus a child element, where order lives. This belongs in a mapping
   layer the store CONSULTS (§8bis), never in the conformance itself.
3. **Identity is a protocol OBLIGATION.** `save` must remap temporary
   `PersistentIdentifier`s to permanent ones, so the store mints and owns
   durable identity. §8's stable-id requirement stops being a design
   preference and becomes something the protocol makes you implement.

And `sortBy` is `SortDescriptor`s over model key paths, **not** document
order — §10's asymmetry, stated by the framework itself.

One useful affordance: a store declares `var identifier: String` and its
own configuration type, so stores coexist. XML-backed and SQLite-backed
models in one app is available; this need not be all-or-nothing.

**Umbrella name: Anti-Corruption Layer**, containing a **Data Mapper**.
The job is specifically to stop SwiftData's flat mutable entity model
from leaking in and destroying document order, and to stop XDM's
snapshot-scoped identity from leaking out where identity must persist.
If the direction ever reverses (SwiftData owns identity, XPath is a query
surface over it), the names become Data Mapper + Repository and `#Predicate`
push-down is a non-starter — XPath 3.1 is far more expressive than what
SwiftData lowers to SQL.

**The discriminator to settle first: which side owns identity over time.**

## 4. The substrate already exists

| piece | engine | where | state |
|---|---|---|---|
| log → tree | CL | `src/dom/piece.lisp:766` — "the record table is an append-ordered **LOG**"; `record-count`/`buffer0-fill` a log **cursor** | implemented, with checkpoint/rollback for `xsl:try` |
| piece table | Swift | `Sources/XDM/PieceDocument.swift` | 523 lines, but a result **BUILDER** — no cursor, no checkpoint/rollback |
| Loom log as event source | CL | `src/xpath-stream/xpath-stream.lisp:96` — "a Loom log becomes a source by adding a method" | implemented |
| mutation semantics | CL | `docs/scaffold-mutation-spec.md` | specified + differential suite, **no implementation** |

**▶ CORRECTION (consult, 2026-09-22).** An earlier draft ran this table
without the engine column and claimed "the substrate already exists".
That overstated Swift badly, and the overstatement mattered because §13
sequenced work on the strength of it. **Every implemented row above is
CL-only.** Swift has no `xpath-stream`, no streamed executor
(`Compiler.swift`: `streamable` "changes nothing"), and **no XInclude at
all** — `grep -rli xinclude Sources/` returns nothing, so §7's seams have
no Swift implementation to defer. For a fold-shaped consumer at fluent-
sentence's sizes none of that matters; for the manuals consumer on an
iPad it is the actual work.

This is the Loom thesis (`design_loom_theoretical_foundations`,
the authoring design notes: the operational log is truth, every output is a
computed projection) already applied to the document representation.

**Why it is spec-compatible.** XDM requires stability *within* a data
model instance, not across instances. A log cursor names an instance;
each revision is a distinct, fully conformant instance; a query pins a
cursor. And §4.6's **borrow discipline** — enforced on every edit by
testing `*document-order-index*` — is `fn:doc` stability made mechanical
rather than promised.

**Source stays immutable.** §0: "the scaffold stays read-only and
source-side... the mutable document is a piece-document; a scaffold
enters edit mode by `pd-from-scaffold`". Realising a projection never
touches the source.

## 5. Corrections to the reasoning that produced this

Recorded because the wrong versions were stated first and are the kind of
thing that gets repeated.

Two rounds. The two below came from reading the specs this document
sits on. A second round came from an independent consult on 2026-09-22
and is recorded where each belongs rather than gathered here — §1bis
(one observation model where there are three), §2.4 (`fn:snapshot` is
3.0, and a copy is not a cursor), §4 (the Swift substrate does not
exist), §6 (the Observation floor), §9 (Swift already made the equation),
§12.3 (three laws, three homes). Each is marked in place.

1. **Identity across edits was not unsolved.** It was claimed to be the
   hard part, with structure-shared immutable revisions proposed. §4.8
   already decides it by a different route: in-place links + nursery +
   card table + tombstones, `is` ≡ EQ across in-place edits, forwarding
   opt-in, and a generational `(index, generation)` handle recorded in
   §13 as the alternative for stale-detection.
2. **The `documentPosition` invalidation hazard is backend-specific.** It
   is real for `TreeNode` (sealed in one preorder pass) and designed out
   of the piece-document by §4.5 — order is structural, never
   index-compared. It returns in a different form in §9.

## 6. The architecture

**Cycle.js shape.** `main` is a pure function of streams; all effects
live in drivers. That is exactly the layering that keeps the engine
conformant: the transform stays a pure function of `(IR, tree,
environment)`, and time lives in the driver.

```
main   : (revision, event) → pending update list     -- pure, spec-shaped
driver : pending update list → pd-replace-children   -- effectful
         → card table → cursor advance → publish
```

**The sink type is XQUF-shaped.** XQuery Update Facility's *pending
update list* — a batch of node changes computed purely, applied
atomically — is the right vocabulary, and §4.8 reaches for the word
independently ("a deleted subtree is parentless but readable through its
handles until the enclosing run is rebuilt — **XQUF-shaped**"). It is
prior art, not a conformance target.

**Streaming belongs on ingest, not on update.** Two reasons:
1. *Cost.* Streaming is forward-only, single-pass, whole-document. An
   update is small and local; a streaming transform per edit is
   O(document) per edit, the profile reactivity exists to avoid.
2. *Shape.* A transform produces a document; it does not patch one. The
   v1 primitive set is `pd-replace-children` + attribute set/remove +
   content repoint — a patch API. A streaming transform emits no patches,
   so its output would have to be diffed back against the input to
   recover the identity §4.8 hands over for free.

Streaming's place is the ingest pass: one forward walk building the piece
table and accumulator-derived indexes, which is what `xpath-stream` is
built for and what §19.9's capturing accumulators exist to make more
capable.

**Notification at the store, not the node.** Publish once per cursor
advance, carrying the card table — already a set of "parent whose child
list changed" indices maintained by `pd-replace-children` — as the dirty
set. Per-node publishing gives a notification storm and no batching,
where `save()` wants a transaction. Note §6.2 already adjudicated
delta-list-vs-piece-tree (neither; the card table localises better); that
decision is *internal to the piece-document* and does not reject the Loom
log, which sits a layer above.

For Swift, **which framework depends on the floor, and an earlier draft
got this wrong.** `@Observable` (Observation) needs iOS 17 / macOS 14;
this package's floor is iOS 16 / macOS 13 and the first consumer is
`ObservableObject` throughout. So: the fold/revision publisher uses
`ObservableObject`, and only the availability-gated `DataStore` target
(iOS 18 / macOS 15, where `@Model` already conforms to `Observable`) uses
Observation. Do not couple the loop to the gated target.

## 7. XInclude: a consumer of mutation, and a deferred seam

**It does not mitigate the need to mutate.** `src/xinclude/resolver.lisp:376`
expands by splicing (`substitute-for` → `replace-element-with`, deep
`import-node` copy), and §8.2 says the piece-document version of
`expand-one` becomes literally
`(pd-replace-children parent :from inc :to inc :with located-nodes)`.
Routing around mutation via XInclude adds a layer implemented by the
thing being avoided.

**The deferred form is right, and already built.**
`src/xinclude/htmx-rewrite.lisp`: *"Instead of resolving `xi:include` in
place (which yields a fully-composed document, one HTTP response), this
transform emits an htmx-driven async-load stub."* The include point
survives as a live seam something else resolves later, independently and
cacheably. **SwiftUI is the second driver for the same shape** — and the
knob already generalises: `*htmx-trigger*` `"load"` vs `"revealed"` is
`.onAppear` vs lazy-stack materialisation.

So: **unexpanded include points as observation boundaries**, with the
mutation substrate underneath for when a fragment resolves or changes.
Both layers, not one.

**Three hazards.**

- *Conformance.* A conformant XInclude result has no include points left
  — the processing model is one-shot and the `xi:include` element is gone
  afterwards. A deferred stub is therefore a transclusion layer borrowing
  XInclude's syntax and addressing, not XInclude. `htmx-rewrite` already
  occupies that position honestly; keep the two modes distinct, the more
  so because §8.2 brings an XInclude conformance corpus with it.
- *Granularity.* A seam swaps a whole subtree, so a one-attribute edit
  deep inside invalidates the enclosing fragment. Seams go at *view*
  boundaries; field-level edits go through the patch API.
- *Identity across a swap.* Included nodes are copies (`import-node`;
  §4.8 "Inserted nodes are COPIES"). Survivable in SwiftUI only if row
  identity comes from data — an `xml:id` — never from node identity.

## 8. The model contract: node → `xi:include` must be deterministic

**The payoff.** If every observable boundary is deterministically
convertible to an include point, **the include graph *is* the dependency
graph** — derived from structure rather than instrumented at runtime,
declarative, inspectable, and XPath-queryable because it lives in the
document. This retires read-set tracking in the evaluator (the
Salsa/Adapton route) as the means to incremental invalidation.

Cycle detection is inherited: `resolver.lisp:18` does "loop detection by
(resolved-URI, xpointer) pair", with `*include-loop-limit*` 128 as the
backstop for mutually-recursive cousin chains.

**Four obligations.**

1. **Deterministic ≠ stable.** A canonical positional XPath
   (`/a[1]/b[3]`) is deterministic and breaks on the next edit. Stability
   means `xml:id`-style shorthand pointers. The substrate is there and is
   deliberately generous — `src/xpointer/id-source.lisp` resolves
   shorthand pointers against `@id` in cases where "strict spec-compliant
   implementations (Oxygen, Saxon-HE shorthand mode) miss this. We honour
   it." **The model must guarantee every observable element carries a
   stable id.**
2. **Namespace carriage on extraction** — the dual of §4.9's insert rule
   ("the top of an inserted fragment declares every in-scope binding of
   the SOURCE node that the new parent's scope does not already provide,
   including the element's own prefix"). Without it the extracted
   fragment is not standalone.
3. **`xml:base` fixup.** Extraction to a separate resource changes the
   base URI; relative references inside break without it.
4. **A round-trip law: `extract-then-expand ≡ identity`.** Belongs in
   `tools/mutation-differential.lisp` beside `nested-insertion`, which is
   already tagged "§5.2 nesting, XInclude shape" and listed pending.

**The modelling constraint.** XInclude replaces an **element**. There is
no include form for an attribute, a namespace node, or part of a text
node. So "any node is convertible" narrows to "any *element* is", and the
consequence lands on the model: **every observable boundary must be an
element**, which pushes observable fields toward child elements rather
than attributes. Cheaper to decide now than to discover when a
`@Published` property turns out to map to an attribute.

**Determinism total, materialisation partial.** Require that every
observable boundary *can* become an include point; do not make them all
include points, or §7's granularity and graph-bloat problems return.
Determinism buys the graph; materialisation is a per-seam choice.

## 8bis. Stylesheets as the mapping layer

The mapping §3.1 says belongs in "a layer the store consults" is a
natural XSLT job: **underlying (stored) form ↔ surface (model) form**.
Four arguments for it, and they are strong:

- It *is* the Data Mapper, written declaratively in the project's own
  language instead of hand-written Swift.
- The transform is a pure function of `(stylesheet, tree)`, so it sits
  inside `main` (§6) and outside the reactive layer — conformant by
  construction, for the same reason §4 gives.
- `xsl:mode` yields several surface forms from one underlying form: a
  list projection, a detail projection, an export projection, without
  duplicating the source.
- Storage evolution decouples from model evolution: change the document
  shape, change the stylesheet, leave the model alone. That is the
  document-side counterpart of `VersionedSchema` / `SchemaMigrationPlan`,
  and an `xsl:package` version pairs naturally with a schema version.

**Four hazards, in severity order.**

**1. A stylesheet is ONE-WAY, and `save()` needs the inverse.** XSLT is
Turing-complete, so nothing about a read transform yields a write
transform. Three honest options, and the choice should be explicit
rather than discovered:

  (a) two stylesheets, read and write, kept consistent by hand — the
      classic bidirectional-transformation problem;
  (b) restrict the read transform to an invertible subset (a LENS, in
      Foster et al.'s sense), where the get/put laws hold by
      construction;
  (c) **reads go through the stylesheet; writes go to the underlying
      form directly.**

(c) is cheapest and fits §10's contract: a write already does not name a
position, so it need not name a surface shape either. The asymmetry is
admitted rather than hidden. Take (c) unless a measured need appears.

**2. Identity must be PROPAGATED, not derived.** A transform produces a
new tree with new node identities (§7's third hazard again). So
`PersistentIdentifier` cannot come from surface node identity: the
stylesheet must carry the underlying element's stable id onto the
surface element. That makes §8's stable-id requirement load-bearing for
a third time — and it is checkable, as a law of the same family as §8's
round-trip law: *every surface element that maps to a model instance
carries its underlying element's id.*

**3. Cost.** A whole-document transform per fetch is O(document) per
query — §6's argument against streaming updates, in a different costume.
Mitigations in order: the transform is pure, so memoise on
`(stylesheet, revision)`; scope the initial context to the include point
being fetched (§7) rather than the document root; use modes so a
projection touches only what it declares.

**4. Predicate pushdown gets HARDER, not easier.** §12.2 becomes
`#Predicate` over the surface composed with the inverse of the
stylesheet, which in general is not available. Practical answers:
evaluate the predicate on the surface after transform (correct,
O(document)), or restrict pushdown to properties with a DECLARED direct
correspondence to an underlying path — a small table saying "this model
property is that XPath", which is exactly the subset where translation
is mechanical.

**Recommendation.** Adopt stylesheets for the read/surface direction and
for multiple projections; keep writes on the underlying form (option c);
declare property→XPath correspondences for the subset that needs
pushdown; accept in-memory filtering for the rest.

## 9. The cross-engine divergence this exposed *(the finding to act on)*

The two engines disagree about whether document order is a primitive.

- `docs/navigator-protocol.md`, under "Derived model operations — DO NOT
  reimplement these": *"Document order, identity, axis traversal —
  derived from the [required primitives]."*
- `swift-xml-vocabularies/Sources/XDM/Node.swift:52` makes
  `documentPosition: Int` a **required** primitive, arguing explicitly
  against deriving it: *"deriving it costs a tree walk per comparison and
  document order is consulted constantly — every path step sorts by
  it... A backend that cannot supply it cheaply will be slow in a way no
  amount of evaluator cleverness fixes."*
- `docs/design-indexed-navigator.md` is a third position (pre/post
  numbering, which renumbers on any insert).

**Consequence for lazy expansion.** A per-include-point incrementally
expanding backend is cheap under the CL protocol (order is structural)
and expensive under the Swift one (expansion inserts mid-document and
shifts every position after it). There is a correctness trap underneath:
while a point is unexpanded, `//section` silently misses every section
inside it — the same failure shape CLAUDE.md records for the `code-query`
undercount.

**And Swift has already made the equation the CL spec refused to make.**
`Sources/XDM/PieceDocument.swift:221` and `Scaffold.swift:289` both read
`public var documentPosition: Int { index }`. The CL side's §4.5 rests on
"nothing in the engine compares record indices for order", and §6.8 keeps
`document-order = index-order` behind a `pd-edited-p` guard as a *future*
fast path. In Swift it is not a fast path — it is the only order there
is. So a CL-style nursery record, appended past the base count, would
sort after the entire document. **The CL mutation design cannot be ported
to Swift as-is**, and option 1 below is not a choice there but a
consequence.

**Ways out, cheapest first:**

0. **Make the COMPARISON the requirement, not the integer.** Require
   `func precedes(_ other: any XDMNode) -> Bool`, with `documentPosition`
   demoted to an optional hint and a default implementation that compares
   the ints. `TreeNode` / `SliceNode` / `PieceNode` keep their `Int`, so
   the evaluator's sort cost is unchanged today, and a mutable backend
   can supply a structural comparator with a per-extent cache — which is
   what CL's `*document-order-index*` already is. This is the only option
   that reconciles the two engines without declaring one of them wrong:
   *the comparison is primitive, the integer is a backend affordance.*
   `docs/navigator-protocol.md` should say the same from its side.
1. **Lazy until first query, then materialise and number once per
   revision.** Keeps the cheap `Int`, keeps "don't realise the full DOM
   until asked", loses only incrementality. **Forced, not chosen, for any
   Swift backend that keeps `documentPosition` as a stored requirement.**
2. Gapped numbering — leave position gaps at include points. Works until
   a gap fills.
3. An order-maintenance structure. §6.2 names the migration path
   ("Fenwick tree keyed by physical index. Crossover: measured, not
   predicted"), and §1275 says **do not build it until a measurement
   names the crossover**. That instruction covers this case too.

Precedent for the laziness discipline: `AccumulatorStore` is already
lazy, memoised, per-tree and invisible to semantics. Lazy expansion
memoised per `(revision, include point)` is the same discipline and
stable within a query for the same reason. The set of include points a
query touched is also, free, its dependency set.

## 10. Order: maintained in the backend, observed in the front end

The mechanism is backend — physical indices, run contiguity, regional
rebuild, Fenwick-if-measured — and §4.5's "no virtual index" means the
front end never sees or compares one.

But **document order is semantic, not a storage concern**, and it is
observable: every path expression returns nodes in document order,
deduplicated, and `<<`/`>>` are defined on it. For this project's actual
workloads — legislative-document extraction, manuals, training matrices — order *is* the
data; a procedure with reordered steps is a wrong procedure.

**The contract: the front end sends content, never position.** It says
"here's some new data" and the backend files it at a schema-legal
position. Two consequences worth stating:

- The front end becomes *unable to express an invalid document*, because
  it never names a position. Validity becomes a property of the
  insertion-point resolver rather than a check run afterwards. That
  resolver must be schema-aware — `xs:sequence` makes element order a
  validity constraint — which is where
  `design_schema_aware_sax_builder` already points.
- **SwiftData owns its schema; it does not own order.** `VersionedSchema`
  and `SchemaMigrationPlan` are solid and should be used. But SwiftData
  collections are conceptually unordered and relationship ordering is
  unreliable, so order must be re-derived from the document on the way
  back, never trusted from the store.

One caution: order is not *mutable* from the front end, but it still
*changes* — the backend files an item at position 3 and a row appears
mid-list. The observable must still publish order changes. What has been
eliminated is **reconciliation**: no optimistic reorder to roll back, no
merging competing orders, no last-writer-wins on position. That is the
real saving.

## 11. Naming: three claimants on "snapshot"

| term | meaning | owner |
|---|---|---|
| `fn:snapshot` | detached copy of a node *with ancestors and attributes* | XSLT **3.0 §18.4** (4.0 §20.4); 4.0's §19.9 depends on it |
| "a fully-expanded document" | the materialised projection | this design |
| `DataStoreSnapshot` | value type crossing the store boundary | SwiftData |

The first is 3.0, not 4.0 (§2.4's correction), and the CL engine already
implements it — so the collision is present now rather than pending. The repo already has a word for the second:
**flatten** (§6.4 "Flatten semantics", §6.5 "Identity across flatten").
Use it.

And separate **realised** from **serialised**. `PieceDocument`'s stated
point is that "this IS the map shape the engine reads, so stage B
consumes stage A's output with no serialise and no reparse between them."
A serialised flatten discards that and buys a reparse. Realise to a
piece-document for use; serialise only at a persistence or transport
boundary.

## 12. Open

1. **Is any placement content-derived?** This decides whether `pd-move`
   has a consumer. §5 excludes it for "no consumer; expressible as
   copy+delete; zero-copy move within one document is a link rewrite and
   can be added". Drag-to-reorder was claimed as the consumer and
   withdrawn — the front end cannot reorder (§10). What survives: if a
   schema-legal position or an ordering field depends on a *value*, then
   editing that value forces a re-file, which is a move. Under
   copy+delete that churns identity (§4.8: inserted nodes are copies).
2. **`#Predicate` → XPath translation** for `DataStoreFetchRequest`, or
   fetch-then-filter in memory. The one genuinely new integration cost.
   Sharpened by §3.1: the descriptor arrives unevaluated and Apple's own
   sample store ignores it entirely, so this is not plumbing — it is the
   difference between a store that scales and one that materialises the
   document on every query. Sharpened again by §8bis.4 if a stylesheet
   mediates the surface form. The tractable subset is a declared
   property→XPath table; everything else filters in memory.
3. **Where the three laws land — three homes, not one.** An earlier draft
   put the round-trip law in `tools/mutation-differential.lisp` beside
   `nested-insertion`. Wrong: `extract-then-expand ≡ identity` depends on
   the resolver, XPointer shorthand, namespace carriage and `xml:base`
   fixup, none of which the mutation substrate owns — it belongs in an
   **XInclude** differential (§8.2's conformance corpus is the natural
   home), with `nested-insertion` as the substrate leg it calls. The
   id-propagation law (§8bis.2) is a **stylesheet** law and belongs in an
   XSpec suite over the mapping stylesheet, cross-engine. Putting all
   three in the mutation differential makes that suite a junk drawer and
   ties an XInclude regression to a `pd-*` skip count.
4. **Which inverse strategy for writes** (§8bis.1): two stylesheets, a
   lens, or writes straight to the underlying form. Recommended (c),
   undecided.

## 13. Sequencing — two consumers, two sequences

Orthogonal to 4.0 conformance work, which proceeds unaffected — none of
this touches the evaluator. And per §1bis, **nothing here is one
sequence**: the fold consumer and the fragment consumer want different
work in different orders, and an earlier draft had only the second while
naming the first.

### 13.1 The log-based app (fold observation) — the near-term one

It needs no `DataStore`, no mutation substrate and no 4.0. Measured
2026-09-22: no SwiftData, no `@Model`, no `@Observable` anywhere in that
project; storage is the hash-chained append-only log; observation is
`ObservableObject` on a macOS 13 floor.

1. **Record the discriminator as settled** — the LOG owns identity
   (`(device, seq)`). §3's question is answered by the consumer.
2. **Publish a revision from `LogWriter.flush()`** — already the one
   place a cursor advances, already batched. `ObservableObject`, per §6.
3. **A fold projection** holding `(stylesheet, cursor, memoised result)`,
   re-run on cursor advance. **Do not build incremental accumulator
   continuation until a measurement asks for it** — §1275's discipline.
   When it is asked for, it is spec-safe: §19.4 determinism means
   "value after appended events" equals "continue the memoised walk",
   and `Accumulators.swift` is already lazy and memoised per
   `(accumulator, tree)`.
4. **Retire the duplicated fold arithmetic** in favour of the projection.
   This is the payoff: one fold instead of two, and the existing Swift/
   XSLT differential becomes a regression test rather than a permanent
   second implementation.

### 13.2 The document-authoring app (fragment observation) — what the rest of this doc is for

1. Settle §3's discriminator: which side owns identity over time.
2. Implement the mutation substrate. It is specified with a differential
   suite, and `tools/mutation-differential.lisp` is already gate-wired
   with skip semantics (§10 of that spec).
3. Expose cursor + card table as a public revision / dirty-set type.
4. Stable-id guarantee in the model (§8, obligation 1); the extraction
   duals (obligations 2–3) and the round-trip law (obligation 4). If a
   stylesheet mediates the surface form, its id-propagation law
   (§8bis.2) joins the same suite — the model's identity contract has to
   survive every transform that claims to preserve it.
5. Observable store wrapping the current revision; `DataStore.save()` →
   pending update list → append; `fetch()` → pin cursor, run XPath.
6. `#Predicate` translation, or the fetch-then-filter fallback.

## 14. Provenance

| claim | re-establish with |
|---|---|
| 4.0 accumulator section set (§2.3) | `spec-queries:evaluate` over `(spec-document :xslt-40)`, query in §2.3 |
| §19.9 purpose, §19.2 applicability | same, `//section[@id='capturing-accumulators']//p` and `@id='applicability-of-accumulators'` |
| piece table is a log with a cursor | `sed -n '755,790p' src/dom/piece.lisp` |
| Loom log as event source | `sed -n '90,110p' src/xpath-stream/xpath-stream.lisp` |
| XInclude splices / §8.2 | `grep -n 'replace-element-with' src/xinclude/resolver.lisp`; `sed -n '1041,1052p' docs/scaffold-mutation-spec.md` |
| htmx deferred stub | `sed -n '1,30p' src/xinclude/htmx-rewrite.lisp` |
| include loop detection | `grep -n 'loop' src/xinclude/resolver.lisp` |
| shorthand pointer generosity | `sed -n '1,20p' src/xpointer/id-source.lisp` |
| identity ≡ EQ in-place; inserted are copies | `sed -n '572,595p' docs/scaffold-mutation-spec.md` |
| card table; delta-list decision | `grep -n 'card table' docs/scaffold-mutation-spec.md`; §6.2 |
| order derived (CL) vs primitive (Swift) | `grep -n 'Document order' docs/navigator-protocol.md`; `sed -n '52,66p' swift-xml-vocabularies/Sources/XDM/Node.swift` |
| do not build the Fenwick tree | `sed -n '1275,1282p' docs/scaffold-mutation-spec.md` |
| accumulators ported, one simplification | `sed -n '1,25p' swift-xml-vocabularies/Sources/XSLT/Accumulators.swift` |
| `fn:snapshot` is XSLT 3.0 §18.4 / 4.0 §20.4 | `spec-queries:evaluate` for `//section[matches(head,'snapshot','i')]` over `:xslt-30` and `:xslt-40`; `grep -n snapshot src/fn/signatures.lisp` |
| Swift equates document order with index | `grep -n 'var documentPosition' swift-xml-vocabularies/Sources/XDM/*.swift` |
| Swift has no XInclude | `grep -rli xinclude swift-xml-vocabularies/Sources/` (empty) |
| the log-based app uses no SwiftData/Observation | `grep -rli 'swiftdata\|@Model\|@Observable'` over its sources (empty) |
| DataStore is model-generic; sample ignores the descriptor | Apple docs `swiftdata/datastore`; WWDC24 session 10138; verified 2026-09-21 |
| package platform floor | `grep -A3 'platforms:' swift-xml-vocabularies/Package.swift` |
