# Brief: Scaffold Mutation Substrate — spec + tests

**For a fresh session. Deliverable: a SPECIFICATION and a TEST SUITE.
No implementation.**

Written 2026-08-16 by the session that discovered the design. Nothing
here is load-bearing on that session's memory — every factual claim
below carries the command that re-establishes it. Re-verify rather
than trust: this project's own prediction ledger records 0/8 correct
predictions made from recollection versus 5/5 from measurement
(`feedback_prediction_ledger`). Treat this document the same way.

---

## 0. Read first

- `CLAUDE.md` at the repo root — operational rules, non-negotiable.
- **`memory/backlog_slice_scaffold.md` — read this FIRST of the three.**
  It is the design note for the structure you are extending, written
  2026-08-13. It names VTD-XML as prior art in its own title, states
  the scope constraint the 2026-08-16 work violated, and lists a
  payoff that appears never to have landed (§3). The session that
  produced this brief did not read it and reasoned from the
  representation instead — every wrong claim that session made was
  already answered here.
- `memory/backlog_scaffold_mutation.md` — **the design of record.**
  This brief does not restate it; it tells you what to do with it.
- `memory/narrative/cl-packages-2026-08.md`, session 2026-08-16 — how
  the design was arrived at, including two claims that were WRONG and
  had to be corrected. Read the corrections; they are the interesting
  part.

## 1. Session protocol (from CLAUDE.md — follow it)

1. `(authority:check-intent (list :goal :design :substrate ... :rationale ...))`
   before starting. Expect a `:redirect` to open a narrative entry;
   that rule fires on `:goal :design`/`:build` unconditionally, so
   satisfy it by opening the entry, not by re-asking.
2. Open a **new narrative entry** — this is its own arc now, not a
   continuation of `cl-packages-2026-08`. Add it to
   `memory/narrative/map.md`. Update it CONCURRENTLY, including
   false starts.
3. Prefer the image over shell tools. `cg:` / `tgraph:` / `sm:` over
   grep. Log a gap if no tool answers rather than grepping silently.
4. **The gate must stay green.** See §6 — this is the one instruction
   most likely to be violated by accident.

## 2. How this project came to exist — the 2026-08-16 thread

The tree is clean. What had been five tangled working-tree changes is
now seven commits, and reading them **in order** is the fastest way to
understand why this project exists at all — each one is a step in the
argument, and two of them are the argument's conclusion.

    7e82797  fn: fn:snapshot (§19.2) returns its argument unchanged
    92ecbb8  xslt: name AND arity identify an xsl:function (§10.3)
    42935e9  xslt: the static pass materialises a read-only tree …   ← the debt
    f8ff3d5  dom: parse-xml uses the slice scaffold                  ← the pressure
    1cee750  xslt: doc('') resolves in the static pass; AVTs …
    df5ea5d  xslt: package-version grammar is validated (XTSE0020)
    86ba26f  xslt: shallow-copy copies attributes, comments and PIs

The narrative thread through them:

**`f8ff3d5` makes the scaffold the default parser.** That is the
pressure. From this commit on, every stylesheet the engine compiles
arrives as a zero-copy read-only record view rather than a mutable
tree.

**`42935e9` is the debt it forced, and the thing you are here to
retire.** The XSLT static pass — `use-when` pruning and
shadow-attribute substitution — is a tree REWRITE, and you cannot
rewrite a view. The commit resolves that by re-parsing the retained
octets into STP and rewriting *that*. It is correct, it is bounded to
4.8% of stylesheets, and it is a **fallback, not an endpoint**: it
silently switches tree backend mid-compile, so `:source-document` —
what `doc('')` returns — ends up STP while the transform's source is
scaffold. That works only because the engine is navigator-polymorphic.
It is not something to rely on by design. §7 names its replacement.

**`1cee750`, `df5ea5d` and `86ba26f` are the same lesson three times**
and worth reading for that alone: each is a second, worse
implementation of a rule already implemented correctly nearby —
`to-xpath-string` beside `xpath-item-to-string-avt`, a hand-rolled
shallow-copy 600 lines from `exec-copy`. The substrate work you are
specifying is the same failure at the next scale up: an object table,
allocator, nursery and compactor rebuilt inside a runtime that already
has them. Expect it, name it (§4's GC vocabulary), do not rediscover
it.

`7e82797` and `92ecbb8` are unrelated conformance work, listed for
completeness; they touch nothing you will.

Gate at `86ba26f`: xslt30 **1132 pass / 0 fail / 256 skip**. That is
your baseline — see §6.

`git status` will still show a few untracked paths — `SaxonXSLT/`,
`docs/scaffold-parser-architecture.md`, `local-claude.sh`,
`tools/run-tests.sh`. They are unrelated to this project and were left
alone deliberately; do not tidy them.

## 3. Verified facts, with re-verification

Everything below was measured on 2026-08-16. **Re-run before relying
on any of it.** Load `cl-xml-vocabularies/impl` first.

| Claim | Re-verify |
|---|---|
| `piece-document` is a first-class XPath-navigable source, results identical to the scaffold | blit a scaffold subtree via `pb-append-copy`, run `count(//*)`, `//b/string()` over both |
| `pb-blit` is O(records), adopts source buffers zero-copy | transform with `xsl:copy-of`, inspect `(pd-buffers …)` — expect 3 (fresh + scaffold `source` + `decoded`) |
| Edit-as-transform works end to end | `(transform sheet source :result-sink :pieces :finish :raw)` returns a navigable `piece-node` |
| Every element is a contiguous record run | `[sn-index, sn-subtree-end)`; for `<r><a><b>t</b></a><c/></r>` expect r=[1,6) a=[2,5) c=[5,6) |
| The overlay pattern already exists | `sd-ns-declarations` is a hash table **keyed by record index**, sparse |
| Document order is STRUCTURAL, not index-based | `document-order-lessp` compares `node-document-path` (`src/dom/navigator.lisp`) |
| The index is only a CACHE, already mutation-aware | read `*document-order-index*`'s docstring — coverage-verified reuse, rebuild-on-growth, dynamic extent, and it NAMES the uncaught case (node moved in a non-grown tree) |
| `scaffold-document` retains its source octets | `sd-source`, a `(simple-array (unsigned-byte 8))`; re-parses directly via `cxml:parse` |
| STP surface | 431 refs / 21 files; `xslt/builder.lisp` 98, `rdf/rdfxml.lisp` 68, `dom/stp-navigator.lisp` 59 (the last STAYS as interop) |
| Static-feature exposure | 418 of 8764 XSLT30TS stylesheets (4.8%) use `use-when` or a shadow attribute |

## 4. Design decisions already taken

In `backlog_scaffold_mutation.md`. **Do not relitigate them from
first principles — but DO overturn any of them with evidence.** Two
claims in that file's history were already wrong and corrected; a
third is likely.

Settled: two paths (bulk = transform, procedural = overlay); overlay
as sparse index-keyed shadow of the link columns, lazily allocated;
virtual index as a delta list; blittability localised per-subtree via
edit-list intersection; flatten as the single renumbering safepoint;
GC vocabulary throughout (see below).

### 4.1 The Common Lisp correspondence — read this before naming anything

Greenspun's tenth rule, running in the unexpected direction. Not a C
program reimplementing half of Common Lisp, but a **Common Lisp
program reimplementing half of the Lisp runtime**: an object table
with its own identity model (`sd-wrappers`, "EQ is index identity"),
its own allocator (record append), a nursery (the overlay), promotion
(flatten), and compaction.

It is justified for the same reason it is inevitable. The scaffold
exists precisely to avoid one heap object per node — millions for a
3MB docx — so it steps outside SBCL's object model and re-inherits
every problem SBCL had already solved. **The design conversation that
produced this brief arrived at nursery/promotion/write-barrier from
first principles, without using the words.** Do not repeat that. Use
the vocabulary, and then use the solutions that come with it.

### 4.2 Prior art

| Body of work | What it gives you | Where it already is in this codebase |
|---|---|---|
| **VTD-XML** (Ximpleware) — non-extractive parsing: offset/length token records + location cache; `XMLModifier` accumulates insert/delete/update against BYTE RANGES and applies them at `output()`; `getElementFragment()` yields an element's byte extent | The existence proof that a read-only offset index CAN be mutated. Its model is deferred byte-range edits, then output, then re-parse to navigate | The scaffold **is** a VTD-shaped index. But we have no byte extents and don't need them: `[sn-index, sn-subtree-end)` is a contiguous RECORD run, so our modifier is record-level, one layer up |
| **Piece table** (Bravo → MS Word → VS Code) — immutable original buffer + append-only add buffer + a sequence of pieces | The exact structure of `piece-document`. Also its known problems: piece **list** vs piece **tree**, coalescing, undo via piece snapshots | `piece-document` is literally this — buffer vector, per-record `(buffer, off, len)`, `pd-append-fresh` as the add buffer |
| **Fenwick / order-statistic trees** | O(log n) mapping from physical index to logical position under insert/delete, with O(log n) update | Nothing yet. This is the answer to §5.2–5.3 when the flat delta list stops sufficing |
| **Smalltalk-80 object table** — handle indirection so objects can move without invalidating references | Identity survives compaction | `sd-wrappers` **is** an object table. See §4.4 |
| **Generational GC** — nursery, promotion, write barrier, card table / remembered set, safepoint, forwarding pointers | Nearly every mechanism this project needs, already named and solved | `*document-order-index*`'s dynamic extent is a safepoint discipline, arrived at without the name |
| **React's virtual DOM** — shadow tree, diff, reconcile | The shape, but **the motivation differs and that matters.** React's VDOM exists because crossing to the real DOM is expensive. Here nothing is expensive to *touch*; insertion is O(N) shift and renumbering breaks identity. So reconcile (flatten) is OPTIONAL for us — you may read through the overlay indefinitely | — |
| **Persistent structures** (Okasaki) — structural sharing, path copying | The transform path's cheapness | `pb-blit` shares BUFFERS zero-copy. A fuller version would share record RUNS too |
| **OT / CRDTs** — position mapping under concurrent edits | **Adjacent, and deliberately NOT imported.** Single writer, no concurrent merge. Do not take on that complexity | — |

**VTD-XML is the load-bearing row, and worth reading up on if it is
new to you.** It is not one citation among eight — it is the one that
falsified the claim this project was nearly built on.

XimpleWare's VTD-XML (Jimmy Zhang; Java, with C and C# ports) parses
*non-extractively*: the document stays in its byte buffer and the
parser builds an index of token records — offset, length, depth, token
type — plus a location cache for hierarchical navigation. `VTDNav`
navigates that index; `AutoPilot` runs XPath over it; `XMLModifier`
edits it. That is the scaffold's architecture, arrived at
independently, which is why the correspondence is worth having in
front of you.

The part that matters here is `XMLModifier`. It never mutates the
index. It accumulates insert / delete / update operations against byte
ranges and applies them when the document is written out. Navigating
the modified document means parsing the output again.

The history, because it is the most useful thing in this section, and
because of where the knowledge actually came from:

The correspondence was drawn by an EARLIER session and written down —
`backlog_slice_scaffold.md` is titled "(VTD-XML family)" and names it
as prior art in its third paragraph. David read up on VTD-XML off the
back of that note, which is how he knew about `XMLModifier`. On
2026-08-16 a later session (no memory of the earlier one, and it did
not read the file) diagnosed the scaffold's read-only-ness as "there
is no mutation to add to a view"; commit `42935e9` follows from that
premise. David supplied the counter-example from his reading and the
premise did not survive it. What actually fails on a view is *in-place
tree surgery* — no node objects to relink — a far narrower claim, and
deferred editing has decades behind it.

Note the shape of that: the correct answer was in the memory system,
catalogued in `MEMORY.md` under a name that matches the structure
being reasoned about, and the reasoning went around it. The knowledge
survived only because a human had read the note. **Read
`backlog_slice_scaffold.md`.**

Two things survive the correction and two do not, all four recorded in
`backlog_scaffold_mutation.md`. Most usefully: VTD's model does not
avoid a re-parse either, so `42935e9` and a literal VTD port differ in
*which representation survives*, not in whether a parse happens. And
we do not need VTD's byte extents (`getElementFragment`), because
`[sn-index, sn-subtree-end)` already gives a contiguous **record**
run — the same operation one layer up, on a structure we already have.

The generalisable lesson, and the reason this is in the brief rather
than a footnote: **the wrong claim came from reasoning about what the
representation implies, instead of checking what had been built over
it — here and elsewhere.** Two more instances landed the same day
(`1cee750`, `86ba26f`, §2). Expect to make this mistake; go and look.

### 4.3 Our coined terms, and the real names

The conversation that produced this design coined terms before knowing
the established ones. **Prefer the right-hand column in the spec**; the
left-hand column appears in `backlog_scaffold_mutation.md` and the
narrative, so both are given for traceability.

| Coined here | Established name |
|---|---|
| overlay | nursery / young generation; a delta layer |
| flatten | collection + compaction (and promotion) |
| mutation harness | mutable overlay / editable view |
| delta list (insertion index + item count) | position mapping; an order-statistic index |
| virtual index | logical position, as against physical index |
| blit | structural sharing / bulk copy of a record run |
| record run `[sn-index, sn-subtree-end)` | subtree span (VTD's byte-level analogue: element fragment) |
| edit-list ∩ `[start, subtree-end)` | card table / remembered set query |
| recording an edit | write barrier |
| overlay-clean flag | **superseded** — the card-table query is strictly better, being per-subtree rather than global |
| "nothing moves inside a transform" | safepoint |

### 4.4 One import that resolves the identity hazard — verify it first

`backlog_scaffold_mutation.md` records identity-across-compaction as
the hazard to design against, and leaves it open (tombstones, or
invalidate everything at a safepoint). The GC literature has a third
answer this codebase can already implement: **forwarding**.

Measured 2026-08-16, and re-verify before relying on it:

- `slice-node` is `(document, index)` with `index` a **mutable slot**;
- `sd-wrappers` memoises one handle per record — an object table;
- repointing a handle's index leaves it `EQ` to itself, and every
  accessor follows the new index (`local-name` tracked the move).

So flatten can renumber and STILL preserve identity, by rewriting each
surviving handle's `index` and permuting `sd-wrappers` to match — the
move a compacting GC makes when it updates its object table. The
consequence is large enough to state plainly: **EQ-keyed memos survive
flatten untouched** (their keys are the handles, which do not change),
while only INDEX-keyed caches need permuting or dropping.

The spec must still decide whether to do this, but "compaction
necessarily invalidates identity" is false here, and any spec that
assumes it is solving the wrong problem.

## 5. What the SPEC must answer

These are open. The spec's job is to close them, with reasons.

1. **Edit operations in v1.** Minimum for the first consumer (§7).
   Insert, delete, replace-content, rename? Which are primitive?
2. **Delta list vs piece tree.** A flat sorted delta list is O(E);
   nesting (insertion into an already-inserted fragment) is where it
   stops sufficing. State the crossover and the migration path.
3. **Two coordinate systems.** Existing nodes shift by prefix-delta;
   inserted nodes need `virtual = insertion_point_virtual +
   offset_within_fragment`. Specify composition under nesting.
4. **Flatten semantics.** THREE options, not two: tombstones (indices
   stable), renumbering-and-invalidate, or **renumbering with
   forwarding** (§4.4 — rewrite handle index slots, permute the object
   table). Choose with reasons. If renumbering without forwarding,
   enumerate every node-keyed cache and memo that must be invalidated
   and say how the safepoint is enforced rather than hoped for.
5. **Identity across flatten.** State what `is` means for a node that
   survives a flatten. Note §4.4 first: identity loss is a CHOICE
   here, not a consequence — `slice-node`'s index is mutable and
   `sd-wrappers` is an object table, so forwarding is available. A
   spec that treats identity loss as forced is solving the wrong
   problem.
6. **Interop boundary.** What STP retirement requires, sequenced. The
   binding constraints are the boundaries: `cxml`'s builder produces
   STP at parse; `fn:doc` / `parse-file-with-base-uri` hand it out;
   `stp:serialize` on the way out.

7. **Should stylesheets be scaffold-parsed at all?** — and this may be
   the most important question here. `backlog_slice_scaffold.md`
   scopes the design **"Source-side ONLY … result trees are built, not
   parsed; the scaffold serves the input document and fn:doc loads."**
   Commit `f8ff3d5` makes `parse-xml` scaffold-backed GENERALLY, which
   exceeds that scope: a stylesheet is not a source document in this
   sense, because the compiler REWRITES it (`use-when` pruning, shadow
   attributes). The break `42935e9` patches is that scope violation
   surfacing, and the constraint predicting it was written down two
   days before it happened.

   So decide explicitly, and say which: (a) stylesheets go back to a
   mutable parse and the scaffold stays source-side, (b) the mutation
   substrate is precisely what makes scaffold-parsed stylesheets
   legitimate and the scope constraint is superseded, or (c) something
   else. `42935e9` currently implements neither — it is a patch that
   lets the violation stand.

8. **Is "document order = offset order" worth implementing?**
   `backlog_slice_scaffold.md` lists it as payoff 1: "a node IS its
   token index, so document-order sorting is integer comparison — the
   entire document-order-index machinery … evaporates for source
   nodes; `is` = index equality; generate-id = the index printed."
   Measured 2026-08-16: `document-order-lessp` is STRUCTURAL
   (`node-document-path`), and no slice-node specialisation was found.
   **The payoff appears never to have landed — verify that before
   believing it.** It matters here twice over: it is a missed
   optimisation, and the entire virtual-index design (§5.3) presumes
   index order is worth preserving. If the fast path was never built,
   ask whether the delta list is buying back something the codebase
   never had.

## 6. What the TESTS must do — and the gate

**Precedent to follow:** `tools/scaffold-differential.lisp` and
`tools/piece-differential.lisp`. This project tests a new
representation DIFFERENTIALLY against a trusted one. Do that.

Core laws to express (not an exhaustive list — derive more):

- `read(overlay(doc, edits))` ≡ `read(flatten(overlay(doc, edits)))`
  — the overlay is invisible to every reader.
- `read(overlay(doc, edits))` ≡ `read(transform_equivalent(doc, edits))`
  — the two paths agree, which is what makes them complementary
  rather than rival.
- Document order under an overlay ≡ document order after flatten.
- A subtree the edit list does not intersect is still blittable, and
  the blit result is byte-identical to the unedited case.
- Identity: EQ-is-index survives every operation except flatten, and
  flatten's effect on identity is whatever §5.5 specifies.

**GATE DISCIPLINE — the instruction most easily violated.** The gate
(`tools/verify-everything.lisp`) is currently GREEN and must stay
green. There is no implementation, so conformance tests written
against this spec WILL fail. Decide explicitly, and record the
decision in the narrative:

- keep the suite OUT of the gate until implementation lands, or
- wire it in with explicit pending/skip semantics that the gate
  tolerates (the XSLT30 driver's skip handling is the precedent).

Do not wire failing tests into a green gate and call it red-for-now.

## 7. First consumer (do not build it — specify against it)

The XSLT static pass as a **filtered blit** into a piece-builder:
copy the record run, omit `use-when=false` sub-runs, substitute shadow
attributes. It retires the STP materialisation currently in
`apply-static-exclusions`, exercises edit-shaped semantics without
needing general edit ops, and is bounded to 4.8% of stylesheets.
`pb-walk-copy` has the per-node shape a filtered variant needs.

Specify so that this consumer is expressible. If it is not, the spec
is wrong.

## 8. Definition of done

1. A spec document under `docs/`, answering every question in §5.
2. A test suite expressing §6's laws, running, with its gate posture
   decided and recorded.
3. A narrative entry, opened first and updated throughout, including
   what you got wrong.
4. `backlog_scaffold_mutation.md` updated where the spec supersedes
   it, with corrections marked as corrections.
5. The gate still green, and you have said so with the numbers.

Explicitly NOT done: any implementation of the overlay, delta list,
or flatten.
