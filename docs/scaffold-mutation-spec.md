# Scaffold Mutation Substrate — Specification

<!-- audience: contributor -->

**Status:** specification + differential test suite, 2026-08-16. **No
implementation.** Executable half: `tools/mutation-differential.lisp`
(wired into the gate with skip semantics — §10). Design of record it
supersedes in places: `memory/backlog_scaffold_mutation.md` (each
supersession is marked there as a correction). Brief it answers:
`docs/scaffold-mutation-brief.md`. Narrative:
`memory/narrative/scaffold-mutation-spec-2026-08.md`.

Every factual claim below was measured in the image on 2026-08-16.
The measurement is given beside the claim; re-run it before relying
on it (`feedback_prediction_ledger`: 0/8 from recollection, 5/5 from
measurement).

**Reviewed 2026-08-16** (`docs/scaffold-mutation-review-brief.md`;
narrative `scaffold-mutation-review-2026-08`). Blocks marked
**▶ CORRECTION (review 2026-08-16)** are where the review found the
text wrong, each with the evidence; **▶ REVIEW NOTE** marks a claim
that stands with a qualification. Every decision in §6 stands; the
corrections change consumers named, one rebuild rule, one attribute
rule, and two overstatements. Suite after the review's law edits:
**91 / 0 / 11**.

---

## 0. The one-paragraph version

The engine has two record/buffer document representations: the
**scaffold** (`scaffold-document`, a zero-copy parse-side view over
its source octets) and the **piece-document** (a result built as
records over a *vector* of buffers, adopting scaffold buffers
zero-copy). They already share a layout — one record per node, dense
i32 link columns, contiguous subtree runs — and the piece-document
already has every mechanism a mutable document needs that the scaffold
lacks: multiple buffers, a fresh-bytes buffer, growable columns and
caches, and a side-table precedent for records that cannot join a run
(`late-attributes`). So: **the scaffold stays read-only and
source-side, exactly as `backlog_slice_scaffold` scoped it; the
mutable document is a piece-document; a scaffold enters edit mode by
one whole-document blit (54 ms for 160k records, zero content copies).**
Edits then write links **in place** into the private piece columns;
new records land in a **nursery** at the end of the columns; a sorted
**card table** of "parent whose child list changed" indices answers,
per subtree, whether its record run is still contiguous — the three
index-scanning fast paths consult it and fall back to link-walking when
it says dirty. Document order needs no virtual index: it is structural
already, cached per extent already, and nothing in the engine ever
compared record indices for order (verified). Read extents are the
borrow discipline: every edit is refused while a `*document-order-index*`
extent is live (a runtime `RefCell`, not a hope). Collection is
**regional and fractal**: a run is document-shaped, so `pd-rebuild`
re-blits ONE dirty run into a fresh contiguous block and splices it in
— that run is clean again while its ancestors stay dirty until they
are rebuilt in turn; the root is just the largest run (what the
backlog called "flatten" — not a separate entity here).
**Forwarding is opt-in** (`:forward`): the substrate rewrites the
handles the caller asks it to and returns the old→new map otherwise —
identity across a rebuild is a per-purpose choice, and v1's two
consumers never rebuild at all. The first consumer is the XSLT
static pass as a **filtered blit** into a piece-builder, which retires
commit `42935e9`'s re-parse-into-STP and its mid-compile backend
switch. The second, discovered by measuring the STP surface, is
XInclude — replace-an-element-with-a-fragment, recursively — which is
the nested-insertion case the backlog worried a flat delta list could
not express, and which the in-place design handles as an ordinary edit.

---

## 1. Scope

**Specified:** the edit model over the record/buffer substrate; its
API (names the test suite probes for); its laws; rebuild and identity;
the first consumer (filtered blit) and the second (XInclude); the
sequencing of STP retirement; the gate posture.

**Not specified, and deliberately deferred with reasons (§13):** buffer
compaction; piece→piece zero-copy blit; undo/snapshots; concurrent
writers; a virtual index / order-statistic tree; the
`document-order = index-order` fast path (a separate, guarded
optimisation — §6.8).

**Not done, by the brief's definition:** any implementation of the
overlay, nursery, card table, rebuild, or filtered blit.

---

## 2. The substrate as it exists — measured

Load `cl-xml-vocabularies/impl`; `nav` = `CL-XML-VOCABULARIES/DOM`.

| Fact | Measurement (2026-08-16) | Re-verify |
|---|---|---|
| A node is a record; an element's descendants are the CONTIGUOUS run `[i, subtree-end)` | `<r><a><b>t</b></a><c/></r>` → r=[1,6) a=[2,5) b=[3,5) c=[5,6); kinds (0 1 1 1 3 1); parents (-1 0 1 2 3 1) | `sn-subtree-end` over each `scaffold-node` |
| `slice-node`/`piece-node` are `(document, index)` with BOTH slots writable | `sb-kernel:dsd-read-only` NIL for both slots of both structs | `(sb-kernel:dd-slots (sb-kernel:find-defstruct-description 'nav::slice-node))` |
| Forwarding works: repoint index 2→5, handle stays EQ, EQ-memo answers, `local-name` follows ("a"→"c"); the wrapper TABLE does not follow by itself | verified | law `identity-and-forwarding-preconditions` (runs in the gate) |
| `pb-append-copy` of a scaffold subtree adopts buffers zero-copy | 3 buffers; buffers 1 and 2 `EQ` `sd-source`/`sd-decoded` | `(pd-buffers (pn-document root))` |
| XPath over a blitted piece-document ≡ over the scaffold | count(//*), string(//b), @id, comment, PI, `namespace-uri-for-prefix` all equal | law `blit-of-unedited-subtree` (54 subtrees, in the gate) |
| Edit-as-transform works: `(transform sheet scaffold :result-sink :pieces :finish :raw)` → navigable `piece-node` | @id changed; text/comment/PI intact | law `transform-path-agrees-with-oracle` (8 shapes, in the gate) |
| …but shallow-copy REBUILDS every node into the fresh buffer; only `xsl:copy-of` blits | shallow-copy result: 1 buffer; with one `copy-of` template: 3 buffers, that subtree's content-buffer = 1 | inspect `pd-content-buffers` |
| `sd-ns-declarations` is a sparse hash keyed by record index | one key for one declaring element | `hash-table-keys` |
| `document-order-lessp` is STRUCTURAL (`node-document-path`); `document-order-index` is an EQ-hash walk; NO slice/piece specialisation | source read + `who-calls`: order machinery is reached only from `sort-into-document-order` (← apply-step, apply-descendant-qname-step, set ops) and `eval-node-comparison` | `sb-introspect:who-calls` |
| Index contiguity has exactly THREE consumers | `who-calls 'sn-subtree-end` → `string-value (slice-node)`, `slice-matching-descendants` (← `apply-descendant-qname-step`), `pb-blit` | same |
| Evaluator fast paths dispatch on `slice-node-p` only; piece-nodes read generically | `who-calls 'slice-node-p` → apply-step, apply-descendant-qname-step, pb-append-copy, pb-walk-copy, node-source-octets, validate-result-or-fail | same |
| Whole-document blit cost | 2.0 MB / 160,002 records: scaffold-parse 86 ms, `pb-append-copy` of the document element 54 ms, 6 qnames interned | synthetic `<w:p>` document, `get-internal-real-time` |
| `piece-document` already has: buffer vector, `pd-append-fresh`, growable columns, growable `pd-wrappers`, `late-attributes` side table, name interning | source | `src/dom/piece.lisp` |
| `scaffold-document` has: 2 buffers selected by flag bits, FIXED caches sized at `finish-scaffold` (`sd-wrappers` a simple-vector); LOCAL names and prefixes always sliced from `source` (the URI may slice `decoded` under flag bit 1) | source | `src/dom/scaffold.lisp:32-67, 126-132, 738-744` |
| STP surface, structurally | 293 call edges / 109 project fns / 34 STP fns; by file: xslt/builder 75, rdf/rdfxml 57, dom/stp-navigator 28, sparql/results 24, xinclude/resolver 22 + htmx-rewrite 20, xquery/eval 18, dom/piece 13, xslt/static-exclusion 7 | `who-calls` over `CXML-STP` exports (cg:build filters callees to project packages — a logged tool gap) |
| STP MUTATION demand, whole engine | 15 edges: `copy` 6, `detach` 3, `delete-child` 2, `replace-child` 2, `remove-attribute` 1, `insert-child-after` 1 | same, filtered |
| Static-feature exposure | 418 / 8764 XSLT30TS stylesheets (4.8%) — NOT re-measured this session (survey-scale); the pre-check `stylesheet-uses-static-features-p` bounds the cost regardless | `tools/xslt30-survey.sh` |

The textual count the brief carried (431 refs / 21 files) and the
structural count above differ in method, not story: the same three
clusters lead, and two more the textual count did not name — XInclude
and SPARQL results — appear as READ-side callers.

---

## 3. The consumers, from evidence

The 15 mutation edges resolve to exactly two SOURCE-side consumers and
some result-side plumbing:

| Caller | STP ops | Shape | Disposition |
|---|---|---|---|
| `xslt::apply-static-exclusions` + `apply-shadow-attributes` | copy, detach, remove-attribute, (setf attribute-value), make-builder | **prune subtrees + rewrite attributes**, on a COPY ("the tree belongs to the caller") | **first consumer** — filtered blit (§8.1) |
| `xinclude::replace-element-with` ← `expand-one` | delete-child, insert-child-after, copy; then RECURSES into the substituted subtree | **replace an element with a fragment from another document, nested** | **second consumer** — `pd-replace-children` (§8.2) |
| `xslt::insert-into-current`, `finish-wrapped-document`, `make-detached-attribute` | replace-child, detach | result-builder wrapper juggling (`_xsl-result`) | retired by the piece sink, not by this substrate |
| `xquery::append-content-to-element`, `serialize-items-for-fn`, `build-htmx-stub` | copy | result construction | piece-builder |

Two things follow. **The edit vocabulary is small:** both real
consumers are "replace a range of children with a fragment" plus
attribute set/remove. Nobody needs rename or arbitrary positional
insert; the derived forms exist for legibility. **Nesting is not
exotic:** XInclude inserts a fragment and then edits inside it. Any
design that makes insertion-into-inserted a special case is solving a
problem the second consumer will hit on day one.

---

## 4. The model

### 4.1 Records, runs, and one new column

A record document is: parallel columns indexed by record — `kinds`,
`parents`, `next-siblings`, `first-children`, `attr-counts`, a name
(slice or interned id), a content slice `(buffer, off, len)` — plus
side tables keyed by record index (`ns-declarations`, `late-attributes`,
`non-inheriting`, the lazy `type-ids`), and one lazily-created wrapper
per record memoised in a wrapper table ("EQ is index identity").

**Invariant R (runs).** In a document with no edit layer, an
element's attributes are `[i+1, i+attr-count]` and its descendants are
the contiguous run `[i+attr-count+1, run-end(i))`, in document order.

**New column: `run-ends`** — one i32 per record, `run-end(i)`, filled
by the blit (which walks every run and knows every end) and by rebuild
(pre-order numbering: end = index after the last descendant). Today
`sn-subtree-end`/`pn-subtree-end` DERIVE the end by walking parent
links to a next-sibling. That derivation is correct only while links
are pristine. §4.4 shows the concrete example where in-place editing
breaks it for a CLEAN sibling; an explicit end column is what makes
in-place editing safe, and it makes `subtree-end` O(1) instead of
O(depth) for the fast paths that already use it. Cost: 4 bytes/record
beside the nine columns that exist.

### 4.2 The mutable document is a piece-document

**Decision.** Editing happens on `piece-document` only. A scaffold
enters edit mode through `pd-from-scaffold`: one `pb-blit` of the
document — O(records), no content copied, buffers registered — into a
fresh piece-document whose columns are PRIVATE. Slice-node handles do
not carry across this boundary (they are a different struct type over
a different document); the piece-document hands out its own handles.

**Why, with evidence.**

- The piece-document already carries the mechanisms: N buffers with a
  fresh-bytes buffer (`pd-append-fresh`) for new content; interned
  names (a rename would be a name-id write); growable columns AND
  caches (`pd-wrappers` is adjustable — the nursery is `vector-push-extend`);
  and `late-attributes`, a side table for records that cannot join a
  run — a shipped precedent for exactly the situation an edit creates.
- The scaffold carries none of them: two buffers selected by flag
  bits (`flagbits` bit 0 content, bit 1 uri — local names ALWAYS slice
  `source`, `sn-local` passes `decodedp` NIL); caches are fixed
  simple-vectors sized once at `finish-scaffold`. Making the scaffold
  editable means adding a buffer vector, a name-decoded flag,
  growable caches — i.e. turning it into a piece-document.
- **Fragments come from other documents.** XInclude inserts the
  included document's content; a UI pastes. Only the piece-document
  can ADOPT a foreign scaffold's buffers zero-copy
  (`pd-register-scaffold`); a scaffold overlay would copy every
  inserted byte into `decoded`. Insertion of foreign content is the
  defining operation of a mutable document, and it decides which
  representation hosts mutation.
- Both real consumers hand back a NEW tree anyway (`apply-static-
  exclusions` returns a copy; `resolve-file` serialises the result).
  Neither holds scaffold handles across the edit.
- Cost is measured and bounded: 54 ms for 160k records, ≈0.6× the
  parse; stylesheets (the first consumer's input) are small.

> **▶ DECISION (David, 2026-08-16) — the scaffold stays a meta-DOM.**
> "Scaffold is created from existing streams. If a name can or should
> be derived it may be cached and used as a property, but the core
> memory should be processed as little as possible — the scaffold is
> intended to be a kind of virtual metadata / meta-DOM." So the
> question below is settled by POLICY, not only by cost: the scaffold
> never gains name or content buffer columns. Derived names are
> cached PROPERTIES (the `sd-local-strings` / `sd-uri-strings` caches
> already are exactly this), never core columns. This constrains the
> deferred §12.1 unification — it must reach one record-document
> without pushing buffer columns down into the scaffold's core — and
> it is a second, independent reason the mutable document is the
> piece-document.

> **▶ REVIEW NOTE (2026-08-16) — keystone tested, stands.** The
> cheapest way to give the scaffold a foreign buffer is a per-record
> `content-buffer` column PLUS a `name-buffer` column (local names and
> prefixes are always sliced from `source`, and the URI only leaves it
> under flag bit 1 — a foreign element's NAME bytes live in the
> foreign source) PLUS adjustable caches — i.e. the piece-document
> minus the parts that already exist there. No cheaper route; the
> decision holds. Blit re-measured: 55–60 ms / 160,003 records / 1.8
> MB over three runs (parse 57–76 ms — "≈0.6× the parse" did not
> reproduce, ≈1× here; immaterial). One cost the "why" list omits:
> piece-nodes have no evaluator fast paths (§2, `slice-node-p` only),
> so an edited document reads through the generic methods until
> §12.1 — the price of choosing the piece-document, and the reason
> §12.1 is not optional for long.

**What this preserves.** `backlog_slice_scaffold`'s constraint
"Source-side ONLY … the scaffold serves documents the engine READS" is
kept LITERALLY: the scaffold is never mutated. What is refined is the
sentence after it: documents the engine REWRITES are piece-documents,
and the boundary between the two is a blit.

### 4.3 What "overlay" means now: in-place links + nursery + card table + tombstones

The backlog's overlay was "sparse hash tables shadowing the link
columns, consulted before the dense columns, lazily allocated, so the
read-only path pays a null check". Its purpose was to leave the base
columns pristine. With the mutable document a PRIVATE piece-document
(§4.2), the base columns belong to nobody else — the blit copies
structure and shares only bytes — so there is nothing to protect, and
a direct `(aref parents i)` is cheaper than a null check.

**Decision.** Structural edits write `parents`, `next-siblings`,
`first-children` IN PLACE. Three things ride beside them:

- **Nursery.** New records are appended past the base count with
  `pd-add-record` (the columns are adjustable). A fragment blitted in
  occupies a contiguous block; its `run-ends` are written by the blit.
  `pd-nursery-start` (the base count at blit time) marks the boundary.
- **Card table.** A sorted vector of record indices — one entry per
  *parent whose child list changed*, deduplicated. Insertion under P,
  deletion of a child of P, and adding a NEW attribute record to
  element E each record P (resp. E). Content repoints record nothing.
  `pd-run-dirty-p(R)` = "any card entry e with `R ≤ e < run-end(R)`",
  one binary search. Because a parent's index lies inside every
  ancestor's run and inside its own, and outside every sibling's, this
  single rule dirties exactly the ancestor chain of the change and
  nothing beside it (law `card-table-localises-blittability`).
- **Tombstones.** Attribute removal marks the attribute record
  `kind = 6` (deleted); `attributes` and the attribute fast paths skip
  kind 6; `attr-count` counts slots. No card entry — the run stays
  contiguous and no index scan is misled (descendant scans test
  `kind = 1`, string-value tests `kind = 3`). Subtree deletion is NOT
  a tombstone: it unlinks (parent link → −1, sibling links spliced)
  and records the parent in the card table; the deleted records stay
  physically inside the parent's run, which is exactly why that run
  is now dirty.

**Who consults the card table.** Only the three index-scanning
consumers of contiguity (§2): element `string-value`, the descendant
name-test fast path, and `pb-blit`. Each does: `(if (pd-run-dirty-p n)
<link-walk> <index-scan>)`. Everything else navigates links and never
sees the difference. This is the "fast path degrades PER-SUBTREE" the
backlog wanted, without a virtual index.

`pd-edited-p(doc)` — card table non-empty, or nursery non-empty, or any
tombstone — is the GLOBAL flag; it answers a different question from
the per-run query (§6.8 uses it).

> **▶ CORRECTION (review 2026-08-16) — who consults the card table,
> on the document that is actually mutable.** The three consumers of
> `sn-subtree-end` are the SCAFFOLD's, and the scaffold is never
> edited. On a piece-document, measured (`who-calls`): `pn-subtree-end`
> has ONE caller, `string-value (piece-node)`; `slice-matching-
> descendants` and `slice-matching-attributes` are reached only from
> `apply-descendant-qname-step` / `apply-step` on `slice-node-p`
> nodes; `pb-blit` takes a slice source only (a piece node goes to
> `pb-walk-copy`, a link walk). So in v1 the card table protects ONE
> method. It becomes three when piece-node fast paths (§12.1) or a
> piece→piece blit (§13) land — the design is right for that day; the
> sentence "only the three index-scanning consumers" describes it, not
> today.
>
> **▶ CORRECTION (review 2026-08-16) — why the rule dirties the
> ancestor chain.** "A parent's index lies inside every ancestor's
> run" is FALSE for a nursery parent: its index lies outside every
> base ancestor's `[i, run-end(i))`. The property still holds, by
> MONOTONICITY: a nursery parent exists only because of an earlier
> insertion whose card entry lies inside every base ancestor's run,
> and entries are never removed except by rebuild (whose rule is
> corrected in §4.7). State it that way; the law
> `card-table-localises-blittability` now also asserts a nursery
> element's own dirtiness (see §4.4's correction for why the column
> is what makes that assertion true).

### 4.4 The worked example that fixed the design

Take `<r><a/><b><c/></b><d/></r>`: records r=1, a=2, b=3, c=4, d=5;
runs r=[1,6) a=[2,3) b=[3,5) c=[4,5) d=[5,6). Append `<n/>` as a new
child of `r` after `d`. The nursery record is 6; in place,
`next-siblings[5] := 6`, `parents[6] := 1`. Card table: {1}.

Now ask for `b`'s run with the DERIVED rule (walk parents to a next
sibling): b's next sibling is d = 5 → [3,5). Correct. Ask for `d`'s
run: d's next sibling is now 6 → [5,6)… correct by luck, because 6 is
the first nursery index. Now instead insert `<n/>` after `b`:
`next-siblings[3] := 6`, `next-siblings[6] := 5`. `b`'s derived run
becomes [3,6) — swallowing `d`, which is not b's descendant, and
missing nothing but LYING about extent. Yet `b`'s run is CLEAN by the
card table (its child list did not change; r's did). A clean run with a
wrong extent breaks `pb-blit` silently.

> **▶ CORRECTION (review 2026-08-16) — reproduced in the image on a
> real piece-document** (`<r><a/><b><c/></b><d>dt</d></r>`, nursery
> `n` = 7 appended, `next-siblings[3] := 7`, `next-siblings[7] := 5`):
> `string-value(b)` → `"dt"` (d's text) while `child-nodes(b)` is
> correct; `pn-subtree-end(d)` → 8 (d's run now claims the nursery
> record — the OTHER clean sibling lies too); `pn-subtree-end(n)` → 5
> (walks into base indices, as predicted). Two things the paragraph
> below gets wrong or leaves out: (1) the consumer that breaks is
> `string-value (piece-node)`, not `pb-blit` — pb-blit is unreachable
> from a piece node (§4.3 correction); (2) the STRONGEST reason for
> the column is not the fast paths but `pd-run-dirty-p` itself: with a
> derived end, nursery element n's interval is `[7, 5)` — EMPTY — so
> after n's own child list changes the query answers CLEAN. The card
> table needs `run-ends` for its own correctness. Decision stands,
> strengthened.

Two ways out: shadow the links so the derived rule reads pristine
columns (the backlog's overlay), or stop deriving and store `run-ends`.
The column is smaller, faster for the existing fast paths, needed for
nursery records in EITHER design (a nursery element's derived end
would walk into base indices), and it lets rebuild's output and the
blit's output share one rule. §4.1 chose the column. This example is
law `card-table-localises-blittability`'s reason for asserting the
CLEAN sibling's blit is identical, not just the dirty one's fallback.

### 4.5 Document order — no virtual index

`document-order-lessp` compares `node-document-path`s; edits that keep
links correct keep order correct at zero design cost. Sorting uses
`*document-order-index*`, an EQ table built by one walk per root per
extent, coverage-checked ("a tree that has GROWN … rebuilds"). Under
an edit layer the same code answers correctly; what changes is that
the extent must not span an edit — which it never does (a transform or
evaluation does not mutate its input) — and that a rebuild after
growth is O(N). Nothing in the engine compares record indices for
order (§2). So the virtual index of the backlog would buy back a fast
path this codebase never built (§6.8), while adding a second
coordinate system whose composition under nesting the brief asked to
be specified. **v1 has none.** The card table is a set of physical
indices; nursery records have physical indices; order is structural.
Migration path if a consumer ever needs order-under-edit in O(log E):
a Fenwick tree keyed by physical index carrying +k/−k per edit —
recorded, not built, crossover to be MEASURED against the O(N) rebuild
it would replace.

### 4.6 Ownership before collection: extents as the borrow discipline

The mechanisms above were first named in GC vocabulary (nursery, card
table, compaction, forwarding) because one operation — a whole-
document flatten — was asked to restore contiguity AND keep every
outstanding handle valid at once; forwarding was the price of doing
both in one step. Read as an OWNERSHIP problem the pieces separate,
and the data already fits (David, 2026-08-16 — "choose the management
layer by purpose"; "fractal — collection need not act on the whole
pool"):

| Layer | Discipline | Rust analogue | Here |
|---|---|---|---|
| scaffold | immutable, borrowed for the document's life | `&Document` | as today |
| blit / transform | move + shared immutable byte slabs | move; `Arc<[u8]>` | buffer vector; SBCL's GC is the counter |
| read extent | shared borrow; nothing moves inside it | `Ref` | `*document-order-index*`'s dynamic extent — and inside it `is` = index equality is SOUND |
| edit | exclusive borrow; refused while a read borrow is live | `RefMut` — checked at runtime, `RefCell` | **every edit op**, rebuild included, checks the extent (law `edits-refused-inside-read-extent`) |
| procedural editing, by purpose | see below | | |

The procedural layer is where the choice lives, and it is PER PURPOSE:

| Purpose | Handles held across edits? | Idiom | v1 |
|---|---|---|---|
| static pass, XInclude | no — a new tree is handed back | consume-and-produce (a move) | rebuild-as-move; no forwarding, no compaction needed |
| long-lived editing (UI) | yes | generational arena, or forwarding on request | forwarding OPT-IN via `pd-rebuild … :forward` |
| undo / versions | yes, across versions | persistent structure | deferred (§13) |

**Hybrid decision:** the substrate offers `rebuild` as a pure function
of a run (§4.7) and, optionally, forwards the handles the caller
passes it. v1's two consumers sit in the first row and never call it.

#### 4.6.1 Per-run borrows — the fractal extent

Rust's checker is hierarchical by construction: ownership is a tree,
a `&mut` of a value excludes borrows of any PART of it, borrows of
DISJOINT parts coexist, and the same rules hold at every level. It
sees that structure only through fields, not indices — which is why
`split_at_mut` exists. Our ownership tree is the document tree and its
parts are runs, so the same discipline is available at run
granularity; we do at runtime what the checker does statically
(David, 2026-08-16: "add per-run borrows for a fractal extent").

**Borrows.** A borrow is `(document, node, kind)`, kind ∈ {read,
edit}, covering the node's LOGICAL subtree — the node, its
attributes, and everything reachable by child links, including
nursery blocks. Logical, not the physical interval: after an
insertion the subtree's records are no longer one interval (the
nursery lies outside `[P, run-end(P))`), so containment is ancestry.
On a run the card table says is clean, ancestry ≡ interval
containment, and that is the fast test.

**Conflict.** Two borrows conflict iff at least one is an edit and
their covers intersect — i.e. one node is an ancestor-or-self of the
other. Siblings' subtrees are disjoint and never conflict by cover.

**Write sets.** An edit borrows what it writes, and a splice writes
outside the edited run:

| Op | Writes | Edit borrow |
|---|---|---|
| `pd-replace-children P from to with` | P's child links, the previous sibling's next-link, the replaced runs (unlinked), the new block (fresh, unborrowable) | subtree(P) — the parent whose child list changes, i.e. the card-table key |
| `pd-set-attribute` / `pd-remove-attribute` on E | attribute records inside E's run or late/nursery, `attr-count` | subtree(E) |
| `pd-set-content` on N | N's record only | subtree(N) (one record for text/comment/PI/attribute) |
| `pd-rebuild E` | E's old block (staled), the new block, AND the splice record — P's first-child link or the previous sibling's next-link | subtree(E) ∪ {the splice record} |

> **▶ REVIEW NOTE (2026-08-16).** Checked against `pb-append-child`
> (writes the parent's first-child link when the open element has no
> last child, else the previous sibling's next-link) — the table's
> write sets and the directional claim are consistent with the
> columns, and the law's assertions match. What the table does not
> say aloud: `pd-replace-children` takes the COARSE borrow subtree(P)
> although its writes are P's first-child link (only when `from` is
> first), prev(`from`)'s next-link, the doomed runs and the new block.
> Consequence: under a read borrow of Q, NO sibling of Q can be
> inserted or deleted (that is an edit "of the parent"), adjacency or
> not; only edits INSIDE siblings proceed. Rebuild gets the finer
> treatment, replace-children the coarse one — safe, asymmetric, and
> now pinned in law `per-run-borrows`. A finer write set for
> replace-children (`{P iff from is first} ∪ {prev(from)} ∪
> subtree(from..to)`) would relax it and would ALSO break §12.5's
> "document order of parents" ordering (see the note there). §5's
> "edits on disjoint, non-adjacent subtrees proceed" should read
> "edits inside disjoint subtrees; a sibling insertion is an edit of
> the parent". Also: the ancestry test is O(depth) per live borrow per
> edit; live borrows are dynamic extents, few, and the interval fast
> path is exact whenever EITHER the borrowed run or the edited run is
> clean (a clean run has no nursery descendants by construction) —
> acceptable; nothing to add.

So the splice is DIRECTIONAL: rebuilding E writes the record of E's
PREVIOUS sibling (or the parent's first-child link when E is first).
Under a read borrow of Q, rebuilding Q's NEXT sibling is refused (it
writes Q's link record) while rebuilding Q's PREVIOUS sibling
proceeds (it writes the one before it, or the parent's link). Two
rebuilds of adjacent siblings conflict either way (each covers its own
record and one of them writes the other's). This is what a
first-child / next-sibling representation costs, stated rather than
hidden; a doubly-linked layout would make it symmetric at one more
column.

**Rules.**
1. A read borrow is refused while any conflicting edit borrow is
   live; an edit is refused while any conflicting read OR edit borrow
   is live. Refusal signals `borrow-conflict` (the general form of
   `edit-inside-read-extent`).
2. Borrows are dynamically scoped: `(with-read-extent (node) …)`
   takes a read borrow of `node`'s subtree for the body; every edit
   op takes its edit borrow for its own duration.
3. `*document-order-index*` IS a read borrow of the ROOT — the
   coarsest cover, conflicting with every edit. Today's whole-
   document check is therefore the degenerate case of this rule, and
   nothing that binds it needs to change. An evaluator or transform
   that knows its scope is one subtree may borrow that subtree
   instead; nothing in v1 does.
   > **▶ REVIEW NOTE (2026-08-16).** Verified by `who-binds`: bound
   > only by `transform-prepared` and `evaluate-xpath` — a whole
   > transform or evaluation, so this reading is right. It is a
   > borrow of EVERY root: the variable is process-global, so an edit
   > to document B is refused while a transform over document A is in
   > progress. Nothing today edits mid-transform (XInclude's
   > `resolve-file` has no engine callers) so this is a limit, not a
   > defect; a per-document borrow would test membership of the
   > document's root in the index table — but the table is populated
   > lazily by the first sort, so absence is not "not borrowed". Leave
   > as specified; record the limit.
4. Granularity is an IMPLEMENTATION parameter: root-only borrows
   satisfy every law in §7; per-run borrows additionally satisfy law
   `per-run-borrows`. Both are correct; the second admits concurrency.

**What borrows do and do not give.** They give the CORRECTNESS
condition for concurrent edits — two edits with disjoint,
non-adjacent covers cannot observe each other. They do not make the
columns thread-safe: the nursery append (`vector-push-extend` on
shared adjustable arrays) is one shared allocator, as is the wrapper
table. Concurrency therefore needs per-thread nursery blocks or a
lock on allocation on top of borrows — the "wrapper-CAS is the
prerequisite" note in `backlog_map_concurrency`, now with the borrow
discipline as the other half. Not v1.

### 4.7 Rebuild: regional collection, forwarding on request

The layout is FRACTAL: a run `[i, run-end(i))` is document-shaped —
contiguous, self-describing, blittable out as a document — so
collection acts on a run, not on the pool. `pd-rebuild(node &key
forward)`:

1. **Borrow check.** Signal `edit-inside-read-extent` if
   `*document-order-index*` is bound (a transform or evaluation in
   progress). Same check as every other edit.
2. **Blit the subtree by LINKS** into a fresh contiguous block appended
   at the end of the columns (the nursery): kinds, links remapped,
   attr-counts recomputed (late attributes and surviving tombstones
   dissolve — the block is index-clean), name-ids, content slices,
   `run-ends`, side tables rekeyed. Returns `(values new-node old→new
   map)`.
3. **Splice**: the parent's child link (or the previous sibling's next
   link) now points at the new block; the old block is unreachable
   garbage. Card entries inside the old run are dropped; the PARENT
   is recorded (its child list changed) — so the rebuilt run is clean
   while its ancestors stay dirty until they are rebuilt in turn.
   > **▶ CORRECTION (review 2026-08-16).** "Inside the old run" is the
   > physical interval `[E, run-end(E))`, which does NOT contain the
   > card entries of E's NURSERY descendants (their indices lie past
   > the base count). Drop every entry whose record was in E's
   > LOGICAL subtree — i.e. every index in the domain of the old→new
   > map the blit-by-links just built. Otherwise a root rebuild leaves
   > stale entries, `pd-edited-p` stays true, and law
   > `root-rebuild-preserves-reads` ("edit layer gone") fails on any
   > script with a nested insertion — which the seeded random scripts
   > produce.
   Regional cleanliness is exactly what the fast paths want: `//name`
   and `pb-blit` under the rebuilt node run at full speed even though
   the document as a whole is not clean.
4. **Old handles.** The old block's wrappers are ALWAYS visited: an
   unforwarded rebuild sets each `(pn-index w) := -1` (stale — a
   handle must signal, never silently read the garbage block); with
   `:forward`, a live wrapper is instead repointed
   `(setf (pn-index w) new)` and placed at `new` in the wrapper table
   (unreachable ones still go stale). `content-strings` move
   alongside. The returned map is a FUNCTION `old-index → new-index
   | NIL`, so a caller that declined forwarding can remap the handles
   it cares about itself. EQ-keyed structures outside the document are
   never touched by the substrate — their keys are handles.

`pd-rebuild(root :forward t)` is the whole-document case (what the
backlog called "flatten" — not a separate entity here): afterwards no
run is dirty, index order is document order, and every live handle is
EQ to its former self. Dead slots in the columns are
reclaimed only by a root rebuild into a fresh document (or, later, a
free list — §13); buffers are never touched here (buffer compaction
is a separate feature, §13). Cost is O(run), paid again by each
ancestor that is later rebuilt — the promotion cost of a regional
collector, traded for locality.

Postconditions: law `regional-rebuild` (rebuilt run clean, siblings
untouched, ancestors dirty, reads unchanged, unforwarded handles
stale, forwarded ones EQ); law `root-rebuild-preserves-reads` for the
root case; `identity-across-operations` for forwarding.

### 4.8 Identity

- Within in-place edits (§4.3) nothing moves: `is` ≡ `EQ`, wrappers
  memoised once per record. Across a rebuild, `EQ` holds iff the
  caller asked for forwarding — identity is a per-purpose choice, not
  a substrate promise; a generational `(index, generation)` handle is
  the recorded alternative for a consumer that wants stale-detection
  without forwarding (§13).
- Inserted nodes are COPIES. The nodes passed as `with` are read, not
  moved: a scaffold source cannot be mutated, and move semantics are
  not v1. The returned handles are the inserted piece-nodes.
- A deleted subtree is parentless (`parent-node` → NIL) but readable
  through its handles until the enclosing run is rebuilt —
  XQUF-shaped. After that its handles are STALE: any accessor signals
  (`stale-node` preferred; an index bounds error is acceptable in v1
  — the law accepts `error`).
- `generate-id` prints the physical index; stable across in-place
  edits, NOT across a rebuild of an enclosing run. Inside a read
  extent nothing moves, so no transform observes a change; an
  application holding ids across rebuilds remaps through the map or
  re-derives.

### 4.9 Namespaces, text, attributes

- **Namespace carriage on insert.** The top of an inserted fragment
  declares every in-scope binding of the SOURCE node that the new
  parent's scope does not already provide, **including the element's
  own prefix**; interior elements keep their declarations minus what
  the parent scope carries. Plus §14bis.4's undeclaration arm. Names
  carry their URI per record, so correctness of `namespace-uri` never
  depends on declarations; declarations matter for serialisation and
  for the navigator's `namespace-uri-for-prefix`, which reads
  declarations ONLY.

  > **▶ CORRECTION (implementation, 2026-08-16) — this is NOT
  > `pb-blit`'s rule, and the original sentence saying it was is
  > false.** `pb-blit` and `pb-walk-copy` both carry "every in-scope
  > binding EXCEPT the element's own prefix" (`piece.lisp:525-528,
  > 635-654`). That exception is sound for the SERIALISER — the
  > element's name re-emits its own prefix — and wrong for the
  > NAVIGATOR, because `namespace-uri-for-prefix` consults
  > declarations and nothing else. On an INSERT the skipped binding is
  > frequently the only one that mattered. Three shapes prove it, all
  > in the suite: (1) §14bis.4's no-namespace fragment under a
  > default-namespaced parent, needing `xmlns=""`; (2) `<f
  > xmlns='urn:e'>` inserted under `<b xmlns='urn:d'>`; (3) a prefix
  > shadowed at the insertion point. In (2) and (3) the needed binding
  > is EXACTLY the one `pb-blit` skips. §4.9's own prose — "every
  > in-scope binding of the SOURCE not already in scope at the new
  > parent" — was right; only the clause equating it to `pb-blit`'s
  > rule and the "not the element's own prefix" exception were wrong.
  > `compare-trees` cannot see any of this (names carry their URI per
  > record), which is why it survived the review.
- **Text merging** (XQUF §2.4.4): after every structural edit,
  adjacent text siblings at the seam are merged into the earlier
  record (content repointed to a fresh combined slice; the later
  unlinked) and empty text records are removed. `pb-append-text`
  already implements exactly this merge for the build path. Law
  `overlay-invisible-to-readers` asserts `count(//text())` against
  the oracle so the coalescing tree comparison cannot hide a seam.
  > **▶ REVIEW NOTE (2026-08-16).** Right for a navigator-read
  > document: adjacent text siblings are observable (`count`,
  > `position()`, `text()` steps), so XDM fidelity requires the merge,
  > and it is at most two seams per edit. Two things to state: (1)
  > "merged into the earlier record" can DISSOLVE an existing text
  > node — insert `<f>more</f>` after `a` in the `mixed` document and
  > the existing "mid" is unlinked into the NEW record; "the existing
  > record wins" is the identity-preserving alternative and costs the
  > same; (2) what `pd-replace-children` RETURNS for an inserted text
  > node that was merged away (the surviving record's handle, or
  > nothing) — XInclude `parse="text"` is exactly this shape
  > (script `text-include-shape` added).
- **Attributes — clobber at WRITE time, in place.**
  `pd-set-attribute` scans the element's attribute records (the
  contiguous block `[i+1, i+attr-count]` then `late-attributes`) for
  `(uri, local)`. A hit is repointed in place — name-id, content
  slice, cached string cleared — and **if it was `kind = 6` it is
  revived (`kind := 2`)**; that revive arm is the entire fix for
  tombstone revival. A miss appends a new kind-2 record to
  `late-attributes`. **No card entry on a hit** (no new record, no
  structural change — the run stays clean and blittable); a card entry
  only on a miss. `pd-remove-attribute` tombstones (`kind = 6`), no
  card entry. `attributes` skips `kind = 6` and **never dedupes** —
  no duplicate is ever created.

  > **▶ DECISION (2026-08-16), measured.** David's rule was
  > append-and-clobber — "new attributes could easily be added by
  > inserting them after the original and by the rules of processing
  > they would clobber the preceding one" — with the read side
  > resolving uniqueness, possibly via "an alist for constructing the
  > list of attributes [which] could maintain document order", and the
  > hard requirement that "no external program should see the
  > duplicated attribute". Benchmarked in the image against
  > replace-in-place; **append-and-clobber loses on every axis**, so
  > the clobber moves to the write side. The requirement is then met
  > by never creating a duplicate at all, rather than by hiding one at
  > read time.
  >
  > *Read side, µs/call, clean document, 500 elements × 1000 reps,
  > GC between runs:*
  >
  > | variant | 4 attrs | 8 attrs |
  > |---|---|---|
  > | shipped `attributes` | 0.026 | 0.042 |
  > | + kind-6 skip | 0.039 (+47%) | 0.083 (+96%) |
  > | always dedupe (alist, last-wins) | **0.101 (3.9×)** | **0.293 (6.9×)** |
  > | guarded (no late attrs ∧ no tombstones → shipped path) | 0.021 | 0.040 |
  >
  > *Write side, 2000 successive sets of ONE attribute:*
  >
  > | variant | order after | records grown | µs/write |
  > |---|---|---|---|
  > | append-and-clobber | moved to the END | **2000 dead records** | **6.41 and rising** — the candidate scan lengthens with every append, so a long editing session is quadratic |
  > | replace-in-place + revive | **preserved** | **0** | **0.167, constant (38×)** |
  >
  > So: dedupe-on-read is 4–7× on the hot path and was never
  > affordable — `attributes` is reached by 26 callers including the
  > attribute axis, `document-order-index` and `node-test-matches-p`.
  > The alist would have bought back document order that in-place
  > replacement preserves for free. And append-and-clobber grows the
  > columns without bound on repeated sets of one attribute, which is
  > precisely row two of §4.6 (long-lived UI editing).
  >
  > *The read-side guard stands regardless.* `attributes` takes the
  > shipped path verbatim when the element has no late attributes AND
  > the document has no tombstones — measured at parity or slightly
  > better than today, because it also skips the `nconc`/`mapcar`
  > allocation. Only edited documents pay the kind-6 skip.
  >
  > *Invisibility is verified structurally, not assumed.* `attributes`
  > is the single chokepoint: `code-graph:callers "ATTRIBUTES"` → 26
  > callers, while `pd-attr-counts` has only five direct readers
  > (`piece.lisp:111, 225, 381, 410, 616`) — of which 225 IS
  > `attributes` and the rest are record init, `pb-add-attribute`'s
  > own scan and writer, and `pb-blit`'s verbatim copy. Nothing
  > outside the builder enumerates attribute records.
  >
  > *Consequences to hold in the laws.* (1) Attribute POSITION is
  > preserved across a set — `compare-trees` compares attributes as
  > SETS and cannot see this, so it needs its own assertion.
  > (2) Identity is EQ-preserving and AGREES with the STP oracle: a
  > handle taken before the set is the same record, reads the new
  > value, and is EQ to the handle the set returns; a revived handle
  > is EQ to the original. (3) Dirtiness is three-way and is the
  > sharpest `pd-run-dirty-p` control set available — set-existing:
  > clean; set-new-name: dirty; remove: clean.
  > (4) `overlay-invisible-to-readers` asserts invisibility through
  > the attribute AXIS, the SERIALISER, `count(//@*)` on every script,
  > and `(length (attributes E))` — never through `compare-trees`.

  > **▶ CLARIFICATION (2026-08-16) — kind-6 obligations are TWO, not
  > one.** The superseded note's closing sentence ("every reader of
  > `attr-count` skips kind 6 — that includes `piece-record-to-stp`
  > and `node-type`") conflates two different columns. Split:
  > **(a) attribute enumeration** — every site reading `attr-count` to
  > enumerate attribute records must skip kind 6; on the piece side
  > that is `attributes` alone (the other four readers are the
  > builder). `piece-record-to-stp` is covered transitively — it
  > iterates `(attributes node)`.
  > **(b) kind dispatch** — `node-type` (`piece.lisp:190-193`,
  > `scaffold.lisp:159-162`) does NOT read `attr-count`; it reads
  > `pd-kinds`, and its `ecase` has no 6 arm, so a tombstone SIGNALS
  > there. That is specified behaviour: reaching `node-type` on a
  > tombstone means a handle to a removed attribute is being read,
  > which is §4.8's stale-handle case, where signalling is preferred.
  > `pb-blit` (`piece.lisp:590-614`) likewise has no 6 arm and cannot
  > meet one in v1 (slice source only; the scaffold has no
  > tombstones); the piece→piece blit of §13 must gain a kind-6 arm
  > that DROPS the record and decrements the parent's `attr-count`.
  >
  > **▶ CORRECTION (review 2026-08-16) — what the ns law tests.**
  > `compare-trees` compares names and URIs and treats attributes as
  > SETS; it does NOT compare namespace declarations or in-scope
  > bindings, so "the oracle law over the `ns` corpus document holds
  > both to STP's answer" was not true of the law as written. The
  > review added an in-scope-bindings-per-element assertion to the
  > `ns-fragment-into-ns-doc` script (relax to URI-resolution equality
  > only if STP's serialised carriage proves different-but-valid).
- **Content repoint** (`pd-set-content`) on text/comment/PI/attribute:
  write bytes to the fresh buffer, repoint `(buffer, off, len)`,
  clear the cached string. No structure changes; no card entry; a
  document that has only been content-edited reports every run clean
  (law `content-repoint-is-structure-free`). Empty content on a text
  node deletes it — at once, or, for an editor that defers its text
  merge (NORMALISE NIL), when it merges (`pd-normalise-text`); until
  then the node is in its place, empty.

---

## 5. API

Package `CL-XML-VOCABULARIES/DOM`, conc-name style of `piece.lisp`.
This table is the source of truth for `tools/mutation-differential.lisp`'s
`*api*` — the laws probe these names with `fboundp` and skip until
they exist. Change one, change both.

| Function | Contract |
|---|---|
| `(pd-from-scaffold scaffold-root) → piece document node` | Enter edit mode: whole-document blit into a fresh piece-document; identity on a piece node. O(records), zero content copies. |
| `(pd-replace-children parent &key from to with) → inserted nodes` | THE primitive. Replace PARENT's children in the inclusive range `[from, to]` (child nodes; NIL = open end; both NIL = all; a node that is no child of PARENT is refused, nothing edited) with the nodes of WITH (a list of nodes from any backend, or a document node whose children are the fragment). Copies in (blit for slice-nodes, walk-copy otherwise), merges text at seams, records PARENT in the card table, returns the new piece-node handles. |
| `(pd-delete-node node)` | `replace-children(parent, node, node, ())`. |
| `(pd-insert-before ref with)` / `(pd-insert-after ref with)` / `(pd-append-child parent with)` | Derived forms. |
| `(pd-set-attribute element prefix local uri value) → attribute node` | Replace the same `(uri, local)` in place, reviving it if tombstoned (`kind := 2`) — position preserved, handle EQ-preserved, NO card entry; else append a new record to `late-attributes`, with a card entry for ELEMENT. Never creates a duplicate (§4.9, measured). |
| `(pd-remove-attribute element attribute)` | Tombstone (`kind = 6`). No card entry — the run stays contiguous. |
| `(pd-set-content node string)` | Content repoint; empty on text deletes. |
| `(with-read-extent (node) body…)` | §4.6.1. Takes a read borrow of NODE's logical subtree for the dynamic extent of BODY; edits whose cover intersects it signal `borrow-conflict`; edits on disjoint, non-adjacent subtrees proceed. Binding `*document-order-index*` is the root case. |
| `(pd-run-dirty-p node) → boolean` | Card-table query over `[i, run-end(i))`. Accepts any node, document node included (§14bis.8). |
| `(pd-edited-p node) → boolean` | Any edit layer at all — EXACT, not sticky (§14bis.2). |
| `(pd-borrow-granularity) → :root \| :run` | Which granularity §4.6.1 rule 4 this build implements. v1 answers `:root`; law `per-run-borrows` skips on it (§14bis.5). |
| `(pd-rebuild node &key forward) → (values new-node old→new-map)` | §4.7. Regional collection of ONE run into a fresh contiguous block, spliced in; with `:forward t` the block's live handles are repointed (EQ preserved), otherwise the caller remaps through the map (a function). Every edit op, this one included, signals `edit-inside-read-extent` when `*document-order-index*` is bound. The whole-document case is `(pd-rebuild root :forward t)` — there is deliberately no separate "flatten" entity. |
| `(pb-filtered-blit builder node &key keep-p attribute-fn)` | §8.1. `keep-p (element) → boolean` decides per element (a NIL omits the whole run); `attribute-fn (element attribute) → (prefix local uri value)` or NIL to drop; called per attribute of every kept element. Text/comment/PI records inside kept runs are blitted unchanged. |

> **▶ CORRECTION (review 2026-08-16) — `pb-filtered-blit`'s attribute
> contract.** `attribute-fn` runs in SOURCE attribute order over
> `pb-add-attribute`, whose same-name rule is last-wins. Today's pass
> substitutes shadows AFTER every raw attribute exists, so `_x` beats
> an explicit `x` regardless of order (pinned 2026-08-16 in law
> `static-pass-semantics-pinned`: `_priority` written first, explicit
> `priority='1'` second → today answers 7). The contract must say: a
> REWRITTEN name (one where `attribute-fn` returned a local different
> from the source's) wins over a pass-through of the same `(uri,
> local)` on the same element, in either order — or the sketch in
> §8.1 answers 1 on that stylesheet. (Whether both `x` and `_x` on one
> element is even legal is XSLT 3.0 §3.9's business; the filtered
> blit must reproduce the pinned answer or raise the same error the
> compiler would.)
>
> **▶ REVIEW NOTE (2026-08-16)** on `with-read-extent`: "edits on
> disjoint, non-adjacent subtrees proceed" — read "edits INSIDE
> disjoint subtrees"; inserting or deleting a sibling of the borrowed
> node is an edit of the parent and is refused (§4.6.1 note).

Not in v1, with the reason: `pd-rename` (no consumer; would be a
name-id write); `pd-move` (no consumer; expressible as copy+delete;
zero-copy move within one document is a link rewrite and can be added
without changing the model); piece→piece zero-copy insert (v1
walk-copies; a `pd-register-piece` registering the source's buffers is
the obvious follow-on).

---

## 6. Answers to the brief's questions

### 6.1 Edit operations in v1

One structural primitive
(`pd-replace-children`) + attribute set/remove + content repoint,
derived from the two real consumers (§3). Delete, insert-before/after,
append are derived. Rename and move are out with reasons (§5).

### 6.2 Delta list vs piece tree

Neither, in v1. The delta list's two
jobs — localising blittability and mapping positions — split: the
first is done better by the card table (per-subtree, one integer per
changed parent, binary search); the second has no consumer, because
order is structural and never index-compared (§4.5, §2). Nesting is
therefore not a crossover at all: a nursery record is a record.
Migration path if measurement ever demands O(log E) order under edit:
Fenwick tree keyed by physical index. Crossover: measured, not
predicted.

### 6.3 Two coordinate systems

One. Physical index only. Inserted
records take physical indices in the nursery; their `run-ends` are
explicit; document order is structural. Composition under nesting is
the identity.

### 6.4 Flatten semantics

The three options were framed as one
whole-document operation; the hybrid (§4.6–4.7) dissolves the choice.
Collection is REGIONAL — `pd-rebuild` re-blits one run — and the
identity policy is the CALLER'S: `:forward t` gives renumbering-with-
forwarding (row two), no flag gives rebuild-as-move with an explicit
map (row one, v1's consumers). Tombstones-only is rejected as the sole
policy (runs permanently non-contiguous) but tombstones remain the
attribute-removal mechanism. Index-keyed caches a rebuild moves are
enumerated: `wrappers`, `content-strings`, `type-ids`,
`ns-declarations`, `non-inheriting`, `late-attributes` (dissolved). The
borrow check is enforced on EVERY edit by testing
`*document-order-index*` (§4.6).

### 6.5 Identity across flatten

`is` ≡ EQ across in-place edits;
across a rebuild iff forwarded (§4.8) — a choice made per purpose, not
a consequence. Deleted → stale after the enclosing run is rebuilt;
inserted are copies; `generate-id` intra-extent.

### 6.6 Interop boundary / STP retirement

Sequenced by BOUNDARY, not
by file count (§9).

### 6.7 Should stylesheets be scaffold-parsed?

Option (c), which is
(b) with the constraint kept: yes — the scaffold reads them; the
compiler's rewrite is a filtered blit into a piece-document; the
compiler continues on record-family documents throughout;
`:source-document` (what `doc('')` returns) is that piece-document.
`backlog_slice_scaffold`'s "Source-side ONLY" holds literally (the
scaffold is never mutated) and is REFINED: what the engine rewrites is
a piece-document. `42935e9`'s re-parse into STP goes; the mid-compile
backend switch goes; what remains is the ordinary
navigator-polymorphism every pipeline stage already relies on (a
piece-document stylesheet over a scaffold source is the same shape as
transform B consuming transform A's output). Cost: 4.8% of stylesheets
pay one small blit.

> **▶ CORRECTION (review 2026-08-16) — "the mid-compile backend
> switch goes" is overstated.** What goes: the re-parse of the
> retained octets, the switch to a different tree FAMILY, 7 STP edges,
> `node-source-octets` (one caller, verified). What stays:
> `compiler.lisp:189-193` still rebinds `root-elem`/`root-node` from
> the slice-node it was handed to the pass's result — a piece-node
> now — for the 4.8%. And piece-nodes have NO evaluator fast paths
> (§2: `slice-node-p` only), so those stylesheets are read generically
> after the pass — as they were on STP; no regression, and no gain
> until §12.1 unifies the two record documents. So: a genuine
> resolution (one family, no reparse, STP retirement step 1), not a
> relabelling — but the sentence should say "the switch to another
> family and the reparse go; the root rebinding remains within the
> record family until §12.1".

### 6.8 Is "document order = offset order" worth implementing?

The
payoff never landed — verified: no specialisation, and index
contiguity's only consumers are the three fast paths (§2). Two
consequences. (i) The virtual index was buying back nothing; §6.2
follows. (ii) The fast path itself is cheap and worth building — but
SEPARATELY, after measuring what one O(N) walk per extent per root
actually costs on the workloads that matter, and with the right guard:
for two handles of one piece/scaffold document with `pd-edited-p` NIL,
`document-order-lessp` is `(< index-a index-b)`. That guard is the
GLOBAL flag, not the per-run card table — order is a global property.
The substrate keeps the payoff available: after a root rebuild index
order is document order again (law `root-rebuild-preserves-reads` asserts index-
cleanliness). This project does not build it.

---

## 7. Laws and the test suite

`tools/mutation-differential.lisp`. Oracle: the edit script applied
to cxml-stp (mutable, decades old), serialised, re-parsed by the
scaffold; both legs compared through the navigator with
`scaffold-differential:compare-trees` (adjacent text coalesced — the
XDM view) plus `count(//text())` (the merge law). Script ops address
ELEMENT-child ordinals so STP's split-text artifact cannot
desynchronise the legs; `:set-text` treats an STP text run as the one
XDM text node it is. Seeded random scripts: the generator applies each
op to its own STP tree so every path is valid at its moment.

| Law | Brief §6 | Legs | Status 2026-08-16 |
|---|---|---|---|
| `oracle-consistency` | (trust the oracle first) | STP | **runs**, 11/0 |
| `identity-and-forwarding-preconditions` | identity | scaffold + piece | **runs**, 10/0 — pins §4.4 of the brief: slots writable, EQ memo survives, wrapper table permutable, piece wrappers grow |
| `blit-of-unedited-subtree` | E=0 blit ≡ unedited | scaffold → piece | **runs**, 54/0 (every element subtree of six corpus docs; buffers adopted) |
| `transform-path-agrees-with-oracle` | `transform_equivalent ≡` (half of complementarity) | XSLT over scaffold into pieces vs STP | **runs**, 8/0 — delete / set / remove attribute / insert before+after / replace children / append / ns delete / mixed insert |
| `static-pass-semantics-pinned` | (first consumer's contract) | `apply-static-exclusions` today | **runs**, 7/0 — prune, shadow substitute, root `:excluded`, untouched fast path |
| `overlay-invisible-to-readers` | `read(overlay) ≡` | API vs oracle; 12 hand + 36 random scripts | pending API |
| `content-repoint-is-structure-free` | (new, §4.8) | API | pending |
| `nested-insertion` | §5.2 nesting, XInclude shape | API | pending |
| `root-rebuild-preserves-reads` | `overlay ≡ rebuild(root, overlay)` (forwarded); order ≡; index-clean | API | pending — row two |
| `regional-rebuild` | fractal: rebuild ONE run → that run clean, siblings untouched, ancestors dirty, reads unchanged; unforwarded handles stale, forwarded EQ; the map is exact | API | pending — row two |
| `card-table-localises-blittability` | unintersected subtree blittable + identical; ancestors dirty, siblings clean | API + `pb-append-copy` | pending |
| `identity-across-operations` | EQ survives in-place edits; forwarding on request; stale after rebuild | API | pending — row two |
| `edits-refused-inside-read-extent` | the borrow discipline, root case: every edit op (rebuild included) signals inside a `*document-order-index*` extent | API | pending |
| `parallel-equals-serial` | §12.5: any partition of a script into disjoint-borrow groups, built by workers and committed in document order of parents, reads as the serial application and the oracle | not in the suite — no second thread to run it on | named, row three |
| `per-run-borrows` | the fractal extent (§4.6.1): a read borrow of Q admits edits and rebuilds on a disjoint non-adjacent sibling, refuses edits under Q, on Q's ancestors, and the adjacent-sibling rebuild whose splice writes Q's link; nested reads coexist; borrows end with their extent | API | pending — only if the implementation chooses per-run granularity (rule 4) |
| `filtered-blit-matches-static-pass` | first consumer ≡ pinned semantics; result is a piece-node | API vs `apply-static-exclusions` | pending |
| `overlay-and-filtered-blit-agree` | complementarity, concrete | API | pending |

Run: `(load "tools/mutation-differential.lisp") (mutation-differential:check)`
→ `(values pass fail skip)`; today **90 / 0 / 9**.
> **▶ CORRECTION (review 2026-08-16).** Stale count: it was 90 / 0 /
> 11 at hand-off (§10 has it right) and is **91 / 0 / 11** after the
> review's edits to the laws (one live assertion added — the
> both-`x`-and-`_x` pin; pending laws edited: `per-run-borrows` (its
> document had no child under `c`, so the nested-borrow assertion
> borrowed NIL), `root-rebuild-preserves-reads` (three `:requires`
> missing — random scripts reach replace-children / insert-before /
> remove-attribute, and a missing name is a `(funcall nil)` counted
> against the substrate), `content-repoint-is-structure-free`
> (`PD-SET-ATTRIBUTE` missing from `:requires`; in-place attribute
> replace and text-delete dirtiness assertions added),
> `edits-refused-inside-read-extent` (positive controls per op —
> `refused-p` accepts any error, so a wrong arity passed as
> "refused"), `card-table-localises-blittability` (nursery-element
> dirtiness; the "clean f blits" check is a walk-copy today, noted),
> `overlay-invisible-to-readers` (tombstone-revival scripts, ns
> in-scope-bindings assertion, text-include shape), and the substrate
> leg's `:remove-attribute` (matched by local name only where the
> oracle's `find-attribute-named` defaults uri "" — on the `ns` doc
> the legs would have diverged on `p:k`).

---

## 8. Consumers

### 8.1 First: the XSLT static pass as a filtered blit

Today (`static-exclusion.lisp`): pre-check → if any static feature,
re-parse `node-source-octets` into STP, `stp:copy`, evaluate root
`use-when` (→ `:excluded`), prune use-when=false element children
(collect first, then `stp:detach`), then substitute shadow attributes
top-down (`(setf stp:attribute-value)` + `stp:remove-attribute`);
return the STP copy; the compiler then rebinds `root-node` to it
(compiler.lisp:189-193 — the backend switch).

Specified replacement:

```
(pb-filtered-blit builder stylesheet-element
  :keep-p       (lambda (e) (not (use-when-false-p (use-when-attribute e) bindings e)))
  :attribute-fn (lambda (e a)
                  (cond ((shadow-attribute-p a)
                         (let ((v (evaluate-shadow-avt e a bindings)))
                           (if v (list nil (subseq (local-name a) 1) "" v)
                               ;; today: leave the shadow attribute in place on failure
                               (list (prefix a) (local-name a) (namespace-uri a) (string-value a)))))
                        (t (list (prefix a) (local-name a) (namespace-uri a) (string-value a))))))
```

Root `use-when` false → the pass returns `:excluded` before blitting
(unchanged). The result is `(piece-builder-root builder)`; the
compiler continues on it and `:source-document` is it. Order of
decisions is the consumer's: today prune runs before shadow
substitution, and `use-when` is read raw (a `_use-when` shadow is not
seen by pruning) — the filtered blit reproduces TODAY's order (law
`filtered-blit-matches-static-pass` compares against `apply-static-
exclusions`), and whether `_use-when` should be honoured is a
conformance question for the consumer, recorded in §13, not a substrate
question. `*static-stylesheet-document*` binding, static parameter
bindings, and `with-static-namespaces` are unchanged.

> **▶ REVIEW NOTE (2026-08-16) — traced against `static-exclusion.lisp`
> and `compiler.lisp:170-215`.** Expressible. Root `use-when` →
> `:excluded` before any blit ✓ (unchanged). Prune-before-shadow: the
> two hooks interleave per element in the blit, but `use-when` is
> read RAW today and never depends on a substituted shadow, so the
> interleaving is equivalent to today's two passes ✓. Descendants of
> an omitted element are never evaluated in either ✓. `with-static-
> namespaces` and `use-when-false-p` take the SOURCE element (the
> hooks receive it) ✓. `static-parameter-bindings` are computed on the
> source top ✓. `*static-stylesheet-document*` is bound to the
> ORIGINAL `root-node` around the pass, so `doc('')` inside a
> `use-when` reaches the pre-prune stylesheet ✓ (unchanged). Today's
> pass returns the DOCUMENT copy even for an element argument
> (`stp:copy (stp:parent root)`), so `piece-builder-root` — a document
> node — is the same shape ✓. The ONE divergence found is the
> both-`x`-and-`_x` order dependence — corrected under §5.

`pb-walk-copy` has the per-node shape (start-element, ns carriage,
attributes, children, end-element); `pb-blit` has the run mechanics.
The filtered variant is `pb-blit` per kept run with the two hooks
applied at element records — for a kept element whose subtree contains
NO omitted element and NO rewritten attribute, blit the whole run
unchanged (this is why the static pass "exercises edit-shaped
semantics without needing general edit ops").

Retires: `node-source-octets` (its docstring's rationale is this
pass), the STP re-parse, `stp:copy`/`detach`/`remove-attribute`/
`(setf attribute-value)` here (7 edges), and the backend switch.
Expected conformance delta: zero — the law holds it to today's
answers.

### 8.2 Second: XInclude

`expand-one` becomes: parse the target with the scaffold (or take it
from the cache as a scaffold), locate via XPointer over the scaffold,
`(pd-replace-children parent :from inc :to inc :with located-nodes)`,
then recurse into the RETURNED handles (nested includes → nested
inserts — law `nested-insertion`). `resolve-file` enters edit mode
with `pd-from-scaffold` and serialises the piece-document at the end
(needs the record-driven serialiser, §9 step 2, or v1
`piece-materialize-stp`). Retires 42 STP edges. Not specified further
here; it is the natural second slice and the source of a second test
corpus (the XInclude conformance files).

---

## 9. STP retirement, sequenced by boundary

The binding constraints are the boundaries, not the counts.

| Step | Boundary | What lands | STP edges retired |
|---|---|---|---|
| 0 (done) | result build; parse-xml | piece sink; scaffold default | — |
| 1 | **rewrite** | filtered blit (this spec's first consumer) | 7 (static-exclusion) + the backend switch |
| 2 | **serialise** | a native SAX driver over piece records (piece.lisp's stated v2), so `serialize-result` never materialises STP; `piece-materialize-stp` deleted | 13 (piece.lisp) and unblocks builder.lisp |
| 3 | **mutate** | edit API (§5); XInclude on it | 42 (xinclude) |
| 4 | **parse** | `parse-file-with-base-uri` / `fn:doc` / `doc-from-override` → scaffold; cxml+STP retained ONLY for documents the scaffold refuses (DTD entities, non-UTF-8) behind `stp-navigator.lisp`, which stays as the interop backend | 16 (`make-builder`) minus the refusal path |
| 5 | **read** | rdf/rdfxml, sparql/results, xquery/eval, xsd walkers: `stp:` readers → `nav:` generics (mechanical); xquery constructors → piece-builder | 57 + 24 + 18 + 6 |
| 6 | **result tree** | `:pieces` becomes the default sink after step 2 has been gate-green across a survey; the tree sink and builder.lisp's STP construction retire last | 75 |

`dom/stp-navigator.lisp` (28) is not retired: it is what makes an STP
tree from any other library navigable, and the refusal path in step 4
needs it.

---

## 10. Gate posture — decided and recorded

**Wired in, with skip semantics.** `verify-everything.lisp` treats a
suite's third value as a skip count (the XSLT30 driver's precedent).
Every law declares `:requires`; a missing name → the law reports
`SKIP — awaiting …` and counts as a skip, never a failure. Laws whose
both legs exist run for real and are RED if they break: the oracle's
consistency, the forwarding preconditions the whole rebuild decision
rests on, the E=0 blit, the transform path against the oracle, the
static pass's pinned semantics. So the gate stays green (0 fail) with
a visible skip count — 11 today — that ratchets down as the substrate
lands, and nothing enters the gate "expected to fail". Recorded in the
narrative before the file landed.

Gate at hand-off (cold run, 2026-08-16, before the hybrid revision):
`mutation-differential 90/0, skip 9`; TOTAL 41267 pass / 1 fail / 9
skip. After the hybrid revision (§4.6–4.8: `pd-rebuild` replaces
`pd-flatten` outright — one entity, the root being the largest run;
two new laws, one renamed) the suite is 90/0, skip 10; after §4.6.1
(per-run borrows, `with-read-extent`, law `per-run-borrows`) 90/0,
skip 11 — same live laws throughout. The one fail is
`swift-emit-drift`, pre-existing and unrelated: the Swift repo's
`ArgConventions.generated.swift` (last regenerated 2026-08-13) lacks
`fn:snapshot`, added by the inherited commit `7e82797`; remedy is
`(swift-emit:emit-all)` + a commit in `swift-xml-vocabularies/`. Every
suite this project touches is green.

---

## 11. Corrections to `backlog_scaffold_mutation.md`

Marked in that file as corrections; summarised here.

| Backlog said | Spec says | Evidence |
|---|---|---|
| overlay = sparse hash shadow of the link columns | links written IN PLACE on a private piece-document; the overlay is nursery + card table + tombstones + a `run-ends` column | §4.2–4.4; the worked example; the piece-document's private columns |
| virtual index as a delta list; two coordinate systems; flat list → piece tree at nesting | no virtual index in v1; one coordinate system; nesting is ordinary | §4.5; `who-calls sn-subtree-end` = 3 consumers; order machinery never index-compares |
| generalise `sd-ns-declarations`' shape over the SCAFFOLD's links | the mutable document is the piece-document; the scaffold stays read-only | §4.2; `pd-register-scaffold` zero-copy adoption of foreign buffers; scaffold's fixed caches and 2-buffer flag bits |
| overlay-clean flag superseded by the card-table query | BOTH exist for different questions: `pd-run-dirty-p` per run (blittability); `pd-edited-p` global (order-by-index guard, §6.8) | §4.3, §6.8 |
| "compaction of records breaks EQ-identity … every memo keyed on a node" (already corrected there to forwarding) | confirmed by measurement, and made a gated law | law `identity-and-forwarding-preconditions` |
| flatten = ONE whole-document renumbering safepoint | collection is REGIONAL (`pd-rebuild` on a run — the layout is fractal) and forwarding is OPT-IN; the read extent is a borrow discipline checked on every edit; identity policy is per purpose (David, 2026-08-16: ownership by purpose; hybrid) | §4.6–4.8 |
| "document order = offset order" payoff (from `backlog_slice_scaffold`) | never landed; not built here; guard specified for when it is | §6.8 |

---

## 12. Architecture suggestions (asked for)

1. **Unify the two record documents.** `scaffold-document` and
   `piece-document` are one design at two maturities. A single
   record-document with a buffer VECTOR (the scaffold instance's
   buffers being `[source, decoded]`), interned-or-sliced names behind
   one accessor, growable caches, and `run-ends` would make
   `pd-from-scaffold` a no-op, erase the wrapper-identity boundary at
   edit-mode entry, give piece-documents the scaffold's byte-compare
   fast paths for free (today `apply-step` dispatches on `slice-node-p`
   only — piece results read generically), and halve the surface the
   type-annotation and schema-aware work has to keep in step. Not v1;
   the spec is written so that it becomes the implementation of §4
   rather than a rewrite of it.
2. **The blit materialises what the scaffold exists to avoid.**
   `pb-blit` calls `scaffold-node`, `local-name`, `namespace-uri`,
   `piece-copy-prefix` per record — every wrapper and every name
   string — which is where the 54 ms goes. Intern names by hashing the
   byte slice against the qname table (the scaffold's own
   `slice-name-matches-p` idea) and the blit becomes a column copy.
   Same for `pd-from-scaffold`.
3. **Make the extent explicit — now in the spec as §4.6.1.**
   `*document-order-index*` is the engine's borrow discipline by
   accident of being a cache; `with-read-extent` names it, at root or
   per-run granularity, and every edit op tests it. The remaining
   suggestion is on the CONSUMER side: an evaluator that knows its
   scope is one subtree (a template body's `select`, a key lookup)
   could borrow that subtree rather than the root — that is where the
   fractal extent starts to pay, and it is a measurement away.
4. **Buffer compaction is a separate feature with a separate law** —
   and, like record collection, REGIONAL: a run's content bytes can be
   re-slabbed into a fresh buffer on their own. Its law is "content of
   every live record byte-identical before and after"; it moves slices,
   so it is an edit and takes the borrow check. Keep it out of
   `pd-rebuild` so rebuild stays O(run).
5. **The same discipline at three scales — thread, process, wire**
   (David, 2026-08-16: thread-native edits returning to the main
   thread; the loom's remote worker "taking ownership of a node and
   its descendants"; `xsl:result-document`; "perhaps the model works
   in the wild"). Recorded as a design fact and a HYPOTHESIS; nothing
   here has run on a second thread or across a wire.

   *The split.* Every edit is read → build → commit. Read takes shared
   borrows on its inputs; build writes only into a nursery segment;
   commit is the splice (parent's or previous sibling's link record),
   the card entry, and any forwarding — the only writes anyone else
   can see. So the cheap thread-native shape is asymmetric: **workers
   read and build; the owner commits.** A worker takes read borrows,
   appends into a nursery segment that is ITS OWN (a per-worker slab
   from a bump allocator — the shared `vector-push-extend` stops being
   the contended point), and returns `(block, map)`. The owner thread
   splices serially, in a DETERMINISTIC order (document order of the
   parents), so the result is independent of scheduling. Forwarding
   writes the wrapper table only at commit, so it is serialised for
   free. Two workers on disjoint, non-adjacent covers never conflict
   in the build phase at all — they only read.

   *Bounds.* Three, and they differ: hardware (a bounded pool of
   pthreads, sized to cores — ordinary); structure (parallelism is
   bounded by the number of pairwise-disjoint borrows the tree
   offers — wide documents offer many, deep narrow ones few; the
   frontier binds before the pool does); granularity (a thread per
   EDIT is dominated by hand-off cost for the edits we have — a
   thread per REGION, owning a subtree and applying many edits, or
   per STAGE, is what pays; this is `backlog_map_concurrency`'s
   ladder, with per-run borrows supplying the independence test it
   lacked). Structured: a `with-edit-group` forks over disjoint
   borrows and joins at the commit point; unstructured edit threads
   are where lost commits and stale maps come from.

   *Ownership of a subtree IS the exclusive borrow.* The loom's
   remote worker taking a node and its descendants is an edit borrow
   whose cover is that subtree; returning is the commit, performed by
   whoever owns the parent. The co-location theorem in this
   vocabulary: the party that perceives (reads) the subtree is the
   party with authority to act (edit) on it, and delegating authority
   is delegating the borrow. §4.6.1's write-set table is the boundary
   condition an authority hand-off needs written down: what the
   delegate may not touch.

   *`xsl:result-document` / a target-document architecture.* Each
   result document is a distinct owner; a transform writing INTO a
   target at a node is `pd-replace-children` on a borrowed subtree of
   that target; several `xsl:result-document`s in one transform are
   several disjoint borrows — parallel by construction. The transform
   is the worker; the target keeps the commit.

   *The run is the transferable unit.* Contiguous, self-describing,
   content as buffer slices: shipping a run is shipping the records
   plus the bytes they reference — or, for scaffold-sourced content,
   a byte RANGE of the source (VTD's element fragment, one layer up).
   `pb-blit` is the local form of the transfer. The three purpose
   rows of §4.6 become three protocols:

   | Row | In-process | Across a wire |
   |---|---|---|
   | consume-and-produce | rebuild returns a new block; old is garbage | ship the run, origin drops ownership — cheapest; at-most-once |
   | forwarding on request | map applied to wrappers at commit | RPC returning the map; the origin remaps its handles |
   | versions | old block kept reachable | optimistic replication — a dead worker loses nothing |

   *What changes at a machine boundary — named now, not discovered:*
   (1) EQ does not travel: handles become `(document-id, index,
   generation)`; the generational idiom (§12.6) stops being an
   alternative and becomes mandatory; forwarding over the wire IS
   "bump the generation, send the map". (2) Borrows become LEASES: in
   process a borrow ends with its extent; a remote worker can die
   holding one, so a lease has a bound and the origin keeps the right
   to reclaim — from the retained old block, row three. (3) Fractal
   delegation falls out: a worker owning a subtree sub-delegates its
   children under the same three rules — the theorem's "push
   authority to the point of perception", applied recursively.

   *Law, pending, row three:* `parallel-equals-serial` — any partition
   of an edit script into disjoint-borrow groups, applied by workers
   and committed in document order of parents, reads identically to
   the serial application (and to the oracle). Named here; not in the
   suite until there is a second thread to run it on. Cross-links:
   `backlog_map_concurrency` (this is its other half),
   `design_loom_theoretical_foundations` §2 (co-location).

   > **▶ CORRECTION (review 2026-08-16) — well-formedness of the law
   > as stated.** Two things are unpinned. (1) The suite's scripts
   > address nodes by ELEMENT ORDINAL relative to the sequential
   > state, and ordinals do not survive partition: group B's `(:delete
   > (2))` names a different node once group A has inserted a sibling
   > at 1. The law must address by HANDLE (identity), or restrict to
   > partitions every one of whose paths is valid in the PRE-state.
   > (2) "Committed in document order of parents" is a total order
   > only BECAUSE §4.6.1's edit borrow for replace-children is the
   > coarse subtree(P): two groups can never share a parent, and
   > groups are pairwise ancestor-free, so their parents are pairwise
   > non-nested and document order totally orders them. If the write
   > set is ever refined (§4.6.1 note), two insertions under one
   > parent become disjoint borrows and their commit order AT that
   > parent is unpinned — the rule then needs a second key (position
   > among P's children in the pre-state). Under coarse borrows plus
   > handle addressing the law is well-formed; the split
   > read → build → commit is sufficient because reads happen against
   > the pre-state and disjointness makes them commit-order-independent
   > — the ordering rule buys deterministic physical LAYOUT, not read
   > correctness. Say so.

6. **Generational handles are the alternative to forwarding for row
   two.** `(document, index, generation)` with the generation bumped on
   rebuild gives stale-detection without touching wrappers; forwarding
   gives EQ preservation at one write per live wrapper. The hybrid
   ships forwarding-on-request; a UI consumer that wants neither
   remapping nor forwarding is the trigger for generations — and
   across a wire they are mandatory (item 5).
7. **XInclude is the second consumer and the second corpus.** Its
   conformance files are a ready-made nested-insertion test set, and
   its `expand-one` is `pd-replace-children` in one line. Build it
   right after the filtered blit; it is what exercises `with` from a
   FOREIGN scaffold, which the static pass never does.
8. **Do not build the Fenwick tree.** Not until a measurement names a
   consumer whose O(N) index rebuild under edit is the cost. The
   card table + structural order is complete for every consumer that
   exists.
9. **`late-attributes` was the nursery all along.** It is a record
   that cannot join a run, read through a side table, dissolved by a
   renumbering. Recognising it as the precedent is what made §4.3
   small; the same recognition (name the mechanism you already have)
   is the brief §4.1's lesson applied at the next scale down.

---

## 13. Deferred and open

- **Buffer compaction** (§12.4). Deferred; separate law.
- **piece→piece zero-copy insert** (`pd-register-piece`). v1
  walk-copies foreign piece content; XInclude from a cached
  piece-document would benefit.
- **Move.** Zero-copy within a document is a link rewrite + card
  entries for both parents; no consumer.
- **Undo / snapshots / versions** (row three of §4.6). Piece-table
  editors snapshot the piece list; persistent path-copying is the
  Rust/Okasaki idiom; here a per-run rebuild already produces a fresh
  block, so a version is "keep the old block reachable" — cheap to
  add when a consumer exists. None does.
- **Dead-slot reuse.** A free list over unreachable blocks (arena
  idiom) instead of waiting for a root rebuild; only matters for
  long editing sessions.
- **Generational handles** (§12.6).
- **Thread-native and distributed edits** (§12.5): read/build/commit
  split, per-worker nursery slabs, owner-side deterministic commit,
  `with-edit-group`, leases and generational handles across a wire,
  `xsl:result-document` as disjoint borrows. A hypothesis with its
  invariants written; law `parallel-equals-serial` named.
- **`_use-when` as a shadow attribute.** Today's pass prunes on the
  raw `use-when` before substituting shadows, so `_use-when` is not
  honoured. Conformance question for the consumer (XSLT 3.0 §3.9 /
  §3.13); the filtered blit reproduces today's order until that is
  decided, and the pinned law will move with the decision.
- **The `document-order = index-order` fast path** (§6.8). Build
  separately, guarded by `pd-edited-p`, after measurement.
- **Stale-handle condition type.** `stale-node` preferred; v1 may let
  the bounds check signal. The law accepts either.
- **The static-feature exposure figure** (418/8764) was not
  re-measured this session; the pre-check bounds the cost regardless.

---

## 14bis. Implementation decisions (2026-08-16)

Ten questions the test author hit where two reasonable implementations
would differ. Each is resolved here so the implementer does not choose
silently; where the resolution is more than editorial it says so.

### 14bis.1 `pd-rebuild` never changes the document

The new block is
appended to the SAME piece-document's columns and spliced in — always,
root case included. Forwarding therefore rewrites `pn-index` only;
`pn-document` is never touched and a document handle stays EQ.
§4.7's clause "reclaimed only by a root rebuild into a fresh document"
was wrong: a root rebuild reclaims NOTHING, it only restores
contiguity and index order. Reclaiming dead slots means copying into a
genuinely fresh document, which is the deferred item in §13, not part
of `pd-rebuild`.

### 14bis.2 `pd-edited-p` is EXACT, not sticky

It is computed, not
latched: card table non-empty, OR nursery non-empty (record count >
`pd-nursery-start`), OR tombstone count > 0 — three O(1) tests. So
reviving the last tombstone on an otherwise-unedited document returns
it to NIL, and §6.8's order-by-index guard is RECOVERABLE rather than
permanently lost. This is safe because the guard's real question is
"is index order document order", and each of the three terms is
exactly a way that can stop being true. A sticky flag would be sound
but would silently forfeit the fast path for the life of the document.

### 14bis.3 `pd-replace-children` returns one handle per SURVIVING inserted node, in document order

When an inserted text node is merged away
at a seam, the handle returned in its place is the SURVIVING record's
— so a caller always receives an addressable handle for the content it
inserted, which is what XInclude recurses into. Two inserted text
nodes that merge into one yield one handle. Combined with §4.9's
"merged into the earlier record", this means an insertion adjacent to
existing text can return a handle to a PRE-EXISTING record. That is
intended: the return value addresses content, not records.

### 14bis.4 Namespace carriage gains an UNDECLARATION arm

*(More than
editorial — this is a correctness fix.)* §4.9's rule declares every
in-scope binding of the source not already in scope at the new parent,
which declares NOTHING for a no-namespace fragment inserted under a
default-namespaced parent: `<x/>` would then serialise as if bound to
the parent's default while its record says `""`. Add: **if the source
node's default binding is absent or empty and the new parent's default
binding is non-empty, declare `xmlns=""` on the inserted top.** STP
emits this; the spec did not say to. `compare-trees` cannot see the
defect (names carry their URI per record), so it is asserted by the
suite's `namespace-carriage-defects` check instead.

### 14bis.5 Borrow granularity is DECLARED, not inferred

*(Adds one name
to §5.)* §4.6.1 rule 4 makes root-only and per-run granularity both
correct, which leaves law `per-run-borrows` unable to tell a permitted
choice from a defect — a root-only implementation fails its "proceeds"
assertions by construction. The substrate therefore exports
`(pd-borrow-granularity) → :root | :run`. The law reads it and SKIPS
on `:root`. **v1 implements `:root`**, consistent with §4.6.1's "an
evaluator that knows its scope is one subtree may borrow that subtree
instead; nothing in v1 does."

### 14bis.6 One condition, one subtype

`borrow-conflict` is the general
condition; `edit-inside-read-extent` is a SUBTYPE of it, signalled for
the root case (a live `*document-order-index*` extent). Both names
live in `CL-XML-VOCABULARIES/DOM`. §4.6.1 and §4.7 were each naming
one of the pair.

### 14bis.7 Staleness is `index := -1` AND a signal

§4.7 step 4's
mechanism stands for v1: an unforwarded rebuild sets `(pn-index w) :=
-1`, and every accessor on such a handle signals `stale-node`. Both
are required, so the law may assert either. Generational handles
(§12.6, §13) would satisfy the signal but not the `-1`; adopting them
means updating the law with them.

### 14bis.8 `pd-run-dirty-p` and `pd-edited-p` accept ANY node

, document
node included — the document record is index 0 and its run is
`[0, record-count)`. §5's inconsistent argument names (`node` vs
`document-or-node`) were not a distinction.

### 14bis.9 Empty content deletes TEXT nodes only

XQUF §2.4.4 is about
text. `(pd-set-content comment "")` leaves a comment node with empty
content — `<!---->` is well-formed — and likewise for a PI's data and
an attribute's value.

### 14bis.10 Piece-nodes are accepted as `with`, and walk-copied

§5's
"nodes from any backend" governs; §13's "piece→piece zero-copy insert"
is about the COPY MECHANISM being deferred, not about the input being
rejected. A piece source goes through `pb-walk-copy`, as
`pb-append-copy` already routes it.

---

## 14. Vocabulary (coined ↔ established, per the brief §4.3)

| Here | Established | Coined in the backlog |
|---|---|---|
| nursery | young generation | overlay (records part) |
| card table | card table / remembered set | edit-list ∩ run |
| tombstone (attribute) | tombstone | — |
| rebuild (of a run; the root is just the largest run) | regional / incremental collection; a move | flatten — retired as a separate entity |
| forwarding (opt-in) | forwarding pointers / object-table update | — |
| read extent / edit | shared borrow / exclusive borrow (`RefCell` at runtime) | "nothing moves inside a transform" |
| per-run borrow; cover = logical subtree; conflict = ancestry | borrow splitting along the ownership tree; `split_at_mut` for the index-addressed case | — |
| run ≡ document | fractal / arena-per-region | — |
| run, `run-end` | subtree span | record run `[sn-index, sn-subtree-end)` |
| blit | structural sharing / bulk copy | blit |
| `pd-edited-p` | (global) dirty flag | overlay-clean flag |
| safepoint check | safepoint | "nothing moves inside a transform" |
| — (none) | position mapping / order-statistic index | virtual index / delta list |
