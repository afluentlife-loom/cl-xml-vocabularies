# The asynchronous edit-review layer — answered from what exists

<!-- audience: contributor -->

**Status:** design note, 2026-10-17. Narrative: `review-layer-invitation-2026-10`.
**Answers:** `swift-xml-vocabularies/docs/README-agent-human-review.md`.

That document designs an asynchronous agent/human review layer for proposed
code edits — submit now, decide later, across agent restarts — over the Swift
`CodeEditor` / `SwiftSyntaxEditor` surface and Selvidge Studio's in-process MCP
server. It is written as "an invitation to cl-xml-vocabularies": the
collaboration half, it argues, is a graph problem with durable addressing and a
presentation projection, which is this engine's territory.

It is. But four of its five asks are **already built and gated here**, and two
of its open questions were decided and measured weeks ago. This note says which
instrument answers each ask, what is genuinely new, and where the seam goes —
so the Swift side does not re-derive `rev-uri` and `changeset` from scratch.

This note is in THIS repo deliberately. A cross-engine note written in the
subrepo narrows its scope by where it sits.

---

## Standing corrections

The invitation and its sibling handover were written against a state that has
moved. Three things, each checked rather than assumed:

| The documents say | Actually |
|---|---|
| "Swift source joins via the SwiftSyntax navigator (see `HANDOVER-swiftsyntax-navigator.md`)" | **Shipped.** Swift `origin/main` 2f5bd3a, tag `v0.2.0-pre-release`: `Sources/SwiftSyntaxDOM/` (SyntaxDOM, SyntaxTags, SwiftDocument, SwiftSyntaxEditor, SwiftSpans, SwiftMatch) + `Sources/swift-syntax-xml`. All three handover phases, including the shared `StructureEditor` protocol. Narrative `swift-syntax-dom-2026-10` |
| `design-changesets.md`: "not yet a gate suite" | **Stale.** `tools/verify-everything.lisp:2094` loads `:cl-xml-vocabularies/changeset` and runs `run-suite-fn "changeset"`; gated GREEN at 969e18b8, suite 21/0 |
| "the anchor can start as a `NodeID` and move to XPointer later" | Defeats the feature. See **Pushback 1** below |

That stale line is corrected in `design-changesets.md` as part of this note.

---

## The five asks

### 1. XPointer anchoring — built, and ahead of the sketch

The invitation proposes "a path of scope-unique keyed steps … `kind` + `@name`
[+ signature/specializers where the kind allows overloading]". That is
`docs/design-revision-uris.md` + `tools/rev-uri.lisp`, shipped, with a scheme
per Lisp namespace rather than per defining macro:

| scheme | identifies |
|---|---|
| `function(sym)` / `function((setf sym))` | the function cell |
| `method(sym qual… (spec…))` | one method — **keyed on qualifiers + specializer tuple** |
| `variable(sym)` `type(sym)` `package(name)` | the value cell, a class/type, a package |
| `form(head name)` / `form(n)` | any other named top-level form / the n-th anonymous one |
| `local(sym label)` | a definition's internal label |
| `lines(a-b)` | a line range (1-based, GitHub's `#La-Lb`) |

`rev-uri:*LISP-SCHEMES*` is the first six; `form-address:+pointer-schemes+`
adds `local` and **deliberately excludes `lines()`** — *"a line range is not a
form"*. That exclusion is the right rule for a proposal anchor too, and it is
already written down.

Three things the invitation raises as open, already decided:

- **Overload disambiguation.** `method()`'s argument structure carries
  qualifiers and specializers as written; unspecialized reads `t`. The
  invitation identifies this need for `defmethod` and for Swift overloads — the
  mechanism exists, only the Swift spelling is missing.
- **Graceful degradation.** XPointer Framework §3.3 tries parts left to right,
  first identifying part wins. Verified live: resolving
  `#function(rev-uri::no-such-fn)function(rev-uri::resolve)` returns `resolve`.
  So `#function(p::f)lines(120-140)` means "the definition, or failing that
  these lines" — a proposal that degrades to a line range instead of failing.
- **Prefix expansion — the one the invitation does not raise, and Swift will
  hit.** Neither the source's prefix nor the pointer's is ever compared as
  written; both expand to a package first. The source's through its reading
  package's `:local-nicknames`, read **lexically from the commit's own
  `defpackage` forms** — so a commit whose packages were never loaded still
  resolves, and nothing is `READ`. The pointer's through `xmlns()` parts to its
  left. Verified live: `#function(fn::|doc|)` is **refused** — *"fn is a
  nickname, not a package name — bind it, xmlns(fn=<package>), or write the
  full name"* — while
  `#xmlns(f=com.afluentlife.fn)function(f::|doc|)` resolves.

  Swift's analogue is module/`import` resolution for the enclosing type path,
  and the transferable rule is the hard-won one: **compare expanded, never as
  written, and refuse an ambiguous qualifier rather than guessing.**

### 2. The `propose_edit` anchor parameter — built, and already on an MCP surface

`tools/form-address.lisp`. An address is **either** a revision-URI pointer
**or** an XPath over the lossless code DOM, told apart by shape: a pointer when
every part is one of the Lisp schemes, otherwise XPath.

```
function(pkg::f)                              ; by what it DEFINES
dolist[.//call[@name='REGISTER-IR-EXTENSION']] ; by what it CONTAINS
*[comment()[contains(., 'XTSE0010')]]
```

Both routes end on the structure editors' own CST, mapped by span containment
— two readers of one text, never by equality — and the address must reach
exactly one top-level form or the error says what it reached. It is registered
as `AI-INTERACT-MCP:*FORM-ADDRESS-RESOLVER*` and `*FORM-NAME-RESOLVER*`
(`form-address.lisp:527,533`), so **an MCP structure editor accepts these
anchors today**. `propose_edit`'s `anchor` parameter is this vocabulary; it does
not need inventing.

The XPath route matters for the review layer specifically: it reaches forms that
have no name — a particular argument, a clause, a comment the form owns — which
is exactly the "relative tail to a node which may itself be unnamed" the
invitation asks for.

### 3. Git-commit qualification — built

`rev:<repo>@<commit>/<path>#<pointer>` (`docs/design-revision-uris.md`,
`tools/rev-uri.lisp`):

- `<repo>` is a **declared name**, not a URL, so a link survives a clone moving;
- `<commit>` canonicalized to the full SHA (an abbreviation is accepted on
  input but goes ambiguous as history grows); `WORKTREE` names the live tree;
- resolution cheapest-first: corpus cache → `git cat-file` in a local clone →
  the upstream raw URL (the only step needing network);
- every resolved URI has a **shareable** form where the repo has an upstream:
  `github.com/<org>/<repo>/blob/<sha>/<path>#L<a>-L<b>`, the lines computed by
  resolving the pointer at that commit — which is the invitation's "live link
  that opens the exact revision the agent saw".

And the constraint the review layer must inherit: **`lines()` is refused on
`@WORKTREE`.** Verified live: *"rev: lines() needs a pinned commit: the working
tree moves (use a definition's identity)."* On the live tree, references are
identities, not coordinates. A proposal anchored into the working tree may not
carry a line range.

### 4. The base → HEAD → proposed three-way — built, gated, and further along

`docs/design-changesets.md`, `tools/changeset.lisp`, narrative
`changesets-2026-10`. `changeset:merge-plan` is a three-way **per definition**,
comparing tokens so comments and whitespace do not conflict:

| ours vs base / theirs | action |
|---|---|
| ours = base | `:take` — replace / insert after its anchor / delete, by identity |
| ours = theirs | `:already` |
| both differ | `:conflict` — one named definition, not a hunk |

Four things it has that the invitation's sketch does not:

- **The merge-base correction.** The plan must be computed against the
  RECEIVER's `git merge-base ours theirs`; the message's own base is advisory.
  A receiver behind the sender's base otherwise reads an intervening change as
  "both changed it". Measured: the same changeset planned 7 takes from the
  message's base and 16 from the receiver's merge base, both predicted exactly.
  **A proposal system that trusts the agent's pinned commit will hit this.**
- **Uncommitted work is addressable.** `changeset:snapshot` is `git stash
  create` — a commit object no ref points at, resolvable by every session
  sharing the object store. That answers "pin anchors to the worktree HEAD at
  propose-time" better than the invitation does: a proposal authored against
  dirty state becomes anchorable instead of unanchorable. (Unreachable, so
  prunable after `gc.pruneExpire` — right for an exchange, not for a record.
  A proposal that must outlive a week needs a real commit.)
- **Digests, for a receiver that does not have the object.** Every locator
  carries token and text digests, and the compact message form (271 bytes: two
  commits, paths, and an md5 of the full render) **regenerates and refuses a
  mismatch**. This is the one that matters most for the Studio, which is a
  *different process* and may not share the object store at all.
- **In-message vs incidental.** `changeset:receive` marks each planned step as
  belonging to the message or incidental to it, because a plan from the
  receiver's own merge base mixes them. A review panel showing "what moved
  underneath" needs exactly this distinction.

The serialization is already an **XLink linkbase** — one extended link per
change, `supersedes` / `adds` (with an anchor for where it goes) / `removes`
arcs. That is the proposal-set wire format, specified and measured (7 changes,
4.7 KB; the compact form 271 bytes).

The governing rule from that arc, which the review layer should adopt verbatim:
**the receiving side verifies.** A peer's description of a change is data; the
references are resolved, never trusted.

### 5. RDF / SPARQL — the substrate exists, and so does the pattern to copy

RDF (Turtle, N-Triples, RDF/XML, RDFS, an OWL-RL saturator in
`src/rdf/owl-rl.lisp`) and SPARQL (420/430 DAWG) are here and used in anger.
More useful than the substrate is the **precedent**: `tools/citation-graph.lisp`
(system `cl-xml-vocabularies/citation-graph`).

Its shape, which the review ontology should follow:

- the TBox is a `defparameter` (`citation-graph:+tbox+`) — not a committed file;
- the ABox is **built on demand from durable source**, about 1.4 s for the whole
  tree. Until 2026-10-02 it was a committed `cohesion.ttl` inspected at the gate
  for staleness; that was **retired** in favour of building it when asked;
- named queries (`citation-graph:*queries*` = `:by-section`, `:unattached`,
  `:guessed-spec`, `:by-carrier`) rather than ad-hoc query strings at call sites;
- correctness asserted by **gate suites comparing graph against documents**, not
  by comparing a stored copy.

Two details that will save the review ontology a bug each:

- **IRI minting is centralised** in `cl-xml-vocabularies/iri` (`definition-iri`,
  `definition-ref`, `file-iri`, `file-ref`, `spec-iri`, `revision-base`;
  narrative `iri-minting-2026-10`). A proposal's anchor IRI minted through it
  joins the citation graph by **IRI equality** — so "every pending proposal
  touching a definition that cites SPARQL §17.3" is one query, for free.
- **The `rdfs:domain` trap**, recorded in `docs/ontology/anchors.ttl`:
  `:SpecAnchor` deliberately does NOT reuse `:belongsToSpec`, because that
  property carries `rdfs:domain :SpecSection`, and the OWL-RL saturator would
  then **derive every anchor as a `:SpecSection` — erasing the distinction by
  exactly the machinery meant to add precision.** A review ontology reusing a
  property across Proposal / Comment / Revision will do the same thing to
  itself. Mint new properties, or widen the domain to a shared superclass
  deliberately (as `:SpecTarget` does).

PROV-O fits the provenance as the invitation says; `reviewedAgainst <commit>`
is just a `rev:` URI, so it costs nothing beyond the predicate.

### XSLT projection — needs no work here

Swift has `Sources/XSLT` and `CodeDOM/Projection.swift`. The handover already
rules the friendly view consumer-side, and it is right. Nothing is asked of
this engine.

---

## What is genuinely new

Four things. Everything above is assembly; these are work.

1. **A Swift scheme table.** The Lisp table does not transfer. Swift needs
   `func(name(label:label:))` — argument labels are part of the name, so the
   overload disambiguator is partly free — plus `type(Name)`,
   `extension(Type: Protocol)`, `property(Type.name)`, and a rule for the
   enclosing type/extension path. The template is fixed by the Framework; the
   entries are a design decision per declaration kind, and the governing
   question for each is the one `design-revision-uris.md` asks: *what does the
   compiler or loader force to be unique, and at what scope?*

2. **The review ontology TBox.** Proposal, Comment, status transitions,
   `dependsOn`, and PROV-O provenance. Net-new, but small, and the
   `citation-graph` shape makes it a `defparameter` plus named queries rather
   than a schema project.

3. **Promotion from `tools/` to a cross-process surface.** `rev-uri`,
   `form-address` and `changeset` live in `tools/` as prototypes with gate
   suites. Another *process* depending on them is a different contract:
   stable names, a wire format, errors that cross a transport, and a version
   the Studio can pin. This is the unglamorous majority of the work and it is
   not in the invitation's scope list at all.

4. **Swift's canonical-XML path for anchors.** The Swift editor already emits
   canonical XML (`swift-syntax-xml`, `SwiftDocument`); resolving a keyed
   pointer over it is new code on whichever side does it — see the seam.

---

## The seam

The invitation asks whether to resolve git-commit addressing on the CL side or
grow a thin Swift git resolver, and leaves it open. It is already decided, by a
better pattern than either option.

**The decided pattern** (narrative `swift-syntax-dom-2026-10`, David
2026-10-16: *"implement in lisp and port to swift-xml-vocabularies"*): a Swift
CLI dumps swift-syntax's lossless tree as **canonical XML**; the Lisp side is
navigator, `code-query` and editor over that XML and is the **reference**; the
Swift editor is ported from it and checked **differentially** against it. That
differential matched on the first run, all 29 steps, and a deliberate break in
the comma separator turned it red — so it is a real check, not a ceremony.

This dissolves the seam question. Only the **parse** must run where SwiftSyntax
runs. Anchor resolution runs over canonical XML, which both sides have, so a
Swift anchor is resolvable on either side — and the two implementations are kept
honest by the differential rather than by hope.

**So: do not port RDF and SPARQL to Swift.** `tools/emit-swift.lisp` states
this project's own reason for the hybrid — the large surfaces are generated
from CL because they are *already declared data* in the image, and
"re-typing them by hand into another language is how two implementations start
disagreeing". SPARQL at 420/430 DAWG is the largest such surface here and the
least likely to be wanted twice.

Recommended split:

| layer | side | why |
|---|---|---|
| parse → canonical XML | Swift | SwiftSyntax runs there |
| the structural anchor | either, Lisp as reference | one canonical XML, kept honest by the differential |
| outer `(repo, commit, path)` scope | **CL** | `rev-uri` exists, gated, with the cache/`cat-file`/raw ladder and the shareable-URL form |
| the three-way and staleness | **CL** | `changeset` exists, gated, with the merge-base correction and the digests |
| the review graph + queries | **CL** | RDF + SPARQL + the `citation-graph` pattern exist |
| transport, bubble, review panel | Swift / Studio | MCP, AppKit |

**The flag, and it is the one that should be settled first:** if the Studio must
query the review graph **in-process** — synchronously, inside a UI event — then
the whole recommendation above is contingent, because that requires SPARQL in
Swift and that is the real cost centre of this entire feature. Settle this
*before* designing the ontology, not after. The alternatives, cheapest first:
the Studio asks the CL side over the transport it already has; the Studio holds
a projection (the review panel's narrative is an XSLT projection anyway, per
ask 5); or SPARQL gets ported, which is a project of its own and should be
priced as one.

---

## Pushbacks

### Pushback 1 — `NodeID` first cannot test the property the feature exists for

The invitation's scope section says the anchor "can start as a `NodeID` and move
to XPointer as soon as the anchoring vocabulary is in place — that migration is
the first concrete ask of cl-xml-vocabularies."

But a `NodeID` is **session-scoped**, and the handover says so twice
("immutable trees → ids not stable across edits"; "`NodeID` … changes across
edits"). The whole point of the asynchronous design is surviving an agent
restart and a human who sleeps on it. A v1 built on `NodeID` therefore **cannot
exercise the one property it exists to demonstrate**: the first restart, or the
first unrelated edit, invalidates every pending proposal. The tri-state
lifecycle would be testable and the durability would not.

v1 should carry a durable anchor from the start. It does not need the Swift
scheme table to do it: `(path, commit)` plus an XPath over the code DOM is
already a first-class `form-address` address shape, works today, and degrades
through §3.3 to a line range. The scheme table then makes anchors prettier and
sturdier — a refinement, not an enabling migration.

### Pushback 2 — "where does the RDF store live" may be the wrong question

The invitation asks whether the store lives in the Studio process or in a
shared triplestore the CL engine serves, and notes it affects multi-agent and
multi-window.

The `citation-graph` precedent says: **possibly neither.** That graph has no
store. Its ABox is built from durable source each time it is asked for, and the
committed `cohesion.ttl` was *retired* precisely because a stored copy has to be
checked for staleness at the gate. Proposals have an obvious durable source of
their own — a proposals file, or an XLink linkbase exactly like a changeset —
and if the graph is built from that, the multi-agent and multi-window questions
do not arise for v1: there is no shared mutable store to arbitrate.

Build-on-demand has a known cost (1.4 s for the whole citation tree) and a
known limit: it is wrong once the graph is large enough, or write-rate high
enough, that rebuilding dominates. Neither looks true of a review queue with
one proposal at a time. Decide the store when measurement says to, not before.

---

## What remains genuinely open

The invitation's other open questions, narrowed by the above:

- **In-process SPARQL in the Studio** — the load-bearing one. See the seam.
- **Provenance granularity** (per edit / per proposal / per session). Not
  answerable from here; it depends on what the review panel must show.
- **The `dependsOn` DAG and topological order.** SPARQL can express the
  ordering query, but the engine's property-path and recursion behaviour under
  `:rdfs` should be measured before the schema commits to a shape.
- **Push vs poll cadence, sampling, multi-agent arbitration.** Transport-side;
  nothing here constrains them.
- **The staleness presentation** — base / HEAD / proposed is three texts, and
  `changeset` produces the first two by identity. How the bubble shows three
  is a UI question with no CL answer.

One question is closed that the invitation left open: *"XPointer scheme for the
code DOM: reuse `xpath()` or define a stable code-dom scheme?"* — **both, told
apart by shape**, which is what `form-address` does and has done since
2026-10-06.
