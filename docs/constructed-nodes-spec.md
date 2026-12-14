# Constructed nodes — a representation fit for built trees

<!-- audience: contributor -->

**Status:** DESIGN, 2026-08-18. Nothing built.
**Context:** [narrative/stp-removal-2026-08](../.claude/…/narrative/stp-removal-2026-08.md),
[backlog_dependency_free_core](../.claude/…/backlog_dependency_free_core.md)

## The correction this spec exists to record

Removing cxml-stp is not the same job as moving everything onto piece
documents, and today's session proved it by trying. Three migrations
succeeded because they were READS behind the navigator (RDF/XML,
SPARQL results, the XQuery document constructor). The fourth — the
XQuery element / attribute / text / comment / PI constructors —
failed, and failed for a reason that is a property of the piece
model rather than a bug in the port.

## The measured conflict, three symptoms and one cause

1. **A standalone attribute needs a parent it must not have.**
   `attribute a { "v" }` is a legal XQuery expression whose value is a
   parentless attribute node. A piece attribute is a record adjacent
   to an element record; building one inside a holder made the
   attribute report `_holder` as its parent — an invented element in
   the answer.

2. **A constructed element acquires a document it must not have.**
   Making a free-standing element means giving the piece builder a
   document and taking the child back out. Then `fn:root($e)` returns
   that document, and `root($i)//count(following::node())` counts one
   node too many. Measured: QT3 `K2-followingAxis-4` expects
   `0 5 4 0 0 0 0` and got `0 0 5 4 0 0 0 0`. Three AxisStep sets left
   the clean band on this alone.

3. **The document constructor worked** — and it is the exception that
   locates the cause. There, the constructed node IS the document, so
   there is no container to invent.

▶ **Cause: every piece record belongs to a piece document. XDM
constructed nodes are parentless roots.** The piece model cannot
express "a node that is its own tree", and that is not an oversight —
it is what makes the record array, the run-ends and the blit work.

## Two populations of node, with genuinely different requirements

**Parsed nodes** come from a source buffer. The scaffold and piece
representations are built around that fact: content is a SLICE into
octets that were read once and are copied never, which is where the
1.7x over STP and the zero-copy blit come from. Read-only scaffold,
mutable piece. This half is done, gated, and faster than what it
replaced. Nothing here proposes changing it.

**Constructed nodes** have no source buffer. They are built item by
item by a query or stylesheet, they are usually small and often
short-lived, and XDM requires each to be a parentless root until
something copies it somewhere. Forcing them into the piece model buys
none of its advantages — every byte goes to buffer 0 as fresh bytes,
so there is an encode on write and a decode on read where STP simply
held a string — and pays its central constraint.

▶ So the shape of the answer is not "pieces everywhere". It is: keep
pieces for what pieces are good at, and give constructed trees a
representation of their own that we own and can optimise.

## The framing that generalises it (David, 2026-08-18)

> *"There are genuinely different requirements from a tree built from
> a character stream and one built from an event stream (or whatever)
> and there is likely to be more conflict if we optimise for either
> purpose. As long as the navigator works on both — i.e. an event
> stream built tree should appear the same to a stylesheet, XQuery, or
> XPath. It does suit now but as our performance tests show there may
> still be gain to be made so we should de-couple. It also probably
> allows us the third option of a pure character stream sink as a
> choice."*
>
> *"Our current implementation gives us a decent contract and
> benchmark for any changes."*

This is the general statement of what the failed port ran into, and it
changes the spec from "constructed nodes" to something wider.

**The production route is what differs, not the node.** A tree built
from a CHARACTER STREAM has a source buffer and wants slices into it;
a tree built from an EVENT STREAM has no buffer and wants records or
objects it can allocate as the events arrive. Each optimises in a
direction that costs the other — which is exactly the conflict that
surfaced, and it will grow, not shrink, as either side is tuned.

**The invariant is the navigator, and only the navigator.** An
event-stream-built tree must be indistinguishable, to a stylesheet, an
XQuery or an XPath, from a character-stream-built one. That is a
14-generic contract, and it is the whole of what the representations
owe each other. Nothing above the navigator may know which route
built the tree.

**De-couple in order to optimise.** The two are currently entangled
because pieces serve both. XT-Speedo says there is still headroom
(geo-mean 1.09x against SaxonC-HE, ours faster on 50 of 91); the
entanglement is what stops either side taking it.

**The third option this unlocks: a pure character-stream SINK.** Once
"what consumes the events" is a choice rather than a fixed tree
builder, one of the choices is NO TREE — events straight to octets as
the transform runs. That is `backlog_stream_sink`: first byte early,
no result table per request, the shape an HTTP response wants. It is
not reachable while the builder and the tree are one thing.

▶ **So the axis is: production route × consumer.** Character-stream →
tree; event-stream → tree; event-stream → bytes. All three present the
same navigator surface (or, for the sink, terminate before anything
needs to navigate).

## The oracle: the current implementation is the contract AND the benchmark

Not a placeholder to be replaced — a specification with an executable
form. Whatever is built is held to it two ways:

- **Contract.** cxml-stp's observable behaviour through the navigator
  is what every backend must reproduce: node types, names, string
  values, child and attribute sequences, parent and root, in-scope
  namespaces, document order, identity. The project already works this
  way — scaffold-differential (2,446/2,446 against cxml),
  piece-differential, mutation-differential, saxon-differential. This
  one is the same idea applied to the NAVIGATOR SURFACE rather than to
  a pair of implementations.

  ▶ Such a suite would have caught the failed port IMMEDIATELY and
  named the cause, instead of it surfacing as three AxisStep sets
  quietly leaving the clean band. `fn:root` of a constructed element,
  and `parent` of a constructed attribute, are two assertions.

- **Benchmark.** The existing measurements are the floor: piece
  builder 1.7x faster than STP on the 3 MB benchmark document (1,871 ms vs 3,148); the
  STP RTF the largest single allocator at 15.5%; XT-Speedo geo-mean
  1.09x with ours faster on 50 of 91. A new representation that is
  cleaner and slower is not an improvement, and these numbers say so
  without argument.

## What the representation must satisfy

Gathered from what actually broke, not from first principles:

1. **Parentless by construction.** A fresh node is the root of its own
   tree; `parent` is NIL and `fn:root` returns the node itself.
   Attaching means COPYING (XDM constructor semantics), which is what
   `stp:copy` does for us today.
2. **Every node kind free-standing** — element, attribute, text,
   comment, PI, document. The attribute case is the one no
   record-array model gives for free.
3. **A document whose model is XDM's**, not STP's: any number of
   element children, top-level text. (Already proven necessary — 14
   QT3 cases.)
4. **Navigator backend.** The protocol is 14 generic functions
   (`node-type`, `local-name`, `namespace-uri`, `qualified-name`,
   `child-nodes`, `attributes`, `parent-node`, `document-element`,
   `string-value`, `typed-value-of`, `type-annotation`,
   `in-scope-namespace-bindings`, `namespace-uri-for-prefix`,
   `node-p`). Meeting it means XPath, XSLT and XQuery read constructed
   trees unchanged — that is the whole reason this is affordable.
5. **Correct document order and identity** — `is`, `<<`, `>>`,
   `following::`, `preceding::`. This is the requirement that killed
   the piece attempt, so it is the one to design for rather than
   discover.
6. **Namespace fidelity** — in-scope bindings and the prefix as
   written, because serialisation must reproduce it.
7. **Cheap to build.** The XSLT RTF was the largest single allocator
   on the real workload (15.5%). Whatever this is, it must not be
   worse than the STP it replaces.
8. **Serialisable with no cxml / cxml-stp / fxml.**

## Sketch, deliberately boring

A node struct with: kind; name (prefix, local, uri); string value (for
text/comment/PI/attribute); children; attributes; namespace
declarations; parent (NIL for a root).

- **Document order**: compare by walking to the common ancestor. The
  trees are small and short-lived, so this is very likely enough. If
  measurement says otherwise, interval labels or a lazily-assigned
  index can be added BEHIND the same accessors — which is the point
  of owning it.
- **Attachment**: copy on insert. Matches XDM and removes aliasing.
- **Serialisation**: the escaping and namespace logic in
  `src/dom/piece-xml.lisp` is not piece-specific except where it
  blits slices. The version for constructed trees is the same rules
  over a different walk — and the honest question is whether ONE
  serialiser over the NAVIGATOR PROTOCOL should replace both, paying a
  little for pieces (no blit) to have one implementation. Worth
  measuring before deciding; the blit is a real win on big documents.

## The one decision that is not mine

**Does the XSLT result builder stay on pieces?** It moved today and
the gate is green, and it suits pieces — it is a sink filling one
document, which is what pieces are for, and `xsl:copy-of` of a source
subtree is a blit. But XQuery's expression constructors need
constructed nodes, and XQuery result trees flow into XSLT-shaped
serialisation. So either:

- **(a) Both, with a seam.** Pieces for result trees, constructed
  nodes for expression values, and a defined copy at the boundary.
  Keeps today's win; costs one conversion and two representations.
- **(b) Constructed nodes for everything built**, pieces only for
  parsed documents. One builder, one model, simpler seam; gives up
  the blit on `xsl:copy-of` unless constructed nodes learn to
  reference source slices.

(b) is the cleaner architecture and (a) is the cheaper next step.

### MEASURED 2026-08-18, and it settles it: take (b)

The question was what fraction of real XSLT output comes from copying
source subtrees versus fresh construction, because the blit is what
(b) gives up. Instrumented `pb-blit` / `pb-walk-copy` against
`pb-start-element` / `pb-append-text` / `pb-add-attribute`:

    XT-Speedo, 130 cases
      cases using ANY blit :     15 of 130
      blit                 :  2,313 calls, 11,640 nodes moved
      walk-copy            :      0
      fresh construction   : 13,323,291 ops
      => blit is 0.1% of output production

    Real workload — four 3–4 MB WordprocessingML volumes
      VOL01 identity : blit 0 (0 nodes)   fresh 193,635  => 0.0%
      VOL04 identity : blit 0 (0 nodes)   fresh 204,633  => 0.0%
      VOL01 outline  : blit 0 (0 nodes)   fresh 193,642  => 0.0%
      VOL04 outline  : blit 2 (95 nodes)  fresh 209,198  => 0.0%

**The blit is a rounding error, including on the workload it was built
for.** Even the IDENTITY transform does zero blits: `xsl:copy` walks
node by node through `pb-start-element`, and only `xsl:copy-of` blits,
which real stylesheets barely use. So (b)'s stated cost is
approximately nothing, and the seam (a) would preserve buys
approximately nothing.

### ▶ The corollary is the important part, and it changes a requirement

If the piece builder is 1.7x faster than STP while doing essentially
NO zero-copy blitting, then **the win is not copy-avoidance — it is
the representation**: parallel arrays of records against STP's CLOS
object per node. That is a hypothesis the numbers strongly support
rather than a proof, and the way to test it is to build a constructed
representation and measure; but it changes what requirement 7 is
asking for.

Requirement 7 was "cheap to build". It should be read as: **flat and
allocation-light, not a CLOS object per node.** A constructed-node
design that reaches for a class per node kind is the obvious shape and
is the one most likely to give back the 1.7x. Parallel arrays with an
index as the node handle — piece's shape, minus the source buffer and
minus the containing-document requirement — is the shape to beat.

The corpus is also the benchmark for whatever is built: XT-Speedo
geo-mean 1.05x against SaxonC-HE (92 both-succeed, ours faster on 50,
none over 5x slower) as of 2026-08-18.

## Not decided here

Name. Whether attributes are records or objects. Whether a constructed
subtree can hold a slice reference into a parsed buffer (the hybrid
that would let (b) keep the blit).
