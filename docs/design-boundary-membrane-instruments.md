# Boundary-membrane instruments — design memo

<!-- audience: contributor -->

> Make the engine's boundaries visible to ourselves, so we can audit
> their integrity instead of discovering breaches as bugs.

## Motivation

Three bugs in the 2026-06-12 node-provenance arc shared one root: the
engine has **boundaries** (model vs host, function vs argument,
document vs document) that are erected by scattered conventions,
enforced nowhere, and invisible to inspection. A boundary you cannot
see is a boundary you cannot audit — so each breach surfaced only as a
runtime symptom (`fn:key` returning the wrong document's nodes; `root`
reconstructed four divergent times).

Common Lisp gives us no membrane by default: host objects and model
objects pass through the same calls as bare values. Our architecture
has been building membranes implicitly. This memo makes them
first-class and **introspectable** — the reconciliation of the
standing tension between the live image's dynamism and the desire for
Rust-style boundary guarantees. We do not add a type checker; we make
the type boundaries we already have visible, queryable, and
gate-checkable.

## The model: boundaries as selectively-permeable membranes

A **membrane** is a boundary that is permeable only through **typed
channels** — it is where a type discipline gets *checked* in an
otherwise untyped substrate. The engine has three:

| Membrane | Inside / Outside | Channels | Integrity rule |
|---|---|---|---|
| **M1 — navigator protocol** | model (XDM) / host trees (cxml-stp, rune-dom, sxml, CLOS) | `node-p`, `node-type`, `parent-node`, `child-nodes`, `string-value`, `typed-value-of` … | model concepts are **derived once** from channels, never reconstructed at call sites |
| **M2 — argument coercion** | a function body / the evaluator's runtime values | `*fn-arg-conventions*` entries (`:node`, `:atomic`, `:item*`, `(:atomic xstype)` …) | every parameter crosses a channel **typed to its body usage** |
| **M3 — document identity** | one tree (a node's own document) / other trees (principal source, parameter docs, `document()` results, temp trees) | `root`, the per-`(name,doc)` key cache, node identity | operations resolve relative to the node's **own** tree, never a privileged default |

### Two breach modes (one property, two sides)

Boundary integrity is **single locus of authority**, seen from two
directions:

1. **Outward leak.** A concept that should be defined *once inside*
   escapes and is reconstructed at the boundary N times.
   *Instance:* `root` rebuilt in 4 divergent helpers (two carrying the
   LOOP double-call bug). Rule violated: derived-once.

2. **Mistransport.** A value crosses through the wrong/untyped channel
   and arrives mis-shaped.
   *Instance:* `fn:key`'s `node()?` argument, lacking a `:node`
   convention, atomized to a string; the function then fell back to
   the privileged principal source (an M3 breach riding on an M2
   breach). Rule violated: channel typed to receiver.

## The instruments

Each tool makes a membrane inspectable and detects one breach mode.

### Tool A — channel-coverage audit (M2 permeability)

Detects **mistransport at the function boundary**: parameters *used
as* a node that cross a non-node channel.

Algorithm (local, per function):
1. From each implemented fn/xslt function's body AST, classify each
   parameter's required shape by usage — applying a *node-only sink*
   (`parent-node`, `child-nodes`, `attributes`, `node-p`,
   `string-value`, `dom:root`, `node-type`, `document-element`, …) to
   a parameter marks it *used-as-node*.
2. Look up that position's declared channel in `*fn-arg-conventions*`.
3. **Breach** = used-as-node ∧ declared channel `:atomic`/default.
   Inverse (declared `:node`, never used as one) is a lint.

Payoff: `tools/fn-signature-conformance.lisp` stops being a
hand-curated manifest (which itself had omitted `key`) — the **body
becomes the source of truth**. The omission class becomes structurally
impossible. The single judgement is the node-only-sink set.

### Tool B — derivation-clone detector (M1 breach finder)

Detects **outward leak**: a model concept reconstructed at multiple
call sites from the same primitives.

Algorithm:
1. Normalize each body to a *shape signature* — alpha-rename locals to
   positional holes, blank literals, keep call/operator structure →
   canonical tree → structural hash. (Bodies are already s-expressions.)
2. Cluster by signature; near-clones via bounded tree-edit distance.
3. Filter to **protocol-relevant** shapes (touching navigator
   primitives) so trivial loops don't flag.
4. Classify by **exit condition** — return-terminal (fixpoint/root)
   vs. return-on-first-match (ancestor search) vs. accumulate — so
   root-walks and `xml:lang`-style ancestor searches don't conflate.
5. Report clusters ≥2 sharing concept + exit-class: *this concept is
   derived in N places; lift to one model op.* The discipline test,
   mechanized.

Tuning: false positives are controlled by the protocol-primitive
filter and the minimum cluster size.

## Phased plan

| Phase | Deliverable | Size |
|---|---|---|
| 0 | **Body-AST layer** — expose `definition → canonical AST` from `cg` as a queryable layer beside the call graph | small |
| 1 | **Tool A** — usage-vs-channel audit; convert `fn-signature-conformance` to a body-derived check; gate-wired | moderate |
| 2 | **Tool B** — `cg:derivation-clones` query + gate guard "no new protocol-primitive derivation-clones" | larger |
| 3 | **M3 provenance audit** (future) — detect privileged-default substitution; crosses into dataflow | hard |
| 4 | **Boundary map** — generated report naming M1/M2/M3, their channels, and live breaches, kept current by the gate | small |

Sequencing: Tool A first — cheaper, higher immediate value, upgrades
an existing gate check, and building it forces Phase 0, which Tool B
reuses. Tool B is the larger investment but guards the whole
derived-once invariant. Phase 3 is the most ambitious (dataflow) and
is spec'd separately once A and B are proven.

## The discipline test (reusable, beyond these tools)

> Does a model concept have a single owning definition derived from the
> protocol — or is it reconstructed at call sites / admitted through an
> untyped channel? The first is a healthy membrane; the second is a
> leak that will diverge across representations.

See also `docs/navigator-protocol.md` (the M1 contract) and narrative
`node-provenance-protocol-2026-06` (the arc that produced this frame).
