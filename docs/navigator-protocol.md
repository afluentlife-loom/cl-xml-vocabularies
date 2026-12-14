# The navigator protocol — what a node backend must implement

The XPath/XSLT/XQuery engine is **representation-agnostic**: it runs
over any tree backend that implements the navigator protocol. Three
backends ship today —

- **FXML / rune-DOM** nodes (`src/dom/navigator.lisp`),
- **cxml** DOM nodes (`src/dom/cxml-navigator.lisp`),
- **s-xml** sexp nodes (`src/dom/sxml-navigator.lisp`, `sxml-node`).

A fourth (CLOS schema instances) navigates through the separate
`clos-navigator` for the transforms DSL. This document is the contract
for adding a **new** backend to the *engine's* `cl-xml-vocabularies/dom`
(nickname `nav:`) protocol.

## The principle: the model owns concepts, the backend owns primitives

The data model (XDM — XPath/XQuery Data Model) defines node concepts —
*root*, *document order*, *node identity*, *string-value*, *typed-value*
— as facts about the **model**, not about any host serialisation. A
backend supplies a small set of **primitives**; the engine **derives**
the model concepts from them, once, in shared code.

> **The discipline test (host-leak vs internal):** does a model concept
> have a single owning definition in the model, implemented once and
> derived from the protocol primitives — or is it reconstructed at call
> sites from host structure? Reconstructed-at-call-site ⇒ the host
> representation is leaking into the model, and the concept *will*
> diverge across backends. Owned-by-the-model ⇒ internal, fixable in
> one place.

This file exists because that test failed once: "the root / owning
document of a node" was reconstructed by **four** divergent
hand-walks of host parent pointers (two carried a LOOP
double-call-on-NIL bug; one broke `fn:key` against parameter
documents, one broke 42 `xsl:number` tests). The fix was to make
`root` a single derived model operation (`nav:root`) defined once in
terms of the `parent-node` primitive. See narrative
`node-provenance-protocol-2026-06`.

## Required primitives — implement ALL of these per backend

Each is a generic function in `cl-xml-vocabularies/dom`. Specialise on
your node type (or types). `sxml-navigator.lisp` is the smallest
worked example.

| Generic | Returns | Contract |
|---|---|---|
| `node-p` | boolean | `T` for your node objects; the `(t)` default is `NIL`. |
| `node-type` | keyword | `:document :element :attribute :text :comment :processing-instruction :namespace`. |
| `local-name` | string / nil | Local part; `nil` for document/text/comment. |
| `namespace-uri` | string | `""` when none. |
| `qualified-name` | string | Prefixed name, or `""`. |
| `parent-node` | node / **nil** | The parent, **NIL at the top of the tree**. An **attribute**'s parent is its **owner element**. ← this contract is what makes `root` correct. |
| `document-element` | node | The outermost element of a document node. |
| `child-nodes` | list | Children in document order; a document yields its element child. |
| `attributes` | list | Attribute nodes (or `(name . value)` pairs per the existing methods). |
| `string-value` | string | XPath `string-value` (concatenated descendant text). |
| `typed-value-of` | value(s) | `dm:typed-value`; untyped XML ⇒ `xs:untypedAtomic` of the string-value. |

That is the whole surface. If your backend supplies these correctly,
the engine works — paths, axes, predicates, keys, identity, the lot.

## Derived model operations — DO NOT reimplement these

The model owns these; they are defined once and work for every
conforming backend. A new backend implements **none** of them.

- **`root` (`nav:root`, XDM `fn:root`)** — defined in
  `navigator.lisp` as: follow `parent-node` until it returns `NIL`;
  return the last non-nil node (or the node itself if it has no
  parent; `NIL` for a non-node). Correct *because* the `parent-node`
  contract above guarantees the walk terminates at `NIL` and routes
  attributes through their owner element.
  - **If — and only if — your backend can reach its root in O(1)**
    (e.g. a document pointer on every node), you may *optimise* by
    promoting `root` to a generic with the current body as the default
    method and adding your fast path. Do **not** fork the concept into
    a private helper; that is the exact regression this protocol
    closed.

- **Document order, identity, axis traversal** — derived from the
  primitives by the eval/axis layer. (Axis traversal over *temporary
  trees* was a past leak — engine gap #2, 2026-06-11 — for the same
  reason: an operation assumed the principal-source representation.
  If you find a model operation that behaves differently on your
  backend than on rune-DOM, that is a leak to fix in the shared layer,
  not a special case to add in your backend.)

## Function-argument boundary — node()-typed parameters

Orthogonal to the node protocol but the same disease class: F&O / XSLT
functions whose signature has a `node()` / `item()*` parameter must
declare it in `*fn-arg-conventions*` (`src/eval/eval.lisp`) so the
argument reaches the function **as a node**, not atomised to a string.
A missing entry defaults to `:atomic`, which silently atomises node
arguments — e.g. `fn:key`'s 3rd `node()?` argument was unregistered,
atomised, and the function fell back to the principal source document,
so `key()` against a *parameter* document returned the wrong
document's nodes (2026-06-12). The drift-guard is
`tools/fn-signature-conformance.lisp`: every implemented node()/item()*
function must have a matching convention entry, or the gate goes RED.
When you implement a new such function, add it to **both** tables.

**A dependent's own `fn:` function** (an extension, written in Lisp
against the caller's tree — cl-archive-xpath-wml's eight are the
example) registers by **pushing its row on the head of
`*fn-arg-conventions*`**, a row for every such function even when all
its arguments are atomic. The row is the registration:
`EXTENSION-FUNCTION-P` (`src/eval/eval.lisp`) calls a function an
extension only when the table is no longer `EQ` to the engine's own
(`*engine-fn-arg-conventions*`, its one-`EQ` fast path) and the
function's row is not one of the engine's. An extension is handed the
caller's own nodes at its `:node` positions and what it answers is
admitted into the evaluator (internal record of 2026-11-19). A function with no row — or a
row spliced into the engine's list in place (`nconc`) — cannot be told
from a built-in, so a foreign node it answers (an `stp:element` of a
document it was handed) enters the evaluator unadmitted (internal record of 2026-11-19 R3,
internal record of 2026-11-19).

## Verifying a new backend

Run `tools/verify-everything.lisp` (the gate). A backend that passes
the reader / xsd / coercion suites and keeps QT3 at its baseline
(4653/4660; the 7 known failures are Unicode/precision/HOF, unrelated
to navigation) is conformant. Verify against a **cold** load —
warm-image reloads can leave deleted-package / stale-FASL artifacts
that read as spurious failures (`require :sb-introspect :sb-posix`
before loading in a bare image).
