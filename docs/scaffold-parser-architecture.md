# Scaffold Parser Architecture

## What it is

The scaffold is a **zero-copy, flat-array XML parser** (`src/dom/scaffold.lisp`, 790 lines). It's the fourth navigator backend — the others being CXML/STP, the piece table, and others. It parses source documents into a memory layout optimized for fast XPath/XSLT traversal. Result trees are the piece table's job; the scaffold is source-side only.

## Data model

A source document becomes **two buffers + parallel arrays**:

- **`source`** — original octets
- **`decoded`** — adjustable, pointer-based buffer for entity-decoded content

Per node, only a handful of `(signed-byte 32)` fields:

| Field | Meaning |
|---|---|
| `kinds` (u8) | 0=document, 1=element, 2=attribute, 3=text, 4=comment, 5=PI |
| `flagbits` (u8) | bit 0 = content decoded, bit 1 = URI decoded |
| `parents`, `next-siblings`, `first-children` | tree structure |
| `attr-counts` | how many attribute records follow contiguously |
| `prefix-/local-/uri-off/lens`, `content-off/lens` | byte offsets+lengths into source/decoded |

- **`ns-declarations`** — hash table (record-index → alist of prefix→uri)
- **Lazy caches** — `wrappers`, `local-strings`, `uri-strings`, `content-strings` (one slot per record, created on first access)
- **Type annotation column** — `type-ids`, `type-names`, `type-name-ids` (schema-aware)

A **`slice-node`** is a lightweight wrapper (doc + index) around a record. EQ is index identity.

## Parsing: one pass over octets

```
scaffold-parse(input) → scaffold-scan(bytes) → finish-scaffold(doc) → scaffold-node(doc, 0)
```

One-pass state machine:
- Skip UTF-8 BOM, refuse UTF-16
- `scan-open-tag()` — attributes raw first, then resolve namespaces
- `scan-text()` — clean runs stay as source slices; anything with entities/CR/`]]>` goes to decoded buffer
- `scan-comment()`, `scan-pi()`, `scan-doctype()`
- DTD internal subsets with entity definitions are **refused**

## Key algorithms

**1. Contiguous subtree layout.** Descendants are a contiguous range of record indices — from past an element's attributes to its next sibling (or nearest ancestor's). `string-value` needs no recursion, just a linear scan of a known range. This is what enables the fast paths.

**2. Byte-level name matching, no strings.** Three specialized functions operate directly on byte slices:
- `slice-name-matches-p` — byte comparison against buffers
- `slice-matching-children` — element children with exact name
- `slice-matching-attributes` — attributes with exact name
- `slice-matching-descendants` — entire descendant set (single linear scan)

**3. Evaluator fast path.** When `apply-step` sees a scaffold node with a resolved name test on `:child` or `:attribute` axes, it never builds the axis list — walkers compare BYTES against buffers and wrap only matches. For `//name`, `apply-descendant-qname-step` uses `slice-matching-descendants` — a single linear scan of the contiguous subtree range. This took `count(//w:p)` from 17.6ms → 0.6ms.

## How it differs from CXML/STP

| Aspect | CXML/STP | Scaffold |
|---|---|---|
| Model | CLOS object tree | Flat parallel arrays (nodes = indices) |
| Memory | Every node is a CLOS instance | One struct per node type, shared |
| Strings | Allocated per node | Byte slices; lazy string creation |
| Namespace | Built into DOM builder | Inline during scan, against scope stack |
| Entity handling | Resolved by builder | Decoded at scan time into side buffer |
| DTD | Full subset | Refused if it defines entities |
| Schema awareness | Separate validation | Type column in record layout |

## Relationship to piece table

The piece table (`src/dom/piece.lisp`) is the **result-side twin** — same flat-array layout but built incrementally by the XSLT engine. The critical connection is **`pb-blit`**: when `xsl:copy-of` copies a subtree from a scaffold source, the piece table creates records referencing the scaffold's own buffers — zero-copy blit.

## Files

- `src/dom/scaffold.lisp` — parser + navigator backend
- `src/dom/piece.lisp` — result-side twin
- `src/dom/navigator.lisp` — the navigator protocol
- `src/eval/eval.lisp` — evaluator fast paths (~4679-4910)
- `tools/scaffold-differential.lisp` — differential gate (2986 W3C corpus files, scaffold vs CXML/STP)
