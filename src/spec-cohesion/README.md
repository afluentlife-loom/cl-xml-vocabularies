# Spec ↔ Code Cohesion

A small tool that extracts the **spec↔code graph** implicit in the
codebase's comment conventions, makes it queryable, and renders a
browsable coverage report on demand (`emit-coverage-doc`, into the
untracked `build/citation-views/`; `docs/spec-coverage.md` was committed
until 2026-10-02). The graph built from these edges, placed by
containment, is `tools/citation-graph.lisp`.

## What "spec-code cohesion" means

For each W3C spec section (RDF, SPARQL, XPath, …) we cite, every
relevant implementation site has been deliberately stamped with one
of these conventions — four of them, since 2026-08-30:

| Pattern | Edge type | Example |
|---|---|---|
| `§N.N.N` | Spec section | `§17.3` (SPARQL Operator Mapping) |
| `<doc>.md §N` | Project-document section | `docs/typing-rung-scope.md §29` |
| `@grammar/<topic>` | Grammar-production anchor | `@grammar/SubSelect-at-group-top` |
| `W3C <test-id>` | DAWG / RDF-tests anchor | `W3C bev-6` |

The second row is the odd one and is worth reading before you touch the
extractor: it is the SAME `§N` token, told apart by what the prose beside
it names. A section sign in this codebase does not imply a specification.

This file extracts those stamps into a graph of `(node, edge,
node)` triples — spec section ↔ code site — and makes the graph
queryable.

## What it gives you

Three concrete capabilities:

1. **Forward query** — "what code sites implement §17.3?"
2. **Reverse query** — "what spec sections does this function
   implement?"
3. **Coverage gaps** — "what files have no spec citation?" / "what
   spec sections are cited only once?" / "what `@grammar/` topics
   are at only one site?" / "what project documents do we cite that
   are not files in this repo?"

## A section number is not a name

`§5` is cited in **seven** different specifications in this codebase —
XSLT 2.0, SPARQL, RDF Concepts, F&O 3.1, XML Names, XPath 1.0, XPath 3.1.
`§4` is cited in five. Of the 354 distinct section numbers in `src/`,
**113 are cited in more than one specification.**

So the thing a citation identifies is the **pair** `(§N, spec)`, and the
corpus layer always knew it: `*section-titles*` is keyed by
`(spec-id . spec-key)` and `*derived-section-titles*` is an alist per
spec, both because the same `§5.3` is a different section in Turtle and
in RDF/XML.

Only the emitted report read a bare number as a name, and it paid for it.
Until 2026-08-31 each heading took its specification from
`resolve-spec-id-from-sites` — the *directory* of whichever citation the
grouping hash happened to put first. Measured against the artefact:
**555 of 1487 citations were listed under a heading naming a
specification they do not cite, 397 of those headings carrying a section
TITLE.** `src/xslt/instructions.lisp:2062` cites XSLT 2.0 §10.1.2
("Tunnel Parameters") and read as XSLT 3.0 "Passing Parameters to Named
Templates".

Nine of them were worse than wrong-spec: `src/xpath-stream/`,
`src/docx/`, `src/clos-navigator/` and `src/reader/` are directories
`*spec-prefixes*` **deliberately leaves unmapped** — its docstring
records the measurement that refused them, because their `§3` / `§7.2`
resolve equally well in every candidate. Their citations resolve to no
specification at all, and the report showed them as XSLT 3.0 anyway,
borrowed from a neighbour in the group. *The corpus's careful refusal to
guess was being undone one layer up.*

The fix is `edges-by-spec-id-and-key` (group by the pair, key from
`edge-spec-key` so a declaration beats a directory) and
`resolve-spec-id-for-key` (take the spec as an argument instead of deriving
it from a path). `docs/ontology/cohesion.ttl` came out **byte-identical**
across the change: the ontology emitter had been using `edge-spec-key`
all along, so the two emitters had simply disagreed, and only the
markdown was wrong.

## Files

| File | Role |
|---|---|
| `package.lisp` | Public API |
| `extract.lisp` | Walks `src/`, scans every `.lisp` file for the four patterns, builds an edge list |
| `query.lisp` | `sites-for-spec`, `specs-for-file`, `specs-for-function`, `coverage-gaps`, `edges-by-spec-id-and-key` |
| `emit.lisp` | Renders the index as the coverage report (`build/citation-views/spec-coverage.md`, untracked) |

## Quick start

From the REPL:

```lisp
(ql:quickload :cl-xml-vocabularies/spec-cohesion)

;; First query triggers a 2-3s walk; subsequent queries are instant.
;; The cache lives in *cached-edges* for the duration of the image.

;; Forward: what implements §17.3?
;; NOTE: a section number is not unique across specifications — this
;; returns every §17.3 in every spec. Group by the pair when that
;; matters: (spec-cohesion:edges-by-spec-id-and-key edges)
(spec-cohesion:sites-for-spec "§17.3")

;; Reverse: what specs does equality.lisp cite?
(spec-cohesion:specs-for-file "equality.lisp")

;; Coverage gaps
(spec-cohesion:coverage-gaps)

;; After editing source, refresh the cache:
(spec-cohesion:refresh-cache)
;; ⇒ 473 (new edge count)

;; Generate the static report
(spec-cohesion:emit-coverage-doc)
;; ⇒ writes build/citation-views/spec-coverage.md (untracked)
```

All queries accept an explicit edges argument too if you want to
work with a snapshot:

```lisp
(let ((snapshot (spec-cohesion:build-index)))
  ;; ... manipulations on snapshot ...
  (spec-cohesion:sites-for-spec "§17.3" snapshot))
```

## The patterns recognised

Each is matched in any comment or docstring across `src/`:

- **`§N(.N)*`** — Unicode SECTION SIGN (U+00A7) followed by digits
  and dots. Trailing punctuation is trimmed; `§17.3` and `§17.3,`
  both canonicalise to `§17.3`. Bare `§` without digits is not
  matched.

- **`<path>.md §N(.N)*`** — the same token, where the 40 characters
  before it name a markdown document. Becomes a `:doc-section` edge whose
  spec-id is QUALIFIED — `docs/xquery-context-scope.md §4` — and which
  never reaches the spec corpus.

  EXCEPT a document the corpus can resolve. The three DERIVED project
  documents (`typing-rung-scope.md`, `static-typing-scope.md`,
  `scaffold-mutation-spec.md`) have section tables and rows in
  `*declared-documents*`, and the nearest-wins contest below hands them
  to the spec route: the surface form starts five characters after the
  `docs/` path token, so it is nearer. `docs/typing-rung-scope.md §29`
  is therefore a `:spec-section` with a deep link and a title, and only
  documents the corpus does NOT carry become `:doc-section`.

  Written 2026-08-30 in a worktree, found unlanded and ported 2026-09-03,
  and the measurement is the argument. Before the kind existed every
  project-document citation was a `:spec-section` that took a
  specification from the directory its file happens to sit in, and four
  reached a deep link carrying a W3C section's TITLE:
  `docs/xspec-harness-spec.md §4.2` rendered as XSLT 3.0's "XDM
  versions", `docs/xquery-context-scope.md §4` as XQuery 3.1's "Modules
  and Prologs", `docs/scaffold-mutation-spec.md §5` as XML 1.0's
  "Conformance". Not a missing link: a confident wrong one, which is the
  failure the `*declared-documents*` table was built to avoid one level
  up — and one the ghost ratchet (`tools/citation-target-check.lisp`)
  is structurally blind to, because they RESOLVE. Today: 9 `:doc-section`
  edges, 5 to files in this repo, 3 documents not present.

  The resolution is a NEAREST-WINS contest over the document scan and
  `*declared-documents*` together, not two passes — see
  `nearest-declared-document`. Which of a spec and a document qualifies
  a `§` is a question about which one is adjacent to it, and running the
  tables in sequence would answer it by table order instead.

- **`@grammar/<topic>`** — Used to mark a cross-file grammar
  production. The convention (and the seven existing topics) are
  documented in `src/sparql/parser/README.md`.

- **`W3C <test-id>`** — Anchored references to W3C DAWG / RDF-tests
  test IDs. The test-id must be a single identifier
  (letters/digits/hyphen/underscore) immediately after `W3C `.

The extractor is intentionally conservative: false negatives (a
real citation we don't recognise) are acceptable; false positives
(treating a non-citation as one) would pollute the queries. If you
see citations that aren't being extracted, add the pattern to
`extract.lisp`'s scanner and re-run.

## When to use this

Three workflows the graph is built for:

**Touching a spec area** — before changing code that implements
§X, run `(sites-for-spec "§X" edges)` to see every site that
claims to implement it. The set is the audit surface for the
change — and it is deliberately WIDE: `§X` in a different
specification comes back too, because the query matches the number.
Narrow it with `edges-by-spec-id-and-key` when you want one document's
§X, and read "A section number is not a name" above before assuming
the wide set is a bug.

**Adding a new grammar production / spec section** — after stamping
the anchors, re-run `(emit-coverage-doc)` to confirm the new edges
land. The coverage-gap query will show the singleton stamp until
the cross-site stamps are added.

**Periodic audit** — `(coverage-gaps edges)` surfaces:
- files without any spec citation (often utility files; sometimes
  genuine documentation gaps)
- spec-ids cited only once (likely missing cross-reference stamps)
- `@grammar/` topics with only one site (likely single-file
  topics, not cross-cutting — confirm or stamp)
- project documents cited from `src/` that are not files in this
  repo. Three on the first run on main, and none was a typo: one is a
  memory topic file (the maintainer's notes); two are TAILS of
  names WRAPPED across comment lines — `builder.md` for
  `design_schema_aware_sax_builder.md` in `src/xsd/symbol-walker.lisp`,
  `l-2026-05.md` for a narrative file in `src/eval/eval.lisp` — which a
  line-at-a-time scanner cannot see whole. A `:doc-section` edge is
  correct either way; this list is what says the name is partial.

## Not yet (deferred to a future session)

- **Runtime queryability** — currently the graph rebuilds from
  source on each `build-index` call. A static index file emitted at
  build time would let queries run without a full re-walk.

- **Spec corpus linking** — currently `§17.3` is just a string. A
  future version could pull section titles + URLs from the W3C
  spec corpus and resolve `§17.3` → "SPARQL §17.3 Operator
  Mapping → https://...". Then citations become hyperlinks in the
  generated markdown.

- **Drift detection** — "this function's behaviour changed but its
  spec citation didn't" requires tracking citation→site stability
  across commits. Out of scope for v0.1.

The current implementation gets us "the graph is queryable today";
the deferred items make it "the graph is a live integration with
the spec corpus."
