# Review brief: Scaffold Mutation Substrate specification

**For a fresh session. Deliverable: a REVIEW of `docs/scaffold-mutation-spec.md`
and `tools/mutation-differential.lisp` — findings, not fixes. No
implementation.** Written 2026-08-16 by the session that produced the
spec (commit `8634ab1`). Same discipline as the brief that produced it
(`docs/scaffold-mutation-brief.md`): every claim below carries what
re-establishes it; the prediction ledger says re-verify rather than
trust, and that applies to the spec you are reviewing AND to this brief.

---

## 0. Read first, in this order

1. `CLAUDE.md` — operational rules.
2. `docs/scaffold-mutation-brief.md` — what the spec was asked to do.
   Its §5 lists eight questions; the spec's §6 claims to answer them.
   Your first job is to decide whether it does.
3. `docs/scaffold-mutation-spec.md` §0, then §6, then §4 in full, then
   §11 (the table of decisions it overturned, with evidence).
4. `memory/backlog_scaffold_mutation.md` — the design of record the
   spec supersedes in places; the ▶ CORRECTIONS block at its top is
   the spec's own account of what it changed. Check the account
   against the spec.
5. `memory/narrative/scaffold-mutation-spec-2026-08.md` — how the spec
   was arrived at, including what the author got wrong along the way
   (seven harness bugs; two design facts that came from working an
   example rather than reasoning; a mid-course re-framing from GC to
   ownership). Read the corrections; they tell you where the
   reasoning was thin.
6. `tools/mutation-differential.lisp` — the executable half. Its
   `*api*` list IS the spec's §5 table; the two must agree by name.

## 1. Session protocol

1. `(authority:check-intent (list :goal :design :substrate "review of docs/scaffold-mutation-spec.md" :rationale …))`.
   Expect a redirect to open a narrative entry; open
   `narrative/scaffold-mutation-review-2026-08.md`, add it to
   `narrative/map.md`, update it CONCURRENTLY.
2. Image over shell. Load `cl-xml-vocabularies/impl`; the graph
   tools need `cl-xml-vocabularies/graph` + `code-tools` loaded before
   `tools/{code-graph,type-graph,source-map}.lisp`. Two known cg gaps
   (design_code_graph_dogfooding items 5–6): callees filtered to
   project packages; `cg:callers` can return NIL where
   `sb-introspect:who-calls` does not — confirm negatives with
   `who-calls`.
3. **The gate stays as it is.** Do not implement anything; do not
   regenerate the Swift repo (see §5); do not tidy the untracked paths
   `SaxonXSLT/`, `docs/scaffold-parser-architecture.md`,
   `local-claude.sh`, `tools/run-tests.sh`.
4. Findings go in the narrative entry and, if the spec is wrong, as
   marked corrections IN the spec (▶ CORRECTION, dated, with the
   evidence) — the same convention the spec used on the backlog. Do
   not silently rewrite.

## 2. Reproduce before reviewing

```lisp
(asdf:load-system "cl-xml-vocabularies/impl")
(load "tools/mutation-differential.lisp")
(mutation-differential:check)        ; expect 90 pass, 0 fail, 11 pending
```

Then re-run at least three rows of spec §2's measurement table
yourself, choosing the ones the decisions lean on hardest:

- `who-calls` on `cl-xml-vocabularies/dom::sn-subtree-end` — the
  spec's "three consumers of index contiguity" claim carries the
  no-delta-list decision (§6.2, §6.8).
- `who-calls` over `CXML-STP`'s exports filtered to project callers —
  "15 mutation edges, two source-side consumers" carries the v1 API
  (§3, §5).
- The whole-document blit timing (§2, 54 ms / 160k records) — carries
  "the mutable document is the piece-document" (§4.2).

If any of the three does not reproduce, that is your first finding.

## 3. What to try to falsify — the load-bearing claims

Ranked by how much falls if they are wrong.

1. **§4.2 — mutable document = piece-document, scaffold read-only.**
   The argument's keystone is "only the piece-document can adopt a
   FOREIGN scaffold's buffers zero-copy" (`pd-register-scaffold`).
   Is there a cheaper way to give the scaffold a buffer vector than
   the spec admits? Would that change the decision?
2. **§4.4 — the worked example.** Reproduce it by hand (or in the
   image with a piece-document built from `<r><a/><b><c/></b><d/></r>`):
   does in-place link mutation + the DERIVED subtree-end rule really
   lie about `b`'s extent after inserting after `b`? If yes, is a
   `run-ends` column the smallest fix, or does a shadow of the link
   columns (the backlog's original overlay) cost less than the spec
   says?
3. **§4.3 — the card-table rule.** "Edit point = the parent whose
   child list changed" dirties exactly the ancestor chain. Find a
   counter-example: an edit that misleads one of the three
   index-scanning consumers WITHOUT dirtying the run they scan. Pay
   particular attention to attribute tombstones (kind 6) — the spec
   says they need no card entry; check `slice-matching-attributes` /
   the piece `attributes` method against that.
4. **§4.6.1 — write sets, especially directionality.** The table says
   `pd-rebuild E` writes E's PREVIOUS sibling's next-link (or the
   parent's first-child). Check that against `pb-blit`'s actual
   splice (`pb-append-child`) and the piece columns; then check the
   claim "under a read of Q, rebuilding Q's next sibling is refused,
   its previous proceeds". The law `per-run-borrows` encodes this —
   is the law right?
5. **§4.6.1 — logical cover.** Conflict = ancestry, tested by walking
   parent links, O(depth) per live borrow per edit. Is that cost
   acceptable at the granularity that would actually be used, or does
   the interval fast path need to be more than "when clean"?
6. **§4.9 — text merging.** The spec requires XQUF-style merge at
   every seam and `count(//text())` parity with the oracle. Is that
   right for a document read through the navigator, or does it force
   work no reader needs? (The oracle re-parses, so it always merges.)
7. **§6.7 — stylesheets scaffold-parsed.** The spec keeps
   `backlog_slice_scaffold`'s "source-side ONLY" by calling the
   rewrite a filtered blit into a piece-document. Is that a genuine
   resolution or a relabelling? Concretely: after the pass,
   `:source-document` is a piece-document while the transform's
   source is a scaffold — the spec says this is the ordinary pipeline
   polymorphism, not the `42935e9` backend switch. Agree?
8. **§8.1 — the filtered blit is expressible.** The brief said "if it
   is not, the spec is wrong." Trace `apply-static-exclusions`
   (`src/xslt/static-exclusion.lisp`) against the `pb-filtered-blit`
   sketch: is every behaviour it has today reproducible with
   `keep-p` + `attribute-fn`? Root `use-when` → `:excluded`, prune
   before shadow substitution, `with-static-namespaces`,
   `*static-stylesheet-document*`.
9. **§7 / suite — the pending laws have NEVER EXECUTED.** Only the
   five live laws have run. Read the nine pending ones as code, not
   prose: wrong arities, paths that don't exist in the corpus doc,
   an `ok` whose message would lie. The author found and fixed
   several of these in the live laws; assume the same rate in the
   pending ones. `random-script` + `oracle-apply` were smoke-tested
   (78 scripts, 7 op kinds, 0 errors); the substrate leg was not.
10. **§12.5 — the three-scales note.** It is marked HYPOTHESIS. Your
    question is not whether it is true but whether it is
    well-formed: are the read → build → commit split and the "owner
    commits in document order of parents" rule actually sufficient
    for `parallel-equals-serial`, or is there an ordering the spec
    has not pinned (e.g. two groups' edits under one parent)?

## 4. Known thin places the author is aware of (check, don't rediscover)

- The static-feature exposure figure (418/8764) was carried from the
  earlier brief, NOT re-measured; the pre-check bounds the cost
  regardless.
- `_use-when` as a shadow attribute is not honoured by today's pass;
  the spec reproduces today's order and files it as a consumer
  question (§13). Whether that is the right split is a fair review
  point.
- The `stale-node` condition type is "preferred; bounds error
  acceptable in v1"; the laws accept any `error`.
- Piece→piece insertion walk-copies in v1 (no `pd-register-piece`).
- The blit that enters edit mode materialises every wrapper and name
  string (§12.2 names the fix). The 54 ms figure is with that cost.
- `pd-edited-p` vs `pd-run-dirty-p` — the spec keeps both (global
  vs per-run); §6.8 is the only consumer of the global one and it is
  not built.
- Attribute `attr-count` "counts slots, not live attributes" once
  tombstones exist — every reader of `attr-count` must skip kind 6.
  The spec asserts this once; check it is not load-bearing somewhere
  it isn't stated.

## 5. The gate, honestly

At `8634ab1` the cold gate is TOTAL 41267 pass / **1 fail** / 11 skip.
The one fail is `swift-emit-drift`: the Swift repo
(`swift-xml-vocabularies/`, its own git repo, master @ 80d2d83) has
`ArgConventions.generated.swift` last regenerated 2026-08-13, and the
CL fn: table gained `fn:snapshot` in the inherited commit `7e82797` on
2026-08-16 — a one-line drift, `snapshot`. `FunctionSignatures
.generated.swift` has never been committed there and is not emitted
by `emit-all` either. Nothing in `8634ab1` is an input to that check.
Remedy is `(cl-xml-vocabularies/swift-emit:emit-all)` + a commit in
the Swift repo — David's call, not the reviewer's. Every suite the
spec touches is green; `mutation-differential` is 90/0/11.

Re-verify: `(cl-xml-vocabularies/swift-emit:check-drift)` and a
scratch `emit-all :output-root` diffed against the committed file.

## 6. What the review must produce

1. A narrative entry (opened first) with each finding as: the claim,
   what you did to test it, what you found, what (if anything) it
   changes.
2. Marked corrections in the spec where it is wrong — dated, with
   evidence — or an explicit "reviewed, stands" line per §3 item in
   the narrative. Silence on an item is not a verdict.
3. A verdict on the pending laws: which are ready to wake as written,
   which need editing before the API lands (edit them — they are
   tests, and fixing a test that has never run is review, not
   implementation).
4. `backlog_scaffold_mutation.md` updated only if the review overturns
   a spec decision; otherwise leave it.
5. The gate re-run and reported with numbers. It should be identical
   to §5 unless you changed a law.

Explicitly NOT the review's job: implementing any API name, building
the filtered blit, choosing the implementation order (the spec's own
suggestion — first consumer first, then general edits, then XInclude
— is a suggestion), regenerating the Swift repo.
