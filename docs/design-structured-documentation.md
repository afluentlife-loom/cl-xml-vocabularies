# Structured documentation — design (DRAFT, 2026-09-30)

<!-- audience: contributor -->

**Status:** DECIDED 2026-09-30 — **Option B, literate XHTML** (David),
on the comparison pilot's evidence. The value is not only the prose but
the automation: every further view is a stylesheet over the same source
(a generated TOC, related links), and an MCP server can assemble, for any
code change, the review context that includes all the relevant
documentation. Option A is kept below as the reasoning that led here.

## The decision

Documentation lives in **structured XML, the source of truth**. The
docstring inside a Lisp definition is a **generated projection** of it —
still where a reader (human, `lisp-outline`, `describe`) looks, never where
anyone edits. The editing surface **enforces** that: an API that accepts a
definition's documentation only as a URI, a form builder for people, and a
gate guard for anything that goes around both. A **content-hash
verification cache** keeps the checking cheap.

## Why

1. **Plain text does not bookmark.** A reference into prose or code by
   *line* goes stale on any edit above it. Measured 2026-09-30: a
   two-lines-to-one edit in `test/qt3-driver.lisp` re-staled 48 lines of
   `cohesion.ttl` and 24 rows of `qt3-gap-anchors.md` and failed the gate
   twice — nothing they described had changed. (Fixed separately: both
   generators now address by identity; see "Done first".)
2. **The docstrings are already structured, implicitly.** They carry
   sections by convention — "WHY …", "MEASURED 2026-…", "A FACTOR IS A
   MEASUREMENT, NOT A TOLERANCE", spec citations, named guards. As
   elements those are anchorable, linkable from the citation linkbase, and
   queryable with the engine's own XPath: *every rationale citing a
   measurement older than a date; every function that states a guard and
   names nothing that falsifies it.*
3. **A convention a tool enforces does not have to be remembered.** Most
   of `MEMORY.md`'s disciplines are prose re-read every turn. This moves
   one class of them into the instrument — and that is what makes fast,
   paratelic editing safe.

## Identity: one address for code, docs and citations

A definition's URI is the address `docs/ontology/citation-linkbase.xml`
already uses for code sites — the file, then the qualified definition:

```
tools/corpus-cache.lisp#corpus-cache:corpus-root
```

Its documentation is the element with that `for`. A method adds its
specializers (`#print-object((obj%20my-class)%20stream)` — the anchor
`lisp-patch-form` already takes). Code, its documentation and its spec
citations then share **one** identity: a rename is one event that every
surface follows or reports by name, and nothing addresses a coordinate.

## The document

One XML file per source file, beside the tracked docs
(`docs/api/tools/corpus-cache.xml`), extending **`code-document`'s**
vocabulary (`tools/code-document.lisp` already projects a source file into
XML from code-dom) rather than inventing another:

```xml
<doc for="tools/corpus-cache.lisp#corpus-cache:corpus-root" kind="function">
  <summary>Where the suites read corpus NAME, with SUBPATH merged on.</summary>
  <section role="behaviour">The digest-checked cache when filled; else …</section>
  <rationale measured="2026-09-30" id="never-fills">It never fills — …</rationale>
  <cites xlink:href="…" xlink:arcrole="…:implements"/>
</doc>
```

An XSD for it is written once and drives **both** the API's validation and
a human form (`design_form_schema`, `design_ui_binding_layer` — the
project's schema-to-form work).

## Render and sync

- **Renderer**: XML → docstring text, **deterministic** (fixed wrap width,
  the existing CAPS-heading convention for sections, fixed escaping). It is
  a generated-file writer and needs that discipline, or the guard flaps.
- **`doc-sync FILE`**: for each `<doc>`, replace the docstring of the form
  it names, **by identity**, through the structure editors — never by line
  or offset. Compiled in as today: no load-time `setf documentation`, so an
  image that never loads the doc system still has every docstring.
- **Bootstrap**: existing docstrings → XML by **transform**, not by hand
  (the spec-prose rule). The heading conventions are regular enough to map.
  Round-trip check: extract → render → sync leaves the source byte-identical.

## Enforcement — prevention at the surface, detection at the gate

| Layer | What it does | Catches | Builds on |
|---|---|---|---|
| **Editing API** | For *managed* files, `lisp-edit-form` takes a form **without** a docstring plus `doc`: the URI. It renders and inserts. A literal docstring is **refused** ("docstrings in this file are projections; pass `doc`"); an unresolved URI is refused, naming it. `doc-edit` edits the XML element at a URI, schema-validated, then syncs. | agent edits | `ai-interact-mcp` (ours) |
| **Human form builder** | Generated from the XSD. | human edits | form-schema work |
| **Hook** | A PreToolUse hook **denies** `Edit`/`Write`/`sed` on managed files, pointing at the API. | agents going around the API | the hook already running here (the grep nag), upgraded to deny |
| **Gate parity guard** | `render(xml) ≡ docstring in source` for every managed definition; every `for` resolves; every managed definition has a doc. Red names the element. | merges, hand edits, anything else | the `code-document` parity suite's shape |

**Managed files** are listed in a small tracked manifest, so adoption is
per file and reversible.

## The verification cache — cheap checks, full checks on a miss

Sanctioned tools record, as they write, that the result is verified; any
other change is checked in full once, then cached. It is a **cache of
verification, not a permission system**: an unsanctioned edit that left
the docs consistent is simply re-verified and stops costing anything.

- **Content hashes, not mtimes.** `feedback_restore_mtime_collision`: a
  restore produced files whose mtimes lied, and a cache believed them. Git
  blob ids (`git hash-object`) are the key.
- **The key is every input**, not only the source file — a docstring goes
  stale when the XML changes, or the renderer does:
  `(source-blob, doc-xml-blob, renderer-version) → verified`.
- **Content-addressed, so it lives in `~/.cache`** — valid across
  worktrees and machines, never a merge conflict (a tracked seal would
  change in every commit and conflict on every parallel edit).

**It generalizes to the gate**, which is where it pays most. Freshness
suites over unchanged inputs are much of the gate's cost (last remote run:
`cold-compile-guard` 267 s, `spec-corpus` 175 s, `ontology-freshness`
52 s). Keyed the same way, a *play* gate skips any check whose inputs have
not changed since it last passed.

**The risk is an incomplete key**: an input left out gives a *false skip* —
a green that describes an old tree, worse than a slow check. So:

1. **The landing gate always runs in full.** Memoized checks are for play
   gates; the telic gate never trusts the cache.
2. **Falsify each key**: mutate each declared input in turn and watch the
   check re-run. A mutation that does not is a missing input, found.

## Option B — literate XHTML: the document tangles to the code

The section above makes documentation the source and **projects the
docstrings**. Option B goes one step further: the source of truth is an
**XHTML document** — prose, with the code in `<pre><code>` blocks — and the
whole `.lisp` is **tangled** from it. It is Knuth's WEB / org-babel's
tangle in a format every browser renders and this engine transforms: the
tangle is an XSLT stylesheet run by our own processor, and the source lives
in the same document model as `specs/*.xhtml`, so a citation from code to
specification becomes a hyperlink between two documents of the same kind.

```html
<section id="corpus-cache.corpus-root">
  <h3>Resolving a corpus</h3>
  <p>The suites read the digest-checked cache when it is filled; …</p>
  <pre><code class="language-lisp" data-tangle="tools/corpus-cache.lisp"
             data-for="tools/corpus-cache.lisp#corpus-cache:corpus-root"><![CDATA[
(defun corpus-root (name &optional subpath) …)]]></code></pre>
</section>
```

| | Source of truth | Generated |
|---|---|---|
| today | `.lisp` with docstrings | docs (spec-coverage, ontology …) |
| Option A (above) | XML documentation | the docstrings inside `.lisp` |
| Option B | XHTML (prose + `<code>`) | the entire `.lisp` |

Identity, enforcement at the surface, the content-hash cache and the
parity guard carry over unchanged; what moves is *what is projected*.

**Where literate programming has foundered, and what B must show:**

1. **Every tool sees the generated file.** ASDF, compiler notes, `M-.`,
   backtraces point at `.lisp`. B needs the way back from an error to the
   block — without putting markers in the tangled file (which would break
   byte-identity with today's source).
2. **The structural tools read `.lisp`.** Queries can keep reading the
   tangled file; **edits** must land on the XHTML block. Org's *detangle*
   (edit output, push back) is fragile; enforcement in the other direction
   is what makes B viable — the same API layer as A.
3. **Presentation vs compile order.** First cut: document order, no
   noweb-style chunk references.
4. **Escaping and determinism.** Code in CDATA; the tangle byte-stable.

## Comparison pilot — the decision is made on evidence

Both options on the same file, `tools/corpus-cache.lisp` (a fixture copy),
prototyped in `pilot/structured-docs/` — the editing API as Lisp functions, not yet wired
into `ai-interact-mcp` or a hook (that is the follow-up for whichever wins):

1. **Round trip.** A: `.lisp` → doc XML → render + sync → identical `.lisp`.
   B: `.lisp` → XHTML → tangle (XSLT, our engine) → identical `.lisp`.
2. **The error path** (B's historic weakness). A compile error in a block
   must lead back to its section.
3. **The edit loop.** An edit through the prototype API lands; a raw edit
   to the projection is detected by the parity guard; a rename is reported.
4. **The cache.** A change to any key input re-runs the check.
5. **Ergonomics.** The XHTML read in a browser; the outline of the
   generated `.lisp`; what each costs to author.

If B's error path and edit loop hold, B subsumes A; if not, A stands alone.

## Comparison pilot — results (2026-09-30)

`pilot/structured-docs/doc-pilot.lisp` + `run.lisp`, fixture `pilot/structured-docs/fixtures/corpus-cache.lisp`
(230 lines: 22 forms, 11 docstrings, one header comment run).

| Check | A — doc XML → docstrings | B — XHTML → tangled `.lisp` |
|---|---|---|
| Round trip | **byte-identical** (`.lisp` → XML → render + sync) | **byte-identical** (`.lisp` → XHTML → tangle by our XSLT) |
| API refuses | a literal docstring; no `:doc`; an unknown `:doc` | an edit that renames; code that does not read as one form |
| API accepts, then guard | clean | clean |
| Guard catches | hand-edited docstring → `stale-docstring marker-digest`; rename → `undocumented marker-digest2` | raw edit to the tangled file → `projection-edited-at cache-root` |
| Error path | native (the `.lisp` is the source) | semantic: the compiler's `in: DEFUN CACHED-ROOT` → the block **by name**; reader error at line 106 → the block **by the tangle's source map** — no markers in the tangled file |
| Cache (first / again / input changed / transform changed) | ran / skipped / ran / ran | ran / skipped / ran / ran |
| Size | 3.2 KB XML beside the 12.2 KB source | 18.3 KB XHTML (1.5× the source) |

**Both of B's historic weaknesses held.** The way back from a compiler
diagnostic needs no marker in the tangled file: a semantic error names the
definition (the same identity the block carries), and a reader error's line
maps through the tangle records. Edits land on the block through the API,
and the guard names the block a raw edit touched. By the criterion set
above, **B subsumes A** — at the cost of a larger source document and a
generated `.lisp` that must be tracked (as every other generated artefact
here is, behind a parity guard) or tangled at build.

**What the pilot does not show.** A bootstrapped document is code with
headings: this fixture's prose is one header comment run (7 paragraphs), and
only 1 of 11 docstrings opened with the capitalised-heading convention, so
Option A's "structure" is thin until someone writes it. The value of both
options is in prose written *for* the format — not measurable by a
bootstrap. The next file should be one whose rationale is already long.

**Harness faults the byte-identity check caught** (each would have made a
round trip silently lossy): a Lisp-string escaping layer under the XSLT regex
(fixed by escaping by codepoint); C0 control characters as record separators
(illegal in XML even in text output — private-use characters instead);
`read-from-string` consuming the newline after a docstring
(`:preserve-whitespace`).

**Next, if B:** (1) wire the API into `ai-interact-mcp` — `lisp-edit-form`
on a managed file edits the block; (2) the PreToolUse deny hook; (3) the
gate parity suite behind the content-hash cache; (4) convert a
docstring-heavy file (`tools/perf-ratchet.lisp`) and write its prose for the
format, to judge reading ergonomics on real material.

## Out of scope (first cut)

- `;;` comments inside bodies (rationale blocks) — a later layer, same idea.
- `MEMORY.md` and the narrative files — the same argument applies (they are
  markdown with the same bookmarking problem; `map.md` already calls itself
  a DITA analog, and `cl-dita` is in `local-projects`), but after the
  pilot shows the loop is bearable.

## Pilot

One file: **`tools/corpus-cache.lisp`** — new, small (~15 documented
forms), self-contained. In a play worktree:

1. Vocabulary (extending `code-document`'s) and URI scheme; the XSD.
2. Bootstrap transform: its docstrings → `docs/api/tools/corpus-cache.xml`.
3. Renderer + `doc-sync`; the round-trip is byte-identical.
4. `lisp-edit-form` accepts `doc`, refuses a literal docstring in managed
   files; `doc-edit`.
5. The PreToolUse deny hook for managed files.
6. The gate parity guard, with the content-hash cache in front of it.
7. **Falsify each layer**: a literal docstring through the API; a raw
   `Edit`; a hand-edited docstring slipped past both (the guard); a rename
   (orphan, named); a changed XML with an unchanged source (cache key
   includes the XML).

**Then judge**, before widening: is authoring through the API bearable; are
the XPath questions worth having; does reading code in outlines stay as
good. Next candidates: `tools/perf-ratchet.lisp` (docstring-heavy, measured
rationale), then the gate memo for the freshness suites.

## Done first (2026-09-30)

Identity addressing in the two generators that still emitted line
numbers — `cohesion.ttl`'s `:fromLine`, `qt3-gap-anchors.md`'s line
column. Verified: inserting a line at the top of two cited files leaves
all three generated artefacts byte-identical (control: a line that *is* a
new citation adds exactly one row); the TTL parses, 3,650 triples lighter —
exactly the removed statements.
