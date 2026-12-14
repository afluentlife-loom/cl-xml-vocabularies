# The reltable — every source file's related links, built at commit

<!-- audience: contributor -->

`data/reltable.xml` answers, for any file: which systems name it, and which
`defpackage` governs the package it is read in. It is **generated**: the
pre-commit hook rebuilds it from the STAGED content (`tools/reltable.lisp`,
`tools/githooks/pre-commit`), and the gate's `reltable` suite refuses a
tracked copy that the tree would not build. Narrative: `reltable-2026-10`.

## Why a table, and why not in each file

DITA's idea, which this follows: links between topics are held in a
**relationship table** in the map, outside both endpoints, and each topic's
"related links" are derived from it at build time. Written into each file, a
backlink drifts the moment a system is edited — the same reason references
here are identities, not coordinates. Derived from the `.asd` at a commit,
it cannot.

## The format: XLink, shaped like a reltable

The link kinds this repository has, enumerated from the tree:

| | kind | from | in this table |
|---|---|---|---|
| N1 | file ∈ system | `.asd` | yes (`has-component`, `has-static-file`) |
| N2 | system depends on system / external | `.asd` | yes (`depends-on`) |
| N3 | file loads after file | `.asd` `:serial`, `:depends-on` | yes (`loads-after`, a `load-order` row per system) |
| N4 | file read in package → its `defpackage` | sources | yes (`read-in`) |
| N5 | definition cites spec section | citation documents | DERIVED, on demand — the complete table (`cites`) |
| N6 | literate block tangles to definition | `data-for` | DERIVED, on demand — the complete table (`tangles-to`) |
| N7 | definition MOVED-FROM a revision | docstrings | not here; fits (locator `rev:…`) |
| N8 | gate suite → test file → system | `verify-everything` | not here; fits |

What the carrier must do, and who does it:

| need | DITA reltable | XLink 1.1 extended link |
|---|---|---|
| typed relationships | no — a `relcolspec`'s `@type` is a topic type | `xlink:arcrole` |
| direction | `@linking` source/target-only, per column | arcs `from` → `to` |
| endpoint inside a file (a definition) | a fragment is a topic/element id | any IRI: revision-URI pointers, XPointer |
| endpoint at another commit | `scope="external"`, uninterpreted | `rev:<repo>@<commit>/…` |
| endpoint outside the repo (an external system) | `topicref` with only a `navtitle` | a local `resource` |
| checked here | no DITA schema here | `cl-xml-vocabularies/xlink` + `reltable.rnc` |

So the canonical form is XLink. Each **row** is an extended link: a `system`
row (its definition, components and static files in load order, its
dependencies), or a `package` row (its definitions, every file read in it).
The cells are locators; hrefs are relative to the repository root
(`xml:base="../"`); a definition is named by its revision-URI pointer
(`docs/design-revision-uris.md`). A file the `.asd` names that the commit
will not hold is a locator with `state="missing"`.

```xml
<package xlink:type="extended" name="cl-xml-vocabularies/fn">
  <definition xlink:type="locator" xlink:href="src/fn/package.lisp#package(cl-xml-vocabularies/fn)"
              xlink:label="definition" xlink:role="urn:cl-xml-vocabularies:reltable:package-definition"/>
  <reader xlink:type="locator" xlink:href="src/fn/datetime.lisp" xlink:label="reader" …/>
  <arc xlink:type="arc" xlink:from="reader" xlink:to="definition"
       xlink:arcrole="urn:cl-xml-vocabularies:reltable:read-in"/>
</package>
```

A file's related links are a query, not a section:
`/*/*[*[@xlink:href = $file]]` — every row it is a cell of.

**Load order** is a row of its own per system (`load-order`), because an
edge joins two FILES and an XLink arc joins LABELS: each file there carries
its own label, `n<i>` — its place in the system's component list — and each
edge is an arc `loads-after` from a file to one it needs loaded first.
ASDF's rules, read lexically: under `:serial` a component follows its
previous sibling; `:depends-on` names siblings; a module stands for all its
files, and its prerequisites are each of theirs. Static files are nodes (a
serial chain runs through them). Checked against ASDF's own parse: 348
edges here. No component in this `.asd` uses `:depends-on` — every edge is
`:serial` — so that rule is held by a hand-derived fixture alone.

**DITA is a projection.** `tools/reltable-to-dita.xsl` writes a DITA map with
two reltables (systems, packages). It is lossy by construction: arcroles
become columns and direction is dropped, because that is what a DITA
reltable can say — which is also why load order is not projected at all: an
edge with no direction is not a load order.

## Building it

Lexically, never READ — the `.asd` and the sources through rev-uri's scanner,
from the git index (one `ls-files`, one `cat-file --batch`) for the hook, or
the working tree for the gate. ~0.6 s for this tree. The hook prints
findings (a file named but not staged; a package defined twice) and does not
refuse; it fails open like the citation check beside it.

A merge that changes the `.asd` on both sides can conflict in this file:
resolve by rebuilding, not by hand —

    (reltable:write-reltable root :reader (reltable:worktree-reader root))

— the `pre-merge-commit` hook does the same for a merge that does not stop.

## Known limits

- A system's pointer reads `form(defsystem common-lisp-user::name)`: rev-uri
  files an uninterned `#:name` under the reading package. It resolves; it is
  rev-uri's identity, not this table's to change.
- N5–N8 are not built yet; the format carries them.

## Its first consumer: rev-uri's package scope

rev-uri expands a source's package prefixes against the commit's
`defpackage` forms (`docs/design-revision-uris.md`). Across a whole commit,
two packages of one name collide, and the one `git grep` lists last wins —
measured: `corpus-cache`, in `tools/` and in a pilot fixture. With the table,
a file's prefixes are read in its SCOPE: the components of every system that
names it, and of every system those depend on (`rev-uri:scope-files`). A
commit without the table, or a file no system names, falls back to the whole
commit.

## The complete table: derived rows, on demand

`data/reltable.xml` holds what the `.asd` and the sources DECLARE. What is
DERIVED from them — first, each definition's spec citations — is never
stored: the citation graph is a pure function of the source text, and a
stored copy is a copy that can silently age. The declared table already names
every file and every definition such a row needs, so the complete table is a
transform of it, run when someone asks:

    (reltable-complete:complete)                      ; the working tree
    (reltable-complete:complete :commit "444efee5")   ; any commit with a table

`tools/reltable-complete.xsl` takes a one-element request (`repo`,
`commit`), copies the declared table at that commit whole, and adds a
`citations` row per file whose definitions cite a specification. It reaches
the derived data through `doc()`, by two read-only URI schemes registered by
`tools/reltable-complete.lisp`:

| URI | answers |
|---|---|
| `citations:<rev-uri>` | the file's citation document at that commit, computed now (a commit's blob is materialised to a temp file: `citation-document` reads from disk) |
| `spec-sections:` | every tracked specification's derived section table (number → anchor) |

so any XSLT processor that knows those schemes and `rev:` can run it.

A row's cells: each citing SCOPE — a definition (`file#pointer`), a `;;;`
section of the file, the file itself — and each cited SECTION as
`spec:<key>#<anchor>`, the § kept as `xlink:title`. One `cites` arc per
(scope, section), `mentions` counting repeats, the citation graph's own rule.
A section the derived tables cannot anchor says why: `untracked` (no document
here) or `unresolved` (the document is here; its section table does not hold
the reference — error-code anchors, for one).

Site pointers are CANONICAL (`rev-uri:canonical-pointer`): a citation
document carries a pointer as the file writes it, `function(fn::|dateTime|)`,
which `resolve` refuses without an `xmlns()` binding; the complete table
gives the package's name, `function(com.afluentlife.fn::|dateTime|)`. 109
sites in this tree are written through a nickname.

Cost: ~5 s at the working tree, ~10 s at a commit (every component's blob in
one `cat-file --batch`, memoised for the request). A request binds its own
memo tables; nothing outlives it.

## Literate links, on demand

A managed file's literate links are DECLARED where they belong — each code
block of its `.xhtml` names, by `data-for`, the definition it tangles to —
so a stored copy would be a second declaration of a link that has an owner.
The complete table derives them: a `literate` row per managed file, each
block (`F.xhtml#xpointer(//*[@id='<its section id>'])`) joined to its
definition (the `data-for` pointer) by a `tangles-to` arc.

Which files are managed is a convention over the TREE, not over the `.asd`:
a `.lisp` under `src/`, `tools/` or `test/` with a sibling `.xhtml`
(`literate:managed-files`). The one managed file today,
`tools/script-pin-check.lisp`, is loaded by the gate by path and named by no
system — so the transform reads the commit's file list through a third
scheme, `files:<rev-uri of the root>` (one `git ls-tree`; `git ls-files` for
the working tree).

A block is addressed by `xpointer()`, not a shorthand `#id`: an XHTML `id`
read without a DTD is not an ID-typed attribute, so a shorthand identifies
nothing (XPointer Framework §3.2). Hrefs escape `[` `]` (not allowed in a
fragment) as well.

**Not yet:** the literate EXPERIMENTS (function documents holding variants,
assembly documents choosing one by `xi:include` — play/lit-experiments)
declare a second kind, assembly → variant. It is derivable the same way; how
such documents are FOUND (named in the `.asd`, a location convention, or an
assembly naming the `.lisp` it tangles to) is that work's decision.
