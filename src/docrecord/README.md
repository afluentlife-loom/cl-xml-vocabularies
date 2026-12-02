# docrecord — the typed record a docstring already is

A docstring in this tree is not prose with decorations. Measured
2026-09-03 over `src/` by top-level form: 906 carry a §-citation, 1,638 an
uppercase cross-reference, 507 a date, 96 an "until <date>" history
clause, 73 a project-document path, 71 a stamped measurement, 66 a commit
SHA, 26 a memory link. Four scanners were already reading five of those
kinds, each by regex, each with a measured failure mode. This package
reads them ONCE, from the **form** (via the code DOM) rather than the
line, into one record — so the code graph, the citation corpus and the
gate consume a record and not a string.

## The grammar was measured, not designed

| sigil | meaning | measured 2026-09-03 |
|---|---|---|
| `` `name` `` | a **definition** reference (`pkg:name`, `pkg::name` qualify it) | 979 backticked names, 80.7% resolved before any grammar existed |
| `` `xs:integer` `` | a **vocabulary** term — the prefix is not a package the reading package knows, or is a namespace package | the residue of the above |
| `` `(values a b)` `` | **code** — anything else in backticks, including single words (`for`, `local`, `escape`) | |
| `PARAM` | a **parameter** iff in the enclosing lambda list (the HyperSpec convention) | 24,969 uppercase uses: 19.8% parameters, 60.7% definitions, 19.5% neither |
| `§N.N` | a spec **citation**, by spec-cohesion's own rules | 975 in docstrings |
| `docs/x.md` | a **project document**, present or not | 70 |
| `[[name]]` | a **memory / narrative** link | |
| `Measured 2026-…` | a **measurement** claim; any date is a date; after until/before/since it is history | 50 |
| `1a2b3c4` | a commit SHA | |
| `spec:xslt-30#err-XTSE0265 (confirms) “…”` | an **XLink-shaped citation**: locator (the citation guards' key + a fragment the tracked document carries), a role (confirms / sharpens / gap / artefact / implements / cites), a curly-quoted title checked inside the target's text — the rung above `§N.N`; `:spec-links`, resolved through `spec-queries:pointer` | 3 planted 2026-09-04 |

Uppercase was carrying five meanings and resolved 58%. Backticks were
clean. So backtick is the definition sigil, and an uppercase token that
names a definition is recorded as **legacy typography** — reported,
never failed, migrated by hand.

## What a record holds

```lisp
(docrecord:index)                         ; every record, cached; (docrecord:refresh) rebuilds
(docrecord:record-for 'spec-cohesion::edge-spec-key)
(docrecord:records-for-file "src/spec-cohesion/extract.lisp")
(docrecord:report)                        ; headline counts + the unresolved names in ledger form
```

A record is a plist: `:name :kind :file :line :package :lambda-list
:text`, then `:definitions` (each with `:resolved` — `:loaded`, `:source`,
`:package` or NIL — and `:home`), `:vocabulary`, `:code`, `:parameters`,
`:uppercase-definitions`, `:citations` (`:section` with `:spec` or
`:document`, `:by-directory` when the map guessed), `:documents` (with
`:present`), `:links` (with `:status`), `:dates`, `:measured`, `:history`,
`:shas`. `parse-docstring` is the pure half: text and lambda list in,
classification out, no packages consulted.

## Resolution has tiers, and the record says which

`:loaded` — the reading package sees a symbol of that name that is
fbound, bound, a macro, a class or a type. `:source` — no such symbol is
visible but a definer somewhere in `src/` has that name (a reference to
an unloaded system is not a typo). `:package` — the name is a package.
NIL — the gate's subject: `tools/docrecord-check.lisp` ledgers those
pairs and refuses new ones.

## What the reader cannot read, it says

The code DOM uses the real reader, so a file whose package-local
nicknames belong to an unloaded system loses the forms that use them.
Those files are **abstentions**, named with their warning count by
`(docrecord:abstentions)` and by the gate suite — never silently partial.
Measured with the engine loaded: 18 of 274 files.

## Writing back — one literal, escaping owned here

```lisp
(docrecord:set-docstring 'spec-cohesion::edge-spec-key "new text …")
(docrecord:edit-docstring 'spec-cohesion::edge-spec-key
                          (lambda (old) (concatenate 'string old "…")))
(docrecord:update-docstring record new-text :path scratch-copy)
```

NOT through the code DOM's editor: `serialize-file` pprints any modified
form, which would reprint a whole defun — comments and layout gone — to
move one string. Instead the docstring's **literal** is located in the
file text (its source form is deterministic: `"` + text with `\` and
`"` escaped + `"`), searched from the definition's header, and only that
span is replaced. Then the file is **re-read through the code DOM** and
the docstring compared with what was asked for; on any mismatch the
original bytes are restored and `docstring-write-error` names the file.
A stale record (its text is no longer there) and an ambiguous literal
(twice after the header) are refused the same way. The text is written
exactly as given — no reflow; continuation indentation is the caller's.

`writer-self-test` runs six cells on a scratch copy — hostile text with
quotes, backslashes, a section sign, backticks and a line break; bytes
outside the span identical; the way back byte-exact; both refusals — and
is a check in the `docstring-records` gate suite. Measured 2026-09-03:
6/6, and an identity edit through `edit-docstring` on the real tree left
the file byte-identical.

## Maps — the document owns the bar

A DITA map does not hold topics; it references them and says what they
are for. A map here is a markdown file in `docs/maps/` whose entries
reference **records** — one definition by `` `pkg:name` ``, or every
definer in a `file:` or a `package:` — and name the **slots** each must
carry:

```
# Map: docrecord
Requires: docstring, contract, refs-resolve, parameters
Gap ceiling: 0
## The reader
- file: src/docrecord/grammar.lisp
- `cl-xml-vocabularies/spec-cohesion:edge-spec-key` — requires: citation:XSLT-30
```

Requirement vocabulary: `docstring` · `contract` (an opening paragraph
of at least 20 characters) · `citation` / `citation:KEY` · `parameters`
(every lambda-list name appears as an uppercase word) · `refs-resolve` ·
`measured` · `link`. An unmet slot is a **gap**; `(docrecord:map-report
map)` lists them. The map carries its own `Gap ceiling:` and the
`docstring-maps` gate suite asserts gaps ≤ ceiling per map, TIGHTEN when
fewer — the ratchet lives in the document, next to what it governs. A
map that names a definition the tree lacks, or a requirement the
vocabulary lacks, fails outright.

**Scaffolding**: `(docrecord:map-scaffold map :write t)` gives every
undocumented definer the map covers a skeleton — name, a TODO contract
line, its parameters named — through `insert-docstring`, which finds the
slot with the reader (after the lambda list, or the value form), inserts
the literal, re-reads and compares like every write here.

Measured 2026-09-03 on the two pilot maps: docrecord's own map found 37
undocumented definers and 21 docstrings naming no parameter in the
system that reads docstrings; spec-cohesion's found 14. All 50 were
given real one-line docstrings THROUGH the writer, the 21 fixed through
`edit-docstring`, and both maps now sit at ceiling 0.

## Next

- Maps that scope by **mode** — `implements: XSLT 3.0 §12` on a group,
  so a citation requirement is the group's, not each entry's — and a
  `mapref` to include one map in another.
