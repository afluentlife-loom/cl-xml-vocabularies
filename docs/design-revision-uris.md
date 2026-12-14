# Revision URIs — a file at a commit, and a definition in it

<!-- audience: contributor -->

**Status:** design + prototype (`tools/rev-uri.lisp`), 2026-10-01.
Narrative: `revision-uris-2026-10`.
See also `docs/design-review-layer.md`, which answers the Swift/Studio
edit-review invitation out of these pointers.

## The problem

Three kinds of reference in this project point at code or test data, and
none of them names a VERSION:

| Where | Today | What goes wrong |
|---|---|---|
| literate sources | `data-for="tools/x.lisp#script-pins:*exempt*"` | no namespace — a Lisp-2 symbol can name a function AND a variable |
| citation linkbase | `../../src/array/functions-40.lisp#xarray:%7Cempty%7C` | a package NICKNAME; `FN` and `DOM` each name two packages here |
| test fixtures | `"file:///Users/…/test/xslt30-test/…/match02.xml"` (until 52da4667) | a path on one machine, into one checkout |

Narratives and memory cite commits (`ea8857a6`) and paths separately, and
line numbers when they need precision — which is safe only because history
does not move.

## The form

```
rev:<repo>@<commit>/<path>#<pointer>
```

- **`rev:`** — a file as of a revision. Not `git:`, which is the git
  transport's scheme (`git://host/path`).
- **`<repo>`** — a DECLARED name, not a URL: this repository is
  `cl-xml-vocabularies`, and each corpus in `data/corpora.sexp` is a repo
  by its name (`qt3tests`, `xslt30-test`, …). The table says where each one
  lives (local clone, cache, upstream), so a link survives a clone moving.
- **`<commit>`** — a commit, canonicalized to its FULL SHA: an
  abbreviation is accepted on input but can become ambiguous as history
  grows. `WORKTREE` names the live working tree (mutable; see below).
- **`<path>`** — the path in that commit's tree.
- **`#<pointer>`** — an XPointer (W3C XPointer Framework), below. Optional.

### Resolution, cheapest first

1. the corpus cache, when `<repo>@<commit>` is the pinned corpus
   (`~/.cache/cl-xml-vocabularies/corpora/<name>-<commit12>/`);
2. `git cat-file` / `git show <commit>:<path>` in a local clone that has
   the commit;
3. the upstream's raw URL (`https://raw.githubusercontent.com/<org>/<repo>/<sha>/<path>`)
   — the only step that needs the network.

Every resolved `rev:` URI has a SHAREABLE form when its repo has an
upstream: `https://github.com/<org>/<repo>/blob/<sha>/<path>#L<a>-L<b>`,
the lines computed by resolving the pointer at that commit. (This
repository has no remote today, so its URIs resolve locally only.)

## The pointer: XPointer, one scheme per Lisp namespace

The engine already implements the XPointer Framework (`src/xpointer`:
`element()`, `xmlns()`, `xpointer()`), and the Framework is the right
shape for code too:

- **its escaping is defined** — balanced parentheses need none, which is
  what `(setf foo)` and a method's specializers need; `^(` `^)` `^^`
  escape the rest;
- **its parts are tried left to right, the first that identifies
  something wins** (Framework §3.3) — so `#function(p::f)lines(120-140)`
  means "the definition, or failing that these lines";
- **an XML file in the same repo uses the same fragment syntax** —
  `#element(/1/3)`, `#xmlns(x=…)xpointer(//x:rule)` — one resolver for
  `.lisp` and `.xml`.

A Lisp-2 symbol is ambiguous without its namespace, so the scheme names
the NAMESPACE, not the defining macro:

| scheme | identifies | definers |
|---|---|---|
| `function(sym)` | the function cell | `defun` `defmacro` `defgeneric` |
| `function((setf sym))` | a setf function | `defun (setf …)` `defgeneric (setf …)` |
| `method(sym qual… (spec…))` | one method | `defmethod`; specializers as written, unspecialized = `t` |
| `variable(sym)` | the value cell | `defvar` `defparameter` `defconstant` |
| `type(sym)` | a class or type | `defclass` `defstruct` `define-condition` `deftype` |
| `package(name)` | a package | `defpackage` |
| `form(head name)` | any other named top-level form | `define-validation-rule :xtse0010`, `defsystem`, … |
| `form(n)` | the n-th anonymous top-level form (0-based) | `(eval-when …)`, `(declaim …)` |
| `lines(a-b)` / `lines(a)` | lines a to b, 1-based inclusive (GitHub's `#La-Lb`) | — |

A pointer may name a definition more than once (two `defmethod`s with one
specializer list are an error in the file; a re-`defun` is not): the
resolver returns the LAST, the one in force after the file loads.

### Symbols

`<package>::<name>`, lowercase, with the package's FULL name:

- **never a nickname** — nicknames are what the linkbase's `#xarray:…`
  uses, and here `FN` and `DOM` name two packages each;
- **`::` always** — whether a symbol is exported is not its identity;
- **bars for case**: `|Foo|` keeps its case; everything else compares
  case-insensitively;
- **from the file's TEXT, not the image**: an unqualified name belongs to
  the package the file's last `in-package` names, as written. An old
  commit's packages may never have been loaded, so nothing is READ.

### Prefixes: compared expanded, as XPath compares QNames (2026-10-03)

A source file writes `(defun fn:|dateTime| …)`; `fn` there is a LOCAL
nickname of the reading package for `com.afluentlife.fn`. The scanner
records the name as written. Neither the source's prefix nor the
pointer's is ever compared — both are expanded to a package first:

- **the source's**, through its reading package's `:local-nicknames`, then
  global `:nicknames` — read lexically from the commit's own `defpackage`
  forms (`package-index`: one `git grep`, one `cat-file --batch`, memoised
  per commit; ~0.3 s for this tree);
- **the pointer's**, through `xmlns()` parts to its left (XPointer xmlns()
  Scheme) — the pointer's prefix need not be the source's:

      #xmlns(f=com.afluentlife.fn)function(f::|dateTime|)
      #function(com.afluentlife.fn::|dateTime|)        ; the same definition

  An unbound qualifier is a package NAME; one the index knows only as a
  nickname is refused, naming `xmlns()` — the analogue of XPath's
  XPST0081. `function(fn::|dateTime|)` is refused for that reason: `FN`
  names two packages here.

A caller holding only text (literate, the XInclude text/x-lisp
interpreter) has no index, and compares as written. History follows the
WRITTEN identity, so the blob memo stays a function of the blob. The index
is SCOPED to the file: the `defpackage` forms of the systems that name it
and their dependencies, read from the commit's related-links table
(`data/reltable.xml`, `docs/design-reltable.md`) — a DITA reltable's idea:
a file's links derived from the map, not stored in the file. Without a
table at that commit, or for a file no system names, every `defpackage` in
the commit, last one wins.

### Line ranges, and WORKTREE

`lines()` is allowed only with a pinned commit, where it cannot drift —
history is read-only. On `@WORKTREE` it is refused: there, "references are
identities, not coordinates" holds.

## Examples

```
rev:cl-xml-vocabularies@ef3777bf…/src/relaxng/simplify.lisp#function(cl-xml-vocabularies/relaxng::expand)
rev:cl-xml-vocabularies@cd28af0a…/tools/literate.lisp#variable(literate::*schemas*)
rev:cl-xml-vocabularies@WORKTREE/tools/literate.lisp#function(literate::validate-source)
rev:cl-xml-vocabularies@166809df…/test/schematron/conformance/core/rule-order-01.xml#element(/1/1)
rev:qt3tests@83993587711d…/fn/abs.xml
```

## What it replaces, eventually

- literate `data-for` → `#variable(script-pins::*exempt*)` (gains the
  namespace) — DONE 2026-10-01: tools/literate.lisp now scans lexically
  through this module (no READ at all), and LITERATE:MIGRATE-IDENTITIES
  re-addressed the managed files;
- the linkbase's nickname fragments → full-name pointers;
- fixture paths and `file://` URIs → `rev:` URIs through the engine's
  document resolver (`fn:doc('rev:…')`);
- a definition's HISTORY → resolving `#function(x)` at each commit that
  touched its file — by identity, where `git log -L :name:file` uses a
  regex.

## The prototype (tools/rev-uri.lisp)

- `parse-rev-uri`, `resolve` (text of the target, and where it is:
  repo, full commit, path, lines, shareable URL when there is one);
- the fragment parsed by the engine's `xpointer:parse-pointer`; XML
  targets resolved by `xpointer:resolve-pointer`;
- a LEXICAL scanner for Lisp top-level forms — strings, `;` and `#| |#`
  comments, character literals, `|…|` and `\` escapes — that never calls
  READ: no package needs to exist, and `#.` in history never evaluates;
- repos: `cl-xml-vocabularies` (this checkout) and the corpora of
  `data/corpora.sexp`.

Not in the prototype: the https fallback (no remote here to test it), the
`fn:doc` integration, migrating the existing identities.
