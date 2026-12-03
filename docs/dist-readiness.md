# Dist readiness: Ultralisp, and Quicklisp later

What a Quicklisp-format dist built from these seven repositories offers, how
a user installs from it, and the checklist for listing them. Measured by
internal record plan-0711 (decision 1213, 2026-12-02; its record is
`internal record plan-0711`), and the one-step
install by internal record plan-0719 (decision 1232,
`internal record plan-0719`); the contrib systems
indexed by internal record plan-0723 (decision 1238,
`internal record plan-0723`). The gate's
dependency-pins label holds the index and the client's walk of it
(`tools/dist-readiness.lisp`).

## How a dist reads a repository

**Ultralisp** builds its dist from the repositories themselves, every five
minutes. Its check (its source, `src/pipeline/checking.lisp`, and the
quickdist commit it pins, 25e59421) does not compile or load a system. In
one SBCL image it reads every `.asd` at any depth, sorted by file name, each
with ASDF's registry rebound to asdf and uiop alone, and indexes as the
file's the systems that load registered **whose primary name is the file's
name**. A root `.distignore` (one regex a line, searched in the `.asd`'s
path relative to the root; no comment syntax) keeps files out. An error
anywhere fails the whole check, and a project whose first check fails has
no release in the dist. A dependency missing from the dist does not fail
it. `systems.txt` lists each system's *direct* dependencies, same-project
ones included, with `(:require …)` dropped; `releases.txt` lists only the
`.asd` files that contributed a system. Quicklisp's client installs a
release by finding, for each `.asd` it lists, the system named as the file
(`install` of a release, its `dist.lisp`): a listed file without one fails
the install of the whole release (internal record plan-0723).

**Quicklisp** (blog.quicklisp.org, 2015-01) builds every system on SBCL
Linux/AMD64 with warnings unmuffled; a system that does not build is
excluded by the maintainer, by name (`qlc-meta/excluded-systems.txt` in
quicklisp-projects) or by `.asd` path; each system needs `:author`,
`:description` and `:license`; a dependency outside Quicklisp is requested
too, in dependency order.

## What this repository offers a dist

`cl-xml-vocabularies.asd` is the user surface: 50 systems. The tools tier
(`cl-xml-vocabularies-tools.asd`, 31 systems: tests, the gate's
instruments) keeps its names, `cl-xml-vocabularies/X`, and is read by
`cl-xml-vocabularies.asd` **the first time one of its systems is asked
for** (its search function), not as it is read, so no index holds it. The
contrib systems (`cl-xml-vocabularies-contrib.asd`: the lwcells navigator
and its DSL, the form schema, the Clack endpoint) are named
`cl-xml-vocabularies-contrib/clos-navigator`, `/transforms`,
`/form-schema` and `/web` (internal record plan-0723; until then `cl-xml-vocabularies/X`,
and dropped by the index), beside `cl-xml-vocabularies-contrib`, which
loads nothing and is there because the client asks a system of the file's
name. So a dist indexes:

| repository | systems indexed | from |
|---|---|---|
| cl-xml-vocabularies | 66 | `cl-xml-vocabularies.asd` 50; `cl-xml-vocabularies-contrib.asd` 5; `interface-builder/` 2, `object-xml/` 3, `scxml/` 4, `xforms/` 2 |
| heddle | 5 | `heddle.asd` |
| cl-xml-xmlns | 2 | `cl-xml-xmlns.asd` |
| cl-xmlns-svg, -mathml, -xhtml5, -xlink | 1 each | their `.asd` |

77 in all. The public snapshots of 2026-12-02 predate this: there
`cl-xml-vocabularies.asd` read both tier files as it was read, and the index
offered all 85 root systems (96 for the repository, 107 in all), the test
suites and the lwcells contrib among them. The snapshot rebuilt from a tree
with internal record plan-0711 offered 61; with internal record plan-0723, 66. `.distignore` keeps out
`experiments/` (a fixture `.asd`, not published).

Every indexed system has `:author`, `:description` and `:license` but
`cl-xml-xmlns/test` (a patch below). Names: none of the seven project names,
13 system-file names or 107 system names is taken in Quicklisp 2026-11-29 or
Ultralisp 20261202052000; nor is `cl-xml-vocabularies-contrib` or any of its
five system names (internal record plan-0723).

## What loads

From clones of the public repositories, in a fresh HOME, one cold SBCL 2.6.9
image a system, `:verbose t` (internal record plan-0711 S1):

- **Quicklisp 2026-11-29 alone:** 105 of 107 load. The contrib navigator
  and its DSL (now `cl-xml-vocabularies-contrib/clos-navigator` and
  `/transforms`) fail: lwcells is in no Quicklisp dist.
- **Ultralisp added:** 107 of 107 (lwcells from Ultralisp's
  kchanqvq-lwcells release). 49 of the libraries come from Ultralisp's
  releases, newer than Quicklisp's.
- No full warning in either; only ASDF's "had style-warnings" summaries,
  some of them in third-party libraries Quicklisp already carries.

From a dist built exactly as quickdist would build it from the repaired
repositories, served locally, with Quicklisp's own client (internal record plan-0711 S2):
every one of the 72 indexed systems installs and loads; the tier systems
load by name once `cl-xml-vocabularies` is installed. With the contrib
systems indexed (internal record plan-0723), each of them installs and loads in one step
from such a dist, lwcells from Ultralisp.

## How a user installs

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
(ql:quickload :cl-xml-vocabularies/impl)
```

**One step, for each of the systems the index shows** (61 at internal record plan-0719;
the contrib's five at internal record plan-0723, on an Intel x86-64 Mac, the client's walk
resolving in 26–28 seconds there). With nothing of
this project installed, `cl-xml-vocabularies/impl` resolves in 4 seconds and
the whole cold install (download from a local server, compile, load) took 66
on a 24-core x86-64 Linux host; each of the 61 was installed and loaded so,
one image each (internal record plan-0719 S2).

**Why that needed work.** Quicklisp's client (`compute-load-strategy` in its
`setup.lisp`) walks a system's dependencies through the dist's index with no
record of where it has been, stopping only at systems ASDF already finds: it
makes one call for every *path*. The engine is divided into fine systems
that each name several others, and `cl-xml-vocabularies` alone is 10,752
calls (fxml's and serapeum's dependencies), so until internal record plan-0719 `/impl` was
20,341,526 calls, some 38 minutes, and an install had to take
`cl-xml-vocabularies` first. Removing redundant edges is not enough: the
edges no graph with the same loads can do without leave `/impl` at 575,645.

**The trunk rule** (the comment at the head of `cl-xml-vocabularies.asd`).
An index keeps a plain dependency and drops a `(:require NAME)` one; ASDF
reads both as the same edge, to the system `NAME`. Each system keeps plain
the few in-project dependencies that together meet every third-party library
its load needs (most often one, its trunk), and writes the others
`(:require ...)`. What ASDF loads, and its order, did not change for any
system. The greatest walk is now `cl-xml-vocabularies/all`, 53,761 calls (6
seconds); `/impl` is 34,376.

| | calls before | calls now |
|---|---|---|
| `cl-xml-vocabularies-scxml/test` | 41,585,895 | 29,057 |
| `cl-xml-vocabularies/impl` | 20,341,526 | 34,376 |
| `cl-xml-vocabularies/xslt` | 2,509,961 | 27,987 |
| `cl-xml-vocabularies/xpath` | 2,327,090 | 27,954 |
| `cl-xml-vocabularies/all` | 53,761 | 53,761 |

**What the gate holds** (dependency-pins): each indexed system walks in under
100,000 calls (`dist-walk`), meets only names a dist has (`dist-walk-known`)
and meets every third-party system its load needs, so that the client
installs it (`dist-walk-externals`). The third-party part of the index is
`data/dist-walk.sexp`, the dists of 2026-12-02; a new library, or a library
whose own dependencies have grown, needs it made again: `make-walk-data` in
`tools/dist-readiness.lisp`, from the dists' `systems.txt` files.

The tools-tier systems (`cl-xml-vocabularies/test`, …) are not in the
index: asked for first, the client says the system is not
found. Once any system of the release is installed they load by name. The
W3C test corpora are in no release (`docs/testing.md`).

## SBCL

The check reads `.asd` files only, so it does not touch the SBCL internals
the engine uses. A user on an SBCL other than 2.6.9 has the upgrade to check
that `docs/sbcl-dependence.md` describes: its census names every internal
SBCL name the code reads, and its Upgrade section the order of the checks.
This plan ran on SBCL 2.6.9 only.

## Checklist for David

1. **Listing.** The seven repositories were added on ultralisp.org on
   2026-12-02 (05:15–05:16 UTC; the checks were queued when read). Each
   repository's address is its home (`:homepage` of
   `cl-xml-vocabularies.asd`) followed by its name; in dependency order:

   ```bash
   home=$(sed -n 's|^ *:homepage "\(.*\)/cl-xml-vocabularies"$|\1|p' cl-xml-vocabularies.asd)
   for s in heddle cl-xml-xmlns cl-xmlns-svg cl-xmlns-mathml cl-xmlns-xhtml5 cl-xmlns-xlink cl-xml-vocabularies; do
     echo "$home/$s"
   done
   ```

   Ultralisp's check does not load dependencies, so the order matters only
   to a reader.
2. **What Ultralisp will build** from the snapshots of 2026-12-02: all
   seven checks pass the reproduction; `cl-xml-vocabularies` indexes 96
   systems, the tier systems among them. Rebuilt with internal record plan-0711, 61; with
   internal record plan-0723, 66 (the contrib's five).
3. **Patches for the sibling repositories** (applied to their snapshots by
   the orchestrator): `internal record plan-0711 (patches)/` —
   `cl-xml-xmlns.patch` gives `cl-xml-xmlns/test` its `:author` and
   `:license`; each sibling's patch adds a "From Ultralisp" install section
   to its README.
4. **This repository's README**, once listed:
   `internal record plan-0711 (patches/cl-xml-vocabularies-README.patch)`
   is superseded by
   `internal record plan-0719 (patches/cl-xml-vocabularies-README.patch)`,
   itself superseded by
   `internal record plan-0723 (patches/cl-xml-vocabularies-README.patch)`
   (the same section, its contrib sentence the indexed names), which adds
   the one-step install above to the Install section. The snapshot the
   dist is built from must carry internal record plan-0719 and internal record plan-0723 first.
5. **A Quicklisp request, drafted, not posted.** An issue on
   quicklisp-projects (no pull request), one per repository or one naming
   all seven in order:

   > Please add heddle, cl-xml-xmlns, cl-xmlns-svg, cl-xmlns-mathml,
   > cl-xmlns-xhtml5, cl-xmlns-xlink and cl-xml-vocabularies, in that order
   > (each depends only on Quicklisp libraries and the ones before it).
   > Sources: the git repositories at HOME/NAME (the `:homepage` of
   > cl-xml-vocabularies.asd, less its last part), default branch.
   > cl-xml-vocabularies is an XML/XPath/XSLT/XQuery/SPARQL engine for
   > SBCL (it uses SBCL extensions and is not portable; SBCL 2.6.9 is the
   > release it is gated on); heddle is its regular-expression engine;
   > cl-xml-xmlns is a registry of XML namespaces as packages, and the four
   > cl-xmlns-* are vocabularies registered with it. All MIT. Every system
   > has :author, :description and :license and builds on SBCL with
   > (asdf:load-system …) from Quicklisp's dist, but two:
   > cl-xml-vocabularies-contrib/clos-navigator and
   > cl-xml-vocabularies-contrib/transforms need lwcells (GPLv3+), which is
   > not in Quicklisp; please exclude those two by name.

   Quicklisp asks for portability ("Quicklisp is for portable libraries");
   these libraries are SBCL-only, so the request may be refused on that
   ground alone. heddle and the cl-xmlns-* may be portable — not measured
   here.
