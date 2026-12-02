# Dist readiness: Ultralisp, and Quicklisp later

What a Quicklisp-format dist built from these seven repositories offers, how
a user installs from it, and the checklist for listing them. Measured by
internal record plan-0711 (decision 1213, 2026-12-02; its record is
`internal record plan-0711`). The gate's
dependency-pins label holds the index part (`tools/dist-readiness.lisp`).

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
`.asd` files that contributed a system.

**Quicklisp** (blog.quicklisp.org, 2015-01) builds every system on SBCL
Linux/AMD64 with warnings unmuffled; a system that does not build is
excluded by the maintainer, by name (`qlc-meta/excluded-systems.txt` in
quicklisp-projects) or by `.asd` path; each system needs `:author`,
`:description` and `:license`; a dependency outside Quicklisp is requested
too, in dependency order.

## What this repository offers a dist

`cl-xml-vocabularies.asd` is the user surface: 50 systems. The tools tier
(`cl-xml-vocabularies-tools.asd`, 31 systems: tests, the gate's
instruments) and the contrib tier (`cl-xml-vocabularies-contrib.asd`, 4:
the Clack endpoint, the lwcells navigator and its DSL, the form schema)
keep their names, `cl-xml-vocabularies/X`, and are read by
`cl-xml-vocabularies.asd` **the first time one of their systems is asked
for** (its search function), not as it is read. So a dist indexes:

| repository | systems indexed | from |
|---|---|---|
| cl-xml-vocabularies | 61 | `cl-xml-vocabularies.asd` 50; `interface-builder/` 2, `object-xml/` 3, `scxml/` 4, `xforms/` 2 |
| heddle | 5 | `heddle.asd` |
| cl-xml-xmlns | 2 | `cl-xml-xmlns.asd` |
| cl-xmlns-svg, -mathml, -xhtml5, -xlink | 1 each | their `.asd` |

72 in all. The public snapshots of 2026-12-02 predate this: there
`cl-xml-vocabularies.asd` read both tier files as it was read, and the index
offered all 85 root systems (96 for the repository, 107 in all), the test
suites and the lwcells contrib among them. The snapshot rebuilt from a tree
with internal record plan-0711 offers the 61. `.distignore` keeps out
`experiments/` (a fixture `.asd`, not published).

Every indexed system has `:author`, `:description` and `:license` but
`cl-xml-xmlns/test` (a patch below). Names: none of the seven project names,
13 system-file names or 107 system names is taken in Quicklisp 2026-11-29 or
Ultralisp 20261202052000.

## What loads

From clones of the public repositories, in a fresh HOME, one cold SBCL 2.6.9
image a system, `:verbose t` (internal record plan-0711 S1):

- **Quicklisp 2026-11-29 alone:** 105 of 107 load. `cl-xml-vocabularies/clos-navigator`
  and `/transforms` fail: lwcells is in no Quicklisp dist.
- **Ultralisp added:** 107 of 107 (lwcells from Ultralisp's
  kchanqvq-lwcells release). 49 of the libraries come from Ultralisp's
  releases, newer than Quicklisp's.
- No full warning in either; only ASDF's "had style-warnings" summaries,
  some of them in third-party libraries Quicklisp already carries.

From a dist built exactly as quickdist would build it from the repaired
repositories, served locally, with Quicklisp's own client (internal record plan-0711 S2):
every one of the 72 indexed systems installs and loads; the tier systems
load by name once `cl-xml-vocabularies` is installed.

## How a user installs

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
(ql:quickload :cl-xml-vocabularies)
(ql:quickload :cl-xml-vocabularies/impl)
```

**Two steps, `cl-xml-vocabularies` first.** Quicklisp's client
(`compute-load-strategy` in its `setup.lisp`) walks a system's dependencies
through the dist's index with no record of where it has been, stopping only
at systems ASDF already finds. The engine is divided into fine systems that
each name several others, so the walk multiplies: with nothing of this
project installed, asked for `cl-xml-vocabularies/impl` it makes about
20,300,000 steps (`/xpath` 2,300,000; `cl-xml-vocabularies` itself 10,752,
nearly all of them in fxml's and serapeum's dependencies), each a lookup in
every installed dist — a run interrupted after 20 minutes had not finished.
Installed first, `cl-xml-vocabularies` makes every system of the release
visible to ASDF, and the second step walks nothing. Removing the redundant
in-project edges (an edge A→C when another dependency of A reaches C; 134
of them) would leave `/impl` at about 576,000 steps: not a cure, and not
done.

The tier systems (`cl-xml-vocabularies/test`, `/web`, `/clos-navigator`, …)
are not in the index: asked for first, the client says the system is not
found; after the first step they load by name. The W3C test corpora are in
no release (`docs/testing.md`).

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
   systems, the tier systems among them. Rebuilt with internal record plan-0711, 61.
3. **Patches for the sibling repositories** (applied to their snapshots by
   the orchestrator): `internal record plan-0711 (patches)/` —
   `cl-xml-xmlns.patch` gives `cl-xml-xmlns/test` its `:author` and
   `:license`; each sibling's patch adds a "From Ultralisp" install section
   to its README.
4. **This repository's README**, once listed:
   `internal record plan-0711 (patches/cl-xml-vocabularies-README.patch)`
   adds the two-step install above to the Install section.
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
   > (asdf:load-system …) from Quicklisp's dist. Two systems of
   > cl-xml-vocabularies need lwcells, which is not in Quicklisp; they are
   > not in the index (cl-xml-vocabularies-contrib.asd is read on demand).

   Quicklisp asks for portability ("Quicklisp is for portable libraries");
   these libraries are SBCL-only, so the request may be refused on that
   ground alone. heddle and the cl-xmlns-* may be portable — not measured
   here.
