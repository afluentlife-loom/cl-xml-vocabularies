<!-- made: ai-drafted -->
# Dist readiness: Ultralisp, and Quicklisp later

What a Quicklisp-format dist built from these seven repositories offers, how
a user installs from it, and the checklist for listing them. Measured by
internal record of 2026-12-02 (decision of 2026-12-02, 2026-12-02; its record is
`internal record of 2026-12-02`), and the one-step
install by internal record of 2026-12-02 (decision of 2026-12-02,
`internal record of 2026-12-02`); the contrib systems
indexed by internal record of 2026-12-03 (decision of 2026-12-03,
`internal record of 2026-12-03`). The gate's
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
the install of the whole release (internal record of 2026-12-03).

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
`/form-schema` and `/web` (internal record of 2026-12-03; until then `cl-xml-vocabularies/X`,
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
with internal record of 2026-12-02 offered 61; with internal record of 2026-12-03, 66. `.distignore` keeps out
`experiments/` (a fixture `.asd`, not published).

Every indexed system has `:author`, `:description` and `:license` but
`cl-xml-xmlns/test` (a patch below). Names: none of the seven project names,
13 system-file names or 107 system names is taken in Quicklisp 2026-11-29 or
Ultralisp 20261202052000; nor is `cl-xml-vocabularies-contrib` or any of its
five system names (internal record of 2026-12-03).

## What loads

From clones of the public repositories, in a fresh HOME, one cold SBCL 2.6.9
image a system, `:verbose t` (internal record of 2026-12-02 S1):

- **Quicklisp 2026-11-29 alone:** 105 of 107 load. The contrib navigator
  and its DSL (now `cl-xml-vocabularies-contrib/clos-navigator` and
  `/transforms`) fail: lwcells is in no Quicklisp dist.
- **Ultralisp added:** 107 of 107 (lwcells from Ultralisp's
  kchanqvq-lwcells release). 49 of the libraries come from Ultralisp's
  releases, newer than Quicklisp's.
- No full warning in either; only ASDF's "had style-warnings" summaries,
  some of them in third-party libraries Quicklisp already carries.

From a dist built exactly as quickdist would build it from the repaired
repositories, served locally, with Quicklisp's own client (internal record of 2026-12-02 S2):
every one of the 72 indexed systems installs and loads; the tier systems
load by name once `cl-xml-vocabularies` is installed. With the contrib
systems indexed (internal record of 2026-12-03), each of them installs and loads in one step
from such a dist, lwcells from Ultralisp.

Removed in 0.2.0: the system `cl-xml-vocabularies/sbcl`, an alias of
`cl-xml-vocabularies/host` in 0.1.0 with no components of its own, and
with it the package nickname `CL-XML-VOCABULARIES/SBCL` and the local
nickname `sbcl` in the engine's packages. A dist that indexed 0.1.0 lists
one system fewer for 0.2.0; a user who asked for the alias asks for
`cl-xml-vocabularies/host`.

## How a user installs

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
(ql:quickload :cl-xml-vocabularies/impl)
```

**One step, for each of the systems the index shows** (61 at internal record of 2026-12-02;
the contrib's five at internal record of 2026-12-03, on an Intel x86-64 Mac, the client's walk
resolving in 26–28 seconds there). With nothing of
this project installed, `cl-xml-vocabularies/impl` resolves in 4 seconds and
the whole cold install (download from a local server, compile, load) took 66
on a 24-core x86-64 Linux host; each of the 61 was installed and loaded so,
one image each (internal record of 2026-12-02 S2).

**Why that needed work.** Quicklisp's client (`compute-load-strategy` in its
`setup.lisp`) walks a system's dependencies through the dist's index with no
record of where it has been, stopping only at systems ASDF already finds: it
makes one call for every *path*. The engine is divided into fine systems
that each name several others, and `cl-xml-vocabularies` alone is 10,752
calls (fxml's and serapeum's dependencies), so until internal record of 2026-12-02 `/impl` was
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
the engine uses. Those are held by the census, `docs/sbcl-dependence.md`:
it names every SBCL name the code reads, and its Upgrade section the order
of the checks. This plan ran on SBCL 2.6.9 only.

### The SBCL window, gated at each release

A public release supports the latest SBCL and every SBCL released in the
12 months before it, by the release dates on sbcl.org's news page. At each
release, on each platform the release names (arm64 macOS, x86-64 Linux and
x86-64 Windows):

1. **List the window** from sbcl.org's news page, and install each version
   side by side (`--prefix`), never over the development pin. A version
   with no binary for the platform is built from its source tarball,
   verified against the signed checksum list beside it on SourceForge
   (`sbcl-VERSION-crhodes.asc`, Christophe Rhodes' key on sbcl.org's keys
   page). On Windows each version's official MSI is extracted, not installed
   (`msiexec /a`, `TARGETDIR` a directory of its own: no administrator, no
   PATH change); the signed list does not cover the MSIs and they are not
   code-signed, so the check is SourceForge's listed SHA-1 and MD5.
2. **Every version: the census check.** Load `cl-xml-vocabularies`, `/dom`
   and `/impl` cold, then `(cl-xml-vocabularies/sbcl-dependence:check)`,
   which records the version's row in the census's version history (commit
   it), and the gate's dependency-pins label. Each must fail 0, on every
   platform. A name SBCL does not build on a platform is listed for that
   platform in the census's `:platform-absent` (data, with its reason; on
   x86-64 Windows the eleven below), and `CHECK` there notes it instead of
   failing it. The list is not a waiver: an absent name it does not list
   fails, a listed name fails on any other platform where it is absent, and
   a listed name that resolves on its platform fails until it is taken off
   the list.
3. **The oldest and the newest: the full gate** (`tools/verify-everything.lisp`,
   `:include-qt3 t`, 3,072 MB, a cold image each), compared case by case
   with the pin's gate at the same commit. Every case that moves is named
   with its cause before the release goes out. These gates are behaviour
   only: no performance or ratchet number is booked from them; those come
   from the pin on a calibrated host. On Windows the full gate is the
   Windows parity gate (`tools/windows-parity.sh`, with
   `WINDOWS_PARITY_WIN_SBCL` the version's `sbcl.exe`), compared case by
   case with the pin's run at the same commit as well as by its verdict. The
   verdict judges a label the platform-difference list names in `:cells` by
   the cells its entry names, so a new Windows red inside it is
   RED; a label named in `:suites` (no result on Windows) is still named
   whole, and a check that passes on one system and is absent on the other
   (a skip, or a name carrying a per-run value) is not judged — the
   case-by-case comparison is what sees those.
4. **A version that cannot load the engine is a finding**, with its cause,
   not something to hide: the release says which versions of the window
   it does not run on and why (README's Dependencies).

A name SBCL moves inside the window is reached through the facade
(`src/host/facade.lisp`, its MOVED IN THE WINDOW section), found in each
home it has had, so the same source loads on every version: one place,
never a `#+`/`#-` scattered in `src/`. **A newer SBCL feature may be used
once every version of the window has it** — once the release that brought
it is older than the window's oldest — and not before; until then the code
reaches it through the facade with a fallback, as `src/dom/byte-scan.lisp`
does for `sb-simd` (on arm64 from SBCL 2.6.7).

Measured on 2026-12-14 (arm64 macOS 27, the window 2.5.11 to
2.6.11, each version built from its signed sbcl.org source; first measured
on 2026-12-08): 2.6.6 to 2.6.11 load the engine cold, check clean (the
census's six arm64 macOS rows) and load every defsystem of the three `.asd`
files — all 92, on every version. 2.6.6 and 2.6.11 ran the full gate against
2.6.9's at the same commit. 2.6.11 moved no failing case. 2.6.6 moved five
checks, none a wrong answer: the perf-ratchet's scan-tags (no `sb-simd`
before 2.6.7, so byte scanning takes its scalar loop; under its ceiling on
2.6.7) and as-items and as-calls (under their ceilings when run alone, on
2.6.6 as on 2.6.9: load); the kernel-splice test's count of average
deliveries still reachable after a full collection (one earlier chunk kept
reachable at some lengths, read conservatively from the stack; bounded, the
same as 2.6.9's at 160,000 deliveries, the values right); and one
cold-compile-guard check that passed when the guard ran alone, twice. The six
cases 2.6.11 moved on 2026-12-08 — the smallest subnormal's digits in three cases,
Unicode 18's two recategorised characters, a garbage-collection fixture, and
code-DOM spans of repeated string literals — have each been repaired or
allowed for since, and pass. 2.5.11 to 2.6.5 do not run on macOS 27 (their
fixed static-space address, moved by SBCL 2.6.6, lp#2156072). Its record is
`internal record of 2026-12-14`; the first
measurement's, `internal record of 2026-12-08`.

Measured on 2026-12-13 and 14 (x86-64 Linux, Ubuntu 24.04, the
window 2.5.11 to 2.6.11, the official sbcl.org binaries; first
measured it on 2026-12-08): all thirteen load the engine cold, check clean
(the census's thirteen x86-64 Linux rows) and load every defsystem of the
three `.asd` files — 86 of 91; the other five the same on every version,
contrib/clos-navigator and contrib/transforms needing lwcells, `/all` needing
cl-xmlns-svg and `/literate-server` and contrib/web clack, none of the three
installed there. 2.5.11 and 2.6.11 ran the full gate against 2.6.9's at the
same commit. 2.6.11 moved no failing case. 2.5.11 moved 27: 22 grouping cases,
a wrong answer — SBCL before 2.6.2 rounds a ratio to a float wrongly (#2139007)
and the grouping keys took that rounding — repaired (the keys round by the
engine's own `PROMOTE-TO-FLOAT`); three float tests whose oracle is SBCL's own
reader or `FORMAT`, wrong the same way (the engine's strings are right); one
garbage-collection count that also fails on 2.6.9 alone; and match-286's
failure digest, a case booked failing on every version. On the repair, 2.5.11
moves those four and no other. Its record is
`internal record of 2026-12-13`.

Measured on 2026-12-18 (x86-64 Windows, Windows 11, the window
2.5.11 to 2.6.11, the official sbcl.org MSIs, extracted under the user's
folder): all thirteen load the engine cold and load every defsystem of the
three `.asd` files — all 102, on every version. SBCL for Windows lacks
eleven names the code reads, on every version, 2.6.9 included, and no other:
SB-POSIX `fsync`, `lockf`, `symlink`, `utimes`, `f-lock` (not a constant)
and `truncate` (not external), SB-BSD-SOCKETS `local-socket`, SB-SYS
`enable-interrupt`, SB-UNIX `sigchld`, `sigchld-handler` and
`unix-getrusage` — read by tools, tests and the facade's re-exported
`symlink`, each off Windows or by name. They are the census's
`:platform-absent` for x86-64 Windows, and the census check fails 0 on all
thirteen (re-checked 2026-12-19, the census's thirteen x86-64 Windows
rows). 2.5.11 and 2.6.11 ran the Windows parity gate against 2.6.9's at
the same commit. 2.6.11 moved no case. 2.5.11 moved three
engine-gap-regressions cells, the float tests whose oracle is SBCL's own
reader or `FORMAT` (wrong before 2.6.2, the same three as on Linux), and no
W3C case; the verdict then read all three runs GREEN, and since 2026-12-19
reads 2.5.11 RED on exactly those three. Its records are
`internal record of 2026-12-18` and
`internal record of 2026-12-19`.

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
   systems, the tier systems among them. Rebuilt with internal record of 2026-12-02, 61; with
   internal record of 2026-12-03, 66 (the contrib's five).
3. **Patches for the sibling repositories** (applied to their snapshots by
   the orchestrator): `internal record of 2026-12-02/` —
   `cl-xml-xmlns.patch` gives `cl-xml-xmlns/test` its `:author` and
   `:license`; each sibling's patch adds a "From Ultralisp" install section
   to its README.
4. **This repository's README**, once listed:
   `internal record of 2026-12-02`
   is superseded by
   `internal record of 2026-12-02`,
   itself superseded by
   `internal record of 2026-12-03`
   (the same section, its contrib sentence the indexed names), which adds
   the one-step install above to the Install section. The snapshot the
   dist is built from must carry internal record of 2026-12-02 and internal record of 2026-12-03 first.
5. **A Quicklisp request, drafted, not posted.** An issue on
   quicklisp-projects (no pull request), one per repository or one naming
   all seven in order:

   > Please add heddle, cl-xml-xmlns, cl-xmlns-svg, cl-xmlns-mathml,
   > cl-xmlns-xhtml5, cl-xmlns-xlink and cl-xml-vocabularies, in that order
   > (each depends only on Quicklisp libraries and the ones before it).
   > Sources: the git repositories at HOME/NAME (the `:homepage` of
   > cl-xml-vocabularies.asd, less its last part), default branch.
   > cl-xml-vocabularies is an XML/XPath/XSLT/XQuery/SPARQL engine for
   > SBCL and Clozure CL. Its implementation-specific code is in one host
   > layer with a backend for each. On SBCL it is gated on the latest
   > release and the releases of the 12 months before it (SBCL 2.6.9 is
   > the development pin). Clozure CL support is new in this early
   > release: the W3C test cases the gate runs on both give the same result
   > case by case, on CCL 1.14 and on CCL master. Loading the engine
   > changes nothing in CCL's compiler: its code avoids the one shape CCL
   > compiles wrongly (a nested specialised-array store), and the fix for
   > that, a guarded load-time patch, is an optional system loaded only on
   > request (cl-xml-vocabularies/ccl-store-patch), to be offered to
   > Clozure CL. heddle is its regular-expression engine; cl-xml-xmlns is
   > a registry of XML namespaces as packages, and the four cl-xmlns-* are
   > vocabularies registered with it. All MIT. Every system has :author,
   > :description and :license and builds on SBCL with
   > (asdf:load-system …) from Quicklisp's dist, but two:
   > cl-xml-vocabularies-contrib/clos-navigator and
   > cl-xml-vocabularies-contrib/transforms need lwcells (GPLv3+), which is
   > not in Quicklisp; please exclude those two by name.

   Quicklisp asks for portability ("Quicklisp is for portable libraries").
   These libraries now run on two implementations, SBCL and Clozure CL,
   and on no other, so the request may still be questioned on that ground.
   heddle and the cl-xmlns-* load on Clozure CL as the engine's
   dependencies; on other implementations they are not measured here.
