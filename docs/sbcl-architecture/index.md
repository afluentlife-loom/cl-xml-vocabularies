# SBCL 2.6.9's architecture: a guide for this project

This guide explains how SBCL 2.6.9 lays out objects, allocates and frees
memory, compiles, and generates machine code. It is written for a reader who
knows Common Lisp and this engine but not SBCL's internals. It was written
for David's direction of 2026-12-06 (decision of 2026-12-06): keep Lisp's ergonomics
while gaining strict control of allocation and deallocation, use what SBCL
already offers first, and change SBCL's core only later, once its
architecture is understood. Plan-0810 wrote it
(internal record of 2026-12-06).

## How to read a claim

Every claim about SBCL carries an anchor, written `[ID: FILE:START-END]`.
That is an anchor id, a file in SBCL's source tree, and a range of lines. The tracked table
`data/sbcl-architecture-anchors.sexp` holds each anchor with the exact text it
quotes from those lines. Read the quote there, or open the file at the lines
in any copy of SBCL 2.6.9's source. Files under `src/` and `contrib/` are
relative to the source root. `NEWS` and `COPYING` are relative to the directory
that holds them: `doc/sbcl/` in a binary distribution, the root of a git
checkout.

Where the guide says something no anchor quotes, it says so. That covers
measurements of this project's own SBCL, and inferences that join two
anchored facts. Where SBCL's own comments are silent on a point, the page says
that too, because a silence is where a later reader is most likely to go wrong.

## The parts

1. [Object representation](01-object-representation.md): lowtags,
   widetags, headers, fixnums and immediates, boxed and unboxed objects,
   structure layouts and raw slots, and how specialised arrays are stored.
2. [Allocation](02-allocation.md): how a thread allocates (allocation
   regions, pseudo-atomic, the slow path into the runtime), large objects,
   and what SBCL offers beyond the heap: stack allocation, arenas and
   foreign memory.
3. [Garbage collection](03-garbage-collection.md): gencgc and the
   mark-region collector, generations and the nursery, pinning, finalizers
   and immobile space, and what a program can tune.
4. [The compiler's decisions that cost allocation](04-compiler-allocation.md):
   representation selection, the full-call convention, inlining and block
   compilation, efficiency notes, and what `(speed 3)` changes.
5. [The backends](05-backends.md): from IR1 to IR2 and VOPs, storage
   classes and the register allocator, the generic / x86-64 / arm64 split,
   sb-simd, and how much SBCL promises about its internal packages.
6. [This engine's use of SBCL](06-engine-use.md): each internal-package
   name in docs/sbcl-dependence.md, mapped to the part that explains what
   it touches.

## Which SBCL

The engine is pinned to SBCL 2.6.9. Two builds of it are relevant here, and
they differ:

- **The source this guide reads** is the Homebrew build's `src/`,
  `contrib/` and `doc/` directories. Its runtime object files are an arm64
  build. They include `gencgc.o` and `arena.o`, and contain no mark-region
  object. The build's generated `src/runtime/genesis/Makefile.features`
  lists `:gencgc`, `:sb-futex`, `:system-tlabs`, `:soft-card-marks` and
  `:sb-simd-pack`. It lists no immobile space, no immobile code and no
  compact instance header.
- **The Intel host's SBCL** (x86-64 macOS) was probed once by internal record of 2026-12-06. Its
  features include `:gencgc`, `:immobile-space`, `:immobile-code`,
  `:compact-instance-header`, `:system-tlabs`, `:sb-thread`, `:avx2`,
  `:sb-simd-pack` and `:sb-simd-pack-256`. They do not include
  `:mark-region-gc`. Its default `bytes-consed-between-gcs` is 53,687,091 and
  its default dynamic space is 1 GiB.

Where the two architectures differ, each page names both.

## Checking the guide

The gate cannot hold SBCL's source, so the guide is checked two ways:

- **By hand, against a source tree.** `tools/sbcl-anchors.lisp`'s
  `check-tree` reads each anchor's file and asks whether the quote is still
  inside its lines. An anchor whose text has moved is reported with its new
  lines. One whose text is gone is named. Run it against the next SBCL
  release and you get the list of claims to re-read:

      (load "tools/sbcl-anchors.lisp")
      (sbcl-anchors:check-tree "/path/to/sbcl/" :doc-root "/path/to/doc/sbcl/")

- **In the gate, label sbcl-architecture.** It checks that these pages and
  the table agree. Every reference names a row of the table, with the row's
  file and lines. Every row is cited. Part 6's map covers exactly the
  internal names in `data/sbcl-dependence.sexp`.

## SBCL's licence, and what is quoted here

SBCL derives from CMU CL. CMU CL was released into the public domain, apart
from BSD-style licences on LOOP and on PCL
[copying-cmucl: COPYING:4-8]. Changes since the fork are in the public
domain where that is possible, and under the FreeBSD licence where it is not
[copying-since-fork: COPYING:14-16]. One file carries an MIT licence: the
CityHash mix function adapted in `hopscotch.c`
[copying-cityhash: COPYING:18-18]. The notices to keep are MIT's,
Symbolics', Xerox's and Gerd Moellmann's [copying-notices: COPYING:20-22].
The sb-simd contrib declares itself MIT-licensed
[sb-simd-licence: contrib/sb-simd/sb-simd.asd:4-6].

This repository copies none of SBCL's source. The table quotes short
fragments of 20 to 300 characters, one for each claim, and the label refuses
a longer one. Most come from public-domain files. The few from LOOP, PCL,
`hopscotch.c` or sb-simd would carry their notices.
