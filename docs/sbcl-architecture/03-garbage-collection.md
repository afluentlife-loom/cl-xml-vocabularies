# Part 3: Garbage collection

[The guide's index](index.md) explains the anchors. This page covers which
collector SBCL 2.6.9 uses here and how it decides what to collect, how
pinning works and what it costs, finalizers and immobile space, and what a
program can tune.

## Which collector

2.6.9 has two generational collectors:

- **gencgc**, a copying collector that scans roots conservatively.
- **The mark-region collector** (`mark-region.c` with `pmrgc.c`), whose idea
  is to reclaim memory in place rather than copy it
  [mark-region-idea: src/runtime/mark-region.c:44-46].

The build picks one by feature. Choosing `:mark-region-gc` removes immobile
space [mark-region-drops-immobile: src/cold/shared.lisp:298-299]. The x86-64
macOS runtime makefile compiles `gencgc.c` and `immobile-space.c` whenever
immobile space is on, before it ever looks at mark-region
[gc-config-x86-64-darwin: src/runtime/Config.x86-64-darwin:47-49].

**How to tell, in a running image:** look for `:gencgc` or `:mark-region-gc`
in `(append sb-impl:+internal-features+ *features*)`. This host's SBCL has
`:gencgc` and `:immobile-space`, and no `:mark-region-gc`. The copied
build's runtime objects include `gencgc.o` and no mark-region object. **The
engine runs on gencgc on both builds this guide has seen.** The rest of
this page is about gencgc.

## Generations and the nursery

The generations are numbered:

- 0 to 5 are ordinary generations; generation 0 is the nursery.
- Next is the *pseudo-static* generation, which holds the saved core's
  objects and is never freed.
- Last is a scratch generation the collector uses while it works
  [generations: src/runtime/gencgc-impl.h:175-177].

**When a collection happens.** The nursery's size,
`bytes-consed-between-gcs`, defaults to 5% of the dynamic space, with a
minimum of 1 MB [nursery-default: src/runtime/coreparse.c:1048-1050]. After
each collection the runtime sets the next trigger to the bytes now allocated
plus that size [gc-trigger-set: src/runtime/gencgc.c:4007-4010]. The
allocator's slow path (see [part 2](02-allocation.md)) starts a collection
once allocation passes the trigger
[gc-trigger-check: src/runtime/gencgc.c:4177-4178]. A thread that never
leaves its allocation region never reaches that check. Collection is
decided only at region refills.

On this host's SBCL the default is 53,687,091 bytes, a twentieth of its 1 GiB
default dynamic space. The engine's gates run with
`--dynamic-space-size 3072`. By the same rule that gives a nursery of about
161 MB; this is the rule's arithmetic, not a measurement.

**Promotion.** A generation's survivors are raised to the next generation
once it has been collected `number-of-gcs-before-promotion` times
[promotion-rule: src/runtime/gencgc.c:3924-3926]. The default is 1, and the
minimum average age before an older generation is collected is 0.75
[generation-defaults: src/runtime/coreparse.c:1126-1127].

**What this means for allocation.** A short-lived object that dies before the
next nursery collection costs only the bump of its allocation (part 2). The
collector copies survivors, never the dead. What costs is data that lives
just long enough to be copied once or twice and then dies: for example, a
transformation's intermediate trees, which outlive one nursery and die at the
end of the transformation. That is the case arenas and `dynamic-extent` are
for.

## Roots, pinning and the write barrier

**Roots.** The two platforms scan the stack differently:

- **x86-64:** every word on the stack, and every register in an interrupt
  context, is an *ambiguous* root. Whatever it might point to is pinned
  [roots-x86: src/runtime/gencgc.c:1333-1335].
- **arm64:** only code pointers on the stack are ambiguous. Other references
  are exact and pin nothing
  [roots-arm64: src/runtime/gencgc.c:1340-1343].

A page holding pinned objects is not evacuated. It moves to the new
generation as it stands
[pinned-pages-to-newspace: src/runtime/gencgc.c:3005-3007]. Every other
object in the collected heap may be moved by any collection. So an object's
address (`sb-kernel:get-lisp-obj-address`) is a stable key only while the
object is pinned, or lives where nothing moves (immobile space, below). A
table keyed on addresses must expect its keys to change after any
collection (`sb-kernel::*gc-epoch*` changes with each one).

**`with-pinned-objects`** keeps objects from moving for the duration of its
body [with-pinned-objects-doc: src/compiler/generic/pinned-objects.lisp:17-20].
It works differently on the two platforms:

- **x86-64:** the feature `:conservative-stack-scan` records that ambiguous
  stack words pin what they see
  [conservative-stack-scan: src/compiler/generic/pinned-objects.lisp:14-16].
  The macro only has to keep the object in a stack slot. That is nearly free
  at the point of use.
- **arm64:** the macro conses the objects onto a stack-allocated list bound to
  the special `*pinned-objects*`, which the collector reads
  [pinned-objects-list: src/compiler/generic/pinned-objects.lisp:21-24].
  That is a special binding per use.

On both, a pinned object stops the collector from compacting its page.
Pinning a large buffer for a long time holds its pages in place across
collections.

**The write barrier** is card marking. On x86-64 the compiler emits a byte
store into a card table on each store of a pointer into an object
[card-mark-x86-64: src/compiler/x86-64/memory.lisp:29-34]. This host's SBCL
has `:soft-card-marks`, so its barrier is that store and not page
protection. A raw slot or an unboxed array element (part 1) needs no barrier,
because there is no pointer to record.

## Finalizers and immobile space

`finalize` arranges for a function to be called once nothing refers to the
object, including the function itself [finalize-doc: src/code/final.lisp:189-191].
In a threaded build the function may run in any thread
[finalizer-any-thread: src/code/final.lisp:198-199].

**The finalizer thread.** At the end of every collection, the runtime
increments a run flag that also wakes the finalizer thread
[gc-wakes-finalizer: src/runtime/gencgc.c:4059-4061]. On the Lisp side,
`post-gc` only notifies that thread
[post-gc: src/code/gc.lisp:228-229]. Since 2.4.4 the after-GC hooks run in
the finalizer thread too
[after-gc-hooks-news: NEWS:1183-1184]. `*after-gc-hooks*` documents that
they may run in any thread
[after-gc-hooks: src/code/gc.lisp:83-86].

On each pass, the thread's loop tries to run one background compilation, one
*system finalizer* and one user finalizer
[finalizer-thread-loop: src/code/final.lisp:453-458]. The system finalizer is
`sb-vm::immobile-code-dealloc-1`, whose body exists only under
`:immobile-code` [immobile-code-dealloc: src/code/alloc.lisp:247-249]. It
returns one dead code object to the immobile code allocator's free pool. The
runtime chains those dead objects into a free list during collection
[codeblob-freelist: src/runtime/immobile-space.c:139-141].

**This is the x86-64 finding of internal record of 2026-12-06 and internal record of 2026-12-06.** On x86-64, freeing
compiled code is work the finalizer thread does after a collection, one code
object per pass, interleaved with user finalizers. An engine that compiles
and discards many functions (stylesheets, XPath closures compiled to
code) leaves that work to the finalizer thread. The copied arm64 build has
neither `:immobile-space` nor `:immobile-code` (its generated
`src/runtime/genesis/Makefile.features`), so there the step does nothing and
code is collected like any other object.

**What immobile space holds on x86-64.** Two subspaces:

- fixed-size objects, namely symbols and layouts
  [immobile-fixedobj: src/code/alloc.lisp:89-92];
- code, in a space allocated by TLSF (the "two-level segregated fit"
  allocator) and freed as above.

Objects there never move. That is what lets x86-64 keep a layout in 32 bits
of an instance header (see [part 1](01-object-representation.md)).

## What a program can tune

- `(setf (sb-ext:bytes-consed-between-gcs) n)` sets the nursery size. It is
  5% of dynamic space by default, and a change is lost when a core is saved
  [bytes-consed-between-gcs: src/code/gc.lisp:333-336]. A larger nursery
  means fewer collections, and more short-lived data dying before it is ever
  copied.
- `(sb-ext:gc :full t)` collects every generation. `:gen n` names the oldest
  generation guaranteed to be collected
  [gc-function: src/code/gc.lisp:292-295].
- `sb-ext:generation-number-of-gcs-before-promotion`,
  `generation-minimum-age-before-gc` and
  `generation-bytes-consed-between-gcs` set per-generation policy
  [generation-tuning: src/code/gc.lisp:494-499]. They are documented as
  experimental, gencgc only
  [generation-experimental: src/code/gc.lisp:497-499].
- `sb-sys:without-gcing` suppresses collection, both triggered and explicit
  [without-gcing: src/code/sysmacs.lisp:35-37]. It also defers interrupts.
  It is a correctness tool, not a performance one.
- `--dynamic-space-size` at startup. It is read-only from Lisp.

## Where SBCL's comments explain this, and where they are silent

- **Explained:** root scanning by architecture (`gencgc.c`, above the
  root-scanning code); why `with-pinned-objects` is free on x86
  (`pinned-objects.lisp`); the mark-region design (`mark-region.c`'s
  header); the finalizer store and the finalizer thread's loop
  (`final.lisp`).
- **Silent:**
  - No single comment explains the generations together. The numbering, the
    pseudo-static generation and the defaults are spread over
    `gencgc-impl.h`, `coreparse.c` and `gc.lisp`.
  - No comment says the finalizer thread frees immobile code. It follows
    only from `final.lisp`'s loop and `alloc.lisp`'s function.
  - No comment ties `:soft-card-marks` to a platform's default (this host
    has it).
  - Nothing quantifies what pinning or `without-gcing` costs.
