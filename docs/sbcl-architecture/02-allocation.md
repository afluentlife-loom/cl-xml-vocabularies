# Part 2: Allocation

[The guide's index](index.md) explains the anchors. This page covers how a
thread allocates on SBCL 2.6.9's heap, what happens to large objects, and the
three places outside the collected heap where a program can put data: the
stack, an arena, and foreign memory. Each is weighed against David's
direction: strict control of allocation and deallocation, built from what
SBCL already offers.

## The fast path: a bump pointer per thread

Each thread allocates from regions it owns, called allocation regions or
TLABs (thread-local allocation buffers). A region is two pointers: where the
next object goes, and the byte after the last usable one
[alloc-region: src/runtime/gencgc-alloc-region.h:11-14]. The regions are
slots of the *thread structure*, a block of per-thread state that also holds
the bounds of the thread's control stack
[thread-tlabs: src/compiler/generic/objdef.lisp:524-527]. Closing a
thread's region (`sb-vm:close-thread-alloc-region`) hands its unused tail
back to the runtime [close-thread-alloc-region: src/code/room.lisp:430-431].
The engine does this before reading bytes consed, so the reading is exact.
Allocating means
adding the size to the free pointer and comparing the result with the end.
If it fits, the free pointer is stored back and the allocation is done:

- On **x86-64** that is `lea`, `cmp`, a conditional jump to an out-of-line
  path, and `mov`
  [inline-alloc-x86-64: src/compiler/x86-64/alloc.lisp:291-294].
- On **arm64** it is a load of both pointers with `ldp`, an `add`, a `cmp` and
  a branch [inline-alloc-arm64: src/compiler/arm64/macros.lisp:218-221].

There are separate regions for conses and for other objects. The runtime's
two entry points are `alloc` (mixed objects) and `alloc_list` (conses)
[alloc-entry-points: src/runtime/alloc.c:251-252]. New objects only go to
pages of the mixed or cons type
[new-object-pages: src/runtime/gencgc-impl.h:114-114].

**Pseudo-atomic.** Allocation runs inside a *pseudo-atomic* section, which
must also cover the new object's initialisation
[alloc-inside-pseudo-atomic: src/compiler/x86-64/alloc.lisp:222-223]. An
interrupt arriving inside the section is deferred and handled at its end
[pseudo-atomic-defers: src/runtime/interrupt.c:942-944]. A pseudo-atomic
section never lets the collector run
[pseudo-atomic-no-gc: src/compiler/x86-64/macros.lisp:279-280]. So the
collector never sees a half-built object.

## The slow path, and large objects

When the region is full, the code calls out to the runtime (`lisp_alloc`).
That is where three things happen: a collection may be triggered (see
[part 3](03-garbage-collection.md)), a fresh region is claimed, and, if the
thread is allocating into an arena, the request goes to the arena instead
[slow-path-arena: src/runtime/gencgc.c:4129-4130]. On x86-64 a page is 32 KiB,
the smallest amount a thread claims for a region
[page-bytes-x86-64: src/compiler/x86-64/parms.lisp:30-33].

An object of at least four pages is *large*
[large-object-size: src/compiler/generic/late-objdef.lisp:31-32]: 128 KiB on
x86-64 under gencgc (this guide's arithmetic). A large object gets pages of
its own. At a collection it is promoted in place, not copied, as long as it
still meets the conditions to stay where it is
[large-object-promoted: src/runtime/gencgc.c:1177-1179]. A big
specialised array therefore costs a collection only the relabelling of its
pages.

## Stack allocation: dynamic-extent

`dynamic-extent` is SBCL's cheapest allocation and its cheapest
deallocation: the object is freed when the frame returns. It is on by
default. While `sb-ext:*stack-allocate-dynamic-extent*` is true, the compiler
believes `dynamic-extent` declarations and stack-allocates what it can
[stack-allocate-switch: src/compiler/early-c.lisp:109-112].

**What can be stack-allocated.**

- `list`, `list*` and `&rest` lists
  [dx-list-forms: src/compiler/generic/vm-ir2tran.lisp:378-383].
- Vectors, closures, and structure instances made by their constructors.
  A structure instance qualifies if it has no raw slots, or on a target whose
  stack is scanned conservatively
  [dx-structures: src/compiler/generic/vm-ir2tran.lisp:21-23]. x86-64 is such
  a target; arm64 is not (see [part 3](03-garbage-collection.md)).
- Since 2.5.6, closures used only as downward funargs, even without a
  declaration
  [dx-downward-funargs: NEWS:644-647].

Apart from closures, which the compiler handles separately, the list is
closed. Each allocator the compiler can put on the stack has a
`stack-allocate-result` optimizer, and a search of the copied source
(lisp-search; `internal record of 2026-12-06`) finds fourteen,
all in `vm-ir2tran.lisp`: structure, instance and funcallable-instance
constructors, array headers, `allocate-vector`, `list`, `list*`, `&rest`
lists, `cons`, `acons`, complex numbers, and `make-list`. A constructor
missing from that list is never stack-allocated, whatever is declared.

The same search finds no use of `with-arena` anywhere in SBCL's own `src/`.
SBCL provides arenas without depending on them itself.

**What cannot.** The value must be made in the same environment as the
declaration that covers it
[dx-same-environment: src/compiler/envanal.lisp:579-580]. In practice, a
helper function that returns a fresh object cannot have that object
stack-allocated in its caller unless the helper is inlined (see
[part 4](04-compiler-allocation.md)).

**What the compiler tells you, and what it does not.** When it ignores
`dynamic-extent` declarations altogether, it says so, but only at
`(speed 3)` [dx-ignored-note: src/compiler/ir1tran.lisp:1637-1638]. When it
accepts a declaration and then cannot honour it for a particular value,
2.6.9 emits no note at all. This guide searched the compiler for such a note
and found none. A declaration that silently heap-allocates is the most likely
way for this engine to think it has controlled allocation when it has not.
Measure the bytes consed; the declaration alone proves nothing.

If a stack-allocated object does not fit in the remaining control stack,
SBCL signals a storage condition rather than crashing
[dx-overflow: src/code/target-error.lisp:2349-2350].

## Arenas

SBCL 2.6.9 has an arena allocator. It is built under the feature
`:system-tlabs`, which every threaded arm64 or x86-64 build gets
[system-tlabs: src/cold/shared.lisp:307-308]. This host's SBCL has it. The
arm64 port arrived in 2.4.4
[arena-arm64-news: NEWS:1190-1191].

**The API is in SB-VM, not SB-EXT.** `arena.lisp` exports it from `sb-vm`
[arena-exports: src/code/arena.lisp:1-5]. The manual's extension package
does not have it, and no NEWS entry from 2.6.0 to 2.6.9 calls it supported.
Treat it as an internal interface (see [part 5](05-backends.md) on what
SBCL promises about `sb-vm`).

- `(sb-vm:new-arena size &optional growth-amount max-extensions)` makes an
  arena. It can grow by `growth-amount` up to `max-extensions` times
  [new-arena: src/code/arena.lisp:75-79]. Its memory is one or more blocks
  from `malloc`, contiguous within a block
  [arena-malloc-blocks: src/code/arena.lisp:68-71].
- `(sb-vm:with-arena (arena) ...)` sends the current thread's allocation into
  the arena for the body. On exit, `unwind-protect` switches back to the heap
  [with-arena: src/code/arena.lisp:131-132].
- `sb-vm:rewind-arena` frees everything in the arena at once: it releases the
  arena's blocks in the runtime
  [rewind-arena: src/code/arena.lisp:53-61]. That is the bulk deallocation
  David's direction asks for.
- `sb-vm:destroy-arena` returns the arena's memory. The arena structure itself
  lived in the arena, so touching it afterwards is a use-after-free
  [destroy-arena-use-after-free: src/code/arena.lisp:118-121].

**The collector scans arenas but does not free them.** Arenas in use are
treated as roots, and the source notes that every arena is scanned in full
[arena-roots: src/runtime/arena.c:454-455]. An arena's objects may point
into the heap. Nothing stops a heap object from pointing into an arena,
though, and after a rewind that pointer dangles. 2.6.9 ships tools to find
such pointers: `sb-vm:c-find-heap->arena`, `sb-vm:show-heap->arena` and
`sb-vm:points-to-arena`. Using arenas safely is a discipline the engine must
keep. No check enforces it.

**When an arena is full.** 2.5.6's NEWS announced that a program can define
a Lisp function to handle arena exhaustion, without naming a platform
[arena-handler-news: NEWS:661-662]. That function is
`sb-vm:*arena-exhaustion-handler*`, called before the arena is extended
[arena-handler-doc: src/code/arena.lisp:274-276]. The handler exists only on
x86-64
[arena-handler-x86-64-only: src/code/arena.lisp:291-291]. In the runtime, the
code that calls it is compiled only where the build has futexes, has no
safepoints, and is x86-64
[arena-handler-guard: src/runtime/arena.c:21-24]. Futexes go to threaded
Linux, FreeBSD and OpenBSD builds, and to macOS only on arm64
[futex-platforms: src/cold/shared.lisp:300-304]. Without the handler, an
arena that reaches its limit calls the runtime's `lose`
[arena-limit-lose: src/runtime/arena.c:343-346], which ends the process.

**On the engine's platforms:**

| Platform | Arenas | Exhaustion handler | An arena hitting its limit |
|---|---|---|---|
| x86-64 Linux | yes | yes | calls the handler |
| arm64 macOS | yes | no (not x86-64) | the process dies |
| x86-64 macOS (this host) | yes | no (no futex) | the process dies |

The last row is confirmed by this host's probe: no `:sb-futex`. The other two
rows are read from the source. On two of the three platforms the engine
would have to size its arenas so that they never fill.

## Foreign memory

`sb-alien` gives fully manual memory:

- `make-alien` allocates with `malloc`, uninitialised, and its memory is
  released with `free-alien` [make-alien: src/code/target-alieneval.lisp:325-329].
- `free-alien` calls `free`
  [free-alien: src/code/target-alieneval.lisp:430-432].
- `with-alien` allocates on the stack by default, for the dynamic extent of
  the form [with-alien-local: src/code/target-alieneval.lisp:167-168].

Foreign memory is not Lisp data. The collector never sees it, and a Lisp
object can be read from it only through accessors such as `sap-ref-64` and
`sap-ref-double`. The bridge the other way is `sb-sys:vector-sap`, the
address of a simple unboxed array
[vector-sap: src/compiler/generic/vm-fndb.lisp:148-149]. It is valid only
while the vector is pinned (see [part 3](03-garbage-collection.md)). The
engine's raw file read uses exactly this pair (see
[part 6](06-engine-use.md)).

## What this means for the engine

From cheapest to most manual:

1. **Unboxed data in place** ([part 1](01-object-representation.md)): typed
   structure slots and specialised arrays allocate nothing per value.
2. **Stack allocation**: free at frame exit, portable across SBCL's
   platforms, but silent when it fails.
3. **Arenas**: bulk deallocation of whole phases. Internal API, and fatal
   when an arena fills on two of the engine's three platforms.
4. **Foreign memory**: full control, outside Lisp's type system.

## Where SBCL's comments explain this, and where they are silent

- **Explained:** the allocation sequence and the pseudo-atomic contract
  (`x86-64/alloc.lisp`, `x86-64/macros.lisp`); the large-object rule
  (`gencgc.c`); which values may be stack-allocated (`envanal.lisp`); the
  layout of an arena and what its exhaustion handler means (`arena.lisp`).
- **Silent:**
  - The pseudo-atomic definition in `x86-64/macros.lisp` points the reader
    elsewhere; the explanation is spread over `interrupt.c`.
  - Nothing says whether arenas are experimental or supported, or what a
    user must do about heap-to-arena pointers beyond the tools to find them.
  - Nothing says the exhaustion handler is absent on arm64 and on x86-64
    macOS; that follows only from the guards quoted above.
  - Nothing reports a `dynamic-extent` declaration that was accepted but not
    honoured.
