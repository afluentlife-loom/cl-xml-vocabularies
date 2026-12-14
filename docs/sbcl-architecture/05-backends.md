# Part 5: The backends

[The guide's index](index.md) explains the anchors. This page explains how
SBCL 2.6.9 turns its intermediate representation into machine code, and
where the generic compiler ends and the x86-64 and arm64 backends begin. The
aim is to give enough to judge decisions that reach into SBCL: using sb-simd,
defining VOPs, depending on internal packages (decisions 1454-1457), and the
facade over SBCL's internal names (internal record of 2026-12-06). It is not a tutorial on
writing VOPs.

## From IR1 to machine code

SBCL compiles in two representations:

- **IR1** is a flow graph of Lisp-level nodes. It is where inlining, type
  propagation and the transforms happen.
- **IR2** is a graph of *VOPs* (virtual operations) over *TNs* (temporary
  names, roughly virtual registers).

`%compile-component` runs the backend in a fixed order:

1. **GTN** assigns TNs to lexical variables and chooses calling conventions.
2. **LTN** assigns TNs to expression results
   [compile-component-start: src/compiler/main.lisp:574-578]. LTN makes
   "nearly all the implementation policy decisions", including which VOP
   implements each call
   [ltn-purpose: src/compiler/ltn.lisp:1-3].
3. **Control analysis** orders the blocks.
4. **Stack analysis**, when it is needed.
5. **IR2 conversion** translates the nodes to VOPs, followed by **copy
   propagation** when `speed` is at least `compilation-speed`
   [compile-component-ir2: src/compiler/main.lisp:604-608].
6. **IR2 optimisation**, then **representation selection** (see
   [part 4](04-compiler-allocation.md)), then IR2 optimisation again.
7. **Lifetime analysis**.
8. **Pack**, the register allocator
   [compile-component-pack: src/compiler/main.lisp:633-634].
9. **Code generation**.

For allocation, the phases that matter are LTN (which VOP, which
convention), representation selection (boxed or raw) and pack (whether a raw
value can stay in a register or must spill to the stack).

## VOPs, storage classes and primitive types

A VOP is defined with `define-vop`, and its long reference comment is in
`meta-vmdef.lisp`. Its parts:

- `:args` and `:results` name the *storage classes* (SCs) each operand prefers.
  Other SCs are allowed, at the price of a move
  [vop-scs: src/compiler/meta-vmdef.lisp:1647-1649].
- `:generator` gives a cost and the code to emit. The cost is what LTN and
  representation selection compare
  [vop-generator-cost: src/compiler/meta-vmdef.lisp:1719-1721].
- `:translate` makes the VOP an implementation of named functions, so a call
  of one of those functions can compile to it
  [vop-translate: src/compiler/meta-vmdef.lisp:1768-1770].
- `:arg-types`, `:result-types`, `:policy` and `:guard` restrict when it
  applies.

A *primitive type* lists the storage classes its values may live in
[primitive-type-scs: src/compiler/meta-vmdef.lisp:207-208]. For example, a
fixnum lives in `any-reg` (tagged) or `signed-reg` (untagged)
[fixnum-primtype: src/compiler/generic/primtype.lisp:41-41]. Storage classes
are drawn from *storage bases*:

- **x86-64:** 16 general registers, 32 float registers and 8 mask registers
  [storage-bases-x86-64: src/compiler/x86-64/vm.lisp:193-197].
- **arm64:** 32 general registers, a control stack, a separate
  non-descriptor stack, and 32 float registers
  [storage-bases-arm64: src/compiler/arm64/vm.lisp:104-111].

**The register allocator** is chosen by `*register-allocation-method*`. Its
default is `:adaptive` [regalloc-default: src/compiler/pack.lisp:1725-1727].
Adaptive switches to the iterative Chaitin-Briggs allocator when a block of
the component declares `(speed 3)`
[regalloc-adaptive: src/compiler/pack.lisp:1742-1744]. Otherwise it uses the
greedy one [regalloc-choice: src/compiler/pack.lisp:1771-1774]. This host's
SBCL reports `:adaptive`.

## Generic, x86-64 and arm64

`src/compiler/` holds the compiler proper. `src/compiler/generic/` holds the
machine-independent description of the virtual machine:

- object layouts (`early-objdef`, `objdef`, `late-objdef`; see
  [part 1](01-object-representation.md));
- primitive types (`primtype`) and array element types (`vm-array`);
- the transforms that depend on the representation (`vm-tran`);
- `genesis`, which builds the first core.

Each backend directory (`x86-64/`, `arm64/`, and the rest) holds the
registers and storage classes (`vm.lisp`), the assembler (`insts.lisp`), and
the VOPs: arithmetic, arrays, calls, moves, floats, allocation, and so on.

The two engine platforms differ in ways that matter to it:

- **Argument registers:** three on x86-64 (`rdi rsi rdx`)
  [register-args-x86-64: src/compiler/x86-64/vm.lisp:172-174], four on arm64
  [register-args-arm64: src/compiler/arm64/vm.lisp:85-87]. A call beyond that
  passes arguments on the stack.
- **x86-64 only:** immobile space and immobile code, the compact instance
  header ([part 1](01-object-representation.md),
  [part 3](03-garbage-collection.md)), the arena exhaustion handler
  ([part 2](02-allocation.md)), and the 256- and 512-bit SIMD packs. Those
  packs' VOPs are built only under `:sb-simd-pack-256` and
  `:sb-simd-pack-512`
  [simd-pack-build-order: src/cold/build-order.lisp-expr:406-408].
- **arm64 only:** precise (non-conservative) stack roots for data
  ([part 3](03-garbage-collection.md)).
- **Floating-point modes:** on most backends, reading and setting the modes
  (the trap mask that `sb-int:with-float-traps-masked` changes) compiles to
  a VOP. On x86-64 (and mips) it is implemented in C
  [float-modes-in-c: src/code/float-trap.lisp:50-52], and setting it is a
  foreign call of `arch_set_fp_modes`
  [float-modes-x86-64: src/code/x86-64-vm.lisp:225-226]. So masking float
  traps around an operation costs two foreign calls on x86-64 and a few
  instructions on arm64. docs/sbcl-dependence.md records the engine's
  encounter with this difference.

## sb-simd

`SB-EXT:SIMD-PACK`, the 128-bit pack type, is in the core under
`:sb-simd-pack` [simd-pack-export: src/cold/exports.lisp:415-418]. That
feature is enabled automatically on platforms that implement short-vector
SIMD [simd-pack-feature: src/cold/base-target-features.lisp-expr:123-126].
This host has `:sb-simd-pack` and `:sb-simd-pack-256`; the copied arm64
build has `:sb-simd-pack`.

The **sb-simd contrib** gives one package per SIMD instruction set, with
queries for which sets are available
[sb-simd-purpose: contrib/sb-simd/sb-simd.texinfo:5-8]. Its arm64 and NEON
files are loaded on arm64 only
[sb-simd-files-by-arch: contrib/sb-simd/sb-simd.asd:38-41]. NEON is defined
as an instruction set that includes arm64's
[sb-simd-neon: contrib/sb-simd/code/instruction-sets/neon.lisp:3-5]. arm64
support arrived in 2.6.7 [sb-simd-arm64-news: NEWS:97-98]. On this host,
`(require :sb-simd)` loads it with a package for each x86-64 set from SSE to
AVX-512 and AVX10.

**How sb-simd works:** for each instruction it generates a `defknown` and a
`define-vop` with `:translate`
[sb-simd-defines-vops: contrib/sb-simd/code/define-instruction-vops.lisp:57-62].
It does so in SBCL's own VM package
[sb-simd-in-sb-vm: contrib/sb-simd/code/define-instruction-vops.lisp:1-4].
So sb-simd is the in-tree example of code outside the compiler defining VOPs.
It shows that this is possible from a contrib, and it shows the cost: sb-simd
is tied to SBCL's internal VOP interface and ships with SBCL for that reason.
A VOP defined in this engine's tree would carry the same tie, outside SBCL's
release process.

## What SBCL promises about its packages

The only statement of policy is the first word of each package's docstring
in `src/cold/exports.lisp`:

- **Public:** `SB-EXT`, the "supported extensions"
  [package-sb-ext: src/cold/exports.lisp:37-38]; `SB-ALIEN`, the foreign
  function interface [package-sb-alien: src/cold/exports.lisp:1214-1214].
- **Private:**
  - `SB-INT`, "unsupported extensions"
    [package-sb-int: src/cold/exports.lisp:444-446].
  - `SB-SYS`, whose boundary with `SB-KERNEL` and `SB-VM` the docstring
    admits has "become somewhat blurred"
    [package-sb-sys: src/cold/exports.lisp:1059-1060].
  - `SB-KERNEL` [package-sb-kernel: src/cold/exports.lisp:1454-1458].
  - `SB-IMPL`, "a grab bag of implementation details"
    [package-sb-impl: src/cold/exports.lisp:2462-2462].
  - `SB-C`, the compiler [package-sb-c: src/cold/exports.lisp:2541-2541].
- **Internal:** `SB-VM`, "the default place to hide information about the
  hardware and data structure representations"
  [package-sb-vm: src/cold/exports.lisp:2919-2922].

Only `SB-UNIX` states outright that it makes no guarantee of interface
stability [package-sb-unix: src/cold/exports.lisp:1259-1261]. A name that is
exported from a private or internal package is still private.

**For decisions 1454-1457 and the facade (internal record of 2026-12-06):**

- Arenas (`SB-VM`), raw slot access and array internals (`SB-KERNEL`), VOPs
  (`SB-C`, `SB-VM`) and sb-simd all sit on interfaces SBCL calls private or
  internal.
- `SB-EXT` and `SB-ALIEN` are the only promised surfaces. Of the allocation
  tools in [part 2](02-allocation.md), only `dynamic-extent` (standard Common
  Lisp) and `sb-alien` are on them.

[Part 6](06-engine-use.md) lists which internal names the engine uses today.

## Where SBCL's comments explain this, and where they are silent

- **Explained:** `define-vop` and the storage classes (`meta-vmdef.lisp`'s
  reference comments); each phase's purpose (the header of each phase's
  file); why adaptive register allocation keys on `(speed 3)` (`pack.lisp`);
  what each feature does (`base-target-features.lisp-expr`); sb-simd's model
  (its texinfo).
- **Silent:**
  - `%compile-component` has no overview tying the phases together.
  - No comment says whether code outside SBCL may define VOPs. sb-simd does,
    in SBCL's own VM package.
  - No policy on deprecation or stability exists beyond the docstring
    prefixes.
  - sb-simd's texinfo says nothing of its maturity or its arm64 coverage.
