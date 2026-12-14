# Part 4: The compiler's decisions that cost allocation

[The guide's index](index.md) explains the anchors. Much of what a Lisp
program conses is not written in its source at all. The compiler decides
whether a number lives as raw bits in a register or as a heap object. This
page covers where SBCL 2.6.9 makes that decision, which calls force a heap
object, how inlining and block compilation avoid them, and how to make the
compiler tell you.

## Representation selection: where boxing comes from

Every value the compiler handles has a *primitive type*. The primitive type
lists the storage classes the value may occupy. A double-float may sit in a
float register (`double-reg`) or as a pointer to a heap object
(`descriptor-reg`)
[double-float-primtype: src/compiler/generic/primtype.lisp:92-92].
*Representation selection* chooses one storage class for each value, and
inserts a move wherever two choices meet
[represent-purpose: src/compiler/represent.lisp:2-5].

A move from a raw representation to a descriptor is **boxing**, and it has a
cost the compiler counts:

- **double-float:** the move allocates a 16-byte heap object, cost 13
  [box-double: src/compiler/x86-64/float.lisp:164-170].
- **single-float:** the move only shifts and tags, cost 4, and allocates
  nothing, because a single-float is immediate on 64-bit (see
  [part 1](01-object-representation.md))
  [box-single: src/compiler/x86-64/float.lisp:152-159].
- **word to integer:** the move makes a fixnum when the value fits and a
  bignum when it does not. Its cost is set to the worst case deliberately
  [box-word: src/compiler/x86-64/move.lisp:325-328].

## Making the compiler say where it boxes

An efficiency note is issued for a move whose cost reaches
`*efficiency-note-cost-threshold*`, which is 5
[note-threshold: src/compiler/ltn.lisp:889-891];
[coerce-note: src/compiler/represent.lisp:466-468]. So boxing a double
(cost 13) is noted, and tagging a single-float (cost 4) never is. The note
reads "doing float to pointer coercion (cost 13)".

Notes are suppressed unless `speed` or `space` exceeds `inhibit-warnings`
[coerce-note-policy: src/compiler/represent.lisp:368-369]. The default
policy sets every quality to 1, so **no efficiency note appears until a file
declares `(speed 2)` or more**. At `inhibit-warnings 3` every note is
dropped [notes-inhibited: src/compiler/ir1report.lisp:575-577]. The "unable
to do X because…" notes come from the same rule: a faster VOP was rejected
because a type was not known
[rejected-template-note: src/compiler/ltn.lisp:1046-1048].

**For the engine:** to find where a hot function conses, compile it with
`(declare (optimize (speed 3)))` and read the coercion notes. Every "float to
pointer coercion" is a heap allocation.

## The full call: arguments and values are descriptors

In the standard full-call convention, each argument location is a descriptor
of primitive type `T`: a register while registers last, then the control
stack [full-call-arg-locations: src/compiler/generic/utils.lisp:130-133].
(There are three argument registers on x86-64 and four on arm64; see
[part 5](05-backends.md).) A raw double passed to an ordinary full call must
therefore be boxed first. Returns use the "unknown values" convention when
the function has an external entry point, or when the number of values is
unknown [unknown-values-return: src/compiler/gtn.lisp:212-214]. A returned
double is boxed too. No comment in SBCL says "a full call boxes doubles"; it
follows from these two facts and the cost above.

**The 2.6.9 exception: specialised entry points.** On arm64 and x86-64 only
[specialized-xep-platforms: src/code/macros.lisp:116-118], a `defun` gets a
second, *specialised* entry point when three things hold:

- its declared ftype has required arguments only;
- some argument or the return type is a double-float
  [specialized-xep-double: src/code/macros.lisp:134-135];
- the function is not being block-compiled
  [specialized-xep-not-block: src/code/macros.lisp:125-128].

A call through it passes floats in float registers
[fixed-args-floats: src/compiler/generic/utils.lisp:180-183].

Plan-0810 measured this on this host (x86-64, SBCL 2.6.9, compiled with
`compile-file`; `internal record of 2026-12-06`).
The test was a million full calls of a function that adds 1d0 to a double,
from a loop holding the double unboxed. Results:

| The callee | Bytes consed per million calls |
|---|---|
| `(declaim (ftype (function (double-float) (values double-float &optional)) f))` | 0 |
| only `(declare (double-float x))` inside it | 15,990,784 (16 bytes a call) |
| the declaimed ftype, with `(declaim (notinline f))` | 15,990,784 |

So in 2.6.9, **a global ftype declamation is what keeps doubles unboxed
across full calls**, and `notinline` throws that away. This is a
measurement, not something the source states.

**Local calls keep raw values.** A `let`, or a local function the compiler
converts, moves its arguments straight into the callee's variables, with no
passing locations [let-moves: src/compiler/ir2tran.lisp:882-884]. Those
variables are typed by their declarations, so a double stays in a float
register. A function that is not let-converted but is purely local (no
external entry point) can also use a fixed, typed return convention.

## Inlining and block compilation

**Inlining.** A function declared `inline` is expanded at each call, up to 50
expansions per code object
[inline-expansion-limit: src/compiler/node.lisp:1577-1579]. `maybe-inline`,
and functions with no declaration, are expanded only when `space` is 0, not
when `speed` is high [maybe-inline-space: src/compiler/ir1opt.lisp:1640-1643].
Inlining is the way to get `dynamic-extent` to cover an object a helper
creates (see [part 2](02-allocation.md)), because after expansion the object
is made in the caller's environment.

**Block compilation.** `compile-file` accepts `:block-compile` (`nil`,
`:specified` or `t`), which compiles several functions as one unit and
resolves calls between them at compile time
[block-compile-arg: src/compiler/main.lisp:1917-1920]. `(declaim
(start-block ...))` and `(declaim (end-block))` are obeyed only under
`:specified`; otherwise they are ignored
[start-block-specified: src/compiler/ir1tran.lisp:1877-1878]. The default
is `nil`. When block compilation came back to SBCL, its NEWS entry promised
numerical code exactly this: functions that call or return floats keep them
unboxed [block-compile-floats-news: NEWS:2627-2629]. `:entry-points` names
the functions that stay callable from outside the block.

Block compilation and specialised entry points exclude each other (above). For
code that is called from many places, the ftype route is the less intrusive.
For a closed kernel, where nothing outside calls the inner functions, block
compilation turns those calls into local calls.

## What `(speed 3)` changes

`speed` changes much less than its name suggests:

- **Notes.** It switches efficiency notes on (above).
- **Let-conversion.** It turns on the inline substitution of local functions
  used once, whenever `debug` is not above `speed`
  [let-conversion-policy: src/compiler/policies.lisp:35-38].
- **Lifetime analysis.** At speed 3 every variable is subject to it, so
  variables kept alive only for the debugger are dropped
  [speed-3-lifetimes: src/compiler/gtn.lisp:40-43].
- **Self-calls.** It recognises a function's calls to itself when
  `max(speed, space)` exceeds `debug`
  [recognize-self-calls: src/compiler/policies.lisp:64-67].
- **Register allocation.** It selects the iterative register allocator for
  the blocks it covers (see [part 5](05-backends.md)).

It does **not** turn on `maybe-inline` (that is `space 0`). It does not
remove bounds checks or argument-count checks: those follow `safety`.

## Types: the declarations that prevent allocation

All the above comes down to one thing: the compiler unboxes only what it
knows the type of. In order of reach:

1. **Typed structure slots** of a raw type (part 1): a double in an instance,
   no box.
2. **Specialised arrays**: `(simple-array double-float (*))` and its kin
   return raw elements into registers.
3. **Declared local variables and arguments**: raw within a function and
   across its local calls.
4. **Global ftype declamations** (2.6.9, x86-64 and arm64): raw across full
   calls, as measured above.
5. **Block compilation**: raw across the functions of a block.

## Where SBCL's comments explain this, and where they are silent

- **Explained:** what representation selection does and how move costs are
  counted (`represent.lisp`); when a rejected template deserves a note
  (`ltn.lisp`); the LET argument moves (`ir2tran.lisp`); the
  `:block-compile` argument (its `compile-file` docstring); each policy
  quality's docstring (`policies.lisp`).
- **Silent:**
  - Nothing says outright that a full call boxes a double.
  - The specialised entry point has no comment beyond the block-compilation
    caveat. Nothing says that `notinline` disables it, which this guide
    measured.
  - Nothing says `maybe-inline` depends on `space`, not `speed`.
  - Nothing reports a `dynamic-extent` declaration that was not honoured
    (see [part 2](02-allocation.md)).
