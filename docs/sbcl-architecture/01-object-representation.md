# Part 1: Object representation

[The guide's index](index.md) explains the anchors. This page covers how
SBCL 2.6.9 lays out a Lisp value in a machine word and an object in memory,
on the two 64-bit targets the engine runs on, x86-64 and arm64. Allocation
cost comes down to these layouts: which values fit in a word and cost
nothing, which need a heap object, and how many words that object takes.

## A word and its low tag

Every Lisp value is one machine word. Its low bits, the *lowtag*, say what
the word is. On a 64-bit target there are four lowtag bits, enough to name
each byte offset within two words (16 bytes), the unit objects are aligned to
[lowtag-bits: src/compiler/generic/early-vm.lisp:18-19]. On 64-bit targets
other than ppc64, the sixteen values are enumerated in a fixed order: even
fixnum, other-immediate-0, a pad, instance pointer, a pad,
other-immediate-1, a pad, list pointer, and so on through odd fixnum, fun
pointer and other pointer
[lowtag-order: src/compiler/generic/early-objdef.lisp:54-61]. Reading a
value's lowtag is one mask of its address
[lowtag-of: src/compiler/generic/early-objdef.lisp:110-110].

Counting that enumeration gives these patterns. The values are this guide's
arithmetic; no comment in the source lists them for 64-bit.

- **Fixnums** have a low bit of 0. On x86-64 and arm64 the fixnum tag is
  one bit. Only ppc64 uses three
  [fixnum-tag-bits: src/compiler/generic/early-vm.lisp:33-35]. So a fixnum
  has 63 bits, and every even word is one. The six pads are even values
  too: their encodings are spent on fixnums.
- **Pointers** have low bits 11: instance pointer 3, list pointer 7, fun
  pointer 11, other pointer 15.
- **Other immediates** (1, 5, 9, 13) are words whose low byte is a widetag
  (below) and whose upper bits carry the value.

NIL has a special arrangement. The list-pointer lowtag plus one word equals
the other-pointer lowtag. That is what lets NIL be a cons and a symbol at
the same address
[nil-cons-and-symbol: src/compiler/generic/early-objdef.lisp:20-22]. The
cons `(NIL . NIL)` occupies the symbol's first two slots
[nil-symbol-layout: src/compiler/generic/objdef.lisp:349-353]. On x86-64 NIL
sits at the end of static space. On every other target, arm64 included, it
sits at the beginning
[nil-placement: src/compiler/generic/objdef.lisp:662-666].

## Immediates: values that never allocate

A value is *immediate* when the word is the whole value and nothing is
allocated. The runtime's test names the immediates: fixnums, characters,
on 64-bit targets single-floats, and the unbound marker
[immediates: src/runtime/lispobj.h:32-37]. A single-float keeps its 32 bits
in the high half of the word, with its widetag in the low byte
[single-float-immediate: src/compiler/generic/genesis.lisp:1027-1028].

**For allocation:** fixnums, characters and single-floats never cons, on
either platform. A double-float is not immediate. Wherever a double-float has
to be a Lisp value (a `T` slot, a `simple-vector` element, a full-call
argument; see [part 4](04-compiler-allocation.md)), it is a pointer to a heap
object.

## Headers and widetags

Every heap object except a cons starts with a *header word*. Its low byte is
the object's *widetag*, and the remaining bits are data specific to the
widetag. Widetags start just above the lowtags and step by 4
[widetag-start: src/compiler/generic/early-objdef.lisp:182-186]. So on
64-bit every widetag has the same low two bits as the other-immediate
lowtags, and a header word can never be mistaken for a pointer.

The order of the widetags matters. Type tests become range tests, and the
runtime relies on the order: the source warns that a change must be checked
against several C predicates
[widetag-order: src/compiler/generic/early-objdef.lisp:242-246]. An array's
header packs, from the top, extra bits, flags, the rank and the widetag
[array-header-word: src/compiler/generic/early-objdef.lisp:368-372].

## Boxed and unboxed objects

The collector needs to know which words of an object are Lisp values to
trace (*boxed*) and which are raw bits (*unboxed*). A per-widetag table in
`late-objdef.lisp` says how the collector treats each kind. For example, a
single-float is "immediate" on 64-bit, and a double-float object is
"unboxed": its one data word is raw bits
[gc-object-kinds: src/compiler/generic/late-objdef.lisp:44-47].

The primitive objects most relevant to the engine:

- **cons**: two words, car and cdr, with no header (see NIL above).
- **double-float**: a header and one raw word on 64-bit. The filler word
  exists on 32-bit targets only
  [double-float-object: src/compiler/generic/objdef.lisp:67-70]. That is two
  words, 16 bytes, for every boxed double.
- **instance** (a structure or a standard object's storage): a header and
  its slots [instance-object: src/compiler/generic/objdef.lisp:39-42].
- **ratio** and **complex rational**: boxed objects whose words are both
  Lisp values, here the numerator and denominator
  [gc-object-kinds: src/compiler/generic/late-objdef.lisp:44-47].
- **code**: a header, then a *boxed* section of constants whose length in
  bytes the object records
  [code-boxed-size: src/compiler/generic/objdef.lisp:180-183], then
  unboxed machine code, ending with the table of the entry points of the
  functions it holds.

## Structures: layouts and raw slots

Each structure instance points to a *layout*, SBCL's per-type descriptor
[layout-struct: src/code/early-classoid.lisp:205-205]. (Some writing about
SBCL calls this a "wrapper"; in 2.6.9 it is `LAYOUT`.) The layout carries a
bitmap that tells the collector which slots are tagged. A 1 bit marks a
tagged slot [raw-slot-bitmap: src/code/early-raw-slots.lisp:30-33]. SBCL
also keeps each structure's *description*: its slots, with their types,
defaults and accessors, and its constructors. The engine reads it through
`sb-kernel`'s `dd-` and `dsd-` accessors (see [part 6](06-engine-use.md)).

A slot is stored **raw**, as unboxed bits that cost no allocation, when its
declared type is a number but not a fixnum, and one of the raw-slot kinds
covers it [raw-slot-rule: src/code/defstruct.lisp:911-913]. Those kinds are
word, signed word, single-float, double-float and the complex floats. A
`double-float` slot is read by `%raw-instance-ref/double`
[raw-double-slot: src/code/early-raw-slots.lisp:139-142].

**For allocation:** `(defstruct p (x 0d0 :type double-float))` keeps `x` in
the instance, and `(setf (p-x p) v)` allocates nothing. The same slot
declared `t`, or a standard-object slot, holds a pointer to a 16-byte
double-float object, and every new value conses one.

Where the layout lives depends on the platform:

- **x86-64:** `:compact-instance-header` is on wherever immobile space (or
  permgen) is [compact-instance-header: src/cold/shared.lisp:309-310]. The
  layout pointer is the high 32 bits of the header word
  [instance-layout-high-half: src/runtime/instance.inc:39-42]. Slot data
  starts at index 0.
- **arm64:** the layout takes the first word after the header. Slot data
  starts at index 1
  [instance-data-start: src/compiler/generic/early-vm.lisp:144-147].

So an instance with the same slots costs one word less on x86-64 than on
arm64 (this guide's inference from the two anchors).

## Specialised arrays

A vector is a header, a length word, and then its elements, packed. An
array's fill pointer sits where a vector's length does
[vector-length: src/compiler/generic/objdef.lisp:132-136]. Element widths come
from the table in `vm-array.lisp`:

- a `base-char` is 8 bits, and a `simple-base-string` carries one extra
  trailing NUL for calls out to C
  [base-string-storage: src/compiler/generic/vm-array.lisp:73-77];
- a `character` is 32 bits
  [character-string-storage: src/compiler/generic/vm-array.lisp:80-81];
- `double-float`, `(unsigned-byte 64)` and the rest are stored at their
  natural widths, unboxed.

A multi-dimensional array, or a vector that is adjustable, displaced or has a
fill pointer, is an *array header* object whose `data` slot points to the
storage vector [array-header-data: src/compiler/generic/objdef.lisp:107-108].
That is the storage `sb-kernel:%array-data` returns (see
[part 6](06-engine-use.md)).

**For allocation:** a `(simple-array double-float (*))` holds its doubles
unboxed, 8 bytes each. A `simple-vector` of doubles holds 8-byte pointers to
16-byte objects. A string of `character` is four times the size of a
`base-string` of the same length.

## Where SBCL's comments explain this, and where they are silent

- **Explained:** the lowtag constraints, and why 64-bit has pad lowtags
  (`early-objdef.lisp`, the comment above the enumeration); why the widetag
  order matters; the array and symbol header diagrams; the code object's
  layout; and worked examples of the raw-slot bitmap (`defstruct.lisp`,
  `calculate-dd-bitmap`).
- **Silent:**
  - The lowtag comment's arithmetic ("0 and 4… shifts left two places")
    describes 32-bit. Nothing gives the 64-bit values.
  - Nothing says a character's encoding (code shifted above the widetag), or
    that the 64-bit unbound marker is a bare widetag.
  - Nothing states that a double in a `T` place is always a separate heap
    object.
  - The array header has no prose beyond its definition.
