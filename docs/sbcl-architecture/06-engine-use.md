# Part 6: This engine's use of SBCL

[The guide's index](index.md) explains the anchors. `docs/sbcl-dependence.md`
is the census of every SBCL-specific name this engine's `src/`, `tools/` and
`test/` use, and it tiers each package. This page takes each name in an
*internal* package (SB-C, SB-DI, SB-IMPL, SB-INT, SB-KERNEL, SB-PCL, SB-SYS,
SB-UNIX, SB-VM) and points it to the part of this guide that explains what
it touches. A name that touches nothing parts 1-5 explain is put in a class
outside the guide instead. This is the input decision of 2026-12-06 asks for, for
internal record of 2026-12-06's facade over these names.

The map below is rendered from `data/sbcl-architecture-anchors.sexp`'s
`:engine-names` by `sbcl-anchors:render-engine-map`. The gate label
sbcl-architecture fails when it is not what this page shows, or when the
census gains or loses an internal name the map does not follow. When the
census moves, add or remove the row in the table, then paste the rendering
here.

This page asks what a name TOUCHES in SBCL. The census asks a second
question of every name, internal or not: what the engine uses it FOR, its
*concern* (memory and the collector, raw array storage, numbers and float
bits, the control stack, …; internal record of 2026-12-07). The two are reconciled, not
duplicated: `tools/sbcl-dependence.lisp` declares which placements on this
page each concern's names may have, and the dependency-pins label fails on
a name whose concern and placement it does not pair. Five names are
declared cross pairs: `%shrink-vector` and `%set-array-dimension` are array
headers (part 1) used to give memory back; `%log10` is the C
library's (the operating system) used for numbers; `list-allocated-objects`
is a heap walk (part 3) used by the code graph; `with-pinned-objects` is the
collector's pinning (part 3) used under a raw read. To find names by
concern, file or tier, ask the census: `(sbcl-dependence:query :concern
:memory)` (internal record docs/view/instruments/sbcl-dependence.md).

## What the map shows

Of the census's 95 internal names, 53 (55.8%) touch what parts 1-5 explain
(`flonum-to-digits` left the census when the engine began writing its own float digits):

| Part | Names | What they touch |
|---|---|---|
| 1, object representation | 29 | array headers (the scaffold's columns, and internal record of 2026-12-07's trim in place), raw float bits, structure descriptions, code objects |
| 2, allocation | 12 | raw pointers into foreign memory, the thread structure, the allocation region |
| 3, garbage collection | 7 | pinning, the heap's use and epoch, finalizers, object addresses |
| 4, the compiler | 2 | the global database, a style warning |
| 5, the backends | 3 | the build's features, the floating-point modes |

The other 42 fall outside the guide:

| Class | Names |
|---|---|
| the operating-system interface | 16 |
| the debugger and function introspection | 17 |
| the reader, printer and text streams | 8 |
| CLOS | 1 |

**For the facade (internal record of 2026-12-06):**

- **Allocation's internal surface is small, and none of it is how the engine
  controls allocation.** The engine uses no arenas and defines no VOPs. Its
  one use of sb-simd is the NEON package for byte scanning on arm64, a
  contrib and outside this map. Its allocation-relevant internal names *read* SBCL's
  representation: column storage through `%array-data` and
  `with-array-data`, word-at-a-time scans through `%vector-raw-bits`, raw
  reads into pinned vectors through `vector-sap`. What the engine controls
  today it controls with declarations (part 4) and `dynamic-extent`
  (part 2), which are standard Common Lisp. A facade for David's direction
  would add names: `sb-vm`'s arena API (part 2), and whatever the
  representation work needs. It would not mainly wrap the names below.
- **The largest groups are introspection and the operating system.** The
  code graph's introspection of functions and code objects accounts for
  17 names, plus the code-object reads in part 1. The POSIX calls in
  `SB-UNIX`, the one package that says outright it makes no stability
  promise (part 5), and SB-SYS's descriptor calls accounted for 24 when this
  guide was written. Neither touches allocation. A facade's first and
  cheapest wins were there: internal record of 2026-12-06 put `sb-posix` behind the facade
  (`src/host/facade.lisp`, the one `src/` file that names an internal
  package) for eight of SB-UNIX's names, which left the census, and
  `sb-introspect` for the lambda list the regex door asks for.
- **Address-keyed tables** (`get-lisp-obj-address`) depend on objects not
  moving, which a copying collector does not promise (part 3).

## The map

<!-- engine-map -->
| Name | Explained in | What it touches |
|---|---|---|
| `sb-c::*ir1-namespace*` | [part 4](04-compiler-allocation.md) | The file compiler's IR1 namespace, whose kept NIL constant holds a REF in every component. |
| `sb-c::eql-constants` | [part 4](04-compiler-allocation.md) | The IR1 namespace's table of EQL constants. |
| `sb-c::fasl-dump-component` | [part 4](04-compiler-allocation.md) | Writing one compiled component to the FASL. |
| `sb-c::fasl-note-handle-for-constant` | [part 4](04-compiler-allocation.md) | The dumper's record of a constant it has written. |
| `sb-c::fasl-output-eq-table` | [part 4](04-compiler-allocation.md) | The dumper's EQ table of written objects, for the whole file. |
| `sb-c::leaf-refs` | [part 4](04-compiler-allocation.md) | The references to an IR leaf (a constant, a variable). |
| `sb-c::lvar` | [part 4](04-compiler-allocation.md) | The IR's link from a node to the node that uses its value. |
| `sb-c::lvar-uses` | [part 4](04-compiler-allocation.md) | The node or nodes an LVAR's value comes from. |
| `sb-c:map-packed-xref-data` | outside: the debugger and function introspection | A compiled function's packed cross-reference data. |
| `sb-c::node-component` | [part 4](04-compiler-allocation.md) | The compiled component an IR node belongs to. |
| `sb-di:debug-fun-name` | outside: the debugger and function introspection | The debugger's view of a frame's function. |
| `sb-di:frame-debug-fun` | outside: the debugger and function introspection | The debugger's view of a frame. |
| `sb-di:frame-down` | outside: the debugger and function introspection | Walking the debugger's frames. |
| `sb-di:top-frame` | outside: the debugger and function introspection | The debugger's innermost frame. |
| `sb-impl::%find-symbol` | outside: the reader, printer and text streams | The package system's lookup, which the reader's interning calls. |
| `sb-impl::*backquote-depth*` | outside: the reader, printer and text streams | The reader's backquote state. |
| `sb-impl:+internal-features+` | [part 5](05-backends.md) | The build's features: the platform split, here the direction the stack grows. |
| `sb-impl::comma` | outside: the reader, printer and text streams | The reader's representation of a comma. |
| `sb-impl::encapsulation-info` | outside: the debugger and function introspection | A wrapped function's wrapper record. |
| `sb-impl::encapsulation-info-definition` | outside: the debugger and function introspection | The function a wrapper wraps. |
| `sb-impl::map-directory` | outside: the operating-system interface | A directory's entries, links not followed. |
| `sb-impl::native-file-kind` | outside: the operating-system interface | A file's kind from the file system. |
| `sb-int:broken-pipe` | outside: the operating-system interface | A closed pipe's condition. |
| `sb-int:character-decoding-error` | outside: the reader, printer and text streams | A text stream's decoding condition. |
| `sb-int:comma-expr` | outside: the reader, printer and text streams | The expression under a reader comma. |
| `sb-int:encapsulate` | outside: the debugger and function introspection | Wrapping a named function. |
| `sb-int:encapsulated-p` | outside: the debugger and function introspection | Whether a named function is wrapped. |
| `sb-int:get-external-format` | outside: the reader, printer and text streams | A text stream's external format. |
| `sb-int:info` | [part 4](04-compiler-allocation.md) | The compiler's global database: a name's kind, declared type, inline expansion. |
| `sb-int::make-weak-vector` | [part 3](03-garbage-collection.md) | A vector whose entries the collector clears once nothing else holds them (SB-EXT's before 2.6.11). |
| `sb-int:simple-reader-package-error` | outside: the reader, printer and text streams | The reader's missing-package condition. |
| `sb-int:stream-decoding-error` | outside: the reader, printer and text streams | A text stream's decoding condition. |
| `sb-int:strerror` | outside: the operating-system interface | An errno's text. |
| `sb-int:unencapsulate` | outside: the debugger and function introspection | Removing a function's wrapper. |
| `sb-int::weak-vector-p` | [part 3](03-garbage-collection.md) | Whether a vector is weak (SB-EXT's before 2.6.11). |
| `sb-int:with-float-traps-masked` | [part 5](05-backends.md) | The floating-point modes: a foreign call on x86-64, inline on arm64. |
| `sb-kernel:%array-available-elements` | [part 1](01-object-representation.md) | An array header's capacity. |
| `sb-kernel:%array-data` | [part 1](01-object-representation.md) | An array header's data vector. |
| `sb-kernel:%array-displaced-p` | [part 1](01-object-representation.md) | An array header's displacement flag. |
| `sb-kernel:%array-fill-pointer` | [part 1](01-object-representation.md) | An array header's fill pointer, where a vector keeps its length. |
| `sb-kernel:%closure-fun` | outside: the debugger and function introspection | A closure's function, for the code graph. |
| `sb-kernel:%code-entry-point` | [part 1](01-object-representation.md) | A code object's entry points. |
| `sb-kernel:%fun-name` | outside: the debugger and function introspection | A function's recorded name. |
| `sb-kernel:%log10` | outside: the operating-system interface | The C library's log10. |
| `sb-kernel:%make-ratio` | [part 1](01-object-representation.md) | A ratio object, built without normalising. |
| `sb-kernel:%set-array-dimension` | [part 1](01-object-representation.md) | An array header's dimension, set in place. |
| `sb-kernel:%shrink-vector` | [part 1](01-object-representation.md) | A vector's length cut in place, its tail left for the collector. |
| `sb-kernel:%simple-fun-name` | outside: the debugger and function introspection | A simple function's recorded name. |
| `sb-kernel:%simple-fun-xrefs` | outside: the debugger and function introspection | A simple function's recorded cross-references. |
| `sb-kernel:%vector-raw-bits` | [part 1](01-object-representation.md) | A word of a specialised vector's unboxed storage. |
| `sb-kernel::*gc-epoch*` | [part 3](03-garbage-collection.md) | Changes with each collection. |
| `sb-kernel:asterisks-around-lexical-variable-name` | [part 4](04-compiler-allocation.md) | A compiler style warning. |
| `sb-kernel:closure` | outside: the debugger and function introspection | The closure type, for the code graph. |
| `sb-kernel:code-header-ref` | [part 1](01-object-representation.md) | A constant in a code object's boxed section. |
| `sb-kernel:code-header-words` | [part 1](01-object-representation.md) | The length of a code object's boxed section. |
| `sb-kernel:code-n-entries` | [part 1](01-object-representation.md) | A code object's number of entry points. |
| `sb-kernel::control-stack-exhausted` | [part 2](02-allocation.md) | The condition a thread meeting its control stack's guard page signals, reported as XPDY0130. |
| `sb-kernel:current-sp` | [part 2](02-allocation.md) | The control stack pointer: the room left for stack allocation. |
| `sb-kernel:dd-constructors` | [part 1](01-object-representation.md) | A structure description, which a layout carries. |
| `sb-kernel:dd-slots` | [part 1](01-object-representation.md) | A structure description's slots, raw or tagged. |
| `sb-kernel:defstruct-slot-description` | [part 1](01-object-representation.md) | A structure slot's description. |
| `sb-kernel:do-closure-values` | outside: the debugger and function introspection | A closure's captured values, for the code graph. |
| `sb-kernel:double-float-high-bits` | [part 1](01-object-representation.md) | The raw word of a double-float. |
| `sb-kernel:double-float-low-bits` | [part 1](01-object-representation.md) | The raw word of a double-float. |
| `sb-kernel:dsd-accessor-name` | [part 1](01-object-representation.md) | A structure slot's accessor. |
| `sb-kernel:dsd-default` | [part 1](01-object-representation.md) | A structure slot's default. |
| `sb-kernel:dsd-name` | [part 1](01-object-representation.md) | A structure slot's name. |
| `sb-kernel:dsd-type` | [part 1](01-object-representation.md) | A structure slot's type, which decides raw or tagged. |
| `sb-kernel:dynamic-usage` | [part 3](03-garbage-collection.md) | Bytes of the collected heap in use. |
| `sb-kernel:find-defstruct-description` | [part 1](01-object-representation.md) | A structure's description. |
| `sb-kernel:get-lisp-obj-address` | [part 3](03-garbage-collection.md) | An object's address, which a copying collection changes. |
| `sb-kernel:make-double-float` | [part 1](01-object-representation.md) | A double-float object from its raw words. |
| `sb-kernel:make-single-float` | [part 1](01-object-representation.md) | An immediate single-float from its bits. |
| `sb-kernel:run-pending-finalizers` | [part 3](03-garbage-collection.md) | The finalizer thread's work, run now. |
| `sb-kernel:simple-fun` | outside: the debugger and function introspection | The simple-function type, for the code graph. |
| `sb-kernel:single-float-bits` | [part 1](01-object-representation.md) | The bits of an immediate single-float. |
| `sb-kernel:structure-instance-accessor-p` | [part 1](01-object-representation.md) | Whether a function reads a structure slot. |
| `sb-kernel:with-array-data` | [part 1](01-object-representation.md) | An array header's data vector and offsets. |
| `sb-pcl::no-applicable-method-error` | outside: CLOS | CLOS's no-applicable-method condition. |
| `sb-sys:deadline-timeout` | outside: the operating-system interface | A blocking call's timeout condition. |
| `sb-sys:enable-interrupt` | outside: the operating-system interface | A signal handler. |
| `sb-sys:fd-stream-fd` | outside: the operating-system interface | A Lisp stream's file descriptor: the event store fsyncs an append through it. |
| `sb-sys:find-foreign-symbol-address` | outside: the operating-system interface | A symbol of a loaded C library. |
| `sb-sys:int-sap` | [part 2](02-allocation.md) | A raw pointer, for foreign memory. |
| `sb-sys:interactive-interrupt` | outside: the operating-system interface | A user's interrupt: the gate's suite runner lets it stop the run, and fails a suite for any other serious condition. |
| `sb-sys:make-fd-stream` | outside: the operating-system interface | A stream on a file descriptor. |
| `sb-sys:sap+` | [part 2](02-allocation.md) | Raw pointer arithmetic. |
| `sb-sys:sap-int` | [part 2](02-allocation.md) | A raw pointer's address. |
| `sb-sys:sap-ref-word` | [part 2](02-allocation.md) | A word read through a raw pointer. |
| `sb-sys:scrub-control-stack` | [part 3](03-garbage-collection.md) | Clearing dead stack words that x86-64's conservative roots would pin. |
| `sb-sys:system-area-pointer` | [part 2](02-allocation.md) | The raw pointer type. |
| `sb-sys:vector-sap` | [part 2](02-allocation.md) | An unboxed vector's address, valid while it is pinned. |
| `sb-sys:wait-until-fd-usable` | outside: the operating-system interface | Waiting on a file descriptor. |
| `sb-sys:with-deadline` | outside: the operating-system interface | Bounding a blocking call's time. |
| `sb-sys:with-pinned-objects` | [part 3](03-garbage-collection.md) | Pinning: free on x86-64, a special binding on arm64. |
| `sb-unix:clock-gettime` | outside: the operating-system interface | clock_gettime(2). |
| `sb-unix:clock-monotonic` | outside: the operating-system interface | A clock id. |
| `sb-unix:rusage_self` | outside: the operating-system interface | getrusage(2)'s who: this process. |
| `sb-unix:sigchld` | outside: the operating-system interface | A signal number. |
| `sb-unix::sigchld-handler` | outside: the operating-system interface | SBCL's own SIGCHLD handler. |
| `sb-unix:unix-fstat` | outside: the operating-system interface | fstat(2). |
| `sb-unix:unix-getpid` | outside: the operating-system interface | getpid(2). |
| `sb-unix:unix-getrusage` | outside: the operating-system interface | getrusage(2): a process's peak resident memory. |
| `sb-vm::%floating-point-modes-setter` | [part 5](05-backends.md) | x86-64's foreign call that sets the floating-point modes. |
| `sb-vm::close-thread-alloc-region` | [part 2](02-allocation.md) | Closing a thread's allocation region. |
| `sb-vm:code-constants-offset` | [part 1](01-object-representation.md) | Where a code object's constants start. |
| `sb-vm:code-header-widetag` | [part 1](01-object-representation.md) | The code object's widetag. |
| `sb-vm::current-thread-offset-sap` | [part 2](02-allocation.md) | A slot of the thread structure, which holds the allocation regions and stack bounds. |
| `sb-vm:gencgc-page-bytes` | [part 2](02-allocation.md) | The collector's page: the unit a thread claims for a region. |
| `sb-vm:list-allocated-objects` | [part 3](03-garbage-collection.md) | A walk of the collected heap. |
| `sb-vm::thread-control-stack-end-slot` | [part 2](02-allocation.md) | The thread structure's control stack bound. |
| `sb-vm::thread-control-stack-start-slot` | [part 2](02-allocation.md) | The thread structure's control stack bound. |
<!-- /engine-map -->
