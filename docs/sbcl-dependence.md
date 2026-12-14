<!-- made: generated -->
# SBCL dependence

The release is built and gated on **SBCL 2.6.9** (arm64 macOS, x86-64 Linux).
This document is the census of every SBCL-specific name `src/`, `tools/`
and `test/` use — the exported extensions and the internal names alike —
and what to do when SBCL changes. It is rendered from
`data/sbcl-dependence.sexp` by `tools/sbcl-dependence.lisp` (internal record of 2026-12-02,
decision of 2026-12-02), which also reads the trees: the dependency-pins label fails
when a name the trees use is not in the census, when a site moves without
it, and when this document is not the census's rendering.

The same label holds the census against the running SBCL: a different
version is reported (a NOTE), and a census name that does not resolve in
the image — a package, a symbol, a kind it had at 2.6.9, a one-colon name no
longer external — fails, naming the files that read it. `RUN-ALL` asks the
same question before it loads anything, so an upgrade that drops a name is
named ahead of the load failures it causes.

**Interface**, per package: *extension* — a package the SBCL manual
documents as its extension interface; *contrib* — a contrib module's
package; *internal* — an implementation package, whose names, exported or
not, SBCL may change in any release. **Status** is the name's status in its
package at 2.6.9: *external* (exported), *inherited* (another package's
external symbol, written through this one) or *internal*.

## Summary, by concern

Where the code reaches into SBCL, by what it reaches in FOR: each name and
contrib module the trees use is filed under one concern (its `:concern` in
the census, read off what it is for). A *wrapper* is the facade's form that
names it (`src/host/facade.lisp`): an engine file reaches the name by calling the wrapper,
written `host:NAME`. Ask the census the same questions in an image:
`(sbcl-dependence:query :concern :memory :stream t)`, or by `:file`,
`:tier`, `:name` or `:facade` (internal record docs/view/instruments/sbcl-dependence.md).

| Concern | What it covers | Names | Internal | Wrapped by the facade |
|---|---|---|---|---|
| memory and the collector | how much the heap holds and what a collection keeps or frees: trimming in place, weak references, finalizers, the heap's use, its epoch and its measurement | 25 | 11 | 22 |
| raw array storage | an array's storage read or written directly, past the standard accessors: data vectors, fill pointers, machine words, NEON lanes | 14 | 6 | 6 |
| numbers and float bits | IEEE float bits and infinities, the floating-point modes, ratios without a GCD, log10 | 13 | 9 | 12 |
| the control stack | the stack pointer and the thread's stack bounds, for the headroom check that refuses a deep path before it overflows | 6 | 6 | 6 |
| introspection, debugging and coverage | what the code graph, the type graph and the tests ask of compiled code: callers and callees, code objects, frames, wrappers, the MOP, coverage | 58 | 24 | 18 |
| compiler and structure internals | the compiler's global database and its warnings, and defstruct's descriptions of a structure's slots | 20 | 20 | 7 |
| the reader and packages | the reader's backquote and interning, package locks and local nicknames | 9 | 5 | 3 |
| text: Unicode, encodings, streams and digests | Unicode properties and case mapping, external formats and their decoding errors, Gray streams, MD5 | 28 | 3 | 24 |
| foreign calls and raw pointers | calling C (sb-alien), system-area pointers, pinning a vector while its address is in use | 20 | 7 | 3 |
| files, environment, clocks and sockets | the operating system short of processes: system calls on files, the environment, errno, descriptors, clocks, sockets | 44 | 9 | 20 |
| processes, signals and the command line | child processes, fork and wait, SIGCHLD, the command line, exiting | 20 | 3 | 6 |
| threads, locks, atomics and time bounds | threads, mutexes, semaphores, mailboxes, atomic counters, synchronized tables, timeouts and deadlines | 32 | 2 | 28 |
| language extensions | extensions to the language itself: declarations, hash-table tests, a random state's seed, CLOS's conditions | 4 | 1 | 4 |

| Concern | SBCL name | Facade wrapper | Clozure CL | Reached from | Alternative |
|---|---|---|---|---|---|
| memory and the collector | `sb-int:make-weak-vector` | `host:make-weak-vector` | refusal | through the facade: src/dom/scaffold.lisp | A simple vector of weak pointers (trivial-garbage:make-weak-pointer): an extra 32-byte object an entry. |
| memory and the collector | `sb-int:weak-vector-p` | `host:weak-vector-p` | portable | through the facade: test/engine-gaps.lisp | None portable; the test would assert the cache's emptiness after a collection alone. |
| memory and the collector | `sb-kernel:%set-array-dimension` | `host:%set-array-dimension` | refusal | through the facade: src/dom/scaffold.lisp | ADJUST-ARRAY (a copy) |
| memory and the collector | `sb-kernel:%shrink-vector` | `host:%shrink-vector` | refusal | through the facade: src/dom/scaffold.lisp | ADJUST-ARRAY or SUBSEQ (a copy: the exact columns allocated at once, 733 MB at the end of a 100 MB parse) |
| memory and the collector | `sb-kernel::*gc-epoch*` | `host:*gc-epoch*` | equal: `ccl::%get-gc-count` (internal) | through the facade: src/dom/engine-scope.lisp | a counter in SB-EXT:*AFTER-GC-HOOKS* (runs later, in another thread) |
| memory and the collector | `sb-kernel:dynamic-usage` | `host:dynamic-usage` | equal: `ccl::%usedbytes` (internal) | test/gate-results-tests.lisp, tools/cold-compile-guard.lisp, tools/perf-ratchet.lisp, tools/streaming-memory.lisp, tools/verify-everything.lisp; through the facade: src/dom/engine-scope.lisp, test/discipline-guards.lisp, test/xqueryx-tests.lisp | none portable (ROOM's output) |
| memory and the collector | `sb-kernel:get-lisp-obj-address` | `host:get-lisp-obj-address` | equal: `ccl:%address-of` (external) | through the facade: src/eval/closures.lisp | an EQ hash table keyed on the IR object itself (the weak memo behind the front already is one) |
| memory and the collector | `sb-kernel:run-pending-finalizers` | `host:run-pending-finalizers`, `host:full-gc` | — | tools/verify-everything.lisp; through the facade: test/harness.lisp, test/host-hash-tables-tests.lisp | none portable |
| memory and the collector | `sb-sys:scrub-control-stack` | `host:scrub-control-stack` | — | tools/xt-speedo.lisp; through the facade: test/engine-gaps.lisp | none portable |
| memory and the collector | `sb-vm:close-thread-alloc-region` | — | — | test/harness.lisp | GET-BYTES-CONSED bare, the fallback beside it |
| memory and the collector | `sb-vm:gencgc-page-bytes` | — | — | test/discipline-guards.lisp | none portable |
| memory and the collector | `sb-ext:*after-gc-hooks*` | `host:*after-gc-hooks*` | — | through the facade: src/dom/engine-scope.lisp, test/xqueryx-tests.lisp | trivial-garbage (finalizers only); none equal |
| memory and the collector | `sb-ext:*gc-real-time*` | — | — | test/xqueryx-tests.lisp | SB-EXT:*GC-RUN-TIME*, the fallback beside it |
| memory and the collector | `sb-ext:*gc-run-time*` | `host:*gc-run-time*` | — | tools/perf-ratchet.lisp; through the facade: test/xqueryx-tests.lisp | none portable |
| memory and the collector | `sb-ext:bytes-consed-between-gcs` | `host:bytes-consed-between-gcs` | — | tools/streaming-memory.lisp; through the facade: src/dom/engine-scope.lisp, test/xqueryx-tests.lisp | none portable |
| memory and the collector | `sb-ext:dynamic-space-size` | `host:dynamic-space-size` | — | tools/cold-compile-guard.lisp, tools/coverage-index.lisp, tools/crap.lisp, tools/emit-xslt30-corpus.lisp, tools/perf-ratchet.lisp, tools/verify-everything.lisp, tools/wide-compile.lisp; through the facade: src/dom/engine-scope.lisp, test/xqueryx-tests.lisp, test/xslt30-driver.lisp | none portable |
| memory and the collector | `sb-ext:gc` | `host:gc`, `host:full-gc` | — | test/discipline-guards.lisp, test/gate-40.lisp, test/gate-results-tests.lisp, tools/canonical-piece-matrix.lisp, tools/cold-compile-guard.lisp, tools/perf-ratchet.lisp, tools/regex-neighbour-compare.lisp, tools/streaming-memory.lisp, tools/unicode-tier2.lisp, tools/verify-everything.lisp, tools/xt-speedo.lisp; through the facade: src/dom/engine-scope.lisp, test/engine-gaps.lisp, test/harness.lisp, test/host-hash-tables-tests.lisp, test/xqueryx-tests.lisp, test/xslt30-driver.lisp | trivial-garbage:gc |
| memory and the collector | `sb-ext:get-bytes-consed` | `host:bytes-consed` | — | test/discipline-guards.lisp, test/harness.lisp, tools/itunes-one-pass.lisp, tools/perf-ratchet.lisp, tools/regex-neighbour-compare.lisp, tools/static-arg-probe.lisp; through the facade: test/engine-gaps.lisp, test/harness.lisp, test/xqueryx-tests.lisp | none portable |
| memory and the collector | `sb-ext:hash-table-weakness` | `host:hash-table-weakness` | — | through the facade: src/dom/engine-scope.lisp | trivial-garbage:hash-table-weakness |
| memory and the collector | `sb-ext:make-weak-pointer` | `host:make-weak-pointer` | — | through the facade: src/eval/environment.lisp, src/eval/eval.lisp, src/xinclude/lazy.lisp, src/xslt/patterns.lisp, test/engine-gaps.lisp, test/xqueryx-tests.lisp | trivial-garbage:make-weak-pointer |
| memory and the collector | `sb-ext:make-weak-vector` | `host:make-weak-vector` | refusal | through the facade: src/dom/scaffold.lisp | A simple vector of weak pointers (trivial-garbage:make-weak-pointer): an extra 32-byte object an entry. |
| memory and the collector | `sb-ext:primitive-object-size` | `host:primitive-object-size` | — | through the facade: src/dom/piece.lisp, test/engine-gaps.lisp | none portable |
| memory and the collector | `sb-ext:search-roots` | `host:search-roots` | — | through the facade: test/engine-gaps.lisp | none portable |
| memory and the collector | `sb-ext:weak-pointer-value` | `host:weak-pointer-value` | — | through the facade: src/eval/environment.lisp, src/eval/eval.lisp, src/xinclude/lazy.lisp, src/xslt/patterns.lisp, test/engine-gaps.lisp, test/xqueryx-tests.lisp | trivial-garbage:weak-pointer-value |
| memory and the collector | `sb-ext:weak-vector-p` | `host:weak-vector-p` | portable | through the facade: test/engine-gaps.lisp | None portable; the test would assert the cache's emptiness after a collection alone. |
| raw array storage | `sb-kernel:%array-available-elements` | `host:%array-available-elements` | portable | through the facade: src/dom/scaffold.lisp | ARRAY-TOTAL-SIZE (a dispatch per push); ADJUST-ARRAY (a copy) |
| raw array storage | `sb-kernel:%array-data` | `host:%array-data` | equal: `ccl::array-data-and-offset` (internal) | through the facade: src/dom/piece-xml.lisp, src/dom/piece.lisp, src/dom/scaffold.lisp, test/engine-gaps.lisp | SB-KERNEL:WITH-ARRAY-DATA / ARRAY-DISPLACEMENT (slower) |
| raw array storage | `sb-kernel:%array-displaced-p` | `host:%array-displaced-p` | portable | through the facade: src/dom/piece-xml.lisp, src/dom/scaffold.lisp | ARRAY-DISPLACEMENT |
| raw array storage | `sb-kernel:%array-fill-pointer` | `host:%array-fill-pointer` | portable | through the facade: src/dom/scaffold.lisp | FILL-POINTER |
| raw array storage | `sb-kernel:%vector-raw-bits` | `host:%vector-raw-bits` | portable | through the facade: src/dom/piece-xml.lisp, src/dom/scaffold.lisp | AREF octet by octet (slower) |
| raw array storage | `sb-kernel:with-array-data` | `host:with-array-data` | portable: `ccl::array-data-and-offset` (internal) | through the facade: src/dom/piece.lisp, src/dom/scaffold.lisp, src/xsd/schema-compiled.lisp | a simple array throughout (a copy where one is not) |
| raw array storage | `sb-simd-neon:u8.16` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `sb-simd-neon:u8.16-and` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `sb-simd-neon:u8.16-aref` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `sb-simd-neon:u8.16-horizontal-max` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `sb-simd-neon:u8.16-or` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `sb-simd-neon:u8.16-shiftr` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `sb-simd-neon:u8.16-shuffle` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| raw array storage | `module sb-simd` | — | — | src/dom/byte-scan.lisp | the scalar loop beside it |
| numbers and float bits | `sb-int:with-float-traps-masked` | `host:with-float-traps-masked` | equal: `ccl:get-fpu-mode` (external) | test/cast-error-code-census.lisp, tools/fuzz.lisp; through the facade: src/xnum/xnum.lisp, test/engine-gaps.lisp | float-features:with-float-traps-masked |
| numbers and float bits | `sb-kernel:%log10` | `host:%log10` | equal: `ccl:external-call` (external) | through the facade: src/math/functions.lisp | (LOG X 10d0) (not exact at powers of ten) |
| numbers and float bits | `sb-kernel:%make-ratio` | `host:%make-ratio` | equal: `ccl::%make-ratio` (internal) | through the facade: src/typed-math/arithmetic.lisp | (/ N D) (a GCD per ratio) |
| numbers and float bits | `sb-kernel:double-float-high-bits` | `host:double-float-high-bits` | equal: `ccl::double-float-bits` (internal) | through the facade: src/expath/binary.lisp, src/xnum/xnum.lisp, test/engine-gaps.lisp | ieee-floats:encode-float64 |
| numbers and float bits | `sb-kernel:double-float-low-bits` | `host:double-float-low-bits` | equal: `ccl::double-float-bits` (internal) | through the facade: src/expath/binary.lisp, src/xnum/xnum.lisp, test/engine-gaps.lisp | ieee-floats:encode-float64 |
| numbers and float bits | `sb-kernel:make-double-float` | `host:make-double-float` | equal: `ccl::double-float-from-bits` (internal) | through the facade: src/expath/binary.lisp, src/xnum/xnum.lisp, test/engine-gaps.lisp, test/xqueryx-tests.lisp | ieee-floats:decode-float64 |
| numbers and float bits | `sb-kernel:make-single-float` | `host:make-single-float` | equal: `ccl::host-single-float-from-unsigned-byte-32` (internal) | through the facade: src/expath/binary.lisp, src/xnum/xnum.lisp, test/engine-gaps.lisp | ieee-floats:decode-float32 |
| numbers and float bits | `sb-kernel:single-float-bits` | `host:single-float-bits` | equal: `ccl::single-float-bits` (internal) | through the facade: src/expath/binary.lisp, src/xnum/xnum.lisp, test/engine-gaps.lisp | ieee-floats:encode-float32 |
| numbers and float bits | `sb-vm:%floating-point-modes-setter` | — | — | test/engine-gaps.lisp | none: it is the thing measured |
| numbers and float bits | `sb-ext:double-float-negative-infinity` | `host:double-float-negative-infinity` | — | through the facade: src/xslt/streamed.lisp | float-features:double-float-negative-infinity |
| numbers and float bits | `sb-ext:double-float-positive-infinity` | `host:double-float-positive-infinity` | — | through the facade: src/xslt/streamed.lisp | float-features:double-float-positive-infinity |
| numbers and float bits | `sb-ext:float-infinity-p` | `host:float-infinity-p` | — | tools/emit-qt3-cases.lisp; through the facade: src/expath/binary.lisp, src/fn/sequences.lisp, src/xsd/identity-constraints.lisp, src/xslt/builder.lisp, src/xslt/instructions.lisp, test/engine-gaps.lisp | float-features:float-infinity-p |
| numbers and float bits | `sb-ext:float-nan-p` | `host:float-nan-p` | — | tools/emit-qt3-cases.lisp; through the facade: src/expath/binary.lisp, src/fn/sequences.lisp, src/xsd/identity-constraints.lisp, src/xslt/builder.lisp, src/xslt/instructions.lisp, src/xslt/streamed.lisp, test/engine-gaps.lisp | float-features:float-nan-p |
| the control stack | `sb-impl:+internal-features+` | `host:+internal-features+` | portable | through the facade: src/dom/engine-scope.lisp | none in an extension package (SB-IMPL exports it; SB-IMPL is internal) |
| the control stack | `sb-kernel:current-sp` | `host:current-sp` | refusal | through the facade: src/dom/engine-scope.lisp | none portable |
| the control stack | `sb-sys:sap-int` | `host:sap-int` | equal: `ccl:%ptr-to-int` (external) | through the facade: src/dom/engine-scope.lisp | cffi:pointer-address |
| the control stack | `sb-vm::current-thread-offset-sap` | `host:current-thread-offset-sap` | refusal | through the facade: src/dom/engine-scope.lisp | none exported |
| the control stack | `sb-vm::thread-control-stack-end-slot` | `host:thread-control-stack-end-slot` | refusal | through the facade: src/dom/engine-scope.lisp | none exported |
| the control stack | `sb-vm::thread-control-stack-start-slot` | `host:thread-control-stack-start-slot` | refusal | through the facade: src/dom/engine-scope.lisp | none exported |
| introspection, debugging and coverage | `sb-c:map-packed-xref-data` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | sb-introspect:find-function-callees (coarser) |
| introspection, debugging and coverage | `sb-di:debug-fun-name` | `host:debug-fun-name` | refusal | through the facade: src/fn/runtime.lisp | none portable |
| introspection, debugging and coverage | `sb-di:frame-debug-fun` | `host:frame-debug-fun` | refusal | through the facade: src/fn/runtime.lisp | none portable |
| introspection, debugging and coverage | `sb-di:frame-down` | `host:frame-down` | refusal | through the facade: src/fn/runtime.lisp | none portable |
| introspection, debugging and coverage | `sb-di:top-frame` | `host:top-frame` | portable | through the facade: src/fn/runtime.lisp | none portable |
| introspection, debugging and coverage | `sb-impl::encapsulation-info` | — | — | tools/code-graph.lisp | none exported |
| introspection, debugging and coverage | `sb-impl::encapsulation-info-definition` | — | — | tools/code-graph.lisp | none exported |
| introspection, debugging and coverage | `sb-int:encapsulate` | `host:encapsulate` | portable | test/compile-heap.lisp, test/foreign-doors.lisp, test/gate-results-tests.lisp, test/live-includes-tests.lisp, test/navigator-name-symbols.lisp, test/rev-uri/tests.lisp, test/streaming-census.lisp, test/xsd/schema-compiled-tests.lisp, tools/accumulator-parity.lisp, tools/emit-qt3-cases.lisp, tools/falsify.lisp, tools/pul-wire.lisp, tools/result-text-guard.lisp, tools/schema-compiled-differential.lisp, tools/static-arg-probe.lisp, tools/stream-serve.lisp, tools/streamed-validation-cost.lisp, tools/validated-stream-differential.lisp; through the facade: src/text/heddle-unicode.lisp, test/engine-gaps.lisp, test/harness.lisp, test/xqueryx-tests.lisp | redefine with a wrapper (loses the original's identity) / cl-advice |
| introspection, debugging and coverage | `sb-int:encapsulated-p` | `host:encapsulated-p` | portable | tools/falsify.lisp, tools/static-arg-probe.lisp; through the facade: src/text/heddle-unicode.lisp, test/xqueryx-tests.lisp | none portable |
| introspection, debugging and coverage | `sb-int:unencapsulate` | `host:unencapsulate` | portable | test/compile-heap.lisp, test/foreign-doors.lisp, test/gate-results-tests.lisp, test/live-includes-tests.lisp, test/navigator-name-symbols.lisp, test/rev-uri/tests.lisp, test/streaming-census.lisp, test/xsd/schema-compiled-tests.lisp, tools/accumulator-parity.lisp, tools/emit-qt3-cases.lisp, tools/falsify.lisp, tools/pul-wire.lisp, tools/result-text-guard.lisp, tools/schema-compiled-differential.lisp, tools/static-arg-probe.lisp, tools/streamed-validation-cost.lisp, tools/validated-stream-differential.lisp; through the facade: src/text/heddle-unicode.lisp, test/engine-gaps.lisp, test/harness.lisp, test/xqueryx-tests.lisp | as ENCAPSULATE |
| introspection, debugging and coverage | `sb-kernel:%closure-fun` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:%code-entry-point` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:%fun-name` | `host:%fun-name` | — | through the facade: test/xqueryx-tests.lisp | SB-INTROSPECT / NTH-VALUE 2 FUNCTION-LAMBDA-EXPRESSION |
| introspection, debugging and coverage | `sb-kernel:%simple-fun-name` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:%simple-fun-xrefs` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:closure` | — | — | tools/code-graph.lisp | FUNCTIONP (wider) |
| introspection, debugging and coverage | `sb-kernel:code-header-ref` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:code-header-words` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:code-n-entries` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:do-closure-values` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `sb-kernel:simple-fun` | — | — | tools/code-graph.lisp | FUNCTIONP (wider) |
| introspection, debugging and coverage | `sb-vm:code-constants-offset` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `sb-vm:code-header-widetag` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-vm:list-allocated-objects` | — | — | tools/code-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-debug:print-backtrace` | — | — | tools/play-server.lisp | trivial-backtrace / uiop:print-backtrace |
| introspection, debugging and coverage | `sb-ext:valid-type-specifier-p` | — | — | tools/sbcl-dependence.lisp | none portable (IGNORE-ERRORS around TYPEP) |
| introspection, debugging and coverage | `sb-mop:accessor-method-slot-definition` | — | — | tools/code-graph.lisp | closer-mop (already a dependency) |
| introspection, debugging and coverage | `sb-mop:class-direct-slots` | — | — | tools/type-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:class-direct-subclasses` | `host:class-direct-subclasses` | — | through the facade: test/xqueryx-tests.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:class-direct-superclasses` | — | — | tools/type-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:class-precedence-list` | `host:class-precedence-list` | — | through the facade: src/dom/navigator.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:class-slots` | `host:class-slots` | — | test/discipline-guards.lisp, test/records-dev-mode-tests.lisp, test/xsd/schema-compiled-tests.lisp, tools/schema-compiled-differential.lisp; through the facade: src/dom/octet-sink.lisp, src/xslt/ir-shapes.lisp, src/xslt/ir.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:eql-specializer` | — | — | tools/type-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:eql-specializer-object` | — | — | tools/type-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:generic-function-methods` | — | — | test/navigator-name-symbols.lisp, tools/code-graph.lisp, tools/type-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:generic-function-name` | `host:generic-function-name` | — | tools/code-graph.lisp, tools/type-graph.lisp; through the facade: test/xqueryx-tests.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:method-generic-function` | `host:method-generic-function` | — | through the facade: test/xqueryx-tests.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:method-specializers` | — | — | test/navigator-name-symbols.lisp, tools/code-graph.lisp, tools/type-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:slot-definition-initargs` | — | — | tools/code-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:slot-definition-name` | `host:slot-definition-name` | — | test/xsd/schema-compiled-tests.lisp, tools/schema-compiled-differential.lisp, tools/type-graph.lisp; through the facade: src/dom/octet-sink.lisp, src/xslt/ir-shapes.lisp, src/xslt/ir.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:specializer-direct-methods` | `host:specializer-direct-methods` | — | through the facade: test/xqueryx-tests.lisp | closer-mop |
| introspection, debugging and coverage | `sb-mop:standard-reader-method` | — | — | tools/code-graph.lisp | closer-mop |
| introspection, debugging and coverage | `sb-cover:merge-coverage` | — | — | tools/coverage-index.lisp | none portable |
| introspection, debugging and coverage | `sb-cover:reset-coverage` | — | — | tools/coverage-index.lisp, tools/crap.lisp | none portable |
| introspection, debugging and coverage | `sb-cover:restore-coverage` | — | — | tools/coverage-index.lisp | none portable |
| introspection, debugging and coverage | `sb-cover:save-coverage` | — | — | tools/coverage-index.lisp, tools/crap.lisp | none portable |
| introspection, debugging and coverage | `sb-cover:store-coverage-data` | — | — | tools/coverage-index.lisp, tools/crap.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:definition-source-form-path` | — | — | tools/crap.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:definition-source-pathname` | — | — | tools/code-graph.lisp, tools/crap.lisp, tools/file-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:find-definition-source` | — | — | tools/code-graph.lisp, tools/file-graph.lisp, tools/specials-census.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:find-definition-sources-by-name` | — | — | tools/crap.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:find-function-callees` | `host:find-function-callees` | — | test/gate-results-tests.lisp; through the facade: test/xqueryx-tests.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:find-function-callers` | `host:find-function-callers` | — | through the facade: test/xqueryx-tests.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:function-lambda-list` | `host:function-lambda-list`, `host:%fun-lambda-list` | equal: `ccl:arglist` (external) | tools/emit-swift.lisp; through the facade: src/eval/eval.lisp, src/fn/regex.lisp, src/fn/sequences.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:who-calls` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `sb-introspect:who-references` | — | — | tools/code-graph.lisp | none portable |
| introspection, debugging and coverage | `module sb-cover` | — | — | tools/coverage-index.lisp, tools/crap.lisp | none portable |
| introspection, debugging and coverage | `module sb-introspect` | — | — | cl-xml-vocabularies-tools.asd, cl-xml-vocabularies.asd, test/gate-results-tests.lisp, tools/code-graph.lisp, tools/crap.lisp, tools/specials-census.lisp, tools/type-graph.lisp | none portable (slynk/swank backends wrap it) |
| compiler and structure internals | `sb-c:*ir1-namespace*` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:eql-constants` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:fasl-dump-component` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:fasl-note-handle-for-constant` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:fasl-output-eq-table` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:leaf-refs` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:lvar` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:lvar-uses` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-c:node-component` | — | — | test/compile-heap.lisp | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) |
| compiler and structure internals | `sb-int:info` | `host:info` | refusal | test/records-equivalence.lisp, tools/advice.lisp, tools/boundary-control.lisp; through the facade: src/docrecord/index.lisp, test/xqueryx-tests.lisp | none portable |
| compiler and structure internals | `sb-kernel:asterisks-around-lexical-variable-name` | — | — | tools/cold-compile-guard.lisp | STYLE-WARNING (wider) |
| compiler and structure internals | `sb-kernel:dd-constructors` | — | — | tools/code-graph.lisp | none portable |
| compiler and structure internals | `sb-kernel:dd-slots` | `host:dd-slots` | — | through the facade: test/engine-gaps.lisp, test/xqueryx-tests.lisp | SB-MOP:CLASS-SLOTS of its structure class |
| compiler and structure internals | `sb-kernel:defstruct-slot-description` | — | — | tools/code-graph.lisp | SB-MOP slot definitions |
| compiler and structure internals | `sb-kernel:dsd-accessor-name` | `host:dsd-accessor-name` | — | through the facade: test/engine-gaps.lisp | SB-MOP slot definitions |
| compiler and structure internals | `sb-kernel:dsd-default` | `host:dsd-default` | — | through the facade: test/xqueryx-tests.lisp | SB-MOP:SLOT-DEFINITION-INITFORM |
| compiler and structure internals | `sb-kernel:dsd-name` | `host:dsd-name` | — | tools/code-graph.lisp; through the facade: test/xqueryx-tests.lisp | SB-MOP:SLOT-DEFINITION-NAME |
| compiler and structure internals | `sb-kernel:dsd-type` | `host:dsd-type` | — | through the facade: test/xqueryx-tests.lisp | SB-MOP:SLOT-DEFINITION-TYPE |
| compiler and structure internals | `sb-kernel:find-defstruct-description` | `host:find-defstruct-description` | — | through the facade: test/engine-gaps.lisp, test/xqueryx-tests.lisp | FIND-CLASS and SB-MOP |
| compiler and structure internals | `sb-kernel:structure-instance-accessor-p` | — | — | tools/code-graph.lisp | none portable |
| the reader and packages | `sb-impl::%find-symbol` | `host:+find-symbol-function-name+` | — | through the facade: test/engine-gaps.lisp | count CL:FIND-SYMBOL instead (it is not encapsulable: inlined) |
| the reader and packages | `sb-impl::*backquote-depth*` | `host:*backquote-depth*`, `host:with-backquote-depth` | refusal | through the facade: src/code-dom/builder.lisp | a readtable of one's own for , and ` |
| the reader and packages | `sb-impl::comma` | — | — | tools/dynamism-census.lisp | none (the backquote representation is SBCL's own) |
| the reader and packages | `sb-int:comma-expr` | — | — | tools/dynamism-census.lisp | none (the backquote representation is SBCL's own) |
| the reader and packages | `sb-int:simple-reader-package-error` | — | — | test/discipline-guards.lisp | READER-ERROR (wider) |
| the reader and packages | `sb-ext:add-package-local-nickname` | — | — | test/form-address-tests.lisp | uiop/trivial-package-local-nicknames |
| the reader and packages | `sb-ext:package-local-nicknames` | — | — | src/docrecord/index.lisp | trivial-package-local-nicknames |
| the reader and packages | `sb-ext:package-locked-p` | — | — | test/discipline-guards.lisp | none portable |
| the reader and packages | `sb-ext:without-package-locks` | `host:without-package-locks` | — | test/foreign-doors.lisp, test/gate-results-tests.lisp, test/navigator-name-symbols.lisp, tools/falsify.lisp; through the facade: test/engine-gaps.lisp | none (avoid the redefinition) |
| text: Unicode, encodings, streams and digests | `sb-int:character-decoding-error` | `host:character-decoding-error` | — | tools/read-check.lisp; through the facade: test/xslt30-driver.lisp | babel's decoding error, with babel decoding |
| text: Unicode, encodings, streams and digests | `sb-int:get-external-format` | `host:get-external-format` | equal: `ccl:lookup-character-encoding` (external) | through the facade: src/xslt/builder.lisp | none portable (babel's encoding table, for babel's encodings) |
| text: Unicode, encodings, streams and digests | `sb-int:stream-decoding-error` | — | — | tools/fn40-unicode-tables.lisp, tools/spec-links.lisp | babel's decoding error |
| text: Unicode, encodings, streams and digests | `sb-ext:*default-external-format*` | — | — | tools/xslt-cli.lisp | none portable (pass :external-format to each open) |
| text: Unicode, encodings, streams and digests | `sb-ext:octets-to-string` | `host:octets-to-string` | — | test/code-dom-transform-tests.lisp, test/iri/tests.lisp, test/scanner-source-driver.lisp, test/xsd/octet-settle-tests.lisp, tools/emit-xslt30-corpus.lisp, tools/export-manifest.lisp, tools/fn40-unicode-tables.lisp, tools/read-check.lisp, tools/reference.lisp, tools/regex-backend-bench.lisp, tools/rev-uri.lisp, tools/scaffold-differential.lisp, tools/source-blit-guard.lisp, tools/spec-links.lisp, tools/xt-speedo.lisp; through the facade: test/engine-gaps.lisp, test/xquery-tests.lisp, test/xqueryx-tests.lisp | babel:octets-to-string (already a dependency; slower) |
| text: Unicode, encodings, streams and digests | `sb-ext:string-to-octets` | `host:string-to-octets` | — | test/code-dom-lossless-tests.lisp, test/discipline-guards.lisp, test/docx-splice-tests.lisp, test/foreign-doors.lisp, test/navigator-name-symbols.lisp, test/streaming-census.lisp, test/xsd/lexical-classifier-tests.lisp, tools/canonical-piece-matrix.lisp, tools/dtd-stream-differential.lisp, tools/emit-qt3-cases.lisp, tools/emit-xslt30-corpus.lisp, tools/investigation-check.lisp, tools/lexer-bench.lisp, tools/mutation-differential.lisp, tools/navigator-conformance.lisp, tools/outcome-graph.lisp, tools/partial-rejudge-differential.lisp, tools/perf-ratchet.lisp, tools/piece-differential.lisp, tools/pul-wire.lisp, tools/read-check.lisp, tools/regex-backend-bench.lisp, tools/reject-machine-converse.lisp, tools/rev-uri.lisp, tools/saxon-differential.lisp, tools/saxon-real-workload.lisp, tools/scaffold-differential.lisp, tools/schema-compiled-differential.lisp, tools/spec-links.lisp, tools/streamed-validation-cost.lisp, tools/typed-delivery-differential.lisp, tools/xt-speedo.lisp; through the facade: test/canonical-piece-tests.lisp, test/engine-gaps.lisp, test/xqueryx-tests.lisp, test/xslt30-driver.lisp | babel:string-to-octets (already a dependency; slower) |
| text: Unicode, encodings, streams and digests | `sb-gray:fundamental-binary-output-stream` | `host:fundamental-binary-output-stream` | — | tools/dtd-stream-differential.lisp; through the facade: test/xqueryx-tests.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-gray:fundamental-character-input-stream` | `host:fundamental-character-input-stream` | — | through the facade: src/dom/navigator.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-gray:fundamental-character-output-stream` | `host:fundamental-character-output-stream` | — | through the facade: test/xqueryx-tests.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-gray:stream-read-char` | `host:stream-read-char` | — | through the facade: src/dom/navigator.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-gray:stream-write-byte` | `host:stream-write-byte` | — | tools/dtd-stream-differential.lisp; through the facade: test/xqueryx-tests.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-gray:stream-write-char` | `host:stream-write-char` | — | through the facade: test/xqueryx-tests.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-gray:stream-write-sequence` | `host:stream-write-sequence` | — | tools/dtd-stream-differential.lisp; through the facade: test/xqueryx-tests.lisp | trivial-gray-streams |
| text: Unicode, encodings, streams and digests | `sb-unicode:age` | `host:unicode-age` | — | test/xqueryx-tests.lisp; through the facade: src/text/owned-unicode.lisp, test/xqueryx-tests.lisp | cl-unicode:age |
| text: Unicode, encodings, streams and digests | `sb-unicode:case-ignorable-p` | `host:unicode-case-ignorable-p` | — | through the facade: src/text/owned-unicode.lisp | cl-unicode |
| text: Unicode, encodings, streams and digests | `sb-unicode:cased-p` | `host:unicode-cased-p` | — | through the facade: src/text/owned-unicode.lisp | cl-unicode |
| text: Unicode, encodings, streams and digests | `sb-unicode:casefold` | `host:unicode-casefold` | — | through the facade: src/text/owned-unicode.lisp | the owned Unicode tables (src/text/owned-unicode.lisp) |
| text: Unicode, encodings, streams and digests | `sb-unicode:combining-class` | `host:unicode-combining-class` | — | through the facade: src/text/owned-unicode.lisp | cl-unicode:combining-class |
| text: Unicode, encodings, streams and digests | `sb-unicode:decimal-value` | `host:unicode-decimal-value` | — | through the facade: src/text/owned-unicode.lisp | cl-unicode:numeric-value |
| text: Unicode, encodings, streams and digests | `sb-unicode:general-category` | `host:unicode-general-category`, `host:general-category` | — | through the facade: src/text/owned-unicode.lisp, test/xqueryx-tests.lisp | cl-unicode:general-category |
| text: Unicode, encodings, streams and digests | `sb-unicode:lowercase` | `host:unicode-lowercase` | — | through the facade: src/text/owned-unicode.lisp | none equal (CHAR-DOWNCASE is simple mapping only) |
| text: Unicode, encodings, streams and digests | `sb-unicode:normalize-string` | `host:unicode-normalize` | — | through the facade: src/text/owned-unicode.lisp, test/xqueryx-tests.lisp | uax-15 |
| text: Unicode, encodings, streams and digests | `sb-unicode:numeric-value` | `host:unicode-numeric-value` | — | through the facade: src/text/owned-unicode.lisp | cl-unicode:numeric-value |
| text: Unicode, encodings, streams and digests | `sb-unicode:uppercase` | `host:unicode-uppercase` | — | through the facade: src/text/owned-unicode.lisp | none equal (CHAR-UPCASE is simple mapping only) |
| text: Unicode, encodings, streams and digests | `sb-md5:md5sum-file` | — | — | test/dependency-pins.lisp | ironclad:digest-file :md5 |
| text: Unicode, encodings, streams and digests | `sb-md5:md5sum-sequence` | `host:md5sum-sequence` | — | test/streaming-census.lisp; through the facade: src/fn/text-fragments.lisp | ironclad:digest-sequence :md5 |
| text: Unicode, encodings, streams and digests | `sb-md5:md5sum-string` | — | — | tools/engine-host.lisp, tools/literate/experiments.lisp, tools/rev-uri.lisp | ironclad:digest-sequence :md5 |
| text: Unicode, encodings, streams and digests | `module sb-md5` | `host:md5sum-sequence` | — | cl-xml-vocabularies-tools.asd, test/dependency-pins.lisp, test/streaming-census.lisp, tools/engine-host.lisp, tools/literate/experiments.lisp, tools/rev-uri.lisp; through the facade: src/fn/text-fragments.lisp | ironclad (already a dependency) |
| foreign calls and raw pointers | `sb-sys:find-foreign-symbol-address` | — | — | tools/verify-everything.lisp | cffi:foreign-symbol-pointer |
| foreign calls and raw pointers | `sb-sys:int-sap` | — | — | tools/verify-everything.lisp | cffi:make-pointer |
| foreign calls and raw pointers | `sb-sys:sap+` | `host:sap+` | equal: `ccl:%inc-ptr` (external) | through the facade: src/dom/scaffold.lisp | cffi:inc-pointer |
| foreign calls and raw pointers | `sb-sys:sap-ref-word` | — | — | tools/verify-everything.lisp | cffi:mem-ref |
| foreign calls and raw pointers | `sb-sys:system-area-pointer` | — | — | tools/verify-everything.lisp | cffi foreign-pointer |
| foreign calls and raw pointers | `sb-sys:vector-sap` | `host:vector-sap` | equal: `ccl:with-pointer-to-ivector` (external) | through the facade: src/dom/scaffold.lisp | cffi:with-pointer-to-vector-data |
| foreign calls and raw pointers | `sb-sys:with-pinned-objects` | `host:with-pinned-objects` | equal: `ccl::without-gcing` (internal) | tools/xt-speedo.lisp; through the facade: src/dom/scaffold.lisp | cffi:with-pointer-to-vector-data |
| foreign calls and raw pointers | `sb-alien:alien-funcall` | — | — | test/gate-results-tests.lisp, tools/verify-everything.lisp | cffi:foreign-funcall |
| foreign calls and raw pointers | `sb-alien:alien-sap` | — | — | tools/verify-everything.lisp | cffi:mem-aptr |
| foreign calls and raw pointers | `sb-alien:c-string` | — | — | test/gate-results-tests.lisp, tools/verify-everything.lisp | cffi :string |
| foreign calls and raw pointers | `sb-alien:define-alien-routine` | — | — | tools/perf-ratchet.lisp | cffi:defcfun |
| foreign calls and raw pointers | `sb-alien:deref` | — | — | tools/perf-ratchet.lisp | cffi:mem-aref |
| foreign calls and raw pointers | `sb-alien:extern-alien` | — | — | test/gate-results-tests.lisp, tools/verify-everything.lisp | cffi:foreign-symbol-pointer |
| foreign calls and raw pointers | `sb-alien:free-alien` | — | — | tools/perf-ratchet.lisp | cffi:foreign-free |
| foreign calls and raw pointers | `sb-alien:int` | — | — | tools/perf-ratchet.lisp, tools/verify-everything.lisp | cffi :int |
| foreign calls and raw pointers | `sb-alien:make-alien` | — | — | tools/perf-ratchet.lisp | cffi:foreign-alloc |
| foreign calls and raw pointers | `sb-alien:sap-alien` | — | — | tools/verify-everything.lisp | cffi pointers |
| foreign calls and raw pointers | `sb-alien:unsigned` | — | — | test/gate-results-tests.lisp, tools/perf-ratchet.lisp, tools/verify-everything.lisp | cffi :uint8 … :uint64 |
| foreign calls and raw pointers | `sb-alien:void` | — | — | test/gate-results-tests.lisp | cffi :void |
| foreign calls and raw pointers | `sb-alien:with-alien` | — | — | tools/verify-everything.lisp | cffi:with-foreign-object |
| files, environment, clocks and sockets | `sb-impl::native-file-kind` | — | — | tools/dependents-smoke.lisp | SB-POSIX:LSTAT and S-ISLNK (a contrib; a stat record per entry) |
| files, environment, clocks and sockets | `sb-int:broken-pipe` | — | — | tools/xslt-cli.lisp | STREAM-ERROR (wider) |
| files, environment, clocks and sockets | `sb-int:strerror` | `host:strerror` | equal: `ccl::%strerror` (internal) | through the facade: src/expath/file.lisp | none portable |
| files, environment, clocks and sockets | `sb-sys:make-fd-stream` | — | — | tools/engine-host-mcp.lisp | none portable |
| files, environment, clocks and sockets | `sb-sys:wait-until-fd-usable` | — | — | tools/play-server.lisp | none portable |
| files, environment, clocks and sockets | `sb-unix:clock-gettime` | — | — | test/xqueryx-tests.lisp, tools/perf-ratchet.lisp, tools/xt-speedo.lisp | GET-INTERNAL-REAL-TIME, the fallback beside it |
| files, environment, clocks and sockets | `sb-unix:clock-monotonic` | — | — | test/xqueryx-tests.lisp, tools/perf-ratchet.lisp, tools/xt-speedo.lisp | as CLOCK-GETTIME |
| files, environment, clocks and sockets | `sb-unix:unix-fstat` | `host:unix-fstat` | equal: `ccl::%fstat` (internal) | through the facade: src/dom/scaffold.lisp | SB-POSIX:FSTAT (makes a STAT instance a call; kept behind the facade, internal record of 2026-12-06) |
| files, environment, clocks and sockets | `sb-unix:unix-getpid` | — | — | test/live-includes-tests.lisp, tools/corpus-cache.lisp, tools/perf-ratchet.lisp, tools/streaming-memory.lisp, tools/verify-everything.lisp, tools/wide-compile.lisp | SB-POSIX:GETPID (a contrib) |
| files, environment, clocks and sockets | `sb-ext:delete-directory` | — | — | tools/verify-everything.lisp | uiop:delete-directory-tree |
| files, environment, clocks and sockets | `sb-ext:native-namestring` | `host:native-namestring` | — | through the facade: src/dom/scaffold.lisp | uiop:native-namestring |
| files, environment, clocks and sockets | `sb-ext:posix-environ` | `host:posix-environ` | — | tools/verify-everything.lisp; through the facade: src/fn/context.lisp | none portable (osicat) |
| files, environment, clocks and sockets | `sb-ext:posix-getenv` | — | — | tools/corpus-cache.lisp, tools/engine-host-mcp.lisp | uiop:getenv |
| files, environment, clocks and sockets | `sb-bsd-sockets:connection-refused-error` | — | — | test/live-includes-tests.lisp | usocket:connection-refused-error |
| files, environment, clocks and sockets | `sb-bsd-sockets:inet-socket` | — | — | test/live-includes-tests.lisp, tools/stream-serve.lisp | usocket |
| files, environment, clocks and sockets | `sb-bsd-sockets:local-socket` | — | — | tools/engine-host-mcp.lisp, tools/play-server.lisp | usocket (no local sockets) / iolib |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-accept` | — | — | tools/play-server.lisp, tools/stream-serve.lisp | usocket:socket-accept |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-bind` | — | — | tools/play-server.lisp, tools/stream-serve.lisp | usocket:socket-listen |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-close` | — | — | test/live-includes-tests.lisp, tools/engine-host-mcp.lisp, tools/play-server.lisp, tools/stream-serve.lisp | usocket:socket-close |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-connect` | — | — | test/live-includes-tests.lisp, tools/engine-host-mcp.lisp, tools/play-server.lisp | usocket:socket-connect |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-file-descriptor` | — | — | tools/play-server.lisp | none portable |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-listen` | — | — | tools/play-server.lisp, tools/stream-serve.lisp | usocket:socket-listen |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-make-stream` | — | — | test/live-includes-tests.lisp, tools/engine-host-mcp.lisp, tools/play-server.lisp, tools/stream-serve.lisp | usocket:socket-stream |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-name` | — | — | tools/stream-serve.lisp | usocket:get-local-port |
| files, environment, clocks and sockets | `sb-bsd-sockets:socket-shutdown` | — | — | tools/engine-host-mcp.lisp, tools/play-server.lisp | usocket:socket-shutdown |
| files, environment, clocks and sockets | `sb-bsd-sockets:sockopt-reuse-address` | — | — | tools/stream-serve.lisp | usocket :reuse-address |
| files, environment, clocks and sockets | `sb-posix:close` | `host:unix-close` | equal: `ccl::fd-close` (internal) | through the facade: src/dom/scaffold.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:eexist` | `host:eexist` | equal | through the facade: src/expath/file.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:getenv` | `host:getenv` | — | test/context-table-guard.lisp, tools/engine-host.lisp; through the facade: test/xqueryx-tests.lisp | uiop:getenv |
| files, environment, clocks and sockets | `sb-posix:getpid` | `host:unix-getpid` | equal: `ccl::getpid` (internal) | tools/engine-host.lisp, tools/play-server.lisp; through the facade: src/xinclude/lazy.lisp, test/xqueryx-tests.lisp | none portable (osicat) |
| files, environment, clocks and sockets | `sb-posix:mkdir` | `host:unix-mkdir` | equal: `ccl::%mkdir` (internal) | through the facade: src/expath/file.lisp | ENSURE-DIRECTORIES-EXIST (not exclusive) |
| files, environment, clocks and sockets | `sb-posix:o-rdonly` | `host:o_rdonly` | equal | through the facade: src/dom/scaffold.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:open` | `host:unix-open` | equal: `ccl::fd-open` (internal) | through the facade: src/dom/scaffold.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:read` | `host:unix-read` | equal: `ccl::fd-read` (internal) | through the facade: src/dom/scaffold.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:s-ifmt` | `host:s-ifmt` | equal | through the facade: src/dom/scaffold.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:s-ifreg` | `host:s-ifreg` | equal | through the facade: src/dom/scaffold.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:setenv` | `host:setenv` | — | test/context-table-guard.lisp, test/engine-gaps.lisp; through the facade: test/xqueryx-tests.lisp | none portable (osicat) |
| files, environment, clocks and sockets | `sb-posix:symlink` | `host:symlink` | — | test/live-includes-tests.lisp; through the facade: test/xqueryx-tests.lisp | osicat:make-link |
| files, environment, clocks and sockets | `sb-posix:syscall-errno` | `host:unix-close`, `host:unix-mkdir`, `host:unix-open`, `host:unix-read` | equal | through the facade: src/dom/scaffold.lisp, src/expath/file.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:syscall-error` | `host:unix-close`, `host:unix-mkdir`, `host:unix-open`, `host:unix-read` | equal | through the facade: src/dom/scaffold.lisp, src/expath/file.lisp | none portable |
| files, environment, clocks and sockets | `sb-posix:unlink` | `host:unlink` | — | through the facade: test/xqueryx-tests.lisp | DELETE-FILE |
| files, environment, clocks and sockets | `sb-posix:unsetenv` | `host:unsetenv` | — | test/context-table-guard.lisp; through the facade: test/xqueryx-tests.lisp | none portable (osicat) |
| files, environment, clocks and sockets | `module sb-bsd-sockets` | — | — | tools/engine-host-mcp.lisp, tools/play-server.lisp, tools/stream-serve.lisp | usocket |
| files, environment, clocks and sockets | `module sb-posix` | — | — | cl-xml-vocabularies.asd, test/engine-gaps.lisp, tools/cold-compile-guard.lisp, tools/play-server.lisp | uiop:getenv / osicat |
| processes, signals and the command line | `sb-sys:enable-interrupt` | — | — | test/gate-results-tests.lisp, tools/saxon-differential.lisp, tools/saxon-real-workload.lisp, tools/verify-everything.lisp, tools/xt-speedo.lisp | none portable |
| processes, signals and the command line | `sb-unix:sigchld` | — | — | test/gate-results-tests.lisp, tools/saxon-differential.lisp, tools/saxon-real-workload.lisp, tools/verify-everything.lisp, tools/xt-speedo.lisp | SB-POSIX:SIGCHLD |
| processes, signals and the command line | `sb-unix::sigchld-handler` | — | — | test/gate-results-tests.lisp, tools/saxon-differential.lisp, tools/saxon-real-workload.lisp, tools/verify-everything.lisp, tools/xt-speedo.lisp | none exported |
| processes, signals and the command line | `sb-ext:*core-pathname*` | `host:*core-pathname*` | — | test/records-dev-mode-tests.lisp, tools/wide-compile.lisp; through the facade: test/ccl-xslt30.lisp, test/xqueryx-tests.lisp | none portable |
| processes, signals and the command line | `sb-ext:*posix-argv*` | — | — | tools/check-context-citations.lisp, tools/engine-host-mcp.lisp, tools/gate-ledger.lisp, tools/host-gaps.lisp, tools/play-server.lisp, tools/port-citations.lisp, tools/readme-performance.lisp, tools/xslt-cli.lisp | uiop:raw-command-line-arguments |
| processes, signals and the command line | `sb-ext:*runtime-pathname*` | `host:*runtime-pathname*` | — | test/discipline-guards.lisp, test/gate-results-tests.lisp, test/records-dev-mode-tests.lisp, test/source-parse-tests.lisp, tools/cold-compile-guard.lisp, tools/dependents-smoke.lisp, tools/verify-everything.lisp, tools/wide-compile.lisp; through the facade: test/ccl-xslt30.lisp, test/xqueryx-tests.lisp | none portable |
| processes, signals and the command line | `sb-ext:disable-debugger` | — | — | tools/xslt-cli.lisp | uiop's --non-interactive handling |
| processes, signals and the command line | `sb-ext:exit` | — | — | test/gate-results-tests.lisp, tools/check-context-citations.lisp, tools/coercion-kernel-check.lisp, tools/cold-compile-guard.lisp, tools/fn40-check.lisp, tools/gate-ledger.lisp, tools/play-server.lisp, tools/read-check.lisp, tools/readme-performance.lisp, tools/sbcl-dependence.lisp, tools/xslt-cli.lisp | uiop:quit |
| processes, signals and the command line | `sb-ext:process-alive-p` | `host:process-alive-p` | — | test/discipline-guards.lisp, test/gate-results-tests.lisp, tools/dependents-smoke.lisp; through the facade: test/xqueryx-tests.lisp | uiop:process-alive-p |
| processes, signals and the command line | `sb-ext:process-close` | — | — | tools/dependents-smoke.lisp, tools/read-check.lisp, tools/verify-everything.lisp | uiop:close-streams |
| processes, signals and the command line | `sb-ext:process-exit-code` | — | — | test/discipline-guards.lisp, test/gate-results-tests.lisp, tools/check-context-citations.lisp, tools/corpus-cache.lisp, tools/read-check.lisp, tools/spec-convert.lisp, tools/verify-everything.lisp | uiop:wait-process |
| processes, signals and the command line | `sb-ext:process-kill` | `host:process-kill` | — | test/discipline-guards.lisp, test/gate-results-tests.lisp, tools/dependents-smoke.lisp; through the facade: test/xqueryx-tests.lisp | uiop:terminate-process |
| processes, signals and the command line | `sb-ext:process-output` | — | — | tools/read-check.lisp | uiop:process-info-output |
| processes, signals and the command line | `sb-ext:process-status` | — | — | tools/verify-everything.lisp | uiop:process-alive-p |
| processes, signals and the command line | `sb-ext:process-wait` | `host:process-wait` | — | test/discipline-guards.lisp, test/gate-results-tests.lisp, tools/dependents-smoke.lisp, tools/read-check.lisp; through the facade: test/xqueryx-tests.lisp | uiop:wait-process |
| processes, signals and the command line | `sb-ext:run-program` | `host:run-program` | — | test/discipline-guards.lisp, test/gate-results-tests.lisp, tools/check-context-citations.lisp, tools/corpus-cache.lisp, tools/dependents-smoke.lisp, tools/perf-ratchet.lisp, tools/read-check.lisp, tools/spec-convert.lisp, tools/verify-everything.lisp; through the facade: test/xqueryx-tests.lisp | uiop:launch-program / uiop:run-program |
| processes, signals and the command line | `sb-posix:fork` | — | — | tools/cold-compile-guard.lisp | none portable |
| processes, signals and the command line | `sb-posix:kill` | — | — | tools/cold-compile-guard.lisp | uiop:terminate-process (for its own children) |
| processes, signals and the command line | `sb-posix:waitpid` | — | — | tools/cold-compile-guard.lisp | none portable |
| processes, signals and the command line | `sb-posix:wnohang` | — | — | tools/cold-compile-guard.lisp | none portable |
| threads, locks, atomics and time bounds | `sb-sys:deadline-timeout` | — | — | tools/xmlconf.lisp | bordeaux-threads:timeout |
| threads, locks, atomics and time bounds | `sb-sys:with-deadline` | — | — | tools/xmlconf.lisp | bordeaux-threads:with-timeout |
| threads, locks, atomics and time bounds | `sb-ext:atomic-decf` | `host:atomic-decf` | — | through the facade: src/dom/engine-scope.lisp | a mutex around DECF |
| threads, locks, atomics and time bounds | `sb-ext:atomic-incf` | `host:atomic-incf` | — | through the facade: src/dom/engine-scope.lisp, src/sparql/builtins.lisp, src/sparql/parser/main.lisp | a mutex around INCF |
| threads, locks, atomics and time bounds | `sb-ext:hash-table-synchronized-p` | `host:hash-table-synchronized-p` | — | through the facade: src/dom/engine-scope.lisp, test/xqueryx-tests.lisp | none (a mutex) |
| threads, locks, atomics and time bounds | `sb-ext:symbol-global-value` | `host:symbol-global-value` | — | tools/engine-host-isolation.lisp; through the facade: test/xqueryx-tests.lisp | none portable |
| threads, locks, atomics and time bounds | `sb-ext:timeout` | `host:timeout` | — | test/complement-pass.lisp, test/conformance-catalogue-tests.lisp, test/gate-40.lisp, tools/emit-xslt30-corpus.lisp, tools/engine-host.lisp, tools/regex-neighbour-compare.lisp, tools/rust-stylesheet-census.lisp, tools/rust-stylesheet-ratchet.lisp, tools/schema-compiled-differential.lisp, tools/xt-speedo.lisp; through the facade: test/engine-gaps.lisp, test/xqueryx-tests.lisp, test/xslt30-driver.lisp | bordeaux-threads:timeout |
| threads, locks, atomics and time bounds | `sb-ext:with-locked-hash-table` | `host:with-locked-hash-table` | — | through the facade: src/dom/fxml-navigator.lisp, src/sparql/builtins.lisp | a mutex |
| threads, locks, atomics and time bounds | `sb-ext:with-timeout` | `host:with-timeout` | — | test/complement-pass.lisp, test/conformance-catalogue-tests.lisp, test/gate-40.lisp, tools/emit-xslt30-corpus.lisp, tools/engine-host.lisp, tools/regex-neighbour-compare.lisp, tools/rust-stylesheet-census.lisp, tools/rust-stylesheet-ratchet.lisp, tools/schema-compiled-differential.lisp, tools/xt-speedo.lisp; through the facade: test/engine-gaps.lisp, test/xqueryx-tests.lisp, test/xslt30-driver.lisp | bordeaux-threads:with-timeout |
| threads, locks, atomics and time bounds | `sb-thread:*current-thread*` | `host:current-thread` | — | tools/streaming-memory.lisp; through the facade: src/expath/file.lisp, test/engine-gaps.lisp, test/xqueryx-tests.lisp | bordeaux-threads:current-thread |
| threads, locks, atomics and time bounds | `sb-thread:barrier` | `host:barrier` | — | through the facade: src/dom/scaffold.lisp | none portable |
| threads, locks, atomics and time bounds | `sb-thread:condition-broadcast` | `host:condition-broadcast` | — | through the facade: src/dom/engine-scope.lisp, src/web/change-log.lisp | bordeaux-threads:condition-broadcast |
| threads, locks, atomics and time bounds | `sb-thread:condition-wait` | `host:condition-wait` | — | through the facade: src/dom/engine-scope.lisp, src/web/change-stream.lisp | bordeaux-threads:condition-wait |
| threads, locks, atomics and time bounds | `sb-thread:grab-mutex` | `host:condition-wait` | equal: `ccl:grab-lock` (external) | through the facade: src/dom/engine-scope.lisp, src/web/change-stream.lisp | bordeaux-threads:acquire-lock |
| threads, locks, atomics and time bounds | `sb-thread:holding-mutex-p` | `host:condition-wait` | portable | through the facade: src/dom/engine-scope.lisp, src/web/change-stream.lisp | bordeaux-threads (no portable form; track ownership) |
| threads, locks, atomics and time bounds | `sb-thread:interrupt-thread` | — | — | tools/streaming-memory.lisp | bordeaux-threads:interrupt-thread |
| threads, locks, atomics and time bounds | `sb-thread:join-thread` | `host:join-thread` | — | test/discipline-guards.lisp, test/live-includes-tests.lisp, tools/engine-host-isolation.lisp, tools/engine-host.lisp, tools/stream-serve.lisp, tools/streaming-memory.lisp, tools/verify-everything.lisp; through the facade: src/dom/stream-source.lisp, test/engine-gaps.lisp, test/host-hash-tables-tests.lisp, test/xqueryx-tests.lisp | bordeaux-threads:join-thread |
| threads, locks, atomics and time bounds | `sb-thread:list-all-threads` | `host:list-all-threads` | — | through the facade: test/streamed-execution-tests.lisp | bordeaux-threads:all-threads |
| threads, locks, atomics and time bounds | `sb-thread:make-mutex` | `host:make-mutex` | — | src/unicode/host.lisp, test/discipline-guards.lisp, tools/engine-host.lisp, tools/gate-results.lisp; through the facade: src/dom/engine-scope.lisp, src/web/change-log.lisp, test/xqueryx-tests.lisp | bordeaux-threads:make-lock |
| threads, locks, atomics and time bounds | `sb-thread:make-semaphore` | `host:make-semaphore` | — | tools/engine-host-isolation.lisp, tools/engine-host.lisp; through the facade: src/dom/stream-source.lisp, test/engine-gaps.lisp | bordeaux-threads:make-semaphore |
| threads, locks, atomics and time bounds | `sb-thread:make-thread` | `host:make-thread` | — | test/discipline-guards.lisp, test/live-includes-tests.lisp, tools/engine-host-isolation.lisp, tools/engine-host.lisp, tools/stream-serve.lisp, tools/streaming-memory.lisp, tools/verify-everything.lisp; through the facade: src/dom/stream-source.lisp, test/engine-gaps.lisp, test/host-hash-tables-tests.lisp, test/xqueryx-tests.lisp | bordeaux-threads:make-thread |
| threads, locks, atomics and time bounds | `sb-thread:make-waitqueue` | `host:make-waitqueue` | — | through the facade: src/dom/engine-scope.lisp, src/web/change-log.lisp | bordeaux-threads:make-condition-variable |
| threads, locks, atomics and time bounds | `sb-thread:signal-semaphore` | `host:signal-semaphore` | — | tools/engine-host-isolation.lisp, tools/engine-host.lisp; through the facade: src/dom/stream-source.lisp, test/engine-gaps.lisp | bordeaux-threads:signal-semaphore |
| threads, locks, atomics and time bounds | `sb-thread:thread-alive-p` | `host:thread-alive-p` | — | test/gate-results-tests.lisp; through the facade: src/dom/stream-source.lisp | bordeaux-threads:thread-alive-p |
| threads, locks, atomics and time bounds | `sb-thread:thread-name` | `host:thread-name` | — | through the facade: test/engine-gaps.lisp, test/streamed-execution-tests.lisp | bordeaux-threads:thread-name |
| threads, locks, atomics and time bounds | `sb-thread:thread-yield` | `host:thread-yield` | — | through the facade: test/xqueryx-tests.lisp | bordeaux-threads:thread-yield |
| threads, locks, atomics and time bounds | `sb-thread:wait-on-semaphore` | `host:wait-on-semaphore` | — | tools/engine-host-isolation.lisp, tools/engine-host.lisp; through the facade: src/dom/stream-source.lisp, test/engine-gaps.lisp | bordeaux-threads:wait-on-semaphore |
| threads, locks, atomics and time bounds | `sb-thread:with-mutex` | `host:with-mutex` | — | src/unicode/host.lisp, test/discipline-guards.lisp, tools/engine-host.lisp, tools/gate-results.lisp; through the facade: src/dom/engine-scope.lisp, src/web/change-log.lisp, src/web/change-stream.lisp, test/xqueryx-tests.lisp | bordeaux-threads:with-lock-held |
| threads, locks, atomics and time bounds | `sb-concurrency:make-mailbox` | `host:make-mailbox` | — | through the facade: src/dom/stream-source.lisp | lparallel.queue |
| threads, locks, atomics and time bounds | `sb-concurrency:receive-message` | `host:receive-message` | — | through the facade: src/dom/stream-source.lisp | lparallel.queue:pop-queue |
| threads, locks, atomics and time bounds | `sb-concurrency:send-message` | `host:send-message` | — | through the facade: src/dom/stream-source.lisp | lparallel.queue:push-queue |
| threads, locks, atomics and time bounds | `module sb-concurrency` | — | — | cl-xml-vocabularies.asd | lparallel.queue / a mutex and condition variable |
| language extensions | `sb-pcl::no-applicable-method-error` | `host:no-applicable-method-error` | equal: `ccl:no-applicable-method-exists` (external) | through the facade: src/eval/eval.lisp | a NO-APPLICABLE-METHOD method on the generic functions concerned (portable, not equal: it changes what every caller sees) |
| language extensions | `sb-ext:always-bound` | `host:declaim-always-bound` | — | through the facade: src/dom/engine-scope.lisp | none (drop the declaration) |
| language extensions | `sb-ext:define-hash-table-test` | `host:define-hash-table-test` | equal | through the facade: src/map/functions.lisp, src/records/records.lisp, test/host-hash-tables-tests.lisp | genhash / an EQUAL key |
| language extensions | `sb-ext:seed-random-state` | `host:seed-random-state` | — | test/discipline-guards.lisp, test/xsd/octet-settle-tests.lisp, tools/fuzz.lisp, tools/mutation-differential.lisp, tools/numeric-fast-path-guard.lisp, tools/partial-rejudge-differential.lisp, tools/regex-neighbour-compare.lisp; through the facade: test/engine-gaps.lisp, test/xqueryx-tests.lisp | none portable (a seeded PRNG of one's own) |

## Compatibility, by SBCL version

Each SBCL version and platform the census has been checked against: `CHECK`
(the upgrade's step 1) appends a record to the census's `:checked` — or
replaces the record of the same version and platform — and re-renders this
document. A cell is `ok` when every name of that concern resolved as it did
at the pin; otherwise it counts the names **missing**, **moved** (status or
home changed, or no longer external) or **changed in kind**, then, in
brackets, the names skipped (read only on another platform) and those not
checked (added to the census since).

| SBCL | Platform | Checked | Names | Resolve | Skipped | Source |
|---|---|---|---|---|---|---|
| 2.6.9 | x86-64 macOS | 2026-12-02 | 270 | 262 | 8 | internal record of 2026-12-02 H2: dependency-pins 348 pass, 0 fail, 8 skip on the x86-64 Intel Mac (macOS 12), at b889afab, over that commit's census |
| 2.6.9 | arm64 macOS | 2026-12-14 | 293 | 290 | 1 | CHECK on arm64 macOS (macOS 27), SBCL 2.6.9, the pinned Homebrew SBCL, cl-xml-vocabularies, /dom and /impl loaded cold, the version's own FASL cache (internal record of 2026-12-14) |
| 2.6.9 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.9, the host's ~/.local/bin/sbcl, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.11 | arm64 macOS | 2026-12-14 | 293 | 286 | 1 | CHECK on arm64 macOS (macOS 27), SBCL 2.6.11, built from signed sbcl.org source under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold, the version's own FASL cache (internal record of 2026-12-14) |
| 2.6.10 | arm64 macOS | 2026-12-14 | 293 | 290 | 1 | CHECK on arm64 macOS (macOS 27), SBCL 2.6.10, built from signed sbcl.org source under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold, the version's own FASL cache (internal record of 2026-12-14) |
| 2.6.8 | arm64 macOS | 2026-12-14 | 293 | 290 | 1 | CHECK on arm64 macOS (macOS 27), SBCL 2.6.8, built from signed sbcl.org source under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold, the version's own FASL cache (internal record of 2026-12-14) |
| 2.6.7 | arm64 macOS | 2026-12-14 | 293 | 290 | 1 | CHECK on arm64 macOS (macOS 27), SBCL 2.6.7, built from signed sbcl.org source under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold, the version's own FASL cache (internal record of 2026-12-14) |
| 2.6.6 | arm64 macOS | 2026-12-14 | 293 | 282 | 8 | CHECK on arm64 macOS (macOS 27), SBCL 2.6.6, built from signed sbcl.org source under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold, the version's own FASL cache (internal record of 2026-12-14) |
| 2.6.11 | x86-64 Linux | 2026-12-13 | 293 | 279 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.11, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.10 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.10, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.8 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.8, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.7 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.7, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.6 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.6, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.5-85913ede1 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.5-85913ede1, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.4 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.4, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.3 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.3, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.5.11 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.5.11, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.0 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.0, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.1 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.1, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |
| 2.6.2 | x86-64 Linux | 2026-12-13 | 293 | 283 | 8 | CHECK on the x86-64 Linux machine (x86-64 Linux, Ubuntu 24.04), SBCL 2.6.2, the official sbcl.org binary under ~/play/sbcl-window, cl-xml-vocabularies, /dom and /impl loaded cold (internal record of 2026-12-13) |

| Concern | 2.6.9 x86-64 macOS | 2.6.9 arm64 macOS | 2.6.9 x86-64 Linux | 2.6.11 arm64 macOS | 2.6.10 arm64 macOS | 2.6.8 arm64 macOS | 2.6.7 arm64 macOS | 2.6.6 arm64 macOS | 2.6.11 x86-64 Linux | 2.6.10 x86-64 Linux | 2.6.8 x86-64 Linux | 2.6.7 x86-64 Linux | 2.6.6 x86-64 Linux | 2.6.5-85913ede1 x86-64 Linux | 2.6.4 x86-64 Linux | 2.6.3 x86-64 Linux | 2.5.11 x86-64 Linux | 2.6.0 x86-64 Linux | 2.6.1 x86-64 Linux | 2.6.2 x86-64 Linux |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| memory and the collector | ok (7 not checked) | **2 missing** | **2 missing** | **2 missing**, **2 moved** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing**, **2 moved** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** | **2 missing** |
| raw array storage | ok (8 skipped) | ok | ok (8 skipped) | ok | ok | ok | ok | **1 missing** (7 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) | ok (8 skipped) |
| numbers and float bits | ok | ok (1 skipped) | ok | ok (1 skipped) | ok (1 skipped) | ok (1 skipped) | ok (1 skipped) | ok (1 skipped) | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| the control stack | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| introspection, debugging and coverage | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| compiler and structure internals | ok (9 not checked) | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| the reader and packages | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| text: Unicode, encodings, streams and digests | ok (2 not checked) | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| foreign calls and raw pointers | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| files, environment, clocks and sockets | ok (11 not checked) | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| processes, signals and the command line | ok (2 not checked) | ok | ok | **2 kind changed** | ok | ok | ok | ok | **2 kind changed** | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| threads, locks, atomics and time bounds | ok (2 not checked) | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |
| language extensions | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok | ok |

Names not as they were at the pin:

- SBCL 2.6.9, arm64 macOS: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.9, arm64 macOS: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.9, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.9, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.11, arm64 macOS: `sb-ext:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.11, arm64 macOS: `sb-ext:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.11, arm64 macOS: `sb-int:make-weak-vector` moved (memory and the collector)
- SBCL 2.6.11, arm64 macOS: `sb-int:weak-vector-p` moved (memory and the collector)
- SBCL 2.6.11, arm64 macOS: `sb-ext:exit` kind changed (processes, signals and the command line)
- SBCL 2.6.11, arm64 macOS: `sb-ext:process-status` kind changed (processes, signals and the command line)
- SBCL 2.6.10, arm64 macOS: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.10, arm64 macOS: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.8, arm64 macOS: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.8, arm64 macOS: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.7, arm64 macOS: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.7, arm64 macOS: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.6, arm64 macOS: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.6, arm64 macOS: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.6, arm64 macOS: `module sb-simd` missing (raw array storage)
- SBCL 2.6.11, x86-64 Linux: `sb-ext:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.11, x86-64 Linux: `sb-ext:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.11, x86-64 Linux: `sb-int:make-weak-vector` moved (memory and the collector)
- SBCL 2.6.11, x86-64 Linux: `sb-int:weak-vector-p` moved (memory and the collector)
- SBCL 2.6.11, x86-64 Linux: `sb-ext:exit` kind changed (processes, signals and the command line)
- SBCL 2.6.11, x86-64 Linux: `sb-ext:process-status` kind changed (processes, signals and the command line)
- SBCL 2.6.10, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.10, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.8, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.8, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.7, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.7, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.6, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.6, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.5-85913ede1, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.5-85913ede1, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.4, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.4, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.3, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.3, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.5.11, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.5.11, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.0, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.0, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.1, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.1, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)
- SBCL 2.6.2, x86-64 Linux: `sb-int:make-weak-vector` missing (memory and the collector)
- SBCL 2.6.2, x86-64 Linux: `sb-int:weak-vector-p` missing (memory and the collector)

## The facade

`src/` names SBCL's internal packages in one file, `src/host/facade.lisp` (the package
`CL-XML-VOCABULARIES/HOST`; internal record of 2026-12-06, decision of 2026-12-06): an inlined wrapper,
macro, symbol macro, type or constant a name, named as SBCL names it, which
calls an extension or contrib, such as sb-posix, where one serves and says why the
internal name is kept where none does. The dependency-pins label fails when
another `src/` file names an internal package. An upgrade that
moves an internal name `src/` uses is a change to that file alone; `tools/`
and `test/` name internal packages at their own sites, below. The facade is
for upgrade containment only: an inlined wrapper is not a call
`sb-int:encapsulate` or `trace` can see, so it is no place to instrument
the engine.

## Upgrade

What to run, in order, to move the release to another SBCL. Each step says
what its failures mean; do the next step only when this one is clean.

1. **Ask the census, before anything loads.** With the new SBCL:

       sbcl --non-interactive --load tools/sbcl-dependence.lisp \
            --eval '(cl-xml-vocabularies/sbcl-dependence:check)'

   It prints the version line and one line per census name that is not as
   it was at 2.6.9, records the result in the census's version history (the
   compatibility matrix above; commit it), and exits non-zero when any FAILS:
   - `SBCL … has no SB-X::NAME …, read at FILES` — the name is gone. Each
     file named will not load (READ refuses to intern into a locked SB-
     package), nor will anything after it in its system. Rewrite those
     sites, with the name's *alternative* below where it has one.
   - `SBCL has no package SB-X` — the package is gone or renamed; every
     name in it, as above.
   - `SB-X:NAME is no longer external` — the trees write it with one colon,
     which no longer reads; write it with two (and say so in the census),
     or use the alternative.
   - `… is no longer FUNCTION/MACRO/VARIABLE/…` — the symbol is there but
     is not what the sites use it as: they will compile with warnings and
     fail when run. Where the entry's *used-as* names the kinds its uses
     are, a lost kind none of them needs is a NOTE instead (2.6.11 dropped
     `SB-EXT:EXIT`'s condition class; every use is a call).
   - `SBCL has no module …` — a contrib is gone; the systems that REQUIRE
     it will not load.
   - A NOTE (the status or home of a name moved, every use still reading;
     or an *optional* name or module missing, which its sites survive)
     needs no change to load; read it as a sign the name is in motion.
   - A SKIP is another platform's name (the feature it is read under does
     not hold): run step 1 on each platform the release is built for (arm64 macOS, x86-64 Linux).
2. **Load the systems cold** (an empty FASL cache): `(asdf:load-system
   "cl-xml-vocabularies/all")`, then the test and tools systems. A failure
   here, with step 1 clean, is a change the census cannot see — a name
   whose lambda list, return values or behaviour changed. Read the
   compiler's warnings for the census names first.
3. **Run the dependency-pins label** (the census's cells): the version line
   is a NOTE until step 6; the image cells repeat step 1 inside the gate;
   the platform-dependent behaviour below is where to look when a label
   later disagrees between platforms.
4. **Run the whole gate** (`tools/verify-everything.lisp`, with
   `:include-qt3 t` and `--dynamic-space-size 3072`) on each platform, and
   compare it, label by label and case by case, with the last gate on
   2.6.9. A red here is behaviour: a float printed or rounded differently, a
   condition class renamed, a performance ratchet moved.
5. **Remake the census**: `(cl-xml-vocabularies/sbcl-dependence:regenerate)`
   in an image of the new SBCL with the systems loaded, on each platform,
   so each name's status, home and kinds are the new version's.
6. **Move the pin**: `:sbcl-version` in data/sbcl-dependence.sexp (then
   regenerate, which re-renders this document), and README's SBCL
   paragraph (the development pin it names). The version line is a pass
   again.

The release supports more than the pin: the latest SBCL and every release
of the 12 months before it (decision of 2026-12-08), gated at each release as
docs/dist-readiness.md says — step 1 (with its record) and the
dependency-pins label on every version of the window, steps 2-4 on the
oldest and the newest. A name that moved inside the window goes through
the facade, found in each home it has had (src/host/facade.lisp, MOVED IN
THE WINDOW), never a feature test scattered in src/.

## Platform-dependent behaviour

- **The float-mode switch.** `sb-int:with-float-traps-masked` sets the floating-point modes on entry and restores them on exit. On x86-64 that is a call of `sb-vm::%floating-point-modes-setter` (two foreign calls a masked operation, which internal record of 2026-12-02 R3 takes out of XPath double arithmetic in range); on arm64 it compiles inline and the symbol does not exist. A file that read it as a literal did not load on arm64 (i389), so test/engine-gaps.lisp finds it by name, and its census entry is read under `:x86-64`.
- **NEON byte scanning.** The `sb-simd` contrib serves arm64 from SBCL 2.6.7 (its news: "the SB-SIMD contrib now supports ARM64"); before it, and on an SBCL without it (MacPorts' 2.6.8 on x86-64), the REQUIRE fails. src/dom/byte-scan.lisp reads its `sb-simd-neon` forms under `(:and :arm64 :cl-xml-vocabularies-simd)` and is the scalar loop elsewhere, so the module is optional. An x86-64 image skips those entries; check them on arm64 (internal record of 2026-12-08: 2.6.6 checks with the module missing, a NOTE).
- **The control stack.** The headroom check in src/dom/engine-scope.lisp reads the thread structure's stack bounds through `sb-vm` internals and asks `sb-impl:+internal-features+` which way the stack grows: facts of SBCL's runtime layout on each platform, the first thing to re-read after an upgrade if deep-path refusals change.
- **Raw float bits and words.** `sb-kernel:double-float-high-bits` and its kin give IEEE 754 bits, the same on both platforms; `sb-kernel:%vector-raw-bits` reads machine words, 64-bit little-endian on both.
- **Float digits.** Since internal record of 2026-12-08 (decision of 2026-12-08) the engine writes a float's digits itself (src/xnum/xnum.lisp `%shortest-float-digits`, Steele-White free-format as Burger and Dybvig give it), no longer through `sb-impl::flonum-to-digits`. Until then a change in how SBCL prints floats moved the engine's float output with it: SBCL 2.6.10 prints a subnormal with the fewest digits that tell it from its neighbours, and the smallest double's digits went from `49406564584124654` to `5` (internal record of 2026-12-08 S4: one engine-gap cell and QT4's fn-format-number-limits-007 moved). The engine now gives `5` (5.0E-324) on every SBCL.
- **macOS 27.** SBCL 2.6.5 and earlier place the darwin-arm64 static space at a fixed address (#x300000000) that macOS 27 does not give, and die at their first start (`failed to allocate 1048576 bytes at 0x300100000`); 2.6.6 moved it (lp#2156072). On arm64 macOS 27 the support window begins at 2.6.6 whatever its dates say (internal record of 2026-12-08).

## Contrib modules

| Module | For | Required at |
|---|---|---|
| `sb-bsd-sockets` | Sockets for the local servers (play server, engine host, stream serve). | tools/engine-host-mcp.lisp (require :sb-bsd-sockets); tools/play-server.lisp (require :sb-bsd-sockets); tools/stream-serve.lisp (require :sb-bsd-sockets) |
| `sb-concurrency` | Mailboxes between the streamed document's producer and its reader thread (src/dom/stream-source.lisp). | cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/dom); cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/host) |
| `sb-cover` | Coverage instrumentation for the CRAP metric's coverage half (tools/crap.lisp, tools/coverage-index.lisp). | tools/coverage-index.lisp (defun self-test); tools/crap.lisp (defun collect-coverage); tools/crap.lisp (eval-when) |
| `sb-introspect` | Who-calls, callees, lambda lists and definition sources for the code graph, the type graph and fn/sequences. | cl-xml-vocabularies-tools.asd (asdf:defsystem #:cl-xml-vocabularies/code-tools); cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/host); cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/impl); cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/xpath-fn); test/gate-results-tests.lisp (defun unreported-cells); tools/code-graph.lisp (eval-when); tools/crap.lisp (defun collect-coverage); tools/crap.lisp (eval-when); tools/specials-census.lisp (cl:eval-when); tools/type-graph.lisp (eval-when) |
| `sb-md5` | MD5 digests: an RFC 5147 fragment's md5 integrity check (src/fn/text-fragments.lisp, required when one is asked), the Quicklisp pin's files (dependency-pins), the tools. | cl-xml-vocabularies-tools.asd (asdf:defsystem #:cl-xml-vocabularies/rev-uri); src/host/facade.lisp (define-compiler-macro md5sum-sequence); src/host/facade.lisp (defun md5sum-sequence); test/dependency-pins.lisp (defun quicklisp-pin-cells); test/streaming-census.lisp (defun census-value-md5); tools/engine-host.lisp (require :sb-md5); tools/literate/experiments.lisp (eval-when); tools/rev-uri.lisp (eval-when) |
| `sb-posix` | The SBCL facade's system calls (src/host/facade.lisp, required by the trunk system, internal record of 2026-12-06); environment variables, process ids, fork and waitpid for the tests and tools (the cold-compile guard's forks, the play server). | cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/host); test/engine-gaps.lisp (defun test-gap158-utf16-names-unparseable-doc); tools/cold-compile-guard.lisp (defun child-form); tools/play-server.lisp (require :sb-posix) |
| `sb-simd` | NEON byte scanning in src/dom/byte-scan.lisp. *(read under `:arm64`)* | src/dom/byte-scan.lisp (eval-when) |

## Names, by package

286 names in 23 packages: 106 in internal packages (12 written with two colons), 180 in extension and contrib packages.

### SB-ALIEN — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-alien:alien-funcall` | external | external | function | Calling a C function (perf counters; the planted fatal `lose' in gate-results-tests). | cffi:foreign-funcall | test/gate-results-tests.lisp (defparameter +lose+); tools/verify-everything.lisp (defun %clone-tree); tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-alien:alien-sap` | external | external | function | The address of an alien value, for a system-area-pointer read. | cffi:mem-aptr | tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-alien:c-string` | external | external | symbol | The alien type of a C string argument. | cffi :string | test/gate-results-tests.lisp (defparameter +lose+); tools/verify-everything.lisp (defun %clone-tree) |
| `sb-alien:define-alien-routine` | external | external | macro | Declaring a C routine (macOS process accounting in perf-ratchet). | cffi:defcfun | tools/perf-ratchet.lisp (sb-alien:define-alien-routine) |
| `sb-alien:deref` | external | external | function | Reading an element of an alien array. | cffi:mem-aref | tools/perf-ratchet.lisp (defun %instructions-retired) |
| `sb-alien:extern-alien` | external | external | macro | A C symbol as an alien value. | cffi:foreign-symbol-pointer | test/gate-results-tests.lisp (defparameter +lose+); tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-alien:free-alien` | external | external | function | Freeing alien memory. | cffi:foreign-free | tools/perf-ratchet.lisp (defun %instructions-retired) |
| `sb-alien:int` | external | external | symbol | The alien type int. | cffi :int | tools/perf-ratchet.lisp (sb-alien:define-alien-routine); tools/verify-everything.lisp (defun %clone-tree); tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-alien:make-alien` | external | external | macro | Allocating alien memory. | cffi:foreign-alloc | tools/perf-ratchet.lisp (defun %instructions-retired) |
| `sb-alien:sap-alien` | external | external | macro | An alien view of a system-area pointer. | cffi pointers | tools/verify-everything.lisp (defun %clone-tree) |
| `sb-alien:unsigned` | external | external | symbol | The alien type of unsigned integers of a width. | cffi :uint8 … :uint64 | test/gate-results-tests.lisp (defun sigchld-cells); tools/perf-ratchet.lisp (defun %instructions-retired); tools/perf-ratchet.lisp (sb-alien:define-alien-routine); tools/verify-everything.lisp (defun %clone-tree); tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-alien:void` | external | external | symbol | The alien void return type (in a child image's form). | cffi :void | test/gate-results-tests.lisp (defparameter +lose+) |
| `sb-alien:with-alien` | external | external | macro | A stack-allocated alien buffer. | cffi:with-foreign-object | tools/verify-everything.lisp (defun %sigchld-disposition) |

### SB-BSD-SOCKETS — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-bsd-sockets:connection-refused-error` | external | external | class | A test client asking again while its server starts. | usocket:connection-refused-error | test/live-includes-tests.lisp (defun connect-local) |
| `sb-bsd-sockets:inet-socket` | external | external | class | A TCP socket class. | usocket | test/live-includes-tests.lisp (defun connect-local); tools/stream-serve.lisp (defun serve) |
| `sb-bsd-sockets:local-socket` | external | external | class | A Unix-domain socket class. | usocket (no local sockets) / iolib | tools/engine-host-mcp.lisp (defun forward); tools/play-server.lisp (defun client-main); tools/play-server.lisp (defun serve) |
| `sb-bsd-sockets:socket-accept` | external | external | function | Accepting a connection. | usocket:socket-accept | tools/play-server.lisp (defun serve); tools/stream-serve.lisp (defun serve) |
| `sb-bsd-sockets:socket-bind` | external | external | function | Binding a socket. | usocket:socket-listen | tools/play-server.lisp (defun serve); tools/stream-serve.lisp (defun serve) |
| `sb-bsd-sockets:socket-close` | external | external | function | Closing a socket. | usocket:socket-close | test/live-includes-tests.lisp (defun connect-local); test/live-includes-tests.lisp (defun read-ids); tools/engine-host-mcp.lisp (defun forward); tools/play-server.lisp (defun handle); tools/play-server.lisp (defun serve); tools/stream-serve.lisp (defun %serve-client); tools/stream-serve.lisp (defun stop) |
| `sb-bsd-sockets:socket-connect` | external | external | function | Connecting a socket. | usocket:socket-connect | test/live-includes-tests.lisp (defun connect-local); tools/engine-host-mcp.lisp (defun forward); tools/play-server.lisp (defun client-main) |
| `sb-bsd-sockets:socket-file-descriptor` | external | external | function | A socket's descriptor, to wait on it. | none portable | tools/play-server.lisp (defun serve) |
| `sb-bsd-sockets:socket-listen` | external | external | function | Listening on a socket. | usocket:socket-listen | tools/play-server.lisp (defun serve); tools/stream-serve.lisp (defun serve) |
| `sb-bsd-sockets:socket-make-stream` | external | external | function | A Lisp stream over a socket. | usocket:socket-stream | test/live-includes-tests.lisp (defun read-ids); tools/engine-host-mcp.lisp (defun forward); tools/play-server.lisp (defun socket-stream); tools/stream-serve.lisp (defun %serve-client) |
| `sb-bsd-sockets:socket-name` | external | external | function | The port a socket was bound to. | usocket:get-local-port | tools/stream-serve.lisp (defun serve) |
| `sb-bsd-sockets:socket-shutdown` | external | external | function | Half-closing a socket. | usocket:socket-shutdown | tools/engine-host-mcp.lisp (defun forward); tools/play-server.lisp (defun client-main) |
| `sb-bsd-sockets:sockopt-reuse-address` | external | external | function | SO_REUSEADDR on a listening socket. | usocket :reuse-address | tools/stream-serve.lisp (defun serve) |

### SB-C — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-c:*ir1-namespace*` | lookup | internal | symbol | The file's IR1 namespace, whose kept NIL constant (arm64) holds a REF in every component — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:eql-constants` | lookup | internal | function | The namespace's EQL constants table, where the kept NIL constant leaf is found — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:fasl-dump-component` | lookup | internal | function | The point a component has been written to the FASL, after which its IR is released — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:fasl-note-handle-for-constant` | lookup | internal | function | Seeing each constant the dumper records, to know the dynamic-extent LVARs it keys — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:fasl-output-eq-table` | lookup | internal | function | The dumper's EQ table, from which a dumped component's LVAR keys are removed — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:leaf-refs` | lookup | internal | function | The NIL constant leaf's REFs (read and set), from which a dumped component's REFs are removed — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:lvar` | lookup | internal | class | The IR class of the dynamic-extent region keys the dumper's EQ table holds — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:lvar-uses` | lookup | internal | function | An LVAR's use, whose component says which dumped component it belongs to — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |
| `sb-c:map-packed-xref-data` | external | external | function | Reading a compiled function's packed cross-reference data for the code graph's callees. | sb-introspect:find-function-callees (coarser) | tools/code-graph.lisp (defun %xref-callees); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-c:node-component` | lookup | internal | function | A node's component, matched against the component just dumped — test/compile-heap.lisp's CALL-RELEASING-DUMPED-COMPONENTS (internal record of 2026-12-07), which lets the file compiler drop a dumped component's IR; found by name, and the hook steps aside without it (the discipline guard names it, internal record of 2026-12-07). | none: without the release, SBCL 2.6.9 keeps every component's IR to the end of a file (internal record of 2026-12-07) | test/compile-heap.lisp (defparameter *compile-heap-internals*) |

### SB-CONCURRENCY — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-concurrency:make-mailbox` | external | external | function | A thread-safe mailbox. | lparallel.queue | src/host/facade.lisp (defun make-mailbox) |
| `sb-concurrency:receive-message` | external | external | function | Taking from a mailbox. | lparallel.queue:pop-queue | src/host/facade.lisp (defun receive-message) |
| `sb-concurrency:send-message` | external | external | function | Posting to a mailbox. | lparallel.queue:push-queue | src/host/facade.lisp (defun send-message) |

### SB-COVER — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-cover:merge-coverage` | external | external | function | Merging coverage saved by several images. | none portable | tools/coverage-index.lisp (defun run-gate-with-attribution); tools/coverage-index.lisp (defun self-test) |
| `sb-cover:reset-coverage` | external | external | function | Clearing coverage before a measured run. | none portable | tools/coverage-index.lisp (defun attributing-wrapper); tools/coverage-index.lisp (defun run-gate-with-attribution); tools/coverage-index.lisp (defun self-test); tools/crap.lisp (defun collect-coverage) |
| `sb-cover:restore-coverage` | external | external | function | Reading saved coverage back. | none portable | tools/coverage-index.lisp (defun run-gate-with-attribution); tools/coverage-index.lisp (defun self-test) |
| `sb-cover:save-coverage` | external | external | function | Saving coverage for the CRAP metric. | none portable | tools/coverage-index.lisp (defun attributing-wrapper); tools/coverage-index.lisp (defun run-gate-with-attribution); tools/coverage-index.lisp (defun self-test); tools/crap.lisp (defun collect-coverage) |
| `sb-cover:store-coverage-data` | external | external (SB-C) | symbol | The optimize quality that instruments compiled code for coverage. | none portable | tools/coverage-index.lisp (defun self-test); tools/crap.lisp (defmethod asdf:perform) |

### SB-DEBUG — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-debug:print-backtrace` | external | external | function | A backtrace in a tool's error report. | trivial-backtrace / uiop:print-backtrace | tools/play-server.lisp (defun run-request) |

### SB-DI — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-di:debug-fun-name` | external | external | function | The name of a frame's function, for the nearest engine function in a runtime error. | none portable | src/host/facade.lisp (defun debug-fun-name) |
| `sb-di:frame-debug-fun` | external | external | function | A stack frame's debug function (as above). | none portable | src/host/facade.lisp (defun frame-debug-fun) |
| `sb-di:frame-down` | external | external | function | Walking down the stack (as above). | none portable | src/host/facade.lisp (defun frame-down) |
| `sb-di:top-frame` | external | external | function | The innermost frame (as above). | none portable | src/host/facade.lisp (defun top-frame) |

### SB-EXT — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-ext:*after-gc-hooks*` | external | external | variable | Hooks run after a collection: the host guard's collection counter and peak samplers. | trivial-garbage (finalizers only); none equal | src/host/facade.lisp (define-symbol-macro *after-gc-hooks*) |
| `sb-ext:*core-pathname*` | external | external | variable | The running SBCL's core, passed with --core to a child started from *RUNTIME-PATHNAME*, so the child is this SBCL whatever PATH holds. | none portable | src/host/facade.lisp (re-exported *core-pathname*); test/records-dev-mode-tests.lisp (defparameter +probe+); test/records-dev-mode-tests.lisp (defun child); test/records-dev-mode-tests.lisp (defun this-runtime); tools/wide-compile.lisp (defun build) |
| `sb-ext:*default-external-format*` | external | external | variable | The default external format of the xslt command line (UTF-8). | none portable (pass :external-format to each open) | tools/xslt-cli.lisp (defun toplevel) |
| `sb-ext:*gc-real-time*` | lookup | external | variable | Wall time spent in collection, for GC-NANOSECONDS (found by name). | SB-EXT:*GC-RUN-TIME*, the fallback beside it | test/xqueryx-tests.lisp (defun gc-nanoseconds) |
| `sb-ext:*gc-run-time*` | external | external | variable | Run time spent in collection, for the perf and peak reports. | none portable | src/host/facade.lisp (re-exported *gc-run-time*); tools/perf-ratchet.lisp (defun %instructions); tools/perf-ratchet.lisp (defun %ms) |
| `sb-ext:*posix-argv*` | external | external | variable | The command line of command-line tools. | uiop:raw-command-line-arguments | tools/check-context-citations.lisp (defun main); tools/engine-host-mcp.lisp (defparameter *socket*); tools/gate-ledger.lisp (let); tools/host-gaps.lisp (let); tools/play-server.lisp (let); tools/port-citations.lisp (defun main); tools/readme-performance.lisp (when); tools/xslt-cli.lisp (defun toplevel) |
| `sb-ext:*runtime-pathname*` | external | external | variable | The running SBCL's executable, to start a child image of the same SBCL. | none portable | src/host/facade.lisp (re-exported *runtime-pathname*); test/discipline-guards.lisp (defun %cold-sbcl); test/gate-results-tests.lisp (defun child-scratch-cells); test/gate-results-tests.lisp (defun live-pin-cells); test/records-dev-mode-tests.lisp (defparameter +probe+); test/records-dev-mode-tests.lisp (defun child); test/records-dev-mode-tests.lisp (defun this-runtime); test/source-parse-tests.lisp (defun call-with-planted-repository); tools/cold-compile-guard.lisp (defun run-child); tools/cold-compile-guard.lisp (defun run-isolation); tools/dependents-smoke.lisp (defun run-dependent); tools/verify-everything.lisp (defun %child-command); tools/wide-compile.lisp (defun build) |
| `sb-ext:add-package-local-nickname` | external | external | function | Adding a package-local nickname at run time. | uiop/trivial-package-local-nicknames | test/form-address-tests.lisp (defun e2e-cells) |
| `sb-ext:always-bound` | external | external | symbol | Declaring a special always bound (no unbound check on read). | none (drop the declaration) | src/host/facade.lisp (defmacro declaim-always-bound) |
| `sb-ext:atomic-decf` | external | external | macro | A lock-free counter decrement. | a mutex around DECF | src/host/facade.lisp (defmacro atomic-decf) |
| `sb-ext:atomic-incf` | external | external | macro | A lock-free counter increment (blank-node counters, stats). | a mutex around INCF | src/host/facade.lisp (defmacro atomic-incf) |
| `sb-ext:bytes-consed-between-gcs` | external | external | function | The nursery size, set for measured runs. | none portable | src/host/facade.lisp (define-compiler-macro bytes-consed-between-gcs); src/host/facade.lisp (defun bytes-consed-between-gcs); tools/streaming-memory.lisp (defun %peak-during) |
| `sb-ext:define-hash-table-test` | external | external | macro | A custom hash-table test (value-keyed tables). | genhash / an EQUAL key | src/host/facade.lisp (defmacro define-hash-table-test) |
| `sb-ext:delete-directory` | external | external | function | Deleting a scratch directory. | uiop:delete-directory-tree | tools/verify-everything.lisp (defun call-with-process-temporary-directory) |
| `sb-ext:disable-debugger` | external | external | function | A command-line tool exits on an error instead of entering the debugger. | uiop's --non-interactive handling | tools/xslt-cli.lisp (defun toplevel) |
| `sb-ext:double-float-negative-infinity` | external | external | constant | -INF as a double. | float-features:double-float-negative-infinity | src/host/facade.lisp (re-exported double-float-negative-infinity) |
| `sb-ext:double-float-positive-infinity` | external | external | constant | +INF as a double. | float-features:double-float-positive-infinity | src/host/facade.lisp (re-exported double-float-positive-infinity) |
| `sb-ext:dynamic-space-size` | external | external | function | The heap's size, for the gate's heap refusal and peak reports. | none portable | src/host/facade.lisp (define-compiler-macro dynamic-space-size); src/host/facade.lisp (defun dynamic-space-size); tools/cold-compile-guard.lisp (defun run-child); tools/cold-compile-guard.lisp (defun run-isolation); tools/coverage-index.lisp (defun check-heap); tools/crap.lisp (defun check-heap); tools/emit-xslt30-corpus.lisp (defun emit); tools/perf-ratchet.lisp (defun run); tools/verify-everything.lisp (defun %child-command); tools/verify-everything.lisp (defun check-heap-for-qt3); tools/verify-everything.lisp (defun run-all); tools/wide-compile.lisp (defun build) |
| `sb-ext:exit` | external | external | function, class | Leaving the image with a status (command-line tools, child images). | uiop:quit | test/gate-results-tests.lisp (defparameter +exit-abort+); test/gate-results-tests.lisp (defun crash-cells); tools/check-context-citations.lisp (defun main); tools/coercion-kernel-check.lisp (defun report); tools/cold-compile-guard.lisp (defun child-form); tools/fn40-check.lisp (defun report); tools/gate-ledger.lisp (let); tools/play-server.lisp (defun client-main); tools/read-check.lisp (defun main); tools/readme-performance.lisp (when); tools/sbcl-dependence.lisp (defun check); tools/xslt-cli.lisp (defun toplevel) |
| `sb-ext:float-infinity-p` | external | external | function | Telling INF from a finite double (XPath arithmetic, casts, formatting). | float-features:float-infinity-p | src/host/facade.lisp (define-compiler-macro float-infinity-p); src/host/facade.lisp (defun float-infinity-p); tools/emit-qt3-cases.lisp (defun json-double) |
| `sb-ext:float-nan-p` | external | external | function | Telling NaN (XPath arithmetic, casts, comparisons). | float-features:float-nan-p | src/host/facade.lisp (define-compiler-macro float-nan-p); src/host/facade.lisp (defun float-nan-p); tools/emit-qt3-cases.lisp (defun json-double) |
| `sb-ext:gc` | external | external | function | A full collection before a measurement. | trivial-garbage:gc | src/host/facade.lisp (define-compiler-macro gc); src/host/facade.lisp (defun full-gc); src/host/facade.lisp (defun gc); test/discipline-guards.lisp (defun %compile-heap-mark); test/gate-40.lisp (defun xslt40-gate-outcomes); test/gate-results-tests.lisp (defun peak-cells); test/gate-results-tests.lisp (defun retained-cells); tools/canonical-piece-matrix.lisp (defun %cl-job); tools/cold-compile-guard.lisp (defun child-form); tools/perf-ratchet.lisp (defun %instructions); tools/perf-ratchet.lisp (defun %ms); tools/regex-neighbour-compare.lisp (defun bench); tools/streaming-memory.lisp (defun %peak-during); tools/unicode-tier2.lisp (defun xslt-failures); tools/verify-everything.lisp (defun note-suite-retained); tools/verify-everything.lisp (defun run-all); tools/xt-speedo.lisp (defun %collect-between-runs); tools/xt-speedo.lisp (defun run) |
| `sb-ext:get-bytes-consed` | external | external | function | Bytes allocated, for the consing ceilings and perf pins. | none portable | src/host/facade.lisp (define-compiler-macro bytes-consed); src/host/facade.lisp (defun bytes-consed); test/discipline-guards.lisp (defun steady-state-bytes-consed); test/discipline-guards.lisp (defun test-guard-environment-sharing); test/harness.lisp (defun bytes-consed-exactly); tools/itunes-one-pass.lisp (defun run); tools/perf-ratchet.lisp (defun %instructions); tools/perf-ratchet.lisp (defun %ms); tools/regex-neighbour-compare.lisp (defun bench); tools/static-arg-probe.lisp (defmacro %measured) |
| `sb-ext:hash-table-synchronized-p` | external | external | function | Asking whether a shared table is synchronized. | none (a mutex) | src/host/facade.lisp (define-compiler-macro hash-table-synchronized-p); src/host/facade.lisp (defun hash-table-synchronized-p) |
| `sb-ext:hash-table-weakness` | external | external | function | Asking a table's weakness. | trivial-garbage:hash-table-weakness | src/host/facade.lisp (defun hash-table-weakness) |
| `sb-ext:make-weak-pointer` | external | external | function | Weak references (caches that let documents be collected). | trivial-garbage:make-weak-pointer | src/host/facade.lisp (define-compiler-macro make-weak-pointer); src/host/facade.lisp (defun make-weak-pointer) |
| `sb-ext:make-weak-vector` | lookup | external | function | A cache whose entries live only while something else holds them (the scaffold's wrapper and content caches, internal record of 2026-12-07 R2). | A simple vector of weak pointers (trivial-garbage:make-weak-pointer): an extra 32-byte object an entry. | src/host/facade.lisp (defun make-weak-vector) |
| `sb-ext:native-namestring` | external | external | function | A path as the OS spells it. | uiop:native-namestring | src/host/facade.lisp (defun native-namestring) |
| `sb-ext:octets-to-string` | external | external | function | Decoding octets in an encoding (the XML readers, unparsed-text, archives). | babel:octets-to-string (already a dependency; slower) | src/host/facade.lisp (re-exported octets-to-string); test/code-dom-transform-tests.lisp (defun utf8); test/iri/tests.lisp (defun percent-decode); test/scanner-source-driver.lisp (defun run-typed-invariant-check); test/xsd/octet-settle-tests.lisp (defun octet-settle-ranges); tools/emit-xslt30-corpus.lisp (defun file-text); tools/export-manifest.lisp (defun header-layout-problem); tools/fn40-unicode-tables.lisp (defun whatwg-xml-entities); tools/read-check.lisp (defun utf-8-text); tools/reference.lisp (defun %percent-decode); tools/regex-backend-bench.lisp (defun bench-range-entry); tools/regex-backend-bench.lisp (defun bench-stream-long); tools/rev-uri.lisp (defun %blob-texts); tools/scaffold-differential.lisp (defun canonical-or-refused); tools/source-blit-guard.lisp (defun check-ranges); tools/spec-links.lisp (defun unpct); tools/xt-speedo.lisp (defun edited-stylesheet-octets) |
| `sb-ext:package-local-nicknames` | external | external | function | Reading a package's local nicknames. | trivial-package-local-nicknames | src/docrecord/index.lisp (defun package-for) |
| `sb-ext:package-locked-p` | external | external | function | Asking whether a package is locked before defining into it. | none portable | test/discipline-guards.lisp (defun %earmuffed-binders) |
| `sb-ext:posix-environ` | external | external | function | The whole process environment. | none portable (osicat) | src/host/facade.lisp (define-compiler-macro posix-environ); src/host/facade.lisp (defun posix-environ); tools/verify-everything.lisp (defun child-fasl-environment) |
| `sb-ext:posix-getenv` | external | external | function | One environment variable. | uiop:getenv | tools/corpus-cache.lisp (defun cache-root); tools/engine-host-mcp.lisp (defparameter *socket*) |
| `sb-ext:primitive-object-size` | external | external | function | An object's size in bytes, for memory pins. | none portable | src/host/facade.lisp (define-compiler-macro primitive-object-size); src/host/facade.lisp (defun primitive-object-size) |
| `sb-ext:process-alive-p` | external | external | function | Whether a child process runs. | uiop:process-alive-p | src/host/facade.lisp (re-exported process-alive-p); test/discipline-guards.lisp (defun %cold-sbcl); test/gate-results-tests.lisp (defun live-pin-cells); tools/dependents-smoke.lisp (defun run-dependent) |
| `sb-ext:process-close` | external | external | function | Releasing a child process. | uiop:close-streams | tools/dependents-smoke.lisp (defun run-dependent); tools/read-check.lisp (defun call-with-git-output); tools/verify-everything.lisp (defun run-suite-in-child-retrying) |
| `sb-ext:process-exit-code` | external | external | function | A child's exit status. | uiop:wait-process | test/discipline-guards.lisp (defun %cold-sbcl); test/gate-results-tests.lisp (defun live-pin-cells); tools/check-context-citations.lisp (defun git); tools/corpus-cache.lisp (defun %local-clone-with); tools/corpus-cache.lisp (defun %sh); tools/read-check.lisp (defun call-with-git-output); tools/spec-convert.lisp (defun fetch); tools/verify-everything.lisp (defun run-suite-in-child-retrying) |
| `sb-ext:process-kill` | external | external | function | Signalling a child. | uiop:terminate-process | src/host/facade.lisp (re-exported process-kill); test/discipline-guards.lisp (defun %cold-sbcl); test/gate-results-tests.lisp (defun live-pin-cells); tools/dependents-smoke.lisp (defun run-dependent) |
| `sb-ext:process-output` | external | external | function | A child's output stream, read as it runs. | uiop:process-info-output | tools/read-check.lisp (defun call-with-git-output) |
| `sb-ext:process-status` | external | external | function, type | A child's state. | uiop:process-alive-p | tools/verify-everything.lisp (defun run-suite-in-child-retrying) |
| `sb-ext:process-wait` | external | external | function | Waiting for a child. | uiop:wait-process | src/host/facade.lisp (re-exported process-wait); test/discipline-guards.lisp (defun %cold-sbcl); test/gate-results-tests.lisp (defun live-pin-cells); tools/dependents-smoke.lisp (defun run-dependent); tools/read-check.lisp (defun call-with-git-output) |
| `sb-ext:run-program` | external | external | function | Starting a child process (child images, git, Saxon). | uiop:launch-program / uiop:run-program | src/host/facade.lisp (re-exported run-program); test/discipline-guards.lisp (defun %cold-sbcl); test/gate-results-tests.lisp (defun child-scratch-cells); test/gate-results-tests.lisp (defun live-pin-cells); test/gate-results-tests.lisp (defun seed-launch-cells); tools/check-context-citations.lisp (defun git); tools/corpus-cache.lisp (defun %local-clone-with); tools/corpus-cache.lisp (defun %sh); tools/dependents-smoke.lisp (defun run-dependent); tools/perf-ratchet.lisp (defun %other-sbcl-cpu-percent); tools/perf-ratchet.lisp (defun %sysctl-brand-string); tools/read-check.lisp (defun call-with-git-output); tools/spec-convert.lisp (defun fetch); tools/spec-convert.lisp (defun stale-retrieval); tools/verify-everything.lisp (defun run-suite-in-child-retrying) |
| `sb-ext:search-roots` | external | external | function | Finding what retains an object (leak pins). | none portable | src/host/facade.lisp (re-exported search-roots) |
| `sb-ext:seed-random-state` | external | external | function | A reproducible random state (fuzzers, fn:random-number-generator). | none portable (a seeded PRNG of one's own) | src/host/facade.lisp (re-exported seed-random-state); test/discipline-guards.lisp (defun test-guard-date-capture-reader); test/discipline-guards.lisp (defun test-guard-xpath-lexer-port); test/xsd/octet-settle-tests.lisp (defun octet-settle-instance); tools/fuzz.lisp (defun generate); tools/mutation-differential.lisp (defun random-script); tools/numeric-fast-path-guard.lisp (defun run); tools/partial-rejudge-differential.lisp (defun %one-instance); tools/regex-neighbour-compare.lisp (defun differential) |
| `sb-ext:string-to-octets` | external | external | function | Encoding a string (serialisers, digests, archives). | babel:string-to-octets (already a dependency; slower) | src/host/facade.lisp (re-exported string-to-octets); test/code-dom-lossless-tests.lisp (defun check-file); test/discipline-guards.lisp (defun test-guard-date-capture-reader); test/discipline-guards.lisp (defun test-guard-lexer-door); test/discipline-guards.lisp (defun test-guard-range-and-stepper); test/discipline-guards.lisp (defun test-guard-reject-machine); test/discipline-guards.lisp (defun test-guard-shared-regex-thread-safety); test/discipline-guards.lisp (defun test-guard-thompson-zero-alloc); test/docx-splice-tests.lisp (defun %docx-part-line-end-cells); test/docx-splice-tests.lisp (defun %docx-splice-paragraph); test/foreign-doors.lisp (defun build); test/navigator-name-symbols.lisp (defun octets); test/streaming-census.lisp (defun census-value-md5); test/xsd/lexical-classifier-tests.lisp (defun lex-ref); test/xsd/lexical-classifier-tests.lisp (defun test-lexical-differential); test/xsd/lexical-classifier-tests.lisp (defun test-lexical-prior); tools/canonical-piece-matrix.lisp (defun %cl-job); tools/dtd-stream-differential.lisp (defun %cells); tools/dtd-stream-differential.lisp (defun %control); tools/emit-qt3-cases.lisp (defun catalogue-digest); tools/emit-xslt30-corpus.lisp (defun file-text); tools/investigation-check.lisp (defun self-test); tools/lexer-bench.lisp (defun lex-thompson-token-range); tools/mutation-differential.lisp (defun stp-parse); tools/navigator-conformance.lisp (defun route-stp); tools/outcome-graph.lisp (defun encode-for-uri); tools/partial-rejudge-differential.lisp (defun %document); tools/perf-ratchet.lisp (defun %scan-document-tags); tools/piece-differential.lisp (defun canonical); tools/piece-differential.lisp (defun check-namespace-order); tools/pul-wire.lisp (defun tree-digest); tools/read-check.lisp (defun staged-files); tools/regex-backend-bench.lisp (defun bench-range-entry); tools/regex-backend-bench.lisp (defun bench-stream-long); tools/reject-machine-converse.lisp (defun check); tools/rev-uri.lisp (defmethod cl-xml-vocabularies/fn:handle-resource); tools/saxon-differential.lisp (defun canonical); tools/saxon-real-workload.lisp (defun canonical); tools/scaffold-differential.lisp (defun canonical-or-refused); tools/scaffold-differential.lisp (defun oracle-octets); tools/schema-compiled-differential.lisp (defun control); tools/spec-links.lisp (defun pct); tools/spec-links.lisp (defun quote-hash); tools/streamed-validation-cost.lisp (defun %octets); tools/typed-delivery-differential.lisp (defun bytes-differential); tools/typed-delivery-differential.lisp (defun classifier-accepts-p); tools/xt-speedo.lisp (defun %run-to-octets); tools/xt-speedo.lisp (defun assert-holds-p); tools/xt-speedo.lisp (defun edited-stylesheet-octets) |
| `sb-ext:symbol-global-value` | external | external | function | A special's global value regardless of bindings in this thread. | none portable | src/host/facade.lisp (re-exported symbol-global-value); tools/engine-host-isolation.lisp (defun cell); tools/engine-host-isolation.lisp (defun run-pin) |
| `sb-ext:timeout` | external | external | class | The condition WITH-TIMEOUT signals. | bordeaux-threads:timeout | src/host/facade.lisp (re-exported timeout); test/complement-pass.lisp (defun run-complement); test/conformance-catalogue-tests.lisp (defun conformance-catalogue-xslt-outcomes); test/gate-40.lisp (defun qt4-set-outcome); test/gate-40.lisp (defun xslt40-set-outcome); tools/emit-xslt30-corpus.lisp (defun run-case); tools/engine-host.lisp (defun xml-query); tools/regex-neighbour-compare.lisp (defun judged); tools/rust-stylesheet-census.lisp (defun census-stylesheet); tools/rust-stylesheet-ratchet.lisp (defun emit); tools/rust-stylesheet-ratchet.lisp (defun engine-answer); tools/schema-compiled-differential.lisp (defun run-diff); tools/xt-speedo.lisp (defun run); tools/xt-speedo.lisp (defun run-ours-modes) |
| `sb-ext:valid-type-specifier-p` | external | external | function | Whether a symbol names a type, for the census's kinds (tools/sbcl-dependence.lisp). | none portable (IGNORE-ERRORS around TYPEP) | tools/sbcl-dependence.lisp (defun symbol-kinds) |
| `sb-ext:weak-pointer-value` | external | external | function | Reading a weak reference. | trivial-garbage:weak-pointer-value | src/host/facade.lisp (re-exported weak-pointer-value) |
| `sb-ext:weak-vector-p` | lookup | external | function | Asserting a cache is weak (internal record of 2026-12-07 R2's test). | None portable; the test would assert the cache's emptiness after a collection alone. | src/host/facade.lisp (defun weak-vector-p) |
| `sb-ext:with-locked-hash-table` | external | external | macro | Holding a table's lock over several operations. | a mutex | src/host/facade.lisp (defmacro with-locked-hash-table) |
| `sb-ext:with-timeout` | external | external | macro | Bounding a case's time (the conformance drivers). | bordeaux-threads:with-timeout | src/host/facade.lisp (re-exported with-timeout); test/complement-pass.lisp (defun run-complement); test/conformance-catalogue-tests.lisp (defun conformance-catalogue-xslt-outcomes); test/gate-40.lisp (defun qt4-set-outcome); test/gate-40.lisp (defun xslt40-set-outcome); tools/emit-xslt30-corpus.lisp (defun run-case); tools/engine-host.lisp (defun xml-query); tools/regex-neighbour-compare.lisp (defun judged); tools/rust-stylesheet-census.lisp (defun census-stylesheet); tools/rust-stylesheet-ratchet.lisp (defun emit); tools/rust-stylesheet-ratchet.lisp (defun engine-answer); tools/schema-compiled-differential.lisp (defun run-diff); tools/xt-speedo.lisp (defun run); tools/xt-speedo.lisp (defun run-ours-modes) |
| `sb-ext:without-package-locks` | external | external | macro | Redefining in a locked package (tests' encapsulation, an instrument's patch). | none (avoid the redefinition) | src/host/facade.lisp (re-exported without-package-locks); test/foreign-doors.lisp (defun call-counting-interns); test/foreign-doors.lisp (defun call-recording-held); test/gate-results-tests.lisp (defun seed-launch-cells); test/navigator-name-symbols.lisp (defun call-counting-interns); test/navigator-name-symbols.lisp (defun call-with-liar); tools/falsify.lisp (defun %measured-once) |

### SB-GRAY — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-gray:fundamental-binary-output-stream` | external | external | class | A Gray binary output stream class (serialisation to octets). | trivial-gray-streams | src/host/facade.lisp (re-exported fundamental-binary-output-stream); tools/dtd-stream-differential.lisp (defclass %octets-out) |
| `sb-gray:fundamental-character-input-stream` | external | external | class | A Gray character input stream class. | trivial-gray-streams | src/host/facade.lisp (re-exported fundamental-character-input-stream) |
| `sb-gray:fundamental-character-output-stream` | external | external | class | A Gray character output stream class. | trivial-gray-streams | src/host/facade.lisp (re-exported fundamental-character-output-stream) |
| `sb-gray:stream-read-char` | external | external | function | Its read-char method. | trivial-gray-streams | src/host/facade.lisp (re-exported stream-read-char) |
| `sb-gray:stream-write-byte` | external | external | function | Its write-byte method. | trivial-gray-streams | src/host/facade.lisp (re-exported stream-write-byte); tools/dtd-stream-differential.lisp (defmethod sb-gray:stream-write-byte) |
| `sb-gray:stream-write-char` | external | external | function | Its write-char method. | trivial-gray-streams | src/host/facade.lisp (re-exported stream-write-char) |
| `sb-gray:stream-write-sequence` | external | external | function | Its write-sequence method. | trivial-gray-streams | src/host/facade.lisp (re-exported stream-write-sequence); tools/dtd-stream-differential.lisp (defmethod sb-gray:stream-write-sequence) |

### SB-IMPL — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-impl::%find-symbol` | internal | internal | function | The interning door a test counts calls of (FIND-SYMBOL's worker). | count CL:FIND-SYMBOL instead (it is not encapsulable: inlined) | src/host/facade.lisp (defconstant +find-symbol-function-name+) |
| `sb-impl::*backquote-depth*` | internal | internal | variable | Bound so the code DOM's reader reads a comma outside a backquote. | a readtable of one's own for , and ` | src/host/facade.lisp (define-symbol-macro *backquote-depth*); src/host/facade.lisp (defmacro with-backquote-depth) |
| `sb-impl:+internal-features+` | external | external | constant | Whether the control stack grows downward, for the stack headroom check. | none in an extension package (SB-IMPL exports it; SB-IMPL is internal) | src/host/facade.lisp (define-symbol-macro +internal-features+) |
| `sb-impl::comma` | internal | internal | class | The reader's representation of a comma inside a backquote, walked by the dynamism census. | none (the backquote representation is SBCL's own) | tools/dynamism-census.lisp (defun door-sites) |
| `sb-impl::encapsulation-info` | internal | internal | function, class | An encapsulated function's encapsulation record (code graph). | none exported | tools/code-graph.lisp (defun %encapsulation-targets) |
| `sb-impl::encapsulation-info-definition` | internal | internal | function | The function an encapsulation wraps (code graph). | none exported | tools/code-graph.lisp (defun %encapsulation-targets) |
| `sb-impl::native-file-kind` | internal | internal | function | Whether a directory entry is a symbolic link (dependents-smoke's .asd walk). | SB-POSIX:LSTAT and S-ISLNK (a contrib; a stat record per entry) | tools/dependents-smoke.lisp (defun %asd-files) |

### SB-INT — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-int:broken-pipe` | external | external | class | The condition for a closed pipe, quietly ending the xslt command line. | STREAM-ERROR (wider) | tools/xslt-cli.lisp (defun main) |
| `sb-int:character-decoding-error` | external | external | class | The condition for undecodable input in the XSLT driver's file read. | babel's decoding error, with babel decoding | src/host/facade.lisp (deftype character-decoding-error); tools/read-check.lisp (defun violations) |
| `sb-int:comma-expr` | external | external | function | The expression under a comma in the reader's backquote representation, walked by the dynamism census. | none (the backquote representation is SBCL's own) | tools/dynamism-census.lisp (defun door-sites) |
| `sb-int:encapsulate` | external, lookup | external | function | Wrapping a function by name to count or record its calls (tests and instruments; heddle's Unicode hook). | redefine with a wrapper (loses the original's identity) / cl-advice | src/host/facade.lisp (define-compiler-macro encapsulate); src/host/facade.lisp (defun encapsulate); test/compile-heap.lisp (defparameter *compile-heap-internals*); test/compile-heap.lisp (defun call-releasing-dumped-components); test/foreign-doors.lisp (defun call-counting-interns); test/foreign-doors.lisp (defun call-recording-held); test/gate-results-tests.lisp (defun saxon-processor-cells); test/gate-results-tests.lisp (defun seed-launch-cells); test/live-includes-tests.lisp (defun check-edit-sets); test/navigator-name-symbols.lisp (defun call-counting-interns); test/navigator-name-symbols.lisp (defun call-with-liar); test/rev-uri/tests.lisp (defun canonicaliser-checks); test/streaming-census.lisp (defun call-with-census-counting); test/xsd/schema-compiled-tests.lisp (defun test-substitution-group-probe); tools/accumulator-parity.lisp (defmacro with-recording); tools/emit-qt3-cases.lisp (defun xquf-set-captures); tools/falsify.lisp (defun %measured-once); tools/pul-wire.lisp (defun capture-cells); tools/pul-wire.lisp (defun capture-pul); tools/pul-wire.lisp (defun receive-updates); tools/result-text-guard.lisp (defun characters-for); tools/schema-compiled-differential.lisp (defun control); tools/static-arg-probe.lisp (defun call-harvesting); tools/static-arg-probe.lisp (defun call-with-blinding); tools/static-arg-probe.lisp (defun install); tools/stream-serve.lisp (sb-int:encapsulate); tools/streamed-validation-cost.lisp (defun %held); tools/validated-stream-differential.lisp (defun %case-run); tools/validated-stream-differential.lisp (defun %counting-taps); tools/validated-stream-differential.lisp (defun both-routes); tools/validated-stream-differential.lisp (defun control) |
| `sb-int:encapsulated-p` | external | external | function | Whether a function is wrapped already. | none portable | src/host/facade.lisp (define-compiler-macro encapsulated-p); src/host/facade.lisp (defun encapsulated-p); tools/falsify.lisp (defun %measured-once); tools/static-arg-probe.lisp (defun call-harvesting); tools/static-arg-probe.lisp (defun uninstall) |
| `sb-int:get-external-format` | external | external | function | Whether SBCL has an external format for an encoding name (xsl:output encoding). | none portable (babel's encoding table, for babel's encodings) | src/host/facade.lisp (defun get-external-format) |
| `sb-int:info` | external | external | function | The global database: a name's kind and inline expansion (special-p, inlined-p). | none portable | src/host/facade.lisp (defmacro info); test/records-equivalence.lisp (defun cells); tools/advice.lisp (defun warn-if-inlined); tools/boundary-control.lisp (defun %special-p) |
| `sb-int:make-weak-vector` | lookup | missing | symbol | A cache whose entries live only while something else holds them (the scaffold's wrapper and content caches, internal record of 2026-12-07 R2), from 2.6.11. | A simple vector of weak pointers (trivial-garbage:make-weak-pointer): an extra 32-byte object an entry. | src/host/facade.lisp (defun make-weak-vector) |
| `sb-int:simple-reader-package-error` | external | external | class | The reader's missing-package condition, read past in a table scan. | READER-ERROR (wider) | test/discipline-guards.lisp (defun %inline-table-scan) |
| `sb-int:stream-decoding-error` | external | external | class | The condition for undecodable bytes when a table file is read. | babel's decoding error | tools/fn40-unicode-tables.lisp (defun read-lines); tools/spec-links.lisp (defun widened-edges) |
| `sb-int:strerror` | external | external | function | The text of an errno for EXPath file's errors. | none portable | src/host/facade.lisp (defun strerror) |
| `sb-int:unencapsulate` | external, lookup | external | function | Removing such a wrapper. | as ENCAPSULATE | src/host/facade.lisp (define-compiler-macro unencapsulate); src/host/facade.lisp (defun unencapsulate); test/compile-heap.lisp (defparameter *compile-heap-internals*); test/compile-heap.lisp (defun call-releasing-dumped-components); test/foreign-doors.lisp (defun call-counting-interns); test/foreign-doors.lisp (defun call-recording-held); test/gate-results-tests.lisp (defun saxon-processor-cells); test/gate-results-tests.lisp (defun seed-launch-cells); test/live-includes-tests.lisp (defun check-edit-sets); test/navigator-name-symbols.lisp (defun call-counting-interns); test/navigator-name-symbols.lisp (defun call-with-liar); test/rev-uri/tests.lisp (defun canonicaliser-checks); test/streaming-census.lisp (defun call-with-census-counting); test/xsd/schema-compiled-tests.lisp (defun test-substitution-group-probe); tools/accumulator-parity.lisp (defmacro with-recording); tools/emit-qt3-cases.lisp (defun xquf-set-captures); tools/falsify.lisp (defun %measured-once); tools/pul-wire.lisp (defun capture-cells); tools/pul-wire.lisp (defun capture-pul); tools/pul-wire.lisp (defun receive-updates); tools/result-text-guard.lisp (defun characters-for); tools/schema-compiled-differential.lisp (defun control); tools/static-arg-probe.lisp (defun call-harvesting); tools/static-arg-probe.lisp (defun call-with-blinding); tools/static-arg-probe.lisp (defun uninstall); tools/streamed-validation-cost.lisp (defun %held); tools/validated-stream-differential.lisp (defun %case-run); tools/validated-stream-differential.lisp (defun %counting-taps); tools/validated-stream-differential.lisp (defun both-routes); tools/validated-stream-differential.lisp (defun control) |
| `sb-int:weak-vector-p` | lookup | missing | symbol | Asserting a cache is weak (internal record of 2026-12-07 R2's test), from 2.6.11. | None portable; the test would assert the cache's emptiness after a collection alone. | src/host/facade.lisp (defun weak-vector-p) |
| `sb-int:with-float-traps-masked` | external | external | macro | IEEE arithmetic without traps: XPath double/float arithmetic (WITH-IEEE-ARITHMETIC) and format-number's scaling. The mode switch is platform-dependent: see above. | float-features:with-float-traps-masked | src/host/facade.lisp (defmacro with-float-traps-masked); test/cast-error-code-census.lisp (defun door-saxon); tools/fuzz.lisp (defun run-saxon) |

### SB-INTROSPECT — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-introspect:definition-source-form-path` | external | external | function | Where a definition is in its file (code tools). | none portable | tools/crap.lisp (defun introspect-tlfs) |
| `sb-introspect:definition-source-pathname` | external | external | function | A definition's file (code tools). | none portable | tools/code-graph.lisp (defun %system-of); tools/crap.lisp (defun introspect-tlfs); tools/file-graph.lisp (defun %sym->file); tools/specials-census.lisp (defun xref-harvest) |
| `sb-introspect:find-definition-source` | external | external | function | A function's definition source. | none portable | tools/code-graph.lisp (defun %system-of); tools/file-graph.lisp (defun %sym->file); tools/specials-census.lisp (defun xref-harvest) |
| `sb-introspect:find-definition-sources-by-name` | external | external | function | A name's definition sources. | none portable | tools/crap.lisp (defun introspect-tlfs) |
| `sb-introspect:find-function-callees` | external, lookup | external | function | A compiled function's callees (code graph; a gate-results cell, found by name). | none portable | src/host/facade.lisp (re-exported find-function-callees); test/gate-results-tests.lisp (defun unreported-cells) |
| `sb-introspect:find-function-callers` | external | external | function | A function's callers (code graph). | none portable | src/host/facade.lisp (re-exported find-function-callers) |
| `sb-introspect:function-lambda-list` | external | external | function | A function's lambda list (fn/sequences' arity, code tools; the facade's %FUN-LAMBDA-LIST, internal record of 2026-12-06). | none portable | src/host/facade.lisp (define-compiler-macro function-lambda-list); src/host/facade.lisp (defun %fun-lambda-list); src/host/facade.lisp (defun function-lambda-list); tools/emit-swift.lisp (defun lambda-list-arities) |
| `sb-introspect:who-calls` | external | external | function | Cross-reference: callers (code graph). | none portable | tools/code-graph.lisp (defun %door-path-pairs); tools/code-graph.lisp (defun build) |
| `sb-introspect:who-references` | external | external | function | Cross-reference: readers of a special (code graph, specials census). | none portable | tools/code-graph.lisp (defun %dependency-hook-pairs) |

### SB-KERNEL — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-kernel:%array-available-elements` | external | external | function | An adjustable column's capacity, read without a type dispatch (scaffold's columns), and set when a column is trimmed in place (internal record of 2026-12-07 R1). | ARRAY-TOTAL-SIZE (a dispatch per push); ADJUST-ARRAY (a copy) | src/host/facade.lisp (defun %array-available-elements); src/host/facade.lisp (defun) |
| `sb-kernel:%array-data` | external | external | function | An adjustable array's storage vector (scaffold columns, piece storage). | SB-KERNEL:WITH-ARRAY-DATA / ARRAY-DISPLACEMENT (slower) | src/host/facade.lisp (define-compiler-macro %array-data); src/host/facade.lisp (defun %array-data) |
| `sb-kernel:%array-displaced-p` | external | external | function | Whether a column is displaced, before its storage is used directly. | ARRAY-DISPLACEMENT | src/host/facade.lisp (defun %array-displaced-p) |
| `sb-kernel:%array-fill-pointer` | external | external | function | A column's fill pointer, read and set without checks. | FILL-POINTER | src/host/facade.lisp (defun %array-fill-pointer); src/host/facade.lisp (defun) |
| `sb-kernel:%closure-fun` | external | external | function | A closure's underlying function (code graph). | none portable | tools/code-graph.lisp (defun %encapsulation-targets); tools/code-graph.lisp (defun %entry-targets) |
| `sb-kernel:%code-entry-point` | external | external | function | A code object's entry points (code graph). | none portable | tools/code-graph.lisp (defun %late-bound-pairs); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-kernel:%fun-name` | external | external | function | A function's name in a test's report. | SB-INTROSPECT / NTH-VALUE 2 FUNCTION-LAMBDA-EXPRESSION | src/host/facade.lisp (define-compiler-macro %fun-name); src/host/facade.lisp (defun %fun-name) |
| `sb-kernel:%log10` | external | external | function | The C library's log10 for math:log10 (exact at powers of ten). | (LOG X 10d0) (not exact at powers of ten) | src/host/facade.lisp (defun %log10) |
| `sb-kernel:%make-ratio` | external | external | symbol | A ratio from a numerator and denominator already in lowest terms, without a GCD (decimal arithmetic). | (/ N D) (a GCD per ratio) | src/host/facade.lisp (defun %make-ratio) |
| `sb-kernel:%set-array-dimension` | external | external | symbol | A trimmed column header told its new dimension (internal record of 2026-12-07 R1). | ADJUST-ARRAY (a copy) | src/host/facade.lisp (defun %set-array-dimension) |
| `sb-kernel:%shrink-vector` | external | external | function | A column trimmed to its fill pointer in place: its data vector cut, its tail returned at the next collection (the scaffold column trim, internal record of 2026-12-07 R1). | ADJUST-ARRAY or SUBSEQ (a copy: the exact columns allocated at once, 733 MB at the end of a 100 MB parse) | src/host/facade.lisp (defun %shrink-vector) |
| `sb-kernel:%simple-fun-name` | external | external | function | A simple function's name (code graph). | none portable | tools/code-graph.lisp (defun %encapsulation-targets); tools/code-graph.lisp (defun %entry-targets); tools/code-graph.lisp (defun %late-bound-pairs); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-kernel:%simple-fun-xrefs` | external | external | function | A simple function's packed cross-references (code graph). | none portable | tools/code-graph.lisp (defun %xref-callees); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-kernel:%vector-raw-bits` | external | external | function | A word of a specialised vector's storage, for word-at-a-time scans of UTF-8 octets. | AREF octet by octet (slower) | src/host/facade.lisp (defun %vector-raw-bits) |
| `sb-kernel::*gc-epoch*` | internal | internal | variable | Changes with every collection: the host guard asks whether one happened since it last looked. | a counter in SB-EXT:*AFTER-GC-HOOKS* (runs later, in another thread) | src/host/facade.lisp (define-symbol-macro *gc-epoch*) |
| `sb-kernel:asterisks-around-lexical-variable-name` | external | external | class | A style warning the cold-compile guard's child muffles. | STYLE-WARNING (wider) | tools/cold-compile-guard.lisp (defun child-form) |
| `sb-kernel:closure` | external | external | type | The type of a closure (code graph). | FUNCTIONP (wider) | tools/code-graph.lisp (defun %encapsulation-targets); tools/code-graph.lisp (defun %entry-targets) |
| `sb-kernel:code-header-ref` | external | external | function | A code object's constants (code graph's late-bound pairs). | none portable | tools/code-graph.lisp (defun %late-bound-pairs) |
| `sb-kernel:code-header-words` | external | external | function | A code object's header length (as above). | none portable | tools/code-graph.lisp (defun %late-bound-pairs) |
| `sb-kernel:code-n-entries` | external | external | function | A code object's entry count (as above). | none portable | tools/code-graph.lisp (defun %late-bound-pairs); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-kernel:current-sp` | external | external | function | The stack pointer, for the control-stack headroom check (a deep path refused before it overflows). | none portable | src/host/facade.lisp (defun current-sp) |
| `sb-kernel:dd-constructors` | external | external | function | A structure's constructors (code graph's accessor initargs). | none portable | tools/code-graph.lisp (defun %accessor-initargs) |
| `sb-kernel:dd-slots` | external | external | function | A structure's slot descriptions (IR record pins). | SB-MOP:CLASS-SLOTS of its structure class | src/host/facade.lisp (define-compiler-macro dd-slots); src/host/facade.lisp (defun dd-slots) |
| `sb-kernel:defstruct-slot-description` | external | external | class | The type of a structure slot description (code graph). | SB-MOP slot definitions | tools/code-graph.lisp (defun %accessor-initargs) |
| `sb-kernel:do-closure-values` | external | external | macro | Iterating a closure's captured values, for the code graph's encapsulation targets. | none portable | tools/code-graph.lisp (defun %encapsulation-targets) |
| `sb-kernel:double-float-high-bits` | external | external | function | The high word of a double's IEEE bits (EXPath binary). | ieee-floats:encode-float64 | src/host/facade.lisp (defun double-float-high-bits) |
| `sb-kernel:double-float-low-bits` | external | external | function | The low word of a double's IEEE bits (EXPath binary). | ieee-floats:encode-float64 | src/host/facade.lisp (defun double-float-low-bits) |
| `sb-kernel:dsd-accessor-name` | external | external | function | A structure slot's accessor (IR record pins). | SB-MOP slot definitions | src/host/facade.lisp (define-compiler-macro dsd-accessor-name); src/host/facade.lisp (defun dsd-accessor-name) |
| `sb-kernel:dsd-default` | external | external | function | A structure slot's default (IR record pins). | SB-MOP:SLOT-DEFINITION-INITFORM | src/host/facade.lisp (define-compiler-macro dsd-default); src/host/facade.lisp (defun dsd-default) |
| `sb-kernel:dsd-name` | external | external | function | A structure slot's name (IR record pins; code graph). | SB-MOP:SLOT-DEFINITION-NAME | src/host/facade.lisp (define-compiler-macro dsd-name); src/host/facade.lisp (defun dsd-name); tools/code-graph.lisp (defun %accessor-initargs) |
| `sb-kernel:dsd-type` | external | external | function | A structure slot's type (IR record pins). | SB-MOP:SLOT-DEFINITION-TYPE | src/host/facade.lisp (define-compiler-macro dsd-type); src/host/facade.lisp (defun dsd-type) |
| `sb-kernel:dynamic-usage` | external | external | function | Bytes of heap in use: the host guard, peak samplers, retained-memory figures. | none portable (ROOM's output) | src/host/facade.lisp (define-compiler-macro dynamic-usage); src/host/facade.lisp (defun dynamic-usage); test/gate-results-tests.lisp (defun child-peak-cells); test/gate-results-tests.lisp (defun peak-cells); test/gate-results-tests.lisp (defun retained-cells); test/gate-results-tests.lisp (defun saxon-processor-cells); test/gate-results-tests.lisp (defun sigchld-cells); tools/cold-compile-guard.lisp (defun child-form); tools/perf-ratchet.lisp (defun run); tools/streaming-memory.lisp (defun %peak-during); tools/verify-everything.lisp (defun %child-command); tools/verify-everything.lisp (defun %peak-sample); tools/verify-everything.lisp (defun note-peak-suite); tools/verify-everything.lisp (defun note-suite-retained); tools/verify-everything.lisp (defun run-all) |
| `sb-kernel:find-defstruct-description` | external | external | function | A structure's description (IR record pins). | FIND-CLASS and SB-MOP | src/host/facade.lisp (define-compiler-macro find-defstruct-description); src/host/facade.lisp (defun find-defstruct-description) |
| `sb-kernel:get-lisp-obj-address` | external | external | function | The address of an expression's IR object, the key of the compiled-closure memo's address-indexed front (internal record of 2026-12-02): a lookup without hashing the IR. | an EQ hash table keyed on the IR object itself (the weak memo behind the front already is one) | src/host/facade.lisp (defun get-lisp-obj-address) |
| `sb-kernel:make-double-float` | external | external | function | A double from its IEEE bits (EXPath binary, canonical JSON pins). | ieee-floats:decode-float64 | src/host/facade.lisp (define-compiler-macro make-double-float); src/host/facade.lisp (defun make-double-float) |
| `sb-kernel:make-single-float` | external | external | function | A float from its IEEE bits (EXPath binary). | ieee-floats:decode-float32 | src/host/facade.lisp (define-compiler-macro make-single-float); src/host/facade.lisp (defun make-single-float) |
| `sb-kernel:run-pending-finalizers` | external | external | function | Running finalizers now, to settle the heap before a reading. | none portable | src/host/facade.lisp (define-compiler-macro run-pending-finalizers); src/host/facade.lisp (defun full-gc); src/host/facade.lisp (defun run-pending-finalizers); tools/verify-everything.lisp (defun settle-after-collection) |
| `sb-kernel:simple-fun` | external | external | type | The type of a simple function (code graph). | FUNCTIONP (wider) | tools/code-graph.lisp (defun %entry-targets) |
| `sb-kernel:single-float-bits` | external | external | function | A float's IEEE bits (EXPath binary). | ieee-floats:encode-float32 | src/host/facade.lisp (defun single-float-bits) |
| `sb-kernel:structure-instance-accessor-p` | external | external | function | Whether a function is a structure accessor (code graph). | none portable | tools/code-graph.lisp (defun %accessor-initargs) |
| `sb-kernel:with-array-data` | external | external | macro | A (possibly displaced) array's simple storage and offsets, for tight loops over octets and columns. | a simple array throughout (a copy where one is not) | src/host/facade.lisp (defmacro with-array-data) |

### SB-MD5 — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-md5:md5sum-file` | lookup | external | function | A file's MD5, against the Quicklisp pin (found by name). | ironclad:digest-file :md5 | test/dependency-pins.lisp (defun quicklisp-pin-cells) |
| `sb-md5:md5sum-sequence` | lookup | external | function | The MD5 of a text's octets for an RFC 5147 md5 integrity check (found by name: SB-MD5 is required only then). | ironclad:digest-sequence :md5 | src/host/facade.lisp (define-compiler-macro md5sum-sequence); src/host/facade.lisp (defun md5sum-sequence); test/streaming-census.lisp (defun census-value-md5) |
| `sb-md5:md5sum-string` | external | external | function | A string's MD5 (tools). | ironclad:digest-sequence :md5 | tools/engine-host.lisp (defun xml-query); tools/literate/experiments.lisp (defun digest); tools/rev-uri.lisp (defun %md5) |

### SB-MOP — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-mop:accessor-method-slot-definition` | external | external | function | The slot a reader method reads (CLOS navigator, code tools). | closer-mop (already a dependency) | tools/code-graph.lisp (defun %accessor-initargs) |
| `sb-mop:class-direct-slots` | external | external | function | A class's own slots. | closer-mop | tools/type-graph.lisp (defun build) |
| `sb-mop:class-direct-subclasses` | external | external | function | A class's subclasses (type graph). | closer-mop | src/host/facade.lisp (re-exported class-direct-subclasses) |
| `sb-mop:class-direct-superclasses` | external | external | function | A class's superclasses. | closer-mop | tools/type-graph.lisp (defun build) |
| `sb-mop:class-precedence-list` | external | external | function | A class's precedence list. | closer-mop | src/host/facade.lisp (re-exported class-precedence-list) |
| `sb-mop:class-slots` | external | external | function | A class's slots (records, navigator, pins). | closer-mop | src/host/facade.lisp (re-exported class-slots); test/discipline-guards.lisp (defun test-guard-environment-sharing); test/records-dev-mode-tests.lisp (defparameter +probe+); test/xsd/schema-compiled-tests.lisp (defun test-typed-value-white-space); tools/schema-compiled-differential.lisp (defun %value-same-p) |
| `sb-mop:eql-specializer` | external | external | class | The class of an EQL specializer. | closer-mop | tools/type-graph.lisp (defun specializer->string) |
| `sb-mop:eql-specializer-object` | external | external | function | An EQL specializer's object. | closer-mop | tools/type-graph.lisp (defun specializer->string) |
| `sb-mop:generic-function-methods` | external | external | function | A generic function's methods. | closer-mop | test/navigator-name-symbols.lisp (defun protocol-classes); tools/code-graph.lisp (defun %accessor-initargs); tools/type-graph.lisp (defun build) |
| `sb-mop:generic-function-name` | external | external | function | A generic function's name. | closer-mop | src/host/facade.lisp (re-exported generic-function-name); tools/code-graph.lisp (defun %entry-targets); tools/type-graph.lisp (defun %resolve-gf); tools/type-graph.lisp (defun build); tools/type-graph.lisp (defun gf-iri) |
| `sb-mop:method-generic-function` | external | external | function | A method's generic function. | closer-mop | src/host/facade.lisp (re-exported method-generic-function) |
| `sb-mop:method-specializers` | external | external | function | A method's specializers (dispatch census). | closer-mop | test/navigator-name-symbols.lisp (defun protocol-classes); tools/code-graph.lisp (defun %accessor-initargs); tools/type-graph.lisp (defun build) |
| `sb-mop:slot-definition-initargs` | external | external | function | A slot's initargs. | closer-mop | tools/code-graph.lisp (defun %accessor-initargs) |
| `sb-mop:slot-definition-name` | external | external | function | A slot's name. | closer-mop | src/host/facade.lisp (re-exported slot-definition-name); test/xsd/schema-compiled-tests.lisp (defun test-typed-value-white-space); tools/schema-compiled-differential.lisp (defun %value-same-p); tools/type-graph.lisp (defun build) |
| `sb-mop:specializer-direct-methods` | external | external | function | The methods specialised on a class (type graph). | closer-mop | src/host/facade.lisp (re-exported specializer-direct-methods) |
| `sb-mop:standard-reader-method` | external | external | class | The class of a slot reader method. | closer-mop | tools/code-graph.lisp (defun %accessor-initargs) |

### SB-PCL — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-pcl::no-applicable-method-error` | internal | internal | class | The condition NO-APPLICABLE-METHOD signals, caught with TYPE-ERROR as XPath's type error in arithmetic and value comparison. | a NO-APPLICABLE-METHOD method on the generic functions concerned (portable, not equal: it changes what every caller sees) | src/host/facade.lisp (deftype no-applicable-method-error) |

### SB-POSIX — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-posix:close` | external | external | function | close(2), for the facade's UNIX-CLOSE, in place of SB-UNIX:UNIX-CLOSE (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defun unix-close) |
| `sb-posix:eexist` | external | external | constant | errno EEXIST, the facade's EEXIST (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defconstant eexist) |
| `sb-posix:fork` | lookup | external | function | Forking the cold-compile guard's child per tools/ file (found by name). | none portable | tools/cold-compile-guard.lisp (defun child-form) |
| `sb-posix:getenv` | external | external | function | An environment variable (tests, the engine host). | uiop:getenv | src/host/facade.lisp (re-exported getenv); test/context-table-guard.lisp (defun test-guard-context-table-starvation); tools/engine-host.lisp (defparameter *state-directory*) |
| `sb-posix:getpid` | external | external | function | The process id, for scratch names. | none portable (osicat) | src/host/facade.lisp (define-compiler-macro unix-getpid); src/host/facade.lisp (defun unix-getpid); tools/engine-host.lisp (defun xml-query); tools/play-server.lisp (defun handle); tools/play-server.lisp (defun serve) |
| `sb-posix:kill` | lookup | external | function | Killing a forked child past its time (found by name). | uiop:terminate-process (for its own children) | tools/cold-compile-guard.lisp (defun child-form) |
| `sb-posix:mkdir` | external | external | function | mkdir(2), for the facade's UNIX-MKDIR (EXPath file's exclusive create), in place of SB-UNIX:UNIX-MKDIR (internal record of 2026-12-06). | ENSURE-DIRECTORIES-EXIST (not exclusive) | src/host/facade.lisp (defun unix-mkdir) |
| `sb-posix:o-rdonly` | external | external | constant | open(2)'s read-only flag, the facade's O_RDONLY (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defconstant o_rdonly) |
| `sb-posix:open` | external | external | function | open(2), for the facade's UNIX-OPEN (scaffold's raw file read), in place of SB-UNIX:UNIX-OPEN (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defun unix-open) |
| `sb-posix:read` | external | external | function | read(2) into a pinned octet vector, for the facade's UNIX-READ, in place of SB-UNIX:UNIX-READ (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defun unix-read) |
| `sb-posix:s-ifmt` | external | external | constant | The file-type mask of a stat mode, the facade's S-IFMT (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defconstant s-ifmt) |
| `sb-posix:s-ifreg` | external | external | constant | The regular-file type, the facade's S-IFREG (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defconstant s-ifreg) |
| `sb-posix:setenv` | external, lookup | external | function | Setting an environment variable in tests. | none portable (osicat) | src/host/facade.lisp (re-exported setenv); test/context-table-guard.lisp (defun test-guard-context-table-starvation); test/engine-gaps.lisp (defun test-gap158-utf16-names-unparseable-doc) |
| `sb-posix:symlink` | external | external | function | Making a symbolic link (worktree and fixture set-up). | osicat:make-link | src/host/facade.lisp (re-exported symlink); test/live-includes-tests.lisp (defun check-containment) |
| `sb-posix:syscall-errno` | external | external | function | A failed call's errno, as above. | none portable | src/host/facade.lisp (defun unix-close); src/host/facade.lisp (defun unix-mkdir); src/host/facade.lisp (defun unix-open); src/host/facade.lisp (defun unix-read) |
| `sb-posix:syscall-error` | external | external | function, class | The condition sb-posix signals for a failed call, which the facade's wrappers turn back into SB-UNIX's (values NIL ERRNO) (internal record of 2026-12-06). | none portable | src/host/facade.lisp (defun unix-close); src/host/facade.lisp (defun unix-mkdir); src/host/facade.lisp (defun unix-open); src/host/facade.lisp (defun unix-read) |
| `sb-posix:unlink` | external | external | function | Removing a file or link. | DELETE-FILE | src/host/facade.lisp (re-exported unlink) |
| `sb-posix:unsetenv` | external | external | function | Unsetting an environment variable in tests. | none portable (osicat) | src/host/facade.lisp (re-exported unsetenv); test/context-table-guard.lisp (defun test-guard-context-table-starvation) |
| `sb-posix:waitpid` | lookup | external | function | Reaping the forked children (found by name). | none portable | tools/cold-compile-guard.lisp (defun child-form) |
| `sb-posix:wnohang` | lookup | external | constant | Non-blocking waitpid in the cold-compile guard's forks (found by name). | none portable | tools/cold-compile-guard.lisp (defun child-form) |

### SB-SIMD-NEON — contrib

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-simd-neon:u8.16` | external | external | function, type | A 16-octet NEON vector constant (byte-scan). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-in-octet-set-neon) |
| `sb-simd-neon:u8.16-and` | external | external | function | NEON AND (byte-scan). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-in-octet-set-neon) |
| `sb-simd-neon:u8.16-aref` | external | external | function | A 16-octet NEON load (byte-scan). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-in-octet-set-neon); src/dom/byte-scan.lisp (defun %find-non-ascii-neon) |
| `sb-simd-neon:u8.16-horizontal-max` | external | external | function | NEON horizontal max (byte-scan). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-in-octet-set-neon); src/dom/byte-scan.lisp (defun %find-non-ascii-neon) |
| `sb-simd-neon:u8.16-or` | external | external | function | NEON OR (byte-scan). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-non-ascii-neon) |
| `sb-simd-neon:u8.16-shiftr` | external | external | function | NEON shift right (byte-scan). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-in-octet-set-neon) |
| `sb-simd-neon:u8.16-shuffle` | external | external | function | NEON table lookup, TBL (byte-scan's nibble tables). *(read under `(:and :arm64 :cl-xml-vocabularies-simd)`; not in an image where that does not hold)* | the scalar loop beside it | src/dom/byte-scan.lisp (defun %find-in-octet-set-neon) |

### SB-SYS — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-sys:deadline-timeout` | external | external | class | The condition WITH-DEADLINE signals (xmlconf's per-case bound). | bordeaux-threads:timeout | tools/xmlconf.lisp (defmacro %within) |
| `sb-sys:enable-interrupt` | external | external | function | Restoring SBCL's SIGCHLD handler after a library (Saxon/C) replaced it. | none portable | test/gate-results-tests.lisp (defun %saxon-processor-forms); test/gate-results-tests.lisp (defun live-pin-cells); test/gate-results-tests.lisp (defun saxon-processor-cells); test/gate-results-tests.lisp (defun sigchld-cells); tools/saxon-differential.lisp (defun %saxonc-ready); tools/saxon-real-workload.lisp (defun saxon-ready-p); tools/verify-everything.lisp (defun restore-sigchld-handler); tools/xt-speedo.lisp (defun saxon-ready-p) |
| `sb-sys:find-foreign-symbol-address` | external | external | function | Whether libc has clonefile, for the gate's tree clone. | cffi:foreign-symbol-pointer | tools/verify-everything.lisp (defun %clone-tree) |
| `sb-sys:int-sap` | external | external | function | A system-area pointer from an address. | cffi:make-pointer | tools/verify-everything.lisp (defun %clone-tree); tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-sys:make-fd-stream` | external | external | function | A Lisp stream on a descriptor (the engine host's stdio). | none portable | tools/engine-host-mcp.lisp (defun main) |
| `sb-sys:sap+` | external | external | function | Pointer arithmetic for a raw read into an octet vector. | cffi:inc-pointer | src/host/facade.lisp (defun sap+) |
| `sb-sys:sap-int` | external | external | function | A pointer's address (the control-stack headroom check). | cffi:pointer-address | src/host/facade.lisp (defun sap-int) |
| `sb-sys:sap-ref-word` | external | external | function | Reading a word through a pointer (the SIGCHLD disposition). | cffi:mem-ref | tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-sys:scrub-control-stack` | external | external | function | Clearing dead stack words so a collection pin is not held by a stale reference. | none portable | src/host/facade.lisp (define-compiler-macro scrub-control-stack); src/host/facade.lisp (defun scrub-control-stack); tools/xt-speedo.lisp (defun %collect-between-runs) |
| `sb-sys:system-area-pointer` | external | external | class | The type of a raw pointer. | cffi foreign-pointer | tools/verify-everything.lisp (defun %sigchld-disposition) |
| `sb-sys:vector-sap` | external | external | function | A pinned vector's address, for read(2) straight into it. | cffi:with-pointer-to-vector-data | src/host/facade.lisp (defun vector-sap) |
| `sb-sys:wait-until-fd-usable` | external | external | function | Waiting on a descriptor (the play server). | none portable | tools/play-server.lisp (defun serve) |
| `sb-sys:with-deadline` | external | external | macro | Bounding a blocking operation's time (xmlconf). | bordeaux-threads:with-timeout | tools/xmlconf.lisp (defmacro %within) |
| `sb-sys:with-pinned-objects` | external | external | macro | Keeping a vector still while its address is in use (raw file read). | cffi:with-pointer-to-vector-data | src/host/facade.lisp (defmacro with-pinned-objects); tools/xt-speedo.lisp (defun %recompile-mode) |

### SB-THREAD — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-thread:*current-thread*` | external | external | variable | The running thread. | bordeaux-threads:current-thread | src/host/facade.lisp (define-compiler-macro current-thread); src/host/facade.lisp (defun current-thread); tools/streaming-memory.lisp (defun %peak-during) |
| `sb-thread:barrier` | external | external | macro | A memory barrier around a published value. | none portable | src/host/facade.lisp (defmacro barrier) |
| `sb-thread:condition-broadcast` | external | external | function | Waking every waiter. | bordeaux-threads:condition-broadcast | src/host/facade.lisp (defun condition-broadcast) |
| `sb-thread:condition-wait` | external | external | function | Waiting on a condition variable. | bordeaux-threads:condition-wait | src/host/facade.lisp (defun condition-wait) |
| `sb-thread:grab-mutex` | external | external | function | Taking the mutex again after a timed-out condition wait (host:condition-wait, internal record of 2026-12-10). | bordeaux-threads:acquire-lock | src/host/facade.lisp (defun condition-wait) |
| `sb-thread:holding-mutex-p` | external | external | function | Whether a timed-out condition wait left the mutex held (host:condition-wait, internal record of 2026-12-10). | bordeaux-threads (no portable form; track ownership) | src/host/facade.lisp (defun condition-wait) |
| `sb-thread:interrupt-thread` | external | external | function | Interrupting a thread (a test's cancellation). | bordeaux-threads:interrupt-thread | tools/streaming-memory.lisp (defun %peak-during) |
| `sb-thread:join-thread` | external | external | function | Waiting for a thread's result. | bordeaux-threads:join-thread | src/host/facade.lisp (define-compiler-macro join-thread); src/host/facade.lisp (defun join-thread); test/discipline-guards.lisp (defun %hammer); test/live-includes-tests.lisp (defun check-saves); test/live-includes-tests.lisp (defun check-socket); tools/engine-host-isolation.lisp (defun cell); tools/engine-host.lisp (defun run-concurrently); tools/stream-serve.lisp (defun stop); tools/streaming-memory.lisp (defun %peak-during); tools/verify-everything.lisp (defun %child-command); tools/verify-everything.lisp (defun stop-peak-sampler) |
| `sb-thread:list-all-threads` | external | external | function | Every thread (leak and peak checks). | bordeaux-threads:all-threads | src/host/facade.lisp (re-exported list-all-threads) |
| `sb-thread:make-mutex` | external | external | function | A mutex (shared caches and registries). | bordeaux-threads:make-lock | src/host/facade.lisp (define-compiler-macro make-mutex); src/host/facade.lisp (defun make-mutex); src/unicode/host.lisp (defun %make-lock); test/discipline-guards.lisp (defun %hammer); tools/engine-host.lisp (defvar *lock*); tools/gate-results.lisp (defstruct) |
| `sb-thread:make-semaphore` | external | external | function | A semaphore. | bordeaux-threads:make-semaphore | src/host/facade.lisp (defun make-semaphore); tools/engine-host-isolation.lisp (defun cell); tools/engine-host.lisp (defun run-concurrently) |
| `sb-thread:make-thread` | external | external | function | A thread (samplers, servers, parallel work). | bordeaux-threads:make-thread | src/host/facade.lisp (define-compiler-macro make-thread); src/host/facade.lisp (defun make-thread); test/discipline-guards.lisp (defun %hammer); test/live-includes-tests.lisp (defun check-saves); test/live-includes-tests.lisp (defun check-socket); tools/engine-host-isolation.lisp (defun request-thread); tools/engine-host.lisp (defun run-concurrently); tools/stream-serve.lisp (defun serve); tools/streaming-memory.lisp (defun %peak-during); tools/verify-everything.lisp (defun %child-command); tools/verify-everything.lisp (defun start-peak-sampler) |
| `sb-thread:make-waitqueue` | external | external | function | A condition variable. | bordeaux-threads:make-condition-variable | src/host/facade.lisp (defun make-waitqueue) |
| `sb-thread:signal-semaphore` | external | external | function | Signalling a semaphore. | bordeaux-threads:signal-semaphore | src/host/facade.lisp (defun signal-semaphore); tools/engine-host-isolation.lisp (defun cell); tools/engine-host-isolation.lisp (defun probe-apply); tools/engine-host.lisp (defun run-concurrently) |
| `sb-thread:thread-alive-p` | external | external | function | Whether a thread runs. | bordeaux-threads:thread-alive-p | src/host/facade.lisp (defun thread-alive-p); test/gate-results-tests.lisp (defun peak-cells) |
| `sb-thread:thread-name` | external | external | function | A thread's name. | bordeaux-threads:thread-name | src/host/facade.lisp (re-exported thread-name) |
| `sb-thread:thread-yield` | external | external | function | Yielding the processor in a wait loop. | bordeaux-threads:thread-yield | src/host/facade.lisp (re-exported thread-yield) |
| `sb-thread:wait-on-semaphore` | external | external | function | Waiting on a semaphore. | bordeaux-threads:wait-on-semaphore | src/host/facade.lisp (define-compiler-macro wait-on-semaphore); src/host/facade.lisp (defun wait-on-semaphore); tools/engine-host-isolation.lisp (defun cell); tools/engine-host-isolation.lisp (defun probe-apply); tools/engine-host.lisp (defun run-concurrently) |
| `sb-thread:with-mutex` | external | external | macro | Holding a mutex. | bordeaux-threads:with-lock-held | src/host/facade.lisp (defmacro with-mutex); src/unicode/host.lisp (defmacro %with-lock); test/discipline-guards.lisp (defun %hammer); tools/engine-host.lisp (defun identity-of); tools/engine-host.lisp (defun log-row); tools/engine-host.lisp (defun xml-query); tools/gate-results.lisp (defmacro emitting); tools/gate-results.lisp (defun call-with-results-tree); tools/gate-results.lisp (defun close-results) |

### SB-UNICODE — extension

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-unicode:age` | external | external | function | The Unicode version a character was assigned in: the host SBCL's Unicode version, as the latest (uv3's named recategorisations, internal record of 2026-12-08) — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | cl-unicode:age | src/host/facade.lisp (defun unicode-age); test/xqueryx-tests.lisp (defun uv3-host-unicode-version) |
| `sb-unicode:case-ignorable-p` | external | external | function | Unicode Case_Ignorable, for case mapping in context — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | cl-unicode | src/host/facade.lisp (defun unicode-case-ignorable-p) |
| `sb-unicode:cased-p` | external | external | function | Unicode Cased — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | cl-unicode | src/host/facade.lisp (defun unicode-cased-p) |
| `sb-unicode:casefold` | external | external | function | Unicode full case folding — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | the owned Unicode tables (src/text/owned-unicode.lisp) | src/host/facade.lisp (defun unicode-casefold) |
| `sb-unicode:combining-class` | external | external | function | Canonical combining class — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | cl-unicode:combining-class | src/host/facade.lisp (defun unicode-combining-class) |
| `sb-unicode:decimal-value` | external | external | function | A digit's decimal value (format-integer, number parsing). | cl-unicode:numeric-value | src/host/facade.lisp (defun unicode-decimal-value) |
| `sb-unicode:general-category` | external | external | function | General category (regex classes, name characters). | cl-unicode:general-category | src/host/facade.lisp (defun unicode-general-category); src/host/facade.lisp (re-exported general-category) |
| `sb-unicode:lowercase` | external | external | function | Full Unicode lower-casing — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | none equal (CHAR-DOWNCASE is simple mapping only) | src/host/facade.lisp (defun unicode-lowercase) |
| `sb-unicode:normalize-string` | external | external | function | NFC/NFD/NFKC/NFKD — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | uax-15 | src/host/facade.lisp (defun unicode-normalize) |
| `sb-unicode:numeric-value` | external | external | function | A character's numeric value (UnicodeData field 8; internal record of 2026-12-11) — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | cl-unicode:numeric-value | src/host/facade.lisp (defun unicode-numeric-value) |
| `sb-unicode:uppercase` | external | external | function | Full Unicode upper-casing — since decision of 2026-12-10 (internal record of 2026-12-10) the cross-check's oracle only (host:UNICODE-*, text:OWNED-DRIFT); the engine answers from its own tables on every host. | none equal (CHAR-UPCASE is simple mapping only) | src/host/facade.lisp (defun unicode-uppercase) |

### SB-UNIX — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-unix:clock-gettime` | external, lookup | external | function | The monotonic clock for timing pins (found by name). | GET-INTERNAL-REAL-TIME, the fallback beside it | test/xqueryx-tests.lisp (defun monotonic-nanoseconds); tools/perf-ratchet.lisp (defun %now-ms); tools/xt-speedo.lisp (defun %now-ms) |
| `sb-unix:clock-monotonic` | external, lookup | external | constant | Its clock id (found by name). | as CLOCK-GETTIME | test/xqueryx-tests.lisp (defun monotonic-nanoseconds); tools/perf-ratchet.lisp (defun %now-ms); tools/xt-speedo.lisp (defun %now-ms) |
| `sb-unix:sigchld` | external | external | constant | The SIGCHLD signal number (restoring SBCL's handler). | SB-POSIX:SIGCHLD | test/gate-results-tests.lisp (defun %saxon-processor-forms); test/gate-results-tests.lisp (defun live-pin-cells); test/gate-results-tests.lisp (defun saxon-processor-cells); test/gate-results-tests.lisp (defun sigchld-cells); tools/saxon-differential.lisp (defun %saxonc-ready); tools/saxon-real-workload.lisp (defun saxon-ready-p); tools/verify-everything.lisp (defun %sigchld-disposition); tools/verify-everything.lisp (defun restore-sigchld-handler); tools/xt-speedo.lisp (defun saxon-ready-p) |
| `sb-unix::sigchld-handler` | internal | internal | function | SBCL's own SIGCHLD handler, put back after a library replaced it (internal record of 2026-11-25 R6). | none exported | test/gate-results-tests.lisp (defun %saxon-processor-forms); tools/saxon-differential.lisp (defun %saxonc-ready); tools/saxon-real-workload.lisp (defun saxon-ready-p); tools/verify-everything.lisp (defun restore-sigchld-handler); tools/xt-speedo.lisp (defun saxon-ready-p) |
| `sb-unix:unix-fstat` | external | external | function | fstat(2) (raw file read). | SB-POSIX:FSTAT (makes a STAT instance a call; kept behind the facade, internal record of 2026-12-06) | src/host/facade.lisp (defun unix-fstat) |
| `sb-unix:unix-getpid` | external | external | function | The process id, for scratch names. | SB-POSIX:GETPID (a contrib) | test/live-includes-tests.lisp (defun call-with-root); tools/corpus-cache.lisp (defun fill-corpus); tools/perf-ratchet.lisp (defun %instructions-retired); tools/perf-ratchet.lisp (defun %other-sbcl-cpu-percent); tools/streaming-memory.lisp (defun private-directory); tools/verify-everything.lisp (defun %process-temporary-directory-name); tools/verify-everything.lisp (defun child-fasl-scratch); tools/verify-everything.lisp (defun gate-run-id); tools/wide-compile.lisp (defun make-wide-copy) |

### SB-VM — internal

| Name | Written | Status | Kind | For | Alternative | Sites |
|---|---|---|---|---|---|---|
| `sb-vm:%floating-point-modes-setter` | lookup | internal | function | Counted by internal record of 2026-12-02 R3's cell: the float-mode switch a masked operation makes, a call on x86-64 (found by name). *(read under `:x86-64`; not in an image where that does not hold)* | none: it is the thing measured | test/engine-gaps.lisp (defun test-gap-transform-round-four) |
| `sb-vm:close-thread-alloc-region` | lookup | internal | function | Closing the allocation region so bytes consed read exactly (found by name). | GET-BYTES-CONSED bare, the fallback beside it | test/harness.lisp (defun bytes-consed-exactly) |
| `sb-vm:code-constants-offset` | external | external | constant | Where a code object's constants start (code graph). | none portable | tools/code-graph.lisp (defun %late-bound-pairs) |
| `sb-vm:code-header-widetag` | external | external | constant | The widetag of code objects, for a heap walk (code graph). | none portable | tools/code-graph.lisp (defun %late-bound-pairs); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-vm::current-thread-offset-sap` | internal | internal | function | A slot of the thread structure: the control stack's bounds. | none exported | src/host/facade.lisp (defun current-thread-offset-sap) |
| `sb-vm:gencgc-page-bytes` | external | external | constant | The collector's page size (an allocation-region pin). | none portable | test/discipline-guards.lisp (defun allocation-region-bytes) |
| `sb-vm:list-allocated-objects` | external | external | function | Every code object in the heap (code graph). | none portable | tools/code-graph.lisp (defun %late-bound-pairs); tools/code-graph.lisp (defun external-callees); tools/specials-census.lisp (defun xref-harvest) |
| `sb-vm::thread-control-stack-end-slot` | internal | internal | constant | The thread slot of the control stack's end. | none exported | src/host/facade.lisp (define-symbol-macro thread-control-stack-end-slot) |
| `sb-vm::thread-control-stack-start-slot` | internal | internal | constant | The thread slot of the control stack's start. | none exported | src/host/facade.lisp (define-symbol-macro thread-control-stack-start-slot) |

## Moved to exported names

Internal spellings moved to the exported name of the same symbol (internal record of 2026-12-02): the compiled code is the same, and the dependency-pins label refuses the old spelling anywhere in the trees.

| Was | Now |
|---|---|
| `sb-impl::*default-external-format*` | `sb-ext:*default-external-format*` |
| `sb-impl::comma-expr` | `sb-int:comma-expr` |
| `sb-impl::do-closure-values` | `sb-kernel:do-closure-values` |
| `sb-impl::get-external-format` | `sb-int:get-external-format` |
| `sb-vm::current-sp` | `sb-kernel:current-sp` |
| `sb-impl::+internal-features+` | `sb-impl:+internal-features+` |
| `sb-kernel::dd-constructors` | `sb-kernel:dd-constructors` |
| `sb-kernel::defstruct-slot-description` | `sb-kernel:defstruct-slot-description` |
| `sb-kernel::dsd-name` | `sb-kernel:dsd-name` |
| `sb-kernel::structure-instance-accessor-p` | `sb-kernel:structure-instance-accessor-p` |
