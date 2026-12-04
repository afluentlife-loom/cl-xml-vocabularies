;;;; data/sbcl-dependence.sexp — the census of every SBCL-specific name src/,
;;;; tools/ and test/ use (internal record plan-0706, decision 1205), read by tools/sbcl-dependence.lisp
;;;; and held against the running SBCL by the dependency-pins label. It is
;;;; remade by (cl-xml-vocabularies/sbcl-dependence:regenerate), which keeps each
;;;; entry's :feature :optional :purpose :alternative and :pending, and the census's
;;;; :moves (each (FROM NAME TO): FROM::NAME moved to the exported TO:NAME); the rest
;;;; is read off the trees and the image. docs/sbcl-dependence.md is its rendering.
(:sbcl-version "2.6.9"
 :platforms ("arm64 macOS" "x86-64 Linux")
 :platform-notes
 ("**The float-mode switch.** `sb-int:with-float-traps-masked` sets the floating-point modes on entry and restores them on exit. On x86-64 that is a call of `sb-vm::%floating-point-modes-setter` (two foreign calls a masked operation, which internal record plan-0701 R3 takes out of XPath double arithmetic in range); on arm64 it compiles inline and the symbol does not exist. A file that read it as a literal did not load on arm64 (i389), so test/engine-gaps.lisp finds it by name, and its census entry is read under `:x86-64`."
  "**NEON byte scanning.** The `sb-simd` contrib is required on arm64 only, where the SBCL has it (MacPorts' 2.6.8 does not); src/dom/byte-scan.lisp reads its `sb-simd-neon` forms under `(:and :arm64 :cl-xml-vocabularies-simd)` and is the scalar loop elsewhere. An x86-64 image skips those entries; check them on arm64."
  "**The control stack.** The headroom check in src/dom/engine-scope.lisp reads the thread structure's stack bounds through `sb-vm` internals and asks `sb-impl:+internal-features+` which way the stack grows: facts of SBCL's runtime layout on each platform, the first thing to re-read after an upgrade if deep-path refusals change."
  "**Raw float bits and words.** `sb-kernel:double-float-high-bits` and its kin give IEEE 754 bits, the same on both platforms; `sb-kernel:%vector-raw-bits` reads machine words, 64-bit little-endian on both."
  "**Float digits.** internal record plan-0702 uses `sb-impl::flonum-to-digits`, the printer's shortest-digits algorithm: a change in how SBCL prints floats moves the engine's float output with it.")
 :moves
 (("SB-IMPL" "*DEFAULT-EXTERNAL-FORMAT*" "SB-EXT")
  ("SB-IMPL" "COMMA-EXPR" "SB-INT")
  ("SB-IMPL" "DO-CLOSURE-VALUES" "SB-KERNEL")
  ("SB-IMPL" "GET-EXTERNAL-FORMAT" "SB-INT")
  ("SB-VM" "CURRENT-SP" "SB-KERNEL")
  ("SB-IMPL" "+INTERNAL-FEATURES+" "SB-IMPL")
  ("SB-KERNEL" "DD-CONSTRUCTORS" "SB-KERNEL")
  ("SB-KERNEL" "DEFSTRUCT-SLOT-DESCRIPTION" "SB-KERNEL")
  ("SB-KERNEL" "DSD-NAME" "SB-KERNEL")
  ("SB-KERNEL" "STRUCTURE-INSTANCE-ACCESSOR-P" "SB-KERNEL"))
 :entries
 ((:package "SB-ALIEN"
   :name "ALIEN-FUNCALL"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:function)
   :sites ("test/gate-results-tests.lisp (defparameter +lose+)" "tools/verify-everything.lisp (defun %clone-tree)" "tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "Calling a C function (perf counters; the planted fatal `lose' in gate-results-tests)."
   :alternative "cffi:foreign-funcall")
  (:package "SB-ALIEN"
   :name "ALIEN-SAP"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:function)
   :sites ("tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "The address of an alien value, for a system-area-pointer read."
   :alternative "cffi:mem-aptr")
  (:package "SB-ALIEN"
   :name "C-STRING"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds common-lisp:nil
   :sites ("test/gate-results-tests.lisp (defparameter +lose+)" "tools/verify-everything.lisp (defun %clone-tree)")
   :purpose "The alien type of a C string argument."
   :alternative "cffi :string")
  (:package "SB-ALIEN"
   :name "DEFINE-ALIEN-ROUTINE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:macro)
   :sites ("tools/perf-ratchet.lisp (sb-alien:define-alien-routine)")
   :purpose "Declaring a C routine (macOS process accounting in perf-ratchet)."
   :alternative "cffi:defcfun")
  (:package "SB-ALIEN"
   :name "DEREF"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:function)
   :sites ("tools/perf-ratchet.lisp (defun %instructions-retired)")
   :purpose "Reading an element of an alien array."
   :alternative "cffi:mem-aref")
  (:package "SB-ALIEN"
   :name "EXTERN-ALIEN"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:macro)
   :sites ("test/gate-results-tests.lisp (defparameter +lose+)" "tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "A C symbol as an alien value."
   :alternative "cffi:foreign-symbol-pointer")
  (:package "SB-ALIEN"
   :name "FREE-ALIEN"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:function)
   :sites ("tools/perf-ratchet.lisp (defun %instructions-retired)")
   :purpose "Freeing alien memory."
   :alternative "cffi:foreign-free")
  (:package "SB-ALIEN"
   :name "INT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds common-lisp:nil
   :sites ("tools/perf-ratchet.lisp (sb-alien:define-alien-routine)" "tools/verify-everything.lisp (defun %clone-tree)" "tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "The alien type int."
   :alternative "cffi :int")
  (:package "SB-ALIEN"
   :name "MAKE-ALIEN"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:macro)
   :sites ("tools/perf-ratchet.lisp (defun %instructions-retired)")
   :purpose "Allocating alien memory."
   :alternative "cffi:foreign-alloc")
  (:package "SB-ALIEN"
   :name "SAP-ALIEN"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:macro)
   :sites ("tools/verify-everything.lisp (defun %clone-tree)")
   :purpose "An alien view of a system-area pointer."
   :alternative "cffi pointers")
  (:package "SB-ALIEN"
   :name "UNSIGNED"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds common-lisp:nil
   :sites ("test/gate-results-tests.lisp (defun sigchld-cells)" "tools/perf-ratchet.lisp (defun %instructions-retired)" "tools/perf-ratchet.lisp (sb-alien:define-alien-routine)" "tools/verify-everything.lisp (defun %clone-tree)" "tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "The alien type of unsigned integers of a width."
   :alternative "cffi :uint8 … :uint64")
  (:package "SB-ALIEN"
   :name "VOID"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds common-lisp:nil
   :sites ("test/gate-results-tests.lisp (defparameter +lose+)")
   :purpose "The alien void return type (in a child image's form)."
   :alternative "cffi :void")
  (:package "SB-ALIEN"
   :name "WITH-ALIEN"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-ALIEN"
   :kinds (:macro)
   :sites ("tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "A stack-allocated alien buffer."
   :alternative "cffi:with-foreign-object")
  (:package "SB-BSD-SOCKETS"
   :name "CONNECTION-REFUSED-ERROR"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:class)
   :sites ("test/live-includes-tests.lisp (defun connect-local)")
   :purpose "A test client asking again while its server starts."
   :alternative "usocket:connection-refused-error")
  (:package "SB-BSD-SOCKETS"
   :name "INET-SOCKET"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:class)
   :sites ("test/live-includes-tests.lisp (defun connect-local)" "tools/stream-serve.lisp (defun serve)")
   :purpose "A TCP socket class."
   :alternative "usocket")
  (:package "SB-BSD-SOCKETS"
   :name "LOCAL-SOCKET"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:class)
   :sites ("tools/engine-host-mcp.lisp (defun forward)" "tools/play-server.lisp (defun client-main)" "tools/play-server.lisp (defun serve)")
   :purpose "A Unix-domain socket class."
   :alternative "usocket (no local sockets) / iolib")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-ACCEPT"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/play-server.lisp (defun serve)" "tools/stream-serve.lisp (defun serve)")
   :purpose "Accepting a connection."
   :alternative "usocket:socket-accept")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-BIND"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/play-server.lisp (defun serve)" "tools/stream-serve.lisp (defun serve)")
   :purpose "Binding a socket."
   :alternative "usocket:socket-listen")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-CLOSE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("test/live-includes-tests.lisp (defun connect-local)" "test/live-includes-tests.lisp (defun read-ids)" "tools/engine-host-mcp.lisp (defun forward)" "tools/play-server.lisp (defun handle)" "tools/play-server.lisp (defun serve)" "tools/stream-serve.lisp (defun %serve-client)" "tools/stream-serve.lisp (defun stop)")
   :purpose "Closing a socket."
   :alternative "usocket:socket-close")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-CONNECT"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("test/live-includes-tests.lisp (defun connect-local)" "tools/engine-host-mcp.lisp (defun forward)" "tools/play-server.lisp (defun client-main)")
   :purpose "Connecting a socket."
   :alternative "usocket:socket-connect")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-FILE-DESCRIPTOR"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/play-server.lisp (defun serve)")
   :purpose "A socket's descriptor, to wait on it."
   :alternative "none portable")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-LISTEN"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/play-server.lisp (defun serve)" "tools/stream-serve.lisp (defun serve)")
   :purpose "Listening on a socket."
   :alternative "usocket:socket-listen")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-MAKE-STREAM"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("test/live-includes-tests.lisp (defun read-ids)" "tools/engine-host-mcp.lisp (defun forward)" "tools/play-server.lisp (defun socket-stream)" "tools/stream-serve.lisp (defun %serve-client)")
   :purpose "A Lisp stream over a socket."
   :alternative "usocket:socket-stream")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-NAME"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/stream-serve.lisp (defun serve)")
   :purpose "The port a socket was bound to."
   :alternative "usocket:get-local-port")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKET-SHUTDOWN"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/engine-host-mcp.lisp (defun forward)" "tools/play-server.lisp (defun client-main)")
   :purpose "Half-closing a socket."
   :alternative "usocket:socket-shutdown")
  (:package "SB-BSD-SOCKETS"
   :name "SOCKOPT-REUSE-ADDRESS"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-BSD-SOCKETS"
   :kinds (:function)
   :sites ("tools/stream-serve.lisp (defun serve)")
   :purpose "SO_REUSEADDR on a listening socket."
   :alternative "usocket :reuse-address")
  (:package "SB-C"
   :name "MAP-PACKED-XREF-DATA"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-C"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %xref-callees)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "Reading a compiled function's packed cross-reference data for the code graph's callees."
   :alternative "sb-introspect:find-function-callees (coarser)")
  (:package "SB-CONCURRENCY"
   :name "MAKE-MAILBOX"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-CONCURRENCY"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun open-stream-document)")
   :purpose "A thread-safe mailbox."
   :alternative "lparallel.queue")
  (:package "SB-CONCURRENCY"
   :name "RECEIVE-MESSAGE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-CONCURRENCY"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun %ss-refill)")
   :purpose "Taking from a mailbox."
   :alternative "lparallel.queue:pop-queue")
  (:package "SB-CONCURRENCY"
   :name "SEND-MESSAGE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-CONCURRENCY"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun %sp-flush)" "src/dom/stream-source.lisp (defun %stream-producer-main)")
   :purpose "Posting to a mailbox."
   :alternative "lparallel.queue:push-queue")
  (:package "SB-COVER"
   :name "MERGE-COVERAGE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-COVER"
   :kinds (:function)
   :sites ("tools/coverage-index.lisp (defun run-gate-with-attribution)" "tools/coverage-index.lisp (defun self-test)")
   :purpose "Merging coverage saved by several images."
   :alternative "none portable")
  (:package "SB-COVER"
   :name "RESET-COVERAGE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-COVER"
   :kinds (:function)
   :sites ("tools/coverage-index.lisp (defun attributing-wrapper)" "tools/coverage-index.lisp (defun run-gate-with-attribution)" "tools/coverage-index.lisp (defun self-test)" "tools/crap.lisp (defun collect-coverage)")
   :purpose "Clearing coverage before a measured run."
   :alternative "none portable")
  (:package "SB-COVER"
   :name "RESTORE-COVERAGE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-COVER"
   :kinds (:function)
   :sites ("tools/coverage-index.lisp (defun run-gate-with-attribution)" "tools/coverage-index.lisp (defun self-test)")
   :purpose "Reading saved coverage back."
   :alternative "none portable")
  (:package "SB-COVER"
   :name "SAVE-COVERAGE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-COVER"
   :kinds (:function)
   :sites ("tools/coverage-index.lisp (defun attributing-wrapper)" "tools/coverage-index.lisp (defun run-gate-with-attribution)" "tools/coverage-index.lisp (defun self-test)" "tools/crap.lisp (defun collect-coverage)")
   :purpose "Saving coverage for the CRAP metric."
   :alternative "none portable")
  (:package "SB-COVER"
   :name "STORE-COVERAGE-DATA"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-C"
   :kinds common-lisp:nil
   :sites ("tools/coverage-index.lisp (defun self-test)" "tools/crap.lisp (defmethod asdf:perform)")
   :purpose "The optimize quality that instruments compiled code for coverage."
   :alternative "none portable")
  (:package "SB-DEBUG"
   :name "PRINT-BACKTRACE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-DEBUG"
   :kinds (:function)
   :sites ("tools/play-server.lisp (defun run-request)")
   :purpose "A backtrace in a tool's error report."
   :alternative "trivial-backtrace / uiop:print-backtrace")
  (:package "SB-DI"
   :name "DEBUG-FUN-NAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-DI"
   :kinds (:function)
   :sites ("src/fn/runtime.lisp (defun nearest-fn-name)")
   :purpose "The name of a frame's function, for the nearest engine function in a runtime error."
   :alternative "none portable")
  (:package "SB-DI"
   :name "FRAME-DEBUG-FUN"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-DI"
   :kinds (:function)
   :sites ("src/fn/runtime.lisp (defun nearest-fn-name)")
   :purpose "A stack frame's debug function (as above)."
   :alternative "none portable")
  (:package "SB-DI"
   :name "FRAME-DOWN"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-DI"
   :kinds (:function)
   :sites ("src/fn/runtime.lisp (defun nearest-fn-name)")
   :purpose "Walking down the stack (as above)."
   :alternative "none portable")
  (:package "SB-DI"
   :name "TOP-FRAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-DI"
   :kinds (:function)
   :sites ("src/fn/runtime.lisp (defun nearest-fn-name)")
   :purpose "The innermost frame (as above)."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "*AFTER-GC-HOOKS*"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:variable)
   :sites ("src/dom/engine-scope.lisp (pushnew host-guard-after-gc)" "test/xqueryx-tests.lisp (defun test-plan-0506-host-guard)" "test/xqueryx-tests.lisp (defun test-plan-0525-host-line)")
   :purpose "Hooks run after a collection: the host guard's collection counter and peak samplers."
   :alternative "trivial-garbage (finalizers only); none equal")
  (:package "SB-EXT"
   :name "*DEFAULT-EXTERNAL-FORMAT*"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:variable)
   :sites ("tools/xslt-cli.lisp (defun toplevel)")
   :purpose "The default external format of the xslt command line (UTF-8)."
   :alternative "none portable (pass :external-format to each open)")
  (:package "SB-EXT"
   :name "*GC-REAL-TIME*"
   :tier :extension
   :written (:lookup)
   :status :external
   :home "SB-EXT"
   :kinds (:variable)
   :sites ("test/xqueryx-tests.lisp (defun gc-nanoseconds)")
   :optional "GC-NANOSECONDS falls back to *GC-RUN-TIME*"
   :purpose "Wall time spent in collection, for GC-NANOSECONDS (found by name)."
   :alternative "SB-EXT:*GC-RUN-TIME*, the fallback beside it")
  (:package "SB-EXT"
   :name "*GC-RUN-TIME*"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:variable)
   :sites ("test/xqueryx-tests.lisp (defun gc-nanoseconds)" "tools/perf-ratchet.lisp (defun %instructions)" "tools/perf-ratchet.lisp (defun %ms)")
   :purpose "Run time spent in collection, for the perf and peak reports."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "*POSIX-ARGV*"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:variable)
   :sites ("tools/check-context-citations.lisp (defun main)" "tools/engine-host-mcp.lisp (defparameter *socket*)" "tools/gate-ledger.lisp (let)" "tools/host-gaps.lisp (let)" "tools/play-server.lisp (let)" "tools/port-citations.lisp (defun main)" "tools/readme-performance.lisp (when)" "tools/xslt-cli.lisp (defun toplevel)")
   :purpose "The command line of command-line tools."
   :alternative "uiop:raw-command-line-arguments")
  (:package "SB-EXT"
   :name "*RUNTIME-PATHNAME*"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:variable)
   :sites ("test/discipline-guards.lisp (defun %cold-sbcl)" "test/gate-results-tests.lisp (defun child-scratch-cells)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/source-parse-tests.lisp (defun call-with-planted-repository)" "test/xqueryx-tests.lisp (defun test-plan-0689-vocabulary-load-order)" "tools/cold-compile-guard.lisp (defun run-child)" "tools/cold-compile-guard.lisp (defun run-isolation)" "tools/dependents-smoke.lisp (defun run-dependent)" "tools/verify-everything.lisp (defun %child-command)")
   :purpose "The running SBCL's executable, to start a child image of the same SBCL."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "ADD-PACKAGE-LOCAL-NICKNAME"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/form-address-tests.lisp (defun e2e-cells)")
   :purpose "Adding a package-local nickname at run time."
   :alternative "uiop/trivial-package-local-nicknames")
  (:package "SB-EXT"
   :name "ALWAYS-BOUND"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds common-lisp:nil
   :sites ("src/dom/engine-scope.lisp (declaim)")
   :purpose "Declaring a special always bound (no unbound check on read)."
   :alternative "none (drop the declaration)")
  (:package "SB-EXT"
   :name "ATOMIC-DECF"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:macro)
   :sites ("src/dom/engine-scope.lisp (defun %host-guard-unregister)")
   :purpose "A lock-free counter decrement."
   :alternative "a mutex around DECF")
  (:package "SB-EXT"
   :name "ATOMIC-INCF"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:macro)
   :sites ("src/dom/engine-scope.lisp (defun %host-guard-register)" "src/sparql/builtins.lisp (defun next-bnode-label)" "src/sparql/parser/main.lisp (defun fresh-anonymous-bnode)")
   :purpose "A lock-free counter increment (blank-node counters, stats)."
   :alternative "a mutex around INCF")
  (:package "SB-EXT"
   :name "BYTES-CONSED-BETWEEN-GCS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun %host-tight-p)" "src/dom/engine-scope.lisp (defun host-hard-line)" "src/dom/engine-scope.lisp (defun host-refuse-line)" "test/xqueryx-tests.lisp (defun test-plan-0506-host-guard)" "tools/streaming-memory.lisp (defun %peak-during)")
   :purpose "The nursery size, set for measured runs."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "DEFINE-HASH-TABLE-TEST"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:macro)
   :sites ("src/map/functions.lisp (sb-ext:define-hash-table-test)" "src/records/records.lisp (sb-ext:define-hash-table-test)")
   :purpose "A custom hash-table test (value-keyed tables)."
   :alternative "genhash / an EQUAL key")
  (:package "SB-EXT"
   :name "DELETE-DIRECTORY"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("tools/verify-everything.lisp (defun call-with-process-temporary-directory)")
   :purpose "Deleting a scratch directory."
   :alternative "uiop:delete-directory-tree")
  (:package "SB-EXT"
   :name "DISABLE-DEBUGGER"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("tools/xslt-cli.lisp (defun toplevel)")
   :purpose "A command-line tool exits on an error instead of entering the debugger."
   :alternative "uiop's --non-interactive handling")
  (:package "SB-EXT"
   :name "DOUBLE-FLOAT-NEGATIVE-INFINITY"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:constant)
   :sites ("src/xslt/streamed.lisp (defun %stream-real)")
   :purpose "-INF as a double."
   :alternative "float-features:double-float-negative-infinity")
  (:package "SB-EXT"
   :name "DOUBLE-FLOAT-POSITIVE-INFINITY"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:constant)
   :sites ("src/xslt/builder.lisp (defun %json-write-atomic)" "src/xslt/streamed.lisp (defun %stream-real)")
   :purpose "+INF as a double."
   :alternative "float-features:double-float-positive-infinity")
  (:package "SB-EXT"
   :name "DYNAMIC-SPACE-SIZE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun %host-guard-admit)" "src/dom/engine-scope.lisp (defun %host-guard-refuse-largest)" "src/dom/engine-scope.lisp (defun host-refuse-line)" "test/xqueryx-tests.lisp (defun test-plan-0084-s7-generate-consumers)" "test/xqueryx-tests.lisp (defun test-plan-0506-host-guard)" "test/xslt30-driver.lisp (defun ensure-heap)" "tools/cold-compile-guard.lisp (defun run-child)" "tools/cold-compile-guard.lisp (defun run-isolation)" "tools/coverage-index.lisp (defun check-heap)" "tools/crap.lisp (defun check-heap)" "tools/emit-xslt30-corpus.lisp (defun emit)" "tools/perf-ratchet.lisp (defun run)" "tools/verify-everything.lisp (defun %child-command)" "tools/verify-everything.lisp (defun check-heap-for-qt3)" "tools/verify-everything.lisp (defun run-all)")
   :purpose "The heap's size, for the gate's heap refusal and peak reports."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "EXIT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function :class)
   :sites ("test/gate-results-tests.lisp (defparameter +exit-abort+)" "test/gate-results-tests.lisp (defun crash-cells)" "tools/check-context-citations.lisp (defun main)" "tools/coercion-kernel-check.lisp (defun report)" "tools/cold-compile-guard.lisp (defun child-form)" "tools/fn40-check.lisp (defun report)" "tools/gate-ledger.lisp (let)" "tools/map-order-check.lisp (defun report)" "tools/play-server.lisp (defun client-main)" "tools/read-check.lisp (defun main)" "tools/readme-performance.lisp (when)" "tools/sbcl-dependence.lisp (defun check)" "tools/xslt-cli.lisp (defun toplevel)")
   :purpose "Leaving the image with a status (command-line tools, child images)."
   :alternative "uiop:quit")
  (:package "SB-EXT"
   :name "FLOAT-INFINITY-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun double-bits)" "src/expath/binary.lisp (defun float-bits)" "src/fn/format-number.lisp (defun fn:|format-number|)" "src/fn/sequences.lisp (defun distinct-value-meeting-keys)" "src/typed-math/arithmetic.lisp (defmacro with-ieee-arithmetic)" "src/xsd/identity-constraints.lisp (defun ic-canonical-value)" "src/xslt/builder.lisp (defun %json-write-atomic)" "src/xslt/instructions.lisp (defun %place-marker-integer)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "tools/emit-qt3-cases.lisp (defun json-double)")
   :purpose "Telling INF from a finite double (XPath arithmetic, casts, formatting)."
   :alternative "float-features:float-infinity-p")
  (:package "SB-EXT"
   :name "FLOAT-NAN-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun double-bits)" "src/expath/binary.lisp (defun float-bits)" "src/fn/sequences.lisp (defun distinct-value-meeting-keys)" "src/typed-math/arithmetic.lisp (defmacro with-ieee-arithmetic)" "src/xsd/identity-constraints.lisp (defun ic-canonical-value)" "src/xslt/builder.lisp (defun %json-write-atomic)" "src/xslt/instructions.lisp (defun %place-marker-integer)" "src/xslt/streamed.lisp (defun %stream-real)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "tools/emit-qt3-cases.lisp (defun json-double)")
   :purpose "Telling NaN (XPath arithmetic, casts, comparisons)."
   :alternative "float-features:float-nan-p")
  (:package "SB-EXT"
   :name "GC"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun %host-guard-collect)" "test/discipline-guards.lisp (defun settle-heap)" "test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap82-retrieved-document-collectable)" "test/engine-gaps.lisp (defun test-xdm-map-cost)" "test/gate-results-tests.lisp (defun peak-cells)" "test/gate-results-tests.lisp (defun retained-cells)" "test/xqueryx-tests.lisp (defun b1-bytes-per-iteration)" "test/xqueryx-tests.lisp (defun el3-blit-retention)" "test/xqueryx-tests.lisp (defun g2-splice-held)" "test/xqueryx-tests.lisp (defun test-plan-0525-host-line)" "test/xqueryx-tests.lisp (defun test-plan-0527-guard-collection-off-the-deadline)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fa0-peak-suite)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g6-climbing)" "test/xqueryx-tests.lisp (defun test-xquery-reader-pg2-gc-honest-ratios)" "test/xqueryx-tests.lisp (defun test-xquery-reader-st1-fold-taps)" "test/xqueryx-tests.lisp (defun test-xquery-reader-tb2-format-number-markers)" "test/xqueryx-tests.lisp (defun test-xquery-reader-xt3-bounded-validation)" "test/xslt30-driver.lisp (defun %run-test-case-body)" "tools/canonical-piece-matrix.lisp (defun %cl-job)" "tools/cold-compile-guard.lisp (defun child-form)" "tools/perf-ratchet.lisp (defun %instructions)" "tools/perf-ratchet.lisp (defun %ms)" "tools/regex-neighbour-compare.lisp (defun bench)" "tools/streaming-memory.lisp (defun %peak-during)" "tools/unicode-tier2.lisp (defun xslt-failures)" "tools/verify-everything.lisp (defun note-suite-retained)" "tools/verify-everything.lisp (defun run-all)" "tools/xt-speedo.lisp (defun run)")
   :purpose "A full collection before a measurement."
   :alternative "trivial-garbage:gc")
  (:package "SB-EXT"
   :name "GET-BYTES-CONSED"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun steady-state-bytes-consed)" "test/discipline-guards.lisp (defun test-guard-environment-sharing)" "test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-xdm-map-cost)" "test/harness.lisp (defun bytes-consed-exactly)" "test/xqueryx-tests.lisp (defun b1-bytes-per-iteration)" "test/xqueryx-tests.lisp (defun df5-annotation-bytes)" "test/xqueryx-tests.lisp (defun run-xqueryx-differential)" "test/xqueryx-tests.lisp (defun test-civil-timezone-review)" "test/xqueryx-tests.lisp (defun test-xquery-reader-gh2-tz-name-walk)" "test/xqueryx-tests.lisp (defun test-xquery-reader-pf4-validator-walk)" "test/xqueryx-tests.lisp (defun test-xquery-reader-tb1-group-copy)" "test/xqueryx-tests.lisp (defun test-xquery-reader-tb2-format-number-markers)" "tools/itunes-one-pass.lisp (defun run)" "tools/perf-ratchet.lisp (defun %instructions)" "tools/perf-ratchet.lisp (defun %ms)" "tools/regex-neighbour-compare.lisp (defun bench)" "tools/static-arg-probe.lisp (defmacro %measured)")
   :purpose "Bytes allocated, for the consing ceilings and perf pins."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "HASH-TABLE-SYNCHRONIZED-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun engine-scope-fresh-value)" "test/xqueryx-tests.lisp (defun test-civil-timezone-review)" "test/xqueryx-tests.lisp (defun test-plan-0507-evaluation-memo-race)" "test/xqueryx-tests.lisp (defun test-plan-0514-memo-census-blind-spots)")
   :purpose "Asking whether a shared table is synchronized."
   :alternative "none (a mutex)")
  (:package "SB-EXT"
   :name "HASH-TABLE-WEAKNESS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun engine-scope-fresh-value)")
   :purpose "Asking a table's weakness."
   :alternative "trivial-garbage:hash-table-weakness")
  (:package "SB-EXT"
   :name "MAKE-WEAK-POINTER"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/eval/environment.lisp (defun %interned-variables)" "src/eval/environment.lisp (defvar *interned-variables-last*)" "src/eval/eval.lisp (defun sequence-item-at)" "src/eval/eval.lisp (defvar *sequence-vector-last*)" "src/xinclude/lazy.lisp (defun evict)" "src/xslt/patterns.lisp (defun %value-indexed-match)" "test/engine-gaps.lisp (defun gap82-retrieve-and-register)" "test/engine-gaps.lisp (defun test-gap-transform-stage)" "test/xqueryx-tests.lisp (defun el3-blit-retention)" "test/xqueryx-tests.lisp (defun g2-splice-held)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g6-climbing)")
   :purpose "Weak references (caches that let documents be collected)."
   :alternative "trivial-garbage:make-weak-pointer")
  (:package "SB-EXT"
   :name "NATIVE-NAMESTRING"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "A path as the OS spells it."
   :alternative "uiop:native-namestring")
  (:package "SB-EXT"
   :name "OCTETS-TO-STRING"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/canonical-piece.lisp (defun %decode-utf8)" "src/dom/canonical-piece.lisp (defun canonical-piece-text)" "src/dom/dtd-model.lisp (defun %dtd-model-attdef)" "src/dom/dtd-model.lisp (defun %dtd-model-doctype-name)" "src/dom/dtd.lisp (defun %df-external-text)" "src/dom/dtd.lisp (defun %dtd-flatten)" "src/dom/navigator.lisp (defun run-string)" "src/dom/octet-sink.lisp (defun %o-attribute-value)" "src/dom/octet-sink.lisp (defun octet-sink-string)" "src/dom/piece-xml.lisp (defun %finish-octets)" "src/dom/piece-xml.lisp (defun %put-slice-mapped)" "src/dom/piece-xml.lisp (defun %put-slice-mapped-text)" "src/dom/piece-xml.lisp (defun %slice-string)" "src/dom/piece-xml.lisp (defun %uri-escape-octets)" "src/dom/piece-xml.lisp (defun piece-to-c14n-string)" "src/dom/piece-xml.lisp (defun piece-to-xml-string)" "src/dom/piece-xml.lisp (defun xml-attribute-value-text)" "src/dom/piece.lisp (defun pn-content)" "src/dom/scaffold.lisp (defun %attlist-name-list)" "src/dom/scaffold.lisp (defun %decl-text)" "src/dom/scaffold.lisp (defun %dtd-entity-decl)" "src/dom/scaffold.lisp (defun %dtd-source-string)" "src/dom/scaffold.lisp (defun %emit-start-event)" "src/dom/scaffold.lisp (defun %encoding-chunk-to-utf8)" "src/dom/scaffold.lisp (defun %entity-name-string)" "src/dom/scaffold.lisp (defun %event-name)" "src/dom/scaffold.lisp (defun %note-element-decl)" "src/dom/scaffold.lisp (defun %read-entity-external-id)" "src/dom/scaffold.lisp (defun %require-default-references)" "src/dom/scaffold.lisp (defun %require-non-ascii-name)" "src/dom/scaffold.lisp (defun %to-utf8)" "src/dom/scaffold.lisp (defun %utf16-text)" "src/dom/scaffold.lisp (defun %whitespace-ignorable-p)" "src/dom/scaffold.lisp (defun %xml-declaration-pseudo-attributes)" "src/dom/scaffold.lisp (defun require-declared-encoding)" "src/dom/scaffold.lisp (defun sd-string)" "src/dom/scaffold.lisp (defun transcode-declared-encoding)" "src/dom/stp-navigator.lisp (defun stp-to-c14n-string)" "src/dom/stream-source.lisp (defun %stn-text-string)" "src/fn/uri-schemes.lisp (defun %parse-xml-input-string)" "src/xpath-stream/xpath-stream.lisp (defun bytes->string)" "src/xslt/builder.lisp (defun %octets-to-utf8-string)" "test/code-dom-transform-tests.lisp (defun utf8)" "test/engine-gaps.lisp (defun test-gap-serialised-decode)" "test/engine-gaps.lisp (defun test-gap-serialize-stage)" "test/engine-gaps.lisp (defun test-gap153-disable-output-escaping)" "test/engine-gaps.lisp (defun test-plan-0746-defaults-written)" "test/engine-gaps.lisp (defun test-scaffold-slice-strings)" "test/iri/tests.lisp (defun percent-decode)" "test/scanner-source-driver.lisp (defun run-typed-invariant-check)" "test/xquery-tests.lisp (defun node->xml)" "test/xqueryx-tests.lisp (defun %sc-pipeline)" "test/xqueryx-tests.lisp (defun %svs-left)" "test/xqueryx-tests.lisp (defun l7-tee-outputs)" "test/xqueryx-tests.lisp (defun test-plan-0750-inherited-default)" "test/xqueryx-tests.lisp (defun test-x40a5b-canonical-xml)" "test/xqueryx-tests.lisp (defun test-x41e-namespace-uri-escaping)" "test/xqueryx-tests.lisp (defun test-xquery-reader-qs3-scaffold-sources)" "test/xsd/octet-settle-tests.lisp (defun octet-settle-ranges)" "tools/emit-xslt30-corpus.lisp (defun file-text)" "tools/export-manifest.lisp (defun header-layout-problem)" "tools/fn40-unicode-tables.lisp (defun whatwg-xml-entities)" "tools/read-check.lisp (defun utf-8-text)" "tools/reference.lisp (defun %percent-decode)" "tools/regex-backend-bench.lisp (defun bench-range-entry)" "tools/regex-backend-bench.lisp (defun bench-stream-long)" "tools/rev-uri.lisp (defun %blob-texts)" "tools/scaffold-differential.lisp (defun canonical-or-refused)" "tools/source-blit-guard.lisp (defun check-ranges)" "tools/spec-links.lisp (defun unpct)")
   :purpose "Decoding octets in an encoding (the XML readers, unparsed-text, archives)."
   :alternative "babel:octets-to-string (already a dependency; slower)")
  (:package "SB-EXT"
   :name "PACKAGE-LOCAL-NICKNAMES"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/docrecord/index.lisp (defun package-for)")
   :purpose "Reading a package's local nicknames."
   :alternative "trivial-package-local-nicknames")
  (:package "SB-EXT"
   :name "PACKAGE-LOCKED-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun %earmuffed-binders)")
   :purpose "Asking whether a package is locked before defining into it."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "POSIX-ENVIRON"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/fn/context.lisp (defun fn:|available-environment-variables|)" "tools/verify-everything.lisp (defun child-fasl-environment)")
   :purpose "The whole process environment."
   :alternative "none portable (osicat)")
  (:package "SB-EXT"
   :name "POSIX-GETENV"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("tools/corpus-cache.lisp (defun cache-root)" "tools/engine-host-mcp.lisp (defparameter *socket*)")
   :purpose "One environment variable."
   :alternative "uiop:getenv")
  (:package "SB-EXT"
   :name "PRIMITIVE-OBJECT-SIZE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/dom/piece.lisp (defun %storage-bytes)" "src/dom/piece.lisp (defun piece-document-bytes)" "test/engine-gaps.lisp (defun test-gap-transform-round-three)")
   :purpose "An object's size in bytes, for memory pins."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "PROCESS-ALIVE-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun %cold-sbcl)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/xqueryx-tests.lisp (defun test-plan-0689-vocabulary-load-order)" "tools/dependents-smoke.lisp (defun run-dependent)")
   :purpose "Whether a child process runs."
   :alternative "uiop:process-alive-p")
  (:package "SB-EXT"
   :name "PROCESS-CLOSE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("tools/dependents-smoke.lisp (defun run-dependent)" "tools/read-check.lisp (defun call-with-git-output)" "tools/verify-everything.lisp (defun run-suite-in-child-retrying)")
   :purpose "Releasing a child process."
   :alternative "uiop:close-streams")
  (:package "SB-EXT"
   :name "PROCESS-EXIT-CODE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun %cold-sbcl)" "test/gate-results-tests.lisp (defun live-pin-cells)" "tools/check-context-citations.lisp (defun git)" "tools/corpus-cache.lisp (defun %local-clone-with)" "tools/corpus-cache.lisp (defun %sh)" "tools/read-check.lisp (defun call-with-git-output)" "tools/spec-convert.lisp (defun fetch)" "tools/verify-everything.lisp (defun run-suite-in-child-retrying)")
   :purpose "A child's exit status."
   :alternative "uiop:wait-process")
  (:package "SB-EXT"
   :name "PROCESS-KILL"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun %cold-sbcl)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/xqueryx-tests.lisp (defun test-plan-0689-vocabulary-load-order)" "tools/dependents-smoke.lisp (defun run-dependent)")
   :purpose "Signalling a child."
   :alternative "uiop:terminate-process")
  (:package "SB-EXT"
   :name "PROCESS-OUTPUT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("tools/read-check.lisp (defun call-with-git-output)")
   :purpose "A child's output stream, read as it runs."
   :alternative "uiop:process-info-output")
  (:package "SB-EXT"
   :name "PROCESS-STATUS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function :type)
   :sites ("tools/verify-everything.lisp (defun run-suite-in-child-retrying)")
   :purpose "A child's state."
   :alternative "uiop:process-alive-p")
  (:package "SB-EXT"
   :name "PROCESS-WAIT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun %cold-sbcl)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/xqueryx-tests.lisp (defun test-plan-0689-vocabulary-load-order)" "tools/dependents-smoke.lisp (defun run-dependent)" "tools/read-check.lisp (defun call-with-git-output)")
   :purpose "Waiting for a child."
   :alternative "uiop:wait-process")
  (:package "SB-EXT"
   :name "RUN-PROGRAM"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun %cold-sbcl)" "test/gate-results-tests.lisp (defun child-scratch-cells)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/gate-results-tests.lisp (defun seed-launch-cells)" "test/xqueryx-tests.lisp (defun test-plan-0689-vocabulary-load-order)" "tools/check-context-citations.lisp (defun git)" "tools/corpus-cache.lisp (defun %local-clone-with)" "tools/corpus-cache.lisp (defun %sh)" "tools/dependents-smoke.lisp (defun run-dependent)" "tools/perf-ratchet.lisp (defun %other-sbcl-cpu-percent)" "tools/perf-ratchet.lisp (defun %sysctl-brand-string)" "tools/read-check.lisp (defun call-with-git-output)" "tools/spec-convert.lisp (defun fetch)" "tools/spec-convert.lisp (defun stale-retrieval)" "tools/verify-everything.lisp (defun run-suite-in-child-retrying)")
   :purpose "Starting a child process (child images, git, Saxon)."
   :alternative "uiop:launch-program / uiop:run-program")
  (:package "SB-EXT"
   :name "SEARCH-ROOTS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap82-retrieved-document-collectable)")
   :purpose "Finding what retains an object (leak pins)."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "SEED-RANDOM-STATE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun test-guard-date-capture-reader)" "test/discipline-guards.lisp (defun test-guard-xpath-lexer-port)" "test/engine-gaps.lisp (defun test-gap-confirmation-checks)" "test/engine-gaps.lisp (defun test-gap-heddle-delegation)" "test/engine-gaps.lisp (defun test-gap-serialize-stage)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "test/engine-gaps.lisp (defun test-scaffold-slice-strings)" "test/engine-gaps.lisp (defun test-xdm-map-semantics)" "test/xqueryx-tests.lisp (defun %b3-mismatches)" "test/xqueryx-tests.lisp (defun test-b3-reference-against-production)" "test/xqueryx-tests.lisp (defun test-plan-0223-output-version-source-flag)" "test/xqueryx-tests.lisp (defun test-xquery-reader-sx1-octet-scan)" "test/xsd/octet-settle-tests.lisp (defun octet-settle-instance)" "tools/fuzz.lisp (defun generate)" "tools/mutation-differential.lisp (defun random-script)" "tools/numeric-fast-path-guard.lisp (defun run)" "tools/partial-rejudge-differential.lisp (defun %one-instance)" "tools/regex-neighbour-compare.lisp (defun differential)")
   :purpose "A reproducible random state (fuzzers, fn:random-number-generator)."
   :alternative "none portable (a seeded PRNG of one's own)")
  (:package "SB-EXT"
   :name "STRING-TO-OCTETS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/code-dom/projection.lisp (defun projection-octets)" "src/dom/canonical-piece.lisp (defun %octets)" "src/dom/canonical.lisp (defun %c14n-put)" "src/dom/dtd-validate.lisp (defun %dtd-standalone-findings)" "src/dom/dtd.lisp (defun %dtd-flatten)" "src/dom/octet-sink.lisp (defun %o-attribute-value)" "src/dom/piece-xml.lisp (defun %attribute-octets)" "src/dom/piece-xml.lisp (defun %element-name-octets)" "src/dom/piece-xml.lisp (defun %emit-binding)" "src/dom/piece-xml.lisp (defun %encoding-repertoire)" "src/dom/piece-xml.lisp (defun %finish-octets)" "src/dom/piece-xml.lisp (defun %map-lead-bytes)" "src/dom/piece-xml.lisp (defun %put-utf8)" "src/dom/piece-xml.lisp (defun %qname-octets)" "src/dom/piece-xml.lisp (defun %uri-escape-octets)" "src/dom/piece.lisp (defun pd-append-fresh)" "src/dom/scaffold.lisp (defmacro with-dtd-cursor)" "src/dom/scaffold.lisp (defun %as-utf8-document)" "src/dom/scaffold.lisp (defun %char-ref-octets)" "src/dom/scaffold.lisp (defun %encoding-chunk-to-utf8)" "src/dom/scaffold.lisp (defun %markup-at)" "src/dom/scaffold.lisp (defun %to-utf8)" "src/dom/scaffold.lisp (defun require-declared-encoding)" "src/dom/scaffold.lisp (defun scaffold-scan)" "src/dom/scaffold.lisp (defun scaffold-with-attribute-values)" "src/dom/scaffold.lisp (defun string-document-octets)" "src/dom/undeclared-entities.lisp (defparameter +public-dtd-entity-replacements+)" "src/fn/fn40-uri.lisp (defun %uri-escaped-octets)" "src/fn/string.lisp (defun fn:|encode-for-uri|)" "src/fn/string.lisp (defun fn:|escape-html-uri|)" "src/fn/string.lisp (defun fn:|iri-to-uri|)" "src/fn/text-fragments.lisp (defun %rfc5147-check)" "src/fn/uri-schemes.lisp (defun %fragment-prolog-end)" "src/fn/uri-schemes.lisp (defun %parse-xml-fragment-document)" "src/spec-cohesion/ontology.lisp (defun escape-uri-fragment)" "src/spec-cohesion/ontology.lisp (defun stable-label-digest)" "src/xsd/lexical-classifier.lisp (defun lexical-type-of-string)" "test/canonical-piece-tests.lisp (defun %cpt-layout)" "test/canonical-piece-tests.lisp (defun %cpt-str)" "test/code-dom-lossless-tests.lisp (defun check-file)" "test/discipline-guards.lisp (defun test-guard-date-capture-reader)" "test/discipline-guards.lisp (defun test-guard-lexer-door)" "test/discipline-guards.lisp (defun test-guard-range-and-stepper)" "test/discipline-guards.lisp (defun test-guard-reject-machine)" "test/discipline-guards.lisp (defun test-guard-shared-regex-thread-safety)" "test/discipline-guards.lisp (defun test-guard-thompson-zero-alloc)" "test/docx-splice-tests.lisp (defun %docx-part-line-end-cells)" "test/docx-splice-tests.lisp (defun %docx-splice-paragraph)" "test/engine-gaps.lisp (defun test-gap-parse-round-two)" "test/engine-gaps.lisp (defun test-gap-serialised-decode)" "test/engine-gaps.lisp (defun test-gap-serialize-stage)" "test/engine-gaps.lisp (defun test-gap-unparsed-text-path)" "test/engine-gaps.lisp (defun test-gap158-utf16-names-unparseable-doc)" "test/engine-gaps.lisp (defun test-scaffold-slice-strings)" "test/foreign-doors.lisp (defun build)" "test/navigator-name-symbols.lisp (defun octets)" "test/xqueryx-tests.lisp (defun %g1-document-octets)" "test/xqueryx-tests.lisp (defun %p48u-copy)" "test/xqueryx-tests.lisp (defun fp-dtd-document)" "test/xqueryx-tests.lisp (defun k-readings)" "test/xqueryx-tests.lisp (defun s1-validate)" "test/xqueryx-tests.lisp (defun sm1-drive)" "test/xqueryx-tests.lisp (defun sm3-events-of)" "test/xqueryx-tests.lisp (defun sw1-drive)" "test/xqueryx-tests.lisp (defun sw3-copy)" "test/xqueryx-tests.lisp (defun test-k-identity-constraints-over-events)" "test/xqueryx-tests.lisp (defun test-p199-string-door-line-ends)" "test/xqueryx-tests.lisp (defun test-p300-string-doors)" "test/xqueryx-tests.lisp (defun test-p318-string-doors)" "test/xqueryx-tests.lisp (defun test-p326-small-doors)" "test/xqueryx-tests.lisp (defun test-p337-small-doors-2)" "test/xqueryx-tests.lisp (defun test-plan-0044-q2-codes-after-bytes-left)" "test/xqueryx-tests.lisp (defun test-plan-0044-s4-dtd-dual-run-raises)" "test/xqueryx-tests.lisp (defun test-plan-0048-unit-sink-kinds)" "test/xqueryx-tests.lisp (defun test-plan-0231-output-version-followups)" "test/xqueryx-tests.lisp (defun test-plan-0307-jnode-parent-drivers)" "test/xqueryx-tests.lisp (defun test-sd-d2-dtd-validating-tap)" "test/xqueryx-tests.lisp (defun test-sd2a-validation-sees-stripped-space)" "test/xqueryx-tests.lisp (defun test-sd2c-a-stream-prepares-once)" "test/xqueryx-tests.lisp (defun test-x11-xml-1.1-reader)" "test/xqueryx-tests.lisp (defun test-x12-declaration-grammar)" "test/xqueryx-tests.lisp (defun test-x12-reader-residue)" "test/xqueryx-tests.lisp (defun test-x46-xml-declaration-one-reader)" "test/xqueryx-tests.lisp (defun test-xquery-reader-cll2-emitter-encoding)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g1-bounded-input)" "test/xqueryx-tests.lisp (defun test-xquery-reader-plan-0067-s3-header-layout)" "test/xqueryx-tests.lisp (defun test-xquery-reader-sm1-stripped-fold-tap)" "test/xqueryx-tests.lisp (defun test-xquery-reader-sw3-held-sink)" "test/xqueryx-tests.lisp (defun test-xquery-reader-w1-published-conditions)" "test/xqueryx-tests.lisp (defun w1-copy)" "test/xsd/lexical-classifier-tests.lisp (defun lex-ref)" "test/xsd/lexical-classifier-tests.lisp (defun test-lexical-differential)" "test/xsd/lexical-classifier-tests.lisp (defun test-lexical-prior)" "test/xslt30-driver.lisp (defun expected-xml-version)" "tools/canonical-piece-matrix.lisp (defun %cl-job)" "tools/dtd-stream-differential.lisp (defun %cells)" "tools/dtd-stream-differential.lisp (defun %control)" "tools/emit-xslt30-corpus.lisp (defun file-text)" "tools/investigation-check.lisp (defun self-test)" "tools/lexer-bench.lisp (defun lex-thompson-token-range)" "tools/mutation-differential.lisp (defun stp-parse)" "tools/navigator-conformance.lisp (defun route-stp)" "tools/outcome-graph.lisp (defun encode-for-uri)" "tools/partial-rejudge-differential.lisp (defun %document)" "tools/perf-ratchet.lisp (defun %scan-document-tags)" "tools/piece-differential.lisp (defun canonical)" "tools/piece-differential.lisp (defun check-namespace-order)" "tools/pul-wire.lisp (defun tree-digest)" "tools/read-check.lisp (defun staged-files)" "tools/regex-backend-bench.lisp (defun bench-range-entry)" "tools/regex-backend-bench.lisp (defun bench-stream-long)" "tools/reject-machine-converse.lisp (defun check)" "tools/rev-uri.lisp (defmethod cl-xml-vocabularies/fn:handle-resource)" "tools/saxon-differential.lisp (defun canonical)" "tools/saxon-real-workload.lisp (defun canonical)" "tools/scaffold-differential.lisp (defun canonical-or-refused)" "tools/scaffold-differential.lisp (defun oracle-octets)" "tools/schema-compiled-differential.lisp (defun control)" "tools/spec-links.lisp (defun pct)" "tools/spec-links.lisp (defun quote-hash)" "tools/streamed-validation-cost.lisp (defun %octets)" "tools/typed-delivery-differential.lisp (defun bytes-differential)" "tools/typed-delivery-differential.lisp (defun classifier-accepts-p)" "tools/xt-speedo.lisp (defun assert-holds-p)")
   :purpose "Encoding a string (serialisers, digests, archives)."
   :alternative "babel:string-to-octets (already a dependency; slower)")
  (:package "SB-EXT"
   :name "SYMBOL-GLOBAL-VALUE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0442-external-entity-door)" "test/xqueryx-tests.lisp (defun test-plan-0453-external-entity-leftovers)" "test/xqueryx-tests.lisp (defun test-plan-0460-unbased-system-id-and-collection-refusal)" "test/xqueryx-tests.lisp (defun test-svs3-validation-hold-policy)" "tools/engine-host-isolation.lisp (defun cell)" "tools/engine-host-isolation.lisp (defun run-pin)")
   :purpose "A special's global value regardless of bindings in this thread."
   :alternative "none portable")
  (:package "SB-EXT"
   :name "TIMEOUT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:class)
   :sites ("test/complement-pass.lisp (defun run-complement)" "test/engine-gaps.lisp (defun test-gap-heddle-delegation)" "test/engine-gaps.lisp (defun test-json-to-xml-text-mapping)" "test/engine-gaps.lisp (defun test-schema-element-declaration-conditions)" "test/engine-gaps.lisp (defun test-xdm-map-cost)" "test/engine-gaps.lisp (defun test-xquery-constructor-boundary)" "test/engine-gaps.lisp (defun test-xquery-constructors-own-tree)" "test/engine-gaps.lisp (defun test-xquery-direct-constructor-namespaces)" "test/engine-gaps.lisp (defun test-xquery-load-module)" "test/engine-gaps.lisp (defun test-xquery-namespaces-and-context-item)" "test/engine-gaps.lisp (defun test-xquery-schema-import-defaults)" "test/engine-gaps.lisp (defun test-xquery-validate)" "test/engine-gaps.lisp (defun test-xquery-windows-and-grouping)" "test/gate-40.lisp (defun qt4-set-outcome)" "test/gate-40.lisp (defun xslt40-set-outcome)" "test/xqueryx-tests.lisp (defun cq5-bounded-value)" "test/xqueryx-tests.lisp (defun fl-bounded-cell-matches-p)" "test/xqueryx-tests.lisp (defun test-recursive-named-record-types)" "test/xslt30-driver.lisp (defun %run-test-case-body)" "tools/emit-xslt30-corpus.lisp (defun run-case)" "tools/engine-host.lisp (defun xml-query)" "tools/regex-neighbour-compare.lisp (defun judged)" "tools/rust-stylesheet-census.lisp (defun census-stylesheet)" "tools/rust-stylesheet-ratchet.lisp (defun emit)" "tools/rust-stylesheet-ratchet.lisp (defun engine-answer)" "tools/schema-compiled-differential.lisp (defun run-diff)" "tools/xt-speedo.lisp (defun run)")
   :purpose "The condition WITH-TIMEOUT signals."
   :alternative "bordeaux-threads:timeout")
  (:package "SB-EXT"
   :name "VALID-TYPE-SPECIFIER-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("tools/sbcl-dependence.lisp (defun symbol-kinds)")
   :purpose "Whether a symbol names a type, for the census's kinds (tools/sbcl-dependence.lisp)."
   :alternative "none portable (IGNORE-ERRORS around TYPEP)")
  (:package "SB-EXT"
   :name "WEAK-POINTER-VALUE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:function)
   :sites ("src/eval/environment.lisp (defun %interned-variables)" "src/eval/eval.lisp (defun sequence-item-at)" "src/xinclude/lazy.lisp (defun reach)" "src/xslt/patterns.lisp (defun %value-indexed-match)" "test/engine-gaps.lisp (defun test-gap82-retrieved-document-collectable)" "test/xqueryx-tests.lisp (defun el3-blit-retention)" "test/xqueryx-tests.lisp (defun g2-splice-held)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g6-climbing)")
   :purpose "Reading a weak reference."
   :alternative "trivial-garbage:weak-pointer-value")
  (:package "SB-EXT"
   :name "WITH-LOCKED-HASH-TABLE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:macro)
   :sites ("src/dom/fxml-navigator.lisp (defmethod tree-creation-order)" "src/sparql/builtins.lisp (defun named-bnode)")
   :purpose "Holding a table's lock over several operations."
   :alternative "a mutex")
  (:package "SB-EXT"
   :name "WITH-TIMEOUT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:macro)
   :sites ("test/complement-pass.lisp (defun run-complement)" "test/engine-gaps.lisp (defun test-gap-heddle-delegation)" "test/engine-gaps.lisp (defun test-json-to-xml-text-mapping)" "test/engine-gaps.lisp (defun test-schema-element-declaration-conditions)" "test/engine-gaps.lisp (defun test-xdm-map-cost)" "test/engine-gaps.lisp (defun test-xquery-constructor-boundary)" "test/engine-gaps.lisp (defun test-xquery-constructors-own-tree)" "test/engine-gaps.lisp (defun test-xquery-direct-constructor-namespaces)" "test/engine-gaps.lisp (defun test-xquery-load-module)" "test/engine-gaps.lisp (defun test-xquery-namespaces-and-context-item)" "test/engine-gaps.lisp (defun test-xquery-schema-import-defaults)" "test/engine-gaps.lisp (defun test-xquery-validate)" "test/engine-gaps.lisp (defun test-xquery-windows-and-grouping)" "test/gate-40.lisp (defun qt4-set-outcome)" "test/gate-40.lisp (defun xslt40-set-outcome)" "test/xqueryx-tests.lisp (defun cq5-bounded-value)" "test/xqueryx-tests.lisp (defun fl-bounded-cell-matches-p)" "test/xqueryx-tests.lisp (defun test-recursive-named-record-types)" "test/xslt30-driver.lisp (defun %run-test-case-body)" "tools/emit-xslt30-corpus.lisp (defun run-case)" "tools/engine-host.lisp (defun xml-query)" "tools/regex-neighbour-compare.lisp (defun judged)" "tools/rust-stylesheet-census.lisp (defun census-stylesheet)" "tools/rust-stylesheet-ratchet.lisp (defun emit)" "tools/rust-stylesheet-ratchet.lisp (defun engine-answer)" "tools/schema-compiled-differential.lisp (defun run-diff)" "tools/xt-speedo.lisp (defun run)")
   :purpose "Bounding a case's time (the conformance drivers)."
   :alternative "bordeaux-threads:with-timeout")
  (:package "SB-EXT"
   :name "WITHOUT-PACKAGE-LOCKS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-EXT"
   :kinds (:macro)
   :sites ("test/engine-gaps.lisp (defun %p656-counting)" "test/engine-gaps.lisp (defun %p704-calls)" "test/engine-gaps.lisp (defun test-gap-confirmation-checks)" "test/engine-gaps.lisp (defun test-gap-parse-round-two)" "test/engine-gaps.lisp (defun test-gap-parse-stage)" "test/engine-gaps.lisp (defun test-gap-pay-only-when-used)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "test/engine-gaps.lisp (defun test-gap-transform-round-four)" "test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap-transform-round-two)" "test/engine-gaps.lisp (defun test-gap-transform-stage)" "test/engine-gaps.lisp (defun test-gap-xpath-ir-closures)" "test/foreign-doors.lisp (defun call-counting-interns)" "test/foreign-doors.lisp (defun call-recording-held)" "test/gate-results-tests.lisp (defun seed-launch-cells)" "test/navigator-name-symbols.lisp (defun call-counting-interns)" "test/navigator-name-symbols.lisp (defun call-with-liar)")
   :purpose "Redefining in a locked package (tests' encapsulation, an instrument's patch)."
   :alternative "none (avoid the redefinition)")
  (:package "SB-GRAY"
   :name "FUNDAMENTAL-BINARY-OUTPUT-STREAM"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:class)
   :sites ("test/xqueryx-tests.lisp (defclass %svs-octet-out)" "tools/dtd-stream-differential.lisp (defclass %octets-out)")
   :purpose "A Gray binary output stream class (serialisation to octets)."
   :alternative "trivial-gray-streams")
  (:package "SB-GRAY"
   :name "FUNDAMENTAL-CHARACTER-INPUT-STREAM"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:class)
   :sites ("src/dom/navigator.lisp (defclass text-run-stream)")
   :purpose "A Gray character input stream class."
   :alternative "trivial-gray-streams")
  (:package "SB-GRAY"
   :name "FUNDAMENTAL-CHARACTER-OUTPUT-STREAM"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:class)
   :sites ("test/xqueryx-tests.lisp (defclass x50a-exhausting-stream)")
   :purpose "A Gray character output stream class."
   :alternative "trivial-gray-streams")
  (:package "SB-GRAY"
   :name "STREAM-READ-CHAR"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:function)
   :sites ("src/dom/navigator.lisp (defmethod sb-gray:stream-read-char)")
   :purpose "Its read-char method."
   :alternative "trivial-gray-streams")
  (:package "SB-GRAY"
   :name "STREAM-WRITE-BYTE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defmethod sb-gray:stream-write-byte)" "tools/dtd-stream-differential.lisp (defmethod sb-gray:stream-write-byte)")
   :purpose "Its write-byte method."
   :alternative "trivial-gray-streams")
  (:package "SB-GRAY"
   :name "STREAM-WRITE-CHAR"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defmethod sb-gray:stream-write-char)")
   :purpose "Its write-char method."
   :alternative "trivial-gray-streams")
  (:package "SB-GRAY"
   :name "STREAM-WRITE-SEQUENCE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-GRAY"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defmethod sb-gray:stream-write-sequence)" "tools/dtd-stream-differential.lisp (defmethod sb-gray:stream-write-sequence)")
   :purpose "Its write-sequence method."
   :alternative "trivial-gray-streams")
  (:package "SB-IMPL"
   :name "%FIND-SYMBOL"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap-confirmation-checks)")
   :purpose "The interning door a test counts calls of (FIND-SYMBOL's worker)."
   :alternative "count CL:FIND-SYMBOL instead (it is not encapsulable: inlined)")
  (:package "SB-IMPL"
   :name "*BACKQUOTE-DEPTH*"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:variable)
   :sites ("src/code-dom/builder.lisp (defun read-text)")
   :purpose "Bound so the code DOM's reader reads a comma outside a backquote."
   :alternative "a readtable of one's own for , and `")
  (:package "SB-IMPL"
   :name "+INTERNAL-FEATURES+"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-IMPL"
   :kinds (:constant)
   :sites ("src/dom/engine-scope.lisp (defconstant +control-stack-grows-downward+)")
   :purpose "Whether the control stack grows downward, for the stack headroom check."
   :alternative "none in an extension package (SB-IMPL exports it; SB-IMPL is internal)")
  (:package "SB-IMPL"
   :name "COMMA"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:class)
   :sites ("tools/dynamism-census.lisp (defun door-sites)")
   :purpose "The reader's representation of a comma inside a backquote, walked by the dynamism census."
   :alternative "none (the backquote representation is SBCL's own)")
  (:package "SB-IMPL"
   :name "ENCAPSULATION-INFO"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:function :class)
   :sites ("tools/code-graph.lisp (defun %encapsulation-targets)")
   :purpose "An encapsulated function's encapsulation record (code graph)."
   :alternative "none exported")
  (:package "SB-IMPL"
   :name "ENCAPSULATION-INFO-DEFINITION"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %encapsulation-targets)")
   :purpose "The function an encapsulation wraps (code graph)."
   :alternative "none exported")
  (:package "SB-IMPL"
   :name "FLONUM-TO-DIGITS"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:function)
   :sites ("src/xnum/xnum.lisp (defun %float-decimal-string)")
   :purpose "The shortest decimal digits that read back as the same float (the algorithm SBCL's printer uses), for internal record plan-0702's number-to-string conversion (XNUM-TO-STRING) without FORMAT."
   :alternative "none exported (a Steele-White/Ryu digit generator of one's own)")
  (:package "SB-IMPL"
   :name "NATIVE-FILE-KIND"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-IMPL"
   :kinds (:function)
   :sites ("tools/dependents-smoke.lisp (defun %asd-files)")
   :purpose "Whether a directory entry is a symbolic link (dependents-smoke's .asd walk)."
   :alternative "SB-POSIX:LSTAT and S-ISLNK (a contrib; a stat record per entry)")
  (:package "SB-INT"
   :name "BROKEN-PIPE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:class)
   :sites ("tools/xslt-cli.lisp (defun main)")
   :purpose "The condition for a closed pipe, quietly ending the xslt command line."
   :alternative "STREAM-ERROR (wider)")
  (:package "SB-INT"
   :name "CHARACTER-DECODING-ERROR"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:class)
   :sites ("test/xslt30-driver.lisp (defun slurp-file)" "tools/read-check.lisp (defun violations)")
   :purpose "The condition for undecodable input in the XSLT driver's file read."
   :alternative "babel's decoding error, with babel decoding")
  (:package "SB-INT"
   :name "COMMA-EXPR"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("tools/dynamism-census.lisp (defun door-sites)")
   :purpose "The expression under a comma in the reader's backquote representation, walked by the dynamism census."
   :alternative "none (the backquote representation is SBCL's own)")
  (:package "SB-INT"
   :name "ENCAPSULATE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("src/text/heddle-unicode.lisp (defun install-heddle-unicode)" "test/engine-gaps.lisp (defun %p656-counting)" "test/engine-gaps.lisp (defun %p704-calls)" "test/engine-gaps.lisp (defun test-gap-confirmation-checks)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "test/engine-gaps.lisp (defun test-gap-extreme-general-compare)" "test/engine-gaps.lisp (defun test-gap-hoisted-comparison-operand)" "test/engine-gaps.lisp (defun test-gap-join-index)" "test/engine-gaps.lisp (defun test-gap-parse-round-two)" "test/engine-gaps.lisp (defun test-gap-parse-stage)" "test/engine-gaps.lisp (defun test-gap-pay-only-when-used)" "test/engine-gaps.lisp (defun test-gap-range-join)" "test/engine-gaps.lisp (defun test-gap-sort-keys)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "test/engine-gaps.lisp (defun test-gap-transform-round-four)" "test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap-transform-round-two)" "test/engine-gaps.lisp (defun test-gap-transform-stage)" "test/engine-gaps.lisp (defun test-gap-unparsed-text-path)" "test/engine-gaps.lisp (defun test-gap-untyped-annotation-first)" "test/engine-gaps.lisp (defun test-gap-verbatim-copy)" "test/engine-gaps.lisp (defun test-gap-xpath-ir-closures)" "test/engine-gaps.lisp (defun test-gap107-greedy-static-errors)" "test/engine-gaps.lisp (defun test-matches-over-octets)" "test/engine-gaps.lisp (defun test-plan-0427-path-plus-object-bound)" "test/engine-gaps.lisp (defun test-plan-0466-path-seq-object-bound)" "test/engine-gaps.lisp (defun test-plan-0473-path-neg-inverse)" "test/engine-gaps.lisp (defun test-plan-0733-xquf-on-the-layer)" "test/engine-gaps.lisp (defun test-plan-0741-told-update-lists)" "test/engine-gaps.lisp (defun test-plan-0746-revalidation-told)" "test/engine-gaps.lisp (defun test-plan-0753-normalized-attributes)" "test/foreign-doors.lisp (defun call-counting-interns)" "test/foreign-doors.lisp (defun call-recording-held)" "test/gate-results-tests.lisp (defun saxon-processor-cells)" "test/gate-results-tests.lisp (defun seed-launch-cells)" "test/harness.lisp (defun call-watching-reloads)" "test/navigator-name-symbols.lisp (defun call-counting-interns)" "test/navigator-name-symbols.lisp (defun call-with-liar)" "test/rev-uri/tests.lisp (defun canonicaliser-checks)" "test/streaming-census.lisp (defun call-with-census-counting)" "test/xqueryx-tests.lisp (defun %sc-entered)" "test/xqueryx-tests.lisp (defun %sc-with-skew)" "test/xqueryx-tests.lisp (defun intel-x6-door-outcome)" "test/xqueryx-tests.lisp (defun p2-binder-asks)" "test/xqueryx-tests.lisp (defun pf1-taken)" "test/xqueryx-tests.lisp (defun pr2-argument-form-asks)" "test/xqueryx-tests.lisp (defun pr3-keeps-type-asks)" "test/xqueryx-tests.lisp (defun ps2-calls)" "test/xqueryx-tests.lisp (defun rx1-heddle-compiles)" "test/xqueryx-tests.lisp (defun rx1-versions-the-owner-saw)" "test/xqueryx-tests.lisp (defun test-current-datetime-execution-scope)" "test/xqueryx-tests.lisp (defun test-p337-small-doors-2)" "test/xqueryx-tests.lisp (defun test-p738-result-document-over-caller-sink)" "test/xqueryx-tests.lisp (defun test-plan-0044-s4-dtd-dual-run-raises)" "test/xqueryx-tests.lisp (defun test-plan-0188-qt3-warm-one-time-state)" "test/xqueryx-tests.lisp (defun test-plan-0307-jnode-parent-drivers)" "test/xqueryx-tests.lisp (defun test-plan-0386-names-resolved-once)" "test/xqueryx-tests.lisp (defun test-plan-0440-apply-atomic)" "test/xqueryx-tests.lisp (defun test-plan-0456-xml-id-and-rename-bindings)" "test/xqueryx-tests.lisp (defun test-plan-0528-temp-exclusive)" "test/xqueryx-tests.lisp (defun test-plan-0563-error-code-no-silent-scrape)" "test/xqueryx-tests.lisp (defun test-plan-0568-no-silent-code-fallback)" "test/xqueryx-tests.lisp (defun test-plan-0582-outer-catch-alls-end-the-run)" "test/xqueryx-tests.lisp (defun test-plan-0582-xquf-row-ends-the-run)" "test/xqueryx-tests.lisp (defun test-plan-0598-call-door-image-state)" "test/xqueryx-tests.lisp (defun test-sd-d4-dtd-validation-in-one-parse)" "test/xqueryx-tests.lisp (defun test-sd2b-doc-available-in-one-parse)" "test/xqueryx-tests.lisp (defun test-sd2c-a-stream-prepares-once)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fsv-validated-streaming)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g1-bounded-input)" "test/xqueryx-tests.lisp (defun test-xquery-reader-pg3-child-seam)" "test/xqueryx-tests.lisp (defun test-xquery-reader-plan-0207-complement-guard)" "test/xqueryx-tests.lisp (defun test-xquery-reader-rx1-regex-dialect)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc40-inlined-tail-calls-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-w0-failure-dial)" "test/xsd/schema-compiled-tests.lisp (defun test-substitution-group-probe)" "tools/accumulator-parity.lisp (defmacro with-recording)" "tools/emit-qt3-cases.lisp (defun xquf-set-captures)" "tools/pul-wire.lisp (defun capture-cells)" "tools/pul-wire.lisp (defun capture-pul)" "tools/pul-wire.lisp (defun receive-updates)" "tools/schema-compiled-differential.lisp (defun control)" "tools/static-arg-probe.lisp (defun call-harvesting)" "tools/static-arg-probe.lisp (defun call-with-blinding)" "tools/static-arg-probe.lisp (defun install)" "tools/stream-serve.lisp (sb-int:encapsulate)" "tools/validated-stream-differential.lisp (defun %case-run)" "tools/validated-stream-differential.lisp (defun %counting-taps)" "tools/validated-stream-differential.lisp (defun both-routes)" "tools/validated-stream-differential.lisp (defun control)")
   :purpose "Wrapping a function by name to count or record its calls (tests and instruments; heddle's Unicode hook)."
   :alternative "redefine with a wrapper (loses the original's identity) / cl-advice")
  (:package "SB-INT"
   :name "ENCAPSULATED-P"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("src/text/heddle-unicode.lisp (defun install-heddle-unicode)" "test/xqueryx-tests.lisp (defun test-xquery-reader-uv6-case-folding)" "tools/static-arg-probe.lisp (defun call-harvesting)" "tools/static-arg-probe.lisp (defun uninstall)")
   :purpose "Whether a function is wrapped already."
   :alternative "none portable")
  (:package "SB-INT"
   :name "GET-EXTERNAL-FORMAT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("src/xslt/builder.lisp (defun %encoding-supported-p)")
   :purpose "Whether SBCL has an external format for an encoding name (xsl:output encoding)."
   :alternative "none portable (babel's encoding table, for babel's encodings)")
  (:package "SB-INT"
   :name "INFO"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("src/docrecord/index.lisp (defun symbol-defined-p)" "test/records-equivalence.lisp (defun cells)" "test/xqueryx-tests.lisp (defun test-xquery-reader-j1d-door-cost)" "tools/advice.lisp (defun warn-if-inlined)" "tools/boundary-control.lisp (defun %special-p)")
   :purpose "The global database: a name's kind and inline expansion (special-p, inlined-p)."
   :alternative "none portable")
  (:package "SB-INT"
   :name "SIMPLE-READER-PACKAGE-ERROR"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:class)
   :sites ("test/discipline-guards.lisp (defun %inline-table-scan)")
   :purpose "The reader's missing-package condition, read past in a table scan."
   :alternative "READER-ERROR (wider)")
  (:package "SB-INT"
   :name "STREAM-DECODING-ERROR"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:class)
   :sites ("tools/fn40-unicode-tables.lisp (defun read-lines)" "tools/spec-links.lisp (defun widened-edges)")
   :purpose "The condition for undecodable bytes when a table file is read."
   :alternative "babel's decoding error")
  (:package "SB-INT"
   :name "STRERROR"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("src/expath/file.lisp (defun create-exclusively)")
   :purpose "The text of an errno for EXPath file's errors."
   :alternative "none portable")
  (:package "SB-INT"
   :name "UNENCAPSULATE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:function)
   :sites ("src/text/heddle-unicode.lisp (defun install-heddle-unicode)" "test/engine-gaps.lisp (defun %p656-counting)" "test/engine-gaps.lisp (defun %p704-calls)" "test/engine-gaps.lisp (defun test-gap-confirmation-checks)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "test/engine-gaps.lisp (defun test-gap-extreme-general-compare)" "test/engine-gaps.lisp (defun test-gap-hoisted-comparison-operand)" "test/engine-gaps.lisp (defun test-gap-join-index)" "test/engine-gaps.lisp (defun test-gap-parse-round-two)" "test/engine-gaps.lisp (defun test-gap-parse-stage)" "test/engine-gaps.lisp (defun test-gap-pay-only-when-used)" "test/engine-gaps.lisp (defun test-gap-range-join)" "test/engine-gaps.lisp (defun test-gap-sort-keys)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "test/engine-gaps.lisp (defun test-gap-transform-round-four)" "test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap-transform-round-two)" "test/engine-gaps.lisp (defun test-gap-transform-stage)" "test/engine-gaps.lisp (defun test-gap-unparsed-text-path)" "test/engine-gaps.lisp (defun test-gap-untyped-annotation-first)" "test/engine-gaps.lisp (defun test-gap-verbatim-copy)" "test/engine-gaps.lisp (defun test-gap-xpath-ir-closures)" "test/engine-gaps.lisp (defun test-gap107-greedy-static-errors)" "test/engine-gaps.lisp (defun test-matches-over-octets)" "test/engine-gaps.lisp (defun test-plan-0427-path-plus-object-bound)" "test/engine-gaps.lisp (defun test-plan-0466-path-seq-object-bound)" "test/engine-gaps.lisp (defun test-plan-0473-path-neg-inverse)" "test/engine-gaps.lisp (defun test-plan-0733-xquf-on-the-layer)" "test/engine-gaps.lisp (defun test-plan-0741-told-update-lists)" "test/engine-gaps.lisp (defun test-plan-0746-revalidation-told)" "test/engine-gaps.lisp (defun test-plan-0753-normalized-attributes)" "test/foreign-doors.lisp (defun call-counting-interns)" "test/foreign-doors.lisp (defun call-recording-held)" "test/gate-results-tests.lisp (defun saxon-processor-cells)" "test/gate-results-tests.lisp (defun seed-launch-cells)" "test/harness.lisp (defun call-watching-reloads)" "test/navigator-name-symbols.lisp (defun call-counting-interns)" "test/navigator-name-symbols.lisp (defun call-with-liar)" "test/rev-uri/tests.lisp (defun canonicaliser-checks)" "test/streaming-census.lisp (defun call-with-census-counting)" "test/xqueryx-tests.lisp (defun %sc-entered)" "test/xqueryx-tests.lisp (defun %sc-with-skew)" "test/xqueryx-tests.lisp (defun intel-x6-door-outcome)" "test/xqueryx-tests.lisp (defun p2-binder-asks)" "test/xqueryx-tests.lisp (defun pf1-taken)" "test/xqueryx-tests.lisp (defun pr2-argument-form-asks)" "test/xqueryx-tests.lisp (defun pr3-keeps-type-asks)" "test/xqueryx-tests.lisp (defun ps2-calls)" "test/xqueryx-tests.lisp (defun rx1-heddle-compiles)" "test/xqueryx-tests.lisp (defun rx1-versions-the-owner-saw)" "test/xqueryx-tests.lisp (defun test-current-datetime-execution-scope)" "test/xqueryx-tests.lisp (defun test-p337-small-doors-2)" "test/xqueryx-tests.lisp (defun test-p738-result-document-over-caller-sink)" "test/xqueryx-tests.lisp (defun test-plan-0044-s4-dtd-dual-run-raises)" "test/xqueryx-tests.lisp (defun test-plan-0188-qt3-warm-one-time-state)" "test/xqueryx-tests.lisp (defun test-plan-0307-jnode-parent-drivers)" "test/xqueryx-tests.lisp (defun test-plan-0386-names-resolved-once)" "test/xqueryx-tests.lisp (defun test-plan-0440-apply-atomic)" "test/xqueryx-tests.lisp (defun test-plan-0456-xml-id-and-rename-bindings)" "test/xqueryx-tests.lisp (defun test-plan-0528-temp-exclusive)" "test/xqueryx-tests.lisp (defun test-plan-0563-error-code-no-silent-scrape)" "test/xqueryx-tests.lisp (defun test-plan-0568-no-silent-code-fallback)" "test/xqueryx-tests.lisp (defun test-plan-0582-outer-catch-alls-end-the-run)" "test/xqueryx-tests.lisp (defun test-plan-0582-xquf-row-ends-the-run)" "test/xqueryx-tests.lisp (defun test-plan-0598-call-door-image-state)" "test/xqueryx-tests.lisp (defun test-sd-d4-dtd-validation-in-one-parse)" "test/xqueryx-tests.lisp (defun test-sd2b-doc-available-in-one-parse)" "test/xqueryx-tests.lisp (defun test-sd2c-a-stream-prepares-once)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fsv-validated-streaming)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g1-bounded-input)" "test/xqueryx-tests.lisp (defun test-xquery-reader-pg3-child-seam)" "test/xqueryx-tests.lisp (defun test-xquery-reader-plan-0207-complement-guard)" "test/xqueryx-tests.lisp (defun test-xquery-reader-rx1-regex-dialect)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc40-inlined-tail-calls-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-w0-failure-dial)" "test/xsd/schema-compiled-tests.lisp (defun test-substitution-group-probe)" "tools/accumulator-parity.lisp (defmacro with-recording)" "tools/emit-qt3-cases.lisp (defun xquf-set-captures)" "tools/pul-wire.lisp (defun capture-cells)" "tools/pul-wire.lisp (defun capture-pul)" "tools/pul-wire.lisp (defun receive-updates)" "tools/schema-compiled-differential.lisp (defun control)" "tools/static-arg-probe.lisp (defun call-harvesting)" "tools/static-arg-probe.lisp (defun call-with-blinding)" "tools/static-arg-probe.lisp (defun uninstall)" "tools/validated-stream-differential.lisp (defun %case-run)" "tools/validated-stream-differential.lisp (defun %counting-taps)" "tools/validated-stream-differential.lisp (defun both-routes)" "tools/validated-stream-differential.lisp (defun control)")
   :purpose "Removing such a wrapper."
   :alternative "as ENCAPSULATE")
  (:package "SB-INT"
   :name "WITH-FLOAT-TRAPS-MASKED"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-INT"
   :kinds (:macro)
   :sites ("src/fn/format-number.lisp (defun %adjusted-number)" "src/typed-math/arithmetic.lisp (defmacro with-ieee-arithmetic)" "test/cast-error-code-census.lisp (defun door-saxon)" "tools/fuzz.lisp (defun run-saxon)")
   :purpose "IEEE arithmetic without traps: XPath double/float arithmetic (WITH-IEEE-ARITHMETIC) and format-number's scaling. The mode switch is platform-dependent: see above."
   :alternative "float-features:with-float-traps-masked")
  (:package "SB-INTROSPECT"
   :name "DEFINITION-SOURCE-FORM-PATH"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("tools/crap.lisp (defun introspect-tlfs)")
   :purpose "Where a definition is in its file (code tools)."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "DEFINITION-SOURCE-PATHNAME"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %system-of)" "tools/crap.lisp (defun introspect-tlfs)" "tools/file-graph.lisp (defun %sym->file)")
   :purpose "A definition's file (code tools)."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "FIND-DEFINITION-SOURCE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %system-of)" "tools/file-graph.lisp (defun %sym->file)")
   :purpose "A function's definition source."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "FIND-DEFINITION-SOURCES-BY-NAME"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("tools/crap.lisp (defun introspect-tlfs)")
   :purpose "A name's definition sources."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "FIND-FUNCTION-CALLEES"
   :tier :contrib
   :written (:external :lookup)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("test/gate-results-tests.lisp (defun unreported-cells)" "test/xqueryx-tests.lisp (defun test-plan-0307-jnode-parent-drivers)" "test/xqueryx-tests.lisp (defun test-plan-0319-position-askers)")
   :purpose "A compiled function's callees (code graph; a gate-results cell, found by name)."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "FIND-FUNCTION-CALLERS"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0231-output-version-followups)")
   :purpose "A function's callers (code graph)."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "FUNCTION-LAMBDA-LIST"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("src/eval/eval.lisp (defun %cl-function-accepts-arity-p)" "src/fn/sequences.lisp (defun %coercible-function-arity)" "src/fn/sequences.lisp (defun fn:|function-arity|)" "tools/emit-swift.lisp (defun lambda-list-arities)")
   :purpose "A function's lambda list (fn/sequences' arity, code tools)."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "WHO-CALLS"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %door-path-pairs)" "tools/code-graph.lisp (defun build)")
   :purpose "Cross-reference: callers (code graph)."
   :alternative "none portable")
  (:package "SB-INTROSPECT"
   :name "WHO-REFERENCES"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-INTROSPECT"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %dependency-hook-pairs)")
   :purpose "Cross-reference: readers of a special (code graph, specials census)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "%ARRAY-AVAILABLE-ELEMENTS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %bump-i32-column)" "src/dom/scaffold.lisp (defun %push-i32-column)" "src/dom/scaffold.lisp (defun %push-u8-column)")
   :purpose "An adjustable column's capacity, read without a type dispatch (scaffold's columns)."
   :alternative "ARRAY-TOTAL-SIZE (a dispatch per push)")
  (:package "SB-KERNEL"
   :name "%ARRAY-DATA"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/piece-xml.lisp (defun %octet-data)" "src/dom/piece-xml.lisp (defun %out-room)" "src/dom/piece-xml.lisp (defun %piece-children)" "src/dom/piece.lisp (defun %storage-bytes)" "src/dom/scaffold.lisp (defun %bump-i32-column)" "src/dom/scaffold.lisp (defun %push-i32-column)" "src/dom/scaffold.lisp (defun %push-u8-column)" "src/dom/scaffold.lisp (defun scaffold-columns-reserve)" "test/engine-gaps.lisp (defun test-gap-parse-round-two)")
   :purpose "An adjustable array's storage vector (scaffold columns, piece storage)."
   :alternative "SB-KERNEL:WITH-ARRAY-DATA / ARRAY-DISPLACEMENT (slower)")
  (:package "SB-KERNEL"
   :name "%ARRAY-DISPLACED-P"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/piece-xml.lisp (defun %octet-data)" "src/dom/scaffold.lisp (defun %bump-i32-column)" "src/dom/scaffold.lisp (defun %push-i32-column)" "src/dom/scaffold.lisp (defun %push-u8-column)")
   :purpose "Whether a column is displaced, before its storage is used directly."
   :alternative "ARRAY-DISPLACEMENT")
  (:package "SB-KERNEL"
   :name "%ARRAY-FILL-POINTER"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %bump-i32-column)" "src/dom/scaffold.lisp (defun %push-i32-column)" "src/dom/scaffold.lisp (defun %push-u8-column)")
   :purpose "A column's fill pointer, read and set without checks."
   :alternative "FILL-POINTER")
  (:package "SB-KERNEL"
   :name "%CLOSURE-FUN"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %encapsulation-targets)" "tools/code-graph.lisp (defun %entry-targets)")
   :purpose "A closure's underlying function (code graph)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "%CODE-ENTRY-POINT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "A code object's entry points (code graph)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "%FUN-LAMBDA-LIST"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/fn/regex.lisp (defun heddle-accepts-key-p)")
   :purpose "A function's lambda list, to ask whether heddle accepts a key."
   :alternative "SB-INTROSPECT:FUNCTION-LAMBDA-LIST")
  (:package "SB-KERNEL"
   :name "%FUN-NAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0231-output-version-followups)")
   :purpose "A function's name in a test's report."
   :alternative "SB-INTROSPECT / NTH-VALUE 2 FUNCTION-LAMBDA-EXPRESSION")
  (:package "SB-KERNEL"
   :name "%LOG10"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/math/functions.lisp (defun %base-10-log)")
   :purpose "The C library's log10 for math:log10 (exact at powers of ten)."
   :alternative "(LOG X 10d0) (not exact at powers of ten)")
  (:package "SB-KERNEL"
   :name "%MAKE-RATIO"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds common-lisp:nil
   :sites ("src/typed-math/arithmetic.lisp (defun %decimal-ratio)")
   :purpose "A ratio from a numerator and denominator already in lowest terms, without a GCD (decimal arithmetic)."
   :alternative "(/ N D) (a GCD per ratio)")
  (:package "SB-KERNEL"
   :name "%SIMPLE-FUN-NAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %encapsulation-targets)" "tools/code-graph.lisp (defun %entry-targets)" "tools/code-graph.lisp (defun %late-bound-pairs)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "A simple function's name (code graph)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "%SIMPLE-FUN-XREFS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %xref-callees)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "A simple function's packed cross-references (code graph)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "%VECTOR-RAW-BITS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/piece-xml.lisp (defun %escape-position)" "src/dom/scaffold.lisp (defun %source-references-p)" "src/dom/scaffold.lisp (defun %utf8-slice-string)")
   :purpose "A word of a specialised vector's storage, for word-at-a-time scans of UTF-8 octets."
   :alternative "AREF octet by octet (slower)")
  (:package "SB-KERNEL"
   :name "*GC-EPOCH*"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-KERNEL"
   :kinds (:variable)
   :sites ("src/dom/engine-scope.lisp (defun %host-guard-collect)" "src/dom/engine-scope.lisp (defun %host-guard-collected-level)")
   :purpose "Changes with every collection: the host guard asks whether one happened since it last looked."
   :alternative "a counter in SB-EXT:*AFTER-GC-HOOKS* (runs later, in another thread)")
  (:package "SB-KERNEL"
   :name "ASTERISKS-AROUND-LEXICAL-VARIABLE-NAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:class)
   :sites ("tools/cold-compile-guard.lisp (defun child-form)")
   :purpose "A style warning the cold-compile guard's child muffles."
   :alternative "STYLE-WARNING (wider)")
  (:package "SB-KERNEL"
   :name "CLOSURE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:type)
   :sites ("tools/code-graph.lisp (defun %encapsulation-targets)" "tools/code-graph.lisp (defun %entry-targets)")
   :purpose "The type of a closure (code graph)."
   :alternative "FUNCTIONP (wider)")
  (:package "SB-KERNEL"
   :name "CODE-HEADER-REF"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)")
   :purpose "A code object's constants (code graph's late-bound pairs)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "CODE-HEADER-WORDS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)")
   :purpose "A code object's header length (as above)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "CODE-N-ENTRIES"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "A code object's entry count (as above)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "CURRENT-SP"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun %stack-pointer)" "src/dom/engine-scope.lisp (defun control-stack-headroom)")
   :purpose "The stack pointer, for the control-stack headroom check (a deep path refused before it overflows)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "DD-CONSTRUCTORS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "A structure's constructors (code graph's accessor initargs)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "DD-SLOTS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap-transform-stage)" "test/xqueryx-tests.lisp (defun test-plan-0418-ir-records)")
   :purpose "A structure's slot descriptions (IR record pins)."
   :alternative "SB-MOP:CLASS-SLOTS of its structure class")
  (:package "SB-KERNEL"
   :name "DEFSTRUCT-SLOT-DESCRIPTION"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:class)
   :sites ("tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "The type of a structure slot description (code graph)."
   :alternative "SB-MOP slot definitions")
  (:package "SB-KERNEL"
   :name "DO-CLOSURE-VALUES"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:macro)
   :sites ("tools/code-graph.lisp (defun %encapsulation-targets)")
   :purpose "Iterating a closure's captured values, for the code graph's encapsulation targets."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "DOUBLE-FLOAT-HIGH-BITS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun double-bits)")
   :purpose "The high word of a double's IEEE bits (EXPath binary)."
   :alternative "ieee-floats:encode-float64")
  (:package "SB-KERNEL"
   :name "DOUBLE-FLOAT-LOW-BITS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun double-bits)")
   :purpose "The low word of a double's IEEE bits (EXPath binary)."
   :alternative "ieee-floats:encode-float64")
  (:package "SB-KERNEL"
   :name "DSD-ACCESSOR-NAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap-transform-stage)")
   :purpose "A structure slot's accessor (IR record pins)."
   :alternative "SB-MOP slot definitions")
  (:package "SB-KERNEL"
   :name "DSD-DEFAULT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0418-ir-records)")
   :purpose "A structure slot's default (IR record pins)."
   :alternative "SB-MOP:SLOT-DEFINITION-INITFORM")
  (:package "SB-KERNEL"
   :name "DSD-NAME"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0418-ir-records)" "tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "A structure slot's name (IR record pins; code graph)."
   :alternative "SB-MOP:SLOT-DEFINITION-NAME")
  (:package "SB-KERNEL"
   :name "DSD-TYPE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0418-ir-records)")
   :purpose "A structure slot's type (IR record pins)."
   :alternative "SB-MOP:SLOT-DEFINITION-TYPE")
  (:package "SB-KERNEL"
   :name "DYNAMIC-USAGE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defclass host-guard)" "src/dom/engine-scope.lisp (defun %host-guard-collect)" "src/dom/engine-scope.lisp (defun %host-guard-window)" "src/dom/engine-scope.lisp (defun host-guard-after-gc)" "test/gate-results-tests.lisp (defun child-peak-cells)" "test/gate-results-tests.lisp (defun peak-cells)" "test/gate-results-tests.lisp (defun retained-cells)" "test/gate-results-tests.lisp (defun saxon-processor-cells)" "test/gate-results-tests.lisp (defun sigchld-cells)" "test/xqueryx-tests.lisp (defun test-plan-0506-host-guard)" "test/xqueryx-tests.lisp (defun test-plan-0525-host-line)" "test/xqueryx-tests.lisp (defun test-plan-0527-guard-collection-off-the-deadline)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fa0-peak-suite)" "tools/cold-compile-guard.lisp (defun child-form)" "tools/perf-ratchet.lisp (defun run)" "tools/streaming-memory.lisp (defun %peak-during)" "tools/verify-everything.lisp (defun %child-command)" "tools/verify-everything.lisp (defun %peak-sample)" "tools/verify-everything.lisp (defun note-peak-suite)" "tools/verify-everything.lisp (defun note-suite-retained)" "tools/verify-everything.lisp (defun run-all)")
   :purpose "Bytes of heap in use: the host guard, peak samplers, retained-memory figures."
   :alternative "none portable (ROOM's output)")
  (:package "SB-KERNEL"
   :name "FIND-DEFSTRUCT-DESCRIPTION"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap-transform-round-three)" "test/engine-gaps.lisp (defun test-gap-transform-stage)" "test/xqueryx-tests.lisp (defun test-plan-0418-ir-records)")
   :purpose "A structure's description (IR record pins)."
   :alternative "FIND-CLASS and SB-MOP")
  (:package "SB-KERNEL"
   :name "GET-LISP-OBJ-ADDRESS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/eval/closures.lisp (defun %compiled-closure)")
   :purpose "The address of an expression's IR object, the key of the compiled-closure memo's address-indexed front (internal record plan-0703): a lookup without hashing the IR."
   :alternative "an EQ hash table keyed on the IR object itself (the weak memo behind the front already is one)")
  (:package "SB-KERNEL"
   :name "MAKE-DOUBLE-FLOAT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun bits-double)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)" "test/xqueryx-tests.lisp (defun test-x40a5-canonical-json)")
   :purpose "A double from its IEEE bits (EXPath binary, canonical JSON pins)."
   :alternative "ieee-floats:decode-float64")
  (:package "SB-KERNEL"
   :name "MAKE-SINGLE-FLOAT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun bits-float)" "test/engine-gaps.lisp (defun test-gap-transform-round-five)")
   :purpose "A float from its IEEE bits (EXPath binary)."
   :alternative "ieee-floats:decode-float32")
  (:package "SB-KERNEL"
   :name "RUN-PENDING-FINALIZERS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("test/discipline-guards.lisp (defun settle-heap)")
   :purpose "Running finalizers now, to settle the heap before a reading."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "SIMPLE-FUN"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:type)
   :sites ("tools/code-graph.lisp (defun %entry-targets)")
   :purpose "The type of a simple function (code graph)."
   :alternative "FUNCTIONP (wider)")
  (:package "SB-KERNEL"
   :name "SINGLE-FLOAT-BITS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("src/expath/binary.lisp (defun float-bits)")
   :purpose "A float's IEEE bits (EXPath binary)."
   :alternative "ieee-floats:encode-float32")
  (:package "SB-KERNEL"
   :name "STRUCTURE-INSTANCE-ACCESSOR-P"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "Whether a function is a structure accessor (code graph)."
   :alternative "none portable")
  (:package "SB-KERNEL"
   :name "WITH-ARRAY-DATA"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-KERNEL"
   :kinds (:macro)
   :sites ("src/dom/piece.lisp (defun %collapsed-octets-p)" "src/dom/piece.lisp (defun pd-append-fresh)" "src/dom/piece.lisp (defun uncollapsed-attribute-p)" "src/dom/scaffold.lisp (defmacro with-i32-column-data)" "src/dom/scaffold.lisp (defun %slice-text-content)" "src/dom/scaffold.lisp (defun %utf8-slice-string)" "src/dom/scaffold.lisp (defun scaffold-element-chain-columns)" "src/dom/scaffold.lisp (defun scaffold-intern-names)" "src/dom/scaffold.lisp (defun slice-document-named-nodes)" "src/dom/scaffold.lisp (defun slice-matching-descendants)" "src/xsd/schema-compiled.lisp (defun %sc-data)")
   :purpose "A (possibly displaced) array's simple storage and offsets, for tight loops over octets and columns."
   :alternative "a simple array throughout (a copy where one is not)")
  (:package "SB-MD5"
   :name "MD5SUM-FILE"
   :tier :contrib
   :written (:lookup)
   :status :external
   :home "SB-MD5"
   :kinds (:function)
   :sites ("test/dependency-pins.lisp (defun quicklisp-pin-cells)")
   :purpose "A file's MD5, against the Quicklisp pin (found by name)."
   :alternative "ironclad:digest-file :md5")
  (:package "SB-MD5"
   :name "MD5SUM-SEQUENCE"
   :tier :contrib
   :written (:lookup)
   :status :external
   :home "SB-MD5"
   :kinds (:function)
   :sites ("src/fn/text-fragments.lisp (defun %rfc5147-check)")
   :purpose "The MD5 of a text's octets for an RFC 5147 md5 integrity check (found by name: SB-MD5 is required only then)."
   :alternative "ironclad:digest-sequence :md5")
  (:package "SB-MD5"
   :name "MD5SUM-STRING"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-MD5"
   :kinds (:function)
   :sites ("tools/engine-host.lisp (defun xml-query)" "tools/literate/experiments.lisp (defun digest)" "tools/rev-uri.lisp (defun %md5)")
   :purpose "A string's MD5 (tools)."
   :alternative "ironclad:digest-sequence :md5")
  (:package "SB-MOP"
   :name "ACCESSOR-METHOD-SLOT-DEFINITION"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "The slot a reader method reads (CLOS navigator, code tools)."
   :alternative "closer-mop (already a dependency)")
  (:package "SB-MOP"
   :name "CLASS-DIRECT-SLOTS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("tools/type-graph.lisp (defun build)")
   :purpose "A class's own slots."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "CLASS-DIRECT-SUBCLASSES"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun skipped-rec-feature-subclasses)")
   :purpose "A class's subclasses (type graph)."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "CLASS-DIRECT-SUPERCLASSES"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("tools/type-graph.lisp (defun build)")
   :purpose "A class's superclasses."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "CLASS-PRECEDENCE-LIST"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("src/dom/navigator.lisp (defun missing-navigator-backend-for)")
   :purpose "A class's precedence list."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "CLASS-SLOTS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("src/dom/octet-sink.lisp (defun %o-restore-frame)" "src/xslt/ir-shapes.lisp (defun %ir-carrying-slots)" "src/xslt/ir.lisp (defun %copy-ir-instance)" "test/discipline-guards.lisp (defun test-guard-environment-sharing)" "test/records-dev-mode-tests.lisp (defparameter +probe+)" "test/xsd/schema-compiled-tests.lisp (defun test-typed-value-white-space)" "tools/schema-compiled-differential.lisp (defun %value-same-p)")
   :purpose "A class's slots (records, navigator, pins)."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "EQL-SPECIALIZER"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:class)
   :sites ("tools/type-graph.lisp (defun specializer->string)")
   :purpose "The class of an EQL specializer."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "EQL-SPECIALIZER-OBJECT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("tools/type-graph.lisp (defun specializer->string)")
   :purpose "An EQL specializer's object."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "GENERIC-FUNCTION-METHODS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("test/navigator-name-symbols.lisp (defun protocol-classes)" "tools/code-graph.lisp (defun %accessor-initargs)" "tools/type-graph.lisp (defun build)")
   :purpose "A generic function's methods."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "GENERIC-FUNCTION-NAME"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun j1b-jnode-methods)" "tools/code-graph.lisp (defun %entry-targets)" "tools/type-graph.lisp (defun build)" "tools/type-graph.lisp (defun gf-iri)")
   :purpose "A generic function's name."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "METHOD-GENERIC-FUNCTION"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun j1b-jnode-methods)")
   :purpose "A method's generic function."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "METHOD-SPECIALIZERS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("test/navigator-name-symbols.lisp (defun protocol-classes)" "tools/code-graph.lisp (defun %accessor-initargs)" "tools/type-graph.lisp (defun build)")
   :purpose "A method's specializers (dispatch census)."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "SLOT-DEFINITION-INITARGS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "A slot's initargs."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "SLOT-DEFINITION-NAME"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("src/dom/octet-sink.lisp (defun %o-restore-frame)" "src/xslt/ir-shapes.lisp (defun %ir-carrying-slots)" "src/xslt/ir.lisp (defun %copy-ir-instance)" "test/xsd/schema-compiled-tests.lisp (defun test-typed-value-white-space)" "tools/schema-compiled-differential.lisp (defun %value-same-p)" "tools/type-graph.lisp (defun build)")
   :purpose "A slot's name."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "SPECIALIZER-DIRECT-METHODS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun j1b-jnode-methods)")
   :purpose "The methods specialised on a class (type graph)."
   :alternative "closer-mop")
  (:package "SB-MOP"
   :name "STANDARD-READER-METHOD"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-MOP"
   :kinds (:class)
   :sites ("tools/code-graph.lisp (defun %accessor-initargs)")
   :purpose "The class of a slot reader method."
   :alternative "closer-mop")
  (:package "SB-PCL"
   :name "NO-APPLICABLE-METHOD-ERROR"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-PCL"
   :kinds (:class)
   :sites ("src/eval/eval.lisp (defmacro with-xpath-arith-error)" "src/eval/eval.lisp (defun xpath-value-compare)")
   :purpose "The condition NO-APPLICABLE-METHOD signals, caught with TYPE-ERROR as XPath's type error in arithmetic and value comparison."
   :alternative "a NO-APPLICABLE-METHOD method on the generic functions concerned (portable, not equal: it changes what every caller sees)")
  (:package "SB-POSIX"
   :name "FORK"
   :tier :contrib
   :written (:lookup)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("tools/cold-compile-guard.lisp (defun child-form)")
   :purpose "Forking the cold-compile guard's child per tools/ file (found by name)."
   :alternative "none portable")
  (:package "SB-POSIX"
   :name "GETENV"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("test/context-table-guard.lisp (defun test-guard-context-table-starvation)" "test/xqueryx-tests.lisp (defmacro with-tz-environment)" "test/xqueryx-tests.lisp (defun test-civil-timezone-review)" "tools/engine-host.lisp (defparameter *state-directory*)")
   :purpose "An environment variable (tests, the engine host)."
   :alternative "uiop:getenv")
  (:package "SB-POSIX"
   :name "GETPID"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun gh3-ledger-counts)" "test/xqueryx-tests.lisp (defun sm2-copy)" "test/xqueryx-tests.lisp (defun test-civil-timezone-review)" "test/xqueryx-tests.lisp (defun test-e-queue-undeclared-entities)" "test/xqueryx-tests.lisp (defun test-p730-progress-and-events)" "test/xqueryx-tests.lisp (defun test-p730-result-completion)" "test/xqueryx-tests.lisp (defun test-plan-0044-q2-codes-after-bytes-left)" "test/xqueryx-tests.lisp (defun test-plan-0044-s4-stream-trust-external)" "test/xqueryx-tests.lisp (defun test-xquery-reader-a1-square-array-lookup)" "test/xqueryx-tests.lisp (defun test-xquery-reader-c1-comma-climbing)" "test/xqueryx-tests.lisp (defun test-xquery-reader-cs1-copy-select-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-cs2-group-fan-outs-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-d1-data-map)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fs0-streaming-census)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fs1-simple-map)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fs2-sequence-functions)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fsr-whole-document)" "test/xqueryx-tests.lisp (defun test-xquery-reader-fsv-validated-streaming)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g1-bounded-input)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g10-leaf-map)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g11-set-operators)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g12-position-predicate)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g13-copy-of)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g14-path-as-map)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g15-treat-as)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g16-union)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g17-if)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g18-insert-before)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g19-if)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g2-kernel-splice)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g20-set-kernels)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g21-climbing-sets)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g22-map-operand-postures)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g23-map-namespace-axis)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g24-map-grounded-head)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g25-map-stylesheet-functions)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g26-climbing-inspected)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g3-grounded-selection)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g4-atomizing-step)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g5-comma-kernel)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g6-climbing)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g7-instance-of)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g8-context-kind)" "test/xqueryx-tests.lisp (defun test-xquery-reader-g9-kernel-map)" "test/xqueryx-tests.lisp (defun test-xquery-reader-gh2-tz-name-walk)" "test/xqueryx-tests.lisp (defun test-xquery-reader-gr1-collected-sequence)" "test/xqueryx-tests.lisp (defun test-xquery-reader-gv-principal-stream)" "test/xqueryx-tests.lisp (defun test-xquery-reader-l1-grounded-kernel-fold-left)" "test/xqueryx-tests.lisp (defun test-xquery-reader-m1-set-kernel-map)" "test/xqueryx-tests.lisp (defun test-xquery-reader-p1-predicate-errors)" "test/xqueryx-tests.lisp (defun test-xquery-reader-p2-step-position-only)" "test/xqueryx-tests.lisp (defun test-xquery-reader-p3-step-positions)" "test/xqueryx-tests.lisp (defun test-xquery-reader-p597-network-mock)" "test/xqueryx-tests.lisp (defun test-xquery-reader-q28-asd-registry)" "test/xqueryx-tests.lisp (defun test-xquery-reader-s1-snapshot)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc1-composite-group-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc10-inlined-function-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc11-group-map-ctor-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc12-group-item-map-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc13-group-choice-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc14-atomic-parameter-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc15-focus-call-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc16-has-children-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc17-copy-argument-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc18-known-size-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc19-let-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc2-merged-filter-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc20-current-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc21-param-and-on-empty-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc22-copy-map-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc23-path-step-function-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc24-decided-if-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc25-function-in-predicate-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc26-motionless-positional-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc27-atomic-sequence-step-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc28-map-entry-key-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc29-insert-before-head-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc3-binding-map-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc30-function-conversion-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc31-expression-step-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc32-node-typed-head-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc33-absent-focus-call-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc34-group-map-atomic-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc35-group-climb-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc36-climbing-for-each-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc37-accumulator-drain-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc38-atomic-group-kernel-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc39-filter-copies-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc4-array-member-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc40-inlined-tail-calls-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc5-map-ctor-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc6-validated-copy-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc7-tee-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc8-kept-items-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-stc9-self-set-streamed)" "test/xqueryx-tests.lisp (defun test-xquery-reader-t1-treat-childless)" "test/xqueryx-tests.lisp (defun test-xquery-reader-t2w-grounded-head-route)" "test/xqueryx-tests.lisp (defun test-xquery-reader-u1-union-head-path)" "test/xqueryx-tests.lisp (defun test-xquery-reader-w1-published-conditions)" "test/xqueryx-tests.lisp (defun test-xquery-reader-w3d-validated-source-document)" "test/xqueryx-tests.lisp (defun test-xquery-reader-w3e-environment-parameters)" "test/xqueryx-tests.lisp (defun x11-temp-dir)" "tools/engine-host.lisp (defun xml-query)" "tools/play-server.lisp (defun handle)" "tools/play-server.lisp (defun serve)")
   :purpose "The process id, for scratch names."
   :alternative "none portable (osicat)")
  (:package "SB-POSIX"
   :name "KILL"
   :tier :contrib
   :written (:lookup)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("tools/cold-compile-guard.lisp (defun child-form)")
   :purpose "Killing a forked child past its time (found by name)."
   :alternative "uiop:terminate-process (for its own children)")
  (:package "SB-POSIX"
   :name "SETENV"
   :tier :contrib
   :written (:external :lookup)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("test/context-table-guard.lisp (defun test-guard-context-table-starvation)" "test/engine-gaps.lisp (defun test-gap158-utf16-names-unparseable-doc)" "test/xqueryx-tests.lisp (defmacro with-tz-environment)")
   :purpose "Setting an environment variable in tests."
   :alternative "none portable (osicat)")
  (:package "SB-POSIX"
   :name "SYMLINK"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("test/live-includes-tests.lisp (defun check-containment)" "test/xqueryx-tests.lisp (defun call-with-expath-file-sandbox)" "test/xqueryx-tests.lisp (defun call-with-p161-fixture)" "test/xqueryx-tests.lisp (defun test-plan-0147-s4-fn-put-trust)" "test/xqueryx-tests.lisp (defun test-xquery-reader-q28-asd-registry)")
   :purpose "Making a symbolic link (worktree and fixture set-up)."
   :alternative "osicat:make-link")
  (:package "SB-POSIX"
   :name "UNLINK"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun call-with-expath-file-sandbox)" "test/xqueryx-tests.lisp (defun call-with-p161-fixture)" "test/xqueryx-tests.lisp (defun test-plan-0147-s4-fn-put-trust)" "test/xqueryx-tests.lisp (defun test-xquery-reader-q28-asd-registry)")
   :purpose "Removing a file or link."
   :alternative "DELETE-FILE")
  (:package "SB-POSIX"
   :name "UNSETENV"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("test/context-table-guard.lisp (defun test-guard-context-table-starvation)" "test/xqueryx-tests.lisp (defmacro with-tz-environment)")
   :purpose "Unsetting an environment variable in tests."
   :alternative "none portable (osicat)")
  (:package "SB-POSIX"
   :name "WAITPID"
   :tier :contrib
   :written (:lookup)
   :status :external
   :home "SB-POSIX"
   :kinds (:function)
   :sites ("tools/cold-compile-guard.lisp (defun child-form)")
   :purpose "Reaping the forked children (found by name)."
   :alternative "none portable")
  (:package "SB-POSIX"
   :name "WNOHANG"
   :tier :contrib
   :written (:lookup)
   :status :external
   :home "SB-POSIX"
   :kinds (:constant)
   :sites ("tools/cold-compile-guard.lisp (defun child-form)")
   :purpose "Non-blocking waitpid in the cold-compile guard's forks (found by name)."
   :alternative "none portable")
  (:package "SB-SIMD-NEON"
   :name "U8.16"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function :type)
   :sites ("src/dom/byte-scan.lisp (defun %find-in-octet-set-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "A 16-octet NEON vector constant (byte-scan)."
   :alternative "the scalar loop beside it")
  (:package "SB-SIMD-NEON"
   :name "U8.16-AND"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function)
   :sites ("src/dom/byte-scan.lisp (defun %find-in-octet-set-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "NEON AND (byte-scan)."
   :alternative "the scalar loop beside it")
  (:package "SB-SIMD-NEON"
   :name "U8.16-AREF"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function)
   :sites ("src/dom/byte-scan.lisp (defun %find-in-octet-set-neon)" "src/dom/byte-scan.lisp (defun %find-non-ascii-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "A 16-octet NEON load (byte-scan)."
   :alternative "the scalar loop beside it")
  (:package "SB-SIMD-NEON"
   :name "U8.16-HORIZONTAL-MAX"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function)
   :sites ("src/dom/byte-scan.lisp (defun %find-in-octet-set-neon)" "src/dom/byte-scan.lisp (defun %find-non-ascii-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "NEON horizontal max (byte-scan)."
   :alternative "the scalar loop beside it")
  (:package "SB-SIMD-NEON"
   :name "U8.16-OR"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function)
   :sites ("src/dom/byte-scan.lisp (defun %find-non-ascii-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "NEON OR (byte-scan)."
   :alternative "the scalar loop beside it")
  (:package "SB-SIMD-NEON"
   :name "U8.16-SHIFTR"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function)
   :sites ("src/dom/byte-scan.lisp (defun %find-in-octet-set-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "NEON shift right (byte-scan)."
   :alternative "the scalar loop beside it")
  (:package "SB-SIMD-NEON"
   :name "U8.16-SHUFFLE"
   :tier :contrib
   :written (:external)
   :status :external
   :home "SB-SIMD-NEON"
   :kinds (:function)
   :sites ("src/dom/byte-scan.lisp (defun %find-in-octet-set-neon)")
   :feature (:and :arm64 :cl-xml-vocabularies-simd)
   :purpose "NEON table lookup, TBL (byte-scan's nibble tables)."
   :alternative "the scalar loop beside it")
  (:package "SB-SYS"
   :name "DEADLINE-TIMEOUT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:class)
   :sites ("tools/xmlconf.lisp (defmacro %within)")
   :purpose "The condition WITH-DEADLINE signals (xmlconf's per-case bound)."
   :alternative "bordeaux-threads:timeout")
  (:package "SB-SYS"
   :name "ENABLE-INTERRUPT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("test/gate-results-tests.lisp (defun %saxon-processor-forms)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/gate-results-tests.lisp (defun saxon-processor-cells)" "test/gate-results-tests.lisp (defun sigchld-cells)" "tools/saxon-differential.lisp (defun %saxonc-ready)" "tools/saxon-real-workload.lisp (defun saxon-ready-p)" "tools/verify-everything.lisp (defun restore-sigchld-handler)" "tools/xt-speedo.lisp (defun saxon-ready-p)")
   :purpose "Restoring SBCL's SIGCHLD handler after a library (Saxon/C) replaced it."
   :alternative "none portable")
  (:package "SB-SYS"
   :name "FIND-FOREIGN-SYMBOL-ADDRESS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("tools/verify-everything.lisp (defun %clone-tree)")
   :purpose "Whether libc has clonefile, for the gate's tree clone."
   :alternative "cffi:foreign-symbol-pointer")
  (:package "SB-SYS"
   :name "INT-SAP"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("tools/verify-everything.lisp (defun %clone-tree)" "tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "A system-area pointer from an address."
   :alternative "cffi:make-pointer")
  (:package "SB-SYS"
   :name "MAKE-FD-STREAM"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("tools/engine-host-mcp.lisp (defun main)")
   :purpose "A Lisp stream on a descriptor (the engine host's stdio)."
   :alternative "none portable")
  (:package "SB-SYS"
   :name "SAP+"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "Pointer arithmetic for a raw read into an octet vector."
   :alternative "cffi:inc-pointer")
  (:package "SB-SYS"
   :name "SAP-INT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun %stack-pointer)" "src/dom/engine-scope.lisp (defun control-stack-headroom)")
   :purpose "A pointer's address (the control-stack headroom check)."
   :alternative "cffi:pointer-address")
  (:package "SB-SYS"
   :name "SAP-REF-WORD"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "Reading a word through a pointer (the SIGCHLD disposition)."
   :alternative "cffi:mem-ref")
  (:package "SB-SYS"
   :name "SCRUB-CONTROL-STACK"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap82-retrieved-document-collectable)")
   :purpose "Clearing dead stack words so a collection pin is not held by a stale reference."
   :alternative "none portable")
  (:package "SB-SYS"
   :name "SYSTEM-AREA-POINTER"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:class)
   :sites ("tools/verify-everything.lisp (defun %sigchld-disposition)")
   :purpose "The type of a raw pointer."
   :alternative "cffi foreign-pointer")
  (:package "SB-SYS"
   :name "VECTOR-SAP"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "A pinned vector's address, for read(2) straight into it."
   :alternative "cffi:with-pointer-to-vector-data")
  (:package "SB-SYS"
   :name "WAIT-UNTIL-FD-USABLE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:function)
   :sites ("tools/play-server.lisp (defun serve)")
   :purpose "Waiting on a descriptor (the play server)."
   :alternative "none portable")
  (:package "SB-SYS"
   :name "WITH-DEADLINE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:macro)
   :sites ("tools/xmlconf.lisp (defmacro %within)")
   :purpose "Bounding a blocking operation's time (xmlconf)."
   :alternative "bordeaux-threads:with-timeout")
  (:package "SB-SYS"
   :name "WITH-PINNED-OBJECTS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-SYS"
   :kinds (:macro)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "Keeping a vector still while its address is in use (raw file read)."
   :alternative "cffi:with-pointer-to-vector-data")
  (:package "SB-THREAD"
   :name "*CURRENT-THREAD*"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:variable)
   :sites ("src/expath/file.lisp (defun temp-name-random-state)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "test/xqueryx-tests.lisp (defun test-plan-0528-temp-exclusive)" "tools/streaming-memory.lisp (defun %peak-during)")
   :purpose "The running thread."
   :alternative "bordeaux-threads:current-thread")
  (:package "SB-THREAD"
   :name "BARRIER"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:macro)
   :sites ("src/dom/scaffold.lisp (defun ensure-element-chain)" "src/dom/scaffold.lisp (defun scaffold-link-element-chain)")
   :purpose "A memory barrier around a published value."
   :alternative "none portable")
  (:package "SB-THREAD"
   :name "CONDITION-BROADCAST"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun release-evaluation)" "src/web/change-log.lisp (defun close-change-log)" "src/web/change-log.lisp (defun publish-set)")
   :purpose "Waking every waiter."
   :alternative "bordeaux-threads:condition-broadcast")
  (:package "SB-THREAD"
   :name "CONDITION-WAIT"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun reserve-evaluation)" "src/web/change-stream.lisp (defun next-stream-text)")
   :purpose "Waiting on a condition variable."
   :alternative "bordeaux-threads:condition-wait")
  (:package "SB-THREAD"
   :name "INTERRUPT-THREAD"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("tools/streaming-memory.lisp (defun %peak-during)")
   :purpose "Interrupting a thread (a test's cancellation)."
   :alternative "bordeaux-threads:interrupt-thread")
  (:package "SB-THREAD"
   :name "JOIN-THREAD"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun close-stream-document)" "test/discipline-guards.lisp (defun %hammer)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "test/live-includes-tests.lisp (defun check-saves)" "test/live-includes-tests.lisp (defun check-socket)" "test/xqueryx-tests.lisp (defun %sx5-on-producer-thread)" "test/xqueryx-tests.lisp (defun test-plan-0507-evaluation-memo-race)" "test/xqueryx-tests.lisp (defun test-plan-0514-memo-census-blind-spots)" "test/xqueryx-tests.lisp (defun test-plan-0523-bnode-isolation)" "test/xqueryx-tests.lisp (defun test-plan-0523-temp-name-per-thread)" "test/xqueryx-tests.lisp (defun test-plan-0528-bnode-per-solution)" "test/xqueryx-tests.lisp (defun test-plan-0528-temp-exclusive)" "test/xqueryx-tests.lisp (defun test-svs3-validation-hold-policy)" "tools/engine-host-isolation.lisp (defun cell)" "tools/engine-host.lisp (defun run-concurrently)" "tools/stream-serve.lisp (defun stop)" "tools/streaming-memory.lisp (defun %peak-during)" "tools/verify-everything.lisp (defun %child-command)" "tools/verify-everything.lisp (defun stop-peak-sampler)")
   :purpose "Waiting for a thread's result."
   :alternative "bordeaux-threads:join-thread")
  (:package "SB-THREAD"
   :name "LIST-ALL-THREADS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("test/streamed-execution-tests.lisp (defun %se-pull-layer-checks)")
   :purpose "Every thread (leak and peak checks)."
   :alternative "bordeaux-threads:all-threads")
  (:package "SB-THREAD"
   :name "MAKE-MUTEX"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defclass host-guard)" "src/dom/engine-scope.lisp (defclass host-pool)" "src/text/unicode-database.lisp (defvar *unicode-database-lock*)" "src/web/change-log.lisp (defclass change-log)" "test/discipline-guards.lisp (defun %hammer)" "test/xqueryx-tests.lisp (defun test-plan-0523-temp-name-per-thread)" "tools/engine-host.lisp (defvar *lock*)" "tools/gate-results.lisp (defstruct)")
   :purpose "A mutex (shared caches and registries)."
   :alternative "bordeaux-threads:make-lock")
  (:package "SB-THREAD"
   :name "MAKE-SEMAPHORE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun open-stream-document)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "tools/engine-host-isolation.lisp (defun cell)" "tools/engine-host.lisp (defun run-concurrently)")
   :purpose "A semaphore."
   :alternative "bordeaux-threads:make-semaphore")
  (:package "SB-THREAD"
   :name "MAKE-THREAD"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun open-stream-document)" "test/discipline-guards.lisp (defun %hammer)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "test/live-includes-tests.lisp (defun check-saves)" "test/live-includes-tests.lisp (defun check-socket)" "test/xqueryx-tests.lisp (defun %sx5-on-producer-thread)" "test/xqueryx-tests.lisp (defun test-plan-0507-evaluation-memo-race)" "test/xqueryx-tests.lisp (defun test-plan-0514-memo-census-blind-spots)" "test/xqueryx-tests.lisp (defun test-plan-0523-bnode-isolation)" "test/xqueryx-tests.lisp (defun test-plan-0523-temp-name-per-thread)" "test/xqueryx-tests.lisp (defun test-plan-0528-bnode-per-solution)" "test/xqueryx-tests.lisp (defun test-plan-0528-temp-exclusive)" "test/xqueryx-tests.lisp (defun test-svs3-validation-hold-policy)" "tools/engine-host-isolation.lisp (defun request-thread)" "tools/engine-host.lisp (defun run-concurrently)" "tools/stream-serve.lisp (defun serve)" "tools/streaming-memory.lisp (defun %peak-during)" "tools/verify-everything.lisp (defun %child-command)" "tools/verify-everything.lisp (defun start-peak-sampler)")
   :purpose "A thread (samplers, servers, parallel work)."
   :alternative "bordeaux-threads:make-thread")
  (:package "SB-THREAD"
   :name "MAKE-WAITQUEUE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defclass host-pool)" "src/web/change-log.lisp (defclass change-log)")
   :purpose "A condition variable."
   :alternative "bordeaux-threads:make-condition-variable")
  (:package "SB-THREAD"
   :name "SIGNAL-SEMAPHORE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun %ss-refill)" "src/dom/stream-source.lisp (defun close-stream-document)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "tools/engine-host-isolation.lisp (defun cell)" "tools/engine-host-isolation.lisp (defun probe-apply)" "tools/engine-host.lisp (defun run-concurrently)")
   :purpose "Signalling a semaphore."
   :alternative "bordeaux-threads:signal-semaphore")
  (:package "SB-THREAD"
   :name "THREAD-ALIVE-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun close-stream-document)" "test/gate-results-tests.lisp (defun peak-cells)")
   :purpose "Whether a thread runs."
   :alternative "bordeaux-threads:thread-alive-p")
  (:package "SB-THREAD"
   :name "THREAD-NAME"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "test/streamed-execution-tests.lisp (defun %se-pull-layer-checks)")
   :purpose "A thread's name."
   :alternative "bordeaux-threads:thread-name")
  (:package "SB-THREAD"
   :name "THREAD-YIELD"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun test-plan-0507-evaluation-memo-race)" "test/xqueryx-tests.lisp (defun test-plan-0514-memo-census-blind-spots)" "test/xqueryx-tests.lisp (defun test-plan-0523-bnode-isolation)" "test/xqueryx-tests.lisp (defun test-plan-0523-temp-name-per-thread)" "test/xqueryx-tests.lisp (defun test-plan-0528-bnode-per-solution)" "test/xqueryx-tests.lisp (defun test-plan-0528-temp-exclusive)")
   :purpose "Yielding the processor in a wait loop."
   :alternative "bordeaux-threads:thread-yield")
  (:package "SB-THREAD"
   :name "WAIT-ON-SEMAPHORE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:function)
   :sites ("src/dom/stream-source.lisp (defun %sp-flush)" "test/engine-gaps.lisp (defun test-gap-element-chain-lazy)" "tools/engine-host-isolation.lisp (defun cell)" "tools/engine-host-isolation.lisp (defun probe-apply)" "tools/engine-host.lisp (defun run-concurrently)")
   :purpose "Waiting on a semaphore."
   :alternative "bordeaux-threads:wait-on-semaphore")
  (:package "SB-THREAD"
   :name "WITH-MUTEX"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-THREAD"
   :kinds (:macro)
   :sites ("src/dom/engine-scope.lisp (defun %host-guard-register)" "src/dom/engine-scope.lisp (defun %host-guard-unregister)" "src/dom/engine-scope.lisp (defun release-evaluation)" "src/dom/engine-scope.lisp (defun reserve-evaluation)" "src/text/unicode-database.lisp (defun unicode-database)" "src/web/change-log.lisp (defun close-change-log)" "src/web/change-log.lisp (defun commit-changes)" "src/web/change-log.lisp (defun refresh-document)" "src/web/change-stream.lisp (defun call-with-assembly)" "src/web/change-stream.lisp (defun handle-live-fragment-request)" "src/web/change-stream.lisp (defun next-stream-text)" "test/discipline-guards.lisp (defun %hammer)" "test/xqueryx-tests.lisp (defun test-plan-0523-temp-name-per-thread)" "tools/engine-host.lisp (defun identity-of)" "tools/engine-host.lisp (defun log-row)" "tools/engine-host.lisp (defun xml-query)" "tools/gate-results.lisp (defmacro emitting)" "tools/gate-results.lisp (defun call-with-results-tree)" "tools/gate-results.lisp (defun close-results)")
   :purpose "Holding a mutex."
   :alternative "bordeaux-threads:with-lock-held")
  (:package "SB-UNICODE"
   :name "CASE-IGNORABLE-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("tools/emit-rust.lisp (defun emit-case-mapping)")
   :purpose "Unicode Case_Ignorable, for case mapping in context."
   :alternative "cl-unicode")
  (:package "SB-UNICODE"
   :name "CASED-P"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("tools/emit-rust.lisp (defun emit-case-mapping)")
   :purpose "Unicode Cased."
   :alternative "cl-unicode")
  (:package "SB-UNICODE"
   :name "COMBINING-CLASS"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("tools/emit-rust.lisp (defun emit-normalization)")
   :purpose "Canonical combining class (collation, normalisation)."
   :alternative "cl-unicode:combining-class")
  (:package "SB-UNICODE"
   :name "DECIMAL-VALUE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("src/fn/format-datetime.lisp (defun %digit-family-zero)" "src/fn/format-number.lisp (defun %format-number-property-valid-p)" "src/xquery/ast.lisp (defun decimal-format-declaration)" "src/xslt/compiler.lisp (defun %check-decimal-format-characters)" "src/xslt/instructions.lisp (defun decimal-format-token-zero)")
   :purpose "A digit's decimal value (format-integer, number parsing)."
   :alternative "cl-unicode:numeric-value")
  (:package "SB-UNICODE"
   :name "GENERAL-CATEGORY"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("src/collation/compare.lisp (defun %variable-p)" "src/collation/tailoring.lisp (defun %upper-char-p)" "src/fn/format-integer.lisp (defun %grouping-sign-p)" "src/fn/format-integer.lisp (defun %nd-p)" "src/xslt/instructions.lisp (defun xsl-number-token-start-p)" "test/xqueryx-tests.lisp (defun uv3-sbcl-oracle)")
   :purpose "General category (regex classes, name characters)."
   :alternative "cl-unicode:general-category")
  (:package "SB-UNICODE"
   :name "LOWERCASE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("src/collation/compare.lisp (defun unicode-casefold)" "src/text/case-mapping.lisp (defun to-lower-case)")
   :purpose "Full Unicode lower-casing (fn:lower-case)."
   :alternative "none equal (CHAR-DOWNCASE is simple mapping only)")
  (:package "SB-UNICODE"
   :name "NORMALIZE-STRING"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("src/collation/compare.lisp (defun %build-sort-key)" "src/collation/compare.lisp (defun string-elements)" "src/collation/tailoring.lisp (defun %tailoring-text)" "src/dom/octet-sink.lisp (defun %o-attribute-value)" "src/dom/octet-sink.lisp (defun %o-escaped)" "src/dom/octet-sink.lisp (defun %o-normalized)" "src/dom/octet-sink.lisp (defun %o-text-method)" "src/dom/piece-xml.lisp (defun %put-cdata-run)" "src/dom/piece-xml.lisp (defun %put-mapped)" "src/dom/piece-xml.lisp (defun %refuse-composing-start)" "src/dom/piece-xml.lisp (defun %slice-string)" "src/dom/piece-xml.lisp (defun %uri-escape-octets)" "src/xslt/builder.lisp (defun %csv-field-runs)" "src/xslt/builder.lisp (defun %json-write-string)" "test/xqueryx-tests.lisp (defun uv3-sbcl-oracle)" "tools/emit-rust.lisp (defun emit-normalization)")
   :purpose "NFC/NFD/NFKC/NFKD (fn:normalize-unicode, collation)."
   :alternative "uax-15")
  (:package "SB-UNICODE"
   :name "NUMERIC-VALUE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("src/xslt/instructions.lisp (defun numeric-value*)")
   :purpose "A character's numeric value."
   :alternative "cl-unicode:numeric-value")
  (:package "SB-UNICODE"
   :name "UPPERCASE"
   :tier :extension
   :written (:external)
   :status :external
   :home "SB-UNICODE"
   :kinds (:function)
   :sites ("src/text/case-mapping.lisp (defun to-upper-case)")
   :purpose "Full Unicode upper-casing (fn:upper-case)."
   :alternative "none equal (CHAR-UPCASE is simple mapping only)")
  (:package "SB-UNIX"
   :name "CLOCK-GETTIME"
   :tier :internal
   :written (:lookup)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("test/xqueryx-tests.lisp (defun monotonic-nanoseconds)")
   :optional "MONOTONIC-NANOSECONDS falls back to GET-INTERNAL-REAL-TIME"
   :purpose "The monotonic clock for timing pins (found by name)."
   :alternative "GET-INTERNAL-REAL-TIME, the fallback beside it")
  (:package "SB-UNIX"
   :name "CLOCK-MONOTONIC"
   :tier :internal
   :written (:lookup)
   :status :external
   :home "SB-UNIX"
   :kinds (:constant)
   :sites ("test/xqueryx-tests.lisp (defun monotonic-nanoseconds)")
   :optional "MONOTONIC-NANOSECONDS falls back to GET-INTERNAL-REAL-TIME"
   :purpose "Its clock id (found by name)."
   :alternative "as CLOCK-GETTIME")
  (:package "SB-UNIX"
   :name "EEXIST"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:constant)
   :sites ("src/expath/file.lisp (defun create-exclusively)")
   :purpose "errno EEXIST, from mkdir (EXPath file's exclusive create)."
   :alternative "none portable")
  (:package "SB-UNIX"
   :name "O_RDONLY"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:constant)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "open(2)'s read-only flag (scaffold's raw file read)."
   :alternative "none portable")
  (:package "SB-UNIX"
   :name "S-IFMT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:constant)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "The file-type mask of a stat mode (raw file read: a regular file only)."
   :alternative "SB-POSIX:S-IFMT")
  (:package "SB-UNIX"
   :name "S-IFREG"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:constant)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "The regular-file type."
   :alternative "SB-POSIX:S-IFREG")
  (:package "SB-UNIX"
   :name "SIGCHLD"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:constant)
   :sites ("test/gate-results-tests.lisp (defun %saxon-processor-forms)" "test/gate-results-tests.lisp (defun live-pin-cells)" "test/gate-results-tests.lisp (defun saxon-processor-cells)" "test/gate-results-tests.lisp (defun sigchld-cells)" "tools/saxon-differential.lisp (defun %saxonc-ready)" "tools/saxon-real-workload.lisp (defun saxon-ready-p)" "tools/verify-everything.lisp (defun %sigchld-disposition)" "tools/verify-everything.lisp (defun restore-sigchld-handler)" "tools/xt-speedo.lisp (defun saxon-ready-p)")
   :purpose "The SIGCHLD signal number (restoring SBCL's handler)."
   :alternative "SB-POSIX:SIGCHLD")
  (:package "SB-UNIX"
   :name "SIGCHLD-HANDLER"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("test/gate-results-tests.lisp (defun %saxon-processor-forms)" "tools/saxon-differential.lisp (defun %saxonc-ready)" "tools/saxon-real-workload.lisp (defun saxon-ready-p)" "tools/verify-everything.lisp (defun restore-sigchld-handler)" "tools/xt-speedo.lisp (defun saxon-ready-p)")
   :purpose "SBCL's own SIGCHLD handler, put back after a library replaced it (internal record plan-0543 R6)."
   :alternative "none exported")
  (:package "SB-UNIX"
   :name "UNIX-CLOSE"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "close(2) (raw file read)."
   :alternative "SB-POSIX:CLOSE")
  (:package "SB-UNIX"
   :name "UNIX-FSTAT"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "fstat(2) (raw file read)."
   :alternative "SB-POSIX:FSTAT")
  (:package "SB-UNIX"
   :name "UNIX-GETPID"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("src/xinclude/lazy.lisp (defun make-lazy-assembly)" "test/live-includes-tests.lisp (defun call-with-root)" "test/xqueryx-tests.lisp (defun test-xquery-reader-pg3-child-seam)" "tools/corpus-cache.lisp (defun fill-corpus)" "tools/perf-ratchet.lisp (defun %instructions-retired)" "tools/perf-ratchet.lisp (defun %other-sbcl-cpu-percent)" "tools/streaming-memory.lisp (defun private-directory)" "tools/verify-everything.lisp (defun %process-temporary-directory-name)" "tools/verify-everything.lisp (defun child-fasl-scratch)" "tools/verify-everything.lisp (defun gate-run-id)")
   :purpose "The process id, for scratch names."
   :alternative "SB-POSIX:GETPID (a contrib)")
  (:package "SB-UNIX"
   :name "UNIX-MKDIR"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("src/expath/file.lisp (defun create-exclusively)")
   :purpose "mkdir(2) with its errno (EXPath file's exclusive create)."
   :alternative "SB-POSIX:MKDIR (signals instead of returning errno)")
  (:package "SB-UNIX"
   :name "UNIX-OPEN"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "open(2) (raw file read)."
   :alternative "SB-POSIX:OPEN")
  (:package "SB-UNIX"
   :name "UNIX-READ"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-UNIX"
   :kinds (:function)
   :sites ("src/dom/scaffold.lisp (defun %read-file-octets)")
   :purpose "read(2) straight into a pinned octet vector (raw file read)."
   :alternative "SB-POSIX:READ")
  (:package "SB-VM"
   :name "%FLOATING-POINT-MODES-SETTER"
   :tier :internal
   :written (:lookup)
   :status :internal
   :home "SB-VM"
   :kinds (:function)
   :sites ("test/engine-gaps.lisp (defun test-gap-transform-round-four)")
   :feature :x86-64
   :optional "R3's cell pins the answer only where the switch is inline (arm64)"
   :purpose "Counted by internal record plan-0701 R3's cell: the float-mode switch a masked operation makes, a call on x86-64 (found by name)."
   :alternative "none: it is the thing measured")
  (:package "SB-VM"
   :name "CLOSE-THREAD-ALLOC-REGION"
   :tier :internal
   :written (:lookup)
   :status :internal
   :home "SB-VM"
   :kinds (:function)
   :sites ("test/harness.lisp (defun bytes-consed-exactly)")
   :optional "BYTES-CONSED-EXACTLY reads by closed region and says so once"
   :purpose "Closing the allocation region so bytes consed read exactly (found by name)."
   :alternative "GET-BYTES-CONSED bare, the fallback beside it")
  (:package "SB-VM"
   :name "CODE-CONSTANTS-OFFSET"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-VM"
   :kinds (:constant)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)")
   :purpose "Where a code object's constants start (code graph)."
   :alternative "none portable")
  (:package "SB-VM"
   :name "CODE-HEADER-WIDETAG"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-VM"
   :kinds (:constant)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "The widetag of code objects, for a heap walk (code graph)."
   :alternative "none portable")
  (:package "SB-VM"
   :name "CURRENT-THREAD-OFFSET-SAP"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-VM"
   :kinds (:function)
   :sites ("src/dom/engine-scope.lisp (defun control-stack-headroom)")
   :purpose "A slot of the thread structure: the control stack's bounds."
   :alternative "none exported")
  (:package "SB-VM"
   :name "GENCGC-PAGE-BYTES"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-VM"
   :kinds (:constant)
   :sites ("test/discipline-guards.lisp (defun allocation-region-bytes)")
   :purpose "The collector's page size (an allocation-region pin)."
   :alternative "none portable")
  (:package "SB-VM"
   :name "LIST-ALLOCATED-OBJECTS"
   :tier :internal
   :written (:external)
   :status :external
   :home "SB-VM"
   :kinds (:function)
   :sites ("tools/code-graph.lisp (defun %late-bound-pairs)" "tools/code-graph.lisp (defun external-callees)")
   :purpose "Every code object in the heap (code graph)."
   :alternative "none portable")
  (:package "SB-VM"
   :name "THREAD-CONTROL-STACK-END-SLOT"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-VM"
   :kinds (:constant)
   :sites ("src/dom/engine-scope.lisp (defun control-stack-headroom)")
   :purpose "The thread slot of the control stack's end."
   :alternative "none exported")
  (:package "SB-VM"
   :name "THREAD-CONTROL-STACK-START-SLOT"
   :tier :internal
   :written (:internal)
   :status :internal
   :home "SB-VM"
   :kinds (:constant)
   :sites ("src/dom/engine-scope.lisp (defun control-stack-headroom)")
   :purpose "The thread slot of the control stack's start."
   :alternative "none exported")
  (:module "SB-BSD-SOCKETS"
   :sites ("tools/engine-host-mcp.lisp (require :sb-bsd-sockets)" "tools/play-server.lisp (require :sb-bsd-sockets)" "tools/stream-serve.lisp (require :sb-bsd-sockets)")
   :purpose "Sockets for the local servers (play server, engine host, stream serve)."
   :alternative "usocket")
  (:module "SB-CONCURRENCY"
   :sites ("cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/dom)")
   :purpose "Mailboxes between the streamed document's producer and its reader thread (src/dom/stream-source.lisp)."
   :alternative "lparallel.queue / a mutex and condition variable")
  (:module "SB-COVER"
   :sites ("tools/coverage-index.lisp (defun self-test)" "tools/crap.lisp (defun collect-coverage)" "tools/crap.lisp (eval-when)")
   :purpose "Coverage instrumentation for the CRAP metric's coverage half (tools/crap.lisp, tools/coverage-index.lisp)."
   :alternative "none portable")
  (:module "SB-INTROSPECT"
   :sites ("cl-xml-vocabularies-tools.asd (asdf:defsystem #:cl-xml-vocabularies/code-tools)" "cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/impl)" "cl-xml-vocabularies.asd (asdf:defsystem #:cl-xml-vocabularies/xpath-fn)" "test/gate-results-tests.lisp (defun unreported-cells)" "tools/code-graph.lisp (eval-when)" "tools/crap.lisp (defun collect-coverage)" "tools/crap.lisp (eval-when)" "tools/type-graph.lisp (eval-when)")
   :purpose "Who-calls, callees, lambda lists and definition sources for the code graph, the type graph and fn/sequences."
   :alternative "none portable (slynk/swank backends wrap it)")
  (:module "SB-MD5"
   :sites ("cl-xml-vocabularies-tools.asd (asdf:defsystem #:cl-xml-vocabularies/rev-uri)" "src/fn/text-fragments.lisp (defun %rfc5147-check)" "test/dependency-pins.lisp (defun quicklisp-pin-cells)" "tools/engine-host.lisp (require :sb-md5)" "tools/literate/experiments.lisp (eval-when)" "tools/rev-uri.lisp (eval-when)")
   :purpose "MD5 digests: an RFC 5147 fragment's md5 integrity check (src/fn/text-fragments.lisp, required when one is asked), the Quicklisp pin's files (dependency-pins), the tools."
   :alternative "ironclad (already a dependency)")
  (:module "SB-POSIX"
   :sites ("test/engine-gaps.lisp (defun test-gap158-utf16-names-unparseable-doc)" "tools/cold-compile-guard.lisp (defun child-form)" "tools/play-server.lisp (require :sb-posix)")
   :purpose "Environment variables, process ids, fork and waitpid for the tests and tools (the cold-compile guard's forks, the play server)."
   :alternative "uiop:getenv / osicat")
  (:module "SB-SIMD"
   :sites ("src/dom/byte-scan.lisp (eval-when)")
   :feature :arm64
   :optional "byte-scan.lisp falls back to its scalar loop and pushes no :cl-xml-vocabularies-simd"
   :purpose "NEON byte scanning in src/dom/byte-scan.lisp."
   :alternative "the scalar loop beside it")))
