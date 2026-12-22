;;;; src/host/facade.lisp — CL-XML-VOCABULARIES/HOST: the one file in src/
;;;; that names SBCL's internal packages (internal record of 2026-12-06, decision of 2026-12-06).
;;;;
;;;; WHY. The engine reaches past SBCL's documented extensions (SB-EXT,
;;;; SB-ALIEN, ...) into its implementation packages — SB-UNIX, SB-KERNEL,
;;;; SB-INT, SB-SYS, SB-VM, SB-DI, SB-IMPL, SB-PCL — whose names SBCL may
;;;; change in any release (docs/sbcl-dependence.md). Each such name src/
;;;; uses is written HERE and nowhere else in src/, so the next SBCL upgrade
;;;; that moves one touches this file, not the twenty that call it.
;;;;
;;;; WHAT IT IS NOT. This is upgrade containment only. Every wrapper is
;;;; inlined (or a macro, a symbol macro, a type, a constant), so it costs
;;;; nothing at run time, and for the same reason it is no instrumentation
;;;; boundary: an inlined call is not a call SB-INT:ENCAPSULATE or TRACE of
;;;; a name here can see. Instrument the engine's own functions instead.
;;;;
;;;; HOW. One definition a name, named as SBCL names it: an inlined
;;;; function for a function, a macro for a macro, a symbol macro for a
;;;; variable read, a type for a condition class, a constant for a
;;;; constant. Where an extension or contrib serves (sb-posix for SB-UNIX's
;;;; system calls) the wrapper calls it and keeps the internal name's
;;;; contract — (values X 0), or (values NIL ERRNO) where sb-posix signals.
;;;; Where none serves, the docstring says why the internal name is kept.
;;;; The census (data/sbcl-dependence.sexp) names this file as the one src/
;;;; site of each internal name, and the dependency-pins label fails on a
;;;; src/ file outside it that names an internal package.
;;;;
;;;; THE INTERFACE (internal record of 2026-12-09). The package and its exports are defined in
;;;; src/host/interface.lisp, moved there unchanged, so a second
;;;; implementation's backend (src/host/ccl.lisp, Clozure CL) defines the same
;;;; names; this file is the SBCL backend, its definitions as they were.

(in-package #:cl-xml-vocabularies/host)

;;; ------------------------------------------------------------- SB-UNIX
;;; SB-UNIX is the one internal package that says outright it promises no
;;; stability. sb-posix (a contrib: SBCL's POSIX interface) serves for each
;;; call but fstat(2), whose sb-posix form makes a STAT instance a call.

(declaim (inline unix-open unix-fstat unix-read unix-close unix-mkdir unix-getpid))

(defconstant o_rdonly sb-posix:o-rdonly
  "open(2)'s read-only flag (was SB-UNIX:O_RDONLY).")

(defconstant s-ifmt sb-posix:s-ifmt
  "The file-type mask of a stat mode (was SB-UNIX:S-IFMT).")

(defconstant s-ifreg sb-posix:s-ifreg
  "A stat mode's regular-file type (was SB-UNIX:S-IFREG).")

(defconstant eexist sb-posix:eexist
  "errno EEXIST (was SB-UNIX:EEXIST).")

(defun unix-open (path flags mode)
  "open(2) of the native namestring PATH: (values FD 0), or (values NIL
   ERRNO) — SB-UNIX:UNIX-OPEN's contract, by SB-POSIX:OPEN, which signals."
  (handler-case (values (sb-posix:open path flags mode) 0)
    (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e)))))

(defun unix-fstat (fd)
  "fstat(2) of FD: (values OK DEV INO MODE NLINK UID GID RDEV SIZE ...), as
   SB-UNIX:UNIX-FSTAT returns them. KEPT INTERNAL: SB-POSIX:FSTAT makes a
   STAT instance a call, an allocation on the raw file read internal record of 2026-12-01 took
   off the Lisp stream for its cost."
  (sb-unix:unix-fstat fd))

(defun unix-read (fd buffer count)
  "read(2) of at most COUNT octets from FD into BUFFER (a system-area
   pointer): (values N 0), or (values NIL ERRNO) — SB-UNIX:UNIX-READ's
   contract, by SB-POSIX:READ, which signals."
  (handler-case (values (sb-posix:read fd buffer count) 0)
    (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e)))))

(defun unix-close (fd)
  "close(2) of FD: (values T 0), or (values NIL ERRNO) — SB-UNIX:UNIX-CLOSE's
   contract, by SB-POSIX:CLOSE, which signals."
  (handler-case (progn (sb-posix:close fd) (values t 0))
    (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e)))))

(defun unix-mkdir (path mode)
  "mkdir(2) of the native namestring PATH with MODE: (values T 0), or
   (values NIL ERRNO) — SB-UNIX:UNIX-MKDIR's contract, by SB-POSIX:MKDIR,
   which signals."
  (handler-case (progn (sb-posix:mkdir path mode) (values t 0))
    (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e)))))

(defun unix-getpid ()
  "This process's id (was SB-UNIX:UNIX-GETPID), by SB-POSIX:GETPID."
  (sb-posix:getpid))

;;; --------------------------------------------------------------- SB-DI
;;; The debugger's view of the stack, for the nearest engine function in a
;;; runtime error's message. KEPT INTERNAL: no portable form walks the
;;; stack, and SB-DEBUG's exports print a backtrace, they return no frames.

(declaim (inline top-frame frame-down frame-debug-fun debug-fun-name))

(defun top-frame ()
  "The innermost frame of this thread's stack (SB-DI:TOP-FRAME)."
  (sb-di:top-frame))

(defun frame-down (frame)
  "The frame FRAME was called from, or NIL (SB-DI:FRAME-DOWN)."
  (sb-di:frame-down frame))

(defun frame-debug-fun (frame)
  "FRAME's function, as the debugger describes it (SB-DI:FRAME-DEBUG-FUN)."
  (sb-di:frame-debug-fun frame))

(defun debug-fun-name (debug-fun)
  "The name of the debugger's function DEBUG-FUN (SB-DI:DEBUG-FUN-NAME)."
  (sb-di:debug-fun-name debug-fun))

;;; -------------------------------------------------------------- SB-PCL

(deftype no-applicable-method-error ()
  "The condition NO-APPLICABLE-METHOD's default method signals
   (SB-PCL::NO-APPLICABLE-METHOD-ERROR, a class SB-PCL does not export),
   which the evaluator catches beside TYPE-ERROR as XPath's type error.
   KEPT INTERNAL: the portable form, a NO-APPLICABLE-METHOD method on the
   generic functions concerned, changes what every caller of them sees."
  'sb-pcl::no-applicable-method-error)

(deftype control-stack-exhausted ()
  "The STORAGE-CONDITION a thread meets at its control stack's guard page
   (SB-KERNEL::CONTROL-STACK-EXHAUSTED, a class SB-KERNEL does not export):
   the engine's outermost scope turns one it catches into an ERROR
   (DOM::CALL-WITH-ENGINE-SCOPE). KEPT INTERNAL: no portable condition names
   stack exhaustion, and a handler on every STORAGE-CONDITION would take heap
   exhaustion too, which is the image's state, not the text's."
  'sb-kernel::control-stack-exhausted)

;;; -------------------------------------------------------------- SB-INT
;;; "private: miscellaneous unsupported extensions to the ANSI spec", in
;;; SB-INT's own words. Each name KEPT INTERNAL: none has an extension, a
;;; contrib or a portable form of the same behaviour (each docstring says).

(declaim (inline encapsulate encapsulated-p unencapsulate get-external-format strerror))

(defun encapsulate (name type function)
  "Wrap the function named NAME with FUNCTION, called with the original and
   the arguments, the wrapper known as TYPE (SB-INT:ENCAPSULATE, which TRACE
   uses). KEPT INTERNAL: redefining NAME with a wrapper is the portable form,
   and it loses the original's identity."
  (sb-int:encapsulate name type function))

(defun encapsulated-p (name type)
  "True when the function named NAME is wrapped as TYPE
   (SB-INT:ENCAPSULATED-P)."
  (sb-int:encapsulated-p name type))

(defun unencapsulate (name type)
  "Remove the wrapper TYPE from the function named NAME
   (SB-INT:UNENCAPSULATE)."
  (sb-int:unencapsulate name type))

(defmacro info (category kind name)
  "The compiler's global database: what it holds of NAME under CATEGORY and
   KIND, e.g. :TYPE :KIND (SB-INT:INFO). A macro, not an inlined function,
   so SB-INT:INFO's compiler macro still sees the call site's constant
   CATEGORY and KIND and folds them, as it did before the facade. KEPT
   INTERNAL: no portable form asks the database."
  `(sb-int:info ,category ,kind ,name))

(defun get-external-format (external-format)
  "SBCL's external format for the designator EXTERNAL-FORMAT, or NIL
   (SB-INT:GET-EXTERNAL-FORMAT): whether an encoding name is one SBCL can
   write. KEPT INTERNAL: no portable form."
  (sb-int:get-external-format external-format))

(defun strerror (errno)
  "The C library's text for ERRNO (SB-INT:STRERROR). KEPT INTERNAL: sb-posix
   exports no strerror."
  (sb-int:strerror errno))

(defmacro with-float-traps-masked (traps &body body)
  "BODY with the floating-point TRAPS (:overflow :inexact :invalid
   :divide-by-zero ...) masked, the modes restored after
   (SB-INT:WITH-FLOAT-TRAPS-MASKED): IEEE arithmetic's infinities and NaNs
   instead of conditions. The switch is platform-dependent: a foreign call
   on x86-64, inline on arm64 (docs/sbcl-dependence.md). KEPT INTERNAL:
   float-features is the portable form, a library the engine does not load."
  `(sb-int:with-float-traps-masked ,traps ,@body))

;;; ------------------------------------------------------------- SB-IMPL
;;; "private: a grab bag of implementation details". KEPT INTERNAL, each:
;;; the reader's backquote state and the printer's digit generator have no
;;; exported form, and the stack's direction is among SBCL's internal
;;; features only. A variable is a symbol macro here (reading it costs what
;;; reading SBCL's does); one the engine binds has a macro that binds it.

(define-symbol-macro *backquote-depth* sb-impl::*backquote-depth*)

(defmacro with-backquote-depth ((depth) &body body)
  "BODY with the reader's backquote depth (SB-IMPL::*BACKQUOTE-DEPTH*, read
   through the symbol macro *BACKQUOTE-DEPTH*) bound to DEPTH: at 1 the
   reader reads a comma outside a backquote, as the code DOM reads an
   unquote's own text."
  `(let ((sb-impl::*backquote-depth* ,depth)) ,@body))

(define-symbol-macro +internal-features+ sb-impl:+internal-features+)

;;; ----------------------------------------------------------- SB-KERNEL
;;; The names the engine's hot paths read SBCL's representation through
;;; (part 1 of docs/sbcl-architecture/): array headers, a vector's raw
;;; words, a float's bits; and the heap's and the stack's state for the
;;; host guard. Each KEPT INTERNAL but %FUN-LAMBDA-LIST, which sb-introspect
;;; serves: their portable forms dispatch, copy, divide or round where these
;;; read one word.

(declaim (inline %array-available-elements %array-data %array-displaced-p
                 %array-fill-pointer (setf %array-fill-pointer) %vector-raw-bits
                 double-float-high-bits double-float-low-bits single-float-bits
                 make-double-float make-single-float %make-ratio %log10
                 dynamic-usage current-sp get-lisp-obj-address %fun-lambda-list))

(defun %array-available-elements (array)
  "An array header's capacity (SB-KERNEL:%ARRAY-AVAILABLE-ELEMENTS): a
   growing column's room, read without ARRAY-TOTAL-SIZE's type dispatch.
   KEPT INTERNAL, as each array-header read here: the portable forms
   (ARRAY-TOTAL-SIZE, FILL-POINTER, ARRAY-DISPLACEMENT) dispatch a call."
  (sb-kernel:%array-available-elements array))

(defun %array-data (array)
  "An array header's data vector (SB-KERNEL:%ARRAY-DATA): an adjustable
   column's or piece's storage, used directly."
  (sb-kernel:%array-data array))

(defun %array-displaced-p (array)
  "An array header's displacement flag (SB-KERNEL:%ARRAY-DISPLACED-P),
   asked before its data vector is used directly."
  (sb-kernel:%array-displaced-p array))

(defun %array-fill-pointer (array)
  "An array header's fill pointer, read without FILL-POINTER's checks
   (SB-KERNEL:%ARRAY-FILL-POINTER)."
  (sb-kernel:%array-fill-pointer array))

(defun (setf %array-fill-pointer) (value array)
  "Set an array header's fill pointer to VALUE, without (SETF
   FILL-POINTER)'s checks: the caller has checked it against the capacity."
  (setf (sb-kernel:%array-fill-pointer array) value))

;;; SHRINKING A COLUMN IN PLACE (internal record of 2026-12-07 R1): the three names a trim of an
;;; adjustable column to its fill pointer needs without a copy. ADJUST-ARRAY
;;; to a smaller size allocates the exact data vector and copies into it —
;;; 733 MB at once at the end of a 100 MB parse (small-100mb, M5), on top of
;;; the tree. Shrunk in place, the vector's tail is returned at the next
;;; collection (SBCL 2.6.9: probed with every generation heap-verified).
(declaim (inline (setf %array-available-elements) %shrink-vector %set-array-dimension))

(defun (setf %array-available-elements) (value array)
  "Set an array header's capacity to VALUE (SB-KERNEL:%ARRAY-AVAILABLE-
   ELEMENTS): after its data vector was shrunk in place to VALUE, so the
   typed pushes and VECTOR-PUSH-EXTEND see the room it has. No portable
   form: ADJUST-ARRAY copies."
  (setf (sb-kernel:%array-available-elements array) value))

(defun %shrink-vector (vector length)
  "VECTOR, a simple vector, cut to its first LENGTH elements IN PLACE
   (SB-KERNEL:%SHRINK-VECTOR): the same object, its tail returned at the
   next collection. KEPT INTERNAL: SUBSEQ and ADJUST-ARRAY copy, and the
   copy is the transient a trim exists to avoid."
  (sb-kernel:%shrink-vector vector length))

(defun %set-array-dimension (array axis value)
  "Set dimension AXIS of an array header to VALUE
   (SB-KERNEL:%SET-ARRAY-DIMENSION): with (SETF %ARRAY-AVAILABLE-ELEMENTS),
   the header of a column whose data vector was shrunk in place. No
   portable form: ADJUST-ARRAY copies."
  (sb-kernel:%set-array-dimension array axis value))

(defmacro with-array-data (bindings &body body)
  "BODY with an array's simple data vector and the start and end of its
   elements in it, displaced or not (SB-KERNEL:WITH-ARRAY-DATA, whose
   BINDINGS — ((DATA ARRAY) (START [S]) (END [E]) &key ...) — this passes
   through unchanged): tight loops over octets and columns, no copy."
  `(sb-kernel:with-array-data ,bindings ,@body))

(defun %vector-raw-bits (vector index)
  "Word INDEX of the specialised VECTOR's unboxed storage
   (SB-KERNEL:%VECTOR-RAW-BITS): eight octets at a time, 64-bit
   little-endian on both platforms. AREF an octet a step is the portable
   form."
  (sb-kernel:%vector-raw-bits vector index))

(defun double-float-high-bits (double)
  "The high 32 bits of DOUBLE's IEEE 754 encoding, signed
   (SB-KERNEL:DOUBLE-FLOAT-HIGH-BITS). INTEGER-DECODE-FLOAT, the portable
   form, has no encoding for a NaN or an infinity."
  (sb-kernel:double-float-high-bits double))

(defun double-float-low-bits (double)
  "The low 32 bits of DOUBLE's IEEE 754 encoding, unsigned
   (SB-KERNEL:DOUBLE-FLOAT-LOW-BITS)."
  (sb-kernel:double-float-low-bits double))

(defun single-float-bits (single)
  "SINGLE's IEEE 754 encoding, signed 32 bits (SB-KERNEL:SINGLE-FLOAT-BITS)."
  (sb-kernel:single-float-bits single))

(defun make-double-float (high low)
  "The double whose IEEE 754 encoding is HIGH (signed 32 bits) and LOW
   (unsigned 32 bits) (SB-KERNEL:MAKE-DOUBLE-FLOAT)."
  (sb-kernel:make-double-float high low))

(defun make-single-float (bits)
  "The single float whose IEEE 754 encoding is BITS, signed 32 bits
   (SB-KERNEL:MAKE-SINGLE-FLOAT)."
  (sb-kernel:make-single-float bits))

(defun %make-ratio (numerator denominator)
  "The ratio NUMERATOR/DENOMINATOR, built as it is: the caller has them in
   lowest terms, DENOMINATOR above 1 (SB-KERNEL:%MAKE-RATIO). (/ N D), the
   portable form, takes a GCD a ratio."
  (sb-kernel:%make-ratio numerator denominator))

(defun %log10 (x)
  "The C library's log10 of the double X (SB-KERNEL:%LOG10): exact at the
   powers of ten, which (LOG X 10d0), the portable form, is not."
  (sb-kernel:%log10 x))

(defun dynamic-usage ()
  "Bytes of the collected heap in use, garbage included
   (SB-KERNEL:DYNAMIC-USAGE): the host guard's level. ROOM's printed
   report is the only exported form."
  (sb-kernel:dynamic-usage))

(define-symbol-macro *gc-epoch* sb-kernel::*gc-epoch*)

(defun current-sp ()
  "This thread's control stack pointer, a system-area pointer
   (SB-KERNEL:CURRENT-SP): the stack headroom check."
  (sb-kernel:current-sp))

(defun get-lisp-obj-address (object)
  "OBJECT's address (SB-KERNEL:GET-LISP-OBJ-ADDRESS), which a copying
   collection changes: a memo keyed on it must check the object it finds.
   An EQ hash table is the portable form, a hash a lookup."
  (sb-kernel:get-lisp-obj-address object))

(defun %fun-lambda-list (function)
  "FUNCTION's lambda list (was SB-KERNEL:%FUN-LAMBDA-LIST), by
   SB-INTROSPECT:FUNCTION-LAMBDA-LIST, the contrib's: the same list for a
   simple function, and an answer for a closure or a generic function too."
  (sb-introspect:function-lambda-list function))

;;; -------------------------------------------------------------- SB-SYS
;;; Raw pointers (part 2 of docs/sbcl-architecture/) and pinning (part 3),
;;; for read(2) straight into an octet vector and the stack's addresses.
;;; KEPT INTERNAL: SB-ALIEN works on alien values, not on a Lisp vector's
;;; storage, and CFFI, the portable form, is a library the engine does not
;;; load.

(declaim (inline sap+ sap-int vector-sap))

(defun sap+ (sap offset)
  "The system-area pointer OFFSET bytes past SAP (SB-SYS:SAP+)."
  (sb-sys:sap+ sap offset))

(defun sap-int (sap)
  "The address SAP holds, an integer (SB-SYS:SAP-INT)."
  (sb-sys:sap-int sap))

(defun vector-sap (vector)
  "The address of the unboxed VECTOR's first element (SB-SYS:VECTOR-SAP):
   valid only while VECTOR is pinned (WITH-PINNED-OBJECTS)."
  (sb-sys:vector-sap vector))

(defmacro with-pinned-objects ((&rest objects) &body body)
  "BODY with OBJECTS kept where they are by the collector
   (SB-SYS:WITH-PINNED-OBJECTS): free on x86-64, whose stack pins what it
   holds; a special binding on arm64."
  `(sb-sys:with-pinned-objects ,objects ,@body))

;;; --------------------------------------------------------------- SB-VM
;;; "internal: the default place to hide information about the hardware
;;; and data structure representations": the thread structure's control
;;; stack bounds (part 2 of docs/sbcl-architecture/), unexported. KEPT
;;; INTERNAL: no exported name gives a thread's stack bounds. The slot
;;; numbers are symbol macros, so a site folds them as it folded SBCL's.

(declaim (inline current-thread-offset-sap))

(defun current-thread-offset-sap (slot)
  "Word SLOT of this thread's thread structure, as a system-area pointer
   (SB-VM::CURRENT-THREAD-OFFSET-SAP)."
  (sb-vm::current-thread-offset-sap slot))

(define-symbol-macro thread-control-stack-start-slot sb-vm::thread-control-stack-start-slot)

(define-symbol-macro thread-control-stack-end-slot sb-vm::thread-control-stack-end-slot)

;;; ------------------------------------------------- MOVED IN THE WINDOW
;;; Names SBCL moved between packages inside the support window (internal record of 2026-12-08,
;;; decision of 2026-12-08): the public release loads on the latest SBCL and every
;;; release of the 12 months before it, so a name that moved has two homes
;;; at once. Each is looked up by name in each package that has held it,
;;; newest first, when the facade compiles: the wrapper's call is then a
;;; direct call of the running SBCL's function, and the one version test
;;; is here. The census records each home as a lookup, and the home a
;;; version lacks as optional (data/sbcl-dependence.sexp).
(defmacro %moved-call ((&rest lookups) &rest arguments)
  "A call, with ARGUMENTS, of the function the first of LOOKUPS names in
   this SBCL — each a (FIND-SYMBOL NAME PACKAGE) form, the newest home
   first — resolved at macroexpansion. An error at compile time when none
   does: the name has left every home the facade knows."
  (let ((symbol (loop for lookup in lookups
                      for s = (eval lookup)
                      when (and s (fboundp s)) return s)))
    (unless symbol
      (error "SBCL ~a has none of ~s as a function: a name moved again"
             (lisp-implementation-version) lookups))
    `(,symbol ,@arguments)))

(declaim (inline make-weak-vector weak-vector-p))

(defun make-weak-vector (length &key initial-element)
  "A SIMPLE-VECTOR of LENGTH whose entries the collector clears once
   nothing else holds them, each INITIAL-ELEMENT to begin with
   (SB-EXT:MAKE-WEAK-VECTOR to 2.6.10, SB-INT:MAKE-WEAK-VECTOR from
   2.6.11, which unexported it from SB-EXT). KEPT: no portable weak vector;
   a vector of weak pointers costs an object an entry."
  (%moved-call ((find-symbol "MAKE-WEAK-VECTOR" "SB-INT")
                (find-symbol "MAKE-WEAK-VECTOR" "SB-EXT"))
               length :initial-element initial-element))

(defun weak-vector-p (object)
  "Whether OBJECT is a weak vector (SB-EXT:WEAK-VECTOR-P to 2.6.10,
   SB-INT:WEAK-VECTOR-P from 2.6.11): internal record of 2026-12-07 R2's test that a cache is
   weak."
  (%moved-call ((find-symbol "WEAK-VECTOR-P" "SB-INT")
                (find-symbol "WEAK-VECTOR-P" "SB-EXT"))
               object))

;;; ------------------------------------------- EXTENSIONS NOT SB- SYMBOLS
;;; SBCL's hash-table extensions (internal record of 2026-12-09): MAKE-HASH-TABLE's keywords,
;;; which the census (it reads SB- tokens) does not see, and a named test.
;;; Each compiles, at a site that writes it whole, as the form the site wrote
;;; before, so SBCL compiles what it compiled before.

(declaim (inline make-hash-table*))

(defun make-hash-table* (&rest arguments)
  "MAKE-HASH-TABLE with SBCL's keywords, :WEAKNESS (:KEY :VALUE
   :KEY-AND-VALUE :KEY-OR-VALUE) and :SYNCHRONIZED, and a :TEST named by
   DEFINE-HASH-TABLE-TEST, beside the standard ones: on SBCL MAKE-HASH-TABLE
   itself. Inlined, for an APPLY (MAKE-RECORD-TABLE)."
  (apply #'make-hash-table arguments))

(define-compiler-macro make-hash-table* (&rest arguments)
  "A call written whole compiles as the MAKE-HASH-TABLE call it was before
   internal record of 2026-12-09, so SBCL's transforms of it apply unchanged."
  `(make-hash-table ,@arguments))

(defmacro define-hash-table-test (name hash-function)
  "Make NAME, a two-argument equality, a hash-table :TEST, hashed by
   HASH-FUNCTION: on SBCL the very SB-EXT:DEFINE-HASH-TABLE-TEST form (an
   extension, so not the facade's for upgrade's sake, but the implementation
   layer's since internal record of 2026-12-09)."
  `(sb-ext:define-hash-table-test ,name ,hash-function))

(declaim (inline make-mutex make-waitqueue condition-wait condition-broadcast
                 make-semaphore signal-semaphore wait-on-semaphore make-thread
                 thread-alive-p join-thread current-thread
                 make-mailbox send-message receive-message bytes-consed))

(defun make-mutex (&key name)
  "A mutex named NAME (SB-THREAD:MAKE-MUTEX). internal record of 2026-12-10: the threads, the
   mailbox and the heap's counters ANSI CL does not name, each the EXPORTED
   operator of SB-THREAD, SB-CONCURRENCY or SB-EXT, its keywords narrowed to
   those the engine passes."
  (sb-thread:make-mutex :name name))

(defmacro with-mutex ((mutex) &body body)
  "BODY with MUTEX held, released however BODY exits (SB-THREAD:WITH-MUTEX)."
  `(sb-thread:with-mutex (,mutex) ,@body))

(defun make-waitqueue (&key name)
  "A condition variable (SB-THREAD:MAKE-WAITQUEUE)."
  (sb-thread:make-waitqueue :name name))

(defun condition-wait (queue mutex &key timeout)
  "Release MUTEX, wait on QUEUE until notified or TIMEOUT seconds pass, take
   MUTEX again: true when notified, NIL on a time-out — and MUTEX HELD either
   way, as POSIX's pthread_cond_timedwait holds it (internal record of 2026-12-10, a control of
   data/host-differences.sexp `condition-wait-timeout-mutex'). SBCL's own
   (SB-THREAD:CONDITION-WAIT) returns NIL on a time-out WITHOUT the mutex, so
   it is taken here; CCL's backend gives the same contract."
  (or (sb-thread:condition-wait queue mutex :timeout timeout)
      (progn (unless (sb-thread:holding-mutex-p mutex)
               (sb-thread:grab-mutex mutex))
             nil)))

(defun condition-broadcast (queue)
  "Wake every thread waiting on QUEUE (SB-THREAD:CONDITION-BROADCAST)."
  (sb-thread:condition-broadcast queue))

(defun make-semaphore (&key (count 0) name)
  "A counting semaphore at COUNT (SB-THREAD:MAKE-SEMAPHORE)."
  (sb-thread:make-semaphore :count count :name name))

(defun signal-semaphore (semaphore &optional (n 1))
  "Add N to SEMAPHORE's count, waking waiters (SB-THREAD:SIGNAL-SEMAPHORE)."
  (sb-thread:signal-semaphore semaphore n))

(defun wait-on-semaphore (semaphore &key timeout)
  "Take one from SEMAPHORE's count, waiting while it is zero, at most TIMEOUT
   seconds when given: true, or NIL when it timed out
   (SB-THREAD:WAIT-ON-SEMAPHORE)."
  (sb-thread:wait-on-semaphore semaphore :timeout timeout))

(define-compiler-macro wait-on-semaphore (&rest arguments)
  "A call written whole compiles as the SB-THREAD call its site wrote: the
   engine's own call, (WAIT-ON-SEMAPHORE S), as before internal record of 2026-12-12 gave it a
   TIMEOUT, and a test's with :TIMEOUT as its site wrote it."
  `(sb-thread:wait-on-semaphore ,@arguments))

(defun make-thread (function &key name)
  "A new thread running FUNCTION (SB-THREAD:MAKE-THREAD)."
  (sb-thread:make-thread function :name name))

(define-compiler-macro make-thread (&rest arguments)
  "A call written whole compiles as the SB-THREAD call its site wrote: a test's
   thread made without a :NAME as before internal record of 2026-12-12 (the wrapper passes :NAME NIL);
   the engine's own call names its thread either way."
  `(sb-thread:make-thread ,@arguments))

(defun thread-alive-p (thread)
  "Whether THREAD has not yet finished (SB-THREAD:THREAD-ALIVE-P)."
  (sb-thread:thread-alive-p thread))

(defun join-thread (thread &key default timeout)
  "Wait for THREAD to finish, at most TIMEOUT seconds: its value, or DEFAULT
   (SB-THREAD:JOIN-THREAD)."
  (sb-thread:join-thread thread :default default :timeout timeout))

(define-compiler-macro join-thread (&rest arguments)
  "A call written whole compiles as the SB-THREAD call its site wrote, keys and
   all: the wrapper passes :DEFAULT always, and SB-THREAD:JOIN-THREAD signals for
   a thread that did not return normally only when no :DEFAULT is given (a test's
   bare (JOIN-THREAD TH), internal record of 2026-12-12). The engine's own call gives both keys."
  `(sb-thread:join-thread ,@arguments))

(defun current-thread ()
  "The running thread (SB-THREAD:*CURRENT-THREAD*)."
  sb-thread:*current-thread*)

(defmacro barrier ((kind) &body body)
  "A memory barrier of KIND (:read, :write, :memory ...) after BODY
   (SB-THREAD:BARRIER)."
  `(sb-thread:barrier (,kind) ,@body))

(defun make-mailbox (&key name)
  "A thread-safe FIFO of messages (SB-CONCURRENCY:MAKE-MAILBOX)."
  (sb-concurrency:make-mailbox :name name))

(defun send-message (mailbox message)
  "Put MESSAGE at the end of MAILBOX (SB-CONCURRENCY:SEND-MESSAGE)."
  (sb-concurrency:send-message mailbox message))

(defun receive-message (mailbox &key timeout)
  "The first message of MAILBOX, waiting at most TIMEOUT seconds for one:
   NIL when none came (SB-CONCURRENCY:RECEIVE-MESSAGE)."
  (sb-concurrency:receive-message mailbox :timeout timeout))

(defun bytes-consed ()
  "The bytes allocated since the image started (SB-EXT:GET-BYTES-CONSED)."
  (sb-ext:get-bytes-consed))

(defun full-gc ()
  "A full collection, then the finalizers it made due run, so what they
   cons is not counted in a later reading (SB-EXT:GC :FULL T,
   SB-KERNEL:RUN-PENDING-FINALIZERS). KEPT INTERNAL: the finalizers' run has
   no exported form."
  (sb-ext:gc :full t)
  (sb-kernel:run-pending-finalizers))

(declaim (inline unicode-age unicode-uppercase unicode-lowercase unicode-casefold
                 unicode-normalize unicode-cased-p unicode-case-ignorable-p
                 unicode-combining-class unicode-decimal-value))

;;; ---------------------------------------------------------- SB-UNICODE
;;; The host's Unicode (internal record of 2026-12-10, decision of 2026-12-10): the ORACLE of the engine's
;;; cross-check, text:owned-drift, and nothing else. The engine's own tables
;;; (the Unicode library, src/unicode/, and its stock ucd-pack) answer every Unicode question on every
;;; host, SBCL included; these answer the cross-check's "and what does SBCL
;;; say?", each SB-UNICODE's exported function.
(defun unicode-age (char)
  "The Unicode version CHAR was assigned in, (values MAJOR MINOR), or NIL
   (SB-UNICODE:AGE)."
  (sb-unicode:age char))

(defun unicode-uppercase (string)
  "STRING's full uppercase in the host's Unicode (SB-UNICODE:UPPERCASE)."
  (sb-unicode:uppercase string))

(defun unicode-lowercase (string)
  "STRING's full lowercase in the host's Unicode (SB-UNICODE:LOWERCASE)."
  (sb-unicode:lowercase string))

(defun unicode-casefold (string)
  "STRING's full case folding in the host's Unicode (SB-UNICODE:CASEFOLD)."
  (sb-unicode:casefold string))

(defun unicode-normalize (string form)
  "STRING in normalization FORM (:nfc :nfd :nfkc :nfkd) in the host's
   Unicode (SB-UNICODE:NORMALIZE-STRING)."
  (sb-unicode:normalize-string string form))

(defun unicode-cased-p (char)
  "Whether CHAR is Cased in the host's Unicode, T or NIL (SB-UNICODE:CASED-P)."
  (and (sb-unicode:cased-p char) t))

(defun unicode-case-ignorable-p (char)
  "Whether CHAR is Case_Ignorable in the host's Unicode, T or NIL
   (SB-UNICODE:CASE-IGNORABLE-P)."
  (and (sb-unicode:case-ignorable-p char) t))

(defun unicode-combining-class (char)
  "CHAR's canonical combining class in the host's Unicode
   (SB-UNICODE:COMBINING-CLASS)."
  (sb-unicode:combining-class char))

(defun unicode-general-category (char)
  "CHAR's general category in the host's Unicode as the engine writes it,
   the two-letter string (\"Nd\", \"Cn\"); SB-UNICODE:GENERAL-CATEGORY
   answers the keyword :ND."
  (string-capitalize (symbol-name (sb-unicode:general-category char))))

(defun unicode-decimal-value (char)
  "CHAR's decimal digit value (0-9) in the host's Unicode, or NIL
   (SB-UNICODE:DECIMAL-VALUE)."
  (sb-unicode:decimal-value char))

(defun unicode-numeric-value (char)
  "CHAR's Numeric_Value in the host's Unicode, a rational, or NIL
   (SB-UNICODE:NUMERIC-VALUE): owned-drift's oracle for the pack's
   numeric-value table (internal record of 2026-12-11)."
  (sb-unicode:numeric-value char))

;;; ------------------------------------------- DOM AND XPATH'S OWN (internal record of 2026-12-12)
;;; The names the DOM and XPath reached in SBCL's packages outside this
;;; layer until internal record of 2026-12-12 (decision of 2026-12-12), moved here so Clozure CL reads
;;; their files. Each wrapper is the very form its site wrote — an inlined
;;; function, a macro, a symbol macro — so SBCL compiles what it compiled
;;; (internal record of 2026-12-12's identity runs: the sites' expansions and disassembly
;;; before and after). Mostly SB-EXT, SBCL's documented extensions: kept for
;;; the second backend's sake, not the upgrade's.
(declaim (inline hash-table-weakness hash-table-synchronized-p dynamic-space-size
                 bytes-consed-between-gcs gc make-weak-pointer
                 float-nan-p float-infinity-p primitive-object-size native-namestring
                 md5sum-sequence))

(defun hash-table-weakness (table)
  "TABLE's weakness, NIL or one of :KEY :VALUE :KEY-AND-VALUE :KEY-OR-VALUE
   (SB-EXT:HASH-TABLE-WEAKNESS): what a copy of TABLE asks MAKE-HASH-TABLE*
   for (internal record of 2026-12-11 R2)."
  (sb-ext:hash-table-weakness table))

(defun hash-table-synchronized-p (table)
  "Whether TABLE was made :SYNCHRONIZED (SB-EXT:HASH-TABLE-SYNCHRONIZED-P):
   what a copy of TABLE asks MAKE-HASH-TABLE* for (internal record of 2026-12-11 R2)."
  (sb-ext:hash-table-synchronized-p table))

(defmacro with-locked-hash-table ((table) &body body)
  "BODY with TABLE's own lock held, so a compound operation on a
   synchronized table is atomic (SB-EXT:WITH-LOCKED-HASH-TABLE)."
  `(sb-ext:with-locked-hash-table (,table) ,@body))

(defun dynamic-space-size ()
  "The bytes the heap may grow to, --dynamic-space-size
   (SB-EXT:DYNAMIC-SPACE-SIZE): the host guard's lines are its halves."
  (sb-ext:dynamic-space-size))

(defun bytes-consed-between-gcs ()
  "The bytes allocated between two collections, the nursery
   (SB-EXT:BYTES-CONSED-BETWEEN-GCS): the host guard's margin."
  (sb-ext:bytes-consed-between-gcs))

(defun gc (&key full (gen 0))
  "A collection, of every generation when FULL, else of generation GEN and
   those below it (SB-EXT:GC): the host guard's own, whose finalizers are not
   run (FULL-GC runs them)."
  (sb-ext:gc :full full :gen gen))

(define-compiler-macro gc (&rest arguments)
  "A call written whole compiles as the SB-EXT call its site wrote: the host
   guard's (GC :FULL T) as before internal record of 2026-12-12 gave it GEN, a test's (GC :GEN 2)
   or bare (GC) as its site wrote it."
  `(sb-ext:gc ,@arguments))

(define-symbol-macro *after-gc-hooks* sb-ext:*after-gc-hooks*)

(defmacro atomic-incf (place &optional (diff nil diff-p))
  "PLACE, a fixnum in a CAR, CDR, SVREF or structure slot, incremented by
   DIFF (1) atomically; the OLD value (SB-EXT:ATOMIC-INCF)."
  `(sb-ext:atomic-incf ,place ,@(and diff-p (list diff))))

(defmacro atomic-decf (place &optional (diff nil diff-p))
  "PLACE decremented by DIFF (1) atomically, as ATOMIC-INCF; the OLD value
   (SB-EXT:ATOMIC-DECF)."
  `(sb-ext:atomic-decf ,place ,@(and diff-p (list diff))))

(defmacro declaim-always-bound (&rest names)
  "Declaim the special variables NAMES never unbound, so a read of one
   carries no unbound check (SB-EXT:ALWAYS-BOUND)."
  `(declaim (sb-ext:always-bound ,@names)))

(defun make-weak-pointer (object)
  "A weak pointer to OBJECT, which the collector clears once nothing else
   holds OBJECT (SB-EXT:MAKE-WEAK-POINTER)."
  (sb-ext:make-weak-pointer object))

(defun float-nan-p (float)
  "Whether the float FLOAT is a NaN (SB-EXT:FLOAT-NAN-P)."
  (sb-ext:float-nan-p float))

(defun float-infinity-p (float)
  "Whether the float FLOAT is an infinity, either sign
   (SB-EXT:FLOAT-INFINITY-P)."
  (sb-ext:float-infinity-p float))

(defun primitive-object-size (object)
  "The bytes OBJECT itself occupies in the heap, its header and data, not
   what it points to (SB-EXT:PRIMITIVE-OBJECT-SIZE)."
  (sb-ext:primitive-object-size object))

(define-compiler-macro primitive-object-size (object)
  "A call written whole compiles as the SB-EXT call its site wrote before
   internal record of 2026-12-12: inlined, the wrapper moved one register reload in a caller's sum
   (%storage-bytes, internal record of 2026-12-12's identity run)."
  `(sb-ext:primitive-object-size ,object))

(defun native-namestring (pathname &key as-file)
  "PATHNAME as the operating system spells it, no Lisp escapes; AS-FILE, a
   directory's without its slash (SB-EXT:NATIVE-NAMESTRING)."
  (sb-ext:native-namestring pathname :as-file as-file))

(defun md5sum-sequence (octets)
  "The MD5 digest of the octet vector OCTETS, 16 octets (SB-MD5:MD5SUM-SEQUENCE).
   sb-md5 is a contrib the engine does not otherwise load: required when a
   digest is asked for (RFC 5147's md5= integrity check)."
  (progn (require :sb-md5)
         (uiop:symbol-call :sb-md5 :md5sum-sequence octets)))

(define-compiler-macro md5sum-sequence (octets)
  "A call written whole compiles as the form its site wrote before internal record of 2026-12-12, the
   module required BEFORE OCTETS is evaluated (the inlined function evaluates
   its argument first: internal record of 2026-12-12's identity run)."
  `(progn (require :sb-md5)
          (uiop:symbol-call :sb-md5 :md5sum-sequence ,octets)))

(defun function-lambda-list (function)
  "FUNCTION's lambda list (SB-INTROSPECT:FUNCTION-LAMBDA-LIST): %FUN-LAMBDA-LIST's
   answer, under SBCL's own name."
  (sb-introspect:function-lambda-list function))

(define-compiler-macro function-lambda-list (function)
  "A call written whole compiles as the SB-INTROSPECT call its site wrote before
   internal record of 2026-12-12: inlined, the wrapper laid a caller's branch out otherwise
   (%cl-function-accepts-arity-p, internal record of 2026-12-12's identity run)."
  `(sb-introspect:function-lambda-list ,function))

(define-symbol-macro +shrinks-in-place+ t)

(defmacro re-exported (name symbol)
  "Assert, when this file loads, that the interface's NAME is SYMBOL, the
   implementation's own symbol interface.lisp imports (internal record of 2026-12-12): the
   census's record of the name, and a check that the import did not drift."
  `(assert (eq ',name ',symbol)))

(re-exported fundamental-character-input-stream sb-gray:fundamental-character-input-stream)

(re-exported stream-read-char sb-gray:stream-read-char)

(re-exported class-precedence-list sb-mop:class-precedence-list)

(re-exported class-slots sb-mop:class-slots)

(re-exported slot-definition-name sb-mop:slot-definition-name)

;;; ------------------------------------------------- A STORE'S VALUE (internal record of 2026-12-12)
;;; Not an SBCL name: a SETF whose value its caller uses, which another
;;; implementation compiles wrongly (ccl.lisp). Here it is CL:SETF itself,
;;; the site's own form, so SBCL compiles every site as it did.
(defmacro setf-value (&rest pairs)
  "EQUAL: (SETF . PAIRS), its value the last new value. For a SETF whose
   value the caller uses, of a place in a specialised array (Clozure CL's
   form returns that value through a variable: data/host-differences.sexp
   ccl-arm64-store-value)."
  `(setf ,@pairs))

;;; internal record of 2026-12-12: the test system's and the umbrella's names from SBCL's
;;; extension and contrib packages, imported by interface.lisp: each
;;; host:NAME is SBCL's own symbol, so a site compiles as it did.
(re-exported fundamental-character-output-stream sb-gray:fundamental-character-output-stream)

(re-exported fundamental-binary-output-stream sb-gray:fundamental-binary-output-stream)

(re-exported stream-write-char sb-gray:stream-write-char)

(re-exported stream-write-byte sb-gray:stream-write-byte)

(re-exported stream-write-sequence sb-gray:stream-write-sequence)

(re-exported class-direct-subclasses sb-mop:class-direct-subclasses)

(re-exported specializer-direct-methods sb-mop:specializer-direct-methods)

(re-exported method-generic-function sb-mop:method-generic-function)

(re-exported generic-function-name sb-mop:generic-function-name)

(re-exported string-to-octets sb-ext:string-to-octets)

(re-exported octets-to-string sb-ext:octets-to-string)

(re-exported without-package-locks sb-ext:without-package-locks)

(re-exported with-timeout sb-ext:with-timeout)

(re-exported timeout sb-ext:timeout)

(re-exported seed-random-state sb-ext:seed-random-state)

(re-exported symbol-global-value sb-ext:symbol-global-value)

(re-exported *runtime-pathname* sb-ext:*runtime-pathname*)

(re-exported *core-pathname* sb-ext:*core-pathname*)

(re-exported *gc-run-time* sb-ext:*gc-run-time*)

(re-exported run-program sb-ext:run-program)

(re-exported process-alive-p sb-ext:process-alive-p)

(re-exported process-wait sb-ext:process-wait)

(re-exported process-kill sb-ext:process-kill)

(re-exported search-roots sb-ext:search-roots)

(re-exported double-float-positive-infinity sb-ext:double-float-positive-infinity)

(re-exported double-float-negative-infinity sb-ext:double-float-negative-infinity)

(re-exported thread-yield sb-thread:thread-yield)

(re-exported thread-name sb-thread:thread-name)

(re-exported list-all-threads sb-thread:list-all-threads)

(re-exported getenv sb-posix:getenv)

(re-exported setenv sb-posix:setenv)

(re-exported unsetenv sb-posix:unsetenv)

#-win32
(re-exported symlink sb-posix:symlink)

(unless (fboundp 'symlink)
  ;; internal record of 2026-12-16 (internal record of 2026-12-15 E6): SBCL for Windows's sb-posix has no SYMLINK,
  ;; and interface.lisp's import of it stopped the engine loading there at
  ;; all. The engine never makes a link; tests do, to build a sandbox escape.
  ;; Where sb-posix lacks it, HOST:SYMLINK is this refusal, named: a test that
  ;; needs a link asks the harness first (tools/harness-os.lisp,
  ;; SYMBOLIC-LINKS-SUPPORTED-P). A form read on every system — a #+win32
  ;; definition is a form the structure editors cannot reach from a POSIX
  ;; image; elsewhere SYMLINK is SB-POSIX's, bound, and this does nothing.
  (setf (fdefinition 'symlink)
        (lambda (old new)
          (error "host:symlink ~a ~a: symbolic links are not available in this SBCL (no sb-posix:symlink)"
                 old new))))

(re-exported unlink sb-posix:unlink)

(re-exported find-function-callees sb-introspect:find-function-callees)

(re-exported find-function-callers sb-introspect:find-function-callers)

(re-exported general-category sb-unicode:general-category)

(re-exported weak-pointer-value sb-ext:weak-pointer-value)

;;; ---------------------------------------------- internal record of 2026-12-12: internal names
;;; What the test system reached in SBCL's implementation packages: each an
;;; inlined wrapper (or a type, a constant), and a compiler macro writing the
;;; site's own SBCL call, so a call written whole compiles as it did
;;; (internal record of 2026-12-12's finding: an inlined wrapper alone is not always the same code).
(deftype character-decoding-error ()
  "A decoder's refusal of ill-formed input (SB-INT:CHARACTER-DECODING-ERROR)."
  'sb-int:character-decoding-error)

(declaim (inline find-defstruct-description dd-slots dsd-name dsd-accessor-name
                 dsd-type dsd-default %fun-name scrub-control-stack))

(defun find-defstruct-description (name)
  "The structure NAME's description (SB-KERNEL:FIND-DEFSTRUCT-DESCRIPTION)."
  (sb-kernel:find-defstruct-description name))

(define-compiler-macro find-defstruct-description (name)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:find-defstruct-description ,name))

(defun dd-slots (description)
  "A structure description's slot descriptions (SB-KERNEL:DD-SLOTS)."
  (sb-kernel:dd-slots description))

(define-compiler-macro dd-slots (description)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:dd-slots ,description))

(defun dsd-name (slot)
  "A slot description's name (SB-KERNEL:DSD-NAME)."
  (sb-kernel:dsd-name slot))

(define-compiler-macro dsd-name (slot)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:dsd-name ,slot))

(defun dsd-accessor-name (slot)
  "A slot description's accessor (SB-KERNEL:DSD-ACCESSOR-NAME)."
  (sb-kernel:dsd-accessor-name slot))

(define-compiler-macro dsd-accessor-name (slot)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:dsd-accessor-name ,slot))

(defun dsd-type (slot)
  "A slot description's declared type (SB-KERNEL:DSD-TYPE)."
  (sb-kernel:dsd-type slot))

(define-compiler-macro dsd-type (slot)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:dsd-type ,slot))

(defun dsd-default (slot)
  "A slot description's default form (SB-KERNEL:DSD-DEFAULT)."
  (sb-kernel:dsd-default slot))

(define-compiler-macro dsd-default (slot)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:dsd-default ,slot))

(defun %fun-name (function)
  "A function object's name (SB-KERNEL:%FUN-NAME)."
  (sb-kernel:%fun-name function))

(define-compiler-macro %fun-name (function)
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:%fun-name ,function))

(defun scrub-control-stack ()
  "Zero the control stack below the current frame, so a dead reference there
   keeps nothing alive (SB-SYS:SCRUB-CONTROL-STACK)."
  (sb-sys:scrub-control-stack))

(define-compiler-macro scrub-control-stack ()
  "A call written whole compiles as its site's SB-SYS call (internal record of 2026-12-12)."
  `(sb-sys:scrub-control-stack))

(declaim (inline run-pending-finalizers))

(defun run-pending-finalizers ()
  "Run, on this thread, the post-collection work the last collection queued:
   the after-GC hooks and the finalizers (SB-KERNEL:RUN-PENDING-FINALIZERS).
   FULL-GC is a collection and this."
  (sb-kernel:run-pending-finalizers))

(define-compiler-macro run-pending-finalizers ()
  "A call written whole compiles as its site's SB-KERNEL call (internal record of 2026-12-12)."
  `(sb-kernel:run-pending-finalizers))

(defconstant +find-symbol-function-name+ 'sb-impl::%find-symbol
  "The name of the reader's internal symbol lookup, which FIND-SYMBOL and
   INTERN reach (SB-IMPL::%FIND-SYMBOL): a test counts its calls.")

;;; ---------------------------- internal record of 2026-12-12: each wrapper the tests reach, whole
;;; The test system's sites moved here call the wrappers above. Inlined, a
;;; wrapper binds its arguments and passes its defaults, and SBCL lays the
;;; caller out otherwise (internal record of 2026-12-12's identity run: stack slots permuted). A
;;; compiler macro writing SBCL's own call makes every call written whole
;;; compile as its site wrote it; the engine's callers of these wrappers were
;;; compiled with and without them, and are the same. MAKE-SEMAPHORE,
;;; SIGNAL-SEMAPHORE, UNICODE-AGE and UNICODE-NORMALIZE have none: the engine's
;;; callers compile otherwise without the inlined form (a default passed, an
;;; order), and the engine keeps its code; their test callers pass a default.
(define-compiler-macro encapsulate (name type function)
  "A call written whole compiles as the SB-INT:ENCAPSULATE call its site wrote (internal record of 2026-12-12)."
  `(sb-int:encapsulate ,name ,type ,function))

(define-compiler-macro unencapsulate (name type)
  "A call written whole compiles as the SB-INT:UNENCAPSULATE call its site wrote (internal record of 2026-12-12)."
  `(sb-int:unencapsulate ,name ,type))

(define-compiler-macro encapsulated-p (name type)
  "A call written whole compiles as the SB-INT:ENCAPSULATED-P call its site wrote (internal record of 2026-12-12)."
  `(sb-int:encapsulated-p ,name ,type))

(define-compiler-macro bytes-consed ()
  "A call written whole compiles as the SB-EXT:GET-BYTES-CONSED call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:get-bytes-consed))

(define-compiler-macro dynamic-usage ()
  "A call written whole compiles as the SB-KERNEL:DYNAMIC-USAGE call its site wrote (internal record of 2026-12-12)."
  `(sb-kernel:dynamic-usage))

(define-compiler-macro %array-data (array)
  "A call written whole compiles as the SB-KERNEL:%ARRAY-DATA call its site wrote (internal record of 2026-12-12)."
  `(sb-kernel:%array-data ,array))

(define-compiler-macro make-double-float (high low)
  "A call written whole compiles as the SB-KERNEL:MAKE-DOUBLE-FLOAT call its site wrote (internal record of 2026-12-12)."
  `(sb-kernel:make-double-float ,high ,low))

(define-compiler-macro make-single-float (bits)
  "A call written whole compiles as the SB-KERNEL:MAKE-SINGLE-FLOAT call its site wrote (internal record of 2026-12-12)."
  `(sb-kernel:make-single-float ,bits))

(define-compiler-macro make-weak-pointer (object)
  "A call written whole compiles as the SB-EXT:MAKE-WEAK-POINTER call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:make-weak-pointer ,object))

(define-compiler-macro hash-table-synchronized-p (table)
  "A call written whole compiles as the SB-EXT:HASH-TABLE-SYNCHRONIZED-P call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:hash-table-synchronized-p ,table))

(define-compiler-macro dynamic-space-size ()
  "A call written whole compiles as the SB-EXT:DYNAMIC-SPACE-SIZE call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:dynamic-space-size))

(define-compiler-macro bytes-consed-between-gcs ()
  "A call written whole compiles as the SB-EXT:BYTES-CONSED-BETWEEN-GCS call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:bytes-consed-between-gcs))

(define-compiler-macro float-nan-p (float)
  "A call written whole compiles as the SB-EXT:FLOAT-NAN-P call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:float-nan-p ,float))

(define-compiler-macro float-infinity-p (float)
  "A call written whole compiles as the SB-EXT:FLOAT-INFINITY-P call its site wrote (internal record of 2026-12-12)."
  `(sb-ext:float-infinity-p ,float))

(define-compiler-macro unix-getpid ()
  "A call written whole compiles as the SB-POSIX:GETPID call its site wrote (internal record of 2026-12-12)."
  `(sb-posix:getpid))

(define-compiler-macro make-mutex (&rest arguments)
  "A call written whole compiles as the SB-THREAD:MAKE-MUTEX call its site wrote (internal record of 2026-12-12)."
  `(sb-thread:make-mutex ,@arguments))

(define-compiler-macro current-thread ()
  "A call written whole compiles as the variable its site read, SB-THREAD:*CURRENT-THREAD*
   (internal record of 2026-12-12)."
  'sb-thread:*current-thread*)

;;; ----------------------------------------------------- internal record of 2026-12-12: the map key
(defun equal-hash (object)
  "An EQUAL-consistent hash of OBJECT, a non-negative fixnum, that spreads
   short strings: the XDM map key's (SAME-KEY-HASH). SBCL's SXHASH reads
   every character of a string, so it is SXHASH here."
  (sxhash object))

(define-compiler-macro equal-hash (object)
  "A call written whole compiles as the SXHASH call its site wrote (internal record of 2026-12-12)."
  `(sxhash ,object))

;;; ------------------------------------- internal record of 2026-12-13: a stream another thread uses
(defun open-shared (filespec &rest options)
  "OPEN FILESPEC with OPTIONS for a stream that a thread other than this one
   reads or closes (the streaming parse's window, read by its producer
   thread). SBCL's file streams belong to no thread, so it is OPEN here."
  (apply #'open filespec options))

(define-compiler-macro open-shared (filespec &rest options)
  "A call written whole compiles as the OPEN call its site wrote (internal record of 2026-12-13)."
  `(open ,filespec ,@options))

;;; ------------------------------------------- internal record of 2026-12-13: the environment's names
(defun posix-environ ()
  "The process's environment, a list of `NAME=VALUE' strings (SB-EXT:POSIX-ENVIRON)."
  (sb-ext:posix-environ))

(define-compiler-macro posix-environ ()
  "A call written whole compiles as the SB-EXT:POSIX-ENVIRON call its site wrote (internal record of 2026-12-13)."
  `(sb-ext:posix-environ))

;;; ---------------------------------------- internal record of 2026-12-13: the working directory
(defun default-directory ()
  "The working directory, an absolute pathname: the base of a relative path or
   URI. SBCL's *DEFAULT-PATHNAME-DEFAULTS* starts as it, so it is that here."
  *default-pathname-defaults*)

(define-compiler-macro default-directory ()
  "A call written whole compiles as the variable its site read, *DEFAULT-PATHNAME-DEFAULTS*
   (internal record of 2026-12-13)."
  '*default-pathname-defaults*)
