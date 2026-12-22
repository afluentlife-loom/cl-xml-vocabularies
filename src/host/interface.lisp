;;;; src/host/interface.lisp — CL-XML-VOCABULARIES/HOST's INTERFACE: the
;;;; package every implementation's backend defines (internal record of 2026-12-09, decision of 2026-12-09).
;;;;
;;;; WHY HERE. The facade began as SBCL's alone (src/host/facade.lisp,
;;;; internal record of 2026-12-06). A second implementation needs the same names with its own
;;;; definitions, so the package — the names the engine may call, as
;;;; `host:NAME' through its local nickname — is written once, here, and each
;;;; backend defines every one of them: facade.lisp for SBCL (unchanged but
;;;; for this defpackage, moved here as it was), ccl.lisp for Clozure CL.
;;;; ASDF loads this file everywhere and the backend by :IF-FEATURE.
;;;;
;;;; A backend defines each name as its implementation's EQUAL, a PORTABLE
;;;; form (its cost named in the docstring), or a REFUSAL: a call that
;;;; signals UNSUPPORTED naming the name, so a feature an implementation
;;;; lacks fails with a sentence, not an undefined function
;;;; (docs/design/ccl-compatibility-layer.md).

(defpackage #:cl-xml-vocabularies/host
  (:use #:cl)
  ;; No nickname. The package's name until internal record of 2026-12-09 (decision of 2026-12-09),
  ;; CL-XML-VOCABULARIES/SBCL, was kept as a nickname for one release, with
  ;; the engine packages' local nickname SBCL and the system
  ;; cl-xml-vocabularies/sbcl: shipped in 0.1.0, REMOVED IN 0.2.0 (internal record of 2026-12-14).
  ;; Code writes host:NAME or CL-XML-VOCABULARIES/HOST:NAME.
  ;; The MOP and Gray streams (internal record of 2026-12-12, decision of 2026-12-12): the implementation's
  ;; OWN symbols, imported here and exported below, so a site written
  ;; host:NAME reads the very symbol it read before — a class it subclasses
  ;; and a generic function it adds a method to are the implementation's.
  ;; Each backend names its imports in a RE-EXPORTED form, the census's
  ;; record of them and a check that they did not drift.
  #+sbcl (:import-from #:sb-gray #:fundamental-character-input-stream #:stream-read-char
                       #:fundamental-character-output-stream #:fundamental-binary-output-stream
                       #:stream-write-char #:stream-write-byte #:stream-write-sequence)
  #+sbcl (:import-from #:sb-mop #:class-precedence-list #:class-slots #:slot-definition-name
                       #:class-direct-subclasses #:specializer-direct-methods
                       #:method-generic-function #:generic-function-name)
  #+ccl (:import-from #:ccl #:fundamental-character-input-stream #:stream-read-char
                      #:fundamental-character-output-stream #:fundamental-binary-output-stream
                      #:stream-write-char #:stream-write-byte
                      #:class-precedence-list #:class-slots #:slot-definition-name
                      #:class-direct-subclasses #:specializer-direct-methods
                      #:method-generic-function #:generic-function-name)
  ;; The test system's and the umbrella's names from SBCL's extension and
  ;; contrib packages (internal record of 2026-12-12): imported the same way, so on SBCL each
  ;; host:NAME is the very symbol its site wrote and compiles as it did; the
  ;; CCL backend defines its own. Internal packages' names stay facade.lisp's.
  #+sbcl (:import-from #:sb-ext #:string-to-octets #:octets-to-string
                       #:without-package-locks #:with-timeout #:timeout #:seed-random-state
                       #:symbol-global-value #:*runtime-pathname* #:*core-pathname*
                       #:*gc-run-time* #:run-program #:process-alive-p #:process-wait
                       #:process-kill #:search-roots
                       #:double-float-positive-infinity #:double-float-negative-infinity
                       ;; internal record of 2026-12-12's wrapper until internal record of 2026-12-12: a test counts live
                       ;; pointers with (COUNT-IF #'WEAK-POINTER-VALUE ...), a
                       ;; function object no inlining reaches, so SBCL's own
                       #:weak-pointer-value)
  #+sbcl (:import-from #:sb-thread #:thread-yield #:thread-name #:list-all-threads)
  #+sbcl (:import-from #:sb-posix #:getenv #:setenv #:unsetenv #:unlink)
  ;; SBCL for Windows's sb-posix has no SYMLINK (internal record of 2026-12-15 E6: the engine
  ;; did not load there); facade.lisp defines HOST:SYMLINK there, a refusal
  #+(and sbcl (not win32)) (:import-from #:sb-posix #:symlink)
  #+sbcl (:import-from #:sb-introspect #:find-function-callees #:find-function-callers)
  #+sbcl (:import-from #:sb-unicode #:general-category)
  (:export
   ;; SB-UNIX: the system calls (sb-posix where it serves)
   #:unix-open #:unix-fstat #:unix-read #:unix-close #:unix-mkdir #:unix-getpid
   #:o_rdonly #:s-ifmt #:s-ifreg #:eexist
   ;; SB-DI: the debugger's frames
   #:top-frame #:frame-down #:frame-debug-fun #:debug-fun-name
   ;; SB-PCL: CLOS's conditions
   #:no-applicable-method-error
   ;; SB-KERNEL: the control stack's guard page met (internal record of 2026-12-15)
   #:control-stack-exhausted
   ;; SB-INT: wrappers, the global database, external formats, errno text,
   ;; the floating-point modes
   #:encapsulate #:encapsulated-p #:unencapsulate #:info #:get-external-format
   #:strerror #:with-float-traps-masked
   ;; SB-IMPL: the reader's backquote state, the build's internal features
   ;; (the printer's float digits went with internal record of 2026-12-08: the engine owns them,
   ;; xnum's %SHORTEST-FLOAT-DIGITS)
   #:*backquote-depth* #:with-backquote-depth
   #:+internal-features+
   ;; SB-KERNEL: array headers and raw words, float bits, ratios, log10,
   ;; the heap and the stack, object addresses, lambda lists
   #:%array-available-elements #:%array-data #:%array-displaced-p
   #:%array-fill-pointer #:with-array-data #:%vector-raw-bits
   #:%shrink-vector #:%set-array-dimension
   #:double-float-high-bits #:double-float-low-bits #:single-float-bits
   #:make-double-float #:make-single-float #:%make-ratio #:%log10
   #:dynamic-usage #:*gc-epoch* #:current-sp #:get-lisp-obj-address
   #:%fun-lambda-list
   ;; SB-SYS: raw pointers and pinning
   #:sap+ #:sap-int #:vector-sap #:with-pinned-objects
   ;; SB-VM: the thread structure's stack bounds
   #:current-thread-offset-sap #:thread-control-stack-start-slot
   #:thread-control-stack-end-slot
   ;; moved inside the support window (internal record of 2026-12-08): weak vectors,
   ;; SB-EXT's to 2.6.10, SB-INT's from 2.6.11
   #:make-weak-vector #:weak-vector-p
   ;; the interface's own (internal record of 2026-12-09): what a backend signals for a name
   ;; its implementation has no equal of
   #:unsupported
   ;; SBCL's hash-table extensions (internal record of 2026-12-09): MAKE-HASH-TABLE's :WEAKNESS
   ;; and :SYNCHRONIZED keywords, which are not SB- symbols, and a named test
   #:make-hash-table* #:define-hash-table-test
   ;; SB-THREAD (internal record of 2026-12-10): the threads the standard does not name — a
   ;; mutex, a waitqueue, a semaphore, a thread, a memory barrier
   #:make-mutex #:with-mutex #:make-waitqueue #:condition-wait #:condition-broadcast
   #:make-semaphore #:signal-semaphore #:wait-on-semaphore
   #:make-thread #:thread-alive-p #:join-thread #:current-thread #:barrier
   ;; SB-CONCURRENCY (internal record of 2026-12-10): a mailbox, the DOM's stream source's queue
   #:make-mailbox #:send-message #:receive-message
   ;; SB-EXT / SB-KERNEL (internal record of 2026-12-10): the heap's bytes consed, a full
   ;; collection with its finalizers run
   #:bytes-consed #:full-gc
   ;; SB-UNICODE (internal record of 2026-12-10, decision of 2026-12-10): the HOST's Unicode answers, the
   ;; oracle of the engine's cross-check (text:owned-drift) and nothing
   ;; else — the engine's own tables answer every Unicode question, on
   ;; every host; a backend with no Unicode database refuses each
   #:unicode-age #:unicode-uppercase #:unicode-lowercase #:unicode-casefold
   #:unicode-normalize #:unicode-cased-p #:unicode-case-ignorable-p
   #:unicode-combining-class #:unicode-general-category #:unicode-decimal-value
   ;; Numeric_Value, the oracle of the pack's numeric-value table (internal record of 2026-12-11)
   #:unicode-numeric-value
   ;; internal record of 2026-12-12 (decision of 2026-12-12): what the DOM and XPath reached in SBCL's
   ;; packages outside this layer, so Clozure CL reads their files. SB-EXT's
   ;; memory guard — the heap's size, the nursery, a collection, the hook
   ;; after one, atomic counters, a variable never unbound — a table's kind
   ;; and its lock, a named test's site, weak pointers, the float classes,
   ;; an object's size, a native namestring; SB-MD5's digest
   #:hash-table-weakness #:hash-table-synchronized-p #:with-locked-hash-table
   #:dynamic-space-size #:bytes-consed-between-gcs #:gc #:*after-gc-hooks*
   #:atomic-incf #:atomic-decf #:declaim-always-bound
   #:make-weak-pointer #:weak-pointer-value #:float-nan-p #:float-infinity-p
   #:primitive-object-size #:native-namestring #:md5sum-sequence
   ;; SB-INTROSPECT's, a call written whole compiled as it was (%FUN-LAMBDA-LIST,
   ;; inlined, laid one caller's branch out otherwise: internal record of 2026-12-12's identity run)
   #:function-lambda-list
   ;; whether %SHRINK-VECTOR trims in place, so the column trim copies where
   ;; it does not (internal record of 2026-12-12)
   #:+shrinks-in-place+
   ;; the MOP and Gray streams, imported above (internal record of 2026-12-12)
   #:fundamental-character-input-stream #:stream-read-char
   #:class-precedence-list #:class-slots #:slot-definition-name
   ;; internal record of 2026-12-12: what the test system and the umbrella reached in SBCL's
   ;; packages outside this layer, so Clozure CL reads cl-xml-vocabularies/test.
   ;; Gray output streams and the MOP's graph, imported above
   #:fundamental-character-output-stream #:fundamental-binary-output-stream
   #:stream-write-char #:stream-write-byte #:stream-write-sequence
   #:class-direct-subclasses #:specializer-direct-methods
   #:method-generic-function #:generic-function-name
   ;; SB-EXT's, imported above: octets, package locks, a time bound, a seeded
   ;; generator, a global value, the image's own files, the collector's time,
   ;; a child process, the heap's roots, the double infinities
   #:string-to-octets #:octets-to-string #:without-package-locks
   #:with-timeout #:timeout #:seed-random-state #:symbol-global-value
   #:*runtime-pathname* #:*core-pathname* #:*gc-run-time*
   #:run-program #:process-alive-p #:process-wait #:process-kill #:search-roots
   #:double-float-positive-infinity #:double-float-negative-infinity
   ;; SB-THREAD's, SB-POSIX's, SB-INTROSPECT's, SB-UNICODE's, imported above
   #:thread-yield #:thread-name #:list-all-threads
   #:getenv #:setenv #:unsetenv #:symlink #:unlink
   #:find-function-callees #:find-function-callers
   #:general-category
   ;; SB-INT's, SB-KERNEL's, SB-SYS's and SB-IMPL's, facade.lisp's wrappers:
   ;; a decoding error's type, a structure's slots, a function's name, the
   ;; stack scrubbed, the reader's symbol lookup named
   #:character-decoding-error
   #:find-defstruct-description #:dd-slots #:dsd-name #:dsd-accessor-name
   #:dsd-type #:dsd-default #:%fun-name #:scrub-control-stack #:run-pending-finalizers
   #:+find-symbol-function-name+
   ;; a SETF whose value the caller uses (internal record of 2026-12-12): CL:SETF on SBCL; on
   ;; Clozure CL the stored value returned through a variable, since ARM
   ;; CCL 1.14 compiles a specialised store's value, used as another
   ;; specialised store's new value, in the wrong representation
   ;; (data/host-differences.sexp ccl-arm64-store-value)
   #:setf-value
   ;; internal record of 2026-12-12: an EQUAL-consistent hash that spreads short strings, the
   ;; XDM map key's (SXHASH itself on SBCL; CCL's SXHASH of a short string
   ;; collides, data/host-differences.sexp sxhash-short-strings)
   #:equal-hash
   ;; internal record of 2026-12-13: OPEN for a file stream another thread reads or closes (CL:OPEN
   ;; on SBCL; Clozure CL's file streams are private to the opening thread
   ;; unless opened :SHARING :LOCK, data/host-differences.sexp
   ;; ccl-thread-private-streams)
   #:open-shared
   ;; internal record of 2026-12-13: the process's environment, `NAME=VALUE' strings decoded as
   ;; UTF-8 (SB-EXT:POSIX-ENVIRON on SBCL; C's environ on Clozure CL, which
   ;; has no such function: fn:available-environment-variables was empty there)
   #:posix-environ
   ;; internal record of 2026-12-13: the working directory as an ABSOLUTE pathname, the base of a
   ;; relative path or URI (*DEFAULT-PATHNAME-DEFAULTS* on SBCL, the absolute
   ;; directory it starts with; Clozure CL's is #P"", so a base built on it
   ;; was relative: data/host-differences.sexp default-pathname-defaults)
   #:default-directory))

(in-package #:cl-xml-vocabularies/host)

(define-condition unsupported (error)
  ((name :initarg :name :reader unsupported-name
         :documentation "The interface's name (a symbol of this package) called.")
   (why :initarg :why :initform nil :reader unsupported-why
        :documentation "Why this implementation has no equal, or NIL."))
  (:report (lambda (condition stream)
             (format stream "~s is not available on ~a ~a~@[: ~a~]"
                     (unsupported-name condition)
                     (lisp-implementation-type) (lisp-implementation-version)
                     (unsupported-why condition))))
  (:documentation
   "Signalled by a backend's REFUSAL: a call of the interface's NAME on an
    implementation with no equal of it (docs/design/ccl-compatibility-layer.md).
    The SBCL backend signals it nowhere."))
