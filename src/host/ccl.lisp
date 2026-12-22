;;;; src/host/ccl.lisp — the CLOZURE CL backend of CL-XML-VOCABULARIES/HOST
;;;; (internal record of 2026-12-09, decision of 2026-12-09): a definition for every name the interface,
;;;; src/host/interface.lisp, exports, loaded on CCL only (:IF-FEATURE :CCL in
;;;; the layer's src/host module). facade.lisp is SBCL's backend.
;;;;
;;;; KINDS. Each docstring begins with its kind:
;;;;   EQUAL     CCL's own name, kept to the contract the SBCL backend gives
;;;;             (converted where CCL's differs: its float bits are unsigned);
;;;;   PORTABLE  a portable form, its cost or loss named;
;;;;   REFUSAL   a call signals UNSUPPORTED, naming the name.
;;;; Every CCL name here was looked up in Clozure CL 1.14 (darwinarm64), or
;;;; read in its source where a value order mattered (internal record of 2026-12-09: the design,
;;;; docs/design/ccl-compatibility-layer.md, "Per concern"). CCL:: names are CCL's internals, as unstable across CCL releases as
;;;; SB-KERNEL's are across SBCL's: this file is their one site in src/.
;;;; It does not use CCL's #$ reader macro, so SBCL-side tools read it; the
;;;; four constants are the values #$ gave in CCL 1.14, POSIX's on darwin and
;;;; linux alike.

(in-package #:cl-xml-vocabularies/host)

(defun %refuse (name &optional why)
  "Signal UNSUPPORTED for the interface's NAME: the REFUSAL kind's one body."
  (error 'unsupported :name name :why why))

;;; ------------------------------------------------------- the system calls
;;; CCL's fd-level calls (CCL::FD-OPEN ...) answer a value, or -ERRNO.

(defconstant o_rdonly 0
  "EQUAL: open(2)'s read-only flag, CCL's #$O_RDONLY.")

(defconstant s-ifmt #o170000
  "EQUAL: the file-type mask of a stat mode, CCL's #$S_IFMT (61440).")

(defconstant s-ifreg #o100000
  "EQUAL: a stat mode's regular-file type, CCL's #$S_IFREG (32768).")

(defconstant eexist 17
  "EQUAL: errno EEXIST, CCL's #$EEXIST.")

(defun %errno-values (result &optional (ok result))
  "SB-UNIX's contract from CCL's: (values OK 0) for a RESULT of 0 or more,
   (values NIL ERRNO) for -ERRNO."
  (if (minusp result) (values nil (- result)) (values ok 0)))

(defun unix-open (path flags mode)
  "EQUAL: open(2) of the native namestring PATH by CCL::FD-OPEN: (values FD
   0), or (values NIL ERRNO)."
  (%errno-values (ccl::fd-open path flags mode)))

(defun unix-fstat (fd)
  "EQUAL, reordered: fstat(2) of FD as SB-UNIX:UNIX-FSTAT orders it, (values
   OK DEV INO MODE NLINK UID GID RDEV SIZE), from CCL::%FSTAT's (OK MODE SIZE
   MTIME INO UID BLKSIZE USEC GID DEV RDEV) (CCL's %STAT-VALUES). NLINK,
   which CCL does not give, is NIL."
  (multiple-value-bind (ok mode size mtime ino uid blksize usec gid dev rdev)
      (ccl::%fstat fd)
    (declare (ignore mtime blksize usec))
    (values ok dev ino mode nil uid gid rdev size)))

(defun unix-read (fd buffer count)
  "EQUAL: read(2) of at most COUNT octets from FD into BUFFER, a pointer
   (VECTOR-SAP's), by CCL::FD-READ: (values N 0), or (values NIL ERRNO)."
  (%errno-values (ccl::fd-read fd buffer count)))

(defun unix-close (fd)
  "EQUAL: close(2) of FD by CCL::FD-CLOSE: (values T 0), or (values NIL ERRNO)."
  (%errno-values (ccl::fd-close fd) t))

(defun unix-mkdir (path mode)
  "EQUAL: mkdir(2) of PATH with MODE by CCL::%MKDIR: (values T 0), or (values
   NIL ERRNO)."
  (%errno-values (ccl::%mkdir path mode) t))

(defun unix-getpid ()
  "EQUAL: this process's id (CCL::GETPID)."
  (ccl::getpid))

;;; ------------------------------------------------------ frames and CLOS

(defun top-frame ()
  "PORTABLE: NIL, no frame. The one caller (src/fn/runtime.lisp) walks frames
   while there is one, so a runtime error on CCL names no engine function;
   CCL:MAP-CALL-FRAMES could serve a walk of its own."
  nil)

(defun frame-down (frame)
  "REFUSAL: there is no frame on CCL (TOP-FRAME is NIL)."
  (declare (ignore frame))
  (%refuse 'frame-down "SBCL's debugger frames (SB-DI)"))

(defun frame-debug-fun (frame)
  "REFUSAL: there is no frame on CCL (TOP-FRAME is NIL)."
  (declare (ignore frame))
  (%refuse 'frame-debug-fun "SBCL's debugger frames (SB-DI)"))

(defun debug-fun-name (debug-fun)
  "REFUSAL: there is no frame on CCL (TOP-FRAME is NIL)."
  (declare (ignore debug-fun))
  (%refuse 'debug-fun-name "SBCL's debugger frames (SB-DI)"))

(deftype no-applicable-method-error ()
  "EQUAL: the condition CCL signals when a generic function has no
   applicable method, CCL:NO-APPLICABLE-METHOD-EXISTS (verified)."
  'ccl:no-applicable-method-exists)

(deftype control-stack-exhausted ()
  "PORTABLE in intent: the condition CCL signals at a stack's soft limit,
   STACK-OVERFLOW-CONDITION (the class this file's stack notes name; not run
   on CCL when it was added, internal record of 2026-12-15)."
  'ccl::stack-overflow-condition)

;;; ------------------------------------------------------------- wrappers

(defvar *encapsulations* (make-hash-table :test 'equal)
  "(NAME TYPE) -> the definition ENCAPSULATE replaced.")

(defun encapsulate (name type function)
  "PORTABLE: the function named NAME replaced by one calling FUNCTION with the
   original and the arguments, the original kept under (NAME TYPE). It loses
   the original's identity, as the census says of the portable form; one
   wrapper a name and type."
  (let ((original (fdefinition name)))
    (setf (gethash (list name type) *encapsulations*) original
          (fdefinition name) (lambda (&rest arguments)
                               (apply function original arguments)))
    name))

(defun encapsulated-p (name type)
  "PORTABLE: true when ENCAPSULATE wrapped NAME as TYPE and it was not undone."
  (nth-value 1 (gethash (list name type) *encapsulations*)))

(defun unencapsulate (name type)
  "PORTABLE: the original definition of NAME restored, if ENCAPSULATE wrapped
   it as TYPE."
  (let ((key (list name type)))
    (multiple-value-bind (original found) (gethash key *encapsulations*)
      (when found
        (setf (fdefinition name) original)
        (remhash key *encapsulations*))
      nil)))

;;; ------------------------------------- the database, formats, errno, FPU

(defmacro info (category kind name)
  "REFUSAL: SBCL's compiler database has no CCL equal."
  (declare (ignore category kind name))
  `(%refuse 'info "SBCL's compiler database (SB-INT:INFO)"))

(defun get-external-format (external-format)
  "EQUAL: CCL's character encoding for the designator EXTERNAL-FORMAT (a
   name, or a list headed by one), or NIL (CCL:LOOKUP-CHARACTER-ENCODING)."
  (ccl:lookup-character-encoding
   (if (consp external-format) (first external-format) external-format)))

(defun strerror (errno)
  "EQUAL: the C library's text for ERRNO (CCL::%STRERROR)."
  (ccl::%strerror errno))

(defmacro with-float-traps-masked (traps &body body)
  "EQUAL: BODY with the floating-point TRAPS masked, the modes restored after,
   by CCL:GET-FPU-MODE and CCL:SET-FPU-MODE (SBCL's :DIVIDE-BY-ZERO is CCL's
   :DIVISION-BY-ZERO; a trap CCL does not name is ignored)."
  (let ((old (gensym "MODES"))
        (keys (loop for trap in traps
                    for key = (case trap
                                (:divide-by-zero :division-by-zero)
                                ((:overflow :underflow :inexact :invalid) trap))
                    when key append (list key nil))))
    `(let ((,old (ccl:get-fpu-mode)))
       (unwind-protect
            (progn (ccl:set-fpu-mode ,@keys) ,@body)
         (apply #'ccl:set-fpu-mode ,old)))))

;;; -------------------------------------------- the reader, the features

(define-symbol-macro *backquote-depth*
    (%refuse '*backquote-depth* "SBCL's reader state (SB-IMPL)"))

(defmacro with-backquote-depth ((depth) &body body)
  "REFUSAL: CCL's reader keeps no backquote depth to bind."
  (declare (ignore depth body))
  `(%refuse 'with-backquote-depth "SBCL's reader state (SB-IMPL)"))

(define-symbol-macro +internal-features+ '(:stack-grows-downward-not-upward))

;;; ----------------------------------------------------- array storage

(defun %array-available-elements (array)
  "PORTABLE: an array's capacity, ARRAY-TOTAL-SIZE (a dispatch a call)."
  (array-total-size array))

(defun (setf %array-available-elements) (value array)
  "REFUSAL: an array header's capacity is not written on CCL; the trim in
   place it serves copies instead."
  (declare (ignore value array))
  (%refuse '%array-available-elements "an array header write"))

(defun %array-data (array)
  "EQUAL: an array's data vector (CCL::ARRAY-DATA-AND-OFFSET's first value)."
  (values (ccl::array-data-and-offset array)))

(defun %array-displaced-p (array)
  "PORTABLE: whether ARRAY is displaced (ARRAY-DISPLACEMENT)."
  (and (array-displacement array) t))

(defun %array-fill-pointer (array)
  "PORTABLE: FILL-POINTER."
  (fill-pointer array))

(defun (setf %array-fill-pointer) (value array)
  "PORTABLE: (SETF FILL-POINTER), with its checks."
  (setf (fill-pointer array) value))

(defun %shrink-vector (vector length)
  "REFUSAL: with the two header writes, the trim in place has no CCL form
   here; the caller copies (ADJUST-ARRAY)."
  (declare (ignore vector length))
  (%refuse '%shrink-vector "a trim in place"))

(defun %set-array-dimension (array axis value)
  "REFUSAL: an array header write."
  (declare (ignore array axis value))
  (%refuse '%set-array-dimension "an array header write"))

(defmacro with-array-data (((data array) (start &optional (start-value 0))
                            (end &optional end-value) &rest options)
                           &body body)
  "PORTABLE: BODY with DATA the array's data vector and START and END its
   elements' bounds in it, by CCL::ARRAY-DATA-AND-OFFSET. END defaults to
   LENGTH, the fill pointer; OPTIONS (:CHECK-FILL-POINTER ...) are ignored."
  (declare (ignore options))
  (let ((a (gensym "ARRAY")) (offset (gensym "OFFSET")))
    `(let ((,a ,array))
       (multiple-value-bind (,data ,offset) (ccl::array-data-and-offset ,a)
         (let* ((,start (+ ,offset ,start-value))
                (,end (+ ,offset (or ,end-value (length ,a)))))
           (declare (ignorable ,start ,end))
           ,@body)))))

(defun %vector-raw-bits (vector index)
  "PORTABLE: word INDEX of the octet VECTOR, its eight octets little-endian,
   an AREF each (zero past the end). Octet vectors only."
  (let ((start (* index 8)) (length (length vector)) (word 0))
    (dotimes (i 8 word)
      (let ((k (+ start i)))
        (when (< k length)
          (setf word (logior word (ash (aref vector k) (* 8 i)))))))))

;;; --------------------------------------------- float bits, ratios, log10

(defun %signed-32 (bits)
  "The unsigned 32-bit BITS read as signed: SBCL's float-bit convention."
  (if (logbitp 31 bits) (- bits (ash 1 32)) bits))

(defun double-float-high-bits (double)
  "EQUAL, signed: the high 32 bits of DOUBLE's encoding (CCL::DOUBLE-FLOAT-BITS,
   unsigned there)."
  (%signed-32 (values (ccl::double-float-bits double))))

(defun double-float-low-bits (double)
  "EQUAL: the low 32 bits of DOUBLE's encoding, unsigned."
  (nth-value 1 (ccl::double-float-bits double)))

(defun single-float-bits (single)
  "EQUAL, signed: SINGLE's encoding (CCL::SINGLE-FLOAT-BITS, unsigned there)."
  (%signed-32 (ccl::single-float-bits single)))

(defun make-double-float (high low)
  "EQUAL: the double whose encoding is HIGH (signed) and LOW
   (CCL::DOUBLE-FLOAT-FROM-BITS, which takes HIGH unsigned)."
  (ccl::double-float-from-bits (ldb (byte 32 0) high) low))

(defun make-single-float (bits)
  "EQUAL: the single float whose encoding is BITS, signed
   (CCL::HOST-SINGLE-FLOAT-FROM-UNSIGNED-BYTE-32)."
  (ccl::host-single-float-from-unsigned-byte-32 (ldb (byte 32 0) bits)))

(defun %make-ratio (numerator denominator)
  "EQUAL: the ratio as given, no GCD (CCL::%MAKE-RATIO)."
  (ccl::%make-ratio numerator denominator))

(defun %log10 (x)
  "EQUAL: the C library's log10 of the double X, by CCL:EXTERNAL-CALL (exact
   at the powers of ten, as SBCL's)."
  (ccl:external-call "log10" :double-float x :double-float))

;;; ------------------------------------------- the heap, the stack, objects

(defun dynamic-usage ()
  "EQUAL: bytes of the dynamic heap in use, CCL::%USEDBYTES's first value."
  (values (ccl::%usedbytes)))

(define-symbol-macro *gc-epoch* (ccl::%get-gc-count))

(defun current-sp ()
  "PORTABLE: this thread's Lisp stack pointer, an INTEGER (the address, from
   CCL's fixnum of it shifted), which SAP-INT passes through, so a depth
   check conses no pointer. With CURRENT-THREAD-OFFSET-SAP, the stack
   headroom check (internal record of 2026-12-12): the pointer less the :START bound is the room
   left before CCL signals STACK-OVERFLOW-CONDITION.

   On x86-64 the frame pointer (CCL::%GET-FRAME-PTR), which lies in the
   value stack that holds every Lisp frame (%LISP-STACK-AREA). On ARM64 a
   frame is split: its return address on the control stack, where the frame
   pointer lies, its values on the value stack (CCL::%CURRENT-VSP), and
   either can run out — the value stack first under the engine's recursion
   (internal record of 2026-12-12: `Stack overflow on value stack' at a million XPath levels
   with 2.3 MB of control stack left). There the answer is the control
   stack's soft limit plus the SMALLER of the two stacks' room, so the
   headroom the engine reads is the room of whichever runs out first."
  (let ((fp (ccl::%get-frame-ptr)))
    #+arm64
    (let* ((tcr (ccl::%current-tcr))
           (vs (ccl::%fixnum-ref tcr (- target::tcr.vs-area target::tcr-bias)))
           (area (%lisp-stack-area)))
      (unless (eq area vs)
        (let ((soft (ccl::%fixnum-ref area target::area.softlimit)))
          (setf fp (+ soft (min (- fp soft)
                                (- (ccl::%current-vsp)
                                   (ccl::%fixnum-ref vs target::area.softlimit))))))))
    (ash fp target::fixnum-shift)))

(defun get-lisp-obj-address (object)
  "EQUAL: OBJECT's address, which a collection may change (CCL:%ADDRESS-OF)."
  (ccl:%address-of object))

(defun %fun-lambda-list (function)
  "EQUAL: FUNCTION's lambda list (CCL:ARGLIST's first value)."
  (values (ccl:arglist function)))

;;; ----------------------------------------------- pointers and pinning

(defun sap+ (sap offset)
  "EQUAL: the pointer OFFSET bytes past SAP (CCL:%INC-PTR)."
  (ccl:%inc-ptr sap offset))

(defun sap-int (sap)
  "EQUAL: the address SAP holds (CCL:%PTR-TO-INT); an integer, the stack
   addresses CURRENT-SP and CURRENT-THREAD-OFFSET-SAP give, is itself."
  (if (integerp sap) sap (ccl:%ptr-to-int sap)))

(defun vector-sap (vector)
  "EQUAL: a pointer to the unboxed VECTOR's first element, valid only inside
   WITH-PINNED-OBJECTS: CCL:WITH-POINTER-TO-IVECTOR's own two steps."
  (let ((pointer (ccl:%null-ptr)))
    (ccl::%vect-data-to-macptr vector pointer)
    pointer))

(defmacro with-pinned-objects ((&rest objects) &body body)
  "EQUAL: BODY with the collector held off (CCL::WITHOUT-GCING, as
   CCL:WITH-POINTER-TO-IVECTOR does), so no object moves; OBJECTS are not
   needed. Every thread's collection waits for BODY."
  (declare (ignore objects))
  `(ccl::without-gcing ,@body))

(defun %lisp-stack-area ()
  "This thread's stack AREA (CCL's area structure) that holds its Lisp
   frames: the value stack's on x86-64 — measured (internal record of 2026-12-12): the frame
   pointer lies in it, it grows down, and CCL signals
   STACK-OVERFLOW-CONDITION at its soft limit — else the control stack's,
   on a target whose frame pointer lies there."
  (let* ((tcr (ccl::%current-tcr))
         (fp (ccl::%get-frame-ptr))
         (vs (ccl::%fixnum-ref tcr (- target::tcr.vs-area target::tcr-bias))))
    (if (and (<= (ccl::%fixnum-ref vs target::area.low) fp)
             (< fp (ccl::%fixnum-ref vs target::area.high)))
        vs
        (ccl::%fixnum-ref tcr target::tcr.cs-area))))

(defun current-thread-offset-sap (slot)
  "PORTABLE: a bound of this thread's Lisp stack (%LISP-STACK-AREA), an
   INTEGER address SAP-INT passes through: for the START slot its SOFT
   LIMIT, where CCL signals STACK-OVERFLOW-CONDITION, for the END slot its
   high end. Every CCL target's Lisp stack grows DOWN toward the soft limit
   (+INTERNAL-FEATURES+ says so), so the engine's headroom is the frame
   pointer less the soft limit: the real stack's room, read where SBCL reads
   its thread structure's (internal record of 2026-12-12 Q5, internal record of 2026-12-12)."
  (ash (ccl::%fixnum-ref (%lisp-stack-area)
                         (ecase slot
                           (:start target::area.softlimit)
                           (:end target::area.high)))
       target::fixnum-shift))

(define-symbol-macro thread-control-stack-start-slot :start)

(define-symbol-macro thread-control-stack-end-slot :end)

;;; ---------------------------------------------------------- weak vectors

(defun make-weak-vector (length &key initial-element)
  "PORTABLE: a STRONG SIMPLE-VECTOR of LENGTH, each INITIAL-ELEMENT. CCL has
   no weak vector nor weak pointer of one slot (its weak POPULATION is a
   list); the callers are the scaffold's node caches (internal record of 2026-12-07 R2), so a
   cache keeps its wrappers for the document's life: memory, never an
   answer (internal record of 2026-12-12; internal record of 2026-12-12's walk measured the answers with it)."
  (make-array length :initial-element initial-element))

(defun weak-vector-p (object)
  "PORTABLE: NIL — no weak vector exists on CCL, so none is OBJECT."
  (declare (ignore object))
  nil)

;;; ---------------------------------------------- tables: SBCL's keywords

(defvar *hash-table-tests* (make-hash-table :test 'eq)
  "A test's name -> (NAME HASH-FUNCTION), by DEFINE-HASH-TABLE-TEST.")

(defmacro define-hash-table-test (name hash-function)
  "EQUAL: NAME, a two-argument equality, made a :TEST MAKE-HASH-TABLE*
   accepts, hashed by HASH-FUNCTION — CCL's own :HASH-FUNCTION keyword, the
   pair kept under NAME. CCL takes both the :TEST and the :HASH-FUNCTION as
   SYMBOLS and refuses function objects (level-0/l0-hash.lisp, REQUIRE-TYPE
   ... 'SYMBOL; internal record of 2026-12-09's smoke)."
  `(setf (gethash ',name *hash-table-tests*)
         (list ',name ',hash-function)))

;;; internal record of 2026-12-13: CCL 1.14 x86-64's key-weak EQ table is corrupted when another
;;; thread's allocation runs the EPHEMERAL collector while this thread writes it
;;; (`Duplicate key' in %LOCK-FREE-REHASH-IN-PLACE, then memory faults: the XSLT
;;; 3.0 suite died in CCL::EQ-HASH-FIND and with a SIGBUS, a streaming producer
;;; thread allocating). With the ephemeral collector off, the same program is
;;; right (internal record of 2026-12-13/). A strong table instead
;;; made the suite's sets eleven times slower (every collection rehashes an EQ
;;; table by address), so the weakness stays and the ephemeral collector goes.
;;;
;;; internal record of 2026-12-13 found the race in the C kernel's ephemeral GC, fixed in CCL master
;;; by 9c461d88 (issue #708), in no release; arm64 1.14 has it too. internal record of 2026-12-13
;;; makes the rule the KERNEL's: the collector is turned off only where the
;;; running kernel is not known to carry that fix. The kernel's own revision
;;; string (the C global kernel_vc_revision) is read, not the image's version,
;;; since a kernel can be rebuilt under an unchanged image. Known: a CLEAN build
;;; of a revision in *KERNEL-WEAK-FIX-REVISIONS*, or a clean release tag after
;;; v1.14; anything else (1.14, a -dirty or unknown build) is treated as unfixed.
;;; *KERNEL-WEAK-FIX* (from $CCL_KERNEL_WEAK_FIX) overrides the reading.
(defparameter *kernel-weak-fix-revisions* '("v1.14-137-ga150bf4b")
  "The CCL kernel revisions, as kernel_vc_revision writes them, known to carry
   master's 9c461d88 (the key-weak hash vector put on the GC's weak list,
   issue #708): master a150bf4b, the reference CCL. A clean release tag after
   v1.14 is taken as fixed too (%KERNEL-WEAK-FIX-P).")

(defvar *kernel-weak-fix*
  (let ((v (ccl:getenv "CCL_KERNEL_WEAK_FIX")))
    (cond ((equal v "1") t)
          ((equal v "0") nil)
          (t :auto)))
  "Whether the running CCL kernel carries the key-weak GC fix: :AUTO (the
   default) reads the kernel's revision (%KERNEL-WEAK-FIX-P); T asserts it, so
   key-weak tables leave the ephemeral collector on (a backported or -dirty
   kernel the reading cannot name); NIL denies it, so they turn it off.
   Initialised from $CCL_KERNEL_WEAK_FIX, 1 or 0; settable at any time.")

(defvar *kernel-revision* :unread
  "The running kernel's kernel_vc_revision, read once (%KERNEL-REVISION).")

(defvar *ephemeral-gc-said* nil
  "The decision %EPHEMERAL-GC-OFF last printed, (FIXED . WHY), so its one line
   is printed once, and again only when the decision changes.")

(defun %kernel-revision ()
  "The running CCL kernel's revision string (the C global kernel_vc_revision,
   `v1.14' or `v1.14-137-ga150bf4b', -dirty for an edited tree), or NIL where
   the kernel does not export it. Read once."
  (when (eq *kernel-revision* :unread)
    (setf *kernel-revision*
          (ignore-errors
           (let ((address (ccl:foreign-symbol-address "kernel_vc_revision")))
             (and address (ccl:%get-cstring (ccl:%get-ptr address)))))))
  *kernel-revision*)

(defun %release-after-1.14-p (revision)
  "True when REVISION is a clean release tag after v1.14: `v' then dot-separated
   decimal numbers and nothing else (no -N-gHASH, no -dirty), its major and
   minor numbers after 1.14 (v1.15, v2.0; not v1.14.1)."
  (and (stringp revision)
       (> (length revision) 1)
       (char= (char revision 0) #\v)
       (every (lambda (c) (or (digit-char-p c) (char= c #\.))) (subseq revision 1))
       (let ((numbers (loop with start = 1
                            for dot = (position #\. revision :start start)
                            collect (ignore-errors
                                     (parse-integer revision :start start :end dot))
                            while dot
                            do (setf start (1+ dot)))))
         (and (every #'integerp numbers)
              (loop for n in numbers
                    for m in '(1 14)
                    when (> n m) return t
                    when (< n m) return nil
                    ;; 1.14 itself, and a 1.14.N point release, which may not carry it
                    finally (return nil))))))

(defun %kernel-weak-fix-p ()
  "(values FIXED WHY): whether the running kernel carries the key-weak GC fix
   (master 9c461d88), by *KERNEL-WEAK-FIX* when it is T or NIL, else by the
   kernel's revision: in *KERNEL-WEAK-FIX-REVISIONS*, or a clean release after
   v1.14. WHY says which, in a few words."
  (case *kernel-weak-fix*
    ((t) (values t "the kernel's key-weak fix asserted (*KERNEL-WEAK-FIX* T, $CCL_KERNEL_WEAK_FIX=1)"))
    ((nil) (values nil "the kernel's key-weak fix denied (*KERNEL-WEAK-FIX* NIL, $CCL_KERNEL_WEAK_FIX=0)"))
    (t (let ((revision (%kernel-revision)))
         (if (or (member revision *kernel-weak-fix-revisions* :test #'equal)
                 (%release-after-1.14-p revision))
             (values t (format nil "kernel ~a carries the key-weak fix" revision))
             (values nil (format nil "kernel ~a is not known to carry the key-weak fix"
                                 (or revision "(revision unreadable)"))))))))

(defun %ephemeral-gc-off ()
  "Before a key-weak table is made: turn CCL's ephemeral collector off, unless
   the running kernel carries the key-weak fix (%KERNEL-WEAK-FIX-P), where it is
   left as it is (data/host-differences.sexp ccl-weak-key-table-gc-race). Asks
   CCL:EGC-ENABLED-P, not EGC-ACTIVE-P, which can say NIL while the collector is
   enabled (level-1/l1-aprims.lisp). One line to *ERROR-OUTPUT* says which, and
   why, the first time and whenever the decision changes."
  (multiple-value-bind (fixed why) (%kernel-weak-fix-p)
    (let ((decision (cons fixed why)))
      (unless (equal decision *ephemeral-gc-said*)
        (setf *ephemeral-gc-said* decision)
        (format *error-output* "~&;; cl-xml-vocabularies: CCL's ephemeral collector ~
                                ~:[off for key-weak tables~;left on for key-weak tables~]: ~a.~%"
                fixed why)))
    (when (and (not fixed) (ccl:egc-enabled-p))
      (ccl:egc nil))))

(defun make-hash-table* (&rest arguments &key (test 'eql) weakness synchronized
                         &allow-other-keys)
  "PORTABLE: MAKE-HASH-TABLE with SBCL's extensions MAPPED to CCL's semantics
   (decision of 2026-12-11, heddle 7f0ff11's rule; CCL 1.14 level-0/l0-hash.lisp). A
   :TEST named by DEFINE-HASH-TABLE-TEST becomes CCL's :TEST and :HASH-FUNCTION.
   Where CCL has no equal, the table gets the weakest weakness CCL has that
   keeps every entry SBCL's would keep. So what differs is memory, never an
   answer:
     :SYNCHRONIZED T or NIL -> :SHARED T, CCL's default made explicit: any
                      thread reads and writes it without a lock (CCL's
                      lock-free tables). CCL's :SHARED NIL would refuse other
                      threads, which SBCL's unsynchronized table does not.
     :WEAKNESS :KEY  -> :WEAK :KEY on an EQ table; STRONG on any other test
                      (CCL: `Only EQ hash tables can be weak'). Making one turns
                      CCL's ephemeral collector off, which a key-weak table races,
                      unless the kernel carries the fix (%EPHEMERAL-GC-OFF;
                      internal record of 2026-12-13, internal record of 2026-12-13).
     :VALUE          -> :WEAK :VALUE, any test.
     :KEY-AND-VALUE  -> :WEAK :KEY on EQ, else :WEAK :VALUE: either drops a
                      subset of what SBCL's drops.
     :KEY-OR-VALUE   -> STRONG: CCL has no weakness that keeps an entry whose
                      key is dead while its value lives.
   Any other weakness is REFUSED with UNSUPPORTED, as SBCL refuses it. Measured
   by internal record of 2026-12-11's cells (test/host-hash-tables-tests.lisp); the gaps are
   data/host-differences.sexp weak-hash-table-kinds."
  (declare (ignore synchronized))
  (let* ((named (and (symbolp test) (gethash test *hash-table-tests*)))
         (standard (loop for (key value) on arguments by #'cddr
                         unless (member key '(:weakness :synchronized :test))
                           append (list key value)))
         (eq-test (or (eq test 'eq) (eq test #'eq)))
         (weak (case weakness
                 ((nil :key-or-value) nil)
                 (:key (and eq-test :key))
                 (:value :value)
                 (:key-and-value (if eq-test :key :value))
                 (t (%refuse 'make-hash-table*
                             (format nil "no weakness ~s (SBCL's are :KEY :VALUE ~
                                          :KEY-AND-VALUE :KEY-OR-VALUE)"
                                     weakness))))))
    ;; a key-weak table races the ephemeral collector of a kernel without the fix
    ;; (internal record of 2026-12-13, internal record of 2026-12-13)
    (when (eq weak :key)
      (%ephemeral-gc-off))
    (apply #'make-hash-table
           :test (if named (first named) test)
           :shared t
           (append (and named (list :hash-function (second named)))
                   (and weak (list :weak weak))
                   standard))))

(defun make-mutex (&key name)
  "EQUAL: a lock named NAME (CCL:MAKE-LOCK). internal record of 2026-12-10: the threads, the
   mailbox and the heap's counters ANSI CL does not name. Mutexes, threads
   and semaphores are CCL's own; a waitqueue and a mailbox are PORTABLE,
   made of them (the design's per-concern table)."
  (ccl:make-lock name))

(defmacro with-mutex ((mutex) &body body)
  "EQUAL: BODY with MUTEX held (CCL:WITH-LOCK-GRABBED)."
  `(ccl:with-lock-grabbed (,mutex) ,@body))

(defstruct (waitqueue (:constructor %make-waitqueue (name)))
  "PORTABLE: a condition variable made of a CCL semaphore and the count of
   threads waiting on it, that count read and written under the mutex its
   waiters hold (CONDITION-WAIT, CONDITION-BROADCAST)."
  name
  (semaphore (ccl:make-semaphore))
  (waiters 0 :type fixnum))

(defun make-waitqueue (&key name)
  "PORTABLE: a WAITQUEUE (CCL has no condition variable)."
  (%make-waitqueue name))

(defun condition-wait (queue mutex &key timeout)
  "PORTABLE: counted among QUEUE's waiters, release MUTEX, wait on QUEUE's
   semaphore (at most TIMEOUT seconds), take MUTEX again: true when woken,
   NIL on a time-out, MUTEX held either way (POSIX's contract, the layer's:
   data/host-differences.sexp `condition-wait-timeout-mutex'). A
   wake-up a timed-out waiter leaves on the semaphore is spurious for the
   next waiter, which every caller allows (each re-tests its predicate)."
  (incf (waitqueue-waiters queue))
  (ccl:release-lock mutex)
  (let ((woken (unwind-protect
                    (let ((semaphore (waitqueue-semaphore queue)))
                      (if timeout
                          (ccl:timed-wait-on-semaphore semaphore timeout)
                          (progn (ccl:wait-on-semaphore semaphore) t)))
                 (ccl:grab-lock mutex))))
    (unless woken
      (setf (waitqueue-waiters queue) (max 0 (1- (waitqueue-waiters queue)))))
    woken))

(defun condition-broadcast (queue)
  "PORTABLE: wake every thread counted as waiting on QUEUE: its semaphore
   signalled once a waiter, the count reset."
  (let ((n (shiftf (waitqueue-waiters queue) 0)))
    (loop repeat n do (ccl:signal-semaphore (waitqueue-semaphore queue)))))

(defun make-semaphore (&key (count 0) name)
  "EQUAL: a semaphore at COUNT (CCL:MAKE-SEMAPHORE; CCL's takes no name)."
  (declare (ignore name))
  (ccl:make-semaphore :count count))

(defun signal-semaphore (semaphore &optional (n 1))
  "EQUAL: SEMAPHORE signalled N times (CCL:SIGNAL-SEMAPHORE adds one)."
  (loop repeat n do (ccl:signal-semaphore semaphore)))

(defun wait-on-semaphore (semaphore &key timeout)
  "EQUAL: take one from SEMAPHORE, waiting while it is zero
   (CCL:WAIT-ON-SEMAPHORE), at most TIMEOUT seconds when given
   (CCL:TIMED-WAIT-ON-SEMAPHORE): true, or NIL when it timed out."
  (if timeout
      (ccl:timed-wait-on-semaphore semaphore timeout)
      (progn (ccl:wait-on-semaphore semaphore) t)))

(defun make-thread (function &key name)
  "EQUAL: a process running FUNCTION (CCL:PROCESS-RUN-FUNCTION)."
  (ccl:process-run-function (or name "thread") function))

(defun thread-alive-p (thread)
  "EQUAL: THREAD has not finished (not CCL:PROCESS-EXHAUSTED-P)."
  (not (ccl:process-exhausted-p thread)))

(defun join-thread (thread &key default timeout)
  "PORTABLE: wait for THREAD to finish, at most TIMEOUT seconds
   (CCL:PROCESS-WAIT-WITH-TIMEOUT, in ticks), then its value
   (CCL:JOIN-PROCESS), or DEFAULT if it has not finished."
  (when timeout
    (ccl:process-wait-with-timeout "join" (round (* timeout ccl:*ticks-per-second*))
                                   #'ccl:process-exhausted-p thread))
  (if (or (null timeout) (ccl:process-exhausted-p thread))
      (ccl:join-process thread :default default)
      default))

(defun current-thread ()
  "EQUAL: the running process (CCL:*CURRENT-PROCESS*)."
  ccl:*current-process*)

(defvar *barrier-lock* (ccl:make-lock "barrier")
  "The lock BARRIER takes and releases: its acquire and release order memory.")

(defmacro barrier ((kind) &body body)
  "PORTABLE: BODY, then a full memory barrier whatever KIND — a lock taken
   and released (*BARRIER-LOCK*), whose acquire and release order every load
   and store around it. CCL 1.14 exports no barrier; this costs a lock
   round-trip where SBCL's costs one instruction."
  (declare (ignore kind))
  `(multiple-value-prog1 (progn ,@body)
     (ccl:with-lock-grabbed (*barrier-lock*))))

(defstruct (mailbox (:constructor %make-mailbox (name)))
  "PORTABLE: SB-CONCURRENCY's mailbox made of a lock, a FIFO (HEAD, TAIL)
   and a semaphore counting its messages."
  name
  (lock (ccl:make-lock "mailbox"))
  (head '() :type list)
  (tail '() :type list)
  (count (ccl:make-semaphore)))

(defun make-mailbox (&key name)
  "PORTABLE: an empty MAILBOX."
  (%make-mailbox name))

(defun send-message (mailbox message)
  "PORTABLE: MESSAGE at the end of MAILBOX, one more counted."
  (let ((cell (list message)))
    (ccl:with-lock-grabbed ((mailbox-lock mailbox))
      (if (mailbox-tail mailbox)
          (setf (cdr (mailbox-tail mailbox)) cell)
          (setf (mailbox-head mailbox) cell))
      (setf (mailbox-tail mailbox) cell)))
  (ccl:signal-semaphore (mailbox-count mailbox))
  message)

(defun receive-message (mailbox &key timeout)
  "PORTABLE: MAILBOX's first message, waiting at most TIMEOUT seconds for
   one (CCL:TIMED-WAIT-ON-SEMAPHORE): NIL when none came."
  (when (if timeout
            (ccl:timed-wait-on-semaphore (mailbox-count mailbox) timeout)
            (progn (ccl:wait-on-semaphore (mailbox-count mailbox)) t))
    (ccl:with-lock-grabbed ((mailbox-lock mailbox))
      (let ((cell (mailbox-head mailbox)))
        (setf (mailbox-head mailbox) (cdr cell))
        (unless (cdr cell) (setf (mailbox-tail mailbox) nil))
        (car cell)))))

(defun bytes-consed ()
  "EQUAL: the bytes allocated since the image started
   (CCL::TOTAL-BYTES-ALLOCATED, internal)."
  (ccl::total-bytes-allocated))

(defun full-gc ()
  "EQUAL: a full collection (CCL:GC), then the termination functions it made
   due run (CCL:DRAIN-TERMINATION-QUEUE)."
  (ccl:gc)
  (ccl:drain-termination-queue))

(defun run-pending-finalizers ()
  "EQUAL: run the termination functions the last collection made due
   (CCL:DRAIN-TERMINATION-QUEUE)."
  (ccl:drain-termination-queue))

;;; ----------------------------------------------------- the host's Unicode
;;; The oracle of the engine's cross-check (internal record of 2026-12-10, decision of 2026-12-10). The
;;; engine asks its own tables on every host; only text:owned-drift asks
;;; these, and it runs on SBCL. CCL 1.14 exports no Unicode database to ask.
(defparameter +no-unicode-database+
  "Clozure CL 1.14 exports no Unicode character database; the engine's own tables answer every Unicode question (decision of 2026-12-10), and only the cross-check asks the host"
  "Why each host Unicode name refuses here (internal record of 2026-12-10).")

(defun unicode-age (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore char))
  (%refuse 'unicode-age +no-unicode-database+))

(defun unicode-uppercase (string)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore string))
  (%refuse 'unicode-uppercase +no-unicode-database+))

(defun unicode-lowercase (string)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore string))
  (%refuse 'unicode-lowercase +no-unicode-database+))

(defun unicode-casefold (string)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore string))
  (%refuse 'unicode-casefold +no-unicode-database+))

(defun unicode-normalize (string form)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore string form))
  (%refuse 'unicode-normalize +no-unicode-database+))

(defun unicode-cased-p (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore char))
  (%refuse 'unicode-cased-p +no-unicode-database+))

(defun unicode-case-ignorable-p (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore char))
  (%refuse 'unicode-case-ignorable-p +no-unicode-database+))

(defun unicode-combining-class (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore char))
  (%refuse 'unicode-combining-class +no-unicode-database+))

(defun unicode-general-category (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore char))
  (%refuse 'unicode-general-category +no-unicode-database+))

(defun unicode-decimal-value (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10)."
  (declare (ignore char))
  (%refuse 'unicode-decimal-value +no-unicode-database+))

(defun unicode-numeric-value (char)
  "REFUSAL: the host's Unicode is the cross-check's oracle only (internal record of 2026-12-10, internal record of 2026-12-11)."
  (declare (ignore char))
  (%refuse 'unicode-numeric-value +no-unicode-database+))

;;; ------------------------------------------- DOM AND XPATH'S OWN (internal record of 2026-12-12)
;;; The names the DOM and XPath reached in SBCL's packages until internal record of 2026-12-12
;;; (decision of 2026-12-12), each given its CCL form, so DOM + XPath load and answer
;;; on CCL with no shim. Measured by internal record of 2026-12-12's probes and the ccl-smoke
;;; label (test/ccl-smoke.lisp): the same values as SBCL's.

(defun hash-table-weakness (table)
  "EQUAL: TABLE's weakness, CCL:HASH-TABLE-WEAK-P's :KEY or :VALUE, or NIL
   — the kinds MAKE-HASH-TABLE* maps SBCL's to, so a copy of TABLE
   (ENGINE-SCOPE-FRESH-VALUE) asks for the weakness TABLE has."
  (ccl:hash-table-weak-p table))

(defun hash-table-synchronized-p (table)
  "PORTABLE: T. Every table MAKE-HASH-TABLE* makes here is :SHARED T, which
   any thread may write (decision of 2026-12-11), and so is CCL's default table."
  (declare (ignore table))
  t)

(defvar *locked-tables-lock* (ccl:make-lock "locked hash tables")
  "The one lock WITH-LOCKED-HASH-TABLE takes, whatever the table.")

(defmacro with-locked-hash-table ((table) &body body)
  "PORTABLE: BODY under *LOCKED-TABLES-LOCK* (CCL:WITH-LOCK-GRABBED, a
   recursive lock). CCL's shared tables make each GETHASH and SETF GETHASH
   safe across threads without a lock, and name no lock of a table's own; a
   compound operation (a test and a store) is atomic against every other
   section here. Coarser than SBCL's per-table lock: two sections on two
   tables wait for each other."
  `(progn ,table
          (ccl:with-lock-grabbed (*locked-tables-lock*) ,@body)))

(defun %physical-memory ()
  "The machine's physical memory in bytes: sysconf(3)'s _SC_PHYS_PAGES times
   _SC_PAGESIZE (darwin's names 200 and 29, Linux's 85 and 30)."
  (flet ((sysconf (name) (ccl:external-call "sysconf" :int name :signed-fullword)))
    #+darwin-target (* (sysconf 200) (sysconf 29))
    #+linux-target (* (sysconf 85) (sysconf 30))
    #-(or darwin-target linux-target) (%refuse 'dynamic-space-size "no physical memory size on this target")))

(defun dynamic-space-size ()
  "PORTABLE: the bytes the heap may grow to. CCL has no fixed heap: it
   reserves address space far past the machine (CCL::%RESERVEDBYTES, 368 GB
   on this plan's Intel) and grows into it, so the bound is the lesser of
   that and the machine's physical memory. The host guard's lines are then
   halves of the machine, not of a --dynamic-space-size: a weaker guard
   than SBCL's, as internal record of 2026-12-12 foresaw."
  (min (ccl::%reservedbytes) (%physical-memory)))

(defun bytes-consed-between-gcs ()
  "EQUAL: the bytes allocated between two collections
   (CCL:LISP-HEAP-GC-THRESHOLD)."
  (ccl:lisp-heap-gc-threshold))

(defun gc (&key full gen)
  "EQUAL: a collection (CCL:GC), every generation whatever FULL or GEN; no
   termination function is run (FULL-GC runs them)."
  (declare (ignore full gen))
  (ccl:gc))

(defvar *after-gc-functions* '()
  "PORTABLE: the functions called, in order, after each collection
   (SB-EXT:*AFTER-GC-HOOKS*'s contract), by %RUN-AFTER-GC-HOOKS, CCL's
   post-GC hook. The interface's *AFTER-GC-HOOKS* is a symbol macro naming
   it, as SBCL's names SB-EXT's own list.")

(define-symbol-macro *after-gc-hooks* *after-gc-functions*)

(defun %run-after-gc-hooks ()
  "Call each of *AFTER-GC-FUNCTIONS*: CCL's post-GC hook (CCL::ADD-GC-HOOK
   :POST-GC), installed once, below."
  (dolist (hook *after-gc-functions*)
    (funcall hook)))

(ccl::add-gc-hook '%run-after-gc-hooks :post-gc)

(defun %fixnum-wrap (n)
  "N wrapped into the fixnum range, as a fixnum sum overflowing wraps."
  (let ((m (- most-positive-fixnum most-negative-fixnum -1)))
    (+ most-negative-fixnum (mod (- n most-negative-fixnum) m))))

(defmacro atomic-incf (place &optional (diff 1))
  "EQUAL, its value converted: PLACE, a fixnum in a CAR, CDR, SVREF or
   structure slot, incremented by DIFF atomically (CCL::ATOMIC-INCF-DECF,
   which answers the NEW value; measured, internal record of 2026-12-12), answering the OLD
   value as SBCL's does, the arithmetic wrapping as both wrap."
  (let ((d (gensym "DIFF")))
    `(let ((,d ,diff))
       (%fixnum-wrap (- (ccl::atomic-incf-decf ,place ,d) ,d)))))

(defmacro atomic-decf (place &optional (diff 1))
  "EQUAL, its value converted: PLACE decremented by DIFF atomically, as
   ATOMIC-INCF; the OLD value."
  (let ((d (gensym "DIFF")))
    `(let ((,d ,diff))
       (%fixnum-wrap (+ (ccl::atomic-incf-decf ,place (- ,d)) ,d)))))

(defmacro declaim-always-bound (&rest names)
  "PORTABLE: nothing. CCL has no such declaration; a read of NAMES keeps its
   unbound check, which SBCL's declamation removes (a speed, not an answer)."
  (declare (ignore names))
  '(progn))

(defun make-weak-pointer (object)
  "PORTABLE: a weak pointer to OBJECT: a CCL weak POPULATION of one
   (CCL:MAKE-POPULATION :TYPE :LIST), which the collector empties once
   nothing else holds OBJECT."
  (ccl:make-population :type :list :initial-contents (list object)))

(defun weak-pointer-value (pointer)
  "PORTABLE: (values OBJECT T) while POINTER's object lives, else (values
   NIL NIL): SB-EXT:WEAK-POINTER-VALUE's contract, from the population's
   contents."
  (let ((contents (ccl:population-contents pointer)))
    (if contents
        (values (car contents) t)
        (values nil nil))))

(defun float-nan-p (float)
  "EQUAL: whether the float FLOAT is a NaN: CCL::NAN-OR-INFINITY-P and not
   CCL::INFINITY-P, read from its bits, so no comparison traps."
  (and (ccl::nan-or-infinity-p float)
       (not (ccl::infinity-p float))))

(defun float-infinity-p (float)
  "EQUAL: whether the float FLOAT is an infinity, either sign
   (CCL::INFINITY-P)."
  (and (ccl::infinity-p float) t))

(defun primitive-object-size (object)
  "EQUAL: the bytes OBJECT itself occupies in the heap, as CCL's own
   HEAP-UTILIZATION counts an object's physical size (lib/misc.lisp): a
   cons CONS.SIZE; a uvector its data (the target's data-size function of
   its typecode and UVSIZE) and header, rounded to 16; an immediate 0."
  (cond ((consp object) target::cons.size)
        ((ccl::uvectorp object)
         (let ((data (funcall (arch::target-array-data-size-function
                               (ccl::backend-target-arch ccl::*host-backend*))
                              (ccl::typecode object) (ccl::uvsize object))))
           (logandc2 (+ data 8 15) 15)))
        (t 0)))

(defun native-namestring (pathname &key as-file)
  "EQUAL: PATHNAME as the operating system spells it, no Lisp escapes
   (CCL:NATIVE-TRANSLATED-NAMESTRING); AS-FILE, a directory's without its
   slash."
  (let ((name (ccl:native-translated-namestring pathname)))
    (if (and as-file (> (length name) 1) (char= #\/ (char name (1- (length name)))))
        (subseq name 0 (1- (length name)))
        name)))

(defun md5sum-sequence (octets)
  "PORTABLE: the MD5 digest of the octet vector OCTETS, 16 octets, by
   ironclad's MD5 (IRONCLAD:DIGEST-SEQUENCE): the engine's own dependency
   for fn:hash (src/fn/fn40-hash.lisp), looked up when called, since this
   layer loads before it. REFUSED when ironclad is not loaded."
  (let ((digest (and (find-package "IRONCLAD") (find-symbol "DIGEST-SEQUENCE" "IRONCLAD"))))
    (if (and digest (fboundp digest))
        (funcall digest :md5 octets)
        (%refuse 'md5sum-sequence "an MD5 needs ironclad loaded"))))

(defun function-lambda-list (function)
  "EQUAL: FUNCTION's lambda list (CCL:ARGLIST's first value), as
   %FUN-LAMBDA-LIST."
  (values (ccl:arglist function)))

(define-symbol-macro +shrinks-in-place+ nil)

(defmacro re-exported (name symbol)
  "Assert, when this file loads, that the interface's NAME is SYMBOL, CCL's
   own symbol interface.lisp imports (internal record of 2026-12-12), as facade.lisp asserts
   SBCL's."
  `(assert (eq ',name ',symbol)))

(re-exported fundamental-character-input-stream ccl:fundamental-character-input-stream)

(re-exported stream-read-char ccl:stream-read-char)

(re-exported class-precedence-list ccl:class-precedence-list)

(re-exported class-slots ccl:class-slots)

(re-exported slot-definition-name ccl:slot-definition-name)

;;; ------------------------------------------------- A STORE'S VALUE (internal record of 2026-12-12)
;;; ARM CCL 1.14 (darm64cl) compiles the VALUE of a store into a specialised
;;; vector in the representation its consumer asked for: when the consumer
;;; is another specialised store, an unboxed register, which the first
;;; store then unboxes in place and hands on as if it were boxed (CCL's
;;; compiler/ARM64/arm642.lisp, ARM642-VSET: the value is targeted by
;;; ARM642-TARGET-REG-FOR-ASET). The engine met a false TYPE-ERROR for every
;;; document it parsed (SCAFFOLD-INTERN-NAMES); standalone, a bogus object, a
;;; memory fault (double-float), or a silent 0
;;; (internal record of 2026-12-12/). A store whose new value is a
;;; VARIABLE's is right, so the last pair stores through one and returns it.
;;; x86-64 CCL 1.14 (dx86cl64) has the defect too, standalone: a memory
;;; fault, a failing error report or a silent 0 by element types
;;; (internal record of 2026-12-13/); this macro is
;;; every CCL's.
(defmacro setf-value (&rest pairs &environment env)
  "PORTABLE: (SETF . PAIRS), its value the last new value, returned from the
   store variable of the last place's SETF expansion rather than from the
   store itself, so a specialised store's value used as another's new value
   is never the value ARM CCL miscompiles (data/host-differences.sexp
   ccl-arm64-store-value). Subforms are evaluated as SETF evaluates them:
   each place's, then its new value, left to right."
  (when (oddp (length pairs))
    (error "SETF-VALUE: an odd number of arguments, ~s" pairs))
  (let ((leading (butlast pairs 2))
        (place (first (last pairs 2)))
        (value (second (last pairs 2))))
    (multiple-value-bind (temps vals stores setter)
        (get-setf-expansion place env)
      `(progn
         ,@(when leading `((setf ,@leading)))
         (let* (,@(mapcar #'list temps vals)
                (,(first stores) ,value))
           ,setter
           ,(first stores))))))

;;; ------------------------------------------------------------- internal record of 2026-12-12
;;; The names the test system and the umbrella reached in SBCL's packages
;;; (interface.lisp's internal record of 2026-12-12 exports): CCL's own where it has the name,
;;; an EQUAL or PORTABLE definition, or a REFUSAL for what only an SBCL
;;; image answers (its structure descriptions, its introspection, its child).
(re-exported fundamental-character-output-stream ccl:fundamental-character-output-stream)

(re-exported fundamental-binary-output-stream ccl:fundamental-binary-output-stream)

(re-exported stream-write-char ccl:stream-write-char)

(re-exported stream-write-byte ccl:stream-write-byte)

(defgeneric stream-write-sequence (stream sequence &optional start end)
  (:documentation
   "PORTABLE: Gray streams' WRITE-SEQUENCE method, which CCL does not name: its
    WRITE-SEQUENCE calls CCL:STREAM-WRITE-VECTOR (or STREAM-WRITE-LIST), never
    this, so a method here is reached only by a direct call (internal record of 2026-12-12)."))

(re-exported class-direct-subclasses ccl:class-direct-subclasses)

(re-exported specializer-direct-methods ccl:specializer-direct-methods)

(re-exported method-generic-function ccl:method-generic-function)

(re-exported generic-function-name ccl:generic-function-name)

(defun string-to-octets (string &key (external-format :utf-8) (start 0) end null-terminate)
  "EQUAL: STRING's octets in EXTERNAL-FORMAT (CCL:ENCODE-STRING-TO-OCTETS),
   a 0 after them with NULL-TERMINATE. CCL's encoder is not the engine's
   (data/host-differences.sexp engine-octet-codecs): the engine encodes with
   TEXT:ENCODE-STRING; this is the tests' oracle."
  (multiple-value-bind (octets length)
      (ccl:encode-string-to-octets string :external-format external-format :start start :end end)
    (let ((out (make-array (+ length (if null-terminate 1 0))
                           :element-type '(unsigned-byte 8) :initial-element 0)))
      (replace out octets :end2 length)
      out)))

(defun octets-to-string (octets &key (external-format :utf-8) (start 0) end)
  "EQUAL: OCTETS read as EXTERNAL-FORMAT (CCL:DECODE-STRING-FROM-OCTETS).
   CCL substitutes for ill-formed input where SBCL signals
   (data/host-differences.sexp engine-octet-codecs)."
  (ccl:decode-string-from-octets octets :external-format external-format :start start :end end))

(defmacro without-package-locks (&body body)
  "PORTABLE: BODY with CCL's warning on redefining its own functions off
   (CCL::*WARN-IF-REDEFINE-KERNEL*): CCL locks no other package."
  `(let ((ccl:*warn-if-redefine-kernel* nil)) ,@body))

(define-condition timeout (serious-condition)
  ((seconds :initarg :seconds :initform nil :reader timeout-seconds))
  (:report (lambda (condition stream)
             (format stream "Timeout after ~a seconds" (timeout-seconds condition))))
  (:documentation
   "PORTABLE: what WITH-TIMEOUT signals when its body outlives its bound, a
    SERIOUS-CONDITION as SB-EXT:TIMEOUT is."))

(defun call-with-timeout (seconds thunk)
  "WITH-TIMEOUT's body: THUNK called, and a process that interrupts this one
   with TIMEOUT after SECONDS unless THUNK has returned."
  (let* ((target ccl:*current-process*)
         (done nil)
         (timer (ccl:process-run-function
                 "with-timeout"
                 (lambda ()
                   (sleep seconds)
                   (unless done
                     (ccl:process-interrupt target
                                            (lambda ()
                                              (unless done
                                                (error 'timeout :seconds seconds)))))))))
    (unwind-protect (funcall thunk)
      (setf done t)
      (ccl:process-kill timer))))

(defmacro with-timeout (seconds &body body)
  "PORTABLE: BODY, signalling TIMEOUT in this thread if it runs longer than
   SECONDS (a process that interrupts it: CCL has no timer of SBCL's kind)."
  `(call-with-timeout ,seconds (lambda () ,@body)))

(defun seed-random-state (&optional state)
  "PORTABLE: a random state seeded by the integer STATE, the same for the same
   seed in every CCL image (CCL::INITIALIZE-MRG31K3P-STATE: six words, each
   below its modulus and none all zero). CCL's generator is not SBCL's, so a
   seed gives other numbers (data/host-differences.sexp seeded-random-generator).
   STATE NIL or T: a fresh state, as MAKE-RANDOM-STATE gives."
  (if (integerp state)
      (flet ((word (i modulus) (1+ (mod (ldb (byte 32 (* 32 i)) (abs state)) (1- modulus)))))
        (ccl::initialize-mrg31k3p-state (word 0 4294967087) (word 1 4294967087) (word 2 4294967087)
                                        (word 3 4294944443) (word 4 4294944443) (word 5 4294944443)))
      (make-random-state (if (eq state t) t nil))))

(defun symbol-global-value (symbol)
  "EQUAL: SYMBOL's global value, past every dynamic binding
   (CCL::%SYM-GLOBAL-VALUE)."
  (ccl::%sym-global-value symbol))

(defun (setf symbol-global-value) (value symbol)
  "EQUAL: set SYMBOL's global value (CCL::%SET-SYM-GLOBAL-VALUE)."
  (ccl::%set-sym-global-value symbol value))

(define-symbol-macro *runtime-pathname* (ccl::kernel-path))

(define-symbol-macro *core-pathname* ccl:*heap-image-name*)

(define-symbol-macro *gc-run-time* (ccl:gctime))

(defun run-program (program arguments &rest keys)
  "REFUSAL: SBCL's child process, its keys and its process object; the tests
   that call it start an SBCL child. CCL:RUN-PROGRAM is CCL's equal, its keys
   not SBCL's."
  (declare (ignore program arguments keys))
  (%refuse 'run-program "SB-EXT:RUN-PROGRAM's keys and process object; CCL:RUN-PROGRAM's differ"))

(defun process-alive-p (process)
  "REFUSAL: RUN-PROGRAM's process (refused here)."
  (declare (ignore process))
  (%refuse 'process-alive-p "RUN-PROGRAM is refused on CCL"))

(defun process-wait (process &optional check-for-stopped)
  "REFUSAL: RUN-PROGRAM's process (refused here)."
  (declare (ignore process check-for-stopped))
  (%refuse 'process-wait "RUN-PROGRAM is refused on CCL"))

(defun process-kill (process signal &optional whom)
  "REFUSAL: RUN-PROGRAM's process (refused here)."
  (declare (ignore process signal whom))
  (%refuse 'process-kill "RUN-PROGRAM is refused on CCL"))

(defun search-roots (weak-pointers &rest keys)
  "REFUSAL: SBCL's search of the heap for what keeps an object alive."
  (declare (ignore weak-pointers keys))
  (%refuse 'search-roots "CCL has no heap path search"))

(defconstant double-float-positive-infinity ccl::double-float-positive-infinity
  "EQUAL: the double float +infinity (CCL::DOUBLE-FLOAT-POSITIVE-INFINITY).")

(defconstant double-float-negative-infinity ccl::double-float-negative-infinity
  "EQUAL: the double float -infinity (CCL::DOUBLE-FLOAT-NEGATIVE-INFINITY).")

(defun thread-yield ()
  "EQUAL: let another thread run (CCL:PROCESS-ALLOW-SCHEDULE)."
  (ccl:process-allow-schedule))

(defun thread-name (thread)
  "EQUAL: THREAD's name (CCL:PROCESS-NAME)."
  (ccl:process-name thread))

(defun list-all-threads ()
  "EQUAL: every live thread (CCL:ALL-PROCESSES)."
  (ccl:all-processes))

(defun getenv (name)
  "EQUAL: the environment variable NAME, or NIL (CCL:GETENV)."
  (ccl:getenv name))

(defun setenv (name value overwrite)
  "EQUAL: set the environment variable NAME to VALUE, unless it is set and
   OVERWRITE is 0 (CCL:SETENV); 0, as setenv(3) answers."
  (ccl:setenv name value (not (eql overwrite 0)))
  0)

(defun unsetenv (name)
  "EQUAL: remove the environment variable NAME (CCL:UNSETENV); 0."
  (ccl:unsetenv name)
  0)

(defun symlink (old new)
  "EQUAL: make NEW a symbolic link to OLD, symlink(2) on their native
   namestrings: 0, or an error naming errno's text, as SB-POSIX signals
   SYSCALL-ERROR."
  (let ((from (native-namestring old)) (to (native-namestring new)))
    (if (minusp (ccl:with-cstrs ((a from) (b to))
                  (ccl:external-call "symlink" :address a :address b :int)))
        (error "symlink ~a ~a: ~a" from to (strerror (ccl::%get-errno)))
        0)))

(defun unlink (path)
  "EQUAL: remove the file PATH, unlink(2) on its native namestring: 0, or an
   error naming errno's text, as SB-POSIX signals SYSCALL-ERROR."
  (let ((name (native-namestring path)))
    (if (minusp (ccl:with-cstrs ((a name))
                  (ccl:external-call "unlink" :address a :int)))
        (error "unlink ~a: ~a" name (strerror (ccl::%get-errno)))
        0)))

(defun find-function-callees (function &rest keys)
  "REFUSAL: SB-INTROSPECT's reading of a compiled function's constants."
  (declare (ignore function keys))
  (%refuse 'find-function-callees "CCL has no SB-INTROSPECT"))

(defun find-function-callers (function &rest keys)
  "REFUSAL: SB-INTROSPECT's search of the heap's code for a function's callers."
  (declare (ignore function keys))
  (%refuse 'find-function-callers "CCL has no SB-INTROSPECT"))

(defun general-category (char)
  "REFUSAL: the host's general category as a keyword (SB-UNICODE's)."
  (declare (ignore char))
  (%refuse 'general-category +no-unicode-database+))

(deftype character-decoding-error ()
  "PORTABLE: no condition: CCL's decoders substitute U+FFFD and signal nothing
   (data/host-differences.sexp engine-octet-codecs), so a handler for it is
   never taken."
  'nil)

(defun find-defstruct-description (name)
  "REFUSAL: SBCL's structure description."
  (declare (ignore name))
  (%refuse 'find-defstruct-description "CCL's structure descriptions are not SBCL's"))

(defun dd-slots (description)
  "REFUSAL: SBCL's structure description."
  (declare (ignore description))
  (%refuse 'dd-slots "CCL's structure descriptions are not SBCL's"))

(defun dsd-name (slot)
  "REFUSAL: SBCL's slot description."
  (declare (ignore slot))
  (%refuse 'dsd-name "CCL's structure descriptions are not SBCL's"))

(defun dsd-accessor-name (slot)
  "REFUSAL: SBCL's slot description."
  (declare (ignore slot))
  (%refuse 'dsd-accessor-name "CCL's structure descriptions are not SBCL's"))

(defun dsd-type (slot)
  "REFUSAL: SBCL's slot description."
  (declare (ignore slot))
  (%refuse 'dsd-type "CCL's structure descriptions are not SBCL's"))

(defun dsd-default (slot)
  "REFUSAL: SBCL's slot description."
  (declare (ignore slot))
  (%refuse 'dsd-default "CCL's structure descriptions are not SBCL's"))

(defun %fun-name (function)
  "EQUAL: a function object's name (CCL:FUNCTION-NAME)."
  (ccl:function-name function))

(defun scrub-control-stack ()
  "PORTABLE: nothing; CCL's collector scans the stack's live frames only."
  nil)

(defconstant +find-symbol-function-name+ 'ccl::%find-symbol
  "EQUAL: the reader's internal symbol lookup (CCL::%FIND-SYMBOL, of a string,
   its length and a package: not SBCL's arguments).")

;;; ----------------------------------------------------- internal record of 2026-12-12: the map key
(declaim (inline %fnv-step))

(defun %fnv-step (hash code)
  "HASH, 32 bits, with CODE's low 32 bits folded in: one FNV-1a step."
  (declare (type (unsigned-byte 32) hash) (type integer code) (optimize speed))
  (logand #xFFFFFFFF (* (logxor hash (logand code #xFFFFFFFF)) 16777619)))

(defun %equal-hash (object depth)
  "EQUAL-HASH of OBJECT, 32 bits before the final mix: a string by every
   character's code, a cons by its first 64 elements (and the tail's SXHASH
   past them) each to DEPTH levels, anything else by SXHASH."
  (declare (type fixnum depth) (optimize speed))
  (let ((hash 2166136261))
    (declare (type (unsigned-byte 32) hash))
    (typecase object
      (string
       (dotimes (i (length object) hash)
         (setf hash (%fnv-step hash (char-code (char object i))))))
      (cons
       (if (<= depth 0)
           (logand #xFFFFFFFF (sxhash object))
           (loop for tail = object then (cdr tail)
                 for n fixnum from 0
                 while (and (consp tail) (< n 64))
                 do (setf hash (%fnv-step hash (%equal-hash (car tail) (1- depth))))
                 finally (return (%fnv-step hash (%equal-hash tail 0))))))
      (t (logand #xFFFFFFFF (sxhash object))))))

(defun equal-hash (object)
  "PORTABLE: an EQUAL-consistent hash of OBJECT, a non-negative fixnum, that
   spreads short strings: the XDM map key's (SAME-KEY-HASH). CCL's SXHASH
   gives the 421,875 three-character keys of QT3 same-key-023 77,824 values
   and a table of them degrades towards a list
   (data/host-differences.sexp sxhash-short-strings); this reads every
   character (FNV-1a, then a final mix), 421,875 values. A cons is hashed
   by its elements, four levels deep, so CANONICAL-KEY's lists of strings
   spread too; anything else is SXHASH's."
  (let ((hash (%equal-hash object 4)))
    (declare (type (unsigned-byte 32) hash))
    (setf hash (logand #xFFFFFFFF (+ hash (ash hash 13)))
          hash (logxor hash (ash hash -7))
          hash (logand #xFFFFFFFF (+ hash (ash hash 3)))
          hash (logxor hash (ash hash -17))
          hash (logand #xFFFFFFFF (+ hash (ash hash 5))))
    hash))

;;; ------------------------------------- internal record of 2026-12-13: a stream another thread uses
;;; CCL 1.14's OPEN makes a file stream PRIVATE to the thread that opened it
;;; (:SHARING :PRIVATE, the default): another thread's read or close signals
;;; `Stream ... is private to ...'. The streaming parse opens its window in
;;; the caller's thread and its producer thread reads and closes it, so on
;;; CCL the XSLT suite's first streamed source killed the image
;;; (internal record docs/investigations/plan-1074/). :SHARING :LOCK lets any thread use it.
(defun open-shared (filespec &rest options)
  "PORTABLE: OPEN FILESPEC with OPTIONS for a stream that a thread other than
   this one reads or closes: :SHARING :LOCK on CCL, whose file streams are
   otherwise private to the opening thread (data/host-differences.sexp
   ccl-thread-private-streams)."
  (apply #'open filespec :sharing :lock options))

;;; ------------------------------------------- internal record of 2026-12-13: the environment's names
;;; CCL 1.14 has no POSIX-ENVIRON: fn:available-environment-variables answered
;;; the empty sequence while fn:environment-variable('USER') answered a value
;;; (XSLT 3.0 function-1501, function-1601). C's environ, read here; each
;;; entry decoded as UTF-8, as SBCL's POSIX-ENVIRON decodes it.
(defun posix-environ ()
  "PORTABLE: the process's environment, a list of `NAME=VALUE' strings decoded
   as UTF-8, read from C's environ (SB-EXT:POSIX-ENVIRON's answer)."
  (let ((envp (ccl:%get-ptr (ccl:foreign-symbol-address "environ"))))
    (loop for i from 0
          for entry = (ccl:%get-ptr envp (* i 8))
          until (ccl:%null-ptr-p entry)
          collect (ccl::%get-utf-8-cstring entry))))

;;; ---------------------------------------- internal record of 2026-12-13: the working directory
;;; CCL 1.14's *DEFAULT-PATHNAME-DEFAULTS* is #P"" (SBCL's the absolute
;;; directory it started in): a file still opens relative to the process's
;;; directory, but a base URI built by merging with it stays relative. The
;;; XSLT 3.0 suite's result-document-0102 read the base URI of a secondary
;;; result "out/second.xml" where SBCL gives "/.../out/second.xml".
(defun default-directory ()
  "PORTABLE: the working directory, an absolute pathname: the base of a
   relative path or URI. *DEFAULT-PATHNAME-DEFAULTS* merged with CCL's current
   directory, so #P\"\" is the directory itself (data/host-differences.sexp
   default-pathname-defaults)."
  (merge-pathnames *default-pathname-defaults* (ccl:current-directory)))
