;;;; src/dom/engine-scope.lisp — WITH-ENGINE-SCOPE (internal record of 2026-11-19, decision of 2026-11-19;
;;;; internal record of 2026-11-18 R5): the evaluator's run state that a request writes to its
;;;; GLOBAL value — nothing binds it anywhere — bound FRESH at the outermost
;;;; engine entry, so a request's writes stay its own and an overlapping
;;;; request on another thread never sees them.
;;;;
;;;; WHAT IS BOUND is *ENGINE-SCOPE-SPECIALS*, the specials census's :FRESH
;;;; rows (tools/specials-census.lisp, *ENGINE-SCOPE*), whose CHECK holds the
;;;; two equal and holds every eval-time special written globally to a
;;;; judgment: bound here, or SHARED for a reason the census names (a
;;;; registration made at load, a memo whose contents are a function of its
;;;; key, a property filed against an object — a document, a result, a
;;;; compiled stylesheet — that outlives the call, a channel the caller binds
;;;; and reads after, the creation counter every tree's order comes from).
;;;; A new special written at eval time with neither goes red there.
;;;;
;;;; FRESH, not the shared object: a binding to the global's own hash table
;;;; isolates nothing, since a mutation writes the object. A hash table is
;;;; bound to a new one of its test, weakness and synchronization holding the
;;;; global's entries; a list to a copy; an adjustable vector to a copy; any
;;;; other value to itself (a binding already isolates a SETF of it).
;;;;
;;;; THE DOORS (internal record of 2026-11-18 S1 H4, the top binders): CALL-WITH-TRANSFORM-SCOPE,
;;;; %COMPILE-STYLESHEET, EVAL-S-XQUERY-1, EVAL-MODULE-1, PARSE-PRODUCTION,
;;;; EVAL-IR-WITH-ENVIRONMENT, OPEN-STREAM-DOCUMENT, SCAFFOLD-SCAN and
;;;; CALL-WITH-CODE-TRUST. Only the OUTERMOST binds: inside a scope an entry
;;;; is a plain call, so a transform's thousand XPath evaluations share the
;;;; transform's run state, as they always have.
;;;;
;;;; The specials live in later layers (xslt, fn) than this file: they are
;;;; named by package and symbol name and resolved when first met, and a
;;;; name whose package this image has not loaded is not bound.

(in-package #:cl-xml-vocabularies/dom)

(defparameter *engine-scope-specials*
  '(("CL-XML-VOCABULARIES/DOM" "*SUPPRESS-INDENTATION-CASE-WARNED*")
    ("CL-XML-VOCABULARIES/XSLT" "*CURRENT-INSTRUCTION*")
    ("CL-XML-VOCABULARIES/XSLT" "*PENDING-ATOMIC*")
    ("CL-XML-VOCABULARIES/XSLT" "*TOP-LEVEL-ITEM-SEEN*")
    ("CL-XML-VOCABULARIES/XSLT" "*VARIABLE-EVALUATION-ERRORS*"))
  "(PACKAGE-NAME SYMBOL-NAME) of each special WITH-ENGINE-SCOPE binds fresh:
   the specials census's :FRESH rows, in its order (SPECIALS-CENSUS:
   ENGINE-SCOPE-TABLE renders this list; its CHECK is red when the two
   differ).")

(defvar *in-engine-scope* nil
  "True inside the outermost WITH-ENGINE-SCOPE of this thread: an inner
   entry binds nothing. A new thread starts outside every scope.")

(defvar *engine-scope-symbols-cache* nil
  "*ENGINE-SCOPE-SPECIALS* resolved, once every one of them is: their
   symbols. NIL until then, and each outermost entry resolves afresh, so a
   layer loaded later (xslt after an XPath-only image) is bound once it is
   there.")

(defun engine-scope-symbols ()
  "The symbols of *ENGINE-SCOPE-SPECIALS* this image has, bound: from the
   cache when every one resolved, else resolved now (and cached when every
   one does)."
  (or *engine-scope-symbols-cache*
      (let* ((found (loop for (package name) in *engine-scope-specials*
                          for p = (find-package package)
                          for s = (and p (find-symbol name p))
                          when (and s (boundp s)) collect s)))
        (when (= (length found) (length *engine-scope-specials*))
          (setf *engine-scope-symbols-cache* found))
        found)))

(defun engine-scope-fresh-value (value)
  "A FRESH value carrying VALUE's contents: a hash table a new one of the
   same test, weakness and synchronization holding VALUE's entries; a list
   a copy; an adjustable vector a copy; any other value itself."
  (typecase value
    (hash-table
     (let ((table (host:make-hash-table* :test (hash-table-test value)
                                         :weakness (host:hash-table-weakness value)
                                         :synchronized (host:hash-table-synchronized-p value)
                                         :size (max 16 (hash-table-count value)))))
       (maphash (lambda (k v) (setf (gethash k table) v)) value)
       table))
    (cons (copy-list value))
    ((and vector (not simple-array) (not string))
     (make-array (length value) :adjustable t :fill-pointer (length value)
                                :element-type (array-element-type value)
                                :initial-contents value))
    (t value)))

;;; QUOTAS (internal record of 2026-11-22, decision of 2026-11-22; the Rust port's shape and codes,
;;; internal record of 2026-11-22 and internal record of 2026-11-22). The HOST's limits on each evaluation of text it
;;; did not author — a step budget, a deadline, a memory ceiling (the
;;; ledger's, internal record of 2026-11-22), a stack ceiling — none by default, so an
;;; evaluation no host limits is the evaluation it was. The image's heap is
;;; no limit on the text: the HOST GUARD below reads it, for the machine
;;; (internal record of 2026-11-24). The outermost engine scope arms a METER from them; an
;;; inner door shares it, so a nested fn:transform, xsl:evaluate or
;;; fn:load-xquery-module is held to the outer evaluation's limits. Each
;;; limit reached is QUOTA-EXCEEDED: the code XPDY0130 (XPath 3.1's and
;;; XQuery 3.1's code for an implementation-dependent limit), its report led
;;; by the quota's name as the port's message is. It is an ERROR, so a host's
;;; handler on ERROR sees it (internal record of 2026-12-17; a SERIOUS-CONDITION until then), yet
;;; no xsl:try or XQuery try/catch catches it (%TRY-MAY-CATCH-P declines it),
;;; and the meter remembers it: every later step of that evaluation is
;;; refused too, and the outermost scope refuses again if it was swallowed.
(defvar *evaluation-quota* nil
  "The host's limits on each evaluation it runs: an EVALUATION-QUOTA, or NIL
   (none — the default). Bound by WITH-EVALUATION-QUOTA, read where the
   outermost engine scope arms its meter (ARM-EVALUATION-METER) and where a
   stylesheet's compilation arms the fold's (COMPILE-TIME-METER).")

(defvar *meter* nil
  "The EVALUATION-METER of the evaluation running on this thread, or NIL —
   no quota, the default, when a step costs one read of this and a branch
   (METER-TICK). Bound at the outermost engine scope while
   *EVALUATION-QUOTA* is set, and to the fold's own meter for a
   stylesheet's compilation.")

(defvar *ledger* nil
  "The meter the ledger's asks on this thread are made to — *METER* when it
   keeps a ledger or a deadline (a ceiling or a deadline: METER-LEDGER-OF),
   else NIL — bound beside *METER* wherever it is bound. With none, an ask
   (WHEN-LEDGER) is one test of this and nothing else: no meter's slot read,
   even under a quota of steps alone (internal record of 2026-11-23). Under a deadline alone
   each ask reads the clock and nothing more (internal record of 2026-11-24).")

;; never unbound, so its read carries no unbound check: the test an
;; unarmed ask makes is the read and the NIL test (internal record of 2026-11-23 S1, the
;; disassembly of one ask)
(host:declaim-always-bound *ledger*)

(defclass evaluation-quota ()
  ((steps :initarg :steps :initform nil :reader quota-steps
          :documentation "Dispatches (METER-TICK) one evaluation may take, or NIL.")
   (deadline-ms :initarg :deadline-ms :initform nil :reader quota-deadline-ms
                :documentation "Wall time from arming, in milliseconds, or NIL.")
   (memory-bytes :initarg :memory-bytes :initform nil :reader quota-memory-bytes
                 :documentation "The ceiling of the evaluation's LEDGER — the bytes
   its builtins ask for before they allocate (METER-ASK, internal record of 2026-11-22); or NIL.
   The heap's level is not held to it: that is the host guard's, for the
   image (internal record of 2026-11-24).")
   (update-list :initarg :update-list :initform nil :reader quota-update-list
                :documentation "The size a pending update list may have when the
   XQUF receiver applies it — its primitives and their content's nodes — or
   NIL (internal record of 2026-11-22; the port's, internal record of 2026-11-22).")
   (stack-bytes :initarg :stack-bytes :initform nil :reader quota-stack-bytes
                :documentation "Control stack below its point at arming, or NIL.")
   (fold-steps :initarg :fold-steps :initform 100000 :reader quota-fold-steps
               :documentation "The step budget of a stylesheet's compile-time
   evaluation (COMPILE-TIME-METER): its own, not the evaluation's."))
  (:documentation "The host's limits on one evaluation (internal record of 2026-11-22): each NIL
   is no limit. The port's Quota (internal record of 2026-11-22), with the fold's budget beside
   it."))

(defun make-evaluation-quota (&key steps deadline-ms memory-bytes stack-bytes (fold-steps 100000)
                                update-list)
  "An EVALUATION-QUOTA of the limits given, each NIL for none; FOLD-STEPS the
   compile-time evaluation's own budget (100,000, the port's FOLD_STEPS)."
  (make-instance 'evaluation-quota :steps steps :deadline-ms deadline-ms
                                   :memory-bytes memory-bytes :stack-bytes stack-bytes
                                   :fold-steps fold-steps :update-list update-list))

(defmacro with-evaluation-quota ((&rest limits &key steps deadline-ms memory-bytes stack-bytes fold-steps
                                                    update-list)
                                 &body body)
  "BODY with every evaluation it runs held to LIMITS (MAKE-EVALUATION-QUOTA's
   keys): the host's opt-in. A limit reached signals QUOTA-EXCEEDED."
  (declare (ignore steps deadline-ms memory-bytes stack-bytes fold-steps update-list))
  `(let ((*evaluation-quota* (make-evaluation-quota ,@limits)))
     ,@body))

(define-condition quota-exceeded (error)
  ((quota :initarg :quota :reader quota-exceeded-quota
          :documentation "The quota's name: quota-steps, quota-deadline,
   quota-memory, quota-stack (the port's), or quota-fold.")
   (detail :initarg :detail :reader quota-exceeded-detail
           :documentation "What was reached, as the port's message says it."))
  (:report (lambda (c stream)
             (format stream "err:XPDY0130 — ~a: ~a"
                     (quota-exceeded-quota c) (quota-exceeded-detail c))))
  (:documentation "An evaluation's quota reached (internal record of 2026-11-22): XPDY0130, led by
   the quota's name. An ERROR (internal record of 2026-12-17), so a host's handler on ERROR sees
   it; yet no catch continues past it: the one door every xsl:try and XQuery
   try/catch passes declines it (XSLT::%TRY-MAY-CATCH-P), the evaluation's
   meter refuses every later step, and the outermost scope refuses again if
   an engine handler on ERROR swallowed it (CALL-WITH-ENGINE-SCOPE)."))

(defun quota-exceeded-code (condition)
  "The error code of every quota's refusal: XPDY0130."
  (declare (ignore condition))
  "XPDY0130")

(define-condition implementation-limit-exceeded (error)
  ((limit :initarg :limit :reader implementation-limit-exceeded-limit
          :documentation "The limit's name, leading the report as a quota's does:
   document-depth (*DOCUMENT-DEPTH-LIMIT*, a parse) or control-stack (a
   recursion that met the end of its thread's stack).")
   (detail :initarg :detail :reader implementation-limit-exceeded-detail
           :documentation "What was refused, and the cell that bounds it."))
  (:report (lambda (c stream)
             (format stream "err:XPDY0130 — ~a: ~a"
                     (implementation-limit-exceeded-limit c)
                     (implementation-limit-exceeded-detail c))))
  (:documentation "An implementation limit of the engine's own, met by the text:
   XPath 3.1 §2.3.1 (spec:xpath-31#id-kinds-of-errors), `limitations may exist
   on the maximum numbers or sizes of various objects. An error must be raised
   if such a limitation is exceeded [err:XPDY0130]'. An ERROR, unlike
   QUOTA-EXCEEDED (the host's limits): a host's ERROR handler, xsl:try and
   XQuery try/catch catch it as err:XPDY0130, as they catch the in-memory
   tree's limits (decision of 2026-12-07)."))

;;; THE HOST GUARD (internal record of 2026-11-24, decisions 824-829; internal record of 2026-11-24's design and
;;; prototype). The heap's level is the IMAGE's — another thread's holding,
;;; the host's own data, garbage not yet collected — so it judges the
;;; machine, never the text: quota-memory is the ledger's alone, and the
;;; level is read by a guard that protects the image. Lazy while the image
;;; has room: SBCL's own collections record the level (HOST-GUARD-AFTER-GC),
;;; arming takes no collection, an armed window reads one slot. Past the
;;; REFUSE line a new arming is refused; while TIGHT every armed window is
;;; 256 steps and reads the level; past the HARD line it refuses the armed
;;; evaluation with the largest ledger. Before either refusal the guard makes
;;; one FULL collection and judges by the level after it, not the raw
;;; reading, which counts older generations' garbage (internal record of 2026-11-24, decision
;;; 858); a host that arms everything still sets its own line. A collection
;;; the window makes inside an armed evaluation is the host's cost, not the
;;; evaluation's: its deadline is moved later by the collection's time
;;; (internal record of 2026-11-24, decision of 2026-11-24; the admission's precedes the deadline). Only
;;; the meter whose window met the line, and the meters it was armed under,
;;; are extended (%METER-EXTEND-DEADLINE): a full collection stops every
;;; thread, and another thread's armed evaluation it stops still loses that
;;; time against its own deadline, as in a collection SBCL makes on its own
;;; (internal record of 2026-11-24 F4, decision of 2026-11-24) — a host running several armed evaluations
;;; at once sets their deadlines with that in mind. The refusal
;;; is HOST-REFUSED, quota-host — the machine is busy, retry — and no
;;; XPDY0130, since the text exceeded nothing.
(define-condition host-refused (serious-condition)
  ((detail :initarg :detail :reader host-refused-detail
           :documentation "What the guard saw: the image's level, the line it
   passed, the steps taken."))
  (:report (lambda (c stream)
             (format stream "quota-host: ~a" (host-refused-detail c))))
  (:documentation "The host guard's refusal (internal record of 2026-11-24, decision of 2026-11-24): the
   image is past a line it can hold, so an armed evaluation is refused — a
   verdict on the machine, not on the text, and RETRYABLE. A
   SERIOUS-CONDITION, not a QUOTA-EXCEEDED nor an ERROR, with no
   error code: XPath 3.1 §2.3.1's XPDY0130 is a limitation the evaluation
   exceeded, and this one exceeded none. So no runner takes it for an
   expected XPDY0130; no host's ERROR handler, XQuery try/catch (XQuery 3.1
   §3.17) or xsl:try (XSLT 3.0 §8.3) catches it; and the meter remembers it,
   refusing every later step of that evaluation by this class."))

(defun host-refused-quota (condition)
  "The name every host refusal is reported by: quota-host."
  (declare (ignore condition))
  "quota-host")

(defun host-refused-retryable-p (condition)
  "True: a host refusal is the machine's state, not the text's, and the same
   text may answer on retry (decision of 2026-11-24)."
  (declare (ignore condition))
  t)

(defvar *host-refuse-line* nil
  "The host's REFUSE line, in bytes of the image's level, past which a new
   arming is refused quota-host (decision of 2026-11-24); NIL for the default
   (HOST-REFUSE-LINE). The host's to set (decision of 2026-11-24).")

(defvar *host-hard-line* nil
  "The host's HARD line, in bytes of the image's level, past which the armed
   evaluation with the largest ledger is refused first (decision of 2026-11-24); NIL
   for the default (HOST-HARD-LINE).")

(defun host-refuse-line ()
  "The REFUSE line in force: the host's (*HOST-REFUSE-LINE*), else half the
   dynamic space less a nursery — the copying collector's line (internal record of 2026-11-24
   S1's D5: a collection of small objects live past about half the space
   lost the image) — 1,459 MiB at --dynamic-space-size 3072 (decision of 2026-11-24)."
  (or *host-refuse-line*
      (floor (- (host:dynamic-space-size) (host:bytes-consed-between-gcs)) 2)))

(defun host-hard-line ()
  "The HARD line in force: the host's (*HOST-HARD-LINE*), else the REFUSE
   line and a quarter nursery (1,497 MiB at 3,072 MB) — still below the 1,576
   MB of small objects whose collection lost internal record of 2026-11-24's sacrificial image."
  (or *host-hard-line*
      (+ (host-refuse-line) (floor (host:bytes-consed-between-gcs) 4))))

(defclass host-guard ()
  ((level :initform (host:dynamic-usage) :accessor host-guard-level
          :documentation "The image's level after the last collection SBCL
   made, in bytes (HOST-GUARD-AFTER-GC).")
   (confirmed :initform nil :accessor host-guard-confirmed
              :documentation "The collection epoch (SB-KERNEL::*GC-EPOCH*,
   replaced by the collecting thread at every collection) of the guard's own
   last full collection (%HOST-GUARD-COLLECTED-LEVEL), or NIL: while it is
   still the epoch no collection has happened since, so a second would read
   the same (decision of 2026-11-24). An epoch, not the level: the after-GC hook
   stores its own reading a few milliseconds later, on another thread.")
   (armed :initform (list 0) :reader host-guard-armed
          :documentation "(CAR) the sum of the ceilings of the evaluations
   armed now: ATOMIC-INCF'd at arming, decremented at the scope's exit.")
   (meters :initform '() :accessor host-guard-meters
           :documentation "The outermost meters armed now, whatever their
   limits (decision of 2026-11-24): the candidates past the HARD line.")
   (lock :initform (host:make-mutex :name "host guard") :reader host-guard-lock
         :documentation "Held while METERS is written."))
  (:documentation "The image's host guard (internal record of 2026-11-24): its level, the armed
   ceilings' sum and the meters armed now. One per image, *HOST-GUARD*."))

(defvar *host-guard* (make-instance 'host-guard)
  "The image's HOST-GUARD: read at every arming and armed window, written by
   the after-GC hook and by each arming and its scope's exit. The image's
   state, not a request's, so shared by design.")

(defun host-guard-after-gc ()
  "The host's after-GC hook, installed once: the image's level recorded. A
   read and a store — SBCL 2.6.9 runs it on its finalizer thread a few
   milliseconds after the collection, so the level is eventually consistent
   (internal record of 2026-11-24 F2).

   It runs on whatever thread the host collects on, at whatever point of a
   LOAD that thread has reached: on Clozure CL it ran while a load was
   re-evaluating HOST-GUARD's DEFCLASS, (SETF HOST-GUARD-LEVEL) had no
   applicable method for that moment, and the error killed the process
   (internal record of 2026-12-13 F4: 1 child of 254). A hook must not signal, so a reading the
   half-loaded world cannot take is DROPPED — the level stays as it was, and
   the next collection's hook stores it again. Nothing else is lost: the
   level was only ever eventually consistent (internal record of 2026-12-14)."
  (handler-case
      (when (boundp '*host-guard*)
        (setf (host-guard-level *host-guard*) (host:dynamic-usage)))
    (error () nil)))

(pushnew 'host-guard-after-gc host:*after-gc-hooks*)

(defun %host-tight-p ()
  "True when the image is TIGHT: its level, the armed ceilings counted in,
   past the lower of the two lines less two nurseries — so the nursery a
   lazy reading lets pass between two readings cannot carry the image past
   a line unseen (internal record of 2026-11-24 F2, F3)."
  (let ((guard *host-guard*))
    (> (+ (host-guard-level guard) (car (host-guard-armed guard)))
       (- (min (host-refuse-line) (host-hard-line))
          (* 2 (host:bytes-consed-between-gcs))))))

(defun %host-guard-collect ()
  "One FULL collection, its level recorded as the guard's and its epoch as
   the one the guard CONFIRMED (decision of 2026-11-24). Past about half the space
   with small objects live a full collection has no room to copy them
   (internal record of 2026-11-24 F3); the lines sit below that, and the host's own line is the
   remedy where an image's live data is near it."
  (host:gc :full t)
  (let ((guard *host-guard*)
        (level (host:dynamic-usage)))
    (setf (host-guard-confirmed guard) host:*gc-epoch*
          (host-guard-level guard) level)))

(defun %host-guard-collected-level ()
  "The image's level after a full collection — what the guard judges by
   before it refuses (decision of 2026-11-24), since a level read without one counts
   every older generation's garbage (internal record of 2026-11-24 S1: 512 MiB of it promoted
   and dropped refused an arming at 655 MiB, and a nursery collection at the
   hard line left it counted). The guard's own last collection's level while
   no collection has happened since (its epoch CONFIRMED), a second reading
   the same; else a new one (%HOST-GUARD-COLLECT)."
  (let ((guard *host-guard*))
    (if (eq (host-guard-confirmed guard) host:*gc-epoch*)
        (host-guard-level guard)
        (%host-guard-collect))))

(defun %host-guard-admit ()
  "A new arming, whatever its limits (decisions of 2026-11-24, 2026-11-24): past the REFUSE
   line, judged again by the level after a full collection
   (%HOST-GUARD-COLLECTED-LEVEL, decision of 2026-11-24) and refused quota-host after 0
   steps only if still past; else nothing."
  (let ((level (host-guard-level *host-guard*))
        (line (host-refuse-line)))
    (when (> level line)
      (setf level (%host-guard-collected-level))
      (when (> level line)
        (error 'host-refused
               :detail (format nil "the image holds ~d of its ~d bytes after a full collection, past its line of ~d, at arming, after 0 steps; the machine is busy, retry"
                               level (host:dynamic-space-size) line))))))

(defun %host-guard-register (meter)
  "METER, armed outermost, among the guard's candidates while it runs; its
   ceiling, if any, counted in the armed sum."
  (let ((guard *host-guard*)
        (ceiling (meter-ceiling meter)))
    (when ceiling
      (host:atomic-incf (car (host-guard-armed guard)) ceiling))
    (host:with-mutex ((host-guard-lock guard))
      (push meter (host-guard-meters guard)))))

(defun %host-guard-unregister (meter)
  "METER no longer among the guard's candidates; its ceiling no longer
   counted (%HOST-GUARD-REGISTER undone)."
  (let ((guard *host-guard*)
        (ceiling (meter-ceiling meter)))
    (when ceiling
      (host:atomic-decf (car (host-guard-armed guard)) ceiling))
    (host:with-mutex ((host-guard-lock guard))
      (setf (host-guard-meters guard) (remove meter (host-guard-meters guard))))))

(defparameter +meter-check-every+ 1024
  "Steps between two reads of the deadline and the host guard (the port's
   CHECK_EVERY), at most, for every armed meter (decision of 2026-11-24); 256 while
   the image is tight. The step budget is exact, and the stack is read at
   every step when a stack ceiling is set.")

(defclass evaluation-meter ()
  ((quota :initarg :quota :reader meter-quota)
   (steps-name :initarg :steps-name :initform "quota-steps" :reader meter-steps-name
               :documentation "The name its step budget refuses by: quota-steps,
   or quota-fold for a compilation's meter.")
   (countdown :initform 0 :accessor meter-countdown
              :documentation "Steps left before the slow path (%METER-CHECK).")
   (window :initform 0 :accessor meter-window
           :documentation "The steps the current countdown started from.")
   (used :initform 0 :accessor meter-used
         :documentation "Steps counted before the current window.")
   (until :initarg :until :initform nil :accessor meter-until
          :documentation "The deadline, in internal real time, or NIL: moved
   later by the time the host guard's own collection takes inside the
   evaluation (%METER-EXTEND-DEADLINE, decision of 2026-11-24).")
   (stack-base :initarg :stack-base :reader meter-stack-base)
   (tripped :initform nil :accessor meter-tripped
            :documentation "The quota that refused, once one has: every later
   step is refused by it.")
   (refusal :initform nil :accessor meter-refusal
            :documentation "The QUOTA-EXCEEDED that refused first, as made: the
   outermost scope signals it again when an engine handler took it for an
   ordinary error (CALL-WITH-ENGINE-SCOPE, internal record of 2026-12-17), so its detail —
   what asked, and how much — reaches the host.")
   (outer :initarg :outer :initform nil :reader meter-outer
          :documentation "The meter this one was armed under — a compilation's
   meter inside an evaluation's — or NIL: each step and each ask is that
   meter's too (internal record of 2026-11-22, internal record of 2026-11-22 R5).")
   (ceiling :initarg :ceiling :initform nil :reader meter-ceiling
            :documentation "The ledger's ceiling its asks are held to: the
   quota's memory, or the outer meter's; NIL, nothing is asked.")
   (ledger :initform 0 :accessor meter-ledger
           :documentation "The bytes the evaluation's builtins have asked for
   (METER-ASK), every ask since arming: it only grows, but for a release
   the engine declares (METER-RELEASE, decision of 2026-11-25)."))
  (:documentation "One evaluation's steps against its EVALUATION-QUOTA (the
   port's Meter, internal record of 2026-11-22): a step is one dispatch of the evaluator
   (METER-TICK). Armed by ARM-EVALUATION-METER or COMPILE-TIME-METER."))

(defun %stack-pointer ()
  "This thread's control stack pointer, as an integer."
  (host:sap-int (host:current-sp)))

(defconstant +control-stack-grows-downward+
  (and (member :stack-grows-downward-not-upward host:+internal-features+) t)
  "Whether SBCL's control stack grows DOWNWARD on this build — x86-64 yes,
   arm64 no. SBCL 2.6 keeps this among its INTERNAL features, not in
   *FEATURES*: the reader conditional `#+stack-grows-downward-not-upward'
   this replaces (2026-10-07) read FALSE everywhere, and on x86-64 also
   signalled a full WARNING, so compile-file failed and the whole XSLT
   system refused to load. Invisible on the arm64 Mac, where the answer is
   NIL either way; found by the first gate on an x86-64 host (WSL2). Moved
   here from src/xslt/instructions.lisp with the headroom it serves
   (CONTROL-STACK-HEADROOM; internal record of 2026-11-27, 2026-11-27).")

(defparameter *recursion-stack-reserve* (* 256 1024)
  "Bytes of control stack kept free under the recursion the engine bounds
   by the stack rather than by a count: below this, the next level is
   refused by name (CONTROL-STACK-EXHAUSTED-P) rather than letting the
   stack run out. Read by XSLT template and xsl:function recursion
   (XSLT::RECURSION-STACK-EXHAUSTED-P), by the two doors every XQuery
   declared function's and XPath inline function item's application
   passes (EVAL::REFUSE-PAST-RECURSION-STACK), and by the XQuery reader's
   descent (XQ::MATCH-PRODUCTION). Running out is not a refusal: the guard
   page met in ordinary code is an unhandled CONTROL-STACK-EXHAUSTED, and
   met while allocating (`while pseudo-atomic') it is fatal and no handler
   can catch it — QT3 K2-InternalVariablesWithout-6 at 3.1 ended two
   measurement images so (internal record of 2026-11-27 F6). XSLT 3.0 lets infinite
   recursion fail 'catastrophically' (XSLT 3.0 §18.2.3 Informal Model for
   Accumulators: processors may fail 'in the same way as they might fail
   in the event of infinite function or template recursion'), and XPath
   3.1 §2.3.1 Kinds of Errors gives an implementation's limit its code,
   err:XPDY0130, so the bound is this engine's to choose; this chooses the
   stack's own size, less a margin, over any fixed count — one level costs
   ~500 bytes for a template and ~1.5 KB for an xsl:function (measured
   2026-09-19), ~720 for an XQuery declared function, ~620 for an inline
   function item and ~4.8 KB for one nested parenthesis of the XQuery
   reader's descent (internal record of 2026-11-27 S1, x86-64), and a count is wrong for all
   of them at once. The reserve also holds what one level does between two
   asks: an expression's IR nests at most PARSER:+IR-NESTING-LIMIT+ levels
   (~250 bytes a level for the deepest walker measured, internal record of 2026-11-27 S1), half
   the reserve. Moved here from src/xslt/instructions.lisp 2026-11-27
   (internal record of 2026-11-27).")

(declaim (inline control-stack-headroom control-stack-exhausted-p))

(defun control-stack-headroom ()
  "Bytes of this thread's control stack left between its pointer and its
   bound, in the direction the stack grows (upward on the arm64 build,
   downward on x86-64: +CONTROL-STACK-GROWS-DOWNWARD+). XSLT's
   RECURSION-STACK-EXHAUSTED-P read it in place until internal record of 2026-11-27."
  (let ((sp (host:sap-int (host:current-sp))))
    (if +control-stack-grows-downward+
        (- sp (host:sap-int (host:current-thread-offset-sap
                             host:thread-control-stack-start-slot)))
        (- (host:sap-int (host:current-thread-offset-sap
                          host:thread-control-stack-end-slot))
           sp))))

(defun control-stack-exhausted-p ()
  "Is the control stack's headroom (CONTROL-STACK-HEADROOM) under
   *RECURSION-STACK-RESERVE*? The engine's one measure of how deep a
   recursion bounded by the stack may go: XSLT's templates and functions,
   XQuery's declared functions and XPath's inline function items, the
   XQuery reader's descent. Each caller refuses by its own name and code
   (internal record of 2026-11-27, decision of 2026-11-27)."
  (< (control-stack-headroom) *recursion-stack-reserve*))

(defun make-evaluation-meter (quota &optional (steps-name "quota-steps") outer)
  "A meter for QUOTA, armed here: the deadline from now and the stack's
   point as they are — no collection and no heap level, the heap being the
   host guard's (internal record of 2026-11-24). An outermost arming (OUTER NIL), whatever its
   limits, is admitted by the guard first (%HOST-GUARD-ADMIT, decisions of 2026-11-24
   and 828). OUTER, the meter it is armed under (a compilation's inside an
   evaluation), takes each of its steps and asks too."
  (unless outer
    (%host-guard-admit))
  (let ((deadline (quota-deadline-ms quota)))
    (make-instance 'evaluation-meter
                   :quota quota :steps-name steps-name :outer outer
                   :ceiling (or (quota-memory-bytes quota) (and outer (meter-ceiling outer)))
                   :until (and deadline
                               (+ (get-internal-real-time)
                                  (ceiling (* deadline internal-time-units-per-second) 1000)))
                   :stack-base (%stack-pointer))))

(defun arm-evaluation-meter ()
  "The meter an outermost engine scope runs under: the one already armed on
   this thread (a compilation's), else one for *EVALUATION-QUOTA*, else NIL."
  (or *meter*
      (and *evaluation-quota* (make-evaluation-meter *evaluation-quota*))))

(defun compile-time-meter ()
  "The meter a stylesheet's compilation runs under (internal record of 2026-11-22, the fold's
   budget): while a quota is bound, one of its own — a step budget alone,
   the quota's FOLD-STEPS, refused as quota-fold — so a use-when, a static
   parameter or a shadow attribute that would spend an evaluation's budget is
   refused at compile time; with none, the meter as it is. Armed under the
   meter in force, which takes each of its steps and asks as well (internal record of 2026-11-22,
   internal record of 2026-11-22 R5): a nested fn:transform's compile spends the outer
   evaluation's budget and ledger beside its own."
  (if *evaluation-quota*
      (make-evaluation-meter (make-evaluation-quota
                              :steps (quota-fold-steps *evaluation-quota*))
                             "quota-fold" *meter*)
      *meter*))

(defun %meter-trip (meter quota detail)
  "Refuse METER's evaluation by QUOTA (a name), remembering it: every later
   step is refused by the same name, and the refusal itself is kept, on METER
   and each meter it was armed under that has none (METER-REFUSAL)."
  (setf (meter-tripped meter) quota
        (meter-countdown meter) 0)
  (let ((refusal (make-condition 'quota-exceeded :quota quota :detail detail)))
    (loop for m = meter then (meter-outer m)
          while m
          unless (meter-refusal m)
            do (setf (meter-refusal m) refusal))
    (error refusal)))

(defun %meter-host-trip (meter detail)
  "Refuse METER's evaluation by the host guard (quota-host, DETAIL),
   remembering it: every later step is refused HOST-REFUSED."
  (setf (meter-tripped meter) "quota-host"
        (meter-countdown meter) 0)
  (error 'host-refused :detail detail))

(defun %meter-refused-again (meter)
  "METER's refusal, already made, made again by its own class: quota-host a
   HOST-REFUSED (decision of 2026-11-24), any other a QUOTA-EXCEEDED by its name."
  (let ((tripped (meter-tripped meter)))
    (if (equal tripped "quota-host")
        (error 'host-refused
               :detail "the evaluation was refused by the host guard, and is refused at every later step; the machine is busy, retry")
        (error 'quota-exceeded :quota tripped
                               :detail "the evaluation was refused, and is refused at every later step"))))

(defun %host-guard-largest (meters)
  "Of METERS not yet refused, the one whose ledger is largest — of equal
   ledgers (steps or a deadline alone keep none), the one with the most
   steps — or NIL."
  (let ((best nil))
    (dolist (m meters best)
      (when (and (null (meter-tripped m))
                 (or (null best)
                     (> (meter-ledger m) (meter-ledger best))
                     (and (= (meter-ledger m) (meter-ledger best))
                          (> (meter-used m) (meter-used best)))))
        (setf best m)))))

(defun %host-guard-refuse-largest (meter level line used)
  "Past the HARD line LINE at LEVEL, from METER's window after USED steps:
   the armed evaluation with the largest ledger refused first (decision of 2026-11-24)
   — METER's own outermost one, refused here, or another thread's, tripped
   quota-host and refused at its next step or ask by class."
  (let* ((self (loop for m = meter then (meter-outer m)
                     until (null (meter-outer m))
                     finally (return m)))
         (victim (%host-guard-largest (adjoin self (host-guard-meters *host-guard*)))))
    (cond ((null victim) nil)
          ((eq victim self)
           (%meter-host-trip self
                             (format nil "the image holds ~d of its ~d bytes, past its hard line of ~d, after ~d steps; this evaluation's ledger of ~d bytes was the largest armed; the machine is busy, retry"
                                     level (host:dynamic-space-size) line used (meter-ledger self))))
          (t (setf (meter-tripped victim) "quota-host"
                   (meter-countdown victim) 0)))))

(defun %meter-extend-deadline (meter duration)
  "METER's deadline, and that of each meter it was armed under (the chain
   %METER-DEADLINE-READ reads), moved DURATION internal time units later:
   the host guard's collection is the host's cost, not the evaluation's
   (internal record of 2026-11-24, decision of 2026-11-24). A meter with no deadline is left as it is,
   and so is every other thread's: an armed evaluation the same collection
   stopped keeps the loss on its own deadline (internal record of 2026-11-24 F4, decision
   866)."
  (loop for m = meter then (meter-outer m)
        while m
        when (meter-until m)
          do (incf (meter-until m) duration)))

(defun %host-guard-window (meter used)
  "The guard at METER's window, after USED steps, while the image is TIGHT:
   the level read; past the HARD line one FULL collection forced
   (%HOST-GUARD-COLLECTED-LEVEL, decision of 2026-11-24) — a nursery one leaves older
   generations' garbage counted (internal record of 2026-11-24 S1) — its time taken off METER's
   deadline (%METER-EXTEND-DEADLINE, decision of 2026-11-24: internal record of 2026-11-24 S2 charged a
   760 ms collection to a 1,000 ms case), and, still past it, the largest
   ledger refused (%HOST-GUARD-REFUSE-LARGEST)."
  (let ((line (host-hard-line)))
    (when (> (host:dynamic-usage) line)
      (let* ((start (get-internal-real-time))
             (level (%host-guard-collected-level)))
        (%meter-extend-deadline meter (- (get-internal-real-time) start))
        (when (> level line)
          (%host-guard-refuse-largest meter level line used))))))

(defun %meter-window-spent (meter)
  "METER's countdown has run out: count its window, refuse by the step
   budget or the deadline if one is reached, read the host guard while the
   image is tight (%HOST-GUARD-WINDOW), and start the next window — the
   steps left in the budget, at most 256 while tight and +METER-CHECK-EVERY+
   otherwise, so every armed evaluation reads the guard (decision of 2026-11-24). The
   heap's level is no verdict here: quota-memory is the ledger's (internal record of 2026-11-24)."
  (let* ((quota (meter-quota meter))
         (used (+ (meter-used meter) (meter-window meter)))
         (budget (quota-steps quota))
         (tight (%host-tight-p)))
    (setf (meter-used meter) used)
    (when (and budget (>= used budget))
      (%meter-trip meter (meter-steps-name meter)
                   (format nil "the step budget of ~d is spent" budget)))
    (when (and (meter-until meter) (>= (get-internal-real-time) (meter-until meter)))
      (%meter-trip meter "quota-deadline"
                   (format nil "the deadline of ~d ms has passed, after ~d steps"
                           (quota-deadline-ms quota) used)))
    (when tight
      (%host-guard-window meter used))
    (let ((window (min (if budget (- budget used) most-positive-fixnum)
                       (if tight 256 +meter-check-every+))))
      (setf (meter-window meter) window
            (meter-countdown meter) (1- window)))))

(defun %meter-check (meter)
  "METER's slow path: a refusal already made refused again; the stack against
   its ceiling (at every step when one is set); then one step of the
   countdown, or the window spent (%METER-WINDOW-SPENT)."
  (let ((tripped (meter-tripped meter))
        (stack (quota-stack-bytes (meter-quota meter))))
    (when tripped
      (%meter-refused-again meter))
    (when stack
      (let ((depth (abs (- (%stack-pointer) (meter-stack-base meter)))))
        (when (>= depth stack)
          (%meter-trip meter "quota-stack"
                       (format nil "~d bytes of stack, at the ceiling of ~d" depth stack)))))
    (if (plusp (meter-countdown meter))
        (decf (meter-countdown meter))
        (%meter-window-spent meter))
    nil))

(defun meter-step (meter)
  "One step of METER's evaluation: a decrement while the countdown runs and
   no stack ceiling is set, else %METER-CHECK; then the same step of the
   meter it was armed under (METER-OUTER), if any."
  (let ((n (meter-countdown meter)))
    (if (and (plusp n) (null (meter-tripped meter))
             (null (quota-stack-bytes (meter-quota meter))))
        (setf (meter-countdown meter) (1- n))
        (%meter-check meter))
    (let ((outer (meter-outer meter)))
      (when outer (meter-step outer)))
    nil))

(defmacro meter-tick ()
  "One step of the evaluation running on this thread, at a dispatch of the
   evaluator (EVAL-XPATH-IR, XQUERY::EVAL-FORM, XSLT::EXECUTE-INSTRUCTION):
   with no quota a read of *METER* and a branch; armed, METER-STEP, which
   signals QUOTA-EXCEEDED once a limit is reached."
  `(let ((meter *meter*))
     (when meter (meter-step meter))))

;;; THE LEDGER (internal record of 2026-11-22, decision of 2026-11-22). A quota is a verdict on the text,
;;; so the memory verdict is the evaluation's own account, not the heap's
;;; level: each builtin that allocates in proportion to its input asks for
;;; its bytes BEFORE it allocates (the port's ask, internal record of 2026-11-22), and the sum
;;; of what the evaluation asked for is held to the ceiling. CL frees nothing
;;; the ledger can see, so the sum only grows: every byte the evaluation was
;;; granted, its garbage included (the port's count is its live bytes). It is
;;; the memory verdict's only judge: the heap reading that once refused
;;; beside it is the host guard's now (internal record of 2026-11-24). Each ask is also
;;; where the deadline is read (internal record of 2026-11-24, decision of 2026-11-23): a builtin that runs
;;; long in one step stops at its next ask past the deadline.
(defun %meter-ask (meter bytes what)
  "Grant BYTES to METER's evaluation for WHAT (a builtin's name), or refuse
   it — quota-memory, `WHAT asks for N bytes, M held, over the ceiling of C',
   M the ledger before the ask — remembering the refusal. A compilation's
   meter asks the meter it was armed under, whose ledger it is."
  (let ((outer (meter-outer meter)))
    (if outer
        (%meter-ask outer bytes what)
        (let ((held (meter-ledger meter))
              (ceiling (meter-ceiling meter)))
          (when (meter-tripped meter)
            (%meter-refused-again meter))
          (if (> (+ held bytes) ceiling)
              (%meter-trip meter "quota-memory"
                           (format nil "~a asks for ~d bytes, ~d held, over the ceiling of ~d"
                                   what bytes held ceiling))
              (setf (meter-ledger meter) (+ held bytes)))))
    nil))

(defun %meter-deadline-read (meter what)
  "The deadline read at an ask (internal record of 2026-11-24, decision of 2026-11-23): METER's, and that
   of each meter it was armed under, against the clock — past it, refused
   quota-deadline `the deadline of N ms has passed, at WHAT's ask, after N
   steps', remembered; a refusal already made, refused again. So a builtin
   that runs long in one step stops at its next ask past the deadline, not
   at its end or at the next window (%METER-WINDOW-SPENT)."
  (loop for m = meter then (meter-outer m)
        while m
        do (let ((until (meter-until m)))
             (when (meter-tripped m)
               (%meter-refused-again m))
             (when (and until (>= (get-internal-real-time) until))
               (%meter-trip m "quota-deadline"
                            (format nil "the deadline of ~d ms has passed, at ~a's ask, after ~d steps"
                                    (quota-deadline-ms (meter-quota m)) what
                                    (+ (meter-used m) (- (meter-window m) (meter-countdown m)))))))))

(defun %meter-ask-at (meter bytes what)
  "One ask of METER's evaluation, for WHAT: the deadline read first
   (%METER-DEADLINE-READ), then, when a ceiling is kept (BYTES non-NIL), the
   ledger asked for BYTES (%METER-ASK)."
  (%meter-deadline-read meter what)
  (when bytes
    (%meter-ask meter bytes what)))

(defun meter-ledger-of (meter)
  "METER when its asks are made — it keeps a ledger (a ceiling its asks are
   held to) or a deadline its asks read (internal record of 2026-11-24, decision of 2026-11-23), or it was
   armed under a meter that does — else NIL: what *LEDGER* is bound to
   beside *METER*."
  (and meter
       (or (meter-ceiling meter)
           (meter-until meter)
           (meter-ledger-of (meter-outer meter)))
       meter))

(defmacro when-ledger (&body body)
  "BODY only while the evaluation on this thread makes its asks (*LEDGER*:
   a ledger or a deadline kept): with none, one test of that special and a
   branch (internal record of 2026-11-23)."
  `(when *ledger*
     ,@body))

(defmacro meter-ask (bytes what)
  "Ask the evaluation running on this thread for BYTES, for WHAT, BEFORE
   allocating them (%METER-ASK-AT, of *LEDGER*): its deadline read, and its
   ledger asked when it keeps a ceiling. With no ledger kept, one test of
   *LEDGER*: neither BYTES nor WHAT is evaluated; with a deadline alone,
   BYTES is not (internal record of 2026-11-24)."
  (let ((ledger (gensym "LEDGER")))
    `(let ((,ledger *ledger*))
       (when ,ledger
         (%meter-ask-at ,ledger (and (meter-ceiling ,ledger) ,bytes) ,what)))))

;;; THE DECLARED RELEASE (internal record of 2026-11-26, decision of 2026-11-25 (c), refining decision
;;; 785). The sum is never credited from what the collector frees: CL
;;; cannot see that, and a verdict that read it would differ run to run.
;;; The one exception is a release point the ENGINE declares — a lazy
;;; assembly's eviction of a part — under three conditions its caller
;;; keeps: the eviction triggered by sums alone (the assembly's account, or
;;; this ledger's room), its victim chosen in a deterministic order, never
;;; by a heap reading; a part the evaluation still holds (PINNED) never
;;; evicted or credited; and a revival charged exactly as a rebuild,
;;; whether or not the collector kept the copy. The host guard's
;;; reservation, made at arming and released at exit (internal record of 2026-11-24), is the
;;; precedent: the release is the engine's statement, not the heap's.
(defun ledger-meter ()
  "The meter whose ledger the asks on this thread are added to — *LEDGER*'s
   outermost, which a compilation's meter asks (%METER-ASK) — when it keeps
   a ceiling; else NIL. A lazy assembly records it with a part's charge, so
   that a credit goes only to the ledger that was charged (internal record of 2026-11-26)."
  (let ((meter *ledger*))
    (when meter
      (loop while (meter-outer meter) do (setf meter (meter-outer meter)))
      (and (meter-ceiling meter) meter))))

(defun meter-room (meter)
  "The bytes METER's ledger (a LEDGER-METER) can still grant under its
   ceiling — what a lazy assembly evicts against before it asks, so that
   eviction, not a refusal, answers a ledger at its ceiling (internal record of 2026-11-26)."
  (- (meter-ceiling meter) (meter-ledger meter)))

(defun meter-release (meter bytes what)
  "THE DECLARED RELEASE POINT (decision of 2026-11-25 (c)): BYTES that METER's ledger
   (a LEDGER-METER) granted for WHAT credited back, because the engine has
   released them — a lazy assembly's evicted part (internal record of 2026-11-26), and nothing
   else. Never below zero. The caller keeps the decision's three
   conditions; the collector is never asked."
  (declare (ignore what))
  (setf (meter-ledger meter) (max 0 (- (meter-ledger meter) bytes)))
  nil)

(defun refuse-update-list-past-quota (size)
  "The XQUF receiver's limit (internal record of 2026-11-22; the port's quota-update-list,
   internal record of 2026-11-22): a pending update list of SIZE — its primitives and their
   content's nodes — past the host's :UPDATE-LIST is refused before anything
   is read or edited, `quota-update-list: a list of size N (primitives and
   their content's nodes), over the limit of L', remembered by the meter in
   force. With no limit, nothing."
  (let ((limit (and *evaluation-quota* (quota-update-list *evaluation-quota*))))
    (when (and limit (> size limit))
      (let ((detail (format nil "a list of size ~d (primitives and their content's nodes), over the limit of ~d"
                            size limit)))
        (if *meter*
            (%meter-trip *meter* "quota-update-list" detail)
            (error 'quota-exceeded :quota "quota-update-list" :detail detail))))))

(defun %call-guarded (meter thunk)
  "THUNK's values, METER — armed by the outermost scope — among the host
   guard's candidates and its ceiling in the armed sum while THUNK runs."
  (%host-guard-register meter)
  (unwind-protect (funcall thunk)
    (%host-guard-unregister meter)))

(defun call-converting-stack-exhaustion (thunk)
  "THUNK's values; a control-stack exhaustion it lets escape
   (HOST:CONTROL-STACK-EXHAUSTED, a STORAGE-CONDITION no ERROR handler sees)
   is caught, its frames unwound, and raised again as
   IMPLEMENTATION-LIMIT-EXCEEDED, an ERROR carrying err:XPDY0130, so a host's
   ERROR handler sees it. Asked at the outermost engine scope, and by the
   Turtle and SPARQL readers' entries, which enter none: inside it
   the storage condition passes every xsl:try, try/catch and engine handler on
   ERROR as it always did. What this cannot reach: an exhaustion met while
   allocating is fatal before any handler runs; the parse doors' depth limit
   (*DOCUMENT-DEPTH-LIMIT*) keeps a parsed document from meeting it."
  (handler-case (funcall thunk)
    (host:control-stack-exhausted ()
      (error 'implementation-limit-exceeded
             :limit "control-stack"
             :detail "a recursion ran out of this thread's control stack (a document, stylesheet or expression nested more deeply than the stack holds) and was abandoned"))))

(defun call-with-engine-scope (thunk)
  "THUNK's values, called with every special of *ENGINE-SCOPE-SPECIALS*
   bound to a fresh value, and under the host's quota's meter when one is
   bound (ARM-EVALUATION-METER, internal record of 2026-11-22), *LEDGER* that meter when it
   keeps a ledger — a meter armed here among the host guard's candidates
   while THUNK runs (%CALL-GUARDED, internal record of 2026-11-24), a control-stack exhaustion
   it lets escape raised again as an ERROR (CALL-CONVERTING-STACK-EXHAUSTION,
   internal record of 2026-12-15) — or, inside a scope already, called as it is. A meter armed
   here that tripped refuses again (%METER-REFUSED-AGAIN) when THUNK returns
   and when any other ERROR leaves it: an engine handler on ERROR that took
   the quota's refusal for an ordinary error never turns it into a value or
   into an error of its own (internal record of 2026-12-17)."
  (if *in-engine-scope*
      (funcall thunk)
      (let* ((symbols (engine-scope-symbols))
             (*in-engine-scope* t)
             (armed (and (null *meter*) *evaluation-quota*))
             (*meter* (arm-evaluation-meter))
             (*ledger* (meter-ledger-of *meter*)))
        (flet ((run ()
                 (progv symbols (mapcar (lambda (s) (engine-scope-fresh-value (symbol-value s))) symbols)
                   (funcall thunk))))
          (call-converting-stack-exhaustion
           (lambda ()
             (if armed
                 (let ((meter *meter*))
                   (flet ((refuse-again ()
                            ;; the first refusal as made, its detail intact
                            (if (meter-refusal meter)
                                (error (meter-refusal meter))
                                (%meter-refused-again meter))))
                     ;; an engine handler that turned the refusal into an
                     ;; error of its own (xsl:message's, xsl:assert's) is
                     ;; answered by the refusal too
                     (handler-bind ((error (lambda (c)
                                             (when (and (meter-tripped meter)
                                                        (not (typep c 'quota-exceeded)))
                                               (refuse-again)))))
                       (multiple-value-prog1 (%call-guarded meter #'run)
                         (when (meter-tripped meter)
                           (refuse-again))))))
                 (run))))))))

(defmacro with-engine-scope (&body body)
  "BODY in the engine's run-state scope (CALL-WITH-ENGINE-SCOPE): at an
   outermost entry, every special of *ENGINE-SCOPE-SPECIALS* bound fresh."
  `(call-with-engine-scope (lambda () ,@body)))

(defmacro enter-engine-scope (name call)
  "An entry point's first form: outside every engine scope, return from the
   function NAME what CALL — NAME re-called with its own arguments —
   answers inside WITH-ENGINE-SCOPE; inside one, nothing (the body runs).
   One form, so a door's own source carries no branch for it."
  `(unless *in-engine-scope*
     (return-from ,name (with-engine-scope ,call))))

;;; THE RESERVATION (internal record of 2026-11-24, decision of 2026-11-24; internal record of 2026-11-24 F6): the host's
;;; admission, not the engine's — an optional pool the host sizes, each
;;; evaluation's ceiling reserved before it is run and released after. With
;;; room an evaluation starts at once; past the pool the host queues it or
;;; grants it less. A pool no larger than the REFUSE line less the image's
;;; level grants only what the guard will not refuse.
(defclass host-pool ()
  ((capacity :initarg :capacity :reader host-pool-capacity
             :documentation "The bytes the host grants armed evaluations in all.")
   (reserved :initform 0 :accessor host-pool-reserved
             :documentation "The bytes reserved now.")
   (lock :initform (host:make-mutex :name "host pool") :reader host-pool-lock
         :documentation "Held while RESERVED is read or written.")
   (freed :initform (host:make-waitqueue) :reader host-pool-freed
          :documentation "Signalled at each release, for a host waiting to reserve."))
  (:documentation "A host's pool of bytes for armed evaluations (internal record of 2026-11-24,
   decision of 2026-11-24): each reserves its ceiling at admission and releases it
   after."))

(defun make-host-pool (bytes)
  "A HOST-POOL of BYTES."
  (make-instance 'host-pool :capacity bytes))

(defun reserve-evaluation (pool bytes &key wait)
  "Reserve BYTES of POOL for one evaluation: :GRANTED while it has room, else
   :WAIT — or, with WAIT, block until a release makes room, then :GRANTED."
  (host:with-mutex ((host-pool-lock pool))
    (loop
      (when (<= (+ (host-pool-reserved pool) bytes) (host-pool-capacity pool))
        (incf (host-pool-reserved pool) bytes)
        (return :granted))
      (unless wait
        (return :wait))
      (host:condition-wait (host-pool-freed pool) (host-pool-lock pool)))))

(defun release-evaluation (pool bytes)
  "Release BYTES reserved of POOL, waking every host waiting to reserve."
  (host:with-mutex ((host-pool-lock pool))
    (decf (host-pool-reserved pool) bytes)
    (host:condition-broadcast (host-pool-freed pool))))
