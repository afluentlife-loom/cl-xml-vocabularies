;;;; derivation-clones.lisp — derivation-clone detector (Tool B).
;;;;
;;;; Boundary-membrane instrument for M1, the navigator-protocol
;;;; membrane (design-boundary-membrane-instruments.md, narrative
;;;; membrane-instruments-2026-06).
;;;;
;;;; Detects OUTWARD LEAK: a model concept that should be DERIVED ONCE
;;;; inside the membrane, reconstructed at multiple call sites from the
;;;; same protocol primitives. The instance that motivated this: `root`
;;;; rebuilt in four divergent bare functions (find-document-root,
;;;; %document-root-of, document-root-of, find-doc-root), two carrying
;;;; the same LOOP double-call-on-NIL bug.
;;;;
;;;; A *derivation* here = a bare function (defun, not defmethod — a
;;;; method is already a guarded boundary) whose body ITERATES over a
;;;; navigator protocol primitive (loops or self-recurses applying
;;;; parent-node / child-nodes / …). Two derivations that share a
;;;; primitive-set AND an exit shape are clones: the concept lives in
;;;; more than one place and will diverge.
;;;;
;;;;   (load "tools/derivation-clones.lisp")   ; engine loaded
;;;;   (dc:report)                             ; clusters for review
;;;;   (dc:clusters)                           ; the clusters as data
;;;;   (dc:gate)                               ; (values pass fail)

(defpackage #:derivation-clones
  (:use #:cl)
  (:nicknames #:dc)
  (:export #:clusters #:report #:gate #:profiles
           #:provenance-consumers #:provenance-gate
           #:*protocol-primitives* #:*iteration-ops*
           #:*privileged-source-ops* #:*allowed-provenance-consumers*))

(in-package #:derivation-clones)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SOURCE-FORMS")
    (load (merge-pathnames "source-forms.lisp"
                           (or *load-pathname* *compile-file-pathname*
                               *default-pathname-defaults*)))))

(defparameter *protocol-primitives*
  '("parent-node" "child-nodes" "attributes" "node-type" "node-p"
    "string-value" "typed-value-of" "document-element"
    "local-name" "namespace-uri" "qualified-name" "root")
  "The M1 navigator-protocol channels. A bare function whose iteration
   touches any of these reaches through the membrane.")

(defparameter *traversal-primitives*
  '("parent-node" "child-nodes" "document-element" "root")
  "The AXIS-MOVING subset — the ops that constitute a walk and so
   define a derivation's identity. The rest (node-p, node-type,
   string-value, local-name, …) are guards/accessors: incidental leaf
   work that must NOT change which derivation a function is. Keying on
   guards is what hid that the four root-walkers were the same concept
   (one guarded with node-p, others not). The cluster key is the
   traversal-primitive set; accessors are ignored for identity.")

(defparameter *iteration-ops*
  '("loop" "do" "do*" "dolist" "dotimes" "mapc" "mapcar" "mapcan"
    "maplist" "reduce" "map")
  "Iteration constructs. Their presence (or self-recursion) marks a
   body as iterating rather than making a single primitive call.")

;;; ── source-form substrate ──────────────────────────────────────────
;;; Now the SHARED Phase 0 substrate (source-forms / sf) — was a private
;;; copy of project-root/source-files/file-string/file-in-package/
;;; read-defuns/op-names, duplicated with boundary-audit. Removing it
;;; here is the derived-once fix this tool exists to enforce, applied to
;;; the tool itself.

;;; ── derivation profiling ───────────────────────────────────────────

(defun touches-protocol-p (op-names)
  (some (lambda (n) (member n *protocol-primitives* :test #'string-equal)) op-names))

(defun traversal-set (op-names)
  "The sorted set of AXIS-MOVING primitives in OP-NAMES, lowercased —
   the cluster key. Guards/accessors are deliberately excluded (see
   *traversal-primitives*). Lowercasing matters: op-names-in yields
   uppercase symbol-names, so a downstream `(equal … '(\"parent-node\"))`
   would silently never match (a false pass) without normalisation."
  (sort (remove-duplicates
          (mapcar #'string-downcase
                  (remove-if-not
                    (lambda (n) (member n *traversal-primitives* :test #'string-equal))
                    op-names))
          :test #'string=)
        #'string<))

(defun iterates-p (op-names self-name)
  (or (some (lambda (n) (member n *iteration-ops* :test #'string-equal)) op-names)
      ;; self-recursion: the function name appears as an operator
      (member self-name op-names :test #'string-equal)))

(defun loop-guarded-return-p (body)
  "T if some loop form contains a guarded loop-keyword RETURN (a bare
   `when`/`unless` clause alongside a bare `return`) — the ancestor-
   search exit, distinct from `finally (return …)` (the fixpoint exit)."
  (let ((found nil))
    (labels ((walk (form)
               (when (consp form)
                 (when (and (sf:stok-p (car form))
                            (string-equal (sf:stok-name (car form)) "loop"))
                   (let ((syms (loop for x in form
                                     when (sf:stok-p x)
                                       collect (sf:stok-name x))))
                     (when (and (member "RETURN" syms :test #'string=)
                                (intersection '("WHEN" "UNLESS" "UNTIL") syms
                                              :test #'string=))
                       (setf found t))))
                 (loop for tail = form then (cdr tail)
                       while (consp tail) do (walk (car tail))))))
      (walk body))
    found))

(defun returned-forms (forms)
  "The forms whose value can be the value of the body FORMS (an implicit
   progn): the last form, and recursively the value positions inside it —
   the last form of a progn / let / let* / block / when / unless / flet /
   labels body, both branches of an IF, the last form of each COND / CASE
   clause, every argument of OR, the last of AND. Anything else (a test,
   a binding, an argument to a call) is consumed, not returned."
  (let ((out nil))
    (labels ((op-is (form &rest names)
               (and (consp form) (sf:stok-p (car form))
                    (member (sf:stok-name (car form)) names :test #'string=)))
             (tail (body) (when (consp body) (val (car (last body)))))
             (val (form)
               (push form out)
               (cond ((op-is form "PROGN") (tail (cdr form)))
                     ((op-is form "LET" "LET*" "BLOCK" "WHEN" "UNLESS" "FLET" "LABELS")
                      (tail (cddr form)))
                     ((op-is form "IF") (mapc #'val (cddr form)))
                     ((op-is form "COND") (dolist (c (cdr form)) (when (consp c) (tail c))))
                     ((op-is form "CASE" "ECASE" "TYPECASE" "ETYPECASE")
                      (dolist (c (cddr form)) (when (consp c) (tail (cdr c)))))
                     ((op-is form "OR") (mapc #'val (cdr form)))
                     ((op-is form "AND") (tail (cdr form))))))
      (tail forms))
    out))

(defun function-bodies (body)
  "BODY itself and the body of every function written inside it — each
   LAMBDA, and each local definition of a FLET / LABELS — since what one of
   those returns is that function's value, whoever calls it."
  (let ((out (list body)))
    (labels ((op-is (form &rest names)
               (and (consp form) (sf:stok-p (car form))
                    (member (sf:stok-name (car form)) names :test #'string=)))
             (walk (form)
               (when (consp form)
                 (cond ((op-is form "LAMBDA")
                        (when (consp (cdr form)) (push (cddr form) out)))
                       ((op-is form "FLET" "LABELS")
                        (when (and (consp (cdr form)) (listp (second form)))
                          (dolist (d (second form))
                            (when (and (consp d) (consp (cdr d)))
                              (push (cddr d) out))))))
                 (loop for tail = form then (cdr tail)
                       while (consp tail) do (walk (car tail))))))
      (walk body))
    out))

(defun returned-loop-search-p (body)
  "T if a loop that a function RETURNS — the derivation itself, or a
   lambda / local function inside it (FUNCTION-BODIES) — carries a
   THEREIS / ALWAYS / NEVER clause. By the loop's own semantics such a
   clause ends the iteration the moment its test decides the answer
   (CLHS 6.1.4): a search exit that needs no RETURN. Only a RETURNED loop
   is an exit: a THEREIS consumed as a filter test inside a walk (fn:id's
   `(when (and ids (loop … thereis …) …) (push …))') leaves that walk a
   COLLECT. Until 2026-10-18 THEREIS counted only beside a bare RETURN, so
   fn:key's `(remove-if-not (lambda (n) (loop for a = n then (parent-node
   a) while a thereis (eq a top))) …)' read as a FIXPOINT and DC:GATE
   counted it a second ROOT (the x86-64 Linux machine's finding, 6eb05cdc)."
  (some (lambda (fbody)
          (some (lambda (form)
                  (and (consp form) (sf:stok-p (car form))
                       (string-equal (sf:stok-name (car form)) "loop")
                       (some (lambda (x)
                               (and (sf:stok-p x)
                                    (member (sf:stok-name x) '("THEREIS" "ALWAYS" "NEVER")
                                            :test #'string=)))
                             form)))
                (returned-forms fbody)))
        (function-bodies body)))

(defun exit-class (body)
  "Coarse classification of how the derivation terminates:
   :search  — returns mid-iteration on a condition (ancestor match): a RETURN
             under a test, or a RETURNED loop's THEREIS / ALWAYS / NEVER
   :collect — accumulates (push/collect)
   :fixpoint — walks to a terminal value and returns it (root-style)."
  (let ((guarded nil) (collect nil))
    (labels ((walk (form under-cond)
               (when (consp form)
                 (let ((op (and (sf:stok-p (car form)) (sf:stok-name (car form)))))
                   (cond
                     ((and op (member op '("RETURN" "RETURN-FROM") :test #'string=))
                      (when under-cond (setf guarded t)))
                     ((and op (member op '("PUSH" "PUSHNEW") :test #'string=))
                      (setf collect t)))
                   (let ((cond-now (or under-cond
                                       (and op (member op '("WHEN" "UNLESS" "IF" "COND" "CASE")
                                                       :test #'string=)))))
                     (loop for tail = form then (cdr tail)
                           while (consp tail) do (walk (car tail) cond-now)))))))
      (walk body nil))
    (when (or (loop-guarded-return-p body) (returned-loop-search-p body))
      (setf guarded t))
    (cond (guarded :search) (collect :collect) (t :fixpoint))))

(defun profiles ()
  "All bare-function derivations across src/: plists with :name :file
   :primitives :exit. A derivation iterates over ≥1 protocol primitive."
  (let ((out nil))
    (dolist (def (sf:defuns) (nreverse out))
      (let* ((ops (sf:op-names (sf:def-body def)))
             (trav (traversal-set ops)))
        ;; a derivation = reaches the protocol, iterates, AND moves
        ;; along an axis (non-empty traversal set). Accessor-only
        ;; loops (e.g. concatenating string-values) are not walks.
        (when (and (touches-protocol-p ops) trav
                   (iterates-p ops (sf:def-name def)))
          (push (list :name (sf:def-name def)
                      :file (pathname-name (sf:def-file def))
                      :primitives trav
                      :exit (exit-class (sf:def-body def)))
                out))))))

;;; ── clustering ──────────────────────────────────────────────────────

(defun clusters ()
  "Group derivations by (primitive-set, exit-class); return clusters of
   size ≥2 — concepts derived in more than one place."
  (let ((groups (make-hash-table :test 'equal)))
    (dolist (p (profiles))
      (let ((key (list (getf p :primitives) (getf p :exit))))
        (push p (gethash key groups))))
    (let ((out nil))
      (maphash (lambda (key members)
                 (when (>= (length members) 2)
                   (push (list :primitives (first key) :exit (second key)
                               :members (mapcar (lambda (m)
                                                  (list (string-downcase (getf m :name))
                                                        (getf m :file)))
                                                members))
                         out)))
               groups)
      (sort out (lambda (a b) (> (length (getf a :members))
                                 (length (getf b :members))))))))

(defun report (&optional (stream *standard-output*))
  (let ((cl (clusters)))
    (format stream "~&== M1 derivation-clone audit ==~%")
    (if cl
        (dolist (c cl)
          (format stream "~%  ~{~A~^ ~} / ~A  — derived in ~D places:~%"
                  (getf c :primitives) (getf c :exit) (length (getf c :members)))
          (dolist (m (getf c :members))
            (format stream "      ~A  [~A]~%" (first m) (second m))))
        (format stream "~%  no derivation clones~%"))
    (format stream "~%~D clone cluster(s)~%" (length cl))
    (length cl)))

;;; ── M3 provenance drift-guard ──────────────────────────────────────
;;; The M3 (document-identity) membrane is HEALTHY: there is no
;;; standalone privileged-default LEAK class here. The only two
;;; consumers of the principal/default source are spec-mandated
;;; absent-argument defaults (fn:key's 2-arg form, XSLT §16; fn:document
;;; (''), §12.1). The founding "M3 breach" was the M2 atomisation leak
;;; making fn:key's correct fallback fire spuriously — fix M2 and M3 is
;;; right. So M3 needs a GUARD, not a detector: freeze the consumer set;
;;; a NEW privileged-source fallback fails the gate for human review —
;;; spec-correct default, or a real provenance leak? (2026-06-12)

(defparameter *privileged-source-ops*
  '("xpath-runtime-xslt-source-document" "stylesheet-source-document")
  "Accessors returning THE principal/default document — the M3
   privileged source. Reading one serves a global default rather than
   the argument's own tree.")

(defparameter *allowed-provenance-consumers*
  '("key" "resolve-and-parse-document" "copy-xpath-runtime"
    "refill-xpath-runtime")
  "Frozen allow-list (the VERIFIED consumer set, 2026-06-12): both are
   spec-mandated absent-argument defaults — fn:key's 2-arg form (the
   principal source, XSLT §16) and resolve-and-parse-document, the
   fn:document('') path (the stylesheet document, §12.1). A consumer
   outside this set fails the gate for human review.

   Reviewed 2026-12-01 (i384): copy-xpath-runtime, since internal record of 2026-12-01 R7
   a slot-by-slot copier, reads the source-document slot only to COPY it
   into the new runtime — the same value the runtime already carried, never
   a global default served for an absent argument; not a provenance leak.

   Reviewed 2026-12-02 (i387): refill-xpath-runtime, since internal record of 2026-12-02 R1
   the dispatch loop's refill of the one runtime it owns, reads the
   source-document slot only to set it into that runtime slot by slot, as
   copy-xpath-runtime copies it — never a default for an absent argument;
   not a provenance leak.")

(defun provenance-consumers ()
  "Function names across src/ whose body reads a privileged-source op."
  (let ((out nil))
    (dolist (def (sf:defuns) (remove-duplicates (nreverse out) :test #'equal))
      (when (some (lambda (n) (member n *privileged-source-ops* :test #'string-equal))
                  (sf:op-names (sf:def-body def)))
        (push (string-downcase (sf:def-name def)) out)))))

(defun provenance-gate ()
  "M3 guard: the privileged-source consumer set must not grow beyond
   the spec-correct allow-list. FAIL = each unexpected new consumer."
  (let ((extra (set-difference (provenance-consumers)
                               *allowed-provenance-consumers* :test #'equal)))
    (if extra (values 0 (length extra)) (values 1 0))))

(defun gate ()
  "Gate the ONE precise derived-once invariant this audit was built to
   guard: walking the PARENT axis to a terminal IS `root` — there is
   exactly one such concept, so the ({parent-node}, :fixpoint) cluster
   must have ≤1 member. (That cluster found two extra root
   reimplementations on first run — pattern-root-of-node, %document-of.)

   The other clusters the report surfaces — child-node recursions,
   document-element fetches — are NOT one concept each; they are
   advisory, for human judgement, and deliberately not gated. Widening
   the gate to all fixpoint clusters was tried and is too noisy."
  (let ((root-clones
          (find-if (lambda (c)
                     (and (equal (getf c :primitives) '("parent-node"))
                          (eq (getf c :exit) :fixpoint)))
                   (clusters))))
    (if root-clones
        (values 0 (length (getf root-clones :members)))
        (values 1 0))))
