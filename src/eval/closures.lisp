;;;; closures.lisp — the XPath IR compiled ONCE per expression into a tree
;;;; of closures, beside the interpreter (internal record of 2026-12-02, decision of 2026-12-02: the
;;;; slice; the design is internal record of 2026-12-02).
;;;;
;;;; WHAT IS COMPILED. The node kinds internal record of 2026-12-02's census put above 80% of
;;;; the nodes the transform cases evaluate, each a closure of the
;;;; environment: the three stamps every XSLT expression carries
;;;; (:XPATH-1.0-COMPAT, :IN-SCOPE-NAMESPACES, :DEFAULT-ELEMENT-NAMESPACE),
;;;; the leaves (an atom, :LITERAL, :NUMBER, :CONTEXT-ITEM, :VARIABLE), the
;;;; general comparisons, :FILTER, :FOR and :CALL. Every other kind is a
;;;; closure that calls EVAL-XPATH-IR on its IR: the interpreter below it.
;;;;
;;;; ONE COPY OF EACH ARM. A compiled filter, for or call calls the
;;;; interpreter's own arm with an EVALUATE of its children (EVAL-FILTER-BY
;;;; and EVAL-FOR-BY, the second entries of %EVAL-FILTER's and %EVAL-FOR's
;;;; inline bodies, whose first entries, the interpreter's, fold the
;;;; evaluator away; EVAL-FUNCTION-CALL's optional argument): the arm
;;;; decides what it decides, in its order, and its children are evaluated
;;;; by their closures instead of by EVAL-XPATH-IR. A compiled comparison evaluates its operands by their
;;;; closures, left then right, and calls the arm's own tail
;;;; (%GENERAL-COMPARISON-OF): handed an evaluator, the arm cost more than
;;;; the dispatch it saved (internal record of 2026-12-02 S2, map-wordmap1-1). A leaf or a
;;;; stamp is the interpreter's arm written out, calling the same doors (the
;;;; context item's checks, the variable's lookup and refusals). Every
;;;; closure ticks the meter where EVAL-XPATH-IR ticks, before its work, so
;;;; an evaluation takes the same steps compiled or interpreted.
;;;;
;;;; WHAT IS DECIDED ONCE. The node's kind (the interpreter's COND and CASE);
;;;; which children the arm evaluates; a stamp's namespace list appended
;;;; to the bindings it meets, once for each outer binding (the interpreter
;;;; appends at every evaluation, and the fresh list made the call-site
;;;; memo's EQ guard fail into its EQUAL arm).
;;;;
;;;; THE DOORS. XSLT::EVAL-XPATH-IN-CONTEXT and EVAL-IR-WITH-ENVIRONMENT
;;;; evaluate through EVALUATE-IR: an expression's closure is made at its
;;;; second evaluation (*COMPILE-XPATH-IR* :HOT; :ALWAYS at its first; NIL
;;;; never), held weakly by the IR's identity, and found through an
;;;; address-indexed front. The interpreter stays the path for an expression
;;;; evaluated once, for a door with compilation off, and whenever
;;;; EVAL-XPATH-IR is not the definition this file was loaded over — advised
;;;; (tools/advice.lisp), traced, or reloaded — so a debugging session sees
;;;; every evaluation enter it, as before.

(in-package #:cl-xml-vocabularies/eval)

(defvar *compile-xpath-ir* :hot
  "Whether the doors (EVALUATE-IR) evaluate an expression by its compiled
   closures: :HOT, from its second evaluation (an expression evaluated once —
   xsl:evaluate's, a streamed door's — is never compiled); :ALWAYS, from
   its first (the differential's mode: every door evaluation compiled);
   NIL, never (the interpreter, EVAL-XPATH-IR). internal record of 2026-12-02.")

(defvar *compiled-ir-memo*
  (host:make-hash-table* :test 'eq :synchronized t :weakness :key)
  "An expression's IR, by identity -> its compiled closure (COMPILE-IR), or
   :SEEN after its first evaluation under :HOT.
   Weak on the key, like *CALL-SITE-MEMO*, so an expression's closures go
   when its IR does; synchronized because one compiled stylesheet can run
   on several threads. Read through *COMPILED-IR-FRONT* first.")

(defvar *compiled-ir-front* (make-array 256 :initial-element nil)
  "*COMPILED-IR-MEMO*'s front: 256 entries (IR . CLOSURE), the
   slot an IR's address picks (%COMPILED-IR-SLOT). A weak table is locked,
   and a door is entered once an evaluation — 2,106,556 times over
   internal record of 2026-11-29's cases with a source (internal record of 2026-12-02 S1) — so the hot expressions
   are answered here: one indexed read and an EQ test. An entry is replaced
   whole, so a thread reads it or its successor. The address is a hint
   only: a collection that moves an IR sends it to another slot, where it
   misses into the table; an entry holds its IR strongly, so its EQ test can
   never answer for another object at that address. At most 256 IRs and
   their closures are held past their stylesheet's life, until replaced.")

(defparameter *interpreter* #'eval-xpath-ir
  "EVAL-XPATH-IR's definition when this file was last loaded (a
   DEFPARAMETER, so a reload of the system takes the new one). A door compiles
   only while EVAL-XPATH-IR is still this function: advice (tools/
   advice.lisp's (SETF FDEFINITION)), a trace or an encapsulation, or a
   reload of eval.lisp without this file, puts every evaluation back on the
   interpreter, where the one watching expects it.")

(defmacro %compiled-node ((env) &body body)
  "A node's closure: a function of ENV that ticks the evaluation's meter, as
   EVAL-XPATH-IR does at every node it dispatches, then does BODY."
  `(lambda (,env)
     (declare (ignorable ,env))
     (nav:meter-tick)
     ,@body))

(defun %interpreted (ir)
  "IR's closure for a kind outside the slice: EVAL-XPATH-IR on IR, which
   ticks the meter itself and interprets everything below it."
  (lambda (env) (eval-xpath-ir ir env)))

(defun %children-evaluator (children)
  "The EVALUATE a compiled arm hands the interpreter's arm: CHILDREN, the
   IRs the arm evaluates, each compiled once (COMPILE-IR); a child is found
   by identity among them (an arm passes the very IR it holds), and any other
   IR — one the arm builds while it runs, a predicate hoist's — is
   EVAL-XPATH-IR's. One child or two, the commonest (a filter's primary and
   predicate, a for's sequence and body), by an EQ test each, not a walk."
  (let ((compiled (loop for child in children collect (cons child (compile-ir child)))))
    (case (length compiled)
      (1 (destructuring-bind ((k1 . c1)) compiled
           (declare (function c1))
           (lambda (ir env)
             (if (eq ir k1) (funcall c1 env) (eval-xpath-ir ir env)))))
      (2 (destructuring-bind ((k1 . c1) (k2 . c2)) compiled
           (declare (function c1 c2))
           (lambda (ir env)
             (cond ((eq ir k1) (funcall c1 env))
                   ((eq ir k2) (funcall c2 env))
                   (t (eval-xpath-ir ir env))))))
      (t (lambda (ir env)
           (let ((entry (assoc ir compiled :test #'eq)))
             (if entry
                 (funcall (the function (cdr entry)) env)
                 (eval-xpath-ir ir env))))))))

(defun %compile-in-scope-namespaces (ir)
  "The :IN-SCOPE-NAMESPACES stamp (EVAL-XPATH-IR's arm): its namespaces
   appended to the bindings in force, its body evaluated under them. The
   appended list is kept with the outer bindings it was made from, (OUTER .
   APPENDED) replaced whole, and made again only when the outer bindings
   are another list; an equal list either way, and nothing writes into
   one."
  (let ((namespaces (second ir))
        (body (compile-ir (third ir)))
        (made (cons '#:none nil)))
    (%compiled-node (env)
      (let* ((outer nav:*static-namespace-bindings*)
             (last made)
             (bindings (if (eq (car last) outer)
                           (cdr last)
                           (let ((appended (append namespaces outer)))
                             (setf made (cons outer appended))
                             appended))))
        (let ((nav:*static-namespace-bindings* bindings))
          (funcall (the function body) env))))))

(defun %compile-variable (ir)
  "A variable reference (EVAL-XPATH-IR's :VARIABLE arm): a symbol name is
   its identity, decided here; a lexical one is resolved against the
   bindings in force at each evaluation, as the arm resolves it; then the
   lookup, XPST0008 / XPST0081 for an unbound one (REFUSE-UNBOUND-VARIABLE)
   and a placeholder's own answer (REFERENCED-VALUE)."
  (let ((name (second ir)))
    (flet ((value (resolved env)
             (multiple-value-bind (val found) (env-lookup-variable env resolved)
               (unless found
                 (refuse-unbound-variable name env))
               (referenced-value val name))))
      (declare (inline value))
      (if (symbolp name)
          (%compiled-node (env) (value name env))
          (%compiled-node (env) (value (nav:resolve-lexical-qname name) env))))))

(defun compile-ir (ir)
  "IR's compiled closure: a function of the environment that evaluates IR
   as EVAL-XPATH-IR does — the same value, the same refusals, the meter's
   steps at the same nodes. The slice's kinds are closures (the file's
   header); every other kind is EVAL-XPATH-IR on its IR (%INTERPRETED)."
  (cond
    ((or (null ir) (numberp ir) (stringp ir) (eq ir t))
     (%compiled-node (env) ir))
    ((atom ir) (%interpreted ir))
    (t
     (case (car ir)
       ((:literal :number)
        (let ((value (second ir)))
          (%compiled-node (env) value)))
       (:xpath-1.0-compat
        (let ((body (compile-ir (second ir))))
          (%compiled-node (env)
            (let ((*xpath-1.0-compat* t))
              (funcall (the function body) env)))))
       (:in-scope-namespaces (%compile-in-scope-namespaces ir))
       (:default-element-namespace
        (let ((namespace (second ir))
              (body (compile-ir (third ir))))
          (%compiled-node (env)
            (let ((nav:*default-element-namespace* namespace))
              (funcall (the function body) env)))))
       ;; the language stamp (EVAL-XPATH-IR's arm; decision of 2026-12-04)
       (:xpath-language-version
        (let ((version (second ir))
              (body (compile-ir (third ir))))
          (%compiled-node (env)
            (let ((ck:*language-version* version))
              (funcall (the function body) env)))))
       (:context-item
        (%compiled-node (env)
          (resolve-context-item-checks (environment-context-item env))))
       (:variable (%compile-variable ir))
       ((:= :/= :< :<= :> :>=)
        ;; the operands by their closures, left then right, then the arm's
        ;; own tail (EVAL-GENERAL-COMPARISON-IR's %GENERAL-COMPARISON-OF)
        (let ((left (compile-ir (second ir)))
              (right (compile-ir (third ir))))
          (%compiled-node (env)
            (%general-comparison-of ir
                                    (funcall (the function left) env)
                                    (funcall (the function right) env)))))
       (:filter
        ;; the primary and the predicates; a lookup's or a dynamic call's
        ;; operands are their own arms' (APPLY-LOOKUP, APPLY-DYNAMIC-CALL)
        (let ((evaluate (%children-evaluator
                         (cons (second ir)
                               (remove-if (lambda (op)
                                            (and (consp op)
                                                 (member (car op) '(:lookup-op :dynamic-call))))
                                          (cddr ir))))))
          (%compiled-node (env) (eval-filter-by ir env evaluate))))
       (:for
        (let ((evaluate (%children-evaluator
                         (append (mapcar #'third (second ir)) (list (third ir))))))
          (%compiled-node (env) (eval-for-by (second ir) (third ir) env evaluate))))
       (:call
        ;; (NAME . ARGS), the very list the interpreter's arm hands on: the
        ;; call-site memo is keyed by it
        (let ((call (cdr ir))
              (evaluate (%children-evaluator (cddr ir))))
          (%compiled-node (env) (eval-function-call call env evaluate))))
       (t (%interpreted ir))))))

(defun %compiled-closure (ir mode)
  "IR's compiled closure, or NIL while it is still to be interpreted: found
   in the front (*COMPILED-IR-FRONT*), else in the memo, else made now —
   under MODE :ALWAYS at once, under :HOT when the memo holds IR's first
   sighting (:SEEN), else that sighting recorded. The sighting is the
   memo's, not only the front's: a collection that moves IR changes its
   slot, and an expression evaluated once a transform would be sighted
   afresh at every transform."
  (let* ((front *compiled-ir-front*)
         (slot (logand (ash (host:get-lisp-obj-address ir) -4) 255))
         (entry (svref front slot)))
    (declare (type simple-vector front))
    (if (and entry (eq (car entry) ir) (functionp (cdr entry)))
        (cdr entry)
        (let ((known (gethash ir *compiled-ir-memo*)))
          (cond ((functionp known)
                 (setf (svref front slot) (cons ir known))
                 known)
                ((or known (eq mode :always))
                 (let ((made (compile-ir ir)))
                   (setf (gethash ir *compiled-ir-memo*) made
                         (svref front slot) (cons ir made))
                   made))
                (t
                 (setf (gethash ir *compiled-ir-memo*) :seen)
                 nil))))))

(defun evaluate-ir (ir env)
  "IR evaluated in ENV as EVAL-XPATH-IR evaluates it: by its compiled
   closures (COMPILE-IR) once *COMPILE-XPATH-IR* says so and EVAL-XPATH-IR
   is still the definition this file was loaded over (*INTERPRETER*), else
   by EVAL-XPATH-IR. The door of XSLT::EVAL-XPATH-IN-CONTEXT and of
   EVAL-IR-WITH-ENVIRONMENT (internal record of 2026-12-02)."
  (let ((mode *compile-xpath-ir*))
    (if (and mode (consp ir) (eq #'eval-xpath-ir *interpreter*))
        (let ((closure (%compiled-closure ir mode)))
          (if closure
              (funcall (the function closure) env)
              (eval-xpath-ir ir env)))
        (eval-xpath-ir ir env))))
