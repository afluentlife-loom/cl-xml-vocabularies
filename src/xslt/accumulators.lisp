;;;; accumulators.lisp — xsl:accumulator evaluation (XSLT 3.0 §18.2),
;;;; the non-streaming form.
;;;;
;;;; An accumulator is a value threaded through a document in document
;;;; order: start-phase rules fire when a node is first reached (the
;;;; value they produce IS accumulator-before at that node), end-phase
;;;; rules when its subtree is done (producing accumulator-after).
;;;; Rules are pattern + value-source, and the value source is the
;;;; same (:xpath ir) / (:rtf body) shape variables compile to — a
;;;; rule is a variable binding whose scope is the walk, with $value
;;;; bound to the value so far.
;;;;
;;;; ONE FOLD TAP, TWO DRIVERS (2026-10-19, afl-st ST2; the
;;;; streamed-validation note's Layer T): an accumulator over a document
;;;; is an ACCUMULATOR-TAP, a node's before/after values its frame. On a
;;;; tree it is folded by one walk per (accumulator × document), lazily on
;;;; first fn:accumulator-before/after, every frame kept; on a stream the
;;;; cursor folds it as the events pass, and a closed frame lives only
;;;; while its node is still held. Until then it kept two eq-tables of
;;;; every node, on the stream too; the stream and the tree now run
;;;; the same tap code, and a differential over the accumulator suites
;;;; checks they agree at every node.
;;;;
;;;; DECLARED v1 SCOPE: applicability (use-accumulators on modes and
;;;; source-documents) is NOT enforced — every declared accumulator is
;;;; usable on every document, which is lenient where the spec has
;;;; XTDE3350. The suite's positive cases declare use-accumulators
;;;; properly and are unaffected; the handful of applicability error
;;;; cases fail honestly until enforcement lands. Streamability
;;;; analysis of `streamable="yes"` accumulators (XTSE3430) is
;;;; likewise future — this processor streams nothing yet.

(in-package #:cl-xml-vocabularies/xslt)

(defvar *accumulator-caches* nil
  "Per-transformation: accumulator declaration → eq-table (document root →
   its ACCUMULATOR-TAP, or (:RUNNING . tap) while a walk or a stream is
   still folding it). Bound by the transform alongside the globals; NIL
   outside one.")

;; *INITIAL-SELECTION-ACCUMULATORS* is DEFVARed in instructions.lisp,
;; before its first binder (exec-source-document) — the cold-compile guard.

(defun accumulator-value (name phase node ctx)
  "The hook target: NAME as written at the call site (prefix resolved
   against the caller's static context), PHASE :before or :after,
   NODE the context node."
  ;; The package whose accumulator this is: the one the RUNNING
  ;; template belongs to, which EXECUTE-TEMPLATE-BODY binds as the
  ;; XPath runtime's stylesheet when it runs a component in its home
  ;; package's scope — NOT the CTX this hook captured at the start of
  ;; the transformation, which is the principal package forever.
  ;; §3.5.3.3 @two-packages-same-name lets two packages declare `ac` each; the used package's
  ;; own template read the USING package's rule through the captured
  ;; ctx (override-misc-005: <b>-3</b> for 3; misc-007: -78 for 78).
  ;; The walk then runs with that package's globals, as its rules
  ;; expect.
  (let* ((compiled (or (cl-xml-vocabularies/fn:xpath-runtime-xslt-stylesheet
                         cl-xml-vocabularies/fn:*xpath-runtime*)
                       (transform-context-stylesheet ctx)))
         (ctx (if (eq compiled (transform-context-stylesheet ctx))
                  ctx
                  (let ((sub (copy-transform-context ctx)))
                    (setf (transform-context-stylesheet sub) compiled
                          (transform-context-vars sub) (package-globals compiled ctx))
                    sub)))
         (key (resolve-runtime-accumulator-name name))
         (decl (and (xslt-stylesheet-accumulators compiled)
                    (gethash key (xslt-stylesheet-accumulators compiled)))))
    (unless decl
      (xslt-error "XTDE3340 — no accumulator named ~s is declared" name))
    ;; XSLT 3.0 §18.2.2 / XTDE3362 — see *INITIAL-SELECTION-ACCUMULATORS*.
    ;; Only a tree the initial match selection came from carries a
    ;; restriction; the alist is consulted BEFORE any walk runs, so an
    ;; inapplicable accumulator is never evaluated on its way to being
    ;; refused (mode-1106b/1106e/1107b).
    (let ((entry (assoc (nav:root node) *initial-selection-accumulators*
                        :test #'eq)))
      (when (and entry
                 (not (eq (cdr entry) :all))
                 (not (member key (cdr entry) :test #'eq)))
        (xslt-error "XTDE3362 — accumulator ~s is not applicable to the ~
                     tree containing the context item: the use-accumulators ~
                     that governs it (the initial mode's xsl:mode, or the ~
                     xsl:source-document that read it) does not name it" name)))
    ;; §19.8.9.1: accumulator-after is CONSUMING — the value after the
    ;; node's subtree exists once the subtree has passed. An open streamed
    ;; node is drained here (its tap steps the accumulator as it goes), so
    ;; the tap holds the after-state the lookup below wants — NODE is held
    ;; here, so its :REACHABLE frame outlives the close.
    (when (and (eq phase :after) (nav:stream-node-open-p node))
      (nav:stream-skip node))
    (let* ((root (nav:root node))
           ;; Cached per DECLARATION, not per name. §3.5.3.3 @cached-per-declaration lets
           ;; every package declare its own accumulator under a name
           ;; another package also uses ("Accumulators in different
           ;; packages can share the same name", override-misc-005),
           ;; and EXECUTE-TEMPLATE-BODY already resolves NAME through
           ;; the running template's HOME package — so DECL is the
           ;; right one. Keyed by NAME, the first package's walk was
           ;; answered to the second: the base package's +1 rule read
           ;; the using package's -1 values (misc-005: <b>-3</b> for
           ;; 3; misc-007: -78 for 78).
           (per-doc (or (gethash decl *accumulator-caches*)
                        (setf (gethash decl *accumulator-caches*)
                              (make-hash-table :test 'eq))))
           (tap (%accumulator-tap per-doc root decl node phase name ctx)))
      (multiple-value-bind (value presentp) (%accumulator-tap-value tap node phase)
        (unless presentp
          (xslt-error "XTDE3350 — accumulator ~s has no value at this node"
                      name))
        ;; §18.2.5: the error a rule raised, held back to this reference
        (when (accumulator-poison-p value)
          (error (accumulator-poison-condition value)))
        value))))

(defun %accumulator-tap (per-doc root decl node phase name ctx)
  "The ACCUMULATOR-TAP for DECL over ROOT, from PER-DOC: folded by a tree
   walk the first time a tree is asked; answered from a RUNNING tap while a
   walk or a streamed tap is in progress — a rule (or initial value) of
   this accumulator consulting ITSELF on the same document reads the node
   it already visited (the REC's accumulator-before inside an
   accumulator-rule), a streamed tap not yet stepped for the node being
   fired is run now, in order of need (NAV:STREAM-RUN-PENDING-TAP), and a
   node the fold cannot answer for — not reached, still opening, or (for
   accumulator-after) still open — is the cycle §18.2.4 names, XTDE3400:
   without the marker the walk recursed to the guard page."
  (let ((existing (gethash root per-doc)))
    (cond
      ((and (consp existing) (eq (car existing) :running))
       (let* ((tap (cdr existing))
              (pending (accumulator-tap-stream-fn tap)))
         (if (or (nav:tap-readable-p tap node phase)
                 (and pending
                      (nav:stream-run-pending-tap
                       pending (if (eq phase :before) :start :end) node)
                      (nav:tap-readable-p tap node phase)))
             tap
             (xslt-error "XTDE3400 — accumulator ~s depends on its own value" name))))
      (existing existing)
      (t (%accumulator-walk-or-forget per-doc root decl ctx)))))

(defun %accumulator-tap-value (tap node phase)
  "NODE's accumulator value in TAP for PHASE (:BEFORE is the tap's before,
   :AFTER its after) and T, or NIL and NIL when the tap cannot answer —
   ACCUMULATOR-VALUE's XTDE3350."
  (if (nav:tap-readable-p tap node phase)
      (values (if (eq phase :before) (nav:tap-before tap node) (nav:tap-after tap node)) t)
      (values nil nil)))

(defun %accumulator-walk-or-forget (per-doc root decl ctx)
  "Run the walk for ROOT under the re-entry marker, and FORGET the
   marker if the walk does not complete. The marker is `(:running .
   tap)' — the walk's own fold tap, its frames kept as it goes (:RETAIN
   :ALL: a tree is read in any order afterwards) — so ACCUMULATOR-VALUE
   can tell the two re-entries apart: a
   rule reading the accumulator's value at a node ALREADY VISITED (the
   REC's accumulator-before inside an accumulator-rule; evaluate-046)
   is answered from them, while a read of a node not yet reached is
   the cycle §18.2.4 names, XTDE3400 (2026-09-07). An ordinary dynamic
   error escaping the walk (a division by zero in initial-value or a
   rule's select, a type error against as=) is not a dependency; until
   2026-09-03 it left the marker behind, so the FIRST read raised the
   real error and every later read of the same document raised
   XTDE3400 (XSLT30TS accumulator-056/057: one xsl:try per fig expects
   FOAR0001 each time). The next read after a failure recomputes and
   raises the same error again, which is what a caller that caught it
   once and asks again should see."
  (let ((tap (make-instance 'accumulator-tap :retain :all)))
    (setf (gethash root per-doc) (cons :running tap))
    (let ((done nil))
      (unwind-protect
           (let ((computed (run-accumulator-walk decl ctx root tap)))
             (setf (gethash root per-doc) computed
                   done t)
             computed)
        (unless done
          (remhash root per-doc))))))

(defun resolve-runtime-accumulator-name (name)
  "The fn argument's lexical QName → the accumulator's identity
   symbol, prefix resolved against the static namespaces in scope at
   the CALL (the per-expression stamp). Must agree with
   RESOLVE-ACCUMULATOR-NAME on the declaration side — and does by
   construction now that both intern: one expanded name, one object."
  ;; §18.2.6: "a string containing an EQName" — a `Q{uri}local' argument
  ;; (accumulator-021's `accumulator-before($one)') is the expanded
  ;; name itself, never a prefix to resolve.
  (let ((colon (and (not (%eqname-spelling-p name)) (position #\: name))))
    (if colon
        (let* ((prefix (subseq name 0 colon))
               ;; the calling expression's in-scope namespaces only
               ;; (NAV:RESOLVE-LEXICAL-QNAME-PREFIX; internal record of 2026-12-13)
               (uri (or (values (nav:resolve-lexical-qname-prefix prefix))
                        (xslt-error
                         "XTDE3340 — accumulator name prefix ~s is not bound"
                         prefix))))
          (cl-xml-vocabularies/eqname:name-symbol
            (format nil "Q{~a}~a" uri (subseq name (1+ colon)))))
        (cl-xml-vocabularies/eqname:name-symbol
         (if (%eqname-spelling-p name)
             (cl-xml-vocabularies/eqname:canonical-eqname name)
             name)))))

(defstruct (accumulator-poison (:constructor make-accumulator-poison (condition)))
  "A dynamic error HELD BACK, XSLT 3.0 §18.2.5: 'If a dynamic error
   occurs when evaluating the initial-value expression of
   xsl:accumulator, or the select expression of xsl:accumulator-rule,
   then the error is signaled as an error from any subsequent call on
   accumulator-before or accumulator-after that references the
   accumulator … the phrase subsequent call is to be understood in terms
   of functional dependency … Particularly in the case of streamed
   accumulators, this may mean that the implementation has to hold back
   the error until the next time the accumulator is referenced, to give
   applications the opportunity to catch the error using xsl:try'.
   The running value becomes this; a rule that reads $value keeps it
   (dependency), one that does not (`select=\"0\"' at a chapter) replaces
   it; ACCUMULATOR-VALUE signals CONDITION when a read lands on it
   (accumulator-056s: a divide-by-zero initial value, one xsl:try per
   figure, four <divide-by-zero/>)."
  condition)

(defun %accumulator-step-value (source node value ctx as-type)
  "SOURCE evaluated as the next running value, or the POISON the error
   it raised becomes (ACCUMULATOR-POISON, §18.2.5). A poisoned VALUE
   stays poison: the suite's reading (accumulator-056, Saxon's own) is
   that an initial-value error reaches EVERY later read, past a rule
   whose select does not mention $value — the literal 'functional
   dependency' note was tried first and put a <p> where the fourth
   <divide-by-zero/> belonged. The discharge is recorded, never silent:
   the condition is re-signalled by the first read that lands on it.

   A CIRCULARITY is not held back: XTDE3400 — a rule depending on its
   own accumulator's value at the node it is stepping — is reported as
   it is found, the way the tree walk always reported it (error-3410a
   expects it from a transform whose only later read is of the document
   node, which no rule's failure reaches)."
  (if (accumulator-poison-p value)
      value
      (handler-case (accumulator-rule-value source node value ctx as-type)
        (error (c)
          (when (search "XTDE3400" (princ-to-string c))
            (error c))
          (cl-xml-vocabularies/eval:record-discharge
           "accumulator rule (held back to the next reference, XSLT 3.0 §18.2.5)" c)
          (make-accumulator-poison c)))))

(defun declaration-context (ctx)
  "CTX with the global variables (*XSLT-GLOBAL-VARS*) alone in scope: the
   context an xsl:accumulator's initial-value and its rules' match and
   select are evaluated in, whichever context reached them. XSLT 3.0 §9.9
   Scope of Variables: no local binding is visible on a declaration; XSLT
   3.0 §18.2.1 Declaring an Accumulator: a rule's select has `a static
   context that follows the normal rules for expressions in stylesheets',
   $value added. The tree walk is handed the transform's top-level context,
   whose variables are the globals already; a STREAMED document's taps are
   installed by the xsl:source-document instruction that reads it, with
   that instruction's context, and until internal record of 2026-12-05 its rules read the
   locals in scope there."
  (let ((sub (copy-transform-context ctx)))
    (setf (transform-context-vars sub) *xslt-global-vars*)
    sub))

(defun make-accumulator-stepper (decl ctx &optional root)
  "The accumulator DECL's transition as a function of (NODE PHASE),
   PHASE :start or :end: the LAST declared matching rule of that phase
   (the template-rule shape without import layers — accumulators do not
   cross package boundaries in this engine yet) moves the running value,
   which is returned: NODE's before-value (:start) or after-value (:end),
   which the ACCUMULATOR-TAP keeps in NODE's frame. The running value
   starts at the declared initial-value, evaluated once here with the
   document as its focus.

   §18.2.3: \"Attribute and namespace nodes, however, are not visited\" —
   a rule whose pattern matches an attribute is legal and never fires
   (accumulator-026's `match=\"@alt\"' added 100000 per figure until
   2026-09-07), and §18.2.7's XTTE3360 already refuses an attribute as
   the context item at the door, so no attribute ever needs a value.

   The one transition for both readers of a document, through one fold
   tap (ACCUMULATOR-TAP) and its two drivers: the tree walk
   (RUN-ACCUMULATOR-WALK, NAV:TREE-DRIVE-FOLD-TAP) and the stream
   (INSTALL-STREAMED-ACCUMULATORS, NAV:STREAM-ADD-FOLD-TAP) — the same
   calls in the same order. Both evaluate in DECLARATION-CONTEXT, the
   global variables alone, never the locals of the context that asked."
  (let* ((ctx (declaration-context ctx))
         (env (xpath-env-from-context ctx))
         (as-type (xslt-accumulator-as-type decl))
         ;; XSLT 3.0 §18.2.1: \"The expression in the initial-value
         ;; attribute is evaluated with a singleton focus based on the
         ;; root node of the streamed input tree to which the
         ;; accumulator is being applied\" — ROOT, the tree the caller
         ;; walks. With NIL the context's own focus stands, which an
         ;; initial-template invocation leaves ABSENT: `//transaction'
         ;; in an initial-value raised XPDY0002 (streaming-fallback-004,
         ;; 2026-10-05).
         (value (%accumulator-step-value (xslt-accumulator-initial-value decl)
                                         root nil ctx as-type)))
    (lambda (node phase)
      (let ((winner nil) (capture nil))
        (dolist (rule (xslt-accumulator-rules decl))
          (destructuring-bind (pattern rule-phase source &optional capturing) rule
            (when (and (eq rule-phase phase)
                       (pattern-matches-p pattern node env))
              (setf winner source capture capturing))))
        (when winner
          ;; spec:xslt-40#capturing-accumulators “Capturing Accumulators”: a capture="yes" rule matching an ELEMENT is
          ;; `evaluated not with the matched element node as the context
          ;; item, but rather with a snapshot copy of the matched node' —
          ;; no accumulator values copied in; `If a rule with capture="yes"
          ;; matches a node other than an element, the attribute has no
          ;; effect.' (X47c)
          (setf value (%accumulator-step-value
                       winner
                       (if (and capture (eq (nav:node-type node) :element))
                           (cl-xml-vocabularies/fn::%snapshot-node-without-accumulators node)
                           node)
                       value ctx as-type))))
      value)))

(defclass accumulator-tap (nav:fold-tap)
  ((step :initarg :step :initform nil :accessor accumulator-tap-step
         :documentation "MAKE-ACCUMULATOR-STEPPER's transition. The tree walk
          sets it after the :RUNNING marker is in place, as the initial value
          it evaluates may read the accumulator (XTDE3400, not a recursion).")
   (stream-fn :initform nil :accessor accumulator-tap-stream-fn
              :documentation "On a stream, the function NAV:STREAM-ADD-FOLD-TAP
               registered — what NAV:STREAM-RUN-PENDING-TAP runs when another
               accumulator needs this one's value at the node being fired."))
  (:documentation
   "One accumulator over one document as a FOLD TAP (docs/backlog/
    streamed-validation.xhtml, Layer T): a node's STATE is its
    accumulator-before value and its AFTER-STATE its accumulator-after, the
    running value threaded in document order by MAKE-ACCUMULATOR-STEPPER.
    The tree walk keeps every frame (:RETAIN :ALL); the stream keeps a closed
    frame while its node is still held (:RETAIN :REACHABLE) — a template's
    context node read after its descent, a copy's origin (copy-accumulators,
    *SNAPSHOT-ORIGINS*) — which is exactly what can still be read. Until
    2026-10-19 the stream kept two eq tables of every node it had passed."))

(defmethod nav:tap-open ((tap accumulator-tap) node parent-state)
  (declare (ignore parent-state))
  (funcall (accumulator-tap-step tap) node :start))

(defmethod nav:tap-close ((tap accumulator-tap) node state)
  (declare (ignore state))
  (funcall (accumulator-tap-step tap) node :end))

(defun make-accumulator-tap (decl ctx root retain)
  "DECL's fold tap over the document whose root is ROOT (the initial
   value's focus), keeping closed frames as RETAIN says."
  (make-instance 'accumulator-tap :retain retain
                                  :step (make-accumulator-stepper decl ctx root)))

(defun run-accumulator-walk (decl ctx root &optional tap)
  "One pass over ROOT in document order — the TREE driver of DECL's
   ACCUMULATOR-TAP (NAV:TREE-DRIVE-FOLD-TAP), every frame kept; returns the
   tap. TAP when the caller supplied one (with no step yet: it is made
   here, after the caller's :RUNNING marker), so a rule of this
   accumulator that reads the accumulator's own value at a node already
   visited (the REC's `accumulator-before' inside an accumulator-rule —
   evaluate-046's preprocessor) finds it in the tap instead of a cycle.
   The rules see the globals, not any template's locals
   (MAKE-ACCUMULATOR-STEPPER's DECLARATION-CONTEXT; XSLT 3.0 §18.2.1
   Declaring an Accumulator). The transition itself is
   MAKE-ACCUMULATOR-STEPPER's, shared with the streamed tap."
  (let ((tap (or tap (make-instance 'accumulator-tap :retain :all))))
    (unless (accumulator-tap-step tap)
      (setf (accumulator-tap-step tap) (make-accumulator-stepper decl ctx root)))
    (nav:tree-drive-fold-tap tap root)))

(defun install-streamed-accumulators (doc decls ctx)
  "DOC an open stream document node; DECLS the accumulators applicable
   to it, each streamable (the caller held the document back otherwise —
   §18.2.9 makes a streamable accumulator's rules motionless, so the
   frame is all a rule reads). For each: its ACCUMULATOR-TAP in
   *ACCUMULATOR-CACHES* under DOC — the entry ACCUMULATOR-VALUE reads —
   driven by the STREAM (NAV:STREAM-ADD-FOLD-TAP), which steps the
   accumulator at every node's start and end. accumulator-before at a
   node answers from the frame the node's own arrival opened;
   accumulator-after drains the node's subtree first (ACCUMULATOR-VALUE).
   A closed frame lives while its node is held (:RETAIN :REACHABLE), so
   the document's nodes are no longer all kept to the end. The fan-out's
   first consumer (narrative/streamed-fan-out-2026-09)."
  (when *accumulator-caches*
    (dolist (decl decls)
      (let ((per-doc (or (gethash decl *accumulator-caches*)
                         (setf (gethash decl *accumulator-caches*)
                               (make-hash-table :test 'eq))))
            (tap (make-accumulator-tap decl ctx doc :reachable)))
        ;; :RUNNING for the document's whole life — a read at a node with
        ;; no frame yet is answered by running the pending tap, or is the
        ;; cycle XTDE3400 names (see %ACCUMULATOR-TAP)
        (setf (gethash doc per-doc) (cons :running tap))
        (setf (accumulator-tap-stream-fn tap) (nav:stream-add-fold-tap doc tap))))))

(defun accumulator-rule-value (source node value ctx as-type)
  "Evaluate SOURCE with $value bound and NODE as the focus (NIL for
   the initial value, whose focus is the document). Rides
   evaluate-binding-source — the variable machinery — so select
   bodies, sequence-constructor bodies and as= coercion all behave
   exactly as they do for xsl:variable.

   THE CODE IS XPTY0004, NOT THE VARIABLE'S XTTE0570. XSLT 3.0 §18.2.1:
   \"The result of both the initial-value and select expressions … is
   converted to the type declared in the as attribute by applying the
   function conversion rules. A type error occurs if conversion is not
   possible\" — and names no XTTE code for it, exactly as §10.3 names
   none for an xsl:function's arguments (COERCE-FUNCTION-ARG-FOR-AS
   records the same reading). The general clause then applies: the
   failure is the XPath type error. XSLT30TS accumulator-038 —
   `as=\"xs:integer*\"` with a rule selecting `$value, name(.)` — expects
   XPTY0004. Until 2026-09-10 this door inherited *AS-CONVERSION-CODE*'s
   default, the variable's XTTE0570 (gap126 pinned that answer with the
   REC unread; corrected there).

   ON A STREAMED NODE THE RULE READS THE FRAME, NEVER THE STREAM. XSLT 3.0
   §18.2.9: in a streamable accumulator \"The expression in the select
   attribute or contained sequence constructor is grounded and
   motionless\", and a motionless construct does not move the current
   position in the stream. The streamed doors (*STREAM-EXECUTION*) are off
   for the rule: until 2026-10-19 a rule the sweep judged free-ranging
   (accumulator-053's `$value(@type)') took the degrade, which SNAPSHOTS —
   drains — the node the rule is stepping, inside its own start: the
   node's end fired before its start's value existed, so its after-value
   was the value before the rule (the stream/tree parity differential of
   afl-st ST2 found it; the tests read only the document's value). Off,
   a motionless read answers from the frame and a consuming one is
   refused by the navigator (STREAM-NAVIGATION-ERROR), not silently
   reordered."
  ;; NODE NIL is the initial-value case, whose focus is the document —
  ;; i.e. CTX's own, unchanged. Passing CTX's context node back with
  ;; NIL position/size reproduces exactly that (ESTABLISH-FOCUS's
  ;; NIL-means-inherit convention), rather than forcing 1/1 onto a
  ;; focus this rule never established.
  (let ((sub (establish-focus ctx (if node node (transform-context-context-node ctx))
                              :position (and node 1) :size (and node 1)
                              :extra-vars (list (cons "value" value))
                              :kind :accumulator-rule))
        (*as-conversion-code* "XPTY0004")
        (*stream-execution* (and *stream-execution* (not (nav:stream-node-p node)))))
    (evaluate-binding-source source sub as-type)))
