;;;; stream-type.lisp — the streamability question as a type-and-effect
;;;; inference over the XPath IR: XSLT 3.0 §19 for expressions.
;;;;
;;;; THE THIRD INSTANTIATION OF THE TYPING KERNEL (narrative
;;;; streamability-typing-2026-09). XSLT 3.0 §19 is a type-and-effect system:
;;;;
;;;;   POSTURE (XSLT 3.0 §19.4)  grounded < striding < crawling < climbing < roaming
;;;;                    — where the streamed nodes a construct returns sit
;;;;                    relative to the input cursor. A chain, so a kernel
;;;;                    lattice.
;;;;   SWEEP   (XSLT 3.0 §19.6)  motionless < consuming < free-ranging — how far
;;;;                    evaluation moves the cursor. XSLT 3.0 §19.6 says this list
;;;;                    is ORDERED; the kernel's chain join is "the wider
;;;;                    sweep" the rules keep asking for.
;;;;   U-TYPE  (XSLT 3.0 §19.1)  a set of fundamental item kinds; here the seven
;;;;                    node kinds, since only nodes have a posture.
;;;;
;;;; and the OPERAND ROLES (XSLT 3.0 §19.3) — absorption, inspection,
;;;; transmission, navigation — are how a parent's use of an operand
;;;; composes the two, through the general rules of XSLT 3.0 §19.8.1. STREAM-TYPE-OF
;;;; answers (values POSTURE SWEEP U-TYPE) for any IR node, with the
;;;; context posture and context item type bound dynamically exactly as
;;;; the focus is (XSLT 3.0 §19.2, XSLT 3.0 §19.5: a path, a filter and a simple map set
;;;; them for their right-hand operands).
;;;;
;;;; ONE RULE TABLE OVER THE SAME 68 HEADS static-type.lisp uses, total
;;;; by construction (kernel RULE-TABLE, asserted at load). Where XSLT 3.0 §19
;;;; gives a construct a proforma (`A + A', `I or I', `if (I) then T
;;;; else T'), the category default applies the general rules with those
;;;; usages; where it gives special rules (axis steps, paths, filters,
;;;; unions, simple maps, for/quantified, the context item) the head
;;;; has its own rule citing the section.
;;;;
;;;; WHAT IS NOT HERE. The XSLT instruction sweep (XSLT 3.0 §19.8.3–4), patterns
;;;; (XSLT 3.0 §19.8.10), stylesheet-function categories (XSLT 3.0 §19.8.5), and raising
;;;; XTSE3430 — the driver still skips those cases. Built-in function
;;;; usages (XSLT 3.0 §19.8.9) are carried for the functions the REC's own
;;;; examples use plus the common atomizers; an unknown built-in gets
;;;; NAVIGATION for every argument, which is the CONSERVATIVE side (it
;;;; can only make an expression less streamable, never claim
;;;; streamability it lacks), and is recorded as a coverage decline.
;;;;
;;;; THE ORACLE is exact: test/xslt30-test/tests/sandp holds 66,643
;;;; expressions each asserting a result posture AND sweep
;;;; (test/stream-type-driver.lisp scores every one), and the REC's own
;;;; worked examples are the kill floor.

(in-package #:cl-xml-vocabularies/eval)

;;; ---------------------------------------------------------------
;;; The two chains and the U-types
;;; ---------------------------------------------------------------

(defparameter +postures+ '(:grounded :striding :crawling :climbing :roaming)
  "XSLT 3.0 §19.4, bottom first. Only the order matters to the kernel: a choice
   group's combined posture and the general rules' `roaming wins' are
   joins in this chain.")

(defparameter +posture-lattice+ (tk:make-chain-lattice +postures+))

(defparameter +sweeps+ '(:motionless :consuming :free-ranging)
  "XSLT 3.0 §19.6: `a free-ranging expression has wider sweep than a consuming
   expression, which has wider sweep than a motionless expression'.")

(defparameter +sweep-lattice+ (tk:make-chain-lattice +sweeps+))

(defun sweep-max (&rest sweeps)
  "The wider sweep — XSLT 3.0 §19.6's order, the kernel's join."
  (reduce (lambda (a b) (tk:lattice-join +sweep-lattice+ a b))
          (remove nil sweeps) :initial-value :motionless))

(defun posture-join (a b)
  "The combined posture of two operands in a choice group (XSLT 3.0 §19.8.1 @posture-of-a-choice-group):
   the same posture stays; different postures cannot be statically
   reconciled and the kernel's chain join answers the wider one, which
   for two different streamed postures is what XSLT 3.0 §19.8.1's @otherwise-clause `otherwise,
   roaming' clause intends."
  (if (eq a b) a (tk:lattice-join +posture-lattice+ a b)))

(defparameter +node-kinds+ '(:document :element :attribute :text :comment :pi :namespace)
  "The seven node kinds of the 28 fundamental item types (XSLT 3.0 §19.1). A
   U-type here is a list of these; the atomic and function kinds are
   never streamed nodes and are represented by their absence.")

(defun u-has-children-p (u)
  "XSLT 3.0 §19.8.1's test: does T intersect U{element(), document-node()}?"
  (or (member :element u) (member :document u)))

(defun u-selects-elements-p (u) (and (member :element u) t))

(defun %declared-u-type (seq-type)
  "The U-type a declared SequenceType corresponds to (XSLT 3.0 §19.1):
   its node kinds; NIL — no streamed node — for atomic, function, map
   and array types; every kind for item() and node()."
  (let ((kind (and (consp seq-type)
                   (ignore-errors (xt:item-type-kind (st-item-type seq-type))))))
    (case kind
      ((:node :item) +node-kinds+)
      ((:element :schema-element) '(:element))
      ((:attribute :schema-attribute) '(:attribute))
      (:document-node '(:document))
      (:text '(:text))
      (:comment '(:comment))
      ((:processing-instruction :pi) '(:pi))
      ((:namespace-node :namespace) '(:namespace))
      (t nil))))

;;; ---------------------------------------------------------------
;;; The context — bound dynamically, the way the focus is
;;; ---------------------------------------------------------------

(defvar *stream-context-posture* :striding
  "XSLT 3.0 §19.5: the posture of the construct that establishes the context.
   The W3C posture-and-sweep sets assess every expression with a
   striding context; a path, filter or simple map rebinds this for
   its right-hand operand to the posture of its left.")

(defvar *stream-context-type* +node-kinds+
  "XSLT 3.0 §19.2: the context item type, a U-type. U{N} when nothing narrows it;
   a path, filter or simple map rebinds this to the static type of its
   left-hand operand.")

(defvar *stream-type-declines* nil
  "Coverage declines recorded during one STREAM-TYPE-OF: each is a
   (HEAD . REASON). A decline answers roaming/free-ranging — the
   conservative side — and is COUNTED, so `not streamable' and `this
   pass does not know' stay distinguishable (the xpath-stream
   :judgment / :coverage distinction, kept).")

(defvar *stream-under-higher-order* nil
  "True while assessing a HIGHER-ORDER operand (XSLT 3.0 §19.8.1) or a
   predicate, which is one. XSLT 3.0 §19.8.9.3 reads it for fn:current:
   under a higher-order operand the call is climbing, because the node
   it returns is an ancestor-or-self of the context node there.")

(defvar *stream-user-function-rule* nil
  "XSLT 3.0 §19.8.5: a function of one argument, the call IR, answering
   (values POSTURE SWEEP U-TYPE FOUND) for a call on a STYLESHEET
   function — FOUND is NIL when the head names none. Bound by
   src/xslt/streamability.lisp while a stylesheet is analysed; unbound,
   a call outside the fn/math/map/array namespaces is a decline.")

(defvar *stream-user-function-param-types* nil
  "NIL, or a function of a function reference's (:qfunc …) HEAD and its
   ARITY answering the declared parameter SequenceTypes of the STYLESHEET
   function they name — one per parameter, NIL for one declared without
   `as' — or NIL when they name none. Set by src/xslt/streamability.lisp,
   whose resolver answers only while a stylesheet is analysed or run.
   %FUNCTION-ITEM-PARAM-TYPES reads it for `f:add#2', so that XSLT 3.0
   §19.8.9.8's type-determined usage of fold-left's $seq is decided by a
   stylesheet function's declaration as by a built-in's (intel-sf S1,
   2026-10-24: the typing kernel knew only fn: signatures, and a
   stylesheet function reference was navigation).")

(defvar *stream-preceding-consuming* nil
  "XSLT 3.0 §19.8.9.1 rule 8: T once some preceding sibling of an
   enclosing node, in the same sequence constructor, is consuming —
   accumulator-after is then motionless (the descent has happened),
   else consuming. Maintained by the sequence-constructor rule in
   src/xslt/streamability.lisp.")

(defvar *stream-in-pattern* nil
  "T while a pattern's predicate is assessed (XSLT 3.0 §19.8.10, through
   src/xslt/streamability.lisp): XSLT 3.0 §19.8.9.3 makes current()
   climbing and motionless there.")

(defvar *stream-extensions* nil
  "T when XSLT 3.0 §19.10's `processor extensions to the streamability
   rules' are in force — bound by the XSLT-level analysis, NIL for the
   W3C rows, which are the REC's letter. The extensions, each admitting
   a shape the streamed executor runs: a quantified expression whose
   `in' expression is streamed binds its variable to that posture
   instead of being roaming (XSLT 3.0 §19.8.8.2's note allows it;
   XSLT30TS sx-QuantifiedExpr and streamable-100..102 expect it); a
   counted positional predicate — `[1]', `[position() = 1 to 2]' — in a
   scanning expression (%SIBLING-COUNT-PREDICATE-P; sx-comma-021 and
   sixteen sibling sets); and the four set-operator cases of
   STREAM-TYPE-OF-SET-OP (a subset keeps its base's posture, same-depth
   striding operands, element-free striding operands, a climbing
   operand with its attributes; the sx-*-C stylesheets).")

(defvar *stream-repeated* nil
  "T while the right operand of `!' is assessed: it is evaluated once
   per item of the left, so a streaming-parameter reference in it is
   not singular (XSLT 3.0 §19.8.5, the notes under §19.8.4.18) — the
   XSLT30TS su-shallow-descent-903 refuses `(1 to 5) ! $n'. Read only
   by the variable rule; the simple-map rule itself is XSLT 3.0
   §19.8.8.7's, whose right operand is not a higher-order operand.")

(defvar *stream-variable-types* nil
  "The DECLARED types of the variables in scope — an alist of (SYMBOL .
   SEQ-TYPE) bound by src/xslt/streamability.lisp from `as' attributes
   (parameters, xsl:variable, an accumulator's $value) — which
   XSLT 3.0 §19.8.8.11 reads for a dynamic call's argument usages: a map
   or array type makes the argument absorption, a function type gives
   its parameter types, and no type at all is navigation.")

(defvar *stream-declared-variable-types* nil
  "XSLT 3.0 §19.1 Determining the Static Type of a Construct's VarRef row
   for the xsl:variable and xsl:param bindings in scope: `the declared type
   of the variable, defaulting to U{*}' — an alist (SYMBOL . SEQ-TYPE),
   innermost first, item()* for a binding with no `as', so that an untyped
   local shadows a typed global. Bound by src/xslt/streamability.lisp (the
   globals, then each local, template, function and xsl:iterate parameter
   where its body is assessed) and read only by %STATIC-TYPE-WITH-SIGNATURE
   for a variable the expression does not bind itself; unlike
   *STREAM-VARIABLE-TYPES* it moves no stream rule (internal record of 2026-12-06).")

(defvar *stream-expression-root* nil
  "XSLT 3.0 §19.8.9.3: *STREAM-UNDER-HIGHER-ORDER*'s value at the root of
   the outermost containing XPath expression E — bound by the XSLT layer
   when it assesses one of an instruction's expressions — so that a call
   on current() can tell a higher-order operand INSIDE E (climbing) from
   the instruction's own higher-order body around it (the context
   posture). NIL, the default, is the W3C rows' setting.")

(defvar *stream-accumulator-after-context* nil
  "XSLT 3.0 §19.8.9.1: where a call on accumulator-after stands — :BODY
   inside a sequence constructor, in the focus of its innermost
   instruction; :START or :END inside an xsl:accumulator-rule of that
   phase; NIL anywhere else (xsl:sort, xsl:param, xsl:key, a predicate,
   the right of a `/'), which the section's rules 6 and 7 make
   free-ranging. Bound by src/xslt/streamability.lisp; cleared with the
   focus.")

(defvar *stream-current-group* nil
  "XSLT 3.0 §19.8.9.4: while the body of an xsl:for-each-group F is
   assessed, (POSTURE SWEEP U-TYPE TOKEN) of F's select expression, TOKEN
   being *STREAM-UNDER-HIGHER-ORDER*'s value at the body — a call on
   current-group answers F's posture and sweep only when no higher-order
   operand lies between it and the body and the focus is still F's.
   Cleared by every construct that sets a new focus.")

(defvar *stream-variable-postures* nil
  "XSLT 3.0 §19.8.8.12 / XSLT 3.0 §19.8.5: the variables bound to a
   STREAMING PARAMETER while a declared-streamable stylesheet function's
   body is assessed — an alist of (SYMBOL POSTURE SWEEP U-TYPE), bound
   by src/xslt/streamability.lisp. Every other variable reference is
   grounded and motionless.")

(defmacro with-stream-context ((posture type) &body body)
  `(let ((*stream-context-posture* ,posture)
         (*stream-context-type* ,type))
     ,@body))

(defun %carried-group ()
  "What of *STREAM-CURRENT-GROUP* survives a change of focus: a grounded
   population's groups are grounded wherever current-group is called,
   so that binding is kept; a streamed one is not (XSLT 3.0 §19.8.9.4's
   third condition)."
  (let ((f *stream-current-group*))
    (and f (eq (first f) :grounded) f)))

(defun %decline (head reason)
  (push (cons head reason) *stream-type-declines*)
  (values :roaming :free-ranging nil))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.1.1 — the static type of an axis step, as a U-type
;;; ---------------------------------------------------------------

(defparameter +axis-heads+
  '(:child :descendant :descendant-or-self :parent :ancestor :ancestor-or-self
    :following-sibling :preceding-sibling :following :preceding :self
    :attribute :namespace)
  "The thirteen axes, as the IR spells them. `@x' parses to
   (:attribute \"x\") — the same shape as an axis step, which XSLT 3.0 §19.8.8.8
   says is exactly how it is to be read.")

(defun %doc-only-p (cit) (and cit (null (set-difference cit '(:document)))))

(defun axis-reachable-kinds (axis cit)
  "K(A, CIT) — XSLT 3.0 §19.1.1's table, verbatim in shape. CIT is already the
   intersection of the context item type with U{N}."
  (flet ((children () (if (or (member :element cit) (member :document cit))
                          '(:element :text :comment :pi) nil)))
    (case axis
      (:self cit)
      (:attribute (if (member :element cit) '(:attribute) nil))
      (:namespace (if (member :element cit) '(:namespace) nil))
      ((:child :descendant) (children))
      ((:following-sibling :preceding-sibling :following :preceding)
       (if (%doc-only-p cit) nil '(:element :text :comment :pi)))
      ((:parent :ancestor) (if (%doc-only-p cit) nil '(:element :document)))
      (:ancestor-or-self (union (axis-reachable-kinds :ancestor cit) cit))
      (:descendant-or-self (union (axis-reachable-kinds :descendant cit) cit))
      (t nil))))

(defun %principal-node-kind (axis)
  "XPath 3.1 §3.3.1.1 — attribute for the attribute axis, namespace for
   the namespace axis, element otherwise."
  (case axis (:attribute :attribute) (:namespace :namespace) (t :element)))

(defun %name-test-namespaced-p (test)
  "A name test that names a NON-EMPTY namespace, by prefix or by URI.
   A namespace node's name is in no namespace (XDM §6.4), so such a
   test on the namespace axis selects nothing — the base productions of
   the W3C sets record `namespace::ex:foo' as empty and `namespace::Q{}foo'
   as a namespace node, and this is the distinction they draw."
  (and (consp test)
       (case (first test)
         (:qname t)
         (:namespace t)
         (:qname-uri (plusp (length (second test))))
         (:namespace-uri (plusp (length (second test))))
         (t nil))))

(defun node-test-kinds (axis test)
  "T(NT) — XSLT 3.0 §19.1.1's second table: node() is U{N}, any other kind test
   is its own kind, a name test is the principal node kind of the axis."
  (cond
    ((or (eq test :node) (equal test '(:kind-test :node))) +node-kinds+)
    ((and (consp test) (eq (first test) :kind-test))
     (case (second test)
       (:text '(:text)) (:comment '(:comment))
       ((:processing-instruction :pi) '(:pi))
       ((:element :schema-element) '(:element))
       ((:attribute :schema-attribute) '(:attribute))
       (:document-node '(:document))
       (:namespace-node '(:namespace))
       (t +node-kinds+)))
    ((and (eq axis :namespace) (%name-test-namespaced-p test)) nil)
    (t (list (%principal-node-kind axis)))))

(defun axis-step-type (axis test cit)
  "The static type of Axis::NodeTest under context item type CIT:
   K(A, CIT) ∩ T(NT) (XSLT 3.0 §19.1.1)."
  (intersection (axis-reachable-kinds axis (intersection cit +node-kinds+))
                (node-test-kinds axis test)))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.8.9 — the streamability of an axis step
;;; ---------------------------------------------------------------

(defparameter +axis-step-table+
  '(;; context   axes                                          elements? posture   sweep
    (:climbing  (:self :parent :ancestor-or-self :ancestor)   :any      :climbing :motionless)
    (:climbing  (:attribute :namespace)                        :any      :striding :motionless)
    (:striding  (:parent :ancestor-or-self :ancestor)         :any      :climbing :motionless)
    (:striding  (:self :attribute :namespace)                 :any      :striding :motionless)
    (:striding  (:child)                                      :any      :striding :consuming)
    (:striding  (:descendant :descendant-or-self)             :yes      :crawling :consuming)
    (:striding  (:descendant :descendant-or-self)             :no       :striding :consuming)
    (:crawling  (:parent :ancestor-or-self :ancestor)         :any      :climbing :motionless)
    (:crawling  (:attribute :namespace)                       :any      :striding :motionless)
    (:crawling  (:self)                                       :yes      :crawling :motionless)
    (:crawling  (:self)                                       :no       :striding :motionless))
  "XSLT 3.0 §19.8.8.9's table `Streamability of Axis Steps Based on Context
   Posture', as data. The grounded row and `any other combination'
   (roaming, free-ranging) are the surrounding rules. `Selects
   elements?' is whether the step's U-type meets U{element()}.")

(defun %axis-table-lookup (context-posture axis selects-elements-p)
  (dolist (row +axis-step-table+ (values :roaming :free-ranging))
    (destructuring-bind (ctx axes elements posture sweep) row
      (when (and (eq ctx context-posture)
                 (member axis axes)
                 (or (eq elements :any)
                     (eq (and selects-elements-p t) (eq elements :yes))))
        (return (values posture sweep))))))

(defun %numeric-focus-independent-predicate-p (pred)
  "The predicate shape XSLT 3.0 §19.8.8.9 and XSLT 3.0 §19.8.8.10 single out: statically
   numeric AND independent of the focus — no context item, no axis
   step, no focus-dependent function anywhere in it. Such a predicate
   selects at most one node, so a crawling result becomes striding.
   Numeric-ness is asked of STATIC-TYPE-OF, the sibling instantiation."
  (labels ((focus-free-p (n)
             (cond ((not (consp n)) t)
                   ((eq (first n) :context-item) nil)
                   ((member (first n) +axis-heads+) nil)
                   ((member (first n) '(:path :filter)) nil)
                   ((and (call-ir-p n) (stringp (call-name n))
                         (member (call-name n) '("position" "last" "name" "local-name" "string"
                                             "number" "root" "has-children" "path" "generate-id"
                                             "base-uri" "document-uri" "namespace-uri" "node-name"
                                             "nilled" "data" "normalize-space" "string-length")
                                 :test #'string=))
                    nil)
                   (t (every #'focus-free-p (rest n))))))
    (and (focus-free-p pred)
         (let ((ty (static-type-of pred)))
           (and (not (st-unknown-p ty))
                (member (%atomic-family (st-item-type ty)) '(:numeric)))))))

(defun %predicate-motionless-p (pred posture type)
  "Is PRED motionless when assessed with POSTURE as its context posture
   and TYPE as its context item type (XSLT 3.0 §19.5, XSLT 3.0 §19.2: the step is the
   focus-setting container of its own predicates)?"
  (multiple-value-bind (p s)
      ;; a predicate is a higher-order operand of its step or filter
      (let ((*stream-under-higher-order* (cons :higher-order *stream-under-higher-order*))
            ;; a predicate sets its own focus: XSLT 3.0 §19.8.9.1 rule 7,
            ;; XSLT 3.0 §19.8.9.4's third condition
            (*stream-current-group* (%carried-group))
            (*stream-accumulator-after-context* nil))
        (with-stream-context (posture type) (stream-type-of pred)))
    (declare (ignore p))
    (eq s :motionless)))

(defun stream-type-of-axis-step (axis test predicates)
  "XSLT 3.0 §19.8.8.9, its rules in order. Returns (values POSTURE SWEEP U-TYPE)."
  (let ((ctx *stream-context-posture*)
        (type (axis-step-type axis test *stream-context-type*)))
    (cond
      ((eq ctx :grounded) (values :grounded :motionless type))
      ((eq ctx :roaming) (values :roaming :free-ranging type))
      ;; statically empty — the axis reaches nothing from this context
      ;; type, or the node test can never select on this axis
      ((null type) (values :grounded :motionless nil))
      ;; a descendant step with a numeric, focus-independent predicate
      ;; selects a singleton: striding, not crawling
      ((and (eq ctx :striding)
            (member axis '(:descendant :descendant-or-self))
            (some #'%numeric-focus-independent-predicate-p predicates))
       (values :striding :consuming type))
      (t
       (multiple-value-bind (posture sweep)
           (%axis-table-lookup ctx axis (u-selects-elements-p type))
         ;; a predicate that is not motionless makes the step roaming
         (if (some (lambda (p) (not (%predicate-motionless-p p posture type))) predicates)
             (values :roaming :free-ranging type)
             (values posture sweep type)))))))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.8.8 — path expressions, and the root rewrite of XSLT 3.0 §19.8.9.18
;;; ---------------------------------------------------------------

(defun %axis-step-form-p (form)
  (and (consp form) (member (first form) +axis-heads+) t))

(defun %declared-call-type (expr)
  "The F&O signature's declared return type of a call on a built-in
   function EXPR, as sequence-type IR; :UNKNOWN for anything else."
  (let* ((head (and (call-ir-p expr) (call-name expr)))
         (local (cond ((stringp head) head)
                      ((and (consp head) (eq (first head) :qfunc)
                            (or (equal (second head) "fn")
                                (equal (second head)
                                       '(:uri "http://www.w3.org/2005/xpath-functions"))))
                       (third head))
                      (t nil)))
         (declared (and local
                        (ignore-errors
                         (fn-declared-return-type "fn" local (length (call-args expr)))))))
    (or (and (stringp declared) (ignore-errors (fn-seq-type-ir declared)))
        (and (consp declared) declared)
        ;; XSLT's own node-returning functions, absent from the F&O tables:
        ;; XSLT 3.0 §20.2.2 "fn:key( $key-name as xs:string, $key-value as
        ;; xs:anyAtomicType*) as node()*" and XSLT 3.0 §20.1 "fn:document($uri-sequence
        ;; as item()*) as node()*". Unknown, a key() predicate read as
        ;; possibly NUMERIC — positional — and `item[key('change', @id,
        ;; $doc2)]' was refused as not motionless (XSLT30TS stream-211,
        ;; 2026-10-06).
        (and (member local '("key" "document") :test #'equal)
             (ignore-errors (fn-seq-type-ir "node()*")))
        :unknown)))

(defun %static-type-with-signature (expr)
  "The static type of EXPR (XSLT 3.0 §19.1): STATIC-TYPE-OF, and when that
   does not know — a built-in call's result, an axis step, a path or a
   filter — what the F&O signature's declared return type or the
   expression's shape says: `not(...)' and `matches(...)' are
   xs:boolean by their signatures, an axis step is nodes, a path is
   what its last step is, a filter what its base is. That is what keeps
   `p[not(has-children())]' (XSLT30TS streamable-135) and `p[@status]'
   (the REC's own motionless example) non-positional."
  (let ((ty (ignore-errors (static-type-of expr))))
    (cond
      ((and ty (not (st-unknown-p ty))) ty)
      ((not (consp expr)) :unknown)
      ((member (first expr) +axis-heads+) (st-nodes))
      ((eq (first expr) :path) (%static-type-with-signature (car (last expr))))
      ((eq (first expr) :filter) (%static-type-with-signature (second expr)))
      ((member (first expr) '(:stamp :in-scope-namespaces :default-element-namespace
                              :xpath-1.0-compat :default-collation :static-base-uri
                              :xpath-language-version))
       (%static-type-with-signature (car (last expr))))
      ;; XSLT 3.0 §19.1 Determining the Static Type of a Construct's
      ;; LetExpr, ForExpr and VarRef rows (internal record of 2026-12-06, internal record of 2026-12-06); a
      ;; variable the expression binds itself is STATIC-TYPE-OF's
      ((eq (first expr) :let) (%static-type-of-let expr))
      ((eq (first expr) :for) (%static-type-of-for expr))
      ((and (eq (first expr) :variable) (not (%static-variable-entry (second expr))))
       (%static-type-of-declared-variable expr))
      (t (%declared-call-type expr)))))

(defun %static-type-of-let (expr)
  "XSLT 3.0 §19.1 Determining the Static Type of a Construct: `LetExpr …
   let $x := S return E the static type of E', and a VarRef bound by let
   has `the static type of the expression to which the variable is bound'
   — each binding typed in turn, in scope for the later ones and for E.
   STATIC-TYPE-OF, which the raises read, keeps its :BINDING abstention
   (internal record of 2026-12-06)."
  (let ((*static-variable-types* *static-variable-types*))
    (dolist (b (second expr))
      (push (cons (second b) (%static-type-with-signature (third b)))
            *static-variable-types*))
    (%static-type-with-signature (third expr))))

(defun %static-type-of-for (expr)
  "XSLT 3.0 §19.1 Determining the Static Type of a Construct: `ForExpr …
   for $x in S return E the static type of E'. Each plain binding's
   variable is one item of its in-expression's type, in scope for the later
   bindings and for E, and the occurrence is
   spec:xslt-streaming-40#static-type-of-xpath-expressions “Static Type
   Inference for XPath Expressions”'s `C(S) * C(E)', with `(1,1) in the
   case of a variable declared in a ForExpr'. An XPath 4.0 typed or keyword
   binding (keywords after its expression) leaves its variables :UNKNOWN,
   which no XSLT 3.0 row types (internal record of 2026-12-06)."
  (flet ((times (a b)
           (cond ((null a) b) ((null b) a) ((eq a b) a) (t :*))))
    (let ((*static-variable-types* *static-variable-types*)
          (occ nil))
      (dolist (b (second expr))
        (let ((ty (if (cdddr b) :unknown (%static-type-with-signature (third b)))))
          (setf occ (times occ (if (st-unknown-p ty) :* (st-occ ty))))
          (push (cons (second b) (st-with-occ ty nil)) *static-variable-types*)
          (let ((value (getf (cdddr b) :value)))
            (when value (push (cons value :unknown) *static-variable-types*)))))
      (let ((e (%static-type-with-signature (third expr))))
        (st-with-occ e (times occ (and (consp e) (st-occ e))))))))

(defun %static-type-of-declared-variable (expr)
  "XSLT 3.0 §19.1 Determining the Static Type of a Construct: a VarRef to an
   xsl:variable or xsl:param has `the declared type of the variable,
   defaulting to U{*}' — the XSLT layer's *STREAM-DECLARED-VARIABLE-TYPES*,
   asked only when the expression does not bind the name itself; :UNKNOWN
   outside a stylesheet (internal record of 2026-12-06)."
  (let ((hit (assoc (second expr) *stream-declared-variable-types*)))
    (if hit (cdr hit) :unknown)))

(defun %positional-call-p (ir)
  "Does IR call, or reference, position, last or function-lookup —
   outside any nested predicate (XSLT 3.0 §19.8.10)?

   THE ONE OWNER of that question (internal record of 2026-12-07, internal record of 2026-12-07 F1/F4): the
   evaluator's cheap NON-POSITIONAL-PREDICATE-P, which the `//' folds and
   the pattern matcher consult, asks it here. A name is judged by its LOCAL
   part whatever its prefix or namespace — `position', `fn:position',
   `Q{…}position' as a call, `position#0' or `fn:position#0' as a named
   reference — so a user function locally named position, last or
   function-lookup is judged positional too (conservative: it loses a fold,
   never an answer). Exempt is a predicate nested in a filter or an axis
   step, which has its own focus; NOT exempt are a filter's base, a dynamic
   call's arguments and a lookup's key (`$f(position())', `$m?(position())'),
   which the outer focus evaluates. Every element of a list is walked,
   including a list's head when it is itself a list (a let's or a for's
   bindings, `let $x := position()')."
  (labels ((named (h)
             (cond ((stringp h) h)
                   ((and (consp h) (eq (car h) :qfunc)) (third h))
                   (t nil)))
           (positional-name-p (name)
             (and (stringp name)
                  (member name '("position" "last" "function-lookup") :test #'string=)))
           (walk-elements (x)
             (loop for tail on x while (consp tail)
                   do (walk (car tail))))
           (walk (x)
             (when (consp x)
               (cond
                 ((and (call-ir-p x) (positional-name-p (named (call-name x))))
                  (return-from %positional-call-p t))
                 ((and (eq (car x) :named-fn-ref) (positional-name-p (named (second x))))
                  (return-from %positional-call-p t))
                 ;; a nested predicate is exempt: a filter's predicates —
                 ;; but not its base, nor a dynamic call's arguments or a
                 ;; lookup's key, which are evaluated in the outer focus
                 ((eq (car x) :filter)
                  (walk (second x))
                  (dolist (op (cddr x))
                    (when (and (consp op) (member (car op) '(:dynamic-call :lookup-op)))
                      (walk-elements (cdr op)))))
                 ;; …and an axis step's predicates
                 ((member (car x) +axis-heads+) nil)
                 (t (walk-elements x))))))
    (walk ir)
    nil))

(defun %non-numeric-type-p (static-type)
  "XSLT 3.0 §19.8.10: is the intersection of STATIC-TYPE with U{xs:decimal,
   xs:double, xs:float} empty? Unknown, item() and anyAtomicType are
   potentially numeric."
  (and (consp static-type) (not (st-unknown-p static-type))
       (let* ((it (st-item-type static-type))
              (kind (and (consp it) (ignore-errors (xt:item-type-kind it)))))
         (case kind
           ((nil :item) nil)
           (:atomic-type
            (let ((family (ignore-errors (%atomic-family it))))
              (and family (not (eq family :numeric)) (not (eq family :other)) t)))
           (t t)))))

(defun %positional-predicate-p (pred)
  "XSLT 3.0 §19.8.10's non-positional predicate, negated: a call on
   position, last or function-lookup outside a nested predicate, or a
   potentially numeric static type."
  (or (%positional-call-p pred)
      (not (%non-numeric-type-p (%static-type-with-signature pred)))))

(defun %positive-integer-literal-p (x)
  "The IR of an IntegerLiteral n >= 1 — the `[1]' a walk decides by count."
  (and (consp x) (eq (car x) :number) (integerp (second x)) (plusp (second x))))

(defun %counted-comparison-p (p)
  "`position() OP n' or `n OP position()' for an integer literal n — the
   comparison a walk decides by count (%SIBLING-COUNT-PREDICATE-P)."
  (and (consp p) (= (length p) 3)
       (member (car p) '(:= :eq :!= :ne :< :lt :<= :le :> :gt :>= :ge))
       (or (and (%call-named-p (second p) "position") (%positive-integer-literal-p (third p)))
           (and (%positive-integer-literal-p (second p)) (%call-named-p (third p) "position")))))

(defun %counted-range-p (p)
  "`position() = a to b' for integer literals a and b — the membership
   test a walk decides by count (%SIBLING-COUNT-PREDICATE-P)."
  (and (consp p) (= (length p) 3) (member (car p) '(:= :eq))
       (%call-named-p (second p) "position")
       (let ((r (third p)))
         (and (consp r) (eq (car r) :to)
              (%positive-integer-literal-p (second r))
              (%positive-integer-literal-p (third r))))))

(defun %sibling-count-predicate-p (pred)
  "A predicate this processor decides by counting same-step siblings at
   a node's start tag: an IntegerLiteral (`ITEM[1]'), `position() OP n',
   `n OP position()', `position() = a to b', and `and'/`or' over those —
   the shape %STREAM-POSITION-PREDICATE-VALUE (src/xslt/streamed.lisp)
   evaluates by delivery count, restated here because the analysis
   loads before the executor; the two must move together. XSLT 3.0
   §19.8.10 lists `p[1]' and `p[position() gt 2]' among the patterns
   that are NOT motionless, so on the REC's letter each disqualifies a
   scanning expression; admitting them is what XSLT 3.0 §19.10 calls a
   processor extension to the streamability rules, and what the
   XSLT30TS expects (`/BOOKLIST/BOOKS/ITEM[1]//text()' and
   `ITEM[position() = 1 to 2]//text()' under streamable=\"yes\", in
   sx-comma-021 and its sixteen sibling sets). `last()' stays positional:
   it cannot be decided without look-ahead."
  (cond ((%positive-integer-literal-p pred) t)
        ((not (consp pred)) nil)
        ((and (member (car pred) '(:and :or)) (= (length pred) 3))
         (and (%sibling-count-predicate-p (second pred))
              (%sibling-count-predicate-p (third pred))))
        (t (or (%counted-range-p pred) (%counted-comparison-p pred)))))

(defun %pattern-predicate-p (pred type)
  "XSLT 3.0 §19.8.10: a top-level predicate a motionless pattern admits —
   motionless with a striding context of TYPE, and non-positional. Under
   *STREAM-EXTENSIONS* (XSLT 3.0 §19.10) an integer-literal predicate is
   admitted as well — see %SIBLING-COUNT-PREDICATE-P; the W3C rows, which
   run with the extensions off, keep the letter (`section//head[1]' is
   the REC's own non-scanning example)."
  (or (and *stream-extensions* (%sibling-count-predicate-p pred))
      (and (%predicate-motionless-p pred :striding type)
           (not (%positional-predicate-p pred)))))

(defun %striding-variable-ref-p (op)
  "Is OP a variable reference whose binding in *STREAM-VARIABLE-POSTURES*
   is STRIDING (a streaming parameter's, XSLT 3.0 §19.8.5)?"
  (and (consp op) (eq (car op) :variable)
       (eq (first (cdr (assoc (second op) *stream-variable-postures*))) :striding)))

(defun %scanning-expression-p (steps)
  "XSLT 3.0 §19.8.8.8: a RelativePathExpr syntactically equivalent to a
   MOTIONLESS pattern. Read from the expression tree: every operand is
   an axis step on an axis the pattern grammar admits (XSLT 3.0 §5.5.2:
   child, descendant, descendant-or-self, self, attribute, namespace) —
   `.', the abbreviation's self::node(), among them — whose predicates
   are the ones a motionless pattern admits (XSLT 3.0 §19.8.10:
   motionless under a striding context of the step's type, and
   non-positional); a leading `/' (the (:root :node) step) is the
   pattern's leading `/' or `//'. The REC's own example
   `section//head[1]' is the case that must NOT qualify, and
   `//p[@a = 1]' the one that must (2026-09-07: it was declined by
   forbidding predicates outright)."
  ;; A leading reference to a STRIDING variable — a declared-streamable
  ;; function's streaming parameter (XSLT 3.0 §19.8.5: "Such a variable reference
  ;; is striding") — stands where the pattern's context would: the
  ;; REC's own deep-descent example, `$input//comment()', is stated to
  ;; meet that category's crawling rule, which only this reading gives
  ;; (XSLT30TS function-5016's `$node//section', 2026-10-06).
  (when (and (cdr steps) (%striding-variable-ref-p (first steps)))
    (setf steps (rest steps)))
  (and steps
       (every (lambda (s)
                (or (equal s '(:root :node))
                    (equal s '(:context-item))
                    (and (%axis-step-form-p s)
                         (member (first s) '(:child :descendant :descendant-or-self
                                             :self :attribute :namespace))
                         (let ((type (node-test-kinds (first s) (second s))))
                           (every (lambda (p) (%pattern-predicate-p p type)) (cddr s))))))
              steps)
       ;; a pattern is a PATH: the leading root alone is not one
       (some #'%axis-step-form-p steps)))

(defun %root-step ()
  "The leading `/': XSLT 3.0 §19.8.8.8 rewrites it to (root(self::node()) treat
   as document-node()), and XSLT 3.0 §19.8.9.18 rewrites root(X) to X when X is
   striding with static type U{document-node()}, else to
   head((X)/ancestor-or-self::node()) — a climbing, motionless
   singleton. Returns (values POSTURE SWEEP U-TYPE) for the step."
  (let ((ctx *stream-context-posture*)
        (cit (intersection *stream-context-type* +node-kinds+)))
    (cond
      ((eq ctx :grounded) (values :grounded :motionless '(:document)))
      ((eq ctx :roaming) (values :roaming :free-ranging '(:document)))
      ((and (eq ctx :striding) (%doc-only-p cit)) (values :striding :motionless '(:document)))
      ;; head(self::node()/ancestor-or-self::node()): ancestor-or-self is
      ;; climbing and motionless from every non-grounded context posture
      ;; (XSLT 3.0 §19.8.8.9's table), head passes the singleton through (T)
      (t (values :climbing :motionless '(:document))))))

(defun stream-type-of-path (operands)
  "XSLT 3.0 §19.8.8.8 @path-is-left-associative. A path is left-associative: each operand is assessed with
   the posture and static type of everything to its left as its context;
   the sweep is the wider of the sweeps; the posture is the last
   operand's, reassessed for scanning expressions when it is roaming —
   at every prefix, since `(//item)/copy-of()' is a scanning expression
   followed by a step (XSLT30TS si-group-203; 2026-09-07)."
  (let ((posture *stream-context-posture*)
        (type *stream-context-type*)
        (sweep :motionless))
    (loop for op in operands
          for first = t then nil
          for i from 1
          do (multiple-value-bind (p s u)
                 ;; every operand but the first stands in a focus the
                 ;; path set: XSLT 3.0 §19.8.9.1 rule 7, §19.8.9.4
                 (let ((*stream-current-group* (if first *stream-current-group* (%carried-group)))
                       (*stream-accumulator-after-context*
                         (and first *stream-accumulator-after-context*))
                       ;; A SET OPERATOR as a NON-FINAL operand gets the
                       ;; REC's letter, not XSLT 3.0 §19.10's extension:
                       ;; `(/BOOKLIST/ITEM | /BOOKLIST/MAGAZINE)/PRICE'
                       ;; is crawling, then roaming, so XTSE3430
                       ;; (XSLT30TS sx-union-202, "though streamable in
                       ;; Saxon"), while the sx-*-C stylesheets' final
                       ;; unions keep the extension. XSLT 3.0 §19.10 allows
                       ;; extensions only at user option; this is the
                       ;; narrowest scope the suite's own expectations
                       ;; admit (2026-10-06).
                       (*stream-extensions*
                         (and *stream-extensions*
                              (not (and (consp op) (member (first op) '(:union :intersect :except))
                                        (< i (length operands)))))))
                   (with-stream-context (posture type)
                     (cond ((equal op '(:root :node)) (%root-step))
                           ((%axis-step-form-p op)
                            (stream-type-of-axis-step (first op) (second op) (cddr op)))
                           (t (stream-type-of op)))))
               (setf posture p sweep (sweep-max sweep s) type u))
             ;; XSLT 3.0 §19.8.8.8's @reassessment reassessment of a scanning expression.
             ;; The provisional roaming came from a step whose table row
             ;; is `any other combination' — roaming AND free-ranging —
             ;; so the sweep carries the free-ranging too, and the REC's
             ;; own example says `section//head' is crawling and
             ;; CONSUMING: a scanning expression is evaluated by scanning
             ;; all descendants once, which is consuming (measured
             ;; 2026-09-07: without this the example and 544 corpus rows
             ;; came back crawling/free-ranging).
             (when (and (eq posture :roaming) (%scanning-expression-p (subseq operands 0 i)))
               (setf posture (if (u-selects-elements-p type) :crawling :striding)
                     sweep :consuming)))
    (values posture sweep type)))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.8.10 — filter expressions; XSLT 3.0 §19.8.8.7 — simple map
;;; ---------------------------------------------------------------

(defun %filter-over (bp bs bu predicates)
  "XSLT 3.0 §19.8.8.10 over a base already assessed as (BP BS BU)."
  (cond
    ((and (eq bp :crawling) (some #'%numeric-focus-independent-predicate-p predicates))
     (values :striding bs bu))
    ((every (lambda (p) (%predicate-motionless-p p bp bu)) predicates)
     (values bp bs bu))
    (t (values :roaming :free-ranging bu))))

(defun %dynamic-call (base call)
  "XSLT 3.0 §19.8.8.11: the base has usage inspection; each argument
   the type-determined usage of the corresponding parameter when the
   base's signature is statically known (an inline function, a named
   function reference, a variable with a declared function, map or
   array type), else navigation. Placeholders are not operands."
  (let* ((args (remove-if #'%placeholder-p (rest call)))
         (params (%function-item-param-types base)))
    (general-rules
     (cons (%operand base :inspection)
           (loop for a in args for i from 0
                 collect (%operand a (if (eq params :unknown)
                                         :navigation
                                         (type-determined-usage (nth i params)))))))))

(defun %lookup (base lookup)
  "XSLT 3.0 §19.8.8.18: E?K — E has usage inspection; a wildcard, name or
   integer K is no operand, a parenthesized K has usage absorption."
  (let ((k (second lookup)))
    (general-rules
     (cons (%operand base :inspection)
           (and (consp k) (list (%operand k :absorption)))))))

(defun stream-type-of-filter (base predicates)
  "XSLT 3.0 §19.8.8.10 for a filter expression B[P]; and, because the IR
   spells a dynamic function call $F(X, Y) as a filter whose first
   `predicate' is (:dynamic-call X Y) and a lookup E?K as one whose
   first is (:lookup-op K), XSLT 3.0 §19.8.8.11 and §19.8.8.18 for those
   shapes — any predicates after them filter the call's result."
  (let ((p1 (first predicates)))
    (if (and (consp p1) (member (first p1) '(:dynamic-call :lookup-op)))
        (multiple-value-bind (p s u)
            (if (eq (first p1) :dynamic-call)
                (%dynamic-call base p1)
                (%lookup base p1))
          (cond ((null (rest predicates)) (values p s u))
                ;; a CHAIN of postfix operations — `E?K(X)', a lookup
                ;; then a call on its result — is the next one with the
                ;; filter so far as its base; read as a predicate it
                ;; declined, and `random-number-generator(.)?permute($o)'
                ;; made a grounded body free-ranging (XSLT30TS
                ;; si-iterate-037, 2026-10-06)
                ((and (consp (second predicates))
                      (member (first (second predicates)) '(:dynamic-call :lookup-op)))
                 (stream-type-of-filter (list :filter base p1) (rest predicates)))
                (t (%filter-over p s u (rest predicates)))))
        (multiple-value-bind (bp bs bu) (stream-type-of base)
          (%filter-over bp bs bu predicates)))))

(defun stream-type-of-simple-map (lhs rhs)
  (multiple-value-bind (lp ls lu) (stream-type-of lhs)
    (multiple-value-bind (rp rs ru)
        ;; the right operand stands in the focus the left one set
        (let ((*stream-current-group* (%carried-group))
              (*stream-accumulator-after-context* nil)
              (*stream-repeated* t))
          (with-stream-context (lp lu) (stream-type-of rhs)))
      (values rp (sweep-max ls rs) ru))))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.8.4 — union, intersect, except
;;; ---------------------------------------------------------------

(defun %sibling-paths-p (lhs rhs)
  "Do LHS and RHS, as path IR from the same context, select nodes at
   the same DEPTH — the same number of steps, every step on the child
   axis (the last may be an attribute step), both rooted or both
   relative? Nodes at one depth cannot nest, and nesting is the whole
   reason XSLT 3.0 §19.8.8.4 makes two striding operands crawling
   (\"consider author | author/name\"); its note gives `(author |
   editor)' the striding rewrite `*[self::author or self::editor]',
   which is this case with one step. `P/PRICE union P/QUANTITY'
   (sx-union-C r-015) and `BOOKS/ITEM[1]/* union BOOKS/*/AUTHOR'
   (r-018) are the corpus's two shapes."
  (flet ((child-steps-p (path)
           (and (consp path) (eq (first path) :path) (> (length path) 1)
                (let ((steps (rest path)))
                  (when (equal (first steps) '(:root :node)) (pop steps))
                  (and steps
                       (every (lambda (s) (and (%axis-step-form-p s) (eq (first s) :child)))
                              (butlast steps))
                       (let ((l (car (last steps))))
                         (and (%axis-step-form-p l) (member (first l) '(:child :attribute))))))))
         (rooted-p (path) (equal (second path) '(:root :node))))
    (and (child-steps-p lhs) (child-steps-p rhs)
         (= (length lhs) (length rhs))
         (eq (rooted-p lhs) (rooted-p rhs)))))

(defun %attribute-only-u-p (u)
  "Does the static U-type U select attribute (or namespace) nodes and
   nothing else — `ancestor::*/@*'? Such nodes are readable wherever
   their owner element is, which is what lets a union of a climbing
   operand with its attributes keep the climbing posture (extension 4
   in STREAM-TYPE-OF-SET-OP)."
  (and (consp u) (every (lambda (k) (member k '(:attribute :namespace))) u)))

(defun %set-op-extension (kind lhs rhs lp ls lu rp rs ru u)
  "XSLT 3.0 §19.10's processor extensions for a set operator whose
   operands classify as (LP LS LU) and (RP RS RU) with union type U —
   (values POSTURE SWEEP U-TYPE), or NIL where none applies and the
   REC's rules 4 and 5 decide. Four cases, each admitting a shape the
   streamed executor runs: (1) `A except B' or `A intersect B' with a
   streamed A keeps A's posture — the result is a subset of A
   (si-group-055 applies templates to `current-group() except .' in a
   streamable mode); (2) two striding operands selecting nodes of the
   same depth are striding — `P/PRICE union P/QUANTITY' is
   `P/*[self::PRICE or self::QUANTITY]', XSLT 3.0 §19.8.8.4's own
   rewrite (sx-union-C r-015); (3) two striding operands whose union
   selects no element are striding, since only element results can
   nest (\"consider author | author/name\" is the note's reason for
   crawling; sx-union-C r-022); (4) a climbing operand with an
   attribute-only striding one stays climbing — an ancestor's
   attributes are readable wherever the ancestor is (sx-union-C r-030)."
  (cond ((and (member kind '(:except :intersect))
              (member lp '(:striding :crawling))
              (member rp '(:striding :crawling :climbing)))
         (values lp (sweep-max ls rs) lu))
        ((and (eq lp :striding) (eq rp :striding)
              (or (%sibling-paths-p lhs rhs) (not (u-selects-elements-p u))))
         (values :striding (sweep-max ls rs) u))
        ((or (and (eq lp :climbing) (eq rp :striding) (%attribute-only-u-p ru))
             (and (eq rp :climbing) (eq lp :striding) (%attribute-only-u-p lu)))
         (values :climbing (sweep-max ls rs) u))
        (t nil)))

(defun stream-type-of-set-op (lhs rhs &optional kind)
  "XSLT 3.0 §19.8.8.4, its five rules in order. Under *STREAM-EXTENSIONS*
   (XSLT 3.0 §19.10's `processor extensions to the streamability rules')
   %SET-OP-EXTENSION's four cases sit between the REC's rule 3 and rule 4
   — each expected by the XSLT30TS's sx-*-C stylesheets, which the letter
   refuses whole (2026-09-15, narrative sx-streamability-regression).
   The REC's rule, exact on the W3C rows, makes two striding operands
   crawling and a climbing operand beside a striding one roaming."
  (multiple-value-bind (lp ls lu) (stream-type-of lhs)
    (multiple-value-bind (rp rs ru) (stream-type-of rhs)
      (let ((u (union lu ru)))
        (cond
          ((or (eq ls :free-ranging) (eq rs :free-ranging)) (values :roaming :free-ranging u))
          ((and (eq lp :grounded) (eq ls :motionless)) (values rp rs u))
          ((and (eq rp :grounded) (eq rs :motionless)) (values lp ls u))
          ((and (eq lp :climbing) (eq rp :climbing)) (values :climbing (sweep-max ls rs) u))
          (t
           (multiple-value-bind (p s uu)
               (and *stream-extensions* (%set-op-extension kind lhs rhs lp ls lu rp rs ru u))
             (cond (p (values p s uu))
                   ((and (member lp '(:striding :crawling)) (member rp '(:striding :crawling)))
                    (values :crawling (sweep-max ls rs) u))
                   (t (values :roaming :free-ranging u))))))))))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.1 — the general rules, over operands with usages
;;; ---------------------------------------------------------------

(defstruct (operand (:constructor make-operand (posture sweep type usage &key higher-order choice)))
  posture sweep type usage higher-order choice)

(defun %adjusted-sweep (o)
  "XSLT 3.0 §19.8.1's adjusted sweep S′ of one operand."
  (let ((p (operand-posture o)) (s (operand-sweep o)) (u (operand-usage o)))
    (cond
      ((or (eq s :free-ranging) (eq p :roaming)) :free-ranging)
      ((eq p :grounded) s)
      (t (let ((u2 (if (and (eq u :absorption) (not (u-has-children-p (operand-type o))))
                       :inspection u)))
           ;; the table `Computing the Adjusted Sweep': absorption is
           ;; free-ranging from climbing and consuming from striding or
           ;; crawling; inspection and transmission keep S; navigation is
           ;; free-ranging from every streamed posture
           (case u2
             (:absorption (if (eq p :climbing) :free-ranging :consuming))
             ((:inspection :transmission) s)
             (t :free-ranging)))))))

(defun %potentially-consuming-p (o s2)
  (or (eq s2 :consuming)
      (and (eq (operand-usage o) :transmission) (not (eq (operand-posture o) :grounded)))))

(defun %general-result-type (operands)
  "What a construct under the general rules can return: the streamed
   nodes of its transmitted operands; nothing node-shaped otherwise."
  (let ((u '()))
    (dolist (o operands u)
      (when (eq (operand-usage o) :transmission)
        (setf u (union u (operand-type o)))))))

(defun general-rules (operands &key singleton-result)
  "XSLT 3.0 §19.8.1, in its own order. OPERANDS carry posture, sweep, static
   type, usage, and the higher-order / choice-group flags. Returns
   (values POSTURE SWEEP U-TYPE)."
  (let* ((adjusted (mapcar (lambda (o) (cons o (%adjusted-sweep o))) operands))
         (pc (remove-if-not (lambda (a) (%potentially-consuming-p (car a) (cdr a))) adjusted))
         (type (%general-result-type operands)))
    (cond
      ((null operands) (values :grounded :motionless nil))
      ((some (lambda (a) (eq (cdr a) :free-ranging)) adjusted) (values :roaming :free-ranging type))
      ((> (length pc) 1)
       (cond
         ((every (lambda (a) (operand-choice (car a))) pc)
          (values (reduce #'posture-join (mapcar (lambda (a) (operand-posture (car a))) pc))
                  (apply #'sweep-max (mapcar #'cdr pc))
                  type))
         ((and (every (lambda (a) (eq (cdr a) :motionless)) pc)
               (let ((p0 (operand-posture (car (first pc)))))
                 (every (lambda (a) (eq (operand-posture (car a)) p0)) pc)))
          (values (operand-posture (car (first pc))) :motionless type))
         (t (values :roaming :free-ranging type))))
      ((= (length pc) 1)
       (let* ((a (first pc)) (o (car a)) (s2 (cdr a)))
         (cond
           ((operand-higher-order o) (values :roaming :free-ranging type))
           ((member (operand-usage o) '(:absorption :inspection)) (values :grounded :consuming nil))
           ((and (eq (operand-posture o) :crawling) singleton-result) (values :striding s2 type))
           (t (values (operand-posture o) s2 type)))))
      (t (values :grounded :motionless type)))))

(defun %operand (expr usage &key higher-order choice (posture *stream-context-posture*) (type *stream-context-type*))
  "Assess EXPR in the given context and wrap it with its usage."
  (multiple-value-bind (p s u)
      ;; a fresh token per higher-order operand, so a construct can tell
      ;; whether one lies between it and a point it remembers
      ;; (XSLT 3.0 §19.8.9.4's current-group)
      (let ((*stream-under-higher-order* (if higher-order
                                             (cons :higher-order *stream-under-higher-order*)
                                             *stream-under-higher-order*)))
        (with-stream-context (posture type) (stream-type-of expr)))
    (make-operand p s u usage :higher-order higher-order :choice choice)))

(defun general-rules-over (exprs usages &key singleton-result)
  "The proforma form: EXPRS with USAGES positionally (the last usage
   repeats for varargs)."
  (general-rules
   (loop for e in exprs
         for i from 0
         collect (%operand e (or (nth i usages) (car (last usages)))))
   :singleton-result singleton-result))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.9 — built-in function usages (a working subset; the
;;; conservative default for the rest)
;;; ---------------------------------------------------------------

(defparameter +singleton-result-functions+ '("head" "exactly-one" "zero-or-one")
  "XSLT 3.0 §19.8.1: the built-ins whose return type has maximum cardinality one
   — a crawling transmitted operand becomes striding through them.")

(defun %fn-local-name (head)
  (cond ((stringp head) head)
        ((and (consp head) (eq (first head) :qfunc)) (third head))
        (t nil)))

(defun %fn-prefix (head)
  (and (consp head) (eq (first head) :qfunc) (second head)))

(defun %xsd-constructor-head-p (head)
  "Is HEAD a call in the XML Schema namespace — a constructor function?
   Decided as XSD-NAMESPACE-DESIGNATOR-P decides it: by what the prefix
   resolves to, the predeclared prefix only as the fallback."
  (and (%qfunc-head-p head)
       (xsd-namespace-designator-p (second head))))

(defun stream-type-of-call (ir)
  "XSLT 3.0 §19.8.8.14 / XSLT 3.0 §19.8.9 @from-the-derived-table, from the DERIVED table
   *DERIVED-STREAM-USAGES* (src/eval/stream-usages-derived.lisp,
   tools/stream-usages.sh — one row per entry of XSLT 3.0 §19.8.9's @usage-list list, read
   out of the markup). A :proforma row applies the general rules with
   its usages, the last usage repeating for a longer argument list; an
   :equivalent row spells the defaulted call out (`x' a supplied
   argument, `.' the context item, `/' the root) and re-enters; a
   :special row dispatches on its section id through
   +SPECIAL-USAGE-HANDLERS+, which the load-time assertion below holds
   total over the table. A constructor function xs:T(X) is `X cast as
   T' (XPath 3.1 §3.14.1), absorption by XSLT 3.0 §19.8.8.6. A
   stylesheet function answers through *STREAM-USER-FUNCTION-RULE*
   (XSLT 3.0 §19.8.5). A function the section does not list is
   assessed with NAVIGATION on every argument — the conservative
   side — and recorded as a decline. Replaced the hand-written subset
   `+builtin-usages+' on 2026-09-07 (narrative stream-usages-derived)."
  (let* ((head (first ir))
         (local (%fn-local-name head))
         (prefix (%usage-prefix head)))
    (cond
      ((%xsd-constructor-head-p head) (general-rules-over (rest ir) '(:absorption)))
      ((null prefix)
       (multiple-value-bind (p s u found)
           (and *stream-user-function-rule* (funcall *stream-user-function-rule* ir))
         (if found
             (values p s u)
             (%decline head "user or extension function: usage unknown, navigation assumed"))))
      (t (%apply-usage-row prefix local (rest ir) head 0)))))

(defun type-determined-usage (seq-type)
  "XSLT 3.0 §19.8.4's definition: the usage an operand gets from its
   REQUIRED TYPE, ignoring the occurrence indicator — function(*) or a
   subtype (maps and arrays included) is inspection; an atomic or
   union type is absorption; anything else, nodes and item() among
   them, is navigation. An absent or unparsed type is navigation too:
   no signature, no information (XSLT 3.0 §19.8.8.11)."
  (let ((kind (and (consp seq-type) (xt:item-type-kind (st-item-type seq-type)))))
    (case kind
      ((:function :map :array) :inspection)
      (:atomic-type :absorption)
      (t :navigation))))

(defun %named-fn-ref-param-types (head arity)
  "The declared parameter SequenceTypes of the function HEAD#ARITY names:
   an F&O signature for a bare name (the fn namespace), the stylesheet
   function's own `as' attributes for a prefixed one
   (*STREAM-USER-FUNCTION-PARAM-TYPES*), :UNKNOWN when neither knows it.
   XSLT 3.0 §19.8.9.8: `the first argument $seq having type-determined
   usage based on the type of the second argument of the function
   supplied as $f' — whatever function that is. Until 2026-10-24 a
   prefixed reference such as `f:add#2' (XSLT30TS sf-fold-left, whose
   f:add declares xs:double) was :UNKNOWN, so navigation."
  (cond
    ((stringp head)
     (loop for position from 1 to arity
           collect (let ((declared (ignore-errors
                                    (fn-declared-arg-type-string "fn" head arity position))))
                     (and declared (ignore-errors (fn-seq-type-ir declared))))))
    ((and (consp head) (eq (first head) :qfunc) *stream-user-function-param-types*)
     (let ((types (funcall *stream-user-function-param-types* head arity)))
       (if (and types (= (length types) arity)) types :unknown)))
    (t :unknown)))

(defun %function-item-param-types (expr)
  "The declared parameter SequenceTypes of the function item EXPR
   denotes, when that is statically known: an inline function's `as'
   clauses (NIL for a parameter declared without one, which is item()*
   and so navigation), or a named function reference's signature
   (%NAMED-FN-REF-PARAM-TYPES). :UNKNOWN for anything else — a variable,
   a call — which XSLT 3.0 §19.8.8.11 answers with navigation on every
   argument."
  (cond
    ((and (consp expr) (eq (first expr) :inline-fn))
     (mapcar #'third (second expr)))
    ((and (consp expr) (eq (first expr) :named-fn-ref) (integerp (third expr)))
     (%named-fn-ref-param-types (second expr) (third expr)))
    ;; a variable with a declared type (the XSLT layer's `as'): a map's
    ;; key type, an array's xs:integer, a function type's parameters
    ((and (consp expr) (eq (first expr) :variable))
     (let* ((ty (cdr (assoc (second expr) *stream-variable-types*)))
            (it (st-item-type ty)))
       (cond ((not (consp it)) :unknown)
             ((eq (first it) :map-test)
              (list (st (or (second it) (list :atomic-type +xsd-type-prefix+ "anyAtomicType")))))
             ((eq (first it) :array-test) (list (st-integer)))
             ((and (eq (first it) :function-test) (listp (second it))) (second it))
             (t :unknown))))
    (t :unknown)))

(defparameter +type-determined-refinements+
  '(;; local          (ARG-INDEX . PARAM-INDEX)...  — the function item is the LAST argument
    ("fold-left"     . ((0 . 1)))          ; XSLT 3.0 §19.8.9.8: $seq by $f's SECOND parameter
    ("for-each"      . ((0 . 0)))          ; XSLT 3.0 §19.8.9.10: $seq by $f's single parameter
    ("for-each-pair" . ((0 . 0) (1 . 1)))) ; XSLT 3.0 §19.8.9.11: $seq1, $seq2 by $f's first and second
  "The built-ins whose proforma NAVIGATION on a sequence argument is
   refined to the TYPE-DETERMINED usage of the corresponding parameter
   of the function item supplied last. When that function item's
   parameter types are not statically known the proforma stands.")

(defun %refine-usages (local args usages)
  "USAGES with XSLT 3.0 §19.8.9.8/10/11's type-determined refinements
   applied for LOCAL, when the function item's parameter types are
   statically known; USAGES unchanged otherwise."
  (let ((refinements (cdr (assoc local +type-determined-refinements+ :test #'string=))))
    (if (null refinements)
        usages
        (let ((params (%function-item-param-types (car (last args)))))
          (if (eq params :unknown)
              usages
              (let ((refined (copy-list usages)))
                (dolist (r refinements refined)
                  (destructuring-bind (arg-index . param-index) r
                    (when (< arg-index (length refined))
                      (setf (nth arg-index refined)
                            (type-determined-usage (nth param-index params))))))))))))

(defun %placeholder-p (arg)
  "The `?' of a partial function application, as the IR spells it."
  (and (consp arg) (eq (first arg) :placeholder)))

(defun %focus-dependent-p (prefix local arity)
  "Is PREFIX:LOCAL at ARITY a focus-dependent function — one that reads
   the context item when called with these arguments? Read from the
   derived table: an :equivalent row at this arity whose target spells
   a `.' or `/' (fn:name() is fn:name(.); fn:key(x, x) is fn:key(x, x, /)),
   or the two focus functions with their own sections, last and
   position, at arity 0. XSLT 3.0 §19.8.8.14 and XSLT 3.0 §19.8.8.15 ask this
   of partial applications and named function references."
  (or (and (zerop arity) (string= prefix "fn")
           (member local '("last" "position") :test #'string=))
      (some (lambda (r)
              (and (eq (first r) :equivalent) (eql (fourth r) arity)
                   (some (lambda (tg) (member tg '("." "/") :test #'string=)) (fifth r))))
            (stream-usage-rows prefix local))))

(defun %usage-prefix (head)
  "The XSLT 3.0 §19.8.9 prefix a call head resolves to — fn, math, map or
   array — or NIL for a user or extension function. A bare string
   head is the fn namespace (XPath's default function namespace)."
  (cond ((stringp head) "fn")
        ((%qfunc-head-p head)
         (let ((p (%conventional-function-prefix (second head))))
           (and (member p '("fn" "math" "map" "array") :test #'equal) p)))
        (t nil)))

(defun stream-usage-rows (prefix local)
  "Every row for PREFIX:LOCAL, in document order: spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions”'s
   (*DERIVED-STREAM-USAGES-40*) under the 4.0 version, XSLT 3.0 §19.8.9's
   otherwise. XSLT 4.0 moved its streamability rules into that document,
   so a 4.0 function — fn:distinct-ordered-nodes — had no row in the 3.0
   table and was assessed with navigation (X41a, 2026-10-17)."
  (remove-if-not (lambda (r) (and (string= (second r) prefix) (string= (third r) local)))
                 (if (eq ck:*language-version* :4.0)
                     *derived-stream-usages-40*
                     *derived-stream-usages*)))

(defun %expand-equivalence (targets args)
  "XSLT 3.0 §19.8.9: `fn:name() – Equivalent to fn:name(.)'. TARGETS are the
   equivalence's argument spellings: \"x\" takes the next supplied
   argument (or an absent, grounded placeholder when none is left —
   `fn:error()' is spelled `fn:error(x, x, x, x, x, .)'), \".\" is the
   context item, \"/\" the root."
  (let ((remaining args))
    (mapcar (lambda (tg)
              (cond ((string= tg ".") '(:context-item))
                    ((string= tg "/") '(:path (:root :node)))
                    (t (or (pop remaining) '(:literal nil)))))
            targets)))

(defun %last-equivalent-usage (args)
  "The posture and sweep of $x[position()=last()] for $x the one argument —
   spec:xslt-streaming-40#streamability-fn-foot “Streamability of the foot Function” (fn:foot) and spec:xslt-streaming-40#streamability-fn-trunk “Streamability of the trunk Function” (fn:trunk), which
   define theirs as that expression's and refer to spec:xslt-streaming-40#streamability-fn-last “Streamability of the last Function”, the last()
   rule: from a striding, crawling or roaming $x the predicate's last()
   needs look-ahead, so the call is roaming and free-ranging; from a
   grounded or climbing $x it is $x's own (X41a, 2026-10-17)."
  (multiple-value-bind (posture sweep rest) (general-rules-over args '(:transmission))
    (if (member posture '(:striding :crawling :roaming))
        (values :roaming :free-ranging nil)
        (values posture sweep rest))))

(defparameter +special-usage-handlers+
  (list
   ;; XSLT 3.0 §19.8.9.14: from a striding, crawling or roaming context
   ;; last() needs look-ahead; grounded or climbing, it is harmless
   (cons "streamability-fn-last"
         (lambda (args) (declare (ignore args))
           (if (member *stream-context-posture* '(:striding :crawling :roaming))
               (values :roaming :free-ranging nil)
               (values :grounded :motionless nil))))
   ;; XSLT 3.0 §19.8.9.18: root(X) is X when X is striding with static type
   ;; U{document-node()}, else head((X)/ancestor-or-self::node())
   (cons "streamability-fn-root"
         (lambda (args)
           (multiple-value-bind (xp xs xu) (stream-type-of (or (first args) '(:context-item)))
             (if (and (eq xp :striding) (%doc-only-p xu))
                 (values xp xs xu)
                 (with-stream-context (xp xu)
                   (multiple-value-bind (p s u) (stream-type-of-axis-step :ancestor-or-self :node nil)
                     (values (if (eq p :crawling) :striding p) (sweep-max xs s) u)))))))
   ;; XSLT 3.0 §19.8.9.16: no operands, so grounded and motionless
   (cons "streamability-fn-position"
         (lambda (args) (declare (ignore args)) (values :grounded :motionless nil)))
   ;; XSLT 3.0 §19.8.9.5–7: grounded and motionless
   (cons "streamability-fn-current-grouping-key"
         (lambda (args) (declare (ignore args)) (values :grounded :motionless nil)))
   (cons "streamability-fn-current-merge-group"
         (lambda (args) (declare (ignore args)) (values :grounded :motionless nil)))
   (cons "streamability-fn-current-merge-key"
         (lambda (args) (declare (ignore args)) (values :grounded :motionless nil)))
   ;; XSLT 3.0 §19.8.9.2: a motionless argument makes the call grounded
   ;; and motionless; anything else, roaming and free-ranging
   (cons "streamability-fn-accumulator-before"
         (lambda (args)
           (multiple-value-bind (p s) (stream-type-of (first args))
             (declare (ignore p))
             (if (eq s :motionless) (values :grounded :motionless nil) (values :roaming :free-ranging nil)))))
   ;; XSLT 3.0 §19.8.9.1 @reads-enclosing-constructor reads the ENCLOSING sequence constructor's
   ;; preceding siblings — an XSLT-level fact this pass does not hold
   (cons "streamability-fn-accumulator-after"
         (lambda (args)
           ;; XSLT 3.0 §19.8.9.1 @nine-rules-in-order, its nine rules in order; the XSLT layer
           ;; binds where the call stands (*STREAM-ACCUMULATOR-AFTER-
           ;; CONTEXT*) and whether a consuming sibling precedes it
           ;; (*STREAM-PRECEDING-CONSUMING*). Grounded in every case.
           (multiple-value-bind (np ns) (stream-type-of (first args))
             (declare (ignore np))
             (values :grounded
                     (cond ((not (eq ns :motionless)) :free-ranging)
                           ((eq *stream-context-posture* :grounded) :motionless)
                           ((not (u-has-children-p *stream-context-type*)) :motionless)
                           ((eq *stream-accumulator-after-context* :start) :free-ranging)
                           ((eq *stream-accumulator-after-context* :end) :motionless)
                           ((not (eq *stream-accumulator-after-context* :body)) :free-ranging)
                           ((not *stream-preceding-consuming*) :consuming)
                           (t :motionless))
                     nil))))
   ;; XSLT 3.0 §19.8.9.3: grounded context → grounded/motionless; under a
   ;; higher-order operand (a predicate is one) → climbing/motionless;
   ;; otherwise the context posture, motionless. The pattern case is
   ;; XSLT-level and not here.
   (cons "streamability-fn-current"
         (lambda (args) (declare (ignore args))
           (cond (*stream-in-pattern* (values :climbing :motionless *stream-context-type*))
                 ((eq *stream-context-posture* :grounded) (values :grounded :motionless nil))
                 ;; a higher-order operand between the call and E's root
                 ;; — not the instruction's own higher-order body outside E
                 ((not (eq *stream-under-higher-order* *stream-expression-root*))
                  (values :climbing :motionless *stream-context-type*))
                 (t (values *stream-context-posture* :motionless *stream-context-type*)))))
   ;; XSLT 3.0 §19.8.9.4 @needs-the-containing-group needs the containing xsl:for-each-group
   ;; XSLT 3.0 §19.8.9.4 @group-select-usage: the containing xsl:for-each-group's select, when
   ;; no higher-order operand lies between (the token) and the focus is
   ;; still its body's (the binding survives only there); else roaming
   (cons "streamability-fn-current-group"
         (lambda (args) (declare (ignore args))
           (let ((f *stream-current-group*))
             (cond ((null f) (values :roaming :free-ranging nil))
                   ;; a grounded population: its groups are grounded
                   ;; nodes, and reading them again consumes nothing —
                   ;; the select's own sweep is not paid twice (XSLT30TS
                   ;; si-fork-102, si-group-029/034/050: `x/copy-of()')
                   ((eq (first f) :grounded) (values :grounded :motionless nil))
                   ((eq (fourth f) *stream-under-higher-order*)
                    (values (first f) (second f) (third f)))
                   (t (values :roaming :free-ranging nil))))))
   ;; XSLT 3.0 §19.8.9.9: the sequence is processed in reverse — navigation
   (cons "streamability-fn-fold-right"
         (lambda (args) (general-rules-over args '(:navigation :absorption :inspection))))
   ;; XSLT 3.0 §19.8.9.12: two arguments, both absorption
   (cons "streamability-fn-function-lookup"
         (lambda (args) (general-rules-over args '(:absorption :absorption))))
   ;; XSLT 3.0 §19.8.9.13: look-ahead — navigation
   (cons "streamability-fn-innermost"
         (lambda (args) (general-rules-over args '(:navigation))))
   ;; XSLT 3.0 §19.8.9.15: transmission, and a crawling argument becomes striding
   (cons "streamability-fn-outermost"
         (lambda (args) (general-rules-over args '(:transmission) :singleton-result t)))
   ;; XSLT 3.0 §19.8.9.17: reordering — navigation
   (cons "streamability-fn-reverse"
         (lambda (args) (general-rules-over args '(:navigation))))
   ;; --- spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions”'s sections new in 4.0 (X41a, 2026-10-17) ---
   ;; spec:xslt-streaming-40#streamability-fn-current-merge-key-array “Streamability of the current-merge-key-array Function”: `A call to the current-merge-key-array function is grounded
   ;; and motionless.'
   (cons "streamability-fn-current-merge-key-array"
         (lambda (args) (declare (ignore args)) (values :grounded :motionless nil)))
   ;; spec:xslt-streaming-40#streamability-fn-distinct-ordered-nodes “Streamability of the distinct-ordered-nodes Function”: `The posture and sweep of a call to the distinct-ordered-nodes
   ;; function are the same as the posture and sweep of the first argument'
   ;; — the general rules with the argument at transmission, which pass its
   ;; posture and sweep through
   (cons "streamability-fn-distinct-ordered-nodes"
         (lambda (args) (general-rules-over args '(:transmission))))
   ;; spec:xslt-streaming-40#streamability-fn-foot “Streamability of the foot Function”, spec:xslt-streaming-40#streamability-fn-trunk “Streamability of the trunk Function”: foot($x) and trunk($x) are `the same as the
   ;; posture and sweep of the equivalent expression $x[position()=last()]'
   ;; ($x[position()!=last()]) — `See 12.9.17 Streamability of the last
   ;; Function': last() needs look-ahead from a striding, crawling or roaming
   ;; operand, and is harmless from a grounded or climbing one
   ;; (by name, so a redefinition of the rule takes effect here)
   (cons "streamability-fn-foot" (lambda (args) (%last-equivalent-usage args)))
   (cons "streamability-fn-trunk" (lambda (args) (%last-equivalent-usage args))))
  "XSLT 3.0 §19.8.9.N: the functions whose row in the derived table
   says `See …' rather than giving a proforma, keyed by the section id
   the row carries. Held TOTAL over the table at load (the assertion
   after %APPLY-USAGE-ROW). Defined BEFORE its reader so the compile
   is clean: the first placement after it drew an undefined-variable
   WARNING, which cold-compile-guard refuses.")

(defun %partial-application (prefix local args n)
  "XSLT 3.0 §19.8.8.14 for a call with `?' placeholders: a focus-dependent
   function from a non-grounded context is roaming and free-ranging;
   otherwise the general rules over the SUPPLIED arguments, each with
   the type-determined usage of its declared F&O type, placeholders
   excluded. Split out of %APPLY-USAGE-ROW when that crossed the
   complexity band (cc 23, measured 2026-09-07)."
  (if (and (%focus-dependent-p prefix local n)
           (not (eq *stream-context-posture* :grounded)))
      (values :roaming :free-ranging nil)
      (let ((supplied '()) (usages '()))
        (loop for a in args for position from 1
              unless (%placeholder-p a)
                do (push a supplied)
                   (push (type-determined-usage
                          (let ((declared (ignore-errors
                                           (fn-declared-arg-type-string prefix local n position))))
                            (and declared (ignore-errors (fn-seq-type-ir declared)))))
                         usages))
        (general-rules-over (nreverse supplied) (or (nreverse usages) '(:navigation))))))

(defparameter +xslt-40-declared-defaults+
  '(("copy-of" ".")                     ; spec:xslt-40#func-copy-of: `$input as item()* := .'
    ("snapshot" ".")                    ; spec:xslt-40#func-snapshot: `$input as item()* := .'
    ("key" nil nil "/")                 ; spec:xslt-40#func-key: the third, `… := /'
    ("map-for-key" nil "/")             ; spec:xslt-40#func-map-for-key: the second, `… := /'
    ("unparsed-entity-uri" nil ".")     ; spec:xslt-40#func-unparsed-entity-uri: the second, `… := .'
    ("unparsed-entity-public-id" nil ".")
    ("apply-templates" nil "{}")
    ("current-merge-group" "()")
    ("document" nil "map{}")
    ("function-available" nil "()"))
  "The default values XSLT 4.0 declares for its own fn-namespace functions'
   optional parameters, which no F&O 4.0 table carries: (LOCAL DEFAULT-1
   DEFAULT-2 …), each DEFAULT the `:= …' text of that parameter in the
   function's signature (NIL for a required one), read from the draft's
   signatures (specs/xslt-40.xml, `<code class=\"assign\">'; internal record of 2026-12-11).
   %STREAM-40-DEFAULTED-ARGS reads these after F&O 4.0's own
   (FN-40-SIGNATURE-PARAMETERS).")

(defun %stream-40-default-text (prefix local position n)
  "The default value text F&O 4.0 or XSLT 4.0 declares for parameter
   POSITION (1-based) of PREFIX:LOCAL called with N arguments, or NIL when
   that parameter is required or no signature says."
  (let ((fo (ignore-errors (fn-40-signature-parameters prefix local n))))
    (if fo
        (let ((d (cdr (nth (1- position) fo))))
          (and (stringp d) d))
        (and (string= prefix "fn")
             (nth position (assoc local +xslt-40-declared-defaults+ :test #'string=))))))

(defun %stream-40-defaulted-args (prefix local args arity)
  "ARGS with the omitted parameters up to ARITY filled in from their
   declared defaults, parsed, or NIL when any of them has none.
   spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions”: `For functions that default one of their
   arguments (typically to the context item), the relevant entry shows the
   equivalence, and the posture and sweep can in these cases be computed by
   filling in the default value for the relevant argument.' The 4.0 list
   names each function once, at its greatest arity, and shows no
   equivalence — `fn:data(A)', not XSLT 3.0's `fn:data() – Equivalent to
   fn:data(.)' — so the defaults are read from the signatures, which state
   them (`$input as item()* := .'). Until internal record of 2026-12-11 a call that omitted
   them, `data()', `path()', `copy-of()', took the longer proforma over no
   arguments at all: grounded and motionless, and the context item it
   reads was never assessed (sf-current-904/905, su-absorbing-912,
   si-copy-200, si-iterate-036 under XSLT 4.0's rules)."
  (let ((n (length args)))
    ;; the 3.0 list spells every equivalence out (an :EQUIVALENT row)
    (unless (eq ck:*language-version* :4.0)
      (return-from %stream-40-defaulted-args nil))
    (loop for position from (1+ n) to arity
          for text = (%stream-40-default-text prefix local position n)
          unless text do (return-from %stream-40-defaulted-args nil)
          collect (cond ((string= text ".") '(:context-item))
                        ((string= text "/") '(:path (:root :node)))
                        (t (or (ignore-errors (parse:parse-xpath text))
                               (return-from %stream-40-defaulted-args nil))))
            into filled
          finally (return (append args filled)))))

(defun %apply-usage-row (prefix local args head depth)
  "Resolve PREFIX:LOCAL at this arity through the derived rows, in
   this order: an exact-arity :proforma; an exact-arity :equivalent,
   expanded and re-entered (DEPTH bounds the chain); a :special row,
   by section id; the longest shorter :proforma with its last usage
   repeating (`fn:concat(A, A, A)' at any arity); a 4.0 call omitting
   defaulted arguments, filled in (%STREAM-40-DEFAULTED-ARGS) and
   re-entered, else the shortest longer proforma; a function with no
   row at all, by navigation with a decline; a listed function at an
   unlisted arity, declined."
  (let* ((rows (stream-usage-rows prefix local))
         (n (length args))
         (exact (find-if (lambda (r) (and (eq (first r) :proforma) (eql (fourth r) n))) rows))
         (equiv (find-if (lambda (r) (and (eq (first r) :equivalent) (eql (fourth r) n))) rows))
         (special (find-if (lambda (r) (eq (first r) :special)) rows))
         (shorter (remove-if-not (lambda (r) (and (eq (first r) :proforma) (< (fourth r) n))) rows))
         (varargs (and shorter (reduce (lambda (a b) (if (> (fourth a) (fourth b)) a b)) shorter)))
         ;; `fn:concat(A, A, A)' is the proforma for TWO arguments as
         ;; much as for four: below every proforma, the shortest longer
         ;; one applies positionally (2026-09-07, xslt-streamability —
         ;; concat(@a, 'x') declined, and with it every template that
         ;; wrote it).
         (longer (remove-if-not (lambda (r) (and (eq (first r) :proforma) (> (fourth r) n))) rows))
         (shortest-longer (and longer (reduce (lambda (a b) (if (< (fourth a) (fourth b)) a b)) longer))))
    (cond
      ((> depth 2) (%decline head "XSLT 3.0 §19.8.9 equivalence chain does not terminate"))
      ;; XSLT 3.0 §19.8.8.14: a partial application — supplied arguments by the
      ;; type-determined usage of their declared types, placeholders
      ;; excluded; a focus-dependent function from a streamed context
      ;; is roaming
      ((some #'%placeholder-p args) (%partial-application prefix local args n))
      (exact (general-rules-over args (%refine-usages local args (fifth exact))
                                 :singleton-result (member local +singleton-result-functions+ :test #'string=)))
      (equiv (%apply-usage-row prefix local (%expand-equivalence (fifth equiv) args) head (1+ depth)))
      ;; (XSLT Streaming 4.0's array:foot / array:trunk carry no section —
      ;; `– See' with no link, a declared source defect — and so find no
      ;; handler below: declined, X41a)
      (special
       (let ((handler (cdr (assoc (fifth special) +special-usage-handlers+ :test #'string=))))
         (if handler
             (funcall handler args)
             (%decline head (format nil "XSLT 3.0 §19.8.9 special rules in ~A have no handler" (fifth special))))))
      (varargs (general-rules-over args (fifth varargs)))
      ;; a 4.0 call that omits defaulted arguments: filled in and re-entered
      ;; (%STREAM-40-DEFAULTED-ARGS, internal record of 2026-12-11); else positionally
      (shortest-longer
       (let ((defaulted (%stream-40-defaulted-args prefix local args (fourth shortest-longer))))
         (if defaulted
             (%apply-usage-row prefix local defaulted head (1+ depth))
             (general-rules-over args (fifth shortest-longer)))))
      ((null rows)
       (push (cons head "not listed in XSLT 3.0 §19.8.9: navigation assumed") *stream-type-declines*)
       (general-rules-over args '(:navigation)))
      (t (%decline head (format nil "XSLT 3.0 §19.8.9 lists ~A:~A at no arity ~D" prefix local n))))))

(defun check-special-usage-handlers-total ()
  "TOTALITY over the derived table, the same discipline as the rule
   tables: a \"See …\" row whose section has no handler would fall to a
   decline that reads like caution. A regenerated table naming a new
   special section refuses to load until it is handled. Run at load, below;
   a function so that what it checks has a name (it was an anonymous
   eval-when until 2026-10-02, citation-repair named-site)."
  (let ((missing (remove-if (lambda (id) (assoc id +special-usage-handlers+ :test #'string=))
                            (remove-duplicates
                             ;; both tables (X41a); a 4.0 row with NO section is
                             ;; a declared source defect (tools/stream-usages.xsl),
                             ;; declined at use rather than handled
                             (loop for r in (append *derived-stream-usages* *derived-stream-usages-40*)
                                   when (and (eq (first r) :special) (fifth r)) collect (fifth r))
                             :test #'string=))))
    (when missing
      (error "stream-type.lisp: XSLT 3.0 §19.8.9 special-rule section(s) with no handler: ~{~A~^ ~}"
             missing))))

(eval-when (:load-toplevel :execute)
  (check-special-usage-handlers-total))

;;; ---------------------------------------------------------------
;;; The rule table — total over +XPATH-IR-HEADS+
;;; ---------------------------------------------------------------

(defun %proforma (usage)
  "A category default: every operand with the same usage."
  (lambda (ir) (general-rules-over (rest ir) (list usage))))

(defun %stream-type-of-stamp (ir)
  "A compile stamp is transparent — except that an :in-scope-namespaces
   stamp carries the static namespace bindings the XSLT compiler saw,
   which a call on a prefixed stylesheet function needs to be resolved
   (XSLT 3.0 §19.8.5, through *STREAM-USER-FUNCTION-RULE*)."
  (if (eq (first ir) :in-scope-namespaces)
      (let ((nav:*static-namespace-bindings*
              (append (second ir) nav:*static-namespace-bindings*)))
        (stream-type-of (car (last ir))))
      (stream-type-of (car (last ir)))))

(defparameter +stream-type-category-rules+
  `((:arithmetic         . ,(%proforma :absorption))    ; A + A
    (:general-comparison . ,(%proforma :absorption))    ; A = A
    (:value-comparison   . ,(%proforma :absorption))    ; A eq A
    (:node-comparison    . ,(%proforma :inspection))    ; I is I
    (:logical            . ,(%proforma :inspection))    ; I and I
    (:sequence-op        . ,(%proforma :absorption))    ; A to A; set ops override
    (:type               . ,(%proforma :absorption))    ; A cast as T; instance-of/treat override
    (:operator           . ,(%proforma :absorption))    ; A || A; simple-map overrides
    (:constructor        . ,(%proforma :navigation))    ; [N, N]; map constructors decline below
    (:hof                . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    (:primary            . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    (:binding            . ,(lambda (ir) (%decline (first ir) "binding form without a XSLT 3.0 §19 rule")))
    (:control            . ,(lambda (ir) (%decline (first ir) "control form without a XSLT 3.0 §19 rule")))
    (:path               . ,(lambda (ir) (%decline (first ir) "path form without a XSLT 3.0 §19 rule")))
    (:axis               . ,(lambda (ir) (stream-type-of-axis-step (first ir) (second ir) (cddr ir))))
    (:stamp              . ,#'%stream-type-of-stamp))
  "Per-category defaults: XSLT 3.0 §19.8.8's proformas for the categories that
   share one, transparency for compile stamps, the axis-step rule for
   every bare axis head.")

(defun %quantified (ir)
  "XSLT 3.0 §19.8.8.2: some|every $v in S satisfies C — S has usage
   navigation, C is a higher-order operand with usage inspection. Under
   *STREAM-EXTENSIONS* a streamed S binds $v to S's posture (motionless,
   S's type) for C and is absorbed itself, so `some $x in ITEM satisfies
   $x/@a = 1' is grounded and consuming rather than roaming — the
   section's note says implementations may; the XSLT30TS expects it."
  (let* ((bindings (second ir))
         (ins (mapcar (lambda (b) (%operand (third b) :navigation)) bindings)))
    (if (or (not *stream-extensions*)
            (every (lambda (o) (eq (operand-posture o) :grounded)) ins))
        (general-rules (append ins (list (%operand (third ir) :inspection :higher-order t))))
        (let ((*stream-variable-postures*
                (append (loop for b in bindings
                              for o in ins
                              collect (list (second b) (operand-posture o) :motionless
                                            (operand-type o) :any))
                        *stream-variable-postures*)))
          (general-rules
           (append (mapcar (lambda (o) (make-operand (operand-posture o) (operand-sweep o)
                                                     (operand-type o) :absorption))
                           ins)
                   (list (%operand (third ir) :inspection :higher-order t))))))))

(defparameter +stream-type-head-rules+
  `((:literal      . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    (:number       . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    ;; a QName literal (XPath 4.0) is a literal: grounded and motionless
    (:qname-literal . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    ;; XSLT 3.0 §19.8.8.12: grounded and motionless, unless bound to a
    ;; streaming parameter (XSLT 3.0 §19.8.5), whose category says what a
    ;; reference is — and a reference inside a higher-order operand is
    ;; not singular, so it is free-ranging (the notes under
    ;; XSLT 3.0 §19.8.4.18 / §19.8.4.22 / §19.8.4.19).
    (:variable     . ,(lambda (ir)
                        (let ((entry (assoc (second ir) *stream-variable-postures*)))
                          (cond ((null entry)
                                 ;; grounded, with the static type its `as'
                                 ;; declares — an atomic variable holds no node
                                 ;; that absorption could descend into
                                 (values :grounded :motionless
                                         (let ((ty (assoc (second ir) *stream-variable-types*)))
                                           (if ty (%declared-u-type (cdr ty)) +node-kinds+))))
                                ;; a quantified variable (:any) is bound per item and
                                ;; stands in a higher-order operand by construction
                                ((and (not (fifth entry))
                                      (or *stream-under-higher-order* *stream-repeated*))
                                 (values :roaming :free-ranging (fourth entry)))
                                (t (values (second entry) (third entry) (fourth entry)))))))
    ;; XSLT 3.0 §19.8.8.13
    (:context-item . ,(lambda (ir) (declare (ignore ir))
                        (values *stream-context-posture* :motionless *stream-context-type*)))
    ;; Expr [6]: T, T
    (:sequence     . ,(lambda (ir) (general-rules-over (rest ir) '(:transmission))))
    ;; XSLT 3.0 §19.8.8.3: if (I) then T else T, the branches a choice group
    (:if           . ,(lambda (ir)
                        (general-rules
                         (list (%operand (second ir) :inspection)
                               (%operand (third ir) :transmission :choice t)
                               (%operand (fourth ir) :transmission :choice t)))))
    ;; XSLT 3.0 §19.8.8.1: S has usage navigation and must be grounded; R is a
    ;; higher-order operand with usage transmission
    (:for          . ,(lambda (ir)
                        (let ((ins (mapcar (lambda (b) (%operand (third b) :navigation)) (second ir))))
                          (if (some (lambda (o) (not (eq (operand-posture o) :grounded))) ins)
                              (values :roaming :free-ranging nil)
                              (general-rules
                               (append ins (list (%operand (third ir) :transmission :higher-order t))))))))
    ;; LetExpr: let $var := N return T
    (:let          . ,(lambda (ir)
                        (general-rules
                         (append (mapcar (lambda (b) (%operand (third b) :navigation)) (second ir))
                                 (list (%operand (third ir) :transmission))))))
    ;; XSLT 3.0 §19.8.8.2: S navigation, C a higher-order operand with usage inspection
    (:some         . ,#'%quantified)
    (:every        . ,#'%quantified)
    ;; XSLT 3.0 §19.8.8.5 / XSLT 3.0 §19.8.8.6
    (:instance-of  . ,(lambda (ir)
                        (general-rules-over (list (second ir))
                                            (list (if (%document-with-element-test-p (third ir))
                                                      :absorption :inspection)))))
    ;; `E cast as T' / `E castable as T': the :type category's
    ;; proforma (A cast as T), with ONE operand — E, absorption. The
    ;; (:single-type …) is a type, not an expression; the proforma took it
    ;; for a second operand, which has no rule, so every cast or castable
    ;; in a streamed construct declined to roaming (si-assert-003's
    ;; `. castable as xs:decimal' refused its whole stylesheet, 2026-09-28).
    (:cast         . ,(lambda (ir) (general-rules-over (list (second ir)) '(:absorption))))
    (:castable     . ,(lambda (ir) (general-rules-over (list (second ir)) '(:absorption))))
    (:treat        . ,(lambda (ir)
                        (if (%document-with-element-test-p (third ir))
                            (values :roaming :free-ranging nil)
                            (general-rules-over (list (second ir)) '(:transmission)))))
    ;; The XSLT streaming inliner's function conversion of a node argument
    ;; or result, (:xslt-convert E SEQ-TYPE …) (an IR extension the XSLT
    ;; evaluator registers; internal record of 2026-12-03 H5): the value itself, checked, as
    ;; treat's — E transmitted
    (:xslt-convert . ,(lambda (ir)
                        (if (%document-with-element-test-p (third ir))
                            (values :roaming :free-ranging nil)
                            (general-rules-over (list (second ir)) '(:transmission)))))
    ;; XSLT 3.0 §19.8.8.4
    (:union        . ,(lambda (ir) (stream-type-of-set-op (second ir) (third ir))))
    (:intersect    . ,(lambda (ir) (stream-type-of-set-op (second ir) (third ir) :intersect)))
    ;; (:call NAME . ARGS), the head since 2026-09-17: STREAM-TYPE-OF-CALL
    ;; reads (NAME . ARGS), this form's cdr.
    (:call         . ,(lambda (ir) (stream-type-of-call (cdr ir))))
    ;; The `?` placeholder reads nothing: grounded, motionless.
    (:placeholder  . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    ;; A keyword argument `name := value' (XPath 4.0) has its value's
    ;; posture and sweep. The call around it reads its arguments'
    ;; declared usage BY POSITION, which a keyword's place in the list is
    ;; not; no streamable XSLT 3.0 expression can hold one.
    (:keyword-argument . ,(lambda (ir) (stream-type-of (third ir))))
    (:except       . ,(lambda (ir) (stream-type-of-set-op (second ir) (third ir) :except)))
    ;; XSLT 3.0 §19.8.8.7 / XSLT 3.0 §19.8.8.8 @axis-step-group / XSLT 3.0 §19.8.8.10
    (:simple-map   . ,(lambda (ir) (stream-type-of-simple-map (second ir) (third ir))))
    ;; `E1 -> E2' (XPath 4.0) binds the WHOLE of E1 as the context value:
    ;; XSLT 3.0 §19 has no rule for it, and none is invented — roaming and
    ;; free-ranging, the answer that claims nothing is streamable.
    (:pipeline     . ,(lambda (ir) (declare (ignore ir)) (values :roaming :free-ranging nil)))
    ;; `A but with B' (XPath 4.0) builds a record from two maps: XSLT 3.0
    ;; §19 has no rule for it, and none is invented (internal record of 2026-11-12 S2)
    (:but-with     . ,(lambda (ir) (declare (ignore ir)) (values :roaming :free-ranging nil)))
    ;; `E coerce as T' (XPath 4.0) converts a value by the coercion rules:
    ;; XSLT 3.0 §19 has no rule for it, and none is invented (internal record of 2026-11-16 S2)
    (:coerce       . ,(lambda (ir) (declare (ignore ir)) (values :roaming :free-ranging nil)))
    (:path         . ,(lambda (ir) (stream-type-of-path (rest ir))))
    (:filter       . ,(lambda (ir) (stream-type-of-filter (second ir) (cddr ir))))
    ;; `@x' — the manifest files it under :path as the abbreviated
    ;; attribute step, and XSLT 3.0 §19.8.8.8 @abbreviated-attribute-step reads it as attribute::x: an axis
    ;; step. Measured 2026-09-07: without this row the category default
    ;; declined it, and `@status', `(@a, @b)' and `if (X) then @name
    ;; else name' — three of the REC's own examples — came back roaming.
    (:attribute    . ,(lambda (ir) (stream-type-of-axis-step :attribute (second ir) (cddr ir))))
    ;; XSLT 3.0 §19.8.8.15 @no-streaming-parameters / XSLT 3.0 §19.8.8.16 — no streaming parameters, no focus-dependent refs assessed
    ;; XSLT 3.0 §19.8.8.15 @focus-dependent-reference: a focus-dependent function referenced from a
    ;; non-grounded context is roaming (name#0 would capture the streamed
    ;; context item); every other reference is grounded and motionless.
    (:named-fn-ref . ,(lambda (ir)
                        (let ((local (second ir)) (arity (third ir)))
                          (if (and (stringp local) (integerp arity)
                                   (%focus-dependent-p "fn" local arity)
                                   (not (eq *stream-context-posture* :grounded)))
                              (values :roaming :free-ranging nil)
                              (values :grounded :motionless nil)))))
    (:inline-fn    . ,(lambda (ir) (declare (ignore ir)) (values :grounded :motionless nil)))
    ;; XSLT 3.0 §19.8.8.17 @defers-to-xsl-map defers to xsl:map, which this arc does not classify
    ;; XSLT 3.0 §19.8.8.17 @as-map-over-entries: as xsl:map over xsl:map-entry children
    ;; (XSLT 3.0 §19.8.4.23 / §19.8.4.24) — each entry's key with usage
    ;; absorption and value with usage navigation; any entry roaming or
    ;; free-ranging makes the map so, else grounded and the widest sweep
    ;; A key-less 4.0 entry (:ENTRIES . EXPR) has no xsl:map-entry
    ;; equivalent, so XSLT 3.0 §19.8.4.23's `consists exclusively of
    ;; xsl:map-entry instructions' arm does not apply and the posture is the
    ;; contained sequence constructor's — not classified here: declined as
    ;; roaming and free-ranging.
    (:map-ctor     . ,(lambda (ir)
                        (if (some (lambda (e) (eq (car e) :entries)) (rest ir))
                            (values :roaming :free-ranging nil)
                            (let ((entries (mapcar (lambda (e)
                                                     (multiple-value-list
                                                      (general-rules
                                                       (list (%operand (car e) :absorption)
                                                             (%operand (cdr e) :navigation)))))
                                                   (rest ir))))
                              (if (some (lambda (r) (or (eq (first r) :roaming) (eq (second r) :free-ranging)))
                                        entries)
                                  (values :roaming :free-ranging nil)
                                  (values :grounded (apply #'sweep-max :motionless (mapcar #'second entries)) nil)))))))
  "Per-head rules citing their XSLT 3.0 §19 section; a head absent here uses
   its category's proforma.")

(defun %document-with-element-test-p (seq-type)
  "XSLT 3.0 §19.8.8.5: `document-node(element(X))' — a DocumentTest that contains
   an ElementTest or SchemaElementTest — is the one ItemType that
   cannot be matched without consuming the document."
  (let ((it (and (consp seq-type) (st-item-type seq-type))))
    (and (consp it) (eq (first it) :kind-test) (eq (second it) :document-node)
         (consp (third it)) (member (second (third it)) '(:element :schema-element)))))

(defparameter +stream-type-rules+
  (tk:make-rule-table :heads +xpath-ir-heads+
                      :head-rules +stream-type-head-rules+
                      :category-rules +stream-type-category-rules+))

(eval-when (:load-toplevel :execute)
  (tk:assert-rule-table-total +stream-type-rules+ "stream-type.lisp"))

(defun stream-type-of (ir)
  "The posture, sweep and static U-type of IR under the current
   context: (values POSTURE SWEEP U-TYPE). Coverage declines are
   pushed onto *STREAM-TYPE-DECLINES* and answer roaming/free-ranging."
  (cond
    ((not (consp ir)) (values :grounded :motionless nil))
    ((or (stringp (first ir)) (%qfunc-head-p (first ir))) (stream-type-of-call ir))
    ((keywordp (first ir))
     (let ((rule (tk:rule-for +stream-type-rules+ (first ir))))
       (if rule
           (funcall rule ir)
           (%decline (first ir) "no rule"))))
    (t (%decline (first ir) "unrecognised node"))))

(defun stream-type (xpath-string &key (context-posture :striding) (context-type +node-kinds+) namespaces)
  "Parse XPATH-STRING and answer its streamability: (values POSTURE
   SWEEP U-TYPE DECLINES). The W3C sets' setting is the default:
   striding context, any node."
  (let ((nav:*static-namespace-bindings* (or namespaces nav:*static-namespace-bindings*))
        (*stream-type-declines* nil))
    (multiple-value-bind (p s u)
        (with-stream-context (context-posture context-type)
          (stream-type-of (parse:parse-xpath xpath-string)))
      (values p s u (reverse *stream-type-declines*)))))

(defun guaranteed-streamable-p (posture sweep)
  "XSLT 3.0 §19.6: roaming or free-ranging, or both, means not streamable."
  (not (or (eq posture :roaming) (eq sweep :free-ranging))))
