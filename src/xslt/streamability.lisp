;;;; streamability.lisp — XSLT 3.0 §19 at the XSLT level.
;;;;
;;;; The expression half of the analysis — posture × sweep over the
;;;; XPath IR, the general rules of XSLT 3.0 §19.8.1, the built-in usage
;;;; table — lives in src/eval/stream-type.lisp and is exact on the
;;;; W3C sets. This file is the other half: what XSLT 3.0 §19.8.3 says
;;;; of a sequence constructor, §19.8.4 of each instruction, §19.8.5 of
;;;; a stylesheet function, §19.8.6 of an attribute set, §19.8.7 of a
;;;; value template and §19.8.10 of a pattern — and then §19.10's
;;;; GUARANTEE: a construct that is declared-streamable (a template
;;;; rule in a streamable mode, an xsl:source-document, xsl:function,
;;;; xsl:attribute-set or xsl:accumulator saying so) must be
;;;; guaranteed-streamable, or the package is refused with XTSE3430.
;;;;
;;;; Every rule below cites its section; the instruction rules are one
;;;; table keyed by IR head, held total over the executor's heads at
;;;; load time, the way stream-type.lisp holds its own table total over
;;;; the XPath manifest. Assessing an expression is STREAM-TYPE-OF under
;;;; the context this layer sets (XSLT 3.0 §19.5: striding under a
;;;; streamable mode, a streamable xsl:source-document, a pattern or a
;;;; streamable attribute set; roaming under any other declaration; the
;;;; controlling operand's posture inside an instruction).
;;;;
;;;; This processor does not stream: the analysis exists so that the
;;;; stylesheets a streaming processor would refuse are refused here
;;;; with the same code, and no other — the ~2,100 declared-streamable
;;;; value cases of the XSLT 3.0 test suite are the false-positive
;;;; guard. Narrative: xslt-streamability-2026-09.

(in-package #:cl-xml-vocabularies/xslt)

;;; ---------------------------------------------------------------
;;; The analysis context
;;; ---------------------------------------------------------------

(defvar *sa-state* nil
  "The COMPILE-STATE under analysis: modes, named templates, functions
   and attribute sets are read from it.")

(defvar *sa-in-fork* nil
  "T while the immediate children of an xsl:fork are assessed —
   XSLT 3.0 §19.8.4.19 permits group-by and xsl:sort there.")

(defvar *sa-iterate-params* nil
  "Inside an xsl:iterate body: an alist of its parameters' names to
   declared types, for xsl:next-iteration (XSLT 3.0 §19.8.4.28).")

(defvar *sa-enclosing-group-posture* nil
  "The posture of the nearest enclosing xsl:for-each-group's select,
   or NIL outside any — read by xsl:source-document's first rule
   (XSLT 3.0 §19.8.4.37), which bites only when that population is
   streamed: over a grounded one current-group is grounded (XSLT30TS
   si-group-051).")

(defvar *sa-construct* nil
  "The declared-streamable construct under check, named for the
   XTSE3430 message.")

(defvar *sa-phase* nil
  ":START or :END while an xsl:accumulator-rule of that phase is
   assessed (XSLT 3.0 §19.8.9.1 rules 4 and 5).")

(defvar *sa-outside* nil
  "T while an expression or body that is NOT part of a sequence
   constructor is assessed — an xsl:sort key, an xsl:param default —
   which XSLT 3.0 §19.8.9.1's rule 6 makes accumulator-after
   free-ranging there.")

(defvar *sa-depth* 0
  "Nesting depth of SA-INSTRUCTION, for *SA-TRACE*'s indentation.")

(defvar *sa-trace* nil
  "A stream, or NIL: when bound, every instruction's verdict is written
   to it as it is reached, in its real context — the instrument for a
   refusal one cannot read off the message (tools and the narrative's
   diagnostics use it; the compiler never binds it).")

(defmacro with-sa-context ((posture type) &body body)
  `(xeval::with-stream-context (,posture ,type) ,@body))

(defmacro with-sa-outside (&body body)
  "Assess BODY as something that is not part of a sequence constructor
   (XSLT 3.0 §19.8.9.1's note 6: xsl:sort, xsl:param)."
  `(let ((*sa-outside* t)
         (xeval::*stream-accumulator-after-context* nil))
     ,@body))

(defun sa-refuse (fmt &rest args)
  "XSLT 3.0 §19.10 — XTSE3430."
  (xslt-compile-error
   "XTSE3430 — ~@[~a ~]is declared streamable but is not guaranteed-streamable: ~?"
   *sa-construct* fmt args))

;;; ---------------------------------------------------------------
;;; Operands: expressions, value templates, bodies, sources
;;; ---------------------------------------------------------------

(defun sa-op (expr usage &key higher-order choice
                             (posture xeval::*stream-context-posture*)
                             (type xeval::*stream-context-type*))
  "EXPR (XPath IR) as an operand with USAGE, assessed under POSTURE and
   TYPE. NIL for an absent expression — no operand. EXPR is an
   instruction's outermost XPath expression, which XSLT 3.0 §19.8.9.3's
   current() reads (*STREAM-EXPRESSION-ROOT*)."
  (and expr
       (let ((xeval::*stream-expression-root* xeval::*stream-under-higher-order*))
         (xeval::%operand expr usage :higher-order higher-order :choice choice
                                     :posture posture :type type))))

(defun sa-operand (posture sweep type usage &key higher-order choice)
  (xeval::make-operand posture sweep type usage
                       :higher-order higher-order :choice choice))

(defun %sa-flatten (x)
  (cond ((null x) nil)
        ((consp x) (append (%sa-flatten (car x)) (%sa-flatten (cdr x))))
        (t (list x))))

(defun sa-gr (&rest operands)
  "XSLT 3.0 §19.8.1 over OPERANDS — nested lists flattened, absent
   operands dropped: (values POSTURE SWEEP U-TYPE)."
  (xeval::general-rules (remove nil (%sa-flatten operands))))

(defun sa-avt-p (x)
  (and (consp x) (member (car x) '(:avt :tvt))))

(defun sa-avt-operands (avt &optional (usage :absorption))
  "XSLT 3.0 §19.8.7: the expressions within the curly brackets of a
   value template, usage absorption; none for a literal."
  (when (sa-avt-p avt)
    (loop for seg in (cdr avt)
          when (and (consp seg) (eq (car seg) :expr))
            collect (sa-op (second seg) usage))))

(defun sa-error-code-operands (code)
  "The operands of an xsl:message's or xsl:assert's error-code, as
   MESSAGE-ERROR-CODE-SPEC leaves it: a computed one's value template's; none
   for NIL or a QName."
  (sa-avt-operands (and (consp code) (eq (car code) :dynamic) (second code))))

(defun sa-avt-sweep (avt)
  (multiple-value-bind (p s) (sa-gr (sa-avt-operands avt))
    (declare (ignore p))
    s))

(defun %sa-avts-in (x)
  "Every (:avt …) form inside X, at any depth (xsl:sort's deferred
   attributes carry theirs in a descriptor)."
  (cond ((sa-avt-p x) (list x))
        ((consp x) (loop for tail on x while (consp tail)
                         append (%sa-avts-in (car tail))))
        (t nil)))

(defun sa-body (ops &key (posture xeval::*stream-context-posture*)
                         (type xeval::*stream-context-type*)
                         higher-order new-focus group-select)
  "XSLT 3.0 §19.8.3: a sequence constructor under the general rules —
   its instructions and literal result elements with usage
   transmission, its text value templates with usage absorption.
   HIGHER-ORDER marks the body as a higher-order operand of the
   instruction that evaluates it more than once, which is what makes a
   streaming-parameter reference inside it non-singular. NEW-FOCUS says
   the instruction sets the body's focus (XSLT 3.0 §19.8.9.4's third
   condition no longer holds for an outer xsl:for-each-group);
   GROUP-SELECT, (POSTURE SWEEP U-TYPE) of an xsl:for-each-group's
   select, makes this body the one current-group answers from. The
   operands are assessed in order so that XSLT 3.0 §19.8.9.1's rule 8
   can see whether a consuming sibling precedes a call."
  (with-sa-context (posture type)
    (let* ((token (if higher-order
                      (cons :higher-order xeval::*stream-under-higher-order*)
                      xeval::*stream-under-higher-order*))
           (xeval::*stream-under-higher-order* token)
           (xeval::*stream-current-group*
             (cond (group-select (append group-select (list token)))
                   ;; a new focus loses the enclosing group — unless its
                   ;; population is grounded, where current-group stays
                   ;; grounded whatever the focus (si-group-051)
                   (new-focus (xeval::%carried-group))
                   (t xeval::*stream-current-group*)))
           (xeval::*stream-accumulator-after-context*
             (cond (*sa-outside* nil) (*sa-phase* *sa-phase*) (t :body)))
           (xeval::*stream-preceding-consuming* xeval::*stream-preceding-consuming*)
           (xeval::*stream-variable-types* xeval::*stream-variable-types*)
           (xeval::*stream-declared-variable-types* xeval::*stream-declared-variable-types*))
      (sa-gr (loop for op in ops
                   collect (let ((operands (sa-body-operands op)))
                             (when (some (lambda (o)
                                           (and o (eq (xeval::operand-sweep o) :consuming)))
                                         (%sa-flatten operands))
                               (setf xeval::*stream-preceding-consuming* t))
                             ;; a typed xsl:variable is in scope for its
                             ;; following siblings (XSLT 3.0 §19.8.8.11)
                             (when (and (consp op) (eq (car op) :variable) (fourth op))
                               (let ((ty (sa-seq-type (fourth op))))
                                 (when ty
                                   (push (cons (second op) ty) xeval::*stream-variable-types*))))
                             ;; and its declared type, item()* with no `as',
                             ;; for the static type (XSLT 3.0 §19.1)
                             (when (and (consp op) (eq (car op) :variable))
                               (setf xeval::*stream-declared-variable-types*
                                     (append (sa-declared-types (list (cons (second op) (fourth op))))
                                             xeval::*stream-declared-variable-types*)))
                             operands))))))

(defun sa-body-operands (op)
  (cond ((or (null op) (stringp op) (not (consp op))) nil)
        ((eq (car op) :tvt) (sa-avt-operands op))
        (t (sa-instruction-operand op :transmission))))

(defun sa-instruction-operand (op usage &key choice higher-order)
  (multiple-value-bind (p s u) (sa-instruction op)
    (sa-operand p s u usage :choice choice :higher-order higher-order)))

(defun sa-body-operand (ops usage &key higher-order choice new-focus group-select
                                      (posture xeval::*stream-context-posture*)
                                      (type xeval::*stream-context-type*))
  (multiple-value-bind (p s u)
      (sa-body ops :posture posture :type type :higher-order higher-order
                   :new-focus new-focus :group-select group-select)
    (sa-operand p s u usage :higher-order higher-order :choice choice)))

(defun sa-source-operand (source usage &rest keys)
  "A binding source as the compiler spells one — (:xpath ir), (:rtf
   body), (:body . ops) — or bare XPath IR; NIL when absent."
  (cond ((null source) nil)
        ((not (consp source)) nil)
        ((eq (car source) :xpath) (apply #'sa-op (second source) usage keys))
        ((eq (car source) :rtf) (apply #'sa-body-operand (second source) usage keys))
        ((eq (car source) :body) (apply #'sa-body-operand (cdr source) usage keys))
        (t (apply #'sa-op source usage keys))))

(defun sa-grounded-motionless-p (operand)
  (or (null operand)
      (and (eq (xeval::operand-posture operand) :grounded)
           (eq (xeval::operand-sweep operand) :motionless))))

;;; ---------------------------------------------------------------
;;; Declared types
;;; ---------------------------------------------------------------

(defun sa-seq-type (as-string)
  "AS-STRING (an `as' attribute, canonicalised — or the declaration's
   AS-PLAN, which a run-time door may hold in its place since internal record of 2026-12-16) as
   the engine's sequence-type IR, or NIL when absent or unparsed. A plan's
   reading is made from its own parse, not by parsing its text again."
  (cond ((typep as-string 'as-plan)
         (ignore-errors (xeval::fn-seq-type-ir (as-plan-text as-string)
                                               (as-plan-sequence-type as-string))))
        ((and (stringp as-string) (plusp (length as-string)))
         (ignore-errors (xeval::fn-seq-type-ir as-string)))))

(defun sa-type-usage (as-string)
  "XSLT 3.0 §19.8.4's type-determined usage of a declared type; an
   absent type is item()*, navigation."
  (xeval::type-determined-usage (sa-seq-type as-string)))

(defun sa-type-u (seq-type)
  "The U-type a declared sequence type corresponds to (XSLT 3.0 §19.1):
   its node kinds; NIL — no streamed node — for atomic, function, map
   and array types."
  (xeval::%declared-u-type seq-type))

(defun sa-type-plural-p (seq-type)
  "Does the declared type permit more than one node?"
  (and (member (xeval::st-occ seq-type) '(:* :+)) t))

(defun sa-type-adjusted (posture sweep type as-string)
  "XSLT 3.0 §19.8.1's @type-adjusted type-adjusted posture and sweep of a construct
   with respect to a required type: the general rules over the construct
   as the single operand with the type-determined usage — except that a
   node type's NAVIGATION reads as TRANSMISSION here. The adjustment
   models the function conversion rules applied to a RESULT (§19.8.1's @applied-to-a-result
   note: `the result of a function or template'), and converting a node
   result is passing it on; read as navigation, every striding body
   would be roaming and no shallow-descent or filter function could
   ever be guaranteed-streamable, where XSLT 3.0 §19.8.5.5's own example
   is. Measured 2026-09-07: the XSLT30TS su-shallow-descent and
   su-ascent sets (an undeclared `as' returning ancestors, 005/006) are
   written to the transmission reading."
  (let ((usage (sa-type-usage as-string)))
    (sa-gr (sa-operand posture sweep type
                       (if (eq usage :navigation) :transmission usage)))))

(defun sa-param-types (params)
  "The declared types of PARAMS as *STREAM-VARIABLE-TYPES* entries —
   (:template-param NAME SOURCE REQUIRED AS TUNNEL) markers or a
   stylesheet function's (NAME . AS) conses; parameters without a
   parsable type are left out."
  (loop for p in params
        for name = (if (and (consp p) (eq (car p) :template-param)) (second p) (car p))
        for as = (if (and (consp p) (eq (car p) :template-param)) (fifth p) (cdr p))
        for ty = (sa-seq-type as)
        when ty collect (cons name ty)))

(defun sa-declared-types (bindings)
  "XSLT 3.0 §19.1 Determining the Static Type of a Construct: a VarRef to an
   xsl:variable or xsl:param has `the declared type of the variable,
   defaulting to U{*}'. BINDINGS — (:template-param NAME SOURCE REQUIRED AS
   TUNNEL) markers or (NAME . AS) conses — as
   *STREAM-DECLARED-VARIABLE-TYPES* entries, every one kept, item()* for
   no (or no parsable) `as' (internal record of 2026-12-06)."
  (loop for p in bindings
        for name = (if (and (consp p) (eq (car p) :template-param)) (second p) (car p))
        for as = (if (and (consp p) (eq (car p) :template-param)) (fifth p) (cdr p))
        collect (cons name (or (sa-seq-type as) (xeval::st-any)))))

(defun sa-global-declared-types (state)
  "Every global xsl:variable's and xsl:param's declared type in STATE,
   (:global KIND NAME SOURCE AS-TYPE), as SA-DECLARED-TYPES gives it: what
   CHECK-STREAMABILITY binds *STREAM-DECLARED-VARIABLE-TYPES* to (internal record of 2026-12-06)."
  (sa-declared-types (loop for g in (compile-state-globals state)
                           collect (cons (third g) (fifth g)))))

;;; ---------------------------------------------------------------
;;; Parameters, sorts, attribute sets, modes
;;; ---------------------------------------------------------------

(defun sa-with-param-operands (with-params &optional param-types)
  "xsl:with-param children — (name source tunnel-p as) — with the
   type-determined usage of the with-param's own `as', else the target
   parameter's (PARAM-TYPES: name → as), else item()*."
  (loop for wp in with-params
        collect (destructuring-bind (name source &optional tunnel as as-plan) wp
                  (declare (ignore tunnel))
                  ;; the with-param's plan when it has one (internal record of 2026-12-16), so its
                  ;; type is read from the parse it holds
                  (sa-source-operand
                   source (sa-type-usage (or as-plan as (cdr (assoc name param-types))))))))

(defun sa-sort-operands (sorts &key (posture :grounded)
                                    (type xeval::*stream-context-type*)
                                    higher-order)
  "xsl:sort children: the key (usage absorption, assessed under
   POSTURE and TYPE) and every attribute value template among the
   sort's attributes (usage absorption). Not part of a sequence
   constructor (XSLT 3.0 §19.8.9.1's note 6)."
  (with-sa-outside
    (loop for sort in sorts
          collect (sa-source-operand (second sort) :absorption
                                     :posture posture :type type
                                     :higher-order higher-order)
          append (loop for avt in (%sa-avts-in (cddr sort))
                       append (sa-avt-operands avt)))))

(defun sa-attribute-set-declared-streamable-p (name)
  "XSLT 3.0 §10.2.3: every declaration of the set says streamable=\"yes\"."
  (let ((decls (and *sa-state* (gethash name (compile-state-attribute-sets *sa-state*)))))
    (and decls (every #'xslt-attribute-set-streamable decls))))

(defun sa-use-sets-operands (use-sets)
  "XSLT 3.0 §19.8.4.1 / §19.8.4.12 / §19.8.4.15: a reference to a
   declared-streamable attribute set does not affect the analysis; any
   other makes the instruction roaming and free-ranging."
  (loop for name in use-sets
        unless (sa-attribute-set-declared-streamable-p name)
          collect (sa-operand :roaming :free-ranging nil :inspection)))

(defun sa-mode-streamable-p (mode-key)
  "Is MODE-KEY a mode declared with streamable=\"yes\"? #current counts
   as one (XSLT 3.0 §19.8.4.5's note)."
  (or (eq mode-key :current)
      (let ((policy (and *sa-state* (gethash mode-key (compile-state-modes *sa-state*)))))
        (and policy (xslt-mode-policy-streamable policy) t))))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.10 — patterns
;;; ---------------------------------------------------------------

(defun sa-step-test-ir (step)
  "A compiled pattern step's node test in the spelling NODE-TEST-KINDS
   reads: the kind test itself, or a name test."
  (if (eq (getf step :test-kind) :kind)
      (getf step :raw-test)
      '(:name-test)))

(defun sa-step-type (step)
  "The static type of the nodes a pattern step matches, as a U-type."
  (if (eq (getf step :axis) :lookup-membership)
      xeval::+node-kinds+
      (xeval::node-test-kinds (getf step :axis) (sa-step-test-ir step))))

(defun sa-predicate-positional-p (pred)
  "XSLT 3.0 §19.8.10's non-positional predicate, negated — the
   expression layer's judgment, shared with scanning expressions."
  (xeval::%positional-predicate-p pred))

(defun sa-predicate-motionless-p (pred type)
  "A top-level predicate: motionless with a striding context of TYPE,
   and non-positional. Within a pattern, XSLT 3.0 §19.8.9.3 makes
   current() climbing."
  (let ((xeval::*stream-in-pattern* t))
    (and (xeval::%predicate-motionless-p pred :striding type)
         (not (sa-predicate-positional-p pred))
         ;; the matcher is told: it cannot see the declared types the
         ;; verdict may rest on (internal record of 2026-12-06)
         (pattern-predicate-non-positional-p pred t))))

(defun sa-forward-ir-motionless-p (ir)
  "XSLT 3.0 §19.8.10 for a pattern the compiler keeps as its equivalent
   expression EE (PATTERN-FORWARD-IR — a filter over a whole path, a
   union inside a step, `(* except xsl:*)[@xsl:use-when]'): motionless
   when every step is on an axis the pattern grammar admits, every
   predicate is one a motionless pattern admits, and no variable, key
   or id anchors it."
  (labels ((ok (x)
             (cond ((not (consp x)) nil)
                   ((equal x '(:root :node)) t)
                   ((equal x '(:context-item)) t)
                   ((member (first x) xeval::+axis-heads+)
                    (and (member (first x) '(:child :descendant :descendant-or-self
                                             :self :attribute :namespace))
                         (let ((type (xeval::node-test-kinds (first x) (second x))))
                           (every (lambda (p) (sa-predicate-motionless-p p type)) (cddr x)))))
                   ((eq (first x) :paren) (ok (second x)))
                   ((member (first x) '(:union :intersect :except))
                    (and (ok (second x)) (ok (third x))))
                   ((eq (first x) :path) (every #'ok (rest x)))
                   ((eq (first x) :filter)
                    (and (ok (second x))
                         (every (lambda (p) (sa-predicate-motionless-p p xeval::+node-kinds+))
                                (cddr x))))
                   (t nil))))
    (ok ir)))

(defun sa-pattern-motionless-p (pat)
  "XSLT 3.0 §19.8.10: no RootedPath (a variable, key or id anchor); every
   top-level predicate motionless and non-positional."
  (typecase pat
    (pattern-union (every #'sa-pattern-motionless-p (pattern-union-branches pat)))
    (pattern-combination (and (sa-pattern-motionless-p (pattern-combination-left pat))
                              (sa-pattern-motionless-p (pattern-combination-right pat))))
    (pattern-anchored nil)
    (pattern-variable nil)
    (pattern-context-item
     (every (lambda (p) (sa-predicate-motionless-p p xeval::+node-kinds+))
            (pattern-context-item-preds pat)))
    (pattern
     (and (or (null (pattern-forward-ir pat))
              (sa-forward-ir-motionless-p (pattern-forward-ir pat)))
          (notany (lambda (s) (eq (getf s :axis) :lookup-membership)) (pattern-steps pat))
          (every (lambda (step)
                   (let ((type (sa-step-type step)))
                     (every (lambda (p) (sa-predicate-motionless-p p type))
                            (getf step :predicates))))
                 (pattern-steps pat))))
    (t nil)))

(defun sa-pattern-match-type (pat)
  "The U-type of the items PAT can match — the context item type of a
   template rule's body (XSLT 3.0 §19.2)."
  (typecase pat
    (pattern-union (reduce #'union (mapcar #'sa-pattern-match-type (pattern-union-branches pat))
                           :initial-value nil))
    (pattern-combination (sa-pattern-match-type (pattern-combination-left pat)))
    ((or pattern-anchored pattern-variable pattern-context-item) xeval::+node-kinds+)
    (pattern (let ((steps (pattern-steps pat)))
               (cond ((null steps) (if (pattern-absolute-p pat) '(:document) xeval::+node-kinds+))
                     (t (sa-step-type (car (last steps)))))))
    (t xeval::+node-kinds+)))

(defun sa-pattern-source (pat)
  (typecase pat
    (pattern-union (pattern-union-source pat))
    (pattern (pattern-source pat))
    (t pat)))

(defun sa-pattern-operand (pat usage &key higher-order)
  "XSLT 3.0 §19.8.10: a pattern is grounded and motionless, or roaming
   and free-ranging; its static type is xs:boolean."
  (cond ((not (or (pattern-p pat) (pattern-union-p pat))) nil)
        ((sa-pattern-motionless-p pat)
         (sa-operand :grounded :motionless nil usage :higher-order higher-order))
        (t (sa-operand :roaming :free-ranging nil usage :higher-order higher-order))))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.4 — the instructions, one rule per IR head
;;; ---------------------------------------------------------------

(defvar *sa-rules* (make-hash-table :test 'eq))

(defmacro define-sa-rule (heads (op) &body body)
  "One XSLT 3.0 §19.8.4 rule for the IR HEADS: BODY answers (values
   POSTURE SWEEP U-TYPE) for the instruction OP."
  (let ((heads (if (listp heads) heads (list heads))))
    `(let ((rule (lambda (,op) (declare (ignorable ,op)) ,@body)))
       (dolist (h ',heads) (setf (gethash h *sa-rules*) rule)))))

(defun sa-instruction (op)
  "The posture, sweep and U-type of the instruction OP under the
   current context. An instruction compiled with XSLT 1.0 behavior is
   roaming and free-ranging whatever its rule says (XSLT 3.0 §3.9)."
  (let ((rule (gethash (car op) *sa-rules*)))
    (cond
      ((null rule)
       (xeval::%decline (car op) "instruction without an XSLT 3.0 §19.8.4 rule"))
      ((and *sa-state* (gethash op (compile-state-bc-instructions *sa-state*)))
       (when *sa-trace*
         (format *sa-trace* "~&~vT~a → ROAMING FREE-RANGING (XSLT 1.0 behavior)~%"
                 (* 2 (1+ *sa-depth*)) (car op)))
       (%sa-roaming))
      (*sa-trace*
       (let ((*sa-depth* (1+ *sa-depth*))
             (xeval::*stream-type-declines* nil))
         (multiple-value-bind (p s u) (funcall rule op)
           (format *sa-trace* "~&~vT~a → ~a ~a ~a  [ctx ~a ~a]~@[ declines ~a~]~%"
                   (* 2 *sa-depth*) (car op) p s u
                   xeval::*stream-context-posture* xeval::*stream-context-type*
                   xeval::*stream-type-declines*)
           (values p s u))))
      (t (funcall rule op)))))

(defun %sa-roaming () (values :roaming :free-ranging nil))

;; TWO HEADS, ONE ANSWER, TWO SECTIONS. xsl:text is XSLT 3.0
;; §19.8.4.38 @no-operands (no operands); the extension-instruction leaf is XSLT
;; 3.0 §19.8.4.2 @extension-instruction-leaf. Both were cited as XSLT 3.0 §19.8.4.38 @miscited-until-corrected until
;; 2026-09-07, which
;; named the rule they share rather than the rule governing each.
;;
;; XSLT 3.0 §19.8.4.2 @two-branches has two branches and only the SECOND can reach
;; here: this
;; processor recognizes no extension instruction, so posture and sweep
;; "are determined by applying the general streamability rules", with
;; the sequence constructors of any xsl:fallback children as an operand
;; of usage transmission. That operand is not read here because it
;; cannot arrive — COMPILE-EXTENSION-INSTRUCTION has already collapsed
;; a fallback-bearing instruction to (:sequence . body), so assessing
;; the body AS the construct IS the transmission, and this leaf is only
;; ever the no-fallback case. For that case the section's own Note asks
;; for exactly what grounded/motionless gives: with no xsl:fallback
;; child the containing construct is classified as streamable, and
;; executing the instruction is a dynamic error — XTDE1450, which the
;; executor raises.
;;
;; Measured with controls 2026-09-07 (narrative
;; extension-streamability-choice-2026-09): no fallback => XTDE1450 and
;; NO XTSE3430; a fallback consuming the streamed node twice =>
;; XTSE3430; a motionless fallback => accepted, body runs. The middle
;; cell is what shows the fallback TRANSMITS rather than sitting behind
;; a motionless wrapper — under that reading it would be accepted.
(define-sa-rule (:text :extension-instruction-unavailable) (op)
  (values :grounded :motionless nil))

;; XSLT 3.0 §19.8.7 — a text value template on its own
(define-sa-rule :tvt (op)
  (sa-gr (sa-avt-operands op)))

;; XSLT 3.0 §19.8.4.40
(define-sa-rule :value-of (op)
  (sa-gr (sa-op (second op) :absorption) (sa-avt-operands (third op))))

(define-sa-rule :value-of-body (op)
  (sa-gr (sa-body-operand (second op) :absorption) (sa-avt-operands (third op))))

;; disable-output-escaping (XSLT 3.0 §26.2) changes how the text is
;; serialized, not what it reads: the inner instruction's own analysis
(define-sa-rule :disable-escaping (op)
  (sa-body (cdr op)))

;; cdata (spec:xslt-40#generating-cdata “Generating CDATA Sections”) the same, and its value template's expressions
;; are read as any attribute value template's (XSLT 3.0 §19.8.7)
(define-sa-rule :cdata (op)
  (sa-gr (sa-instruction-operand (third op) :transmission) (sa-avt-operands (second op))))

;; [xsl:]schema-role (spec:xslt-40#multiple-schemas “Multiple Schemas”) changes which schema's names are in
;; scope, not what the instruction reads: the inner instruction's analysis
(define-sa-rule :schema-role (op)
  (sa-instruction-operand (third op) :transmission))

;; XSLT 3.0 §19.8.4.36 — and xsl:on-empty / xsl:on-non-empty, which
;; §19.8.4.31 / §19.8.4.32 read by the same rule
(define-sa-rule :xsl-sequence (op)
  (sa-gr (sa-op (second op) :transmission)))

;; XSLT 4.0's as= (spec:xslt-40#constructing-sequences “The xsl:sequence Instruction”) collects the body before it coerces
;; it, so the nodes are held: navigation, never transmission
(define-sa-rule :xsl-sequence-as (op)
  (sa-gr (sa-body-operand (third op) :navigation)))

(define-sa-rule (:on-empty :on-non-empty) (op)
  (sa-gr (sa-op (second op) :transmission) (sa-body-operand (third op) :transmission)))

;; XSLT 3.0 §19.8.3 — a body wrapped as one instruction
(define-sa-rule (:sequence :conditional-content) (op)
  (sa-body (cdr op)))

;; XSLT 3.0 §19.8.4.42
(define-sa-rule :where-populated (op)
  (sa-body (second op)))

;; XSLT 3.0 §19.8.4.13
(define-sa-rule :copy-of (op)
  (sa-gr (sa-op (second op) :absorption)))

;; XSLT 3.0 §19.8.4.12 @select-usage-banner: the select (defaulting to `.') has usage
;; inspection; the body has usage absorption, assessed with the
;; select's posture and type when there is one — a higher-order
;; operand then, as the note says — else the outer focus.
(define-sa-rule :copy (op)
  ;; XSLT 3.0 §19.8.4.12 @select-usage-in-code: the select (defaulting to `.') has usage
  ;; inspection; the body has usage absorption, assessed with the
  ;; select's posture and type when there is one, else the outer focus.
  ;; With a select the section's note deems the body a higher-order
  ;; operand and counts the select's sweep beside the body's, which
  ;; would refuse `<xsl:copy select="*">' around anything consuming;
  ;; the XSLT30TS (si-copy-028/047) expects those to stream, so a
  ;; streamed select is read as xsl:for-each reads its own
  ;; (XSLT 3.0 §19.8.4.18's @last-case last case): the body in the select's focus,
  ;; the sweep the wider of the two, the result grounded — a copy is a
  ;; new node.
  (destructuring-bind (use-sets ns select type validation body &rest more) (cdr op)
    (declare (ignore ns type validation more))
    (if (null select)
        (sa-gr (sa-op '(:context-item) :inspection)
               (sa-body-operand body :absorption)
               (sa-use-sets-operands use-sets))
        (multiple-value-bind (sp ss su) (xeval::stream-type-of select)
          (if (eq sp :grounded)
              (sa-gr (sa-operand sp ss su :inspection)
                     (sa-body-operand body :absorption :new-focus t :posture :grounded :type su)
                     (sa-use-sets-operands use-sets))
              ;; higher-order as xsl:for-each's body is: a streaming
              ;; parameter referenced in it is not singular (XSLT30TS
              ;; su-absorbing-205 — head($e) selected, tail($e) inside)
              (multiple-value-bind (bp bs bu)
                  (sa-body body :posture sp :type su :new-focus t :higher-order t)
                (declare (ignore bu))
                (cond ((or (eq bp :roaming) (eq bs :free-ranging)
                           (sa-use-sets-operands use-sets))
                       (%sa-roaming))
                      ((and (eq sp :crawling) (eq bs :consuming)) (%sa-roaming))
                      (t (values :grounded (xeval::sweep-max ss bs) nil)))))))))

;; XSLT 3.0 §19.8.4.41
(define-sa-rule :variable (op)
  (destructuring-bind (name source &optional as &rest more) (cdr op)
    (declare (ignore name more))
    (sa-gr (cond (as (sa-source-operand source (sa-type-usage as)))
                 ((and (consp source) (eq (car source) :xpath))
                  (sa-op (second source) :navigation))
                 (t (sa-source-operand source :absorption))))))

;; A parameter's default value, where one reaches a body (xsl:iterate
;; keeps its own list): usage navigation, XSLT 3.0 §19.8.4.22 @usage-navigation.
(define-sa-rule :template-param (op)
  (sa-gr (sa-source-operand (third op) :navigation)))

;; XSLT 3.0 §19.8.4.1
(define-sa-rule :literal-result-element (op)
  (destructuring-bind (ns local attrs children use-sets &rest more) (cdr op)
    (declare (ignore ns local more))
    (sa-gr (loop for a in attrs collect (sa-avt-operands (fourth a)))
           (sa-body-operand children :absorption)
           (sa-use-sets-operands use-sets))))

;; XSLT 3.0 §19.8.4.15
(define-sa-rule :xsl-element (op)
  (destructuring-bind (name-avt ns-avt body use-sets &rest more) (cdr op)
    (declare (ignore more))
    (sa-gr (sa-avt-operands name-avt) (sa-avt-operands ns-avt)
           (sa-body-operand body :absorption)
           (sa-use-sets-operands use-sets))))

;; XSLT 3.0 §19.8.4.7
(define-sa-rule :xsl-attribute (op)
  (destructuring-bind (name-avt ns-avt sep-avt source &rest more) (cdr op)
    (declare (ignore more))
    (sa-gr (sa-avt-operands name-avt) (sa-avt-operands ns-avt) (sa-avt-operands sep-avt)
           (sa-source-operand source :absorption))))

;; XSLT 3.0 §19.8.4.11
(define-sa-rule :xsl-comment (op)
  (sa-gr (sa-avt-operands (second op)) (sa-source-operand (third op) :absorption)))

;; XSLT 3.0 §19.8.4.34 / §19.8.4.27 — name, separator, select or body
(define-sa-rule (:xsl-pi :xsl-namespace) (op)
  (sa-gr (sa-avt-operands (second op)) (sa-avt-operands (third op))
         (sa-source-operand (fourth op) :absorption)))

;; XSLT 3.0 §19.8.4.26
(define-sa-rule :xsl-message (op)
  (sa-gr (sa-op (second op) :absorption) (sa-avt-operands (third op))
         (sa-body-operand (fourth op) :absorption)
         (sa-error-code-operands (fifth op))))

;; XSLT 3.0 §19.8.4.6
(define-sa-rule :xsl-assert (op)
  (sa-gr (sa-op (second op) :inspection) (sa-op (third op) :absorption)
         (sa-error-code-operands (fourth op)) (sa-body-operand (fifth op) :absorption)))

;; XSLT 3.0 §19.8.4.35
(define-sa-rule :result-document (op)
  (destructuring-bind (href format method body &rest more) (cdr op)
    (declare (ignore more))
    (sa-gr (sa-avt-operands href) (sa-avt-operands format) (sa-avt-operands method)
           (sa-body-operand body :absorption))))

;; XSLT 3.0 §19.8.4.14
(define-sa-rule :document (op)
  (sa-gr (sa-body-operand (second op) :absorption)))

;; XSLT 3.0 §19.8.4.30
(define-sa-rule :xsl-number (op)
  (destructuring-bind (value select count from level format &rest more) (cdr op)
    (declare (ignore level more))
    (sa-gr (if value
               (sa-op value :absorption)
               (sa-op (or select '(:context-item)) :navigation))
           (sa-avt-operands format)
           (sa-pattern-operand count :inspection :higher-order t)
           (sa-pattern-operand from :inspection :higher-order t))))

;; XSLT 3.0 §19.8.4.3: the two bodies have usage navigation and a
;; grounded context (their context item is a string)
(define-sa-rule :analyze-string (op)
  (destructuring-bind (select regex flags matching non-matching &rest more) (cdr op)
    (declare (ignore more))
    (sa-gr (sa-op select :absorption) (sa-avt-operands regex) (sa-avt-operands flags)
           (sa-body-operand matching :navigation :posture :grounded :type nil
                                     :higher-order t :new-focus t)
           (sa-body-operand non-matching :navigation :posture :grounded :type nil
                                         :higher-order t :new-focus t))))

;; XSLT 3.0 §19.8.4.33
(define-sa-rule :perform-sort (op)
  (destructuring-bind (select sorts body &rest more) (cdr op)
    (declare (ignore more))
    (let ((sop (if select
                   (sa-op select :navigation)
                   (sa-body-operand body :navigation))))
      (sa-gr sop (sa-sort-operands sorts :posture (xeval::operand-posture sop)
                                         :type (xeval::operand-type sop))))))

;; XSLT 3.0 §19.8.4.25 — xsl:merge's effect on its CONTAINER's
;; streamability (its own inputs are §15.4's business): grounded and
;; motionless when, for every xsl:merge-source, for-each-item and
;; for-each-source are each absent or grounded and motionless, and one
;; of them is present or the select is grounded and motionless;
;; otherwise roaming and free-ranging.
(define-sa-rule :merge (op)
  (flet ((gm-p (ir)
           (multiple-value-bind (p s) (xeval::stream-type-of ir)
             (and (eq p :grounded) (eq s :motionless)))))
    ;; XSLT 3.0 §15.4: a source declared streamable must be
    ;; guaranteed-streamable — for-each-source present, sort-before-merge
    ;; no, and a select that, from a striding document node, is striding
    ;; or grounded and motionless or consuming.
    (dolist (src (second op))
      (when (getf src :streamable)
        (let ((*sa-construct* (or *sa-construct* "xsl:merge-source streamable=\"yes\"")))
          (unless (getf src :for-each-source)
            (sa-refuse "it has no for-each-source attribute (XSLT 3.0 §15.4)"))
          (when (getf src :sort-before-merge)
            (sa-refuse "it has sort-before-merge=\"yes\" (XSLT 3.0 §15.4)"))
          (multiple-value-bind (p s)
              (with-sa-context (:striding '(:document)) (xeval::stream-type-of (getf src :select)))
            (unless (and (member p '(:striding :grounded)) (member s '(:motionless :consuming)))
              (sa-refuse "its select is ~(~a~) and ~(~a~) from a striding document node, not striding or grounded and motionless or consuming (XSLT 3.0 §15.4)" p s))))))
    (if (every (lambda (src)
                 (let ((fei (getf src :for-each-item))
                       (fes (getf src :for-each-source)))
                   (and (or (null fei) (gm-p fei))
                        (or (null fes) (gm-p fes))
                        (or fei fes (gm-p (getf src :select))))))
               (second op))
        (values :grounded :motionless nil)
        (%sa-roaming))))

;; XSLT 3.0 §19.8.4.16
(define-sa-rule :evaluate (op)
  (destructuring-bind (xpath context-item with-params with-params-expr as namespaces
                       fallback collation base-uri schema-aware namespace-context
                       &optional default-namespace trusted &rest more)
      (cdr op)
    (declare (ignore as namespaces fallback collation default-namespace more))
    (sa-gr (sa-op xpath :absorption) (sa-op context-item :navigation)
           (sa-op with-params-expr :navigation) (sa-avt-operands base-uri)
           (sa-op namespace-context :inspection) (sa-avt-operands schema-aware)
           ;; XSLT 4.0's trusted, an AVT like schema-aware (internal record of 2026-11-09)
           (sa-avt-operands trusted)
           (sa-with-param-operands with-params))))

(defun %sa-map-entries-rule-applies-p (op ops)
  "Does xsl:map OP (`(:map BODY [DUPLICATES-IR])', COMPILE-XSL-MAP) take
   the special rule that lets its entries consume in one pass — its
   significant body OPS all xsl:map-entry, and no duplicates attribute?
   spec:xslt-streaming-40#streamability-xsl-map “Streamability of xsl:map”: `If the sequence constructor within the instruction
   consists exclusively of xsl:map-entry instructions … and the duplicates
   attribute is absent', since `in that situation the child xsl:map-entry
   instructions generally need to be evaluated in the order they are
   written'; otherwise the instruction has its sequence constructor's
   posture and sweep. Until 2026-10-08 the attribute was not asked, so a
   streamed xsl:map with duplicates=\"combine\" and two consuming entries
   was admitted (internal record of 2026-10-26 S11, XSLT 4.0 si-map-010..012)."
  (and ops
       (null (third op))
       (every (lambda (o) (and (consp o) (eq (car o) :map-entry))) ops)))

;; XSLT 3.0 §19.8.4.23; under 4.0 the special rule needs no duplicates
;; attribute (%SA-MAP-ENTRIES-RULE-APPLIES-P)
(define-sa-rule :map (op)
  (let ((ops (remove-if (lambda (o) (or (stringp o) (null o) (equal o '(:sequence))))
                        (second op))))
    (if (%sa-map-entries-rule-applies-p op ops)
        (let ((results (mapcar (lambda (o) (multiple-value-list (sa-instruction o))) ops)))
          (if (some (lambda (r) (or (eq (first r) :roaming) (eq (second r) :free-ranging)))
                    results)
              (%sa-roaming)
              (values :grounded (apply #'xeval::sweep-max (mapcar #'second results)) nil)))
        (sa-body (second op)))))

;; XSLT 3.0 §19.8.4.24
(define-sa-rule :map-entry (op)
  (sa-gr (sa-op (second op) :absorption) (sa-op (third op) :navigation)
         (sa-body-operand (fourth op) :navigation)))

;; xsl:array and xsl:array-member (spec:xslt-40#array-construction “Array Construction”), which the 4.0 draft
;; gives no streamability rule of its own: as xsl:map-entry's value, every
;; operand at navigation — the constructed array RETAINS what it selects,
;; as a map entry's value does. Conservative where a later rule may be
;; kinder; never a streamed node escaping into an array (X40b, 2026-10-17).
(define-sa-rule :array (op)
  (sa-gr (sa-op (second op) :navigation) (sa-op (third op) :navigation)
         (sa-body-operand (fourth op) :navigation)))

(define-sa-rule :array-member (op)
  (sa-gr (sa-op (second op) :navigation) (sa-body-operand (third op) :navigation)))

;; XSLT 3.0 §19.8.4.39: the body, and the catches as a choice group
(define-sa-rule :try (op)
  (sa-gr (sa-body-operand (second op) :transmission)
         (loop for c in (third op)
               collect (sa-body-operand (third c) :transmission :choice t))))

;; XSLT 3.0 §19.8.4.21
(define-sa-rule :if (op)
  (sa-gr (sa-op (second op) :inspection) (sa-body-operand (third op) :transmission)))

;; XSLT 3.0 §19.8.4.10: tests inspection; branches a choice group
(defun %sa-conditional-branch-operands (op)
  "The operands of a :choose or :switch OP's branches (IR-CONDITIONAL-
   BRANCHES): each test at inspection, each branch body a choice-group
   operand at transmission — XSLT 3.0 §19.8.4.10's rule for xsl:choose,
   which xsl:switch's branches share (2026-10-13, P2; the rule was this
   function's body until then)."
  (loop for branch in (ir-conditional-branches op)
        collect (case (car branch)
                  (:when (list (sa-op (second branch) :inspection)
                               (sa-body-operand (third branch) :transmission :choice t)))
                  (:otherwise (sa-body-operand (second branch) :transmission :choice t))
                  (t nil))))

(define-sa-rule :choose (op)
  (sa-gr (%sa-conditional-branch-operands op)))

(define-sa-rule :switch (op)
  ;; xsl:switch (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”), which the 4.0 draft gives no
  ;; streamability rule of its own: the selector is atomized, so
  ;; absorption; the branches as xsl:choose's (XSLT 3.0 §19.8.4.10)
  (sa-gr (cons (sa-op (second op) :absorption)
               (%sa-conditional-branch-operands op))))

;; XSLT 3.0 §19.8.4.8
(define-sa-rule :break (op)
  (sa-gr (sa-source-operand (second op) :transmission)))

;; XSLT 3.0 §19.8.4.28
(define-sa-rule :next-iteration (op)
  (sa-gr (sa-with-param-operands (second op) *sa-iterate-params*)))

;; XSLT 3.0 §19.8.4.4 / §19.8.4.29: an implicit `.' with usage
;; absorption, and the parameters by their declared types
(define-sa-rule (:apply-imports :next-match) (op)
  (sa-gr (sa-op '(:context-item) :absorption) (sa-with-param-operands (second op))))

;; XSLT 3.0 §19.8.4.9: the implicit `.' by the target's
;; xsl:context-item type unless it is absent; each parameter by the
;; with-param's type, else the target xsl:param's
(define-sa-rule :call-template (op)
  (destructuring-bind (name with-params &rest more) (cdr op)
    (declare (ignore more))
    (let* ((tmpl (and *sa-state* (gethash name (compile-state-named *sa-state*))))
           (use (if tmpl (xslt-template-context-item-use tmpl) :optional))
           (ctype (and tmpl (xslt-template-context-item-type tmpl)))
           (param-types (and tmpl (loop for p in (xslt-template-params tmpl)
                                        collect (cons (second p) (fifth p))))))
      (sa-gr (unless (eq use :absent)
               (sa-op '(:context-item) (sa-type-usage (and (consp ctype) (car ctype)))))
             (sa-with-param-operands with-params param-types)))))

;; XSLT 3.0 §19.8.4.5, its five cases in order
(define-sa-rule :apply-templates (op)
  (destructuring-bind (select mode sorts with-params &rest more) (cdr op)
    (declare (ignore more))
    (let* ((sop (sa-op (or select '(:child :node)) :absorption))
           (sp (xeval::operand-posture sop)))
      (cond ((eq sp :grounded)
             (sa-gr sop (sa-with-param-operands with-params)
                    (sa-sort-operands sorts :posture :grounded :type (xeval::operand-type sop))))
            (sorts (%sa-roaming))
            ((not (sa-mode-streamable-p mode)) (%sa-roaming))
            ((member sp '(:climbing :crawling)) (%sa-roaming))
            (t (sa-gr sop (sa-with-param-operands with-params)))))))

;; XSLT 3.0 §19.8.4.18 @four-cases-banner, its four cases in order
(define-sa-rule :for-each (op)
  (destructuring-bind (select sorts body &rest more) (cdr op)
    (declare (ignore more))
    (multiple-value-bind (sp ss su) (xeval::stream-type-of select)
      (cond ((eq sp :grounded)
             (sa-gr (sa-operand sp ss su :inspection)
                    (sa-body-operand body :transmission :higher-order t :new-focus t
                                          :posture :grounded :type su)
                    (sa-sort-operands sorts :posture :grounded :type su :higher-order t)))
            (sorts (%sa-roaming))
            (t (multiple-value-bind (bp bs bu)
                   (sa-body body :posture sp :type su :higher-order t :new-focus t)
                 (if (and (eq sp :crawling) (eq bs :consuming))
                     (%sa-roaming)
                     (values bp (xeval::sweep-max ss bs) bu))))))))

;; XSLT 3.0 §19.8.4.19, its six cases in order. Whether the
;; instruction is a child of xsl:fork is read before the body is
;; entered, where it no longer holds.
(define-sa-rule :for-each-group (op)
  (destructuring-bind (select mode spec sorts body &optional collation &rest more) (cdr op)
    (declare (ignore more))
    (let ((in-fork *sa-in-fork*)
          (*sa-in-fork* nil))
      (multiple-value-bind (sp ss su) (xeval::stream-type-of select)
        (let ((*sa-enclosing-group-posture* sp))
          (flet ((key-op (posture type)
                   (and (member mode '(:group-by :group-adjacent))
                        (sa-op spec :absorption :posture posture :type type))))
            ;; The group-starting-with / group-ending-with patterns are
            ;; listed as higher-order operands with usage inspection,
            ;; over a GROUNDED population only — where they can move
            ;; nothing, so they are not assessed: a non-motionless
            ;; pattern over copied nodes is harmless, and the XSLT30TS
            ;; (si-group-048) expects it to stream.
            (cond ((eq sp :grounded)
                   (sa-gr (sa-operand sp ss su :inspection)
                          (sa-avt-operands collation)
                          (key-op :grounded su)
                          (sa-sort-operands sorts :posture :grounded :type su :higher-order t)
                          (sa-body-operand body :transmission :higher-order t
                                                :group-select (list sp ss su)
                                                :posture :grounded :type su)))
                  ((and (eq mode :group-by) (not in-fork)) (%sa-roaming))
                  ((let ((k (key-op sp su)))
                     (and k (not (eq (xeval::operand-sweep k) :motionless))))
                   (%sa-roaming))
                  ((and sorts (not in-fork)) (%sa-roaming))
                  ;; a streamed population under a pattern that is not
                  ;; motionless would have to be read to be grouped —
                  ;; the group-by/group-adjacent rule's counterpart
                  ;; (XSLT30TS si-group-030 expects the refusal)
                  ((and (member mode '(:group-starting-with :group-ending-with))
                        (not (sa-pattern-motionless-p spec)))
                   (%sa-roaming))
                  (t (multiple-value-bind (bp bs bu)
                         (sa-body body :posture sp :type su :higher-order t
                                       :group-select (list sp ss su))
                       (if (and (eq sp :crawling) (eq bs :consuming))
                           (%sa-roaming)
                           (values bp (xeval::sweep-max ss bs) bu)))))))))))

;; XSLT 3.0 §19.8.4.20 @four-cases-banner, its four cases in order
(define-sa-rule :fork (op)
  ;; XSLT 3.0 §19.8.4.20 @four-cases-in-code, its four cases in order — and, where they
  ;; answer roaming, the content read as the sequence constructor it
  ;; also is (XSLT 3.0 §16.1: "the result can be determined by treating
  ;; the content as a sequence constructor"): an xsl:fork whose one
  ;; consuming xsl:sequence returns streamed nodes beside motionless
  ;; siblings is what a plain sequence constructor streams, and the
  ;; XSLT30TS (si-fork-006, "only one branch consuming") expects it to.
  ;; xsl:fork is never worse than the constructor it wraps.
  (let* ((children (remove-if-not #'consp (cdr op)))
         (group (find :for-each-group children :key #'car))
         (seqs (remove-if-not (lambda (o) (member (car o) '(:xsl-sequence :sequence))) children)))
    (multiple-value-bind (p s u)
        (cond (group (let ((*sa-in-fork* t)) (sa-instruction group)))
              ((null seqs) (values :grounded :motionless nil))
              (t (let ((results (mapcar (lambda (o) (multiple-value-list (sa-instruction o))) seqs)))
                   (if (some (lambda (r) (not (eq (first r) :grounded))) results)
                       (%sa-roaming)
                       (values :grounded (apply #'xeval::sweep-max (mapcar #'second results)) nil)))))
      (if (and (eq p :roaming) (not group))
          (sa-body (cdr op))
          (values p s u)))))

;; XSLT 3.0 §19.8.4.22 @five-cases-in-order, its five cases in order
(define-sa-rule :iterate (op)
  (destructuring-bind (select params on-completion body &rest more) (cdr op)
    (declare (ignore more))
    (multiple-value-bind (sp ss su) (xeval::stream-type-of select)
      (let ((param-ops (with-sa-outside
                         (loop for p in params
                               collect (sa-source-operand (third p) :navigation))))
            (oc-op (sa-body-operand on-completion :transmission :posture :roaming :type nil))
            (*sa-iterate-params* (loop for p in params collect (cons (second p) (fifth p))))
            (xeval::*stream-variable-types*
              (append (sa-param-types params) xeval::*stream-variable-types*))
            (xeval::*stream-declared-variable-types*
              (append (sa-declared-types (loop for p in params collect (cons (second p) (fifth p))))
                      xeval::*stream-declared-variable-types*)))
        (cond ((eq sp :grounded)
               (sa-gr (sa-operand sp ss su :inspection)
                      param-ops
                      (sa-body-operand body :transmission :higher-order t :new-focus t
                                            :posture :grounded :type su)
                      oc-op))
              ((notevery #'sa-grounded-motionless-p param-ops) (%sa-roaming))
              ((not (sa-grounded-motionless-p oc-op)) (%sa-roaming))
              (t (multiple-value-bind (bp bs bu)
                     (sa-body body :posture sp :type su :higher-order t :new-focus t)
                   (if (and (eq sp :crawling) (eq bs :consuming))
                       (%sa-roaming)
                       (values bp (xeval::sweep-max ss bs) bu)))))))))

(defun %sa-current-group-outside-group-p (ops)
  "Does OPS call current-group (or current-merge-group) at any depth,
   outside any xsl:for-each-group nested in OPS?"
  (labels ((walk (x)
             (when (consp x)
               (let ((h (car x)))
                 (cond ((eq h :for-each-group) nil)
                       ;; The (:call NAME . ARGS) head (2026-09-17): walk
                       ;; it as the legacy (NAME . ARGS) spelling the
                       ;; clauses below read.
                       ((eq h :call) (walk (cdr x)))
                       ((and (stringp h) (member h '("current-group" "current-merge-group")
                                                 :test #'string=))
                        (return-from %sa-current-group-outside-group-p t))
                       ((and (consp h) (eq (car h) :qfunc)
                             (member (third h) '("current-group" "current-merge-group")
                                     :test #'equal))
                        (return-from %sa-current-group-outside-group-p t))
                       (t (loop for tail on x while (consp tail)
                                do (walk (car tail)))))))))
    (walk ops)
    nil))

;; XSLT 3.0 §19.8.4.37 for the instruction's own posture and sweep; XSLT
;; 3.0 §18.1 for the guarantee — a declared-streamable
;; xsl:source-document's body must be grounded, assessed with a striding
;; document as its context (XSLT 3.0 §19.5). The body is assessed either
;; way, since it may hold declared-streamable constructs of its own.
(define-sa-rule :source-document (op)
  (destructuring-bind (href streamable-p validation type accumulators all-p body &rest more)
      (cdr op)
    (declare (ignore validation type accumulators all-p more))
    (multiple-value-bind (bp bs)
        (sa-body body :posture (if streamable-p :striding :grounded) :type '(:document)
                      :new-focus t)
      (declare (ignore bs))
      (when (and streamable-p (not (eq bp :grounded)))
        (let ((*sa-construct* (or *sa-construct* "xsl:source-document streamable=\"yes\"")))
          (sa-refuse "its sequence constructor is ~(~a~), not grounded — it would return streamed nodes (XSLT 3.0 §18.1)" bp)))
      (if (and *sa-enclosing-group-posture*
               (not (eq *sa-enclosing-group-posture* :grounded))
               (%sa-current-group-outside-group-p body))
          (%sa-roaming)
          (values :grounded (sa-avt-sweep href) nil)))))

;;; The executor's heads, held total against the rules at load time.

(defparameter +sa-instruction-heads+
  (mapcar #'first +xslt-ir-heads+)
  "Every instruction head %EXECUTE-INSTRUCTION dispatches, plus the two
   conditional-content heads that live inside :conditional-content —
   DERIVED from +xslt-ir-heads+ (src/xslt/ir.lisp) since 2026-09-17,
   so that this file and the executor read one declaration. Until
   then this was a second hand-written copy of the vocabulary, which
   happened to agree.")

(defun check-sa-rules-total ()
  "Every instruction head has an XSLT 3.0 §19.8.4 rule, or the file refuses
   to load. Run at load, below; a function so that what it checks has a
   name (an anonymous eval-when until 2026-10-02, citation-repair
   named-site)."
  (let ((missing (remove-if (lambda (h) (gethash h *sa-rules*)) +sa-instruction-heads+)))
    (when missing
      (error "streamability.lisp: no XSLT 3.0 §19.8.4 rule for ~{~s~^, ~}" missing))))

(eval-when (:load-toplevel :execute)
  (check-sa-rules-total))

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.8.5 — calls on stylesheet functions
;;; ---------------------------------------------------------------

(defun sa-function-category (fn)
  "The streamability category of FN (XSLT 3.0 §19.8.5 @function-category): the attribute's
   value, unclassified when absent, and — as the section says of a
   category in an implementation-defined namespace this processor does
   not recognise — unclassified for anything else."
  (let ((s (xslt-function-streamability fn)))
    (if (null s)
        :unclassified
        ;; The seven live in +XSLT-STREAMABILITY-CATEGORIES+ (ir.lisp),
        ;; shared with the XTSE0020 lexical check so the analysis and
        ;; the validator cannot drift apart about what a category is.
        (or (cdr (assoc s +xslt-streamability-categories+ :test #'string=))
            ;; Anything else reaching HERE is a QName in an
            ;; implementation-defined namespace we do not recognise —
            ;; XSLT 3.0 §19.8.5 @must-be-analysed requires it be analysed as
            ;; unclassified. An
            ;; unprefixed invalid token no longer reaches here at all:
            ;; XTSE0020 refuses it before the analysis runs.
            :unclassified))))

(defun sa-resolve-function (head arity)
  "The stylesheet function a call HEAD names at ARITY, or NIL. A
   prefix resolves through the static namespace bindings the enclosing
   :in-scope-namespaces stamp carried down (%STREAM-TYPE-OF-STAMP)."
  (when (and (or *sa-state* *stream-user-functions*) (consp head) (eq (first head) :qfunc))
    (let* ((prefix (second head))
           (local (third head))
           (uri (cond ((and (consp prefix) (eq (first prefix) :uri)) (second prefix))
                      ((stringp prefix)
                       (cdr (assoc prefix nav:*static-namespace-bindings* :test #'equal)))
                      (t nil))))
      (when (and uri (stringp local))
        (gethash (cl-xml-vocabularies/eqname:function-key
                  (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}~a" uri local))
                  arity)
                 ;; the analysis reads the compile state's table; the
                 ;; door, at runtime, the stylesheet's — the same table
                 (if *sa-state*
                     (compile-state-user-functions *sa-state*)
                     *stream-user-functions*))))))

(defun sa-descent-call (category arg0 type0 rest-ops)
  "XSLT 3.0 §19.8.5.5 / §19.8.5.6, the rules for function calls in order."
  (let* ((seq0 (sa-seq-type type0))
         (t0 (if seq0 (sa-type-u seq0) xeval::+node-kinds+)))
    (multiple-value-bind (ap as au) (xeval::stream-type-of arg0)
      (multiple-value-bind (p0 s0) (sa-type-adjusted ap as au type0)
        (multiple-value-bind (p1 s1) (sa-gr rest-ops)
          (cond ((not (member p0 '(:striding :grounded))) (%sa-roaming))
                ((not (eq p1 :grounded)) (%sa-roaming))
                ((or (and (eq s0 :consuming) (eq s1 :consuming))
                     (eq s0 :free-ranging) (eq s1 :free-ranging))
                 (%sa-roaming))
                ((eq p0 :grounded) (values :grounded (xeval::sweep-max s0 s1) nil))
                (t (values (if (eq category :shallow-descent) p0 :crawling)
                           (cond ((not (xeval::u-has-children-p t0)) s0)
                                 ((not (xeval::u-has-children-p au)) s0)
                                 (t :consuming))
                           nil))))))))

(defun sa-ascent-call (arg0 rest-ops)
  "XSLT 3.0 §19.8.5.7, the rules for function calls in order — with one
   reading the section's letter does not give: the general rules over
   a first argument with usage INSPECTION make a call on a streamed
   node grounded (an inspected motionless operand is not potentially
   consuming), and then `f:ascent(.)' inside an xsl:source-document
   would be grounded where it returns the streamed node's ancestors.
   XSLT30TS su-ascent-903 refuses exactly that, and su-ascent-006
   atomizes the same call (`! @id') and streams — so a streamed first
   argument makes the call climbing, as the category's informal
   description says it returns ancestors."
  (let ((first-op (sa-op arg0 :inspection)))
    (multiple-value-bind (p0 s0) (sa-gr first-op rest-ops)
      (cond ((or (eq p0 :roaming) (eq s0 :free-ranging)) (%sa-roaming))
            ((not (eq s0 :motionless)) (%sa-roaming))
            ((and (eq p0 :grounded) (eq (xeval::operand-posture first-op) :grounded))
             (values :grounded :motionless nil))
            (t (values :climbing :motionless (xeval::operand-type first-op)))))))

(defun sa-user-function-call (ir)
  "XSLT 3.0 §19.8.5, bound to XEVAL::*STREAM-USER-FUNCTION-RULE*: a call
   on a stylesheet function by its category — (values POSTURE SWEEP
   U-TYPE T), or NIL when IR names no stylesheet function. A zero-arity
   call is grounded and motionless."
  (let* ((args (xeval:call-args ir))
         (fn (sa-resolve-function (xeval:call-name ir) (length args))))
    (when fn
      (let* ((category (sa-function-category fn))
             (types (mapcar #'cdr (xslt-function-params fn)))
             (rest-ops (loop for a in (rest args)
                             for ty in (rest types)
                             collect (sa-op a (sa-type-usage ty)))))
        (multiple-value-bind (p s u)
            (if (null args)
                (values :grounded :motionless nil)
                (ecase category
                  (:unclassified
                   (sa-gr (sa-op (first args) (sa-type-usage (first types))) rest-ops))
                  (:absorbing
                   (let ((o (sa-op (first args) :absorption)))
                     (if (eq (xeval::operand-posture o) :crawling)
                         (%sa-roaming)
                         (sa-gr o rest-ops))))
                  (:inspection (sa-gr (sa-op (first args) :inspection) rest-ops))
                  (:filter (sa-gr (sa-op (first args) :transmission) rest-ops))
                  ((:shallow-descent :deep-descent)
                   (sa-descent-call category (first args) (first types) rest-ops))
                  (:ascent (sa-ascent-call (first args) rest-ops))))
          (values p s u t))))))

(defun sa-user-function-param-types (head arity)
  "XEVAL::*STREAM-USER-FUNCTION-PARAM-TYPES*: the declared types of the
   stylesheet function HEAD#ARITY names, one SequenceType IR per
   parameter (NIL where `as' is absent: item()*), or NIL when it names
   none — read for a named function reference such as `f:add#2' passed
   to fold-left (XSLT 3.0 §19.8.9.8). Resolves as a call does
   (SA-RESOLVE-FUNCTION): the compile state's table under analysis, the
   stylesheet's at run time, nothing otherwise."
  (let ((fn (sa-resolve-function head arity)))
    (and fn (mapcar (lambda (p) (sa-seq-type (cdr p))) (xslt-function-params fn)))))

(setf xeval::*stream-user-function-param-types* 'sa-user-function-param-types)

(setf *stream-user-function-rule-hook* #'sa-user-function-call)

;;; ---------------------------------------------------------------
;;; XSLT 3.0 §19.10 — the guarantees
;;; ---------------------------------------------------------------

(defun sa-check-template (tmpl mode)
  "XSLT 3.0 §6.6.4: a template rule of a streamable mode — motionless
   pattern, motionless parameter defaults, a body whose sweep is
   motionless or consuming and whose type-adjusted posture with respect
   to the declared result type is grounded."
  (let* ((pattern (xslt-template-pattern tmpl))
         (*sa-construct* (format nil "the template rule match=\"~a\" of streamable mode ~a"
                                 (sa-pattern-source pattern)
                                 (if (eq mode :default) "#unnamed" mode))))
    (when *sa-trace* (format *sa-trace* "~&TEMPLATE ~a~%" *sa-construct*))
    (unless (sa-pattern-motionless-p pattern)
      (sa-refuse "its match pattern is not motionless (XSLT 3.0 §19.8.10)"))
    (with-sa-context (:striding (sa-pattern-match-type pattern))
      (let ((xeval::*stream-variable-types*
              (append (sa-param-types (xslt-template-params tmpl))
                      xeval::*stream-variable-types*))
            (xeval::*stream-declared-variable-types*
              (append (sa-declared-types (xslt-template-params tmpl))
                      xeval::*stream-declared-variable-types*)))
        (dolist (p (xslt-template-params tmpl))
          (let ((o (with-sa-outside (sa-source-operand (third p) :navigation))))
            (when (and o (not (eq (xeval::operand-sweep o) :motionless)))
              (sa-refuse "the default value of xsl:param ~a is not motionless"
                         (cl-xml-vocabularies/eqname:name-string (second p))))))
        (multiple-value-bind (bp bs bu) (sa-body (xslt-template-body tmpl))
          (unless (member bs '(:motionless :consuming))
            (sa-refuse "its sequence constructor is free-ranging"))
          (multiple-value-bind (ap as)
              (sa-type-adjusted bp bs bu (xslt-template-as-type tmpl))
            (declare (ignore as))
            (unless (eq ap :grounded)
              (sa-refuse "its sequence constructor is ~(~a~) — it would return streamed nodes"
                         bp))))))))

(defun sa-check-modes (state)
  "Every template rule of every mode declared streamable=\"yes\" —
   including the rules of mode #all, which belong to each."
  (let ((streamable (loop for key being the hash-keys of (compile-state-modes state)
                            using (hash-value policy)
                          when (xslt-mode-policy-streamable policy) collect key)))
    (when streamable
      (dolist (tmpl (compile-state-templates state))
        (let ((mode (xslt-template-mode tmpl)))
          (when (and (xslt-template-pattern tmpl)
                     (or (eq mode :all) (member mode streamable)))
            (sa-check-template tmpl (if (eq mode :all) (first streamable) mode))))))))

(defun sa-streaming-parameter-binding (fn category)
  "XSLT 3.0 §19.8.5's `rules for references to the streaming parameter'
   for FN's CATEGORY, as the *STREAM-VARIABLE-POSTURES* entry: the
   parameter's symbol with the posture, sweep and U-type a reference
   has. NIL for an unclassified function, which has no streaming
   parameter. An undeclared type is item()*, which permits more than
   one node."
  (let ((params (xslt-function-params fn)))
    (unless (or (eq category :unclassified) (null params))
      (let* ((sym (car (first params)))
             (seq0 (sa-seq-type (cdr (first params))))
             (plural (or (null seq0) (sa-type-plural-p seq0)))
             (u0 (if seq0 (sa-type-u seq0) xeval::+node-kinds+)))
        (list (cons sym
                    (ecase category
                      (:absorbing (list :striding (if plural :consuming :motionless) u0))
                      ((:inspection :filter :shallow-descent :deep-descent)
                       (list :striding :motionless u0))
                      (:ascent (list :climbing :motionless u0)))))))))

(defun sa-check-function (fn)
  "XSLT 3.0 §10.3.5 / §19.8.5: XTSE3155 for a category on a function with
   no parameters; then the category's rules for the signature, for
   references to the streaming parameter, and for the body's
   type-adjusted posture and sweep with respect to the return type."
  (let ((category (sa-function-category fn))
        (params (xslt-function-params fn))
        (name (cl-xml-vocabularies/eqname:name-string (xslt-function-name fn))))
    (unless (eq category :unclassified)
      (when *sa-trace* (format *sa-trace* "~&FUNCTION ~a ~(~a~)~%" name category))
      (when (null params)
        (xslt-compile-error
         "XTSE3155 — xsl:function ~a has no xsl:param children but streamability=\"~a\""
         name (xslt-function-streamability fn)))
      (let* ((seq0 (sa-seq-type (cdr (first params))))
             ;; an undeclared type is item()*: more than one node
             (plural (or (null seq0) (sa-type-plural-p seq0)))
             (*sa-construct* (format nil "xsl:function ~a (streamability=\"~(~a~)\")"
                                     name category)))
        ;; every category but absorbing says so — ascent included, whose
        ;; own example writes element(para)* but whose XSLT30TS set
        ;; (su-ascent-902) refuses node()*
        (when (and plural (not (eq category :absorbing)))
          (sa-refuse "the declared type of its streaming parameter permits more than one node"))

        (progn
          (multiple-value-bind (bp bs bu)
              (let ((xeval::*stream-variable-postures*
                      (sa-streaming-parameter-binding fn category))
                    (xeval::*stream-variable-types* (sa-param-types params))
                    (xeval::*stream-declared-variable-types*
                      (append (sa-declared-types params) xeval::*stream-declared-variable-types*)))
                (sa-body (xslt-function-body fn) :posture :roaming :type xeval::+node-kinds+))
            (multiple-value-bind (p s) (sa-type-adjusted bp bs bu (xslt-function-return-type fn))
              (unless (ecase category
                        (:absorbing (and (eq p :grounded) (member s '(:motionless :consuming))))
                        (:inspection (and (eq p :grounded) (eq s :motionless)))
                        ;; a grounded body returns no streamed node at all,
                        ;; which every category's intent admits (§19.8.5.4's
                        ;; note: the function can also return atomic values;
                        ;; XSLT30TS su-filter-101)
                        (:filter (and (member p '(:striding :grounded)) (eq s :motionless)))
                        ;; the descent categories do NOT admit a grounded
                        ;; body: su-shallow-descent-902 refuses `sum($n)'
                        (:shallow-descent (and (eq p :striding) (member s '(:motionless :consuming))))
                        (:deep-descent (and (eq p :crawling) (member s '(:motionless :consuming))))
                        (:ascent (and (member p '(:climbing :grounded)) (eq s :motionless))))
                (sa-refuse "its body is ~(~a~) and ~(~a~), which the ~(~a~) category does not permit"
                           p s category)))))))))

(defun sa-check-functions (state)
  (let ((seen '()))
    (maphash (lambda (key fn)
               (declare (ignore key))
               (unless (member fn seen)
                 (push fn seen)
                 (sa-check-function fn)))
             (compile-state-user-functions state))))

(defun sa-check-attribute-sets (state)
  "XSLT 3.0 §10.2.3 / §19.8.6: every xsl:attribute of a streamable
   declaration motionless under a striding context; XTSE0730 for a
   use-attribute-sets reference to a set not declared streamable."
  (maphash
   (lambda (name decls)
     (dolist (d decls)
       (when (xslt-attribute-set-streamable d)
         (let ((*sa-construct* (format nil "xsl:attribute-set ~a"
                                       (cl-xml-vocabularies/eqname:name-string name))))
           (dolist (used (xslt-attribute-set-use-sets d))
             (unless (sa-attribute-set-declared-streamable-p used)
               (xslt-compile-error
                "XTSE0730 — xsl:attribute-set ~a specifies streamable=\"yes\" but uses ~a, which does not"
                (cl-xml-vocabularies/eqname:name-string name)
                (cl-xml-vocabularies/eqname:name-string used))))
           (with-sa-context (:striding xeval::+node-kinds+)
             (dolist (attr (xslt-attribute-set-attrs d))
               (multiple-value-bind (p s) (with-sa-outside (sa-instruction attr))
                 (declare (ignore p))
                 (unless (eq s :motionless)
                   (sa-refuse "one of its xsl:attribute instructions is ~(~a~), not motionless (XSLT 3.0 §19.8.6)"
                              s)))))))))
   (compile-state-attribute-sets state)))

(defun sa-check-accumulators (state)
  "XSLT 3.0 §18.2.9: motionless rule patterns; a grounded, motionless
   initial value (its context the document) and rule value (its context
   the matched node) — each type-adjusted with respect to the
   accumulator's declared type, since the function conversion rules
   atomize a node result (`if (@amount lt $value) then @amount else
   $value' under as=\"xs:double\", XSLT30TS accumulator-007s). $value
   carries that type for XSLT 3.0 §19.8.8.11's dynamic calls."
  (maphash
   (lambda (name acc)
     (when (xslt-accumulator-streamable acc)
       (let* ((as (xslt-accumulator-as-type acc))
              (*sa-construct* (format nil "xsl:accumulator ~a"
                                      (cl-xml-vocabularies/eqname:name-string name)))
              (xeval::*stream-variable-types*
                (let ((ty (sa-seq-type as)))
                  (if ty
                      (acons (cl-xml-vocabularies/eqname:name-symbol "value") ty
                             xeval::*stream-variable-types*)
                      xeval::*stream-variable-types*))))
         (flet ((grounded-motionless (source type what &optional phase)
                  (let ((o (with-sa-context (:striding type)
                             (let ((*sa-phase* phase)
                                   (xeval::*stream-accumulator-after-context* phase)
                                   (*sa-outside* (null phase)))
                               (sa-source-operand source :navigation)))))
                    (multiple-value-bind (p s)
                        (sa-type-adjusted (xeval::operand-posture o) (xeval::operand-sweep o)
                                          (xeval::operand-type o) as)
                      (unless (and (eq p :grounded) (eq s :motionless))
                        (sa-refuse "~a is ~(~a~) and ~(~a~), not grounded and motionless"
                                   what p s))))))
           (grounded-motionless (xslt-accumulator-initial-value acc) '(:document)
                                "its initial-value")
           (dolist (rule (xslt-accumulator-rules acc))
             (destructuring-bind (pattern phase source &optional capture) rule
               (unless (sa-pattern-motionless-p pattern)
                 (sa-refuse "the pattern ~a of an xsl:accumulator-rule is not motionless (XSLT 3.0 §19.8.10)"
                            (sa-pattern-source pattern)))
               ;; spec:xslt-streaming-40#streamability-of-accumulators “Streamable Accumulators”: in a phase="end" rule, either
               ;; capture="no" and the select is grounded and motionless, or
               ;; `The rule has capture="yes".' — no condition on its select
               ;; (X47c)
               (unless (and capture (eq phase :end))
                 (grounded-motionless source (sa-pattern-match-type pattern)
                                      (format nil "the ~(~a~) rule for ~a"
                                              phase (sa-pattern-source pattern))
                                      phase))))))))
   (compile-state-accumulators state)))

(defun %sa-streamable-source-document-p (x)
  "Does X hold, at any depth, an xsl:source-document or an
   xsl:merge-source with streamable=\"yes\"?"
  (and (consp x)
       (or (and (eq (car x) :source-document) (third x) t)
           (and (eq (car x) :merge) (listp (second x))
                (some (lambda (src) (and (consp src) (getf src :streamable))) (second x)))
           (loop for tail on x while (consp tail)
                 thereis (%sa-streamable-source-document-p (car tail))))))

(defun sa-check-source-documents (state)
  "A declared-streamable xsl:source-document may sit under any
   declaration; its rule checks it when the enclosing body is assessed,
   so every body that holds one is assessed under its own declaration's
   context (XSLT 3.0 §19.5: roaming). Template rules of streamable modes
   were assessed by SA-CHECK-MODES already."
  ;; PARAMS, the declaration's parameters, are in scope with their declared
  ;; types for the static type (XSLT 3.0 §19.1; internal record of 2026-12-06)
  (flet ((visit (ops &optional params)
           (when (%sa-streamable-source-document-p ops)
             (let ((xeval::*stream-declared-variable-types*
                     (append (sa-declared-types params) xeval::*stream-declared-variable-types*)))
               (sa-body ops :posture :roaming :type xeval::+node-kinds+)))))
    (dolist (tmpl (compile-state-templates state))
      (unless (and (xslt-template-pattern tmpl)
                   (or (eq (xslt-template-mode tmpl) :all)
                       (sa-mode-streamable-p (xslt-template-mode tmpl))))
        (visit (xslt-template-body tmpl) (xslt-template-params tmpl))))
    (maphash (lambda (name tmpl)
               (when *sa-trace* (format *sa-trace* "~&NAMED TEMPLATE ~a~%" name))
               (visit (xslt-template-body tmpl) (xslt-template-params tmpl)))
             (compile-state-named state))
    (let ((seen '()))
      (maphash (lambda (key fn) (declare (ignore key))
                 (unless (member fn seen)
                   (push fn seen)
                   (visit (xslt-function-body fn) (xslt-function-params fn))))
               (compile-state-user-functions state)))
    (dolist (g (compile-state-globals state))
      (let ((source (fourth g)))
        (when (and (consp source) (eq (car source) :rtf))
          (visit (second source)))))))

(defun %mark-group-clearing-invocations (x inside state)
  "Record in STATE's group-clearing table (made on the first mark) every
   invocation IR node in X that is INSIDE a declared-streamable
   construct — INSIDE from the start, or from a streamable
   xsl:source-document down."
  (when (consp x)
    (when (and inside
               (member (car x) '(:apply-templates :call-template :apply-imports :next-match)))
      (setf (gethash x (or (compile-state-group-clearing-invocations state)
                           (setf (compile-state-group-clearing-invocations state)
                                 (make-hash-table :test 'eq))))
            t))
    (let ((inside (or inside (and (eq (car x) :source-document) (third x) t))))
      (loop for tail on x while (consp tail)
            do (%mark-group-clearing-invocations (car tail) inside state)))))

(defun mark-group-clearing-invocations (state)
  "XSLT 3.0 §14.2.1 / §14.2.2: mark the invocation constructs contained
   in a declared-streamable construct, whose current group and current
   grouping key are absent in what they invoke — template rules of
   streamable modes (mode #all's among them when any mode is
   streamable), functions with a streamability category, streamable
   attribute sets, and streamable xsl:source-document instructions
   wherever they sit. Accumulators are not walked: their rules see no
   current group to clear (§14.2.2, \"initially absent\").

   Called by %COMPILE-STYLESHEET before CHECK-STREAMABILITY, so a
   stylesheet that takes the streaming fallback (§19.10) is marked too:
   the scope rule is static and holds whether or not the document is
   then read as a stream."
  (let ((streamable (loop for key being the hash-keys of (compile-state-modes state)
                            using (hash-value policy)
                          when (xslt-mode-policy-streamable policy) collect key)))
    (dolist (tmpl (compile-state-templates state))
      (let ((mode (xslt-template-mode tmpl)))
        (%mark-group-clearing-invocations
         (xslt-template-body tmpl)
         (and (xslt-template-pattern tmpl) streamable
              (or (eq mode :all) (member mode streamable)) t)
         state)))
    (maphash (lambda (name tmpl) (declare (ignore name))
               (%mark-group-clearing-invocations (xslt-template-body tmpl) nil state))
             (compile-state-named state))
    (maphash (lambda (key fn) (declare (ignore key))
               (%mark-group-clearing-invocations
                (xslt-function-body fn) (not (eq (sa-function-category fn) :unclassified)) state))
             (compile-state-user-functions state))
    (maphash (lambda (name decls) (declare (ignore name))
               (dolist (d decls)
                 (%mark-group-clearing-invocations
                  (xslt-attribute-set-attrs d) (xslt-attribute-set-streamable d) state)))
             (compile-state-attribute-sets state))
    (dolist (g (compile-state-globals state))
      (%mark-group-clearing-invocations (fourth g) nil state))
    state))

(defun check-streamability (state)
  "XSLT 3.0 §19.10 @xtse3430-refusal: refuse the package (XTSE3430) when a construct
   declared streamable is not guaranteed-streamable — template rules of
   streamable modes (§6.6.4), stylesheet functions with a streamability
   category (§19.8.5, and XTSE3155 for one with no parameters),
   attribute sets (§10.2.3, XTSE0730 beside it), accumulators
   (§18.2.9) and xsl:source-document instructions (§18.1). Runs at the
   end of %COMPILE-STYLESHEET, once every component stands."
  (let ((*sa-state* state)
        (xeval::*stream-user-function-rule* #'sa-user-function-call)
        (xeval::*stream-type-declines* nil)
        (xeval::*stream-variable-postures* nil)
        (xeval::*stream-variable-types* nil)
        ;; every global's declared type (XSLT 3.0 §19.1)
        (xeval::*stream-declared-variable-types* (sa-global-declared-types state))
        ;; XSLT 3.0 §19.10's @processor-extensions processor extensions, on for the XSLT level
        (xeval::*stream-extensions* t)
        (*sa-in-fork* nil)
        (*sa-iterate-params* nil)
        (*sa-enclosing-group-posture* nil)
        (*sa-construct* nil))
    (sa-check-modes state)
    (sa-check-functions state)
    (sa-check-attribute-sets state)
    (sa-check-accumulators state)
    (sa-check-source-documents state)
    state))
