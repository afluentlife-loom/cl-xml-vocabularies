;;;; src/xquery-update/eval.lisp — the XQuery Update Facility 3.0's
;;;; expressions (XQUF 3.0 §5), and the snapshot a query is (XQUF 3.0 §2.5).
;;;;
;;;; Each basic updating expression evaluates its operands, checks them as
;;;; its section says, adds its primitives to the pending update list in
;;;; force (pul.lisp) and returns the empty sequence. Where a section says an
;;;; operand is evaluated `as though it were' part of a constructor — the
;;;; insertion sequence (XQUF 3.0 §5.1, Rule 1e of XQuery 3.0 §3.9.1.3), a
;;;; new name (XQUF 3.0 §5.4, the computed constructors' name expressions), a
;;;; replacement value (XQUF 3.0 §5.3.2, a text node constructor's content) —
;;;; the engine's own
;;;; constructor is asked, over the operand's value, so the rules are the
;;;; constructors' and are written once.

(in-package #:cl-xml-vocabularies/xquery)

(defun xquf-variable (name)
  "A variable name no query can write (`%' is no NCName character), for the
   values this file hands to the engine's own constructors."
  (intern (format nil "%xquf-~a" name) dom:*no-namespace-package*))

(defun eval-with-values (ir env &rest bindings)
  "IR evaluated in ENV with each (NAME VALUE) of BINDINGS bound to
   XQUF-VARIABLE NAME."
  (let ((env env))
    (loop for (name value) on bindings by #'cddr
          do (setf env (eval:env-bind-variable env (xquf-variable name) value)))
    (eval-form ir env)))

(defun as-items (value)
  (if (listp value) value (list value)))

(defun xquf-node-kind (node)
  (and (dom:node-p node) (dom:node-type node)))

(defun insertion-sequence (value env)
  "XQUF 3.0 §5.1: `SourceExpr is evaluated as though it were an enclosed
   expression in an element constructor … If the insertion sequence contains
   a document node, the document node is replaced in the insertion sequence
   by its children. If the insertion sequence contains an attribute node
   following a node that is not an attribute node, a type error is raised
   [err:XUTY0004].' The order is checked on VALUE as evaluated (XUTY0004,
   not the constructor's XQTY0024); the content is then an element
   constructor's, whose attributes and children are $alist and $clist.
   Answers (VALUES ALIST CLIST)."
  (let ((items (as-items value))
        (seen-other nil)
        (names '()))
    (dolist (item items)
      (if (eq (xquf-node-kind item) :attribute)
          (progn
            (when seen-other
              (eval::eval-error :XUTY0004 "the insertion sequence holds an attribute after a node that is not one"))
            ;; two attributes of one name would break XDM's constraint once
            ;; inserted, which XQUF 3.0 §8.2.3 says is XUDY0021 — not the
            ;; constructor's XQDY0025, which no constructor in the query raised
            (let ((name (node-expanded-name item)))
              (when (member name names :test #'equal)
                (eval::eval-error :XUDY0021 "the insertion sequence holds two attributes named ~a" (cdr name)))
              (push name names)))
          (setf seen-other t)))
    (let ((holder (first (as-items (eval-with-values
                                    '(:element :name "insertion" :attrs nil
                                      :content ((:variable no-ns::|%xquf-content|)))
                                    env "content" items)))))
      ;; …and the attributes as evaluated, whose names the constructor's
      ;; namespace fixup may have re-prefixed (REFUSE-CONFLICTING-BINDINGS
      ;; asks these)
      (values (dom:attributes holder) (dom:child-nodes holder)
              (remove :attribute items :key #'xquf-node-kind :test-not #'eq)))))

(defun refuse-conflicting-bindings (attributes holder)
  "XQUF 3.0 §5.1 (and §5.3.1 for a replaced attribute): `No attribute node
   in $alist may have a QName whose implied namespace binding conflicts
   with a namespace binding in the \"namespaces\" property of [HOLDER]
   [err:XUDY0023]. Multiple attribute nodes in $alist may not have QNames
   whose implied namespace bindings conflict with each other
   [err:XUDY0024].' An unprefixed attribute name implies no binding."
  (let ((implied '()))
    (dolist (a attributes)
      (destructuring-bind (prefix local uri) (attribute-name-parts a)
        (declare (ignore local))
        (when (plusp (length prefix))
          (let ((bound (and holder (dom::namespace-uri-for-prefix holder prefix))))
            (when (and bound (string/= bound uri))
              (eval::eval-error :XUDY0023 "attribute prefix ~a binds ~a where the element binds ~a"
                                prefix uri bound)))
          (let ((other (assoc prefix implied :test #'string=)))
            (when (and other (string/= (cdr other) uri))
              (eval::eval-error :XUDY0024 "two attributes bind prefix ~a to ~a and ~a"
                                prefix (cdr other) uri)))
          (push (cons prefix uri) implied))))))

(defun single-target (value)
  "The one node of a target expression's VALUE, NIL for the empty sequence
   (the caller raises XUDY0027), :many otherwise."
  (let ((items (as-items value)))
    (cond ((null items) nil)
          ((and (null (rest items)) (dom:node-p (first items))) (first items))
          (t :many))))

(defun eval-xquf-insert (ir env)
  "XQUF 3.0 §5.1 Insert."
  (destructuring-bind (position source target-ir) (rest ir)
    (multiple-value-bind (alist clist written) (insertion-sequence (eval-form source env) env)
      (let* ((into (member position '(:into :as-first :as-last)))
             (target (single-target (eval-form target-ir env))))
        ;; `If the result is an empty sequence, [err:XUDY0027] is raised.'
        (unless target
          (eval::eval-error :XUDY0027 "the target of an insert expression is the empty sequence"))
        (if into
            ;; `the result must be a single element or document node'
            (unless (member (xquf-node-kind target) '(:element :document))
              (eval::eval-error :XUTY0005 "the target of insert … into is not a single element or document node"))
            (progn
              ;; `a single element, text, comment, or processing instruction node'
              (unless (member (xquf-node-kind target) '(:element :text :comment :processing-instruction))
                (eval::eval-error :XUTY0006 "the target of insert … before or after is not a single element, text, comment or processing-instruction node"))
              (unless (dom:parent-node target)
                (eval::eval-error :XUDY0029 "the target of insert … before or after has no parent"))))
        (when alist
          (if into
              ;; `$target must be an element node [err:XUTY0022]'
              (unless (eq (xquf-node-kind target) :element)
                (eval::eval-error :XUTY0022 "attributes are inserted into a document node"))
              ;; `parent($target) must be an element node [err:XUDY0030]'
              (unless (eq (xquf-node-kind (dom:parent-node target)) :element)
                (eval::eval-error :XUDY0030 "attributes are inserted before or after a child of a document node"))))
        (when alist
          (refuse-conflicting-bindings written (if into target (dom:parent-node target)))
          (add-update-primitive :insert-attributes (if into target (dom:parent-node target))
                                :content alist))
        (when clist
          (add-update-primitive (ecase position
                                  (:into :insert-into) (:as-first :insert-into-as-first)
                                  (:as-last :insert-into-as-last)
                                  (:before :insert-before) (:after :insert-after))
                                target :content clist))
        nil))))

(defun attached-node-p (node)
  "Has NODE a parent? One step of the parent axis, never a walk."
  (and (dom:parent-node node) t))

(defun eval-xquf-delete (ir env)
  "XQUF 3.0 §5.2 Delete: `The result must be a sequence of zero or more
   nodes; otherwise a type error is raised [err:XUTY0007]. … If any node in
   $tlist has no parent, it is removed from $tlist'."
  (let ((items (as-items (eval-form (second ir) env))))
    (unless (every #'dom:node-p items)
      (eval::eval-error :XUTY0007 "the target of a delete expression is not a sequence of nodes"))
    (dolist (node (remove-if-not #'attached-node-p items) nil)
      (add-update-primitive :delete node))))

(defun replace-target (value)
  "The target of a replace expression (XQUF 3.0 §5.3.1, §5.3.2): XUDY0027
   for the empty sequence, XUTY0008 unless a single element, attribute,
   text, comment or processing instruction node."
  (let ((target (single-target value)))
    (unless target
      (eval::eval-error :XUDY0027 "the target of a replace expression is the empty sequence"))
    (unless (member (xquf-node-kind target) '(:element :attribute :text :comment :processing-instruction))
      (eval::eval-error :XUTY0008 "the target of a replace expression is not a single element, attribute, text, comment or processing-instruction node"))
    target))

(defun eval-xquf-replace-node (ir env)
  "XQUF 3.0 §5.3.1 Replacing a Node."
  (destructuring-bind (target-ir with) (rest ir)
    (multiple-value-bind (alist clist written) (insertion-sequence (eval-form with env) env)
      (let ((target (replace-target (eval-form target-ir env))))
        (unless (dom:parent-node target)
          (eval::eval-error :XUDY0009 "the target of a replace expression has no parent"))
        (if (eq (xquf-node-kind target) :attribute)
            ;; `$rlist must consist exclusively of zero or more attribute
            ;; nodes [err:XUTY0011]'
            (progn
              (when clist
                (eval::eval-error :XUTY0011 "an attribute is replaced by nodes that are not attributes"))
              (refuse-conflicting-bindings written (dom:parent-node target)))
            ;; `… element, text, comment, or processing instruction nodes
            ;; [err:XUTY0010]'
            (when alist
              (eval::eval-error :XUTY0010 "a node that is not an attribute is replaced by attributes")))
        (add-update-primitive :replace-node target :content (if alist alist clist))
        nil))))

(defun eval-xquf-replace-value (ir env)
  "XQUF 3.0 §5.3.2 Replacing the Value of a Node: the new value is `the
   content expression of a text node constructor'."
  (destructuring-bind (target-ir with) (rest ir)
    (let* ((text (first (as-items (eval-with-values
                                   '(:text (:variable no-ns::|%xquf-value|))
                                   env "value" (as-items (eval-form with env))))))
           (target (replace-target (eval-form target-ir env))))
      (if (eq (xquf-node-kind target) :element)
          (add-update-primitive :replace-element-content target :content (and text (list text)))
          (let ((string (if text (dom:string-value text) "")))
            ;; `If $target is a comment node, and $string contains two
            ;; adjacent hyphens or ends with a hyphen, a dynamic error is
            ;; raised [err:XQDY0072]. If $target is a processing instruction
            ;; node, and $string contains the substring "?>", a dynamic error
            ;; is raised [err:XQDY0026].'
            (case (xquf-node-kind target)
              (:comment
               (when (or (search "--" string)
                         (and (plusp (length string)) (char= (char string (1- (length string))) #\-)))
                 (eval::eval-error :XQDY0072 "a comment's new value holds `--' or ends with `-'")))
              (:processing-instruction
               (when (search "?>" string)
                 (eval::eval-error :XQDY0026 "a processing instruction's new value holds `?>'"))))
            (add-update-primitive :replace-value target :value string)))
      nil)))

(defun eval-xquf-rename (ir env)
  "XQUF 3.0 §5.4 Rename: the new name is `the result of evaluating
   NewNameExpr as though it were the name expression of a computed element
   constructor' (an attribute's, a processing instruction's), so the
   constructor is asked and its node's name read."
  (destructuring-bind (target-ir name-ir) (rest ir)
    (let ((target (single-target (eval-form target-ir env)))
          (name (as-items (eval-form name-ir env))))
      (unless target
        (eval::eval-error :XUDY0027 "the target of a rename expression is the empty sequence"))
      (unless (member (xquf-node-kind target) '(:element :attribute :processing-instruction))
        (eval::eval-error :XUTY0012 "the target of a rename expression is not a single element, attribute or processing-instruction node"))
      (let* ((named (first (as-items
                            (eval-with-values
                             (ecase (xquf-node-kind target)
                               (:element '(:element :name (:variable no-ns::|%xquf-name|)
                                           :attrs nil :content nil))
                               (:attribute '(:attribute :name (:variable no-ns::|%xquf-name|)
                                             :value nil))
                               (:processing-instruction
                                '(:pi :target (:variable no-ns::|%xquf-name|) :data nil)))
                             env "name" name))))
             (parts (if (eq (xquf-node-kind target) :processing-instruction)
                        (list "" (dom:local-name named) "")
                        (attribute-name-parts named))))
        ;; XUDY0023: the new name's binding against the target's (an
        ;; attribute's parent's) in-scope namespaces
        (destructuring-bind (prefix local uri) parts
          (declare (ignore local))
          ;; `If the namespace binding of $QName conflicts with any namespace
          ;; binding in the namespaces property of $target' (an attribute's
          ;; parent's), XUDY0023. An unprefixed attribute name binds nothing
          ;; (XQUF 3.0 §1.1: `its implied namespace binding is not added'); an
          ;; element name's implied binding is its prefix, `or absence
          ;; thereof', with its URI, `or absence thereof' (XQUF 3.0 §1.1), so an
          ;; unprefixed name in no namespace conflicts with a default binding
          ;; to a URI. Until internal record of 2026-11-16 that name was let through, read by
          ;; XQUF 3.0 §8.1.11 upd:rename's `removing the binding (if any) for
          ;; the empty prefix' — a primitive's effect, which XQUF 3.0 §5.4's
          ;; check precedes.
          (let ((holder (if (eq (xquf-node-kind target) :attribute) (dom:parent-node target) target)))
            (when (and holder (not (eq (xquf-node-kind target) :processing-instruction))
                       (or (plusp (length prefix))
                           (eq (xquf-node-kind target) :element)))
              (let ((bound (dom::namespace-uri-for-prefix holder prefix)))
                (when (and bound (plusp (length bound)) (string/= bound uri))
                  (eval::eval-error :XUDY0023 "renaming binds prefix ~a to ~a where ~a is bound"
                                    prefix uri bound))))))
        (add-update-primitive :rename target :value parts)
        nil))))

(defun eval-xquf-invoke-updating (ir env)
  "XQUF 3.0 §5.5 Dynamic Updating Function Invocation: `evaluated like a
   dynamic function invocation, as specified in Section 3.2.2 Dynamic
   Function Call XQ30' — whatever the function's body adds goes to the
   pending update list in force. XQuery 3.0's text is not tracked; XQuery
   3.1 §3.1.5.1, its successor: `If this yields a sequence consisting of a
   single function with the same arity as the arity of the ArgumentList,
   let F denote that function. Otherwise, a type error is raised
   [err:XPTY0004].' — spec:xquery-40#id-eval-dynamic-function-call
   “Evaluating Dynamic Function Calls” lists `A dynamic function call can
   now be applied to a sequence of functions' among its changes in 4.0,
   so it is not the call XQUF defers to.
   The PrimaryExpr is evaluated here and anything but one item refused;
   the one item is the core's dynamic call's (its arity, its kind). Until
   internal record of 2026-11-16 the core's 4.0 call took `($f, $f)' function by function.
   EVAL::APPLY-DYNAMIC-CALL is called directly, past EVAL-FILTER's dynamic
   call arm and its XUDY0038 (EVAL::REFUSE-UPDATING-DYNAMIC-CALL): XQUF 3.0
   §5.5 `can invoke either an updating function or a simple function'.
   Until internal record of 2026-11-17 it went through a :filter of its own, which had no
   refusal to pass."
  (destructuring-bind (function arguments) (rest ir)
    (let ((items (eval::as-sequence (eval-form function env))))
      (unless (and items (null (rest items)))
        (eval::eval-error :XPTY0004 "invoke updating's PrimaryExpr is ~d items, not a single function"
                          (length items)))
      (let ((result (eval::apply-dynamic-call (first items) arguments env)))
        ;; a singleton is its item, as EVAL-FILTER answers it
        (if (and (consp result) (null (cdr result))) (car result) result)))))

(defun copy-for-modify (node env)
  "XQUF 3.0 §5.6: `A new copy is made of $node and all nodes that have $node
   as an ancestor … The parent property of the copy of $node is set to
   empty. … For a copied element node, the type-name property is set to
   xs:untyped … If copy-namespaces mode in the static context specifies
   preserve, all in-scope-namespaces of the original element are retained
   in the new copy. If copy-namespaces mode specifies no-preserve, the new
   copy retains only those in-scope namespaces of the original element that
   are used in the names of the element and its attributes.' Those are the
   rules XQuery's constructors copy content by under `construction strip'
   (XQuery 3.1 §3.9.1.3), so a document or element is copied by one —
   `document { $node }' — and an element then taken out of it parentless,
   as fn:copy-of takes one (FN::%COPY-OF-NODE, a fresh piece document,
   which is what the PD- edits act on). A namespace node is the computed
   namespace constructor's (internal record of 2026-11-16); any other node is fn:copy-of's, a
   zero-length text node's included (XQUF 3.0 §5.6 Copy Modify: `Each copied
   node receives a new node identity'): fn:copy-of answered that one itself
   until internal record of 2026-12-06, and a branch of its own made it by the computed text
   constructor (internal record of 2026-12-05), removed by internal record of 2026-12-06 (decision of 2026-12-06) once
   FN::%COPY-OF-NODE made the copy. So every copy is a new node, which
   EVAL-XQUF-MODIFY's application without a checkpoint rests on.

   XQUF 3.0 §5.6 sets the copy's properties: `the nilled, is-id, and
   is-idrefs properties are set to false … For a copied attribute node …
   the is-idrefs property is set to false. The is-id property is set to
   true if the qualified name of the attribute node is xml:id' —
   upd:setToUntyped's properties, so each copy is given them by
   SET-TO-UNTYPED (QT4 upd/ id-transform-expr-045 … -048, 2026-10-24).
   XQuery 3.1 §3.9.1.3's strip sets the same (`Its nilled, is-id, and
   is-idrefs properties are set to false'), which the constructor's copy
   has done since internal record of 2026-11-21; until then this docstring said strip kept
   them, the piece builder's rule for XSLT 3.0 §25.4."
  (let ((copy (case (xquf-node-kind node)
                ((:document :element)
                 (let* ((doc (first (as-items
                                     (let ((*construction-mode* :strip))
                                       (eval-with-values
                                        '(:document :content ((:variable no-ns::|%xquf-copied|)))
                                        env "copied" (list node)))))))
                   (if (eq (xquf-node-kind node) :document)
                       doc
                       (cl-xml-vocabularies/fn::%copy-of-node
                        (find :element (dom:child-nodes doc) :key #'dom:node-type)))))
                ;; `Each copied node receives a new node identity' — and
                ;; fn:copy-of's builder makes no copy of a namespace node,
                ;; answering the node itself (internal record of 2026-11-16): the computed
                ;; namespace constructor makes the new one, of its name and
                ;; value
                (:namespace
                 (let ((prefix (dom:local-name node)))
                   (first (as-items
                           (eval-with-values
                            (namespace-constructor
                             '(:variable no-ns::|%xquf-uri|)
                             :prefix-expr (and (plusp (length prefix))
                                               '(:variable no-ns::|%xquf-prefix|)))
                            env "uri" (dom:string-value node) "prefix" prefix)))))
                (t (cl-xml-vocabularies/fn::%copy-of-node node)))))
    (case (xquf-node-kind copy)
      ((:element :attribute) (set-to-untyped copy))
      (:document (dolist (c (dom:child-nodes copy))
                   (when (eq (dom:node-type c) :element) (set-to-untyped c)))))
    copy))

(defun eval-xquf-copy (ir env)
  "A copy clause's binding (XQUF 3.0 §5.6, Step 1): `The result of
   evaluating the source expression must be a single node [err:XUTY0013].
   Let $node be this single node. A new copy is made of $node'."
  (let ((node (single-target (eval-form (second ir) env))))
    (unless (dom:node-p node)
      (eval::eval-error :XUTY0013 "a copy clause's source is not a single node"))
    (list (copy-for-modify node env))))

(defun eval-xquf-modify (ir env)
  "A copy modify's modify and return clauses (XQUF 3.0 §5.6, Steps 2 and
   3), its copies the values of COPY-VAR-REFS."
  (destructuring-bind (copy-refs modify return) (rest ir)
    (let ((copies (loop for ref in copy-refs append (as-items (eval-form ref env)))))
      (multiple-value-bind (ignored primitives schemas)
          (call-collecting-updates (lambda () (eval-form modify env)))
        (declare (ignore ignored))
        (dolist (p primitives)
          ;; `If $pul contains a upd:put update primitive, a dynamic error
          ;; is raised [err:XUDY0037].'
          (when (eq (up-kind p) :put)
            (eval::eval-error :XUDY0037 "the modify clause calls fn:put"))
          ;; `If the target node of any update primitive in $pul is a node
          ;; that was not newly created in Step 1, a dynamic error is raised
          ;; [err:XUDY0014].'
          (unless (member (dom:root (up-target p)) copies :key #'dom:root)
            (eval::eval-error :XUDY0014 "the modify clause updates a node the copy clause did not create")))
        ;; `Let $revalidation-mode be the value of the revalidation mode in
        ;; the static context of the library or main module containing the copy modify expression, and $inherit-namespaces
        ;; be the value of inherit-namespaces in the static context of the
        ;; copy modify expression' — the modes its module's stamps bind
        ;; (*REVALIDATION-MODE*, internal record of 2026-11-23). No checkpoint: the refusal
        ;; above leaves every target in a copy, and each copy is a new
        ;; node (COPY-FOR-MODIFY), so a failed application leaves only
        ;; copies nothing outside this expression holds (internal record of 2026-12-05)
        (apply-updates primitives
                       :inherit-namespaces (eq (second *copy-namespaces-mode*) :inherit)
                       :revalidation *revalidation-mode*
                       :schemas schemas
                       :checkpoint nil))
      ;; `During evaluation of the return clause, changes applied to copied
      ;; nodes by the preceding step are visible.'
      (eval-form return env))))

(defun eval-xquf-focus (ir env)
  "Transform with's `$v!(U)' (XQUF 3.0 §5.7): MODIFY evaluated with the
   copy $v as its focus, as EVAL::EVAL-SIMPLE-MAP sets one."
  (destructuring-bind (ref modify) (rest ir)
    (let ((copy (first (as-items (eval-form ref env)))))
      (cl-xml-vocabularies/fn:with-xpath-context
          (:context-item copy :context-position 1 :context-size 1)
        (eval-form modify (eval::%make-environment
                           :variables (eval::environment-variables env)
                           :context-item copy
                           :static (eval::environment-static env)))))))

(defun eval-xquf-revalidation (ir env)
  "A module's revalidation-mode stamp, (:revalidation MODE INNER), written
   by XQ::MODULE-EXPRESSION-STAMP from its revalidation declaration (XQUF
   3.0 §4.1: it `sets the revalidation mode in the static context of the
   module'): *REVALIDATION-MODE* bound to MODE over INNER, evaluated
   through EVAL-FORM as XQ::EVAL-MODULE-STAMP evaluates the core's stamps.
   The facility's own IR head, since only its reader writes the setter
   (internal record of 2026-11-23)."
  (destructuring-bind (mode inner) (rest ir)
    (let ((*revalidation-mode* mode))
      (eval-form inner env))))

(defun eval-xquf-try (ir env)
  "A try/catch (XQUF 3.0 §7.5): `The TryTargetExpr is evaluated, resulting
   in a pending update list or raising an error. If a pending update list is
   returned, it is checked for compatibility using upd:compatibilityCheck,
   which may also raise an error. If an error has not been raised, the
   result of the try/catch expression is the XDM instance and pending update
   list returned by it. However if it raises an error the result of the
   try/catch expression is the XDM instance and pending update list
   returned by executing the CatchClause matching the error'. Inside a
   snapshot the try clause is EVAL-XQUF-TRY-CLAUSE's, inside EVAL-TRY's
   handler, so an error raised by it or by its check is the catch clauses'
   to match and its updates go with it; a catch clause adds to the list in
   force. Outside a snapshot it is EVAL-TRY's alone. Registered for :try at
   this file's foot, over src/xquery/eval.lisp's EVAL-TRY: every :try
   reaches the IR extension table, EVAL-FORM having no arm for one."
  (if *pending-update-list*
      (eval-try (list* :try (list :xquf-try-clause (second ir)) (cddr ir)) env)
      (eval-try ir env)))

(defun eval-xquf-try-clause (ir env)
  "The try clause of EVAL-XQUF-TRY: its own pending update list, checked by
   upd:compatibilityCheck (the revision log: `Raising upd:mergeUpdate
   related errors is required at the end of a try clause') and merged into
   the list in force (upd:mergeUpdates) only once it has returned."
  (multiple-value-bind (value primitives)
      (call-collecting-updates (lambda () (eval-form (second ir) env)))
    (compatibility-check primitives)
    (dolist (p primitives value)
      (push p (car *pending-update-list*)))))

;;; ------------------------------------------------------------------
;;; fn:put (XQUF 3.0 §6.1) — its write trust is EXPath File's,
;;; DOM:*TRUST-EXPATH-FILE* (APPLY-PUT; internal record of 2026-11-09)

(defun fn-put-name-p (name)
  "Does a static call's function NAME IR name fn:put? By its expanded
   QName (XQ::FUNCTION-NAME-EXPANDED, in the statically known namespaces in
   force): XQuery 3.1 §3.1.5.1 Evaluating Static and Dynamic Function
   Calls, `Using the expanded QName corresponding to FC's EQName, and the
   arity of FC's ArgumentList, the corresponding function is looked up'.
   Until internal record of 2026-11-18 (decision of 2026-11-18) by spelling, the string \"put\" or
   (:qfunc \"fn\" \"put\"), so fn:put written
   Q{http://www.w3.org/2005/xpath-functions}put, or under another prefix
   bound to that namespace, was XPST0017."
  (multiple-value-bind (uri local) (function-name-expanded name)
    (and (equal uri "http://www.w3.org/2005/xpath-functions") (equal local "put"))))

(defun fn-put-resolver (name arity)
  "fn:put#2 and fn:put#3 while the facility is on — the one built-in XQUF
   3.0 adds, `an updating function' (§6.1) — as the declared-function
   channel's resolver shape: (values ENTRY found-p), registered on the
   optional extensions' channel (EVAL:REGISTER-EXTENSION-FUNCTION-PROVIDER,
   2026-10-24)."
  (if (and (member arity '(2 3))
           (member :xquery-update eval::*loaded-extensions*)
           (fn-put-name-p name))
      (values :fn-put t)
      (values nil nil)))

(defun fn-put-applier (entry arg-irs env)
  "fn:put($node, $uri[, $params]) (XQUF 3.0 §6.1), a static call: its
   arguments evaluated, the node judged before the URI is evaluated — the
   order of an expression's errors is the implementation's (XPath 3.1
   §2.3.4) — by FN-PUT-NODE and FN-PUT-URI, which fn:put#2 and #3's
   function items share (FN-PUT-ITEM); fn:put#3's $params evaluated last
   and carried on the primitive (FN-PUT-URI)."
  (declare (ignore entry))
  (let ((node (fn-put-node (eval-form (first arg-irs) env))))
    (fn-put-uri node (eval-form (second arg-irs) env) env
                (and (third arg-irs) (eval-form (third arg-irs) env)))))

(defun fn-put-node (value)
  "fn:put's $node (XQUF 3.0 §6.1): `If $node is not a document node or an
   element node, and the implementation does not support fn:put on the
   given node kind, a dynamic error is raised [err:FOUP0001].' This
   processor puts documents and elements."
  (let ((node (single-target value)))
    (unless (member (xquf-node-kind node) '(:document :element))
      (eval::eval-error :FOUP0001 "fn:put stores a document or an element node"))
    node))

(defun fn-put-uri (node value env &optional params)
  "fn:put's $uri (XQUF 3.0 §6.1): `If $uri is not a valid lexical
   representation of the xs:anyURI type, a dynamic error is raised
   [err:FOUP0002]. If $uri is a relative URI reference, it is resolved
   relative to the value of the base URI property in the static context.'
   The result is `an empty XDM instance and a pending update list
   containing … upd:put($node,$uri,$params)' — PARAMS, fn:put#3's $params
   as evaluated (NIL for fn:put#2, `equivalent to passing an
   output:serialization-parameters element with no child elements'), the
   primitive's CONTENT, which APPLY-PUT serializes by. Until internal record of 2026-11-21
   $params was dropped here."
  (let* ((uri (as-items value))
         (string (and (= 1 (length uri)) (stringp (xt:unwrap (first uri)))
                      (xt:unwrap (first uri))))
         (resolved (and string
                        (handler-case
                            (xt:unwrap (first (as-items
                                               (eval-with-values
                                                '(:call (:qfunc "fn" "resolve-uri")
                                                  (:variable no-ns::|%xquf-uri|))
                                                env "uri" (list string)))))
                          (error () nil)))))
    (unless resolved
      (eval::eval-error :FOUP0002 "~s is not a valid xs:anyURI" string))
    (add-update-primitive :put node :value resolved :content (as-items params))))

(defun fn-put-item (entry name arity env)
  "The ITEM-MAKER of fn:put's provider: the function item fn:put#2 or #3
   denotes (EVAL::RESOLVE-DECLARED-FUNCTION-ITEM). XQUF 3.0 §6.1 declares
   `fn:put($node as node(), $uri as xs:string)' and the three-argument
   form, and `fn:put is an updating function' — so the item is annotated
   %updating, and its body is the static call's (FN-PUT-NODE, FN-PUT-URI),
   the reference's ENV resolving a relative $uri. XQUF 3.0 §5.5's own example is
   `let $f := fn:put#2 return invoke updating $f(<newnode/>,\"newnode.xml\")'.
   Until internal record of 2026-11-16 the provider had no ITEM-MAKER, and fn:put#2 was
   XPST0017."
  (declare (ignore entry name))
  (cl-xml-vocabularies/fn:make-xpath-function-item
   :name (cl-xml-vocabularies/fn:make-xpath-qname "http://www.w3.org/2005/xpath-functions" "put" "fn")
   :arity arity :param-types nil :return-type nil
   :annotations (list (list (cl-xml-vocabularies/fn:make-xpath-qname "http://www.w3.org/2012/xquery" "updating" "")))
   :updating t
   :body (lambda (&rest args)
           (fn-put-uri (fn-put-node (first args)) (second args) env (third args))
           nil)))

;; on the optional extensions' channel, not the declared one: fn:put names no
;; built-in, so it is asked only where a call has resolved to none, and a
;; built-in call pays nothing for it — on the declared channel, which every
;; call asks, its row cost fn-string 1.5% (2026-10-24, afl-pt P1)
(eval:register-extension-function-provider :xquery-update #'fn-put-resolver #'fn-put-applier #'fn-put-item)

(defun put-text (p)
  "upd:put (XQUF 3.0 §8.1.12) P staged: (PATH . TEXT), the node `stored to
   the location specified by $uri' — a file: URI or a path — serialized,
   when DOM:*TRUST-EXPATH-FILE* admits the path; refused otherwise,
   FODC0016 (DOM:REFUSE-UNTRUSTED-PATH). ONE write-trust cell: EXPath
   File's, NIL (the default) refusing every write, T admitting any, a
   directory admitting a path within it (`..' and links resolved). Until
   internal record of 2026-11-09 (review decision of 2026-11-09, B-F6) fn:put had its own boolean,
   *FILE-WRITE-TRUST*, deaf to EXPath File's cell and with no root.
   Serialized by fn:serialize with the primitive's $params (its CONTENT,
   FN-PUT-URI): XQUF 3.0 §6.1, `An implementation that serializes $node
   during storage MUST use the serialization parameters', and `should raise
   a dynamic error if setting the serialization parameters produces a
   serialization error' — fn:serialize's own. Until internal record of 2026-11-21 every put was
   serialized with none. Nothing is written here: APPLY-UPDATES stages
   every put of its list before it writes any (WRITE-PUT-TEXTS, internal record of 2026-11-21)."
  (let* ((uri (up-value p))
         (path (if (and (> (length uri) 5) (string-equal "file:" uri :end2 5))
                   (cl-xml-vocabularies/fn::parse-file-uri uri)
                   uri)))
    (dom:refuse-untrusted-path dom:*trust-expath-file* path "fn:put" 'dom:*trust-expath-file*)
    (cons path
          (xt:unwrap
           (first (as-items (eval-with-values
                             '(:call (:qfunc "fn" "serialize")
                               (:variable no-ns::|%xquf-node|)
                               (:variable no-ns::|%xquf-params|))
                             eval:*environment* "node" (list (up-target p))
                             "params" (up-content p))))))))

(defun write-put-texts (staged)
  "Write STAGED, PUT-TEXT's (PATH . TEXT) pairs: each TEXT to a temporary
   sibling of its PATH first, and only once every one is written is each
   renamed into place — so a write that fails (a directory that cannot be
   made, a full disk) removes the temporaries and leaves every PATH as it
   was, and APPLY-UPDATES rolls its edits back (internal record of 2026-11-21). A rename that
   fails after another has succeeded is not undone: XQUF 3.0 §8.2.3,
   `Propagation of XDM changes to an underlying persistent store is beyond
   the scope of this specification'."
  (let ((written '()))
    (handler-bind ((error (lambda (e)
                            (declare (ignore e))
                            (dolist (w written) (ignore-errors (delete-file (car w)))))))
      (dolist (s staged)
        (let* ((path (pathname (car s)))
               (temporary (make-pathname :name (format nil ".~a.put-~36r" (pathname-name path)
                                                       (random (expt 36 6)))
                                         :defaults path)))
          (ensure-directories-exist path)
          (with-open-file (out temporary :direction :output :if-exists :supersede
                                         :external-format :utf-8)
            (push (cons temporary path) written)
            (write-string (cdr s) out)))))
    (loop for (temporary . path) in (reverse written)
          do (uiop:rename-file-overwriting-target temporary path))))

(defun apply-put (p)
  "upd:put (XQUF 3.0 §8.1.12) P alone: staged (PUT-TEXT) and written
   (WRITE-PUT-TEXTS). APPLY-UPDATES stages every put of its list before it
   writes any (internal record of 2026-11-21)."
  (write-put-texts (list (put-text p))))

(defun update-list-size (primitives)
  "A pending update list's SIZE, what the host's limit is held to (the
   port's list_size): its PRIMITIVES and every node their content carries —
   each node, its attributes and its descendants. A put's content is its
   serialization parameters, no node."
  (labels ((nodes-in (x)
             (if (and (dom:node-p x) (member (dom:node-type x) '(:element :document)))
                 (+ 1 (length (dom:attributes x))
                    (loop for c in (dom:child-nodes x) sum (nodes-in c)))
                 (if (dom:node-p x) 1 0))))
    (loop for p in primitives
          sum (1+ (if (eq (up-kind p) :put)
                      0
                      (loop for c in (let ((content (up-content p)))
                                       (if (listp content) content (list content)))
                            sum (nodes-in c)))))))

;;; ------------------------------------------------------------------
;;; The snapshot (XQUF 3.0 §2.5)

(defun xquf-query-extent (form environment thunk)
  "A query is one snapshot (XQUF 3.0 §2.5): its categories checked
   (CHECK-UPDATE-CATEGORIES), its pending update list collected while it is
   evaluated, and applied by upd:applyUpdates once the evaluation has
   returned — outside its read extent, which EVAL-S-XQUERY-1 holds inside
   THUNK — with `(b) the value of the revalidation mode in the static
   context of the main module' (MAIN-MODULE-REVALIDATION-MODE) and the
   schemas in scope where the list was made (internal record of 2026-11-23). A query evaluated
   inside another's snapshot (a library module, a nested evaluation) adds
   to that one."
  (declare (ignore environment))
  (if *pending-update-list*
      (funcall thunk)
      (progn
        (check-update-categories form)
        (multiple-value-bind (result primitives schemas) (call-collecting-updates thunk)
          ;; the host's limit on the list, before anything is read or edited
          ;; (internal record of 2026-11-22; the port's quota-update-list, internal record of 2026-11-22)
          (when (and dom:*evaluation-quota* (dom:quota-update-list dom:*evaluation-quota*))
            (dom:refuse-update-list-past-quota (update-list-size primitives)))
          (apply-updates primitives :inherit-namespaces (main-module-inherits-namespaces-p form)
                                    :revalidation (main-module-revalidation-mode form)
                                    :schemas schemas)
          result))))

(defun main-module-body (form)
  "The body of the main module FORM, whose stamps carry its static
   context's settings (XQ::STAMPED-SETTING): FORM read through the wrappers
   MAIN-MODULE-FORM puts around a module with declarations — the
   module-wide stamps (:serialization-parameters, :construction-mode,
   :import-schemas) and :prolog-namespaces, each (HEAD VALUE INNER) — to
   its (:main-module :prolog … :body BODY); a module without declarations
   is its stamped body. A main module declaring `xquery version \"4.0\"' is
   read inside its (:language-version VERSION MODULE) stamp
   (XQ::MAIN-MODULE-LANGUAGE-STAMP), as MODULE-UPDATING-FUNCTIONS reads
   it: until internal record of 2026-11-17 (decision of 2026-11-17) the stamp hid the body. Split out of
   MAIN-MODULE-INHERITS-NAMESPACES-P by internal record of 2026-11-23, which found the
   module-wide wrappers hid the body too: a main module with a declaration
   and a namespace, a schema import or a construction declaration was
   read as declaring no copy-namespaces mode."
  (loop
    (cond ((and (consp form) (eq (first form) :main-module))
           (return (getf (rest form) :body)))
          ((and (consp form)
                (member (first form) '(:language-version :serialization-parameters :construction-mode
                                       :import-schemas :prolog-namespaces)))
           (setf form (third form)))
          (t (return form)))))

(defun main-module-inherits-namespaces-p (form)
  "The inherit-namespaces a query's own snapshot is applied with: its main
   module's copy-namespaces mode, as stamped on the body (XQ::STAMPED-
   SETTING, MAIN-MODULE-BODY), inherit when it declares none (XQuery 3.1
   §C.1). XQUF 3.0 §2.5 supplies `(a) the pending update list, and (b) the
   value of the revalidation mode in the static context of the main module'
   and names no third argument, though §8.2.3's routine takes
   $inherit-namespaces; the main module's static context is read for it as
   for (b), the one a copy modify reads its own from (XQUF 3.0 §5.6). A
   reading, 2026-10-24."
  (not (eq (second (stamped-setting (main-module-body form) :copy-namespaces)) :no-inherit)))

(defun main-module-revalidation-mode (form)
  "XQUF 3.0 §2.5's `(b) the value of the revalidation mode in the static
   context of the main module' FORM: its :revalidation stamp
   (MAIN-MODULE-BODY, XQ::STAMPED-SETTING), or this processor's default,
   *REVALIDATION-MODE*'s global value, skip (internal record of 2026-11-23)."
  (or (stamped-setting (main-module-body form) :revalidation)
      *revalidation-mode*))

(register-query-extension :xquery-update 'xquf-query-extent)

(dolist (entry '((:xquf-insert . eval-xquf-insert)
                 (:xquf-delete . eval-xquf-delete)
                 (:xquf-replace-node . eval-xquf-replace-node)
                 (:xquf-replace-value . eval-xquf-replace-value)
                 (:xquf-rename . eval-xquf-rename)
                 (:xquf-invoke-updating . eval-xquf-invoke-updating)
                 (:xquf-copy . eval-xquf-copy)
                 (:xquf-modify . eval-xquf-modify)
                 (:xquf-focus . eval-xquf-focus)))
  ;; BY NAME, so a redefinition (or a falsifying variant) is what runs
  (let ((name (cdr entry)))
    (eval:register-ir-extension (car entry) (lambda (ir env) (funcall name ir env)))))

(dolist (entry '((:try . eval-xquf-try)
                 (:xquf-try-clause . eval-xquf-try-clause)))
  (let ((name (cdr entry)))
    (eval:register-ir-extension (car entry) (lambda (ir env) (funcall name ir env)))))

;; the revalidation-mode stamp (EVAL-XQUF-REVALIDATION, internal record of 2026-11-23), BY
;; NAME as the heads above are
(eval:register-ir-extension :revalidation (lambda (ir env) (funcall 'eval-xquf-revalidation ir env)))

;; …and an inline function item made while the facility is on closes over
;; the mode in force where it is made, its module's (every module is
;; stamped, internal record of 2026-11-25 and internal record of 2026-11-25), stamped on its body as the module
;; stamps its own expressions (EVAL::INLINE-FN-STAMPED-BODY, which cites
;; the rule; internal record of 2026-11-26, decision of 2026-11-25)
(eval::register-inline-function-static-context
 :xquery-update :revalidation (lambda () *revalidation-mode*))
