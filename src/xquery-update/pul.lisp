;;;; src/xquery-update/pul.lisp — pending update lists (XQUF 3.0 §2.1, §8).
;;;;
;;;; THE COLLECTOR. 3.0 lets an updating expression return an XDM instance
;;;; AND a pending update list, and every rule that combines lists does it by
;;;; upd:mergeUpdates, which §8.2.2 defines as `a single pending update list
;;;; containing all the update primitives from both lists' (§7.1, §7.6, §7.10,
;;;; §7.12 …). So the list need not travel with the values: one is in force
;;;; for an evaluation (*PENDING-UPDATE-LIST*), every basic updating
;;;; expression adds its primitives to it, and a copy modify or transform with
;;;; binds its own for its modify clause. The snapshot's list is applied by
;;;; APPLY-UPDATES once the query's evaluation has returned.
;;;;
;;;; THE SUBSTRATE is src/dom/change.lisp (internal record of 2026-12-03): DOM:APPLY-CHANGE makes
;;;; one primitive's tree edit and answers the change, over the PD- edits of
;;;; src/dom/mutation.lisp, whose borrow discipline refuses an edit inside a
;;;; read extent. What is XQUF 3.0's own is here: the list, its checks, its
;;;; order, types, namespaces, the one text merge, atomicity.
;;;; APPLY-UPDATES runs where the snapshot ends, after the read extent, and
;;;; drops the document-order numbering of every tree it edited from any
;;;; outer extent's cache (DOM:*DOCUMENT-ORDER-INDEX*), since that numbering
;;;; describes a tree that no longer exists.

(in-package #:cl-xml-vocabularies/xquery)

;;; upd:put's effect is eval.lisp's, beside fn:put
(declaim (ftype function apply-put))

;;; and its two halves, staged and written, which APPLY-UPDATES calls apart
(declaim (ftype function put-text write-put-texts))

(defstruct (update-primitive (:conc-name up-))
  "One update primitive (XQUF 3.0 §8.1): KIND one of :insert-before
   :insert-after :insert-into :insert-into-as-first :insert-into-as-last
   :insert-attributes :delete :replace-node :replace-value
   :replace-element-content :rename :put; TARGET its target node; CONTENT
   the nodes it inserts or replaces with, or a put's $params (XQUF 3.0
   §8.1.12 upd:put($node, $uri, $params): the serialization parameters,
   NIL for none; internal record of 2026-11-21); VALUE its string (replaceValue), its (PREFIX
   LOCAL URI) name (rename) or its URI (put)."
  kind target content value)

(defvar *pending-update-list* nil
  "The pending update list in force: NIL outside a snapshot, else a cell
   whose CAR is the primitives added so far, newest first, and whose CDR
   the schemas in scope where they were added (ADD-UPDATE-PRIMITIVE).")

(defvar *revalidation-mode* :skip
  "The revalidation mode in the static context (XQUF 3.0 §3.1): :STRICT,
   :LAX or :SKIP, bound by a module's :revalidation stamp (XQUF 3.0 §4.1,
   the facility's IR extension in eval.lisp) over its expressions. A copy
   modify applies its list in this mode (XQUF 3.0 §5.6); a query's
   snapshot in its main module's (XQUF 3.0 §2.5, XQUF-QUERY-EXTENT). The
   default with no declaration is SKIP: XQUF 3.0 §3.1 gives lax as the
   component's `Default initial value', `Overwritable (implementation
   defined)', and XQUF 3.0 appendix B lists `The default revalidation mode
   for this implementation' among the implementation-defined items — this
   processor's is skip, as it was before it revalidated (internal record of 2026-11-23).")

;; A module, main or library, that declares no revalidation mode has this
;; processor's default in its own static context, so its body and its
;; declarations are stamped with it rather than run in their caller's
;; (XQ::MODULE-DEFAULT-SETTINGS, whose registry says why; a library since
;; internal record of 2026-11-25, decision of 2026-11-25, a main module since internal record of 2026-11-25, decision of 2026-11-25)
(register-module-default-setting :xquery-update :revalidation *revalidation-mode*)

(defvar *revalidation-marks* nil
  "Inside APPLY-UPDATES, a cell whose CAR is the nodes marked for
   revalidation so far (XQUF 3.0 §8.2.5, REMOVE-TYPE: `The topmost
   ancestor of $N is marked for revalidation'); NIL outside it, where
   nothing is marked.")

(defun add-update-primitive (kind target &key content value)
  "Add a primitive to the pending update list in force (upd:mergeUpdates,
   XQUF 3.0 §8.2.2). The schemas in scope where it is made join the
   list's (the cell's CDR): upd:revalidate assesses against them once the
   list is applied, which for a query's snapshot is outside the evaluation
   that bound them (XQUF-QUERY-EXTENT; internal record of 2026-11-23)."
  (unless *pending-update-list*
    (error 'xquery-error :message "an updating expression was evaluated outside any snapshot"))
  (push (make-update-primitive :kind kind :target target :content content :value value)
        (car *pending-update-list*))
  (dolist (v eval:*in-scope-schema-vocabularies*)
    (pushnew v (cdr *pending-update-list*)))
  nil)

(defun call-collecting-updates (thunk)
  "THUNK's values, as a second value the primitives the updating
   expressions it evaluated added, in evaluation order, and as a third the
   schemas in scope where they were added (ADD-UPDATE-PRIMITIVE)."
  (let* ((cell (list nil))
         (values (let ((*pending-update-list* cell)) (funcall thunk))))
    (values values (reverse (car cell)) (reverse (cdr cell)))))

;;; ------------------------------------------------------------------
;;; upd:compatibilityCheck (XQUF 3.0 §8.2.1)

(defun compatibility-check (primitives)
  "XQUF 3.0 §8.2.1: `Two or more upd:rename primitives in $pul have the same
   target node [err:XUDY0015]. Two or more upd:replaceNode primitives in
   $pul have the same target node [err:XUDY0016]. Two or more
   upd:replaceValue primitives in $pul have the same target node
   [err:XUDY0017]. Two or more upd:replaceElementContent primitives in $pul
   have the same target node [err:XUDY0017]. Two or more upd:put primitives
   in $pul have the same $uri operand [err:XUDY0031].'"
  (refuse-twice primitives :rename :XUDY0015 "a node is the target of more than one rename expression")
  (refuse-twice primitives :replace-node :XUDY0016 "a node is the target of more than one replace expression")
  (refuse-twice primitives :replace-value :XUDY0017 "a node is the target of more than one replace value of expression")
  (refuse-twice primitives :replace-element-content :XUDY0017 "an element is the target of more than one replace value of expression")
  (refuse-twice primitives :put :XUDY0031 "fn:put is called twice with one URI" :key #'up-value :test #'equal)
  (refuse-conflicting-namespace-updates primitives))

(defun refuse-twice (primitives kind code what &key (key #'up-target) (test #'eq))
  "CODE when two of PRIMITIVES of KIND share their KEY."
  (let ((seen '()))
    (dolist (p primitives)
      (when (eq (up-kind p) kind)
        (let ((k (funcall key p)))
          (when (member k seen :test test)
            (eval::eval-error code "~a" what))
          (push k seen))))))

(defun primitive-implied-bindings (p)
  "The namespace bindings primitive P creates, ((ELEMENT PREFIX URI) …):
   XQUF 3.0 §8.2.1, `upd:insertAttributes creates one namespace binding on
   the $target element corresponding to the implied namespace binding of the
   name of each attribute node in $content. upd:replaceNode creates one
   namespace binding on the $target element corresponding to the implied
   namespace binding of the name of each attribute node in $replacement.
   upd:rename creates a namespace binding on $target, or on the parent (if
   any) of $target if $target is an attribute node'."
  (flet ((of-attributes (element attributes)
           (loop for a in attributes
                 for (prefix nil uri) = (attribute-name-parts a)
                 when (plusp (length prefix)) collect (list element prefix uri))))
    (let ((target (up-target p)))
      (case (up-kind p)
        (:insert-attributes (of-attributes target (up-content p)))
        (:replace-node (and (eq (dom:node-type target) :attribute)
                            (of-attributes (attribute-owner target) (up-content p))))
        (:rename (destructuring-bind (prefix local uri) (up-value p)
                   (declare (ignore local))
                   (case (dom:node-type target)
                     (:element (list (list target prefix uri)))
                     (:attribute (and (plusp (length prefix))
                                      (list (list (attribute-owner target) prefix uri)))))))))))

(defun attribute-owner (attribute)
  "ATTRIBUTE's element: one step of the parent axis, never a walk."
  (dom:parent-node attribute))

(defun refuse-conflicting-namespace-updates (primitives)
  "XQUF 3.0 §8.2.1: `Two or more primitives in $pul create conflicting
   namespace bindings for the same element node [err:XUDY0024]'."
  (let ((bindings '()))
    (dolist (b (mapcan #'primitive-implied-bindings primitives))
      (destructuring-bind (element prefix uri) b
        (when (and element (plusp (length uri)))
          (let ((other (find-if (lambda (o) (and (eq (first o) element)
                                                 (string= (second o) prefix)))
                                bindings)))
            (when (and other (string/= (third other) uri))
              (eval::eval-error :XUDY0024 "two updates bind prefix ~a of one element to ~a and ~a"
                                prefix (third other) uri))
            (push b bindings)))))))

;;; ------------------------------------------------------------------
;;; The XDM constraint a set of updates can break (XQUF 3.0 §8.2.3, XUDY0021)

(defun node-expanded-name (node)
  (cons (or (dom:namespace-uri node) "") (dom:local-name node)))

(defun check-final-attributes (primitives)
  "XUDY0021 for an element that would carry two attributes of one name
   once PRIMITIVES are applied (XQUF 3.0 §8.2.3: `a data model constraint
   violation might occur if multiple attributes with the same parent have
   the same qualified name'), checked BEFORE any is applied, so that `if
   upd:applyUpdates raises an error, the resulting XDM instance reflects no
   changes'."
  (dolist (e (attribute-updated-elements primitives))
    (let ((names (attribute-names-after e primitives)))
      (unless (= (length names) (length (remove-duplicates names :test #'equal)))
        (eval::eval-error :XUDY0021 "an element would carry two attributes of one name once the updates are applied")))))

(defun attribute-primitive-element (p)
  "The element whose attributes primitive P changes, or NIL: an
   insertAttributes' target, a renamed or replaced attribute's parent."
  (case (up-kind p)
    (:insert-attributes (up-target p))
    ((:rename :replace-node)
     (and (eq (dom:node-type (up-target p)) :attribute)
          (dom:parent-node (up-target p))))))

(defun attribute-updated-elements (primitives)
  (remove-duplicates (remove nil (mapcar #'attribute-primitive-element primitives))))

(defun attribute-names-after (e primitives)
  "The expanded names, (URI . LOCAL), of E's attributes once PRIMITIVES are
   applied: those that stay, those inserted, those replaced in, renamed
   ones under their new names."
  (append
   (loop for a in (dom:attributes e)
         unless (some (lambda (p) (and (eq (up-target p) a)
                                       (member (up-kind p) '(:delete :replace-node :rename))))
                      primitives)
           collect (node-expanded-name a))
   (loop for p in primitives
         when (eq (attribute-primitive-element p) e)
           append (if (eq (up-kind p) :rename)
                      (destructuring-bind (prefix local uri) (up-value p)
                        (declare (ignore prefix))
                        (list (cons uri local)))
                      (mapcar #'node-expanded-name (up-content p))))))

;;; ------------------------------------------------------------------
;;; upd:applyUpdates (XQUF 3.0 §8.2.3)

(defparameter +apply-order+
  '((:insert-into :insert-attributes :replace-value :rename)
    (:insert-before :insert-after :insert-into-as-first :insert-into-as-last)
    (:replace-node)
    (:replace-element-content)
    (:delete))
  "XQUF 3.0 §8.2.3: `First, all upd:insertInto, upd:insertAttributes,
   upd:replaceValue, and upd:rename primitives are applied. Next, all
   upd:insertBefore, upd:insertAfter, upd:insertIntoAsFirst, and
   upd:insertIntoAsLast primitives are applied. Next, all upd:replaceNode
   primitives are applied. Next, all upd:replaceElementContent primitives
   are applied. Next, all upd:delete primitives are applied.' … `As the
   final step, all upd:put primitives on $pul are applied.'")

(defun refuse-immutable-target (node)
  "A target this engine cannot edit in place: a node of a document read as a
   slice scaffold (fn:doc) rather than a piece document. Not a code of the
   specification's: XQUF 3.0 §2.4 leaves to the implementation which XDM
   instances it can update."
  (unless (dom:piece-node-p node)
    (error 'xquery-error
           :message (format nil "XQuery Update Facility: ~(~a~) ~a is in a read-only document (~(~a~)); this processor updates documents a query constructs or copies and sources supplied mutable"
                            (dom:node-type node) (or (ignore-errors (dom:qualified-name node)) "")
                            (type-of node)))))

(defun attribute-name-parts (attribute)
  "(PREFIX LOCAL URI) of ATTRIBUTE."
  (dom::node-name-parts attribute))

;;; ------------------------------------------------------------------
;;; Types across an update (XQUF 3.0 §8.2.5, §8.2.6)

(defun typed-tree-p (node)
  "Can NODE's tree hold an annotation or an is-id / is-idrefs sentinel —
   has its piece document a type column or an element type? An untyped
   tree has nothing removeType or setToUntyped could change, and a node of
   another backend is none the PD- edits write."
  (and (dom:piece-node-p node)
       (let ((doc (dom::pn-document node)))
         (or (dom::pd-type-ids doc) (dom::pd-element-type doc)))))

(defun untyped-element-p (node)
  "Is NODE an element whose type-name is xs:untyped?"
  (and (eq (dom:node-type node) :element)
       (equal (dom:type-annotation node) (dom::default-type-annotation node))))

(defun mark-for-revalidation (node)
  "XQUF 3.0 §8.2.5: `The topmost ancestor of $N is marked for
   revalidation' — NODE's root, kept once in *REVALIDATION-MARKS* when a
   list is being applied. `To mark a node means to identify the node as
   participating in a later operation. Marking of nodes is accomplished in
   an implementation-dependent way--for example, an implementation might
   maintain a list of marked nodes.'"
  (when *revalidation-marks*
    (pushnew (dom:root node) (car *revalidation-marks*))))

(defun remove-type (node)
  "upd:removeType (XQUF 3.0 §8.2.5) of NODE, an element or attribute: `This
   routine is applied to a node whose name or content has been modified, in
   order to remove specific type information from the node and its
   ancestors' — each one's write is DOM::MARK-PIECE-NODE-TYPE-REMOVED; `If
   the parent of N is an element node, then upd:removeType(parent($N)) is
   invoked' (of an attribute, `If $N has a parent'). `The topmost ancestor
   of $N is marked for revalidation' (MARK-FOR-REVALIDATION), whatever its
   type-name: an untyped tree is marked too, and revalidated in strict or
   lax mode. Until internal record of 2026-11-23 nothing was marked (skip, the one mode then
   supported)."
  (when (typed-tree-p node)
    ;; the ancestor-or-self axis, nearest first, up to the first node that
    ;; is neither (the document): the axis is the walk, written once
    (loop for n in (dom:axis-ancestor-or-self node)
          while (member (dom:node-type n) '(:element :attribute))
          do (dom::mark-piece-node-type-removed n)))
  (mark-for-revalidation node))

(defun set-to-untyped (node)
  "upd:setToUntyped (XQUF 3.0 §8.2.6) of NODE, an element or attribute: `If
   $N is an element node … type-name is set to xs:untyped … nilled, is-id,
   and is-idrefs are set to false. upd:setToUntyped() is invoked on the
   attributes and child element nodes of $N. If $N is an attribute node …
   type-name is set to xs:untypedAtomic … is-idrefs is set to false. is-id
   is set to false if the attribute name is not xml:id' — and xml:id is an
   ID by its name (FN::%XML-ID-VALUE), which no annotation changes. The same
   properties a copy modify's copy takes (XQUF 3.0 §5.6, COPY-FOR-MODIFY)."
  (when (typed-tree-p node)
    (labels ((walk (n)
               (dom::mark-piece-node-unvalidated n)
               (when (eq (dom:node-type n) :element)
                 (dolist (a (dom:attributes n)) (dom::mark-piece-node-unvalidated a))
                 (dolist (c (dom:child-nodes n))
                   (when (eq (dom:node-type c) :element) (walk c))))))
      (walk node))))

(defun inserted-under (parent content inserted inherit-namespaces &key replaced-kind)
  "The effects XQUF 3.0 §8.1.1 upd:insertBefore states for the nodes in
   CONTENT once INSERTED (their copies, PD- handles) are children of
   PARENT — the same for §8.1.2 – §8.1.5 with `$target … substituted …
   for parent($target)', and for §8.1.8 upd:replaceNode's element, text,
   comment or processing-instruction replacement of a node of kind
   REPLACED-KIND (a kind: a retired handle answers none). `If the
   type-name property of parent($target) is xs:untyped, then
   upd:setToUntyped() is invoked on each element or attribute node in
   $content.' `If at least one of the nodes in $content is an element or
   text node, upd:removeType(parent($target)) is invoked' (upd:replaceNode:
   `If $target or any node in $replacement is an element, attribute, or
   text node'). `All the namespace bindings of parent($target) are marked
   for namespace propagation' — which a piece tree does by deriving each
   copy's scope from its ancestors, so under INHERIT-NAMESPACES NIL (XQUF
   3.0 §8.2.3) each inserted element is made to keep the scope it had
   (DOM:ISOLATE-NAMESPACES over its source's)."
  (let ((elements (remove :element inserted :key #'dom:node-type :test-not #'eq)))
    (when (untyped-element-p parent)
      (mapc #'set-to-untyped elements))
    (when (and (eq (dom:node-type parent) :element)
               (or (member replaced-kind '(:element :text))
                   (some (lambda (n) (member (dom:node-type n) '(:element :text))) content)))
      (remove-type parent))
    (unless inherit-namespaces
      (loop for copy in elements
            for source in (remove :element content :key #'dom:node-type :test-not #'eq)
            do (dom:isolate-namespaces copy (dom::in-scope-namespace-bindings source))))))

(defun withhold-new-bindings (primitives)
  "Under inherit-namespaces false (XQUF 3.0 §8.2.3), the bindings PRIMITIVES
   create on an element (PRIMITIVE-IMPLIED-BINDINGS: §8.1.6
   upd:insertAttributes, §8.1.8 an attribute's upd:replaceNode, §8.1.11
   upd:rename — `This binding is marked for namespace propagation') reach
   none of its existing children: each child element is made to keep the
   scope it has now, BEFORE any primitive applies. A piece tree derives a
   child's scope from its ancestors, which is the propagation."
  (dolist (element (remove-duplicates (mapcar #'first (mapcan #'primitive-implied-bindings primitives))))
    (dolist (child (dom:child-nodes element))
      (when (eq (dom:node-type child) :element)
        (dom:isolate-namespaces child (dom::in-scope-namespace-bindings child))))))

(defun withhold-default-bindings (primitives)
  "Whatever the inherit-namespaces mode, a DEFAULT-namespace binding
   PRIMITIVES create on an element (PRIMITIVE-IMPLIED-BINDINGS: §8.1.11
   upd:rename of an element to a name with a namespace and no prefix)
   reaches none of its existing children: XQUF 3.0 §8.2.7
   upd:propagateNamespace takes `$prefix as xs:NCName', and the empty prefix
   is none, so §8.2.3 never propagates it. Each child element keeps, declared
   on it, the default it has now (DOM:DECLARE-NAMESPACE), BEFORE any
   primitive applies. Until internal record of 2026-11-30 a child whose own name has a prefix
   took the new default from its renamed parent (QT4 namespace-errors-q16:
   grant renamed {http://www.example.com/test}mygrant, its nara:lab
   children in that default); one whose name has no namespace kept its
   undeclaration, which its name implies."
  (dolist (binding (mapcan #'primitive-implied-bindings primitives))
    (destructuring-bind (element prefix uri) binding
      (when (and (zerop (length (or prefix ""))) (plusp (length (or uri ""))))
        (dolist (child (dom:child-nodes element))
          (when (eq (dom:node-type child) :element)
            ;; an edit of the updated tree, counted as every edit is
            (dom::pd-check-edit child 'withhold-default-bindings)
            (dom:declare-namespace
             child "" (or (dom:namespace-uri-for-prefix child "") ""))))))))

(defun attributes-inserted (target content added)
  "The effects XQUF 3.0 §8.1.6 upd:insertAttributes states beside the edit,
   for ADDED, the attributes a change put on TARGET as copies of CONTENT, one
   for one (DOM:CHANGE-INSERTED): each takes its source's type
   (DOM::PD-CARRY-TYPE), and its prefix's binding on TARGET. `If the
   type-name property of $target is xs:untyped, then upd:setToUntyped($A)
   is invoked' … `upd:removeType($target) is invoked'. The same for an
   attribute upd:replaceNode (XQUF 3.0 §8.1.8) puts in another's place."
  (loop for a in content
        for copy in added
        for (prefix nil uri) = (attribute-name-parts a)
        do (dom::pd-carry-type copy a)
           (when (plusp (length prefix))
             (dom:bind-namespace target prefix uri)))
  (when (untyped-element-p target) (mapc #'set-to-untyped added))
  (remove-type target))

(defun primitive-place (p)
  "(PARENT . KIND) of primitive P's target, asked BEFORE any primitive of
   its list is applied: a removed node's handle is retired, and an earlier
   group may remove a later primitive's target — XQUF 3.0 §8.2.3: `Next,
   all upd:replaceNode primitives are applied. Next, all
   upd:replaceElementContent primitives are applied. Next, all upd:delete
   primitives are applied.' So `replace node $d/@a …, delete node $d/@a'
   deletes a node already replaced. NIL for a put."
  (unless (eq (up-kind p) :put)
    (cons (dom:parent-node (up-target p)) (dom:node-type (up-target p)))))

(defun primitive-changed (p place change inherit-namespaces)
  "What XQUF 3.0 §8.1 asks beside the tree edit of primitive P, once CHANGE,
   DOM:APPLY-CHANGE's answer (NIL when its target was in no tree), is made:
   upd:setToUntyped, upd:removeType and the namespaces of what was inserted
   (INSERTED-UNDER, ATTRIBUTES-INSERTED). PLACE is P's (PRIMITIVE-PLACE),
   the target's parent and kind before the list's first edit."
  (destructuring-bind (parent . kind) place
    (let ((target (up-target p))
          (content (up-content p))
          (inserted (and change (dom:change-inserted change))))
      (ecase (up-kind p)
        ((:insert-into :insert-into-as-first :insert-into-as-last)
         (inserted-under target content inserted inherit-namespaces))
        ((:insert-before :insert-after)
         (inserted-under parent content inserted inherit-namespaces))
        (:insert-attributes (attributes-inserted target content inserted))
        ;; §8.1.7: `If $target is an element, attribute, or text node, and $P
        ;; is an element node, then upd:removeType($P) is invoked.'
        (:delete
         (when (and parent (eq (dom:node-type parent) :element)
                    (member kind '(:element :attribute :text)))
           (remove-type parent)))
        (:replace-node
         (cond ((null parent) nil)
               ((eq kind :attribute) (attributes-inserted parent content inserted))
               (t (inserted-under parent content inserted inherit-namespaces :replaced-kind kind))))
        ;; §8.1.9: an attribute's `upd:removeType($target) is invoked'; `If
        ;; $target is a text node that has a parent,
        ;; upd:removeType(parent($target)) is invoked.'
        (:replace-value
         (case kind
           (:attribute (remove-type target))
           (:text (when parent (remove-type parent)))))
        ;; §8.1.10: `upd:removeType($target) is invoked.'
        (:replace-element-content (remove-type target))
        ;; §8.1.11: `upd:removeType($target) is invoked' for an element or
        ;; an attribute; a renamed xml:id is an ID by its name
        (:rename
         (when (member kind '(:element :attribute))
           (remove-type target)))))))

(defun apply-primitive (p inherit-namespaces &optional (place (primitive-place p)))
  "Make primitive P's semantics effective on its target (XQUF 3.0 §8.1):
   the tree edit by DOM:APPLY-CHANGE, which the form actions share, then
   the types and namespaces its change leaves to the facility
   (PRIMITIVE-CHANGED). The edit leaves text unmerged and lets two
   attributes of one name stand (MERGE NIL, EXISTING :KEEP): APPLY-UPDATES
   merges once every group is applied, and CHECK-FINAL-ATTRIBUTES judged
   the end state. PLACE is PRIMITIVE-PLACE's, asked before the list's first
   edit. A target an earlier primitive REMOVED (its handle retired: nothing
   here rebuilds a run, so retirement is removal) is in no tree any more
   and is left alone: XQUF 3.0 §8.1.7's delete acts only `If $target has a
   parent node', and any other edit of it could reach no result."
  (when (and place (dom:piece-node-p (up-target p)) (minusp (dom::pn-index (up-target p))))
    (return-from apply-primitive nil))
  (if (eq (up-kind p) :put)
      (apply-put p)
      (primitive-changed p place
                         ;; under inherit, the insertion's parent's prefixes
                         ;; reach every inserted element without one, an
                         ;; element its copy keeps from its copied parent's
                         ;; included (XQUF 3.0 §8.2.7, `to all descendants';
                         ;; DOM:*COPY-LANDING*, internal record of 2026-12-05)
                         (let ((dom:*copy-landing* (and inherit-namespaces :propagate)))
                           (dom:apply-change (up-kind p) (up-target p)
                                             :content (up-content p) :value (up-value p)
                                             :parent (car place) :merge nil :existing :keep))
                         inherit-namespaces)))

(defun primitive-children-parent (p)
  "The node whose children primitive P changes, asked BEFORE any primitive
   is applied (a deleted node's parent is gone after): an insert into's
   or a replaceElementContent's target, the parent of an insert before
   or after's, a delete's or a replaceNode's target that is no attribute,
   the parent of a text node whose value is replaced (by the empty string,
   it is one of those children XQUF 3.0 §8.2.3 deletes after the last
   group; internal record of 2026-12-03); NIL for any other. APPLY-UPDATES merges these nodes'
   text once every group is applied."
  (let ((target (up-target p)))
    (case (up-kind p)
      ((:insert-into :insert-into-as-first :insert-into-as-last :replace-element-content)
       target)
      ((:insert-before :insert-after :delete :replace-node)
       (and (not (eq (dom:node-type target) :attribute))
            (dom:parent-node target)))
      (:replace-value
       (and (eq (dom:node-type target) :text)
            (dom:parent-node target))))))

(defun write-normalized-values (normalized)
  "Each attribute of NORMALIZED, an alist of XSLT::VALIDATE-COLLECTING-VALUES',
   given the string its validated copy has: XQUF 3.0 §8.2.4 upd:revalidate,
   `replace the following properties of $n with the corresponding properties of
   $nV: type-name, typed-value, string-value', and XDM 3.1 §6.3.4 Construction
   from a PSVI, an attribute's string-value the [schema normalized value]. A
   change of text, so one DOM:APPLY-CHANGE :REPLACE-VALUE each: a change recorder
   is told it as it is told any edit (internal record of 2026-12-04 F1), and APPLY-UPDATES'
   edit set undoes it with the list (DOM::WITH-EDIT-SET, internal record of 2026-12-05). The type the assessment annotated stays;
   an attribute already normalized is not here, and nothing is told of it.
   internal record of 2026-12-04 (decision of 2026-12-04)."
  (loop for (attribute . value) in normalized
        do (dom:apply-change :replace-value attribute :value value)))

(defun insert-schema-defaults (top)
  "The attributes TOP's validation gives by default, inserted where they are
   given: XQUF 3.0 §8.2.4 upd:revalidate, `For each node $nV in $topV that does
   not have a corresponding node in $top, insert the node $nV into the subtree
   rooted at $top as a child or attribute of the node corresponding to the
   parent of $nV.' A validated element's defaults are DOM:DEFAULT-ATTRIBUTE-NODEs
   on its attribute axis (XSD 1.1 Part 1 §3.4.5.1 Attribute Default Value), made
   at each reading and in no record; each element's are put in by one
   DOM:APPLY-CHANGE :INSERT-ATTRIBUTES, so a change recorder is told them as it
   is told any edit (internal record of 2026-12-04 F1), APPLY-UPDATES' edit set undoes them with
   the list (DOM::WITH-EDIT-SET, internal record of 2026-12-05), and the tree written is the tree told. Each inserted attribute
   takes its default's type annotation. TOP's piece document only: an update
   list edits no other (REFUSE-IMMUTABLE-TARGET). An element's default value is
   INSERT-ELEMENT-DEFAULTS' (internal record of 2026-12-04). internal record of 2026-12-04."
  (labels ((walk (node)
             (when (eq (dom:node-type node) :element)
               (let ((defaults (remove-if-not #'dom::default-attribute-node-p (dom:attributes node))))
                 (when defaults
                   (loop for attribute in (dom:change-inserted (dom:apply-change :insert-attributes node :content defaults))
                         for default in defaults
                         for type = (dom:type-annotation default)
                         when type do (dom:annotate-piece-node attribute (car type) (cdr type))))))
             (mapc #'walk (dom:child-nodes node))))
    (when (dom:piece-node-p top)
      (walk top))))

(defun write-element-text (element value)
  "ELEMENT's text children made the one text VALUE, none when VALUE is empty, by
   the change layer, so a change recorder is told each edit and APPLY-UPDATES'
   edit set undoes it with the list (DOM::WITH-EDIT-SET, internal record of 2026-12-05): an element with no text child (one taking
   its default) one :INSERT-INTO-AS-LAST; one whose children are all text one
   :REPLACE-ELEMENT-CONTENT, as `replace value of node' makes it; one with a
   comment or processing instruction among them each text child deleted and the
   text inserted last, so they stay. internal record of 2026-12-05."
  (let* ((children (dom:child-nodes element))
         (texts (remove-if-not (lambda (child) (eq (dom:node-type child) :text)) children))
         (content (unless (string= value "")
                    (list (build-detached (lambda () (dom:sink-text value)))))))
    (cond ((and texts (= (length texts) (length children)))
           (dom:apply-change :replace-element-content element :content content))
          (t (dolist (text texts) (dom:apply-change :delete text))
             (when content
               (dom:apply-change :insert-into-as-last element :content content))))))

(defun insert-element-defaults (defaults)
  "Each element of DEFAULTS, an alist of XSLT::VALIDATE-COLLECTING-VALUES', given
   the text its validated copy has (WRITE-ELEMENT-TEXT). An element with neither
   element nor character children takes its declaration's default or fixed value
   (XSD 1.1 Part 1 §3.3.4.3 Element Locally Valid (Element) clause 5.1; a nilled
   one takes none), XDM 3.1 §6.2.4 Construction from a PSVI makes a text node of
   it, and XQUF 3.0 §8.2.4 upd:revalidate inserts it: `For each node $nV in $topV
   that does not have a corresponding node in $top, insert the node $nV into the
   subtree rooted at $top as a child or attribute of the node corresponding to the
   parent of $nV.' A valid element of simple content whose [schema normalized
   value] is not its text has that value in place of its text (XDM 3.1 §6.2.4
   Construction from a PSVI: `its string-value is the [schema normalized value] of
   the node'), upd:revalidate replacing `type-name, typed-value, string-value' of
   the node it corresponds to (internal record of 2026-12-05, decision of 2026-12-04). Either way the text is
   last, after any comment or processing instruction, as the validate
   expression's copy has it (XDM leaves the place to the implementation), told and
   undone as any edit is (INSERT-SCHEMA-DEFAULTS). The element keeps the type it
   was assessed against. internal record of 2026-12-04 (decision of 2026-12-04)."
  (loop for (element . value) in defaults
        do (write-element-text element value)))

(defun revalidate (top mode schemas)
  "upd:revalidate (XQUF 3.0 §8.2.4) of TOP, a node marked for revalidation,
   in MODE (:STRICT, :LAX or :SKIP) against SCHEMAS, the list's in-scope
   schemas. `If $revalidation-mode is skip, upd:revalidate performs no
   action. Otherwise: If $revalidation-mode is lax, define $topV as the
   result of the XQuery expression validate lax {$top}. If
   $revalidation-mode is strict, define $topV as the result of the XQuery
   expression validate strict {$top}' — `$top must be a document node or an
   element node', so another root (a parentless attribute or text node) is
   left alone. `For each node $nV in $topV that has a corresponding node $n
   in $top, replace the following properties of $n with the corresponding
   properties of $nV: type-name, typed-value, string-value, is-id,
   is-idrefs, namespace-bindings, nilled': TOP is assessed IN PLACE by
   XSD:VALIDATE-INSTANCE, each node annotated through the validator's own
   hooks (XSLT::VALIDATE-COLLECTING-VALUES), so
   the correspondence is identity and every node keeps its identity — the
   `implementation-dependent way' the mapping is kept — and an attribute whose
   string the assessment normalizes is given it by the change layer
   (WRITE-NORMALIZED-VALUES, internal record of 2026-12-04). The validate
   expression's refusals are EVAL-VALIDATE's, through its owners: strict
   with no top-level declaration for the root XQDY0084
   (REQUIRE-TOP-LEVEL-DECLARATION); invalid, the ID/IDREF rules included
   for a document node (VALIDATION-ROOT-VIOLATIONS), XQDY0027 — `This step
   may raise an error [err:XQDY0027] if $top is found to be invalid.' Then
   `For each node $nV in $topV that does not have a corresponding node in
   $top, insert the node $nV': each attribute the schema gives by default,
   by the change layer (INSERT-SCHEMA-DEFAULTS, internal record of 2026-12-04), and the text
   node of each element that takes its declaration's default or fixed value
   (INSERT-ELEMENT-DEFAULTS, internal record of 2026-12-04). internal record of 2026-11-23."
  (when (and (member mode '(:strict :lax))
             (member (dom:node-type top) '(:document :element)))
    (let ((eval:*in-scope-schema-vocabularies* schemas))
      (when (and (eq mode :strict)
                 (or (eq (dom:node-type top) :element)
                     (find :element (dom:child-nodes top) :key #'dom:node-type)))
        (require-top-level-declaration top))
      (multiple-value-bind (normalized defaults violations root-found-p xsi-type-unresolved-p document-violations)
          (xslt::validate-collecting-values top (schema-import-closure schemas) :mode mode)
        (declare (ignore root-found-p xsi-type-unresolved-p))
        (let ((all (validation-root-violations violations document-violations)))
          (when all
            (eval::eval-error :XQDY0027 "upd:revalidate (~(~a~)): the updated tree is not valid:~{~%  ~A~}"
                              mode all))
          (write-normalized-values normalized)
          (insert-schema-defaults top)
          (insert-element-defaults defaults))))))

(defun revalidate-marks (marks mode schemas)
  "XQUF 3.0 §8.2.3: `For each document or element node $top that was
   marked for revalidation by one of the earlier steps,
   upd:revalidate($top, $revalidation-mode) is invoked. Each of these
   nodes is then unmarked.' MARKS in the order marked; the unmarking is
   the end of APPLY-UPDATES' binding of *REVALIDATION-MARKS*."
  (dolist (top marks)
    (revalidate top mode schemas)))

(defun apply-updates (primitives &key (check t) (inherit-namespaces t) (revalidation :skip) schemas
                                      (checkpoint t))
  "upd:applyUpdates (XQUF 3.0 §8.2.3) over PRIMITIVES, in evaluation order:
   compatibility and the attribute constraint first, then each group of
   +APPLY-ORDER+ in turn, then the puts. CHECK NIL skips the checks (a
   copy modify's caller made them). INHERIT-NAMESPACES is §8.2.3's
   $inherit-namespaces: `If $inherit-namespaces is true, then
   upd:propagate-namespace($element, $prefix, $uri) is invoked for each
   namespace binding that was marked for namespace propagation'; false,
   none is (WITHHOLD-NEW-BINDINGS, INSERTED-UNDER).
   REVALIDATION is §8.2.3's $revalidation-mode, :STRICT, :LAX or :SKIP:
   `For each document or element node $top that was marked for
   revalidation by one of the earlier steps, upd:revalidate($top,
   $revalidation-mode) is invoked' (REVALIDATE, over the marks REMOVE-TYPE
   makes in *REVALIDATION-MARKS*), against SCHEMAS — the schemas in scope
   where the list was made (CALL-COLLECTING-UPDATES' third value) with
   those in scope here — after every edit and the text merge, before the
   puts (internal record of 2026-11-23).
   ATOMIC (XQUF 3.0 §8.2.3: `if upd:applyUpdates raises an error, the
   resulting XDM instance reflects no changes'): the list is applied as one
   EDIT SET (DOM::WITH-EDIT-SET) over every piece document a primitive
   targets, which an undo journal rolls back if anything in it fails — an
   edit, the text merge, upd:revalidate's refusal, a put's refusal,
   serialization or write, a non-local exit — and, nested in a set already
   open, a savepoint of it. Until internal record of 2026-12-05 (decision of 2026-12-05) it was a copy of
   each document (DOM::PD-CHECKPOINT, O(records), kept as the journal's
   differential oracle) restored by DOM::PD-RESTORE. The puts are STAGED
   (PUT-TEXT: the updated node serialized, `As the final step') and written
   only once every edit has held (WRITE-PUT-TEXTS), so a failed list writes
   no file. Until internal record of 2026-11-21 the checks before the first edit were the only
   atomicity, and a put was written before the next one failed. A committed
   set keeps its change records as each document's edit history
   (DOM::DOCUMENT-EDIT-HISTORY, decision of 2026-12-05).
   CHECKPOINT NIL opens no set: a copy modify's list, whose every target is
   in one of the expression's own fresh copies (XQUF 3.0 §5.6 Copy Modify,
   XUDY0014), which nothing outside the expression holds when the list
   fails, so XQUF 3.0 §8.2.3's `reflects no changes' has no reader there
   (internal record of 2026-12-05). The told changes are still reset."
  (when primitives
    (when check
      (compatibility-check primitives)
      (check-final-attributes primitives))
    ;; §8.1.7: `Multiple upd:delete operations may be applied to the same node
    ;; during execution of a query; this is not an error' — and the second
    ;; has nothing left to do
    (setf primitives (remove-duplicates primitives
                                        :test (lambda (a b) (and (eq (up-kind a) :delete)
                                                                 (eq (up-kind b) :delete)
                                                                 (eq (up-target a) (up-target b))))
                                        :from-end t))
    (dolist (p primitives)
      (unless (eq (up-kind p) :put) (refuse-immutable-target (up-target p))))
    (let* ((roots (remove-duplicates
                   (loop for p in primitives
                         unless (eq (up-kind p) :put) collect (dom:root (up-target p)))))
           (outer dom:*document-order-index*)
           (told (dom:told-changes))
           (applied nil))
      (flet ((apply-list ()
               (write-put-texts
                ;; the edits run outside any read extent: the snapshot has ended
                (let ((dom:*document-order-index* nil)
                      (dom::*read-borrows* '())
                      (*revalidation-marks* (list '())))
                  (unless inherit-namespaces
                    (withhold-new-bindings primitives))
                  ;; a default binding propagates under neither mode (internal record of 2026-11-30)
                  (withhold-default-bindings primitives)
                  (let ((parents (remove-duplicates
                                  (remove nil (mapcar #'primitive-children-parent primitives))))
                        ;; every target's parent and kind before the first edit
                        (places (mapcar #'primitive-place primitives)))
                    (dolist (group +apply-order+)
                      (loop for p in primitives
                            for place in places
                            when (member (up-kind p) group)
                              do (apply-primitive p inherit-namespaces place)))
                    ;; `If, as a net result of the above steps, the children property
                    ;; of some node contains adjacent text nodes, these adjacent text
                    ;; nodes are merged into a single text node' — after the deletes,
                    ;; which addressed the original text nodes by identity; until
                    ;; internal record of 2026-11-16 each edit merged at once, into the earlier record
                    (mapc #'dom:merge-text-under parents))
                  ;; upd:revalidate over each mark (§8.2.3), inside the
                  ;; set: a refusal leaves no change
                  (revalidate-marks (reverse (car *revalidation-marks*)) revalidation
                                    (union schemas eval:*in-scope-schema-vocabularies*))
                  ;; `As the final step, all upd:put primitives on $pul are
                  ;; applied': each refused or serialized here, written above
                  ;; only once all of them are
                  (loop for p in primitives
                        when (eq (up-kind p) :put) collect (put-text p))))))
        (unwind-protect
             (progn
               (if checkpoint
                   (dom::call-with-edit-set #'apply-list
                                            :documents (remove-duplicates
                                                        (mapcar #'dom::pn-document roots))
                                            :label :apply-updates)
                   (apply-list))
               (setf applied t))
          ;; who was told of the edits of a failed list is told of none of them
          (unless applied
            (setf (dom:told-changes) told))))
      ;; an enclosing extent's numbering of an edited tree is stale
      (when outer
        (dolist (r roots) (remhash r outer))))))
