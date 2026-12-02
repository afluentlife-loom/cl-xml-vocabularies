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
;;;; THE SUBSTRATE is src/dom/mutation.lisp: the PD- edits over piece
;;;; documents, whose borrow discipline refuses an edit inside a read extent.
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
   NIL for none; internal record plan-0432); VALUE its string (replaceValue), its (PREFIX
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
   processor's is skip, as it was before it revalidated (internal record plan-0480).")

;; A module, main or library, that declares no revalidation mode has this
;; processor's default in its own static context, so its body and its
;; declarations are stamped with it rather than run in their caller's
;; (XQ::MODULE-DEFAULT-SETTINGS, whose registry says why; a library since
;; internal record plan-0532, decision 870, a main module since internal record plan-0548, decision 906)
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
   that bound them (XQUF-QUERY-EXTENT; internal record plan-0480)."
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
  (let* ((qname (dom:qualified-name attribute))
         (colon (position #\: qname)))
    (list (if colon (subseq qname 0 colon) "")
          (dom:local-name attribute)
          (or (dom:namespace-uri attribute) ""))))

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
   lax mode. Until internal record plan-0480 nothing was marked (skip, the one mode then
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
   (DOM::PD-ISOLATE-NAMESPACE-SCOPE over its source's)."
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
            do (dom::pd-isolate-namespace-scope copy (dom::in-scope-namespace-bindings source))))))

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
        (dom::pd-isolate-namespace-scope child (dom::in-scope-namespace-bindings child))))))

(defun withhold-default-bindings (primitives)
  "Whatever the inherit-namespaces mode, a DEFAULT-namespace binding
   PRIMITIVES create on an element (PRIMITIVE-IMPLIED-BINDINGS: §8.1.11
   upd:rename of an element to a name with a namespace and no prefix)
   reaches none of its existing children: XQUF 3.0 §8.2.7
   upd:propagateNamespace takes `$prefix as xs:NCName', and the empty prefix
   is none, so §8.2.3 never propagates it. Each child element keeps, declared
   on it, the default it has now (DOM::PD-KEEP-DEFAULT-NAMESPACE), BEFORE any
   primitive applies. Until internal record plan-0659 a child whose own name has a prefix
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
            (dom::pd-keep-default-namespace
             child (or (dom:namespace-uri-for-prefix child "") ""))))))))

(defun apply-insert-attributes (target content)
  "upd:insertAttributes (XQUF 3.0 §8.1.6): each of CONTENT ADDED to TARGET,
   even beside an attribute of the name that a later group deletes,
   renames or replaces (CHECK-FINAL-ATTRIBUTES judged the end state), with
   its type (DOM::PD-CARRY-TYPE) and its prefix's binding. `If the
   type-name property of $target is xs:untyped, then upd:setToUntyped($A)
   is invoked' … `upd:removeType($target) is invoked'."
  (let ((added (loop for a in content
                     collect (destructuring-bind (prefix local uri) (attribute-name-parts a)
                               (prog1 (dom::pd-carry-type
                                       (dom::pd-add-attribute target (and (plusp (length prefix)) prefix)
                                                              local uri (dom:string-value a))
                                       a)
                                 (when (plusp (length prefix))
                                   (dom::%pd-bind-namespace (dom::pn-document target) target prefix uri)))))))
    (when (untyped-element-p target) (mapc #'set-to-untyped added))
    (remove-type target)))

(defun apply-delete (target parent kind)
  "upd:delete (XQUF 3.0 §8.1.7) of TARGET, of KIND, under PARENT: `If
   $target is an element, attribute, or text node, and $P is an element
   node, then upd:removeType($P) is invoked.'"
  (when parent
    (if (eq kind :attribute)
        (dom::pd-remove-attribute parent target)
        (dom::pd-delete-node target nil))
    (when (and (eq (dom:node-type parent) :element)
               (member kind '(:element :attribute :text)))
      (remove-type parent))))

(defun apply-replace-node (target parent kind content inherit-namespaces)
  "upd:replaceNode (XQUF 3.0 §8.1.8) of TARGET, of KIND, under PARENT: an
   attribute by attributes, whose setToUntyped and removeType(parent) are
   upd:insertAttributes' (APPLY-INSERT-ATTRIBUTES); any other node by
   nodes (INSERTED-UNDER)."
  (when parent
    (if (eq kind :attribute)
        (progn
          (dom::pd-remove-attribute parent target)
          (apply-insert-attributes parent content))
        (inserted-under parent content
                        (dom::pd-replace-children parent :from target :to target :with content
                                                                 :normalise nil)
                        inherit-namespaces :replaced-kind kind))))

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

(defun apply-primitive (p inherit-namespaces &optional (place (primitive-place p)))
  "Make primitive P's semantics effective on its target (XQUF 3.0 §8.1),
   types and namespaces included (INSERTED-UNDER, REMOVE-TYPE). PLACE is
   PRIMITIVE-PLACE's, asked before the list's first edit. A target an
   earlier primitive REMOVED (its handle retired: nothing here rebuilds a
   run, so retirement is removal) is in no tree any more and is left
   alone: §8.1.7's delete acts only `If $target has a parent node', and
   any other edit of it could reach no result."
  (when (and place (dom:piece-node-p (up-target p)) (minusp (dom::pn-index (up-target p))))
    (return-from apply-primitive nil))
  (let* ((target (up-target p))
         (content (up-content p))
         (parent (car place))
         (kind (cdr place)))
    (ecase (up-kind p)
      ;; §8.1.3: `in implementation-dependent positions, preserving their
      ;; relative order' — as the last children here
      ;; each structural edit leaves text unmerged (NORMALISE NIL):
      ;; APPLY-UPDATES merges once every group is applied
      ((:insert-into :insert-into-as-last)
       (inserted-under target content (dom::pd-append-child target content nil) inherit-namespaces))
      (:insert-into-as-first
       (let ((first (first (dom:child-nodes target))))
         (inserted-under target content
                         (if first
                             (dom::pd-insert-before first content nil)
                             (dom::pd-append-child target content nil))
                         inherit-namespaces)))
      (:insert-before
       (inserted-under parent content (dom::pd-insert-before target content nil) inherit-namespaces))
      (:insert-after
       (inserted-under parent content (dom::pd-insert-after target content nil) inherit-namespaces))
      (:insert-attributes (apply-insert-attributes target content))
      (:delete (apply-delete target parent kind))
      (:replace-node (apply-replace-node target parent kind content inherit-namespaces))
      (:replace-value
       (dom::pd-set-content target (up-value p))
       ;; §8.1.9: an attribute's `upd:removeType($target) is invoked'; `If
       ;; $target is a text node that has a parent,
       ;; upd:removeType(parent($target)) is invoked.'
       (case kind
         (:attribute (remove-type target))
         (:text (when parent (remove-type parent)))))
      (:replace-element-content
       (dom::pd-replace-children target :with content :normalise nil)
       ;; §8.1.10: `upd:removeType($target) is invoked.'
       (remove-type target))
      (:rename
       (destructuring-bind (prefix local uri) (up-value p)
         (dom::pd-rename target prefix local uri))
       ;; §8.1.11: `upd:removeType($target) is invoked' for an element or
       ;; an attribute; a renamed xml:id is an ID by its name
       (when (member kind '(:element :attribute))
         (remove-type target)))
      (:put (apply-put p)))))

(defun primitive-children-parent (p)
  "The node whose children primitive P changes, asked BEFORE any primitive
   is applied (a deleted node's parent is gone after): an insert into's
   or a replaceElementContent's target, the parent of an insert before
   or after's, a delete's or a replaceNode's target that is no attribute;
   NIL for any other. APPLY-UPDATES merges these nodes' text once every
   group is applied."
  (let ((target (up-target p)))
    (case (up-kind p)
      ((:insert-into :insert-into-as-first :insert-into-as-last :replace-element-content)
       target)
      ((:insert-before :insert-after :delete :replace-node)
       (and (not (eq (dom:node-type target) :attribute))
            (dom:parent-node target))))))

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
   hooks (XSLT::SCHEMA-VALIDATION-ANNOTATE-HOOK, its whitespace twin), so
   the correspondence is identity and every node keeps its identity — the
   `implementation-dependent way' the mapping is kept. The validate
   expression's refusals are EVAL-VALIDATE's, through its owners: strict
   with no top-level declaration for the root XQDY0084
   (REQUIRE-TOP-LEVEL-DECLARATION); invalid, the ID/IDREF rules included
   for a document node (VALIDATION-ROOT-VIOLATIONS), XQDY0027 — `This step
   may raise an error [err:XQDY0027] if $top is found to be invalid.' NOT
   DONE: `For each node $nV in $topV that does not have a corresponding
   node in $top, insert the node $nV' — an element's default or fixed value
   the assessment supplies is not inserted (XSLT::VALIDATE-DOCUMENT-
   APPLYING-DEFAULTS inserts one by copying, which identity forbids here).
   internal record plan-0480."
  (when (and (member mode '(:strict :lax))
             (member (dom:node-type top) '(:document :element)))
    (let ((eval:*in-scope-schema-vocabularies* schemas))
      (when (and (eq mode :strict)
                 (or (eq (dom:node-type top) :element)
                     (find :element (dom:child-nodes top) :key #'dom:node-type)))
        (require-top-level-declaration top))
      (multiple-value-bind (violations root-found-p xsi-type-unresolved-p document-violations)
          (cl-xml-vocabularies/xsd:validate-instance
           top (schema-import-closure schemas)
           :mode mode
           :annotate (xslt::schema-validation-annotate-hook)
           :mark-insignificant-whitespace (xslt::schema-validation-insignificant-whitespace-hook))
        (declare (ignore root-found-p xsi-type-unresolved-p))
        (let ((all (validation-root-violations violations document-violations)))
          (when all
            (eval::eval-error :XQDY0027 "upd:revalidate (~(~a~)): the updated tree is not valid:~{~%  ~A~}"
                              mode all)))))))

(defun revalidate-marks (marks mode schemas)
  "XQUF 3.0 §8.2.3: `For each document or element node $top that was
   marked for revalidation by one of the earlier steps,
   upd:revalidate($top, $revalidation-mode) is invoked. Each of these
   nodes is then unmarked.' MARKS in the order marked; the unmarking is
   the end of APPLY-UPDATES' binding of *REVALIDATION-MARKS*."
  (dolist (top marks)
    (revalidate top mode schemas)))

(defun apply-updates (primitives &key (check t) (inherit-namespaces t) (revalidation :skip) schemas)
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
   puts (internal record plan-0480).
   ATOMIC (XQUF 3.0 §8.2.3: `if upd:applyUpdates raises an error, the
   resulting XDM instance reflects no changes'): every piece document a
   primitive targets is checkpointed (DOM::PD-CHECKPOINT) before the first
   edit and restored (DOM::PD-RESTORE) if anything after it fails — an
   edit, the text merge, a put's refusal, serialization or write. The puts
   are STAGED (PUT-TEXT: the updated node serialized, `As the final step')
   and written only once every edit has held (WRITE-PUT-TEXTS), so a
   failed list writes no file. Until internal record plan-0440 the checks before the first
   edit were the only atomicity, and a put was written before the next one
   failed."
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
           (checkpoints (mapcar #'dom::pd-checkpoint
                                (remove-duplicates (mapcar #'dom::pn-document roots))))
           (applied nil))
      (unwind-protect
           (progn
             (write-put-texts
              ;; the edits run outside any read extent: the snapshot has ended
              (let ((dom:*document-order-index* nil)
                    (dom::*read-borrows* '())
                    (*revalidation-marks* (list '())))
                (unless inherit-namespaces
                  (withhold-new-bindings primitives))
                ;; a default binding propagates under neither mode (internal record plan-0659)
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
                  ;; internal record plan-0332 each edit merged at once, into the earlier record
                  (mapc #'dom::pd-normalise-text parents))
                ;; upd:revalidate over each mark (§8.2.3), inside the
                ;; checkpoint: a refusal leaves no change
                (revalidate-marks (reverse (car *revalidation-marks*)) revalidation
                                  (union schemas eval:*in-scope-schema-vocabularies*))
                ;; `As the final step, all upd:put primitives on $pul are
                ;; applied': each refused or serialized here, written above
                ;; only once all of them are
                (loop for p in primitives
                      when (eq (up-kind p) :put) collect (put-text p))))
             (setf applied t))
        (unless applied
          (mapc #'dom::pd-restore checkpoints)))
      ;; an enclosing extent's numbering of an edited tree is stale
      (when outer
        (dolist (r roots) (remhash r outer))))))
