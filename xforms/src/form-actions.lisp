;;;; xforms/src/form-actions.lisp — the XForms actions (XForms 1.1 §10) run
;;;; from the IR's <action> data (actions.xsl, X4c), and the FormModel's
;;;; section 2.1 write surface (XF1, 2026-10-17); its change feed is
;;;; form-feed.lisp (XF3).
;;;;
;;;; An action's in-scope evaluation context is IN-SCOPE-CONTEXT's
;;;; (form-events.lisp); insert's and delete's context attribute amends it
;;;; (XForms 1.1 §10.3, §10.4); if and while are evaluated in it before each
;;;; execution (XForms 1.1 §10.17, §10.18).

(in-package #:cl-xml-vocabularies-xforms)

;;; ── The IR's action data ─────────────────────────────────────────────

(defun action-expression (action attribute)
  "The expression ACTION's ATTRIBUTE holds, or NIL (actions.xsl's
   <expression attribute=…>)."
  (let ((x (find attribute (named-children action "expression") :key (lambda (x) (attr x "attribute")) :test #'equal)))
    (and x (attr x "expr"))))

(defun action-argument (fm action name attribute ctx event)
  "An action's value given by a child element NAME (its value expression,
   else its text) or else the attribute ATTRIBUTE — the child takes
   precedence (XForms 1.1 §10.6.1, §10.7.1, §10.8.1 – §10.8.3: \"If both are
   given, the element takes precedence\")."
  (let ((arg (find name (named-children action "argument") :key (lambda (a) (attr a "name")) :test #'equal)))
    (cond ((null arg) (and attribute (attr action attribute)))
          ((named-children arg "expression")
           (fm-string fm (attr (first (named-children arg "expression")) "expr") ctx :event event :on-error :value))
          (t (attr arg "text")))))

(defun child-actions (action)
  (named-children action "action"))

(defun action-model (fm action ctx)
  (or (find-model fm (attr action "model")) (node-model fm ctx) (first (form-model-models fm))))

;;; ── Running an action ────────────────────────────────────────────────

(defun action-context (fm action event)
  "ACTION's in-scope evaluation context node, and, for insert and delete,
   the node its context attribute selects (XForms 1.1 §10.3: \"the first node
   of the nodeset is used as the new in-scope evaluation context node\"):
   (values NODE TERMINATED), TERMINATED when that selection is empty."
  (let* ((rctx (fm-event-rctx event))
         (ctx (in-scope-context fm action rctx))
         (amend (action-expression action "context")))
    (if (and amend (member (attr action "kind") '("insert" "delete") :test #'string=))
        (let ((node (first (fm-nodes fm amend ctx :event (fm-event-context event) :target action))))
          (values node (null node)))
        (values ctx nil))))

(defun action-guard (fm action ctx event)
  "XForms 1.1 §10.17 and §10.18: if and while, each converted as by
   boolean(); with both, \"the expressions of both attributes must evaluate
   to true before each iterative execution\"."
  (flet ((test (attribute)
           (let ((x (action-expression action attribute)))
             (or (null x) (fm-boolean fm x ctx :event (fm-event-context event) :target action)))))
    (and (test "if") (test "while"))))

(defun perform-action (fm action event)
  "Run ACTION for EVENT: once, or while its while holds, each time with its
   context re-evaluated (XForms 1.1 §10.18: \"context is re-evaluated before
   each iteration\")."
  (loop
    (multiple-value-bind (ctx terminated) (action-context fm action event)
      (when (or terminated (not (action-guard fm action ctx event))) (return))
      (execute-action fm action ctx event)
      (unless (action-expression action "while") (return)))))

(defun execute-action (fm action ctx event)
  "One execution of ACTION, by kind (XForms 1.1 §10.1 – §10.16)."
  (let ((kind (attr action "kind")))
    (when (equal (attr action "update-first") "true") (deferred-update fm))
    (cond ((string= kind "action") (dolist (a (child-actions action)) (perform-action fm a event)))
          ((string= kind "setvalue") (action-setvalue fm action ctx event))
          ((string= kind "insert") (action-insert fm action ctx event))
          ((string= kind "delete") (action-delete fm action ctx event))
          ((string= kind "setindex") (action-setindex fm action ctx event))
          ((string= kind "toggle") (action-toggle fm action ctx event))
          ((string= kind "setfocus")
           (multiple-value-bind (e rctx) (resolve-id fm (action-argument fm action "control" "control" ctx event)
                                                     (fm-event-rctx event))
             (when e (dispatch-event fm "xforms-focus" e :rctx rctx))))
          ((string= kind "dispatch") (action-dispatch fm action ctx event))
          ((member kind '("rebuild" "recalculate" "revalidate" "refresh") :test #'string=)
           (model-behavior fm (action-model fm action ctx) (intern (string-upcase kind) :keyword)))
          ((string= kind "reset") (dispatch-event fm "xforms-reset" (fm-model-ir (action-model fm action ctx))))
          ((string= kind "message") (action-message fm action ctx event))
          ((string= kind "load") (push (list "load" (attr action "resource")) (form-model-trace fm)))
          ((string= kind "send") (unsupported fm "submission" (format nil "send ~@[~a~]" (attr action "submission")))))))

(defun action-nodes (fm action ctx event)
  "The nodes ACTION's binding selects in CTX (its bind's, or its ref's)."
  (if (attr action "bind")
      (ui-binding-nodes fm action (fm-event-rctx event))
      (and (attr action "ref")
           (fm-nodes fm (attr action "ref") ctx :event (fm-event-context event) :on-error :binding :target action))))

(defun write-value-and-flag (fm node value)
  "VALUE written in NODE, then the flags a setvalue sets, \"for recalculate,
   revalidate and refresh\" (XForms 1.1 §10.2), on NODE's model — asked for
   before the write, since a text node given \"\" is eliminated by it and has
   none after (internal record of 2026-12-03)."
  (let ((model (node-model fm node)))
    (write-node-value fm node value)
    (apply #'set-flags model '(:recalculate :revalidate :refresh))))

;;; ── setvalue (XForms 1.1 §10.2) ──────────────────────────────────────

(defun action-setvalue (fm action ctx event)
  "\"This action has no effect if the Single Node Binding does not select an
   instance data node or if a readonly instance data node is selected\"; the
   value is its value expression's string — \"An empty string is used if the
   XPath evaluation fails\" — evaluated with the bound node as context, else
   its content; then the flags for recalculate, revalidate and refresh."
  (let ((node (first (action-nodes fm action ctx event))))
    (when (and node (not (readonly-p fm node)))
      (let ((value (let ((x (action-expression action "value")))
                     (if x
                         (fm-string fm x node :in-scope ctx :event (fm-event-context event) :on-error :value)
                         (or (attr action "text") "")))))
        (write-value-and-flag fm node value)))))

;;; ── Repeats around a structural change (XForms 1.1 §9.3.3) ──────────

(defun runtime-repeats (fm)
  "Every run-time repeat with its collection and index: (REPEAT RCTX ITEMS
   INDEX)."
  (loop for (e . rctx) in (ui-objects fm)
        when (string= (ir-name e) "repeat")
          collect (list e rctx (repeat-items fm e rctx) (repeat-index fm e rctx))))

(defun update-indexes-after-insert (fm inserted)
  "\"the repeat index must be updated to indicate the repeat item
   corresponding to the last node added by the insert\" (XForms 1.1 §9.3.3),
   for each repeat whose collection gained one. A node is added when it was
   inserted or lies inside a node that was — a container inserted with its
   items, as a submission's instance replacement does (§11.10: \"performed by
   the insert action\"). A repeat the insert itself created, inside a new
   item, is initialized (§9.3.3), not moved."
  (flet ((added-p (n) (loop for a = n then (nav:parent-node a) while a thereis (member a inserted))))
    (loop for (repeat rctx items) in (runtime-repeats fm)
          for last = (and (notany (lambda (cell) (added-p (cdr cell))) rctx)
                          (find-if #'added-p items :from-end t))
          when last do (set-repeat-index fm repeat rctx (1+ (position last items))))))

(defun update-indexes-after-delete (fm before)
  "XForms 1.1 §9.3.3's rules for each repeat BEFORE (RUNTIME-REPEATS taken
   before the delete) lost items from: 0 for an empty collection; the same
   item when it remains; else unchanged when the new size allows it, else
   the new size."
  (loop for (repeat rctx old index) in before
        for items = (repeat-items fm repeat rctx)
        unless (equal items old)
          do (let ((kept (and (plusp index) (nth (1- index) old))))
               (set-repeat-index fm repeat rctx
                                 (cond ((null items) 0)
                                       ((and kept (member kept items)) (1+ (position kept items)))
                                       ((>= (length items) index) index)
                                       (t (length items)))))))

;;; ── insert (XForms 1.1 §10.3) ────────────────────────────────────────

(defun location-index (fm expr nodes event)
  "The insert or delete location from AT (XForms 1.1 §10.3, §10.4): the
   expression evaluated with the first node as context, \"the context size
   is the size of the Node Set Binding node-set, and the context position is
   1\", rounded; non-positive is 1; NaN or past the end is the size."
  (let* ((n (fm-number fm expr (first nodes) :size (length nodes) :position 1 :event event))
         (size (length nodes)))
    (cond ((not (realp n)) size)
          (t (let ((r (floor (+ (rational n) 1/2))))
               (cond ((< r 1) 1) ((> r size) size) (t r)))))))

(defun instance-element-of (fm node)
  "The IR instance element of NODE's instance — the target of xforms-insert
   and xforms-delete (XForms 1.1 §4.4.1: \"Target: instance\")."
  (let ((i (node-instance fm node)))
    (and i (or (fm-instance-ir i) (fm-model-ir (fm-instance-model i))))))

(defun insert-origin (fm action ctx nodes event)
  "XForms 1.1 §10.3's origin node-set, by its processing steps: \"If the
   origin attribute is not given and the Node Set Binding node-set is empty,
   then the origin node-set is the empty node-set. Otherwise, if the origin
   attribute is not given, then the origin node-set consists of the last node
   of the Node Set Binding node-set. If the origin attribute is given, the
   origin node-set is the result of the evaluation of the origin attribute in
   the insert context\" — so a given origin selecting nothing leaves it
   empty, and the insert terminates (until 2026-10-17 the attribute's own
   description, \"resolves to a non-empty nodeset, then the result
   overrides\", let the default stand: the suite's 10.3.c); root nodes
   removed."
  (let ((x (action-expression action "origin")))
    (remove-if (lambda (n) (eq (nav:node-type n) :document))
               (if x
                   (fm-nodes fm x ctx :event (fm-event-context event))
                   (and nodes (last nodes))))))

(defun root-deleted (root insert)
  "An element cloned beside the root element ROOT: \"the instance root element is
   deleted before the cloned node is inserted at the target location\" (XForms 1.1
   §10.3), which is beside the node given, and that node stays (decision of 2026-12-04: it
   took that node's place, internal record of 2026-12-04 F6). Each is one edit of the layer, told as
   such; the answer is INSERT's CHANGE with ROOT among what it took out, so that a
   clone it deleted is no instance data (STANDING-CLONES), and the batch has the
   insert alone, as when the root element is the node given."
  (let* ((deleted (dom:apply-change :delete root))
         (change (funcall insert)))
    (and change
         (make-instance 'dom:change :kind (dom:change-kind change) :target (dom:change-target change)
                                    :parent (dom:change-parent change) :inserted (dom:change-inserted change)
                                    :removed (append (and deleted (dom:change-removed deleted)) (dom:change-removed change))))))

(defun insert-one (fm clone location sibling-p position &optional following (merge t))
  "Insert a copy of CLONE at its target location (XForms 1.1 §10.3): as a
   sibling of LOCATION before or after it, or into LOCATION as parent; an
   element beside a child of an instance's root node in place of the root
   element (ROOT-DELETED; internal record of 2026-12-04: it took that child's place), and a
   comment or processing instruction at the root element after it (decision
   1278: it was dropped);
   FOLLOWING, when CLONE is text, the text nodes cloned next, put in with it
   (TEXT-RUNS). The rules that choose the edit are here; the edit is
   DOM:APPLY-CHANGE's, an attribute of the name updated in place at once, and
   its text merged at once unless MERGE is NIL or it goes before a location: a
   merge would take the place of the clones still to come (INSERT-CLONES).
   Returns the CHANGE, its first inserted node the one inserted, or NIL when
   \"the target location is undefined\" or the node type conflicts."
  (declare (ignore fm))
  (let ((ltype (nav:node-type location)) (ctype (nav:node-type clone)) (clones (cons clone following)))
    (flet ((edit (kind target &optional (content clones))
             (dom:apply-change kind target :content content :merge (and merge (not (eq kind :insert-before))))))
      (cond ((and sibling-p (member ltype '(:attribute :document))) nil)
            ((and sibling-p (eq ctype :attribute)) nil)
            ((and sibling-p (null (ir-parent-node location))) nil)
            ((and sibling-p (eq (nav:node-type (nav:parent-node location)) :document))
             ;; the root element as location, or a node beside it: an element
             ;; deletes the root element and goes to the target location
             (let ((root (nav:document-element (nav:parent-node location))))
               (case ctype
                 (:element
                  (if (eq location root)
                      (edit :replace-node location)
                      (root-deleted root (lambda ()
                                           (edit (if (string= position "before") :insert-before :insert-after)
                                                 location)))))
                 ((:comment :processing-instruction)
                  ;; a root node's child too (XML 1.0 §2.8, Misc); at the root
                  ;; element position "is ignored" and the text names no side:
                  ;; after it, position's default (decision of 2026-12-04)
                  (edit (if (and (not (eq location root)) (string= position "before")) :insert-before :insert-after)
                        location)))))
            (sibling-p (edit (if (string= position "before") :insert-before :insert-after) location))
            ((eq ltype :document)
             (if (eq ctype :element)
                 (edit :replace-node (nav:document-element location))
                 (edit :replace-element-content location (append clones (nav:child-nodes location)))))
            ((not (eq ltype :element)) nil)
            ((eq ctype :attribute) (edit :insert-attributes location))
            (t (edit :insert-into-as-first location))))))

(defun ir-parent-node (node) (nav:parent-node node))

(defun text-runs (origin)
  "ORIGIN as lists, each a node and, when it is text, the text nodes cloned
   next: their clones will be one text node, so they are one edit. An
   attribute between two of them takes no place among the children."
  (let ((runs '()) (open nil))
    (dolist (node origin (nreverse runs))
      (let ((kind (nav:node-type node)))
        (if (and open (eq kind :text))
            (setf (rest (last open)) (list node))
            (let ((run (list node)))
              (push run runs)
              (unless (eq kind :attribute)
                (setf open (and (eq kind :text) run)))))))))

(defun node-apart (node)
  "A copy of NODE, an element or an attribute, in a tree of its own."
  (first (dom:change-inserted
          (dom:apply-change (if (eq (nav:node-type node) :attribute) :insert-attributes :insert-into-as-last)
                            (element-node "copy" nil) :content (list node)))))

(defun runs-as-they-stand (runs location sibling-p)
  "RUNS (TEXT-RUNS), each node an insert's earlier clones would change put as a
   copy made now: \"Each node in the origin node-set is cloned\" before any clone
   is inserted (XForms 1.1 §10.3). Such a node is an element that holds the place
   of the insert, or an attribute of the parent the insert is into, whose value a
   clone of its name replaces. The first run is copied before anything is changed,
   and what no edit reaches is copied as it is inserted (internal record of 2026-12-04)."
  (if (null (rest runs))
      runs
      (let ((holders (loop for n = (if sibling-p (nav:parent-node location) location) then (nav:parent-node n)
                           while n collect n)))
        (flet ((changed-p (node)
                 (case (nav:node-type node)
                   (:element (member node holders))
                   (:attribute (and (not sibling-p) (eq (nav:parent-node node) location))))))
          (cons (first runs)
                (loop for run in (rest runs)
                      collect (if (changed-p (first run)) (list (node-apart (first run))) run)))))))

(defun insert-clones (fm origin location sibling-p position)
  "Each node of ORIGIN cloned as it stood before the first went in
   (RUNS-AS-THEY-STAND) and inserted, \"in the order they were cloned\" (XForms
   1.1 §10.3): the CHANGEs, a run of text clones one. After a location
   or into a parent the first goes to its target location and each later one
   after the one before it (internal record of 2026-12-04: at the one location each stood before
   the last, the reverse of XForms 1.1's Appendix B.8); before a location each
   goes there. At the root element each element takes the place of the one before
   it, \"the instance root element is deleted before the cloned node is inserted\"
   (XForms 1.1 §10.3), so the last stays (internal record of 2026-12-04: the first did), and so
   beside a node beside the root element, where the first deleted the root
   element (internal record of 2026-12-04). No text node stands beside another (XDM 3.1 §6.7.1), so what
   several clones put off is merged once, after the last of them: merged at
   each, it took a text location away from the clones after the first
   (internal record of 2026-12-04), or a text clone beyond the text it stands before."
  (let* ((runs (runs-as-they-stand (text-runs origin) location sibling-p))
         (alone (null (rest (remove :attribute runs :key (lambda (run) (nav:node-type (first run)))))))
         (previous nil)
         (place location)
         (changes (loop for (clone . following) in runs
                        for change = (if (and previous (not (eq (nav:node-type clone) :attribute)))
                                         (insert-one fm clone previous t "after" following nil)
                                         (insert-one fm clone place sibling-p position following alone))
                        when (and change (dom:change-inserted change))
                          collect change
                          and do (case (dom:change-kind change)
                                   ((:insert-after :insert-into-as-first)
                                    (setf previous (first (last (dom:change-inserted change)))))
                                   (:replace-node
                                    (when (eq (dom:change-target change) place)
                                      (setf place (first (dom:change-inserted change))))
                                    ;; the one before it was the root element
                                    ;; beside a node (ROOT-DELETED, internal record of 2026-12-04)
                                    (when (eq (dom:change-target change) previous)
                                      (setf previous (first (dom:change-inserted change)))))))))
    (dom:merge-changed-text
     (remove-if-not (lambda (change)
                      (member (dom:change-kind change)
                              (if alone '(:insert-before) '(:insert-before :insert-after :insert-into-as-first))))
                    changes))
    changes))

(defun standing-clones (changes inserted)
  "INSERTED, the nodes CHANGES put in, without those a later one of CHANGES took
   out again: a clone at the root element that the next one replaced. It is one of
   the nodes inserted (XForms 1.1 §10.3) and no instance data."
  (let ((removed (loop for c in changes append (dom:change-removed c))))
    (if removed
        (remove-if (lambda (n) (member n removed)) inserted)
        inserted)))

(defun action-insert (fm action ctx event)
  "XForms 1.1 §10.3, step by step: the Node Set Binding in the insert
   context; terminate on an empty one without context, or with a context
   that is not an element; the origin; the insert location (AT); the readonly
   test; each origin node cloned in order to its target location, the clones'
   xsd:ID values made unique (MAKE-IDS-UNIQUE); the four
   flags; xforms-insert with its context information, the repeat indexes
   updated as it reaches the instance's parent in the capture phase."
  (let* ((nodes (action-nodes fm action ctx event))
         (context-given (action-expression action "context")))
    (when (and (null nodes) (or (not context-given) (not (eq (nav:node-type ctx) :element))))
      (return-from action-insert nil))
    (let ((origin (insert-origin fm action ctx nodes event)))
      (when (null origin) (return-from action-insert nil))
      (let* ((at (action-expression action "at"))
             (location (cond ((null nodes) ctx)
                             (at (nth (1- (location-index fm at nodes (fm-event-context event))) nodes))
                             (t (car (last nodes)))))
             (parent (if nodes (nav:parent-node location) location)))
        (when (and parent (member (nav:node-type parent) '(:element :attribute)) (readonly-p fm parent))
          (return-from action-insert nil))
        (let* ((changes (insert-clones fm origin location (and nodes t) (or (attr action "position") "after")))
               (inserted (mapcar (lambda (c) (first (dom:change-inserted c))) changes))
               (standing (standing-clones changes inserted)))
          (when inserted
            (let ((model (node-model fm (first standing))))
              ;; a schema's judgement is made afresh (P5): by an id() in a bind
              ;; that is asked which clones are IDs, and again after their
              ;; values moved, at revalidate or the next id() (internal record of 2026-12-04)
              (setf (fm-model-schema-stale model) t)
              (make-ids-unique fm standing)
              (apply #'set-flags model +deferred-flags+)
              (setf (fm-model-full-recalc model) t (fm-model-schema-stale model) t))
            (dolist (c changes) (record-change fm :inserted nil c))
            (update-indexes-after-insert fm inserted)
            (dispatch-event fm "xforms-insert" (instance-element-of fm (first standing))
                            :context (list (cons "inserted-nodes" inserted)
                                           (cons "origin-nodes" (if (action-expression action "origin") origin '()))
                                           (cons "insert-location-node" (list location))
                                           (cons "position" (or (attr action "position") "after"))))))))))

;;; ── delete (XForms 1.1 §10.4) ────────────────────────────────────────

(defun deletable-p (fm node with-location)
  "XForms 1.1 §10.4: without a delete location, \"each node … is deleted,
   except if the node is a readonly node, a namespace node, a root node, or
   the root document element of an instance\"; at a location, \"except if
   the node is the root document element of an instance or has a readonly
   parent node\"."
  (let ((parent (nav:parent-node node)))
    (and parent
         (not (eq (nav:node-type node) :document))
         (not (eq (nav:node-type parent) :document))
         (if with-location
             (not (and (member (nav:node-type parent) '(:element)) (readonly-p fm parent)))
             (not (readonly-p fm node))))))

(defun delete-nodes (nodes)
  "Each of NODES taken from its tree (XForms 1.1 §10.4: \"each node in the
   Node Set Binding node-set is deleted\"), its CHANGE, one for one, NIL for
   a node given twice. The text on both sides of them is merged once, after
   the last: merged at each, it took a text node still to be deleted into one
   that stays, or one that stays into one still to be deleted (internal record of 2026-12-03)."
  (let ((changes (mapcar (lambda (node) (dom:apply-change :delete node :merge nil)) nodes)))
    (dom:merge-changed-text changes)
    changes))

(defun action-delete (fm action ctx event)
  "XForms 1.1 §10.4: the Node Set Binding in the delete context (absent,
   the context node itself); the delete location from AT; the deletable
   nodes removed; the four flags; xforms-delete with deleted-nodes and
   delete-location, the repeat indexes updated as by its capture."
  (let* ((expressed (or (attr action "ref") (attr action "bind")))
         (nodes (if expressed (action-nodes fm action ctx event) (list ctx))))
    (when (null nodes) (return-from action-delete nil))
    (let* ((at (action-expression action "at"))
           (location (and at (location-index fm at nodes (fm-event-context event))))
           (doomed (remove-if-not (lambda (n) (deletable-p fm n location))
                                  (if location (list (nth (1- location) nodes)) nodes))))
      (when (null doomed) (return-from action-delete nil))
      (let ((target (instance-element-of fm (first doomed)))
            (model (node-model fm (first doomed)))
            (before (runtime-repeats fm)))
        (loop for n in doomed
              for change in (delete-nodes doomed)
              do (record-change fm :deleted n change))
        (apply #'set-flags model +deferred-flags+)
        ;; a schema's judgement is made afresh at revalidate (P5)
        (setf (fm-model-full-recalc model) t (fm-model-schema-stale model) t)
        (update-indexes-after-delete fm before)
        (dispatch-event fm "xforms-delete" target
                        :context (list (cons "deleted-nodes" doomed)
                                       (cons "delete-location" (if location (coerce location 'double-float) :nan))))))))

;;; ── setindex, toggle, dispatch, message ──────────────────────────────

(defun action-setindex (fm action ctx event)
  "XForms 1.1 §10.5: \"If the selected index is 0 or less, an
   xforms-scroll-first event is dispatched and the index is set to 1. If the
   selected index is greater than the index of the last repeat item, an
   xforms-scroll-last event is dispatched and the index is set to that of
   the last item. If the index evaluates to NaN the action has no effect.\""
  (multiple-value-bind (repeat rctx) (resolve-id fm (attr action "repeat") (fm-event-rctx event))
    (let ((n (and repeat (string= (ir-name repeat) "repeat")
                  (fm-number fm (action-expression action "index") ctx :event (fm-event-context event)))))
      (when (realp n)
        (let ((i (floor (+ (rational n) 1/2))) (size (length (repeat-items fm repeat rctx))))
          (cond ((< i 1) (dispatch-event fm "xforms-scroll-first" repeat :rctx rctx) (setf i (min 1 size)))
                ((> i size) (dispatch-event fm "xforms-scroll-last" repeat :rctx rctx) (setf i size)))
          (set-repeat-index fm repeat rctx i)
          (apply #'set-flags (or (find-model fm (attr repeat "model")) (first (form-model-models fm)))
                 '(:recalculate :revalidate :refresh)))))))

(defun selected-case (fm switch rctx)
  (let ((key (cons (attr switch "key") (mapcar #'cdr rctx))))
    (or (gethash key (form-model-selected-cases fm))
        (find "true" (named-children switch "case") :key (lambda (c) (attr c "selected")) :test #'equal))))

(defun action-toggle (fm action ctx event)
  "XForms 1.1 §10.6: xforms-deselect to the switch's selected case, the
   selection moved, xforms-select to the case just selected; no case of
   that id, no effect."
  (multiple-value-bind (case rctx) (resolve-id fm (action-argument fm action "case" "case" ctx event)
                                               (fm-event-rctx event))
    (when (and case (string= (ir-name case) "case"))
      (let* ((switch (ir-parent case)) (current (selected-case fm switch rctx)))
        (when current (dispatch-event fm "xforms-deselect" current :rctx rctx))
        (setf (gethash (cons (attr switch "key") (mapcar #'cdr rctx)) (form-model-selected-cases fm)) case)
        (dispatch-event fm "xforms-select" case :rctx rctx)))))

(defun xs-boolean-attr (value default)
  (cond ((null value) default)
        ((member (string-trim " " value) '("true" "1") :test #'string=) t)
        (t nil)))

(defun action-dispatch (fm action ctx event)
  "XForms 1.1 §10.8: the event named by name (or the name element) to the
   element targetid (or the targetid element) identifies; no name, or no
   target, no effect. A delay that is a non-negative integer queues it
   (\"unless an event with the same name and target element already exists
   on the delayed event queue\") for after the current operation."
  (let ((name (action-argument fm action "name" "name" ctx event))
        (id (or (action-argument fm action "targetid" "targetid" ctx event) (attr action "target")))
        (delay (action-argument fm action "delay" "delay" ctx event)))
    (when (and name (plusp (length name)))
      (multiple-value-bind (target rctx) (resolve-id fm id (fm-event-rctx event))
        (when target
          (let ((args (list :rctx rctx
                            :bubbles (xs-boolean-attr (attr action "bubbles") t)
                            :cancelable (xs-boolean-attr (attr action "cancelable") t))))
            (if (and delay (every #'digit-char-p delay) (plusp (length delay)))
                (unless (find-if (lambda (d) (and (string= (first d) name) (eq (second d) target)))
                                 (form-model-delayed fm))
                  (setf (form-model-delayed fm) (append (form-model-delayed fm) (list (list* name target args)))))
                (apply #'dispatch-event fm name target args))))))))

(defun action-message (fm action ctx event)
  "XForms 1.1 §10.16: the message from the Single Node Binding, else the
   inline text (\"the order of precedence is: single node binding
   attributes, inline text\"), at its level (default modal)."
  (let ((text (if (or (attr action "ref") (attr action "bind"))
                  (let ((node (first (action-nodes fm action ctx event)))) (if node (nav:string-value node) ""))
                  (or (attr action "text") ""))))
    (push (list (or (attr action "level") "modal") text) (form-model-messages fm))))

;;; ── Operations: the section 2.1 write surface ───────────────────────

(defun process-delayed (fm)
  (loop while (form-model-delayed fm)
        do (destructuring-bind (name target &rest args) (pop (form-model-delayed fm))
             (apply #'dispatch-event fm name target args))))

(defun run-operation (fm thunk)
  "One host operation: THUNK, then the delayed events it queued, then one
   change batch. A fatal XForms exception halts the model: it is marked
   halted on the exception's event, and every later operation is refused,
   FORM-MODEL-HALTED, before anything runs or is published (decision of 2026-11-15).
   The halting operation still closes its batch, after the mark: what it
   wrote before the fatal error is published, so the feed announces what
   the next frame shows (decision of 2026-11-15). It is closed in the handler, at the
   signal, before the unwind, so every handler a host established around
   the operation — a HANDLER-BIND's as well as a HANDLER-CASE's — runs with
   the batch delivered (decision of 2026-11-16). Every host write comes through here,
   initialization included."
  (when (form-model-halted-on fm)
    (error 'form-model-halted :event (form-model-halted-on fm)))
  (handler-bind ((xforms-fatal (lambda (c)
                                 (setf (xforms-fatal-form-model c) fm
                                       (form-model-halted-on fm) (xforms-fatal-event c))
                                 (close-batch fm))))
    (multiple-value-prog1 (funcall thunk)
      (process-delayed fm)
      (close-batch fm))))

(defmacro with-perform ((fm) &body body)
  "The design note's section 2.1 perform { … }: BODY's writes as ONE action
   sequence — the deferred update runs once, at its end — yielding ONE
   change batch. Returns BODY's values."
  (let ((f (gensym "FM")))
    `(let ((,f ,fm))
       (run-operation ,f (lambda ()
                           (if (form-model-outermost ,f)
                               (progn ,@body)
                               (multiple-value-prog1
                                   (progn
                                     (setf (form-model-outermost ,f) t)
                                     (unwind-protect (progn ,@body) (setf (form-model-outermost ,f) nil)))
                                 (deferred-update ,f))))))))

(defun write-value (fm node value)
  "VALUE into NODE as a user's or host's write: readonly means no effect,
   reported :IGNORED-READONLY (the design note's section 2.1: \"Readonly
   means `no effect' (XForms 1.1 §10.2), reported as .ignoredReadonly, not
   thrown\")."
  (if (readonly-p fm node)
      :ignored-readonly
      (progn (write-value-and-flag fm node value)
             t)))

(defun form-model-set-value (fm value bind-key &optional in)
  "setValue(String, BindKey, in: ItemRef?) → the revision, or
   :IGNORED-READONLY."
  (let ((node (first (bind-nodes-in fm bind-key in))))
    (unless node (error 'form-model-unsupported :what "a bind that selects no node" :detail bind-key))
    (let ((r (with-perform (fm) (write-value fm node value))))
      (if (eq r :ignored-readonly) r (form-model-revision fm)))))

(defun control-for-node (fm node)
  (find-if (lambda (o) (and (string= (ir-name (car o)) "control")
                            (eq node (first (ui-binding-nodes fm (car o) (cdr o))))))
           (ui-objects fm)))

(defun form-model-input (fm node text)
  "The user enters TEXT in the control bound to NODE: the value placed into
   the node, then XForms 1.1 §4.6.7's value-change sequence (xforms-
   recalculate, xforms-revalidate, xforms-refresh, which dispatches the
   notification events)."
  (with-perform (fm) (write-value fm node text)))

(defun find-control (fm &key label id)
  "The run-time control whose label is LABEL (whitespace collapsed) or
   whose id is ID; in a repeat, the item at its index."
  (find-if (lambda (o)
             (let ((e (car o)))
               (and (string= (ir-name e) "control")
                    (or (and id (equal (attr e "id") id))
                        (and label (let ((l (first (named-children e "label"))))
                                     (and l (equal (attr l "text") label)))))
                    (loop for (key . item) in (cdr o)
                          for repeat = (find key (ir-ancestors e) :key (lambda (a) (attr a "key")) :test #'equal)
                          always (eq item (index-item fm repeat (cdr (member (assoc key (cdr o)) (cdr o)))))))))
           (ui-objects fm)))

(defun form-model-activate (fm &key label id)
  "Activate the control (a trigger) with LABEL or ID: XForms 1.1 §4.6.8,
   DOMActivate. NIL when no such control exists."
  (let ((o (find-control fm :label label :id id)))
    (when o
      (run-operation fm (lambda () (dispatch-event fm "DOMActivate" (car o) :rctx (cdr o))))
      t)))

(defun form-model-dispatch (fm name id)
  "Dispatch the event NAME to the element whose id is ID — the default
   model when ID is NIL — as a host's event. NIL when ID names nothing."
  (multiple-value-bind (target rctx)
      (if id (resolve-id fm id '()) (values (fm-model-ir (first (form-model-models fm))) '()))
    (when target
      (run-operation fm (lambda () (dispatch-event fm name target :rctx rctx)))
      t)))

(defun set-index-of (fm repeat rctx index)
  "The run-time REPEAT's index set to INDEX, clamped to its items, in one
   perform with the flags setindex sets (XForms 1.1 §10.5): the one door a
   host's setIndex goes through, by id (FORM-MODEL-SET-INDEX) or by a
   target's feed key (FORM-CONTROLLER-ACTION; intel-xsw X1, 2026-10-22)."
  (with-perform (fm)
    (set-repeat-index fm repeat rctx (max 0 (min index (length (repeat-items fm repeat rctx)))))
    (apply #'set-flags (or (find-model fm (attr repeat "model")) (first (form-model-models fm)))
           '(:recalculate :revalidate :refresh))))

(defun form-model-set-index (fm repeat-id index)
  "setIndex(RepeatKey, Int), as the setindex action does it (XForms 1.1
   §10.5) — by the repeat's id."
  (multiple-value-bind (repeat rctx) (resolve-id fm repeat-id '())
    (when (and repeat (string= (ir-name repeat) "repeat"))
      (set-index-of fm repeat rctx index)
      (form-model-revision fm))))

(defun form-model-message-log (fm)
  "The messages shown so far, oldest first: (LEVEL TEXT) each."
  (reverse (form-model-messages fm)))

(defun form-model-event-log (fm)
  "The events dispatched so far, oldest first: (NAME TARGET) each."
  (reverse (form-model-trace fm)))
