;;;; mutate.lisp — Mutation operators that publish typed events.
;;;;
;;;; Each operator does two things:
;;;;   1. Mutates the actor tree in place (imperative strategy).
;;;;   2. Publishes a typed event by bumping the appropriate
;;;;      version cell — *structural-version* / *attribute-version* /
;;;;      *text-version* / *presentation-version*.
;;;;
;;;; Maps subscribed to those version cells lazily invalidate; their
;;;; formulas re-run on the next read. Maps that don't subscribe to
;;;; a given mutation class are entirely unaffected — paying nothing
;;;; for mutations they don't care about.
;;;;
;;;; Operators return a fresh cursor at the mutation site (rather
;;;; than the input cursor) so callers always have a valid cursor
;;;; into the post-mutation tree. Existing cursors held externally
;;;; that referenced the mutated branch may go stale — the imperative
;;;; trade-off, accepted for first cut. Functional-cursor support is
;;;; a future bite.

(in-package #:cl-xml-vocabularies/clos-navigator)

;;; ===================================================================
;;; Compositor lookup — the schema-driven dispatch point for reorder.
;;; ===================================================================

(defun parent-compositor (parent-instance)
  "Return the compositor keyword (:sequence :all :choice) of
   PARENT-INSTANCE's content-model, or NIL when no model-group is
   defined. Reorder operations dispatch on this:

     :sequence → bump-structural   (order is intrinsic identity)
     :all      → bump-presentation (order is presentation choice)
     :choice   → bump-structural   (different alternative = different ID)
     NIL       → bump-structural   (conservative default)"
  (let* ((cls (class-of parent-instance))
         (ct (and (typep cls 'xsd:xsd-complex-class)
                  (xsd:class-xsd-type cls)))
         (cm (and ct (xsd:xsd-complex-type-content-model ct)))
         (term (and cm (xsd:particle-term cm))))
    (and term
         (typep term 'xsd:xsd-model-group)
         (xsd:model-group-compositor term))))

(defun reorder-bump-fn (parent-instance)
  "Choose which version cell to bump for a reorder operation on
   PARENT-INSTANCE, per its schema compositor."
  (case (parent-compositor parent-instance)
    (:all #'bump-presentation)
    (otherwise #'bump-structural)))

;;; ===================================================================
;;; Attribute slot lookup helpers
;;; ===================================================================

(defun resolve-attribute-slot (cursor designator)
  "Resolve DESIGNATOR (symbol or string) to a slot-name symbol on
   CURSOR's element. Symbols are returned as-is (after a sanity
   check); strings are matched by local-name against the class's
   attribute slots. Returns NIL when DESIGNATOR doesn't name an
   attribute slot of CURSOR's class."
  (let* ((node (cursor-node cursor))
         (cls (class-of node))
         (attr-slots (navigator-attribute-slots cls)))
    (cond
      ((symbolp designator)
       (and (find designator attr-slots
                  :key #'closer-mop:slot-definition-name)
            designator))
      ((stringp designator)
       (let ((found (find designator attr-slots
                          :key (lambda (s)
                                 (symbol-name
                                   (closer-mop:slot-definition-name s)))
                          :test #'string=)))
         (and found (closer-mop:slot-definition-name found))))
      (t nil))))

;;; ===================================================================
;;; Mutation operators
;;; ===================================================================

(defun set-attribute (cursor designator value)
  "Set CURSOR's element's attribute slot named by DESIGNATOR to VALUE.
   DESIGNATOR may be a symbol (slot name in the schema package) or a
   string (local-name; matched case-sensitively against the class's
   attribute slots).

   Bumps *attribute-version*. Maps that subscribe to attribute
   mutations invalidate; structural maps are unaffected.

   Errors:
     - When CURSOR is not an element cursor.
     - When DESIGNATOR doesn't resolve to an attribute slot of
       CURSOR's class.

   Returns the original CURSOR (unchanged identity; the slot value
   on the underlying instance is mutated)."
  (unless (eq (node-kind cursor) :element)
    (error "set-attribute: cursor is not on an element node (~A)"
           (node-kind cursor)))
  (let ((slot-name (resolve-attribute-slot cursor designator)))
    (unless slot-name
      (error "set-attribute: ~S does not name an attribute slot of ~A"
             designator (class-name (class-of (cursor-node cursor)))))
    (let ((xsd:*skip-slot-validation* t))
      (setf (slot-value (cursor-node cursor) slot-name) value))
    (bump-attribute)
    cursor))

(defun set-text (cursor new-string)
  "Replace the text content at CURSOR with NEW-STRING.

   For a text-node cursor (mixed-content text inside a content list):
   replaces the string at the cursor's position in the parent's
   content slot.

   For a simple-content element cursor (CT_Text-like): mutates the
   simple-content slot.

   Errors:
     - When CURSOR is not on a text node or simple-content element.
     - When NEW-STRING is not a string.

   Bumps *text-version*. Returns a fresh cursor pointing at the new
   value (since the underlying string identity may have changed)."
  (unless (stringp new-string)
    (error "set-text: NEW-STRING must be a string, got ~S" new-string))
  (cond
    ;; Text-node case: replace string at frame's index in parent slot.
    ((eq (node-kind cursor) :text)
     (let* ((frame (first (cursor-path cursor)))
            (parent (frame-parent frame))
            (slot (frame-slot-name frame))
            (idx (frame-index frame))
            (children (slot-value parent slot)))
       (setf (nth idx children) new-string)
       (bump-text)
       (make-cursor new-string (cursor-path cursor))))
    ;; Element with simple-content slot: mutate that slot.
    ((eq (node-kind cursor) :element)
     (let* ((node (cursor-node cursor))
            (cls (class-of node))
            ;; the XSD package's slot (internal record of 2026-11-19)
            (sc-sym 'xsd:simple-content))
       (unless (and sc-sym
                    (find sc-sym (closer-mop:class-slots cls)
                          :key #'closer-mop:slot-definition-name))
         (error "set-text: ~A is not a simple-content element"
                (class-name cls)))
       (let ((xsd:*skip-slot-validation* t))
         (setf (slot-value node sc-sym) new-string))
       (bump-text)
       cursor))
    (t (error "set-text: cursor must be on text or simple-content element"))))

;;; -------------------------------------------------------------------
;;; Structural mutations — children
;;; -------------------------------------------------------------------

(defun %require-element-cursor (cursor caller)
  (unless (eq (node-kind cursor) :element)
    (error "~A: cursor must be on an element, not ~A"
           caller (node-kind cursor)))
  (let ((node (cursor-node cursor))
        (slot (navigator-content-slot (class-of (cursor-node cursor)))))
    (unless slot
      (error "~A: ~A has no content slot"
             caller (class-name (class-of node))))
    (values node slot)))

(defun insert-child (parent-cursor index new-node)
  "Insert NEW-NODE at INDEX in PARENT-CURSOR's content list.
   INDEX is 0-based; supplying (length children) appends.

   Bumps *structural-version*. Returns a fresh cursor pointing at
   the newly-inserted child."
  (multiple-value-bind (parent slot)
      (%require-element-cursor parent-cursor 'insert-child)
    (let* ((children (and (slot-boundp parent slot)
                          (slot-value parent slot)))
           (count (length children))
           (idx (max 0 (min index count)))
           (new-children (append (subseq children 0 idx)
                                 (list new-node)
                                 (subseq children idx))))
      (setf (slot-value parent slot) new-children)
      (bump-structural)
      (make-cursor new-node
                   (cons (make-frame :parent parent
                                     :slot-name slot
                                     :index idx)
                         (cursor-path parent-cursor))))))

(defun append-child (parent-cursor new-node)
  "Insert NEW-NODE at the end of PARENT-CURSOR's content list.
   Convenience for the common case. Returns a cursor at the
   appended child."
  (multiple-value-bind (parent slot)
      (%require-element-cursor parent-cursor 'append-child)
    (let ((count (if (slot-boundp parent slot)
                     (length (slot-value parent slot))
                     0)))
      (insert-child parent-cursor count new-node))))

(defun insert-before (sibling-cursor new-node)
  "Insert NEW-NODE immediately before SIBLING-CURSOR in their shared
   parent's content list. Returns a cursor at the inserted child.
   Errors when SIBLING-CURSOR is at the root (no parent)."
  (let ((path (cursor-path sibling-cursor)))
    (unless path
      (error "insert-before: cursor has no parent (root cursor)"))
    (let* ((frame (first path))
           (parent-cursor (make-cursor (frame-parent frame)
                                       (rest path)))
           (idx (frame-index frame)))
      (insert-child parent-cursor idx new-node))))

(defun insert-after (sibling-cursor new-node)
  "Insert NEW-NODE immediately after SIBLING-CURSOR. Returns a
   cursor at the inserted child."
  (let ((path (cursor-path sibling-cursor)))
    (unless path
      (error "insert-after: cursor has no parent (root cursor)"))
    (let* ((frame (first path))
           (parent-cursor (make-cursor (frame-parent frame)
                                       (rest path)))
           (idx (1+ (frame-index frame))))
      (insert-child parent-cursor idx new-node))))

(defun remove-child (cursor)
  "Remove CURSOR's node from its parent's content list.

   Bumps *structural-version*. Returns a cursor pointing at the
   parent (which is still valid). The input CURSOR becomes stale.

   Errors when CURSOR is at the root."
  (let ((path (cursor-path cursor)))
    (unless path
      (error "remove-child: cursor has no parent (root cursor)"))
    (let* ((frame (first path))
           (parent (frame-parent frame))
           (slot (frame-slot-name frame))
           (idx (frame-index frame))
           (children (slot-value parent slot))
           (new-children (append (subseq children 0 idx)
                                 (subseq children (1+ idx)))))
      (setf (slot-value parent slot) new-children)
      (bump-structural)
      (make-cursor parent (rest path)))))

(defun reorder-children (parent-cursor new-order)
  "Reorder PARENT-CURSOR's children. NEW-ORDER is a list of the
   children in their new order — must contain exactly the same
   elements (eq-equal) as the existing content list.

   Schema-driven event class:
     - xs:sequence parent → *structural-version* (order is identity)
     - xs:all parent      → *presentation-version* (order is choice)
     - xs:choice / NIL    → *structural-version* (conservative)

   Returns PARENT-CURSOR (unchanged)."
  (multiple-value-bind (parent slot)
      (%require-element-cursor parent-cursor 'reorder-children)
    (let ((existing (and (slot-boundp parent slot)
                         (slot-value parent slot)))
          (new (copy-list new-order)))
      (unless (= (length existing) (length new))
        (error "reorder-children: NEW-ORDER length ~D doesn't match existing ~D"
               (length new) (length existing)))
      (unless (every (lambda (n) (member n existing :test #'eq))
                     new)
        (error "reorder-children: NEW-ORDER must be a permutation of existing children"))
      (setf (slot-value parent slot) new)
      (funcall (reorder-bump-fn parent))
      parent-cursor)))
