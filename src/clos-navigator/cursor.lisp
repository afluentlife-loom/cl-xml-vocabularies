;;;; cursor.lisp — Cursor + frame + attribute-handle structures.
;;;;
;;;; The cursor IS the composite holding (actor + path-back-to-root).
;;;; The actor stays a context-free CLOS instance; the cursor carries
;;;; the navigation context. The cursor's lifetime is the lifetime of
;;;; the navigation operation.

(in-package #:cl-xml-vocabularies/clos-navigator)

;;; -----------------------------------------------------------------
;;; Structures
;;; -----------------------------------------------------------------

(defstruct (cursor (:constructor %make-cursor)
                   (:print-object print-cursor))
  "Composite holding a node + path-back-to-root.

   NODE is one of:
     - a CLOS instance of xsd-complex-class (an element actor)
     - a string (mixed-content text node)
     - an ATTRIBUTE-HANDLE (an attribute cursor)

   PATH is a list of FRAME structs, closest-ancestor-first. The
   document-root cursor has an empty path."
  (node nil :read-only t)
  (path nil :type list :read-only t))

(defstruct frame
  "One step in a cursor's PATH. Records:
     - PARENT: the parent CLOS instance.
     - SLOT-NAME: the slot we descended into (typically 'content,
       but could be a different slot if the schema has structured
       sub-content).
     - INDEX: 0-based position within the slot list.

   Stored at navigation time so PARENT, NEXT-SIBLING, etc. are O(1)
   without re-scanning the parent's content list."
  (parent nil :read-only t)
  (slot-name nil :type symbol :read-only t)
  (index 0 :type integer :read-only t))

(defstruct attribute-handle
  "An attribute viewed as a navigable node. The handle holds enough
   to reach back to the parent and to render the attribute's qname
   for serialisation.

   PARENT is the CLOS instance owning the attribute slot.
   SLOT-NAME is the slot on PARENT carrying the value.
   QNAME is the attribute's element-side identity — a (URI . LOCAL)
   cons or a symbol."
  (parent nil :read-only t)
  (slot-name nil :type symbol :read-only t)
  (qname nil :read-only t))

(defun print-cursor (c stream)
  (format stream "#<cursor :node ~A :depth ~D>"
          (cond
            ((stringp (cursor-node c))
             (let ((s (cursor-node c)))
               (format nil "TEXT ~S~A" (subseq s 0 (min 20 (length s)))
                       (if (> (length s) 20) "..." ""))))
            ((attribute-handle-p (cursor-node c))
             (format nil "ATTR ~A"
                     (attribute-handle-qname (cursor-node c))))
            ((typep (cursor-node c) 'standard-object)
             (class-name (class-of (cursor-node c))))
            (t (cursor-node c)))
          (length (cursor-path c))))

;;; -----------------------------------------------------------------
;;; Public constructor
;;; -----------------------------------------------------------------

(defun make-cursor (node &optional path)
  "Build a cursor over NODE with PATH (default empty — root cursor)."
  (%make-cursor :node node :path (or path nil)))

;;; -----------------------------------------------------------------
;;; Lifecycle: enter
;;; -----------------------------------------------------------------

(defun enter (root &optional target)
  "Lift ROOT into a cursor at the document root, or — if TARGET is
   supplied — walk down from ROOT to find TARGET and return a cursor
   pointing at it.

   Returns NIL if TARGET is supplied but not reachable from ROOT.

   Note: the topic-map invariant means a bare CLOS instance has no
   intrinsic context. To get a cursor, you must supply the root
   from which it descends. ROOT itself can be reached just by
   passing it alone."
  (cond
    ((null target)
     (make-cursor root))
    ((eq root target)
     (make-cursor root))
    (t (find-cursor root target))))

(defun find-cursor (root target)
  "Walk down from ROOT looking for TARGET (eq comparison). Return
   a cursor at TARGET, or NIL if not found. Internal — used by
   ENTER's two-arg path."
  (when (eq root target)
    (return-from find-cursor (make-cursor root)))
  (let ((found nil))
    (labels ((walk (node path)
               (when found (return-from walk))
               (cond
                 ((eq node target)
                  (setf found (make-cursor target (reverse path))))
                 ((and (typep node 'standard-object)
                       (typep (class-of node) 'xsd:xsd-complex-class))
                  (let ((slot (navigator-content-slot (class-of node))))
                    (when (and slot (slot-boundp node slot))
                      (loop for child in (slot-value node slot)
                            for i from 0
                            until found
                            do (walk child
                                     (cons (make-frame :parent node
                                                       :slot-name slot
                                                       :index i)
                                           path)))))))))
      (walk root nil)
      found)))

;;; -----------------------------------------------------------------
;;; Generic dispatch on metaclass
;;; -----------------------------------------------------------------

(defgeneric navigator-content-slot (class)
  (:documentation
   "Return the slot symbol holding ordered children for instances
    of CLASS, or NIL if the class has no element-children slot
    (e.g. simple-content types like CT_Text). The cursor protocol
    delegates here so it generalises across schema-derived
    metaclasses (xsd-complex-class today, code-dom-class tomorrow,
    etc.)."))

(defmethod navigator-content-slot ((class xsd:xsd-complex-class))
  ;; the engine's slot, named in the XSD package (internal record of 2026-11-19): the class
  ;; name's package holds the vocabulary's `content', an element or an
  ;; attribute, which this answered while the slot was named there
  (let ((content-sym 'xsd:content))
    (and (find content-sym (closer-mop:class-slots class)
               :key #'closer-mop:slot-definition-name)
         content-sym)))

(defmethod navigator-content-slot ((class t))
  nil)

(defgeneric navigator-attribute-slots (class)
  (:documentation
   "Return the list of slot definitions tagged as XSD attributes
    on CLASS — the slots whose XSD :role is :attribute. These
    are surfaced via the attribute axis."))

(defmethod navigator-attribute-slots ((class xsd:xsd-complex-class))
  ;; The :role discriminator lives on slot definitions in the MOP
  ;; layer. For the current install-classes implementation, attribute
  ;; slots are everything that isn't 'content / 'simple-content /
  ;; 'extension-attrs.
  ;; (the XSD package's symbols since internal record of 2026-11-19: an attribute `content' is
  ;; an attribute slot, no longer taken for the content slot)
  (loop for slot in (closer-mop:class-slots class)
        for name = (closer-mop:slot-definition-name slot)
        unless (member name '(xsd:content xsd:simple-content xsd:extension-attrs))
          collect slot))

(defmethod navigator-attribute-slots ((class t))
  nil)

(defgeneric navigator-element-name (class instance parent-type)
  (:documentation
   "Resolve the element local-name for INSTANCE inside its parent.
    Walks PARENT-TYPE's content-model to find the matching element-
    decl; falls back to a class-name convention when no parent
    context is available (e.g. document root)."))

(defmethod navigator-element-name ((class xsd:xsd-complex-class)
                                   instance parent-type)
  (or (and parent-type
           (cl-xml-vocabularies/xsd::child-element-name
             parent-type instance))
      (cl-xml-vocabularies/xsd::default-element-name-from-class-name
        (class-name class))))

(defmethod navigator-element-name ((class t) instance parent-type)
  (declare (ignore instance parent-type))
  nil)
