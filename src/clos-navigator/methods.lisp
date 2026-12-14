;;;; methods.lisp — Read-protocol method implementations on cursors.
;;;;
;;;; The cursor IS the navigation context; methods specialise on
;;;; CURSOR (text, element, attribute) and dispatch to the metaclass-
;;;; specific generics in cursor.lisp for schema-aware behaviour.

(in-package #:cl-xml-vocabularies/clos-navigator)

;;; -----------------------------------------------------------------
;;; Identity / shape
;;; -----------------------------------------------------------------

(defgeneric node-kind (thing)
  (:documentation
   "Classify THING into one of: :document :element :text :attribute.

    A root cursor (empty path) on a schema-derived instance returns
    :document; deeper element-instance cursors return :element."))

(defmethod node-kind ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) :text)
      ((attribute-handle-p node) :attribute)
      ((null (cursor-path c)) :document)
      (t :element))))

(defgeneric name (thing)
  (:documentation
   "Local-name string for an element or attribute cursor; NIL for
    text nodes. Element-name resolution walks the parent's content-
    model so the contextually-correct schema-declared name is
    returned (handles cases where two element-decls share a class)."))

(defmethod name ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) nil)
      ((attribute-handle-p node)
       (let ((q (attribute-handle-qname node)))
         (cond ((symbolp q) (symbol-name q))
               ((consp q) (cdr q))
               ((stringp q) q)
               (t (princ-to-string q)))))
      ((typep node 'standard-object)
       (let* ((parent-cursor (parent c))
              (parent-class (and parent-cursor
                                 (typep (cursor-node parent-cursor)
                                        'standard-object)
                                 (class-of (cursor-node parent-cursor))))
              (parent-type (and parent-class
                                (typep parent-class 'xsd:xsd-complex-class)
                                (xsd:class-xsd-type parent-class))))
         (navigator-element-name (class-of node) node parent-type)))
      (t nil))))

(defgeneric namespace-uri (thing)
  (:documentation
   "Namespace URI string for the cursor's node; NIL if no namespace."))

(defmethod namespace-uri ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) nil)
      ((attribute-handle-p node)
       (let ((q (attribute-handle-qname node)))
         (cond ((consp q) (car q))
               ((symbolp q)
                (cl-xml-xmlns:find-namespace-uri (symbol-package q)))
               (t nil))))
      ((typep node 'standard-object)
       (let* ((cls (class-of node))
              (sym (class-name cls)))
         (and sym (cl-xml-xmlns:find-namespace-uri (symbol-package sym)))))
      (t nil))))

(defgeneric qname (thing)
  (:documentation
   "(URI . LOCAL) cons or symbol for a node — the round-trip-stable
    identifier."))

(defmethod qname ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) nil)
      ((attribute-handle-p node) (attribute-handle-qname node))
      ((typep node 'standard-object) (class-name (class-of node)))
      (t nil))))

;;; -----------------------------------------------------------------
;;; Tree navigation
;;; -----------------------------------------------------------------

(defgeneric parent (cursor)
  (:documentation
   "Cursor at the parent element, or NIL when at root. O(1) — pops
    one frame off the path."))

(defmethod parent ((c cursor))
  (let ((path (cursor-path c)))
    (when path
      (make-cursor (frame-parent (first path)) (rest path)))))

(defgeneric root (cursor)
  (:documentation
   "Cursor at the document root — walks the path until empty."))

(defmethod root ((c cursor))
  (let ((path (cursor-path c)))
    (cond
      ((null path) c)
      (t (make-cursor (frame-parent (car (last path))) nil)))))

(defgeneric children (cursor)
  (:documentation
   "List of cursors over CURSOR's direct children, in document
    order. Mixed-content text nodes appear as cursors whose node
    is a string. Returns NIL for text and attribute cursors."))

(defmethod children ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) nil)
      ((attribute-handle-p node) nil)
      ((typep node 'standard-object)
       (let ((slot (navigator-content-slot (class-of node))))
         (when (and slot (slot-boundp node slot))
           (loop for child in (slot-value node slot)
                 for i from 0
                 collect (make-cursor child
                                      (cons (make-frame :parent node
                                                        :slot-name slot
                                                        :index i)
                                            (cursor-path c)))))))
      (t nil))))

(defgeneric element-children (cursor)
  (:documentation
   "Like CHILDREN but excludes text nodes. Useful for purely
    structural traversal."))

(defmethod element-children ((c cursor))
  (remove-if (lambda (k) (eq (node-kind k) :text))
             (children c)))

(defgeneric attributes (cursor)
  (:documentation
   "List of attribute cursors over CURSOR's element. Returns NIL for
    text or attribute cursors. Order: schema-declared
    (deterministic; per the navigator design, design_clos_navigator.md §7.3)."))

(defmethod attributes ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) nil)
      ((attribute-handle-p node) nil)
      ((typep node 'standard-object)
       (let ((cls (class-of node)))
         (loop for slot-def in (navigator-attribute-slots cls)
               for slot-name = (closer-mop:slot-definition-name slot-def)
               when (and (slot-boundp node slot-name)
                         (slot-value node slot-name))
                 collect (make-cursor
                           (make-attribute-handle
                             :parent node
                             :slot-name slot-name
                             :qname slot-name)
                           (cons (make-frame :parent node
                                             :slot-name slot-name
                                             :index 0)
                                 (cursor-path c))))))
      (t nil))))

(defgeneric siblings (cursor)
  (:documentation
   "List of cursors over CURSOR's siblings (excluding CURSOR itself)
    in their parent's content-list order. Returns NIL at root."))

(defmethod siblings ((c cursor))
  (let ((p (parent c)))
    (when p
      (remove-if (lambda (k)
                   (eq (cursor-node k) (cursor-node c)))
                 (children p)))))

(defgeneric next-sibling (cursor)
  (:documentation
   "Cursor at the immediately-following sibling, or NIL. Sibling
    order follows the parent's content-list order — schema-
    determined for xs:sequence parents (intrinsic), presentation-
    order for xs:all parents."))

(defmethod next-sibling ((c cursor))
  (let* ((path (cursor-path c)))
    (when path
      (let* ((frame (first path))
             (parent (frame-parent frame))
             (slot (frame-slot-name frame))
             (idx (frame-index frame))
             (slot-children (slot-value parent slot)))
        (when (< (1+ idx) (length slot-children))
          (make-cursor (nth (1+ idx) slot-children)
                       (cons (make-frame :parent parent
                                         :slot-name slot
                                         :index (1+ idx))
                             (rest path))))))))

(defgeneric previous-sibling (cursor)
  (:documentation
   "Cursor at the immediately-preceding sibling, or NIL."))

(defmethod previous-sibling ((c cursor))
  (let* ((path (cursor-path c)))
    (when path
      (let* ((frame (first path))
             (parent (frame-parent frame))
             (slot (frame-slot-name frame))
             (idx (frame-index frame)))
        (when (plusp idx)
          (let ((slot-children (slot-value parent slot)))
            (make-cursor (nth (1- idx) slot-children)
                         (cons (make-frame :parent parent
                                           :slot-name slot
                                           :index (1- idx))
                               (rest path)))))))))

(defgeneric ancestors (cursor)
  (:documentation
   "List of cursors over each ancestor, closest-first.
    AT root, returns NIL."))

(defmethod ancestors ((c cursor))
  (loop for tail on (cursor-path c)
        collect (make-cursor (frame-parent (first tail))
                             (rest tail))))

(defgeneric descendants-do (cursor function)
  (:documentation
   "Iterator: call FUNCTION on each descendant cursor of CURSOR in
    document order (CURSOR itself NOT included). FUNCTION may
    return :stop to halt traversal early."))

(defmethod descendants-do ((c cursor) function)
  (let ((stop nil))
    (labels ((walk (cur)
               (when stop (return-from walk))
               (dolist (child (children cur))
                 (when stop (return))
                 (when (eq (funcall function child) :stop)
                   (setf stop t)
                   (return))
                 (walk child))))
      (walk c)
      nil)))

;;; -----------------------------------------------------------------
;;; Content
;;; -----------------------------------------------------------------

(defgeneric text (cursor)
  (:documentation
   "String content. For a text cursor, the string itself. For an
    element cursor, the concatenated text of all descendant text
    nodes. For an attribute cursor, the attribute's string value."))

(defmethod text ((c cursor))
  (let ((node (cursor-node c)))
    (cond
      ((stringp node) node)
      ((attribute-handle-p node)
       (let ((parent (attribute-handle-parent node))
             (slot (attribute-handle-slot-name node)))
         (and (slot-boundp parent slot)
              (let ((v (slot-value parent slot)))
                (if (stringp v) v (princ-to-string v))))))
      ((typep node 'standard-object)
       ;; Recursively concatenate text from this node and all
       ;; descendants. Three sources of text:
       ;;   - mixed-content text: bare strings inside content lists.
       ;;   - simple-content elements (CT_Text, CT_String, etc.):
       ;;     the simple-content slot is the text body.
       ;;   - element-only nodes: recurse into their content slot.
       (with-output-to-string (out)
         (collect-text-into out node)))
      (t (princ-to-string node)))))

(defun %object-text-into (stream node)
  "COLLECT-TEXT-INTO's CLOS-object branch: a simple-content object yields
   its slot value as text; an object with a content slot recurses over
   its children."
  ;; the slots by the XSD package's symbols (internal record of 2026-11-19), never by the
  ;; class name's package, which holds the vocabulary's names
  (let* ((cls (class-of node))
         (sc-sym 'xsd:simple-content)
         (content-sym 'xsd:content))
    (flet ((bound-slot-p (name)
             (and name
                  (find name (closer-mop:class-slots cls)
                        :key #'closer-mop:slot-definition-name)
                  (slot-boundp node name))))
      (cond
        ;; Simple-content type — yield the slot value as text.
        ((and (bound-slot-p sc-sym) (slot-value node sc-sym))
         (let ((v (slot-value node sc-sym)))
           (write-string (if (stringp v) v (princ-to-string v)) stream)))
        ;; Has content slot — recurse over children.
        ((bound-slot-p content-sym)
         (dolist (child (slot-value node content-sym))
           (collect-text-into stream child)))))))

(defun %sxml-children (node)
  "The children of the s-xml form NODE (head attrs children...): the
   attrs cell is what ATTRIBUTE-LIST-P says it is (an alist, or NIL the
   empty one), as the dom's s-xml readers decide it; until internal record of 2026-11-11 a
   LISTP test read a first child ELEMENT as the attrs cell and dropped
   its text."
  (if (and (consp (cdr node))
           (cl-xml-xmlns:attribute-list-p (cadr node)))
      (cddr node)
      (cdr node)))

(defun collect-text-into (stream node)
  "Recursively walk NODE collecting all text into STREAM. Handles
   strings (mixed-content text), simple-content elements (CT_Text-
   like), and element-only / mixed types (recurse via content slot);
   a foreign s-xml form (head attrs children...) recurses over its
   children (%SXML-CHILDREN). A form is what the dom's s-xml reader
   NAV:SXML-ELEMENT-FORM-P says is one: a symbol, string or (URI . LOCAL)
   name and a list after it. Until internal record of 2026-11-11 a symbol or any cons name,
   so a string-named child (an unqualified or unregistered name, as
   EMIT-SEXP writes it) lost its text, and a dotted (name . value) pair
   standing as a child signalled a type error. The CLOS-object branch is
   %OBJECT-TEXT-INTO, split out when gate i80a first loaded this system
   and found the function in the crap-cc band (cc 21)."
  (cond
    ((stringp node)
     (write-string node stream))
    ((typep node 'standard-object)
     (%object-text-into stream node))
    ((nav:sxml-element-form-p node)
     (dolist (child (%sxml-children node))
       (collect-text-into stream child)))))

(defgeneric typed-value (cursor)
  (:documentation
   "Schema-typed value of the cursor's content. For attributes,
    parsed via the attribute slot's xsd-type. For simple-content
    elements, similarly. For mixed-content elements, returns the
    string-value (XPath dm:typed-value default for elements without
    schema-typed content)."))

(defmethod typed-value ((c cursor))
  ;; First-cut: returns the string text. Schema-driven parsing for
  ;; numeric / boolean / date types lands when the use case demands it
  ;; — kept open per the navigator design's open question 4.
  (text c))

;;; -----------------------------------------------------------------
;;; Schema-aware
;;; -----------------------------------------------------------------

(defgeneric schema-class (cursor)
  (:documentation
   "The CLOS class of the cursor's node, when it's a schema-derived
    instance; NIL otherwise."))

(defmethod schema-class ((c cursor))
  (let ((node (cursor-node c)))
    (and (typep node 'standard-object)
         (typep (class-of node) 'xsd:xsd-complex-class)
         (class-of node))))

(defgeneric schema-type (cursor)
  (:documentation
   "The xsd-type instance for the cursor's class, or NIL."))

(defmethod schema-type ((c cursor))
  (let ((cls (schema-class c)))
    (and cls (xsd:class-xsd-type cls))))

(defun typep-cursor (cursor class-spec)
  "True iff CURSOR's node is an instance of CLASS-SPEC (CL typep
   semantics — class-name, class object, or type specifier)."
  (cl:typep (cursor-node cursor) class-spec))
