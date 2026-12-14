;;;; nodes.lisp — CLOS node classes for CL Code DOM.
;;;;
;;;; Each class implements the cl-xml-vocabularies/dom generic protocol:
;;;; node-p, node-type, local-name, namespace-uri, qualified-name,
;;;; parent-node, child-nodes, attributes, string-value, document-element.
;;;;
;;;; The axis traversal functions (axis-child, axis-descendant, etc.) are
;;;; built on these generics in navigator.lisp and work automatically.

(in-package #:cl-xml-vocabularies/code-dom)

;;; ===================================================================
;;; Node classes
;;; ===================================================================

(defclass code-node ()
  ((tag      :initarg :tag      :accessor node-tag
             :documentation "Element name string: \"defun\", \"let\", \"symbol\", etc.")
   (parent   :initarg :parent   :accessor node-parent   :initform nil)
   (children :initarg :children :accessor node-children  :initform nil
             :documentation "List of child code-node objects.")
   (attrs    :initarg :attrs    :accessor node-attributes-alist :initform nil
             :documentation "Alist of (name-string . value-string) for synthetic attributes.")
   (attr-nodes :initform nil :accessor node-attribute-nodes
               :documentation "Alist of (ATTRS-ENTRY . code-attribute): the attribute
   node NAV:ATTRIBUTES hands out for each entry of ATTRS, made once, so
   `is', generate-id and union see one node per attribute (2026-10-05:
   a fresh node per call made `@a | @a' count twice).")
   (source   :initarg :source   :initform nil
             :documentation "Original CL form (for round-trip serialization), or
   +UNREAD+ while ORIGIN has not yet been read — see NODE-SOURCE-FORM.")
   (origin   :initform nil :accessor node-origin
             :documentation "(PARSE-NODE . LEX-TOP) for a node FILE-TO-DOM built from
   text: where NODE-SOURCE-FORM reads the live form from, on demand.")
   (span-start :initform nil :accessor node-span-start
               :documentation "The character offset in its file where this node's text
   begins — owned comments included — or NIL (projection.lisp).")
   (span-end :initform nil :accessor node-span-end)
   (projection :initform nil :accessor node-projection
               :documentation "Its file's PROJECTION (buffer, comment index, stale flag).")
   (head :initform nil
         :documentation "This form's HEAD TOKEN when the builder keeps it only as
   an attribute — `defun', a call's operator, a slot's name: its owned span
   (START . END), or the CODE-HEAD element made from it on first request
   (projection.lisp, NODE-HEAD). NIL: no such token.")
   (name-symbol :initform nil
                :documentation "NAV:NAME of this node — its local name in no namespace —
   interned when the node is built (and again when its tag is set), so NAME
   is a slot read rather than an INTERN per call (decision of 2026-11-19, internal record of 2026-11-19).
   NIL until then: NAME falls back to the default derivation.")
   (xdm-children :initform :unmade :accessor node-xdm-children
                 :documentation "NAV:CHILD-NODES of a projected node — its elements and the
   text and comment nodes of the gaps between them — made once."))
  (:documentation "Base class for all CL Code DOM nodes."))

(defclass code-document (code-node)
  ()
  (:default-initargs :tag "document")
  (:documentation "The document node a file or system hangs under. Like an XDM
   document node it has no name and no attributes (NAV:LOCAL-NAME is \"\",
   NAV:ATTRIBUTES is empty); until 2026-10-05 it answered local-name
   \"package\" and carried @name/@path, which no XDM document has. What
   it is a document OF is said by its element: `file' or `system'."))

(defclass code-directory (code-node)
  ()
  (:default-initargs :tag "directory")
  (:documentation "Filesystem directory node."))

(defclass code-file (code-node)
  ((path :initarg :path :accessor file-path :initform nil
         :documentation "Absolute pathname of the source file.")
   (splices :initform nil
            :documentation "The edits made to this file's tree as (START END RENDER NODE)
   splices over its projection's buffer (splice.lisp): CODE-EDIT-FILE writes
   the buffer with them applied, every other character the file's own.
   :REPRINT when an edit changed the tree in a way no splice describes.")
   (expect :initform nil
           :documentation "The node whose children the edit RECORD-SPLICE just recorded
   is about to change; any other change to a projected node of this file
   sends it back to being reprinted whole (splice.lisp)."))
  (:default-initargs :tag "file")
  (:documentation "A .lisp source file containing top-level forms."))

(defclass code-form (code-node)
  ()
  (:documentation "Any compound s-expression: (defun ...), (let ...), (call ...)."))

(defclass code-atom (code-node)
  ()
  (:documentation "Leaf node: symbol, number, string literal, keyword."))

(defclass code-attribute (code-node)
  ((attr-name  :initarg :attr-name)
   (attr-value :initarg :attr-value)
   (entry      :initarg :entry :initform nil :reader attr-entry
               :documentation "The owner's ATTRS alist entry this node stands for; when
   set, name and value are READ from it, so a later change to the alist
   is what the node reports.")
   (owner      :initarg :owner      :accessor attr-owner :initform nil))
  (:documentation "Synthetic attribute node (name, package, value, etc.)."))

(defun attr-name (a)
  (let ((e (attr-entry a))) (if e (car e) (slot-value a 'attr-name))))

(defun attr-value (a)
  (let ((e (attr-entry a))) (if e (cdr e) (slot-value a 'attr-value))))

(defun (setf node-source-form) (form node)
  (setf (slot-value node 'source) form))

(defun node-source-form (node)
  "The live CL form NODE was built from. A node FILE-TO-DOM built from text
   reads it on first use, through the image's reader in the package its
   file was in at that form (READ-ORIGIN, builder.lisp) — so the DOM itself
   never depends on the image, and only a consumer that asks for live forms
   (the serializer, the refactorings, docrecord) pays for one. NIL means no
   form: a node made without one, or one an edit invalidated."
  (let ((s (slot-value node 'source)))
    (if (eq s '+unread+)
        (setf (slot-value node 'source) (read-origin (node-origin node)))
        s)))

;;; ===================================================================
;;; Child management
;;; ===================================================================

(defun add-child (parent child)
  "Append CHILD to PARENT's children, setting back-pointer."
  (setf (node-parent child) parent)
  (setf (node-children parent)
        (nconc (node-children parent) (list child)))
  child)

(defun set-attribute (node name value)
  "Set a synthetic attribute NAME to VALUE (both strings) on NODE: the
   existing entry when NAME has one (it used to push a second, so the
   node showed two attributes of one name), else a new one. Returns the
   attribute node NAV:ATTRIBUTES hands out for it."
  (let* ((value (princ-to-string value))
         (entry (assoc name (node-attributes-alist node) :test #'string=)))
    (if entry
        (setf (cdr entry) value)
        (push (setf entry (cons name value)) (node-attributes-alist node)))
    (attribute-node node entry)))

;;; ===================================================================
;;; Navigator protocol — specializations for code DOM nodes
;;; ===================================================================

(defmethod nav:node-p ((x code-node)) t)

(defmethod nav:node-type ((n code-document))  :document)
(defmethod nav:node-type ((n code-directory))  :element)
(defmethod nav:node-type ((n code-file))       :element)
(defmethod nav:node-type ((n code-form))       :element)
(defmethod nav:node-type ((n code-atom))       :element)
(defmethod nav:node-type ((n code-attribute))  :attribute)

(defmethod nav:local-name ((n code-node))
  (node-tag n))

(defmethod nav:local-name ((n code-attribute))
  (attr-name n))

(defmethod nav:namespace-uri ((n code-node)) "")

(defmethod nav:qualified-name ((n code-node))
  (node-tag n))

(defmethod nav:qualified-name ((n code-attribute))
  (attr-name n))

(defun note-name-symbol (node)
  "Store NODE's NAV:NAME in its NAME-SYMBOL slot: its local name — an
   attribute's ATTRS entry name, an element's tag, a document's \"\" —
   interned in no namespace, as the default NAME method derives it
   (NAV:NAMESPACE-URI is \"\" for every code node). A node whose name is
   not yet set (no tag, no entry) keeps NIL. Decision of 2026-11-19, internal record of 2026-11-19."
  (let ((local (if (typep node 'code-attribute)
                   (car (attr-entry node))
                   (and (slot-boundp node 'tag) (nav:local-name node)))))
    (setf (slot-value node 'name-symbol)
          (and (stringp local) (intern local nav:*no-namespace-package*)))))

;; SHARED-INITIALIZE, not INITIALIZE-INSTANCE: builder.lisp's
;; INITIALIZE-INSTANCE :AFTER on CODE-NODE (the lexical origin) is the
;; same method, and the later definition would replace the earlier.
(defmethod shared-initialize :after ((n code-node) slot-names &key)
  (declare (ignore slot-names))
  (note-name-symbol n))

(defmethod (setf node-tag) :after (tag (n code-node))
  (declare (ignore tag))
  (note-name-symbol n))

(defmethod nav:name ((n code-node))
  (or (slot-value n 'name-symbol) (call-next-method)))

(defmethod nav:parent-node ((n code-node))
  (node-parent n))

(defmethod nav:parent-node ((n code-attribute))
  (attr-owner n))

(defmethod nav:child-nodes ((n code-node))
  (node-children n))

(defmethod nav:child-nodes ((n code-attribute))
  nil)

(defmethod nav:document-element ((d code-document))
  (first (node-children d)))

(defun attribute-node (node entry)
  "The one attribute node standing for ENTRY of NODE's ATTRS, made on
   first request and reused after."
  (or (cdr (assoc entry (node-attribute-nodes node) :test #'eq))
      (let ((a (make-instance 'code-attribute :entry entry :owner node)))
        (push (cons entry a) (node-attribute-nodes node))
        a)))

(defmethod nav:attributes ((n code-node))
  "Attribute nodes for XPath navigation, one per ATTRS entry and the SAME
   node on every call (ATTRIBUTE-NODE)."
  (loop for entry in (node-attributes-alist n)
        collect (attribute-node n entry)))

(defmethod nav:attributes ((d code-document)) nil)
(defmethod nav:local-name ((d code-document)) "")
(defmethod nav:qualified-name ((d code-document)) "")

(defmethod nav:attributes ((n code-attribute))
  nil)

(defmethod nav:string-value ((n code-atom))
  "String value of an atom: its printed representation."
  (let ((val (cdr (assoc "value" (node-attributes-alist n) :test #'string=))))
    (or val (node-tag n))))

(defmethod nav:string-value ((n code-form))
  "String value of a compound form: concatenation of children's string values."
  (with-output-to-string (s)
    (dolist (child (node-children n))
      (write-string (nav:string-value child) s))))

(defmethod nav:string-value ((n code-file))
  (with-output-to-string (s)
    (dolist (child (node-children n))
      (write-string (nav:string-value child) s)
      (terpri s))))

(defmethod nav:string-value ((n code-document))
  (with-output-to-string (s)
    (dolist (child (node-children n))
      (write-string (nav:string-value child) s))))

(defmethod nav:string-value ((n code-attribute))
  (attr-value n))

;;; ===================================================================
;;; Print methods for debugging
;;; ===================================================================

(defmethod print-object ((n code-node) stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~A" (node-tag n))
    (let ((name-attr (cdr (assoc "name" (node-attributes-alist n) :test #'string=))))
      (when name-attr
        (format stream " name=~S" name-attr)))
    (let ((nc (length (node-children n))))
      (when (plusp nc)
        (format stream " (~D children)" nc)))))

(defmethod print-object ((a code-attribute) stream)
  (print-unreadable-object (a stream :type t)
    (format stream "~A=~S" (attr-name a) (attr-value a))))
