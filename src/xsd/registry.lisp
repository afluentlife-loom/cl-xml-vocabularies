;;;; registry.lisp — QName → type lookup, with a global built-in
;;;; registry that seeds on first load.
;;;;
;;;; A registry stores three kinds of thing — types, global element
;;;; declarations, global attribute declarations — each keyed by
;;;; expanded QName. Only types are populated by this module (the
;;;; built-ins). Element/attribute slots exist so the walker has
;;;; somewhere to put schema-declared globals without needing a
;;;; structural change to the registry class.
;;;;
;;;; `*builtin-registry*` is the system-wide singleton populated at
;;;; load time. User schemas produce their own registries (likely
;;;; one per define-schema-vocabulary form), with the built-in
;;;; registry reachable as a fallback parent for base-type resolution.

(in-package #:cl-xml-vocabularies/xsd)

(defclass xsd-registry ()
  ((types            :initform (make-hash-table :test 'equal)
                     :reader registry-types)
   (elements         :initform (make-hash-table :test 'equal)
                     :reader registry-elements)
   (attributes       :initform (make-hash-table :test 'equal)
                     :reader registry-attributes)
   (attribute-groups :initform (make-hash-table :test 'equal)
                     :reader registry-attribute-groups)
   (groups           :initform (make-hash-table :test 'equal)
                     :reader registry-groups)
   (parent           :initarg :parent :initform nil :accessor registry-parent
                     :documentation
                     "Optional fallback registry. FIND-TYPE (and friends)
                      consult the parent if a name isn't present locally.
                      Lets schema-derived registries fall through to the
                      built-ins without copying the full built-in table."))
  (:documentation
   "Container for XSD-declared globals. One instance per schema
    scope — the built-in primitives live in *BUILTIN-REGISTRY*;
    each parsed schema produces its own registry whose PARENT is
    typically *BUILTIN-REGISTRY*, so its types resolve base
    references like `xs:decimal` against the built-ins."))

(defun make-registry (&key parent)
  (make-instance 'xsd-registry :parent parent))

(defmethod print-object ((r xsd-registry) stream)
  (print-unreadable-object (r stream :type t :identity t)
    (format stream "~D types, ~D elts, ~D attrs, ~D attr-groups, ~D groups~@[ ← parent~]"
            (hash-table-count (registry-types r))
            (hash-table-count (registry-elements r))
            (hash-table-count (registry-attributes r))
            (hash-table-count (registry-attribute-groups r))
            (hash-table-count (registry-groups r))
            (registry-parent r))))

;;; ===================================================================
;;; Registration
;;; ===================================================================

(defun register-type (registry type)
  "Store TYPE under its qname. Later calls to FIND-TYPE with that
   qname return the same object (EQL) — essential for xsd-subtype-p
   identity. Overwrites any existing entry; redefinition is
   expected during interactive development."
  (setf (gethash (xsd-type-qname type) (registry-types registry)) type)
  type)

;;; ===================================================================
;;; Lookup — with parent fall-through
;;; ===================================================================

(defun find-type (registry qname)
  "Look up TYPE by QNAME in REGISTRY; consult PARENT registry if
   not found locally. Returns the type object or NIL.

   The fall-through means a user-schema registry doesn't need to
   carry copies of xs:string / xs:integer / etc. — they live in
   *BUILTIN-REGISTRY* and resolve through parent chain lookup."
  (or (gethash qname (registry-types registry))
      (let ((p (registry-parent registry)))
        (and p (find-type p qname)))))

(defun register-element (registry element-decl)
  "Store ELEMENT-DECL under its qname in the registry's elements
   hashtable. Called for top-level xs:element declarations."
  (setf (gethash (element-decl-qname element-decl)
                 (registry-elements registry))
        element-decl)
  element-decl)

(defun find-element (registry qname)
  "Look up a top-level element declaration. Consults parent
   registry on miss, same pattern as find-type."
  (or (gethash qname (registry-elements registry))
      (let ((p (registry-parent registry)))
        (and p (find-element p qname)))))

(defun register-attribute (registry attribute-decl)
  "Store ATTRIBUTE-DECL under its qname. Called for top-level
   xs:attribute declarations."
  (setf (gethash (attribute-decl-qname attribute-decl)
                 (registry-attributes registry))
        attribute-decl)
  attribute-decl)

(defun find-attribute (registry qname)
  "Look up a top-level attribute declaration with parent fallthrough."
  (or (gethash qname (registry-attributes registry))
      (let ((p (registry-parent registry)))
        (and p (find-attribute p qname)))))

(defun register-attribute-group (registry attribute-group)
  "Store an xsd-attribute-group under its qname."
  (setf (gethash (attribute-group-qname attribute-group)
                 (registry-attribute-groups registry))
        attribute-group)
  attribute-group)

(defun find-attribute-group (registry qname)
  "Look up a top-level attribute-group declaration with fallthrough."
  (or (gethash qname (registry-attribute-groups registry))
      (let ((p (registry-parent registry)))
        (and p (find-attribute-group p qname)))))

(defun register-group (registry group-decl)
  "Store an xsd-group-decl (model-group declaration) under its qname."
  (setf (gethash (group-decl-qname group-decl)
                 (registry-groups registry))
        group-decl)
  group-decl)

(defun find-group (registry qname)
  "Look up a top-level group declaration with fallthrough."
  (or (gethash qname (registry-groups registry))
      (let ((p (registry-parent registry)))
        (and p (find-group p qname)))))

(defun all-types (registry &key include-inherited)
  "Return a list of every type in REGISTRY. With INCLUDE-INHERITED
   true, also walks up through PARENT registries."
  (let ((result '())
        (seen (make-hash-table :test 'equal)))
    (labels ((walk (r)
               (maphash (lambda (qn type)
                          (unless (gethash qn seen)
                            (setf (gethash qn seen) t)
                            (push type result)))
                        (registry-types r))
               (when (and include-inherited (registry-parent r))
                 (walk (registry-parent r)))))
      (walk registry)
      result)))

;;; ===================================================================
;;; The global built-in registry
;;; ===================================================================

(defvar *builtin-registry* (make-registry)
  "System-wide registry holding the XSD built-in types. Populated
   by POPULATE-BUILTIN-TYPES in builtins.lisp at load time; the
   defvar form here just reserves the binding so a reload of the
   builtins file doesn't destroy prior references.

   User code that wants the built-ins as a fallback should set
   their registry's :PARENT to this value.")
