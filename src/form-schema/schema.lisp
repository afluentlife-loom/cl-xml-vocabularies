;;;; schema.lisp — form-field + form-schema CLOS classes, define-form
;;;; macro, registry.
;;;;
;;;; A form-schema is a named, typed, validatable specification of the
;;;; fields a user fills to produce a document. Each field carries
;;;; enough metadata to drive multiple downstream emitters — filled
;;;; docx (MVP), web forms, SDT bindings, native app UI, local-storage
;;;; models — without schema restructuring.

(in-package #:cl-xml-vocabularies/form-schema)

;;; -------------------------------------------------------------------
;;; Classes
;;; -------------------------------------------------------------------

(defclass form-field ()
  ((name        :initarg :name        :reader field-name)
   (label       :initarg :label       :reader field-label)
   (help        :initarg :help        :reader field-help       :initform nil)
   (type        :initarg :type        :reader field-type)
   (required    :initarg :required    :reader field-required-p :initform nil)
   (pattern     :initarg :pattern     :reader field-pattern    :initform nil)
   (min-value   :initarg :min         :reader field-min        :initform nil)
   (max-value   :initarg :max         :reader field-max        :initform nil)
   (enum-values :initarg :enum        :reader field-enum       :initform nil)
   (default     :initarg :default     :reader field-default    :initform nil)
   (section     :initarg :section     :reader field-section    :initform nil)
   (binds       :initarg :binds       :reader field-binds      :initform nil)
   (validators  :initarg :validators  :reader field-validators :initform nil))
  (:documentation
   "One field in a form schema. NAME is a symbol; everything else is
    metadata driving emitters (web UI, SDT bindings, Swift/Kotlin
    emission, etc.) and validation.

    TYPE is one of :string :number :boolean :enum in the MVP. PATTERN
    (CL-PPCRE regex string) applies to :string fields. MIN / MAX apply
    to :number fields. ENUM-VALUES is a list of allowed string values
    for :enum fields.

    BINDS is a list of placeholder-string literals (as they appear in
    the source template) that this field's value fills. One field can
    bind multiple placeholder variants (ASCII vs curly apostrophe, say).

    VALIDATORS is a list of functions (value all-values) -> nil or
    message-string for custom validation beyond the keyword attributes."))

(defclass form-schema ()
  ((name        :initarg :name        :reader form-name)
   (title       :initarg :title       :reader form-title)
   (description :initarg :description :reader form-description :initform nil)
   (version     :initarg :version     :reader form-version     :initform "1.0")
   (fields      :initarg :fields      :reader form-fields)
   (field-index :reader form-field-index))
  (:documentation
   "A named collection of form-fields, along with title/description/
    version metadata. FIELD-INDEX is computed from FIELDS at initialise
    time for O(1) lookup by field-name.

    Registered in *FORM-REGISTRY* at load time when constructed via
    DEFINE-FORM. Instances can also be constructed programmatically
    and registered via REGISTER-FORM."))

(defmethod initialize-instance :after ((schema form-schema) &key)
  (let ((index (make-hash-table :test 'eq)))
    (dolist (field (form-fields schema))
      (when (gethash (field-name field) index)
        (error "duplicate field name ~S in form schema ~S"
               (field-name field) (form-name schema)))
      (setf (gethash (field-name field) index) field))
    (setf (slot-value schema 'field-index) index))
  ;; Check: no two fields bind the same placeholder.
  (let ((binding-to-field (make-hash-table :test 'equal)))
    (dolist (field (form-fields schema))
      (dolist (binding (field-binds field))
        (let ((existing (gethash binding binding-to-field)))
          (when existing
            (error "placeholder ~S bound by both ~S and ~S in form ~S"
                   binding existing (field-name field) (form-name schema)))
          (setf (gethash binding binding-to-field) (field-name field)))))))

(defgeneric field-for (schema name)
  (:documentation "Return the form-field of the given NAME in SCHEMA,
    or NIL if no such field. NAME is a symbol (matched via EQ)."))

(defmethod field-for ((schema form-schema) name)
  (gethash name (form-field-index schema)))

;;; -------------------------------------------------------------------
;;; Registry
;;; -------------------------------------------------------------------

(defparameter *form-registry* (make-hash-table :test 'eq)
  "Global registry of form-schema instances, keyed by schema name
   (a symbol). Populated at load time by DEFINE-FORM; queryable via
   FIND-FORM and LIST-FORMS.")

(defun register-form (schema)
  "Register SCHEMA (a form-schema instance) in *FORM-REGISTRY*,
   indexed by its name. Re-registration with the same name replaces
   the existing entry (no error) — supports interactive redefinition."
  (setf (gethash (form-name schema) *form-registry*) schema)
  (form-name schema))

(defun find-form (name)
  "Return the registered form-schema with NAME (a symbol), or NIL if
   none registered."
  (gethash name *form-registry*))

(defun list-forms ()
  "Return a list of all registered form-schema instances, sorted by
   name for stable enumeration."
  (let ((schemas '()))
    (maphash (lambda (k v) (declare (ignore k)) (push v schemas))
             *form-registry*)
    (sort schemas #'string< :key (lambda (s) (symbol-name (form-name s))))))

;;; -------------------------------------------------------------------
;;; define-form macro
;;; -------------------------------------------------------------------

(defmacro define-form (name &key title description (version "1.0") fields)
  "Define a form schema, constructing a form-schema instance at load
   time and registering it in *FORM-REGISTRY*.

   Usage:
     (define-form single-site-operations
       :title \"Single-Site Operations Manual\"
       :description \"...\"
       :fields
       ((:field operator-name
         :label \"Operator Name\"
         :type :string
         :required t
         :binds (\"[Sample Operator]\"))
        (:field ...)))

   Each field spec starts with :FIELD followed by the field name (a
   symbol), then keyword attributes per DEFCLASS FORM-FIELD slots.

   Returns NAME on success."
  `(progn
     (register-form
       (make-instance 'form-schema
         :name ',name
         :title ,title
         ,@(when description `(:description ,description))
         :version ,version
         :fields
         (list
           ,@(mapcar #'%expand-field-spec fields))))
     ',name))

(defun %expand-field-spec (spec)
  "Translate one (:field NAME . KEYWORD-PAIRS) spec into a
   make-instance form for form-field. Internal to DEFINE-FORM."
  (unless (and (listp spec) (eq (first spec) :field))
    (error "form field spec must start with :field, got ~S" spec))
  (let ((name (second spec))
        (rest (cddr spec)))
    (unless (symbolp name)
      (error "form field name must be a symbol, got ~S" name))
    `(make-instance 'form-field :name ',name ,@(%canonicalise-field-kwargs rest))))

(defun %canonicalise-field-kwargs (kwargs)
  "Quote list-shaped keyword values (:enum, :binds, :validate) so the
   reader doesn't try to evaluate them at form-build time. Other
   keywords pass through unchanged."
  (let ((result '()))
    (loop for (k v) on kwargs by #'cddr
          do (case k
               ((:enum :binds)
                  (push k result)
                  (push `(quote ,v) result))
               (:validate
                  (push :validators result)
                  (push `(list ,@v) result))
               (otherwise
                  (push k result)
                  (push v result))))
    (nreverse result)))
