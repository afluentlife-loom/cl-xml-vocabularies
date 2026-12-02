;;;; package.lisp — cl-xml-vocabularies/form-schema
;;;;
;;;; Form schema as the single source of truth for field definitions
;;;; across multiple transformation pipelines — filled-docx substitution
;;;; (MVP), web form, CustomXmlPart XSD, SDT bindings, native app UI,
;;;; local-storage models. See design_form_schema.md.
;;;;
;;;; The /form-schema system depends on /impl for the archive + docx
;;;; + substitute machinery. Callers who only want placeholder
;;;; extraction / substitution don't need /form-schema; callers who
;;;; want user-driven form fill do.
;;;;
;;;; Dependencies:
;;;;   - cl-xml-vocabularies/impl (for archive + docx + substitute-placeholders)
;;;;   - cl-ppcre                 (for :pattern validation)
;;;;   - alexandria

(defpackage #:cl-xml-vocabularies/form-schema
  (:use #:cl)
  (:local-nicknames
    (#:archive #:cl-xml-vocabularies/archive)
    (#:docx    #:cl-xml-vocabularies/docx)
    (#:a       #:alexandria))
  (:export
   ;; Classes
   #:form-schema
   #:form-field

   ;; Schema accessors
   #:form-name
   #:form-title
   #:form-description
   #:form-version
   #:form-fields
   #:form-field-index

   ;; Field accessors
   #:field-name
   #:field-label
   #:field-help
   #:field-type
   #:field-required-p
   #:field-pattern
   #:field-min
   #:field-max
   #:field-enum
   #:field-default
   #:field-section
   #:field-binds
   #:field-validators

   ;; Authoring macro
   #:define-form

   ;; Registry
   #:*form-registry*
   #:register-form
   #:find-form
   #:list-forms

   ;; Validation
   #:validate-form-values
   #:validation-error
   #:field-for
   #:coerce-field-value

   ;; Substitution planning
   #:plan-substitutions
   #:format-for-substitution

   ;; High-level helper — does the whole pipeline
   #:fill-package-from-form))
