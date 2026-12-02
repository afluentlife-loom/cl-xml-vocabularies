;;;; substitution-planner.lisp — Translate validated form values into
;;;; the placeholder→replacement alist that SUBSTITUTE-PLACEHOLDERS
;;;; consumes.
;;;;
;;;; The planner is the bridge between "what the user filled in" and
;;;; "what the docx rewriter needs". It walks the form schema, looks
;;;; up each field's value in the validated-values hash, formats it
;;;; per type, and produces one (placeholder . replacement) pair per
;;;; bound placeholder.
;;;;
;;;; Fields not present in validated-values (missing, coerced to nil,
;;;; or coercion-failed) are simply skipped — their placeholders stay
;;;; unfilled in the output. This supports partial fill: an operator
;;;; can save work mid-session and return later.

(in-package #:cl-xml-vocabularies/form-schema)

(defgeneric format-for-substitution (type value)
  (:documentation "Render VALUE as a string suitable for insertion into
    the body of a docx, appropriate to its TYPE. Generic so callers can
    extend for new types (dates, coordinates, currencies) without
    touching the core planner."))

(defmethod format-for-substitution ((type (eql :string)) value)
  (if (stringp value) value (princ-to-string value)))

(defmethod format-for-substitution ((type (eql :number)) value)
  (cond
    ((null value) "")
    ((integerp value) (princ-to-string value))
    ((and (rationalp value) (not (integerp value)))
     ;; format a rational as decimal if it has a terminating expansion,
     ;; otherwise use its printed ratio form (rare in form fields)
     (let ((f (coerce value 'double-float)))
       (format nil "~A" f)))
    ((floatp value)
     ;; trim trailing zeroes for readability
     (let ((printed (format nil "~F" value)))
       (if (find #\. printed)
           (string-right-trim "0" (string-right-trim "." printed))
           printed)))
    (t (princ-to-string value))))

(defmethod format-for-substitution ((type (eql :boolean)) value)
  (if value "Yes" "No"))

(defmethod format-for-substitution ((type (eql :enum)) value)
  (if (stringp value) value (princ-to-string value)))

(defmethod format-for-substitution (type value)
  "Fallback for unknown types — princ the value."
  (declare (ignore type))
  (princ-to-string value))

(defun plan-substitutions (form validated-values)
  "Produce an alist of (placeholder-string . replacement-string) from
   FORM's field definitions and VALIDATED-VALUES.

   For each field:
     - look up its value in VALIDATED-VALUES
     - skip if absent (placeholder remains unfilled)
     - otherwise, for each placeholder in (field-binds field), emit
       (placeholder . (format-for-substitution type value))

   Output is directly consumable by
   CL-XML-VOCABULARIES/ARCHIVE:SUBSTITUTE-PLACEHOLDERS."
  (let ((plan '()))
    (dolist (field (form-fields form))
      (let ((value (gethash (field-name field) validated-values)))
        (when value
          (let ((rendered (format-for-substitution (field-type field) value)))
            (dolist (placeholder (field-binds field))
              (push (cons placeholder rendered) plan))))))
    (nreverse plan)))

;;; -------------------------------------------------------------------
;;; High-level helper: fill-package-from-form
;;; -------------------------------------------------------------------
;;;
;;; One-call convenience for the happy path — validate values, plan
;;; substitutions, apply them to the package, mark parts modified.
;;; Errors surfaced as return values rather than raised so callers
;;; can inspect.

(defun fill-package-from-form (form raw-values package &key (part :content))
  "Orchestrate the full pipeline: validate RAW-VALUES against FORM,
   plan substitutions, apply to PACKAGE. Touched parts flagged via
   archive:mark-part-modified; caller calls save-package to persist.

   Returns three values:
     APPLIED     — hash-table placeholder-string → count of
                   substitutions made (from substitute-placeholders)
     UNFILLED    — list of placeholder-strings found in the document
                   but not bound by any filled field (remaining work)
     ERRORS      — list of (field-name . error-message) pairs from
                   validation; if non-nil, NO substitution was
                   attempted and APPLIED / UNFILLED are both empty.

   Callers should inspect ERRORS first; proceed to save-package only
   if ERRORS is nil and the UNFILLED list is acceptable for the
   intended delivery (partial fills are legitimate for work-in-
   progress; finished manuals should have UNFILLED empty)."
  (multiple-value-bind (validated errors)
      (validate-form-values form raw-values)
    (cond
      (errors
       (values (make-hash-table :test 'equal) '() errors))
      (t
       (let ((plan (plan-substitutions form validated)))
         (multiple-value-bind (applied unfilled)
             (archive:substitute-placeholders package plan :part part)
           (values applied unfilled nil)))))))
