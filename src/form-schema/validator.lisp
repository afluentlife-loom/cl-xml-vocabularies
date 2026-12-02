;;;; validator.lisp — Coerce + validate user-supplied values against a
;;;; form-schema.
;;;;
;;;; VALIDATE-FORM-VALUES returns two values: a hash-table of coerced
;;;; validated values (suitable for substitution planning), and a list
;;;; of (field-name . error-message) pairs. A form with zero errors is
;;;; ready for substitution; a form with errors surfaces field-level
;;;; messages for the UI to display.
;;;;
;;;; Coercion happens before validators run. Pattern / min / max /
;;;; enum constraints are checked as part of coercion; custom validator
;;;; functions see the coerced value.

(in-package #:cl-xml-vocabularies/form-schema)

(define-condition validation-error (error)
  ((field   :initarg :field   :reader validation-error-field)
   (message :initarg :message :reader validation-error-message))
  (:report (lambda (c s)
             (format s "field ~S: ~A"
                     (validation-error-field c)
                     (validation-error-message c)))))

(defgeneric coerce-field-value (type raw-value field)
  (:documentation "Coerce RAW-VALUE to the canonical form for TYPE,
    consulting FIELD for type-specific attributes (pattern, min/max,
    enum). Returns two values: the coerced value (or NIL on failure)
    and an error-message string (or NIL on success)."))

(defmethod coerce-field-value ((type (eql :string)) raw field)
  (let ((s (cond
             ((null raw) nil)
             ((stringp raw) raw)
             (t (princ-to-string raw)))))
    (when s
      (setf s (string-trim '(#\Space #\Tab #\Newline #\Return) s))
      (when (zerop (length s)) (setf s nil)))
    (cond
      ((null s) (values nil nil))   ; empty is valid; required check is separate
      ((and (field-pattern field)
            (not (cl-ppcre:scan (field-pattern field) s)))
       (values nil
               (format nil "does not match required pattern ~A"
                       (field-pattern field))))
      (t (values s nil)))))

(defmethod coerce-field-value ((type (eql :number)) raw field)
  (let ((n (typecase raw
             (null nil)
             (number raw)
             (string
              (let ((trimmed (string-trim '(#\Space #\Tab) raw)))
                (cond
                  ((zerop (length trimmed)) nil)
                  (t (handler-case
                         (with-standard-io-syntax
                           (let ((*read-eval* nil))
                             (let ((parsed (read-from-string trimmed)))
                               (unless (numberp parsed)
                                 (error "not a number"))
                               parsed)))
                       (error () :parse-failure)))))))))
    (cond
      ((null n) (values nil nil))
      ((eq n :parse-failure) (values nil "is not a valid number"))
      ((and (field-min field) (< n (field-min field)))
       (values nil (format nil "must be at least ~A" (field-min field))))
      ((and (field-max field) (> n (field-max field)))
       (values nil (format nil "must be at most ~A" (field-max field))))
      (t (values n nil)))))

(defmethod coerce-field-value ((type (eql :boolean)) raw field)
  (declare (ignore field))
  (cond
    ((null raw) (values nil nil))
    ((eq raw t) (values t nil))
    ((eq raw :true) (values t nil))
    ((eq raw :false) (values nil nil))
    ((stringp raw)
     (let ((s (string-downcase (string-trim '(#\Space #\Tab) raw))))
       (cond
         ((member s '("true" "yes" "y" "1" "on") :test #'string=)
          (values t nil))
         ((member s '("false" "no" "n" "0" "off") :test #'string=)
          (values nil nil))
         ((zerop (length s)) (values nil nil))
         (t (values nil (format nil "is not a valid boolean (got ~S)" raw))))))
    (t (values nil (format nil "is not a valid boolean (got ~S)" raw)))))

(defmethod coerce-field-value ((type (eql :enum)) raw field)
  (let ((s (typecase raw
             (null nil)
             (string (string-trim '(#\Space #\Tab) raw))
             (t (princ-to-string raw)))))
    (cond
      ((or (null s) (zerop (length s))) (values nil nil))
      ((member s (field-enum field) :test #'string=) (values s nil))
      (t (values nil
                 (format nil "must be one of ~{~S~^, ~}"
                         (field-enum field)))))))

(defmethod coerce-field-value (type raw field)
  "Fallback: unknown type. Return the raw value and an error."
  (declare (ignore raw field))
  (values nil (format nil "unknown field type ~S" type)))

(defun %run-custom-validators (field value all-values)
  "Run FIELD's custom :VALIDATE functions against VALUE + ALL-VALUES.
   Return a list of error messages (empty if all passed)."
  (loop for validator in (field-validators field)
        for message = (funcall validator value all-values)
        when message collect message))

(defun validate-form-values (form raw-values)
  "Coerce and validate RAW-VALUES against FORM.

   FORM is a form-schema. RAW-VALUES is a hash-table keyed by
   field-name-symbol, values typically strings from form input.

   Returns two values:
     VALIDATED-VALUES — hash-table field-name-symbol -> coerced value
                        (only fields with successful coercion + valid
                        custom-validator results appear)
     ERRORS          — list of (field-name . error-message) pairs

   A form with ZERO errors and all required fields populated is ready
   to drive PLAN-SUBSTITUTIONS. Callers should check (null errors)
   before proceeding to substitution."
  (let ((validated (make-hash-table :test 'eq))
        (errors '()))
    (dolist (field (form-fields form))
      (let* ((name (field-name field))
             (raw (gethash name raw-values))
             (present-p (nth-value 1 (gethash name raw-values))))
        (multiple-value-bind (coerced coerce-error)
            (coerce-field-value (field-type field) raw field)
          (cond
            (coerce-error
             (push (cons name coerce-error) errors))
            ((and (null coerced) (field-required-p field))
             (when present-p
               ;; present but coerced to nil (empty string) — treat as missing
               nil)
             (push (cons name "is required") errors))
            ((not (null coerced))
             (setf (gethash name validated) coerced))))))
    ;; Custom validators run in a second pass so they see coerced values
    ;; for other fields via ALL-VALUES.
    (dolist (field (form-fields form))
      (let ((value (gethash (field-name field) validated)))
        (when value
          (dolist (message (%run-custom-validators field value validated))
            (push (cons (field-name field) message) errors)))))
    (values validated (nreverse errors))))
