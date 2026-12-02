;;;; scxml/src/datamodel-protocol.lisp — the data model protocol.
;;;;
;;;; SCXML 1.0 §5 leaves the data model to a profile: what an expression is,
;;;; what a location is, how a value is written and how an event's data is
;;;; represented (SCXML 1.0 Appendix B names the null and ECMAScript models;
;;;; the drafts named an XPath one). The core and the facade ask a data model
;;;; object only through these generic functions, so each data model is a
;;;; policy: the XPath model (xpath-datamodel.lisp), the null model of SCXML
;;;; 1.0 Appendix B.1 (null-datamodel.lisp), the XForms instance
;;;; (form-instance.lisp, its own system). A VALUE is whatever the policy
;;;; represents one by; the facade only carries it between these calls.
;;;; Every failure a policy reports is a DATAMODEL-ERROR, which the facade
;;;; turns into error.execution (SCXML 1.0 §5.10.1).

(in-package #:cl-xml-vocabularies-scxml/core)

(define-condition datamodel-error (error)
  ((message :initarg :message :reader datamodel-error-message))
  (:report (lambda (c s) (format s "~A" (datamodel-error-message c))))
  (:documentation "An expression, location or value the data model refused:
   the facade raises error.execution for it (SCXML 1.0 §5.10.1)."))

(defun datamodel-error (control &rest args)
  (error 'datamodel-error :message (apply #'format nil control args)))

(defclass datamodel () ()
  (:documentation "A session's data model; each policy is a subclass."))

(defgeneric dm-name (dm)
  (:documentation "The value of <scxml datamodel=…> the policy answers to."))

(defgeneric dm-declare (dm id value)
  (:documentation "Create the variable ID with VALUE, or give it VALUE (SCXML 1.0 §5.2)."))

(defgeneric dm-variable-p (dm id)
  (:documentation "Is ID a declared variable?"))

(defgeneric dm-evaluate (dm expression)
  (:documentation "EXPRESSION's value (SCXML 1.0 §5.9.3)."))

(defgeneric dm-condition (dm expression)
  (:documentation "EXPRESSION as a boolean (SCXML 1.0 §5.9.1)."))

(defgeneric dm-string (dm value)
  (:documentation "VALUE as a string: a <log>'s text, an event name from eventexpr."))

(defgeneric dm-assign (dm location value &key type attr)
  (:documentation "Write VALUE at LOCATION (SCXML 1.0 §5.4); TYPE and ATTR as the
   policy reads them."))

(defgeneric dm-bind-event (dm event)
  (:documentation "Bind the system variable _event to EVENT (SCXML 1.0 §5.10)."))

(defgeneric dm-bind-system (dm name value)
  (:documentation "Bind the system variable NAME (_name, _sessionid,
   _ioprocessors; SCXML 1.0 §5.10) to VALUE, a string or a list of
   (PROCESSOR-NAME LOCATION) for _ioprocessors."))

(defgeneric dm-foreach-bind (dm id item)
  (:documentation "Give <foreach>'s item variable ID the item ITEM (SCXML 1.0 §4.6)."))

(defgeneric dm-inline-value (dm nodes)
  (:documentation "The value of inline content: NODES, the engine's child nodes of
   a <data>, <content> or <assign> (SCXML 1.0 §5.2, §5.6)."))

(defgeneric dm-load-text (dm text)
  (:documentation "The value of a document fetched by src= (SCXML 1.0 §5.2.2)."))

(defgeneric dm-location-value (dm id)
  (:documentation "The value of the variable ID as a namelist passes it (SCXML 1.0 §6.2)."))

(defgeneric dm-param-value (dm value)
  (:documentation "The value a <param> passes when its expression or location
   gives VALUE (SCXML 1.0 §5.7)."))

(defgeneric dm-event-payload (dm namelist params content)
  (:documentation "An event's data (SCXML 1.0 §5.10.1) from NAMELIST and PARAMS,
   each ((NAME . VALUE) …), and CONTENT, a value or NIL."))

(defgeneric dm-snapshot (dm)
  (:documentation "The data model's state as a string, for the run trace: two
   states equal exactly when their snapshots are; NIL for a model with no state."))
