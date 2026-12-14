;;;; scxml/src/form-instance.lisp — the XForms-instance data model: the
;;;; project's own policy (internal record of 2026-11-25's design), not a specification's.
;;;;
;;;; A statechart and an XForms form share one instance. The session's
;;;; expressions are evaluated with the form's default instance's root
;;;; element as their context item (as an XForms binding expression is,
;;;; XForms 1.1 §7.2), and with the $-variables of an XPath data model beside
;;;; it (_event and the other system variables, and any <data>). An <assign>
;;;; whose location is in the instance goes through the FORM'S OWN WRITE PATH
;;;; (XF:FORM-MODEL-INPUT: the value placed, then XForms 1.1 §4.6.7's
;;;; recalculate, revalidate and refresh), so the form's binds, its validity
;;;; and its change feed follow every write the chart makes: one change batch
;;;; per assign. Only replacechildren (setvalue) writes the instance; any
;;;; other assign type there is error.execution. A change the form makes
;;;; that the chart did not — a user's input — reaches the statechart as the
;;;; external event xforms-value-changed. Whether behaviour is owned by the
;;;; statechart or by XForms actions stays David's question (warp
;;;; q-behaviour-owner); this policy lets either drive the other.

(in-package #:cl-xml-vocabularies-scxml)

(defclass form-instance-datamodel (datamodel)
  ((form :initarg :form :reader form-instance-form :documentation "the XForms FormModel")
   (root :initarg :root :reader form-instance-root :documentation "its default instance's root element")
   (variables :initarg :variables :reader form-instance-variables
              :documentation "an XPath data model holding the $-variables")
   (session :initform nil :accessor form-instance-session)
   (writing :initform nil :accessor form-instance-writing
            :documentation "true while an assign writes the form")
   (written :initform '() :accessor form-instance-written-reversed
            :documentation "the instance nodes assigns wrote, newest first"))
  (:documentation "The XForms-instance data model: a form's instance, written
   through the form's write path."))

(defun form-instance-written (dm)
  "The instance nodes the chart's assigns wrote, in order."
  (reverse (form-instance-written-reversed dm)))

(defun make-form-instance-datamodel (form)
  "The data model of FORM, an XForms FormModel (XF:MAKE-FORM-MODEL): its
   default instance's root element the context of every expression. A
   subscription to FORM's change feed turns a change the chart did not make
   into the external event xforms-value-changed."
  (let* ((root (first (as-items (cl-xml-vocabularies-xforms:form-model-eval form "."))))
         (dm (make-instance 'form-instance-datamodel :form form :root root
                                                     :variables (make-xpath-datamodel))))
    (cl-xml-vocabularies-xforms:form-model-subscribe
     form :function (lambda (batch)
                      (declare (ignore batch))
                      (let ((session (form-instance-session dm)))
                        (when (and session (not (form-instance-writing dm)) (session-running-p session))
                          (send-external-event session (make-event "xforms-value-changed" :type "external"))))))
    dm))

(defmethod session-initialize :after ((s scxml-session))
  "A form-instance data model learns its session, to send it the form's events."
  (let ((dm (session-datamodel s)))
    (when (typep dm 'form-instance-datamodel)
      (setf (form-instance-session dm) s))))

(register-datamodel-policy "xforms-instance"
                           (lambda ()
                             (error 'unsupported-datamodel :name "xforms-instance"
                                                           :message "the xforms-instance data model needs its form: start the session with :datamodel (make-form-instance-datamodel FORM)")))

(defmethod dm-name ((dm form-instance-datamodel)) "xforms-instance")

(defun instance-xpath (dm expression)
  (let ((*print-pretty* nil))
    (as-items (eval:evaluate-xpath expression
                                   :environment (eval:make-environment
                                                 :variables (xdm-variables (form-instance-variables dm))
                                                 :context-item (form-instance-root dm))))))

(defmethod dm-evaluate ((dm form-instance-datamodel) expression)
  (handler-case (instance-xpath dm expression)
    (error (e) (datamodel-error "~a: ~a" expression e))))

(defmethod dm-condition ((dm form-instance-datamodel) expression)
  (handler-case (xpath-true-p (instance-xpath dm (format nil "boolean((~a))" expression)))
    (error (e) (datamodel-error "cond ~a: ~a" expression e))))

(defun in-instance-p (dm node)
  (xpath-true-p (run-xpath "exists($n/ancestor-or-self::node() intersect $r)"
                           (list (cons "n" node) (cons "r" (form-instance-root dm))))))

(defmethod dm-assign ((dm form-instance-datamodel) location value &key (type "replacechildren") attr)
  (let ((targets (dm-evaluate dm location)))
    (cond ((null targets) (datamodel-error "assign: ~a selects no node" location))
          ((notevery #'nav:node-p targets) (datamodel-error "assign: ~a is not a location" location))
          ((notany (lambda (n) (in-instance-p dm n)) targets)
           (dm-assign (form-instance-variables dm) location value :type type :attr attr))
          ((string/= type "replacechildren")
           (datamodel-error "assign: the XForms instance is written by setvalue alone, not ~a" type))
          (t (let ((text (dm-string dm value)))
               (dolist (node targets)
                 (setf (form-instance-writing dm) t)
                 (unwind-protect (cl-xml-vocabularies-xforms:form-model-input (form-instance-form dm) node text)
                   (setf (form-instance-writing dm) nil))
                 (push node (form-instance-written-reversed dm))))))))

(defmethod dm-snapshot ((dm form-instance-datamodel))
  (concatenate 'string
               (first (run-xpath "serialize($r)" (list (cons "r" (form-instance-root dm)))))
               (dm-snapshot (form-instance-variables dm))))

;;; everything else is the $-variables' XPath data model's
(defmethod dm-variable-p ((dm form-instance-datamodel) id) (dm-variable-p (form-instance-variables dm) id))
(defmethod dm-declare ((dm form-instance-datamodel) id value) (dm-declare (form-instance-variables dm) id value))
(defmethod dm-string ((dm form-instance-datamodel) value) (dm-string (form-instance-variables dm) value))
(defmethod dm-bind-event ((dm form-instance-datamodel) event) (dm-bind-event (form-instance-variables dm) event))
(defmethod dm-bind-system ((dm form-instance-datamodel) name value) (dm-bind-system (form-instance-variables dm) name value))
(defmethod dm-foreach-bind ((dm form-instance-datamodel) id item) (dm-foreach-bind (form-instance-variables dm) id item))
(defmethod dm-inline-value ((dm form-instance-datamodel) nodes) (dm-inline-value (form-instance-variables dm) nodes))
(defmethod dm-load-text ((dm form-instance-datamodel) text) (dm-load-text (form-instance-variables dm) text))
(defmethod dm-location-value ((dm form-instance-datamodel) id) (dm-location-value (form-instance-variables dm) id))
(defmethod dm-param-value ((dm form-instance-datamodel) value) (dm-param-value (form-instance-variables dm) value))
(defmethod dm-event-payload ((dm form-instance-datamodel) namelist params content)
  (dm-event-payload (form-instance-variables dm) namelist params content))

(defun form-submit-allowed-p (session state-id)
  "May SESSION's form be submitted: is the statechart in STATE-ID and the form
   submittable (nothing relevant pending or invalid)? A submit control
   guarded by a statechart state reads this."
  (let ((dm (session-datamodel session)))
    (and (typep dm 'form-instance-datamodel)
         (session-in-state-p session state-id)
         (cl-xml-vocabularies-xforms:form-submittable-p (form-instance-form dm))
         t)))
