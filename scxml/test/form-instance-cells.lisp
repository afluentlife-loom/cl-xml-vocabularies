;;;; scxml/test/form-instance-cells.lisp — the XForms-instance data model:
;;;; a form and a statechart on one instance (internal record of 2026-11-26 H2 b).
;;;;
;;;; An order form (amount, status) and a chart (editing, ready, submitted).
;;;; The user's input reaches the chart as xforms-value-changed; the chart's
;;;; assign of status goes through the form's write path, so the form's
;;;; change feed holds one batch for it, whose changed node is the node the
;;;; trace's assign wrote; the form's submit is allowed only in the chart's
;;;; ready state and only while the form is submittable.

(in-package #:cl-xml-vocabularies-scxml/test)

(defparameter +order-form+
  "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><xf:model id='m'><xf:instance><order><amount>0</amount><status>draft</status></order></xf:instance><xf:bind id='ka' nodeset='amount' constraint='number(.) &gt; 0'/><xf:bind id='ks' nodeset='status'/></xf:model></h:head><h:body><xf:input ref='amount'><xf:label>Amount</xf:label></xf:input></h:body></h:html>"
  "The order form: an amount that must be positive, and a status.")

(defparameter +order-chart+
  "<scxml xmlns='http://www.w3.org/2005/07/scxml' version='1.0' datamodel='xforms-instance' initial='editing'>
     <state id='editing'>
       <transition event='xforms-value-changed' cond='number(amount) &gt; 0' target='ready'/>
     </state>
     <state id='ready'>
       <onentry><assign location='status' expr=\"'ready'\"/></onentry>
       <transition event='submit' target='submitted'/>
     </state>
     <state id='submitted'>
       <onentry><assign location='status' expr=\"'submitted'\"/></onentry>
     </state>
   </scxml>"
  "The order's statechart, on the form's instance.")

(defun order-form ()
  (cl-xml-vocabularies-xforms:make-form-model
   (nav:parse-xml (coerce +order-form+ '(simple-array character (*))))))

(defun batch-nodes (batch)
  (mapcar #'cdr (getf batch :values)))

(defun test-form-instance ()
  (format t "~&  -- the XForms-instance data model --~%")
  (handler-case
      (let* ((form (order-form))
             (dm (make-form-instance-datamodel form))
             (feed (cl-xml-vocabularies-xforms:form-model-subscribe form))
             (host (make-statechart-host))
             (session (start-scxml host (read-scxml +order-chart+) :datamodel dm))
             (amount (first (cl-xml-vocabularies-xforms:form-model-items form "ka")))
             (status (first (cl-xml-vocabularies-xforms:form-model-items form "ks"))))
        (run-until-idle host)
        (check "form: the chart starts in editing" '("editing") (session-active-ids session))
        (check "form: no submit in editing, the amount invalid" nil (form-submit-allowed-p session "ready"))
        ;; the user types an amount
        (cl-xml-vocabularies-xforms:form-model-input form amount "5")
        (run-until-idle host)
        (check "form: the user's input reached the chart as xforms-value-changed" '("ready")
               (session-active-ids session))
        (check "form: the chart's assign is in the form" "ready"
               (cl-xml-vocabularies-xforms:form-model-value form "ks"))
        (check "form: submit allowed in ready, the form submittable" t (form-submit-allowed-p session "ready"))
        (let ((batches (loop for b = (cl-xml-vocabularies-xforms:next-change-batch feed) while b collect b)))
          (check "form: two batches, the user's then the chart's" 2 (length batches))
          (check "form: the user's batch changed the amount" (list amount) (batch-nodes (first batches)))
          (check "form: the chart's batch changed what its assign wrote" (form-instance-written dm)
                 (batch-nodes (second batches)))
          (check "form: the chart wrote the status node" (list status) (form-instance-written dm)))
        (let ((entry (find-if (lambda (e) (member "ready" (trace-entry-entered e) :test #'string=))
                              (session-trace session))))
          (check "form: the trace's entry into ready records the instance's new state" t
                 (and entry (trace-entry-datamodel entry)
                      (search "<status>ready</status>" (trace-entry-datamodel entry)) t)))
        (send-event session "submit")
        (run-until-idle host)
        (check "form: submit leaves ready for submitted" '("submitted") (session-active-ids session))
        (check "form: the status is submitted" "submitted" (cl-xml-vocabularies-xforms:form-model-value form "ks"))
        (check "form: no submit outside ready" nil (form-submit-allowed-p session "ready")))
    (error (e) (check "form: the cells ran" nil (princ-to-string e)))))
