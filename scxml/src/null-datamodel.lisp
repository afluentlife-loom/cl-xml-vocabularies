;;;; scxml/src/null-datamodel.lisp — the null data model (SCXML 1.0
;;;; Appendix B.1).
;;;;
;;;; SCXML 1.0 Appendix B.1: "The value 'null' for the 'datamodel' attribute
;;;; results in an absent or empty data model." Its boolean expression
;;;; language is the In() predicate alone (SCXML 1.0 Appendix B.1.2): a
;;;; condition In('id') is true when the state id is active. There is no
;;;; location and no value expression, so <data> cannot be declared and
;;;; <assign>, an expr= or a namelist is an error, which the facade raises as
;;;; error.execution (SCXML 1.0 §5.10.1). The system variables have nowhere
;;;; to live and are not bound.

(in-package #:cl-xml-vocabularies-scxml)

(defclass null-datamodel (datamodel) ()
  (:documentation "SCXML 1.0 Appendix B.1's null data model: In() alone."))

(defun make-null-datamodel ()
  (make-instance 'null-datamodel))

(defmethod dm-name ((dm null-datamodel)) "null")

(defun parse-in-predicate (expression)
  "The state id of EXPRESSION when it is In('id') or In(\"id\") (SCXML 1.0
   Appendix B.1.2), white space allowed around its parts; else NIL."
  (flet ((trim (s) (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (let* ((e (trim expression))
           (open (and (> (length e) 3) (string= "In" e :end2 2)
                      (position #\( e :start 2))))
      (when (and open (string= "" (trim (subseq e 2 open)))
                 (char= (char e (1- (length e))) #\)))
        (let ((arg (trim (subseq e (1+ open) (1- (length e))))))
          (when (and (>= (length arg) 2)
                     (member (char arg 0) '(#\' #\"))
                     (char= (char arg 0) (char arg (1- (length arg))))
                     (not (find (char arg 0) arg :start 1 :end (1- (length arg)))))
            (subseq arg 1 (1- (length arg)))))))))

(defmethod dm-condition ((dm null-datamodel) expression)
  (let ((id (parse-in-predicate expression)))
    (unless id
      (datamodel-error "the null data model's only expression is In('id') (SCXML 1.0 Appendix B.1.2): ~s"
                       expression))
    (unless *session*
      (datamodel-error "In() was called outside a running session"))
    (session-in-state-p *session* id)))

(defun no-expressions (what)
  (datamodel-error "the null data model has no ~a (SCXML 1.0 Appendix B.1)" what))

(defmethod dm-variable-p ((dm null-datamodel) id) (declare (ignore id)) nil)
(defmethod dm-declare ((dm null-datamodel) id value)
  (declare (ignore value))
  (no-expressions (format nil "data (<data id=~s>)" id)))
(defmethod dm-evaluate ((dm null-datamodel) expression)
  (declare (ignore expression))
  (no-expressions "value expressions"))
(defmethod dm-string ((dm null-datamodel) value)
  (format nil "~{~a~^ ~}" value))
(defmethod dm-assign ((dm null-datamodel) location value &key type attr)
  (declare (ignore location value type attr))
  (no-expressions "locations"))
(defmethod dm-bind-event ((dm null-datamodel) event) (declare (ignore event)) nil)
(defmethod dm-bind-system ((dm null-datamodel) name value) (declare (ignore name value)) nil)
(defmethod dm-foreach-bind ((dm null-datamodel) id item)
  (declare (ignore id item))
  (no-expressions "<foreach> variables"))
(defmethod dm-inline-value ((dm null-datamodel) nodes)
  (loop for n in nodes collect (nav:string-value n)))
(defmethod dm-load-text ((dm null-datamodel) text) (list text))
(defmethod dm-location-value ((dm null-datamodel) id)
  (declare (ignore id))
  (no-expressions "namelist variables"))
(defmethod dm-param-value ((dm null-datamodel) value) value)
(defmethod dm-event-payload ((dm null-datamodel) namelist params content)
  (declare (ignore namelist params))
  content)
(defmethod dm-snapshot ((dm null-datamodel)) nil)
