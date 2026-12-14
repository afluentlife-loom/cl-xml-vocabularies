;;;; streamed-violations.lisp — a streamed violation as a published condition, with restarts
;;;;
;;;; STREAMED VALIDATION, STEP W1 (afl-w, 2026-10-20; docs/backlog/
;;;; streamed-validation.xhtml, the W1 block, which is this file's public
;;;; API; issue #30's first slice). A validator on a stream makes each
;;;; finding at the event that settles it, before that event's bytes
;;;; (XSLT 3.0 §2.12: "the validator should stop the flow of data to the
;;;; transformer, so that the transformer never sees invalid data").
;;;; Under the failure mode :RESTARTS the finding is SIGNALLED there as a
;;;; condition, a STREAMED-VALIDITY-VIOLATION, carrying step O's VIOLATION
;;;; record, and with the restarts the trust in force offers:
;;;;
;;;;   STOP-FLOW        always — §2.12's default
;;;;   SKIP-NODE        drop the offending node and continue: trusted only,
;;;;                    and only for a node that has not begun to flow
;;;;   USE-VALUE        CL's own: a value stands in (a declared default)
;;;;   DEFER-TO-REPAIR  #43's: the sink's router takes it, the node flows
;;;;
;;;; The sink's HANDLER picks one of the OFFERED restarts
;;;; (SIGNAL-STREAMED-VIOLATION); it cannot invent one.
;;;;
;;;; THE CLASS NAMES. src/eval/spec-codes.lisp's +SPEC-ERROR-CODES+ spells a
;;;; code as its eight-character name, family letters then four digits, in
;;;; upper case ("FODC0007"); its err: identity is that local name in
;;;; http://www.w3.org/2005/xqt-errors. A code's class is named
;;;; STREAMED-VIOLATION- and the code, so the symbol's name ends in exactly
;;;; the table's spelling, and STREAMED-VIOLATION-CLASS maps the one to the
;;;; other. The XSD classes are signalled by the XSD stream once W2 wires
;;;; it (Intel); W1 defines them.

(in-package #:cl-xml-vocabularies/dom)

(defvar *streamed-trust* t
  "The trust a streamed validator's restarts are offered under: T at top
   level. A validated copy binds it to its own request AND this value, so
   trust only tightens inward (issue #30's rule, as for trust-external): a
   copy run inside another's handler is never more trusted than the outer.
   SKIP-NODE is offered only under it. Read on the consumer's thread, where
   the restarts are offered.")

(define-condition streamed-validity-violation (error)
  ((violation :initarg :violation :reader streamed-violation-record)
   (offered :initarg :offered :initform '(stop-flow) :reader streamed-violation-offered)
   (stand-in :initarg :stand-in :initform nil :reader streamed-violation-stand-in))
  (:report (lambda (c s)
             (let ((v (streamed-violation-record c)))
               (format s "err:~a — a streamed validity violation: ~a~@[ (at ~a)~]; offered: ~{~(~a~)~^, ~}"
                       (violation-code v) (violation-message v) (violation-path v)
                       (streamed-violation-offered c)))))
  (:documentation "A violation found by a streamed validator, signalled at
   the event that made it, before that event's bytes flow (step W1). RECORD
   is step O's VIOLATION (code, message, path, unit); OFFERED the restarts
   offered for it, STOP-FLOW first; STAND-IN, when USE-VALUE is offered,
   the value that can stand in. The base of one class per code
   (STREAMED-VIOLATION-CLASS)."))

(defgeneric streamed-violation-code (condition)
  (:documentation "The error code CONDITION's class stands for, as
   +SPEC-ERROR-CODES+ spells it, or the record's for the base class.")
  (:method ((c streamed-validity-violation)) (violation-code (streamed-violation-record c))))

(define-condition streamed-violation-fodc0007 (streamed-validity-violation) ()
  (:documentation "FODC0007 (spec:fn-40#func-doc “fn:doc”): the document is not valid
   against its DTD — found by the streamed DTD validator."))

(define-condition streamed-violation-xtte1510 (streamed-validity-violation) ()
  (:documentation "XTTE1510: validation=\"strict\" found the node invalid —
   for the XSD stream (W2)."))

(define-condition streamed-violation-xtte1512 (streamed-validity-violation) ()
  (:documentation "XTTE1512: validation=\"strict\" found no top-level
   declaration for the element — for the XSD stream (W2)."))

(define-condition streamed-violation-xtte1515 (streamed-validity-violation) ()
  (:documentation "XTTE1515: validation=\"lax\" (or a type) found the node
   invalid — for the XSD stream (W2)."))

(define-condition streamed-violation-xtte1555 (streamed-validity-violation) ()
  (:documentation "XTTE1555: a document's ID/IDREF or identity-constraint
   validation failed — for the XSD stream (W2)."))

(define-condition streamed-violation-fodc0016 (streamed-validity-violation) ()
  (:documentation "FODC0016 (spec:fn-40#func-doc “fn:doc”): an external resource is
   required and trust-external is not true — a fetch refused while a
   streamed copy reads. STOP-FLOW only: nothing can stand in for a resource
   that was not read."))

(define-condition streamed-violation-fodc0002 (streamed-validity-violation) ()
  (:documentation "FODC0002 (spec:fn-40#func-doc “fn:doc”): a relative system identifier
   with no base URI to resolve it against — refused by name while a streamed
   copy reads (SYSTEM-IDENTIFIER-UNBASED; internal record of 2026-11-22, decision of 2026-11-22), at every
   trust. STOP-FLOW only, as FODC0016's: nothing was read. Until internal record of 2026-11-24
   (decision of 2026-11-22) it was published as FODC0016."))

(defparameter +streamed-violation-classes+
  '(("FODC0007" . streamed-violation-fodc0007)
    ("XTTE1510" . streamed-violation-xtte1510)
    ("XTTE1512" . streamed-violation-xtte1512)
    ("XTTE1515" . streamed-violation-xtte1515)
    ("XTTE1555" . streamed-violation-xtte1555)
    ("FODC0016" . streamed-violation-fodc0016)
    ("FODC0002" . streamed-violation-fodc0002))
  "Code → class, one per code the streamed validators raise (step W1). Each
   code is spelled as +SPEC-ERROR-CODES+ declares it.")

(defmethod streamed-violation-code ((c streamed-violation-fodc0007)) "FODC0007")
(defmethod streamed-violation-code ((c streamed-violation-xtte1510)) "XTTE1510")
(defmethod streamed-violation-code ((c streamed-violation-xtte1512)) "XTTE1512")
(defmethod streamed-violation-code ((c streamed-violation-xtte1515)) "XTTE1515")
(defmethod streamed-violation-code ((c streamed-violation-xtte1555)) "XTTE1555")
(defmethod streamed-violation-code ((c streamed-violation-fodc0016)) "FODC0016")

(defmethod streamed-violation-code ((c streamed-violation-fodc0002)) "FODC0002")

(defun streamed-violation-class (code)
  "The condition class for CODE (a string as +SPEC-ERROR-CODES+ spells it),
   or the base class STREAMED-VALIDITY-VIOLATION for a code with none."
  (or (cdr (assoc code +streamed-violation-classes+ :test #'string=))
      'streamed-validity-violation))

(defun streamed-violation-err-qname (condition)
  "CONDITION's err: identity as an EQName,
   `Q{http://www.w3.org/2005/xqt-errors}FODC0007': what xsl:catch and
   XQuery's catch select on."
  (format nil "Q{http://www.w3.org/2005/xqt-errors}~a" (streamed-violation-code condition)))

(define-condition streamed-restart-not-offered (error)
  ((chosen :initarg :chosen :reader streamed-restart-not-offered-chosen)
   (offered :initarg :offered :reader streamed-restart-not-offered-offered))
  (:report (lambda (c s)
             (format s "a streamed violation's handler chose ~s, which was not offered (offered: ~{~(~a~)~^, ~})"
                     (streamed-restart-not-offered-chosen c) (streamed-restart-not-offered-offered c))))
  (:documentation "A handler named a restart its violation was not offered
   (step W1): a handler picks among the OFFERED restarts and cannot invent
   one — not even one an outer scope establishes."))

(defun offered-streamed-restarts (&key trusted droppable stand-in-p router)
  "The restarts a streamed violation is offered, in order: STOP-FLOW
   always; SKIP-NODE when TRUSTED and the node is DROPPABLE (it has not
   begun to flow); USE-VALUE when a value can stand in (STAND-IN-P);
   DEFER-TO-REPAIR when there is a ROUTER (step W1)."
  (append '(stop-flow)
          (and trusted droppable '(skip-node))
          (and stand-in-p '(use-value))
          (and router '(defer-to-repair))))

(defun %choose-streamed-restart (condition handler)
  "HANDLER's pick for CONDITION, invoked: a restart name (matched by name,
   so :SKIP-NODE serves), (USE-VALUE VALUE), or NIL for the first offered —
   STOP-FLOW for a violation, ABORT for a size-contract mismatch
   (size-contracts.lisp, whose condition answers OFFERED too). A name
   CONDITION was not offered is STREAMED-RESTART-NOT-OFFERED, before any
   lookup: that check is what keeps an outer scope's restart of the same
   name from being taken (pinned). An offered name is always this
   condition's own, innermost, restart; FIND-RESTART is given CONDITION as
   well, but that alone is not observable (afl-w W1 falsification G3)."
  (let* ((choice (and handler (funcall handler condition)))
         (offered (streamed-violation-offered condition))
         (name (if (consp choice) (first choice) (or choice (first offered))))
         (match (and (symbolp name)
                     (find (symbol-name name) offered :key #'symbol-name :test #'string=))))
    (unless match
      (error 'streamed-restart-not-offered :chosen choice :offered offered))
    (apply #'invoke-restart (find-restart match condition) (and (consp choice) (rest choice)))))

(defun signal-streamed-violation (violation &key offered stand-in router handler)
  "Signal VIOLATION (a step O record) as its code's condition, offering
   OFFERED (OFFERED-STREAMED-RESTARTS'), and let HANDLER pick
   (%CHOOSE-STREAMED-RESTART). Returns what was picked: :STOP-FLOW,
   :SKIP-NODE, (:USE-VALUE VALUE) — STAND-IN unless the handler gave one —
   or :DEFER-TO-REPAIR, after ROUTER has been called with the condition.
   The caller does what the answer says (step W1). A restart not OFFERED is
   not visible at all (its :TEST)."
  (let ((condition (make-condition (streamed-violation-class (violation-code violation))
                                   :violation violation :offered offered :stand-in stand-in)))
    (handler-bind ((streamed-validity-violation
                     (lambda (c) (when (eq c condition) (%choose-streamed-restart c handler)))))
      (restart-case (error condition)
        (stop-flow ()
          :report "Stop the flow before the violating node (XSLT 3.0 §2.12)."
          :test (lambda (c) (declare (ignore c)) (member 'stop-flow offered))
          :stop-flow)
        (skip-node ()
          :report "Drop the offending node, and its subtree, and continue."
          :test (lambda (c) (declare (ignore c)) (member 'skip-node offered))
          :skip-node)
        (use-value (&optional (value stand-in))
          :report "Write the value that stands in (a declared default) and continue."
          :test (lambda (c) (declare (ignore c)) (member 'use-value offered))
          (list :use-value value))
        (defer-to-repair ()
          :report "Hand the violation to the sink's router, and let the node flow."
          :test (lambda (c) (declare (ignore c)) (member 'defer-to-repair offered))
          (funcall router condition)
          :defer-to-repair)))))

(defgeneric sink-violation-handler (sink)
  (:documentation "The function SINK's streamed validator calls with each
   STREAMED-VALIDITY-VIOLATION under :RESTARTS, to pick a restart; NIL
   (the default) means STOP-FLOW. Step W1.")
  (:method (sink) (declare (ignore sink)) nil))

(defgeneric sink-repair-router (sink)
  (:documentation "The function SINK hands a deferred violation to (#43's
   repair), called with the condition; NIL (the default) means
   DEFER-TO-REPAIR is not offered. Step W1.")
  (:method (sink) (declare (ignore sink)) nil))
