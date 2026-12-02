;;;; scxml/src/chart.lisp — the core's chart model and its builder protocol.
;;;;
;;;; A chart is states of five kinds (the root, state, parallel, final,
;;;; history; SCXML 1.0 §3.2 to §3.10), each with its transitions, its
;;;; initial transition, its onentry and onexit content, and a DOCUMENT
;;;; ORDER: the order in which a builder added it, which is the order the
;;;; algorithm's entry, exit and transition-content orders read (SCXML 1.0
;;;; §3.13, SCXML 1.0 Appendix D). What a transition's condition and a
;;;; state's content ARE is the builder's business: the core only hands them
;;;; back to the session's hooks (TRANSITION-ENABLED-BY-CONDITION-P,
;;;; EXECUTE-CONTENT). A facade attaches its own data to a state or a chart
;;;; as properties.
;;;;
;;;; THE BUILDER. A chart is never made by hand: a builder is given the
;;;; states and transitions in document order (BUILDER-ADD-STATE,
;;;; BUILDER-ADD-TRANSITION, BUILDER-SET-INITIAL, BUILDER-ADD-ONENTRY,
;;;; BUILDER-ADD-ONEXIT) and FINISH-CHART resolves every target, supplies the
;;;; default initial transitions (SCXML 1.0 §3.3: the first child state in
;;;; document order) and refuses a chart SCXML 1.0 could not run, with a
;;;; CHART-ERROR naming why.

(in-package #:cl-xml-vocabularies-scxml/core)

(define-condition chart-error (error)
  ((message :initarg :message :reader chart-error-message))
  (:report (lambda (c s) (format s "~A" (chart-error-message c))))
  (:documentation "A chart a builder was given that SCXML 1.0 could not run:
   two states with one id, a target that names no state, a history state
   without its default transition (SCXML 1.0 §3.10.2)."))

(defun chart-error (control &rest args)
  (error 'chart-error :message (apply #'format nil control args)))

(defclass chart-state ()
  ((id :initarg :id :reader state-id)
   (kind :initarg :kind :reader state-kind
         :documentation ":ROOT, :STATE, :PARALLEL, :FINAL or :HISTORY")
   (parent :initarg :parent :initform nil :reader state-parent)
   (children :initform '() :accessor state-children
             :documentation "child states, history states included, in document order")
   (transitions :initform '() :accessor state-transitions
                :documentation "its transitions, in document order")
   (initial :initform nil :accessor state-initial
            :documentation "the initial TRANSITION of a compound state or the root")
   (onentry :initform '() :accessor state-onentry
            :documentation "content blocks, in document order")
   (onexit :initform '() :accessor state-onexit
           :documentation "content blocks, in document order")
   (history-type :initarg :history-type :initform nil :reader state-history-type
                 :documentation ":SHALLOW or :DEEP for a history state")
   (order :initarg :order :reader state-order
          :documentation "the state's place in document order")
   (properties :initform '() :accessor state-properties
               :documentation "a plist a facade keeps its own data in"))
  (:documentation "A state of a chart, of one of five kinds."))

(defmethod print-object ((s chart-state) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~(~a~) ~a" (state-kind s) (state-id s))))

(defun state-property (state key &optional default)
  (getf (state-properties state) key default))

(defun (setf state-property) (value state key)
  (setf (getf (state-properties state) key) value))

(defclass chart-transition ()
  ((source :initarg :source :reader transition-source)
   (events :initarg :events :initform '() :reader transition-events
           :documentation "event descriptors (SCXML 1.0 §3.12.1), NIL for an eventless transition")
   (condition :initarg :condition :initform nil :reader transition-condition
              :documentation "NIL, or what the session's TRANSITION-ENABLED-BY-CONDITION-P reads")
   (target-ids :initarg :target-ids :initform '() :reader transition-target-ids)
   (targets :initform '() :accessor transition-targets)
   (type :initarg :type :initform :external :reader transition-type
         :documentation ":EXTERNAL or :INTERNAL (SCXML 1.0 §3.5)")
   (content :initarg :content :initform nil :reader transition-content
            :documentation "NIL, or the content block EXECUTE-CONTENT runs")
   (order :initarg :order :reader transition-order
          :documentation "the transition's place in document order"))
  (:documentation "A transition of a chart."))

(defmethod print-object ((tr chart-transition) stream)
  (print-unreadable-object (tr stream :type t)
    (format stream "~a ~{~a~^ ~} -> ~{~a~^ ~}" (state-id (transition-source tr))
            (transition-events tr) (transition-target-ids tr))))

(defclass chart ()
  ((root :initarg :root :reader chart-root)
   (name :initarg :name :initform nil :reader chart-name)
   (binding :initarg :binding :initform :early :reader chart-binding
            :documentation ":EARLY or :LATE (SCXML 1.0 §5.3.3)")
   (datamodel-name :initarg :datamodel-name :initform nil :reader chart-datamodel-name)
   (states :initarg :states :reader chart-states :documentation "id -> CHART-STATE")
   (all-states :initarg :all-states :reader chart-all-states
               :documentation "every state, the root first, in document order")
   (properties :initarg :properties :initform '() :accessor chart-properties))
  (:documentation "A statechart: its root, its states by id, in document order."))

(defun chart-property (chart key &optional default)
  (getf (chart-properties chart) key default))

(defun (setf chart-property) (value chart key)
  (setf (getf (chart-properties chart) key) value))

(defun find-chart-state (chart id)
  (gethash id (chart-states chart)))

;;; ---- the relations SCXML 1.0 Appendix D reads -----------------------------

(defun history-state-p (s) (eq (state-kind s) :history))
(defun final-state-p (s) (eq (state-kind s) :final))
(defun parallel-state-p (s) (eq (state-kind s) :parallel))
(defun root-state-p (s) (eq (state-kind s) :root))

(defun compound-state-p (s)
  "A <state> with child <state>, <parallel> or <final> elements (SCXML 1.0
   §3.3); the root is not one (SCXML 1.0 Appendix D's isCompoundState)."
  (and (eq (state-kind s) :state)
       (some (lambda (c) (member (state-kind c) '(:state :parallel :final))) (state-children s))
       t))

(defun atomic-state-p (s)
  "A <final>, or a <state> with no child state (SCXML 1.0 §3.3)."
  (or (final-state-p s)
      (and (eq (state-kind s) :state) (not (compound-state-p s)))))

(defun child-states (s)
  "S's children that are states proper: history pseudo-states left out
   (SCXML 1.0 Appendix D's getChildStates)."
  (remove :history (state-children s) :key #'state-kind))

(defun proper-ancestors (s &optional stop)
  "S's ancestors, nearest first, up to but not including STOP; to the root,
   included, when STOP is NIL (SCXML 1.0 Appendix D's getProperAncestors)."
  (loop for p = (state-parent s) then (state-parent p)
        while (and p (not (eq p stop)))
        collect p))

(defun descendant-state-p (s ancestor)
  "Is S a descendant of ANCESTOR (SCXML 1.0 Appendix D's isDescendant)?"
  (and ancestor
       (loop for p = (state-parent s) then (state-parent p)
             while p thereis (eq p ancestor))))

;;; ---- the builder ------------------------------------------------------------

(defclass chart-builder ()
  ((states :initform (make-hash-table :test 'equal) :reader builder-states)
   (all :initform '() :accessor builder-all :documentation "states, newest first")
   (pending :initform '() :accessor builder-pending :documentation "transitions to resolve")
   (order :initform 0 :accessor builder-order)
   (anonymous :initform 0 :accessor builder-anonymous)
   (root :initform nil :accessor builder-root))
  (:documentation "Collects a chart's states and transitions, in document order."))

(defun make-chart-builder ()
  (make-instance 'chart-builder))

(defun next-order (builder)
  (incf (builder-order builder)))

(defun builder-add-state (builder parent kind &key id history-type)
  "A new state of KIND (:ROOT, :STATE, :PARALLEL, :FINAL, :HISTORY) under
   PARENT (NIL for the root), last of PARENT's children. ID NIL gets a
   generated one (SCXML 1.0 §3.14: a state without an id is given one).
   HISTORY-TYPE :SHALLOW or :DEEP for a history state."
  (unless (member kind '(:root :state :parallel :final :history))
    (chart-error "~s is not a kind of state" kind))
  (when (and (eq kind :root) (builder-root builder))
    (chart-error "a chart has one root"))
  (when (and (null parent) (not (eq kind :root)))
    (chart-error "a ~(~a~) state needs a parent" kind))
  (let* ((id (or id (format nil "__state.~d" (incf (builder-anonymous builder)))))
         (state (make-instance 'chart-state :id id :kind kind :parent parent
                                            :history-type (and (eq kind :history) (or history-type :shallow))
                                            :order (next-order builder))))
    (when (gethash id (builder-states builder))
      (chart-error "two states have the id ~s" id))
    (setf (gethash id (builder-states builder)) state)
    (push state (builder-all builder))
    (if parent
        (setf (state-children parent) (append (state-children parent) (list state)))
        (setf (builder-root builder) state))
    state))

(defun make-transition (builder source events condition target-ids type content)
  (let ((tr (make-instance 'chart-transition :source source :events events :condition condition
                                             :target-ids target-ids :type type :content content
                                             :order (next-order builder))))
    (push tr (builder-pending builder))
    tr))

(defun builder-add-transition (builder source &key events condition target-ids (type :external) content)
  "A transition of SOURCE, last of its transitions: EVENTS its descriptors
   (NIL for eventless), CONDITION and CONTENT for the session's hooks,
   TARGET-IDS the ids it targets (NIL for a targetless transition)."
  (unless (member type '(:external :internal))
    (chart-error "~s is not a transition type" type))
  (let ((tr (make-transition builder source events condition target-ids type content)))
    (setf (state-transitions source) (append (state-transitions source) (list tr)))
    tr))

(defun builder-set-initial (builder state target-ids &key content)
  "STATE's initial transition: to TARGET-IDS, with CONTENT (SCXML 1.0 §3.6)."
  (when (state-initial state)
    (chart-error "state ~s has two initial transitions" (state-id state)))
  (setf (state-initial state) (make-transition builder state '() nil target-ids :external content)))

(defun builder-add-onentry (builder state content)
  (declare (ignore builder))
  (setf (state-onentry state) (append (state-onentry state) (list content))))

(defun builder-add-onexit (builder state content)
  (declare (ignore builder))
  (setf (state-onexit state) (append (state-onexit state) (list content))))

(defun default-initial (builder state)
  "STATE's initial transition when none was given: the first child state in
   document order (SCXML 1.0 §3.3), for a compound state or the root."
  (let ((first (find-if (lambda (c) (not (history-state-p c))) (state-children state))))
    (when (and first (member (state-kind state) '(:root :state)) (null (state-initial state)))
      (builder-set-initial builder state (list (state-id first))))))

(defun resolve-targets (builder tr)
  (setf (transition-targets tr)
        (loop for id in (transition-target-ids tr)
              collect (or (gethash id (builder-states builder))
                          (chart-error "a transition of ~s targets ~s, which is no state"
                                       (state-id (transition-source tr)) id)))))

(defun check-initial-targets (state)
  "An initial transition's targets are descendants of its state (SCXML 1.0
   §3.6), and a history state's default transition has a target (SCXML 1.0
   §3.10.2)."
  (let ((tr (state-initial state)))
    (when tr
      (dolist (target (transition-targets tr))
        (unless (descendant-state-p target state)
          (chart-error "the initial transition of ~s targets ~s, which is not its descendant"
                       (state-id state) (state-id target))))))
  (when (history-state-p state)
    (let ((tr (first (state-transitions state))))
      (unless (and tr (transition-targets tr))
        (chart-error "history state ~s has no default transition" (state-id state))))))

(defun finish-chart (builder &key name (binding :early) datamodel-name properties)
  "The chart BUILDER was given: every target resolved, every compound
   state's and the root's default initial transition supplied, refused with
   a CHART-ERROR when SCXML 1.0 could not run it."
  (let ((root (builder-root builder)))
    (unless root (chart-error "a chart needs a root"))
    (unless (member binding '(:early :late))
      (chart-error "~s is not a binding" binding))
    (let ((all (reverse (builder-all builder))))
      (dolist (s all) (default-initial builder s))
      (dolist (tr (builder-pending builder)) (resolve-targets builder tr))
      (dolist (s all) (check-initial-targets s))
      (make-instance 'chart :root root :name name :binding binding :datamodel-name datamodel-name
                            :states (builder-states builder) :all-states all
                            :properties properties))))
