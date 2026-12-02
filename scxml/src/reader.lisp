;;;; scxml/src/reader.lisp — the facade's reader: an SCXML document into a
;;;; chart, through the core's builder protocol.
;;;;
;;;; The document is parsed by the engine; its states (SCXML 1.0 §3.2 to
;;;; §3.10) are given to a CHART-BUILDER in document order, so the chart's
;;;; document order is the document's (SCXML 1.0 §3.13). Conditions and
;;;; executable content are compiled here into functions of a session
;;;; (executable.lisp); the <data>, <invoke> and <donedata> of a state are kept
;;;; as the engine's nodes in the state's properties, for the session to read
;;;; when SCXML 1.0 §5.3 and §6.4 say. What SCXML 1.0 refuses at load time is
;;;; an SCXML-DOCUMENT-ERROR; a data model this system has no policy for is
;;;; UNSUPPORTED-DATAMODEL.

(in-package #:cl-xml-vocabularies-scxml)

(defparameter +scxml-namespace-uri+ "http://www.w3.org/2005/07/scxml"
  "The SCXML namespace (SCXML 1.0 §3.1).")

(define-condition scxml-document-error (error)
  ((message :initarg :message :reader scxml-document-error-message))
  (:report (lambda (c s) (format s "~A" (scxml-document-error-message c))))
  (:documentation "A document SCXML 1.0 does not accept as a chart."))

(define-condition unsupported-datamodel (scxml-document-error)
  ((name :initarg :name :reader unsupported-datamodel-name))
  (:documentation "<scxml datamodel=…> names a data model this system has no policy for."))

(defun document-error (control &rest args)
  (error 'scxml-document-error :message (apply #'format nil control args)))

;;; ---- the data model policies by name ------------------------------------------

(defvar *default-datamodel* "xpath"
  "The data model of a document whose <scxml> names none: SCXML 1.0 §3.2
   leaves it to the platform.")

(defvar *datamodel-policies*
  (list (cons "xpath" 'make-xpath-datamodel)
        (cons "null" 'make-null-datamodel))
  "(NAME . MAKER) for every data model a session can be started with: MAKER,
   a function designator, is called with no argument. A DEFVAR, so a policy
   another system registers survives a reload of this file.")

(defun register-datamodel-policy (name maker)
  "Make the data model NAME (an <scxml datamodel=…> value) one a session can
   be started with: MAKER, of no argument, makes its data model object."
  (let ((cell (assoc name *datamodel-policies* :test #'string=)))
    (if cell
        (setf (cdr cell) maker)
        (setf *datamodel-policies* (append *datamodel-policies* (list (cons name maker))))))
  name)

(defun make-datamodel-for (name)
  "A new data model object of the policy NAME."
  (let ((cell (assoc name *datamodel-policies* :test #'string=)))
    (unless cell
      (error 'unsupported-datamodel :name name
                                    :message (format nil "no data model policy for datamodel=~s (this system has ~{~s~^, ~})"
                                                     name (mapcar #'car *datamodel-policies*))))
    (funcall (cdr cell))))

;;; ---- the document's nodes ---------------------------------------------------

(defun element-node-p (node)
  (eq (nav:node-type node) :element))

(defun scxml-element-p (node &optional name)
  (and (element-node-p node)
       (equal (nav:namespace-uri node) +scxml-namespace-uri+)
       (or (null name) (string= (nav:local-name node) name))))

(defun attribute (node name)
  "The value of NODE's unqualified attribute NAME, or NIL."
  (loop for a in (nav:attributes node)
        when (and (member (nav:namespace-uri a) '(nil "") :test #'equal)
                  (string= (nav:local-name a) name))
          return (nav:string-value a)))

(defun scxml-children (node &optional name)
  "NODE's child elements in the SCXML namespace, NAME ones only if given."
  (remove-if-not (lambda (c) (scxml-element-p c name)) (nav:child-nodes node)))

(defun content-nodes (node)
  "NODE's element and text children: inline content (SCXML 1.0 §5.2.2)."
  (remove-if-not (lambda (c) (member (nav:node-type c) '(:element :text))) (nav:child-nodes node)))

(defun split-tokens (string)
  "STRING's white-space-separated tokens."
  (let ((out '()) (start nil))
    (loop for i from 0 to (length string)
          for c = (if (< i (length string)) (char string i) #\Space)
          do (if (member c '(#\Space #\Tab #\Newline #\Return))
                 (when start (push (subseq string start i) out) (setf start nil))
                 (unless start (setf start i))))
    (nreverse out)))

;;; ---- the chart ------------------------------------------------------------------

(defparameter +state-kinds+
  '(("state" . :state) ("parallel" . :parallel) ("final" . :final) ("history" . :history)))

(defun read-transition (builder state node)
  (builder-add-transition builder state
                          :events (let ((e (attribute node "event"))) (and e (split-tokens e)))
                          :condition (let ((c (attribute node "cond"))) (and c (compile-condition c)))
                          :target-ids (split-tokens (or (attribute node "target") ""))
                          :type (if (equal (attribute node "type") "internal") :internal :external)
                          :content (compile-block (scxml-children node))))

(defun read-initial-element (builder state node)
  "<initial>: its one <transition>'s targets and content (SCXML 1.0 §3.6)."
  (let ((tr (first (scxml-children node "transition"))))
    (unless tr (document-error "<initial> in ~s has no <transition>" (state-id state)))
    (builder-set-initial builder state (split-tokens (or (attribute tr "target") ""))
                         :content (compile-block (scxml-children tr)))))

(defun read-state-child (builder state child)
  (let* ((name (nav:local-name child))
         (kind (cdr (assoc name +state-kinds+ :test #'string=))))
    (cond (kind (read-state builder child kind state))
          ((string= name "transition") (read-transition builder state child))
          ((string= name "initial") (read-initial-element builder state child))
          ((string= name "onentry") (builder-add-onentry builder state (compile-block (scxml-children child))))
          ((string= name "onexit") (builder-add-onexit builder state (compile-block (scxml-children child))))
          ((string= name "invoke")
           (setf (state-property state :invokes) (append (state-property state :invokes) (list child))))
          ((string= name "datamodel")
           (setf (state-property state :data) (append (state-property state :data) (scxml-children child "data"))))
          ((string= name "donedata") (setf (state-property state :donedata) child)))))

(defun read-state (builder node kind parent)
  "NODE, a state element of KIND (or the <scxml> root), into BUILDER under
   PARENT, its children in document order."
  (let ((state (builder-add-state builder parent kind
                                  :id (attribute node "id")
                                  :history-type (and (eq kind :history)
                                                     (if (equal (attribute node "type") "deep") :deep :shallow)))))
    (dolist (child (scxml-children node))
      (read-state-child builder state child))
    (let ((initial (attribute node "initial")))
      (when (and initial (member kind '(:root :state)))
        (builder-set-initial builder state (split-tokens initial))))
    state))

(defun root-element (source)
  "The <scxml> element of SOURCE: XML text, a document node or an element."
  (let* ((node (if (stringp source) (nav:parse-xml source) source))
         (root (if (element-node-p node) node (find-if #'element-node-p (nav:child-nodes node)))))
    (unless (and root (scxml-element-p root "scxml"))
      (document-error "not an SCXML document: the root is ~a in ~s"
                      (and root (nav:local-name root)) (and root (nav:namespace-uri root))))
    root))

(defun read-scxml (source &key base)
  "The chart of SOURCE, an SCXML document as XML text, a document node or
   its <scxml> element. BASE is the directory src= attributes resolve
   against. Signals SCXML-DOCUMENT-ERROR for a document SCXML 1.0 does not
   accept, UNSUPPORTED-DATAMODEL for a data model with no policy."
  (let* ((root (root-element source))
         (datamodel (or (attribute root "datamodel") *default-datamodel*))
         (builder (make-chart-builder)))
    (unless (assoc datamodel *datamodel-policies* :test #'string=)
      (make-datamodel-for datamodel))
    (handler-case
        (progn
          (read-state builder root :root nil)
          (finish-chart builder :name (attribute root "name")
                                :binding (if (equal (attribute root "binding") "late") :late :early)
                                :datamodel-name datamodel
                                :properties (list :base base)))
      (chart-error (e) (document-error "~a" (chart-error-message e))))))

(defun read-scxml-file (path)
  "The chart of the SCXML document at PATH; src= resolves against its directory."
  (let ((path (pathname path)))
    (read-scxml (uiop:read-file-string path) :base (uiop:pathname-directory-pathname path))))
