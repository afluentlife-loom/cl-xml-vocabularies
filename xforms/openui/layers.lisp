;;;; xforms/openui/layers.lisp — the layer split: the business logic is an
;;;; OWNED XForms model (its instances and integrity binds, an xf:model
;;;; element kept in a file of its own); an interface written in OpenUI Lang
;;;; adds controls and presentation and may only REFER to the model's nodes,
;;;; by the ids of its binds.
;;;;
;;;; Two checks keep a user-designed interface from weakening the model:
;;;;   - the translator's own refusals (translate.lisp), worded in OpenUI
;;;;     Lang's terms, at the statement that tried;
;;;;   - CHECK-LAYERS, over the compiled XForms document whatever wrote it:
;;;;     every owned instance and bind is there unchanged, no other bind
;;;;     touches a node outside the interface's own instance, no control or
;;;;     action reaches the model except through an owned bind, and no action
;;;;     writes a node the model may make readonly or calculates.
;;;; The second does not trust the first: a hand-written XForms interface
;;;; meets the same check.

(in-package #:cl-xml-vocabularies-xforms-openui)

(defparameter +ui-instance-id+ "ui"
  "The id of the interface's own instance: its $variables, its form fields,
   the nodes its conditions show and hide. Everything an interface may bind
   or write that is not the model's lives here.")

(defparameter +openui-namespace+ "urn:cl-xml-vocabularies:openui"
  "The namespace of this layer's own attributes in an XForms document (prefix
   oui): on an owned model's instance, oui:filled-by=\"host\" declares that a
   host's submission may replace its data; on a submission, oui:every=\"N\"
   asks the host to repeat it every N seconds (a Query's refresh). Foreign
   attributes, which XForms 1.1 allows and its processors ignore.")

(define-condition layer-refused (error)
  ((code :initarg :code :reader layer-refused-code
         :documentation "One of :DROP-REQUIRED, :OVERRIDE-CONSTRAINT,
:OVERRIDE-CALCULATE, :REDECLARE-MODEL-NODE, :WRITE-READONLY,
:UNDECLARED-NODE, :OWNED-BIND-ALTERED, :OWNED-INSTANCE-ALTERED,
:BIND-ON-MODEL-NODE, :REF-OUTSIDE-BINDS.")
   (detail :initarg :detail :reader layer-refused-detail))
  (:report (lambda (c s) (format s "Refused (~(~a~)): ~a" (layer-refused-code c) (layer-refused-detail c)))))

(defun xp (expr node)
  "EXPR evaluated with NODE as its context: a list of items."
  (let ((r (cl-xml-vocabularies/eval:evaluate-xpath
            expr :environment (cl-xml-vocabularies/eval:make-environment :context-item node))))
    (if (listp r) r (list r))))

(defun xp1 (expr node) (first (xp expr node)))

(defun parse-text (text) (nav:parse-xml (coerce text '(simple-array character (*)))))

;;; ── The owned model ───────────────────────────────────────────────────

(defclass owned-bind ()
  ((id :initarg :id :reader owned-bind-id)
   (path :initarg :path :reader owned-bind-path
         :documentation "An XPath that selects the bind's nodes from anywhere
in the form: /ROOT/NODESET for the default instance, instance('ID')/NODESET
otherwise; a nested bind's nodeset appended to its parent's. The layer check
matches a submission's target by it; it is right only where the context is a
node of the default instance, so nothing reads the bind's value by it.")
   (ref :initarg :ref :reader owned-bind-ref
        :documentation "An XPath that selects the bind's nodes whatever the
context: instance('ID')/NODESET, or instance()/NODESET for a default instance
with no id (XForms 1.1 section 7.10.1: \"If the argument is omitted or is equal
to the empty string, then the root element node ... is returned for the default
instance\"). A leading / selects the root of the context node's own instance, so
an expression evaluated on another instance's node — a Query's argument, a
condition on the interface's instance, a row of host data — reads the model's
data by this.")
   (mips :initarg :mips :reader owned-bind-mips
         :documentation "A plist of the bind's attributes as written:
:NODESET :TYPE :REQUIRED :CONSTRAINT :CALCULATE :READONLY :RELEVANT.")
   (initial :initarg :initial :reader owned-bind-initial
            :documentation "The first selected node's initial string value."))
  (:documentation "One bind of the owned model, as the interface may refer to it."))

(defclass owned-model ()
  ((text :initarg :text :reader owned-model-text
         :documentation "The xf:model element's source text, as written.")
   (document :initarg :document :reader owned-model-document)
   (binds :initarg :binds :reader owned-model-binds)
   (namespaces :initarg :namespaces :reader owned-model-namespaces
               :documentation "The namespace declarations on the model element,
as (PREFIX . URI), the default's PREFIX \"\".")
   (default-instance-p :initarg :default-instance-p :reader owned-model-default-instance-p)
   (instances :initarg :instances :initform '() :reader owned-model-instances
              :documentation "Each instance of the model, in order, as (ID . HOST-FILLED-P):
ID \"\" for one with no id; HOST-FILLED-P when the instance carries
oui:filled-by=\"host\" (+OPENUI-NAMESPACE+), the model's declaration that a
host's submission (an interface's Query) may replace its data."))
  (:documentation "The business logic: an xf:model, owned apart from any interface."))

(defparameter +empty-model-text+
  "<xf:model xmlns:xf=\"http://www.w3.org/2002/xforms\"></xf:model>"
  "The model of a program over no owned model: nothing owned.")

(defun model-namespaces (text)
  (let ((start (subseq text 0 (or (position #\> text) (length text))))
        (out '()))
    (cl-ppcre:do-register-groups (prefix uri) ("xmlns(?::([A-Za-z_][\\w.-]*))?\\s*=\\s*[\"']([^\"']*)[\"']" start)
      (push (cons (or prefix "") uri) out))
    (nreverse out)))

(defun mip-plist (bind)
  (loop for (key attr) in '((:nodeset "nodeset") (:type "type") (:required "required")
                            (:constraint "constraint") (:calculate "calculate")
                            (:readonly "readonly") (:relevant "relevant"))
        for v = (xp1 (format nil "string(@~a)" attr) bind)
        when (and v (plusp (length v))) append (list key v)))

(defun load-owned-model (source)
  "SOURCE (a pathname or the text of an xf:model element) as an OWNED-MODEL."
  (let* ((text (string-trim '(#\Space #\Newline #\Tab #\Return)
                            (cl-ppcre:regex-replace "^\\s*<\\?xml[^>]*\\?>"
                                                    (if (pathnamep source) (uiop:read-file-string source) source)
                                                    "")))
         (doc (parse-text text))
         (model (xp1 "/*:model" doc))
         (instances (xp "*:instance" model))
         (first-instance (first instances))
         (binds '()))
    (unless model (error "An owned model is an xf:model element; ~a is not." source))
    (labels ((root-path (instance)
               (let ((id (xp1 "string(@id)" instance))
                     (root (xp1 "string(name(*[1]))" instance)))
                 (if (or (eq instance first-instance) (string= id ""))
                     (format nil "/~a" root)
                     (format nil "instance('~a')" id))))
             (root-ref (instance)
               ;; whatever the context: the default instance by instance()
               (let ((id (xp1 "string(@id)" instance)))
                 (if (string= id "") "instance()" (format nil "instance('~a')" id))))
             (walk (bind parent-path parent-ref)
               (let* ((mips (mip-plist bind))
                      (nodeset (getf mips :nodeset))
                      (path (if nodeset (format nil "~a/~a" parent-path nodeset) parent-path))
                      (ref (if nodeset (format nil "~a/~a" parent-ref nodeset) parent-ref))
                      (id (xp1 "string(@id)" bind)))
                 (when (plusp (length id))
                   (push (make-instance 'owned-bind :id id :path path :ref ref :mips mips
                                                    :initial (let ((inst first-instance))
                                                               ;; read namespace-blind: the model's prefixes
                                                               ;; are not in this XPath's static context
                                                               (and inst (ignore-errors
                                                                          (xp1 (format nil "string(*[1]/~a)"
                                                                                       (cl-ppcre:regex-replace-all
                                                                                        "[A-Za-z_][\\w.-]*:(?=[A-Za-z_*])"
                                                                                        (or nodeset ".") "*:"))
                                                                               inst)))))
                         binds))
                 (dolist (child (xp "*:bind" bind)) (walk child path ref)))))
      (dolist (b (xp "*:bind" model))
        (walk b (if first-instance (root-path first-instance) "")
              (if first-instance (root-ref first-instance) ""))))
    (make-instance 'owned-model :text text :document doc :binds (nreverse binds)
                                :namespaces (model-namespaces text)
                                :instances (loop for inst in instances
                                                 collect (cons (xp1 "string(@id)" inst)
                                                               (equal (xp1 (format nil "string(@*[local-name() = 'filled-by' and namespace-uri() = '~a'])"
                                                                                   +openui-namespace+)
                                                                           inst)
                                                                      "host")))
                                :default-instance-p (and first-instance t))))

(defun empty-owned-model () (load-owned-model +empty-model-text+))

(defun owned-bind (model id)
  (find id (owned-model-binds model) :key #'owned-bind-id :test #'string=))

(defun mip-set-p (value)
  "A MIP attribute that is written and not literally false()."
  (and value (not (member (remove #\Space value) '("false()" "0" "false") :test #'string=))))

(defun bind-may-be-readonly-p (bind)
  "The model may make the bind's node readonly: a readonly that is not
   literally false, or a calculate with no readonly (XForms 1.1 §6.1.2: a
   calculated node is readonly unless the bind says otherwise)."
  (let ((m (owned-bind-mips bind)))
    (or (mip-set-p (getf m :readonly))
        (and (getf m :calculate) (not (getf m :readonly))))))

(defun bind-may-be-required-p (bind) (mip-set-p (getf (owned-bind-mips bind) :required)))
(defun bind-calculated-p (bind) (and (getf (owned-bind-mips bind) :calculate) t))

(defun bind-value-type (bind)
  "How OpenUI Lang's operators should read the node: :NUMBER, :BOOL-NODE or :STRING."
  (let ((type (getf (owned-bind-mips bind) :type)))
    (cond ((null type) (if (bind-calculated-p bind) :number :string))
          ((cl-ppcre:scan "(?:integer|decimal|double|float|long|int|short)$" type) :number)
          ((cl-ppcre:scan "boolean$" type) :bool-node)
          (t :string))))

;;; ── The check over a compiled document ────────────────────────────────

(defun node-signature (node)
  "NODE's subtree as a string: every element's name, attributes and text, in order."
  (or (xp1 "string-join(for $n in descendant-or-self::node() return
             if ($n instance of element()) then concat('<', name($n),
               string-join(for $a in sort($n/@*, (), function($x) { name($x) }) return concat(' ', name($a), '=', string($a)), ''), '>')
             else if ($n instance of text()) then normalize-space($n) else '', '')" node)
      ""))

(defun refuse (code fmt &rest args)
  (error 'layer-refused :code code :detail (apply #'format nil fmt args)))

(defun ui-path-p (path)
  (let ((p (string-left-trim " (" (or path ""))))
    (eql 0 (search (format nil "instance('~a')" +ui-instance-id+) p))))

;;; What an expression reaches. A layer is a set of instances: the INTERFACE's
;;; (every instance the owned model does not have: its UI state, a Query's
;;; result, a literal table's rows), the HOST-filled ones the model declares
;;; (an interface may read them by path), and the OWNED rest (reached only
;;; through the model's binds). An expression is read by the engine's own
;;; XPath parser, and what it reaches is classified from its tree.

(defparameter +step-heads+
  '(:child :descendant :descendant-or-self :parent :ancestor :ancestor-or-self :self
    :attribute :following :following-sibling :preceding :preceding-sibling :namespace :root)
  "The heads of a step in the parser's tree: a path that begins with one
   starts from the context.")

(defun expression-reach (expr)
  "What EXPR reaches: (values IDS CONTEXT-P UNKNOWN-P) — the instance ids its
   instance() calls name, whether it starts a path from its context (or the
   context's root), and whether it reaches what cannot be told (it does not
   parse; an instance() whose argument is not a literal)."
  (let ((ast (ignore-errors (cl-xml-vocabularies/parser:parse-xpath expr)))
        (ids '()) (context nil) (unknown nil))
    (labels ((walk (x top)
               (when (consp x)
                 (let ((head (first x)))
                   (cond ((and (eq head :call) (equal (second x) "instance"))
                          (let ((arg (third x)))
                            (if (and (consp arg) (eq (first arg) :literal) (stringp (second arg)))
                                (pushnew (second arg) ids :test #'string=)
                                (setf unknown t))))
                         ((eq head :inline-fn) (mapc (lambda (y) (walk y nil)) (cddr x)))
                         ((eq head :path)
                          (let ((first-step (second x)))
                            (if (and (consp first-step) (member (first first-step) +step-heads+))
                                (progn (when top (setf context t))
                                       (mapc (lambda (y) (walk y nil)) (cdr first-step)))
                                (walk first-step top))
                            ;; later steps' predicates are about the steps' own nodes
                            (dolist (step (cddr x))
                              (mapc (lambda (y) (walk y nil)) (if (consp step) (cdr step) '())))))
                         ((member head +step-heads+)
                          (when top (setf context t))
                          (mapc (lambda (y) (walk y nil)) (cdr x)))
                         (t (mapc (lambda (y) (walk y top)) (cdr x))))))))
      (if ast (walk ast t) (setf unknown t)))
    (values ids context unknown)))

(defun instance-layer (model id)
  ":OWNED, :HOST (an owned instance the model declares host-filled) or
   :INTERFACE for the instance ID of a document over MODEL."
  (let ((owned (assoc id (owned-model-instances model) :test #'string=)))
    (cond ((null owned) :interface) ((cdr owned) :host) (t :owned))))

(defun worse-layer (a b)
  (let ((order '(:interface :host :owned)))
    (if (> (position a order) (position b order)) a b)))

(defun expression-layer (model expr context-layer)
  "The worst layer EXPR reaches, its context being in CONTEXT-LAYER."
  (multiple-value-bind (ids context unknown) (expression-reach expr)
    (let ((layer :interface))
      (when unknown (setf layer :owned))
      (when context (setf layer (worse-layer layer context-layer)))
      (dolist (id ids layer) (setf layer (worse-layer layer (instance-layer model id)))))))

(defun element-context-layer (model element top-layer)
  "The layer of ELEMENT's in-scope context: that of the nearest ancestor in
   the body that binds (ref, nodeset or bind), TOP-LAYER at the body."
  (let ((parent (xp1 "ancestor::*[@ref or @nodeset or @bind][ancestor::*:body][1]" element)))
    (if (null parent)
        top-layer
        (let ((bind (xp1 "string(@bind)" parent)))
          (if (plusp (length bind))
              (if (owned-bind model bind) :owned :interface)
              (expression-layer model (let ((r (xp1 "string(@ref)" parent)))
                                        (if (plusp (length r)) r (xp1 "string(@nodeset)" parent)))
                                (element-context-layer model parent top-layer)))))))

(defparameter +writing-elements+
  '("input" "secret" "textarea" "select" "select1" "range" "upload" "setvalue" "insert" "delete")
  "The body elements whose binding a user's act or the action writes.")

(defun check-layers (model document)
  "Refuse (LAYER-REFUSED) DOCUMENT, a compiled interface over MODEL, if it
   weakens MODEL; else answer T. Checked: each owned instance and bind is
   present and unchanged; every other bind selects only the interface's own
   instances; every control's or action's binding is an owned bind, or reaches
   only the interface's instances — or, for one that only reads (an output, a
   repeat, a group), an instance the model declares host-filled; every action
   that writes names an owned bind the model never makes readonly or
   calculates, or the interface's own nodes; every submission the interface
   adds replaces only an interface instance or a host-filled one
   (:FILL-UNDECLARED-INSTANCE), or the text of an interface node or of an owned
   bind's node the model never makes readonly or calculates."
  (let* ((owned (owned-model-document model))
         (doc-model (xp1 "/*:html/*:head/*:model" document))
         (owned-ids (mapcar #'owned-bind-id (owned-model-binds model)))
         (owned-submissions (xp "/*:model//*:submission/string(@id)" owned))
         ;; the body's context, and a model-level expression's: the default
         ;; instance, the model's first when it has one
         (top-layer (if (owned-model-default-instance-p model) :owned :interface)))
    (unless doc-model (refuse :owned-instance-altered "the document has no model"))
    ;; the owned instances, unchanged and in order, first
    (loop for inst in (xp "/*:model/*:instance" owned)
          for k from 1
          for there = (xp1 (format nil "*:instance[~d]" k) doc-model)
          unless (and there (string= (node-signature inst) (node-signature there)))
            do (refuse :owned-instance-altered "owned instance ~d is missing or changed" k))
    ;; the owned binds, unchanged
    (dolist (b (xp "/*:model//*:bind" owned))
      (let* ((id (xp1 "string(@id)" b))
             (there (and (plusp (length id)) (xp1 (format nil "//*:bind[@id = '~a']" id) doc-model))))
        (unless (and there (equal (mip-plist b) (mip-plist there))
                     (= (length (xp "*:bind" b)) (length (xp "*:bind" there))))
          (refuse :owned-bind-altered "the owned bind ~a is missing or changed" (if (plusp (length id)) id "(no id)")))))
    ;; every other bind: top level, on the interface's own instances only
    (dolist (b (xp "//*:bind" doc-model))
      (let ((id (xp1 "string(@id)" b)))
        (unless (member id owned-ids :test #'string=)
          (unless (and (xp1 "parent::*:model" b)
                       (eq :interface (expression-layer model (xp1 "string(@nodeset)" b) top-layer)))
            (refuse :bind-on-model-node "a bind (~a) selects ~a, outside the interface's instances"
                    (if (plusp (length id)) id "no id") (xp1 "string(@nodeset)" b))))))
    ;; the submissions the interface adds: what each one's response replaces
    (dolist (s (xp "*:submission" doc-model))
      (let ((id (xp1 "string(@id)" s))
            (replace (let ((r (xp1 "string(@replace)" s))) (if (plusp (length r)) r "all"))))
        (unless (member id owned-submissions :test #'string=)
          (cond
            ((string= replace "instance")
             (let* ((named (xp1 "string(@instance)" s))
                    (ref (xp1 "string(@ref)" s))
                    (layer (cond ((plusp (length named)) (instance-layer model named))
                                 ((plusp (length ref)) (expression-layer model ref top-layer))
                                 (t top-layer))))
               (when (eq layer :owned)
                 (refuse :fill-undeclared-instance
                         "the submission ~a replaces the model's instance ~a, which the model does not declare host-filled"
                         id (if (plusp (length named)) named "(the default)")))))
            ((string= replace "text")
             (let* ((target (let ((tr (xp1 "string(@targetref)" s)))
                              (if (plusp (length tr)) tr (xp1 "string(@ref)" s))))
                    (ob (find target (owned-model-binds model) :key #'owned-bind-path :test #'string=)))
               (cond (ob (when (bind-may-be-readonly-p ob)
                           (refuse :write-readonly "the submission ~a writes its response into ~a, which the model ~a"
                                   id (owned-bind-id ob)
                                   (if (bind-calculated-p ob) "calculates" "may make readonly"))))
                     ((not (eq :interface (expression-layer model (if (plusp (length target)) target "/") top-layer)))
                      (refuse :ref-outside-binds "the submission ~a writes ~a: the model is reached only through its binds"
                              id target)))))))))
    ;; controls and actions in the body
    (dolist (e (xp "/*:html/*:body//*[@ref or @bind or @nodeset]" document))
      (let ((bind (xp1 "string(@bind)" e))
            (path (let ((r (xp1 "string(@ref)" e))) (if (plusp (length r)) r (xp1 "string(@nodeset)" e))))
            (name (xp1 "local-name(.)" e)))
        (cond ((plusp (length bind))
               (let ((ob (owned-bind model bind)))
                 (cond ((and (null ob) (null (xp (format nil "//*:bind[@id = '~a']" bind) doc-model)))
                        (refuse :undeclared-node "~a binds to ~a, which no bind declares" name bind))
                       ((and ob (member name '("setvalue" "insert" "delete") :test #'string=)
                             (bind-may-be-readonly-p ob))
                        (refuse :write-readonly "~a writes ~a, which the model may make readonly or calculates"
                                name bind)))))
              (t
               (let ((layer (expression-layer model path (element-context-layer model e top-layer))))
                 (unless (or (eq layer :interface)
                             (and (eq layer :host) (not (member name +writing-elements+ :test #'string=))))
                   (refuse :ref-outside-binds "~a refers to ~a: the model is reached only through its binds"
                           name path)))))))
    t))

(defun compile-over-model (model document &optional (host-document document))
  "DOCUMENT checked against MODEL (CHECK-LAYERS), and HOST-DOCUMENT — the same
   form lowered for this processor's host (HOST-TEXT: its sends made events a
   host performs, the FormModel doing no submission), by default DOCUMENT
   itself — compiled (COMPILE-FORM) and run (MAKE-FORM-MODEL): the FormModel,
   or a LAYER-REFUSED."
  (check-layers model document)
  (let ((ir (xf:compile-form host-document)))
    (xf:make-form-model host-document :ir ir)))
