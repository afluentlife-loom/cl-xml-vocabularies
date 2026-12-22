;;;; xforms/openui/host.lisp — a host that performs submissions for the
;;;; in-process FormModel, which does not (it refuses send as unsupported:
;;;; "the form is not wrong, the processor is short").
;;;;
;;;; The translator's document is portable XForms 1.1: a Query is an
;;;; instance, a submission (replace="instance") and a send when the form is
;;;; ready; @Run is a send. A processor that submits runs it as it is. For
;;;; this one the document is LOWERED (HOST-TEXT), and a host outside the
;;;; engine performs what the lowering leaves it, through the FormModel's
;;;; public surface only:
;;;;   - each send becomes an action that copies the data the submission
;;;;     sends into an outbox instance (at the send, as XForms serializes it)
;;;;     and dispatches openui-send-ID, which the FormModel's event log
;;;;     records (FORM-MODEL-EVENT-LOG);
;;;;   - the host (PUMP) reads the log, calls its HANDLER with the
;;;;     submission's resource and the copy the send made, writes the
;;;;     response's text into a node of the interface's instance
;;;;     (FORM-MODEL-INPUT), and dispatches openui-fill-ID
;;;;     (FORM-MODEL-DISPATCH), whose handler, added by the lowering, replaces
;;;;     the target instance's content with the response parsed (XPath 3.1's
;;;;     parse-xml: a delete and an insert), or the target node's text.
;;;; The submission is asynchronous, XForms 1.1's default mode (section 11.1):
;;;; the actions after a send run before its response arrives.
;;;;
;;;; A HANDLER is a function of (RESOURCE ARGS &key METHOD) answering the
;;;; response as XML text, or NIL (no response: nothing is replaced). ARGS
;;;; are the submitted record's fields, ((NAME . TEXT) ...). LOCAL-HANDLER
;;;; makes one from Lisp functions and a directory of files: no network.

(in-package #:cl-xml-vocabularies-xforms-openui)

(defparameter +inbox+ "openui-inbox"
  "The node of the interface's instance a host writes a response into.")

(defparameter +outbox+ "openui-outbox"
  "The interface's instance a lowered send copies the data it sends into, in
   the order sent, for the host to read.")

(defparameter +send-event-prefix+ "openui-send-"
  "A lowered send's event: this prefix and the submission's id.")

;;; ── The lowering ──────────────────────────────────────────────────────

(defun attribute-value (attrs name)
  (multiple-value-bind (m groups) (cl-ppcre:scan-to-strings (format nil "(?:^|\\s)~a=\"([^\"]*)\"" name) attrs)
    (and m (aref groups 0))))

(defun add-host-instances (text)
  "TEXT with the host's inbox put in the interface's instance and its outbox
   instance after it. The interface's instance is found by IDENTITY, the
   instance element whose id is +UI-INSTANCE-ID+ (whatever its prefix, its
   other attributes and their quotes), and its root by STRUCTURE, that
   instance's element child, whatever the root is called and declares, empty
   or not: a document the translator wrote has <ui xmlns=\"\">, one the pager
   re-serialized <ui> or <ui/>, and each is lowered alike. NIL when TEXT has
   no such instance."
  (multiple-value-bind (start end starts ends)
      (cl-ppcre:scan (format nil "<((?:[\\w.-]+:)?)instance(?=\\s)(?=[^>]*\\sid\\s*=\\s*[\"']~a[\"'])[^>]*>\\s*<([\\w.:-]+)((?:\\s+[^\\s=/>]+\\s*=\\s*(?:\"[^\"]*\"|'[^']*'))*)\\s*(/?)>"
                             (cl-ppcre:quote-meta-chars +ui-instance-id+))
                     text)
    (declare (ignore start))
    (when end
      (let* ((group (lambda (i) (subseq text (aref starts i) (aref ends i))))
             (prefix (funcall group 0))
             (root (funcall group 1))
             ;; in no namespace, as the host reads it: undeclared only where
             ;; the root does not declare a default namespace of its own
             (inbox (format nil "<~a~:[~; xmlns=\"\"~]/>" +inbox+
                            (cl-ppcre:scan "\\sxmlns\\s*=\\s*(?:\"[^\"]+\"|'[^']+')" (funcall group 2))))
             (with-inbox (if (string= (funcall group 3) "/")
                             ;; an empty root, <ui/>: opened, the inbox in it
                             (concatenate 'string (subseq text 0 (aref starts 3))
                                          (format nil ">~a</~a>" inbox root) (subseq text end))
                             (concatenate 'string (subseq text 0 end) inbox (subseq text end))))
             (close (cl-ppcre:scan (format nil "</~ainstance\\s*>" (cl-ppcre:quote-meta-chars prefix))
                                   with-inbox :start end))
             (close-end (and close (position #\> with-inbox :start close))))
        (unless close-end
          (error "The interface's instance (id ~a) is not closed." +ui-instance-id+))
        (concatenate 'string (subseq with-inbox 0 (1+ close-end))
                     (format nil "<~ainstance id=\"~a\"><outbox xmlns=\"\"/></~ainstance>" prefix +outbox+ prefix)
                     (subseq with-inbox (1+ close-end)))))))

(defun host-text (text)
  "TEXT, a document the translator wrote, lowered for the in-process
   FormModel's host. Each xf:send becomes an action that copies the data the
   submission sends into the outbox (an instance of the interface's own) — at
   the send, as XForms 1.1 serializes a submission's data when it is
   submitted (section 11.2), not when the host gets to it — and dispatches
   openui-send-ID, which the host sees in the event log. Each submission gets
   a handler of openui-fill-ID putting the response the host wrote into the
   interface's inbox where the submission's replace says; the model a handler
   of openui-outbox-clear; the interface's instance the inbox, wherever and
   however its root is spelled (ADD-HOST-INSTANCES: a paged form's too)."
  (let* ((refs (let ((out '()))
                 (cl-ppcre:do-register-groups (attrs) ("<xf:submission((?:\\s+[\\w:.-]+=\"[^\"]*\")*)\\s*/>" text)
                   (push (cons (attribute-value attrs "id") (attribute-value attrs "ref")) out))
                 out))
         (outbox (format nil "instance('~a')" +outbox+))
         (sends (cl-ppcre:regex-replace-all
                 "<xf:send((?:\\s+[\\w:.-]+=\"[^\"]*\")*)\\s*/>" text
                 (lambda (match attrs)
                   (declare (ignore match))
                   (let* ((sid (attribute-value attrs "submission"))
                          (ref (cdr (assoc sid refs :test #'equal)))
                          (rest (cl-ppcre:regex-replace "\\s+submission=\"[^\"]*\"" attrs "")))
                     (format nil "<xf:action~a><xf:insert context=\"~a\" nodeset=\"*\" position=\"after\" origin=\"~a\"/><xf:dispatch name=\"~a~a\" targetid=\"~a\"/></xf:action>"
                             ;; the origin is evaluated in the insert's context,
                             ;; the outbox (XForms 1.1 section 10.3), where a
                             ;; leading / is the outbox's root: the model's data
                             ;; is reached by instance() instead
                             rest outbox (cond ((member ref '(nil "" "/") :test #'equal) "instance()")
                                               ((eql 0 (position #\/ ref)) (format nil "instance()/..~a" ref))
                                               (t ref))
                             +send-event-prefix+ sid +ui-instance-id+)))
                 :simple-calls t))
         (fills (cl-ppcre:regex-replace-all
                 "<xf:submission((?:\\s+[\\w:.-]+=\"[^\"]*\")*)\\s*/>" sends
                 (lambda (match attrs)
                   (let ((sid (attribute-value attrs "id"))
                         (replace (attribute-value attrs "replace"))
                         (inbox (format nil "instance('~a')/~a" +ui-instance-id+ +inbox+)))
                     (format nil "~a~@[<xf:action ev:event=\"openui-fill-~a\">~a</xf:action>~]" match
                             (and sid (member replace '("instance" "text") :test #'equal) sid)
                             (if (equal replace "instance")
                                 (let ((target (format nil "instance('~a')" (attribute-value attrs "instance"))))
                                   (format nil "<xf:delete nodeset=\"~a/*\"/><xf:insert context=\"~a\" origin=\"parse-xml(~a)/*/*\"/>"
                                           target target inbox))
                                 (format nil "<xf:setvalue ref=\"~a\" value=\"~a\"/>"
                                         (attribute-value attrs "targetref") inbox)))))
                 :simple-calls t))
         ;; the inbox and the outbox, beside the interface's instance found by
         ;; its id, whatever an emitter made of its root (ADD-HOST-INSTANCES);
         ;; a form that submits and has none is refused, never lowered
         ;; without an inbox (every response would be dropped)
         (with-outbox (or (add-host-instances fills)
                          (if (or (search "openui-fill-" fills) (search +send-event-prefix+ fills))
                              (error "The form submits, but has no interface instance (id ~a) for the host's inbox."
                                     +ui-instance-id+)
                              fills)))
         (end (search "</xf:model>" with-outbox :from-end t)))
    (concatenate 'string (subseq with-outbox 0 end)
                 (format nil "<xf:action ev:event=\"openui-outbox-clear\"><xf:delete nodeset=\"~a/*\"/></xf:action>" outbox)
                 (subseq with-outbox end))))

;;; ── The host ──────────────────────────────────────────────────────────

(defclass submission-host ()
  ((form-model :initarg :form-model :reader host-form-model)
   (document :initarg :document :reader host-document
             :documentation "The document whose submissions are performed (portable or lowered).")
   (handler :initarg :handler :reader host-handler)
   (seen :initform 0 :accessor host-seen
         :documentation "How much of the event log has been read.")
   (performed :initform '() :accessor host-performed
              :documentation "(SUBMISSION RESOURCE ARGS ANSWERED-P), newest first."))
  (:documentation "Performs the submissions a lowered form's FormModel asks for."))

(defun make-submission-host (form-model document handler)
  (make-instance 'submission-host :form-model form-model :document document :handler handler))

(defun record-fields (node)
  "The fields of the record NODE, ((NAME . TEXT) ...)."
  (and node
       (loop for field in (xp "*" node)
             collect (cons (xp1 "local-name(.)" field) (xp1 "string(.)" field)))))

(defun perform-submission (host sid args)
  "The submission SID performed with ARGS (the fields its send copied): its
   handler called, the response put where the submission's replace says. T
   when a response came."
  (let* ((fm (host-form-model host))
         (s (xp1 (format nil "//*:submission[@id = '~a']" sid) (host-document host))))
    (when s
      (let* ((resource (xp1 "string(@resource)" s))
             (response (funcall (host-handler host) resource args
                                :method (let ((m (xp1 "string(@method)" s))) (if (plusp (length m)) m "post")))))
        (push (list sid resource args (and response t)) (host-performed host))
        (when (and response (member (xp1 "string(@replace)" s) '("instance" "text") :test #'string=))
          (let ((inbox (first (xf:form-model-eval fm (format nil "instance('~a')/~a" +ui-instance-id+ +inbox+)))))
            (xf:form-model-input fm inbox response)
            (xf:form-model-dispatch fm (format nil "openui-fill-~a" sid) nil)))
        (and response t)))))

(defun pump (host)
  "Perform every submission the form has sent since the last pump, in the
   order sent (the sends of an action, then those its responses cause), each
   with the data its send copied into the outbox; then empty the outbox. The
   list of submission ids performed."
  (let ((done '()) (fm (host-form-model host)))
    (loop
      (let* ((log (xf:form-model-event-log fm))
             (new (nthcdr (host-seen host) log))
             (sent (loop for (name) in new
                         when (eql 0 (search +send-event-prefix+ name))
                           collect (subseq name (length +send-event-prefix+))))
             (copies (xf:form-model-eval fm (format nil "instance('~a')/*" +outbox+))))
        (setf (host-seen host) (length log))
        (when (null sent) (return (nreverse done)))
        (unless (= (length sent) (length copies))
          (error "The outbox holds ~d copies for ~d sends." (length copies) (length sent)))
        (let ((args (mapcar #'record-fields copies)))
          (xf:form-model-dispatch fm "openui-outbox-clear" nil)
          (setf (host-seen host) (length (xf:form-model-event-log fm)))
          (loop for sid in sent for a in args
                do (perform-submission host sid a) (push sid done)))))))

(defun refresh-due (host &key (only nil only-p))
  "Every submission marked oui:every (a Query's refresh) performed, as the
   host's clock would: the ids performed. Called by the host on its clock;
   such a submission sends what its ref selects now. ONLY, a submission's id
   or a list of ids, narrows it to those, so a host with one clock per Query
   refreshes that Query alone: (REFRESH-DUE HOST :ONLY \"submit-prices\"). An
   id not marked oui:every is not performed."
  (let* ((fm (host-form-model host))
         (wanted (if (listp only) only (list only)))
         (subs (remove-if-not (lambda (s) (or (not only-p) (member (xp1 "string(@id)" s) wanted :test #'equal)))
                              (xp (format nil "//*:submission[@*[local-name() = 'every' and namespace-uri() = '~a']]"
                                          +openui-namespace+)
                                  (host-document host)))))
    (dolist (s subs)
      (let ((ref (xp1 "string(@ref)" s)))
        (perform-submission host (xp1 "string(@id)" s)
                            (record-fields (first (xf:form-model-eval fm (if (member ref '("" "/") :test #'string=) "/*" ref)))))))
    (pump host)
    (mapcar (lambda (s) (xp1 "string(@id)" s)) subs)))

;;; ── A local handler: Lisp functions and files, no network ─────────────

(defun response-xml (root value)
  "VALUE as the XML text of a response whose root is ROOT: an alist
   ((FIELD . VALUE) ...) a record, (:ITEMS V ...) an array (item children),
   anything else its text."
  (labels ((emit (name v)
             (cond ((and (consp v) (eq (first v) :items))
                    (format nil "<~a>~{~a~}</~a>" name (mapcar (lambda (x) (emit "item" x)) (rest v)) name))
                   ((and (consp v) (consp (first v)))
                    (format nil "<~a>~{~a~}</~a>" name (mapcar (lambda (p) (emit (car p) (cdr p))) v) name))
                   (t (format nil "<~a>~a</~a>" name (esc (if (null v) "" v)) name)))))
    (emit root value)))

(defun local-handler (&key tools directory)
  "A HANDLER over TOOLS, an alist (NAME . FUNCTION), FUNCTION of the
   submitted ARGS answering the response's XML text; and DIRECTORY, where a
   tool not in TOOLS is answered by the file NAME.xml, and a file: resource
   by its file. No network: any other resource is unanswered (NIL)."
  (lambda (resource args &key method)
    (declare (ignore method))
    (cond ((eql 0 (search "openui-tool:" resource))
           (let* ((name (subseq resource 12))
                  (fn (cdr (assoc name tools :test #'string=))))
             (cond (fn (funcall fn args))
                   (directory (let ((p (merge-pathnames (make-pathname :name name :type "xml") directory)))
                                (and (probe-file p) (uiop:read-file-string p)))))))
          ((eql 0 (search "file:" resource))
           (let ((p (merge-pathnames (subseq resource 5) (or directory *default-pathname-defaults*))))
             (and (probe-file p) (uiop:read-file-string p))))
          (t nil))))
