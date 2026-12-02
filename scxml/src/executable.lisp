;;;; scxml/src/executable.lisp — the facade's executable content, data,
;;;; external communications and session hooks.
;;;;
;;;; EXECUTABLE CONTENT (SCXML 1.0 §4): each block of a chart is compiled by
;;;; the reader into a function of a session; its elements run in order, and
;;;; the first that fails places error.execution on the internal queue and
;;;; ends the block (SCXML 1.0 §4.9). A condition that cannot be evaluated is
;;;; false and raises error.execution (SCXML 1.0 §5.9.1). Every expression,
;;;; location and value goes through the session's data model protocol, so
;;;; the content is the same for every policy.
;;;;
;;;; EXTERNAL COMMUNICATIONS (SCXML 1.0 §6): <send> through the SCXML Event
;;;; I/O Processor (SCXML 1.0 Appendix C.1) to the session itself (no
;;;; target), #_internal, #_parent, #_scxml_SESSIONID or #_INVOKEID, at once
;;;; or after a delay on the host's clock; <cancel>; <invoke> of SCXML
;;;; sessions by src, srcexpr or <content>, with param and namelist,
;;;; autoforward and <finalize>, cancelled when its state is exited.
;;;;
;;;; SCXML-SESSION specializes the core's hooks: the system variables and
;;;; the data (SCXML 1.0 §5.2, §5.3, §5.10), late binding, the invocations,
;;;; done data (SCXML 1.0 §5.5), the done.invoke event to an invoking
;;;; session.

(in-package #:cl-xml-vocabularies-scxml)

(defparameter +scxml-event-processor+ "http://www.w3.org/TR/scxml/#SCXMLEventProcessor"
  "The SCXML Event I/O Processor's type URI (SCXML 1.0 Appendix C.1).")

(defparameter +scxml-processor-names+
  (list +scxml-event-processor+ "scxml" "http://www.w3.org/TR/scxml/")
  "The <send type> values that name the SCXML Event I/O Processor.")

(defparameter +ioprocessor-names+
  (list +scxml-event-processor+ "scxml" "http://www.w3.org/TR/scxml/#SCXMLProcessor")
  "The names _ioprocessors lists the processor under: its type URI, its short
   name, and the name the IRP suite's confXPath.xsl reads.")

(defparameter +scxml-invoke-types+
  '("http://www.w3.org/TR/scxml/" "http://www.w3.org/TR/scxml" "scxml" "http://www.w3.org/TR/scxml/#SCXMLEventProcessor")
  "The <invoke type> values that start an SCXML session (SCXML 1.0 §6.4.1).")

(define-condition scxml-execution-error (error)
  ((message :initarg :message :reader scxml-execution-error-message)
   (sendid :initarg :sendid :initform nil :reader scxml-execution-error-sendid))
  (:report (lambda (c s) (format s "~A" (scxml-execution-error-message c))))
  (:documentation "Executable content that failed: error.execution (SCXML 1.0 §5.10.1)."))

(defun execution-error (control &rest args)
  (error 'scxml-execution-error :message (apply #'format nil control args)))

(defclass scxml-session (session)
  ((invocations :initform '() :accessor session-invocations
                :documentation "(INVOKEID CHILD STATE NODE) for each invocation, in start order")
   (sent :initform '() :accessor session-sent-reversed
         :documentation "events sent with no target, for the host to read")
   (params :initarg :params :initform '() :reader session-params
           :documentation "((NAME . VALUE) …) from the invoking session (SCXML 1.0 §6.4)")
   (initialized :initform '() :accessor session-initialized
                :documentation "states whose data late binding has declared")
   (cancelled :initform nil :accessor session-cancelled-p))
  (:documentation "A session of an SCXML document."))

(defun session-sent (session)
  "The events SESSION sent with no target (SCXML 1.0 §6.2.4), in order."
  (reverse (session-sent-reversed session)))

(defun dm (session) (session-datamodel session))

;;; ---- blocks and conditions --------------------------------------------------

(defun run-block (session actions)
  "ACTIONS in order; the first failure raises error.execution and ends the
   block (SCXML 1.0 §4.9)."
  (handler-case (dolist (action actions) (funcall action session))
    (scxml-execution-error (e)
      (raise-error-event session "error.execution" (scxml-execution-error-message e)
                         :sendid (scxml-execution-error-sendid e)))
    (datamodel-error (e)
      (raise-error-event session "error.execution" (datamodel-error-message e)))))

(defun compile-block (nodes)
  "NODES, executable content, as a function of a session, or NIL when there
   is none. An element outside the SCXML namespace is not executable
   content here and is passed over."
  (let ((actions (loop for n in nodes
                       when (scxml-element-p n) collect (compile-action n))))
    (when actions
      (lambda (session) (run-block session actions)))))

(defun compile-condition (text)
  "The condition TEXT as a function of a session: the data model's boolean;
   false, with error.execution raised, when it cannot be evaluated (SCXML
   1.0 §5.9.1)."
  (lambda (session)
    (handler-case (dm-condition (dm session) text)
      (datamodel-error (e)
        (raise-error-event session "error.execution" (datamodel-error-message e))
        nil))))

(defun compile-actions (nodes)
  (loop for n in nodes when (scxml-element-p n) collect (compile-action n)))

(defun compile-action (node)
  "One element of executable content (SCXML 1.0 §4) as a function of a session."
  (let ((name (nav:local-name node)))
    (cond ((string= name "raise") (compile-raise node))
          ((string= name "log") (compile-log node))
          ((string= name "assign") (compile-assign node))
          ((string= name "if") (compile-if node))
          ((string= name "foreach") (compile-foreach node))
          ((string= name "send") (lambda (session) (execute-send session node)))
          ((string= name "cancel") (lambda (session) (execute-cancel session node)))
          ((string= name "script")
           (lambda (session)
             (declare (ignore session))
             (execution-error "<script> has no language in the ~a data model" "XPath or null")))
          (t (lambda (session)
               (declare (ignore session))
               (execution-error "<~a> is not executable content (SCXML 1.0 §4)" name))))))

(defun compile-raise (node)
  "<raise event> (SCXML 1.0 §4.2): an internal event."
  (let ((name (attribute node "event")))
    (lambda (session) (enqueue-internal session (make-event name :type "internal")))))

(defun compile-log (node)
  "<log label expr> (SCXML 1.0 §4.7)."
  (let ((label (attribute node "label")) (expr (attribute node "expr")))
    (lambda (session)
      (session-record-log session label (and expr (dm-string (dm session) (dm-evaluate (dm session) expr)))))))

(defun compile-assign (node)
  "<assign location expr> or with inline content (SCXML 1.0 §5.4)."
  (let ((location (attribute node "location")) (expr (attribute node "expr"))
        (type (or (attribute node "type") "replacechildren")) (attr (attribute node "attr"))
        (inline (content-nodes node)))
    (lambda (session)
      (let ((d (dm session)))
        (dm-assign d location (if expr (dm-evaluate d expr) (dm-inline-value d inline))
                   :type type :attr attr)))))

(defun compile-if (node)
  "<if cond> with <elseif cond> and <else> (SCXML 1.0 §4.3 to §4.5): the
   first branch whose condition holds."
  (let ((branches '()) (current (list (attribute node "cond"))))
    (dolist (c (nav:child-nodes node))
      (cond ((scxml-element-p c "elseif")
             (push (reverse current) branches) (setf current (list (attribute c "cond"))))
            ((scxml-element-p c "else")
             (push (reverse current) branches) (setf current (list nil)))
            ((scxml-element-p c) (push (compile-action c) current))))
    (push (reverse current) branches)
    (setf branches (nreverse branches))
    (lambda (session)
      (dolist (b branches)
        (when (or (null (first b)) (dm-condition (dm session) (first b)))
          (dolist (action (rest b)) (funcall action session))
          (return))))))

(defun variable-name-p (name)
  "Is NAME a legal variable name for <foreach> (SCXML 1.0 §4.6)?"
  (and name (plusp (length name))
       (let ((c (char name 0))) (or (alpha-char-p c) (char= c #\_)))
       (every (lambda (c) (or (alphanumericp c) (member c '(#\_ #\- #\.)))) name)))

(defun compile-foreach (node)
  "<foreach array item index> (SCXML 1.0 §4.6): the body once per item of a
   shallow copy of the array."
  (let ((array (attribute node "array")) (item (attribute node "item")) (index (attribute node "index"))
        (body (compile-actions (nav:child-nodes node))))
    (lambda (session)
      (let* ((d (dm session))
             (items (copy-list (dm-evaluate d array))))
        (unless (variable-name-p item) (execution-error "foreach: ~s is not a variable name" item))
        (when (and index (not (variable-name-p index)))
          (execution-error "foreach: ~s is not a variable name" index))
        (loop for i from 0
              for it in items
              do (dm-foreach-bind d item it)
                 (when index (dm-declare d index (list i)))
                 (dolist (action body) (funcall action session)))))))

;;; ---- values ------------------------------------------------------------------

(defun attribute-or-expression (session node name)
  "NAME's value from NAMEexpr evaluated, or from NAME, or NIL (SCXML 1.0 §6.2)."
  (let ((expr (attribute node (concatenate 'string name "expr"))))
    (if expr
        (dm-string (dm session) (dm-evaluate (dm session) expr))
        (attribute node name))))

(defun content-value (session node)
  "A <content>'s value: its expr, or its inline children (SCXML 1.0 §5.6)."
  (let ((expr (attribute node "expr")))
    (if expr
        (dm-evaluate (dm session) expr)
        (dm-inline-value (dm session) (content-nodes node)))))

(defun param-pairs (session node)
  "((NAME . VALUE) …) for NODE's <param>s: expr or location (SCXML 1.0 §5.7)."
  (loop for p in (scxml-children node "param")
        for expr = (or (attribute p "expr") (attribute p "location"))
        collect (cons (attribute p "name")
                      (if expr
                          (dm-evaluate (dm session) expr)
                          (execution-error "param ~a has neither expr nor location" (attribute p "name"))))))

(defun namelist-pairs (session node)
  "((NAME . VALUE) …) for NODE's namelist (SCXML 1.0 §6.2)."
  (loop for name in (split-tokens (or (attribute node "namelist") ""))
        for bare = (string-left-trim "$" name)
        collect (cons bare (dm-location-value (dm session) bare))))

(defun event-payload (session node)
  "The data of the event NODE (a <send> or <donedata>) makes."
  (let ((content (first (scxml-children node "content"))))
    (dm-event-payload (dm session) (namelist-pairs session node) (param-pairs session node)
                      (and content (content-value session content)))))

(defun resolve-src (session src)
  "The file a src= names, against the chart's base."
  (let ((file (if (and (> (length src) 5) (string= "file:" src :end2 5)) (subseq src 5) src)))
    (merge-pathnames file (or (chart-property (session-chart session) :base) *default-pathname-defaults*))))

(defun data-value (session node)
  "A <data>'s value: expr, src or inline content (SCXML 1.0 §5.2.2)."
  (let ((expr (attribute node "expr")) (src (attribute node "src")))
    (cond (expr (dm-evaluate (dm session) expr))
          (src (let ((path (resolve-src session src)))
                 (unless (probe-file path) (execution-error "data src ~a: no such document" src))
                 (dm-load-text (dm session) (uiop:read-file-string path))))
          (t (dm-inline-value (dm session) (content-nodes node))))))

(defun initialize-data (session nodes)
  "Declare each <data> of NODES with its value; one that fails is declared
   empty and raises error.execution (SCXML 1.0 §5.3)."
  (dolist (node nodes)
    (let ((id (attribute node "id")))
      (handler-case (dm-declare (dm session) id (data-value session node))
        ((or scxml-execution-error datamodel-error) (e)
          (ignore-errors (dm-declare (dm session) id '()))
          (raise-error-event session "error.execution" (princ-to-string e)))))))

;;; ---- the session's hooks -------------------------------------------------------

(defun session-location (session)
  (format nil "#_scxml_~a" (session-id session)))

(defmethod session-initialize ((s scxml-session))
  "The system variables (SCXML 1.0 §5.10), the data by the chart's binding
   (SCXML 1.0 §5.3.3: early, all of it now; late, the root's now and every
   other state's declared empty until it is entered), then the invoking
   session's params."
  (let ((d (dm s)) (chart (session-chart s)))
    (dm-bind-system d "_name" (chart-name chart))
    (dm-bind-system d "_sessionid" (session-id s))
    (dm-bind-system d "_event" nil)
    (dm-bind-system d "_ioprocessors" (loop for name in +ioprocessor-names+
                                            collect (list name (session-location s))))
    (dolist (state (chart-all-states chart))
      (let ((nodes (state-property state :data)))
        (cond ((or (eq (chart-binding chart) :early) (root-state-p state))
               (initialize-data s nodes)
               (push state (session-initialized s)))
              (t (dolist (node nodes)
                   (ignore-errors (dm-declare d (attribute node "id") '())))))))
    (loop for (name . value) in (session-params s)
          when (dm-variable-p d name)
            do (dm-declare d name value))))

(defmethod session-enter-state ((s scxml-session) state)
  (when (and (eq (chart-binding (session-chart s)) :late)
             (not (member state (session-initialized s))))
    (push state (session-initialized s))
    (initialize-data s (state-property state :data))))

(defmethod session-done-data ((s scxml-session) final-state)
  "<donedata>'s content or params (SCXML 1.0 §5.5); error.execution when it fails."
  (let ((node (state-property final-state :donedata)))
    (when node
      (handler-case (event-payload s node)
        ((or scxml-execution-error datamodel-error) (e)
          (raise-error-event s "error.execution" (princ-to-string e))
          nil)))))

(defmethod session-ended ((s scxml-session) done-data)
  "An invoked session that ended by itself sends done.invoke.ID to its
   invoking session (SCXML 1.0 §6.4)."
  (let ((parent (session-parent s)))
    (when (and parent (not (session-cancelled-p s)) (session-running-p parent))
      (enqueue-external parent (make-event (format nil "done.invoke.~a" (session-invokeid s))
                                           :type "external" :invokeid (session-invokeid s)
                                           :data done-data)))))

;;; ---- <send> and <cancel> ----------------------------------------------------------

(defun parse-delay (string)
  "A CSS2 time, \"1.5s\" or \"500ms\", in milliseconds (SCXML 1.0 §6.2.4)."
  (let* ((s (string-trim " " string))
         (ms (and (> (length s) 2) (string= "ms" s :start2 (- (length s) 2))))
         (number (string-right-trim "ms" s))
         (value (let ((*read-default-float-format* 'double-float))
                  (ignore-errors (with-standard-io-syntax (read-from-string number))))))
    (unless (realp value) (execution-error "delay ~s is not a time" string))
    (round (if ms value (* 1000 value)))))

(defun deliver (session target event)
  "EVENT, sent by SESSION, onto the queue TARGET names (SCXML 1.0 Appendix
   C.1); error.communication when no session is there."
  (let ((host (session-host session)))
    (flet ((fail ()
             (raise-error-event session "error.communication" (format nil "send: cannot reach ~a" target)
                                :sendid (event-sendid event)))
           (to (other) (enqueue-external other event)))
      (cond ((or (null target) (string= target ""))
             (push event (session-sent-reversed session))
             (to session))
            ((string= target "#_parent")
             (let ((parent (session-parent session)))
               (if (and parent (session-running-p parent) (not (session-cancelled-p session)))
                   (progn (setf (event-invokeid event) (session-invokeid session)) (to parent))
                   (fail))))
            ((and (> (length target) 8) (string= "#_scxml_" target :end2 8))
             (let ((other (find-session host (subseq target 8))))
               (if (and other (session-running-p other)) (to other) (fail))))
            (t (let ((child (second (find (subseq target 2) (session-invocations session)
                                          :key #'first :test #'string=))))
                 (if (and (typep child 'session) (session-running-p child)) (to child) (fail))))))))

(defun execute-send (session node)
  "<send> (SCXML 1.0 §6.2)."
  (let* ((host (session-host session))
         (name (attribute-or-expression session node "event"))
         (target (attribute-or-expression session node "target"))
         (type (or (attribute-or-expression session node "type") +scxml-event-processor+))
         (explicit-id (attribute node "id"))
         (sendid (or explicit-id (format nil "send.~d" (host-next-number host))))
         (delay (let ((d (attribute-or-expression session node "delay"))) (if d (parse-delay d) 0)))
         (data (event-payload session node)))
    (when (attribute node "idlocation")
      (dm-assign (dm session) (attribute node "idlocation") (list sendid)))
    (unless (member type +scxml-processor-names+ :test #'string=)
      (error 'scxml-execution-error :sendid sendid
                                    :message (format nil "send: the type ~a is not supported" type)))
    (when (and target (string/= target "") (not (and (> (length target) 1) (string= "#_" target :end2 2))))
      (error 'scxml-execution-error :sendid sendid
                                    :message (format nil "send: the target ~a is not supported" target)))
    (let ((event (make-event (or name "") :type "external"
                                          :sendid (and (or explicit-id (attribute node "idlocation")) sendid)
                                          :origin (session-location session)
                                          :origintype +scxml-event-processor+
                                          :data data)))
      (trace-note session :send :event (or name "") :target (or target "") :delay delay)
      (cond ((equal target "#_internal")
             (enqueue-internal session (make-event (event-name event) :type "internal"
                                                                      :sendid (event-sendid event)
                                                                      :origin (event-origin event)
                                                                      :origintype (event-origintype event)
                                                                      :data data)))
            ((plusp delay)
             (host-schedule host session delay
                            (lambda ()
                              (deliver session target event)
                              ;; an error.communication from delivery is processed as any internal event
                              (when (session-internal-queue session)
                                (begin-host-macrostep session)))
                            :sendid sendid))
            (t (deliver session target event))))))

(defun begin-host-macrostep (session)
  "A macrostep the host starts outside an external event: a delayed send's
   failure to deliver, processed as any internal event."
  (let ((*session* session))
    (begin-macrostep session)
    (run-macrostep session)))

(defun execute-cancel (session node)
  "<cancel sendid> (SCXML 1.0 §6.3): the session's delayed event of that id."
  (let ((sendid (attribute-or-expression session node "sendid")))
    (trace-note session :cancel :sendid (or sendid ""))
    (host-cancel (session-host session) session sendid)))

;;; ---- <invoke> --------------------------------------------------------------------

(defun invoked-chart (session node)
  "The chart an <invoke> starts: src, srcexpr or <content> (SCXML 1.0 §6.4)."
  (let ((src (attribute-or-expression session node "src"))
        (content (first (scxml-children node "content")))
        (base (chart-property (session-chart session) :base)))
    (handler-case
        (cond (src (let ((path (resolve-src session src)))
                     (unless (probe-file path) (execution-error "invoke: no document at ~a" src))
                     (read-scxml-file path)))
              ((and content (attribute content "expr"))
               (let* ((items (dm-evaluate (dm session) (attribute content "expr")))
                      (element (find-if (lambda (i) (and (nav:node-p i) (element-node-p i))) items)))
                 (read-scxml (or element (dm-string (dm session) items)) :base base)))
              (content
               (let ((root (first (scxml-children content "scxml"))))
                 (unless root (execution-error "invoke: <content> holds no <scxml>"))
                 (read-scxml root :base base)))
              (t (execution-error "invoke: nothing to invoke")))
      (scxml-document-error (e) (execution-error "invoke: ~a" (scxml-document-error-message e))))))

(defun start-invocation (session state node)
  "Start one <invoke> of STATE's (SCXML 1.0 §6.4): its id (or a generated
   one, written to idlocation), its type, its chart, its params, and the
   child session, registered before it starts so the events it sends at
   once reach this one."
  (handler-case
      (let* ((host (session-host session))
             (type (or (attribute-or-expression session node "type") "http://www.w3.org/TR/scxml/"))
             (invokeid (or (attribute node "id") (format nil "~a.~d" (state-id state) (host-next-number host)))))
        (when (attribute node "idlocation")
          (dm-assign (dm session) (attribute node "idlocation") (list invokeid)))
        (unless (member type +scxml-invoke-types+ :test #'string=)
          (execution-error "invoke: the type ~a is not supported" type))
        (let* ((chart (invoked-chart session node))
               (params (append (namelist-pairs session node)
                               (loop for (name . value) in (param-pairs session node)
                                     collect (cons name (dm-param-value (dm session) value)))))
               (entry (list invokeid :starting state node)))
          (setf (session-invocations session) (append (session-invocations session) (list entry)))
          (trace-note session :invoke :invokeid invokeid)
          (setf (second entry) (start-scxml host chart :parent session :invokeid invokeid :params params))))
    ((or scxml-execution-error datamodel-error scxml-document-error) (e)
      (raise-error-event session "error.execution" (princ-to-string e)))))

(defmethod session-start-invocations ((s scxml-session) state)
  (let ((nodes (state-property state :invokes)))
    (when nodes
      (with-trace-entry (s :invoke)
        (dolist (node nodes) (start-invocation s state node))))))

(defmethod session-cancel-invocations ((s scxml-session) state)
  "Each invocation STATE started is cancelled (SCXML 1.0 §6.4)."
  (let ((mine (remove-if-not (lambda (inv) (eq (third inv) state)) (session-invocations s))))
    (dolist (inv mine)
      (let ((child (second inv)))
        (when (typep child 'scxml-session)
          (setf (session-cancelled-p child) t)
          (stop-session child))))
    (setf (session-invocations s) (remove-if (lambda (inv) (member inv mine)) (session-invocations s)))))

(defmethod session-external-event ((s scxml-session) event)
  "<finalize> of the invocation EVENT came from, and autoforward to each
   invocation that asks for it (SCXML 1.0 §6.4, §6.5)."
  (dolist (inv (session-invocations s))
    (destructuring-bind (invokeid child state node) inv
      (declare (ignore state))
      (when (equal invokeid (event-invokeid event))
        (let ((finalize (first (scxml-children node "finalize"))))
          (when finalize
            (with-trace-entry (s :finalize event)
              (execute-content s (compile-block (scxml-children finalize)))))))
      (when (and (equal (attribute node "autoforward") "true")
                 (typep child 'session) (session-running-p child))
        (enqueue-external child (make-event (event-name event) :type (event-type event)
                                                               :sendid (event-sendid event)
                                                               :origin (event-origin event)
                                                               :origintype (event-origintype event)
                                                               :invokeid (event-invokeid event)
                                                               :data (event-data event)))))))

;;; ---- running ----------------------------------------------------------------------

(defun start-scxml (host chart &key datamodel parent invokeid params)
  "Start a session of CHART on HOST and run its first macrostep; the
   session. DATAMODEL, a data model object, is made from the chart's
   datamodel name when not given; PARAMS ((NAME . VALUE) …) set the data of
   the same names (an invoking session's <param> and namelist)."
  (start-session host chart (or datamodel (make-datamodel-for (chart-datamodel-name chart)))
                 :parent parent :invokeid invokeid :class 'scxml-session
                 :initargs (list :params params)))

(defun send-event (session name &key data (type "external"))
  "A host's external event NAME for SESSION. DATA: the data model's value,
   or ((NAME . VALUE) …), each made a param of the event."
  (send-external-event session
                       (make-event name :type type
                                        :data (if (and (consp data) (consp (first data)) (stringp (car (first data))))
                                                  (dm-event-payload (dm session) '() data nil)
                                                  data))))
