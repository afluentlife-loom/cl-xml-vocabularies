;;;; xforms/test/xf3-change-feed.lisp — XF3 (2026-10-18): the FormModel's
;;;; change feed as an event stream a target subscribes to
;;;; (xforms/src/form-feed.lisp), against the design note's section 2.1
;;;; (changes(), "One batch per perform") and section 2.2 ("Total order",
;;;; "never split across the deferred-update boundary", snapshot(since: R)).
;;;; The order of notifications through one deferred update is the point:
;;;; each cell records what a subscriber saw and when.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xf3c-form (models body)
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:d='urn:intel-xf2-feed'><h:head>~a</h:head><h:body>~a</h:body></h:html>"
                   models body)
           '(simple-array character (*)))))

(defun xf3c-run (models body fn)
  "FN on a FormModel of MODELS + BODY; its result, or (:ERROR TEXT)."
  (handler-case (funcall fn (xf:make-form-model (xf3c-form models body)))
    (error (e) (list :error (princ-to-string e)))))

(defun xf3c-keys (batch kind)
  "The bind or repeat keys of BATCH's KIND entries, in order."
  (mapcar (lambda (e) (if (consp e) (car e) e)) (getf batch kind)))

(defparameter +xf3c-model+
  "<xf:model id='m'><xf:instance><d:r><d:a/><d:b/><d:c/><d:n>1</d:n><d:i>x</d:i><d:i>y</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/><xf:bind id='kb' nodeset='d:b'/><xf:bind id='kc' nodeset='d:c' relevant='../d:n = 1'/></xf:model>"
  "XF3: three bound nodes, c's relevance read from n, and a list of two.")

(defun xf3c-write (fm key value)
  (xf::write-value fm (first (xf:form-model-items fm key)) value))

(defun xf3c-models-of (names)
  "XF3's rebinding model (decision of 2026-11-14): a d:node per NAME, each @name
   bound under kn."
  (format nil "<xf:model id='m'><xf:instance><d:r>~{<d:node name='~a'/>~}</d:r></xf:instance><xf:bind id='kn' nodeset='d:node/@name'/></xf:model>"
          names))

(defparameter +xf3c-rebind-body+
  "<xf:input id='title' ref='d:node[1]/@name'><xf:label>First</xf:label></xf:input><xf:trigger><xf:label>drop first</xf:label><xf:delete ev:event='DOMActivate' nodeset='d:node' at='1'/></xf:trigger><xf:trigger><xf:label>drop last</xf:label><xf:delete ev:event='DOMActivate' nodeset='d:node' at='last()'/></xf:trigger>"
  "XF3: internal record of 2026-11-15's node-graph title — a control bound to the first node's
   @name — and two deletes, one that rebinds it and one that does not.")

(defun xf3c-rebind (fm label)
  "Activate the trigger LABEL; the batch it published as (VALUES DELETED
   LINES): its value entries as (BIND-KEY VALUE), how many nodes it deleted,
   and the value lines a target decodes from it (FEED-BATCH-LINES)."
  (xf:form-model-activate fm :label label)
  (let ((b (car (last (xf:form-model-changes fm)))))
    (list (mapcar (lambda (e) (list (car e) (nav:string-value (cdr e)))) (getf b :values))
          (length (getf b :deleted))
          (remove-if-not (lambda (l) (search " value " l)) (xf:feed-batch-lines fm b)))))

(defun xf3c-flagged-models (flags)
  "XF3's rebinding model with states (decision of 2026-11-15): a d:node per FLAGS
   entry, named a, b, …, carrying that entry's attributes; the kn bind makes
   a @name required where q='1', readonly where ro='1', not relevant where
   ir='1', and invalid where bad='1'."
  (format nil "<xf:model id='m'><xf:instance><d:r>~{~a~}</d:r></xf:instance><xf:bind id='kn' nodeset='d:node/@name' required=\"../@q = '1'\" readonly=\"../@ro = '1'\" relevant=\"not(../@ir = '1')\" constraint=\"not(../@bad = '1')\"/></xf:model>"
          (loop for f in flags for c from (char-code #\a)
                collect (format nil "<d:node name='~a' ~a/>" (code-char c) f))))

(defun xf3c-rebind-states (fm label)
  "Activate the trigger LABEL; the batch it published as (STATES LINES):
   its state entries as (BIND-KEY VALUE MIP NEW), and the relevant,
   readonly, required and valid lines a target decodes from it for title
   (FEED-BATCH-LINES)."
  (xf:form-model-activate fm :label label)
  (let ((b (car (last (xf:form-model-changes fm)))))
    (list (mapcar (lambda (s) (list (first s) (nav:string-value (second s)) (third s) (and (fourth s) t)))
                  (getf b :states))
          (remove-if-not (lambda (l) (some (lambda (m) (eql 0 (search (format nil "title ~a " m) l)))
                                           '("relevant" "readonly" "required" "valid")))
                         (xf:feed-batch-lines fm b)))))

(defun xf3c-halting (fm label)
  "Activate the trigger LABEL, whose action fails fatally, with a pushed
   subscriber (decision of 2026-11-15): (EVENT SEEN) — the event the host's handler
   caught and how many batches the subscriber had by then — the batches it
   received as (REVISION VALUES VALUE-LINES), and, after a write the halted
   model refuses, (REFUSAL SEEN)."
  (let* ((seen '())
         (caught (progn (xf:form-model-subscribe fm :function (lambda (b) (push b seen)))
                        (handler-case (progn (xf:form-model-activate fm :label label) (list :returned (length seen)))
                          (xf:xforms-fatal (c) (list (xf:xforms-fatal-event c) (length seen))))))
         (batches (mapcar (lambda (b) (list (getf b :revision)
                                            (mapcar (lambda (e) (list (car e) (nav:string-value (cdr e)))) (getf b :values))
                                            (remove-if-not (lambda (l) (search " value " l)) (xf:feed-batch-lines fm b))))
                          (reverse seen))))
    (list caught batches
          (list (handler-case (progn (xf:form-model-set-value fm "z" "kb") :returned)
                  (xf:form-model-halted (c) (list :halted (xf:form-model-halted-event c))))
                (length seen)))))

(defun xf3c-halting-bound (fm label)
  "Activate the trigger LABEL, whose action fails fatally, with a pushed
   subscriber, under a host's HANDLER-BIND on XFORMS-FATAL, established
   outside the operation (decision of 2026-11-16): (EVENT SEEN REVISION) — what the
   handler found when it ran, at the signal, before any unwind — then the
   batches the subscriber received as (REVISION VALUES VALUE-LINES)."
  (let* ((seen '()) (found nil))
    (xf:form-model-subscribe fm :function (lambda (b) (push b seen)))
    (handler-case
        (handler-bind ((xf:xforms-fatal (lambda (c) (setf found (list (xf:xforms-fatal-event c) (length seen)
                                                                       (xf:form-model-revision fm))))))
          (xf:form-model-activate fm :label label))
      (xf:xforms-fatal () nil))
    (list found
          (mapcar (lambda (b) (list (getf b :revision)
                                    (mapcar (lambda (e) (list (car e) (nav:string-value (cdr e)))) (getf b :values))
                                    (remove-if-not (lambda (l) (search " value " l)) (xf:feed-batch-lines fm b))))
                  (reverse seen)))))

(defun xf3c-halting-inner (fm label swallow)
  "The other side of decision of 2026-11-16's order: a handler established INSIDE
   the operation — a HANDLER-BIND in a WITH-PERFORM body around the
   unexported dispatch of the trigger LABEL's DOMActivate — runs before
   RUN-OPERATION's, so it finds (SEEN HALTED) nothing published and no
   halt; SWALLOW, a HANDLER-CASE inside it too, keeps the condition from
   RUN-OPERATION altogether. Then what the host outside found: (OUTCOME
   SEEN HALTED)."
  (let* ((seen '()) (inner nil)
         (target (car (xf::find-control fm :label label))))
    (xf:form-model-subscribe fm :function (lambda (b) (push b seen)))
    (flet ((dispatch ()
             (handler-bind ((xf:xforms-fatal (lambda (c) (declare (ignore c))
                                               (setf inner (list (length seen) (xf:form-model-halted-p fm))))))
               (xf::dispatch-event fm "DOMActivate" target))))
      (let ((outcome (handler-case (progn (xf:with-perform (fm)
                                            (if swallow (handler-case (dispatch) (xf:xforms-fatal () nil)) (dispatch)))
                                          :returned)
                       (xf:xforms-fatal (c) (xf:xforms-fatal-event c)))))
        (list inner (list outcome (length seen) (xf:form-model-halted-p fm)))))))

(defparameter +xf3c-cells+
  `(("section 2.1 \"One batch per perform\": three writes are one batch, one revision, the values in write order under their bind keys"
     ,+xf3c-model+ ""
     ,(lambda (fm) (let ((seen '()))
                     (xf:form-model-subscribe fm :function (lambda (b) (push b seen)))
                     (xf:with-perform (fm) (xf3c-write fm "kb" "1") (xf3c-write fm "ka" "2") (xf3c-write fm "kb" "3"))
                     (list (length seen) (getf (first seen) :revision) (xf3c-keys (first seen) :values))))
     (1 1 ("kb" "ka")))
    ("section 2.2: the batch is published after the deferred update — the refresh's xforms-value-changed has been dispatched when the subscriber runs"
     ,+xf3c-model+ "<xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>v</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (let ((at nil))
                     (xf:form-model-subscribe fm :function (lambda (b) (declare (ignore b))
                                                             (setf at (mapcar #'first (xf:form-model-event-log fm)))))
                     (xf:form-model-activate fm :label "go")
                     (list (and (member "xforms-value-changed" at :test #'string=) t)
                           (car (last at)))))
     ;; XForms 1.1 §4.6.7's list ends "xforms-readonly or xforms-readwrite"
     (t "xforms-readwrite"))
    ("section 2.2 \"never split across the deferred-update boundary\": a write by a refresh handler is in the same batch, top level"
     ,+xf3c-model+ "<xf:input ref='d:a'><xf:label>A</xf:label><xf:setvalue ev:event='xforms-value-changed' ref='../d:b'>echo</xf:setvalue></xf:input><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>v</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (let ((seen '()))
                     (xf:form-model-subscribe fm :function (lambda (b) (push b seen)))
                     (xf:form-model-activate fm :label "go")
                     (list (length seen) (xf3c-keys (first seen) :values) (xf:form-model-value fm "kb"))))
     (1 ("ka" "kb") "echo"))
    ("section 2.2 \"never split\": the same, the input nested in a group"
     ,+xf3c-model+ "<xf:group><xf:input ref='d:a'><xf:label>A</xf:label><xf:setvalue ev:event='xforms-value-changed' ref='../d:b'>echo</xf:setvalue></xf:input></xf:group><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>v</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (let ((seen '()))
                     (xf:form-model-subscribe fm :function (lambda (b) (push b seen)))
                     (xf:form-model-activate fm :label "go")
                     (list (length seen) (xf3c-keys (first seen) :values) (xf:form-model-value fm "kb"))))
     (1 ("ka" "kb") "echo"))
    ("section 2.2 \"Total order\": two operations, revisions 1 then 2"
     ,+xf3c-model+ ""
     ,(lambda (fm) (let ((seen '()))
                     (xf:form-model-subscribe fm :function (lambda (b) (push (getf b :revision) seen)))
                     (xf:form-model-set-value fm "1" "ka")
                     (xf:form-model-set-value fm "2" "kb")
                     (reverse seen)))
     (1 2))
    ("section 2.2 \"Total order\": a subscriber that writes during delivery — every subscriber receives 1 before any receives 2"
     ,+xf3c-model+ ""
     ,(lambda (fm) (let ((log '()))
                     (xf:form-model-subscribe fm :function (lambda (b) (push (list :first (getf b :revision)) log)
                                                             (when (= 1 (getf b :revision)) (xf:form-model-set-value fm "again" "kb"))))
                     (xf:form-model-subscribe fm :function (lambda (b) (push (list :second (getf b :revision)) log)))
                     (xf:form-model-set-value fm "1" "ka")
                     (reverse log)))
     ((:first 1) (:second 1) (:first 2) (:second 2)))
    ("section 2.2 snapshot(since: R): a late subscriber catches up from revision 1, then follows"
     ,+xf3c-model+ ""
     ,(lambda (fm) (xf:form-model-set-value fm "1" "ka")
        (xf:form-model-set-value fm "2" "kb")
        (let ((seen '()))
          (xf:form-model-subscribe fm :since 1 :function (lambda (b) (push (getf b :revision) seen)))
          (xf:form-model-set-value fm "3" "ka")
          (reverse seen)))
     (2 3))
    ("section 2.1 AsyncSequence: a pulled subscription yields the batches in order, then nothing"
     ,+xf3c-model+ ""
     ,(lambda (fm) (let ((s (xf:form-model-subscribe fm)))
                     (xf:form-model-set-value fm "1" "ka")
                     (xf:form-model-set-value fm "2" "kb")
                     (list (getf (xf:next-change-batch s) :revision) (getf (xf:next-change-batch s) :revision)
                           (xf:next-change-batch s))))
     (1 2 nil))
    ("section 2.1 states: a relevance change is (BIND NODE :RELEVANT NEW) — XForms 1.1 §4.3.2's xforms-disabled as data"
     ,+xf3c-model+ ""
     ,(lambda (fm) (xf:with-perform (fm) (xf::write-value fm (first (xf:form-model-eval fm "d:n")) "2"))
        (mapcar (lambda (s) (list (first s) (third s) (fourth s)))
                (getf (first (xf:form-model-changes fm)) :states)))
     (("kc" :relevant nil)))
    ("section 2.1 inserted (REPEAT ITEM AFTER), deleted, rebuilt — XForms 1.1 §4.4.1 / §4.4.2 as data"
     ,+xf3c-model+ "<xf:repeat id='rep' nodeset='d:i'><xf:output ref='.'/></xf:repeat><xf:trigger><xf:label>add</xf:label><xf:insert ev:event='DOMActivate' nodeset='d:i' at='1' position='after'/></xf:trigger><xf:trigger><xf:label>drop</xf:label><xf:delete ev:event='DOMActivate' nodeset='d:i' at='1'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "add")
        (xf:form-model-activate fm :label "drop")
        (destructuring-bind (add drop) (xf:form-model-changes fm)
          (let ((entry (first (getf add :inserted))))
            (list (first entry) (nav:string-value (second entry)) (nav:string-value (third entry)) (getf add :rebuilt)
                  (length (getf drop :deleted)) (getf drop :rebuilt)))))
     ;; XForms 1.1 §10.3: with no origin, "the origin node-set consists of the
     ;; last node of the Node Set Binding node-set" — y, inserted after x
     ("rep" "y" "x" t 1 t))
    ("an operation that changes nothing publishes nothing, and the revision stays"
     ,+xf3c-model+ "<xf:trigger><xf:label>quiet</xf:label><xf:message ev:event='DOMActivate'>hi</xf:message></xf:trigger>"
     ,(lambda (fm) (let ((seen 0))
                     (xf:form-model-subscribe fm :function (lambda (b) (declare (ignore b)) (incf seen)))
                     (xf:form-model-activate fm :label "quiet")
                     (list seen (xf:form-model-revision fm))))
     (0 0))
    ("unsubscribe: nothing more is delivered"
     ,+xf3c-model+ ""
     ,(lambda (fm) (let* ((seen '())
                          (s (xf:form-model-subscribe fm :function (lambda (b) (push (getf b :revision) seen)))))
                     (xf:form-model-set-value fm "1" "ka")
                     (xf:form-model-unsubscribe fm s)
                     (xf:form-model-set-value fm "2" "kb")
                     (reverse seen)))
     (1))
    ;; decision of 2026-11-14 (internal record of 2026-11-15): the feed is complete for a target that
    ;; reads no frames — a rebinding's value change is in it
    ("decision of 2026-11-14: a delete that rebinds a control to another node with another value puts that node in the same batch as a value change, and the feed's lines carry the control's new value"
     ,(xf3c-models-of '("a" "b")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind fm "drop first"))
     ((("kn" "b")) 1 ("title value b")))
    ("decision of 2026-11-14: a delete that leaves every control on its node reports no value"
     ,(xf3c-models-of '("a" "b")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind fm "drop last"))
     (nil 1 nil))
    ("decision of 2026-11-14: a rebinding to another node with the same value is no value change"
     ,(xf3c-models-of '("a" "a" "b")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind fm "drop first"))
     (nil 1 nil))
    ;; decision of 2026-11-15 (internal record of 2026-11-15): the feed's states are complete for a
    ;; rebinding too — the new node's state did not move, the control's did
    ("decision of 2026-11-15: a delete that rebinds a control to a node whose required differs puts that state in the same batch, and the feed's lines carry the control's required"
     ,(xf3c-flagged-models '("" "q='1'")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind-states fm "drop first"))
     ((("kn" "b" :required t)) ("title required true")))
    ("decision of 2026-11-15: relevant, readonly and valid likewise, in the order relevant, readonly, required, valid"
     ,(xf3c-flagged-models '("" "ro='1' ir='1' bad='1'")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind-states fm "drop first"))
     ((("kn" "b" :relevant nil) ("kn" "b" :readonly t) ("kn" "b" :valid nil))
      ("title relevant false" "title readonly true" "title valid false")))
    ("decision of 2026-11-15: a rebinding to a node with the same states reports no state"
     ,(xf3c-flagged-models '("q='1'" "q='1'")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind-states fm "drop first"))
     (nil nil))
    ("decision of 2026-11-15: a delete that leaves every control on its node reports no state, whatever the deleted node's"
     ,(xf3c-flagged-models '("" "q='1'")) ,+xf3c-rebind-body+
     ,(lambda (fm) (xf3c-rebind-states fm "drop last"))
     (nil nil))
    ("decision of 2026-11-15: the halting operation closes its batch — an action that writes and then fails fatally publishes the write as the next revision, delivered before the host's handler sees the condition; the halted model then publishes nothing"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf3c-halting fm "Bad"))
     (("xforms-binding-exception" 1) ((1 (("ka" "w")) ("in value w"))) ((:halted "xforms-binding-exception") 1)))
    ("decision of 2026-11-15: a halting operation that wrote nothing publishes nothing (an empty batch is no batch)"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>NoWrite</xf:label><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf3c-halting fm "NoWrite"))
     (("xforms-binding-exception" 0) nil ((:halted "xforms-binding-exception") 0)))
    ("decision of 2026-11-16: the halting batch is closed inside the XFORMS-FATAL handler, before the unwind — a host's HANDLER-BIND, outside the operation, finds it delivered, revision 1, as a HANDLER-CASE host does"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf3c-halting-bound fm "Bad"))
     (("xforms-binding-exception" 1 1) ((1 (("ka" "w")) ("in value w")))))
    ("decision of 2026-11-16: a host's HANDLER-BIND on a halting operation that wrote nothing finds nothing published"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>NoWrite</xf:label><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf3c-halting-bound fm "NoWrite"))
     (("xforms-binding-exception" 0 0) nil))
    ("decision of 2026-11-16: the subscriber is delivered the halting batch before the unwind — the halt marked, the failing action handler's context still in force (OUTERMOST)"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (let ((at '()))
                     (xf:form-model-subscribe fm :function (lambda (b) (declare (ignore b))
                                                             (push (list (xf:form-model-halted-p fm) (xf::form-model-outermost fm)) at)))
                     (handler-case (xf:form-model-activate fm :label "Bad") (xf:xforms-fatal () nil))
                     (reverse at)))
     (("xforms-binding-exception" t)))
    ("decision of 2026-11-16, the order's inner side: a handler inside the operation (a WITH-PERFORM body's) runs before RUN-OPERATION's — nothing published, no halt; the host outside then finds both"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf3c-halting-inner fm "Bad" nil))
     ((0 nil) ("xforms-binding-exception" 1 "xforms-binding-exception")))
    ("decision of 2026-11-16, the order's inner side: a fatal swallowed inside the operation never reaches RUN-OPERATION's handler — no halt, the write published as an ordinary batch"
     ,+xf3c-model+
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf3c-halting-inner fm "Bad" t))
     ((0 nil) (:returned 1 nil))))
  "XF3: (LABEL MODELS BODY FN EXPECTED) — a subscriber's observations of the
   feed, and what the design note's sections 2.1 and 2.2 require.")

(defun test-xquery-reader-xf3-change-feed ()
  "XF3 (2026-10-18): the change feed as an event stream, cell by cell, each
   in its own handler (XF3C-RUN)."
  (format t "~%--- XF3: the FormModel's change feed as an event stream ---~%")
  (loop for (label models body fn expected) in +xf3c-cells+
        do (check (format nil "xf3 feed: ~a" label) expected (xf3c-run models body fn) :test #'equal)))
