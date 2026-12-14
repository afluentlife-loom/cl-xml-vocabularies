;;;; xforms/test/xf1-form-model.lisp — XF1 (2026-10-17): the in-process
;;;; FormModel over xml-text instances (xforms/src/form-model.lisp,
;;;; form-events.lisp, form-actions.lisp, form-functions.lisp). Each cell is
;;;; an inline form, a host's steps and the state XForms 1.1 says must follow,
;;;; written from the spec's sentence (cited in the label): initialization,
;;;; the four deferred-update steps and their flags, recalculation over the
;;;; COMPILED graph, the property inheritance rules, validity, the actions,
;;;; the refresh notifications, the function library, the exceptions, the
;;;; lens seam and the change feed. A nested case has a top-level twin.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf1-ns+ "urn:intel-xf2-data"
  "The namespace the XF1 pins bind to the prefix d:.")

(defun xf1-form (models &optional (body ""))
  "An XForms document holding MODELS in its head and BODY in its body; d:
   bound to +XF1-NS+, ev: to XML Events, xs: to XML Schema."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:d='~a'><h:head>~a</h:head><h:body>~a</h:body></h:html>"
                   +xf1-ns+ models body)
           '(simple-array character (*)))))

(defun xf1-run (models body fn)
  "MODELS and BODY run as a FormModel, then FN on it: FN's result, or the
   outcome that stopped it — (:FATAL EVENT), (:LENS BIND LENS),
   (:UNSUPPORTED WHAT), (:ERROR TEXT)."
  (handler-case (funcall fn (xf:make-form-model (xf1-form models body)))
    (xf:xforms-fatal (c) (list :fatal (xf:xforms-fatal-event c)))
    (xf:lens-refused (c) (list :lens (xf:lens-refused-bind c) (xf:lens-refused-lens c)))
    (xf:form-model-unsupported (c) (list :unsupported (xf:form-model-unsupported-what c)))
    (error (e) (list :error (princ-to-string e)))))

(defun xf1-value (fm expr) (let ((v (xf:form-model-eval fm (format nil "string(~a)" expr)))) (if (consp v) (car v) v)))

(defun xf1-state (fm expr &rest props)
  "The inherited PROPS of the node EXPR selects."
  (let ((state (xf:node-state fm (first (xf:form-model-eval fm expr)))))
    (mapcar (lambda (p) (and (getf state p) t)) props)))

(defun xf1-texts (fm) (mapcar #'second (xf:form-model-message-log fm)))

(defun xf1-remake (fm &rest keys)
  "A fresh FormModel of FM's form, made with the host's KEYS (:TIMEZONE,
   :RANDOM-SEED): the host's surface at model creation (internal record of 2026-11-15)."
  (apply #'xf:make-form-model (xf::form-model-source fm) keys))

(defun xf1-probe (thunk)
  "THUNK, a host's probe: :RETURNED, or (:PROBE-FAILED EXPR)."
  (handler-case (progn (funcall thunk) :returned)
    (xf:probe-failed (c) (list :probe-failed (xf:probe-failed-expr c)))))

(defun xf1-draws (fm n)
  "N values of random() from FM, as the host's probe reads them."
  (loop repeat n collect (let ((v (xf:form-model-eval fm "random()"))) (if (consp v) (car v) v))))

(defun xf1-op (thunk)
  "THUNK, a host's operation: :RETURNED, (:FATAL EVENT) when it halted the
   model, or (:HALTED EVENT) when a halted model refused it (decision of 2026-11-15)."
  (handler-case (progn (funcall thunk) :returned)
    (xf:xforms-fatal (c) (list :fatal (xf:xforms-fatal-event c)))
    (xf:form-model-halted (c) (list :halted (xf:form-model-halted-event c)))))

(defun xf1-after-halt (fm)
  "Every host operation on FM, a halted model, as XF1-OP sees it — set-value,
   activate, dispatch, set-index, perform — then whether anything was
   dispatched or published meanwhile, the event the host reads FM halted
   on (FORM-MODEL-HALTED-P), and a probe."
  (let ((events (length (xf:form-model-event-log fm)))
        (batches (length (xf:form-model-changes fm)))
        (revision (xf:form-model-revision fm)))
    (list (xf1-op (lambda () (xf:form-model-set-value fm "x" "ka")))
          (xf1-op (lambda () (xf:form-model-activate fm :label "T")))
          (xf1-op (lambda () (xf:form-model-dispatch fm "xforms-recalculate" nil)))
          (xf1-op (lambda () (xf:form-model-set-index fm "rp" 2)))
          (xf1-op (lambda () (xf:with-perform (fm) (xf::write-value fm (first (xf:form-model-items fm "ka")) "y"))))
          (= events (length (xf:form-model-event-log fm)))
          (= batches (length (xf:form-model-changes fm)))
          (= revision (xf:form-model-revision fm))
          (xf:form-model-halted-p fm)
          (xf1-value fm "d:a"))))

(defun xf1-halted-reads (fm halt)
  "FM past its first scene frame, then HALT (a host's operation, as XF1-OP
   sees it), then what decision of 2026-11-15 says a halted model still serves: the
   host's reader FORM-MODEL-HALTED-P, the probes (eval, value, items,
   string), the next frame (produced, empty: nothing was published), the
   scene as it stood; then a write refused and the frame after it, empty."
  (let* ((producer (xf:make-scene-producer fm))
         (scene (progn (xf:scene-first-frame producer) (xf:form-scene fm))))
    (list (xf1-op (lambda () (funcall halt fm)))
          (xf:form-model-halted-p fm)
          (xf1-value fm "d:a") (xf:form-model-value fm "ka")
          (length (xf:form-model-items fm "ka")) (xf:form-model-string fm "count(d:i)")
          (equal (xf:scene-next-frame producer) (xf:scene-frame-text 1 '()))
          (equal (xf:form-scene fm) scene)
          (xf1-op (lambda () (xf:form-model-set-value fm "x" "ka")))
          (equal (xf:scene-next-frame producer) (xf:scene-frame-text 2 '())))))

(defun xf1-halt-feed-and-frame (fm label)
  "FM past its first scene frame, then the trigger LABEL activated (as
   XF1-OP sees it), then what decision of 2026-11-15 says the halting operation
   leaves: the feed's batches as (REVISION VALUE-LINES), the next frame —
   which shows what the feed announced, and nothing else — and the halt the
   host reads."
  (let ((producer (xf:make-scene-producer fm)))
    (xf:scene-first-frame producer)
    (list (xf1-op (lambda () (xf:form-model-activate fm :label label)))
          (mapcar (lambda (b) (list (getf b :revision)
                                    (remove-if-not (lambda (l) (search " value " l)) (xf:feed-batch-lines fm b))))
                  (xf:form-model-changes fm))
          (xf:scene-next-frame producer)
          (xf:form-model-halted-p fm))))

(defun xf1-halt-in-handler (fm label shape)
  "FM past its first scene frame, then the trigger LABEL activated by a host
   whose XFORMS-FATAL handler is of SHAPE — :CASE (a HANDLER-CASE) or :BIND
   (a HANDLER-BIND, outside the operation) — and what that handler reads
   when it runs (decision of 2026-11-16): the feed's batches as (REVISION
   VALUE-LINES), the frame it takes, and the halt."
  (let ((producer (xf:make-scene-producer fm)) (found nil))
    (xf:scene-first-frame producer)
    (flet ((note (c) (declare (ignore c))
             (setf found (list (mapcar (lambda (b) (list (getf b :revision)
                                                          (remove-if-not (lambda (l) (search " value " l)) (xf:feed-batch-lines fm b))))
                                       (xf:form-model-changes fm))
                               (xf:scene-next-frame producer)
                               (xf:form-model-halted-p fm)))))
      (ecase shape
        (:case (handler-case (xf:form-model-activate fm :label label) (xf:xforms-fatal (c) (note c))))
        (:bind (handler-case (handler-bind ((xf:xforms-fatal #'note)) (xf:form-model-activate fm :label label))
                 (xf:xforms-fatal () nil)))))
    found))

(defun xf1-halted-slot-references ()
  "Every reference to the form model's halted slot in xforms/src, read
   through the code DOM, sorted: DEFINER read, DEFINER write OPERATOR (a
   SETF place, then the operator of the value written), or slot-name
   ELEMENT in PARENT OWNER for the slot's own symbol. Decision of 2026-11-15: the
   halt is one-way when its only write is RUN-OPERATION's, of the fatal
   condition's event."
  (sort (loop for path in (directory (merge-pathnames "*.lisp" (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "src/")))
              append (let ((r (cd:code-query
                               (handler-bind ((warning #'muffle-warning)) (cd:file-document path))
                               "//call[@name = 'FORM-MODEL-HALTED-ON'] !
                                  concat((ancestor::*[self::defun or self::defmacro or self::defmethod][1]/@name, 'TOPLEVEL')[1], ' ',
                                         if (parent::call[@name = 'SETF'] and count(preceding-sibling::*[not(self::head)]) mod 2 = 0)
                                         then concat('write ', (following-sibling::*[1]/@name, local-name(following-sibling::*[1]))[1])
                                         else 'read'),
                                //*[@name = 'HALTED-ON'] ! concat('slot-name ', local-name(), ' in ', local-name(..), ' ', (ancestor::*[@name][1]/@name)[1])")))
                       (if (listp r) r (list r))))
        #'string<))

(defparameter +xf1-cells+
  `(;; ── initialization (XForms 1.1 §4.2) ──
    ("XForms 1.1 §4.2.1 - XForms 1.1 §4.2.3: construct to each model, then construct-done to each, then ready to each"
     "<xf:model id='m1'><xf:instance><d:r/></xf:instance><xf:message ev:event='xforms-model-construct' level='modal'>c1</xf:message><xf:message ev:event='xforms-model-construct-done'>cd1</xf:message><xf:message ev:event='xforms-ready'>r1</xf:message></xf:model><xf:model id='m2'><xf:instance><d:s/></xf:instance><xf:message ev:event='xforms-model-construct'>c2</xf:message><xf:message ev:event='xforms-model-construct-done'>cd2</xf:message><xf:message ev:event='xforms-ready'>r2</xf:message></xf:model>"
     "" ,(lambda (fm) (xf1-texts fm))
     ("c1" "c2" "cd1" "cd2" "r1" "r2"))
    ("XForms 1.1 §4.2.1: the construct's rebuild, recalculate, revalidate run without dispatching their events"
     "<xf:model><xf:instance><d:r><d:a>2</d:a><d:b/></d:r></xf:instance><xf:bind nodeset='d:b' calculate='../d:a * 3'/><xf:message ev:event='xforms-recalculate'>recalc</xf:message></xf:model>"
     "" ,(lambda (fm) (list (xf1-value fm "d:b") (xf1-texts fm)))
     ("6" nil))
    ("XForms 1.1 §3.3.2: inline content is the instance (a detached copy)"
     "<xf:model><xf:instance><d:r><d:a>x</d:a></d:r></xf:instance></xf:model>"
     "" ,(lambda (fm) (xf1-value fm "/d:r/d:a")) "x")
    ("XForms 1.1 §4.2.1: an instance whose link cannot be traversed is xforms-link-exception"
     "<xf:model><xf:instance src='intel-xf2-no-such-file.xml'/></xf:model>"
     "" ,(lambda (fm) (declare (ignore fm)) :no-exception) (:fatal "xforms-link-exception"))
    ;; ── calculate over the compiled graph (XForms 1.1 §4.3.2, Appendix C) ──
    ("Appendix C: a chain of calculates follows a change through the compiled edges, top level"
     "<xf:model><xf:instance><d:r><d:a>1</d:a><d:b/><d:c/></d:r></xf:instance><xf:bind nodeset='d:c' calculate='../d:b + 1'/><xf:bind nodeset='d:b' calculate='../d:a * 2'/></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>5</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (list (xf1-value fm "d:c") (progn (xf:form-model-activate fm :label "go") (xf1-value fm "d:b"))
                         (xf1-value fm "d:c")))
     ("3" "10" "11"))
    ("Appendix C: the same chain in nested binds"
     "<xf:model><xf:instance><d:r><d:g><d:a>1</d:a><d:b/><d:c/></d:g></d:r></xf:instance><xf:bind nodeset='d:g'><xf:bind nodeset='d:c' calculate='../d:b + 1'/><xf:bind nodeset='d:b' calculate='../d:a * 2'/></xf:bind></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:g/d:a'>5</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (list (xf1-value fm "d:g/d:c") (progn (xf:form-model-activate fm :label "go") (xf1-value fm "d:g/d:b"))
                         (xf1-value fm "d:g/d:c")))
     ("3" "10" "11"))
    ("XForms 1.1 §4.3.2: a property reading a calculated node is recomputed after it"
     "<xf:model><xf:instance><d:r><d:a>1</d:a><d:b/></d:r></xf:instance><xf:bind nodeset='d:b' calculate='../d:a * 10' constraint='. &lt; 50'/></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>7</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (list (xf1-state fm "d:b" :valid) (progn (xf:form-model-activate fm :label "go") (xf1-state fm "d:b" :valid))))
     ((t) (nil)))
    ("Appendix C.3: a cycle of calculates is xforms-compute-exception"
     "<xf:model><xf:instance><d:r><d:a>1</d:a><d:b>1</d:b></d:r></xf:instance><xf:bind nodeset='d:a|d:b' calculate='../d:a + ../d:b'/></xf:model>"
     "" ,(lambda (fm) (declare (ignore fm)) :no-exception) (:fatal "xforms-compute-exception"))
    ;; ── model item properties (XForms 1.1 §6.1) ──
    ("XForms 1.1 §6.1.4: relevant false on an ancestor makes the node non-relevant"
     "<xf:model><xf:instance><d:r><d:g><d:a/></d:g><d:b/></d:r></xf:instance><xf:bind nodeset='d:g' relevant='false()'/></xf:model>"
     "" ,(lambda (fm) (list (xf1-state fm "d:g/d:a" :relevant) (xf1-state fm "d:b" :relevant)))
     ((nil) (t)))
    ("XForms 1.1 §6.1.2: readonly true on an ancestor makes the node readonly"
     "<xf:model><xf:instance><d:r><d:g><d:a/></d:g><d:b/></d:r></xf:instance><xf:bind nodeset='d:g' readonly='true()'/></xf:model>"
     "" ,(lambda (fm) (list (xf1-state fm "d:g/d:a" :readonly) (xf1-state fm "d:b" :readonly)))
     ((t) (nil)))
    ("XForms 1.1 §6.1.2: readonly defaults to true where a calculate is specified"
     "<xf:model><xf:instance><d:r><d:a/><d:b/></d:r></xf:instance><xf:bind nodeset='d:a' calculate='1'/></xf:model>"
     "" ,(lambda (fm) (list (xf1-state fm "d:a" :readonly) (xf1-state fm "d:b" :readonly)))
     ((t) (nil)))
    ("XForms 1.1 §6.1.3: required does not inherit"
     "<xf:model><xf:instance><d:r><d:g><d:a/></d:g></d:r></xf:instance><xf:bind nodeset='d:g' required='true()'/></xf:model>"
     "" ,(lambda (fm) (list (xf1-state fm "d:g" :required) (xf1-state fm "d:g/d:a" :required)))
     ((t) (nil)))
    ("XForms 1.1 §4.3.1: one property set twice on a node is xforms-binding-exception"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind nodeset='d:a' required='true()'/><xf:bind nodeset='/d:r/d:a' required='false()'/></xf:model>"
     "" ,(lambda (fm) (declare (ignore fm)) :no-exception) (:fatal "xforms-binding-exception"))
    ;; ── validity (XForms 1.1 §4.3.3) ──
    ("XForms 1.1 §4.3.3: invalid when the constraint is false, when required and empty, when not of its type"
     "<xf:model><xf:instance><d:r><d:a>5</d:a><d:b/><d:c>abc</d:c><d:e>12</d:e></d:r></xf:instance><xf:bind nodeset='d:a' constraint='. &gt; 9'/><xf:bind nodeset='d:b' required='true()'/><xf:bind nodeset='d:c' type='xs:integer'/><xf:bind nodeset='d:e' type='xs:integer'/></xf:model>"
     "" ,(lambda (fm) (mapcar (lambda (x) (first (xf1-state fm x :valid))) '("d:a" "d:b" "d:c" "d:e")))
     (nil nil nil t))
    ("XForms 1.1 §5.2: an XForms datatype admits the empty string, its XML Schema namesake does not"
     "<xf:model><xf:instance><d:r><d:a/><d:b/></d:r></xf:instance><xf:bind nodeset='d:a' type='xf:integer'/><xf:bind nodeset='d:b' type='xs:integer'/></xf:model>"
     "" ,(lambda (fm) (list (xf1-state fm "d:a" :valid) (xf1-state fm "d:b" :valid)))
     ((t) (nil)))
    ("section 2.1 validate(): one diagnostic per invalid node, by kind"
     "<xf:model><xf:instance><d:r><d:a>5</d:a><d:b/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a' constraint='. &gt; 9'/><xf:bind id='kb' nodeset='d:b' required='true()'/></xf:model>"
     "" ,(lambda (fm) (mapcar (lambda (d) (list (getf d :bind) (getf d :kind))) (xf:validate fm)))
     (("ka" :constraint) ("kb" :required)))
    ;; ── actions (XForms 1.1 §10) and the deferred update ──
    ("XForms 1.1 §10: the deferred update runs once, at the end of the outermost handler"
     "<xf:model><xf:instance><d:r><d:a/><d:b/></d:r></xf:instance><xf:bind nodeset='d:b' calculate='../d:a'/><xf:message ev:event='xforms-recalculate'>recalc</xf:message></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'><xf:setvalue ref='d:a'>1</xf:setvalue><xf:setvalue ref='d:a'>2</xf:setvalue><xf:setvalue ref='d:a'>3</xf:setvalue></xf:action></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (list (xf1-texts fm) (xf1-value fm "d:b")))
     (("recalc") "3"))
    ("XForms 1.1 §10: the deferred update's events in the order rebuild, recalculate, revalidate, refresh"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:message ev:event='xforms-rebuild'>rebuild</xf:message><xf:message ev:event='xforms-recalculate'>recalculate</xf:message><xf:message ev:event='xforms-revalidate'>revalidate</xf:message><xf:message ev:event='xforms-refresh'>refresh</xf:message></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:insert ev:event='DOMActivate' nodeset='d:a'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-texts fm))
     ("rebuild" "recalculate" "revalidate" "refresh"))
    ("XForms 1.1 §10.2: setvalue on a readonly node has no effect"
     "<xf:model><xf:instance><d:r><d:a>old</d:a></d:r></xf:instance><xf:bind nodeset='d:a' readonly='true()'/></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>new</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-value fm "d:a")) "old")
    ("XForms 1.1 §10.2: value takes precedence over content, evaluated with the bound node as context"
     "<xf:model><xf:instance><d:r><d:a><d:x>in</d:x></d:a><d:b/></d:r></xf:instance></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:b' value='concat(../d:a/d:x, \"!\")'>content</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-value fm "d:b")) "in!")
    ("XForms 1.1 §10.3: insert clones the last node after the location, xforms-insert's inserted-nodes, the repeat index moves to it"
     "<xf:model><xf:instance><d:r><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance></xf:model>"
     "<xf:repeat id='rep' nodeset='d:i'><xf:output ref='.'/></xf:repeat><xf:trigger><xf:label>go</xf:label><xf:insert ev:event='DOMActivate' nodeset='d:i' at='1' position='after'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go")
        (list (xf1-value fm "count(d:i)") (xf1-value fm "d:i[2]") (xf1-value fm "index('rep')")))
     ("3" "2" "2"))
    ("XForms 1.1 §10.4: delete at a location, the repeat index kept on the same item"
     "<xf:model><xf:instance><d:r><d:i>1</d:i><d:i>2</d:i><d:i>3</d:i></d:r></xf:instance></xf:model>"
     "<xf:repeat id='rep' nodeset='d:i' startindex='3'><xf:output ref='.'/></xf:repeat><xf:trigger><xf:label>go</xf:label><xf:delete ev:event='DOMActivate' nodeset='d:i' at='1'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go")
        (list (xf1-value fm "string-join(d:i, ',')") (xf1-value fm "index('rep')")))
     ("2,3" "2"))
    ("XForms 1.1 §10.4: the root document element of an instance is never deleted"
     "<xf:model><xf:instance><d:r><d:i/></d:r></xf:instance></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:delete ev:event='DOMActivate' nodeset='/d:r'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-value fm "count(/d:r)")) "1")
    ("XForms 1.1 §10.18: while repeats the action until its expression is false, top level"
     "<xf:model><xf:instance><d:r><d:n>0</d:n></d:r></xf:instance></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:n' value='. + 1' while='d:n &lt; 4'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-value fm "d:n")) "4")
    ("XForms 1.1 §10.18: while on an action element repeats its content, nested"
     "<xf:model><xf:instance><d:r><d:n>0</d:n><d:s>0</d:s></d:r></xf:instance></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate' while='d:n &lt; 3'><xf:setvalue ref='d:n' value='. + 1'/><xf:setvalue ref='d:s' value='. + ../d:n'/></xf:action></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (list (xf1-value fm "d:n") (xf1-value fm "d:s"))) ("3" "6"))
    ("XForms 1.1 §10.17: if false omits the action"
     "<xf:model><xf:instance><d:r><d:a>x</d:a></d:r></xf:instance></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'><xf:setvalue ref='d:a' if='false()'>no</xf:setvalue><xf:message if='d:a = \"x\"'>yes</xf:message></xf:action></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (list (xf1-value fm "d:a") (xf1-texts fm))) ("x" ("yes")))
    ("XForms 1.1 §10.5: setindex below 1 dispatches xforms-scroll-first and sets 1; the handler in the template runs once per repeat object (XForms 1.1 §9.3.3)"
     "<xf:model><xf:instance><d:r><d:i/><d:i/></d:r></xf:instance></xf:model>"
     "<xf:repeat id='rep' nodeset='d:i' startindex='2'><xf:output ref='.'/><xf:message ev:event='xforms-scroll-first'>first</xf:message></xf:repeat><xf:trigger><xf:label>go</xf:label><xf:setindex ev:event='DOMActivate' repeat='rep' index='0'/></xf:trigger>"
     ,(lambda (fm) (list (xf1-value fm "index('rep')") (progn (xf:form-model-activate fm :label "go") (xf1-value fm "index('rep')"))
                         (xf1-texts fm)))
     ("2" "1" ("first" "first")))
    ("XForms 1.1 §10.8: dispatch a custom event to a target, which its listener handles"
     "<xf:model id='m'><xf:instance><d:r/></xf:instance><xf:message ev:event='my-event'>got it</xf:message></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:dispatch ev:event='DOMActivate' name='my-event' targetid='m'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-texts fm)) ("got it"))
    ("XForms 1.1 §10.6: toggle deselects the selected case, then selects the new one"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     "<xf:switch><xf:case id='c1'><xf:message ev:event='xforms-deselect'>out c1</xf:message></xf:case><xf:case id='c2'><xf:message ev:event='xforms-select'>in c2</xf:message></xf:case></xf:switch><xf:trigger><xf:label>go</xf:label><xf:toggle ev:event='DOMActivate' case='c2'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-texts fm)) ("out c1" "in c2"))
    ("XForms 1.1 §4.3.5: reset restores the instance as it was after xforms-ready"
     "<xf:model id='m'><xf:instance><d:r><d:a>start</d:a></d:r></xf:instance><xf:setvalue ev:event='xforms-ready' ref='d:a'>ready</xf:setvalue></xf:model>"
     "<xf:trigger><xf:label>change</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>changed</xf:setvalue></xf:trigger><xf:trigger><xf:label>reset</xf:label><xf:reset ev:event='DOMActivate' model='m'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "change")
        (list (xf1-value fm "d:a") (progn (xf:form-model-activate fm :label "reset") (xf1-value fm "d:a"))))
     ("changed" "ready"))
    ("XForms 1.1 §10.16: a message from its binding takes precedence over inline text"
     "<xf:model><xf:instance><d:r><d:m>bound</d:m></d:r></xf:instance><xf:message ev:event='xforms-ready' ref='d:m'>inline</xf:message></xf:model>"
     "" ,(lambda (fm) (xf1-texts fm)) ("bound"))
    ;; ── refresh notifications (XForms 1.1 §4.3.4, §4.6.7) ──
    ("XForms 1.1 §4.3.4: xforms-value-changed to the control bound to a changed node, then its property events"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance></xf:model>"
     "<xf:input ref='d:a'><xf:label>A</xf:label><xf:message ev:event='xforms-value-changed'>changed</xf:message><xf:message ev:event='xforms-enabled'>enabled</xf:message></xf:input><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>v</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (list (xf1-texts fm) (progn (xf:form-model-activate fm :label "go") (xf1-texts fm))))
     (nil ("changed" "enabled")))
    ("XForms 1.1 §4.3.2: a relevance change alone dispatches xforms-disabled, nested in a group"
     "<xf:model><xf:instance><d:r><d:a>1</d:a><d:b/></d:r></xf:instance><xf:bind nodeset='d:b' relevant='../d:a = 1'/></xf:model>"
     "<xf:group><xf:input ref='d:b'><xf:label>B</xf:label><xf:message ev:event='xforms-disabled'>off</xf:message></xf:input></xf:group><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>2</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-texts fm)) ("off"))
    ("XForms 1.1 §4.3.2: a relevance change alone dispatches xforms-disabled, top level"
     "<xf:model><xf:instance><d:r><d:a>1</d:a><d:b/></d:r></xf:instance><xf:bind nodeset='d:b' relevant='../d:a = 1'/></xf:model>"
     "<xf:input ref='d:b'><xf:label>B</xf:label><xf:message ev:event='xforms-disabled'>off</xf:message></xf:input><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a'>2</xf:setvalue></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-texts fm)) ("off"))
    ;; ── the function library (XForms 1.1 §7) ──
    ("XForms 1.1 §7.10.1: instance('id') in the same model; XForms 1.1 §7.7.5 index(); XForms 1.1 §7.8.2 property('version')"
     "<xf:model><xf:instance><d:r><d:i/><d:i/></d:r></xf:instance><xf:instance id='aux'><d:aux><d:v>side</d:v></d:aux></xf:instance></xf:model>"
     "<xf:repeat id='rep' nodeset='d:i' startindex='2'><xf:output ref='.'/></xf:repeat>"
     ,(lambda (fm) (list (xf1-value fm "instance('aux')/d:v") (xf1-value fm "index('rep')") (xf1-value fm "index('none')")
                         (xf1-value fm "property('version')")))
     ("side" "2" "NaN" "1.1"))
    ("XForms 1.1 §7.8.3 digest(), XForms 1.1 §7.8.4 hmac(): the spec's own examples"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>" ""
     ,(lambda (fm) (list (xf1-value fm "digest('abc', 'SHA-1', 'hex')") (xf1-value fm "digest('abc', 'SHA-256')")
                         (xf1-value fm "hmac('Jefe', 'what do ya want for nothing?', 'MD5', 'hex')")))
     ("a9993e364706816aba3e25717850c26c9cd0d89d" "ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="
      "750c783e6ab0b503eaa86e310a5db738"))
    ("XForms 1.1 §7.9.4 - XForms 1.1 §7.9.10: days-from-date, days-to-date, seconds, months, boolean-from-string — the spec's examples"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>" ""
     ,(lambda (fm) (mapcar (lambda (x) (xf1-value fm x))
                           '("days-from-date('2002-01-01')" "days-from-date('1969-12-31')" "days-to-date(11688)"
                             "seconds('P3DT10H30M1.5S')" "months('-P19M')" "seconds-from-dateTime('1970-01-01T00:00:00-08:00')"
                             "boolean-from-string('TRUE')" "avg(/d:r/d:none)")))
     ("11688" "-1" "2002-01-01" "297001.5" "-19" "28800" "true" "NaN"))
    ("XForms 1.1 §7.11.2: event('inserted-nodes') in an xforms-insert handler"
     "<xf:model><xf:instance><d:r><d:i>a</d:i><d:out/></d:r></xf:instance><xf:setvalue ev:event='xforms-insert' ref='/d:r/d:out' value='count(event(\"inserted-nodes\"))'/></xf:model>"
     "<xf:trigger><xf:label>go</xf:label><xf:insert ev:event='DOMActivate' nodeset='d:i'/></xf:trigger>"
     ,(lambda (fm) (xf:form-model-activate fm :label "go") (xf1-value fm "d:out")) "1")
    ;; internal record of 2026-10-28: an XForms function's error is the evaluation failing, so
    ;; under the default profile (XPath 3.1) XForms 2.0's stand-in is stored
    ;; (specs/xforms-20.xml#model-prop-calculate); XForms 1.1 §7.5's
    ;; exception is the :xpath-1.0-compat twin's, in xf7
    ("XForms 2.0 under XPath 3.1: an error in a function is the evaluation failing: property() of a reserved name stores \"\""
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind nodeset='d:a' calculate=\"property('reserved')\"/></xf:model>"
     "" ,(lambda (fm) (xf1-value fm "/d:r/d:a")) "")
    ;; ── the lens seam, the write surface, the change feed ──
    ("the design note's section 5.3: a bind declaring the cl-string lens is refused by name"
     "<xf:model xmlns:xfc='urn:cl-xml-vocabularies:xforms-compiler'><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind id='k' nodeset='d:a' xfc:lens='cl-string'/></xf:model>"
     "" ,(lambda (fm) (declare (ignore fm)) :no-refusal) (:lens "k" "cl-string"))
    ("the design note's section 5.3: a nested bind declaring cl-symbol is refused by name"
     "<xf:model xmlns:xfc='urn:cl-xml-vocabularies:xforms-compiler'><xf:instance><d:r><d:g><d:a/></d:g></d:r></xf:instance><xf:bind nodeset='d:g'><xf:bind id='k' nodeset='d:a' xfc:lens='cl-symbol'/></xf:bind></xf:model>"
     "" ,(lambda (fm) (declare (ignore fm)) :no-refusal) (:lens "k" "cl-symbol"))
    ("section 2.1 setValue: a readonly node reports :ignored-readonly; a write returns the next revision"
     "<xf:model><xf:instance><d:r><d:a/><d:b/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a' readonly='true()'/><xf:bind id='kb' nodeset='d:b'/></xf:model>"
     "" ,(lambda (fm) (list (xf:form-model-set-value fm "x" "ka") (xf:form-model-set-value fm "y" "kb") (xf:form-model-value fm "kb")))
     (:ignored-readonly 1 "y"))
    ("section 2.1 perform: two writes are one batch, one revision, the calculate's value in it"
     "<xf:model><xf:instance><d:r><d:a/><d:b/><d:c/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/><xf:bind id='kb' nodeset='d:b'/><xf:bind id='kc' nodeset='d:c' calculate='concat(../d:a, ../d:b)'/></xf:model>"
     "" ,(lambda (fm) (xf:with-perform (fm)
                        (xf::write-value fm (first (xf:form-model-items fm "ka")) "1")
                        (xf::write-value fm (first (xf:form-model-items fm "kb")) "2"))
        (let ((batches (xf:form-model-changes fm)))
          (list (length batches) (getf (first batches) :revision) (length (getf (first batches) :values))
                (xf:form-model-value fm "kc"))))
     (1 1 3 "12"))
    ("section 2.1 describe(): the profile, the compiler hash, the revision, the bind keys"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "" ,(lambda (fm) (let ((d (xf:describe-form-model fm)))
                        (list (getf d :profile) (and (search "xfc-poly31x2:" (getf d :compiler-hash)) t)
                              (getf d :revision) (getf d :binds))))
     ("1.1" t 0 ("ka")))
    ;; ── the host's surface (decisions 459-461, internal record of 2026-11-15) ──
    ("decision of 2026-11-14: a host's probe that fails is PROBE-FAILED to the host, nothing is dispatched into the form, and the form keeps running"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "" ,(lambda (fm) (let ((n (length (xf:form-model-event-log fm))))
                        (list (xf1-probe (lambda () (xf:form-model-eval fm "digest('abc', 'MD4')")))
                              (= n (length (xf:form-model-event-log fm)))
                              (xf:form-model-set-value fm "x" "ka") (xf:form-model-value fm "ka"))))
     ((:probe-failed "digest('abc', 'MD4')") t 1 "x"))
    ("decision of 2026-11-14: form-model-string's probe, and a probe whose context expression fails, fail alone too"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance></xf:model>"
     "" ,(lambda (fm) (list (xf1-probe (lambda () (xf:form-model-string fm "digest('abc', 'MD4')")))
                            (xf1-probe (lambda () (xf:form-model-eval fm "1" :context "digest('abc', 'MD4')")))
                            (find "xforms-compute-exception" (xf:form-model-event-log fm) :key #'first :test #'equal)))
     ((:probe-failed "digest('abc', 'MD4')") (:probe-failed "digest('abc', 'MD4')") nil))
    ("decision of 2026-11-14: \"local\" is UTC when the host gives no zone — never the image's"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     "" ,(lambda (fm) (list (subseq (xf:form-model-string fm "local-dateTime()") 19)
                            (subseq (xf:form-model-string fm "local-date()") 10)
                            (xf:form-model-string fm "adjust-dateTime-to-timezone('2026-01-01T00:00:00Z')")))
     ("Z" "Z" "2026-01-01T00:00:00Z"))
    ("decision of 2026-11-14: \"local\" is the zone the host gives at model creation, minutes east of UTC"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     "" ,(lambda (fm) (loop for tz in '(600 -330)
                            for m = (xf1-remake fm :timezone tz)
                            collect (subseq (xf:form-model-string m "local-dateTime()") 19)
                            collect (xf:form-model-string m "adjust-dateTime-to-timezone('2026-01-01T00:00:00Z')")))
     ("+10:00" "2026-01-01T10:00:00+10:00" "-05:30" "2025-12-31T18:30:00-05:30"))
    ("decision of 2026-11-14: a zone that is not minutes within xsd's ±14:00 is refused at model creation"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     "" ,(lambda (fm) (loop for tz in '("+10:00" 841)
                            collect (handler-case (progn (xf1-remake fm :timezone tz) :made) (error () :refused))))
     (:refused :refused))
    ("decision of 2026-11-14: random()'s seed is the host's — one seed, one sequence, in [0, 1); another seed, another"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     "" ,(lambda (fm) (let ((a (xf1-draws (xf1-remake fm :random-seed 42) 3))
                            (b (xf1-draws (xf1-remake fm :random-seed 42) 3))
                            (c (xf1-draws (xf1-remake fm :random-seed 43) 3)))
                        (list (equal a b) (every (lambda (x) (and (<= 0 x) (< x 1))) a) (equal a c))))
     (t t nil))
    ("decision of 2026-11-14: the generator is the form's — another model's draws do not move it, and random(true) under a seed is reproducible"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     "" ,(lambda (fm) (let ((a (xf1-remake fm :random-seed 42)))
                        (xf1-draws (xf1-remake fm :random-seed 42) 2)
                        (list (equal (xf1-draws a 3) (xf1-draws (xf1-remake fm :random-seed 42) 3))
                              (flet ((run () (let ((m (xf1-remake fm :random-seed 7)))
                                               (list (xf:form-model-eval m "random()") (xf:form-model-eval m "random(true())")
                                                     (xf:form-model-eval m "random()")))))
                                (equal (run) (run))))))
     (t t))
    ;; ── a fatal error halts the model (decision of 2026-11-15, internal record of 2026-11-15) ──
    ("decision of 2026-11-15: a host's dispatch of an exception halts the model — every later set-value, activate, dispatch, set-index and perform is refused by name, nothing dispatched or published; a probe still reads it"
     "<xf:model><xf:instance><d:r><d:a/><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:repeat id='rp' nodeset='d:i'><xf:output ref='.'/></xf:repeat><xf:trigger><xf:label>T</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'t'\"/></xf:trigger>"
     ,(lambda (fm) (cons (xf1-op (lambda () (xf:form-model-dispatch fm "xforms-compute-exception" nil)))
                         (xf1-after-halt fm)))
     ((:fatal "xforms-compute-exception")
      (:halted "xforms-compute-exception") (:halted "xforms-compute-exception") (:halted "xforms-compute-exception")
      (:halted "xforms-compute-exception") (:halted "xforms-compute-exception")
      t t t "xforms-compute-exception" ""))
    ("decision of 2026-11-15: an action's binding exception halts the model likewise"
     "<xf:model><xf:instance><d:r><d:a/><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:repeat id='rp' nodeset='d:i'><xf:output ref='.'/></xf:repeat><xf:trigger><xf:label>T</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'t'\"/></xf:trigger><xf:trigger><xf:label>Bad</xf:label><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (list (xf1-op (lambda () (xf:form-model-activate fm :label "Bad")))
                         (first (xf1-after-halt fm))))
     ((:fatal "xforms-binding-exception") (:halted "xforms-binding-exception")))
    ("decision of 2026-11-15: the model a halted initialization hands the host refuses too"
     "<xf:model><xf:instance><d:r><d:a/><d:i>1</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     ""
     ,(lambda (fm) (declare (ignore fm))
        (let ((halted (handler-case (progn (xf:make-form-model
                                            (xf1-form "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
                                                      "<xf:output value=\"1 div 'a'\"/>"))
                                           nil)
                                   (xf:xforms-fatal (c) (xf:xforms-fatal-form-model c)))))
                     (list (and halted (xf:form-model-halted-p halted))
                           (and halted (xf1-op (lambda () (xf:form-model-set-value halted "x" "ka"))))
                           (and halted (xf:form-model-revision halted)))))
     ("xforms-binding-exception" (:halted "xforms-binding-exception") 0))
    ("decision of 2026-11-15: a model no fatal error reached is not halted, and a probe's own failure (decision of 2026-11-14) halts nothing"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     ""
     ,(lambda (fm) (list (xf1-probe (lambda () (xf:form-model-eval fm "digest('abc', 'MD4')")))
                         (xf:form-model-halted-p fm)
                         (xf1-op (lambda () (xf:form-model-set-value fm "x" "ka")))
                         (xf:form-model-revision fm)))
     ((:probe-failed "digest('abc', 'MD4')") nil :returned 1))
    ;; ── a halted model still serves reads and frames (decision of 2026-11-15, internal record of 2026-11-15) ──
    ("decision of 2026-11-15: after a host's dispatch of an exception the host reads the halt (FORM-MODEL-HALTED-P), every probe answers, the next frame is produced and empty, the scene is as it stood; a write is refused and the frame after it empty"
     "<xf:model><xf:instance><d:r><d:a>x</d:a><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:repeat id='rp' nodeset='d:i'><xf:output ref='.'/></xf:repeat>"
     ,(lambda (fm) (xf1-halted-reads fm (lambda (fm) (xf:form-model-dispatch fm "xforms-compute-exception" nil))))
     ((:fatal "xforms-compute-exception") "xforms-compute-exception" "x" "x" 1 "2" t t
      (:halted "xforms-compute-exception") t))
    ("decision of 2026-11-15: after an action's binding exception likewise"
     "<xf:model><xf:instance><d:r><d:a>x</d:a><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:repeat id='rp' nodeset='d:i'><xf:output ref='.'/></xf:repeat><xf:trigger><xf:label>Bad</xf:label><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf1-halted-reads fm (lambda (fm) (xf:form-model-activate fm :label "Bad"))))
     ((:fatal "xforms-binding-exception") "xforms-binding-exception" "x" "x" 1 "2" t t
      (:halted "xforms-binding-exception") t))
    ("decision of 2026-11-15: the model a halted initialization hands the host reads its halt, answers its probes and produces its first frame"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     ""
     ,(lambda (fm) (declare (ignore fm))
        (let ((halted (handler-case (progn (xf:make-form-model
                                            (xf1-form "<xf:model><xf:instance><d:r><d:a>x</d:a></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
                                                      "<xf:output value=\"1 div 'a'\"/>"))
                                           nil)
                                   (xf:xforms-fatal (c) (xf:xforms-fatal-form-model c)))))
          (and halted
               (let ((producer (xf:make-scene-producer halted)))
                 (list (xf:form-model-halted-p halted) (xf:form-model-value halted "ka")
                       (eql 0 (search "<frame " (xf:scene-first-frame producer)))
                       (equal (xf:scene-next-frame producer) (xf:scene-frame-text 1 '())))))))
     ("xforms-binding-exception" "x" t t))
    ("decision of 2026-11-15: a running model's FORM-MODEL-HALTED-P is NIL, a probe's own failure leaves it NIL, and the reader has no SETF: a host cannot un-halt through it"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     ""
     ,(lambda (fm) (list (xf:form-model-halted-p fm)
                         (xf1-probe (lambda () (xf:form-model-eval fm "digest('abc', 'MD4')")))
                         (xf:form-model-halted-p fm)
                         (fboundp '(setf xf:form-model-halted-p))))
     (nil (:probe-failed "digest('abc', 'MD4')") nil nil))
    ;; ── the halting operation closes its batch; the halt is one-way (decisions of 2026-11-15, 2026-11-15, internal record of 2026-11-16) ──
    ("decision of 2026-11-15: an action that writes and then fails fatally publishes its write — revision 1, the value line — and its next frame shows exactly that write; then the model halts"
     "<xf:model><xf:instance><d:r><d:a>x</d:a><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf1-halt-feed-and-frame fm "Bad"))
     ((:fatal "xforms-binding-exception") ((1 ("in value w")))
      "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:s=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\" revision=\"1\"><content id=\"in~t\">w</content></frame>"
      "xforms-binding-exception"))
    ("decision of 2026-11-15: an action that fails fatally having written nothing publishes nothing, and its next frame is empty"
     "<xf:model><xf:instance><d:r><d:a>x</d:a><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>NoWrite</xf:label><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf1-halt-feed-and-frame fm "NoWrite"))
     ((:fatal "xforms-binding-exception") nil
      "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:s=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\" revision=\"1\"/>"
      "xforms-binding-exception"))
    ("decision of 2026-11-15: the halt is one-way from outside — FORM-MODEL-HALTED-ON and the slot are not exported, and the slot's only write in xforms/src is RUN-OPERATION's, of the fatal condition's event: no exported function un-halts a model"
     "<xf:model><xf:instance><d:r/></xf:instance></xf:model>"
     ""
     ,(lambda (fm) (declare (ignore fm))
        (list (nth-value 1 (find-symbol "FORM-MODEL-HALTED-ON" "CL-XML-VOCABULARIES-XFORMS"))
              (nth-value 1 (find-symbol "HALTED-ON" "CL-XML-VOCABULARIES-XFORMS"))
              (remove-if (lambda (r) (search " read" r :from-end t :start2 (max 0 (- (length r) 5))))
                         (xf1-halted-slot-references))))
     (:internal :internal ("RUN-OPERATION write XFORMS-FATAL-EVENT" "slot-name slot in slots FORM-MODEL")))
    ;; ── the halting batch is closed inside the XFORMS-FATAL handler, before the unwind (decision of 2026-11-16, internal record of 2026-11-16) ──
    ("decision of 2026-11-16: a host's HANDLER-CASE on a halting operation reads, in its handler, the write published — revision 1, the value line — the frame showing exactly it, and the halt"
     "<xf:model><xf:instance><d:r><d:a>x</d:a><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf1-halt-in-handler fm "Bad" :case))
     (((1 ("in value w")))
      "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:s=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\" revision=\"1\"><content id=\"in~t\">w</content></frame>"
      "xforms-binding-exception"))
    ("decision of 2026-11-16: a host's HANDLER-BIND on a halting operation, run at the signal, reads the same — the batch is closed inside RUN-OPERATION's handler, before any host's"
     "<xf:model><xf:instance><d:r><d:a>x</d:a><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:bind id='ka' nodeset='d:a'/></xf:model>"
     "<xf:input id='in' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>Bad</xf:label><xf:setvalue ev:event='DOMActivate' ref='d:a' value=\"'w'\"/><xf:insert ev:event='DOMActivate' nodeset=\"d:i[1 div 'a']\"/></xf:trigger>"
     ,(lambda (fm) (xf1-halt-in-handler fm "Bad" :bind))
     (((1 ("in value w")))
      "<frame xmlns=\"http://afluentlife.com/ns/ui-scene\" xmlns:s=\"http://afluentlife.com/ns/ui-scene\" xmlns:svg=\"http://www.w3.org/2000/svg\" revision=\"1\"><content id=\"in~t\">w</content></frame>"
      "xforms-binding-exception")))
  "XF1: (LABEL MODELS BODY FN EXPECTED) — the form MODELS + BODY run as a
   FormModel, FN's observation of it, and what XForms 1.1 (the label's
   section) says it must be.")

(defun test-xquery-reader-xf1-form-model ()
  "XF1 (2026-10-17): the in-process FormModel, cell by cell, each cell in its
   own handler (XF1-RUN), so one that raises fails alone."
  (format t "~%--- XF1: the in-process FormModel over xml-text instances ---~%")
  (loop for (label models body fn expected) in +xf1-cells+
        do (check (format nil "xf1 ~a" label) expected (xf1-run models body fn) :test #'equal)))
