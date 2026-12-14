;;;; xforms/test/xf8-change-records.lisp — XF8 (internal record of 2026-12-03, decision of 2026-12-03):
;;;; the XForms actions edit instance data through DOM:APPLY-CHANGE, the layer
;;;; the XQuery Update Facility stands on, and the change feed's batch is
;;;; built from the change records it answers. Each cell reads the OPEN batch,
;;;; before the operation closes it: which edit each action asked for, and
;;;; what its record says. The last cells hold the path to one: no file of the
;;;; XForms system names an edit of the piece document under the layer.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf8-model+
  "<xf:model id='m'><xf:instance><d:r x='1' k='old'><d:a>one</d:a><d:b/><d:c>t<!--n-->u</d:c><d:i v='1'>x</d:i><d:i v='2'>y</d:i></d:r></xf:instance><xf:instance id='aux'><d:s k='new' z='9'><d:r2/><d:t>txt</d:t></d:s></xf:instance></xf:model>")

(defparameter +xf8-cells+
  '(("XForms 1.1 §10.2: an element with one text node, through that node"
     "<xf:setvalue ref='d:a'>two</xf:setvalue>"
     ((:value "d:a" :replace-value :text () () "one" "two")))
    ("XForms 1.1 §10.2: an element with no child"
     "<xf:setvalue ref='d:b'>v</xf:setvalue>"
     ((:value "d:b" :replace-element-content "d:b" (:text) () nil nil)))
    ("XForms 1.1 §10.2: an element emptied"
     "<xf:setvalue ref='d:a'/>"
     ((:value "d:a" :replace-element-content "d:a" () (:text) nil nil)))
    ("XForms 1.1 §10.2: \"regardless of how many child nodes the element has\""
     "<xf:setvalue ref='d:c'>w</xf:setvalue>"
     ((:value "d:c" :replace-element-content "d:c" (:text) (:text :comment :text) nil nil)))
    ("XForms 1.1 §10.2: an attribute"
     "<xf:setvalue ref='@x'>2</xf:setvalue>"
     ((:value "x" :replace-value "x" () () "1" "2")))
    ("XForms 1.1 §10.3: a sibling after, and one before"
     "<xf:insert nodeset='d:i' at='1'/><xf:insert nodeset='d:i' at='1' position='before'/>"
     ((:inserted nil :insert-after "d:i" ("d:i") () nil nil)
      (:inserted nil :insert-before "d:i" ("d:i") () nil nil)))
    ("XForms 1.1 §10.3: into a context, before its first child"
     "<xf:insert context='d:b' origin=\"instance('aux')/d:t\"/>"
     ((:inserted nil :insert-into-as-first "d:b" ("d:t") () nil nil)))
    ("XForms 1.1 §10.3: \"the existing attribute value is updated\", and one new"
     "<xf:insert context='.' origin=\"instance('aux')/@*\"/>"
     ((:inserted nil :insert-attributes "d:r" ("k") () ("old") nil)
      (:inserted nil :insert-attributes "d:r" ("z") () (nil) nil)))
    ("XForms 1.1 §10.3: \"the instance root element is deleted before the cloned node is inserted\""
     "<xf:insert nodeset='/d:r' origin=\"instance('aux')/d:r2\"/>"
     ((:inserted nil :replace-node "d:r" ("d:r2") ("d:r") nil nil)))
    ("XForms 1.1 §10.4: each node deleted, an attribute's handle retired"
     "<xf:delete nodeset='d:i'/><xf:delete nodeset='@x'/>"
     ((:deleted "d:i" :delete "d:i" () ("d:i") nil nil)
      (:deleted "d:i" :delete "d:i" () ("d:i") nil nil)
      (:deleted :retired :delete :retired () (:retired) nil nil))))
  "XF8: (LABEL ACTIONS ENTRIES), each entry (ROLE NODE KIND TARGET INSERTED
   REMOVED OLD NEW): the role and node the action reports, then the change
   record.")

(defun xf8-node (node)
  "NODE by its name, or its kind when it has none; :RETIRED a retired handle."
  (and node
       (handler-case (if (member (nav:node-type node) '(:element :attribute))
                         (nav:qualified-name node)
                         (nav:node-type node))
         (nav:stale-node () :retired))))

(defun xf8-entries (fm)
  "The open batch's entries, oldest first, as +XF8-CELLS+ writes them."
  (loop for (kind data change) in (reverse (xf::form-model-batch fm))
        when (member kind '(:value :inserted :deleted))
          collect (list* kind (xf8-node data)
                         (and change
                              (list (nav:change-kind change) (xf8-node (nav:change-target change))
                                    (mapcar #'xf8-node (nav:change-inserted change))
                                    (mapcar #'xf8-node (nav:change-removed change))
                                    (nav:change-old-value change) (nav:change-new-value change))))))

(defun xf8-run (actions)
  "ACTIONS run by a trigger, the open batch read before its deferred update."
  (xf3c-run +xf8-model+
            (format nil "<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'>~a</xf:action></xf:trigger>"
                    actions)
            (lambda (fm)
              (xf:with-perform (fm)
                (xf::dispatch-event fm "DOMActivate" (car (xf::find-control fm :label "go")))
                (xf8-entries fm)))))

(defparameter +xf8-edit-query+
  "//*[matches(@name, '^PD-(SET|INSERT|APPEND|REPLACE|DELETE|REMOVE|ADD|RENAME|NORMALISE)')] ! string(@name)"
  "Each code node naming an edit of mutation.lisp.")

(defun xf8-edits-named (path)
  (let ((r (cd:code-query (handler-bind ((warning #'muffle-warning)) (cd:file-document path)) +xf8-edit-query+)))
    (if (listp r) r (list r))))

(defun test-xquery-reader-xf8-change-records ()
  "XF8 (internal record of 2026-12-03, decision of 2026-12-03): which edit each action makes and what its
   change record says, and that no XForms file edits a document any other
   way."
  (format t "~%--- XF8: the actions' edits and their change records ---~%")
  (loop for (label actions expected) in +xf8-cells+
        do (check (format nil "xf8 ~a" label) expected (xf8-run actions) :test #'equal))
  ;; XPath 1.0's data model, XForms 1.1's, has no two adjacent text nodes: an
  ;; action's edit merges them at once
  (loop for (label actions expected)
          in '(("a delete between two text nodes leaves one"
                "<xf:delete nodeset='d:c/comment()'/>" ("1" "tu"))
               ("a text node inserted beside another is one with it"
                "<xf:insert nodeset='d:a/text()' origin=\"instance('aux')/d:t/text()\"/>" ("1" "onetxt")))
        for path in '("d:c" "d:a")
        do (check (format nil "xf8 ~a" label) expected
                  (xf3c-run +xf8-model+
                            (format nil "<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'>~a</xf:action></xf:trigger>"
                                    actions)
                            (lambda (fm)
                              (xf:form-model-activate fm :label "go")
                              (list (xf1-value fm (format nil "count(~a/text())" path)) (xf1-value fm path))))
                  :test #'equal))
  (let ((files (loop for (name . plist) in (map-systems)
                     when (string= name "cl-xml-vocabularies-xforms")
                       append (remove-if-not (lambda (f) (search ".lisp" f)) (getf plist :files)))))
    (check "xf8 the XForms system's files are found" t (> (length files) 10))
    (check "xf8 no XForms file names an edit under DOM:APPLY-CHANGE" '()
           (loop for f in files
                 for edits = (xf8-edits-named f)
                 when edits collect (cons (relative f) edits))
           :test #'equal)
    (check "xf8 the layer's own file names them (control)" t
           (and (xf8-edits-named (merge-pathnames "src/dom/change.lisp" (project-root))) t))))
