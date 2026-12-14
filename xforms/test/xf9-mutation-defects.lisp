;;;; xforms/test/xf9-mutation-defects.lisp — XF9 (internal record of 2026-12-03, decision of 2026-12-03):
;;;; what the XForms actions leave in the instance data where an edit of the
;;;; shared layer (DOM:APPLY-CHANGE) was right and the action round it was
;;;; not. Each expected value is XForms 1.1's, its sentence in the label; the
;;;; census the cells were drawn from is
;;;; internal record of 2026-12-03.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xf9-form (models actions)
  "A form of MODELS and one trigger, go, that runs ACTIONS."
  (xf1-form models
            (format nil "<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'>~a</xf:action></xf:trigger>"
                    actions)))

(defun xf9-run (models actions fn)
  "FN on the FormModel of MODELS once ACTIONS have run: its value, or the
   condition's type."
  (handler-case (let ((fm (xf:make-form-model (xf9-form models actions))))
                  (xf:form-model-activate fm :label "go")
                  (funcall fn fm))
    (error (e) (list :error (type-of e)))))

(defun xf9-strings (fm exprs)
  (mapcar (lambda (expr) (xf1-value fm expr)) exprs))

;;; ── delete (XForms 1.1 §10.4) ────────────────────────────────────────

(defparameter +xf9-delete-model+
  "<xf:model id='m'><xf:instance><d:r><d:a>one<!--k-->two<d:e/>three</d:a><d:b>x<!--k-->y</d:b><d:o/></d:r></xf:instance><xf:setvalue ev:event='xforms-delete' ref='d:o' value=\"string-join(event('deleted-nodes'), '|')\"/></xf:model>"
  "Text nodes with a comment and an element between them; xforms-delete's
   deleted-nodes (XForms 1.1 §4.4.2) written in d:o.")

(defparameter +xf9-delete-cells+
  '(("a comment and the text after it" "d:a/node()[position() = (2, 3)]"
     ("onethree" "2" "xy" "k|two"))
    ("a comment, then the text before it" "(d:a/comment(), d:a/text()[1])"
     ("twothree" "2" "xy" "k|one"))
    ("an element and the text after it" "d:a/node()[position() = (4, 5)]"
     ("onetwo" "2" "xy" "|three"))
    ("what is between text nodes: one is left" "d:a/(comment() | d:e)"
     ("onetwothree" "1" "xy" "k|"))
    ("every child" "d:a/node()" ("" "0" "xy" "one|k|two||three"))
    ("under two parents" "d:a/node()[position() = (2, 3)] | d:b/node()[position() = (2, 3)]"
     ("onethree" "2" "x" "k|two|k|y")))
  "XF9: (LABEL NODESET (A TEXTS-OF-A B DELETED)), \"each node in the Node Set
   Binding node-set is deleted\".")

(defun xf9-deleted (batches)
  "The strings of the nodes BATCHES report deleted, as deleted-nodes' are
   written above."
  (format nil "~{~a~^|~}" (loop for b in batches append (mapcar #'nav:string-value (getf b :deleted)))))

(defun test-xf9-delete ()
  (loop for (label nodeset expected) in +xf9-delete-cells+
        do (check (format nil "xf9 XForms 1.1 §10.4, one delete: ~a" label)
                  (append expected (last expected))
                  (xf9-run +xf9-delete-model+ (format nil "<xf:delete nodeset=\"~a\"/>" nodeset)
                           (lambda (fm)
                             (append (xf9-strings fm '("d:a" "count(d:a/text())" "d:b" "d:o"))
                                     (list (xf9-deleted (xf:form-model-changes fm))))))
                  :test #'equal)))

;;; ── setvalue (XForms 1.1 §10.2) ──────────────────────────────────────

(defparameter +xf9-setvalue-model+
  "<xf:model id='m'><xf:instance><d:r><d:a>one</d:a><d:b>x<d:e/>y</d:b><d:n/><d:o>-</d:o></d:r></xf:instance><xf:bind id='ka' nodeset='d:a' required='true()'/><xf:bind id='kb' nodeset='d:b'/><xf:bind nodeset='d:n' calculate='string-length(../d:a)'/></xf:model>"
  "An element whose content one property needs and another bind counts, and
   one with text on both sides of an element.")

(defun xf9-values (batches)
  "(BIND-KEY . STRING) of each value BATCHES report."
  (loop for b in batches
        append (loop for (key . node) in (getf b :values) collect (cons key (nav:string-value node)))))

(defun test-xf9-setvalue ()
  (loop for (door actions write)
          in '(("a literal" "<xf:setvalue ref='d:a/text()'/><xf:setvalue ref='d:o'>after</xf:setvalue>" nil)
               ("a value expression" "<xf:setvalue ref='d:a/text()' value=\"''\"/><xf:setvalue ref='d:o'>after</xf:setvalue>" nil)
               ("the user's input" "<xf:setvalue ref='d:o'>after</xf:setvalue>" t))
        do (flet ((answer (fm)
                    (when write (xf:form-model-input fm (first (xf:form-model-eval fm "d:a/text()")) ""))
                    (list (xf9-strings fm '("count(d:a/node())" "d:n" "d:o"))
                          (xf1-state fm "d:a" :valid)
                          (and (member '("ka" . "") (xf9-values (xf:form-model-changes fm)) :test #'equal) t))))
             (check (format nil "xf9 XForms 1.1 §10.2, \"the text node is eliminated if the new value is the empty string\", by ~a: no child, what reads it recomputed, the action after it run, the required element invalid, the batch's value the element's" door)
                    '(("0" "0" "after") (nil) t)
                    (xf9-run +xf9-setvalue-model+ actions #'answer)
                    :test #'equal)))
  (check "xf9 XForms 1.1 §10.2, a text node beside an element eliminated: the others stay" '("y" "1" "1")
         (xf9-run +xf9-setvalue-model+ "<xf:setvalue ref='d:b/text()[1]'/>"
                  (lambda (fm) (xf9-strings fm '("d:b" "count(d:b/text())" "count(d:b/d:e)"))))
         :test #'equal))

;;; ── insert and xsd:ID (XForms 1.1 §10.3) ─────────────────────────────

(defparameter +xf9-id-schema+
  "<xs:schema targetNamespace='urn:intel-xf2-data' elementFormDefault='qualified'><xs:element name='s'><xs:complexType><xs:sequence><xs:element name='u' maxOccurs='unbounded'><xs:complexType><xs:sequence><xs:element name='w' type='xs:ID' minOccurs='0'/></xs:sequence><xs:attribute name='own'><xs:simpleType><xs:restriction base='xs:ID'><xs:maxLength value='20'/></xs:restriction></xs:simpleType></xs:attribute><xs:attribute name='ids'><xs:simpleType><xs:list itemType='xs:ID'/></xs:simpleType></xs:attribute><xs:attribute name='v' type='xs:string'/></xs:complexType></xs:element></xs:sequence></xs:complexType></xs:element></xs:schema>"
  "An attribute of a type derived from xs:ID, one that is a list of them, an
   element's content, and a string.")

(defparameter +xf9-insert-cells+
  `(("xml:id, the default origin: a, then a-1 and a-2"
     "<d:i xml:id='a'>x</d:i>" "" "<xf:insert nodeset='d:i'/><xf:insert nodeset='d:i'/>"
     (("string-join(d:i/@xml:id, ' ')" "a a-1 a-2") ("string-join(d:i, '')" "xxx")))
    ("xml:id, deep in the clone, each its own; a number in use passed over"
     "<d:i xml:id='a'><d:k xml:id='b-1'/></d:i><d:o xml:id='b-2'/>" "" "<xf:insert nodeset='d:i'/>"
     (("string-join(//@xml:id, ' ')" "a b-1 a-1 b-3 b-2")))
    ("xml:id, two origins; a new value is none the other clone holds"
     "<d:i xml:id='a'/><d:i xml:id='a-1'/>" "" "<xf:insert nodeset='d:i' origin='d:i'/>"
     (("string(count(distinct-values(//@xml:id)))" "4") ("string-join(d:i[position() = (1, 2)]/@xml:id, ' ')" "a a-1")))
    ("xml:id, an attribute over the one there, \"the existing attribute value is updated\""
     "<d:i xml:id='a'/><d:o xml:id='o'/>" "" "<xf:insert context='d:o' origin='../d:i/@xml:id'/>"
     (("string-join(//@xml:id, ' ')" "a a-1")))
    ("xml:id, the prototype in another instance keeps its value"
     "<d:i xml:id='a'/>" "" "<xf:insert nodeset='d:i' origin=\"instance('aux')/d:p\"/>"
     (("string(d:p/@xml:id)" "p-1") ("string(instance('aux')/d:p/@xml:id)" "p")))
    ("xml:id, the root replaced by its own copy: the one holder gone, the value as it was; one another model's instance holds, not"
     "<d:i xml:id='a'/><d:o xml:id='far'/>" "" "<xf:insert nodeset='/d:r'/>"
     (("string-join(//@xml:id, ' ')" "a far-1")))
    ("an attribute named id that nothing types is a copy, as all else is"
     "<d:i id='a' v='1'>x</d:i>" "" "<xf:insert nodeset='d:i'/>"
     (("string-join(d:i/@id, ' ')" "a a") ("string-join(d:i/@v, ' ')" "1 1")))
    ("the type property, as it holds where the clone is: its prototype is in no bind"
     "<d:i id='k'/>" "<xf:bind nodeset='d:i'><xf:bind nodeset='@id' type='xs:ID'/></xf:bind>"
     "<xf:insert nodeset='d:i' origin=\"instance('aux')/d:i\"/><xf:insert nodeset='d:i' origin=\"instance('aux')/d:i\"/>"
     (("string-join(d:i/@id, ' ')" "k n n-1")))
    ("the type property that does not hold there: a copy"
     "<d:i id='k'/><d:o/>" "<xf:bind nodeset='d:i/@id' type='xs:ID'/>" "<xf:insert context='d:o' origin='../d:i'/>"
     (("string-join(//@id, ' ')" "k k")))
    ("the type property, XForms' own ID (XForms 1.1 §5.2.1): no content, no ID"
     "<d:i id='k'/><d:i id=''/>" "<xf:bind nodeset='d:i/@id' type='xf:ID'/>" "<xf:insert nodeset='d:i'/><xf:insert nodeset='d:i' origin='../d:r/d:i[1]'/>"
     (("string-join(d:i/@id, ' ')" "k   k-1")))
    ("xsi:type, an element's content"
     "<d:i><d:k xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xsi:type='xs:ID'>a</d:k></d:i>" "" "<xf:insert nodeset='d:i'/>"
     (("string-join(//d:k, ' ')" "a a-1")))
    ("the schema: a derived type, a list, an element's content; a string is a copy"
     "<d:s><d:u own='a' ids='b c' v='v'><d:w>e</d:w></d:u></d:s>" :schema "<xf:insert nodeset='d:s/d:u'/>"
     (("string-join(d:s/d:u[1]/(@own, @ids, @v, d:w), '|')" "a|b c|v|e")
      ("string-join(d:s/d:u[2]/(@own, @ids, @v, d:w), '|')" "a-1|b-1 c-1|v|e-1")))
    ;; what named the old ID
    ("the old ID names the original alone: id(), a bind by it, an IDREF the clone carries"
     "<d:i xml:id='a' ref='a' n='0'/>" "<xf:bind nodeset=\"id('a')/@n\" calculate='count(/d:r/d:i)'/>" "<xf:insert nodeset='d:i'/>"
     (("string(count(id('a')))" "1") ("string-join(d:i/@n, ' ')" "2 1")
      ("string-join(d:i/@ref, ' ')" "a a") ("string(id(d:i[2]/@ref)/@n)" "2"))))
  "XF9: (LABEL DATA BINDS ACTIONS ((EXPR VALUE) …)), BINDS :SCHEMA for
   +XF9-ID-SCHEMA+.")

(defun xf9-insert-model (data binds)
  "A model of DATA and BINDS with a prototypes instance, and a second model
   whose instance holds the ID far."
  (format nil "<xf:model id='m'>~a<xf:instance><d:r>~a</d:r></xf:instance><xf:instance id='aux'><d:s0><d:p xml:id='p'/><d:i id='n'/></d:s0></xf:instance>~a</xf:model><xf:model id='m2'><xf:instance><d:t xml:id='far'/></xf:instance></xf:model>"
          (if (eq binds :schema) +xf9-id-schema+ "") data (if (eq binds :schema) "" binds)))

(defun test-xf9-insert-ids ()
  (loop for (label data binds actions probes) in +xf9-insert-cells+
        do (check (format nil "xf9 XForms 1.1 §10.3, \"the contents of nodes of type xsd:ID are modified to remain as unique values\": ~a" label)
                  (mapcar #'second probes)
                  (xf9-run (xf9-insert-model data binds) actions
                           (lambda (fm) (xf9-strings fm (mapcar #'first probes))))
                  :test #'equal))
  (check "xf9 XForms 1.1 §4.4.1: inserted-nodes hold the new value when xforms-insert is dispatched" "a-1"
         (xf9-run "<xf:model id='m'><xf:instance><d:r><d:i xml:id='a'/><d:seen/></d:r></xf:instance><xf:setvalue ev:event='xforms-insert' ref='/d:r/d:seen' value=\"event('inserted-nodes')/@xml:id\"/></xf:model>"
                  "<xf:insert nodeset='d:i'/>"
                  (lambda (fm) (xf1-value fm "d:seen")))
         :test #'equal)
  (check "xf9 a clone's new ID is the insert's: the batch reports the node inserted, the value in it, and no value written"
         '(() ("a-1"))
         (xf9-run (xf9-insert-model "<d:i xml:id='a'/>" "") "<xf:insert nodeset='d:i'/>"
                  (lambda (fm)
                    (let ((b (car (last (xf:form-model-changes fm)))))
                      (list (xf9-values (list b))
                            (loop for (nil node) in (getf b :inserted)
                                  append (mapcar #'nav:string-value (nav:attributes node)))))))
         :test #'equal))

(defun test-xquery-reader-xf9-mutation-defects ()
  "XF9 (internal record of 2026-12-03, decision of 2026-12-03): the XForms actions whose edit was right and
   whose report, order or missing rule was not."
  (format t "~%--- XF9: the actions round the shared edits ---~%")
  (test-xf9-delete)
  (test-xf9-setvalue)
  (test-xf9-insert-ids))
