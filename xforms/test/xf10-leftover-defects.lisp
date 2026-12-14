;;;; xforms/test/xf10-leftover-defects.lisp — XF10 (internal record of 2026-12-04, decision of 2026-12-04):
;;;; what internal record of 2026-12-03 found and left. Each expected value is the
;;;; specifications', its sentence in the label; the census the cells were
;;;; drawn from is internal record of 2026-12-04 and
;;;; census-ids.lisp.

(in-package #:cl-xml-vocabularies-xforms/test)

;;; ── setvalue on a text node (XForms 1.1 §10.2, §4.3.2) ───────────────

(defparameter +xf10-setvalue-model+
  "<xf:model id='m'><xf:instance><d:r><d:a>one</d:a><d:n/><d:t/><d:c>-</d:c><d:m>x<d:e/>y</d:m></d:r></xf:instance><xf:bind id='ka' nodeset='d:a' constraint='string-length(.) &lt; 5'/><xf:bind id='kn' nodeset='d:n' calculate='string-length(../d:a)'/><xf:bind id='kt' nodeset='d:t' calculate=\"concat(../d:n, ../d:m)\"/><xf:bind id='kc' nodeset='d:c' relevant=\"../d:a = 'one'\"/></xf:model>"
  "An element read by its own constraint, a calculate, another through that
   one, and another node's relevant; and one with text on both sides of an
   element.")

(defun test-xf10-setvalue ()
  (flet ((answer (fm)
           (list (xf9-strings fm '("d:a" "d:n" "d:t"))
                 (xf1-state fm "d:a" :valid) (xf1-state fm "d:c" :relevant)
                 (remove-duplicates (xf9-values (xf:form-model-changes fm)) :test #'equal :from-end t))))
    (loop with expected = '(("longer" "6" "6xy") (nil) (nil) (("ka" . "longer") ("kn" . "6") ("kt" . "6xy")))
          for (door actions write)
            in '(("a literal" "<xf:setvalue ref='d:a/text()'>longer</xf:setvalue>" nil)
                 ("a value expression" "<xf:setvalue ref='d:a/text()' value=\"concat('long', 'er')\"/>" nil)
                 ("the user's input" "" t))
          do (check (format nil "xf10 XForms 1.1 §4.3.2, \"whose values may have been changed\": a text node's element is, by ~a — its constraint, a calculate, one through that, another node's relevant, and the batch's values" door)
                    expected
                    (xf9-run +xf10-setvalue-model+ actions
                             (lambda (fm)
                               (when write (xf:form-model-input fm (first (xf:form-model-eval fm "d:a/text()")) "longer"))
                               ;; the text node's own entry has no bind
                               (let ((got (answer fm)))
                                 (append (butlast got) (list (remove nil (car (last got)) :key #'car))))))
                    :test #'equal)))
  (check "xf10 XForms 1.1 §10.2: one text node of several, what reads the element recomputed" '("xz" "3xz")
         (xf9-run +xf10-setvalue-model+ "<xf:setvalue ref='d:m/text()[2]'>z</xf:setvalue>"
                  (lambda (fm) (xf9-strings fm '("d:m" "d:t"))))
         :test #'equal)
  (check "xf10 the feed's line of a control bound to the element, by its text node written as by itself" '(t t)
         (loop for target in '("d:a/text()" "d:a")
               collect (xf3c-run +xf10-setvalue-model+
                                 (format nil "<xf:input id='ia' ref='d:a'><xf:label>A</xf:label></xf:input><xf:trigger><xf:label>go</xf:label><xf:setvalue ev:event='DOMActivate' ref='~a'>longer</xf:setvalue></xf:trigger>" target)
                                 (lambda (fm)
                                   (xf:form-model-activate fm :label "go")
                                   (and (member "ia value longer"
                                                (loop for b in (xf:form-model-changes fm) append (xf:feed-batch-lines fm b))
                                                :test #'string=)
                                        t))))
         :test #'equal)
  (check "xf10 one edit, one change record: the element's entry has none" '((:value :text :replace-value) (:value "d:a"))
         (mapcar (lambda (entry) (subseq entry 0 (min 3 (length entry))))
                 (xf8-run "<xf:setvalue ref='d:a/text()'>two</xf:setvalue>"))
         :test #'equal))

;;; ── text nodes inserted together (XForms 1.1 §10.3, XDM 3.1 §6.7.1) ──

(defparameter +xf10-insert-cells+
  '(("two before a text node" "nodeset='d:a/text()' position='before'" "$t[1], $t[2]" "d:a" ("xyone" "1") ("xyone"))
    ("three before one" "nodeset='d:a/text()' position='before'" "$t" "d:a" ("xyzone" "1") ("xyzone"))
    ("two after one" "nodeset='d:a/text()'" "$t[1], $t[2]" "d:a" ("onexy" "1") ("onexy"))
    ("two into an element with text" "context='d:a'" "$t[1], $t[2]" "d:a" ("xyone" "1") ("xyone"))
    ("two into an empty element" "context='d:b'" "$t[1], $t[2]" "d:b" ("xy" "1") ("xy"))
    ("two after an element with text after it" "nodeset='d:c/d:e'" "$t[1], $t[2]" "d:c" ("exywf" "1") ("xyw"))
    ("two before an element with text before it" "nodeset='d:c/d:f' position='before'" "$t[1], $t[2]" "d:c" ("ewxyf" "1") ("wxy"))
    ("an attribute between them, into an element" "context='d:b'" "$t[1], $p/@k, $t[2]" "d:b" ("xy" "1") ("xy" "v"))
    ("a text node, an element and a text node before one" "nodeset='d:a/text()' position='before'" "$t[1], $p/d:g, $t[2]" "d:a"
     ("xgyone" "2") ("x" "g" "yone"))
    ("a text node and a comment before one" "nodeset='d:a/text()' position='before'" "$t[1], $p/comment()" "d:a"
     ("xone" "2") ("x" "k")))
  "XF10: (LABEL BINDING CLONES PARENT (STRING TEXT-NODES) INSERTED): the
   PARENT's string and its count of text nodes after the insert, and the
   strings of the nodes reported inserted; $p is the prototypes' element and $t
   its three text nodes x, y and z.")

(defun test-xf10-insert ()
  (loop for (label binding clones parent expected inserted) in +xf10-insert-cells+
        do (check (format nil "xf10 XForms 1.1 §10.3, \"inserted in the order they were cloned\", XDM 3.1 §6.7.1, no two text nodes adjacent: ~a; xforms-insert and the batch name each node once" label)
                  (list expected (format nil "~{~a~^|~}" inserted) inserted)
                  (xf9-run "<xf:model id='m'><xf:instance><d:r><d:a>one</d:a><d:b/><d:c><d:e>e</d:e>w<d:f>f</d:f></d:c><d:o/></d:r></xf:instance><xf:instance id='aux'><d:p k='v'><!--k--><d:t>x</d:t><d:t>y</d:t><d:t>z</d:t><d:g>g</d:g></d:p></xf:instance><xf:setvalue ev:event='xforms-insert' ref='/d:r/d:o' value=\"string-join(event('inserted-nodes'), '|')\"/></xf:model>"
                           (format nil "<xf:insert ~a origin=\"let $p := instance('aux'), $t := $p/d:t/text() return (~a)\"/>" binding clones)
                           (lambda (fm)
                             (list (xf9-strings fm (list parent (format nil "count(~a/text())" parent)))
                                   (xf1-value fm "d:o")
                                   (loop for b in (xf:form-model-changes fm)
                                         append (loop for (nil node) in (getf b :inserted) collect (nav:string-value node))))))
                  :test #'equal)))

;;; ── id() and the schema (XForms 1.1 §7.10.3) ─────────────────────────

(defparameter +xf10-id-cells+
  '(("an attribute of a derived type, a list of one, an element's content; a list of two and a string name nothing"
     "<d:s><d:u own='a' v='1'/><d:u ids='b' v='2'/><d:u><d:w>c</d:w></d:u><d:u ids='d e' v='f'/></d:s>" "" ""
     (("string(id('a')/@v)" "1") ("string(id('b')/@v)" "2") ("local-name(id('c'))" "w") ("string(count(id('d e f')))" "0")
      ("string-join(id('b a')/@v, ' ')" "1 2")))
    ("white space round the value" "<d:s><d:u own=' a '/></d:s>" "" "" (("string(count(id('a')))" "1")))
    ("at construction, in a calculate and in a bind's node-set"
     "<d:s><d:u own='a' v='1'/><d:u own='b' v='1'/></d:s>"
     "<xf:bind nodeset='d:o' calculate=\"id('a')/@v\"/><xf:bind nodeset=\"id('b')/@v\" calculate=\"'2'\"/>" ""
     (("string(d:o)" "1") ("string-join(//@v, ' ')" "1 2")))
    ("between an action's edits: a value written"
     "<d:s><d:u own='a'/></d:s>" ""
     "<xf:setvalue ref='//d:u/@own'>n</xf:setvalue><xf:setvalue ref='/d:r/d:o' value=\"concat(count(id('a')), count(id('n')))\"/>"
     (("string(d:o)" "01")))
    ("between an action's edits: a node deleted"
     "<d:s><d:u own='a'/><d:u own='b'/></d:s>" ""
     "<xf:delete nodeset='//d:u[1]'/><xf:setvalue ref='/d:r/d:o' value=\"concat(count(id('a')), count(id('b')))\"/>"
     (("string(d:o)" "01")))
    ("after an insert: the original alone by the old value, the clone by its own"
     "<d:s><d:u own='a' v='1'/></d:s>" ""
     "<xf:insert nodeset='//d:u'/><xf:setvalue ref='/d:r/d:o' value=\"concat(count(id('a')), count(id('a-1')), count(id('a') except //d:u[1]))\"/>"
     (("string(d:o)" "110") ("string-join(//@own, ' ')" "a a-1")))
    ("a bind by id() that types a clone: the clone is judged before it is asked which of its values are IDs"
     "<d:s><d:u own='a' v='1'/></d:s><d:i xml:id='p'/>" "<xf:bind nodeset=\"id('k')/@v\" type='xs:ID'/>"
     "<xf:insert nodeset='//d:u' origin=\"instance('aux')/d:u\"/>"
     (("string-join(//@own, ' ')" "a k") ("string-join(//@v, ' ')" "1 p-1")))
    ("an xml:id and the type property on one element, both its IDs; XForms' own ID"
     "<d:i xml:id='a' k='b'/><d:i l='c'/>" "<xf:bind nodeset='d:i/@k' type='xs:ID'/><xf:bind nodeset='d:i/@l' type='xf:ID'/>" ""
     (("string(count(id('a')))" "1") ("string(count(id('b')))" "1") ("string(count(id('c')))" "1"))))
  "XF10: (LABEL DATA BINDS ACTIONS ((EXPR VALUE) …)) under +XF9-ID-SCHEMA+,
   beside a prototype, instance('aux')/d:u, that no declaration judges.")

(defun test-xf10-ids ()
  (loop for (label data binds actions probes) in +xf10-id-cells+
        do (check (format nil "xf10 XForms 1.1 §7.10.3, id(), \"assigned the type … xsd:ID or any type derived from xsd:ID by an XML schema, or the type model item property\": ~a" label)
                  (mapcar #'second probes)
                  (xf9-run (format nil "<xf:model id='m'>~a<xf:instance><d:r>~a<d:o/></d:r></xf:instance><xf:instance id='aux'><d:p><d:u own='k' v='p'/></d:p></xf:instance>~a</xf:model>"
                                   +xf9-id-schema+ data binds)
                           actions
                           (lambda (fm) (xf9-strings fm (mapcar #'first probes))))
                  :test #'equal)))

(defun test-xquery-reader-xf10-leftover-defects ()
  "XF10 (internal record of 2026-12-04, decision of 2026-12-04): a text node written, text nodes inserted
   together, and an ID by the schema."
  (format t "~%--- XF10: what internal record of 2026-12-03 left ---~%")
  (test-xf10-setvalue)
  (test-xf10-insert)
  (test-xf10-ids))
