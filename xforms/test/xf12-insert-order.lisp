;;;; xforms/test/xf12-insert-order.lisp — XF12 (internal record of 2026-12-04, decision of 2026-12-04): the
;;;; clones of one insert stand in the order they were cloned, after a location
;;;; and in a context as before a location. Each expected value is the
;;;; specifications', its sentence in the label; the census the cells were drawn
;;;; from is internal record of 2026-12-04.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf12-cells+
  '(;; XForms 1.1 Appendix B.8, its own data
    ("B.8 Copy Nodeset, the parent empty" "context='d:people' nodeset='d:person'" "$p/d:person" "d:people"
     "Jane Doe|John Doe|Joe Sixpack" ("Jane Doe" "John Doe" "Joe Sixpack"))
    ("B.8 Copy Nodeset, the parent not empty" "context='d:some' nodeset='d:person'" "$p/d:person" "d:some"
     "Ann|Jane Doe|John Doe|Joe Sixpack" ("Jane Doe" "John Doe" "Joe Sixpack"))
    ("two into an empty context" "context='d:people'" "$p/d:e[1], $p/d:e[2]" "d:people" "E|F" ("E" "F"))
    ("three into a context with children" "context='d:l'" "$p/d:e" "d:l" "E|F|G|1|2|3" ("E" "F" "G"))
    ("three after the first of a node-set" "nodeset='d:l/d:n' at='1'" "$p/d:e" "d:l" "1|E|F|G|2|3" ("E" "F" "G"))
    ("three after its middle" "nodeset='d:l/d:n' at='2'" "$p/d:e" "d:l" "1|2|E|F|G|3" ("E" "F" "G"))
    ("three after its last" "nodeset='d:l/d:n'" "$p/d:e" "d:l" "1|2|3|E|F|G" ("E" "F" "G"))
    ("three before its middle, as it was" "nodeset='d:l/d:n' at='2' position='before'" "$p/d:e" "d:l" "1|E|F|G|2|3" ("E" "F" "G"))
    ("the order the origin has, not the document's" "context='d:people'" "reverse($p/d:e)" "d:people" "G|F|E" ("G" "F" "E"))
    ("the node-set after itself" "nodeset='d:l/d:n'" "/d:r/d:l/d:n" "d:l" "1|2|3|1|2|3" ("1" "2" "3"))
    ;; text (XDM 3.1 §6.7.1: no two text nodes adjacent)
    ("text, an element, text, into text" "context='d:a'" "$p/d:t[1]/text(), $p/d:e[1], $p/d:t[2]/text()" "d:a" "x|E|yone" ("x" "E" "yone"))
    ("text, an element, text, after text" "nodeset='d:a/text()'" "$p/d:t[1]/text(), $p/d:e[1], $p/d:t[2]/text()" "d:a" "onex|E|y" ("onex" "E" "y"))
    ("an element, then two texts, between an element and text" "nodeset='d:m/d:n'" "$p/d:e[1], $p/d:t/text()" "d:m" "1|E|xytail" ("E" "xytail"))
    ("a text, then an element, between an element and text" "nodeset='d:m/d:n'" "$p/d:t[1]/text(), $p/d:e[1]" "d:m" "1|x|E|tail" ("x" "E"))
    ;; attributes: the parent's list, and no place among the children
    ("an attribute between two elements, into a context" "context='d:l'" "$p/d:e[1], $p/@k, $p/d:e[2]" "d:l" "E|F|1|2|3" ("E" "v" "F"))
    ("an attribute between two elements, after a node" "nodeset='d:l/d:n' at='1'" "$p/d:e[1], $p/@k, $p/d:e[2]" "d:l" "1|E|F|2|3" ("E" "F")))
  "XF12: (LABEL BINDING ORIGIN PARENT CHILDREN INSERTED): the strings of PARENT's
   children after the insert, and of the nodes reported inserted, in turn; $p is
   the prototypes' element.")

(defun xf12-model ()
  "The cells' data, xforms-insert's inserted-nodes (XForms 1.1 §4.4.1) written in d:o."
  "<xf:model id='m'><xf:instance><d:r><d:people/><d:some><d:person>Ann</d:person></d:some><d:l><d:n>1</d:n><d:n>2</d:n><d:n>3</d:n></d:l><d:a>one</d:a><d:m><d:n>1</d:n>tail</d:m><d:o/></d:r></xf:instance><xf:instance id='aux'><d:p k='v'><d:person>Jane Doe</d:person><d:person>John Doe</d:person><d:person>Joe Sixpack</d:person><d:e>E</d:e><d:e>F</d:e><d:e>G</d:e><d:t>x</d:t><d:t>y</d:t></d:p></xf:instance><xf:setvalue ev:event='xforms-insert' ref='/d:r/d:o' value=\"string-join(event('inserted-nodes'), '|')\"/></xf:model>")

(defun xf12-inserted (fm)
  "The batches' inserts in turn: (ITEM BEFORE), each a string, BEFORE NIL for none."
  (loop for b in (xf:form-model-changes fm)
        append (loop for (nil node before) in (getf b :inserted)
                     collect (list (nav:string-value node) (and before (nav:string-value before))))))

(defun test-xf12-order ()
  (loop for (label binding origin parent children inserted) in +xf12-cells+
        do (check (format nil "xf12 XForms 1.1 §10.3, \"inserted in the order they were cloned into their target locations\": ~a; xforms-insert and the batch in that order" label)
                  (list children (format nil "~{~a~^|~}" inserted) inserted)
                  (xf9-run (xf12-model)
                           (format nil "<xf:insert ~a origin=\"let $p := instance('aux') return (~a)\"/>" binding origin)
                           (lambda (fm)
                             (list (xf1-value fm (format nil "string-join(~a/node(), '|')" parent))
                                   (xf1-value fm "d:o")
                                   (mapcar #'first (xf12-inserted fm)))))
                  :test #'equal)))

(defun test-xf12-repeat ()
  (loop for (label at expected) in '(("after its first" "at='1'" ("1ABC2" "4" (("A" "1") ("B" "A") ("C" "B"))))
                                     ("after its last" "" ("12ABC" "5" (("A" "2") ("B" "A") ("C" "B"))))
                                     ("before its second" "at='2' position='before'" ("1ABC2" "4" (("A" "1") ("B" "A") ("C" "B")))))
        do (check (format nil "xf12 XForms 1.1 §9.3.3, \"the last node added by the insert\": three items ~a, the index the last's, each of the batch with the one before it" label)
                  expected
                  (xf3c-run "<xf:model id='m'><xf:instance><d:r><d:i>1</d:i><d:i>2</d:i></d:r></xf:instance><xf:instance id='aux'><d:p><d:i>A</d:i><d:i>B</d:i><d:i>C</d:i></d:p></xf:instance></xf:model>"
                            (format nil "<xf:repeat id='rep' nodeset='d:i'><xf:input ref='.'><xf:label>I</xf:label></xf:input></xf:repeat><xf:trigger><xf:label>go</xf:label><xf:insert ev:event='DOMActivate' nodeset='d:i' ~a origin=\"instance('aux')/d:i\"/></xf:trigger>" at)
                            (lambda (fm)
                              (xf:form-model-activate fm :label "go")
                              (list (xf1-value fm "string-join(d:i, '')") (xf1-value fm "index('rep')") (xf12-inserted fm))))
                  :test #'equal)))

(defun test-xf12-subtree-index ()
  "XForms 1.1 §9.3.3's insert rule when the items are inside the node inserted
   (a container with its items; a submission's instance replacement, §11.10,
   is such an insert): the index is the last item added. A repeat the insert
   creates inside a new item is initialized, not moved."
  (loop for (label instance aux repeat insert read expected)
          in '(("an empty repeat; a container of 2 items inserted"
                "<d:r><d:box/></d:r>" "<d:p><d:rows><d:i>A</d:i><d:i>B</d:i></d:rows></d:p>"
                "<xf:repeat id='rep' nodeset='d:box/d:rows/d:i'><xf:output ref='.'/></xf:repeat>"
                "<xf:insert ev:event='DOMActivate' context='d:box' origin=\"instance('aux')/d:rows\"/>"
                ("index('rep')" "count(d:box/d:rows/d:i)") ("2" "2"))
               ("a repeat of 1; a container of 2 more inserted after it"
                "<d:r><d:g><d:i>1</d:i></d:g></d:r>" "<d:p><d:g><d:i>A</d:i><d:i>B</d:i></d:g></d:p>"
                "<xf:repeat id='rep' nodeset='d:g/d:i'><xf:output ref='.'/></xf:repeat>"
                "<xf:insert ev:event='DOMActivate' nodeset='d:g' origin=\"instance('aux')/d:g\"/>"
                ("index('rep')" "count(d:g/d:i)") ("3" "3"))
               ("an outer item holding 2 inner items inserted: the outer index moves, the new inner repeat starts at 1"
                "<d:r><d:o><d:i>x</d:i></d:o></d:r>" "<d:p><d:o><d:i>A</d:i><d:i>B</d:i></d:o></d:p>"
                "<xf:repeat id='out' nodeset='d:o'><xf:repeat id='in' nodeset='d:i'><xf:output ref='.'/></xf:repeat></xf:repeat>"
                "<xf:insert ev:event='DOMActivate' nodeset='d:o' origin=\"instance('aux')/d:o\"/>"
                ("index('out')" "index('in')") ("2" "1")))
        do (check (format nil "xf12 XForms 1.1 §9.3.3, \"the last node added by the insert\", the items inside the node inserted: ~a" label)
                  expected
                  (xf3c-run (format nil "<xf:model id='m'><xf:instance>~a</xf:instance><xf:instance id='aux'>~a</xf:instance></xf:model>" instance aux)
                            (format nil "~a<xf:trigger><xf:label>go</xf:label>~a</xf:trigger>" repeat insert)
                            (lambda (fm)
                              (xf:form-model-activate fm :label "go")
                              (mapcar (lambda (x) (xf1-value fm x)) read)))
                  :test #'equal)))

(defun xf12-record (kind path content)
  (format nil "{\"kind\":\"~a\",\"path\":[~{~d~^,~}],\"content\":\"<content>~a</content>\",\"merge\":false}" kind path content))

(defun test-xf12-log ()
  "The change log's records of a multiple insert (internal record of 2026-12-04), and a client that
   applies them."
  (loop for (label instance place records text)
          in `(("into an element with text" "<d:r xmlns:d='urn:d'><d:a>one</d:a></d:r>" "context='d:a'"
                (,(xf12-record "insert-into-as-first" '(0 0) "x") ,(xf12-record "insert-after" '(0 0 0) "<!--c-->")
                 ,(xf12-record "insert-after" '(0 0 1) "y") "{\"kind\":\"merge-text\",\"path\":[0,0]}")
                "<d:r xmlns:d=\"urn:d\"><d:a>x<!--c-->yone</d:a></d:r>")
               ("after a node with none beside it" "<d:r xmlns:d='urn:d'><d:a/></d:r>" "nodeset='d:a'"
                (,(xf12-record "insert-after" '(0 0) "x") ,(xf12-record "insert-after" '(0 1) "<!--c-->")
                 ,(xf12-record "insert-after" '(0 2) "y"))
                "<d:r xmlns:d=\"urn:d\"><d:a/>x<!--c-->y</d:r>"))
        do (let ((replayed (xf11-replay instance '(nil)
                                        (xf11-form "<d:s><d:t>x</d:t><!--c--><d:t>y</d:t></d:s>" "" ""
                                                   (format nil "<xf:insert ~a origin=\"let $s := instance('aux') return ($s/d:t[1]/text(), $s/comment(), $s/d:t[2]/text())\"/>" place)))))
             (check (format nil "xf12 the change log, ~a: each clone after the one before it, the merge told last and where there is one; the client holds the document" label)
                    (list :edits text records)
                    (list (xf11-editors "VERDICT" replayed) (getf replayed :text) (getf replayed :records))
                    :test #'equal))))

(defun test-xquery-reader-xf12-insert-order ()
  "XF12 (internal record of 2026-12-04, decision of 2026-12-04)."
  (format t "~%--- XF12: the order of an insert's clones ---~%")
  (test-xf12-order)
  (test-xf12-repeat)
  (test-xf12-subtree-index)
  (test-xf12-log))
