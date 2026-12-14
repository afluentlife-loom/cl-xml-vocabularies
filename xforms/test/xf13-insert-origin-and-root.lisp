;;;; xforms/test/xf13-insert-origin-and-root.lisp — XF13 (internal record of 2026-12-04, decisions of 2026-12-04
;;;; and 1273): an insert's clones are copies of its origins as they stood before
;;;; the action, and of several elements at an instance's root element the last
;;;; stays. Each expected value is the specification's, its sentence in the
;;;; label; the census the cells were drawn from is
;;;; internal record of 2026-12-04.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf13-holds+
  '(;; $g holds $p holds the place; $s is another instance's element
    ("an element, then the parent, after a location" "nodeset='d:g/d:p/d:i[1]'" "$s/d:e, $p"
     "1|E|12|2" "p0 p0" ("E" "12"))
    ("the same before it" "nodeset='d:g/d:p/d:i[1]' position='before'" "$s/d:e, $p"
     "E|12|1|2" "p0 p0" ("E" "12"))
    ("then the parent's parent" "nodeset='d:g/d:p/d:i'" "$s/d:e, $g"
     "1|2|E|g12" "p0 p0" ("E" "g12"))
    ("the parent and its parent, before" "nodeset='d:g/d:p/d:i' position='before'" "$s/d:e, $p, $g"
     "1|E|12|g12|2" "p0 p0 p0" ("E" "12" "g12"))
    ("text, then the parent" "nodeset='d:g/d:p/d:i[1]'" "$s/d:t/text(), $p"
     "1|T|12|2" "p0 p0" ("T" "12"))
    ("an element, then the context itself" "context='d:g/d:p'" "$s/d:e, $p"
     "E|12|1|2" "p0 p0" ("E" "12"))
    ("then the context's parent, then text" "context='d:g/d:p'" "$s/d:e, $g, $s/d:t/text()"
     "E|g12|T|1|2" "p0 p0" ("E" "g12" "T"))
    ("an attribute, then the element it is written on" "context='d:g/d:p'" "$s/@k, $p"
     "12|1|2" "Z p0" ("Z" "12"))
    ("an attribute, then the one it is written over" "context='d:g/d:p'" "$s/@k, $p/@k"
     "1|2" "p0" nil)
    ("the parent first, as it was" "nodeset='d:g/d:p/d:i[1]'" "$p, $s/d:e"
     "1|12|E|2" "p0 p0" ("12" "E")))
  "XF13: (LABEL BINDING ORIGIN CHILDREN KS INSERTED): the strings of the children of
   the element the insert is in, the attributes k of each element d:p in document
   order, and the strings of the nodes reported inserted; NIL, not asked.")

(defun xf13-model ()
  "The cells' data, xforms-insert's inserted-nodes (XForms 1.1 §4.4.1) written in d:log."
  "<xf:model id='m'><xf:instance><d:r><d:g>g<d:p k='p0'><d:i>1</d:i><d:i>2</d:i></d:p></d:g></d:r></xf:instance><xf:instance id='aux'><d:s k='Z'><d:e>E</d:e><d:t>T</d:t><d:log/></d:s></xf:instance><xf:setvalue ev:event='xforms-insert' ref=\"instance('aux')/d:log\" value=\"string-join(event('inserted-nodes'), '|')\"/></xf:model>")

(defun test-xf13-holds ()
  (loop for (label binding origin children ks inserted) in +xf13-holds+
        do (check (format nil "xf13 XForms 1.1 §10.3, \"Each node in the origin node-set is cloned\", then inserted, so as it stood before: ~a" label)
                  (list children ks (and inserted (format nil "~{~a~^|~}" inserted)) inserted)
                  (xf9-run (xf13-model)
                           (format nil "<xf:insert ~a origin=\"let $s := instance('aux'), $g := /d:r/d:g, $p := $g/d:p return (~a)\"/>" binding origin)
                           (lambda (fm)
                             (list (xf1-value fm "string-join(d:g/d:p/node(), '|')")
                                   (xf1-value fm "string-join(//d:p/@k, ' ')")
                                   (and inserted (xf1-value fm "instance('aux')/d:log"))
                                   (and inserted (mapcar #'first (xf12-inserted fm))))))
                  :test #'equal))
  (check "xf13 the copy of a holding element has the names and prefixes it had"
         '("urn:q q:a" "urn:q q:i" "q")
         (xf9-run "<xf:model id='m'><xf:instance><d:r><q:a xmlns:q='urn:q'><q:i/></q:a></d:r></xf:instance><xf:instance id='aux'><d:s><d:e>E</d:e></d:s></xf:instance></xf:model>"
                  "<xf:insert nodeset='*/*' origin=\"(instance('aux')/d:e, /d:r/*)\"/>"
                  (lambda (fm)
                    (xf9-strings fm '("*/*[3] ! concat(namespace-uri(.), ' ', name(.))"
                                      "string-join(*/*[3]/* ! concat(namespace-uri(.), ' ', name(.)), '|')"
                                      "string-join(in-scope-prefixes(*/*[3])[. = 'q'], '|')"))))
         :test #'equal))

(defun test-xf13-holds-log ()
  "The change log's records of such an insert (internal record of 2026-12-04), and a client that applies
   them."
  (let ((replayed (xf11-replay "<d:r xmlns:d='urn:d'><d:a><d:i>1</d:i></d:a></d:r>" '(nil)
                               (xf11-form "<d:s><!--c--></d:s>" "" ""
                                          "<xf:insert nodeset='d:a/d:i' origin=\"(instance('aux')/comment(), /d:r/d:a)\"/>"))))
    (check "xf13 the change log: the holding element's record has it as it stood, no edit of the copy apart is told, and the client holds the document"
           (list :edits "<d:r xmlns:d=\"urn:d\"><d:a><d:i>1</d:i><!--c--><d:a><d:i>1</d:i></d:a></d:a></d:r>"
                 (list (xf12-record "insert-after" '(0 0 0) "<!--c-->")
                       (xf12-record "insert-after" '(0 0 1) "<d:a xmlns:d=\\\"urn:d\\\"><d:i>1</d:i></d:a>")))
           (list (xf11-editors "VERDICT" replayed) (getf replayed :text) (getf replayed :records))
           :test #'equal)))

(defparameter +xf13-root+
  '(("two elements" "nodeset='/d:r'" "$s/d:e[1], $s/d:e[2]" "e|F|" ("E" "F"))
    ("three, the position ignored" "nodeset='/d:r' position='before'" "$s/d:e" "e|G|" ("E" "F" "G"))
    ("by Appendix B.12's nodeset" "nodeset='.'" "$s/d:e" "e|G|" ("E" "F" "G"))
    ("text and an attribute among them have no place there" "nodeset='/d:r'"
     "$s/d:t/text(), $s/d:e[1], $s/@k, $s/d:e[2], $s/d:t/text()" "e|F|" ("E" "F"))
    ("the old root element's child, after another" "nodeset='/d:r'" "$s/d:e[1], /d:r/d:a" "a|1|c" ("E" "1"))
    ("the old root element itself, after another" "nodeset='/d:r'" "$s/d:e[1], /d:r" "r|01|r" ("E" "01"))
    ("an ID that only a replaced clone holds too is kept" "nodeset='/d:r'" "/d:r, /d:r/d:a" "a|1|c" ("01" "1"))
    ("one element, as it was" "nodeset='/d:r'" "$s/d:e[1]" "e|E|" ("E")))
  "XF13: (LABEL BINDING ORIGIN ROOT INSERTED): the root element's name, string and
   xml:id, and the strings of the nodes reported inserted.")

(defun test-xf13-root ()
  (loop for (label binding origin root inserted) in +xf13-root+
        do (check (format nil "xf13 XForms 1.1 §10.3, \"the instance root element is deleted before the cloned node is inserted\", so the last stays; one xforms-insert, of every clone inserted, and no xforms-delete (XForms 1.1 §4.4.2): ~a" label)
                  (list root (format nil "~{~a~^|~}" inserted) inserted '() '(("xforms-insert" "main")))
                  (xf9-run "<xf:model id='m'><xf:instance id='main'><d:r xml:id='r'>0<d:a xml:id='c'>1</d:a></d:r></xf:instance><xf:instance id='aux'><d:s k='Z'><d:e>E</d:e><d:e>F</d:e><d:e>G</d:e><d:t>T</d:t><d:log/></d:s></xf:instance><xf:setvalue ev:event='xforms-insert' ref=\"instance('aux')/d:log\" value=\"string-join(event('inserted-nodes'), '|')\"/></xf:model>"
                           (format nil "<xf:insert ~a origin=\"let $s := instance('aux') return (~a)\"/>" binding origin)
                           (lambda (fm)
                             (list (xf1-value fm "string-join((local-name(/*), /*, string(/*/@xml:id)), '|')")
                                   (xf1-value fm "instance('aux')/d:log")
                                   (mapcar #'first (xf12-inserted fm))
                                   (loop for b in (xf:form-model-changes fm) append (getf b :deleted))
                                   (remove-if-not (lambda (name) (member name '("xforms-insert" "xforms-delete") :test #'string=))
                                                  (xf:form-model-event-log fm) :key #'first))))
                  :test #'equal))
  (check "xf13 XForms 1.1 §10.3, the rebuild flag: a bind is evaluated over the last, and the next insert is into it"
         '("e" "Gcalculated")
         (xf9-run "<xf:model id='m'><xf:instance><d:r/></xf:instance><xf:instance id='aux'><d:s><d:e>E</d:e><d:e>F</d:e><d:e>G</d:e><d:i/></d:s></xf:instance><xf:bind nodeset='/d:e/d:i' calculate=\"'calculated'\"/></xf:model>"
                  "<xf:insert nodeset='/d:r' origin=\"instance('aux')/d:e\"/><xf:insert nodeset='/d:e/text()' origin=\"instance('aux')/d:i\"/>"
                  (lambda (fm) (xf9-strings fm '("local-name(/*)" "/*"))))
         :test #'equal))

(defun test-xf13-root-log ()
  "A client of the change log (internal record of 2026-12-04) after such an insert."
  (check "xf13 the change log, two elements at the root element: no record addresses a document's own child, the client fetches and holds the document"
         (list :fetch "<d:b xmlns:d=\"urn:d\">2</d:b>" '())
         (handler-case
             (let ((replayed (xf11-replay "<d:r xmlns:d='urn:d'><d:a>1</d:a><d:b>2</d:b></d:r>" '(nil "element(/1/1)")
                                          (xf11-form "<d:s/>" "" "" "<xf:insert nodeset='/d:r' origin=\"(/d:r/d:a, /d:r/d:b)\"/>"))))
               (list (xf11-editors "VERDICT" replayed) (getf replayed :text) (getf replayed :records)))
           (error (e) (list :error (type-of e))))
         :test #'equal))

(defun test-xquery-reader-xf13-insert-origin-and-root ()
  "XF13 (internal record of 2026-12-04, decisions of 2026-12-04 and 2026-12-04)."
  (format t "~%--- XF13: an insert's origins as they stood, and several at the root element ---~%")
  (test-xf13-holds)
  (test-xf13-holds-log)
  (test-xf13-root)
  (test-xf13-root-log))
