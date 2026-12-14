;;;; xforms/test/xf14-root-comment-insert.lisp — XF14 (internal record of 2026-12-04, decision of 2026-12-04): an
;;;; insert beside an instance's root element. An element inserted at a comment or a
;;;; processing instruction beside it deletes the root element and goes in beside
;;;; that node, which stays. Each expected value is XForms 1.1 §10.3's, its sentence in
;;;; the label; the census the cells were drawn from is
;;;; internal record of 2026-12-04.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf14-aux+
  "<d:s><d:e>E</d:e><d:e>F</d:e><d:e>G</d:e><!--C--><?pi D?><d:t>T</d:t><d:log/></d:s>"
  "The origins' instance; xforms-insert's inserted-nodes (XForms 1.1 §4.4.1) is written in d:log.")

(defun xf14-run (document action fn)
  "FN on the FormModel whose default instance is the host's DOCUMENT, a text, once
   ACTION has run: its value, or the condition's type. Only a host's document has
   nodes beside its root element: inline data is copied as the element alone."
  (handler-case
      (let ((fm (xf:make-form-model
                 (xf11-form +xf14-aux+
                            "<xf:setvalue ev:event='xforms-insert' ref=\"instance('aux')/d:log\" value=\"string-join(event('inserted-nodes'), '|')\"/>"
                            ""
                            (format nil "<xf:insert ~a/>" action))
                 :instance-documents
                 (list (cons nil (nav:pd-from-scaffold (nav:parse-xml (coerce document '(simple-array character (*))))))))))
        (xf:form-model-activate fm :label "go")
        (funcall fn fm))
    (error (e) (list :error (type-of e)))))

(defun xf14-answer (fm)
  "The instance root node's children (a comment's name empty), inserted-nodes, the
   batches' inserts and deletes."
  (list (xf1-value fm "string-join(/node()/concat(local-name(.), ':', string(.)), '|')")
        (xf1-value fm "instance('aux')/d:log")
        (mapcar #'first (xf12-inserted fm))
        (loop for b in (xf:form-model-changes fm) append (getf b :deleted))))

(defparameter +xf14-hosted+
  "<!--a--><d:r xmlns:d='urn:d' k='r0'>r<d:a>1</d:a></d:r><!--b-->"
  "A host's document with a comment on each side of the root element.")

(defparameter +xf14-beside+
  '(("after the comment after it" "nodeset='/comment()[2]'" "$s/d:e[1]" ":a|:b|e:E" ("E"))
    ("before the comment after it" "nodeset='/comment()[2]' position='before'" "$s/d:e[1]" ":a|e:E|:b" ("E"))
    ("after the comment before it" "nodeset='/comment()[1]'" "$s/d:e[1]" ":a|e:E|:b" ("E"))
    ("before the comment before it" "nodeset='/comment()[1]' position='before'" "$s/d:e[1]" "e:E|:a|:b" ("E"))
    ("two, each in the place of the one before it" "nodeset='/comment()[2]'" "$s/d:e[position() &lt; 3]" ":a|:b|e:F" ("E" "F"))
    ("three after the comment after it, the last stays" "nodeset='/comment()[2]'" "$s/d:e" ":a|:b|e:G" ("E" "F" "G"))
    ("three before the comment before it" "nodeset='/comment()[1]' position='before'" "$s/d:e" "e:G|:a|:b" ("E" "F" "G"))
    ("text among them has no place there" "nodeset='/comment()[2]'" "$s/d:t/text(), $s/d:e[1], $s/d:t/text()" ":a|:b|e:E" ("E")))
  "XF14: (LABEL BINDING ORIGIN CHILDREN INSERTED) of +XF14-HOSTED+.")

(defun test-xf14-beside ()
  (loop for (label binding origin children inserted) in +xf14-beside+
        do (check (format nil "xf14 XForms 1.1 §10.3, \"the instance root element is deleted before the cloned node is inserted at the target location\", beside the node given, which stays; one xforms-insert of every clone and no deleted node: an element at a comment beside the root element, ~a" label)
                  (list children (format nil "~{~a~^|~}" inserted) inserted '())
                  (xf14-run +xf14-hosted+
                            (format nil "~a origin=\"let $s := instance('aux') return (~a)\"" binding origin)
                            #'xf14-answer)
                  :test #'equal))
  (check "xf14 XForms 1.1 §10.3: an element at a processing instruction before the root element goes after it, in the root element's place"
         '("p:x|e:E|:k" "E" ("E") ())
         (xf14-run "<?p x?><d:r xmlns:d='urn:d'/><!--k-->" "nodeset='/processing-instruction()' origin=\"instance('aux')/d:e[1]\""
                   #'xf14-answer)
         :test #'equal))

(defparameter +xf14-root+
  '(("a comment, after the root element" :bare "nodeset='/d:r'" "$s/comment()" "r:r1|:C" ("C"))
    ("the same, position before ignored there" :bare "nodeset='/d:r' position='before'" "$s/comment()" "r:r1|:C" ("C"))
    ("a processing instruction, then a comment, in the order cloned" :bare "nodeset='/d:r'"
     "$s/processing-instruction(), $s/comment()" "r:r1|pi:D|:C" ("D" "C"))
    ("a comment, then an element, which deletes the root element and goes in after the comment" :bare "nodeset='/d:r'"
     "$s/comment(), $s/d:e[1]" ":C|e:E" ("C" "E"))
    ("an element, a comment, an element: the last stays, after the comment" :bare "nodeset='/d:r'"
     "$s/d:e[1], $s/comment(), $s/d:e[2]" ":C|e:F" ("E" "C" "F"))
    ("text among them has no place there" :bare "nodeset='/d:r'" "$s/d:t/text(), $s/comment()" "r:r1|:C" ("C"))
    ("a comment at the root element of a host's document, next to it" :hosted "nodeset='/d:r'" "$s/comment()"
     ":a|r:r1|:C|:b" ("C"))
    ("a comment and an element at a comment after the root element" :hosted "nodeset='/comment()[2]'"
     "$s/comment(), $s/d:e[1]" ":a|:b|:C|e:E" ("C" "E"))
    ("a comment before a comment before the root element" :hosted "nodeset='/comment()[1]' position='before'"
     "$s/comment()" ":C|:a|r:r1|:b" ("C")))
  "XF14: (LABEL DOCUMENT BINDING ORIGIN CHILDREN INSERTED), DOCUMENT :BARE (the root
   element alone) or :HOSTED (+XF14-HOSTED+).")

(defun test-xf14-root ()
  (loop for (label document binding origin children inserted) in +xf14-root+
        do (check (format nil "xf14 decision of 2026-12-04: a comment or processing instruction at the root element goes after it (XForms 1.1 §10.3 ignores position there and names no side); elsewhere \"immediately before or after the insert location node\", \"in the order they were cloned\": ~a" label)
                  (list children (format nil "~{~a~^|~}" inserted) inserted '())
                  (xf14-run (if (eq document :hosted) +xf14-hosted+ "<d:r xmlns:d='urn:d' k='r0'>r<d:a>1</d:a></d:r>")
                            (format nil "~a origin=\"let $s := instance('aux') return (~a)\"" binding origin)
                            #'xf14-answer)
                  :test #'equal)))

(defun test-xf14-log ()
  "A client of the change log (internal record of 2026-12-04) after such an insert: the deletion and
   the insertion address no child of a document node, so it fetches."
  (loop for (label action text)
          in '(("an element after the comment after the root element"
                "<xf:insert nodeset='/comment()[2]' origin=\"instance('aux')/d:e[1]\"/>"
                "<!--a--><!--b--><d:e xmlns:d=\"urn:d\" xmlns:ev=\"http://www.w3.org/2001/xml-events\" xmlns:h=\"http://www.w3.org/1999/xhtml\" xmlns:xf=\"http://www.w3.org/2002/xforms\" xmlns:xs=\"http://www.w3.org/2001/XMLSchema\">E</d:e>")
               ("a comment at the root element"
                "<xf:insert nodeset='/d:r' origin=\"instance('aux')/comment()\"/>"
                "<!--a--><d:r xmlns:d=\"urn:d\" k=\"r0\">r<d:a>1</d:a></d:r><!--C--><!--b-->"))
        do (check (format nil "xf14 the change log, ~a: the client fetches and holds the document, the form's data still" label)
                  (list :fetch t text '())
                  (handler-case
                      (multiple-value-bind (replayed kept)
                          (xf11-replay +xf14-hosted+ '(nil "element(/1)" "xpointer(/comment()[2])") (xf11-form +xf14-aux+ "" "" action))
                        (list (xf11-editors "VERDICT" replayed) kept (getf replayed :text) (getf replayed :wrong)))
                    (error (e) (list :error (type-of e))))
                  :test #'equal)))

(defun test-xquery-reader-xf14-root-comment-insert ()
  "XF14 (internal record of 2026-12-04, decision of 2026-12-04)."
  (format t "~%--- XF14: an insert beside an instance's root element ---~%")
  (test-xf14-beside)
  (test-xf14-root)
  (test-xf14-log))
