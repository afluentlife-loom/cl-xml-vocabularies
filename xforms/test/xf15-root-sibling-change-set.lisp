;;;; xforms/test/xf15-root-sibling-change-set.lisp — XF15 (internal record of 2026-12-05, decision of 2026-12-04): an
;;;; insert that changes only the instance root node's children beside the root
;;;; element — comments and processing instructions, XForms 1.1 §10.3 — is told by
;;;; the change log as a root replacement is: every include of the root element or
;;;; in it to be fetched again, the include of the whole document among them (its
;;;; items the document's children, XInclude 1.0 §4.2.1). Until internal record of 2026-12-05 the set
;;;; touched none. The judge is the engine's own, REPLAY (internal record of 2026-12-04's XF11 helpers);
;;;; the census the cells were drawn from is
;;;; internal record of 2026-12-05.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf15-aux+
  "<d:s><d:e>E</d:e><d:w> </d:w><!--C1--><!--C2--><?p1 D1?><d:t>T</d:t></d:s>"
  "The origins' instance.")

(defparameter +xf15-bare+ "<d:r xmlns:d='urn:d' k='r0'>r<d:a>1</d:a></d:r>"
  "Inline data's shape: the document element alone.")

(defparameter +xf15-hosted+ "<!--a--><?p x?><d:r xmlns:d='urn:d' k='r0'>r<d:a>1</d:a></d:r><!--b--><?q y?>"
  "A host's document with a comment and a processing instruction on each side of the root element.")

(defparameter +xf15-cells+
  '(("a comment at the root element, inline data" :bare
     "<xf:insert nodeset='/d:r' origin=\"instance('aux')/comment()[1]\"/>" :fetch 3 0)
    ("a processing instruction before the comment before the root element" :hosted
     "<xf:insert nodeset='/comment()[1]' position='before' origin=\"instance('aux')/processing-instruction()\"/>" :fetch 3 0)
    ("two comments and a processing instruction, whitespace text among them ignored, after the comment after it" :hosted
     "<xf:insert nodeset='/comment()[2]' origin=\"(instance('aux')/comment()[1], instance('aux')/d:w/text(), instance('aux')/processing-instruction(), instance('aux')/comment()[2])\"/>"
     :fetch 3 0)
    ("the location by at=" :hosted
     "<xf:insert nodeset='/node()' at='last()' origin=\"instance('aux')/comment()[1]\"/>" :fetch 3 0)
    ("no origin: the last comment of the binding cloned beside itself" :hosted
     "<xf:insert nodeset='/comment()'/>" :fetch 3 0)
    ("a value written inside the root element, then a comment at it, one deferred update" :hosted
     "<xf:setvalue ref='/d:r/d:a'>x</xf:setvalue><xf:insert nodeset='/d:r' origin=\"instance('aux')/comment()[1]\"/>" :fetch 3 0)
    ;; the controls: their sets as before internal record of 2026-12-05
    ("control: an element at the root element replaces it" :hosted
     "<xf:insert nodeset='/d:r' origin=\"instance('aux')/d:e\"/>" :fetch 3 0)
    ("control: an element at the comment after the root element (decision of 2026-12-04)" :hosted
     "<xf:insert nodeset='/comment()[2]' origin=\"instance('aux')/d:e\"/>" :fetch 3 0)
    ;; the include of the whole document holds the comments and processing
    ;; instructions beside the root element (internal record of 2026-12-06, XInclude 1.0 §4.2.1),
    ;; nodes that are no elements, so it is fetched, the other two told by their
    ;; edits; (:EDITS 0 2) until internal record of 2026-12-06
    ("control: a comment into the root element, an edit inside it" :hosted
     "<xf:insert context='/d:r' origin=\"instance('aux')/comment()[1]\"/>" :fetch 1 1)
    ("control: whitespace text alone has no place there, nothing inserted" :hosted
     "<xf:insert nodeset='/d:r' origin=\"instance('aux')/d:w/text()\"/>" :none 0 0))
  "XF15: (LABEL INSTANCE ACTIONS VERDICT FETCHED BY-EDITS) over the includes of the
   whole document, the root element and its child.")

(defun test-xquery-reader-xf15-root-sibling-change-set ()
  "XF15 (internal record of 2026-12-05, decision of 2026-12-04)."
  (format t "~%--- XF15: an insert beside an instance's root element, told by the change log ---~%")
  (loop for (label instance actions verdict fetched by-edits) in +xf15-cells+
        do (check (format nil "xf15 decision of 2026-12-04, an insert of only comments and processing instructions beside the root element (XForms 1.1 §10.3) told as a root replacement is, every include of the root element or in it fetched: ~a" label)
                  (list verdict fetched by-edits '() t)
                  (handler-case
                      (multiple-value-bind (replayed kept)
                          (xf11-replay (if (eq instance :bare) +xf15-bare+ +xf15-hosted+)
                                       '(nil "element(/1)" "element(/1/1)")
                                       (xf11-form +xf15-aux+ "" "" actions))
                        (list (xf11-editors "VERDICT" replayed) (getf replayed :fetched) (getf replayed :by-edits)
                              (getf replayed :wrong) kept))
                    (error (e) (list :error (type-of e))))
                  :test #'equal))
  ;; the shape's edge: a root replacement leaves an include of a node beside the
  ;; root element untold when that node did not move, and so does this set
  (check "xf15 decision of 2026-12-04, the shape a root replacement has: an include of the comment before the root element, which a comment put after it does not move, is told nothing"
         '(:none 0 0 () t)
         (handler-case
             (multiple-value-bind (replayed kept)
                 (xf11-replay +xf15-hosted+ '("xpointer(/comment()[1])")
                              (xf11-form +xf15-aux+ "" "" "<xf:insert nodeset='/d:r' origin=\"instance('aux')/comment()[1]\"/>"))
               (list (xf11-editors "VERDICT" replayed) (getf replayed :fetched) (getf replayed :by-edits)
                     (getf replayed :wrong) kept))
           (error (e) (list :error (type-of e))))
         :test #'equal))
