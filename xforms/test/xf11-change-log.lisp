;;;; xforms/test/xf11-change-log.lisp — XF11 (internal record of 2026-12-04, decision of 2026-12-04): a form
;;;; whose instance data is a document of a change log (MAKE-FORM-MODEL's
;;;; INSTANCE-DOCUMENTS). Every edit its actions, its calculates and its reset
;;;; make inside one set is told, and a client that applies the records, or
;;;; fetches a fragment again where an event brings none, holds the server's
;;;; document: the engine's own judge, REPLAY of test/live-includes-editors.lisp.
;;;; The scenarios are internal record of 2026-12-03's, one for each branch of setvalue, insert and
;;;; delete (internal record of 2026-12-03), and
;;;; then the cases internal record of 2026-12-04's F7 names.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf11-instance+
  "<d:r xmlns:d='urn:d' x='1' p:y='2' xmlns:p='urn:p'><d:a>one</d:a><d:b/><d:c>t1<!--k-->t2</d:c><d:m>pre<d:n>in</d:n>post</d:m><d:q k='old'/><d:i v='1'>x</d:i><d:i v='2'>y</d:i><d:i v='3'>z</d:i><d:e/></d:r>")

(defparameter +xf11-aux+
  "<d:s xmlns:z='urn:z' xmlns:pp='urn:p' k='new' pp:y='9' z:w='7'><d:root2 x='5'><d:a>fresh</d:a><d:i v='8'>q</d:i></d:root2><!--note--><d:t>txt</d:t><d:i v='9'>w</d:i></d:s>")

(defparameter +xf11-binds+
  "<xf:bind id='ka' nodeset='d:a'/><xf:bind id='kb' nodeset='d:b' calculate=\"concat(../d:a, '!')\"/><xf:bind id='ki' nodeset='d:i' required=\"@v = '2'\"/><xf:bind id='kv' nodeset='d:i/@v' constraint='. &lt; 5'/><xf:bind id='kx' nodeset='@x' relevant=\"../d:a = 'one'\"/>")

(defparameter +xf11-scenarios+
  '(("setvalue-element-text" "<xf:setvalue ref='d:a'>two</xf:setvalue>" :edits)
    ("setvalue-element-same" "<xf:setvalue ref='d:a'>one</xf:setvalue>" :edits)
    ("setvalue-element-empty" "<xf:setvalue ref='d:a'/>" :edits)
    ("setvalue-empty-then-full" "<xf:setvalue ref='d:a'/><xf:setvalue ref='d:a'>back</xf:setvalue>" :edits)
    ("setvalue-empty-element" "<xf:setvalue ref='d:e'>v</xf:setvalue>" :edits)
    ("setvalue-mixed-comment" "<xf:setvalue ref='d:c'>one text</xf:setvalue>" :edits)
    ("setvalue-element-children" "<xf:setvalue ref='d:m'>no</xf:setvalue>" :edits)
    ("setvalue-attribute" "<xf:setvalue ref='@x'>44</xf:setvalue>" :edits)
    ("setvalue-attribute-empty" "<xf:setvalue ref='@x'/>" :edits)
    ("setvalue-text" "<xf:setvalue ref='d:a/text()'>tt</xf:setvalue>" :edits)
    ("setvalue-text-empty" "<xf:setvalue ref='d:a/text()'/>" :edits)
    ("setvalue-text-empty-mixed" "<xf:setvalue ref='d:c/text()[1]'/>" :edits)
    ("setvalue-twice" "<xf:setvalue ref='d:a'>p</xf:setvalue><xf:setvalue ref='d:e'>q</xf:setvalue><xf:setvalue ref='d:a'>r</xf:setvalue>" :edits)
    ("insert-default" "<xf:insert nodeset='d:i'/>" :fetch)
    ("insert-before" "<xf:insert nodeset='d:i' at='2' position='before'/>" :fetch)
    ("insert-after-origins" "<xf:insert nodeset='d:i' at='1' origin=\"instance('aux')/*\"/>" :fetch)
    ("insert-text-beside-text" "<xf:insert nodeset='d:a/text()' origin=\"instance('aux')/d:t/text()\"/>" :edits)
    ("insert-text-before-text" "<xf:insert nodeset='d:a/text()' position='before' origin=\"instance('aux')/d:t/text()\"/>" :edits)
    ("insert-comment-sibling" "<xf:insert nodeset='d:i' at='1' origin=\"instance('aux')/comment()\"/>" :edits)
    ("insert-attribute-as-sibling" "<xf:insert nodeset='d:i' origin=\"instance('aux')/@k\"/>" :edits)
    ("insert-beside-attribute" "<xf:insert nodeset='@x' origin=\"instance('aux')/d:i\"/>" :edits)
    ("insert-root-sibling" "<xf:insert nodeset='/d:r' origin=\"instance('aux')/d:root2\"/>" :fetch)
    ;; a comment after the root element (decision of 2026-12-04) is told as a root
    ;; replacement is (decision of 2026-12-04, internal record of 2026-12-05): :edits until then
    ("insert-root-sibling-comment" "<xf:insert nodeset='/d:r' origin=\"instance('aux')/comment()\"/>" :fetch)
    ("insert-into-document" "<xf:insert context='/' origin=\"instance('aux')/d:root2\"/>" :edits)
    ("insert-into-document-by-root" "<xf:insert context='..' origin=\"instance('aux')/d:root2\"/>" :edits)
    ("insert-into-element" "<xf:insert context='d:q' origin=\"instance('aux')/d:i\"/>" :fetch)
    ("insert-into-element-children" "<xf:insert context='d:m' origin=\"instance('aux')/d:t\"/>" :edits)
    ("insert-text-into-mixed" "<xf:insert context='d:m' origin=\"instance('aux')/d:t/text()\"/>" :edits)
    ("insert-attribute-new" "<xf:insert context='d:e' origin=\"instance('aux')/@k\"/>" :edits)
    ("insert-attribute-over" "<xf:insert context='d:q' origin=\"instance('aux')/@k\"/>" :edits)
    ("insert-attribute-prefixed" "<xf:insert context='d:e' origin=\"instance('aux')/@*[local-name() = 'w']\"/>" :edits)
    ("insert-attribute-over-prefix" "<xf:insert context='.' origin=\"instance('aux')/@*[local-name() = 'y']\"/>" :fetch)
    ("insert-attributes-all" "<xf:insert context='d:e' origin=\"instance('aux')/@*\"/>" :edits)
    ("delete-attribute-then-insert" "<xf:delete nodeset='d:q/@k'/><xf:insert context='d:q' origin=\"instance('aux')/@k\"/>" :edits)
    ("insert-into-text" "<xf:insert context='d:a/text()' nodeset='d:none' origin=\"instance('aux')/d:i\"/>" :edits)
    ("delete-element" "<xf:delete nodeset='d:i' at='2'/>" :fetch)
    ("delete-all" "<xf:delete nodeset='d:i'/>" :fetch)
    ("delete-attribute" "<xf:delete nodeset='@x'/>" :edits)
    ("delete-text" "<xf:delete nodeset='d:a/text()'/>" :edits)
    ("delete-merges-text" "<xf:delete nodeset='d:m/d:n'/>" :edits)
    ("delete-comment-merges" "<xf:delete nodeset='d:c/comment()'/>" :edits)
    ("delete-comment-and-text-after" "<xf:delete nodeset='d:c/node()[position() &gt; 1]'/>" :edits)
    ("delete-every-child" "<xf:delete nodeset='d:m/node()'/>" :edits)
    ("delete-nested" "<xf:delete nodeset='d:m | d:m/d:n'/>" :fetch)
    ("delete-root" "<xf:delete nodeset='/d:r'/>" :edits)
    ("delete-then-insert" "<xf:delete nodeset='d:i' at='1'/><xf:insert nodeset='d:i' at='1' position='before' origin=\"instance('aux')/d:i\"/>" :fetch)
    ("reset-after-edit" "<xf:setvalue ref='d:a'>z</xf:setvalue><xf:delete nodeset='d:i'/><xf:reset model='m'/>" :fetch)
    ("write-then-delete" "<xf:setvalue ref='d:i[1]'>nn</xf:setvalue><xf:delete nodeset='d:i' at='1'/>" :fetch))
  "(NAME ACTIONS HOW): HOW the replay's verdict. Fetched when a pointer names
   other nodes after it, as the repeat's items do when one is put in or taken
   out, or when a prefix came into scope. The form's calculate writes d:b as the
   form is made, so each has an edit.")

(defparameter +xf11-f7-cells+
  '(("1: a delete's nodes merged once, after the last"
     "<d:r xmlns:d='urn:d'><d:m>a<d:n/>b<d:n/>c</d:m></d:r>" "" "<xf:delete nodeset='d:m/d:n'/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:m>abc</d:m></d:r>" t)
    ("2, 3: text clones before a text node, the insert location merged into them"
     "<d:r xmlns:d='urn:d'><d:a>one</d:a></d:r>" "" "<xf:insert nodeset='d:a/text()' position='before' origin=\"instance('aux')/d:t/text()\"/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:a>xyzone</d:a></d:r>" t)
    ("2: text, an element and text before a text node"
     "<d:r xmlns:d='urn:d'><d:a>one</d:a></d:r>" "" "<xf:insert nodeset='d:a/text()' position='before' origin=\"instance('aux')/d:t[1]/text() | instance('aux')/d:t[1]/following-sibling::comment() | instance('aux')/d:t[3]/text()\"/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:a>x<!--c-->zone</d:a></d:r>" t)
    ("4: a run of text clones is one edit"
     "<d:r xmlns:d='urn:d'><d:a/></d:r>" "" "<xf:insert context='d:a' origin=\"instance('aux')/d:t/text()\"/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:a>xyz</d:a></d:r>" nil)
    ("5: a text node written, two entries of the batch and one record"
     "<d:r xmlns:d='urn:d'><d:a>one</d:a></d:r>" "" "<xf:setvalue ref='d:a/text()'>two</xf:setvalue>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:a>two</d:a></d:r>" nil)
    ("5: a text node eliminated, then the comment beside it"
     "<d:r xmlns:d='urn:d'><d:c>t1<!--k-->t2</d:c></d:r>" "" "<xf:setvalue ref='d:c/text()[1]'/><xf:delete nodeset='d:c/comment()'/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:c>t2</d:c></d:r>" nil)
    ("6: a clone's xml:id made unique, an edit in no batch"
     "<d:r xmlns:d='urn:d'><d:i xml:id='a'>x</d:i></d:r>" "" "<xf:insert nodeset='d:i'/><xf:insert nodeset='d:i'/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:i xml:id=\"a\">x</d:i><d:i xml:id=\"a-1\">x</d:i><d:i xml:id=\"a-2\">x</d:i></d:r>" nil)
    ("6: an ID that is an element's content, by the type property"
     "<d:r xmlns:d='urn:d'><d:i><d:k>a</d:k></d:i></d:r>" "<xf:bind nodeset='d:i/d:k' type='xs:ID'/>" "<xf:insert nodeset='d:i'/>" :edits
     "<d:r xmlns:d=\"urn:d\"><d:i><d:k>a</d:k></d:i><d:i><d:k>a-1</d:k></d:i></d:r>" nil))
  "internal record of 2026-12-04 F7's cases: (LABEL INSTANCE BINDS ACTIONS HOW TEXT MERGE-TOLD-P), TEXT
   the document after, which the client holds.")

(defun xf11-form (aux binds body actions)
  "A form whose default instance the host gives; its own is a stand-in."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:d='urn:d'><h:head><xf:model id='m'><xf:instance><d:r/></xf:instance><xf:instance id='aux'>~a</xf:instance>~a</xf:model></h:head><h:body>~a<xf:trigger><xf:label>go</xf:label><xf:action ev:event='DOMActivate'>~a</xf:action></xf:trigger></h:body></h:html>"
                   aux binds body actions)
           '(simple-array character (*)))))

(defun xf11-editors (name &rest arguments)
  "NAME of test/live-includes-editors.lisp, loaded with the web layer at the first
   call: the engine's change log is no part of this system."
  (unless (find-package "LIVE-INCLUDES-EDITORS")
    (load-without-reload "cl-xml-vocabularies-contrib/web")
    (load-without-reload "clack-handler-hunchentoot")
    (dolist (file '("corpus" "tests" "editors"))
      (load (asdf:system-relative-pathname :cl-xml-vocabularies (format nil "test/live-includes-~a.lisp" file)))))
  (apply (find-symbol name "LIVE-INCLUDES-EDITORS") arguments))

(defun xf11-replay (instance pointers form &optional (operation (lambda (fm) (xf:form-model-activate fm :label "go"))))
  "REPLAY of one set in which FORM is made over the live document INSTANCE is,
   and OPERATION done; and is the form's data that document still?"
  (let* ((kept nil)
         (replayed (xf11-editors "REPLAY" instance pointers
                                 (lambda (document)
                                   (let ((fm (xf:make-form-model form :instance-documents (list (cons nil document)))))
                                     (handler-case (funcall operation fm) (xf:xforms-fatal () nil))
                                     (setf kept (eq document (nav:root (first (xf:form-model-eval fm "/*"))))))))))
    (values replayed kept)))

(defun test-xquery-reader-xf11-change-log ()
  "XF11 (internal record of 2026-12-04, decision of 2026-12-04)."
  (format t "~%--- XF11: a form over a live document, told by the change log ---~%")
  (let ((pointers '(nil "element(/1/1)" "element(/1/3)" "element(/1/4)" "element(/1/6)"
                    "xpointer(//*[local-name() = 'i'])" "xpointer(//*[@v = '2'])"))
        (body "<xf:input id='ia' ref='d:a'><xf:label>A</xf:label></xf:input><xf:output id='ob' ref='d:b'><xf:label>B</xf:label></xf:output><xf:repeat id='rep' nodeset='d:i'><xf:input ref='.'><xf:label>I</xf:label></xf:input></xf:repeat>"))
    (loop for (name actions how) in +xf11-scenarios+
          do (multiple-value-bind (replayed kept)
                 (xf11-replay +xf11-instance+ pointers (xf11-form +xf11-aux+ +xf11-binds+ body actions))
               (check (format nil "xf11 internal record of 2026-12-03's ~a: the client holds the document, the form's data still" name)
                      (list how t) (list (xf11-editors "VERDICT" replayed) kept) :test #'equal)))
    ;; its three direct calls, at targets no action gives INSERT-ONE
    (loop for (name origin how) in '(("direct-document-element" "instance('aux')/d:root2" :fetch)
                                     ("direct-document-comment" "instance('aux')/comment()" :fetch)
                                     ;; text beside the root is no document's: refused, nothing written
                                     ("direct-document-text" "instance('aux')/d:t/text()" :refused))
          do (let ((origin origin))
               (check (format nil "xf11 internal record of 2026-12-03's ~a" name) how
                      (xf11-editors "VERDICT"
                                    (xf11-replay +xf11-instance+ pointers (xf11-form +xf11-aux+ +xf11-binds+ body "")
                                                 (lambda (fm)
                                                   (xf::insert-one fm (first (xf:form-model-eval fm origin))
                                                                   (nav:root (first (xf:form-model-eval fm "/*"))) nil "after"))))))))
  (loop for (label instance binds actions how text merge) in +xf11-f7-cells+
        do (let ((replayed (xf11-replay instance '(nil "element(/1/1)")
                                        (xf11-form "<d:s><d:t>x</d:t><!--c--><d:t>y</d:t><d:t>z</d:t></d:s>" binds "" actions))))
             (check (format nil "xf11 internal record of 2026-12-04 F7 ~a" label) (list how text merge)
                    (list (xf11-editors "VERDICT" replayed) (getf replayed :text)
                          (and (some (lambda (r) (search "merge-text" r)) (getf replayed :records)) t))
                    :test #'equal)))
  (check "xf11 a host's document that is none to edit is refused" :refused
         (handler-case (progn (xf:make-form-model (xf11-form "<d:s/>" "" "" "")
                                                  :instance-documents (list (cons nil (nav:parse-xml "<r/>"))))
                              :made)
           (simple-error () :refused))))
