;;;; test/live-includes-editors.lisp — another editor's edits of a live document,
;;;; told by the change log and replayed (internal record of 2026-12-04, decision of 2026-12-04).
;;;;
;;;; REPLAY is the one judge: a document is edited inside one set of the log by
;;;; whatever FUNCTION calls — an XQuery Update list, a form's action, the
;;;; layer itself — and a receiver that knows only the stream, and the fragment
;;;; endpoint where an event brings no edits, must then hold what the SERVER'S
;;;; DOCUMENT is, read back from its text. That the file was written is asked
;;;; apart: at internal record of 2026-12-04's base the document was edited and neither the file nor
;;;; the stream knew. Loaded after live-includes-corpus.lisp and
;;;; live-includes-tests.lisp, whose receiver and stream readers it uses.

(defpackage #:live-includes-editors
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:web #:cl-xml-vocabularies/web)
                    (#:corpus #:live-includes-corpus)
                    (#:tests #:live-includes-tests))
  (:export #:run #:replay #:verdict))

(in-package #:live-includes-editors)

(defun receive-set (log held)
  "What a client that has read nothing since LOG began does with the stream:
   HELD, (POINTER . DOCUMENT) for each fragment, has each event's edits applied,
   or is fetched again. (values BY-EDITS FETCHED MISFITS): how many fragments
   each way, and what each edit that did not fit said; the fragment is then left
   as it is, where the page's script would fetch it."
  (let ((by-edits 0) (fetched 0) (misfits '()))
    (dolist (event (tests::interpret-stream
                    (tests::stream-text log "assembly=host.xhtml&records=yes" (web:revision-id log 0)))
                   (values by-edits fetched (nreverse misfits)))
      (dolist (named (tests::get-json (tests::read-json (second event)) "fragments"))
        (let* ((pointer (tests::get-json named "xpointer"))
               (fragment (assoc pointer held :test #'equal))
               (records (tests::get-json named "changes")))
          (cond (records
                 (incf by-edits)
                 (handler-case (dolist (record records) (tests::apply-record (cdr fragment) record))
                   (error (c) (push (format nil "~a: ~a" pointer c) misfits))))
                (t (incf fetched)
                   (let ((text (tests::endpoint-text log pointer)))
                     (setf (cdr fragment) (and text (corpus:parse-text text)))))))))))

(defun tree (node)
  "NODE as a list: its kind, name with its prefix and namespace, attributes by
   name (an element has them in no order of its own), children, string. Its namespace declarations are left out: the endpoint
   wraps a fragment in an XHTML div, so an element from a document in no
   namespace declares there what it does not in its file, and one put in by a
   record may declare it again."
  (let ((kind (dom:node-type node)))
    (case kind
      (:document (mapcar #'tree (dom:child-nodes node)))
      (:element (list* kind (dom::node-name-parts node)
                       (sort (loop for a in (dom:attributes node)
                                   collect (format nil "~{~a ~a {~a}~} ~a" (dom::node-name-parts a) (dom:string-value a)))
                             #'string<)
                       (mapcar #'tree (dom:child-nodes node))))
      (t (list kind (dom:local-name node) (dom:string-value node))))))

(defun replay (source pointers function)
  "SOURCE, an XML text, edited by FUNCTION, called with its document inside one
   set of a log, with an include for each of POINTERS watched: a plist.
     :REVISION  the set's, NIL for none, or :REFUSED, the document being none to
                write (WEB:SOURCE-REFUSED)
     :WRITTEN   is the file what the document is?
     :BY-EDITS, :FETCHED  how many fragments the receiver brought up each way
     :WRONG     (POINTER WANT GOT) for each fragment that then differs from the
                server's document, and each edit that did not fit
     :RECORDS   every record the set told, as JSON texts
     :TEXT      the document's text after."
  (tests::call-with-root
   (lambda (log root)
     (let ((units (merge-pathnames "units.xhtml" root)) (document nil))
       (tests::write-text units source)
       (tests::told log "assembly=host.xhtml")
       (let* ((held (loop for pointer in pointers
                          for text = (tests::endpoint-text log pointer)
                          collect (cons pointer (and text (corpus:parse-text text)))))
              (revision (handler-case (web:commit-changes log "units.xhtml"
                                                          (lambda (d edit)
                                                            (declare (ignore edit))
                                                            (setf document d)
                                                            (funcall function d)))
                          (web:source-refused () :refused)))
              (text (dom:piece-to-xml-string document)))
         (multiple-value-bind (by-edits fetched misfits) (receive-set log held)
           (list :revision revision
                 :written (string= text (dom:piece-to-xml-string (corpus:parse-text (uiop:read-file-string units))))
                 :by-edits by-edits :fetched fetched
                 :wrong (unless (eq revision :refused)
                          (append misfits
                                  (handler-case
                                      (loop for (pointer . fragment) in held
                                            for want = (corpus:fragment-text pointer (corpus:parse-text text))
                                            for got = (and fragment (dom:piece-to-xml-string fragment))
                                            for tree = (and want (tree (corpus:parse-text want)))
                                            ;; as a tree, and not read again: a receiver's own
                                            ;; text left unmerged is a difference; then as its
                                            ;; text reads, which a name in another namespace
                                            ;; than its declarations say does not
                                            unless (and (equal tree (and fragment (tree fragment)))
                                                        (equal tree (and got (handler-case (tree (corpus:parse-text got))
                                                                               (dom:scaffold-error () :unreadable)))))
                                              collect (list pointer want got))
                                    (dom:scaffold-error (c) (list (format nil "the document does not read back: ~a" c))))))
                 :records (loop for set in (web::log-sets log)
                                append (loop for (nil . touched) in (web::set-touched set)
                                             when (listp touched)
                                               append (mapcan (lambda (f) (copy-list (web::touched-records f))) touched)))
                 :text text)))))
   :pointers pointers))

(defun verdict (replayed)
  "One word for REPLAYED, REPLAY's answer: :EDITS, every fragment that changed
   brought up by its edits; :FETCH, one or more fetched again; :NONE, nothing
   told and nothing changed; :REFUSED, no document to write; :UNTOLD, the
   document changed and no set says so; :WRONG, a fragment that is not the
   server's, or a file that is not."
  (let ((revision (getf replayed :revision)))
    (cond ((eq revision :refused) :refused)
          ((and (null revision) (or (getf replayed :wrong) (not (getf replayed :written)))) :untold)
          ((or (getf replayed :wrong) (not (getf replayed :written))) :wrong)
          ((null revision) :none)
          ((plusp (getf replayed :fetched)) :fetch)
          ((plusp (getf replayed :by-edits)) :edits)
          (t :none))))

;;; The lists of XQuery Update: one table, for the census and for the gate.

(defparameter +list-source+
  "<r xmlns:p=\"urn:p\" a=\"1\" b=\"2\" xml:id=\"top\"><one>x<i/>y</one><two k=\"o\">t1<!--k-->t2<j/>t3</two><three xml:id=\"w\"><four>alpha</four><four>beta</four></three><p:five p:q=\"5\">z</p:five></r>"
  "Text on both sides of an element and of a comment, two attributes beside
   each other, IDs, a namespace.")

(defparameter +list-pointers+
  '(nil "element(/1/1)" "element(/1/2)" "w" "xpointer(//four)" "xpointer(//*[@k])" "xpointer(/r/*[last()])")
  "The whole document, elements by position and by ID, and expressions.")

(defparameter +update-lists+
  '(;; each of XQUF 3.0 §8.1's eleven kinds that edit a tree, alone
    ("insertBefore" "insert node <n/> before /r/two/j" :edits)
    ("insertAfter" "insert node <n/> after /r/two/j" :edits)
    ("insertInto" "insert node <n>7</n> into /r/two" :edits)
    ("insertIntoAsFirst" "insert node <n/> as first into /r/two" :edits)
    ("insertIntoAsLast" "insert node <n/> as last into /r/two" :edits)
    ("insertAttributes" "insert node attribute z {'1'} into /r/three" :edits)
    ("delete, an element" "delete node /r/two/j" :edits)
    ("delete, an attribute" "delete node /r/@b" :edits)
    ("replaceNode, an element" "replace node /r/two/j with (<n/>, 'w')" :edits)
    ("replaceNode, an attribute" "replace node /r/@b with attribute m {'n'}" :edits)
    ("replaceValue, a text node" "replace value of node /r/three/four[1]/text() with 'new'" :edits)
    ("replaceValue, an attribute" "replace value of node /r/two/@k with 'new'" :edits)
    ("replaceValue, a comment" "replace value of node /r/two/comment() with 'new'" :edits)
    ("replaceElementContent" "replace value of node /r/three/four[1] with 'new'" :edits)
    ("rename, an element" "rename node /r/two/j as 'jj'" :edits)
    ("rename, an attribute" "rename node /r/@b as 'bb'" :edits)
    ;; text left unmerged until the list is done (XQUF 3.0 §8.2.3)
    ("an element between two texts deleted, and the second" "delete node (/r/one/i, /r/one/text()[2])" :edits)
    ("a comment deleted and the text after it replaced"
     "(delete node /r/two/comment(), replace value of node /r/two/text()[2] with 'T2')" :edits)
    ("text inserted on both sides of text, and a later child deleted"
     "(insert node 'w' before /r/two/text()[1], insert node 'v' after /r/two/text()[1], delete node /r/two/j)" :edits)
    ("a text node emptied, and an insert beside it"
     "(replace value of node /r/one/text()[1] with '', insert node <n/> after /r/one/text()[1])" :edits)
    ("every child deleted" "delete node /r/two/node()" :edits)
    ("text before each text of one parent" "for $t in /r/two/text() return insert node 'w' before $t" :edits)
    ;; several edits, in XQUF 3.0 §8.2.3's order and not the order written
    ("a delete written before an insert beside it" "(delete node /r/two/j, insert node <n/> before /r/two/j)" :edits)
    ("an edit inside a node the list then takes out"
     "(replace value of node /r/three/four[1]/text() with 'gone', delete node /r/three)" :fetch)
    ("an ID moved" "(delete node /r/three/@xml:id, insert node attribute xml:id {'w'} into /r/one)" :fetch)
    ;; two attributes of one name stand until the list is done
    ("an attribute inserted beside the one deleted" "(insert node attribute b {'new'} into /r, delete node /r/@b)" :fetch)
    ("two attributes exchange names" "(rename node /r/@a as 'b', rename node /r/@b as 'a')" :fetch)
    ;; a namespace
    ("an attribute that brings a prefix" "insert node attribute {QName('urn:n', 'n:at')} {'1'} into /r/one" :edits)
    ("an attribute that brings a prefix into the scope of a fragment under it"
     "insert node attribute {QName('urn:n', 'n:at')} {'1'} into /r/three" :fetch)
    ("an element renamed into a default namespace its children are not in"
     "rename node /r/three as QName('urn:new', 'three')" :fetch)
    ("an element with no child renamed into another default namespace"
     "rename node /r/two/j as QName('urn:new', 'j')" :fetch)
    ("an insert that inherits no namespace (XQUF 3.0 §8.2.3)"
     "declare copy-namespaces preserve, no-inherit; insert node <n/> into /r/one" :fetch)
    ;; nothing
    ("a list of no edits" "()" :none))
  "(LABEL QUERY HOW): QUERY one pending update list over +LIST-SOURCE+, HOW its
   VERDICT: by the edits whenever each fragment is the same nodes still and an
   address can name them; fetched when a pointer names other nodes or none, when
   two attributes of one name stood, and when a namespace in scope changed.")

(defparameter +root-sibling-source+ "<!--c--><r><one>x</one><two/></r><?p d?>"
  "A comment before the root element and a processing instruction after it.")

(defparameter +root-sibling-lists+
  '(("insert a comment after the root element" "insert node <!--n--> after /r" (:fetch 3))
    ("insert a processing instruction before it" "insert node <?q e?> before /r" (:fetch 3))
    ("delete the comment before it" "delete node /comment()" (:fetch 3))
    ("delete the processing instruction after it" "delete node /processing-instruction()" (:fetch 3))
    ("replace the comment with a processing instruction" "replace node /comment() with <?q e?>" (:fetch 3))
    ("replace the value of the comment" "replace value of node /comment() with 'c2'" (:fetch 3))
    ("rename the processing instruction" "rename node /processing-instruction() as 'q'" (:fetch 3))
    ;; the include with no pointer holds nodes that are no elements: fetched
    ("control: a text inside the root element" "replace value of node /r/one/text() with 'X'" (:fetch 1)))
  "(LABEL QUERY (VERDICT FETCHED)): an XQuery Update list over
   +ROOT-SIBLING-SOURCE+ that puts, takes or changes a node beside the root
   element is a :DOCUMENT change (decision of 2026-12-05, internal record of 2026-12-06): the include with no
   pointer, the root element's and one in it each fetched again, and each then
   the server's.")

(defun evaluate-list (query document)
  "QUERY, an updating one, evaluated with DOCUMENT its context item: its list
   applied. The update facility is loaded by the caller."
  (let ((cl-xml-vocabularies/eval::*loaded-extensions*
          (adjoin :xquery-update cl-xml-vocabularies/eval::*loaded-extensions*)))
    (cl-xml-vocabularies/xquery:evaluate-xquery
     query :environment (cl-xml-vocabularies/eval::make-environment :context-item document))))

(defun replay-list (query)
  "REPLAY of QUERY over +LIST-SOURCE+."
  (replay +list-source+ +list-pointers+ (lambda (document) (evaluate-list query document))))

(defun check-unmerged-runs (seeds sets)
  "The corpus's runs as an editor that merges once makes them: each set's edits
   with MERGE NIL and two attributes of a name let stand, then
   DOM:MERGE-CHANGED-TEXT. After every set a receiver holds the server's text."
  (let ((by-edits 0) (fetched 0) (wrong 0) (unmerged 0))
    (loop for seed from 1 to seeds
          do (let ((random (corpus:make-random seed)) (source corpus:+source+))
               (dotimes (s sets)
                 (let ((replayed
                         (replay source '(nil "s1" "s2" "d1" "element(/1/2/1)" "element(/1/2/2/3)")
                                 (lambda (document)
                                   (dom:merge-changed-text
                                    (loop repeat (1+ (corpus:next-random random 4))
                                          collect (apply #'dom:apply-change
                                                         (append (corpus:random-edit document random)
                                                                 '(:merge nil :existing :keep)))))))))
                   (when (eq :refused (getf replayed :revision)) (return))
                   (incf by-edits (getf replayed :by-edits))
                   (incf fetched (getf replayed :fetched))
                   (incf unmerged (count-if (lambda (r) (search "merge-text" r)) (getf replayed :records)))
                   (when (getf replayed :wrong)
                     (incf wrong)
                     (when (= wrong 1) (format t "~&  live-includes unmerged: seed ~d set ~d ~s~%" seed s replayed)))
                   (setf source (getf replayed :text))))))
    (format t "~&  live-includes unmerged: ~d fragments by their edits, ~d fetched, ~d merges told~%" by-edits fetched unmerged)
    (tests::check "unmerged sets: both ways, and merges told" '(t t t) (list (plusp by-edits) (plusp fetched) (plusp unmerged)))
    (tests::check "unmerged sets: every fragment is the server's" 0 wrong)))

(defun check-layer-edits ()
  "Edits another editor makes through the layer while a set is open: what is
   told, what is not, and the words of a record."
  (flet ((at (document pointer) (tests::node-at document pointer))
         (nodes (text) (corpus::snippet-nodes text)))
    (let ((replayed (replay "<r><m>a<n/>b<n/>c</m></r>" '(nil)
                            (lambda (d)
                              (dom:merge-changed-text
                               (mapcar (lambda (p) (dom:apply-change :delete (at d p) :merge nil))
                                       '("element(/1/1/2)" "element(/1/1/1)")))))))
      (tests::check "two deletes merged once: the paths count the text left beside text, the merge told last"
                    '(:edits "<r><m>abc</m></r>"
                      ("{\"kind\":\"delete\",\"path\":[0,0,3],\"merge\":false}"
                       "{\"kind\":\"delete\",\"path\":[0,0,1],\"merge\":false}"
                       "{\"kind\":\"merge-text\",\"path\":[0,0]}"))
                    (list (verdict replayed) (getf replayed :text) (getf replayed :records))))
    (tests::check "no text to merge, no merge told"
                  '("{\"kind\":\"delete\",\"path\":[0,0],\"merge\":false}")
                  (getf (replay "<r><m/><n/></r>" '(nil)
                                (lambda (d) (dom:merge-changed-text (list (dom:apply-change :delete (at d "element(/1/1)") :merge nil)))))
                        :records))
    (tests::check "an attribute written under MERGE NIL is the record it was"
                  '("{\"kind\":\"replace-value\",\"path\":[0],\"attribute\":{\"prefix\":\"\",\"local\":\"a\",\"uri\":\"\"},\"value\":\"2\"}")
                  (getf (replay "<r a=\"1\"/>" '(nil)
                                (lambda (d) (dom:apply-change :replace-value (at d "xpointer(/r/@a)") :value "2" :merge nil)))
                        :records))
    (tests::check "an edit of another tree, and of a node taken out already, is none of the set's"
                  '(:edits ("{\"kind\":\"delete\",\"path\":[0,0]}"))
                  (let ((replayed (replay "<r><m><n/></m></r>" '(nil)
                                          (lambda (d)
                                            (let ((m (at d "element(/1/1)")) (other (corpus:parse-text "<r><m/></r>")))
                                              (dom:apply-change :delete m)
                                              (dom:apply-change :delete (first (dom:child-nodes m)))
                                              (dom:apply-change :delete (at other "element(/1/1)")))))))
                    (list (verdict replayed) (getf replayed :records))))
    (tests::check "edits of another tree alone are no set" '(nil :none)
                  (let ((replayed (replay "<r/>" '(nil)
                                          (lambda (d) (declare (ignore d))
                                            (dom:apply-change :insert-into (dom:document-element (corpus:parse-text "<r/>"))
                                                              :content (nodes "<n/>"))))))
                    (list (getf replayed :revision) (verdict replayed))))
    (tests::check "a namespace declared beside an edit is told, and stands with its attribute gone"
                  '(:edits ("{\"kind\":\"declare-namespace\",\"path\":[0],\"value\":{\"prefix\":\"q\",\"uri\":\"urn:q\"}}"))
                  (let ((replayed (replay "<r><m/></r>" '(nil)
                                          (lambda (d)
                                            (dom:bind-namespace (dom:document-element d) "q" "urn:q")
                                            ;; there already: nothing told
                                            (dom:bind-namespace (dom:document-element d) "q" "urn:q")
                                            (dom:apply-change :insert-attributes (dom:document-element d)
                                                              :content (corpus::attribute-nodes "title=\"t\""))
                                            (dom:apply-change :delete (at d "xpointer(/r/@title)"))))))
                    (list (verdict replayed) (subseq (getf replayed :records) 0 1))))
    (tests::check "with no recorder in force the layer tells no one" '(nil nil)
                  (list dom:*change-recorder* (dom:told-changes)))))

(defun run ()
  "The label live-includes: LIVE-INCLUDES-TESTS' suite, then the cells of this
   file that ask for no other system. (values PASS FAIL). An error in one part is
   a red cell of it."
  (multiple-value-bind (pass fail) (tests:run)
    (let ((tests::*pass* pass) (tests::*fail* fail))
      (loop for (part . arguments) in '((check-layer-edits) (check-unmerged-runs 12 12))
            do (handler-case (apply part arguments)
                 (error (c) (tests::check (format nil "~(~a~) runs to its end" part) :ran (princ-to-string c)))))
      (format t "~&  live-includes, other editors' edits too: ~d pass, ~d fail~%" tests::*pass* tests::*fail*)
      (values tests::*pass* tests::*fail*))))
