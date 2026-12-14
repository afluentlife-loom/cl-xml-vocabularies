;;;; test/live-includes-corpus.lisp — a document, its includes' pointers of
;;;; every kind, and a seeded run of edits of every kind DOM:APPLY-CHANGE has
;;;; (internal record of 2026-12-04).
;;;;
;;;; THE ORACLE the live includes are held to is FRAGMENT-TEXT: what the
;;;; fragment endpoint answers for a pointer, asked again after every change
;;;; set. It knows no change record and no containment. The edits are drawn by
;;;; a generator of its own (NEXT-RANDOM), so a seed is the same run on every
;;;; host. Used by test/live-includes-tests.lisp and by the record's S1
;;;; instrument (internal record of 2026-12-04).

(defpackage #:live-includes-corpus
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:xpointer #:cl-xml-vocabularies/xpointer)
                    (#:web #:cl-xml-vocabularies/web))
  (:export #:+source+ #:*pointers* #:parse-text #:fragment-text #:make-random #:next-random
           #:random-edit))

(in-package #:live-includes-corpus)

(defparameter +source+
  "<html xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:d=\"urn:d\"><head><title>alpha units</title></head><body class=\"page\"><section id=\"s1\" class=\"hot\"><h2>One</h2><p>alpha <em>beta</em> gamma</p><p>delta</p><!-- a note --></section><section id=\"s2\"><h2>Two</h2><p id=\"p2\">epsilon</p><ul><li>first</li><li class=\"hot\">second</li><li>third</li></ul><section id=\"s3\"><h2>Three</h2><p>alpha again</p><?mark here?></section></section><d:data xml:id=\"d1\" d:unit=\"mm\">12<d:sub>3</d:sub></d:data><section><p>no id</p></section></body></html>"
  "The document every run of edits starts from: ids of XHTML's own and
   xml:id, sections in sections, mixed text, a comment, a processing
   instruction and a second namespace.")

(defparameter *pointers*
  (flet ((xp (body) (format nil "xmlns(x=http://www.w3.org/1999/xhtml)xpointer(~a)" body)))
    `((:whole nil)
      (:shorthand "s1") (:shorthand "s2") (:shorthand "s3") (:shorthand "p2") (:shorthand "d1")
      (:shorthand "ghost")
      (:element "element(/1/2/1)") (:element "element(/1/2/2/3)") (:element "element(/1/2/3)")
      (:element "element(s2)") (:element "element(s2/3/2)") (:element "element(/1/2/6)")
      (:xpointer ,(xp "//x:section")) (:xpointer ,(xp "//x:section[@class='hot']"))
      (:xpointer ,(xp "//x:p[contains(., 'alpha')]")) (:xpointer ,(xp "(//x:li)[last()]"))
      (:xpointer ,(xp "//x:section[count(x:p) ge 2]"))
      (:xpointer ,(xp "//x:section[@id='s3']/preceding-sibling::*[1]"))
      (:xpointer ,(xp "//x:em/../text()")) (:xpointer ,(xp "//x:section/@class"))
      (:xpointer "xpointer(/)") (:xpointer "xpointer(//*[namespace-uri() = 'urn:d'])")
      (:chain "element(/1/2/6)element(s1)") (:chain ,(xp "//x:li[4])element(s3"))))
  "(KIND POINTER): each kind the XPointer module resolves, the whole document
   (no pointer), pointers that identify nothing at first, and chains whose
   first part may begin to identify something.")

(defun parse-text (text)
  "TEXT, an XML document, as an engine document of its own, in edit mode."
  (dom:pd-from-scaffold (dom:parse-xml text)))

(defun fragment-text (pointer document)
  "What the fragment endpoint answers for POINTER (NIL for none) over
   DOCUMENT: the fragment's text, or NIL where it answers no fragment (the
   pointer identifies nothing)."
  (handler-case
      (let ((result (if pointer
                        (xpointer:resolve-pointer-string pointer document)
                        ;; the document's top-level items (internal record of 2026-12-06)
                        (cl-xml-vocabularies/xinclude:top-level-items document))))
        (and result (web::serialize-result result)))
    (xpointer:xpointer-unresolved () nil)))

(defun make-random (seed)
  "A generator for NEXT-RANDOM: a list holding its state."
  (list (logand (+ 1 (* seed 2654435761)) #xffffffff)))

(defun next-random (random n)
  "The next number under N from RANDOM (MAKE-RANDOM): a linear congruential
   step of 32 bits, its high half used."
  (setf (first random) (logand (+ (* (first random) 1664525) 1013904223) #xffffffff))
  (mod (ash (first random) -16) n))

(defun pick (random list)
  (nth (next-random random (length list)) list))

(defparameter *snippets*
  '("<p>alpha new</p>" "<p>plain</p>" "<section id=\"s2\"><p>a twin</p></section>"
    "<section class=\"hot\"><p>one</p><p>two</p></section>" "<li>item</li>" "words"
    "alpha words" "<em>em</em>tail" "<!-- note -->" "<?mark there?>" "<p id=\"ghost\">found</p>"
    "<d:data xmlns:d=\"urn:d\">7</d:data>" "<plain xmlns=\"\">none</plain>"
    "<q:item xmlns:q=\"urn:q\" q:a=\"1\"><q:sub/></q:item>" "<section id=\"s1\"/>" "<p/>")
  "What is inserted: each the children of one XHTML div.")

(defparameter *attributes*
  '("id=\"s1\"" "id=\"s3\"" "id=\"ghost\"" "class=\"hot\"" "class=\"cold\"" "title=\"alpha\""
    "xml:id=\"d1\"" "xmlns:r=\"urn:r\" r:b=\"2\"" "xmlns:d=\"urn:d\" d:unit=\"cm\"")
  "What is inserted as an attribute: one each, an ID among them.")

(defparameter *names*
  '(("" "p" "http://www.w3.org/1999/xhtml") ("" "section" "http://www.w3.org/1999/xhtml")
    ("" "li" "http://www.w3.org/1999/xhtml") ("t" "renamed" "urn:t") ("d" "data" "urn:d"))
  "What an element is renamed to, as DOM:APPLY-CHANGE takes a name.")

(defun snippet-nodes (text)
  "The nodes TEXT (one of *SNIPPETS*) stands for, of a document of their own."
  (dom:child-nodes
   (dom:document-element
    (parse-text (format nil "<div xmlns=\"http://www.w3.org/1999/xhtml\">~a</div>" text)))))

(defun attribute-nodes (text)
  "The attribute TEXT (one of *ATTRIBUTES*) stands for, in a list."
  (dom:attributes (dom:document-element (parse-text (format nil "<e ~a/>" text)))))

(defun nodes-under (node)
  "Every node under NODE in document order, attributes left out."
  (loop for child in (dom:child-nodes node)
        collect child
        when (eq (dom:node-type child) :element)
          append (nodes-under child)))

(defun random-edit (document random)
  "DOM:APPLY-CHANGE's arguments for an edit of DOCUMENT as it stands now,
   (KIND TARGET &key CONTENT VALUE), drawn from RANDOM. The document element
   is never removed, so the document stays one."
  (let* ((root (dom:document-element document))
         (nodes (nodes-under root))
         (elements (cons root (remove :element nodes :key #'dom:node-type :test-not #'eq)))
         (attributes (loop for e in elements append (dom:attributes e)))
         (kind (if (or (null nodes) (and (null attributes) (every (lambda (n) (eq (dom:node-type n) :element)) nodes)))
                   :insert-into
                   (pick random '(:insert-before :insert-after :insert-into :insert-into-as-first
                                  :insert-into-as-last :insert-attributes :delete :delete
                                  :replace-node :replace-value :replace-value :replace-value
                                  :replace-element-content :rename))))
         (on-attribute (and attributes (zerop (next-random random 3)))))
    (flet ((content () (snippet-nodes (pick random *snippets*)))
           (attribute () (attribute-nodes (pick random *attributes*)))
           (words () (pick random '("alpha" "hot" "s1" "s2" "ghost" "other" "alpha" "more words"))))
      (ecase kind
        ((:insert-before :insert-after)
         (list kind (pick random nodes) :content (content)))
        ((:insert-into :insert-into-as-first :insert-into-as-last)
         (list kind (pick random elements) :content (content)))
        (:insert-attributes (list kind (pick random elements) :content (attribute)))
        (:delete (list kind (pick random (if on-attribute attributes nodes))))
        (:replace-node (if on-attribute
                           (list kind (pick random attributes) :content (attribute))
                           (list kind (pick random nodes) :content (content))))
        (:replace-value
         (let ((target (pick random (if on-attribute attributes
                                        (or (remove :element nodes :key #'dom:node-type) attributes)))))
           (list kind target :value (if (and (eq (dom:node-type target) :text) (zerop (next-random random 4)))
                                        ""
                                        (words)))))
        (:replace-element-content
         (list kind (pick random (or (remove root elements) elements)) :content (content)))
        (:rename (list kind (pick random elements) :value (pick random *names*)))))))
