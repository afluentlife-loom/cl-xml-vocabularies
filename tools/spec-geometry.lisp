;;;; tools/spec-geometry.lisp — how the specifications relate: terms, rules, layers
;;;; (the spec geometry's door: internal record of 2026-12-07, decision of 2026-12-07; the design is
;;;; docs/design-spec-geometry.md, internal record of 2026-12-07).
;;;;
;;;; WHAT IT IS. Named queries over the RELATIONS BETWEEN the specifications'
;;;; concepts and rules, where spec-queries answers one document, one anchor,
;;;; at a time. Two parts:
;;;;
;;;;   THE READ PART (B1), what the markup gives without a hand: every
;;;;   definition, in the four shapes the copies mark one (DEFINITION-SHAPE:
;;;;   the 4.0 copies' a[@id] holding span.definition "[Definition: ",
;;;;   whatever its id's prefix — XPath 4.0 has 22 on other ids; XSLT 3.0's,
;;;;   XPath and XQuery 3.1's, F&O 3.1's), every error code a copy defines
;;;;   (prose or appendix), every section, every local term
;;;;   reference and every cross-document link into a tracked copy. It is
;;;;   DERIVED ON DEMAND from the eleven tracked copies (the seven 4.0 copies,
;;;;   XSLT 3.0, XPath, XQuery and F&O 3.1), in about a second, and NEVER
;;;;   STORED: committed generated graphs age quietly (the ontology README's
;;;;   lesson; cohesion.ttl was retired for it). TRIPLES emits it in the
;;;;   codebase ontology's vocabulary (:SpecTerm, :SpecRule, :ErrorCode,
;;;;   :defines, :usesTerm, :sameNameAs, :editionOf, :wording, :editionChange,
;;;;   each defined once in spec-cohesion's *LINK-VOCABULARY*), so the
;;;;   project's SPARQL can ask it.
;;;;
;;;;   THE HAND PART (B2), data/spec-geometry.sexp: one row per hand edge,
;;;;   each sentence it rests on held against its copy by spec-links' durable
;;;;   columns (:key :digest :xpath :hash :quote; KEY-ANCHORS fills them,
;;;;   ANCHOR-PROBLEMS checks them and spec-queries' :find places the quote in
;;;;   its section), so a moved sentence fails its row BY NAME (label spec-geometry,
;;;;   test/spec-geometry-tests.lisp). Its first rows are internal record of 2026-12-07 S2's 18
;;;;   layerings, as occludes rows; the cases where the occlusion lens STOPS
;;;;   (a union, a mask, a repair) carry no depth, so the data does not
;;;;   pretend they are layers.
;;;;
;;;; NOT YET (later plans, decision of 2026-12-07): families (B3: :family, :siblings),
;;;; readings that fill a textual gap (B4: :gaps, :readings-of), and the
;;;; declared rules and census targets as groupings (B5). The data file's
;;;; :edge column and the registry are where they go.
;;;;
;;;; Loads cold: every engine call is made by name (DOM), so this file loads
;;;; without the engine; a query then says the engine is not loaded.
;;;;
;;;; USAGE, from lisp-eval (the engine loaded):
;;;;   (load "tools/spec-geometry.lisp")
;;;;   (spec-geometry:queries)                          ; the registry, a line each
;;;;   (spec-geometry:query :term "context position")   ; every definition, its wording, its edition
;;;;   (spec-geometry:query :term-drift)                ; titles defined in own, different words
;;;;   (spec-geometry:query :term-drift :pair '(:xpath-40 :xslt-40))
;;;;   (spec-geometry:query :undefined)                 ; references no tracked copy defines
;;;;   (spec-geometry:query :uses :xslt-40 "dt-focus")  ; who uses a node, in its copy and across
;;;;   (spec-geometry:query :figures)                   ; the read part's figures (reported, not ratcheted)
;;;;   (spec-geometry:query :layers "template rule")    ; a layering: axis, coverage, tie, look-through
;;;;   (spec-geometry:query :layers "xsl:output" "cdata-section-elements") ; one property: a union
;;;;   (spec-geometry:triples)                          ; the read part as Turtle, on demand
;;;;   (spec-geometry:sparql "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
;;;;      SELECT ?t WHERE { ?t :sameNameAs ?u }")       ; the project's SPARQL over the triples
;;;;   (spec-geometry:geometry-problems)                ; the hand rows against the copies, named
;;;;   (spec-geometry:key-anchors)                      ; key a new hand row's sentences, rewrite the file

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; spec-links (the durable columns, MAKE-ROW) and spec-queries (the
  ;; copies, SPEC-DOCUMENT): both load without the engine
  (dolist (file '(("SPEC-LINKS" . "spec-links.lisp") ("SPEC-QUERIES" . "spec-queries.lisp")))
    (unless (find-package (car file))
      (load (merge-pathnames (cdr file) #.(or *compile-file-truename* *load-truename*))))))

(defpackage #:spec-geometry
  (:use #:cl)
  (:local-nicknames (#:sl #:spec-links))
  (:export #:query #:queries #:read-of #:read-part #:forget
           #:term #:term-drift #:undefined #:uses #:figures #:copy-figures
           #:drift-figures #:edition-figures #:resolving-links #:triples #:sparql #:geometry-problems #:shape-problems #:layers
           #:doc-key #:doc-digest #:doc-ids #:doc-definitions
           #:geometry-path #:geometry-rows #:anchor #:anchor-problems
           #:row-name #:key-anchors
           #:*family-40* #:*family-31* #:*editions*))

(in-package #:spec-geometry)

(defparameter *family-40*
  '(:xdm-40 :fn-40 :xpath-40 :xquery-40 :xslt-40 :ser-40 :xslt-streaming-40)
  "The seven 4.0 copies the read part reads (spec-queries' keys). XPath 4.0
   and XQuery 4.0 come from one source, so a term defined in that pair alone
   is set aside when terms are compared (*SHARED-SOURCE*).")

(defparameter *family-31* '(:xslt-30 :xpath-31 :xquery-31 :fn-31)
  "The four earlier copies read for the edition edge (XSLT has no 3.1: its
   3.0 is the edition XSLT 4.0 follows).")

(defparameter *editions*
  '((:xslt-30 . :xslt-40) (:xpath-31 . :xpath-40) (:xquery-31 . :xquery-40) (:fn-31 . :fn-40))
  "(EARLIER . LATER): the edition edge's pairs. A term or an error code is the
   same node in both when it keeps its id (design §1: read for Terms and error
   codes, by hand for Rules — not built here).")

(defparameter *shared-source* '(:xpath-40 :xquery-40)
  "The two 4.0 copies built from one source: a title defined in these two
   alone is not two documents' words, and is set aside (internal record of 2026-12-07 S1).")

(defparameter *url-shapes*
  '((:xpath-40 "xquery-40/xpath-40.html")
    (:xquery-40 "xquery-40/" "xquery-40/xquery-40.html" "xquery-40/Overview.html")
    (:fn-40 "xpath-functions-40/" "xpath-functions-40/Overview.html")
    (:xdm-40 "xpath-datamodel-40/" "xpath-datamodel-40/Overview.html")
    (:xslt-streaming-40 "xslt-streaming-40/" "xslt-streaming-40/Overview.html")
    (:ser-40 "xslt-xquery-serialization-40/" "xslt-xquery-serialization-40/Overview.html")
    (:xslt-40 "xslt-40/" "xslt-40/Overview.html")
    (:xpath-31 "/xpath-31/") (:xquery-31 "/xquery-31/")
    (:fn-31 "/xpath-functions-31/") (:xslt-30 "/xslt-30/"))
  "(KEY SUFFIX...): a cross-document link's URL before its `#' names KEY's
   copy when it ENDS with one of the suffixes, tried in this order (XPath
   4.0's page sits inside XQuery 4.0's directory, so it is tried first). The
   seven 4.0 shapes are internal record of 2026-12-07 S1's (absolute qt4cg.org and relative ../);
   the four 3.1 shapes are the W3C TR directories.")

(defvar *dom-functions* (make-hash-table :test 'equal)
  "NAME -> the engine's DOM function of that name, looked up once per image.")

(defun dom (name &rest args)
  "The engine's DOM function NAME applied to ARGS, looked up by name so this
   file loads without the engine."
  (apply (or (gethash name *dom-functions*)
             (setf (gethash name *dom-functions*)
                   (let* ((p (find-package "CL-XML-VOCABULARIES/DOM"))
                          (s (and p (find-symbol name p))))
                     (if (and s (fboundp s))
                         (symbol-function s)
                         (error "spec-geometry: the engine's DOM ~A is not loaded" name)))))
         args))

(defun lname (node) (dom "LOCAL-NAME" node))

(defun kids (node) (dom "ELEMENT-CHILDREN" node))

(defun attr (node name)
  "NODE's unprefixed attribute NAME's value, or NIL."
  (loop for a in (dom "ATTRIBUTES" node)
        when (and (string= (dom "LOCAL-NAME" a) name)
                  (member (dom "NAMESPACE-URI" a) '(nil "") :test #'equal))
          return (dom "STRING-VALUE" a)))

(defun node-key (node)
  "NODE's identity: a scaffold slice node is made afresh on each access, so
   (its document . its index) is compared by EQUAL (spec-links' NODE-KEY)."
  (if (dom "SLICE-NODE-P" node)
      (cons (dom "SN-DOCUMENT" node) (dom "SN-INDEX" node))
      node))

(defun space-p (c)
  "C is whitespace as internal record of 2026-12-07's prototype folded it (Python's \\s over str:
   ASCII whitespace, the C1 and Unicode spaces, NO-BREAK SPACE among them),
   so a definition written with a no-break space and one with a space are
   the same words."
  (let ((code (char-code c)))
    (or (<= 9 code 13) (<= 28 code 32) (= code #x85) (= code #xA0) (= code #x1680)
        (<= #x2000 code #x200A) (= code #x2028) (= code #x2029) (= code #x202F)
        (= code #x205F) (= code #x3000))))

(defun norm (s)
  "S with each run of whitespace (SPACE-P) one space, trimmed; NIL is \"\"."
  (with-output-to-string (out)
    (let ((pending nil) (started nil))
      (loop for c across (or s "")
            do (if (space-p c)
                   (setf pending started)
                   (progn (when pending (write-char #\Space out))
                          (setf pending nil started t)
                          (write-char c out)))))))

(defun prefix-p (prefix s)
  (and s (>= (length s) (length prefix)) (string= prefix s :end2 (length prefix))))

(defun suffix-p (suffix s)
  (let ((n (length s)) (m (length suffix)))
    (and (>= n m) (string= suffix s :start2 (- n m)))))

(defun url-key (base)
  "The family key whose copy a cross link's URL BASE (before its `#') names,
   by *URL-SHAPES*, or NIL."
  (loop for (key . suffixes) in *url-shapes*
        when (some (lambda (s) (suffix-p s base)) suffixes)
          return key))

(defun section-div-p (node)
  "NODE is a section: div.divN (div1 … div5)."
  (and (string= (lname node) "div")
       (let ((c (attr node "class")))
         (and c (> (length c) 3) (prefix-p "div" c) (digit-char-p (char c 3))))))

(defun section-id (div)
  "A section's id: its own, or the id of the empty a its heading opens with
   (where the copies put it)."
  (or (attr div "id")
      (let ((h (first (kids div))))
        (when (and h (= 2 (length (lname h))) (char= #\h (char (lname h) 0))
                   (digit-char-p (char (lname h) 1)))
          (let ((a (find "a" (kids h) :key #'lname :test #'string=)))
            (and a (attr a "id")))))))

(defun block-of (node)
  "The block holding NODE: its nearest ancestor-or-self p, li, dd, td or div."
  (loop for n = node then (dom "PARENT-NODE" n)
        while (and n (eq (dom "NODE-TYPE" n) :element))
        when (member (lname n) '("p" "li" "dd" "td" "div") :test #'string=)
          return n))

(defun closing-bracket-p (node)
  "NODE is the span.definition \"]\" that closes a definition."
  (and (string= (lname node) "span")
       (equal (attr node "class") "definition")
       (string= (norm (dom "STRING-VALUE" node)) "]")))

(defun definition-text (anchor id)
  "The text of the definition ANCHOR (an a whose id is ID) opens: the text in
   its block from the end of ANCHOR to the closing span.definition \"]\", in
   document order, NORMed; to the end of the block when the bracket is never
   closed (four definitions in the 4.0 copies open one and never close it)."
  (let ((out (make-string-output-stream)) (on nil))
    (labels ((walk (n)
               (dolist (c (dom "CHILD-NODES" n))
                 (case (dom "NODE-TYPE" c)
                   (:text (when on (write-string (dom "STRING-VALUE" c) out)))
                   (:element
                    (cond ((and (not on) (string= (lname c) "a") (equal (attr c "id") id))
                           (setf on t))
                          ((and on (closing-bracket-p c))
                           (return-from definition-text (norm (get-output-stream-string out))))
                          (t (walk c))))))))
      (walk (block-of anchor))
      (norm (get-output-stream-string out)))))

(defun bracket-text (anchor id)
  "The text of a :BRACKET-SPLIT definition (XPath and XQuery 3.1): the text
   in ANCHOR's block after ANCHOR (whose text is \"Definition\"), its leading
   \": \" dropped, to the \"]\" that closes the \"[\" before ANCHOR (brackets
   inside the definition counted), NORMed."
  (let ((out (make-string-output-stream)) (on nil) (depth 0))
    (labels ((finish () (return-from bracket-text
                          (let ((s (norm (get-output-stream-string out))))
                            (norm (if (prefix-p ":" s) (subseq s 1) s)))))
             (take (s)
               (loop for c across s
                     do (case c (#\[ (incf depth)) (#\] (when (zerop depth) (finish)) (decf depth)))
                        (write-char c out)))
             (walk (n)
               (dolist (c (dom "CHILD-NODES" n))
                 (case (dom "NODE-TYPE" c)
                   (:text (when on (take (dom "STRING-VALUE" c))))
                   (:element
                    (if (and (not on) (string= (lname c) "a") (equal (attr c "id") id))
                        (setf on t)
                        (walk c)))))))
      (walk (block-of anchor))
      (finish))))

(defclass doc-read ()
  ((key :initarg :key :reader doc-key)
   (digest :initarg :digest :reader doc-digest
           :documentation "The copy's digest (spec-links' COPY-DIGEST) when read.")
   (ids :initform (make-hash-table :test 'equal) :reader doc-ids
        :documentation "id -> how many elements carry it.")
   (definitions :initform '() :accessor doc-definitions
                :documentation "A plist a definition: :key :id :title :text :section :block.")
   (error-definitions :initform '() :accessor doc-error-definitions
                      :documentation "A plist an error code defined: :key :id :code :shape (:prose, an a[@id^=err-] holding span.error; :appendix, an a[@id^=ERR]) :text :section :block.")
   (termrefs :initform '() :accessor doc-termrefs
             :documentation "A plist a local a.termref: :target :section :block, and :subject once resolved.")
   (error-references :initform '() :accessor doc-error-references
                     :documentation "A plist a local reference to an error code: :target :section.")
   (links :initform '() :accessor doc-links
          :documentation "A plist a cross-document link into a family copy: :to :fragment :section :block, and :subject.")
   (counts :initform (make-hash-table) :reader doc-counts
           :documentation "Markup tallies: :span-definition :openings :span-error :termref :sections."))
  (:documentation "What one tracked copy's markup gives the read part: built
   by READ-COPY, kept per image by READ-OF, never written to a file."))

(defun tally (r what) (incf (gethash what (doc-counts r) 0)))

(defun count-of (r what) (gethash what (doc-counts r) 0))

(defun note-span (r span)
  "Tally SPAN's markup: span.definition (and whether it opens one), span.error."
  (let ((class (attr span "class")))
    (cond ((equal class "definition")
           (tally r :span-definition)
           (when (prefix-p "[Def" (dom "STRING-VALUE" span)) (tally r :openings)))
          ((equal class "error") (tally r :span-error)))))

(defun error-id-code (id)
  "The error code an id names — err-XTDE0540 (XSLT's prose shape) or
   ERRXPST0017 (the appendix shape) — or NIL."
  (cond ((prefix-p "err-" id) (subseq id 4))
        ((and (prefix-p "ERR" id) (> (length id) 3) (upper-case-p (char id 3))) (subseq id 3))))

(defun previous-element (node)
  "NODE's preceding element sibling, or NIL."
  (let ((k (node-key node)) (prev nil))
    (dolist (s (kids (dom "PARENT-NODE" node)))
      (when (equal (node-key s) k) (return prev))
      (setf prev s))))

(defun opening-span-p (node)
  "NODE is a span.definition that opens a definition (\"[Definition: \")."
  (and node (string= (lname node) "span") (equal (attr node "class") "definition")
       (prefix-p "[Def" (dom "STRING-VALUE" node))))

(defun definition-shape (a)
  "The shape in which A, an a[@id], marks a definition, or NIL. Four shapes,
   measured over the eleven copies (internal record of 2026-12-07 S1):
     :OPENING-INSIDE  the 4.0 copies: A holds span.definition \"[Definition: \"
                      (internal record of 2026-12-07 S1's reader; S1's figures count this shape);
     :OPENING-BEFORE  XSLT 3.0: span.definition \"[Definition: \" is A's
                      preceding sibling, A empty, titled;
     :BRACKET-SPLIT   XPath and XQuery 3.1: text \"[\", then A (titled, its
                      text \"Definition\"), then \": \", the definition and
                      a closing \"]\" in the text;
     :TERMDEF         F&O 3.1: span.termdef holds A (untitled) and
                      \"[Definition]\"."
  (let ((span (find "span" (kids a) :key #'lname :test #'string=))
        (parent (dom "PARENT-NODE" a)))
    (cond ((opening-span-p span) :opening-inside)
          ((null (attr a "title"))
           (and (string= (lname parent) "span") (equal (attr parent "class") "termdef")
                (search "[Definition]" (dom "STRING-VALUE" parent))
                :termdef))
          ((string= (norm (dom "STRING-VALUE" a)) "Definition") :bracket-split)
          ((opening-span-p (previous-element a)) :opening-before))))

(defun shape-text (a id shape)
  "The definition's text and title, as (values TEXT TITLE), for A in SHAPE:
   the 4.0 and XSLT 3.0 shapes by DEFINITION-TEXT; :BRACKET-SPLIT by
   BRACKET-TEXT;
   :TERMDEF the block's text after \"[Definition]\", titled by the block's
   first b."
  (ecase shape
    ((:opening-inside :opening-before) (values (definition-text a id) (norm (attr a "title"))))
    (:bracket-split (values (bracket-text a id) (norm (attr a "title"))))
    (:termdef
     (let* ((block (block-of a))
            (s (norm (dom "STRING-VALUE" block)))
            (at (search "[Definition]" s))
            (b (find "b" (kids block) :key #'lname :test #'string=)))
       (values (norm (subseq s (+ at (length "[Definition]"))))
               (if b (norm (dom "STRING-VALUE" b)) id))))))

(defun error-definition (r a id shape section)
  "The plist of an error code A (whose id is ID) defines, in SHAPE. Its
   :TEXT is the defining sentence's block (the Rule node), read for the
   edition edge's same/changed: the paragraph holding A in the prose shape;
   in the appendix shape (dl/dt/a, the sentence in the next dd) that dd."
  (let* ((dt (dom "PARENT-NODE" a))
         (block (if (and (eq shape :appendix) (string= (lname dt) "dt"))
                    (let ((sibs (member (node-key dt) (kids (dom "PARENT-NODE" dt))
                                        :key #'node-key :test #'equal)))
                      (find "dd" (rest sibs) :key #'lname :test #'string=))
                    (block-of a))))
    (list :key (doc-key r) :id id :code (error-id-code id) :shape shape
          :text (norm (and block (dom "STRING-VALUE" block)))
          :section section :block (and block (node-key block)))))

(defun note-definition (r a id section)
  "Record A (an a[@id=ID]) as a definition when it marks one in any of
   DEFINITION-SHAPE's shapes, or as an error code's definition: XSLT's prose
   shape (an a[@id^=err-] holding span.error) or the appendix shape (an
   a[@id^=ERR] with no span)."
  (let* ((shape (definition-shape a))
         (span (find "span" (kids a) :key #'lname :test #'string=))
         (class (and span (attr span "class"))))
    (cond (shape
           (multiple-value-bind (text title) (shape-text a id shape)
             (push (list :key (doc-key r) :id id :title title :text text :shape shape
                         :section section :block (node-key (block-of a)))
                   (doc-definitions r))))
          ((and (equal class "error") (prefix-p "err-" id))
           (push (error-definition r a id :prose section) (doc-error-definitions r)))
          ((and (null span) (prefix-p "ERR" id) (error-id-code id))
           (push (error-definition r a id :appendix section) (doc-error-definitions r))))))

(defparameter *titled-termref-keys* '(:xpath-31 :xquery-31)
  "The copies whose term reference is not an a.termref but a classless
   a[@title != ''] with a local href (measured at S6: 766 such links in
   XPath 3.1, 747 to a #dt- id; 1,676 in XQuery 3.1, 1,609): the 3.1 shape
   of DEFINITION-SHAPE's :BRACKET-SPLIT documents, read the same way.")

(defun note-reference (r a href section)
  "Record A's HREF: a local term reference (a.termref, or in
   *TITLED-TERMREF-KEYS*' copies a classless titled a: a use of a term in this copy), a local
   reference to an error code (#err-CODE, #ERRCODE), and a link whose URL
   names another family copy (a use across documents)."
  (when (or (equal (attr a "class") "termref")
            (and (member (doc-key r) *titled-termref-keys*) (null (attr a "class"))
                 (plusp (length (or (attr a "title") ""))) (prefix-p "#" href)))
    (tally r :termref)
    (when (prefix-p "#" href)
      (push (list :target (subseq href 1) :section section :block (node-key (block-of a)))
            (doc-termrefs r))))
  (when (and (prefix-p "#" href) (error-id-code (subseq href 1)))
    (push (list :target (subseq href 1) :section section) (doc-error-references r)))
  (let ((hash (position #\# href)))
    (when (and hash (plusp hash))
      (let ((to (url-key (subseq href 0 hash))))
        (when to
          (push (list :to to :fragment (subseq href (1+ hash)) :section section
                      :block (node-key (block-of a)))
                (doc-links r)))))))

(defun note-element (r node section)
  "Record what element NODE, in SECTION, gives the read part."
  (let ((id (attr node "id")) (name (lname node)))
    (when id (incf (gethash id (doc-ids r) 0)))
    (cond ((string= name "span") (note-span r node))
          ((string= name "a")
           (when id (note-definition r node id section))
           (let ((href (attr node "href")))
             (when href (note-reference r node href section)))))))

(defun resolve-subjects (r)
  "Give each local term reference and each cross link its SUBJECT, the node
   that uses: the definition (:term ID) or the error code's sentence (:rule
   ID) whose block holds it, else (:section ID). Design §1: uses is Rule or
   Term → Term; a use outside both is the section's."
  (let ((holders (make-hash-table :test 'equal)))
    (dolist (e (doc-error-definitions r))
      (when (getf e :block) (setf (gethash (getf e :block) holders) (list :rule (getf e :id)))))
    (dolist (d (doc-definitions r))
      (setf (gethash (getf d :block) holders) (list :term (getf d :id))))
    (dolist (u (append (doc-termrefs r) (doc-links r)))
      (nconc u (list :subject (or (gethash (getf u :block) holders)
                                   (list :section (getf u :section))))))))

(defun read-copy (key)
  "KEY's tracked copy read: one walk of its raw parse (spec-queries'
   SPEC-DOCUMENT, the engine's SCAFFOLD-PARSE), each element noted in the
   section that holds it (the nearest div.divN, by SECTION-ID)."
  (let ((doc (spec-queries:spec-document key :form :raw))
        (r (make-instance 'doc-read :key key :digest (sl:copy-digest (sl:copy-path key)))))
    (labels ((walk (n section)
               (let ((section (if (section-div-p n)
                                  (let ((id (section-id n)))
                                    (when id (tally r :sections))
                                    id)
                                  section)))
                 (note-element r n section)
                 (dolist (c (kids n)) (walk c section)))))
      (dolist (c (kids doc)) (walk c nil)))
    (setf (doc-definitions r) (nreverse (doc-definitions r))
          (doc-error-definitions r) (nreverse (doc-error-definitions r))
          (doc-termrefs r) (nreverse (doc-termrefs r))
          (doc-error-references r) (nreverse (doc-error-references r))
          (doc-links r) (nreverse (doc-links r)))
    (resolve-subjects r)
    r))

(defvar *reads* (make-hash-table) "KEY -> its DOC-READ, per image (FORGET clears it).")

(defun read-of (key)
  "KEY's DOC-READ, read on first use and kept for the image. A copy that
   moves under a running image is read again: the digest is the key."
  ;; the engine parts and spec-cohesion (TRIPLES' spec IRIs), once
  (unless (find-package "CL-XML-VOCABULARIES/SPEC-COHESION") (sl:ensure-tools))
  (let ((r (gethash key *reads*)))
    (if (and r (string= (doc-digest r) (sl:copy-digest (sl:copy-path key))))
        r
        (setf (gethash key *reads*) (read-copy key)))))

(defun read-part (&optional (keys (append *family-40* *family-31*)))
  "The DOC-READs of KEYS (default the eleven copies), in order."
  (mapcar #'read-of keys))

(defvar *rows* nil "data/spec-geometry.sexp's rows, read once per image (GEOMETRY-ROWS).")

(defun forget ()
  "Drop every read and the hand rows read, so the next query reads afresh."
  (clrhash *reads*)
  (setf *rows* nil))

(defun has-id-p (r id) (plusp (gethash id (doc-ids r) 0)))

(defun dangling-termrefs (r)
  "R's local term references whose target id R does not carry."
  (remove-if (lambda (u) (has-id-p r (getf u :target))) (doc-termrefs r)))

(defun resolving-links (r &optional (into *family-40*))
  "R's cross-document links into the copies INTO, as (values ALL RESOLVING):
   a link resolves when its target copy carries its fragment as an id."
  (let ((all (remove-if-not (lambda (l) (member (getf l :to) into)) (doc-links r))))
    (values all (remove-if-not (lambda (l) (has-id-p (read-of (getf l :to)) (getf l :fragment))) all))))

(defun code-defined-anywhere-p (code)
  "Does any of the eleven copies carry an id defining error CODE (err-CODE
   or ERRCODE)?"
  (some (lambda (r) (or (has-id-p r (concatenate 'string "err-" code))
                        (has-id-p r (concatenate 'string "ERR" code))))
        (read-part)))

(defun copy-figures (key)
  "KEY's read-part figures, as internal record of 2026-12-07 S1 reported them (s1-read-part.txt),
   a plist. Unit: one copy. :DEFINITIONS counts the 4.0 shape
   (:OPENING-INSIDE, S1's reader); :OTHER-SHAPES the definitions read in
   another shape (DEFINITION-SHAPE). :LINKS / :RESOLVING count the links into
   the copy's own generation (the 4.0 copies, or the earlier four). Check 4 of the design: REPORTED, never
   ratcheted — the text is upstream's."
  (let* ((r (read-of key))
         (defs (doc-definitions r))
         (s1 (remove :opening-inside defs :key (lambda (d) (getf d :shape)) :test-not #'eq))
         (dangling (dangling-termrefs r))
         (eref (doc-error-references r))
         (edang (remove-if (lambda (u) (has-id-p r (getf u :target))) eref)))
    (multiple-value-bind (links resolving)
        (resolving-links r (if (member key *family-40*) *family-40* *family-31*))
      (list :definitions (length s1)
            :other-shapes (- (length defs) (length s1))
            :not-dt (count-if-not (lambda (d) (prefix-p "dt-" (getf d :id))) s1)
            :span-definition (count-of r :span-definition) :openings (count-of r :openings)
            :termrefs (count-of r :termref) :local-termrefs (length (doc-termrefs r))
            :dangling (length dangling)
            :dangling-targets (remove-duplicates (mapcar (lambda (u) (getf u :target)) dangling) :test #'string=)
            :span-error (count-of r :span-error)
            :error-definitions (count :prose (doc-error-definitions r) :key (lambda (e) (getf e :shape)))
            :error-references (length eref) :error-dangling (length edang)
            :error-dangling-targets (sort (remove-duplicates (mapcar (lambda (u) (getf u :target)) edang) :test #'string=) #'string<)
            :sections (count-of r :sections)
            :links (length links) :resolving (length resolving)))))

(defun title-table (keys)
  "Folded title (case and whitespace) -> the definitions of KEYS' copies
   carrying it, in KEYS' order."
  (let ((h (make-hash-table :test 'equal)))
    (dolist (k (reverse keys))
      (dolist (d (reverse (doc-definitions (read-of k))))
        (push d (gethash (string-downcase (getf d :title)) h))))
    h))

(defun keys-of (defs) (remove-duplicates (mapcar (lambda (d) (getf d :key)) defs)))

(defun distinct-texts (defs)
  (remove-duplicates (mapcar (lambda (d) (getf d :text)) defs) :test #'string=))

(defun by-reference-p (text)
  "TEXT only points at another document's definition: \"The term X is
   defined in [XDM 4.0] …\" (internal record of 2026-12-07 S1's test: \"is/are defined/described
   in [\", or the text begins \"the term \")."
  (or (some (lambda (p) (search p text))
            '("is defined in [" "are defined in [" "is described in [" "are described in ["))
      (prefix-p "the term " (string-downcase text))))

(defun beyond-pair-p (defs)
  "DEFS (one title's definitions) are in two or more copies, not only the
   XPath/XQuery pair that shares one source."
  (let ((keys (keys-of defs)))
    (and (> (length keys) 1) (set-difference keys *shared-source*))))

(defun own-words-p (defs)
  "Two or more of DEFS define the term in their OWN, different words: more
   than one distinct text that is not BY-REFERENCE-P."
  (> (length (distinct-texts (remove-if (lambda (d) (by-reference-p (getf d :text))) defs))) 1))

(defun drift-figures (&optional (keys *family-40*))
  "The term figures of internal record of 2026-12-07 S1 over KEYS' copies, a plist. Unit: one
   folded title. :MULTI titles in two or more copies; :BEYOND of them
   outside the XPath/XQuery pair alone; :DIFFER / :VERBATIM their text;
   :BY-REFERENCE a differing title one copy only points at; :OWN-WORDS two
   or more copies' own, different words (TERM-DRIFT's titles); :SAME-ID one
   id, different text; :PAIR-ONLY / :PAIR-DIFFER the pair's titles;
   :TWICE-IN-ONE titles defined twice inside one copy."
  (let ((table (title-table keys)) (f (list :multi 0 :beyond 0 :differ 0 :verbatim 0
                                            :by-reference 0 :own-words 0 :same-id 0
                                            :pair-only 0 :pair-differ 0 :twice-in-one 0)))
    (maphash
     (lambda (title defs)
       (declare (ignore title))
       (let ((keys (keys-of defs)) (differs (> (length (distinct-texts defs)) 1)))
         (when (> (length defs) (length keys)) (incf (getf f :twice-in-one)))
         (when (> (length keys) 1)
           (incf (getf f :multi))
           (cond ((beyond-pair-p defs)
                  (incf (getf f :beyond))
                  (incf (getf f (if differs :differ :verbatim)))
                  (when (and differs (some (lambda (d) (by-reference-p (getf d :text))) defs))
                    (incf (getf f :by-reference)))
                  (when (and differs (own-words-p defs)) (incf (getf f :own-words)))
                  (when (and differs (= 1 (length (remove-duplicates (mapcar (lambda (d) (getf d :id)) defs) :test #'string=))))
                    (incf (getf f :same-id))))
                 (t (incf (getf f :pair-only))
                    (when differs (incf (getf f :pair-differ))))))))
     table)
    f))

(defun wording (d defs)
  "How definition D stands to the other definitions DEFS of its title in its
   generation (the same-name edge, design §1): :SOLE (no other copy defines
   it), :BY-REFERENCE (it only points at another document), :IDENTICAL
   (another copy's text is its text), or :OWN-WORDS."
  (cond ((= 1 (length (keys-of defs))) :sole)
        ((by-reference-p (getf d :text)) :by-reference)
        ((some (lambda (o) (and (not (eq (getf o :key) (getf d :key)))
                                (string= (getf o :text) (getf d :text))))
               defs)
         :identical)
        (t :own-words)))

(defun edition-of (key id what)
  "The edition edge of the node ID in KEY's copy, WHAT :DEFINITION or
   :ERROR: (:LATER K2 CHANGE) for an earlier copy, (:EARLIER K0 CHANGE) for
   a later one, CHANGE :SAME, :CHANGED (same id, other text), :NEW (no
   earlier node) or :REMOVED (no later node); NIL for a copy outside
   *EDITIONS*."
  (flet ((node (k) (find id (if (eq what :error)
                                (doc-error-definitions (read-of k))
                                (doc-definitions (read-of k)))
                         :key (lambda (d) (getf d :id)) :test #'string=))
         (change (a b) (cond ((null b) nil)
                             ((string= (getf a :text) (getf b :text)) :same)
                             (t :changed))))
    (let ((later (cdr (assoc key *editions*)))
          (earlier (car (rassoc key *editions*)))
          (self (node key)))
      (cond (later (list :later later (or (change self (node later)) :removed)))
            (earlier (list :earlier earlier (or (change self (node earlier)) :new)))))))

(defun term (title)
  "Every definition of the term TITLE (case and whitespace folded) across the
   eleven copies, a plist each: :key :id :section :wording (WORDING, within
   its generation) :edition (EDITION-OF) :text. Unit: one definition."
  (let ((folded (string-downcase (norm title))) (out '()))
    (dolist (gen (list *family-40* *family-31*))
      (let ((defs (gethash folded (title-table gen))))
        (dolist (d defs)
          (push (list :key (getf d :key) :id (getf d :id) :section (getf d :section)
                      :wording (wording d defs)
                      :edition (edition-of (getf d :key) (getf d :id) :definition)
                      :text (getf d :text))
                out))))
    (nreverse out)))

(defun term-drift (&key pair (keys *family-40*))
  "The titles two or more of KEYS' copies (default the 4.0 family) define in
   their OWN, different words, outside the XPath/XQuery pair alone (55 at
   internal record of 2026-12-07 S1), each (:title T :documents KEYS :definitions ((KEY ID
   TEXT) …)). With PAIR (A B), only the titles both A and B define in their
   own words, A's text differing from B's. Unit: one title."
  (let ((out '()))
    (maphash
     (lambda (title defs)
       (when (and (beyond-pair-p defs) (> (length (distinct-texts defs)) 1) (own-words-p defs))
         (let* ((own (remove-if (lambda (d) (by-reference-p (getf d :text))) defs))
                (a (and pair (find (first pair) own :key (lambda (d) (getf d :key)))))
                (b (and pair (find (second pair) own :key (lambda (d) (getf d :key))))))
           (when (or (null pair) (and a b (string/= (getf a :text) (getf b :text))))
             (push (list :title title :documents (keys-of own)
                         :definitions (mapcar (lambda (d) (list (getf d :key) (getf d :id) (getf d :text))) defs))
                   out)))))
     (title-table keys))
    (sort out #'string< :key (lambda (e) (getf e :title)))))

(defun undefined (&key (keys (append *family-40* *family-31*)))
  "References in KEYS' copies to an error code or a term that nothing
   defines: (:kind :error-code :code C :references ((KEY SECTION) …)) for a
   local reference to a code no tracked copy carries an id for (err-C or
   ERRC), and (:kind :term :key K :target ID :uses N :sections (…)) for a
   local term reference whose target its copy does not carry. Unit: one
   code or one (copy, target)."
  (let ((codes (make-hash-table :test 'equal)) (terms '()))
    (dolist (k keys)
      (let ((r (read-of k)))
        (dolist (u (doc-error-references r))
          (let ((code (error-id-code (getf u :target))))
            (unless (or (has-id-p r (getf u :target)) (code-defined-anywhere-p code))
              (push (list k (getf u :section)) (gethash code codes)))))
        (let ((by (make-hash-table :test 'equal)))
          (dolist (u (dangling-termrefs r)) (push (getf u :section) (gethash (getf u :target) by)))
          (maphash (lambda (target sections)
                     (push (list :kind :term :key k :target target :uses (length sections)
                                 :sections (remove-duplicates sections :test #'equal))
                           terms))
                   by))))
    (append (sort (loop for code being the hash-keys of codes using (hash-value refs)
                        collect (list :kind :error-code :code code :references (reverse refs)))
                  #'string< :key (lambda (e) (getf e :code)))
            (nreverse terms))))

(defun uses (key id &key (keys (append *family-40* *family-31*)))
  "Who uses the node ID of KEY's copy: (:local N :subjects (…)) its copy's
   term references to it, and (:from ((K2 N SUBJECTS) …)) each other copy's
   links to it. A subject is (:term ID), (:rule ID) or (:section ID)
   (RESOLVE-SUBJECTS). Unit: one using copy."
  (flet ((tally-subjects (us) (remove-duplicates (mapcar (lambda (u) (getf u :subject)) us) :test #'equal)))
    (let ((local (remove id (doc-termrefs (read-of key)) :key (lambda (u) (getf u :target)) :test-not #'equal)))
      (list :local (length local) :subjects (tally-subjects local)
            :from (loop for k in keys
                        for links = (remove-if-not (lambda (l) (and (eq (getf l :to) key) (equal (getf l :fragment) id)))
                                                   (doc-links (read-of k)))
                        when links collect (list k (length links) (tally-subjects links)))))))

(defun edition-figures ()
  "For each pair of *EDITIONS*, how the later copy's definitions and error
   codes stand to the earlier's by id: (EARLIER LATER :definitions (:same N
   :changed N :new N :removed N) :errors (…)). Unit: one edition pair."
  (flet ((tally (earlier later reader what)
           (let ((f (list :same 0 :changed 0 :new 0 :removed 0)))
             (dolist (d (funcall reader (read-of later)))
               (incf (getf f (third (edition-of later (getf d :id) what)))))
             (dolist (d (funcall reader (read-of earlier)))
               (when (eq :removed (third (edition-of earlier (getf d :id) what)))
                 (incf (getf f :removed))))
             f)))
    (loop for (earlier . later) in *editions*
          collect (list earlier later
                        :definitions (tally earlier later #'doc-definitions :definition)
                        :errors (tally earlier later #'doc-error-definitions :error)))))

(defun figures ()
  "The read part's figures (design §4 check 4: reported, not ratcheted):
   (:copies ((KEY . COPY-FIGURES) …) :terms DRIFT-FIGURES :editions
   EDITION-FIGURES :undefined-codes (C …)). Unit: one copy, title or pair."
  (list :copies (mapcar (lambda (k) (cons k (copy-figures k))) (append *family-40* *family-31*))
        :terms (drift-figures)
        :editions (edition-figures)
        :undefined-codes (loop for u in (undefined)
                               when (eq (getf u :kind) :error-code) collect (getf u :code))))

(defun triples (&key (keys (append *family-40* *family-31*)))
  "The markup layer of KEYS' copies as Turtle in the ontology's terms
   (spec-cohesion's *LINK-VOCABULARY*, defined in docs/ontology/specs.ttl;
   :SpecAnchor, :anchorId and :inSpec from anchors.ttl), as (values TEXT
   COUNTS). Each node is <spec:KEY#ID> (cl-xml-vocabularies/iri SPEC-IRI):
   a definition a :SpecTerm with its title and :wording; an error code an
   :ErrorCode and a :SpecRule; the div holding either :defines it; a term,
   rule or section :usesTerm each definition its term references and links
   reach; same-titled terms of one generation :sameNameAs both ways; a 4.0
   node :editionOf its 3.1 node with :editionChange. COUNTS is (:terms N
   :error-codes N :defines N :uses N :same-name N :editions N :repeated
   ((KEY ID SECTION) …)), the figures a SPARQL count over TEXT gives back:
   nodes, not definitions — an id a copy carries on two definitions is one
   node, :REPEATED naming its second and later definitions. Built on demand, never committed."
  (let ((esc (lambda (s) (sl::call "ESCAPE-TTL-STRING" "CL-XML-VOCABULARIES/SPEC-COHESION" s)))
        (anchors (make-hash-table :test 'equal)) (uses (make-hash-table :test 'equal))
        (counts (list :terms 0 :error-codes 0 :defines 0 :uses 0 :same-name 0 :editions 0 :repeated nil)))
    (labels ((iri (key id) (format nil "<~A>" (sl::call "SPEC-IRI" "CL-XML-VOCABULARIES/IRI" key id)))
             (spec (key) (sl::call "SPEC-KEY-TO-IRI" "CL-XML-VOCABULARIES/SPEC-COHESION" key))
             (anchor (s key id)
               (unless (gethash (cons key id) anchors)
                 (setf (gethash (cons key id) anchors) t)
                 (format s "~A a :SpecAnchor ; :anchorId \"~A\" ; :inSpec ~A .~%"
                         (iri key id) (funcall esc id) (spec key))))
             (defines (s key section id)
               (when section
                 (anchor s key section)
                 (incf (getf counts :defines))
                 (format s "~A :defines ~A .~%" (iri key section) (iri key id))))
             (definition-p (key id)
               (find id (doc-definitions (read-of key)) :key (lambda (d) (getf d :id)) :test #'string=))
             (use (s key subject to-key to-id)
               (destructuring-bind (kind sid) subject
                 (declare (ignore kind))
                 (when (and sid (definition-p to-key to-id)
                            (not (gethash (list key sid to-key to-id) uses)))
                   (setf (gethash (list key sid to-key to-id) uses) t)
                   (incf (getf counts :uses))
                   (anchor s key sid)
                   (format s "~A :usesTerm ~A .~%" (iri key sid) (iri to-key to-id)))))
             (edition (s key id what)
               (let ((e (edition-of key id what)))
                 (when (and (eq (first e) :earlier) (member (third e) '(:same :changed)))
                   (incf (getf counts :editions))
                   (format s "~A :editionOf ~A ; :editionChange \"~(~A~)\" .~%"
                           (iri key id) (iri (second e) id) (third e))))))
      (values
       (with-output-to-string (s)
         (format s "@prefix : <~A> .~%@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .~%~%"
                 (symbol-value (find-symbol "+ONTOLOGY-BASE+" "CL-XML-VOCABULARIES/SPEC-COHESION")))
         (dolist (gen (list *family-40* *family-31*))
           (let ((table (title-table (intersection gen keys))))
             ;; the terms, with their wording and their same-name edges
             (maphash
              (lambda (title defs)
                (declare (ignore title))
                (dolist (d defs)
                  (let ((key (getf d :key)) (id (getf d :id)))
                    (if (gethash (list :term key id) anchors)
                        (push (list key id (getf d :section)) (getf counts :repeated))
                        (progn (setf (gethash (list :term key id) anchors) t)
                               (anchor s key id)
                               (incf (getf counts :terms))
                               (format s "~A a :SpecTerm ; rdfs:label \"~A\" ; :wording \"~(~A~)\" .~%"
                                       (iri key id) (funcall esc (getf d :title)) (wording d defs))
                               (edition s key id :definition)
                               (dolist (o defs)
                                 (unless (or (eq (getf o :key) key)
                                             (gethash (list :same key id (getf o :key) (getf o :id)) anchors))
                                   (setf (gethash (list :same key id (getf o :key) (getf o :id)) anchors) t)
                                   (incf (getf counts :same-name))
                                   (format s "~A :sameNameAs ~A .~%" (iri key id) (iri (getf o :key) (getf o :id)))))))
                    (defines s key (getf d :section) id))))
              table)))
         (dolist (key keys)
           (let ((r (read-of key)))
             (dolist (e (doc-error-definitions r))
               (anchor s key (getf e :id))
               (incf (getf counts :error-codes))
               (format s "~A a :ErrorCode , :SpecRule ; rdfs:label \"~A\" .~%"
                       (iri key (getf e :id)) (getf e :code))
               (defines s key (getf e :section) (getf e :id))
               (edition s key (getf e :id) :error))
             (dolist (u (doc-termrefs r))
               (use s key (getf u :subject) key (getf u :target)))
             (dolist (l (doc-links r))
               (when (member (getf l :to) keys)
                 (use s key (getf l :subject) (getf l :to) (getf l :fragment)))))))
       counts))))

(defun sparql (text &key (keys (append *family-40* *family-31*)) turtle)
  "TEXT, a SPARQL query, over the graph of KEYS' TRIPLES (or of TURTLE, when
   given: an arm's moved graph): the project's own RDF reader and SPARQL
   evaluator (cl-xml-vocabularies/rdf and /sparql, loaded on first use), as
   citation-graph's QUERY asks its graph."
  (dolist (system '("cl-xml-vocabularies/rdf" "cl-xml-vocabularies/sparql"))
    (unless (find-package (string-upcase system)) (load-without-reload:load-without-reload system)))
  (sl::call "EVALUATE-SPARQL" "CL-XML-VOCABULARIES/SPARQL" text
            :graph (sl::call "READ-TURTLE-FROM-STRING" "CL-XML-VOCABULARIES/RDF"
                             (or turtle (triples :keys keys)))))

(defun geometry-path ()
  "data/spec-geometry.sexp, the hand part (design §4): a row per hand edge."
  (merge-pathnames "data/spec-geometry.sexp" (sl::root)))

(defun geometry-rows (&optional (path (geometry-path)))
  "PATH's rows, each a plist, read with *READ-EVAL* off (keywords, strings
   and lists only), kept until the file's write date moves or FORGET. A row
   is (:EDGE KIND :CASE NAME …); B2's kind is :OCCLUDES, B3-B5 add theirs."
  (let ((stamp (cons (namestring path) (file-write-date path))))
    (if (and *rows* (equal (car *rows*) stamp))
        (cdr *rows*)
        (let ((rows (with-open-file (s path :external-format :utf-8)
                      ;; read in this package, so `nil' is NIL (in KEYWORD it reads :NIL)
                      (let ((*read-eval* nil) (*package* (find-package "SPEC-GEOMETRY")))
                        (loop for form = (read s nil s) until (eq form s) collect form)))))
          (setf *rows* (cons stamp rows))
          rows))))

(defun anchor (a)
  "Anchor A, a plist (:ROLE R :KEY K :FRAGMENT SECTION-ID :QUOTE Q …),
   keyed as spec-links keys a verified quote (its MAKE-ROW): the copy's
   :DIGEST, an :XPATH to the smallest element holding Q, the quote's :HASH,
   and :QUOTE as the copy spells it. An anchor no key can be made for comes
   back with spec-links' :CLASS (:no-fragment, :not-in-raw)."
  (let ((row (sl:make-row (getf a :key) (getf a :fragment) (getf a :quote) nil)))
    (if (getf row :class)
        (list :role (getf a :role) :key (getf a :key) :fragment (getf a :fragment)
              :quote (getf a :quote) :class (getf row :class))
        (list :role (getf a :role) :key (getf a :key) :fragment (getf a :fragment)
              :digest (getf row :digest) :xpath (getf row :xpath) :hash (getf row :hash)
              :quote (getf row :quote)))))

(defun anchor-problems (a)
  "What makes anchor A disagree with its copy, as strings — empty when it
   agrees (design §4 check 1, spec-links' mechanism): the copy's digest is
   A's :DIGEST; A's :XPATH selects exactly one element of the raw copy, its
   text (whitespace collapsed) holding :QUOTE word for word; :HASH is the
   quote's; and spec-queries' :FIND puts the quote in section :FRAGMENT."
  (let ((key (getf a :key)) (quote (getf a :quote)) (xpath (getf a :xpath)) (problems '()))
    (flet ((bad (control &rest args) (push (apply #'format nil control args) problems)))
      (if (getf a :class)
          (bad "no key: spec-links classes it ~(~S~)" (getf a :class))
          (let ((doc (sl::document key))
                (digest (sl:copy-digest (sl:copy-path key))))
            (unless (equal digest (getf a :digest))
              (bad "the copy's digest is ~A, the anchor's ~A" digest (getf a :digest)))
            (let ((n (spec-queries::evaluate (format nil "count(~A)" xpath) doc))
                  (text (sl:collapse (spec-queries::evaluate (format nil "string((~A)[1])" xpath) doc))))
              (unless (string= n "1") (bad "its XPath selects ~A nodes" n))
              (unless (search quote text) (bad "its XPath selects text without the quote")))
            (unless (equal (sl:quote-hash quote) (getf a :hash))
              (bad "the quote's hash is ~A, the anchor's ~A" (sl:quote-hash quote) (getf a :hash)))
            (let ((found (spec-queries:query :find key :text quote)))
              (unless (some (lambda (line) (prefix-p (format nil "~A |" (getf a :fragment)) line))
                            (uiop:split-string found :separator (list #\Newline)))
                (bad "spec-queries :find does not put the quote in section ~A~@[ (it finds: ~A)~]"
                     (getf a :fragment)
                     (let ((s (string-trim " " (subseq found 0 (min 120 (length found))))))
                       (and (plusp (length s)) s)))))))
      (nreverse problems))))

(defun row-name (row)
  "ROW's name in a failure: its case and first component (\"C4 global
   variable\")."
  (format nil "~A ~A" (getf row :case) (first (getf row :components))))

(defun shape-problems (row)
  "What makes occludes ROW's shape disagree with the lens it claims, as
   strings (empty when none): a :FITS or :FITS-WITH-LIMIT row has an :AXIS
   (the depth), a :COVERAGE, a :TIE and a :LOOK-THROUGH (:none when the text
   says there is none), and a :FITS-WITH-LIMIT row its :LIMITS; a :STOPS row
   names its :STOP — a :MERGE keeps a depth per :PROPERTY (an :AXIS and a
   :TIE), while a :UNION, :MASK or :REPAIR carries no :AXIS, :COVERAGE, :TIE
   or :LOOK-THROUGH (no pretended depth); every row has an anchor."
  (let ((problems '()) (lens (getf row :lens)))
    (flet ((bad (control &rest args) (push (apply #'format nil control args) problems))
           (has (k) (not (null (getf row k)))))
      (unless (getf row :anchors) (bad "no anchor"))
      (case lens
        ((:fits :fits-with-limit)
         (dolist (k '(:axis :coverage :tie :look-through))
           (unless (has k) (bad "~(~S~) claims depth but has no ~(~S~)" lens k)))
         (when (has :stop) (bad "~(~S~) has a :stop" lens))
         (when (and (eq lens :fits-with-limit) (not (has :limits))) (bad ":fits-with-limit names no :limits")))
        (:stops
         (case (getf row :stop)
           (:merge
            (dolist (k '(:axis :tie :property))
              (unless (has k) (bad "a :merge keeps a depth per property, but has no ~(~S~)" k))))
           ((:union :mask :repair)
            (dolist (k '(:axis :coverage :tie :look-through))
              (when (has k) (bad "a ~(~S~) has no depth, but carries ~(~S~)" (getf row :stop) k))))
           (t (bad ":stops names no :stop of :merge, :union, :mask or :repair"))))
        (t (bad "its :lens ~(~S~) is not :fits, :fits-with-limit or :stops" lens))))
    (nreverse problems)))

(defun geometry-problems (&optional (rows (geometry-rows)))
  "Every way ROWS (default the data file's) disagree with the copies or with
   their lens, each string led by the row's name (ROW-NAME) and, for an
   anchor, its role: design §4 check 1 (ANCHOR-PROBLEMS) and the lens's
   shape (SHAPE-PROBLEMS). Empty when every row holds."
  (loop for row in rows
        append (mapcar (lambda (p) (format nil "~A: ~A" (row-name row) p)) (shape-problems row))
        append (loop for a in (getf row :anchors)
                     append (mapcar (lambda (p) (format nil "~A, its ~(~A~) anchor (~A §~A): ~A"
                                                        (row-name row) (getf a :role) (getf a :key)
                                                        (getf a :fragment) p))
                                    (anchor-problems a)))))

(defun key-anchors (&optional (path (geometry-path)))
  "Key every anchor of PATH's rows (ANCHOR: spec-links' MAKE-ROW) and write
   the rows back, the file's leading comment kept: the hand writes :ROLE
   :KEY :FRAGMENT and a :QUOTE, this fills :DIGEST :XPATH :HASH and the
   quote as the copy spells it. Run when a row is added or a copy moves
   (the moved row fails check 1 by name until then). Returns the rows."
  (let* ((rows (loop for row in (geometry-rows path)
                     collect (let ((r (copy-list row)))
                               (setf (getf r :anchors) (mapcar #'anchor (getf row :anchors)))
                               r)))
         (header (with-open-file (s path :external-format :utf-8)
                   (loop for line = (read-line s nil)
                         while (and line (or (zerop (length line)) (char= (char line 0) #\;)))
                         collect line))))
    (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-case* :downcase) (*print-right-margin* 100000) (*print-pretty* nil))
        (dolist (line (reverse (member-if (lambda (l) (plusp (length l))) (reverse header))))
          (write-line line s))
        (dolist (row rows)
          (format s "~%(")
          (loop for (k v) on row by #'cddr
                for first = t then nil
                unless (eq k :anchors)
                  do (format s "~:[~% ~;~]~S ~S" first k v))
          (format s "~% :anchors (")
          (loop for a in (getf row :anchors)
                for first = t then nil
                do (format s "~:[~%           ~;~]~S" first a))
          (format s "))~%"))))
    (setf *rows* nil)
    rows))

(defun layers (component &optional property)
  "The layerings (occludes rows) naming COMPONENT (any of a row's
   :COMPONENTS, case folded): each (:case :components :property :lens :stop
   :axis :coverage :tie :look-through :limits :note :sentences ((ROLE KEY
   SECTION QUOTE) …)), the depth in :AXIS nearest layer first. With PROPERTY
   (an attribute, say), the answer is for that one property: a row that
   layers each property answers for it, except where the row names the
   property in :UNION-PROPERTIES (it adds up, no depth: :lens :stops :stop
   :union) or :EXEMPT (no layering stated). Unit: one row. B2 (decision
   1667); the CSS cascade per (component, property) is decision of 2026-12-07's
   question, so PROPERTY is a plain column here."
  (loop for row in (geometry-rows)
        when (and (eq (getf row :edge) :occludes)
                  (member component (getf row :components) :test #'string-equal))
          collect (let ((union (and property (member property (getf row :union-properties) :test #'string-equal)))
                        (exempt (and property (member property (getf row :exempt) :test #'string-equal))))
                    (append
                     (list :case (getf row :case) :components (getf row :components)
                           :property (or property (getf row :property)))
                     (cond (union (list :lens :stops :stop :union
                                        :note (format nil "~A adds up across the layers: a union, no depth" property)))
                           (exempt (list :lens (getf row :lens) :stop (getf row :stop)
                                         :note (format nil "~A is exempt from this layering's tie rule" property)
                                         :axis (getf row :axis)))
                           (t (loop for k in '(:lens :stop :axis :coverage :tie :look-through :limits :note)
                                    when (getf row k) append (list k (getf row k)))))
                     (list :sentences (mapcar (lambda (a) (list (getf a :role) (getf a :key) (getf a :fragment) (getf a :quote)))
                                              (getf row :anchors)))))))

(defparameter *queries*
  '((:term term "TITLE"
     "every definition of a term across the eleven copies, its wording (sole / identical / by-reference / own-words) and its edition edge (same / changed / new / removed)")
    (:term-drift term-drift "[:pair (A B)] [:keys KEYS]"
     "the titles two or more 4.0 copies define in their own, different words (55 at internal record of 2026-12-07 S1); with :pair, only where A's words differ from B's")
    (:undefined undefined "[:keys KEYS]"
     "local references to an error code no tracked copy defines (XTDC0016, XTDE0770, XTTY0570 at internal record of 2026-12-07 S1), and local term references with no target")
    (:uses uses "KEY ID"
     "who uses a node: its copy's term references (by the definition, error rule or section holding each) and every other copy's links to it")
    (:figures figures ""
     "the read part's figures per copy, the term figures, the edition figures (design §4 check 4: reported, not ratcheted)")
    (:layers layers "COMPONENT [PROPERTY]"
     "B2: the hand layerings naming COMPONENT — their ordered layers (axis), coverage, tie rule, look-through and where the occlusion lens stops"))
  "The door's named queries: (NAME FUNCTION ARGUMENTS INTENT). Later plans
   add theirs here: B3 :family and :siblings, B4 :gaps and :readings-of.")

(defun query (name &rest args)
  "Run the named query NAME of *QUERIES* on ARGS."
  (let ((q (assoc name *queries*)))
    (unless q
      (error "spec-geometry: no query ~S (queries: ~{~S~^ ~})" name (mapcar #'first *queries*)))
    (apply (second q) args)))

(defun queries (&optional (stream *standard-output*))
  "Print the registry, one line a query."
  (loop for (name nil args intent) in *queries*
        do (format stream "~&~S~@[ ~A~] — ~A~%" name (and (plusp (length args)) args) intent))
  (values))
