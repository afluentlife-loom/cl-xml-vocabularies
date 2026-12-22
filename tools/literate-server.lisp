;;;; tools/literate-server.lisp — the code as literate views, served on
;;;; localhost (internal record of 2026-11-30, decision of 2026-11-30: "navigate the code and link back
;;;; to the spec").
;;;;
;;;; DESIGN FROM THE CATALOGUE (decision of 2026-11-25; warp's catalogue/). Every view
;;;; is an XSLT stylesheet under tools/literate-server/, run by this engine
;;;; over ONE XML projection of a source file (literate-xhtml: "every new
;;;; view is a stylesheet over one source"). Lisp builds the projection and
;;;; routes requests; it writes no page markup. The links between the code
;;;; and the specifications are an XLink extended link (xlink-linkbase: "the
;;;; spec-citation graph is a linkbase in embryo"), and the system map is a
;;;; DITA map (dita-map-navigation): systems, modules and files are
;;;; topicrefs, rendered by a second stylesheet.
;;;;
;;;; ADDRESSES ARE IDENTITIES. A form is FILE#POINTER, the revision-URI
;;;; pointer the literate weave and the structure editors already use
;;;; (function(p::f), variable(p::*v*), method(…), form(n)) — never a line,
;;;; so a form moved within its file keeps its address and its page.
;;;;
;;;; THE PROJECTION of a file (PROJECT-FILE): its segments in order — the
;;;; comment runs as prose, the forms with their pointer, docstring, lambda
;;;; list, source text, the names they call, the error codes they raise (a
;;;; code in the form's text outside its docstring, as code-document books
;;;; it), their callers (cg:, when the call graph is built), their spec
;;;; citations (citation-document's sites, each resolved to an anchor and a
;;;; canonical URL by spec-cohesion's tables) and the corpus cases the case
;;;; register records with a code the form raises (a link through the code,
;;;; not a measured coverage — "where known"); the feedback notes on its
;;;; addresses; and which .lisp paths named in its text the served tree
;;;; holds, so a view links only to a file that is there.
;;;;
;;;; THE PUBLISHED VIEW (*PUBLISHED*) is served from a public snapshot's
;;;; checkout (tools/public-snapshot.sh): records are not linked (the
;;;; snapshot's text already reads "internal record plan-NNNN"), the /record
;;;; route answers 404, no spec copy is linked in either mode (a spec link
;;;; is its canonical URL), and the feedback form is off unless asked for.
;;;;
;;;; THE SPECS AS A CACHE (data/spec-cache.sexp; FILL-SPEC-CACHE,
;;;; VERIFY-SPEC-CACHE): the corpus service's pattern — a read-only,
;;;; digest-checked copy per manifest row under the XDG cache, seeded from
;;;; specs/ only. A row whose file specs/ lacks is refused as a download.
;;;; The one exception is a FETCHED row (internal record of 2026-12-01, decision of 2026-11-30): a
;;;; specification the code cites that specs/ does not hold, downloaded once
;;;; by FETCH-SPEC — called by hand, never by the fill — from its canonical
;;;; URL into the cache (never a tracked path), a redirect followed only on
;;;; its own host. A § citation of such a specification resolves through the
;;;; section table read from its cached copy (CACHED-SECTIONS, sections.xsl).
;;;;
;;;;   (asdf:load-system "cl-xml-vocabularies/literate-server")
;;;;   (literate-server:start)            ; http://127.0.0.1:5074/

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:literate-server
  (:use #:cl)
  (:local-nicknames (#:sp #:cl-xml-vocabularies/source-parse)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion)
                    (#:web #:cl-xml-vocabularies/web)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:project-file #:project-system #:render #:linkbase #:coverage #:make-app #:start #:stop
           #:spec-manifest #:write-spec-manifest #:fill-spec-cache #:verify-spec-cache
           #:post-note #:address #:*root* #:*published* #:*feedback* #:*ledger* #:*cache-root*))

(in-package #:literate-server)

(defvar *root* nil
  "The tree served, a checkout (the development tree, or a public snapshot's);
   NIL means this system's source directory.")

(defvar *published* nil
  "True for the published view: no record is linked and /record answers 404.")

(defvar *feedback* t
  "True when every page carries the feedback note and POST /feedback writes
   the ledger.")

(defvar *ledger* nil
  "The feedback ledger's path; NIL means the served tree's
   data/literate-feedback.xml.")

(defvar *cache-root* nil
  "The spec cache's root; NIL means $XDG_CACHE_HOME/cl-xml-vocabularies/specs/.")

(defvar *spec-rows* nil
  "The spec cache manifest's rows the resolver reads a fetched copy's section
   table through; NIL means data/spec-cache.sexp's (SPEC-MANIFEST).")

(defvar *memo* (make-hash-table :test 'equal :synchronized t)
  "(KIND . KEY) -> a value computed once per image: a tree's file set, its
   case index, its linkbase, a parsed stylesheet, a spec anchor's presence.")

(defmacro memo ((kind key) &body body)
  "BODY's value, computed once per image for (KIND . KEY)."
  (let ((k (gensym "K")))
    `(let ((,k (cons ,kind ,key)))
       (multiple-value-bind (v found) (gethash ,k *memo*)
         (if found v (setf (gethash ,k *memo*) (progn ,@body)))))))

(defun here ()
  "This system's checkout: the stylesheets and the spec manifest come from it."
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun root ()
  (uiop:ensure-directory-pathname (or *root* (here))))

(defun slurp (path) (uiop:read-file-string path :external-format :utf-8))

(defun esc (s)
  "S (a string, or anything printed) escaped for XML text and double-quoted
   attributes; a character XML 1.0 forbids becomes U+FFFD."
  (with-output-to-string (o)
    (loop for c across (if (stringp s) s (princ-to-string s))
          do (case c
               (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o))
               (#\" (write-string "&quot;" o))
               (t (write-char (if (or (char>= c #\Space) (member c '(#\Tab #\Newline #\Return)))
                                  c
                                  (code-char #xFFFD))
                              o))))))

(defun address (rel pointer)
  "A form's address: its file and its revision-URI pointer, never a line."
  (format nil "~a#~a" rel pointer))

(defun typed-id (pointer)
  "POINTER as an XML id, by rev-uri's one encoder (the literate weave's
   xml:id)."
  (rev-uri:encode-pointer pointer))

(defun tree-files (&optional (root (root)))
  "The served tree's files, relative paths in a hash set: its tracked files
   when it is a git checkout (a public snapshot's clone is), else every file
   under it. A view links a path only when it is here."
  (memo (:tree-files (namestring root))
    (let ((set (make-hash-table :test 'equal)))
      (if (probe-file (merge-pathnames ".git" root))
          (dolist (f (uiop:split-string
                      (uiop:run-program (list "git" "-C" (namestring root) "ls-files")
                                        :output :string)
                      :separator '(#\Newline)))
            (when (plusp (length f)) (setf (gethash f set) t)))
          (let ((base (length (namestring (truename root)))))
            (uiop:collect-sub*directories
             root t t
             (lambda (d)
               (dolist (f (uiop:directory-files d))
                 (setf (gethash (subseq (namestring (truename f)) base) set) t))))))
      set)))

(defun source-path (rel &optional (root (root)))
  "REL's pathname when it names a .lisp file of the served tree, else NIL:
   no absolute path, no `..', nothing the tree does not hold."
  (when (and (stringp rel) (plusp (length rel))
             (char/= (char rel 0) #\/)
             (not (search ".." rel))
             (uiop:string-suffix-p rel ".lisp")
             (gethash rel (tree-files root)))
    (probe-file (merge-pathnames rel root))))

(defun case-index (&optional (root (root)))
  "Error code -> the case register's rows recording it, in register order:
   (SUITE CORPUS SET CASE OUTCOME CODE DIGEST REASON), test/case-register.sexp
   (internal record of 2026-11-29). The register books only what is not a plain pass, and a row
   names a case's code, not the code that produced it: a form raising C is
   joined to the cases recording C — a link through the code, \"where
   known\", not a measured coverage."
  (memo (:cases (namestring root))
    (let ((index (make-hash-table :test 'equal))
          (file (merge-pathnames "test/case-register.sexp" root)))
      (when (probe-file file)
        (let ((data (with-open-file (in file :external-format :utf-8)
                      (with-standard-io-syntax
                        (let ((*read-eval* nil) (*package* (find-package '#:literate-server)))
                          (read in))))))
          (dolist (row (reverse (getf data :rows)))
            (let ((code (sixth row)))
              (when (stringp code) (push row (gethash code index)))))))
      index)))

(defparameter +cases-per-code+ 12
  "How many of a code's register rows a form page and the linkbase carry: a
   code such as XPTY0004 is recorded by hundreds of cases, and the rows past
   the first few say no more about the form.")

(defun anchor-present-p (key anchor)
  "Does the tracked document of spec KEY have the id ANCHOR? :UNTRACKED when
   no tracked document is keyed KEY. Read by spec-queries' POINTER over the
   raw tracked markup (the engine's XPointer resolver), never by a text
   search."
  (memo (:anchor (cons key anchor))
    (unless (find-package "SPEC-QUERIES")
      (load (merge-pathnames "tools/spec-queries.lisp" (here))))
    (let ((files (symbol-value (find-symbol "*SPEC-FILES*" "SPEC-QUERIES")))
          (alias (funcall (find-symbol "CANONICAL-KEY" "SPEC-QUERIES") key)))
      (if (not (assoc alias files))
          :untracked
          (and (ignore-errors (funcall (find-symbol "POINTER" "SPEC-QUERIES") alias anchor)) t)))))

(defun cached-sections (key &key (rows (or *spec-rows* (spec-manifest))) (cache-root *cache-root*))
  "The section table of the fetched specification KEY (a keyword): ((NUMBER
   ANCHOR TITLE URL) …), read by sections.xsl from the engine's HTML parse of
   each cached copy of a fetched row keyed KEY, URL the row's (the page that
   holds the anchor, for a multipage specification). NIL when no such copy
   is in the cache. Once per image for each set of copies."
  (let ((copies (loop for row in rows
                      for copy = (and (fetched-p row) (string-equal (getf row :key) key)
                                      (probe-file (merge-pathnames (getf row :file) (cache-dir row cache-root))))
                      when copy collect (cons copy (getf row :url)))))
    (when copies
      (memo (:cached-sections (mapcar (lambda (c) (namestring (car c))) copies))
        (loop for (copy . url) in copies
              nconc (loop for line in (uiop:split-string
                                       (xslt:transform-to-string
                                        (stylesheet "sections")
                                        ;; octets, so the parser reads the copy's
                                        ;; own encoding (XSLT 1.0's is ISO-8859-1)
                                        (dom:parse-html-document (alexandria:read-file-into-byte-vector copy)
                                                                 :base-uri url)
                                        :base-uri (namestring (merge-pathnames "tools/literate-server/sections.xsl" (here))))
                                       :separator '(#\Newline))
                          for fields = (uiop:split-string line :separator '(#\Tab))
                          when (= 3 (length fields))
                            collect (append fields (list url))))))))

(defun resolve-cite (kind ref key)
  "A spec citation's link, as a plist :STATUS :ANCHOR :URL :TITLE :SPEC-TITLE.
   KIND is citation-document's (:SPEC-SECTION, :SPEC-FRAGMENT, …), REF its
   ref (`§3.1', `#id'), KEY the spec keyword spec-cohesion believes. STATUS:
     :resolved     an anchor — a section by the derived table, or by the
                   section table of a fetched copy in the cache
                   (CACHED-SECTIONS; URL is then its page's), a fragment
                   the tracked document has; URL is url-base#anchor
     :no-section   a section number the spec's derived table lacks
     :untabled     a section of a spec with no derived table
     :no-anchor    a fragment the tracked document lacks
     :untracked    a fragment of a spec with no tracked document
     :no-spec      no specification is attributed
     :other        not a spec anchor (a grammar anchor, a test id, a project
                   document's section)
   Any status but :resolved and :other carries the spec's landing page as URL
   when its url-base is known."
  (let* ((meta (and key (cdr (assoc key sc::*spec-meta*))))
         (base (getf meta :url-base))
         (spec-title (getf meta :title)))
    (flet ((out (status &optional anchor title (base base))
             (list :status status :anchor anchor :title title :spec-title spec-title
                   :url (cond ((and base anchor (eq status :resolved)) (format nil "~a#~a" base anchor))
                              ((member status '(:other :no-spec)) nil)
                              (t base)))))
      (cond
        ((not (member kind '(:spec-section :spec-fragment))) (out :other))
        ((null key) (out :no-spec))
        ((eq kind :spec-section)
         (let* ((number (string-left-trim "§" ref))
                (entry (sc::section-entry number key))
                (cached (and (not entry) (not (assoc key sc::*derived-section-titles*))
                             (cached-sections key))))
           (cond (entry (out :resolved (getf entry :anchor) (getf entry :title)))
                 ((assoc key sc::*derived-section-titles*) (out :no-section))
                 (cached (let ((row (assoc number cached :test #'string=)))
                           (if row
                               (out :resolved (second row) (third row) (fourth row))
                               (out :no-section))))
                 (t (out :untabled)))))
        (t
         (let* ((anchor (string-left-trim "#" ref))
                (present (anchor-present-p key anchor)))
           (case present
             (:untracked (out :untracked anchor))
             ((nil) (out :no-anchor anchor))
             (t (out :resolved anchor)))))))))

(defun cl-operator-p (name)
  "Is NAME (as read, upper case) an external symbol of COMMON-LISP?"
  (eq :external (nth-value 1 (find-symbol name '#:common-lisp))))

(defun operator-names (nodes)
  "The names in operator position anywhere in NODES (source-parse nodes),
   COMMON-LISP's own left out, each once, in first-seen order: what a form
   calls as far as its text says (a binding list's first variable reads as
   one too — this is a reading, not the call graph)."
  (let ((seen '()))
    (labels ((walk (n)
               (when (eq (sp:node-kind n) :list)
                 (let ((head (first (citation-document::code-children n))))
                   (when (and head (eq (sp:node-kind head) :token) (sp:node-name head)
                              (not (cl-operator-p (sp:node-name head))))
                     (pushnew (string-downcase (sp:node-name head)) seen :test #'string=))))
               (mapc #'walk (sp:node-children n))))
      (mapc #'walk nodes))
    (nreverse seen)))

(defun raised-codes (text doc)
  "The W3C-shaped error codes in TEXT (a form's source) more often than in
   DOC (its docstring): a code its documentation only names is prose, not a
   raise — code-document's booking."
  (let ((counts '()))
    (flet ((tally (s delta)
             (cl-ppcre:do-matches-as-strings (c "(?<![A-Za-z0-9])[A-Z]{4}[0-9]{4}(?![0-9])" (or s ""))
               (let ((p (assoc c counts :test #'string=)))
                 (if p (incf (cdr p) delta) (push (cons c delta) counts))))))
      (tally text 1)
      (tally doc -1))
    (sort (mapcar #'car (remove-if-not #'plusp counts :key #'cdr)) #'string<)))

(defun definition-facts (source node)
  "NODE's (a top-level source-parse node) documentation, lambda list and body
   as a plist :DOC :LAMBDA-LIST :BODY — citation-document's docstring rule."
  (let* ((kids (citation-document::code-children node))
         (head (and kids (eq (sp:node-kind (first kids)) :token) (sp:node-name (first kids))))
         (doc (find-if (lambda (k) (and (eq (sp:node-kind k) :string)
                                        (citation-document::docstring-p k (list node k))))
                       kids))
         (ll (cond ((member head '("DEFUN" "DEFMACRO" "DEFGENERIC") :test #'equal) (third kids))
                   ((equal head "DEFMETHOD")
                    (find :list kids :key #'sp:node-kind :start 2)))))
    (list :doc (and doc (sp:node-text doc))
          :lambda-list (and ll (sp:node-source-text source ll))
          :body (remove-if (lambda (k) (or (eq k doc) (eq k ll))) (cddr kids)))))

(defun resolved-cite (cite)
  "CITE (a citation-document plist) with its spec key and RESOLVE-CITE's link."
  (let ((key (sc:edge-spec-key cite)))
    (append (list :key key :ref (getf cite :spec-id) :kind (getf cite :kind)
                  :role (or (getf cite :role) "cites") :carrier (getf cite :carrier)
                  :line (getf cite :line))
            (resolve-cite (getf cite :kind) (getf cite :spec-id) key))))

(defun cites-by-pointer (path rel)
  "(values TABLE FILE-CITES): pointer -> the resolved citations its definition
   holds, a ;;; section's citations given to each member; and the file's
   own (its header and the comments outside every definition)."
  (let ((table (make-hash-table :test 'equal)) (file '()))
    (unless (sc::skip-directory-p rel)
      (multiple-value-bind (sites file-level) (citation-document:file-citations path rel)
        (dolist (s sites)
          (let ((cites (mapcar #'resolved-cite (citation-document::site-cites s))))
            (ecase (citation-document::site-scope s)
              (:file (setf file (append file cites)))
              (:section (dolist (m (citation-document::site-members s))
                          (setf (gethash m table) (append (gethash m table) cites))))
              (:definition (let ((p (citation-document::site-pointer s)))
                             (setf (gethash p table) (append (gethash p table) cites)))))))
        (setf file (append file (mapcar #'resolved-cite file-level)))))
    (values table file)))

(defun segments (text)
  "TEXT's segments in order, each a plist: (:KIND :FORM :START :TEXT :ID :HEAD
   :NAME) for a top-level form, :ID its revision-URI pointer; (:KIND :COMMENT
   :START :LINES :TEXT) for a run of lines beginning `;'; (:KIND :RAW :START
   :TEXT) for any other run of non-blank lines between forms. The forms are
   rev-uri's lexical scan (SCAN-FORMS, FORM-POINTERS: nothing is read), so a
   form here is a form there — the literate weave's own scan refuses a file
   whose line scan and form scan disagree (src/fn/abs.lisp, say)."
  (let ((segs '()) (pos 0))
    (flet ((gap (from to)
             (let ((run '()) (run-kind nil) (run-start nil))
               (flet ((flush ()
                        (when run
                          (let ((lines (nreverse run)))
                            (push (if (eq run-kind :comment)
                                      (list :kind :comment :start run-start :lines lines
                                            :text (format nil "~{~a~^~%~}" lines))
                                      (list :kind :raw :start run-start :text (format nil "~{~a~^~%~}" lines)))
                                  segs))
                          (setf run '() run-kind nil))))
                 (loop with p = from
                       while (< p to)
                       do (let* ((e (or (position #\Newline text :start p :end to) to))
                                 (line (string-right-trim '(#\Return) (subseq text p e)))
                                 (trimmed (string-left-trim '(#\Space #\Tab) line))
                                 (kind (cond ((string= trimmed "") nil)
                                             ((char= (char line 0) #\;) :comment)
                                             (t :raw))))
                            (cond ((null kind) (flush))
                                  (t (unless (eq kind run-kind) (flush) (setf run-kind kind run-start p))
                                     (push line run)))
                            (setf p (1+ e))))
                 (flush)))))
      (loop for r in (rev-uri:scan-forms text)
            for id in (rev-uri:form-pointers text)
            do (gap pos (getf r :start))
               (let ((name (getf r :name)))
                 (push (list :kind :form :start (getf r :start) :text (subseq text (getf r :start) (getf r :end))
                             :id id :head (or (getf r :head) "form")
                             :name (cond ((null name) "")
                                         ((search "::" name) (subseq name (+ 2 (search "::" name))))
                                         (t name)))
                       segs))
               (setf pos (getf r :end)))
      (gap pos (length text)))
    (nreverse segs)))

(defun comment-paragraphs (prefix lines)
  "LINES of a comment run with PREFIX (`;;;;', `;;') stripped, as paragraphs
   (lists of lines) split at the run's empty lines — the weave's reading."
  (let ((paras '()) (cur '()))
    (dolist (l lines)
      (let ((body (if (string= l prefix) "" (subseq l (min (length l) (1+ (length prefix)))))))
        (if (string= body "")
            (when cur (push (nreverse cur) paras) (setf cur '()))
            (push body cur))))
    (when cur (push (nreverse cur) paras))
    (nreverse paras)))

(defun file-model (rel &optional (root (root)))
  "REL's model, a list of segments in file order, each a plist: (:KIND :COMMENT
   :LINE :PREFIX :PARAS), (:KIND :RAW :LINE :TEXT), or (:KIND :FORM :POINTER
   :HEAD :NAME :LINE :END-LINE :TEXT :DOC :LAMBDA-LIST :CALLS :RAISES :CITES).
   Segments and pointers are SEGMENTS' (rev-uri's lexical scan: nothing is
   read); the facts of a form are source-parse's. Second value: the file's
   own citations."
  (let* ((path (source-path rel root))
         (text (slurp path))
         (source (sp:parse-source text))
         (nodes (make-hash-table)))
    (dolist (n (sp:source-forms source)) (setf (gethash (sp:node-start n) nodes) n))
    (multiple-value-bind (cites file-cites) (cites-by-pointer path rel)
      (values
       (loop for s in (segments text)
             for start = (getf s :start)
             for line = (1+ (count #\Newline text :end start))
             collect
             (ecase (getf s :kind)
               (:comment
                (let ((prefix (literate::%comment-prefix (getf s :lines))))
                  (if prefix
                      (list :kind :comment :line line :prefix prefix
                            :paras (comment-paragraphs prefix (getf s :lines)))
                      (list :kind :raw :line line :text (getf s :text)))))
               (:raw (list :kind :raw :line line :text (getf s :text)))
               (:form
                (let* ((node (gethash start nodes))
                       (facts (and node (definition-facts source node)))
                       (form-text (getf s :text)))
                  (list :kind :form :pointer (getf s :id) :head (getf s :head) :name (getf s :name)
                        :line line :end-line (+ line (count #\Newline (string-right-trim '(#\Newline) form-text)))
                        :text form-text :doc (getf facts :doc) :lambda-list (getf facts :lambda-list)
                        :calls (operator-names (getf facts :body))
                        :raises (raised-codes form-text (getf facts :doc))
                        :cites (gethash (getf s :id) cites))))))
       file-cites))))

(defparameter +path-pattern+ "(?:src|tools|test|xforms|scxml)/[A-Za-z0-9_./+-]*\\.lisp"
  "A .lisp path as prose names it: the views' file links. The one pattern —
   the projection lists its matches with whether the tree holds each, and the
   stylesheets split the prose by it (projection/@path-pattern).")

(defparameter +record-pattern+ "plan-[0-9]{4}"
  "A record id as prose names it; linked to its record only in the local view.")

(defun record-file (id &optional (root (root)))
  "The served tree's record file for ID (internal record docs/investigations/ID-….xml), or NIL."
  (let ((prefix (format nil "docs/investigations/~a-" id)))
    (loop for f being the hash-keys of (tree-files root)
          when (and (uiop:string-prefix-p prefix f) (uiop:string-suffix-p f ".xml")
                    (not (find #\/ f :start (length prefix))))
            return f)))

(defun cg-callers (name)
  "cg:'s callers of NAME as short names, or NIL when the call graph is not
   built (START builds it; a cell never does)."
  (let ((callers (and (find-package "CG") (find-symbol "CALLERS" "CG")))
        (graph (and (find-package "CG") (find-symbol "*GRAPH*" "CG"))))
    (when (and callers graph (boundp graph) (symbol-value graph))
      (mapcar (lambda (s) (string-downcase (subseq s (1+ (or (position #\: s :from-end t) -1)))))
              (ignore-errors (funcall callers (string-upcase name)))))))

(defun write-cite (o element c)
  "Resolved citation C as an empty ELEMENT on stream O."
  (format o "<~a kind=\"~(~a~)\" ref=\"~a\" key=\"~(~a~)\" role=\"~a\" status=\"~(~a~)\"~@[ anchor=\"~a\"~]~@[ url=\"~a\"~]~@[ title=\"~a\"~]~@[ spec-title=\"~a\"~]/>~%"
          element (getf c :kind) (esc (getf c :ref)) (or (getf c :key) "") (esc (getf c :role))
          (getf c :status) (and (getf c :anchor) (esc (getf c :anchor)))
          (and (getf c :url) (esc (getf c :url))) (and (getf c :title) (esc (getf c :title)))
          (and (getf c :spec-title) (esc (getf c :spec-title)))))

(defun write-form (o rel seg cases)
  "Form segment SEG of REL as a <form> on stream O; CASES the code index."
  (format o "<form pointer=\"~a\" id=\"~a\" address=\"~a\" head=\"~a\" name=\"~a\" line=\"~d\" end-line=\"~d\">~%"
          (esc (getf seg :pointer)) (esc (typed-id (getf seg :pointer)))
          (esc (address rel (getf seg :pointer))) (esc (getf seg :head)) (esc (getf seg :name))
          (getf seg :line) (getf seg :end-line))
  (when (getf seg :lambda-list) (format o "<lambda-list>~a</lambda-list>~%" (esc (getf seg :lambda-list))))
  (when (getf seg :doc) (format o "<doc>~a</doc>~%" (esc (getf seg :doc))))
  (format o "<code>~a</code>~%" (esc (getf seg :text)))
  (dolist (c (getf seg :calls)) (format o "<call name=\"~a\"/>" (esc c)))
  (dolist (code (getf seg :raises))
    (let ((rows (gethash code cases)))
      (format o "<raise code=\"~a\" cases=\"~d\">" code (length rows))
      (loop for (suite corpus set name outcome) in rows
            repeat +cases-per-code+
            do (format o "<case suite=\"~a\" corpus=\"~a\" set=\"~a\" name=\"~a\" outcome=\"~a\"/>"
                       (esc suite) (esc corpus) (esc set) (esc name) (esc outcome)))
      (format o "</raise>~%")))
  (dolist (c (cg-callers (getf seg :name))) (format o "<caller name=\"~a\"/>" (esc c)))
  (dolist (c (getf seg :cites)) (write-cite o "cite" c))
  (format o "</form>~%"))

(defun ledger-path ()
  (or *ledger* (merge-pathnames "data/literate-feedback.xml" (root))))

(defun ledger-element ()
  "The feedback ledger's document element as text, for a projection to carry
   (the stylesheets select a page's notes from it), or an empty ledger."
  (let ((p (probe-file (ledger-path))))
    (if p
        (let* ((text (slurp p))
               (start (search "<feedback" text)))
          (if start (subseq text start) "<feedback xmlns=\"urn:cl-xml-vocabularies:literate-feedback\"/>"))
        "<feedback xmlns=\"urn:cl-xml-vocabularies:literate-feedback\"/>")))

(defun projection-text (rel root)
  "PROJECT-FILE's document, made afresh."
  (progn
    (multiple-value-bind (segments file-cites) (file-model rel root)
      (let ((cases (case-index root))
            (text (slurp (source-path rel root))))
        (with-output-to-string (o)
          (format o "<file xmlns=\"urn:cl-xml-vocabularies:literate-server\" path=\"~a\" published=\"~:[no~;yes~]\" feedback=\"~:[no~;yes~]\" path-pattern=\"~a\" record-pattern=\"~a\">~%"
                  (esc rel) *published* *feedback* (esc +path-pattern+) +record-pattern+)
          (dolist (s segments)
            (ecase (getf s :kind)
              (:comment
               (format o "<comment line=\"~d\" prefix=\"~a\">" (getf s :line) (getf s :prefix))
               (dolist (p (getf s :paras)) (format o "<p>~a</p>" (esc (format nil "~{~a~^~%~}" p))))
               (format o "</comment>~%"))
              (:raw (format o "<raw line=\"~d\">~a</raw>~%" (getf s :line) (esc (getf s :text))))
              (:form (write-form o rel s cases))))
          (dolist (c file-cites) (write-cite o "file-cite" c))
          (let ((seen '()))
            (cl-ppcre:do-matches-as-strings (p +path-pattern+ text)
              (unless (member p seen :test #'string=)
                (push p seen)
                (format o "<path name=\"~a\" shipped=\"~:[no~;yes~]\"/>~%" (esc p) (source-path p root)))))
          (let ((seen '()))
            (cl-ppcre:do-matches-as-strings (id +record-pattern+ text)
              (let ((file (and (not (member id seen :test #'string=)) (record-file id root))))
                (push id seen)
                (when file (format o "<record id=\"~a\" file=\"~a\"/>~%" id (esc file))))))
          (write-string (ledger-element) o)
          (format o "</file>~%"))))))

(defun project-file (rel &key (root (root)))
  "REL's projection, the one XML document every view of it is a stylesheet
   over (the header of this file says what it carries); NIL when REL is not
   a .lisp file of the tree. Made once per state of the file and the ledger
   (their write dates) and of the view's flags."
  (let ((path (source-path rel root)))
    (when path
      (memo (:projection (list (namestring root) rel (file-write-date path)
                               (ignore-errors (file-write-date (ledger-path))) *published* *feedback*))
        (projection-text rel root)))))

(defun stylesheet (name)
  "tools/literate-server/NAME.xsl parsed, re-read when the file changes (so a
   view is edited and reloaded with the server running)."
  (let* ((path (merge-pathnames (format nil "tools/literate-server/~a.xsl" name) (here)))
         (stamp (file-write-date path)))
    (memo (:stylesheet (cons name stamp))
      (dom:scaffold-parse path))))

(defvar *parsed* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "A source string (a projection, the linkbase, the map) -> its parsed tree,
   kept while the string lives: the memoised projections and linkbase are
   parsed once, not per request.")

(defun render (name source &rest params)
  "View NAME (tools/literate-server/NAME.xsl) over SOURCE, an XML string, with
   PARAMS a plist of parameter names and string values: the serialized page.
   A source string is parsed once while it lives (*PARSED*)."
  (xslt:transform-to-string
   (stylesheet name)
   (or (gethash source *parsed*)
       (setf (gethash source *parsed*) (dom:parse-xml (coerce source '(simple-array character (*))))))
   :base-uri (namestring (merge-pathnames (format nil "tools/literate-server/~a.xsl" name) (here)))
   :parameters (loop for (k v) on params by #'cddr
                     collect (cons (string-downcase (string k)) (or v "")))))

(defun uri-escape (s)
  "S with every character a URI reference may not carry as written
   percent-encoded (UTF-8): a pointer's space, quote, angle brackets …"
  (with-output-to-string (o)
    (loop for c across s
          do (if (or (alphanumericp c) (and (char< c (code-char 128)) (find c "-._~!$&'()*+,;=:@/?")))
                 (write-char c o)
                 (loop for b across (babel:string-to-octets (string c) :encoding :utf-8)
                       do (format o "%~2,'0X" b))))))

(defun source-files (&optional (root (root)))
  "The tree's src/ .lisp files, sorted: what the linkbase covers by default."
  (sort (loop for f being the hash-keys of (tree-files root)
              when (and (uiop:string-prefix-p "src/" f) (uiop:string-suffix-p f ".lisp"))
                collect f)
        #'string<))

(defparameter +arcroles+ '("cites" "implements" "implemented-by" "exercised-by")
  "Every arcrole LINKBASE writes (under urn:cl-xml-vocabularies:literate-server:),
   and the only ones: each is defined in docs/ontology/specs.ttl (spec-cohesion's
   *LINK-VOCABULARY*), which tools/ontology-terms.lisp holds by reading this
   list (internal record of 2026-12-02). A new kind of arc is a row here and a definition there.")

(defparameter +roles+ '("spec-citations")
  "The role of the extended link LINKBASE writes (the first), declared and
   defined as +ARCROLES+ are.")

(defun link-graph (root files)
  "The links of FILES as a plist: :CODES (address -> (label path pointer name)),
   :ANCHORS ((key . anchor) -> (label url title spec-title)), :CASES (case row
   -> label), :ARCS ((from . to) -> arcrole, one arc a pair, XLink 1.1 §5.1.4),
   :UNRESOLVED ((path pointer cite)…), :COUNTS ((kind . status) -> n),
   :ERRORS ((path message)…)."
  (let ((codes (make-hash-table :test 'equal)) (anchors (make-hash-table :test 'equal))
        (case-labels (make-hash-table :test 'equal)) (arcs (make-hash-table :test 'equal))
        (counts (make-hash-table :test 'equal)) (unresolved '()) (errors '())
        (index (case-index root)))
    (labels ((label (table key prefix &rest data)
               (or (first (gethash key table))
                   (car (setf (gethash key table)
                              (cons (format nil "~a~d" prefix (1+ (hash-table-count table))) data)))))
             (arc (from to role)
               (unless (gethash (cons from to) arcs) (setf (gethash (cons from to) arcs) role)))
             (form-links (rel seg)
               (let ((code nil))
                 (flet ((code () (or code (setf code (label codes (address rel (getf seg :pointer)) "c"
                                                            rel (getf seg :pointer) (getf seg :name))))))
                   (dolist (c (getf seg :cites))
                     (when (member (getf c :kind) '(:spec-section :spec-fragment))
                       (incf (gethash (cons (getf c :kind) (getf c :status)) counts 0)))
                     (cond ((eq (getf c :status) :resolved)
                            (let ((a (label anchors (cons (getf c :key) (getf c :anchor)) "a"
                                            (getf c :url) (getf c :title) (getf c :spec-title))))
                              (arc (code) a (if (equal (getf c :role) "implements") "implements" "cites"))
                              (arc a (code) "implemented-by")))
                           ((not (eq (getf c :status) :other))
                            (push (list rel (getf seg :pointer) c) unresolved))))
                   (dolist (rc (getf seg :raises))
                     (loop for row in (gethash rc index) repeat +cases-per-code+
                           do (arc (code) (label case-labels row "k") "exercised-by")))))))
      (dolist (rel files)
        (handler-case
            (dolist (seg (file-model rel root))
              (when (eq (getf seg :kind) :form) (form-links rel seg)))
          (error (e) (push (list rel (princ-to-string e)) errors)))))
    (list :codes codes :anchors anchors :cases case-labels :arcs arcs
          :unresolved (nreverse unresolved) :counts counts :errors (nreverse errors))))

(defun write-coverage (o graph)
  "GRAPH's counts as the linkbase's <coverage>: each (kind, status) of the
   spec citations, and per spec with a derived section table its sections
   and how many an implementing form links."
  (let ((counts (getf graph :counts)) (anchors (getf graph :anchors)))
    (format o "<coverage")
    (loop for kind in '(:spec-section :spec-fragment)
          for k in '("section" "fragment")
          do (loop for (status name) in (if (eq kind :spec-section)
                                            '((:resolved "resolved") (:no-section "unresolved")
                                              (:untabled "untabled") (:no-spec "no-spec"))
                                            '((:resolved "resolved") (:no-anchor "unresolved")
                                              (:untracked "untracked") (:no-spec "no-spec")))
                   do (format o " ~a-~a=\"~d\"" k name (gethash (cons kind status) counts 0))))
    (format o ">~%")
    (loop for (key . rows) in sc::*derived-section-titles*
          for linked = (count-if (lambda (row) (gethash (cons key (second row)) anchors)) rows)
          do (format o "<spec key=\"~(~a~)\" sections=\"~d\" linked=\"~d\" unlinked=\"~d\"/>~%"
                     key (length rows) linked (- (length rows) linked)))
    (format o "</coverage>~%")))

(defun linkbase (&key (root (root)) (files (source-files root)))
  "FILES' links as one XLink 1.1 extended link (xlink-linkbase): a locator per
   citing or raising form (xlink:href its address, FILE#POINTER), a locator
   per spec anchor (xlink:href its canonical URL), a resource per corpus case,
   and arcs code→anchor (cites | implements), anchor→code (implemented-by) and
   code→case (exercised-by); then the citations that did not resolve, each
   with why, the files that could not be projected, and the coverage counts."
  (let ((g (link-graph root files)) (ns "urn:cl-xml-vocabularies:literate-server:"))
    (with-output-to-string (o)
      (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<linkbase xmlns=\"urn:cl-xml-vocabularies:literate-server\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" files=\"~d\">~%"
              (length files))
      (write-coverage o g)
      (format o "<links xlink:type=\"extended\" xlink:role=\"~a~a\">~%" ns (first +roles+))
      (maphash (lambda (address v)
                 (destructuring-bind (label path pointer name) v
                   (format o "<code xlink:type=\"locator\" xlink:label=\"~a\" xlink:href=\"~a\" path=\"~a\" pointer=\"~a\" name=\"~a\"/>~%"
                           label (esc (uri-escape address)) (esc path) (esc pointer) (esc name))))
               (getf g :codes))
      (maphash (lambda (k v)
                 (destructuring-bind (label url title spec-title) v
                   (format o "<anchor xlink:type=\"locator\" xlink:label=\"~a\" xlink:href=\"~a\" key=\"~(~a~)\" anchor=\"~a\"~@[ xlink:title=\"~a\"~]~@[ spec-title=\"~a\"~]/>~%"
                           label (esc url) (car k) (esc (cdr k)) (and title (esc title)) (and spec-title (esc spec-title)))))
               (getf g :anchors))
      (maphash (lambda (row v)
                 (destructuring-bind (suite corpus set name outcome code) (subseq row 0 6)
                   (format o "<case xlink:type=\"resource\" xlink:label=\"~a\" suite=\"~a\" corpus=\"~a\" set=\"~a\" name=\"~a\" outcome=\"~a\" code=\"~a\"/>~%"
                           (first v) (esc suite) (esc corpus) (esc set) (esc name) (esc outcome) (esc code))))
               (getf g :cases))
      (maphash (lambda (k role)
                 ;; only the declared, defined arcroles (+ARCROLES+, internal record of 2026-12-02)
                 (unless (member role +arcroles+ :test #'string=)
                   (error "literate-server: arcrole ~s is not one of +ARCROLES+, so docs/ontology/ does not define it" role))
                 (format o "<arc xlink:type=\"arc\" xlink:from=\"~a\" xlink:to=\"~a\" xlink:arcrole=\"~a~a\"/>~%"
                         (car k) (cdr k) ns role))
               (getf g :arcs))
      (format o "</links>~%<unresolved>~%")
      (loop for (path pointer c) in (getf g :unresolved)
            do (write-cite o (format nil "cite path=\"~a\" pointer=\"~a\"" (esc path) (esc pointer)) c))
      (format o "</unresolved>~%")
      (loop for (path message) in (getf g :errors)
            do (format o "<error path=\"~a\">~a</error>~%" (esc path) (esc message)))
      (format o "</linkbase>~%"))))

(defun xpath-string (xpath doc)
  "XPath 3.1 XPATH over DOC through the engine, its value as a string."
  (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
            xpath :environment (cl-xml-vocabularies/eval:make-environment :context-item doc))))
    (if (stringp v) v (princ-to-string (or v "")))))

(defun coverage (linkbase)
  "LINKBASE's (a string) coverage counts as a plist — :SECTION-RESOLVED,
   :SECTION-UNRESOLVED, :FRAGMENT-RESOLVED … — and :SPECS, a list of (KEY
   SECTIONS LINKED UNLINKED), read from its <coverage> by XPath."
  (let ((doc (dom:parse-xml (coerce linkbase '(simple-array character (*))))))
    (flet ((pairs (xpath)
             (remove "" (uiop:split-string (xpath-string xpath doc) :separator " ") :test #'string=)))
      (append
       (loop for pair in (pairs "string-join(/*:linkbase/*:coverage/@*/concat(local-name(), '=', .), ' ')")
             for eq = (position #\= pair)
             collect (intern (string-upcase (subseq pair 0 eq)) :keyword)
             collect (parse-integer pair :start (1+ eq)))
       (list :specs
             (loop for row in (pairs "string-join(/*:linkbase/*:coverage/*:spec/string-join((@key, @sections, @linked, @unlinked), ','), ' ')")
                   collect (destructuring-bind (key &rest ns) (uiop:split-string row :separator ",")
                             (cons key (mapcar #'parse-integer ns)))))))))

(defun project-system (&key (root (root)))
  "The tree's map projection: data/reltable.xml's systems and their files (an
   XLink linkbase already, systems → components), and each .lisp component's
   forms by the lexical scan — what map.xsl turns into a DITA map."
  (memo (:tree (namestring root))
    (let* ((reltable (slurp (merge-pathnames "data/reltable.xml" root)))
           (start (search "<reltable" reltable)))
      (with-output-to-string (o)
        (format o "<tree xmlns=\"urn:cl-xml-vocabularies:literate-server\">~%~a~%"
                (subseq reltable start))
        (loop for rel being the hash-keys of (tree-files root)
              when (uiop:string-suffix-p rel ".lisp")
                do (let ((forms (ignore-errors
                                 (remove :form (segments (slurp (merge-pathnames rel root)))
                                         :key (lambda (s) (getf s :kind)) :test-not #'eq))))
                     (format o "<forms path=\"~a\">" (esc rel))
                     (dolist (f forms)
                       (format o "<form pointer=\"~a\" head=\"~a\" name=\"~a\"/>"
                               (esc (getf f :id)) (esc (getf f :head)) (esc (getf f :name))))
                     (format o "</forms>~%")))
        (format o "</tree>~%")))))

(defun ditamap (&key (root (root)))
  "The tree's navigation as a DITA map (map.xsl over PROJECT-SYSTEM)."
  (memo (:ditamap (namestring root))
    (render "map" (project-system :root root))))

(defvar *ledger-lock* (bt:make-lock "literate-server ledger")
  "Held while a note is appended, so two posts never interleave.")

(defparameter +empty-ledger+
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<!-- data/literate-feedback.xml: the literate code server's feedback ledger
     (internal record of 2026-11-30, decision of 2026-11-30). One row a note: the page's address (a file,
     FILE#POINTER for a form, or a server route), the time (UTC) and the text
     as typed. The server appends; a later session reads the rows, and each
     round of David's feedback becomes the next small plan. -->
<feedback xmlns=\"urn:cl-xml-vocabularies:literate-feedback\">
</feedback>
"
  "The ledger as first written.")

(defun post-note (page text &key (ledger (ledger-path)))
  "Append one row — PAGE's address, the time, TEXT — to LEDGER (created as
   +EMPTY-LEDGER+ when absent). Returns the row."
  (bt:with-lock-held (*ledger-lock*)
    (let* ((old (if (probe-file ledger) (slurp ledger) +empty-ledger+))
           (end (search "</feedback>" old :from-end t))
           (row (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time) 0)
                  (format nil "  <note page=\"~a\" time=\"~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ\">~a</note>~%"
                          (esc page) y mo d h mi s (esc text)))))
      (unless end (error "literate-server: ~a has no </feedback>" ledger))
      (ensure-directories-exist ledger)
      (with-open-file (o ledger :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string (subseq old 0 end) o)
        (write-string row o)
        (write-string (subseq old end) o))
      row)))

(defun sha256 (path)
  "PATH's SHA-256, lower-case hex (shasum's digest, as the corpus cache
   digests; computed in Lisp since internal record of 2026-12-15, HARNESS-OS:FILE-SHA256)."
  (harness-os:file-sha256 path))

(defun writable-p (path)
  "test -w PATH, in Lisp (HARNESS-OS, internal record of 2026-12-15)."
  (harness-os:writable-p path))

(defun make-writable (path)
  "Give PATH (a file, or a directory and everything under it) its owner's
   write permission back: only to remove or deliberately plant a cache entry.
   chmod -R u+w, in Lisp (HARNESS-OS, internal record of 2026-12-15); a failure ignored, as it
   was."
  (ignore-errors (harness-os:set-tree-writable path t)))

(defun spec-manifest (&key (path (merge-pathnames "data/spec-cache.sexp" (here))))
  "PATH's rows (data/spec-cache.sexp's by default), each a plist :KEY :FILE
   :URL :SHA256 :BYTES :LICENCE — a third-party specification tracked in
   specs/ (a SEEDED row), or one fetched into the cache from its canonical
   URL (a FETCHED row, :SOURCE :FETCHED, with :RETRIEVED and :LICENCE-TEXT
   as well; internal record of 2026-12-01)."
  (with-open-file (in path :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*package* (find-package '#:literate-server)))
        (read in)))))

(defun fetched-p (row)
  "Is ROW a fetched row — its copy downloaded into the cache, with no specs/
   file to seed it?"
  (eq (getf row :source) :fetched))

(defun cache-dir (row &optional (cache-root *cache-root*))
  "ROW's directory in the cache: <stem>-<sha12>/, version-keyed like the
   corpus service's <name>-<commit12>/."
  (merge-pathnames
   (format nil "~a-~a/" (pathname-name (getf row :file)) (subseq (getf row :sha256) 0 12))
   (uiop:ensure-directory-pathname
    (or cache-root
        (merge-pathnames "cl-xml-vocabularies/specs/" (uiop:xdg-cache-home))))))

(defun fill-spec-cache (&key (cache-root *cache-root*) (rows (spec-manifest)))
  "Fill the cache from specs/ — the seed, and the only source: (values FILLED
   REFUSED). A row whose copy is already cached is FILLED as it is. A
   fetched row's copy comes only from FETCH-SPEC: absent, it is REFUSED and
   nothing fetched (the fill never touches the network). A row
   whose file specs/ lacks is REFUSED as a download, its URL and size named,
   nothing fetched; a specs/ file whose digest is not the row's is REFUSED.
   A filled copy and its directory are made read-only, so a writer fails
   loudly instead of changing what every reader pins."
  (let ((filled '()) (refused '()) (specs (merge-pathnames "specs/" (here))))
    (dolist (row rows)
      (let* ((dir (cache-dir row cache-root))
             (copy (merge-pathnames (getf row :file) dir))
             (seed (probe-file (merge-pathnames (getf row :file) specs))))
        (cond
          ((probe-file copy) (push row filled))
          ((fetched-p row)
           (push (list (getf row :file)
                       (format nil "a fetched row not in the cache: FETCH-SPEC downloads it (~a, ~:d bytes) — not fetched"
                               (getf row :url) (getf row :bytes)))
                 refused))
          ((null seed)
           (push (list (getf row :file)
                       (format nil "not in specs/: a download (~a, ~:d bytes) — not fetched"
                               (getf row :url) (getf row :bytes)))
                 refused))
          ((string/= (sha256 seed) (getf row :sha256))
           (push (list (getf row :file) "specs/ copy's digest is not the manifest's") refused))
          (t (ensure-directories-exist copy)
             (uiop:copy-file seed copy)
             (harness-os:set-tree-writable dir nil)
             (push row filled)))))
    (values (nreverse filled) (nreverse refused))))

(defun verify-spec-cache (&key (cache-root *cache-root*) directory (rows (spec-manifest)))
  "Check each row's copy against its digest: in the cache, or in DIRECTORY
   (specs/, say) when given. (values OK FAILURES), FAILURES a list of (FILE
   REASON) — a missing copy, or bytes that are not the row's."
  (let ((ok 0) (failures '()))
    (dolist (row rows)
      (let ((copy (probe-file (merge-pathnames (getf row :file)
                                               (or directory (cache-dir row cache-root))))))
        (cond ((null copy) (push (list (getf row :file) "missing") failures))
              ((string/= (sha256 copy) (getf row :sha256))
               (push (list (getf row :file) "digest differs from the manifest's") failures))
              (t (incf ok)))))
    (values ok (nreverse failures))))

(defun install-fetched-copy (staged row &key (cache-root *cache-root*))
  "Put STAGED (a downloaded file) in the cache as ROW's copy — refused
   unless its digest is ROW's — and make the copy and its directory
   read-only, as FILL-SPEC-CACHE does a seeded one. Returns the copy's path;
   a copy already there is left as it is."
  (let* ((dir (cache-dir row cache-root))
         (copy (merge-pathnames (getf row :file) dir)))
    (unless (probe-file copy)
      (unless (string= (sha256 staged) (getf row :sha256))
        (error "literate-server: ~a's digest is not its row's ~a" staged (getf row :sha256)))
      (ensure-directories-exist copy)
      (uiop:copy-file staged copy)
      (harness-os:set-tree-writable dir nil))
    copy))

(defun same-host-p (url location)
  "May a fetch of URL follow a redirect to LOCATION? Only when LOCATION stays
   on URL's scheme and host: a path, or an absolute URL whose scheme and host
   are URL's (decision of 2026-11-30: a URL that redirects off its host is refused and
   reported)."
  (let ((from (quri:uri url)) (to (quri:uri location)))
    (and (or (null (quri:uri-scheme to)) (string-equal (quri:uri-scheme to) (quri:uri-scheme from)))
         (or (null (quri:uri-host to)) (string-equal (quri:uri-host to) (quri:uri-host from)))
         (not (uiop:string-prefix-p "//" location)))))

(defun fetch-spec (url file &key (cache-root *cache-root*) (max-redirects 5))
  "THE ONE DOWNLOAD (decision of 2026-11-30): URL, a specification's canonical URL, as
   one request with a generic User-Agent over https, a redirect followed only
   on its own host (SAME-HOST-P), into the cache as FILE — read-only and
   digest-pinned by INSTALL-FETCHED-COPY. (values ROW HOPS BYTES): ROW the
   manifest row's facts (:FILE :SOURCE :FETCHED :URL, :REDIRECTED-TO when it
   was, :RETRIEVED :SHA256 :BYTES; the caller adds :KEY and the licence), HOPS ((status url) …) as
   answered, BYTES every body received. A redirect off its host, a status
   that is neither a redirect nor 200, or more than MAX-REDIRECTS hops is an
   error: nothing is cached."
  (let* ((base (uiop:ensure-directory-pathname
                (or cache-root (merge-pathnames "cl-xml-vocabularies/specs/" (uiop:xdg-cache-home)))))
         (staging (merge-pathnames (format nil "staging-~d/" (random 100000000 (make-random-state t))) base))
         (headers (merge-pathnames "headers" staging))
         (body (merge-pathnames "body" staging))
         (hops '()) (bytes 0) (current url))
    (ensure-directories-exist body)
    (unwind-protect
         (loop
           (when (> (length hops) max-redirects)
             (error "literate-server: ~a: more than ~d redirects ~s" url max-redirects (reverse hops)))
           (uiop:run-program (list "curl" "-sS" "--proto" "=https" "-A" "spec-cache/1.0"
                                   "--max-time" "300" "-D" (namestring headers) "-o" (namestring body) current)
                             :error-output :string)
           (let* ((text (slurp headers))
                  (status (parse-integer (second (uiop:split-string (first (uiop:split-string text :separator '(#\Newline)))))))
                  (location (cl-ppcre:register-groups-bind (l) ("(?im)^location:\\s*(\\S+)" text) l)))
             (push (list status current) hops)
             (incf bytes (with-open-file (s body :element-type '(unsigned-byte 8)) (file-length s)))
             (cond ((and (<= 300 status 399) location)
                    (unless (same-host-p current location)
                      (error "literate-server: ~a redirects off its host, to ~a — refused" current location))
                    (setf current (quri:render-uri (quri:merge-uris (quri:uri location) (quri:uri current)))))
                   ((= status 200)
                    (let ((row (append
                                (list :file file :source :fetched :url url)
                                (and (string/= current url) (list :redirected-to current))
                                (list :retrieved (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time) 0)
                                                   (declare (ignore s mi h))
                                                   (format nil "~4,'0d-~2,'0d-~2,'0d" y mo d))
                                      :sha256 (sha256 body)
                                      :bytes (with-open-file (s body :element-type '(unsigned-byte 8)) (file-length s))))))
                      (install-fetched-copy body row :cache-root cache-root)
                      (return (values row (reverse hops) bytes))))
                   (t (error "literate-server: ~a answered ~d — refused" current status)))))
      (uiop:delete-directory-tree staging :validate t :if-does-not-exist :ignore))))

(defun spec-url (path)
  "The canonical URL of the specification tracked at PATH, read from it by
   XPath: the URL its {xml-fix} header names as its Source (what was
   retrieved), else its \"This version\" link (the W3C Document License's
   \"link or URL to the original\"), else the first URL of its leading
   comments. The Source comes first because a QT4 draft's \"This version\"
   is its template's placeholder (REC-…-40-20000101)."
  (let ((doc (dom:scaffold-parse path)))
    (flet ((try (xpath)
             ;; w3.org serves every document over https, and so does
             ;; expath.org (the EXPath 1.0 modules, measured 2026-12-10:
             ;; byte-identical to the copies retrieved over http); a header
             ;; written when it did not still says http
             (let ((s (xpath-string xpath doc)))
               (and (plusp (length s))
                    (cl-ppcre:regex-replace "^http://(www\\.w3\\.org|expath\\.org)/" s "https://\\1/")))))
      (or (try "string((for $c in /comment() return analyze-string($c, 'Source:\\s*(https?://[^\\s)>]+)')//*:group[@nr = 1])[1])")
          (try "string((//*:dt[starts-with(normalize-space(.), 'This version')]/following-sibling::*:dd[1]//@href)[1])")
          (try "string((for $c in /comment() return analyze-string($c, 'https?://[^\\s)>]+')/*:match)[1])")))))

(defun write-manifest-rows (path rows)
  "Write ROWS to PATH as the spec cache manifest, its header first. Returns
   ROWS."
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (format o ";;;; data/spec-cache.sexp — the specifications as a CACHE, not a published
;;;; copy (internal record of 2026-11-30, decision of 2026-11-30): a row per third-party document tracked in
;;;; specs/ (tools/spec-licence-check.lisp *LICENSED*), its spec-queries key,
;;;; canonical URL (its \"This version\", else its {xml-fix} Source), SHA-256,
;;;; size and licence. LITERATE-SERVER:FILL-SPEC-CACHE fills a read-only,
;;;; digest-checked copy per row from specs/ (the corpus service's pattern,
;;;; data/corpora.sexp); a row specs/ lacks is a download, refused. Written by
;;;; LITERATE-SERVER:WRITE-SPEC-MANIFEST; re-run it when a tracked spec moves.
;;;; A :SOURCE :FETCHED row (internal record of 2026-12-01, decision of 2026-11-30) is a specification the
;;;; code cites that specs/ does not hold, downloaded once from its canonical
;;;; URL by LITERATE-SERVER::FETCH-SPEC into the cache only (never a tracked
;;;; path), with its retrieval date and its licence's text as it states it;
;;;; the fill never fetches one.~%(~%")
    (dolist (r rows)
      (with-standard-io-syntax
        (let ((*print-case* :downcase) (*print-readably* nil) (*package* (find-package '#:literate-server)))
          (format o " ~s~%" r))))
    (format o ")~%"))
  rows)

(defun write-spec-manifest (&key (path (merge-pathnames "data/spec-cache.sexp" (here))))
  "Write data/spec-cache.sexp: a row per file spec-licence-check licenses
   (every third-party document in specs/), its spec-queries key if it has
   one, URL (SPEC-URL), digest, size and licence; then the fetched rows the
   manifest already holds, as they are (only FETCH-SPEC makes one). Returns
   the rows."
  (unless (find-package "SPEC-LICENCE-CHECK") (load (merge-pathnames "tools/spec-licence-check.lisp" (here))))
  (unless (find-package "SPEC-QUERIES") (load (merge-pathnames "tools/spec-queries.lisp" (here))))
  (let* ((files (symbol-value (find-symbol "*SPEC-FILES*" "SPEC-QUERIES")))
         (rows (loop for (file licence) in (symbol-value (find-symbol "*LICENSED*" "SPEC-LICENCE-CHECK"))
                     for p = (merge-pathnames file (merge-pathnames "specs/" (here)))
                     collect (list :key (let ((k (car (rassoc file files :test #'string=))))
                                          (and k (format nil "~(~a~)" k)))
                                   :file file :url (spec-url p) :sha256 (sha256 p)
                                   :bytes (with-open-file (s p :element-type '(unsigned-byte 8)) (file-length s))
                                   :licence licence))))
    (write-manifest-rows path (append rows (remove-if-not #'fetched-p (ignore-errors (spec-manifest :path path)))))))

(defun page (body &optional (type "text/html; charset=utf-8"))
  (list 200 (list :content-type type) (list body)))

(defun not-found (&optional (what "not found"))
  (list 404 '(:content-type "text/plain; charset=utf-8") (list what)))

(defun page-url (address)
  "The view an address names: FILE#POINTER a form page, a .lisp path its file
   page, a route itself."
  (let ((hash (position #\# address)))
    (cond (hash (format nil "/form?path=~a&pointer=~a"
                        (quri:url-encode (subseq address 0 hash)) (quri:url-encode (subseq address (1+ hash)))))
          ((uiop:string-suffix-p address ".lisp") (format nil "/file?path=~a" (quri:url-encode address)))
          ((and (plusp (length address)) (char= (char address 0) #\/)) address)
          (t "/"))))

(defun the-linkbase ()
  "The served tree's linkbase over its src/ files, built once per image."
  (memo (:linkbase (namestring (root)))
    (linkbase)))

(defun form-route (path pointer)
  "GET /form: the form page of PATH#POINTER, or 404 when the file has no form
   with that pointer."
  (let ((xml (and pointer (project-file path))))
    (if (and xml (search (format nil "pointer=\"~a\"" (esc pointer)) xml))
        (page (render "form" xml "pointer" pointer))
        (not-found "no form at that address"))))

(defun feedback-route (env)
  "POST /feedback: the note's row in the ledger, then 303 back to its page."
  (let* ((form (web::parse-query-string (web::read-request-body env)))
         (address (cdr (assoc "page" form :test #'string=)))
         (text (string-trim '(#\Space #\Newline #\Return #\Tab) (or (cdr (assoc "text" form :test #'string=)) ""))))
    (cond ((or (null address) (string= text "")) (list 400 '(:content-type "text/plain") (list "a note needs a page and a text")))
          (t (post-note address text)
             (list 303 (list :location (page-url address) :content-type "text/plain") (list "noted"))))))

(defun route (env)
  "One request: the view its path names. Reads only; POST /feedback alone
   writes, and only the ledger."
  (let* ((path (getf env :path-info))
         (method (getf env :request-method))
         (q (web::parse-query-string (getf env :query-string)))
         (param (lambda (name) (cdr (assoc name q :test #'string=))))
         (flags (list "published" (if *published* "yes" "no") "feedback" (if *feedback* "yes" "no"))))
    (cond
      ((and (eq method :post) (equal path "/feedback") *feedback*) (feedback-route env))
      ((not (eq method :get)) (not-found))
      ((equal path "/") (page (apply #'render "map-html" (ditamap) flags)))
      ((equal path "/system") (page (apply #'render "map-html" (ditamap) "system" (funcall param "name") flags)))
      ((equal path "/map.ditamap") (page (ditamap) "application/xml; charset=utf-8"))
      ((equal path "/file")
       (let ((xml (project-file (funcall param "path"))))
         (if xml (page (render "file" xml)) (not-found "no such .lisp file in this tree"))))
      ((equal path "/form") (form-route (funcall param "path") (funcall param "pointer")))
      ((equal path "/spec")
       (page (apply #'render "spec" (the-linkbase) "key" (funcall param "key") "anchor" (funcall param "anchor") flags)))
      ((equal path "/coverage") (page (apply #'render "coverage" (the-linkbase) flags)))
      ((equal path "/linkbase.xml") (page (the-linkbase) "application/xml; charset=utf-8"))
      ((equal path "/feedback.xml") (page (ledger-element) "application/xml; charset=utf-8"))
      ((and (equal path "/record") (not *published*))
       (let ((file (record-file (or (funcall param "id") ""))))
         (if file (page (slurp (merge-pathnames file (root))) "application/xml; charset=utf-8") (not-found))))
      (t (not-found)))))

(defun make-app (&key (root *root*) (published *published*) (feedback (not published)) (ledger *ledger*))
  "The Clack application serving ROOT: each request runs with *ROOT*,
   *PUBLISHED*, *FEEDBACK* and *LEDGER* bound to these. A request that fails
   answers 500 with the condition's text, never a debugger."
  (lambda (env)
    (let ((*root* root) (*published* published) (*feedback* feedback) (*ledger* ledger))
      (handler-case (route env)
        (error (e) (list 500 '(:content-type "text/plain; charset=utf-8") (list (princ-to-string e))))))))

(defvar *server* nil "The running Clack handle, or NIL.")

(defun start (&key (port 5074) (address "127.0.0.1") root published (feedback (not published))
                   ledger (call-graph t))
  "Serve ROOT (default this checkout) on http://ADDRESS:PORT/ — loopback by
   default: a localhost tool, not a public service. PUBLISHED serves the
   published view (ROOT then a public snapshot's checkout); FEEDBACK puts the
   note on every page. CALL-GRAPH builds cg:'s graph first (about 15 s), so a
   form page lists its callers. Returns the handle."
  (when call-graph
    (asdf:load-system "cl-xml-vocabularies/code-tools")
    (funcall (find-symbol "BUILD" "CG")))
  (setf *server* (clack:clackup (make-app :root (and root (uiop:ensure-directory-pathname root))
                                          :published published :feedback feedback :ledger ledger)
                                :port port :address address :silent t))
  (format t "~&literate server on http://~a:~d/ (~a, ~:[local~;published~] view, feedback ~:[off~;on~])~%"
          address port (namestring (or root (here))) published feedback)
  *server*)

(defun stop ()
  (when *server* (clack:stop *server*) (setf *server* nil) t))
