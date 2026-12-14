;;;; tools/port-citations.lisp — do the sections a port cites exist?
;;;; A port's citations judged by the engine's own judge (internal record of 2026-12-03,
;;;; decision of 2026-12-02).
;;;;
;;;; USAGE — a port's step runs it (its tools/citations.sh), development
;;;; time only:
;;;;   sbcl --load tools/port-citations.lisp \
;;;;        --eval '(port-citations:main)' --end-toplevel-options MODE PORT-ROOT
;;;; MODE is `check' (judge, compare the port's table, exit 1 on a finding
;;;; the table does not book or on a stale table), `write' (write the table;
;;;; refused over a finding it does not book) or `report' (every finding by
;;;; kind with its sites, and the totals).
;;;;
;;;; The Rust and the Swift port cite the specifications in their comments as
;;;; this tree does, and nothing read them. Here a port's source is read AS
;;;; TEXT, with no Rust or Swift toolchain, and nothing about a citation is
;;;; decided here: the citations are spec-cohesion's EXTRACT-FROM-FILE edges,
;;;; a bare number is attributed by citation-document's ATTRIBUTE, each is
;;;; judged by citation-targets' JUDGE-SECTION and JUDGE-FRAGMENT (and its
;;;; refusal of a moving draft cited by number, MOVING-SECTION-CITATIONS, or
;;;; by a generated id), and a quoted one gets its durable key and public
;;;; link from SPEC-LINKS:MAKE-ROW.
;;;;
;;;; WHAT THIS FILE ADDS is only the reading:
;;;;   - A COMMENT LEADER (`///', `//!', `//', `*', `#') is rewritten to as
;;;;     many semicolons (LISP-LINES), so the extractor, which continues a
;;;;     name over a line break past a `;', reads a port's comment as it reads
;;;;     ours, and every line number is the port's.
;;;;   - A FRAGMENT'S TITLE that wraps is joined to its locator's line
;;;;     (PULL-TITLE): the extractor is line-based.
;;;;   - THE PORT'S OWN DECLARATIONS, its tools/citations.tsv (READ-MAP):
;;;;     which document a bare number means under a path, a name it writes
;;;;     that *DECLARED-DOCUMENTS* lacks, and the paths not read. They are
;;;;     bound where the engine's own directory map and names are.
;;;;   - ITS DOCUMENTS with numbered headings (docs/*.md) are section tables
;;;;     too (PORT-DOCUMENTS), read by derived-tables' MARKDOWN-HEADING.
;;;;
;;;; A citation that does not resolve is a FINDING, with its class and its
;;;; sites: +FINDINGS+. None is passed over in silence: a section sign that
;;;; carries no number the extractor reads is counted too (:unnumbered).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp"
                         #.(or *compile-file-truename* *load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-LINKS")
    (load (merge-pathnames "spec-links.lisp" #.(or *compile-file-truename* *load-truename*))))
  (funcall (find-symbol "ENSURE-TOOLS" "SPEC-LINKS"))
  (load-without-reload:load-without-reload "cl-xml-vocabularies/citation-document")
  (unless (find-package "DERIVED-TABLES")
    (load (merge-pathnames "derived-tables.lisp" #.(or *compile-file-truename* *load-truename*)))))

(defpackage #:port-citations
  (:use #:cl)
  (:local-nicknames (#:sc #:cl-xml-vocabularies/spec-cohesion)
                    (#:ct #:citation-targets)
                    (#:sl #:spec-links))
  (:export #:main #:judge-port #:lisp-lines #:file-judgements #:findings #:table-rows
           #:table-text #:compare #:read-map #:call-with-port #:+findings+))

(in-package #:port-citations)

(defparameter +leaders+
  '((("rs" "swift" "kt" "kts" "java" "mjs" "js" "c" "h" "m") "///" "//!" "//" "/**" "/*" "*/" "*")
    (("py" "sh" "toml" "yml") "#")
    (("lisp") ";;;;" ";;;" ";;" ";")
    (("md")))
  "(FILE-TYPES LEADER…): the text files a port's citations are read from, and
   how a comment line of each begins, the longest first. A type with no row
   is data (a frozen suite, a table, a log), never read: JUDGE-PORT counts
   what that leaves out.")

(defun leaders-row (type)
  "TYPE's row of +LEADERS+, or NIL for a file type that is not read."
  (find-if (lambda (row) (member type (first row) :test #'equal)) +leaders+))

(defun lisp-line (line leaders)
  "LINE with its comment leader, one of LEADERS after white space, replaced
   by as many semicolons, as (values LINE CONTENT-START); CONTENT-START is NIL
   when LINE is no comment line (with no LEADERS at all, prose, it is the
   line's first character that is no space)."
  (let* ((at (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) line) (length line)))
         (leader (find-if (lambda (l) (let ((end (+ at (length l))))
                                        (and (<= end (length line)) (string= l line :start2 at :end2 end))))
                          leaders)))
    (cond ((null leaders) (values line at))
          ((null leader) (values line nil))
          (t (let ((end (+ at (length leader))))
               (values (concatenate 'string (subseq line 0 at)
                                    (make-string (length leader) :initial-element #\;)
                                    (subseq line end))
                       end))))))

(defun pull-title (lines starts i)
  "The fragment citation ending line I of LINES whose curly-quoted title
   wraps, joined: the title's words moved up from the lines below (three at
   most, each a comment line by STARTS) to line I, which the extractor then
   reads whole. LINES is changed in place, no line added or removed. Nothing
   happens when the extractor finds no title in the joined text either."
  (let* ((line (aref lines i))
         (ref (car (last (sc:find-fragment-refs line)))))
    (when (and ref (null (getf ref :title)))
      (loop with joined = (string-right-trim " " line)
            for k from (1+ i) to (min (+ i 3) (1- (length lines)))
            while (aref starts k)
            do (let* ((rest (string-left-trim " " (subseq (aref lines k) (aref starts k))))
                      (before (1+ (length joined))))
                 (setf joined (concatenate 'string joined " " rest))
                 (let ((found (find (getf ref :start) (sc:find-fragment-refs joined)
                                    :key (lambda (r) (getf r :start)))))
                   (when (getf found :title)
                     (let ((end (1+ (position (code-char #x201D) joined :start (getf ref :start)))))
                       (setf (aref lines i) (subseq joined 0 end))
                       (loop for j from (1+ i) below k
                             do (setf (aref lines j) (subseq (aref lines j) 0 (aref starts j))))
                       (setf (aref lines k)
                             (concatenate 'string (subseq (aref lines k) 0 (aref starts k)) " "
                                          (subseq rest (max 0 (- end before)))))
                       (return t)))))))))

(defun lisp-lines (lines type)
  "LINES, a port file's of TYPE, as the extractor reads a Lisp file's:
   (values LINES BLOCKS), vectors of one entry a line. BLOCKS numbers the
   comment each line belongs to, a run of comment lines (of prose, what one
   heading heads), NIL for a line of code."
  (let* ((leaders (rest (leaders-row type)))
         (n (length lines))
         (out (make-array n)) (starts (make-array n)) (blocks (make-array n :initial-element nil)))
    (loop for line in lines for i from 0
          do (setf (values (aref out i) (aref starts i)) (lisp-line line leaders)))
    (dotimes (i n)
      (when (search "spec:" (aref out i)) (pull-title out starts i)))
    (loop with block = 0 with open = nil
          for i below n
          do (cond ((null (aref starts i)) (setf open nil))
                   ((if leaders (not open) (eql 0 (position #\# (aref out i))))
                    (setf open t (aref blocks i) (incf block)))
                   (t (setf (aref blocks i) block))))
    (values out blocks)))

(defvar *port* nil "The port being judged: its root directory.")

(defun read-map (root)
  "The port at ROOT's declarations, tools/citations.tsv, as a plist: :SCOPES
   ((PREFIX . KEY)…), the document a number with no name means under a path,
   the longest prefix first; :NAMES ((SURFACE . KEY)…); :UNREAD ((PREFIX
   . WHY)…), paths not read; :PORT its name (`rust'), which its technique
   pages' keys carry (doc-rust-joins). A row is tab-separated, its kind first
   (port, engine, scope, name, unread); `#' begins a comment; any other row
   is an error, as a misspelt one must not read as nothing declared."
  (let ((path (merge-pathnames "tools/citations.tsv" root)) (port nil) (scopes '()) (names '()) (unread '()))
    (when (probe-file path)
      (dolist (line (uiop:read-file-lines path :external-format :utf-8))
        (unless (or (string= line "") (char= (char line 0) #\#))
          (destructuring-bind (kind what &optional value &rest rest)
              (uiop:split-string line :separator '(#\Tab))
            (declare (ignore rest))
            (flet ((pair (v) (cons what v)) (key () (intern (string-upcase value) :keyword)))
              (cond ((null value) (error "~A: a row of two fields: ~S" path line))
                    ((string= kind "scope") (push (pair (key)) scopes))
                    ((string= kind "name") (push (pair (key)) names))
                    ((string= kind "unread") (push (pair value) unread))
                    ((string= kind "port") (setf port what))
                    ;; the pin is the port's step's to read (tools/citations.sh)
                    ((string= kind "engine"))
                    (t (error "~A: no such row kind: ~S" path line))))))))
    (list :scopes (sort scopes #'> :key (lambda (s) (length (car s))))
          :names names :unread unread :port port)))

(defun tracked-files (root)
  "The port at ROOT's tracked files, as git names them."
  (uiop:run-program (list "git" "-C" (namestring root) "ls-files") :output :lines :external-format :utf-8))

(defun numbered-sections (path)
  "The numbered headings of the Markdown file PATH as rows of
   *DERIVED-SECTION-TITLES*, (NUMBER ANCHOR TITLE), read by derived-tables'
   MARKDOWN-HEADING; a heading in a fenced block is none."
  (let ((fenced nil))
    (loop for line in (uiop:read-file-lines path :external-format :utf-8)
          when (eql 0 (search "```" line)) do (setf fenced (not fenced))
          unless fenced
            nconc (multiple-value-bind (level number title) (derived-tables::markdown-heading line)
                    (and level number
                         (list (list number
                                     (derived-tables::github-heading-slug (format nil "~A ~A" number title))
                                     title)))))))

(defun port-documents (root)
  "The port's own documents with numbered sections, (KEY PATH . ROWS) each:
   KEY is the file's name (`function-space-spec'), so `docs/X.md §4' is a
   section of one, as docs/typing-rung-scope.md's are here."
  (loop for rel in (tracked-files root)
        for rows = (and (eql 0 (search "docs/" rel)) (equal (pathname-type rel) "md")
                        (not (search "docs/investigations/" rel))
                        (numbered-sections (merge-pathnames rel root)))
        when rows
          collect (list* (intern (string-upcase (pathname-name rel)) :keyword) rel rows)))

(defparameter +copies+
  '((:svg-11 "specs/svg11-rec2e.xml" "SVG 1.1")
    (:svg-2 "specs/svg2-cr20261006.xml" "SVG 2")
    (:css-transforms-1 "specs/css-transforms-1-cr20190214.xml" "CSS Transforms 1")
    (:xforms-11 "specs/xforms-rec11.xml" "XForms 1.1")
    (:xforms-scene "docs/backlog/xforms-scene.xhtml" "xforms-scene.xhtml")
    (:xforms-compiler "docs/backlog/xforms-compiler.xhtml" "xforms-compiler.xhtml"))
  "(KEY FILE NAME): tracked documents the ports cite by section that
   spec-cohesion derives no section table for, as this tree cites none of
   their numbers. COPY-SECTIONS reads their headings (CALL-WITH-PORT); NAME is how a comment names it.")

(defun heading-row (element)
  "ELEMENT, a heading, as a row of *DERIVED-SECTION-TITLES*, (NUMBER ANCHOR
   TITLE), or NIL when its text opens with no section number. The anchor is
   its own id, else the first one inside it."
  (let* ((text (sl::collapse (sl::dom "STRING-VALUE" element)))
         (space (position #\Space text))
         (number (and space (string-right-trim "." (subseq text 0 space)))))
    (labels ((id-in (e) (or (sl::id-of e) (some #'id-in (sl::dom "ELEMENT-CHILDREN" e)))))
      (when (and number (plusp (length number)) (alphanumericp (char number 0))
                 (every (lambda (c) (or (digit-char-p c) (char= c #\.))) (subseq number 1))
                 (or (digit-char-p (char number 0)) (find #\. number)))
        (list number (id-in element) (subseq text (1+ space)))))))

(defvar *copy-sections* (make-hash-table) "KEY -> COPY-SECTIONS' rows, per image.")

(defun copy-sections (key)
  "The numbered headings of +COPIES+' document KEY, read from its tracked
   copy (HEADING-ROW of each h1 to h6), once an image. A copy with none is an
   error: an empty table would leave its citations unjudged unseen."
  (or (gethash key *copy-sections*)
      (setf (gethash key *copy-sections*)
            (let ((rows '()))
              (labels ((walk (e)
                         (let ((name (sl::dom "LOCAL-NAME" e)))
                           (if (and (= (length name) 2) (char= (char name 0) #\h) (digit-char-p (char name 1)))
                               (let ((row (heading-row e))) (when row (push row rows)))
                               (mapc #'walk (sl::dom "ELEMENT-CHILDREN" e))))))
                (mapc #'walk (sl::dom "ELEMENT-CHILDREN"
                                      (sl::dom "SCAFFOLD-PARSE"
                                               (merge-pathnames (second (assoc key +copies+)) (sl::root))))))
              (or (nreverse rows) (error "port-citations: no numbered heading in ~(~A~)'s copy" key))))))

(defvar *documents* '() "The port's own documents (PORT-DOCUMENTS), while it is judged.")

(defun call-with-port (root function)
  "FUNCTION called with the port at ROOT's map, its declarations bound where
   the engine's own are read: its scopes as spec-cohesion's *SPEC-PREFIXES*
   (the engine's directories are not the port's; a numbered document's bare
   number is its own), its names before *DECLARED-DOCUMENTS*, its numbered
   documents and +COPIES+' beside the derived section tables, and its
   docs/techniques/ pages as doc-PORT-PAGE keys (DOC-COPIES:*PORT*), rendered
   into a directory of this call's."
  (let* ((map (read-map root))
         (copies (uiop:ensure-directory-pathname
                  (merge-pathnames (format nil "port-citations-~36R/" (random (expt 36 8) (make-random-state t)))
                                   (uiop:temporary-directory))))
         (*port* root)
         (*documents* (port-documents root))
         (doc-copies:*port* (and (getf map :port) (list (getf map :port) root copies)))
         (sc::*spec-prefixes*
           (append (getf map :scopes) (loop for (key rel) in *documents* collect (cons rel key))))
         (sc::*declared-documents*
           (append (getf map :names)
                   (loop for (key rel) in *documents* collect (cons (file-namestring rel) key))
                   (loop for (key nil name) in +copies+ collect (cons name key))
                   sc::*declared-documents*))
         (sc::*derived-section-titles*
           (append (loop for (key nil . rows) in *documents* collect (cons key rows))
                   (loop for (key) in +copies+ collect (cons key (copy-sections key)))
                   sc::*derived-section-titles*)))
    (unwind-protect (funcall function map)
      (uiop:delete-directory-tree copies :validate t :if-does-not-exist :ignore))))

(defun edges-of (lines rel)
  "EXTRACT-FROM-FILE's citation edges of LINES, a vector, as the file REL.
   The text goes through a scratch .lisp file, whose lines are read as
   written (LINE-DECODER)."
  (let ((path (uiop:tmpize-pathname (merge-pathnames "port-citations.lisp" (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
             (loop for line across lines do (write-line line s)))
           (remove-if-not (lambda (e) (member (sc:edge-kind e) '(:spec-section :doc-section :spec-fragment)))
                          (sc::extract-from-file path rel)))
      (ignore-errors (delete-file path)))))

(defun declaring (edges)
  "EDGES less those that cite a docs/techniques/ page: the page is the reason a
   definition is as it is, not the document its comment's numbers are of."
  (remove-if (lambda (e) (let ((key (sc:edge-declared-spec e))) (and key (doc-copies:key-page key)))) edges))

(defun attributed (edges blocks)
  "EDGES with citation-document's :ATTRIBUTION, and :INHERITED-SPEC where a
   scope's declaration answers for a bare number: the comment it stands in
   (`section'), then the file's first comment (`file'), each when it declares
   exactly one document, then the port's own scope for the path (`path',
   `verified'); `none' when nothing does. :RIVALS lists the documents the
   comment declares that also hold a number only the path answers for."
  (flet ((block-of (e) (aref blocks (1- (sc:edge-line e)))))
    (let ((by-block (make-hash-table)) (first-block (find-if #'identity blocks))
          (file-specs (remove-duplicates (remove nil (mapcar #'sc:edge-declared-spec (declaring edges))))))
      (dolist (e (declaring edges)) (push e (gethash (block-of e) by-block)))
      (loop for e in edges
            for own = (and (block-of e) (gethash (block-of e) by-block))
            for path = (sc:file-path-spec (sc:edge-file e))
            for cite = (citation-document::attribute
                        e (list (cons (citation-document::single-declared own) "section")
                                (cons (citation-document::single-declared (gethash first-block by-block)) "file"))
                        nil file-specs path)
            collect (let ((rivals (and (equal (getf cite :attribution) "path")
                                       (eq (sc:edge-kind e) :spec-section)
                                       ;; a document's bare number is its own
                                       (not (equal (second (assoc path *documents*)) (sc:edge-file e)))
                                       (remove-if-not
                                        (lambda (k) (sc::section-entry (sc:edge-spec-id e) k))
                                        (remove path (remove-duplicates
                                                      (remove nil (mapcar #'sc:edge-declared-spec own))))))))
                      (if rivals (list* :rivals rivals cite) cite))))))

(defparameter +findings+
  '((:ghost . "names a section or an anchor its document does not have")
    (:mismatch . "quotes a title its anchor's text does not hold")
    (:moving-section . "cites a moving 4.0 draft by number; a draft is cited by anchor, spec:KEY#ANCHOR and its title")
    (:generated-anchor . "cites a moving draft by a generated id, which the next build renumbers")
    (:unknown-revision . "names a draft revision the register does not hold")
    (:undated-revision . "names a held revision by something other than its date")
    (:ambiguous . "names no document, and more than one of those its comment names has the number")
    (:undeclared . "names no document, and the port declares none for its path")
    (:untabled . "its document has no section table here, so the number is not judged")
    (:absent-document . "names a project document neither tree has")
    (:unnumbered . "a section sign with no number the extractor reads")
    (:unkeyed . "a verified quote no durable key could be made for"))
  "A finding's class and what it says, worst first. Every citation that does
   not resolve has one; the port's table books it by file, with a count.")

(defun verdict (edge)
  "EDGE (ATTRIBUTED) judged by citation-targets, as (values VERDICT KEY ID):
   :RESOLVED, :DOCUMENT (a project document, whose sections nobody derives)
   or a class of +FINDINGS+. An engine that cannot judge (no XSLT, a spec
   copy this checkout lacks) is an error: a table is never written, nor a
   port passed, by a host that could not read the specification."
  (ecase (sc:edge-kind edge)
    (:doc-section
     (let ((document (sc:edge-document edge)))
       (values (if (or (probe-file (merge-pathnames document *port*)) (sc:document-present-p document))
                   :document
                   :absent-document)
               nil (sc:edge-spec-id edge))))
    (:spec-section
     (multiple-value-bind (verdict key section) (ct::judge-section edge)
       (values (cond ((ct::moving-section-citations (list edge)) :moving-section)
                     ((getf edge :rivals) :ambiguous)
                     (t verdict))
               key section)))
    (:spec-fragment
     (multiple-value-bind (verdict key fragment copy) (ct::judge-fragment edge)
       (when (member verdict '(:abstain :absent))
         (error "port-citations: spec:~(~A~)#~A cannot be judged here~@[: ~A~]" key fragment
                (and copy (spec-copies:absent-reason copy))))
       (values (if (and (eq verdict :resolved) (ct::generated-anchor-citations (list edge)))
                   :generated-anchor
                   verdict)
               key fragment)))))

(defun unread-signs (lines rel)
  "The section signs of LINES the extractor makes no edge of, a judgement
   each: :MENTION (its quote marks hug it, the extractor's rule), or a
   finding, an appendix number with no document named (:UNDECLARED) or no
   number at all (:UNNUMBERED)."
  (loop for line across lines
        for prev = nil then before
        for before = line
        for n from 1
        when (find sc::+section-mark+ line)
          nconc (let ((read (mapcar #'first (sc::section-citation-refs prev line)))
                      (appendices (sc::find-appendix-refs line)))
                  (loop for at = (position sc::+section-mark+ line)
                          then (position sc::+section-mark+ line :start (1+ at))
                        while at
                        unless (member at read)
                          collect (let* ((appendix (find at appendices :key #'first))
                                         (from (if (eql at (position #\Space line :start (1+ at)))
                                                   (+ at 2) (1+ at)))
                                         (end (sc::%section-number-end line from)))
                                    (list :file rel :line n :kind :section :key nil
                                          :id (if appendix (third appendix)
                                                  (string-right-trim " " (subseq line at (min (length line) (max end (+ at 12))))))
                                          :verdict (cond (appendix :undeclared)
                                                         ((sc::%tightly-quoted-p line at (max end (1+ at))) :mention)
                                                         (t :unnumbered))))))))

(defun text-judgements (text-lines type rel)
  "Every citation of TEXT-LINES (a list), a port file of TYPE named REL, as
   a plist: :FILE :LINE :KIND (:section :fragment :document) :KEY :ID :TITLE
   :VERDICT :ATTRIBUTION."
  (multiple-value-bind (lines blocks) (lisp-lines text-lines type)
    (append
     (loop for e in (attributed (edges-of lines rel) blocks)
           collect (multiple-value-bind (verdict key id) (verdict e)
                     (list :file rel :line (sc:edge-line e)
                           :kind (ecase (sc:edge-kind e)
                                   (:spec-section :section) (:spec-fragment :fragment) (:doc-section :document))
                           :key key :id id
                           :title (let ((title (sc:edge-title e)))
                                    (and title (plusp (length (sl:squeeze title))) title))
                           :verdict verdict :attribution (getf e :attribution))))
     (unread-signs lines rel))))

(defun file-judgements (rel &optional (root *port*))
  "TEXT-JUDGEMENTS of the port's file REL."
  (let ((path (merge-pathnames (uiop:parse-native-namestring rel) root)))
    (text-judgements (uiop:read-file-lines path :external-format :utf-8) (pathname-type path) rel)))

(defun section-signs (path)
  "How many section signs the file PATH holds, as UTF-8 octets C2 A7, so a
   file of any encoding is counted."
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence octets s)
      (loop for i from 1 below (length octets)
            count (and (= #xC2 (aref octets (1- i))) (= #xA7 (aref octets i)))))))

(defun judge-port (root)
  "Every citation of the port at ROOT, as (values JUDGEMENTS UNREAD): the
   judgements of every tracked text file outside the map's unread paths, and
   UNREAD, (REL SIGNS WHY) for each tracked file that is not read and carries
   a section sign: an unread path, or a type that is data."
  (call-with-port
   root
   (lambda (map)
     (let ((judgements '()) (unread '()))
       (dolist (rel (tracked-files root))
         (let ((path (merge-pathnames (uiop:parse-native-namestring rel) root))
               (why (cdr (assoc-if (lambda (prefix) (eql 0 (search prefix rel))) (getf map :unread)))))
           (cond ((not (uiop:file-exists-p path)))
                 ((and (not why) (leaders-row (pathname-type path)))
                  (push (file-judgements rel root) judgements))
                 (t (let ((signs (section-signs path)))
                      (when (plusp signs) (push (list rel signs (or why "data")) unread)))))))
       (values (apply #'append (nreverse judgements)) (nreverse unread))))))

(defun finding-p (judgement)
  "Does JUDGEMENT's citation not resolve (its verdict a class of +FINDINGS+)?"
  (and (assoc (getf judgement :verdict) +findings+) t))

(defun section-link (key section)
  "(values TITLE LINK) of KEY's SECTION: its heading and the published page at
   its anchor, as spec-cohesion's RESOLVE-SPEC-ID-FOR-KEY has them, a +COPIES+
   one at its copy's canonical URL. The port's own document is linked by its
   path in the port, this tree's by its address in the published engine
   (DOC-COPIES:PUBLIC-BASE)."
  (let* ((entry (sc::section-entry section key))
         (own (assoc key *documents*))
         (copy (assoc key +copies+))
         (base (cond (own (second own))
                     (copy (or (getf (find (file-namestring (second copy)) (spec-copies:manifest)
                                           :key (lambda (r) (getf r :file)) :test #'string=)
                                     :url)
                               (second copy)))
                     ;; a document of this tree is `../docs/X.md' there
                     (t (let ((url (getf (cdr (assoc key sc::*spec-meta*)) :url-base)))
                          (if (eql 0 (search "../" url)) (subseq url 3) url))))))
    (values (getf entry :title)
            (format nil "~@[~A~]~A~@[#~A~]" (and (not own) (eql 0 (search "docs/" base)) (doc-copies:public-base))
                    base (getf entry :anchor)))))

(defun fragment-row (judgement)
  "The quote, durable key and public link of JUDGEMENT's resolved fragment
   citation, as (values TEXT LINK DIGEST XPATH HASH CLASS): SPEC-LINKS:MAKE-ROW's
   for a titled one; for one with no title the page at its anchor alone. CLASS
   is :UNKEYED when MAKE-ROW finds no key."
  (let ((key (string-downcase (getf judgement :key))) (fragment (getf judgement :id)))
    (if (null (getf judgement :title))
        (values "" (format nil "~A#~A" (sl::spec-url key) fragment))
        (let ((row (sl:make-row (if (find #\@ key) key
                                    (string-downcase (spec-queries::canonical-key (getf judgement :key))))
                                fragment (getf judgement :title) '())))
          (if (getf row :class)
              (values (getf judgement :title) "" nil nil nil :unkeyed)
              (values (getf row :quote)
                      ;; the port's own page is linked in its own tree; the
                      ;; engine's at its published address
                      (if (doc-copies:port-page (or (doc-copies:key-page key) "")) (getf row :link) (sl:public-link row))
                      (getf row :digest) (getf row :xpath) (getf row :hash)))))))

(defun row-fields (judgement)
  "JUDGEMENT's row but for its sites, a list of strings: the verdict, the
   document's key, the section or #anchor, the heading or quote, the public
   link, and for a quote its durable key (the copy's digest, the XPath, the
   quote's hash). A finding's has no more than the citation itself. Two
   citations of one thing have one row."
  (let ((verdict (getf judgement :verdict)) (kind (getf judgement :kind)) (key (getf judgement :key))
        (id (getf judgement :id)) (text (or (getf judgement :title) "")) (link "") digest xpath hash)
    (when (eq verdict :resolved)
      (if (eq kind :section)
          (setf (values text link) (section-link key id))
          (multiple-value-bind (q l d x h class) (fragment-row judgement)
            (setf text q link l digest d xpath x hash h)
            (when class (setf verdict class)))))
    (mapcar (lambda (f) (substitute #\Space #\Tab (if f (princ-to-string f) "")))
            (list (string-downcase verdict)
                  (string-downcase (or key ""))
                  (if (eq kind :fragment) (format nil "#~A" id) id)
                  text link digest xpath hash))))

(defun booked-class-p (verdict)
  "Is VERDICT, a row's first field, a class whose rows book how often each file
   has it, so that one more is a new finding? Every class of +FINDINGS+ but
   :UNTABLED, whose document nobody here can judge: a fact of the engine's
   copies, not of the citation."
  (and (assoc verdict +findings+ :test #'string-equal) (string/= verdict "untabled")))

(defun table-rows (judgements)
  "The port's table: JUDGEMENTS' ROW-FIELDS, one row each, with the files
   citing it, sorted. A finding's files carry how many times each cites it
   (`crates/x/src/a.rs x2'), so one more is a difference; a resolved
   citation's do not, so a file may cite again what it cites already. A
   :MENTION is no citation and has no row."
  (let ((rows (make-hash-table :test 'equal)) (fields (make-hash-table :test 'equal)))
    (dolist (j judgements)
      (unless (eq (getf j :verdict) :mention)
        (let* ((identity (list (getf j :verdict) (getf j :kind) (getf j :key) (getf j :id)
                               (sl:squeeze (or (getf j :title) ""))))
               (row (or (gethash identity fields) (setf (gethash identity fields) (row-fields j)))))
          (incf (getf (gethash row rows) (intern (getf j :file) :keyword) 0)))))
    (sort (loop for row being the hash-keys of rows using (hash-value files)
                for finding = (booked-class-p (first row))
                collect (append row
                                (list (format nil "~{~A~^ ~}"
                                              (sort (loop for (file n) on files by #'cddr
                                                          collect (if finding (format nil "~A x~D" file n)
                                                                      (string file)))
                                                    #'string<)))))
          #'string< :key (lambda (row) (format nil "~{~A~^	~}" (append (cdr row) (list (first row))))))))

(defparameter +table-header+
  "# docs/citations.tsv — what this port's sources cite, and that it is there
# (cl internal record of 2026-12-03, decision of 2026-12-02). One row a cited section or quotation, judged by
# the Common Lisp engine's own judge over its copies of the specifications.
# tools/citations.sh writes it and checks it; tools/citations.tsv says what a
# bare number means and which engine commit judges. Tab-separated:
#   verdict   resolved; document, a project document cited by name; untabled,
#             the engine has no copy with sections, so the number is not judged;
#             any other is a finding, its files with how often each cites it
#   document  the engine's key (xslt-30, fn-31), or a docs/ page of this port
#   cited     the section number, or the #anchor
#   text      the section's heading, or the quotation as the document spells it
#   link      the published page, at the section or the quotation
#   digest, xpath, hash   a quotation's durable key: the copy's SHA-256 (first 16
#             hex digits), the element that holds it, the quotation's SHA-256
#   files     the files that cite it
"
  "What heads a port's docs/citations.tsv.")

(defun table-text (rows)
  "The table's file text."
  (format nil "~A~{~{~A~^	~}~%~}" +table-header+ rows))

(defun read-rows (text)
  "The rows of a table's TEXT."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        unless (or (string= line "") (char= (char line 0) #\#))
          collect (uiop:split-string line :separator '(#\Tab))))

(defun booked (rows)
  "The findings ROWS books, (VERDICT KEY ID TEXT FILE) -> how many."
  (let ((book (make-hash-table :test 'equal)))
    (dolist (row rows book)
      (when (booked-class-p (first row))
        (loop for (file n) on (uiop:split-string (car (last row)) :separator '(#\Space)) by #'cddr
              do (setf (gethash (append (subseq row 0 4) (list file)) book)
                       (parse-integer n :start 1)))))))

(defun compare (rows committed)
  "ROWS, judged now, against the port's COMMITTED rows, as (values NEW STALE):
   NEW the findings beyond the ones the table books, (VERDICT KEY ID TEXT FILE)
   each, which no regeneration may add (an :UNTABLED citation, of a document
   nobody here can judge, is a row like any other); STALE the rows that differ,
   (:ADDED ROW) or (:GONE ROW)."
  (let ((book (booked committed)) (new '()))
    (maphash (lambda (finding n)
               (when (> n (gethash finding book 0)) (push finding new)))
             (booked rows))
    (values (sort new #'string< :key (lambda (f) (format nil "~{~A~^ ~}" (reverse f))))
            (append (loop for r in (set-difference rows committed :test #'equal) collect (list :added r))
                    (loop for r in (set-difference committed rows :test #'equal) collect (list :gone r))))))

(defun report-findings (judgements &key (test #'finding-p))
  "Each judgement TEST holds for, by class: its file and line, what it cites
   and what the class says."
  (loop for (class . says) in +findings+
        for sites = (remove-if-not (lambda (j) (and (eq (getf j :verdict) class) (funcall test j))) judgements)
        when sites
          do (format t "~&~(~A~): ~A — ~D citation~:P~%" class says (length sites))
             (dolist (j sites)
               (format t "  ~A:~D: ~@[~(~A~) ~]~:[~;#~]~A~@[ “~A”~]~%" (getf j :file) (getf j :line) (getf j :key)
                       (eq (getf j :kind) :fragment) (getf j :id) (getf j :title)))))

(defun report-totals (judgements unread)
  "How many citations, by verdict, what each resolved bare number was read
   from, and what was not read."
  (flet ((tally (key)
           (let ((counts (make-hash-table :test 'equal)))
             (dolist (j judgements) (incf (gethash (funcall key j) counts 0)))
             (sort (loop for k being the hash-keys of counts using (hash-value n) collect (list n k))
                   #'> :key #'first))))
    (format t "~&~D citations: ~{~{~D ~(~A~)~}~^, ~}~%" (length judgements) (tally (lambda (j) (getf j :verdict))))
    (format t "a section's document read from: ~{~{~D ~(~A~)~}~^, ~}~%"
            (remove "—" (tally (lambda (j) (if (and (eq (getf j :kind) :section) (eq (getf j :verdict) :resolved))
                                               (cdr (assoc (getf j :attribution)
                                                           '(("declared" . "its name") ("section" . "the comment it stands in")
                                                             ("file" . "the file's first comment")
                                                             ("path" . "the port's scope") ("verified" . "the port's scope, no other holding it"))
                                                           :test #'equal))
                                               "—")))
                    :key #'second :test #'equal))
    (format t "not read: ~D files, ~D section signs~%" (length unread) (reduce #'+ unread :key #'second))))

(defun run (mode root)
  "MODE (\"check\", \"write\" or \"report\") over the port at ROOT; true when it
   holds: no finding the port's table does not book and, for a check, the
   table the one written now. The first table books what it finds."
  (multiple-value-bind (judgements unread) (judge-port root)
    (let* ((path (merge-pathnames "docs/citations.tsv" root))
           (rows (call-with-port root (lambda (map) (declare (ignore map)) (table-rows judgements))))
           (committed (and (probe-file path)
                           (read-rows (uiop:read-file-string path :external-format :utf-8)))))
      (multiple-value-bind (new stale) (compare rows committed)
        (report-totals judgements unread)
        (cond ((string= mode "report") (report-findings judgements) t)
              ((and new (or committed (string= mode "check")))
               (format t "~D finding~:P the table does not book:~%" (length new))
               (report-findings judgements
                                :test (lambda (j) (find-if (lambda (f) (and (string-equal (first f) (getf j :verdict))
                                                                            (string= (fifth f) (getf j :file))
                                                                            (string= (string-left-trim "#" (third f)) (getf j :id))))
                                                           new)))
               nil)
              ((string= mode "write")
               (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
                 (write-string (table-text rows) o))
               (format t "docs/citations.tsv: ~D rows~%" (length rows))
               t)
              (stale
               (format t "docs/citations.tsv is stale, ~D row~:P (tools/citations.sh write):~%~{~{  ~(~A~) ~{~A ~}~}~%~}"
                       (length stale) (subseq stale 0 (min 20 (length stale))))
               nil)
              (t (format t "docs/citations.tsv: ~D rows, current~%" (length rows)) t))))))

(defun main ()
  "RUN with the command line's last two arguments, MODE and PORT-ROOT; exits
   0 when it holds, 1 when not, 2 for another command line."
  (destructuring-bind (&optional root mode) (last sb-ext:*posix-argv* 2)
    (rotatef root mode)
    (unless (and root (member mode '("check" "write" "report") :test #'equal)
                 (uiop:directory-exists-p (uiop:ensure-directory-pathname root)))
      (format *error-output* "port-citations: MODE (check, write or report) and PORT-ROOT, not ~S ~S~%" mode root)
      (uiop:quit 2))
    (uiop:quit (if (run mode (truename (uiop:ensure-directory-pathname root))) 0 1))))
