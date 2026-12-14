;;;; tools/sbcl-anchors.lisp — the SBCL architecture guide's anchors, held
;;;; against an SBCL source tree and against the guide's pages (internal record of 2026-12-06,
;;;; decision of 2026-12-06).
;;;;
;;;; WHY THIS FILE EXISTS. docs/sbcl-architecture/ explains SBCL's object
;;;; representation, allocation, collector, compiler and backends to a reader
;;;; who knows Lisp but not SBCL's internals. Every claim it makes about SBCL
;;;; carries an ANCHOR, written in a page as [ID: FILE:START-END], and the
;;;; tracked table data/sbcl-architecture-anchors.sexp holds each anchor with
;;;; the exact text it quotes from those lines. Prose about another program's
;;;; source goes stale silently when that program is released again; a quote
;;;; checked against the new source does not.
;;;;
;;;; TWO CHECKS, kept apart because the gate cannot hold SBCL's source:
;;;;
;;;;   CHECK-TREE  BY HAND, with a path. Each anchor's quote, whitespace
;;;;               collapsed, must lie inside its file's lines START-END,
;;;;               whitespace collapsed. A verdict per anchor: :OK; :MOVED
;;;;               (the quote is elsewhere in the file: the new lines given);
;;;;               :GONE (not in the file); :NO-FILE. Run it on the next
;;;;               release's tree and the stale claims are named.
;;;;   AGREEMENT-PROBLEMS  IN THE GATE (label sbcl-architecture). The pages
;;;;               and the table agree: every page reference names a row, with
;;;;               the row's file and lines, from the row's part's page; every
;;;;               row is cited; part 6's map of the engine's internal SBCL
;;;;               names covers exactly the names data/sbcl-dependence.sexp
;;;;               tiers :internal, and the page shows the map RENDER-ENGINE-MAP
;;;;               renders.
;;;;
;;;; A FILE is relative to the SBCL source root (src/..., contrib/...) or, for
;;;; a row with :ROOT :DOC, to the directory holding NEWS, BUGS, CREDITS and
;;;; COPYING (doc/sbcl/ in a binary distribution; the source root itself in a
;;;; git checkout of SBCL).
;;;;
;;;; Usage (any SBCL; nothing of the engine is needed):
;;;;   (load "tools/sbcl-anchors.lisp")
;;;;   (sbcl-anchors:check-tree "/path/to/sbcl/" :doc-root "/path/to/doc/sbcl/")
;;;;   (sbcl-anchors:agreement-problems)
;;;;   (sbcl-anchors:render-engine-map)   ; part 6's table, after the census moves

(defpackage #:sbcl-anchors
  (:use #:cl)
  (:export #:*root* #:*table* #:*pages* #:*census* #:*outside-classes*
           #:read-table #:anchors #:engine-names #:anchor-id
           #:collapse #:check-anchor #:check-tree
           #:page-refs #:pages #:census-internal-names
           #:agreement-problems #:render-engine-map
           #:row-problems #:reference-problems #:engine-map-problems
           #:+map-begin+ #:+map-end+))

(in-package #:sbcl-anchors)

(defvar *root*
  (let ((here #.(or *compile-file-truename* *load-truename*)))
    (make-pathname :directory (butlast (pathname-directory here)) :name nil :type nil
                   :defaults here))
  "The repository root: the directory above this file's tools/.")

(defparameter *table* "data/sbcl-architecture-anchors.sexp"
  "The anchor table, relative to *ROOT*: (:SBCL-VERSION V :ANCHORS (ROW...)
   :ENGINE-NAMES (ROW...)). An anchor row: :ID, :PART (0 the index, 1-6 a
   part), :FILE, :ROOT (:SRC, the default, or :DOC), :LINES (START END) and
   :QUOTE, the exact text quoted. An engine-name row: :NAME (PACKAGE:NAME,
   as the census spells them), :PART (1-5) or :CLASS (one of
   *OUTSIDE-CLASSES*), and :NOTE, what the name touches.")

(defparameter *pages* "docs/sbcl-architecture/"
  "The guide's pages, relative to *ROOT*: index.md (part 0) and NN-NAME.md,
   part NN.")

(defparameter *census* "data/sbcl-dependence.sexp"
  "The census of SBCL names the trees use (internal record of 2026-12-02), relative to *ROOT*:
   part 6 maps each name it tiers :INTERNAL.")

(defparameter *outside-classes* '(:debugger :operating-system :reader-printer :clos)
  "The classes of an engine name outside parts 1-5: the debugger and
   introspection of functions; the operating-system interface; the reader,
   printer and text streams; CLOS. internal record of 2026-12-06's H2 registered the first three;
   the census needed the fourth.")

(defun repo-file (name &optional (root *root*))
  "NAME, a path relative to the repository, under ROOT."
  (merge-pathnames name root))

(defun as-directory (path)
  "PATH (a string or pathname) as a directory pathname: a source root given
   without its trailing slash still names the directory."
  (let ((p (pathname path)))
    (if (or (pathname-name p) (pathname-type p))
        (make-pathname :directory (append (or (pathname-directory p) (list :relative))
                                          (list (file-namestring p)))
                       :name nil :type nil :defaults p)
        p)))

(defun read-text (path)
  "PATH's text, UTF-8, an undecodable byte read as a replacement character
   (a few of SBCL's files carry Latin-1 in comments)."
  (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
    (let* ((out (make-string (file-length in)))
           (n (read-sequence out in)))
      (subseq out 0 n))))

(defun read-sexp-file (path)
  "The first form of PATH (after its ;;;; header), read without evaluation."
  (with-open-file (in path :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package "SBCL-ANCHORS")))
      (read in))))

(defun read-table (&optional (file (repo-file *table*)))
  "The anchor table (*TABLE*), a plist."
  (read-sexp-file file))

(defun anchors (&optional (table (read-table)))
  "The table's anchor rows."
  (getf table :anchors))

(defun engine-names (&optional (table (read-table)))
  "The table's engine-name rows: part 6's map."
  (getf table :engine-names))

(defun anchor-id (anchor)
  "An anchor row's id."
  (getf anchor :id))

(defun whitespace-char-p (c)
  "Whether C is whitespace for COLLAPSE."
  (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun collapse (text)
  "TEXT with each run of whitespace one space and none at either end: a quote
   is compared with its lines this way, so re-indenting or re-filling a
   comment moves no verdict, and any other change to its words does."
  (with-output-to-string (out)
    (let ((gap nil) (started nil))
      (loop for c across text
            do (if (whitespace-char-p c)
                   (setf gap started)
                   (progn (when gap (write-char #\Space out))
                          (setf gap nil started t)
                          (write-char c out)))))))

(defun file-lines (path)
  "PATH's lines, a vector (line N at index N-1)."
  (with-input-from-string (in (read-text path))
    (coerce (loop for line = (read-line in nil) while line collect line) 'vector)))

(defun range-text (lines start end)
  "Lines START-END (1-based, inclusive) of LINES, collapsed; NIL when the
   range is not inside the file."
  (when (<= 1 start end (length lines))
    (collapse (format nil "~{~A~%~}" (coerce (subseq lines (1- start) end) 'list)))))

(defun find-quote (quote lines)
  "Where QUOTE (collapsed) lies in LINES, as (START END), the first place; NIL
   when nowhere. The file collapsed is its lines' pieces joined by one space,
   each line's piece starting at a recorded offset."
  (let ((offsets (make-array (length lines) :initial-element nil))
        (pos 0))
    (let ((text (with-output-to-string (out)
                  (loop for line across lines
                        for i from 0
                        for piece = (collapse line)
                        when (plusp (length piece))
                          do (when (plusp pos)
                               (write-char #\Space out)
                               (incf pos))
                             (setf (aref offsets i) pos)
                             (write-string piece out)
                             (incf pos (length piece))))))
      (let ((at (and (plusp (length quote)) (search quote text))))
        (flet ((line-at (position)
                 (let ((best nil))
                   (loop for off across offsets
                         for n from 1
                         when (and off (<= off position)) do (setf best n))
                   best)))
          (and at (list (line-at at) (line-at (+ at (length quote) -1)))))))))

(defun check-anchor (anchor source-root &optional (doc-root source-root))
  "(values VERDICT DETAIL) for ANCHOR against the tree at SOURCE-ROOT (its doc
   files at DOC-ROOT): :OK; :MOVED, DETAIL the quote's lines now (START END);
   :GONE, the quote nowhere in its file; :NO-FILE, DETAIL the path looked for."
  (let ((path (merge-pathnames (getf anchor :file)
                               (as-directory (if (eq (getf anchor :root) :doc) doc-root source-root)))))
    (if (not (probe-file path))
        (values :no-file (namestring path))
        (let* ((lines (file-lines path))
               (quote (collapse (getf anchor :quote)))
               (range (getf anchor :lines))
               (text (range-text lines (first range) (second range))))
          (if (and text (plusp (length quote)) (search quote text))
              (values :ok nil)
              (let ((now (find-quote quote lines)))
                (if now
                    (values :moved now)
                    (values :gone nil))))))))

(defun check-tree (source-root &key (doc-root source-root) (anchors (anchors))
                                   (stream *standard-output*))
  "Every anchor of ANCHORS against the SBCL tree at SOURCE-ROOT (BY HAND: the
   file header). Prints a line per anchor not :OK — its id, verdict, and the
   new lines or the path missed — and a total. (values ALL-OK VERDICTS),
   VERDICTS a list of (ID VERDICT DETAIL)."
  (let ((verdicts (loop for a in anchors
                        collect (multiple-value-bind (verdict detail)
                                    (check-anchor a source-root doc-root)
                                  (list (anchor-id a) verdict detail)))))
    (dolist (v verdicts)
      (unless (eq (second v) :ok)
        (format stream "~&~A ~A~@[ ~A~]~%" (first v) (second v) (third v))))
    (format stream "~&sbcl-anchors: ~D anchors, ~D ok~%"
            (length verdicts) (count :ok verdicts :key #'second))
    (values (every (lambda (v) (eq (second v) :ok)) verdicts) verdicts)))

(defun id-char-p (c)
  "Whether C may be in an anchor id: lower-case letters, digits, hyphens."
  (or (lower-case-p c) (digit-char-p c) (char= c #\-)))

(defun parse-ref (text i)
  "The page reference [ID: FILE:START-END] that begins at TEXT's I (a #\\[),
   as (ID FILE START END); NIL when what begins there is not one."
  (let ((j (position-if-not #'id-char-p text :start (1+ i))))
    (when (and j (> j (1+ i)) (< (1+ j) (length text))
               (char= (char text j) #\:) (char= (char text (1+ j)) #\Space))
      (let* ((close (position #\] text :start j))
             (body (and close (subseq text (+ j 2) close)))
             (colon (and body (position #\: body :from-end t)))
             (dash (and colon (position #\- body :start colon))))
        (when (and dash (plusp colon) (not (find #\Newline body)))
          (let ((start (ignore-errors (parse-integer body :start (1+ colon) :end dash)))
                (end (ignore-errors (parse-integer body :start (1+ dash)))))
            (when (and start end)
              (list (subseq text (1+ i) j) (subseq body 0 colon) start end))))))))

(defun page-refs (text)
  "Every anchor reference in a page's TEXT, in order: (ID FILE START END)."
  (loop for i = (position #\[ text) then (position #\[ text :start (1+ i))
        while i
        for ref = (parse-ref text i)
        when ref collect ref))

(defun page-part (name)
  "The part a page's file NAME (without directory) holds: 0 for index.md, NN
   for NN-NAME.md, NIL for any other."
  (cond ((string= name "index.md") 0)
        ((and (> (length name) 3) (digit-char-p (char name 0)) (digit-char-p (char name 1))
              (char= (char name 2) #\-))
         (parse-integer name :end 2))))

(defun pages (&optional (root *root*))
  "The guide's pages as (NAME PART TEXT), NAME the file's name, in name order."
  (let ((files (directory (merge-pathnames (concatenate 'string *pages* "*.md") root))))
    (sort (loop for f in files
                for name = (file-namestring f)
                collect (list name (page-part name) (read-text f)))
          #'string< :key #'first)))

(defun census-internal-names (&optional (file (repo-file *census*)))
  "The census's :INTERNAL-tier names, as ((\"PACKAGE:NAME\" STATUS) ...) in
   name order, STATUS the name's status in its package (:EXTERNAL or not)."
  (let ((names (loop for e in (getf (read-sexp-file file) :entries)
                     when (eq (getf e :tier) :internal)
                       collect (list (format nil "~A:~A" (getf e :package) (getf e :name))
                                     (getf e :status)))))
    (sort (remove-duplicates names :test #'string= :key #'first) #'string< :key #'first)))

(defparameter +map-begin+ "<!-- engine-map -->"
  "The line before part 6's map of engine names, in its page.")

(defparameter +map-end+ "<!-- /engine-map -->"
  "The line after part 6's map of engine names, in its page.")

(defun class-text (class)
  "How part 6's map names an outside CLASS."
  (ecase class
    (:debugger "outside: the debugger and function introspection")
    (:operating-system "outside: the operating-system interface")
    (:reader-printer "outside: the reader, printer and text streams")
    (:clos "outside: CLOS")))

(defun render-engine-map (&key (engine-names (engine-names)) (census (census-internal-names))
                               (pages (pages)))
  "Part 6's map, from +MAP-BEGIN+ to +MAP-END+: a row per engine name in name
   order — the name as the trees write it, the part that explains what it
   touches (a link to that part's page) or its outside class, and the row's
   :NOTE. A name the census does not list is written with two colons."
  (with-output-to-string (out)
    (format out "~A~%| Name | Explained in | What it touches |~%|---|---|---|~%" +map-begin+)
    (dolist (row (sort (copy-list engine-names) #'string< :key (lambda (r) (getf r :name))))
      (let* ((name (getf row :name))
             (colon (position #\: name))
             (status (second (assoc name census :test #'string=)))
             (part (getf row :part))
             (page (and part (find part pages :key #'second))))
        (format out "| `~(~A~)~:[::~;:~]~(~A~)` | ~A | ~A |~%"
                (subseq name 0 colon) (eq status :external) (subseq name (1+ colon))
                (if part
                    (format nil "[part ~D](~A)" part (if page (first page) "?"))
                    (class-text (getf row :class)))
                (getf row :note))))
    (format out "~A~%" +map-end+)))

(defun row-problems (anchors)
  "What is wrong with ANCHORS' rows on their own: a duplicate id; a part not
   0-6; no file; lines not 1 <= START <= END within 12 lines; a quote under 20
   or over 300 characters (the guide quotes SBCL briefly, never copies it)."
  (let ((problems '()) (seen (make-hash-table :test #'equal)))
    (dolist (a anchors (nreverse problems))
      (let ((id (anchor-id a)) (lines (getf a :lines)) (quote (getf a :quote)))
        (flet ((bad (control &rest args)
                 (push (format nil "~A: ~?" id control args) problems)))
          (when (gethash id seen) (bad "the id is in the table twice"))
          (setf (gethash id seen) t)
          (unless (typep (getf a :part) '(integer 0 6)) (bad "part ~S is not 0-6" (getf a :part)))
          (unless (stringp (getf a :file)) (bad "no file"))
          (unless (member (getf a :root :src) '(:src :doc)) (bad "root ~S is not :src or :doc" (getf a :root)))
          (unless (and (= (length lines) 2) (every #'integerp lines)
                       (<= 1 (first lines) (second lines) (+ (first lines) 11)))
            (bad "lines ~S are not START END, 1 <= START <= END, within 12 lines" lines))
          (unless (and (stringp quote) (<= 20 (length (collapse quote)) 300))
            (bad "the quote is not a string of 20-300 characters")))))))

(defun reference-problems (anchors pages)
  "What the PAGES' references and ANCHORS disagree on: a reference to an id the
   table lacks; one whose file or lines are not its row's; one from a page
   that is not its row's part's; a row no page cites."
  (let ((problems '()) (cited (make-hash-table :test #'equal)))
    (dolist (page pages)
      (destructuring-bind (name part text) page
        (dolist (ref (page-refs text))
          (destructuring-bind (id file start end) ref
            (let ((row (find id anchors :key #'anchor-id :test #'string=)))
              (setf (gethash id cited) t)
              (cond ((null row)
                     (push (format nil "~A cites ~A, which the table lacks" name id) problems))
                    ((not (and (string= file (getf row :file))
                               (equal (list start end) (getf row :lines))))
                     (push (format nil "~A cites ~A at ~A:~D-~D; the table has ~A:~{~D-~D~}"
                                   name id file start end (getf row :file) (getf row :lines))
                           problems))
                    ((not (eql part (getf row :part)))
                     (push (format nil "~A (part ~A) cites ~A, a part ~A anchor"
                                   name part id (getf row :part))
                           problems))))))))
    (dolist (a anchors)
      (unless (gethash (anchor-id a) cited)
        (push (format nil "~A is cited by no page" (anchor-id a)) problems)))
    (nreverse problems)))

(defun engine-map-problems (engine-names census pages)
  "What part 6's map and the census disagree on: an internal name the map
   lacks; a mapped name the census does not tier internal; a row neither in a
   part 1-5 nor in an outside class; part 6's page not showing the map
   RENDER-ENGINE-MAP renders."
  (let* ((problems '())
         (mapped (mapcar (lambda (r) (getf r :name)) engine-names))
         (internal (mapcar #'first census)))
    (dolist (name (set-difference internal mapped :test #'string=))
      (push (format nil "the census's internal name ~A is not in part 6's map" name) problems))
    (dolist (name (set-difference mapped internal :test #'string=))
      (push (format nil "part 6 maps ~A, which the census does not tier internal" name) problems))
    (dolist (row engine-names)
      (let ((part (getf row :part)) (class (getf row :class)))
        (unless (if part
                    (and (null class) (typep part '(integer 1 5)))
                    (member class *outside-classes*))
          (push (format nil "~A: neither a part 1-5 nor an outside class (~S ~S)"
                        (getf row :name) part class)
                problems))
        (unless (stringp (getf row :note))
          (push (format nil "~A: no note" (getf row :name)) problems))))
    (let ((page (find 6 pages :key #'second)))
      (cond ((null page) (push "there is no part 6 page" problems))
            ((not (search (render-engine-map :engine-names engine-names :census census
                                             :pages pages)
                          (third page)))
             (push (format nil "~A does not show the map RENDER-ENGINE-MAP renders" (first page))
                   problems))))
    (nreverse problems)))

(defun agreement-problems (&key (table (read-table)) (pages (pages))
                                (census (census-internal-names)))
  "Every way the guide's PAGES and the TABLE disagree (IN THE GATE: the file
   header), as strings; NIL when they agree. The index must link every part
   page."
  (let ((index (find 0 pages :key #'second)))
    (append (row-problems (anchors table))
            (reference-problems (anchors table) pages)
            (if index
                (loop for (name part) in pages
                      when (and part (plusp part) (not (search name (third index))))
                        collect (format nil "index.md does not link ~A" name))
                (list "there is no index.md"))
            (engine-map-problems (engine-names table) census pages))))
