;;;; tools/layered-view.lisp — the GENERATED layered view of the instruments,
;;;; the rules and the memory topics, and its LINT and CHECK: (W), the agents'
;;;; bootstrap (internal record of 2026-11-09 S2 built it as arm (c); internal record of 2026-11-10 lands it,
;;;; decisions of 2026-11-10, 2026-11-10, 2026-11-10, 2026-11-10, 2026-11-10, 2026-11-10, 2026-11-10).
;;;;
;;;; WHAT IS GENERATED:
;;;;   CLAUDE.md                  the L0 (with :l0): the principle and every
;;;;                              routed instrument by the name a session
;;;;                              types (cg:, lisp-search ...), one line per
;;;;                              rule of internal record docs/rules.md, where the memory
;;;;                              topics and this view's maintenance are
;;;;   internal record docs/view/index.md         question shape -> instrument, load step,
;;;;                              load state, one call
;;;;   internal record docs/view/instruments/N.md one page per instrument: its header's title,
;;;;                              what it answers and is not for, the UNIT one
;;;;                              entry of its answer is (quoted from the
;;;;                              Unit: paragraph of its counting function's
;;;;                              docstring), load step and state, USAGE block
;;;;                              verbatim, packages, registry
;;;;   internal record docs/view/hook-grep.json   what the grep hook prints (the settings'
;;;;                              hook cats it, so no copy goes stale)
;;;;   internal record docs/view/load-state.sexp  the packages a fresh server image has
;;;;   internal record docs/view/maintenance.md   regeneration, the check, the memory's
;;;;                              conventions, how a boot change is measured
;;;;   internal record docs/view/topics.md        (with :memory, where the memory is; NEVER
;;;;                              committed) the topic index: one line per
;;;;                              group page with its count (internal record of 2026-11-11,
;;;;                              decision of 2026-11-11), the disciplines first
;;;;   internal record docs/view/topics/GROUP.md  (the same) every live topic of one type
;;;;                              from its own front matter; relocated.md
;;;;                              the text relocated from MEMORY.md; a
;;;;                              SUPERSEDED topic omitted
;;;; WHAT IS WRITTEN by hand: tools/layered-view-shapes.sexp (per instrument
;;;; its question, what it is not for, its load step, one call, its counting
;;;; function) and internal record docs/rules.md (the rules, each with a **Rule:** line). An
;;;; instrument is every tools/*.lisp whose header has a USAGE block, plus
;;;; every entry of that table.
;;;;
;;;; THE LINT (LINT): over the tree and the view —
;;;;   :no-page        an instrument (USAGE block or table entry) with no page
;;;;   :bad-prefix     a page, a USAGE block or the hook naming a package
;;;;                   prefix no package in the tree defines and no known
;;;;                   library provides (tg:, ai:)
;;;;   :hook-disagrees the grep hook neither printing hook-grep.json nor naming
;;;;                   the index's where-used instrument
;;;;   :no-unit        a counting instrument whose docstring has no Unit:
;;;;   :no-rule        a section of internal record docs/rules.md with no **Rule:** line
;;;; and, with the memory —
;;;;   :unreachable    a live topic file neither the index nor a group page
;;;;                   names
;;;;   :topic-page-stale  a group page missing, out of step with the index,
;;;;                   or not named by it
;;;;   :superseded-indexed  a SUPERSEDED topic the topic index names
;;;;   :superseded-unmarked :reverses-unnamed :superseded-dangling
;;;;                   decision of 2026-11-10's reversal marks (REVERSAL-FINDINGS)
;;;;   :stub-grown     the MEMORY.md boot stub growing again
;;;; THE CHECK (CHECK), the gate's layered-view suite: SELF-TEST, then the
;;;; committed view byte for byte against a regeneration (:stale), the load
;;;; state re-probed, the tree's lint, nothing memory-derived tracked
;;;; (:memory-tracked), the memory's lint as advisories where it is.
;;;;
;;;; USAGE
;;;;   (load "tools/layered-view.lisp")
;;;;   (layered-view:generate :root "TREE/" :out "TREE/internal record docs/view/" :l0 "TREE/CLAUDE.md"
;;;;                          :memory "MEMORY/" :registries t)
;;;;   (layered-view:lint :root "TREE/" :memory "MEMORY/" :view "TREE/internal record docs/view/")
;;;;     ; => the findings, (KIND SUBJECT DETAIL) each; printed one per line
;;;;   (layered-view:check)            ; => (values pass fail skip), as the gate runs it
;;;;   (layered-view:install-memory-stub :root "TREE/" :memory "MEMORY/")  ; the switch-over's memory step
;;;;   tools/layered-view.sh regen | topics [--if-stale] | check

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-ppcre")

(defpackage #:layered-view
  (:use #:cl)
  (:export #:generate #:lint #:check #:instruments #:topic-index #:write-topics #:reversal-findings
           #:rules #:probe-load-state #:self-test #:default-memory #:install-memory-stub
           #:memory-stub-text #:*known-external-prefixes*))

(in-package #:layered-view)

(defparameter *known-external-prefixes*
  '("cl" "common-lisp" "cl-user" "asdf" "uiop" "ql" "quicklisp" "sb-ext" "sb-mop" "sb-introspect"
    "sb-int" "sb-impl" "sb-sys" "sb-kernel" "sb-c" "sb-posix" "sb-thread" "sb-cltl2" "cl-ppcre" "ppcre"
    "alexandria" "authority" "cl-authority-controller" "ai-interact-mcp" "aim" "fiveam" "keyword"
    "ai-interact-mcp/cl-mcp/utils/clgrep")
  "Package prefixes a page may name that this tree does not define: the
   libraries the tree loads. Not tg (trivial-garbage is not what a page
   means by it) and not ai (no such package).")

(defparameter *shape-titles*
  (with-open-file (s (merge-pathnames "layered-view-shapes.sexp" (or *load-truename* *default-pathname-defaults*)))
    (read s)
    (read s))
  "The index's question shapes, in its order: the second form of
   layered-view-shapes.sexp, which ai-interact-mcp's guide reads too.")

(defun file-lines (path)
  (uiop:split-string (uiop:read-file-string path :external-format :utf-8) :separator '(#\Newline)))

(defun comment-text (line)
  "LINE without its leading semicolons and one space; NIL if not a comment."
  (let ((l (string-left-trim " " line)))
    (when (and (plusp (length l)) (char= (char l 0) #\;))
      (let ((s (string-left-trim ";" l)))
        (if (and (plusp (length s)) (char= (char s 0) #\Space)) (subseq s 1) s)))))

(defun header-lines (path)
  "The file header: its leading comment lines (blank lines allowed), as text."
  (loop for line in (file-lines path)
        for c = (comment-text line)
        while (or c (string= (string-trim " " line) ""))
        when c collect c))

(defun usage-block (header)
  "The USAGE block of HEADER: the heading line (USAGE, Usage: …), then its
   lines up to the first blank comment line after the first non-blank one."
  (let ((start (position-if (lambda (l) (let ((s (string-left-trim " " l)))
                                          (and (>= (length s) 5) (string-equal "usage" s :end2 5))))
                            header)))
    (when start
      (let ((out (list (nth start header))) (seen nil))
        (dolist (l (nthcdr (1+ start) header) (nreverse out))
          (let ((blank (string= (string-trim " " l) "")))
            (cond ((and blank seen) (return (nreverse out)))
                  (blank nil)
                  (t (setf seen t) (push l out)))))))))

(defun defined-packages (path)
  "((NAME NICKNAME …) …) for every DEFPACKAGE in PATH's text, down-cased."
  (let ((text (uiop:read-file-string path :external-format :utf-8))
        (out '()))
    (cl-ppcre:do-matches (s e "\\(defpackage\\s+[#:]*[A-Za-z0-9./_-]+" text)
      (let* ((name (string-downcase (cl-ppcre:regex-replace "^\\(defpackage\\s+[#:]*" (subseq text s e) "")))
             (form-end (or (search (format nil "~%(") text :start2 e) (length text)))
             (nick (cl-ppcre:scan-to-strings "\\(:nicknames([^)]*)\\)" text :start e :end form-end)))
        (push (cons name
                    (and nick
                         (mapcar (lambda (n) (string-downcase (string-left-trim "#:" n)))
                                 (cl-ppcre:all-matches-as-strings "[#:]*[A-Za-z0-9./_-]+"
                                                                  (subseq nick 11 (1- (length nick)))))))
              out)))
    (nreverse out)))

(defun tree-prefixes (root)
  "Every package name and nickname a DEFPACKAGE in ROOT's src/ and tools/
   defines, down-cased."
  (let ((out '()))
    (dolist (f (append (directory (merge-pathnames "src/**/*.lisp" root))
                       (directory (merge-pathnames "tools/*.lisp" root)))
               (remove-duplicates out :test #'string=))
      (dolist (p (defined-packages f))
        (dolist (n p) (push n out))))))

(defun prefixes-in (text)
  "The package prefixes TEXT uses in call position: (PREFIX:NAME or 'PREFIX:NAME."
  (let ((out '()))
    (cl-ppcre:do-register-groups (p) ("[(']([A-Za-z][A-Za-z0-9./_-]*)::?[A-Za-z*+%]" text)
      (pushnew (string-downcase p) out :test #'string=))
    (nreverse out)))

(defvar *shapes-file* (merge-pathnames "layered-view-shapes.sexp" (or *load-truename* *default-pathname-defaults*))
  "The written half, beside this file: a view of another tree (the frozen
   arm) is generated with THIS tree's table.")

(defun instruments (root &key (shapes *shapes-file*))
  "Every instrument: each tools/*.lisp whose header has a USAGE block, and
   each entry of SHAPES, merged by file. A plist each: :name :file :title
   :usage :packages, and the table's :use :not :load :call :shapes
   :package :prefix :surface where it has an entry."
  (let* ((table (with-open-file (s shapes) (read s)))
         ;; DIRECTORY answers truenames, so ROOT must be one for
         ;; ENOUGH-NAMESTRING to give "tools/x.lisp" (/var is /private/var)
         (root (truename (uiop:ensure-directory-pathname root)))
         (out '()))
    (dolist (f (sort (directory (merge-pathnames "tools/*.lisp" root)) #'string< :key #'namestring))
      (let* ((header (header-lines f))
             (usage (usage-block header)))
        (when usage
          (push (list :name (pathname-name f) :file (enough-namestring f root)
                      :title (first header) :usage usage :packages (defined-packages f))
                out))))
    (dolist (entry table)
      (let ((have (and (getf entry :file)
                       (find (getf entry :file) out :key (lambda (i) (getf i :file)) :test #'equal))))
        (if have
            ;; the table's keys first (GETF finds them), the header's after
            (setf out (substitute (append entry have) have out))
            (let ((path (and (getf entry :file) (probe-file (merge-pathnames (getf entry :file) root)))))
              (push (append (list :title (if path (first (header-lines path)) (getf entry :surface))
                                  :usage (and path (usage-block (header-lines path)))
                                  :packages (and path (defined-packages path)))
                            entry)
                    out)))))
    (sort out #'string< :key (lambda (i) (getf i :name)))))

(defun probe-load-state (root preload candidates)
  "Which of CANDIDATES (package names) exist in a FRESH image started as
   the MCP server starts: ai-interact-mcp and the PRELOAD systems quickloaded,
   ASDF pinned to ROOT ahead of this image's own CL_SOURCE_REGISTRY, the
   rest of this image's environment inherited: a host whose dependencies
   ASDF finds only through that environment (the Apple M4 Max machine's gate mirror, named by
   XDG_CONFIG_HOME's source-registry.conf) finds them there, as the MCP
   server does. Asked with FIND-PACKAGE in a child sbcl."
  (let* ((parent (uiop:getenv "CL_SOURCE_REGISTRY"))
         (form (format nil "(progn (ql:quickload :ai-interact-mcp :silent t) (dolist (s '~s) (ignore-errors (ql:quickload s :silent t))) (format t \"~~&LOADSTATE ~~a~~%\" (write-to-string (remove-if-not #'find-package '~s) :pretty nil)))"
                       preload candidates))
         ;; its FASLs in a scratch of its own (decision of 2026-11-09, internal record of 2026-11-14: the
         ;; gate's one owner, CL-XML-VOCABULARIES/VERIFY's)
         (out (progn
                (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
                  (let ((*standard-output* (make-broadcast-stream)))
                    (load (merge-pathnames "tools/verify-everything.lisp" root))))
                (uiop:symbol-call
                 "CL-XML-VOCABULARIES/VERIFY" "CALL-WITH-CHILD-FASL-SCRATCH"
                 (lambda (environment scratch)
                   (declare (ignore scratch))
                   (uiop:run-program (list "sbcl" "--non-interactive" "--eval" form)
                                     :output :string :error-output nil :ignore-error-status t
                                     :environment
                                     (cons (format nil "CL_SOURCE_REGISTRY=~a//:~@[~a~]" (namestring root)
                                                   (and parent (plusp (length parent)) parent))
                                           (remove-if (lambda (v) (eql 0 (search "CL_SOURCE_REGISTRY=" v)))
                                                      environment)))))))
         (line (cl-ppcre:scan-to-strings "LOADSTATE .*" out)))
    (if line
        (read-from-string (subseq line 10))
        (error "probe-load-state: no LOADSTATE line from the child image:~%~a"
               (subseq out (max 0 (- (length out) 2000)))))))

(defun matching-close (text start)
  "The index just past the list opening at START in TEXT (its open
   parenthesis); strings, |...| names, character names and ; comments are
   skipped. NIL when it does not close."
  (let ((depth 0) (i start) (n (length text)))
    (loop
      (when (>= i n) (return nil))
      (let ((c (char text i)))
        (cond ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\\))
               (incf i 3))
              ((char= c #\")
               (incf i)
               (loop while (and (< i n) (char/= (char text i) #\"))
                     do (when (char= (char text i) #\\) (incf i))
                        (incf i))
               (incf i))
              ((char= c #\|)
               (setf i (1+ (or (position #\| text :start (1+ i)) (1- n)))))
              ((char= c #\;)
               (setf i (or (position #\Newline text :start i) n)))
              ((char= c #\()
               (incf depth) (incf i))
              ((char= c #\))
               (decf depth) (incf i)
               (when (zerop depth) (return i)))
              (t (incf i)))))))

(defun read-docstring (text start)
  "The string literal at START in TEXT (after whitespace), unescaped; NIL
   when the next thing there is not a string."
  (let ((i (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text :start start)))
    (when (and i (char= (char text i) #\"))
      (with-output-to-string (o)
        (let ((j (1+ i)))
          (loop while (< j (length text))
                do (let ((c (char text j)))
                     (cond ((char= c #\\) (incf j) (when (< j (length text)) (write-char (char text j) o)))
                           ((char= c #\") (return))
                           (t (write-char c o))))
                   (incf j)))))))

(defun defun-docstring (path name)
  "The docstring of the DEFUN of NAME (any case) in the file PATH, read
   from its TEXT: nothing is loaded, so a tool whose packages are absent
   still has one. NIL when PATH, the DEFUN or its docstring is missing."
  (let ((text (and path (probe-file path) (uiop:read-file-string path :external-format :utf-8))))
    (when text
      (multiple-value-bind (s e)
          (cl-ppcre:scan (format nil "(?i)\\(defun\\s+~a[\\s(]" (cl-ppcre:quote-meta-chars name)) text)
        (declare (ignore s))
        (let* ((ll (and e (position #\( text :start (1- e))))
               (end (and ll (matching-close text ll))))
          (and end (read-docstring text end)))))))

(defun docstring-paragraph (doc lead)
  "The paragraph of DOC whose first line begins, after spaces, with LEAD,
   up to the next blank line, its lines joined by one space; NIL if none."
  (let ((out '()) (in nil))
    (dolist (l (uiop:split-string doc :separator '(#\Newline)))
      (let ((s (string-trim " " l)))
        (cond (in (if (string= s "") (return) (push s out)))
              ((and (>= (length s) (length lead)) (string= lead s :end2 (length lead)))
               (setf in t)
               (push s out)))))
    (when out (format nil "~{~a~^ ~}" (nreverse out)))))

(defun instrument-unit (inst root aim-root)
  "What one entry of INST's answer is, from the docstring of its :counts
   function (FILE FUNCTION; a FILE \"aim:PATH\" is PATH under AIM-ROOT,
   ai-interact-mcp's source): (FUNCTION KIND TEXT), KIND :unit with the
   docstring's Unit: paragraph, else :returns with its Returns paragraph,
   :missing when it states neither, :no-source when the file is not on this
   host. NIL for an instrument with no :counts."
  (destructuring-bind (&optional file fn) (getf inst :counts)
    (when fn
      (let* ((path (if (and (>= (length file) 4) (string= "aim:" file :end2 4))
                       (and aim-root (merge-pathnames (subseq file 4) (uiop:ensure-directory-pathname aim-root)))
                       (merge-pathnames file root)))
             (doc (and path (defun-docstring path fn)))
             (unit (and doc (docstring-paragraph doc "Unit:")))
             (returns (and doc (not unit) (docstring-paragraph doc "Returns"))))
        (cond (unit (list fn :unit (string-left-trim " " (subseq unit 5))))
              (returns (list fn :returns returns))
              ((or (null path) (not (probe-file path))) (list fn :no-source nil))
              (t (list fn :missing nil)))))))

(defun tombstone-p (path)
  (let ((head (with-open-file (s path :external-format :utf-8)
                (loop repeat 8 for l = (read-line s nil) while l collect l))))
    (some (lambda (l) (search "MOVED IN-TREE" l)) head)))

(defun frontmatter (path)
  "PATH's front matter as ((KEY . VALUE) ...), KEY down-cased and a nested
   key (metadata: type:) under its own name, VALUE without one pair of
   surrounding quotes; NIL when the file has none."
  (let ((lines (with-open-file (s path :external-format :utf-8)
                 (loop repeat 40 for l = (read-line s nil) while l collect l))))
    (when (and lines (string= (string-trim " " (first lines)) "---"))
      (loop for l in (rest lines)
            for colon = (position #\: l)
            until (string= (string-trim " " l) "---")
            when (and colon (plusp (length (string-trim " " (subseq l 0 colon)))))
              collect (cons (string-downcase (string-trim " " (subseq l 0 colon)))
                            (let ((v (string-trim " " (subseq l (1+ colon)))))
                              (if (and (>= (length v) 2) (char= (char v 0) #\") (char= (char v (1- (length v))) #\"))
                                  (subseq v 1 (1- (length v)))
                                  v)))))))

(defun description (path)
  "The description in PATH's front matter, or \"\"."
  (or (cdr (assoc "description" (frontmatter path) :test #'string=)) ""))

(defun superseded-p (description)
  "DESCRIPTION marks its topic reversed (decision of 2026-11-10): SUPERSEDED by FILE."
  (search "SUPERSEDED by " description))

(defun topic-files (memory)
  "MEMORY's topic files: its *.md but MEMORY.md, in name order."
  (sort (remove "MEMORY" (directory (merge-pathnames "*.md" (uiop:ensure-directory-pathname memory)))
                :key #'pathname-name :test #'string=)
        #'string< :key #'pathname-name))

(defun topic-index (memory)
  "(NAME TYPE DESCRIPTION) for every live topic file of MEMORY, from the
   file's own front matter, in name order. Left out: a tombstone (MOVED
   IN-TREE) and a topic whose description says SUPERSEDED by FILE (decision
   144; FILE holds the decision in force). TYPE is the front matter's type,
   else the file name's prefix (feedback, project, ...)."
  (loop for f in (topic-files memory)
        for name = (pathname-name f)
        for fm = (frontmatter f)
        for desc = (or (cdr (assoc "description" fm :test #'string=)) "")
        unless (or (tombstone-p f) (superseded-p desc))
          collect (list name
                        (or (cdr (assoc "type" fm :test #'string=))
                            (subseq name 0 (or (position #\_ name) (length name))))
                        desc)))

(defparameter *topic-groups*
  '(("feedback" . "Disciplines: how David wants the work done (read these before substantial work)")
    ("design" . "Designs")
    ("project" . "Project decisions and arcs")
    ("reference" . "References")
    ("user" . "The user")
    ("backlog" . "Backlog notes")
    ("research" . "Research"))
  "The topic index's group pages (topics/TYPE.md), in its order, by a
   topic's TYPE; a type not named here follows them under its own name, and
   the relocated MEMORY.md text (relocated.md) comes last. The disciplines come first: under
   (W) no MEMORY.md list at boot marks them (internal record of 2026-11-10 S1, M02).")

(defun write-topics (memory path)
  "Write the memory topic index for MEMORY to PATH (topics.md) and one page
   per group beside it, topics/GROUP.md in PATH's directory (decision of 2026-11-11):
   every live topic (TOPIC-INDEX) on its group's page (*TOPIC-GROUPS*, by
   TYPE), and the text relocated from MEMORY.md (narrative/*relocated*.md:
   decisions and arcs with no topic file of their own) with the narrative
   index on the page relocated.md. The index names each page with its count
   and its title, the disciplines first; each page's first line carries the
   same count, which the lint's :topic-page-stale compares. Every page of an
   earlier regeneration is removed first. Generated where the memory is,
   never committed. Returns the number of topics."
  (let* ((mem (uiop:ensure-directory-pathname memory))
         (dir (merge-pathnames "topics/" (uiop:pathname-directory-pathname path)))
         (topics (topic-index mem))
         (types (remove-duplicates (mapcar #'second topics) :test #'string=))
         (order (append (remove-if-not (lambda (g) (member g types :test #'string=)) (mapcar #'car *topic-groups*))
                        (sort (set-difference types (mapcar #'car *topic-groups*) :test #'string=) #'string<)))
         (superseded (count-if (lambda (f) (superseded-p (description f))) (topic-files mem)))
         (relocated (sort (mapcar #'namestring (directory (merge-pathnames "narrative/*relocated*.md" mem))) #'string<))
         (pages (append
                 (loop for g in order
                       collect (list g (or (cdr (assoc g *topic-groups* :test #'string=)) g)
                                     (loop for tp in topics
                                           when (string= (second tp) g)
                                             collect (format nil "- [~a](~a~a.md) — ~a" (first tp) (namestring mem) (first tp) (third tp)))))
                 (list (list "relocated" "Text relocated from MEMORY.md (decisions and arcs with no topic file of their own)"
                             (append (mapcar (lambda (r) (format nil "- [~a](~a)" (file-namestring r) r)) relocated)
                                     (when (probe-file (merge-pathnames "narrative/map.md" mem))
                                       (list (format nil "- [narrative/map.md](~anarrative/map.md): the narrative index" (namestring mem))))))))))
    (ensure-directories-exist dir)
    (dolist (old (directory (merge-pathnames "*.md" dir)))
      (delete-file old))
    (dolist (p pages)
      (destructuring-bind (g title lines) p
        (with-open-file (o (merge-pathnames (format nil "~a.md" g) dir) :direction :output :if-exists :supersede :external-format :utf-8)
          (format o "# Memory topics: ~a (~d entr~:@p; generated: tools/layered-view.lisp; the index: ../topics.md)~%~%" title (length lines))
          (format o "Open the ONE file a line names.~%~%~{~a~%~}" lines))))
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "# Memory topics — the index (generated: tools/layered-view.lisp, from each topic file's front matter)~%~%")
      (format o "The memory directory: ~a. ~d live topics on ~d group pages: open the ONE page a question belongs to, then the ONE file a line there names. Omitted: tombstones (MOVED IN-TREE) and the ~d topic~:p whose description says SUPERSEDED by FILE (decision of 2026-11-10) — FILE holds the decision in force.~%~%"
              (namestring mem) (length topics) (length pages) superseded)
      (dolist (p pages)
        (destructuring-bind (g title lines) p
          (format o "- [topics/~a.md](topics/~a.md) — ~d entr~:@p — ~a~%" g g (length lines) title))))
    (length topics)))

(defun topic-pages-text (view)
  "The topic index of VIEW (topics.md) and every group page (topics/*.md)
   as one string: what a topic must be named in to be reachable."
  (let ((view (uiop:ensure-directory-pathname view)))
    (format nil "~{~a~%~}"
            (mapcar (lambda (p) (uiop:read-file-string p :external-format :utf-8))
                    (remove nil (cons (probe-file (merge-pathnames "topics.md" view))
                                      (sort (directory (merge-pathnames "topics/*.md" view)) #'string< :key #'namestring)))))))

(defun topic-page-findings (view)
  "(:topic-page-stale PAGE DETAIL) for each group page of VIEW's topic index
   (decision of 2026-11-11) that is missing, out of step with the index — the count
   on its first line is not the index's: a page from another regeneration —
   or not named by the index at all."
  (let* ((view (uiop:ensure-directory-pathname view))
         (index-file (probe-file (merge-pathnames "topics.md" view)))
         (index (if index-file (uiop:read-file-string index-file :external-format :utf-8) ""))
         (named '())
         (out '()))
    (cl-ppcre:do-register-groups (page n) ("\\]\\(topics/([^)/]+\\.md)\\) — (\\d+) entr" index)
      (push page named)
      (let ((p (probe-file (merge-pathnames (format nil "topics/~a" page) view))))
        (if (null p)
            (push (list :topic-page-stale (format nil "topics/~a" page)
                        "a group page the index names is missing: tools/layered-view.sh topics")
                  out)
            (let ((have (nth-value 1 (cl-ppcre:scan-to-strings
                                      "\\((\\d+) entr"
                                      (with-open-file (s p :external-format :utf-8) (or (read-line s nil) ""))))))
              (unless (and have (string= (aref have 0) n))
                (push (list :topic-page-stale (format nil "topics/~a" page)
                            (format nil "out of step with the index (~a entries there, ~a here): tools/layered-view.sh topics"
                                    n (if have (aref have 0) "no count")))
                      out))))))
    (dolist (p (directory (merge-pathnames "topics/*.md" view)))
      (unless (member (file-namestring p) named :test #'string=)
        (push (list :topic-page-stale (format nil "topics/~a" (file-namestring p))
                    "a group page the index does not name: tools/layered-view.sh topics")
              out)))
    (nreverse out)))

(defun reversal-findings (memory)
  "Decision of 2026-11-10's lint over MEMORY's topic files, (KIND SUBJECT DETAIL) each:
   :superseded-unmarked  a topic R says it reverses a topic X — \"reverses\"
                         and, in the same sentence, [[x]] or x.md naming a
                         topic file — and X does not say SUPERSEDED by R: in
                         its description when the whole of X is reversed,
                         anywhere in X when only a section (§) of it is
   :reverses-unnamed     a description says \"reverses\" and its sentence
                         names no topic, no commit and no plan: the reversed
                         decision cannot be found
   :superseded-dangling  a description says SUPERSEDED by F and F is no topic
                         file
   A topic is named by its file name, its front-matter name, or its file
   name without its type prefix; - and _ alike. Details carry file names
   only, never the memory's text."
  (let* ((mem (uiop:ensure-directory-pathname memory))
         (files (topic-files mem))
         (spell (make-hash-table :test 'equal))
         (findings '()))
    (flet ((key (s) (substitute #\- #\_ (string-downcase (string-trim " " s)))))
      (dolist (f files)
        (let ((n (pathname-name f)))
          (dolist (s (list n (cdr (assoc "name" (frontmatter f) :test #'string=))
                           (let ((p (position #\_ n))) (and p (subseq n (1+ p))))))
            (when (and s (plusp (length s)))
              (setf (gethash (key s) spell) n)))))
      (labels ((refs (text)
                 (let ((out '()))
                   (cl-ppcre:do-register-groups (s) ("\\[\\[([^\\]]+)\\]\\]" text)
                     (let ((n (gethash (key s) spell))) (when n (pushnew n out :test #'string=))))
                   (cl-ppcre:do-register-groups (s) ("([A-Za-z0-9_-]+)\\.md" text)
                     (let ((n (gethash (key s) spell))) (when n (pushnew n out :test #'string=))))
                   (nreverse out)))
               (sentence (text start)
                 (let ((end (cl-ppcre:scan "\\.(\\s|$)|\\n\\s*\\n" text :start start)))
                   (subseq text start (min (length text) (or end (length text)) (+ start 300))))))
        (dolist (f files)
          (let* ((r (pathname-name f))
                 (text (uiop:read-file-string f :external-format :utf-8))
                 (desc (description f)))
            (cl-ppcre:do-matches (s e "(?i)\\breverses\\b" text)
              (let* ((sent (sentence text s))
                     (partial (find #\§ sent)))
                (dolist (x (refs sent))
                  (unless (string= x r)
                    (let* ((xpath (merge-pathnames (format nil "~a.md" x) mem))
                           (where (if partial
                                      (uiop:read-file-string xpath :external-format :utf-8)
                                      (description xpath))))
                      (unless (search (format nil "SUPERSEDED by ~a" r) where)
                        (push (list :superseded-unmarked (format nil "~a.md" x)
                                    (format nil "~a.md reverses ~:[it~;a section of it~] and it does not say SUPERSEDED by ~a.md~:[ in its description~;~]"
                                            r partial r partial))
                              findings)))))))
            (cl-ppcre:do-matches (s e "(?i)\\breverses\\b" desc)
              (let ((sent (sentence desc s)))
                (unless (or (refs sent) (cl-ppcre:scan "\\b[0-9a-f]{7,40}\\b|plan-[0-9]{4}" sent))
                  (push (list :reverses-unnamed (format nil "~a.md" r)
                              "its description reverses a decision and names no topic file, commit or plan")
                        findings))))
            (cl-ppcre:do-register-groups (to) ("SUPERSEDED by ([A-Za-z0-9_.-]+)" desc)
              (let* ((to (string-right-trim "." to))
                     (to (if (and (> (length to) 3) (string= ".md" to :start2 (- (length to) 3)))
                             (subseq to 0 (- (length to) 3))
                             to)))
                (unless (probe-file (merge-pathnames (format nil "~a.md" to) mem))
                  (push (list :superseded-dangling (format nil "~a.md" r)
                              (format nil "SUPERSEDED by ~a, which is no topic file" to))
                        findings)))))))
      (nreverse findings))))

(defun registry-text (inst root)
  "The registry listing of INST where it has one (code-document,
   spec-queries: their REGISTRY function), loaded from ROOT; else NIL."
  (let ((pkg (getf inst :package)))
    (when (and (getf inst :file) (member pkg '("CODE-DOCUMENT" "SPEC-QUERIES") :test #'equal))
      (handler-case
          (progn
            (unless (find-package pkg)
              (asdf:load-system "cl-xml-vocabularies/impl")
              (load (merge-pathnames (getf inst :file) root)))
            (with-output-to-string (s)
              (uiop:symbol-call pkg "REGISTRY" s)))
        (error (e) (format nil "registry unavailable: ~a" e))))))

(defun loaded-line (inst load-state preload)
  (let ((pkg (getf inst :package)))
    (cond ((null pkg) "not determined (no package named)")
          ((member pkg load-state :test #'string=)
           (format nil "YES: find-package ~s in a fresh image with the server's preload (~{~a~^ ~})" pkg preload))
          (t (format nil "NO: find-package ~s is NIL in a fresh image with the server's preload (~{~a~^ ~}); load it first"
                     pkg preload)))))

(defun bad-prefixes (text known)
  "The prefixes TEXT uses in call position that KNOWN does not hold."
  (remove-if (lambda (p) (member p known :test #'string=)) (prefixes-in text)))

(defun write-page (inst path load-state preload root known registries aim-root)
  (let* ((usage (format nil "~{~a~%~}" (getf inst :usage)))
         (bad (bad-prefixes usage known))
         (unit (instrument-unit inst root aim-root)))
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "# ~a~%~%" (getf inst :name))
      (format o "~@[`~a` — ~]~a~%~%" (getf inst :file) (or (getf inst :title) ""))
      (when (getf inst :use) (format o "- **Answers:** ~a~%" (getf inst :use)))
      (when (getf inst :not) (format o "- **Not for:** ~a~%" (getf inst :not)))
      (when unit
        (destructuring-bind (fn kind text) unit
          (format o "- **Unit (what one entry of its answer is), from the docstring of ~@[~(~a~):~]~(~a~):** ~a~%"
                  (getf inst :prefix) fn
                  (ecase kind
                    (:unit text)
                    (:returns (format nil "its docstring has no Unit: paragraph; its Returns paragraph says: ~a" text))
                    (:no-source (format nil "not determined: ~a is not on this host" (first (getf inst :counts))))
                    (:missing "MISSING: its docstring has no Unit: paragraph (the lint's :no-unit)")))))
      (when (getf inst :load) (format o "- **Load:** ~a~%" (getf inst :load)))
      (format o "- **Loaded when a session starts:** ~a~%" (loaded-line inst load-state preload))
      (when (getf inst :call) (format o "- **Example call:** `~a`~%" (getf inst :call)))
      (when (getf inst :surface) (format o "- **Surface:** ~a~%" (getf inst :surface)))
      (dolist (p (getf inst :packages))
        (format o "- **Package:** ~:@(~a~)~@[ (nicknames: ~{~(~a~):~^, ~})~]~%" (car p) (cdr p)))
      (when (getf inst :usage)
        (format o "~%## USAGE (the file header, verbatim)~%~%```~%~a```~%" usage))
      (let ((reg (and registries (registry-text inst root))))
        (when reg (format o "~%## Registry~%~%```~%~a```~%" reg)))
      (when bad
        (format o "~%## Lint~%~%~{- the USAGE block names `~a:`, which no package of this tree defines~%~}" bad)))))

(defun loaded-p (inst load-state)
  "INST is there when a session starts: no package to load, or its package
   in LOAD-STATE."
  (let ((pkg (getf inst :package)))
    (or (null pkg) (member pkg load-state :test #'string=))))

(defun instrument-label (inst)
  "How the L0 and the hook name INST: its prefix as a session types it
   (cg:), else its MCP surface, each with the instrument's name."
  (let ((p (getf inst :prefix)) (s (getf inst :surface)) (n (getf inst :name)))
    (cond (p (format nil "~a: (~a)" p n))
          (s (format nil "~a (~a)" s n))
          (t n))))

(defun routed (insts)
  "The instruments the index routes a question to, in the order of their
   first question in *SHAPE-TITLES*."
  (stable-sort (remove-if-not (lambda (i) (getf i :shapes)) (copy-list insts))
               #'< :key (lambda (i) (or (position (first (getf i :shapes)) *shape-titles* :key #'car)
                                        most-positive-fixnum))))

(defun json-string (s)
  "S as a JSON string literal."
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across s
          do (case c
               (#\" (write-string "\\\"" o))
               (#\\ (write-string "\\\\" o))
               (#\Newline (write-string "\\n" o))
               (#\Tab (write-string "\\t" o))
               (t (write-char c o))))
    (write-char #\" o)))

(defun rules (root)
  "((TITLE RULE) ...) for each ## section of ROOT's internal record docs/rules.md, in order:
   RULE is its **Rule:** paragraph's text, NIL when it has none (the lint's
   :no-rule). NIL when there is no internal record docs/rules.md."
  (let ((path (merge-pathnames "docs/rules.md" root)) (out '()) (title nil) (rule '()) (in nil))
    (flet ((close-section ()
             (when title (push (list title (and rule (format nil "~{~a~^ ~}" (reverse rule)))) out))))
      (when (probe-file path)
        (dolist (l (file-lines path))
          (let ((s (string-trim " " l)))
            (cond ((and (>= (length s) 3) (string= "## " s :end2 3))
                   (close-section)
                   (setf title (subseq s 3) rule '() in nil))
                  ((and title (null rule) (>= (length s) 9) (string= "**Rule:**" s :end2 9))
                   (setf in t)
                   (push (string-trim " " (subseq s 9)) rule))
                  ((and in (string= s "")) (setf in nil))
                  (in (push s rule)))))
        (close-section)))
    (nreverse out)))

(defun heading-anchor (title)
  "TITLE as a Markdown renderer's anchor: down-cased, spaces as -, other
   punctuation dropped."
  (with-output-to-string (o)
    (loop for c across (string-downcase title)
          do (cond ((or (alphanumericp c) (char= c #\-) (char= c #\_)) (write-char c o))
                   ((char= c #\Space) (write-char #\- o))))))

(defun hook-text (insts)
  "The grep hook's message, from the index: the principle, then each routed
   instrument but the editors — by its label, its question, one call and
   its load step — in the index's order."
  (with-output-to-string (s)
    (format s "Project rule (cl-xml-vocabularies): plain grep over Lisp source is a smell — every question about this code has a structural instrument (CLAUDE.md lists them; internal record docs/view/index.md routes by question).")
    (dolist (i (routed insts))
      (unless (equal (getf i :shapes) '(:edit))
        (format s " ~a: ~a Call: ~a. Load: ~a"
                (instrument-label i) (getf i :use) (getf i :call) (getf i :load))))
    (format s " If none answers, search internal record docs/view/index.md for one before grepping, and log the gap.")
    ;; internal record of 2026-11-15: the deliberate path, which this hook does not fire for
    (format s " When a plain search IS right (a log, a grammar, a sweep, a gap), take it on the record: tools/grep-why.sh KIND \"WHY\" -- grep ARGS (KIND one of no-instrument, instrument-failed, non-lisp, bulk, literal); --report shows the uses.")))

(defparameter *l0-marker* "GENERATED by tools/layered-view.lisp"
  "The L0's first line carries this; a CLAUDE.md without it is hand-written
   (the view not switched on), and the check then leaves it alone.")

(defun write-l0 (path insts load-state root)
  "The L0, CLAUDE.md: the principle and every routed instrument (label,
   question, one call, loaded at start or its load step) — decision of 2026-11-10
   item 2; one line per rule of internal record docs/rules.md — item 1; where the memory
   topics and this view's maintenance are."
  (ensure-directories-exist path)
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (format o "# cl-xml-vocabularies — the L0 (~a: never edit it; change internal record docs/rules.md or tools/layered-view-shapes.sexp, then tools/layered-view.sh regen)~%~%" *l0-marker*)
    (format o "XML/XPath/XSLT/XQuery/SPARQL/RDF engine in Common Lisp; namespaces map to packages, schemas to CLOS classes.~%~%")
    (format o "## Every question about this codebase has a structural instrument~%~%")
    (format o "Plain grep — and sed, python or Edit on Lisp source — is what you reach for before you have found it. Route by the shape of the question; when nothing below fits, SEARCH internal record docs/view/index.md (and its list of every other instrument) before concluding there is none, and log the gap only after that search fails. Each instrument's page, internal record docs/view/instruments/NAME.md, says what it answers, what it is not for, the UNIT one entry of its answer is, and its USAGE.~%~%")
    (dolist (i (routed insts))
      (format o "- **~a** — ~{~a~^ ~} `~a` — ~a~%"
              (instrument-label i)
              (mapcar (lambda (k) (cdr (assoc k *shape-titles*))) (getf i :shapes))
              (getf i :call)
              (if (loaded-p i load-state)
                  "there when a session starts"
                  (format nil "load first: ~a" (getf i :load)))))
    (format o "~%## Rules that hold every session (why, in full: internal record docs/rules.md)~%~%")
    (dolist (r (rules root))
      (format o "- **~a** — ~a~%" (first r) (or (second r) "(no Rule: line)")))
    (format o "~%## What David decided, and how he wants the work done~%~%")
    (format o "internal record docs/view/topics.md — the memory topics' index, generated where the memory is (tools/layered-view.sh topics), never committed: one line per group page, internal record docs/view/topics/GROUP.md, with its count — the disciplines first, then the designs, the project decisions, the references, and the text relocated from the old MEMORY.md. Open the ONE group page a question belongs to, then the ONE topic file it names. A topic whose description says SUPERSEDED by FILE is left out: FILE holds the decision in force.~%~%")
    (format o "## This view~%~%Generated, checked by the gate's layered-view suite; internal record docs/view/maintenance.md says how it is regenerated and how a change to what a session boots with is measured.~%~%Stop when the call has answered. Read source only for what no call answers.~%")))

(defparameter *maintenance-text*
  "# Maintaining the layered view (generated: tools/layered-view.lisp)

## What is generated, from what

- `CLAUDE.md`, the L0: the instrument lines from `tools/layered-view-shapes.sexp`, one line per rule from the **Rule:** paragraphs of `internal record docs/rules.md` (hand-written: the rules themselves, with their why).
- `internal record docs/view/index.md`, `instruments/*.md`, `hook-grep.json` (what the grep hook in `.claude/settings.json` prints), `load-state.sexp`, this page: from the tree — every `tools/*.lisp` whose header has a USAGE block, the shapes table, the counting function's docstring for each instrument's Unit line, and the instrument packages present in a fresh image started as the MCP server starts.
- `internal record docs/view/topics.md`, the topic index, and its group pages `internal record docs/view/topics/GROUP.md` (decision of 2026-11-11: one page per topic type, the disciplines first, the text relocated from MEMORY.md last; the index names each with its count): from the memory directory, where the memory is (`tools/layered-view.sh topics`; the SessionStart hook runs it when a topic file, the generator or a group page is newer than the index, or a page it names is missing). NEVER committed (`.gitignore`): nothing memory-derived enters the repository.
- The memory's `MEMORY.md` is a stub (INSTALL-MEMORY-STUB): the topic index is `topics.md`.

No page is written by hand (decision of 2026-11-10): what a page says comes from the instrument, its header, its docstrings or the shapes table.

## Commands

- `tools/layered-view.sh regen` — regenerate the committed part (about 40 s: it probes the load state in a child image) and, where the memory is, `topics.md` and its group pages.
- `tools/layered-view.sh topics [--if-stale]` — `topics.md` and its group pages only, and the memory's lint.
- `tools/layered-view.sh check` — what the gate runs.

## The gate's check (RUN-ALL label `layered-view`; decision of 2026-11-10)

Every gate. It plants faults in a scratch tree and memory first and is red on its own instrument if one is missed; regenerates the committed part and compares it byte for byte (a stale page, L0 or hook message is red); re-probes the load state where ai-interact-mcp is; lints the tree (`:no-page`, `:bad-prefix`, `:hook-disagrees`, `:no-unit`, `:no-rule`); is red when a memory-derived file is tracked. The memory part runs where the memory is (`LAYERED_VIEW_MEMORY`, else the primary checkout's `~/.claude/projects/<slug>/memory/`): in the gate its findings are ADVISORY — the gate judges a commit and the memory is not in it — and at session start the hook prints them into the session, where the memory is written.

## The memory's conventions the lint holds (decision of 2026-11-10)

- A topic is a file with front matter (name, description, metadata type); `topics.md` lists it at the next regeneration. Do not add lines to `MEMORY.md` (`:stub-grown` past 4 KB).
- A decision that reverses another topic names it in its description (reverses FILE.md, or [[slug]]); the reversed topic's description then says SUPERSEDED by NEWFILE.md, and `topics.md` omits it. A reversal of one section (§N of FILE) is marked in FILE's body. `:superseded-unmarked` flags a reversal with no matching mark, `:reverses-unnamed` a description that reverses something it names neither as a topic nor as a commit or plan, `:superseded-dangling` a mark naming no topic.
- `:topic-page-stale` flags a group page the index names that is missing or out of step with it (its count is not the index's), or a page the index does not name: `tools/layered-view.sh topics` repairs it.

## Adding or changing an instrument

A new `tools/*.lisp` with a USAGE block gets a page. To route a question to it, add an entry to `tools/layered-view-shapes.sexp` (:use :not :load :call :shapes; a new question in its second form) and, when it answers a counting question, :counts naming the function whose docstring has a paragraph beginning `Unit:` — what one entry of the answer is (forms or names, sites or functions).

## Measuring a change to what a session boots with (decision of 2026-11-10; internal record of 2026-11-10 R2, internal record of 2026-11-10)

A boot change — CLAUDE.md, MEMORY.md, the hooks, the skills listed at boot — is measured by FIRST-CALL TOKENS IN × API CALLS PER SESSION:

1. Build two arms that differ only in the boot, over the frozen inputs (`experiments/discoverability/build-arms.sh`; `build-arm-w.sh` for the generated view). The boot the two arms share must be the LIVE one — the MEMORY.md stub naming the memory directory included (decision of 2026-11-11): internal record of 2026-11-10's arm without it inflated decision of 2026-11-11's estimate (internal record of 2026-11-11).
2. Run a few sessions per arm (`experiments/discoverability/run-repeat.py` keeps `tokens_in_first` and `api_calls` per session, metrics only). The first call's tokens in is constant to within about 100 tokens per arm, so a handful of sessions fixes it.
3. The saving per session is (first-call tokens in, before − after) × the mean API calls per session (about 3.5 on internal record of 2026-11-09's cells); per day, × the sessions.
4. Run the cells (27 × 2 repeats, interleaved) only to check that the calls per session and the correctness do not move. Never compare arms on one session per cell: one session varies by 15–18k tokens (SD), up to 87k.
5. Record it in an investigation record (internal record docs/investigations/); metrics only, no transcripts; remove each arm's ~/.claude/projects directory after every session.
"
  "internal record docs/view/maintenance.md, verbatim: how the view is regenerated and
   checked, the memory conventions the lint holds, and decision of 2026-11-10's
   measurement of a boot change.")

(defun generate (&key root memory out (preload '("cl-xml-vocabularies/editor-protocols"))
                      load-state registries aim-root l0)
  "Write the view for the tree ROOT into OUT (see the file header): the
   pages, index.md, hook-grep.json, load-state.sexp and maintenance.md; with
   MEMORY, topics.md and its group pages too (where the memory is: never
   committed); with L0, a
   path, the L0 there (ROOT's CLAUDE.md, when switched on). LOAD-STATE: the
   package names present in a fresh preload image; probed (PROBE-LOAD-STATE)
   when not given. REGISTRIES: load the instruments that have a registry and
   list it on their page. AIM-ROOT: ai-interact-mcp's source, for the units
   of its instruments; ASDF's when not given."
  (let* ((root (uiop:ensure-directory-pathname root))
         (out (uiop:ensure-directory-pathname out))
         (aim-root (or aim-root (ignore-errors (asdf:system-source-directory "ai-interact-mcp"))))
         (insts (instruments root))
         (known (append (tree-prefixes root) *known-external-prefixes*))
         (load-state (sort (copy-list
                            (or load-state
                                (probe-load-state root preload (remove nil (mapcar (lambda (i) (getf i :package)) insts)))))
                           #'string<))
         (topics (and memory (write-topics memory (merge-pathnames "topics.md" out)))))
    (ensure-directories-exist (merge-pathnames "instruments/" out))
    (dolist (i insts)
      (write-page i (merge-pathnames (format nil "instruments/~a.md" (getf i :name)) out)
                  load-state preload root known registries aim-root))
    (with-open-file (o (merge-pathnames "index.md" out) :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "# Instruments by question shape (generated: tools/layered-view.lisp)~%~%")
      (format o "Stop rule: find the question below, open the ONE page it names, make the call it lists; read source only for what the call cannot answer.~%~%")
      (loop for (key . title) in *shape-titles*
            do (format o "## ~a~%~%" title)
               (dolist (i insts)
                 (when (member key (getf i :shapes))
                   (format o "- [~a](instruments/~a.md): `~a` — load: ~a — loaded when a session starts: ~:[no~;yes~]~%"
                           (getf i :name) (getf i :name) (getf i :call) (getf i :load) (loaded-p i load-state))))
               (terpri o))
      (format o "## What did David decide about X?~%~%- [topics.md](topics.md): the memory topics' index, one line per group page (topics/GROUP.md: every topic by name and summary; generated where the memory is).~%~%")
      (format o "## Every other instrument (a USAGE block, no routed question)~%~%")
      (dolist (i insts)
        (unless (getf i :shapes)
          (format o "- [~a](instruments/~a.md): ~a~%" (getf i :name) (getf i :name) (or (getf i :title) "")))))
    (with-open-file (o (merge-pathnames "hook-grep.json" out) :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "{\"hookSpecificOutput\":{\"hookEventName\":\"PreToolUse\",\"additionalContext\":~a}}~%"
              (json-string (hook-text insts))))
    (with-open-file (o (merge-pathnames "load-state.sexp" out) :direction :output :if-exists :supersede :external-format :utf-8)
      (format o ";;;; internal record docs/view/load-state.sexp — GENERATED (tools/layered-view.lisp): the instrument~%;;;; packages present in a fresh image started as the MCP server starts, preload ~{~a~^ ~}.~%;;;; The gate's layered-view suite regenerates the view WITH this list, and re-probes it~%;;;; where ai-interact-mcp is.~%~s~%"
              preload load-state))
    (with-open-file (o (merge-pathnames "maintenance.md" out) :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string *maintenance-text* o))
    (when l0 (write-l0 l0 insts load-state root))
    (format t "~&LAYERED-VIEW ~d instruments, ~d routed, ~:[no memory~;~:*~d topics~], load state ~s~%"
            (length insts) (count-if (lambda (i) (getf i :shapes)) insts) topics load-state)
    out))

(defparameter *stub-marker* "Memory — boot stub (generated: tools/layered-view.lisp"
  "The first line of the MEMORY.md INSTALL-MEMORY-STUB writes.")

(defparameter *memory-stub-limit* 4096
  "Bytes past which the MEMORY.md stub has grown: lines are being added to
   it again (the lint's :stub-grown). The stub itself is about 1.3 KB.")

(defun default-memory (root)
  "The memory directory of the checkout ROOT as Claude Code keys it: the
   PRIMARY checkout (the parent of ROOT's git common directory, so a
   worktree finds its primary's) with / and . made -, under
   ~/.claude/projects/, then memory/. LAYERED_VIEW_MEMORY overrides it. NIL
   when there is none (a gate host, a cloud container)."
  (let ((env (uiop:getenv "LAYERED_VIEW_MEMORY")))
    (if (and env (plusp (length env)))
        (probe-file (uiop:ensure-directory-pathname env))
        (let* ((common (ignore-errors
                        (string-trim '(#\Newline #\Space)
                                     (uiop:run-program (list "git" "-C" (namestring root) "rev-parse"
                                                             "--path-format=absolute" "--git-common-dir")
                                                       :output :string :error-output nil))))
               (primary (and common (plusp (length common)) (probe-file (uiop:ensure-directory-pathname common))
                             (uiop:pathname-parent-directory-pathname (truename (uiop:ensure-directory-pathname common)))))
               (slug (and primary (substitute #\- #\. (substitute #\- #\/ (string-right-trim "/" (namestring primary)))))))
          (and slug (probe-file (merge-pathnames (format nil ".claude/projects/~a/memory/" slug)
                                                 (user-homedir-pathname))))))))

(defun memory-derived-p (relative)
  "True when RELATIVE, a path under the view (internal record docs/view/), names a
   memory-derived page: topics.md or a group page under topics/. They are
   generated where the memory is and never committed, so nothing that judges
   the tree reads them (VIEW-FILES, LINT's tree kinds; internal record of 2026-12-19 S2)."
  (let ((r (namestring relative)))
    (or (string= r "topics.md") (eql 0 (search "topics/" r)))))

(defun lint (&key root memory view (settings (merge-pathnames ".claude/settings.json" (uiop:ensure-directory-pathname root)))
                  aim-root)
  "The view's findings, (KIND SUBJECT DETAIL) each (see the file header),
   printed one per line as LINT KIND SUBJECT DETAIL. Empty when clean. The
   tree's kinds always; the memory's only with MEMORY (where it is)."
  (let* ((root (uiop:ensure-directory-pathname root))
         (view (uiop:ensure-directory-pathname view))
         (aim-root (or aim-root (ignore-errors (asdf:system-source-directory "ai-interact-mcp"))))
         (insts (instruments root))
         (known (append (tree-prefixes root) *known-external-prefixes*))
         (findings '()))
    (flet ((finding (kind subject detail) (push (list kind subject detail) findings)))
      ;; :no-page
      (dolist (i insts)
        (unless (probe-file (merge-pathnames (format nil "instruments/~a.md" (getf i :name)) view))
          (finding :no-page (or (getf i :file) (getf i :name)) "an instrument with no page in the view")))
      ;; :bad-prefix, in each instrument's USAGE block and in every page
      (dolist (i insts)
        (dolist (p (bad-prefixes (format nil "~{~a~%~}" (getf i :usage)) known))
          (finding :bad-prefix (or (getf i :file) (getf i :name))
                   (format nil "its USAGE block names ~a:, which no package of the tree defines" p))))
      ;; the memory-derived pages are not the tree's: never read here (internal record of 2026-12-19
      ;; S2). DIRECTORY answers truenames (/var/... is /private/var/... on macOS)
      (dolist (page (remove-if (lambda (p) (memory-derived-p (enough-namestring p (or (probe-file view) view))))
                               (directory (merge-pathnames "**/*.md" view))))
        (dolist (p (bad-prefixes (uiop:read-file-string page :external-format :utf-8) known))
          (finding :bad-prefix (enough-namestring page view)
                   (format nil "the page names ~a:, which no package of the tree defines" p))))
      ;; :no-unit — a counting instrument whose docstring states no unit
      (dolist (i insts)
        (let ((u (instrument-unit i root aim-root)))
          (when (and u (eq (second u) :missing))
            (finding :no-unit (or (getf i :file) (getf i :name))
                     (format nil "the docstring of ~a has no Unit: paragraph" (first u))))))
      ;; :no-rule — a rule the L0 cannot carry
      (let ((rs (rules root)))
        (if (null rs)
            (finding :no-rule "docs/rules.md" "no internal record docs/rules.md, or no ## section in it")
            (dolist (r rs)
              (unless (second r)
                (finding :no-rule "docs/rules.md" (format nil "the section ~s has no **Rule:** paragraph" (first r)))))))
      ;; :hook-disagrees
      (let ((hook (and (probe-file settings) (uiop:read-file-string settings :external-format :utf-8)))
            (where (find-if (lambda (i) (member :where-used (getf i :shapes))) insts)))
        (cond ((null hook) (finding :hook-disagrees (namestring settings) "no settings file"))
              ((search "docs/view/hook-grep.json" hook))
              (t (unless (and where (or (search (getf where :name) hook)
                                        (and (getf where :surface) (search "lisp-search" hook))))
                   (finding :hook-disagrees (enough-namestring settings root)
                            (format nil "the grep hook does not name the index's where-used instrument (~a)"
                                    (and where (getf where :name)))))
                 (dolist (p (bad-prefixes hook known))
                   (finding :hook-disagrees (enough-namestring settings root)
                            (format nil "the grep hook names ~a:, which no package of the tree defines" p))))))
      (when memory
        (let* ((memory (uiop:ensure-directory-pathname memory))
               (index (topic-pages-text view))
               (pages (topic-page-findings view))
               (live (topic-index memory)))
          ;; :unreachable / :superseded-indexed — over the index and its group
          ;; pages; a topic whose group page is itself a finding is left to it
          (dolist (f (topic-files memory))
            (let ((named (search (format nil "/~a.md)" (pathname-name f)) index))
                  (superseded (superseded-p (description f)))
                  (page-stale (let ((tp (find (pathname-name f) live :key #'first :test #'string=)))
                                (and tp (find (format nil "topics/~a.md" (second tp)) pages
                                              :key #'second :test #'string=)))))
              (cond ((tombstone-p f))
                    ((and superseded named)
                     (finding :superseded-indexed (file-namestring f) "a SUPERSEDED topic the topic index still names"))
                    ((and (not superseded) (not named) (not page-stale))
                     (finding :unreachable (file-namestring f) "a memory topic the topic index does not name")))))
          ;; :topic-page-stale (decision of 2026-11-11)
          (dolist (p pages) (push p findings))
          ;; decision of 2026-11-10's reversal kinds
          (dolist (r (reversal-findings memory)) (push r findings))
          ;; :stub-grown
          (let ((stub (probe-file (merge-pathnames "MEMORY.md" memory))))
            (when (and stub (search *stub-marker* (uiop:read-file-string stub :external-format :utf-8))
                       (> (with-open-file (s stub) (file-length s)) *memory-stub-limit*))
              (finding :stub-grown "MEMORY.md"
                       (format nil "the boot stub has grown past ~d bytes: lines are being added to it again (topics.md is the index)"
                               *memory-stub-limit*)))))))
    (setf findings (nreverse findings))
    (dolist (f findings) (format t "~&LINT ~(~a~) ~a ~a~%" (first f) (second f) (third f)))
    (format t "~&LINT-TOTAL ~d~%" (length findings))
    findings))

(defun memory-stub-text (root relocated)
  "The MEMORY.md that boots with the generated view: where the topic index,
   the rules and the text it held until now are, and how a topic is added
   or reversed. ROOT: the checkout whose internal record docs/view/topics.md is the index."
  (format nil "# ~a; internal record of 2026-11-10)

The topic index is GENERATED from each topic file's front matter: ~ainternal record docs/view/topics.md (one line per group page, internal record docs/view/topics/GROUP.md, the disciplines first; tools/layered-view.sh topics regenerates them, and the SessionStart hook does when a topic file is newer). The rules every session holds are in the project's CLAUDE.md, the generated L0.

- A new topic: write the file with front matter (name, description, metadata type). Do NOT add a line here: the index lists it at its next regeneration, and this stub past ~d bytes is a lint finding (:stub-grown).
- A decision that reverses another topic: say so in its description, naming the file (reverses FILE.md); mark FILE's description SUPERSEDED by NEWFILE.md. The index omits FILE; the lint flags a reversal with no mark.
- What this file held until it became this stub: ~a (verbatim).
" *stub-marker* (namestring (uiop:ensure-directory-pathname root)) *memory-stub-limit* relocated))

(defun install-memory-stub (&key root memory (date (multiple-value-bind (s mi h d mo y) (get-decoded-time)
                                                      (declare (ignore s mi h))
                                                      (format nil "~d-~2,'0d-~2,'0d" y mo d))))
  "The switch-over's memory step: MEMORY's MEMORY.md moved VERBATIM to
   narrative/memory-relocated-DATE.md (the memory's own relocation
   convention) and replaced by MEMORY-STUB-TEXT for the checkout ROOT.
   Refuses when MEMORY.md is already the stub or the relocation file
   exists. Returns the relocation file. Run by the orchestrator, never by
   the gate."
  (let* ((memory (uiop:ensure-directory-pathname memory))
         (index (merge-pathnames "MEMORY.md" memory))
         (rel (format nil "narrative/memory-relocated-~a.md" date))
         (to (merge-pathnames rel memory))
         (old (uiop:read-file-string index :external-format :utf-8)))
    (when (search *stub-marker* old)
      (error "install-memory-stub: ~a is already the stub" index))
    (when (probe-file to)
      (error "install-memory-stub: ~a exists; pass another :date" to))
    (ensure-directories-exist to)
    (with-open-file (o to :direction :output :external-format :utf-8)
      (write-string old o))
    (with-open-file (o index :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (memory-stub-text root rel) o))
    to))

(defun view-files (dir)
  "Every file under DIR as its path relative to DIR, sorted; the
   memory-derived pages, topics.md and topics/*, left out."
  ;; DIRECTORY answers truenames: /var/... is /private/var/... on macOS
  (let ((dir (truename (uiop:ensure-directory-pathname dir))))
    (sort (remove-if #'memory-derived-p
                     (mapcar (lambda (p) (enough-namestring p dir))
                             (remove-if #'uiop:directory-pathname-p (directory (merge-pathnames "**/*.*" dir)))))
          #'string<)))

(defun stale-findings (committed fresh &key skip l0)
  "(:stale FILE DETAIL) for each difference between the COMMITTED view
   directory and a FRESH regeneration: generated but not committed,
   committed but no longer generated, or not byte-identical. SKIP: relative
   paths left uncompared. L0: (COMMITTED-PATH FRESH-PATH), the L0 compared
   too."
  (let* ((committed (uiop:ensure-directory-pathname committed))
         (fresh (uiop:ensure-directory-pathname fresh))
         (have (view-files committed))
         (want (view-files fresh))
         (out '()))
    (flet ((text (p) (uiop:read-file-string p :external-format :utf-8)))
      (dolist (f (union have want :test #'string=))
        (unless (member f skip :test #'string=)
          (cond ((not (member f have :test #'string=))
                 (push (list :stale f "generated, not committed: tools/layered-view.sh regen") out))
                ((not (member f want :test #'string=))
                 (push (list :stale f "committed, no longer generated: remove it") out))
                ((string/= (text (merge-pathnames f committed)) (text (merge-pathnames f fresh)))
                 (push (list :stale f "differs from a regeneration: tools/layered-view.sh regen") out)))))
      (when l0
        (destructuring-bind (have-l0 want-l0) l0
          (unless (and (probe-file have-l0) (string= (text have-l0) (text want-l0)))
            (push (list :stale "CLAUDE.md" "differs from the generated L0: change internal record docs/rules.md or the shapes, then regen")
                  out)))))
    (sort out #'string< :key #'second)))

(defun tracked-memory-findings (root)
  "(:memory-tracked FILE DETAIL) for each file git tracks under ROOT's
   internal record docs/view/ that is memory-derived: topics.md, a group page under
   internal record docs/view/topics/, or a file naming a memory directory by its absolute
   path (/Users/NAME/.claude/projects/...)."
  (let ((files (ignore-errors
                (uiop:split-string (uiop:run-program (list "git" "-C" (namestring root) "ls-files" "docs/view")
                                                     :output :string :error-output nil)
                                   :separator '(#\Newline))))
        (out '()))
    (dolist (f files (nreverse out))
      (when (plusp (length f))
        (let ((path (merge-pathnames f root)))
          (when (or (string= (file-namestring f) "topics.md")
                    (eql 0 (search "docs/view/topics/" f))
                    (and (probe-file path)
                         (cl-ppcre:scan "/(Users|home)/[^/\\s]+/\\.claude/projects/"
                                        (uiop:read-file-string path :external-format :utf-8))))
            (push (list :memory-tracked f "memory-derived and tracked: nothing memory-derived is committed (git rm --cached it)")
                  out)))))))

(defun copy-file* (from to &optional (edit #'identity))
  (ensure-directories-exist to)
  (with-open-file (o to :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string (funcall edit (uiop:read-file-string from :external-format :utf-8)) o)))

(defun write-settings (path hook)
  "A .claude/settings.json whose Grep|Bash PreToolUse hook says HOOK."
  (ensure-directories-exist path)
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (format o "{\"hooks\": {\"PreToolUse\": [{\"matcher\": \"Grep|Bash\", \"hooks\": [{\"type\": \"command\", \"command\": ~s}]}]}}~%"
            (format nil "printf %s '{\"hookSpecificOutput\":{\"hookEventName\":\"PreToolUse\",\"additionalContext\":\"~a\"}}'" hook))))

(defun write-switched-settings (path)
  "A .claude/settings.json whose Grep|Bash PreToolUse hook prints
   internal record docs/view/hook-grep.json, as the switched-on tree's does."
  (ensure-directories-exist path)
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (format o "{\"hooks\": {\"PreToolUse\": [{\"matcher\": \"Grep|Bash\", \"hooks\": [{\"type\": \"command\", \"command\": ~s}]}]}}~%"
            "cat \"$CLAUDE_PROJECT_DIR/internal record docs/view/hook-grep.json\"")))

(defun self-test (&key real-root scratch aim-root)
  "The lint and the stale comparison prove themselves on a scratch tree (the
   routed instruments' files and internal record docs/rules.md from REAL-ROOT, type-graph's
   tg: corrected, a switched-on settings file) and a SYNTHETIC memory (three
   topics, so the gate needs no real one): the clean pair must give nothing,
   each planted fault exactly its own kind, and a marked reversal nothing,
   its reversed topic out of the index. Returns (values PASS FAIL); one
   SELF-TEST line per cell."
  (let* ((real (uiop:ensure-directory-pathname real-root))
         (scratch (uiop:ensure-directory-pathname scratch))
         (tree (merge-pathnames "tree/" scratch))
         (mem (merge-pathnames "memory/" scratch))
         (view (merge-pathnames "docs/view/" tree))
         (fresh (merge-pathnames "fresh/" scratch))
         (claude (merge-pathnames "CLAUDE.md" tree))
         (settings (merge-pathnames ".claude/settings.json" tree))
         (state '("AI-INTERACT-MCP" "AI-INTERACT-MCP/CL-MCP/UTILS/CLGREP"))
         (pass 0) (fail 0) (seen '()))
    (labels ((spit (path text)
               (ensure-directories-exist path)
               (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
                 (write-string text o)))
             (topic (name desc &optional (body ""))
               (spit (merge-pathnames (format nil "~a.md" name) mem)
                     (format nil "---~%name: ~a~%description: ~a~%metadata:~%  type: ~a~%---~%~%~a~%"
                             name desc (subseq name 0 (position #\_ name)) body)))
             (edit (path from to)
               ;; read first: the file is written back in place
               (let ((text (uiop:read-file-string path :external-format :utf-8)))
                 (unless (search from text)
                   (error "self-test: ~s is not in ~a" from path))
                 (spit path (cl-ppcre:regex-replace (cl-ppcre:quote-meta-chars from) text to))))
             (regen (&key (memory mem) (out view) (l0 claude))
               (let ((*standard-output* (make-broadcast-stream)))
                 (generate :root tree :memory memory :out out :load-state state :l0 l0 :aim-root aim-root)))
             (fresh-tree (&optional (before-generate (lambda ())))
               (uiop:delete-directory-tree scratch :validate t :if-does-not-exist :ignore)
               (dolist (f '("tools/code-graph.lisp" "tools/source-map.lisp" "tools/code-document.lisp"
                            "tools/spec-queries.lisp" "tools/sbcl-dependence.lisp" "tools/decision-trace.lisp" "src/code-dom/package.lisp" "src/code-dom/edit.lisp"
                            "docs/rules.md"))
                 (copy-file* (merge-pathnames f real) (merge-pathnames f tree)))
               (copy-file* (merge-pathnames "tools/type-graph.lisp" real) (merge-pathnames "tools/type-graph.lisp" tree)
                           (lambda (s) (cl-ppcre:regex-replace-all "\\(tg:" s "(tgraph:")))
               (topic "feedback_alpha" "a discipline, every turn")
               (topic "project_beta" "David decided B")
               (topic "reference_gamma" "where C lives")
               (write-switched-settings settings)
               (funcall before-generate)
               (regen))
             (kinds (findings) (setf seen findings) (remove-duplicates (mapcar #'first findings)))
             (lint-kinds ()
               (kinds (let ((*standard-output* (make-broadcast-stream)))
                        (lint :root tree :memory mem :view view :aim-root aim-root))))
             (stale-kinds ()
               (regen :memory nil :out fresh :l0 (merge-pathnames "fresh-CLAUDE.md" scratch))
               (kinds (stale-findings view fresh :l0 (list claude (merge-pathnames "fresh-CLAUDE.md" scratch)))))
             (cell (name expect got)
               (let ((ok (equal got expect)))
                 (if ok (incf pass) (incf fail))
                 (format t "~&SELF-TEST ~:[FAIL~;pass~] ~a: expected ~s, got ~s~%" ok name expect got)
                 (unless ok
                   (dolist (f seen) (format t "~&SELF-TEST   finding ~{~a~^ ~}~%" f))))))
      (fresh-tree)
      (cell "clean: the lint" '() (lint-kinds))
      (cell "clean: a regeneration equals the view" '() (stale-kinds))
      (fresh-tree)
      (delete-file (merge-pathnames "instruments/source-map.md" view))
      (cell "a page deleted" '(:no-page) (lint-kinds))
      (fresh-tree)
      (with-open-file (o (merge-pathnames "instruments/clgrep.md" view) :direction :output :if-exists :append)
        (format o "~%Describe a symbol: (ai:describe-symbol 'foo)~%"))
      (cell "a page names ai:" '(:bad-prefix) (lint-kinds))
      ;; internal record of 2026-12-19 S2: the memory-derived pages are the memory's, not the
      ;; tree's — a land worktree has the host's (cloned, or regenerated)
      (fresh-tree)
      (dolist (page '("topics.md" "topics/project.md"))
        (with-open-file (o (merge-pathnames page view) :direction :output :if-exists :append :external-format :utf-8)
          (format o "~%A planted line: (zzq:frob 1)~%")))
      (cell "a memory-derived page names zzq: (not the tree's, not read)" '() (lint-kinds))
      (fresh-tree (lambda () (copy-file* (merge-pathnames "tools/type-graph.lisp" real)
                                         (merge-pathnames "tools/type-graph.lisp" tree)
                                         (lambda (s) (cl-ppcre:regex-replace "\\(tgraph:" s "(tg:")))))
      (cell "a USAGE block names tg:" '(:bad-prefix) (lint-kinds))
      (fresh-tree)
      (write-settings settings "Project rule: plain grep is a smell; prefer (cg:callers \\\"FN\\\") and tgraph: for dispatch.")
      (cell "a hook neither printing the view's message nor naming the where-used instrument" '(:hook-disagrees) (lint-kinds))
      (fresh-tree (lambda () (edit (merge-pathnames "tools/code-graph.lisp" tree) "   Unit: one entry per calling" "   One entry per calling")))
      (cell "a counting instrument's docstring loses its Unit: paragraph" '(:no-unit) (lint-kinds))
      (fresh-tree (lambda () (edit (merge-pathnames "docs/rules.md" tree) "**Rule:** any code that creates wml" "Any code that creates wml")))
      (cell "a rules section without its Rule: line" '(:no-rule) (lint-kinds))
      (fresh-tree)
      (topic "project_planted" "a topic written after the index")
      (cell "a topic the index does not name" '(:unreachable) (lint-kinds))
      (fresh-tree (lambda () (topic "project_delta" "David decided D")))
      (topic "project_beta" "SUPERSEDED by project_delta.md — David decided B")
      (cell "a SUPERSEDED topic the index still names" '(:superseded-indexed) (lint-kinds))
      (fresh-tree (lambda () (topic "project_delta" "David decided D; reverses project_beta.md")))
      (cell "a reversal with no SUPERSEDED mark" '(:superseded-unmarked) (lint-kinds))
      (fresh-tree (lambda ()
                    (topic "project_delta" "David decided D; reverses [[beta]]")
                    (topic "project_beta" "SUPERSEDED by project_delta.md — David decided B")))
      (cell "a marked reversal: clean, and the reversed topic out of the index"
            '(() nil)
            (list (lint-kinds) (and (search "project_beta.md)" (topic-pages-text view)) t)))
      (fresh-tree (lambda () (topic "project_delta" "David decided D; reverses the decision before it")))
      (cell "a description that reverses and names nothing" '(:reverses-unnamed) (lint-kinds))
      (fresh-tree (lambda ()
                    (spit (merge-pathnames "MEMORY.md" mem)
                          (with-output-to-string (o)
                            (write-string (memory-stub-text tree "narrative/x.md") o)
                            (loop repeat 200 do (write-line "- a pointer line added again" o))))))
      (cell "the MEMORY.md stub grown again" '(:stub-grown) (lint-kinds))
      (fresh-tree)
      (delete-file (merge-pathnames "topics/project.md" view))
      (cell "a group page missing" '(:topic-page-stale) (lint-kinds))
      (fresh-tree (lambda () (topic "project_delta" "David decided D")))
      ;; the project page of a regeneration that still had project_delta
      (let* ((page (merge-pathnames "topics/project.md" view))
             (old (uiop:read-file-string page :external-format :utf-8)))
        (delete-file (merge-pathnames "project_delta.md" mem))
        (regen)
        (spit page old))
      (cell "a group page out of step with the index" '(:topic-page-stale) (lint-kinds))
      (fresh-tree)
      (edit (merge-pathnames "instruments/code-graph.md" view) "- **Answers:**" "- **Answers (edited by hand):**")
      (cell "a stale instrument page" '(:stale) (stale-kinds))
      (fresh-tree)
      (edit claude "## Rules that hold every session" "## Rules")
      (cell "a stale L0" '(:stale) (stale-kinds))
      (fresh-tree)
      (edit (merge-pathnames "hook-grep.json" view) "plain grep over Lisp source is a smell" "grep is fine")
      (cell "a stale hook message" '(:stale) (stale-kinds))
      (fresh-tree)
      (let ((git (list "git" "-C" (namestring tree))))
        (uiop:run-program (append git '("init" "-q")) :ignore-error-status t)
        (uiop:run-program (append git '("add" "-f" "docs/view/topics.md")) :ignore-error-status t)
        (cell "a memory-derived file tracked" '(:memory-tracked) (kinds (tracked-memory-findings tree))))
      (fresh-tree)
      (let ((git (list "git" "-C" (namestring tree))))
        (uiop:run-program (append git '("init" "-q")) :ignore-error-status t)
        (uiop:run-program (append git '("add" "-f" "docs/view/topics/feedback.md")) :ignore-error-status t)
        (cell "a group page tracked" '(:memory-tracked) (kinds (tracked-memory-findings tree))))
      (uiop:delete-directory-tree scratch :validate t :if-does-not-exist :ignore))
    (format t "~&SELF-TEST pass ~d fail ~d~%" pass fail)
    (values pass fail)))

(defun check (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                   (memory nil memory-p)
                   (aim-root (ignore-errors (asdf:system-source-directory "ai-interact-mcp")))
                   (probe t))
  "The gate's layered-view suite (decision of 2026-11-10; RUN-ALL label
   \"layered-view\"). (values PASS FAIL SKIP).
   0. SELF-TEST: every planted fault reds with its own kind.
   1. The committed view against a regeneration made with the committed
      load state: every file byte-identical, and CLAUDE.md the L0 once it
      carries *L0-MARKER* (a hand-written CLAUDE.md is a skip: not switched
      on). Then the load state re-probed (PROBE: where ai-interact-mcp is).
   2. The tree's lint: :no-page :bad-prefix :no-unit :no-rule
      :hook-disagrees.
   3. Nothing memory-derived tracked under internal record docs/view/.
   4. The memory, where it is (MEMORY, else DEFAULT-MEMORY): its lint is
      printed as advisories and counted as ONE skip — the gate judges a
      commit, and the memory is not in it; at session start the SessionStart
      hook prints the same findings where the memory is written."
  (let* ((root (uiop:ensure-directory-pathname root))
         (memory (if memory-p memory (default-memory root)))
         (view (merge-pathnames "docs/view/" root))
         (scratch (uiop:ensure-directory-pathname
                   (format nil "~alayered-view-check-~d-~d/" (namestring (uiop:temporary-directory))
                           (get-universal-time) (random 1000000 (make-random-state t)))))
         (fresh (merge-pathnames "view/" scratch))
         (insts (instruments root))
         (pass 0) (fail 0) (skip 0))
    (labels ((ok (fmt &rest args) (incf pass) (format t "~&LAYERED-VIEW pass ~?~%" fmt args))
             (bad (fmt &rest args) (incf fail) (format t "~&LAYERED-VIEW FAIL ~?~%" fmt args))
             (skipped (fmt &rest args) (incf skip) (format t "~&LAYERED-VIEW skip ~?~%" fmt args))
             (judge (what findings)
               (if findings
                   (dolist (f findings) (bad "~a: ~(~a~) ~a ~a" what (first f) (second f) (third f)))
                   (ok "~a" what))))
      (unwind-protect
           (progn
             (multiple-value-bind (p f) (self-test :real-root root :scratch (merge-pathnames "self/" scratch) :aim-root aim-root)
               (if (zerop f)
                   (ok "self-test: ~d cells, every planted fault red with its own kind" p)
                   (bad "self-test: ~d of ~d cells wrong" f (+ p f))))
             (let* ((ls-file (merge-pathnames "load-state.sexp" view))
                    (load-state (and (probe-file ls-file) (with-open-file (s ls-file) (read s))))
                    (external (unless aim-root
                                (loop for i in insts
                                      when (eql 0 (search "aim:" (or (first (getf i :counts)) "")))
                                        collect (format nil "instruments/~a.md" (getf i :name)))))
                    (claude (merge-pathnames "CLAUDE.md" root))
                    (switched (and (probe-file claude)
                                   (search *l0-marker* (with-open-file (s claude) (or (read-line s nil) ""))))))
               (unless (probe-file ls-file)
                 (bad "internal record docs/view/load-state.sexp is missing: tools/layered-view.sh regen"))
               (let ((*standard-output* (make-broadcast-stream)))
                 (generate :root root :out fresh :load-state load-state :registries t :aim-root aim-root
                           :l0 (merge-pathnames "CLAUDE.md" scratch)))
               (when external
                 (skipped "~{~a~^, ~} not compared: ai-interact-mcp's source, which their unit lines quote, is not on this host" external))
               (judge (format nil "the committed view equals a regeneration (~d files~:[~;, and CLAUDE.md, the L0~])"
                              (length (view-files fresh)) switched)
                      (stale-findings view fresh :skip external
                                                 :l0 (and switched (list claude (merge-pathnames "CLAUDE.md" scratch)))))
               (unless switched
                 (skipped "CLAUDE.md is hand-written (no ~s): the view is not switched on, so it is not compared" *l0-marker*))
               (if (and probe aim-root)
                   (handler-case
                       (let ((now (sort (copy-list (probe-load-state root '("cl-xml-vocabularies/editor-protocols")
                                                                     (remove nil (mapcar (lambda (i) (getf i :package)) insts))))
                                        #'string<)))
                         (if (equal now load-state)
                             (ok "the load state re-probed in a fresh server image: ~s" now)
                             (bad "the load state re-probed is ~s, the committed one ~s: tools/layered-view.sh regen" now load-state)))
                     (error (e) (bad "the load state could not be re-probed: ~a" e)))
                   (skipped "the load state is not re-probed: no ai-interact-mcp on this host")))
             (judge "the tree lints clean (no-page, bad-prefix, no-unit, no-rule, hook-disagrees)"
                    (let ((*standard-output* (make-broadcast-stream)))
                      (lint :root root :view view :aim-root aim-root)))
             (judge "nothing memory-derived is tracked under internal record docs/view/" (tracked-memory-findings root))
             (if memory
                 (let ((found (let ((*standard-output* (make-broadcast-stream)))
                                (write-topics memory (merge-pathnames "topics.md" fresh))
                                (lint :root root :memory memory :view fresh :aim-root aim-root))))
                   (setf found (remove-if-not (lambda (f) (member (first f) '(:unreachable :superseded-indexed :superseded-unmarked
                                                                              :reverses-unnamed :superseded-dangling :stub-grown
                                                                              :topic-page-stale)))
                                              found))
                   (dolist (f found) (format t "~&LAYERED-VIEW advisory ~(~a~) ~a ~a~%" (first f) (second f) (third f)))
                   (skipped "the memory linted: ~d advisor~:@p, not judged — the gate judges a commit, and the memory is not in it"
                            (length found)))
                 (skipped "no memory directory on this host: its part is checked where the memory is (tools/layered-view.sh topics)")))
        (uiop:delete-directory-tree scratch :validate t :if-does-not-exist :ignore)))
    (format t "~&LAYERED-VIEW TOTAL pass ~d fail ~d skip ~d~%" pass fail skip)
    (values pass fail skip)))
