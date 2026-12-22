;;;; test/reltable/tests.lisp — data/reltable.xml (tools/reltable.lisp), checked
;;;; against INDEPENDENT oracles, not against itself:
;;;;
;;;;   LIVE     the tracked linkbase is the one the tree builds (the drift
;;;;            guard); each system's components equal ASDF's own
;;;;            component pathnames (the lexical scan never READs, ASDF
;;;;            does); the grammar (reltable.rnc); XLink's constraints
;;;;            (cl-xml-vocabularies/xlink); every definition pointer
;;;;            resolves through rev-uri; the DITA projection;
;;;;   INDEX    a throwaway repository: the hook's reader sees what is
;;;;            STAGED, not the working tree; the known-bad cells — a file
;;;;            named but not staged, a package defined twice — are found.

;; HARNESS-OS (internal record of 2026-12-15): rm -rf of a scratch repository, read-only git
;; objects too, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:reltable-tests
  (:use #:cl)
  (:local-nicknames (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:xl #:cl-xml-vocabularies/xlink))
  (:export #:run))

(in-package #:reltable-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defvar *skip* 0
  "Cells not judged because a spec copy is absent (internal record of 2026-12-01).")

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[x~;+~]  ~a~@[ — ~a~]~%" ok label (unless ok detail)))

(defun skip (label reason)
  "LABEL counted as a skip, REASON (the absent copy) named — never a pass
   (internal record of 2026-12-01)."
  (incf *skip*)
  (format t "~&  -  ~a — skip: ~a~%" label reason))

(defun root () (namestring (asdf:system-source-directory :cl-xml-vocabularies)))

(defun document-element (doc)
  (find :element (dom:child-nodes doc) :key #'dom:node-type))

(defun asdf-components (name root)
  "((KIND PATH) …) of system NAME by ASDF's own reckoning, in order."
  (let ((sys (asdf:find-system name nil)) (out '()))
    (labels ((walk (c)
               (if (typep c 'asdf:parent-component)
                   (mapc #'walk (asdf:component-children c))
                   (when (typep c '(or asdf:cl-source-file asdf:static-file))
                     (push (list (if (typep c 'asdf:static-file) :static-file :file)
                                 (enough-namestring (asdf:component-pathname c) root))
                           out)))))
      (when sys (walk sys)))
    (values (nreverse out) sys)))

(defun xpath (expr doc)
  "EXPR over DOC; `@xlink:' is written for @Q{…xlink}, which no static
   context here binds. An error is the check's answer, not the suite's end."
  (handler-case
      (cl-xml-vocabularies/eval:evaluate-xpath
       (with-output-to-string (o)
         (loop with i = 0 while (< i (length expr))
               do (if (and (<= (+ i 6) (length expr)) (string= "xlink:" expr :start2 i :end2 (+ i 6)))
                      (progn (write-string "Q{http://www.w3.org/1999/xlink}" o) (incf i 6))
                      (progn (write-char (char expr i) o) (incf i)))))
       :environment (cl-xml-vocabularies/eval:make-environment :context-item doc))
    (error (e) (list :error (princ-to-string e)))))

(defun live-checks ()
  (format t "~&--- the tracked linkbase ---~%")
  (let* ((root (root))
         (table (reltable:build root (reltable:worktree-reader root)))
         (text (reltable::render table))
         (doc (dom:parse-xml text))
         (systems (reltable::table-systems table))
         (packages (reltable::table-packages table)))
    (multiple-value-bind (current findings) (reltable:check-current root)
      (check "data/reltable.xml is the one this tree builds (rebuild it: the pre-commit hook)" current)
      (check "no findings on the tree" (null findings) (format nil "~{~a~^; ~}" findings)))
    (let ((compared 0) (bad '()))
      (dolist (s systems)
        (multiple-value-bind (comps sys) (asdf-components (getf s :name) root)
          (when sys
            (incf compared)
            (unless (equal comps (getf s :components)) (push (getf s :name) bad)))))
      (check "every system's components, in order, are ASDF's own"
             (and (null bad) (= compared (length systems)) (> compared 60))
             (format nil "~d compared of ~d; mismatched ~{~a~^ ~}" compared (length systems) bad)))
    (let ((grammar (rng::compile-compact
                    (uiop:read-file-string (merge-pathnames "tools/reltable/reltable.rnc" root)))))
      (check "valid against tools/reltable/reltable.rnc" (rng:validate grammar (document-element doc))))
    (let ((violations (xl:xlink-violations-in-tree (document-element doc))))
      (check "no XLink 1.1 constraint violated (cl-xml-vocabularies/xlink)" (null violations)
             (format nil "~d, first: ~a" (length violations)
                     (and violations (xl:xlink-violation-message (first violations))))))
    (let ((bad (let ((v (xpath "//@xlink:href[matches(., '[\\s\"|^<>\\\\{}`]')] ! string(.)" doc)))
                 (if (listp v) v (list v)))))
      (check "every href is an IRI reference: no space, quote, | ^ < > \\ { } ` unescaped" (null bad)
             (format nil "~d, first ~a" (length bad) (first bad))))
    (check "one extended link per system, per system with a load order, per package, and per capability"
           (eql (xpath "count(/*/*[@xlink:type = 'extended'])" doc)
                (+ (length systems) (count-if (lambda (s) (getf s :load-order)) systems) (length packages)
                   (length (reltable::table-capabilities table)))))
    (let ((unresolved
            (loop for href in (append (mapcar (lambda (s) (getf s :pointer)) systems)
                                      (loop for p in packages append (getf p :definitions)))
                  unless (ignore-errors (stringp (rev-uri:resolve (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" href))))
                    collect href)))
      (check "every definition pointer resolves through rev-uri" (null unresolved)
             (format nil "~d, first ~a" (length unresolved) (first unresolved))))
    ;; a file's related links, read from the linkbase, against ASDF
    (dolist (f '("src/fn/datetime.lisp" "tools/rev-uri.lisp" "src/xsd/xml.xsd"))
      (let ((from-table (sort (mapcar #'princ-to-string
                                      (let ((v (xpath (format nil "/*/*:system[*[@xlink:href = '~a']]/@name ! string(.)" f) doc)))
                                        (if (listp v) v (list v))))
                              #'string<))
            (from-asdf (sort (loop for s in systems
                                   when (find f (asdf-components (getf s :name) root) :key #'second :test #'string=)
                                     collect (getf s :name))
                             #'string<)))
        (check (format nil "~a: the systems naming it, by XPath over the table, are ASDF's" f)
               (and from-asdf (equal from-table from-asdf)) (format nil "table ~s asdf ~s" from-table from-asdf))))
    (check "src/fn/datetime.lisp is read in the package src/fn/package.lisp defines"
           (equal (xpath "string(/*/*:package[*:reader/@xlink:href = 'src/fn/datetime.lisp']/*:definition/@xlink:href)" doc)
                  "src/fn/package.lisp#package(cl-xml-vocabularies/fn)"))
    ;; the DITA projection
    (let* ((transform (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT"))
           (dita (and transform
                      (handler-case (funcall transform (uiop:read-file-string (merge-pathnames "tools/reltable-to-dita.xsl" root)) text)
                        (error (e) (format nil "ERROR ~a" e)))))
           (rows (and dita (not (eql 0 (search "ERROR" dita)))
                      (xpath "count(//relrow)" (dom:parse-xml (subseq dita (search "<map" dita))))))
           (want (+ (length systems) (count-if (lambda (p) (and (getf p :definitions) (getf p :readers))) packages))))
      (check "the DITA projection: a map, one relrow per system and per defined-and-read package"
             (eql rows want) (format nil "rows ~s want ~d ~@[~a~]" rows want (and dita (subseq dita 0 (min 200 (length dita)))))))))

;;; ---------------------------------------------------------------------------
;;; The hook's reader, on a throwaway repository

(defun sh-git (dir &rest args)
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring dir) "-c" "user.name=reltable test" "-c" "user.email=test@example.invalid" args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (unless (zerop code) (error "git ~{~a~^ ~} failed" args))
    out))

(defun put (dir path text)
  (let ((f (merge-pathnames path dir)))
    (ensure-directories-exist f)
    (with-open-file (o f :direction :output :if-exists :supersede) (write-string text o))))

(defun index-checks ()
  (format t "~&--- the hook's reader: the INDEX, not the working tree ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "reltable-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (flet ((asd (&rest files)
                  (format nil "(asdf:defsystem #:demo~%  :components ((:module \"src\" :components (~{(:file ~s)~^ ~}))~%               (:static-file \"notes.txt\")))~%" files))
                (build (reader) (reltable:build (namestring dir) (funcall reader (namestring dir)) :asd "demo.asd")))
           (sh-git dir "init" "-q")
           (put dir "demo.asd" (asd "a" "b"))
           (put dir "src/a.lisp" (format nil "(defpackage #:demo (:use #:cl))~%(in-package #:demo)~%"))
           (put dir "src/b.lisp" (format nil "(in-package #:demo)~%(defun f () 1)~%"))
           (put dir "notes.txt" "notes")
           (sh-git dir "add" "-A") (sh-git dir "commit" "-q" "-m" "c1")
           (check "a clean repository: no findings, from the index"
                  (null (reltable:findings (build #'reltable:index-reader))))
           ;; the asd names c, which exists but is NOT staged
           (put dir "demo.asd" (asd "a" "b" "c"))
           (put dir "src/c.lisp" (format nil "(in-package #:demo)~%"))
           (sh-git dir "add" "demo.asd")
           (let ((ix (build #'reltable:index-reader)) (wt (build #'reltable:worktree-reader)))
             (check "a file the .asd names but the index lacks: a finding, from the INDEX"
                    (some (lambda (f) (search "src/c.lisp" f)) (reltable:findings ix)) (format nil "~s" (reltable:findings ix)))
             (check "… and its locator says state=\"missing\""
                    (search "xlink:href=\"src/c.lisp\" xlink:label=\"component\" xlink:role=\"urn:cl-xml-vocabularies:reltable:source-file\" state=\"missing\""
                            (reltable::render ix)))
             (check "… while the working tree, which holds it, has none"
                    (null (reltable:findings wt))))
           ;; b changes package in the working tree, unstaged
           (put dir "src/b.lisp" (format nil "(in-package #:other)~%(defun f () 1)~%"))
           (flet ((readers (table name)
                    (getf (find name (reltable::table-packages table) :key (lambda (p) (getf p :name)) :test #'string=) :readers)))
             (check "the index reader reads STAGED text: b is still read in demo"
                    (member "src/b.lisp" (readers (build #'reltable:index-reader) "demo") :test #'string=))
             (check "the worktree reader reads the working tree: b is read in other"
                    (member "src/b.lisp" (readers (build #'reltable:worktree-reader) "other") :test #'string=)))
           ;; a package defined twice
           (put dir "src/c.lisp" (format nil "(defpackage #:demo (:use #:cl))~%"))
           (sh-git dir "add" "src/c.lisp")
           (check "a package defined twice: a finding naming both definitions"
                  (some (lambda (f) (and (search "defined 2 times" f) (search "src/a.lisp" f) (search "src/c.lisp" f)))
                        (reltable:findings (build #'reltable:index-reader))))
           ;; writing is idempotent: the second write changes nothing
           (let ((reltable:*output-path* "data/reltable.xml"))
             (let ((first (reltable:write-reltable (namestring dir) :reader (reltable:index-reader (namestring dir)) :asd "demo.asd"))
                   (second (reltable:write-reltable (namestring dir) :reader (reltable:index-reader (namestring dir)) :asd "demo.asd")))
               (check "write-reltable writes once, then finds nothing to change (deterministic bytes)"
                      (and first (not second))))))
      (harness-os:delete-tree dir))))

(defun scope-checks ()
  "rev-uri reads a file's prefixes in the SCOPE the table gives it. Two
   systems each define package p, and p's n: names alpha in one and beta in
   the other; git grep lists a/pkg.lisp before b/pkg.lisp, so a whole-commit
   index lets b's definition win for every file. c depends on a. c1 has no
   table; c2 adds it, nothing else changing."
  (format t "~&--- rev-uri scoped by the table ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "reltable-scope-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (sh-git dir "init" "-q")
           (put dir "demo.asd"
                (format nil "(asdf:defsystem #:a :components ((:module \"a\" :components ((:file \"pkg\") (:file \"code\")))))~%(asdf:defsystem #:b :components ((:module \"b\" :components ((:file \"pkg\") (:file \"code\")))))~%(asdf:defsystem #:c :depends-on (#:a) :components ((:module \"c\" :components ((:file \"code\")))))~%(asdf:defsystem #:d :depends-on ((:require #:a)) :components ((:module \"d\" :components ((:file \"code\")))))~%(asdf:defsystem #:alone :components ((:file \"alone\")))~%"))
           (put dir "a/pkg.lisp" (format nil "(defpackage #:p (:use #:cl) (:local-nicknames (#:n #:alpha)))~%"))
           (put dir "b/pkg.lisp" (format nil "(defpackage #:p (:use #:cl) (:local-nicknames (#:n #:beta)))~%"))
           (put dir "a/code.lisp" (format nil "(in-package #:p)~%(defun n:|x| () :a)~%"))
           (put dir "b/code.lisp" (format nil "(in-package #:p)~%(defun n:|y| () :b)~%"))
           (put dir "c/code.lisp" (format nil "(in-package #:p)~%(defun n:|z| () :c)~%"))
           (put dir "d/code.lisp" (format nil "(in-package #:p)~%(defun n:|v| () :d)~%"))
           (put dir "alone.lisp" (format nil "(in-package #:p)~%(defun n:|w| () :alone)~%"))
           (sh-git dir "add" "-A")
           (sh-git dir "commit" "-q" "-m" "c1: no table")
           (let ((c1 (string-trim '(#\Newline) (sh-git dir "rev-parse" "HEAD"))))
             (reltable:write-reltable (namestring dir) :reader (reltable:worktree-reader (namestring dir)) :asd "demo.asd")
             (sh-git dir "add" "data/reltable.xml")
             (sh-git dir "commit" "-q" "-m" "c2: the table")
             (let ((c2 (string-trim '(#\Newline) (sh-git dir "rev-parse" "HEAD")))
                   (rev-uri:*extra-repositories* (list (cons "scope" (namestring dir)))))
               (flet ((finds (commit path pointer)
                        (handler-case (stringp (rev-uri:resolve (format nil "rev:scope@~a/~a#~a" (subseq commit 0 7) path pointer)))
                          (rev-uri:rev-error () nil))))
                 (check "without a table (c1), the whole-commit index lets b's p win: alpha::|x| in a/ is not found"
                        (not (finds c1 "a/code.lisp" "function(alpha::|x|)")))
                 (check "with the table (c2), a/code.lisp reads n: in system a's scope: alpha::|x|"
                        (finds c2 "a/code.lisp" "function(alpha::|x|)"))
                 (check "… and b/code.lisp in system b's: beta::|y|, not alpha"
                        (and (finds c2 "b/code.lisp" "function(beta::|y|)")
                             (not (finds c2 "b/code.lisp" "function(alpha::|y|)"))))
                 (check "a DEPENDENCY's packages are in scope: c depends on a, so c/code.lisp reads alpha::|z|"
                        (finds c2 "c/code.lisp" "function(alpha::|z|)"))
                 (check "a dependency written (:require #:a) is the same edge (the trunk rule): d/code.lisp reads alpha::|v|"
                        (finds c2 "d/code.lisp" "function(alpha::|v|)"))
                 (check "a file whose system defines no package sees none of b's: alone.lisp falls to its own scope"
                        (not (finds c2 "alone.lisp" "function(beta::|w|)")))
                 (check "scope-files: the components of the systems naming a file and their dependencies"
                        (equal (rev-uri::scope-files (rev-uri::reltable-systems "scope" (rev-uri::canonical-commit "scope" c2)) "c/code.lisp")
                               '("a/code.lisp" "a/pkg.lisp" "c/code.lisp")))))))
      (harness-os:delete-tree dir)))
  ;; the reported case, on this tree, where the table exists: SCOPED, not
  ;; the fallback (rev-uri's suite checks it at d6374bff, before the table)
  (let ((root (root)))
    (check "fn:|dateTime| by its full name @WORKTREE, through the scoped index"
           (and (rev-uri::scope-files (rev-uri::reltable-systems "cl-xml-vocabularies" :worktree) "src/fn/datetime.lisp")
                (ignore-errors
                 (eql 0 (search "(defun fn:|dateTime|"
                                (rev-uri:resolve "rev:cl-xml-vocabularies@WORKTREE/src/fn/datetime.lisp#function(com.afluentlife.fn::|dateTime|)")))))
           (format nil "root ~a" root))))

(defun asdf-load-edges (name root)
  "((PATH . PREREQUISITE) …) of system NAME by ASDF's PARSE: each component's
   sideway dependencies — where ASDF itself put :serial's previous sibling —
   expanded as the table expands them (a module is its leaves, a module's
   prerequisites are each leaf's)."
  (labels ((rel (c) (enough-namestring (asdf:component-pathname c) root))
           (leaves (c) (cond ((typep c 'asdf:parent-component) (mapcan #'leaves (copy-list (asdf:component-children c))))
                             ((typep c '(or asdf:cl-source-file asdf:static-file)) (list (rel c)))))
           (sideway (c) (loop for d in (asdf:component-sideway-dependencies c)
                              for dc = (and (stringp d) (asdf:find-component (asdf:component-parent c) d))
                              when dc append (leaves dc)))
           (walk (c inherited)
             (let ((pre (remove-duplicates (append (sideway c) inherited) :test #'string= :from-end t)))
               (if (typep c 'asdf:parent-component)
                   (loop for k in (asdf:component-children c) append (walk k pre))
                   (when (typep c '(or asdf:cl-source-file asdf:static-file))
                     (mapcar (lambda (p) (cons (rel c) p)) pre))))))
    (let ((sys (asdf:find-system name nil)))
      (and sys (loop for k in (asdf:component-children sys) append (walk k nil))))))

(defun edge-set (edges)
  (sort (mapcar (lambda (e) (format nil "~a <- ~a" (car e) (cdr e))) edges) #'string<))

(defun load-order-checks ()
  (format t "~&--- load order (N3) ---~%")
  ;; the rules, one cell each, derived by hand: a serial chain THROUGH a
  ;; static file; a non-serial module inheriting its predecessor; a
  ;; :depends-on inside it; a file after a MODULE (all its leaves) and with
  ;; its own :depends-on
  (let* ((asd (format nil "(asdf:defsystem #:demo :serial t~%  :components ((:file \"a\") (:static-file \"s.txt\")~%               (:module \"m\" :components ((:file \"m1\") (:file \"m2\" :depends-on (\"m1\"))))~%               (:file \"b\" :depends-on (\"a\"))))~%"))
         (edges (getf (first (reltable::asd-systems "demo.asd" asd)) :load-order)))
    (check "the fixture's edges are exactly the hand-derived seven"
           (equal (edge-set edges)
                  (edge-set '(("s.txt" . "a.lisp") ("m/m1.lisp" . "s.txt") ("m/m2.lisp" . "m/m1.lisp") ("m/m2.lisp" . "s.txt")
                              ("b.lisp" . "a.lisp") ("b.lisp" . "m/m1.lisp") ("b.lisp" . "m/m2.lisp"))))
           (format nil "~s" (edge-set edges))))
  (let* ((root (root))
         (table (reltable:build root (reltable:worktree-reader root)))
         (systems (reltable::table-systems table))
         (bad '()) (total 0))
    (dolist (s systems)
      (incf total (length (getf s :load-order)))
      (unless (equal (edge-set (getf s :load-order)) (edge-set (asdf-load-edges (getf s :name) root)))
        (push (getf s :name) bad)))
    (check "every system's load-order edges are ASDF's parse, expanded"
           (and (null bad) (> total 100)) (format nil "~d edges; mismatched ~{~a~^ ~}" total bad))
    (let ((doc (dom:parse-xml (reltable::render table))))
      (check "one load-order row per system with edges, one arc per edge"
             (and (eql (xpath "count(/*/*:load-order)" doc) (count-if (lambda (s) (getf s :load-order)) systems))
                  (eql (xpath "count(/*/*:load-order/*:arc)" doc) total))))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun tree-or-corpus-path-p (path root)
  "PATH (relative) names a file the tree holds — in the checkout, or under
   an external corpus's :PATH (data/corpora.sexp) as CORPUS-CACHE:CORPUS-ROOT
   resolves it. A play worktree serves the corpora from the cache, so
   `test/qt3tests/…' is absent from its tree yet present to every suite
   (2026-10-05: a backlog item's about-link to
   test/qt3tests/tools/xqueryxResults.txt passed in the primary and failed
   in every play gate)."
  (or (probe-file (merge-pathnames path root))
      (progn
        (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora")
        (let ((manifest (funcall (find-symbol "MANIFEST" "CORPUS-CACHE")))
              (corpus-root (find-symbol "CORPUS-ROOT" "CORPUS-CACHE")))
          (loop for e in manifest
                for prefix = (concatenate 'string (getf e :path) "/")
                thereis (and (> (length path) (length prefix))
                             (string= prefix path :end2 (length prefix))
                             (probe-file (funcall corpus-root (getf e :name)
                                                  (subseq path (length prefix))))))))))

(defun capability-checks ()
  "data/capabilities.xml and the backlog items its rows point at, against
   oracles that are not the reltable build: the two grammars, the spec-key
   registry (SPEC-COHESION::*SPEC-META*), the .asd through ASDF, the
   declared file read by XPath (not by RELTABLE:CAPABILITIES), and the
   backlog items' own `about' links (narrative capabilities-2026-10)."
  (format t "~&--- capabilities: declared radar, backlog items ---~%")
  (let* ((root (root))
         (declared (dom:parse-xml (uiop:read-file-string (merge-pathnames "data/capabilities.xml" root))))
         (table (reltable:build root (reltable:worktree-reader root)))
         (doc (dom:parse-xml (reltable::render table)))
         (specs (let ((v (xpath "/*/*:capability/@spec ! string(.)" declared))) (if (listp v) v (list v))))
         (items (mapcar (lambda (p) (enough-namestring p root))
                        (directory (merge-pathnames "docs/backlog/*.xhtml" root)))))
    (check "data/capabilities.xml is valid against tools/reltable/capabilities.rnc"
           (rng:validate (rng::compile-compact
                          (uiop:read-file-string (merge-pathnames "tools/reltable/capabilities.rnc" root)))
                         (document-element declared)))
    (let* ((grammar (rng::compile-compact (uiop:read-file-string (merge-pathnames "docs/backlog/backlog.rnc" root))))
           (bad (remove-if (lambda (p) (rng:validate grammar (document-element
                                                              (dom:parse-xml (uiop:read-file-string (merge-pathnames p root))))))
                           items)))
      (check "every docs/backlog/*.xhtml is valid against docs/backlog/backlog.rnc"
             (and items (null bad)) (format nil "~d items; invalid ~{~a~^ ~}" (length items) bad)))
    (check "no spec key is declared twice" (= (length specs) (length (remove-duplicates specs :test #'string=))))
    (let* ((meta (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion")
                        (symbol-value (find-symbol "*SPEC-META*" "CL-XML-VOCABULARIES/SPEC-COHESION"))))
           (unknown (remove-if (lambda (k) (assoc k meta :test #'string-equal)) specs)))
      (check "every declared spec is a key of SPEC-COHESION::*SPEC-META* (one registry of spec identities)"
             (and specs (null unknown)) (format nil "unknown ~{~a~^ ~}" unknown)))
    (let ((undefined (loop for n in (let ((v (xpath "distinct-values(//*:system/@name/string())" declared))) (if (listp v) v (list v)))
                           unless (asdf:find-system n nil) collect n)))
      (check "every implementing system is one ASDF finds" (null undefined) (format nil "~{~a~^ ~}" undefined)))
    (check "one capability row per declared capability, in order"
           (equal specs (let ((v (xpath "/*/*:capability/@spec ! string(.)" doc))) (if (listp v) v (list v)))))
    ;; the status is the arcrole, per row, from the declaration
    (let ((wrong '()))
      (dolist (s specs)
        (let* ((status (xpath (format nil "string(/*/*:capability[@spec = '~a']/@status)" s) declared))
               (impl (xpath (format nil "count(/*/*:capability[@spec = '~a']/*:system)" s) declared))
               (rsn (xpath (format nil "count(/*/*:capability[@spec = '~a']/*:reasoning)" s) declared))
               (ev (xpath (format nil "count(/*/*:capability[@spec = '~a']/*:evidence)" s) declared))
               (want (append (and (plusp impl) (list "implementation-of"))
                             (and (plusp ev) (list "evidences"))
                             (and (plusp rsn) (list (cond ((string= status "planned") "plans")
                                                          ((string= status "considered") "considers")
                                                          ((string= status "declined") "declines")
                                                          (t "assesses"))))))
               (got (let ((v (xpath (format nil "/*/*:capability[@spec = '~a']/*:arc/@xlink:arcrole ! substring-after(., 'reltable:')" s) doc)))
                      (if (listp v) v (list v)))))
          (unless (equal want got) (push (list s want got) wrong))))
      (check "each row's arcroles follow its declaration (intent status; implementation-of; evidences)"
             (null wrong) (format nil "~s" wrong)))
    ;; implementation is never a declared status
    (check "no row DECLARES implements or partial (derived only, in the complete table)"
           (eql 0 (xpath "count(/*/*:capability[@status = ('implements', 'partial')])" declared)))
    ;; every evidence pointer resolves to its definition at the worktree
    (let ((unresolved (loop for href in (let ((v (xpath "//*:evidence[@kind != 'clean-suite']/@href ! string(.)" declared)))
                                          (if (listp v) v (list v)))
                            unless (ignore-errors (stringp (rev-uri:resolve (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" href))))
                              collect href)))
      (check "every evidence pointer resolves through rev-uri" (null unresolved) (format nil "~s" unresolved)))
    (let ((absent (loop for href in (let ((v (xpath "//*:evidence[@kind = 'clean-suite']/@href ! string(.)" declared)))
                                      (if (listp v) v (list v)))
                        unless (probe-file (merge-pathnames href root)) collect href)))
      (check "every clean-suite driver exists" (null absent) (format nil "~s" absent)))
    ;; a reasoning document is ABOUT the spec it reasons for
    (let ((bad '()))
      (dolist (s specs)
        (dolist (href (let ((v (xpath (format nil "/*/*:capability[@spec = '~a']/*:reasoning/@href ! string(.)" s) declared)))
                        (if (listp v) v (list v))))
          (let* ((item (dom:parse-xml (uiop:read-file-string (merge-pathnames href root))))
                 (about (let ((v (xpath "/*/*:head/*:link[@rel = 'about']/@href ! string(.)" item))) (if (listp v) v (list v)))))
            (unless (member (format nil "spec:~a" s) about :test #'string=) (push (list s href about) bad)))))
      (check "every reasoning document names its capability's spec:<key> as what it is about"
             (null bad) (format nil "~s" bad)))
    ;; an item's references are minted identities: fixpoints of the one rule
    (let ((bad (loop for p in items
                     append (let ((v (xpath "/*/*:head/*:link/@href ! string(.)"
                                            (dom:parse-xml (uiop:read-file-string (merge-pathnames p root))))))
                              (remove-if (lambda (h) (string= h (cl-xml-vocabularies/iri:encode h)))
                                         (if (listp v) v (list v)))))))
      (check "every backlog item's about-reference is a fixpoint of iri:encode" (null bad) (format nil "~s" bad)))
    ;; … and RESOLVES: spec:<key> names a registered key, rev:… a revision
    ;; rev-uri resolves (a file the tree no longer holds, named by the commit
    ;; that held it — added 2026-10-09 when specs/xslt-lcwd30.xml was
    ;; removed), anything else a path the tree holds
    (let* ((meta (symbol-value (find-symbol "*SPEC-META*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
           (bad (loop for p in items
                      append (let ((v (xpath "/*/*:head/*:link[@rel = 'about']/@href ! string(.)"
                                             (dom:parse-xml (uiop:read-file-string (merge-pathnames p root))))))
                               (remove-if (lambda (h)
                                            (cond ((and (> (length h) 5) (string= "spec:" h :end2 5))
                                                   (assoc (subseq h 5 (or (position #\# h) (length h))) meta :test #'string-equal))
                                                  ((and (> (length h) 4) (string= "rev:" h :end2 4))
                                                   (ignore-errors (stringp (rev-uri:resolve h))))
                                                  (t (tree-or-corpus-path-p (subseq h 0 (or (position #\# h) (length h))) root))))
                                          (if (listp v) v (list v)))))))
      ;; a path into a spec copy this tree lacks (the public snapshot
      ;; carries no specs/) is not judged: with nothing else unresolved the
      ;; cell is a skip naming the copies (SPEC-COPIES, internal record of 2026-12-01)
      (let ((absent (remove-if-not (lambda (h)
                                     (and (eql 0 (search "specs/" h))
                                          (not (spec-copies:copy-present-p
                                                (subseq h (length "specs/") (or (position #\# h) (length h)))))))
                                   bad)))
        (if (and absent (null (set-difference bad absent :test #'string=)))
            (skip "every backlog item's about-reference resolves: a registered spec key, a revision rev-uri resolves, or a path the tree holds"
                  (format nil "~{~a~^; ~}"
                          (mapcar (lambda (h) (spec-copies:absent-reason
                                               (subseq h (length "specs/") (or (position #\# h) (length h)))))
                                  absent)))
            (check "every backlog item's about-reference resolves: a registered spec key, a revision rev-uri resolves, or a path the tree holds"
                   (null bad) (format nil "~d, ~s" (length bad) bad)))))
    ;; implementation pointers resolve like every other definition pointer
    (let ((unresolved (loop for c in (reltable::table-capabilities table)
                            append (loop for n in (getf c :systems)
                                         for s = (find n (reltable::table-systems table)
                                                       :key (lambda (s) (getf s :name)) :test #'string=)
                                         unless (and s (ignore-errors
                                                        (stringp (rev-uri:resolve (format nil "rev:cl-xml-vocabularies@WORKTREE/~a"
                                                                                          (getf s :pointer))))))
                                           collect n))))
      (check "every implementation pointer resolves through rev-uri" (null unresolved) (format nil "~s" unresolved)))))

(defun capability-index-checks ()
  "The known-bad capability cells, in a throwaway repository, read from the
   INDEX: a reasoning document not staged, a system the .asd does not
   define, a spec declared twice — each a finding; and none on a clean one."
  (format t "~&--- capabilities through the hook's reader ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "reltable-cap-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (flet ((caps (&rest rows)
                  (format nil "<capabilities xmlns=\"urn:cl-xml-vocabularies:capabilities\">~{~a~}</capabilities>" rows))
                (build () (reltable:build (namestring dir) (reltable:index-reader (namestring dir)) :asd "demo.asd")))
           (sh-git dir "init" "-q")
           (put dir "demo.asd" (format nil "(asdf:defsystem #:demo :components ((:file \"a\")))~%"))
           (put dir "a.lisp" (format nil "(in-package #:cl-user)~%"))
           (put dir "docs/backlog/x.xhtml" "<html/>")
           (put dir "data/capabilities.xml"
                (caps "<capability spec=\"xslt-30\" assessed=\"2026-10-04\"><system name=\"demo\"/><evidence kind=\"clean-suite\" href=\"a.lisp\"/></capability>"
                      "<capability spec=\"okf-02\" status=\"considered\" assessed=\"2026-10-04\"><reasoning href=\"docs/backlog/x.xhtml\"/></capability>"))
           (sh-git dir "add" "-A") (sh-git dir "commit" "-q" "-m" "c1")
           (let ((table (build)))
             (check "a clean declaration: no findings, two rows" (and (null (reltable:findings table))
                                                                     (= 2 (length (reltable::table-capabilities table))))
                    (format nil "~s" (reltable:findings table)))
             (check "… the implementation row points at the system's definition"
                    (search "<implementation xlink:type=\"locator\" xlink:href=\"demo.asd#" (reltable::render table))))
           ;; a reasoning document in the working tree but not the index
           (put dir "data/capabilities.xml"
                (caps "<capability spec=\"okf-02\" status=\"considered\" assessed=\"2026-10-04\"><reasoning href=\"docs/backlog/y.xhtml\"/></capability>"))
           (put dir "docs/backlog/y.xhtml" "<html/>")
           (sh-git dir "add" "data/capabilities.xml")
           (let ((table (build)))
             (check "a reasoning document not staged: a finding, from the INDEX"
                    (some (lambda (f) (search "docs/backlog/y.xhtml" f)) (reltable:findings table))
                    (format nil "~s" (reltable:findings table)))
             (check "… and its locator says state=\"missing\""
                    (search "xlink:href=\"docs/backlog/y.xhtml\" xlink:label=\"reasoning\" xlink:role=\"urn:cl-xml-vocabularies:reltable:backlog-item\" state=\"missing\""
                            (reltable::render table))))
           ;; a system the .asd does not define; a spec twice
           (put dir "data/capabilities.xml"
                (caps "<capability spec=\"xslt-30\" status=\"partial\" assessed=\"2026-10-04\"><system name=\"nope\"/></capability>"
                      "<capability spec=\"xslt-30\" status=\"partial\" assessed=\"2026-10-04\"><system name=\"demo\"/></capability>"))
           (sh-git dir "add" "data/capabilities.xml")
           (let ((findings (reltable:findings (build))))
             (check "a system the .asd does not define: a finding naming it"
                    (some (lambda (f) (and (search "xslt-30" f) (search "nope" f))) findings) (format nil "~s" findings))
             (check "a spec declared twice: a finding" (some (lambda (f) (search "declared twice" f)) findings)
                    (format nil "~s" findings)))
           ;; an evidence pointer into a file the index lacks
           (put dir "data/capabilities.xml"
                (caps "<capability spec=\"xslt-30\" assessed=\"2026-10-04\"><system name=\"demo\"/><evidence kind=\"ceilings\" href=\"b.lisp#variable(demo::*c*)\"/></capability>"))
           (put dir "b.lisp" "(defparameter *c* '((\"x\" . 1)))")
           (sh-git dir "add" "data/capabilities.xml")
           (let ((table (build)))
             (check "an evidence file not staged: a finding, and its locator says state=\"missing\""
                    (and (some (lambda (f) (search "b.lisp" f)) (reltable:findings table))
                         (search "kind=\"ceilings\" state=\"missing\"" (reltable::render table)))
                    (format nil "~s" (reltable:findings table))))
           ;; no declaration at all: no rows, no findings (a commit before the file)
           (sh-git dir "rm" "-q" "--cached" "data/capabilities.xml")
           (let ((table (build)))
             (check "no capability source staged: no rows, no findings"
                    (and (null (reltable::table-capabilities table)) (null (reltable:findings table))))))
      (harness-os:delete-tree dir))))

(defun run ()
  "(values PASS FAIL), and SKIP third when a cell's spec copy was absent
   (internal record of 2026-12-01)."
  (setf *pass* 0 *fail* 0 *skip* 0)
  (live-checks) (index-checks) (scope-checks) (load-order-checks)
  (capability-checks) (capability-index-checks)
  (format t "~&  reltable: ~d pass, ~d fail~[~:;, ~:*~d skip~]~%" *pass* *fail* *skip*)
  (if (plusp *skip*) (values *pass* *fail* *skip*) (values *pass* *fail*)))
