;;;; tools/regenerate.lisp — WRITERS, NOT CHECKERS (internal record of 2026-12-16; internal record of 2026-12-16 R1):
;;;; after a merge, every page data/generated-pages.sexp registers is written
;;;; again by its own writer, so a generated page is never merged as text and
;;;; never left stale by a merge.
;;;;
;;;;   tools/regenerate.sh            # after `git merge' stopped, or after a merge commit
;;;;   tools/regenerate.sh --commit   # ... and commit the re-renders (not mid-merge)
;;;;
;;;; or in an image: (load "tools/regenerate.lisp") (regenerate:main :commit t).
;;;; One verdict line, the last, `REGENERATE CLEAN|STAGED|WRITTEN|COMMITTED ...'
;;;; or `REGENERATE REFUSED ...'.
;;;;
;;;; WHAT IT DOES (AFTER-MERGE). In the working tree of ROOT:
;;;;   1. A conflicted path that is not a registered page REFUSES, named:
;;;;      those are judgements, resolved by a person first; nothing is written.
;;;;   2. An entry with no writer to run (no :writer, no :render, or a writer
;;;;      file that does not exist) REFUSES, by page name; nothing is written.
;;;;   3. Every page is rendered (generated-pages' RENDER-ENTRY); a render that
;;;;      signals REFUSES, by page name; nothing is written.
;;;;   4. Only then each page that is not its render, and each conflicted page,
;;;;      is written and staged. Mid-merge (MERGE_HEAD) that resolves the
;;;;      pages' conflicts: conclude the merge with `git commit --no-edit'.
;;;;      After a merge commit, with :COMMIT, the re-renders are ONE commit of
;;;;      those pages alone, with one trailer, `Reason: housekeeping regenerate
;;;;      — ...'. Nothing to re-render leaves the tree as it was.
;;;; data/generated-pages.sexp's pages are marked `-merge' in .gitattributes:
;;;; a page both sides changed is left conflicted with OUR text, never with
;;;; conflict markers, for step 4 to write (CHECK holds the two lists equal).
;;;;
;;;; WHAT IT TRUSTS. A page that is not its render at the merge is written
;;;; over. A hand edit on either side would be lost silently were it not that
;;;; each parent passed the generated-pages label at its own landing (the
;;;; land-time shard): a parent's page was its render.
;;;;
;;;; THE IMAGE. *SYSTEMS* are loaded first: the writers need the engine, and
;;;; specials-census refuses without cl-xml-vocabularies/xquery (measured,
;;;; internal record of 2026-12-16 S1). CHECK is its cells, in a scratch repository with a
;;;; stubbed render (the land-fix suite runs it).

;; LOAD-WITHOUT-RELOAD, the harness's helper, for MAIN's loads of *SYSTEMS*:
;; a system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28; the
;; direct-load guard)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defpackage #:regenerate
  (:use #:cl)
  (:export #:regenerate #:after-merge #:main #:check #:*systems*))

(in-package #:regenerate)

(defparameter *systems* '("cl-xml-vocabularies" "cl-xml-vocabularies/impl" "cl-xml-vocabularies/xquery")
  "Loaded before any writer runs (MAIN): what the registered writers need.")

(defun git (root &rest args)
  "(values OUTPUT CODE) of git ARGS in ROOT; a failure's OUTPUT has its stderr too."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output :string :ignore-error-status t)
    (values (if (eql code 0) out (concatenate 'string out err)) code)))

(defun git-lines (root &rest args)
  "The non-empty lines git ARGS prints in ROOT."
  (remove "" (uiop:split-string (apply #'git root args) :separator '(#\Newline)) :test #'string=))

(defun ensure-generated-pages (root)
  "tools/generated-pages.lisp, whose registry reader and RENDER-ENTRY are used here."
  (unless (find-package "GENERATED-PAGES")
    (load (merge-pathnames "tools/generated-pages.lisp" root))))

(defun default-render (entry root)
  "ENTRY's page as its writer renders it, ROOT the default directory."
  (let ((*default-pathname-defaults* (uiop:ensure-directory-pathname root)))
    (funcall (find-symbol "RENDER-ENTRY" "GENERATED-PAGES") entry root)))

(defun writerless (entries root)
  "The entries of ENTRIES with no writer to run, each (PAGE . WHY)."
  (loop for e in entries
        for why = (cond ((null (getf e :writer)) "the registry names no :writer")
                        ((null (getf e :render)) "the registry names no :render form")
                        ((not (probe-file (merge-pathnames (getf e :writer) root)))
                         (format nil "its writer ~a does not exist" (getf e :writer))))
        when why collect (cons (getf e :page) why)))

(defun regenerate (entries root &key (render #'default-render) (stream *standard-output*) also)
  "Write every page of ENTRIES that is not its render under ROOT, and each
   page of ALSO (conflicted pages) whatever its text. All or nothing: an
   entry with no writer, or a render that signals, REFUSES by page name and
   nothing is written. (values WRITTEN REFUSED), each a list of pages —
   REFUSED of (PAGE . WHY)."
  (let ((refused (writerless entries root)))
    (unless refused
      (let ((renders
              (loop for e in entries
                    collect (cons e (handler-case (funcall render e root)
                                      (error (c)
                                        (push (cons (getf e :page)
                                                    (format nil "its render by ~a signalled: ~a" (getf e :writer) c))
                                              refused)
                                        nil))))))
        (unless refused
          (return-from regenerate
            (values
             (loop for (e . text) in renders
                   for page = (getf e :page)
                   for path = (merge-pathnames page root)
                   unless (and (not (member page also :test #'string=))
                               (probe-file path)
                               (equal text (uiop:read-file-string path :external-format :utf-8)))
                     collect (progn
                               (ensure-directories-exist path)
                               (with-open-file (o path :direction :output :if-exists :supersede
                                                       :external-format :utf-8)
                                 (write-string text o))
                               (format stream "~&REGENERATE WROTE ~a (by ~a)~%" page (getf e :writer))
                               page))
             nil)))))
    (setf refused (reverse refused))
    (dolist (r refused)
      (format stream "~&REGENERATE REFUSED ~a: ~a — nothing written~%" (car r) (cdr r)))
    (values nil refused)))

(defun after-merge (entries root &key commit (render #'default-render) (stream *standard-output*))
  "The re-render after a merge, in ROOT's working tree (this file's header).
   Returns (values STATUS PAGES), STATUS :CLEAN, :STAGED (mid-merge),
   :WRITTEN (not committed), :COMMITTED or :REFUSED; prints the verdict as
   its last line."
  (let* ((pages (mapcar (lambda (e) (getf e :page)) entries))
         (unmerged (git-lines root "diff" "--name-only" "--diff-filter=U"))
         (others (set-difference unmerged pages :test #'string=))
         (conflicted (intersection unmerged pages :test #'string=))
         (merging (eql 0 (nth-value 1 (git root "rev-parse" "-q" "--verify" "MERGE_HEAD"))))
         (head (string-trim '(#\Newline) (git root "rev-parse" "--short=9" "HEAD"))))
    (when others
      (format stream "~&REGENERATE REFUSED a conflict outside the generated pages: ~{~a~^, ~} — ~
                      a judgement: resolve those by hand, then run this again (nothing written)~%"
              others)
      (return-from after-merge (values :refused others)))
    (multiple-value-bind (written refused)
        (regenerate entries root :render render :stream stream :also conflicted)
      (when refused
        (format stream "~&REGENERATE REFUSED ~{~a~^, ~}: no writer to run (nothing written)~%"
                (mapcar #'car refused))
        (return-from after-merge (values :refused (mapcar #'car refused))))
      (let ((touched (union written conflicted :test #'string=)))
        (cond ((null touched)
               (format stream "~&REGENERATE CLEAN every generated page is its writer's render at ~a~%" head)
               (values :clean nil))
              (t
               (apply #'git root "add" "--" touched)
               (cond (merging
                      (format stream "~&REGENERATE STAGED ~{~a~^, ~}: rendered by their writers; ~
                                      conclude the merge with git commit --no-edit~%" touched)
                      (values :staged touched))
                     ((not commit)
                      (format stream "~&REGENERATE WRITTEN ~{~a~^, ~}: rendered and staged, not committed~%" touched)
                      (values :written touched))
                     (t
                      (multiple-value-bind (out code)
                          (apply #'git root "commit" "-q" "-m"
                                 (format nil "generated pages re-rendered after ~a~%~%~
                                              tools/regenerate.lisp ran every writer data/generated-pages.sexp~%~
                                              registers; ~d page~:p ~:*~[were~;was~:;were~] not ~:*~[their~;its~:;their~] render: ~{~a~^, ~}.~%~%~
                                              Reason: housekeeping regenerate — generated pages re-rendered after the merge ~a"
                                         head (length touched) touched head)
                                 "--" touched)
                        (cond ((eql code 0)
                               (format stream "~&REGENERATE COMMITTED ~a ~{~a~^, ~}~%"
                                       (string-trim '(#\Newline) (git root "rev-parse" "--short=9" "HEAD")) touched)
                               (values :committed touched))
                              (t (format stream "~&REGENERATE REFUSED the commit failed: ~a~%" (string-trim '(#\Newline) out))
                                 (values :refused touched))))))))))))

(defun main (&key commit (root (uiop:getcwd)))
  "tools/regenerate.sh's entry: load *SYSTEMS*, run AFTER-MERGE over the
   registry in ROOT (the working tree), exit 0 unless REFUSED (1)."
  (let ((root (uiop:ensure-directory-pathname root)))
    (dolist (s *systems*) (load-without-reload:load-without-reload s))
    (ensure-generated-pages root)
    (let* ((entries (with-open-file (in (merge-pathnames "data/generated-pages.sexp" root) :external-format :utf-8)
                      (let ((*read-eval* nil)) (read in))))
           (status (after-merge entries root :commit commit)))
      (uiop:quit (if (eq status :refused) 1 0)))))

(defun check (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                   (stream *standard-output*))
  "The cells, in a scratch repository whose one page docs/g.md is rendered
   from data/a.txt and data/b.txt by a stub: a page both sides re-rendered is
   resolved mid-merge by its writer, no markers; a page a merge left stale
   comes out re-rendered as ONE commit with one trailer; nothing stale leaves
   HEAD where it was; an entry with no writer, or a missing writer, is
   refused by name with nothing written; a conflict outside the pages is
   refused, named. Then ROOT's registry against its .gitattributes: every
   registered page is `-merge'. (values PASS FAIL)."
  (let ((pass 0) (fail 0)
        (dir (uiop:ensure-directory-pathname
              (format nil "~aregenerate-~d/" (uiop:temporary-directory) (random 1000000000 (make-random-state t))))))
    (labels ((cell (ok fmt &rest args)
               (if ok (incf pass)
                   (progn (incf fail) (format stream "~&  [regenerate FAIL] ~?~%" fmt args))))
             (put (rel text)
               (let ((p (merge-pathnames rel dir)))
                 (ensure-directories-exist p)
                 (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
                   (write-string text o))))
             (text (rel)
               (let ((p (merge-pathnames rel dir)))
                 (and (probe-file p) (uiop:read-file-string p :external-format :utf-8))))
             (value (rel) (string-trim '(#\Newline #\Space) (text rel)))
             (render (e r)
               (declare (ignore e r))
               (format nil "# G~%~%a=~a b=~a~%" (value "data/a.txt") (value "data/b.txt")))
             (g (&rest args) (apply #'git dir args))
             (save (msg) (g "add" "-A") (g "commit" "-q" "-m" msg))
             (head () (string-trim '(#\Newline) (g "rev-parse" "HEAD")))
             (after (entries &rest keys)
               (let* ((status nil)
                      (line (with-output-to-string (s)
                              (setf status (apply #'after-merge entries dir :render #'render :stream s keys)))))
                 (values status line))))
      (let ((entry (list :page "docs/g.md" :writer "tools/w.lisp" :package "CL-USER" :render "x"
                         :inputs '("data/a.txt" "data/b.txt"))))
        (unwind-protect
             (progn
               (ensure-directories-exist dir)
               (g "init" "-q" "-b" "main")
               (dolist (kv '(("user.name" "regenerate") ("user.email" "regenerate@invalid")
                             ("commit.gpgsign" "false") ("core.hooksPath" "/dev/null")))
                 (g "config" (first kv) (second kv)))
               (put ".gitattributes" (format nil "docs/g.md -merge~%"))
               (put "tools/w.lisp" "") (put "data/a.txt" "1") (put "data/b.txt" "1")
               (put "docs/g.md" (render nil nil))
               (save "base")
               ;; both sides change an input and re-render: the page conflicts
               (g "checkout" "-q" "-b" "side")
               (put "data/a.txt" "2") (put "docs/g.md" (render nil nil)) (save "side: a 2")
               (g "checkout" "-q" "main")
               (put "data/b.txt" "2") (put "docs/g.md" (render nil nil)) (save "main: b 2")
               (g "merge" "-q" "--no-ff" "-m" "merge side" "side")
               (cell (equal (git-lines dir "diff" "--name-only" "--diff-filter=U") '("docs/g.md"))
                     "the synthetic merge conflicts on the page alone")
               (multiple-value-bind (status line) (after (list entry))
                 (cell (eq status :staged) "mid-merge, the conflicted page is re-rendered and staged: ~a" line)
                 (cell (equal (text "docs/g.md") (format nil "# G~%~%a=2 b=2~%"))
                       "the page is the render of the merged inputs, not either side's text")
                 (cell (null (git-lines dir "diff" "--name-only" "--diff-filter=U"))
                       "no conflict is left")
                 (cell (not (search "<<<<<<<" (text "docs/g.md"))) "no conflict markers in the page"))
               (g "commit" "-q" "--no-edit")
               ;; a clean merge whose other side changed an input and did not
               ;; re-render: the page is stale after the merge (planted)
               (g "checkout" "-q" "-b" "stale")
               (put "data/a.txt" "3") (save "stale: a 3, page not rendered")
               (g "checkout" "-q" "main")
               (g "merge" "-q" "--no-ff" "-m" "merge stale" "stale")
               (let ((merge (head)))
                 (cell (equal (text "docs/g.md") (format nil "# G~%~%a=2 b=2~%"))
                       "the planted page is stale after the merge")
                 (multiple-value-bind (status line) (after (list entry) :commit t)
                   (cell (eq status :committed) "the stale page is re-rendered and committed: ~a" line))
                 (cell (equal (text "docs/g.md") (format nil "# G~%~%a=3 b=2~%"))
                       "the page comes out re-rendered")
                 (cell (equal (string-trim '(#\Newline) (g "rev-parse" "HEAD^")) merge)
                       "as ONE commit on the merge")
                 (let ((msg (g "log" "-1" "--format=%B")))
                   (cell (= 1 (loop for i = (search "Reason:" msg) then (search "Reason:" msg :start2 (1+ i))
                                    while i count i))
                         "one trailer: ~a" msg)
                   (cell (search "Reason: housekeeping regenerate — generated pages re-rendered after the merge" msg)
                         "with one housekeeping trailer: ~a" msg))
                 (cell (null (git-lines dir "status" "--porcelain")) "the tree is clean after it"))
               (let ((before (head)))
                 (multiple-value-bind (status line) (after (list entry) :commit t)
                   (cell (and (eq status :clean) (search "REGENERATE CLEAN" line))
                         "nothing stale: CLEAN, ~a" line))
                 (cell (equal (head) before) "nothing stale: HEAD does not move"))
               ;; a page with no writer, and one whose writer is gone: refused
               ;; by name, nothing written (the stale page beside it untouched)
               (put "data/a.txt" "4")
               (let ((page (text "docs/g.md")))
                 (multiple-value-bind (status line)
                     (after (list entry (list :page "docs/orphan.md" :render "x" :inputs '())))
                   (cell (eq status :refused) "a page with no writer is refused")
                   (cell (search "REGENERATE REFUSED docs/orphan.md: the registry names no :writer" line)
                         "...by name: ~a" line))
                 (multiple-value-bind (status line)
                     (after (list entry (list :page "docs/gone.md" :writer "tools/gone.lisp" :render "x")))
                   (cell (and (eq status :refused)
                              (search "REGENERATE REFUSED docs/gone.md: its writer tools/gone.lisp does not exist" line))
                         "a page whose writer is missing is refused by name: ~a" line))
                 (cell (equal (text "docs/g.md") page) "nothing written when one entry is refused"))
               (g "checkout" "-q" "--" "data/a.txt")
               ;; a conflict outside the pages: refused, named
               (g "checkout" "-q" "-b" "other")
               (put "data/b.txt" "5") (save "other: b 5")
               (g "checkout" "-q" "main")
               (put "data/b.txt" "6") (save "main: b 6")
               (g "merge" "-q" "--no-ff" "-m" "merge other" "other")
               (let ((page (text "docs/g.md")))
                 (multiple-value-bind (status line) (after (list entry))
                   (cell (and (eq status :refused)
                              (search "REGENERATE REFUSED a conflict outside the generated pages: data/b.txt" line))
                         "a conflict outside the pages is refused, named: ~a" line))
                 (cell (equal (text "docs/g.md") page) "...and nothing written"))
               (g "merge" "--abort"))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))
      ;; the registry and .gitattributes agree: every registered page is -merge
      (let* ((pages (with-open-file (in (merge-pathnames "data/generated-pages.sexp" root) :external-format :utf-8)
                      (let ((*read-eval* nil)) (mapcar (lambda (e) (getf e :page)) (read in)))))
             (attrs (apply #'git-lines root "check-attr" "merge" "--" pages)))
        (dolist (p pages)
          (cell (member (format nil "~a: merge: unset" p) attrs :test #'string=)
                "~a is registered but not marked -merge in .gitattributes (a merge would merge its text)" p))))
    (values pass fail)))
