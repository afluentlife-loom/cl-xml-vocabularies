;;;; tools/edit-notes.lisp — edit records as git notes on the commits that
;;;; hold the edits (internal record of 2026-10-24 step S6a, 2026-10-25).
;;;;
;;;;   (load "tools/edit-notes.lisp")
;;;;   (edit-notes:record-edit :op "add-guard" :file "src/x.lisp" :form "defun f"
;;;;                           :reason "plan-step internal record of 2026-10-24#S6a")
;;;;   (edit-notes:edits-of "HEAD")     ; => the note's text, or NIL
;;;;   (edit-notes:check)               ; => (values PASS FAIL SKIP), the gate suite
;;;;
;;;; THE JOURNAL. An editor appends one <edit .../> element per line to its
;;;; worktree's journal, `git rev-parse --git-path
;;;; investigation-edits.pending'. tools/githooks/post-commit moves each
;;;; pending edit whose file the new commit changed into that commit's note
;;;; under refs/notes/edits (internal record docs/investigations/edits.rnc), and keeps the
;;;; rest pending. The commit link is the note's own attachment: nothing per
;;;; edit is tracked in the tree.
;;;;
;;;; THE CHECK, over the notes on HEAD's last *WINDOW* commits: each note
;;;; validates against edits.rnc and names its own commit; each edit's file
;;;; changed in that commit (an edit cannot claim a commit it is not in); each
;;;; edit's reason is well formed and resolves as a commit trailer's does
;;;; (tools/commit-reasons.lisp). Unattributed edits are counted and marked,
;;;; never refused.
;;;;
;;;; INTEGRATION. Notes travel only when their ref is fetched:
;;;;   git fetch WORKER play/Q:refs/replay/Q refs/notes/edits:refs/notes/edits-Q
;;;;   git notes --ref=edits merge -s cat_sort_uniq edits-Q
;;;; Merging and fast-forwarding keep every commit, so a note stays on its
;;;; commit (internal record of 2026-10-24 H3; the self-test's cross-repository cell).
;;;;
;;;; THE INSTRUMENT PROVES ITSELF FIRST in throwaway repositories, driving
;;;; the real post-commit hook: an edit is attached to the commit holding its
;;;; file and a second stays pending; a planted note claiming an unchanged
;;;; file, one with a malformed reason and one naming another commit are
;;;; found; a note made in a second repository survives fetch and merge.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng")

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(load-without-reload:load-without-reload "cl-xml-vocabularies/harness-os")

(defpackage #:edit-notes
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:record-edit #:edits-of #:journal-path #:check #:self-test #:*window*))

(in-package #:edit-notes)

(defparameter *window* 100
  "How many of HEAD's most recent commits the check reads notes on.")

(defvar *loaded-from*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (and file (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname file))))
  "The tree this file was loaded from (its tools/ directory's parent).")

(defun root ()
  "The repository to check: the one this checker was loaded from (internal record of 2026-11-15;
   investigation-check's ROOT says why), with a warning when ASDF resolves
   another."
  (let ((asdf (asdf:system-source-directory :cl-xml-vocabularies)))
    (cond ((null *loaded-from*) asdf)
          (t (unless (equal (truename *loaded-from*) (truename asdf))
               (format *error-output* "~&edit-notes: checking ~a, the tree this checker was loaded from, not ~a, where ASDF resolves cl-xml-vocabularies~%"
                       (namestring *loaded-from*) (namestring asdf)))
             *loaded-from*))))

(defun git (repo &rest args)
  (uiop:run-program (list* "git" "-C" (namestring repo) args)
                    :output :string :error-output nil :ignore-error-status t))

(defun lines (text)
  (remove "" (uiop:split-string text :separator (string #\Newline)) :test #'string=))

;;; ------------------------------------------------------------ writing

(defun journal-path (&optional (repo (root)))
  (let ((p (string-trim '(#\Newline #\Space) (git repo "rev-parse" "--git-path" "investigation-edits.pending"))))
    (merge-pathnames p (uiop:ensure-directory-pathname repo))))

(defun xml-escape (s)
  (with-output-to-string (out)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out))
                     (#\> (write-string "&gt;" out)) (#\" (write-string "&quot;" out))
                     (#\Newline (write-string "&#10;" out)) (t (write-char c out))))))

(defun iso-now ()
  (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" y mo d h m s)))

(defun record-edit (&key op file form path start end reason resolution arguments (repo (root)))
  "Append one edit record to REPO's journal: OP (an NCName such as
   \"replace\" or \"add-guard\"), FILE (repository-relative), FORM, PATH,
   the byte span START..END, REASON (a trailer-form reason, KIND REF [text])
   and ARGUMENTS (an alist of NAME . VALUE). Without REASON the edit is
   marked unattributed. RESOLUTION, (:RESOLVED WHY) or (:UNRESOLVED WHY) as
   tools/reason-resolver.lisp answers, marks the reason resolved=\"true\" or
   unresolved=\"WHY\" (internal record of 2026-10-26); none adds nothing. Returns the line
   written."
  (let ((line (format nil "<edit op=\"~a\" file=\"~a\"~@[ form=\"~a\"~]~@[ path=\"~a\"~]~@[ start=\"~d\"~]~@[ end=\"~d\"~] at=\"~a\" ~a~a>~{~a~}</edit>"
                      (xml-escape op) (xml-escape file)
                      (and form (xml-escape form)) (and path (xml-escape path)) start end (iso-now)
                      (if reason (format nil "reason=\"~a\"" (xml-escape reason)) "unattributed=\"true\"")
                      (case (and reason (first resolution))
                        (:resolved " resolved=\"true\"")
                        (:unresolved (format nil " unresolved=\"~a\"" (xml-escape (or (second resolution) ""))))
                        (t ""))
                      (mapcar (lambda (a) (format nil "<argument name=\"~a\">~a</argument>"
                                                  (xml-escape (string (car a))) (xml-escape (princ-to-string (cdr a)))))
                              arguments))))
    (with-open-file (s (journal-path repo) :direction :output :if-exists :append :if-does-not-exist :create)
      (write-line line s))
    line))

(defun edits-of (commit &key (repo (root)))
  "The edit-records note on COMMIT, or NIL."
  (let ((text (git repo "notes" "--ref=edits" "show" commit)))
    (and (search "<edits" text) text)))

;;; ------------------------------------------------------------ reading

(defun elements (node) (remove-if-not (lambda (c) (eq (dom:node-type c) :element)) (dom:child-nodes node)))

(defun attr (node local)
  (dolist (a (dom:attributes node))
    (when (and (member (dom:namespace-uri a) '(nil "") :test #'equal) (string= (dom:local-name a) local))
      (return (dom:string-value a)))))

(defun reason-checker (repo)
  "A function of a reason string answering why it is malformed, or NIL —
   tools/commit-reasons.lisp's rules, with REPO's records."
  (let ((cr (merge-pathnames "tools/commit-reasons.lisp" (root))))
    (unless (find-package "COMMIT-REASONS") (load cr))
    (let ((parse (find-symbol "PARSE-REASON" "COMMIT-REASONS"))
          (problem (find-symbol "REASON-PROBLEM" "COMMIT-REASONS"))
          (records (funcall (find-symbol "RECORD-IDS" "COMMIT-REASONS") repo)))
      (lambda (v)
        (let ((r (funcall parse v)))
          (if r (funcall problem r records) (format nil "reason ~s has no kind and reference" v)))))))

(defun note-findings (repo commit text grammar reason-problem)
  "The defects of COMMIT's note TEXT, and its count of unattributed edits:
   (values FINDINGS UNATTRIBUTED)."
  (let ((findings '()) (unattributed 0)
        (changed (lines (git repo "diff-tree" "--root" "--no-commit-id" "--name-only" "-r" commit)))
        (short (subseq commit 0 (min 8 (length commit)))))
    (flet ((bad (fmt &rest args) (push (format nil "~a: ~?" short fmt args) findings)))
      (let ((root (ignore-errors (dom:document-element (dom:parse-xml text)))))
        (cond ((null root) (bad "the note does not parse"))
              (t
               (when (and grammar (not (ignore-errors (rng:validate grammar root))))
                 (bad "the note does not validate against edits.rnc"))
               (unless (equal (attr root "commit") commit)
                 (bad "the note names commit ~a" (attr root "commit")))
               (dolist (e (elements root))
                 (let ((file (attr e "file")) (reason (attr e "reason")))
                   (unless (member file changed :test #'equal)
                     (bad "an ~a edit names ~a, which the commit did not change" (attr e "op") file))
                   (cond (reason (let ((p (funcall reason-problem reason)))
                                   (when p (bad "an edit's reason: ~a" p))))
                         (t (incf unattributed)))))))))
    (values (nreverse findings) unattributed)))

(defun notes-report (repo &key (window *window*) grammar)
  "Over the notes on REPO's last WINDOW commits: (values NOTES FINDINGS
   UNATTRIBUTED)."
  (let* ((recent (lines (git repo "rev-list" "-n" (princ-to-string window) "HEAD")))
         (noted (mapcar (lambda (l) (second (uiop:split-string l :separator " ")))
                        (lines (git repo "notes" "--ref=edits" "list"))))
         (check (reason-checker repo))
         (notes 0) (findings '()) (unattributed 0))
    (dolist (c recent)
      (when (member c noted :test #'equal)
        (incf notes)
        (multiple-value-bind (f u) (note-findings repo c (edits-of c :repo repo) grammar check)
          (setf findings (append findings f)) (incf unattributed u))))
    (values notes findings unattributed)))

;;; ------------------------------------------------------------ self-test

(defun scratch-repo (tag)
  (let ((repo (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "edit-notes-~a-~d-~d/" tag (get-universal-time)
                                        (random 1000000 (make-random-state t)))
                                (uiop:temporary-directory)))))
    (ensure-directories-exist repo)
    (git repo "init" "-q")
    (git repo "config" "user.name" "check") (git repo "config" "user.email" "check@invalid")
    (git repo "config" "core.hooksPath" (namestring (merge-pathnames "tools/githooks/post-commit-only/" repo)))
    ;; only the post-commit hook, copied in, so the test drives the real one
    (let ((dir (merge-pathnames "tools/githooks/post-commit-only/" repo)))
      (ensure-directories-exist dir)
      (uiop:copy-file (merge-pathnames "tools/githooks/post-commit" (root)) (merge-pathnames "post-commit" dir))
      (harness-os:set-executable (merge-pathnames "post-commit" dir)))
    (git repo "add" "-A") (git repo "commit" "-q" "-m" "hook")
    repo))

(defun put (repo name text)
  (let ((p (merge-pathnames name repo)))
    (ensure-directories-exist p)
    (with-open-file (s p :direction :output :if-exists :supersede) (write-string text s))))

(defun self-test (&key (stream *standard-output*) verbose grammar)
  "Plant edits and notes in throwaway repositories; (values OK MISSES)."
  (let ((misses '()) (a (scratch-repo "a")) (b nil))
    (flet ((want (label got expected)
             (unless (equal got expected)
               (push (format nil "~a: expected ~s, got ~s" label expected got) misses)))
           (head (repo) (string-trim '(#\Newline) (git repo "rev-parse" "HEAD"))))
      (let ((reason-problem (reason-checker a)))
        ;; E1: an edit whose file the commit changes is attached; one whose file it does not stays pending
        (put a "x.lisp" "(defun x () 1)")
        (record-edit :op "replace" :file "x.lisp" :form "defun x" :reason "directive David — plant" :repo a)
        (record-edit :op "add-guard" :file "y.lisp" :form "defun y" :repo a)
        (git a "add" "x.lisp") (git a "commit" "-q" "-m" "x")
        (let ((c1 (head a)))
          (want "E1 the commit holding x.lisp has a note" (and (edits-of c1 :repo a) t) t)
          (want "E1 the note holds the x.lisp edit only"
                (and (search "x.lisp" (edits-of c1 :repo a)) (not (search "y.lisp" (edits-of c1 :repo a))) t) t)
          (want "E1 the y.lisp edit is still pending"
                (and (search "y.lisp" (uiop:read-file-string (journal-path a))) t) t)
          (want "E1 the attached note is clean"
                (note-findings a c1 (edits-of c1 :repo a) grammar reason-problem) nil))
        ;; E2: the pending edit is attached to the commit that changes y.lisp, unattributed and counted
        (put a "y.lisp" "(defun y () 2)") (git a "add" "y.lisp") (git a "commit" "-q" "-m" "y")
        (let ((c2 (head a)))
          (multiple-value-bind (f u) (note-findings a c2 (edits-of c2 :repo a) grammar reason-problem)
            (want "E2 the later commit's note is clean" f nil)
            (want "E2 its edit is counted unattributed" u 1)))
        ;; K1-K3: planted notes the check must refuse
        (put a "z.lisp" "(defun z () 3)") (git a "add" "z.lisp") (git a "commit" "-q" "-m" "z")
        (let* ((c1 (string-trim '(#\Newline) (git a "rev-parse" "HEAD~2")))
               (c3 (head a))
               (note (lambda (commit body)
                       (format nil "<edits xmlns=\"urn:cl-xml-vocabularies:investigation\" commit=\"~a\">~%  ~a~%</edits>~%" commit body))))
          (want "K1 an edit naming a file the commit did not change is found"
                (and (note-findings a c3 (funcall note c3 "<edit op=\"replace\" file=\"x.lisp\" reason=\"directive David\"></edit>")
                                    grammar reason-problem) t) t)
          (want "K2 an edit with a malformed reason is found"
                (and (note-findings a c3 (funcall note c3 "<edit op=\"replace\" file=\"z.lisp\" reason=\"tidying everything\"></edit>")
                                    grammar reason-problem) t) t)
          (want "K3 a note naming another commit is found"
                (and (note-findings a c3 (funcall note c1 "<edit op=\"replace\" file=\"z.lisp\" reason=\"directive David\"></edit>")
                                    grammar reason-problem)
                     (note-findings a c3 (funcall note (make-string 40 :initial-element #\0)
                                                  "<edit op=\"replace\" file=\"z.lisp\" reason=\"directive David\"></edit>")
                                    grammar reason-problem)
                     t) t))
        ;; H3: a note made in another repository survives fetch, notes merge and a --no-ff merge
        (setf b (uiop:ensure-directory-pathname
                 (merge-pathnames (format nil "edit-notes-b-~d-~d/" (get-universal-time) (random 1000000 (make-random-state t)))
                                  (uiop:temporary-directory))))
        (uiop:run-program (list "git" "clone" "-q" (namestring a) (namestring b)) :ignore-error-status t)
        (git b "config" "user.name" "check") (git b "config" "user.email" "check@invalid")
        (git b "config" "core.hooksPath" (namestring (merge-pathnames "tools/githooks/post-commit-only/" a)))
        (git b "checkout" "-q" "-b" "play/w")
        (put b "w.lisp" "(defun w () 4)")
        (record-edit :op "add-body-form" :file "w.lisp" :form "defun w" :reason "directive David — worker" :repo b)
        (git b "add" "w.lisp") (git b "commit" "-q" "-m" "worker")
        (let ((cw (head b)))
          (want "H3 the worker's commit has its note" (and (edits-of cw :repo b) t) t)
          (put a "v.lisp" "(defun v () 5)") (git a "add" "v.lisp") (git a "commit" "-q" "-m" "main moves")
          (git a "fetch" "-q" (namestring b) "play/w:refs/replay/w" "refs/notes/edits:refs/notes/edits-w")
          (git a "notes" "--ref=edits" "merge" "-q" "-s" "cat_sort_uniq" "edits-w")
          (git a "merge" "-q" "--no-ff" "-m" "integration" "refs/replay/w")
          (want "H3 after fetch, notes merge and a merge, the note reads on the worker's commit"
                (and (edits-of cw :repo a) (search "w.lisp" (edits-of cw :repo a)) t) t)
          (want "H3 the worker's commit is in the integration's history"
                (string-trim '(#\Newline) (git a "merge-base" "--is-ancestor" cw "HEAD")) "")
          (want "H3 and the integration's own earlier notes are still there"
                (and (edits-of (string-trim '(#\Newline) (git a "rev-parse" "HEAD^1~3")) :repo a) t) t))))
    (uiop:delete-directory-tree a :validate t :if-does-not-exist :ignore)
    (when b (uiop:delete-directory-tree b :validate t :if-does-not-exist :ignore))
    (dolist (m (reverse misses)) (format stream "~&  FAIL  self-test ~a~%" m))
    (when (and verbose (null misses))
      (format stream "~&  ok    self-test: attached and pending edits, three planted defects, a note across fetch and merge~%"))
    (values (null misses) (reverse misses))))

;;; ------------------------------------------------------------ the suite

(defun check (&key (repo (root)) (stream *standard-output*) verbose)
  "The gate suite: (values PASS FAIL SKIP)."
  (let ((grammar (rng::compile-compact
                  (uiop:read-file-string (merge-pathnames "docs/investigations/edits.rnc" (root))))))
    (multiple-value-bind (ok misses) (self-test :stream stream :verbose verbose :grammar grammar)
      (multiple-value-bind (notes findings unattributed) (notes-report repo :grammar grammar)
        (dolist (f findings) (format stream "~&  FAIL  ~a~%" f))
        (format stream "~&  edit-notes: ~d note~:p on the last ~d commits, ~d finding~:p, ~d unattributed edit~:p (accepted and marked)~%"
                notes *window* (length findings) unattributed)
        (values (+ (if ok 1 0) (if findings 0 1)) (+ (length misses) (length findings)) 0)))))
