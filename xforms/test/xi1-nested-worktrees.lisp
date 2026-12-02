;;;; xforms/test/xi1-nested-worktrees.lisp — XI1 (issue #13): the separation
;;;; guard's rule 2 counts only THIS checkout's systems.
;;;;
;;;; sm: walks every .asd under the root, and a checkout may hold others — a
;;;; git worktree under .claude/worktrees/ (a .git FILE pointing elsewhere), a
;;;; clone (a .git directory). Their xforms/ copies are theirs, not this
;;;; checkout's components, and rule 2 read each as :OUTSIDE-XFORMS: measured
;;;; 2026-10-19 with one planted worktree holding an xforms/ copy, 30
;;;; violations on a clean tree. The pins run the guard over a tree written
;;;; here, so they hold on any machine, nested worktrees or none.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xi1-xforms-asd+
  "(asdf:defsystem #:cl-xml-vocabularies-xforms
  :components ((:module \"src\" :components ((:file \"a\")))))
"
  "An XForms system whose one component lies under its own xforms/.")

(defparameter +xi1-stray-asd+
  "(asdf:defsystem #:cl-xml-vocabularies-xforms/stray
  :components ((:file \"b\")))
"
  "An XForms system of the checkout itself whose component lies OUTSIDE
   xforms/ — the violation rule 2 exists to see.")

(defun xi1-write (root rel text)
  (let ((path (merge-pathnames rel root)))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string text s))
    path))

(defun xi1-plant-xforms (root dir)
  "An xforms/ copy under DIR of ROOT: the .asd and its one component."
  (xi1-write root (concatenate 'string dir "xforms/cl-xml-vocabularies-xforms.asd")
             +xi1-xforms-asd+)
  (xi1-write root (concatenate 'string dir "xforms/src/a.lisp") "(in-package #:cl-user)
"))

(defun xi1-plant-tree (root &key stray)
  "ROOT as a checkout (its own .git file, as a worktree's is) with its
   xforms/, a nested git WORKTREE and a nested CLONE each holding an xforms/
   copy, and with STRAY an XForms system of ROOT's own outside xforms/."
  (xi1-write root ".git" "gitdir: /nonexistent/.git/worktrees/xi1-root
")
  (xi1-plant-xforms root "")
  (xi1-write root ".claude/worktrees/w/.git" "gitdir: /nonexistent/.git/worktrees/w
")
  (xi1-plant-xforms root ".claude/worktrees/w/")
  (ensure-directories-exist (merge-pathnames "vendor/clone/.git/" root))
  (xi1-plant-xforms root "vendor/clone/")
  (when stray
    (xi1-write root "stray/stray.asd" +xi1-stray-asd+)
    (xi1-write root "stray/b.lisp" "(in-package #:cl-user)
")))

(defun xi1-raw-systems ()
  "sm:'s table as MAP-TREE left it, before OWN-SYSTEMS."
  (symbol-value (find-symbol "*SYSTEMS*" "SOURCE-MAP")))

(defun xi1-with-tree (stray fn)
  "Call FN on the truename of a fresh planted tree; delete the tree after."
  (let ((dir (merge-pathnames (format nil "intel-x8-xi1-~36r/" (random (expt 36 8)))
                              (uiop:temporary-directory))))
    (unwind-protect
         (progn (xi1-plant-tree dir :stray stray)
                (funcall fn (truename dir)))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun xi1-check (name expected thunk &key (test #'equal))
  "One cell: CHECK NAME's EXPECTED against THUNK's value, a cell that raises
   counted as that cell's failure, never the run's."
  (handler-case (check name expected (funcall thunk) :test test)
    (error (e) (check (format nil "~a (raised: ~a)" name e) t nil))))

(defun test-xquery-reader-xi1-nested-worktrees ()
  "XI1 (issue #13, 2026-10-19): rule 2 excludes a nested checkout's systems
   and still sees a stray component of the checkout's own."
  (format t "~%--- XI1: the separation guard and nested worktrees (issue #13) ---~%")
  (handler-case
      (xi1-with-tree
       nil
       (lambda (root)
         (flet ((in (rel) (merge-pathnames rel root)))
           (xi1-check "xi1 a file of the checkout itself is no nested checkout's" nil
                      (lambda () (nested-checkout (in "xforms/src/a.lisp") root)))
           (xi1-check "xi1 a file in a nested git worktree (a .git file) is that worktree's"
                      (namestring (in ".claude/worktrees/w/"))
                      (lambda () (namestring (nested-checkout
                                              (in ".claude/worktrees/w/xforms/src/a.lisp") root))))
           (xi1-check "xi1 a file in a nested clone (a .git directory) is that clone's"
                      (namestring (in "vendor/clone/"))
                      (lambda () (namestring (nested-checkout
                                              (in "vendor/clone/xforms/src/a.lisp") root))))
           (let ((own (handler-case (map-systems root) (error () :unmapped))))
             (xi1-check "xi1 the plant is live: sm: reads all three xforms/ copies" 3
                        (lambda () (count "cl-xml-vocabularies-xforms" (xi1-raw-systems)
                                          :key #'car :test #'string=)))
             (xi1-check "xi1 the raw table, unfiltered, reads the copies :OUTSIDE-XFORMS (the #13 red)"
                        '(:outside-xforms :outside-xforms)
                        (lambda () (mapcar #'third (rule-2-violations (xi1-raw-systems) :root root))))
             (xi1-check "xi1 the checkout's own systems: one XForms system, its own" 1
                        (lambda () (count "cl-xml-vocabularies-xforms" own
                                          :key #'car :test #'string=)))
             (xi1-check "xi1 rule 2 is green with nested worktrees holding xforms/ copies" nil
                        (lambda () (rule-2-violations own :root root)))))))
    (error (e) (check (format nil "xi1 the nested-worktree tree was planted (~a)" e) t nil)))
  (handler-case
      (xi1-with-tree
       t
       (lambda (root)
         (xi1-check "xi1 rule 2 still sees a REAL component of the checkout outside xforms/"
                    '(("cl-xml-vocabularies-xforms/stray" "stray/b.lisp" :outside-xforms))
                    (lambda () (rule-2-violations (map-systems root) :root root)))))
    (error (e) (check (format nil "xi1 the stray-component tree was planted (~a)" e) t nil))))
