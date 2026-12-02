;;;; test/changeset/tests.lisp — definition-level changesets (tools/changeset.lisp)
;;;; on a throwaway repository with TWO WORKTREES: "theirs" (the main
;;;; checkout) and "ours" (a git worktree), sharing one object store as two
;;;; sessions here do. Known cells first: a changed, an added and a removed
;;;; definition, a non-Lisp file, a comment-only edit on our side (tokens
;;;; equal: no conflict), an unrelated change of ours that must survive, a
;;;; real conflict, a literate-managed file, and a snapshot of uncommitted
;;;; work resolved from the OTHER worktree.

(defpackage #:changeset-tests
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom))
  (:export #:run))

(in-package #:changeset-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[x~;+~]  ~a~@[ — ~a~]~%" ok label (unless ok detail)))

(defun sh-git (dir &rest args)
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring dir) "-c" "user.name=changeset test" "-c" "user.email=test@example.invalid" args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (unless (zerop code) (error "git ~{~a~^ ~} failed" args))
    (string-trim '(#\Newline) out)))

(defun put (dir path text)
  (let ((f (merge-pathnames path dir)))
    (ensure-directories-exist f)
    (with-open-file (o f :direction :output :if-exists :supersede) (write-string text o))))

(defun commit (dir message) (sh-git dir "add" "-A") (sh-git dir "commit" "-q" "-m" message) (sh-git dir "rev-parse" "HEAD"))

(defun kinds (changes) (mapcar (lambda (c) (list (getf c :kind) (or (getf c :pointer) (getf c :file)) (getf c :anchor))) changes))

(defun actions (plan) (mapcar (lambda (s) (list (getf s :action) (or (getf s :pointer) (getf s :file)))) plan))

(defun message-checks ()
  "The trial's asks (narrative changesets-2026-10): a COMPACT message that
   expands, verified, to the whole changeset (no unverifiable abbreviated
   entry); per-definition DIGESTS a receiver without the commit could check;
   planning from the RECEIVER's merge base with every step marked in-message
   or INCIDENTAL; and the conflict path. Base B: f, k. T1 adds z; T2 changes
   f. The message is T1 → T2; receivers branch from B, so z is incidental."
  (format t "~&--- the message: compact, verified, marked ---~%")
  (let* ((top (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "changeset-msg-~36r/" (random (expt 36 8))) (uiop:temporary-directory))))
         (main (merge-pathnames "main/" top)) (recv (merge-pathnames "recv/" top)) (clash (merge-pathnames "clash/" top)))
    (ensure-directories-exist main)
    (unwind-protect
         (let* ((b (progn (sh-git main "init" "-q" "-b" "main")
                          (put main "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 1)~%~%(defun k () :k)~%"))
                          (commit main "B")))
                (t1 (progn (put main "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 1)~%~%(defun k () :k)~%~%(defun z () :z)~%"))
                           (commit main "T1: z")))
                (t2 (progn (put main "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 2)~%~%(defun k () :k)~%~%(defun z () :z)~%"))
                           (commit main "T2: f")))
                (rev-uri:*extra-repositories* (list (cons "q" (namestring main))))
                (msg (changeset:message t1 t2 :repo "q")))
           (check "the compact message: two commits, the paths, one digest — under 500 bytes"
                  (and (< (length msg) 500) (search "digest=\"" msg)) (format nil "~d bytes" (length msg)))
           (multiple-value-bind (sent mb th) (changeset:expand msg)
             (declare (ignore mb th))
             (check "… which EXPANDS, verified, to exactly the changeset it names"
                    (equal (kinds sent) '((:changed "function(p::f)" nil))) (format nil "~s" (kinds sent)))
             (let ((c (first sent)))
               (check "… each side carries its definition's TEXT digest — checkable against a copy"
                      (and (equal (second (getf c :theirs-digest))
                                  (rev-uri::%md5 (rev-uri:resolve (format nil "rev:q@~a/f.lisp#function(p::f)" (subseq t2 0 8)))))
                           (equal (second (getf c :base-digest))
                                  (rev-uri::%md5 (rev-uri:resolve (format nil "rev:q@~a/f.lisp#function(p::f)" (subseq t1 0 8)))))))))
           (let* ((at (+ (search "digest=\"" msg) 8))
                  (tampered (concatenate 'string (subseq msg 0 at) (if (char= (char msg at) #\0) "1" "0") (subseq msg (1+ at)))))
             (check "a message whose digest does not match what it expands to is REFUSED"
                    (handler-case (progn (changeset:expand tampered) nil) (rev-uri:rev-error () t))))
           ;; receivers branch from B — behind the message's base T1
           (sh-git main "worktree" "add" "-q" "-b" "recv" (namestring recv) b)
           (multiple-value-bind (plan mb) (changeset:receive msg recv)
             (check "receive plans from the RECEIVER's merge base (B), not the message's (T1)"
                    (string= mb b))
             (check "… f is the message's (take), z is INCIDENTAL (take, marked so)"
                    (equal (mapcar (lambda (s) (list (getf s :action) (getf s :pointer) (getf s :in-message))) plan)
                           '((:take "function(p::f)" t) (:take "function(p::z)" nil)))
                    (format nil "~s" (mapcar (lambda (s) (list (getf s :action) (getf s :pointer) (getf s :in-message))) plan))))
           ;; the CONFLICT path: a receiver that edited f itself
           (sh-git main "worktree" "add" "-q" "-b" "clash" (namestring clash) b)
           (put clash "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 3)~%~%(defun k () :k)~%"))
           (commit clash "clash: f")
           (let ((plan (changeset:receive msg clash)))
             (check "the one-line rollup counts the message's steps and the incidental ones apart"
                    (equal (changeset:plan-rollup plan) "in-message: 1 conflict; incidental: 1 take")
                    (changeset:plan-rollup plan))
             (check "a receiver that changed f: the message's f is a CONFLICT, z still an incidental take"
                    (equal (mapcar (lambda (s) (list (getf s :action) (getf s :pointer) (getf s :in-message))) plan)
                           '((:conflict "function(p::f)" t) (:take "function(p::z)" nil)))
                    (format nil "~s" (mapcar (lambda (s) (list (getf s :action) (getf s :pointer) (getf s :in-message))) plan)))))
      (ignore-errors (uiop:delete-directory-tree top :validate t)))))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (format t "~&--- changesets: two worktrees, one object store ---~%")
  (let* ((top (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "changeset-~36r/" (random (expt 36 8))) (uiop:temporary-directory))))
         (theirs-dir (merge-pathnames "theirs/" top))
         (ours-dir (merge-pathnames "ours/" top)))
    (ensure-directories-exist theirs-dir)
    (unwind-protect
         (let* ((base (progn (sh-git theirs-dir "init" "-q" "-b" "main")
                             (put theirs-dir "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 1)~%~%(defun h () :h)~%~%(defun k () :k)~%"))
                             (put theirs-dir "notes.txt" "a")
                             (commit theirs-dir "base")))
                (rev-uri:*extra-repositories* (list (cons "cs" (namestring theirs-dir)))))
           ;; OURS: a worktree from base — an unrelated change (k), and a
           ;; COMMENT inside f (its tokens stay base's)
           (sh-git theirs-dir "worktree" "add" "-q" "-b" "ours" (namestring ours-dir) base)
           (put ours-dir "f.lisp" (format nil "(in-package #:p)~%~%(defun f ()~%  ;; one, as ever~%  1)~%~%(defun h () :h)~%~%(defun k () :k2)~%"))
           (commit ours-dir "ours: k, a comment in f")
           ;; THEIRS: f changed, g added after f, h removed, notes changed
           (put theirs-dir "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 2)~%~%(defun g () :g)~%~%(defun k () :k)~%"))
           (put theirs-dir "notes.txt" "b")
           (let ((theirs (commit theirs-dir "theirs: f g -h notes")))
             (multiple-value-bind (changes b th) (changeset:changeset base theirs :repo "cs")
               (check "the changeset: f changed, g added after f, h removed, notes.txt a file — exactly"
                      (equal (kinds changes)
                             '((:changed "function(p::f)" nil) (:added "function(p::g)" "function(p::f)")
                               (:removed "function(p::h)" nil) (:file "notes.txt" nil)))
                      (format nil "~s" (kinds changes)))
               (let* ((text (changeset:render changes b th :repo "cs"))
                      (doc (dom:parse-xml (coerce (subseq text (search "<changeset" text)) '(simple-array character (*)))))
                      (hrefs (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
                                       "//@Q{http://www.w3.org/1999/xlink}href ! string(.)"
                                       :environment (cl-xml-vocabularies/eval:make-environment :context-item doc))))
                               (if (listp v) v (list v))))
                      (unresolved (remove-if (lambda (h) (ignore-errors (rev-uri:resolve h))) hrefs)))
                 (check "the message: every locator is a revision URI that resolves (from any worktree)"
                        (and (null unresolved) (>= (length hrefs) 6)) (format nil "~d of ~d: ~a" (length unresolved) (length hrefs) (first unresolved)))
                 (check "the message is valid XLink (cl-xml-vocabularies/xlink)"
                        (null (cl-xml-vocabularies/xlink:xlink-violations-in-tree
                               (find :element (dom:child-nodes doc) :key #'dom:node-type)))))
               (let ((plan (changeset:merge-plan changes b th ours-dir :repo "cs")))
                 (check "the plan: take f (ours only commented it), take g, take h's removal, note notes.txt"
                        (equal (actions plan) '((:take "function(p::f)") (:take "function(p::g)") (:take "function(p::h)") (:note "notes.txt")))
                        (format nil "~s" (actions plan)))
                 (multiple-value-bind (applied failed) (changeset:apply-plan plan th ours-dir :repo "cs")
                   (let ((ours (uiop:read-file-string (merge-pathnames "f.lisp" ours-dir))))
                     (check "applied by identity: three steps, none failed" (and (= 3 (length applied)) (null failed)))
                     ;; g IMMEDIATELY after f — before our k: "after f" alone
                     ;; also holds when g is merely appended (falsified: an
                     ;; ignored anchor passed the weaker check)
                     (check "… f is theirs, g follows f (before k), h is gone, and OUR k survives"
                            (and (search "(defun f () 2)" ours) (< (search "(defun f () 2)" ours) (search "(defun g () :g)" ours))
                                 (< (search "(defun g () :g)" ours) (search "(defun k () :k2)" ours))
                                 (not (search "(defun h" ours)) (search "(defun k () :k2)" ours))
                            ours)))
                 (check "planned again: everything already there"
                        (equal (remove :note (mapcar #'first (actions (changeset:merge-plan changes b th ours-dir :repo "cs"))))
                               '(:already :already :already))))
               ;; a REAL conflict: a second worktree that changed f itself
               (let ((conflict-dir (merge-pathnames "conflict/" top)))
                 (sh-git theirs-dir "worktree" "add" "-q" "-b" "conflict" (namestring conflict-dir) base)
                 (put conflict-dir "f.lisp" (format nil "(in-package #:p)~%~%(defun f () 3)~%~%(defun h () :h)~%~%(defun k () :k)~%"))
                 (commit conflict-dir "conflict: f")
                 (let ((plan (changeset:merge-plan changes b th conflict-dir :repo "cs")))
                   (check "both changed f: a CONFLICT naming one definition; g and h still take"
                          (equal (actions plan) '((:conflict "function(p::f)") (:take "function(p::g)") (:take "function(p::h)") (:note "notes.txt")))
                          (format nil "~s" (actions plan)))
                   (changeset:apply-plan plan th conflict-dir :repo "cs")
                   (check "… and applying leaves the conflicting f as ours wrote it"
                          (search "(defun f () 3)" (uiop:read-file-string (merge-pathnames "f.lisp" conflict-dir)))))
                 ;; literate-managed: refused
                 (put conflict-dir "f.xhtml" "<html/>")
                 (check "a literate-managed file is refused (its source is the .xhtml)"
                        (every (lambda (s) (member (getf s :action) '(:refused :note)))
                               (changeset:merge-plan changes b th conflict-dir :repo "cs"))))
               ;; SNAPSHOT: uncommitted work in OURS, resolved from THEIRS
               (commit ours-dir "ours: theirs merged by identity")
               (let* ((s (uiop:read-file-string (merge-pathnames "f.lisp" ours-dir))) (i (search "(defun k () :k2)" s)))
                 (put ours-dir "f.lisp" (concatenate 'string (subseq s 0 i) "(defun k () :k3)" (subseq s (+ i (length "(defun k () :k2)"))))))
               (let ((snap (changeset:snapshot ours-dir)))
                 (check "snapshot: uncommitted work becomes a commit no ref points at"
                        (and snap (= 40 (length snap))
                             (not (search snap (sh-git theirs-dir "for-each-ref" "--format=%(objectname)")))))
                 (check "… resolvable from the OTHER worktree by typed identity"
                        (search ":k3" (or (ignore-errors (rev-uri:resolve (format nil "rev:cs@~a/f.lisp#function(p::k)" (subseq snap 0 12)))) "")))
                 (check "… and a changeset against it names exactly what is uncommitted"
                        (handler-case
                            (equal (kinds (changeset:changeset (sh-git ours-dir "rev-parse" "HEAD") snap :repo "cs"))
                                   '((:changed "function(p::k)" nil)))
                          (error () nil)))))))
      (ignore-errors (uiop:delete-directory-tree top :validate t))))
  (handler-case (message-checks)
    (error (e) (check "message checks ran" nil (princ-to-string e))))
  (format t "~&  changeset: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
