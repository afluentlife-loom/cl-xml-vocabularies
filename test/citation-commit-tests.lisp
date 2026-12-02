;;;; test/citation-commit-tests.lisp — the commit-time backstop
;;;; (tools/citation-commit-check.lisp) in a THROWAWAY git repository: the
;;;; marker cl-xml-vocabularies.asd, the two citation schemas, a source
;;;; file or two, real commits, a real merge. Never this repository.
;;;;
;;;;   unrelated   nothing cited staged: allowed, silent
;;;;   worse       a citation moved out of its definition: refused, the
;;;;               rule's rise and the repair message named
;;;;   repair      the citation put back: allowed
;;;;   moved       a failing citation moved between two staged files:
;;;;               summed, so allowed
;;;;   merge       a merge bringing in the other side's (gated) failure:
;;;;               baseline per file is the larger side, so allowed — and
;;;;               the same staged result as a plain commit is refused
;;;;   skipped     a file in src/spec-cohesion/: not judged
;;;;   unresolved  a § the cited document lacks: refused

(defpackage #:citation-commit-tests
  (:use #:cl)
  (:local-nicknames (#:ht #:citation-hook-tests))
  (:export #:check))

(in-package #:citation-commit-tests)

(defun git (root &rest args)
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output :string :ignore-error-status t)
    (unless (zerop code) (error "git ~{~A~^ ~}: ~A" args err))
    out))

(defun put (root rel text)
  (let ((file (merge-pathnames rel root)))
    (ensure-directories-exist file)
    (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))))

(defun run-check (root)
  "(values ALLOWED-P OUTPUT)."
  (let* ((out (make-string-output-stream))
         (ok (citation-commit-check:check :root root :stream out)))
    (values ok (get-output-stream-string out))))

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let ((pass 0) (fail 0)
        (root (ht::make-root)))
    (flet ((note (ok label output)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;ok  ~] ~A~@[~%        ~A~]~%" ok label
                       (and output (plusp (length output)) (substitute #\Space #\Newline output))))))
      (unwind-protect
           (progn
             (git root "init" "-q" "-b" "main")
             (git root "config" "user.email" "test@example.invalid")
             (git root "config" "user.name" "citation-commit-tests")
             (put root "src/a.lisp" ht::+doc-cite+)
             (put root "src/b.lisp" ht::+plain+)
             (git root "add" "-A") (git root "commit" "-q" "-m" "baseline")
             ;; unrelated
             (put root "notes.txt" "a note")
             (git root "add" "notes.txt")
             (multiple-value-bind (ok out) (run-check root)
               (note (and ok (string= out "")) "nothing cited staged: allowed, silent" out))
             (git root "commit" "-q" "-m" "notes")
             ;; worse
             (put root "src/a.lisp" ht::+detached+)
             (git root "add" "src/a.lisp")
             (multiple-value-bind (ok out) (run-check root)
               (note (and (not ok) (search "attached: 0 → 1" out) (search "NEW src/a.lisp attached" out)
                          (search "Move it into the docstring" out))
                     "a citation moved out of its definition: refused, the repair named" out))
             (git root "commit" "-q" "--no-verify" "-m" "worse, past the hook")
             ;; repair
             (put root "src/a.lisp" ht::+doc-cite+)
             (git root "add" "src/a.lisp")
             (multiple-value-bind (ok out) (run-check root)
               (note (and ok (search "no rule rises" out)) "the citation put back: allowed" out))
             (git root "reset" "-q" "--hard")
             ;; moved: HEAD has the failure in a.lisp; stage it in b.lisp instead
             (put root "src/a.lisp" ht::+plain+)
             (put root "src/b.lisp" ht::+detached+)
             (git root "add" "src/a.lisp" "src/b.lisp")
             (multiple-value-bind (ok out) (run-check root)
               (note ok "a failing citation moved between two staged files: allowed" out))
             (git root "reset" "-q" "--hard")
             ;; merge: a side branch adds a file with a (gated) failure
             (git root "checkout" "-q" "-b" "side")
             (put root "src/c.lisp" ht::+detached+)
             (git root "add" "src/c.lisp") (git root "commit" "-q" "--no-verify" "-m" "side")
             (git root "checkout" "-q" "main")
             (put root "notes.txt" "another note")
             (git root "commit" "-q" "-am" "main moves on")
             (git root "merge" "-q" "--no-commit" "--no-ff" "side")
             (multiple-value-bind (ok out) (run-check root)
               (note ok "a merge bringing in the other side's failure: allowed" out))
             (git root "merge" "--abort")
             (put root "src/c.lisp" ht::+detached+)
             (git root "add" "src/c.lisp")
             (multiple-value-bind (ok out) (run-check root)
               (note (not ok) "the same file committed plainly: refused" out))
             (git root "reset" "-q" "--hard")
             ;; spec-cohesion's own directory quotes citations as examples:
             ;; the commit, like the edit and the gate, does not judge it
             (put root "src/spec-cohesion/x.lisp" ht::+detached+)
             (git root "add" "src/spec-cohesion/x.lisp")
             (multiple-value-bind (ok out) (run-check root)
               (note (and ok (string= out "")) "a file in spec-cohesion's own directory: not judged" out))
             (git root "reset" "-q" "--hard")
             ;; a § the cited document lacks, staged
             (put root "src/a.lisp" ht::+ghost+)
             (git root "add" "src/a.lisp")
             (multiple-value-bind (ok out) (run-check root)
               (note (and (not ok) (search "unresolved-section: 0 → 1" out) (search "§99.9" out))
                     "a section the document lacks: refused" out)))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
    (format t "~&  citation commit check: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
