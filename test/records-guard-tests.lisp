;;;; test/records-guard-tests.lisp — src/records/equality-guard.sch over
;;;; fixtures whose expected reports are written in their headers, plus
;;;; the files that define records today.
;;;;
;;;;   (records-guard-tests:run)  =>  (:pass N :fail M :failures (...))

;; The guard's runner, before this file's package reads RECORDS-GUARD:CHECK
;; (a gate child loads only this file).
(unless (find-package "RECORDS-GUARD")
  (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/records-guard.lisp")))

(defpackage #:records-guard-tests
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:cd #:cl-xml-vocabularies/code-dom))
  (:export #:run))

(in-package #:records-guard-tests)

(defun here (rel) (asdf:system-relative-pathname :cl-xml-vocabularies rel))

(defun id-counts (reports)
  (let ((counts '()))
    (dolist (r reports) (incf (getf counts (intern (string-upcase (car r)) :keyword) 0)))
    counts))

(defun cells ()
  (let ((violating (records-guard:check (here "test/records-guard/violating.lisp"))))
    (list
     (cons "file-document is a document over the file"
           (lambda () (let ((d (cd:file-document (here "test/records-guard/clean.lisp"))))
                        (and (eq :document (nav:node-type d))
                             (string= "file" (nav:local-name (nav:document-element d)))))))
     (cons "violating: equalp-call x2"
           (lambda () (eql 2 (getf (id-counts violating) :equalp-call))))
     (cons "violating: equalp-designator x3"
           (lambda () (eql 3 (getf (id-counts violating) :equalp-designator))))
     (cons "violating: equalp-table x1"
           (lambda () (eql 1 (getf (id-counts violating) :equalp-table))))
     (cons "violating: copy-structure x1"
           (lambda () (eql 1 (getf (id-counts violating) :copy-structure))))
     (cons "violating: seven reports, none from the docstring (X6)"
           (lambda () (and (= 7 (length violating))
                           (notany (lambda (r) (search "X6" (cdr r))) violating))))
     (cons "violating: reports name their defun"
           (lambda () (every (lambda (n) (some (lambda (r) (search n (cdr r))) violating))
                             '("X1" "X2" "X3" "X4" "X5" "X7"))))
     (cons "clean: no report"
           (lambda () (null (records-guard:check (here "test/records-guard/clean.lisp")))))
     (cons "not opted in: no report"
           (lambda () (null (records-guard:check (here "test/records-guard/not-opted.lisp")))))
     (cons "records.lisp: no report"
           (lambda () (null (records-guard:check (here "src/records/records.lisp")))))
     (cons "src/dom/piece.lisp (defines PIECE-DOCUMENT): no report"
           (lambda () (null (records-guard:check (here "src/dom/piece.lisp")))))
     (cons "records-equivalence.lisp: no report"
           (lambda () (null (records-guard:check (here "test/records-equivalence.lisp"))))))))

(defun run ()
  (let ((pass 0) (failures '()))
    (loop for (name . thunk) in (cells)
          for ok = (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))
          do (if (and ok (not (and (consp ok) (eq (car ok) :error))))
                 (incf pass)
                 (push (list name ok) failures)))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))
