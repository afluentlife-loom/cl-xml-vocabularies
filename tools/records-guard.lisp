;;;; tools/records-guard.lisp — run src/records/equality-guard.sch over
;;;; the code DOM of Lisp source files.
;;;;
;;;;   (records-guard:check #p"src/foo.lisp")  => ((id . message) ...)
;;;;   (records-guard:check-tree #p"src/")     => ((file (id . message) ...) ...)
;;;;
;;;; Schematron over code-dom: the code DOM implements nav:, so the
;;;; Schematron pipeline (compiled to XSLT, run on this engine) reads it
;;;; like any document. docs/backlog/development-records.xhtml.

(defpackage #:records-guard
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:sch #:cl-xml-vocabularies/schematron))
  (:export #:check #:check-tree #:*schema*))

(in-package #:records-guard)

(defparameter *schema*
  (asdf:system-relative-pathname :cl-xml-vocabularies "src/records/equality-guard.sch"))

(defvar *compiled* nil)

(defun compiled ()
  (or *compiled* (setf *compiled* (sch:compile-schematron *schema*))))

(defun svrl-reports (svrl)
  "(id . message) for every failed-assert and successful-report in SVRL."
  (let ((acc '()))
    (labels ((walk (n)
               (when (and (eq (nav:node-type n) :element)
                          (member (nav:local-name n) '("failed-assert" "successful-report")
                                  :test #'string=))
                 (push (cons (loop for a in (nav:attributes n)
                                   when (string= (nav:local-name a) "id")
                                     return (nav:string-value a))
                             (string-trim '(#\Space #\Newline) (nav:string-value n)))
                       acc))
               (mapc #'walk (nav:child-nodes n))))
      (walk svrl))
    (nreverse acc)))

(defun check (path)
  "The guard's reports for PATH. REFUSES a file whose read was damaged: a
   guard over what remains would pass by not looking. Until 2026-10-05
   CODE-DOM read with the live reader and truncated a file whenever the
   image lacked one of its packages (20 of 309 src files); it now reads
   lexically and warns only when the TEXT is damaged (unbalanced parens),
   which is still a reason to refuse."
  (let ((truncations '()) doc)
    (handler-bind ((warning (lambda (w) (push (princ-to-string w) truncations)
                              (muffle-warning w))))
      (setf doc (cd:file-document path)))
    (when truncations
      (error "records-guard: ~a: the source text is damaged (~d read warning~:p, ~
              first: ~a) — the code DOM would not be the whole file"
             path (length truncations) (car (last truncations))))
    (svrl-reports (sch:validate (compiled) doc))))

(defun check-tree (dir)
  (loop for f in (directory (merge-pathnames "**/*.lisp" dir))
        for r = (check f)
        when r collect (cons (enough-namestring f dir) r)))
