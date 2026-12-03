;;;; tools/source-parse-parity.lisp — the non-interning parser against the
;;;; CL reader, in a COLD image.
;;;;
;;;; Where the reader can read a file (it interns, so only where every
;;;; package it names exists), each top-level form it reads must end where
;;;; one of source-parse's nodes ends, and each node it did not read must
;;;; be a feature expression it skipped. Kept out of the gate because it
;;;; interns into the image and evaluates each file's DEFPACKAGE.
;;;; Measured 2026-10-02: 514 agree, 0 disagree, 57 the reader refuses.
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --load tools/source-parse-parity.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (ql:quickload '("cl-xml-vocabularies/all" "cl-xml-vocabularies/test"
                  "cl-xml-vocabularies-contrib/web" "cl-xml-vocabularies/source-parse")
                :silent t))
(let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
  (load (merge-pathnames "test/source-parse-tests.lisp" root))
  (multiple-value-bind (agreed refused bad)
      (funcall (find-symbol "RUN-PARITY" "CL-XML-VOCABULARIES/SOURCE-PARSE-TESTS") root)
    (format t "agreed ~D, refused by the reader ~D, disagree ~D~%"
            agreed (length refused) (length bad))
    (dolist (b bad) (format t "  DISAGREE ~S~%" b))
    (uiop:quit (if bad 1 0))))
