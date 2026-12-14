;;;; tools/fn40-examples.lisp — F&O 4.0's own worked examples as a tracked
;;;; artefact, and the reader the pins use.
;;;;
;;;;   (fn40-examples:regenerate)   specs/functions-and-operators-40.xml
;;;;                                  | (spec-queries:spec-document :fn-40 :form :raw)
;;;;                                  | tools/fn40-examples.xsl
;;;;                                  v
;;;;                                test/fn40-examples.xml   (TRACKED)
;;;;   (fn40-examples:fresh-p)      is the tracked file what the draft and
;;;;                                the stylesheet give today? GATED: the
;;;;                                fn40 suite's currency cell
;;;;                                (FN40-CHECK::CHECK-ARTEFACT-CURRENT,
;;;;                                decision of 2026-11-11, internal record of 2026-11-12) is red when not
;;;;   (fn40-examples:examples "func-parse-uri")
;;;;                                => ((EXPRESSION . RESULT) …), read from
;;;;                                the TRACKED file, never from the draft
;;;;
;;;; WHY AN ARTEFACT AND NOT A LIST IN A TEST. A pin typed from the draft
;;;; asserts the typist. These are the draft's <pre> elements' string
;;;; values, extracted by a stylesheet that interprets nothing, so a pin
;;;; on fn:parse-uri is checkable against the document in both directions:
;;;; regenerate and diff. tools/fn40-check.lisp reads them as cells.
;;;;
;;;; The engine must be loaded (cl-xml-vocabularies/impl): the extraction
;;;; is run by this engine's own XSLT, as tools/xlink-examples.sh does.

(defpackage #:fn40-examples
  (:use #:cl)
  (:export #:regenerate #:fresh-p #:examples #:functions #:artefact-pathname))

(in-package #:fn40-examples)

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))
(defun artefact-pathname () (merge-pathnames "test/fn40-examples.xml" (root)))

(defun extract ()
  "The artefact's text, extracted now from the tracked draft — read through
   tools/spec-queries.lisp (SPEC-DOCUMENT :fn-40 :raw, the tracked file as
   parsed, cached there), the one door to the drafts (decision of 2026-11-11,
   internal record of 2026-11-12: the same 296,349 characters as a parse by path)."
  (let ((nav (find-package "CL-XML-VOCABULARIES/DOM"))
        (xslt (find-package "CL-XML-VOCABULARIES/XSLT")))
    (unless (and nav xslt) (error "fn40-examples: the engine is not loaded"))
    (unless (find-package "SPEC-QUERIES")
      (load (merge-pathnames "tools/spec-queries.lisp" (root))))
    (funcall (find-symbol "TRANSFORM-TO-STRING" xslt)
             (funcall (find-symbol "PARSE-FILE-WITH-BASE-URI" nav)
                      (merge-pathnames "tools/fn40-examples.xsl" (root)))
             (funcall (find-symbol "SPEC-DOCUMENT" "SPEC-QUERIES") :fn-40 :form :raw))))

(defun regenerate ()
  (let ((text (extract)))
    (with-open-file (out (artefact-pathname) :direction :output :if-exists :supersede
                                             :external-format :utf-8)
      (write-string text out))
    (format nil "~d characters written to ~a" (length text) (artefact-pathname))))

(defun fresh-p ()
  (and (probe-file (artefact-pathname))
       (string= (extract) (uiop:read-file-string (artefact-pathname) :external-format :utf-8))))

(defvar *parsed* nil "The tracked artefact, parsed once: (PATHNAME WRITE-DATE . DOCUMENT).")

(defun document ()
  (let* ((path (artefact-pathname)) (date (file-write-date path)))
    (unless (and *parsed* (equal (first *parsed*) path) (eql (second *parsed*) date))
      (setf *parsed*
            (list* path date
                   (funcall (find-symbol "PARSE-FILE-WITH-BASE-URI" "CL-XML-VOCABULARIES/DOM") path))))
    (cddr *parsed*)))

(defun %children (node local)
  (let ((nav (find-package "CL-XML-VOCABULARIES/DOM")))
    (remove-if-not (lambda (c) (and (eq (funcall (find-symbol "NODE-TYPE" nav) c) :element)
                                    (equal (funcall (find-symbol "LOCAL-NAME" nav) c) local)))
                   (funcall (find-symbol "CHILD-NODES" nav) node))))

(defun %attribute (node name)
  (let ((nav (find-package "CL-XML-VOCABULARIES/DOM")))
    (loop for a in (funcall (find-symbol "ATTRIBUTES" nav) node)
          when (equal (funcall (find-symbol "LOCAL-NAME" nav) a) name)
            return (funcall (find-symbol "STRING-VALUE" nav) a))))

(defun functions ()
  "((ANCHOR NAME ROWS EXAMPLES) …) for every function the artefact holds."
  (let ((top (first (%children (document) "fn40-examples"))))
    (loop for f in (%children top "function")
          collect (list (%attribute f "anchor") (%attribute f "name")
                        (parse-integer (%attribute f "rows"))
                        (parse-integer (%attribute f "examples"))))))

(defun examples (anchor)
  "The examples of the function section ANCHOR (`func-parse-uri'), in the
   draft's order, each (EXPRESSION . RESULT), both strings as the draft
   prints them — but RESULT is the list (:PROSE TEXT) for an example
   whose Result cell is prose (`Raises error FOJS0010.')."
  (let* ((nav (find-package "CL-XML-VOCABULARIES/DOM"))
         (string-value (find-symbol "STRING-VALUE" nav))
         (top (first (%children (document) "fn40-examples")))
         (f (find anchor (%children top "function") :key (lambda (f) (%attribute f "anchor"))
                                                      :test #'equal)))
    (loop for e in (and f (%children f "example"))
          collect (let* ((result (first (%children e "result")))
                         (prose (%attribute result "prose")))
                    (cons (funcall string-value (first (%children e "expression")))
                          (if prose
                              (list :prose prose)
                              (funcall string-value result)))))))
