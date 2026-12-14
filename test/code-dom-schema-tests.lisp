;;;; test/code-dom-schema-tests.lisp — src/code-dom/code-dom.rnc (written
;;;; from the builder's SOURCE) against the builder's OUTPUT over src/.
;;;; A builder change that renames, adds or restructures a tag turns this
;;;; red; so does a schema that drifts from the builder.
;;;;
;;;;   (code-dom-schema-tests:run)  =>  (:pass N :fail M :failures (...))
;;;;
;;;; Files whose READ was truncated (READ-CODE-FILE warns and skips a line;
;;;; it reads with the live reader, so a package the image lacks truncates
;;;; the file) are counted and excluded, never validated: a truncated
;;;; projection proves nothing either way.

(defpackage #:code-dom-schema-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:run #:*min-validated*))

(in-package #:code-dom-schema-tests)

(defparameter *min-validated* 250
  "Fewer validated files than this means the corpus shrank or truncation
   spread — a vacuous pass, refused.")

(defun here (rel) (asdf:system-relative-pathname :cl-xml-vocabularies rel))

(defun start ()
  (rng::compile-compact (uiop:read-file-string (here "src/code-dom/code-dom.rnc"))))

(defun project (path)
  "(values FILE-ELEMENT READ-WARNINGS)."
  (let ((n 0) file)
    (handler-bind ((warning (lambda (w) (incf n) (muffle-warning w))))
      (setf file (cd:file-to-dom path)))
    (values file n)))

(defun find-node (node pred)
  (if (funcall pred node) node
      (some (lambda (c) (find-node c pred)) (cd:node-children node))))

(defun tagged (tag) (lambda (n) (string= (cd:node-tag n) tag)))

(defun project-text (text)
  "TEXT projected as a file is (FILE-TO-DOM of a scratch copy): the file
   element the schema starts at carries a name and a path, which
   TEXT-TO-DOM's does not."
  (let ((path (merge-pathnames (format nil "code-dom-schema-~36r.lisp" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn (with-open-file (s path :direction :output :if-exists :supersede)
                  (write-string text s))
                (nth-value 0 (project path)))
      (when (probe-file path) (delete-file path)))))

(defun cells (start)
  (let ((ok 0) (truncated 0) (invalid '()))
    ;; Not (here "src/**/*.lisp"): ASDF's unix-namestring parser does not
    ;; make `**' wild, the scan found NOTHING, and only the floor cell
    ;; below noticed (2026-10-05).
    (dolist (f (directory (merge-pathnames
                           (make-pathname :directory '(:relative "src" :wild-inferiors)
                                          :name :wild :type "lisp")
                           (here ""))))
      (multiple-value-bind (file warnings) (project f)
        (cond ((plusp warnings) (incf truncated))
              ((rng:validate start file) (incf ok))
              (t (push (enough-namestring f (here "")) invalid)))))
    (flet ((mutated (fn)
             ;; a fresh projection of records.lisp, mutated as a builder
             ;; drift would, must FAIL
             (let ((file (project (here "src/records/records.lisp"))))
               (funcall fn file)
               (not (rng:validate start file)))))
      (list
       (cons (format nil "every untruncated src file validates (~d ok, ~d truncated)" ok truncated)
             (lambda () (or (null invalid) (list :invalid invalid))))
       (cons (format nil "at least ~d files validated" *min-validated*)
             (lambda () (>= ok *min-validated*)))
       (cons "control: records.lisp validates unmutated"
             (lambda () (rng:validate start (project (here "src/records/records.lisp")))))
       (cons "drift: a renamed tag fails"
             (lambda () (mutated (lambda (f) (setf (cd:node-tag (find-node f (tagged "call"))) "invoke")))))
       (cons "drift: an operator that is not its tag fails"
             (lambda () (mutated (lambda (f)
                                   (let ((n (find-node f (tagged "when"))))
                                     (setf (cdr (assoc "operator" (cd:node-attributes-alist n) :test #'string=)) "WHEN"))))))
       ;; internal record of 2026-11-27: an IF's arguments past the third, each an extra after else
       (cons "an IF of five arguments validates, its extras after else"
             (lambda () (rng:validate start (project-text "(defun f () (if a b c (p1) (p2)))"))))
       (cons "drift: an extra before else fails"
             (lambda () (let* ((file (project-text "(defun f () (if a b c (p1)))"))
                               (node (find-node file (tagged "if"))))
                          ;; test then else extra -> test then extra else
                          (destructuring-bind (test then else extra) (cd:node-children node)
                            (setf (cd:node-children node) (list test then extra else)))
                          (not (rng:validate start file)))))
       (cons "drift: a defun without its body fails"
             (lambda () (mutated (lambda (f)
                                   (let ((d (find-node f (tagged "defun"))))
                                     (setf (cd:node-children d)
                                           (remove-if (tagged "body") (cd:node-children d))))))))))))

(defun run ()
  (let ((pass 0) (failures '()))
    (loop for (name . thunk) in (cells (start))
          for ok = (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))
          do (if (eq ok t) (incf pass) (push (list name ok) failures)))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))
