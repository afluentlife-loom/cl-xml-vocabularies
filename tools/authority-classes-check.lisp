;;;; tools/authority-classes-check.lisp — the gate's (land-time) check that
;;;; the authority controller's GATED CLASSES, the repository's statement of
;;;; them and the rule that points at it agree (internal record of 2026-11-18, decision of 2026-11-18).
;;;;
;;;;   (load "tools/authority-classes-check.lisp")
;;;;   (authority-classes:check)   ; => (values PASS FAIL SKIP)
;;;;
;;;; THREE ARMS. The FILE: data/authority-gated-classes.sexp reads, every
;;;; class has a keyword id, keyword :GOALS and a :TEXT, and no id repeats.
;;;; The POINTER: internal record docs/rules.md's "The authority controller" section names the
;;;; file, and no longer sends the reader to the auto-memory for the
;;;; definition. The CONTROLLER: where ASDF finds cl-authority-controller
;;;; (read only: loaded, asked, never written), the class ids its
;;;; :CLASSES-FUNCTION answers are the file's — every one missing or extra
;;;; FAILS, named; where it is absent the arm is one SKIP, never a pass, so a
;;;; host without the controller cannot report agreement it did not see.
;;;; THE INSTRUMENT PROVES ITSELF FIRST: COMPARE-CLASSES on planted lists.

(defpackage #:authority-classes
  (:use #:cl)
  (:export #:check #:compare-classes #:read-classes))

(in-package #:authority-classes)

(defvar *loaded-from*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (and file (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname file))))
  "The tree this file was loaded from (its tools/ directory's parent).")

(defparameter *file* "data/authority-gated-classes.sexp")

(defparameter *rules-section* "## The authority controller"
  "The heading of the rule in internal record docs/rules.md that must name *FILE*.")

(defun read-classes (root)
  "The table: a plist (:CLASSES ((ID :goals (…) :text \"…\") …) :CONTROLLER (…)
   :VERIFIED-AGAINST (…))."
  (with-open-file (in (merge-pathnames *file* root) :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
      (read in))))

(defun compare-classes (file-ids controller-answer)
  "FILE-IDS: the file's class ids. CONTROLLER-ANSWER: what the controller's
   classes function returned — a list of ids, or of entries whose first
   element is one (a keyword, or a symbol or string compared by name).
   A list of disagreements, one string each; NIL when they agree."
  (flet ((name-of (x)
           (let ((id (if (consp x) (first x) x)))
             (string-upcase (if (symbolp id) (symbol-name id) (princ-to-string id))))))
    (let ((ours (mapcar #'name-of file-ids))
          (theirs (and (listp controller-answer) (mapcar #'name-of controller-answer))))
      (if (not (listp controller-answer))
          (list (format nil "the controller answered ~s, not a list of classes" controller-answer))
          (append
           (mapcar (lambda (c) (format nil "class ~a is in ~a but not the controller's" c *file*))
                   (set-difference ours theirs :test #'string=))
           (mapcar (lambda (c) (format nil "class ~a is the controller's but not in ~a" c *file*))
                   (set-difference theirs ours :test #'string=)))))))

(defun rules-section (root)
  "The text of internal record docs/rules.md's *RULES-SECTION*, up to the next `## ', or NIL."
  (let* ((text (uiop:read-file-string (merge-pathnames "docs/rules.md" root)))
         (start (search *rules-section* text)))
    (and start
         (let ((end (search (format nil "~%## ") text :start2 (1+ start))))
           (subseq text start end)))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun controller-answer (controller)
  "Ask the controller CONTROLLER (the file's :CONTROLLER plist) for its
   classes: (values ANSWER STATE), STATE :absent (ASDF does not find it),
   :error (with ANSWER the message) or :answered."
  (let ((system (getf controller :system)))
    (if (not (asdf:find-system system nil))
        (values nil :absent)
        (handler-case
            (progn
              (load-without-reload:load-without-reload system)
              (let* ((pkg (or (find-package (getf controller :package))
                              (error "~a loads, but no package ~a" system (getf controller :package))))
                     (fn (find-symbol (getf controller :classes-function) pkg)))
                (unless (and fn (fboundp fn))
                  (error "~a defines no ~a:~a — name its classes function in ~a's :classes-function"
                         system (getf controller :package) (getf controller :classes-function) *file*))
                (values (funcall fn) :answered)))
          (error (e) (values (princ-to-string e) :error))))))

(defun check (&key (root (or *loaded-from* (asdf:system-source-directory :cl-xml-vocabularies)))
                   (stream *standard-output*) (controller-answer #'controller-answer))
  "The suite: (values PASS FAIL SKIP). CONTROLLER-ANSWER is how the
   controller is asked (a stand-in in a test)."
  (let ((pass 0) (fail 0) (skip 0))
    (flet ((note (ok fmt &rest args)
             (if ok (incf pass) (incf fail))
             (unless ok (format stream "~&  FAIL  authority-classes: ~?~%" fmt args))))
      ;; the instrument first: planted answers
      (note (null (compare-classes '(:a :b) '(:a :b))) "self-test: an agreeing answer disagreed")
      (note (= 1 (length (compare-classes '(:a :b) '(:a)))) "self-test: a class missing from the controller not found")
      (note (= 1 (length (compare-classes '(:a) '((:a "x") ("B" "y"))))) "self-test: an extra controller class not found")
      (note (= 1 (length (compare-classes '(:a) :a))) "self-test: a non-list answer not refused")
      (let ((table (handler-case (read-classes root) (error (e) (note nil "~a does not read: ~a" *file* e) nil))))
        (when table
          (note t "")
          (let ((classes (getf table :classes)))
            (note (consp classes) "~a has no :classes" *file*)
            (dolist (c classes)
              (note (and (consp c) (keywordp (first c))
                         (let ((g (getf (rest c) :goals))) (and (consp g) (every #'keywordp g)))
                         (stringp (getf (rest c) :text)))
                    "class ~s is not (ID :goals (KEYWORD …) :text \"…\")" c))
            (note (= (length classes) (length (remove-duplicates (mapcar #'first classes))))
                  "a class id repeats in ~a" *file*)
            (let ((section (rules-section root)))
              (note (and section (search *file* section))
                    "internal record docs/rules.md's ~s does not name ~a" *rules-section* *file*)
              (note (and section (not (search "design_authority_controller.md" section)))
                    "internal record docs/rules.md's ~s still sends the reader to the auto-memory for the classes" *rules-section*))
            (multiple-value-bind (answer state) (funcall controller-answer (getf table :controller))
              (ecase state
                (:absent
                 (incf skip)
                 (format stream "~&  authority-classes: ~a not found by ASDF here — the controller arm SKIPPED, not passed~%"
                         (getf (getf table :controller) :system)))
                (:error (note nil "the controller: ~a" answer))
                (:answered
                 (let ((d (compare-classes (mapcar #'first classes) answer)))
                   (note (null d) "~{~a~^; ~}" d)))))))))
    (format stream "~&  authority-classes: ~d pass, ~d fail, ~d skip~%" pass fail skip)
    (values pass fail skip)))
