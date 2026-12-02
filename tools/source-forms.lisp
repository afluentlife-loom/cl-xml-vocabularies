;;;; source-forms.lisp — the body-form substrate (Phase 0).
;;;;
;;;; design-boundary-membrane-instruments.md Phase 0: "expose
;;;; definition -> canonical AST as a queryable layer beside the call
;;;; graph." Both membrane instruments (boundary-audit, derivation-clones)
;;;; consume this instead of each re-reading src/.
;;;;
;;;; Reads via the LENIENT READER (lenient-reader / lr), not the CL
;;;; reader — so it is LOAD-INDEPENDENT and FAULT-TOLERANT: `pkg:sym` is
;;;; a token whose package is a string, an unloaded system is no
;;;; obstacle, and a malformed region resyncs at the next top-level form
;;;; instead of dropping the file. This closed the silent coverage gap
;;;; where the CL-reader path saw only loaded code (it was blind to
;;;; 27/32 defuns in a transforms file whose system wasn't loaded).
;;;;
;;;; A DEF is a plist: :name (upcased string) :package (declared
;;;; in-package name string) :lambda-list :body (lenient token trees)
;;;; :file. Atoms in the trees are STOKs (symbol tokens) or CL strings.
;;;; defmethod is excluded — a method is already a typed boundary.

(defpackage #:source-forms
  (:use #:cl)
  (:nicknames #:sf)
  (:export #:project-root #:source-files
           #:defuns #:def-name #:def-lambda-list #:def-body #:def-file
           #:def-package #:def-fqn
           #:op-names #:op-name-of #:positional-params #:params-as-first-arg-of
           #:coverage #:coverage-gaps
           ;; token accessors re-exported for consumers
           #:stok-p #:stok-name #:stok-package #:sym-name= #:tok-fqn))

(in-package #:source-forms)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "LENIENT-READER")
    (load (merge-pathnames "lenient-reader.lisp"
                           (or *load-pathname* *compile-file-pathname*
                               *default-pathname-defaults*)))))

;; re-exports so consumers depend only on sf
(defun stok-p (x) (lr:stok-p x))
(defun stok-name (x) (lr:stok-name x))
(defun stok-package (x) (lr:stok-package x))
(defun sym-name= (tok name) (lr:sym-name= tok name))

(defun tok-fqn (tok &optional default-package)
  "\"PKG:NAME\" for a STOK — its own package if qualified, else
DEFAULT-PACKAGE (the file's declared package for an unqualified ref)."
  (when (stok-p tok)
    (cond ((stok-package tok) (lr:stok-fqn tok))
          (default-package (format nil "~A:~A" default-package (stok-name tok)))
          (t (stok-name tok)))))

;;; ── source enumeration ─────────────────────────────────────────────

(defparameter *source-directory*
  (let ((here (or *compile-file-truename* *load-truename*)))
    (and here (uiop:pathname-directory-pathname here)))
  "The directory this file was loaded from (tools/), captured at load
   time: PROJECT-ROOT's fallback when ASDF cannot name the system.")

(defun project-root ()
  (or (ignore-errors (asdf:system-source-directory "cl-xml-vocabularies"))
      (and *source-directory*
           (uiop:pathname-parent-directory-pathname *source-directory*))
      (error "project-root: ASDF does not know cl-xml-vocabularies and ~
              this file was not loaded from a file, so there is no root ~
              to derive.")))

(defun source-files (&key (subdir "src/"))
  "All .lisp files under SUBDIR of the project root, recursively."
  (let ((out nil))
    (labels ((walk (dir)
               (dolist (e (directory (merge-pathnames "*.*" dir)))
                 (cond ((and (null (pathname-name e)) (null (pathname-type e)))
                        (walk e))
                       ((equal (pathname-type e) "lisp")
                        (push e out))))))
      (walk (merge-pathnames subdir (project-root))))
    (nreverse out)))

(defun %file-string (file)
  (with-open-file (s file :direction :input :external-format :utf-8)
    (let ((buf (make-string (file-length s))))
      (subseq buf 0 (read-sequence buf s)))))

(defun %declared-package (forms)
  "Name string in the file's (in-package NAME) form (its arg is a STOK),
or NIL. No package need be loaded."
  (dolist (f forms nil)
    (when (and (consp f) (sym-name= (car f) "IN-PACKAGE")
               (stok-p (second f)))
      (return (stok-name (second f))))))

;;; ── the DEF list ───────────────────────────────────────────────────

(defun def-name        (def) (getf def :name))       ; upcased string
(defun def-lambda-list (def) (getf def :lambda-list))
(defun def-body        (def) (getf def :body))
(defun def-file        (def) (getf def :file))
(defun def-package     (def) (getf def :package))     ; declared package name string
(defun def-fqn         (def) (format nil "~A:~A" (or (def-package def) "?") (def-name def)))

(defun %read-defuns (file)
  (let* ((forms (lr:read-forms (%file-string file)))
         (pkg (%declared-package forms)))
    (loop for f in forms
          when (and (consp f) (sym-name= (car f) "DEFUN")
                    (stok-p (second f)))
            collect (list :name (stok-name (second f))
                          :lambda-list (third f)
                          :body (cdddr f)
                          :file file
                          :package pkg))))

(defun defuns (&key (subdir "src/") fallback-package)
  "Every top-level defun under SUBDIR, as DEF plists. FALLBACK-PACKAGE
is accepted for source compatibility but ignored — the lenient reader
needs no package to be loaded."
  (declare (ignore fallback-package))
  (loop for file in (source-files :subdir subdir)
        nconc (%read-defuns file)))

;;; ── body queries (over lenient token trees) ────────────────────────

(defun op-name-of (form)
  "Operator name of FORM (car is a STOK) as a string, or NIL."
  (and (consp form) (stok-p (car form)) (stok-name (car form))))

(defun op-names (body)
  "Multiset of operator names (car of every cons) in BODY."
  (let ((names nil))
    (labels ((walk (form)
               (when (consp form)
                 (when (stok-p (car form)) (push (stok-name (car form)) names))
                 (loop for tail = form then (cdr tail)
                       while (consp tail) do (walk (car tail))))))
      (walk body))
    names))

(defparameter *ll-markers* '("&OPTIONAL" "&REST" "&KEY" "&AUX" "&ALLOW-OTHER-KEYS"
                             "&BODY" "&WHOLE" "&ENVIRONMENT"))

(defun positional-params (lambda-list)
  "Parameter NAME strings in call-position order, flattening &optional;
&rest/&key/&aux end the positional run."
  (let ((params nil) (mode :req))
    (dolist (item lambda-list (nreverse params))
      (cond
        ((sym-name= item "&OPTIONAL") (setf mode :opt))
        ((and (stok-p item) (member (stok-name item) '("&REST" "&KEY" "&AUX" "&ALLOW-OTHER-KEYS" "&BODY")
                                    :test #'string=))
         (return (nreverse params)))
        ((stok-p item) (when (eq mode :req) (push (stok-name item) params))
                       (when (eq mode :opt) (push (stok-name item) params)))
        ((consp item)                         ; (var default …) in &optional/&key
         (let ((v (car item))) (when (stok-p v) (push (stok-name v) params))))))))

(defun params-as-first-arg-of (body param-names op-name-set)
  "The subset of PARAM-NAMES appearing as the FIRST argument of a call
whose operator name is in OP-NAME-SET (all case-insensitive)."
  (let ((hits (make-hash-table :test 'equal)))
    (labels ((walk (form)
               (when (consp form)
                 (let ((op (op-name-of form))
                       (a1 (and (consp (cdr form)) (second form))))
                   (when (and op (member op op-name-set :test #'string-equal)
                              (stok-p a1)
                              (member (stok-name a1) param-names :test #'string-equal))
                     (setf (gethash (stok-name a1) hits) t)))
                 (loop for tail = form then (cdr tail)
                       while (consp tail) do (walk (car tail))))))
      (walk body))
    (remove-if-not (lambda (p) (gethash p hits)) param-names)))

;;; ── coverage (recoveries = genuine malformed regions now) ──────────

(defun coverage (&key (subdir "src/"))
  "Per-file read coverage: (BASENAME :declared-package D :defuns N
:recoveries R). With the lenient reader, R>0 means a genuinely
malformed region (not an unloaded package) — the only remaining gap."
  (loop for file in (source-files :subdir subdir)
        for forms-and-rec = (multiple-value-list (lr:read-forms (%file-string file)))
        for forms = (first forms-and-rec)
        for rec = (second forms-and-rec)
        collect (list (pathname-name file)
                      :declared-package (%declared-package forms)
                      :defuns (count-if (lambda (f) (and (consp f) (sym-name= (car f) "DEFUN"))) forms)
                      :recoveries rec)))

(defun coverage-gaps (&key (subdir "src/"))
  "Files with a recovery (malformed region). Empty ⇒ every form parsed."
  (remove-if (lambda (row) (zerop (getf (cdr row) :recoveries)))
             (coverage :subdir subdir)))
