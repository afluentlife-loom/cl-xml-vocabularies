;;;; tools/dist-readiness.lisp — what a Quicklisp-format dist built from this
;;;; repository indexes, held by the dependency-pins label (internal record plan-0711,
;;;; decision 1213).
;;;;
;;;; WHY. Ultralisp builds its dist from the repository itself (Quicklisp
;;;; proper, later, from a request). Its check does not compile a system: it
;;;; reads every .asd at any depth, sorted by file name, in ONE image, each
;;;; with ASDF's registry rebound to asdf and uiop alone, and indexes as the
;;;; file's the systems that load registered whose primary name is the file's
;;;; name (quickdist's FIND-SYSTEM-FILES and GET-SYSTEMS, at the commit
;;;; ultralisp pins, 25e59421; a root .distignore's regexes, searched in each
;;;; .asd's path relative to the root, keep files out). An error anywhere
;;;; fails the whole check. Until internal record plan-0711 cl-xml-vocabularies.asd read the
;;;; two tier files as it was read, so the index offered the 35 tier systems
;;;; — the test suites, the gate's instruments, the lwcells contrib — beside
;;;; the user surface; the tier files are now read on demand (the .asd's
;;;; search function) and the index sees each file's own systems only.
;;;;
;;;; INDEX reproduces the check over a tree; CELLS are the label's: planted
;;;; trees first (an eager tier is attributed to its primary, a tier nothing
;;;; reads is not, .distignore keeps a file out, a system without :AUTHOR is
;;;; named), then this tree — the check passes, every .asd is attributed
;;;; exactly the systems its own text defines, every attributed system has
;;;; :AUTHOR, :DESCRIPTION and :LICENSE (Quicklisp asks all three), and a tier
;;;; system is found by name from an empty registry, the way the gate and a
;;;; user ask for one. docs/dist-readiness.md is the checklist built on it.
;;;;
;;;;   (load "tools/dist-readiness.lisp")
;;;;   (cl-xml-vocabularies/dist-readiness:index)   ; this tree, as Ultralisp sees it

(defpackage #:cl-xml-vocabularies/dist-readiness
  (:use #:cl)
  (:export #:index #:system-files #:get-systems #:defsystem-names
           #:planted-cells #:tree-cells #:cells))

(in-package #:cl-xml-vocabularies/dist-readiness)

(defun root ()
  "The tree being gated: the directory of the cl-xml-vocabularies system ASDF knows."
  (asdf:system-source-directory "cl-xml-vocabularies"))

(defun distignore-predicate (root)
  "quickdist's MAKE-DISTIGNORE-PREDICATE: ROOT/.distignore's non-blank lines,
   each a regex SEARCHED (unanchored) in an .asd's path relative to ROOT. No
   file: nothing is ignored."
  (let ((file (probe-file (merge-pathnames ".distignore" root))))
    (if (null file)
        (constantly nil)
        (let ((regexes (loop for line in (uiop:read-file-lines file)
                             for trimmed = (string-trim '(#\Tab #\Space #\Newline #\Return) line)
                             unless (string= trimmed "")
                               collect trimmed)))
          (lambda (relative)
            (loop for r in regexes
                    thereis (uiop:symbol-call :cl-ppcre :scan r relative)))))))

(defun %asd-paths (root)
  "Every .asd under ROOT, relative to it: git's tracked files in a checkout
   (what a clone carries), else a walk of the plain tree that skips .git."
  (if (probe-file (merge-pathnames ".git" root))
      (remove "" (uiop:split-string
                  (uiop:run-program (list "git" "-C" (uiop:native-namestring root)
                                          "ls-files" "-z" "--" "*.asd")
                                    :output :string)
                  :separator (string (code-char 0)))
              :test #'string=)
      (let ((out '()))
        (labels ((walk (dir)
                   (dolist (f (uiop:directory-files dir "*.asd"))
                     (push (enough-namestring f root) out))
                   (dolist (d (uiop:subdirectories dir))
                     (unless (equal (car (last (pathname-directory d))) ".git")
                       (walk d)))))
          (walk root))
        out)))

(defun system-files (root)
  "quickdist's FIND-SYSTEM-FILES over ROOT: (values KEPT IGNORED), relative
   paths; KEPT sorted as quickdist sorts them, by file name alone."
  (let ((ignored-p (distignore-predicate root))
        (kept '()) (ignored '()))
    (dolist (p (%asd-paths root))
      (if (funcall ignored-p p) (push p ignored) (push p kept)))
    (values (sort kept #'string< :key #'pathname-name)
            (sort ignored #'string<))))

(defun %metadata-missing (system)
  "Which of :AUTHOR, :DESCRIPTION and :LICENSE SYSTEM lacks."
  (loop for (key reader) in '((:author asdf:system-author)
                              (:description asdf:system-description)
                              (:license asdf:system-license))
        unless (funcall reader system)
          collect key))

(defun get-systems (asd)
  "quickdist's GET-SYSTEMS: ASD loaded with ASDF's registry rebound to asdf
   and uiop alone. (values ATTRIBUTED OTHERS): ATTRIBUTED the systems that
   load registered whose primary name is ASD's file name, each (NAME
   MISSING-METADATA); OTHERS the names it registered and did not attribute."
  (let* ((outer asdf/system-registry:*registered-systems*)
         (asdf/system-registry:*registered-systems* (make-hash-table :test 'equal))
         (file-name (pathname-name asd)))
    (dolist (k '("asdf" "uiop"))
      (setf (gethash k asdf/system-registry:*registered-systems*) (gethash k outer)))
    (handler-bind ((asdf:system-out-of-date
                     (lambda (c) (declare (ignore c)) (invoke-restart 'continue)))
                   ;; the .asd's own functions redefined: noise, not a finding
                   (style-warning #'muffle-warning))
      (asdf:load-asd asd))
    (loop for name in (asdf:registered-systems)
          unless (member name '("asdf" "uiop") :test #'string-equal)
            if (string-equal (asdf:primary-system-name name) file-name)
              collect (list name (%metadata-missing (asdf:registered-system name))) into attributed
            else collect name into others
          finally (return (values (sort attributed #'string< :key #'first)
                                  (sort others #'string<))))))

(defun index (&optional (root (root)))
  "Ultralisp's check of ROOT: (values FILES IGNORED ERROR), FILES a list of
   (PATH ATTRIBUTED OTHERS) in the order quickdist reads them; an error
   anywhere is the whole check failing (FILES NIL, ERROR the condition)."
  (multiple-value-bind (files ignored) (system-files root)
    (handler-case
        (values (loop for f in files
                      collect (multiple-value-bind (attributed others)
                                  (get-systems (merge-pathnames f root))
                                (list f attributed others)))
                ignored nil)
      (error (c) (values nil ignored c)))))

(defun defsystem-names (asd)
  "The systems ASD's own text defines: its DEFSYSTEM forms READ, not
   evaluated, in ASDF-USER (*LOAD-TRUENAME* bound for its #. forms)."
  (with-open-file (in asd :external-format :utf-8)
    (let ((*package* (find-package :asdf-user))
          (*load-truename* (truename asd))
          (*read-eval* t))
      (loop for form = (read in nil in) until (eq form in)
            when (and (consp form) (symbolp (first form))
                      (string= (symbol-name (first form)) "DEFSYSTEM"))
              collect (asdf:coerce-name (second form))))))

(defun %plant (dir files)
  "Write FILES, (RELATIVE-PATH . TEXT) each, under DIR."
  (loop for (path . text) in files
        for file = (merge-pathnames path dir)
        do (ensure-directories-exist file)
           (with-open-file (out file :direction :output :if-exists :supersede)
             (write-string text out))))

(defun planted-cells ()
  "The reproduction on a planted tree, (KEY VERDICT MESSAGE) each: a tier
   file its primary .asd reads as it is read is attributed to the primary
   (the base's shape); a tier file nothing reads attributes nothing (the
   repair's); .distignore keeps a file out; a system without :AUTHOR is named."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "dist-readiness-~d-~d" (get-universal-time) (random 1000000))
                               (uiop:temporary-directory))))
        (meta ":author \"a\" :description \"d\" :license \"MIT\""))
    (unwind-protect
         (progn
           (%plant dir
                   `(("dist-readiness-p.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-p\" ~a)~%~
                                      (asdf:load-asd (merge-pathnames \"dist-readiness-p-tier.asd\" *load-truename*))~%" meta))
                     ("dist-readiness-p-tier.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-p/x\" :description \"d\" :license \"MIT\"~%  ~
                                      :source-file #.(merge-pathnames \"dist-readiness-p.asd\" *load-truename*))~%"))
                     ("dist-readiness-q.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-q\" ~a)~%" meta))
                     ("dist-readiness-q-tier.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-q/x\" ~a~%  ~
                                      :source-file #.(merge-pathnames \"dist-readiness-q.asd\" *load-truename*))~%" meta))
                     ("sub/dist-readiness-s.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-s\" ~a)~%" meta))
                     (".distignore" . ,(format nil "~%^sub/~%"))))
           (multiple-value-bind (files ignored error) (index dir)
             (flet ((names (path) (mapcar #'first (second (assoc path files :test #'string=))))
                    (cell (key ok what) (list key (if ok :pass :fail)
                                              (if ok what (format nil "~a — the index read ~s ~s ~a" what files ignored error)))))
               (list (cell "dist-planted-eager"
                           (equal (names "dist-readiness-p.asd") '("dist-readiness-p" "dist-readiness-p/x"))
                           "a tier file read as its primary .asd is read is indexed as the primary's")
                     (cell "dist-planted-on-demand"
                           (and (equal (names "dist-readiness-q.asd") '("dist-readiness-q"))
                                (null (names "dist-readiness-q-tier.asd"))
                                (equal (third (assoc "dist-readiness-q-tier.asd" files :test #'string=))
                                       '("dist-readiness-q/x")))
                           "a tier file nothing reads is indexed as nobody's: its systems' primary name is not its file name")
                     (cell "dist-planted-distignore"
                           (and (equal ignored '("sub/dist-readiness-s.asd"))
                                (null (assoc "sub/dist-readiness-s.asd" files :test #'string=)))
                           ".distignore's regex keeps a file out of the index")
                     (cell "dist-planted-metadata"
                           (equal (second (assoc "dist-readiness-p.asd" files :test #'string=))
                                  '(("dist-readiness-p" nil) ("dist-readiness-p/x" (:author))))
                           "a system without :author is named")))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun by-name-cell (&optional (name "cl-xml-vocabularies/test"))
  "NAME, a tier system, asked for by name from an empty registry (asdf and
   uiop alone), as a fresh image or a dist's client asks: (KEY VERDICT
   MESSAGE). It is found only if cl-xml-vocabularies.asd reads the tier files
   when the name is asked for."
  (let* ((outer asdf/system-registry:*registered-systems*)
         (asdf/system-registry:*registered-systems* (make-hash-table :test 'equal)))
    (dolist (k '("asdf" "uiop"))
      (setf (gethash k asdf/system-registry:*registered-systems*) (gethash k outer)))
    (let ((found (handler-bind ((style-warning #'muffle-warning))
                   (handler-case (asdf:find-system name nil)
                     (error (c) (format nil "~a" c))))))
      (list "dist-by-name"
            (if (typep found 'asdf:system) :pass :fail)
            (if (typep found 'asdf:system)
                (format nil "~a is found by name from an empty registry (defined for ~a)"
                        name (file-namestring (asdf:system-source-file found)))
                (format nil "~a is NOT found by name from an empty registry: ~a" name found))))))

(defun tree-cells (&optional (root (root)))
  "ROOT as Ultralisp's check reads it, (KEY VERDICT MESSAGE) each: the check
   passes; each .asd is attributed exactly the systems its own text defines
   under its own name (none read from another file); every attributed system
   has :AUTHOR, :DESCRIPTION and :LICENSE; a tier system is found by name."
  (multiple-value-bind (files ignored error) (index root)
    (if error
        (list (list "dist-index" :fail
                    (format nil "the index of ~a FAILS, as Ultralisp's check would: ~a" root error)))
        (append
         (list (list "dist-index" :pass
                     (format nil "the index: ~d .asd files read~@[, ~d kept out by .distignore~], ~d systems attributed"
                             (length files) (and ignored (length ignored))
                             (reduce #'+ files :key (lambda (f) (length (second f)))))))
         (loop for (path attributed nil) in files
               for own = (remove-if-not (lambda (n) (string-equal (asdf:primary-system-name n) (pathname-name path)))
                                        (defsystem-names (merge-pathnames path root)))
               for got = (mapcar #'first attributed)
               for extra = (sort (set-difference got own :test #'string-equal) #'string<)
               for missing = (sort (set-difference own got :test #'string-equal) #'string<)
               collect (list (format nil "dist-index ~a" path)
                             (if (or extra missing) :fail :pass)
                             (format nil "~a: ~d attributed~@[; defined in another file: ~{~a~^, ~}~]~@[; its own, not attributed: ~{~a~^, ~}~]"
                                     path (length got) extra missing)))
         (let ((lacking (loop for (nil attributed nil) in files
                              append (loop for (name missing) in attributed
                                           when missing
                                             collect (format nil "~a ~{~(~s~)~^ ~}" name missing)))))
           (list (list "dist-metadata" (if lacking :fail :pass)
                       (format nil "every indexed system has :author, :description and :license~@[ — lacking: ~{~a~^; ~}~]"
                               lacking))))
         (list (by-name-cell))))))

(defun cells (&optional (root (root)))
  "The dependency-pins label's dist cells, (KEY VERDICT MESSAGE) each,
   VERDICT :PASS or :FAIL: the planted cells, then ROOT's."
  (append (planted-cells) (tree-cells root)))
