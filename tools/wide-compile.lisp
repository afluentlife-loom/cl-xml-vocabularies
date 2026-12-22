;;;; tools/wide-compile.lisp — the wide build compiles (internal record of 2026-12-08, decision of 2026-12-08).
;;;;
;;;; THE CLASS. RECORD-INDEX (src/dom/scaffold.lisp; internal record of 2026-12-08, decision of 2026-12-07)
;;;; is the one name behind an in-memory tree's record-index width: widening
;;;; is changing its deftype to (signed-byte 64) and recompiling. That stays
;;;; true only while every column of record indexes is declared through the
;;;; name. A site that spells I32SIMPLE where it means RECORD-INDEX-SIMPLE is
;;;; the SAME type at the default width, so the default build, every cell and
;;;; the whole gate are green on it — and the wide build does not compile.
;;;; internal record of 2026-12-08 S2 planted exactly that (SLICE-PRECEDING-SIBLINGS's PARENTS) and
;;;; SBCL refused it with a full WARNING, "conflicting with their asserted type
;;;; (VALUES (SIMPLE-ARRAY (SIGNED-BYTE 32) (*)) &REST T)", which stops ASDF.
;;;;
;;;; THE CHECK. A child SBCL builds cl-xml-vocabularies/dom COLD from a
;;;; SCRATCH COPY of this tree (the .asd and src/, cloned), in which the one
;;;; deftype reads (signed-byte 64), and FAILS on any full WARNING (a
;;;; STYLE-WARNING is not counted; nor is ASDF's own summary of a file's
;;;; warnings) or a load that does not finish. Then, in the same copy, it
;;;; plants internal record of 2026-12-08's counterfactual and asserts the build is refused with
;;;; the WARNING named: a check that cannot see the one fault it exists for is
;;;; not run as a pass.
;;;;
;;;; WHY A SCRATCH COPY (the least magical of the three ways). The tracked
;;;; source is not edited. A load-time override cannot reach the deftype:
;;;; scaffold.lisp's own DEFTYPE runs again when that file compiles, and
;;;; +RECORD-INDEX-BITS+ and +RECORD-INDEX-LIMIT+ are computed in the same
;;;; file, so an override before is overwritten and one after misses the
;;;; constants. A feature (#+wide around the deftype) edits the tracked
;;;; source for a test's sake and puts a second spelling of the width in it.
;;;; The copy compiles literally the tracked text with one form's text
;;;; changed — the procedure internal record of 2026-12-08 and internal record of 2026-12-08 ran by hand in a
;;;; temporary worktree — and the counterfactual is planted the same way.
;;;; Both replacements are exact text, asserted to occur once; a renamed or
;;;; reworded form fails the check by name rather than building the default.
;;;;
;;;; The child's FASLs go to a scratch (the gate's one owner of a child's
;;;; translation, VERIFY:CALL-WITH-CHILD-FASL-SCRATCH, decision of 2026-11-09); the
;;;; copy's path is new, so its FASLs are cold, the dependencies warm.
;;;;
;;;;   (load "tools/wide-compile.lisp")
;;;;   (wide-compile:run)        ; (values PASS FAIL), the gate's `wide-compile'

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:wide-compile
  (:use #:cl)
  (:export #:run #:widen #:plant-counterfactual #:make-wide-copy #:build))

(in-package #:wide-compile)

(defparameter *widening*
  '("src/dom/scaffold.lisp" nil
    "(deftype record-index () '(signed-byte 32))"
    "(deftype record-index () '(signed-byte 64))")
  "The wide build's one edit: (FILE AFTER OLD NEW), OLD replaced by NEW in
   FILE of the copy, the first occurrence after the text AFTER (NIL: the
   file's start), OLD required to occur exactly once there.")

(defparameter *counterfactual*
  '("src/dom/scaffold.lisp" "(defun slice-preceding-siblings "
    "(parents (sd-parents doc) record-index-simple)"
    "(parents (sd-parents doc) i32simple)")
  "internal record of 2026-12-08 S2's counterfactual, the same shape as *WIDENING*: ONE site,
   SLICE-PRECEDING-SIBLINGS's PARENTS, spelled I32SIMPLE instead of
   RECORD-INDEX-SIMPLE.")

(defparameter *marker* "WIDE-COMPILE:"
  "The prefix of every line the child reports on.")

(defun apply-edit (root edit)
  "Apply EDIT, (FILE AFTER OLD NEW) as in *WIDENING*, to the copy at ROOT.
   Signals an error naming the file and the text when OLD does not occur
   exactly once in FILE after AFTER: the check then fails by name, never
   builds the unedited text as though it were edited."
  (destructuring-bind (file after old new) edit
    (let* ((path (merge-pathnames file root))
           (text (uiop:read-file-string path))
           (from (if after
                     (or (search after text)
                         (error "wide-compile: ~a holds no ~s" file after))
                     0))
           (at (search old text :start2 from)))
      (unless at
        (error "wide-compile: ~a holds no ~s~@[ after ~s~]" file old after))
      (when (and (null after) (search old text :start2 (1+ at)))
        (error "wide-compile: ~a holds ~s more than once" file old))
      (with-open-file (o path :direction :output :if-exists :supersede
                              :external-format :utf-8)
        (write-string (concatenate 'string (subseq text 0 at) new
                                   (subseq text (+ at (length old))))
                      o))
      path)))

(defun widen (root)
  "The wide build's one edit, in the copy at ROOT: RECORD-INDEX's deftype
   to (signed-byte 64) (*WIDENING*)."
  (apply-edit root *widening*))

(defun plant-counterfactual (root)
  "internal record of 2026-12-08's counterfactual, in the copy at ROOT (*COUNTERFACTUAL*)."
  (apply-edit root *counterfactual*))

(defun make-wide-copy (src)
  "A scratch copy of the tree at SRC — its cl-xml-vocabularies.asd and src/,
   copied (HARNESS-OS, in Lisp) — under the
   temporary directory, WIDENed. Answers its root."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "wide-compile-~d-~d/" (sb-unix:unix-getpid)
                                        (random 1000000000 (make-random-state t)))
                                (uiop:temporary-directory)))))
    (ensure-directories-exist root)
    ;; copied in Lisp (internal record of 2026-12-15: it was cp -cR, cp -R where the file system
    ;; makes no clones)
    (harness-os:copy-file (merge-pathnames "cl-xml-vocabularies.asd" src)
                          (merge-pathnames "cl-xml-vocabularies.asd" root))
    (harness-os:copy-tree (merge-pathnames "src/" src) (merge-pathnames "src/" root))
    (widen root)
    root))

(defun child-script (root)
  "The file the child loads: the copy at ROOT first on the source registry,
   its .asd loaded, cl-xml-vocabularies/dom loaded under a handler that
   reports each full WARNING — not a STYLE-WARNING, not ASDF's own
   COMPILE-CONDITION summing a file's warnings up — one line each, then the
   .asd the system came from, RECORD-INDEX's bits and limit as built, and
   how many warnings; a load that signals is reported BROKEN."
  (let ((asd (namestring (merge-pathnames "cl-xml-vocabularies.asd" root)))
        (*print-pretty* nil))
    (format nil "(in-package :cl-user)
(asdf:initialize-source-registry '(:source-registry (:directory ~s) :inherit-configuration))
(let ((warnings 0) (asdf-condition (find-symbol \"COMPILE-CONDITION\" \"UIOP\")))
  (flet ((say (kind text)
           (format t \"~~&~a ~~a ~~a~~%\" kind (substitute #\\Space #\\Newline (princ-to-string text)))
           (finish-output)))
    (handler-bind ((warning (lambda (c)
                              (unless (or (typep c 'style-warning)
                                          (and asdf-condition (typep c asdf-condition)))
                                (incf warnings)
                                (say \"WARNING\" c)))))
      (handler-case
          (progn (asdf:load-asd (pathname ~s))
                 (asdf:load-system \"cl-xml-vocabularies/dom\")
                 (say \"source\" (namestring (asdf:system-source-file \"cl-xml-vocabularies/dom\")))
                 (say \"bits\" (symbol-value (find-symbol \"+RECORD-INDEX-BITS+\" \"CL-XML-VOCABULARIES/DOM\")))
                 (say \"limit\" (symbol-value (find-symbol \"+RECORD-INDEX-LIMIT+\" \"CL-XML-VOCABULARIES/DOM\")))
                 (say \"loaded\" t))
        (error (e) (say \"BROKEN\" e))))
    (say \"warnings\" warnings)))
"
            (namestring root) *marker* asd)))

(defun build (root environment)
  "Build cl-xml-vocabularies/dom from the copy at ROOT in a child SBCL run in
   ENVIRONMENT (VERIFY:CHILD-FASL-ENVIRONMENT's). A plist: :WARNINGS (each
   full WARNING's text, in order), :BROKEN (why the load stopped, or NIL),
   :SOURCE (the .asd the system came from), :BITS and :LIMIT (as built),
   :LOADED, :SECONDS and :OUTPUT (the child's, for a failure's context)."
  (let ((script (merge-pathnames "wide-compile-child.lisp" root))
        (start (get-internal-real-time)))
    (with-open-file (o script :direction :output :if-exists :supersede)
      (write-string (child-script root) o))
    (let* ((home (let ((s (and (find-package "QUICKLISP")
                               (find-symbol "*QUICKLISP-HOME*" "QUICKLISP"))))
                   (and s (boundp s) (symbol-value s))))
           ;; the running runtime AND core (decision of 2026-12-08, internal record of 2026-12-08)
           (args (append (list "--core" (namestring sb-ext:*core-pathname*)
                               "--dynamic-space-size"
                               (princ-to-string (round (sb-ext:dynamic-space-size) (* 1024 1024)))
                               "--non-interactive")
                         (when home
                           (list "--eval"
                                 (format nil "(unless (find-package \"QUICKLISP\") (load ~s))"
                                         (namestring (merge-pathnames "setup.lisp" home)))))
                         (list "--load" (namestring script))))
           (out (uiop:run-program (cons (namestring sb-ext:*runtime-pathname*) args)
                                  :output :string :error-output :output
                                  :ignore-error-status t :environment environment))
           (result (list :warnings '() :output out
                         :seconds (/ (- (get-internal-real-time) start)
                                     internal-time-units-per-second 1.0))))
      (with-input-from-string (in out)
        (loop for line = (read-line in nil) while line
              for p = (search *marker* line)
              when p
                do (let* ((rest (subseq line (+ p (length *marker*) 1)))
                          (space (or (position #\Space rest) (length rest)))
                          (kind (subseq rest 0 space))
                          (text (string-trim " " (subseq rest space))))
                     (cond ((string= kind "WARNING") (push text (getf result :warnings)))
                           ((string= kind "BROKEN") (setf (getf result :broken) text))
                           ((string= kind "source") (setf (getf result :source) text))
                           ((string= kind "bits") (setf (getf result :bits) (parse-integer text)))
                           ((string= kind "limit") (setf (getf result :limit) (parse-integer text)))
                           ((string= kind "loaded") (setf (getf result :loaded) t))))))
      (setf (getf result :warnings) (nreverse (getf result :warnings)))
      result)))

(defun run (&key (stream *standard-output*) (src (asdf:system-source-directory "cl-xml-vocabularies")))
  "The gate's `wide-compile' (decision of 2026-12-08): the wide build of the tree at
   SRC compiles cold with no full WARNING and loads, 64 bits wide, from the
   copy; then internal record of 2026-12-08's counterfactual planted in that copy is refused with
   the WARNING named. Prints each build's seconds, and each WARNING. (values
   PASS FAIL)."
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (let ((*standard-output* (make-broadcast-stream)))
      (load (merge-pathnames "tools/verify-everything.lisp" src))))
  (let ((pass 0) (fail 0) (root nil))
    (flet ((cell (name ok build)
             (format stream "~&  wide-compile: ~:[FAIL~;ok~] ~a (~,1f s)~%" ok name
                     (getf build :seconds))
             (dolist (w (getf build :warnings))
               (format stream "~&    WARNING ~a~%" w))
             (when (getf build :broken)
               (format stream "~&    BROKEN ~a~%" (getf build :broken)))
             (if ok (incf pass) (incf fail))
             (unless (or ok (getf build :warnings) (getf build :broken))
               (format stream "~&    the child's output:~%~a~%" (getf build :output)))))
      (handler-case
          (unwind-protect
               (uiop:symbol-call
                "CL-XML-VOCABULARIES/VERIFY" "CALL-WITH-CHILD-FASL-SCRATCH"
                (lambda (environment scratch)
                  (declare (ignore scratch))
                  (setf root (make-wide-copy src))
                  (let ((wide (build root environment)))
                    (format stream "~&  wide-compile: the wide build's limit ~:d (~d bits)~%"
                            (getf wide :limit) (getf wide :bits))
                    (cell "the wide build of this tree compiles with no full WARNING and loads"
                          (and (getf wide :loaded) (null (getf wide :warnings))
                               (null (getf wide :broken)) (eql 64 (getf wide :bits))
                               (getf wide :source)
                               (eql 0 (search (namestring (truename root)) (getf wide :source))))
                          wide))
                  (plant-counterfactual root)
                  (let ((counter (build root environment)))
                    (cell "internal record of 2026-12-08's counterfactual (SLICE-PRECEDING-SIBLINGS's PARENTS as I32SIMPLE) is refused with the WARNING named"
                          (and (not (getf counter :loaded))
                               (some (lambda (w) (search "(SIGNED-BYTE 32)" w))
                                     (getf counter :warnings)))
                          counter))))
            (when root
              (ignore-errors (uiop:delete-directory-tree root :validate t))))
        (error (e)
          (format stream "~&  wide-compile: FAIL ~a~%" e)
          (incf fail))))
    (values pass fail)))
