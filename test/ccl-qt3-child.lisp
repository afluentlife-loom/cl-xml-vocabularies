;;;; test/ccl-qt3-child.lisp — the COLD Clozure CL image of the ccl-qt3 label (internal record of 2026-12-12),
;;;; loaded by test/ccl-qt3.lisp as `CCL -Z 16M -n -b -l THIS': a 16 MB thread stack (CCL's
;;;; Lisp frames are deeper than SBCL's, and fn/format-number's deepest cases need it:
;;;; internal record of 2026-12-12), no init file, no Quicklisp. Its source registry is the gate image's own
;;;; (CL_SOURCE_REGISTRY: the directory of every system cl-xml-vocabularies/test's load reads,
;;;; as the gate's SBCL resolved it, inherited configuration ignored), its FASLs a fresh cache
;;;; of its own, so every file is compiled here. The QT3 corpus is the gate image's
;;;; ($CCL_QT3_BASE). It prints PIN, LOADED or LOAD-FAILED, PATCH (in CCL: whether the load
;;;; touched CCL's compiler: `absent' when it did not), a LEAK line for any loaded system from outside
;;;; the registry, then test/ccl-qt3-sets.lisp's SET and CASE lines and SETS-DONE, RAN and EGC
;;;; (in CCL: the ephemeral collector's state after the sets), and exits 0; 3 when the load
;;;; failed.
;;;;
;;;; The ccl-xslt30 labels (decision of 2026-12-12) give it another sets file ($CCL_QT3_SETS_FILE,
;;;; test/ccl-xslt30-sets.lisp, whose package is $CCL_QT3_SETS_PACKAGE); ccl-xslt30-full runs
;;;; the same file in a cold SBCL too (`sbcl --dynamic-space-size N --non-interactive
;;;; --no-userinit --load THIS'), its SBCL side a child as CCL's is, so the full suite's heap is
;;;; never the gate's. It uses only ASDF and UIOP, so it is the same program on both.

(require :asdf)

(defpackage #:ccl-qt3-child
  (:use #:cl))

(in-package #:ccl-qt3-child)

(defun one-line (text)
  "TEXT on one line, at most 300 characters."
  (let ((s (substitute #\Space #\Newline text)))
    (subseq s 0 (min 300 (length s)))))

(defun leaks (registry)
  "Print a LEAK line for each loaded system whose source directory is none of REGISTRY's
   (the directories the gate image gave) and not under this Lisp's own directory (an SBCL
   child's contribs, sb-posix and the rest: internal record of 2026-12-13); the count."
  (let ((n 0)
        (own (ignore-errors (namestring (truename (uiop:lisp-implementation-directory))))))
    (asdf:map-systems
     (lambda (s)
       (let ((d (ignore-errors (asdf:system-source-directory s))))
         (when (and d (not (member (namestring (truename d)) registry :test #'string=))
                    (not (and own (eql 0 (search own (namestring (truename d)))))))
           (incf n)
           (format t "~&LEAK ~a ~a~%" (asdf:component-name s) (namestring (truename d)))))))
    n))

(defun aset-target-function ()
  "In Clozure CL, the compiler function CCL's nested-store patch (system
   cl-xml-vocabularies/ccl-store-patch) would replace on this port, ARM642- or
   X862-TARGET-REG-FOR-ASET; NIL on a port that has neither, and in any other Lisp."
  (when (member :ccl *features*)
    (loop for name in '("ARM642-TARGET-REG-FOR-ASET" "X862-TARGET-REG-FOR-ASET")
          for symbol = (find-symbol name "CCL")
          when (and symbol (fboundp symbol))
            return (fdefinition symbol))))

(defun print-store-patch (before)
  "In Clozure CL, print the PATCH line, after the engine has loaded: whether that load touched
   CCL's compiler. The engine does not load the patch (decision of 2026-12-14, internal record of 2026-12-14), so the line
   says `absent' when the patch's package is not there and the compiler function the patch
   replaces is BEFORE, the one the image had before the load; the patch's own status (applied,
   not-needed, untested, refused) when something loaded it; `compiler-changed' when its package
   is absent but that function is not BEFORE. The child loads nothing itself. The cold SBCL
   child of ccl-xslt30-full runs this file too (internal record of 2026-12-13), and the patch is CCL's alone, so
   SBCL prints nothing."
  (when (member :ccl *features*)
    (let* ((package (find-package "CCL-NESTED-STORE-PATCH"))
           (status (and package (find-symbol "*STATUS*" package))))
      (format t "~&PATCH ~(~a~)~%"
              (cond (status (symbol-value status))
                    (package "loaded")
                    ((not (eq before (aset-target-function))) "compiler-changed")
                    (t "absent"))))))

(defun env (name)
  "The environment variable NAME's value, or NIL when it is unset or empty."
  (let ((v (uiop:getenv name)))
    (and v (plusp (length v)) v)))

(defun main ()
  (let ((root (uiop:getenv "CCL_QT3_ROOT"))
        (registry (uiop:split-string (or (uiop:getenv "CCL_QT3_DIRECTORIES") "") :separator '(#\Newline)))
        (started (get-internal-real-time))
        (compiler (aset-target-function)))
    (format t "~&HOST ~a ~a~%" (lisp-implementation-type) (lisp-implementation-version))
    (format t "~&PIN ~a~%" (namestring (truename (asdf:system-source-directory "cl-xml-vocabularies"))))
    (handler-case
        (handler-bind ((warning #'muffle-warning))
          (asdf:load-system "cl-xml-vocabularies/test"))
      (error (e)
        (format t "~&LOAD-FAILED ~a: ~a~%" (type-of e) (one-line (princ-to-string e)))
        (finish-output)
        (uiop:quit 3)))
    (format t "~&LOADED ~,1f s~%" (/ (- (get-internal-real-time) started) internal-time-units-per-second))
    (print-store-patch compiler)
    (format t "~&LEAKS ~d~%" (leaks (remove "" registry :test #'string=)))
    (let ((base (uiop:getenv "CCL_QT3_BASE")))
      (when (and base (plusp (length base)))
        (setf (symbol-value (find-symbol "*QT3-BASE-PATH*" "CL-XML-VOCABULARIES/TEST")) base)))
    (format t "~&QT3-ROOT ~a~%" (symbol-value (find-symbol "*QT3-BASE-PATH*" "CL-XML-VOCABULARIES/TEST")))
    (load (merge-pathnames (or (env "CCL_QT3_SETS_FILE") "test/ccl-qt3-sets.lisp") root))
    (let ((sets (uiop:getenv "CCL_QT3_SETS"))
          (package (or (env "CCL_QT3_SETS_PACKAGE") "CCL-QT3-SETS"))
          (run (get-internal-real-time)))
      (funcall (find-symbol "PRINT-CASES" package)
               (if (and sets (plusp (length sets)))
                   (uiop:split-string sets :separator '(#\Newline))
                   (symbol-value (find-symbol "*SETS*" package))))
      (format t "~&RAN ~,1f s~%" (/ (- (get-internal-real-time) run) internal-time-units-per-second)))
    ;; the ephemeral collector after the sets: left on where the kernel carries the key-weak
    ;; fix, off where it does not (host:make-hash-table*; internal record of 2026-12-13)
    #+ccl (format t "~&EGC ~:[off~;on~]~%" (ccl:egc-enabled-p))
    (finish-output)
    (uiop:quit 0)))

(main)
