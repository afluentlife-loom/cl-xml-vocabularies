;;;; test/ccl-smoke-child.lisp — the COLD Clozure CL image of the ccl-smoke label (internal record of 2026-12-12),
;;;; loaded by test/ccl-smoke.lisp as `CCL -n -b -l THIS': no init file, no Quicklisp. Its
;;;; source registry is the gate image's own (CL_SOURCE_REGISTRY: the directory of every system
;;;; /xpath's load reads, as the gate's SBCL resolved it, inherited configuration ignored), its
;;;; FASLs a fresh cache of its own (ASDF_OUTPUT_TRANSLATIONS), so every file is compiled here.
;;;; It prints PIN (where cl-xml-vocabularies resolved), LOADED or LOAD-FAILED, PATCH (whether the
;;;; load touched CCL's compiler: `absent' when it did not), a LEAK line for any loaded system from
;;;; outside the registry, then the cells' CELL lines (test/ccl-smoke-cells.lisp), CELLS-DONE
;;;; and EGC (the ephemeral collector's state after them), and exits 0; 3 when the load failed.

(require :asdf)

(defpackage #:ccl-smoke-child
  (:use #:cl))

(in-package #:ccl-smoke-child)

(defun one-line (text)
  "TEXT on one line, at most 300 characters."
  (let ((s (substitute #\Space #\Newline text)))
    (subseq s 0 (min 300 (length s)))))

(defun leaks (registry)
  "Print a LEAK line for each loaded system whose source directory is none of REGISTRY's
   (the directories the gate image gave); the count."
  (let ((n 0))
    (asdf:map-systems
     (lambda (s)
       (let ((d (ignore-errors (asdf:system-source-directory s))))
         (when (and d (not (member (namestring (truename d)) registry :test #'string=)))
           (incf n)
           (format t "~&LEAK ~a ~a~%" (asdf:component-name s) (namestring (truename d)))))))
    n))

(defun aset-target-function ()
  "The compiler function CCL's nested-store patch (system cl-xml-vocabularies/ccl-store-patch)
   would replace on this port, ARM642- or X862-TARGET-REG-FOR-ASET, or NIL on a port that has
   neither."
  (loop for name in '("ARM642-TARGET-REG-FOR-ASET" "X862-TARGET-REG-FOR-ASET")
        for symbol = (find-symbol name "CCL")
        when (and symbol (fboundp symbol))
          return (fdefinition symbol)))

(defun print-store-patch (before)
  "Print the PATCH line, after the engine has loaded: whether that load touched CCL's compiler.
   The engine does not load the patch (decision of 2026-12-14, internal record of 2026-12-14), so the line says `absent'
   when the patch's package is not there and the compiler function the patch replaces is
   BEFORE, the one the image had before the load; the patch's own status (applied, not-needed,
   untested, refused) when something loaded it; `compiler-changed' when its package is absent
   but that function is not BEFORE. The child loads nothing itself."
  (let* ((package (find-package "CCL-NESTED-STORE-PATCH"))
         (status (and package (find-symbol "*STATUS*" package))))
    (format t "~&PATCH ~(~a~)~%"
            (cond (status (symbol-value status))
                  (package "loaded")
                  ((not (eq before (aset-target-function))) "compiler-changed")
                  (t "absent")))))

(defun main ()
  (let ((root (uiop:getenv "CCL_SMOKE_ROOT"))
        (registry (uiop:split-string (or (uiop:getenv "CCL_SMOKE_DIRECTORIES") "") :separator '(#\Newline)))
        (started (get-internal-real-time))
        (compiler (aset-target-function)))
    ;; which CCL port this is, for the label to name (internal record of 2026-12-12: ARM and x86-64 differ)
    (format t "~&PORT ~a ~a; ~a~%" (lisp-implementation-type) (lisp-implementation-version)
            (or (find-if (lambda (f) (member f '(:arm64 :x86-64 :x8664-target :arm :ppc64))) *features*)
                (machine-type)))
    (format t "~&PIN ~a~%" (namestring (truename (asdf:system-source-directory "cl-xml-vocabularies"))))
    (handler-case
        (handler-bind ((warning #'muffle-warning))
          (asdf:load-system "cl-xml-vocabularies/xpath"))
      (error (e)
        (format t "~&LOAD-FAILED ~a: ~a~%" (type-of e) (one-line (princ-to-string e)))
        (finish-output)
        (uiop:quit 3)))
    (format t "~&LOADED ~,1f s~%" (/ (- (get-internal-real-time) started) internal-time-units-per-second))
    (print-store-patch compiler)
    (format t "~&LEAKS ~d~%" (leaks (remove "" registry :test #'string=)))
    (load (merge-pathnames "test/ccl-smoke-cells.lisp" root))
    (funcall (find-symbol "PRINT-CELLS" "CCL-SMOKE-CELLS"))
    ;; the ephemeral collector after the cells: left on where the kernel carries the
    ;; key-weak fix, off where it does not (host:make-hash-table*; internal record of 2026-12-13)
    #+ccl (format t "~&EGC ~:[off~;on~]~%" (ccl:egc-enabled-p))
    (finish-output)
    (uiop:quit 0)))

(main)
