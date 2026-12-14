;;;; tools/load-without-reload.lisp — the harness's LOAD-WITHOUT-RELOAD for a
;;;; file LOADed where the test system may not be loaded (internal record of 2026-11-28,
;;;; decision of 2026-11-28).
;;;;
;;;; ONE DEFINITION. The helper is test/harness.lisp's
;;;; CL-XML-VOCABULARIES/TEST:LOAD-WITHOUT-RELOAD: load a system, reload no
;;;; system already loaded. A tools/ file, or a test/ file with a package of
;;;; its own, is read before its package exists and may run in an image
;;;; without the test system — a tool's own cold image,
;;;; tools/verify-everything.lisp before RUN-ALL loads the test system — so
;;;; it cannot name the harness's symbol. It LOADs this file first and calls
;;;; LOAD-WITHOUT-RELOAD:LOAD-WITHOUT-RELOAD, which is
;;;;   - the harness's own function, when the harness is loaded;
;;;;   - else the harness's DEFUN, read out of test/harness.lisp's text into
;;;;     this package and evaluated: the same definition, no second copy.
;;;; The form evaluated is kept on the symbol's plist (FORM; the harness's
;;;; symbol when it is the harness's function), so a cell can compare it
;;;; with the harness's (internal record of 2026-11-28 C5). Loaded again, the file changes
;;;; nothing: a bound LOAD-WITHOUT-RELOAD is left as it is.
;;;;
;;;; A library, not an instrument (no USAGE block: tools/layered-view.lisp
;;;; pages every tools/ file with one). HOW A FILE TAKES IT: before the
;;;; file's first load, in every situation so that a
;;;; COMPILE-FILE can read the call too, found beside the file that loads it
;;;; (its own truename, read time) — not through ASDF, whose
;;;; cl-xml-vocabularies may be another tree's in the image doing the load
;;;; (the MCP server's reads tools/reason-resolver.lisp from this tree):
;;;;   (cl:eval-when (:compile-toplevel :load-toplevel :execute)
;;;;     (cl:load (cl:merge-pathnames "load-without-reload.lisp"   ; "../tools/..." from test/
;;;;                                  #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))
;;;;   (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora")

(defpackage #:cl-xml-vocabularies/load-without-reload
  (:nicknames #:load-without-reload)
  (:use #:cl)
  (:export #:load-without-reload))

(in-package #:cl-xml-vocabularies/load-without-reload)

(unless (fboundp 'load-without-reload)
  (let* ((package (find-package "CL-XML-VOCABULARIES/TEST"))
         (harness (and package (find-symbol "LOAD-WITHOUT-RELOAD" package))))
    (if (and harness (fboundp harness))
        (setf (fdefinition 'load-without-reload) (fdefinition harness)
              (get 'load-without-reload 'form) harness)
        (let* ((file (uiop:merge-pathnames*
                      "test/harness.lisp"
                      (uiop:pathname-parent-directory-pathname
                       (uiop:pathname-directory-pathname #.(or *compile-file-truename* *load-truename*)))))
               (text (uiop:read-file-string file))
               (start (search (format nil "~%(defun load-without-reload ") text)))
          (unless start
            (error "~a holds no (DEFUN LOAD-WITHOUT-RELOAD ...) at the start of a line" file))
          (let ((form (let ((*package* (find-package '#:cl-xml-vocabularies/load-without-reload)))
                        (read-from-string text t nil :start (1+ start)))))
            (eval form)
            (setf (get 'load-without-reload 'form) form))))))
