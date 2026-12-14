;;;; xforms/test/package.lisp — the XForms suites' package.
;;;;
;;;; The harness and the reader-cell helpers are the engine test system's;
;;;; they are IMPORTED by name here, so the list below is exactly what the
;;;; XForms suites borrow from it — what a separated XForms would bring along
;;;; or re-home.

(defpackage #:cl-xml-vocabularies-xforms/test
  (:use #:cl)
  (:local-nicknames
   (#:xf    #:cl-xml-vocabularies-xforms)
   (#:cd    #:cl-xml-vocabularies/code-dom)
   (#:nav   #:cl-xml-vocabularies/dom)
   (#:xeval #:cl-xml-vocabularies/eval)
   (#:xq    #:cl-xml-vocabularies/xquery)
   (#:xqx   #:cl-xml-vocabularies/xqueryx))
  (:import-from #:cl-xml-vocabularies/test
                #:check #:skip-check #:reset-counts #:report
                #:call-watching-reloads
                ;; the web layer, loaded by XF11 (internal record of 2026-12-04)
                #:load-without-reload
                #:reader-cell-ir #:ir-equal #:pf1-error-or-value-matches-p
                ;; the catalogue's records for the gate's case register (internal record of 2026-12-01)
                #:with-case-records #:note-case #:note-case-value)
  (:export #:run-xforms-tests))
