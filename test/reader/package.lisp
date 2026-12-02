;;;; test/reader/package.lisp — standalone tests for the typed reader.
;;;;
;;;; Deliberately loads ONLY the reader module + the xnum dep it relies
;;;; on. No XPath, no XSLT, no navigator. This keeps development of the
;;;; reader decoupled from the big system — edit, reload, test, all
;;;; under a second.

(defpackage #:cl-xml-vocabularies/reader-test
  (:use #:cl
        #:cl-xml-vocabularies/reader)
  (:local-nicknames (#:rdr #:cl-xml-vocabularies/reader)
                    (#:xn  #:cl-xml-vocabularies/xnum))
  (:export
    ;; Entry point.
    #:run-reader-tests
    ;; Re-exported so callers can write `(check-case ...)` without
    ;; resolving package nicknames.
    #:check-case))
