;;;; http/test/package.lisp

(defpackage #:cl-xml-vocabularies/net-http-test
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-http-test #:selvedge-http-test)
  (:use #:cl #:selvedge-http)
  (:import-from #:selvedge-quic-test #:check #:*results* #:semantic #:semantic-value #:xpath #:xpath-string)
  (:export #:run-m1 #:run-m2))
