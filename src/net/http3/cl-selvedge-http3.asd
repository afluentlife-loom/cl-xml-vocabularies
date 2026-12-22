;;;; cl-selvedge-http3.asd — the names before internal record of 2026-12-17 (2026-12-17), for a
;;;; transition: HTTP/3 in Lisp (selvedge plan-0006), QPACK (RFC 9204) and
;;;; HTTP/3 (RFC 9114), grew inside Selvedge as cl-selvedge-http3 and lives now
;;;; in cl-xml-vocabularies as cl-xml-vocabularies/net-http3, its package
;;;; CL-XML-VOCABULARIES/NET-HTTP3 with CL-SELVEDGE-HTTP3 and SELVEDGE-HTTP3 its
;;;; nicknames. Each old system only loads its new one.

(asdf:defsystem #:cl-selvedge-http3
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http3."
  :depends-on (#:cl-xml-vocabularies/net-http3))

;; the test system is in cl-xml-vocabularies' tools tier, in no dist's index:
;; named as (:require ...), which ASDF loads and an index drops (its trunk rule)
(asdf:defsystem #:cl-selvedge-http3/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http3-test."
  :depends-on ((:require "cl-xml-vocabularies/net-http3-test")))
