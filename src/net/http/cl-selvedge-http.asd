;;;; cl-selvedge-http.asd — the names before internal record of 2026-12-17 (2026-12-17), for a
;;;; transition: HTTP's semantics (RFC 9110), apart from any version of HTTP
;;;; that carries them, grew inside Selvedge (plan-0005 S1) as cl-selvedge-http
;;;; and lives now in cl-xml-vocabularies as cl-xml-vocabularies/net-http, its
;;;; package CL-XML-VOCABULARIES/NET-HTTP with CL-SELVEDGE-HTTP and
;;;; SELVEDGE-HTTP its nicknames. Each old system only loads its new one.

(asdf:defsystem #:cl-selvedge-http
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http."
  :depends-on (#:cl-xml-vocabularies/net-http))

;; the test system is in cl-xml-vocabularies' tools tier, in no dist's index:
;; named as (:require ...), which ASDF loads and an index drops (its trunk rule)
(asdf:defsystem #:cl-selvedge-http/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http-test."
  :depends-on ((:require "cl-xml-vocabularies/net-http-test")))
