;;;; cl-selvedge-http2.asd — the names before internal record of 2026-12-17 (2026-12-17), for a
;;;; transition: HTTP/2 in Lisp grew beside QUIC inside Selvedge
;;;; (selvedge-studio/BACKLOG.md, "HTTP/2 beside QUIC"; APNs is reached only
;;;; over HTTP/2) as cl-selvedge-http2, and lives now in cl-xml-vocabularies as
;;;; cl-xml-vocabularies/net-http2 and /net-http2-server, its package
;;;; CL-XML-VOCABULARIES/NET-HTTP2 with CL-SELVEDGE-HTTP2 and SELVEDGE-HTTP2 its
;;;; nicknames. Each old system only loads its new one.

(asdf:defsystem #:cl-selvedge-http2
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http2."
  :depends-on (#:cl-xml-vocabularies/net-http2))

(asdf:defsystem #:cl-selvedge-http2/server
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http2-server."
  :depends-on (#:cl-xml-vocabularies/net-http2-server))

;; the test system is in cl-xml-vocabularies' tools tier, in no dist's index:
;; named as (:require ...), which ASDF loads and an index drops (its trunk rule)
(asdf:defsystem #:cl-selvedge-http2/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-http2-test."
  :depends-on ((:require "cl-xml-vocabularies/net-http2-test")))
