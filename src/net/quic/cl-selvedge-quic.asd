;;;; cl-selvedge-quic.asd — the names before internal record of 2026-12-17 (2026-12-17), for a
;;;; transition: QUIC in Lisp grew inside Selvedge (selvedge-studio/BACKLOG.md,
;;;; "QUIC in Lisp") as cl-selvedge-quic, and lives now in cl-xml-vocabularies
;;;; as cl-xml-vocabularies/net-quic (cl-xml-vocabularies.asd), its package
;;;; CL-XML-VOCABULARIES/NET-QUIC with CL-SELVEDGE-QUIC and SELVEDGE-QUIC its
;;;; nicknames. Each old system only loads its new one, so what asks for these
;;;; keeps loading until it moves (selvedge-quic.asd: the names before those).

(asdf:defsystem #:cl-selvedge-quic
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-quic."
  :depends-on (#:cl-xml-vocabularies/net-quic))

(asdf:defsystem #:cl-selvedge-quic/endpoint
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-quic-endpoint."
  :depends-on (#:cl-xml-vocabularies/net-quic-endpoint))

;; the test systems are in cl-xml-vocabularies' tools tier, in no dist's index:
;; named as (:require ...), which ASDF loads and an index drops (its trunk rule)
(asdf:defsystem #:cl-selvedge-quic/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before internal record of 2026-12-17, kept for a transition: loads cl-xml-vocabularies/net-quic-test."
  :depends-on ((:require "cl-xml-vocabularies/net-quic-test")))
