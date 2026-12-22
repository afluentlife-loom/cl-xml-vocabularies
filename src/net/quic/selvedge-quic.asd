;;;; selvedge-quic.asd — the old names, for a transition (2026-10-26): the
;;;; system is cl-selvedge-quic (cl-selvedge-quic.asd), its package
;;;; CL-SELVEDGE-QUIC with SELVEDGE-QUIC a nickname. Each old system only
;;;; loads its new one, so what asks for these keeps loading until it moves.

(asdf:defsystem #:selvedge-quic
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-quic."
  :depends-on (#:cl-selvedge-quic))
(asdf:defsystem #:selvedge-quic/endpoint
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-quic/endpoint."
  :depends-on (#:cl-selvedge-quic/endpoint))
(asdf:defsystem #:selvedge-quic/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-quic/test."
  :depends-on (#:cl-selvedge-quic/test))
