;;;; selvedge-http3.asd — the old names, for a transition (2026-10-26): the
;;;; system is cl-selvedge-http3 (cl-selvedge-http3.asd), its package
;;;; CL-SELVEDGE-HTTP3 with SELVEDGE-HTTP3 a nickname. Each old system only
;;;; loads its new one, so what asks for these keeps loading until it moves.

(asdf:defsystem #:selvedge-http3
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http3."
  :depends-on (#:cl-selvedge-http3))
(asdf:defsystem #:selvedge-http3/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http3/test."
  :depends-on (#:cl-selvedge-http3/test))
