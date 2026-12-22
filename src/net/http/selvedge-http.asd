;;;; selvedge-http.asd — the old names, for a transition (2026-10-26): the
;;;; system is cl-selvedge-http (cl-selvedge-http.asd), its package
;;;; CL-SELVEDGE-HTTP with SELVEDGE-HTTP a nickname. Each old system only
;;;; loads its new one, so what asks for these keeps loading until it moves.

(asdf:defsystem #:selvedge-http
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http."
  :depends-on (#:cl-selvedge-http))
(asdf:defsystem #:selvedge-http/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http/test."
  :depends-on (#:cl-selvedge-http/test))
