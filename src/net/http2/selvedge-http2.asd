;;;; selvedge-http2.asd — the old names, for a transition (2026-10-26): the
;;;; system is cl-selvedge-http2 (cl-selvedge-http2.asd), its package
;;;; CL-SELVEDGE-HTTP2 with SELVEDGE-HTTP2 a nickname. Each old system only
;;;; loads its new one, so what asks for these keeps loading until it moves.

(asdf:defsystem #:selvedge-http2
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http2."
  :depends-on (#:cl-selvedge-http2))
(asdf:defsystem #:selvedge-http2/server
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http2/server."
  :depends-on (#:cl-selvedge-http2/server))
(asdf:defsystem #:selvedge-http2/test
  :author "David Hart <david@afluentlife.com>" :license "MIT"
  :description "The name before 2026-10-26, kept for a transition: loads cl-selvedge-http2/test."
  :depends-on (#:cl-selvedge-http2/test))
