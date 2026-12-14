;;;; package.lisp — XPointer-aware fragment HTTP endpoint.
;;;;
;;;; Pairs with cl-xml-vocabularies/xinclude:rewrite-to-htmx — the
;;;; rewrite emits stubs with hx-get URLs that point at this
;;;; endpoint, and the endpoint resolves them.
;;;;
;;;; Browser → htmx stub fires hx-get
;;;;        → GET /fragment?doc=<href>&xpointer=<expr>
;;;;        → endpoint resolves via xpointer:resolve-pointer-string
;;;;        → serialises result as XHTML
;;;;        → htmx swaps outerHTML
;;;;
;;;; Separately defsystem'd so the main impl doesn't drag Clack in
;;;; by default. Load with:
;;;;   (asdf:load-system :cl-xml-vocabularies-contrib/web)
;;;; (the system's name since internal record of 2026-12-03; the package keeps its name)

(defpackage #:cl-xml-vocabularies/web
  (:use #:cl)
  (:local-nicknames
   (#:xpointer #:cl-xml-vocabularies/xpointer)
   (#:xinclude #:cl-xml-vocabularies/xinclude)
   (#:dom #:cl-xml-vocabularies/dom)
   ;; the change log's mutex and waitqueue (internal record of 2026-12-10 web, decision of 2026-12-09)
   ;; and its one-release alias (internal record of 2026-12-09, decision of 2026-12-09; dependency-pins)
   (#:host #:cl-xml-vocabularies/host))
  (:export
   #:make-fragment-app
   #:start-fragment-server
   #:stop-fragment-server
   #:*document-root*
   #:*fragment-cache-control*
   ;; documents edited in sets, and what each set touched (change-log.lisp,
   ;; internal record of 2026-12-04)
   #:change-log
   #:open-change-log
   #:close-change-log
   #:commit-changes
   #:refresh-document
   #:revision-id
   #:source-refused
   ;; the sets told to a page as server-sent events (change-stream.lisp)
   #:make-live-app
   #:*changes-endpoint-path*
   #:*stream-heartbeat*
   ;; Editor server (constrained, eval-free protocol)
   #:make-editor-app
   #:start-editor-server
   #:stop-editor-server
   #:*editor-static-root*
   #:*editor-csp*))
