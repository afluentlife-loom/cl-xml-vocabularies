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
;;;; (the system's name since internal record plan-0723; the package keeps its name)

(defpackage #:cl-xml-vocabularies/web
  (:use #:cl)
  (:local-nicknames
   (#:xpointer #:cl-xml-vocabularies/xpointer)
   (#:xinclude #:cl-xml-vocabularies/xinclude)
   (#:dom #:cl-xml-vocabularies/dom))
  (:export
   #:make-fragment-app
   #:start-fragment-server
   #:stop-fragment-server
   #:*document-root*
   #:*fragment-cache-control*
   ;; documents edited in sets, and what each set touched (change-log.lisp,
   ;; internal record plan-0734)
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
