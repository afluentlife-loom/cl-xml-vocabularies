;;;; package.lisp — XPointer Framework + element() / xmlns() / xpointer()
;;;;
;;;; Implements W3C XPointer Framework (2003) + element scheme (2003) +
;;;; xmlns scheme (2003) + xpointer scheme (the XPath-flavoured one,
;;;; hosted over our XPath 3.1 engine).
;;;;
;;;; Notable additions over the base spec — and why:
;;;;
;;;;   1. Shorthand pointer resolution recognises @id when the target
;;;;      document is in the XHTML namespace, in addition to @xml:id.
;;;;      The XPointer Framework defers ID identification to the host
;;;;      language; XHTML's host-language type declaration says @id is
;;;;      the ID attribute. Implementations that resolve only @xml:id
;;;;      (Oxygen, Saxon-HE shorthand mode) miss this. We honour it.
;;;;
;;;;   2. Inside xpointer(EXPR), the body parses as XPath 3.1 — a
;;;;      superset of the 1.0 the spec assumed. Backwards-compatible
;;;;      for any expression the 2003 spec describes; gives users
;;;;      access to maps, arrays, HOF, regex, etc. without leaving
;;;;      the URL-fragment surface.
;;;;
;;;;   3. Deferred: range operators (range-to / string-range), the
;;;;      here() / origin() context functions. Element-extraction
;;;;      use cases don't need them; they'll land when a workload
;;;;      surfaces them.

(defpackage #:cl-xml-vocabularies/xpointer
  (:use #:cl)
  (:local-nicknames
   (#:dom    #:cl-xml-vocabularies/dom)
   (#:parse  #:cl-xml-vocabularies/parser)
   (#:eval-  #:cl-xml-vocabularies/eval))
  (:export
   ;; Parser
   #:parse-pointer
   #:pointer-scheme
   #:pointer-body
   ;; Public resolver
   #:resolve-pointer
   #:resolve-pointer-string
   ;; Errors
   #:xpointer-error
   #:xpointer-syntax-error
   #:xpointer-unresolved
   ;; Configuration
   #:*host-language-id-rule*))
