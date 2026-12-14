;;;; package.lisp — CL Code DOM: represent Lisp source as XPath-navigable DOM.
;;;;
;;;; Builds a tree of CLOS nodes from CL source files. The nodes implement
;;;; the cl-xml-vocabularies/dom generic protocol, so evaluate-xpath works
;;;; on code trees exactly as it does on XML DOM trees.

(defpackage #:cl-xml-vocabularies/code-dom
  (:use #:cl)
  (:local-nicknames
    (#:nav   #:cl-xml-vocabularies/dom)
    (#:xeval #:cl-xml-vocabularies/eval)
    (#:sp    #:cl-xml-vocabularies/source-parse)
    (#:host  #:cl-xml-vocabularies/host))
  (:export
   ;; Node classes
   #:code-node
   #:code-document
   #:code-directory
   #:code-file
   #:code-form
   #:code-atom
   #:code-attribute
   ;; Accessors
   #:node-tag
   #:node-parent
   #:node-children
   #:node-attributes-alist
   #:node-source-form
   #:attr-name
   #:attr-value
   #:attr-owner
   ;; Builder
   #:form-to-dom
   #:file-to-dom
   #:file-document
   #:text-to-dom
   #:read-code-file
   #:code-dom-read-warning
   #:build-system-dom
   ;; Projection over the file (play/cdom-lossless)
   #:source-text
   #:node-byte-span
   #:code-text
   #:code-comment
   ;; Splices: an edit's output is the file's text, only its span replaced
   #:node-raw-span
   #:node-owned-start
   #:owned-comment-start
   #:span-splice
   #:apply-splices
   #:file-spliced-text
   ;; Serializer
   #:serialize-form
   #:serialize-file
   ;; Editing primitives
   #:code-query
   #:code-query-unknown-package
   #:code-query-unknown-package-name
   #:code-replace
   #:code-insert-before
   #:code-insert-after
   #:code-delete
   #:code-wrap
   #:code-edit-file
   ;; Structural editing — composition (1→1)
   #:code-compose
   #:code-decompose
   ;; Structural editing — positional combination (n→1)
   #:code-gather
   #:code-scatter
   ;; Structural editing — binding combination (extract/inline)
   #:code-extract
   #:code-inline
   #:find-enclosing-body
   ;; Structural editing — function-level binding (extract/inline function)
   #:code-extract-function
   #:code-inline-function
   #:find-enclosing-defun
   ;; Refactoring
   #:if->cond
   #:if->cond-extra-arguments
   #:if->cond-extra-arguments-form
   #:if->cond-extra-arguments-count
   #:cond->case
   #:rename-symbol-in-tree
   ;; Utilities
   #:balanced-parens-p))
