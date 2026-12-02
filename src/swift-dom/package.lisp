;;;; package.lisp — the Swift code DOM (cl-xml-vocabularies/swift-dom).
;;;;
;;;; Swift source as a code DOM, read through apple/swift-syntax: the image
;;;; has no Swift parser, so the Swift package's `swift-syntax-xml' tool
;;;; (swift-xml-vocabularies, Sources/swift-syntax-xml) writes the lossless
;;;; syntax tree as canonical XML and this system reads that. On top of it:
;;;; XPath (swift-query) and an EDITOR with the Swift CodeEditor's surface —
;;;; NodeIDs, splices, the re-read check, transactions, undo, a change feed.
;;;;
;;;; This is the REFERENCE for the Swift SwiftSyntaxEditor: every rule of
;;;; where an edit goes (spans.lisp) and when it stands (editor.lisp) is
;;;; written here first and ported, and tools/swift-dom-oracle.lisp records
;;;; what this editor does over an edit script for the Swift tests to match.
;;;; Narrative: swift-syntax-dom-2026-10.

(defpackage #:cl-xml-vocabularies/swift-dom
  (:use #:cl)
  (:local-nicknames
    (#:nav   #:cl-xml-vocabularies/dom)
    (#:xeval #:cl-xml-vocabularies/eval))
  (:export
   ;; reading
   #:*swift-syntax-xml*
   #:swift-syntax-xml-program
   #:swift-xml
   #:read-swift
   #:read-swift-file
   #:swift-snapshot
   #:snapshot-text
   #:snapshot-xml
   #:snapshot-document
   #:snapshot-missing
   #:snapshot-unexpected
   #:swift-query
   ;; the editor
   #:swift-editor
   #:make-swift-editor
   #:open-swift-file
   #:editor-text
   #:editor-revision
   #:editor-path
   #:editor-document
   #:editor-select
   #:editor-first
   #:editor-node
   #:editor-id-of
   #:editor-contains-p
   #:editor-parent
   #:editor-children
   #:editor-source
   #:editor-range
   #:editor-tag
   #:editor-attribute
   #:swift-set-atom
   #:swift-replace
   #:swift-replace-text
   #:swift-insert-before
   #:swift-insert-after
   #:swift-append
   #:swift-delete
   #:swift-set-property
   #:swift-transaction
   #:with-swift-transaction
   #:swift-undo
   #:swift-redo
   #:swift-can-undo-p
   #:swift-can-redo-p
   #:swift-observe
   ;; what an edit reports
   #:change-batch
   #:batch-reason
   #:batch-revision
   #:batch-splices
   #:batch-inserted
   #:batch-created
   #:batch-retired
   #:batch-changed
   #:text-splice
   #:splice-offset
   #:splice-removed
   #:splice-inserted
   #:swift-edit-refused
   #:refusal-reason
   #:refusal-message
   ;; anchors — a durable address keyed on what the compiler keeps unique
   #:anchor-refused
   #:+anchor-schemes+
   #:+anchor-reasons+
   #:anchor-of
   #:anchor-for
   #:anchor-conformances
   #:anchor-index
   #:anchor-parts
   #:anchor-pointer-p
   #:resolve-anchor
   #:anchor-stale-p
   ;; the editor's door: a proposal holds a NodeID, not an element index
   #:node-anchor
   #:anchor-node
   #:editor-anchors))
