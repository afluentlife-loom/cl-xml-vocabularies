;;;; package.lisp — cl-xml-vocabularies/clos-navigator package.
;;;;
;;;; Cursor-based navigator over CLOS instances of xsd-complex-class
;;;; (or any future schema-derived metaclass). Implements the navigator
;;;; protocol from /dom; surfaces XPath-style traversal for the wml /
;;;; OPC / future schema-derived hierarchies. Map projections live as
;;;; lwcells cells subscribed to typed mutation events.
;;;;
;;;; See:
;;;;   memory/design_clos_navigator.md             — design
;;;;   memory/design_actors_in_multi_networks.md   — architectural framing
;;;;   experiments/spike-comparison.md             — lwcells vs Cells

(defpackage #:cl-xml-vocabularies/clos-navigator
  (:nicknames #:clos-nav)
  (:use #:cl)
  (:local-nicknames
   (#:lw  #:lwcells)
   (#:nav #:cl-xml-vocabularies/dom)
   (#:xsd #:cl-xml-vocabularies/xsd))
  (:export
   ;; Mutation event taxonomy + version cells
   #:*structural-version*
   #:*attribute-version*
   #:*text-version*
   #:*presentation-version*
   #:bump-structural
   #:bump-attribute
   #:bump-text
   #:bump-presentation
   #:reset-versions
   #:versions-snapshot
   ;; Cursor structures
   #:cursor
   #:cursor-p
   #:cursor-node
   #:cursor-path
   #:make-cursor
   #:frame
   #:frame-parent
   #:frame-slot-name
   #:frame-index
   #:attribute-handle
   #:attribute-handle-parent
   #:attribute-handle-slot-name
   #:attribute-handle-qname
   ;; Lifecycle
   #:enter
   ;; Read protocol — re-exports from /dom plus navigator-specific
   #:node-kind
   #:name
   #:namespace-uri
   #:qname
   #:parent
   #:root
   #:children
   #:element-children
   #:attributes
   #:siblings
   #:next-sibling
   #:previous-sibling
   #:ancestors
   #:descendants-do
   #:text
   #:typed-value
   ;; Schema-aware
   #:schema-class
   #:schema-type
   #:typep-cursor
   ;; Mutation operators (publish events)
   #:set-attribute
   #:set-text
   #:insert-child
   #:append-child
   #:insert-before
   #:insert-after
   #:remove-child
   #:reorder-children
   #:parent-compositor
   ;; Generic dispatch on metaclass
   #:navigator-content-slot
   #:navigator-attribute-slots
   #:navigator-element-name
   ;; Map cells + helpers (defined in maps.lisp)
   #:make-document-order-map
   #:document-order))
