;;;; package.lisp — the XDM map protocol: one owner for what an XDM map IS.

(defpackage #:cl-xml-vocabularies/xdm-map
  (:use #:cl)
  (:documentation
   "The XDM map protocol (XPath 3.1 §3.11.1 Maps): every site in the engine
    that recognises, reads, iterates or builds an XDM map does so through
    these operations, and none touches the representation. Representation
    owned here alone; key semantics (op:same-key) supplied by the map
    package at load (*MAP-KEY-TEST*), since they need the fn: value types
    this package must not depend on — coercion-kernel and src/fn sit below
    the map package and use the protocol too.")
  ;; the implementation layer (internal record of 2026-12-09): the weak certificate table
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export
   ;; the key semantics, installed by cl-xml-vocabularies/map at load
   #:*map-key-test* #:*map-key-hash* #:*map-key-canonical*
   ;; recognising and reading
   #:xdm-map #:xdm-map-p #:map-size #:map-lookup #:map-has-key-p #:map-key-list
   #:do-map
   ;; building: a builder is filled, then finished into a map
   #:make-map-builder #:map-builder-put #:map-builder-set-value
   #:map-builder-lookup #:map-builder-finish
   #:map-from-pairs #:empty-map
   ;; persistent updates: a NEW map, the argument unchanged
   #:map-with #:map-without
   ;; a record: a map annotated with its record type (XPath 4.0)
   #:map-as-record #:map-record-type
   ;; the tests a map has passed, inherited by map:remove (internal record of 2026-11-30 R6)
   #:map-certificates #:map-certify))
