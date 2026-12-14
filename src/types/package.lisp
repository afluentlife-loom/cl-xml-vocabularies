;;;; package.lisp — XPath type system: typed values, type inference, subtype hierarchy.

(defpackage #:cl-xml-vocabularies/types
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames
    (#:xn #:cl-xml-vocabularies/xnum)
    (#:dt #:cl-xml-vocabularies/datetime)
    (#:atype #:cl-xml-vocabularies/atomic-types))
  (:export
   ;; Binary types (gap-31: xs:hexBinary / xs:base64Binary)
   #:hex-binary #:hex-binary-p #:make-hex-binary
   #:base64-binary #:base64-binary-p #:make-base64-binary
   #:binary-octets #:parse-hex-binary #:hex-binary-to-string
   #:parse-base64-binary #:base64-binary-to-string
   ;; Typed value wrapper
   #:typed-value
   #:typed-value-p
   #:make-typed-value
   #:tv-type
   #:tv-value
   #:tv-schema-type
   #:*schema-type-labeller*
   ;; B.2, the comparison operators' mapping table (compare-table.lisp)
   #:+b2-eq+ #:+b2-ord+ #:+b2-families+
   #:b2-family #:b2-effective-family #:b2-defined-p #:b2-op-class
   #:b2-requisite-variety
   ;; B.2's arithmetic half (2026-08-31) — see b2-arith-derived.lisp.
   #:+b2-arith+ #:+b2-arith-type-keywords+
   #:b2-arith-binary-defined-p #:b2-arith-unary-defined-p
   ;; The composition algebra (compare-table.lisp)
   #:+b2-op-composition+ #:b2-declared-domain #:b2-natural-domain #:b2-leak
   #:b2-canonical-pair #:b2-canonical-domain
   #:b2-leaky-operators #:b2-starvation
   ;; Type inference
   #:xpath-type-of #:xpath-type-name #:+xpath-type-local-names+
   #:unwrap
   ;; Subtype hierarchy
   #:xpath-subtype-p
   ;; §2.5.6.2 item-type-kind subtyping (subtype-table.lisp)
   #:+item-kind-supertype+ #:item-type-kind #:kind-subtype-p #:all-item-kinds
   #:+abstract-kind-alternatives+ #:abstract-kind-alternatives
   ;; The typing rung — a type's identity is its name-symbol (T-A)
   #:type-symbol-atype
   #:atype-type-symbol
   #:type-symbol-for-name
   #:populate-type-symbols
   #:ensure-type-symbols
   #:xsd-namespace-package
   ;; XPath boolean abstraction
   #:xpath-bool
   #:cl-bool
   #:xpath-true
   #:xpath-false
   #:xpath-truthy
   #:unwrap-boxed-atomic
   #:xsd-boolean-lexical
   ;; XPath-aware conditionals
   #:xpath-if
   #:xpath-when
   #:xpath-unless
   #:xpath-and
   #:xpath-or
   #:xpath-not
   #:xpath-effective-boolean-value
   #:*ebv-extension*
   ;; EBV rule-2 / rule-6 hooks — /types cannot see /dom or /sequences,
   ;; so the node test and the sequence view are installed from above
   ;; (src/fn/boolean.lisp), exactly as SPARQL installs *ebv-extension*.
   #:*ebv-node-predicate*
   #:*ebv-sequence-view*
   #:ebv-type-error
   #:*ebv-mode*
   ;; Value reader
   #:xpath-read-value
   ;; #$ dispatch macro
   #:read-xpath-literal))
