;;;; package.lisp — XPath sequence protocol.
;;;;
;;;; Generic function names align with XPath 3.1 function names:
;;;; head, tail, empty, count, for-each, filter, fold-left, etc.

(defpackage #:cl-xml-vocabularies/sequences
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames
    (#:xn #:cl-xml-vocabularies/xnum))
  (:shadow #:count #:reverse #:sort #:map #:merge
           #:head #:tail #:empty #:filter)
  (:export
   ;; Core protocol (5 generics — must be specialized per type)
   #:empty
   #:head
   #:tail
   #:cons*
   #:materialize
   #:sequence-carrier-p
   ;; Derived operations (generic, with default implementations)
   #:count
   #:for-each
   #:filter
   #:fold-left
   #:fold-right
   #:reverse
   #:subsequence*
   #:distinct-values
   #:sort*
   #:index-of*
   #:insert-before*
   #:remove*
   #:append*
   ;; Range type (lazy integer range)
   #:xpath-range
   #:xpath-range-p
   #:make-xpath-range
   #:range-start
   #:range-end
   ;; Lazy sequence (generator-backed, caching — see the escape
   ;; discipline note at the struct definition before letting one
   ;; flow into general engine values)
   #:xpath-lazy-seq
   #:xpath-lazy-seq-p
   #:make-xpath-lazy-seq
   #:lazy-pull
   #:lazy-take
   ;; a range read backwards, kept lazy; and the two shapes as one
   #:xpath-descending-range
   #:xpath-descending-range-p
   #:make-xpath-descending-range
   #:range-carrier-p
   #:range-carrier-bounds
   #:range-carrier-item-at))
