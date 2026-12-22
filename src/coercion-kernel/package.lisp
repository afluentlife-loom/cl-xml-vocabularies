;;;; The coercion kernel's package.
;;;;
;;;; XPath 3.1 §3.1.5.2 (the function conversion rules) and F&O 3.1
;;;; appendix B.1 (type promotion) as an algebra over ATOMIC VALUES,
;;;; with the XML-shaped operations supplied by a HOST.
;;;;
;;;; The nickname is CK, uniform across every carrier.
(defpackage #:cl-xml-vocabularies/coercion-kernel
  (:use #:cl)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types)
                    (#:xm #:cl-xml-vocabularies/xdm-map))
  (:export #:coercion-host
           #:make-coercion-host
           #:coercion-host-p
           #:host-node-p
           #:host-atomize
           #:host-untyped-atomic-p
           #:host-cast
           #:host-cast-to-schema-type
           #:host-schema-type-p
           #:host-schema-type-instance-of-p
           #:host-function-item-p
           #:host-refuse
           #:convert-item
           #:promotable-p
           ;; 4.0's Implicit Casting table, one for every door (internal record of 2026-11-06 S4)
           #:implicitly-castable-p
           #:common-promoted-type
           #:common-promoted-type*
           #:promote-to
           #:promote-operands
           ;; The COMPARISON door, split from PROMOTE-OPERANDS (which is
           ;; now the ARITHMETIC door) on 2026-09-20: XPath 4.0 changed
           ;; spec:xpath-40#id-value-comparisons “Value Comparisons” and left spec:xpath-40#id-arithmetic “Arithmetic Expressions” alone, so one function could not
           ;; carry both.
           #:compare-operands
           ;; op:numeric-equal over COMPARE-OPERANDS, for two numeric
           ;; items as supplied (an xs:float infinity keeps its type only
           ;; while it is wrapped)
           #:numeric-equal-p #:numeric-less-p
           #:numeric-value-p
           ;; the equality doors' one test before NUMERIC-EQUAL-P, and the
           ;; value comparison's operand as supplied (an infinity's wrapper)
           #:numeric-pair-p
           #:infinity-as-supplied
           #:language-version-for
           #:*implemented-40-rules*
           #:*language-version*
           #:wildcard-instance-p
           #:cardinality-of-marker
           #:cardinality-admits-p
           #:*conversion-reasons*))
