;;;; package.lisp — XPath numeric type: reader, printer, IEEE 754 semantics.

(defpackage #:cl-xml-vocabularies/xnum
  (:use #:cl)
  ;; the SBCL facade: the one place src/ names SBCL's internals (internal record of 2026-12-06)
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export
   ;; Type
   #:xnum
   #:xnum-p
   ;; Special values
   #:+nan+
   #:+positive-infinity+
   #:+negative-infinity+
   ;; Predicates
   #:nan-p
   #:infinite-p
   #:finite-p
   #:positive-p
   #:negative-p
   #:negative-zero-p
   ;; a host float's infinity or NaN as the engine's, by its bits (internal record of 2026-12-09)
   #:host-float-xnum
   #:with-host-float
   ;; xs:decimal — exact precision
   #:xpath-decimal
   #:xpath-decimal-p
   #:xpath-decimal-value
   #:xpath-decimal-scale
   #:make-xpath-decimal
   #:decimal-scale-of
   #:decimal-p
   ;; ASCII lexical primitives — XSD's `digit ::= [0-9]`, shared by
   ;; every module that must implement an XSD lexical space. NOT
   ;; CL:DIGIT-CHAR-P; see ASCII-DIGIT-P's docstring for why.
   #:ascii-digit-p
   #:ascii-digit-weight
   #:ascii-hex-weight
   #:parse-integer-string
   #:parse-decimal-string
   ;; the numeric digit cap (internal record of 2026-12-15): the cell, its refusal, the checks
   #:*numeric-digit-limit*
   #:numeric-digit-limit-exceeded
   #:numeric-digit-limit-code
   #:numeric-digit-limit-digits
   #:refuse-digits
   #:within-digit-limit-p
   #:within-digit-limit
   #:check-numeral-digits
   #:with-digit-limit-code
   #:xpath-decimal-to-string
   ;; Typed-value integration
   #:*typed-value-unwrapper*
   ;; Reader / printer
   #:parse-xnum
   #:parse-xnum-double
   #:parse-xnum-float
   ;; the engine's own decimal -> double / float rounding (internal record of 2026-12-08)
   #:rational-to-float
   #:decimal-to-float
   ;; ... and its numeric promotion (internal record of 2026-12-08)
   #:promote-to-float
   #:xnum-double-operand
   ;; Legacy hand-written impl + pluggable dispatcher — exported so
   ;; the reader module can route through a validated path while
   ;; keeping the public parse-xnum contract stable. See
   ;; design_typed_reader_convergence.md §Migration.
   #:%parse-xnum-legacy
   #:*parse-xnum-implementation*
   ;; Install/revert protocol for the dispatcher. Writing the dynvar
   ;; directly is what made the installed implementation depend on ASDF
   ;; load order; go through these instead.
   #:*parse-xnum-implementation-name*
   #:install-parse-xnum-implementation
   #:parse-xnum-downgrade-refused
   #:parse-xnum-downgrade-from
   #:parse-xnum-downgrade-to
   #:with-legacy-parse-xnum
   #:xnum-to-string
   ;; Rounding
   #:xnum-round
   #:xnum-ceiling
   #:xnum-floor
   ;; Comparison — the two primitives the engine reaches; the derived
   ;; xnum<= / xnum> / xnum>= went with the QT3 shadow evaluator that
   ;; was their only consumer (0cd4468, then this commit).
   #:xnum=
   #:xnum<
   ;; Math (IEEE 754 safe wrappers)
   #:xnum-real-operand
   #:xnum-sqrt
   #:xnum-exp
   #:xnum-log
   #:xnum-pow
   #:xnum-sin
   #:xnum-cos
   #:xnum-tan
   #:xnum-asin
   #:xnum-acos
   #:xnum-atan
   #:xnum-atan2))
