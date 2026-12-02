;;;; package.lisp — cl-xml-vocabularies/type-closure-test
;;;;
;;;; Invariant-test harness: every operation in the XPath/XSD type
;;;; system must close over the type system. The result of any
;;;; typed operation MUST be one of:
;;;;   (a) a typed value whose xpath-type-of name is in the XSD
;;;;       type registry, or
;;;;   (b) the empty sequence (NIL / `()` for sequence-shaped ops), or
;;;;   (c) a typed XPath error (xpath-evaluation-error subclass).
;;;;
;;;; Never a raw CL value that surfaces a non-XSD type to downstream
;;;; consumers (e.g. `datatype()`, `instance of`, type-based dispatch).
;;;;
;;;; Conformance corpora (DAWG, QT3) test SPEC RESULTS — they catch
;;;; type-closure violations only where the spec test author thought
;;;; to assert the result type. This harness tests the INVARIANT
;;;; directly across the full operation × type-tuple space.
;;;;
;;;; Cleanroom contract:
;;;;   - Input: the XSD type registry + the XPath operation surface.
;;;;   - Output: per-(op, type-tuple) status — invariant-held /
;;;;     violation-type-leak / violation-spec-mismatch.
;;;;   - Knows: XSD type promotion rules per XPath F&O §B; the
;;;;     XPath operation surface; the closure invariant.
;;;;   - Doesn't know: SPARQL semantics, RDF terms, file IO.

(defpackage #:cl-xml-vocabularies/type-closure-test
  (:use #:cl)
  (:local-nicknames
   (#:eval #:cl-xml-vocabularies/eval)
   (#:xt   #:cl-xml-vocabularies/types))
  (:export
   #:run-closure-audit
   #:run-arithmetic-audit
   #:run-comparison-audit
   #:run-cast-audit
   #:audit-summary))
