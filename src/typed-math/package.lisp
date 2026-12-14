;;;; package.lisp — cl-xml-vocabularies/typed-math
;;;;
;;;; XPath/XSD-typed arithmetic via SHADOWED CL operators. Inside
;;;; any package that uses or local-nicknames this one, `+ - * /`
;;;; etc. dispatch on XSD-typed values (typed-value, xpath-decimal,
;;;; CL number, etc.) and produce in-system typed results.
;;;;
;;;; This closes the type-closure invariant BY CONSTRUCTION rather
;;;; than by post-hoc audit:
;;;;   - A package that uses typed-math literally cannot call raw
;;;;     CL `+` on typed values (the symbol resolves to ours).
;;;;   - The methods guarantee result-type ∈ XSD-registry.
;;;;   - The XPath F&O §B promotion lattice is the dispatch table.
;;;;
;;;; Same architectural pattern as Apple's NSNumber:
;;;;   - Raw CL numbers / typed-value / xpath-decimal are storage
;;;;   - typed-math operators are the language of typed arithmetic
;;;;   - Escape via `(cl:+ ...)` when raw arithmetic is needed
;;;;
;;;; Legacy migration: xn:xnum+ / xpath-add / xpath-sub / etc. now
;;;; DELEGATE to typed-math operators and emit a deprecation
;;;; tripwire warning. Call sites accumulate in
;;;; `*deprecation-callers*`; once empty, migration is complete
;;;; and the legacy wrappers can retire.
;;;;
;;;; Cleanroom contract:
;;;;   - Input: XSD-typed CL values or raw CL numbers (for legacy
;;;;     calls from non-using packages).
;;;;   - Output: XSD-typed CL value in the registry, or typed XPath
;;;;     error (xpath-evaluation-error subclass), or NaN/inf
;;;;     special values.
;;;;   - Knows: XPath F&O §B promotion lattice; XPath/XSD type system.
;;;;   - Doesn't know: SPARQL semantics, RDF terms, evaluation context,
;;;;     function dispatch.

(defpackage #:cl-xml-vocabularies/typed-math
  (:use #:cl)
  (:local-nicknames
   (#:xn #:cl-xml-vocabularies/xnum)
   (#:host #:cl-xml-vocabularies/host))
  (:shadow #:+ #:- #:* #:/ #:mod #:abs
           ;; Comparison operators (XPath general-comparison;
           ;; semantic divergence from CL's numeric-only `=` etc.
           ;; justifies shadow — operators behave per XPath spec.)
           #:= #:/= #:< #:<= #:> #:>=
           ;; Math operators (CL math primitives shadowed for typed
           ;; result semantics + auditable "no CL contamination"
           ;; boundary — see math.lisp.)
           #:sqrt #:exp #:log #:expt
           #:sin #:cos #:tan #:asin #:acos #:atan
           #:floor #:ceiling #:round #:truncate)
  (:export
   ;; Shadowed arithmetic operators
   #:+ #:- #:* #:/ #:mod #:abs
   ;; Shadowed comparison operators (XPath general comparison;
   ;; returns :true / :false; atomic — caller does Cartesian for sequences)
   #:= #:/= #:< #:<= #:> #:>=
   ;; XPath value-comparison named functions (not shadowed —
   ;; distinct semantics from CL identity/equality builtins)
   #:value-eq #:value-ne #:value-lt #:value-le #:value-gt #:value-ge
   ;; Shadowed math operators (typed; delegates to xn:xnum-* legacy)
   #:sqrt #:exp #:log #:expt
   #:sin #:cos #:tan #:asin #:acos #:atan
   #:floor #:ceiling #:round #:truncate

   ;; The xs:decimal division rounding, for a quotient computed
   ;; elsewhere (the duration operators' seconds, internal record of 2026-12-08)
   #:round-to-decimal-division

   ;; A float pair's operation under IEEE 754's rules, the modes switched
   ;; only when a trap could fire (internal record of 2026-12-02 R3), for fn:sum's fold (internal record of 2026-12-09)
   #:with-ieee-arithmetic-on

   ;; Deprecation tripwire infrastructure (consumed by legacy
   ;; wrappers in xnum / eval that delegate here).
   #:tripwire-deprecated-call
   #:*deprecation-callers*
   #:report-deprecations
   #:clear-deprecations
   #:*warn-on-deprecated-call*))
