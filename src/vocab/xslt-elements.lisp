;;;; xslt-elements.lisp — XSLT 3.0 element vocabulary.
;;;;
;;;; URI: http://www.w3.org/1999/XSL/Transform
;;;; Conventional prefix: xsl
;;;;
;;;; The namespace-as-package thesis applied to XSLT's element
;;;; vocabulary — the counterpart, on the instruction side, to the
;;;; fn:/op:/math: function vocabularies and the xhtml5:/svg:/mathml:
;;;; element vocabularies.
;;;;
;;;; SCOPE. The exported names are exactly the XSLT element local-names
;;;; the compiler (src/xslt/compiler.lisp) recognizes — the
;;;; *implemented* vocabulary, not the full W3C XSLT 3.0 namespace.
;;;; Extracted mechanically from the compiler's dispatch sites
;;;; (the top-level declaration loop + compile-sequence-constructor).
;;;; The conformance test in tools/ asserts this set stays identical
;;;; to the compiler's dispatch set, so the two can't silently drift.
;;;;
;;;; When the engine gains an XSLT element, add its local-name here;
;;;; the conformance test will otherwise fail. As of step 2 (2026-05)
;;;; the compiler dispatches THROUGH this package — XSL-ELEMENT-SYMBOL
;;;; in src/xslt/compiler.lisp resolves every xsl: element here before
;;;; dispatching, and rejects any element this package doesn't list.
;;;; So this is now the single source of truth the engine consumes,
;;;; not a parallel catalogue: a new compiler branch is unreachable
;;;; until its element is added here.

(cl-xml-xmlns:define-xml-vocabulary xsl
  :full-name "com.afluentlife.xsl"
  :uri "http://www.w3.org/1999/XSL/Transform"
  :exports (;; --- Stylesheet roots ---
            "stylesheet" "transform" "package"
            ;; --- Module composition ---
            "import" "include" "import-schema"
            "use-package" "accept" "override" "expose"
            ;; --- Top-level declarations ---
            "template" "function" "variable" "param"
            "key" "mode" "attribute-set" "global-context-item"
            "accumulator" "accumulator-rule"
            "output" "character-map" "output-character"
            "namespace-alias" "decimal-format"
            "strip-space" "preserve-space"
            ;; --- Template invocation ---
            "apply-templates" "apply-imports" "call-template" "next-match"
            "evaluate"
            ;; --- Iteration / conditionals ---
            "for-each" "for-each-group"
            "if" "choose" "when" "otherwise"
            "iterate" "break" "next-iteration" "on-completion"
            ;; --- Value / sequence construction ---
            "value-of" "sequence" "copy" "copy-of"
            "perform-sort" "where-populated"
            ;; --- xsl:fork (XSLT 3.0 §16.1; 2026-09-07, streamability arc) ---
            "fork"
            ;; --- xsl:merge (XSLT 3.0 §15; 2026-09-27) ---
            "merge" "merge-source" "merge-key" "merge-action"
            ;; --- Conditional content (XSLT 3.0 §8.4.2 / §8.4.3; 2026-09-03) ---
            "on-empty" "on-non-empty"
            ;; --- Maps as instructions (XSLT 3.0 §21.1; 2026-08-18) ---
            "map" "map-entry"
            ;; --- Result-tree node constructors ---
            "element" "attribute" "namespace" "document"
            "comment" "processing-instruction" "text" "number"
            ;; --- Parameter passing / sorting ---
            "with-param" "sort"
            ;; --- Template-level declarations ---
            "context-item"
            ;; --- Diagnostics / structured output / errors ---
            "message" "assert" "analyze-string" "result-document" "try" "catch"
            ;; xsl:analyze-string's own children (XSLT 2.0 §15.1).
            ;; Handled by COMPILE-ANALYZE-STRING since it was written
            ;; and listed in the content model in attribute-models.lisp,
            ;; but missing here — the second drift this conformance
            ;; guard could not see, because the compiler compares them
            ;; against a LET-BOUND variable (`(let ((n (nav:local-name
            ;; child))) (cond ((equal n "matching-substring") …)))`)
            ;; and a line-based scan only knew the two dispatch
            ;; variables by name. Found 2026-08-23 when the harvest
            ;; started READING the source and tracking bindings.
            "matching-substring" "non-matching-substring"
            ;; --- Streaming (XSLT 3.0 §18.1; 2026-08-19) ---
            "source-document"
            ;; --- Forwards compatibility (XSLT 3.0 §24.2.3; added 2026-08-23) ---
            ;;
            ;; The compiler has always handled xsl:fallback — it is in
            ;; +XSLT-INSTRUCTION-NAMES+ and the content-model checks
            ;; single it out — but it was never listed here, so the
            ;; engine and the vocabulary disagreed. The conformance
            ;; tool exists to catch precisely that and could not see
            ;; it: the compiler's test was a two-line
            ;; `(and (equal (nav:namespace-uri child) …)
            ;;       (equal (nav:local-name child) "fallback"))`
            ;; and the harvester's regex reads one line at a time.
            ;; Collapsing that pair to `(xsl-element-p child
            ;; "fallback")` put it on one line and the drift surfaced
            ;; immediately.
            "fallback"
            ;; --- XSLT 4.0 (2026-10-12): elements of the 4.0 draft, each
            ;; one only where the effective version is 4.0 or later
            ;; (XSLT::XSL-ELEMENT-IN-FORCE-P); below it the compiler
            ;; answers as for any element XSLT 3.0 does not define.
            ;; xsl:note (spec:xslt-40#xsl-note-elements “The xsl:note element”) never reaches the compiler at
            ;; 4.0: the static pass removes it (DISCARDED-XSL-NOTE-P).
            ;; xsl:select (spec:xslt-40#select-instruction “The xsl:select Instruction”) is COMPILE-XSL-SELECT's.
            ;; xsl:switch (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”) is COMPILE-XSL-SWITCH's (2026-10-13).
            ;; xsl:array and xsl:array-member (spec:xslt-40#array-construction “Array Construction”) are
            ;; COMPILE-XSL-ARRAY's and COMPILE-XSL-ARRAY-MEMBER's (X40b,
            ;; 2026-10-17).
            ;; xsl:item-type (spec:xslt-40#named-item-types “Named Item Types”) is REGISTER-MODULE-ITEM-TYPES's,
            ;; read as the module walk enters it (X41b, 2026-10-17).
            "note" "select" "switch" "array" "array-member" "item-type"))
