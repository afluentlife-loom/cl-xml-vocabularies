;;;; package.lisp — XPath 2.0 expression evaluator.

(defpackage #:cl-xml-vocabularies/eval
  (:use #:cl)
  (:import-from #:cl-xml-vocabularies/eqname #:name-symbol)
  ;; a code's kind and the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:error-code-kind #:coded-error)
  ;; what a record is (src/fn/fn40.lisp): fn:type-of asks it too (i414)
  (:import-from #:cl-xml-vocabularies/fn #:record-annotation #:record-reference-p)
  (:local-nicknames
    ;; the standard function namespaces' homes, for the names this code
    ;; writes in them (fn-ns:|concat|): NECESSARY by name here, a
    ;; defpackage's only designator, and nowhere else (internal record of 2026-11-19)
    (#:fn-ns    #:|com.afluentlife.fn|)
    (#:map-ns   #:|com.afluentlife.map|)
    (#:array-ns #:|com.afluentlife.array|)
    (#:xm    #:cl-xml-vocabularies/xdm-map)
    (#:xn    #:cl-xml-vocabularies/xnum)
    (#:tm    #:cl-xml-vocabularies/typed-math)
    (#:seq   #:cl-xml-vocabularies/sequences)
    (#:parse #:cl-xml-vocabularies/parser)
    (#:nav   #:cl-xml-vocabularies/dom)
    (#:xt    #:cl-xml-vocabularies/types)
    ;; the XML-free typing kernel (static-type.lisp's occurrence
    ;; algebra, sequence-type join/concat and rule tables, 2026-09-07)
    (#:tk    #:cl-xml-vocabularies/typing-kernel)
    (#:xname #:cl-xml-vocabularies/xml-names)
    ;; the coercion kernel — reached by its full name throughout this
    ;; file's comparison doors; the nickname is for the language-version
    ;; opt-in at the entry points (2026-09-21).
    (#:ck    #:cl-xml-vocabularies/coercion-kernel)
    ;; the SBCL facade: the one place src/ names SBCL's internals (internal record of 2026-12-06)
    (#:host  #:cl-xml-vocabularies/host))
  ;; NOTE: shadowing-import-from typed-math was attempted but reverted.
  ;; The audit surfaced real CL contamination — datetime arithmetic
  ;; uses `mod` for modular wrap (CL semantics, always-positive), not
  ;; XPath F&O op:numeric-mod (rem-based). Fixed inline with `cl:mod`
  ;; in 6 sites of `datetime-plus-duration`. Other contamination
  ;; (round-2args precision, hours-from-time arithmetic) needs deeper
  ;; investigation; for now the `tm:` prefix is available where
  ;; typed semantics are wanted explicitly.
  (:export
   ;; Main API
   #:evaluate-xpath
   ;; NIL atomizes every argument: no built-in reads a node's octets
   #:*octet-input-enabled*
   ;; XML name productions, verbatim from XML 1.0 §2.3. Exported
   ;; 2026-08-30 so /xpointer can stop approximating them.
   #:xml-name-start-char-p
   #:xml-name-char-p
   #:eval-xpath-ir
   ;; The function-call head's accessors (ir-manifest.lisp, 2026-09-17).
   #:call-ir-p #:call-name #:call-args #:make-call-ir
   #:eval-ir-with-environment
   ;; the doors' evaluation: an expression's compiled closures, or the
   ;; interpreter (closures.lisp, internal record of 2026-12-02)
   #:evaluate-ir #:*compile-xpath-ir*
   #:non-positional-predicate-p   ; a predicate that can never select by position (patterns use it)
   ;; Fresh lists joined front to back through a tail pointer (afl-ps,
   ;; 2026-10-10): a step's per-origin selections, the XQuery PEG's
   ;; repetitions (peg.lisp MATCH-TERM).
   #:make-step-segments #:add-step-segment #:step-segments-head
   ;; XPath 1.0 compatibility mode (XSLT backwards-compatible
   ;; processing). Bound by the (:xpath-1.0-compat ir) wrapper the
   ;; XSLT compiler stamps onto expressions from version<2.0 scope.
   #:*xpath-1.0-compat*
   ;; The XPath 2.0 §3.2.2 predicate-truth chokepoint (numeric → positional,
   ;; else EBV) — shared with the XSLT pattern matcher so XDM value
   ;; dispatch isn't re-derived per site (2026-06-12 audit).
   #:predicate-value-selects-p
   ;; Environment
   #:make-environment
   #:*environment*
   #:environment-implicit-timezone
   #:env-with-context-item
   #:name-symbol                ; a name IS a symbol (rung 3, phase A)
   #:env-bind-variable          ; needed by xquery FLWOR evaluator
   #:env-lookup-variable        ; symmetric — useful for inspectors
   ;; Conditions — see environment.lisp for the cleanroom contract.
   ;; xpath-evaluation-error is the root for runtime-time XPath
   ;; errors; SPARQL (and other consumers) catches it as a class at
   ;; the boundary, letting CL-level / internal errors propagate.
   #:xpath-evaluation-error
   #:xpath-static-error
   #:xpath-dynamic-error
   #:static-error-code-p
   #:*discharge-log*
   #:discharge-log-entries
   #:with-discharge-log
   #:record-discharge
   #:explain-evaluation
   #:evaluate-with-diagnosis
   #:describe-xdm-value
   #:xpath-error-code
   #:xpath-type-error
   ;; v0.18: hook for downstream packages to register
   ;; rdf:literal-shape predicates so xpath-equal-p / xpath-less-p
   ;; can recognise rdf:literal structs without a compile-time
   ;; dependency from eval → rdf.
   #:*literal-predicates*
   ;; v0.18.11: SPARQL toggle for strict-mode arithmetic operand
   ;; checking — raises XPTY0004 instead of returning NaN on string
   ;; operands that fail to parse as numeric.
   #:*arithmetic-strict-mode*
   ;; Consumer-registered IR heads — same door shape as
   ;; *literal-predicates* above (downstream registers; eval keeps no
   ;; compile-time dependency on the consumer), applied to the IR
   ;; vocabulary instead of to value predicates. Lets a host language
   ;; whose construct has no core XPath equivalent supply an
   ;; evaluator without an arm in the core dispatch.
   #:register-ir-extension
   #:*ir-extension-forms*
   ;; Declared-function channel — the shared static-context door for
   ;; host languages that let the surrounding host declare functions
   ;; callable from XPath expressions (xsl:function, XQuery
   ;; `declare function`). Same door shape again: the host registers,
   ;; eval keeps no compile-time dependency on the host. Resolution
   ;; lives here because a declared function must be visible to a call
   ;; wherever it appears, which only the evaluator can guarantee.
   #:register-declared-function-provider
   #:resolve-declared-function
   #:*declared-function-providers*
   ;; …and an OPTIONAL extension's functions, which no built-in names:
   ;; asked once a call resolves to no built-in, never on a built-in's
   ;; call (XQUF's fn:put; 2026-10-24, afl-pt P1)
   #:register-extension-function-provider
   #:*extension-function-providers*
   ;; An OPTIONAL system's function library — its namespace's functions,
   ;; registered into the static context when it loads (EXPath Binary and
   ;; File; docs/backlog/expath-extensions.xhtml, E1 2026-10-23)
   #:register-function-library
   #:unregister-function-library
   #:function-library
   #:*function-libraries*
   #:+optional-function-libraries+
   ;; The static context's SCHEMA half — the in-scope schema types,
   ;; which a host language supplies (xsl:import-schema; XQuery's
   ;; `import schema` when it exists). Same door shape as the two
   ;; channels above: the host binds, eval consults, and eval keeps no
   ;; compile-time dependency on the host.
   #:*in-scope-schema-vocabularies*
   #:find-in-scope-schema-type
   ;; Static typing (static-type.lisp). Declared here, not exported
   ;; ad hoc from that file: a late `export` call makes the package's
   ;; actual exports diverge from this form, and SBCL's
   ;; *ON-PACKAGE-VARIANCE* aborts the compilation unit when a later
   ;; system re-checks this defpackage in the same process.
   #:*static-typing-enabled*
   #:static-type-of
   #:static-check-ir
   #:static-type-rule-coverage
   #:describe-sequence-type
   ;; The XPath 3.1 §4.1 MAY clause — "necessarily fails" — and the two
   ;; static-context components a HOST supplies to the analysis
   ;; (2026-09-10, narrative accumulator-038-static-check-2026-09).
   #:static-type-necessarily-fails-p
   #:*static-variable-types*
   #:*static-default-function-prefix*
   #:*static-context-item-type*
   ;; The static check of built-in arguments (internal record of 2026-11-05 S4): the doors'
   ;; entry, its boundary binding, and the classification the gate suites read
   #:static-check-builtin-arguments
   #:*static-argument-check-suppressed*
   #:static-argument-events
   #:static-argument-class
   ;; The casting matrix (F&O 19.1), declared as data — item 2 of
   ;; design_declared_domain_tables.md, 2026-08-24. Exported so a
   ;; verification instrument can read it as data rather than re-
   ;; deriving it or reaching in with a double colon.
   #:+cast-matrix+
   #:+cast-target-families+
   #:cast-source-kind
   #:cast-target-family
   #:cast-allowed-p
   #:cast-lexical-valid-p
   ;; THE CAST DOOR ITSELF, exported 2026-08-27 for the same reason as
   ;; the matrix above and with the same alternative rejected: SPARQL
   ;; 1.1 §17.5 imports the XPath constructor functions, so
   ;; `xsd:short(...)` in a FILTER is not a second cast but THIS one,
   ;; and /sparql's own numeric arm had drifted away from it on the
   ;; range facets. A door another module must call is a door that
   ;; should be exported, not reached with a double colon.
   #:cast-value
   ;; The `?*' member sequence of an array (XPath 3.1 §3.11.3.1),
   ;; exported 2026-09-16 because XSLT 3.0 §6.7's built-in template
   ;; rule for arrays IS `xsl:apply-templates select="?*"' — one
   ;; definition of "the members", called from two modules.
   #:array-members))
