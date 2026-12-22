;;;; package.lisp — XPath 2.0 parser.

(defpackage #:cl-xml-vocabularies/parser
  (:use #:cl)
  (:local-nicknames
    (#:xn #:cl-xml-vocabularies/xnum)
    (#:xt #:cl-xml-vocabularies/types)
    ;; The XML Name productions, in the umbrella beside eqname — see
    ;; src/vocab/xml-names.lisp. Read at COMPILE time by the lexer's
    ;; rule table, so this nickname is load-bearing at read time.
    (#:xname #:cl-xml-vocabularies/xml-names)
    ;; heddle — the lexer door the rule table compiles to (C8, 2026-09-15).
    (#:re #:heddle))
  (:export
   #:parse-xpath
   ;; the IR's nesting and its named limit, asked at each door where a
   ;; text becomes IR (internal record of 2026-11-27, decision of 2026-11-27)
   #:+ir-nesting-limit+ #:ir-nesting-depth #:ir-nesting-past-limit-p
   ;; code-query's door: `pkg::sym' read as the CL-qualified name test
   ;; there alone (internal record of 2026-11-18)
   #:*cl-qualified-names*
   #:sequence-members
   ;; The inline-function shape's one owner (2026-10-07) — the XQuery
   ;; reader and the XQueryX translator build it here too.
   #:inline-function
   #:function-parameter
   ;; The arrow's two shapes' one owner (2026-10-07) — the XQuery reader's
   ;; [96] ArrowExpr and the XQueryX translator's arrowExpr build them here.
   #:arrow-static-call
   #:arrow-dynamic-call
   ;; The keyword argument's one owner (2026-10-12, Y2) — `name := value'
   ;; in a static call's argument list, XPath / XQuery 4.0.
   #:keyword-argument
   ;; The pipeline, the focus function and the mapping arrow's one owners
   ;; (2026-10-12, Y4) — XPath / XQuery 4.0.
   #:pipeline
   ;; The but with expression's one owner (internal record of 2026-11-12 S2, 2026-11-12) —
   ;; XPath / XQuery 4.0's record update.
   #:but-with-expression
   ;; The coerce expression's one owner (internal record of 2026-11-16 S2, 2026-11-16) —
   ;; XPath / XQuery 4.0's `E coerce as T'.
   #:coerce-expression
   ;; The QName literal's one owner (2026-10-12, Z2) — `#name', XPath /
   ;; XQuery 4.0.
   #:qname-literal
   ;; A URIQualifiedName's prefix (2026-10-20, day item 01) — XPath /
   ;; XQuery 4.0.
   #:uri-qualified-name-prefix
   ;; The key-less map constructor entry's one owner (2026-10-19, C1a),
   ;; with its static type error — XPath / XQuery 4.0.
   #:keyless-map-entry
   ;; The 4.0 numeric literal forms' one owners (2026-10-12, Z3) — the
   ;; underscore rule, and the hexadecimal / binary notations' value.
   #:numeric-literal-digits
   #:radix-integer-literal-value
   ;; The destructuring let binding's one owner (2026-10-12, Z4) — the
   ;; draft's expansion of `$( … )', `$[ … ]' and `${ … }'.
   #:let-destructuring
   ;; The otherwise expression's one owner (2026-10-12, Z6).
   #:otherwise-expression
   ;; …and its shape read back, for the navigational judgement (2026-10-15, J3c)
   #:otherwise-form-operands
   ;; The dynamic node test's one owner (2026-10-15, J3c): `{E}' after an axis
   #:dynamic-node-test
   ;; A 4.0 lookup key's one owner (2026-10-12, Z6).
   #:lookup-literal-key
   ;; An axis step's one owner (2026-10-12, Z7) — the identity on a 3.1
   ;; axis, the defining expression on XPath 4.0's four -or-self axes.
   #:axis-step-form
   ;; A typed function type's one owner (2026-10-12, Z8) — the 4.0
   ;; spelling with parameter names is the 3.1 function test.
   #:typed-function-type
   #:choice-item-type
   #:enumeration-type
   #:record-type
   ;; A JNode type's one owner, and of its key's folding (2026-10-15, J2a)
   #:jnode-type #:jnode-type-key
   ;; xnode(), the XNode type's one owner (2026-10-15, J2b)
   #:xnode-type
   #:for-binding-40
   #:typed-map-type
   #:kind-test-name
   #:document-node-name-test
   #:cast-target
   ;; named item types, both front ends' one owner (2026-10-17, X41b)
   #:expand-named-types
   ;; a reference to a recursive named record type, (:record-ref NAMED)
   ;; (2026-10-19, issue #20 call 2)
   #:named-record-type #:named-record-type-p
   #:named-record-type-name #:named-record-type-definition
   #:named-record-type-defaults
   ;; the module instance a labeled record type belongs to (internal record of 2026-11-15)
   #:named-record-type-origin #:*record-type-origin*
   ;; a derived record type's bases, its integrity constraint, and what an
   ;; importer knows of its fields (internal record of 2026-11-16)
   #:named-record-type-ancestors #:named-record-type-constraint
   #:named-record-type-field-modes #:named-record-type-constrained
   #:string-parts-expression
   #:generalized-atomic-type-form-p
   #:+or-self-axes+
   #:focus-function
   #:mapping-arrow
   ;; The method call `=?>' (2026-10-20, day item 03): the XPath grammar's
   ;; postfix fold and the XQuery reader's [121] PostfixExpr
   #:method-call
   #:method-call-step
   #:postfix-expression
   #:+implicit-variable+
   ;; The postfix chain's one owner (2026-10-09, S4b) — the XPath grammar,
   ;; the XQuery reader's [121] and the XQueryX translator's FILTER-EXTEND.
   #:postfix-chain
   ;; The path shape's one owner (2026-10-07) — the XQuery reader's [108]
   ;; PathExpr / [109] RelativePathExpr and the XQueryX translator's
   ;; pathExpr / rootExpr build it here.
   #:path-form
   ;; The in-clause shape's one owner (2026-10-08) — for / let / some /
   ;; every bindings: the XQuery reader's [70] QuantifiedExpr, the XQueryX
   ;; translator's quantifiedExpr and CANONICAL-FLWOR build it here.
   #:binding-form
   ;; The curly array constructor's one owner (2026-10-08) — the XQuery
   ;; reader's [176] and the XQueryX translator's curlyArray build it here.
   #:curly-array-form
   #:xpath-parse-error
   ;; The XSLT pattern reading of an abbreviated document-node() step
   ;; (XSLT 3.0 §5.5.3) — bound by the pattern compiler.
   #:*abbreviated-document-node-axis*
   ;; …and the steps a union node test wrote, for a pattern's default
   ;; priority — bound by the pattern compiler.
   #:*union-node-test-steps*
   ;; Source views — the token stream with character extents, for a
   ;; code-view over the XPath inside match=/select=.
   #:xpath-tokens
   #:xpath-token-at
   ;; Positioned IR — which SUBEXPRESSION the cursor is inside.
   #:xpath-positioned
   #:xpath-innermost-at
   #:xpath-token
   #:xpath-token-p
   #:tok-name
   #:tok-value
   #:tok-start
   #:tok-end
   #:tok-synthetic))
