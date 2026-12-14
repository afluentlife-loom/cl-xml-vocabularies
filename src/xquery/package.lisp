;;;; package.lisp — cl-xml-vocabularies/xquery.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this module is
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; XQuery 1.0/3.1 evaluator over the XPath/XSD/XSLT-builder substrate
;;;; already present in cl-xml-vocabularies. This module provides the
;;;; orient-stage compose language (FLWOR + element constructors)
;;;; alongside XPath (query), XSLT (transform), and the fix DSL (mutate).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Substrate reuse — and what's actually new here
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; What's already there (we leverage, do not duplicate):
;;;;   - Core engine: cl-xml-vocabularies/eval
;;;;       Atomization, sequences, function dispatch, type system,
;;;;       node operators, axes — all of it. Most of XQuery's
;;;;       semantics is XPath 3.1 semantics.
;;;;   - For/let primitives: eval-for, eval-let already implemented
;;;;       per-clause. FLWOR is a generalisation: a sequence of clauses
;;;;       transforming a tuple stream rather than two fixed clauses.
;;;;   - Constructor primitives: cl-xml-vocabularies/xslt/builder
;;;;       has append-element, append-attribute, append-text,
;;;;       append-comment, append-processing-instruction,
;;;;       append-copy-of, append-namespace, pop-element. These are
;;;;       exactly the operations XQuery constructors need; the only
;;;;       difference is XSLT calls them from template-execution
;;;;       context, XQuery calls them from expression-evaluation
;;;;       context.
;;;;   - Type system: cl-xml-vocabularies/xsd
;;;;       XQuery's static type system IS XSD's. typeswitch /
;;;;       instance-of / cast as / castable as all dispatch on this.
;;;;
;;;; What's actually new in xquery/:
;;;;   - The s-xquery AST shape (this file's contract — see below)
;;;;   - FLWOR evaluator (tuple-stream over for/let/where/order-by/
;;;;     count/group-by clauses)
;;;;   - Constructor evaluator (binds the existing XSLT builder
;;;;     primitives to expression-level constructor IR forms)
;;;;   - Module/prolog scaffolding (variable + function declarations)
;;;;
;;;; The READER (added 2026-08-29 — this section used to say the
;;;; string-syntax parser was deferred, and it no longer is):
;;;;   - string-XQuery → s-xquery, GENERATED from the specification's
;;;;     own grammar rather than written from a reading of it. See
;;;;     peg.lisp for the shape of the pipeline; the short version is
;;;;     that appendix A.1's 239 productions are copied out of the REC's
;;;;     markup by an XSLT run through this engine, and the only
;;;;     hand-written parts are one runtime, the seven named grammar
;;;;     notes, and a per-production action table.
;;;;
;;;; What's deferred:
;;;;   - XQuery Update Facility (separate W3C spec; mutation lives
;;;;     in the cl-xml-vocabularies/transforms fix DSL today)
;;;;   - XQuery Full Text (separate W3C spec)
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; s-xquery — the canonical AST
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Every XPath IR form is also a valid s-xquery form. The XPath
;;;; grammar already produces this s-expression shape (keyword-prefixed,
;;;; structurally regular) in cl-xml-vocabularies/parser. s-xquery
;;;; extends with FLWOR + constructors + (later) typeswitch.
;;;;
;;;; FLWOR — sequence of clauses, last must be :return
;;;;
;;;;   (:flwor
;;;;     (:for $var :in expr [:at $pos] [:type type-spec])
;;;;     (:let $var := expr [:type type-spec])
;;;;     (:where pred)
;;;;     (:order-by spec1 spec2 ...)         ; spec = (expr [:asc|:desc])
;;;;     (:count $var)
;;;;     (:return body))
;;;;
;;;; Multiple :for, :let, :where clauses may appear in any order
;;;; (matching W3C XQuery's FLWOR clause grammar). The tuple-stream
;;;; semantics treats each clause as a transform of the running set
;;;; of variable bindings.
;;;;
;;;; Element constructor — direct + computed unified
;;;;
;;;;   (:element
;;;;     :name name-expr            ; string or computed expression
;;;;     :namespace ns-expr         ; optional, default nil = no namespace
;;;;     :attrs (attr-constructor1 attr-constructor2 ...)
;;;;     :content (expr1 expr2 ...))
;;;;
;;;; Attribute constructor
;;;;
;;;;   (:attribute :name name-expr :namespace ns-expr :value value-expr)
;;;;
;;;; Text constructor
;;;;
;;;;   (:text expr)
;;;;
;;;; Document constructor
;;;;
;;;;   (:document :content (expr1 expr2 ...))
;;;;
;;;; Comment / PI constructors
;;;;
;;;;   (:comment expr)
;;;;   (:pi :target name-expr :data data-expr)
;;;;
;;;; All :name / :value / :content slots take EXPRESSIONS, which the
;;;; evaluator computes per-tuple. Literal values are wrapped per
;;;; existing XPath IR conventions (string literals are bare strings,
;;;; numbers are bare numbers, paths/calls/etc. are nested IR forms).
;;;;
;;;; Typeswitch (deferred, scaffold here)
;;;;
;;;;   (:typeswitch operand
;;;;     (:case type-spec body) ...
;;;;     (:default body))
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Module form (scaffold)
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;;   (:module
;;;;     :prolog ((:variable $name expr)
;;;;              (:function ns:name (params) :return-type type body))
;;;;     :body main-expr)

(defpackage #:cl-xml-vocabularies/xquery
  (:nicknames #:xq)
  (:use #:cl)
  ;; a code's kind and the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:error-code-kind #:coded-error)
  (:local-nicknames
   ;; the homes this code writes names in (fn-ns:|trace|, no-ns::|%xquf-uri|):
   ;; NECESSARY by name here, a defpackage's only designator (internal record of 2026-11-19)
   (#:fn-ns    #:|com.afluentlife.fn|)
   (#:array-ns #:|com.afluentlife.array|)
   (#:no-ns    #:|com.afluentlife.no-namespace|)
   (#:xm     #:cl-xml-vocabularies/xdm-map)
   (#:dom    #:cl-xml-vocabularies/dom)
   (#:eval   #:cl-xml-vocabularies/eval)
   (#:fn     #:cl-xml-vocabularies/fn)
   (#:seq    #:cl-xml-vocabularies/sequences)
   (#:xslt   #:cl-xml-vocabularies/xslt)
   ;; `order by … empty greatest|least' ranks NaN between the empty
   ;; sequence and the ordinary values (W3C erratum XQ.E17), and NaN in
   ;; this engine is a bare :nan keyword or a typed-value wrapping one.
   ;; XN:NAN-P knows both; XN:XNUM< is the numeric comparison that
   ;; knows the ±INF keywords. Spelled `xn' to match src/eval and
   ;; src/fn rather than xqueryx's `xnum': the comparison layer is what
   ;; these calls join.
   (#:xn     #:cl-xml-vocabularies/xnum)
   (#:xt     #:cl-xml-vocabularies/types)
   ;; XML 1.0 §2.3 [4]/[4a], for the reader's name scanner — one
   ;; transcription, in the umbrella (src/vocab/xml-names.lisp).
   (#:xname  #:cl-xml-vocabularies/xml-names)
   ;; the implementation layer (decision of 2026-12-09): host:make-hash-table* (internal record of 2026-12-10)
   (#:host   #:cl-xml-vocabularies/host))
  (:export
   ;; Public entry points
   #:eval-s-xquery               ; evaluate an s-xquery form, return result
   #:evaluate-xquery             ; parse string-XQuery, then evaluate
   #:parse-xquery                ; string-XQuery -> s-xquery
   #:print-xquery                ; s-xquery [namespaces] -> XQuery text (print.lisp)
   #:xquery-print-unsupported
   #:xquery-print-unsupported-head
   #:parse-production            ; parse against one named production

   ;; AST construction helpers (cheap to call from CL, useful for
   ;; building queries programmatically without writing s-xquery
   ;; literals)
   #:flwor
   #:canonical-flwor
   #:for-clause
   #:let-clause
   #:where-clause
   #:order-by-clause
   #:return-clause
   #:element-constructor
   #:enclosed-content-item
   #:attribute-constructor
   #:text-constructor
   #:document-constructor
   #:comment-constructor
   #:pi-constructor
   #:namespace-constructor

   ;; v0.2: additional FLWOR + module + typeswitch helpers
   #:count-clause
   #:group-by-clause
   #:group-by-clauses
   #:grouping-spec
   #:typeswitch-form
   #:declare-function
   ;; one owner for a parameter spec and its arity range (2026-10-14, Z1)
   #:function-parameter
   #:function-parameter-default
   #:function-arity-range
   #:declare-variable
   #:module
   #:main-module
   ;; one owner for a main module's IR and its declarations (2026-10-07)
   #:main-module-form
   #:module-declarations
   ;; XQST0088, asked by both front ends before a library prolog (2026-10-10)
   #:require-nonempty-target-namespaces
   #:module-expression-stamp
   ;; one owner for [2] VersionDecl (2026-10-08)
   #:version-declaration
   #:declared-language-version
   #:main-module-language-stamp
   #:declare-external-variable
   #:declare-external-function
   ;; one owner per prolog static error both front ends raise (2026-10-08)
   #:refuse-reserved-default-namespace
   #:refuse-repeated-prolog-declarations
   #:refuse-schema-import-conflicts
   #:option-expanded-name
   #:output-declarations
   #:query-serialization-parameters
   #:serialize-query-result
   #:decimal-format-name
   #:decimal-format-declaration
   #:decimal-format-declarations
   #:copy-namespaces-declaration
   #:private-declaration
   ;; one owner for an annotation list (2026-10-08)
   #:annotation-expanded-name
   #:refuse-annotations
   #:annotated-declaration
   #:annotated-function-test
   #:context-item-declaration
   #:order-specification

   ;; v0.3: import + windows + typeswitch case-binding
   #:import-clause
   #:tumbling-window-clause
   #:sliding-window-clause
   #:window-condition-key
   #:typeswitch-case
   #:typeswitch-default
   #:sequence-type-union

   ;; v0.4: switch + try/catch + window extras
   #:switch-form
   #:switch-case
   #:switch-default
   #:try-form
   #:catch-clause
   #:finally-clause
   #:qname-pattern
   #:switch-form-p
   #:try-form-p

   ;; [119]/[120] a step's name test (2026-10-07)
   #:name-test
   #:wildcard-name-test
   ;; [194] PITest, its target normalised (2026-10-08)
   #:pi-name-test

   ;; [104]-[106] extension expressions (2026-10-07)
   #:pragma-name
   #:extension-expression
   #:ordering-mode-expression
   ;; [177]-[180] string constructors (2026-10-07)
   #:string-constructor-expression
   ;; [10] DefaultCollationDecl, resolved and checked (2026-10-07)
   #:default-collation-uri
   ;; [217] URILiteral whitespace, XQuery 3.1 §2.4.5 (2026-10-07)
   #:uri-literal-value
   ;; [144]-[146] direct attribute values (2026-10-07)
   #:attribute-value-expression
   ;; [218] EQName outside name tests — braced names (2026-10-07)
   #:*default-function-namespace*
   #:static-function-name
   #:declared-function-name
   #:variable-name
   ;; a direct constructor's namespace declarations in scope (2026-10-08)
   #:constructor-namespace-scope
   #:computed-constructor-name
   #:type-test-name
   #:atomic-type-name

   ;; Predicates / introspection
   #:flwor-form-p
   #:constructor-form-p
   #:typeswitch-form-p
   #:module-form-p

   ;; v0.2: user-function registry (dynamic; xquery-internal)
   #:*user-functions*

   ;; Conditions
   #:xquery-error
   #:xquery-flwor-error
   #:xquery-constructor-error
   ;; Reader conditions. The second is the important one: it names the
   ;; production and its number, so an unfinished reader says WHERE it
   ;; stopped rather than mistranslating.
   #:xquery-syntax-error
   #:xquery-unsupported-production))

;;; ───────────────────────────────────────────────────────────────────
;;; XQueryX — the W3C XML syntax for XQuery
;;; ───────────────────────────────────────────────────────────────────
;;;
;;; A separate package because it is a separate direction of travel:
;;; `xquery` EVALUATES s-xquery, `xqueryx` PRODUCES it, from the XML
;;; serialisation of the grammar. Keeping them apart means the
;;; translator can be loaded, surveyed and differentiated without
;;; anything in the evaluator having to know it exists.
;;;
;;; The nickname `xqx` matches the conventional namespace prefix for
;;; http://www.w3.org/2005/XQueryX, which is what every file in the
;;; QT3 corpus uses.

(defpackage #:cl-xml-vocabularies/xqueryx
  (:nicknames #:xqx)
  (:use #:cl)
  (:local-nicknames
   (#:dom    #:cl-xml-vocabularies/dom)
   (#:parse  #:cl-xml-vocabularies/parser)
   (#:xnum   #:cl-xml-vocabularies/xnum)
   (#:xq     #:cl-xml-vocabularies/xquery))
  (:export
   ;; Entry points
   #:translate                   ; element node   -> s-xquery / XPath IR
   #:translate-document          ; parsed document -> form
   #:translate-file              ; pathname        -> form
   #:emit-xqueryx                ; IR [namespaces] -> XQueryX text (xqueryx-emit.lisp)
   #:xqueryx-emit-unsupported
   #:xqueryx-emit-unsupported-head
   #:xqueryx-no-standard-spelling        ; a kind of the above, with its reason (internal record of 2026-11-24)
   #:xqueryx-no-standard-spelling-reason

   ;; Introspection — what the translator covers, for corpus surveys
   #:supported-productions

   ;; Extension point
   #:define-xqx

   ;; Conditions
   #:xqueryx-error
   #:xqueryx-unsupported
   #:xqueryx-unsupported-name
   #:xqueryx-unsupported-context
   #:xqueryx-malformed
   #:xqueryx-malformed-message))
