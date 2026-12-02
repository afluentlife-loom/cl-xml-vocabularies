# Dynamism census — src/eval, src/xslt, src/fn

GENERATED FILE — do not hand-edit. Regenerate with, from the project root:

    sbcl --non-interactive --load ~/quicklisp/setup.lisp \
         --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
         --eval '(load "tools/dynamism-census.lisp")' \
         --eval '(dynamism-census:emit)'

Every top-level form in `src/eval/`, `src/xslt/`, `src/fn/` that mentions one of `eval`, `compile`, `intern`, `find-symbol`, `symbol-function`, `fdefinition`, `read-from-string`, with the innermost mentioning form and a CLASS — the compiler's judgment, declared in `tools/dynamism-census.lisp` (`*classes*`) and held closed by the gate's `dynamism-census` suite. See that file's header for what the classes mean.

## Summary

| class | forms | door mentions |
|---|---|---|
| name-to-function | 17 | 22 |
| enum-from-string | 18 | 23 |
| name-to-symbol | 7 | 8 |
| layer-hook | 25 | 43 |
| accessor-by-name | 1 | 1 |
| macro-time | 2 | 3 |
| **unclassified** | **0** | 0 |
| **total** | **70** | **100** |

The `name-to-function` rows are the function-call door a compiled tier closes with a `(:call …)` head; the run-time half of `enum-from-string` is what AVTs reach; `layer-hook` rows are load-order artefacts that static linkage removes.

## name-to-function (17)

| file | form | doors | reason |
|---|---|---|---|
| environment | `env-resolve-function` | `(find-symbol local-name pkg)` | The call door: a function name resolved in its namespace package. |
| environment | `fn-40-only-symbols` | `(find-symbol (second row) pkg)`<br>`(find-symbol name (cl-xml-vocabularies/eqname:fn-home))` | The same door's VERSION half: each 4.0-only row's (prefix, local) resolved to the symbol it would name, so the gate compares symbols rather than spellings. Memoised; the rows come from a derived table, never from a caller. |
| eval | `%static-partial-target-signature` | `(find-symbol n "CL-XML-VOCABULARIES/XSLT")` | A static partial application's stylesheet-function target: its parameter and return types read through the XSLT layer's accessors, looked up by name as EVAL-NAMED-FN-REF reads them (internal record plan-0088 S7). |
| eval | `%xslt-user-functions-reader` | `(find-symbol "XSLT-STYLESHEET-USER-FUNCTIONS" "CL-XML-VOCABULARIES/XSLT")` | A stylesheet function by name, through the XSLT layer's table (a layer hook in service of the call door); the reader found once, not per call (resolve-xsl-function's lookup until internal record plan-0676 R3). |
| eval | `apply-xsl-function` | `(find-symbol "CALL-USER-XSL-FUNCTION" "CL-XML-VOCABULARIES/XSLT")` | The stylesheet-function applier, looked up in the XSLT layer. |
| eval | `build-fn-signature-index` | `(find-symbol local pkg)` | The 4.0 half of the signature index: each 4.0 row's (prefix, local) resolved to the symbol it would name, so only the rows this engine has BOUND are indexed. Rows come from a derived table, never from a caller. |
| eval | `call-site-resolution` | `(symbol-function fn-sym)` | The call door, memoised per call site: ENV-RESOLVE-FUNCTION's answer (and the arity oracle's symbol-function) reused while the namespace tables and language version are the same objects. |
| eval | `eval-builtin-call` | `(symbol-function fn-sym)` | symbol-function of the resolved name, then apply (EVAL-FUNCTION-CALL's built-in arm, moved out 2026-09-28). |
| eval | `eval-named-fn-ref` | `(find-symbol "XSLT-FUNCTION-ARITY-RANGE" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol n "CL-XML-VOCABULARIES/XSLT")`<br>`(symbol-function fn-sym)` | A named function reference (`f#2`) resolved to its symbol; also reaches into the XSLT layer for stylesheet functions. |
| eval | `generate-call-ir-p` | `(find-symbol (or (fn-call-local-name #) "")
             (cl-xml-vocabularies/eqname:fn-home))` | Is this (:call …) fn:generate? Its local name looked up as the fn: symbol, a cheap filter before ENV-RESOLVE-FUNCTION decides, for EVAL-FILTER's and fn:head's bounded prefix (internal record plan-0080 S3). Static in a compiled tier: the call's name is a literal. |
| eval | `static-function-resolvable-p` | `(symbol-function fn-sym)` | The call door asked without calling: the arity oracle's symbol-function of the resolved name, as EVAL-BUILTIN-CALL asks it — the static analysis of a function body nothing calls (2026-10-09, U1). |
| eval | `try-generate-shortcut` | `(find-symbol local (cl-xml-vocabularies/eqname:fn-home))` | fn:head or fn:subsequence over an fn:generate call: the consumer's local name looked up as its fn: symbol, as TRY-FOR-EXPRESSION-SHORTCUT names its consumers by text (internal record plan-0080 S3). |
| eval | `xslt` | `(find-symbol "XSL-FUNCTION-PARAMETER-LIST" "CL-XML-VOCABULARIES/XSLT")` | XSLT's declared-function registration: its parameter lister, looked up in the XSLT layer (the keyword-argument names of a stylesheet function; P1, 2026-10-13). |
| sequences | `%coercible-function-arity` | `(symbol-function cl-xml-vocabularies/fn::f)` | A symbol standing for a function item, read through symbol-function. |
| sequences | `coerce-to-xpath-function` | `(symbol-function cl-xml-vocabularies/fn::f)`<br>`(symbol-function (find-symbol "CALL-MAP-OR-ARRAY" "CL-XML-VOCABULARIES/EVAL"))`<br>`(find-symbol "CALL-MAP-OR-ARRAY" "CL-XML-VOCABULARIES/EVAL")` | As above, at the coercion door. |
| streamed | `%stream-cardinality-consumer` | `(find-symbol cl-xml-vocabularies/xslt::local
             (cl-xml-vocabularies/eqname:fn-home))` | fn:exactly-one / one-or-more / zero-or-one over a walked operand: FINISH raises through the fn: function itself, the one owner of FORG0003-5, named by the call's local name (intel-fs F2). |
| streamed | `%stream-trace-consumer` | `(find-symbol "trace" (cl-xml-vocabularies/eqname:fn-home))` | fn:trace over a walked operand: FINISH traces through fn:trace itself, named in its namespace package (intel-fs F2). |

## enum-from-string (18)

| file | form | doors | reason |
|---|---|---|---|
| builder | `%encoding-supported-p` | `(intern
 (string-upcase
  (cl-xml-vocabularies/xslt::xsl-trim cl-xml-vocabularies/xslt::name))
 :keyword)` | An encoding name to its keyword, asked of babel and of SBCL's external formats (SESU0007). |
| builder | `%read-json-output-attributes` | `(intern
 (string-upcase
  (cl-xml-vocabularies/xslt::xsl-trim cl-xml-vocabularies/xslt::jm))
 :keyword)` | json-node-output-method's value to a keyword. |
| compiler | `compile-xsl-number` | `(intern (string-upcase cl-xml-vocabularies/xslt::level-s) :keyword)`<br>`(intern (string-upcase cl-xml-vocabularies/xslt::a) :keyword)` | level= (single\|multiple\|any) at compile time. |
| compiler | `compile-xsl-sorts` | `(intern (string-upcase cl-xml-vocabularies/xslt::order-s) :keyword)`<br>`(intern (string-upcase cl-xml-vocabularies/xslt::dtype-s) :keyword)`<br>`(intern (string-upcase cl-xml-vocabularies/xslt::s) :keyword)` | order=, data-type=, case-order= when not AVTs, at compile time. |
| compiler | `validation-keyword` | `(intern (string-upcase cl-xml-vocabularies/xslt::e) :keyword)` | validation= (strict\|lax\|preserve\|strip), spec-enumerated, at compile time — the validation door's reader for xsl:result-document and xsl:source-document (moved out of COMPILE-XSL-INSTRUCTION 2026-10-01). |
| eval | `%relabel-to-schema-type` | `(intern (string-upcase builtin-name) :keyword)` | A schema type's built-in ancestor's local name to its keyword, for XPath 4.0 relabeling (internal record plan-0003 S8). |
| eval | `%resolve-atomic-type-keyword-1` | `(intern (string-upcase local) :keyword)` | An atomic type's local name to its keyword. |
| eval | `apply-xs-constructor` | `(intern (string-upcase type-name) :keyword)` | A constructor's type name to the atomic-type keyword. |
| eval | `atomic-item-type-subtype-p` | `(intern (string-upcase (third a)) :keyword)`<br>`(intern (string-upcase (third b)) :keyword)` | Two atomic names to keywords for the subtype test — the fallback when a name does not resolve in the static context (moved out of ITEM-TYPE-SUBTYPE-P with the derives-from judgment, W4, 2026-10-10). |
| eval | `convert-fn-item` | `(intern (string-upcase (third item-type)) :keyword)` | A SequenceType's atomic name to its keyword. |
| eval | `xpath-error-code` | `(intern (nav:skipped-rec-feature-refused-code c) :keyword)` | An error code string to its keyword (the raise-set's spelling). |
| eval | `xpath-error-code` | `(intern (xpath-fn-error-spec-code c) :keyword)` | An error code string to its keyword (the raise-set's spelling). |
| instructions | `%resolve-one-sort-attributes` | `(intern (string-upcase cl-xml-vocabularies/xslt::value) :keyword)` | The same three sort attributes when they ARE AVTs — the run-time half. |
| instructions | `as-item-type-plan` | `(intern (string-upcase (second cl-xml-vocabularies/xslt::parsed)) :keyword)` | An as= item type's atomic name to its keyword. |
| json | `%serialization-params` | `(intern
 (string-upcase
  (cl-xml-vocabularies/fn:to-xpath-string cl-xml-vocabularies/fn::m))
 :keyword)`<br>`(intern
 (string-upcase
  (cl-xml-vocabularies/fn:to-xpath-string cl-xml-vocabularies/fn::jm))
 :keyword)` | Serialization parameter values to keywords. |
| result-delivery | `output-encoding-keyword` | `(intern (string-upcase cl-xml-vocabularies/xslt::name) :keyword)` | An encoding name to its keyword. |
| static-type | `static-check-builtin-arguments` | `(intern code :keyword)` | The code the signature judgment names, XPTY0004 or FOTY0013 or the like, to its keyword, so the static raise answers xpath-error-code as the run-time door does. |
| uri-schemes | `babel-encoding-for-name` | `(find-symbol (string-upcase cl-xml-vocabularies/fn::n) :keyword)` | An encoding name to its babel keyword (moved from fn:unparsed-text, 2026-09-27; split out of %unparsed-text-babel-encoding for EXPath Binary and File, intel-ex 2026-10-23). |

## name-to-symbol (7)

| file | form | doors | reason |
|---|---|---|---|
| compiler | `%judge-prefixed-variable-references` | `(find-symbol cl-xml-vocabularies/xslt::local package)` | A prefixed variable reference's (namespace URI, local name) looked up as the symbol a global of that name IS — the namespace's registered home (CL-XML-XMLNS:FIND-NAMESPACE-PACKAGE since internal record plan-0095, never a package of that name) and find-symbol, never intern: no package or no symbol means no such global (slice 4, 2026-10-04). |
| compiler | `compile-accumulator-header` | `(intern "value" cl-xml-vocabularies/eqname:*no-namespace-package*)` | The `value` QName interned in the no-namespace package, as every resolved name is spelled (moved from COMPILE-ACCUMULATOR with the rules, slice 3, 2026-10-04). |
| compiler | `xsl-element-in-force-p` | `(find-symbol cl-xml-vocabularies/xslt::local
             cl-xml-vocabularies/xslt::*xsl-vocabulary-package*)` | An xsl: element's local name to its symbol in the vocabulary package, whose element-tables mask answers which XSLT versions define it (internal record plan-0676 R9); a name without a symbol searches the version's table. |
| eval | `schema-type-instance-of-p` | `(find-symbol (string-upcase (cl-xml-vocabularies/xsd:qname-local q)) :keyword)` | A schema type's QName to its key in the type registry. |
| exslt-common | `compile-exsl-document` | `(intern (string-upcase cl-xml-vocabularies/xslt::validation) :keyword)` | exsl:document's validation value (strict, lax, preserve, strip) interned as the keyword xsl:result-document's IR carries, as result-document's own compiler does (internal record plan-0643, decision 1084). |
| exslt-common | `register-exslt-common` | `(symbol-function (intern "node-set" cl-xml-vocabularies/xslt::home))`<br>`(intern "node-set" cl-xml-vocabularies/xslt::home)` | exsl:node-set's local name interned in the EXSLT common namespace's registered home and given its function (internal record plan-0632, decision 1064). |
| vocabulary | `xsl-element-symbol` | `(find-symbol cl-xml-vocabularies/xslt::local-name
             cl-xml-vocabularies/xslt::*xsl-vocabulary-pack…` | An xsl: element's local name to its symbol in the XSL vocabulary package. |

## layer-hook (25)

| file | form | doors | reason |
|---|---|---|---|
| builder | `make-stp-builder-or-refuse` | `(find-symbol "MAKE-STP-BUILDER" :cl-xml-vocabularies/xslt)` | The optional STP sink, present only when xslt-stp is loaded. |
| context | `%excluded-from-static-context-p` | `(find-symbol "+XSLT-ONLY-FUNCTIONS+" "CL-XML-VOCABULARIES/EVAL")` | +XSLT-ONLY-FUNCTIONS+, the eval layer's appendix-G.2 table (moved from the XSLT layer 2026-10-07), for §9.7's static-context function set (2026-10-05). |
| context | `%index-key-values` | `(find-symbol "XSLT-KEY-COMPOSITE" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-BACKWARDS" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "ATOMIZE" "CL-XML-VOCABULARIES/EVAL")` | An xsl:key's composite and backwards flags from the XSLT layer and ATOMIZE from the eval layer, for one key value's index entry and its representative (X47b, out of build-key-index). |
| context | `%key-hash-keys` | `(find-symbol "XSLT-KEY-COMPOSITE" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-BACKWARDS" "CL-XML-VOCABULARIES/XSLT")` | Reads an xsl:key's composite flag from the XSLT layer, for the index and the lookup alike. |
| context | `%outside-xslt10-set-p` | `(find-symbol "*XPATH-1.0-COMPAT*" "CL-XML-VOCABULARIES/EVAL")` | EVAL::*XPATH-1.0-COMPAT* read by name, the eval layer loading after this one (internal record plan-0632, the browser profile's function-available 1.0 set). |
| context | `build-key-index` | `(find-symbol "XSLT-KEY-NAME" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-STYLESHEET-KEY-DECLS" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "PATTERN-MATCHES-P" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")`<br>`(find-symbol "*XSLT-GLOBAL-VARS*" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-MATCH" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-USE-IR" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "EVAL-XPATH-IR" "CL-XML-VOCABULARIES/EVAL")`<br>`(find-symbol "XSLT-KEY-BODY" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "EVALUATE-KEY-BODY" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "PATTERN-DISPATCH-KEYS" "CL-XML-VOCABULARIES/XSLT")` | Seven lookups into the XSLT and eval layers to build one key index — the densest hook site; a declared-hook refactor candidate. |
| context | `call-with-key-collation` | `(find-symbol "XSLT-KEY-COLLATION" "CL-XML-VOCABULARIES/XSLT")` | A key's collation from the XSLT layer. |
| context | `dynamic-evaluation-available-p` | `(find-symbol "*DYNAMIC-EVALUATION-ENABLED*" "CL-XML-VOCABULARIES/XSLT")` | *dynamic-evaluation-enabled*, owned by the XSLT layer. |
| context | `fn:\|apply-templates\|` | `(find-symbol "%FN-APPLY-TEMPLATES" "CL-XML-VOCABULARIES/XSLT")` | The XSLT layer's template dispatch, run in the current transform context (X51a, spec:xslt-40#func-apply-templates “fn:apply-templates”). |
| context | `fn:\|function-available\|` | `(find-symbol "LOOKUP-NAMED-FUNCTION-AS-ITEM" "CL-XML-VOCABULARIES/EVAL")` | The XSLT layer's named-function lookup. |
| context | `fn:\|key\|` | `(find-symbol "XSLT-STYLESHEET-KEY-DECLS" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-NAME" "CL-XML-VOCABULARIES/XSLT")` | fn:key reaches the XSLT layer's key declarations. |
| context | `fn:\|map-for-key\|` | `(find-symbol "XSLT-STYLESHEET-KEY-DECLS" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-NAME" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-COLLATION" "CL-XML-VOCABULARIES/XSLT")`<br>`(find-symbol "XSLT-KEY-COMPOSITE" "CL-XML-VOCABULARIES/XSLT")` | The XSLT layer's key declarations, a key's composite flag and its collation (X47b, spec:xslt-40#func-map-for-key “fn:map-for-key”). |
| context | `fn:\|type-available\|` | `(find-symbol "FIND-IN-SCOPE-SCHEMA-TYPE" "CL-XML-VOCABULARIES/EVAL")` | FIND-IN-SCOPE-SCHEMA-TYPE from the eval layer, for a type an xsl:import-schema put in scope (2026-10-05). |
| context | `stringify-key-value` | `(find-symbol "ATOMIZE" "CL-XML-VOCABULARIES/EVAL")` | ATOMIZE from the eval layer. |
| context | `stylesheet-source-document` | `(find-symbol "XSLT-STYLESHEET-SOURCE-DOCUMENT" :cl-xml-vocabularies/xslt)` | The stylesheet's source document accessor. |
| context | `xsl-system-property-value` | `(find-symbol "*XSLT-PROCESSOR-VERSION*" "CL-XML-VOCABULARIES/EVAL")` | *xslt-processor-version*, owned by the evaluator layer (internal record plan-0003 S10, S12). |
| number | `%number-of-string` | `(find-symbol "READ-TYPED" "CL-XML-VOCABULARIES/READER")` | fn:number's cast reads through the xs:double lexer (READ-TYPED), which /reader defines after /fn loads; falls back to XN:PARSE-XNUM when /reader is absent. |
| regex | `%refuse-regex-step-limit` | `(find-symbol "REGEX-BACKTRACK-LIMIT-EXCEEDED" "HEDDLE")` | heddle's REGEX-BACKTRACK-LIMIT-EXCEEDED by name, present only in a heddle with the backtracking step limit (5a3ee35 on); absent, the handler (XPDY0130 since RY2, FOER0000 before) declines every condition (2026-10-09). |
| regex | `heddle-accepts-key-p` | `(find-symbol cl-xml-vocabularies/fn::function-name "HEDDLE")`<br>`(fdefinition symbol)` | a heddle function and its keyword argument by name and lambda list — COMPILE-XPATH-REGEX's :COMMENTS, REGEX-GROUP-NAMES — present only in heddle's regex40 branch; absent, the flag c reads a pattern with no comment and refuses one with (FOER0000), and no group has a name (RX2, 2026-10-13). |
| regex | `regex-dialect-tiers` | `(find-symbol "+REGEX-DIALECT-ORDER+" "HEDDLE")` | heddle's +REGEX-DIALECT-ORDER+ by name, unexported; absent or renamed, REGEX-DIALECT leaves heddle's own default tier in force rather than ask for one heddle does not name (RX1, 2026-10-13). |
| regex | `regex-group-names` | `(find-symbol "REGEX-GROUP-NAMES" "HEDDLE")` | heddle's REGEX-GROUP-NAMES by name (regex40); absent, NIL — exact there, where `(?<' is FORX0002 (RX2, 2026-10-13). |
| regex | `regex-lookahead-groups` | `(find-symbol cl-xml-vocabularies/fn::name "HEDDLE")` | heddle's PARSE-REGEX, %AST-SOME-NODE-P and the RX-LOOKAROUND / RX-GROUP accessors by name, unexported (regex40): which groups lie in a lookahead, a question heddle's public surface does not answer yet; absent, NIL — exact there, where `(?=' is FORX0002 (RY2, 2026-10-13). |
| regex | `regex-reads-octets-p` | `(find-symbol "XPATH-REGEX-READS-OCTETS-P" "HEDDLE")` | heddle's XPATH-REGEX-READS-OCTETS-P by name, present only in a heddle that reads octets in place (3965e95 on); absent, no regex is known to read octets and every match is the string's (2026-10-10). |
| runtime | `%uninstalled-hook-error` | `(find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")` | Whether the evaluator is loaded, for the error message. |
| runtime | `record-field-arguments` | `(find-symbol "CONVERT-RECORD-FIELD-ARGUMENTS" "CL-XML-VOCABULARIES/EVAL")` | CONVERT-RECORD-FIELD-ARGUMENTS from the eval layer: a built-in record's field item converts its arguments to the field's declared types (internal record plan-0112); absent, they pass unconverted. |

## accessor-by-name (1)

| file | form | doors | reason |
|---|---|---|---|
| builder | `override-output-spec` | `(fdefinition (list 'setf cl-xml-vocabularies/xslt::accessor))` | A serialization parameter's setf accessor from the declared attribute table. |

## macro-time (2)

| file | form | doors | reason |
|---|---|---|---|
| environment | `(macrolet)` | `(intern (concatenate 'string "ENVIRONMENT-" (string name)))`<br>`(intern (concatenate 'string "STATIC-CONTEXT-" (string name)))` | Accessor names built once at load for the environment/static-context readers. |
| runtime | `with-xpath-context` | `(intern
 (format nil "XPATH-RUNTIME-~A" (symbol-name cl-xml-vocabularies/fn::slot))
 '#:cl-xml-vocabularies/f…` | Slot setter names built at macroexpansion. |

