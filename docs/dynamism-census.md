<!-- made: generated -->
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
| name-to-function | 14 | 16 |
| enum-from-string | 18 | 23 |
| name-to-symbol | 7 | 8 |
| layer-hook | 6 | 7 |
| accessor-by-name | 1 | 1 |
| macro-time | 2 | 3 |
| **unclassified** | **0** | 0 |
| **total** | **48** | **58** |

The `name-to-function` rows are the function-call door a compiled tier closes with a `(:call …)` head; the run-time half of `enum-from-string` is what AVTs reach; `layer-hook` rows are load-order artefacts that static linkage removes.

## name-to-function (14)

| file | form | doors | reason |
|---|---|---|---|
| environment | `env-resolve-function` | `(find-symbol local-name pkg)` | The call door: a function name resolved in its namespace package. |
| environment | `fn-40-only-symbols` | `(find-symbol (second row) pkg)`<br>`(find-symbol name (cl-xml-vocabularies/eqname:fn-home))` | The same door's VERSION half: each 4.0-only row's (prefix, local) resolved to the symbol it would name, so the gate compares symbols rather than spellings. Memoised; the rows come from a derived table, never from a caller. |
| eval | `build-fn-signature-index` | `(find-symbol local pkg)` | The 4.0 half of the signature index: each 4.0 row's (prefix, local) resolved to the symbol it would name, so only the rows this engine has BOUND are indexed. Rows come from a derived table, never from a caller. |
| eval | `call-site-resolution` | `(symbol-function fn-sym)` | The call door, memoised per call site: ENV-RESOLVE-FUNCTION's answer (and the arity oracle's symbol-function) reused while the namespace tables and language version are the same objects. |
| eval | `eval-builtin-call` | `(symbol-function fn-sym)` | symbol-function of the resolved name, then apply (EVAL-FUNCTION-CALL's built-in arm, moved out 2026-09-28). |
| eval | `eval-named-fn-ref` | `(symbol-function fn-sym)` | A named function reference (`f#2`) resolved to its symbol. Its stylesheet arm asks the stylesheet-function protocol since internal record of 2026-12-04 (decision of 2026-12-04), where it looked the XSLT layer's accessors up by name. |
| eval | `generate-call-ir-p` | `(find-symbol (or (fn-call-local-name # env) "")
             (cl-xml-vocabularies/eqname:fn-home))` | Is this (:call …) fn:generate? Its local name looked up as the fn: symbol, a cheap filter before ENV-RESOLVE-FUNCTION decides, for EVAL-FILTER's and fn:head's bounded prefix (internal record of 2026-11-04 S3). Static in a compiled tier: the call's name is a literal. |
| eval | `static-function-resolvable-p` | `(symbol-function fn-sym)` | The call door asked without calling: the arity oracle's symbol-function of the resolved name, as EVAL-BUILTIN-CALL asks it — the static analysis of a function body nothing calls (2026-10-09, U1). |
| eval | `try-generate-shortcut` | `(find-symbol local (cl-xml-vocabularies/eqname:fn-home))` | fn:head or fn:subsequence over an fn:generate call: the consumer's local name looked up as its fn: symbol, as TRY-FOR-EXPRESSION-SHORTCUT names its consumers by text (internal record of 2026-11-04 S3). |
| eval | `try-tally-shortcut` | `(find-symbol local (cl-xml-vocabularies/eqname:fn-home))` | fn:count / exists / empty / boolean / not over a path counted from the record columns: the consumer's local name looked up as its fn: symbol and compared with the function the call's name resolves to, as TRY-GENERATE-SHORTCUT names its consumers (internal record of 2026-12-07 R12, decision of 2026-12-07). Static in a compiled tier: the call's name is a literal. |
| sequences | `%coercible-function-arity` | `(symbol-function cl-xml-vocabularies/fn::f)` | A symbol standing for a function item, read through symbol-function. |
| sequences | `coerce-to-xpath-function` | `(symbol-function cl-xml-vocabularies/fn::f)`<br>`(symbol-function cl-xml-vocabularies/fn::*map-or-array-caller*)` | As above, at the coercion door. |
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
| eval | `%relabel-to-schema-type` | `(intern (string-upcase builtin-name) :keyword)` | A schema type's built-in ancestor's local name to its keyword, for XPath 4.0 relabeling (internal record of 2026-10-26 S8). |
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
| compiler | `%judge-prefixed-variable-references` | `(find-symbol cl-xml-vocabularies/xslt::local package)` | A prefixed variable reference's (namespace URI, local name) looked up as the symbol a global of that name IS — the namespace's registered home (CL-XML-XMLNS:FIND-NAMESPACE-PACKAGE since internal record of 2026-11-06, never a package of that name) and find-symbol, never intern: no package or no symbol means no such global (slice 4, 2026-10-04). |
| compiler | `compile-accumulator-header` | `(intern "value" cl-xml-vocabularies/eqname:*no-namespace-package*)` | The `value` QName interned in the no-namespace package, as every resolved name is spelled (moved from COMPILE-ACCUMULATOR with the rules, slice 3, 2026-10-04). |
| compiler | `xsl-element-in-force-p` | `(find-symbol cl-xml-vocabularies/xslt::local
             cl-xml-vocabularies/xslt::*xsl-vocabulary-package*)` | An xsl: element's local name to its symbol in the vocabulary package, whose element-tables mask answers which XSLT versions define it (internal record of 2026-11-30 R9); a name without a symbol searches the version's table. |
| eval | `schema-type-instance-of-p` | `(find-symbol (string-upcase (cl-xml-vocabularies/xsd:qname-local q)) :keyword)` | A schema type's QName to its key in the type registry. |
| exslt-common | `compile-exsl-document` | `(intern (string-upcase cl-xml-vocabularies/xslt::validation) :keyword)` | exsl:document's validation value (strict, lax, preserve, strip) interned as the keyword xsl:result-document's IR carries, as result-document's own compiler does (internal record of 2026-11-29, decision of 2026-11-29). |
| exslt-common | `register-exslt-common` | `(symbol-function (intern "node-set" cl-xml-vocabularies/xslt::home))`<br>`(intern "node-set" cl-xml-vocabularies/xslt::home)` | exsl:node-set's local name interned in the EXSLT common namespace's registered home and given its function (internal record of 2026-11-29, decision of 2026-10-06). |
| vocabulary | `xsl-element-symbol` | `(find-symbol cl-xml-vocabularies/xslt::local-name
             cl-xml-vocabularies/xslt::*xsl-vocabulary-pack…` | An xsl: element's local name to its symbol in the XSL vocabulary package. |

## layer-hook (6)

| file | form | doors | reason |
|---|---|---|---|
| regex | `%refuse-regex-step-limit` | `(find-symbol "REGEX-BACKTRACK-LIMIT-EXCEEDED" "HEDDLE")` | STAYS: a heddle version's name, resolved in the pinned heddle by name-lookups-resolve (internal record of 2026-12-04). heddle's REGEX-BACKTRACK-LIMIT-EXCEEDED by name, present only in a heddle with the backtracking step limit (5a3ee35 on); absent, the handler (XPDY0130 since RY2, FOER0000 before) declines every condition (2026-10-09). |
| regex | `heddle-accepts-key-p` | `(find-symbol cl-xml-vocabularies/fn::function-name "HEDDLE")`<br>`(fdefinition symbol)` | STAYS: a heddle version's names, the function's name its caller's (a non-literal the census classes here, internal record of 2026-12-04). a heddle function and its keyword argument by name and lambda list — COMPILE-XPATH-REGEX's :COMMENTS, REGEX-GROUP-NAMES — present only in heddle's regex40 branch; absent, the flag c reads a pattern with no comment and refuses one with (FOER0000), and no group has a name (RX2, 2026-10-13). |
| regex | `regex-dialect-tiers` | `(find-symbol "+REGEX-DIALECT-ORDER+" "HEDDLE")` | STAYS: a heddle version's name, resolved in the pinned heddle by name-lookups-resolve (internal record of 2026-12-04). heddle's +REGEX-DIALECT-ORDER+ by name, unexported; absent or renamed, REGEX-DIALECT leaves heddle's own default tier in force rather than ask for one heddle does not name (RX1, 2026-10-13). |
| regex | `regex-group-names` | `(find-symbol "REGEX-GROUP-NAMES" "HEDDLE")` | STAYS: a heddle version's name, resolved in the pinned heddle by name-lookups-resolve (internal record of 2026-12-04). heddle's REGEX-GROUP-NAMES by name (regex40); absent, NIL — exact there, where `(?<' is FORX0002 (RX2, 2026-10-13). |
| regex | `regex-lookahead-groups` | `(find-symbol cl-xml-vocabularies/fn::name "HEDDLE")` | STAYS: a heddle version's names, a literal list mapped, each resolved in the pinned heddle by name-lookups-resolve (internal record of 2026-12-04). heddle's PARSE-REGEX, %AST-SOME-NODE-P and the RX-LOOKAROUND / RX-GROUP accessors by name, unexported (regex40): which groups lie in a lookahead, a question heddle's public surface does not answer yet; absent, NIL — exact there, where `(?=' is FORX0002 (RY2, 2026-10-13). |
| regex | `regex-reads-octets-p` | `(find-symbol "XPATH-REGEX-READS-OCTETS-P" "HEDDLE")` | STAYS: a heddle version's name, resolved in the pinned heddle by name-lookups-resolve (internal record of 2026-12-04). heddle's XPATH-REGEX-READS-OCTETS-P by name, present only in a heddle that reads octets in place (3965e95 on); absent, no regex is known to read octets and every match is the string's (2026-10-10). |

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

