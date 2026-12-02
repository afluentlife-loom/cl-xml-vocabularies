;;;; test/qt4-31-band.sexp — the qt4 corpus booked for the gate (test/gate-40.lisp).
;;;; Measured 2026-11-29, the Intel, play/intel-x1b: base 5d7b799e + internal record plan-0614 S2. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —
;;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])
(:corpus "qt4"
 :measured "2026-11-29, the Intel, play/intel-x1b: base 5d7b799e + internal record plan-0614 S2"
 :sets
 (
  ("fn/analyze-string.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/apply.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/base-uri.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/codepoints-to-string.xml" :fail nil :skip 10
   :reason "clean")
  ("fn/collection.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/compare.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/concat.xml" :fail nil :skip 5
   :reason "clean")
  ("fn/deep-equal.xml" :fail nil :skip 4
   :reason "clean")
  ("fn/distinct-values.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/doc.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/doc-available.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/filter.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/for-each.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/for-each-pair.xml" :fail nil :skip 4
   :reason "clean")
  ("fn/format-date.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/format-dateTime.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/format-time.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/function-lookup.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/index-of.xml" :fail nil :skip 7
   :reason "clean")
  ("fn/json-doc.xml" :fail nil :skip 4
   :reason "clean")
  ("fn/json-to-xml.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/load-xquery-module.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/max.xml" :fail nil :skip 16
   :reason "clean")
  ("fn/matches.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/matches.re.xml" :fail nil :skip 27
   :reason "clean")
  ("fn/min.xml" :fail nil :skip 19
   :reason "clean")
  ("fn/namespace-uri-for-prefix.xml" :fail ("fn-namespace-uri-for-prefix-24") :skip 0
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-x1b: base 5d7b799e + internal record plan-0614 S2): 1 a wrong answer; at 3.1 (internal record plan-0614): fn-namespace-uri-for-prefix-24 fn-namespace-uri-for-prefix-24 [xr]: assert-empty (got \"\") [gap unexplained/qt4/fn/namespace-uri-for-prefix.xml]")
  ("fn/normalize-space.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/normalize-unicode.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/number.xml" :fail nil :skip 6
   :reason "clean")
  ("fn/parse-json.xml" :fail nil :skip 12
   :reason "clean")
  ("fn/parse-xml.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/random-number-generator.xml" :fail nil :skip 4
   :reason "clean")
  ("fn/remove.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/replace.xml" :fail nil :skip 7
   :reason "clean")
  ("fn/resolve-uri.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/serialize.xml" :fail nil :skip 8
   :reason "clean")
  ("fn/string-join.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/string-length.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/tokenize.xml" :fail nil :skip 5
   :reason "clean")
  ("fn/transform.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/unparsed-text.xml" :fail nil :skip 10
   :reason "clean")
  ("fn/unparsed-text-available.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/unparsed-text-lines.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/uri-collection.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/xml-to-json.xml" :fail nil :skip 6
   :reason "clean")
  ("map/get.xml" :fail nil :skip 0
   :reason "clean")
  ("map/merge.xml" :fail nil :skip 1
   :reason "clean")
  ("map/put.xml" :fail nil :skip 0
   :reason "clean")
  ("array/filter.xml" :fail nil :skip 0
   :reason "clean")
  ("array/for-each.xml" :fail nil :skip 1
   :reason "clean")
  ("array/for-each-pair.xml" :fail nil :skip 1
   :reason "clean")
  ("xs/error.xml" :fail nil :skip 2
   :reason "clean")
  ("xs/hexBinary.xml" :fail nil :skip 0
   :reason "clean")
  ("op/base64Binary-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/base64Binary-less-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/base64Binary-greater-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/concat.xml" :fail nil :skip 0
   :reason "clean")
  ("op/dayTimeDuration-greater-than.xml" :fail nil :skip 12
   :reason "clean")
  ("op/dayTimeDuration-less-than.xml" :fail nil :skip 6
   :reason "clean")
  ("op/divide-dayTimeDuration.xml" :fail nil :skip 5
   :reason "clean")
  ("op/divide-yearMonthDuration.xml" :fail nil :skip 2
   :reason "clean")
  ("op/duration-equal.xml" :fail nil :skip 32
   :reason "clean")
  ("op/hexBinary-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/hexBinary-greater-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/hexBinary-less-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/multiply-dayTimeDuration.xml" :fail nil :skip 4
   :reason "clean")
  ("op/multiply-yearMonthDuration.xml" :fail nil :skip 2
   :reason "clean")
  ("op/node-after.xml" :fail nil :skip 0
   :reason "clean")
  ("op/node-before.xml" :fail nil :skip 0
   :reason "clean")
  ("op/QName-equal.xml" :fail nil :skip 4
   :reason "clean")
  ("op/same-key.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/Annotation.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/ArrowExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.xml" :fail nil :skip 12
   :reason "clean")
  ("prod/AxisStep.ancestor.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.ancestor-or-self.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.following.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.following-sibling.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.preceding.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.preceding-sibling.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/CastableExpr.xml" :fail ("CastableAs653a" "CastableAs654a") :skip 6
   :reason "2 failing when booked (2026-11-29, the Intel, play/intel-x1b: base 5d7b799e + internal record plan-0614 S2): 2 a wrong answer; at 3.1 (internal record plan-0614): CastableAs653a CastableAs653a [xr]: assert-false (got :TRUE) [gap unexplained/qt4/prod/CastableExpr.xml]; CastableAs654a CastableAs654a [xr]: assert-false (got :TRUE) [gap unexplained/qt4/prod/CastableExpr.xml]")
  ("prod/CastExpr.xml" :fail nil :skip 31
   :reason "clean")
  ("prod/CastExpr.derived.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/CompAttrConstructor.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CompElemConstructor.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CompNamespaceConstructor.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/CompPIConstructor.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/ContextItemDecl.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/DecimalFormatDecl.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/DefaultNamespaceDecl.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/ExtensionExpr.xml" :fail nil :skip 21
   :reason "clean")
  ("prod/ForClause.xml" :fail nil :skip 5
   :reason "clean")
  ("prod/FunctionCall.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/FunctionDecl.xml" :fail nil :skip 8
   :reason "clean")
  ("prod/GroupByClause.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/InlineFunctionExpr.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/InstanceofExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/LetClause.xml" :fail nil :skip 10
   :reason "clean")
  ("prod/Literal.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/Lookup.xml" :fail nil :skip 5
   :reason "clean")
  ("prod/MapConstructor.xml" :fail nil :skip 5
   :reason "clean")
  ("prod/MapType.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ModuleImport.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/NamedFunctionRef.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/NodeTest.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/PathExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/Predicate.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/QuantifiedExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/StepExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/SwitchExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/TreatExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/TryCatchExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/UnaryLookup.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/ValidateExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/VarDecl.xml" :fail ("vardeclerr-3") :skip 1
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-x1b: base 5d7b799e + internal record plan-0614 S2): 1 an error the case expects is not raised; at 3.1 (internal record plan-0614): vardeclerr-3 vardeclerr-3 [xr]: error XPST0008 (skipped) — undeclared missing refusal (got 2) [gap unexplained/qt4/prod/VarDecl.xml]")
  ("prod/VarDecl.external.xml" :fail nil :skip 8
   :reason "clean")
  ("prod/VarDefaultValue.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/VersionDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/CombinedErrorCodes.xml" :fail nil :skip 8
   :reason "clean")
  ("misc/HigherOrderFunctions.xml" :fail nil :skip 6
   :reason "clean")
  ("misc/JsonTestSuite.xml" :fail nil :skip 0
   :reason "clean")
  ("ser/method-adaptive.xml" :fail nil :skip 40
   :reason "clean")
  ("ser/method-html.xml" :fail nil :skip 3
   :reason "clean")
  ("ser/method-json.xml" :fail nil :skip 5
   :reason "clean")
  ("ser/method-text.xml" :fail nil :skip 2
   :reason "clean")
  ("ser/method-xhtml.xml" :fail nil :skip 4
   :reason "clean")
  ("ser/method-xml.xml" :fail nil :skip 2
   :reason "clean")
  ("app/Walmsley.xml" :fail nil :skip 1
   :reason "clean")))
