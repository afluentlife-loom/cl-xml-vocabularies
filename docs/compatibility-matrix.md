# Compatibility matrix: what the engine does not support, and why

Read from two kinds of record, none of it written by hand:
docs/declined-features.md (the cases each W3C corpus skips that no suite of a gate
ran, with the decision behind each) and the booking files the gate's 4.0
and band suites judge against (the failing cases booked by name).
tools/release-scorecard.lisp (RENDER-MATRIX) builds this page from them, and
the gate suite release-scorecard holds it to them. The other bookings are
ceilings in Lisp source — XSLT 3.0's in test/xslt30-driver.lisp, QT3's bands
in test/qt3-driver.lisp, SPARQL's in test/sparql-dawg/manifest.lisp — counted
in docs/release-scorecard.md's booked column as the gate ran them.

Each row below is one feature, or one kind of case, with the cases it holds
per corpus. Verdicts: principled, a spec option, version or
implementation-defined choice taken on purpose; harness, a choice about what
the gate runs; gap, the engine cannot do what the case asks (gaps first).

## Not supported: declined features and gaps

What the engine does not do: an optional feature it does not claim, an
extension not loaded, a Unicode version it does not ship, or a gap.

| feature or kind of case | qt3 | qt4 | xslt30 | xslt40 | verdict | why |
|---|---:|---:|---:|---:|---|---|
| unimplemented/xslt40/mode | — | — | — | 1 | gap | +SKIP-REASON-CAUSES+: the XSLT driver's unimplemented reasons, one cause per set |
| feature fullText | — | 685 | — | — | principled | decision of 2026-11-09 (internal record of 2026-11-15 D2): XQuery and XPath Full Text 3.0 is not claimed |
| feature staticTyping | 75 | 104 | — | — | principled | docs/static-typing-scope.md option A (2026-08-31): the Static Typing Feature is optional (XPath 3.1 §4.1) and not claimed |
| unicode-version | — | 5 | — | — | principled | decision of 2026-12-04 (David, 2026-12-04): the engine carries Unicode 15.1 only, beside seven versions up to 9.0 it ships for the cases that name one; these cases name 6.1, 15.0, 16.0, 17.0 or 18.0, and stay skipped though the two at 6.1 and 15.0 (format-integer-101, re01112) would pass at 15.1 (internal record of 2026-12-04 F8) |
| feature binary | — | — | — | 1 | principled | intel-ex E4 (2026-10-23): EXPath Binary and File are optional systems, out of the core figure when not loaded |

## Cases written for another processor or another version

Not a missing feature: each case is for a processor that LACKS something
this engine has (schema awareness, XSD 1.1, backwards compatibility, ...),
or for another version of the specification, or for another
implementation-defined choice than this engine's.

| feature or kind of case | qt3 | qt4 | xslt30 | xslt40 | verdict | why |
|---|---:|---:|---:|---:|---|---|
| a case for another version of the spec | 167 | 169 | 111 | 139 | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| another-processors-case/xsd-1.0 | 38 | 79 | — | — | principled | decision of 2026-11-23 (internal record of 2026-11-23; decision of 2026-11-12, internal record of 2026-11-12): a case pinned to XML Schema 1.0, where the engine implements XML Schema 1.1 |
| case-for-processor-without-feature | 26 | 33 | — | — | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| a case for a processor without schema_aware | — | — | 22 | 22 | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| a case for a processor without XSD_1.1 | — | — | 5 | 9 | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| implementation-defined: year_component_values=support year above 9999 | — | — | 7 | 7 | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| a case for a processor without backwards_compatibility | — | — | 6 | 6 | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| implementation-defined: year_component_values=support negative year | — | — | 6 | 6 | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| another-processors-case | 2 | 9 | — | — | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| a case for a processor without disabling_output_escaping | — | — | 5 | 5 | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| implementation-defined: package_version_resolution=lowest_version | — | — | 4 | 4 | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| a case for a processor without XML_1.1 | — | — | 2 | 2 | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| a case for a processor without dynamic_evaluation | — | — | 2 | 2 | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| implementation-defined: default_html_version=4 | — | — | 2 | 2 | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| implementation-defined: year_component_values=support year zero | — | — | 2 | 2 | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| a case for a processor without XPath_3.1 | — | — | 1 | 1 | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| a case for a processor without streaming | — | — | 1 | 1 | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |

## Not run by the gate

A choice about what the gate runs, not about the engine.

| feature or kind of case | qt3 | qt4 | xslt30 | xslt40 | verdict | why |
|---|---:|---:|---:|---:|---|---|
| no-network | 1 | 1 | 1 | 1 | harness | decision of 2026-11-27 (internal record of 2026-11-27): a case retrieving a body no suite ships, skipped by name under the network mock (NETWORK-MOCK-UNSHIPPED), no capture; every remote_http case was declined from G2 (2026-10-10) until then |
| kept-out | 1 | 1 | — | — | harness | David's D14 (DQ4, 2026-10-15): app-Demos itunes, for its allocation |
| route/qt3-bands | — | 2 | — | — | harness | decision of 2026-11-27 (internal record of 2026-11-28): a 3.1-only QT4 case that is a QT3 case too (test/qt4-31-band-twins.sexp), which qt4-31-band skips because a QT3 band runs it in the same gate: counted once, by QT3 |
| unicode-version-contradicted | 2 | — | — | — | harness | internal record of 2026-12-04: QT3's fn-lower-case-19 and fn-upper-case-19 name Unicode 7.0 and expect Unicode 6's mapping; QT4 corrected its copies and runs them (+QT3-UNICODE-VERSION-CONTRADICTED+) |
| assertion-parses-empty-result | 1 | — | — | — | harness | internal record of 2026-12-04: QT3's fn-transform-43 parses every result document as XML, the principal one too, which is an XML declaration alone; QT4 corrected its copy, which passes |

All three sections together hold every row of docs/declined-features.md, each case once:

| | qt3 | qt4 | xslt30 | xslt40 |
|---|---:|---:|---:|---:|
| **declined, total** | **313** | **1,088** | **177** | **211** |

## Known failures, booked by name

What the gate's 4.0 and band suites hold as failing, from their tracked
booking files: a booked case is one the engine fails today and the gate
expects to fail, so a new failure (or a booked case that starts passing)
turns the gate red.

| booking file | judged by | corpus | measured | sets | sets with failures | booked failures | skip ceilings |
|---|---|---|---|---:|---:|---:|---:|
| test/qt4-gate.sexp | qt4-gate | qt4tests | 2026-11-23, Intel, play/intel-dvm: internal record of 2026-11-23 (decision of 2026-11-23) on main f098de17 | 749 | 82 | 247 | 1,656 |
| test/qt4-31-band.sexp | qt4-31-band | qt4 | 2026-11-29, the x86-64 Intel Mac, play/intel-x1b: base 5d7b799e + internal record of 2026-11-29 S2 | 129 | 2 | 2 | 507 |
| test/xslt30-10-band.sexp | xslt30-10-band | xslt30 | 2026-11-29, the x86-64 Intel Mac, play/intel-bcg: base ee67290e + internal record of 2026-11-29 S2 | 7 | 7 | 12 | 0 |
| test/xslt40-gate.sexp | xslt40-gate | xslt40-test | 2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b | 250 | 58 | 161 | 1,292 |
| test/xslt40-30-band.sexp | xslt40-30-band | xslt40 | 2026-12-01, the x86-64 Intel Mac, play/intel-fwc: base 92b92ab4 + internal record of 2026-12-01 S2 | 30 | 2 | 2 | 0 |
| test/xslt40-regex20-band.sexp | xslt40-regex20-band | xslt40 | 2026-11-28, the x86-64 Intel Mac, play/intel-vbt: base 80cac50c + internal record of 2026-11-28 S2 | 1 | 1 | 2 | 4 |

### test/qt4-gate.sexp

| set | booked failures | how they fail |
|---|---:|---|
| fn/contains.xml | 1 | 1 a dynamic error raised |
| fn/deep-equal.xml | 15 | 12 a wrong answer |
| fn/doc.xml | 2 | 2 another error raised |
| fn/doc-available.xml | 1 | 1 another error raised |
| fn/duration-to-seconds.xml | 2 | 2 a dynamic error raised |
| fn/element-to-map.xml | 2 | 2 a wrong answer |
| fn/filter.xml | 1 | 1 a dynamic error raised |
| fn/format-date.xml | 1 | 1 a wrong answer |
| fn/html-doc.xml | 1 | 1 an error the case expects is not raised |
| fn/invisible-xml.xml | 16 | 10 a function does not resolve |
| fn/json-to-xml.xml | 1 | 1 a wrong answer |
| fn/load-xquery-module.xml | 4 | 4 a dynamic error raised |
| fn/location.xml | 5 | 4 a function does not resolve |
| fn/map-to-element.xml | 2 | 2 a wrong answer |
| fn/matches.xml | 1 | 5 a wrong answer |
| fn/op.xml | 2 | 2 a dynamic error raised |
| fn/parse-QName.xml | 1 | 1 a dynamic error raised |
| fn/parse-xml.xml | 1 | 1 a wrong answer |
| fn/resolve-uri.xml | 1 | 1 an error the case expects is not raised |
| fn/serialize.xml | 4 | 3 a wrong answer |
| fn/string-length.xml | 1 | 1 a wrong answer |
| fn/system-properties.xml | 1 | 1 a wrong answer |
| fn/transform.xml | 4 | 3 a dynamic error raised |
| fn/update.xml | 1 | 1 a wrong answer |
| fn/uri-collection.xml | 3 | 2 a dynamic error raised |
| fn/xml-to-json.xml | 1 | 1 a dynamic error raised |
| fn/xsd-validator.xml | 2 | 1 an error the case expects is not raised |
| prod/AxisStep.J.xml | 1 | 1 syntax refused |
| prod/CompAttrConstructor.xml | 1 | 1 syntax refused |
| prod/CompElemConstructor.xml | 1 | 1 syntax refused |
| prod/CompNamespaceConstructor.xml | 1 | 1 syntax refused |
| prod/CompPIConstructor.xml | 1 | 1 syntax refused |
| prod/ContextValueDecl.xml | 1 | 1 another error raised |
| prod/DirectConstructor.xml | 1 | 1 an error the case expects is not raised |
| prod/DynamicFunctionCall.xml | 3 | 3 a dynamic error raised |
| prod/GroupByClause.xml | 1 | 1 a dynamic error raised |
| prod/ItemTypeDecl.xml | 2 | 1 another error raised |
| prod/Literal.xml | 2 | 2 syntax refused |
| prod/NamedRecordTypeDecl.xml | 2 | 1 an error the case expects is not raised |
| prod/OrderByClause.xml | 1 | 1 a wrong answer |
| prod/PathExpr.J.xml | 1 | 1 a dynamic error raised |
| prod/SequenceType.xml | 1 | 1 syntax refused |
| prod/VarDecl.xml | 4 | 4 another error raised |
| misc/BuiltInKeywords.xml | 2 | 2 a function does not resolve |
| misc/HigherOrderFunctions.xml | 1 | 1 a dynamic error raised |
| misc/HtmlTestSuite.xml | 2 | 2 a wrong answer |
| misc/JMESPathTestSuite.xml | 2 | 2 a wrong answer |
| misc/JSONPathTestSuite.xml | 1 | 1 syntax refused |
| misc/XMLEdition.xml | 1 | 1 syntax refused |
| ser/method-adaptive.xml | 1 | 1 a wrong answer |
| ser/method-xml.xml | 1 | 1 a wrong answer |
| app/CatalogCheck.xml | 2 | 2 a wrong answer |
| app/Demos.xml | 1 | 1 a dynamic error raised |
| app/Walmsley.xml | 1 | 1 a wrong answer |
| app/fo-spec-examples.xml | 4 | 2 a function does not resolve |
| bin/from-octets.xml | 4 | 4 another error raised |
| bin/pack-double.xml | 2 | 2 another error raised |
| bin/pack-float.xml | 1 | 1 another error raised |
| bin/pack-integer.xml | 2 | 2 another error raised |
| bin/pad-left.xml | 3 | 3 another error raised |
| bin/pad-right.xml | 3 | 3 another error raised |
| bin/unpack-double.xml | 2 | 2 another error raised |
| bin/unpack-float.xml | 2 | 2 another error raised |
| bin/unpack-integer.xml | 2 | 2 another error raised |
| bin/unpack-unsigned-integer.xml | 2 | 2 another error raised |
| file/file.xml | 21 | 10 a dynamic error raised |
| upd/FunctionDeclaration.xml | 8 | 5 an error the case expects is not raised |
| upd/InsertExpressions.xml | 3 | 2 another error raised |
| upd/DeleteExpressions.xml | 1 | 1 an error the case expects is not raised |
| upd/ReplaceNode.xml | 2 | 1 another error raised |
| upd/ReplaceValue.xml | 2 | 1 another error raised |
| upd/RenameExpressions.xml | 2 | 1 a wrong answer |
| upd/TransformExpressions.xml | 7 | 6 an error the case expects is not raised |
| upd/TransformWith.xml | 1 | 1 a wrong answer |
| upd/UpdatingFunctions.xml | 1 | 1 an error the case expects is not raised |
| upd/UpdatingFunctionCall.xml | 1 | 1 an error the case expects is not raised |
| upd/TypeswitchExpression.xml | 9 | 7 an error the case expects is not raised |
| upd/ConditionalExpression.xml | 10 | 8 an error the case expects is not raised |
| upd/CommaExpression.xml | 9 | 8 an error the case expects is not raised |
| upd/FunctionCall.xml | 5 | 5 another error raised |
| upd/OtherExpressions.xml | 16 | 13 an error the case expects is not raised |
| upd/fnput-document.xml | 6 | 4 a dynamic error raised |

### test/qt4-31-band.sexp

| set | booked failures | how they fail |
|---|---:|---|
| fn/namespace-uri-for-prefix.xml | 1 | 1 a wrong answer |
| prod/VarDecl.xml | 1 | 1 an error the case expects is not raised |

### test/xslt30-10-band.sexp

| set | booked failures | how they fail |
|---|---:|---|
| mode | 1 | 1 an error the case expects is not raised |
| package-version | 1 | 1 another error raised |
| import | 2 | 2 an error the case expects is not raised |
| include | 1 | 1 an error the case expects is not raised |
| strip-space | 1 | 1 another error raised |
| apply-templates | 5 | 5 an error the case expects is not raised |
| bug | 1 | 1 an error the case expects is not raised |

### test/xslt40-gate.sexp

| set | booked failures | how they fail |
|---|---:|---|
| capture | 2 | 2 a static error raised |
| match | 1 | 1 syntax refused |
| mode | 3 | 2 another error raised |
| priority | 11 | 7 a wrong answer |
| static | 1 | 1 another error raised |
| use-when | 1 | 1 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably: use-when-4003 uses XPath 4.0's `declare namespace' prologue inside a use-when, which this XPath parser does not read, so its prefix is unbound (XPST0081 where the case expects XPST0017). use-when-4001, which handed fn:parse-html a node (XPTY0004), passes since internal record of 2026-11-09 S3 (the call door reads fn:parse-html's choice-typed $html) and left the row at i75's re-booking (2026-11-10) |
| character-map | 5 | 4 a function does not resolve |
| context-item | 1 | 1 another error raised |
| expose | 1 | 1 another error raised |
| function | 3 | 2 another error raised |
| import-schema | 2 | 2 other |
| output | 1 | 1 a wrong answer |
| override | 1 | 1 another error raised |
| package | 1 | 1 another error raised |
| package-location | 6 | 5 a static error raised |
| strip-space | 1 | 1 a wrong answer |
| variable | 2 | 1 a static error raised |
| higher-order-functions | 2 | 1 a function does not resolve |
| base-uri | 2 | 2 a dynamic error raised |
| current-output-uri | 1 | 1 a wrong answer |
| document | 4 | 4 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably — corpus against the draft, none an engine gap. -4012 names bib-invalid.xml, which the corpus does not ship: FODC0002 before any DTD is read, corpus (internal record of 2026-10-29 S4). -4045, strict validation with no schema imported: XTTE1512, as the xsl:copy-of the draft defines it by gives (`there is no matching top-level declaration in the schema'). -4066 expects FODC0002 where strict validation against the imported bib.xsd succeeds: F&O 4.0 §17.1.1, use-xsi-schema-location false, `Any xsi:schemaLocation and xsi:noNamespaceSchemaLocation attributes in the document are ignored', so spec-correct (internal record of 2026-10-29 S4). -4067's catalogue asserts '4' of a type-annotation name while its stylesheet's own result block says FODC0002. Until internal record of 2026-11-09 this reason said 12 and that this processor has no DTD validation |
| extension-functions | 1 | 1 another error raised |
| format-date-en | 1 | 1 a wrong answer |
| format-number | 1 | 1 a wrong answer |
| key | 2 | 2 a wrong answer |
| load-xquery-module | 1 | 1 another error raised |
| system-property | 1 | 1 a wrong answer |
| transform | 1 | 1 a wrong answer |
| unparsed-text | 1 | 1 syntax refused |
| analyze-string | 4 | 2 a function does not resolve |
| array | 6 | 6 failing when re-booked on 2026-12-11, stably: array-024 and array-026 pass now that a lower-version stylesheet takes the processor's own version by default, and array-025 still fails under it, its cause there not yet classified. Until then 8 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably — none an engine gap: corpus vs draft (David 2026-10-17: follow the draft), array-013, -015, -020 and -022 read ?value on array:members' results, an earlier draft's map shape where the current one returns JNodes (F&O 4.0 §15.2.18, `Delivers the contents of an array as a sequence of JNodes' |
| call-template-ext | 1 | 1 a dynamic error raised |
| choose | 2 | 2 another error raised |
| evaluate | 2 | 1 another error raised |
| for-each | 3 | 3 a dynamic error raised |
| merge | 11 | 5 a dynamic error raised |
| message | 1 | 1 another error raised |
| next-match | 1 | 1 another error raised |
| number | 1 | 1 a wrong answer |
| result-document | 1 | 1 a wrong answer |
| text | 1 | 1 failing when re-booked on 2026-12-11, stably: text-008 passes now that a lower-version stylesheet takes the processor's own version by default, and text-007 still fails under it, its cause there not yet classified. Until then 2 failing when re-booked (2026-10-17, the x86-64 Linux machine, play/wsl-x42 X42a |
| try | 1 | an error the case expects is not raised. try-044, -045 and -046 unbooked 2026-12-07 (internal record of 2026-12-07, decision of 2026-12-07(a)): XSLT 4.0's catch variables are declared at the 4.0 processor level whatever the stylesheet's version |
| xsl-record | 18 | 18 failing when re-booked (2026-10-17, the x86-64 Linux machine, play/wsl-x42 X42c), stably — every case needs xsl:record, which the tracked XSLT 4.0 draft (specs/xslt-40.xml, spec-queries :xslt-elements) does not define (it has xsl:record-type), so +XSLT-40-DEFINED-ELEMENTS+ has none: 16 are XTSE0010 `xsl:record is not an XSLT element' (003, 004, 405 and 410 expect another code their xsl:record would raise) |
| catalog | 5 | 3 a dynamic error raised |
| docbook | 2 | 2 a dynamic error raised |
| embedded-stylesheet | 1 | 1 syntax refused |
| error | 8 | 8 another error raised |
| sf-reverse | 1 | 1 a wrong answer |
| si-apply-templates | 1 | 1 a wrong answer |
| si-fork | 2 | 1 an error the case expects is not raised |
| si-result-document | 1 | 1 a wrong answer |
| sx-GeneralComp-eq | 6 | 6 a wrong answer |
| sx-IfExpr | 1 | 1 a wrong answer |
| sx-MapExpr | 1 | 1 another error raised |
| arrays | 3 | 2 a dynamic error raised |
| maps | 2 | 1 another error raised |
| record | 8 | 8 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably — XPath 4.0 records, corpus vs draft (David 2026-10-17: follow the draft). record-003/-005 coerce a map with an extra key to a record, which the draft refuses (`A map containing an entry whose key is not the name of a declared field cannot be coerced to the record type'). record-004/-009/-021 write `*' and `field?' record syntax the grammar does not have (`Extensible map types are dropped'). record-019 expects item()+ as the default field type |
| type-alias | 5 | 4 another error raised |

### test/xslt40-30-band.sexp

| set | booked failures | how they fail |
|---|---:|---|
| variable | 1 | 1 another error raised |
| type-alias | 1 | 1 another error raised |

### test/xslt40-regex20-band.sexp

| set | booked failures | how they fail |
|---|---:|---|
| regex-syntax-xslt20 | 2 | 2 a wrong answer |

## Text and corpus in dispute

Cases that PASS because the engine follows the test corpus where the
tracked specification text says otherwise, by a decision resting on public
evidence that the corpus is the agreed intent. Each table's own
documentation quotes both texts and links the evidence
(test/cause-classes.lisp, class in-dispute).

| table | cause | cases |
|---|---|---|
| +UNION-PRIORITY-IN-DISPUTE-BOOKINGS+ | union-priority-maximum | next-match next-match-025a, next-match next-match-026a, apply-templates conflict-resolution-1901a, match match-247 |
