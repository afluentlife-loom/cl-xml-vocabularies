# Declined features and skipped causes, per corpus

Which optional features and dependencies the engine declines, and every other
cause a gate skips a case under, per corpus (QT3, QT4, XSLT 3.0, XSLT 4.0): the
cases each holds — counted once, and only when no suite of the same gate ran
the case — with its class, kind and verdict and the decision or record behind
it. Verdicts: principled, a spec option, version or implementation-defined
choice taken on purpose; harness, a choice about what the gate runs, not about
the engine; gap, the engine cannot do what the case asks (internal record of 2026-11-27 (c)).
A route is not a decline: a case one suite skips because another suite of
the same gate runs it (route/xquery-band, route/qt3-bands) is counted only
if no suite ran it (internal record of 2026-11-28).

The query is tools/declined-features.lisp, its declarations
data/declined-features.sexp. The gate suite declined-features rebuilds each
corpus's block below from the corpora a gate ran, and is red when the block
differs from this file or a cause has no declaration; rewrite the file with
DECLINED-FEATURES:WRITE-TABLE from a gate's results stream.

## qt3

| cases | cause | reason | declined feature | class | kind | verdict | declined by |
|---:|---|---|---|---|---|---|---|
| 129 | other-spec-version | other-xquery-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 75 | unsupported-feature-declined | unsupported-feature | staticTyping | decided-scope | declined-feature | principled | docs/static-typing-scope.md option A (2026-08-31): the Static Typing Feature is optional (XPath 3.1 §4.1) and not claimed |
| 38 | another-processors-case/xsd-1.0 | xsd-version | — | spec-correct | another-processor | principled | decision of 2026-11-23 (internal record of 2026-11-23; decision of 2026-11-12, internal record of 2026-11-12): a case pinned to XML Schema 1.0, where the engine implements XML Schema 1.1 |
| 36 | other-spec-version | other-xpath-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 26 | case-for-processor-without-feature | dependency-satisfied | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 2 | another-processors-case | dependency-satisfied | — | spec-correct | another-processor | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| 2 | other-spec-version | xml-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 2 | unicode-version-contradicted | unicode-version-contradicted | — | corpus | harness-scope | harness | internal record of 2026-12-04: QT3's fn-lower-case-19 and fn-upper-case-19 name Unicode 7.0 and expect Unicode 6's mapping; QT4 corrected its copies and runs them (+QT3-UNICODE-VERSION-CONTRADICTED+) |
| 1 | assertion-parses-empty-result | assertion | — | corpus | harness-scope | harness | internal record of 2026-12-04: QT3's fn-transform-43 parses every result document as XML, the principal one too, which is an XML declaration alone; QT4 corrected its copy, which passes |
| 1 | kept-out | kept-out | — | decided-scope | harness-scope | harness | David's D14 (DQ4, 2026-10-15): app-Demos itunes, for its allocation |
| 1 | no-network | network-body-unshipped | — | environment | environment | harness | decision of 2026-11-27 (internal record of 2026-11-27): a case retrieving a body no suite ships, skipped by name under the network mock (NETWORK-MOCK-UNSHIPPED), no capture; every remote_http case was declined from G2 (2026-10-10) until then |
| **313** | total: cases qt3 skips and no suite of the gate ran | | | | | | |

## qt4

| cases | cause | reason | declined feature | class | kind | verdict | declined by |
|---:|---|---|---|---|---|---|---|
| 685 | unsupported-feature-declined | unsupported-feature | fullText | decided-scope | declined-feature | principled | decision of 2026-11-09 (internal record of 2026-11-15 D2): XQuery and XPath Full Text 3.0 is not claimed |
| 130 | other-spec-version | other-xquery-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 104 | unsupported-feature-declined | unsupported-feature | staticTyping | decided-scope | declined-feature | principled | docs/static-typing-scope.md option A (2026-08-31): the Static Typing Feature is optional (XPath 3.1 §4.1) and not claimed |
| 79 | another-processors-case/xsd-1.0 | xsd-version | — | spec-correct | another-processor | principled | decision of 2026-11-23 (internal record of 2026-11-23; decision of 2026-11-12, internal record of 2026-11-12): a case pinned to XML Schema 1.0, where the engine implements XML Schema 1.1 |
| 36 | other-spec-version | other-xpath-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 33 | case-for-processor-without-feature | dependency-satisfied | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 9 | another-processors-case | dependency-satisfied | — | spec-correct | another-processor | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| 5 | unicode-version | unicode-version | — | environment | environment | principled | decision of 2026-12-04 (David, 2026-12-04): the engine carries Unicode 15.1 only, beside seven versions up to 9.0 it ships for the cases that name one; these cases name 6.1, 15.0, 16.0, 17.0 or 18.0, and stay skipped though the two at 6.1 and 15.0 (format-integer-101, re01112) would pass at 15.1 (internal record of 2026-12-04 F8) |
| 2 | other-spec-version | xml-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 2 | route/qt3-bands | qt3-twin | — | decided-scope | route | harness | decision of 2026-11-27 (internal record of 2026-11-28): a 3.1-only QT4 case that is a QT3 case too (test/qt4-31-band-twins.sexp), which qt4-31-band skips because a QT3 band runs it in the same gate: counted once, by QT3 |
| 1 | kept-out | kept-out | — | decided-scope | harness-scope | harness | David's D14 (DQ4, 2026-10-15): app-Demos itunes, for its allocation |
| 1 | no-network | network-body-unshipped | — | environment | environment | harness | decision of 2026-11-27 (internal record of 2026-11-27): a case retrieving a body no suite ships, skipped by name under the network mock (NETWORK-MOCK-UNSHIPPED), no capture; every remote_http case was declined from G2 (2026-10-10) until then |
| 1 | other-spec-version | other-update-facility-version | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| **1088** | total: cases qt4 skips and no suite of the gate ran | | | | | | |

## xslt30

| cases | cause | reason | declined feature | class | kind | verdict | declined by |
|---:|---|---|---|---|---|---|---|
| 111 | other-spec-version | spec=XSLT20 (not XSLT 3.0) | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 22 | another-processors-case | feature=schema_aware satisfied=NIL | — | spec-correct | another-processor | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| 7 | implementation-defined-choice | year_component_values=support year above 9999 satisfied=NIL | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 6 | case-for-processor-without-feature | feature=backwards_compatibility satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 6 | implementation-defined-choice | year_component_values=support negative year satisfied=NIL | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 5 | another-processors-case | feature=XSD_1.1 satisfied=NIL | — | spec-correct | another-processor | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| 5 | case-for-processor-without-feature | feature=disabling_output_escaping satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 4 | implementation-defined-choice | package_version_resolution=lowest_version | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 2 | case-for-processor-without-feature | feature=XML_1.1 satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 2 | case-for-processor-without-feature | feature=dynamic_evaluation satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 2 | implementation-defined-choice | default_html_version=4 | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 2 | implementation-defined-choice | year_component_values=support year zero satisfied=NIL | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 1 | case-for-processor-without-feature | feature=XPath_3.1 satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 1 | case-for-processor-without-feature | feature=streaming satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 1 | no-network | network body unshipped: https://www.saxonica.com/welcome/welcome.xml: a live page no suite ships; no capture (decision of 2026-11-27) | — | environment | environment | harness | decision of 2026-11-27 (internal record of 2026-11-27): a case retrieving a body no suite ships, skipped by name under the network mock (NETWORK-MOCK-UNSHIPPED), no capture; every remote_http case was declined from G2 (2026-10-10) until then |
| **177** | total: cases xslt30 skips and no suite of the gate ran | | | | | | |

## xslt40

| cases | cause | reason | declined feature | class | kind | verdict | declined by |
|---:|---|---|---|---|---|---|---|
| 111 | other-spec-version | spec=XSLT20 (not XSLT 4.0) | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 22 | another-processors-case | feature=schema_aware satisfied=NIL | — | spec-correct | another-processor | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| 21 | other-spec-version | spec=XSLT10 XSLT20 (not XSLT 4.0) | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 9 | another-processors-case | feature=XSD_1.1 satisfied=NIL | — | spec-correct | another-processor | principled | decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode |
| 7 | implementation-defined-choice | year_component_values=support year above 9999 satisfied=NIL | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 6 | case-for-processor-without-feature | feature=backwards_compatibility satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 6 | implementation-defined-choice | year_component_values=support negative year satisfied=NIL | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 6 | other-spec-version | spec=XSLT30 (not XSLT 4.0) | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 5 | case-for-processor-without-feature | feature=disabling_output_escaping satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 4 | implementation-defined-choice | package_version_resolution=lowest_version | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 2 | case-for-processor-without-feature | feature=XML_1.1 satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 2 | case-for-processor-without-feature | feature=dynamic_evaluation satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 2 | implementation-defined-choice | default_html_version=4 | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 2 | implementation-defined-choice | year_component_values=support year zero satisfied=NIL | — | spec-correct | another-processor | principled | the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's |
| 1 | case-for-processor-without-feature | feature=XPath_3.1 satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 1 | case-for-processor-without-feature | feature=streaming satisfied=NIL | — | decided-scope | another-processor | principled | the catalogues' satisfied="false" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has |
| 1 | no-network | network body unshipped: https://www.saxonica.com/welcome/welcome.xml: a live page no suite ships; no capture (decision of 2026-11-27) | — | environment | environment | harness | decision of 2026-11-27 (internal record of 2026-11-27): a case retrieving a body no suite ships, skipped by name under the network mock (NETWORK-MOCK-UNSHIPPED), no capture; every remote_http case was declined from G2 (2026-10-10) until then |
| 1 | optional-extension/not-loaded | optional extension not loaded: feature=binary | — | decided-scope | declined-feature | principled | intel-ex E4 (2026-10-23): EXPath Binary and File are optional systems, out of the core figure when not loaded |
| 1 | other-spec-version | spec=XSLT10 (not XSLT 4.0) | — | decided-scope | other-version | principled | QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b) |
| 1 | unimplemented/xslt40/mode | unimplemented: on-no-match="shallow-copy-all" for an array (the draft's rule is marked TODO) | — | gap | gap | gap | +SKIP-REASON-CAUSES+: the XSLT driver's unimplemented reasons, one cause per set |
| **211** | total: cases xslt40 skips and no suite of the gate ran | | | | | | |

## declined syntax

Syntax the engine refuses by name, which no corpus driver skips a case for, so
no block above counts it. Not compared by the suite; WRITE-TABLE writes it
after the corpus blocks.

| construct | written by | refused with | cases | declined by |
|---|---|---|---:|---|
| `map{ KEY := VALUE }`, a map constructor's entry written with `:=` | the XSLT 3.0 drafts (XPath 3.1 §3.11.1.1 writes `KEY : VALUE`) | XPST0003, its message led by `declined:pre-recommendation-map-syntax` (the information XPath 3.1 §2.3.2 lets an implementation add) | XT-Speedo: 15 | internal record of 2026-12-03 item 3 (decision of 2026-12-03); Saxon-HE 13.0 refuses it with XPST0003 too |
| `map:new(…)` | the XSLT 3.0 drafts (F&O 3.1 §17.1 has map:merge) | XPST0017 (XPath 3.1 §3.1.5), the same lead | XT-Speedo: the same 15 (each also writes `:=`) | internal record of 2026-12-03 item 3 (decision of 2026-12-03) |
