<!-- made: generated -->
# Conformance beyond the W3C suites

The W3C test suites (QT3, QT4, xslt30-test, xslt40-test) do not test every
rule this engine implements. For each rule the project takes up, every way
into the rule is enumerated and each combination's expected answer is derived
from the specification text. The combinations whose answer the text decides
are kept as test cases in the W3C suites' own formats, in `data/conformance-catalogue/`:
`xslt/catalog.xml` in xslt30-test's catalogue schema, `qt/catalog.xml` in
qt4tests'. Any processor's harness for those suites can run them.

Each case names, in its `ccx:spec-anchor` attribute (namespace
`urn:cl-xml-vocabularies:conformance-catalogue`), the sections of the
specifications that decide its answer.

**Case names.** Every case's name begins with `plan-` and a four-digit
number, as in `plan-0797-recc-dyn-body-call-xquery-4.0`. The number is that
of the project's internal working record that produced the case; those
records are not published, and the prefix only keeps apart the names of
cases written at different times. Read the rest of the name for what the
case tests. The same names appear wherever a case is cited, as on
[Where the specifications leave a choice](where-the-specifications-leave-a-choice.md).

This engine's test run executes every case through its W3C drivers (the
`conformance-catalogue` suite); a case it fails is listed with its reason in
`test/conformance-catalogue.sexp`.

**10,716 cases**, added on 6 days.

| added | cases |
|---|---:|
| 2026-12-05 | 5,460 |
| 2026-12-06 | 4,629 |
| 2026-12-07 | 9 |
| 2026-12-08 | 228 |
| 2026-12-09 | 372 |
| undated | 18 |

## What the catalogue adds

A section is *code-only* when the source code cites it and no test reaches it.
A test reaches a section through a W3C case whose expected error code the
section defines, a W3C test set mapped to the section, or a catalogue case
that names it. An error code a section only mentions does not count.
Before is the count without the catalogue; after is the count with it.

| specification | sections cited | code-only before | code-only after |
|---|---:|---:|---:|
| XSLT 3.0 | 342 | 142 | 117 |
| XSLT 4.0 | 90 | 41 | 40 |
| XPath 3.1 | 84 | 60 | 59 |
| XPath 4.0 | 107 | 107 | 107 |
| XQuery 3.1 | 99 | 99 | 82 |
| XQuery 4.0 | 69 | 69 | 67 |
| Functions and Operators 3.1 | 186 | 140 | 130 |
| Functions and Operators 4.0 | 252 | 252 | 250 |
| Serialization 3.1 | 40 | 40 | 38 |
| Serialization 4.0 | 30 | 30 | 30 |
| XDM 3.1 | 43 | 43 | 38 |
| XDM 4.0 | 5 | 5 | 5 |
| XQuery Update Facility 3.0 | 52 | 52 | 41 |
| XML Schema 1.1 Part 1 | 60 | 60 | 60 |
| XML Schema 1.1 Part 2 | 46 | 46 | 46 |
| xml-10 | 42 | 42 | 40 |
| fn-30 | 5 | 5 | 5 |
| rfc-3986 | 14 | 14 | 14 |
| xml-names | 8 | 8 | 8 |
| xml-11 | 5 | 5 | 5 |
| xpath-20 | 15 | 15 | 15 |
| xml-names-11 | 2 | 2 | 2 |
| rfc-8089 | 7 | 7 | 7 |
| sparql-query | 67 | 67 | 67 |
| xslt-streaming-40 | 9 | 9 | 8 |
| expath-binary-10 | 1 | 1 | 1 |
| expath-binary-40 | 1 | 1 | 1 |
| expath-file-10 | 1 | 1 | 1 |
| expath-file-40 | 1 | 1 | 1 |
| xslt-20 | 25 | 25 | 25 |
| fn-20 | 1 | 1 | 1 |
| ntriples | 3 | 3 | 3 |
| owl2-profiles | 1 | 1 | 1 |
| rdf-semantics | 2 | 2 | 2 |
| sparql-entailment | 1 | 1 | 1 |
| rdf-xml | 12 | 12 | 12 |
| turtle | 7 | 7 | 7 |
| rdf12-turtle | 3 | 3 | 3 |
| relaxng | 31 | 31 | 31 |
| relaxng-compact | 7 | 7 | 7 |
| relaxng-xsd | 1 | 1 | 1 |
| sparql-update | 9 | 9 | 9 |
| sparql12-query | 2 | 2 | 2 |
| rdf-concepts | 1 | 1 | 1 |
| sparql-results-xml | 1 | 1 | 1 |
| sparql-results-json | 2 | 2 | 2 |
| xpointer-framework | 4 | 4 | 4 |
| unicode-18-ch03 | 2 | 2 | 2 |
| xinclude-10 | 11 | 11 | 11 |
| xlink-11 | 19 | 19 | 19 |
| **all** | **1,828** | **1,509** | **1,430** |

## The cases by section

Every section a catalogue case names, with the number of cases that name it.

### XSLT 3.0

| section | title | cases |
|---|---|---:|
| `accepting-components` | Accepting Components | 93 |
| `accumulator-declaration` | Declaring an Accumulator | 14 |
| `accumulators-visibility-and-overriding` | Importing of Accumulators | 1 |
| `assertions` | Assertions | 230 |
| `built-in-templates-deep-copy` | Built-in Templates: Deep Copy | 46 |
| `built-in-templates-shallow-copy` | Built-in Templates: Shallow Copy | 96 |
| `character-maps` | Character Maps | 17 |
| `classifying-expressions` | Classifying Expressions | 124 |
| `classifying-patterns` | Classifying Patterns | 321 |
| `component-references` | Binding References to Components | 15 |
| `constructing-complex-content` | Constructing Complex Content | 3 |
| `copy-of` | Deep Copy | 178 |
| `creating-document-nodes` | Creating Document Nodes | 1 |
| `creating-result-trees` | Creating Secondary Results | 257 |
| `declaring-context-item` | Declaring the Context Item for a Template | 1,439 |
| `declaring-global-context-item` | Declaring the Global Context Item | 150 |
| `declaring-modes` | Declaring Modes | 3 |
| `determining-static-type` | Determining the Static Type of a Construct | 305 |
| `dynamic-component-references` | Dynamic References to Components | 4 |
| `dynamic-xpath` | Dynamic XPath Evaluation | 26 |
| `evaluate-dynamic-context` | Dynamic context for the target expression | 55 |
| `evaluate-static-context` | Static context for the target expression | 149 |
| `evaluation-as-optional-feature` | xsl:evaluate as an optional feature | 4 |
| `focus` | Maintaining Position: the Focus | 109 |
| `func-accumulator-before` | fn:accumulator-before | 1 |
| `func-copy-of` | fn:copy-of | 4 |
| `func-document` | fn:document | 46 |
| `func-function-available` | fn:function-available | 6 |
| `func-key` | fn:key | 2 |
| `func-type-available` | fn:type-available | 5 |
| `function-lookup` | Dynamic Access to Functions | 8 |
| `function-visibility-and-overriding` | Visibility and Overriding of Functions | 10 |
| `global-variables` | Global Variables and Parameters | 97 |
| `id-in-data-model` | Attribute Types and DTD Validation | 186 |
| `import-schema` | Importing Schema Components | 14 |
| `invoking-initial-function` | Function Call Invocation | 12 |
| `invoking-initial-template` | Call-Template Invocation | 178 |
| `keys-and-streaming` | Keys and Streaming | 32 |
| `locating-modules` | Locating Stylesheet Modules | 4 |
| `merge-input-sequences` | Selecting the Sequences to be Merged | 126 |
| `message` | Messages | 61 |
| `modes-and-packages` | Overriding Template Rules from a Used Package | 3 |
| `named-components` | Named Components in Packages | 62 |
| `named-templates` | Named Templates | 1 |
| `non-transitivity` | Non-Transitivity | 10 |
| `notation` | Notation | 140 |
| `package-local-declarations` | Declarations Local to a Package | 51 |
| `package-overriding-components` | Overriding Components from a Used Package | 36 |
| `parameter-type` | The Required Type of a Parameter | 395 |
| `pattern-semantics` | The Meaning of a Pattern | 44 |
| `pattern-syntax` | Syntax of Patterns | 8 |
| `qname` | Qualified Names | 14 |
| `refer-to-overridden` | Referring to Overridden Components | 39 |
| `result-tree-construction` | Result Tree Construction | 15 |
| `schema-aware-conformance` | Schema-Awareness Conformance Feature | 18 |
| `scope-of-variables` | Scope of Variables | 92 |
| `serialization` | Serialization | 203 |
| `shallow-copy` | Shallow Copy | 195 |
| `source-document-validation` | Validation of Source Documents | 350 |
| `static-context` | Initializing the Static Context | 68 |
| `static-expression` | Static Expressions | 42 |
| `streamability-of-accumulators` | Streamability of Accumulators | 73 |
| `streamability-of-for-expressions` | Streamability of for Expressions | 61 |
| `streamability-of-variable-references` | Streamability of Variable References | 116 |
| `streamability-xsl-for-each-group` | Streamability of xsl:for-each-group | 183 |
| `streamability-xsl-stream` | Streamability of xsl:source-document | 1,735 |
| `streamable-merging` | Streamable Merging | 130 |
| `streamable-templates` | Streamable Templates | 79 |
| `streamed-documents` | Streamed Documents | 362 |
| `streamed-validation` | Streamed Validation | 1,619 |
| `stylesheet-element` | Stylesheet Element | 8 |
| `stylesheet-functions` | Stylesheet Functions | 2 |
| `stylesheets-and-schemas` | Stylesheets and XML Schemas | 2 |
| `try-catch` | Try/Catch | 224 |
| `using-attribute-sets` | Using Attribute Sets | 1 |
| `validating-constructed-nodes` | Validating Constructed Elements and Attributes | 145 |
| `validating-document-nodes` | Validating Document Nodes | 145 |
| `validating-using-validation-attribute` | Validation using the [xsl:]validation Attribute | 445 |
| `validation` | Validation | 913 |
| `validation-xsl-type` | Validation using the [xsl:]type Attribute | 27 |
| `variable-values` | Values of Variables and Parameters | 8 |
| `variables` | Variables | 47 |
| `visibility` | Visibility of Components | 29 |
| `with-param` | Setting Parameter Values | 7 |
| `xsl-for-each-group` | The xsl:for-each-group Element | 20 |
| `xsl-key` | The xsl:key Declaration | 5 |
| `xsl-text` | Creating Text Nodes Using xsl:text | 4 |

### XSLT 4.0

| section | title | cases |
|---|---|---:|
| `backwards-1.0` | XSLT 1.0 Compatibility Mode | 4 |
| `func-current-grouping-key` | fn:current-grouping-key | 8 |
| `func-document` | fn:document | 10 |
| `incompatibilities` | Incompatibilities with XSLT 3.0 (Non-Normative) | 78 |
| `static-context` | Initializing the Static Context | 4 |
| `xsl-for-each-group` | The xsl:for-each-group Element | 78 |

### XPath 3.1

| section | title | cases |
|---|---|---:|
| `id-constructor-functions` | Constructor Functions | 5 |
| `id-errors` | Error Conditions | 316 |
| `id-for-expressions` | For Expressions | 8 |
| `id-function-conversion-rules` | Function Conversion Rules | 16 |
| `id-xp-static-context-components` | Static Context Components | 2 |

### XPath 4.0

| section | title | cases |
|---|---|---:|
| `id-for-expressions` | For Expressions | 1 |

### XQuery 3.1

| section | title | cases |
|---|---|---:|
| `id-cast` | Cast | 10 |
| `id-castable` | Castable | 9 |
| `id-computedElements` | Computed Element Constructors | 60 |
| `id-consistency-constraints` | Consistency Constraints | 6 |
| `id-constructor-functions` | Constructor Functions | 10 |
| `id-content` | Content | 809 |
| `id-element-test` | Element Test | 8 |
| `id-errors` | Error Conditions | 79 |
| `id-function-calls` | Static Function Calls | 10 |
| `id-function-conversion-rules` | Function Conversion Rules | 2 |
| `id-group-by` | Group By Clause | 10 |
| `id-instance-of` | Instance Of | 12 |
| `id-module-import` | Module Import | 67 |
| `id-namespace-declaration` | Namespace Declaration | 6 |
| `id-ns-nodes-on-elements` | In-scope Namespaces of a Constructed Element | 360 |
| `id-schema-element-test` | Schema Element Test | 8 |
| `id-schema-import` | Schema Import | 53 |
| `id-serialization` | Serialization | 70 |
| `id-try-catch` | Try/Catch Expressions | 170 |
| `id-validate` | Validate Expressions | 8 |
| `id-variables` | Variable References | 4 |

### XQuery 4.0

| section | title | cases |
|---|---|---:|
| `id-group-by` | Group By Clause | 10 |
| `named-records-as-functions` | Constructor Functions for Labeled Record Types | 12 |
| `named-records-as-item-types` | Labeled Record Types as Item Types | 12 |

### Functions and Operators 3.1

| section | title | cases |
|---|---|---:|
| `casting-from-strings` | Casting from xs:string and xs:untypedAtomic | 7 |
| `error-summary` | Error summary | 84 |
| `func-concat` | fn:concat | 454 |
| `func-distinct-values` | fn:distinct-values | 10 |
| `func-doc` | fn:doc | 21 |
| `func-error` | fn:error | 2 |
| `func-local-name-from-QName` | fn:local-name-from-QName | 41 |
| `func-normalize-space` | fn:normalize-space | 454 |
| `func-numeric-integer-divide` | op:numeric-integer-divide | 76 |
| `func-parse-xml` | fn:parse-xml | 4 |
| `func-serialize` | fn:serialize | 68 |
| `func-string` | fn:string | 1,362 |
| `func-string-length` | fn:string-length | 454 |
| `func-transform` | fn:transform | 141 |
| `options` | Options | 542 |

### Functions and Operators 4.0

| section | title | cases |
|---|---|---:|
| `func-distinct-values` | fn:distinct-values | 98 |
| `options` | Options | 2,062 |

### Serialization 3.1

| section | title | cases |
|---|---|---:|
| `id-errors` | Summary of Error Conditions | 187 |
| `serparam` | Serialization Parameters | 30 |
| `serparams-in-xdm-instance` | Setting Serialization Parameters by Means of a Data Model Instance | 339 |
| `serparams-schema` | Schema for Serialization Parameters | 224 |

### XDM 3.1

| section | title | cases |
|---|---|---:|
| `PSVI2NodeTypes` | Element and Attribute Node Types | 38 |
| `const-infoset-attribute` | Construction from an Infoset | 15 |
| `const-infoset-element` | Construction from an Infoset | 650 |
| `const-psvi-attribute` | Construction from a PSVI | 259 |
| `const-psvi-element` | Construction from a PSVI | 1,560 |

### XQuery Update Facility 3.0

| section | title | cases |
|---|---|---:|
| `id-copy-modify` | Copy Modify | 452 |
| `id-delete` | Delete | 1 |
| `id-insert` | Insert | 373 |
| `id-rename` | Rename | 1 |
| `id-replacing-node` | Replacing a Node | 77 |
| `id-try-catch` | Try/Catch Expression | 49 |
| `id-upd-apply-updates` | upd:applyUpdates | 148 |
| `id-upd-insert-after` | upd:insertAfter | 93 |
| `id-upd-insert-before` | upd:insertBefore | 93 |
| `id-upd-insert-into` | upd:insertInto | 93 |
| `id-upd-insert-into-as-first` | upd:insertIntoAsFirst | 93 |
| `id-upd-propagate-namespace` | upd:propagateNamespace | 148 |
| `id-upd-replacenode` | upd:replaceNode | 77 |

### xml-10

| section | title | cases |
|---|---|---:|
| `sec-prolog-dtd` | Prolog and Document Type Declaration | 6 |
| `sec-rmd` | Standalone Document Declaration | 2 |

### xslt-streaming-40

| section | title | cases |
|---|---|---:|
| `static-type-of-xpath-expressions` | Static Type Inference for XPath Expressions | 1 |

## Sections the catalogue takes off the code-only list

79 sections the source code cites that only a catalogue case tests.

| specification | section | title |
|---|---|---|
| XSLT 3.0 | `built-in-templates-deep-copy` | Built-in Templates: Deep Copy |
| XSLT 3.0 | `built-in-templates-shallow-copy` | Built-in Templates: Shallow Copy |
| XSLT 3.0 | `classifying-expressions` | Classifying Expressions |
| XSLT 3.0 | `classifying-patterns` | Classifying Patterns |
| XSLT 3.0 | `determining-static-type` | Determining the Static Type of a Construct |
| XSLT 3.0 | `dynamic-component-references` | Dynamic References to Components |
| XSLT 3.0 | `focus` | Maintaining Position: the Focus |
| XSLT 3.0 | `id-in-data-model` | Attribute Types and DTD Validation |
| XSLT 3.0 | `modes-and-packages` | Overriding Template Rules from a Used Package |
| XSLT 3.0 | `named-components` | Named Components in Packages |
| XSLT 3.0 | `non-transitivity` | Non-Transitivity |
| XSLT 3.0 | `package-local-declarations` | Declarations Local to a Package |
| XSLT 3.0 | `refer-to-overridden` | Referring to Overridden Components |
| XSLT 3.0 | `result-tree-construction` | Result Tree Construction |
| XSLT 3.0 | `scope-of-variables` | Scope of Variables |
| XSLT 3.0 | `source-document-validation` | Validation of Source Documents |
| XSLT 3.0 | `static-context` | Initializing the Static Context |
| XSLT 3.0 | `streamability-of-accumulators` | Streamability of Accumulators |
| XSLT 3.0 | `streamability-of-variable-references` | Streamability of Variable References |
| XSLT 3.0 | `streamability-xsl-stream` | Streamability of xsl:source-document |
| XSLT 3.0 | `streamable-merging` | Streamable Merging |
| XSLT 3.0 | `streamed-documents` | Streamed Documents |
| XSLT 3.0 | `streamed-validation` | Streamed Validation |
| XSLT 3.0 | `validating-constructed-nodes` | Validating Constructed Elements and Attributes |
| XSLT 3.0 | `xsl-text` | Creating Text Nodes Using xsl:text |
| XSLT 4.0 | `static-context` | Initializing the Static Context |
| XPath 3.1 | `id-constructor-functions` | Constructor Functions |
| XQuery 3.1 | `id-cast` | Cast |
| XQuery 3.1 | `id-castable` | Castable |
| XQuery 3.1 | `id-computedElements` | Computed Element Constructors |
| XQuery 3.1 | `id-consistency-constraints` | Consistency Constraints |
| XQuery 3.1 | `id-constructor-functions` | Constructor Functions |
| XQuery 3.1 | `id-content` | Content |
| XQuery 3.1 | `id-function-calls` | Static Function Calls |
| XQuery 3.1 | `id-function-conversion-rules` | Function Conversion Rules |
| XQuery 3.1 | `id-group-by` | Group By Clause |
| XQuery 3.1 | `id-module-import` | Module Import |
| XQuery 3.1 | `id-namespace-declaration` | Namespace Declaration |
| XQuery 3.1 | `id-ns-nodes-on-elements` | In-scope Namespaces of a Constructed Element |
| XQuery 3.1 | `id-schema-import` | Schema Import |
| XQuery 3.1 | `id-serialization` | Serialization |
| XQuery 3.1 | `id-try-catch` | Try/Catch Expressions |
| XQuery 3.1 | `id-validate` | Validate Expressions |
| XQuery 3.1 | `id-variables` | Variable References |
| XQuery 4.0 | `named-records-as-functions` | Constructor Functions for Labeled Record Types |
| XQuery 4.0 | `named-records-as-item-types` | Labeled Record Types as Item Types |
| Functions and Operators 3.1 | `casting-from-strings` | Casting from xs:string and xs:untypedAtomic |
| Functions and Operators 3.1 | `func-doc` | fn:doc |
| Functions and Operators 3.1 | `func-error` | fn:error |
| Functions and Operators 3.1 | `func-normalize-space` | fn:normalize-space |
| Functions and Operators 3.1 | `func-numeric-integer-divide` | op:numeric-integer-divide |
| Functions and Operators 3.1 | `func-parse-xml` | fn:parse-xml |
| Functions and Operators 3.1 | `func-serialize` | fn:serialize |
| Functions and Operators 3.1 | `func-string` | fn:string |
| Functions and Operators 3.1 | `func-string-length` | fn:string-length |
| Functions and Operators 3.1 | `options` | Options |
| Functions and Operators 4.0 | `func-distinct-values` | fn:distinct-values |
| Functions and Operators 4.0 | `options` | Options |
| Serialization 3.1 | `serparam` | Serialization Parameters |
| Serialization 3.1 | `serparams-in-xdm-instance` | Setting Serialization Parameters by Means of a Data Model Instance |
| XDM 3.1 | `PSVI2NodeTypes` | Element and Attribute Node Types |
| XDM 3.1 | `const-infoset-attribute` | Construction from an Infoset |
| XDM 3.1 | `const-infoset-element` | Construction from an Infoset |
| XDM 3.1 | `const-psvi-attribute` | Construction from a PSVI |
| XDM 3.1 | `const-psvi-element` | Construction from a PSVI |
| XQuery Update Facility 3.0 | `id-copy-modify` | Copy Modify |
| XQuery Update Facility 3.0 | `id-delete` | Delete |
| XQuery Update Facility 3.0 | `id-insert` | Insert |
| XQuery Update Facility 3.0 | `id-rename` | Rename |
| XQuery Update Facility 3.0 | `id-replacing-node` | Replacing a Node |
| XQuery Update Facility 3.0 | `id-try-catch` | Try/Catch Expression |
| XQuery Update Facility 3.0 | `id-upd-apply-updates` | upd:applyUpdates |
| XQuery Update Facility 3.0 | `id-upd-insert-before` | upd:insertBefore |
| XQuery Update Facility 3.0 | `id-upd-insert-into` | upd:insertInto |
| XQuery Update Facility 3.0 | `id-upd-propagate-namespace` | upd:propagateNamespace |
| XQuery Update Facility 3.0 | `id-upd-replacenode` | upd:replaceNode |
| xml-10 | `sec-prolog-dtd` | Prolog and Document Type Declaration |
| xml-10 | `sec-rmd` | Standalone Document Declaration |
| xslt-streaming-40 | `static-type-of-xpath-expressions` | Static Type Inference for XPath Expressions |

## Sections still code-only

1,430 sections the source code cites that no test reaches yet: where cases
can be added next.

| specification | section | title |
|---|---|---|
| XSLT 3.0 | `accumulator-formal-rules` | Formal Model for Accumulators |
| XSLT 3.0 | `accumulator-informal-rules` | Informal Model for Accumulators |
| XSLT 3.0 | `accumulators` | Accumulators |
| XSLT 3.0 | `additional-dynamic-context` | Additional Dynamic Context Components used by XSLT |
| XSLT 3.0 | `additional-static-context` | Additional Static Context Components used by XSLT |
| XSLT 3.0 | `applicability-of-accumulators` | Applicability of Accumulators |
| XSLT 3.0 | `built-in-templates-deep-skip` | Built-in Templates: Deep Skip |
| XSLT 3.0 | `built-in-templates-shallow-skip` | Built-in Templates: Shallow Skip |
| XSLT 3.0 | `built-in-templates-text-only-copy` | Built-in Templates: Text-only Copy |
| XSLT 3.0 | `built-in-types` | Built-in Types |
| XSLT 3.0 | `callable-components` | Callable Components |
| XSLT 3.0 | `category-deep-descent` | Streamability Category: deep-descent |
| XSLT 3.0 | `classifying-attribute-sets` | Classifying Attribute Sets |
| XSLT 3.0 | `classifying-instructions` | Classifying Instructions |
| XSLT 3.0 | `classifying-sequence-constructors` | Classifying Sequence Constructors |
| XSLT 3.0 | `classifying-vts` | Classifying Value Templates |
| XSLT 3.0 | `concepts` | Concepts |
| XSLT 3.0 | `conditional-content-construction` | Conditional Content Construction |
| XSLT 3.0 | `constructing-simple-content` | Constructing Simple Content |
| XSLT 3.0 | `constructs` | Features of the XSLT Language |
| XSLT 3.0 | `convert` | Number to String Conversion Attributes |
| XSLT 3.0 | `copying` | Copying Nodes |
| XSLT 3.0 | `creating-new-nodes` | Creating Nodes and Sequences |
| XSLT 3.0 | `current-merge-group-and-key` | The Current Merge Group and Key |
| XSLT 3.0 | `default-mode` | The default-mode Attribute |
| XSLT 3.0 | `default-priority` | Default Priority for Template Rules |
| XSLT 3.0 | `defining-template-rules` | Defining Template Rules |
| XSLT 3.0 | `determining-context-item-type` | Determining the Context Item Type |
| XSLT 3.0 | `determining-context-posture` | Determining the Context Posture |
| XSLT 3.0 | `diagnostics` | Diagnostics |
| XSLT 3.0 | `dynamic-evaluation-feature` | Dynamic Evaluation Feature |
| XSLT 3.0 | `element-syntax-summary` | Element Syntax Summary (Non-Normative) |
| XSLT 3.0 | `errors-in-accumulators` | Dynamic Errors in Accumulators |
| XSLT 3.0 | `evaluating-on-empty` | Evaluating xsl:on-empty and xsl:on-non-empty Instructions |
| XSLT 3.0 | `executing-a-transformation` | Instructions |
| XSLT 3.0 | `extensibility` | Extensibility |
| XSLT 3.0 | `func-accumulator-after` | fn:accumulator-after |
| XSLT 3.0 | `func-regex-group` | fn:regex-group |
| XSLT 3.0 | `general-streamability-examples` | Examples of the General Streamability Rules |
| XSLT 3.0 | `grounded-consuming-constructs` | Grounded Consuming Constructs |
| XSLT 3.0 | `grouping` | Grouping |
| XSLT 3.0 | `grouping-examples` | Examples of Grouping |
| XSLT 3.0 | `info-for-static-analysis` | Information needed for Static Analysis |
| XSLT 3.0 | `information-about-group` | Accessing Information about the Current Group Value |
| XSLT 3.0 | `initiating` | Initiating a Transformation |
| XSLT 3.0 | `json-to-xml-mapping` | XML Representation of JSON |
| XSLT 3.0 | `key` | Keys |
| XSLT 3.0 | `limits` | Limits |
| XSLT 3.0 | `map-type` | The Type of a Map |
| XSLT 3.0 | `merge-action` | The xsl:merge-action Element |
| XSLT 3.0 | `merging` | Merging |
| XSLT 3.0 | `misc-func` | Miscellaneous Additional Functions |
| XSLT 3.0 | `modes` | Modes |
| XSLT 3.0 | `names` | Names |
| XSLT 3.0 | `namespace-fixup` | Namespace Fixup |
| XSLT 3.0 | `operand-roles` | Operand Roles |
| XSLT 3.0 | `order-of-groups` | Ordering among Groups |
| XSLT 3.0 | `pattern-errors` | Errors in Patterns |
| XSLT 3.0 | `posture` | Determining the Posture of a Construct |
| XSLT 3.0 | `preprocessing` | Stylesheet Preprocessing |
| XSLT 3.0 | `preprocessing-source-docs` | Preprocessing Source Documents |
| XSLT 3.0 | `regular-expressions` | Regular Expressions |
| XSLT 3.0 | `result-trees` | Transformation Results |
| XSLT 3.0 | `sorted-iteration` | Processing a Sequence in Sorted Order |
| XSLT 3.0 | `sorting` | Sorting |
| XSLT 3.0 | `sorting-process` | The Sorting Process |
| XSLT 3.0 | `splitting` | Splitting |
| XSLT 3.0 | `standard-attributes` | Standard Attributes |
| XSLT 3.0 | `start-at` | The start-at Attribute |
| XSLT 3.0 | `static-and-dynamic-context` | The Static and Dynamic Context |
| XSLT 3.0 | `static-type-of-steps` | Static Type of an Axis Step |
| XSLT 3.0 | `streamability` | Streamability |
| XSLT 3.0 | `streamability-analysis-examples` | Examples of Streamability Analysis |
| XSLT 3.0 | `streamability-extension-instructions` | Streamability of extension instructions |
| XSLT 3.0 | `streamability-fn-accumulator-after` | Streamability of the accumulator-after Function |
| XSLT 3.0 | `streamability-fn-accumulator-before` | Streamability of the accumulator-before Function |
| XSLT 3.0 | `streamability-fn-current-group` | Streamability of the current-group Function |
| XSLT 3.0 | `streamability-fn-current-grouping-key` | Streamability of the current-grouping-key Function |
| XSLT 3.0 | `streamability-fn-for-each` | Streamability of the for-eachFO30 Function |
| XSLT 3.0 | `streamability-fn-for-each-pair` | Streamability of the for-each-pairFO30 Function |
| XSLT 3.0 | `streamability-fn-function-lookup` | Streamability of the function-lookupFO30 Function |
| XSLT 3.0 | `streamability-fn-last` | Streamability of the lastFO30 Function |
| XSLT 3.0 | `streamability-fn-position` | Streamability of the positionFO30 Function |
| XSLT 3.0 | `streamability-fn-root` | Streamability of the rootFO30 Function |
| XSLT 3.0 | `streamability-of-axis-steps` | Streamability of Axis Steps |
| XSLT 3.0 | `streamability-of-context-item-expression` | Streamability of the Context Item Expression |
| XSLT 3.0 | `streamability-of-dynamic-function-calls` | Streamability of Dynamic Function Calls |
| XSLT 3.0 | `streamability-of-filter-expressions` | Streamability of Filter Expressions |
| XSLT 3.0 | `streamability-of-inline-functions` | Streamability of Inline Function Declarations |
| XSLT 3.0 | `streamability-of-lookup-expressions` | Streamability of Lookup Expressions |
| XSLT 3.0 | `streamability-of-named-function-ref` | Streamability of Named Function References |
| XSLT 3.0 | `streamability-of-path-expressions` | Streamability of Path Expressions |
| XSLT 3.0 | `streamability-xsl-analyze-string` | Streamability of xsl:analyze-string |
| XSLT 3.0 | `streamability-xsl-break` | Streamability of xsl:break |
| XSLT 3.0 | `streamability-xsl-comment` | Streamability of xsl:comment |
| XSLT 3.0 | `streamability-xsl-evaluate` | Streamability of xsl:evaluate |
| XSLT 3.0 | `streamability-xsl-if` | Streamability of xsl:if |
| XSLT 3.0 | `streamability-xsl-map-entry` | Streamability of xsl:map-entry |
| XSLT 3.0 | `streamability-xsl-namespace` | Streamability of xsl:namespace |
| XSLT 3.0 | `streamability-xsl-next-iteration` | Streamability of xsl:next-iteration |
| XSLT 3.0 | `streamability-xsl-number` | Streamability of xsl:number |
| XSLT 3.0 | `streamability-xsl-processing-instruction` | Streamability of xsl:processing-instruction |
| XSLT 3.0 | `streamability-xsl-sequence` | Streamability of xsl:sequence |
| XSLT 3.0 | `streamability-xsl-text` | Streamability of xsl:text |
| XSLT 3.0 | `streamability-xsl-variable` | Streamability of xsl:variable |
| XSLT 3.0 | `streaming` | Streaming |
| XSLT 3.0 | `streaming-concepts` | Streaming |
| XSLT 3.0 | `streaming-feature` | Streaming Feature |
| XSLT 3.0 | `stylesheet-modules` | Stylesheet Modules |
| XSLT 3.0 | `stylesheet-structure` | Stylesheet Structure |
| XSLT 3.0 | `sweep` | The Sweep of a Construct |
| XSLT 3.0 | `temporary-trees` | Creating Implicit Document Nodes |
| XSLT 3.0 | `uri-references` | URI References |
| XSLT 3.0 | `variables-and-parameters` | Variables and Parameters |
| XSLT 3.0 | `xdm-versions` | XDM versions |
| XSLT 3.0 | `xsl-element-properties` | Other Properties of the Constructed Element Node |
| XSLT 3.0 | `xslt-namespace` | XSLT Namespace |
| XSLT 4.0 | `additional-dynamic-context` | Additional Dynamic Context Components used by XSLT |
| XSLT 4.0 | `array-construction` | Array Construction |
| XSLT 4.0 | `backwards-3.0` | XSLT 3.0 Compatibility Mode |
| XSLT 4.0 | `built-in-templates-text-only-copy` | Built-in Templates: Text-only Copy |
| XSLT 4.0 | `conditional-inclusion` | Conditional Element Inclusion |
| XSLT 4.0 | `creating-result-trees` | Creating Secondary Results |
| XSLT 4.0 | `default-priority-for-atomic-patterns` | Default Priority for Atomic Patterns |
| XSLT 4.0 | `default-priority-for-simple-patterns` | Default Priority for Simple Patterns |
| XSLT 4.0 | `default-priority-for-xnode-patterns` | Default Priority for XNode Patterns |
| XSLT 4.0 | `expressions` | Expressions |
| XSLT 4.0 | `fixed-namespaces` | The fixed-namespaces Attribute |
| XSLT 4.0 | `forwards` | Forwards Compatible Processing |
| XSLT 4.0 | `func-accumulator-after` | fn:accumulator-after |
| XSLT 4.0 | `func-apply-templates` | fn:apply-templates |
| XSLT 4.0 | `func-copy-of` | fn:copy-of |
| XSLT 4.0 | `func-map-for-key` | fn:map-for-key |
| XSLT 4.0 | `func-snapshot` | fn:snapshot |
| XSLT 4.0 | `generating-cdata` | Generating CDATA Sections |
| XSLT 4.0 | `id-array-patterns` | Array Patterns |
| XSLT 4.0 | `id-default-priority-array-patterns` | Default Priority for Array Patterns |
| XSLT 4.0 | `id-default-priority-jnode-patterns` | Default Priority for JNode Patterns |
| XSLT 4.0 | `id-default-priority-map-patterns` | Default Priority for Map Patterns |
| XSLT 4.0 | `id-jnode-patterns` | JNode Patterns |
| XSLT 4.0 | `id-map-patterns` | Map Patterns |
| XSLT 4.0 | `id-shallow-copy-jnode` | Shallow Copy: JNodes |
| XSLT 4.0 | `invoking-templates-with-extension-instructions` | Invoking Named Templates using Extension Instructions |
| XSLT 4.0 | `named-components` | Named Components in Packages |
| XSLT 4.0 | `named-types-in-packages` | Named Types in Packages |
| XSLT 4.0 | `node-patterns` | XNode Patterns |
| XSLT 4.0 | `packages` | Packages |
| XSLT 4.0 | `scope-of-variables` | Scope of Variables |
| XSLT 4.0 | `select-instruction` | The xsl:select Instruction |
| XSLT 4.0 | `simplified-stylesheet` | Simplified Stylesheet Modules |
| XSLT 4.0 | `standard-attributes` | Standard Attributes |
| XSLT 4.0 | `static-expression` | Static Expressions |
| XSLT 4.0 | `temporary-trees` | Creating Implicit Document Nodes |
| XSLT 4.0 | `xsl-choose` | Conditional Processing with xsl:choose |
| XSLT 4.0 | `xsl-if` | Conditional Processing with xsl:if |
| XSLT 4.0 | `xsl-note-elements` | The xsl:note element |
| XSLT 4.0 | `xsl-switch` | Conditional Processing with xsl:switch |
| XPath 3.1 | `DefaultWhitespaceHandling` | Default Whitespace Handling |
| XPath 3.1 | `abbrev` | Abbreviated Syntax |
| XPath 3.1 | `eval_context` | Dynamic Context |
| XPath 3.1 | `extra-grammatical-constraints` | Extra-grammatical Constraints |
| XPath 3.1 | `id-array-test` | Array Test |
| XPath 3.1 | `id-arrow-operator` | Arrow operator (=>) |
| XPath 3.1 | `id-atomization` | Atomization |
| XPath 3.1 | `id-attribute-test` | Attribute Test |
| XPath 3.1 | `id-basics` | Basics |
| XPath 3.1 | `id-cast` | Cast |
| XPath 3.1 | `id-comparisons` | Comparison Expressions |
| XPath 3.1 | `id-data-model-generation` | Data Model Generation |
| XPath 3.1 | `id-ebv` | Effective Boolean Value |
| XPath 3.1 | `id-element-test` | Element Test |
| XPath 3.1 | `id-enclosed-expr` | Enclosed Expressions |
| XPath 3.1 | `id-eol-handling` | End-of-Line Handling |
| XPath 3.1 | `id-errors-and-opt` | Errors and Optimization |
| XPath 3.1 | `id-eval-function-call` | Evaluating Static and Dynamic Function Calls |
| XPath 3.1 | `id-expressions` | Expressions |
| XPath 3.1 | `id-expressions-on-datatypes` | Expressions on SequenceTypes |
| XPath 3.1 | `id-filter-expression` | Filter Expressions |
| XPath 3.1 | `id-function-calls` | Static Function Calls |
| XPath 3.1 | `id-function-coercion` | Function Coercion |
| XPath 3.1 | `id-function-test` | Function Test |
| XPath 3.1 | `id-grammar` | EBNF |
| XPath 3.1 | `id-handling-dynamic` | Handling Dynamic Errors |
| XPath 3.1 | `id-identifying-errors` | Identifying and Reporting Errors |
| XPath 3.1 | `id-important-concepts` | Concepts |
| XPath 3.1 | `id-itemtype-subtype` | The judgement subtype-itemtype(Ai, Bi) |
| XPath 3.1 | `id-kinds-of-errors` | Kinds of Errors |
| XPath 3.1 | `id-let-expressions` | Let Expressions |
| XPath 3.1 | `id-literals` | Literals |
| XPath 3.1 | `id-map-test` | Map Test |
| XPath 3.1 | `id-maps` | Maps |
| XPath 3.1 | `id-maps-and-arrays` | Maps and Arrays |
| XPath 3.1 | `id-matching-item` | Matching an ItemType and an Item |
| XPath 3.1 | `id-node-comparisons` | Node Comparisons |
| XPath 3.1 | `id-paren-expressions` | Parenthesized Expressions |
| XPath 3.1 | `id-path-operator` | Path operator (/) |
| XPath 3.1 | `id-postfix-lookup` | Postfix Lookup |
| XPath 3.1 | `id-primary-expressions` | Primary Expressions |
| XPath 3.1 | `id-relative-path-expressions` | Relative Path Expressions |
| XPath 3.1 | `id-reserved-fn-names` | Reserved Function Names |
| XPath 3.1 | `id-schema-attribute-test` | Schema Attribute Test |
| XPath 3.1 | `id-schema-element-test` | Schema Element Test |
| XPath 3.1 | `id-seqtype-subtype` | The judgement subtype(A, B) |
| XPath 3.1 | `id-sequence-expressions` | Sequence Expressions |
| XPath 3.1 | `id-sequencetype-syntax` | SequenceType Syntax |
| XPath 3.1 | `id-static-analysis` | Static Analysis Phase |
| XPath 3.1 | `id-steps` | Steps |
| XPath 3.1 | `id-string-concat-expr` | String Concatenation Expressions |
| XPath 3.1 | `id-terminal-delimitation` | Terminal Delimitation |
| XPath 3.1 | `id-typed-value` | Typed Value and String Value |
| XPath 3.1 | `id-types` | Types |
| XPath 3.1 | `id-unary-lookup` | Unary Lookup |
| XPath 3.1 | `id-xpath-static-typing` | Static Typing Feature |
| XPath 3.1 | `promotion` | Type Promotion |
| XPath 3.1 | `static_context` | Static Context |
| XPath 3.1 | `terminal-symbols` | Terminal Symbols |
| XPath 4.0 | `abbrev` | Abbreviated Syntax |
| XPath 4.0 | `axes` | Axes |
| XPath 4.0 | `casting-to-array` | Casting to an Array Type |
| XPath 4.0 | `casting-to-atomic` | Casting to a Generalized Atomic Type |
| XPath 4.0 | `casting-to-map` | Casting to a Map Type |
| XPath 4.0 | `casting-to-record` | Casting to a Record Type |
| XPath 4.0 | `casting-to-sequence-type` | Casting to a Sequence Type |
| XPath 4.0 | `combining_seq` | Combining GNode Sequences |
| XPath 4.0 | `eval_context` | Dynamic Context |
| XPath 4.0 | `general-item-types` | General item types |
| XPath 4.0 | `id-absolute-double-slash` | Absolute Path Expressions: Double Slash |
| XPath 4.0 | `id-absolute-single-slash` | Absolute Path Expressions: Single Slash |
| XPath 4.0 | `id-arithmetic` | Arithmetic Expressions |
| XPath 4.0 | `id-array-test` | Array Types |
| XPath 4.0 | `id-arrow-operator` | Arrow Expressions |
| XPath 4.0 | `id-atomic-types` | Atomic Types |
| XPath 4.0 | `id-atomization` | Atomization |
| XPath 4.0 | `id-attribute-test` | Attribute Types |
| XPath 4.0 | `id-axis-steps` | Axis Steps |
| XPath 4.0 | `id-cast` | Cast |
| XPath 4.0 | `id-castable` | Castable |
| XPath 4.0 | `id-choice-item-types` | Choice Item Types |
| XPath 4.0 | `id-coerce` | Coerce |
| XPath 4.0 | `id-coercion-rules` | Coercion Rules |
| XPath 4.0 | `id-computed-comments` | Computed Comment Constructors |
| XPath 4.0 | `id-computedConstructors` | Computed Constructors |
| XPath 4.0 | `id-conditionals` | Conditional Expressions |
| XPath 4.0 | `id-constants` | Constants |
| XPath 4.0 | `id-constructors` | Node Constructors |
| XPath 4.0 | `id-context-value-references` | Context Value References |
| XPath 4.0 | `id-decimal-formats` | Decimal Formats |
| XPath 4.0 | `id-document-order` | Document Order |
| XPath 4.0 | `id-ebv` | Effective Boolean Value |
| XPath 4.0 | `id-element-test` | Element Types |
| XPath 4.0 | `id-enumeration-types` | Enumeration Types |
| XPath 4.0 | `id-eval-dynamic-function-call` | Evaluating Dynamic Function Calls |
| XPath 4.0 | `id-eval-static-function-call` | Evaluating Static Function Calls |
| XPath 4.0 | `id-expanding-unprefixed-qnames` | Expanding Lexical QNames |
| XPath 4.0 | `id-expressions` | Expressions |
| XPath 4.0 | `id-filter-expression` | Filter Expressions |
| XPath 4.0 | `id-flwor-expressions` | For and Let Expressions |
| XPath 4.0 | `id-focus-functions` | Focus Functions |
| XPath 4.0 | `id-function-calls` | Static Function Call Syntax |
| XPath 4.0 | `id-function-coercion` | Function Coercion |
| XPath 4.0 | `id-function-test` | Function Types |
| XPath 4.0 | `id-general-comparisons` | General Comparisons |
| XPath 4.0 | `id-generalized-node-types` | Generalized Node Types |
| XPath 4.0 | `id-guarded-expressions` | Guarded Expressions |
| XPath 4.0 | `id-implausible-coercions` | Implausible Coercions |
| XPath 4.0 | `id-incompatibilities-31` | Incompatibilities relative to XPath 3.1 |
| XPath 4.0 | `id-inline-func` | Inline Function Expressions |
| XPath 4.0 | `id-item-coercion-rules` | Item Coercion Rules |
| XPath 4.0 | `id-item-subtype-arrays` | Subtyping Arrays |
| XPath 4.0 | `id-item-subtype-attributes` | Subtyping Nodes: Attributes |
| XPath 4.0 | `id-item-subtype-choice` | Subtyping of Choice Item Types |
| XPath 4.0 | `id-item-subtype-elements` | Subtyping Nodes: Elements |
| XPath 4.0 | `id-item-subtype-enum` | Subtyping of Enumeration Types |
| XPath 4.0 | `id-item-subtype-functions` | Subtyping Functions |
| XPath 4.0 | `id-item-subtype-jnodes` | Subtyping JNodes |
| XPath 4.0 | `id-item-subtype-labeled-records` | Subtyping of Labeled Record Types |
| XPath 4.0 | `id-item-subtype-maps` | Subtyping Maps |
| XPath 4.0 | `id-item-subtype-simple-records` | Subtyping Simple Record Types |
| XPath 4.0 | `id-jnode-types` | JNode Types |
| XPath 4.0 | `id-kinds-of-errors` | Kinds of Errors |
| XPath 4.0 | `id-labeled-record-types` | Labeled Record Types |
| XPath 4.0 | `id-logical-expressions` | Logical Expressions |
| XPath 4.0 | `id-lookup` | Lookup Expressions |
| XPath 4.0 | `id-map-constructors` | Map Constructors |
| XPath 4.0 | `id-map-test` | Map Types |
| XPath 4.0 | `id-mapping-arrow-expression` | Mapping Arrow Expressions |
| XPath 4.0 | `id-matching-item` | Item Types |
| XPath 4.0 | `id-methods` | Methods and Method Calls |
| XPath 4.0 | `id-named-function-ref` | Named Function References |
| XPath 4.0 | `id-namespaces-and-qnames` | Namespaces and QNames |
| XPath 4.0 | `id-node-comparisons` | GNode Comparisons |
| XPath 4.0 | `id-numeric-literals` | Numeric Literals |
| XPath 4.0 | `id-otherwise` | Otherwise Expressions |
| XPath 4.0 | `id-partial-function-application` | Partial Function Application |
| XPath 4.0 | `id-path-operator` | Path Operator (/) |
| XPath 4.0 | `id-pipeline-operator` | Pipeline operator |
| XPath 4.0 | `id-postfix-lookup` | Postfix Lookup Expressions |
| XPath 4.0 | `id-predicate` | Predicates within Steps |
| XPath 4.0 | `id-qname-literals` | QName Literals |
| XPath 4.0 | `id-quantified-expressions` | Quantified Expressions |
| XPath 4.0 | `id-range-expressions` | Range Expressions |
| XPath 4.0 | `id-record-test` | Record Types |
| XPath 4.0 | `id-records-as-functions` | Records as Functions |
| XPath 4.0 | `id-reserved-fn-names` | Reserved Function Names |
| XPath 4.0 | `id-selectors-for-JNodes` | Selectors for JNodes |
| XPath 4.0 | `id-selectors-for-xnodes` | Selectors for XNodes |
| XPath 4.0 | `id-seqtype-subtype` | Subtypes of Sequence Types |
| XPath 4.0 | `id-sequence-arrow-expression` | Sequence Arrow Expressions |
| XPath 4.0 | `id-simple-node-tests` | Simple Node Types |
| XPath 4.0 | `id-simple-record-types` | Simple Record Types |
| XPath 4.0 | `id-static-analysis` | Static Analysis Phase |
| XPath 4.0 | `id-static-functions` | Static Function Calls |
| XPath 4.0 | `id-string-concat-expr` | String Concatenation Expressions |
| XPath 4.0 | `id-string-templates` | String Templates |
| XPath 4.0 | `id-terminology` | Terminology |
| XPath 4.0 | `id-textConstructors` | Text Node Constructors |
| XPath 4.0 | `id-value-comparisons` | Value Comparisons |
| XPath 4.0 | `id-with-expression` | The but with Operator |
| XPath 4.0 | `id-xs-error` | The type xs:error |
| XPath 4.0 | `namespace-declarations` | Namespace Declarations |
| XPath 4.0 | `node-tests` | Node Tests |
| XPath 4.0 | `node-types` | Node Types |
| XPath 4.0 | `static_context` | Static Context |
| XQuery 3.1 | `DefaultWhitespaceHandling` | Default Whitespace Handling |
| XQuery 3.1 | `FunctionDeclns` | Function Declaration |
| XQuery 3.1 | `abbrev` | Abbreviated Syntax |
| XQuery 3.1 | `context` | Module Context and Expression Context |
| XQuery 3.1 | `eval_context` | Dynamic Context |
| XQuery 3.1 | `extra-grammatical-constraints` | Extra-grammatical Constraints |
| XQuery 3.1 | `id-annotations` | Annotations |
| XQuery 3.1 | `id-arithmetic` | Arithmetic Expressions |
| XQuery 3.1 | `id-array-constructors` | Array Constructors |
| XQuery 3.1 | `id-arrow-operator` | Arrow operator (=>) |
| XQuery 3.1 | `id-assertions-subtype` | The judgement subtype-assertions(AnnotationsA, AnnotationsB) |
| XQuery 3.1 | `id-attributes` | Attributes |
| XQuery 3.1 | `id-base-uri-decl` | Base URI Declaration |
| XQuery 3.1 | `id-basics` | Basics |
| XQuery 3.1 | `id-binding-rules` | Variable Bindings |
| XQuery 3.1 | `id-boundary-space-decls` | Boundary-space Declaration |
| XQuery 3.1 | `id-computed-comments` | Computed Comment Constructors |
| XQuery 3.1 | `id-computed-namespaces` | Computed Namespace Constructors |
| XQuery 3.1 | `id-computed-pis` | Computed Processing Instruction Constructors |
| XQuery 3.1 | `id-computedAttributes` | Computed Attribute Constructors |
| XQuery 3.1 | `id-construction-declaration` | Construction Declaration |
| XQuery 3.1 | `id-constructors` | Node Constructors |
| XQuery 3.1 | `id-context-item-declarations` | Context Item Declaration |
| XQuery 3.1 | `id-copy-namespaces-decl` | Copy-Namespaces Declaration |
| XQuery 3.1 | `id-decimal-format-decl` | Decimal Format Declaration |
| XQuery 3.1 | `id-default-collation-declaration` | Default Collation Declaration |
| XQuery 3.1 | `id-default-namespace` | Default Namespace Declaration |
| XQuery 3.1 | `id-default-ordering-decl` | Ordering Mode Declaration |
| XQuery 3.1 | `id-documentConstructors` | Document Node Constructors |
| XQuery 3.1 | `id-effects-of-window-clauses` | Effects of Window Clauses on the Tuple Stream |
| XQuery 3.1 | `id-element-constructor` | Direct Element Constructors |
| XQuery 3.1 | `id-empty-order-decl` | Empty Order Declaration |
| XQuery 3.1 | `id-enclosed-expr` | Enclosed Expressions |
| XQuery 3.1 | `id-eol-handling` | End-of-Line Handling |
| XQuery 3.1 | `id-eval-function-call` | Evaluating Static and Dynamic Function Calls |
| XQuery 3.1 | `id-expressions` | Expressions |
| XQuery 3.1 | `id-extension-expressions` | Extension Expressions |
| XQuery 3.1 | `id-flwor-expressions` | FLWOR Expressions |
| XQuery 3.1 | `id-function-coercion` | Function Coercion |
| XQuery 3.1 | `id-function-test` | Function Test |
| XQuery 3.1 | `id-impl-defined-items` | Implementation-Defined Items |
| XQuery 3.1 | `id-inline-func` | Inline Function Expressions |
| XQuery 3.1 | `id-kinds-of-errors` | Kinds of Errors |
| XQuery 3.1 | `id-literals` | Literals |
| XQuery 3.1 | `id-matching-item` | Matching an ItemType and an Item |
| XQuery 3.1 | `id-matching-value` | Matching a SequenceType and a Value |
| XQuery 3.1 | `id-module-declaration` | Module Declaration |
| XQuery 3.1 | `id-module-handling-cycles` | Cycles |
| XQuery 3.1 | `id-module-handling-multiple-same` | Multiple Modules with the same Namespace |
| XQuery 3.1 | `id-named-function-ref` | Named Function References |
| XQuery 3.1 | `id-namespace-sensitive` | Namespace-sensitive Types |
| XQuery 3.1 | `id-namespaces` | Namespace Declaration Attributes |
| XQuery 3.1 | `id-option-declaration` | Option Declaration |
| XQuery 3.1 | `id-order-by-clause` | Order By Clause |
| XQuery 3.1 | `id-path-expressions` | Path Expressions |
| XQuery 3.1 | `id-path-operator` | Path operator (/) |
| XQuery 3.1 | `id-quantified-expressions` | Quantified Expressions |
| XQuery 3.1 | `id-query-prolog` | Modules and Prologs |
| XQuery 3.1 | `id-relative-path-expressions` | Relative Path Expressions |
| XQuery 3.1 | `id-static-analysis` | Static Analysis Phase |
| XQuery 3.1 | `id-static-typing-feature` | Static Typing Feature |
| XQuery 3.1 | `id-string-constructors` | String Constructors |
| XQuery 3.1 | `id-switch` | Switch Expression |
| XQuery 3.1 | `id-terminal-delimitation` | Terminal Delimitation |
| XQuery 3.1 | `id-textConstructors` | Text Node Constructors |
| XQuery 3.1 | `id-tumbling-windows` | Tumbling Windows |
| XQuery 3.1 | `id-typeswitch` | Typeswitch |
| XQuery 3.1 | `id-unordered-expressions` | Ordered and Unordered Expressions |
| XQuery 3.1 | `id-uri-literals` | URI Literals |
| XQuery 3.1 | `id-variable-declarations` | Variable Declaration |
| XQuery 3.1 | `id-version-declaration` | Version Declaration |
| XQuery 3.1 | `id-where` | Where Clause |
| XQuery 3.1 | `id-whitespace` | Boundary Whitespace |
| XQuery 3.1 | `id-windows` | Window Clause |
| XQuery 3.1 | `id-xml10-eol-handling` | XML 1.0 End-of-Line Handling |
| XQuery 3.1 | `id-xml11-eol-handling` | XML 1.1 End-of-Line Handling |
| XQuery 3.1 | `id-xq-static-context-components` | Static Context Components |
| XQuery 3.1 | `id-xquery-for-clause` | For Clause |
| XQuery 3.1 | `node-tests` | Node Tests |
| XQuery 3.1 | `notes-on-parsing` | Grammar Notes |
| XQuery 3.1 | `static_context` | Static Context |
| XQuery 3.1 | `terminal-symbols` | Terminal Symbols |
| XQuery 4.0 | `EBNFNotation` | Notation |
| XQuery 4.0 | `ExplicitWhitespaceHandling` | Explicit Whitespace Handling |
| XQuery 4.0 | `FunctionDeclns` | Function Declarations |
| XQuery 4.0 | `abbrev` | Abbreviated Syntax |
| XQuery 4.0 | `axes` | Axes |
| XQuery 4.0 | `combining_seq` | Combining GNode Sequences |
| XQuery 4.0 | `eval_context` | Dynamic Context |
| XQuery 4.0 | `extra-grammatical-constraints` | Extra-grammatical Constraints |
| XQuery 4.0 | `id-absolute-double-slash` | Absolute Path Expressions: Double Slash |
| XQuery 4.0 | `id-absolute-single-slash` | Absolute Path Expressions: Single Slash |
| XQuery 4.0 | `id-annotations` | Annotations |
| XQuery 4.0 | `id-arrow-operator` | Arrow Expressions |
| XQuery 4.0 | `id-assertions-subtype` | The judgment subtype-assertions(AnnotationsA, AnnotationsB) |
| XQuery 4.0 | `id-base-uri-decl` | Base URI Declaration |
| XQuery 4.0 | `id-coerce` | Coerce |
| XQuery 4.0 | `id-computedAttributes` | Computed Attribute Constructors |
| XQuery 4.0 | `id-computedElements` | Computed Element Constructors |
| XQuery 4.0 | `id-conditionals` | Conditional Expressions |
| XQuery 4.0 | `id-constructor-functions` | Constructor Functions |
| XQuery 4.0 | `id-context-value-declarations` | Context Value Declaration |
| XQuery 4.0 | `id-default-element-namespace-declaration` | Default Element Namespace Declaration |
| XQuery 4.0 | `id-default-function-namespace-declaration` | Default Function Namespace Declaration |
| XQuery 4.0 | `id-default-namespace` | Default Namespace Declaration |
| XQuery 4.0 | `id-eval-dynamic-function-call` | Evaluating Dynamic Function Calls |
| XQuery 4.0 | `id-eval-static-function-call` | Evaluating Static Function Calls |
| XQuery 4.0 | `id-expanding-unprefixed-qnames` | Expanding Lexical QNames |
| XQuery 4.0 | `id-extension-expressions` | Extension Expressions |
| XQuery 4.0 | `id-flwor-expressions` | FLWOR Expressions |
| XQuery 4.0 | `id-focus-functions` | Focus Functions |
| XQuery 4.0 | `id-function-calls` | Static Function Call Syntax |
| XQuery 4.0 | `id-function-coercion` | Function Coercion |
| XQuery 4.0 | `id-function-names` | Function Names |
| XQuery 4.0 | `id-function-parameters` | Function Parameters |
| XQuery 4.0 | `id-inline-func` | Inline Function Expressions |
| XQuery 4.0 | `id-integrity-constraints` | Integrity Constraints |
| XQuery 4.0 | `id-item-coercion-rules` | Item Coercion Rules |
| XQuery 4.0 | `id-item-type-declaration` | Item Type Declarations |
| XQuery 4.0 | `id-kinds-of-errors` | Kinds of Errors |
| XQuery 4.0 | `id-logical-expressions` | Logical Expressions |
| XQuery 4.0 | `id-map-constructors` | Map Constructors |
| XQuery 4.0 | `id-mapping-arrow-expression` | Mapping Arrow Expressions |
| XQuery 4.0 | `id-matching-item` | Item Types |
| XQuery 4.0 | `id-methods` | Methods and Method Calls |
| XQuery 4.0 | `id-module-import` | Module Import |
| XQuery 4.0 | `id-named-function-ref` | Named Function References |
| XQuery 4.0 | `id-named-record-types` | Labeled Record Types |
| XQuery 4.0 | `id-namespaces-and-qnames` | Namespaces and QNames |
| XQuery 4.0 | `id-numeric-literals` | Numeric Literals |
| XQuery 4.0 | `id-otherwise` | Otherwise Expressions |
| XQuery 4.0 | `id-partial-function-application` | Partial Function Application |
| XQuery 4.0 | `id-pipeline-operator` | Pipeline operator |
| XQuery 4.0 | `id-qname-literals` | QName Literals |
| XQuery 4.0 | `id-quantified-expressions` | Quantified Expressions |
| XQuery 4.0 | `id-record-extension` | Extending Labeled Record Types |
| XQuery 4.0 | `id-schema-import` | Schema Import |
| XQuery 4.0 | `id-security-resources` | External Resources and Security |
| XQuery 4.0 | `id-sequence-arrow-expression` | Sequence Arrow Expressions |
| XQuery 4.0 | `id-string-templates` | String Templates |
| XQuery 4.0 | `id-trace-clause` | Trace Clause |
| XQuery 4.0 | `id-try-catch` | Try/Catch Expressions |
| XQuery 4.0 | `id-user-defined-functions` | User-Defined Functions |
| XQuery 4.0 | `id-variable-declarations` | Variable Declaration |
| XQuery 4.0 | `id-version-declaration` | Version Declaration |
| XQuery 4.0 | `id-with-expression` | The but with Operator |
| XQuery 4.0 | `id-xquery-let-clause` | Let Clause |
| XQuery 4.0 | `node-types` | Node Types |
| XQuery 4.0 | `static_context` | Static Context |
| Functions and Operators 3.1 | `analyzing-picture-string` | Analyzing the picture string |
| Functions and Operators 3.1 | `array-functions` | Functions that Operate on Arrays |
| Functions and Operators 3.1 | `back-references` | Back-References |
| Functions and Operators 3.1 | `boolean-value-functions` | Functions on Boolean values |
| Functions and Operators 3.1 | `casting` | Casting |
| Functions and Operators 3.1 | `casting-across-hierarchy` | Casting across the type hierarchy |
| Functions and Operators 3.1 | `casting-from-derived-to-parent` | Casting from derived types to parent types |
| Functions and Operators 3.1 | `casting-from-primitive-to-primitive` | Casting from primitive types to primitive types |
| Functions and Operators 3.1 | `casting-non-primitive-types` | Casting involving non-primitive types |
| Functions and Operators 3.1 | `casting-to-decimal` | Casting to xs:decimal |
| Functions and Operators 3.1 | `casting-to-double` | Casting to xs:double |
| Functions and Operators 3.1 | `casting-to-durations` | Casting to duration types |
| Functions and Operators 3.1 | `casting-to-float` | Casting to xs:float |
| Functions and Operators 3.1 | `casting-to-integer` | Casting to xs:integer |
| Functions and Operators 3.1 | `casting-to-list` | Casting to list types |
| Functions and Operators 3.1 | `casting-to-string` | Casting to xs:string and xs:untypedAtomic |
| Functions and Operators 3.1 | `casting-to-union` | Casting to union types |
| Functions and Operators 3.1 | `choosing-a-collation` | Choosing a collation |
| Functions and Operators 3.1 | `codepoint-collation` | The Unicode Codepoint Collation |
| Functions and Operators 3.1 | `comp.numeric` | Comparison operators on numeric values |
| Functions and Operators 3.1 | `constructor-functions-for-xsd-list-types` | Constructor functions for XML Schema built-in list types |
| Functions and Operators 3.1 | `constructor-functions-for-xsd-types` | Constructor functions for XML Schema built-in atomic types |
| Functions and Operators 3.1 | `constructor-functions-for-xsd-union-types` | Constructor functions for XML Schema built-in union types |
| Functions and Operators 3.1 | `constructor-qname-notation` | Constructor functions for xs:QName and xs:NOTATION |
| Functions and Operators 3.1 | `date-picture-string` | The picture string |
| Functions and Operators 3.1 | `date-time-duration-conformance` | Limits and precision |
| Functions and Operators 3.1 | `date-time-lexical-mapping` | Examples |
| Functions and Operators 3.1 | `dateTime-arithmetic` | Arithmetic operators on durations, dates and times |
| Functions and Operators 3.1 | `defining-decimal-format` | Defining a decimal format |
| Functions and Operators 3.1 | `duration-arithmetic` | Arithmetic operators on durations |
| Functions and Operators 3.1 | `duration-limits` | Limits and precision |
| Functions and Operators 3.1 | `errors` | Raising errors |
| Functions and Operators 3.1 | `errors-and-diagnostics` | Errors and diagnostics |
| Functions and Operators 3.1 | `flags` | Flags |
| Functions and Operators 3.1 | `formatting-fractional-seconds` | Formatting Fractional Seconds |
| Functions and Operators 3.1 | `formatting-integer-valued-components` | Formatting Integer-Valued Date/Time Components |
| Functions and Operators 3.1 | `formatting-other-components` | Formatting Other Components |
| Functions and Operators 3.1 | `formatting-the-number` | Formatting the number |
| Functions and Operators 3.1 | `formatting-timezones` | Formatting timezones |
| Functions and Operators 3.1 | `formatting-year-component` | Formatting the Year Component |
| Functions and Operators 3.1 | `func-QName` | fn:QName |
| Functions and Operators 3.1 | `func-abs` | fn:abs |
| Functions and Operators 3.1 | `func-adjust-date-to-timezone` | fn:adjust-date-to-timezone |
| Functions and Operators 3.1 | `func-adjust-dateTime-to-timezone` | fn:adjust-dateTime-to-timezone |
| Functions and Operators 3.1 | `func-adjust-time-to-timezone` | fn:adjust-time-to-timezone |
| Functions and Operators 3.1 | `func-analyze-string` | fn:analyze-string |
| Functions and Operators 3.1 | `func-apply` | fn:apply |
| Functions and Operators 3.1 | `func-array-filter` | array:filter |
| Functions and Operators 3.1 | `func-array-fold-left` | array:fold-left |
| Functions and Operators 3.1 | `func-array-for-each-pair` | array:for-each-pair |
| Functions and Operators 3.1 | `func-array-head` | array:head |
| Functions and Operators 3.1 | `func-ceiling` | fn:ceiling |
| Functions and Operators 3.1 | `func-collation-key` | fn:collation-key |
| Functions and Operators 3.1 | `func-compare` | fn:compare |
| Functions and Operators 3.1 | `func-contains` | fn:contains |
| Functions and Operators 3.1 | `func-current-date` | fn:current-date |
| Functions and Operators 3.1 | `func-current-dateTime` | fn:current-dateTime |
| Functions and Operators 3.1 | `func-current-time` | fn:current-time |
| Functions and Operators 3.1 | `func-data` | fn:data |
| Functions and Operators 3.1 | `func-dateTime` | fn:dateTime |
| Functions and Operators 3.1 | `func-dateTime-equal` | op:dateTime-equal |
| Functions and Operators 3.1 | `func-dayTimeDuration-greater-than` | op:dayTimeDuration-greater-than |
| Functions and Operators 3.1 | `func-default-collation` | fn:default-collation |
| Functions and Operators 3.1 | `func-default-language` | fn:default-language |
| Functions and Operators 3.1 | `func-divide-dayTimeDuration-by-dayTimeDuration` | op:divide-dayTimeDuration-by-dayTimeDuration |
| Functions and Operators 3.1 | `func-divide-yearMonthDuration` | op:divide-yearMonthDuration |
| Functions and Operators 3.1 | `func-divide-yearMonthDuration-by-yearMonthDuration` | op:divide-yearMonthDuration-by-yearMonthDuration |
| Functions and Operators 3.1 | `func-doc-available` | fn:doc-available |
| Functions and Operators 3.1 | `func-element-with-id` | fn:element-with-id |
| Functions and Operators 3.1 | `func-environment-variable` | fn:environment-variable |
| Functions and Operators 3.1 | `func-escape-html-uri` | fn:escape-html-uri |
| Functions and Operators 3.1 | `func-floor` | fn:floor |
| Functions and Operators 3.1 | `func-for-each` | fn:for-each |
| Functions and Operators 3.1 | `func-for-each-pair` | fn:for-each-pair |
| Functions and Operators 3.1 | `func-format-integer` | fn:format-integer |
| Functions and Operators 3.1 | `func-function-name` | fn:function-name |
| Functions and Operators 3.1 | `func-gDay-equal` | op:gDay-equal |
| Functions and Operators 3.1 | `func-gYear-equal` | op:gYear-equal |
| Functions and Operators 3.1 | `func-gYearMonth-equal` | op:gYearMonth-equal |
| Functions and Operators 3.1 | `func-generate-id` | fn:generate-id |
| Functions and Operators 3.1 | `func-idref` | fn:idref |
| Functions and Operators 3.1 | `func-iri-to-uri` | fn:iri-to-uri |
| Functions and Operators 3.1 | `func-json-doc` | fn:json-doc |
| Functions and Operators 3.1 | `func-lang` | fn:lang |
| Functions and Operators 3.1 | `func-lower-case` | fn:lower-case |
| Functions and Operators 3.1 | `func-map-get` | map:get |
| Functions and Operators 3.1 | `func-map-keys` | map:keys |
| Functions and Operators 3.1 | `func-map-merge` | map:merge |
| Functions and Operators 3.1 | `func-map-put` | map:put |
| Functions and Operators 3.1 | `func-math-atan2` | math:atan2 |
| Functions and Operators 3.1 | `func-math-log10` | math:log10 |
| Functions and Operators 3.1 | `func-math-pow` | math:pow |
| Functions and Operators 3.1 | `func-namespace-uri-for-prefix` | fn:namespace-uri-for-prefix |
| Functions and Operators 3.1 | `func-number` | fn:number |
| Functions and Operators 3.1 | `func-numeric-add` | op:numeric-add |
| Functions and Operators 3.1 | `func-numeric-divide` | op:numeric-divide |
| Functions and Operators 3.1 | `func-numeric-equal` | op:numeric-equal |
| Functions and Operators 3.1 | `func-overloading` | Function overloading |
| Functions and Operators 3.1 | `func-parse-ietf-date` | fn:parse-ietf-date |
| Functions and Operators 3.1 | `func-parse-json` | fn:parse-json |
| Functions and Operators 3.1 | `func-parse-xml-fragment` | fn:parse-xml-fragment |
| Functions and Operators 3.1 | `func-random-number-generator` | fn:random-number-generator |
| Functions and Operators 3.1 | `func-resolve-QName` | fn:resolve-QName |
| Functions and Operators 3.1 | `func-round` | fn:round |
| Functions and Operators 3.1 | `func-round-half-to-even` | fn:round-half-to-even |
| Functions and Operators 3.1 | `func-same-key` | op:same-key |
| Functions and Operators 3.1 | `func-signatures` | Function signatures and descriptions |
| Functions and Operators 3.1 | `func-sort` | fn:sort |
| Functions and Operators 3.1 | `func-substring` | fn:substring |
| Functions and Operators 3.1 | `func-substring-after` | fn:substring-after |
| Functions and Operators 3.1 | `func-upper-case` | fn:upper-case |
| Functions and Operators 3.1 | `func-uri-collection` | fn:uri-collection |
| Functions and Operators 3.1 | `general-seq-funcs` | General functions and operators on sequences |
| Functions and Operators 3.1 | `higher-order-functions` | Higher-order functions |
| Functions and Operators 3.1 | `html-ascii-case-insensitive-collation` | The HTML ASCII Case-Insensitive Collation |
| Functions and Operators 3.1 | `intro` | Introduction |
| Functions and Operators 3.1 | `json` | Conversion to and from JSON |
| Functions and Operators 3.1 | `json-functions` | Functions on JSON Data |
| Functions and Operators 3.1 | `json-to-xml-mapping` | XML Representation of JSON |
| Functions and Operators 3.1 | `map-functions` | Functions that Operate on Maps |
| Functions and Operators 3.1 | `map-operations` | Other Operations on Maps |
| Functions and Operators 3.1 | `matching-start-and-end` | Matching the Start and End of the String |
| Functions and Operators 3.1 | `numeric-functions` | Functions and operators on numerics |
| Functions and Operators 3.1 | `op.boolean` | Operators on Boolean values |
| Functions and Operators 3.1 | `sequence-functions` | Functions and operators on sequences |
| Functions and Operators 3.1 | `string-compare` | Comparison of strings |
| Functions and Operators 3.1 | `syntax-of-picture-string` | Syntax of the picture string |
| Functions and Operators 3.1 | `trigonometry` | Trigonometric and exponential functions |
| Functions and Operators 3.1 | `uca-collations` | The Unicode Collation Algorithm |
| Functions and Operators 3.1 | `width-modifier` | The Width Modifier |
| Functions and Operators 4.0 | `applying-functions-to-records` | Applying functions to records |
| Functions and Operators 4.0 | `array-sort-key-record` | Record fn:array-sort-key-record |
| Functions and Operators 4.0 | `attribute-conversion-plan-record` | Record fn:attribute-conversion-plan-record |
| Functions and Operators 4.0 | `basic-csv-to-xdm-mapping` | Basic parsing of CSV to arrays |
| Functions and Operators 4.0 | `captured-subexpressions` | Captured groups |
| Functions and Operators 4.0 | `casting-across-hierarchy` | Casting across the type hierarchy |
| Functions and Operators 4.0 | `casting-from-strings` | Casting from xs:string and xs:untypedAtomic |
| Functions and Operators 4.0 | `casting-numeric-to-string` | Casting numeric values to xs:string |
| Functions and Operators 4.0 | `casting-to-float` | Casting to xs:float |
| Functions and Operators 4.0 | `casting-to-integer` | Casting to xs:integer |
| Functions and Operators 4.0 | `casting-to-union` | Casting to union types |
| Functions and Operators 4.0 | `casting-within-branch` | Casting within a branch of the type hierarchy |
| Functions and Operators 4.0 | `comp.duration` | Comparing durations |
| Functions and Operators 4.0 | `compiled-regex-record` | Record fn:compiled-regex-record |
| Functions and Operators 4.0 | `component-extraction-dateTime` | Extracting components of dates and times |
| Functions and Operators 4.0 | `conformance` | Conformance |
| Functions and Operators 4.0 | `constructor-functions-for-user-defined-types` | Constructor functions for user-defined atomic and union types |
| Functions and Operators 4.0 | `constructor-functions-for-xsd-types` | Constructor functions for XML Schema built-in atomic types |
| Functions and Operators 4.0 | `csv-comments` | Comments |
| Functions and Operators 4.0 | `csv-delimiters` | CSV separator and quoting |
| Functions and Operators 4.0 | `csv-field-quoting` | Field quoting |
| Functions and Operators 4.0 | `csv-functions` | Functions on CSV Data |
| Functions and Operators 4.0 | `element-and-attribute-content` | Element and Attribute Content |
| Functions and Operators 4.0 | `element-and-attribute-names` | Element and Attribute Names |
| Functions and Operators 4.0 | `element-conversion-plan-record` | Record fn:element-conversion-plan-record |
| Functions and Operators 4.0 | `flags` | Flags |
| Functions and Operators 4.0 | `formatting-the-number` | Formatting the number |
| Functions and Operators 4.0 | `func-QName` | fn:QName |
| Functions and Operators 4.0 | `func-all-different` | fn:all-different |
| Functions and Operators 4.0 | `func-all-equal` | fn:all-equal |
| Functions and Operators 4.0 | `func-analyze-string` | fn:analyze-string |
| Functions and Operators 4.0 | `func-apply` | fn:apply |
| Functions and Operators 4.0 | `func-array-build` | array:build |
| Functions and Operators 4.0 | `func-array-empty` | array:empty |
| Functions and Operators 4.0 | `func-array-filter` | array:filter |
| Functions and Operators 4.0 | `func-array-foot` | array:foot |
| Functions and Operators 4.0 | `func-array-for-each` | array:for-each |
| Functions and Operators 4.0 | `func-array-for-each-pair` | array:for-each-pair |
| Functions and Operators 4.0 | `func-array-get` | array:get |
| Functions and Operators 4.0 | `func-array-index-of` | array:index-of |
| Functions and Operators 4.0 | `func-array-index-where` | array:index-where |
| Functions and Operators 4.0 | `func-array-items` | array:items |
| Functions and Operators 4.0 | `func-array-members` | array:members |
| Functions and Operators 4.0 | `func-array-of-members` | array:of-members |
| Functions and Operators 4.0 | `func-array-slice` | array:slice |
| Functions and Operators 4.0 | `func-array-sort-by` | array:sort-by |
| Functions and Operators 4.0 | `func-array-sort-with` | array:sort-with |
| Functions and Operators 4.0 | `func-array-split` | array:split |
| Functions and Operators 4.0 | `func-array-trunk` | array:trunk |
| Functions and Operators 4.0 | `func-atomic-equal` | fn:atomic-equal |
| Functions and Operators 4.0 | `func-atomic-type-annotation` | fn:atomic-type-annotation |
| Functions and Operators 4.0 | `func-build-dateTime` | fn:build-dateTime |
| Functions and Operators 4.0 | `func-build-uri` | fn:build-uri |
| Functions and Operators 4.0 | `func-char` | fn:char |
| Functions and Operators 4.0 | `func-characters` | fn:characters |
| Functions and Operators 4.0 | `func-civil-timezone` | fn:civil-timezone |
| Functions and Operators 4.0 | `func-collation` | fn:collation |
| Functions and Operators 4.0 | `func-collation-available` | fn:collation-available |
| Functions and Operators 4.0 | `func-collection` | fn:collection |
| Functions and Operators 4.0 | `func-compare` | fn:compare |
| Functions and Operators 4.0 | `func-concat` | fn:concat |
| Functions and Operators 4.0 | `func-contains-subsequence` | fn:contains-subsequence |
| Functions and Operators 4.0 | `func-csv-doc` | fn:csv-doc |
| Functions and Operators 4.0 | `func-csv-to-xml` | fn:csv-to-xml |
| Functions and Operators 4.0 | `func-data` | fn:data |
| Functions and Operators 4.0 | `func-day-from-dateTime` | fn:day-from-dateTime |
| Functions and Operators 4.0 | `func-days-in-month` | fn:days-in-month |
| Functions and Operators 4.0 | `func-decode-from-uri` | fn:decode-from-uri |
| Functions and Operators 4.0 | `func-deep-equal` | fn:deep-equal |
| Functions and Operators 4.0 | `func-distinct-ordered-nodes` | fn:distinct-ordered-nodes |
| Functions and Operators 4.0 | `func-divide-decimals` | fn:divide-decimals |
| Functions and Operators 4.0 | `func-divide-duration-by-number` | op:divide-duration-by-number |
| Functions and Operators 4.0 | `func-do-until` | fn:do-until |
| Functions and Operators 4.0 | `func-doc` | fn:doc |
| Functions and Operators 4.0 | `func-doc-available` | fn:doc-available |
| Functions and Operators 4.0 | `func-drop-while` | fn:drop-while |
| Functions and Operators 4.0 | `func-duplicate-values` | fn:duplicate-values |
| Functions and Operators 4.0 | `func-duration-to-seconds` | fn:duration-to-seconds |
| Functions and Operators 4.0 | `func-element-to-map` | fn:element-to-map |
| Functions and Operators 4.0 | `func-element-to-map-plan` | fn:element-to-map-plan |
| Functions and Operators 4.0 | `func-ends-with-subsequence` | fn:ends-with-subsequence |
| Functions and Operators 4.0 | `func-every` | fn:every |
| Functions and Operators 4.0 | `func-expanded-QName` | fn:expanded-QName |
| Functions and Operators 4.0 | `func-filter` | fn:filter |
| Functions and Operators 4.0 | `func-foot` | fn:foot |
| Functions and Operators 4.0 | `func-for-each` | fn:for-each |
| Functions and Operators 4.0 | `func-for-each-pair` | fn:for-each-pair |
| Functions and Operators 4.0 | `func-format-date` | fn:format-date |
| Functions and Operators 4.0 | `func-format-dateTime` | fn:format-dateTime |
| Functions and Operators 4.0 | `func-format-integer` | fn:format-integer |
| Functions and Operators 4.0 | `func-format-number` | fn:format-number |
| Functions and Operators 4.0 | `func-format-time` | fn:format-time |
| Functions and Operators 4.0 | `func-function-annotations` | fn:function-annotations |
| Functions and Operators 4.0 | `func-function-lookup` | fn:function-lookup |
| Functions and Operators 4.0 | `func-generate` | fn:generate |
| Functions and Operators 4.0 | `func-generate-id` | fn:generate-id |
| Functions and Operators 4.0 | `func-graphemes` | fn:graphemes |
| Functions and Operators 4.0 | `func-has-children` | fn:has-children |
| Functions and Operators 4.0 | `func-hash` | fn:hash |
| Functions and Operators 4.0 | `func-highest` | fn:highest |
| Functions and Operators 4.0 | `func-hours-from-dateTime` | fn:hours-from-dateTime |
| Functions and Operators 4.0 | `func-html-doc` | fn:html-doc |
| Functions and Operators 4.0 | `func-identity` | fn:identity |
| Functions and Operators 4.0 | `func-in-scope-namespaces` | fn:in-scope-namespaces |
| Functions and Operators 4.0 | `func-index-of` | fn:index-of |
| Functions and Operators 4.0 | `func-index-of-substring` | fn:index-of-substring |
| Functions and Operators 4.0 | `func-index-where` | fn:index-where |
| Functions and Operators 4.0 | `func-insert-separator` | fn:insert-separator |
| Functions and Operators 4.0 | `func-is-NaN` | fn:is-NaN |
| Functions and Operators 4.0 | `func-items-at` | fn:items-at |
| Functions and Operators 4.0 | `func-jkey` | fn:jkey |
| Functions and Operators 4.0 | `func-jtree` | fn:jtree |
| Functions and Operators 4.0 | `func-jvalue` | fn:jvalue |
| Functions and Operators 4.0 | `func-load-xquery-module` | fn:load-xquery-module |
| Functions and Operators 4.0 | `func-lowest` | fn:lowest |
| Functions and Operators 4.0 | `func-map-build` | map:build |
| Functions and Operators 4.0 | `func-map-empty` | map:empty |
| Functions and Operators 4.0 | `func-map-entries` | map:entries |
| Functions and Operators 4.0 | `func-map-filter` | map:filter |
| Functions and Operators 4.0 | `func-map-for-each` | map:for-each |
| Functions and Operators 4.0 | `func-map-get` | map:get |
| Functions and Operators 4.0 | `func-map-items` | map:items |
| Functions and Operators 4.0 | `func-map-to-element` | fn:map-to-element |
| Functions and Operators 4.0 | `func-matching-segments` | fn:matching-segments |
| Functions and Operators 4.0 | `func-math-cosh` | math:cosh |
| Functions and Operators 4.0 | `func-math-e` | math:e |
| Functions and Operators 4.0 | `func-math-sinh` | math:sinh |
| Functions and Operators 4.0 | `func-math-tanh` | math:tanh |
| Functions and Operators 4.0 | `func-max` | fn:max |
| Functions and Operators 4.0 | `func-message` | fn:message |
| Functions and Operators 4.0 | `func-min` | fn:min |
| Functions and Operators 4.0 | `func-minutes-from-dateTime` | fn:minutes-from-dateTime |
| Functions and Operators 4.0 | `func-month-from-dateTime` | fn:month-from-dateTime |
| Functions and Operators 4.0 | `func-multiply-duration-by-number` | op:multiply-duration-by-number |
| Functions and Operators 4.0 | `func-name` | fn:name |
| Functions and Operators 4.0 | `func-node-type-annotation` | fn:node-type-annotation |
| Functions and Operators 4.0 | `func-normalize-space` | fn:normalize-space |
| Functions and Operators 4.0 | `func-normalize-unicode` | fn:normalize-unicode |
| Functions and Operators 4.0 | `func-number` | fn:number |
| Functions and Operators 4.0 | `func-op` | fn:op |
| Functions and Operators 4.0 | `func-pad-string` | fn:pad-string |
| Functions and Operators 4.0 | `func-parse-QName` | fn:parse-QName |
| Functions and Operators 4.0 | `func-parse-csv` | fn:parse-csv |
| Functions and Operators 4.0 | `func-parse-html` | fn:parse-html |
| Functions and Operators 4.0 | `func-parse-integer` | fn:parse-integer |
| Functions and Operators 4.0 | `func-parse-json` | fn:parse-json |
| Functions and Operators 4.0 | `func-parse-uri` | fn:parse-uri |
| Functions and Operators 4.0 | `func-parse-xml` | fn:parse-xml |
| Functions and Operators 4.0 | `func-parse-xml-fragment` | fn:parse-xml-fragment |
| Functions and Operators 4.0 | `func-partial-apply` | fn:partial-apply |
| Functions and Operators 4.0 | `func-partition` | fn:partition |
| Functions and Operators 4.0 | `func-parts-of-dateTime` | fn:parts-of-dateTime |
| Functions and Operators 4.0 | `func-path` | fn:path |
| Functions and Operators 4.0 | `func-random-number-generator` | fn:random-number-generator |
| Functions and Operators 4.0 | `func-regex` | fn:regex |
| Functions and Operators 4.0 | `func-remove` | fn:remove |
| Functions and Operators 4.0 | `func-replace` | fn:replace |
| Functions and Operators 4.0 | `func-replicate` | fn:replicate |
| Functions and Operators 4.0 | `func-resolve-uri` | fn:resolve-uri |
| Functions and Operators 4.0 | `func-root` | fn:root |
| Functions and Operators 4.0 | `func-round` | fn:round |
| Functions and Operators 4.0 | `func-round-half-to-even` | fn:round-half-to-even |
| Functions and Operators 4.0 | `func-scan` | fn:scan |
| Functions and Operators 4.0 | `func-schema-type` | fn:schema-type |
| Functions and Operators 4.0 | `func-seconds` | fn:seconds |
| Functions and Operators 4.0 | `func-seconds-from-dateTime` | fn:seconds-from-dateTime |
| Functions and Operators 4.0 | `func-siblings` | fn:siblings |
| Functions and Operators 4.0 | `func-slice` | fn:slice |
| Functions and Operators 4.0 | `func-some` | fn:some |
| Functions and Operators 4.0 | `func-sort-by` | fn:sort-by |
| Functions and Operators 4.0 | `func-sort-with` | fn:sort-with |
| Functions and Operators 4.0 | `func-starts-with-subsequence` | fn:starts-with-subsequence |
| Functions and Operators 4.0 | `func-string` | fn:string |
| Functions and Operators 4.0 | `func-string-length` | fn:string-length |
| Functions and Operators 4.0 | `func-subsequence` | fn:subsequence |
| Functions and Operators 4.0 | `func-substring` | fn:substring |
| Functions and Operators 4.0 | `func-substring-after-last` | fn:substring-after-last |
| Functions and Operators 4.0 | `func-substring-before-last` | fn:substring-before-last |
| Functions and Operators 4.0 | `func-system-properties` | fn:system-properties |
| Functions and Operators 4.0 | `func-take-while` | fn:take-while |
| Functions and Operators 4.0 | `func-timezone-from-dateTime` | fn:timezone-from-dateTime |
| Functions and Operators 4.0 | `func-tokenize` | fn:tokenize |
| Functions and Operators 4.0 | `func-transform` | fn:transform |
| Functions and Operators 4.0 | `func-transitive-closure` | fn:transitive-closure |
| Functions and Operators 4.0 | `func-trim-space` | fn:trim-space |
| Functions and Operators 4.0 | `func-true` | fn:true |
| Functions and Operators 4.0 | `func-trunk` | fn:trunk |
| Functions and Operators 4.0 | `func-type-of` | fn:type-of |
| Functions and Operators 4.0 | `func-unix-dateTime` | fn:unix-dateTime |
| Functions and Operators 4.0 | `func-unparsed-binary` | fn:unparsed-binary |
| Functions and Operators 4.0 | `func-unparsed-text` | fn:unparsed-text |
| Functions and Operators 4.0 | `func-unparsed-text-available` | fn:unparsed-text-available |
| Functions and Operators 4.0 | `func-unparsed-text-lines` | fn:unparsed-text-lines |
| Functions and Operators 4.0 | `func-update` | fn:update |
| Functions and Operators 4.0 | `func-uri-collection` | fn:uri-collection |
| Functions and Operators 4.0 | `func-void` | fn:void |
| Functions and Operators 4.0 | `func-while-do` | fn:while-do |
| Functions and Operators 4.0 | `func-xml-to-json` | fn:xml-to-json |
| Functions and Operators 4.0 | `func-xsd-validator` | fn:xsd-validator |
| Functions and Operators 4.0 | `func-year-from-dateTime` | fn:year-from-dateTime |
| Functions and Operators 4.0 | `functions-on-jnodes` | Functions on JNodes |
| Functions and Operators 4.0 | `html-ascii-case-insensitive-collation` | The HTML ASCII Case-Insensitive Collation |
| Functions and Operators 4.0 | `html-attributes-accessor` | attributes Accessor |
| Functions and Operators 4.0 | `html-functions` | Functions on HTML Data |
| Functions and Operators 4.0 | `html-is-id-accessor` | is-id Accessor |
| Functions and Operators 4.0 | `html-node-name-accessor` | node-name Accessor |
| Functions and Operators 4.0 | `html-parent-accessor` | parent Accessor |
| Functions and Operators 4.0 | `html-text-node-string-construction` | Text node string construction |
| Functions and Operators 4.0 | `html-xdm-mapping` | XDM Mapping from HTML DOM Nodes |
| Functions and Operators 4.0 | `id-conversion-plan-structure` | Structure of the conversion plan |
| Functions and Operators 4.0 | `id-converting-maps-to-elements` | Converting maps to elements |
| Functions and Operators 4.0 | `id-creating-a-conversion-plan` | Creating a conversion plan |
| Functions and Operators 4.0 | `id-element-layouts` | Element Layouts |
| Functions and Operators 4.0 | `id-empty-layout` | Layout: Empty Content |
| Functions and Operators 4.0 | `id-empty-plus-layout` | Layout: Empty Content with Attributes |
| Functions and Operators 4.0 | `id-function-calls` | Function calls |
| Functions and Operators 4.0 | `id-function-signatures-notes` | Notes |
| Functions and Operators 4.0 | `id-function-signatures-signature` | Function signature |
| Functions and Operators 4.0 | `id-inferring-data-type` | Inferring a data type |
| Functions and Operators 4.0 | `id-list-layout` | Layout: Simple List |
| Functions and Operators 4.0 | `id-list-plus-layout` | Layout: List with Attributes |
| Functions and Operators 4.0 | `id-map-to-element-plan` | Selecting a layout |
| Functions and Operators 4.0 | `id-map-to-element-value` | Reconstructing an element |
| Functions and Operators 4.0 | `id-mixed-layout` | Layout: Mixed |
| Functions and Operators 4.0 | `id-record-layout` | Layout: Record |
| Functions and Operators 4.0 | `id-regex-grammar` | Regular expression grammar |
| Functions and Operators 4.0 | `id-regex-processing-model` | Processing model for regular expressions |
| Functions and Operators 4.0 | `id-schema-based-conversion` | Schema-based conversion |
| Functions and Operators 4.0 | `id-selecting-element-layout` | Selecting an element layout |
| Functions and Operators 4.0 | `id-sequence-layout` | Layout: Sequence |
| Functions and Operators 4.0 | `id-simple-layout` | Layout: Simple Content |
| Functions and Operators 4.0 | `id-simple-plus-layout` | Layout: Simple Content with Attributes |
| Functions and Operators 4.0 | `id-xml-layout` | Layout: Serialized XML |
| Functions and Operators 4.0 | `id-xsi-attributes` | Attributes in the xsi namespace |
| Functions and Operators 4.0 | `json-character-repertoire` | JSON character repertoire |
| Functions and Operators 4.0 | `lang-cal-place` | The language, calendar, and place arguments |
| Functions and Operators 4.0 | `location-record` | Record fn:location-record |
| Functions and Operators 4.0 | `matching-segment-record` | Record fn:matching-segment-record |
| Functions and Operators 4.0 | `numeric-types` | Numeric types |
| Functions and Operators 4.0 | `parsed-csv-structure-record` | Record fn:parsed-csv-structure-record |
| Functions and Operators 4.0 | `properties-of-functions` | Properties of functions |
| Functions and Operators 4.0 | `random-number-generator-record` | Record fn:random-number-generator-record |
| Functions and Operators 4.0 | `regex-boundary-assertions` | Boundary assertions |
| Functions and Operators 4.0 | `regex-syntax` | Regular expression syntax |
| Functions and Operators 4.0 | `schema-type-record` | Record fn:schema-type-record |
| Functions and Operators 4.0 | `sort-key-record` | Record fn:sort-key-record |
| Functions and Operators 4.0 | `uca-collations` | The Unicode Collation Algorithm |
| Functions and Operators 4.0 | `unicode-case-insensitive-collation` | The Unicode case-insensitive collation |
| Functions and Operators 4.0 | `xml-to-json-mappings` | Converting elements to maps |
| Functions and Operators 4.0 | `xsd-validation` | XSD validation |
| Serialization 3.1 | `ADAPTIVE_ITEM-SEPARATOR` | Adaptive Output Method: the item-separator Parameter |
| Serialization 3.1 | `ADAPTIVE_OMIT-XML-DECLARATION` | Adaptive Output Method: the omit-xml-declaration and standalone Parameters |
| Serialization 3.1 | `HTML_ATTRIBS` | Writing Attributes |
| Serialization 3.1 | `HTML_CDATA-SECTION-ELEMENTS` | HTML Output Method: the cdata-section-elements Parameter |
| Serialization 3.1 | `HTML_CHARDATA` | Writing Character Data |
| Serialization 3.1 | `HTML_DOCTYPE` | HTML Output Method: the doctype-system and doctype-public Parameters |
| Serialization 3.1 | `HTML_ESCAPE-URI-ATTRIBUTES` | HTML Output Method: the escape-uri-attributes Parameter |
| Serialization 3.1 | `HTML_INCLUDE-CONTENT-TYPE` | HTML Output Method: the include-content-type Parameter |
| Serialization 3.1 | `HTML_INDENT` | HTML Output Method: the indent and suppress-indentation Parameters |
| Serialization 3.1 | `HTML_MARKUP` | Markup for Elements |
| Serialization 3.1 | `HTML_VERSION` | HTML Output Method: the version and html-version Parameters |
| Serialization 3.1 | `JSON_ALLOW-DUPLICATE-NAMES` | JSON Output Method: the allow-duplicate-names Parameter |
| Serialization 3.1 | `JSON_INDENT` | JSON Output Method: the indent and suppress-indentation Parameters |
| Serialization 3.1 | `JSON_JSON-NODE-OUTPUT-METHOD` | JSON Output Method: the json-node-output-method Parameter |
| Serialization 3.1 | `JSON_USE-CHARACTER-MAPS` | JSON Output Method: the use-character-maps Parameter |
| Serialization 3.1 | `TEXT_ENCODING` | Text Output Method: the encoding Parameter |
| Serialization 3.1 | `TEXT_NORMALIZATION-FORM` | Text Output Method: the normalization-form Parameter |
| Serialization 3.1 | `XHTML_DOCTYPE` | XHTML Output Method: the doctype-system and doctype-public Parameters |
| Serialization 3.1 | `XHTML_ESCAPE-URI-ATTRIBUTES` | XHTML Output Method: the escape-uri-attributes Parameter |
| Serialization 3.1 | `XHTML_INCLUDE-CONTENT-TYPE` | XHTML Output Method: the include-content-type Parameter |
| Serialization 3.1 | `XHTML_INDENT` | XHTML Output Method: the indent and suppress-indentation Parameters |
| Serialization 3.1 | `XHTML_NORMALIZATION-FORM` | XHTML Output Method: the normalization-form Parameter |
| Serialization 3.1 | `XML_CDATA-SECTION-ELEMENTS` | XML Output Method: the cdata-section-elements Parameter |
| Serialization 3.1 | `XML_DOCTYPE` | XML Output Method: the doctype-system and doctype-public Parameters |
| Serialization 3.1 | `XML_ENCODING` | XML Output Method: the encoding Parameter |
| Serialization 3.1 | `XML_NORMALIZATION-FORM` | XML Output Method: the normalization-form Parameter |
| Serialization 3.1 | `XML_PARAMS` | The Influence of Serialization Parameters upon the XML Output Method |
| Serialization 3.1 | `XML_VERSION` | XML Output Method: the version Parameter |
| Serialization 3.1 | `adaptive-output` | Adaptive Output Method |
| Serialization 3.1 | `character-maps` | Character Maps |
| Serialization 3.1 | `html-output` | HTML Output Method |
| Serialization 3.1 | `json-output` | JSON Output Method |
| Serialization 3.1 | `serdm` | Sequence Normalization |
| Serialization 3.1 | `text-output` | Text Output Method |
| Serialization 3.1 | `xhtml-output` | XHTML Output Method |
| Serialization 3.1 | `xml-indent` | XML Output Method: the indent and suppress-indentation Parameters |
| Serialization 3.1 | `xml-output` | XML Output Method |
| Serialization 3.1 | `xml-undeclare-NS` | XML Output Method: the undeclare-prefixes Parameter |
| Serialization 4.0 | `ADAPTIVE_LINE-ENDING` | Adaptive Output Method: line-ending |
| Serialization 4.0 | `CSV_HEADER` | CSV Output Method: csv-header |
| Serialization 4.0 | `CSV_PARAMS` | The Influence of Serialization Parameters upon the CSV Output Method |
| Serialization 4.0 | `CSV_QUOTE-CHARACTER` | CSV Output Method: csv-quote-character |
| Serialization 4.0 | `CSV_SEPARATOR` | CSV Output Method: csv-separator |
| Serialization 4.0 | `HTML_COMMENTS_AND_PIS` | Writing Comments and Processing Instructions |
| Serialization 4.0 | `HTML_DOCTYPE` | HTML Output Method: doctype-system and doctype-public |
| Serialization 4.0 | `HTML_INCLUDE-CONTENT-TYPE` | HTML Output Method:include-content-type |
| Serialization 4.0 | `HTML_PARAMS` | Serialization Parameters for the HTML Output Method |
| Serialization 4.0 | `JSON_CANONICAL` | JSON Output Method: canonical |
| Serialization 4.0 | `JSON_ESCAPE-SOLIDUS` | JSON Output Method: escape-solidus |
| Serialization 4.0 | `JSON_INDENT-UNIT` | JSON Output Method: indent-unit |
| Serialization 4.0 | `JSON_JSON-LINES` | JSON Output Method: json-lines |
| Serialization 4.0 | `JSON_LINE-ENDING` | JSON Output Method: line-ending |
| Serialization 4.0 | `XHTML_CANONICAL` | XHTML Output Method: canonical |
| Serialization 4.0 | `XHTML_INCLUDE-CONTENT-TYPE` | XHTML Output Method: include-content-type |
| Serialization 4.0 | `XHTML_NORMALIZATION-FORM` | XHTML Output Method: normalization-form |
| Serialization 4.0 | `XML_CANONICAL` | XML Output Method: canonical |
| Serialization 4.0 | `XML_INDENT-ATTRIBUTES` | XML Output Method: indent-attributes |
| Serialization 4.0 | `XML_INDENT-UNIT` | XML Output Method: indent-unit |
| Serialization 4.0 | `XML_LINE-ENDING` | XML Output Method: line-ending |
| Serialization 4.0 | `XML_NORMALIZATION-FORM` | XML Output Method: normalization-form |
| Serialization 4.0 | `adaptive-output` | Adaptive Output Method |
| Serialization 4.0 | `csv-output` | CSV Output Method |
| Serialization 4.0 | `html-output` | HTML Output Method |
| Serialization 4.0 | `id-json-lines` | JSON Lines |
| Serialization 4.0 | `input-to-csv-serialization` | Input to CSV Serialization |
| Serialization 4.0 | `serializing-csv` | Serializing a CSV Structure |
| Serialization 4.0 | `serializing-json-items` | Serializing Items |
| Serialization 4.0 | `xhtml-output` | XHTML Output Method |
| XDM 3.1 | `AttributeNode` | Attribute Nodes |
| XDM 3.1 | `AttributeNodeAccessors` | Accessors |
| XDM 3.1 | `CommentNode` | Comment Nodes |
| XDM 3.1 | `CommentNodeAccessors` | Accessors |
| XDM 3.1 | `DocumentNode` | Document Nodes |
| XDM 3.1 | `ElementNode` | Element Nodes |
| XDM 3.1 | `ElementNodeOverview` | Overview |
| XDM 3.1 | `NamespaceNode` | Namespace Nodes |
| XDM 3.1 | `NamespaceNodeAccessors` | Accessors |
| XDM 3.1 | `NamespaceNodeOverview` | Overview |
| XDM 3.1 | `Node` | Nodes |
| XDM 3.1 | `ProcessingInstructionNode` | Processing Instruction Nodes |
| XDM 3.1 | `ProcessingInstructionNodeAccessors` | Accessors |
| XDM 3.1 | `TextNode` | Text Nodes |
| XDM 3.1 | `TextNodeOverview` | Overview |
| XDM 3.1 | `TypedValueDetermination` | Typed Value Determination |
| XDM 3.1 | `array-items` | Array Items |
| XDM 3.1 | `const-infoset` | Construction from an Infoset |
| XDM 3.1 | `const-infoset-comment` | Construction from an Infoset |
| XDM 3.1 | `const-infoset-document` | Construction from an Infoset |
| XDM 3.1 | `const-infoset-text` | Construction from an Infoset |
| XDM 3.1 | `const-psvi-text` | Construction from a PSVI |
| XDM 3.1 | `dm-base-uri` | base-uri Accessor |
| XDM 3.1 | `dm-children` | children Accessor |
| XDM 3.1 | `dm-document-uri` | document-uri Accessor |
| XDM 3.1 | `dm-is-id` | is-id Accessor |
| XDM 3.1 | `dm-is-idrefs` | is-idrefs Accessor |
| XDM 3.1 | `dm-namespace-nodes` | namespace-nodes Accessor |
| XDM 3.1 | `dm-node-name` | node-name Accessor |
| XDM 3.1 | `dm-typed-value` | typed-value Accessor |
| XDM 3.1 | `document-order` | Document Order |
| XDM 3.1 | `map-items` | Map Items |
| XDM 3.1 | `notation` | Notation |
| XDM 3.1 | `qnames-and-notations` | QNames and NOTATIONS |
| XDM 3.1 | `typed-string-relationships` | Relationship Between Typed-Value and String-Value |
| XDM 3.1 | `types-hierarchy` | Type System |
| XDM 3.1 | `types-representation` | Representation of Types |
| XDM 3.1 | `xml-and-xsd-versions` | XML and XSD Versions |
| XDM 4.0 | `PSVI2NodeTypes` | Element and Attribute Node Types |
| XDM 4.0 | `generic-nodes` | Generic Nodes (GNodes) |
| XDM 4.0 | `id-JNodes` | JNodes |
| XDM 4.0 | `types-predefined` | Types predefined outside of XML Schema |
| XDM 4.0 | `xml-and-xsd-versions` | XML and XSD Versions |
| XQuery Update Facility 3.0 | `id-applying-pending-updates` | Applying Pending Updates |
| XQuery Update Facility 3.0 | `id-comma-expr` | Comma Expression |
| XQuery Update Facility 3.0 | `id-conditional-expr` | Conditional Expression |
| XQuery Update Facility 3.0 | `id-context-item-declaration` | Context Item Declaration |
| XQuery Update Facility 3.0 | `id-declare-updating-function` | Declaring an Updating Function |
| XQuery Update Facility 3.0 | `id-dynamic-function-invocation` | Dynamic Function Invocation |
| XQuery Update Facility 3.0 | `id-dynamic-updating-function-invocation` | Dynamic Updating Function Invocation |
| XQuery Update Facility 3.0 | `id-extensions-to-existing` | Extensions to Existing Expressions |
| XQuery Update Facility 3.0 | `id-flwor-expr` | FLWOR Expression |
| XQuery Update Facility 3.0 | `id-func-put` | fn:put |
| XQuery Update Facility 3.0 | `id-function-call` | Function Calls |
| XQuery Update Facility 3.0 | `id-function-declaration` | Function Declaration |
| XQuery Update Facility 3.0 | `id-inline-function` | Inline Functions |
| XQuery Update Facility 3.0 | `id-match-updating-function` | Testing for an Updating Function |
| XQuery Update Facility 3.0 | `id-new-expressions` | New Kinds of Expressions |
| XQuery Update Facility 3.0 | `id-other-expr` | Other Expressions |
| XQuery Update Facility 3.0 | `id-pending-update-lists` | Pending Update Lists |
| XQuery Update Facility 3.0 | `id-prolog-extensions` | Extensions to the Prolog |
| XQuery Update Facility 3.0 | `id-replace` | Replace |
| XQuery Update Facility 3.0 | `id-replacing-node-value` | Replacing the Value of a Node |
| XQuery Update Facility 3.0 | `id-revalidation-declaration` | Revalidation Declaration |
| XQuery Update Facility 3.0 | `id-revalidation-mode` | Revalidation Mode |
| XQuery Update Facility 3.0 | `id-switch-expr` | Switch Expression |
| XQuery Update Facility 3.0 | `id-terminology` | Terminology |
| XQuery Update Facility 3.0 | `id-transform-with` | Transform With |
| XQuery Update Facility 3.0 | `id-typeswitch-expr` | Typeswitch Expression |
| XQuery Update Facility 3.0 | `id-upd-compatibility-check` | upd:compatibilityCheck |
| XQuery Update Facility 3.0 | `id-upd-delete` | upd:delete |
| XQuery Update Facility 3.0 | `id-upd-insert-attributes` | upd:insertAttributes |
| XQuery Update Facility 3.0 | `id-upd-merge-updates` | upd:mergeUpdates |
| XQuery Update Facility 3.0 | `id-upd-put` | upd:put |
| XQuery Update Facility 3.0 | `id-upd-remove-type` | upd:removeType |
| XQuery Update Facility 3.0 | `id-upd-rename` | upd:rename |
| XQuery Update Facility 3.0 | `id-upd-revalidate` | upd:revalidate |
| XQuery Update Facility 3.0 | `id-upd-set-to-untyped` | upd:setToUntyped |
| XQuery Update Facility 3.0 | `id-update-operations` | Update Operations |
| XQuery Update Facility 3.0 | `id-update-operations-pre` | Update Operations |
| XQuery Update Facility 3.0 | `id-update-primitives` | Update Primitives |
| XQuery Update Facility 3.0 | `id-updating-expressions` | Updating Expressions |
| XQuery Update Facility 3.0 | `id-updating-functions` | Updating Functions |
| XQuery Update Facility 3.0 | `id-variable-declaration` | Variable Declaration |
| XML Schema 1.1 Part 1 | `Assertion_details` | The Assertion Schema Component |
| XML Schema 1.1 Part 1 | `Complex_Type_Definition_details` | The Complex Type Definition Schema Component |
| XML Schema 1.1 Part 1 | `Element_Declaration_details` | The Element Declaration Schema Component |
| XML Schema 1.1 Part 1 | `builtin-ctd` | Built-in Complex Type Definition |
| XML Schema 1.1 Part 1 | `chameleon-xslt` | Transformation for Chameleon Inclusion |
| XML Schema 1.1 Part 1 | `composition-schemaImport` | References to schema components across namespaces (<import>) |
| XML Schema 1.1 Part 1 | `compound-schema` | Assembling a schema for a single target namespace from multiple schema definition documents (<include>) |
| XML Schema 1.1 Part 1 | `coss-identity-constraint` | Constraints on Identity-constraint Definition Schema Components |
| XML Schema 1.1 Part 1 | `dcl.ctd.anyatt` | Mapping Rule for Attribute Wildcard Property |
| XML Schema 1.1 Part 1 | `dcl.ctd.ctcc.common` | Mapping Rules for Content Type Property of Complex Content |
| XML Schema 1.1 Part 1 | `dcl.ctd.ctsc` | Mapping Rules for Complex Types with Simple Content |
| XML Schema 1.1 Part 1 | `dcl.elt.global` | Mapping Rules for Top-Level Element Declarations |
| XML Schema 1.1 Part 1 | `dcl.wc.wc` | Mapping from <any> and <anyAttribute> to a Wildcard Component |
| XML Schema 1.1 Part 1 | `declare-assertion` | XML Representation of Assertion Schema Components |
| XML Schema 1.1 Part 1 | `declare-attribute` | XML Representation of Attribute Declaration Schema Components |
| XML Schema 1.1 Part 1 | `declare-attributeGroup-wildcard` | Common Rules for Attribute Wildcards |
| XML Schema 1.1 Part 1 | `declare-element` | XML Representation of Element Declaration Schema Components |
| XML Schema 1.1 Part 1 | `declare-key` | XML Representation of Identity-constraint Definition Schema Components |
| XML Schema 1.1 Part 1 | `declare-openness` | XML Representation of Wildcard Schema Components |
| XML Schema 1.1 Part 1 | `declare-type` | XML Representation of Complex Type Definition Schema Components |
| XML Schema 1.1 Part 1 | `map.std.common` | Common mapping rules for Simple Type Definitions |
| XML Schema 1.1 Part 1 | `map.std.list` | Mapping Rules for Lists |
| XML Schema 1.1 Part 1 | `modify-schema` | Including modified component definitions (<redefine>) |
| XML Schema 1.1 Part 1 | `override-schema` | Overriding component definitions (<override>) |
| XML Schema 1.1 Part 1 | `sec-c-fields-xpaths` | Fields Value OK |
| XML Schema 1.1 Part 1 | `sec-c-props-correct` | Identity-constraint Definition Properties Correct |
| XML Schema 1.1 Part 1 | `sec-c-selector-xpath` | Selector Value OK |
| XML Schema 1.1 Part 1 | `sec-cos-aw-intersect` | Attribute Wildcard Intersection |
| XML Schema 1.1 Part 1 | `sec-cos-aw-union` | Attribute Wildcard Union |
| XML Schema 1.1 Part 1 | `sec-cos-ct-derived-ok` | Type Derivation OK (Complex) |
| XML Schema 1.1 Part 1 | `sec-cos-element-consistent` | Element Declarations Consistent |
| XML Schema 1.1 Part 1 | `sec-cos-equiv-derived-ok-rec` | Substitution Group OK (Transitive) |
| XML Schema 1.1 Part 1 | `sec-cos-group-emptiable` | Particle Emptiable |
| XML Schema 1.1 Part 1 | `sec-cos-nonambig` | Unique Particle Attribution |
| XML Schema 1.1 Part 1 | `sec-cos-st-derived-ok` | Type Derivation OK (Simple) |
| XML Schema 1.1 Part 1 | `sec-ct-props-correct` | Complex Type Definition Properties Correct |
| XML Schema 1.1 Part 1 | `sec-cvc-accept` | Element Sequence Accepted (Particle) |
| XML Schema 1.1 Part 1 | `sec-cvc-assertion` | Assertion Satisfied |
| XML Schema 1.1 Part 1 | `sec-cvc-au` | Attribute Use Validation Rules |
| XML Schema 1.1 Part 1 | `sec-cvc-complex-type` | Element Locally Valid (Complex Type) |
| XML Schema 1.1 Part 1 | `sec-cvc-elt` | Element Locally Valid (Element) |
| XML Schema 1.1 Part 1 | `sec-cvc-id` | Validation Root Valid (ID/IDREF) |
| XML Schema 1.1 Part 1 | `sec-cvc-identity-constraint` | Identity-constraint Definition Validation Rules |
| XML Schema 1.1 Part 1 | `sec-cvc-resolve-instance` | QName resolution (Instance) |
| XML Schema 1.1 Part 1 | `sec-cvc-simple-type` | Simple Type Definition Validation Rules |
| XML Schema 1.1 Part 1 | `sec-cvc-ta` | Type Alternative Validation Rules |
| XML Schema 1.1 Part 1 | `sec-cvc-type` | Element Locally Valid (Type) |
| XML Schema 1.1 Part 1 | `sec-cvc-w` | Wildcard Validation Rules |
| XML Schema 1.1 Part 1 | `sec-cvc-wildcard-namespace` | Wildcard allows Namespace Name |
| XML Schema 1.1 Part 1 | `sec-cvc-xpath` | XPath Evaluation |
| XML Schema 1.1 Part 1 | `sec-e-props-correct` | Element Declaration Properties Correct |
| XML Schema 1.1 Part 1 | `sec-mg-props-correct` | Model Group Correct |
| XML Schema 1.1 Part 1 | `sec-sic-attrDefault` | Attribute Default Value |
| XML Schema 1.1 Part 1 | `sec-sic-attrType` | Attribute Validated by Type |
| XML Schema 1.1 Part 1 | `sec-sic-id` | ID/IDREF Table |
| XML Schema 1.1 Part 1 | `sec-src-resolve` | QName resolution (Schema Document) |
| XML Schema 1.1 Part 1 | `sec-st-props-correct` | Simple Type Definition Properties Correct |
| XML Schema 1.1 Part 1 | `sec-type-override` | Type Override and Valid Substitutability |
| XML Schema 1.1 Part 1 | `sec-wsnormalization` | White Space Normalization during Validation |
| XML Schema 1.1 Part 1 | `xsd-error` | xs:error |
| XML Schema 1.1 Part 2 | `NOTATION` | NOTATION |
| XML Schema 1.1 Part 2 | `QName` | QName |
| XML Schema 1.1 Part 2 | `assertions-validation-rules` | Assertions Validation Rules |
| XML Schema 1.1 Part 2 | `base64Binary` | base64Binary |
| XML Schema 1.1 Part 2 | `boolean-lexical-mapping` | Lexical Mapping |
| XML Schema 1.1 Part 2 | `built-in-datatypes` | Built-in Datatypes and Their Definitions |
| XML Schema 1.1 Part 2 | `cces-blockesc` | Block escapes |
| XML Schema 1.1 Part 2 | `cces-catesc` | Category escapes |
| XML Schema 1.1 Part 2 | `date` | date |
| XML Schema 1.1 Part 2 | `date-lexical-mapping` | Lexical Mapping |
| XML Schema 1.1 Part 2 | `dateTime` | dateTime |
| XML Schema 1.1 Part 2 | `dateTimeStamp` | dateTimeStamp |
| XML Schema 1.1 Part 2 | `dayTimeDuration` | dayTimeDuration |
| XML Schema 1.1 Part 2 | `decimal` | decimal |
| XML Schema 1.1 Part 2 | `defn-coss` | Constraints on Simple Type Definition Schema Components |
| XML Schema 1.1 Part 2 | `double` | double |
| XML Schema 1.1 Part 2 | `duration` | duration |
| XML Schema 1.1 Part 2 | `equality` | Equality |
| XML Schema 1.1 Part 2 | `float` | float |
| XML Schema 1.1 Part 2 | `gDay` | gDay |
| XML Schema 1.1 Part 2 | `gDay-lexical-mapping` | Lexical Mapping |
| XML Schema 1.1 Part 2 | `hexBinary` | hexBinary |
| XML Schema 1.1 Part 2 | `identity` | Identity |
| XML Schema 1.1 Part 2 | `integer-facets` | Facets |
| XML Schema 1.1 Part 2 | `integer-lexical-representation` | Lexical representation |
| XML Schema 1.1 Part 2 | `language` | language |
| XML Schema 1.1 Part 2 | `lexical-space` | The Lexical Space and Lexical Mapping |
| XML Schema 1.1 Part 2 | `list-datatypes` | List Datatypes |
| XML Schema 1.1 Part 2 | `normalizedString` | normalizedString |
| XML Schema 1.1 Part 2 | `order` | Order |
| XML Schema 1.1 Part 2 | `rf-enumeration` | enumeration |
| XML Schema 1.1 Part 2 | `rf-facets` | Constraining Facets |
| XML Schema 1.1 Part 2 | `rf-length` | length |
| XML Schema 1.1 Part 2 | `rf-lexicalMappings-datetime` | Lexical Mappings |
| XML Schema 1.1 Part 2 | `rf-maxInclusive` | maxInclusive |
| XML Schema 1.1 Part 2 | `rf-maxLength` | maxLength |
| XML Schema 1.1 Part 2 | `rf-minLength` | minLength |
| XML Schema 1.1 Part 2 | `rf-whiteSpace` | whiteSpace |
| XML Schema 1.1 Part 2 | `sec-lex-float` | Lexical Mapping |
| XML Schema 1.1 Part 2 | `sec-numericalValues` | Numerical Values |
| XML Schema 1.1 Part 2 | `sec-vs-boolean` | Value Space |
| XML Schema 1.1 Part 2 | `token` | token |
| XML Schema 1.1 Part 2 | `xr-assertions` | XML Representation of assertions Schema Components |
| XML Schema 1.1 Part 2 | `xr-defn` | XML Representation of Simple Type Definition Schema Components |
| XML Schema 1.1 Part 2 | `xr-pattern` | XML Representation of pattern Schema Components |
| XML Schema 1.1 Part 2 | `yearMonthDuration` | yearMonthDuration |
| xml-10 | `AVNormalize` | Attribute-Value Normalization |
| xml-10 | `Notations` | Notation Declarations |
| xml-10 | `as-PE` | Included as PE |
| xml-10 | `attdecls` | Attribute-List Declarations |
| xml-10 | `charencoding` | Character Encoding in Entities |
| xml-10 | `charsets` | Characters |
| xml-10 | `elemdecls` | Element Type Declarations |
| xml-10 | `entproc` | XML Processor Treatment of Entities and References |
| xml-10 | `include-if-valid` | Included If Validating |
| xml-10 | `included` | Included |
| xml-10 | `inliteral` | Included in Literal |
| xml-10 | `intern-replacement` | Construction of Entity Replacement Text |
| xml-10 | `proc-types` | Validating and Non-Validating Processors |
| xml-10 | `safe-behavior` | Using XML Processors |
| xml-10 | `sec-TextDecl` | The Text Declaration |
| xml-10 | `sec-attr-defaults` | Attribute Defaults |
| xml-10 | `sec-attribute-types` | Attribute Types |
| xml-10 | `sec-cdata-sect` | CDATA Sections |
| xml-10 | `sec-comments` | Comments |
| xml-10 | `sec-common-syn` | Common Syntactic Constructs |
| xml-10 | `sec-condition-sect` | Conditional Sections |
| xml-10 | `sec-conformance` | Conformance |
| xml-10 | `sec-documents` | Documents |
| xml-10 | `sec-element-content` | Element Content |
| xml-10 | `sec-entity-decl` | Entity Declarations |
| xml-10 | `sec-external-ent` | External Entities |
| xml-10 | `sec-intro` | Introduction |
| xml-10 | `sec-lang-tag` | Language Identification |
| xml-10 | `sec-line-ends` | End-of-Line Handling |
| xml-10 | `sec-logical-struct` | Logical Structures |
| xml-10 | `sec-mixed-content` | Mixed Content |
| xml-10 | `sec-notation` | Notation |
| xml-10 | `sec-physical-struct` | Physical Structures |
| xml-10 | `sec-pi` | Processing Instructions |
| xml-10 | `sec-references` | Character and Entity References |
| xml-10 | `sec-starttags` | Start-Tags, End-Tags, and Empty-Element Tags |
| xml-10 | `sec-well-formed` | Well-Formed XML Documents |
| xml-10 | `sec-white-space` | White Space Handling |
| xml-10 | `syntax` | Character Data and Markup |
| xml-10 | `wf-entities` | Well-Formed Parsed Entities |
| fn-30 | `basic-hofs` | Basic higher-order functions |
| fn-30 | `casting-from-strings` | Casting from xs:string and xs:untypedAtomic |
| fn-30 | `constructor-functions-for-xsd-list-types` | Constructor functions for XML Schema built-in list types |
| fn-30 | `func-filter` | fn:filter |
| fn-30 | `func-parse-xml-fragment` | fn:parse-xml-fragment |
| rfc-3986 | `section-2.1` | Percent-Encoding |
| rfc-3986 | `section-3` | Syntax Components |
| rfc-3986 | `section-3.1` | Scheme |
| rfc-3986 | `section-3.2` | Authority |
| rfc-3986 | `section-3.2.2` | Host |
| rfc-3986 | `section-3.3` | Path |
| rfc-3986 | `section-3.5` | Fragment |
| rfc-3986 | `section-4.2` | Relative Reference |
| rfc-3986 | `section-5.2` | Relative Resolution |
| rfc-3986 | `section-5.2.2` | Transform References |
| rfc-3986 | `section-5.2.3` | Merge Paths |
| rfc-3986 | `section-5.2.4` | Remove Dot Segments |
| rfc-3986 | `section-5.3` | Component Recomposition |
| rfc-3986 | `section-6.2.2` | Syntax-Based Normalization |
| xml-names | `Conformance` | Conformance of Documents |
| xml-names | `defaulting` | Namespace Defaulting |
| xml-names | `iri-use` | Use of URIs as Namespace Names |
| xml-names | `ns-decl` | Declaring Namespaces |
| xml-names | `ns-qualnames` | Qualified Names |
| xml-names | `ns-using` | Using Qualified Names |
| xml-names | `scoping` | Namespace Scoping |
| xml-names | `uniqAttrs` | Uniqueness of Attributes |
| xml-11 | `charsets` | Characters |
| xml-11 | `sec-line-ends` | End-of-Line Handling |
| xml-11 | `sec-normalization-checking` | Normalization Checking |
| xml-11 | `sec-version-info` | Version Information in Entities |
| xml-11 | `sec-well-formed` | Well-Formed XML Documents |
| xpath-20 | `axes` | Axes |
| xpath-20 | `combining_seq` | Combining Node Sequences |
| xpath-20 | `eval_context` | Dynamic Context |
| xpath-20 | `id-arithmetic` | Arithmetic Expressions |
| xpath-20 | `id-cast` | Cast |
| xpath-20 | `id-expressions-on-datatypes` | Expressions on SequenceTypes |
| xpath-20 | `id-for-expressions` | For Expressions |
| xpath-20 | `id-function-calls` | Function Calls |
| xpath-20 | `id-general-comparisons` | General Comparisons |
| xpath-20 | `id-predicates` | Predicates |
| xpath-20 | `id-quantified-expressions` | Quantified Expressions |
| xpath-20 | `id-sequence-expressions` | Sequence Expressions |
| xpath-20 | `id-steps` | Steps |
| xpath-20 | `id-value-comparisons` | Value Comparisons |
| xpath-20 | `node-tests` | Node Tests |
| xml-names-11 | `ns-using` | Using Qualified Names |
| xml-names-11 | `scoping` | Namespace Scoping |
| rfc-8089 | `appendix-D.2` | DOS- and Windows-Like Systems |
| rfc-8089 | `appendix-E.2` | DOS and Windows Drive Letters |
| rfc-8089 | `appendix-E.2.1` | Relative Resolution |
| rfc-8089 | `appendix-E.2.2` | Vertical Line Character |
| rfc-8089 | `appendix-E.3.2` | <file> URI with UNC Path |
| rfc-8089 | `section-2` | Syntax |
| rfc-8089 | `section-3` | Operations Involving <file> URIs |
| sparql-query | `FunctionMapping` | XPath Constructor Functions |
| sparql-query | `GraphPattern` | Graph Patterns |
| sparql-query | `OperatorMapping` | Operator Mapping |
| sparql-query | `PropertyPathPatterns` | Property Path Patterns |
| sparql-query | `QSynBlankNodes` | Syntax for Blank Nodes |
| sparql-query | `SparqlOps` | Function Definitions |
| sparql-query | `accessingRdfGraphs` | Accessing Graphs in the RDF Dataset |
| sparql-query | `aggregateAlgebra` | Aggregate Algebra |
| sparql-query | `aggregates` | Aggregates |
| sparql-query | `collections` | RDF Collections |
| sparql-query | `construct` | CONSTRUCT |
| sparql-query | `convertGraphPattern` | Converting Graph Patterns |
| sparql-query | `describe` | DESCRIBE (Informative) |
| sparql-query | `evaluation` | Filter Evaluation |
| sparql-query | `exampleDatasets` | Examples of RDF Datasets |
| sparql-query | `func-RDFterm-equal` | RDFterm-equal |
| sparql-query | `func-bnode` | BNODE |
| sparql-query | `func-ceil` | ceil |
| sparql-query | `func-coalesce` | COALESCE |
| sparql-query | `func-concat` | CONCAT |
| sparql-query | `func-datatype` | datatype |
| sparql-query | `func-floor` | floor |
| sparql-query | `func-if` | IF |
| sparql-query | `func-in` | IN |
| sparql-query | `func-iri` | IRI |
| sparql-query | `func-isBlank` | isBlank |
| sparql-query | `func-isIRI` | isIRI |
| sparql-query | `func-lang` | lang |
| sparql-query | `func-lcase` | LCASE |
| sparql-query | `func-logical-and` | logical-and |
| sparql-query | `func-logical-or` | logical-or |
| sparql-query | `func-not-in` | NOT IN |
| sparql-query | `func-now` | now |
| sparql-query | `func-numerics` | Functions on Numerics |
| sparql-query | `func-regex` | REGEX |
| sparql-query | `func-replace` | REPLACE |
| sparql-query | `func-str` | str |
| sparql-query | `func-strdt` | STRDT |
| sparql-query | `func-strings` | Functions on Strings |
| sparql-query | `func-strlang` | STRLANG |
| sparql-query | `func-strlen` | STRLEN |
| sparql-query | `func-ucase` | UCASE |
| sparql-query | `func-uuid` | UUID |
| sparql-query | `grammar` | SPARQL Grammar |
| sparql-query | `inline-data-syntax` | VALUES syntax |
| sparql-query | `invocation` | Invocation |
| sparql-query | `modOrderBy` | ORDER BY |
| sparql-query | `operatorExtensibility` | Operator Extensibility |
| sparql-query | `queryDataset` | Querying the Dataset |
| sparql-query | `rdfDataset` | RDF Dataset |
| sparql-query | `solutionModifiers` | Solution Sequences and Modifiers |
| sparql-query | `sparqlAddFilters` | Filters of Group |
| sparql-query | `sparqlAlgebra` | SPARQL Algebra |
| sparql-query | `sparqlAlgebraEval` | Evaluation Semantics |
| sparql-query | `sparqlBGPExtend` | Extending SPARQL Basic Graph Matching |
| sparql-query | `sparqlCollectFilters` | Collect FILTER Elements |
| sparql-query | `sparqlDefinition` | Definition of SPARQL |
| sparql-query | `sparqlGrammar` | Grammar |
| sparql-query | `sparqlGroupAggregate` | Grouping and Aggregation |
| sparql-query | `sparqlPropertyPaths` | Property Path Patterns |
| sparql-query | `sparqlQuery` | Translation to the SPARQL Algebra |
| sparql-query | `sparqlTranslateBasicGraphPatterns` | Translate Basic Graph Patterns |
| sparql-query | `sparqlTranslateGraphPatterns` | Translate Graph Patterns |
| sparql-query | `sparqlTranslatePathExpressions` | Translate Property Path Expressions |
| sparql-query | `specifyingDataset` | Specifying RDF Datasets |
| sparql-query | `subqueries` | Subqueries |
| sparql-query | `termConstraint` | RDF Term Constraints (Informative) |
| xslt-streaming-40 | `classifying-built-in-functions` | Classifying Calls to Built-In Functions |
| xslt-streaming-40 | `streamability-fn-current-merge-key-array` | Streamability of the current-merge-key-array Function |
| xslt-streaming-40 | `streamability-fn-distinct-ordered-nodes` | Streamability of the distinct-ordered-nodes Function |
| xslt-streaming-40 | `streamability-fn-foot` | Streamability of the foot Function |
| xslt-streaming-40 | `streamability-fn-last` | Streamability of the last Function |
| xslt-streaming-40 | `streamability-fn-trunk` | Streamability of the trunk Function |
| xslt-streaming-40 | `streamability-of-accumulators` | Streamable Accumulators |
| xslt-streaming-40 | `streamability-xsl-map` | Streamability of xsl:map |
| expath-binary-10 | `errors` | Summary of error conditions |
| expath-binary-40 | `error-summary` | Error summary |
| expath-file-10 | `errors` | Summary of Error Conditions |
| expath-file-40 | `error-summary` | Error summary |
| xslt-20 | `add-func` | Additional Functions |
| xslt-20 | `analyze-string` | The xsl:analyze-string instruction |
| xslt-20 | `apply-imports` | Overriding Template Rules |
| xslt-20 | `backwards` | Backwards-Compatible Processing |
| xslt-20 | `built-in-rule` | Built-in Template Rules |
| xslt-20 | `constructing-complex-content` | Constructing Complex Content |
| xslt-20 | `constructs` | Features of the XSLT Language |
| xslt-20 | `creating-namespace-nodes` | Creating Namespace Nodes |
| xslt-20 | `creating-result-trees` | Creating Final Result Trees |
| xslt-20 | `current-group` | The Current Group |
| xslt-20 | `d-o-e-in-data-model` | Disable Output Escaping |
| xslt-20 | `errors` | Error Handling |
| xslt-20 | `grouping` | Grouping |
| xslt-20 | `keys` | The key Function |
| xslt-20 | `literal-result-element` | Literal Result Elements |
| xslt-20 | `local-variables` | Local Variables and Parameters |
| xslt-20 | `message` | Messages |
| xslt-20 | `modes` | Modes |
| xslt-20 | `regular-expressions` | Regular Expressions |
| xslt-20 | `rules` | Template Rules |
| xslt-20 | `serialization` | Serialization |
| xslt-20 | `stylesheet-stripping` | Stripping Whitespace from the Stylesheet |
| xslt-20 | `tunnel-params` | Tunnel Parameters |
| xslt-20 | `with-param` | Passing Parameters to Templates |
| xslt-20 | `xsl-element` | Creating Element Nodes Using xsl:element |
| fn-20 | `func-string` | fn:string |
| ntriples | `n-triples-grammar` | Grammar |
| ntriples | `sec-iri` | IRIs |
| ntriples | `sec-n-triples-language` | N-Triples Language |
| owl2-profiles | `Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules` | Reasoning in OWL 2 RL and RDF Graphs using Rules |
| rdf-semantics | `patterns-of-rdf-entailment-informative` | Patterns of RDF entailment (Informative) |
| rdf-semantics | `patterns-of-rdfs-entailment-informative` | Patterns of RDFS entailment (Informative) |
| sparql-entailment | `RDFEntRegime` | RDF Entailment Regime |
| rdf-xml | `emptyPropertyElt` | Production emptyPropertyElt |
| rdf-xml | `literalPropertyElt` | Production literalPropertyElt |
| rdf-xml | `nodeElement` | Production nodeElement |
| rdf-xml | `nodeElementList` | Production nodeElementList |
| rdf-xml | `parseTypeLiteralPropertyElt` | Production parseTypeLiteralPropertyElt |
| rdf-xml | `parseTypeResourcePropertyElt` | Production parseTypeResourcePropertyElt |
| rdf-xml | `propertyAttr` | Production propertyAttr |
| rdf-xml | `propertyEltList` | Production propertyEltList |
| rdf-xml | `section-Namespace` | The RDF Namespace and Vocabulary |
| rdf-xml | `section-baseURIs` | Resolving IRIs |
| rdf-xml | `section-constraints` | Constraints |
| rdf-xml | `section-end-element-node` | End Element Event |
| turtle | `abbrev` | Numbers |
| turtle | `sec-escapes` | Escape Sequences |
| turtle | `sec-grammar` | Turtle Grammar |
| turtle | `sec-grammar-grammar` | Grammar |
| turtle | `sec-iri` | IRIs |
| turtle | `sec-parsing-example` | Parsing Example |
| turtle | `sec-parsing-terms` | RDF Term Constructors |
| rdf12-turtle | `reifying-triples` | Reifying Triples |
| rdf12-turtle | `sec-version` | Version Announcement |
| rdf12-turtle | `triple-terms` | Triple Terms |
| relaxng | `IDA0KZR` | combine attribute |
| relaxng | `IDA0ZYR` | type attribute of value element |
| relaxng | `IDA1UZR` | empty element |
| relaxng | `IDA3LBS` | attribute pattern |
| relaxng | `IDA4CZR` | QNames |
| relaxng | `IDADYYR` | Whitespace |
| relaxng | `IDAEAZR` | name attribute of element and attribute elements |
| relaxng | `IDAEBZR` | ns attribute |
| relaxng | `IDAG3YR` | include element |
| relaxng | `IDAJ2YR` | externalRef element |
| relaxng | `IDAME0R` | Patterns |
| relaxng | `IDAODZR` | div element |
| relaxng | `IDAPMBS` | oneOrMore pattern |
| relaxng | `IDARXYR` | Annotations |
| relaxng | `IDASNZR` | grammar element |
| relaxng | `IDAXYYR` | datatypeLibrary attribute |
| relaxng | `attribute-restrictions` | Restrictions on attributes |
| relaxng | `constraints` | Constraints |
| relaxng | `context-data-except` | except in data pattern |
| relaxng | `context-start` | start element |
| relaxng | `contextual-restriction` | Contextual restrictions |
| relaxng | `data-pattern` | data and value pattern |
| relaxng | `define-ref` | define and ref elements |
| relaxng | `full-syntax` | Full syntax |
| relaxng | `href` | href attribute |
| relaxng | `interleave-restrictions` | Restrictions on interleave |
| relaxng | `list-restrictions` | list pattern |
| relaxng | `notAllowed` | notAllowed element |
| relaxng | `number-child-elements` | Number of child elements |
| relaxng | `restriction` | Restrictions |
| relaxng | `simplification` | Simplification |
| relaxng-compact | `annotations` | Annotations |
| relaxng-compact | `d0e171` | Lexical structure |
| relaxng-compact | `d0e205` | Declarations |
| relaxng-compact | `d0e331` | Initial annotations |
| relaxng-compact | `d0e339` | Documentation shorthand |
| relaxng-compact | `d0e385` | Grammar annotations |
| relaxng-compact | `syntax` | Syntax |
| relaxng-xsd | `IDAMDYR` | Parameters |
| sparql-update | `add` | ADD |
| sparql-update | `copy` | COPY |
| sparql-update | `deleteData` | DELETE DATA |
| sparql-update | `deleteInsert` | DELETE/INSERT |
| sparql-update | `deleteWhere` | DELETE WHERE |
| sparql-update | `graphManagement` | Graph Management |
| sparql-update | `graphUpdate` | Graph Update |
| sparql-update | `load` | LOAD |
| sparql-update | `move` | MOVE |
| sparql12-query | `sparqlGrammar` | Grammar |
| sparql12-query | `syntaxVersionAnnouncement` | Version Announcement |
| rdf-concepts | `section-Graph-Literal` | Literals |
| sparql-results-xml | `definition` | Definition |
| sparql-results-json | `json-result-object` | JSON Results Object |
| sparql-results-json | `select-bindings` | "bindings" |
| xpointer-framework | `language` | Language and Processing |
| xpointer-framework | `nsContext` | Namespace Binding Context |
| xpointer-framework | `scheme` | Scheme-Based Pointer |
| xpointer-framework | `shorthand` | Shorthand Pointer |
| unicode-18-ch03 | `G31703` | UTF-8 |
| unicode-18-ch03 | `G66453` | U+FFFD Substitution of Maximal Subparts |
| xinclude-10 | `base` | Base URI Fixup |
| xinclude-10 | `creating-result` | Creating the Result Infoset |
| xinclude-10 | `docii` | Document Information Items |
| xinclude-10 | `fallback` | Fallback Behavior |
| xinclude-10 | `include-location` | The Include Location |
| xinclude-10 | `include_element` | xi:include Element |
| xinclude-10 | `language` | Language Fixup |
| xinclude-10 | `loops` | Inclusion Loops |
| xinclude-10 | `multiple-nodes` | Multiple Nodes |
| xinclude-10 | `text-included-items` | Included Items when parse="text" |
| xinclude-10 | `xml-included-items` | Included Items when parse="xml" |
| xlink-11 | `actuate-att` | actuate Attribute |
| xlink-11 | `app-reqs-full` | Full Conformance |
| xlink-11 | `app-reqs-simple` | Simple Conformance |
| xlink-11 | `defaulting` | Attribute Value Defaulting |
| xlink-11 | `elementtyperel` | XLink Element Type Relationships |
| xlink-11 | `link-behaviors` | Behavior Attributes (show and actuate) |
| xlink-11 | `link-locators` | Locator Attribute (href) |
| xlink-11 | `link-semantics` | Semantic Attributes (role, arcrole, and title) |
| xlink-11 | `link-types` | XLink Element Type Attribute (type) |
| xlink-11 | `linksandresources` | Links and Resources |
| xlink-11 | `markup-reqs` | Markup Conformance |
| xlink-11 | `reltophysloc` | Resources in Relation to the Physical Location of a Linking Element |
| xlink-11 | `remote-resource` | Remote Resources for an Extended Link (locator-Type Element) |
| xlink-11 | `show-att` | show Attribute |
| xlink-11 | `simple-links` | Simple Links (simple-Type Element) |
| xlink-11 | `title-element` | Titles for Extended Links, Locators, and Arcs (title-Type Element) |
| xlink-11 | `traversal-atts` | Traversal Attributes (label, from, and to) |
| xlink-11 | `xlg` | Locating Linkbases (Special Arc Role) |
| xlink-11 | `xlink-arcs` | Traversal Rules for an Extended Link (arc-Type Element) |

## W3C test cases this engine fails on purpose

Where a W3C test case expects an answer the specification's text does not give,
this engine gives the text's answer and the case is counted as failed. Each such
case is listed here with the code it expects, the code this engine raises, the
passage that decides it, and why.

### evaluate-042

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/insn/evaluate`) |
| expects | XPST0008 |
| this engine raises | XTDE3160 |
| decided | 2026-12-10 |

> [ERR XTDE3160] It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification).
>
> — [XSLT 3.0, 10.4 Dynamic XPath Evaluation](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#dynamic-xpath)

> [ERR XTDE3160] It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification).
>
> — [XSLT 4.0, Dynamic XPath Evaluation](https://qt4cg.org/specifications/xslt-40/Overview.html#dynamic-xpath)

**Why.** The string that xsl:evaluate evaluates, `$p1 + $p2`, refers to a variable `$p2` that nothing supplies, which is a static error in the target expression, and the specification says such an error is raised as XTDE3160.

**The case.** The suite contradicts itself: evaluate-012 and evaluate-013 were changed in 2017 to expect XTDE3160 for the same kind of error.

### error-0600a

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/misc/error`) |
| expects | XTTE0600 |
| this engine raises | XTTE0590 |
| decided | 2026-12-10 |

> If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value as described in 9.2.2 Default Values of Parameters.
>
> — [XSLT 3.0, 9.2.1 The Required Type of a Parameter](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#parameter-type)

> [ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter to its required type fails.
>
> — [XSLT 3.0, 9.2.1 The Required Type of a Parameter](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#parameter-type)

> [ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter, or of the context item, does not match the required type, after applying any permitted conversions.
>
> — [XSLT 4.0, The Required Type of a Parameter](https://qt4cg.org/specifications/xslt-40/Overview.html#parameter-type)

**Why.** The test expects XTTE0600, an XSLT 2.0 code that XSLT 3.0 removed; in XSLT 3.0 a parameter's default value is used as its supplied value, so a default that does not convert to the parameter's type is XTTE0590.

**The case.** The test is marked XSLT20+ and its stylesheet declares version 2.0; XTTE0600 is defined in neither XSLT 3.0 nor the XSLT 4.0 draft.

### function-40-903

| | |
|---|---|
| suites | xslt40-test (`tests/decl/function`) |
| expects | XTTE0600 |
| this engine raises | XTTE0590 |
| decided | 2026-12-10 |

> If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value as described in 9.2.2 Default Values of Parameters.
>
> — [XSLT 4.0, The Required Type of a Parameter](https://qt4cg.org/specifications/xslt-40/Overview.html#parameter-type)

> [ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter, or of the context item, does not match the required type, after applying any permitted conversions.
>
> — [XSLT 4.0, The Required Type of a Parameter](https://qt4cg.org/specifications/xslt-40/Overview.html#parameter-type)

> The optional required attribute of xsl:param may be used to indicate whether a stylesheet parameter, template parameter, or function parameter is mandatory or optional.
>
> — [XSLT 4.0, Default Values of Parameters](https://qt4cg.org/specifications/xslt-40/Overview.html#default-values-of-parameters)

**Why.** The test expects XTTE0600, an XSLT 2.0 code the XSLT 4.0 draft does not define; an optional function parameter's default value is used as its supplied value, so a default that does not convert to the parameter's type is XTTE0590.

**The case.** The test was written in 2022 for XSLT 4.0's optional function parameters and expects the XSLT 2.0 code.

### override-f-020

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/decl/override`) |
| expects | XTSE0770 or XTSE3050 |
| this engine raises | XTSE3055 |
| decided | 2026-12-10 |

> [ERR XTSE3055] It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence, including any other overriding declaration in the package manifest of the using package.
>
> — [XSLT 3.0, 3.5.3.3 Overriding Components from a Used Package](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#package-overriding-components)

> [ERR XTSE3055] It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence, including any other overriding declaration in the package manifest of the using package.
>
> — [XSLT 4.0, Overriding Components from a Used Package](https://qt4cg.org/specifications/xslt-40/Overview.html#package-overriding-components)

**Why.** The stylesheet declares a function `p:f` inside xsl:override and another `p:f` of the same arity at its top level, which is exactly the condition the specification names XTSE3055; the test accepts only XTSE0770 or XTSE3050.

**The case.** XTSE3050 needs two components accepted from used packages, and nothing is accepted twice here; XTSE0770 holds only if an overriding declaration shares the package's import precedence, which the specification does not say.

### error-0720a

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/misc/error`) |
| expects | XTSE0720 |
| this engine raises | XTDE0640 |
| decided | 2026-12-11 |

> However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.
>
> — [XSLT 3.0, 9.11 Circular Definitions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#circularity)

> In previous versions of this specification, self-reference among attribute sets was defined as a static error. In XSLT 3.0 it is not always detectable statically, because attribute sets can bind to each other across package boundaries.
>
> — [XSLT 3.0, 9.11 Circular Definitions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#circularity)

> [ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error. However, as with all other dynamic errors, an implementation will signal the error only if it actually executes the instructions and expressions that participate in the circularity.
>
> — [XSLT 3.0, 9.11 Circular Definitions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#circularity)

> However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.
>
> — [XSLT 4.0, Circular Definitions](https://qt4cg.org/specifications/xslt-40/Overview.html#circularity)

**Why.** The attribute set `aset1` names itself in its own use-attribute-sets, and xsl:copy uses it; XSLT 3.0 made such a self-reference an error when the set is evaluated, XTDE0640, in place of XSLT 2.0's compile-time XTSE0720, so the engine raises XTDE0640 as the transformation runs.

**The case.** The test is marked XSLT20+ and its stylesheet declares version 2.0; XTSE0720 is defined in neither XSLT 3.0 nor the XSLT 4.0 draft.

### error-0720b

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/misc/error`) |
| expects | XTSE0720 |
| this engine raises | XTDE0640 |
| decided | 2026-12-11 |

> However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.
>
> — [XSLT 3.0, 9.11 Circular Definitions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#circularity)

> [ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error.
>
> — [XSLT 4.0, Circular Definitions](https://qt4cg.org/specifications/xslt-40/Overview.html#circularity)

**Why.** The attribute sets `aset1` and `aset2` name each other, and xsl:copy uses `aset1`; as for error-0720a, XSLT 3.0 makes this an error when the set is evaluated, XTDE0640, not XSLT 2.0's compile-time XTSE0720.

**The case.** As error-0720a: marked XSLT20+, a version 2.0 stylesheet, expecting a code XSLT 3.0 and the XSLT 4.0 draft do not define.

### error-0720c

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/misc/error`) |
| expects | XTSE0720 |
| this engine raises | XTDE0640 |
| decided | 2026-12-11 |

> However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.
>
> — [XSLT 3.0, 9.11 Circular Definitions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#circularity)

> [ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error.
>
> — [XSLT 4.0, Circular Definitions](https://qt4cg.org/specifications/xslt-40/Overview.html#circularity)

**Why.** The attribute set `a` names itself, and xsl:element uses it; as for error-0720a, XSLT 3.0 makes this an error when the set is evaluated, XTDE0640, not XSLT 2.0's compile-time XTSE0720.

**The case.** As error-0720a: marked XSLT20+, a version 2.0 stylesheet, expecting a code XSLT 3.0 and the XSLT 4.0 draft do not define.

### error-0720d

| | |
|---|---|
| suites | xslt30-test, xslt40-test (`tests/misc/error`) |
| expects | XTSE0720 |
| this engine raises | XTDE0640 |
| decided | 2026-12-11 |

> However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.
>
> — [XSLT 3.0, 9.11 Circular Definitions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#circularity)

> [ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error.
>
> — [XSLT 4.0, Circular Definitions](https://qt4cg.org/specifications/xslt-40/Overview.html#circularity)

**Why.** The attribute sets `a`, `b` and `c` name each other in a cycle of three, and xsl:element uses `a`; as for error-0720a, XSLT 3.0 makes this an error when the set is evaluated, XTDE0640, not XSLT 2.0's compile-time XTSE0720.

**The case.** As error-0720a: marked XSLT20+, a version 2.0 stylesheet, expecting a code XSLT 3.0 and the XSLT 4.0 draft do not define.

### sx-gc-eq-016

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-GeneralComp-eq`) |
| expects | true |
| this engine raises | false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

> In this specification, no differences are defined for XSLT 3.0 behavior. An XSLT 4.0 processor will therefore produce the same results whether the effective version of an element is set to 3.0 or 4.0.
>
> — [XSLT 4.0, XSLT 3.0 Compatibility Mode](https://qt4cg.org/specifications/xslt-40/Overview.html#backwards-3.0)

**Why.** The stylesheet compares a computed xs:double, `(@value*2)`, with the decimal 8.64; XPath 4.0 compares mixed numeric types as xs:decimal, and the double nearest 8.64 is not 8.64, so the comparison is false.

**The case.** The case keeps XPath 3.1's comparison as xs:double; an XSLT 4.0 processor reads its version 3.0 stylesheet by 4.0's rules.

### sx-gc-eq-020

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-GeneralComp-eq`) |
| expects | true |
| this engine raises | false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

**Why.** As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal.

**The case.** As sx-gc-eq-016.

### sx-gc-eq-021

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-GeneralComp-eq`) |
| expects | true |
| this engine raises | false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

**Why.** As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal.

**The case.** As sx-gc-eq-016.

### sx-gc-eq-116

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-GeneralComp-eq`) |
| expects | true |
| this engine raises | false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

**Why.** As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal.

**The case.** As sx-gc-eq-016.

### sx-gc-eq-120

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-GeneralComp-eq`) |
| expects | true |
| this engine raises | false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

**Why.** As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal.

**The case.** As sx-gc-eq-016.

### sx-gc-eq-121

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-GeneralComp-eq`) |
| expects | true |
| this engine raises | false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

**Why.** As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal.

**The case.** As sx-gc-eq-016.

### sx-if-213

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-IfExpr`) |
| expects | the branch taken when true |
| this engine raises | the branch taken when false |
| decided | 2026-12-11 |

> Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.
>
> — [Functions and Operators 4.0, Comparing numeric values](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#comp.numeric)

**Why.** The condition `(PRICE ! (.+1)) = 5.95` compares a computed xs:double with a decimal literal, which XPath 4.0 compares as xs:decimal; as for sx-gc-eq-016, it is false.

**The case.** As sx-gc-eq-016.

### error-XPTY0019a

| | |
|---|---|
| suites | xslt40-test (`tests/misc/error`) |
| expects | XPTY0019 or XPTY0020 |
| this engine raises | XPTY0004 |
| decided | 2026-12-11 |

> Error code XPTY0019 is replaced by XPTY0004.
>
> — [XPath 4.0, Path Operator (/)](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-path-operator)

**Why.** `$i/@val` applies a path to an item that is not a node, which XPath 4.0 makes XPTY0004.

**The case.** The case keeps the XPath 3.1 codes; an XSLT 4.0 processor reads its version 2.0 stylesheet by 4.0's rules.

### error-XPTY0020a

| | |
|---|---|
| suites | xslt40-test (`tests/misc/error`) |
| expects | XPTY0020 |
| this engine raises | XPTY0004 |
| decided | 2026-12-11 |

> Error code XPTY0020 is replaced by XPTY0004.
>
> — [XPath 4.0, Axis Steps](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-axis-steps)

**Why.** An axis step is applied when the context item is not a node, which XPath 4.0 makes XPTY0004.

**The case.** As error-XPTY0019a.

### error-XPTY0020b

| | |
|---|---|
| suites | xslt40-test (`tests/misc/error`) |
| expects | XPTY0020 |
| this engine raises | XPTY0004 |
| decided | 2026-12-11 |

> Error code XPTY0020 is replaced by XPTY0004.
>
> — [XPath 4.0, Axis Steps](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-axis-steps)

**Why.** As error-XPTY0020a: an axis step on an item that is not a node is XPTY0004 in XPath 4.0.

**The case.** As error-XPTY0019a.

### context-item-911

| | |
|---|---|
| suites | xslt40-test (`tests/decl/context-item`) |
| expects | XPTY0019 |
| this engine raises | XPTY0004 |
| decided | 2026-12-11 |

> Error code XPTY0019 is replaced by XPTY0004.
>
> — [XPath 4.0, Path Operator (/)](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-path-operator)

**Why.** A path is applied to an item that is not a node, which XPath 4.0 makes XPTY0004.

**The case.** As error-XPTY0019a.

### analyze-string-085

| | |
|---|---|
| suites | xslt40-test (`tests/insn/analyze-string`) |
| expects | XPTY0020 |
| this engine raises | XPTY0004 |
| decided | 2026-12-11 |

> Error code XPTY0020 is replaced by XPTY0004.
>
> — [XPath 4.0, Axis Steps](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-axis-steps)

**Why.** Inside xsl:matching-substring the context item is a string, and an axis step on it is XPTY0004 in XPath 4.0.

**The case.** As error-XPTY0019a.

### base-uri-051a

| | |
|---|---|
| suites | xslt40-test (`tests/fn/base-uri`) |
| expects | the entity's content |
| this engine raises | FODC0016 |
| decided | 2026-12-11 |

> Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, or documents referenced using xsi:schemaLocation or XInclude elements). Type: xs:boolean Default: fn:false()
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

> A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true.
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

**Why.** fn:doc reads a document with an external entity without setting trust-external, whose default is false, so the entity is not fetched and the error is FODC0016.

**The case.** The case does not set trust-external; an XSLT 4.0 processor reads its version 3.0 stylesheet by 4.0's rules.

### base-uri-051b

| | |
|---|---|
| suites | xslt40-test (`tests/fn/base-uri`) |
| expects | the entity's content |
| this engine raises | FODC0016 |
| decided | 2026-12-11 |

> A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true.
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

**Why.** As base-uri-051a, through fn:document, which takes fn:doc's options.

**The case.** As base-uri-051a.

### catalog-004

| | |
|---|---|
| suites | xslt40-test (`tests/misc/catalog`) |
| expects | the stylesheets read |
| this engine raises | FODC0016 |
| decided | 2026-12-11 |

> A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true.
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

**Why.** As base-uri-051a: a stylesheet read with document() uses an external entity, and trust-external is not set.

**The case.** As base-uri-051a.

### catalog-012

| | |
|---|---|
| suites | xslt40-test (`tests/misc/catalog`) |
| expects | the stylesheets read |
| this engine raises | FODC0016 |
| decided | 2026-12-11 |

> A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true.
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

**Why.** As base-uri-051a: a stylesheet read with document() uses an external entity, and trust-external is not set.

**The case.** As base-uri-051a.

### docbook-001

| | |
|---|---|
| suites | xslt40-test (`tests/misc/docbook`) |
| expects | the transformed article |
| this engine raises | FODC0016 |
| decided | 2026-12-11 |

> Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, or documents referenced using xsi:schemaLocation or XInclude elements). Type: xs:boolean Default: fn:false()
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

**Why.** As base-uri-051a: the DocBook stylesheets read a document with an external DTD, and trust-external is not set.

**The case.** As base-uri-051a.

### docbook-002

| | |
|---|---|
| suites | xslt40-test (`tests/misc/docbook`) |
| expects | the transformed article |
| this engine raises | FODC0016 |
| decided | 2026-12-11 |

> Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, or documents referenced using xsi:schemaLocation or XInclude elements). Type: xs:boolean Default: fn:false()
>
> — [Functions and Operators 4.0, fn:doc](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#func-doc)

**Why.** As docbook-001.

**The case.** As base-uri-051a.

### evaluate-015

| | |
|---|---|
| suites | xslt40-test (`tests/insn/evaluate`) |
| expects | the evaluated result |
| this engine raises | XTDE3175 |
| decided | 2026-12-11 |

> The trusted attribute of xsl:evaluate is new in XSLT 4.0, and its default value is no. The target expression therefore has no access to external resources unless the stylesheet specifies trusted="yes".
>
> — [XSLT 4.0, Incompatibilities with XSLT 3.0](https://qt4cg.org/specifications/xslt-40/Overview.html#incompatibilities)

**Why.** The xsl:evaluate has no trusted attribute, whose default is no, so the function its expression calls, which itself uses xsl:evaluate, is sandboxed and refused.

**The case.** The case relies on XSLT 3.0's unrestricted xsl:evaluate.

### si-fork-814

| | |
|---|---|
| suites | xslt40-test (`tests/strm/si-fork`) |
| expects | XTDE3365 |
| this engine raises | XQDY0137 |
| decided | 2026-12-11 |

> If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137].
>
> — [XPath 4.0, Map Constructors](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-map-constructors)

**Why.** A map constructor has two equal keys, which XPath 4.0 makes XQDY0137; the XSLT 4.0 draft gives the map constructor no rule of its own.

**The case.** The case keeps XSLT 3.0's XTDE3365.

### sx-MapExpr-007

| | |
|---|---|
| suites | xslt40-test (`tests/strm/sx-MapExpr`) |
| expects | XTDE3365 |
| this engine raises | XQDY0137 |
| decided | 2026-12-11 |

> If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137].
>
> — [XPath 4.0, Map Constructors](https://qt4cg.org/specifications/xquery-40/xpath-40.html#id-map-constructors)

**Why.** As si-fork-814.

**The case.** As si-fork-814.

### character-map-026

| | |
|---|---|
| suites | xslt40-test (`tests/decl/character-map`) |
| expects | map{…} |
| this engine raises | {…} |
| decided | 2026-12-11 |

> A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword, that is in the format {key:value, key:value, ...}.
>
> — [Serialization 4.0, Adaptive Output Method](https://qt4cg.org/specifications/xslt-xquery-serialization-40/Overview.html#adaptive-output)

**Why.** A map serialized by the adaptive method is written without the `map` keyword in Serialization 4.0.

**The case.** The case keeps Serialization 3.1's `map{…}`.

### result-document-0304

| | |
|---|---|
| suites | xslt40-test (`tests/insn/result-document`) |
| expects | map{…} |
| this engine raises | {…} |
| decided | 2026-12-11 |

> A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword, that is in the format {key:value, key:value, ...}.
>
> — [Serialization 4.0, Adaptive Output Method](https://qt4cg.org/specifications/xslt-xquery-serialization-40/Overview.html#adaptive-output)

**Why.** As character-map-026.

**The case.** As character-map-026.

### format-date-en-029

| | |
|---|---|
| suites | xslt40-test (`tests/fn/format-date-en`) |
| expects | a year read without year zero |
| this engine raises | a year read with year zero |
| decided | 2026-12-11 |

> In the 4.0 version of this specification, the value space includes values with year zero, and casting from xs:string accepts year zero in the lexical representation.
>
> — [Functions and Operators 4.0, Limits and precision](https://qt4cg.org/specifications/xpath-functions-40/Overview.html#date-time-duration-conformance)

**Why.** The year -0055 is 56 BC once the value space has a year zero, and is formatted so.

**The case.** The case keeps XSD 1.0's reading, which has no year zero.

### variable-0120

| | |
|---|---|
| suites | xslt40-test (`tests/decl/variable`) |
| expects | XPST0008 |
| this engine raises | XTDE0640 |
| decided | 2026-12-11 |

> In XSLT 4.0, a global variable is in scope within its own definition.
>
> — [XSLT 4.0, Global Variables and Parameters](https://qt4cg.org/specifications/xslt-40/Overview.html#global-variables)

**Why.** A global variable refers to its own name in its select; in XSLT 4.0 that is a reference to itself, a circularity.

**The case.** The case keeps XSLT 3.0's rule, under which the variable is not in scope there.

### function-1018

| | |
|---|---|
| suites | xslt40-test (`tests/decl/function`) |
| expects | XTSE0090 or an empty result |
| this engine raises | XPTY0004 |
| decided | 2026-12-11 |

> An as attribute is available on the xsl:sequence instruction.
>
> — [XSLT 4.0, The xsl:sequence Instruction](https://qt4cg.org/specifications/xslt-40/Overview.html#constructing-sequences)

**Why.** `xsl:sequence as="xs:integer"` is allowed in XSLT 4.0, and the string `banana` does not match it.

**The case.** The case's own description says the attribute is no longer allowed, which was XSLT 3.0's rule.

### match-286

| | |
|---|---|
| suites | xslt40-test (`tests/attr/match`) |
| expects | every line refused |
| this engine raises | six lines compiled |
| decided | 2026-12-11 |

> If two functions are called, for example doc('a.xml')/id('abc'), it is no longer necessary to put the second call in parentheses.
>
> — [XSLT 4.0, XNode Patterns](https://qt4cg.org/specifications/xslt-40/Overview.html#node-patterns)

**Why.** Six of the lines the case lists as invalid are XSLT 4.0 patterns: a function argument may be any constant, so `key('k', -1)`, `key('k', true())` and `doc(true())` are allowed; a second function call needs no parentheses, so `$v/id('aa')` and `doc('a.xml')/id('x')` are allowed; and `{}` is an empty map pattern.

**The case.** The case's list of invalid patterns keeps XSLT 3.0's pattern grammar.

---

This page is written by `tools/conformance-catalogue-doc.lisp` (`write-page`)
from the catalogue and `tools/spec-test-edges.lisp`'s edges. Change the
catalogue's candidates files or the generators, then write the page again.
