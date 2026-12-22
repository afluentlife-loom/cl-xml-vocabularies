<!-- made: generated -->
# Where the specifications leave a choice, and how we read them

The specifications this engine implements sometimes leave a question open:
two passages that pull different ways, a result left undefined, a behaviour
called implementation-defined, or a test suite that asks for something the
text does not say. This page lists the ones the project has had to decide.
Each entry quotes the passages concerned, word for word as the
specification's text has them, with a link to that sentence in the
published specification; then gives the readings, the one this engine
takes and why, the cases of the project's conformance catalogue that pin it
(with every answer each case accepts, so a processor that reads the text
the other way is not marked wrong), the engine code that implements it,
and what the W3C test suite says.

The catalogue is described in [Conformance beyond the W3C suites](conformance-beyond-the-w3c-suites.md),
which also says what the `plan-NNNN-` at the start of each case name below is.
Not every question put is a choice: whether an XSLT stylesheet's XPath
expressions may use the `fn` prefix without declaring it, for example, is
settled by the text (the statically known namespaces are the namespace
declarations in scope for the containing element, XSLT 3.0 §5.3.1), so it is not an entry here.

9 entries.

- [An error in a global variable that xsl:assert's test reads](#assert-test-reads-a-failing-global-variable)
- [An undeclared variable in xsl:evaluate's target expression](#undeclared-variable-in-an-evaluate-target)
- [Conflicting schema imports in different modules of one query](#conflicting-schema-imports-across-modules)
- [A library function whose parameter type the calling module does not import](#library-parameter-type-the-caller-does-not-import)
- [Error codes the XSLT 3.0 test suite expects that only XSLT 2.0 defines](#xslt-2-error-codes-in-the-xslt-3-suite)
- [A record field's default value: through coercion, or through the constructor](#record-field-default-coercion-or-constructor)
- [Documents available to a static expression](#documents-available-to-a-static-expression)
- [Which XML version's characters a run accepts](#xml-version-of-a-run)
- [An annotation from a superseded draft: %constructor on a record declaration](#constructor-annotation-on-a-record)

## An error in a global variable that xsl:assert's test reads {#assert-test-reads-a-failing-global-variable}

*2026-12-05; read from [XSLT 3.0 §23.2 Assertions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#assertions), [XSLT 3.0 §8.3 Try/Catch](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#try-catch).*

**The question.** When the test of an xsl:assert reads a global variable whose initializer fails, is the assertion failed (XTMM9001, or the error-code it names), or does the variable's own error escape?

**What the text says.**

> If the effective boolean value is false, or if a dynamic error occurs during evaluation of the expression, then the assertion fails.
>
> — [XSLT 3.0 §23.2 Assertions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#element-assert:~:text=If%20the%20effective%20boolean%20value%20is,then%20the%20assertion%20fails.)

> If evaluation of the test expression fails with a dynamic error, the effect is exactly the same as if the evaluation returns false, including the fact that the instruction fails with error code XTMM9001.
>
> — [XSLT 3.0 §23.2 Assertions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#element-assert:~:text=If%20evaluation%20of%20the%20test,with%20error%20code%20XTMM9001.)

> A consequence of these rules is that when a type error occurs while initializing a global variable (because the initializer returns a value of the wrong type, given the declared type of the variable), then this error cannot be caught.
>
> — [XSLT 3.0 §8.3 Try/Catch](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#err-XTSE3150:~:text=A%20consequence%20of%20these%20rules%20is%20that%20when,error%20cannot%20be%20caught.)

**The readings.**

- The error occurs "during evaluation of the expression", so the assertion fails with XTMM9001 (or the error-code the instruction names).
- **Ours:** The error is the variable's: it belongs to the global variable's declaration, not to the expression that refers to it, so it escapes as itself.
- Either answer conforms: the text does not say which expression a global variable's error occurs in.

**Why.** XSLT 3.0 §8.3 makes the error of a global variable's initialization one that cannot be caught, and an assertion that fails is a catchable error, so turning the variable's error into XTMM9001 would let a try/catch catch what XSLT 3.0 §8.3 says it cannot. The engine applies one rule to xsl:try, xsl:assert and a function's lazily bound locals alike: an error that escapes a variable's evaluation belongs to the try/catch context of the variable's declaration. The reading was reconsidered against XSLT 3.0 §23.2's text on 2026-12-06 and kept; the conformance catalogue records every conforming answer for the cases that depend on it.

**The cases that pin it.** In the conformance catalogue:

- `plan-0804-g-tpl-dyn-bare-noec-on` (xslt/): the error FOAR0001 or XTMM9001
- `plan-0804-g-tpl-dyn-out-noec-on` (xslt/): the error FOAR0001, or <r><c>err:XTMM9001</c></r> (the assertion's error caught)
- `plan-0804-xt-dyn-bare-noec-on` (xslt/): the error XTMM9001
- `plan-0804-g-tpl-dyn-bare-noec-off` (xslt/): <r>a</r>, or the error FOAR0001

These are four of the 228 cases that read an erroring variable from an assertion's test, with assertions enabled or disabled; each accepts every answer the text allows. Where the text gives one answer the case has one (the third); where it reads two ways it accepts both (the first and second); where an assertion is disabled and the processor may or may not evaluate the variable, it accepts the result and the error (the fourth). The engine's own regression suite pins this engine's answer (TEST-GAP-ASSERT-TEST-ERRORS in test/engine-gaps.lisp).

**The engine code.** `EXEC-ASSERT` in `src/xslt/instructions.lisp`; `%ASSERTION-TEST-HOLDS-P` in `src/xslt/instructions.lisp`; `CALL-IN-TRY-SCOPE` in `src/xslt/instructions.lisp`.

**The W3C suite.** Silent. xslt30-test's assertion cases (tests/insn/assert, assert-001 to assert-010, and the streamed si-assert set) never make the test raise an error and never read a global variable whose initializer fails.

## An undeclared variable in xsl:evaluate's target expression {#undeclared-variable-in-an-evaluate-target}

*2026-12-05; read from [XSLT 3.0 §10.4 Dynamic XPath Evaluation](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#dynamic-xpath), [XPath 3.1 §3.1.2 Variable References](https://www.w3.org/TR/2017/REC-xpath-31-20170321/#id-variables).*

**The question.** When the string that xsl:evaluate evaluates refers to a variable that no xsl:with-param supplies, is the error XSLT's XTDE3160 (the target is not a valid expression) or XPath's XPST0008 (a variable reference not in scope)?

**What the text says.**

> It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification).
>
> — [XSLT 3.0 §10.4 Dynamic XPath Evaluation](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#dt-target-expression:~:text=It%20is%20a%20dynamic%20error%20if%20the%20target,of%20the%20XPath%20specification%29.)

> It is a static error [err:XPST0008] to reference a variable that is not in scope.
>
> — [XPath 3.1 §3.1.2 Variable References](https://www.w3.org/TR/2017/REC-xpath-31-20170321/#dt-variable-reference:~:text=It%20is%20a%20static%20error%20%5Berr%3AXPST0008%5D,is%20not%20in%20scope.)

**The readings.**

- **Ours:** Every static error found while analyzing the target is the dynamic error XTDE3160, as XSLT 3.0 §10.4 says.
- The undeclared variable keeps XPath's own code, XPST0008.

**Why.** The text is plain: its parenthesis says what a static error in the target becomes, and an undeclared variable is such a static error. Since 2026-12-10 the engine raises XTDE3160 for it, as for every other static error of a target. Until then it followed the W3C suite, which asks for XPST0008 in exactly this case (evaluate-042) although it moved the target's other static errors to XTDE3160 in 2017; evaluate-042 is now counted as a failure on purpose and listed on the conformance page.

**The cases that pin it.** In the conformance catalogue:

- `plan-0780-p-map-undeclared` (xslt/): XTDE3160
- `plan-0780-p-global-not-in-scope` (xslt/): XTDE3160
- `plan-0780-p-local-not-in-scope` (xslt/): XTDE3160

**The engine code.** `%EVALUATE-TARGET` in `src/xslt/instructions.lisp`; `REFUSE-UNBOUND-VARIABLE` in `src/eval/eval.lisp`.

**The W3C suite.** Mixed. xslt30-test's evaluate-042 (tests/insn/evaluate), and its copy in xslt40-test, expects XPST0008 and nothing else; it is the only XPST0008 case in the set, while evaluate-012 and evaluate-013 expect XTDE3160 for a target's other static errors.

## Conflicting schema imports in different modules of one query {#conflicting-schema-imports-across-modules}

*2026-12-06; read from [XQuery 3.1 §2.2.5 Consistency Constraints](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-consistency-constraints), [XQuery 3.1 §4.11 Schema Import](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-schema-import).*

**The question.** When a library module and the main module of one query each import a schema, and the two define the same name differently, what error, if any, is raised?

**What the text says.**

> This specification does not define the result of a query under any condition in which one or more of these constraints is not satisfied.
>
> — [XQuery 3.1 §2.2.5 Consistency Constraints](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-consistency-constraints:~:text=This%20specification%20does%20not%20define%20the%20result,constraints%20is%20not%20satisfied.)

> If two participating ISSDs contain a definition for the same schema type, element name, or attribute name, the definitions must be equivalent in both ISSDs.
>
> — [XQuery 3.1 §2.2.5 Consistency Constraints](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-consistency-constraints:~:text=If%20two%20participating%20ISSDs,equivalent%20in%20both%20ISSDs.)

> It is a static error [err:XQST0035] if multiple imported schemas, or multiple physical resources within one schema, contain definitions for the same name in the same symbol space (for example, two definitions for the same element name, even if the definitions are consistent).
>
> — [XQuery 3.1 §4.11 Schema Import](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#dt-schema-import:~:text=It%20is%20a%20static%20error%20%5Berr%3AXQST0035%5D,the%20definitions%20are%20consistent%29.)

**The readings.**

- The result is undefined: a processor may do anything.
- **Ours:** A static error XQST0035: two imported components define one name in one symbol space.
- A static error XQST0012: the imported schemas together are not a valid schema.

**Why.** XQuery 3.1 §2.2.5 defines no result when two modules' in-scope schema definitions disagree, so any behaviour conforms; the engine refuses the query rather than run it with two meanings for one name. XQST0035's definition names exactly this conflict — two components, one name, one symbol space — where XQST0012 speaks of one prolog's imports; and the check is the one XSLT's packages use for XTSE0220. The reading was confirmed on 2026-12-06.

**The cases that pin it.** No catalogue case: the 18 census cells that meet this reading are left out of the catalogue, because the text defines no result for them.

**The engine code.** `REGISTERED-SCHEMA-VOCABULARIES` in `src/xquery/eval.lisp`; `INCOMPATIBLE-VOCABULARY-COMPONENTS` in `src/xsd/symbol-walker.lisp`.

**The W3C suite.** Silent. Neither QT3 nor QT4 has a case with conflicting schema imports across modules; neither suite expects XQST0035 or XQST0012 anywhere. The nearest case (ModuleImport errata6-003) imports the same schema consistently and expects true.

## A library function whose parameter type the calling module does not import {#library-parameter-type-the-caller-does-not-import}

*2026-12-06; read from [XQuery 3.1 §2.2.5 Consistency Constraints](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-consistency-constraints), [XQuery 3.1 §4.12 Module Import](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-module-import).*

**The question.** A main module imports no schema and calls a library function whose parameter is declared with a type from the library's own schema import. Is the call an error in the caller, or is the argument converted in the library's scope?

**What the text says.**

> Every element name, attribute name, or schema type name referenced in in-scope variables or statically known function signatures must be in the in-scope schema definitions, unless it is an element name referenced as part of an ElementTest or an attribute name referenced as part of an AttributeTest.
>
> — [XQuery 3.1 §2.2.5 Consistency Constraints](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-consistency-constraints:~:text=Every%20element%20name%2C%20attribute,part%20of%20an%20AttributeTest.)

> This specification does not define the result of a query under any condition in which one or more of these constraints is not satisfied.
>
> — [XQuery 3.1 §2.2.5 Consistency Constraints](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-consistency-constraints:~:text=This%20specification%20does%20not%20define%20the%20result,constraints%20is%20not%20satisfied.)

> Each module has its own static context.
>
> — [XQuery 3.1 §4.12 Module Import](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#dt-module-import:~:text=Each%20module%20has%20its%20own%20static%20context.)

**The readings.**

- The caller's static context lacks the type, so the call is a static error there (XPST0051, as the engine answered before).
- The argument is converted in the library's own scope, where the type is known (the engine's present answer).
- XQST0036, XQuery 1.0's code for a type the importing module lacks; XQuery 3.1 no longer defines it.
- **Ours:** none yet; the question is left open.

**Why.** Left open, on purpose (confirmed on 2026-12-06). The text defines no result for a query that breaks the constraint, so no answer is wrong. The engine converts the argument in the function's own scope, because that is where its declared type is known, and records the answer as its reading, not as a pin: no catalogue case and no test holds it.

**The cases that pin it.** None, on purpose: the census records this cell as one the text leaves open, and it is kept out of the catalogue.

**The engine code.** `CALL-IN-DECLARED-FUNCTION-SCOPE` in `src/xquery/eval.lisp`; `APPLY-DECLARED-FUNCTION` in `src/xquery/eval.lisp`.

**The W3C suite.** Silent. For XQuery 3.x, silent. The QT3 and QT4 ModuleImport cases for a library signature type missing from the importer (errata6-001 and -002, modules-19 and others) expect XQST0036 and are all marked as XQuery 1.0 only.

## Error codes the XSLT 3.0 test suite expects that only XSLT 2.0 defines {#xslt-2-error-codes-in-the-xslt-3-suite}

*2026-12-06; read from [XSLT 3.0 §N Incompatibilities with XSLT 2.0 (Non-Normative)](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#incompatibilities), [XSLT 3.0 §E Summary of Error Conditions (Non-Normative)](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#error-summary).*

**The question.** The W3C XSLT 3.0 suite still expects, in 86 cases, twenty error codes that XSLT 3.0 does not define (the recoverable XTRE codes, format-date's XTDE1340 and XTDE1350, XTTE0600 and others). Which XSLT 3.0 section do those cases test?

**What the text says.**

> The concept of recoverable dynamic errors has been dropped.
>
> — [XSLT 3.0 §N Incompatibilities with XSLT 2.0 (Non-Normative)](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#incompatibilities:~:text=changed.-,The%20concept%20of%20recoverable%20dynamic%20errors%20has%20been%20dropped.)

> As a consequence of functions such as format-dateFO30 moving from this specification to [Functions and Operators 3.0], error codes associated with these functions have changed.
>
> — [XSLT 3.0 §N Incompatibilities with XSLT 2.0 (Non-Normative)](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#incompatibilities:~:text=As%20a%20consequence%20of%20functions,these%20functions%20have%20changed.)

> This list includes all error codes defined in this specification, but this is not an exhaustive list of all errors that can occur.
>
> — [XSLT 3.0 §E Summary of Error Conditions (Non-Normative)](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#error-summary:~:text=This%20list%20includes%20all,errors%20that%20can%20occur.)

**The readings.**

- Link each case to the XSLT 2.0 section that defines its code.
- **Ours:** Link it to no section: XSLT 3.0 defines the code nowhere, and the case is counted as expecting a code of another edition.

**Why.** The project's spec-to-test graph links a case to the section that defines the error it expects, looking only in the specifications its suite tests. A code XSLT 3.0 dropped has no such section; linking it to XSLT 2.0 would claim the case tests a 2.0 rule. So these cases are counted by class ("other family", 86 cases, 22 codes: these twenty, XQuery's XQST0059 and the XSLT 4.0 draft's XTDE3086) and never dropped. What the engine raises is a separate matter: since 2026-12-10 a parameter's default value that does not convert is XSLT 3.0's XTTE0590, not XTTE0600 (error-0600a is counted as a failure on purpose and listed on the conformance page); since 2026-12-11 an attribute set that uses itself is XSLT 3.0's XTDE0640 when it is evaluated, not XTSE0720 (error-0720a to -d are counted as failures on purpose and listed on the conformance page), and a cycle no instruction uses draws a warning, never an error.

**The cases that pin it.** No catalogue case expects one of these codes.

**The engine code.** `UNPLACED-CLASS` in `tools/spec-test-edges.lisp`; `OTHER-KEYS` in `tools/spec-test-edges.lisp`.

**The W3C suite.** Mixed. The suite expects these codes in cases marked for XSLT 2.0 only and in cases marked XSLT20+, which a 3.0 processor runs: error-0600a expects XTTE0600 alone, and error-0720a to -d XTSE0720 alone; format-date-020 accepts XTDE1350 or FOFD1350.

## A record field's default value: through coercion, or through the constructor {#record-field-default-coercion-or-constructor}

*2026-12-06; read from [XQuery 4.0 §5.20.1 Labeled Record Types as Item Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#named-records-as-item-types), [XQuery 4.0 §5.20.2 Constructor Functions for Labeled Record Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#named-records-as-functions).*

**The question.** An XQuery 4.0 labeled record type gives a field a default with ":=". When the default's expression raises an error inside a try, is the error caught? The text reaches the default by two routes: coercing a map to the record type, and calling the record's constructor function.

**What the text says.**

> The initializing expression of a field is evaluated in the same way as the initializing expression of a global variable.
>
> — [XQuery 4.0 §5.20.1 Labeled Record Types as Item Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#named-records-as-item-types:~:text=The%20initializing%20expression%20of%20a%20field,of%20a%20global%20variable.)

> To define a default value for the corresponding field when a map is converted to a record of this type by coercion or casting.
>
> — [XQuery 4.0 §5.20.1 Labeled Record Types as Item Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#named-records-as-item-types:~:text=To%20define%20a%20default%20value%20for%20the%20corresponding%20field,by%20coercion%20or%20casting.)

> The default value for the parameter is given by the initializing expression in the LabeledFieldDecl, if present.
>
> — [XQuery 4.0 §5.20.2 Constructor Functions for Labeled Record Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#named-records-as-functions:~:text=The%20default%20value%20for%20the,the%20LabeledFieldDecl%2C%20if%20present.)

**The readings.**

- Both routes evaluate the default as a global variable's initializer: its error belongs to the declaration, and no try in the query catches it.
- Both routes evaluate the default as a parameter's default, for the call: a try around the call catches its error.
- **Ours:** Each route as the text words it: through coercion, a global variable's initializer; through the constructor, a parameter's default.

**Why.** The text gives each route its own rule: XQuery 4.0 §5.20.1 says the field's initializing expression is evaluated as a global variable's is, and XQuery 4.0 §5.20.2 makes it the constructor's parameter default, which XQuery 4.0 §5.18.3 evaluates for the call. The engine follows each as written, so the same default's error escapes a try on the coercion route and is caught on the constructor route. Whether the routes were meant to differ is a question for the specification's authors. Both readings were confirmed on 2026-12-06.

**The cases that pin it.** In the conformance catalogue:

- `plan-0797-recc-dyn-body-call-xquery-4.0` (qt/): the string "caught FOAR0001"
- `plan-0797-recv-dyn-body-out-xquery-4.0` (qt/): the error FOAR0001
- `plan-0797-recc-type-body-call-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recv-type-body-out-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recc-fnerr-body-call-xquery-4.0` (qt/): the string "caught E1"
- `plan-0797-recv-fnerr-body-out-xquery-4.0` (qt/): the error Q{urn:p797}E1
- `plan-0797-recc-dyn-fn-call-xquery-4.0` (qt/): the string "caught FOAR0001"
- `plan-0797-recv-dyn-fn-out-xquery-4.0` (qt/): the error FOAR0001
- `plan-0797-recc-type-fn-call-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recv-type-fn-out-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recc-fnerr-fn-call-xquery-4.0` (qt/): the string "caught E1"
- `plan-0797-recv-fnerr-fn-out-xquery-4.0` (qt/): the error Q{urn:p797}E1
- `plan-0797-recc-dyn-nested-call-xquery-4.0` (qt/): the string "caught FOAR0001"
- `plan-0797-recv-dyn-nested-out-xquery-4.0` (qt/): the error FOAR0001
- `plan-0797-recc-type-nested-call-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recv-type-nested-out-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recc-fnerr-nested-call-xquery-4.0` (qt/): the string "caught E1"
- `plan-0797-recv-fnerr-nested-out-xquery-4.0` (qt/): the error Q{urn:p797}E1
- `plan-0797-recc-dyn-catch-call-xquery-4.0` (qt/): the string "caught FOAR0001"
- `plan-0797-recv-dyn-catch-out-xquery-4.0` (qt/): the error FOAR0001
- `plan-0797-recc-type-catch-call-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recv-type-catch-out-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recc-fnerr-catch-call-xquery-4.0` (qt/): the string "caught E1"
- `plan-0797-recv-fnerr-catch-out-xquery-4.0` (qt/): the error Q{urn:p797}E1
- `plan-0797-recc-dyn-update-call-xquery-4.0` (qt/): the string "caught FOAR0001"
- `plan-0797-recv-dyn-update-out-xquery-4.0` (qt/): the error FOAR0001
- `plan-0797-recc-type-update-call-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recv-type-update-out-xquery-4.0` (qt/): the string "caught XPTY0004"
- `plan-0797-recc-fnerr-update-call-xquery-4.0` (qt/): the string "caught E1"
- `plan-0797-recv-fnerr-update-out-xquery-4.0` (qt/): the error Q{urn:p797}E1

Thirty cases, one for each route, each kind of error and each position of the try: the constructor route (recc) answers that the error was caught, the coercion route (recv) that it escaped, except a type error, which belongs to the coercion itself and is caught on both.

**The engine code.** `INSTALL-RECORD-DEFAULTS` in `src/xquery/eval.lisp`; `RECORD-FIELD-DEFAULT` in `src/eval/eval.lisp`; `RECORD-CONSTRUCTOR-DECLARATION` in `src/xquery/ast.lisp`.

**The W3C suite.** Silent. QT4's record cases (prod/NamedRecordTypeDecl) test defaults filled by coercion and by the constructor, and try around integrity constraints, but none puts a failing default inside a try on either route.

## Documents available to a static expression {#documents-available-to-a-static-expression}

*2026-12-06; read from [XSLT 3.0 §9.7 Static Expressions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#static-expression), [Functions and Operators 3.1 §14.6.1 fn:doc](https://www.w3.org/TR/2017/REC-xpath-functions-31-20170321/#func-doc).*

**The question.** A use-when attribute (a static expression, evaluated while the stylesheet is compiled) calls doc() on a document beside the stylesheet that the processor was not told to make available. Is the document there, or is the call an error?

**What the text says.**

> Available documents Implementation-defined
>
> — [XSLT 3.0 §9.7 Static Expressions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#dt-static-expression:~:text=Available%20documents%20Implementation%2Ddefined)

> If a dynamic error occurs during evaluation of a static expression, it is treated as a static error in the analysis of the stylesheet, while retaining its original error code.
>
> — [XSLT 3.0 §9.7 Static Expressions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#dt-static-expression:~:text=If%20a%20dynamic%20error%20occurs%20during%20evaluation,its%20original%20error%20code.)

> If the resource cannot be retrieved, a dynamic error is raised [err:FODC0002].
>
> — [Functions and Operators 3.1 §14.6.1 fn:doc](https://www.w3.org/TR/2017/REC-xpath-functions-31-20170321/#func-doc:~:text=If%20the%20resource%20cannot%20be%20retrieved%2C%20a%20dynamic%20error%20is%20raised%20%5Berr%3AFODC0002%5D.)

**The readings.**

- The document is available: the static expression sees it (this engine).
- The document is not available: doc() raises FODC0002, which becomes a static error keeping its code (the Rust port today).
- **Ours:** Both conform: which documents a static expression can read is implementation-defined.

**Why.** XSLT 3.0 lists the available documents of a static expression's dynamic context as implementation-defined, and turns a dynamic error there into a static error that keeps its code, so both answers conform. This engine resolves the call against the stylesheet's base URI and reads the document; its Rust port does not yet give static expressions any documents. The catalogue case accepts either answer, so a port that gains the capability needs no booking undone.

**The cases that pin it.** In the conformance catalogue:

- `plan-0780-se-doc` (xslt/): <out>y</out>, or the error FODC0002

**The engine code.** `WITH-STATIC-EXPRESSION` in `src/xslt/static-exclusion.lisp`; `USE-WHEN-FALSE-P` in `src/xslt/static-exclusion.lisp`.

**The W3C suite.** Silent. The suite treats this as configuration: a test makes a document available to static expressions by declaring it with context="static-expression-context" in its catalogue, and no test requires a document not so declared to be available inside use-when. use-when-0128 expects FODC0002 for a document that does not exist, which both readings give.

## Which XML version's characters a run accepts {#xml-version-of-a-run}

*2026-12-07; read from [Functions and Operators 3.1 §5.2.1 fn:codepoints-to-string](https://www.w3.org/TR/2017/REC-xpath-functions-31-20170321/#func-codepoints-to-string), [XSLT 3.0 §4.1 XML Versions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#xml-versions), [XPath 3.1 §A.1.2](https://www.w3.org/TR/2017/REC-xpath-31-20170321/#extra-grammatical-constraints), [XQuery 3.1 §3.1.1](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#id-literals), [Serialization 3.1 §5.1.1 XML Output Method: the version Parameter](https://www.w3.org/TR/2017/REC-xslt-xquery-serialization-31-20170321/#XML_VERSION), [xml-11 §4.3.4](https://www.w3.org/TR/2006/REC-xml11-20060816/#sec-version-info).*

**The question.** A processor that supports XML 1.1 also has XML 1.0's rules. Which version's Char production decides whether a character is valid while a transformation or query runs — fn:codepoints-to-string's FOCH0001, a character reference's XQST0090, the characters of an expression's text — when the caller does not say?

**What the text says.**

> A dynamic error is raised [err:FOCH0001] if any of the codepoints in $arg is not a permitted XML character.
>
> — [Functions and Operators 3.1 §5.2.1 fn:codepoints-to-string](https://www.w3.org/TR/2017/REC-xpath-functions-31-20170321/#func-codepoints-to-string:~:text=A%20dynamic%20error%20is%20raised%20%5Berr%3AFOCH0001%5D,a%20permitted%20XML%20character.)

> it is recommended that an XSLT 3.0 processor that implements the 1.1 versions should also provide a mode that supports the 1.0 versions.
>
> — [XSLT 3.0 §4.1 XML Versions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#xml-versions:~:text=it%20is%20recommended%20that%20an%20XSLT,supports%20the%201.0%20versions.)

> It is thus implementation-defined which versions and editions of XML and XML Namespaces are supported by the implementation.
>
> — [XSLT 3.0 §4.1 XML Versions](https://www.w3.org/TR/2017/REC-xslt-30-20170608/#xml-versions:~:text=It%20is%20thus%20implementation%2Ddefined,supported%20by%20the%20implementation.)

> It is recommended that the latest applicable version be used (even if it is published later than this specification).
>
> — [XPath 3.1 §A.1.2](https://www.w3.org/TR/2017/REC-xpath-31-20170321/#parse-note-xml-version:~:text=It%20is%20recommended%20that,later%20than%20this%20specification%29.)

> A static error [err:XQST0090] is raised if a character reference does not identify a valid character in the version of XML that is in use.
>
> — [XQuery 3.1 §3.1.1](https://www.w3.org/TR/2017/REC-xquery-31-20170321/#dt-predefined-entity-reference:~:text=A%20static%20error%20%5Berr%3AXQST0090%5D,that%20is%20in%20use.)

> If the serialized result would contain a character that is not permitted by the version of XML specified by the version parameter, a serialization error [err:SERE0006] results.
>
> — [Serialization 3.1 §5.1.1 XML Output Method: the version Parameter](https://www.w3.org/TR/2017/REC-xslt-xquery-serialization-31-20170321/#XML_VERSION:~:text=If%20the%20serialized%20result%20would%20contain%20a%20character,serialization%20error%20%5Berr%3ASERE0006%5D%20results.)

> The version declaration appearing in the document entity determines the version of the document as a whole.
>
> — [xml-11 §4.3.4](https://www.w3.org/TR/2006/REC-xml11-20060816/#sec-version-info:~:text=The%20version%20declaration%20appearing,document%20as%20a%20whole.)

**The readings.**

- Always XML 1.1, the latest version, as XPath recommends: codepoints-to-string(1) is a string in every run.
- **Ours:** XML 1.0 unless the run is explicitly 1.1: a processor or host option, or the principal input document declaring version="1.1", makes the whole run 1.1. The output's version is never inferred from, nor does it decide, the run's.
- The version the result will be serialized as (xsl:output, the serialization parameters).

**Why.** XSLT 3.0 leaves the versions implementation-defined and recommends that a processor implementing XML 1.1 also offer a 1.0 mode; XPath recommends the latest version. A character only XML 1.1 permits can be written only to an XML 1.1 output (Serialization 3.1 makes anything else SERE0006), so a run that accepts it silently produces results that fail later unless the caller has asked for 1.1. This engine therefore judges by XML 1.0 by default, and by XML 1.1 when the caller says so (the xml-version option of its API, -xmlversion:1.1 on its command line) or when the principal input is itself an XML 1.1 document, whose characters the run must be able to handle. The choice is made once per run, before the stylesheet or query is compiled. When the explicit option says 1.0 and the principal input declares 1.1, the input's declaration wins: the run follows XML 1.1's characters, and the caller is warned that the explicit 1.0 was overruled (a processor warning in XSLT, a CL warning from the XQuery API, a line on cl-xslt's stderr). Output is decided separately: a 1.1 input with a character XML 1.0 forbids, serialized as version 1.0 or by default, is SERE0006; serialized as version="1.1" it is written with a character reference. There is no switch that refuses a 1.1 input: a caller that needs its input held to XML 1.0 validates it first with the engine's Schematron, which in streaming mode stops at the first offending character.

**The cases that pin it.** No catalogue case yet: the engine's own regression suite pins the answers (TEST-PLAN-0910-XML-VERSION-OF-A-RUN and TEST-PLAN-0935-INPUT-WINS in test/xqueryx-tests.lisp), and the W3C suites choose the version by a test's dependency, which this engine honours as the explicit option.

**The engine code.** `RUN-XML-VERSION` in `src/fn/codepoints.lisp`; `*XML-CHARACTER-VERSION*` in `src/fn/codepoints.lisp`; `NODE-DECLARED-XML-VERSION` in `src/dom/scaffold.lisp`; `TRANSFORM` in `src/xslt/xslt.lisp`; `EVALUATE-XQUERY` in `src/xquery/reader.lisp`.

**The W3C suite.** Agrees with this reading. Both suites state the version a test needs as a dependency (XML_1.1 in the XSLT 3.0 suite, xml-version in QT3), which a test harness passes to this engine as the explicit option; a test without one runs under XML 1.0. The fn-codepoints-to-string cases that ask for a C0 control all declare the XML 1.1 dependency.

## An annotation from a superseded draft: %constructor on a record declaration {#constructor-annotation-on-a-record}

*2026-12-15; read from [XQuery 4.0 §5.15 Annotations](https://qt4cg.org/specifications/xquery-40/xquery-40.html#id-annotations), [XQuery 4.0 §5.20 Labeled Record Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#id-named-record-types).*

**The question.** The XQuery 4.0 draft of 13 October 2026 had record declarations create a constructor function only when they carried the annotation %constructor. The draft of 28 October dropped the annotation: every labeled record declaration now declares its constructor. What should a processor do with a query that still writes "declare %constructor record"?

**What the text says.**

> If the EQName of the annotation is a lexical QName then it is expanded using the default annotation namespace rule.
>
> — [XQuery 4.0 §5.15 Annotations](https://qt4cg.org/specifications/xquery-40/xquery-40.html#doc-xquery40-Annotation-Constant:~:text=If%20the%20EQName%20of,default%20annotation%20namespace%20rule.)

> The default namespace is a reserved namespace, which means that unprefixed names cannot be used for implementation-defined or user-defined annotations.
>
> — [XQuery 4.0 §5.15 Annotations](https://qt4cg.org/specifications/xquery-40/xquery-40.html#doc-xquery40-Annotation-Constant:~:text=The%20default%20namespace%20is%20a,implementation%2Ddefined%20or%20user%2Ddefined%20annotations.)

> Implementations must not define annotations, or allow users to define annotations, in reserved namespaces; it is a static error [err:XQST0045] for the name of an annotation to be in a reserved namespace.
>
> — [XQuery 4.0 §5.15 Annotations](https://qt4cg.org/specifications/xquery-40/xquery-40.html#doc-xquery40-Annotation-Constant:~:text=Implementations%20must%20not%20define%20annotations%2C,in%20a%20reserved%20namespace.)

> The annotations that are recognized for a record declaration are %public and %private. They have the same meaning as for declared item types.
>
> — [XQuery 4.0 §5.20 Labeled Record Types](https://qt4cg.org/specifications/xquery-40/xquery-40.html#doc-xquery40-LabeledRecordTypeDecl-ExprSingle:~:text=The%20annotations%20that%20are,for%20declared%20item%20types.)

**The readings.**

- **Ours:** XQST0045, by default and in every bundle: the name is unprefixed, so it is in a reserved namespace, and the text gives no processor leave to accept it.
- Read past it with a warning, and declare the constructor as every labeled record's is. Not conforming; chosen only by naming the reading constructor-annotation=read-past, and meant for moving queries written to the 13 October draft.

**Why.** The text forbids it in so many words: XQuery 4.0 §5.15 says implementations must not allow users to define annotations in reserved namespaces, and an unprefixed annotation is in one. Reading past it is harmless to the answer, since the constructor exists either way, but a query that relies on it would not run on another processor. Keeping it as a named reading lets an old query run while it is updated. Until 2026-12-15 the engine read it past by default.

**The cases that pin it.** In the conformance catalogue:

- `recordTypeDecl-110` (qt/): the error XQST0045

**The engine code.** `READ-CONSTRUCTOR-ANNOTATION` in `src/xquery/ast.lisp`; `REFUSE-ANNOTATIONS` in `src/xquery/ast.lisp`; `RECORD-DECLARATION-FORMS` in `src/xquery/actions.lisp`.

**The W3C suite.** Agrees with this reading. QT4 recordTypeDecl-110 ("declare %constructor record local:point(x, y); 1") expects XQST0045; it passes under the default.

---

This page is rendered from the project's record of these decisions
by `tools/decisions-register.lisp` (`write-pages`), and the project's
automated checks hold it to that render and every quote to the
specification's text: a change belongs in the record, then the render.
