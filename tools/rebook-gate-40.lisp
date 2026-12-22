;;;; tools/rebook-gate-40.lisp — re-book a 4.0 corpus ledger by measurement.
;;;;
;;;;   sbcl --dynamic-space-size 6144 --non-interactive \
;;;;        --load tools/rebook-gate-40.lisp \
;;;;        --eval '(cl-xml-vocabularies/test::rebook-gate-40 :xslt40 :measured "DATE, HOST, BRANCH: WHAT")'
;;;;
;;;; and the same with :qt4. :MEASURED is the stamp every generated reason
;;;; carries (+GATE-40-MEASURED+); it defaults to $GATE40_MEASURED.
;;;;
;;;; WHAT IT DOES. Measures the whole corpus (XSLT40-GATE-OUTCOMES /
;;;; QT4-GATE-OUTCOMES), prints the judgment of the OLD ledger against the
;;;; measurement, writes test/xslt40-gate.sexp or test/qt4-gate.sexp through
;;;; WRITE-GATE-40-BOOKING, and prints the judgment of the NEW one, which
;;;; must be 0 red. ONLY A ROW WHOSE BOOKING MOVES IS REWRITTEN (internal record of 2026-11-25,
;;;; decision of 2026-11-23): the old file's header and every row whose failing
;;;; cases, skip ceiling and :unstable cases are unchanged are written back
;;;; byte for byte (%REBOOK-SPLICE), so a re-booking that moves nothing
;;;; leaves the file byte-identical. What a measurement cannot know is
;;;; carried from the old ledger into a row that moves:
;;;;
;;;;   - its :unstable rows (cases measured to flip between runs);
;;;;   (each skip ceiling is the MEASURED count since internal record of 2026-11-09, 2026-11-09:
;;;;   the larger of booked and measured was kept for a multi-host reason
;;;;   that no longer held, so the ceilings only rose);
;;;;   - every hand-written clause, whatever its form (%REBOOK-HAND-PART):
;;;;     a wholly hand-written reason, `N failing when re-booked (…), stably
;;;;     …', restored verbatim; else everything after the generated
;;;;     clauses, verbatim — a `Hand (…)' segment, a dated history clause;
;;;;     a row that goes clean keeps it as `clean; …';
;;;;   - the named booking tables (*REBOOK-NAMED-BOOKINGS*): each set's
;;;;     failing cases a table lists are counted into a clause in the
;;;;     table's own words, recomputed on every re-booking.
;;;;
;;;; Until X44d (2026-10-17) these were two scratch scripts, run by hand.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload :cl-xml-vocabularies/dom-stp)

;; the test package is in the tooling tier since the release tiers
;; (cl-xml-vocabularies-tools.asd, 2026-10-23): dom-stp (above; xslt-stp,
;; the result sink this loaded until internal record of 2026-12-06) does not bring it
(load-without-reload:load-without-reload :cl-xml-vocabularies/test)

(in-package #:cl-xml-vocabularies/test)

(unless (fboundp 'xslt40-gate-outcomes)
  (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/gate-40.lisp")))

(defparameter *rebook-corpora*
  '((:xslt40 "xslt40-gate.sexp" "xslt40" xslt40-gate-outcomes)
    (:qt4 "qt4-gate.sexp" "qt4" qt4-gate-outcomes))
  "Each corpus REBOOK-GATE-40 books: its ledger in test/, the label
   GATE-40-JUDGE prints, and the function that measures it.")

(defparameter *rebook-named-bookings*
  '(("+INTEL-X6-VERSION-BOOKINGS+"
     "booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified")
    ("+CORPUS-AHEAD-OF-TRACKED-FO40-BOOKINGS+"
     "corpus ahead of the tracked F&O 4.0 (no fn:doc trusted option in ED 15 Sep 2026); David 2026-10-17: follow the draft")
    ("+DRAFT-RETIRED-FUNCTION-BOOKINGS+"
     "the F&O 4.0 draft of 13 October 2026 retired fn:csv-to-arrays, fn:jposition, fn:subsequence-where and fn:function-identity (whose fn:deep-equal compares function items for equivalence instead, Issue 2802 PR 2805), so a call is XPST0017; David 2026-10-19: adopt that draft, 2026-10-21: function-identity too")
    ("+CORPUS-BEHIND-20261028-BOOKINGS+"
     "corpus behind the F&O 4.0 draft of 28 October 2026: fn:collection#2 and fn:uri-collection#2 exist (two strings are XPTY0004, not XPST0017), fn:char(0) and fn:char(-1) are FOCH0005, a parsed CSV's get(0 or -1, …) is \"\", fn:collection(source := ?) is a function(xs:anyURI?), not a function(xs:string?) (internal record of 2026-11-05 S3); David 2026-11-04: adopt its engine changes (internal record of 2026-11-04)")
    ("+XNODE-SIGNATURE-BEHIND-DRAFT-BOOKINGS+"
     "corpus behind the draft: the function item carries F&O 4.0's declared `$node as xnode()?' (or xnode()), and spec:xpath-40#id-generalized-node-types “Generalized Node Types” says `The type node() is equivalent to the choice type jnode() | xnode().', so a test whose parameter is node()? or node() does not match it, internal record of 2026-11-05 S3")
    ("+FUNCTION-COERCION-DISJOINT-BOOKINGS+"
     "corpus vs draft: a supplied function of the same arity whose parameter type and the expected one share no instance (xs:integer and xs:double, xs:float and xs:double), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record of 2026-11-05 S4 (QUESTIONS.md Q1)")
    ("+CONSTRUCTOR-ANNOTATION-BOOKINGS+"
     "corpus vs draft on records: a field written as a string literal is XPST0003 in every record declaration now that the draft of 28 October 2026 declares every labeled record's constructor (internal record of 2026-11-05 S1, for David), and random-number-generator-record requires take")
    ("+STRIP-SPACE-ENUM-BOOKINGS+"
     "corpus vs draft: they pass a boolean as strip-space, which spec:fn-40#func-parse-xml “fn:parse-xml” types `Type: enum(\"all\", \"none\", \"conditional\")', so XPTY0004; David 2026-10-19: draft's enum")
    ("+FO-EXAMPLES-CORPUS-BEHIND-DRAFT-BOOKINGS+"
     "corpus behind the 13 October 2026 draft: each is an older text of an F&O 4.0 example (array:members and array:of-members over JNodes since PR 2814, matching-segments `=> string()', regex groups records, map-to-element's plan key), and the draft's own example gives the draft's result")
    ("+ASSERT-XML-WHITESPACE-BOOKINGS+"
     "the expected assert-xml fragment holds whitespace text between its elements, which a sequence of elements cannot produce, compared byte for byte (QT3 catalog-schema.xsd); the engine's order is the draft's, as app/Walmsley d1e74610")
    ("+ITEM-TYPE-DECL-CORPUS-VS-DRAFT-BOOKINGS+"
     "corpus vs draft: a group by type declaration is an instance test by spec:xquery-40#id-group-by “Group By Clause” (`not an instance of the specified type' is XPTY0004), not a coercion, and xs:integer 0 is no xs:long")
    ("+ITEM-TYPE-SCHEMA-CLASH-BOOKINGS+"
     "XQST0146 against an imported schema's atomic type is not raised: the schema is imported at evaluation, after the item types are expanded, and the clash is the constructor function's XQST0034")
    ("+KEYWORDS-FUNCTION-NOT-BUILT-BOOKINGS+"
     "fn:location and fn:invisible-xml are in the F&O 4.0 draft of 13 October 2026 and not built, so the call is XPST0017 before a keyword is matched")
    ("+XPATH-LITERAL-CHARACTER-REFERENCE-BOOKINGS+"
     "corpus vs XPath 4.0: an XP40+ case writes an XML character reference in an XPath string literal, and spec:xpath-40#id-introduction “Introduction” says `XQuery expands predefined entity references and character references and XPath does not'; read as XQuery each passes, day2 item 06")
    ("+HTML-PARSER-TEMPLATE-MODE-BOOKINGS+"
     "the tree needs the template insertion mode of HTML Standard §13.2.6.4.4, which cl-html5-parser lacks; adding it over the library also needs template in the library's scope boundaries and its reset of the insertion mode, closed functions there, so it waits for a parser of our own, day2 item 07")
    ("+HTML-CORPUS-COMMENT-DASHES-BOOKINGS+"
     "corpus: the HTML comment holds `--', which an XML comment cannot, so the result file writes `- -' and no faithful parse equals it, QI3 2026-10-18")
    ("+DOC-XSD-VALIDATION-ERROR-CODE-BOOKINGS+"
     "corpus vs draft: an invalid document under fn:doc's xsd-validation expects FODC0002, and spec:fn-40#func-doc “fn:doc” says `A dynamic error is raised [err:FODC0014] if XSD validation is carried out during XML parsing, and the supplied content is not valid against the relevant XSD schema', the code parse-xml-434 expects, day3 item 03")
    ("+SELECT-WITH-CONTENT-CODE-BOOKINGS+"
     "corpus vs draft: select and content on xsl:when or xsl:otherwise expect XTSE0010, where the XSLT 4.0 draft's list says `[ERR XTSE3185] For the elements xsl:sequence, xsl:on-empty, xsl:on-non-empty, xsl:when, xsl:otherwise, … it is a static error if the select attribute is present and the instruction has children other than xsl:fallback', day5 item 01")
    ("+MODE-RESULT-TYPE-CODE-BOOKINGS+"
     "corpus vs draft: a result the mode's as= refuses expects XPTY0004, where spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode” says `a type error [see ERR XTTE0505] is raised if the result of the template rule cannot be coerced to a value of type T', day5 item 01")
    ("+MODE-RESULT-TYPE-ATOMIZED-BOOKINGS+"
     "corpus vs draft: the built-in deep-copy's element is atomized and its untypedAtomic cast to the mode's xs:integer by spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” (`J is atomized to produce a sequence of atomic items'), so the coercion the corpus expects to fail succeeds, day5 item 01")
    ("+ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+"
     "corpus behind the draft: an earlier array:members / array:of-members member shape {'value': V}, where F&O 4.0 #func-array-members says `The members of the array are delivered as a sequence of JNodes' and array:of-members takes `$input as jnode()*' (PR 2814); David 2026-10-17: follow the draft, day5 item 01")
    ("+KEY-ATOMIC-EQUAL-BOOKINGS+"
     "corpus vs draft: key() is expected to compare keys by eq (a decimal finding the double nearest it, NaN finding nothing), where spec:xslt-40#func-key “fn:key” compares them by atomic-equal (`when comparing an xs:double value to an xs:decimal, they must now be exactly numerically equal'; NaN is equal to NaN); David 2026-12-15: follow the draft")
    ("+XSLT40-MISSING-SCHEMA-FILE-BOOKINGS+"
     "corpus: the environment names a schema document the corpus does not ship (schema087.xsd, schema171a.xsd: in neither the XSLT 4.0 nor the XSLT 3.0 suite), so no processor can load it, internal record of 2026-10-26 S2")
    ("+QT4-MATERIALIZATION-LIMIT-BOOKINGS+"
     "spec-correct: a fold over 10^8 items meets this engine's 10,000,000-item limit, which spec:xpath-40#id-kinds-of-errors “Kinds of Errors” provides for (`limitations may exist on the maximum numbers or sizes of various objects' … `An error must be raised if such a limitation is exceeded [err:XPDY0130]'), internal record of 2026-10-27 S4")
    ("+BUILTIN-RECORD-NO-CONSTRUCTOR-BOOKINGS+"
     "spec-correct: the case calls fn:sort-key-record or fn:array-sort-key-record as a constructor, where F&O 4.0 C Built-in nominal record types (the draft of 28 October 2026, fn-40@2026-10-28) says `These built-in nominal record types do not have an associated constructor function' (Issue 2740) and `A function that expects one of these records also accepts a map', internal record of 2026-10-27 S5")
    ("+PSVI-ELEMENT-STRING-VALUE-BOOKINGS+"
     "spec-correct: the case expects a validated xs:NCName element's string value to keep the white space written, where spec:xdm-40#const-psvi-element “Construction from a PSVI” says `If the element has a simple type or a complex type with simple content: its string-value is the [schema normalized value] of the node', internal record of 2026-12-05 (decision of 2026-12-04)")
    ("+QNAME-LITERAL-WHITESPACE-BOOKINGS+"
     "spec-correct: whitespace between `#' and a QName literal's name, where spec:xquery-40#id-qname-literals “QName Literals” says `No whitespace or comment is permitted between the # character and the EQName', internal record of 2026-10-27 S9")
    ("+DOUBLE-TO-DECIMAL-CAST-BOOKINGS+"
     "spec-correct: a NaN or infinite xs:double coerced to xs:decimal, where spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” says `J is cast to type R' for xs:double to xs:decimal, the cast raises FOCA0002 (F&O 4.0: `when casting to decimal, if the supplied value is NaN or Infinity'), and a choice type moves on only after a type error, internal record of 2026-10-28 S4")
    ("+QUANTIFIED-ITEM-COERCION-BOOKINGS+"
     "spec-correct: a quantified binding `$a as xs:integer in [1, 2]' expected to range over the array's members, where spec:xpath-40#id-quantified-expressions “Quantified Expressions” says `the supplied value for the variable is converted to the required type', the value being one item, the array, whose two members xs:integer refuses, internal record of 2026-10-28 S8")
    ("+XQUERY-ENTITY-IN-SHARED-CASE-BOOKINGS+"
     "corpus: a set both languages run expects XQuery's expansion of `&amp;' in a string literal, where spec:xpath-40#id-introduction “Introduction” says `the value of the string literal \"&amp;\" is & in XQuery, and &amp; in XPath', internal record of 2026-10-28 S11")
    ("+DOC-OPTION-VALUE-FODC0008-BOOKINGS+"
     "corpus vs draft: xsd-validation is `Type: xs:string', and spec:fn-40#func-doc “fn:doc” makes a value outside the permitted ones FODC0008, which fn:doc-available raises `Like any other function' (spec:fn-40#func-doc-available “fn:doc-available”), internal record of 2026-10-29 S7")
    ("+ELEMENT-TO-MAP-NILLED-MARKER-BOOKINGS+"
     "corpus behind the draft: spec:fn-40#id-record-layout “Layout: Record” gives a nilled element `the additional entry \"#content\": #fn:null', not the empty sequence, internal record of 2026-10-29 S8")
    ("+UCA-TAILORING-FALLBACK-BOOKINGS+"
     "spec-correct: UCA lang=se with fallback=yes, which spec:fn-40#uca-collations “The Unicode Collation Algorithm” lets the processor meet with `the available collation that most closely reflects the user's intentions' (the root collation here), and the case's own note allows other results, internal record of 2026-10-29 S11")
    ("+ERR-LOCATION-NOT-AVAILABLE-BOOKINGS+"
     "spec-correct: spec:xquery-40#id-try-catch “Try/Catch Expressions” gives $err:line-number and $err:module `or the empty sequence if the information is not available', internal record of 2026-10-29 S13")
    ("+SCHEMA-IMPORT-NO-HINT-XQST0059-BOOKINGS+"
     "spec-correct: no location hint dereferences, and spec:xquery-40#id-schema-import “Schema Import” makes the import XQST0059; XQST0070 is for a prefix xml or xmlns, internal record of 2026-10-29 S12")
    ("+ANY-OF-SEVERAL-ERRORS-BOOKINGS+"
     "spec-correct: the query holds more than one error and spec:xquery-40#id-kinds-of-errors “Kinds of Errors” says `any non-empty subset of these errors may be reported' (instanceof117 as its QT3 twin; XPTY0019_3a's mixed path step is spec:xpath-40#id-path-operator “Path Operator (/)”'s XPTY0018), internal record of 2026-10-29 S9")
    ("+CAPTURED-CONTEXT-ERROR-ON-CALL-BOOKINGS+"
     "spec-correct: the query never calls the function item, and spec:xpath-40#id-named-function-ref “Named Function References” says `Errors caused by the captured context are raised when the function item is called; a processor may raise them earlier' (Issue 2936), internal record of 2026-10-29 S9")
    ("+KEYWORD-PLACEHOLDER-SIGNATURE-BEHIND-DRAFT-BOOKINGS+"
     "corpus behind the draft: an all-placeholder partial application is named (spec:xpath-40#id-partial-function-application “Partial Function Application”) and so typed by F&O 4.0's signature, which for array:members, array:of-members (jnode()*, PR 2814), fn:jtree (`as jnode(())') and fn:xsd-validator (`as fn(…) as fn:validation-result-record?') is not the asserted older one, internal record of 2026-10-29 S2")
    ("+CATALOG-SELF-AUDIT-BOOKINGS+"
     "corpus: an audit of the catalogue's own metadata that the pinned catalogue fails (Catalog011: 129 of 152 changes under five tests, counted outside the engine) or that cannot pass (Catalog014 asserts an element empty), internal record of 2026-10-29 S14")
    ("+JTREE-ANY-INPUT-BOOKINGS+"
     "corpus behind the draft: spec:fn-40#func-jtree “fn:jtree” declares `fn:jtree( $input as item()* ) as jnode(())', `Generalized to accept any value as input' (Issue 2825 PR 2840), and its root JNode's jvalue is $input itself, where the case expects an XPTY0004 or the inner array, internal record of 2026-10-27 S12")
    ("+ITEM-TYPE-ERROR-CODE-BOOKINGS+"
     "corpus vs draft on the code: SXTA0001 is Saxon's, where an unresolved item-type reference is XPath 4.0's XPST0051 and a circular one XSLT 4.0's `[ERR XTSE4035] It is a static error for an item type named N to contain in its as attribute a reference to N'; a field named twice is spec:xpath-40#id-simple-record-types “Simple Record Types”'s `The names of the fields in a record type must be distinct [err:XPST0021]', not XPST0003, internal record of 2026-10-26 S3")
    ("+RECORD-SYNTAX-BEHIND-DRAFT-BOOKINGS+"
     "corpus behind the draft: type(N) as an item type, and an optional field `d? as T', neither of which the tracked XPath 4.0 has (spec:xpath-40@2026-10-28#id-simple-record-types “Simple Record Types”: `FieldDeclaration ::= FieldName (\"as\" SequenceType)?'), internal record of 2026-10-26 S3")
    ("+DEEP-EQUAL-DRAFT-READING-BOOKINGS+"
     "corpus vs draft on fn:deep-equal (spec:fn-40#func-deep-equal “fn:deep-equal”): normalization-form is `Type: xs:string' and `as for the corresponding argument of fn:normalize-unicode', so 'KFC' is FOCH0003; with type-variety false a simple-content element meets a complex-content copy, and the element rule's content conditions (`Both element nodes are annotated as having simple content' or both complex) leave them unequal, internal record of 2026-10-26 S4")
    ("+JTREE-ANY-VALUE-BOOKINGS+"
     "corpus behind the draft: fn:jtree is `Generalized to accept any value as input' (PR 2840) and `returns a root JNode whose ·jvalue· property is $input', so jtree of a JNode wraps it, internal record of 2026-10-26 S4")
    ("+SEQUENCE-JNODE-CORPUS-BEHIND-BOOKINGS+"
     "corpus behind the tracked XDM 4.0: spec:xdm-40#id-JNodes “JNodes” says `A Sequence JNode is a JNode whose ·jvalue· is a sequence containing two or more items' with `one child JNode for each item J in the sequence', keyed by its 1-based position, where the case expects the earlier model (a multi-item jvalue with no children of its own, its arrays' members flattened into it); David 2026-11-11: decisions of 2026-11-11 and 2026-11-11, internal record of 2026-11-11")
    ("+RECORD-MODEL-20261028-BOOKINGS+"
     "corpus behind the draft of 28 October 2026 on records: spec:xpath-40#id-simple-record-types “Simple Record Types” says `A map M matches a simple record type T if and only if the following conditions are satisfied' and `record(*) matches any record: that is, any map with a type annotation identifying it as an instance of a labeled record type', and spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” `If R is a simple record type, and J is a map, then J is converted to a map N' (J's order, no label, so no absent-field error), where the case expects 13 October's record model; David 2026-11-06: follow the draft, internal record of 2026-11-06 S4")
    ("+TRANSFORM-PROCESSOR-VERSION-BOOKINGS+"
     "fn:transform asks for an XSLT 4.0 processor (xslt-version 4.0) and the stylesheet's own version is lower; spec:fn-40#func-transform “fn:transform”: `the processor follows the rules of that version of the XSLT specification', backwards or forwards compatibility mode included, and this engine honours the stylesheet's version, David 2026-10-14, internal record of 2026-10-26 S6")
    ("+QT4-ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+"
     "corpus behind the draft: an earlier array:members / array:of-members member shape {'value': V}, where F&O 4.0 #func-array-members says `The members of the array are delivered as a sequence of JNodes' and array:of-members takes `$input as jnode()*' (PR 2814); David 2026-10-17: follow the draft, internal record of 2026-10-26 S7")
    ("+VARIABLE-CYCLE-XQDY0054-BOOKINGS+"
     "corpus vs draft: a variable that depends on itself, the case accepting 1 or XQST0054, where XQuery 4.0 defines no XQST0054 and spec:xquery-40#id-variable-declarations “Variable Declaration” says `If it is discovered, during static analysis or during dynamic evaluation, that such a cycle exists, error [err:XQDY0054] must be raised', internal record of 2026-10-26 S9")
    ("+SUPPORTS-STREAMING-NO-BOOKINGS+"
     "supports-streaming answers \"no\" until the streaming census meets done, David 2026-10-21, as XSLT 3.0's system-property-012, internal record of 2026-10-26 S10")
    ("+BUILT-IN-RECORD-CONSTRUCTOR-BOOKINGS+"
     "corpus behind the draft: the case calls (or, in fn/dateTime-record, tests) the constructor function of a built-in record type, where F&O 4.0 Appendix C (the draft of 28 October 2026, fn-40@2026-10-28) says `These built-in nominal record types do not have an associated constructor function' [Issue 2740], so XPST0017; a map is coerced to the record instead, and with each call rewritten as its map fn/build-dateTime passes 91 of 91, day5 item 02")
    ("+XSD-VALIDATOR-CORPUS-VS-DRAFT-BOOKINGS+"
     "corpus vs draft on fn:xsd-validator: return-error-details is `Default: false', a strict root is valid by its xsi:type (spec:fn-40#xsd-validation “XSD validation”), the validator's argument is (document-node(*) | element() | attribute())? so two element children are XPTY0004 and an attribute is validated, and xs:QName's unbound prefix is FONS0004; each row names its sentence, day5 item 02")
    ("+CAST-SEQUENCE-TARGET-CORPUS-VS-DRAFT-BOOKINGS+"
     "corpus vs draft: a cast or castable target ending in * or + or written item(), where spec:xquery-40#id-cast “Cast” has `CastTarget ::= (TypeName | ChoiceItemType | EnumerationType | ArrayType | MapType | RecordType) \"?\"?' and spec:xquery-40#casting-to-sequence-type “Casting to a Sequence Type” `There is no specific expression that casts an input value to a sequence type', so XPST0003; afl-q4c Q2b")
    ("+GNODE-SPELLING-BOOKINGS+"
     "corpus vs draft: the case writes the item type gnode(), where spec:xpath-40#id-generalized-node-types “Generalized Node Types” says `GNodeType ::= \"node\" \"(\" \")\"' (`The type node() is equivalent to the choice type jnode() | xnode()'), so XPST0003, or XPST0017 for a gnode() step; with gnode() read as node() all 16 pass; David 2026-10-14: book them by name, day6 item 03")
    ;; the XQuery Update Facility, measured on (the x86-64 Linux machine day12 item 01, 2026-10-23)
    ("+XQUF-10-CATEGORY-RULE-BOOKINGS+"
     "the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record of 2026-11-15 S2)")
    ;; +XQUF-REVALIDATION-MODE-BOOKINGS+ removed by internal record of 2026-11-23: the
    ;; processor supports revalidation strict and lax
    ("+XQUF-SCHEMA-TYPED-BOOKINGS+"
     "the insertion sequence copies an IDREF attribute under construction strip, and the piece builder keeps is-idrefs through every strip (XSLT 3.0 §25.4's rule) where XQuery 3.1 §3.9.1.3 sets it false")
    ("+XQUF-FILE-WRITE-TRUST-BOOKINGS+"
     "fn:put must write a file, and the gate grants no file-write trust (XQUF 3.0 §8.1.12: `The external effects of upd:put are implementation-defined')")
    ("+EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+"
     "corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1")
    ("+EXPATH-FILE-40-FALLBACK-ARITY-BOOKINGS+"
     "corpus behind the draft: the case calls file:read-text or file:read-text-lines with three arguments, an earlier draft's $fallback parameter, where the EXPath File 4.0 draft of 22 October 2026 declares two ($file, $options) and says `The $fallback parameter has been integrated into the options map' (PR 2510), so XPST0017; upstream qt4tests writes them as option maps, intel-e40 X2")
    ("+XQUF-ANYURI-LEXICAL-BOOKINGS+"
     "the case expects FOUP0002 for a string XSD 1.1 Part 2 §3.3.17.2 puts in xs:anyURI's lexical space (every sequence of characters matching Char)")
    ("+XML11-REPERTOIRE-CORPUS-BEHIND-BOOKINGS+"
     "corpus behind the text: the case expects a C0 control refused under 4.0, where spec:xdm-40#xml-and-xsd-versions “XML and XSD Versions” says `Implementations are now required to accept all characters allowed by XML 1.1'; upstream qt4tests restricts or rewrites these (`XML 1.1 repertoire is mandatory', 2026-09-08), internal record of 2026-11-14 S2")
    ;; qt4tests 69636709 (internal record of 2026-11-15 S2, decision of 2026-11-09): written for drafts
    ;; after the ones of 28 October 2026. The fn:update table is EMPTY since
    ;; internal record of 2026-11-15 S2 (the engine takes the actions map of the F&O 4.0 draft
    ;; of 11 November 2026); the other two were re-judged by internal record of 2026-11-15 S2
    ;; against the drafts of 11 November 2026, which have both, and renamed
    ("+FN-UPDATE-ACTIONS-AHEAD-OF-TRACKED-BOOKINGS+"
     "corpus ahead of the draft of 28 October 2026: the case calls fn:update with an actions map, which spec:fn-40@2026-10-28#func-update “fn:update” did not have (`$replacement as item()* := ()'), internal record of 2026-11-15 S2; empty since internal record of 2026-11-15 S2")
    ("+COERCE-EXPR-GAP-BOOKINGS+"
     "not built: `E coerce as T', spec:xpath-40#id-coerce “Coerce” (Issue 3043) of the XPath 4.0 and XQuery 4.0 drafts of 11 November 2026, where this engine's grammars were held at 28 October 2026, so XPST0003, internal record of 2026-11-15 S2; empty since internal record of 2026-11-16 S2, which built it")
    ("+RECORD-DECLARATION-20261111-GAP-BOOKINGS+"
     "not built: the XQuery 4.0 draft of 11 November 2026's record declarations — `extends' (spec:xquery-40#id-record-extension “Extending Labeled Record Types”, XQST0155), `where' (spec:xquery-40#id-integrity-constraints “Integrity Constraints”), the %fixed modifier, and #2567's labeled record subtyping (spec:xpath-40#id-item-subtype-labeled-records “Subtyping of Labeled Record Types”), internal record of 2026-11-15 S2; since internal record of 2026-11-16 S2 the grammars are the 11 November drafts' and %fixed is read; empty since internal record of 2026-11-16 S2, which built `extends', `where' and the subtyping")
    ("+XQUERY-RAW-C1-CONTROL-BOOKINGS+"
     "the case holds a raw C1 control in XQuery text under 4.0 and expects it read as a character, where spec:xquery-40#extra-grammatical-constraints “Extra-grammatical Constraints” says control characters are permitted `only if written as character references' and `It is RECOMMENDED that implementations should follow the XML 1.1 rules in this respect'; this engine takes the RECOMMENDED and not the MAY, David 2026-11-15, decision of 2026-11-14, internal record of 2026-11-15 S2"))
  "Named booking tables, each (SYMBOL-NAME WORDS): SYMBOL-NAME names a list
   in the test package whose rows begin (SET CASE …); WORDS says why those
   cases fail. A set's clause is `K of them SYMBOL-NAME (WORDS)'. WORDS
   holds no `. ': it would read as the end of the generated clauses
   before a wholly re-booked reason (%REBOOK-HAND-PART).")

(defparameter *rebook-symptom-kinds*
  '("an error the case expects is not raised" "another error raised"
    "a function does not resolve" "syntax refused" "a wrong answer"
    "a static error raised" "a dynamic error raised" "other")
  "Every kind GATE-40-SYMPTOM-KIND (test/gate-40.lisp) prints. A reason's
   clause `K KIND' is generated, re-derived from the measurement on every
   re-booking, so it is never hand text (%REBOOK-HAND-PART); a kind added
   there and not here would be carried as hand text and printed twice.")

(defun %rebook-generated-end (reason)
  "The position in REASON just after its generated clauses, or NIL when it
   has no generated prefix. The clauses, as GATE-40-REASON writes them:
   `N failing when booked (STAMP): ', then `; '-separated, each a symptom
   kind `K KIND' (*REBOOK-SYMPTOM-KINDS*) or a named table's `K of them
   +…-BOOKINGS+ (WORDS)' — its current words, else (words since edited) to
   its balanced closing parenthesis."
  (let* ((len (length reason))
         (pre " failing when booked (")
         (d (position-if-not #'digit-char-p reason))
         (stamp (and d (plusp d) (<= (+ d (length pre)) len)
                     (string= pre reason :start2 d :end2 (+ d (length pre)))
                     (search "): " reason :start2 d))))
    (labels ((clause-end (p)
               (let ((d (position-if-not #'digit-char-p reason :start p))
                     (of "of them +"))
                 (when (and d (> d p) (< d len) (char= (char reason d) #\Space))
                   (let ((q (1+ d)))
                     (or (loop for k in *rebook-symptom-kinds*
                               for e = (+ q (length k))
                               when (and (<= e len) (string= k reason :start2 q :end2 e)
                                         (or (= e len) (member (char reason e) '(#\; #\.))))
                                 return e)
                         (when (and (<= (+ q (length of)) len)
                                    (string= of reason :start2 q :end2 (+ q (length of))))
                           (or (loop for (name words) in *rebook-named-bookings*
                                     for clause = (format nil "of them ~a (~a)" name words)
                                     for e = (+ q (length clause))
                                     when (and (<= e len) (string= clause reason :start2 q :end2 e))
                                       return e)
                               (let ((open (search "+ (" reason :start2 (+ q (length of)))))
                                 (when open
                                   (loop with depth = 0
                                         for i from (+ open 2) below len
                                         do (case (char reason i)
                                              (#\( (incf depth))
                                              (#\) (decf depth)
                                               (when (zerop depth) (return (1+ i))))))))))))))))
      (when stamp
        (let ((at (+ stamp 3)) (end (+ stamp 3)))
          (loop for e = (clause-end at)
                while e
                do (setf end e)
                   (if (and (<= (+ e 2) len) (string= "; " reason :start2 e :end2 (+ e 2)))
                       (setf at (+ e 2))
                       (return)))
          end)))))

(defun %rebook-hand-part (reason)
  "The hand-written part of REASON — every clause a re-booking would not
   write again, verbatim — or NIL. A wholly hand-written reason (`… failing
   when re-booked …'), from its own opening count: the generated clauses an
   earlier run prefixed to it end at its last `. ' or `; ' before it. A
   generated reason, whatever follows its generated clauses
   (%REBOOK-GENERATED-END) after their `; ' or `. ', in any form: a `Hand
   (…)' segment, the older `fn-transform-27 moved' clause, fn/matches.xml's
   dated history clauses (internal record of 2026-11-23's fifth finding; until internal record of 2026-11-25 only
   the first two forms were carried, and four qt4 rows lost theirs). \"clean\"
   has none; any other reason is hand-written whole."
  (cond ((null reason) nil)
        ((search "failing when re-booked" reason)
         (let* ((k (search "failing when re-booked" reason))
                (dot (max (or (search ". " reason :end2 k :from-end t) -1)
                          (or (search "; " reason :end2 k :from-end t) -1))))
           (subseq reason (if (>= dot 0) (+ dot 2) 0))))
        ((string= reason "clean") nil)
        (t
         (let ((end (%rebook-generated-end reason)))
           (cond ((null end) reason)
                 (t (let ((start (if (and (<= (+ end 2) (length reason))
                                          (member (subseq reason end (+ end 2)) '("; " ". ") :test #'string=))
                                     (+ end 2)
                                     end)))
                      (and (< start (length reason)) (subseq reason start)))))))))

(defun %rebook-named-clauses (set cases)
  "The named booking tables' clauses for SET's failing CASES, joined by `; ',
   or NIL."
  (let ((clauses
          (loop for (name words) in *rebook-named-bookings*
                for table = (symbol-value (find-symbol name '#:cl-xml-vocabularies/test))
                for k = (count-if (lambda (c)
                                    (find-if (lambda (b) (and (string= (first b) set) (string= (second b) c)))
                                             table))
                                  cases)
                when (plusp k) collect (format nil "~D of them ~a (~a)" k name words))))
    (and clauses (format nil "~{~a~^; ~}" clauses))))

(defun %rebook-read (text)
  "The form TEXT prints, read as READ-GATE-40-BOOKING reads a ledger: a
   whole ledger, or one row of one (%REBOOK-ROWS)."
  (let ((*package* (find-package '#:cl-xml-vocabularies/test)) (*read-eval* nil))
    (read-from-string text)))

(defun %rebook-restore-hand-reasons (path)
  "Take the generated prefix off every wholly hand-written reason in the
   ledger at PATH again, so each reads exactly as written. Returns the sets
   restored."
  (let* ((text (uiop:read-file-string path :external-format :utf-8))
         (restored '()))
    (dolist (row (getf (%rebook-read text) :sets))
      (let* ((r (getf (rest row) :reason))
             (hand (and r (search "failing when re-booked" r) (%rebook-hand-part r))))
        (when (and hand (string/= hand r))
          (let ((at (search (prin1-to-string r) text)))
            (assert at () "reason of ~a not found as printed" (first row))
            (setf text (concatenate 'string (subseq text 0 at) (prin1-to-string hand)
                                    (subseq text (+ at (length (prin1-to-string r))))))
            (push (first row) restored)))))
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    (nreverse restored)))

(defun %rebook-count-mismatches (rows)
  "Each row of ROWS (a booking's :sets) whose wholly hand-written reason —
   `N failing when re-booked …' (%REBOOK-HAND-PART) — counts N failing
   cases where the row books another number, as (SET N BOOKED). The
   re-booker restores such a reason verbatim, so the count it states drifts
   from the row as cases are fixed or booked by name: four XSLT 4.0 rows
   said 12, 9, 11 and 3 where they booked 4, 8, 8 and 2 (internal record of 2026-11-09, review
   H3). A mismatch is FLAGGED, never repaired: the text is a person's, and
   only a person can say what the remaining cases are."
  (loop for row in rows
        for reason = (getf (rest row) :reason)
        for hand = (and reason (search "failing when re-booked" reason) (%rebook-hand-part reason))
        for n = (and hand (parse-integer hand :junk-allowed t))
        for booked = (length (getf (rest row) :fail))
        when (and n (/= n booked))
          collect (list (first row) n booked)))

(defun %rebook-rows (text)
  "TEXT, a ledger as WRITE-GATE-40-BOOKING prints it, as (VALUES HEADER
   ROWS TRAILER): HEADER to the newline before the first row, ROWS an alist
   (SET . ROW-TEXT) in order, each row from its `  (\"' line to the newline
   before the next, and TRAILER the closing `))' line."
  (let* ((mark (format nil "~%  (\""))
         (starts (loop for i = (search mark text) then (search mark text :start2 (1+ i))
                       while i collect (1+ i)))
         (tail (- (length text) 3)))
    (if (null starts)
        (values text '() "")
        (values (subseq text 0 (first starts))
                (loop for (s e) on starts
                      collect (cons (let ((*read-eval* nil)) (read-from-string text t nil :start (+ s 3)))
                                    (subseq text s (if e (1- e) tail))))
                (subseq text tail)))))

(defun %rebook-same-booking-p (old new)
  "Whether two printed rows of one set book the same: the same failing
   cases (as a set), the same skip ceiling, the same :unstable cases."
  (let ((a (rest (%rebook-read old))) (b (rest (%rebook-read new))))
    (and (null (set-exclusive-or (getf a :fail) (getf b :fail) :test #'string=))
         (eql (getf a :skip 0) (getf b :skip 0))
         (null (set-exclusive-or (getf a :unstable) (getf b :unstable) :test #'string=)))))

(defun %rebook-clean-with-hand (new old)
  "NEW, a re-booked row's text, keeping the hand text of OLD, the row it
   replaces, when NEW goes clean: GATE-40-REASON writes a set with no
   failing case \"clean\" and drops every further clause, so the reason is
   written `clean; HAND' (%REBOOK-HAND-PART of OLD's reason), which
   %REASON-FORM (test/cause-classes.lisp) reads as clean. Otherwise NEW."
  (let ((hand (%rebook-hand-part (getf (rest (%rebook-read old)) :reason)))
        (at (search "   :reason \"clean\")" new :from-end t)))
    (if (and hand at (equal (getf (rest (%rebook-read new)) :reason) "clean"))
        (format nil "~a   :reason ~s)" (subseq new 0 at) (format nil "clean; ~a" hand))
        new)))

(defun %rebook-splice (old new outcomes)
  "The ledger to write, from NEW, as WRITE-GATE-40-BOOKING printed it for
   OUTCOMES, and OLD, the text it replaces (NIL: none, so NEW). OLD's text
   is kept wherever the measurement moved nothing, byte for byte: its
   header, and every row whose booking is unchanged
   (%REBOOK-SAME-BOOKING-P), whatever its reason says; a set that errored,
   which NEW prints no row for, keeps its old row. Only a row whose booking
   changed is NEW's — re-stamped, its old hand text carried
   (%REBOOK-HAND-PART, %REBOOK-CLEAN-WITH-HAND). Rows follow OUTCOMES, the
   catalogue's order; an old row whose set left the catalogue goes. So a
   re-booking that moves nothing leaves the file byte-identical (internal record of 2026-11-25,
   decision of 2026-11-23)."
  (if (null old)
      new
      (multiple-value-bind (old-header old-rows) (%rebook-rows old)
        (multiple-value-bind (new-header new-rows trailer) (%rebook-rows new)
          (declare (ignore new-header))
          (with-output-to-string (s)
            (write-string old-header s)
            (let ((first t))
              (dolist (entry outcomes)
                (let* ((o (cdr (assoc (car entry) old-rows :test #'string=)))
                       (n (cdr (assoc (car entry) new-rows :test #'string=)))
                       (text (cond ((and o (or (null n) (%rebook-same-booking-p o n))) o)
                                   ((and o n) (%rebook-clean-with-hand n o))
                                   (t n))))
                  (when text
                    (unless first (terpri s))
                    (setf first nil)
                    (write-string text s)))))
            (write-string trailer s))))))

(defun %rebook-write (file outcomes descs
                      &key (path (asdf:system-relative-pathname :cl-xml-vocabularies (format nil "test/~a" file))))
  "Write the ledger at PATH (test/FILE) for OUTCOMES, the measurement, and
   DESCS, its failure messages, as REBOOK-GATE-40 does after measuring:
   printed by WRITE-GATE-40-BOOKING with the old ledger's :unstable rows and
   each set's named clauses and hand text (%REBOOK-NAMED-CLAUSES,
   %REBOOK-HAND-PART), its wholly hand-written reasons put back
   (%REBOOK-RESTORE-HAND-REASONS), then spliced into the old text
   (%REBOOK-SPLICE). Stamped with +GATE-40-MEASURED+. Returns the sets whose
   wholly hand-written reason was put back."
  (let* ((old-text (and (probe-file path) (uiop:read-file-string path :external-format :utf-8)))
         (old (if old-text (%rebook-read old-text) (list :sets nil)))
         (rows (getf old :sets))
         (unstable (loop for row in rows
                         when (getf (rest row) :unstable)
                           collect (cons (first row) (getf (rest row) :unstable)))))
    (write-gate-40-booking
     file (getf old :corpus) outcomes descs :unstable unstable :path path
     :extra-reason
     (lambda (set cases)
       (let ((named (%rebook-named-clauses set cases))
             (hand (%rebook-hand-part (getf (rest (find set rows :key #'first :test #'string=)) :reason))))
         (cond ((and named hand) (format nil "~a. ~a" named hand))
               (t (or named hand))))))
    (let ((restored (%rebook-restore-hand-reasons path))
          (spliced (%rebook-splice old-text (uiop:read-file-string path :external-format :utf-8) outcomes)))
      (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string spliced o))
      restored)))

(defun rebook-gate-40 (corpus &key (measured (uiop:getenv "GATE40_MEASURED")))
  "Re-book CORPUS (:XSLT40 or :QT4) by measurement; see this file's header.
   Returns the new ledger's judgment (GATE-40-JUDGE's values, as a list)."
  (assert (and measured (plusp (length measured))) ()
          "rebook-gate-40: no :measured stamp (and $GATE40_MEASURED is unset)")
  (dolist (entry *rebook-named-bookings*)
    (assert (not (search ". " (second entry))) () "named booking ~a: its words hold `. '" (first entry)))
  (destructuring-bind (file label measure) (rest (assoc corpus *rebook-corpora*))
    (let* ((old (read-gate-40-booking file))
           (rows (getf old :sets))
           (descs (list nil))
           (outcomes (funcall measure :descs descs))
           (+gate-40-measured+ measured))
      (format t "~&REBOOK judge-before ~s~%" (multiple-value-list (gate-40-judge label old outcomes)))
      ;; Each skip ceiling is the MEASURED count (internal record of 2026-11-09, review H4).
      ;; Until 2026-11-09 the larger of booked and measured was kept, `the
      ;; gate runs on more than one host'; measured then: every integration
      ;; gate since 2026-11-01 ran on one host, and the drivers' skip
      ;; decisions read no host fact, so the ceilings only rose (27 QT4 and
      ;; 26 XSLT 4.0 cases of headroom). A lowered ceiling is printed.
      (dolist (entry outcomes)
        (let ((row (find (car entry) rows :key #'first :test #'string=)))
          (when (and row (not (eq (first (cdr entry)) :error))
                     (/= (getf (rest row) :skip 0) (getf (cdr entry) :skip 0)))
            (format t "~&REBOOK skip ceiling ~a: booked ~d, measured ~d — booked as measured~%"
                    (car entry) (getf (rest row) :skip 0) (getf (cdr entry) :skip 0)))))
      ;; only the rows whose booking moved are re-stamped (internal record of 2026-11-25)
      (dolist (set (%rebook-write file outcomes (car descs)))
        (format t "~&REBOOK hand reason restored ~a~%" set))
      ;; a restored hand reason whose count is not its row's (internal record of 2026-11-09)
      (dolist (m (%rebook-count-mismatches (getf (read-gate-40-booking file) :sets)))
        (destructuring-bind (set n booked) m
          (format t "~&REBOOK hand reason COUNT MISMATCH ~a: the reason says ~d failing, the row books ~d — rewrite it~%"
                  set n booked)))
      (let ((after (multiple-value-list (gate-40-judge label (read-gate-40-booking file) outcomes))))
        (format t "~&REBOOK judge-after ~s~%" after)
        after))))
