;;;; spec-codes.lisp — the W3C error codes this engine can raise,
;;;; declared as data.
;;;;
;;;; WHY THIS EXISTS
;;;;
;;;; The codes were already load-bearing before they were declared:
;;;; `xsl:try/catch` SELECTS on them, the XSLT30TS and QT3 drivers
;;;; ASSERT on them, and any second implementation (the Swift target)
;;;; has to agree with us about them. But they lived only as literals
;;;; at raise sites — 45 distinct codes scattered through src/, in two
;;;; different call shapes, with no way to ask the engine which codes
;;;; it can produce.
;;;;
;;;; That is the same class the assay named for values and contexts:
;;;; a rule with no single source. Here it had an extra wrinkle —
;;;; `eval-error`'s docstring described an untyped-to-typed migration
;;;; and said "until that migration is complete, both shapes coexist".
;;;; Nothing made it complete. A declared manifest plus a detector is
;;;; the forcing function that the note by itself was not.
;;;;
;;;; WHAT COUNTS AS DECLARED
;;;;
;;;; One row per code: the code, its family, and a one-line gloss,
;;;; then, for a code no W3C specification defines, `:source' and whose
;;;; it is (XTDE3086, the W3C XSLT 3.0 test suite's: decision of 2026-12-05,
;;;; SPEC-ERROR-CODE-SOURCE). The gloss is for humans and for generated
;;;; documentation; the code, family and source are what machines consume. Adding a raise site
;;;; with an undeclared code turns the gate RED
;;;; (tools/spec-code-conformance.lisp), which is the whole point —
;;;; the previous arrangement could not even tell you it had happened.

(in-package #:cl-xml-vocabularies/eval)

(defparameter +spec-error-codes+
  '(;; --- Functions & Operators -------------------------------------
    ("FOAR0001" :FO "Division by zero (exact-typed operands).")
    ("FOAR0002" :FO "Numeric operation overflow or underflow.")
    ("FOAY0001" :FO "Array index out of bounds.")
    ("FOAY0002" :FO "Negative array length requested.")
    ("FOAP0001" :FO "fn:apply supplied the wrong number of arguments.")
    ("FOCH0001" :FO "Codepoint not valid.")
    ;; WAS: "Invalid lexical value (fn:QName's second argument is a
    ;; lexical QName; a prefix also needs a namespace URI to bind it)."
    ;; That recorded one CALLER's use as the CODE's definition — the
    ;; only entry in this table that did — and while it stood, the
    ;; cast door's obligation to raise FOCA0002 was invisible: a table
    ;; saying FOCA0002 is a QName concern is a table in which
    ;; `xs:integer(xs:double('NaN'))` has nothing to look up. Found by
    ;; the 2026-08-28 cast-error-code census; 93 QT3 cases had been
    ;; failing on it.
    ;;
    ;; `spec-prose:audit-codes` could NOT have caught this, and the
    ;; reason generalises: it ranks glosses by keyword overlap with the
    ;; spec's own sentence, and F&O's summary for FOCA0002 ALSO names
    ;; fn:QName — so the narrowed gloss scored BETTER than a correct
    ;; general one would. A description narrowed toward the consumer
    ;; the spec's summary happens to mention is invisible to overlap.
    ("FOCA0002" :FO "Invalid lexical value: a value has the lexical form of neither a QName nor a URI where one is required (fn:QName, fn:resolve-QName), OR a float/double NaN/INF/-INF is cast to xs:decimal or to the xs:integer family (F&O 18.1.2.3, 18.1.2.4).")
    ;; FOCA0001 ("input value too large for decimal") and FOCA0003
    ;; ("… for integer") are DELIBERATELY ABSENT, which is a
    ;; measurement rather than an oversight and is recorded because a
    ;; silent absence is the one thing an audit of this table cannot
    ;; check. Both are raised only "if the supplied value exceeds the
    ;; IMPLEMENTATION-DEFINED limits for the data type", and this
    ;; engine declares no such limit for either: xs:decimal is a
    ;; rational and xs:integer a bignum. There is no finite xs:double
    ;; large enough to exceed them, and one that overflows to INF is
    ;; the FOCA0002 rule above, not this one — confirmed against
    ;; SaxonC on 2026-08-28, which answers FOCA0002 (not FOCA0001) for
    ;; `xs:decimal(xs:double('1e400'))`. Declaring a code we cannot
    ;; raise would put a row in the manifest that no raise site can
    ;; ever justify. If a bounded numeric backend is ever added, these
    ;; two become owed on the same day.
    ;;
    ;; FOCA0006 (decimal precision) is likewise absent: F&O makes the
    ;; choice between rounding and erroring implementation-defined, and
    ;; this engine rounds.
    ("FOCA0005" :FO "NaN supplied as a float/double value in a context that forbids it.")
    ("FOCH0002" :FO "Unsupported collation.")
    ("FOCH0003" :FO "Unsupported normalization form.")
    ;; F&O 4.0 (afl-f4, 2026-10-11): fn:char's refusal, the draft's sentence.
    ("FOCH0005" :FO "Raised by fn:char if the supplied character name is not recognized, or if it represents a codepoint that is not a permitted character.")
    ;; F&O 4.0 fn:parse-integer's two refusals (afl-f4, 2026-10-11), the
    ;; draft's sentences
    ("FORG0011" :FO "Raised when the radix supplied to fn:parse-integer is not in the range 2 to 36.")
    ("FORG0012" :FO "Raised when the digits in the string supplied to fn:parse-integer are not in the range appropriate to the chosen radix.")
    ("FODC0001" :FO "No context document: fn:id, fn:idref or fn:element-with-id given a node whose tree's root is not a document node.")
    ("FODC0002" :FO "Error retrieving a resource.")
    ("FODC0005" :FO "Raised (optionally) by fn:doc and fn:doc-available if the argument is not a valid URI reference.")
    ("FODC0006" :FO "String passed to fn:parse-xml is not well-formed.")
    ;; F&O 4.0's XML-parsing options and fn:path's origin (afl-fl C4,
    ;; 2026-10-12), the draft's sentences
    ("FODC0008" :FO "Raised when the xsd-validation option to fn:parse-xml is supplied, and the value is not one of the permitted values; for example if the option type Q{U}NNN is used, and Q{U}NNN does not identify a type in the static context.")
    ("FODC0007" :FO "Raised by fn:parse-xml if DTD validation is requested and the supplied string has no DTD or is not valid against the DTD (and by fn:doc and fn:document likewise, F&O 4.0).")
    ;; and fn:doc's, the validate-after-parse of item 03 (2026-10-20)
    ("FODC0014" :FO "Raised by fn:parse-xml if XSD validation is requested and the XML document represented by the supplied string is not valid against the relevant XSD schema (and by fn:doc likewise, F&O 4.0).")
    ("FODC0013" :FO "Raised when the options supplied to functions such as fn:doc or fn:parse-xml request features that are not available, for example DTD validation or XInclude processing.")
    ;; F&O 4.0's trust-external refusal, the draft's sentence (AM3,
    ;; 2026-10-20: trust-external false by default under 4.0, issue #30)
    ("FODC0016" :FO "Raised by (for example) fn:doc and fn:parse-xml if external resources are required (such as external entities) and the trust-external option is not set to true.")
    ("FOPA0001" :FO "Raised by fn:path if the node supplied in the origin option is not an ancestor of the $node whose relative path is required.")
    ("FODF1280" :FO "Unknown decimal format name.")
    ;; spec:fn-40#func-format-number “fn:format-number”'s options map (afl-q5 Q5D, 2026-10-18)
    ("FODF1290" :FO "This error is raised if a decimal format value supplied to fn:format-number is not valid for the associated property, or if the properties of the decimal format resulting from a supplied map do not have distinct values (F&O 4.0).")
    ("FODF1310" :FO "Invalid fn:format-number picture string.")
    ("FODT0001" :FO "Overflow/underflow in date/time arithmetic.")
    ("FODT0002" :FO "Overflow/underflow in duration arithmetic.")
    ("FODT0003" :FO "Invalid timezone value.")
    ("FOER0000" :FO "Unidentified error (fn:error with no arguments).")
    ("FOFD1340" :FO "Invalid date/time formatting picture string.")
    ("FOFD1350" :FO "Component specifier not available in picture.")
    ("FOJS0001" :FO "JSON syntax error.")
    ("FOJS0003" :FO "Duplicate key in JSON, with duplicates=reject.")
    ("FOJS0005" :FO "Invalid option for a JSON function.")
    ("FOJS0006" :FO "Invalid XML representation of JSON.")
    ("FONS0004" :FO "No namespace binding found for prefix.")
    ("FONS0005" :FO "Base URI not defined in the static context.")
    ("FORG0001" :FO "Invalid value for cast or constructor.")
    ("FORG0002" :FO "Invalid argument to fn:resolve-uri.")
    ("FORG0003" :FO "fn:zero-or-one called with a sequence of more than one item.")
    ("FORG0004" :FO "fn:one-or-more called with an empty sequence.")
    ("FORG0005" :FO "fn:exactly-one called with a sequence of other than one item.")
    ("FORG0006" :FO "Effective boolean value undefined for this operand.")
    ;; Declared 2026-09-13, when fn:dateTime started raising it. The
    ;; sentence is F&O 3.1's own; `error-raise-sites-derived' already
    ;; recorded F&O 3.1 §9.3.1 as the raise site while the engine neither
    ;; declared nor raised the code.
    ("FORG0008" :FO "Raised by fn:dateTime if the two arguments both have timezones and the timezones are different.")
    ;; Declared 2026-10-03 with fn:parse-ietf-date (F&O 3.1 §9.9.1), its
    ;; only raiser; the gate's spec-code-conformance named it undeclared.
    ("FORG0010" :FO "Raised when the input to fn:parse-ietf-date does not match the prescribed grammar, or when it represents an invalid date/time such as 31 February.")
    ("FORX0001" :FO "Invalid regular-expression flags.")
    ("FORX0002" :FO "Invalid regular expression.")
    ("FORX0003" :FO "Regular expression matches the zero-length string.")
    ("FORX0004" :FO "Invalid replacement string.")
    ;; F&O 4.0 (the 15 September 2026 draft), the CSV functions; only
    ;; under the 4.0 switch.
    ("FOCV0001" :FO "CSV data does not conform to the required grammar (F&O 4.0).")
    ("FOCV0002" :FO "A CSV separator, quote character or comment marker is not one character, is a newline, or has two roles (F&O 4.0).")
    ("FOCV0004" :FO "A column name passed to a parsed CSV's get function is not in its column index (F&O 4.0).")
    ;; F&O 4.0's fn:update (the draft of 28 October 2026,
    ;; src/fn/fn40-update.lisp; internal record of 2026-11-04 S3), each its error list's gloss
    ("FOUP0003" :FO "Selected node does not belong to the supplied value (fn:update, F&O 4.0).")
    ("FOUP0004" :FO "Invalid replacement (fn:update, F&O 4.0).")
    ;; F&O 4.0 (the 15 September 2026 draft), the element-to-map family
    ;; (src/eval/fn40-element-map.lisp, 2026-10-12).
    ("FOJS0008" :FO "Cannot convert element to map: the selected layout is unsuitable for the element, or the plan makes it an error (F&O 4.0).")
    ("FOJS0009" :FO "Cannot convert map to element (F&O 4.0).")
    ("FOJS0010" :FO "Value not convertible to the type its conversion plan prescribes (F&O 4.0).")
    ;; F&O 4.0, fn:hash (src/fn/fn40-hash.lisp, 2026-10-12)
    ("FOHA0001" :FO "Unknown hash algorithm: not one the implementation supports (F&O 4.0).")
    ;; F&O 4.0's date/time additions (src/eval/fn40-datetime.lisp, 2026-10-12)
    ("FODT0004" :FO "No timezone data available for the given date/time and place (F&O 4.0, fn:civil-timezone).")
    ("FODT0005" :FO "Invalid combination of date/time fields (F&O 4.0, fn:build-dateTime).")
    ;; F&O 4.0, fn:xsd-validator (src/xquery/fn40-xsd-validator.lisp, 2026-10-14)
    ("FODC0015" :FO "Unable to compile schema for fn:xsd-validator (F&O 4.0).")
    ;; F&O 4.0, fn:parse-html (src/fn/fn40-html.lisp, 2026-10-14)
    ("FODC0011" :FO "String passed to fn:parse-html is not a well-formed HTML document (F&O 4.0).")
    ;; F&O 4.0 (the 15 September 2026 draft), raised by fn:parse-uri alone
    ;; and so only under the 4.0 switch.
    ("FOUR0001" :FO "A URI's authority has an open square bracket with no close square bracket (F&O 4.0).")
    ("FOUT1170" :FO "Cannot read a resource for fn:unparsed-text.")
    ("FOUT1190" :FO "Cannot decode resource content.")
    ("FOUT1200" :FO "A dynamic error is raised if $encoding is absent and the processor cannot infer the encoding using external information and the encoding is not UTF-8.")
    ("FOXX0001" :FO "Invalid options passed to a function.")

    ;; --- XPath -----------------------------------------------------
    ("XPDY0000" :XP "Dynamic error (unclassified).")
    ("XPDY0002" :XP "Context item is absent.")
    ("XPDY0050" :XP "Operand of `treat as` does not match the type.")
    ("XPDY0130" :XP "Implementation-defined limit exceeded.")
    ("XPST0003" :XP "Expression is not a valid instance of the grammar.")
    ;; Raised ONLY when this processor claims the optional Static
    ;; Typing Feature (XPath 3.1 §4.1) — src/eval/static-type.lisp, inert unless
    ;; *STATIC-TYPING-ENABLED*. The rule is one sentence: an inferred
    ;; static type of empty-sequence() for an expression other than ()
    ;; or data(()) is a static error.
    ("XPST0005" :XP "Inferred static type is empty-sequence() for an expression other than () or data(()).")
    ("XPST0008" :XP "Reference to an undeclared name (variable or type).")
    ("XPST0017" :XP "Function name and arity do not match any in-scope signature.")
    ("XPST0051" :XP "Unknown atomic type name in a sequence type.")
    ("XPST0080" :XP "Cast/castable target must not be xs:NOTATION, xs:anySimpleType or xs:anyAtomicType.")
    ("XPST0081" :XP "Namespace prefix cannot be resolved.")
    ;; XPath 4.0 (2026-10-12, T2): PARSER:TYPED-MAP-TYPE. The draft's
    ;; sentence as its appendix prints it (the production name it links
    ;; to, TypedMapType, is markup the text does not carry).
    ("XPST0152" :XP "It is a static error if a key type named in a TypedMapType is not a generalized atomic type.")
    ;; XPath 4.0 (2026-10-20, day item 01): PARSER:URI-QUALIFIED-NAME-PREFIX
    ("XPST0154" :XP "It is a static error if a URIQualifiedName includes a prefix but no URI.")
    ("XPST0021" :XP "It is a static error if two fields in a record declaration have the same name.")
    ("XPST0023" :XP "It is a static error if a recursive record type cannot be instantiated (typically because it contains a self-reference that is neither optional nor emptiable). Processors are not required to detect this error.")
    ("XQST0148" :XQ "It is a static error if an optional parameter in a function declaration is followed by a parameter that does not have a default value.")
    ;; XQuery 4.0 (draft of 11 November 2026; internal record of 2026-11-16): `extends' in a
    ;; labeled record declaration, raised by XQ's record-declaration readers
    ("XQST0155" :XQ "It is a static error if the name following extends in a labeled record declaration does not identify a labeled record type, if a labeled record type extends itself, directly or indirectly, or if the declared type of a redeclared fixed field is not a subtype of the declared type of the inherited field.")
    ("XPTY0004" :XP "Type error: value does not match the required type.")
    ("XPTY0018" :XP "The last step of a path yielded both nodes and non-nodes.")
    ("XPTY0019" :XP "Result of a non-final path step contains a non-node.")
    ("XPTY0020" :XP "Context item for an axis step is not a node.")
    ("XPTY0117" :XP "Function conversion: xs:untypedAtomic is not converted to xs:QName or xs:NOTATION (3.1.5.2).")

    ;; raised from 2026-10-08 (M2): REFUSE-ABSENT-TYPED-VALUE
    ("FOTY0012" :FO "Raised by fn:data, or by implicit atomization, if applied to a node with no typed value, the main example being an element validated against a complex type that defines it to have element-only content.")
    ;; --- Type errors on function items (maps and arrays) ----------
    ("FOTY0013" :FO "A map has no typed value; it cannot be atomized.")
    ("FOTY0014" :FO "A function item has no string value.")
    ;; fn:load-xquery-module (F&O 3.1 §16.3.1), implemented 2026-10-02
    ("FOQM0001" :FO "Raised by fn:load-xquery-module if the supplied module URI is zero-length.")
    ("FOQM0002" :FO "Raised by fn:load-xquery-module if no module can be found with the supplied module URI.")
    ("FOQM0003" :FO "Raised by fn:load-xquery-module if a static error (including a statically-detected type error) is encountered when processing the library module.")
    ("FOQM0005" :FO "Raised by fn:load-xquery-module if a value is supplied for the initial context item or for an external variable, and the value does not conform to the required type declared in the dynamically loaded module.")
    ("FOQM0006" :FO "Raised by fn:load-xquery-module if no XQuery processor is available supporting the requested XQuery version (or if none is available at all).")
    ("FOTY0015" :FO "A function item cannot be compared with fn:deep-equal.")

    ;; --- XQuery ----------------------------------------------------
    ("XQDY0137" :XQ "Duplicate key in a map constructor.")
    ("XQDY0074" :XQ "It is a dynamic error if the value of the name expression in a computed element or attribute constructor cannot be converted to an expanded QName (for example, because it contains a namespace prefix not found in statically known namespaces.)")
    ("XQDY0101" :XQ "An error is raised if a computed namespace constructor attempts to do any of the following: Bind the prefix xml to some namespace URI other than http://www.w3.org/XML/1998/namespace. Bind a prefix other than xml to the namespace URI http://www.w3.org/XML/1998/namespace. Bind the prefix xmlns to any namespace URI. Bind a prefix to the namespace URI http://www.w3.org/2000/xmlns/. Bind any prefix (including the empty prefix) to a zero-length namespace URI.")
    ("XQDY0102" :XQ "In an element constructor, if two or more namespace bindings in the in-scope bindings would have the same prefix, then an error is raised if they have different URIs; if they would have the same prefix and URI, duplicate bindings are ignored. If the name of an element in an element constructor is in no namespace, creating a default namespace for that element using a computed namespace constructor is an error.")
    ("XQST0070" :XQ "A static error is raised if one of the predefined prefixes xml or xmlns appears in a namespace declaration or a default namespace declaration, or if any of the following conditions is statically detected in any expression or declaration: The prefix xml is bound to some namespace URI other than http://www.w3.org/XML/1998/namespace. A prefix other than xml is bound to the namespace URI http://www.w3.org/XML/1998/namespace. The prefix xmlns is bound to any namespace URI. A prefix other than xmlns is bound to the namespace URI http://www.w3.org/2000/xmlns/.")
    ("XQST0071" :XQ "A static error is raised if the namespace declaration attributes of a direct element constructor do not have distinct names.")
    ("XQST0022" :XQ "It is a static error if a namespace declaration attribute contains an EnclosedExpr.")
    ("XQST0103" :XQ "All variables in a window clause must have distinct names.")
    ("XQST0125" :XQ "It is a static error if an inline function expression is annotated as %public or %private.")
    ;; raised by XQ:REFUSE-ANNOTATIONS, both front ends (2026-10-08)
    ("XQST0106" :XQ "It is a static error if a function declaration contains both a %private and a %public annotation.")
    ;; raised by EVAL::RESOLVE-CAST-TARGET-TYPE, the cast/castable door, in
    ;; every host — XPath 3.1 §3.14.2 Cast gives it too (2026-10-08)
    ("XQST0052" :XQ "The type named in a cast or castable expression must be the name of a type defined in the in-scope schema types, and the type must be simple.")
    ("XQST0118" :XQ "In a direct element constructor, the name used in the end tag must exactly match the name used in the corresponding start tag, including its prefix or absence of a prefix.")
    ("XQST0116" :XQ "It is a static error if a variable declaration contains both a %private and a %public annotation, more than one %private annotation, or more than one %public annotation.")
    ("XQST0134" :XQ "The namespace axis is not supported.")
    ("XQTY0024" :XQ "It is a type error if the content sequence in an element constructor contains an attribute node following a node that is not an attribute node.")
    ("XQTY0105" :XQ "It is a type error if the content sequence in an element constructor contains a function.")
    ("XQTY0086" :XQ "It is a type error if the typed value of a copied element or attribute node is namespace-sensitive when construction mode is preserve and copy-namespaces mode is no-preserve.")
    ("XQDY0025" :XQ "It is a dynamic error if any attribute of a constructed element does not have a name that is distinct from the names of all other attributes of the constructed element.")
    ;; Raised 2026-10-02 by the constructors' own checks (xquery/eval.lisp,
    ;; CHECK-CONSTRUCTED-NAME and its siblings) — until then STP refused
    ;; these nodes itself and the refusal surfaced as XTDE0000.
    ;; Raised 2026-10-02 by the validate expression (xquery/eval.lisp,
    ;; EVAL-VALIDATE) — until then XQueryX's validate was its operand.
    ("XQDY0027" :XQ "In a validate expression, it is a dynamic error if the root element information item in the PSVI resulting from validation does not have the expected validity property: valid if validation mode is strict, or either valid or notKnown if validation mode is lax.")
    ("XQDY0061" :XQ "It is a dynamic error if the operand of a validate expression is a document node whose children do not consist of exactly one element node and zero or more comment and processing instruction nodes, in any order.")
    ("XQDY0084" :XQ "It is a dynamic error if the element validated by a validate statement does not have a top-level element declaration in the in-scope element declarations, if validation mode is strict.")
    ("XQTY0030" :XQ "It is a type error if the argument of a validate expression does not evaluate to exactly one document or element node.")
    ("XQTY0153" :XQ "The expression of a finally clause must return an empty sequence (XQuery 4.0).")
    ("XQST0059" :XQ "It is a static error if an implementation is unable to process a schema or module import by finding a schema or module with the specified target namespace.")
    ("XQST0012" :XQ "It is a static error if the set of definitions contained in all schemas imported by a Prolog do not satisfy the conditions for schema validity specified in Sections 3 and 5 of Part 1 of [XML Schema 1.0] or [XML Schema 1.1] --i.e., each definition must be valid, complete, and unique.")
    ("XQST0104" :XQ "A TypeName that is specified in a validate expression must be found in the in-scope schema definitions")
    ("XQST0090" :XQ "It is a static error if a character reference does not identify a valid character in the version of XML that is in use.")
    ("XQST0040" :XQ "It is a static error if the attributes specified by a direct element constructor do not have distinct expanded QNames.")
    ("XQDY0026" :XQ "It is a dynamic error if the result of the content expression of a computed processing instruction constructor contains the string \"?>\".")
    ("XQDY0041" :XQ "It is a dynamic error if the value of the name expression in a computed processing instruction constructor cannot be cast to the type xs:NCName.")
    ("XQDY0044" :XQ "It is a dynamic error the node-name of a node constructed by a computed attribute constructor has any of the following properties: Its namespace prefix is xmlns. It has no namespace prefix and its local name is xmlns. Its namespace URI is http://www.w3.org/2000/xmlns/. Its namespace prefix is xml and its namespace URI is not http://www.w3.org/XML/1998/namespace. Its namespace prefix is other than xml and its namespace URI is http://www.w3.org/XML/1998/namespace.")
    ("XQDY0064" :XQ "It is a dynamic error if the value of the name expression in a computed processing instruction constructor is equal to \"XML\" (in any combination of upper and lower case).")
    ("XQDY0072" :XQ "It is a dynamic error if the result of the content expression of a computed comment constructor contains two adjacent hyphens or ends with a hyphen.")
    ("XQDY0096" :XQ "It is a dynamic error if the node-name of a node constructed by a computed element constructor has any of the following properties: Its namespace prefix is xmlns. Its namespace URI is http://www.w3.org/2000/xmlns/. Its namespace prefix is xml and its namespace URI is not http://www.w3.org/XML/1998/namespace. Its namespace prefix is other than xml and its namespace URI is http://www.w3.org/XML/1998/namespace.")
    ;; Raised 2026-09-02 on the PEG route (actions.lisp, DEFAULT-COLLATION-
    ;; DECLARATION): a second `declare default collation', or one naming a
    ;; collation this processor does not provide. The XQueryX translator
    ;; still does not raise it (first wins; see PROLOG-DEFAULT-COLLATION).
    ("XQST0038" :XQ "It is a static error if a Prolog contains more than one default collation declaration, or the value specified by a default collation declaration is not present in statically known collations.")
    ;; Raised 2026-10-08 by XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS, for both
    ;; front ends (XQuery 3.1 §4.5 Base URI Declaration).
    ("XQST0032" :XQ "A static error is raised if a Prolog contains more than one base URI declaration.")
    ;; Raised by XQ:REQUIRE-DISTINCT-PARAMETER-NAMES since 2026-10-08, for
    ;; a function declaration on either front end.
    ("XQST0039" :XQ "It is a static error for a function declaration or an inline function expression to have more than one parameter with the same name.")
    ;; Raised 2026-10-08 by XQ:DECIMAL-FORMAT-DECLARATION and
    ;; XQ:DECIMAL-FORMAT-DECLARATIONS, for both front ends (XQuery 3.1 §4.10
    ;; Decimal Format Declaration), which dropped the declaration until then.
    ("XQST0097" :XQ "It is a static error for a decimal-format to specify a value that is not valid for a given property, as described in statically known decimal formats")
    ("XQST0098" :XQ "It is a static error if, for any named or unnamed decimal format, the properties representing characters used in a picture string do not each have distinct values. The following properties represent characters used in a picture string: decimal-separator, exponent-separator, grouping-separator, percent, per-mille, the family of ten decimal digits starting with zero-digit, digit, and pattern-separator.")
    ("XQST0111" :XQ "It is a static error for a query prolog to contain two decimal formats with the same name, or to contain two default decimal formats.")
    ("XQST0114" :XQ "It is a static error for a decimal format declaration to define the same property more than once.")
    ;; Raised 2026-10-08 by XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS, for both
    ;; front ends (XQuery 3.1 §4.9 Copy-Namespaces Declaration).
    ("XQST0055" :XQ "It is a static error if a Prolog contains more than one copy-namespaces declaration.")
    ;; Raised 2026-10-08 for both front ends by
    ;; XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS (XQuery 3.1 §4.7 Ordering Mode
    ;; Declaration). (D4's copies of XQST0108/0109/0110 were dropped on the
    ;; 2026-10-09 rebase: X6 declares them, raised by XQ:OUTPUT-DECLARATIONS.)
    ("XQST0065" :XQ "A static error is raised if a Prolog contains more than one ordering mode declaration.")
    ;; Raised by the XQuery reader's REFUSE-RESERVED-FUNCTION-NAME since
    ;; 2026-10-08; declared after the gate's spec-code-conformance found it
    ;; raised undeclared.
    ;; XQuery 4.0 (2026-10-12, T4): XQ:ITEM-TYPE-DECLARATIONS and
    ;; XQ:EXPAND-NAMED-ITEM-TYPES — the draft's appendix sentences.
    ("XQST0140" :XQ "It is a static error if a named item type declaration is recursive, unless it satisfies the conditions defined in 3.2.8.3.1 Recursive Record Types.")
    ("XQST0146" :XQ "It is a static error if two or more item types declared or imported by a module have equal expanded QNames (as defined by the eq operator.)")
    ;; XQuery 4.0 (2026-10-14, Z1): XQ:REQUIRE-OPTIONAL-PARAMETERS-LAST —
    ;; the draft's appendix sentence.
    ("XQST0045" :XQ "It is a static error if the name of a variable annotation, a function annotation, or the function name in a function declaration is in a reserved namespace.")
    ("XQST0060" :XQ "It is a static error if the name of a function in a function declaration is not in a namespace (expanded QName has a null namespace URI).")
    ("XQST0031" :XQ "It is a static error if the version number specified in a version declaration is not supported by the implementation.")
    ("XQST0033" :XQ "It is a static error if a module contains multiple bindings for the same namespace prefix.")
    ("XQST0087" :XQ "It is a static error if the encoding specified in a Version Declaration does not conform to the definition of EncName specified in [XML 1.0].")
    ("XQST0034" :XQ "It is a static error if multiple functions declared or imported by a module have the same number of arguments and their expanded QNames are equal (as defined by the eq operator).")
    ("XQST0035" :XQ "It is a static error to import two schema components that both define the same name in the same symbol space and in the same scope.")
    ("XQST0047" :XQ "It is a static error if multiple module imports in the same Prolog specify the same target namespace.")
    ("XQST0048" :XQ "It is a static error if a function or variable declared in a library module is not in the target namespace of the library module.")
    ("XQST0049" :XQ "It is a static error if two or more variables declared or imported by a module have equal expanded QNames (as defined by the eq operator.)")
    ("XQDY0054" :XQ "It is a dynamic error if a cycle is encountered in the definition of a module's dynamic context components, for example because of a cycle in variable declarations.")
    ;; DECLARED AHEAD OF IMPLEMENTATION (the state this manifest's own
    ;; report calls "manifest ahead of implementation, not an error"):
    ;; the XQueryX translator reads `declare default element namespace`
    ;; and takes the FIRST element-category declaration, where a second
    ;; one is this static error. Named in PROLOG-DEFAULT-ELEMENT-
    ;; NAMESPACE's docstring so the limitation is stated where the
    ;; first-wins choice is made, which is what surfaced it here.
    ("XQST0066" :XQ "More than one default element/type namespace declaration, or more than one default function namespace declaration, in a prolog.")
    ;; DECLARED AHEAD OF IMPLEMENTATION, and the SECOND time this exact
    ;; shape has arrived: PROLOG-EMPTY-ORDER takes the first
    ;; `declare default order empty …' and names this code in its
    ;; docstring, where a second declaration is the static error. The
    ;; sibling above is the same sentence about a different declaration,
    ;; which is worth noticing — every prolog declaration the translator
    ;; reads first-wins will produce one of these, so the pattern is a
    ;; standing obligation on the translator rather than two accidents.
    ;; QT3 emptyorderdecl-1 and K-EmptyOrderProlog-3 are the two cases
    ;; that assert it, and they are the two remaining XQuery-band
    ;; failures in prod/EmptyOrderDecl. RAISED since 2026-10-08, for both
    ;; front ends, by XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS.
    ("XQST0069" :XQ "More than one empty order declaration in a prolog.")
    ;; Raised 2026-10-08 by the XQuery reader (PROLOG-SETTER,
    ;; CONTEXT-ITEM-DECL-IR), which read neither declaration before.
    ("XQST0067" :XQ "A static error is raised if a Prolog contains more than one construction declaration.")
    ("XQST0099" :XQ "No module may contain more than one ContextItemDecl.")
    ;; Raised 2026-09-02 by CALL-WITH-ORDERSPEC-COLLATION (xquery/eval.lisp)
    ;; at the first comparison under an orderspec's own collation.
    ("XQST0076" :XQ "It is a static error if a collation subclause in an order by clause of a FLWOR expression does not identify a collation that is present in statically known collations.")
    ;; Raised 2026-10-07 by REQUIRE-GROUPING-VARIABLES (xquery/eval.lisp):
    ;; a `group by $k' whose $k the FLWOR's tuple stream does not bind.
    ("XQST0094" :XQ "The name of each grouping variable must be equal (by the eq operator on expanded QNames) to the name of a variable in the input tuple stream.")
    ;; Raised 2026-10-07 by EXTENSION-EXPRESSION (xquery/ast.lisp), the owner
    ;; both front ends build `(# p:x #) { }' through: this processor
    ;; recognises no pragma, so empty braces are always this error.
    ("XQST0079" :XQ "It is a static error if an extension expression contains neither a pragma that is recognized by the implementation nor an expression enclosed in curly braces.")
    ;; Raised 2026-10-07 by REQUIRE-DISTINCT-POSITIONAL-VARIABLE
    ;; (xquery/ast.lisp), through FOR-CLAUSE, the owner both front ends
    ;; build a for clause through: `for $v at $v in …'.
    ("XQST0057" :XQ "It is a static error if a schema import binds a namespace prefix but does not specify a target namespace other than a zero-length string.")
    ("XQST0058" :XQ "It is a static error if multiple schema imports specify the same target namespace.")
    ("XQST0115" :XQ "It is a static error if the document specified by the option \"http://www.w3.org/2010/xslt-xquery-serialization\":parameter-document raises a serialization error.")
    ("XQST0119" :XQ "It is a static error if the implementation is not able to process the value of an output:parameter-document declaration to produce an XDM instance.")
    ("XQST0113" :XQ "Specifying a VarValue or VarDefaultValue for a context item declaration in a library module is a static error.")
    ("XQST0108" :XQ "It is a static error if an output declaration occurs in a library module.")
    ("XQST0109" :XQ "It is a static error if the local name of an output declaration in the http://www.w3.org/2010/xslt-xquery-serialization namespace is not one of the serialization parameter names listed in C.1 Static Context Components, or if the name of an output declaration is use-character-maps .")
    ("XQST0110" :XQ "It is a static error if the same serialization parameter is used more than once in an output declaration.")
    ("XQST0088" :XQ "It is a static error if the literal that specifies the target namespace in a module import or a module declaration is of zero length.")
    ;; 2026-10-10 (H2): a direct constructor's xmlns:p="" under XML Names
    ;; 1.0, through CHECK-NAMESPACE-DECLARATIONS (xquery/eval.lisp)
    ("XQST0085" :XQ "It is a static error if the namespace URI in a namespace declaration attribute is a zero-length string, and the implementation does not support [XML Names 1.1].")
    ;; 2026-10-10 (H3): a repeated boundary-space declaration, through
    ;; REFUSE-REPEATED-PROLOG-DECLARATIONS (xquery/ast.lisp)
    ("XQST0068" :XQ "A static error is raised if a Prolog contains more than one boundary-space declaration.")
    ("XQST0089" :XQ "It is a static error if a variable bound in a for or window clause of a FLWOR expression, and its associated positional variable, do not have distinct names (expanded QNames).")

    ;; --- XSLT ------------------------------------------------------
    ("XTDE0000" :XT "Dynamic error (unclassified).")
    ("XTDE0041" :XT "The initial function is not a public function with that arity.")
    ("XTDE0410" :XT "Sequence constructor produced a node where one is not allowed.")
    ("XTDE0420" :XT "Attribute or namespace node created after a child.")
    ("XTDE0430" :XT "A namespace node conflicts with one already on the element.")
    ("XTDE0440" :XT "A namespace node with no name (a default namespace) on an element in no namespace.")
    ("XTDE0450" :XT "A map (or other non-node item) cannot be added to the content of a node.")
    ;; spec:xslt-40#array-construction “Array Construction” (X40b, 2026-10-17)
    ;; spec:xslt-40#named-item-types “Named Item Types” named item types (X41b, 2026-10-17)
    ("XTSE4030" :XT "A package contains two xsl:item-type or xsl:record-type declarations having the same name and the same import precedence (XSLT 4.0).")
    ("XTSE4035" :XT "An item type named N contains in its as attribute a reference to N, or to an item type that references N directly or indirectly (XSLT 4.0).")
    ;; spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode” (day5 item 01, 2026-10-21)
    ("XTSE4040" :XT "A template rule has an as attribute S and is applicable to a mode declared with an as attribute T, and S is not a subtype of T (XSLT 4.0).")
    ;; internal record of 2026-10-29 (spec:xslt-40#multiple-schemas “Multiple Schemas”)
    ("XTSE4045" :XT "The value of an [xsl:]schema-role in a stylesheet package does not match the value of the role attribute on some xsl:import-schema element in the same package (XSLT 4.0).")
    ("XTTE4060" :XT "An xsl:array instruction with a for-each attribute includes JNode items mixed (in the same array member) with non-JNode items (XSLT 4.0).")
    ;; --- Serialization 3.1 §9, the JSON output method (2026-09-16) ---
    ("SERE0020" :SE "JSON output method: a numeric value (NaN, INF) cannot be represented as a JSON number.")
    ("SERE0021" :SE "JSON output method: an item of a type the method does not serialize (a function item).")
    ("SERE0022" :SE "JSON output method: two keys of a map have the same string value and allow-duplicate-names is no.")
    ("SERE0023" :SE "JSON output method: a sequence of more than one item cannot be one JSON value.")
    ;; spec:ser-40#XML_CANONICAL “XML Output Method: canonical” / spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical” canonical (X40a-5, 2026-10-16)
    ("SERE0024" :SE "Canonicalization failed: the output is not a well-formed XML document, or it binds a relative namespace URI (Serialization 4.0).")
    ;; spec:ser-40#csv-output “CSV Output Method” CSV output method (afl-q5 Q5C, 2026-10-18)
    ("SERE0025" :SE "It is an error if the value being serialized using the CSV output method is not a supported CSV structure; in particular, if it is neither a map containing a rows entry nor a sequence of arrays, or if a member of a row array is not a single atomic item (Serialization 4.0).")
    ("SESU0007" :SE "The serializer does not support the requested encoding.")
    ("SESU0011" :SE "The serializer does not support the requested normalization form.")
    ("SERE0008" :SE "A character cannot be represented in the output encoding where a character reference is not allowed.")
    ("SERE0012" :SE "normalization-form is fully-normalized and a relevant construct of the result begins with a composing character.")
    ("SERE0006" :SE "The serialized result would not be well-formed under the requested XML version: a C0 control character under version 1.0.")
    ("SEPM0017" :SE "A serialization parameter document is not an output:serialization-parameters instance.")
    ;; Serialization 3.1 §3.1, the data-model instance's own two (2026-10-09, S1)
    ("SEPM0018" :SE "The use-character-maps setting extracted from a serialization-parameters instance maps a character to more than one string.")
    ("SEPM0019" :SE "A serialization-parameters instance specifies the value of the same parameter more than once.")
    ("SEPM0010" :SE "The xml or xhtml output method with undeclare-prefixes=yes and version 1.0: prefix undeclaration is not possible in Namespaces in XML 1.0.")
    ;; --- Serialization 3.1 §3 / §7.3, the parameters' own errors (2026-09-28) ---
    ("SEPM0004" :SE "doctype-system, or standalone other than omit, with a result whose root has text-node children or more than one element child.")
    ("SEPM0009" :SE "omit-xml-declaration=yes with standalone other than omit, or with a version other than 1.0 and a doctype-system.")
    ("SEPM0016" :SE "A serialization parameter value is invalid for its defined domain.")
    ("SESU0013" :SE "The serializer does not support the requested XML or HTML version.")
    ("SERE0014" :SE "The html output method below HTML5 with a control character HTML does not permit.")
    ("SERE0015" :SE "The html output method with `>' inside a processing instruction.")
    ("SENR0001" :SE "Sequence normalization: an attribute node, a namespace node or a function item in the sequence to serialize.")
    ("XTDE0555" :XT "xsl:mode on-no-match=\"fail\" and no template matched.")
    ("XTDE0540" :XT "xsl:mode on-multiple-match=\"fail\" and more than one template rule of equal import precedence and priority matched.")
    ("XTDE0640" :XT "A global variable, key or function definition is circular, or an attribute set is evaluated in the course of its own evaluation.")
    ("XTDE0700" :XT "A required parameter was not supplied.")
    ("XTDE0820" :XT "A computed element name is not a lexical QName.")
    ("XTDE0830" :XT "A computed element name uses a prefix that is not bound.")
    ("XTDE0835" :XT "xsl:element's namespace attribute is not an xs:anyURI, or is the xmlns namespace URI.")
    ("XTDE0850" :XT "A computed attribute name is not a lexical QName.")
    ("XTDE0860" :XT "A computed attribute name uses a prefix that is not bound.")
    ("XTDE0865" :XT "xsl:attribute's namespace attribute is not an xs:anyURI, or is the xmlns namespace URI.")
    ;; Was "xsl:number value is not numeric." — that condition is
    ;; XTDE0980's, and no raise site ever used the wrong reading
    ;; (fable review of 3020143, 2026-08-21).
    ("XTDE0890" :XT "xsl:processing-instruction: the name is not both an NCName and a PITarget (not `xml' in any case).")
    ("XTDE0905" :XT "xsl:namespace: the string value is the reserved xmlns namespace URI (the anyURI-lexical half of the rule is vacuous under XSD 1.1).")
    ("XTDE0920" :XT "xsl:namespace: the name is neither a zero-length string nor an NCName, or is \"xmlns\".")
    ("XTDE0925" :XT "xsl:namespace: the \"xml\" prefix and the XML namespace URI must be bound to each other, not to anything else.")
    ("XTDE0980" :XT "xsl:number: an item in the value attribute's atomized result cannot convert to a non-negative integer.")
    ("XTDE0855" :XT "xsl:attribute with no namespace attribute: the effective value of the name attribute is the string xmlns.")
    ;; XSLT 3.0 §12.3's two type errors (rust-compat-attribute-number-sort-key, 2026-09-18).
    ("XTTE0990" :XT "xsl:number with no value or select attribute is evaluated when the context item is not a node.")
    ("XTTE1000" :XT "xsl:number: the result of evaluating the select attribute is anything other than a single node.")
    ("XTDE0930" :XT "xsl:namespace: the URI evaluates to a zero-length string.")
    ;; XSLT 3.0 §26.1's character-map static errors (charmaps-aliases-packages, 2026-09-05).
    ("XTSE1580" :XT "Two or more xsl:character-map declarations with the same name and the same import precedence, and none higher.")
    ("XTSE1590" :XT "A use-character-maps name on xsl:output or xsl:character-map matches no xsl:character-map in the containing package.")
    ("XTSE1600" :XT "An xsl:character-map references itself, directly or indirectly, through use-character-maps.")
    ;; XSLT 3.0 §7.2 xsl:iterate and §10.1 parameters (iterate-static-errors, 2026-09-05).
    ("XTSE0580" :XT "Two sibling xsl:param elements have name attributes representing the same expanded QName.")
    ("XTSE0670" :XT "Two sibling xsl:with-param elements have name attributes representing the same expanded QName.")
    ("XTSE3130" :XT "An xsl:with-param of xsl:next-iteration names no xsl:param of the innermost containing xsl:iterate.")
    ("XTSE3520" :XT "A parameter to xsl:iterate is implicitly mandatory.")
    ("XTDE1160" :XT "fn:document: a fragment identifier the processor does not recognise for the media type, or one selecting something other than nodes.")
    ("XTDE1162" :XT "When a URI reference is a relative reference, it is a dynamic error if no base URI is available to resolve the relative reference.")
    ("XTDE1260" :XT "No xsl:key declaration with the requested name is in scope.")
    ("XTDE1262" :XT "fn:map-for-key names a key that uses a collation other than the Unicode Codepoint Collation, or is defined with composite=yes (spec:xslt-40#func-map-for-key “fn:map-for-key”).")
    ("XTDE1270" :XT "fn:key with no context node, or over a tree whose root is not a document node.")
    ("XTDE1280" :XT "No decimal-format with the requested name is in scope.")
    ("XTDE1360" :XT "fn:current is evaluated when the context item is absent (as in a stylesheet function's body).")
    ("XTDE1370" :XT "fn:unparsed-entity-uri: $node, or the context item when it is omitted, is in a tree whose root is not a document node.")
    ("XTDE1380" :XT "fn:unparsed-entity-public-id: $node, or the context item when it is omitted, is in a tree whose root is not a document node.")
    ("XTDE1390" :XT "fn:system-property argument is not a QName, or its prefix is not in scope.")
    ("XTTE1020" :XT "xsl:sort: a sort key value is a sequence of more than one item (XSLT 3.0 §13.1.3; XSLT 1.0 behaviour would take the first).")
    ("XTTE3165" :XT "xsl:evaluate: the with-params expression is not a single map of type map(xs:QName, item()*).")
    ("XTTE3170" :XT "xsl:evaluate: the namespace-context expression is not a single node.")
    ("XTDE1400" :XT "fn:function-available argument is not a QName, or its prefix is not in scope.")
    ("XTDE1425" :XT "It is a dynamic error to evaluate an extension function call under XSLT 1.0 backwards-compatible behavior when no implementation of the extension function is available.")
    ("XTDE1428" :XT "fn:type-available argument is not a QName, or its prefix is not in scope.")
    ("XTDE1440" :XT "fn:element-available argument is not a QName, or its prefix is not in scope.")
    ("XTDE1450" :XSLT "An extension instruction is not available and has no xsl:fallback.")
    ("XTDE1460" :XT "The format attribute of xsl:result-document is not a valid EQName, or names no output definition in the containing package.")
    ("XTDE1480" :XT "xsl:result-document evaluated in temporary output state.")
    ("XTDE1490" :XT "Two result documents written to the same URI.")
    ("XTDE1500" :XT "A resource both read and written in one transformation, by the same absolute URI.")
    ("XTDE3365" :XT "xsl:map: two entries with the same key.")
    ("XTDE3530" :XT "xsl:try cannot recover the state of a final result tree because rollback-output=\"no\" disabled recovery.")
    ("XTMM9000" :XT "xsl:message terminate=\"yes\" was reached.")
    ("XTMM9001" :XT "xsl:assert: the test attribute evaluates to false.")
    ("XTSE0010" :XT "An element or attribute is not permitted where it appears.")
    ("XTSE0020" :XT "An attribute value is outside its declared lexical space.")
    ("XTDE0030" :XT "The effective value of an attribute value template is not one of the permitted values for that attribute.")
    ;; Raised since internal record of 2026-12-06 (2026-12-06) by %CHECK-RESULT-DOCUMENT-QNAME-PREFIXES:
    ;; an xsl:result-document QName-valued serialization attribute's effective value.
    ("XTDE0290" :XT "The result of evaluating an XPath expression or attribute value template is a lexical QName whose prefix has no namespace node on the defining element.")
    ("XTDE1030" :XT "A pair of sort key values cannot be ordered: the XPath lt operator raises an error for them (XSLT 3.0 §13.1.2).")
    ("XTDE1035" :XT "The collation attribute of xsl:sort is not a URI the processor recognises as referring to a collation.")
    ;; The other three collation-refusal doors, raised since 2026-09-02
    ;; (Arc 3 of the collation census) by REQUIRE-RECOGNISED-COLLATION
    ;; with the code of the door that asked.
    ("XTDE1110" :XT "It is a dynamic error if the collation URI specified to xsl:for-each-group (after resolving against the base URI) is a collation that is not recognized by the implementation.")
    ("XTSE1210" :XT "It is a static error if the xsl:key declaration has a collation attribute whose value (after resolving against the base URI) is not a URI recognized by the implementation as referring to a collation.")
    ("XTSE1090" :XT "It is a static error to specify the collation attribute or the composite attribute if neither the group-by attribute nor group-adjacent attribute is specified.")
    ;; Raised 2026-09-02 by the :XTSE0125 validation rule (validate.lisp) —
    ;; the [xsl:]default-collation attribute (XSLT 3.0 §3.4) names no
    ;; collation this processor recognizes. Arc 1 of the collation census.
    ("XTSE0125" :XT "It is a static error if the value of an [xsl:]default-collation attribute, after resolving against the base URI, contains no URI that the implementation recognizes as a collation URI.")
    ;; Raised 2026-09-02 by CHECK-KEY-COLLATIONS (compiler.lisp) at key
    ;; assembly — Arc 2 of the collation census.
    ("XTSE1220" :XT "It is a static error if there are several xsl:key declarations in the same package with the same key name and different effective collations.")
    ("XTSE3280" :XT "xsl:map-entry has both a select attribute and content.")
    ("XTSE1505" :XT "An instruction (xsl:source-document, xsl:element, xsl:attribute, xsl:copy, xsl:copy-of, or a literal result element) has both a `type` and a `validation` attribute.")
    ("XTSE0090" :XT "An attribute is not permitted on this element.")
    ("XTSE0130" :XT "An xsl:stylesheet, xsl:transform or xsl:package element has a child element whose name has a null namespace URI.")
    ("XTSE0150" :XT "Stylesheet root element is not xsl:stylesheet or xsl:transform.")
    ("XTSE0110" :XT "The version attribute of a stylesheet module's root is not a valid xs:decimal.")
    ("XTSE0500" :XT "An xsl:template has neither match nor name; or mode/priority without match; or visibility without name.")
    ("XTSE3008" :XT "An xsl:use-package appears in a stylesheet module not at the stylesheet level of the package's principal module.")
    ("XTDE0044" :XT "The invocation names an initial mode but supplies no initial match selection.")
    ("XTSE0165" :XT "Cannot retrieve the included or imported stylesheet module.")
    ("XTSE0080" :XT "A stylesheet declares a construct in a reserved namespace (xsl, fn, xs, xsi, math, map, array, err, xml).")
    ("XTSE0180" :XT "A stylesheet module directly or indirectly includes itself.")
    ("XTSE0210" :XT "A stylesheet module directly or indirectly imports itself.")
    ("XTSE3000" :XT "xsl:use-package names a package that is not available at the requested version.")
    ("XTSE3010" :XT "A component's explicit exposed visibility (xsl:expose naming it) is inconsistent with its declared visibility.")
    ("XTSE3020" :XT "A non-wildcard token in xsl:expose/@names matches no component in the containing package.")
    ("XTSE3022" :XT "xsl:expose with component=\"*\" has a `names` attribute that is not a wildcard.")
    ("XTSE3087" :XT "More than one xsl:global-context-item declaration within one stylesheet module, or inconsistent declarations across modules.")
    ("XTSE3088" :XT "xsl:context-item has both an `as` attribute and use=\"absent\".")
    ("XTSE3089" :XT "xsl:global-context-item has both an `as` attribute and use=\"absent\".")
    ("XTDE3052" :XT "An invocation of an abstract component was evaluated; no package supplied an implementation.")
    ("XTSE3080" :XT "A top-level package (as distinct from a library package) contains a component whose visibility is abstract.")
    ("XTSE3085" :XT "An xsl:package with declared-modes=\"yes\" refers to a mode (explicitly, or the unnamed mode implicitly) that it neither declares with xsl:mode nor accepts from a used package.")
    ("XTSE3058" :XT "An xsl:override child is not homonymous with any component of the used package.")
    ("XTSE3060" :XT "The component an xsl:override declaration refers to has a visibility other than public or abstract.")
    ("XTSE3070" :XT "The signature of an overriding component is not compatible with the component it overrides.")
    ("XTSE3075" :XT "The component reference xsl:original is used when the overridden component has visibility abstract.")
    ("XTSE3030" :XT "A non-wildcard token in xsl:accept/@names matches no component in the used package.")
    ("XTSE3032" :XT "The component attribute of xsl:accept specifies * (all component kinds) and the names attribute is not a wildcard.")
    ("XTSE3051" :XT "A non-wildcard token in xsl:accept/@names matches a component declared in an xsl:override child of the same xsl:use-package.")
    ("XTSE3040" :XT "The visibility an xsl:accept assigns is incompatible with the component's visibility in the used package.")
    ("XTSE3050" :XT "Two or more homonymous components are accepted into one package with a visibility other than hidden.")
    ("FOXT0001" :FO "fn:transform: no suitable XSLT processor is available, or its API does not support a requested feature (F&O 3.1 §16.3.2).")
    ("FOXT0002" :FO "fn:transform: an error in the supplied options, such as two mutually exclusive ones (F&O 3.1 §16.3.2).")
    ("FOXT0003" :FO "fn:transform: the XSLT transformation fails and no more specific error code is available (F&O 3.1 §16.3.2). This engine's XSLT processor reports a code for every error it raises, so fn:transform retains that code and raises this one for none (internal record of 2026-12-08, decision of 2026-12-07; from internal record of 2026-11-19 to internal record of 2026-12-08 a principal stylesheet module that did not parse).")
    ("XTSE3055" :XT "A component declaration in xsl:override is homonymous with another declaration of the using package, regardless of import precedence.")
    ("XTSE3025" :XT "An xsl:expose declaration would make a component abstract when it is not declared abstract.")
    ("XTSE0220" :XT "An imported schema document cannot be retrieved or is not a valid schema.")
    ("XTSE0170" :XT "An xsl:include element is not a top-level element.")
    ("XTSE0190" :XT "An xsl:import element is not a top-level element.")
    ("XTSE2200" :XT "Two xsl:merge-source children of one xsl:merge have different numbers of xsl:merge-key children.")
    ("XTSE3190" :XT "Two sibling xsl:merge-source elements have the same name.")
    ("XTSE3195" :XT "An xsl:merge-source combines for-each-item with for-each-source, use-accumulators or streamable, or has use-accumulators without for-each-source.")
    ("XTSE3200" :XT "An xsl:merge-key element with a select attribute has non-empty content.")
    ("XTSE3470" :XT "The current-merge-group function is used within a pattern.")
    ("XTSE3500" :XT "The current-merge-key function is used within a pattern.")
    ("XTDE2210" :XT "Corresponding xsl:merge-key elements of two merge sources differ in the effective value, or the presence, of lang, order, collation, case-order or data-type.")
    ("XTDE2220" :XT "An input sequence to xsl:merge is not sorted by its merge keys and sort-before-merge is not yes.")
    ("XTTE2230" :XT "An item selected by a merge key in one input sequence is not comparable using the XPath le operator with one selected by the corresponding key in another.")
    ("XTDE3480" :XT "The current-merge-group function is used when the current merge group is absent.")
    ("XTDE3490" :XT "The $source argument of current-merge-group matches the name of no xsl:merge-source of the current merge operation.")
    ("XTDE3510" :XT "The current-merge-key function is used when the current merge key is absent.")
    ("XTDE1061" :XT "The current-group function is used when the current group is absent, or in the course of evaluating a pattern.")
    ("XTDE1071" :XT "The current-grouping-key function is used when the current grouping key is absent, or in the course of evaluating a pattern.")
    ("FOJS0007" :FO "fn:xml-to-json: a string labeled escaped=\"true\", or a key labeled escaped-key=\"true\", contains an invalid JSON escape sequence (F&O 3.1 §17.5.4).")
    ("XTSE0260" :XT "An XSLT element that is required to be empty has content other than comments or processing instructions.")
    ("XTSE0265" :XT "One stylesheet module in a package specifies input-type-annotations=\"strip\" and another specifies \"preserve\" (XSLT 3.0 §4.4.1).")
    ("XTSE0280" :XT "A prefixed lexical QName used as an attribute value (or within an XPath expression) in the stylesheet has a prefix with no in-scope namespace declaration.")
    ("XTSE0340" :XT "An XSLT pattern is not in the pattern grammar.")
    ("XTSE0720" :XT "An attribute set is dependent on itself. NOT AN XSLT 3.0 CODE — spec-queries finds no definition of it in XSLT 3.0 or the 4.0 draft; it is XSLT 2.0's: \"It is a static error if an xsl:attribute-set element directly or indirectly references itself via the names contained in the use-attribute-sets attribute.\" Raised statically for 3.0 too until decision of 2026-12-11 (internal record of 2026-12-11), on the suite's pins (error-0720a to -d); NOT RAISED since: spec:xslt-30#circularity says \"any requirement to evaluate an attribute set in the course of its own evaluation is considered an error\" and notes the static error was previous versions', so SIGNAL-ATTRIBUTE-SET-CYCLE raises XTDE0640 on evaluation, and error-0720a to -d are booked :spec-correct.")
    ("XTSE0740" :XT "A stylesheet function's name is not in a namespace.")
    ("XTSE0760" :XT "An xsl:param of an xsl:function has a select attribute or content; a function's parameters take their values from the call.")
    ("XTSE0122" :XT "A token of the fixed-namespaces attribute has no permitted form, locates no namespace well-formed XML document as a URI, or binds xmlns, or binds xml and the XML namespace other than to each other (XSLT 4.0).")
    ("XTSE4005" :XT "An xsl:mode declaration with one or more xsl:template children has no name attribute (XSLT 4.0 enclosing modes).")
    ("XTSE4010" :XT "An xsl:mode declaration has a child xsl:template with a name attribute, with a mode attribute, or with no match attribute (XSLT 4.0).")
    ("XTSE4015" :XT "An enclosing xsl:mode, or one of its child xsl:template elements, has a default-mode attribute differing from the mode's name (XSLT 4.0).")
    ("XTSE4020" :XT "A package contains an enclosing xsl:mode and an xsl:template outside it that references that mode in its mode attribute (XSLT 4.0).")
    ("XTSE4025" :XT "A package contains an enclosing xsl:mode and a second xsl:mode with the same name and the same import precedence (XSLT 4.0).")
    ("XTSE0761" :XT "An xsl:param child of an xsl:function specifies required=\"no\" while a following-sibling xsl:param does not (XSLT 4.0: optional parameters come last).")
    ("XTSE0770" :XT "Two xsl:function declarations have the same name and arity at the same import precedence, with no declaration of higher precedence.")
    ("XTSE1080" :XT "xsl:for-each-group needs exactly one grouping attribute.")
    ("XTSE1650" :XT "xsl:import-schema in a processor that is not schema-aware.")
    ("XTSE1660" :XT "xsl:element requires a name attribute.")
    ("XTSE3120" :XT "xsl:break/xsl:next-iteration appears outside tail position in an xsl:iterate body.")
    ("XTTE0570" :XT "Value does not match the declared `as` type.")
    ;; The REC's primary definition is the PARAMETER one; xsl:context-item
    ;; and xsl:global-context-item reuse this code deliberately ("the error
    ;; code is the same as for xsl:param" — §xsl:context-item), which is why
    ;; both readings belong here.
    ("XTTE0505" :XT "The result of evaluating an xsl:template's sequence constructor does not match the template's declared `as` type. XSLT 3.0 §6.1: \"It is a type error if the result of evaluating the sequence constructor cannot be converted to the required type\". Declared, NOT yet raised — xsl:template/@as performs no conversion at all in this engine (measured 2026-08-30 against Saxon, 3 cells NO-ERROR vs XTTE0505; chipped as task_6f2620af, a different judgment from the code-assignment arc that found it).")
    ("XTTE0600" :XT "A parameter's DEFAULT value does not match its declared `as` type. NOT AN XSLT 3.0 CODE — a plain substring search over specs/xslt-rec30.xml finds nothing; it is XSLT 2.0's: \"If a default value is given explicitly, that is, if there is either a select attribute or a non-empty sequence constructor, then it is a type error if the default value cannot be converted to the required type, using the function conversion rules\". Raised for 3.0 too until decision of 2026-12-10 (internal record of 2026-12-10), on the suite's pin (error-0600a) and Saxon's practice; NOT RAISED since: 3.0 says the default \"is used as the supplied value\" (spec:xslt-30#parameter-type), so COERCE-DEFAULT-PARAM-FOR-AS raises XTTE0590, and error-0600a and function-40-903 are booked :spec-correct.")
    ("XTTE0780" :XT "The result of an xsl:function does not match the function's declared `as` type. XSLT 3.0 assigns this code to the FUNCTION RESULT specifically, where XTTE0570 is the VARIABLE's: \"If the as attribute [of xsl:function] is specified, then the result evaluated by the sequence constructor ... is converted to the required type, using the function conversion rules. It is a type error if this conversion fails\". RAISED since 2026-08-30: APPLY-USER-XSL-FUNCTION binds *AS-CONVERSION-CODE* to it around the shared COERCE-PARAM-VALUE-FOR-AS, arbitrated against Saxon-HE 12.9 (3 cells, all three failure modes).")
    ("XTTE0590" :XT "Conversion of a supplied parameter value to its required type fails; also reused when a supplied context item does not match xsl:context-item / xsl:global-context-item's declared type.")
    ("XTTE3090" :XT "A required context item (xsl:context-item use=\"required\") was not supplied to a template invoked by name.")
    ("XTTE3100" :XT "xsl:apply-templates in a mode declared typed=\"yes\", \"strict\" or \"lax\" selected an element or attribute whose type annotation is xs:untyped or xs:untypedAtomic.")
    ("XTTE3110" :XT "xsl:apply-templates in a mode declared typed=\"no\" selected an element or attribute whose type annotation is anything other than xs:untyped or xs:untypedAtomic.")
    ("XTSE3105" :XT "A template rule in a mode declared typed=\"strict\" has a match pattern whose leading element-axis EQName names no global element declaration in the in-scope schema components.")
    ("XTTE3375" :XT "xsl:map content is not a sequence of maps, or a map-entry key is not one atomic value.")
    ("XTDE0560" :XT "xsl:next-match used where there is no current template rule.")
    ("XTDE0565" :XT "fn:apply-templates selects a mode that is not explicitly declared in the containing package, or accepted from a used package, or whose visibility is private (XSLT 4.0).")
    ("XTTE1100" :XT "group-adjacent did not yield exactly one grouping key.")
    ("XTTE3210" :XT "xsl:evaluate: the result does not match the `as` type.")
    ("XTDE3175" :XT "xsl:evaluate is disabled in this configuration.")
    ("XTDE3160" :XT "xsl:evaluate: the dynamic XPath expression fails to parse or has a static error.")
    ("XTSE3300" :XT "A use-accumulators list contains an invalid token, a duplicate, #all beside another value, or a name that is not a declared-streamable accumulator visible in the package.")
    ("XTSE3350" :XT "A package contains two or more non-hidden accumulators with the same expanded QName and the same import precedence, and none at a higher precedence.")
    ("XTSE3355" :XT "An xsl:accumulator-rule specifies capture=\"yes\" without phase=\"end\" (spec:xslt-40#capturing-accumulators “Capturing Accumulators”).")
    ("XTDE3340" :XT "fn:accumulator-before/after names an undeclared accumulator.")
    ("XTDE3350" :XT "The accumulator has no value at this node (or is not applicable).")
    ("XTDE3362" :XT "fn:accumulator-before/after called on a node of a tree to which the accumulator is not applicable — the initial match selection's tree under an initial mode whose xsl:mode does not name it in use-accumulators.")
    ("XTDE3400" :XT "An accumulator's value depends on itself.")
    ("XTTE1510" :XT "validation=strict: schema validity assessment found the constructed node invalid.")
    ("XTTE1512" :XT "validation=strict: no matching top-level declaration in the schema.")
    ("XTTE1515" :XT "validation=lax: schema validity assessment found the constructed node invalid.")
    ("XTTE1540" :XT "type= names a type the constructed element/attribute fails schema validity assessment against.")
    ;; import-schema-residue, 2026-09-06 — the two codes that arc began raising.
    ("XTSE0215" :XT "xsl:import-schema contains an xs:schema element and has a schema-location attribute, or a namespace attribute conflicting with the contained schema's target namespace.")
    ("XTTE1535" :XT "xsl:copy or xsl:copy-of's type attribute refers to a complex type definition and an item being copied is an attribute node.")
    ("XTTE1545" :XT "A constructed attribute cannot be validated against a type derived from xs:QName or xs:NOTATION.")
    ("XTTE1550" :XT "A validated document node's children are not exactly one element, no text, and any comments and processing instructions.")
    ("XTTE1555" :XT "When validating a document node, document-level constraints (such as ID/IDREF constraints) are not satisfied.")
    ("XTSE1520" :XT "The type attribute of xsl:element/attribute/copy/copy-of/document (or xsl:type on a literal result element) is not a valid, resolvable type name.")
    ("XTSE1530" :XT "xsl:attribute's type attribute refers to a complex type definition.")
    ("XTTE1120" :XT "group-starting-with/group-ending-with population is not nodes.")
    ("XTTE0945" :XT "xsl:copy with no `select` evaluated when the context item is absent.")
    ("XTTE0950" :XT "xsl:copy or xsl:copy-of with validation=\"preserve\" copies a node with namespace-sensitive content (a typed value holding xs:QName or xs:NOTATION) under copy-namespaces=\"no\", or such an attribute without its parent element.")
    ("XTDE0050" :XT "A visible stylesheet parameter that is explicitly or implicitly mandatory has no value supplied when the stylesheet is primed; for a static parameter, prior to the static analysis phase.")
    ("XTTE3180" :XT "xsl:copy/@select selected more than one item.")
    ("XTSE0530" :XT "xsl:template/@priority is not a valid xs:decimal.")
    ("XTSE0550" :XT "xsl:template/@mode: empty list, repeated token, invalid token, or #all with others.")
    ("XTSE3440" :XT "A template rule inside xsl:override names #all or the unnamed mode (explicitly, via #default, or by omitting mode=).")
    ("XTSE3460" :XT "xsl:apply-imports in a template rule declared within xsl:override.")
    ("XTSE1205" :XT "xsl:key requires exactly one of `use` or non-empty content.")
    ("XTSE0812" :XT "xsl:namespace-alias prefix has no in-scope declaration.")
    ("XTSE0810" :XT "Two xsl:namespace-alias declarations share a literal namespace URI and import precedence but disagree on the target.")
    ("XTSE0910" :XT "xsl:namespace has select together with non-fallback content, or neither select nor content.")
    ("XTSE3125" :XT "xsl:break/xsl:on-completion cannot have both select and body.")
    ("XTSE0620" :XT "A variable-binding element (xsl:variable, xsl:param, xsl:with-param) has both select and non-empty content.")
    ("XTSE1015" :XT "An xsl:sort element with a select attribute has non-empty content.")
    ("XTSE1040" :XT "An xsl:perform-sort instruction with a select attribute has content other than xsl:sort and xsl:fallback.")
    ("XTSE3185" :XT "xsl:sequence, xsl:on-empty or xsl:on-non-empty has both a select attribute and a sequence constructor.")
    ("XTSE0270" :XT "The same NameTest appears in both an xsl:strip-space and an xsl:preserve-space declaration of the same import precedence.")
    ("XTSE0545" :XT "Two xsl:mode declarations of one mode at the same import precedence give conflicting explicit values for an attribute.")
    ("XTSE0710" :XT "A use-attribute-sets reference names an undefined xsl:attribute-set.")
    ;; XSLT 3.0 §19 streamability analysis (src/xslt/streamability.lisp, 2026-09-07)
    ("XTSE0730" :XT "An xsl:attribute-set with streamable=\"yes\" references, in use-attribute-sets, a set that does not specify streamable=\"yes\".")
    ("XTSE3155" :XT "An xsl:function with no xsl:param children has a streamability attribute with a value other than unclassified.")
    ("XTSE3430" :XT "A package contains a construct declared streamable that is not guaranteed-streamable by the streamability analysis.")
    ("XTSE0650" :XT "xsl:call-template/@name does not match any named template.")
    ("XTSE0630" :XT "A package contains more than one non-hidden binding of a global variable with the same name and the same import precedence, and none with that name at a higher precedence.")
    ("XTSE0660" :XT "A package contains more than one template with the same name and the same import precedence, and none with that name at a higher precedence.")
    ("XTDE0040" :XT "The stylesheet invocation's initial-template name does not match any named template, or names one that is not public or final.")
    ("XTDE0045" :XT "The stylesheet invocation's initial mode is not eligible as an initial mode (not public or final).")
    ;; NOT the Recommendation's code: the W3C XSLT 3.0 test suite's.
    ;; spec-queries finds it in neither the XSLT 3.0 text nor its error
    ;; list; the suite's glob-cxt-item-012 expects it (from W3C bug
    ;; 30173) for XSLT 3.0 §3.5.6 Declaring the Global Context Item's
    ;; "If the value required is specified, then there must be a global
    ;; context item.", for which the Recommendation names no code.
    ;; Declared here so the raise in MAKE-TRANSFORM-SCOPE-FOR is a
    ;; declared one (2026-09-10); its gloss says whose it is (decision
    ;; 1320, internal record of 2026-12-05), and so does the row, as data: :SOURCE names the
    ;; W3C XSLT 3.0 test suite (decision of 2026-12-05, internal record of 2026-12-06; SPEC-ERROR-CODE-
    ;; SOURCE, and tools/emit-rust.lisp carries it to the port).
    ("XTDE3086" :XT "The W3C XSLT 3.0 test suite's code (glob-cxt-item-012), not the Recommendation's, which names none: xsl:global-context-item specifies use=\"required\" and no global context item was supplied."
     :source :w3c-xslt30-test-suite)
    ("XTSE0680" :XT "xsl:call-template passes a non-tunnel parameter the called template does not declare as a non-tunnel parameter (not under XSLT 1.0 behavior).")
    ("XTSE0690" :XT "xsl:call-template does not supply a value for a required non-tunnel parameter.")
    ("XTSE0350" :XT "Unescaped left curly bracket in a fixed part of an attribute value template.")
    ("XTSE0370" :XT "Unescaped right curly bracket in a fixed part of an attribute value template.")
    ("XTDE1140" :XT "The effective value of xsl:analyze-string/@regex does not conform to the regular-expression syntax.")
    ("XTDE1145" :XT "The effective value of xsl:analyze-string/@flags is invalid.")
    ("XTTE3360" :XT "fn:accumulator-before/after called when the context item is not a node, or is an attribute/namespace node.")
    ("XTDE1310" :XT "A format-number picture string does not conform to F&O's sub-picture rules, evaluated within an XSLT stylesheet.")
    ("XTTE0510" :XT "xsl:apply-templates with no select attribute evaluated when the context item is not a node.")
    ;; The missing-static-checks arc (2026-10-04). Glosses are the REC's
    ;; own definitions, read with tools/spec-queries.lisp :error-definition.
    ("XTSE0085" :XT "Static error to use a reserved namespace in the name of any extension function or extension instruction, other than a function or instruction defined in this specification or in a normatively referenced specification. It is a static error to use a prefix bound to a reserved namespace in the [xsl:]extension-element-prefixes attribute.")
    ("XTSE0120" :XT "An xsl:stylesheet, xsl:transform, or xsl:package element must not have any text node children. (This rule applies after stripping of whitespace text nodes as described in 4.3 Stripping Whitespace from the Stylesheet.)")
    ("XTSE0805" :XT "Static error if an attribute on a literal result element is in the XSLT namespace, unless it is one of the attributes explicitly defined in this specification.")
    ("XTSE0808" :XT "Static error if a namespace prefix is used within the [xsl:]exclude-result-prefixes attribute and there is no namespace binding in scope for that prefix.")
    ("XTSE0809" :XT "Static error if the value #default is used within the [xsl:]exclude-result-prefixes attribute and the parent element of the [xsl:]exclude-result-prefixes attribute has no default namespace.")
    ("XTSE0840" :XT "Static error if the select attribute of the xsl:attribute element is present unless the element has empty content.")
    ("XTSE0870" :XT "Static error if the select attribute of the xsl:value-of element is present when the content of the element is non-empty.")
    ("XTSE0880" :XT "Static error if the select attribute of the xsl:processing-instruction element is present unless the element has empty content.")
    ("XTSE0940" :XT "Static error if the select attribute of the xsl:comment element is present unless the element has empty content.")
    ("XTSE0975" :XT "Static error if the value attribute of xsl:number is present unless the select, level, count, and from attributes are all absent.")
    ("XTSE1017" :XT "Static error if an xsl:sort element other than the first in a sequence of sibling xsl:sort elements has a stable attribute.")
    ("XTSE1060" :XT "Static error if the current-group function is used within a pattern.")
    ("XTSE1070" :XT "Static error if the current-grouping-key function is used within a pattern.")
    ("XTSE1130" :XT "Static error if the xsl:analyze-string instruction contains neither an xsl:matching-substring nor an xsl:non-matching-substring element.")
    ("XTSE1222" :XT "Static error if there are several xsl:key declarations in a package with the same key name and different effective values for the composite attribute.")
    ("XTSE1290" :XT "Static error if a named or unnamed decimal format contains two conflicting values for the same attribute in different xsl:decimal-format declarations having the same import precedence, unless there is another definition of the same attribute with higher import precedence.")
    ("XTSE1295" :XT "Static error if the character specified in the zero-digit attribute is not a digit or is a digit that does not have the numeric value zero.")
    ("XTSE1300" :XT "Static error if, for any named or unnamed decimal format, the variables representing characters used in a picture string do not each have distinct values. These variables are decimal-separator-sign, grouping-sign, percent-sign, per-mille-sign, digit-zero-sign, digit-sign, and pattern-separator-sign.")
    ("XTSE1430" :XT "Static error if there is no namespace bound to the prefix on the element bearing the [xsl:]extension-element-prefixes attribute or, when #default is specified, if there is no default namespace.")
    ("XTSE1570" :XT "xsl:output's method is no valid EQName, or an unprefixed one names no Serialization 3.1 method.")
    ("XTSE1560" :XT "Static error if two xsl:output declarations within an output definition specify explicit values for the same attribute (other than cdata-section-elements, suppress-indentation, and use-character-maps), with the values of the attributes being not equal, unless there is another xsl:output declaration within the same output definition that has higher import precedence and that specifies an explicit value for the same attribute.")
    ("XTSE3140" :XT "Static error if the select attribute of the xsl:try element is present and the element has children other than xsl:catch and xsl:fallback elements.")
    ("XTSE3150" :XT "Static error if the select attribute of the xsl:catch element is present unless the element has empty content.")
    ("XTSE3450" :XT "Static error if a variable declared with static=\"yes\" is inconsistent with another static variable of the same name that is declared earlier in stylesheet tree order and that has lower import precedence.")
    ;; --- XQuery Update Facility 3.0, Appendix D.1 (2026-10-23) ------
    ;; raised by the optional system cl-xml-vocabularies/xquery-update
    ;; (docs/backlog/xquery-update.xhtml); glosses are D.1's sentences
    ("XUST0001" :XU "It is a static error if an updating expression is used where the expression category rules prohibit it.")
    ("XUST0003" :XU "It is a static error if a Prolog contains more than one revalidation declaration.")
    ("XUTY0004" :XU "It is a type error if the insertion sequence of an insert expression contains an attribute node following a node that is not an attribute node.")
    ("XUTY0005" :XU "In an insert expression where into, as first into, or as last into is specified, it is a type error if the target expression returns a non-empty result that does not consist of a single element or document node.")
    ("XUTY0006" :XU "In an insert expression where before or after is specified, it is a type error if the target expression returns a non-empty result that does not consist of a single element, text, comment, or processing instruction node.")
    ("XUTY0007" :XU "It is a type error if the target expression of a delete expression does not return a sequence of zero or more nodes.")
    ("XUTY0008" :XU "In a replace expression, it is a type error if the target expression returns a non-empty result that does not consist of a single element, attribute, text, comment, or processing instruction node.")
    ("XUDY0009" :XU "In a replace expression where value of is not specified, it is a dynamic error if the node returned by the target expression does not have a parent.")
    ("XUTY0010" :XU "In a replace expression where value of is not specified and the target is an element, text, comment, or processing instruction node, it is a type error if the replacement sequence does not consist of zero or more element, text, comment, or processing instruction nodes.")
    ("XUTY0011" :XU "In a replace expression where value of is not specified and the target is an attribute node, it is a type error if the replacement sequence does not consist of zero or more attribute nodes.")
    ("XUTY0012" :XU "In a rename expression, it is a type error if the target expression returns a non-empty result that does not consist of a single element, attribute, or processing instruction node.")
    ("XUTY0013" :XU "In a copy modify expression, it is a type error if a source expression in the copy clause does not return a single node.")
    ("XUDY0014" :XU "In a copy modify expression, it is a dynamic error if the modify clause modifies any node that was not created by the copy clause.")
    ("XUDY0015" :XU "It is a dynamic error if any node is the target of more than one rename expression within the same query.")
    ("XUDY0016" :XU "It is a dynamic error if any node is the target of more than one replace expression (without value of being specified) within the same query.")
    ("XUDY0017" :XU "It is a dynamic error if any node is the target of more than one replace value of expression within the same query.")
    ("XUDY0021" :XU "It is a dynamic error if the XDM instance that would result from applying all the updates in a query violates any constraint specified in [XQuery and XPath Data Model (XDM) 3.0]. In this case, none of the updates in the query are made effective.")
    ("XUTY0022" :XU "It is a type error if an insert expression specifies the insertion of an attribute node into a document node.")
    ("XUDY0023" :XU "It is a dynamic error if an insert, replace, or rename expression affects an element node by introducing a new namespace binding that conflicts with one of its existing namespace bindings.")
    ("XUDY0024" :XU "It is a dynamic error if the effect of a set of updating expressions is to introduce conflicting namespace bindings into an element node.")
    ("XUST0026" :XU "It is a static error if a revalidation declaration in a Prolog specifies a revalidation mode that is not supported by the current implementation.")
    ("XUDY0027" :XU "It is a dynamic error if the target expression of an insert, replace, or rename expression evaluates to an empty sequence.")
    ("XUDY0029" :XU "In an insert expression where before or after is specified, it is a dynamic error if the node returned by the target expression does not have a parent.")
    ("XUDY0030" :XU "It is a dynamic error if an insert expression specifies the insertion of an attribute node before or after a child of a document node.")
    ("XUDY0031" :XU "It is a dynamic error if multiple calls to fn:put in the same snapshot specify the same URI (after resolution of relative URIs).")
    ("XUST0032" :XU "It is a static error if an %updating or %simple annotation is used on a VarDecl.")
    ("XUST0033" :XU "It is a static error to use more than one %updating or %simple annotation in a given annotation set.")
    ("XUST0034" :XU "It is a static error to use more than one updating function assertion in the function assertion set of a FunctionTest.")
    ("XUDY0037" :XU "It is a dynamic error if the pending update list returned by the modify expression of a CopyModifyExpr or TransformWithExpr contains a upd:put update primitive.")
    ("XUDY0038" :XU "It is a dynamic error if the function returned by the PrimaryExpr of a dynamic function invocation is an updating function, and the dynamic function invocation is not a partial function application.")
    ("FOUP0001" :XU "It is a dynamic error if the first operand of fn:put is not a node of a supported kind.")
    ("FOUP0002" :XU "It is a dynamic error if the second operand of fn:put is not a valid lexical representation of the xs:anyURI type.")
    ;; --- This engine's own (not W3C) -------------------------------
    ;; CXSR0001 (a schema holding an XSD 1.1 assertion, refused under
    ;; *STRICT-READINGS*) retired by internal record of 2026-11-24: assertions are evaluated
    ("CXSR0002" :CX "Under *STRICT-READINGS*, a schema holding an identity constraint (xs:unique, xs:key, xs:keyref) whose selector or field is outside the restricted XPath of XSD 1.1 Part 1 §3.11.6, or names an unresolved prefix or refer, or a refer that names no key or unique, is refused (DOM:+SKIPPED-REC-FEATURES+ :xsd-identity-constraint-paths).")
    ("CXSR0003" :CX "Under *STRICT-READINGS*, a schema holding an identity constraint (xs:unique, xs:key, xs:keyref) whose selector or field has a step in the xmlns namespace, which selects nothing, is refused (DOM:+SKIPPED-REC-FEATURES+ :xsd-identity-constraint-xmlns-steps).")
    ;; internal record of 2026-12-08 slice 3 (decision of 2026-12-09): the Unicode version packs' refusals
    ("CXUP0001" :CX "A run names a Unicode version that is installable (tools/unicode-pins.tsv) but whose pack is not installed in TEXT:*UNICODE-PACK-DIRECTORY*: refused, naming the pack and the command that builds it (TEXT:UNICODE-PACK-ABSENT).")
    ("CXUP0002" :CX "A run names an installed Unicode pack whose table file's SHA-256 is not its manifest's, or whose manifest records a source the pins do not pin: refused, naming the file and both hashes (TEXT:UNICODE-PACK-REFUSED)."))
  "Every W3C error code this engine raises, declared once.

   Consumed by: the drift guard in tools/spec-code-conformance.lisp,
   the Swift emitter (tools/emit-swift.lisp), and anything that needs
   to answer \"which codes can this engine produce?\" — a question
   that had no answer before this table existed.")

(defun spec-error-code-p (code)
  "T when CODE (a string or keyword) is declared."
  (let ((name (etypecase code
                (string code)
                (symbol (symbol-name code)))))
    (and (assoc name +spec-error-codes+ :test #'string=) t)))

(defun spec-error-code-description (code)
  (let ((name (etypecase code
                (string code)
                (symbol (symbol-name code)))))
    (third (assoc name +spec-error-codes+ :test #'string=))))

(defun spec-error-code-family (code)
  (let ((name (etypecase code
                (string code)
                (symbol (symbol-name code)))))
    (second (assoc name +spec-error-codes+ :test #'string=))))

(defun spec-error-code-source (code)
  "Whose code CODE (a string or keyword) is: :RECOMMENDATION, the default,
   for a code a W3C specification defines; otherwise the row's :SOURCE —
   :W3C-XSLT30-TEST-SUITE for XTDE3086, which the suite's glob-cxt-item-012
   expects and the XSLT 3.0 Recommendation names nowhere (decision of 2026-12-05,
   internal record of 2026-12-06). NIL for a code not declared."
  (let* ((name (etypecase code
                 (string code)
                 (symbol (symbol-name code))))
         (row (assoc name +spec-error-codes+ :test #'string=)))
    (and row (getf (cdddr row) :source :recommendation))))
