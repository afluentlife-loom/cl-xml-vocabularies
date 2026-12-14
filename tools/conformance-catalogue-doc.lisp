;;;; tools/conformance-catalogue-doc.lisp — the documentation section on
;;;; conformance the W3C suites do not cover (internal record of 2026-12-06, decision of 2026-12-05):
;;;; docs/conformance-beyond-the-w3c-suites.md, read from the conformance
;;;; catalogue (data/conformance-catalogue/, tools/conformance-catalogue.lisp)
;;;; and internal record of 2026-12-05's spec -> test edges (tools/spec-test-edges.lisp).
;;;;
;;;;   THE CASES BY SECTION: every section of a specification a catalogue
;;;;   case's ccx:spec-anchor reaches, by specification, with its title and the
;;;;   number of cases that reach it. The public page shows when cases were
;;;;   added (PLAN-DATE), never the producing record's number (internal record of 2026-12-08).
;;;;
;;;;   THE CODE-ONLY LIST: the sections src/ cites (spec-test-edges'
;;;;   CODE-SECTIONS) that no test reaches, counted with the edges that say a
;;;;   case TESTS a section — an error code's :defines edge, a catalogue
;;;;   case's anchor, a test set's section — and not with :cites, an error
;;;;   code a section only mentions (decision of 2026-12-06). Counted without the
;;;;   catalogue and with it: the difference is what the catalogue covers that
;;;;   the W3C suites do not.
;;;;
;;;; The page is RENDER of DATA; the gate label conformance-catalogue holds
;;;; the page to a fresh render where the corpora are present (its DOC cell).
;;;;
;;;; USAGE (a cold image with the engine loaded, the corpora linked):
;;;;   (load "tools/conformance-catalogue-doc.lisp")
;;;;   (conformance-catalogue-doc:write-page)

(defpackage #:conformance-catalogue-doc
  (:use #:cl)
  (:export #:data #:render #:write-page #:+page+ #:*spec-names*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-TEST-EDGES")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/spec-test-edges.lisp"))))

(in-package #:conformance-catalogue-doc)

(defparameter +page+ "docs/conformance-beyond-the-w3c-suites.md"
  "The page, relative to the system's directory.")

(defparameter *spec-names*
  '((:xslt-30 . "XSLT 3.0") (:xslt-40 . "XSLT 4.0")
    (:xpath-31 . "XPath 3.1") (:xpath-40 . "XPath 4.0")
    (:xquery-31 . "XQuery 3.1") (:xquery-40 . "XQuery 4.0")
    (:fn-31 . "Functions and Operators 3.1") (:fn-40 . "Functions and Operators 4.0")
    (:ser-31 . "Serialization 3.1") (:ser-40 . "Serialization 4.0")
    (:xdm-31 . "XDM 3.1") (:xdm-40 . "XDM 4.0")
    (:xquf-30 . "XQuery Update Facility 3.0")
    (:xsd-11-1 . "XML Schema 1.1 Part 1") (:xsd-11-2 . "XML Schema 1.1 Part 2"))
  "Each specification key's name on the page; a key not here is shown as its
   spec-queries key.")

(defun spec-name (key)
  (or (cdr (assoc key *spec-names*)) (string-downcase (symbol-name key))))

(defparameter +w3c-departures+
  '((:case "evaluate-042" :set "tests/insn/evaluate" :suites ("xslt30-test" "xslt40-test")
     :expects "XPST0008" :raises "XTDE3160" :decided "2026-12-10"
     :passages ((:xslt-30 "dynamic-xpath" "10.4 Dynamic XPath Evaluation"
                 "[ERR XTDE3160] It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification).")
                (:xslt-40 "dynamic-xpath" "Dynamic XPath Evaluation"
                 "[ERR XTDE3160] It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification)."))
     :reason "The string that xsl:evaluate evaluates, `$p1 + $p2`, refers to a variable `$p2` that nothing supplies, which is a static error in the target expression, and the specification says such an error is raised as XTDE3160."
     :suite "The suite contradicts itself: evaluate-012 and evaluate-013 were changed in 2017 to expect XTDE3160 for the same kind of error.")
    (:case "error-0600a" :set "tests/misc/error" :suites ("xslt30-test" "xslt40-test")
     :expects "XTTE0600" :raises "XTTE0590" :decided "2026-12-10"
     :passages ((:xslt-30 "parameter-type" "9.2.1 The Required Type of a Parameter"
                 "If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value as described in 9.2.2 Default Values of Parameters.")
                (:xslt-30 "parameter-type" "9.2.1 The Required Type of a Parameter"
                 "[ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter to its required type fails.")
                (:xslt-40 "parameter-type" "The Required Type of a Parameter"
                 "[ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter, or of the context item, does not match the required type, after applying any permitted conversions."))
     :reason "The test expects XTTE0600, an XSLT 2.0 code that XSLT 3.0 removed; in XSLT 3.0 a parameter's default value is used as its supplied value, so a default that does not convert to the parameter's type is XTTE0590."
     :suite "The test is marked XSLT20+ and its stylesheet declares version 2.0; XTTE0600 is defined in neither XSLT 3.0 nor the XSLT 4.0 draft.")
    (:case "function-40-903" :set "tests/decl/function" :suites ("xslt40-test")
     :expects "XTTE0600" :raises "XTTE0590" :decided "2026-12-10"
     :passages ((:xslt-40 "parameter-type" "The Required Type of a Parameter"
                 "If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value as described in 9.2.2 Default Values of Parameters.")
                (:xslt-40 "parameter-type" "The Required Type of a Parameter"
                 "[ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter, or of the context item, does not match the required type, after applying any permitted conversions.")
                (:xslt-40 "default-values-of-parameters" "Default Values of Parameters"
                 "The optional required attribute of xsl:param may be used to indicate whether a stylesheet parameter, template parameter, or function parameter is mandatory or optional."))
     :reason "The test expects XTTE0600, an XSLT 2.0 code the XSLT 4.0 draft does not define; an optional function parameter's default value is used as its supplied value, so a default that does not convert to the parameter's type is XTTE0590."
     :suite "The test was written in 2022 for XSLT 4.0's optional function parameters and expects the XSLT 2.0 code.")
    (:case "override-f-020" :set "tests/decl/override" :suites ("xslt30-test" "xslt40-test")
     :expects "XTSE0770 or XTSE3050" :raises "XTSE3055" :decided "2026-12-10"
     :passages ((:xslt-30 "package-overriding-components" "3.5.3.3 Overriding Components from a Used Package"
                 "[ERR XTSE3055] It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence, including any other overriding declaration in the package manifest of the using package.")
                (:xslt-40 "package-overriding-components" "Overriding Components from a Used Package"
                 "[ERR XTSE3055] It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence, including any other overriding declaration in the package manifest of the using package."))
     :reason "The stylesheet declares a function `p:f` inside xsl:override and another `p:f` of the same arity at its top level, which is exactly the condition the specification names XTSE3055; the test accepts only XTSE0770 or XTSE3050."
     :suite "XTSE3050 needs two components accepted from used packages, and nothing is accepted twice here; XTSE0770 holds only if an overriding declaration shares the package's import precedence, which the specification does not say.")
    (:case "error-0720a" :set "tests/misc/error" :suites ("xslt30-test" "xslt40-test")
     :expects "XTSE0720" :raises "XTDE0640" :decided "2026-12-11"
     :passages ((:xslt-30 "circularity" "9.11 Circular Definitions"
                 "However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.")
                (:xslt-30 "circularity" "9.11 Circular Definitions"
                 "In previous versions of this specification, self-reference among attribute sets was defined as a static error. In XSLT 3.0 it is not always detectable statically, because attribute sets can bind to each other across package boundaries.")
                (:xslt-30 "circularity" "9.11 Circular Definitions"
                 "[ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error. However, as with all other dynamic errors, an implementation will signal the error only if it actually executes the instructions and expressions that participate in the circularity.")
                (:xslt-40 "circularity" "Circular Definitions"
                 "However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error."))
     :reason "The attribute set `aset1` names itself in its own use-attribute-sets, and xsl:copy uses it; XSLT 3.0 made such a self-reference an error when the set is evaluated, XTDE0640, in place of XSLT 2.0's compile-time XTSE0720, so the engine raises XTDE0640 as the transformation runs."
     :suite "The test is marked XSLT20+ and its stylesheet declares version 2.0; XTSE0720 is defined in neither XSLT 3.0 nor the XSLT 4.0 draft.")
    (:case "error-0720b" :set "tests/misc/error" :suites ("xslt30-test" "xslt40-test")
     :expects "XTSE0720" :raises "XTDE0640" :decided "2026-12-11"
     :passages ((:xslt-30 "circularity" "9.11 Circular Definitions"
                 "However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.")
                (:xslt-40 "circularity" "Circular Definitions"
                 "[ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error."))
     :reason "The attribute sets `aset1` and `aset2` name each other, and xsl:copy uses `aset1`; as for error-0720a, XSLT 3.0 makes this an error when the set is evaluated, XTDE0640, not XSLT 2.0's compile-time XTSE0720."
     :suite "As error-0720a: marked XSLT20+, a version 2.0 stylesheet, expecting a code XSLT 3.0 and the XSLT 4.0 draft do not define.")
    (:case "error-0720c" :set "tests/misc/error" :suites ("xslt30-test" "xslt40-test")
     :expects "XTSE0720" :raises "XTDE0640" :decided "2026-12-11"
     :passages ((:xslt-30 "circularity" "9.11 Circular Definitions"
                 "However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.")
                (:xslt-40 "circularity" "Circular Definitions"
                 "[ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error."))
     :reason "The attribute set `a` names itself, and xsl:element uses it; as for error-0720a, XSLT 3.0 makes this an error when the set is evaluated, XTDE0640, not XSLT 2.0's compile-time XTSE0720."
     :suite "As error-0720a: marked XSLT20+, a version 2.0 stylesheet, expecting a code XSLT 3.0 and the XSLT 4.0 draft do not define.")
    (:case "error-0720d" :set "tests/misc/error" :suites ("xslt30-test" "xslt40-test")
     :expects "XTSE0720" :raises "XTDE0640" :decided "2026-12-11"
     :passages ((:xslt-30 "circularity" "9.11 Circular Definitions"
                 "However, because such self-references have no practical utility, any requirement to evaluate an attribute set in the course of its own evaluation is considered an error.")
                (:xslt-40 "circularity" "Circular Definitions"
                 "[ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error."))
     :reason "The attribute sets `a`, `b` and `c` name each other in a cycle of three, and xsl:element uses `a`; as for error-0720a, XSLT 3.0 makes this an error when the set is evaluated, XTDE0640, not XSLT 2.0's compile-time XTSE0720."
     :suite "As error-0720a: marked XSLT20+, a version 2.0 stylesheet, expecting a code XSLT 3.0 and the XSLT 4.0 draft do not define.")
    (:case "sx-gc-eq-016" :set "tests/strm/sx-GeneralComp-eq" :suites ("xslt40-test")
     :expects "true" :raises "false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal.")
                (:xslt-40 "backwards-3.0" "XSLT 3.0 Compatibility Mode"
                 "In this specification, no differences are defined for XSLT 3.0 behavior. An XSLT 4.0 processor will therefore produce the same results whether the effective version of an element is set to 3.0 or 4.0."))
     :reason "The stylesheet compares a computed xs:double, `(@value*2)`, with the decimal 8.64; XPath 4.0 compares mixed numeric types as xs:decimal, and the double nearest 8.64 is not 8.64, so the comparison is false."
     :suite "The case keeps XPath 3.1's comparison as xs:double; an XSLT 4.0 processor reads its version 3.0 stylesheet by 4.0's rules.")
    (:case "sx-gc-eq-020" :set "tests/strm/sx-GeneralComp-eq" :suites ("xslt40-test")
     :expects "true" :raises "false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal."))
     :reason "As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal."
     :suite "As sx-gc-eq-016.")
    (:case "sx-gc-eq-021" :set "tests/strm/sx-GeneralComp-eq" :suites ("xslt40-test")
     :expects "true" :raises "false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal."))
     :reason "As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal."
     :suite "As sx-gc-eq-016.")
    (:case "sx-gc-eq-116" :set "tests/strm/sx-GeneralComp-eq" :suites ("xslt40-test")
     :expects "true" :raises "false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal."))
     :reason "As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal."
     :suite "As sx-gc-eq-016.")
    (:case "sx-gc-eq-120" :set "tests/strm/sx-GeneralComp-eq" :suites ("xslt40-test")
     :expects "true" :raises "false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal."))
     :reason "As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal."
     :suite "As sx-gc-eq-016.")
    (:case "sx-gc-eq-121" :set "tests/strm/sx-GeneralComp-eq" :suites ("xslt40-test")
     :expects "true" :raises "false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal."))
     :reason "As sx-gc-eq-016: a computed xs:double compared with a decimal literal is compared as xs:decimal."
     :suite "As sx-gc-eq-016.")
    (:case "sx-if-213" :set "tests/strm/sx-IfExpr" :suites ("xslt40-test")
     :expects "the branch taken when true" :raises "the branch taken when false" :decided "2026-12-11"
     :passages ((:fn-40 "comp.numeric" "Comparing numeric values"
                 "Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal."))
     :reason "The condition `(PRICE ! (.+1)) = 5.95` compares a computed xs:double with a decimal literal, which XPath 4.0 compares as xs:decimal; as for sx-gc-eq-016, it is false."
     :suite "As sx-gc-eq-016.")
    (:case "error-XPTY0019a" :set "tests/misc/error" :suites ("xslt40-test")
     :expects "XPTY0019 or XPTY0020" :raises "XPTY0004" :decided "2026-12-11"
     :passages ((:xpath-40 "id-path-operator" "Path Operator (/)"
                 "Error code XPTY0019 is replaced by XPTY0004."))
     :reason "`$i/@val` applies a path to an item that is not a node, which XPath 4.0 makes XPTY0004."
     :suite "The case keeps the XPath 3.1 codes; an XSLT 4.0 processor reads its version 2.0 stylesheet by 4.0's rules.")
    (:case "error-XPTY0020a" :set "tests/misc/error" :suites ("xslt40-test")
     :expects "XPTY0020" :raises "XPTY0004" :decided "2026-12-11"
     :passages ((:xpath-40 "id-axis-steps" "Axis Steps"
                 "Error code XPTY0020 is replaced by XPTY0004."))
     :reason "An axis step is applied when the context item is not a node, which XPath 4.0 makes XPTY0004."
     :suite "As error-XPTY0019a.")
    (:case "error-XPTY0020b" :set "tests/misc/error" :suites ("xslt40-test")
     :expects "XPTY0020" :raises "XPTY0004" :decided "2026-12-11"
     :passages ((:xpath-40 "id-axis-steps" "Axis Steps"
                 "Error code XPTY0020 is replaced by XPTY0004."))
     :reason "As error-XPTY0020a: an axis step on an item that is not a node is XPTY0004 in XPath 4.0."
     :suite "As error-XPTY0019a.")
    (:case "context-item-911" :set "tests/decl/context-item" :suites ("xslt40-test")
     :expects "XPTY0019" :raises "XPTY0004" :decided "2026-12-11"
     :passages ((:xpath-40 "id-path-operator" "Path Operator (/)"
                 "Error code XPTY0019 is replaced by XPTY0004."))
     :reason "A path is applied to an item that is not a node, which XPath 4.0 makes XPTY0004."
     :suite "As error-XPTY0019a.")
    (:case "analyze-string-085" :set "tests/insn/analyze-string" :suites ("xslt40-test")
     :expects "XPTY0020" :raises "XPTY0004" :decided "2026-12-11"
     :passages ((:xpath-40 "id-axis-steps" "Axis Steps"
                 "Error code XPTY0020 is replaced by XPTY0004."))
     :reason "Inside xsl:matching-substring the context item is a string, and an axis step on it is XPTY0004 in XPath 4.0."
     :suite "As error-XPTY0019a.")
    (:case "base-uri-051a" :set "tests/fn/base-uri" :suites ("xslt40-test")
     :expects "the entity's content" :raises "FODC0016" :decided "2026-12-11"
     :passages ((:fn-40 "func-doc" "fn:doc"
                 "Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, or documents referenced using xsi:schemaLocation or XInclude elements). Type: xs:boolean Default: fn:false()")
                (:fn-40 "func-doc" "fn:doc"
                 "A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true."))
     :reason "fn:doc reads a document with an external entity without setting trust-external, whose default is false, so the entity is not fetched and the error is FODC0016."
     :suite "The case does not set trust-external; an XSLT 4.0 processor reads its version 3.0 stylesheet by 4.0's rules.")
    (:case "base-uri-051b" :set "tests/fn/base-uri" :suites ("xslt40-test")
     :expects "the entity's content" :raises "FODC0016" :decided "2026-12-11"
     :passages ((:fn-40 "func-doc" "fn:doc"
                 "A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true."))
     :reason "As base-uri-051a, through fn:document, which takes fn:doc's options."
     :suite "As base-uri-051a.")
    (:case "catalog-004" :set "tests/misc/catalog" :suites ("xslt40-test")
     :expects "the stylesheets read" :raises "FODC0016" :decided "2026-12-11"
     :passages ((:fn-40 "func-doc" "fn:doc"
                 "A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true."))
     :reason "As base-uri-051a: a stylesheet read with document() uses an external entity, and trust-external is not set."
     :suite "As base-uri-051a.")
    (:case "catalog-012" :set "tests/misc/catalog" :suites ("xslt40-test")
     :expects "the stylesheets read" :raises "FODC0016" :decided "2026-12-11"
     :passages ((:fn-40 "func-doc" "fn:doc"
                 "A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true."))
     :reason "As base-uri-051a: a stylesheet read with document() uses an external entity, and trust-external is not set."
     :suite "As base-uri-051a.")
    (:case "docbook-001" :set "tests/misc/docbook" :suites ("xslt40-test")
     :expects "the transformed article" :raises "FODC0016" :decided "2026-12-11"
     :passages ((:fn-40 "func-doc" "fn:doc"
                 "Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, or documents referenced using xsi:schemaLocation or XInclude elements). Type: xs:boolean Default: fn:false()"))
     :reason "As base-uri-051a: the DocBook stylesheets read a document with an external DTD, and trust-external is not set."
     :suite "As base-uri-051a.")
    (:case "docbook-002" :set "tests/misc/docbook" :suites ("xslt40-test")
     :expects "the transformed article" :raises "FODC0016" :decided "2026-12-11"
     :passages ((:fn-40 "func-doc" "fn:doc"
                 "Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, or documents referenced using xsi:schemaLocation or XInclude elements). Type: xs:boolean Default: fn:false()"))
     :reason "As docbook-001."
     :suite "As base-uri-051a.")
    (:case "evaluate-015" :set "tests/insn/evaluate" :suites ("xslt40-test")
     :expects "the evaluated result" :raises "XTDE3175" :decided "2026-12-11"
     :passages ((:xslt-40 "incompatibilities" "Incompatibilities with XSLT 3.0"
                 "The trusted attribute of xsl:evaluate is new in XSLT 4.0, and its default value is no. The target expression therefore has no access to external resources unless the stylesheet specifies trusted=\"yes\"."))
     :reason "The xsl:evaluate has no trusted attribute, whose default is no, so the function its expression calls, which itself uses xsl:evaluate, is sandboxed and refused."
     :suite "The case relies on XSLT 3.0's unrestricted xsl:evaluate.")
    (:case "si-fork-814" :set "tests/strm/si-fork" :suites ("xslt40-test")
     :expects "XTDE3365" :raises "XQDY0137" :decided "2026-12-11"
     :passages ((:xpath-40 "id-map-constructors" "Map Constructors"
                 "If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137]."))
     :reason "A map constructor has two equal keys, which XPath 4.0 makes XQDY0137; the XSLT 4.0 draft gives the map constructor no rule of its own."
     :suite "The case keeps XSLT 3.0's XTDE3365.")
    (:case "sx-MapExpr-007" :set "tests/strm/sx-MapExpr" :suites ("xslt40-test")
     :expects "XTDE3365" :raises "XQDY0137" :decided "2026-12-11"
     :passages ((:xpath-40 "id-map-constructors" "Map Constructors"
                 "If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137]."))
     :reason "As si-fork-814."
     :suite "As si-fork-814.")
    (:case "character-map-026" :set "tests/decl/character-map" :suites ("xslt40-test")
     :expects "map{…}" :raises "{…}" :decided "2026-12-11"
     :passages ((:ser-40 "adaptive-output" "Adaptive Output Method"
                 "A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword, that is in the format {key:value, key:value, ...}."))
     :reason "A map serialized by the adaptive method is written without the `map` keyword in Serialization 4.0."
     :suite "The case keeps Serialization 3.1's `map{…}`.")
    (:case "result-document-0304" :set "tests/insn/result-document" :suites ("xslt40-test")
     :expects "map{…}" :raises "{…}" :decided "2026-12-11"
     :passages ((:ser-40 "adaptive-output" "Adaptive Output Method"
                 "A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword, that is in the format {key:value, key:value, ...}."))
     :reason "As character-map-026."
     :suite "As character-map-026.")
    (:case "format-date-en-029" :set "tests/fn/format-date-en" :suites ("xslt40-test")
     :expects "a year read without year zero" :raises "a year read with year zero" :decided "2026-12-11"
     :passages ((:fn-40 "date-time-duration-conformance" "Limits and precision"
                 "In the 4.0 version of this specification, the value space includes values with year zero, and casting from xs:string accepts year zero in the lexical representation."))
     :reason "The year -0055 is 56 BC once the value space has a year zero, and is formatted so."
     :suite "The case keeps XSD 1.0's reading, which has no year zero.")
    (:case "variable-0120" :set "tests/decl/variable" :suites ("xslt40-test")
     :expects "XPST0008" :raises "XTDE0640" :decided "2026-12-11"
     :passages ((:xslt-40 "global-variables" "Global Variables and Parameters"
                 "In XSLT 4.0, a global variable is in scope within its own definition."))
     :reason "A global variable refers to its own name in its select; in XSLT 4.0 that is a reference to itself, a circularity."
     :suite "The case keeps XSLT 3.0's rule, under which the variable is not in scope there.")
    (:case "function-1018" :set "tests/decl/function" :suites ("xslt40-test")
     :expects "XTSE0090 or an empty result" :raises "XPTY0004" :decided "2026-12-11"
     :passages ((:xslt-40 "constructing-sequences" "The xsl:sequence Instruction"
                 "An as attribute is available on the xsl:sequence instruction."))
     :reason "`xsl:sequence as=\"xs:integer\"` is allowed in XSLT 4.0, and the string `banana` does not match it."
     :suite "The case's own description says the attribute is no longer allowed, which was XSLT 3.0's rule.")
    (:case "match-286" :set "tests/attr/match" :suites ("xslt40-test")
     :expects "every line refused" :raises "six lines compiled" :decided "2026-12-11"
     :passages ((:xslt-40 "node-patterns" "XNode Patterns"
                 "If two functions are called, for example doc('a.xml')/id('abc'), it is no longer necessary to put the second call in parentheses."))
     :reason "Six of the lines the case lists as invalid are XSLT 4.0 patterns: a function argument may be any constant, so `key('k', -1)`, `key('k', true())` and `doc(true())` are allowed; a second function call needs no parentheses, so `$v/id('aa')` and `doc('a.xml')/id('x')` are allowed; and `{}` is an empty map pattern."
     :suite "The case's list of invalid patterns keeps XSLT 3.0's pattern grammar."))
  "The W3C test cases this engine fails ON PURPOSE because it follows the
   specification's text where the case does not (internal record of 2026-12-10; decisions of 2026-12-10,
   2392, 2393; internal record of 2026-12-11, decision of 2026-12-11, the error-0720 cases; internal record of 2026-12-11,
   decision of 2026-12-11, the 27 cases whose lower-version stylesheet, at the 4.0
   level, is read by XSLT 4.0's rules — XPath 4.0, F&O 4.0 and Serialization
   4.0 passages among them, their quotes in internal record of 2026-12-11/runs/quotes/quotes.log): each (:CASE name :SET the test set's directory :SUITES the
   W3C suites holding it :EXPECTS the case's code(s) :RAISES the engine's
   :DECIDED the date :PASSAGES ((KEY ANCHOR TITLE TEXT)...) the governing
   text, each TEXT verbatim as tools/spec-queries.lisp reads it
   (internal record of 2026-12-10, internal record of 2026-12-11/quotes.log) :REASON one plain sentence
   :SUITE what is wrong with the case). The bookings in test/ carry the same
   reasons; this table is their public face. The page names no decision or
   working record (decisions of 2026-12-06, 2026-12-06).")

(defun departure-link (key anchor)
  "The public URL of section ANCHOR of KEY's specification (XSLT 3.0's
   Recommendation; the XSLT 4.0, XPath 4.0, Functions and Operators 4.0 and
   Serialization 4.0 editor's drafts, at the addresses tools/spec-convert.lisp
   reads them from)."
  (ecase key
    (:xslt-30 (format nil "https://www.w3.org/TR/2017/REC-xslt-30-20170608/#~a" anchor))
    (:xslt-40 (format nil "https://qt4cg.org/specifications/xslt-40/Overview.html#~a" anchor))
    (:xpath-40 (format nil "https://qt4cg.org/specifications/xquery-40/xpath-40.html#~a" anchor))
    (:fn-40 (format nil "https://qt4cg.org/specifications/xpath-functions-40/Overview.html#~a" anchor))
    (:ser-40 (format nil "https://qt4cg.org/specifications/xslt-xquery-serialization-40/Overview.html#~a" anchor))))

(defun data (&key (edges (spec-test-edges:edges)) (code (spec-test-edges:code-sections)))
  "The page's numbers, a plist:
   :CASES the catalogue's cases (distinct case names over its edges);
   :PLANS ((PLAN . CASES)...) by the producing plan its case name begins with;
   :SECTIONS ((KEY ID TITLE CASES PLANS)...) every section a catalogue edge
     reaches, by specification (*SPEC-NAMES*' order) then id;
   :GHOSTS the catalogue's citations no section holds (the label reds them);
   :CODE-ONLY ((KEY CITED BEFORE AFTER)...) per specification src/ cites:
     sections cited, and of them those no TESTING edge reaches without the
     catalogue (BEFORE) and with it (AFTER) — a testing edge any role but
     :cites (decision of 2026-12-06);
   :MOVED ((KEY ID TITLE)...) the sections the catalogue takes off that list;
   :REMAINING ((KEY ID TITLE)...) the sections still on it."
  (let* ((catalogue (remove :catalogue edges :key #'first :test-not #'eq))
         (testing (remove :cites edges :key #'seventh))
         (others (remove :catalogue testing :key #'first))
         (cases (make-hash-table :test 'equal))
         (by-section (make-hash-table :test 'equal))
         (keys (remove-duplicates (append (mapcar #'car *spec-names*)
                                          (loop for (k) being the hash-keys of code collect k)
                                          (mapcar #'fifth catalogue))
                                  :from-end t)))
    (dolist (e catalogue)
      (destructuring-bind (source suite set case key section &rest more) e
        (declare (ignore source suite set more))
        (setf (gethash case cases) t)
        (when section
          (push case (gethash (cons key section) by-section)))))
    (flet ((plan-of (case) (subseq case 0 (min 9 (length case))))
           (reached (edge-list)
             (let ((h (make-hash-table :test 'equal)))
               (dolist (e edge-list h)
                 (when (sixth e) (setf (gethash (cons (fifth e) (sixth e)) h) t)))))
           (title (key id) (or (ignore-errors (gethash id (spec-test-edges:section-titles key))) "")))
      (let* ((with (reached testing))
             (without (reached others))
             (cited (loop for k being the hash-keys of code collect k))
             (plans (make-hash-table :test 'equal)))
        (loop for c being the hash-keys of cases do (incf (gethash (plan-of c) plans 0)))
        (list :cases (hash-table-count cases)
              :plans (sort (loop for p being the hash-keys of plans using (hash-value n) collect (cons p n))
                           #'string< :key #'car)
              :sections (loop for key in keys
                              nconc (sort (loop for (k . id) being the hash-keys of by-section using (hash-value cs)
                                                when (eq k key)
                                                  collect (let ((distinct (remove-duplicates cs :test #'string=)))
                                                            (list key id (title key id) (length distinct)
                                                                  (sort (remove-duplicates (mapcar #'plan-of distinct) :test #'string=)
                                                                        #'string<))))
                                          #'string< :key #'second))
              :ghosts (sort (remove-duplicates (mapcar #'eighth (remove-if #'sixth catalogue)) :test #'string=)
                            #'string<)
              :code-only (loop for key in keys
                               for mine = (remove key cited :key #'car :test-not #'eq)
                               when mine
                                 collect (list key (length mine)
                                               (count-if-not (lambda (s) (gethash s without)) mine)
                                               (count-if-not (lambda (s) (gethash s with)) mine)))
              :moved (loop for key in keys
                           nconc (sort (loop for s in cited
                                             when (and (eq (car s) key) (not (gethash s without)) (gethash s with))
                                               collect (list key (cdr s) (title key (cdr s))))
                                       #'string< :key #'second))
              :remaining (loop for key in keys
                               nconc (sort (loop for s in cited
                                                 when (and (eq (car s) key) (not (gethash s with)))
                                                   collect (list key (cdr s) (title key (cdr s))))
                                           #'string< :key #'second)))))))

(defun cell (text)
  "TEXT for a table cell: a | escaped, whitespace one space."
  (with-output-to-string (o)
    (loop with space = nil
          for ch across text
          do (cond ((member ch '(#\Space #\Tab #\Newline #\Return)) (setf space t))
                   (t (when space (write-char #\Space o) (setf space nil))
                      (when (char= ch #\|) (write-char #\\ o))
                      (write-char ch o))))))

(defun plan-date (plan)
  "The date PLAN (\"plan-NNNN\") was opened, \"YYYY-MM-DD\", read from its
   record's opened attribute in internal record docs/investigations/, or \"undated\" where
   the tree holds no such record. The public page shows when cases were
   added, never the record's number (decisions of 2026-12-06, 2026-12-06)."
  (let ((record (first (directory (merge-pathnames
                                   (parse-namestring (format nil "docs/investigations/~a-*.xml" plan))
                                   (asdf:system-source-directory :cl-xml-vocabularies))))))
    (or (and record
             (with-open-file (in record :external-format :utf-8)
               (let* ((head (make-string 4000))
                      (head (subseq head 0 (read-sequence head in)))
                      (at (search "opened=\"" head)))
                 (and at (subseq head (+ at 8) (+ at 18))))))
        "undated")))

(defun render (data)
  "The page for DATA (DATA's plist), a string."
  (with-output-to-string (o)
    (format o "<!-- made: generated -->~%# Conformance beyond the W3C suites~%~%")
    (format o "The W3C test suites (QT3, QT4, xslt30-test, xslt40-test) do not test every~%~
               rule this engine implements. For each rule the project takes up, every way~%~
               into the rule is enumerated and each combination's expected answer is derived~%~
               from the specification text. The combinations whose answer the text decides~%~
               are kept as test cases in the W3C suites' own formats, in `data/conformance-catalogue/`:~%~
               `xslt/catalog.xml` in xslt30-test's catalogue schema, `qt/catalog.xml` in~%~
               qt4tests'. Any processor's harness for those suites can run them.~%~%")
    (format o "Each case names, in its `ccx:spec-anchor` attribute (namespace~%~
               `urn:cl-xml-vocabularies:conformance-catalogue`), the sections of the~%~
               specifications that decide its answer.~%~%~
               **Case names.** Every case's name begins with `plan-` and a four-digit~%~
               number, as in `plan-0797-recc-dyn-body-call-xquery-4.0`. The number is that~%~
               of the project's internal working record that produced the case; those~%~
               records are not published, and the prefix only keeps apart the names of~%~
               cases written at different times. Read the rest of the name for what the~%~
               case tests. The same names appear wherever a case is cited, as on~%~
               [Where the specifications leave a choice](where-the-specifications-leave-a-choice.md).~%~%~
               This engine's test run executes every case through its W3C drivers (the~%~
               `conformance-catalogue` suite); a case it fails is listed with its reason in~%~
               `test/conformance-catalogue.sexp`.~%~%")
    (let ((by-date '()))
      (loop for (plan . n) in (getf data :plans)
            do (let ((cell (assoc (plan-date plan) by-date :test #'string=)))
                 (if cell (incf (cdr cell) n) (push (cons (plan-date plan) n) by-date))))
      (setf by-date (sort by-date #'string< :key #'car))
      (format o "**~:D cases**, added on ~D day~:P.~%~%| added | cases |~%|---|---:|~%"
              (getf data :cases) (length by-date))
      (loop for (date . n) in by-date do (format o "| ~a | ~:D |~%" date n)))
    (format o "~%## What the catalogue adds~%~%~
               A section is *code-only* when the source code cites it and no test reaches it.~%~
               A test reaches a section through a W3C case whose expected error code the~%~
               section defines, a W3C test set mapped to the section, or a catalogue case~%~
               that names it. An error code a section only mentions does not count.~%~
               Before is the count without the catalogue; after is the count with it.~%~%~
               | specification | sections cited | code-only before | code-only after |~%|---|---:|---:|---:|~%")
    (loop for (key cited before after) in (getf data :code-only)
          do (format o "| ~a | ~:D | ~:D | ~:D |~%" (spec-name key) cited before after))
    (flet ((total (i) (reduce #'+ (getf data :code-only) :key (lambda (r) (nth i r)))))
      (format o "| **all** | **~:D** | **~:D** | **~:D** |~%" (total 1) (total 2) (total 3)))
    (format o "~%## The cases by section~%~%~
               Every section a catalogue case names, with the number of cases that name it.~%")
    (loop for (key . rows) in (let ((groups '()))
                                (dolist (s (getf data :sections) (nreverse groups))
                                  (if (eq (first s) (car (first groups)))
                                      (setf (cdr (first groups)) (append (cdr (first groups)) (list s)))
                                      (push (list (first s) s) groups))))
          do (format o "~%### ~a~%~%| section | title | cases |~%|---|---|---:|~%" (spec-name key))
             (loop for (nil id title n) in rows
                   do (format o "| `~a` | ~a | ~:D |~%" id (cell title) n)))
    (format o "~%## Sections the catalogue takes off the code-only list~%~%~
               ~:D section~:P the source code cites that only a catalogue case tests.~%~%~
               | specification | section | title |~%|---|---|---|~%"
            (length (getf data :moved)))
    (loop for (key id title) in (getf data :moved)
          do (format o "| ~a | `~a` | ~a |~%" (spec-name key) id (cell title)))
    (format o "~%## Sections still code-only~%~%~
               ~:D section~:P the source code cites that no test reaches yet: where cases~%~
               can be added next.~%~%| specification | section | title |~%|---|---|---|~%"
            (length (getf data :remaining)))
    (loop for (key id title) in (getf data :remaining)
          do (format o "| ~a | `~a` | ~a |~%" (spec-name key) id (cell title)))
    (when (getf data :ghosts)
      (format o "~%## Anchors no section holds~%~%~{- `~a`~%~}" (getf data :ghosts)))
    (format o "~%## W3C test cases this engine fails on purpose~%~%~
               Where a W3C test case expects an answer the specification's text does not give,~%~
               this engine gives the text's answer and the case is counted as failed. Each such~%~
               case is listed here with the code it expects, the code this engine raises, the~%~
               passage that decides it, and why.~%")
    (dolist (d +w3c-departures+)
      (format o "~%### ~a~%~%| | |~%|---|---|~%| suites | ~{~a~^, ~} (`~a`) |~%| expects | ~a |~%| this engine raises | ~a |~%| decided | ~a |~%~%"
              (getf d :case) (getf d :suites) (getf d :set) (cell (getf d :expects))
              (getf d :raises) (getf d :decided))
      (loop for (key anchor title text) in (getf d :passages)
            do (format o "> ~a~%>~%> — [~a, ~a](~a)~%~%" text (spec-name key) title (departure-link key anchor)))
      (format o "**Why.** ~a~%~%**The case.** ~a~%" (getf d :reason) (getf d :suite)))
    (format o "~%---~%~%This page is written by `tools/conformance-catalogue-doc.lisp` (`write-page`)~%~
               from the catalogue and `tools/spec-test-edges.lisp`'s edges. Change the~%~
               catalogue's candidates files or the generators, then write the page again.~%")))

(defun write-page (&key (data nil data-p) (page +page+))
  "Write RENDER of DATA (by default DATA's own) to PAGE (relative to the
   system's directory); the path. REFUSES first, by
   SPEC-TEST-EDGES:SUITE-CORPUS-ABSENT naming the suite, when a suite the
   edges read has no corpus here: its cases would be missing, and the page
   would credit their sections to the catalogue alone (internal record of 2026-12-07;
   internal record of 2026-12-07's question 2). Nothing is written then."
  (spec-test-edges:require-corpora)
  (let ((path (asdf:system-relative-pathname :cl-xml-vocabularies page))
        (text (render (if data-p data (data)))))
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    path))
