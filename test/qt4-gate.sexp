;;;; test/qt4-gate.sexp — the qt4tests corpus booked for the gate (test/gate-40.lisp).
;;;; Measured 2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —
;;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])
(:corpus :qt4tests
 :measured "2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17"
 :sets
 (
  ("fn/abs.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/adjust-date-to-timezone.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/adjust-dateTime-to-timezone.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/adjust-time-to-timezone.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/all-different.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/all-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/analyze-string.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/apply.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/atomic-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/atomic-type-annotation.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/available-environment-variables.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/avg.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/base-uri.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/boolean.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/build-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/build-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/ceiling.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/char.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/characters.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/civil-timezone.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/codepoint-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/codepoints-to-string.xml" :fail nil :skip 10
   :reason "clean")
  ("fn/collation.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/collation-available.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/collation-key.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/collection.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/compare.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/concat.xml" :fail nil :skip 5
   :reason "clean")
  ("fn/contains.xml" :fail ("fn-contains-47") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("fn/contains-subsequence.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/contains-token.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/count.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/csv-doc.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/csv-to-xml.xml" :fail ("csv-to-xml-902") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("fn/current-date.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/current-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/current-time.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/data.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/day-from-date.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/day-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/days-from-duration.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/days-in-month.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/decode-from-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/deep-equal.xml" :fail ("K2-SeqDeepEqualFunc-38"
                              "deep-equal-40-function-items-061"
                              "deep-equal-40-function-items-063"
                              "deep-equal-40-function-items-078"
                              "deep-equal-40-function-items-089"
                              "deep-equal-40-function-items-090"
                              "deep-equal-40-function-items-094"
                              "deep-equal-40-function-items-095"
                              "deep-equal-40-function-items-102"
                              "deep-equal-40-function-items-106"
                              "deep-equal-40-function-items-111"
                              "deep-equal-40-functions-017"
                              "deep-equal-40-idref-property-002"
                              "deep-equal-40-nilled-property-001"
                              "deep-equal-40-normalize-unicode-006") :skip 4
   :reason "15 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 12 a wrong answer; 2 an error the case expects is not raised; 1 another error raised; 3 of them +DEEP-EQUAL-DRAFT-READING-BOOKINGS+ (corpus vs draft on fn:deep-equal (spec:fn-40#func-deep-equal “fn:deep-equal”): normalization-form is `Type: xs:string' and `as for the corresponding argument of fn:normalize-unicode', so 'KFC' is FOCH0003; with type-variety false a simple-content element meets a complex-content copy, and the element rule's content conditions (`Both element nodes are annotated as having simple content' or both complex) leave them unequal, internal record plan-0003 S4). Hand (FA4a, 2026-10-18): K2-SeqDeepEqualFunc-38 is corpus vs draft — it compares elements typed element-only, mixed and empty and expects false, 3.1's rule; F&O 4.0 §2.2.4 fn:deep-equal: `Both nodes are annotated as having complex content. For this purpose complex content means a complex type whose variety is mixed, element-only, or empty', then the significant children, which are equal. deep-equal-40-functions-001 … -008: F&O 4.0's function-item equivalence, not built (FOTY0015 as 3.1). id-property / idref-property / nilled-property: (internal record plan-0003 S4, 2026-10-26) is-id and is-idrefs are carried (FN::%NODE-ID-KIND) and the two options applied, so id-property-001 passes; idref-property-002 and nilled-property-001 are the content conditions (+DEEP-EQUAL-DRAFT-READING-BOOKINGS+). normalize-unicode-006: `KFC' is FOCH0003, fn:normalize-unicode's own error, which the option's value is `as for'; the case accepts XPTY0004 or FOJS0002")
  ("fn/default-collation.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/default-language.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/distinct-ordered-nodes.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/distinct-values.xml" :fail nil :skip 5
   :reason "clean")
  ("fn/divide-decimals.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/doc.xml" :fail ("fn-doc-40-066" "fn-doc-40-067") :skip 1
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +DOC-XSD-VALIDATION-ERROR-CODE-BOOKINGS+ (corpus vs draft: an invalid document under fn:doc's xsd-validation expects FODC0002, and spec:fn-40#func-doc “fn:doc” says `A dynamic error is raised [err:FODC0014] if XSD validation is carried out during XML parsing, and the supplied content is not valid against the relevant XSD schema', the code parse-xml-434 expects, day3 item 03)")
  ("fn/doc-available.xml" :fail ("fn-doc-available-40-068") :skip 3
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 of them +DOC-OPTION-VALUE-FODC0008-BOOKINGS+ (corpus vs draft: xsd-validation is `Type: xs:string', and spec:fn-40#func-doc “fn:doc” makes a value outside the permitted ones FODC0008, which fn:doc-available raises `Like any other function' (spec:fn-40#func-doc-available “fn:doc-available”), internal record plan-0045 S7)")
  ("fn/document-uri.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/do-until.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/drop-while.xml" :fail ("drop-while-014") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("fn/duplicate-values.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/duration-to-seconds.xml" :fail ("duration-to-seconds-014"
                                       "duration-to-seconds-016") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised")
  ("fn/element-with-id.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/element-to-map.xml" :fail ("element-to-map-334" "element-to-map-335") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer; 2 of them +ELEMENT-TO-MAP-NILLED-MARKER-BOOKINGS+ (corpus behind the draft: spec:fn-40#id-record-layout “Layout: Record” gives a nilled element `the additional entry \"#content\": #fn:null', not the empty sequence, internal record plan-0045 S8)")
  ("fn/element-to-map-plan.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/empty.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/encode-for-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/ends-with.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/ends-with-subsequence.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/environment-variable.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/error.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/escape-html-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/every.xml" :fail ("every-37") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1))")
  ("fn/exactly-one.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/exists.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/expanded-QName.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/false.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/filter.xml" :fail ("fn-filter-405") :skip 11
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1))")
  ("fn/floor.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/fold-left.xml" :fail ("fold-left-022" "fold-left-023") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised; 2 of them +QT4-MATERIALIZATION-LIMIT-BOOKINGS+ (spec-correct: a fold over 10^8 items meets this engine's 10,000,000-item limit, which spec:xpath-40#id-kinds-of-errors “Kinds of Errors” provides for (`limitations may exist on the maximum numbers or sizes of various objects' … `An error must be raised if such a limitation is exceeded [err:XPDY0130]'), internal record plan-0017 S4)")
  ("fn/fold-right.xml" :fail ("fold-right-022" "fold-right-023") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised; 2 of them +QT4-MATERIALIZATION-LIMIT-BOOKINGS+ (spec-correct: a fold over 10^8 items meets this engine's 10,000,000-item limit, which spec:xpath-40#id-kinds-of-errors “Kinds of Errors” provides for (`limitations may exist on the maximum numbers or sizes of various objects' … `An error must be raised if such a limitation is exceeded [err:XPDY0130]'), internal record plan-0017 S4)")
  ("fn/foot.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/for-each.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/for-each-pair.xml" :fail nil :skip 7
   :reason "clean")
  ("fn/format-date.xml" :fail ("format-date-011" "format-date-en142") :skip 1
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer")
  ("fn/format-dateTime.xml" :fail ("format-dateTime-en141") :skip 1
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer")
  ("fn/format-integer.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/format-number.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/format-time.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/function-annotations.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/function-arity.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/function-lookup.xml" :fail ("fn-function-lookup-902") :skip 7
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("fn/function-name.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/generate.xml" :fail ("generate-02" "generate-03" "generate-13"
                            "generate-14" "generate-15" "generate-16") :skip 0
   :reason "6 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 6 a dynamic error raised")
  ("fn/generate-id.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/graphemes.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/has-children.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/hash.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/head.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/highest.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/hours-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/hours-from-duration.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/hours-from-time.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/html-doc.xml" :fail ("html-doc-010") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised")
  ("fn/id.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/identity.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/idref.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/implicit-timezone.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/index-of.xml" :fail nil :skip 7
   :reason "clean")
  ("fn/index-of-substring.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/index-where.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/innermost.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/insert-before.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/insert-separator.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/in-scope-namespaces.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/in-scope-prefixes.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/invisible-xml.xml" :fail ("invisible-xml-001" "invisible-xml-002"
                                 "invisible-xml-003" "invisible-xml-006"
                                 "invisible-xml-007" "invisible-xml-008"
                                 "invisible-xml-009" "invisible-xml-010"
                                 "invisible-xml-011" "invisible-xml-901"
                                 "invisible-xml-902" "invisible-xml-903"
                                 "invisible-xml-904" "invisible-xml-905"
                                 "invisible-xml-906" "invisible-xml-907") :skip 0
   :reason "16 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 10 a function does not resolve; 6 another error raised")
  ("fn/iri-to-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/is-NaN.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/items-at.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/jkey.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/json-doc.xml" :fail nil :skip 4
   :reason "clean")
  ("fn/json-to-xml.xml" :fail ("json-to-xml-045") :skip 3
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; 1 of them +XML11-REPERTOIRE-CORPUS-BEHIND-BOOKINGS+ (corpus behind the text: the case expects a C0 control refused under 4.0, where spec:xdm-40#xml-and-xsd-versions “XML and XSD Versions” says `Implementations are now required to accept all characters allowed by XML 1.1'; upstream qt4tests restricts or rewrites these (`XML 1.1 repertoire is mandatory', 2026-09-08), internal record plan-0227 S2)")
  ("fn/jtree.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/jvalue.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/lang.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/last.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/load-xquery-module.xml" :fail ("fn-load-xquery-module-035"
                                      "fn-load-xquery-module-036"
                                      "fn-load-xquery-module-037"
                                      "fn-load-xquery-module-empty") :skip 17
   :reason "5 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 4 a dynamic error raised; 1 another error raised; fn-load-xquery-module-592 unbooked 2026-11-26 (decision 894, internal record plan-0542: fn:parse-xml's xinclude option expands through an XInclude processor whose every fetch asks the calling code's trust, so the untrusted module's include is refused FODC0016 where FODC0013 refused the option before)")
  ("fn/local-name.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/local-name-from-QName.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/location.xml" :fail ("fn-location-001" "fn-location-002"
                            "fn-location-003" "fn-location-004"
                            "fn-location-005") :skip 0
   :reason "5 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 4 a function does not resolve; 1 another error raised")
  ("fn/lower-case.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/lowest.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/map-to-element.xml" :fail ("map-to-element-014" "map-to-element-021") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer; 2 of them +XQUERY-ENTITY-IN-SHARED-CASE-BOOKINGS+ (corpus: a set both languages run expects XQuery's expansion of `&amp;' in a string literal, where spec:xpath-40#id-introduction “Introduction” says `the value of the string literal \"&amp;\" is & in XQuery, and &amp; in XPath', internal record plan-0029 S11)")
  ("fn/max.xml" :fail nil :skip 16
   :reason "clean")
  ("fn/matches.xml" :fail ("fn-matches-70") :skip 3
   :reason "5 failing when booked (2026-11-18, Intel, play/intel-tbi: internal record plan-0363 (decisions 601, 602, 594) on main aa189f40): 5 a wrong answer; fn-matches-71 and matches-40-010 unbooked 2026-11-21 (decision 699: heddle 97c6e217, internal record plan-0421's back-reference to a group that captured nothing); :skip 4 -> 3 2026-11-22 (decision 687, internal record plan-0422: fn-matches-50a runs without its four XSD 1.0 hyphen sub-tests, +QT3-SUB-TESTS-DROPPED+); caselessmatch18, caselessmatch19 and caselessmatch20 unbooked 2026-11-23 (decision 748, internal record plan-0468: the i flag folds by the run's version's CaseFolding.txt, whose simple folding has no row for U+0130, so it is no case-variant of i; the second caselessmatch20, U+017F against s, S, [a-z], [A-Z], passes with it); caselessmatch16 unbooked 2026-11-24 (decision 819, internal record plan-0503: under the i flag a range is its characters and their case-variants, F&O 4.0 §6.2 Flags, so `_' does not match [@-Z]; heddle's range rule, in heddle after 4d17b06)")
  ("fn/matches.re.xml" :fail nil :skip 35
   :reason "clean")
  ("fn/matching-segments.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/message.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/min.xml" :fail nil :skip 19
   :reason "clean")
  ("fn/minutes-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/minutes-from-duration.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/minutes-from-time.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/month-from-date.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/months-from-duration.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/month-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/name.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/namespace-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/namespace-uri-for-prefix.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/namespace-uri-from-QName.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/nilled.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/node-name.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/node-type-annotation.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/normalize-space.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/normalize-unicode.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/not.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/number.xml" :fail nil :skip 6
   :reason "clean")
  ("fn/one-or-more.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/op.xml" :fail ("fn-op-but-with-001" "fn-op-but-with-002") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised")
  ("fn/outermost.xml" :fail nil :skip 2
   :reason "clean")
  ("fn/pad-string.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/parse-csv.xml" :fail ("parse-csv-112" "parse-csv-113" "parse-csv-114"
                             "parse-csv-115" "parse-csv-902" "parse-csv-912"
                             "parse-csv-913") :skip 0
   :reason "7 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 6 a dynamic error raised; 1 a wrong answer")
  ("fn/parse-html.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/parse-ietf-date.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/parse-integer.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/parse-json.xml" :fail nil :skip 12
   :reason "clean")
  ("fn/parse-QName.xml" :fail ("parse-qname-101") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("fn/parse-xml.xml" :fail ("parse-xml-436") :skip 3
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; 1 of them +STRIP-SPACE-ENUM-BOOKINGS+ (corpus vs draft: they pass a boolean as strip-space, which spec:fn-40#func-parse-xml “fn:parse-xml” types `Type: enum(\"all\", \"none\", \"conditional\")', so XPTY0004; David 2026-10-19: draft's enum)")
  ("fn/parse-xml-fragment.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/parse-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/partial-apply.xml" :fail ("fn-partial-apply-13") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised")
  ("fn/partition.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/parts-of-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/path.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/position.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/prefix-from-QName.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/QName.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/random-number-generator.xml" :fail nil :skip 4
   :reason "clean")
  ("fn/regex.xml" :fail ("fn-regex-032") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1))")
  ("fn/remove.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/replace.xml" :fail ("fn-replace-117" "fn-replace-270") :skip 10
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised; 2 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1))")
  ("fn/replicate.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/resolve-QName.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/resolve-uri.xml" :fail ("fn-resolve-uri-50") :skip 1
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised")
  ("fn/reverse.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/root.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/round.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/round-half-to-even.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/scan.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/schema-type.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/seconds.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/seconds-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/seconds-from-duration.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/seconds-from-time.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/serialize.xml" :fail ("serialize-csv-002" "serialize-csv-003"
                             "serialize-csv-006" "serialize-csv-007"
                             "serialize-xml-157" "serialize-xml-165") :skip 8
   :reason "6 failing when booked (2026-11-21, Intel, play/intel-xuf: internal record plan-0432 (decision 703(a)) on main 5d57b752): 2 a dynamic error raised; 4 a wrong answer; 3 of them +XPATH-LITERAL-CHARACTER-REFERENCE-BOOKINGS+ (corpus vs XPath 4.0: an XP40+ case writes an XML character reference in an XPath string literal, and spec:xpath-40#id-introduction “Introduction” says `XQuery expands predefined entity references and character references and XPath does not'; read as XQuery each passes, day2 item 06). Hand (X40, 2026-10-17): serialize-xml-157 is corpus vs draft (David 2026-10-17: follow the draft): the XPath route has no character references in string literals, and SEPM0016 is the REC's answer; serialize-html-008 and -009 unbooked 2026-11-23 (internal record plan-0429, decision 701: the html method has no XML version, so a C0 control under HTML5 is a reference; html-version 4.01, a ratio, is an xs:decimal)")
  ("fn/siblings.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/slice.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/some.xml" :fail ("some-37") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1))")
  ("fn/sort.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/sort-by.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/sort-with.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/starts-with.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/starts-with-subsequence.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/static-base-uri.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/string.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/string-join.xml" :fail nil :skip 3
   :reason "clean")
  ("fn/string-length.xml" :fail nil :skip 1
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; fn-string-length-26 unbooked 2026-12-01 (decision 1166, internal record plan-0682 F-boolean: a validated node's typed value is read after its type's whiteSpace facet, XSD 1.1 Part 2 §4.3.6, so string-length(/*) over an xs:NCName element \"   name   \" is 4)")
  ("fn/string-to-codepoints.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/subsequence.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/substring.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/substring-after.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/substring-after-last.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/substring-before.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/substring-before-last.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/sum.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/system-properties.xml" :fail ("fn-system-properties-supports-binary-library"
                                     "fn-system-properties-supports-dtd-attribute-typing"
                                     "fn-system-properties-supports-file-library"
                                     "fn-system-properties-supports-invisible-xml") :skip 12
   :reason "5 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 5 a wrong answer; fn-system-properties-supports-xinclude unbooked 2026-11-26 (decision 894, internal record plan-0542: an image with the XInclude system has an XInclude processor behind fn:doc's and fn:parse-xml's xinclude option, FN::*XINCLUDE-HOOK*)")
  ("fn/tail.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/take-while.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/timezone-from-date.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/timezone-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/timezone-from-time.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/tokenize.xml" :fail nil :skip 6
   :reason "clean")
  ("fn/trace.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/transform.xml" :fail ("fn-transform-403" "fn-transform-405"
                             "fn-transform-93" "fn-transform-94") :skip 4 :unstable ("fn-transform-27")
   :reason "4 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 3 a dynamic error raised; 1 a static error raised; 1 of them +TRANSFORM-PROCESSOR-VERSION-BOOKINGS+ (fn:transform asks for an XSLT 4.0 processor (xslt-version 4.0) and the stylesheet's own version is lower; spec:fn-40#func-transform “fn:transform”: `the processor follows the rules of that version of the XSLT specification', backwards or forwards compatibility mode included, and this engine honours the stylesheet's version, David 2026-10-14, internal record plan-0003 S6). fn-transform-27 moved to :unstable 2026-10-16 (afl-el EL4): it passes only when a second boundary falls between its two compiles — the engine's clock has whole-second resolution and F&O 3.1 §15.3 leaves the instant implementation-dependent; QT3's misc band books it :unstable for the same reason (+QT3-MISC-BOOKED+)")
  ("fn/transitive-closure.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/translate.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/trim-space.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/true.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/trunk.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/type-of.xml" :fail ("type-of-206" "type-of-207" "type-of-208"
                           "type-of-209") :skip 0
   :reason "4 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 4 a wrong answer")
  ("fn/unix-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/unordered.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/unparsed-binary.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/unparsed-text.xml" :fail nil :skip 13
   :reason "clean")
  ("fn/unparsed-text-available.xml" :fail nil :skip 6
   :reason "clean")
  ("fn/unparsed-text-lines.xml" :fail nil :skip 6
   :reason "clean")
  ("fn/update.xml" :fail ("fn-update-mixed-009") :skip 0
   :reason "1 failing when booked (2026-11-30, Intel, play/intel-nsd: internal record plan-0659 S2 (decision 1122) on b17c59d1): 1 a wrong answer")
  ("fn/upper-case.xml" :fail nil :skip 1
   :reason "clean")
  ("fn/uri-collection.xml" :fail ("uri-collection-011" "uri-collection-012"
                                  "uri-collection-013") :skip 1
   :reason "3 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised; 1 another error raised")
  ("fn/void.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/while-do.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/xml-to-json.xml" :fail ("xml-to-json-065") :skip 6
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("fn/xsd-validator.xml" :fail ("xsd-validator-082" "xsd-validator-092") :skip 0
   :reason "2 failing when booked (2026-11-30, Intel, play/intel-nsd: internal record plan-0659 S2 (decision 1122) on b17c59d1): 1 an error the case expects is not raised; 1 a wrong answer; 2 of them +XSD-VALIDATOR-CORPUS-VS-DRAFT-BOOKINGS+ (corpus vs draft on fn:xsd-validator: return-error-details is `Default: false', a strict root is valid by its xsi:type (spec:fn-40#xsd-validation “XSD validation”), the validator's argument is (document-node(*) | element() | attribute())? so two element children are XPTY0004 and an attribute is validated, and xs:QName's unbound prefix is FONS0004; each row names its sentence, day5 item 02)")
  ("fn/year-from-date.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/years-from-duration.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/year-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("fn/zero-or-one.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-acos.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-asin.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-atan.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-atan2.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-cos.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-cosh.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-e.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-exp.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-exp10.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-log.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-log10.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-pi.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-pow.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-sin.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-sinh.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-sqrt.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-tan.xml" :fail nil :skip 0
   :reason "clean")
  ("math/math-tanh.xml" :fail nil :skip 0
   :reason "clean")
  ("map/build.xml" :fail nil :skip 0
   :reason "clean")
  ("map/contains.xml" :fail nil :skip 0
   :reason "clean")
  ("map/empty.xml" :fail nil :skip 0
   :reason "clean")
  ("map/entries.xml" :fail nil :skip 0
   :reason "clean")
  ("map/entry.xml" :fail nil :skip 0
   :reason "clean")
  ("map/filter.xml" :fail nil :skip 0
   :reason "clean")
  ("map/find.xml" :fail nil :skip 0
   :reason "clean")
  ("map/for-each.xml" :fail nil :skip 0
   :reason "clean")
  ("map/get.xml" :fail nil :skip 1
   :reason "clean")
  ("map/items.xml" :fail nil :skip 0
   :reason "clean")
  ("map/merge.xml" :fail nil :skip 1
   :reason "clean")
  ("map/keys.xml" :fail nil :skip 0
   :reason "clean")
  ("map/put.xml" :fail nil :skip 1
   :reason "clean")
  ("map/remove.xml" :fail nil :skip 0
   :reason "clean")
  ("map/size.xml" :fail nil :skip 0
   :reason "clean")
  ("array/append.xml" :fail nil :skip 0
   :reason "clean")
  ("array/build.xml" :fail nil :skip 0
   :reason "clean")
  ("array/empty.xml" :fail nil :skip 0
   :reason "clean")
  ("array/filter.xml" :fail nil :skip 1
   :reason "clean")
  ("array/flatten.xml" :fail nil :skip 0
   :reason "clean")
  ("array/fold-left.xml" :fail nil :skip 0
   :reason "clean")
  ("array/fold-right.xml" :fail nil :skip 0
   :reason "clean")
  ("array/foot.xml" :fail nil :skip 0
   :reason "clean")
  ("array/for-each.xml" :fail nil :skip 1
   :reason "clean")
  ("array/for-each-pair.xml" :fail nil :skip 1
   :reason "clean")
  ("array/get.xml" :fail nil :skip 0
   :reason "clean")
  ("array/head.xml" :fail nil :skip 0
   :reason "clean")
  ("array/of-members.xml" :fail nil :skip 0
   :reason "clean")
  ("array/index-of.xml" :fail nil :skip 0
   :reason "clean")
  ("array/index-where.xml" :fail nil :skip 0
   :reason "clean")
  ("array/insert-before.xml" :fail nil :skip 0
   :reason "clean")
  ("array/items.xml" :fail nil :skip 0
   :reason "clean")
  ("array/join.xml" :fail nil :skip 0
   :reason "clean")
  ("array/members.xml" :fail nil :skip 0
   :reason "clean")
  ("array/put.xml" :fail nil :skip 0
   :reason "clean")
  ("array/remove.xml" :fail nil :skip 0
   :reason "clean")
  ("array/reverse.xml" :fail nil :skip 0
   :reason "clean")
  ("array/size.xml" :fail nil :skip 0
   :reason "clean")
  ("array/slice.xml" :fail nil :skip 0
   :reason "clean")
  ("array/sort.xml" :fail nil :skip 0
   :reason "clean")
  ("array/sort-by.xml" :fail nil :skip 0
   :reason "clean")
  ("array/sort-with.xml" :fail nil :skip 0
   :reason "clean")
  ("array/split.xml" :fail nil :skip 0
   :reason "clean")
  ("array/subarray.xml" :fail nil :skip 0
   :reason "clean")
  ("array/tail.xml" :fail nil :skip 0
   :reason "clean")
  ("array/trunk.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/anyAtomicType.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/anySimpleType.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/anyURI.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/base64Binary.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/dateTimeStamp.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/double.xml" :fail nil :skip 1
   :reason "clean")
  ("xs/duration.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/error.xml" :fail nil :skip 2
   :reason "clean")
  ("xs/float.xml" :fail nil :skip 1
   :reason "clean")
  ("xs/hexBinary.xml" :fail ("xs-hexBinary-403") :skip 2
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer")
  ("xs/normalizedString.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/notation.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/numeric.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/QName.xml" :fail nil :skip 0
   :reason "clean")
  ("xs/token.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-dayTimeDurations.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-dayTimeDuration-to-date.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-dayTimeDuration-to-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-dayTimeDuration-to-time.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-yearMonthDurations.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-yearMonthDuration-to-date.xml" :fail nil :skip 0
   :reason "clean")
  ("op/add-yearMonthDuration-to-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("op/anyURI-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/anyURI-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/anyURI-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/bang.xml" :fail nil :skip 0
   :reason "clean")
  ("op/base64Binary-equal.xml" :fail nil :skip 14
   :reason "clean")
  ("op/base64Binary-less-than.xml" :fail nil :skip 6
   :reason "clean")
  ("op/base64Binary-greater-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/boolean-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/boolean-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/boolean-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/concat.xml" :fail nil :skip 3
   :reason "clean")
  ("op/concatenate.xml" :fail nil :skip 0
   :reason "clean")
  ("op/date-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/date-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/date-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/dateTime-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/dateTime-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/dateTime-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/dayTimeDuration-greater-than.xml" :fail nil :skip 12
   :reason "clean")
  ("op/dayTimeDuration-less-than.xml" :fail nil :skip 6
   :reason "clean")
  ("op/divide-dayTimeDuration.xml" :fail nil :skip 5
   :reason "clean")
  ("op/divide-dayTimeDuration-by-dayTimeDuration.xml" :fail nil :skip 0
   :reason "clean")
  ("op/divide-yearMonthDuration.xml" :fail nil :skip 2
   :reason "clean")
  ("op/divide-yearMonthDuration-by-yearMonthDuration.xml" :fail nil :skip 0
   :reason "clean")
  ("op/duration-equal.xml" :fail nil :skip 32
   :reason "clean")
  ("op/except.xml" :fail nil :skip 0
   :reason "clean")
  ("op/gDay-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/gMonth-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/gMonthDay-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/gYear-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/gYearMonth-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/hexBinary-equal.xml" :fail nil :skip 1
   :reason "clean")
  ("op/hexBinary-greater-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/hexBinary-less-than.xml" :fail nil :skip 1
   :reason "clean")
  ("op/intersect.xml" :fail nil :skip 0
   :reason "clean")
  ("op/is-not-same-node.xml" :fail nil :skip 0
   :reason "clean")
  ("op/is-same-node.xml" :fail nil :skip 0
   :reason "clean")
  ("op/multiply-dayTimeDuration.xml" :fail nil :skip 4
   :reason "clean")
  ("op/multiply-yearMonthDuration.xml" :fail nil :skip 2
   :reason "clean")
  ("op/node-after.xml" :fail nil :skip 1
   :reason "clean")
  ("op/node-before.xml" :fail nil :skip 1
   :reason "clean")
  ("op/node-follows-or-is.xml" :fail nil :skip 0
   :reason "clean")
  ("op/node-precedes-or-is.xml" :fail nil :skip 0
   :reason "clean")
  ("op/NOTATION-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-add.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-divide.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-integer-divide.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-mod.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-multiply.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-subtract.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-unary-minus.xml" :fail nil :skip 0
   :reason "clean")
  ("op/numeric-unary-plus.xml" :fail nil :skip 0
   :reason "clean")
  ("op/pipeline.xml" :fail nil :skip 0
   :reason "clean")
  ("op/QName-equal.xml" :fail nil :skip 4
   :reason "clean")
  ("op/string-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/string-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/string-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-dates.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-dateTimes.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-dayTimeDuration-from-date.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-dayTimeDuration-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-dayTimeDuration-from-time.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-dayTimeDurations.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-times.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-yearMonthDuration-from-date.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-yearMonthDuration-from-dateTime.xml" :fail nil :skip 0
   :reason "clean")
  ("op/subtract-yearMonthDurations.xml" :fail nil :skip 0
   :reason "clean")
  ("op/time-equal.xml" :fail nil :skip 0
   :reason "clean")
  ("op/time-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/time-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/to.xml" :fail nil :skip 0
   :reason "clean")
  ("op/union.xml" :fail nil :skip 0
   :reason "clean")
  ("op/yearMonthDuration-greater-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/yearMonthDuration-less-than.xml" :fail nil :skip 0
   :reason "clean")
  ("op/same-key.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AllowingEmpty.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/Annotation.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/ArrayType.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ArrowExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.xml" :fail nil :skip 13
   :reason "clean")
  ("prod/AxisStep.abbr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.ancestor.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.ancestor-or-self.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.following.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.following-or-self.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.following-sibling.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.following-sibling-or-self.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.preceding.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.preceding-or-self.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.preceding-sibling.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/AxisStep.preceding-sibling-or-self.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.static-typing.xml" :fail nil :skip 15
   :reason "clean")
  ("prod/AxisStep.unabbr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/AxisStep.J.xml" :fail ("JAxes-296") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused")
  ("prod/BaseURIDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/BoundarySpaceDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/BracedActions.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ButWithExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CastableExpr.xml" :fail ("CastableAs653b" "CastableAs654b"
                                  "CastableAs666a" "CastableAs668a") :skip 14
   :reason "4 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised; 2 a wrong answer")
  ("prod/CastableExpr.composite.xml" :fail ("castable-array-012"
                                            "castable-map-008"
                                            "castable-record-007") :skip 0
   :reason "3 failing when booked (2026-11-21, Intel, play/intel-xuf: internal record plan-0432 (decision 703(a)) on main 5d57b752): 3 a wrong answer; castable-record-906 unbooked 2026-11-23 (internal record plan-0429, decision 701: the target's name judged before the operand, XPST0051 for a name that names nothing under 4.0)")
  ("prod/CastExpr.xml" :fail nil :skip 48
   :reason "clean")
  ("prod/CastExpr.composite.xml" :fail ("cast-array-012" "cast-map-008"
                                        "cast-record-007") :skip 0
   :reason "3 failing when booked (2026-11-21, Intel, play/intel-xuf: internal record plan-0432 (decision 703(a)) on main 5d57b752): 3 a dynamic error raised; cast-record-906 unbooked 2026-11-23 (internal record plan-0429, decision 701: under 4.0 a cast target that names nothing is XPST0051)")
  ("prod/CastExpr.derived.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/CastExpr.schema.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ChoiceItemType.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CoerceExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/Comment.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CompAttrConstructor.xml" :fail ("K2-ComputeConAttr-64") :skip 2
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused; 1 of them +QNAME-LITERAL-WHITESPACE-BOOKINGS+ (spec-correct: whitespace between `#' and a QName literal's name, where spec:xquery-40#id-qname-literals “QName Literals” says `No whitespace or comment is permitted between the # character and the EQName', internal record plan-0017 S9)")
  ("prod/CompDocConstructor.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CompCommentConstructor.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/CompElemConstructor.xml" :fail ("K2-ComputeConElem-19") :skip 4
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused; 1 of them +QNAME-LITERAL-WHITESPACE-BOOKINGS+ (spec-correct: whitespace between `#' and a QName literal's name, where spec:xquery-40#id-qname-literals “QName Literals” says `No whitespace or comment is permitted between the # character and the EQName', internal record plan-0017 S9)")
  ("prod/CompNamespaceConstructor.xml" :fail ("nscons-046") :skip 1
   :reason "1 failing when booked (2026-11-30, Intel, play/intel-nsd: internal record plan-0659 S2 (decision 1122) on b17c59d1): 1 syntax refused; 1 of them +QNAME-LITERAL-WHITESPACE-BOOKINGS+ (spec-correct: whitespace between `#' and a QName literal's name, where spec:xquery-40#id-qname-literals “QName Literals” says `No whitespace or comment is permitted between the # character and the EQName', internal record plan-0017 S9)")
  ("prod/CompPIConstructor.xml" :fail ("K2-ComputeConPI-15") :skip 4
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused; 1 of them +QNAME-LITERAL-WHITESPACE-BOOKINGS+ (spec-correct: whitespace between `#' and a QName literal's name, where spec:xquery-40#id-qname-literals “QName Literals” says `No whitespace or comment is permitted between the # character and the EQName', internal record plan-0017 S9)")
  ("prod/CompTextConstructor.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/ConstructionDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ConstructionDecl.schema.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ContextItemDecl.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/ContextValueDecl.xml" :fail ("contextValueDecl-013") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised")
  ("prod/ContextItemExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CopyNamespacesDecl.xml" :fail nil :skip 0
   :reason "clean; copy-namespaces-decl-001 and -002 unbooked 2026-11-29 (decision 1063, internal record plan-0631: an element an enclosed expression's constructor builds is copied under the copy-namespaces mode, so no-preserve drops its unused namespace nodes)")
  ("prod/CountClause.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/CurlyArrayConstructor.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/DecimalFormatDecl.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/DefaultCollationDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/DefaultNamespaceDecl.xml" :fail ("default-namespace-40-16"
                                          "default-namespace-40-18") :skip 2
   :reason "2 failing when booked (2026-11-21, Intel, play/intel-xuf: internal record plan-0432 (decision 703(a)) on main 5d57b752): 2 a wrong answer; K2-DefaultNamespaceProlog-12b unbooked 2026-11-23 (internal record plan-0429, decision 701: under 4.0 a cast target that names nothing is XPST0051)")
  ("prod/DirAttributeList.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/DirectConstructor.xml" :fail ("Constr-pi-content-9") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised")
  ("prod/DirElemConstructor.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/DirElemContent.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/DirElemContent.namespace.xml" :fail nil :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; Constr-inscope-24 unbooked 2026-11-29 (decision 1063, internal record plan-0631: `{<e/>}' is an enclosed expression's element, copied, and inherits its parent's foo under inherit)")
  ("prod/DirElemContent.whitespace.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/DynamicFunctionCall.xml" :fail ("DynamicFunctionCall-133"
                                         "DynamicFunctionCall-140"
                                         "DynamicFunctionCall-R-133") :skip 0
   :reason "3 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 3 a dynamic error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1)); 2 of them +DOUBLE-TO-DECIMAL-CAST-BOOKINGS+ (spec-correct: a NaN or infinite xs:double coerced to xs:decimal, where spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” says `J is cast to type R' for xs:double to xs:decimal, the cast raises FOCA0002 (F&O 4.0: `when casting to decimal, if the supplied value is NaN or Infinity'), and a choice type moves on only after a type error, internal record plan-0029 S4)")
  ("prod/EmptyOrderDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/EQName.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/EnumerationType.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ExtensionExpr.xml" :fail nil :skip 23
   :reason "clean")
  ("prod/FLWORExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/FLWORExpr.static-typing.xml" :fail nil :skip 28
   :reason "clean")
  ("prod/ForClause.xml" :fail nil :skip 7
   :reason "clean")
  ("prod/ForClause.map.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ForClause.member.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/FunctionCall.xml" :fail nil :skip 24
   :reason "clean")
  ("prod/FunctionDecl.xml" :fail nil :skip 26
   :reason "clean")
  ("prod/GeneralComp.eq.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/GeneralComp.ge.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/GeneralComp.gt.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/GeneralComp.le.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/GeneralComp.lt.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/GeneralComp.ne.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/GroupByClause.xml" :fail ("group-022a" "group-025") :skip 1
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; 1 a dynamic error raised; 1 of them +ITEM-TYPE-DECL-CORPUS-VS-DRAFT-BOOKINGS+ (corpus vs draft: a group by type declaration is an instance test by spec:xquery-40#id-group-by “Group By Clause” (`not an instance of the specified type' is XPTY0004), not a coercion, and xs:integer 0 is no xs:long); 1 of them +UCA-TAILORING-FALLBACK-BOOKINGS+ (spec-correct: UCA lang=se with fallback=yes, which spec:fn-40#uca-collations “The Unicode Collation Algorithm” lets the processor meet with `the available collation that most closely reflects the user's intentions' (the root collation here), and the case's own note allows other results, internal record plan-0045 S11)")
  ("prod/IfExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/InlineFunctionExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/InlineFunctionExpr.focus.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/InstanceofExpr.xml" :fail ("instanceof117") :skip 4
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 of them +ANY-OF-SEVERAL-ERRORS-BOOKINGS+ (spec-correct: the query holds more than one error and spec:xquery-40#id-kinds-of-errors “Kinds of Errors” says `any non-empty subset of these errors may be reported' (instanceof117 as its QT3 twin; XPTY0019_3a's mixed path step is spec:xpath-40#id-path-operator “Path Operator (/)”'s XPTY0018), internal record plan-0047 S9)")
  ("prod/ItemTypeDecl.xml" :fail ("itemTypeDecl-024" "itemTypeDecl-029") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 a dynamic error raised; 1 of them +ITEM-TYPE-DECL-CORPUS-VS-DRAFT-BOOKINGS+ (corpus vs draft: a group by type declaration is an instance test by spec:xquery-40#id-group-by “Group By Clause” (`not an instance of the specified type' is XPTY0004), not a coercion, and xs:integer 0 is no xs:long); 1 of them +ITEM-TYPE-SCHEMA-CLASH-BOOKINGS+ (XQST0146 against an imported schema's atomic type is not raised: the schema is imported at evaluation, after the item types are expanded, and the clash is the constructor function's XQST0034)")
  ("prod/KeywordArguments.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/LambdaExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/LetClause.xml" :fail nil :skip 15
   :reason "clean")
  ("prod/Literal.xml" :fail ("Literals-40-925" "Literals-40-926") :skip 2
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 syntax refused; 2 of them +QNAME-LITERAL-WHITESPACE-BOOKINGS+ (spec-correct: whitespace between `#' and a QName literal's name, where spec:xquery-40#id-qname-literals “QName Literals” says `No whitespace or comment is permitted between the # character and the EQName', internal record plan-0017 S9)")
  ("prod/Lookup.xml" :fail nil :skip 5
   :reason "clean")
  ("prod/MapConstructor.xml" :fail nil :skip 5
   :reason "clean")
  ("prod/MappingArrow.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/MapType.xml" :fail ("MapType-058a") :skip 2
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised")
  ("prod/MethodCall.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ModuleImport.xml" :fail nil :skip 17
   :reason "clean")
  ("prod/NamedFunctionRef.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/NamedRecordTypeDecl.xml" :fail ("recordTypeDecl-029"
                                         "recordTypeDecl-032"
                                         "recordTypeDecl-110"
                                         "recordTypeDecl-129") :skip 0
   :reason "4 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 an error the case expects is not raised; 2 another error raised")
  ("prod/NamespaceDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/NameTest.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/NameTestUnion.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/NodeTest.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/OptionDecl.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/OptionDecl.serialization.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/OrExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/OrderByClause.xml" :fail ("orderBy69") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer")
  ("prod/OrderingModeDecl.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/OtherwiseExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/PathExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/PathExpr.J.xml" :fail ("PathExpr-J-422" "PathExpr-J-479") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; 1 a dynamic error raised")
  ("prod/ParenthesizedExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/PositionalVar.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/PipelineExpr.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/Predicate.xml" :fail nil :skip 5
   :reason "clean")
  ("prod/QuantifiedExpr.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/RecordType.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ReturnClause.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/SchemaImport.xml" :fail nil :skip 17
   :reason "clean")
  ("prod/SequenceType.xml" :fail ("sequence-type-61") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused")
  ("prod/SquareArrayConstructor.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/StepExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("prod/StringConstructor.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/StringTemplate.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/SwitchExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/TraceClause.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/TreatExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/TryCatchExpr.xml" :fail ("try-catch-map2" "try-catch-map3") :skip 1
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer; 2 of them +ERR-LOCATION-NOT-AVAILABLE-BOOKINGS+ (spec-correct: spec:xquery-40#id-try-catch “Try/Catch Expressions” gives $err:line-number and $err:module `or the empty sequence if the information is not available', internal record plan-0045 S13)")
  ("prod/TypeswitchExpr.xml" :fail nil :skip 1
   :reason "clean")
  ("prod/UnorderedExpr.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/UnaryLookup.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/UnionNodeTest.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/ValidateExpr.xml" :fail nil :skip 2
   :reason "clean")
  ("prod/ValueComp.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/VarDecl.xml" :fail ("K-InternalVariablesWith-17b"
                             "K-InternalVariablesWith-17c"
                             "K-InternalVariablesWith-17d"
                             "K-InternalVariablesWith-17e") :skip 25
   :reason "4 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 4 another error raised; 4 of them +VARIABLE-CYCLE-XQDY0054-BOOKINGS+ (corpus vs draft: a variable that depends on itself, the case accepting 1 or XQST0054, where XQuery 4.0 defines no XQST0054 and spec:xquery-40#id-variable-declarations “Variable Declaration” says `If it is discovered, during static analysis or during dynamic evaluation, that such a cycle exists, error [err:XQDY0054] must be raised', internal record plan-0003 S9)")
  ("prod/VarDecl.external.xml" :fail nil :skip 10
   :reason "clean")
  ("prod/VarDefaultValue.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/VersionDecl.xml" :fail nil :skip 16
   :reason "clean")
  ("prod/WhereClause.xml" :fail nil :skip 3
   :reason "clean")
  ("prod/WhileClause.xml" :fail nil :skip 0
   :reason "clean")
  ("prod/WindowClause.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/BuiltInKeywords.xml" :fail ("Keywords-fn-invisible-xml-1"
                                     "Keywords-fn-location-1") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a function does not resolve; 2 of them +KEYWORDS-FUNCTION-NOT-BUILT-BOOKINGS+ (fn:location and fn:invisible-xml are in the F&O 4.0 draft of 13 October 2026 and not built, so the call is XPST0017 before a keyword is matched)")
  ("misc/CombinedErrorCodes.xml" :fail ("XPTY0019_3a") :skip 23
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 of them +ANY-OF-SEVERAL-ERRORS-BOOKINGS+ (spec-correct: the query holds more than one error and spec:xquery-40#id-kinds-of-errors “Kinds of Errors” says `any non-empty subset of these errors may be reported' (instanceof117 as its QT3 twin; XPTY0019_3a's mixed path step is spec:xpath-40#id-path-operator “Path Operator (/)”'s XPTY0018), internal record plan-0047 S9)")
  ("misc/AnnexE.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/AppendixA4.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/ConstructorKeywords.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/ErrorsAndOptimization.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/FocusConstructors.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/HigherOrderFunctions.xml" :fail ("hof-919a" "xqhof48") :skip 6
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised; 1 a dynamic error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1))")
  ("misc/HtmlTestSuite.xml" :fail ("html-test-0443" "html-test-1101") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer; 1 of them +HTML-PARSER-TEMPLATE-MODE-BOOKINGS+ (the tree needs the template insertion mode of HTML Standard §13.2.6.4.4, which cl-html5-parser lacks; adding it over the library also needs template in the library's scope boundaries and its reset of the insertion mode, closed functions there, so it waits for a parser of our own, day2 item 07); 1 of them +HTML-CORPUS-COMMENT-DASHES-BOOKINGS+ (corpus: the HTML comment holds `--', which an XML comment cannot, so the result file writes `- -' and no faithful parse equals it, QI3 2026-10-18)")
  ("misc/JsonTestSuite.xml" :fail nil :skip 1
   :reason "clean")
  ("misc/JMESPathTestSuite.xml" :fail ("JMESPath-functions-1-142"
                                       "JMESPath-functions-1-95") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer")
  ("misc/JSONPathTestSuite.xml" :fail ("JSONPath-name-selector-double-quotes-embedded-U-007F") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused; 1 of them +XQUERY-RAW-C1-CONTROL-BOOKINGS+ (the case holds a raw C1 control in XQuery text under 4.0 and expects it read as a character, where spec:xquery-40#extra-grammatical-constraints “Extra-grammatical Constraints” says control characters are permitted `only if written as character references' and `It is RECOMMENDED that implementations should follow the XML 1.1 rules in this respect'; this engine takes the RECOMMENDED and not the MAY, David 2026-11-15, decision 435, internal record plan-0246 S2)")
  ("misc/StaticContext.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/Subtyping.xml" :fail nil :skip 41
   :reason "clean")
  ("misc/Surrogates.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/UCACollation.xml" :fail nil :skip 0
   :reason "clean")
  ("misc/XMLEdition.xml" :fail ("XML10-5ed-Included-char-1") :skip 2
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 syntax refused; 1 of them +XQUERY-RAW-C1-CONTROL-BOOKINGS+ (the case holds a raw C1 control in XQuery text under 4.0 and expects it read as a character, where spec:xquery-40#extra-grammatical-constraints “Extra-grammatical Constraints” says control characters are permitted `only if written as character references' and `It is RECOMMENDED that implementations should follow the XML 1.1 rules in this respect'; this engine takes the RECOMMENDED and not the MAY, David 2026-11-15, decision 435, internal record plan-0246 S2)")
  ("ser/method-adaptive.xml" :fail ("Serialization-adaptive-37a") :skip 40
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer")
  ("ser/method-csv.xml" :fail ("Serialization-csv-24" "Serialization-csv-27"
                               "Serialization-csv-30" "Serialization-csv-31"
                               "Serialization-csv-32" "Serialization-csv-33"
                               "Serialization-csv-916") :skip 0
   :reason "7 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 6 a dynamic error raised; 1 an error the case expects is not raised")
  ("ser/method-html.xml" :fail ("Serialization-html-64" "Serialization-html-65") :skip 3
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer")
  ("ser/method-json.xml" :fail nil :skip 5
   :reason "clean")
  ("ser/method-text.xml" :fail nil :skip 2
   :reason "clean")
  ("ser/method-xhtml.xml" :fail ("Serialization-xhtml-72"
                                 "Serialization-xhtml-76") :skip 4
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer")
  ("ser/method-xml.xml" :fail ("Serialization-xml-26") :skip 2
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; Hand (X40, 2026-10-17): Serialization-xml-26 is corpus vs draft (David 2026-10-17: follow the draft): the corpus wants &#xD; where this serializer writes the equivalent &#13;")
  ("app/atomic-set.xml" :fail nil :skip 0
   :reason "clean")
  ("app/CatalogCheck.xml" :fail ("Catalog007" "Catalog014") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a wrong answer; 2 of them +CATALOG-SELF-AUDIT-BOOKINGS+ (corpus: an audit of the catalogue's own metadata that the pinned catalogue fails (Catalog011: 129 of 152 changes under five tests, counted outside the engine) or that cannot pass (Catalog014 asserts an element empty), internal record plan-0045 S14)")
  ("app/Demos.xml" :fail ("calculator") :skip 1
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a dynamic error raised")
  ("app/Duplicates.xml" :fail nil :skip 0
   :reason "clean")
  ("app/FunctxFn.xml" :fail nil :skip 0
   :reason "clean")
  ("app/FunctxFunctx.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseCompoundValues.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseJSON.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseJSONiq.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseNLP.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseNS.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCasePARTS.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseR.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseR31.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseSEQ.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseSGML.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseSTRING.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseTREE.xml" :fail nil :skip 0
   :reason "clean")
  ("app/UseCaseXMP.xml" :fail nil :skip 0
   :reason "clean")
  ("app/Walmsley.xml" :fail ("d1e74610") :skip 1
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 a wrong answer; 1 of them +ASSERT-XML-WHITESPACE-BOOKINGS+ (the expected assert-xml fragment holds whitespace text between its elements, which a sequence of elements cannot produce, compared byte for byte (QT3 catalog-schema.xsd); the engine's order is the draft's, as app/Walmsley d1e74610)")
  ("app/XMark.xml" :fail nil :skip 0
   :reason "clean")
  ("app/fo-spec-examples.xml" :fail ("fo-test-fn-invisible-xml-001"
                                     "fo-test-fn-invisible-xml-002"
                                     "fo-test-fn-invisible-xml-003"
                                     "fo-test-fn-parse-csv-015"
                                     "fo-test-fn-replace-011"
                                     "fo-test-fn-sort-with-005") :skip 0
   :reason "6 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 a dynamic error raised; 2 a function does not resolve; 1 a wrong answer; 1 another error raised; 1 of them +FUNCTION-COERCION-DISJOINT-BOOKINGS+ (corpus vs draft: the supplied function's parameter or result type and the expected one share no instance (xs:integer and xs:double, xs:untypedAtomic and xs:boolean?, xs:string? and fn:replace's xs:untypedAtomic), and spec:xpath-40#id-function-coercion “Function Coercion” says `A type error is raised [err:XPTY0004] if, for any parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant type in the expected function type are substantively disjoint', before any call, internal record plan-0089 S4 (QUESTIONS.md Q1)); 1 of them +ASSERT-XML-WHITESPACE-BOOKINGS+ (the expected assert-xml fragment holds whitespace text between its elements, which a sequence of elements cannot produce, compared byte for byte (QT3 catalog-schema.xsd); the engine's order is the draft's, as app/Walmsley d1e74610)")
  ("bin/and.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/bin.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/count-bits-set.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/decode-string.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/encode-string.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/find.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/from-base64url.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/from-octets.xml" :fail ("EXPath-binary-from-octets-003"
                                "EXPath-binary-from-octets-004"
                                "bin-from-octets4" "bin-from-octets5") :skip 0
   :reason "4 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 4 another error raised; 4 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/hex.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/infer-encoding.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/insert-before.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/is-bit-set.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/join.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/length.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/not.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/octal.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/or.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/pack-double.xml" :fail ("EXPath-binary-pack-double-001"
                                "bin-pack-double15") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/pack-float.xml" :fail ("bin-pack-float15") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/pack-integer.xml" :fail ("EXPath-binary-pack-integer-001"
                                 "bin-pack-integer14") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/pad-left.xml" :fail ("EXPath-binary-pad-left-003"
                             "EXPath-binary-pad-left-004" "bin-pad-left5") :skip 0
   :reason "3 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 3 another error raised; 3 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/pad-right.xml" :fail ("EXPath-binary-pad-right-003"
                              "EXPath-binary-pad-right-004" "bin-pad-right5") :skip 0
   :reason "3 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 3 another error raised; 3 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/part.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/rotate.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/set-bits.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/shift.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/to-base64url.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/to-octets.xml" :fail nil :skip 0
   :reason "clean")
  ("bin/unpack-double.xml" :fail ("EXPath-binary-unpack-double-001"
                                  "bin-unpack-double18") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/unpack-float.xml" :fail ("EXPath-binary-unpack-float-001"
                                 "bin-unpack-float18") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/unpack-integer.xml" :fail ("EXPath-binary-unpack-integer-001"
                                   "bin-unpack-integer16") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/unpack-unsigned-integer.xml" :fail ("EXPath-binary-unpack-unsigned-integer-001"
                                            "bin-unpack-unsigned-integer20") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 2 of them +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (corpus vs draft: the case expects EXPath Binary 1.0's bin:octet-out-of-range or bin:unknown-significance-order, where the module's 4.0 draft of 22 October 2026 says in its Appendix F `invalid values for these arguments will now result in a type error [err:XPTY0004], rather than a dynamic error with a code in the bin namespace', and its Appendix B lists neither code; with 1.0 selected each passes, intel-e40 X1)")
  ("bin/xor.xml" :fail nil :skip 0
   :reason "clean")
  ("file/file.xml" :fail ("EXPath-file-append3-010"
                          "EXPath-file-appendText3-002"
                          "EXPath-file-appendTextLines3-010"
                          "EXPath-file-appendTextLines3-011"
                          "EXPath-file-createTempDir-001"
                          "EXPath-file-createTempDir-003"
                          "EXPath-file-createTempDir-004"
                          "EXPath-file-createTempDir-005"
                          "EXPath-file-createTempDir-006"
                          "EXPath-file-createTempDir-007"
                          "EXPath-file-createTempFile-001"
                          "EXPath-file-createTempFile-003"
                          "EXPath-file-createTempFile-004"
                          "EXPath-file-listRoots-002" "EXPath-file-move-011"
                          "EXPath-file-pathToNative-002"
                          "EXPath-file-pathToNative-004"
                          "EXPath-file-resolvePath-002"
                          "EXPath-file-resolvePath-010"
                          "EXPath-file-resolvePath-014"
                          "EXPath-file-writeTextLines3-010") :skip 0
   :reason "21 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 10 a dynamic error raised; 5 a wrong answer; 4 another error raised; 2 a function does not resolve")
  ("upd/VariableDeclaration.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/FunctionDeclaration.xml" :fail ("id-function-declaration-005"
                                        "id-function-declaration-012"
                                        "id-function-declaration-014"
                                        "id-function-declaration-016"
                                        "id-function-declaration-102"
                                        "id-function-declaration-103"
                                        "id-function-declaration-113"
                                        "id-function-declaration-115") :skip 0
   :reason "8 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 5 an error the case expects is not raised; 3 another error raised; 8 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/InsertExpressions.xml" :fail ("id-insert-expr-023" "id-insert-expr-024"
                                      "id-insert-expr-025") :skip 0
   :reason "3 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 2 another error raised; 1 an error the case expects is not raised; 3 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/DeleteExpressions.xml" :fail ("id-delete-expr-006") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised; 1 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/ReplaceNode.xml" :fail ("id-replace-expr-011" "id-replace-expr-012") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 an error the case expects is not raised; 2 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/ReplaceValue.xml" :fail ("id-replace-expr-017" "id-replace-expr-018") :skip 0
   :reason "2 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 another error raised; 1 an error the case expects is not raised; 2 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/RenameExpressions.xml" :fail ("id-rename-expr-006" "id-rename-expr-059") :skip 0
   :reason "2 failing when booked (2026-11-30, Intel, play/intel-nsr: internal record plan-0663 S2 (decision 1093, with internal record plan-0631) on i370 c6d0134a): 1 a wrong answer; 1 another error raised; 1 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/TransformExpressions.xml" :fail ("id-transform-expr-012"
                                         "id-transform-expr-013"
                                         "id-transform-expr-018"
                                         "id-transform-expr-081"
                                         "id-transform-expr-082"
                                         "id-transform-expr-083"
                                         "id-transform-expr-084") :skip 1
   :reason "7 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 6 an error the case expects is not raised; 1 another error raised; 7 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/TransformWith.xml" :fail ("upd-transform-with-021") :skip 0
   :reason "1 failing when booked (2026-11-30, Intel, play/intel-nsr: internal record plan-0663 S2 (decision 1093, with internal record plan-0631) on i370 c6d0134a): 1 a wrong answer")
  ("upd/UpdatingFunctions.xml" :fail ("upd-updating-function-009") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised; 1 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/UpdatingFunctionCall.xml" :fail ("upd-invoke-updating-031") :skip 0
   :reason "1 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 1 an error the case expects is not raised; 1 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/SwitchExpression.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/TryCatchExpression.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/Compatibility.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/FLWORExpression.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/TypeswitchExpression.xml" :fail ("id-typeswitch-expr-006"
                                         "id-typeswitch-expr-007"
                                         "id-typeswitch-expr-013"
                                         "id-typeswitch-expr-014"
                                         "id-typeswitch-expr-020"
                                         "id-typeswitch-expr-021"
                                         "id-typeswitch-expr-027"
                                         "id-typeswitch-expr-028"
                                         "id-typeswitch-expr-038") :skip 0
   :reason "9 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 7 an error the case expects is not raised; 2 another error raised; 9 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/ConditionalExpression.xml" :fail ("id-conditional-expr-005"
                                          "id-conditional-expr-006"
                                          "id-conditional-expr-011"
                                          "id-conditional-expr-012"
                                          "id-conditional-expr-017"
                                          "id-conditional-expr-018"
                                          "id-conditional-expr-023"
                                          "id-conditional-expr-024"
                                          "id-conditional-expr-034"
                                          "id-conditional-expr-038") :skip 0
   :reason "10 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 8 an error the case expects is not raised; 2 another error raised; 10 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/CommaExpression.xml" :fail ("id-comma-expr-006" "id-comma-expr-007"
                                    "id-comma-expr-013" "id-comma-expr-014"
                                    "id-comma-expr-020" "id-comma-expr-021"
                                    "id-comma-expr-027" "id-comma-expr-028"
                                    "id-comma-expr-038") :skip 0
   :reason "9 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 8 an error the case expects is not raised; 1 another error raised; 9 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/ParenthesizedExpressions.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/FunctionCall.xml" :fail ("id-function-call-001" "id-function-call-002"
                                 "id-function-call-003" "id-function-call-004"
                                 "id-function-call-006") :skip 0
   :reason "5 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 5 another error raised; 5 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/OtherExpressions.xml" :fail ("id-other-expr-045" "id-other-expr-048"
                                     "id-other-expr-049" "id-other-expr-050"
                                     "id-other-expr-051" "id-other-expr-052"
                                     "id-other-expr-053" "id-other-expr-062"
                                     "id-other-expr-063" "id-other-expr-064"
                                     "id-other-expr-065" "id-other-expr-066"
                                     "id-other-expr-067" "id-other-expr-068"
                                     "id-other-expr-069" "id-other-expr-070") :skip 0
   :reason "16 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 13 an error the case expects is not raised; 3 another error raised; 16 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2))")
  ("upd/fnput-document.xml" :fail ("fn-put-001" "fn-put-007" "fn-put-008"
                                   "fn-put-009" "fn-put-013" "fn-put-101") :skip 0
   :reason "6 failing when booked (2026-11-23, Intel, play/intel-dvm: internal record plan-0479 (decision 773) on main f098de17): 4 a dynamic error raised; 2 another error raised; 1 of them +XQUF-10-CATEGORY-RULE-BOOKINGS+ (the case expects XQUF 1.0's category rules, or qt4tests' like rules of 2026-11-10 (XUST0001 for an updating comma operand, branch, argument, constructor, update or try operand, copy or return clause; XUST0002; XUST0028), which XQUF 3.0 drops: XQUF 3.0 §7.6 `The operand expressions of a comma expression can be expressions of any category', and XUST0002 and XUST0028 are not in its appendix D.1 (the 2026-11-10 cases judged against the tracked Note by internal record plan-0306 S2)); 4 of them +XQUF-FILE-WRITE-TRUST-BOOKINGS+ (fn:put must write a file, and the gate grants no file-write trust (XQUF 3.0 §8.1.12: `The external effects of upd:put are implementation-defined')); 1 of them +XQUF-ANYURI-LEXICAL-BOOKINGS+ (the case expects FOUP0002 for a string XSD 1.1 Part 2 §3.3.17.2 puts in xs:anyURI's lexical space (every sequence of characters matching Char))")
  ("upd/AttrDataModelErrs.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/NSBindingConflictErrs.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/mergeUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/applyUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/setToUntyped.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/propagateNamespace.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/AdditionalTyping.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/MinOther.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/RevalidationDeclarationStrict.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/RevalidationDeclarationStrictUnsupported.xml" :fail nil :skip 1
   :reason "clean")
  ("upd/RevalidationDeclarationLax.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/RevalidationDeclarationLaxUnsupported.xml" :fail nil :skip 1
   :reason "clean")
  ("upd/RevalidationDeclarationSkip.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/RevalidationDeclarationSkipUnsupported.xml" :fail nil :skip 1
   :reason "clean")
  ("upd/RevalidationDeclarationStrictandSkip.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/StaticTyping.xml" :fail nil :skip 27
   :reason "clean")
  ("upd/FullAxis.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/RelationalDataUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/AddressBookUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/SoapUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/NamespacesUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/PartsUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("upd/NilUpdates.xml" :fail nil :skip 0
   :reason "clean")
  ("ft/Examples2.2.2.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/Examples2.3.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/Examples2.3.1.xml" :fail nil :skip 1
   :reason "clean")
  ("ft/Examples3.2.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/Examples3.3.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.4.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.4.1.xml" :fail nil :skip 1
   :reason "clean")
  ("ft/Examples3.4.2.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/Examples3.4.3.xml" :fail nil :skip 3
   :reason "clean")
  ("ft/Examples3.4.4.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.4.5.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.4.6.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.4.7.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/Examples3.4.8.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.5.1.xml" :fail nil :skip 1
   :reason "clean")
  ("ft/Examples3.5.2.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.5.3.xml" :fail nil :skip 1
   :reason "clean")
  ("ft/Examples3.5.4.xml" :fail nil :skip 3
   :reason "clean")
  ("ft/Examples3.6.1.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/Examples3.6.2.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/Examples3.6.3.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/Examples3.6.4.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/Examples3.6.5.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/Examples3.7.xml" :fail nil :skip 1
   :reason "clean")
  ("ft/ForScoreExpr.xml" :fail nil :skip 11
   :reason "clean")
  ("ft/LetScoreExpr.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/FTContains.xml" :fail nil :skip 17
   :reason "clean")
  ("ft/FTSelection.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/FTWords.xml" :fail nil :skip 68
   :reason "clean")
  ("ft/FTTimes.xml" :fail nil :skip 20
   :reason "clean")
  ("ft/FTOr.xml" :fail nil :skip 15
   :reason "clean")
  ("ft/FTAnd.xml" :fail nil :skip 11
   :reason "clean")
  ("ft/FTUnaryNot.xml" :fail nil :skip 7
   :reason "clean")
  ("ft/FTMildNot.xml" :fail nil :skip 11
   :reason "clean")
  ("ft/MatchOptions.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/FTLanguage.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/FTWildcard.xml" :fail nil :skip 21
   :reason "clean")
  ("ft/FTThesaurus.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/FTStemming.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTCase.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/FTDiacritics.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/FTStopWord.xml" :fail nil :skip 9
   :reason "clean")
  ("ft/ExtensionOption.xml" :fail nil :skip 3
   :reason "clean")
  ("ft/PositionalFilters.xml" :fail nil :skip 7
   :reason "clean")
  ("ft/FTOrder.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/FTWindow.xml" :fail nil :skip 21
   :reason "clean")
  ("ft/FTDistance.xml" :fail nil :skip 33
   :reason "clean")
  ("ft/FTScope.xml" :fail nil :skip 19
   :reason "clean")
  ("ft/FTContent.xml" :fail nil :skip 10
   :reason "clean")
  ("ft/Weight.xml" :fail nil :skip 14
   :reason "clean")
  ("ft/FTIgnoreOption.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTExtensionSelections.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/FTMildNotUnconstrained.xml" :fail nil :skip 9
   :reason "clean")
  ("ft/FTUnaryNotUnconstrained.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTUnitandFTBigUnit.xml" :fail nil :skip 18
   :reason "clean")
  ("ft/FTOrderUnconstrained.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTScopeUnconstrained.xml" :fail nil :skip 10
   :reason "clean")
  ("ft/FTWindowUnconstrained.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTDistanceUnconstrained.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTTimesUnconstrained.xml" :fail nil :skip 20
   :reason "clean")
  ("ft/FTContentUnconstrained.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/FTCaseUnconstrained.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/FTStopWordUnconstrained.xml" :fail nil :skip 14
   :reason "clean")
  ("ft/FTLanguageUnconstrained.xml" :fail nil :skip 2
   :reason "clean")
  ("ft/IgnoreUnconstrained.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/ScoringUnconstrained.xml" :fail nil :skip 12
   :reason "clean")
  ("ft/NegativeWeights.xml" :fail nil :skip 5
   :reason "clean")
  ("ft/UseCase-ELEMENT.xml" :fail nil :skip 11
   :reason "clean")
  ("ft/UseCase-ACROSS.xml" :fail nil :skip 11
   :reason "clean")
  ("ft/UseCase-OTHER.xml" :fail nil :skip 3
   :reason "clean")
  ("ft/UseCase-WILDCARD.xml" :fail nil :skip 10
   :reason "clean")
  ("ft/UseCase-STEMMING.xml" :fail nil :skip 4
   :reason "clean")
  ("ft/UseCase-THESAURUS.xml" :fail nil :skip 12
   :reason "clean")
  ("ft/UseCase-STOP-WORD.xml" :fail nil :skip 6
   :reason "clean")
  ("ft/UseCase-CHARACTER.xml" :fail nil :skip 8
   :reason "clean")
  ("ft/UseCase-LOGICAL.xml" :fail nil :skip 14
   :reason "clean")
  ("ft/UseCase-CARDINALITY.xml" :fail nil :skip 8
   :reason "clean")
  ("ft/UseCase-PROXIMITY.xml" :fail nil :skip 10
   :reason "clean")
  ("ft/UseCase-AXES.xml" :fail nil :skip 7
   :reason "clean")
  ("ft/UseCase-IGNORE.xml" :fail nil :skip 8
   :reason "clean")
  ("ft/UseCase-FULL-TEXT-COMPOSABILITY.xml" :fail nil :skip 7
   :reason "clean")
  ("ft/UseCase-XQUERY-XPATH-COMPOSABILITY.xml" :fail nil :skip 10
   :reason "clean")
  ("ft/UseCase-SCORE.xml" :fail nil :skip 7
   :reason "clean")
  ("ft/Catalog.xml" :fail nil :skip 3
   :reason "clean")))
