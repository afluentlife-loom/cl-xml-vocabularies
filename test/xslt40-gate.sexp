;;;; test/xslt40-gate.sexp — the xslt40-test corpus booked for the gate (test/gate-40.lisp).
;;;; Measured 2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —
;;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])
(:corpus :xslt40-test
 :measured "2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b"
 :sets
 (
  ("as" :fail nil :skip 7
   :reason "clean")
  ("avt" :fail nil :skip 0
   :reason "clean")
  ("capture" :fail ("capture-201" "capture-206" "capture-207") :skip 0
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a static error raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("declared-modes" :fail nil :skip 0
   :reason "clean")
  ("disable-output-escaping" :fail nil :skip 4
   :reason "clean")
  ("expand-text" :fail nil :skip 0
   :reason "clean")
  ("fixed-namespaces" :fail nil :skip 0
   :reason "clean")
  ("match" :fail nil :skip 9
   :reason "clean")
  ("mode" :fail ("mode-4007" "mode-4013" "mode-4014") :skip 4
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 another error raised; 1 an error the case expects is not raised; 2 of them +MODE-RESULT-TYPE-CODE-BOOKINGS+ (corpus vs draft: a result the mode's as= refuses expects XPTY0004, where spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode” says `a type error [see ERR XTTE0505] is raised if the result of the template rule cannot be coerced to a value of type T', day5 item 01); 1 of them +MODE-RESULT-TYPE-ATOMIZED-BOOKINGS+ (corpus vs draft: the built-in deep-copy's element is atomized and its untypedAtomic cast to the mode's xs:integer by spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” (`J is atomized to produce a sequence of atomic items'), so the coercion the corpus expects to fail succeeds, day5 item 01)")
  ("package-version" :fail nil :skip 2
   :reason "clean")
  ("priority" :fail ("priority-010" "priority-012" "priority-013"
                     "priority-014" "priority-015" "priority-016"
                     "priority-017" "priority-018" "priority-020"
                     "priority-030" "priority-031" "priority-032"
                     "priority-033" "priority-100" "priority-101"
                     "priority-102" "priority-103" "priority-104"
                     "priority-105" "priority-106" "priority-107"
                     "priority-108" "priority-109" "priority-120"
                     "priority-121" "priority-122" "priority-123"
                     "priority-124" "priority-125" "priority-126"
                     "priority-140" "priority-141" "priority-142"
                     "priority-143" "priority-160" "priority-161"
                     "priority-162" "priority-163") :skip 0
   :reason "38 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 38 syntax refused; 38 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("select" :fail nil :skip 1
   :reason "clean")
  ("shadow" :fail nil :skip 0
   :reason "clean")
  ("static" :fail ("static-013" "static-027") :skip 0
   :reason "2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 another error raised")
  ("streamable" :fail nil :skip 0
   :reason "clean")
  ("strip-type-annotations" :fail nil :skip 3
   :reason "clean")
  ("tunnel" :fail nil :skip 0
   :reason "clean")
  ("use-when" :fail ("use-when-4003") :skip 3
   :reason "2 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record plan-0145 S2), stably: use-when-4003 uses XPath 4.0's `declare namespace' prologue inside a use-when, which this XPath parser does not read, so its prefix is unbound (XPST0081 where the case expects XPST0017); use-when-4001 hands fn:parse-html a node (XPTY0004). Until internal record plan-0145 this reason said 3 and named use-when-4002 with -4003, which passes, measured 2026-11-09.")
  ("validation" :fail nil :skip 10
   :reason "clean")
  ("version" :fail nil :skip 2
   :reason "clean")
  ("xpath-default-namespace" :fail nil :skip 0
   :reason "clean")
  ("accept" :fail nil :skip 0
   :reason "clean")
  ("accumulator" :fail ("accumulator-102") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 syntax refused; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("attribute-set" :fail nil :skip 1
   :reason "clean")
  ("character-map" :fail ("character-map-401" "character-map-402"
                          "character-map-403" "character-map-404") :skip 0
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a function does not resolve; 1 syntax refused; 3 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("context-item" :fail nil :skip 0
   :reason "clean")
  ("expose" :fail ("expose-927") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("function" :fail ("function-0304" "function-40-012") :skip 8
   :reason "2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 syntax refused; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("global-context-item" :fail nil :skip 0
   :reason "clean")
  ("import" :fail ("import-2202a") :skip 5
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("import-schema" :fail ("import-schema-077" "import-schema-167") :skip 1
   :reason "2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 other; 2 of them +XSLT40-MISSING-SCHEMA-FILE-BOOKINGS+ (corpus: the environment names a schema document the corpus does not ship (schema087.xsd, schema171a.xsd: in neither the XSLT 4.0 nor the XSLT 3.0 suite), so no processor can load it, internal record plan-0003 S2)")
  ("include" :fail ("include-0901b" "include-0902b" "include-0907a") :skip 9
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 a static error raised; 1 a wrong answer; 2 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("mode.enclosing" :fail nil :skip 0
   :reason "clean")
  ("namespace-alias" :fail ("namespace-alias-1903") :skip 0
   :reason "1 failing when booked (2026-11-30, Intel, play/intel-nsd: internal record plan-0659 S2 (decision 1122) on b17c59d1): 1 a wrong answer")
  ("output" :fail ("output-0727" "output-0730" "output-0732" "output-0734") :skip 8
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a static error raised; 1 a wrong answer; 3 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("override" :fail nil :skip 0
   :reason "clean")
  ("note" :fail nil :skip 0
   :reason "clean")
  ("package" :fail ("package-021err") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("package-location" :fail ("package-location-001" "package-location-002"
                             "package-location-003" "package-location-004"
                             "package-location-005" "package-location-291") :skip 0
   :reason "6 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 5 a static error raised; 1 another error raised; 5 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("param" :fail nil :skip 0
   :reason "clean")
  ("strip-space" :fail ("strip-space-009") :skip 1
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("template" :fail nil :skip 0
   :reason "clean")
  ("use-package" :fail nil :skip 4
   :reason "clean")
  ("variable" :fail ("variable-4903") :skip 2
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a static error raised")
  ("axes" :fail nil :skip 0
   :reason "clean")
  ("castable" :fail nil :skip 0
   :reason "clean")
  ("data-manipulation" :fail nil :skip 0
   :reason "clean")
  ("expression" :fail ("expression-0202") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 syntax refused; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("for" :fail nil :skip 0
   :reason "clean")
  ("higher-order-functions" :fail ("higher-order-functions-051a"
                                   "higher-order-functions-054a"
                                   "higher-order-functions-066a"
                                   "higher-order-functions-070a"
                                   "higher-order-functions-077"
                                   "higher-order-functions-078") :skip 4
   :reason "6 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a dynamic error raised; 2 a function does not resolve; 1 other; 4 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("math" :fail nil :skip 1
   :reason "clean")
  ("nodetest" :fail nil :skip 0
   :reason "clean")
  ("path" :fail nil :skip 0
   :reason "clean")
  ("predicate" :fail nil :skip 0
   :reason "clean")
  ("treat-as" :fail nil :skip 0
   :reason "clean")
  ("type-expr" :fail nil :skip 0
   :reason "clean")
  ("type-functions" :fail nil :skip 1
   :reason "clean")
  ("xpath-compat" :fail nil :skip 0
   :reason "clean")
  ("accessor" :fail nil :skip 1
   :reason "clean")
  ("apply-templates-fn" :fail nil :skip 0
   :reason "clean")
  ("available-system-properties" :fail nil :skip 0
   :reason "clean")
  ("base-uri" :fail nil :skip 0
   :reason "clean")
  ("collection" :fail nil :skip 0
   :reason "clean")
  ("core-function" :fail nil :skip 0
   :reason "clean")
  ("copy-of" :fail nil :skip 0
   :reason "clean")
  ("current" :fail nil :skip 1
   :reason "clean")
  ("current-output-uri" :fail ("current-output-uri-402") :skip 1
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("deep-equal" :fail nil :skip 0
   :reason "clean")
  ("document" :fail ("document-4012" "document-4045" "document-4066"
                     "document-4067") :skip 0
   :reason "4 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record plan-0145 S2), stably — corpus against the draft, none an engine gap. -4012 names bib-invalid.xml, which the corpus does not ship: FODC0002 before any DTD is read, corpus (internal record plan-0045 S4). -4045, strict validation with no schema imported: XTTE1512, as the xsl:copy-of the draft defines it by gives (`there is no matching top-level declaration in the schema'). -4066 expects FODC0002 where strict validation against the imported bib.xsd succeeds: F&O 4.0 §17.1.1, use-xsi-schema-location false, `Any xsi:schemaLocation and xsi:noNamespaceSchemaLocation attributes in the document are ignored', so spec-correct (internal record plan-0045 S4). -4067's catalogue asserts '4' of a type-annotation name while its stylesheet's own result block says FODC0002. Until internal record plan-0145 this reason said 12 and that this processor has no DTD validation; it has (src/dom/dtd-validate.lisp), and -4010..4014, -4032, -4033 and -4065 pass, measured 2026-11-09. The corpus keys `trusted' and `strip-space-2684' are read as trust-external and strip-space under F&O 4.0 §1.7 (a) since X44a (David's rule of 2026-10-16), retiring -4030, -4031, -4043, -4044, -4051.")
  ("extension-functions" :fail ("extension-functions-0105") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("format-date" :fail nil :skip 3
   :reason "clean")
  ("format-date-en" :fail nil :skip 0
   :reason "clean")
  ("format-number" :fail ("format-number-071") :skip 6
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("function-available" :fail ("function-available-1009") :skip 2
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("function-lookup" :fail nil :skip 0
   :reason "clean")
  ("id" :fail nil :skip 0
   :reason "clean")
  ("innermost" :fail nil :skip 0
   :reason "clean")
  ("json-to-xml" :fail nil :skip 1
   :reason "clean")
  ("key" :fail ("key-103b") :skip 1
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("load-xquery-module" :fail ("load-xquery-module-001") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("map-for-key" :fail nil :skip 0
   :reason "clean")
  ("normalize-unicode" :fail nil :skip 0
   :reason "clean")
  ("outermost" :fail nil :skip 0
   :reason "clean")
  ("position" :fail nil :skip 0
   :reason "clean")
  ("resolve-uri" :fail nil :skip 0
   :reason "clean")
  ("root" :fail nil :skip 0
   :reason "clean")
  ("snapshot" :fail nil :skip 0
   :reason "clean")
  ("stream-available" :fail nil :skip 0
   :reason "clean")
  ("system-property" :fail ("system-property-012") :skip 6
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 of them +SUPPORTS-STREAMING-NO-BOOKINGS+ (supports-streaming answers \"no\" until the streaming census meets done, David 2026-10-21, as XSLT 3.0's system-property-012, internal record plan-0003 S10)")
  ("transform" :fail ("transform-011") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("type-available" :fail nil :skip 2
   :reason "clean")
  ("unparsed-entity-uri" :fail nil :skip 0
   :reason "clean")
  ("unparsed-text" :fail ("unparsed-text-4001") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 syntax refused; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("unparsed-text-lines" :fail nil :skip 0
   :reason "clean")
  ("xml-to-json" :fail ("xml-to-json-D202-40" "xml-to-json-D203-40"
                        "xml-to-json-D204-40" "xml-to-json-D206-40") :skip 4
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 4 a wrong answer; 4 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("analyze-string" :fail ("analyze-string-405" "analyze-string-406"
                           "analyze-string-407" "analyze-string-408") :skip 6
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 a function does not resolve; 2 a dynamic error raised; 4 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("apply-imports" :fail nil :skip 0
   :reason "clean")
  ("apply-templates" :fail ("conflict-resolution-1901a") :skip 13
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 an error the case expects is not raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("array" :fail ("array-013" "array-015" "array-017" "array-020" "array-022"
                  "array-024" "array-025" "array-026") :skip 6
   :reason "8 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record plan-0145 S2), stably — none an engine gap: corpus vs draft (David 2026-10-17: follow the draft), array-013, -015, -020 and -022 read ?value on array:members' results, an earlier draft's map shape where the current one returns JNodes (F&O 4.0 §15.2.18, `Delivers the contents of an array as a sequence of JNodes'; X40 item 8; -022 is version=\"3.0\" and resolves array:members only because the XSLT 4.0 corpus switches the processor to 4.0, XEVAL::*XSLT-PROCESSOR-VERSION*), and array-017 expects XTDE4060 where the draft defines only XTTE4060 (X40 item 3); array-024 is an XSLT 4.0 type pattern (~array(…)), not implemented (the family X42c lists); array-025/-026 are version=\"3.0\" stylesheets naming xsl:array / xsl:array-member, XTSE0010 under David's 2026-10-14 version decision — the processor switch admits F&O 4.0's functions, not 4.0's instructions. array-021 passes since X42 item 0, and array-023, which this reason booked until internal record plan-0145 (it said 9), passes, measured 2026-11-09.")
  ("assert" :fail nil :skip 0
   :reason "clean")
  ("attribute" :fail nil :skip 0
   :reason "clean")
  ("call-template" :fail nil :skip 1
   :reason "clean")
  ("call-template-ext" :fail ("call-template-ext-0901") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a dynamic error raised")
  ("choose" :fail ("choose-4502" "choose-4503") :skip 0
   :reason "2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 another error raised; 2 of them +SELECT-WITH-CONTENT-CODE-BOOKINGS+ (corpus vs draft: select and content on xsl:when or xsl:otherwise expect XTSE0010, where the XSLT 4.0 draft's list says `[ERR XTSE3185] For the elements xsl:sequence, xsl:on-empty, xsl:on-non-empty, xsl:when, xsl:otherwise, … it is a static error if the select attribute is present and the instruction has children other than xsl:fallback', day5 item 01)")
  ("element" :fail nil :skip 0
   :reason "clean")
  ("construct-node" :fail ("construct-node-024a") :skip 1
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a static error raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("copy" :fail nil :skip 0
   :reason "clean")
  ("evaluate" :fail nil :skip 1
   :reason "clean; evaluate-048 skipped by name under the network mock, its body unshipped (internal record plan-0597, decision 1008; 1 failing, another error raised, when booked 2026-11-10 at i75)")
  ("for-each" :fail ("for-each-array-001" "for-each-array-002"
                     "for-each-array-003") :skip 0
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a dynamic error raised; 3 of them +ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+ (corpus behind the draft: an earlier array:members / array:of-members member shape {'value': V}, where F&O 4.0 #func-array-members says `The members of the array are delivered as a sequence of JNodes' and array:of-members takes `$input as jnode()*' (PR 2814); David 2026-10-17: follow the draft, day5 item 01)")
  ("for-each-group" :fail ("for-each-group-068a" "for-each-group-090a"
                           "for-each-group-092a" "for-each-group-403") :skip 8
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a dynamic error raised; 1 a wrong answer; 4 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("iterate" :fail nil :skip 0
   :reason "clean")
  ("lre" :fail nil :skip 0
   :reason "clean")
  ("merge" :fail ("merge-001a" "merge-021" "merge-077" "merge-201" "merge-202"
                  "merge-203" "merge-204" "merge-205" "merge-206" "merge-207"
                  "merge-208" "merge-209") :skip 1
   :reason "12 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 5 another error raised; 5 a dynamic error raised; 2 a function does not resolve; 11 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("message" :fail ("message-0502") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("next-match" :fail ("next-match-021a" "next-match-023a" "next-match-025a"
                       "next-match-039a" "next-match-404") :skip 5
   :reason "5 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 4 a wrong answer; 1 another error raised; 4 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("number" :fail ("number-4801") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("on-empty" :fail nil :skip 0
   :reason "clean")
  ("on-non-empty" :fail nil :skip 0
   :reason "clean")
  ("result-document" :fail nil :skip 12
   :reason "clean")
  ("sequence" :fail nil :skip 5
   :reason "clean")
  ("sort" :fail nil :skip 1
   :reason "clean")
  ("source-document" :fail ("stream-203a") :skip 1
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a dynamic error raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("switch" :fail nil :skip 2
   :reason "clean")
  ("text" :fail ("text-007" "text-008") :skip 0
   :reason "2 failing when re-booked (2026-10-17, WSL, play/wsl-x42 X42a; the eight cdata cases it also booked as implementation-defined pass since day7 item 05, 2026-10-22), stably: text-007/-008 put version=\"1.0\" on the xsl:text, and this engine honours an element's version (David, 2026-10-14), so its 4.0 select is XTSE0090.")
  ("try" :fail ("try-044" "try-045" "try-046" "try-049") :skip 5
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 other; 1 an error the case expects is not raised; 3 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("value-of" :fail nil :skip 0
   :reason "clean")
  ("where-populated" :fail nil :skip 0
   :reason "clean")
  ("xsl-document" :fail nil :skip 0
   :reason "clean")
  ("xsl-record" :fail ("xsl-record-001" "xsl-record-002" "xsl-record-003"
                       "xsl-record-004" "xsl-record-005" "xsl-record-006"
                       "xsl-record-007" "xsl-record-008" "xsl-record-009"
                       "xsl-record-401" "xsl-record-402" "xsl-record-403"
                       "xsl-record-404" "xsl-record-405" "xsl-record-407"
                       "xsl-record-408" "xsl-record-409" "xsl-record-410") :skip 0
   :reason "18 failing when re-booked (2026-10-17, WSL, play/wsl-x42 X42c), stably — every case needs xsl:record, which the tracked XSLT 4.0 draft (specs/xslt-40.xml, spec-queries :xslt-elements) does not define (it has xsl:record-type), so +XSLT-40-DEFINED-ELEMENTS+ has none: 16 are XTSE0010 `xsl:record is not an XSLT element' (003, 004, 405 and 410 expect another code their xsl:record would raise); xsl-record-006 is refused first for an attribute on the xsl:record (XTSE1430, extension-element-prefixes \"'f g h'\"); xsl-record-009's xsl:fallback children are TAKEN, so it ends XTTE0570 — an engine defect, not the record question: under a 4.0 compile ELEMENT-FORWARDS-COMPATIBLE-P still treats a version above 3.0 as forwards compatible, where XSLT 4.0 §3.9 makes an undefined xsl: element in a version=\"4.0\" region XTSE0010 (X42c lead). Was booked as 17 XTSE0010 since EL2 (2026-10-16); 009's answer had moved and the booking judged only pass and fail.")
  ("backwards" :fail nil :skip 0
   :reason "clean")
  ("bug" :fail nil :skip 3
   :reason "clean")
  ("built-in-templates" :fail nil :skip 1
   :reason "clean")
  ("catalog" :fail ("catalog-001" "catalog-005" "catalog-006") :skip 2
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a wrong answer; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("collations" :fail nil :skip 0
   :reason "clean")
  ("docbook" :fail nil :skip 0
   :reason "clean since internal record plan-0643: docbook-002 passes with exsl:node-set (decision 1064, internal record plan-0632), and docbook-001, which reaches DocBook's chunker, with exsl:document (decision 1084, internal record plan-0643); 2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 a dynamic error raised")
  ("embedded-stylesheet" :fail ("simplified-405") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 syntax refused")
  ("error" :fail ("error-1020b") :skip 55
   :reason "error-1160a passes under the network mock, its schema the body the suite ships (internal record plan-0597); 2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised; 1 a dynamic error raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("forwards" :fail nil :skip 0
   :reason "clean")
  ("initial-function" :fail nil :skip 0
   :reason "clean")
  ("initial-mode" :fail nil :skip 0
   :reason "clean")
  ("initial-template" :fail nil :skip 5
   :reason "clean")
  ("regex" :fail ("regex-043a" "regex-044a" "regex-090a" "regex-091a") :skip 4
   :reason "4 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 a wrong answer; 2 a dynamic error raised; 4 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("regex-syntax" :fail ("regex-syntax-0649a" "regex-syntax-0650a"
                         "regex-syntax-0651a" "regex-syntax-0652a"
                         "regex-syntax-0653a" "regex-syntax-0654a"
                         "regex-syntax-0767a" "regex-syntax-0768a"
                         "regex-syntax-0784a" "regex-syntax-0792a"
                         "regex-syntax-0807a" "regex-syntax-0808a"
                         "regex-syntax-0809a" "regex-syntax-0810a"
                         "regex-syntax-0811a" "regex-syntax-0812a"
                         "regex-syntax-0939a" "regex-syntax-0940a"
                         "regex-syntax-0941a" "regex-syntax-0978a") :skip 23
   :reason "20 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 20 a dynamic error raised; 20 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("regex-syntax-xslt20" :fail nil :skip 987
   :reason "clean")
  ("seqtor" :fail nil :skip 0
   :reason "clean")
  ("streaming-fallback" :fail nil :skip 0
   :reason "clean")
  ("whitespace" :fail nil :skip 0
   :reason "clean")
  ("xml-version" :fail ("xml-version-022") :skip 0
   :reason "1 failing when booked (2026-11-30, Intel, play/intel-nsd: internal record plan-0659 S2 (decision 1122) on b17c59d1): 1 a wrong answer")
  ("xslt-compat" :fail nil :skip 0
   :reason "clean")
  ("sf-avg" :fail nil :skip 0
   :reason "clean")
  ("sf-boolean" :fail nil :skip 0
   :reason "clean")
  ("sf-codepoints-to-string" :fail nil :skip 0
   :reason "clean")
  ("sf-copy-of" :fail nil :skip 0
   :reason "clean")
  ("sf-count" :fail nil :skip 0
   :reason "clean")
  ("sf-current" :fail nil :skip 0
   :reason "clean")
  ("sf-deep-equal" :fail nil :skip 0
   :reason "clean")
  ("sf-distinct-values" :fail nil :skip 0
   :reason "clean")
  ("sf-distinct-ordered-nodes" :fail nil :skip 0
   :reason "clean")
  ("sf-empty" :fail nil :skip 0
   :reason "clean")
  ("sf-exists" :fail nil :skip 0
   :reason "clean")
  ("sf-exactly-one" :fail nil :skip 0
   :reason "clean")
  ("sf-filter" :fail nil :skip 0
   :reason "clean")
  ("sf-fold-left" :fail nil :skip 0
   :reason "clean")
  ("sf-fold-right" :fail nil :skip 0
   :reason "clean")
  ("sf-has-children" :fail nil :skip 0
   :reason "clean")
  ("sf-head" :fail nil :skip 0
   :reason "clean")
  ("sf-innermost" :fail nil :skip 0
   :reason "clean")
  ("sf-index-of" :fail nil :skip 0
   :reason "clean")
  ("sf-insert-before" :fail nil :skip 0
   :reason "clean")
  ("sf-max" :fail nil :skip 0
   :reason "clean")
  ("sf-min" :fail nil :skip 0
   :reason "clean")
  ("sf-not" :fail nil :skip 0
   :reason "clean")
  ("sf-one-or-more" :fail nil :skip 0
   :reason "clean")
  ("sf-outermost" :fail nil :skip 0
   :reason "clean")
  ("sf-remove" :fail nil :skip 0
   :reason "clean")
  ("sf-reverse" :fail ("sf-reverse-001") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("sf-snapshot" :fail nil :skip 0
   :reason "clean")
  ("sf-string-join" :fail nil :skip 0
   :reason "clean")
  ("sf-subsequence" :fail nil :skip 0
   :reason "clean")
  ("sf-sum" :fail nil :skip 0
   :reason "clean")
  ("sf-tail" :fail nil :skip 0
   :reason "clean")
  ("sf-trace" :fail nil :skip 0
   :reason "clean")
  ("sf-unordered" :fail nil :skip 0
   :reason "clean")
  ("sf-unparsed-entity-uri" :fail nil :skip 0
   :reason "clean")
  ("sf-xml-to-json" :fail nil :skip 0
   :reason "clean")
  ("sf-zero-or-one" :fail nil :skip 0
   :reason "clean")
  ("si-apply-imports" :fail nil :skip 0
   :reason "clean")
  ("si-apply-templates" :fail nil :skip 0
   :reason "clean")
  ("si-assert" :fail nil :skip 0
   :reason "clean")
  ("si-attribute" :fail nil :skip 0
   :reason "clean")
  ("si-call-template" :fail nil :skip 0
   :reason "clean")
  ("si-choose" :fail nil :skip 0
   :reason "clean")
  ("si-copy" :fail nil :skip 0
   :reason "clean")
  ("si-copy-of" :fail nil :skip 0
   :reason "clean")
  ("si-document" :fail nil :skip 0
   :reason "clean")
  ("si-element" :fail nil :skip 0
   :reason "clean")
  ("si-for-each" :fail nil :skip 0
   :reason "clean")
  ("si-for-each-group" :fail nil :skip 0
   :reason "clean")
  ("si-fork" :fail ("si-fork-953") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 an error the case expects is not raised")
  ("si-if" :fail nil :skip 0
   :reason "clean")
  ("si-iterate" :fail nil :skip 0
   :reason "clean")
  ("si-map" :fail nil :skip 0
   :reason "clean")
  ("si-merge" :fail nil :skip 0
   :reason "clean")
  ("si-message" :fail nil :skip 0
   :reason "clean")
  ("si-next-match" :fail nil :skip 0
   :reason "clean")
  ("si-on-empty" :fail nil :skip 0
   :reason "clean")
  ("si-on-non-empty" :fail nil :skip 0
   :reason "clean")
  ("si-perform-sort" :fail nil :skip 0
   :reason "clean")
  ("si-result-document" :fail nil :skip 0
   :reason "clean")
  ("si-try" :fail nil :skip 0
   :reason "clean")
  ("si-value-of" :fail nil :skip 0
   :reason "clean")
  ("si-where-populated" :fail nil :skip 0
   :reason "clean")
  ("si-LRE" :fail nil :skip 0
   :reason "clean")
  ("su-absorbing" :fail nil :skip 0
   :reason "clean")
  ("su-ascent" :fail nil :skip 0
   :reason "clean")
  ("su-filter" :fail nil :skip 0
   :reason "clean")
  ("su-inspection" :fail nil :skip 0
   :reason "clean")
  ("su-shallow-descent" :fail nil :skip 0
   :reason "clean")
  ("su-unclassified" :fail nil :skip 0
   :reason "clean")
  ("sx-ArithmeticExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-CommaExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-ForExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-ExceptExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-FunctionCall" :fail nil :skip 0
   :reason "clean")
  ("sx-GeneralComp-eq" :fail nil :skip 0
   :reason "clean")
  ("sx-GeneralComp-ge" :fail nil :skip 0
   :reason "clean")
  ("sx-GeneralComp-gt" :fail nil :skip 0
   :reason "clean")
  ("sx-GeneralComp-le" :fail nil :skip 0
   :reason "clean")
  ("sx-GeneralComp-lt" :fail nil :skip 0
   :reason "clean")
  ("sx-GeneralComp-ne" :fail nil :skip 0
   :reason "clean")
  ("sx-IfExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-IntersectExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-InstanceofExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-MapExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-QuantifiedExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-SimpleMappingExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-SquareArrayConstructor" :fail nil :skip 0
   :reason "clean")
  ("sx-TreatExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-UnionExpr" :fail nil :skip 0
   :reason "clean")
  ("arrays" :fail ("arrays-006" "arrays-020" "arrays-021") :skip 10
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 a dynamic error raised; 1 another error raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14); 2 of them +ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+ (corpus behind the draft: an earlier array:members / array:of-members member shape {'value': V}, where F&O 4.0 #func-array-members says `The members of the array are delivered as a sequence of JNodes' and array:of-members takes `$input as jnode()*' (PR 2814); David 2026-10-17: follow the draft, day5 item 01)")
  ("boolean" :fail nil :skip 0
   :reason "clean")
  ("date" :fail ("date-053a") :skip 9
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a dynamic error raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("maps" :fail ("maps-402" "maps-403" "maps-404" "maps-405" "maps-406"
                 "maps-408" "maps-409" "maps-410" "maps-910") :skip 0
   :reason "9 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 6 a static error raised; 3 another error raised; 9 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("namespace" :fail ("namespace-1102" "namespace-2614" "namespace-2616"
                      "namespace-3002" "namespace-3003" "namespace-3004"
                      "namespace-3308" "namespace-3309" "namespace-3315") :skip 0
   :reason "9 failing when booked (2026-11-30, Intel, play/intel-nsd: internal record plan-0659 S2 (decision 1122) on b17c59d1): 9 a wrong answer")
  ("node" :fail nil :skip 0
   :reason "clean")
  ("notation" :fail nil :skip 0
   :reason "clean")
  ("record" :fail ("record-003" "record-004" "record-005" "record-009"
                   "record-019" "record-020" "record-021" "record-023") :skip 0
   :reason "8 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record plan-0145 S2), stably — XPath 4.0 records, corpus vs draft (David 2026-10-17: follow the draft). record-003/-005 coerce a map with an extra key to a record, which the draft refuses (`A map containing an entry whose key is not the name of a declared field cannot be coerced to the record type'). record-004/-009/-021 write `*' and `field?' record syntax the grammar does not have (`Extensible map types are dropped'). record-019 expects item()+ as the default field type; the draft says `If the type declaration for a particular field is omitted, then item()* is assumed'. record-023 uses xsl:record-type, not implemented, and applies templates to plain maps, which XPath 4.0 #id-record-test leaves unmatched (`A record R matches a record type T if and only if the type annotation of R is a subtype of T'). record-020 (internal record plan-0003 S3, 2026-10-26) expects XPST0003 for a field named twice, which XPath 4.0 §3.2.10.1 makes `The names of the fields in a record type must be distinct [err:XPST0021]'; it passed only while an as= reported every parse error as XPST0003 (+ITEM-TYPE-ERROR-CODE-BOOKINGS+). Until internal record plan-0145 this reason said 11 and named record-010, -011, -012, -016 and -022, which pass, measured 2026-11-09.")
  ("string" :fail nil :skip 0
   :reason "clean")
  ("type" :fail ("type-0166a" "type-0174a" "type-0175a") :skip 6
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a dynamic error raised; 3 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("type-alias" :fail ("type-alias-003" "type-alias-004" "type-alias-007"
                       "type-alias-012" "type-alias-014") :skip 1
   :reason "5 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 4 another error raised; 1 syntax refused; 3 of them +ITEM-TYPE-ERROR-CODE-BOOKINGS+ (corpus vs draft on the code: SXTA0001 is Saxon's, where an unresolved item-type reference is XPath 4.0's XPST0051 and a circular one XSLT 4.0's `[ERR XTSE4035] It is a static error for an item type named N to contain in its as attribute a reference to N'; a field named twice is spec:xpath-40#id-simple-record-types “Simple Record Types”'s `The names of the fields in a record type must be distinct [err:XPST0021]', not XPST0003, internal record plan-0003 S3); 2 of them +RECORD-SYNTAX-BEHIND-DRAFT-BOOKINGS+ (corpus behind the draft: type(N) as an item type, and an optional field `d? as T', neither of which the tracked XPath 4.0 has (spec:xpath-40#id-simple-record-types “Simple Record Types”: `FieldDeclaration ::= FieldName (\"as\" SequenceType)?'), internal record plan-0003 S3)")))
