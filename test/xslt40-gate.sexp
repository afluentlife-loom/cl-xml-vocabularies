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
  ("capture" :fail ("capture-201" "capture-207") :skip 0
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 2 a static error raised")
  ("declared-modes" :fail nil :skip 0
   :reason "clean")
  ("disable-output-escaping" :fail nil :skip 4
   :reason "clean")
  ("expand-text" :fail nil :skip 0
   :reason "clean")
  ("fixed-namespaces" :fail nil :skip 0
   :reason "clean")
  ("match" :fail ("match-286") :skip 9
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 syntax refused; Hand (internal record of 2026-12-11, decision of 2026-12-11): match-286: six of its invalid patterns compile under reading D, each an XSLT 4.0 pattern (spec:xslt-40#node-patterns “XNode Patterns”: `ArgumentP ::= VarRefXP | ConstantXP', and a second function call needs no parentheses); booked spec-correct")
  ("mode" :fail ("mode-4007" "mode-4013" "mode-4014") :skip 4
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 another error raised; 1 an error the case expects is not raised; 2 of them +MODE-RESULT-TYPE-CODE-BOOKINGS+ (corpus vs draft: a result the mode's as= refuses expects XPTY0004, where spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode” says `a type error [see ERR XTTE0505] is raised if the result of the template rule cannot be coerced to a value of type T', day5 item 01); 1 of them +MODE-RESULT-TYPE-ATOMIZED-BOOKINGS+ (corpus vs draft: the built-in deep-copy's element is atomized and its untypedAtomic cast to the mode's xs:integer by spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” (`J is atomized to produce a sequence of atomic items'), so the coercion the corpus expects to fail succeeds, day5 item 01)")
  ("package-version" :fail nil :skip 2
   :reason "clean")
  ("priority" :fail ("priority-012" "priority-013" "priority-014"
                     "priority-031" "priority-032" "priority-033"
                     "priority-124" "priority-141" "priority-160"
                     "priority-162" "priority-163") :skip 0
   :reason "11 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 7 a wrong answer; 4 syntax refused; 11 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified)")
  ("select" :fail nil :skip 1
   :reason "clean")
  ("shadow" :fail nil :skip 0
   :reason "clean")
  ("static" :fail ("static-013") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised; static-027 (the wrong answer) left at internal record of 2026-12-10, decision of 2026-12-10: it passes")
  ("streamable" :fail nil :skip 0
   :reason "clean")
  ("strip-type-annotations" :fail nil :skip 3
   :reason "clean")
  ("tunnel" :fail nil :skip 0
   :reason "clean")
  ("use-when" :fail ("use-when-4003") :skip 3
   :reason "1 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably: use-when-4003 uses XPath 4.0's `declare namespace' prologue inside a use-when, which this XPath parser does not read, so its prefix is unbound (XPST0081 where the case expects XPST0017). use-when-4001, which handed fn:parse-html a node (XPTY0004), passes since internal record of 2026-11-09 S3 (the call door reads fn:parse-html's choice-typed $html) and left the row at i75's re-booking (2026-11-10); this reason said 2 until internal record of 2026-12-07 (2026-12-07). Until internal record of 2026-11-09 this reason said 3 and named use-when-4002 with -4003, which passes, measured 2026-11-09.")
  ("validation" :fail nil :skip 10
   :reason "clean")
  ("version" :fail nil :skip 2
   :reason "clean")
  ("xpath-default-namespace" :fail nil :skip 0
   :reason "clean")
  ("accept" :fail nil :skip 0
   :reason "clean")
  ("accumulator" :fail nil :skip 0
   :reason "clean")
  ("attribute-set" :fail nil :skip 1
   :reason "clean")
  ("character-map" :fail ("character-map-026" "character-map-401"
                          "character-map-402" "character-map-403"
                          "character-map-404") :skip 0
   :reason "5 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 4 a function does not resolve; 1 a wrong answer; 3 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified)")
  ("context-item" :fail ("context-item-911") :skip 0
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 another error raised; Hand (internal record of 2026-12-11, decision of 2026-12-11): context-item-911 expects XPTY0019; spec:xpath-40#id-path-operator “Path Operator (/)”: `Error code XPTY0019 is replaced by XPTY0004.'; booked spec-correct")
  ("expose" :fail ("expose-927") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("function" :fail ("function-1018" "function-40-012" "function-40-903") :skip 8
   :reason "3 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 2 another error raised; 1 a wrong answer")
  ("global-context-item" :fail nil :skip 0
   :reason "clean")
  ("import" :fail ("import-2202a") :skip 5
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("import-schema" :fail ("import-schema-077" "import-schema-167") :skip 1
   :reason "2 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 other; 2 of them +XSLT40-MISSING-SCHEMA-FILE-BOOKINGS+ (corpus: the environment names a schema document the corpus does not ship (schema087.xsd, schema171a.xsd: in neither the XSLT 4.0 nor the XSLT 3.0 suite), so no processor can load it, internal record of 2026-10-26 S2)")
  ("include" :fail ("include-0901b" "include-0902b" "include-0907a") :skip 9
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 2 a static error raised; 1 a wrong answer; 2 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("mode.enclosing" :fail nil :skip 0
   :reason "clean")
  ("namespace-alias" :fail nil :skip 0
   :reason "clean")
  ("output" :fail ("output-0734") :skip 8
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 a wrong answer")
  ("override" :fail ("override-f-020") :skip 0
   :reason "1 failing when booked (2026-12-10, the x86-64 Linux machine, play/wsl-sot: internal record of 2026-12-10 (decision of 2026-12-10)): 1 another error raised; Hand (internal record of 2026-12-10, decision of 2026-12-10, David: `R059 follow the spec as recommended'): override-f-020 overrides p:f inside xsl:override and also declares its own top-level p:f of the same arity, and accepts XTSE0770 or XTSE3050; spec:xslt-40#package-overriding-components “Overriding Components from a Used Package” says `[ERR XTSE3055] It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence', so the engine raises XTSE3055; booked in the xslt30 ceilings since internal record of 2026-12-10")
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
  ("variable" :fail ("variable-0120" "variable-4903") :skip 2
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 a static error raised; 1 another error raised")
  ("axes" :fail nil :skip 0
   :reason "clean")
  ("castable" :fail nil :skip 0
   :reason "clean")
  ("data-manipulation" :fail nil :skip 0
   :reason "clean")
  ("expression" :fail nil :skip 0
   :reason "clean")
  ("for" :fail nil :skip 0
   :reason "clean")
  ("higher-order-functions" :fail ("higher-order-functions-066a"
                                   "higher-order-functions-077"
                                   "higher-order-functions-078") :skip 4
   :reason "3 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 2 a dynamic error raised; 1 a function does not resolve; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified)")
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
  ("base-uri" :fail ("base-uri-051a" "base-uri-051b") :skip 0
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 2 a dynamic error raised; Hand (internal record of 2026-12-11, decision of 2026-12-11): both read an external entity, through fn:doc and fn:document; spec:fn-40#func-doc “fn:doc”: trust-external's `Default: fn:false()', and `A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true'; booked spec-correct")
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
   :reason "4 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably — corpus against the draft, none an engine gap. -4012 names bib-invalid.xml, which the corpus does not ship: FODC0002 before any DTD is read, corpus (internal record of 2026-10-29 S4). -4045, strict validation with no schema imported: XTTE1512, as the xsl:copy-of the draft defines it by gives (`there is no matching top-level declaration in the schema'). -4066 expects FODC0002 where strict validation against the imported bib.xsd succeeds: F&O 4.0 §17.1.1, use-xsi-schema-location false, `Any xsi:schemaLocation and xsi:noNamespaceSchemaLocation attributes in the document are ignored', so spec-correct (internal record of 2026-10-29 S4). -4067's catalogue asserts '4' of a type-annotation name while its stylesheet's own result block says FODC0002. Until internal record of 2026-11-09 this reason said 12 and that this processor has no DTD validation; it has (src/dom/dtd-validate.lisp), and -4010..4014, -4032, -4033 and -4065 pass, measured 2026-11-09. The corpus keys `trusted' and `strip-space-2684' are read as trust-external and strip-space under F&O 4.0 §1.7 (a) since X44a (David's rule of 2026-10-16), retiring -4030, -4031, -4043, -4044, -4051.")
  ("extension-functions" :fail ("extension-functions-0105") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 another error raised")
  ("format-date" :fail nil :skip 3
   :reason "clean")
  ("format-date-en" :fail ("format-date-en-029") :skip 0
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 a wrong answer; Hand (internal record of 2026-12-11, decision of 2026-12-11): format-date-en-029 reads -0055 with no year zero; spec:fn-40#date-time-duration-conformance “Limits and precision”: `In the 4.0 version of this specification, the value space includes values with year zero'; booked spec-correct")
  ("format-number" :fail ("format-number-071") :skip 6
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer")
  ("function-available" :fail nil :skip 2
   :reason "clean")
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
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 a wrong answer; 1 of them +SUPPORTS-STREAMING-NO-BOOKINGS+ (supports-streaming answers \"no\" until the streaming census meets done, David 2026-10-21, as XSLT 3.0's system-property-012, internal record of 2026-10-26 S10)")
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
  ("xml-to-json" :fail nil :skip 4
   :reason "clean")
  ("analyze-string" :fail ("analyze-string-085" "analyze-string-405"
                           "analyze-string-407" "analyze-string-408") :skip 6
   :reason "4 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 2 a function does not resolve; 1 a wrong answer; 1 another error raised; 3 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified); Hand (internal record of 2026-12-11, decision of 2026-12-11): analyze-string-085 expects XPTY0020; spec:xpath-40#id-axis-steps “Axis Steps”: `Error code XPTY0020 is replaced by XPTY0004.'; booked spec-correct")
  ("apply-imports" :fail nil :skip 0
   :reason "clean")
  ("apply-templates" :fail ("conflict-resolution-1901a") :skip 13
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 an error the case expects is not raised; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (the corpus assumes a processor-level 4.0; this engine honours the stylesheet's version, David 2026-10-14)")
  ("array" :fail ("array-013" "array-015" "array-017" "array-020" "array-022"
                  "array-025") :skip 6
   :reason "6 failing when re-booked on 2026-12-11, stably: array-024 and array-026 pass now that a lower-version stylesheet takes the processor's own version by default, and array-025 still fails under it, its cause there not yet classified. Until then 8 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably — none an engine gap: corpus vs draft (David 2026-10-17: follow the draft), array-013, -015, -020 and -022 read ?value on array:members' results, an earlier draft's map shape where the current one returns JNodes (F&O 4.0 §15.2.18, `Delivers the contents of an array as a sequence of JNodes'; X40 item 8; -022 is version=\"3.0\" and resolves array:members only because the XSLT 4.0 corpus switches the processor to 4.0, XEVAL::*XSLT-PROCESSOR-VERSION*), and array-017 expects XTDE4060 where the draft defines only XTTE4060 (X40 item 3); array-024 is an XSLT 4.0 type pattern (~array(…)), not implemented (the family X42c lists); array-025/-026 are version=\"3.0\" stylesheets naming xsl:array / xsl:array-member, XTSE0010 under David's 2026-10-14 version decision — the processor switch admits F&O 4.0's functions, not 4.0's instructions. array-021 passes since X42 item 0, and array-023, which this reason booked until internal record of 2026-11-09 (it said 9), passes, measured 2026-11-09.")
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
  ("construct-node" :fail nil :skip 1
   :reason "clean")
  ("copy" :fail nil :skip 0
   :reason "clean")
  ("evaluate" :fail ("evaluate-015" "evaluate-042") :skip 1
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 another error raised; 1 a dynamic error raised; Hand (internal record of 2026-12-10, decision of 2026-12-10, David: `R013 follow the spec over the test'): evaluate-042 expects XPST0008 for the target `$p1 + $p2', whose $p2 neither with-params nor xsl:with-param supplies; that is a static error of the target, and spec:xslt-40#dynamic-xpath “Dynamic XPath Evaluation” says `[ERR XTDE3160] It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification)', so the engine raises XTDE3160; booked in the xslt30 ceilings since internal record of 2026-12-10; evaluate-048 skipped by name under the network mock, its body unshipped (internal record of 2026-11-27, decision of 2026-11-27; 1 failing, another error raised, when booked 2026-11-10 at i75); Hand (internal record of 2026-12-11, decision of 2026-12-11): evaluate-015's xsl:evaluate has no trusted=, whose default is no (spec:xslt-40#dynamic-xpath “Dynamic XPath Evaluation”: `trusted? = { boolean }〔'no'〕'); spec:xslt-40#incompatibilities “Incompatibilities with XSLT 3.0”: `The trusted attribute of xsl:evaluate is new in XSLT 4.0, and its default value is no.', and under spec:xslt-40#evaluate-static-context “Static context for the target expression” its security-sensitive functions are sandboxed, so the function it calls, itself evaluating dynamically, is XTDE3175; booked spec-correct")
  ("for-each" :fail ("for-each-array-001" "for-each-array-002"
                     "for-each-array-003") :skip 0
   :reason "3 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 3 a dynamic error raised; 3 of them +ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+ (corpus behind the draft: an earlier array:members / array:of-members member shape {'value': V}, where F&O 4.0 #func-array-members says `The members of the array are delivered as a sequence of JNodes' and array:of-members takes `$input as jnode()*' (PR 2814); David 2026-10-17: follow the draft, day5 item 01)")
  ("for-each-group" :fail nil :skip 8
   :reason "clean")
  ("iterate" :fail nil :skip 0
   :reason "clean")
  ("lre" :fail nil :skip 0
   :reason "clean")
  ("merge" :fail ("merge-001a" "merge-077" "merge-201" "merge-202" "merge-203"
                  "merge-204" "merge-205" "merge-206" "merge-207" "merge-208"
                  "merge-209") :skip 1
   :reason "11 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 5 a dynamic error raised; 4 another error raised; 2 a function does not resolve; 10 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified)")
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
  ("result-document" :fail ("result-document-0304") :skip 12
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 a wrong answer; Hand (internal record of 2026-12-11, decision of 2026-12-11): result-document-0304 expects Serialization 3.1's map{…}; spec:ser-40#adaptive-output “Adaptive Output Method”: `A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword'; booked spec-correct")
  ("sequence" :fail nil :skip 5
   :reason "clean")
  ("sort" :fail nil :skip 1
   :reason "clean")
  ("source-document" :fail nil :skip 1
   :reason "clean")
  ("switch" :fail nil :skip 2
   :reason "clean")
  ("text" :fail ("text-007") :skip 0
   :reason "1 failing when re-booked on 2026-12-11, stably: text-008 passes now that a lower-version stylesheet takes the processor's own version by default, and text-007 still fails under it, its cause there not yet classified. Until then 2 failing when re-booked (2026-10-17, the x86-64 Linux machine, play/wsl-x42 X42a; the eight cdata cases it also booked as implementation-defined pass since day7 item 05, 2026-10-22), stably: text-007/-008 put version=\"1.0\" on the xsl:text, and this engine honours an element's version (David, 2026-10-14), so its 4.0 select is XTSE0090.")
  ("try" :fail ("try-049") :skip 5
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): an error the case expects is not raised. try-044, -045 and -046 unbooked 2026-12-07 (internal record of 2026-12-07, decision of 2026-12-07(a)): XSLT 4.0's catch variables are declared at the 4.0 processor level whatever the stylesheet's version")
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
   :reason "18 failing when re-booked (2026-10-17, the x86-64 Linux machine, play/wsl-x42 X42c), stably — every case needs xsl:record, which the tracked XSLT 4.0 draft (specs/xslt-40.xml, spec-queries :xslt-elements) does not define (it has xsl:record-type), so +XSLT-40-DEFINED-ELEMENTS+ has none: 16 are XTSE0010 `xsl:record is not an XSLT element' (003, 004, 405 and 410 expect another code their xsl:record would raise); xsl-record-006 is refused first for an attribute on the xsl:record (XTSE1430, extension-element-prefixes \"'f g h'\"); xsl-record-009's xsl:fallback children are TAKEN, so it ends XTTE0570 — an engine defect, not the record question: under a 4.0 compile ELEMENT-FORWARDS-COMPATIBLE-P still treats a version above 3.0 as forwards compatible, where XSLT 4.0 §3.9 makes an undefined xsl: element in a version=\"4.0\" region XTSE0010 (X42c lead). Was booked as 17 XTSE0010 since EL2 (2026-10-16); 009's answer had moved and the booking judged only pass and fail.")
  ("backwards" :fail nil :skip 0
   :reason "clean")
  ("bug" :fail nil :skip 3
   :reason "clean")
  ("built-in-templates" :fail nil :skip 1
   :reason "clean")
  ("catalog" :fail ("catalog-001" "catalog-004" "catalog-005" "catalog-006"
                    "catalog-012") :skip 2
   :reason "5 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 3 a dynamic error raised; 2 a wrong answer; 1 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified)")
  ("collations" :fail nil :skip 0
   :reason "clean")
  ("docbook" :fail ("docbook-001" "docbook-002") :skip 0
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 2 a dynamic error raised; Hand (internal record of 2026-12-11, decision of 2026-12-11): both read a document whose external DTD (l10n.dtd) is refused; spec:fn-40#func-doc “fn:doc”: trust-external's `Default: fn:false()', and `A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true'; booked spec-correct. Clean from internal record of 2026-11-29 (exsl:node-set, decision of 2026-10-06; exsl:document, decision of 2026-11-29) until decision of 2026-12-11")
  ("embedded-stylesheet" :fail ("simplified-405") :skip 0
   :reason "1 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 1 syntax refused")
  ("error" :fail ("error-0600a" "error-0720a" "error-0720b" "error-0720c"
                  "error-0720d" "error-XPTY0019a" "error-XPTY0020a"
                  "error-XPTY0020b") :skip 55
   :reason "8 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 8 another error raised; Hand (internal record of 2026-12-10, decision of 2026-12-10, R014): error-0600a expects XSLT 2.0's XTTE0600 for a template parameter whose default 3.5 does not convert to xs:integer, a code neither XSLT 3.0 nor the 4.0 draft defines; spec:xslt-40#parameter-type “The Required Type of a Parameter” says `If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value' and `[ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter, or of the context item, does not match the required type', so the engine raises XTTE0590; booked in the xslt30 ceilings since internal record of 2026-12-10; (internal record of 2026-12-11, decision of 2026-12-11) error-0720a to -d expect XSLT 2.0's static XTSE0720 for an attribute set that uses itself, a code the 4.0 draft does not define; spec:xslt-40#circularity “Circular Definitions” says `any requirement to evaluate an attribute set in the course of its own evaluation is considered an error' and `[ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error', so the engine raises XTDE0640 when the set is evaluated; booked in the xslt30 ceilings since internal record of 2026-12-11; error-1160a passes under the network mock, its schema the body the suite ships (internal record of 2026-11-27); Hand (internal record of 2026-12-11, decision of 2026-12-11): error-XPTY0019a expects XPTY0019 and error-XPTY0020a/-b XPTY0020; spec:xpath-40#id-path-operator “Path Operator (/)”: `Error code XPTY0019 is replaced by XPTY0004.', and spec:xpath-40#id-axis-steps “Axis Steps”: `Error code XPTY0020 is replaced by XPTY0004.'; booked spec-correct")
  ("forwards" :fail nil :skip 0
   :reason "clean")
  ("initial-function" :fail nil :skip 0
   :reason "clean")
  ("initial-mode" :fail nil :skip 0
   :reason "clean")
  ("initial-template" :fail nil :skip 5
   :reason "clean")
  ("regex" :fail nil :skip 4
   :reason "clean")
  ("regex-syntax" :fail nil :skip 23
   :reason "clean")
  ("regex-syntax-xslt20" :fail nil :skip 987
   :reason "clean")
  ("seqtor" :fail nil :skip 0
   :reason "clean")
  ("streaming-fallback" :fail nil :skip 0
   :reason "clean")
  ("whitespace" :fail nil :skip 0
   :reason "clean")
  ("xml-version" :fail nil :skip 0
   :reason "clean")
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
  ("si-apply-templates" :fail ("si-apply-templates-013") :skip 0
   :reason "1 failing when booked (2026-12-09, the x86-64 Linux machine, play/wsl-sas: internal record plan-1001 (decision of 2026-12-09)): 1 a wrong answer; Hand (internal record plan-1001, decision of 2026-12-09, David: `Follow the text, book 013'): si-apply-templates-013 expects xs:untyped where the built-in shallow-copy rule, xsl:copy validation=\"preserve\" (spec:xslt-30#built-in-templates-shallow-copy), gives the element copy xs:anyType, as spec:xslt-30#validating-using-validation-attribute “Validation using the [xsl:]validation Attribute” says `The value preserve indicates that nodes that are copied will retain their type annotations, but nodes whose content is newly constructed will be annotated as xs:anyType in the case of elements'; spec:xslt-30#schema-aware-conformance reads preserve as strip only for a non-schema-aware processor, and the case declares no schema_aware=false dependency; booked in the xslt30 ceilings since internal record plan-1001")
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
  ("si-fork" :fail ("si-fork-814" "si-fork-953") :skip 0
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 an error the case expects is not raised; 1 another error raised; Hand (internal record of 2026-12-11, decision of 2026-12-11): si-fork-814 expects XSLT 3.0's XTDE3365 for a duplicate map key; spec:xpath-40#id-map-constructors “Map Constructors”: `If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137]'; booked spec-correct")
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
  ("si-result-document" :fail ("si-result-document-024") :skip 0
   :reason "1 failing when booked (2026-12-07, M5, play/m5-rbk: i420 rebooking): 1 a wrong answer; Hand (internal record of 2026-12-07, from internal record of 2026-12-06, decision of 2026-12-06): si-result-document-024 expects xs:untyped where xsl:result-document validation=\"lax\" with no declaration gives xs:anyType, as spec:xslt-30#validating-using-validation-attribute “Validation using the [xsl:]validation Attribute” (XSLT 3.0 §25.4.1.1) says `Any nodes whose validation outcome is a validity property of notKnown are annotated as xs:anyType in the case of an element'; booked in the xslt30 ceilings since internal record of 2026-12-06")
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
  ("sx-GeneralComp-eq" :fail ("sx-gc-eq-016" "sx-gc-eq-020" "sx-gc-eq-021"
                              "sx-gc-eq-116" "sx-gc-eq-120" "sx-gc-eq-121") :skip 0
   :reason "6 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 6 a wrong answer; Hand (internal record of 2026-12-11, decision of 2026-12-11): the six keep XPath 3.1's comparison of a double with a decimal as xs:double; spec:fn-40#comp.numeric “Comparing numeric values”: `Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal', which reading D applies to their version=\"2.0\"/\"3.0\" stylesheets; booked spec-correct")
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
  ("sx-IfExpr" :fail ("sx-if-213") :skip 0
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 a wrong answer; Hand (internal record of 2026-12-11, decision of 2026-12-11): sx-if-213 keeps XPath 3.1's comparison of a double with a decimal as xs:double; spec:fn-40#comp.numeric “Comparing numeric values”: `Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal'; booked spec-correct")
  ("sx-IntersectExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-InstanceofExpr" :fail nil :skip 0
   :reason "clean")
  ("sx-MapExpr" :fail ("sx-MapExpr-007") :skip 0
   :reason "1 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 another error raised; Hand (internal record of 2026-12-11, decision of 2026-12-11): sx-MapExpr-007 expects XSLT 3.0's XTDE3365 for a duplicate map key; spec:xpath-40#id-map-constructors “Map Constructors”: `If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137]'; booked spec-correct")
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
  ("date" :fail nil :skip 9
   :reason "clean")
  ("maps" :fail ("maps-406" "maps-910") :skip 0
   :reason "2 failing when booked (2026-12-11, M5, play/m5-rdd: internal record of 2026-12-11 (decision of 2026-12-11)): 1 another error raised; 1 a wrong answer; 2 of them +INTEL-X6-VERSION-BOOKINGS+ (booked when this engine honoured the stylesheet's version (David 2026-10-14); still failing under reading D, the default since decision of 2026-12-11, its cause there not yet classified)")
  ("namespace" :fail nil :skip 0
   :reason "clean")
  ("node" :fail nil :skip 0
   :reason "clean")
  ("notation" :fail nil :skip 0
   :reason "clean")
  ("record" :fail ("record-003" "record-004" "record-005" "record-009"
                   "record-019" "record-020" "record-021" "record-023") :skip 0
   :reason "8 failing when re-booked (2026-11-09, M4 Max, play/m4-gh internal record of 2026-11-09 S2), stably — XPath 4.0 records, corpus vs draft (David 2026-10-17: follow the draft). record-003/-005 coerce a map with an extra key to a record, which the draft refuses (`A map containing an entry whose key is not the name of a declared field cannot be coerced to the record type'). record-004/-009/-021 write `*' and `field?' record syntax the grammar does not have (`Extensible map types are dropped'). record-019 expects item()+ as the default field type; the draft says `If the type declaration for a particular field is omitted, then item()* is assumed'. record-023 uses xsl:record-type, not implemented, and applies templates to plain maps, which XPath 4.0 #id-record-test leaves unmatched (`A record R matches a record type T if and only if the type annotation of R is a subtype of T'). record-020 (internal record of 2026-10-26 S3, 2026-10-26) expects XPST0003 for a field named twice, which XPath 4.0 §3.2.10.1 makes `The names of the fields in a record type must be distinct [err:XPST0021]'; it passed only while an as= reported every parse error as XPST0003 (+ITEM-TYPE-ERROR-CODE-BOOKINGS+). Until internal record of 2026-11-09 this reason said 11 and named record-010, -011, -012, -016 and -022, which pass, measured 2026-11-09.")
  ("string" :fail nil :skip 0
   :reason "clean")
  ("type" :fail nil :skip 6
   :reason "clean")
  ("type-alias" :fail ("type-alias-003" "type-alias-004" "type-alias-007"
                       "type-alias-012" "type-alias-014") :skip 1
   :reason "5 failing when booked (2026-11-10, M4 Max, play/m4-in integration i75: the seven queues merged onto fe2fe74b): 4 another error raised; 1 syntax refused; 3 of them +ITEM-TYPE-ERROR-CODE-BOOKINGS+ (corpus vs draft on the code: SXTA0001 is Saxon's, where an unresolved item-type reference is XPath 4.0's XPST0051 and a circular one XSLT 4.0's `[ERR XTSE4035] It is a static error for an item type named N to contain in its as attribute a reference to N'; a field named twice is spec:xpath-40#id-simple-record-types “Simple Record Types”'s `The names of the fields in a record type must be distinct [err:XPST0021]', not XPST0003, internal record of 2026-10-26 S3); 2 of them +RECORD-SYNTAX-BEHIND-DRAFT-BOOKINGS+ (corpus behind the draft: type(N) as an item type, and an optional field `d? as T', neither of which the tracked XPath 4.0 has (spec:xpath-40#id-simple-record-types “Simple Record Types”: `FieldDeclaration ::= FieldName (\"as\" SequenceType)?'), internal record of 2026-10-26 S3)")))
