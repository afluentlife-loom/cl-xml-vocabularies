;;;; GENERATED — rows are emitted; do not edit numbers upward by hand.
;;;; Comments BESIDE a row are preserved across regeneration (HARVEST-LEDGER-ANNOTATIONS) — write the reason for a raise here.
;;;; measured 2026-12-18 00:20 UTC, commit 80d7c4a86, files-read 424, files-total 482, threshold 20

(setf *cc-ledger-provenance*
      '(:MEASURED "2026-12-18 00:20 UTC" :COMMIT "80d7c4a86" :FILES-READ 424
        :FILES-TOTAL 482 :THRESHOLD 20))

(setf *cc-ceilings*
      '(        ;; scan left the closure for SCAN-DOCTYPE-DECLARATION and the
        ;; %DTD-* functions over a DTD-CURSOR — the prolog/body control split.
        ;; 238 -> 232 (2026-10-02, narrative/scaffold-wellformedness-2026-10):
        ;; the XML declaration's parse left for %SCAN-XML-DECLARATION, and
        ;; every new well-formedness rule is a call, not a branch.
        ("src/dom/scaffold.lisp SCAFFOLD-SCAN" . 221)
        ;; MOVED, not raised (2026-10-19, Cloud2 SV-X, issue #37): this is
        ;; VALIDATE-INSTANCE's booking of 160, carried by the old walk kept
        ;; VERBATIM as the oracle of streamed-validation step X. VALIDATE-
        ;; INSTANCE itself is now per-element frames over compiled content
        ;; automata, every function under the threshold. Delete this row
        ;; with the file once step X is gated
        ;; (docs/backlog/streamed-validation.xhtml §5).
        ("src/xsd/instance-validator-reference.lisp VALIDATE-INSTANCE-REFERENCE" . 160)
        ;; 102 -> 103 (internal record of 2026-12-07): the RDF 1.2 triple-term row, one call
        ;; arm; its branches are %TRIPLE-TERM-COMPARE's
        ("src/sparql/dispatch/equality.lisp %RDF-COMPARE" . 92)
        ;; 110 -> 96 (2026-10-01, narrative/clause-churn-2026-10): the
        ;; validation door — nine sites' type=/validation= reading and
        ;; XTSE1505 check moved into VALIDATION-ATTRIBUTES and its readers.
        ("src/xslt/compiler.lisp COMPILE-XSL-INSTRUCTION" . 90)
        ;; NEW 2026-10-18 (narrative/review-layer-anchoring-2026-10, with
        ;; the swift-dom landing 0e6a7ee1): the Swift editor's matcher, and
        ;; the reference SwiftMatch.swift is ported from — it decides, for
        ;; one splice against one old tree, which elements of the re-read
        ;; tree are the old ones, and so whether the edit stands at all.
        ;; One `cond' of mutually exclusive arms keyed on each node's span
        ;; against the splice: an empty node at an edge, wholly before,
        ;; wholly after, containing the edit, reaching in from before or
        ;; touching, reaching in from after or touching. Three of those
        ;; arms ARE the shape cases the port discovered (trivia hoisting's
        ;; empty nodes, and the two edge matches), so the complexity is
        ;; found cases rather than accretion.
        ;; Booked, not split, on SCAFFOLD-SCAN's grounds above: it is one
        ;; fold because every arm shares the frame state — `used', `delta',
        ;; `from'/`to' and both snapshots — and its LABELS (`take', and the
        ;; inner `same') count as its complexity. Unlike SPAN-SPLICE there
        ;; is NO smaller counterpart to cite: the Lisp code-dom matches
        ;; identity differently, so there is no 40-line original showing a
        ;; smaller cut exists. The shared state carries it alone.
        ;; GUARDED UNEVENLY, and the uneven half is the reason to split.
        ;; Its MATCHING arms are exercised hard: it runs on all 29 steps of
        ;; tools/swift-dom-oracle.lisp's script, and the NodeIDs it computes
        ;; are pinned element-for-element by the Swift
        ;; EditorDifferentialTests, so any change to them goes red in the
        ;; other repository. Its REFUSING arms are not exercised at all:
        ;; the script's six refusals are `anchor' x2, `damaged' x2,
        ;; `notAList' and `notAnAtom' — not one STRUCTURE-CHANGED, the only
        ;; reason this function raises. The narrative records the same gap
        ;; from the other side: disabling the nesting check outright left
        ;; the differential GREEN, because every re-parenting in the script
        ;; is also caught by "found again" or "nothing new outside the
        ;; inserted text".
        ;; To split once the shape cases stabilise — one function per
        ;; positional case is the obvious cut, and splitting is what would
        ;; let the refusing arms be tested directly instead of through a
        ;; script that never reaches them. Until then, splitting one side
        ;; alone weakens the differential the reference exists for.
        ;; Owner: the swift-dom arc. Its REACH is new, not its complexity:
        ;; the system was outside every gated system until the
        ;; swift-dom-anchor suite loaded it in the gate image — the same
        ;; hole that hid its cold-load failure.
        ;; LEFT THE BAND 2026-10-18, measured at the same commit rather than
        ;; assumed because a vanished row is how a ledger goes quietly wrong:
        ;; %PREDICATE-INVARIANCE (eval) cc 15, %FORMAT-DATETIME-PICTURE 11,
        ;; %INT-WORDS 13, %PARSE-SUB-PICTURE 10, round-half-to-even 20 —
        ;; all at or under the threshold of 20, all in files this image READ
        ;; (337 of 350), so they are out of the band and not out of reach.
        ;; Whose work brought them down is not recorded here because this
        ;; arc did not do it.
        ("src/swift-dom/editor.lisp %MATCH" . 82)
        ;; 80 -> 81 (2026-09-02, default-collation carrier — Arc 1 of
        ;; the collation census, narrative/collations-2026-09.md): one
        ;; new compile-time stamp head, :DEFAULT-COLLATION, beside
        ;; :DEFAULT-ELEMENT-NAMESPACE. A stamp is a CASE arm and nothing
        ;; else; the manifest (ir-manifest.lisp) declares it, so the +1
        ;; is the new door being enumerated, which is what this ceiling
        ;; exists to make deliberate.
        ;; 81 -> 83 on 2026-09-17 (narrative/call-head-2026-09): the :call
        ;; and :placeholder arms. The :call arm REPLACES the otherwise
        ;; fallthrough once the legacy count is zero — net one arm.
        ;; 83 -> 75 (2026-10-01, narrative/clause-churn-2026-10): the
        ;; arithmetic door — * div mod idiv arms written by
        ;; DEFINE-ARITHMETIC-ARM, like + - neg pos.
        ;; 75 -> 76 (2026-10-12, mac-y Y4b; measured 76): the :PIPELINE arm,
        ;; XPath 4.0's `->'. Y4 declared the head in the manifest and
        ;; evaluated it through *IR-EXTENSION-FORMS*, which kept this
        ;; number at 75 and made ir-manifest-conformance red (74 declared,
        ;; 72 dispatched). A core head is a CASE arm — one line, the body
        ;; is EVAL-PIPELINE — and the +1 is that door being enumerated, as
        ;; for :DEFAULT-COLLATION above. :KEYWORD-ARGUMENT, the other head
        ;; that was declared and not dispatched, joined the :PLACEHOLDER
        ;; arm (one refusal door, REFUSE-ARGUMENT-FORM-OUTSIDE-CALL) and
        ;; costs nothing here.
        ;; 76 -> 77 (2026-10-12, mac-z Z2; measured 77): the :QNAME-LITERAL
        ;; arm, XPath 4.0's `#name'. A new core head is a CASE arm — one
        ;; line, the body is EVAL-QNAME-LITERAL — the same reason as
        ;; :PIPELINE above. Z1's three node comparison heads joined the
        ;; existing node-comparison arm's key list and cost nothing here.
        ("src/eval/eval.lisp EVAL-XPATH-IR" . 72)
        ;; 69 -> 71 (2026-08-29, XPath 3.1 appendix sweep): xs:dateTimeStamp
        ;; gained a constructor. It had NONE, so it fell through to the
        ;; numeric default and answered NaN for a valid timestamp — the
        ;; same shape as the xs:IDREF bug this function already records.
        ;; The arm is shared with xs:dateTime rather than added beside it
        ;; (XSD makes dateTimeStamp a dateTime plus a required-timezone
        ;; facet, so a derivation is the faithful shape), which is why
        ;; this is +2 and not more. A new TYPE CONSTRUCTOR is the growth
        ;; this ceiling exists to make deliberate, not to forbid.
        ("src/eval/eval.lisp APPLY-XS-CONSTRUCTOR" . 69)
        ("src/sparql/dispatch/rdf-compare-table.lisp RDF-DECLARED-VERDICT" . 53)
        ;; 47 -> 48 on 2026-09-13 (narrative/cl-no-string-value-2026-09):
        ;; ONE new arm, the least a new rule can cost. A function item
        ;; never matches an AtomicOrUnionType (XPath 3.1 §2.5.5.2) and
        ;; the test must ANSWER false rather than raise — the arm below
        ;; the atomic-type branch reads the item's type through ATOMIZE,
        ;; which now refuses a map with FOTY0013, and that refusal was
        ;; escaping from a predicate. A first cut inlined the three
        ;; shapes here and scored 52; extracting FN::FUNCTION-ITEM-P
        ;; (used at three doors that answer it three different ways)
        ;; brought it back to 48. Guarded by gap143's nine `instance of`
        ;; [C] rows.
        ("src/eval/eval.lisp CHECK-ITEM-TYPE" . 48)
        ;; 44 -> 45 on 2026-08-28: a genuinely NEW IR op, not a
        ;; refactor. :EXTENSION-INSTRUCTION-UNAVAILABLE raises
        ;; err:XTDE1450 for an extension instruction with no
        ;; xsl:fallback (XSLT 3.0 §23.1, appendix F entry 4) — a
        ;; DYNAMIC error, so it needs a dispatch arm here rather than
        ;; a compile-time refusal. A new instruction costs one arm;
        ;; the ratchet's job is to make that cost visible, not to
        ;; forbid new instructions. The compiler-side branch this
        ;; feature also needed was kept OUT of the ratcheted
        ;; COMPILE-XSL-INSTRUCTION by putting it in
        ;; COMPILE-BODY-ELEMENT, where it belongs anyway.
        ;; 45 -> 46 (2026-09-27, narrative/xsl-merge-2026-09): the :merge
        ;; arm — xsl:merge was the last XSLT 3.0 instruction with no IR
        ;; op. The compiler's matching arm was paid for by factoring
        ;; %APPLY-TEMPLATES-MODE out of COMPILE-XSL-INSTRUCTION.
        ("src/xslt/instructions.lisp %EXECUTE-INSTRUCTION" . 46)
        ;; 49 -> 45 (2026-11-19, internal record of 2026-11-19): the name arms ask NAMED-NODE-P.
        ("src/dom/navigator.lisp NODE-TEST-MATCHES-P" . 45)
        ;; 48 -> 60 (2026-08-31, typing-rung item 24 buckets 3/4/6).
        ;; The whole +12 is GATES, not new behaviour: bucket 3 makes the
        ;; untypedAtomic->number leniency conditional on GENERAL (§3.7.1
        ;; step 2 casts to xs:string, full stop), bucket 4 gates
        ;; boolean<->numeric promotion on *XPATH-1.0-COMPAT* while leaving
        ;; (:boolean :boolean) — a real B.2 row — unconditional, and
        ;; bucket 6 adds the SECOND special-eq/special-order gate that
        ;; XPATH-EQUAL-P's (T T) fallback alone could not do without
        ;; leaking LE/GE through (OR EQ-P LESS-P).
        ;;
        ;; RAISED, AND THE HOPE IT DISAPPOINTED IS THE POINT. Phase 1
        ;; predicted this function would COLLAPSE toward B.2's requisite
        ;; 36 once the table was answerable by name; it grew instead.
        ;; Each bucket turned one unconditional promotion into a
        ;; conditional one, and a condition is a branch. The table says
        ;; WHICH pairs are defined; it does not say by what route an
        ;; operand pair arrives, and the routes are what this function
        ;; is made of. Collapsing it needs the ROUTES declared, not the
        ;; rows — a separate piece of work, not a tidy-up of this one.
        ;; 57 -> 58 (2026-09-02, default-collation carrier): the string
        ;; arm under a non-codepoint default collation is ONE
        ;; multiple-value-bind + WHEN here; the six-way operator ECASE it
        ;; needs lives in %COMPARE-UNDER-DEFAULT-COLLATION. The first cut
        ;; inlined it and measured 66, and the ratchet is what sent it
        ;; out — the strictness pass IS a factoring pass.
        ;; NEW 2026-10-17 (narrative swift-syntax-dom-2026-10; entered with the
        ;; swift-dom landing 0e6a7ee1): the Swift-source port of
        ;; src/code-dom/splice.lisp SPAN-SPLICE (40 lines, under the band) grew
        ;; three shape cases the Lisp original never needed: trivia hoisting,
        ;; empty-node positioning, and edge matches. Booked on David's word
        ;; (2026-10-17) after the landing session's lease went stale with main
        ;; gate-red; the 40-line original shows a smaller decomposition exists —
        ;; one helper per shape case is the obvious cut. Owner: the swift-dom arc.
        ("src/swift-dom/spans.lisp SPAN-SPLICE" . 44)
        ;; 43 -> 44 (internal record of 2026-12-07): SPARQL 1.2's seven delimiters, one call arm
        ;; over the +SPARQL-12-DELIMITERS+ table
        ("src/sparql/parser/main.lisp SL-NEXT-TOKEN" . 44)
        ;; 48 -> 44 (2026-09-10): the rank integer and its three
        ;; branches became the kernel's B.2 fold (the B.2 arc).
        ("src/fn/sequences.lisp XPATH-MIN-MAX-IMPL" . 43)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/connection.lisp SPACE-FRAMES" . 42)
        ("src/dom/piece-xml.lisp %EMIT-RECORD" . 42)
        ("src/eval/eval.lisp XPATH-VALUE-COMPARE" . 40)
        ("src/xslt/compiler.lisp PROCESS-USE-PACKAGE" . 39)
        ("src/xslt/compiler.lisp PROCESS-TOP-LEVEL-DECL" . 35)
        ("src/xnum/xnum.lisp XNUM-POW" . 35)
        ;; NEW 2026-09-17 (narrative/ir-operand-shapes-2026-09): the IR
        ;; shape validator's one walk — context dispatch, four checks
        ;; per node, strict/optional/rest positions, opaque forms and
        ;; two call spellings in one labels body. Booked at its
        ;; measured cc; splitting NODE out is the reduction when the
        ;; `(:call …)` head retires the two-spelling branch.
        ;; 28 -> 33 on 2026-09-17 (narrative/call-head-2026-09): the
        ;; (:rest-ir-from N) strict spec, the legacy-call count and its
        ;; proper-list test. Comes down with the legacy arm.
        ;; 33 -> 35 the same day: the legacy branch's proper-list test.
        ("src/eval/ir-shape.lisp VALIDATE-IR-TREE" . 35)
        ;; 37 -> 38 (2026-09-01, xsl:evaluate slice 4). This function IS a
        ;; dispatch table: its CC is its clause count, and a clause count is a
        ;; property of the REC's instruction set rather than of this code's
        ;; shape, so every instruction kind that must contribute ITEMS rather
        ;; than a temporary tree costs exactly one. The :evaluate clause was
        ;; 41 before COLLECT-EVALUATE-ITEMS took its branching out; +1 is the
        ;; irreducible remainder. Seven more tags still fall through to the `t'
        ;; RTF fallback and merge their atomics (task chipped 2026-09-01), so
        ;; this ceiling should be expected to climb to ~45 as they are drained
        ;; — at which point the case itself wants splitting by KIND
        ;; (value-contributing / body-running / node-constructing), which is
        ;; the shape §11.4 already describes.
        ;;
        ;; 38 -> 39 (2026-09-01, slice 5): the :copy-of clause, §11.9.2.
        ;; One point, not two — REVAPPEND rather than a DOLIST of PUSH,
        ;; which is exactly equivalent where ACC is built reversed.
        ;;
        ;; 39 -> 38 (2026-09-01, slice 6), and the DIRECTION is the
        ;; point. The prediction above — "expect ~45 as the remaining
        ;; tags are drained" — was WRONG, and wrong in the informative
        ;; way: it assumed each tag would cost a case arm. The last six
        ;; were drained by making the `t' fallback run the instruction
        ;; into a NAV:SEQUENCE-SINK, which needs no arm at all, so six
        ;; tags came off the ledger and the number went DOWN. A ceiling
        ;; climbing one-per-instruction was the measurable signature of
        ;; the wrong shape; that it fell is the evidence the sink is the
        ;; right one. The remark about splitting the case by KIND is
        ;; retired with it — there is nothing left to split.
        ("src/xslt/compiler.lisp COMPONENT-NAME-MATCH-TIER" . 34)
        ;; 39 -> 33 (2026-11-19, internal record of 2026-11-19): one symbol arm, no URI memo.
        ("src/xpath-stream/xpath-stream.lisp RUN-STREAM-QUERY" . 33)
        ("src/xnum/xnum.lisp PARSE-NUMERIC-STRING" . 33)
        ;; 33 -> 35 (internal record of 2026-12-07): RDF 1.2 Turtle / TriG's delimiters, one call
        ;; arm over +TURTLE-12-DELIMITERS+, and TriG's GRAPH keyword
        ("src/rdf/turtle.lisp TL-NEXT-TOKEN" . 33)
        ("src/rdf/rdfxml.lisp PARSE-PROPERTY-ELEMENT" . 33)
        ;; 30 -> 37 (2026-08-30, typed sequence constructors). This
        ;; function absorbed the whole of EXECUTE-BODY-AS-SEQUENCE, its
        ;; near-copy, which is GONE from this ledger below for the same
        ;; reason: XSLT 3.0 §9.3 has ONE rule for what a sequence
        ;; constructor under as= denotes, and the engine had it written
        ;; twice with two different instruction tables — the smaller one
        ;; space-joined every atomic produced under the eighteen tags it
        ;; did not list. Converging them is why the branch count went up
        ;; and why 5 XSLT30TS cases went green (sort 15->14, function
        ;; 26->23, as 61->60).
        ;;
        ;; RAISED DELIBERATELY AND ON NOTICE, not accepted: the `case`
        ;; this counts should not exist at all. Merging belongs to the
        ;; SINK (APPEND-TEXT / APPEND-ATOMIC-TEXT), and a sink that keeps
        ;; items distinct removes the per-instruction dispatch entirely
        ;; rather than making it cheaper — the same fix the 13 still-
        ;; divergent cells need. See narrative
        ;; xslt-typed-variable-sequence-2026-08. Bring this back DOWN
        ;; when that lands; do not let it drift up again first.
        ("src/xslt/instructions.lisp COLLECT-CONSTRUCTOR-ITEMS" . 32)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/client.lisp CLIENT-TLS-RECEIVE" . 32)
        ("src/code-dom/serializer.lisp FIND-TOP-LEVEL-FORM-BOUNDS" . 31)
        ("src/xslt/validate.lisp CONTENT-MODEL-VIOLATION" . 29)
        ("src/sparql/eval/eval.lisp ATOMIZE-FOR-XPATH" . 28)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/layout.lisp DECODE-LAYOUT" . 28)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/connection.lisp RECEIVE-PACKET-FRAMES" . 28)
        ("src/fn/json.lisp JSON-READ-STRING" . 28)
        ("src/eval/eval.lisp POSITION-RANGE" . 28)
        ;; 48 -> 46 (2026-10-10, afl-ps PS2): the predicate hoisting and
        ;; its one-document question left for HOIST-STEP-PREDICATES.
        ;; 46 -> 45 (2026-10-19, i77): tightened as measured.
        ;; 45 -> 38 (2026-11-19, internal record of 2026-11-19): the matcher is NAMED-NODE-P.
        ;; 38 -> 34 (2026-12-07, internal record of 2026-12-07): the step test's resolution is
        ;; %RESOLVED-STEP-TEST, shared with the column count.
        ("src/eval/eval.lisp APPLY-STEP" . 28)
        ("src/xsd/lexical-classifier.lisp CLASSIFY-LEXICAL" . 27)
        ("src/types/registry.lisp XPATH-TYPE-OF" . 27)
        ("src/typed-math/arithmetic.lisp BINARY/" . 27)
        ("src/transforms/errata.lisp ERRATA-SUMMARY" . 27)
        ("src/sparql/eval/eval.lisp COMPUTE-AGGREGATE" . 27)
        ;; NEW 2026-11-01 (internal record of 2026-11-01 S2, 5a69b9e6): the one door an error
        ;; message names a value through — a flat dispatch over the XDM
        ;; item kinds (seven node kinds, map, array, function item, string,
        ;; integer, other atomic) and the sequence shapes, the same shape
        ;; as TO-XPATH-STRING above. Pinned cell by cell, every one of the
        ;; 13 sites, by test-xquery-reader-plan-0076-s3-message-lexical-forms.
        ("src/fn/string.lisp MESSAGE-VALUE" . 27)
        ("src/eval/eval.lisp PRE-CONVERT-FOR-CAST" . 27)
        ;; NEW 2026-09-09 (narrative/streamed-execution-2026-09): the
        ;; streamed path walk — XSLT 3.0 §19's steps run as fronts over
        ;; the open-element frames, with FOUR deliveries (transmission,
        ;; inspection, absorption, copy), captures for the two deferred
        ;; ones (an absorbed or copied ancestor around a nested match),
        ;; positional predicates by count, a trailing expression step,
        ;; and a filter over the whole result. It is one fold because
        ;; every arm shares the frame state; its LABELS count as its
        ;; complexity. Guarded by test/streamed-execution-tests.lisp (13
        ;; stylesheets byte-identical to the tree, zero degrades) and
        ;; the `si-`/`su-`/`sx-` differential (0 lost of 26 si- sets).
        ;; To split once the doors stabilise — a front-set struct and
        ;; one function per delivery is the obvious cut.
        ;; STREAM-WALK left the band 2026-09-09 (streamed-fan-out): it is
        ;; the one-walker case of STREAM-WALK*, whose visit is %SW-ENTER.
        ;; NEW 2026-09-09: a positional predicate read by COUNT — the
        ;; numeric literal, `position() OP n' both ways round, `position()
        ;; = a to b', and/or over those — one arm per shape, :unknown for
        ;; the rest. A table would be the same arms as data.
        ;; 32 -> 26 (2026-11-23, internal record of 2026-11-22): the range arm's shape — integer
        ;; bounds under `=' only — left for %STREAM-COUNTED-RANGE (CC 14).
        ("src/xslt/streamed.lisp %STREAM-POSITION-PREDICATE-VALUE" . 26)
        ("src/reader/targets-numeric.lisp FAST-PARSE-XNUM" . 26)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/layout.lisp ENCODE-LAYOUT" . 26)
        ;; 25 -> 26 on 2026-09-13 (narrative/cl-no-string-value-2026-09):
        ;; ONE new arm. The `(t (format nil "~A" x))' floor rendered a
        ;; map or function item with the CL PRINTER straight into the
        ;; XDM; it now raises FOTY0013, the code the argument door owes
        ;; (every caller but FN:|STRING| declares xs:anyAtomicType
        ;; parameters, which atomize). Inlining the three shapes scored
        ;; 30; FN::FUNCTION-ITEM-P brought it to 26.
        ("src/fn/string.lisp TO-XPATH-STRING" . 26)
        ("src/xslt/xslt.lisp TRANSFORM" . 25)
        ("src/xslt/compiler.lisp RESOLVE-EXPOSED-VISIBILITY" . 25)
        ("src/xsd/lexical-classifier.lisp LEXICAL-TYPE-REFERENCE" . 25)
        ("src/xpath-stream/xpath-stream.lisp COMPILE-STREAM-QUERY" . 25)
        ("src/sparql/parser/main.lisp SPARQL-TOKEN->XPATH" . 25)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/connection.lisp OUTGOING-DATAGRAMS" . 25)
        ;; %COPY-SELECTED-ITEM left the band 2026-09-09 (streamed-execution):
        ;; its blit predicate is %COPY-BLIT-P now.
        ;; GATHER-NAMESPACES left the band 2026-11-09 (internal record of 2026-11-09 rewrote
        ;; it; removed at integration i74, the exact ratchet's STALE).
        ;; XNUM-TO-STRING left the band 2026-12-02 (internal record of 2026-12-02 R3: its float
        ;; arm's FORMAT layout is %FLOAT-DECIMAL-STRING's; the ratchet's STALE).
        ;; 25 -> 26 on 2026-09-17 (call-head): the one arm that peels the
        ;; XPath parser's (:call …) head at SPARQL's entry; goes when
        ;; SPARQL's own passes move to :call.
        ;; 26 -> 24 (2026-11-27, internal record of 2026-11-27): the cast arm and the IRI call's
        ;; left for REWRITE-SPARQL-IRI-NAMED-CALL
        ("src/sparql/parser/main.lisp REWRITE-XPATH-IR-FOR-SPARQL/STRUCTURAL" . 24)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/pki.lisp VERIFY-CHAIN" . 24)
        ;; SCAFFOLD-INTERN-NAMES left the band 2026-10-10 (afl-pf PF3): its
        ;; per-occurrence lookups are %INTERN-NAME-SLICE and %NAME-PAIR-SYMBOL-ID.
        ("src/code-dom/edit.lisp BALANCED-PARENS-P" . 24)
        ;; NEW 2026-11-01 (internal record of 2026-10-31, David's reading B): the one door
        ;; deciding which elements forwards-compatible processing ignores —
        ;; XSLT 3.0 §3.10 / 4.0 §3.9's two disjuncts (a top-level element the
        ;; version does not allow; an unknown instruction outside its
        ;; xsl:fallback), each arm a cited case, pinned cell by cell by
        ;; test-xquery-reader-plan-0074-s3-use-when-reading-b.
        ("src/xslt/static-exclusion.lisp %FORWARDS-COMPATIBLE-IGNORED-P" . 23)
        ;; ACCEPTED at 25 on 2026-08-30, entering the band with the
        ;; XQuery reader arc (5b928dd). This one is not refactorable in
        ;; any way that helps, and the measurement says so: CC 25 with
        ;; and/or counted, 22 without — the complexity IS the dispatch,
        ;; not a pile of boolean guards. It is a PEG interpreter's term
        ;; switch, twelve arms over a CLOSED set fixed by the REC's own
        ;; metasyntax (A.1.1's six operators plus the terminal and
        ;; nonterminal forms), each arm one to six lines and mutually
        ;; recursive with the whole. Splitting it would mint twelve
        ;; names for things that have no meaning apart from this switch
        ;; — `:star matching' is not a concept — and scatter a hot
        ;; recursive loop for a number.
        ;;
        ;; Contrast its sibling in the same arc: MATCH-XML-PRODUCTION
        ;; was CC 31 but only 19 without and/or, because it was the SAME
        ;; bounds-check idiom written six times over six independent
        ;; productions. That one split into six functions that each mean
        ;; something, and left the band. The and/or gap is what tells
        ;; the two cases apart, and it is worth reading before deciding
        ;; which of `split it, test it, or accept it' applies.
        ;;
        ;; A GRAMMAR TERM KIND costs one arm; the ratchet's job is to
        ;; make that cost visible, not to forbid the notation the REC
        ;; actually uses.
        ("src/xquery/peg.lisp MATCH-TERM" . 23)
        ;; 22 -> 23 (internal record of 2026-12-07): a triple term or a reified triple as a term,
        ;; one arm dispatching to their readers
        ("src/sparql/parser/main.lisp SP-PARSE-TERM" . 23)
        ;; 22 -> 23 (internal record of 2026-12-07): GRAPH ?g in a template, its solution's graph
        ;; name or no target when it binds none
        ("src/sparql/eval/update.lisp OP-MODIFY" . 23)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work). The
        ;; test's evaluator of RFC 9002 Appendix A's pseudocode expressions.
        ("src/net/quic/test/recovery.lisp EVALUATE-EXPRESSION" . 23)
        ("src/eval/eval.lisp CAST-SOURCE-KIND" . 23)
        ("src/dom/piece.lisp PB-BLIT" . 23)
        ("src/dom/canonical.lisp XML-START-ELEMENT (c14n-handler t t t t t)" . 23)
        ;; ATTRIBUTE-VALUE-VALID-P left the band entirely on 2026-09-08
        ;; (was 22): adding xsl:function/@streamability to it pushed it to
        ;; 25, and the repair was to make the dispatch table a dispatch
        ;; table again — %EQNAME-IN-NAMESPACE-LEXICAL-P and
        ;; %STREAMABILITY-LEXICAL-P are now named predicates beside the
        ;; other %…-LEXICAL-P, so the clause for each type is one call.
        ;; Removed on the ratchet's own instruction, not to make room.
        ("src/xsd/facet-compiler.lisp FACET-ORDER" . 22)
        ;; NEW 2026-11-01 (internal record of 2026-10-31 S4, 094d99b9): KEY@REV → the held
        ;; revision's converted file for the linkbase, by a TEXT SCAN of
        ;; specs/drafts/register.xml (spec-cohesion is :depends-on (), so
        ;; it cannot parse); the branches are the scan's guards (a revision
        ;; by date or by 8+ hex of its sha256, the key, the converted
        ;; file). Its answer is cross-checked by citation-targets against
        ;; spec-drafts' parsed FIND-REVISION.
        ("src/spec-cohesion/ontology.lisp REVISION-DOCUMENT" . 22)
        ("src/rdf/turtle.lisp REMOVE-DOT-SEGMENTS" . 22)
        ("src/rdf/turtle.lisp TL-READ-PNAME" . 22)
        ("src/rdf/turtle.lisp TL-READ-STRING-WITH-DELIMITER" . 22)
        ("src/rdf/rdfxml.lisp EMIT-LITERAL-ELEMENT-INTO" . 22)
        ("src/rdf/ntriples.lisp PARSE-IRI" . 22)
        ;; NEW 2026-12-18: imported from selvedge, internal record of 2026-12-17 (David, #59: accepted
        ;; as imported; splitting it is the engine network plan's work).
        ("src/net/quic/src/pki.lisp READ-CERTIFICATE-EXTENSIONS" . 22)
        ("src/eval/eval.lisp DESCRIBE-XDM-VALUE" . 22)
        ;; NEW entry (2026-08-30): entered the band at 24 in the same
        ;; change, and for the same reason — the as= result path now
        ;; collects items instead of flattening through an RTF, and the
        ;; no-as= disjunct that §5.7 requires ("in the absence of an as
        ;; attribute, the result of a FUNCTION is the immediate result of
        ;; the sequence constructor; but the value of a VARIABLE ... is a
        ;; document node") is a third arm rather than a simplification.
        ;; Gating on as= alone was tried and cost sort-013/014/017/019.
        ;; Renamed %APPLY-USER-XSL-FUNCTION-BODY 2026-10-05, when
        ;; APPLY-USER-XSL-FUNCTION became its memoizing wrapper (§10.3.2).
        ;; 24 -> 21 the same day: every body without a document-node()
        ;; return type now collects items, the sequence-friendly disjunct
        ;; gone — the sort cases above no longer needed the RTF (measured
        ;; over 18 sets, sort among them).
        ;; %APPLY-USER-XSL-FUNCTION-BODY left the band 2026-12-03 (internal record of 2026-12-03
        ;; H5: its result conversion is COERCE-FUNCTION-RESULT-FOR-AS, which
        ;; the streamed walk's conversion calls too; the ratchet's STALE).
        ;; MOVED, not raised (internal record of 2026-12-15): the body renamed
        ;; %SP-PARSE-GROUP-PATTERN-1 when SP-PARSE-GROUP-PATTERN became the
        ;; wrapper that counts the group nesting against the parse doors'
        ;; depth limit.
        ("src/sparql/parser/main.lisp %SP-PARSE-GROUP-PATTERN-1" . 21)
        ("src/sparql/parser/main.lisp REWRITE-PROJECTION-EXPR-AGGREGATES" . 21)
        ("src/sparql/eval/eval.lisp NUMERIC-COERCE-ONE" . 21)
        ("src/rdf/ntriples.lisp PARSE-LITERAL" . 21)
        ("src/fn/format-number.lisp VALIDATE-SUB-PICTURE" . 21)
        ("src/fn/fn40.lisp %ITEM-TYPE-STRING" . 21)
        ;; Entered the band 2026-10-09 (U1, booked at integration
        ;; 2026-10-10): one arm for an ARRAY operand, atomized to its
        ;; members (XPath 3.1 §2.4.2; QT3 ArrayTest-028). The arms are
        ;; the operand-preparation cases the docstring lists, one each.
        ("src/eval/eval.lisp %ATOMIZE-FOR-ARITHMETIC-1" . 21)
        ("src/dom/octet-sink.lisp %SINK-COPY (octet-sink t)" . 21)
        ;; DEFLEXER left the band 2026-09-15 (regex C8): the fused
        ;; cl-ppcre scanner and its register bookkeeping became one
        ;; heddle tagged machine; the entry is gone as the ratchet asked.
        ;; XPATH-VALUES-EQUAL left the band 2026-09-10: its four numeric
        ;; arms became one CK:PROMOTE-OPERANDS call (the B.2 arc).
        ("src/datetime/types.lisp %WRITE-CANONICAL-DURATION" . 21)))

;;;; ORPHANED ANNOTATIONS — the rows these described are no longer over threshold.
;;;; Kept because deleting a reason is not the generator's call; delete by hand when it is settled.
;;;; src/xslt/instructions.lisp SUBTREE-COPIES-VERBATIM-P
        ;; EVALUATE-RESULT-ITEMS (25 → 26 → 25 through the evaluate arcs)
        ;; left the band when the xsl:evaluate rewrite of 2026-09-07
        ;; (4b1d5ae) split its context into %EVALUATE-TARGET and
        ;; friends; the entry is gone as the ratchet asked.
;;;; src/xslt/streamed.lisp STREAM-KERNEL-UNSUPPORTED
        ;; NEW 2026-09-09: the shapes the walk evaluates, refused by NAME
        ;; before anything is read (a refusal after a read would leave the
        ;; stream half-consumed). One arm per shape the corpus surfaced;
        ;; each reason string is a degrade counter key.
;;;; src/xslt/streamed.lisp %STREAM-NORMALIZE-FOCUS-CALLS
        ;; NEW 2026-09-17 (call-head): reads calls through the accessors
        ;; and BUILDS them; the fallthrough normalises elements, never
        ;; tails. Splits when the legacy spelling retires.
        ;; 24 -> 26 the same day: the element loop in the fallthrough
        ;; (never a tail as a node).
