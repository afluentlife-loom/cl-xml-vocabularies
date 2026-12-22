;;;; test/cause-classes.lisp — a CLASS and a CAUSE for everything the gate
;;;; does not count as a pass (afl-tog T2, 2026-10-22,
;;;; docs/backlog/test-outcome-graph.xhtml).
;;;;
;;;; WHY. A gate's failures, skips and exclusions were told apart only by
;;;; the wording of their reasons, so no query could say how many of them
;;;; are ENGINE GAPS. David, 2026-10-22: "measure a lower limit on engine
;;;; gaps". Every entry the gate knows — a booked failure, a ceiling's
;;;; case, a skip's reason, an exclusion — now resolves to one of five
;;;; classes and a cause identity, so cases sharing one missing function
;;;; share one cause and the lower limit counts the cause once.
;;;;
;;;; THE PATTERN is the streaming census's (test/streaming-census.lisp): a
;;;; reason the tables do not class is RED, not silently counted. Here the
;;;; red comes from CAUSE-CLASS-FINDINGS, run by the gate suite
;;;; `cause-classes'.
;;;;
;;;; WHERE A CLASS COMES FROM, first match wins (CASE-CAUSE):
;;;;   1. +BOOKED-CASE-CAUSES+ — a case classed BY HAND from its own written
;;;;      reason (a gate-40 row's `Hand (…)' or re-booked text, a QT3 or
;;;;      XSLT 3.0 booking's reason);
;;;;   2. +NAMED-BOOKING-CAUSES+ — every row of a named +…-BOOKINGS+ table
;;;;      takes its table's class (rows are 4.0 corpus cases);
;;;;   3. a gate-40 row's GENERATED reason — a whole unbuilt specification
;;;;      family (+FAMILY-REASON-CAUSES+), or `N failing when booked', which
;;;;      names symptoms, not a decision: GAP, one cause per set;
;;;;   4. a skip's or refusal's reason (+SKIP-REASON-CAUSES+), a QT
;;;;      :dependency-satisfied skip of a case +ANOTHER-PROCESSORS-CASES+
;;;;      names first (internal record of 2026-11-23);
;;;;   5. any other failure — unbooked, so met only outside a green gate (the
;;;;      complement pass): GAP, one cause per set.
;;;; A class is never inferred from wording at run time: the wording was
;;;; read once, here, and the table is the decision.
;;;;
;;;; GENUINELY AMBIGUOUS entries are classed :GAP and listed in
;;;; +AMBIGUOUS-FOR-DAVID+ — a lower limit must not shrink because a reason
;;;; was unclear.

(in-package #:cl-xml-vocabularies/test)

(defparameter +cause-classes+
  '((:gap
     "the engine (or its harness or front ends) lacks, or gets wrong, what the case tests; the fix belongs here")
    (:corpus
     "the case is defective, or behind or ahead of the specification text this engine tracks; its expected answer is not the tracked spec's")
    (:decided-scope
     "out of scope by a decision: another language or version, another processor's configuration, a case kept out, a feature not claimed")
    (:environment
     "the outcome depends on the host, not the engine: the network, the Unicode tables' version, the clock's resolution")
    (:spec-correct
     "the engine gives the spec's answer, arbitrated by a spec sentence the case contradicts, or by an implementation-defined choice the case assumes otherwise")
    (:in-dispute
     "text and corpus in dispute: the case PASSES because the engine follows the corpus where the tracked text says otherwise, by a decision resting on public evidence that the corpus is the agreed intent; its table quotes both texts and links the evidence"))
  "The six classes, each (KEYWORD DEFINITION). Closed: CAUSE-CLASS-FINDINGS
   refuses a table row naming any other. :IN-DISPUTE alone classes passes,
   not failures: its tables' cases must be booked failing nowhere, and no
   failure is classed by one (CAUSE-TABLES).")

(defparameter +named-booking-causes+
  '(("+INTEL-X6-VERSION-BOOKINGS+" :decided-scope "processor-version-decision")
    ("+CORPUS-AHEAD-OF-TRACKED-FO40-BOOKINGS+" :corpus "corpus-ahead-of-tracked-fo40")
    ("+DRAFT-RETIRED-FUNCTION-BOOKINGS+" :corpus "draft-retired-function")
    ("+CONSTRUCTOR-ANNOTATION-BOOKINGS+" :corpus "record-constructor-annotation")
    ;; internal record of 2026-11-04 S3 (2026-11-04)
    ("+CORPUS-BEHIND-20261028-BOOKINGS+" :corpus "corpus-behind-fo40-20261028")
    ;; internal record of 2026-11-05 S3 (2026-11-05): a function item carries its declared types,
    ;; and these assert node() where F&O 4.0 declares xnode()
    ("+XNODE-SIGNATURE-BEHIND-DRAFT-BOOKINGS+" :corpus "xnode-signature-behind-draft")
    ;; internal record of 2026-11-05 S4 (2026-11-05): a substantively disjoint function is
    ;; refused at coercion, and these expect a promoted or cast pair to pass
    ("+FUNCTION-COERCION-DISJOINT-BOOKINGS+" :corpus "function-coercion-disjoint")
    ("+STRIP-SPACE-ENUM-BOOKINGS+" :spec-correct "strip-space-enum")
    ("+FO-EXAMPLES-CORPUS-BEHIND-DRAFT-BOOKINGS+" :corpus "fo40-examples-behind-draft")
    ("+ASSERT-XML-WHITESPACE-BOOKINGS+" :corpus "assert-xml-whitespace")
    ("+ITEM-TYPE-DECL-CORPUS-VS-DRAFT-BOOKINGS+" :spec-correct "item-type-decl-instance-test")
    ("+ITEM-TYPE-SCHEMA-CLASH-BOOKINGS+" :gap "item-type-schema-clash-xqst0146")
    ("+KEYWORDS-FUNCTION-NOT-BUILT-BOOKINGS+" :gap "fn-location-invisible-xml-not-built")
    ;; internal record of 2026-11-06 S4 (2026-11-06): +RECORD-ANNOTATION-BOOKINGS+'s ten cases
    ;; pass under the draft of 28 October 2026; its last, mode-4002, was
    ;; +SHALLOW-COPY-ALL-ATOMIC-VALUE-BOOKINGS+'s gap until internal record of 2026-11-06 S3 (the
    ;; same day): it passes, and the table went
    ("+XPATH-LITERAL-CHARACTER-REFERENCE-BOOKINGS+" :spec-correct "xpath-literal-no-character-reference")
    ("+HTML-PARSER-TEMPLATE-MODE-BOOKINGS+" :gap "html-template-insertion-mode")
    ("+HTML-CORPUS-COMMENT-DASHES-BOOKINGS+" :corpus "html-comment-dashes")
    ("+DOC-XSD-VALIDATION-ERROR-CODE-BOOKINGS+" :spec-correct "doc-xsd-validation-fodc0014")
    ;; the XQuery Update Facility's QT4 upd/ residue (the x86-64 Linux machine day12 item 01)
    ("+XQUF-10-CATEGORY-RULE-BOOKINGS+" :spec-correct "xquf30-category-rules")
    ("+XQUF-SCHEMA-TYPED-BOOKINGS+" :gap "xquery-strip-keeps-id-properties")
    ("+XQUF-FILE-WRITE-TRUST-BOOKINGS+" :decided-scope "file-write-trust-not-granted")
    ("+XQUF-ANYURI-LEXICAL-BOOKINGS+" :spec-correct "anyuri-lexical-unconstrained")
    ("+SELECT-WITH-CONTENT-CODE-BOOKINGS+" :spec-correct "select-with-content-xtse3185")
    ("+MODE-RESULT-TYPE-CODE-BOOKINGS+" :spec-correct "mode-result-type-xtte0505")
    ("+MODE-RESULT-TYPE-ATOMIZED-BOOKINGS+" :spec-correct "mode-result-type-atomized")
    ;; internal record of 2026-12-15 (2026-12-15): passing cases, the union pattern's greatest
    ;; priority followed over the tracked text's least (David's decision)
    ("+UNION-PRIORITY-IN-DISPUTE-BOOKINGS+" :in-dispute "union-priority-maximum")
    ("+ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+" :corpus "array-members-value-map")
    ("+KEY-ATOMIC-EQUAL-BOOKINGS+" :spec-correct "key-atomic-equal")
    ("+BUILT-IN-RECORD-CONSTRUCTOR-BOOKINGS+" :corpus "built-in-record-constructor")
    ;; internal record of 2026-10-26 S2 (2026-10-26): an environment naming a schema file the
    ;; corpus does not ship; reclassified from the set's generated gap
    ("+XSLT40-MISSING-SCHEMA-FILE-BOOKINGS+" :corpus "corpus-missing-schema-file")
    ("+QT4-MATERIALIZATION-LIMIT-BOOKINGS+" :spec-correct "materialization-limit-xpdy0130")
    ("+BUILTIN-RECORD-NO-CONSTRUCTOR-BOOKINGS+" :spec-correct "builtin-record-no-constructor")
    ("+QNAME-LITERAL-WHITESPACE-BOOKINGS+" :spec-correct "qname-literal-no-whitespace")
    ;; internal record of 2026-12-05 S3 (2026-12-05): a validated element's string value its
    ;; schema normalized value (decision of 2026-12-04)
    ("+PSVI-ELEMENT-STRING-VALUE-BOOKINGS+" :spec-correct "psvi-element-string-value")
    ("+JTREE-ANY-INPUT-BOOKINGS+" :corpus "jtree-any-input-behind-draft")
    ;; internal record of 2026-10-28 S4 (2026-10-28): reclassified from the sets' generated gap
    ("+DOUBLE-TO-DECIMAL-CAST-BOOKINGS+" :spec-correct "double-to-decimal-coercion-casts")
    ;; internal record of 2026-10-28 S8 (2026-10-28): reclassified from the set's generated gap
    ("+QUANTIFIED-ITEM-COERCION-BOOKINGS+" :spec-correct "quantified-binding-coerces-each-item")
    ;; internal record of 2026-10-28 S11 (2026-10-28): reclassified from the set's generated gap
    ("+XQUERY-ENTITY-IN-SHARED-CASE-BOOKINGS+" :corpus "xquery-entity-in-shared-case")
    ;; internal record of 2026-10-29 S7, S8, S11, S13, S14 (2026-10-29): reclassified from the
    ;; sets' generated gap
    ("+DOC-OPTION-VALUE-FODC0008-BOOKINGS+" :spec-correct "doc-option-value-fodc0008")
    ("+ELEMENT-TO-MAP-NILLED-MARKER-BOOKINGS+" :corpus "element-to-map-nilled-marker-behind-draft")
    ("+UCA-TAILORING-FALLBACK-BOOKINGS+" :spec-correct "uca-tailoring-fallback")
    ("+ERR-LOCATION-NOT-AVAILABLE-BOOKINGS+" :spec-correct "err-location-not-available")
    ("+CATALOG-SELF-AUDIT-BOOKINGS+" :corpus "catalog-self-audit")
    ;; internal record of 2026-10-29 S12 (2026-10-29)
    ("+SCHEMA-IMPORT-NO-HINT-XQST0059-BOOKINGS+" :spec-correct "schema-import-no-hint-xqst0059")
    ;; internal record of 2026-10-29 S2 (2026-10-29): passing while the partial application was
    ;; anonymous; named, it takes the draft's signature
    ("+KEYWORD-PLACEHOLDER-SIGNATURE-BEHIND-DRAFT-BOOKINGS+" :corpus "keyword-placeholder-signature-behind-draft")
    ;; internal record of 2026-10-29 S9 (2026-10-29): QT3's any-of-several-errors, for QT4
    ("+ANY-OF-SEVERAL-ERRORS-BOOKINGS+" :spec-correct "any-of-several-errors")
    ("+CAPTURED-CONTEXT-ERROR-ON-CALL-BOOKINGS+" :spec-correct "captured-context-error-on-call")
    ;; internal record of 2026-10-26 S3 (2026-10-26): type-alias, reclassified from the set's
    ;; generated gap — the draft's codes, and syntax the draft dropped
    ("+ITEM-TYPE-ERROR-CODE-BOOKINGS+" :spec-correct "item-type-draft-error-codes")
    ("+RECORD-SYNTAX-BEHIND-DRAFT-BOOKINGS+" :corpus "record-syntax-behind-draft")
    ;; internal record of 2026-10-26 S4 (2026-10-26): fn:deep-equal, out of the set's :rest gap
    ("+DEEP-EQUAL-DRAFT-READING-BOOKINGS+" :spec-correct "deep-equal-draft-reading")
    ("+JTREE-ANY-VALUE-BOOKINGS+" :corpus "jtree-any-value")
    ;; internal record of 2026-11-11 S2 (2026-11-11): the corpus expects the JNode model before
    ;; the tracked XDM's Sequence JNode
    ("+SEQUENCE-JNODE-CORPUS-BEHIND-BOOKINGS+" :corpus "corpus-behind-sequence-jnodes")
    ;; internal record of 2026-11-06 S4 (2026-11-06): QT4 cases that expect 13 October's record
    ;; model, behind the draft of 28 October 2026 (record-016, internal record of 2026-10-26 S5's
    ;; +RECORD-CALL-ABSENT-FIELD-BOOKINGS+, passes under it and left)
    ("+RECORD-MODEL-20261028-BOOKINGS+" :corpus "record-model-behind-20261028")
    ;; internal record of 2026-10-26 S6 (2026-10-26): the same decision as +INTEL-X6-VERSION-BOOKINGS+
    ("+TRANSFORM-PROCESSOR-VERSION-BOOKINGS+" :decided-scope "processor-version-decision")
    ;; internal record of 2026-10-26 S7 (2026-10-26): QT4's rows of +ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+'s cause
    ("+QT4-ARRAY-MEMBERS-VALUE-MAP-BOOKINGS+" :corpus "array-members-value-map")
    ;; internal record of 2026-10-26 S9 (2026-10-26): XQuery 4.0's XQDY0054 for a variable cycle
    ("+VARIABLE-CYCLE-XQDY0054-BOOKINGS+" :spec-correct "variable-cycle-xqdy0054")
    ;; internal record of 2026-10-26 S10 (2026-10-26): the XSLT 3.0 twin's cause
    ("+SUPPORTS-STREAMING-NO-BOOKINGS+" :decided-scope "supports-streaming-no")
    ("+XSD-VALIDATOR-CORPUS-VS-DRAFT-BOOKINGS+" :spec-correct "xsd-validator-draft")
    ;; afl-q4c Q2b (2026-10-22): 14 PR2777 cases whose CastTarget carries * or +,
    ;; which spec:xquery-40#id-cast “Cast” does not allow; corpus behind the draft
    ("+CAST-SEQUENCE-TARGET-CORPUS-VS-DRAFT-BOOKINGS+" :spec-correct "cast-sequence-target-draft")
    ("+GNODE-SPELLING-BOOKINGS+" :spec-correct "gnode-spelling")
    ;; intel-e40 X1 (2026-10-24): EXPath Binary 4.0 makes a bad octet or
    ;; octet order XPTY0004; the corpus expects 1.0's module codes
    ("+EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+" :spec-correct "expath-binary-40-type-error")
    ;; intel-e40 X2 (2026-10-24): a three-argument read-text, an earlier
    ;; draft's; the 22 October draft folds $fallback into $options
    ("+EXPATH-FILE-40-FALLBACK-ARITY-BOOKINGS+" :corpus "expath-file-40-fallback-arity")
    ;; internal record of 2026-11-14 S2 (2026-11-14, decision of 2026-11-09): the XML 1.1 repertoire under
    ;; 4.0; the pinned qt4tests behind upstream's 2026-09-08 change
    ("+XML11-REPERTOIRE-CORPUS-BEHIND-BOOKINGS+" :corpus "corpus-behind-xml11-repertoire")
    ;; internal record of 2026-11-15 S2 (2026-11-15, decision of 2026-11-09): qt4tests 69636709 written
    ;; for drafts after the tracked ones of 28 October 2026
    ;; — EMPTY since internal record of 2026-11-15 S2 (2026-11-15, decision of 2026-11-14): the engine
    ;; takes the actions map of the F&O 4.0 draft of 11 November 2026
    ("+FN-UPDATE-ACTIONS-AHEAD-OF-TRACKED-BOOKINGS+" :corpus "fn-update-actions-ahead-of-tracked")
    ;; re-judged by internal record of 2026-11-15 S2 (decisions of 2026-11-15, 2026-11-10) against the XPath 4.0
    ;; and XQuery 4.0 drafts of 11 November 2026, which have CoerceExpr and
    ;; the record declarations' extends, where, %fixed and #2567's subtyping:
    ;; engine gaps (the grammars held at 28 October), renamed from
    ;; +COERCE-EXPR-AHEAD-OF-TRACKED-BOOKINGS+ and
    ;; +RECORD-SYNTAX-AHEAD-OF-TRACKED-BOOKINGS+
    ("+COERCE-EXPR-GAP-BOOKINGS+" :gap "coerce-expr-not-built")
    ("+RECORD-DECLARATION-20261111-GAP-BOOKINGS+" :gap "record-declarations-20261111-not-built")
    ;; internal record of 2026-11-15 S2 (2026-11-15, decision of 2026-11-14): a raw C1 control in XQuery
    ;; text under 4.0, the RECOMMENDED XML 1.1 rule taken over the MAY
    ("+XQUERY-RAW-C1-CONTROL-BOOKINGS+" :decided-scope "xquery-raw-c1-recommended"))
  "Each named booking table of the 4.0 corpora, (SYMBOL-NAME CLASS CAUSE),
   classed by its own words (tools/rebook-gate-40.lisp's
   *REBOOK-NAMED-BOOKINGS*, which the gate-40 reasons quote): `corpus
   behind/ahead of the draft' and a case no implementation can satisfy are
   :CORPUS; `corpus vs draft' or `vs XPath 4.0' with the spec's sentence
   quoted is :SPEC-CORRECT; `not built' or a refusal of the engine's own is
   :GAP; the processor-version reading is David's decision of 2026-10-14,
   :DECIDED-SCOPE. Every +…-BOOKINGS+ table in the test package must be
   here, and every row here must name one (CAUSE-CLASS-FINDINGS).")

(defparameter +booked-case-causes+
  '(;; ---- rdf12-base-direction (internal record of 2026-12-07's sparql12 expression `triple on
    ;; string literals', and lang-basedir :all, booked by internal record of 2026-12-08 S1) is
    ;; retired: internal record of 2026-12-08 implements RDF 1.2's base direction and every case
    ;; of both passes. What the expression manifest still fails is not-not,
    ;; its own cause
    (:dawg "sparql/sparql12/expression/manifest.ttl" ("not-not") :gap "sparql-double-negation"
     "Hand (internal record of 2026-12-08): BIND(!!?v AS ?ebv) reaches the XPath parser as `not not $v', which XPath does not read (XPST0003 at the second `not'); the query is SPARQL 1.1's UnaryExpression `!' twice")
    ;; ---- decision of 2026-12-07 (internal record of 2026-12-08): sparql11/entailment's cases whose
    ;; sd:entailmentRegime names no regime but OWL 2 (OWL-Direct,
    ;; OWL-RDF-Based; 24) or RIF (4). The driver binds :simple to them
    ;; (PICK-SUPPORTED-REGIME), the two OWL language-tag cases pass so; the
    ;; RDF, RDFS and simple regimes are claimed, these two are not
    (:dawg "sparql/sparql11/entailment/manifest.ttl"
     ("paper-sparqldl-Q1" "paper-sparqldl-Q2" "paper-sparqldl-Q3" "paper-sparqldl-Q4"
      "filtered subclass query with (hasChild some Thing) restriction"
      "parent query with (hasChild some Thing) restriction"
      "parent query with (hasChild min 1) restriction"
      "parent query with (hasChild some Female) restriction"
      "parent query with (hasChild min 1 Female) restriction"
      "parent query with (hasChild max 1 Female) restriction"
      "parent query with (hasChild exactly 1 Female) restriction"
      "subclass query with (hasChild some Thing) restriction"
      "simple 1" "simple 2" "simple 3" "simple 4" "simple 5" "simple 6" "simple 7" "simple 8"
      "sparqldl-10.rq: undist vars test" "sparqldl-11.rq: domain test"
      "sparqldl-12.rq: range test" "sparqldl-13.rq: sameAs"
      "RIF Logical Entailment (referencing RIF XML)" "RIF Core WG tests: Frames"
      "RIF Core WG tests: Modeling Brain Anatomy" "RIF Core WG tests: RDF Combination Blank Node")
     :decided-scope "entailment-regimes-not-claimed"
     "decided by David (decision of 2026-12-07, internal record of 2026-12-08): the OWL 2 Direct, OWL 2 RDF-Based and RIF entailment regimes of SPARQL 1.1 Entailment Regimes are not claimed; each case names only those, and runs under simple entailment")
    ;; ---- internal record of 2026-11-29 (decision of 2026-11-29): assert-xml compares in-scope
    ;; namespaces (QT3-NAMESPACE-DIVERGENCE, the canonical reading of QT3
    ;; catalog-schema.xsd's assert-xml), and these results' differ from the
    ;; expected's: the engine's in-scope namespaces, a gap, one cause. Ahead
    ;; of every older row, so a set's :rest row does not take them.
    ;; Re-measured on i370 c6d0134a (internal record of 2026-11-30, with internal record of 2026-11-29): stale
    ;; rows removed — K2-InScopePrefixesFunc-30, cbcl-validateexpr-2 and
    ;; xsd-validator-078 pass, and K2-CopyNamespacesProlog-1 and -7 under
    ;; QT4 (the reader copies `{<b/>}'; the band's XQueryX runner cannot
    ;; say it, internal record of 2026-11-29 F6) — and K2-CopyNamespacesProlog-5 booked under
    ;; QT4
    ;; internal record of 2026-11-30 (decision of 2026-11-29), measured on b17c59d1: every other row
    ;; here passes — the comparison reads the result as an XML 1.0 expected
    ;; writes it (K2-CopyNamespacesProlog-5, validate-constraints-4,
    ;; xsd-validator-054), the XQueryX translator reads `{<b/>}' as enclosed
    ;; (the band's K2-CopyNamespacesProlog-1, -7), a library builds in its
    ;; own copy-namespaces mode (nscons-036), a rename's default binding
    ;; reaches no child (the two q16). Two remain, the engine's tree the
    ;; XQUF 3.0 text's
    (:qt4 "upd/RenameExpressions.xml" ("id-rename-expr-059") :spec-correct "rename-keeps-old-prefix-binding"
     "Hand (internal record of 2026-11-30): the renamed element keeps the binding its old name's prefix had, as XQUF 3.0 §8.1.11 upd:rename says — it adds the new name's binding and removes only the empty prefix's for a name in no namespace — and decision of 2026-11-22 (internal record of 2026-11-22) holds; the expected drops it")
    (:qt4 "upd/TransformWith.xml" ("upd-transform-with-021") :spec-correct "rename-keeps-old-prefix-binding"
     "Hand (internal record of 2026-11-30): the renamed copy keeps p, the binding its old name's prefix had (XQUF 3.0 §8.1.11; F&O 4.0 fn:update the same, `which replaces an existing binding of that prefix'), decision of 2026-11-22 (internal record of 2026-11-22); the expected drops it")
    ;; ---- internal record of 2026-11-30 (decision of 2026-11-29) classed 13 rows here
    ;; namespace-fixup-invented-prefix: an invented prefix where the expected
    ;; has Saxon's (namespace-1102, -2614, -3308, -3309, -3315 and
    ;; namespace-alias-1903 in both XSLT corpora, xslt40's xml-version-022).
    ;; Out, and the class with them, since internal record of 2026-12-07 (2026-12-07, from
    ;; i420a): internal record of 2026-12-06's judge accepts the invented prefix as the
    ;; processor's choice (XSLT 3.0 §5.7.3 Namespace Fixup), and all 13 pass
    ;; spec bug 5857's inherited default (namespace-2616, -3002, -3003 and
    ;; -3004, in both corpora) passes since internal record of 2026-12-04, and is no longer booked
    ;; ---- internal record of 2026-11-15 (decision of 2026-11-09): qt4tests 69636709's new failures, by
    ;; mechanism, ahead of any older row of the same set; the corpus-ahead
    ;; ones are the named +…-AHEAD-OF-TRACKED-BOOKINGS+ tables. fn/build-uri.xml's
    ;; fn-build-uri-020 / -023 (spec-correct build-uri-unc-option-dropped,
    ;; internal record of 2026-11-16) pass since internal record of 2026-11-16 (decision of 2026-11-16) recognizes the dropped
    ;; unc-path with no effect, and are no longer booked.
    ;; fn/collation.xml's fn-collation-802 passes since internal record of 2026-11-23 (decision
    ;; 701: an undefined key written as given), and is no longer booked
    (:qt4 "fn/contains.xml" ("fn-contains-47") :gap "collation-uri-keys"
     "Hand (internal record of 2026-11-15): fn:collation with a node as the lang option")
    ;; a quotation mark in an unquoted CSV field (csv-to-xml-902, parse-csv-112
    ;; to -115 and -902, fo-test-fn-parse-csv-015) is read as it appears since
    ;; internal record of 2026-12-04, and is no longer booked; nor is a select-columns index below
    ;; one (parse-csv-912 and -913), an empty field since
    (:qt4 "fn/deep-equal.xml" ("deep-equal-40-function-items-061" "deep-equal-40-function-items-063" "deep-equal-40-function-items-078" "deep-equal-40-function-items-089" "deep-equal-40-function-items-090" "deep-equal-40-function-items-094" "deep-equal-40-function-items-095" "deep-equal-40-function-items-102" "deep-equal-40-function-items-106" "deep-equal-40-function-items-111" "deep-equal-40-functions-017") :gap "deep-equal-function-items"
     "Hand (internal record of 2026-11-15): fn:deep-equal over function items (PR2941; XPDY0002 for an absent captured focus)")
    (:qt4 "fn/xml-to-json.xml" ("xml-to-json-065") :spec-correct "xml-to-json-escaped-on-map"
     "internal record of 2026-12-10 (decision of 2026-12-09): as its QT3 twin — FOJS0006 for `escaped' on a map, which spec:fn-40's schema for the XML representation of JSON gives mapType no attribute for (`<xs:anyAttribute processContents=\"skip\" namespace=\"##other\"/>' only)")
    ;; fn/drop-while.xml's drop-while-014 and fn/generate.xml's six rows of
    ;; materialization-limit-xpdy0130 retired by internal record of 2026-12-10 (decision of 2026-12-09):
    ;; their XPDY0130 is an accepted answer (+QT-ACCEPTED-ANSWERS+)
    (:qt4 "fn/duration-to-seconds.xml" ("duration-to-seconds-014" "duration-to-seconds-016") :gap "duration-to-seconds-relabel"
     "Hand (internal record of 2026-11-15): fn:duration-to-seconds of a relabelled xs:duration (issue 469)")
    ;; fn/element-to-map.xml's and fn/map-to-element.xml's 82 rows of
    ;; map-element-conversion-draft-changes retired by internal record of 2026-11-15 (decision
    ;; 504): each passes on the draft of 28 October 2026's escape-names,
    ;; closed plan records, key roles and candidate layouts
    (:qt4 "fn/format-date.xml" ("format-date-011") :gap "format-date-week-and-year"
     "Hand (internal record of 2026-11-15): format-date's week numbering (the year -0055, 56 BC, passes since internal record of 2026-12-04)")
    ;; fn/format-dateTime.xml's format-dateTime-en141 passes since internal record of 2026-12-04:
    ;; -0055 is 56 BC
    ;; fn/function-lookup.xml's fn-function-lookup-902 passes since internal record of 2026-12-15:
    ;; the looked-up item captures the caller's focus
    (:qt4 "fn/invisible-xml.xml" ("invisible-xml-008" "invisible-xml-009" "invisible-xml-010" "invisible-xml-011") :gap "fn-location-invisible-xml-not-built"
     "Hand (internal record of 2026-11-15): fn:invisible-xml is not built")
    ;; ---- internal record of 2026-11-15 (decision of 2026-11-10): internal record of 2026-11-15's 27, 15 un-booked (the
    ;; trust door both ways, the option and coercion conversions,
    ;; unparsed-binary's refusal), the 12 left re-booked by mechanism
    ;; internal record of 2026-11-15's rows for 022a, 524, 525, 551, 552, 553, 561, 572, 580,
    ;; 921 and 940 retired by internal record of 2026-11-15 (decisions 518-520): each passes
    (:qt4 "fn/load-xquery-module.xml" ("fn-load-xquery-module-035" "fn-load-xquery-module-036" "fn-load-xquery-module-037" "fn-load-xquery-module-empty") :spec-correct "untrusted-module-file-refused-520"
     "Hand (internal record of 2026-11-15, decision of 2026-11-15): an untrusted loaded module reaches a module FILE through the host's module locations — 035-037 load a further module, -empty imports one, as 022a does — and is refused, FODC0016. 022a was changed on 2026-11-13 to expect exactly that (`the loaded module is untrusted, so it cannot load further modules'); these four were not. spec:xquery-40#id-security-resources “External Resources and Security” lists `Static inclusion of code using import module' and `Dynamic inclusion and execution of external code using the functions transform and load-xquery-module' among the external resources untrusted code may not reach")
    ;; internal record of 2026-11-15's row for 592 (xinclude-refused-before-trust-78) retired
    ;; by internal record of 2026-11-26 (decision of 2026-11-25): the xinclude option expands through a
    ;; processor that asks the calling code's trust, and 592 passes FODC0016
    (:qt4 "fn/location.xml" ("fn-location-001" "fn-location-002" "fn-location-003" "fn-location-004" "fn-location-005") :gap "fn-location-invisible-xml-not-built"
     "Hand (internal record of 2026-11-15): fn:location is not built")
    (:qt4 "fn/matches.xml" ("caselessmatch16" "caselessmatch18" "caselessmatch19" "caselessmatch20" "fn-matches-70" "fn-matches-71" "matches-40-010") :gap "caseless-matching"
     "Hand (internal record of 2026-11-15): caseless regular-expression matching (flag i) on the cases the corpus changed on 2026-10-01")
    (:qt4 "fn/op.xml" ("fn-op-but-with-001" "fn-op-but-with-002") :gap "op-but-with"
     "Hand (internal record of 2026-11-15): fn:op does not know the `but with' operator")
    (:qt4 "fn/parse-QName.xml" ("parse-qname-101") :gap "parse-qname-unbound"
     "Hand (internal record of 2026-11-15): fn:parse-QName of an unbound prefix")
    (:qt4 "fn/resolve-uri.xml" ("fn-resolve-uri-50") :gap "resolve-uri-forg0002"
     "Hand (internal record of 2026-11-15): fn:resolve-uri's FORG0002 for an invalid base")
    ;; serialize-html-008 and -009 pass since internal record of 2026-11-23 (decision of 2026-11-15)
    ;; serialize-csv-006 and -007, Serialization-csv-24, -27 and -30 to -33, the
    ;; composite casts and castables of a JNode, PathExpr-J-479 and
    ;; CastableAs666a and 668a pass since internal record of 2026-12-04 S3 (TEST-PLAN-0748-
    ;; COMPOSITE-CAST), and are no longer booked
    (:qt4 "fn/serialize.xml" ("serialize-xml-165") :spec-correct "serializer-cr-reference"
     "Hand (internal record of 2026-12-04): &#13; where the case expects &#xD;, as Serialization-xml-26: a character reference's spelling is free (read by internal record of 2026-12-03; a gap of the CSV method's until internal record of 2026-12-04)")
    (:qt4 "fn/system-properties.xml" ("fn-system-properties-supports-invisible-xml") :gap "system-properties-supports"
     "Hand (internal record of 2026-11-15): fn:system-properties' supports-invisible-xml answer, for a function this engine does not have (xinclude's passes since internal record of 2026-11-26, decision of 2026-11-25; the binary and file libraries' and dtd attribute typing's since internal record of 2026-12-04)")
    (:qt4 "fn/transform.xml" ("fn-transform-405" "fn-transform-93" "fn-transform-94") :gap "transform-initial-template-mode"
     "Hand (internal record of 2026-11-15): fn:transform's xsl:initial-template and unnamed-mode defaults")
    ;; fn/trim-space.xml's trim-space-038 to -040 pass since internal record of 2026-11-23
    ;; (decision of 2026-11-15: the tracked draft's FOTY0014), and are no longer booked
    ;; fn/type-of.xml's type-of-206 to -209 pass since internal record of 2026-12-04: fn:type-of
    ;; names a record's label
    (:qt4 "fn/update.xml" ("fn-update-mixed-009") :gap "fn-update-mixed-trees"
     "Hand (internal record of 2026-11-15): fn:update over a mixed XNode / JNode tree")
    (:qt4 "fn/uri-collection.xml" ("uri-collection-011" "uri-collection-012" "uri-collection-013") :gap "uri-collection-sources"
     "Hand (internal record of 2026-11-15): fn:uri-collection over the corpus's named collection and its FORX0002")
    (:qt4 "prod/AxisStep.J.xml" ("JAxes-296") :gap "jnode-paths"
     "Hand (internal record of 2026-11-15): a JNode axis step's syntax")
    ;; prod/CastableExpr.xml's CastableAs653b and 654b pass since internal record of 2026-12-04: a
    ;; number cast to a pattern type is matched by its canonical form
    ;; castable-record-906, cast-record-906 and K-SeqExprCast-9b pass since
    ;; internal record of 2026-11-23 (decision of 2026-11-15: XPST0051 for a cast target naming nothing
    ;; under 4.0, judged before the operand), and are no longer booked
    (:qt4 "prod/ContextValueDecl.xml" ("contextValueDecl-013") :gap "context-value-decl"
     "Hand (internal record of 2026-11-15): a context value declaration's XPST0017")
    ;; copy-namespaces-decl-001, -002 and Constr-inscope-24
    ;; (gap/copy-namespaces-inscope) pass since internal record of 2026-11-29 (decision of 2026-11-28: an
    ;; enclosed expression's element constructor is copied under the
    ;; copy-namespaces mode), and are no longer booked
    ;; K2-DefaultNamespaceProlog-12b passes since internal record of 2026-11-23 (decision of 2026-11-15:
    ;; XPST0051 for a cast target naming nothing under 4.0)
    ;; prod/DefaultNamespaceDecl.xml's default-namespace-40-16 and -18 pass
    ;; since internal record of 2026-12-04: under ##any a constructed element is in no namespace,
    ;; and element(N) is element(*:N)
    (:qt4 "prod/NamedRecordTypeDecl.xml" ("recordTypeDecl-029" "recordTypeDecl-129") :gap "record-declaration-errors"
     "Hand (internal record of 2026-11-15): a named record declaration's errors (XQST0146, XPDY0002) and subtyping; recordTypeDecl-120 (labeled record types in different modules are different types) passes since internal record of 2026-11-15 (decision of 2026-11-15); recordTypeDecl-032 (XQST0106) and -110 (XQST0045) pass since internal record of 2026-12-15 (a record declaration's annotations are judged as a declared item type's)")
    (:qt4 "prod/PathExpr.xml" ("PathExpr-30") :gap "path-expr-xpty0004"
     "Hand (internal record of 2026-11-15): a path whose step yields a non-node, XPTY0004")
    (:qt4 "prod/PathExpr.J.xml" ("PathExpr-J-422") :gap "jnode-paths"
     "Hand (internal record of 2026-11-15): JNode path steps: the absent context")
    (:qt4 "prod/SequenceType.xml" ("sequence-type-61") :gap "jnode-paths"
     "Hand (internal record of 2026-11-15): a QName literal as a JNode type's key")
    ;; internal record of 2026-11-23's two ren-003 rows (cause
    ;; schema-element-substitution-default-namespace) retired with their
    ;; cause by internal record of 2026-11-24 (decision of 2026-11-23): both pass
    ;; misc/HigherOrderFunctions.xml's xqhof48 passes since internal record of 2026-12-04: a
    ;; matching map coerced to a function type is wrapped
    (:qt4 "misc/JMESPathTestSuite.xml" ("JMESPath-functions-1-142" "JMESPath-functions-1-95") :gap "jmespath-functions"
     "Hand (internal record of 2026-11-15): two JMESPath function cases: number formatting and a sort of JNodes")
    (:qt4 "ser/method-adaptive.xml" ("Serialization-adaptive-37a") :gap "adaptive-datetimestamp"
     "Hand (internal record of 2026-11-15): the adaptive method's xs:dateTimeStamp (PR2522, PR2981)")
    (:qt4 "ser/method-csv.xml" ("Serialization-csv-916") :gap "json-node-method-csv"
     "Hand (internal record of 2026-12-04): json-node-output-method csv is SEPM0016, and is not refused")
    ;; ser/method-html.xml's Serialization-html-64 and -65 and
    ;; ser/method-xhtml.xml's Serialization-xhtml-76 pass since internal record of 2026-12-04: the
    ;; html method's requested version is 5.0 by default, and no newline
    ;; follows the DOCTYPE unless indenting (the meta charset was right)
    (:qt4 "app/Demos.xml" ("calculator") :gap "record-declaration-errors"
     "Hand (internal record of 2026-11-15): a recursive item type the engine refuses as XQST0140")
    ;; fo-test-fn-element-to-map-010 and fo-test-fn-map-to-element-007, the
    ;; escape-names examples, retired by internal record of 2026-11-15: each passes
    (:qt4 "app/fo-spec-examples.xml" ("fo-test-fn-invisible-xml-001" "fo-test-fn-invisible-xml-002" "fo-test-fn-invisible-xml-003") :gap "fn-location-invisible-xml-not-built"
     "Hand (internal record of 2026-12-04): fn:invisible-xml is not built")
    ;; the five that reach outside the sandpit are the sandbox's row's since
    ;; internal record of 2026-12-04
    (:qt4 "file/file.xml" ("EXPath-file-append3-010" "EXPath-file-appendText3-002" "EXPath-file-appendTextLines3-010" "EXPath-file-appendTextLines3-011" "EXPath-file-move-011" "EXPath-file-resolvePath-010" "EXPath-file-resolvePath-014" "EXPath-file-writeTextLines3-010") :gap "expath-file-40-20261027"
     "Hand (internal record of 2026-11-15): EXPath File 4.0 changes of 2026-10-27 (PR3002: append and write with options, resolve-path, move)")
    ;; internal record of 2026-11-15 S2 (decisions of 2026-11-15, 2026-11-10): qt4tests' XQuery Update cases of
    ;; 2026-11-10 (Christian Gruen), booked by internal record of 2026-11-15 as one ambiguous
    ;; gap for want of an XQUF text, each judged against the tracked XQUF
    ;; 3.0 Note (specs/xquery-update-30-note20170124.xml; internal record of 2026-11-15/
    ;; s2-upd-judged.tsv): 24 expect category rules the Note drops
    ;; (+XQUF-10-CATEGORY-RULE-BOOKINGS+, spec-correct), 26 are engine gaps
    ;; by mechanism below, 4 the harness's. Its three upd/TryCatchExpression
    ;; rows (xquf30-updating-catch-clause, xquf30-try-discards-pending-updates,
    ;; xquf30-try-compatibility-check; 14 cases) retired by internal record of 2026-11-16: each
    ;; passes (TEST-PLAN-0331-XQUF-TRY-CATCH). The other seven rows
    ;; (xquf30-partial-application-simple, xquf30-fn-put-references,
    ;; xquf30-copy-new-identity, xquf30-dynamic-call-one-function,
    ;; xquf30-apply-updates-text-merge, xquf30-insert-adjacent-text-crash,
    ;; xquf30-rename-namespace-conflict; 12 cases) retired by internal record of 2026-11-16: each
    ;; passes (TEST-PLAN-0332-XQUF-REST). The harness's three rows
    ;; (qt4-assertion-xquery-constructors: an assertion holding XQuery
    ;; constructors, which the QT4 driver evaluated as XPath; 5 cases)
    ;; retired by internal record of 2026-11-21: an XQuery case's assertion is read in its
    ;; language (QT3-ASSERTION-EXPRESSION-VALUE), and each passes
    ;; (TEST-PLAN-0432-ASSERTION-LANGUAGE)
    ;; ---- QT4 (test/qt4-gate.sexp), the rows with hand-written text
    (:qt4 "fn/collation.xml" :all :spec-correct "fo40-option-keys"
     "Hand (X45a): option keys no draft names expect F&O 3.1's open map; spec:fn-40#options “Options” makes an undescribed key XPTY0004")
    (:qt4 "fn/deep-equal.xml" ("K2-SeqDeepEqualFunc-38") :spec-correct "deep-equal-typed-content"
     "Hand (FA4a): corpus vs draft, spec:fn-40#func-deep-equal “fn:deep-equal”")
    (:qt4 "fn/deep-equal.xml" :rest :gap :unexplained "generated: the other failures name symptoms only")
    (:qt4 "fn/transform.xml" ("fn-transform-27") :environment "clock-whole-second"
     "unstable: whole-second clock; F&O 3.1 §15.3 leaves the instant implementation-dependent")
    (:qt4 "fn/transform.xml" :rest :gap :unexplained "generated: symptoms only")
    (:qt4 "ser/method-xml.xml" ("Serialization-xml-26") :spec-correct "serializer-cr-reference"
     "Hand (X40): corpus vs draft, David 2026-10-17: follow the draft; &#xD; and &#13; are equivalent")
    ;; ---- QT4 file/file.xml, EXPath File 4.0 (the draft of 22 October
    ;; 2026, the module's default since intel-e40 X2, 2026-10-24) run loaded
    ;; and trusted in the sandpit. File 1.0's not-found row (19 cases that
    ;; delete a missing path) left with the 4.0 default: PR2548 makes that
    ;; no error, and all 19 pass. What is left is the sandbox, here, and
    ;; +EXPATH-FILE-40-FALLBACK-ARITY-BOOKINGS+.
    (:qt4 "file/file.xml" ("EXPath-file-createTempDir-001" "EXPath-file-createTempDir-003"
                           "EXPath-file-createTempDir-004" "EXPath-file-createTempFile-001"
                           "EXPath-file-createTempFile-003" "EXPath-file-pathToNative-002"
                           "EXPath-file-pathToNative-004" "EXPath-file-resolvePath-002"
                           ;; internal record of 2026-12-04: each FODC0016 for /tmp, as -001 is, and
                           ;; list-roots answering the sandpit's root for `/'
                           "EXPath-file-createTempFile-004" "EXPath-file-createTempDir-005"
                           "EXPath-file-createTempDir-006" "EXPath-file-createTempDir-007"
                           "EXPath-file-listRoots-002")
     :decided-scope "optional-extension/sandbox"
     "the gate runs EXPath File trusted only within each case's sandpit root (dom:*trust-expath-file*): these reach outside it — the system temporary directory (createTempDir/createTempFile, the 4.0 arities included), /test.txt, /i/do/not.exist — or, resolvePath-002, run with no sandpit and so untrusted, FODC0016")
    ;; ---- XSLT 4.0 (test/xslt40-gate.sexp), the re-booked rows
    (:xslt40 "use-when" ("use-when-4003") :gap "xpath40-declare-namespace-prologue"
     "re-booked X43a: this XPath parser does not read XPath 4.0's `declare namespace' prologue")
    ;; use-when-4001 (parse-html-node-argument) retired by internal record of 2026-12-10 (decision
    ;; 2355): it passes since internal record of 2026-11-09 S3 (test/xslt40-gate.sexp's use-when
    ;; reason), so it was no ambiguity — XPath 4.0's coercion decides
    ;; internal record of 2026-10-29 S4 (2026-10-29): -4012 reclassified from :gap "dtd-validation"
    (:xslt40 "document" ("document-4012") :corpus "corpus-missing-source-file"
     "internal record of 2026-10-29 S4: document(\"bib-invalid.xml\", {'dtd-validation':true()}) names a file the corpus does not ship (only document-4001.xsl mentions it), so retrieval fails, FODC0002; the FODC0016 it expects needs the document read: spec:fn-40#func-doc “fn:doc” `if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true'")
    (:xslt40 "document" ("document-4045") :spec-correct "copy-of-strict-no-schema-xtte1512"
     "re-booked X44a: XTTE1512 as the draft's xsl:copy-of gives")
    ;; -4065's row (:gap "use-xsi-schema-location") left 2026-10-29: it
    ;; passes since internal record of 2026-10-29 S5 (fn:document's xsi: request through
    ;; fn:doc's validation)
    ;; internal record of 2026-10-29 S4 (2026-10-29): -4066 arbitrated, from :gap "doc-strict-validation-unarbitrated"
    (:xslt40 "document" ("document-4066") :spec-correct "xsi-schema-location-false-ignored"
     "internal record of 2026-10-29 S4: strict validation with use-xsi-schema-location false, the stylesheet importing bib.xsd; spec:fn-40#func-doc “fn:doc”: xsd-validation uses `the schema definitions present in the static context', and false means `Any xsi:schemaLocation and xsi:noNamespaceSchemaLocation attributes in the document are ignored' — so the bib element is valid and the result is its type, as the engine gives; the case expects FODC0002, which no option rule raises")
    (:xslt40 "document" ("document-4067") :corpus "catalogue-contradicts-own-result"
     "re-booked X44a: the catalogue asserts what its stylesheet's own result block contradicts")
    (:xslt40 "array" ("array-013" "array-015" "array-020" "array-022") :corpus "array-members-value-map"
     "re-booked X42: an earlier draft's array:members map shape (spec:fn-40#func-array-members “array:members”)")
    (:xslt40 "array" ("array-017") :spec-correct "xtte4060-code"
     "re-booked X42: expects XTDE4060 where the draft defines only XTTE4060")
    ;; array-024's row (:gap "xslt40-type-patterns") left with internal record of 2026-12-11 (decision
    ;; 2395): it passes under reading D, the default
    ;; internal record of 2026-10-29 S9 (2026-10-29): from the set's `unexplained' gap — its
    ;; pattern type(item())[. lt 20] does not parse (XPST0003), array-024's cause
    (:xslt40 "next-match" ("next-match-404") :gap "xslt40-type-patterns"
     "internal record of 2026-10-29 S9: XSLT 4.0 type patterns (type(item())) not implemented")
    ;; internal record of 2026-12-11 (decision of 2026-12-11): array-026 and text-008 pass under reading D, the
    ;; default; array-025 and text-007 still fail under it, their cause there not yet
    ;; classified (as the 55 rows of +INTEL-X6-VERSION-BOOKINGS+)
    (:xslt40 "array" ("array-025") :decided-scope "processor-version-decision"
     "re-booked X42: version=\"3.0\" stylesheets naming 4.0 instructions; David 2026-10-14; still failing under reading D, the default since decision of 2026-12-11")
    (:xslt40 "text" :all :decided-scope "processor-version-decision"
     "re-booked X42a: version=\"1.0\" on the xsl:text is honoured (David, 2026-10-14); text-007 still fails under reading D, the default since decision of 2026-12-11")
    (:xslt40 "xsl-record" :all :corpus "xsl-record-not-in-draft"
     "re-booked X42c: xsl:record, which the tracked XSLT 4.0 draft does not define")
    (:xslt40 "record" ("record-003" "record-005") :spec-correct "record-coercion-extra-key"
     "re-booked X44b: the draft refuses a map with an undeclared key")
    (:xslt40 "record" ("record-004" "record-009" "record-021") :spec-correct "record-extensible-syntax-dropped"
     "re-booked X44b: `Extensible map types are dropped'")
    (:xslt40 "record" ("record-019") :spec-correct "record-default-field-type"
     "re-booked X44b: the draft's default field type is item()*")
    (:xslt40 "record" ("record-023") :gap "xsl-record-type"
     "re-booked X44b: xsl:record-type not implemented")
    ;; ---- QT3: *QT3-XQUERY-BAND-BOOKED* and +QT3-MISC-BOOKED+
    ;; instanceof117 and XPTY0019_3 (any-of-several-errors) retired by
    ;; internal record of 2026-12-10 (decision of 2026-12-09): accepted answers (+QT-ACCEPTED-ANSWERS+)
    ;; internal record of 2026-12-10 (decision of 2026-12-09): booked spec-correct, from the gap the
    ;; ambiguity list held; its QT4 twin with the QT4 hand rows
    (:qt3 "fn/xml-to-json.xml" ("xml-to-json-065") :spec-correct "xml-to-json-escaped-on-map"
     "internal record of 2026-12-10 (decision of 2026-12-09): FOJS0006 for `escaped' on a map. F&O 3.1 C.2 (and the F&O 4.0 schema, unchanged) declares mapType's attributes as `<xs:anyAttribute processContents=\"skip\" namespace=\"##other\"/>' only, and spec:fn-31#func-xml-to-json says `A dynamic error is raised [err:FOJS0006] if the value of $input is … not valid according to the schema for the XML representation of JSON'; the case cites WG bugs 29917 and 30077, which reached neither schema")
    (:qt3 "fn/transform.xml" ("fn-transform-27") :environment "clock-whole-second"
     "+QT3-MISC-BOOKED+, unstable: F&O 3.1 §15.3, the instant is implementation-dependent")
    ;; skipped, its assertion not evaluable (CASE-CAUSE's :ASSERTION arm)
    (:qt3 "fn/transform.xml" ("fn-transform-43") :corpus "assertion-parses-empty-result"
     "internal record of 2026-12-04: the last assertion parses each result document as XML, and the principal one is an XML declaration alone, so it raises FODC0006; QT4 corrected its copy (2026-10-17, `skip result documents without content'), which passes")
    (:qt3 "app/Walmsley.xml" ("d1e74610") :corpus "assert-xml-whitespace"
     "+QT3-MISC-BOOKED+: four sorted elements cannot produce the expected trailing whitespace")
    ;; ---- XSLT 3.0: *XSLT30-CEILING-CASES*
    (:xslt30 "static" ("static-013") :spec-correct "as-conversion-before-mandatory"
     "XTTE0590 before mandatory-ness is judged")
    (:xslt30 "extension-functions" ("extension-functions-0105") :spec-correct "reserved-namespace-prefix-xtse0085"
     "a prefix bound to a reserved namespace is XTSE0085")
    ;; internal record of 2026-12-10 (decision of 2026-12-10, R014: XSLT 2.0's XTTE0600, which 3.0 dropped)
    (:xslt30 "error" ("error-0600a") :spec-correct "param-default-supplied-value-xtte0590"
     "spec:xslt-30#parameter-type “The Required Type of a Parameter”: `If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value', and [ERR XTTE0590] `It is a type error if the conversion of the supplied value of a parameter to its required type fails'; the case expects XSLT 2.0's XTTE0600, which 3.0 does not define (internal record of 2026-12-10)")
    ;; internal record of 2026-12-10 (decision of 2026-12-10, David: `R059 follow the spec as recommended')
    (:xslt30 "override" ("override-f-020") :spec-correct "override-homonym-xtse3055"
     "spec:xslt-30#package-overriding-components “Overriding Components from a Used Package” [ERR XTSE3055]: `It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence'; the case's overriding p:f and its own top-level p:f are that pair, and it accepts only XTSE0770 or XTSE3050 (internal record of 2026-12-10)")
    ;; internal record of 2026-12-11 (decision of 2026-12-11, `XTSE0720 agree': XSLT 2.0's static XTSE0720, which 3.0 replaced)
    (:xslt30 "error" ("error-0720a" "error-0720b" "error-0720c" "error-0720d") :spec-correct "attribute-set-cycle-on-evaluation-xtde0640"
     "spec:xslt-30#circularity “Circular Definitions”: `any requirement to evaluate an attribute set in the course of its own evaluation is considered an error', its Note `In previous versions of this specification, self-reference among attribute sets was defined as a static error', and [ERR XTDE0640] `In general, a circularity in a stylesheet is a dynamic error'; each case evaluates a set that uses itself and expects XSLT 2.0's XTSE0720, which 3.0 does not define (internal record of 2026-12-11)")
    ;; internal record of 2026-12-10 (decision of 2026-12-10, David: `R013 follow the spec over the test')
    (:xslt30 "evaluate" ("evaluate-042") :spec-correct "evaluate-target-static-error-xtde3160"
     "spec:xslt-30#dynamic-xpath “Dynamic XPath Evaluation” [ERR XTDE3160]: `It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification)'; the target's undeclared $p2 is XPath's static error XPST0008, which the case expects (internal record of 2026-12-10)")
    (:xslt30 "package" ("package-021err") :spec-correct "any-of-several-errors"
     "XSLT 3.0 §2.14: `It is implementation-dependent which of the several errors is signaled'")
    (:xslt30 "expose" ("expose-927") :corpus "suite-inconsistent-names-wildcard"
     "the suite is inconsistent with strip-space-002")
    ;; static-027 out at internal record of 2026-12-10 (decision of 2026-12-10): it passes, q=11 — a
    ;; static expression binds only among the static declarations before it
    (:xslt30 "strip-space" ("strip-space-009") :gap "strip-space-under-assertion"
     "internal record of 2026-12-10 (decision of 2026-12-09): the letter strips (spec:xslt-30#strip: a whitespace text node is preserved only by the preserving names or xml:space, `Otherwise, the whitespace text node is stripped'), and the engine strips; the case wants it kept under an ancestor whose type has an XSD 1.1 assertion, which the simple-content rule's stated purpose (`stripping a whitespace text node from an element with simple content could make the element invalid') points towards — letter against purpose, kind (e), for David")
    ;; internal record of 2026-12-10 (decision of 2026-12-09): booked spec-correct, from the gap the
    ;; ambiguity list held
    (:xslt30 "sf-reverse" ("sf-reverse-001") :spec-correct "path-operator-document-order"
     "internal record of 2026-12-10 (decision of 2026-12-09): `reverse(…)/@id' is a path expression, and spec:xpath-31#id-path-operator says `The resulting node sequence is returned in document order', the engine's `1 1.1 1.2 1.2.1 1.2.2 1.3'; the case expects the reversed order (Saxon-EE's, one witness with the suite; bug 24125 reached no later text)")
    (:xslt30 "si-fork" ("si-fork-953") :gap "missing-xtse3430"
     "a missing XTSE3430 (XSLT 3.0 §19.10)")
    ;; internal record of 2026-12-06 (decision of 2026-12-06); its xslt40 twin booked since internal record of 2026-12-07
    ;; re-printed test/xslt40-gate.sexp (i420a classed it a gap,
    ;; unexplained/xslt40/si-result-document, with the same digest)
    (:xslt30 "si-result-document" ("si-result-document-024") :spec-correct "lax-not-known-anytype"
     "XSLT 3.0 §25.4.1 Validating Constructed Elements and Attributes: `Any nodes whose validation outcome is a validity property of notKnown are annotated as xs:anyType in the case of an element'; the case, `(non-schema-aware)', expects xs:untyped")
    (:xslt40 "si-result-document" ("si-result-document-024") :spec-correct "lax-not-known-anytype"
     "XSLT 3.0 §25.4.1.1 Validation using the [xsl:]validation Attribute: `Any nodes whose validation outcome is a validity property of notKnown are annotated as xs:anyType in the case of an element'; the case expects xs:untyped (internal record of 2026-12-07, the xslt30 row's twin)")
    ;; internal record plan-1001 (decision of 2026-12-09, David, 2026-12-09: `Follow the text, book
    ;; 013'): the built-in shallow-copy rule's element copy, xsl:copy
    ;; validation="preserve", is xs:anyType in a schema-aware processor; the
    ;; case, `Non-Schema-aware', declares no schema_aware dependency. The two
    ;; corpora's case and stylesheet are byte-identical
    (:xslt30 "si-apply-templates" ("si-apply-templates-013") :spec-correct "shallow-copy-preserve-anytype"
     "spec:xslt-30#validating-using-validation-attribute: `The value preserve indicates that nodes that are copied will retain their type annotations, but nodes whose content is newly constructed will be annotated as xs:anyType in the case of elements'; spec:xslt-30#schema-aware-conformance makes only a non-schema-aware processor read preserve as strip, and the case declares no schema_aware=false dependency; it expects xs:untyped (internal record plan-1001, decision of 2026-12-09)")
    (:xslt40 "si-apply-templates" ("si-apply-templates-013") :spec-correct "shallow-copy-preserve-anytype"
     "spec:xslt-30#validating-using-validation-attribute: `The value preserve indicates that nodes that are copied will retain their type annotations, but nodes whose content is newly constructed will be annotated as xs:anyType in the case of elements'; spec:xslt-30#schema-aware-conformance makes only a non-schema-aware processor read preserve as strip, and the case declares no schema_aware=false dependency; it expects xs:untyped (internal record plan-1001, decision of 2026-12-09, the xslt30 row's twin)")
    ;; si-copy-023 and si-element-023 left (internal record of 2026-11-09 S2, 2026-11-09): both
    ;; pass — an enclosing strip annotates a preserve copy xs:untyped
    ;; (spec:xslt-30#validation “Validation”), their twins below with them
    ;; evaluate-048 and error-1160a left (internal record of 2026-11-27, decision of 2026-11-27): under
    ;; the network mock error-1160a passes, its schema the body the suite
    ;; ships, and evaluate-048 is skipped by name, its body unshipped
    ;; (decision of 2026-11-27; +SKIP-REASON-CAUSES+' `network body unshipped: ')
    (:xslt30 "system-property" ("system-property-012") :decided-scope "supports-streaming-no"
     "decided by David, 2026-10-21")
    (:xslt30 "number" ("number-0807") :decided-scope "double-to-integer-exact"
     "decided by David, 2026-10-28 (internal record of 2026-10-28): the exact value, as the XSLT 4.0 corpus's number-0807")
    (:xslt30 "merge" ("merge-077") :decided-scope "merge-077-xtde2220"
     "decided by David, 2026-10-06")
    ;; decision of 2026-10-06 (David, 2026-11-29; internal record of 2026-11-29): exsl:node-set is
    ;; provided, and docbook-002 passes; decision of 2026-11-29 (internal record of 2026-11-29):
    ;; exsl:document is provided, and docbook-001 passes — its row left
    (:xslt30 "load-xquery-module" ("load-xquery-module-001") :spec-correct "foqm0002"
     "F&O 3.1 FOQM0002 is this case")
    (:xslt30 "regex-classes" ("regex-classes-001" "regex-classes-004" "regex-classes-024") :corpus "noncharacters-out-of-c-cn"
     "internal record of 2026-11-13: at the set's declared Unicode 6.0.0 the 6.0 reference results leave the plane 1-16 noncharacters out of C and Cn, where UnicodeData lists none and their gc is Cn")
    ;; ---- XSLT 4.0: twins of the XSLT 3.0 rows above (internal record of 2026-10-29 S8, S9,
    ;; 2026-10-29). Each case and its stylesheet are byte-identical to the
    ;; 3.0 case of the same name and the engine answers the same, which
    ;; runs a stylesheet by its own version (David, 2026-10-14); each 4.0
    ;; sentence the 3.0 arbitration rests on was read in the tracked draft.
    ;; Until now each was its set's `unexplained' gap.
    (:xslt40 "static" ("static-013") :spec-correct "as-conversion-before-mandatory"
     "the XSLT 3.0 twin's: XTTE0590 before mandatory-ness is judged")
    (:xslt40 "extension-functions" ("extension-functions-0105") :spec-correct "reserved-namespace-prefix-xtse0085"
     "XSLT 4.0's [ERR XTSE0085]: `It is a static error to use a prefix bound to a reserved namespace in the [xsl:]extension-element-prefixes attribute'")
    (:xslt40 "error" ("error-0600a") :spec-correct "param-default-supplied-value-xtte0590"
     "the XSLT 3.0 twin's (internal record of 2026-12-10, decision of 2026-12-10): spec:xslt-40#parameter-type keeps `the default value is used as the supplied value', and its [ERR XTTE0590] covers `the conversion of the supplied value of a parameter'")
    (:xslt40 "error" ("error-0720a" "error-0720b" "error-0720c" "error-0720d") :spec-correct "attribute-set-cycle-on-evaluation-xtde0640"
     "the XSLT 3.0 twins' (internal record of 2026-12-11, decision of 2026-12-11): spec:xslt-40#circularity “Circular Definitions” keeps `any requirement to evaluate an attribute set in the course of its own evaluation is considered an error', and its [ERR XTDE0640] `In general, a circularity in a stylesheet is a dynamic error'; the 4.0 draft defines no XTSE0720")
    (:xslt40 "function" ("function-40-903") :spec-correct "param-default-supplied-value-xtte0590"
     "internal record of 2026-12-10 (decision of 2026-12-10): the optional function parameter's default 1e7 does not convert to xs:integer*; spec:xslt-40#parameter-type says `If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value' and [ERR XTTE0590] `It is a type error if the conversion of the supplied value of a parameter, or of the context item, does not match the required type'; the case expects XSLT 2.0's XTTE0600, which the 4.0 draft does not define")
    (:xslt40 "override" ("override-f-020") :spec-correct "override-homonym-xtse3055"
     "the XSLT 3.0 twin's (internal record of 2026-12-10, decision of 2026-12-10): spec:xslt-40#package-overriding-components keeps [ERR XTSE3055] word for word, `a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence'")
    (:xslt40 "evaluate" ("evaluate-042") :spec-correct "evaluate-target-static-error-xtde3160"
     "the XSLT 3.0 twin's (internal record of 2026-12-10, decision of 2026-12-10): spec:xslt-40#dynamic-xpath “Dynamic XPath Evaluation” keeps [ERR XTDE3160] word for word, `if a static error occurs when analyzing the string according to the rules of the XPath specification'")
    ;; internal record of 2026-12-11 (decision of 2026-12-11): reading D the default at the 4.0 level, a
    ;; version="2.0"/"3.0" case is read by XSLT 4.0's rules except those keyed on
    ;; its version, and these keep the 3.0 expectation against a 4.0 rule the suite
    ;; has not caught up with (internal record of 2026-12-10's class K); each rule found in the tracked
    ;; draft (internal record of 2026-12-11)
    (:xslt40 "sx-GeneralComp-eq" ("sx-gc-eq-016" "sx-gc-eq-020" "sx-gc-eq-021" "sx-gc-eq-116" "sx-gc-eq-120" "sx-gc-eq-121") :spec-correct "mixed-numeric-comparison-as-decimal"
     "internal record of 2026-12-11: a double compared with a decimal literal; spec:fn-40#comp.numeric “Comparing numeric values”: `Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal' [Issue 986 PR 2218], so the double 8.64000000000000056… is not the decimal 8.64; the case keeps XPath 3.1's comparison as xs:double")
    (:xslt40 "sx-IfExpr" ("sx-if-213") :spec-correct "mixed-numeric-comparison-as-decimal"
     "internal record of 2026-12-11: (PRICE ! (.+1)) = 5.95, a double against a decimal literal; spec:fn-40#comp.numeric “Comparing numeric values”: `Comparison of mixed numeric types (for example xs:double and xs:decimal) now generally converts both values to xs:decimal'; the case keeps XPath 3.1's comparison as xs:double")
    (:xslt40 "error" ("error-XPTY0019a") :spec-correct "xpty0019-replaced-by-xpty0004"
     "internal record of 2026-12-11: spec:xpath-40#id-path-operator “Path Operator (/)”: `Error code XPTY0019 is replaced by XPTY0004.' [Issue 2624 PR 2627], which this engine raises; the case expects XPTY0019")
    (:xslt40 "context-item" ("context-item-911") :spec-correct "xpty0019-replaced-by-xpty0004"
     "internal record of 2026-12-11: spec:xpath-40#id-path-operator “Path Operator (/)”: `Error code XPTY0019 is replaced by XPTY0004.' [Issue 2624 PR 2627], which this engine raises; the case expects XPTY0019")
    (:xslt40 "error" ("error-XPTY0020a" "error-XPTY0020b") :spec-correct "xpty0020-replaced-by-xpty0004"
     "internal record of 2026-12-11: spec:xpath-40#id-axis-steps “Axis Steps”: `Error code XPTY0020 is replaced by XPTY0004.' [Issue 2624 PR 2627], which this engine raises; the case expects XPTY0020")
    (:xslt40 "analyze-string" ("analyze-string-085") :spec-correct "xpty0020-replaced-by-xpty0004"
     "internal record of 2026-12-11: spec:xpath-40#id-axis-steps “Axis Steps”: `Error code XPTY0020 is replaced by XPTY0004.' [Issue 2624 PR 2627], which this engine raises; the case expects XPTY0020")
    (:xslt40 "base-uri" ("base-uri-051a" "base-uri-051b") :spec-correct "trust-external-default-false-fodc0016"
     "internal record of 2026-12-11: an external entity read through fn:doc (-051a) and fn:document, which takes fn:doc's options (-051b); spec:fn-40#func-doc “fn:doc”: trust-external `Indicates whether processing the document may cause other external resources to be fetched (including, for example, external entities, an external DTD, …) Type: xs:boolean Default: fn:false()', and `A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true', which this engine raises; the case expects the entity read")
    (:xslt40 "catalog" ("catalog-004" "catalog-012") :spec-correct "trust-external-default-false-fodc0016"
     "internal record of 2026-12-11: a stylesheet read by document() whose external entity is refused; spec:fn-40#func-doc “fn:doc”: trust-external's `Default: fn:false()', and `A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true', which this engine raises; the case expects the entity read")
    (:xslt40 "docbook" ("docbook-001" "docbook-002") :spec-correct "trust-external-default-false-fodc0016"
     "internal record of 2026-12-11: a document whose external DTD (l10n.dtd) is refused; spec:fn-40#func-doc “fn:doc”: trust-external's `Default: fn:false()', and `A dynamic error is raised [err:FODC0016] if external resources are required (for example, external entities) that are not available because the trust-external option is not set to true', which this engine raises; the case expects the DTD read")
    (:xslt40 "evaluate" ("evaluate-015") :spec-correct "evaluate-untrusted-by-default"
     "internal record of 2026-12-11: xsl:evaluate without trusted=, `trusted? = { boolean }〔'no'〕' (spec:xslt-40#dynamic-xpath “Dynamic XPath Evaluation”); spec:xslt-40#incompatibilities “Incompatibilities with XSLT 3.0”: `The trusted attribute of xsl:evaluate is new in XSLT 4.0, and its default value is no. The target expression therefore has no access to external resources unless the stylesheet specifies trusted=\"yes\".', and under spec:xslt-40#evaluate-static-context “Static context for the target expression” its security-sensitive functions are sandboxed, so the function it calls, itself evaluating dynamically, is refused, XTDE3175, which this engine raises; the case expects the 3.0 result")
    (:xslt40 "si-fork" ("si-fork-814") :spec-correct "map-constructor-duplicate-key-xqdy0137"
     "internal record of 2026-12-11: spec:xpath-40#id-map-constructors “Map Constructors”: `If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137]', which this engine raises; XSLT 4.0 has no map-constructor rule of its own, and the case expects XSLT 3.0's XTDE3365")
    (:xslt40 "sx-MapExpr" ("sx-MapExpr-007") :spec-correct "map-constructor-duplicate-key-xqdy0137"
     "internal record of 2026-12-11: spec:xpath-40#id-map-constructors “Map Constructors”: `If two or more entries have the same key value then a dynamic error is raised [err:XQDY0137]', which this engine raises; XSLT 4.0 has no map-constructor rule of its own, and the case expects XSLT 3.0's XTDE3365")
    (:xslt40 "character-map" ("character-map-026") :spec-correct "adaptive-map-without-map-keyword"
     "internal record of 2026-12-11: spec:ser-40#adaptive-output “Adaptive Output Method”: `A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword, that is in the format {key:value, key:value, ...}', as this engine writes it; the case expects Serialization 3.1's map{…}")
    (:xslt40 "result-document" ("result-document-0304") :spec-correct "adaptive-map-without-map-keyword"
     "internal record of 2026-12-11: spec:ser-40#adaptive-output “Adaptive Output Method”: `A map item is serialized using the syntax of a [XPath 4.0] section MapConstructor without the optional map keyword, that is in the format {key:value, key:value, ...}', as this engine writes it; the case expects Serialization 3.1's map{…}")
    (:xslt40 "format-date-en" ("format-date-en-029") :spec-correct "year-zero-in-value-space"
     "internal record of 2026-12-11: spec:fn-40#date-time-duration-conformance “Limits and precision”: `In the 4.0 version of this specification, the value space includes values with year zero, and casting from xs:string accepts year zero in the lexical representation', so -0055 is the year 56 BC, as this engine formats it; the case expects XSD 1.0's reading, with no year zero")
    (:xslt40 "variable" ("variable-0120") :spec-correct "global-variable-in-own-scope-xtde0640"
     "internal record of 2026-12-11: spec:xslt-40#global-variables “Global Variables and Parameters”: `In XSLT 4.0, a global variable is in scope within its own definition', so $v in the select of the global variable $v that overrides an imported one refers to itself, a circularity, XTDE0640, which this engine raises; the case expects XPST0008, XSLT 3.0's reading, where a global variable is not in scope in its own declaration")
    (:xslt40 "function" ("function-1018") :spec-correct "xsl-sequence-as-attribute"
     "internal record of 2026-12-11: spec:xslt-40#constructing-sequences “The xsl:sequence Instruction”: `An as attribute is available on the xsl:sequence instruction' [Issue 46 PR 1306], so as=\"xs:integer\" is no XTSE0090 and 'banana' against it is XPTY0004, which this engine raises; the case expects XSLT 3.0's XTSE0090")
    ;; …and one whose 4.0 reading is partly the suite's lag and partly a gap
    (:xslt40 "match" ("match-286") :spec-correct "pattern-constants-and-chained-calls"
     "internal record of 2026-12-11: of match-286.txt's invalid patterns, six compile under reading D, each valid in XSLT 4.0 — spec:xslt-40#node-patterns “XNode Patterns”: `ArgumentP ::= VarRefXP | ConstantXP' (key('k', -1), key('k', true()), doc(true())); `If two functions are called, for example doc('a.xml')/id('abc'), it is no longer necessary to put the second call in parentheses' ($v/id('aa'), doc('a.xml')/id('x')); the empty map pattern {} — and the case keeps the 3.0 expectation that every line is refused. The seventh line that compiled before internal record of 2026-12-11's e-fix, key('k', `a`), is XTSE0340 since (a string template is no Constant)")
    (:xslt40 "package" ("package-021err") :spec-correct "any-of-several-errors"
     "spec:xslt-40#errors “Error Handling”: `It is implementation-dependent which of the several errors is raised'")
    (:xslt40 "expose" ("expose-927") :corpus "suite-inconsistent-names-wildcard"
     "the XSLT 3.0 twin's: the suite is inconsistent with strip-space-002")
    ;; evaluate-048 and error-1160a left with their XSLT 3.0 twins (internal record of 2026-11-27)
    (:xslt40 "merge" ("merge-077") :decided-scope "merge-077-xtde2220"
     "the XSLT 3.0 twin's, decided by David, 2026-10-06")
    ;; docbook-001 left with its XSLT 3.0 twin (internal record of 2026-11-29, decision of 2026-11-29)
    (:xslt40 "load-xquery-module" ("load-xquery-module-001") :spec-correct "foqm0002"
     "spec:fn-40#func-load-xquery-module “fn:load-xquery-module”: `If the implementation is not able to find a library module with the specified target namespace, an error is raised [err:FOQM0002]'")
    ;; the twins that stay gaps, under their 3.0 twin's named cause
    (:xslt40 "strip-space" ("strip-space-009") :gap "strip-space-under-assertion"
     "the XSLT 3.0 twin's (internal record of 2026-12-10): the letter strips, the simple-content rule's purpose points the other way — kind (e), for David")
    (:xslt40 "sf-reverse" ("sf-reverse-001") :spec-correct "path-operator-document-order"
     "the XSLT 3.0 twin's (internal record of 2026-12-10, decision of 2026-12-09): spec:xpath-40#id-path-operator says `The resulting GNode sequence is returned in document order'")
    (:xslt40 "si-fork" ("si-fork-953") :gap "missing-xtse3430"
     "the XSLT 3.0 twin's: a missing XTSE3430 (XSLT 3.0 §19.10)")
    ;; internal record of 2026-10-29 S8: its assertions are not of its stylesheet
    (:xslt40 "format-number" ("format-number-071") :corpus "assertions-not-of-stylesheet"
     "the case asserts /root/format1 and /root/format2, and format-number-071.xsl writes text (xsl:output method=\"text\") with no root element: no processor can pass it")
    ;; ---- internal record of 2026-11-29 (decision of 2026-11-28): xslt40-30-band's cases that declare
    ;; spec XSLT20 XSLT30, failing at XSLT 3.0 (test/xslt40-30-band.sexp),
    ;; each read with its stylesheet. Thirteen ran a version="4.0"
    ;; stylesheet, which a 3.0 processor processes forwards compatibly
    ;; (XSLT 3.0 §3.10, Forwards Compatible Processing): since internal record of 2026-12-01
    ;; (decision of 2026-11-29) the engine's 3.0 level does, eleven pass, and two
    ;; take XSLT 3.0's reading with a code the spec text gives where the
    ;; case expects another
    (:xslt40 "type-alias" ("type-alias-001b") :spec-correct "undeclared-type-name-xpst0051"
     "internal record of 2026-12-01: processed forwards compatibly at XSLT 3.0, xsl:item-type is an unknown declaration, ignored (XSLT 3.0 §3.10, Forwards Compatible Processing), so as=\"cx:complex\" names no type: XPath 3.1 §2.5.4 (SequenceType Syntax), `It is a static error if the expanded QName for an AtomicOrUnionType in a SequenceType is not defined in the in-scope schema types as a generalized atomic type', XPST0051, which this engine raises; the case expects XPST0003, and the stylesheet holds no XPath 3.1 syntax error")
    (:xslt40 "variable" ("variable-4901a") :spec-correct "global-self-reference-xpst0008"
     "internal record of 2026-12-01: processed forwards compatibly at XSLT 3.0, $v is referenced within its own declaration, where XSLT 3.0 §9.9 (Scope of Variables) makes it invisible — `A global variable binding element is visible everywhere in the containing package (including other stylesheet modules) except within the xsl:variable or xsl:param element itself' — so the reference is to an undeclared variable, XPST0008, which this engine raises and the XSLT 3.0 suite's variable-0118 expects; the case expects the circularity XTDE0640")
    ;; internal record of 2026-11-29's include-0904a and -0905a (a diamond include at XSLT 3.0)
    ;; pass since internal record of 2026-12-15: XTSE0630 compares bindings across documents
    ;; internal record of 2026-12-15's next-match-025a, -026a, conflict-resolution-1901a and
    ;; match-247 (classed here spec-correct under the union pattern's least
    ;; priority) pass since internal record of 2026-12-15 under the greatest, David's decision of
    ;; 2026-12-15: text and corpus in dispute, +UNION-PRIORITY-IN-DISPUTE-BOOKINGS+
    )
  "Cases classed BY HAND from their own written reasons: (CORPUS SET CASES
   CLASS CAUSE WHY). CASES is a list of case names; :ALL, every booked case
   of the set; :REST, every booked case of the set no other row or named
   table classes. CAUSE :UNEXPLAINED is the set's own generated cause
   (UNEXPLAINED-CAUSE). WHY quotes or paraphrases the entry's reason.")

(defparameter +optional-extension-sets+
  '((:xquery-update "qt4" "upd/")
    (:expath-binary "qt4" "bin/")
    (:expath-file "qt4" "file/"))
  "Corpus sets whose every case needs an OPTIONAL extension, (KEY CORPUS
   SET-PREFIX): the QT4 upd/ sets need the XQuery Update Facility
   (cl-xml-vocabularies/xquery-update; their XQUpdate feature dependency),
   the bin/ and file/ sets EXPath Binary and File (cl-xml-vocabularies/
   expath-binary, /expath-file; intel-ex E4).
   The lower limit's CORE figure leaves them out and the gate prints the
   figure with them beside it (REPORT-LOWER-LIMIT, tools/verify-everything.lisp;
   2026-10-23).")

(defun optional-extension-case-p (corpus set)
  "Does a case of SET in CORPUS (the outcome rows' strings) need an optional
   extension (+OPTIONAL-EXTENSION-SETS+)? Its key, or NIL."
  (loop for (key c prefix) in +optional-extension-sets+
        when (and (equal corpus c) set (eql 0 (search prefix set)))
          return key))

(defparameter +family-reason-causes+
  '(;; the XQuery Update Facility's row left 2026-10-23: its sets are
    ;; measured with the facility on (+QT4-OPTIONAL-EXTENSIONS+).
    ;; The EXPath rows left 2026-10-24 (intel-e40 X3): with the modules'
    ;; 4.0 drafts built and run as their defaults (X1, X2) nothing of
    ;; either draft is missing, GATE-40-REASON no longer writes a family
    ;; line for bin/ or file/, and what those sets book is classed by name
    ;; — +EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+ (spec-correct),
    ;; +EXPATH-FILE-40-FALLBACK-ARITY-BOOKINGS+ (corpus) and the sandbox's
    ;; hand row (+BOOKED-CASE-CAUSES+, decided scope). Their reasons,
    ;; +GATE-40-EXPATH-BINARY-REASON+ and +GATE-40-EXPATH-FILE-REASON+
    ;; (intel-ex E4), went with them.
    )
  "A gate-40 row whose reason names a whole specification family
   (GATE-40-REASON's family lines): every case of it shares the family's
   cause. Empty since 2026-10-24: no family is unimplemented wholesale.")

(defparameter +skip-reason-causes+
  '(;; QT3 / QT4: QT3-CASE-APPLICABILITY's and QT3-UNMET-DEPENDENCY's keywords
    (:kept-out :decided-scope "kept-out")
    (:other-xquery-version :decided-scope "other-spec-version")
    (:other-xpath-version :decided-scope "other-spec-version")
    ;; an XQUF token naming no version the engine builds (internal record of 2026-11-15 D1:
    ;; upd/TransformExpressions' one `XQUF10' case, restricted to 1.0)
    (:other-update-facility-version :decided-scope "other-spec-version")
    (:xml-version :decided-scope "other-spec-version")
    (:dependency-satisfied :decided-scope "case-for-processor-without-feature")
    (:unsupported-feature :decided-scope "unsupported-feature-declined")
    ;; a case needing an optional extension system that is not loaded
    ;; (+QT3-OPTIONAL-EXTENSION-FEATURES+, intel-ex E4)
    (:optional-extension-not-loaded :decided-scope "optional-extension/not-loaded")
    ;; a case retrieving a body no suite ships, skipped by name under the
    ;; network mock (NETWORK-MOCK-UNSHIPPED; internal record of 2026-11-27, decision of 2026-11-27):
    ;; :remote-http-declined, every remote_http case, until then
    (:network-body-unshipped :environment "no-network")
    ;; an OPTIONAL extension the case needs is not loaded (the XQuery Update
    ;; Facility, cl-xml-vocabularies/xquery-update): out of the core figure
    (:optional-extension-not-loaded :decided-scope "optional-extension")
    ;; the facility's implementation-defined choices (XQUF 3.0 appendix B):
    ;; fn:put's node kinds (:revalidation-mode-not-supported retired by
    ;; internal record of 2026-11-23: every revalidation mode is supported)
    (:put-node-kind-not-supported :spec-correct "implementation-defined-choice")
    ;; :default-language left with its decline (internal record of 2026-11-09 S2, 2026-11-09):
    ;; the QT3 driver binds the case's default language
    ;; a case pinned to an XSD version other than 1.1, the only one this
    ;; engine implements (QT3-CASE-APPLICABILITY): `xsd11-regex' until
    ;; internal record of 2026-11-12 (decision of 2026-11-12, 2026-11-12) — the skips are XSD 1.0's, not
    ;; only its regex grammar's (substitution-*, misc/Subtyping, …). Their
    ;; own counted category since internal record of 2026-11-23 (decision of 2026-11-23, 2026-11-23):
    ;; another processor's (XSD 1.0) case, still skipped, every one named in
    ;; +ANOTHER-PROCESSORS-CASES+; `xsd-version-1.0-only' until then
    (:xsd-version :spec-correct "another-processors-case/xsd-1.0")
    (:unicode-version :environment "unicode-version")
    ;; an installable Unicode version whose pack this host has not built
    ;; (tools/ucd-tables.sh pack; internal record of 2026-12-08 slice 3): the gate hosts build
    ;; every one, so there the case runs
    (:unicode-pack-absent :environment "unicode-pack-absent")
    ;; a case that expects another answer than the Unicode version it names
    ;; gives (+QT3-UNICODE-VERSION-CONTRADICTED+): QT3's two, corrected in
    ;; QT4, where they run; a gap, case-mapping-unversioned, in both until
    ;; internal record of 2026-12-04
    (:unicode-version-contradicted :corpus "unicode-version-contradicted")
    (:unsupported-normalization-form :gap "fully-normalized")
    ;; an XQuery-only case in a set whose XQuery band the main pass does not
    ;; run (*QT3-XQUERY-BAND-SETS*): a ROUTE, not a decline — every such case
    ;; is run in the same gate by qt3-xquery-band-booked or qt3-misc-band
    ;; (internal record of 2026-11-27 F2: 3,668 of 3,668 at internal record of 2026-11-28's base). `xquery-band-
    ;; not-gated' until internal record of 2026-11-28 (decision of 2026-11-27), which read as a decline;
    ;; route/ causes are declared :route in data/declined-features.sexp
    (:xquery-only :decided-scope "route/xquery-band")
    ;; …and a case of an XQuery-only SET (its spec dependency at set level,
    ;; QT3-SET-XQUERY-ONLY-P) that the XPath parser refused there: the same
    ;; route, recorded since internal record of 2026-11-27 (decision of 2026-11-27; 1,172 at i332)
    (:xquery-only-set :decided-scope "route/xquery-band")
    ;; a 3.1-only QT4 case that is a QT3 case too, which qt4-31-band skips
    ;; because a QT3 band runs it in the same gate (test/qt4-31-band-
    ;; twins.sexp; internal record of 2026-11-28, decision of 2026-11-27: counted once, by QT3)
    (:qt3-twin :decided-scope "route/qt3-bands")
    ;; the driver's own (afl-tog T1)
    (:no-query :corpus "case-without-query")
    (:assertion :gap :per-set)
    (:parse :gap :per-set)
    (:translation :gap :per-set)
    ;; XSLT 3.0 / 4.0: TEST-DEPENDENCIES-OK-P's texts, by prefix
    ;; `requires assertions disabled' and `requires document() failures
    ;; ignored' left with their skips (internal record of 2026-11-09 S2, 2026-11-09): the
    ;; driver binds the engine's switch for assert-007 and its option for
    ;; error-FODC0002a-ignore
    ;; a set the occasional Unicode tier runs (+UNICODE-VERSION-SETS+'s
    ;; :expensive row: unicode-90's 1,460 cases; regex-classes' 120 run in
    ;; the gate since internal record of 2026-11-13) is
    ;; skipped by the gate for its COST, a decision, not because the version
    ;; is not shipped (internal record of 2026-11-09, review H6: both were :environment); the
    ;; tier's dated outcome is data/unicode-tier2-outcome.sexp
    ("occasional tier only" :decided-scope "unicode-tier-2-cost")
    ;; the XSLT twin of :network-body-unshipped (%RUN-TEST-CASE-BODY; internal record of 2026-11-27)
    ("network body unshipped: " :environment "no-network")
    ("unicode-version=" :environment "unicode-version")
    ("unicode-pack=" :environment "unicode-pack-absent")
    ("year_component_values=" :spec-correct "implementation-defined-choice")
    ("default_html_version=" :spec-correct "implementation-defined-choice")
    ("package_version_resolution=" :spec-correct "implementation-defined-choice")
    ("unimplemented: " :gap :per-set)
    ("feature=fn-transform-XSLT" :gap "fn-transform-xslt-feature")
    ;; an optional extension system the case declares is not loaded
    ;; (XSLT-OPTIONAL-EXTENSION-NOT-LOADED-P; internal record of 2026-10-29 S7), as QT3's
    ;; :optional-extension-not-loaded
    ("optional extension not loaded: " :decided-scope "optional-extension/not-loaded")
    ;; a case for a processor WITHOUT schema awareness or XSD 1.1, which this
    ;; engine claims (is-schema-aware `yes'): another processor's case, the
    ;; driver's skip spec-correct (internal record of 2026-11-23, decision of 2026-11-23, 2026-11-23;
    ;; decided-scope case-for-processor-without-feature until then)
    ("feature=schema_aware satisfied=NIL" :spec-correct "another-processors-case")
    ("feature=XSD_1.1 satisfied=NIL" :spec-correct "another-processors-case")
    ("feature=" :decided-scope "case-for-processor-without-feature")
    ("spec=" :decided-scope "other-spec-version")
    ;; the W3C statechart IRP suite's skips, recorded with the reason its
    ;; driver prints since internal record of 2026-12-01 (decision of 2026-11-29): a test the IRP marks
    ;; manual, one written for another data model, one needing the optional
    ;; Basic HTTP I/O processor, and one whose expression the suite's own
    ;; confXPath.xsl writes wrongly
    ("manual" :decided-scope "manual-test")
    ("written for the ECMAScript data model" :decided-scope "other-data-model")
    ("uses <script>, which the XPath data model has not" :decided-scope "other-data-model")
    ("uses the Basic HTTP Event I/O Processor" :decided-scope "optional-io-processor")
    ("confXPath.xsl " :corpus "suite-conf-xpath-expression"))
  "Why a case was skipped or refused, as the drivers record it (T1), each
   (REASON CLASS CAUSE): a keyword matches itself, a string matches as a
   PREFIX, first row wins (so the one declined XSLT feature precedes the
   `feature=' row, which is otherwise a case written for a processor
   WITHOUT a feature this one has). CAUSE :PER-SET is one cause per corpus
   set (a refusal names no feature).")

;; internal record of 2026-11-23 (decisions of 2026-11-23 and 2026-11-23, 2026-11-23): every case skipped as
;; ANOTHER PROCESSOR'S, by name, as the base 35ae74ad recorded them. The QT
;; drivers' :dependency-satisfied is shared by every satisfied="false"
;; dependency this engine meets (69 QT cases at the base), so the eight whose
;; feature is a schema feature are classed here, by name (CASE-CAUSE); the
;; XSLT twins and the XSD 1.0 pins are classed by their reason's row of
;; +SKIP-REASON-CAUSES+ and pinned here. ANOTHER-PROCESSORS-FINDINGS is red,
;; naming the case, for one CASE-CAUSE does not class into its category.
;; Run anyway with the driver told the engine lacks the feature (internal record of 2026-11-23's
;; lift L5, re-run by internal record of 2026-11-23 S1), 21 of the 62 twins pass:
;; fn-doc-available-40-070 (qt4), and in each of xslt30 and xslt40
;; strip-type-annotations-023/-024/-025, validation-0102b/-0103b/-0105b/
;; -0106a, built-in-templates-0301, error-1660b and error-1660c.
(defparameter +another-processors-cases+
  '(("another-processors-case" :qt3 "prod/DirElemContent.xml" :dependency-satisfied
     ("K2-DirectConElemContent-35b"))
    ("another-processors-case" :qt3 "prod/VarDecl.external.xml" :dependency-satisfied
     ("K2-ExternalVariablesWith-22a"))
    ("another-processors-case" :qt4 "fn/doc-available.xml" :dependency-satisfied
     ("fn-doc-available-40-070"))
    ("another-processors-case" :qt4 "fn/json-to-xml.xml" :dependency-satisfied
     ("fn-json-to-xml-739"))
    ("another-processors-case" :qt4 "fn/system-properties.xml" :dependency-satisfied
     ("fn-system-properties-accepts-typed-data-false" "fn-system-properties-schema-aware-false"))
    ("another-processors-case" :qt4 "prod/DirElemContent.xml" :dependency-satisfied
     ("K2-DirectConElemContent-35b"))
    ("another-processors-case" :qt4 "prod/VarDecl.external.xml" :dependency-satisfied
     ("K2-ExternalVariablesWith-22a"))
    ;; internal record of 2026-11-23 (decision of 2026-11-23): revalidation `skip' satisfied="false", a
    ;; case for a processor without the skip mode, which this engine supports
    ;; (READ-REVALIDATION-DECLARATION; XQUF 3.0 §3.1 leaves the modes
    ;; implementation-defined)
    ("another-processors-case" :qt4 "upd/RevalidationDeclarationSkipUnsupported.xml" :dependency-satisfied
     ("revalidation-declaration-05-fail"))
    ;; internal record of 2026-11-24 (decision of 2026-11-24): its strict and lax twins, revalidation
    ;; `strict' and `lax' satisfied="false", cases for a processor without
    ;; those modes, which this engine supports since internal record of 2026-11-23
    ("another-processors-case" :qt4 "upd/RevalidationDeclarationStrictUnsupported.xml" :dependency-satisfied
     ("revalidation-declaration-01-fail"))
    ("another-processors-case" :qt4 "upd/RevalidationDeclarationLaxUnsupported.xml" :dependency-satisfied
     ("revalidation-declaration-03-fail"))
    ("another-processors-case" :xslt30 "built-in-templates" "feature=schema_aware satisfied=NIL"
     ("built-in-templates-0301"))
    ("another-processors-case" :xslt30 "error" "feature=schema_aware satisfied=NIL"
     ("error-1535b" "error-1650a" "error-1660a" "error-1660b" "error-1660c" "error-1660d" "error-1660e" "error-1665a" "error-3245a"))
    ("another-processors-case" :xslt30 "import-schema" "feature=schema_aware satisfied=NIL"
     ("import-schema-191"))
    ("another-processors-case" :xslt30 "json-to-xml" "feature=schema_aware satisfied=NIL"
     ("json-to-xml-typed-010"))
    ("another-processors-case" :xslt30 "strip-type-annotations" "feature=schema_aware satisfied=NIL"
     ("strip-type-annotations-023" "strip-type-annotations-024" "strip-type-annotations-025"))
    ("another-processors-case" :xslt30 "type" "feature=schema_aware satisfied=NIL"
     ("type-0303"))
    ("another-processors-case" :xslt30 "validation" "feature=schema_aware satisfied=NIL"
     ("validation-0101" "validation-0102b" "validation-0103b" "validation-0104" "validation-0105b" "validation-0106a"))
    ("another-processors-case" :xslt40 "built-in-templates" "feature=schema_aware satisfied=NIL"
     ("built-in-templates-0301"))
    ("another-processors-case" :xslt40 "error" "feature=schema_aware satisfied=NIL"
     ("error-1535b" "error-1650a" "error-1660a" "error-1660b" "error-1660c" "error-1660d" "error-1660e" "error-1665a" "error-3245a"))
    ("another-processors-case" :xslt40 "import-schema" "feature=schema_aware satisfied=NIL"
     ("import-schema-191"))
    ("another-processors-case" :xslt40 "json-to-xml" "feature=schema_aware satisfied=NIL"
     ("json-to-xml-typed-010"))
    ("another-processors-case" :xslt40 "strip-type-annotations" "feature=schema_aware satisfied=NIL"
     ("strip-type-annotations-023" "strip-type-annotations-024" "strip-type-annotations-025"))
    ("another-processors-case" :xslt40 "type" "feature=schema_aware satisfied=NIL"
     ("type-0303"))
    ("another-processors-case" :xslt40 "validation" "feature=schema_aware satisfied=NIL"
     ("validation-0101" "validation-0102b" "validation-0103b" "validation-0104" "validation-0105b" "validation-0106a"))
    ("another-processors-case" :xslt30 "error" "feature=XSD_1.1 satisfied=NIL"
     ("error-0905a"))
    ("another-processors-case" :xslt30 "regex-syntax" "feature=XSD_1.1 satisfied=NIL"
     ("regex-syntax-0056" "regex-syntax-0086" "regex-syntax-0102"))
    ("another-processors-case" :xslt30 "type-available" "feature=XSD_1.1 satisfied=NIL"
     ("type-available-0151"))
    ("another-processors-case" :xslt40 "error" "feature=XSD_1.1 satisfied=NIL"
     ("error-0905a"))
    ("another-processors-case" :xslt40 "regex-syntax" "feature=XSD_1.1 satisfied=NIL"
     ("regex-syntax-0056" "regex-syntax-0086" "regex-syntax-0102"))
    ("another-processors-case" :xslt40 "type-available" "feature=XSD_1.1 satisfied=NIL"
     ("type-available-0151"))
    ("another-processors-case/xsd-1.0" :qt3 "fn/codepoints-to-string.xml" :xsd-version
     ("cbcl-codepoints-to-string-002" "cbcl-codepoints-to-string-003" "cbcl-codepoints-to-string-004"))
    ("another-processors-case/xsd-1.0" :qt3 "fn/matches.re.xml" :xsd-version
     ("re00056" "re00086" "re00102a"))
    ("another-processors-case/xsd-1.0" :qt3 "fn/matches.xml" :xsd-version
     ("K2-MatchesFunc-16a"))
    ("another-processors-case/xsd-1.0" :qt3 "prod/CastExpr.derived.xml" :xsd-version
     ("cbcl-cast-gYear-002" "cbcl-cast-gYear-003" "cbcl-cast-gYearMonth-003"))
    ("another-processors-case/xsd-1.0" :qt3 "prod/CastExpr.xml" :xsd-version
     ("K2-SeqExprCast-210" "K2-SeqExprCast-231" "K2-SeqExprCast-232" "K2-SeqExprCast-422" "K2-SeqExprCast-423" "K2-SeqExprCast-424" "K2-SeqExprCast-505"))
    ("another-processors-case/xsd-1.0" :qt3 "prod/CastableExpr.xml" :xsd-version
     ;; CastableAs653 and 654 since internal record of 2026-12-04, by QT3-DRIVER's
     ;; +QT3-XSD-10-UNDECLARED+: their xsd-version 1.0 is QT4's
     ("CastableAs653" "CastableAs654" "K2-SeqExprCastable-6" "K2-SeqExprCastable-7"))
    ("another-processors-case/xsd-1.0" :qt3 "prod/SchemaImport.xml" :xsd-version
     ("substitution-001" "substitution-002" "substitution-003" "substitution-004" "substitution-005" "substitution-006" "substitution-007" "substitution-008" "substitution-009" "substitution-010" "substitution-011" "substitution-030" "substitution-031" "substitution-032"))
    ("another-processors-case/xsd-1.0" :qt3 "xs/double.xml" :xsd-version
     ("xs-double-004" "xs-double-005"))
    ("another-processors-case/xsd-1.0" :qt3 "xs/float.xml" :xsd-version
     ("xs-float-004"))
    ("another-processors-case/xsd-1.0" :qt4 "fn/matches.re.xml" :xsd-version
     ("re00056" "re00086" "re00102a"))
    ("another-processors-case/xsd-1.0" :qt4 "fn/matches.xml" :xsd-version
     ("K2-MatchesFunc-16a"))
    ("another-processors-case/xsd-1.0" :qt4 "fn/system-properties.xml" :xsd-version
     ("fn-system-properties-0021" "system-properties-002"))
    ("another-processors-case/xsd-1.0" :qt4 "misc/Subtyping.xml" :xsd-version
     ("subtyping-301" "subtyping-302" "subtyping-303" "subtyping-304" "subtyping-305" "subtyping-306" "subtyping-307" "subtyping-308" "subtyping-309" "subtyping-310" "subtyping-311" "subtyping-320" "subtyping-321" "subtyping-322" "subtyping-323" "subtyping-324" "subtyping-325" "subtyping-326" "subtyping-327" "subtyping-328" "subtyping-329" "subtyping-330" "subtyping-331" "subtyping-332" "subtyping-333" "subtyping-334" "subtyping-335" "subtyping-340" "subtyping-341" "subtyping-342" "subtyping-343" "subtyping-344" "subtyping-345" "subtyping-346" "subtyping-347" "subtyping-350" "subtyping-351" "subtyping-352" "subtyping-353" "subtyping-354" "subtyping-355"))
    ("another-processors-case/xsd-1.0" :qt4 "prod/CastExpr.derived.xml" :xsd-version
     ("cbcl-cast-gYear-002" "cbcl-cast-gYearMonth-003"))
    ("another-processors-case/xsd-1.0" :qt4 "prod/CastExpr.xml" :xsd-version
     ("K2-SeqExprCast-210" "K2-SeqExprCast-231" "K2-SeqExprCast-232"))
    ("another-processors-case/xsd-1.0" :qt4 "prod/SchemaImport.xml" :xsd-version
     ("substitution-001" "substitution-002" "substitution-003" "substitution-004" "substitution-005" "substitution-006" "substitution-007" "substitution-008" "substitution-009" "substitution-010" "substitution-011" "substitution-030" "substitution-031" "substitution-032" "substitution-033"))
    ("another-processors-case/xsd-1.0" :qt4 "xs/double.xml" :xsd-version
     ("xs-double-004"))
    ("another-processors-case/xsd-1.0" :qt4 "xs/float.xml" :xsd-version
     ("xs-float-004")))
  "Every case skipped as another processor's, each row (CAUSE CORPUS SET
   REASON CASES), REASON the driver's skip reason: CAUSE
   `another-processors-case' for a case written for a processor WITHOUT a
   feature this engine claims (schema awareness, XSD 1.1; decision of 2026-11-23;
   the revalidation mode skip, decision of 2026-11-23; strict and lax, decision
   822),
   `another-processors-case/xsd-1.0' for one pinned to XSD 1.0 (decision
   771). Both class :SPEC-CORRECT. A :DEPENDENCY-SATISFIED row is read by
   CASE-CAUSE; every row is a pin (ANOTHER-PROCESSORS-FINDINGS).")

(defparameter +feature-causes+
  '((:qt3 "staticTyping" :decided-scope "static-typing-not-claimed")
    ;; internal record of 2026-11-15 D2, David's decision of 2026-11-09: Full Text is not claimed
    (:qt3 "fullText" :decided-scope "full-text-not-claimed")
    (:xslt30 "fn-transform-XSLT" :gap "fn-transform-xslt-feature"))
  "Every feature a driver declines (*QT3-UNSUPPORTED-FEATURES*, the XSLT
   driver's *UNSUPPORTED-FEATURES*), classed: staticTyping is optional
   (XPath 3.1 §4.1) and not claimed, docs/static-typing-scope.md option A;
   fn-transform-XSLT carries no written reason — ambiguous.")

(defparameter +table-causes+
  '(("*QT3-XPATH-ROUTE-UNJUDGED*" :decided-scope "xquery-only-set")
    ("+QT3-XQUERYX-CONVERSIONS-NOT-THE-ORACLE+" :corpus "xqueryx-conversion-defect")
    ("*XSLT30-MEMBERSHIP-VERDICTS*" :spec-correct "membership-verdict")
    ("*QT3-KNOWN-CODE-MISMATCH-SKIPS*" :gap "qt3-ledger-code-mismatch")
    ("*QT3-KNOWN-ASSERT-TYPE-FAILURES*" :gap "qt3-ledger-assert-type")
    ("*QT3-KNOWN-ASSERT-FAILURES*" :gap "qt3-ledger-assert")
    ("*QT3-KNOWN-EXPECTED-ERROR-SKIPS*" :gap "qt3-ledger-expected-error"))
  "Tables whose every row shares one class: (SYMBOL-NAME CLASS CAUSE). The
   four QT3 ledgers are empty (2026-10-22); a row added to one is a gap by
   the ledger's own definition.")

(defparameter +ambiguous-for-david+
  '("feature=fn-transform-XSLT, declined by the XSLT driver with no written reason"
    ;; internal record of 2026-12-10 (decision of 2026-12-09): use-when-4001 passes, xml-to-json-065 and
    ;; sf-reverse-001 are booked spec-correct; two remain, each a question
    ;; static-027 out at internal record of 2026-12-10: David answered (decision of 2026-12-10, follow
    ;; the letter and the suite), and it passes
    "strip-space-009: the letter strips, the simple-content rule's purpose points the other way — kind (e), for David (internal record of 2026-12-10)"
    "every generated `N failing when booked' row: symptoms, not a decision — one cause per set"
    ":xquery-only skips (2,363 in a QT3 gate) are classed :DECIDED-SCOPE as the gate's own choice of band sets, not :GAP — a judgment call; the complement pass measures the cases")
  "The entries classed :GAP only because their reason does not decide —
   REPORT.md lists them for David.")

;;; ------------------------------------------------------------------
;;; Resolving one entry

(defun unexplained-cause (corpus set &optional (kind "unexplained"))
  "The per-set cause of booked failures whose reason names only symptoms:
   KIND/CORPUS/SET. One per set is a LOWER bound on distinct causes — two
   sets sharing a missing function count twice only if each is unexplained."
  (format nil "~a/~(~a~)/~a" kind corpus set))

(defvar *cause-tables-cache* nil
  "(KEY . TABLES): the hash tables CAUSE-TABLES built, KEY being the source
   tables themselves, so a redefinition rebuilds them.")

(defun %table-value (name)
  (let ((s (find-symbol name :cl-xml-vocabularies/test)))
    (and s (boundp s) (symbol-value s))))

(defun gate-40-rows (corpus)
  "The rows of the 4.0 booking file for CORPUS (:qt4 / :xslt40), read as
   GATE-40 reads it, or NIL."
  (let ((path (asdf:system-relative-pathname
               :cl-xml-vocabularies
               (ecase corpus (:qt4 "test/qt4-gate.sexp") (:xslt40 "test/xslt40-gate.sexp")))))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (let ((*package* (find-package :cl-xml-vocabularies/test)) (*read-eval* nil))
          (getf (read in) :sets))))))

(defun cause-tables ()
  "Hash tables over the cause sources: :named (SET . CASE) -> (CLASS CAUSE)
   from the named booking tables, :rows (CORPUS . SET) -> gate-40 row.
   Rebuilt when a source table is redefined."
  (let ((key (list +named-booking-causes+
                   (mapcar (lambda (row) (%table-value (first row))) +named-booking-causes+))))
    (if (and *cause-tables-cache* (equal (car *cause-tables-cache*) key))
        (cdr *cause-tables-cache*)
        (let ((named (make-hash-table :test 'equal))
              (rows (make-hash-table :test 'equal)))
          ;; an :in-dispute table's cases pass; a failure of one is a gap
          (loop for (name class cause) in +named-booking-causes+
                unless (eq class :in-dispute)
                do (dolist (row (%table-value name))
                     (when (and (consp row) (stringp (first row)) (stringp (second row)))
                       (setf (gethash (cons (first row) (second row)) named)
                             (list class cause)))))
          (dolist (corpus '(:qt4 :xslt40))
            (dolist (row (gate-40-rows corpus))
              (setf (gethash (cons corpus (first row)) rows) row)))
          (cdr (setf *cause-tables-cache* (cons key (list :named named :rows rows))))))))

(defun %corpus-key (corpus)
  (if (keywordp corpus) corpus (intern (string-upcase corpus) :keyword)))

(defun %row-booked-cases (row)
  (append (getf (rest row) :fail) (getf (rest row) :unstable)))

(defun %hand-cause (corpus set case)
  "The +BOOKED-CASE-CAUSES+ row classing CASE, as (CLASS CAUSE), or NIL. A
   :REST row applies when no explicit row and no named table classes CASE."
  (flet ((cause-of (row)
           (destructuring-bind (c s cases class cause &optional why) row
             (declare (ignore c s cases why))
             (list class (if (eq cause :unexplained) (unexplained-cause corpus set) cause)))))
    (let ((rows (remove-if-not (lambda (row) (and (eq (first row) corpus) (string= (second row) set)))
                               +booked-case-causes+)))
      (or (let ((hit (find-if (lambda (row) (let ((cases (third row)))
                                              (or (eq cases :all)
                                                  (and (listp cases) (member case cases :test #'string=)))))
                              rows)))
            (and hit (cause-of hit)))
          (let ((rest (find :rest rows :key #'third)))
            (and rest
                 (not (gethash (cons set case) (getf (cause-tables) :named)))
                 (cause-of rest)))))))

(defun %skip-cause (corpus set reason)
  "(CLASS CAUSE) for a skip or refusal REASON, or NIL when no row of
   +SKIP-REASON-CAUSES+ matches."
  (let ((row (find-if (lambda (row)
                        (let ((key (first row)))
                          (if (keywordp key)
                              (eq key reason)
                              (and (stringp reason)
                                   (eql 0 (search key reason))))))
                      +skip-reason-causes+)))
    (when row
      (list (second row)
            (if (eq (third row) :per-set)
                (unexplained-cause corpus set
                                   (format nil "~(~a~)" (if (keywordp reason) reason "unimplemented")))
                (third row))))))

(defun %another-processors-cause (corpus set case reason)
  "(CLASS CAUSE) for a :DEPENDENCY-SATISFIED skip of a case
   +ANOTHER-PROCESSORS-CASES+ names (the QT schema twins, decision of 2026-11-23), or
   NIL: the keyword is shared by every satisfied=\"false\" dependency the
   engine meets, so only the named cases leave its row."
  (when (eq reason :dependency-satisfied)
    (let ((row (find-if (lambda (row)
                          (destructuring-bind (cause c s r cases) row
                            (declare (ignore cause))
                            (and (eq c corpus) (eq r reason) (string= s set)
                                 (member case cases :test #'string=))))
                        +another-processors-cases+)))
      (and row (list :spec-correct (first row))))))

(defun another-processors-findings ()
  "Every case +ANOTHER-PROCESSORS-CASES+ names that CASE-CAUSE, given its
   row's skip reason, does not class :SPEC-CORRECT under its row's cause, as
   strings naming it; second value the cases checked; third the count per
   cause and corpus, ((CAUSE CORPUS N) …) (internal record of 2026-11-23)."
  (let ((findings '()) (checked 0) (counts '()))
    (loop for (cause corpus set reason cases) in +another-processors-cases+
          do (dolist (case cases)
               (incf checked)
               (let ((cell (find-if (lambda (c) (and (string= (first c) cause) (eq (second c) corpus)))
                                    counts)))
                 (if cell (incf (third cell)) (push (list cause corpus 1) counts)))
               (multiple-value-bind (class got) (case-cause corpus set case :skipped reason)
                 (unless (and (eq class :spec-correct) (equal got cause))
                   (push (format nil "~(~a~) ~a ~a: another processor's case skipped ~s, classed ~(~a~) ~a, not spec-correct ~a (internal record of 2026-11-23)"
                                 corpus set case reason class got cause)
                         findings)))))
    (values (nreverse findings) checked (nreverse counts))))

(defun case-cause (corpus set case outcome &optional reason)
  "(values CLASS CAUSE) for one case's OUTCOME in CORPUS (a keyword or its
   name) and SET, REASON being its skip or refusal reason; NIL for a pass,
   and NIL for an entry nothing classes — which CAUSE-CLASS-FINDINGS and the
   gate's observer report as UNCLASSED. See the file header for the order."
  (let ((corpus (%corpus-key corpus)))
    (destructuring-bind (&optional class cause)
        (case outcome
          (:pass nil)
          ((:skipped :refused :excluded)
           ;; …and a case skipped because its assertion cannot be evaluated,
           ;; which may be the assertion's own fault (internal record of 2026-12-04)
           (or (and (or (eq outcome :excluded) (eq reason :assertion))
                    (%hand-cause corpus set case))
               (%another-processors-cause corpus set case reason)
               (%skip-cause corpus set reason)))
          (t
           (or (%hand-cause corpus set case)
               (and (member corpus '(:qt4 :xslt40))
                    (gethash (cons set case) (getf (cause-tables) :named)))
               (let ((row (and (member corpus '(:qt4 :xslt40))
                               (gethash (cons corpus set) (getf (cause-tables) :rows)))))
                 (and row
                      (let ((family (assoc (getf (rest row) :reason) +family-reason-causes+
                                           :test #'equal)))
                        (if family
                            (rest family)
                            (list :gap (unexplained-cause corpus set))))))
               (list :gap (unexplained-cause corpus set "unbooked")))))
      (values class cause))))

;;; ------------------------------------------------------------------
;;; The static check: every entry the gate knows has a class

(defun %reason-form (reason)
  "Which of GATE-40-REASON's forms REASON is: :clean, :family, :generated,
   or :hand (any hand-written text — a `Hand (…)' segment, a re-booked
   reason, an :unstable move), else :unknown. `clean; …' is :clean: a row
   that went clean keeping its hand text (tools/rebook-gate-40.lisp's
   %REBOOK-CLEAN-WITH-HAND, internal record of 2026-11-25)."
  (cond ((null reason) :unknown)
        ((or (string= reason "clean") (eql 0 (search "clean; " reason))) :clean)
        ((assoc reason +family-reason-causes+ :test #'string=) :family)
        ((or (search "Hand (" reason) (search "re-booked" reason)
             (search "moved to :unstable" reason))
         :hand)
        ((search " failing when booked (" reason) :generated)
        (t :unknown)))

(defun %gate-40-findings (corpus)
  (let ((findings '()) (checked 0))
    (dolist (row (gate-40-rows corpus))
      (let* ((set (first row))
             (reason (getf (rest row) :reason))
             (form (%reason-form reason))
             (cases (%row-booked-cases row)))
        (incf checked)
        (cond ((eq form :unknown)
               (push (format nil "~(~a~) ~a: a reason of no known form, unclassed: ~s"
                             corpus set (subseq reason 0 (min 80 (length reason))))
                     findings))
              ((eq form :hand)
               ;; hand-written text names its own cases: each must be
               ;; classed by hand or by a named table
               (dolist (case cases)
                 (unless (or (%hand-cause corpus set case)
                             (gethash (cons set case) (getf (cause-tables) :named)))
                   (push (format nil "~(~a~) ~a ~a: booked under a hand-written reason and classed by no row"
                                 corpus set case)
                         findings)))))))
    (values findings checked)))

(defun %in-dispute-findings ()
  "Each case of a table classed :IN-DISPUTE that a 4.0 booking file books
   failing or unstable — a case in dispute PASSES, the engine following the
   corpus — as a list of strings; second value the cases checked."
  (let ((findings '()) (checked 0))
    (loop for (name class) in +named-booking-causes+
          when (eq class :in-dispute)
            do (loop for (set case) in (%table-value name)
                     do (incf checked)
                        (dolist (corpus '(:qt4 :xslt40))
                          (dolist (row (gate-40-rows corpus))
                            (when (and (string= (first row) set)
                                       (member case (%row-booked-cases row) :test #'string=))
                              (push (format nil "~a: ~(~a~) ~a ~a is in dispute, so passes, but is booked failing"
                                            name corpus set case)
                                    findings))))))
    (values (nreverse findings) checked)))

(defun cause-class-findings ()
  "Every entry the gate knows that has no class, or a class outside
   +CAUSE-CLASSES+, as a list of strings; second value the entries checked.
   Empty is green."
  (let ((findings '()) (checked 0)
        (classes (mapcar #'first +cause-classes+)))
    (flet ((bad (fmt &rest args) (push (apply #'format nil fmt args) findings))
           (ok () (incf checked)))
      ;; the class vocabulary of every table row
      (dolist (row +named-booking-causes+)
        (unless (member (second row) classes) (bad "~a: class ~s is not a cause class" (first row) (second row))))
      (dolist (row +booked-case-causes+)
        (unless (member (fourth row) classes)
          (bad "~(~a~) ~a: class ~s is not a cause class" (first row) (second row) (fourth row))))
      (dolist (row (append +family-reason-causes+ +skip-reason-causes+ +table-causes+))
        (unless (member (second row) classes) (bad "~s: class ~s is not a cause class" (first row) (second row))))
      (dolist (row +feature-causes+)
        (unless (member (third row) classes) (bad "~s: class ~s is not a cause class" (second row) (third row))))
      ;; every named booking table classed, every classed table present
      (do-symbols (s :cl-xml-vocabularies/test)
        (let ((n (symbol-name s)))
          (when (and (eq (symbol-package s) (find-package :cl-xml-vocabularies/test))
                     (> (length n) 10) (char= (char n 0) #\+)
                     (string= "-BOOKINGS+" n :start2 (- (length n) 10))
                     (boundp s) (listp (symbol-value s)))
            (ok)
            (unless (assoc n +named-booking-causes+ :test #'string=)
              (bad "~a: a named booking table with no class (+NAMED-BOOKING-CAUSES+)" n)))))
      (dolist (row +named-booking-causes+)
        (unless (%table-value (first row))
          (unless (find-symbol (first row) :cl-xml-vocabularies/test)
            (bad "~a: classed, but no such table" (first row)))))
      ;; text and corpus in dispute: each case passes, so is booked failing nowhere
      (multiple-value-bind (f n) (%in-dispute-findings)
        (setf findings (append (reverse f) findings)) (incf checked n))
      ;; another processor's cases, each named one in its category (internal record of 2026-11-23)
      (multiple-value-bind (f n) (another-processors-findings)
        (setf findings (append (reverse f) findings)) (incf checked n))
      ;; the 4.0 booking files
      (dolist (corpus '(:qt4 :xslt40))
        (multiple-value-bind (f n) (%gate-40-findings corpus)
          (setf findings (append f findings)) (incf checked n)))
      ;; the QT3 booked band and misc band, the XSLT 3.0 ceiling cases
      (loop for (set . cases) in (%table-value "*QT3-XQUERY-BAND-BOOKED*")
            do (dolist (case cases)
                 (ok)
                 (unless (%hand-cause :qt3 set case)
                   (bad "qt3 ~a ~a: booked in *QT3-XQUERY-BAND-BOOKED* and classed by no row" set case))))
      (loop for (set case) in (%table-value "+QT3-MISC-BOOKED+")
            do (ok)
               (unless (%hand-cause :qt3 set case)
                 (bad "qt3 ~a ~a: booked in +QT3-MISC-BOOKED+ and classed by no row" set case)))
      (loop for (set case) in (%table-value "*XSLT30-CEILING-CASES*")
            do (ok)
               (unless (%hand-cause :xslt30 set case)
                 (bad "xslt30 ~a ~a: a ceiling case classed by no row" set case)))
      ;; exclusions and declined features
      (loop for row in (%table-value "+QT3-CASES-KEPT-OUT+")
            do (ok)
               (unless (%skip-cause :qt3 (first row) :kept-out)
                 (bad "qt3 ~a ~a: kept out and classed by no row" (first row) (second row))))
      (dolist (feature (%table-value "*QT3-UNSUPPORTED-FEATURES*"))
        (ok)
        (unless (find-if (lambda (r) (and (eq (first r) :qt3) (string= (second r) feature))) +feature-causes+)
          (bad "qt3 feature ~a: declined and classed by no row (+FEATURE-CAUSES+)" feature)))
      (dolist (feature (%table-value "*UNSUPPORTED-FEATURES*"))
        (ok)
        (unless (find-if (lambda (r) (and (eq (first r) :xslt30) (string= (second r) feature))) +feature-causes+)
          (bad "xslt30 feature ~a: declined and classed by no row (+FEATURE-CAUSES+)" feature)))
      ;; tables whose rows share one class
      (dolist (row +table-causes+)
        (ok)
        (unless (find-symbol (first row) :cl-xml-vocabularies/test)
          (bad "~a: classed, but no such table" (first row)))))
    (values (nreverse findings) checked)))

(defvar *unclassed-outcomes* '()
  "Records a gate met that CASE-CAUSE could not class, newest first, each
   (CORPUS SET CASE OUTCOME REASON) — filled by the gate's case observer,
   read by the `cause-classes' suite.")

(defvar *classed-outcomes* 0
  "Non-pass records the gate's case observer classed this run.")

(defun classify-records (corpus set records)
  "RECORDS (the harness's (NAME OUTCOME CODE REASON) lists) with CLASS and
   CAUSE appended to every non-pass record. An unclassable one is noted on
   *UNCLASSED-OUTCOMES* and written with class NIL."
  (mapcar (lambda (r)
            (destructuring-bind (name outcome code reason) (case-record r)
              (if (eq outcome :pass)
                  r
                  (multiple-value-bind (class cause) (case-cause corpus set name outcome reason)
                    (if class
                        (incf *classed-outcomes*)
                        (push (list corpus set name outcome reason) *unclassed-outcomes*))
                    (list name outcome code reason class cause)))))
          records))

(defun with-extensions-as-gaps (rows)
  "ROWS — outcome rows, (COMMIT STARTED KIND SUITE CORPUS SET CASE OUTCOME
   CODE REASON CLASS CAUSE) as tools/outcome-oracle.lisp's OUTCOME-ROWS
   reads them — with every :DECIDED-SCOPE row whose cause is under
   `optional-extension/' reclassed as a gap: the lower limit as it would read
   were the optional extensions (EXPath Binary and File, their 4.0 drafts,
   and the cases needing them) in scope. The gate prints it beside the core
   figure, which leaves them out (REPORT-LOWER-LIMIT; intel-ex E4,
   2026-10-23). A row of another class is returned as it is."
  (mapcar (lambda (r)
            (if (and (equal (nth 10 r) "decided-scope")
                     (stringp (nth 11 r))
                     (eql 0 (search "optional-extension/" (nth 11 r))))
                (append (subseq r 0 10) (list "gap") (nthcdr 11 r))
                r))
          rows))

(defparameter +symptom-only-booked-ceiling+ 32
  "How many booked 4.0 failures have only a symptom for a reason
   (SYMPTOM-ONLY-BOOKED-CASES), a RATCHET THAT ONLY FALLS (internal record of 2026-11-09, review
   H9, David's decision of 2026-11-09): more is red, naming the cases; fewer is red too
   until this is lowered to the count, the exact-count rule of internal record of 2026-11-09.
   Measured 2026-11-09 at 1d275973: 47 cases in 31 sets, 28 QT4 and 19
   XSLT 4.0 (the review's verifier counted about 45, 23 and 22, at
   60d59096). Give a case a cause — a +BOOKED-CASE-CAUSES+ row, a named
   booking table, a hand reason — and lower this in the same commit.
   47 -> 46 at internal record of 2026-11-12 S2 (2026-11-12): QT4 qischema017, booked with only
   its symptom (`syntax refused'), passes and is no longer booked.
   46 -> 43 at internal record of 2026-11-15 S2 (2026-11-15): qt4tests 69636709 retires three
   (divide-decimals-020, PathExpr-J-026, subtyping-029 no longer fail), and
   every failure the move adds is booked with a cause.
   43 -> 42 at internal record of 2026-12-01 S2 (2026-12-01): QT4 fn-string-length-26, booked
   with only its symptom (`a wrong answer'), passes once a validated node's
   typed value is read after its whiteSpace facet, and is no longer booked.
   42 -> 39 at internal record of 2026-12-04 S2 (2026-12-04): F&O 4.0's three examples of
   fn:invisible-xml have their cause, that it is not built.
   39 -> 36 at internal record of 2026-12-04 S2 (2026-12-05): fn-partial-apply-13, MapType-058a and
   Serialization-xhtml-72, booked with only their symptom, pass.
   36 -> 35 at internal record of 2026-12-10 (2026-12-10): its smalls step gave a 4.0 booking a
   cause (xml-to-json-065's QT4 row, :spec-correct, the one row it added);
   measured by the labels in internal record of 2026-12-10/evidence/labels-smalls/.
   35 -> 32 at internal record of 2026-12-15 (2026-12-15): include-0907a, xs-hexBinary-403 and
   higher-order-functions-077, booked with only their symptom, pass; the two
   failures it adds (next-match-026a, match-247) are booked with a cause.")

(defun symptom-only-booked-cases ()
  "The booked 4.0 failures whose only reason is a measured SYMPTOM, as
   (CORPUS SET CASE): a case in a row's :fail whose row reason is wholly
   generated (`N failing when booked (…): …', neither a hand-written `…
   failing when re-booked …' reason nor a `Hand (…)' segment) and which
   CASE-CAUSE classes only as its set's unexplained gap — no
   +BOOKED-CASE-CAUSES+ row, no named booking table, no family reason. Each
   such SET counts as ONE cause in the lower limit however many cases it
   holds (internal record of 2026-11-09, review H9), so their number is the part of the limit
   that is a guess."
  (loop for corpus in '(:qt4 :xslt40)
        nconc (loop for row in (gate-40-rows corpus)
                    for set = (first row)
                    for reason = (or (getf (rest row) :reason) "")
                    when (and (search "failing when booked (" reason)
                              (not (search "failing when re-booked" reason))
                              (not (search "Hand (" reason)))
                      nconc (loop for case in (getf (rest row) :fail)
                                  when (multiple-value-bind (class cause) (case-cause corpus set case :fail)
                                         (and (eq class :gap) (equal cause (unexplained-cause corpus set))))
                                    collect (list corpus set case)))))

(defparameter +answered-and-not-wrong+
  '(;; XTRE0540, an error a processor may recover from (decision of 2026-11-29)
    "mode-0801b" "import-0502b" "import-0902b" "include-0702b"
    "conflict-resolution-0102b" "conflict-resolution-0104b" "conflict-resolution-0108b"
    "conflict-resolution-0110b" "conflict-resolution-1202b" "bug-4702"
    ;; the Unicode version, the implementation's
    "regex-syntax-xslt20-0984" "regex-syntax-xslt20-0987"
    ;; `the serializer may output any attribute … on a separate line'
    ;; (spec:ser-40#XML_INDENT-ATTRIBUTES “XML Output Method: indent-attributes”)
    "output-0734"
    ;; the test, or the booking, says the text does not settle it
    ;; (sf-reverse-001 out at internal record of 2026-12-10: booked :spec-correct, no :gap;
    ;; static-027 out at internal record of 2026-12-10, in the commit that makes it pass:
    ;; decision of 2026-12-10, a static expression binds only among the static
    ;; declarations before it)
    "strip-space-009"
    ;; the corpus's audit of its own catalogue
    "catalog-001" "catalog-005")
  "Cases the bands class :GAP whose answer is no known wrong one: the choice is
   the implementation's, or nobody has settled it (internal record of 2026-12-03 S1, each read
   there: internal record of 2026-12-03).")

(defparameter +announced-wrong-answers+
  '(;; type-of-record's four pass since internal record of 2026-12-04, and constructed-in-any's
    ;; default-namespace-40-16, and year-below-one's format-date-en142 and
    ;; format-dateTime-en141
    ("opaque-base-uri" "fn-resolve-uri-50")
    ("prefix-with-whitespace" "fn-namespace-uri-for-prefix-24")
    ("adaptive-datetimestamp" "Serialization-adaptive-37a"))
  "The known wrong answers that come with a conformance notice, by its cause
   (DOM::*CONFORMANCE-CAUSES*), measured over the bands by internal record of 2026-12-03's
   instruments/noticed.lisp.")

(defparameter +unannounced-wrong-answer-ceiling+ 34
  "The known wrong answers that come with neither an error nor a conformance
   notice, a record a suite and case: a ceiling that only falls (decision of 2026-12-03).
   Lower it when a case is answered rightly or announced. 63 -> 62 at internal record of 2026-12-04
   S2: EXPath-file-listRoots-002 is the sandbox's answer, no wrong one. 62 -> 56
   at internal record of 2026-12-04: namespace-3002, -3003 and -3004 pass in both XSLT corpora. 56
   -> 41 at internal record of 2026-12-04: fifteen of its 22 cases came with no notice (CastableAs653a,
   654a, 653b, 654b; fn-partial-apply-13, xqhof48, MapType-058a; three of
   fn:system-properties; default-namespace-40-18; four of the HTML5 defaults). 41 -> 40 at the i414 integration: internal record of 2026-12-04's
   parse-csv-115 passes with them. 40 -> 39 at the i417 integration: internal record of 2026-12-05's
   C6 (XTSE0770) answers type-functions-0503. 39 -> 38 at internal record of 2026-12-15:
   recordTypeDecl-110 (`declare %constructor record', which answered 1) is
   XQST0045. 39 -> 35, on its own branch, at internal record of 2026-12-15: the wrong answers among
   its cases that now pass outnumber next-match-026a and match-247, the two it
   adds (the union pattern's least priority, classed spec-correct); internal record of 2026-12-15
   kept it at 35. 38 -> 34 where internal record of 2026-12-15's branch merges onto internal record of 2026-12-15's:
   the two lowerings are of different cases.")

(defun known-wrong-answers ()
  "(SUITE . CASE) for each record of the case register (test/case-register.sexp)
   that failed with no error, is classed :GAP, and is no
   +ANSWERED-AND-NOT-WRONG+: the engine gave a result, and the wrong one."
  (loop for (suite corpus set case outcome code)
          in (getf (uiop:read-file-form
                    (asdf:system-relative-pathname :cl-xml-vocabularies "test/case-register.sexp"))
                   :rows)
        when (and (equal outcome "fail") (null code)
                  (member corpus '("qt3" "qt4" "xslt30" "xslt40") :test #'equal)
                  (eq :gap (case-cause corpus set case :fail))
                  (not (member case +answered-and-not-wrong+ :test #'string=)))
          collect (cons suite case)))

(defun report-unannounced-wrong-answers (stream)
  "The ratchet of decision of 2026-12-03: (values PASS FAIL). Red when more known wrong
   answers come unannounced than the ceiling, when fewer do (lower it), when an
   announced case is no known wrong answer any more, or when a cause is none of
   the engine's."
  (let* ((wrong (known-wrong-answers))
         (announced (loop for (nil . cases) in +announced-wrong-answers+ append cases))
         (silent (remove-if (lambda (w) (member (cdr w) announced :test #'string=)) wrong))
         (stale (remove-if (lambda (c) (find c wrong :key #'cdr :test #'string=)) announced))
         (unknown (set-difference (mapcar #'first +announced-wrong-answers+)
                                  (mapcar #'second cl-xml-vocabularies/dom::*conformance-causes*)
                                  :test #'string=))
         (ok (and (= (length silent) +unannounced-wrong-answer-ceiling+) (null stale) (null unknown))))
    (format stream "  ~:[x~;+~]  known wrong answers: ~d, unannounced ~d (ceiling ~d)~@[; announced and not wrong: ~{~a~^ ~}~]~@[; no such cause: ~{~a~^ ~}~]~%"
            ok (length wrong) (length silent) +unannounced-wrong-answer-ceiling+ stale unknown)
    (if ok (values 1 0) (values 0 1))))

(defun run-cause-classes (&key (stream *standard-output*))
  "The gate suite: (values PASS FAIL). PASS counts the static entries
   checked and the run's classed records; FAIL every finding and every
   unclassed record, each printed. A planted unclassed row must be found
   first, or the suite is red on its own instrument."
  (let ((planted (let ((+booked-case-causes+ (cons '(:qt3 "urn:afl-tog-planted" ("c") :no-such-class "x" "")
                                                    +booked-case-causes+)))
                   (cause-class-findings))))
    (format stream "~&--- cause classes (afl-tog T2) ---~%")
    (unless (find-if (lambda (f) (search "urn:afl-tog-planted" f)) planted)
      (format stream "  x  the planted row with an unknown class was not found~%")
      (return-from run-cause-classes (values 0 1))))
  (multiple-value-bind (findings checked) (cause-class-findings)
    (dolist (f findings) (format stream "  x  ~a~%" f))
    (dolist (u (reverse *unclassed-outcomes*))
      (format stream "  x  unclassed outcome: ~{~a~^ ~}~%" u))
    (format stream "  ~d entries checked, ~d records classed this run, ~d finding~:p, ~d unclassed record~:p~%"
            checked *classed-outcomes* (length findings) (length *unclassed-outcomes*))
    ;; the two counted categories of another processor's cases (internal record of 2026-11-23)
    (format stream "  another processor's cases, named: ~{~{~a ~(~a~) ~d~}~^, ~}~%"
            (nth-value 2 (another-processors-findings)))
    ;; the symptom-only ratchet (internal record of 2026-11-09): exactly the booked count
    (let* ((symptom-only (symptom-only-booked-cases))
           (n (length symptom-only))
           (ok (= n +symptom-only-booked-ceiling+)))
      (format stream "  ~:[x~;+~]  symptom-only booked failures: ~d (ceiling ~d, sets ~d)~@[ — ~a~]~%"
              ok n +symptom-only-booked-ceiling+
              (length (remove-duplicates (mapcar (lambda (c) (cons (first c) (second c))) symptom-only)
                                         :test #'equal))
              (cond (ok nil)
                    ((> n +symptom-only-booked-ceiling+)
                     "MORE: give each new one a cause (+BOOKED-CASE-CAUSES+, a named table, a hand reason)")
                    (t "FEWER: lower +SYMPTOM-ONLY-BOOKED-CEILING+ to the count")))
      (when (> n +symptom-only-booked-ceiling+)
        (dolist (c symptom-only) (format stream "     ~{~(~a~) ~a ~a~}~%" c)))
      ;; …and the wrong answers nothing is said about (internal record of 2026-12-03)
      (multiple-value-bind (said unsaid) (report-unannounced-wrong-answers stream)
        (values (+ checked *classed-outcomes* (if ok 1 0) said)
                (+ (length findings) (length *unclassed-outcomes*) (if ok 0 1) unsaid))))))
