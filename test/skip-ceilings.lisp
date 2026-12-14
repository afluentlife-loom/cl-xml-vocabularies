;;;; test/skip-ceilings.lisp — a CEILING on the cases a conformance set
;;;; SKIPS, beside the ceilings on its failures and its consing.
;;;;
;;;; WHY THIS EXISTS. A case the harness cannot evaluate is a SKIP, not
;;;; a failure: blaming the engine for the driver's reach would be the
;;;; wrong verdict. But a regression that makes a case unevaluable moves
;;;; it from PASS to SKIP with FAIL unchanged, and no fail count sees
;;;; that. On 2026-10-09 the static analysis phase made assertions such
;;;; as `/*:doc instance of schema-element(Q{…}doc)' a static XPST0008
;;;; in the XSLT 3.0 driver (the schema was the stylesheet's, not the
;;;; assertion's), CHECK-ASSERT-XPATH read the error as a harness limit,
;;;; and eight `validation' passes became skips under a GREEN, fail-0
;;;; gate. A per-suite diff caught it; nothing in the gate would have.
;;;;
;;;; HOW IT MEASURES. The per-set runners that fill *QT3-CONSING* and
;;;; *XSLT30-CONSING* push (NAME . SKIPS) onto *QT3-SKIPS* and
;;;; *XSLT30-SKIPS* in the same pass; the suites here read those alists.
;;;; No corpus pass of their own.
;;;;
;;;; A CEILING IS MAX SKIPS, exact. Skips are not a measurement with
;;;; variance: a case is skipped for a reason the catalogue and the
;;;; driver decide (a dependency, a feature, an unsupported assertion),
;;;; the same on every run. A set ABSENT from a table has ceiling 0, so
;;;; the tables list only the sets that skip by design, and a first
;;;; skip in a clean set fails. Over the ceiling FAILS, naming the set;
;;;; under it passes and says "tighten" — the same one-way instruction
;;;; the failure ceilings give.
;;;;
;;;; BOOKING. `(print-skip-ceilings-forms)` after a gate pass in the
;;;; same image prints the two defparameter forms from what was
;;;; recorded; paste them over the tables below.
;;;;
;;;; ZERO IS NOT GREEN. A booked set the runner did not record is a
;;;; SKIP, printed by name; a run that recorded nothing at all is one
;;;; SKIP for the suite, never 0/0.

(in-package #:cl-xml-vocabularies/test)

(defparameter *xslt30-skip-ceilings*
  '(("accessor" . 1)
    ("analyze-string" . 5)
    ("apply-templates" . 12)
    ("as" . 7)
    ;; assert left 2026-11-10 (integration i75): internal record of 2026-11-09 S2 (99fc9646)
    ;; sets the assertion switch a case names instead of declining it, 1 -> 0
    ("attribute-set" . 1)
    ("bug" . 3)
    ("built-in-templates" . 1)
    ("call-template" . 1)
    ("catalog" . 2)
    ("date" . 8)
    ("disable-output-escaping" . 4)
    ;; 2026-11-10 (integration i75): internal record of 2026-11-09 S2 (4ed66144) runs the
    ;; ignore_doc_failure case, 44 -> 43
    ("error" . 43)
    ;; internal record of 2026-11-27 (decision of 2026-11-27): evaluate-048 skipped by name under the
    ;; network mock, its body unshipped (a booked failure until then), 0 -> 1
    ("evaluate" . 1)
    ("for-each-group" . 4)
    ("format-date" . 3)
    ("format-number" . 5)
    ("function" . 6)
    ("import" . 4)
    ("import-schema" . 1)
    ("include" . 2)
    ("initial-template" . 5)
    ("json-to-xml" . 1)
    ("match" . 8)
    ("math" . 1)
    ("mode" . 2)
    ("output" . 8)
    ("package-version" . 2)
    ;; regex-classes 120 -> 0 (internal record of 2026-11-13, decision of 2026-11-09): run at 6.0.0 in
    ;; the gate, no longer the occasional tier's
    ("regex-syntax" . 3)
    ("result-document" . 12)
    ("select" . 1)
    ("sequence" . 4)
    ("strip-space" . 1)
    ("strip-type-annotations" . 3)
    ("system-property" . 4)
    ("try" . 5)
    ("type" . 3)
    ("type-available" . 2)
    ("type-functions" . 1)
    ("use-package" . 4)
    ("use-when" . 3)
    ("validation" . 10)
    ("version" . 2))
  "XSLT 3.0 set name → cases it may skip. Unlisted sets: 0. Booked 2026-10-09 from the ff446ab9 gate (RUN-XSLT30-CEILINGS's per-set lines) and RUN-XSLT30-GATE on the same tree.")

(defparameter *qt3-skip-ceilings*
  '(("array/sort.xml" . 8)
    ("fn/analyze-string.xml" . 6)
    ("fn/base-uri.xml" . 78)
    ("fn/ceiling.xml" . 7)
    ;; X11 X3 (2026-10-15): xml-version 1.1 cases run as 1.1 — 6 -> 3
    ("fn/codepoints-to-string.xml" . 3)
    ("fn/collection.xml" . 9)
    ;; fn/contains-token.xml left 2026-10-15 (X11 X3): its two xml-version 1.1 cases run, 2 -> 0
    ("fn/deep-equal.xml" . 67)
    ;; fn/default-language.xml left 2026-11-10 (integration i75): internal record of 2026-11-09 S2
    ;; (72324f24) sets the default language a case names instead of declining it, 1 -> 0
    ("fn/distinct-values.xml" . 1)
    ("fn/doc-available.xml" . 1)
    ("fn/document-uri.xml" . 31)
    ("fn/error.xml" . 1)
    ("fn/filter.xml" . 8)
    ("fn/for-each-pair.xml" . 2)
    ("fn/function-arity.xml" . 2)
    ("fn/function-name.xml" . 1)
    ("fn/format-number.xml" . 2) ; 2026-10-10 (H1): admitted; numberformat127 and -128, whose spec dependencies name other XQuery / XPath versions
    ;; fn/generate-id.xml 2 -> 0 (row removed) 2026-10-15 (DQ2): the
    ;; namespace axis claimed, generate-id-007 and -011 run; the same for
    ;; fn/path.xml 3 -> 0 and fn/string.xml 1 -> 0, and every other row
    ;; marked DQ2
    ("fn/has-children.xml" . 2) ; DQ2: 4 -> 2
    ("fn/idref.xml" . 30)
    ("fn/in-scope-prefixes.xml" . 49)   ; X11 X3: 53 -> 49, its four 1.1 cases
    ("fn/innermost.xml" . 2) ; DQ2: 8 -> 2
    ("fn/local-name-from-QName.xml" . 1)
    ("fn/lower-case.xml" . 1)
    ("fn/matches.re.xml" . 3)
    ;; fn/matches.xml 2 -> 1 (2026-11-22, internal record of 2026-11-22, decision of 2026-11-15):
    ;; fn-matches-50 runs without its four XSD 1.0 hyphen sub-tests
    ;; (+QT3-SUB-TESTS-DROPPED+); K2-MatchesFunc-16a still skips
    ("fn/matches.xml" . 1)
    ("fn/namespace-uri-from-QName.xml" . 2)
    ("fn/nilled.xml" . 1)
    ("fn/node-name.xml" . 31)
    ;; U2 2026-10-22: 5 -> 2, -11 (5.2), -11-6-0, -11-6-2 run at their
    ;; version. They are XQuery-only, so they run only where the band does:
    ;; measured under band T, the ceiling was red in the :GATED gate (m13i)
    ;; until the set joined *QT3-XQUERY-BAND-SETS* (2026-10-23). The 2 left:
    ;; cbcl-fn-normalize-unicode-001 and -006, :UNSUPPORTED-NORMALIZATION-FORM
    ;; until 2026-10-29 (internal record of 2026-10-29 S5, FULLY-NORMALIZED built: an optional
    ;; form in F&O 3.1 §5.4.6 and spec:fn-40#func-normalize-unicode “fn:normalize-unicode” alike); since then
    ;; their satisfied="false" twins -001a and -006a, :DEPENDENCY-SATISFIED
    ("fn/normalize-unicode.xml" . 2)
    ("fn/outermost.xml" . 2) ; DQ2: 8 -> 2
    ("fn/parse-xml-fragment.xml" . 1)
    ("fn/round.xml" . 1)
    ("fn/sort.xml" . 10)
    ("fn/string-join.xml" . 2)
    ("fn/tokenize.xml" . 1)   ; X11 X3: 2 -> 1
    ("fn/trace.xml" . 1)
    ;; 5 -> 4 (internal record of 2026-11-27): fn-unparsed-text-054 runs under the network
    ;; mock (and passes, the refusal's FOUT1170)
    ("fn/unparsed-text.xml" . 4)
    ("fn/unparsed-text-available.xml" . 3)
    ("fn/unparsed-text-lines.xml" . 3)
    ("fn/upper-case.xml" . 1)
    ("fn/xml-to-json.xml" . 62)
    ("misc/CombinedErrorCodes.xml" . 150)
    ;; UP 7 -> 18, deliberately (X11 X3): the set moved from the band's
    ;; zero-failure list to *QT3-XQUERY-BAND-BOOKED* (three line-ending
    ;; cases and XML11-c0-001's XQueryX file are booked), so this run no
    ;; longer takes its XQuery-only cases — the booked band judges them,
    ;; as it does CombinedErrorCodes'
    ("misc/XMLEdition.xml" . 18)
    ("op/numeric-integer-divide.xml" . 11)
    ("prod/AxisStep.ancestor-or-self.xml" . 10)
    ("prod/AxisStep.ancestor.xml" . 22)
    ("prod/AxisStep.static-typing.xml" . 15)
    ("prod/AxisStep.xml" . 1) ; DQ2: 13 -> 1; 125 -> 13 2026-10-10 (H2): its 112 XQuery cases run in the band now; fn/id.xml's 31 -> 0 the same day (row removed)
    ("prod/BaseURIDecl.xml" . 36)
    ("prod/CastExpr.derived.xml" . 7)
    ("prod/CastExpr.schema.xml" . 118)
    ("prod/CastExpr.xml" . 21) ; 46 -> 21 on 2026-10-10 (W3): its XQuery band joined
                               ; *QT3-XQUERY-BAND-SETS* (25/0), so its 25 band cases
                               ; run in the main pass instead of skipping
    ("prod/CompAttrConstructor.xml" . 131)
    ("prod/CompCommentConstructor.xml" . 1)
    ("prod/CompDocConstructor.xml" . 57)
    ("prod/CompElemConstructor.xml" . 95)
    ("prod/CompPIConstructor.xml" . 56)
    ("prod/CompTextConstructor.xml" . 1)
    ("prod/ConstructionDecl.xml" . 24)
    ("prod/ContextItemDecl.xml" . 43)
    ("prod/CopyNamespacesDecl.xml" . 32)
    ("prod/DecimalFormatDecl.xml" . 38)
    ("prod/DefaultCollationDecl.xml" . 11)
    ("prod/DefaultNamespaceDecl.xml" . 48)
    ("prod/DirAttributeList.xml" . 86)
    ("prod/DirElemConstructor.xml" . 70)
    ("prod/DirElemContent.xml" . 131)
    ("prod/DirectConstructor.xml" . 89)
    ("prod/EQName.xml" . 21) ; DQ2: 23 -> 21
    ("prod/ExtensionExpr.xml" . 1)
    ("prod/FLWORExpr.static-typing.xml" . 28)
    ("prod/ForClause.xml" . 114)
    ("prod/FunctionCall.xml" . 93)
    ("prod/FunctionDecl.xml" . 161)
    ("prod/InlineFunctionExpr.xml" . 1)
    ("prod/InstanceofExpr.xml" . 36)
    ("prod/ModuleImport.xml" . 125)
    ("prod/NameTest.xml" . 76)
    ("prod/NamespaceDecl.xml" . 40)
    ("prod/OptionDecl.xml" . 8)
    ("prod/OrderByClause.xml" . 204)
    ("prod/OrderingModeDecl.xml" . 25)
    ("prod/Predicate.xml" . 2)
    ("prod/TryCatchExpr.xml" . 170)
    ("prod/TypeswitchExpr.xml" . 69)
    ("prod/ValidateExpr.xml" . 85)
    ("prod/VarDecl.external.xml" . 94)
    ("prod/VarDecl.xml" . 143)
    ("prod/VarDefaultValue.xml" . 35)
    ("prod/VersionDecl.xml" . 15)
    ;; 2026-10-10 (H3): the XQuery reader is tried where the XPath parser
    ;; refuses a case in a band-gated set and no XQueryX ships — WhereClause
    ;; 4 -> 3; StringConstructor 8, SwitchExpr 5, GroupByClause 4 and
    ;; BoundarySpaceDecl 2 -> 0 (rows removed)
    ("prod/WhereClause.xml" . 3)
    ("xs/double.xml" . 2)
    ("xs/float.xml" . 1)
    ;; 2026-10-10 (K2): sets admitted to *QT3-IMPLEMENTED-SETS* from the
    ;; booking alone, their XPath route judged for the first time. Each
    ;; skip is the XQuery band, which the main pass does not run for a
    ;; booked set: an XQuery-only case, or one the parser refuses and no
    ;; XQueryX ships (*QT3-XQUERY-BAND-BOOKED* judges those). Measured in
    ;; gate order on 34c47040 + K1.
    ("app/UseCaseJSON.xml" . 9)
    ("app/Demos.xml" . 1) ; DQ4 (2026-10-15): itunes, kept out by David (+QT3-CASES-KEPT-OUT+)
    ("fn/QName.xml" . 9)
    ("fn/apply.xml" . 3)
    ("fn/data.xml" . 12)
    ("fn/doc.xml" . 6)
    ("fn/format-dateTime.xml" . 5)
    ("fn/function-lookup.xml" . 13)
    ("fn/json-to-xml.xml" . 7)    ; X11 X3: 19 -> 18; DQ1 (assertions in the environment's namespaces): 18 -> 7
    ("fn/lang.xml" . 8)
    ("fn/load-xquery-module.xml" . 27)
    ("fn/local-name.xml" . 19) ; DQ2: 20 -> 19
    ("fn/name.xml" . 2) ; DQ2: 3 -> 2
    ("fn/parse-json.xml" . 7)
    ("fn/resolve-uri.xml" . 1)
    ("fn/serialize.xml" . 45)   ; X11 X3: 49 -> 45
    ("misc/HigherOrderFunctions.xml" . 81)
    ("op/gDay-equal.xml" . 6)
    ("op/gMonthDay-equal.xml" . 6)
    ("op/node-after.xml" . 9)
    ("op/node-before.xml" . 10)
    ("prod/ArrayTest.xml" . 8)
    ("prod/MapTest.xml" . 2)
    ("prod/ValueComp.xml" . 5)
    ;; 2026-10-11 (S3): two more booked sets' XPath routes admitted; each
    ;; skip is again the XQuery band, which the main pass does not run for
    ;; a booked set. Measured in gate order on 7d318444 + S1 + S2 + S3.
    ("app/fo-spec-examples.xml" . 91)
    ("prod/CastableExpr.xml" . 113))
  "QT3 set file → cases it may skip. Unlisted sets: 0. Booked 2026-10-09 from the ff446ab9 gate (RUN-QT3-ALL-IMPLEMENTED's per-set lines).")

(defun %skips-latest (recorded)
  "RECORDED ((NAME . SKIPS) …, most recent first) with only each name's
   most recent figure, sorted by name."
  (sort (remove-duplicates (copy-list recorded) :key #'car :test #'equal :from-end t)
        #'string< :key #'car))

(defun run-skip-ceilings (recorded booked label)
  "Compare RECORDED with BOOKED ((NAME . MAX-SKIPS) …). Returns
   (values PASS FAIL SKIP): recorded sets at or under their ceiling,
   recorded sets over it, and booked sets with no recording (or 1 when
   nothing was recorded at all). Prints every set that skips or is over,
   and a one-line total."
  (let ((latest (%skips-latest recorded))
        (pass 0) (fail 0) (skip 0) (skipped-cases 0))
    (when (null latest)
      (format t "~&  ~a skips: NOTHING RECORDED — the per-set runner did not run; UNCHECKED~%" label)
      (return-from run-skip-ceilings (values 0 0 1)))
    (dolist (cell latest)
      (destructuring-bind (name . n) cell
        (let ((ceiling (or (cdr (assoc name booked :test #'equal)) 0)))
          (incf skipped-cases n)
          (cond ((> n ceiling)
                 (incf fail)
                 (format t "~&  ~a skips: ~a skipped ~d, ceiling ~d — REGRESSION (a case stopped being evaluated)~%"
                         label name n ceiling))
                (t
                 (incf pass)
                 (when (or (plusp n) (< n ceiling))
                   (format t "~&  ~a skips: ~a ~d (ceiling ~d)~:[~; — tighten~]~%"
                           label name n ceiling (< n ceiling)))
                 ;; counted against RUN-ALL's advisory cap (internal record of 2026-11-09)
                 (when (< n ceiling)
                   (note-advisory (format nil "~a-skip-ceilings" label)
                                  (format nil "~a ~d skipped, ceiling ~d" name n ceiling))))))))
    (dolist (entry booked)
      (unless (assoc (car entry) latest :test #'equal)
        (incf skip)
        (format t "~&  ~a skips: ~a NOT RECORDED (the set did not run) — skip~%" label (car entry))))
    (format t "~&  ~a skips: ~d sets, ~d cases skipped, ~d over ceiling~%"
            label (length latest) skipped-cases fail)
    (values pass fail skip)))

(defun run-xslt30-skip-ceilings ()
  "The XSLT 3.0 half. Reads *XSLT30-SKIPS*, which RUN-XSLT30-GATE and
   RUN-XSLT30-CEILINGS fill; run them first."
  (run-skip-ceilings (if (boundp '*xslt30-skips*) *xslt30-skips* '())
                     *xslt30-skip-ceilings* "xslt30"))

(defun run-qt3-skip-ceilings ()
  "The QT3 half. Reads *QT3-SKIPS*, which RUN-QT3-ALL-IMPLEMENTED fills;
   run it first."
  (run-skip-ceilings (if (boundp '*qt3-skips*) *qt3-skips* '())
                     *qt3-skip-ceilings* "qt3"))

(defun %skip-ceiling-form (variable recorded)
  (format t "~&(defparameter ~(~a~)~%  '(" variable)
  (dolist (row (%skips-latest recorded))
    (when (plusp (cdr row))
      (format t "~&    (~s . ~d)" (car row) (cdr row))))
  (format t ")~%  ...)~%"))

(defun print-skip-ceilings-forms ()
  "Print the two booked tables from the recorded alists — every set that
   skipped at least one case, at its measured count. Run after a gate pass
   in the same image; paste over the tables in this file (keeping their
   docstrings)."
  (%skip-ceiling-form '*xslt30-skip-ceilings*
                      (if (boundp '*xslt30-skips*) *xslt30-skips* '()))
  (%skip-ceiling-form '*qt3-skip-ceilings*
                      (if (boundp '*qt3-skips*) *qt3-skips* '()))
  (values))
