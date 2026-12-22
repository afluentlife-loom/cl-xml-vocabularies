;;;; xslt30-driver.lisp — W3C XSLT30TS test suite runner.
;;;;
;;;; Reads the suite catalog from test/xslt30-test/catalog.xml, walks
;;;; each referenced test-set file, and runs each test-case whose
;;;; dependencies we can satisfy. Reports pass/fail/skip totals so we
;;;; can track XSLT 2 conformance the same way QT3 tracks XPath.
;;;;
;;;; Dependencies filter — read at BOTH test-set and test-case level
;;;; (the catalog states them in both places):
;;;;   spec value="XQ…" with no XSLT/XP  — skip (a different language)
;;;;   any XSLT spec level               — run; this engine is 3.0, and
;;;;                                       serves the 2.0 regex grammar
;;;;                                       through *regex-dialect*
;;;;   feature=schema-aware             — RUN (unskipped 2026-08-21,
;;;;                                       schema-aware arc 5)
;;;;   feature=streaming / streamable   — skip
;;;;   ...anything else in *UNSUPPORTED-FEATURES* below (the list, not
;;;;   this comment, is authoritative — see a4939295's postmortem on
;;;;   three stale entries here costing 415 real passes: HOF and
;;;;   XPath 3.1 shipped 2026-05/2026-08-13 respectively and are NOT
;;;;   skipped; do not re-add them without re-measuring first)
;;;;
;;;; Assertions implemented:
;;;;   assert-xml            — structural STP-tree compare
;;;;   assert-string-value   — nav:string-value equal
;;;;   assert-count          — number of top-level items
;;;;   assert-empty          — no output

(in-package #:cl-xml-vocabularies/test)

(defparameter *xslt30-root*
  (corpus-cache:corpus-root :xslt30-test))

(defparameter *xslt30-ns* "http://www.w3.org/2012/10/xslt-test-catalog")

(defparameter *unsupported-features*
  '(;; "namespace_axis" REMOVED 2026-10-06 (narrative xslt30-skips-2026-10):
    ;; the axis was implemented all along — unclaiming it ran 71 cases, 53
    ;; passing. The 18 failures were namespace nodes not yet being NODES:
    ;; node-name and base-uri wrong on them, xsl:copy refusing one,
    ;; copy-of dropping one, keys never visiting them, current() in a key
    ;; use, identity unstable across traversals, unplaced in document
    ;; order, the default element namespace applied to the axis's name
    ;; test, and inherit-namespaces="no" withholding inherited bindings
    ;; it should pass on. All 71 pass.
    ;; "non_unicode_codepoint_collation" REMOVED 2026-09-02 (collation
    ;; census, Arc 4): the UCA family and the suite's case-blind
    ;; collation are provided.
    ;; "XML_1.1" "XML_1.1_Stylesheet" REMOVED 2026-10-06: the scanner
    ;; reads a 1.1 declaration (C0 references, prefix undeclaration),
    ;; both serializers write version 1.1 (C0 references, SERE0006 under
    ;; 1.0, undeclare-prefixes), and an XSLT run's strings take XML 1.1
    ;; characters.
    ;; "disabling_output_escaping" REMOVED 2026-10-06 (§26.2): a raw
    ;; property per text record, written unescaped by both serializers,
    ;; ignored in temporary output state. All 33 pass (9 before, by
    ;; ignoring the attribute where the spec says it is ignored).
    ;; dynamic_evaluation REMOVED 2026-08-14 — xsl:evaluate landed
    ;; (§10.4) and supports-dynamic-evaluation answers yes.
    ;;
    ;; schema_aware / schemaAware / schema-aware REMOVED 2026-08-21
    ;; (schema-aware arc 5), closing the note that stood here from
    ;; slice 2 onward: "unskipping it opens hundreds of cases the v1
    ;; validator has not been measured against, which is its own
    ;; deliberate arc". That arc ran — arcs 1-4 built in-scope schema
    ;; types, construction-seam validation, validator v2 (real content
    ;; models, substitution groups, xsi:type/nil, identity
    ;; constraints), and typed match patterns — and this is its END,
    ;; which is where the scoping said the flip belonged.
    ;;
    ;; ~933 cases come back. They do NOT all pass, deliberately: the
    ;; residue is now VISIBLE in the gate's own number rather than
    ;; hidden behind a skip that had outlived its accuracy. Re-adding
    ;; these to restore a green gate would restore the lie, not the
    ;; conformance — fix the cases or record the residue instead.
    "fn-transform-XSLT"
    ;; "dtd" REMOVED 2026-09-24 (narrative dtd-features-2026-09): DTD
    ;; ID / IDREF(S) types, external and unparsed entities with their
    ;; functions, the external subset, parameter entities, conditional
    ;; sections and element-only whitespace are all read now — the 80
    ;; cases the feature named pass (45 did when the skip was lifted
    ;; to look).
    )
  "Feature names that cause a test to be skipped (substring match).")

;;; ===================================================================
;;; Catalog + test-set parsing — through the navigator
;;; ===================================================================
;;;
;;; Until 2026-08-19 this driver read every tree — the catalog, each
;;; test-set, each environment source, and every TRANSFORM RESULT — with
;;; cxml-stp's own API (`stp:list-children`, `stp:data`, `stp:attribute-
;;; value`, ~50 sites). That was the load-bearing reason TRANSFORM's
;;; default `:finish :document` still materialised a piece result into
;;; an stp:document: the drivers were the callers reading it as one.
;;; Flipping the default was tried on 2026-08-18 and cost 81 cases here.
;;;
;;; Now the driver reads through the navigator, so it is indifferent to
;;; which backend built the tree, and the contract can move. The shim
;;; below spells STP's accessors in navigator terms; everything under it
;;; is a mechanical rewrite and reads the same as before.

(defun parse-xml-file (path)
  ;; Base URI preserved: a document that forgets where it came from
  ;; resolves its own relative references against the WORKING
  ;; DIRECTORY. The driver passes :base-uri explicitly so it never saw
  ;; this, which is exactly why it went unnoticed.
  (nav:parse-file-with-base-uri path))

(defvar *find-children-memo* (cl-xml-vocabularies/host:make-hash-table* :test 'eq :weakness :key)
  "Catalog element → (ALIST), the alist from local-name to that
   element's matching children, for FIND-CHILDREN. Weak on the key: a
   test set's tree is dropped after its run and its entries with it.")

(defun find-children (elem local-name)
  "Direct element children of ELEM whose local-name matches — SHARED
   lists (*FIND-CHILDREN-MEMO*), so callers must not destroy them.

   Memoized 2026-10-05: a test-set element has ~1,000 test-case
   children, and FIND-ENV-BY-NAME / FIND-FIRST-CHILD / DECLARES-
   FEATURE-P each rebuilt that list per case — three new per-case calls
   (the input schemas, the streaming-fallback feature) added ~200 KB a
   case, 90 MB over regex-syntax, and the consing ceilings went red."
  (let ((per-elem (or (gethash elem *find-children-memo*)
                      (setf (gethash elem *find-children-memo*) (list nil)))))
    (let ((cell (assoc local-name (car per-elem) :test #'equal)))
      (if cell
          (cdr cell)
          (let ((kids (remove-if-not (lambda (c)
                                       (and (equal (nav:local-name c) local-name)
                                            (equal (nav:namespace-uri c) *xslt30-ns*)))
                                     (element-children elem))))
            (push (cons local-name kids) (car per-elem))
            kids)))))

(defun find-first-child (elem local-name)
  (car (find-children elem local-name)))

(defun attr (elem local-name)
  "Return the string value of ELEM's unqualified LOCAL-NAME attribute."
  (attribute-value elem local-name))

(defun parse-catalog ()
  "Return a list of (set-name . absolute-path) from the top-level catalog."
  (let* ((cat (parse-xml-file (merge-pathnames "catalog.xml" *xslt30-root*)))
         (root (nav:document-element cat))
         results)
    (dolist (c (nav:child-nodes root))
      (when (and (elt-p c)
                 (equal (nav:local-name c) "test-set"))
        (push (cons (attr c "name")
                    (merge-pathnames (attr c "file") *xslt30-root*))
              results)))
    (nreverse results)))

;;; ===================================================================
;;; Test-case dependency filter
;;; ===================================================================

(defvar *current-test-set-name* nil
  "The test-set being run, for dependency checks that need to know
   whether the ratchet has already MEASURED this set as passing.")

(defparameter +engine-xslt-version+ 30
  "The XSLT version this engine implements, as an integer (30 = 3.0).

   Read by SPEC-VALUE-APPLIES-P to decide which <spec> dependencies
   this processor satisfies. An integer rather than a string because
   the comparison is ORDERED — `XSLT20+` means 2.0 OR LATER, and
   string equality cannot answer that.")

(defvar *cross-version* nil
  "When true, <spec> VERSION dependencies stop disqualifying a case.

   OFF by default, and the default is the conformance answer: a case
   written for another XSLT version is a case written for another
   PROCESSOR, and running it inflates both halves of the survey with
   results that are not this engine's conformance (see
   SPEC-VALUE-APPLIES-P).

   The opt-in exists because one set is a genuine capability
   measurement rather than noise. `regex-syntax-xslt20` is 987 cases
   of the SAME patterns `regex-syntax` tests, asserted against the
   XPath 2.0 regex grammar — and this engine really does serve that
   grammar, through heddle:*REGEX-DIALECT*, which
   TEST-SET-REGEX-DIALECT selects precisely by reading the set's own
   XSLT20 spec declaration. 981 of those cases pass, and they pass by
   doing the work, not vacuously — unlike the `regex-classes`
   exemption this driver already learned from, whose passes came from
   a stylesheet bug.

   So the capability keeps a way to be measured, deliberately and by
   name, without being counted as XSLT 3.0 conformance:

     (run-xslt30-test-set \"regex-syntax-xslt20\" :cross-version t)

   A FLAG, not an exemption: nothing in the dependency filter knows
   this set's name, and the survey and the gate never set it.")

(defun spec-value-applies-p (val)
  "Does a <spec value=…> constraint admit THIS processor?

   VAL is a whitespace-separated list of tokens, e.g. `XSLT30+`,
   `XSLT20`, or `XSLT10 XSLT20`. A trailing `+` means \"this version
   or later\"; a bare version is an EXACT match. Any one satisfied
   token admits the case.

   The catalog schema states the rule outright
   (test/xslt30-test/admin/catalog-schema.xsd, the <spec> element's
   own xs:documentation):

     A test with value=\"XSLT20\" should be run with an XSLT 2.0.
     processor only (typically, an XSLT 3.0 processor will produce a
     DIFFERENT RESULT, described in a separate test case.)

   That parenthesis is the whole reason this matters. The suite ships
   PAIRS — error-1280a-20 wants XTDE1280, error-1280a-30 wants
   FODF1280, same stylesheet — and a 3.0 processor that runs both
   fails one of them BY BEING CORRECT. 133 such cases were being run
   and 29 of them counted as failures of this engine, which is why an
   earlier attempt (reverted 2026-08-19) went looking for a way to
   make the engine answer the 2.0 code: a real fix aimed at a
   requirement that does not exist.

   Values naming no XSLT version at all return T — the XQuery
   exclusion below is a separate, older check and this must not
   silently take over its job."
  (let ((tokens '())
        (start 0))
    ;; Split on whitespace without depending on a string library.
    (loop for i from 0 to (length val)
          do (if (or (= i (length val))
                     (member (char val i) '(#\Space #\Tab #\Newline #\Return)))
                 (progn (when (> i start) (push (subseq val start i) tokens))
                        (setf start (1+ i)))))
    (let ((saw-xslt nil))
      (dolist (tok tokens (not saw-xslt))
        (when (and (>= (length tok) 6) (string= "XSLT" tok :end2 4)
                   (digit-char-p (char tok 4)) (digit-char-p (char tok 5)))
          (setf saw-xslt t)
          (let* ((ver (+ (* 10 (digit-char-p (char tok 4)))
                         (digit-char-p (char tok 5))))
                 (or-later (and (> (length tok) 6) (char= (char tok 6) #\+))))
            (when (if or-later
                      (>= +engine-xslt-version+ ver)
                      (= +engine-xslt-version+ ver))
              (return t))))))))

(defun case-spec-values (tc)
  "The <spec> values of test-case TC's dependencies and of its test-set's,
   the case's first: what TEST-DEPENDENCIES-OK-P reads, at the two levels,
   for a version (internal record of 2026-11-28)."
  (flet ((values-of (element)
           (let ((deps (find-first-child element "dependencies")))
             (and deps (loop for spec in (find-children deps "spec")
                             for v = (attr spec "value")
                             when v collect v)))))
    (append (values-of tc) (values-of (nav:parent-node tc)))))

(defun case-spec-admits-p (tc version &key any)
  "Do the <spec> values of test-case TC's dependencies and its test-set's
   (CASE-SPEC-VALUES) all admit an XSLT processor of VERSION (an integer, 30
   = 3.0), as SPEC-VALUE-APPLIES-P reads each — or, with ANY, does one of
   them that names an XSLT version (a value naming none admits every
   version, and would answer ANY for all)? The question a version band asks of a case before running it at
   another version than the engine's (internal record of 2026-11-28, decision of 2026-11-27): the driver
   checks the set's dependencies and the case's separately, and a case runs
   only when both admit it."
  (let ((+engine-xslt-version+ version))
    (if any
        (some (lambda (v) (and (search "XSLT" v) (spec-value-applies-p v))) (case-spec-values tc))
        (every #'spec-value-applies-p (case-spec-values tc)))))

(defparameter +engine-year-component-values+
  '("support negative year" "support year above 9999" "support year zero")
  "The catalog's year_component_values this engine SUPPORTS — XSD 1.1's
   whole year range: xs:date('-0001-09-05'), xs:date('10000-09-05'),
   xs:dateTime('99887766-09-05T02:23:12.987') and xs:date('0000-09-05')
   (year zero is 1 BCE in XSD 1.1) each evaluate to themselves (checked
   2026-09-28).")

(defparameter +engine-default-html-version+ "5"
  "The catalog's default_html_version this engine answers: its html
   output method writes HTML5 when the output definition names neither
   version nor html-version (%DOCTYPE-KIND's html5 arm).")

(defun declares-feature-p (element feature)
  "Does ELEMENT (a test-case or test-set) declare <feature value=FEATURE>
   in its <dependencies>, on the satisfied side (no satisfied=\"false\")?
   The streaming-fallback feature is a processor CONFIGURATION — the
   driver answers it by switching xslt::*streaming-fallback* on for the
   case, as the set's description asks (2026-10-05)."
  (let ((deps (find-first-child element "dependencies")))
    (and deps
         (some (lambda (f) (and (equal (attr f "value") feature)
                                (not (equal (attr f "satisfied") "false"))))
               (find-children deps "feature"))
         t)))

(defun xslt-optional-extension-not-loaded-p (feature)
  "Is FEATURE one an OPTIONAL extension system provides (the QT3 driver's
   +QT3-OPTIONAL-EXTENSION-FEATURES+, the one table of them) whose library
   is not registered (EVAL:FUNCTION-LIBRARY)? Then the case is skipped,
   `optional extension not loaded', classed decided scope as QT3's
   :OPTIONAL-EXTENSION-NOT-LOADED is; loaded, it runs. Until 2026-10-29 the
   feature read as met whether or not the system was loaded, so XSLT 4.0
   format-number-044a (`<feature value=\"binary\"/>', bin:pack-double) failed
   XPST0017 without EXPath Binary and passed with it (internal record of 2026-10-29 S7)."
  (let ((uri (cdr (assoc feature +qt3-optional-extension-features+ :test #'string=))))
    (and uri (not (cl-xml-vocabularies/eval:function-library uri)) t)))

(defun test-dependencies-ok-p (tc)
  "Return (values ok reason). OK is T if we can run TC; REASON explains
   skip otherwise. Dependencies live in a <dependencies> child with
   nested <spec> / <feature>.

   TC is any element carrying a <dependencies> child — a test-case OR a
   test-set. The catalog puts them at both levels and this read only
   ever ran at the case level, so a set-wide `feature=streaming`
   (declared by 91 sets) was invisible and its cases were run and
   counted as failures of an engine they do not apply to."
  (let ((deps (find-first-child tc "dependencies")))
    ;; Streaming: this driver declares the streaming FEATURE — the §19
    ;; analysis and streamed evaluation the cases exercise — so
    ;; `feature=streaming` is NOT held against a case below and
    ;; satisfied="false" skips (system-property-013). That is a separate
    ;; decision from the processor's supports-streaming ANSWER
    ;; (+XSL-SYSTEM-PROPERTIES+, src/fn/context.lisp), which is 'no'
    ;; again since 2026-10-21 (David: a claim about memory, XSLT 3.0
    ;; §27.5, that waits for the streaming census); flipping that answer
    ;; changes no case's applicability here, and system-property-012,
    ;; which asks the answer under the feature, is booked as failing
    ;; until it is 'yes' again. The ~2,100 execution
    ;; cases that shape gates (for-each/copy-of/snapshot/etc. over a
    ;; source-documented tree) run and are judged normally. The one
    ;; carve-out: XTSE3430/XTSE3155 are the §19 STREAMABILITY-ANALYSIS
    ;; errors (streamable="yes" whose body is not guaranteed-
    ;; streamable) — measured against the full catalog, these are the
    ;; ONLY two codes that co-occur with feature=streaming (155 + 2
    ;; cases; every OTHER code seen alongside feature=streaming is an
    ;; ordinary XPTY/FORG/XTTE/XTDE error the streaming machinery must
    ;; still raise correctly). A case expecting one of these two codes
    ;; is asking "does this engine analyse streamability" — which it
    ;; did not until 2026-09-07, so they were skipped here rather than
    ;; either run (a guaranteed FAIL — the body executes, no error) or
    ;; blanket-skipped with the feature (losing the ~2,100 cases this
    ;; WAS built for). LIFTED 2026-09-07 (narrative
    ;; xslt-streamability-2026-09): src/xslt/streamability.lisp analyses
    ;; XSLT 3.0 §19 at the XSLT level and raises both codes, so these
    ;; cases run like any other; the ~2,100 value cases are the
    ;; false-positive guard on that analysis.
    (unless deps (return-from test-dependencies-ok-p (values t nil)))
    ;; <enable_assertions satisfied="false"/> (assert-007) is NOT a
    ;; decline: it names the configuration the case runs under, and
    ;; %RUN-TEST-CASE-BODY binds it (CASE-ASSERTIONS-ENABLED-P). XSLT 3.0
    ;; spec:xslt-30#assertions “Assertions”: `An implementation must
    ;; provide an external mechanism to enable or disable assertion
    ;; checking'; this engine's is XSLT::*XSL-ASSERTIONS-ENABLED*, which
    ;; fn:transform already binds from its enable-assertions option. The
    ;; case was skipped here as `requires assertions disabled (not
    ;; implemented)' until internal record of 2026-11-09 S2 (2026-11-09) found the switch.
    ;; <ignore_doc_failure satisfied="true"/> (error-FODC0002a-ignore)
    ;; likewise names a configuration, not a capability: a processor that
    ;; recovers from a document() retrieval failure by ignoring it,
    ;; spec:xslt-30#func-document “fn:document”'s `may recover by ignoring
    ;; the failure'. %RUN-TEST-CASE-BODY binds the engine's option,
    ;; FN::*DOCUMENT-FAILURES-IGNORED*; the pair's other case
    ;; (error-FODC0002a, satisfied="false") runs with it off and gets
    ;; FODC0002. Skipped as `requires document() failures ignored (not
    ;; implemented)' until internal record of 2026-11-09 S2 (2026-11-09) built the option.
    ;; Check <spec>. This engine implements XSLT 3.0 / XPath 3.1, and
    ;; can serve the 2.0 regex grammar through *REGEX-DIALECT*, so any
    ;; XSLT spec level is in scope; what it genuinely lacks is named
    ;; feature by feature in *UNSUPPORTED-FEATURES* below.
    ;;
    ;; This used to skip anything mentioning XSLT30, with the comment
    ;; "XSLT 3.0 features not done" — stale since xsl:iterate, xsl:mode,
    ;; xsl:try/catch, maps/arrays and HOF shipped. The staleness was
    ;; load-bearing: 126 test-sets declare spec=XSLT30+ at SET level, so
    ;; honouring set-level dependencies under the old policy would have
    ;; skipped 126 sets including regex-syntax, which is gated at zero
    ;; failures. The wrong spec level is precisely why the set-level
    ;; dependencies could not be read.
    (dolist (spec (find-children deps "spec"))
      (let ((val (attr spec "value")))
        (when (and val (search "XQ" val) (not (search "XSLT" val))
                   (not (search "XP" val)))
          ;; XQuery-only — a different language, not a version of ours.
          (return-from test-dependencies-ok-p
            (values nil (format nil "spec=~A" val))))
        ;; A spec naming XSLT versions this processor is NOT admits a
        ;; test written for a DIFFERENT processor — see
        ;; SPEC-VALUE-APPLIES-P. This used to run every XSLT level on
        ;; the reasoning that "any XSLT spec level is in scope", which
        ;; is true of the FEATURES but not of the RESULTS: the suite
        ;; deliberately ships version-paired cases whose expected
        ;; answers differ.
        (when (and val (not *cross-version*) (not (spec-value-applies-p val)))
          (return-from test-dependencies-ok-p
            (values nil (format nil "spec=~A (not XSLT ~,1F)" val
                                (/ +engine-xslt-version+ 10.0)))))))
    ;; Check <feature> — honouring @satisfied, which says which side of
    ;; the feature the case is written FOR. satisfied="false" means the
    ;; case asserts the behaviour of a processor that LACKS the feature,
    ;; so an engine without it must RUN the case, not skip it.
    ;;
    ;; Ignoring the attribute made the suite unpassable where it offers
    ;; both answers: regex-syntax-0056 (XSD_1.1 satisfied="false",
    ;; expects FORX0002 for `[^a-d-b-c]`) is paired with 0056a
    ;; (satisfied="true", expects a match). Skipping both on the name
    ;; alone discarded the one we can actually satisfy and left the
    ;; other counted as a failure.
    ;; Pinned to a Unicode version other than ours. Case tables and
    ;; character categories move between versions, so a case asserting
    ;; Unicode 9.0's answers is asserting something this engine cannot
    ;; be right about — the QT3 driver has honoured this for a while and
    ;; this one never did.
    ;;
    ;; It is also what made the full survey impossible. `unicode-90` is
    ;; 1,460 cases, each counting matches over ~1.1 MILLION codepoints:
    ;; 14-47 s per case, about 11 hours for the set, which is where
    ;; every survey run has died. Not a pathology — measured, and the
    ;; regex layer is doing that work at a reasonable rate. It is simply
    ;; an enormous amount of work that does not apply to us.
    ;; THERE WAS AN EXEMPTION HERE, and removing it is the point.
    ;;
    ;; It read: `regex-classes` declares unicode-version 6.0 and passes
    ;; 120/120, so the dependency is a PREDICTION that a version
    ;; mismatch disqualifies the set while the gate list is a
    ;; MEASUREMENT that it does not — measurement wins, and skipping
    ;; would discard 120 verified passes.
    ;;
    ;; The measurement was of a bug. reclass.xsl decides whether it
    ;; passed with
    ;;
    ;;   <xsl:variable name="comparisons" as="element(true)*">…
    ;;   <xsl:when test="exists($comparisons)">
    ;;
    ;; and a sequence constructor under as= was binding a temporary
    ;; TREE rather than the sequence it constructs. `exists()` of a
    ;; document node is true whatever the constructor found, so the
    ;; self-check reported success without ever comparing anything.
    ;; All 120 passed vacuously, and the exemption was written to
    ;; protect them.
    ;;
    ;; With the value shape fixed the comparison runs, finds our
    ;; Unicode 15.0 classes unequal to the 3.1 / 5.2 / 6.0 references
    ;; the stylesheet ships, and says so — which is the dependency's
    ;; prediction, correct all along. The set skips, like unicode-90.
    ;; SINCE U2 (2026-10-22) the engine ships the versions these sets ask
    ;; for, so the prediction is honoured rather than refused: a SHIPPED
    ;; version is satisfied and the set runs at it (XSLT30-SET-UNICODE-
    ;; VERSION); another is not applicable. The set the named table marks
    ;; :EXPENSIVE runs only in the occasional tier — unicode-90's 1,460
    ;; cases walk the whole code space, which is tier 2's cost, not the
    ;; gate's. regex-classes was marked too until internal record of 2026-11-13 (decision of 2026-11-09):
    ;; its 120 cases, about 24 s, run in the gate at 6.0.0.
    (dolist (uv (find-children deps "unicode-version"))
      (let ((val (attr uv "value"))
            (row (assoc *current-test-set-name* +unicode-version-sets+ :test #'equal)))
        (cond ((and val (eq (nth-value 1 (shipped-unicode-version val)) :unicode-pack-absent))
               ;; an installable version whose pack this host has not built
               ;; (internal record of 2026-12-08 slice 3): not applicable here, for that reason
               (return-from test-dependencies-ok-p
                 (values nil (format nil "unicode-pack=~A not installed (tools/ucd-tables.sh pack)" val))))
              ((and val (not (shipped-unicode-version val)))
               (return-from test-dependencies-ok-p
                 (values nil (format nil "unicode-version=~A (not shipped)" val))))
              ((and row (member :expensive row) (not *unicode-tier-2*))
               (return-from test-dependencies-ok-p
                 ;; the reason LEADS with the tier, so cause-classes' prefix
                 ;; table can class it apart from a version not shipped
                 ;; (internal record of 2026-11-09, review H6: both read `unicode-version=' first
                 ;; and both were :environment)
                 (values nil (format nil "occasional tier only (tools/unicode-tier2.lisp): unicode-version=~A" val)))))))
    (dolist (feat (find-children deps "feature"))
      (let* ((val (attr feat "value"))
             (satisfied-attr (attr feat "satisfied"))
             ;; The catalog's default is satisfied="true".
             (wants (not (equal satisfied-attr "false")))
             (have (not (and val
                             (some (lambda (u) (search u val :test #'char-equal))
                                   *unsupported-features*)))))
        (when (and val wants (xslt-optional-extension-not-loaded-p val))
          (return-from test-dependencies-ok-p
            (values nil (format nil "optional extension not loaded: feature=~A" val))))
        (when (and val (not (eq wants have)))
          (return-from test-dependencies-ok-p
            (values nil (format nil "feature=~A satisfied=~A" val wants))))))
    ;; <year_component_values value=… satisfied=…>: which years the
    ;; processor's date types admit is implementation-defined within
    ;; XSD 1.1's range, and a case written for a processor WITHOUT one
    ;; of them (satisfied="false") expects FODT0001 / FORG0001 where
    ;; this engine answers the date (as-0106a…0802a, date-094a-d,
    ;; date-095a-d — 15 cases booked as failures until 2026-09-28).
    ;; +ENGINE-YEAR-COMPONENT-VALUES+ says which this engine supports;
    ;; each was checked by evaluation, not assumed.
    (dolist (yc (find-children deps "year_component_values"))
      (let* ((val (attr yc "value"))
             (wants (not (equal (attr yc "satisfied") "false")))
             (have (and val (member val +engine-year-component-values+ :test #'equal) t)))
        (when (and val (not (eq wants have)))
          (return-from test-dependencies-ok-p
            (values nil (format nil "year_component_values=~A satisfied=~A" val wants))))))
    ;; <default_html_version value=…>: the html method's version when the
    ;; stylesheet names none is implementation-defined between XSLT 2.0's
    ;; 4 and XSLT 3.0's 5; this engine's is 5 (+ENGINE-DEFAULT-HTML-
    ;; VERSION+). A case written for a default of 4 — output-0195, which
    ;; expects SERE0014 for a C1 control that HTML5 serializes as a
    ;; character reference (output-0195a) — is another processor's.
    (dolist (dh (find-children deps "default_html_version"))
      (let ((val (attr dh "value")))
        (when (and val (not (equal val +engine-default-html-version+)))
          (return-from test-dependencies-ok-p
            (values nil (format nil "default_html_version=~A" val))))))
    ;; Which of several matching package versions xsl:use-package takes
    ;; is implementation-defined (XSLT 3.0 §3.5.2); this engine takes the
    ;; HIGHEST (FIND-PACKAGE-IN-LIBRARY). A case written for a processor
    ;; that takes the lowest is another processor's (use-package-203b…
    ;; 210b); `unspecified' runs.
    (dolist (pvr (find-children deps "package_version_resolution"))
      (let ((val (attr pvr "value")))
        (when (and val (not (member val '("highest_version" "unspecified") :test #'equal))
                   (not (equal (attr pvr "satisfied") "false")))
          (return-from test-dependencies-ok-p
            (values nil (format nil "package_version_resolution=~A" val))))))
    (values t nil)))

(defun case-switch-dependency (tc ts-root local-name)
  "The <LOCAL-NAME> dependency a case runs under — the test-case's own,
   else its test-set's — as :TRUE or :FALSE by its `satisfied' attribute
   (the catalogue's default is \"true\"), or NIL when neither declares one.
   For the dependencies that name a PROCESSOR CONFIGURATION rather than a
   capability — enable_assertions, ignore_doc_failure — which the harness
   SETS for the case instead of declining it (internal record of 2026-11-09 S2)."
  (dolist (elem (list tc ts-root))
    (let* ((deps (and elem (find-first-child elem "dependencies")))
           (dep (and deps (find-first-child deps local-name))))
      (when dep
        (return (if (equal (attr dep "satisfied") "false") :false :true))))))

(defun xslt-case-output-version (tc ts-root)
  "The output version a case runs under — \"1.1\" or \"1.0\" — chosen by
   its XML-version dependency, as the QT3 driver's QT3-CASE-XML-VERSION
   chooses one for a QT3 case: the catalogue's <feature value=\"XML_1.1\"/>,
   the test-case's own, else its test-set's (misc/xml-version declares it
   for the set), satisfied (the default) \"1.1\", satisfied=\"false\"
   \"1.0\"; no such feature \"1.0\". Bound once per case as
   FN::*DEFAULT-OUTPUT-VERSION* by %RUN-TEST-CASE-BODY, which every XSLT
   label runs (xslt30-conformance, xslt30-ceilings, xslt40-gate), so an
   xsl:output that names no version is written as the case's XML version
   (internal record of 2026-11-14 decision of 2026-11-10; internal record of 2026-11-15, decision of 2026-11-14). Bound there as
   FN::*XML-CHARACTER-VERSION* too, the run's XML version: the dependency
   is the explicit host option that makes a run 1.1 (internal record of 2026-12-08, decision
   1738)."
  (dolist (elem (list tc ts-root) "1.0")
    (let* ((deps (and elem (find-first-child elem "dependencies")))
           (dep (and deps (find "XML_1.1" (find-children deps "feature")
                                :key (lambda (f) (attr f "value")) :test #'equal))))
      (when dep
        (return (if (equal (attr dep "satisfied") "false") "1.0" "1.1"))))))

;;; ===================================================================
;;; Environment resolution — source XML for the transform
;;; ===================================================================

(defvar *embedded-stylesheet-id* nil
  "The fragment identifier of an EMBEDDED principal stylesheet module
   (XSLT 3.0 §3.13), or NIL. Bound by %RUN-TEST-CASE-BODY when the
   catalog's source carries defines-stylesheet=\"true\": the stylesheet
   is then the element of that document whose id this names, not the
   document, and STYLESHEET-ROOT answers it.")

(defun stylesheet-root (stylesheet-path)
  "The node to compile as the principal stylesheet: the document at
   STYLESHEET-PATH, or — when *EMBEDDED-STYLESHEET-ID* is bound — its
   element with that id (§3.13, an embedded stylesheet module). An id
   that names nothing is a driver error, said as one. The id is an
   unqualified id or an xml:id, which the xml:id Recommendation makes an
   ID wherever it appears (the XSLT 4.0 corpus's simplified-402
   names its embedded simplified module by xml:id, day7 item 06).

   The document is read through the processor's own door for a principal
   module, XSLT:PARSE-STYLESHEET-FILE: the same parse (with its base URI),
   and a module that does not parse is XTSE0165 by analogy (internal record of 2026-11-19,
   decision of 2026-12-07). Until internal record of 2026-12-08 (decision of 2026-12-08) the driver parsed it
   itself, so the parser's refusal of a malformed XML declaration escaped
   uncoded and the catalogue's plan-0937-xmldecl-*-stylesheet cases failed."
  (let ((doc (xslt:parse-stylesheet-file stylesheet-path)))
    (if *embedded-stylesheet-id*
        (or (labels ((find-id (n)
                       (when (elt-p n)
                         (if (member *embedded-stylesheet-id*
                                     (list (attr n "id")
                                           (cl-xml-vocabularies/xslt::attr-value
                                            n "http://www.w3.org/XML/1998/namespace" "id"))
                                     :test #'equal)
                             n
                             (some #'find-id (nav:child-nodes n))))))
              (find-id (nav:document-element doc)))
            (error "driver: no element with id ~s in ~a"
                   *embedded-stylesheet-id* stylesheet-path))
        doc)))

(defun environment-defining-source (ts-root tc env-name ts-dir)
  "(FILE . ID) when the test-case's environment has a <source
   defines-stylesheet=\"true\">: the catalogue's way of saying the
   principal stylesheet is the one that source's xml-stylesheet
   processing instruction identifies. Every such source in XSLT30TS
   names a module EMBEDDED in itself (`href=\"#style3\"'); one naming
   another document is refused rather than guessed at. Until
   2026-10-05 the driver ignored the attribute: 4 cases skipped for
   \"no <stylesheet file=>\" and 10 ran their role=\"secondary\"
   stylesheet as the principal."
  (let ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                      (find-first-child tc "environment"))))
    (when env-elem
      (let ((src (find-if (lambda (s) (equal (attr s "defines-stylesheet") "true"))
                          (find-children env-elem "source"))))
        (when (and src (attr src "file"))
          (let* ((file (attr src "file"))
                 (pin (find-if (lambda (c)
                                 (and (eq (nav:node-type c) :processing-instruction)
                                      (equal (nav:local-name c) "xml-stylesheet")))
                               (nav:child-nodes (parse-xml-file (merge-pathnames file ts-dir)))))
                 (href (and pin (cl-ppcre:register-groups-bind (h)
                                    ("href\\s*=\\s*[\"']([^\"']*)[\"']" (nav:string-value pin))
                                  h))))
            (unless (and href (plusp (length href)) (char= (char href 0) #\#))
              (error "driver: ~a defines-stylesheet but its xml-stylesheet href is ~s, not a #fragment"
                     file href))
            (cons file (subseq href 1))))))))

(defun environment-stylesheet (ts-root tc env-name)
  "The stylesheet file declared by the test-case's environment, if any.

   Environments carry more than a source document: a set can share one
   stylesheet across every case in it, which is how the regex suites
   are written."
  (let ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                      (find-first-child tc "environment"))))
    (when env-elem
      ;; A role="secondary" stylesheet is one the principal REACHES
      ;; (an import, an include): never itself the principal
      ;; (embedded-stylesheet-005..015, 2026-10-05)
      (let ((stylesheet (find-if (lambda (s) (not (equal (attr s "role") "secondary")))
                                 (find-children env-elem "stylesheet"))))
        (and stylesheet (attr stylesheet "file"))))))

(defun case-principal-stylesheet (ts-root tc ts-dir test env-ref)
  "The principal stylesheet module the catalogue gives the test-case TC, as
   (values FILE EMBEDDED-ID): FILE relative to TS-DIR, EMBEDDED-ID the id of
   the element of FILE to compile when the module is embedded, else NIL —
   NIL, NIL when the catalogue names none. The rule, first that applies:
     1. the <test>'s own <stylesheet file=>;
     2. a <source defines-stylesheet=\"true\"> in the environment
        (ENVIRONMENT-DEFINING-SOURCE): that document, and the element its
        xml-stylesheet processing instruction's #fragment names — XSLT 3.0
        §3.13 Embedded Stylesheet Modules;
     3. the environment's <stylesheet> whose role is not \"secondary\"
        (ENVIRONMENT-STYLESHEET) — a secondary one is a module the
        principal reaches, never the principal itself.
   A test's <package> declarations come before all three, and are the
   caller's (REGISTER-CASE-PACKAGES registers them as it finds them).
   THE ONE OWNER of the choice (afl-fa FA2, 2026-10-17): %RUN-TEST-CASE-BODY
   made it inline and tools/emit-xslt30-corpus.lisp made its own, which had
   only rules 1 and 3 — so the Swift corpus exported in September ran
   embedded-stylesheet-005 … -015 against their role=\"secondary\"
   stylesheet (the driver itself stopped doing that on 2026-10-05), and
   the export since skipped all fifteen."
  (let ((own (let ((e (find-first-child test "stylesheet")))
               (and e (attr e "file")))))
    (if own
        (values own nil)
        (let ((defining (environment-defining-source ts-root tc env-ref ts-dir)))
          (if defining
              (values (car defining) (cdr defining))
              (values (environment-stylesheet ts-root tc env-ref) nil))))))

(defun environment-schemas-with-role (env-elem role ts-dir)
  "The <schema role=ROLE file=…> documents of ENV-ELEM, as pathnames;
   ROLE :any takes every <schema file=…> whatever its role (or none)."
  (loop for s in (find-children env-elem "schema")
        for file = (attr s "file")
        when (and file (or (eq role :any) (equal (attr s "role") role)))
          collect (merge-pathnames file ts-dir)))

(defvar *environment-schema-walks* (cl-xml-vocabularies/host:make-hash-table* :test 'eq :weakness :key)
  "Environment element → (SCOPE . ((PATHNAME ROLE VOCABULARY) …)), what
   ENVIRONMENT-WALKED-SCHEMAS answers for it. Weak on the key, as
   *FIND-CHILDREN-MEMO* is: a test set's tree is dropped after its run
   and its environments' walks with it. The driver's own, not the
   image's: nothing here is findable by namespace from outside the scope.")

(defun environment-walked-schemas (env-elem ts-dir)
  "ENV-ELEM's <schema file=…> documents, every role, walked ONCE for the
   environment into a vocabulary scope of its own: (values SCOPE ENTRIES),
   ENTRIES being (PATHNAME ROLE VOCABULARY) in document order. Every case
   that uses the environment gets the same vocabulary objects and binds
   the same scope (VALIDATE-SOURCE-DOCUMENT, ENVIRONMENT-INPUT-SCHEMAS).

   Once, because a walk is the expensive part and a set has few
   environments and many cases. The first scoped version (2026-10-11,
   earlier the same day) walked afresh for each case, twice — once to
   validate the source and once for the input schemas — where the image
   registry had made every walk after the first a merge into a vocabulary
   already built: XSLT30TS `validation' consed 3,458.9 MB against 2,342.6
   and went over its ceiling, `as', `match', `type-functions', `nodetest'
   and `strip-type-annotations' rose 6 to 16%."
  (let ((walked (or (gethash env-elem *environment-schema-walks*)
                    (setf (gethash env-elem *environment-schema-walks*)
                          (let ((xsd:*vocabulary-scope* (xsd:make-vocabulary-scope)))
                            (cons xsd:*vocabulary-scope*
                                  (loop for s in (find-children env-elem "schema")
                                        for file = (attr s "file")
                                        for path = (and file (merge-pathnames file ts-dir))
                                        for v = (and path (xsd:walk-xsd-pathname path))
                                        when v collect (list path (attr s "role") v))))))))
    (values (car walked) (cdr walked))))

(defun validate-source-document (doc env-elem mode ts-dir)
  "The catalogue's `<source … validation=\"strict|lax\">': the processor
   is to run schema validity assessment on the source document against
   the environment's role=\"source-reference\" schemas BEFORE the
   transform, so its nodes carry their type annotations (XSLT 3.0
   §3.14 / §25's `validated input'). Until 2026-09-04 the driver read
   the attribute and did nothing: 430 cases in 23 sets declare one,
   and import-schema-175's `data(foo:simpleUserElem) instance of
   foo:partNumberType' could only answer false over an untyped source.
   The parsed document is a scaffold tree, whose records take
   annotations (the same ports the result-tree validators use).
   Violations are a driver error: a catalogue source declared valid
   and found invalid is a fact to see, not to hide."
  ;; EVERY schema the environment lists, whatever its role: the
  ;; catalogue writes `<schema file="loans.xsd"/>' with no role at all
  ;; for the schema a validated source needs (streamable, validation,
  ;; as, match: 92 of 109 refusals on the first measurement were "no
  ;; top-level declaration" because only role="source-reference" was
  ;; read), and role="secondary" for the ones its namespaces reach.
  ;; Under the environment's own vocabulary scope, the one its schemas
  ;; were walked into (ENVIRONMENT-WALKED-SCHEMAS, once per environment):
  ;; the assessment finds what they xs:import by namespace there. Walked
  ;; with no scope bound until 2026-10-11, they stayed in the image
  ;; registry for every later case.
  (let* ((walked (multiple-value-list (environment-walked-schemas env-elem ts-dir)))
         (xsd:*vocabulary-scope* (first walked))
         (vocabularies (mapcar #'third (second walked))))
    (multiple-value-bind (violations root-found-p)
        (xsd:validate-instance
         doc vocabularies
         :mode mode
         :annotate (cl-xml-vocabularies/xslt::schema-validation-annotate-hook)
         :mark-insignificant-whitespace
         (cl-xml-vocabularies/xslt::schema-validation-insignificant-whitespace-hook))
      (declare (ignore root-found-p))
      (when violations
        (error "XTTE1510: source validation=~(~a~) failed:~{~%  ~a~}" mode violations)))
    doc))

(defun environment-context-source (env-elem)
  "The <source> of ENV-ELEM that supplies the CONTEXT: the one with
   role=\".\", else one with neither a role nor a uri, else NIL. THE
   ONE CHOICE behind RESOLVE-ENVIRONMENT, ENVIRONMENT-SOURCE-SELECT,
   ENVIRONMENT-SOURCE-STREAMING-P and ENVIRONMENT-SOURCE-RAW.

   The catalog schema (admin/catalog-schema.xsd, <source>): `The role
   and uri attributes indicate how the source document is made
   available ... as the context item, as the value of an external
   variable, or as a URI that can be supplied to the doc() function.'
   A source with only a uri is a doc() resource, never the context.
   Until 2026-10-12 every lookup took the FIRST <source>, so the XSLT
   4.0 corpus's snapshot-0301..0308 — two uri-only sources, an
   xsl:initial-template, no role=\".\" — ran the built-in templates
   over doc1 and answered `preambletextpostamble' (CASE-URI-SOURCE-
   RESOLVER serves those documents to doc())."
  (let ((sources (find-children env-elem "source")))
    (or (find "." sources :key (lambda (s) (attr s "role")) :test #'equal)
        (find-if (lambda (s) (and (null (attr s "role")) (null (attr s "uri"))))
                 sources))))

(defun environment-source-validation (env-elem source ts-dir)
  "The validation the catalogue asks of the context SOURCE of ENV-ELEM:
   :STRICT or :LAX from its validation= attribute; with none, :STRICT when
   the environment has a role=\"source-reference\" schema; else NIL. THE ONE
   OWNER of that rule (GV, 2026-10-21): RESOLVE-ENVIRONMENT validates a tree
   by it, and XSLT30-CASE-TRANSFORM hands it to the engine with a streamed
   source (XSLT:TRANSFORM's STREAMED-SOURCE-VALIDATION).

   No validation= but a role=\"source-reference\" schema: validated,
   strictly. The catalogue's own grammar says the default is skip, but the
   XSLT 2.0-era sets were written against a harness that validated here —
   type-functions-0101's `data(elem-date) instance of xs:date' over an
   un-annotated source, which Saxon 9.7's published results pass. Measured
   over the 13 sets with such a schema (2026-10-05): 0101/0401 fixed, none
   broken."
  (let ((v (or (attr source "validation")
               (and (environment-schemas-with-role env-elem "source-reference" ts-dir)
                    "strict"))))
    (cond ((equal v "strict") :strict)
          ((equal v "lax") :lax))))

(defun resolve-environment (ts-root tc env-name ts-dir &key (validate t))
  "Look up the <environment> named ENV-NAME at test-set level, or
   accept an inline <environment> on the test-case. Return an
   document, or NIL if no source is specified. TS-DIR is the
   directory of the test-set file (for resolving file= attributes).
   A source declared validation=\"strict\" or \"lax\" is validated
   against the environment's source-reference schemas first
   (VALIDATE-SOURCE-DOCUMENT) — unless VALIDATE is NIL: the source is
   to be handed to the engine as a stream, which validates it itself
   (XSLT30-CASE-TRANSFORM, PRINCIPAL-SOURCE-STREAMS-P; GV, 2026-10-21)."
  (let* ((env-elem (or (and env-name
                            (find-env-by-name ts-root env-name))
                       (find-first-child tc "environment"))))
    (when env-elem
      (let ((source (environment-context-source env-elem)))
        (when source
          (let* ((content (find-first-child source "content"))
                 (file (attr source "file"))
                 (validation (and validate (environment-source-validation env-elem source ts-dir)))
                 (doc (cond
                        ;; Inline content stands for a file in the
                        ;; test set's directory: its DTD's external
                        ;; entities resolve there (copy-1401's ent22.xml).
                        ;; And it HAS a base URI — the TEST-SET FILE's own:
                        ;; XSLT 3.0 §20.1 makes a relative reference read
                        ;; from a node with no base URI XTDE1162, so
                        ;; key-044's `document(a)', `a' inline, can only
                        ;; answer Success if the content has one, and
                        ;; backwards-041 asserts base-uri(//item) ends with
                        ;; `_backwards-test-set.xml' (2026-10-05).
                        (content (let* ((inline (merge-pathnames "inline.xml" ts-dir))
                                        (doc (nav:parse-xml (nav:string-value content)
                                                            :location inline)))
                                   (setf (nav:base-uri doc)
                                         (or (nav:base-uri (nav:root ts-root))
                                             (namestring inline)))
                                   doc))
                        ;; xinclude="true": the source is read WITH its
                        ;; XInclude processing done (base-uri-052)
                        ((and file (equal (attr source "xinclude") "true"))
                         (parse-xincluded-file (merge-pathnames file ts-dir)))
                        (file (parse-xml-file (merge-pathnames file ts-dir)))
                        ;; Neither: the SELECT expression IS the source,
                        ;; evaluated with no context item — id-043's
                        ;; `<source select="parse-xml('&lt;root/>')"/>'
                        ;; (it ran with no source at all until 2026-09-24).
                        ;; With a file or content, SELECT is the initial
                        ;; match selection instead (ENVIRONMENT-SOURCE-SELECT).
                        ((attr source "select")
                         (let ((items (cl-xml-vocabularies/eval:evaluate-xpath
                                       (coerce (attr source "select") '(simple-array character (*)))
                                       :environment (cl-xml-vocabularies/eval:make-environment))))
                           (find-if #'nav:node-p (if (listp items) items (list items))))))))
            (if (and doc validation)
                (validate-source-document doc env-elem validation ts-dir)
                doc)))))))

(defun environment-stylesheet-import-schemas (ts-root tc env-name ts-dir)
  "The schema documents the test-case's environment — inline on the
   case, or the test-set environment ENV-NAME refers to — declares with
   role=\"stylesheet-import\", as pathnames under TS-DIR. The
   catalogue's meaning: the processor behaves as if the stylesheet had
   imported them. Until 2026-09-03 the driver read only the
   environment's SOURCE; 63 of the 81 then-failing import-schema cases
   relied on a stylesheet-import schema their stylesheet does not name
   itself (schema068/076, testSchemaInline, schema002/004)."
  (let ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                      (find-first-child tc "environment"))))
    (when env-elem
      (environment-schemas-with-role env-elem "stylesheet-import" ts-dir))))

(defun environment-input-schemas (ts-root tc env-name ts-dir)
  "The vocabularies of the environment's INPUT schemas — a <schema> with
   no role, or role=\"source-reference\" — which the processor holds the
   way Saxon's configuration holds a schema it validated a source with.
   Bound as XSLT::*CONFIGURED-SCHEMAS* (streamable-021/042/043:
   xsl:source-document validation=\"strict\" over loans.xml, whose
   loans.xsd the stylesheet does not import).

   The environment's own walk of them (ENVIRONMENT-WALKED-SCHEMAS: once
   per environment, in a scope of its own), answered WITH the
   vocabularies they xs:import, transitively: the named schemas first,
   then those. A configuration holds the whole of a schema, and the
   transformation runs under the stylesheet's scope, not the
   environment's, so an imported namespace has to be in the list to be
   found at all. Until 2026-10-11 the walk was made with no scope bound:
   everything landed in the image registry, stayed for every later case,
   and was found there by namespace (catalog-001 and -005 validate 6,000
   documents against a schema that imports the XML namespace's)."
  (let ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                      (find-first-child tc "environment"))))
    (when env-elem
      (multiple-value-bind (scope entries) (environment-walked-schemas env-elem ts-dir)
        (let* ((named (loop for (nil role v) in entries
                            when (member role '(nil "source-reference") :test #'equal)
                              collect v))
               (held (reverse named)))
          ;; what they import, found in the environment's scope: the
          ;; schemas of the other roles are in that scope too and are not
          ;; the configuration's unless a named one imports them
          (labels ((visit (v)
                     (dolist (uri (xsd:xsd-vocabulary-imports v))
                       (let ((imported (gethash uri scope)))
                         (when (and imported (not (member imported held)))
                           (push imported held)
                           (visit imported))))))
            (mapc #'visit named))
          (nreverse held))))))

(defun find-env-by-name (ts-root env-name)
  (dolist (env (find-children ts-root "environment") nil)
    (when (equal (attr env "name") env-name)
      (return env))))

;;; ===================================================================
;;; Assertion checks
;;; ===================================================================

(defun eqname-string-p (s)
  "T iff S is written as a URI-qualified name, `Q{uri}local'."
  (and (> (length s) 2) (string= "Q{" s :end2 2) (position #\} s)))

(defun expected-error-codes (tc)
  "The <error code=…> assertions under TC's <result> (including
   inside <any-of>), as a list of bare code strings — the test
   expects the transform to RAISE one of these. Phase 2b of the
   error-first arc: without this the driver counted every
   expected-error test as :fail."
  (let ((result (find-first-child tc "result"))
        (codes '()))
    (labels ((walk (node)
               (when (elt-p node)
                 ;; <assert-serialization-error code=…> too: a processor
                 ;; may serialize while it transforms (a secondary result,
                 ;; a raw sequence's rendering), and raising the code THEN
                 ;; is the same answer as raising it at serialization
                 (when (member (nav:local-name node) '("error" "assert-serialization-error")
                               :test #'equal)
                   (let ((c (attr node "code")))
                     (when c
                       ;; strip any err: prefix in the catalog — but
                       ;; keep a URI-qualified `Q{uri}local' whole: its
                       ;; first colon is inside the URI, and cutting
                       ;; there left `//uri}local', which no raised
                       ;; code could ever match (9 cases, 2026-10-05)
                       (push (if (and (search ":" c)
                                      (not (eqname-string-p c)))
                                 (subseq c (1+ (position #\: c)))
                                 c)
                             codes))))
                 ;; An <error> under <not> is one the transform must NOT
                 ;; raise: it expects nothing.
                 (unless (equal (nav:local-name node) "not")
                   (mapc #'walk (nav:child-nodes node))))))
      (when result (walk result)))
    (nreverse codes)))

(defun raised-code-matches-p (condition expected-codes)
  "T iff CONDITION's extracted code (via the engine's own
   error-code-qname channel — typed slot, :error-code, or message
   scrape) names one of EXPECTED-CODES. The catalog's `XXXX9999' is
   its \"some error, code unspecified\" placeholder (one case in the
   suite, import-schema-203, a Saxon bug report whose expectation is
   that the mismatch is detected at all); any raised error satisfies
   it.

   An expected code written `Q{uri}local' is an EXPANDED name and is
   matched as one — namespace URI and local part both, against the
   raised error's own QName (ERROR-CODE-XPATH-QNAME, the channel
   xsl:catch reads). Every other expectation is matched on its local
   part, as before: the catalog writes those as `err:CODE' or bare."
  (let* ((qname (cl-xml-vocabularies/xslt::error-code-qname condition))
         (bare (if (position #\: qname)
                   (subseq qname (1+ (position #\: qname)))
                   qname)))
    (or (member "XXXX9999" expected-codes :test #'equal)
        (member bare expected-codes :test #'equal)
        (let* ((xq (cl-xml-vocabularies/xslt::error-code-xpath-qname condition qname))
               (expanded (format nil "Q{~A}~A"
                                 (or (cl-xml-vocabularies/fn:xpath-qname-namespace xq) "")
                                 (cl-xml-vocabularies/fn::xpath-qname-local-name xq))))
          (member expanded (remove-if-not #'eqname-string-p expected-codes)
                  :test #'equal)))))

(defvar *greedy-tally* nil
  "Per test-set tally of the greedy column: (HITS . WRONG-CODE-FAILURES),
   or NIL outside RUN-XSLT30-TEST-SET. A wrong-code failure is a case
   whose transform raised an error whose code is not among the
   expected ones; a HIT is such a case whose expected code IS in the
   greedy static-error set — the first error this engine chose differs
   from the one the suite (Saxon's ordering, in practice) expects, but
   the defect the case is about is detected. Reported only; it changes
   a verdict only for a case named in *XSLT30-MEMBERSHIP-VERDICTS*.")

(defparameter *xslt30-membership-verdicts*
  '(("package-022err"
     . "SaxonJ-HE 13.0 reports XTSE0020 (component=\"function#0\") then XTSE3050; the suite expects the second")
    ("package-200"
     . "SaxonJ-HE 13.0 reports XTSE0020 (package-version=\"'1.0.0'\") then XTSE3000; the suite expects the second")
    ;; 2026-09-27: the two remaining cases of the shape. Both expected
    ;; codes were ALREADY in the engine's set; nothing in the engine moved.
    ("key-092"
     . "SaxonJ-HE 13.0 reports XTSE1205 (xsl:key with use= and content) then XTSE0010; the suite expects the second")
    ("iterate-024"
     . "SaxonJ-HE 13.0 reports XTSE0090 (export= on xsl:param), XPST0008, then XTSE0010; the suite expects the last"))
  "Cases judged by MEMBERSHIP: a wrong-code static failure PASSES when the
   expected code is in the engine's greedy static-error set
   (GREEDY-COLUMN). XSLT 3.0 §2.9 makes the choice of the first error
   implementation-dependent, and in these cases the suite's expected code
   is NOT the first error Saxon reports either — it is one of several
   real errors, and the engine detects it. Named, not blanket, by
   decision (2026-09-27): each entry carries the evidence, and the pass
   is reported as `OK (membership …)', never as a plain OK. key-092 and
   iterate-024, the two other cases of the shape, were added the same
   day on the user's instruction.")

(defun greedy-column (stylesheet-path expected-codes)
  "The greedy column for a wrong-code failure: the stylesheet at
   STYLESHEET-PATH is compiled again under *STATIC-ERROR-POLICY* :all
   and the collected codes are compared with EXPECTED-CODES. Returns a
   short string for the FAIL line — which expected code is in the set,
   or that none is — and NIL when the greedy pass itself failed or
   collected nothing; the second value is the expected code found, or
   NIL. Tallies into *GREEDY-TALLY* when bound. XSLT 3.0 §2.9 makes the
   choice of first error implementation-dependent; this column asks
   whether the suite's choice is anywhere in ours.

   Measured 2026-09-05 over four sets: iterate-024's failure is an
   ORDERING difference (XTSE0010 is in the set behind the validator's
   XTSE0090). It runs inside the case's own package library (the
   driver rebinds and registers per case), so a package case's set is
   the real one."
  (let* ((codes (ignore-errors
                 (mapcar (lambda (e)
                           (let ((q (first e)))
                             (if (position #\: q)
                                 (subseq q (1+ (position #\: q)))
                                 q)))
                         (xslt:greedy-static-errors
                          (stylesheet-root stylesheet-path)))))
         (hit (find-if (lambda (c) (member c codes :test #'equal))
                       expected-codes)))
    (when *greedy-tally*
      (incf (cdr *greedy-tally*))
      (when hit (incf (car *greedy-tally*))))
    (values (cond ((null codes) nil)
                  (hit (format nil "greedy: ~A in {~{~A~^ ~}}" hit codes))
                  (t (format nil "greedy: none of expected in {~{~A~^ ~}}" codes)))
            hit)))

(defun xpath-normalize-space (s)
  "XPath fn:normalize-space over S: strip leading/trailing whitespace,
   collapse internal runs to a single space."
  (string-trim
   '(#\Space)
   (with-output-to-string (out)
     (let ((pending nil))
       (loop for ch across s
             do (if (member ch '(#\Space #\Tab #\Newline #\Return))
                    (setf pending t)
                    (progn (when pending (write-char #\Space out))
                           (setf pending nil)
                           (write-char ch out))))))))

;; The four specials the assertion checkers read, ahead of CHECK-ASSERTION
;; and CHECK-ASSERT-XML: a DEFVAR after its reader is an undefined-variable
;; warning on a cold compile, which the cold-compile guard fails on.
(defvar *messages* nil
  "The xsl:message documents the transform emitted, in order, for the
   duration of one case's assertions. Collected via
   XSLT:*XSL-MESSAGE-SINK*; see that variable.")

(defvar *warnings* nil
  "The processor warnings the transformation output (XSLT:*XSL-WARNING-SINK*,
   one string each), for <assert-warning>: `Asserts the processor has
   output a warning. The content of the warning cannot be tested.'
   (catalog schema).")

(defvar *secondary-results* nil
  "The transform's secondary result documents — an EQUAL hash of
   xsl:result-document/@href -> finished document — for the duration
   of one case's assertions.

   XSLT:TRANSFORM has returned these as its third value all along and
   %RUN-TEST-CASE-BODY has bound the variable all along; nothing ever
   read it. The catalog's own way of asking about them,
   <assert-result-document uri=...>, is 136 uses across the suite and
   was reported as `unsupported assertion` — an engine capability that
   works, held one hash-table lookup away from the harness that
   checks it.")

(defvar *raw-result* nil
  "The RAW result sequence, when the transformation produced one.

   XSLT 3.0 §2.3: invoking a stylesheet by calling a function makes
   that function's result the result of the transformation — a
   sequence, possibly of atomic items, not a tree. Flattened into a
   document, `2` and `\"2\"` are the same text node, and this suite
   asks which it was (`assert-type xs:integer`).")

(defvar *result-is-fragment* nil
  "True while an assertion is being checked against a document whose
   content is a FRAGMENT rather than a single element root — an
   xsl:message's RTF is the case that needs it.

   SCOPED DELIBERATELY. The first version of this made
   CHECK-ASSERT-XML treat any multi-child document as a fragment, with
   no flag. That is arguably the more correct reading, but it applies
   to all ~5,000 assert-xml comparisons in the suite, and the survey
   said so plainly: 20+ cases moved, in BOTH directions (copy +2,
   seqtor +9, but tunnel -3, mode -3, xpath-default-namespace -2) for
   a net of zero passes and one more failure. A change that large is
   not a bug fix, it is a different definition of assert-xml, and it
   is not this arc's to make. The flag confines the new behaviour to
   the documents that provably need it.

   DEFINED HERE, BEFORE CHECK-ASSERTION. It used to sit after it, so
   the assert-message arm's LET compiled as a LEXICAL binding (SBCL:
   \"using the lexical binding ... not the dynamic binding\") and
   CHECK-ASSERT-XML never saw it true: the flag was dead from the
   start. Every reader and binder must follow this form.")

(defun check-assertion (assert-elem result-doc tc &optional ts-dir compiled)
  "Return (values pass-p description). RESULT-DOC is the stp:document
   produced by our transform; ASSERT-ELEM is one of the <assert-*>
   elements under <result>. TS-DIR is the test-set directory, used to
   resolve `file=` attributes. COMPILED is the compiled stylesheet —
   only consulted by serialization-matches so it can apply xsl:output."
  (declare (ignorable tc))
  ;; The stylesheet's imported schemas are the assertion's in-scope
  ;; schema definitions, as they were the transformation's
  ;; (CALL-WITH-TRANSFORM-SCOPE). Without them an assertion such as
  ;; `/*:doc instance of schema-element(Q{…}doc)' is a static XPST0008
  ;; (XPath 3.1 §2.5.5.4) since the static analysis phase (Q1,
  ;; 2026-10-09), and the evaluator below reads that as a harness limit:
  ;; validation-1601..1607 and 1705/1706 went from OK to SKIP, fail 0.
  (let ((cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
          (if (typep compiled 'cl-xml-vocabularies/xslt::xslt-stylesheet)
              (cl-xml-vocabularies/xslt::xslt-stylesheet-imported-schemas compiled)
              cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*))
        (cl-xml-vocabularies/xsd::*vocabulary-scope*
          (or (and (typep compiled 'cl-xml-vocabularies/xslt::xslt-stylesheet)
                   (cl-xml-vocabularies/xslt::xslt-stylesheet-schema-scope compiled))
              cl-xml-vocabularies/xsd::*vocabulary-scope*)))
  (let ((tag (nav:local-name assert-elem)))
    (cond
      ((equal tag "assert-xml")
       (check-assert-xml assert-elem result-doc ts-dir tc))
      ((equal tag "assert-string-value")
       ;; Catalog schema: the normalize-space attribute DEFAULTS TO
       ;; TRUE — "both the string value of the query result and the
       ;; value of the assert-string-value element should be processed
       ;; as if by the XPath normalize-space() function before the
       ;; comparison." Discovered 2026-08-06 via the number set's
       ;; one-leading-space failures (xsl:number picture-prefix output
       ;; is spec-correct; the raw comparison was the gap).
       (let* ((normalize-p (not (equal (attr assert-elem "normalize-space")
                                       "false")))
              (expected (nav:string-value assert-elem))
              (actual (nav:string-value result-doc))
              (expected* (if normalize-p (xpath-normalize-space expected)
                             expected))
              (actual* (if normalize-p (xpath-normalize-space actual)
                           actual)))
         (values (string= expected* actual*)
                 (format nil "assert-string-value ~S vs ~S"
                         expected* actual*))))
      ((equal tag "assert-count")
       ;; The number of items in the RESULT SEQUENCE. For a tree
       ;; result that is its top-level children; for a raw result
       ;; (§2.3 function invocation) it is the sequence itself, and
       ;; counting the tree instead answered 1 for `1234,5678` —
       ;; two integers rendered as one text node.
       (let* ((expected (parse-integer (nav:string-value assert-elem)))
              (count (if *raw-result*
                         (length (cl-xml-vocabularies/eval::flatten-xpath-sequence
                                  *raw-result*))
                         (length (nav:child-nodes result-doc)))))
         (values (= expected count)
                 (format nil "assert-count ~D vs ~D" expected count))))
      ((equal tag "assert-empty")
       (values (zerop (length (nav:child-nodes result-doc)))
               "assert-empty"))
      ((equal tag "serialization-matches")
       (check-serialization-matches assert-elem result-doc compiled))
      ((equal tag "assert-serialization")
       (check-assert-serialization assert-elem result-doc compiled ts-dir))
      ((equal tag "any-of")
       ;; On failure, name the alternatives that were tried — an
       ;; any-of reports nothing useful when EVERY branch failed, which
       ;; is the only time it is reported at all.
       ;; THREE-VALUED: a branch this driver cannot evaluate answers
       ;; :SKIP, which is not a pass. Until 2026-09-28 `(when child-ok'
       ;; took :SKIP as true, so an any-of of two unsupported branches
       ;; PASSED (output-0193, 0282a, 0284 — both branches
       ;; assert-serialization-error / an unraised <error>).
       (let ((ok nil) (skipped nil) (tried '()))
         (dolist (child (find-assertion-children assert-elem))
           (multiple-value-bind (child-ok child-why)
               (check-assertion child result-doc tc ts-dir compiled)
             (push (or child-why (nav:local-name child)) tried)
             (cond ((eq child-ok :skip) (setf skipped t))
                   (child-ok (setf ok t) (return)))))
         (values (cond (ok t) (skipped :skip) (t nil))
                 (if ok "any-of"
                     (format nil "any-of/~{~a~^ | ~}"
                             (mapcar (lambda (s) (subseq s 0 (min 40 (length s))))
                                     (nreverse tried)))))))
      ((equal tag "not")
       ;; The catalog's negation: it holds when its one child does NOT.
       ;; THREE-VALUED like the combinators above: an unevaluable child
       ;; leaves the negation unevaluable. Until 2026-09-28 `not' was
       ;; no assertion at all, so a <result> holding only one looked
       ;; EMPTY — and, since EXPECTED-ERROR-CODES descended into it,
       ;; `not(any-of(error *, …))' was read as REQUIRING an error
       ;; (output-0125/0213, result-document-0271/0273/0275).
       (let ((child (first (find-assertion-children assert-elem))))
         (if (null child)
             (values :skip "not/ with no assertion")
             (multiple-value-bind (child-ok child-why)
                 (check-assertion child result-doc tc ts-dir compiled)
               (cond ((eq child-ok :skip)
                      (values :skip (format nil "not/~a" (or child-why ""))))
                     (child-ok
                      (values nil (format nil "not/~a held" (or child-why (nav:local-name child)))))
                     (t (values t "not")))))))
      ((equal tag "all-of")
       ;; Report WHICH conjunct failed, not just that one did.
       ;;
       ;; "all-of" was the top failure bucket in three different sets
       ;; (copy 21, number 14, match 7) and said nothing at all — a
       ;; composite assertion that swallows its own diagnosis makes
       ;; every one of its failures look like the same failure. The
       ;; bucketing tool groups on this string, so an opaque one costs
       ;; exactly as much as a wrong one.
       ;; THREE-VALUED, as any-of: a conjunct answering :SKIP makes the
       ;; whole :SKIP (unless another FAILED) — it was taken as a pass.
       (let ((ok t) (why "all-of"))
         (dolist (child (find-assertion-children assert-elem))
           (multiple-value-bind (child-ok child-why)
               (check-assertion child result-doc tc ts-dir compiled)
             (cond ((eq child-ok :skip)
                    (setf ok :skip
                          why (format nil "all-of/~a" (or child-why (nav:local-name child)))))
                   ((null child-ok)
                    (setf ok nil
                          why (format nil "all-of/~a" (or child-why
                                                          (nav:local-name child))))
                    (return)))))
         (values ok why)))
      ;; <assert> — an XPath expression evaluated with the RESULT as
      ;; context item, true if its effective boolean value is true.
      ;;
      ;; This is 11079 of the suite's 17955 assertion uses — 62%, and
      ;; more than twice the next most common. Unimplemented, it made
      ;; whole test-sets skip entirely (regex-syntax: 990 cases, 0 run)
      ;; and put 60% of the suite out of reach of any measurement.
      ;;
      ;; It is also the assertion this engine is best placed to
      ;; evaluate: it holds an XPath expression, and the XPath engine
      ;; underneath is at 8617/0 on QT3. The harness was the gap, not
      ;; the implementation — the same finding the QT3 arc opened with.
      ((equal tag "assert")
       (check-assert-xpath assert-elem result-doc compiled))
      ;; The result IS the boolean, rather than an expression about it.
      ((or (equal tag "assert-true") (equal tag "assert-false"))
       (let* ((want (equal tag "assert-true"))
              (value (result-singleton result-doc)))
         (values (eq (xpath-boolean-p value) want)
                 (format nil "~A: got ~S" tag value))))
      ((equal tag "assert-type")
       (check-assert-type assert-elem result-doc))
      ((equal tag "assert-eq")
       (check-assert-eq assert-elem result-doc))
      ((equal tag "assert-deep-eq")
       (check-assert-deep-eq assert-elem result-doc))
      ;; <assert-warning/>: the processor output a warning (*WARNINGS*);
      ;; unsupported until 2026-10-06, when the engine began to emit them
      ;; (warning-on-no-match / warning-on-multiple-match, XSLT 3.0 §6.6.1)
      ((equal tag "assert-warning")
       (values (and *warnings* t)
               (format nil "assert-warning: ~D warning~:P~@[ (~A)~]"
                       (length *warnings*) (first *warnings*))))
      ((equal tag "assert-serialization-error")
       (check-assert-serialization-error assert-elem result-doc compiled))
      ;; <assert-result-document uri="..."><ASSERTION/></...> — the
      ;; transform must have written a SECONDARY result document at
      ;; that URI, and that document must satisfy the contained
      ;; assertion (catalog schema: "the presence of this assertion
      ;; asserts that the test outputs a secondary result document
      ;; having the specified URI, and which (considered as an XML
      ;; document) satisfies the contained assertion").
      ;;
      ;; The URI is matched against xsl:result-document/@href as the
      ;; stylesheet wrote it, which is how the registry is keyed. A
      ;; FALLBACK on the final path segment covers the case where the
      ;; stylesheet resolved its href against a base and the catalog
      ;; states the relative form; the schema says as much ("supplied
      ;; as a relative URI, interpreted as being relative to an
      ;; implementation defined base output URI as chosen by the test
      ;; driver"), so the exact spelling is ours to decide and being
      ;; lenient here cannot mask an engine fault — a document either
      ;; was written or was not.
      ;; <assert-message><ASSERTION/></assert-message> — the transform
      ;; must have emitted an xsl:message which, CONSIDERED AS AN XML
      ;; DOCUMENT, satisfies the contained assertion (catalog schema).
      ;; ANY message may satisfy it: the schema is explicit that there
      ;; is no way to assert a message's ABSENCE and that "tests are
      ;; free to output additional messages beyond those expected",
      ;; so this is an existential over what was emitted, not a
      ;; comparison against the whole transcript.
      ((equal tag "assert-message")
       (let ((inner (first (find-assertion-children assert-elem))))
         (cond
           ((null inner)
            (values :skip "assert-message: no inner assertion"))
           ((null *messages*)
            (values nil "assert-message: the transform emitted no xsl:message"))
           (t
            ;; Each message is a TREE — same reasoning as
            ;; assert-result-document: the PRIMARY result's raw
            ;; sequence must not leak into an assertion about a
            ;; message.
            ;; An xsl:message RTF is a fragment: `It's (<b>super</b>)`
            ;; is text + element + text, and DOCUMENT-ELEMENT would
            ;; offer only the <b>. See *RESULT-IS-FRAGMENT*.
            (let ((*raw-result* nil) (*result-is-fragment* t)
                  (why nil) (all-skipped t))
              (dolist (m *messages*
                         ;; Every message answered :SKIP — the INNER
                         ;; assertion is one this driver does not
                         ;; implement, so the right answer is :SKIP
                         ;; too. Reporting FAIL here would blame the
                         ;; engine for the harness's gap, which is the
                         ;; error this whole arc has been correcting.
                         (if all-skipped
                             (values :skip (format nil "assert-message/~a" (or why "")))
                             (values nil (format nil "assert-message/~a (~D message~:P)"
                                                 (or why "") (length *messages*)))))
                (multiple-value-bind (ok w) (check-assertion inner m tc ts-dir compiled)
                  (setf why (or w why))
                  (unless (eq ok :skip) (setf all-skipped nil))
                  (when (and ok (not (eq ok :skip)))
                    (return (values t "assert-message"))))))))))
      ((equal tag "assert-result-document")
       (let* ((uri (attr assert-elem "uri"))
              (doc (and uri *secondary-results*
                        (or (gethash uri *secondary-results*)
                            (let ((tail (subseq uri (1+ (or (position #\/ uri
                                                                     :from-end t)
                                                            -1)))))
                              (loop for k being the hash-keys of *secondary-results*
                                      using (hash-value v)
                                    when (let ((kt (subseq k (1+ (or (position #\/ k :from-end t)
                                                                    -1)))))
                                           (equal kt tail))
                                      return v)))))
              (inner (first (find-assertion-children assert-elem))))
         (cond
           ((null doc)
            (values nil (format nil "assert-result-document ~S: no such ~
                                     secondary result (~{~S~^, ~})"
                                uri
                                (when *secondary-results*
                                  (loop for k being the hash-keys of *secondary-results*
                                        collect k)))))
           ((null inner)
            (values :skip (format nil "assert-result-document ~S: no inner assertion"
                                  uri)))
           (t
            ;; The secondary document is a TREE, never a raw XPath
            ;; sequence — rebind *RAW-RESULT* so assert-count and
            ;; friends count its children rather than the PRIMARY
            ;; result's sequence, which is a different answer.
            (let ((*raw-result* nil))
              (multiple-value-bind (ok why)
                  (check-assertion inner doc tc ts-dir compiled)
                (values ok (format nil "assert-result-document ~S/~a"
                                   uri (or why "")))))))))
      ;; <error code=…> reached HERE only means the transform did NOT
      ;; raise it — a raised condition never reaches check-assertion
      ;; at all (matched against EXPECTED-ERROR-CODES in the caller's
      ;; exception handler instead). So this arm can only ever fail;
      ;; its job is to say WHICH code was expected, for any-of/all-of
      ;; to report — see FIND-ASSERTION-CHILDREN's commentary.
      ((equal tag "error")
       (values nil (format nil "expected error ~A, transform succeeded"
                           (or (attr assert-elem "code") "?"))))
      (t
       (values :skip (format nil "unsupported assertion ~A" tag)))))))

(defun result-context-item (result-doc)
  "The result as an XPath context item.

   A transform's result is an STP document even when the stylesheet
   produced a single atomic value, so the assertion expression sees a
   document node and reaches the value through it — which is what the
   suite's expressions assume. Unless the transformation produced a
   RAW result, in which case that is the result and the document is
   the lossy rendering of it."
  (or *raw-result* result-doc))

(defparameter +assert-failure-preview-limit+ 500
  "Max characters of the actual result rendered into a FAILING assert's
   message (inspection-enhancements-2026-08, item 1). Not applied to
   passing messages — 11,054 plain <assert> uses across the suite, and
   a passing record must not carry a document-sized payload.")

(defun truncate-for-message (s limit)
  "S, cut to LIMIT chars with a marker naming how much was dropped —
   \"cut, N more chars\" beats a silent truncation that reads as the
   whole story."
  (if (<= (length s) limit)
      s
      (format nil "~A…[truncated, ~D more chars]"
              (subseq s 0 limit) (- (length s) limit))))

(defun assertion-namespace-bindings (assert-elem)
  "The PREFIXED namespaces in scope on ASSERT-ELEM, as an alist for
   MAKE-ENVIRONMENT's :NAMESPACE-BINDINGS — the catalog declares the
   prefixes its assertions use (`xmlns:j', `xmlns:enu' …) on the
   assertion's ancestors. The DEFAULT namespace is left out: it is the
   catalog's own, and an unprefixed name test in an assertion (`/out')
   means no namespace. Until 2026-09-28 none were passed, so every
   prefixed assertion raised XPST0081 — 36 cases, reported as a harness
   :SKIP (which all-of took for a pass until 5e8c90d5)."
  (remove-if (lambda (b) (or (null (car b)) (equal (car b) "") (equal (car b) "xml")))
             (cl-xml-vocabularies/dom:in-scope-namespace-bindings assert-elem)))

(defun evaluate-assertion-xpath (expression context-item assert-elem)
  "EXPRESSION evaluated for an assertion: CONTEXT-ITEM the result, the
   prefixes in scope on ASSERT-ELEM bound (ASSERTION-NAMESPACE-BINDINGS),
   and NO default element namespace — so `/out' is an element named out
   in no namespace. The bare XPath API is LENIENT there (an unprefixed
   name matches in any namespace, nav:*default-element-namespace* NIL);
   an assertion is not bare XPath, and the leniency let `/out' accept a
   namespaced result (2026-09-28).

   $result is bound too: the RAW result sequence when the transformation
   produced one (*RAW-RESULT*, flattened), the result otherwise. The
   catalog names it for <output tree=\"no\" result-var=\"result\"/>, and its
   tests also reference it where no output element is given (XSLT30TS
   on-empty-115b), as the reference drivers bind it; unbound until
   2026-10-06, both were skipped as XPST0008 (initial-template-004)."
  (let ((cl-xml-vocabularies/dom:*default-element-namespace* ""))
    (cl-xml-vocabularies/eval:evaluate-xpath
     (coerce expression '(simple-array character (*)))
     :environment
     (cl-xml-vocabularies/eval::env-bind-variable
      (cl-xml-vocabularies/eval:make-environment
       :context-item context-item
       :namespace-bindings (assertion-namespace-bindings assert-elem))
      "result"
      (if *raw-result*
          (cl-xml-vocabularies/eval::flatten-xpath-sequence *raw-result*)
          context-item)))))

(defun check-assert-xpath (assert-elem result-doc &optional compiled)
  "<assert>expr</assert> — true iff the expression's EBV is true.

   On FAILURE ONLY, the message also carries a truncated rendering of
   the actual result (inspection-enhancements-2026-08, item 1) — the
   castable-006 diagnosis found this driver reporting `assert
   empty(/out/failure) => :FALSE` while discarding the result document
   that held the complete answer (<failure test=\"...\"/> naming
   exactly which sub-cases). `~S` on a boolean EBV was never going to
   carry that; the RESULT is what a failure needs to show. Passing
   messages are UNCHANGED — 11,054 plain <assert> uses in the suite,
   and a passing record carrying a document-sized payload would be the
   opposite mistake.

   Serialization runs behind its OWN handler-case with a raw ~A
   fallback: a result that will not serialize must degrade to a print,
   never take the assertion itself down — the driver's own \"harness
   limit is not a failed test\" rule, applied to the renderer this
   time rather than the evaluator."
  (let ((expression (nav:string-value assert-elem)))
    (handler-case
        (let* ((value (evaluate-assertion-xpath expression (result-context-item result-doc)
                                                assert-elem))
               (ok (and (cl-xml-vocabularies/types:xpath-truthy value) t)))
          (values ok
                  (if ok
                      (format nil "assert ~A => ~S" expression value)
                      (format nil "assert ~A => ~S~%  result: ~A"
                              expression value
                              (truncate-for-message
                                (handler-case
                                    (serialize-for-assert result-doc compiled)
                                  (error (c) (format nil "~A" c)))
                                +assert-failure-preview-limit+)))))
      ;; An assertion that will not evaluate is a HARNESS limit, not a
      ;; failed test — reporting it as a failure would blame the engine
      ;; for the driver's reach.
      (error (c)
        (values :skip (format nil "assert ~A: ~A" expression (type-of c)))))))

(defun result-singleton (result-doc)
  "The single item a result document wraps, or the document itself."
  (let ((children (nav:child-nodes result-doc)))
    (if (= 1 (length children)) (first children) result-doc)))

(defun xpath-boolean-p (value)
  "T / NIL / :UNKNOWN for a result that should be a boolean."
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (nav:string-value value))))
    (cond ((equal text "true") t)
          ((equal text "false") nil)
          (t :unknown))))

(defun check-assert-type (assert-elem result-doc)
  "<assert-type>T</assert-type> — the result matches sequence type T.

   Asked through the ENGINE's own `instance of`, by building the
   expression rather than reimplementing type matching here: one type
   matcher, already conformance-tested."
  (let ((type (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (nav:string-value assert-elem))))
    (handler-case
        (let ((value (evaluate-assertion-xpath (format nil ". instance of ~A" type)
                                               (result-context-item result-doc)
                                               assert-elem)))
          (values (and (cl-xml-vocabularies/types:xpath-truthy value) t)
                  (format nil "assert-type ~A" type)))
      (error (c) (values :skip (format nil "assert-type ~A: ~A" type (type-of c)))))))

(defun check-assert-eq (assert-elem result-doc)
  "<assert-eq>E</assert-eq> — the result is a single atomic value equal
   (`eq') to the value of the XPath expression E (catalog schema).

   Asked through the ENGINE's own `eq', as CHECK-ASSERT-TYPE asks its
   `instance of': the result is the context item and the expression is
   `. eq (E)'. A raw result (§2.3 function invocation) must be ONE item;
   a tree result is atomized by `eq' itself. Unimplemented until
   2026-09-28 (initial-function-101a..h reported `unsupported
   assertion')."
  (let* ((expression (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  (nav:string-value assert-elem)))
         (raw (and *raw-result*
                   (cl-xml-vocabularies/eval::flatten-xpath-sequence *raw-result*))))
    (if (and *raw-result* (/= (length raw) 1))
        (values nil (format nil "assert-eq ~A: the result is ~D items, not one" expression (length raw)))
        (handler-case
            (let ((value (evaluate-assertion-xpath (format nil ". eq (~A)" expression)
                                                   (if raw (first raw) result-doc)
                                                   assert-elem)))
              (values (and (cl-xml-vocabularies/types:xpath-truthy value) t)
                      (format nil "assert-eq ~A" expression)))
          ;; `eq' on incomparable types is XPTY0004 — the result is NOT
          ;; equal to E, a failed assertion rather than a harness limit
          (error (c)
            (values nil (format nil "assert-eq ~A: ~A" expression c)))))))

(defun check-assert-deep-eq (assert-elem result-doc)
  "<assert-deep-eq>E</assert-deep-eq> — the result is a sequence of atomic
   values deep-equal to the value of the XPath expression E (catalog
   schema: `Asserts that the result must be a sequence of atomic values
   that is deep-equal to the supplied sequence under the rules of the
   deep-equal() function'). Asked through the ENGINE's own deep-equal,
   with the result as $result (EVALUATE-ASSERTION-XPATH). Unsupported
   until 2026-10-06 (XSLT30TS initial-function-002 skipped)."
  (let ((expression (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 (nav:string-value assert-elem))))
    (handler-case
        (let ((value (evaluate-assertion-xpath (format nil "deep-equal($result, (~A))" expression)
                                               (result-context-item result-doc)
                                               assert-elem)))
          (values (and (cl-xml-vocabularies/types:xpath-truthy value) t)
                  (format nil "assert-deep-eq ~A" expression)))
      ;; an expression that will not evaluate is a harness limit
      (error (c)
        (values :skip (format nil "assert-deep-eq ~A: ~A" expression (type-of c)))))))

(defun check-assert-serialization-error (assert-elem result-doc compiled)
  "<assert-serialization-error code=C/> — SERIALIZING the result (with
   its own output definition, as SERIALIZE-FOR-ASSERT does for the other
   serialization assertions) raises C. A transform that raised C before
   ever returning a result is matched by the caller's error handler
   (EXPECTED-ERROR-CODES reads this assertion's code too).
   Unimplemented until 2026-09-28 (output-0182..0196)."
  (let* ((raw-code (or (attr assert-elem "code") "?"))
         (code (if (search ":" raw-code) (subseq raw-code (1+ (position #\: raw-code))) raw-code)))
    (handler-case
        (let ((out (serialize-for-assert result-doc compiled)))
          (values nil (format nil "expected serialization error ~A, serialized: ~A"
                              code (truncate-for-message out 120))))
      (error (c)
        (if (raised-code-matches-p c (list code))
            (values t (format nil "serialization raised ~A" code))
            (values nil (format nil "expected serialization error ~A, got: ~A" code c)))))))

(defparameter +serialization-shaped-assertions+
  '("serialization-matches" "assert-serialization" "assert-serialization-error" "error")
  "The assertions that read the SERIALIZED result (or expect an error),
   never the tree; a case made only of these does not need a tree built
   for it.")

(defun %serialization-only-assertions-p (result-node)
  "Are RESULT-NODE's assertions, through any-of / all-of / not, all
   serialization-shaped (+SERIALIZATION-SHAPED-ASSERTIONS+)?"
  (and result-node
       (loop for n in (nav:child-nodes result-node)
             always (or (not (eq (nav:node-type n) :element))
                        (let ((name (nav:local-name n)))
                          (cond ((member name '("any-of" "all-of" "not") :test #'equal)
                                 (%serialization-only-assertions-p n))
                                (t (member name +serialization-shaped-assertions+
                                           :test #'equal))))))))

(defun serialize-for-assert (result-doc compiled)
  "Serialize RESULT-DOC per COMPILED stylesheet's xsl:output (or an
   XML default if none / if COMPILED was not returned). Returns the
   serialized string."
  ;; The result's OWN output definition first (an xsl:result-document's
  ;; format= or serialization attributes, XSLT 3.0 §25.1), then the
  ;; stylesheet's unnamed one — one question, EFFECTIVE-OUTPUT-SPEC.
  (cl-xml-vocabularies/xslt::serialize-result
    result-doc
    (cl-xml-vocabularies/xslt::effective-output-spec result-doc compiled)
    compiled))

(defun check-serialization-matches (assert-elem result-doc compiled)
  "serialization-matches: the element text is a regex. Pass iff the
   regex matches (search, not anchored) the serialized result. The
   `flags` attribute, when present, uses XPath regex-flag letters
   (`i`, `m`, `s`, `x`), each honoured."
  ;; The pattern is the element's content TRIMMED: a catalogue that
  ;; writes the regex on its own line carries the indentation as
  ;; literal characters, and `\n            <!DOCTYPE…' can match no
  ;; serialization (result-document-0219 was failing on the engine's
  ;; correct DOCTYPE, 2026-09-16). Whitespace at the pattern's edges
  ;; is the catalogue's formatting, not the assertion.
  (let* ((pattern (string-trim '(#\Space #\Tab #\Newline #\Return)
                               (nav:string-value assert-elem)))
         (flags (or (attribute-value assert-elem "flags") ""))
         (serialized (serialize-for-assert result-doc compiled))
         (case-insensitive (find #\i flags :test #'char=))
         ;; every XPath regex flag the catalog writes (F&O 3.1 §5.6.1.1):
         ;; `s' dot-all, `m' multi-line, `x' free spacing. Only `i' was
         ;; read until 2026-09-29, so result-document-0285's `.+' across
         ;; an indented serialization could not match.
         (scanner (cl-ppcre:create-scanner
                    pattern
                    :case-insensitive-mode (and case-insensitive t)
                    :single-line-mode (and (find #\s flags :test #'char=) t)
                    :multi-line-mode (and (find #\m flags :test #'char=) t)
                    :extended-mode (and (find #\x flags :test #'char=) t))))
    (values (not (null (cl-ppcre:scan scanner serialized)))
            (format nil "serialization-matches ~S ; got ~S"
                    pattern serialized))))

(defparameter +xhtml-dtd-inline-elements+
  '("a" "abbr" "acronym" "applet" "b" "basefont" "bdo" "big" "br" "button"
    "cite" "code" "del" "dfn" "em" "font" "i" "iframe" "img" "input" "ins"
    "kbd" "label" "map" "object" "q" "s" "samp" "script" "select" "small"
    "span" "strike" "strong" "sub" "sup" "textarea" "tt" "u" "var")
  "The union of the XHTML 1.0 DTDs' %inline — Serialization 3.1 §6.1.4's
   first clause for what an indenting serializer must not add whitespace
   beside. Derived from the DTDs HERE, not shared with the engine's table
   (src/dom/piece-xml.lisp), on purpose: where the two disagree the
   comparison fails instead of confirming itself.")

(defparameter +xhtml-formatted-elements+
  '("pre" "script" "style" "title" "textarea")
  "Serialization 3.1 §6.1.4's formatted elements: no whitespace may be
   added or removed INSIDE one, so their content compares byte-exact.")

(defun normalize-conformant-whitespace (s)
  "S with the whitespace an indenting serializer MAY differ in made
   uniform, so an assert-serialization compares what the REC fixes and
   not one processor's indent style — the catalogue schema's own
   allowance (admin/catalog-schema.xsd, assert-serialization: drivers
   are free to ignore differences capable of being produced by a
   conformant implementation). Serialization 3.1 §5.1.4 / §6.1.4: a
   serializer may add whitespace only before or after an element or
   adjacent to existing whitespace, never beside an inline element nor
   inside a formatted element. So: a whitespace-only run between two
   tags neither of which is an inline element is DROPPED (as are runs
   at either end of the document); any other run containing a newline
   collapses to ONE SPACE; a formatted element's content is copied
   byte-exact. Applied to both sides it can only turn a failing
   comparison into a passing one, and a space beside an inline element
   stays a difference. Added 2026-09-06 for validation-0201, where
   every line of the diff left after the engine fixes was Saxon's
   3-space indent."
  (let ((n (length s))
        (out (make-string-output-stream))
        (last-tag nil)                  ; local name of the tag just closed by `>'
        (i 0))
    (labels ((ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
             (tag-name-at (k)
               ;; K is at `<'. The local name of the element tag there;
               ;; NIL for a comment, PI or doctype.
               (let ((j (1+ k)))
                 (when (and (< j n) (char= (char s j) #\/)) (incf j))
                 (when (and (< j n) (or (alpha-char-p (char s j)) (char= (char s j) #\_)))
                   (let ((start j))
                     (loop while (and (< j n) (not (ws-p (char s j)))
                                      (not (member (char s j) '(#\> #\/))))
                           do (incf j))
                     (let* ((name (subseq s start j))
                            (colon (position #\: name)))
                       (string-downcase (if colon (subseq name (1+ colon)) name)))))))
             (inline-p (name)
               (and name (member name +xhtml-dtd-inline-elements+ :test #'string=)))
             (formatted-p (name)
               (and name (member name +xhtml-formatted-elements+ :test #'string=)))
             (end-of-formatted (name k)
               ;; the index just past the `</name …>' closing the formatted
               ;; element whose start tag ends before K; N when unclosed
               (let ((close (concatenate 'string "</" name)))
                 (loop for p = (search close s :start2 k :test #'char-equal)
                         then (search close s :start2 (1+ p) :test #'char-equal)
                       while p
                       do (let ((q (position #\> s :start p)))
                            (when q (return (1+ q))))
                       finally (return n)))))
      (loop while (< i n)
            do (let ((c (char s i)))
                 (cond
                   ((char= c #\<)
                    (let* ((name (tag-name-at i))
                           (end-p (and (< (1+ i) n) (char= (char s (1+ i)) #\/)))
                           (close (or (position #\> s :start i) (1- n))))
                      (cond
                        ((and name (formatted-p name) (not end-p)
                              (> close i)
                              (not (char= (char s (1- close)) #\/)))
                         (let ((stop (end-of-formatted name (1+ close))))
                           (write-string s out :start i :end stop)
                           (setf i stop last-tag name)))
                        (t
                         (write-string s out :start i :end (1+ close))
                         (setf i (1+ close) last-tag name)))))
                   ((ws-p c)
                    (let ((j i))
                      (loop while (and (< j n) (ws-p (char s j))) do (incf j))
                      (let* ((after-tag (and (> i 0) (char= (char s (1- i)) #\>)))
                             (before-tag (and (< j n) (char= (char s j) #\<)))
                             (next-name (and before-tag (tag-name-at j)))
                             (run (subseq s i j))
                             ;; newline first, then only indentation: the
                             ;; shape an indenter ADDS, as opposed to a
                             ;; run that begins with the document's own
                             ;; space and had a newline added beside it
                             (pure-indentation (member (char run 0) '(#\Newline #\Return))))
                        (cond
                          ((or (= i 0) (= j n)) nil)
                          ;; between two tags, neither inline: an indent
                          ((and after-tag before-tag
                                (not (inline-p last-tag)) (not (inline-p next-name)))
                           nil)
                          ;; pure indentation beside text or a non-inline
                          ;; tag, with no inline tag on either side: Saxon
                          ;; indents before a block's end tag after text
                          ;; ("States.⏎      </p>"); an indent beside an
                          ;; inline tag is NOT dropped, so `<p>⏎<a>' stays
                          ;; a difference from `<p><a>'
                          ((and pure-indentation
                                (not (and after-tag (inline-p last-tag)))
                                (not (and before-tag (inline-p next-name))))
                           nil)
                          ((find #\Newline run) (write-char #\Space out))
                          (t (write-string run out))))
                      (setf i j)))
                   (t (write-char c out) (incf i)))))
      (get-output-stream-string out))))

(defun check-assert-serialization (assert-elem result-doc compiled
                                                 &optional ts-dir)
  "assert-serialization: compare serialized output against expected.
   The expected string may be the element's inner text OR the contents
   of an external file (via `file=` attribute) — the test suite uses
   files for anything bigger than a few characters.

   `normalize-space=\"yes\"` trims leading/trailing whitespace before
   comparing; helpful for expected files that have a trailing newline
   our serializer won't emit.

   When the stylesheet's output is INDENTED and the method is xml,
   xhtml or html, both sides go through NORMALIZE-CONFORMANT-WHITESPACE
   first: the catalogue schema lets a driver ignore differences a
   conformant serializer could produce, and an indent width is one.
   Unindented output compares byte-exact, as before."
  (let* ((file-attr (attribute-value assert-elem "file"))
         (expected-raw
           (cond
             ((and file-attr ts-dir)
              ;; in its declared encoding; a file that cannot be read so
              ;; is a harness error, a :SKIP — until internal record of 2026-11-04 S3 it was
              ;; "", which an empty result passed (s3/before.log, C3)
              (handler-case (read-expected-file (merge-pathnames file-attr ts-dir)
                                                (attribute-value assert-elem "encoding"))
                (expected-file-unreadable (c)
                  (return-from check-assert-serialization
                    (values :skip (format nil "assert-serialization: ~a" c))))))
             (t (nav:string-value assert-elem))))
         (expected (strip-xml-declaration expected-raw))
         (actual (strip-xml-declaration
                   (serialize-for-assert result-doc compiled)))
         (norm (equal (attribute-value assert-elem "normalize-space")
                      "yes"))
         ;; The definition that serialized THIS result — a
         ;; result-document's own (format= / method=, XSLT 3.0 §25.1)
         ;; before the stylesheet's unnamed one.
         (spec (cl-xml-vocabularies/xslt::effective-output-spec
                result-doc compiled))
         (method (or (attribute-value assert-elem "method")
                     (and spec (string-downcase
                                (symbol-name
                                 (cl-xml-vocabularies/xslt::xslt-output-spec-method spec))))
                     "xml"))
         (conformant-ws (and spec
                             (cl-xml-vocabularies/xslt::xslt-output-spec-indent spec)
                             (member method '("xml" "xhtml" "html")
                                     :test #'string-equal))))
    (let ((e (if norm (string-trim '(#\Space #\Tab #\Newline #\Return) expected)
                 expected))
          (a (if norm (string-trim '(#\Space #\Tab #\Newline #\Return) actual)
                 actual)))
      (when conformant-ws
        (setf e (normalize-conformant-whitespace e)
              a (normalize-conformant-whitespace a)))
      (values (string= e a)
              (format nil "assert-serialization~:[~; (indent-normalised)~] ~S vs ~S"
                      conformant-ws
                      (if (> (length e) 80) (concatenate 'string (subseq e 0 77) "...") e)
                      (if (> (length a) 80) (concatenate 'string (subseq a 0 77) "...") a))))))

(defun find-assertion-children (elem)
  "Every assertion child: `assert-*`, plus the bare `assert`, the
   combinators, and `error`.

   `assert` was missing from this test, which is why a <result>
   containing only one looked EMPTY and the case was reported as
   \"no assertion in <result>\" — the assertion handler for it was
   never reached. A whitelist that matches by prefix quietly excludes
   the one member with no suffix, and it happens to be 62% of the
   suite's assertions.

   `error` was missing for the same shape of reason, one layer down:
   <any-of><error code=\"X\"/><error code=\"Y\"/></any-of> is a real
   catalog pattern (error-0044ab and siblings), and when the transform
   SUCCEEDS instead of raising — the only case where check-assertion
   ever sees this any-of at all, since a raised condition is caught
   and matched against EXPECTED-ERROR-CODES upstream, never reaching
   here — the any-of's own dolist walked ZERO children (both were
   <error>, neither whitelisted), so `tried` stayed empty and the
   failure printed as bare \"any-of/\" with nothing after the slash.
   Diagnostically-empty, exactly the shape the driver-reporting-gap
   arc fixed for missing lines this morning — this one hides behind a
   PRINTED but content-free line instead."
  (remove-if-not
    (lambda (c)
      (and (elt-p c)
           (let ((n (nav:local-name c)))
             (or (search "assert-" n)
                 (equal n "assert")
                 (equal n "any-of") (equal n "all-of") (equal n "not")
                 (equal n "error")
                 (equal n "assert-result-document")
                 (equal n "assert-message")
                 ;; serialization-matches was NOT here until 2026-09-16
                 ;; (json-serialization arc): CHECK-ASSERTION handled it
                 ;; at the top level, but inside an any-of / all-of the
                 ;; combinator walked ZERO children and PASSED vacuously
                 ;; — output-0702 (all-of over three regexes) was green
                 ;; with nothing checked, and output-0704 (any-of) failed
                 ;; as bare "any-of/". The catalog's own name for the
                 ;; assertion, as the docstring's `error' story above.
                 (equal n "serialization-matches")))))
    (nav:child-nodes elem)))

(defun whitespace-only-text-node-p (node)
  (and (eq (nav:node-type node) :text)
       (every (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return)))
              (nav:string-value node))))

(defun significant-top-level-children (kids)
  "The top-level children that take part in an assert-xml comparison
   — the SAME question CHECK-ASSERT-XML asks of the result document,
   asked of the expected one: exactly one child that is not
   whitespace-only text means the classic single-root shape, and only
   that child compares; zero or two-or-more means a real fragment and
   every child, whitespace included, compares.

   Until 2026-09-02 this was asked of the result side only. An
   expected .out file that ends in a newline (34 of the suite's 721
   do; 19 cases reference one) wraps into `<wrap>...</out>\n</wrap>`
   and the newline is a second top-level text child — so a result
   that matched the file byte for byte was `expected 2 childs, got
   1`. collations-0601 sat red for four arcs under the name `the
   harness whitespace diff', which was true and never measured."
  (let ((significant (remove-if #'whitespace-only-text-node-p kids)))
    (if (= (length significant) 1) significant kids)))

(defun expected-xml-version (text &optional xml-version)
  "The XML version an assert-xml expectation TEXT is read under: XML-VERSION
   (the XSLT 3.0 catalog's @xml-version) or, absent that, the version of the
   text's own leading declaration — up to its first `?>', read by
   DOM:XML-DECLARATION-VALUE (internal record of 2026-11-15, decision of 2026-11-14) — else \"1.0\". The
   one reading PARSE-EXPECTED-XML parses by and ASSERT-XML-NAMESPACE-DIVERGENCE
   compares by (internal record of 2026-11-30): only a 1.1 text can undeclare a prefix."
  (let ((end (and (eql 0 (search "<?xml" text)) (search "?>" text))))
    (or xml-version
        (and end
             (cl-xml-vocabularies/dom:xml-declaration-value
              (host:string-to-octets (subseq text 0 (+ end 2)) :external-format :utf-8)
              "version"))
        "1.0")))

(defun parse-expected-xml (text &key xml-version (wrap-start "<wrap>"))
  "An assert-xml expectation TEXT (an external file's text, or the
   assertion's own) parsed as both drivers compare it: its leading XML
   declaration stripped (STRIP-XML-DECLARATION), the rest wrapped in
   WRAP-START ... </wrap>, and the wrapper parsed under the XML version
   XML-VERSION (the XSLT 3.0 catalog's @xml-version) or, absent that, the
   expected text's own declaration's — the one STRIP-XML-DECLARATION strips,
   up to its first `?>', read by DOM:XML-DECLARATION-VALUE (internal record of 2026-11-15,
   decision of 2026-11-14; until then `version=\"1.1\"' within the text's first 60
   characters, which read a root element's version attribute and missed
   `version = \"1.1\"'; over the three corpora the two agreed on every
   expectation, internal record of 2026-11-15/s1-survey.txt) — with `<?xml version=\"1.1\"?>'
   before it for 1.1. A file
   declared 1.1 is read by 1.1's rules: its C0 control references, prefix
   undeclarations, and the NEL, LS and CR NEL of XML 1.1 §2.11. THE ONE OWNER of the
   expected side for CHECK-ASSERT-XML and the QT3 / QT4 driver's
   assert-xml (internal record of 2026-11-14, decision of 2026-11-13); the QT3 driver wrapped the
   stripped text with no declaration until then, so a 1.1 file's NEL was
   compared as 1.0 text — no QT3 or QT4 expected file declares 1.1 (the
   corpus survey of internal record of 2026-11-14), so no case moved."
  (let ((version (expected-xml-version text xml-version)))
    (nav:parse-xml
     (concatenate 'string
                  (if (equal version "1.1") "<?xml version=\"1.1\"?>" "")
                  wrap-start (strip-xml-declaration text) "</wrap>"))))

(defun assert-xml-in-scope-namespaces (element &optional ignore-bindings)
  "ELEMENT's in-scope namespaces as assert-xml compares them: (PREFIX . URI)
   strings, the nearest declaration of each prefix winning, an undeclared
   default (URI \"\"), the implicit xml binding and each of IGNORE-BINDINGS
   left out, sorted by prefix. internal record of 2026-11-29 (decision of 2026-11-29) wrote it for the QT3
   driver (QT3-IN-SCOPE-NAMESPACES); internal record of 2026-11-30 made it the one reading both
   drivers' assert-xml compare by."
  (let ((seen '()))
    (dolist (b (nav:in-scope-namespace-bindings element))
      (let ((prefix (if (car b) (string (car b)) "")))
        (unless (assoc prefix seen :test #'string=)
          (push (cons prefix (or (cdr b) "")) seen))))
    (sort (remove-if (lambda (b) (or (string= (cdr b) "") (string= (car b) "xml")
                                     (member b ignore-bindings :test #'equal)))
                     seen)
          #'string< :key #'car)))

(defun assert-xml-written-namespaces (bindings inherited)
  "BINDINGS, an element's in-scope namespaces (ASSERT-XML-IN-SCOPE-NAMESPACES),
   as an XML 1.0 text can write them under a parent whose bindings so read are
   INHERITED: a prefix the parent binds and the element does not is read as
   bound on the element too, since Namespaces in XML 1.0 §3 Declaring
   Namespaces, `Namespace constraint: No Prefix Undeclaring — In a namespace
   declaration for a prefix (i.e., where the NSAttName is a PrefixedAttName),
   the attribute value MUST NOT be empty': no XML 1.0 element lacks a prefix
   its parent binds. The default namespace is not read so — xmlns=\"\"
   undeclares it in XML 1.0 — and only Namespaces in XML 1.1 provides `a
   mechanism ... for undeclaring prefixes' (Namespaces in XML 1.1 Appendix D).
   internal record of 2026-11-30 (internal record of 2026-11-30 R2: QT4 K2-CopyNamespacesProlog-5)."
  (sort (append (copy-list bindings)
                (remove-if (lambda (b) (or (string= (car b) "")
                                           (assoc (car b) bindings :test #'string=)))
                           inherited))
        #'string< :key #'car))

(defun assert-xml-namespace-divergence (expected result &key ignore-prefixes xml-1.1 ignore-bindings
                                                              input-names)
  "The first element whose in-scope namespaces differ between EXPECTED and
   RESULT — two node lists TREES-EQUAL-P has already found equal, so their
   elements correspond one to one in document order — as a description, or
   NIL. Both catalogues' assert-xml: `Asserts the result of the query by
   providing a serialization of the expression result' and `The assertion is
   true if the result of parsing and canonicalizing the XML given in the body
   of the assert-xml element is the same (byte-for-byte) as the result of
   canonicalizing the XML result of the query' (QT3 catalog-schema.xsd and
   xslt30-test catalog-schema.xsd, assert-xml); a canonical form writes each
   element's namespace nodes, and decision of 2026-11-29 (internal record of 2026-11-29) takes that
   reading.

   The expected is a TEXT, and an XML 1.0 text cannot say that an element
   lacks a prefix its parent binds; so unless XML-1.1 (the expected is read
   as XML 1.1, EXPECTED-XML-VERSION) each element is compared as XML 1.0
   writes it (ASSERT-XML-WRITTEN-NAMESPACES), from the top of the compared
   trees down: an element that lacks a binding only its parent holds is no
   divergence, one that holds an extra binding, or lacks one at the top,
   is (internal record of 2026-11-30, which reads the RESULT so rather than the expected through
   XML 1.1's undeclarations: internal record of 2026-11-30 R2). IGNORE-PREFIXES, the assertion's
   ignore-prefixes=\"true\", compares the URIs alone; IGNORE-BINDINGS are
   bindings neither side is compared on (the XSLT driver's wrapper's
   xmlns:x='x').

   INPUT-NAMES, when given (a table of the names the case's inputs spell:
   the XSLT driver's CASE-INPUT-NAMES), frees the prefixes namespace fixup
   invents (internal record of 2026-12-06, decision of 2026-12-06). XSLT 3.0 §5.7.3 Namespace Fixup:
   `The actual namespace nodes that are added to the tree by the namespace
   fixup process are implementation-dependent', and fixup `may, if
   necessary to resolve conflicts, change the namespace prefix contained in
   the QName value that holds the name of an element or attribute node'. A
   non-empty prefix no input spells can only have been invented by the
   processor that wrote the tree, so such a binding is compared by its URI
   alone; every other binding — the default namespace, a prefix a literal
   result element, a lexical QName, xsl:namespace or a source document
   gives — compares exactly as before. The bindings are still compared as a
   multiset: a different URI, a missing or an extra declaration, or an
   input's prefix replaced by an invented one is a divergence. Absent (the
   QT3 / QT4 driver), every prefix compares exactly."
  (labels ((elements (nodes)
             (let ((out '()))
               (labels ((walk (n inherited)
                          (when (eq (handler-case (nav:node-type n) (error () nil)) :element)
                            (let* ((own (assert-xml-in-scope-namespaces n ignore-bindings))
                                   (written (if xml-1.1 own (assert-xml-written-namespaces own inherited))))
                              (push (cons n written) out)
                              (dolist (c (nav:child-nodes n)) (walk c written))))))
                 (dolist (n nodes) (walk n '())))
               (nreverse out)))
           (compared (bindings)
             (cond (ignore-prefixes
                    (sort (remove-duplicates (mapcar #'cdr bindings) :test #'string=) #'string<))
                   (input-names
                    ;; an invented prefix (no input spells it) as "#fixup",
                    ;; which no NCName can be, so it meets only another
                    (sort (mapcar (lambda (b)
                                    (if (or (string= (car b) "") (gethash (car b) input-names))
                                        b
                                        (cons "#fixup" (cdr b))))
                                  bindings)
                          (lambda (x y)
                            (or (string< (car x) (car y))
                                (and (string= (car x) (car y)) (string< (cdr x) (cdr y)))))))
                   (t bindings))))
    (let ((es (elements expected)) (rs (elements result)))
      (when (= (length es) (length rs))
        (loop for (e . eb) in es
              for (nil . rb) in rs
              for want = (compared eb)
              for got = (compared rb)
              unless (equal want got)
                return (let ((*print-pretty* nil))
                         (format nil "in-scope namespaces of <~a>: expected ~s, got ~s"
                                 (nav:local-name e) want got)))))))

(defun case-input-names (tc ts-dir)
  "Every name the inputs of the test-case TC spell, as an EQUAL hash table
   whose keys are the tokens: maximal runs of NCName characters (letters,
   digits, `_', `-', `.', `·'), each also split at `-' and `.'. The inputs:
   TC's <test> and <environment> (inline content and every attribute value),
   the shared environment its @ref names in the test set, every file any of
   them names by @file (resolved against TS-DIR), and every file those name
   in turn — by href, file or schema-location, or as the literal argument
   of doc, document, unparsed-text, unparsed-text-lines, json-doc,
   doc-available or collection — read as UTF-8, else ISO-8859-1. TC's
   <result>, which holds the expected answer, is not read.

   ASSERT-XML-NAMESPACE-DIVERGENCE's INPUT-NAMES (internal record of 2026-12-06, decision of 2026-12-06):
   a prefix bound in a result tree that no input spells was invented by the
   processor that wrote the tree — XSLT 3.0 §5.7.3 Namespace Fixup. The
   reading errs toward spelling more (a name in a comment, a URI's words, a
   function's name all count), so that a prefix the stylesheet fixes is never
   taken for an invented one; the one way past it is a prefix computed from
   pieces no input spells whole (concat, substring, generate-id), which
   internal record of 2026-12-06's REPORT names."
  (let ((names (make-hash-table :test 'equal))
        (read '())
        (ts-root (nav:parent-node tc)))
    (labels ((note (token)
               (setf (gethash token names) t)
               (dolist (piece (cl-ppcre:split "[.\\-]" token))
                 (setf (gethash piece names) t)))
             (spell (text)
               (let ((start nil))
                 (loop for i from 0 to (length text)
                       for c = (and (< i (length text)) (char text i))
                       do (if (and c (or (alphanumericp c) (find c "_-.·")))
                              (unless start (setf start i))
                              (when start
                                (note (subseq text start i))
                                (setf start nil))))))
             (text-of (path)
               (or (ignore-errors (uiop:read-file-string path :external-format :utf-8))
                   (ignore-errors (uiop:read-file-string path :external-format :latin-1))))
             (spell-file (path)
               (let ((true (and path (ignore-errors (probe-file path)))))
                 (when (and true (pathname-name true)
                            (not (member true read :test #'equal))
                            (< (length read) 200))
                   (push true read)
                   (let ((text (text-of true)))
                     (when text
                       (spell text)
                       (cl-ppcre:do-register-groups (attribute-ref call-ref)
                           ("(?:href|file|schema-location)\\s*=\\s*[\"']([^\"'{}#]+)[\"']|(?:doc|document|unparsed-text|unparsed-text-lines|json-doc|doc-available|collection)\\s*\\(\\s*[\"']([^\"']+)[\"']"
                            text)
                         (spell-file (ignore-errors
                                      (merge-pathnames (or attribute-ref call-ref) true)))))))))
             (spell-element (e)
               (dolist (a (nav:axis-attribute e))
                 (spell (nav:string-value a))
                 (when (equal (nav:local-name a) "file")
                   (spell-file (ignore-errors (merge-pathnames (nav:string-value a) ts-dir)))))
               (dolist (c (nav:child-nodes e))
                 (cond ((elt-p c) (spell-element c))
                       ((text-p c) (spell (nav:string-value c)))))))
      (dolist (child (nav:child-nodes tc))
        (when (and (elt-p child)
                   (member (nav:local-name child) '("test" "environment") :test #'string=))
          (spell-element child)))
      (let* ((env (find-first-child tc "environment"))
             (shared (and env (attr env "ref") ts-root (find-env-by-name ts-root (attr env "ref")))))
        (when shared (spell-element shared)))
      names)))

(defun check-assert-xml (assert-elem result-doc &optional ts-dir tc)
  "Parse the expected XML (CDATA content or `file=` pointing to an
   external .out) and compare structurally to RESULT-DOC's tree.
   TC, the test-case, lets the in-scope namespaces' comparison free the
   prefixes namespace fixup invented (CASE-INPUT-NAMES; internal record of 2026-12-06).

   Unwraps the synthetic `_xsl-result` wrapper installed by the
   result builder for fragment-shaped results (text-only, multi-
   element, or mixed).

   A result document's top-level children can be genuinely
   fragment-shaped (XSLT 3.0's principal result is a SEQUENCE of
   items, not one mandatory root — e.g. copy-2901's leading comment
   before its <out/>) OR they can be a single meaningful element
   flanked by INCIDENTAL whitespace-only text (a leading `<xsl:text>`
   before the real content, as common as it is unremarkable — e.g.
   tunnel-0401's stylesheets). These need DIFFERENT comparisons: a
   real fragment compares every child; the whitespace-flanked case
   compares only the one significant child, exactly like the old
   single-document-element assumption did — it just used to get
   there by accident (DOCUMENT-ELEMENT skips non-element children by
   construction) rather than by asking the right question.
   WHITESPACE-ONLY-TEXT-NODE-P is that question, asked directly:
   count children that are not incidental whitespace; if there is
   exactly one, compare only it; otherwise it is a real fragment (0,
   or 2+, meaningful top-level items) and every child participates.
   Measured against the naive \"any document with >1 child is a
   fragment\" version (item 6 of backlog_xslt30_ledger_drain.md): that
   version gained copy +2 / seqtor +9 but broke tunnel −3 / mode −3 /
   xpath-default-namespace −2, ALL of them this exact leading-
   xsl:text shape. This version keeps the gains without the losses —
   verified below, not assumed."
  (let* ((file-ref (attr assert-elem "file"))
         (text (cond
                 (file-ref
                  ;; a harness error, a :SKIP — until internal record of 2026-11-04 S3 a FAILURE,
                  ;; which blamed the engine for the driver's missing oracle
                  (handler-case
                      (read-expected-file (merge-pathnames file-ref
                                                           (or ts-dir
                                                               *xslt30-root*))
                                          (attr assert-elem "encoding"))
                    (expected-file-unreadable (c)
                      (return-from check-assert-xml
                        (values :skip (format nil "assert-xml: ~a" c))))))
                 (t (nav:string-value assert-elem))))
         ;; Parsed under the catalog's @xml-version or the file's own
         ;; declaration, the declaration stripped and the rest wrapped:
         ;; PARSE-EXPECTED-XML, which the QT3 driver shares (internal record of 2026-11-14)
         (expected-doc
           (handler-case
               (parse-expected-xml text :xml-version (attr assert-elem "xml-version")
                                        :wrap-start "<wrap xmlns:x='x'>")
             (error (c)
               (return-from check-assert-xml
                 (values nil (format nil "expected XML unparseable: ~A" c)))))))
    (let* ((expected-wrapper (nav:document-element expected-doc))
           (result-root (nav:document-element result-doc))
           (result-kids (nav:child-nodes result-doc))
           (significant-kids (remove-if #'whitespace-only-text-node-p result-kids))
           (actual-children
             (cond
               ((and result-root
                     (equal (nav:local-name result-root) "_xsl-result"))
                (nav:child-nodes result-root))
               ;; See *RESULT-IS-FRAGMENT*.
               (*result-is-fragment* result-kids)
               ;; Exactly one non-whitespace top-level child: the
               ;; classic single-root shape, whatever incidental
               ;; whitespace text flanks it.
               ((= (length significant-kids) 1) significant-kids)
               ;; Zero, or two-or-more, significant children: a real
               ;; fragment (or a genuinely empty result) — every
               ;; child, whitespace included, participates.
               (result-kids result-kids)
               (t nil))))
      (multiple-value-bind (ok divergence)
          (trees-equal-p (significant-top-level-children (nav:child-nodes expected-wrapper))
                         actual-children)
        ;; …and each element's in-scope namespaces, as the QT3 driver's
        ;; assert-xml compares them (ASSERT-XML-NAMESPACE-DIVERGENCE; internal record of 2026-11-30,
        ;; decision of 2026-11-29): the expected read as its XML version writes it,
        ;; the wrapper's own xmlns:x='x' compared on neither side
        ;; — and, where they differ, again with the prefixes no input of
        ;; the case spells compared by their URIs alone: the prefixes
        ;; namespace fixup invented (CASE-INPUT-NAMES; internal record of 2026-12-06, decision
        ;; 1506), the inputs read only for a case that diverges
        (let ((ns (and ok
                       (flet ((divergence (&optional input-names)
                                (assert-xml-namespace-divergence
                                 (significant-top-level-children (nav:child-nodes expected-wrapper))
                                 actual-children
                                 :ignore-prefixes (equal (attr assert-elem "ignore-prefixes") "true")
                                 :xml-1.1 (equal (expected-xml-version text (attr assert-elem "xml-version")) "1.1")
                                 :ignore-bindings '(("x" . "x"))
                                 :input-names input-names)))
                         (let ((exact (divergence)))
                           (if (and exact tc)
                               (divergence (case-input-names tc (or ts-dir *xslt30-root*)))
                               exact))))))
          (when ns
            (return-from check-assert-xml (values nil (format nil "assert-xml: ~a" ns)))))
        (values ok
                (if ok
                    "assert-xml"
                    ;; until internal record of 2026-12-07 (decision of 2026-12-07(a)) a `produced by'
                    ;; line followed, from the result-provenance tables no
                    ;; transform has written since internal record of 2026-12-06
                    (or divergence "assert-xml")))))))

(defun strip-xml-declaration (text)
  "Drop a leading `<?xml ...?>` processing instruction if present —
   can't nest inside a wrapping element during assert-xml parsing."
  (cond
    ((and (>= (length text) 5)
          (string= text "<?xml" :end1 5))
     (let ((end (search "?>" text)))
       (if end
           (string-left-trim '(#\Space #\Tab #\Newline #\Return)
                             (subseq text (+ end 2)))
           text)))
    (t text)))

(define-condition expected-file-unreadable (error)
  ((path :initarg :path :reader expected-file-unreadable-path)
   (encoding :initarg :encoding :initform nil :reader expected-file-unreadable-encoding)
   (reason :initarg :reason :reader expected-file-unreadable-reason))
  (:report (lambda (c s)
             (format s "HARNESS ERROR — expected file ~a~@[ (declared ~a)~] could not be read: ~a"
                     (file-namestring (expected-file-unreadable-path c))
                     (expected-file-unreadable-encoding c)
                     (expected-file-unreadable-reason c))))
  (:documentation
   "An expected-result file READ-EXPECTED-FILE could not read in its declared
    encoding: missing, unreadable, an encoding the engine has no table entry
    for, or octets that are not that encoding. A HARNESS error (internal record of 2026-11-04 S3):
    the driver has no oracle, so the assertion is a :SKIP naming the file,
    never a comparison against an empty or guessed expectation. The report
    names the file and the encoding, never a stream object (whose print
    carried an identity address, internal record of 2026-11-01 S1)."))

(defun %normalize-line-ends (text)
  "TEXT with each CRLF and each lone CR made LF, as SLURP-FILE reads."
  (with-output-to-string (out)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((char= c #\Return)
                        (write-char #\Newline out)
                        (when (and (< (1+ i) n) (char= (char text (1+ i)) #\Newline))
                          (incf i)))
                       (t (write-char c out)))
                 (incf i))))))

(defun read-expected-file (path &optional declared)
  "The text of the expected-result file PATH, decoded in its DECLARED
   encoding (internal record of 2026-11-04 S3): DECLARED, the catalog's own @encoding — the
   XSLT 3.0 catalog schema's assert-serialization/@encoding: `Where the
   expected results are in a file, this property describes the encoding of
   the file' — else the encoding the file's XML declaration names
   (DOM::%DECLARED-ENCODING, the engine's reader of that declaration),
   else UTF-8. The name is resolved by the engine's one table of encoding
   names, FN:BABEL-ENCODING-FOR-NAME, and the octets decoded strictly.
   Line ends normalized to LF and a byte-order mark dropped, as
   SLURP-FILE does for the files it reads.

   A file that cannot be read so signals EXPECTED-FILE-UNREADABLE, a harness
   error. Until internal record of 2026-11-04 expected files went through SLURP-FILE, which read
   UTF-8 and, on a decoding error, read again as ISO-8859-1 — a guess from
   the octets that happened to match both files that needed it
   (select-6101.out, declared ISO-8859-1 by the catalog; schvalid001.out,
   by its declaration) — and CHECK-ASSERT-SERIALIZATION turned any error
   into an EMPTY expectation, which an empty result passed."
  (let* ((p (if (and (stringp path) (>= (length path) 7) (string= path "file://" :end1 7))
                (cl-xml-vocabularies/fn::parse-file-uri path)
                path))
         (octets (handler-case (alexandria:read-file-into-byte-vector p)
                   (error (e)
                     (error 'expected-file-unreadable :path p :encoding declared
                            :reason (format nil "~(~a~)" (type-of e))))))
         (name (or (and declared (plusp (length declared)) declared)
                   (cl-xml-vocabularies/dom::%declared-encoding octets)
                   "UTF-8"))
         (encoding (cl-xml-vocabularies/fn:babel-encoding-for-name name)))
    (unless encoding
      (error 'expected-file-unreadable :path p :encoding name
             :reason "the engine has no table entry for that encoding"))
    (let ((text (handler-case (babel:octets-to-string octets :encoding encoding :errorp t)
                  (error (e)
                    (error 'expected-file-unreadable :path p :encoding name
                           :reason (format nil "its octets are not ~a (~(~a~))" name (type-of e)))))))
      (string-left-trim (string (code-char #xFEFF))
                        (%normalize-line-ends text)))))

(defparameter +expected-file-unreadable-ceiling+ 0
  "How many expected-result files of the XSLT 3.0 and QT3 corpora may be
   unreadable in their declared encoding (EXPECTED-FILE-RATCHET). A ratchet:
   the ceiling only falls, and it starts at the floor (internal record of 2026-11-05 S3; David,
   2026-11-05, internal record of 2026-11-04 Q3). internal record of 2026-11-04 S3 measured 0 in both corpora.")

(defun %result-descendants (node)
  "The element descendants of NODE, in document order."
  (let ((out '()))
    (labels ((walk (n)
               (dolist (c (nav:child-nodes n))
                 (when (eq (nav:node-type c) :element)
                   (push c out)
                   (walk c)))))
      (walk node))
    (nreverse out)))

(defun expected-file-references ()
  "Every expected-result file a driver reads through READ-EXPECTED-FILE, as
   (CORPUS SET CASE PATH DECLARED-ENCODING): in the XSLT 3.0 catalogue each
   assert-xml and assert-serialization with a file= under a test case's
   <result> (CHECK-ASSERT-XML, CHECK-ASSERT-SERIALIZATION), resolved against
   its test set's directory; in QT3's sets each assert-xml with a file=
   under <result> (CHECK-QT3-ASSERTION-ELEMENT), against its set file. The
   catalogues' own walk, as the drivers resolve each path. A corpus whose
   catalogue is absent contributes nothing and is named by the second value,
   the list of missing corpora."
  (let ((refs '()) (missing '()))
    (if (not (probe-file (merge-pathnames "catalog.xml" *xslt30-root*)))
        (push "xslt30" missing)
        (dolist (entry (parse-catalog))
          (let* ((ts-path (merge-pathnames (cdr entry) *xslt30-root*))
                 (ts-dir (make-pathname :name nil :type nil :defaults ts-path)))
            (dolist (tc (find-children (nav:document-element (parse-xml-file ts-path)) "test-case"))
              (dolist (result (find-children tc "result"))
                (dolist (e (%result-descendants result))
                  (when (and (member (nav:local-name e) '("assert-xml" "assert-serialization") :test #'string=)
                             (attr e "file"))
                    (push (list "xslt30" (car entry) (attr tc "name")
                                (merge-pathnames (attr e "file") ts-dir) (attr e "encoding"))
                          refs))))))))
    (if (not (probe-file (merge-pathnames "catalog.xml" *qt3-base-path*)))
        (push "qt3" missing)
        (dolist (file (loop for fam in '("fn" "math" "op" "prod" "map" "array" "misc" "xs" "app")
                            append (qt3-catalog-sets fam)))
          (let ((set-path (merge-pathnames file *qt3-base-path*)))
            (dolist (tc (remove-if-not (lambda (c) (and (eq (nav:node-type c) :element)
                                                        (string= (nav:local-name c) "test-case")))
                                       (nav:child-nodes (nav:document-element (parse-qt3-file file)))))
              (dolist (result (remove-if-not (lambda (c) (and (eq (nav:node-type c) :element)
                                                              (string= (nav:local-name c) "result")))
                                             (nav:child-nodes tc)))
                (dolist (e (%result-descendants result))
                  (when (and (string= (nav:local-name e) "assert-xml") (qt3-attr e "file"))
                    (push (list "qt3" file (qt3-attr tc "name")
                                (merge-pathnames (qt3-attr e "file") set-path) (qt3-attr e "encoding"))
                          refs))))))))
    (values (nreverse refs) (nreverse missing))))

(defun expected-file-ratchet (&key (stream *standard-output*))
  "The gate's count of unreadable expected-result files (internal record of 2026-11-05 S3; David,
   2026-11-05, internal record of 2026-11-04 Q3: an unreadable expected file counts against the
   gate). Each reference EXPECTED-FILE-REFERENCES finds is read as its driver
   reads it, READ-EXPECTED-FILE in the declared encoding; one that signals
   EXPECTED-FILE-UNREADABLE is a reference whose case the driver answers with
   its per-case verdict, a harness :SKIP — which stays — and which this
   counts, naming each. Red when the count exceeds
   +EXPECTED-FILE-UNREADABLE-CEILING+. (VALUES PASS FAIL SKIP): PASS the
   references read, FAIL the unreadable ones over the ceiling, SKIP one per
   corpus whose catalogue is absent (named)."
  (multiple-value-bind (refs missing) (expected-file-references)
    (let ((unreadable '()) (read-count 0))
      (dolist (ref refs)
        (destructuring-bind (corpus set case path encoding) ref
          (handler-case (progn (read-expected-file path encoding) (incf read-count))
            (expected-file-unreadable (c)
              (push (format nil "~a ~a ~a: ~a" corpus set case c) unreadable)))))
      (dolist (m missing)
        (format stream "~&  expected-file-ratchet: SKIP ~a — its catalogue is absent~%" m))
      (dolist (u (reverse unreadable))
        (format stream "~&  expected-file-ratchet: UNREADABLE ~a~%" u))
      (format stream "~&  expected-file-ratchet: ~d references, ~d read, ~d unreadable (ceiling ~d)~%"
              (length refs) read-count (length unreadable) +expected-file-unreadable-ceiling+)
      (values read-count
              (if (> (length unreadable) +expected-file-unreadable-ceiling+) (length unreadable) 0)
              (length missing)))))

(defun slurp-file (path)
  "Read PATH as text. Tolerates a `file://` URI prefix and normalizes
   any `\\r\\n` / `\\r` line endings to `\\n` (some XSLT30TS expected
   files use Windows line endings, which would otherwise make text
   comparison spuriously fail).

   UTF-8 first, then ISO-8859-1: the catalogue's expected files are
   mostly UTF-8, but validation-0201's schvalid001.out is Latin-1 (its
   own XML declaration says so), and until 2026-09-06 the UTF-8 decoding
   error was swallowed by CHECK-ASSERT-SERIALIZATION's handler into an
   EMPTY expectation — `assert-serialization \"\" vs \"<html…\"' —
   which read as an engine failure for an arc, when no comparison had
   happened at all.

   Since internal record of 2026-11-04 S3 no expected-result file is read here: they are
   READ-EXPECTED-FILE's, in their declared encoding, the Latin-1 retry
   being a guess. What still comes here is a QT3 <test file=> query text
   (QT3-TEST-QUERY): 41 files, every one UTF-8 (internal record of 2026-11-04 S3's census)."
  (let ((p (cond
             ((and (stringp path)
                   (>= (length path) 7)
                   (string= path "file://" :end1 7))
              (cl-xml-vocabularies/fn::parse-file-uri path))
             (t path))))
    (flet ((read-as (external-format)
             (with-output-to-string (out)
               (with-open-file (s p :direction :input :element-type 'character
                                    :external-format external-format)
                 (loop for c = (read-char s nil nil)
                       while c
                       do (cond
                            ((char= c #\Return)
                             ;; CR or CRLF → single LF
                             (write-char #\Newline out)
                             (let ((next (peek-char nil s nil nil)))
                               (when (eql next #\Newline)
                                 (read-char s))))
                            (t (write-char c out))))))))
      ;; A UTF-8 BYTE-ORDER MARK is the encoding's signature, not text:
      ;; left in, it put date-061.out's XML declaration at character 1,
      ;; where STRIP-XML-DECLARATION does not look, and the wrapped
      ;; expectation was unparseable (2026-10-05).
      (string-left-trim (string (code-char #xFEFF))
                        (handler-case (read-as :utf-8)
                          (host:character-decoding-error () (read-as :latin-1)))))))

;;; ===================================================================
;;; Structural STP tree comparison
;;; ===================================================================

(defun node-step-label (node)
  "One XPath-ish step for NODE, for building a divergence path."
  (case (ignore-errors (nav:node-type node))
    (:element (or (nav:local-name node) "*"))
    (:text "text()")
    (:comment "comment()")
    (:processing-instruction "processing-instruction()")
    (t "node()")))

(defun node-brief (node)
  "A short rendering of NODE for a divergence message."
  (if (null node)
      "nothing"
      (case (ignore-errors (nav:node-type node))
        (:element (format nil "<~a>" (nav:local-name node)))
        (:text (let ((d (nav:string-value node)))
                 (format nil "text ~s" (subseq d 0 (min 40 (length d))))))
        (:comment "a comment")
        (:processing-instruction "a processing-instruction")
        (t (format nil "~a" (type-of node))))))

(defun trees-equal-p (a b &optional (path ""))
  "Deep structural comparison of STP node lists or single nodes.
   Ignores namespace-prefix choice but requires matching URIs.

   Returns (values EQUAL-P DIVERGENCE), where DIVERGENCE describes the
   FIRST point of difference — its path and what differs.

   The walk already found that; it used to return a bare boolean and
   the location was discarded at the moment it was known. That is the
   same shape as a catch-all swallowing an error: information
   destroyed where it was free. A failing conformance case reported
   `assert-xml` and nothing else, which told a reader only that
   something, somewhere, differed."
  (macrolet ((no (fmt &rest args)
               `(return-from trees-equal-p
                  (values nil (format nil "at ~a: ~@?"
                                      (if (string= path "") "/" path)
                                      ,fmt ,@args)
                          ;; the ACTUAL node, so a caller can ask what
                          ;; produced it without parsing the path back
                          (if (listp b) (first b) b)))))
    (cond
      ((and (listp a) (listp b))
       (unless (= (length a) (length b))
         (no "expected ~D child~:P, got ~D (~a vs ~a)"
             (length a) (length b)
             (node-brief (nth (min (length a) (length b)) a))
             (node-brief (nth (min (length a) (length b)) b))))
       (loop for x in a for y in b for i from 1
             do (multiple-value-bind (ok why node)
                    (trees-equal-p x y (format nil "~a/~a[~D]" path
                                               (node-step-label x) i))
                  (unless ok (return-from trees-equal-p (values nil why node)))))
       t)
      ((and (elt-p a) (elt-p b))
       (unless (equal (nav:local-name a) (nav:local-name b))
         (no "expected element ~a, got ~a"
             (nav:local-name a) (nav:local-name b)))
       (unless (equal (or (nav:namespace-uri a) "")
                      (or (nav:namespace-uri b) ""))
         (no "expected namespace ~s, got ~s"
             (or (nav:namespace-uri a) "")
             (or (nav:namespace-uri b) "")))
       (multiple-value-bind (ok why) (attrs-equal-p a b path)
         (unless ok (return-from trees-equal-p (values nil why b))))
       (trees-equal-p (remove-insignificant-whitespace (nav:child-nodes a))
                      (remove-insignificant-whitespace (nav:child-nodes b))
                      path))
      ((and (text-p a) (text-p b))
       (or (equal (nav:string-value a) (nav:string-value b))
           ;; Report the OFFSET of the first differing character, not
           ;; just that two strings differ. Merged text has several
           ;; producers, and the offset is what selects between them.
           (let ((offset (mismatch (nav:string-value a) (nav:string-value b))))
             (no "text differs at character ~D: expected ~s, got ~s"
                 (or offset 0) (nav:string-value a) (nav:string-value b)))))
      ((and (eq :comment (nav:node-type a)) (eq :comment (nav:node-type b)))
       (or (equal (nav:string-value a) (nav:string-value b))
           (no "expected comment ~s, got ~s" (nav:string-value a) (nav:string-value b))))
      ((and (eq :processing-instruction (nav:node-type a))
            (eq :processing-instruction (nav:node-type b)))
       (or (and (equal (nav:local-name a) (nav:local-name b))
                (equal (nav:string-value a) (nav:string-value b)))
           (no "expected PI ~a ~s, got ~a ~s"
               (nav:local-name a) (nav:string-value a)
               (nav:local-name b) (nav:string-value b))))
      (t (no "expected ~a, got ~a" (node-brief a) (node-brief b))))))

(defun attrs-equal-p (a b &optional (path ""))
  "Compare attribute sets (order-independent).
   Returns (values EQUAL-P DIVERGENCE)."
  (let ((aa (nav:axis-attribute a))
        (bb (nav:axis-attribute b)))
    (dolist (av aa)
      (let ((match (find-if
                     (lambda (bv)
                       (and (equal (nav:local-name av) (nav:local-name bv))
                            (equal (or (nav:namespace-uri av) "")
                                   (or (nav:namespace-uri bv) ""))))
                     bb)))
        (cond
          ((null match)
           (return-from attrs-equal-p
             (values nil (format nil "at ~a: expected attribute @~a, absent"
                                 path (nav:local-name av)))))
          ((not (equal (nav:string-value av) (nav:string-value match)))
           (return-from attrs-equal-p
             (values nil (format nil "at ~a/@~a: expected ~s, got ~s"
                                 path (nav:local-name av)
                                 (nav:string-value av) (nav:string-value match))))))))
    (unless (= (length aa) (length bb))
      (return-from attrs-equal-p
        (values nil (format nil "at ~a: expected ~D attribute~:P, got ~D"
                            path (length aa) (length bb)))))
    t))

(defun remove-insignificant-whitespace (nodes)
  "Drop whitespace-only text nodes — the test suite routinely formats
   expected XML with indentation. Then coalesce adjacent text nodes:
   cxml splits text at entity-reference boundaries (`ab&lt;P&gt;` →
   4 text nodes) but our result-tree builder merges adjacent text
   into one node per §5.7.1, so without coalescing, structurally
   identical trees compare unequal."
  (coalesce-adjacent-text
    (remove-if (lambda (n)
                 (and (text-p n)
                      (every (lambda (c) (member c '(#\Space #\Tab
                                                     #\Newline #\Return)))
                             (nav:string-value n))))
               nodes)))

;;; A COALESCED text node exists only inside the driver's structural
;;; comparison: it is the concatenation of several adjacent text nodes,
;;; and TREES-EQUAL-P asks it two things — that it is text, and what
;;; its string is. It used to be an `stp:make-text`, which pulled the
;;; whole STP backend into the driver for a node nothing navigates.
;;; Now it is the smallest thing that answers the navigator: a struct
;;; with three methods. (`nav:node-p` too, so the span table lookup and
;;; NODE-BRIEF treat it as a node.)
(defstruct (coalesced-text (:constructor make-coalesced-text (data)))
  (data "" :type string))
(defmethod nav:node-p ((n coalesced-text)) t)
(defmethod nav:node-type ((n coalesced-text)) :text)
(defmethod nav:string-value ((n coalesced-text)) (coalesced-text-data n))
(defmethod nav:local-name ((n coalesced-text)) nil)
(defmethod nav:namespace-uri ((n coalesced-text)) "")
(defmethod nav:child-nodes ((n coalesced-text)) nil)
(defmethod nav:attributes ((n coalesced-text)) nil)

(defun coalesce-adjacent-text (nodes)
  "Fold sequences of adjacent stp:text nodes into a single text node
   whose data is their concatenation. Non-text nodes pass through
   unchanged. Preserves NODES' order."
  (let ((result nil)
        (buffer (make-string-output-stream))
        (buffer-has-content nil))
    ;; Until internal record of 2026-12-07 (decision of 2026-12-07(a)) the result-provenance text spans
    ;; were carried across the coalescing here; nothing has written them
    ;; since internal record of 2026-12-06.
    (labels ((flush ()
               (when buffer-has-content
                 (push (make-coalesced-text (get-output-stream-string buffer)) result)
                 (setf buffer (make-string-output-stream)
                       buffer-has-content nil))))
      (dolist (n nodes)
        (cond
          ((text-p n)
           (write-string (nav:string-value n) buffer)
           (setf buffer-has-content t))
          (t (flush) (push n result))))
      (flush)
      (nreverse result))))

;;; ===================================================================
;;; Running a single test-case
;;; ===================================================================

(defun expand-catalog-qname (name element)
  "NAME written on ELEMENT, as `Q{uri}local`.

   The catalog declares its own prefixes — <initial-function
   xmlns:my='http://my.net/' name='my:foo'> — and they are not
   required to be the stylesheet's. Handing the engine the lexical
   form makes the two agree by accident; handing it the expanded form
   makes them agree on purpose."
  (when name
    (let ((colon (position #\: name)))
      (if (null colon)
          name
          (let* ((prefix (subseq name 0 colon))
                 (local (subseq name (1+ colon)))
                 (uri (cdr (assoc prefix
                                  (cl-xml-vocabularies/dom:in-scope-namespace-bindings
                                   element)
                                  :test #'equal))))
            (if uri (format nil "Q{~A}~A" uri local) name))))))

(defun catalog-param-expression (select as)
  "The XPath that yields a catalog <param>'s SUPPLIED value: SELECT,
   each item cast to AS when AS names an atomic type (`xs:string',
   `xs:integer', `xs:string*' — every atomic shape the catalog uses;
   `item()' and anything else is left as SELECT). The catalog's `as'
   is the type of the value the harness supplies: static-013c supplies
   `111' as xs:string, and the stylesheet's xs:integer parameter must
   then refuse it (XTTE0590). Until 2026-10-05 the attribute was not
   read, so the integer 111 arrived and was accepted."
  (let ((type (and as (cl-ppcre:scan-to-strings "^xs:[A-Za-z]+" as))))
    (if type
        (format nil "(~a) ! (. cast as ~a)" select type)
        select)))

(defun case-environment-element (ts-root tc env-ref)
  "The test-case TC's environment element: the test-set environment ENV-REF
   names, else TC's inline one, else NIL — as ENVIRONMENT-STYLESHEET-
   IMPORT-SCHEMAS finds it."
  (or (and env-ref (find-env-by-name ts-root env-ref))
      (find-first-child tc "environment")))

(defun %catalog-parameters (params static-p)
  "The (name . value) alist of PARAMS, catalog <param> elements, whose
   static attribute says STATIC-P — TEST-CASE-PARAMETERS's reading, of a
   test's children or an environment's (W3e, 2026-10-21)."
  (loop for p in params
        for name = (attr p "name")
        for select = (attr p "select")
        when (and name select
                  (eq static-p
                      (and (member (attr p "static") '("yes" "true" "1")
                                   :test #'equal)
                           t)))
          collect (cons name
                        (cl-xml-vocabularies/eval:evaluate-xpath
                         (coerce (catalog-param-expression select (attr p "as"))
                                 '(simple-array character (*)))
                         :environment
                         (cl-xml-vocabularies/eval:make-environment)))))

(defun test-case-parameters (test &optional static-p env)
  "Read the <param name=… select=…> children of TEST — the
   harness-supplied stylesheet parameters the catalog declares per
   test-case (e.g. number-5001's from/to/format-string). SELECT is an
   XPath expression evaluated with no context (catalog convention:
   literals). Returns the (name . value) alist xslt:transform's
   :parameters expects. Discovered 2026-08-06: the driver had NEVER
   passed these — every parameterized test's xsl:param arrived empty,
   which the XTTE0570 cardinality enforcement (2026-06-12) then
   correctly rejected: 102 of the number set's 162 'fails' were this
   one driver gap, not engine behaviour.

   STATIC-P selects the other half: `<param static='yes'>` is supplied
   before compilation instead, because use-when and shadow attributes
   read it (§3.5). The copy set's 16-case inherit-namespaces ×
   copy-namespaces matrix is one stylesheet driven entirely by two
   static parameters, so passing them at run time meant all 16 cases
   compiled the SAME tree and the matrix tested one corner of itself.

   ENV, the case's environment element (CASE-ENVIRONMENT-ELEMENT), supplies
   its own <param> children first; the test's win by name. Until
   2026-10-21 (W3e) an environment's were never read: source-document's
   non-stream-B declares STREAMABLE=false() there, the stylesheet's own
   true() stood, and `_streamable=\"{$STREAMABLE}\"' streamed every
   non-stream-* case (XSLT 3.0 §3.13.2 Shadow Attributes evaluates the
   value with the static parameters it is GIVEN)."
  (let ((own (%catalog-parameters (find-children test "param") static-p)))
    (append (and env
                 (remove-if (lambda (b) (assoc (car b) own :test #'equal))
                            (%catalog-parameters (find-children env "param") static-p)))
            own)))

(defun initial-invocation-parameters (test tunnel-p)
  "The <param> children of TEST's <initial-mode> or <initial-template> —
   the parameters the INITIAL template is invoked with (XSLT 3.0 §2.3.4:
   initial-mode and initial-template invocation both carry them) — whose
   tunnel attribute is yes when TUNNEL-P, else not: an alist (EXPANDED-
   NAME . VALUE) for xslt:transform's :tunnel-params / :template-params.
   Names are expanded against the catalog's own prefixes
   (EXPAND-CATALOG-QNAME). Never read until 2026-10-05: initial-mode-004
   ran with $a and $my:b empty."
  (let ((holder (or (find-first-child test "initial-mode")
                    (find-first-child test "initial-template"))))
    (when holder
      (loop for p in (find-children holder "param")
            for name = (attr p "name")
            for select = (attr p "select")
            when (and name select
                      (eq tunnel-p (and (member (attr p "tunnel") '("yes" "true" "1")
                                                :test #'equal)
                                        t)))
              collect (cons (expand-catalog-qname name p)
                            (cl-xml-vocabularies/eval:evaluate-xpath
                             (coerce (catalog-param-expression select (attr p "as"))
                                     '(simple-array character (*)))
                             :environment (cl-xml-vocabularies/eval:make-environment)))))))

(defun initial-match-selection (test base-dir)
  "The <initial-mode select=…> initial match selection (XSLT 3.0
   §2.3.3), as (values items suppliedp), or (values nil nil) when the
   catalog names none.

   The catalog uses this 22 times and the driver read only @name, so
   those cases ran against the SOURCE DOCUMENT — a different input
   than the one they declare. Most selects are literals (`42`, `0`,
   `1 to 5`); `doc('mode-14.xml')` is the reason BASE-DIR is bound as
   the runtime's xslt-base-uri rather than evaluating bare, since a
   relative doc() would otherwise resolve against the process's
   working directory.

   SUPPLIEDP is returned separately because the empty sequence is a
   legitimate selection with a defined result (§2.3.3: \"the result of
   the transformation will be empty\"), which is NOT the same as no
   selection at all — see XSLT:TRANSFORM's INITIAL-MATCH-SELECTION."
  (let* ((im (find-first-child test "initial-mode"))
         (select (and im (attr im "select"))))
    (if (null select)
        (values nil nil)
        (values
          (cl-xml-vocabularies/fn:with-xpath-context (:xslt-base-uri base-dir)
            (cl-xml-vocabularies/eval:evaluate-xpath
              (coerce select '(simple-array character (*)))
              :environment (cl-xml-vocabularies/eval:make-environment)))
          t))))

(defun environment-source-select (ts-root tc env-name)
  "The `select` attribute of the environment's role=\".\" <source>, or
   NIL. The catalog writes `<source role=\".\" select=\"/doc\">` to say
   the initial match selection is the result of that expression
   against the source document — an element, not the document node —
   and the driver ignored it, so mode-1105 ran its match=\"/\" rule
   where the case expected match=\"doc\" (2026-09-05). Same environment
   lookup as RESOLVE-ENVIRONMENT."
  (let* ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                       (find-first-child tc "environment")))
         (source (and env-elem (environment-context-source env-elem))))
    ;; Only beside a file or content: a select standing ALONE is the
    ;; source itself, and RESOLVE-ENVIRONMENT has already evaluated it.
    (and source
         (or (attr source "file") (find-first-child source "content"))
         (attr source "select"))))

(defun environment-source-streaming-p (ts-root tc env-name)
  "T iff the environment's role=\".\" <source> is declared
   streaming=\"true\". XSLT 3.0 §2.3.4: \"The value given to the global
   context item (and the values given to stylesheet parameters) cannot
   be nodes in a streamed document\" — so a streamed source is the
   INITIAL MATCH SELECTION and nothing else: the globals see no context
   item, and a context-dependent function item created in a global
   (accumulator-061's `accumulator-after#1' param) carries an absent
   focus. Until 2026-09-07 the driver handed a streamed source over as
   the global context item as well. Same environment lookup as
   ENVIRONMENT-SOURCE-SELECT."
  (let* ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                       (find-first-child tc "environment")))
         (source (and env-elem (environment-context-source env-elem))))
    (and source (equal (attr source "streaming") "true"))))

(defun parse-xincluded-file (path)
  "The catalog's <source xinclude=\"true\">: PATH parsed with its
   xi:include elements resolved — through the engine's XInclude system
   (loaded on first use), whose base URI fixup (XInclude 1.0 §4.5.5)
   records each included element's base as an xml:base — then serialised
   by its own SERIALIZE-TO-STRING and read into the engine's own tree, with
   PATH as its base URI. The facade answers a piece document since
   internal record of 2026-11-25; this serialised it with fxml's sink until internal record of 2026-11-25."
  (unless (find-package "CL-XML-VOCABULARIES/XINCLUDE")
    (asdf:load-system "cl-xml-vocabularies/xinclude"))
  (let* ((resolved (funcall (find-symbol "RESOLVE-FILE" "CL-XML-VOCABULARIES/XINCLUDE") path))
         (text (funcall (find-symbol "SERIALIZE-TO-STRING" "CL-XML-VOCABULARIES/XINCLUDE") resolved))
         (doc (nav:parse-xml (coerce text '(simple-array character (*))) :location path)))
    (setf (nav:base-uri doc) (namestring path))
    doc))

(defun environment-source-raw (ts-root tc env-name ts-dir)
  "The role=\".\" <source> as something a STREAM can read — the file's
   pathname, or the inline <content> string — or NIL when it must be a
   tree first (an XIncluded source, PARSE-XINCLUDED-FILE). Second value,
   the validation the catalogue asks of it (ENVIRONMENT-SOURCE-VALIDATION),
   which the engine applies on the stream (XSLT:TRANSFORM's
   STREAMED-SOURCE-VALIDATION). Until 2026-10-21 (GV) a validated source
   had no raw form: the harness validated it as a tree and handed the
   engine that, the census's 15 `driver: a validated principal source read
   as a tree'. Same environment lookup as ENVIRONMENT-SOURCE-STREAMING-P."
  (let* ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                       (find-first-child tc "environment")))
         (source (and env-elem (environment-context-source env-elem))))
    (when (and source
               ;; an XIncluded source is a tree first (PARSE-XINCLUDED-FILE)
               (not (equal (attr source "xinclude") "true")))
      (let ((content (find-first-child source "content"))
            (file (attr source "file")))
        (values (cond (content (nav:string-value content))
                      (file (merge-pathnames file ts-dir))
                      (t nil))
                (environment-source-validation env-elem source ts-dir))))))

(defun environment-source-hold (ts-root tc env-name)
  "Why ENVIRONMENT-SOURCE-RAW gives a declared-streaming source no raw
   form: :HELD-XINCLUDE; NIL when it has one. The streaming census's route
   (*XSLT30-STREAM-ROUTE*, F0 2026-10-21). :HELD-VALIDATED, a validated
   source, went with GV (2026-10-21): the engine validates it on the
   stream."
  (let* ((env-elem (or (and env-name (find-env-by-name ts-root env-name))
                       (find-first-child tc "environment")))
         (source (and env-elem (environment-context-source env-elem))))
    (and source (equal (attr source "xinclude") "true") :held-xinclude)))

(defun principal-source-streams-p (ts-root tc env-ref test ts-dir)
  "T when XSLT30-CASE-TRANSFORM will hand the principal source to the
   engine as a STREAMED-SOURCE: the switch on, the source declared
   streaming=\"true\" with a raw form, and neither the environment's
   <source select=…> nor an <initial-mode select=…> making a tree's nodes
   the selection. Then the harness does not validate a tree of it — the
   engine validates the stream (GV, 2026-10-21)."
  (and cl-xml-vocabularies/xslt::*stream-execution*
       (environment-source-streaming-p ts-root tc env-ref)
       (null (environment-source-select ts-root tc env-ref))
       (let ((im (find-first-child test "initial-mode")))
         (null (and im (attr im "select"))))
       (environment-source-raw ts-root tc env-ref ts-dir)
       t))

(defvar *fwb-capture* nil
  "When bound to a hash table (by tools/failure-workbench.lisp — NOT
   loaded by default, so this stays NIL and costs one bound-check per
   failing case in every ordinary run), REGISTER-FWB-CAPTURE below
   stashes post-transform state for a failing case under its <test-
   case name> key: the result document, the compiled stylesheet, the
   secondary result-documents map, the RAW result (L2's operand-
   evaluation, tools/failure-workbench.lisp, needs this to rebuild
   RESULT-CONTEXT-ITEM faithfully — a case whose transform produced a
   raw sequence, not a tree, would otherwise re-check against the
   wrong context item), and the description.

   A special rather than a widened return contract: %RUN-TEST-
   CASE-BODY's (values RESULT DESC) contract has callers up and down
   the survey/gate/triage stack, and none of them want a workbench's
   payload riding along. Failures only: a passing case's result-doc
   is uninteresting by definition, and capturing it would multiply
   the memory cost of a bulk run by the pass rate for nothing.")

(defun register-fwb-capture (case-name &rest data)
  "Populate *FWB-CAPTURE* for CASE-NAME with the plist DATA, when a
   workbench has armed it. The single call site both %RUN-TEST-CASE-
   BODY failure paths share."
  (when *fwb-capture*
    (setf (gethash case-name *fwb-capture*) data)))

(defun report-discharges (log)
  "Print the errors this case's transform turned into values.

   The driver wraps EVERY case rather than replaying the failures,
   even though replay is available and the arc's design prefers it:
   a transform is not cheap to re-run, the driver is already paying
   for one, and a test harness is exactly the context where the run
   has already been decided on. Cost is one dynamic binding per case."
  (let ((entries (cl-xml-vocabularies/eval:discharge-log-entries log)))
    (when entries
      (format t "       ~D error~:P discharged during this transform:~%"
              (length entries))
      (dolist (entry entries)
        (format t "         ~a at ~a~@[ [static]~]~%           ~a~%"
                (or (getf entry :code) "(uncoded)")
                (getf entry :site)
                (getf entry :static)
                (let ((m (getf entry :message)))
                  (subseq m 0 (min 92 (length m)))))))))

(defvar *case-package-compile-errors* nil
  "Per case (bound by %RUN-TEST-CASE-BODY): package name → the condition
   its compilation raised, for the library packages that did not
   compile. See %LIBRARY-ERROR-FOR.")

(defun %library-error-for (c)
  "When C is the principal's XTSE3000 for a package that failed to
   COMPILE in this case, that package's own condition — the error a
   compilation including it raises, where XTSE3000 (\"no package named
   …\") is only the harness's separate registration showing through.
   NIL otherwise."
  (when (and (hash-table-p *case-package-compile-errors*)
             (plusp (hash-table-count *case-package-compile-errors*)))
    (let ((text (princ-to-string c)))
      (when (search "XTSE3000" text)
        (loop for name being the hash-keys of *case-package-compile-errors*
                using (hash-value lib)
              when (search (format nil "~s" name) text)
                return lib)))))

(defun %case-package-module (package-path uri version)
  "Register the secondary package module at PACKAGE-PATH through the engine's door for a library
   package's file, XSLT:REGISTER-PACKAGE-FILE (internal record of 2026-12-08, decision of 2026-12-08), under its own declared
   name and version and under the catalogue's URI and VERSION. Answers the name it was filed
   under, or NIL. A module the door cannot retrieve (absent) or parse (not well-formed) is not
   located: the door leaves it unregistered and records why in the library, so a principal that
   uses it is the processor's XTSE3000 naming the file and the reason (internal record of 2026-12-08, decision of 2026-12-08):
   spec:xslt-30#err-XTSE3000 (implements) “It is a static error if no package matching the package name and version specified in an xsl:use-package declaration can be located”.
   That refusal is NOT remembered as the package's error (*CASE-PACKAGE-COMPILE-ERRORS*):
   %LIBRARY-ERROR-FOR would then answer it in place of that XTSE3000, as it did, uncoded, until
   internal record of 2026-12-08. A module that does not compile is the door's XSLT:PACKAGE-FILE-COMPILE-ERROR,
   for REGISTER-CASE-PACKAGES."
  (multiple-value-bind (filed refusal)
      (xslt:register-package-file package-path :name uri :version version)
    (when (typep refusal 'xslt:package-file-refusal)
      (format t "~&    [package ~a not located: ~a]~%" (file-namestring package-path)
              (let ((m (xslt:package-file-refusal-reason refusal))) (subseq m 0 (min 80 (length m))))))
    filed))

(defun register-case-packages (test ts-dir)
  "Compile and register every secondary <package> the case declares,
   and answer the PRINCIPAL package's file when there is one.

   The library is rebound per case rather than accumulated: two
   cases may ship different packages under the same name, and a
   library that remembered the first would make the second pass or
   fail for the wrong reason."
  (let ((principal nil))
    (dolist (p (find-children test "package") principal)
      (let* ((file (attr p "file"))
             (role (or (attr p "role") "secondary"))
             (uri (attr p "uri"))
             (version (attr p "package-version")))
        (cond
          ((equal role "principal") (setf principal file))
          ((null file) nil)
          ;; read and registered through the engine's door: a module it cannot
          ;; retrieve or parse is not located, and its user is XTSE3000 naming
          ;; the file and why (%CASE-PACKAGE-MODULE; internal record of 2026-12-08, decision of 2026-12-08).
          ;; The door files it under the catalog's uri/package-version AND its
          ;; OWN declared name and version: an xsl:package's identity is its
          ;; name and package-version attributes (XSLT 3.0 §3.5.1), and the
          ;; catalog's sometimes disagree with them (override-f-024a declares
          ;; 0.0.1, the catalog files it as 1.0.0, and the principal asks for 0.0.1)
          (t (handler-case (%case-package-module (merge-pathnames file ts-dir) uri version)
               (error (c)
                 ;; A library package that will not compile is a
                 ;; SKIP-worthy fact about this engine, not silence:
                 ;; swallowing it made 51 cases report "no such
                 ;; package" and hid the real reason.
                 ;;
                 ;; Remembered for the case, under the catalog's uri and
                 ;; the file's own declared name: if the principal then
                 ;; USES it, the case's error is this one, not the
                 ;; XTSE3000 "no such package" its absence causes
                 ;; (%LIBRARY-ERROR-FOR; package-021err's used package
                 ;; names a function `me:function1#0', XTSE0020 — as
                 ;; SaxonJ-HE 13.0 reports). A broken library the
                 ;; principal never uses still changes nothing.
                 ;; The door's PACKAGE-FILE-COMPILE-ERROR carries the compiler's
                 ;; condition and the name the file declares.
                 (when (hash-table-p *case-package-compile-errors*)
                   (let ((own (typep c 'xslt:package-file-compile-error)))
                     (dolist (n (list uri (and own (xslt:package-file-compile-error-declared-name c))))
                       (when n (setf (gethash n *case-package-compile-errors*)
                                     (if own (xslt:package-file-compile-error-condition c) c))))))
                 (progn
                   (format t "~&    [package ~a did not compile: ~a]~%"
                           file (subseq (princ-to-string c)
                                        0 (min 80 (length (princ-to-string c))))))
                 nil))))))))

;;; -------------------------------------------------------------------
;;; Result-line accounting
;;; -------------------------------------------------------------------
;;;
;;; A verbose listing is an INSTRUMENT, and this one lied. Three of the
;;; body's early returns — `no <test>`, `no <stylesheet file=>`, and
;;; the phase-2b "the result declares ONLY <error code=…> and the
;;; transform succeeded" failure — handed a result to the caller's
;;; tally while printing nothing at all. next-match-030 takes the third
;;; of those, so the next-match set listed 38 OK + 1 SKIP for run=40
;;; fail=1, and the one failing case could be identified only by
;;; diffing the catalog's <test-case name=…> list against the printed
;;; names. Every verbose listing was under-reporting the same way, so
;;; "the set is green" had never been eyeball-checkable.
;;;
;;; The fix is structural rather than a fourth format call in a fourth
;;; place: the body is wrapped, and the wrapper prints the line for any
;;; case the body left silent. A silent return path added tomorrow
;;; still balances. RUN-XSLT30-TEST-SET then checks the count against
;;; its own RUN tally, so a regression here is a printed complaint
;;; rather than a missing line nobody notices.

(defvar *result-line-emitted* nil
  "True once the case being run has printed its one result line.")

(defvar *result-lines-printed* 0
  "Result lines printed since the enclosing test-set started.")

(defun emit-result-line (verbose tag name &optional control &rest args)
  "Print the single result line for a case and record that it happened.

   TAG is OK / FAIL / SKIP / ERR; CONTROL+ARGS, when given, become the
   parenthesised detail. Under VERBOSE nil this is a no-op — nothing
   is printed and nothing is counted, which is what the non-verbose
   callers (the survey and the gate) want."
  (when verbose
    (format t "  ~4A ~A~@[  (~A)~]~%" tag name
            (and control (apply #'format nil control args)))
    (setf *result-line-emitted* t)
    (incf *result-lines-printed*))
  (values))

(defun test-case-base-output-uri (test ts-dir)
  "The BASE OUTPUT URI a test case's `<output file=\"…\"/>' (a child of
   `<test>') asks the driver to run the transformation with — a file
   URI under the test-set directory, which is where the catalogue
   keeps every relative output location; `#absent' asks for NO base
   output URI, and an absent element is the same request. Read since
   2026-09-06 for fn:current-output-uri (XSLT 3.0 §25.3.1): a
   stylesheet that asks for its current output URI is answered with
   this, and a result-document's href resolves against it."
  (let* ((out (find-first-child test "output"))
         (file (and out (attr out "file"))))
    (cond
      ((or (null file) (equal file "#absent")) nil)
      ;; the engine's rendering (internal record of 2026-12-16): on Windows file:///C:/…
      (t (cl-xml-vocabularies/fn::path-to-file-uri (merge-pathnames file ts-dir))))))

(defvar *xslt30-static-only* nil
  "The CHECK-ONLY mode. When true, a case STATIC-ONLY-CASE-P admits is
   decided by the static phase alone (XSLT30-CASE-TRANSFORM :STATIC-ONLY)
   and never evaluated. Off by default: the gate runs every case in full.

   Warrant, XSLT 3.0 §2.11: a static error must be raised whether or not
   the construct is ever evaluated, so for a case whose only acceptable
   outcomes are static errors, evaluating can add nothing a conforming
   processor may rely on. A case that passes in full and FAILS here is a
   static error the engine detects only at run time — the population
   narrative/static-analysis-layer-2026-10 measures and moves.")

(defun static-only-case-p (tc)
  "T when TC's <result> asserts nothing but error codes, and every one is
   a STATIC error — the XSLT, XPath and XQuery static families (XTSE,
   XPST, XQST). An any-of offering a dynamic or type code alongside is
   not admitted: that outcome needs evaluation to be reachable."
  (let* ((result (find-first-child tc "result"))
         (codes (expected-error-codes tc)))
    (and result codes
         (labels ((errors-only-p (node)
                    (every (lambda (c)
                             (let ((n (nav:local-name c)))
                               (cond ((equal n "error") t)
                                     ((equal n "any-of")
                                      (errors-only-p c))
                                     (t nil))))
                           (find-assertion-children node))))
           (errors-only-p result))
         (every (lambda (code)
                  (and (= (length code) 8)
                       (member (subseq code 0 4) '("XTSE" "XPST" "XQST")
                               :test #'string=)))
                codes))))

(defun xslt30-static-only-grid (&key (stream *standard-output*))
  "Every case STATIC-ONLY-CASE-P admits, across the whole catalog, run
   twice — in full, and in the check-only mode (*XSLT30-STATIC-ONLY*) —
   printing one `RUNTIME-ONLY set/case codes' line for each that passes
   in full and FAILS check-only: a static error this engine detects only
   by executing (XSLT 3.0 §2.11 requires it whether or not the construct
   is evaluated). Returns (values ADMITTED TALLY RUNTIME-ONLY), TALLY an
   alist ((FULL . CHECK-ONLY) . COUNT). The instrument of
   narrative/static-analysis-layer-2026-10; RUNTIME-ONLY was 44 at
   d306432b."
  (let ((admitted 0) (tally '()) (runtime-only '()))
    (flet ((quietly (thunk)
             (let ((*standard-output* (make-broadcast-stream))
                   (*error-output* (make-broadcast-stream)))
               (funcall thunk))))
      (dolist (entry (parse-catalog))
        (handler-case
            (let* ((ts-path (cdr entry))
                   (ts-dir (make-pathname :defaults ts-path :name nil :type nil))
                   (ts-root (nav:document-element (parse-xml-file ts-path))))
              (dolist (tc (find-children ts-root "test-case"))
                (when (static-only-case-p tc)
                  (incf admitted)
                  (let* ((full (quietly (lambda ()
                                          (let ((*xslt30-static-only* nil))
                                            (run-single-test-case ts-root tc ts-dir)))))
                         (check (quietly (lambda ()
                                           (let ((*xslt30-static-only* t))
                                             (run-single-test-case ts-root tc ts-dir)))))
                         (key (cons full check))
                         (cell (assoc key tally :test #'equal)))
                    (if cell (incf (cdr cell)) (push (cons key 1) tally))
                    (when (and (eq full :pass) (eq check :fail))
                      (let ((name (format nil "~a/~a" (car entry) (attr tc "name"))))
                        (push name runtime-only)
                        (format stream "~&RUNTIME-ONLY ~a ~{~a~^|~}~%"
                                name (expected-error-codes tc))))))))
          (error (c) (format stream "~&SET-ERROR ~a ~a~%" (car entry) c)))))
    (format stream "~&STATIC-ONLY-GRID admitted ~d runtime-only ~d ~s~%"
            admitted (length runtime-only) tally)
    (values admitted tally (nreverse runtime-only))))

(defun run-single-test-case (ts-root tc ts-dir &key verbose)
  "Execute one test-case. Returns one of :pass / :fail / :skip plus a
   short description. TS-DIR is the directory of the test-set file.

   Under VERBOSE, prints EXACTLY ONE result line per call — see the
   commentary above %RUN-TEST-CASE-BODY's accounting."
  (let ((*result-line-emitted* nil))
    (multiple-value-bind (result desc)
        (%run-test-case-body ts-root tc ts-dir :verbose verbose)
      (unless *result-line-emitted*
        ;; The body returned without reporting. Print the line it owed
        ;; rather than let a counted case vanish from the listing.
        (emit-result-line verbose
                          (ecase result
                            (:pass "OK") (:fail "FAIL") (:skip "SKIP"))
                          (or (attr tc "name") "(unnamed)")
                          "~A" (or desc "no description")))
      (values result desc))))

(defun raw-result-case-p (test)
  "Does TEST's <output> ask for the RAW result sequence? The catalog schema
   (admin/catalog-schema.xsd, both suites): tree `If the result is not
   serialized, determines whether the raw result or a tree is to be
   returned'; serialize `Determines whether or not serialization takes
   place. The default is no.'; result-var `When tree=\"no\", the value in
   this attribute determines the name … of a variable that that is bound to
   the result sequence of the transformation … If absent, only a singleton
   result sequence can be evaluated, which is bound to the context item in
   the assert expression.' So tree=\"no\" without serialize=\"yes\" is the
   raw result, whether or not a result-var names it; tree=\"no\" with
   serialize=\"yes\" (the JSON and adaptive cases) serializes under the
   stylesheet's own method (the :build-tree argument).

   Until X45b (2026-10-17) only tree=\"no\" WITH a result-var was raw, so a
   map returned by XSLT 4.0 mode-4002 (`<output tree=\"no\"
   serialize=\"no\"/>') went to a tree and was SENR0001."
  (let ((o (find-first-child test "output")))
    (and o (equal (attr o "tree") "no") (not (equal (attr o "serialize") "yes")) t)))

(defun %raw-result-view (result raw-result)
  "(values RESULT-DOC RAW-RESULT) for the assertions: when the transform
   returned the raw ITEMS of a sequence sink (RAW-RESULT-CASE-P), they
   are the raw result, and a document is built from them for the
   assertions that read a tree (assert-xml, failure previews) — the same
   construction the initial-function path performs inside the engine
   (EMIT-RESULT-SEQUENCE). Anything else passes through."
  (if (and (listp result) (null raw-result))
      ;; A raw result holding a map or a function item has no tree view
      ;; (XSLT 3.0 §5.7.1: XTDE0450 in node content); its assertions read $result
      ;; and the context item, and one that reads a tree finds an empty
      ;; document (X45b: mode-4002 and type-alias-050 return maps).
      (let ((pb (nav:make-piece-builder)))
        (handler-case
            (let ((nav:*sink* pb))
              (cl-xml-vocabularies/xslt::emit-result-sequence
               pb (cl-xml-vocabularies/eval::flatten-xpath-sequence result)))
          (error () (setf pb (nav:make-piece-builder))))
        (values (nav:piece-builder-root pb) result))
      (values result raw-result)))

(defvar *xslt30-timing* nil
  "When non-NIL, a hash table the case transform fills: :COMPILE and
   :TRANSFORM, total internal-real-time units over the run, and
   :STYLESHEETS, an equal hash table from stylesheet path to (COMPILE .
   TRANSFORM). RUN-XSLT30-GATE and RUN-XSLT30-CEILINGS bind a fresh one and
   report it (REPORT-XSLT30-TIMING), so a gate log says how much of the
   suite's time is compiling stylesheets, how much is running them, and how
   much is the harness — real-world use runs a compiled stylesheet many
   times (2026-10-09).")

(defun make-xslt30-timing ()
  "A fresh accumulator for *XSLT30-TIMING*."
  (let ((h (make-hash-table)))
    (setf (gethash :compile h) 0
          (gethash :transform h) 0
          (gethash :stylesheets h) (make-hash-table :test 'equal))
    h))

(defun record-xslt30-timing (stylesheet-path compile-units transform-units)
  "Add one case's COMPILE-UNITS and TRANSFORM-UNITS (internal-real-time)
   to *XSLT30-TIMING*, when it is bound."
  (let ((h *xslt30-timing*))
    (when h
      (incf (gethash :compile h) compile-units)
      (incf (gethash :transform h) transform-units)
      (let* ((table (gethash :stylesheets h))
             (key (namestring stylesheet-path))
             (cell (or (gethash key table) (setf (gethash key table) (cons 0 0)))))
        (incf (car cell) compile-units)
        (incf (cdr cell) transform-units)))))

(defun report-xslt30-timing (label total-units &key (top 10))
  "Print the run's split: compile, transform, and the rest of TOTAL-UNITS
   (the harness: catalogue, sources, schemas, assertions), then the TOP
   slowest stylesheets by compile and by transform. Per-case numbers are
   sub-millisecond and noisy; the totals are the figure."
  (let ((h *xslt30-timing*)
        (s (float internal-time-units-per-second)))
    (when h
      (let* ((c (gethash :compile h)) (tr (gethash :transform h))
             (rest (max 0 (- total-units c tr)))
             (all (max 1 total-units))
             (rows (loop for k being the hash-keys of (gethash :stylesheets h)
                           using (hash-value v)
                         collect (list k (car v) (cdr v)))))
        (format t "~&  ~a timing: compile ~,1F s (~,1F%), transform ~,1F s (~,1F%), harness ~,1F s (~,1F%), total ~,1F s, ~d stylesheets~%"
                label (/ c s) (* 100 (/ c all)) (/ tr s) (* 100 (/ tr all))
                (/ rest s) (* 100 (/ rest all)) (/ total-units s) (length rows))
        (flet ((top-by (key what)
                 (format t "~&  ~a slowest by ~a:~%" label what)
                 (loop for (path cu tu) in (subseq (sort (copy-list rows) #'> :key key)
                                                   0 (min top (length rows)))
                       do (format t "~&    ~8,1F ms compile ~8,1F ms transform  ~a~%"
                                  (* 1000 (/ cu s)) (* 1000 (/ tu s))
                                  (let ((p (pathname path)))
                                    (format nil "~a/~a.~a"
                                            (car (last (pathname-directory p)))
                                            (pathname-name p) (pathname-type p)))))))
          (top-by #'second "compile")
          (top-by #'third "transform"))))))

(defun case-uri-source-resolver (ts-root tc ts-dir env-ref)
  "A document resolver (URI → document or NIL) answering doc() for each
   <source uri=…> of the case's named and inline environments whose uri
   is ABSOLUTE — the file or inline content parsed on first request — or
   NIL when there is none, which is almost every case. A relative uri is
   left to the ordinary resolution against the stylesheet, which already
   reads the same file.

   The catalog schema (admin/catalog-schema.xsd, <source>): `The uri
   attribute is the URI supplied to the doc() function to access the
   document.' Not read until 2026-10-12: the XSLT 4.0 corpus's
   snapshot-03 environment supplies doc('http://www.w3.org/fots/
   snapshot/doc1.xml') as inline content, and nothing else serves it."
  (let* ((envs (remove nil (list (and env-ref (find-env-by-name ts-root env-ref))
                                 (let ((e (find-first-child tc "environment")))
                                   (and e (not (attr e "ref")) e)))))
         (sources (loop for env in envs
                        append (loop for s in (find-children env "source")
                                     for uri = (attr s "uri")
                                     when (and uri (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" uri)
                                               (or (attr s "file") (find-first-child s "content")))
                                       collect (cons uri s)))))
    (when sources
      (let ((parsed '()))
        (lambda (uri)
          (let ((hit (assoc uri sources :test #'string=)))
            (when hit
              (or (cdr (assoc uri parsed :test #'string=))
                  (let* ((s (cdr hit))
                         (content (find-first-child s "content"))
                         (doc (if content
                                  (let ((d (nav:parse-xml (nav:string-value content)
                                                          :location (merge-pathnames "inline.xml" ts-dir))))
                                    (setf (nav:base-uri d) uri)
                                    d)
                                  (parse-xml-file (merge-pathnames (attr s "file") ts-dir)))))
                    (push (cons uri doc) parsed)
                    doc)))))))))

(defvar *xslt30-stream-route* nil
  "Set by XSLT30-CASE-TRANSFORM for a case whose principal source the
   catalogue declares streaming=\"true\": :STREAMED-SOURCE when it was
   handed to the engine as a stream, :HELD-VALIDATED / :HELD-XINCLUDE when
   the harness parsed it as a tree first (ENVIRONMENT-SOURCE-RAW), or
   :SELECTION when a select or an initial match selection made the tree's
   nodes the selection. NIL for any other case. Read by the streaming
   census (test/streaming-census.lisp, F0 2026-10-21), which binds it per
   case: a held source is a degrade the engine's counters cannot see.")

(defun xslt30-case-transform (ts-root tc ts-dir test env-ref stylesheet-path
                              &key static-only)
  "The catalog's invocation of one test-case, returned as TRANSFORM's
   values (RESULT COMPILED SECONDARY RAW-RESULT). Everything is read from
   the catalog: the stylesheet; the source, or NONE (a test-case with no
   <source> has no context item); the initial template, mode, function
   and match selection; parameters; base output URI; imported schemas;
   base URI.

   Extracted 2026-09-12 from %RUN-TEST-CASE-BODY so that the Swift
   corpus export (tools/emit-xslt30-corpus.lisp) runs a case exactly as
   the gate does. The export's own RUN-CASE was a stale copy: it passed
   none of the initial-* entry points and substituted the stylesheet for
   a missing source. So its expected column for every initial-template
   case was the built-in templates copying the stylesheet's own text
   (narrative/swift-source-document-2026-09.md).

   STATIC-ONLY (the check-only mode, STATIC-ONLY-CASE-P): the static
   phase alone — XSLT:TRANSFORM :STATIC-ONLY with exactly the arguments
   compilation reads (the stylesheet, its base URI, imported schemas,
   static parameters), no source resolved and nothing evaluated."
  (when static-only
    (return-from xslt30-case-transform
      (xslt:transform (stylesheet-root stylesheet-path) nil
                      :static-only t
                      :enable-dynamic-evaluation t
                      :imported-schemas
                      (environment-stylesheet-import-schemas
                       ts-root tc env-ref ts-dir)
                      :parameters (test-case-parameters test nil (case-environment-element ts-root tc env-ref))
                      :static-parameters (test-case-parameters test t (case-environment-element ts-root tc env-ref))
                      :base-uri (pathname stylesheet-path))))
  (let* ((ss-doc (stylesheet-root stylesheet-path))
         ;; a source the engine reads as a stream is validated there,
         ;; not as a tree here (GV, 2026-10-21)
         (source-doc (resolve-environment ts-root tc env-ref ts-dir
                                          :validate (not (principal-source-streams-p
                                                          ts-root tc env-ref test ts-dir))))
         ;; the schemas the harness validates input with stay available
         ;; to the stylesheet's own validated reads (§3.14's mechanism)
         (cl-xml-vocabularies/xslt::*configured-schemas*
           (environment-input-schemas ts-root tc env-ref ts-dir))
         ;; A streamed source is the initial match
         ;; selection ONLY — see
         ;; ENVIRONMENT-SOURCE-STREAMING-P.
         (streamed-p (and source-doc
                          (environment-source-streaming-p
                            ts-root tc env-ref)))
         ;; The global context item: the environment's <source select=…>
         ;; result when it is one node, else the source document. The
         ;; catalog's select names the CONTEXT ITEM, not only the initial
         ;; match selection (below), and strip-space-023 selects a
         ;; whitespace text node that stripping removes, so an initial
         ;; template sees no global context item: XPDY0002. Until
         ;; 2026-10-06 the document stood in for it.
         (global-context-item
           (let ((select (and source-doc (not streamed-p)
                              (environment-source-select ts-root tc env-ref))))
             (or (and select
                      (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
                                (coerce select '(simple-array character (*)))
                                :environment (cl-xml-vocabularies/eval:make-environment
                                              :context-item source-doc))))
                        (cond ((and (consp v) (null (cdr v)) (nav:node-p (car v))) (car v))
                              ((nav:node-p v) v))))
                 source-doc)))
         ;; APPLY, so an ABSENT selection supplies no
         ;; keyword at all. Passing :initial-match-
         ;; selection NIL would mean the EMPTY
         ;; selection, which §2.3.3 gives its own
         ;; defined result — a different request from
         ;; "no selection, use the source document".
         (extra-args
           (multiple-value-bind (items suppliedp)
               (initial-match-selection
                 test (make-pathname :defaults stylesheet-path
                                     :name nil :type nil))
             (when (and streamed-p (or suppliedp (environment-source-select ts-root tc env-ref)))
               (setf *xslt30-stream-route* :selection))
             (cond
               (suppliedp (list :initial-match-selection items))
               ;; The environment's own <source select=…>
               ;; — see ENVIRONMENT-SOURCE-SELECT.
               (t (let ((select (and source-doc
                                     (environment-source-select
                                       ts-root tc env-ref))))
                    (cond
                      (select
                       (list :initial-match-selection
                             (cl-xml-vocabularies/eval:evaluate-xpath
                               (coerce select '(simple-array character (*)))
                               :environment
                               (cl-xml-vocabularies/eval:make-environment
                                 :context-item source-doc))))
                      ;; Streamed, no select: the document
                      ;; node is the selection, and NOT the
                      ;; global context item (below).
                      ;; Streamed, no select: the document
                      ;; is READ AS A STREAM when the
                      ;; engine can (XSLT:TRANSFORM's
                      ;; STREAMED-SOURCE; 2026-09-09), the
                      ;; parsed tree otherwise.
                      (streamed-p
                       (multiple-value-bind (raw validation)
                           (and cl-xml-vocabularies/xslt::*stream-execution*
                                (environment-source-raw ts-root tc env-ref ts-dir))
                         (when cl-xml-vocabularies/xslt::*stream-execution*
                           (setf *xslt30-stream-route*
                                 (if raw :streamed-source (environment-source-hold ts-root tc env-ref))))
                         (if raw
                             ;; validated by the engine, on the stream or,
                             ;; where it does not stream, on its tree (GV)
                             (list :streamed-source raw
                                   :streamed-source-validation validation)
                             (list :initial-match-selection
                                   (list source-doc))))))))))))
    ;; SOURCE-DOC, not (OR SOURCE-DOC SS-DOC): a
    ;; catalog test-case with no <source> genuinely
    ;; has NO context item (XSLT 3.0 §2.3.2's no-
    ;; source invocation) — context-item-006/014
    ;; need this exactly (context-item-enforcement-
    ;; 2026-08 stage 1). Substituting the STYLESHEET
    ;; document as a stand-in source was silent and
    ;; unexplained; XSLT:TRANSFORM's SOURCE-NODE is
    ;; now optional so NIL here is a real request,
    ;; not an omission.
    ;; COMPILE, then TRANSFORM the compiled stylesheet, each timed
    ;; (*XSLT30-TIMING*). The compile step is the static-only exit with
    ;; exactly the arguments compilation reads — the same call the
    ;; check-only mode makes — so a static error is raised from it as it
    ;; was from inside the full call; the full call is then handed the
    ;; result (:COMPILED-STYLESHEET) and compiles nothing. Imported schemas
    ;; and parameters are computed ONCE, so both calls see the same
    ;; objects (2026-10-09).
    (let* ((imported (environment-stylesheet-import-schemas ts-root tc env-ref ts-dir))
           (params (test-case-parameters test nil (case-environment-element ts-root tc env-ref)))
           (static-params (test-case-parameters test t (case-environment-element ts-root tc env-ref)))
           (t-compile (get-internal-real-time))
           (t-run nil)
           (compiled nil))
     (unwind-protect
      (progn
       (setf compiled (nth-value 1 (xslt:transform ss-doc nil
                                                   :static-only t
                                                   :enable-dynamic-evaluation t
                                                   :imported-schemas imported
                                                   :parameters params
                                                   :static-parameters static-params
                                                   :base-uri (pathname stylesheet-path)))
             t-run (get-internal-real-time))
    (apply #'xslt:transform ss-doc (if streamed-p nil global-context-item)
                    :compiled-stylesheet compiled
                    ;; The harness runs the W3C
                    ;; suite's own material — a
                    ;; trusted caller by definition.
                    :enable-dynamic-evaluation t
                    ;; <output file="…"/> — the base
                    ;; output URI (fn:current-output-uri,
                    ;; 2026-09-06); `#absent' or none
                    ;; means no base output URI.
                    :base-output-uri
                    (test-case-base-output-uri test ts-dir)
                    ;; <output tree="no"/> — the case reads the RAW
                    ;; result (a JSON or adaptive output method's, XSLT
                    ;; 3.0 §25.1). With no tree attribute, a case whose
                    ;; assertions are ALL serialization-shaped leaves the
                    ;; decision to the stylesheet's method (character-map-
                    ;; 026: adaptive, `<output serialize="yes"/>' alone);
                    ;; a case asserting over the result as a TREE gets one
                    ;; whatever the method says (maps-017 declares
                    ;; method="json" and asserts `/out = …'). 2026-09-16.
                    :build-tree
                    (let ((o (find-first-child test "output")))
                      (cond ((and o (equal (attr o "tree") "no")) nil)
                            ((%serialization-only-assertions-p
                              (find-first-child tc "result"))
                             nil)
                            (t :yes)))
                    :imported-schemas imported
                    :parameters params
                    :static-parameters static-params
                    ;; <initial-template name='main'/> —
                    ;; the catalog's named-entry-point
                    ;; invocation (2026-08-06; the hof /
                    ;; initial-template sets are written
                    ;; entirely in this style).
                    :initial-template
                    ;; EXPANDED against the catalog's own prefixes, as
                    ;; the initial function's name is: call-template-0105
                    ;; binds my: to another URI than the stylesheet's
                    ;; my:temp, and wants XTDE0040 (2026-10-05).
                    (let ((it (find-first-child
                               test "initial-template")))
                      (and it (expand-catalog-qname (attr it "name") it)))
                    ;; <initial-mode name='a'/> — the
                    ;; other half of the same invocation
                    ;; API, and it was not read at all.
                    ;; A stylesheet whose templates all
                    ;; carry a mode then matched nothing
                    ;; and returned an empty result,
                    ;; which reads as a template-matching
                    ;; failure rather than a harness one.
                    :initial-mode
                    (let ((im (find-first-child
                               test "initial-mode")))
                      (and im (expand-catalog-qname (attr im "name") im)))
                    :template-params (initial-invocation-parameters test nil)
                    :tunnel-params (initial-invocation-parameters test t)
                    ;; §2.3.3's initial match selection
                    ;; rides in EXTRA-ARGS above, not
                    ;; here — see that binding.
                    ;; <initial-function name='my:foo'>
                    ;;   <param select='1234'/>…
                    ;; — XSLT 3.0 §2.3's third
                    ;; invocation form: call a public
                    ;; stylesheet FUNCTION and take its
                    ;; result as the whole result. The
                    ;; driver never read it, so all 35
                    ;; cases ran the default entry
                    ;; point instead and the ten that
                    ;; expect XTDE0041 saw a transform
                    ;; that quietly succeeded.
                    :initial-function
                    (let ((if- (find-first-child
                                test "initial-function")))
                      (and if- (expand-catalog-qname
                                (attr if- "name") if-)))
                    :function-arguments
                    (let ((if- (find-first-child
                                test "initial-function")))
                      (when if-
                        (loop for p in (find-children if- "param")
                              for sel = (attr p "select")
                              when sel
                                collect (cl-xml-vocabularies/eval:evaluate-xpath
                                         (coerce sel '(simple-array character (*)))
                                         :environment
                                         (cl-xml-vocabularies/eval:make-environment)))))
                    ;; the MODULE's URI, not its directory: the static
                    ;; base URI is the stylesheet's own (accessor-030,
                    ;; `ends-with(static-base-uri(), 'accessor-030.xsl')')
                    :base-uri (pathname stylesheet-path)
                    ;; <output tree="no"/> not serialized (RAW-RESULT-CASE-P;
                    ;; a result-var only names it, X45b): the RAW result
                    ;; sequence of ANY invocation — a sequence sink and
                    ;; :finish :sequence (PRINCIPAL-RESULT-OF), whose items
                    ;; %RAW-RESULT-VIEW turns into the raw result and a
                    ;; document view. Until 2026-10-06 only an initial
                    ;; function had one, and initial-template-004's
                    ;; xs:decimal* arrived as one text node.
                    (append (and (raw-result-case-p test)
                                 (list :result-sink (nav:make-sequence-sink)
                                       :finish :sequence))
                            ;; <source uri=…> documents for doc() —
                            ;; CASE-URI-SOURCE-RESOLVER — and then the
                            ;; network mock's table for the running case,
                            ;; any other http(s) URI refused by name:
                            ;; fn:document's door, which never reaches the
                            ;; scheme registry (NETWORK-MOCK-DOCUMENT-RESOLVER;
                            ;; internal record of 2026-11-27), every case's since internal record of 2026-11-29
                            (list :document-resolver
                                  (network-mock-document-resolver
                                   (case-uri-source-resolver ts-root tc ts-dir env-ref)))
                            extra-args)))
      (let ((now (get-internal-real-time)))
        (record-xslt30-timing stylesheet-path
                              (- (or t-run now) t-compile)
                              (if t-run (- now t-run) 0)))))))

(defvar *xslt30-ir-shape* (list :violations '() :heads '() :validated 0)
  "What the IR shape validator (src/xslt/ir-shapes.lisp,
   VALIDATE-STYLESHEET-IR) found over every stylesheet this driver
   compiled: :violations (HEAD KIND DETAIL triples), :heads (every
   head seen), :validated (top-level IR lists walked). Recorded by
   %RUN-TEST-CASE-BODY below — defined BEFORE it, because a special
   defvar'd after its first reader is exactly what the cold-compile
   guard exists to catch (it did, gate 9, 2026-09-17); read by
   test/ir-shape-suite.lisp.")

(defvar *xslt30-ir-shape-bytes* 0
  "Bytes the IR shape recording (VALIDATE-STYLESHEET-IR, in
   %RUN-TEST-CASE-BODY) has consed in this image, to the byte
   (BYTES-CONSED-EXACTLY around it). RUN-XSLT30-GATE and
   RUN-XSLT30-CEILINGS read it before and after each set and leave the
   difference out of the set's *XSLT30-CONSING* figure (internal record of 2026-11-10, David's
   decision of 2026-11-10): the harness's cost, not the engine's — a median 3.7% of
   an XSLT 3.0 set in gate order at 6be02b4c, at most 10.8%
   (strip-type-annotations; internal record of 2026-11-10 S1). Defined here, before its
   first reader, for the cold-compile guard's reason above.")

;;; ===================================================================
;;; Catalog resources and the offline mirror (shared-resolver, 2026-09-27)
;;; ===================================================================
;;;
;;; A test environment may declare <resource uri= file= media-type=
;;; encoding=>: the file a URI retrieves, and what a transport would
;;; say about it. The QT3 driver has always mapped these; this one did
;;; not read them at all. And two of them (fn/unparsed-text,
;;; fn/document) name LIVE w3.org pages as their file — the suite ships
;;; no copy — so the harness keeps one: test/resource-mirror/, fetched
;;; once with the transport's headers, read here into
;;; *URI-RESOURCE-OVERRIDES*. Nothing in a run touches the network.

(defvar *resource-mirror-manifest* :unread
  "test/resource-mirror/manifest.sexp, read once: a list of plists
   (:uri :file :media-type :charset …).")

(defvar *resource-mirror-dir* nil)

(defun resource-mirror-dir ()
  "test/resource-mirror/, resolved through ASDF ONCE: resolving it per
   case cost every set 3-8 MB of consing (gate 93, 91 sets over their
   consing ceilings)."
  (or *resource-mirror-dir*
      (setf *resource-mirror-dir*
            (asdf:system-relative-pathname :cl-xml-vocabularies "test/resource-mirror/"))))

(defun resource-mirror-manifest ()
  (when (eq *resource-mirror-manifest* :unread)
    (setf *resource-mirror-manifest*
          (let ((p (merge-pathnames "manifest.sexp" (resource-mirror-dir))))
            (and (probe-file p)
                 (with-open-file (in p)
                   (let ((*read-eval* nil)) (read in)))))))
  *resource-mirror-manifest*)

(defun %mirror-entry-override (entry &key media-type charset)
  "A manifest ENTRY as an override (uri :path … :media-type … :charset
   …); MEDIA-TYPE / CHARSET, when given, are the catalog's own and win."
  (list* (getf entry :uri)
         :path (merge-pathnames (getf entry :file) (resource-mirror-dir))
         :media-type (or media-type (getf entry :media-type))
         :charset (or charset (getf entry :charset))
         nil))

(defun %remote-uri-p (s)
  (and s (or (string-equal "http://" s :end2 (min 7 (length s)))
             (string-equal "https://" s :end2 (min 8 (length s))))))

(defun case-mirror-overrides (ts-root tc envs)
  "The mirror entries a case NAMES, as overrides: the remote URIs its
   environments ENVS declare as a <resource file=…>, and those its own or
   its set's dependencies declare as <available_documents value=…>, each
   standing for a mirror body — and every manifest entry for one of those
   bodies, so a URI the catalogue spells differently (unparsed-text-2002
   declares the https:// pages its set's environment maps as http://) is
   found. NIL, allocating nothing, for a case that names none — almost
   every case. Until internal record of 2026-11-27 R8 every entry went to every case (internal record of 2026-11-27
   F8): the QT catalogues scope a body to the cases that name it on purpose
   (QT4 fn-unparsed-text-available-012a expects a URI its siblings map to
   be unavailable), and a global table can turn such a case."
  (let* ((manifest (resource-mirror-manifest))
         (named (append
                 (loop for env in envs
                       append (loop for r in (find-children env "resource")
                                    for file = (attr r "file")
                                    when (%remote-uri-p file) collect file))
                 (loop for holder in (list tc ts-root)
                       for deps = (and holder (find-first-child holder "dependencies"))
                       when deps
                         append (loop for d in (find-children deps "available_documents")
                                      for v = (attr d "value")
                                      when (%remote-uri-p v) collect v))))
         (bodies (and named
                      (loop for e in manifest
                            when (member (getf e :uri) named :test #'string=)
                              collect (getf e :file)))))
    (and bodies
         (loop for e in manifest
               when (member (getf e :file) bodies :test #'string=)
                 collect (%mirror-entry-override e)))))

(defun case-collections (ts-root tc ts-dir env-ref)
  "The catalog's <collection uri=…> declarations for a case's named and
   inline environments, as *AVAILABLE-COLLECTIONS* entries: the
   collection URI as written → its <source file=…>s as absolute file:
   URIs. NIL (allocating nothing) when there are none — which is almost
   every case."
  (let ((envs (remove nil (list (and env-ref (find-env-by-name ts-root env-ref))
                                (let ((e (find-first-child tc "environment")))
                                  (and e (not (attr e "ref")) e))))))
    (loop for env in envs
          append (loop for c in (find-children env "collection")
                       for uri = (attr c "uri")
                       when uri
                         collect (cons uri
                                       (loop for src in (find-children c "source")
                                             for file = (attr src "file")
                                             when file
                                               ;; the engine's rendering of the PATH
                                               ;; (internal record of 2026-12-16: on Windows file:///C:/…,
                                               ;; where `file://' + the namestring made
                                               ;; the drive an authority, refused), the
                                               ;; catalogue's fragment kept as written
                                               ;; (doc15.xml#frag2, collection-004/005)
                                               collect (let ((hash (position #\# file)))
                                                         (concatenate 'string
                                                                      (cl-xml-vocabularies/fn::path-to-file-uri
                                                                       (merge-pathnames (subseq file 0 hash) ts-dir))
                                                                      (if hash (subseq file hash) "")))))))))

(defun case-resource-overrides (ts-root tc ts-dir env-ref)
  "The *URI-RESOURCE-OVERRIDES* a case runs under: each <resource> its
   named and inline environments declare — a local file resolved against
   TS-DIR, a remote one taken from the mirror — carrying the catalog's
   media-type and encoding (external information, F&O 3.1 §14.6.1); then
   the mirror entries the case names (CASE-MIRROR-OVERRIDES), the
   harness's offline copy of the web, so a URI the catalog spells
   differently (unparsed-text-2002 calls http:// pages as https://) is
   still found. Every mirror entry went to every case until internal record of 2026-11-27 R8."
  (let* ((manifest (resource-mirror-manifest))
         (envs (remove nil (list (and env-ref (find-env-by-name ts-root env-ref))
                                 (let ((e (find-first-child tc "environment")))
                                   (and e (not (attr e "ref")) e)))))
         (declared
           (loop for env in envs
                 append (loop for r in (find-children env "resource")
                              for uri = (attr r "uri")
                              for file = (attr r "file")
                              for media-type = (attr r "media-type")
                              for charset = (attr r "encoding")
                              when (and uri file)
                                collect (if (%remote-uri-p file)
                                            (let ((m (find file manifest
                                                           :key (lambda (e) (getf e :uri))
                                                           :test #'string=)))
                                              (and m (%mirror-entry-override
                                                      m :media-type media-type :charset charset)))
                                            (list* uri :path (merge-pathnames file ts-dir)
                                                   :media-type media-type :charset charset nil))))))
    ;; The common case — no <resource> and no mirror body named — is NIL
    ;; and allocates nothing.
    (let ((mirror (case-mirror-overrides ts-root tc envs)))
      (and (or declared mirror)
           (append (remove nil declared) mirror)))))

(defvar *timeout-rerun* nil
  "True while %RUN-TEST-CASE-BODY runs a case AGAIN because its first run
   timed out (internal record of 2026-12-03 item 5): a second timeout is then the verdict.")

(defun %run-test-case-body (ts-root tc ts-dir &key verbose)
  "The body of RUN-SINGLE-TEST-CASE. Call that, not this: it is the
   one that guarantees a result line."
  (multiple-value-bind (dep-ok reason) (test-dependencies-ok-p tc)
    (unless dep-ok
      (emit-result-line verbose "SKIP" (attr tc "name") "~A" reason)
      (return-from %run-test-case-body (values :skip reason))))
  ;; a case retrieving a body no suite ships: skipped by name
  ;; (NETWORK-MOCK-UNSHIPPED; internal record of 2026-11-27, decision of 2026-11-27)
  (let ((why (network-mock-unshipped (attr tc "name"))))
    (when why
      (emit-result-line verbose "SKIP" (attr tc "name") "network body unshipped: ~A" why)
      (return-from %run-test-case-body
        (values :skip (format nil "network body unshipped: ~a" why)))))
  (let* ((name (attr tc "name"))
         ;; the key the network mock's table is scoped by (internal record of 2026-11-27)
         (*network-mock-case* name)
         ;; A FRESH package library per case — what REGISTER-CASE-
         ;; PACKAGES's docstring always said happened and nothing did:
         ;; the library was the global one, so a case's packages stayed
         ;; registered for every later case of the run. package-021err
         ;; passed on package-021's leftover `urn:use-me' (its own used
         ;; package does not compile; alone it raises XTSE3000), found
         ;; 2026-09-26.
         (xslt::*package-library* (make-hash-table :test 'equal))
         ;; …and this case's library packages that did not compile
         ;; (%LIBRARY-ERROR-FOR)
         (*case-package-compile-errors* (make-hash-table :test 'equal))
         (env-ref (let ((env (find-first-child tc "environment")))
                    (and env (attr env "ref"))))
         ;; The catalog's <resource> declarations, and the harness's
         ;; offline mirror of the remote ones (CASE-RESOURCE-OVERRIDES).
         (cl-xml-vocabularies/fn:*uri-resource-overrides*
           (case-resource-overrides ts-root tc ts-dir env-ref))
         ;; …and its <collection>s (CASE-COLLECTIONS)
         (cl-xml-vocabularies/fn:*available-collections*
           (case-collections ts-root tc ts-dir env-ref))
         (test (find-first-child tc "test"))
         ;; the check-only mode, for a case it admits (*XSLT30-STATIC-ONLY*)
         (static-only (and *xslt30-static-only* (static-only-case-p tc)))
         ;; feature `streaming-fallback' (case or set): run the processor
         ;; in its streaming-fallback configuration (XSLT 3.0 §19.10)
         (cl-xml-vocabularies/xslt::*streaming-fallback*
           (or (declares-feature-p tc "streaming-fallback")
               (declares-feature-p ts-root "streaming-fallback")))
         ;; the output version the case's XML_1.1 dependency chooses, as
         ;; the QT3 driver binds it (XSLT-CASE-OUTPUT-VERSION; internal record of 2026-11-15)
         (cl-xml-vocabularies/fn::*default-output-version*
           (xslt-case-output-version tc ts-root))
         ;; …and the run's XML version, the explicit host option the same
         ;; dependency is (internal record of 2026-12-08, decision of 2026-12-07): a case that depends on
         ;; XML_1.1 runs under XML 1.1's Char; any other, under 1.0 unless
         ;; its source declares 1.1 (FN::RUN-XML-VERSION, in TRANSFORM)
         (cl-xml-vocabularies/fn::*xml-character-version*
           (xslt-case-output-version tc ts-root))
         ;; <enable_assertions satisfied="false"/>: the processor's
         ;; external switch off (spec:xslt-30#assertions “Assertions”);
         ;; otherwise on, the engine's own default for a transformation
         ;; it runs itself (CASE-SWITCH-DEPENDENCY, internal record of 2026-11-09 S2)
         (cl-xml-vocabularies/xslt::*xsl-assertions-enabled*
           (not (eq (case-switch-dependency tc ts-root "enable_assertions") :false)))
         ;; <ignore_doc_failure/>: fn:document recovers by ignoring a
         ;; failed retrieval (spec:xslt-30#func-document “fn:document”)
         (cl-xml-vocabularies/fn::*document-failures-ignored*
           (eq (case-switch-dependency tc ts-root "ignore_doc_failure") :true)))
    (when (null test)
      (return-from %run-test-case-body (values :skip "no <test>")))
    ;; §3.5: a test-case may ship LIBRARY packages beside its
    ;; principal one, declared in the catalog (<package file= uri=
    ;; package-version= role="secondary">) rather than referenced
    ;; from the stylesheet — use-package resolves by NAME through
    ;; the engine's library, so the harness is what populates it.
    (let* ((principal-package (register-case-packages test ts-dir))
           ;; 29 of this set's 75 <package> declarations live in the
           ;; ENVIRONMENT rather than the <test> — shared library
           ;; packages, referenced by several cases. Reading only
           ;; <test> found the principal and none of its libraries,
           ;; which presented as "no package named …" for 51 cases.
           (ignore-env-packages
             (let ((env (or (and env-ref (find-env-by-name ts-root env-ref))
                            (find-first-child tc "environment"))))
               (when env (register-case-packages env ts-dir))))
           ;; the catalogue's principal module, the test's own, an embedded
           ;; one (XSLT 3.0 §3.13) or the ENVIRONMENT's — a whole set can
           ;; share one, and regex-syntax does exactly that:
           ;;
           ;;   <environment name="regex-syntax">
           ;;     <stylesheet file="re.xsl"/>
           ;;   </environment>
           ;;
           ;; Looking only at <test> skipped every such case before it ran.
           ;; Three sets alone — regex-syntax, regex-syntax-xslt20,
           ;; regex-classes — are 2097 cases, all reported as "skip" for
           ;; want of one lookup. CASE-PRINCIPAL-STYLESHEET, the owner the
           ;; corpus export shares (afl-fa FA2, 2026-10-17).
           (selected (multiple-value-list
                      (case-principal-stylesheet ts-root tc ts-dir test env-ref)))
           (stylesheet-file (or principal-package ignore-env-packages (first selected)))
           (*embedded-stylesheet-id*
             (and (equal stylesheet-file (first selected)) (second selected))))
      (unless stylesheet-file
        (return-from %run-test-case-body (values :skip "no <stylesheet file=>")))
      (let* ((stylesheet-path (merge-pathnames stylesheet-file ts-dir)))
        (handler-case
            (cl-xml-vocabularies/eval:with-discharge-log (discharge-log)
            ;; Until internal record of 2026-12-07 (decision of 2026-12-07(a)) result-tree provenance
            ;; tables were bound here too, for a `produced by' line on
            ;; a failure; no transform has written them since internal record of 2026-12-06.
            (let (;; Collect xsl:message content for <assert-message>.
                  ;; Also quiets the survey: a run of 14,600 cases
                  ;; otherwise interleaves every stylesheet's messages
                  ;; into the progress output.
                  (xslt:*xsl-message-sink*
                    (make-array 0 :adjustable t :fill-pointer t))
                  ;; ... and the processor's warnings, for <assert-warning>
                  (xslt:*xsl-warning-sink*
                    (make-array 0 :adjustable t :fill-pointer t)))
            (multiple-value-bind (result-doc compiled secondary raw-result)
                (host:with-timeout 60
                  ;; a used package that did not compile: the case's
                  ;; error is ITS error, not the XTSE3000 its absence
                  ;; raises (%LIBRARY-ERROR-FOR)
                  (handler-bind ((error (lambda (c)
                                          (let ((lib (%library-error-for c)))
                                            (when lib (error lib))))))
                    (xslt30-case-transform ts-root tc ts-dir test env-ref stylesheet-path
                                           :static-only static-only)))
              ;; The IR shape recording (src/xslt/ir-shapes.lisp): every
              ;; compiled stylesheet walked against the shape column, in
              ;; this pass. Never affects the case's verdict. Its bytes
              ;; are read exactly into *XSLT30-IR-SHAPE-BYTES*, which the
              ;; set's consing figure leaves out (internal record of 2026-11-10).
              (when (and compiled (fboundp 'xslt::validate-stylesheet-ir))
                (let ((before (bytes-consed-exactly)))
                  (handler-case
                      (multiple-value-bind (violations n heads legacy) (xslt::validate-stylesheet-ir compiled)
                        (setf (getf *xslt30-ir-shape* :violations)
                              (nconc violations (getf *xslt30-ir-shape* :violations))
                              (getf *xslt30-ir-shape* :heads)
                              (nconc heads (getf *xslt30-ir-shape* :heads)))
                        (incf (getf *xslt30-ir-shape* :validated) n)
                        ;; Calls in the pre-:call spelling — the ratchet
                        ;; the call-head migration (2026-09-17) drives to 0.
                        (incf (getf *xslt30-ir-shape* :legacy-calls 0) (or legacy 0)))
                    (error () nil))
                  (incf *xslt30-ir-shape-bytes* (- (bytes-consed-exactly) before))))
              ;; Find the expected result and run the assertion. Some
              ;; assertions (serialization-matches) need the SERIALIZED
              ;; string rather than the result DOM; we pass both.
              (let* ((raw-view (multiple-value-list (%raw-result-view result-doc raw-result)))
                     (result-doc (first raw-view))
                     (*raw-result* (second raw-view))
                     (*messages* (coerce xslt:*xsl-message-sink* 'list))
                     (*warnings* (coerce xslt:*xsl-warning-sink* 'list))
                     (*secondary-results* secondary)
                     (result-node (find-first-child tc "result"))
                     (assertions (find-assertion-children result-node)))
                ;; its value, for a failure's digest: the raw sequence when
                ;; there is one, else the result tree (internal record of 2026-11-29)
                (note-case-value (or *raw-result* result-doc) #'case-value-rendering)
                (unless assertions
                  ;; A result carrying ONLY <error code=…> means the
                  ;; transform was REQUIRED to raise — succeeding is a
                  ;; conformance failure, not a skip (phase 2b).
                  (let ((expected (expected-error-codes tc)))
                    (return-from %run-test-case-body
                      (if expected
                          (let ((d (format nil "expected error ~{~A~^|~}, ~
                                               transform succeeded~:[~; ~
                                               (static phase only)~]"
                                           expected static-only)))
                            (register-fwb-capture name :desc d :result-doc result-doc
                                                  :compiled compiled :secondary secondary
                                                  :raw-result *raw-result*)
                            (values :fail d))
                          (values :skip "no assertion in <result>")))))
                (let ((any-fail nil) (any-skip nil) (last-desc ""))
                  (dolist (a assertions)
                    (multiple-value-bind (r desc)
                        (check-assertion a result-doc tc ts-dir compiled)
                      (setf last-desc desc)
                      (cond
                        ((eq r :skip) (setf any-skip t))
                        ((null r) (setf any-fail t)))))
                  (cond
                    (any-fail
                      (emit-result-line verbose "FAIL" name "~A" last-desc)
                      (register-fwb-capture name :desc last-desc :result-doc result-doc
                                            :compiled compiled :secondary secondary
                                            :env-ref env-ref :stylesheet-path stylesheet-path
                                            :raw-result *raw-result*)
                      (when verbose
                        ;; SELF-REPORTING. A failing case whose
                        ;; transform SWALLOWED an error is a different
                        ;; animal from one that merely got a different
                        ;; answer: the first has its cause sitting
                        ;; right there. Printed only on FAILURE — a
                        ;; discharge is frequently correct (that is
                        ;; what discharge IS), so reporting them
                        ;; unconditionally would bury the signal.
                        ;; (until internal record of 2026-12-07 a focus replay followed, at the
                        ;; instruction the retired provenance tables named)
                        (report-discharges discharge-log))
                      (values :fail last-desc))
                    (any-skip
                      (emit-result-line verbose "SKIP" name "~A" last-desc)
                      (values :skip last-desc))
                    (t (emit-result-line verbose "OK" name)
                       (values :pass last-desc))))))
          ;; Unimplemented XSLT features → skip, not fail.
          ))
          (xslt:xslt-not-implemented (c)
            (emit-result-line verbose "SKIP" name "unimplemented: ~A" c)
            (values :skip (format nil "unimplemented: ~A" c)))
          ;; Sweep survivability (2026-08-05): stack exhaustion is a
          ;; STORAGE-CONDITION, not an ERROR — without this clause one
          ;; runaway test kills the whole 8,628-case sweep (it did,
          ;; twice: the circular-key recursion pre-gap-14, then
          ;; unicode-90's million-codepoint simple-map). Likewise
          ;; SB-EXT:TIMEOUT (from the 60s with-timeout above) is a
          ;; SERIOUS-CONDITION outside ERROR. Both record as :fail
          ;; with the condition class named, so driver hardening can
          ;; never masquerade as engine conformance.
          (storage-condition (c)
            (emit-result-line verbose "ERR" name "storage: ~A" (type-of c))
            (values :fail (format nil "storage-condition: ~A" (type-of c))))
          ;; …but a case that timed out is run AGAIN, once, after a full
          ;; GC, before it counts as a timeout, and the second run is its
          ;; verdict: a time budget measures the case, not what else the
          ;; host was doing (internal record of 2026-12-03 item 5; the port's catalog-007 ran
          ;; 19.8 s alone and timed out at 20 s under four jobs). The re-run
          ;; reports its own line, and its description the time it took.
          (host:timeout ()
            (if *timeout-rerun*
                (progn (emit-result-line verbose "ERR" name "timeout")
                       (values :fail "timeout: exceeded 60s"))
                (let ((*timeout-rerun* t)
                      (t0 (progn (host:gc :full t) (get-internal-real-time))))
                  (multiple-value-bind (result desc)
                      (%run-test-case-body ts-root tc ts-dir :verbose verbose)
                    (values result
                            (format nil "~a (re-run alone after a timeout: ~,1f s)" desc
                                    (/ (- (get-internal-real-time) t0) internal-time-units-per-second)))))))
          (error (c)
            (note-case-code c)
            ;; Phase 2b: a raised error PASSES when the test expects
            ;; it and the engine's code channel (typed slot /
            ;; :error-code / message scrape) names an expected code.
            (let ((expected (expected-error-codes tc)))
              (cond
                ((and expected (raised-code-matches-p c expected))
                 ;; any code (XXXX9999) or one of several: the code is
                 ;; recorded with the pass, for the case register (internal record of 2026-11-29)
                 (when (or (rest expected) (member "XXXX9999" expected :test #'string=))
                   (note-case-pass-code))
                 (emit-result-line verbose "OK" name "raised expected error")
                 (values :pass "expected error raised"))
                (expected
                 ;; The greedy column (2026-09-05): a wrong-code
                 ;; failure re-compiles the stylesheet under
                 ;; *STATIC-ERROR-POLICY* :all and reports whether the
                 ;; expected code is in the collected set. Verdict
                 ;; unchanged — the column says which failures are an
                 ;; ORDERING difference and which are a missing check.
                 ;; A case in *XSLT30-MEMBERSHIP-VERDICTS* passes when
                 ;; the expected code is in that set — and says so.
                 (multiple-value-bind (greedy hit) (greedy-column stylesheet-path expected)
                   (if (and hit (assoc name *xslt30-membership-verdicts* :test #'equal))
                       (progn
                         (note-case-pass-code)
                         (emit-result-line verbose "OK" name
                                           "membership: ~A in the static-error set, first ~A"
                                           hit (or (cl-ppcre:scan-to-strings
                                                    "\\b[A-Z]{4}[0-9]{4}\\b" (princ-to-string c))
                                                   "?"))
                         (values :pass (format nil "expected error by membership (~A)" greedy)))
                       (progn
                         (emit-result-line verbose "FAIL" name
                                           "expected ~{~A~^|~} got: ~A~@[  [~A]~]"
                                           expected c greedy)
                         (values :fail
                                 (format nil "expected error ~{~A~^|~}, got: ~A~@[  [~A]~]"
                                         expected c greedy))))))
                (t
                 (emit-result-line verbose "ERR" name "~A" c)
                 (values :fail (format nil "~A" c)))))))))))

;;; ===================================================================
;;; Running a test-set (one file)
;;; ===================================================================

(defun test-set-regex-dialect (ts-root)
  "The regex dialect tier a test-set is written for.

   Derived from the set's own <dependencies><spec>, not from a list
   kept here: a set declaring XSLT20 asserts the 2.0 grammar, where
   `(?:…)` does not exist and is FORX0002. The suite ships the same 979
   patterns for both levels and disagrees about exactly 38, all of them
   that construct, so this is the whole of the difference.

   Anything else runs at the default — the maximum, which restricts
   nothing.

   WHY THIS BINDING OUTLIVES THE ENGINE'S OWNER (RX1, 2026-10-13). The
   engine now picks a regex's tier itself, from the language version
   (FN::REGEX-DIALECT): 3.1's tier for 3.1, 4.0's for 4.0. No language
   version is XPath 2.0's — an XSLT 3.0 processor gives a version=\"2.0\"
   stylesheet 3.0's syntax — so the 2.0 tier can only be asked for, and
   this is the harness asking. The owner honours an ambient tier that is
   LOWER than the version's; :MAXIMAL is the top of heddle's table and is
   never lower."
  (let ((deps (find-first-child ts-root "dependencies")))
    (if (and deps
             (dolist (spec (find-children deps "spec") nil)
               (let ((v (attr spec "value")))
                 (when (and v (string= v "XSLT20")) (return t)))))
        :xpath-2.0
        :maximal)))

(defvar *xslt30-failure-log* nil
  "When bound to a one-element list, RUN-XSLT30-TEST-SET pushes a
   (:set :case :desc) plist onto its car for every FAILING case.

   The census point for the tractability survey. Its sibling on the QT3
   side is *QT3-EXPECTED-ERROR-LOG*, and both exist for the same
   reason: a per-set total says a set is red and says nothing that can
   be classified. Written at the verdict, so a case that fails for two
   reasons is recorded once, under the one that decided it.

   NIL by default -- the gate runs these sets on every change and must
   not pay for a census nobody asked for.")

(defun xslt30-set-unicode-version (name ts-root)
  "The Unicode version test-set NAME runs at (U2, 2026-10-22): the named
   table's (+UNICODE-VERSION-SETS+, for a set that compares against several
   versions itself), else the shipped version its set-level unicode-version
   dependency names, else the engine's default."
  (or (second (assoc name +unicode-version-sets+ :test #'equal))
      (let ((deps (find-first-child ts-root "dependencies")))
        (and deps
             (loop for uv in (find-children deps "unicode-version")
                   thereis (shipped-unicode-version (or (attr uv "value") "")))))
      +engine-unicode-version+))

(defun run-xslt30-test-set (name &key verbose cross-version)
  "Run every test-case in the test-set NAME. Returns
   (values run pass fail skip).

   CROSS-VERSION binds *CROSS-VERSION*, running cases whose <spec>
   names an XSLT version this processor is not — see that variable
   for why the default is off and what the one intended use is.

   Every case the body tallies it also NOTE-CASEs, so *CASE-OBSERVER* gets
   one record per case for the set (afl-tog T1, 2026-10-22).

   The corpus's documents are this harness's own, so it GRANTS the parse
   trust, DOM:*TRUST-EXTERNAL* T, for the set (the engine's default is NIL:
   decision of 2026-11-21, internal record of 2026-11-21); a case's own 4.0 option still narrows it.

   The set's http(s) is the network mock (WITH-NETWORK-MOCK; internal record of 2026-11-27,
   decision of 2026-11-27), as the QT driver's is; fn:document reaches it through
   the case's document resolver (XSLT30-CASE-TRANSFORM)."
  (with-case-records ("xslt30" name)
    (let ((cl-xml-vocabularies/dom:*trust-external* t))
      (with-network-mock ()
        (%run-xslt30-test-set name :verbose verbose :cross-version cross-version)))))

(defun %run-xslt30-test-set (name &key verbose cross-version)
  "The body of RUN-XSLT30-TEST-SET, which collects the records its
   NOTE-CASE calls make. Call that, not this. Returns
   (values run pass fail skip).

   CROSS-VERSION binds *CROSS-VERSION*, running cases whose <spec>
   names an XSLT version this processor is not — see that variable
   for why the default is off and what the one intended use is."
  (let* ((entry (assoc name (parse-catalog) :test #'equal))
         (*cross-version* cross-version))
    (unless entry
      (error "No test-set named ~S in the XSLT30TS catalog." name))
    (let* ((ts-path (cdr entry))
           (ts-dir (make-pathname :defaults ts-path :name nil :type nil))
           (ts-doc (parse-xml-file ts-path))
           (ts-root (nav:document-element ts-doc))
           ;; a band's selection (*CASE-SELECTOR*; internal record of 2026-11-28): a case it
           ;; answers NIL for is not this run's, and is never counted
           (tcs (remove-if-not (lambda (tc) (case-selected name tc))
                               (find-children ts-root "test-case")))
           ;; Parse this set's patterns at the tier it was written for.
           (heddle:*regex-dialect*
             (test-set-regex-dialect ts-root))
           (*current-test-set-name* name)
           ;; the Unicode version the set's dependency or the named table
           ;; chose (U2)
           (cl-xml-vocabularies/text:*unicode-version* (xslt30-set-unicode-version name ts-root))
           (*result-lines-printed* 0)
           (*greedy-tally* (cons 0 0))
           (run 0) (pass 0) (fail 0) (skip 0))
      ;; Set-level dependencies gate the WHOLE set. Checked once here
      ;; rather than per case: the catalog states them at set level
      ;; precisely because they apply to every case in it.
      (multiple-value-bind (set-ok set-reason) (test-dependencies-ok-p ts-root)
        (unless set-ok
          (when verbose
            (format t "~&  [skip set ~a — ~a]~%" name set-reason))
          (dolist (tc tcs)
            (note-case (attr tc "name") :skipped :reason set-reason))
          ;; a set whose Unicode pack this host has not built is not
          ;; applicable HERE (internal record of 2026-12-08 slice 3): every case recorded by
          ;; name with the reason, none counted against a skip ceiling
          (return-from %run-xslt30-test-set
            (if (eql 0 (search "unicode-pack=" set-reason))
                (values 0 0 0 0)
                (values (length tcs) 0 0 (length tcs))))))
      (dolist (tc tcs)
        (incf run)
        (multiple-value-bind (result desc)
            ;; …and one it answers a reason keyword for is a route's skip
            (let ((selected (case-selected name tc)))
              (if (keywordp selected)
                  (values :skip selected)
                  (run-single-test-case ts-root tc ts-dir :verbose verbose)))

          ;; one record per case (afl-tog T1): a skip carries the
          ;; driver's reason text — a dependency, or `unimplemented: …'
          (note-case (attr tc "name")
                     (ecase result (:pass :pass) (:fail :fail) (:skip :skipped))
                     :reason (and (eq result :skip) desc (princ-to-string desc)))
          (ecase result
            (:pass (incf pass))
            (:fail (incf fail)
                   ;; The REASON was always computed and always thrown
                   ;; away (`(declare (ignore desc))`), so a
                   ;; 2,584-failure survey reported totals and nothing
                   ;; about WHY -- the QT3 side has carried per-failure
                   ;; reasons for months and this side could not be
                   ;; classified at all.
                   (when *xslt30-failure-log*
                     (push (list :set name
                                 :case (attr tc "name")
                                 :desc (and desc (princ-to-string desc)))
                           (car *xslt30-failure-log*))))
            (:skip (incf skip)))))
      ;; The instrument checks itself. Under :verbose the listing must
      ;; carry one line per counted case; anything else means a return
      ;; path slipped past the wrapper, and a printed complaint is the
      ;; only thing that stops the next reader trusting a short list.
      (when (and verbose (/= *result-lines-printed* run))
        (format t "~&  *** REPORTING GAP in test-set ~A: ~D result ~
                     line~:P printed for ~D case~:P run ***~%"
                name *result-lines-printed* run))
      (when (and verbose (plusp (cdr *greedy-tally*)))
        (format t "~&  greedy: ~D of ~D wrong-code failure~:P in ~A ~
                     have the expected code in the collected static-error set~%"
                (car *greedy-tally*) (cdr *greedy-tally*) name))
      (values run pass fail skip))))

(defun run-xslt30-selected (names &key verbose)
  "Run a chosen list of test-set names. Prints a table; returns totals."
  (let ((total-run 0) (total-pass 0) (total-fail 0) (total-skip 0))
    (format t "~%=========================================~%")
    (format t "  XSLT30TS — selected test-sets~%")
    (format t "=========================================~%")
    (dolist (n names)
      (handler-case
          (multiple-value-bind (r p f s)
              (run-xslt30-test-set n :verbose verbose)
            (format t "  ~30A ~4D run ~4D pass ~4D fail ~4D skip~%"
                    n r p f s)
            (incf total-run r) (incf total-pass p)
            (incf total-fail f) (incf total-skip s))
        (error (c)
          (format t "  ~30A ERROR: ~A~%" n c))))
    (format t "~%=========================================~%")
    (format t "  Totals: ~D run, ~D pass, ~D fail, ~D skip~%"
            total-run total-pass total-fail total-skip)
    (values total-run total-pass total-fail total-skip)))

(defparameter *xslt30-survey-heap-bytes* (* 6 1024 1024 1024)
  "Dynamic space the FULL suite needs, measured rather than guessed:
   the 1GB SBCL default exhausts the heap around set 130 of 234, and
   12GB completes. 6GB is the bar below which a full run is not worth
   starting.

   The GATE subset is not held to this — it is six sets and runs in
   the default heap, and a gate that cannot run at default settings
   would be a worse problem than the one this guards.")

(defun ensure-heap (needed what)
  "Refuse a run that cannot finish, and say how to fix it.

   The failure this replaces is `Heap exhausted, game over` after
   forty minutes with no partial results and no indication that a flag
   was the cause. One second and an exact command is strictly better
   than forty minutes and a puzzle — the information was always
   available, it was just never checked."
  (let ((have (host:dynamic-space-size)))
    (when (< have needed)
      (error "~a needs about ~,1FGB of dynamic space and this image has ~,1FGB.~%~
              Start SBCL with:  sbcl --dynamic-space-size ~D~%~
              or run:           tools/xslt30-survey.sh"
             what
             (/ needed 1024.0 1024.0 1024.0)
             (/ have 1024.0 1024.0 1024.0)
             (ceiling needed (* 1024 1024))))))

(defun run-xslt30-survey (&key (verbose nil))
  "Run EVERY test-set in the catalog and print a per-set table.

   Baked in rather than left as a scratch script: the numbers this
   produces are the ones the frontier is tracked by, and a measurement
   that lives in someone's /tmp is a measurement nobody else can
   repeat."
  (ensure-heap *xslt30-survey-heap-bytes* "The full XSLT30 survey")
  (let* ((sets (mapcar #'car (parse-catalog)))
         (count (length sets))
         (started (get-internal-real-time))
         (index 0)
         (total-run 0) (total-pass 0) (total-fail 0) (total-skip 0))
    (format t "~&~%=========================================~%")
    (format t "  XSLT30TS — full survey (~D test-sets)~%" count)
    (format t "=========================================~%")
    (finish-output)
    (dolist (name sets)
      (incf index)
      (handler-case
          (multiple-value-bind (run pass fail skip)
              (run-xslt30-test-set name :verbose verbose)
            (incf total-run run) (incf total-pass pass)
            (incf total-fail fail) (incf total-skip skip)
            (format t "~&[~3D/~3D]~6A ~30A ~5D run ~5D pass ~5D fail ~5D skip~
                       ~:[~;  <<<~]~%"
                    index count (elapsed-label started) name run pass fail skip
                    (plusp fail)))
        (error (c)
          (format t "~&[~3D/~3D]~6A ~30A ERROR ~A~%"
                  index count (elapsed-label started) name (type-of c))))
      ;; FLUSH EVERY SET. SBCL buffers stdout when it is redirected, so
      ;; a forty-minute run showed nothing at all until it ended — and
      ;; showed nothing FOREVER if it died, which is how a heap
      ;; exhaustion at set 130 of 234 looked exactly like a hang. The
      ;; cost is one syscall per set; the benefit is that a run that
      ;; dies still tells you where it got to.
      (finish-output)
      ;; A running total, so a partial run is still a measurement
      ;; rather than a list of rows someone has to add up.
      (when (zerop (mod index 20))
        (format t "~&           ...~D run, ~D pass, ~D fail, ~D skip so far; ~
                   ~A elapsed, ~A remaining (est)~%"
                total-run total-pass total-fail total-skip
                (elapsed-label started)
                (estimated-remaining started index count))
        (finish-output)))
    (format t "~&~%  TOTAL ~D run, ~D pass, ~D fail, ~D skip (~D% skipped) in ~A~%"
            total-run total-pass total-fail total-skip
            (if (zerop total-run) 0 (round (* 100 total-skip) total-run))
            (elapsed-label started))
    (finish-output)
    (values total-run total-pass total-fail total-skip)))

(defun elapsed-label (started)
  "Wall clock since STARTED, as mm:ss."
  (let ((seconds (round (- (get-internal-real-time) started)
                        internal-time-units-per-second)))
    (format nil "~D:~2,'0D" (floor seconds 60) (mod seconds 60))))

(defun estimated-remaining (started done total)
  "A linear estimate. Honest about being one: test-sets differ in size
   by two orders of magnitude, so this is a scale indicator — minutes
   or hours — not a promise."
  (if (zerop done)
      "?"
      (let* ((elapsed (/ (- (get-internal-real-time) started)
                         internal-time-units-per-second))
             (remaining (round (* elapsed (/ (- total done) done)))))
        (format nil "~D:~2,'0D" (floor remaining 60) (mod remaining 60)))))

(defparameter *xslt30-gate-sets*
  '("castable" "data-manipulation" "for" "path"
    ;; `regex-classes' left this list for *XSLT30-CEILING-SETS* (internal record of 2026-11-13,
    ;; decision of 2026-11-09): green here only because all 120 cases SKIPPED as
    ;; "occasional tier only"; run at 6.0.0 it fails its three booked cases
    ;; `forwards' left this list for *XSLT30-CEILING-SETS* (X43a, 2026-10-17):
    ;; forwards-001/-008 are booked there (*XSLT30-CEILING-CASES*)
    ;; Ratcheted in 2026-08-12 with the FORX0002 arc: 195 failures ->
    ;; 0 across regex-syntax's 990 cases, 11 -> 0 across regex's 65.
    ;; Both run in about a second now — the quadratic scan that made
    ;; regex-syntax a 121 s set was the reason it looked too expensive
    ;; to gate.
    "regex" "regex-syntax"
    ;; Ratcheted 2026-08-13 from the post-perf-fix survey: small, but
    ;; the ratchet exists so coverage only ever grows.
    "disable-output-escaping" "apply-imports"
    ;; merge LEFT this list 2026-09-27 for package-version's reason
    ;; below: it was green because xsl:merge was not implemented and
    ;; every case SKIPPED. Implemented, it passes 92 of 106; the 14 are
    ;; booked in *XSLT30-CEILING-SETS*.
    ;; package-version LEFT this list 2026-08-14, and the reason is
    ;; the honest one: it was green because every case ERRORED (no
    ;; xsl:package support, so nothing ran and nothing could fail).
    ;; The package slice made 37 of them run — 26 pass, 11 fail — so
    ;; the set is now genuinely red rather than vacuously green.
    ;; It comes back when those 11 are fixed (slice 2: accept /
    ;; expose / override, and the version-range corners). Removing a
    ;; VACUOUSLY green set is not relaxing the bar; leaving it in
    ;; would have been pretending the bar had been met.
    ;; Promoted 2026-08-27 from the full 234-set survey (tools/xslt30-
    ;; survey.sh): 21 sets confirmed MEANINGFULLY clean -- zero fail
    ;; AND pass > 0, so distinct from the package-version trap this
    ;; list's own history just warned about above. Each re-run
    ;; individually before promotion: 378 run, 276 pass, 0 fail, 102
    ;; skip across all 21. A further 13 sets from the same survey were
    ;; clean only because every case skipped (unicode-90,
    ;; regex-syntax-xslt20, on-empty, and ten more) -- deliberately
    ;; NOT added; they are the vacuous shape this comment block exists
    ;; to guard against.
    "core-function" "sx-InstanceofExpr" "node" "si-message" "assert"
    "sf-empty" "sf-exists" "template" "sx-ArithmeticExpr"
    "su-unclassified" "si-LRE" "on-empty" "su-inspection" "su-ascent" "innermost"
    "si-apply-imports" "sf-string-join" "sf-codepoints-to-string"
    "sf-fold-right" "sf-has-children" "sf-innermost" "si-next-match"
    ;; 2026-09-02: `sort` arrived from the ceiling list (14 -> 0) and
    ;; `collations` from NOWHERE — 43/43 after the collation census and
    ;; the assert-xml symmetry fix, and it had never been in either
    ;; list, so four arcs of `collations` numbers were measured by
    ;; hand outside the gate. A set in no list is a set the gate never
    ;; reads.
    "sort" "collations"
    ;; 2026-09-03: sf-snapshot 13 -> 22 by the assert-xml symmetry fix
    ;; (030d2fa), 22 -> 24/24 when fn:snapshot stopped being the
    ;; identity (narrative sf-snapshot-2026-09). Never in either list.
    "sf-snapshot"
    )
  "Test-sets that currently pass with NO failures.

   The bar is zero FAILURES, not zero skips — the same contract the
   QT3 gate keeps (8617 pass, 0 fail, 3583 skip). A skip is a harness
   limit and is tracked; a failure is the engine disagreeing with the
   spec and is not tolerated.

   Six sets is a thin ratchet, and honestly so: as of 2026-08-11 the
   suite stands at 4089 pass / 2308 fail across the 132 sets surveyed,
   so almost every set has something wrong in it. This list is what
   can be held GREEN today, and it grows by fixing failures rather
   than by relaxing the bar — adding a red set would ratchet nothing,
   which is the lesson the QT3 arc already paid for.")

(defvar *xslt30-consing* '()
  "Set name → bytes consed by its most recent run in this image, most
   recent first, pushed by RUN-XSLT30-GATE and RUN-XSLT30-CEILINGS.
   Read by test/consing-ceilings.lisp, so the consing suite adds no
   corpus pass of its own.")

(defvar *xslt30-ir-shape-consing* '()
  "Set name → bytes its IR shape recording consed (*XSLT30-IR-SHAPE-BYTES*)
   in its most recent run in this image, most recent first, pushed by
   RUN-XSLT30-GATE and RUN-XSLT30-CEILINGS beside *XSLT30-CONSING*, whose
   figure leaves them out (internal record of 2026-11-10): kept so the exclusion can be read
   back.")

(defvar *xslt30-skips* '()
  "Set name → cases SKIPPED by its most recent run in this image, most
   recent first, pushed by RUN-XSLT30-GATE and RUN-XSLT30-CEILINGS beside
   *XSLT30-CONSING*. Read by test/skip-ceilings.lisp: eight validation
   passes became skips under a fail-0 gate on 2026-10-09 (assertions
   naming a schema only the stylesheet imported, after the static phase),
   and only a per-set skip count could have said so.")

(defun xslt30-warm-one-time-state ()
  "Do the image's one-time initialisation on the XInclude path BEFORE any
   set is measured, so each set's consing (*XSLT30-CONSING*) is its own.
   Measured 2026-10-08: parsing base-uri's xinclude=\"true\" source
   (PARSE-XINCLUDED-FILE) three times in a fresh image consed 19.1, 4.2,
   then 0.3 MB. The surplus is SBCL's lazy CLOS machinery for fxml's DOM
   builder and SAX handlers — discriminating functions computed on a
   generic function's first call (SB-PCL::INITIAL-DFUN, PCL-COMPILE), then
   optimized constructors on a class's later instantiations
   (INSTALL-OPTIMIZED-CONSTRUCTOR) — charged to whichever set first reads
   an XIncluded source: xslt30 base-uri, 29.5 MB in a gate where nothing
   had warmed it against 16 MB where the citation block had (data/gate-
   shards.sexp's :together). Three throwaway parses of a two-file XInclude
   document settle both."
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "xslt30-warm-~d/" (random 1000000))
                                (uiop:temporary-directory))))
         (main (merge-pathnames "main.xml" dir))
         (part (merge-pathnames "part.xml" dir)))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (with-open-file (o part :direction :output :if-exists :supersede)
             (write-string "<part a='1'><b/></part>" o))
           (with-open-file (o main :direction :output :if-exists :supersede)
             (write-string "<doc xmlns:xi='http://www.w3.org/2001/XInclude'><xi:include href='part.xml'/></doc>" o))
           (dotimes (i 3) (ignore-errors (parse-xincluded-file main))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun run-xslt30-gate (&key (verbose nil))
  "Run the gate sets. Returns (values pass fail skip).

   Each set's consing (*XSLT30-CONSING*, judged by test/consing-ceilings.lisp)
   is the set's own allocation. A full GC before the run — RUN-ALL's
   NOTE-SUITE-RETAINED ends every suite with one — leaves SBCL's finalizer
   thread the deallocation of the dead immobile-space code it found
   (x86-64), which it conses inside the first set's reading: in the gate
   order on the x86-64 Linux machine the first set measured after that GC (`accept', in
   RUN-XSLT30-CEILINGS) read 23.4 MB, 5.7 MB of it 11,901 such
   deallocations, ceiling 27.0 MB (internal record of 2026-12-06). RUN-ALL drains that work
   itself after each of its full GCs (SETTLE-AFTER-COLLECTION,
   tools/verify-everything.lisp; internal record of 2026-12-06, decision of 2026-12-06), so this runner
   no longer settles the heap of its own: `accept' 17.7 MB with none in
   it."
  (xslt30-warm-one-time-state)
  (let ((total-pass 0) (total-fail 0) (total-skip 0) (times nil)
        ;; compile / transform / harness split (REPORT-XSLT30-TIMING)
        (*xslt30-timing* (make-xslt30-timing))
        (run-start (get-internal-real-time)))
    (dolist (name *xslt30-gate-sets*)
      (let ((start (get-internal-real-time)))
        (handler-case
            (multiple-value-bind (run pass fail skip)
                ;; Bytes consed per set, recorded for the consing
                ;; ceilings (test/consing-ceilings.lisp). Exact, not by
                ;; closed region (BYTES-CONSED-EXACTLY). Less the harness's
                ;; IR shape recording, read exactly around it
                ;; (*XSLT30-IR-SHAPE-BYTES*, internal record of 2026-11-10).
                (let ((recorded *xslt30-ir-shape-bytes*)
                      (before (bytes-consed-exactly)))
                  (multiple-value-prog1 (run-xslt30-test-set name :verbose verbose)
                    (let ((consed (- (bytes-consed-exactly) before))
                          (recording (- *xslt30-ir-shape-bytes* recorded)))
                      (push (cons name recording) *xslt30-ir-shape-consing*)
                      (push (cons name (- consed recording)) *xslt30-consing*))))
              (declare (ignore run))
              ;; cases skipped per set, for test/skip-ceilings.lisp
              (push (cons name skip) *xslt30-skips*)
              (incf total-pass pass) (incf total-fail fail) (incf total-skip skip))
          (error (c)
            ;; A set that will not load is a failure of the gate, not a
            ;; skip: the list names sets that were green, so one that
            ;; cannot run has changed underneath it.
            (format t "~&  xslt30 gate: ~a errored — ~a~%" name (type-of c))
            (incf total-fail 1)))
        (push (cons name (/ (float (- (get-internal-real-time) start))
                            internal-time-units-per-second))
              times)))
    ;; Where this suite's time goes. 197 sets report one aggregate
    ;; number, so without this a slow set is invisible and the only
    ;; way to pick an optimisation target is to guess — which is
    ;; exactly how a regex experiment got aimed at 2% of its target.
    ;; Only the sets worth acting on are printed.
    (let ((notable (remove-if (lambda (e) (< (cdr e) 1.0))
                              (sort times #'> :key #'cdr))))
      (when notable
        (format t "~&  xslt30 gate — sets over 1 s:~%")
        (dolist (e notable)
          (format t "    ~30A ~6,1F s~%" (car e) (cdr e)))))
    (report-xslt30-timing "xslt30 gate" (- (get-internal-real-time) run-start))
    (values total-pass total-fail total-skip)))

(defparameter *xslt30-ceiling-sets*
    ;; TIGHTENED 2026-09-08 on the ratchet's own instruction, which
    ;; gates 6 and 7 both printed: as 14 -> 12, nodetest 4 -> 0,
    ;; error 139 -> 132. Each verified STABLE first — identical
    ;; run/pass/fail/skip across three green gates — because a ceiling
    ;; pinned to a number seen once turns ordinary variance into a red
    ;; gate, and this file has had to loosen ceilings five times.
    ;; `nodetest' is the notable one: the set is fully green and its
    ;; ceiling was still booking four failures.
  ;; Tightened 2026-08-23 (phase C) after 122a09e landed the
  ;; attribute-set merge and the XTSE0660/0770 ledger: accept 23->20,
  ;; expose 8->7, function 28->27. The suite says "tighten" when a set
  ;; improves; this is that, taken.
  ;; override 49 -> 21 (2026-09-05, packages-override arc): function
  ;; overrides filed by arity, xsl:original for all four component
  ;; kinds, XTSE3070's remaining rules, per-package accumulators.
  ;; use-package 13 -> 12, override 21 -> 20 (2026-09-05,
  ;; decimal-formats-packages): fn:format-number reads the RUNNING
  ;; package's xsl:decimal-format table. accept 20 -> 17 the same day:
  ;; the packages-override arc reached three accept cases unlooked-for.
  ;; use-package 12 -> 10 (2026-09-05, keys-packages): xsl:key is local
  ;; to its package — no longer merged by xsl:use-package, and the key
  ;; index cache is per package as well as per name and document.
  ;; use-package 10 -> 9 (2026-09-05, charmaps-aliases-packages): XTSE1590
  ;; is checked statically, over the package's own character maps.
  ;; mode 38 -> 2 (2026-09-05, mode-declarations): nine cases were an
  ;; absolute pattern's `/` not being enforced (`/*` matched every
  ;; element); the rest xsl:mode's own rules — XTSE0545 by precedence,
  ;; XTSE0020 on typed/visibility, the package default-mode as initial
  ;; mode, XTSE3085, the eligibility tiers, XTDE3362, XTTE3100, the
  ;; unnamed mode inside globals — and the driver honouring a source's
  ;; select= as the initial match selection. match 89 -> 84 by the
  ;; same pattern fix, measured, not claimed.
  ;; on-non-empty 1 -> 0 (2026-09-23, the Rust tier's step 31): a PENDING
  ;; xsl:on-non-empty is evaluated later but reads the bindings in force
  ;; where it is WRITTEN (§8.4.4 defers the evaluation, not the scope) —
  ;; on-non-empty-007, which the catalogue and SaxonJ-HE 13.0 both answer
  ;; `21 23'.
  ;; Tightened 2026-09-22 on the suite's own instruction, after the Rust
  ;; tier's step 30 (xhtml recognition, fn:document determinism, the
  ;; context-item pattern) took four engine bugs with it: mode 2->1,
  ;; key 8->6, for-each-group 13->12, variable 6->4, copy 18->17,
  ;; document 23->16, output 27->24, root 1->0, select 2->0,
  ;; sequence 4->3, result-document 19->16. Each is the number the
  ;; green gate MEASURED, not a prediction.
  ;; expose 0 -> 1 (2026-09-26, LOOSENED on purpose): expose-927 wants
  ;; XTSE0020 for an unbound prefix in names="foo:*", but
  ;; strip-space-002 wants XTSE0280 for the same NameTest in
  ;; elements="xfa:*", and SaxonJ-HE 13.0 reports XTSE0280 for both.
  ;; XTSE0280 is the only rule the spec has for an unbound prefix; one
  ;; construct gets one code, and expose-927 is booked as a suite defect.
  ;; use-package 2 -> 0, override 1 -> 0 the same day, on gate 84's own
  ;; instruction: excluded alias TARGETS kept (use-package-108/108b,
  ;; §11.1.4) and an override reaching through a middle package
  ;; (override-t-003a).
  ;; error 78 -> 76 (2026-09-27, gate 85): error-1040a (XTSE1040) and
  ;; error-3055a (XTSE3055), the specific codes the general ones had
  ;; shadowed.
  ;; package 3 -> 1 (2026-09-27, gate 87): package-022err and package-200
  ;; pass by MEMBERSHIP (*XSLT30-MEMBERSHIP-VERDICTS*); package-021err is
  ;; the booked suite defect left.
  ;; TIGHTENED 2026-10-10 (K5, the gap report's lead L9): 43 ceilings sat
  ;; above their measured failures, by 156 in all, so a regression inside
  ;; that slack was invisible. Every changed entry below carries its
  ;; `K5: OLD -> MEASURED' note. Measured in ONE gate-order image
  ;; (RUN-XSLT30-GATE, then RUN-XSLT30-CEILINGS, 3072 MB, 5 min 34 s on the
  ;; Intel host) at play/intel-k on 34c47040, and confirmed by a second.
  ;; Where an older comment names the cases a ceiling booked, the ones now
  ;; passing are named in the K5 note: that booking had gone stale.
  '(("accept" . 0) ("use-package" . 0)
    ;; override 0 -> 1 (internal record of 2026-12-10, decision of 2026-12-10): override-f-020, booked
    ;; :spec-correct (XTSE3055 where XTSE0770 or XTSE3050 is expected)
    ("override" . 1)
    ("expose" . 1) ("mode" . 0) ;; K5: 1 -> 0
    ;; Added at the phase-B review (2026-08-23): that review's five
    ;; regressions were all in `function` (overloads by arity), a set
    ;; the gate did not read; `key` and `accumulator` are the other
    ;; two kinds whose identity the symbol conversion re-keyed.
    ;; function 27 -> 26 by item 20 (2026-08-24), with as= 73 -> 60:
    ;; deleting the four permissive as= arms won 14 cases outright.
    ;; Tightened 2026-08-30 (typed sequence constructors; narrative
    ;; xslt-typed-variable-sequence-2026-08): function 26 -> 23,
    ;; as 61 -> 60, sort 15 -> 14. XSLT 3.0 §9.3's table gives ONE
    ;; rule for what a sequence constructor under as= denotes and
    ;; the engine had it written twice with two instruction tables;
    ;; converging them on COLLECT-CONSTRUCTOR-ITEMS won these
    ;; outright. Numbers are the MEASUREMENT — identical in gate
    ;; rounds 3 and 4 and in a standalone set run — not the
    ;; prediction.
    ;; function 23 -> 22 (2026-08-30, as= error-code census): a case
    ;; asserting the xsl:function RESULT code went green when the
    ;; result door started reporting XTTE0780 instead of the
    ;; xsl:variable code. Measured in the treatment gate.
    ;; function 22 -> 21 on 2026-08-31: the function-conversion census
    ;; wired §3.1.5.2 into the built-in call doors, and one more case of
    ;; the XSLT 3.0 `function` set refuses correctly as a result.
    ;; Tightened on the ratchet's own instruction rather than left loose.
    ;; function 14 -> 12 (2026-09-27, gate 89): function-1901 and
    ;; function-2105, a declaration in a sequence constructor now XTSE0010
    ;; rather than a not-implemented skip (REFUSE-UNHANDLED-XSL-ELEMENT).
    ;; key 6 -> 5, iterate 1 -> 0 (2026-09-27, gate 91): key-092 and
    ;; iterate-024 judged by membership (*XSLT30-MEMBERSHIP-VERDICTS*).
    ;; function 12 -> 11 (2026-09-27, gate 95, xsl:merge's lexer fix).
    ;; function 11 -> 3 (2026-10-05): 1025/1026/1031, new-each-time="no"
    ;; and cache="yes" memoize (§10.3.2). Left: 0302b, 1009, 5016.
    ;; K5: function 2 -> 0 — 0302b, 1009 and 5016, the three named above,
    ;; all pass.
    ("function" . 0) ("key" . 0) ;; 5 -> 0 (2026-10-05): composite keys, xml:id normalized
    ;; Loosened 59->... no: TIGHTENED 58->59 is a REGRESSION taken
    ;; deliberately, item 15 of docs/typing-rung-scope.md section 13
    ;; (2026-08-23). `as=` on xsl:accumulator used to bind whatever
    ;; the rule computed UNCHANGED; item 15 makes it a real coercion,
    ;; and accumulator-089's `as="xs:date"` accumulator started
    ;; holding a genuine xs:date for the first time — which exposed a
    ;; DIFFERENT, pre-existing, unrelated bug: `@date < xs:date(...)`
    ;; raises XPTY0004 when the comparison's context node was reached
    ;; via template-rule matching (apply-templates), reproduced with
    ;; NO accumulator involved at all and confirmed present already
    ;; at f3d2a2d. Scoped as its own item (18), not fixed here.
    ;; 59 -> 58 by item 19 (2026-08-24): accumulator-089's
    ;; `@date < $value` against a genuinely-typed xs:date accumulator
    ;; is the comparison item 19 was filed from, and the
    ;; general-comparison cast makes it work.
    ;; 13 -> 3 (2026-09-07, accumulator-set arc); 3 -> 2 (2026-09-10,
    ;; accumulator-038-static-check arc: the compiler refuses an as=
    ;; no value can convert to, XSLT 3.0 §2.9). 053/068 need
    ;; fn:serialize's json/adaptive methods (chipped).
    ("accumulator" . 0)
    ;; Added at the G/F/E review's next cut (2026-08-23). These two
    ;; sets are where this arc's `as=` and schema-type work LANDS, and
    ;; neither was in the green list or here — so G's regression
    ;; (every imported-schema type in `as=` refused, W3C
    ;; import-schema-193) survived three green gates. Measured on the
    ;; committed tree at 695cb3d, which is what a ceiling is a
    ;; property of. TIGHTENED 94->74, 98->97 by item 15 (2026-08-23):
    ;; the user-type `as=` cells (Saxon-EE-arbitrated, review of cuts
    ;; 1-3) now correctly raise XTTE0570 instead of silently binding,
    ;; fixing every W3C case that asserted the same thing (25 in `as`
    ;; alone). A small cost came with it (~13 cases across both sets,
    ;; item 18 of section 13): SCHEMA-TYPE-INSTANCE-OF-P cannot
    ;; recognise a value genuinely constructed via the type's OWN
    ;; constructor function (`my:t(...)`) as already an instance of
    ;; `as="my:t"` -- the same "atomic values carry only a KEYWORD, no
    ;; room for a user type name" limitation that function already
    ;; documents for `instance of`, now visible at the as= site too
    ;; because as= was never actually checking before.
    ;; TIGHTENED 74->73, 97->94 by item 18 (2026-08-24): a value built
    ;; by a user type's own constructor now carries that type, so
    ;; `as="my:t" select="my:t(...)"` binds instead of raising
    ;; XTTE0570. Four cases, not the thirteen the item estimated --
    ;; the other nine cleared item 18's barrier and stopped at the
    ;; next one (xsl:type on literal result elements, xsl:attribute/
    ;; @type, complex-type validity), which were never item 18's.
    ;; 60 -> 61 (2026-08-24, review of declared-domain-tables item 2):
    ;; as-3102e regresses -- a PRE-EXISTING bug in the enumeration
    ;; facet (compares parsed numbers against raw string entries via
    ;; bare EQUAL, item 34) was invisible until this same commit gave
    ;; decimal/float/double their first working lexical parser.
    ;; import-schema's ceiling LOWERS by one in the same commit
    ;; (import-schema-147) -- net zero across the two sets, both
    ;; explained by the identical root cause, not a coincidence.
    ;; import-schema 93 -> 91 (2026-08-30): the ratchet said TIGHTEN on
    ;; the gate run at c71c787. Not claimed as anyone's fix — the set
    ;; improved by 2 across the four commits landed that day
    ;; (0c51f6a/3985898/edd719d/c71c787) and the ratchet's rule is that
    ;; the number comes down when the set improves, whoever improved it.
    ;; as 60 -> 55 (2026-08-30, unenforced as= doors): wiring
    ;; xsl:with-param/@as and making xsl:context-item's type check
    ;; eager won 5 cases in this set outright. Measured in the
    ;; treatment gate, not predicted.
    ;; as 55 -> 53 (2026-09-01, xsl:evaluate slice 5): xsl:copy-of under
    ;; an as= now contributes ITEMS rather than one merged text node
    ;; (§11.9.2's one-to-one). Two cases in this set won outright,
    ;; measured in the treatment gate and not predicted — and worth
    ;; recording BECAUSE the sibling fix in slice 4 moved zero: the
    ;; xsl:evaluate half of the same defect is invisible to the W3C
    ;; suite, whose insn/evaluate assertions all project through a
    ;; string value or a serialized tree. The suite is not blind to
    ;; this MECHANISM, it is blind wherever the assertion cannot see
    ;; arity — which is a sharper statement than "the suite misses it"
    ;; and is why this line exists.
    ;; import-schema 91 -> 81 and as 51 -> 40 (2026-09-03, xtse1520-types):
    ;; a restriction whose base is an inline <xs:simpleType> is now
    ;; recorded with that base (034), and a list whose item type is a
    ;; union is admitted and validated per token (037/038 here,
    ;; as-3002's myUnionListType there) -- four cases, measured in the
    ;; treatment gate at 5c30021 and named per case against the base
    ;; run. The rest of each drop is the ratchet's own rule: the
    ;; numbers come down to the measurement whoever moved them. The
    ;; harness's stylesheet-import role landed in the same arc and
    ;; moved neither set's count (measured by withholding it).
    ;; import-schema 81 -> 73 (2026-09-04, xtte1550): xsl:document /
    ;; xsl:result-document / xsl:copy-of of a document node apply
    ;; §25.4.2 — the child-list shape (XTTE1550) and the single element
    ;; child's validation; xsl:document had consulted neither attribute.
    ;; Eight cases: 128-131, 159, 160 (the XTTE1550 six) and 158, 163,
    ;; whose type= failures now raise XTTE1540. Measured in
    ;; the treatment run and named per case against the landed base.
    ;; import-schema 73 -> 52 (2026-09-04, typed-answers): a node's type
    ;; annotation reaching every typed question — validated attributes
    ;; keep theirs through the copy into the principal, xsl:attribute
    ;; type=/validation= stamps, copy-of strips by default (§25.1),
    ;; user/anonymous annotations derive through their base chain,
    ;; document-node(T) / schema-* patterns read the annotation, the
    ;; string family and user simple types have typed values, xsl:copy
    ;; preserve is xs:anyType, and a strip CONSTRUCTION (the default
    ;; literal result element, xsl:element, xsl:document) strips the
    ;; annotations of its contained nodes — a binding made inside it
    ;; excepted. 21 net, named against the base run. 008 FAILS here as
    ;; it fails in Saxon EE (David's oXygen probe, 2026-09-04): the
    ;; catalogue expects data() on an xsl:attribute type="xs:ID" inside
    ;; a default LRE to answer xs:ID, and the LRE's default strip removes
    ;; it; 019, the same tree through attribute(*, xs:ID) patterns,
    ;; expects the strip and passes. 001/005/006/077 are the NEXT door:
    ;; strip leaves `the is-id and is-idrefs properties unchanged'
    ;; (§25.1), so fn:id must find a stripped ID attribute — this engine
    ;; derives id-kind from the annotation strip has just removed.
    ;; as 40 -> 38 (2026-09-04, typed-answers): as-3602/3603 won outright
    ;; by the same doors — measured in the treatment gate, named against
    ;; the previous run of the set.
    ;; import-schema 52 -> 48 (2026-09-04, is-id): the is-id / is-idrefs
    ;; property survives validation=strip (§25.1) as a sentinel beside
    ;; the annotation column, so fn:id finds a stripped ID attribute —
    ;; import-schema-001 import-schema-005 import-schema-006 import-schema-077, measured in the treatment run and named against the base.
    ;; source-validation (2026-09-04): a source the catalogue declares
    ;; validation="strict|lax" is validated against every schema its
    ;; environment lists before the transform; two validator gaps it
    ;; exposed are fixed alongside (the digit facets and the xs:decimal
    ;; carrier; enumerations of durations and dates). Measured in the
    ;; treatment run and named against the base per case:
    ;;   as 38 -> 21, import-schema 48 -> 45.
    ;; And SIX sets that declare validated sources join the table at
    ;; their measured counts — they sat outside every gate suite, so
    ;; a move in them was invisible to the ledger (David, 2026-09-04:
    ;; "I see passes go up but I don't know where that comes from").
    ;; as: 21 failures once; booked as 184 PASSES by qname-typed-value
    ;; (2026-09-04), a loosening; 17 failures measured 2026-09-05.
    ;; as 17 -> 16, import-schema 42 -> 39, validation 15 -> 14, match
    ;; 33 -> 4 (2026-09-06, typed-patterns): value-of atomizes; an
    ;; unprefixed kind-test name is in the namespace its KIND decides;
    ;; schema-element/-attribute check derives-from against the DECLARED
    ;; type; element-with-id's parent rule; typed="no"/"strict"/"lax";
    ;; deep-copy carries annotations through the blit; xsl:document in
    ;; an as= variable is validated; a detached attribute is parentless.
    ;; Each number is the measured count on the treated tree against a
    ;; clone at 7830646 (23 gains, no case lost bar validation-0701,
    ;; the validator's restriction-attribute gap the derives-from check
    ;; exposed — its own lead).
    ;; import-schema 39 -> 34 (2026-09-06, default-validation): the
    ;; compiler had never read `[xsl:]default-validation' (§25.4), so an
    ;; absent validation= was strip whatever the scope said; and under
    ;; as= the LRE is built through a sequence sink the annotation port
    ;; could not see. Five cases named against a cold baseline of this
    ;; set at f651bc0 (39): 002, 003, 008, 197, 199 fail -> pass, none
    ;; lost. This CORRECTS the 2026-09-04 line above: 008 was read as
    ;; "fails in Saxon EE too, the LRE's default strip removes it" — but
    ;; 008's stylesheet says default-validation="preserve", the one
    ;; attribute that turns that strip off, and the reading missed it.
    ;; import-schema 34 -> 2, as 16 -> 14, validation 13 -> 10
    ;; (2026-09-06, import-schema-residue): schema-document loading
    ;; (§3.14: the location is a hint, XTSE0215/XTSE0220/XTSE0010, an
    ;; inline schema's includes resolve against the declaration's base),
    ;; list-typed values are sequences (XDM §5.14), as= kind tests go
    ;; through check-item-type, templates record and apply their as=
    ;; (§10.1, XTTE0505), the primary xsl:result-document is validated
    ;; (§25.4.2), fixed attribute values, simple-type elements refuse
    ;; attributes, document-level xs:ID uniqueness, XTTE1535, a
    ;; validated node's typed value in arithmetic, module namespace
    ;; declarations in the static context, xsl:element preserve is
    ;; xs:anyType. Left: 137 (nested-strict error code), 164
    ;; (namespaced default attribute fixup).
    ;; as 8 -> 1 (2026-09-28): year_component_values honoured.
    ("as" . 0) ("import-schema" . 0)
    ;; match 84 -> 33 (2026-09-05, pattern-algebra): §5.5.3's definition
    ;; as a forward matcher for the shapes the reverse walk cannot
    ;; answer, current() in patterns, axis kinds, XTDE0540, the XTSE0340
    ;; refusals, §5.5.4's recoverable errors, `$v` patterns, and an as=
    ;; variable's nodes made parentless. The 33 left are ~28 typed
    ;; patterns (the schema cluster) and five leads named in the
    ;; narrative.
    ;; match 4 -> 3 (2026-09-06, union-restriction): a simpleType
    ;; restricting a UNION now builds (XSD 1.1 Part 2 §4.1.2 {member
    ;; type definitions} clause 2), so match-211's
    ;; attribute(my:string-int-derived, my:string-int-type) matches;
    ;; 038, 040, 048 remain. Cold from the worktree, pinned.
    ;; match 3 -> 0 (2026-09-06, match-residue): the lexer reads a
    ;; binary-operator keyword as an operator only after an operand
    ;; (XPath 3.1 §A.2, `/ union /*`; 038); a call to an unavailable
    ;; extension function is XPST0017 at compile time outside 1.0
    ;; behaviour (XSLT 3.0 §24.1.2; 040); an abbreviated document-node()
    ;; pattern step is the self axis, so child::document-node() matches
    ;; nothing (§5.5.3; 048). The set is clean.
    ("match" . 0)
    ;; streamable 2 -> 1 (2026-10-05): 147, a validated source-document read
    ;; under input-type-annotations="strip". 019 remains.
    ;; K5: 1 -> 0 — 019 passes.
    ("streamable" . 0)
    ;; validation 22 -> 39 (2026-09-04, xsd-empty-type): a complexContent
    ;; extension with no particle of its own inherits its base's content
    ;; type (XSD 1.1 Part 1 §3.4.2.3.3); 0202, 0801, 1001, 1002 pass, 0501
    ;; and 0701 move from a validation refusal to output differences.
    ;; validation: booked as passes 22 -> 39 -> 41 across three arcs
    ;; (2026-09-04) — LOOSENINGS, read as tightenings; the entry is the
    ;; FAIL ceiling. 15 measured 2026-09-05 (notation arc).
    ;; 14 -> 13 (2026-09-06, restriction-attribute-uses): a complexContent
    ;; restriction inherits its base's attribute uses bar the redeclared
    ;; and prohibited ones (XSD 1.0 Part 1 §3.4.2 clause 3) — 0701
    ;; passes; 0401 clears the default-attribute-node walker (NODE-XSI-
    ;; NIL-P) and fails further on, on its own cause. Cold per-case diff
    ;; against the same tree at d2598a9: one gain, no loss; import-schema
    ;; 39 -> 39 with no case moved.
    ;; validation 13 -> 10 (2026-09-06, import-schema-residue: 0111,
    ;; 0211, 0401 — see the as/import-schema note above).
    ;; 10 -> 2 (2026-09-06, validation-residue): seven mechanisms — an
    ;; element typed xs:untypedAtomic (0108/0109), a list-typed node into
    ;; an atomic as= (0301), typed xs:ID arguments to id()/idref()
    ;; (1501), XTTE1555 at xsl:document (1602), item-separator in
    ;; sequence normalization (0214/0215), XSD 1.1 xs:alternative (1301),
    ;; strip-space keeping a validated source's annotations (0201 runs).
    ;; 2 -> 1 (2026-09-06, Saxon EE 12.3 arbitration): 0006's XTTE1555 for
    ;; a PARENTLESS attribute failing type=xs:integer is what Saxon does
    ;; too (parented: XTTE1540) — implemented at the xsl:attribute door.
    ;; The one left, 0201, is a byte-for-byte comparison against Saxon's
    ;; indented ISO-8859-1 XHTML (serialization fidelity, not validation).
    ;; validation 0 -> 1 (2026-09-28): 0202's prefixed assertions were a
    ;; harness :SKIP (XPST0081, no catalog prefixes bound); evaluated,
    ;; one finds a text-node mismatch in our XHTML — a real failure.
    ;; K5: 1 -> 0 — that case (0202) passes.
    ("validation" . 0)
    ;; fn:current-output-uri (XSLT 3.0 §25.3.1), 16 → 0 on 2026-09-07
    ("current-output-uri" . 0)
    ;; xsl:evaluate (XSLT 3.0 §10.4), 24 → 1 on 2026-09-07; the one is
    ;; evaluate-048, fn:document over the network through function-lookup;
    ;; 1 -> 0 (internal record of 2026-11-27): skipped by name under the network mock, its
    ;; body unshipped (decision of 2026-11-27); 0 -> 1 (internal record of 2026-12-10, decision of 2026-12-10):
    ;; evaluate-042, booked :spec-correct (XTDE3160 where XPST0008 is
    ;; expected)
    ("evaluate" . 1)
    ("nodetest" . 0)
    ;; strip-type-annotations: 5 failures once; booked as 21 PASSES by
    ;; qname-typed-value (2026-09-04), a loosening; 2 failures measured
    ;; 2026-09-05 (notation arc).
    ("strip-type-annotations" . 0)
    ("notation" . 0)
    ;; Joined 2026-09-04 (uncoded-doors) — and booked as PASS counts
    ;; until 2026-09-05, when the notation arc read RUN-XSLT30-CEILINGS:
    ;; an entry is the largest FAIL count the gate accepts, so those
    ;; entries never tripped. Now the measured failures: iterate 17,
    ;; forwards 0, error 172 (579 cases; the broadest ledger of the
    ;; door family, and a door that regresses shows here first).
    ;; iterate 17 -> 4 (2026-09-05, iterate-static-errors: §8.8's
    ;; XTSE3120/3125/3130/0580/0670/3520/0010 and the absent focus
    ;; in xsl:on-completion).
    ;; for-each-group ADDED 2026-09-08 at its measured 26. It was not
    ;; guarded, and the XTSE1080 fix in the same commit touched
    ;; COMPILE-FOR-EACH-GROUP — so its only baseline was one taken by
    ;; hand, from a `git stash`, to check the change had not regressed
    ;; it (54 -> 55 pass; it gained a case). A set a compiler change can
    ;; reach and the gate cannot see is exactly what a ceiling is for.
    ;; for-each-group 26 -> 19 (2026-09-10): grouping keys by deep-equal
    ;; through a bucket, distinct values by position (gap128).
    ;; for-each-group 19 -> 13, si-for-each-group 11 -> 8, si-fork 11 -> 6
    ;; (2026-09-19): composite="yes" read, XTTE1100 for group-adjacent.
    ;; for-each-group 12 -> 3 (2026-09-28): current-group / -key absent
    ;; outside the group and inside a function it calls (XTDE1061/1071).
    ;; K5: 3 -> 0.
    ("for-each-group" . 0)
    ;; message / tunnel / variable ADDED 2026-09-08 at their measured
    ;; values, for the reason for-each-group was added the same day:
    ;; each is reachable by a change made in that commit (xsl:message's
    ;; terminate AVT; the two tunnel-placement checks; COMPILE-GLOBAL-DECL)
    ;; and NONE was guarded, so the only baseline was one taken by hand
    ;; from a git stash. message gained 2 (31 -> 33 pass); tunnel and
    ;; variable were unchanged, which is the answer a ceiling should be
    ;; able to give without anyone stashing anything.
    ;; tunnel 10 -> 7 (2026-09-12). Measured on 09-08 AFTER a40025b
    ;; (2026-08-23, names became symbols) had made OVERLAY-BINDINGS
    ;; match tunnel params by LOCAL name, so the 10 booked three
    ;; regressions as baseline: tunnel-0111/0205/0226 passed at
    ;; 328a3f1. A ceiling taken from a regressed tree cannot see the
    ;; regression; the Swift survey's export diff is what found it.
    ;; message 12 -> 3 (2026-10-05): 0501, $err:value is the message
    ;; document. Left: 0404/0408/0409, which expect a message whose CONTENT
    ;; fails (a division by zero, a map, a function) not to stop the
    ;; transform — no §23.1 sentence says so, and §5.7.1 makes the map
    ;; XTDE0450; not bent to.
    ;; K5: message 3 -> 0 — 0404, 0408 and 0409, the three named above, all
    ;; pass; tunnel 2 -> 0.
    ("message" . 0) ("tunnel" . 0) ("variable" . 0) ;; 4 -> 1: 0112 XTDE0050 (2026-10-05)
    ;; sort / apply-templates ADDED 2026-09-08, same reason again: the
    ;; XTSE0010 sort-position fix reaches both and neither was guarded.
    ;; `sort' books ZERO — it is fully green, and a fully-green set at
    ;; ceiling 0 is a real guard, not a formality: it is exactly the
    ;; kind of set a change to sort compilation would break first.
    ("sort" . 0) ("apply-templates" . 0)

    ;; ---- THE COVERAGE SWEEP, 2026-09-08 ----
    ;;
    ;; Until today this list held 27 of the catalogue's 234 sets, and
    ;; the six added over the preceding three commits were each found
    ;; the same way: a change reached a set, and I stashed and measured
    ;; by hand to see whether I had broken it. Enumerated rather than
    ;; guessed, the coverage was 27 guarded / 207 UNGUARDED — 88.5% of
    ;; the suite invisible to the gate, including `attribute`, `axes`,
    ;; `copy`, `call-template`, `avt` and `built-in-templates`.
    ;;
    ;; The list had been built from sets that were FAILING, not sets
    ;; that are REACHABLE, so its coverage was incidental.
    ;;
    ;; BOOKING EVERYTHING IS STILL WRONG, and the survey says why: the
    ;; 207 unguarded sets cost 1,632 s, dominated by a handful of
    ;; streaming sets running non-streaming (sf-not 197 s,
    ;; sx-GeneralComp-* ~140 s each — the ~10x source materialisation
    ;; tools/xslt30-survey.sh's header describes). Adding those would
    ;; bolt the survey onto the gate.
    ;;
    ;; So the rule is what a set has to LOSE, priced: the 155 unguarded
    ;; sets that have passes AND cost <= 2 s hold **6,040 passes for 14
    ;; seconds**. 87% of the unguarded passes, for 16% more ceiling
    ;; time. The expensive streaming tail stays unguarded and is named
    ;; here rather than forgotten.
    ;;
    ;; STABILITY CHECKED BEFORE PINNING, per the five arcs that had to
    ;; loosen ceilings again: every value below was run THREE times
    ;; (the survey plus two targeted passes) and 154 of 155 agreed
    ;; exactly. The one that did not is `attribute` — 10 in the survey,
    ;; 14 in both targeted runs — so the set's failure count DEPENDS ON
    ;; WHAT RAN BEFORE IT. Booked at 14, the higher value, because a
    ;; ceiling is a maximum and 10 would turn an ordering difference
    ;; into a red gate. The order-dependence itself is a real defect in
    ;; test isolation and is chipped, not fixed here.
    ;;
    ;; SOLVED, and the ceiling is exact. `attribute' read 14 failures
    ;; alone and 10 after a survey; it now reads 9 in EVERY ordering.
    ;; Two distinct causes, both measured:
    ;;
    ;;   1. A namespace-only `xsl:import-schema' of the XML namespace
    ;;      found nothing built in, so attribute-1502/3/4 passed only
    ;;      when a NEIGHBOUR had loaded that schema. The shipped
    ;;      src/xsd/xml.xsd is now walked AND FINALISED on demand
    ;;      (280effc) — a walk alone leaves a vocabulary the validator
    ;;      cannot consume.
    ;;
    ;;   2. XSLT30TS carries FOUR documents claiming targetNamespace
    ;;      http://www.w3.org/XML/1998/namespace, and
    ;;      tests/attr/validation/xml.xsd is the 2001 edition, where
    ;;      xml:lang is plain xs:language with no union. Loaded as the
    ;;      `validation' set's environment schema it clobbered the 2009
    ;;      declaration in the image-wide vocabulary, and
    ;;      attribute-1501 — which validates xml:lang="" and expects
    ;;      SUCCESS — then failed `value "" violates PATTERN'. The
    ;;      shipped edition is now re-walked so the W3C declarations
    ;;      win back for that one namespace.
    ;;
    ;; So there is no loose ceiling here any more and no advice to
    ;; ignore. If this set ever reads differently in a survey than on
    ;; its own again, it is a NEW leak and not this one.
    ;; analyze-string 11 -> 10, result-document 21 -> 19 (2026-09-19):
    ;; xsl:analyze-string's bodies see position()/last() over the whole
    ;; segment sequence (§17.1) — analyze-string-033, result-document-
    ;; 1501/1502 (gap test-gap-analyze-string-focus).
    ;; analyze-string 10 → 4 (2026-09-24, Rust step 36's arbitration):
    ;; zero-length matches are matching substrings (§17.1), select is
    ;; converted to xs:string?, and regex-group is empty in a pattern and
    ;; in a function (§17.2).
    ;; K5: analyze-string 1 -> 0, arrays 1 -> 0, backwards 1 -> 0.
    ("accessor" . 0) ("analyze-string" . 0) ("apply-imports" . 0)
    ("arrays" . 0) ("assert" . 0) ("attribute" . 0)
    ("attribute-set" . 0) ("available-system-properties" . 0) ("avt" . 0)
    ("axes" . 0) ("backwards" . 0) ("base-uri" . 0) ("boolean" . 0)
    ("bug" . 0) ("built-in-templates" . 0) ("call-template" . 0)
    ("castable" . 0) ("catalog" . 0) ("character-map" . 0) ("choose" . 0)
    ("collations" . 0) ("collection" . 0) ("construct-node" . 0)
    ;; K5: context-item 1 -> 0, copy 1 -> 0, copy-of 1 -> 0.
    ("context-item" . 0) ("copy" . 0) ("copy-of" . 0)
    ("core-function" . 0) ("current" . 0) ("data-manipulation" . 0)
    ;; date 10 -> 2 (2026-09-28): year_component_values honoured.
    ;; K5: declared-modes 6 -> 0, expand-text 1 -> 0, extension-functions
    ;; 2 -> 1 (0105: XTSE0085 raised where XTSE0800 is expected),
    ;; format-number 8 -> 0.
    ("date" . 0) ("declared-modes" . 0) ("deep-equal" . 0)
    ("disable-output-escaping" . 0) ("document" . 0) ("element" . 0)
    ("embedded-stylesheet" . 0) ("expand-text" . 0) ("expression" . 0)
    ("extension-functions" . 1) ("for" . 0) ("format-date" . 0)
    ("format-date-en" . 0) ("format-number" . 0)
    ;; function-available 2 -> 0 (2026-10-05): 1011, Q{}abs is in no namespace.
    ;; K5: function-lookup 3 -> 0.
    ("function-available" . 0) ("function-lookup" . 0)
    ;; global-context-item 5 -> 4 (2026-09-10, gci-order-sensitive arc):
    ;; 008 compared two consistent declarations by SPELLING (XTSE3087);
    ;; the "4 alone / 5 in the gate" read before it was a FAIL-only
    ;; filter dropping the driver's ERR line — there was never an
    ;; order-sensitive case. 003/009/012/013 remain.
    ;; 4 -> 3 (2026-09-10, gci-library-ignored arc): 009, a library's
    ;; use="required" is XTTE0590. 003/012/013 remain.
    ;; 3 -> 2 (2026-09-10, gci-required-absent arc): 012, use="required"
    ;; with no global context item is XTDE3086 (the W3C suite's code; the
    ;; Recommendation names none — decision of 2026-12-05). 003/013 remain.
    ;; K5: 2 -> 0 — 003 and 013 pass.
    ("global-context-item" . 0) ("higher-order-functions" . 0)
    ;; import 7 -> 0 (2026-10-05): 0001/0002 (globals and aliases by
    ;; precedence), 0601/1601/2201 (sibling imports ordered), 2402/2404
    ;; (an included module is statically validated too). The set is clean.
    ("import" . 0) ("include" . 0) ("initial-function" . 0)
    ("initial-mode" . 0) ("initial-template" . 0) ("innermost" . 0)
    ;; K5: maps 5 -> 0, math 3 -> 0.
    ("json-to-xml" . 0) ("lre" . 0) ("maps" . 0) ("math" . 0)
    ;; merge 0 -> 14 (2026-09-27, xsl:merge): 0 was 106 SKIPs. The 14
    ;; booked: Swedish tailoring (070 071 076-084; 077 raises XTDE2220
    ;; before its XTDE3490) and input validation (049-052).
    ("merge" . 1) ;; 14 -> 5 (2026-10-05): lang="sv" tailoring (collation/tailoring.lisp). Left: 049-052 (schema
    ;; validation) and merge-077 — its raw names put "Akers Styckebruk" before "Akersberga" under CLDR/ICU sv (space
    ;; sorts low), so the input is out of order (XTDE2220) before the bad source name (XTDE3490) is reached; Saxon,
    ;; on the JDK collator, reaches XTDE3490. Engine order = ICU's, measured; not bent to the JDK's.
    ;; namespace 9 -> 6 (2026-10-05): 2621/2623, the xmlns URI refused at
    ;; xsl:element / xsl:attribute too. 2614/2615 (and namespace-alias-1903)
    ;; want §11.7's fixup to RENAME an element whose own-name prefix an
    ;; xsl:namespace rebinds when no namespace NODE binds it (an excluded
    ;; prefix, xsl:element), where 2618 — the prefix NOT excluded, so a
    ;; real namespace node — stays XTDE0430. Every sink refuses both today;
    ;; the rename needs the own-binding provenance in each. 0911/0913/0914/
    ;; 2619 remain.
    ;; namespace 6 -> 4, namespace-alias 1 -> 0 (2026-10-05): the element
    ;; rename is in (piece builder, %PB-RENAME-OPEN-ELEMENT).
    ;; namespace 0 -> 9, namespace-alias 0 -> 1 (2026-11-30, internal record of 2026-11-30,
    ;; decision of 2026-11-29): assert-xml compares in-scope namespaces, as QT3's
    ;; does; each case booked by name in *XSLT30-CEILING-CASES*
    ;; namespace 9 -> 5 (2026-12-04, internal record of 2026-12-04, decision of 2026-12-04): a child
    ;; inherits its parent's default over an undeclaration (2616, 3002-3004)
    ;; namespace 5 -> 0, namespace-alias 1 -> 0 (2026-12-07, internal record of 2026-12-07 from
    ;; i420a): internal record of 2026-12-06's gate judge accepts an invented prefix as the
    ;; processor's choice (XSLT 3.0 §5.7.3 Namespace Fixup), so 1102, 2614,
    ;; 3308, 3309, 3315 and namespace-alias-1903 pass
    ("namespace" . 0) ("namespace-alias" . 0)
    ;; number 0 -> 1 (2026-10-28, internal record of 2026-10-28): number-0807, the 3.0 corpus's
    ;; shortest name for xs:integer(1e100) against the exact value F&O 4.0
    ;; and the 4.0 corpus's own number-0807 give (David's reversal of 02aa07ad)
    ("next-match" . 0) ("node" . 0) ("number" . 1) ("on-empty" . 0)
    ;; output 24 -> 36 (2026-09-28): assert-serialization-error now
    ;; evaluated — 0182-0187 and 0194-0196 are real serialization-error
    ;; gaps the SKIP hid — and 0193 / 0282a / 0284 were booked OK by an
    ;; any-of that took an unsupported branch as a PASS.
    ("on-non-empty" . 0) ("outermost" . 0) ("output" . 0)
    ;; K5: package-version 1 -> 0, position 1 -> 0.
    ("package" . 1) ("package-version" . 0) ("param" . 0) ("path" . 0)
    ("position" . 0) ("predicate" . 0) ("regex" . 0) ("regex-syntax" . 0)
    ("resolve-uri" . 0) ("root" . 0) ("select" . 0) ("seqtor" . 0)
    ("sequence" . 0) ("sf-codepoints-to-string" . 0) ("sf-copy-of" . 0)
    ("sf-current" . 0) ("sf-exactly-one" . 0) ("sf-filter" . 0)
    ("sf-fold-right" . 0) ("sf-has-children" . 0) ("sf-innermost" . 0)
    ("sf-reverse" . 1) ("sf-snapshot" . 0) ("sf-string-join" . 0)
    ;; K5: shadow 2 -> 0 — 007 and 008, named on the next line, pass.
    ("sf-xml-to-json" . 0) ("sf-zero-or-one" . 0) ("shadow" . 0) ;; 4 -> 2 (2026-10-05): 007/008, no shadows on an LRE
    ;; si-apply-templates 0 -> 1 (internal record plan-1001, decision of 2026-12-09): si-apply-templates-013
    ;; booked by name in *XSLT30-CEILING-CASES* (the shallow-copy rule's
    ;; element copy is xs:anyType under preserve)
    ("si-LRE" . 0) ("si-apply-imports" . 0) ("si-apply-templates" . 1)
    ;; si-attribute 10 -> 7 (2026-09-12): INTERLEAVE is iterative, and
    ;; si-attribute-021 (an xsl:attribute select= of a long sequence)
    ;; had exhausted the control stack inside the ceiling's headroom.
    ;; K5: si-assert 1 -> 0, si-attribute 2 -> 0, si-copy 2 -> 1 (117,
    ;; named on its line, passes; 023 fails: `/out/* instance of element(*,
    ;; xs:untyped)' false), si-copy-of 1 -> 0, si-element 3 -> 1 (023, the
    ;; same assertion), si-for-each 1 -> 0.
    ("si-assert" . 0)
    ("si-attribute" . 0)
    ("si-call-template" . 0)
    ;; si-copy and si-element 1 -> 0 (internal record of 2026-11-09 S2, 2026-11-09): 023 of
    ;; each passes, an enclosing strip annotating the preserve copy
    ;; xs:untyped (%COPY-PRESERVE-ANNOTATION)
    ("si-choose" . 0) ("si-copy" . 0) ;; 5 -> 2 (2026-10-05): 002/007/010, xsl:copy of an atomic item
    ("si-copy-of" . 0)
    ("si-document" . 0) ("si-element" . 0) ("si-for-each" . 0)
    ;; si-fork 6 -> 3 (2026-10-05): 113-115, the current group / key are
    ;; absent across an invocation in a declared-streamable construct
    ;; (§14.2.2). Left: 814 (a duplicate key in an XPath map{}
    ;; constructor: the catalog wants XTDE3365, which the REC defines
    ;; for xsl:map alone (§21.4); XPath 3.1 says XQDY0137, as the engine
    ;; and Saxon-HE 13 both raise — sx-MapExpr-007 alike), 953
    ;; (XTSE3430 not raised) and 118 — `current-group()/TITLE' sorts a
    ;; global's temporary-tree node against the streamed document's, an
    ;; order XPath 3.1 §2.4.1 leaves implementation-dependent; the engine
    ;; builds globals first, Saxon lazily (sx-union-012/017/022/035 alike).
    ;; K5: si-for-each-group 3 -> 0; si-fork 3 -> 2 — 118, named above,
    ;; passes; 814 and 953 fail as described.
    ;; afl-mp M2 (2026-10-24): si-fork 2 -> 1. 814 passes: XSLT 3.0 §21.4
    ;; Map Constructors is the XPath map{} expression itself, not xsl:map, and
    ;; ends `If two or more entries have the same key then a dynamic error
    ;; occurs [see ERR XTDE3365]', so an XSLT 3.0 host raises XTDE3365
    ;; (eval::MAP-CONSTRUCTOR-DUPLICATE-CODE). Saxon-HE 13 is a 4.0
    ;; processor, and XSLT 4.0 has no such section.
    ("si-for-each-group" . 0) ("si-fork" . 1) ("si-map" . 0)
    ("si-message" . 0) ("si-next-match" . 0) ("si-on-empty" . 0)
    ("si-on-non-empty" . 0) ("si-perform-sort" . 0)
    ;; internal record of 2026-12-06: 0 -> 1, si-result-document-024 booked by name in
    ;; *XSLT30-CEILING-CASES* (lax's notKnown is xs:anyType)
    ("si-result-document" . 1) ("si-value-of" . 0)
    ;; K5: snapshot 4 -> 0, source-document 9 -> 0, strip-space 2 -> 1
    ;; (009: `/ok' false).
    ("si-where-populated" . 0) ("snapshot" . 0) ("source-document" . 0)
    ;; static 2 -> 1 at internal record of 2026-12-10 (decision of 2026-12-10): static-027 passes
    ("static" . 1) ("string" . 0) ("strip-space" . 1)
    ("su-absorbing" . 0) ("su-ascent" . 0) ("su-filter" . 0)
    ("su-inspection" . 0) ("su-shallow-descent" . 0)
    ("su-unclassified" . 0) ("sx-ArithmeticExpr" . 0)
    ("sx-CommaExpr" . 0) ("sx-ForExpr" . 0) ("sx-FunctionCall" . 0)
    ;; sx-MapExpr 1 -> 0 (afl-mp M2, 2026-10-24): 007's XTDE3365, as si-fork-814
    ("sx-MapExpr" . 0) ("sx-QuantifiedExpr" . 0)
    ("sx-SimpleMappingExpr" . 0) ("sx-SquareArrayConstructor" . 0)
    ;; K5: sx-UnionExpr 5 -> 0, system-property 1 -> 0.
    ;; system-property 0 -> 1 (2026-10-21, David): supports-streaming
    ;; answers "no" until the streaming census meets done, and
    ;; system-property-012 asserts "yes" under feature=streaming, which
    ;; this driver still declares (TEST-DEPENDENCIES-OK-P).
    ("sx-UnionExpr" . 0) ("system-property" . 1) ("template" . 0)
    ;; 2026-09-15 (sx-streamability-regression): the three sx- sets
    ;; above read 54 / 72 / 55 because ONE template per shared
    ;; stylesheet, `ITEM[1]//text()' under streamable="yes", was
    ;; refused (XTSE3430) and took every case with it — a regression
    ;; from a228703 that the 2026-09-08 sweep booked as it found it.
    ;; The twelve sets below carried the same template and were
    ;; all-fail, so the sweep, ranking by what a set has to LOSE, left
    ;; them unguarded: 640 failures behind one shape, 181 of them
    ;; visible. Guarded now that they hold something; streamable
    ;; 5 -> 3, arrays 43 -> 28 and si-fork 16 -> 12 moved on the same
    ;; arc (the counted positional predicate; the unary lookup).
    ("sx-ExceptExpr" . 0) ("sx-IntersectExpr" . 0) ("sx-IfExpr" . 0)
    ("sf-remove" . 0) ("sf-head" . 0) ("sf-trace" . 0)
    ("sf-insert-before" . 0) ("sf-tail" . 0) ("sf-subsequence" . 0)
    ("sf-one-or-more" . 0) ("sf-outermost" . 0) ("sf-unordered" . 0)
    ;; 2026-09-16 (guard-unguarded-sets): the Engine Gap Register's
    ;; item 1 — of the 40 sets the gate did not read, result-document
    ;; held 65 passes unwatched, and four near-green sets 122 more.
    ;; Measured cold at bda6bc7, identical to the register's numbers at
    ;; d64b1af: result-document 154 run / 65 / 46 / 43 skip (0.4 s);
    ;; si-iterate 35 / 33 / 2 (2.2 s); sf-min and sf-max 38 / 36 / 2
    ;; (1.1 s each); normalize-unicode 18 / 17 / 1 (60 s — the one
    ;; failure, normalize-unicode-008, IS the per-case timeout, so the
    ;; set costs the gate a minute until that case is repaired).
    ;; sx-GeneralComp-eq (55 / 53 / 2) stays out at 89.5 s cold.
    ;; result-document's 46: 14 "xsl:key requires use" (XTSE0010 where
    ;; the case wants a dynamic code or a result), 9 map-into-node-
    ;; content, 6 XTRE1495/XTDE1490 any-of refusals, 8 serialization
    ;; assertions — three mechanisms, none taken by the guarding arc.
    ;; RE-MEASURED 2026-09-16 (json-serialization): the driver's
    ;; assertion whitelist lacked `serialization-matches', so inside an
    ;; any-of / all-of that assertion was never checked and an all-of
    ;; over regexes PASSED VACUOUSLY. With the whitelist corrected the
    ;; thirteen sets that use it were measured cold again and the
    ;; ceilings below are what those regexes actually find:
    ;; output 32 -> 85, result-document 46 -> 99, character-map 2 -> 9,
    ;; normalize-unicode 1 -> 10, backwards 18 -> 20, whitespace 1 -> 2,
    ;; namespace 8 -> 9, use-package 9 -> 11 (bug 6, attribute 9,
    ;; si-for-each-group 11 unmoved). The mechanisms behind the newly
    ;; visible failures are bucketed in memory
    ;; (backlog_serialization_revealed); none is a regression — every
    ;; one of them was failing before, uncounted.
    ;; result-document 16 -> 17 (2026-09-27): 1139 ran once xsl:merge
    ;; compiled — an UNREAD with-param holds xsl:result-document; we
    ;; never evaluate it, Saxon raises XTDE1480 eagerly (§2.14 permits
    ;; either; the suite accepts only the error).
    ;; result-document 17 -> 18 (2026-09-28): 0250, the same any-of
    ;; false pass as output-0282a.
    ;; K5: si-iterate 2 -> 0, normalize-unicode 1 -> 0 (008, the timeout
    ;; named above, finished in time).
    ("result-document" . 0) ("si-iterate" . 0) ("sf-min" . 0)
    ("sf-max" . 0) ("normalize-unicode" . 0)
    ;; afl-cq C2 (2026-10-21): sx-GeneralComp-eq, left out above at 89.5 s
    ;; cold, now runs 55 / 55 / 0 in 4.4 s (its 026/126 FORG0001 since
    ;; UNTYPED-CAST-FOR-GENERAL, 2026-09-25), so it is guarded at 0.
    ("sx-GeneralComp-eq" . 0)
    ;; internal record of 2026-11-23 (decision of 2026-11-23, internal record of 2026-11-23 R4): the streaming tail the
    ;; 2026-09-08 rule left out, judged until then only by streaming-census,
    ;; which rides with :include-qt3. 304 cases, every one a booked census
    ;; pass; the census keeps running them too.
    ("sf-avg" . 0) ("sx-GeneralComp-ge" . 0) ("sx-GeneralComp-gt" . 0)
    ("sx-GeneralComp-le" . 0) ("sx-GeneralComp-lt" . 0) ("sx-GeneralComp-ne" . 0)
    ("treat-as" . 0) ("try" . 0) ("type" . 0) ("type-available" . 0)
    ;; type-functions 6 -> 2 (2026-10-05): 0101/0401 (a source-reference
    ;; schema validates the source), 0301 (a derived numeric at an
    ;; xs:numeric parameter), 0201 (an unscaled decimal box), 0304
    ;; (resolve-uri accepts LEIRIs and a `:' in an absolute URI's path).
    ;; Left: 0503 (XTSE0770). 1 -> 0 (2026-12-06, internal record of 2026-12-05 C6): 0503's
    ;; function homonymous with an imported type's constructor is XTSE0770.
    ("type-expr" . 0) ("type-functions" . 0) ("unparsed-text" . 0)
    ("use-when" . 0) ;; version 3 -> 0 (2026-09-10): the same grouping repair (gap128). The
    ;; first cut put this comment AFTER the entry on its line and swallowed
    ;; the where-populated entry that shared the line — a whole set
    ;; vanished from two gate runs with fail 0 (2026-09-10).
    ;; K5: where-populated 1 -> 0.
    ("version" . 0) ("where-populated" . 0)
    ;; whitespace 2 -> 1 (2026-09-12): §5.7.2 step 2, adjacent text
    ;; nodes merged, now in SIMPLE-CONTENT-STRING (whitespace-025, which
    ;; the 09-08 measurement had booked as baseline).
    ;; K5: whitespace 1 -> 0, xslt-compat 1 -> 0.
    ("whitespace" . 0) ("xml-to-json" . 0) ("xpath-compat" . 0)
    ("xpath-default-namespace" . 0) ("xsl-document" . 0)
    ("xslt-compat" . 0)
    ;; iterate 4 -> 1 (2026-09-10): xsl:next-iteration values are now
    ;; converted to the xsl:param's as= (the B.1 matrix, gap126).
    ;; forwards 2 -> 0 (internal record of 2026-12-01, decision of 2026-11-29): a version="4.0"
    ;; stylesheet forwards compatible at the 3.0 level
    ("iterate" . 0) ("forwards" . 0) ;; error 172 -> 161 (2026-09-05): +3 from the character-map codes
    ;; (charmaps-aliases-packages), +8 from the iterate codes.
    ;; error 161 -> 151 (2026-09-05, mode-declarations): the mode codes
    ;; above, measured on the set, not claimed by name.
    ;; error 151 -> 150 (2026-09-05, pattern-algebra): error-0540a, the
    ;; XTDE0540 that was never raised.
    ;; error 102 -> 98 (2026-09-19): XTDE1480 (error-1480a/b) and
    ;; the step-25 arc's other fixes, measured on the set.
    ;; error 76 -> 72 (2026-09-27, gate 95): error-3470a/3480a/3500a/
    ;; 3510a, the xsl:merge function and pattern codes.
    ;; error 72 -> 68 (2026-09-28): error-1061a/1071a/1071b (current-group
    ;; absent) and error-3265a (xml-to-json input validation).
    ;; K5: error 67 -> 1. The one left is error-1160a: FODC0002, the
    ;; schema-for-xslt20.xsd http: URI not retrieved, where the case
    ;; expects XTRE1160 or XTDE1160. 1 -> 0 (internal record of 2026-11-27): the network
    ;; mock answers it with the schema the suite ships. 0 -> 1 (internal record of 2026-12-10,
    ;; decision of 2026-12-10): error-0600a, booked :spec-correct (XTTE0590 where
    ;; XSLT 2.0's XTTE0600 is expected). 1 -> 5 (internal record of 2026-12-11, decision
    ;; 2394): error-0720a to -d, booked :spec-correct (XTDE0640 on
    ;; evaluation where XSLT 2.0's static XTSE0720 is expected)
    ("error" . 5)
    ;; ADDED 2026-08-28 (sort-attribute-refusals): the set was not read
    ;; by the gate at all, which is why seven of its cases could sit
    ;; failing — four of them REQUIRED errors — through every green
    ;; run. Measured 26 failures before that arc and 19 after, on the
    ;; committed tree; the ceiling is the 19, so the four coded
    ;; refusals (XTSE0020, XTDE0030 x2, XTDE1035) and the three AVT
    ;; cases now regress the gate if they come back. A set nobody
    ;; reads is not a passing set, it is an unasked question.
    ;; TIGHTENED 19 -> 15 (2026-08-30, sort-data-type-default): xsl:sort
    ;; defaulted an ABSENT @data-type to `text', which is XSLT 1.0's
    ;; rule — so every sort key was stringified and `select="number(@n)"'
    ;; sorted lexically. §13.1.2 says an absent attribute means compare
    ;; by the values' own types. Four cases won, none regressed. The
    ;; sibling defects the 2026-08-21 triage named in the SAME machinery
    ;; are still here and still in the 15: case-order (sort-018) and
    ;; UCA collation strength (sort-079).
    ;; sort: 14 -> 0 on 2026-09-02 (collation census Arcs 2 and 4,
    ;; then the sort-nan arc). Green sets do not belong here — it moved
    ;; to *XSLT30-GATE-SETS*. `as` 53 -> 52 the same day, the suite's
    ;; own "tighten" taken.
    ;; S2 (2026-10-11): the two survey-only sets whose failures were
    ;; judged by nothing (gap report section 2.2), booked BY NAME in
    ;; *XSLT30-CEILING-CASES*: load-xquery-module 4 run, 1 fail;
    ;; docbook 4 run, 2 fail (2.7 s, 612 MB); 1 fail since internal record of 2026-11-29
    ;; (decision of 2026-10-06: exsl:node-set, and docbook-002 passes); 0 since
    ;; internal record of 2026-11-29 (decision of 2026-11-29: exsl:document, and docbook-001 passes).
    ("load-xquery-module" . 1)
    ("docbook" . 0)
    ;; internal record of 2026-11-13 (David's decision of 2026-11-09): run at its declared Unicode 6.0.0
    ;; in the gate, no longer skipped as "occasional tier only" — 120 cases
    ;; over every code point, about 24 s; its three corpus expectations
    ;; booked by name in *XSLT30-CEILING-CASES*
    ("regex-classes" . 3)
    )
  "W3C sets that are NOT green and so cannot join *XSLT30-GATE-SETS*,
   with the number of failures each is allowed: a CEILING, measured
   2026-08-22 on the COMMITTED tree after the rung-3 phase-3 review.
   (The ceiling is a property of what is committed: the first run of
   this suite measured accept 20 / expose 7 on a working tree carrying
   an unstaged attribute-set hunk, and the staged-state clone gate
   went red on the difference — which is the suite doing its job.
   When that hunk lands, RUN-XSLT30-CEILINGS says tighten.)

   Why a second list exists: the green subset only sees a set once it
   has zero failures, so a set with forty failures can lose ten cases
   and the gate reports per-suite IDENTICAL. That is what happened at
   5eb0660 — accept 30→21, use-package 39→21, override 54→48, mode
   120→118, invisible — and these five are exactly the sets that
   exercise the package boundary, where a naming substrate change
   lands. A ceiling makes a regression in a red set a gate failure;
   like the green list it moves in one direction only — when a set
   improves, RUN-XSLT30-CEILINGS says so and the number here comes
   down.")

(defparameter *xslt30-ceiling-cases*
  '(;; forwards-001 and forwards-008 were here until internal record of 2026-12-01: they ask a
    ;; 3.0 processor's forwards compatible reading of a version="4.0"
    ;; stylesheet, which the engine's 3.0 level gives since decision of 2026-11-29
    ;; internal record of 2026-10-28 (David, 2026-10-28): a double cast to xs:integer is its
    ;; exact value (spec:fn-40#casting-to-integer “Casting to xs:integer”); the 3.0 corpus's case predates the
    ;; 4.0 corpus's correction of the same case
    ("number" "number-0807"
     "the exact integer of the double 1e100 (10000000000000000159…) where the case expects 1 and a hundred zeros, its shortest name: xsl:number converts by xs:integer, and spec:fn-40#casting-to-integer “Casting to xs:integer” `TV is SV with the fractional part discarded' is the exact value (David, 2026-10-28, internal record of 2026-10-28, reversing 02aa07ad); the XSLT 4.0 corpus's number-0807 was modified 2026-05-05 to expect exactly this (`See Saxon bug 7070 ... the integer that is exactly equal to the mantissa times 2 to the power of the unbiased exponent')")
    ;; internal record of 2026-11-30 (decision of 2026-11-29) booked namespace-1102, -2614, -3308, -3309,
    ;; -3315 and namespace-alias-1903 here: an invented prefix where the
    ;; expected has Saxon's. Out since internal record of 2026-12-07 (2026-12-07, from i420a):
    ;; internal record of 2026-12-06's judge accepts the invented prefix as the processor's
    ;; choice (XSLT 3.0 §5.7.3 Namespace Fixup), and all six pass
    ;; arbitrated disagreements: the engine's code is the spec's reading
    ("static" "static-013"
     "XTTE0590 where XTDE0050 is expected: the supplied value fails its as= conversion (XTTE0590) before mandatory-ness is judged")
    ;; internal record of 2026-12-10 (decision of 2026-12-10, David: `R013 follow the spec over the
    ;; test'): the case's one condition is a static error of the target
    ("evaluate" "evaluate-042"
     "XTDE3160 where XPST0008 is expected: the target `$p1 + $p2' names $p2, which neither with-params nor xsl:with-param supplies, a static error of the target, and spec:xslt-30#dynamic-xpath “Dynamic XPath Evaluation” [ERR XTDE3160] says `It is a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when analyzing the string according to the rules of the XPath specification)'; the suite's own evaluate-012/-013 moved to XTDE3160 in 2017 (internal record of 2026-12-10)")
    ;; internal record of 2026-12-10 (decision of 2026-12-10, David on R014: `recommendation looks
    ;; reasonable ... go with that'): XSLT 2.0's code, which 3.0 dropped
    ("error" "error-0600a"
     "XTTE0590 where XTTE0600 is expected: the template parameter's default 3.5 does not convert to xs:integer; spec:xslt-30#parameter-type “The Required Type of a Parameter” says `If no value was supplied by the caller, and if the parameter is not mandatory, then the default value is used as the supplied value', and [ERR XTTE0590] `It is a type error if the conversion of the supplied value of a parameter to its required type fails'; XTTE0600 is XSLT 2.0's code, defined in neither 3.0 nor the 4.0 draft (internal record of 2026-12-10)")
    ;; internal record of 2026-12-11 (decision of 2026-12-11, David: `XTSE0720 agree'): XSLT 2.0's
    ;; static code, which 3.0 replaced by the dynamic circularity
    ("error" "error-0720a"
     "XTDE0640 where XTSE0720 is expected: xsl:copy in the template matching doc uses aset1, whose use-attribute-sets names aset1; spec:xslt-30#circularity “Circular Definitions” says `any requirement to evaluate an attribute set in the course of its own evaluation is considered an error' and notes `In previous versions of this specification, self-reference among attribute sets was defined as a static error', and [ERR XTDE0640] `In general, a circularity in a stylesheet is a dynamic error'; XTSE0720 is XSLT 2.0's code, defined in neither 3.0 nor the 4.0 draft (internal record of 2026-12-11)")
    ("error" "error-0720b"
     "XTDE0640 where XTSE0720 is expected: xsl:copy uses aset1, which uses aset2, which uses aset1 — evaluated in the course of its own evaluation, spec:xslt-30#circularity “Circular Definitions”; XTSE0720 is XSLT 2.0's code (internal record of 2026-12-11)")
    ("error" "error-0720c"
     "XTDE0640 where XTSE0720 is expected: xsl:element in the template matching / uses a, whose use-attribute-sets names a — evaluated in the course of its own evaluation, spec:xslt-30#circularity “Circular Definitions”; XTSE0720 is XSLT 2.0's code (internal record of 2026-12-11)")
    ("error" "error-0720d"
     "XTDE0640 where XTSE0720 is expected: xsl:element uses a, and a, b and c use each other in a cycle of three — evaluated in the course of its own evaluation, spec:xslt-30#circularity “Circular Definitions”; XTSE0720 is XSLT 2.0's code (internal record of 2026-12-11)")
    ;; internal record of 2026-12-10 (decision of 2026-12-10, David: `R059 follow the spec as
    ;; recommended'): the rule written for exactly this shape
    ("override" "override-f-020"
     "XTSE3055 where XTSE0770 or XTSE3050 is expected: the package overrides p:f inside xsl:override and also declares its own top-level p:f of the same arity, and spec:xslt-30#package-overriding-components “Overriding Components from a Used Package” [ERR XTSE3055] says `It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence'; XTSE3050 needs two components ACCEPTED (spec:xslt-30#accepting-components), and here nothing is accepted twice; XTSE0770 holds only if an override shares the package's import precedence, which the text does not say (internal record of 2026-12-10, internal record of 2026-12-10)")
    ("extension-functions" "extension-functions-0105"
     "XTSE0085 where XTSE0800 is expected: a prefix bound to a reserved namespace in extension-element-prefixes is XTSE0085")
    ("package" "package-021err"
     "XTSE0020 where XTSE3050 is expected: the used package's own invalid name; XSLT 3.0 §2.14 Error Handling, \"It is implementation-dependent which of the several errors is signaled\"")
    ("expose" "expose-927"
     "XTSE0280 where XTSE0020 is expected: the suite is inconsistent with strip-space-002 on an unbound prefix in a names wildcard")
    ;; the test itself says the spec is unclear or silent (static-027 out
    ;; at internal record of 2026-12-10, decision of 2026-12-10: it passes — a static expression binds
    ;; only among the static declarations before it)
    ;; type-functions-0503 out since internal record of 2026-12-05 C6: a stylesheet function
    ;; homonymous with an imported type's constructor function is XTSE0770
    ;; (spec:xslt-40#function-overriding-within-package “Overriding Functions within a Package”; decision of 2026-12-05)
    ("strip-space" "strip-space-009"
     "/ok absent; the test says the spec is unclear")
    ;; internal record of 2026-12-06 (decision of 2026-12-06): the case's own description reads
    ;; `(non-schema-aware)' and it declares no dependency
    ("si-result-document" "si-result-document-024"
     "/out/* is xs:anyType where xs:untyped is expected: xsl:result-document validation=\"lax\" and no declaration for out or its children, whose validity is then notKnown — XSLT 3.0 §25.4.1 Validating Constructed Elements and Attributes, `Any nodes whose validation outcome is a validity property of notKnown are annotated as xs:anyType in the case of an element' (internal record of 2026-12-06)")
    ;; internal record plan-1001 (decision of 2026-12-09, David: `Follow the text, book 013'): the
    ;; case is titled `Non-Schema-aware' and declares no schema_aware
    ;; dependency; this engine is a schema-aware processor
    ("si-apply-templates" "si-apply-templates-013"
     "($copy//ITEM)[1] is xs:anyType where xs:untyped is expected: the built-in shallow-copy rule is xsl:copy validation=\"preserve\" (spec:xslt-30#built-in-templates-shallow-copy), and spec:xslt-30#validating-using-validation-attribute says `The value preserve indicates that nodes that are copied will retain their type annotations, but nodes whose content is newly constructed will be annotated as xs:anyType in the case of elements'; spec:xslt-30#schema-aware-conformance reads preserve as strip only for a non-schema-aware PROCESSOR (`must treat any [xsl:]validation attribute with a value of preserve or lax … as if the value were strip'), and the case declares no schema_aware=false dependency (internal record plan-1001)")
    ;; internal record of 2026-12-10 (decision of 2026-12-09): booked spec-correct, no longer `arbitrated
    ;; against Saxon-EE streaming'
    ("sf-reverse" "sf-reverse-001"
     "/out is `1 1.1 1.2 1.2.1 1.2.2 1.3' where the reversed order is expected: `reverse(…)/@id' is a path expression, and spec:xpath-31#id-path-operator says `The resulting node sequence is returned in document order' (internal record of 2026-12-10)")
    ("si-fork" "si-fork-953"
     "a missing XTSE3430 (XSLT 3.0 §19.10 Streamability Guarantees), arbitrated against Saxon-EE streaming in the 2026-10-06 notes")
    ;; si-copy-023 and si-element-023 left (internal record of 2026-11-09 S2, 2026-11-09): they
    ;; pass once an enclosing strip suppresses a preserve copy's xs:anyType
    ;; (%COPY-PRESERVE-ANNOTATION; spec:xslt-30#validation “Validation”)
    ;; environment: no network on a gate host — evaluate-048 and
    ;; error-1160a left (internal record of 2026-11-27): the network mock skips the first by
    ;; name (its body unshipped, decision of 2026-11-27) and passes the second
    ;; decided by David (2026-10-21)
    ("system-property" "system-property-012"
     "/out = 'yes' under feature=streaming: supports-streaming answers \"no\" until the streaming census meets done (test/streaming-census.sexp), decided by David, 2026-10-21; the driver still declares the feature")
    ;; decided by David (2026-10-06 notes)
    ("merge" "merge-077" "XTDE2220 where XTDE3490 is expected: decided by David, 2026-10-06")
    ;; exsl:node-set is provided since decision of 2026-10-06 (internal record of 2026-11-29), and
    ;; docbook-002 passes; exsl:document since decision of 2026-11-29 (internal record of 2026-11-29),
    ;; and docbook-001, which reaches DocBook's chunker, passes
    ;; arbitrated disagreement
    ("load-xquery-module" "load-xquery-module-001"
     "FOQM0002 where XQST0059 or FOQM0006 is expected: F&O 3.1 error FOQM0002, \"Raised by fn:load-xquery-module if no module can be found with the supplied module URI\", is this case; FOQM0006 is for no XQuery processor of the requested version, and this engine has one")
    ;; corpus expectations at Unicode 6.0.0 (U3 +CORPUS-BOOKED+, moved here
    ;; with the set by internal record of 2026-11-13, decision of 2026-11-09)
    ("regex-classes" "regex-classes-001"
     "C: the 6.0 reference results leave the noncharacters U+nFFFE/U+nFFFF of planes 1-16 out of C; UnicodeData lists no noncharacter, so the UCD's gc for each is Cn, which is in C")
    ("regex-classes" "regex-classes-004"
     "Cn: the 6.0 reference results leave the plane 1-16 noncharacters out of Cn, and their last Cn row 983038..1114111 takes in the plane-15/16 private use (Co); the UCD's gc for a noncharacter is Cn")
    ("regex-classes" "regex-classes-024"
     "C again (the class's second form): the 6.0 reference results' C, as regex-classes-001"))
  "The CASES behind each failure ceiling of *XSLT30-CEILING-SETS*: one
   (SET CASE REASON) row per booked failure, so a ceiling of N is a list
   of N (S2, 2026-10-11). Until then the ceilings were counts, and a set
   whose one booked failure started passing while a different case
   started failing read the same. RUN-XSLT30-CEILINGS judges each set's
   failing cases against these rows (XSLT30-UNBOOKED-CEILING-FAILURES), and
   XSLT30-CEILING-ROSTER-VIOLATIONS keeps the two tables in step.")

(defun xslt30-ceiling-roster-violations (&optional (sets *xslt30-ceiling-sets*)
                                                   (cases *xslt30-ceiling-cases*))
  "Where the ceiling table and its named cases disagree: a set whose
   ceiling N is not the number of its rows in CASES, or a row whose set
   has no ceiling. NIL when they agree."
  (let ((violations '()))
    (dolist (entry sets)
      (let ((named (count (car entry) cases :key #'first :test #'string=)))
        (unless (= named (cdr entry))
          (push (list :set (car entry) :ceiling (cdr entry) :named named) violations))))
    (dolist (row cases)
      (unless (assoc (first row) sets :test #'string=)
        (push (list :set (first row) :case (second row) :no-ceiling t) violations)))
    (nreverse violations)))

(defun xslt30-unbooked-ceiling-failures (name failed &optional (cases *xslt30-ceiling-cases*))
  "(values UNBOOKED STALE) for set NAME whose failing case names are
   FAILED: the failing cases no row of CASES books, and the booked cases
   that did not fail."
  (let ((booked (loop for (set case) in cases when (string= set name) collect case)))
    (values (set-difference failed booked :test #'string=)
            (set-difference booked failed :test #'string=))))

(defun xslt30-report-unbooked-ceiling-failures (name failed)
  "Print set NAME's failing cases that no row of *XSLT30-CEILING-CASES*
   books (a REGRESSION, though the count may be within the ceiling: one
   booked case passing while another fails reads the same as a count),
   and its booked cases that passed (STALE: a row to remove, with the
   ceiling). Returns 1 when any failure is unbooked or any booked case is
   stale, else 0. A stale case was a printed line only until 2026-11-09
   (internal record of 2026-11-09, review H8): a gain could be lost again under its own row,
   where docs/how-this-is-built.md (its censuses and ceilings that move one
   way) said a booked failure that starts passing turns the gate red. Not a
   section citation: the citation graph walks src/ and
   *EXTRA-CITED-FILES*, not this file, and iri J5 needs every reltable
   doc-section target to be one of its anchors (integration i74)."
  (multiple-value-bind (unbooked stale) (xslt30-unbooked-ceiling-failures name failed)
    (dolist (c stale)
      (format t "~&  xslt30 ceiling: ~a's booked case ~a passes — STALE: remove its row and tighten~%"
              name c))
    (when unbooked
      (format t "~&  xslt30 ceiling: ~a fails ~{~a~^, ~}, booked by no row of *XSLT30-CEILING-CASES* — REGRESSION~%"
              name unbooked))
    (if (or unbooked stale) 1 0)))

(defun run-xslt30-ceilings (&key (verbose nil))
  "Run *XSLT30-CEILING-SETS*. Returns (values pass fail skip) in the
   gate's shape, where FAIL counts the SETS over their ceiling (a
   set's individual failures are expected and already counted in the
   ceiling), and PASS counts the cases that passed.

   Each set's consing is its own allocation, for the reason RUN-XSLT30-GATE's
   docstring gives: `accept', this run's first set and the first measured
   after RUN-ALL's suite-boundary full GC, read 23.4 MB on the x86-64 Linux machine with 5.7 MB of
   the finalizer thread's immobile-code deallocation in it (internal record of 2026-12-06), and
   RUN-ALL now drains that work at the boundary (SETTLE-AFTER-COLLECTION;
   internal record of 2026-12-06), not this runner."
  (xslt30-warm-one-time-state)
  (let ((total-pass 0) (over 0) (total-skip 0)
        ;; compile / transform / harness split (REPORT-XSLT30-TIMING)
        (*xslt30-timing* (make-xslt30-timing))
        (run-start (get-internal-real-time)))
    ;; a ceiling of N is a list of N (*XSLT30-CEILING-CASES*)
    (dolist (v (xslt30-ceiling-roster-violations))
      (incf over)
      (format t "~&  xslt30 ceiling roster: ~s — REGRESSION~%" v))
    (dolist (entry *xslt30-ceiling-sets*)
      (destructuring-bind (name . ceiling) entry
        (handler-case
            (multiple-value-bind (run pass fail skip)
                ;; Bytes consed per set, recorded for the consing
                ;; ceilings (test/consing-ceilings.lisp) — the same
                ;; pass, no second run. Exact, not by closed region
                ;; (BYTES-CONSED-EXACTLY). Less the harness's IR shape
                ;; recording, read exactly around it
                ;; (*XSLT30-IR-SHAPE-BYTES*, internal record of 2026-11-10).
                (let ((recorded *xslt30-ir-shape-bytes*)
                      (before (bytes-consed-exactly))
                      ;; the failing cases BY NAME, judged against
                      ;; *XSLT30-CEILING-CASES* below (S2, 2026-10-11)
                      (*xslt30-failure-log* (list nil)))
                  (multiple-value-prog1 (run-xslt30-test-set name :verbose verbose)
                    (let ((consed (- (bytes-consed-exactly) before))
                          (recording (- *xslt30-ir-shape-bytes* recorded)))
                      (push (cons name recording) *xslt30-ir-shape-consing*)
                      (push (cons name (- consed recording)) *xslt30-consing*))
                    ;; a set whose Unicode pack this host has not built did
                    ;; not run here (internal record of 2026-12-08 slice 3): its booked cases
                    ;; are not judged, neither failing nor stale
                    (unless (eq (nth-value 1 (shipped-unicode-version
                                              (or (second (assoc name +unicode-version-sets+ :test #'equal))
                                                  +engine-unicode-version+)))
                                :unicode-pack-absent)
                      (incf over (xslt30-report-unbooked-ceiling-failures
                                  name (mapcar (lambda (p) (getf p :case))
                                               (car *xslt30-failure-log*)))))))
              ;; One line per set on EVERY run, not only when the ceiling
              ;; is loose or broken: this suite's own triple books a
              ;; case that stopped failing as an extra PASS with no
              ;; matching fail decrease (its FAIL counts sets, not
              ;; cases), so a double-entry reading of two gate logs
              ;; (tools/gate-ledger.lisp) needs the set's own numbers
              ;; to book the flip as a flip (2026-09-04).
              (format t "~&  xslt30 set ~a: run ~d pass ~d fail ~d skip ~d (ceiling ~d)~%"
                      name run pass fail skip ceiling)
              ;; cases skipped per set, for test/skip-ceilings.lisp
              (push (cons name skip) *xslt30-skips*)
              (incf total-pass pass) (incf total-skip skip)
              (cond ((> fail ceiling)
                     (incf over)
                     (format t "~&  xslt30 ceiling: ~a has ~d failures, ceiling ~d — REGRESSION~%"
                             name fail ceiling))
                    ((< fail ceiling)
                     (format t "~&  xslt30 ceiling: ~a has ~d failures, ceiling ~d — tighten *XSLT30-CEILING-SETS*~%"
                             name fail ceiling))))
          (error (c)
            (incf over)
            (format t "~&  xslt30 ceiling: ~a errored — ~a~%" name c)))))
    (report-xslt30-timing "xslt30 ceilings" (- (get-internal-real-time) run-start))
    (values total-pass over total-skip)))

(defun summarize-xslt30-failures (names)
  "Run NAMES and bucket all FAIL descriptions by the first line of
   their error message. Prints top buckets — useful for finding the
   biggest gap to close next."
  (let ((buckets (make-hash-table :test 'equal)))
    (dolist (n names)
      (handler-case
          (let* ((entry (assoc n (parse-catalog) :test #'equal)))
            (when entry
              (let* ((ts-path (cdr entry))
                     (ts-dir (make-pathname :defaults ts-path
                                            :name nil :type nil))
                     (ts-doc (parse-xml-file ts-path))
                     (ts-root (nav:document-element ts-doc)))
                (dolist (tc (find-children ts-root "test-case"))
                  (multiple-value-bind (r desc)
                      (run-single-test-case ts-root tc ts-dir :verbose nil)
                    (when (eq r :fail)
                      (let ((key (first-line (string-trim '(#\Space #\Tab) desc))))
                        (incf (gethash key buckets 0)))))))))
        (error (c) (declare (ignore c)))))
    (let ((rows (sort (loop for k being the hash-keys of buckets
                              using (hash-value v)
                            collect (cons v k))
                      #'> :key #'car)))
      (format t "~%=== Top failure buckets ===~%")
      (dolist (row rows)
        (format t "  ~5D  ~A~%" (car row) (cdr row))))))

(defun first-line (s)
  (let ((nl (position #\Newline s)))
    (if nl (subseq s 0 nl) s)))

(defun list-xslt30-assert-xml-failures (set-name &key (limit 30))
  "List test-case names in SET-NAME that fail with an assert-xml
   mismatch. Useful for picking targets to inspect."
  (let* ((entry (assoc set-name (parse-catalog) :test #'equal))
         (ts-path (and entry (cdr entry)))
         (ts-dir (and ts-path (make-pathname :defaults ts-path
                                              :name nil :type nil)))
         (ts-doc (and ts-path (parse-xml-file ts-path)))
         (ts-root (and ts-doc (nav:document-element ts-doc)))
         (found 0))
    (unless ts-root (error "test-set ~S not found" set-name))
    (dolist (tc (find-children ts-root "test-case"))
      (when (>= found limit) (return))
      (multiple-value-bind (r desc)
          (run-single-test-case ts-root tc ts-dir :verbose nil)
        (when (and (eq r :fail) (search "assert-xml" desc))
          (format t "  ~A~%" (attr tc "name"))
          (incf found))))))

(defun list-xslt30-failures-matching (sets pattern &key (limit 30))
  "List test-cases whose failure description contains PATTERN."
  (let ((found 0))
    (dolist (set-name sets)
      (let* ((entry (assoc set-name (parse-catalog) :test #'equal))
             (ts-path (and entry (cdr entry)))
             (ts-dir (and ts-path (make-pathname :defaults ts-path
                                                  :name nil :type nil)))
             (ts-doc (and ts-path (parse-xml-file ts-path)))
             (ts-root (and ts-doc (nav:document-element ts-doc))))
        (when ts-root
          (dolist (tc (find-children ts-root "test-case"))
            (when (>= found limit) (return-from list-xslt30-failures-matching))
            (multiple-value-bind (r desc)
                (run-single-test-case ts-root tc ts-dir :verbose nil)
              (when (and (eq r :fail) (search pattern desc))
                (format t "  ~A/~A  ~A~%"
                        set-name (attr tc "name") (first-line desc))
                (incf found)))))))))

;;; ===================================================================
;;; Inspector — show expected vs actual for a single test
;;; ===================================================================

(defun inspect-xslt30-test (set-name case-name)
  "Run one test by name, printing the stylesheet, source, expected
   XML, and our actual serialized output. Useful for debugging
   assert-xml failures."
  (let* ((entry (assoc set-name (parse-catalog) :test #'equal))
         (ts-path (and entry (cdr entry)))
         (ts-dir (and ts-path (make-pathname :defaults ts-path
                                              :name nil :type nil)))
         (ts-doc (and ts-path (parse-xml-file ts-path)))
         (ts-root (and ts-doc (nav:document-element ts-doc)))
         (tc (and ts-root
                  (find case-name (find-children ts-root "test-case")
                        :key (lambda (e) (attr e "name"))
                        :test #'equal))))
    (unless tc
      (error "Test case ~S not found in set ~S" case-name set-name))
    (let* ((env-ref (let ((e (find-first-child tc "environment")))
                      (and e (attr e "ref"))))
           (test (find-first-child tc "test"))
           (ss-file (attr (find-first-child test "stylesheet") "file"))
           (ss-path (merge-pathnames ss-file ts-dir))
           ;; the processor's door for a principal module, as STYLESHEET-ROOT
           ;; reads it (internal record of 2026-12-08, decision of 2026-12-08)
           (ss-doc (xslt:parse-stylesheet-file ss-path))
           (source-doc (resolve-environment ts-root tc env-ref ts-dir))
           (result-node (find-first-child tc "result")))
      (format t "~&--- Case: ~A/~A ---~%" set-name case-name)
      (format t "~&Stylesheet: ~A~%" ss-path)
      (handler-case
          ;; SOURCE-DOC, not (OR SOURCE-DOC SS-DOC) — see the same
          ;; fix's comment in %RUN-TEST-CASE-BODY.
          (let* ((result-doc (xslt:transform ss-doc source-doc)))
            (format t "~&Actual:~%")
            (format t "~A~%" (xslt::serialize-result result-doc nil)))
        (xslt:xslt-not-implemented (c)
          (format t "~&SKIP: unimplemented ~A~%" c))
        (error (c)
          (format t "~&ERROR: ~A~%" c)))
      (dolist (a (find-assertion-children result-node))
        (format t "~&Expected (~A):~%~A~%"
                (nav:local-name a)
                (nav:string-value a))))))

(defun inspect-xslt30-test-with-trail (set-name case-name)
  "Like INSPECT-XSLT30-TEST, but re-runs the transform with an
   invocation-trail collector attached (context-item-enforcement-
   2026-08 stage 4) and prints it after the result/error — every
   template-entry boundary the run actually reached, and what its
   context item resolved to (present/absent/deferred-typed/required-
   absent). Deliberately a SEPARATE, explicitly-invoked debugging
   entry point rather than wired into every %RUN-TEST-CASE-BODY
   failure: that function has several independent fail/skip return
   paths already carrying real conformance weight (the 1136-case
   ratchet among them), and threading trail capture through all of
   them for marginal debug value was not worth the risk of perturbing
   any of that control flow. Call this by name once a failure is
   already known, the same way INSPECT-XSLT30-TEST itself is used."
  (let* ((entry (assoc set-name (parse-catalog) :test #'equal))
         (ts-path (and entry (cdr entry)))
         (ts-dir (and ts-path (make-pathname :defaults ts-path
                                              :name nil :type nil)))
         (ts-doc (and ts-path (parse-xml-file ts-path)))
         (ts-root (and ts-doc (nav:document-element ts-doc)))
         (tc (and ts-root
                  (find case-name (find-children ts-root "test-case")
                        :key (lambda (e) (attr e "name"))
                        :test #'equal))))
    (unless tc
      (error "Test case ~S not found in set ~S" case-name set-name))
    (let* ((env-ref (let ((e (find-first-child tc "environment")))
                      (and e (attr e "ref"))))
           (test (find-first-child tc "test"))
           (ss-file (attr (find-first-child test "stylesheet") "file"))
           (ss-path (merge-pathnames ss-file ts-dir))
           ;; the processor's door for a principal module, as STYLESHEET-ROOT
           ;; reads it (internal record of 2026-12-08, decision of 2026-12-08)
           (ss-doc (xslt:parse-stylesheet-file ss-path))
           (source-doc (resolve-environment ts-root tc env-ref ts-dir))
           (initial-template (let ((it (find-first-child test "initial-template")))
                                (and it (attr it "name"))))
           (initial-mode (let ((im (find-first-child test "initial-mode")))
                            (and im (attr im "name")))))
      (format t "~&--- Case (with trail): ~A/~A ---~%" set-name case-name)
      (multiple-value-bind (observer trail-fn)
          (xslt::make-invocation-trail-collector)
        (let ((xslt::*focus-observer* observer))
          (handler-case
              (let* ((result-doc (xslt:transform ss-doc source-doc
                                   :initial-template initial-template
                                   :initial-mode initial-mode)))
                (format t "~&Actual:~%~A~%"
                        (xslt::serialize-result result-doc nil)))
            (xslt:xslt-not-implemented (c)
              (format t "~&SKIP: unimplemented ~A~%" c))
            (error (c)
              (format t "~&ERROR: ~A~%" c)))
          (format t "~&Invocation trail:~%~A"
                  (xslt::format-invocation-trail (funcall trail-fn))))))))
