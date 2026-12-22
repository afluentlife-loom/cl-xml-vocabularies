;;;; manifest.lisp — DAWG manifest reader.
;;;;
;;;; A manifest.ttl declares a list of mf:QueryEvaluationTest entries,
;;;; each with mf:action [ qt:query <q.rq> ; qt:data <d.ttl> ] ;
;;;; mf:result <r.srx | r.ttl>. We parse the .ttl via the existing
;;;; Turtle parser, then walk the resulting graph to extract test
;;;; entries in a form the driver consumes.

(in-package #:cl-xml-vocabularies/sparql-dawg)

(defparameter +mf-namespace+
  "http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#")
(defparameter +qt-namespace+
  "http://www.w3.org/2001/sw/DataAccess/tests/test-query#")
(defparameter +ut-namespace+
  "http://www.w3.org/2009/sparql/tests/test-update#")
(defparameter +dawgt-namespace+
  "http://www.w3.org/2001/sw/DataAccess/tests/test-dawg#")
(defparameter +sd-namespace+
  "http://www.w3.org/ns/sparql-service-description#")
(defparameter +ent-namespace+
  "http://www.w3.org/ns/entailment/")
(defparameter +rdf-namespace+
  "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

(defun mf-iri (l) (concatenate 'string +mf-namespace+ l))
(defun qt-iri (l) (concatenate 'string +qt-namespace+ l))
(defun ut-iri (l) (concatenate 'string +ut-namespace+ l))
(defun dawgt-iri (l) (concatenate 'string +dawgt-namespace+ l))
(defun sd-iri (l) (concatenate 'string +sd-namespace+ l))
(defun ent-iri (l) (concatenate 'string +ent-namespace+ l))
(defun rdf-iri (l) (concatenate 'string +rdf-namespace+ l))

(defun graph-objects-of (graph subject predicate)
  (let ((out nil))
    (rdf:do-triples (tr graph)
      (when (and (rdf:term= (rdf:triple-subject tr) subject)
                 (string= (rdf:triple-predicate tr) predicate))
        (push (rdf:triple-object tr) out)))
    (nreverse out)))

(defun graph-first-object (graph subject predicate)
  (first (graph-objects-of graph subject predicate)))

(defun walk-rdf-list (graph head)
  "Walk an RDF list (linked-list via rdf:first / rdf:rest, terminating
   at rdf:nil). Returns the list of element IRIs."
  (let ((items nil)
        (cursor head)
        (rdf-first (rdf-iri "first"))
        (rdf-rest  (rdf-iri "rest"))
        (rdf-nil   (rdf-iri "nil")))
    (loop while (and cursor (not (and (stringp cursor)
                                       (string= cursor rdf-nil))))
          for item = (graph-first-object graph cursor rdf-first)
          for next = (graph-first-object graph cursor rdf-rest)
          when item do (push item items)
          do (setf cursor next))
    (nreverse items)))

(defun extract-entailment-regimes (graph action-subj)
  "Parse the sd:entailmentRegime annotation on ACTION-SUBJ. Returns a
   list of regime keywords from the supported set: :rdf, :rdfs, :d,
   :owl-direct, :owl-rdf-based, :rif. Unrecognised IRIs are skipped.

   The annotation can be a single IRI or an RDF list of IRIs; we
   handle both shapes (some tests use single-value)."
  (let* ((raw (graph-first-object graph action-subj
                                   (sd-iri "entailmentRegime"))))
    (cond
      ((null raw) nil)
      ;; Single IRI form
      ((and (stringp raw)
            (>= (length raw) (length +ent-namespace+))
            (string= raw +ent-namespace+
                     :end1 (length +ent-namespace+)))
       (list (regime-iri-to-keyword raw)))
      ;; RDF list form — walk it
      (t (mapcar #'regime-iri-to-keyword (walk-rdf-list graph raw))))))

(defun regime-iri-to-keyword (iri)
  "Map a `http://www.w3.org/ns/entailment/X` IRI to one of:
     :rdf, :rdfs, :d, :owl-direct, :owl-rdf-based, :rif, or NIL."
  (cond
    ((string= iri (ent-iri "RDF"))           :rdf)
    ((string= iri (ent-iri "RDFS"))          :rdfs)
    ((string= iri (ent-iri "D"))             :d)
    ((string= iri (ent-iri "OWL-Direct"))    :owl-direct)
    ((string= iri (ent-iri "OWL-RDF-Based")) :owl-rdf-based)
    ((string= iri (ent-iri "RIF"))           :rif)
    (t nil)))

(defun manifest-test-types ()
  "The rdf:types READ-MANIFEST dispatches on, per the W3C SPARQL test
   ontology, each (TYPE-IRI KIND [POLARITY UPDATE-SHAPE?]):
     QueryEvaluationTest            — parse + eval + compare
     CSVResultFormatTest            — the same, its mf:result a .csv
     UpdateEvaluationTest           — parse update, apply, compare state
     Positive/NegativeSyntaxTest[11] — a query must parse / must not
     Positive/NegativeUpdateSyntaxTest[11] — an update must parse / must not
   The update syntax tests carry `11' in SPARQL 1.1's manifests and not in
   SPARQL 1.2's (sparql12/syntax-triple-terms-*); CSVResultFormatTest is
   sparql11/csv-tsv-res's. Until internal record of 2026-11-24 (decision of 2026-11-23) those three
   types were missing here, so their 23 listed members never ran."
  (mapcar (lambda (row) (cons (mf-iri (first row)) (rest row)))
          '(("QueryEvaluationTest" :query)
            ("CSVResultFormatTest" :query)
            ("UpdateEvaluationTest" :update)
            ("PositiveSyntaxTest" :syntax :positive nil)
            ("PositiveSyntaxTest11" :syntax :positive nil)
            ("NegativeSyntaxTest" :syntax :negative nil)
            ("NegativeSyntaxTest11" :syntax :negative nil)
            ("PositiveUpdateSyntaxTest" :syntax :positive t)
            ("PositiveUpdateSyntaxTest11" :syntax :positive t)
            ("NegativeUpdateSyntaxTest" :syntax :negative t)
            ("NegativeUpdateSyntaxTest11" :syntax :negative t))))

(defun read-manifest-graph (manifest-path)
  "MANIFEST-PATH's Turtle, read with its directory as the base IRI."
  (with-open-file (s manifest-path :direction :input :external-format :utf-8)
    (rdf:read-turtle s :base-iri (princ-to-string
                                  (truename (make-pathname :defaults manifest-path
                                                           :name nil :type nil))))))

(defun manifest-members (graph)
  "The members of GRAPH's mf:entries collections, in the lists' order —
   the tests a manifest holds (internal record of 2026-11-23, decision of 2026-11-22)."
  (let ((lists nil))
    (rdf:do-triples (tr graph)
      (when (string= (rdf:triple-predicate tr) (mf-iri "entries"))
        (push (rdf:triple-object tr) lists)))
    (loop for head in (reverse lists)
          append (walk-rdf-list graph head))))

(defun manifest-member-test-type (graph subj)
  "SUBJ's row of MANIFEST-TEST-TYPES: its first rdf:type READ-MANIFEST
   dispatches on, or NIL."
  (let ((rows (manifest-test-types)))
    (some (lambda (ty) (assoc ty rows :test #'equal))
          (graph-objects-of graph subj
                            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"))))

(defun undispatched-manifest-members (manifest-path)
  "The names (mf:name, else the subject) of MANIFEST-PATH's mf:entries
   members with no type READ-MANIFEST dispatches on: listed tests that
   never run. Empty for every manifest of *MANIFEST-CEILINGS* since
   internal record of 2026-11-24; 23 before it."
  (let ((graph (read-manifest-graph manifest-path)))
    (loop for subj in (manifest-members graph)
          unless (manifest-member-test-type graph subj)
            collect (let ((name (graph-first-object graph subj (mf-iri "name"))))
                      (if (rdf:literal-p name)
                          (rdf:literal-lexical-form name)
                          (princ-to-string subj))))))

(defun read-manifest (manifest-path &key (only-approved t))
  "Read a manifest.ttl and return a list of test entries suitable
   for the driver, in the order of the manifest's mf:entries list.
   ONLY-APPROVED restricts to dawgt:Approved entries (the default;
   recommended for v0.1 conformance signalling).

   The tests a manifest holds are the members of its mf:entries
   collection, not every test described in the file: the W3C drops a
   test from a manifest by taking it out of the list (sparql10
   optional-filter's dawg-optional-filter-005-simplified, `Ambiguity in
   SPARQL 1.0', is still described there). Until internal record of 2026-11-23 (decision
   767) this read every subject typed with a test type, in the reverse
   of the triple order, and so ran that one.

   Each member is dispatched on its type's row of MANIFEST-TEST-TYPES; a
   member of no type there is skipped (UNDISPATCHED-MANIFEST-MEMBERS names
   them, and RUN-MANIFEST-CEILINGS fails on any)."
  (let ((graph (read-manifest-graph manifest-path))
        (directory (namestring (make-pathname :defaults manifest-path
                                              :name nil :type nil))))
    (loop for subj in (manifest-members graph)
          for row = (manifest-member-test-type graph subj)
          for entry = (and row (extract-manifest-entry graph subj row directory
                                                       only-approved))
          when entry collect entry)))

(defun extract-manifest-entry (graph subj row directory only-approved)
  "SUBJ's driver entry, by ROW of MANIFEST-TEST-TYPES (TYPE-IRI KIND
   [POLARITY UPDATE-SHAPE?]), or NIL when ONLY-APPROVED or its shape
   excludes it."
  (destructuring-bind (kind &optional polarity update-shape?) (rest row)
    (ecase kind
      (:query (extract-test-entry graph subj directory only-approved))
      (:update (extract-update-entry graph subj directory only-approved))
      (:syntax (extract-syntax-test-entry graph subj directory only-approved
                                          polarity update-shape?)))))

(defun extract-syntax-test-entry (graph subj directory only-approved
                                   polarity update-shape?)
  "Extract a PositiveSyntaxTest / NegativeSyntaxTest entry. These
   tests assert that the parser accepts (positive) or rejects
   (negative) the query/update text without running it. Returns a
   plist with :kind :syntax, :polarity (:positive | :negative),
   :update-shape? (T for update syntax tests, NIL for query), and
   :rq (the test file's relative path)."
  (let* ((approval (graph-first-object graph subj (dawgt-iri "approval")))
         (action (graph-first-object graph subj (mf-iri "action")))
         (name (graph-first-object graph subj (mf-iri "name"))))
    (when (and (approval-acceptable-p approval only-approved)
               action)
      ;; For syntax tests, mf:action is the query/update file directly.
      (list :id (or (and (rdf:literal-p name)
                         (rdf:literal-lexical-form name))
                    (princ-to-string subj))
            :kind :syntax
            :polarity polarity
            :update-shape? update-shape?
            :rq (relative-to-directory action directory)))))

(defun approval-acceptable-p (approval only-approved)
  "True iff this entry's approval status passes the only-approved
   filter. v0.18.21: when only-approved is T, accept both
   dawgt:Approved and dawgt:Proposed — the latter is what SPARQL 1.2
   draft-spec tests carry; they're tests-as-defined-by-the-WG, just
   not formally approved yet. Use only-approved NIL to also accept
   NotClassified / NotApproved."
  (or (not only-approved)
      (and approval
           (or (string= approval (dawgt-iri "Approved"))
               (string= approval (dawgt-iri "Proposed"))))))

(defun extract-test-entry (graph subj directory only-approved)
  (let* ((approval (graph-first-object graph subj (dawgt-iri "approval")))
         (action (graph-first-object graph subj (mf-iri "action")))
         (result (graph-first-object graph subj (mf-iri "result")))
         (name (graph-first-object graph subj (mf-iri "name")))
        (cardinality
           (graph-first-object graph subj (mf-iri "resultCardinality"))))
    (when (and (approval-acceptable-p approval only-approved)
               action result)
      (let ((query-iri (graph-first-object graph action (qt-iri "query")))
            (data-iri (graph-first-object graph action (qt-iri "data")))
            (graph-data-iris (graph-objects-of graph action
                                               (qt-iri "graphData")))
            (entailment-regimes (extract-entailment-regimes graph action)))
        ;; A test must have a query; data is optional (queries against
        ;; an empty default graph still run). graphData entries
        ;; populate named graphs in the dataset (one named graph per
        ;; entry, keyed by the file-IRI string).
        (when query-iri
          (list :id (or (and (rdf:literal-p name)
                             (rdf:literal-lexical-form name))
                        (princ-to-string subj))
                :rq (relative-to-directory query-iri directory)
                :data (and data-iri
                           (relative-to-directory data-iri directory))
                :graph-data (mapcar (lambda (gd)
                                      (list :iri gd
                                            :path (relative-to-directory
                                                   gd directory)))
                                    graph-data-iris)
                ;; v0.18.28: sd:entailmentRegime list from the test's
                ;; mf:action. Used by run-one-query-test to pick the
                ;; strongest regime we support (NIL if simple-only).
                :entailment-regimes entailment-regimes
                ;; v0.18.11: mf:resultCardinality mf:LaxCardinality
                ;; on REDUCED tests etc. — the driver compares
                ;; duplicates-don't-matter when this is set.
                :cardinality (and cardinality
                                  (cond ((string= cardinality
                                                  (mf-iri "LaxCardinality"))
                                         :lax)
                                        (t :strict)))
                :expected (relative-to-directory result directory)))))))

(defun extract-update-entry (graph subj directory only-approved)
  "Extract an mf:UpdateEvaluationTest entry. The shape differs from
   QueryEvaluationTest: `mf:action` carries `ut:request` (the .ru
   update file) and optionally `ut:data` (pre-state default graph) /
   `ut:graphData` (pre-state named graphs); `mf:result` carries the
   expected post-state via the same data/graphData slots.

   Returns a plist with :kind :update, :ru (request file), :pre-data,
   :pre-graph-data, :post-data, :post-graph-data."
  (let* ((approval (graph-first-object graph subj (dawgt-iri "approval")))
         (action (graph-first-object graph subj (mf-iri "action")))
         (result (graph-first-object graph subj (mf-iri "result")))
         (name (graph-first-object graph subj (mf-iri "name"))))
    (when (and (approval-acceptable-p approval only-approved)
               action result)
      (let ((req-iri (graph-first-object graph action (ut-iri "request")))
            (pre-data (graph-first-object graph action (ut-iri "data")))
            (post-data (graph-first-object graph result (ut-iri "data")))
            (pre-graph-data (extract-named-graph-spec graph action))
            (post-graph-data (extract-named-graph-spec graph result)))
        (when req-iri
          (list :id (or (and (rdf:literal-p name)
                             (rdf:literal-lexical-form name))
                        (princ-to-string subj))
                :kind :update
                :ru (relative-to-directory req-iri directory)
                :pre-data (and pre-data
                               (relative-to-directory pre-data directory))
                :pre-graph-data pre-graph-data
                :post-data (and post-data
                                (relative-to-directory post-data directory))
                :post-graph-data post-graph-data))))))

(defun extract-named-graph-spec (graph action-or-result)
  "Pull `ut:graphData` entries from ACTION-OR-RESULT into a list of
   (:iri label :path relative-path) plists. Each ut:graphData node
   has a `ut:graph` (file IRI) and `rdfs:label` (graph IRI as a
   literal string)."
  (let ((entries (graph-objects-of graph action-or-result
                                    (ut-iri "graphData"))))
    (loop for e in entries
          for graph-file = (graph-first-object graph e (ut-iri "graph"))
          for label = (graph-first-object graph e
                                           "http://www.w3.org/2000/01/rdf-schema#label")
          when (and graph-file label)
          collect (list :iri (and (rdf:literal-p label)
                                  (rdf:literal-lexical-form label))
                        :path graph-file))))

(defun relative-to-directory (iri directory)
  "If IRI starts with DIRECTORY, return the relative path under
   *rdf-tests-root*. Otherwise return IRI as a fallback (the driver
   will resolve via test-path)."
  (let* ((root *rdf-tests-root*)
         (root-path (namestring (truename root)))
         (iri (if (and (>= (length iri) 7)
                       (string= "file://" (subseq iri 0 7)))
                  ;; the rule's inverse: on Windows file:///C:/… is C:/…, as ROOT-PATH is
                  (namestring (cl-xml-vocabularies/fn::parse-file-uri iri))
                  iri)))
    (cond
      ((and (>= (length iri) (length root-path))
            (string= root-path (subseq iri 0 (length root-path))))
       (subseq iri (length root-path)))
      ((and (>= (length iri) (length directory))
            (string= directory (subseq iri 0 (length directory))))
       (concatenate 'string
                    (subseq directory (length root-path))
                    (subseq iri (length directory))))
      (t iri))))

;;; ===================================================================
;;; Convenience runners
;;; ===================================================================

(defun run-manifest (relative-manifest-path
                     &key (verbose t) (only-approved t))
  "Read a manifest under *rdf-tests-root* and run all its
   QueryEvaluationTest entries. Returns the result list."
  (let* ((path (test-path relative-manifest-path))
         (entries (read-manifest path :only-approved only-approved)))
    (when verbose
      (format t "~&Manifest: ~A — ~D entries~%" relative-manifest-path
              (length entries)))
    (run-curated :tests entries :verbose verbose)))

;;;; ---------------------------------------------------------------
;;;; The FULL W3C manifest tree, as a per-manifest failure ceiling.
;;;;
;;;; Until 2026-09-08 the gate's ENTIRE exercise of the SPARQL
;;;; evaluator was RUN-CURATED's 11 hand-translated cases, while this
;;;; corpus sat on disk beside it, read by the code above, and unrun.
;;;; src/sparql/CLAUDE.md said so in as many words -- "its pass rate is
;;;; not gated and drifts unseen" -- and named wiring it as the
;;;; outstanding followup. This is that wiring.
;;;;
;;;; MEASURED before it was written (2026-09-08):
;;;;
;;;;     sparql10   441 run   408 pass    92.5%
;;;;     sparql11   529 run   449 pass    84.9%
;;;;     sparql12   232 run    76 pass    32.8%   (RDF 1.2 triple terms)
;;;;     ALL       1202 run   933 pass    77.6%   in ~1 SECOND
;;;;
;;;; One second, for 109x the cases the gate had. That is the whole
;;;; argument for the entry: the ceiling-coverage-sweep arc had to rank
;;;; XSLT30TS sets by what each cost against what it guarded, and here
;;;; there is nothing to trade off.
;;;;
;;;; A CEILING IS MAX FAILURES, NOT PASSES -- the same convention as
;;;; *XSLT30-CEILING-SETS*, and the same trap: five arcs have loosened
;;;; one by reading the name instead of the line.
;;;;
;;;; AND THE SPEED WAS FALSIFIED BEFORE IT WAS BELIEVED. 1,202 tests in
;;;; a second reads like a harness that is not running anything, so the
;;;; evaluator was deliberately sabotaged (EVAL-S-SPARQL replaced with
;;;; a signaller) and sparql11 went 449 -> 138. The suite is live. What
;;;; that control ALSO measured is worth keeping: those 138 pass with
;;;; NO evaluator at all -- they are syntax-only and negative tests --
;;;; so of sparql11's 449 passes only about 311 are evidence about
;;;; evaluation. The corpus is bigger than the net it provides, and the
;;;; difference is 26% of it.
(defparameter *manifest-ceilings*
  '(
    ("sparql/sparql10/algebra/manifest.ttl" . 0)   ; 14 of 14
    ("sparql/sparql10/ask/manifest.ttl" . 0)   ; 4 of 4
    ("sparql/sparql10/basic/manifest.ttl" . 0)   ; 27 of 27
    ("sparql/sparql10/bnode-coreference/manifest.ttl" . 0)   ; 1 of 1
    ("sparql/sparql10/boolean-effective-value/manifest.ttl" . 0)   ; 7 of 7
    ("sparql/sparql10/bound/manifest.ttl" . 0)   ; 1 of 1
    ("sparql/sparql10/cast/manifest.ttl" . 0)   ; 7 of 7
    ("sparql/sparql10/construct/manifest.ttl" . 0)   ; 5 of 5
    ("sparql/sparql10/dataset/manifest.ttl" . 0)   ; 12 of 12
    ("sparql/sparql10/distinct/manifest.ttl" . 0)   ; 11 of 11
    ("sparql/sparql10/expr-builtin/manifest.ttl" . 0)   ; 24 of 24
    ("sparql/sparql10/expr-equals/manifest.ttl" . 0)   ; 12 of 12
    ("sparql/sparql10/expr-ops/manifest.ttl" . 0)   ; 7 of 7
    ("sparql/sparql10/graph/manifest.ttl" . 0)   ; 11 of 11
    ("sparql/sparql10/i18n/manifest.ttl" . 0)   ; 5 of 5
    ("sparql/sparql10/open-world/manifest.ttl" . 0)   ; 17 of 17
    ("sparql/sparql10/optional-filter/manifest.ttl" . 0)   ; 4 of 4
    ("sparql/sparql10/optional/manifest.ttl" . 0)   ; 7 of 7
    ("sparql/sparql10/reduced/manifest.ttl" . 0)   ; 2 of 2
    ("sparql/sparql10/regex/manifest.ttl" . 0)   ; 4 of 4
    ("sparql/sparql10/solution-seq/manifest.ttl" . 0)   ; 13 of 13
    ;; 13 of 13: sort-6 and sort-8, which order terms of different kinds
    ;; and failed once the driver judged an indexed result in order
    ;; (internal record of 2026-11-28, decision of 2026-11-28), pass since SPARQL-ORDER-COMPARE ranks the
    ;; kinds first (SPARQL 1.1 Query, section 15.1: unbound < blank node <
    ;; IRI < literal; internal record of 2026-11-29, decision of 2026-10-06)
    ("sparql/sparql10/sort/manifest.ttl" . 0)
    ;; 79 of 81: syntax-order-05.rq, syntax-order-06.rq and
    ;; syntax-expr-05.rq pass since a prefixed-name call renders to XPath
    ;; as the EQName its PREFIX declares, the empty prefix's among them
    ;; (internal record of 2026-11-26, decision of 2026-11-25); syntax-qname-03.rq and -08.rq fail
    ("sparql/sparql10/syntax-sparql1/manifest.ttl" . 2)
    ("sparql/sparql10/syntax-sparql2/manifest.ttl" . 0)   ; 53 of 53
    ("sparql/sparql10/syntax-sparql3/manifest.ttl" . 21)   ; 30 of 51
    ("sparql/sparql10/syntax-sparql4/manifest.ttl" . 8)   ; 4 of 12
    ("sparql/sparql10/syntax-sparql5/manifest.ttl" . 0)   ; 2 of 2
    ("sparql/sparql10/triple-match/manifest.ttl" . 0)   ; 4 of 4
    ("sparql/sparql10/type-promotion/manifest.ttl" . 0)   ; 30 of 30
    ("sparql/sparql11/add/manifest.ttl" . 0)   ; 8 of 8
    ("sparql/sparql11/aggregates/manifest.ttl" . 0)   ; 27 of 27
    ("sparql/sparql11/basic-update/manifest.ttl" . 0)   ; 13 of 13
    ("sparql/sparql11/bind/manifest.ttl" . 0)   ; 10 of 10
    ("sparql/sparql11/bindings/manifest.ttl" . 0)   ; 10 of 10
    ("sparql/sparql11/cast/manifest.ttl" . 0)   ; 6 of 6
    ("sparql/sparql11/clear/manifest.ttl" . 0)   ; 4 of 4
    ("sparql/sparql11/construct/manifest.ttl" . 0)   ; 6 of 6
    ("sparql/sparql11/copy/manifest.ttl" . 0)   ; 6 of 6
    ;; 0 of 6: csv01-csv03 entered 2026-11-24 (internal record of 2026-11-24), booked by name
    ;; in *MANIFEST-UNAPPROVED-CEILINGS* with tsv01-tsv03
    ("sparql/sparql11/csv-tsv-res/manifest.ttl" . 6)
    ("sparql/sparql11/delete-data/manifest.ttl" . 0)   ; 6 of 6
    ("sparql/sparql11/delete-insert/manifest.ttl" . 0)   ; 16 of 16
    ("sparql/sparql11/delete-where/manifest.ttl" . 0)   ; 6 of 6
    ("sparql/sparql11/delete/manifest.ttl" . 0)   ; 19 of 19
    ("sparql/sparql11/drop/manifest.ttl" . 0)   ; 4 of 4
    ;; 41 of 70 since internal record of 2026-12-07: SELECT * projects no blank-node
    ;; placeholder, and sparqldl-07, -08, -09 (undistinguished variables) pass;
    ;; 42 of 70 since internal record of 2026-12-08: rdf01 (`RDF inference test', an ASK) by rule
    ;; rdfD2 in the :rdf regime's own closure (decision of 2026-12-08). The 28 left
    ;; are the OWL (24) and RIF (4) cases, booked decided scope by name in
    ;; +BOOKED-CASE-CAUSES+ (entailment-regimes-not-claimed, decision of 2026-12-07)
    ("sparql/sparql11/entailment/manifest.ttl" . 28)   ; 42 of 70
    ("sparql/sparql11/exists/manifest.ttl" . 0)   ; 5 of 5
    ;; 67 of 68 since internal record of 2026-12-08: STRLANG refuses a number, an IRI and an
    ;; empty tag (SPARQL 1.1 Query 17.4.2.11's simple-literal arguments),
    ;; and `STRLANG() TypeErrors (updated for RDF 1.1)' passes
    ("sparql/sparql11/functions/manifest.ttl" . 1)
    ("sparql/sparql11/grouping/manifest.ttl" . 0)   ; 6 of 6
    ("sparql/sparql11/json-res/manifest.ttl" . 0)   ; 4 of 4
    ("sparql/sparql11/move/manifest.ttl" . 0)   ; 6 of 6
    ("sparql/sparql11/negation/manifest.ttl" . 0)   ; 11 of 11
    ("sparql/sparql11/project-expression/manifest.ttl" . 0)   ; 7 of 7
    ("sparql/sparql11/property-path/manifest.ttl" . 0)   ; 24 of 24
    ("sparql/sparql11/service/manifest.ttl" . 7)   ; 0 of 7
    ("sparql/sparql11/subquery/manifest.ttl" . 0)   ; 14 of 14
    ("sparql/sparql11/syntax-fed/manifest.ttl" . 3)   ; 0 of 3
    ;; 78 of 92 and 48 of 54: the negative syntax-bindings-09.rq and
    ;; syntax-update-bad-07.ru pass since a token left after the query
    ;; raises (internal record of 2026-11-25, decision of 2026-11-25); syntax-select-expr-04.rq's
    ;; `(:function(?x +?y) AS ?F)' since an empty-prefix call renders as
    ;; an EQName (internal record of 2026-11-26, decision of 2026-11-25); the negative syntax-SELECTscope2
    ;; and syn-bad-03.rq since an (expr AS ?v) whose ?v is in scope is
    ;; refused (internal record of 2026-11-28, decision of 2026-11-28); the positive syntax-SELECTscope1.rq
    ;; since a UNION after a `{SELECT …}' group is read (SPARQL 1.1 Query,
    ;; section 19.8, [53] and [67]; internal record of 2026-11-29, decision of 2026-10-06)
    ("sparql/sparql11/syntax-query/manifest.ttl" . 14)
    ("sparql/sparql11/syntax-update-1/manifest.ttl" . 6)
    ("sparql/sparql11/syntax-update-2/manifest.ttl" . 0)   ; 1 of 1
    ("sparql/sparql11/update-silent/manifest.ttl" . 0)   ; 13 of 13
    ("sparql/sparql12/codepoint-escapes/manifest.ttl" . 6)   ; 2 of 8
    ;; internal record of 2026-12-07: triple terms read and evaluate
    ("sparql/sparql12/eval-triple-terms/manifest.ttl" . 0)   ; 37 of 37
    ;; internal record of 2026-12-07: TRIPLE / SUBJECT / PREDICATE / OBJECT / isTRIPLE; internal record of 2026-12-08:
    ;; `triple on string literals' (RDF 1.2 base direction); the 1 left is
    ;; not-not (an XPath reading of `!!')
    ("sparql/sparql12/expression/manifest.ttl" . 1)   ; 4 of 5
    ("sparql/sparql12/grouping/manifest.ttl" . 0)   ; 1 of 1
    ;; 11 of 11 since internal record of 2026-12-08 (2 of 11 before, both for another reason):
    ;; `"x"@en--ltr', rdf:dirLangString, LANGDIR / hasLANG / hasLANGDIR /
    ;; STRLANGDIR, its:dir in the JSON results
    ("sparql/sparql12/lang-basedir/manifest.ttl" . 0)
    ("sparql/sparql12/rdf11/manifest.ttl" . 1)   ; 2 of 3
    ;; 65 of 65: the 2 update syntax tests entered 2026-11-24 (internal record of 2026-11-24)
    ("sparql/sparql12/syntax-triple-terms-negative/manifest.ttl" . 0)
    ;; 113 of 113 since internal record of 2026-12-07 (3 of 113 before: the query reader read
    ;; no triple term, reified triple or annotation)
    ("sparql/sparql12/syntax-triple-terms-positive/manifest.ttl" . 0)
    ("sparql/sparql12/version/manifest.ttl" . 0)   ; 9 of 9 (3 before internal record of 2026-12-08's VERSION)
    )
  "MANIFEST-PATH -> MAX FAILURES, measured 2026-09-08 at 17cb348.

   Every entry is the number the corpus produced on the day it was
   wired, so the suite starts GREEN by construction and any movement
   is a change this tree made. Tighten an entry when a repair lands;
   never loosen one without saying in the commit which cases were
   given up and why.

   sparql12 carries most of the failures (156 of 269) and is RDF 1.2 /
   SPARQL 1.2 triple terms -- a spec this engine has not implemented,
   not a regression. It is booked at its measured value rather than
   excluded, so that implementing any of it SHOWS.")

;;;; A manifest read WITH ITS UNAPPROVED ENTRIES (READ-MANIFEST
;;;; :ONLY-APPROVED NIL), its failures booked by NAME (decision of 2026-11-22,
;;;; internal record of 2026-11-22). The ceilings above run only dawgt:Approved/Proposed
;;;; entries, and the SPARQL 1.1 property-path manifest's nine entries
;;;; with no dawgt:approval held the only W3C queries binding just the
;;;; object of a `*' or `?' (`?s :p* :o', zero_or_more_set_start) — the
;;;; door internal record of 2026-11-22 repaired, which no gate case reached. internal record of 2026-11-22's census
;;;; (decision of 2026-11-22) found 88 such entries in 17 of the 69 manifests, every
;;;; one with no dawgt:approval, and booked the 15 manifests failing at
;;;; most 5 cases with them.

(defparameter *manifest-unapproved-ceilings*
  '(("sparql/sparql10/expr-equals/manifest.ttl")       ; 15 of 15, 3 unapproved
    ("sparql/sparql10/expr-ops/manifest.ttl")          ; 18 of 18, 11 unapproved
    ("sparql/sparql10/graph/manifest.ttl")             ; 17 of 17, 6 unapproved
    ;; 17 of 18, 1 unapproved. date-1 (`Added type : xsd:date =') has
    ;; mf:requires mf:XsdDateOperations, an optional feature: SPARQL 1.1
    ;; Query §17.3's operator mapping has no xsd:date row, which only an
    ;; extension adds (SPARQL 1.1 Query §17.3.1). Its one booking: guard33
    ;; reads it from here (internal record of 2026-11-24, decision of 2026-11-23).
    ("sparql/sparql10/open-world/manifest.ttl"
     "date-1")
    ;; 5 of 5, 1 unapproved: dawg-optional-filter-005-not-simplified, the
    ;; `Preferred reading and SPARQL 1.1', passes since the OPTIONAL
    ;; translation lifts only the body's own filters (SPARQL 1.1 Query
    ;; §18.2.2.6, internal record of 2026-11-23); 005-simplified (`Ambiguity in SPARQL 1.0'),
    ;; outside the mf:entries list, is no longer read
    ("sparql/sparql10/optional-filter/manifest.ttl")
    ("sparql/sparql10/regex/manifest.ttl")             ; 21 of 21, 17 unapproved
    ;; 14 of 14, 1 unapproved: sort-6 and sort-8, booked by internal record of 2026-11-28, pass
    ;; since the kinds are ranked first (internal record of 2026-11-29, decision of 2026-10-06; see
    ;; *MANIFEST-CEILINGS*)
    ("sparql/sparql10/sort/manifest.ttl")
    ;; 46 of 47, 20 unapproved. Its one booking: guard34 reads it from here
    ;; (internal record of 2026-11-24, decision of 2026-11-23).
    ("sparql/sparql11/aggregates/manifest.ttl"
     "COUNT(DISTINCT *) with GROUP BY")
    ("sparql/sparql11/bindings/manifest.ttl")          ; 11 of 11, 1 unapproved
    ("sparql/sparql11/construct/manifest.ttl")         ; 7 of 7, 1 unapproved
    ("sparql/sparql11/delete-insert/manifest.ttl")     ; 17 of 17, 1 unapproved
    ("sparql/sparql11/exists/manifest.ttl")            ; 6 of 6, 1 unapproved
    ;; 74 of 75, 7 unapproved, since internal record of 2026-12-08: `CONCAT() without parameter'
    ;; (no argument, no tag to keep) and `STRLANG() TypeErrors (updated for
    ;; RDF 1.1)' pass
    ("sparql/sparql11/functions/manifest.ttl"
     ;; approved, and within the ceiling of 1 above
     "STRDT() TypeErrors (updated for RDF 1.1)")
    ("sparql/sparql11/negation/manifest.ttl")          ; 12 of 12, 1 unapproved
    ;; 33 of 33, 9 unapproved: its three negated property sets with an
    ;; inverse member pass since PATH-NEG-PAIRS evaluates them as
    ;; SPARQL 1.1 Query §18.2.2.3 translates them (internal record of 2026-11-22); the check stays, for
    ;; `?s :p* :o' and `?s :p? :o'
    ("sparql/sparql11/property-path/manifest.ttl")
    ;; 0 of 6, none unapproved: booked by NAME since csv01-csv03 (typed
    ;; mf:CSVResultFormatTest) entered the run (internal record of 2026-11-24, decision of 2026-11-23).
    ;; Each is an :ERROR in READ-SPARQL-RESULTS, which reads no CSV and no
    ;; TSV results (`unknown SPARQL Results format'): the formats of SPARQL
    ;; 1.1 Query Results CSV and TSV Formats (W3C Recommendation, 21 March
    ;; 2013), which the engine does not implement. The tsv names were held by
    ;; the count ceiling alone until then.
    ("sparql/sparql11/csv-tsv-res/manifest.ttl"
     "csv01 - CSV Result Format" "cvs02 - CSV Result Format"
     "csv03 - CSV Result Format" "tsv01 - TSV Result Format"
     "tsv02 - TSV Result Format" "tsv03 - TSV Result Format")
    ;; 113 of 113, none unapproved (each dawgt:Proposed): booked by NAME
    ;; since the 18 mf:PositiveUpdateSyntaxTest entered the run (internal record of 2026-11-24,
    ;; decision of 2026-11-23). Its 110 names — texts the parser refused where SPARQL
    ;; 1.2 admits them: triple terms `<<( s p o )>>', reified triples `<< s p
    ;; o ~ r >>' and annotation blocks `{| ... |}' — emptied by internal record of 2026-12-07,
    ;; whose query reader reads all three.
    ("sparql/sparql12/syntax-triple-terms-positive/manifest.ttl"))
  "MANIFEST-PATH followed by the NAMES of the cases allowed to fail when it
   is run with its unapproved entries: the property-path manifest measured
   2026-11-22 at 23ae1195 (internal record of 2026-11-22), the rest at 788f56a9 (internal record of 2026-11-22's
   census, decision of 2026-11-22: every manifest of *MANIFEST-CEILINGS* holding an
   entry with no dawgt:approval and failing at most 5 cases when run with
   them; sparql11/syntax-query, 19 failing, and sparql12/eval-triple-terms,
   41, are listed in internal record of 2026-11-22's record instead); the optional-filter
   booking emptied 2026-11-23 (internal record of 2026-11-23); csv-tsv-res and
   sparql12/syntax-triple-terms-positive added 2026-11-24, when the 23
   members of types READ-MANIFEST had not dispatched entered the run
   (internal record of 2026-11-24, decision of 2026-11-23).

   THE ONE HOME for the gate's W3C SPARQL failure bookings (decision of 2026-11-23):
   discipline-guards' guard33 (the sparql10 leaf manifests) and guard34
   (sparql11/aggregates) declare no failure of their own but read the
   names booked here, so a booking removed here reds both labels.

   One check per manifest in RUN-MANIFEST-CEILINGS: it fails when a case
   NOT named here fails, naming it, and advises TIGHTEN when a named case
   passes. A name, not a count, so that a repair of one case and a
   regression of another cannot cancel.")

(defun booked-manifest-failures (relative-manifest-path)
  "The names *MANIFEST-UNAPPROVED-CEILINGS* books to fail for
   RELATIVE-MANIFEST-PATH (`sparql/sparql10/open-world/manifest.ttl'), NIL
   when it books none. discipline-guards' guard33 and guard34 read their
   declared failures through this (internal record of 2026-11-24, decision of 2026-11-23)."
  (rest (assoc relative-manifest-path *manifest-unapproved-ceilings*
               :test #'string=)))

(defun undispatched-ceiling-members ()
  "`MANIFEST: NAME' for every mf:entries member of a manifest of
   *MANIFEST-CEILINGS* that READ-MANIFEST cannot dispatch (internal record of 2026-11-24,
   decision of 2026-11-23: 23 before it, none after)."
  (loop for (path) in *manifest-ceilings*
        append (mapcar (lambda (name) (format nil "~a: ~a" path name))
                       (handler-case (undispatched-manifest-members (test-path path))
                         (error (c) (list (format nil "MANIFEST ERROR ~a" c)))))))

(defun observe-manifest-results (case-observer set results)
  "Hand CASE-OBSERVER (the gate's, VERIFY::%SUITE-CASE-OBSERVER; NIL, nothing)
   one manifest run's RESULTS as a set's records (internal record of 2026-12-01, decision of 2026-11-29):
   (\"dawg\" SET RECORDS VALUES), a passing case its id, any other
   (ID OUTCOME CONDITION NIL) — OUTCOME :FAIL or :ERROR, CONDITION the raise
   it ended in (an :error's, a refused positive syntax test's), which the
   gate's flush names (the harness's CASE-RAISE-CODE) — and VALUES each
   failing case's wrong answer, (ID VALUE DAWG-VALUE-RENDERING), for its
   digest. The suite names no error codes (SPARQL 1.1 Test Cases), so a
   code here is the engine's. SET is the manifest's path, with
   ` (with unapproved)' for the run that reads its unapproved entries. An
   mf:name a manifest gives two entries is kept for the first and written
   `NAME #N' for the Nth (sparql12/eval-triple-terms names two `Reified
   triples - Asserted and reified triple'), so each record has a key."
  (when case-observer
    (let* ((seen (make-hash-table :test 'equal))
           (ids (mapcar (lambda (r)
                          (let* ((id (princ-to-string (getf r :id)))
                                 (n (incf (gethash id seen 0))))
                            (if (= n 1) id (format nil "~a #~d" id n))))
                        results)))
      (funcall case-observer "dawg" set
               (mapcar (lambda (r id)
                         (if (test-result-pass-p r)
                             id
                             (list id (getf r :status) (getf r :condition) nil)))
                       results ids)
               (loop for r in results for id in ids
                     when (and (not (test-result-pass-p r)) (getf r :wrong))
                       collect (list id (getf r :wrong) #'dawg-value-rendering))))))

(defparameter *manifest-ordered-cases* 37
  "How many cases RUN-MANIFEST-CEILINGS' runs judge in ORDER (a result
   :ORDERED, EXPECTED-ORDER-RELEVANT-P): those whose expected result set's
   solutions carry rs:index, the W3C suite's mark that `order of solutions
   is relevant for passing the test'. Measured 2026-11-28 (internal record of 2026-11-28,
   decision of 2026-11-28; its s0-census.txt): sparql10/sort's 13 and, with its
   unapproved entry, its 14, and sparql10/solution-seq's 10 (its Limit 3,
   Offset 3 and Slice 3 expect no solution, so nothing to index).
   Before internal record of 2026-11-28 the driver judged every result as a multiset: 0.")

(defun entailment-closure-findings ()
  "What the :rdf and :rdfs closures of sparql11/entailment's rdf01.ttl
   (`ex:a ex:b ex:c') get wrong, as strings; NIL when each is its own
   (internal record of 2026-12-08, decision of 2026-12-08): :rdf holds rdfD2's `ex:b rdf:type
   rdf:Property' and no RDFS triple (`ex:b rdfs:subPropertyOf ex:b'),
   :rdfs holds both. No W3C case tells the two closures apart, nor needs
   rdfD2 under :rdfs; this check does."
  (let* ((graph (with-open-file (s (test-path "sparql/sparql11/entailment/rdf01.ttl")
                                   :external-format :utf-8)
                  (rdf:read-turtle s)))
         (b "http://example.org/ns#b")
         (rdfd2 (list b rdf:+rdf-type+ rdf:+rdf-property+))
         (rdfs6 (list b rdf:+rdfs-subproperty-of+ b))
         (findings '()))
    (loop for (regime holds lacks) in `((:rdf (,rdfd2) (,rdfs6)) (:rdfs (,rdfd2 ,rdfs6) ()))
          do (let ((closure (rdf:dataset-default-graph
                             (let ((sparql::*sparql-entailment-regime* regime))
                               (sparql::entailment-aware-dataset
                                (rdf:make-dataset :default-graph graph))))))
               (dolist (tr holds)
                 (unless (apply #'rdf:graph-contains-p closure tr)
                   (push (format nil "the ~(~s~) closure lacks ~{~a~^ ~}" regime tr) findings)))
               (dolist (tr lacks)
                 (when (apply #'rdf:graph-contains-p closure tr)
                   (push (format nil "the ~(~s~) closure holds ~{~a~^ ~}" regime tr) findings)))))
    (nreverse findings)))

(defun run-manifest-ceilings (&key (verbose t) case-observer)
  "Run every manifest in *MANIFEST-CEILINGS* and compare failures to
   its ceiling. Returns (values PASS-COUNT FAIL-COUNT), where one
   check is one MANIFEST: it passes when its failures are at or under
   its ceiling. Each manifest of *MANIFEST-UNAPPROVED-CEILINGS* is one
   check more, run with its unapproved entries: it passes when every case
   that fails is one it names. A last check holds READ-MANIFEST to a
   manifest's mf:entries list and its order (internal record of 2026-11-23), one more holds the
   cases judged in order to *MANIFEST-ORDERED-CASES* (internal record of 2026-11-28), one
   more fails on any listed member of a type it does not dispatch
   (internal record of 2026-11-24), and one more on an :rdf or :rdfs closure that is not its
   own (ENTAILMENT-CLOSURE-FINDINGS; internal record of 2026-12-08).

   CASE-OBSERVER, when given (the gate's), is told each manifest run's
   records and failing values (OBSERVE-MANIFEST-RESULTS), so the case
   register books every failing case's code and wrong answer by name
   (internal record of 2026-12-01, decision of 2026-11-29): a count ceiling holds how many fail, the
   register which and how.

   Reports both directions. Over ceiling is a FAILURE naming the
   manifest; under ceiling is advice to TIGHTEN, which is how the
   table stays honest as repairs land."
  (let ((pass 0) (fail 0) (tighten '()) (total-run 0) (total-pass 0) (ordered 0))
    (dolist (entry *manifest-ceilings*)
      (destructuring-bind (path . ceiling) entry
        (multiple-value-bind (run passed)
            (handler-case
                (let ((results (run-manifest path :verbose nil)))
                  (observe-manifest-results case-observer path results)
                  (incf ordered (count-if (lambda (r) (getf r :ordered)) results))
                  (values (length results)
                          (count-if #'test-result-pass-p results)))
              (error (c)
                (when verbose
                  (format t "~&  MANIFEST ERROR ~a: ~a~%" path c))
                (values 0 -1)))
          (incf total-run run)
          (incf total-pass (max passed 0))
          (let ((failures (if (minusp passed) most-positive-fixnum (- run passed))))
            (cond ((> failures ceiling)
                   (incf fail)
                   (format t "~&  FAIL sparql-manifest ~a: ~d failures, ceiling ~d~%"
                           path failures ceiling))
                  (t (incf pass)
                     (when (< failures ceiling)
                       (push (list path failures ceiling) tighten))))))))
    ;; The manifests run WITH their unapproved entries, booked by name.
    (dolist (entry *manifest-unapproved-ceilings*)
      (destructuring-bind (path . booked) entry
        (let* ((results (handler-case (run-manifest path :verbose nil :only-approved nil)
                          (error (c)
                            (format t "~&  FAIL sparql-manifest ~a (with unapproved): MANIFEST ERROR ~a~%"
                                    path c)
                            :error)))
               (failing (and (listp results)
                             (loop for r in results
                                   unless (test-result-pass-p r) collect (getf r :id))))
               (unbooked (set-difference failing booked :test #'equal))
               (passing (set-difference booked failing :test #'equal)))
          (when (listp results)
            (observe-manifest-results case-observer (format nil "~a (with unapproved)" path) results)
            (incf total-run (length results))
            (incf total-pass (count-if #'test-result-pass-p results))
            (incf ordered (count-if (lambda (r) (getf r :ordered)) results)))
          (cond ((or (eq results :error) unbooked)
                 (incf fail)
                 (dolist (id unbooked)
                   (format t "~&  FAIL sparql-manifest ~a (with unapproved): ~a fails, not booked~%"
                           path id)))
                (t (incf pass)
                   (dolist (id passing)
                     (format t "~&  sparql-manifest improved: ~a (with unapproved): ~a passes, booked to fail — TIGHTEN~%"
                             path id)))))))
    ;; One check more: READ-MANIFEST reads the mf:entries list, in its
    ;; order (internal record of 2026-11-23) — optional-filter's, which leaves
    ;; dawg-optional-filter-005-simplified out though the file describes it.
    (let ((want '("OPTIONAL-FILTER" "OPTIONAL - Outer FILTER"
                  "OPTIONAL - Outer FILTER with BOUND"
                  "OPTIONAL - Inner FILTER with negative EBV for outer variables"
                  "dawg-optional-filter-005-not-simplified"))
          (got (handler-case
                   (mapcar (lambda (e) (getf e :id))
                           (read-manifest (test-path "sparql/sparql10/optional-filter/manifest.ttl")
                                          :only-approved nil))
                 (error (c) (list :error (princ-to-string c))))))
      (cond ((equal got want) (incf pass))
            (t (incf fail)
               (format t "~&  FAIL sparql-manifest entries list: optional-filter reads ~s, its mf:entries ~s~%"
                       got want))))
    ;; And one: the cases whose expected result marks its order relevant
    ;; (rs:index) are judged in order (internal record of 2026-11-28) — *MANIFEST-ORDERED-CASES*
    ;; of them; none when the driver judges every result as a multiset.
    (cond ((= ordered *manifest-ordered-cases*) (incf pass))
          (t (incf fail)
             (format t "~&  FAIL sparql-manifest order: ~d cases judged in order, ~d expected (*MANIFEST-ORDERED-CASES*)~%"
                     ordered *manifest-ordered-cases*)))
    ;; And one: every listed member has a type READ-MANIFEST dispatches on
    ;; (internal record of 2026-11-24) — a listed test of another type never runs.
    (let ((undispatched (undispatched-ceiling-members)))
      (cond ((null undispatched) (incf pass))
            (t (incf fail)
               (dolist (u undispatched)
                 (format t "~&  FAIL sparql-manifest entries list: ~a is listed, of no type READ-MANIFEST dispatches~%"
                         u)))))
    ;; And one: :rdf and :rdfs are each their own closure, rdfD2 in both
    ;; (internal record of 2026-12-08, decision of 2026-12-08) — ENTAILMENT-CLOSURE-FINDINGS.
    (let ((findings (entailment-closure-findings)))
      (cond ((null findings) (incf pass))
            (t (incf fail)
               (dolist (f findings)
                 (format t "~&  FAIL sparql-manifest entailment: ~a~%" f)))))
    (when verbose
      (format t "~&  sparql-manifests: ~d tests run, ~d passed, ~d failed across ~d manifests~%"
              total-run total-pass (- total-run total-pass)
              (+ (length *manifest-ceilings*) (length *manifest-unapproved-ceilings*))))
    (dolist (t3 (nreverse tighten))
      (format t "~&  sparql-manifest improved: ~a is ~d, ceiling ~d — TIGHTEN~%"
              (first t3) (second t3) (third t3)))
    (values pass fail)))
