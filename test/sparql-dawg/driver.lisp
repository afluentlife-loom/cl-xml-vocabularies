;;;; driver.lisp — runs curated DAWG entries against the v0.1
;;;; SPARQL evaluator and reports pass/fail/error counts.

(in-package #:cl-xml-vocabularies/sparql-dawg)

(defvar *rdf-tests-root*
  (corpus-cache:corpus-root :rdf-tests)
  "Root path of the cloned W3C rdf-tests repository. Convention
   matches the qt3tests / xslt30-test setup: clone the corpus as
   `test/rdf-tests/` inside the project; gitignored. To rebase
   elsewhere, rebind this variable before running the harness.")

(defun test-path (relative)
  (merge-pathnames relative *rdf-tests-root*))

;;; ===================================================================
;;; Test execution
;;; ===================================================================

(defvar *graph-load-counter* 0
  "Bumped per load-data-graph call to scope each loaded graph's
   blank-node labels uniquely. Two graphs that both use `_:x` end up
   with `_:g7-x` and `_:g8-x` so SPARQL triple-pattern matches
   honour RDF's per-document bnode scoping (W3C dataset-09b /
   10b / 11 / 12b / graph-09 / 10b / 11).

   @grammar/Per-load-bnode-relabeling — v0.18.16
   SITES:
     test/sparql-dawg/driver.lisp  *graph-load-counter*    (this — qt:data path)
     test/sparql-dawg/driver.lisp  load-data-graph         (calls relabel post-parse)
     test/sparql-dawg/driver.lisp  relabel-graph-bnodes    (the per-load rewrite)
     src/sparql/eval/eval.lisp     *from-load-counter*     (FROM-loaded counterpart)
     src/sparql/eval/eval.lisp     try-load-iri-as-graph   (same rewrite, different trigger)")

(defun load-data-graph (data-path)
  "Read an RDF data file into an rdf:graph. Dispatches on file
   extension: `.ttl` → Turtle, `.rdf` → RDF/XML, `.nt` → N-Triples.

   v0.18.16: post-relabels blank-node labels with a per-load
   prefix to honour RDF's per-document bnode scoping when the same
   labels appear in default-graph and named-graph sources.

   v0.18.20: passes the file's truename as base-iri to the parsers
   so a relative IRI like `rdf:resource=\"\"` resolves to the
   document URL rather than the empty string. Required for W3C sq02
   where `<>` in sq01.rdf is the named-graph's own IRI (= file path)
   and the FILTER `?x :p ?g` needs to match `?g` against that IRI."
  (let* ((ext (pathname-type data-path))
         (base-iri (namestring (truename data-path)))
         (graph
           (cond
             ((string-equal ext "rdf")
              (rdf:read-rdfxml data-path :base-iri base-iri))
             ((string-equal ext "nt")
              (with-open-file (s data-path :direction :input :external-format :utf-8)
                (rdf:read-ntriples s)))
             (t
              (with-open-file (s data-path :direction :input :external-format :utf-8)
                (rdf:read-turtle s :base-iri base-iri))))))
    (relabel-graph-bnodes graph (format nil "g~D-" (incf *graph-load-counter*)))))

(defun load-data-dataset (data-path)
  "DATA-PATH read as a default graph and named graphs: (values GRAPH
   NAMED), NAMED an alist (iri . graph). A `.trig' file is TriG
   (RDF:READ-TRIG), its blank nodes relabelled with one prefix for the
   whole document; any other file is LOAD-DATA-GRAPH's, with no named
   graph. Until internal record of 2026-12-07 a `.trig' file was read as Turtle, and its
   GRAPH blocks refused (sparql12 eval-triple-terms data-4.trig,
   data-6.trig, update-result-*.trig)."
  (cond
    ((string-equal (pathname-type data-path) "trig")
     (let* ((ds (with-open-file (s data-path :direction :input :external-format :utf-8)
                  (rdf:read-trig s :base-iri (namestring (truename data-path)))))
            (prefix (format nil "g~D-" (incf *graph-load-counter*))))
       (values (relabel-graph-bnodes (rdf:dataset-default-graph ds) prefix)
               (loop for (iri . g) in (rdf:dataset-named-graphs ds)
                     collect (cons iri (relabel-graph-bnodes g prefix))))))
    (t (values (load-data-graph data-path) nil))))

(defun relabel-graph-bnodes (graph prefix)
  "Rewrite GRAPH so every blank-node's label is prefixed with PREFIX.
   Returns a fresh graph with the same triple multiset modulo
   bnode-label substitution. Bnodes with the same label in the
   input map to the same renamed label in the output — inside an RDF 1.2
   triple term too (internal record of 2026-12-07)."
  (let ((out (rdf:make-graph))
        (cache (make-hash-table :test 'equal)))
    (labels ((re (term)
               (cond
                 ((rdf:blank-node-p term)
                  (let* ((old (rdf:blank-node-label term))
                         (new (or (gethash old cache)
                                  (setf (gethash old cache)
                                        (concatenate 'string prefix old)))))
                    (rdf:make-blank-node :label new)))
                 ((rdf:triple-p term)
                  (rdf:make-triple :subject (re (rdf:triple-subject term))
                                   :predicate (rdf:triple-predicate term)
                                   :object (re (rdf:triple-object term))))
                 (t term))))
      (rdf:do-triples (tr graph)
        (rdf:graph-add-triple out
                              (re (rdf:triple-subject tr))
                              (rdf:triple-predicate tr)
                              (re (rdf:triple-object tr)))))
    out))

(defun read-expected (expected-path)
  "Returns (values vars solutions kind ordered), ORDERED true when the
   solutions carry rs:index (internal record of 2026-11-28). Pass the result file's
   directory as base-iri so relative IRIs (e.g. `<data-g1.ttl>` for
   named-graph references) resolve consistently with how the
   manifest reader resolved its qt:graphData entries."
  (let ((base (princ-to-string
               (truename (make-pathname :defaults expected-path
                                        :name nil :type nil)))))
    (sparql:read-sparql-results expected-path :base-iri base)))

(defun read-rq-file (pathname)
  (with-open-file (s pathname :direction :input :external-format :utf-8)
    (with-output-to-string (out)
      (loop for line = (read-line s nil nil)
            while line do (write-line line out)))))

(defun solution-aware-dedup (solutions)
  "Remove duplicates from SOLUTIONS using SPARQL:SOLUTION= rather
   than CL EQUAL. Required for mf:LaxCardinality comparison because
   actual / expected alists carry their bindings in different orders
   and EQUAL is order-sensitive on alists."
  (let ((out nil))
    (dolist (s solutions (nreverse out))
      (unless (find s out :test #'sparql:solution=)
        (push s out)))))

(defun run-one-test (entry)
  "Execute one entry against the DAWG suite. Two entry shapes:

   QueryEvaluationTest:
     :id, :rq | :s-sparql, :data, :graph-data, :expected

   UpdateEvaluationTest (:kind :update):
     :id, :ru, :pre-data, :pre-graph-data, :post-data, :post-graph-data

   Positive/NegativeSyntaxTest (:kind :syntax):
     :id, :polarity (:positive | :negative), :update-shape?, :rq

   Returns a result plist with :status (:pass | :fail | :error),
   :actual-count, :expected-count, :detail, and for a query-evaluation
   test :ordered, T when its rows were judged in order
   (EXPECTED-ORDER-RELEVANT-P, internal record of 2026-11-28)."
  (cond
    ((eq (getf entry :kind) :update) (run-one-update-test entry))
    ((eq (getf entry :kind) :syntax) (run-one-syntax-test entry))
    (t (run-one-query-test entry))))

(defun run-one-syntax-test (entry)
  "Syntax test: assert parser accepts (positive) or rejects (negative)
   the query/update text. No data, no result comparison — just parse
   success/failure.

   PositiveSyntaxTest: pass iff parse-sparql completes without error.
   NegativeSyntaxTest: pass iff parse-sparql signals an error.

   Update-shape syntax tests (PositiveUpdateSyntaxTest11 /
   NegativeUpdateSyntaxTest11) parse as updates rather than queries.
   We don't currently have a separate parse-sparql-update entry; the
   parser handles both shapes via the same parse-sparql top-level."
  (let* ((rq-path (test-path (getf entry :rq)))
         (polarity (getf entry :polarity))
         (rq (read-rq-file rq-path))
         (refusal nil)
         (parsed-ok
           (handler-case (progn (sparql:parse-sparql rq) t)
             (sparql:sparql-syntax-error (c) (setf refusal c) nil)
             (error (c) (setf refusal c) nil)))
         (ok (cond
               ((eq polarity :positive) parsed-ok)
               ((eq polarity :negative) (not parsed-ok)))))
    ;; a positive test the parser refused keeps the refusal, whose code
    ;; the case register books (internal record of 2026-12-01, decision of 2026-11-29)
    (list* :id (getf entry :id)
           :status (if ok :pass :fail)
           (and (not ok) refusal (list :condition refusal)))))

(defun run-one-update-test (entry)
  "Run a SPARQL Update test: build the pre-state dataset (default
   graph + any named graphs), parse and apply the .ru update,
   build the expected post-state, and compare via graph-isomorphism
   on each graph slot (default + each named)."
  (handler-case
      (let* ((ru-path (test-path (getf entry :ru)))
             (pre-data-path (and (getf entry :pre-data)
                                 (test-path (getf entry :pre-data))))
             (post-data-path (and (getf entry :post-data)
                                  (test-path (getf entry :post-data))))
             ;; a TriG ut:data brings named graphs of its own (internal record of 2026-12-07)
             (pre (if pre-data-path
                      (multiple-value-list (load-data-dataset pre-data-path))
                      (list (rdf:make-graph) nil)))
             (post (if post-data-path
                       (multiple-value-list (load-data-dataset post-data-path))
                       (list (rdf:make-graph) nil)))
             (default-graph (first pre))
             (pre-named (append (second pre)
                                (load-named-graphs (getf entry :pre-graph-data))))
             (post-named (append (second post)
                                 (load-named-graphs (getf entry :post-graph-data))))
             (dataset (rdf:make-dataset :default-graph default-graph
                                        :named-graphs pre-named))
             (q (sparql:parse-sparql (read-rq-file ru-path))))
        (sparql:eval-s-sparql q :dataset dataset)
        (let* ((expected-default (first post))
               (default-ok (graphs-equal-p
                            (rdf:dataset-default-graph dataset)
                            expected-default))
               (named-ok (named-graphs-equal-p
                          ;; a TriG expectation cannot write an empty graph,
                          ;; so an emptied one is not held against it
                          ;; (sparql12 eval-triple-terms update-2; internal record of 2026-12-07)
                          (if (and post-data-path
                                   (string-equal (pathname-type post-data-path) "trig"))
                              (remove-if (lambda (cell) (rdf:graph-empty-p (cdr cell)))
                                         (rdf:dataset-named-graphs dataset))
                              (rdf:dataset-named-graphs dataset))
                          post-named)))
          (list* :id (getf entry :id)
                 :status (if (and default-ok named-ok) :pass :fail)
                 :actual-count (rdf:graph-size
                                (rdf:dataset-default-graph dataset))
                 :expected-count (rdf:graph-size expected-default)
                 ;; the wrong post-state, digested for the case register
                 ;; (internal record of 2026-12-01): the default graph and the named ones
                 (and (not (and default-ok named-ok))
                      (list :wrong (cons (rdf:dataset-default-graph dataset)
                                         (rdf:dataset-named-graphs dataset)))))))
    (error (c)
      (list :id (getf entry :id)
            :status :error
            :detail (princ-to-string c)
            :condition c))))

(defun load-named-graphs (graph-data-spec)
  "Convert a list of (:iri label :path relative-path) entries into
   an alist (iri-string . graph) for rdf:make-dataset."
  (loop for spec in graph-data-spec
        for iri = (getf spec :iri)
        for path = (test-path (getf spec :path))
        when (and iri path)
        collect (cons iri (load-data-graph path))))

(defun named-graphs-equal-p (actual-named expected-named)
  "Compare two named-graph alists. Each graph compared via
   graphs-equal-p; the IRI sets must match exactly."
  (and (= (length actual-named) (length expected-named))
       (every (lambda (entry)
                (let ((other (cdr (assoc (car entry) expected-named
                                         :test #'string=))))
                  (and other (graphs-equal-p (cdr entry) other))))
              actual-named)))

(defun pick-supported-regime (regimes)
  "Given REGIMES — a list of regime keywords accepted by a test —
   return the strongest one we implement. Preference order:
     :rdfs > :rdf > :simple (default)
   :d, :owl-direct, :owl-rdf-based, :rif are not implemented and
   are ignored; if the test's only regimes are unimplemented, we
   fall back to :simple (which will usually fail-match, but lets
   the test contribute to the overall picture).

   v0.18.28 — see docs/patterns/strict-mode-toggle.md for the
   boundary-binding shape this slots into."
  (cond
    ((member :rdfs regimes)   :rdfs)
    ((member :rdf  regimes)   :rdf)
    (t :simple)))

(defun expected-order-relevant-p (entry ordered)
  "True when ENTRY's results are judged in ORDER: ORDERED is READ-EXPECTED's
   fourth value, T when the expected result set's solutions carry rs:index.
   That is the W3C SPARQL test suite's own rule. Its README (DAWG: Test case
   structure, Query-Evaluation Tests) passes a test when the result graph
   `is equivalent [RDF-CONCEPTS] to the graph named in the result (after
   encoding in the DAWG result set vocabulary, if necessary)', and that
   vocabulary's rs:index is `only to be used when order of solutions is
   relevant for passing the test'. So an ORDER BY alone does not make order
   relevant (sparql11/subquery's sq11 and property-path's pp14 order, and
   their .srx results carry no mark), and an .srx or .srj result never
   does. Until
   internal record of 2026-11-28 (decision of 2026-11-28) every result was judged as a multiset, so
   internal record of 2026-11-27's ORDER BY defect passed the four sort cases it broke. ENTRY
   is unused by the rule; it is here for the instrument arm that widens the
   rule to every ORDER BY query, to list what that reading would move."
  (declare (ignore entry))
  ordered)

(defun run-one-query-test (entry)
  "Original query-evaluation runner; see run-one-test for entry shape."
  (handler-case
      (let* ((exp-path (test-path (getf entry :expected)))
             ;; a TriG qt:data brings named graphs of its own (internal record of 2026-12-07)
             (loaded (if (getf entry :data)
                         (multiple-value-list
                          (load-data-dataset (test-path (getf entry :data))))
                         (list (rdf:make-graph) nil)))
             (default-graph (first loaded))
             ;; Build dataset: default-graph from :data, plus one
             ;; named graph per :graph-data entry. The IRI of each
             ;; named graph is the file's full IRI (the manifest's
             ;; qt:graphData target). v0.7 driver thus supports both
             ;; default-only queries and named-graph queries.
             (named-graphs
               (append
                (second loaded)
                (loop for gd in (getf entry :graph-data)
                      for path = (test-path (getf gd :path))
                      collect (cons (getf gd :iri)
                                    (load-data-graph path)))))
             (dataset (rdf:make-dataset
                       :default-graph default-graph
                       :named-graphs named-graphs))
             ;; v0.14: pass the test's base IRI to the parser so that
             ;; relative IRIs in the query (FROM <ng-01.ttl>, GRAPH
             ;; <ng-01.ttl>) resolve to the SAME absolute IRI the
             ;; manifest loader used when keying named graphs in the
             ;; dataset. Without this, the FROM clause's iri doesn't
             ;; match the dataset's named-graph keys and the temp
             ;; view is empty.
             (rq-path (and (getf entry :rq)
                           (test-path (getf entry :rq))))
             ;; v0.14: base-iri matches the manifest loader's
             ;; convention — bare absolute path, NO `file://` prefix
             ;; (the manifest loader strips it; named-graph keys in
             ;; the dataset are stored without the prefix).
             (rq-base (and rq-path
                           (namestring (truename
                                         (make-pathname
                                          :defaults rq-path
                                          :name nil :type nil)))))
             (q (cond
                  ((getf entry :s-sparql))
                  ((getf entry :rq)
                   (sparql:parse-sparql
                    (read-rq-file rq-path)
                    :base-iri rq-base))
                  (t (error "test entry has neither :s-sparql nor :rq"))))
             ;; v0.18.28: pick the strongest entailment regime we
             ;; support for this test. NIL → :simple (default). If
             ;; the test requires only regimes we don't support (e.g.
             ;; OWL-Direct-only), we still try with :simple — which
             ;; usually fails, but lets us see partial-credit results
             ;; rather than skipping entirely.
             (regime (pick-supported-regime
                      (getf entry :entailment-regimes)))
             (actual (let ((sparql::*sparql-entailment-regime* regime))
                       (sparql:eval-s-sparql q :dataset dataset)))
             (construct? (rdf:graph-p actual)))
        (cond
          ;; CONSTRUCT result is a graph — compare against the
          ;; expected graph parsed as Turtle.
          (construct?
           (let* ((expected-graph
                    (with-open-file (s exp-path :direction :input
                                                :external-format :utf-8)
                      (rdf:read-turtle s)))
                  (ok (graphs-equal-p actual expected-graph)))
             (list* :id (getf entry :id)
                    :status (if ok :pass :fail)
                    :actual-count (rdf:graph-size actual)
                    :expected-count (rdf:graph-size expected-graph)
                    ;; the wrong graph, for the case register (internal record of 2026-12-01)
                    (and (not ok) (list :wrong actual)))))
          (t
           (multiple-value-bind (exp-vars expected kind ordered)
               (read-expected exp-path)
             (declare (ignore exp-vars))
             (let* ((ask? (eq kind :ask))
                    (lax? (eq (getf entry :cardinality) :lax))
                    (in-order? (and (not ask?) (expected-order-relevant-p entry ordered)))
                    (ok (cond
                          (ask? (eq (and actual t) (and expected t)))
                          (lax?
                           ;; v0.18.11: mf:LaxCardinality — compare as
                           ;; sets, not multisets. REDUCED chooses
                           ;; freely whether to dedup, so either count
                           ;; conforms. Dedup via solution-aware match
                           ;; (alist key order differs between actual
                           ;; and expected; CL equal won't merge).
                           (sparql:solutions=
                            (solution-aware-dedup actual)
                            (solution-aware-dedup expected)))
                          ;; internal record of 2026-11-28: the expected result marks its
                          ;; order relevant (EXPECTED-ORDER-RELEVANT-P)
                          (in-order? (sparql:solutions-in-order= actual expected))
                          (t (sparql:solutions= actual expected)))))
               (list :id (getf entry :id)
                     :status (if ok :pass :fail)
                     :ordered in-order?
                     :actual-count (cond (ask? (if actual 1 0))
                                         (t (length actual)))
                     :expected-count (cond (ask? (if expected 1 0))
                                           (t (length expected)))
                     :actual (and (not ok) (not ask?) actual)
                     :expected (and (not ok) (not ask?) expected)
                     ;; the wrong answer, for the case register
                     ;; (internal record of 2026-12-01): the solutions (:NO-SOLUTIONS for
                     ;; none, an answer too), or ASK's boolean
                     :wrong (and (not ok) (if ask? (if actual :true :false) (or actual :no-solutions)))))))))
    (error (c)
      (list :id (getf entry :id)
            :status :error
            :detail (princ-to-string c)
            :condition c))))

(defun test-result-pass-p (r) (eq (getf r :status) :pass))

(defun dawg-value-rendering (value)
  "A failing case's wrong VALUE (a result's :WRONG) as the text the case
   register digests (internal record of 2026-12-01, decision of 2026-11-29; the harness's
   CASE-VALUE-DIGEST): a graph as its N-Triples lines, sorted; an update's
   post-state, (DEFAULT . NAMED), its default graph then each named graph
   by name; ASK's boolean as `true' or `false'; :NO-SOLUTIONS as `no
   solutions'; solutions in the order the
   engine gave them, each binding `?VAR=TERM' with its terms in N-Triples,
   the bindings sorted by variable. Blank nodes are written `_:' alone:
   their labels are the engine's counter, not the answer."
  (labels ((term (x)
             (cl-ppcre:regex-replace-all
              "_:[^ >\"]+"
              (handler-case (with-output-to-string (s) (rdf::emit-term x s))
                (error () (let ((*print-pretty* nil)) (prin1-to-string x))))
              "_:"))
           (graph (g)
             (format nil "~{~a~%~}"
                     (sort (mapcar (lambda (line) (cl-ppcre:regex-replace-all "_:[^ >\"]+" line "_:"))
                                   (remove "" (uiop:split-string (rdf:write-ntriples-to-string g)
                                                                 :separator '(#\Newline))
                                           :test #'string=))
                           #'string<)))
           (binding (b)
             (if (consp b)
                 (format nil "?~a=~a" (car b) (term (cdr b)))
                 (term b))))
    (cond ((rdf:graph-p value) (graph value))
          ((and (consp value) (rdf:graph-p (car value)))
           (with-output-to-string (s)
             (write-string (graph (car value)) s)
             (loop for (name . g) in (sort (copy-list (cdr value)) #'string< :key (lambda (e) (princ-to-string (car e))))
                   do (format s "GRAPH ~a~%~a" name (graph g)))))
          ((eq value :true) "true")
          ((eq value :false) "false")
          ((eq value :no-solutions) "no solutions")
          ((listp value)
           (format nil "~{~a~%~}"
                   (mapcar (lambda (solution)
                             (if (listp solution)
                                 (format nil "~{~a~^ ~}" (sort (mapcar #'binding solution) #'string<))
                                 (term solution)))
                           value)))
          (t (let ((*print-pretty* nil)) (prin1-to-string value))))))

;;; ===================================================================
;;; Graph-isomorphism comparison for CONSTRUCT results
;;; ===================================================================
;;;
;;; Per SPARQL §16.2 + RDF graph isomorphism: two graphs are equal
;;; iff there's a bijection between their blank-node label-sets that
;;; makes them triple-multiset equal. v0.4 uses a brute-force
;;; permutation enumeration (adequate for DAWG-shaped tests where
;;; bnode counts are small). Same approach as solution-compare's
;;; bnode-bijection — when this needs to scale, swap for the
;;; canonical-labelling algorithm in RDF Dataset Canonicalization.

(defparameter +graph-iso-bnode-cap+ 9
  "Above this bnode count, fall back to a signature-bucketed pairing
   instead of full O(n!) permutation enumeration. Adequate for DAWG-
   shaped tests; replace with canonical labelling when this scales
   to real graphs.

   Bumped 6→9 to cover RDF turtle-eval-lists-05 (9 bnodes from nested
   collections); 9! = 362880 is still cheap for one-off graph compare.")

(defun graphs-equal-p (a b)
  "True iff graphs A and B are isomorphic."
  (cond
    ((not (= (rdf:graph-size a) (rdf:graph-size b))) nil)
    ((zerop (rdf:graph-size a)) t)
    (t
     (let ((a-bnodes (collect-graph-bnodes a))
           (b-bnodes (collect-graph-bnodes b)))
       (cond
         ((not (= (length a-bnodes) (length b-bnodes))) nil)
         ((null a-bnodes) (graph-triple-multisets-equal-p a b nil))
         ((<= (length a-bnodes) +graph-iso-bnode-cap+)
          (some (lambda (perm)
                  (graph-triple-multisets-equal-p
                   a b (mapcar #'cons a-bnodes perm)))
                (graph-permutations b-bnodes)))
         (t (graphs-equal-by-signature-p a b a-bnodes b-bnodes)))))))

(defun graphs-equal-by-signature-p (a b a-bnodes b-bnodes)
  "Bucketed pairing via iterative Hopcroft-style refinement.

   v0.18.19: a single-hop signature isn't enough to discriminate
   bnodes whose immediate-neighbour signatures collide but whose
   second-hop neighbourhoods differ (W3C dawg-construct-reification-1
   / -2: two source bnodes with identical incoming-edge profiles but
   each connected to a *distinct* sub-graph of literals further out).
   The fix is to refine: each round, expand a bnode's signature to
   include the *current* signature of its bnode neighbours. Iterate
   until no bucket splits. After convergence, within-bucket
   permutation is enough — the algorithm has separated every pair of
   bnodes that the graph structurally distinguishes.

   ALIGNMENT NOTE: the bucket-pair iterator produces (a-flat, b-perm)
   in bucket-traversal order, NOT in the caller's original a-bnodes
   order. We rebuild the canonical a-order alongside each b-perm so
   the bnode-map alist actually corresponds positionally. (Pre-v0.18.19
   the caller's `(mapcar #'cons a-bnodes perm)` paired by position
   in the original a-bnodes order, which mismatched the bucket-
   traversal order of b — silent positional misalignment, equivalent
   to randomly scrambling the bnode bijection.)"
  (declare (ignore a-bnodes b-bnodes))
  (let ((a-buckets (refine-bnode-buckets a (collect-graph-bnodes a)))
        (b-buckets (refine-bnode-buckets b (collect-graph-bnodes b))))
    (and (= (length a-buckets) (length b-buckets))
         (every (lambda (a-bucket)
                  (let ((sig (car a-bucket)))
                    (let ((b-bucket (assoc sig b-buckets :test #'equal)))
                      (and b-bucket
                           (= (length (cdr a-bucket))
                              (length (cdr b-bucket)))))))
                a-buckets)
         (let* ((a-flat (loop for bucket in a-buckets
                              nconc (copy-list (cdr bucket)))))
           (some (lambda (b-perm)
                   (graph-triple-multisets-equal-p
                    a b (mapcar #'cons a-flat b-perm)))
                 (bucketed-permutations a-buckets b-buckets))))))

(defun refine-bnode-buckets (graph bnode-labels)
  "Run iterative signature refinement to convergence; return the
   final alist (signature . (bnode-label ...)).

   Round 0: one-hop signature — list of (slot, predicate,
   partner-key) edges where bnode partners are marked :BNODE-OTHER
   (un-discriminating).
   Round k: signature uses the round-(k-1) signature of each bnode
   partner instead of :BNODE-OTHER. Bnodes that started equivalent
   but whose neighbourhoods are structurally distinct get separated
   over successive rounds. Stop when the partition is stable.

   Signature is a CL value (sorted list of edges); two bnodes share
   a bucket iff their signatures are EQUAL. Bucket identity is
   carried by the signature itself, so cross-graph matching is
   automatic — same structural neighbourhood ⇒ same signature."
  (let ((labels bnode-labels)
        (sigs (make-hash-table :test 'equal)))
    ;; Round 0: initial signatures with un-discriminating partner keys.
    (dolist (label labels)
      (setf (gethash label sigs)
            (bnode-edge-signature graph label
                                  (lambda (other-label)
                                    (declare (ignore other-label))
                                    :bnode-other))))
    ;; Refine until stable.
    (let ((prev-count -1))
      (loop
        (let ((bucket-count (length (group-labels-by-sigs labels sigs))))
          (when (= bucket-count prev-count) (return))
          (setf prev-count bucket-count))
        ;; Refinement round: each bnode's new signature uses the
        ;; PRIOR signatures of its bnode partners. Compute into a
        ;; fresh hash to avoid in-place reading-then-writing.
        (let ((new-sigs (make-hash-table :test 'equal)))
          (dolist (label labels)
            (setf (gethash label new-sigs)
                  (bnode-edge-signature
                   graph label
                   (lambda (other-label)
                     (or (gethash other-label sigs) :bnode-other)))))
          (setf sigs new-sigs))))
    (group-labels-by-sigs labels sigs)))

(defun group-labels-by-sigs (labels sig-table)
  "Build alist (signature . (label ...)) from LABELS and SIG-TABLE.
   Same shape as the pre-refinement group-bnodes-by-signature."
  (let ((out nil))
    (dolist (label labels)
      (let* ((sig (gethash label sig-table))
             (cell (assoc sig out :test #'equal)))
        (cond
          (cell (push label (cdr cell)))
          (t (push (cons sig (list label)) out)))))
    out))

;; Retain the original single-hop signature function — useful as a
;; refinement primitive and called by the now-archived
;; group-bnodes-by-signature for backward compatibility.
(defun group-bnodes-by-signature (graph bnode-labels)
  "Returns alist (signature . (label1 label2 ...)). One-hop only —
   prefer refine-bnode-buckets for iso checks."
  (let ((sigs nil))
    (dolist (label bnode-labels)
      (let ((sig (bnode-signature graph label)))
        (let ((cell (assoc sig sigs :test #'equal)))
          (cond
            (cell (push label (cdr cell)))
            (t (push (cons sig (list label)) sigs))))))
    sigs))

(defun bnode-signature (graph bnode-label)
  "Sorted multiset of (slot, predicate, partner) for edges where the
   bnode appears, with bnode partners replaced by :BNODE-OTHER.
   v0.18.19: thin shim over the parameterised bnode-edge-signature."
  (bnode-edge-signature graph bnode-label
                        (lambda (_) (declare (ignore _)) :bnode-other)))

(defun bnode-edge-signature (graph bnode-label bnode-partner-key-fn)
  "Sorted multiset of (slot, predicate, partner-key) edges where
   BNODE-LABEL appears. Non-bnode partners use the structural
   term-signature-key (IRI string / literal triple). Bnode partners
   use BNODE-PARTNER-KEY-FN applied to their label — :BNODE-OTHER
   for round 0, the partner's prior-round signature for round k>0."
  (let ((edges nil))
    (rdf:do-triples (tr graph)
      (let ((subj (rdf:triple-subject tr))
            (obj  (rdf:triple-object tr)))
        (cond
          ((and (rdf:blank-node-p subj)
                (string= (rdf:blank-node-label subj) bnode-label))
           (push (list :s (rdf:triple-predicate tr)
                       (cond
                         ((rdf:blank-node-p obj)
                          (funcall bnode-partner-key-fn
                                   (rdf:blank-node-label obj)))
                         (t (term-signature-key obj))))
                 edges))
          ((and (rdf:blank-node-p obj)
                (string= (rdf:blank-node-label obj) bnode-label))
           (push (list :o (rdf:triple-predicate tr)
                       (cond
                         ((rdf:blank-node-p subj)
                          (funcall bnode-partner-key-fn
                                   (rdf:blank-node-label subj)))
                         (t (term-signature-key subj))))
                 edges)))))
    (sort edges (lambda (x y) (string< (princ-to-string x)
                                       (princ-to-string y))))))

(defun term-signature-key (term)
  (cond
    ((rdf:blank-node-p term) :bnode-other)
    ((rdf:literal-p term)
     (list :lit (rdf:literal-lexical-form term)
           (or (rdf:literal-datatype term) "")
           (or (rdf:literal-language term) "")))
    ;; an RDF 1.2 triple term: its components' keys, a blank node inside
    ;; it :BNODE-OTHER (internal record of 2026-12-07)
    ((rdf:triple-p term)
     (list :tt (term-signature-key (rdf:triple-subject term))
           (rdf:triple-predicate term)
           (term-signature-key (rdf:triple-object term))))
    (t term)))

(defun bucketed-permutations (a-buckets b-buckets)
  "Generate permutations of A's bnode order respecting buckets.
   Each A-bucket pairs with the matching-signature B-bucket;
   within a bucket, all permutations are tried."
  (let ((paired (mapcar (lambda (a-bucket)
                          (let ((b-bucket (cdr (assoc (car a-bucket) b-buckets
                                                      :test #'equal))))
                            (cons (cdr a-bucket) b-bucket)))
                        a-buckets)))
    (combine-permutations paired)))

(defun combine-permutations (paired)
  "PAIRED is a list of (a-list . b-list); produce all flat lists of
   B-elements where each A-list i'th element pairs with one of its
   B-list permutations."
  (cond
    ((null paired) (list nil))
    (t
     (loop for b-perm in (graph-permutations (cdr (first paired)))
           nconc (mapcar (lambda (rest)
                           (append b-perm rest))
                         (combine-permutations (rest paired)))))))

(defun collect-graph-bnodes (graph)
  "The labels of GRAPH's blank nodes, in a subject or object, or inside an
   RDF 1.2 triple term there at any depth (internal record of 2026-12-07)."
  (let ((seen nil))
    (labels ((walk (slot)
               (cond ((rdf:blank-node-p slot)
                      (pushnew (rdf:blank-node-label slot) seen :test #'string=))
                     ((rdf:triple-p slot)
                      (walk (rdf:triple-subject slot))
                      (walk (rdf:triple-object slot))))))
      (rdf:do-triples (tr graph)
        (walk (rdf:triple-subject tr))
        (walk (rdf:triple-object tr))))
    (nreverse seen)))

(defun graph-triple-multisets-equal-p (a b bnode-map)
  "Greedy multiset pairing of A's triples with B's under BNODE-MAP."
  (let ((b-pool nil))
    (rdf:do-triples (tr b) (push tr b-pool))
    (rdf:do-triples (tr a)
      (let ((match (find-if (lambda (br)
                              (triple-equal-under-map tr br bnode-map))
                            b-pool)))
        (unless match (return-from graph-triple-multisets-equal-p nil))
        (setf b-pool (remove match b-pool :count 1))))
    (null b-pool)))

(defun triple-equal-under-map (a b bnode-map)
  (and (term-equal-under-bnode-map (rdf:triple-subject a) (rdf:triple-subject b) bnode-map)
       (term-equal-under-bnode-map (rdf:triple-predicate a) (rdf:triple-predicate b) bnode-map)
       (term-equal-under-bnode-map (rdf:triple-object a) (rdf:triple-object b) bnode-map)))

(defun term-equal-under-bnode-map (a b bnode-map)
  "A and B equal once A's blank nodes are renamed by BNODE-MAP — inside an
   RDF 1.2 triple term too, component by component (internal record of 2026-12-07)."
  (cond
    ((and (rdf:blank-node-p a) (rdf:blank-node-p b))
     (let ((mapped (cdr (assoc (rdf:blank-node-label a) bnode-map
                               :test #'string=))))
       (cond
         (mapped (string= mapped (rdf:blank-node-label b)))
         (t (string= (rdf:blank-node-label a) (rdf:blank-node-label b))))))
    ((and (rdf:triple-p a) (rdf:triple-p b))
     (triple-equal-under-map a b bnode-map))
    (t (rdf:term= a b))))

(defun graph-permutations (list)
  (if (null list)
      (list nil)
      (loop for x in list
            nconc (mapcar (lambda (p) (cons x p))
                          (graph-permutations (remove x list :count 1))))))

(defun summarise (results)
  (let ((pass 0) (fail 0) (errs 0))
    (dolist (r results)
      (case (getf r :status)
        (:pass (incf pass))
        (:fail (incf fail))
        (:error (incf errs))))
    (values pass fail errs)))

(defun show-binding (binding)
  (format nil "~A=~A"
          (car binding)
          (let ((v (cdr binding)))
            (cond
              ((rdf:literal-p v)
               (format nil "\"~A\"~@[^^~A~]~@[@~A~]"
                       (rdf:literal-lexical-form v)
                       (let ((dt (rdf:literal-datatype v)))
                         (and dt
                              (not (string= dt "http://www.w3.org/2001/XMLSchema#string"))
                              dt))
                       (rdf:literal-language v)))
              ((rdf:blank-node-p v)
               (format nil "_:~A" (rdf:blank-node-label v)))
              (t v)))))

(defun show-solution (sol)
  (format nil "{~{~A~^, ~}}"
          (mapcar #'show-binding sol)))

;; Proclaimed here, DEFINED in curated.lisp (which loads after this file):
;; RUN-CURATED's default argument reads it, and a reader compiled before
;; the proclamation is an undefined-variable warning the cold-compile
;; guard fails on. The value — the curated list itself — stays with the
;; entries.
(defvar *curated-tests*)

(defun run-curated (&key (tests *curated-tests*) (verbose t))
  "Run the curated DAWG subset and print a summary."
  (let ((results (mapcar #'run-one-test tests)))
    (when verbose
      (dolist (r results)
        (format t "~&~A ~A"
                (case (getf r :status)
                  (:pass "PASS")
                  (:fail "FAIL")
                  (:error "ERR "))
                (getf r :id))
        (case (getf r :status)
          (:fail
           (format t "  expected ~D got ~D~%"
                   (getf r :expected-count)
                   (getf r :actual-count))
           (when (getf r :expected)
             (format t "    expected:~%")
             (dolist (s (getf r :expected))
               (format t "      ~A~%" (show-solution s))))
           (when (getf r :actual)
             (format t "    actual:~%")
             (dolist (s (getf r :actual))
               (format t "      ~A~%" (show-solution s)))))
          (:error
           (format t "  ~A~%" (getf r :detail)))
          (:pass
           (format t " (~D)~%" (getf r :actual-count))))))
    (multiple-value-bind (pass fail errs) (summarise results)
      (format t "~%~D pass / ~D fail / ~D error  (of ~D)~%"
              pass fail errs (length results)))
    results))
