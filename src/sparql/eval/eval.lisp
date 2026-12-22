;;;; eval.lisp — SPARQL v0.1 evaluator: SPARQL 1.1 §18, the definition of SPARQL
;;;; (an undeclared § or @grammar/ anchor here is SPARQL 1.1's).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Architecture
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; EVAL-S-SPARQL is the public entry. Dispatch on form head:
;;;;
;;;;   :select  → eval-select-query
;;;;   anything else → SPARQL-ERROR (only SELECT in v0.1)
;;;;
;;;; A SELECT query evaluates as:
;;;;   1. Walk WHERE group pattern, accumulating a list of solutions
;;;;      (alists of VAR-NAME → TERM).
;;;;   2. Project — keep only the variables in :variables, or all if
;;;;      :variables is :all.
;;;;   3. DISTINCT — dedupe.
;;;;   4. OFFSET / LIMIT — slice.
;;;;
;;;; Group-pattern evaluation: process clauses left-to-right,
;;;; threading a list of solutions. Initial state = ((empty)) — one
;;;; solution with no bindings.
;;;;
;;;;   :bgp      — for each existing solution, find triple-pattern
;;;;               matches that extend it consistently; flatmap.
;;;;   :filter   — keep only solutions where predicate is truthy.
;;;;   :optional — for each existing solution, try to extend via
;;;;               inner pattern; if matches, fan out; if no matches,
;;;;               keep solution unchanged (left-outer-join).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; BGP matching mechanics
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; For one triple pattern (S P O) and a starting solution σ:
;;;;
;;;;   1. SUBSTITUTE — replace any (:var X) in (S P O) with σ(X) if
;;;;      X is bound in σ. Now we have a partly-grounded pattern.
;;;;   2. MATCH — call rdf:graph-match with subject/predicate/object
;;;;      kwargs set to ground terms (or NIL for still-unbound
;;;;      variables — graph-match's NIL-as-wildcard semantics).
;;;;   3. EXTEND — for each matching triple, build a new solution
;;;;      σ' = σ ∪ {X→term for each unbound variable X in (S P O)}.
;;;;
;;;; This is the standard BGP-via-indexed-store algorithm. Phase 2's
;;;; SPO/POS/OSP indexes give O(1) bucket lookup per pattern; the
;;;; conjunctive join is O(|σ| × |bucket|) per pattern. For v0.1
;;;; we use naive nested-loop joins; query optimisation (selectivity-
;;;; ordered patterns, hash joins) is a v0.2+ concern.

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; IR extensions registered with the XPath evaluator
;;; ===================================================================
;;;
;;; SPARQL expressions evaluate by lowering to XPath IR (see
;;; parser/main.lisp, rewrite-xpath-ir-for-sparql/structural). Nearly
;;; everything lowers onto core XPath: builtins become
;;; (:qfunc "sparql" ...) calls, and SPARQL's IF becomes core :if
;;; because XPath's if-then-else already evaluates only the branch it
;;; selects.
;;;
;;; COALESCE (§17.4.2.2) is the residue with no core equivalent: it
;;; returns the first argument that evaluates without error and is not
;;; unbound, so each argument is evaluated under error absorption.
;;; That is not expressible as a function call, whose arguments
;;; evaluate eagerly and whose errors propagate.
;;;
;;; So it registers as an IR extension. It previously lived as a
;;; :sparql-coalesce arm inside eval-xpath-ir — a consumer's head in
;;; the core XPath dispatch, which the compilability assay flagged
;;; because a compiler back end reading the core IR would have had to
;;; know about SPARQL.

(eval:register-ir-extension
 :sparql-coalesce
 (lambda (ir env)
   (loop for arg in (rest ir)
         for v = (handler-case (eval:eval-xpath-ir arg env)
                   (error () :sparql-error))
         unless (or (null v) (eq v :sparql-error))
         return v)))

;;; ===================================================================
;;; Public entry point
;;; ===================================================================

(defvar *current-graph* nil
  "The currently-active graph for BGP / path matching. Bound by
   the GRAPH clause to a named graph in the dataset; otherwise
   defaults to the dataset's default graph for the duration of a
   query.")

(defvar *exists-memo* nil
  "During one query's evaluation (EVAL-S-SPARQL binds it), an EQ hash table
   from an EXISTS group pattern to its solutions, indexed — see
   EXISTS-HOLDS-P, which evaluated the same inner pattern afresh for every
   outer solution (2026-10-22, afl-tog T5: a NOT EXISTS over 900 test sets
   and 110,000 outcomes took 261 s). NIL outside a query: no memo.")

(defun eval-s-sparql (form &key graph dataset environment)
  "Evaluate s-sparql FORM. Accepts either:
     :graph    — a single rdf:graph (treated as default-graph of an
                 ad-hoc dataset with no named graphs; this is the
                 v0.6 backward-compatible call)
     :dataset  — a full rdf:dataset for queries that use named graphs

   Returns: list of solution-mappings (SELECT), boolean (ASK),
   rdf:graph (CONSTRUCT / DESCRIBE).

   An engine door (internal record of 2026-12-17): outside every engine scope it enters one, so
   the host's quota arms its meter here — its deadline and its ledger, which
   a join asks before it builds (HASH-JOIN, EVAL-VALUES) — and a control
   stack exhausted inside is raised again as an ERROR carrying XPDY0130
   (DOM:CALL-CONVERTING-STACK-EXHAUSTION)."
  (declare (ignorable environment))
  (cl-xml-vocabularies/dom:enter-engine-scope
   eval-s-sparql (eval-s-sparql form :graph graph :dataset dataset :environment environment))
  (let ((ds (cond
              (dataset dataset)
              (graph (rdf:make-dataset :default-graph graph))
              (t (rdf:make-dataset)))))
    (let ((*current-graph* (rdf:dataset-default-graph ds))
          ;; EXISTS memo for a query, never for an update: an update's
          ;; operations change the graph between them (2026-10-22)
          (*exists-memo* (if (update-form-p form) nil (make-hash-table :test 'eq)))
          ;; BNODE(label)'s table, the query's own: another query's
          ;; BNODE("x") is another blank node (internal record of 2026-11-24, decision of 2026-11-24)
          (*bnode-named-cache* (make-hash-table :test 'equal)))
      (cond
        ((select-form-p form) (eval-select-query form ds))
        ((ask-form-p form) (eval-ask-query form ds))
        ((construct-form-p form) (eval-construct-query form ds))
        ((describe-form-p form) (eval-describe-query form ds))
        ((update-form-p form) (eval-update form ds))
        (t (error 'sparql-internal-error
                  :message (format nil "unsupported query form: ~S"
                                   (and (consp form) (car form)))))))))

(defun update-form-p (form)
  "True iff FORM is one of the SPARQL Update query forms."
  (and (consp form)
       (member (car form) '(:insert-data :delete-data :delete-where
                            :modify :update-sequence
                            :with :clear :drop :create
                            :copy :move :add :load-update))))

;;; ===================================================================
;;; SELECT query
;;; ===================================================================

;;; ===================================================================
;;; Entailment regime — Strict-Mode Toggle pattern (v0.18.28)
;;; ===================================================================
;;;
;;; SPARQL §13 lets queries run under an entailment regime — RDFS,
;;; D-entailment, OWL, etc. — where BGPs match against the closure
;;; of the data, not just asserted triples. We model it as a
;;; dynamic-var toggle bound at the query-eval boundary, read at the
;;; leaf that prepares the dataset for matching.
;;;
;;; Defaults to :simple (no entailment) — simple-entailment is the
;;; "no inferred triples" baseline and is what every existing SPARQL
;;; test expects unless explicitly tagged otherwise. The harness
;;; binds the var to :rdfs (etc.) when a test's sd:entailmentRegime
;;; annotation includes one we support.

(defvar *sparql-entailment-regime* :simple
  "Selects the entailment regime under which BGPs are evaluated.
     :simple   — asserted triples only (default)
     :rdf      — RDF entailment: rule rdfD2 alone, its own closure
                 (RDF-SATURATED-COPY; internal record of 2026-12-08, decision of 2026-12-08)
     :rdfs     — RDFS entailment (subClassOf/subPropertyOf/domain/range,
                 and rdfD2)
     :owl-rl   — OWL 2 RL entailment (subsumes RDFS; adds
                 SymmetricProperty + inverseOf in v0.18.29 / Phase 2.1;
                 more rules in follow-on phases per
                 design_codebase_ontology.md)
   Bound at the query-eval boundary (eval-select-query etc.);
   read by entailment-aware-dataset just before WHERE evaluation.")

(defparameter *sparql-use-algebra* t
  "When T (v0.18 default), eval-select-query / eval-ask-query /
   eval-construct-query / eval-describe-query (internal record of 2026-12-08) route WHERE evaluation through the algebra
   translator + bottom-up evaluator. When NIL, the legacy linear
   walker in eval.lisp is used.

   The algebra path is the spec-conformant evaluation per SPARQL 1.1
   §18.2. It diverges from the legacy walker only on non-well-formed
   queries (per Pérez/Arenas/Gutierrez ISWC 2006), exemplified by
   W3C DAWG `Nested Optionals - 1`. For well-formed queries the two
   paths produce identical multisets — the algebra route just spends
   a bit of extra work building the intermediate tree. Flipping
   the default to T was safe after the v0.18 bring-up cycle proved
   algebra +1 / legacy +0 on the full SPARQL DAWG corpus.")

(defun entailment-aware-dataset (ds)
  "Return DS itself for :simple regime, or a fresh dataset whose
   default + named graphs are saturated copies under the active
   regime. Called once per query eval — the closure is computed for
   the query's lifetime, not per-BGP. Each regime is its own closure
   (internal record of 2026-12-08, decision of 2026-12-08): :rdf RDF entailment's rdfD2, :rdfs the
   RDFS rules with it, :owl-rl the OWL 2 RL rules with those. The regimes
   themselves are another text's, spec:sparql-query#sparqlBGPExtend
   “Extending SPARQL Basic Graph Matching”: `Detailed definitions for
   querying various entailment regimes can be found in SPARQL 1.1
   Entailment Regimes.'

   The user's original DS is never mutated. The closure dataset
   shares predicate IRIs / literal values with the original (only
   triple objects are fresh), so memory cost is roughly one extra
   graph's worth of triple wrappers."
  (flet ((map-graphs (saturator)
           (rdf:make-dataset
            :default-graph (funcall saturator (rdf:dataset-default-graph ds))
            :named-graphs (loop for (iri . graph) in (rdf:dataset-named-graphs ds)
                                collect (cons iri (funcall saturator graph))))))
    (case *sparql-entailment-regime*
      (:simple ds)
      (:rdf          (map-graphs #'rdf:rdf-saturated-copy))
      (:rdfs         (map-graphs #'rdf:rdfs-saturated-copy))
      (:owl-rl       (map-graphs #'rdf:owl-rl-saturated-copy))
      (t (error 'sparql-internal-error
                :message (format nil "unknown entailment regime: ~S"
                                 *sparql-entailment-regime*))))))

(defun eval-select-query (form ds &key inherit-active-graph)
  "Evaluate a :select form against dataset DS.
   Pipeline (SPARQL §11/§15):
     1. Evaluate WHERE → solutions
     2. (if GROUP BY or projection contains aggregates) group + aggregate,
        HAVING filtering the groups, then the trailing VALUES joined with
        each group before its SELECT expressions extend it
        (APPLY-AGGREGATION; SPARQL 1.1 Query, sections 18.2.4.3, 18.2.4.4;
        internal record of 2026-11-27)
     3. when nothing is aggregated, the trailing VALUES joined (section
        18.2.4.3)
     4. ORDER BY, then Project to requested variables (or expand :all), so
        ORDER BY may name a group key or a variable the projection drops
        (sections 18.2.5.1, 18.2.5.2: PROJECT-AGGREGATED-SOLUTIONS,
        internal record of 2026-11-27; ORDER-THEN-PROJECT-SOLUTIONS, internal record of 2026-11-27)
     5. HAVING — filter on results when nothing is aggregated
     6. DISTINCT
     7. LIMIT / OFFSET

   INHERIT-ACTIVE-GRAPH (v0.18): when T, the sub-query inherits the
   caller's *current-graph* rather than resetting to the dataset's
   default. Used by algebra-eval-subquery so that a sub-SELECT
   inside `GRAPH ?g { ... }` correctly evaluates against ?g's named
   graph instead of the default. W3C sub-query sq01-sq05 cover this."
  (let* ((args (rest form))
         (variables (getf args :variables))
         (where (getf args :where))
         (distinct (getf args :distinct))
         (group-by (getf args :group-by))
         (having (getf args :having))
         (order-by (getf args :order-by))
         (limit (getf args :limit))
         (offset (getf args :offset))
         (datasets (getf args :datasets))
         ;; v0.12: FROM / FROM NAMED build a temp dataset view (same
         ;; shape as USING for updates, see build-using-dataset).
         ;; v0.18.28: entailment-aware-dataset applies the entailment
         ;; regime (no-op for :simple; closure for :rdfs etc.). Routed
         ;; after FROM-resolution so the closure includes FROM-loaded
         ;; graphs too.
         (active-ds (entailment-aware-dataset
                     (if datasets (build-using-dataset ds datasets) ds)))
         (solutions
           (cond
             (inherit-active-graph
              ;; Sub-query inside algebra evaluation — keep outer
              ;; *current-graph* (set by enclosing GRAPH or top-level).
              (cond
                ((and (boundp '*sparql-use-algebra*) *sparql-use-algebra*)
                 (eval-where-via-algebra where active-ds))
                (t (eval-group-pattern where active-ds (list nil)))))
             (t
              (let ((*current-graph* (rdf:dataset-default-graph active-ds)))
                (cond
                  ((and (boundp '*sparql-use-algebra*) *sparql-use-algebra*)
                   (eval-where-via-algebra where active-ds))
                  (t (eval-group-pattern where active-ds (list nil))))))))
         (use-aggregation
           (or group-by having
               (projection-has-aggregate-p variables)))
         ;; then the trailing VALUES, after Group and HAVING (SPARQL 1.1
         ;; Query, section 18.2.4.3; internal record of 2026-11-27)
         (grouped
           (cond
             (use-aggregation
              ;; HAVING runs inside aggregation: it filters each
              ;; group BEFORE projection, so HAVING expressions can
              ;; reference aggregates resolved over the group's
              ;; members. (See SPARQL §11 / §18.5.1.) The VALUES is
              ;; joined there too, before the SELECT expressions extend
              ;; each group (section 18.2.4.4; internal record of 2026-11-27).
              (apply-aggregation solutions variables group-by having (getf args :values)))
             (t (join-trailing-values solutions (getf args :values)))))
         (post-group
           (cond
             ;; ordered while the group keys, or the variables the SELECT
             ;; drops, are bound, then projected (sections 18.2.5.1,
             ;; 18.2.5.2; internal record of 2026-11-27, internal record of 2026-11-27)
             (use-aggregation
              (project-aggregated-solutions grouped variables order-by))
             (t (order-then-project-solutions grouped variables order-by))))
         (post-having
           (cond
             ;; For non-aggregation queries HAVING applies as a
             ;; post-projection filter (rare, but legal per the
             ;; grammar — same shape as a no-op FILTER).
             ((and having (not use-aggregation))
              (eval-having having post-group))
             (t post-group)))
         ;; ORDER BY ran before the projection, so DISTINCT keeps the
         ;; first of equal rows in that order
         (deduped (if distinct (solutions-distinct post-having) post-having))
         (sliced (apply-solution-modifiers deduped offset limit)))
    sliced))

(defun projection-has-aggregate-p (variables)
  "True iff the projection list contains any aggregate-call form."
  (cond
    ((eq variables :all) nil)
    (t (some (lambda (item)
               (and (proj-form-p item)
                    (expression-contains-aggregate-p (third item))))
             variables))))

(defun expression-contains-aggregate-p (ir)
  "True iff IR (an XPath IR or aggregate AST form) contains an
   :aggregate sub-form."
  (cond
    ((atom ir) nil)
    ((aggregate-form-p ir) t)
    (t (some #'expression-contains-aggregate-p ir))))

(defun join-trailing-values (solutions values)
  "SOLUTIONS joined with the query's trailing ValuesClause VALUES, a
   (:values variables rows) form, or SOLUTIONS as they are when VALUES is
   NIL. SPARQL 1.1 Query, section 18.2.4.3: `P := Join(P, ToMultiSet(data))'
   over the query level so far — after Group and HAVING (sections 18.2.4.1,
   18.2.4.2), before the SELECT expressions (section 18.2.4.4: for an
   aggregated SELECT BUILD-AGGREGATED-SOLUTION joins it with each group's
   keys, internal record of 2026-11-27), ORDER BY and projection (section 18.2.5). Until
   internal record of 2026-11-27 (decision of 2026-11-27) SELECT's was appended to WHERE, joined before
   grouping and inside WHERE's FILTERs, and the other forms' was refused.
   @grammar/trailing-ValuesClause — SITES at SP-PARSE-SOLUTION-MODIFIER."
  (if values
      (eval-values (second values) (third values) solutions)
      solutions))

(defun apply-query-solution-modifier (solutions args)
  "SOLUTIONS, WHERE's, with the SolutionModifier of the query form whose
   plist is ARGS applied — the form an ASK, CONSTRUCT or DESCRIBE, which
   has no projection. SPARQL 1.1 Query, section 18.2.4.1: GROUP BY, or a
   HAVING (whose aggregates imply one group), groups the solutions and
   HAVING filters the groups; after a GROUP BY only its keys are in scope
   (section 18.2.1), so APPLY-AGGREGATION is given no projection. Section
   18.2.5: then ORDER BY, then OFFSET and LIMIT, and the query form is
   applied to what is left. Until internal record of 2026-11-27 (decision of 2026-11-25) the parser read
   no modifier but LIMIT and OFFSET after these forms.
   @grammar/SolutionModifier-every-form — SITES at SP-PARSE-SOLUTION-MODIFIER."
  (let* ((group-by (getf args :group-by))
         (having (getf args :having))
         (order-by (getf args :order-by))
         ;; then the trailing VALUES (section 18.2.4.3; internal record of 2026-11-27)
         (grouped (join-trailing-values
                   (if (or group-by having)
                       (apply-aggregation solutions nil group-by having)
                       solutions)
                   (getf args :values)))
         (ordered (if order-by (apply-order-by grouped order-by) grouped)))
    (apply-solution-modifiers ordered (getf args :offset) (getf args :limit))))

(defun eval-ask-query (form ds)
  "Evaluate an :ask form against dataset DS: true iff a solution is left
   once the SolutionModifier is applied (APPLY-QUERY-SOLUTION-MODIFIER), so
   `ASK { … } LIMIT 0' is false. Matched against the active regime's
   closure, as a SELECT's WHERE is (ENTAILMENT-AWARE-DATASET): until
   internal record of 2026-12-08 an ASK saw the asserted triples under every regime, so
   sparql11/entailment's rdf01 (an ASK under :rdf) failed with its answer
   in the closure. FROM / FROM NAMED build the dataset view as a
   SELECT's do (BUILD-USING-DATASET; internal record of 2026-12-08, decision of 2026-12-08): until
   then an ASK read no DatasetClause."
  (let* ((args (rest form))
         (where (getf args :where))
         (datasets (getf args :datasets))
         (active-ds (entailment-aware-dataset
                     (if datasets (build-using-dataset ds datasets) ds)))
         (solutions
           (let ((*current-graph* (rdf:dataset-default-graph active-ds)))
             (cond
               ((and (boundp '*sparql-use-algebra*) *sparql-use-algebra*)
                (eval-where-via-algebra where active-ds))
               (t (eval-group-pattern where active-ds (list nil)))))))
    (not (null (apply-query-solution-modifier solutions args)))))

(defun eval-construct-query (form ds)
  "Evaluate a :construct form. Returns an rdf:graph built by
   instantiating the TEMPLATE against each WHERE solution.
   Triples with any unbound variable are dropped (per SPARQL §16.2 @unbound-triples-dropped);
   duplicates are eliminated; blank nodes in the template are
   distinct per *solution* (each solution gets its own fresh bnode
   for any template-bnode it shares).

   v0.18.11: FROM / FROM NAMED clauses build a temp dataset view
   the same way eval-select-query does (W3C constructwhere04). The WHERE
   is matched against the active regime's closure of that view, as a
   SELECT's and an ASK's are (ENTAILMENT-AWARE-DATASET; internal record of 2026-12-08,
   decision of 2026-12-08): until then a CONSTRUCT saw the asserted triples under
   every regime."
  (let* ((args (rest form))
         (template (getf args :template))
         (where (getf args :where))
         (datasets (getf args :datasets))
         (active-ds (entailment-aware-dataset
                     (if datasets (build-using-dataset ds datasets) ds)))
         (solutions
           (let ((*current-graph* (rdf:dataset-default-graph active-ds)))
             (cond
               ((and (boundp '*sparql-use-algebra*) *sparql-use-algebra*)
                (eval-where-via-algebra where active-ds))
               (t (eval-group-pattern where active-ds (list nil))))))
         ;; the SolutionModifier, then the template (internal record of 2026-11-27)
         (sliced (apply-query-solution-modifier solutions args))
         (out (rdf:make-graph))
         (seen (make-hash-table :test 'equal)))
    (dolist (sol sliced)
      ;; Template-bnodes (parsed `[]` or `_:label` in CONSTRUCT
      ;; templates) are emitted as variables with names starting with
      ;; `.anon` / `.bnode_`. Per SPARQL §16.2 @fresh-bnode-per-solution each such template-
      ;; bnode produces a *fresh actual bnode per solution*. Build a
      ;; per-solution extension that maps every such variable to a
      ;; freshly-allocated rdf:blank-node.
      (let ((sol* sol))
        (dolist (pat template)
          (dolist (name (template-bnode-var-names pat))
            (unless (solution-bound-p sol* name)
              (setf sol* (solution-bind sol* name (rdf:new-blank-node))))))
        (dolist (pat template)
          (let ((triple (instantiate-template-triple pat sol* nil)))
            (cond
              ((null triple))
              (t
               (let ((key (triple-canonical-key triple)))
                 (unless (gethash key seen)
                   (setf (gethash key seen) t)
                   (rdf:graph-add-triple out (first triple)
                                         (second triple)
                                         (third triple))))))))))
    out))

(defun template-bnode-var-name-p (name)
  "True iff NAME is one of the parser-generated template-bnode
   variable names — `.anon123` or `.bnode_label`. Per the SPARQL
   §16.2 rule that template bnodes mint fresh actual bnodes per
   solution."
  (and (stringp name)
       (plusp (length name))
       (or (and (>= (length name) 5)
                (string= name ".anon" :end1 5))
           (and (>= (length name) 7)
                (string= name ".bnode_" :end1 7)))))

(defun template-bnode-var-names (pattern)
  "The template-bnode variable names (TEMPLATE-BNODE-VAR-NAME-P) of the
   triple pattern PATTERN, in its slots and inside a triple-term pattern
   there at any depth (internal record of 2026-12-07)."
  (let ((out '()))
    (labels ((walk (slot)
               (cond ((and (variable-form-p slot)
                           (template-bnode-var-name-p (variable-name slot)))
                      (pushnew (variable-name slot) out :test #'equal))
                     ((triple-term-pattern-p slot) (mapc #'walk (rest slot))))))
      (mapc #'walk pattern))
    (nreverse out)))

(defun instantiate-template-triple (pattern solution bnode-map)
  "Substitute SOLUTION's bindings into PATTERN. If any variable
   slot would remain unbound (resolve returns NIL), drop the
   triple per §16.2."
  (declare (ignore bnode-map))
  (flet ((resolved-or-skip (slot)
           ;; resolve-pattern-slot returns NIL when an unbound
           ;; variable slot has no binding in SOLUTION. Treat that
           ;; (or any explicit NIL) as 'drop this triple'.
           (let ((val (resolve-pattern-slot slot solution)))
             (cond
               ((null val) (return-from instantiate-template-triple nil))
               ((variable-form-p val)
                (return-from instantiate-template-triple nil))
               (t val)))))
    (list (resolved-or-skip (first pattern))
          (resolved-or-skip (second pattern))
          (resolved-or-skip (third pattern)))))

(defun resolve-template-bnodes (triple bnode-map)
  "Per SPARQL §16.2: blank nodes in the CONSTRUCT template act as
   variables — one fresh bnode per template-bnode per solution.
   Returns (values resolved-triple new-map)."
  (let ((map bnode-map))
    (labels ((resolve (term)
               (cond
                 ((rdf:blank-node-p term)
                  (let* ((label (rdf:blank-node-label term))
                         (existing (cdr (assoc label map :test #'string=))))
                    (cond
                      (existing existing)
                      (t
                       (let ((fresh (rdf:new-blank-node)))
                         (setf map (acons label fresh map))
                         fresh)))))
                 (t term))))
      (values (mapcar #'resolve triple) map))))

(defun triple-canonical-key (triple)
  "A string key uniquely identifying TRIPLE (s p o) for de-duplication."
  (with-output-to-string (s)
    (dolist (term triple)
      (cond
        ((stringp term) (format s "<~A>;" term))
        ((rdf:literal-p term)
         (format s "\"~A\"^^~A@~A~@[--~A~];"   ; the base direction too (internal record of 2026-12-08)
                 (rdf:literal-lexical-form term)
                 (or (rdf:literal-datatype term) "")
                 (or (rdf:literal-language term) "")
                 (rdf:literal-direction term)))
        ((rdf:blank-node-p term) (format s "_:~A;" (rdf:blank-node-label term)))
        (t (format s "~S;" term))))))

;;; ===================================================================
;;; Aggregation pipeline (SPARQL §11)
;;; ===================================================================

(defun apply-aggregation (solutions projection group-by &optional having values)
  "Implement SPARQL §11 grouping-and-aggregation:
     1. Compute group key for each solution.
     2. Partition into groups.
     3. For each group, evaluate any HAVING conditions — drop the
        group if any condition is falsy (HAVING runs against the
        group's MEMBERS so its aggregate sub-expressions can reduce
        over the group, not against the post-projection solution).
     4. Build the projection solution for surviving groups: the group's
        keys joined with the trailing VALUES (a (:values variables rows)
        form, or NIL), then extended by the projection
        (BUILD-AGGREGATED-SOLUTION; SPARQL 1.1 Query, sections 18.2.4.3,
        18.2.4.4; internal record of 2026-11-27)."
  (let ((groups (partition-by-group-key solutions group-by))
        (out nil))
    (dolist (group groups)
      (let ((key (car group))
            (members (cdr group)))
        ;; a group is one solution of the aggregation: its HAVING and its
        ;; projection share one BNODE(label) table, another group's
        ;; another (internal record of 2026-11-25)
        (with-solution-bnodes
          (when (or (null having)
                    (group-passes-having-p having members))
            (dolist (solution (build-aggregated-solution key members projection group-by values))
              (push solution out))))))
    (nreverse out)))

(defun group-passes-having-p (having members)
  "True iff every HAVING expression is truthy when evaluated against
   the group's MEMBERS (aggregates reduce over the group; non-
   aggregate refs evaluate against the first member, treated as
   functionally determined by the group key)."
  (every (lambda (expr)
           (let ((reduced (substitute-aggregates expr members)))
             (cond
               ;; An errored aggregate makes the HAVING condition's EBV
               ;; an error, and §17.4.4 / §18.6 exclude such a group
               ;; rather than failing the query. Both guards mirror
               ;; EVAL-PROJECTION-EXPR's: the bare atom for
               ;; `HAVING(SUM(?p))`, the tree-walk for the usual
               ;; compound `HAVING(SUM(?p) > 3)`, which reduces to an
               ;; IR with :ERROR buried in an operand position.
               ;; Without these, :ERROR reached EVAL-XPATH-IR and came
               ;; back as XPATH-EVALUATION-ERROR "unexpected atom in
               ;; IR: :ERROR" — a query-level failure where the spec
               ;; wants a filtered-out group (measured 2026-08-25).
               ;; Pre-existing for AVG; SUM reaches it as of this
               ;; commit, which is how it was found.
               ((eq reduced :error) nil)
               ((subexpression-contains-error-p reduced) nil)
               ((eq reduced :true) t)
               ((eq reduced :false) nil)
               ((numberp reduced) (not (zerop reduced)))
               ((stringp reduced) (plusp (length reduced)))
               ((null reduced) nil)
               (t
                ;; Reduced is still an IR — evaluate against first member
                (let ((env (build-sparql-xpath-env reduced
                                                    (or (first members) nil))))
                  (xpath-truthy-p
                   (eval:eval-xpath-ir reduced env)))))))
         having))

(defun partition-by-group-key (solutions group-by)
  "Partition SOLUTIONS into a list of (key . members) cells.
   KEY is a list of (var-name . value) pairs derived from GROUP-BY.
   When GROUP-BY is NIL all solutions go into one implicit group."
  (cond
    ((null group-by)
     (list (cons nil solutions)))
    (t
     (let ((bindings-table (make-hash-table :test 'equal))
           (members-table (make-hash-table :test 'equal))
           (order nil))
       (dolist (sol solutions)
         (let* ((key-bindings
                  (loop for gb in group-by
                        collect (group-key-binding gb sol)))
                (key-string
                  (with-output-to-string (s)
                    (dolist (kb key-bindings)
                      (format s "~A=~A;"
                              (car kb)
                              (path-render-term-key (cdr kb)))))))
           (unless (gethash key-string bindings-table)
             (setf (gethash key-string bindings-table) key-bindings)
             (push key-string order))
           (push sol (gethash key-string members-table))))
       (loop for k in (nreverse order)
             collect (cons (gethash k bindings-table)
                           (nreverse (gethash k members-table))))))))

(defun group-key-binding (group-by-item solution)
  "Compute (var-name . value) for one GROUP BY item against one
   solution. Item is either a (:var name) form, a (:group-expr name
   ir) form, or a bare XPath IR (in which case the bound name is a
   gensym so it doesn't conflict with user-visible variables).

   v0.17: expression-derived group keys are wrap-back-converted via
   xpath-result-to-term so they emerge as proper RDF terms (typed
   literals, datetime structs serialised to xsd:date literals, etc.)
   rather than raw CL / struct values. W3C grouping/Group-4 expects
   `(COALESCE(?w, \"1605-11-05\"^^xsd:date) AS ?X)` to put a typed
   xsd:date literal in ?X — without the wrap-back the projection
   reports an xpath-date struct directly."
  (cond
    ((variable-form-p group-by-item)
     (let ((name (variable-name group-by-item)))
       (cons name (and (solution-bound-p solution name)
                        (solution-lookup solution name)))))
    ((and (consp group-by-item) (eq (car group-by-item) :group-expr))
     (let* ((name (second group-by-item))
            (ir (third group-by-item))
            (raw (with-solution-bnodes (eval-form-on-solution ir solution))))
       (cons name (xpath-result-to-term raw ir))))
    (t (cons (format nil ".gk~A" (sxhash group-by-item))
             (xpath-result-to-term
              (with-solution-bnodes (eval-form-on-solution group-by-item solution))
              group-by-item)))))

(defun build-aggregated-solution (key members projection group-by &optional values)
  "For one group (KEY = list of (name . val) bindings; MEMBERS =
   solution list), its output solutions: the key's bindings joined with
   the trailing VALUES (JOIN-TRAILING-VALUES; SPARQL 1.1 Query, section
   18.2.4.3), then each joined solution extended by the projection
   (EXTEND-AGGREGATED-SOLUTION, section 18.2.4.4). One solution when VALUES
   is NIL. Until internal record of 2026-11-27 (decision of 2026-11-27; internal record of 2026-11-27 F3) the projection was
   bound first and the VALUES joined against it afterwards, so a VALUES
   naming an AS target filtered on its value and an expression over a key
   the VALUES binds saw it unbound."
  (declare (ignore group-by))
  (let ((sol nil))
    ;; Carry through group-key bindings
    (dolist (kb key)
      (when (cdr kb) (setf sol (solution-bind sol (car kb) (cdr kb)))))
    (mapcar (lambda (joined) (extend-aggregated-solution joined members projection))
            (join-trailing-values (list sol) values))))

(defun extend-aggregated-solution (sol members projection)
  "SOL, one group's key solution joined with the trailing VALUES, extended
   by each PROJECTION item in order, over the group's MEMBERS. SPARQL 1.1
   Query, section 18.2.4.4: `X := Extend(X, var, expr)' for each (expr AS
   var), over the algebra so far, so each expression reads SOL as it
   stands — the keys, the VALUES' bindings and the earlier AS names —
   before the first member (EVAL-PROJECTION-EXPR; internal record of 2026-11-27)."
  (dolist (item projection)
    (cond
      ((variable-form-p item)
       ;; Plain variable in projection — must be in GROUP-BY (else
       ;; SPARQL says illegal); we take it from the key or from
       ;; first member.
       (let ((name (variable-name item)))
         (cond
           ((solution-bound-p sol name)) ; already from key
           (t
            (let ((val (and members
                            (solution-bound-p (first members) name)
                            (solution-lookup (first members) name))))
              (when val (setf sol (solution-bind sol name val))))))))
      ((proj-form-p item)
       (let* ((name (second item))
              (expr (third item))
              (val (eval-projection-expr expr members sol)))
         (when val (setf sol (solution-bind sol name val)))))))
  sol)

(defun eval-projection-expr (expr members &optional solution)
  "Evaluate a projection expression against a group of solutions.
     - :aggregate form alone → compute-aggregate then wrap-for-output
     - compound IR with embedded aggregates → substitute-aggregates
       reduces aggregate sub-forms to CL-native values; the outer
       expr evaluates against SOLUTION, the group's aggregated solution
       so far (keys, the trailing VALUES' bindings, earlier AS names;
       SPARQL 1.1 Query, section 18.2.4.4, Extend; internal record of 2026-11-27), laid over
       the first member.
   For top-level aggregates, we re-wrap to a typed-literal so the
   solution binding matches the SPARQL Results expected shape."
  (cond
    ((aggregate-form-p expr)
     (multiple-value-bind (agg-value agg-hint)
         (compute-aggregate expr members)
       (wrap-aggregate-result-for-output expr agg-value agg-hint)))
    (t
     (let ((reduced (substitute-aggregates expr members)))
       (cond
         ((eq reduced :error) nil)
         ;; Aggregate in subexpression returned :error mid-tree —
         ;; propagate (e.g. AVG(non-numeric) inside (AVG()+5)).
         ((subexpression-contains-error-p reduced) nil)
         ((or (numberp reduced) (stringp reduced)
              (eq reduced :true) (eq reduced :false)
              (rdf:literal-p reduced) (rdf:blank-node-p reduced))
          (xpath-result-to-term reduced expr))
         (t
          ;; v0.18: wrap-back to RDF term so compound aggregate
          ;; expressions like (MIN(?p)+MAX(?p))/2 AS ?c emerge as
          ;; xsd:decimal typed literals (W3C agg-err-01's ?c column),
          ;; not raw xpath-decimal / CL numbers.
          ;;
          ;; Skip the wrap when REDUCED is bare `(:variable name)`
          ;; — that's a `(?v AS ?alias)` projection whose value came
          ;; straight out of the solution alist (could be a CL-string
          ;; IRI, which xpath-result-to-term would wrong-wrap as a
          ;; plain literal). The wrap is only needed for evaluations
          ;; that produce CL-native scalars.
          (let ((val (eval-form-on-solution reduced (append solution (first members)))))
            (cond
              ((and (consp reduced) (eq (first reduced) :variable))
               val)
              (t (xpath-result-to-term val expr))))))))))

(defun subexpression-contains-error-p (form)
  "True if FORM contains :error anywhere — used to short-circuit
   compound aggregate evaluation when a sub-aggregate errored."
  (cond
    ((eq form :error) t)
    ((atom form) nil)
    (t (or (subexpression-contains-error-p (car form))
           (subexpression-contains-error-p (cdr form))))))

(defun substitute-aggregates (expr members)
  "Walk EXPR. For each :aggregate sub-form, compute its value over
   MEMBERS and substitute the result into the IR position. Returns
   the reduced expression — typically a value when EXPR is itself
   an aggregate, or an IR with aggregate sub-positions reduced to
   constants for compound expressions."
  (cond
    ((aggregate-form-p expr)
     (compute-aggregate expr members))
    ((atom expr) expr)
    (t (mapcar (lambda (sub) (substitute-aggregates sub members)) expr))))

(defun compute-aggregate (form members)
  "Evaluate a single :aggregate form over MEMBERS."
  (let ((op (second form))
        (distinct (getf (cddr form) :distinct))
        (expr (getf (cddr form) :expr))
        (sep (getf (cddr form) :separator)))
    (let* ((raw-values
             (cond
               ((null expr)
                ;; COUNT(*) — count solutions, no expr
                members)
               (t
                (loop for m in members
                      for v = (with-solution-bnodes (eval-form-on-solution expr m))
                      when v collect v))))
           (values (cond
                     (distinct (aggregate-distinct raw-values))
                     (t raw-values))))
      ;; Aggregate results are returned as CL-native values when
      ;; possible (numbers, strings, term structs). The projection
      ;; layer wraps numerics as typed literals before binding.
      ;; Returning native values keeps HAVING expressions composable
      ;; with XPath operators (e.g. `COUNT(?O) > 2`).
      (case op
        (:count (length values))
        (:sum
         ;; Per SPARQL §17.4.4.3 @sum-is-a-fold: Sum(M) is a fold of op:numeric-add
         ;; over the flattened multiset — any non-numeric member is a
         ;; type error, not a filtered-out member. See
         ;; NUMERIC-MEMBERS-OR-ERROR for why this refuses rather than
         ;; skips, and for what the predecessor did instead.
         (multiple-value-bind (nums ok all-integer-p) (numeric-members-or-error values)
           (cond
             ((not ok) :error)
             ;; Empty SUM is genuinely xs:integer 0 (§17.4.4.3 @empty-sum-is-integer-zero), so
             ;; the flag is vacuously T here — no Deviation-B case.
             ((null nums) (values 0 t))
             (t (values (reduce #'+ nums) all-integer-p)))))
        (:min (cond ((null values) nil)
                    (t
                     ;; v0.18: return the coerced number for compound
                     ;; expression composability, not the original
                     ;; rdf:literal struct. Without this, `MIN(?p)+5`
                     ;; tries to add an rdf:literal to a number and
                     ;; errors. The wrap-back layer re-types it.
                     ;; INTEGER-P rides along as the secondary value,
                     ;; same per-op slot :SUM uses — a single winner
                     ;; has one unambiguous source kind, so there is
                     ;; nothing to accumulate.
                     (let ((winner (reduce (lambda (a b)
                                             (if (numeric-less-p b a) b a))
                                           values)))
                       (multiple-value-bind (coerced integer-p)
                           (numeric-coerce-one winner)
                         (values (or coerced winner) integer-p))))))
        (:max (cond ((null values) nil)
                    (t
                     (let ((winner (reduce (lambda (a b)
                                             (if (numeric-less-p a b) b a))
                                           values)))
                       (multiple-value-bind (coerced integer-p)
                           (numeric-coerce-one winner)
                         (values (or coerced winner) integer-p))))))
        (:avg
         ;; Per SPARQL §17.4.4.4 @avg-errors-on-non-numeric: AVG errors when any member of the
         ;; group is non-numeric. Pre-v0.18 silently filtered non-
         ;; numerics via numeric-coerce, producing an "average of the
         ;; numeric subset" which is wrong (W3C agg-err-01: ?y has a
         ;; bnode among its members, so AVG should be unbound — not
         ;; 8/3 averaging over the 3 numeric ones).
         (multiple-value-bind (nums ok) (numeric-members-or-error values)
           (cond
             ((not ok) :error)
             ;; Empty group: SPARQL §17.4.4.4 @empty-avg mandates AVG({}) as
             ;; xs:integer 0, not the xs:decimal a computed average
             ;; must be. The CL value alone can't carry that — a
             ;; computed average can legitimately BE 0 or any other
             ;; integer (AVG(2,4) = 3, a CL integer too) — so signal
             ;; emptiness as a secondary value for the top-level
             ;; wrap-aggregate-result-for-output call. Callers that
             ;; substitute this into a compound expression (HAVING,
             ;; etc.) see only the primary value 0, which is correct
             ;; there regardless of datatype. (The `values` below is
             ;; CL:VALUES the function — the LET* binding of the same
             ;; name above is a variable, and CL keeps the two
             ;; namespaces apart. Verified by the empty-group cells of
             ;; guard 40, which read xs:integer only if both values
             ;; actually arrive.)
             ((null nums) (values 0 t))
             (t
              ;; AVG: keep rationals exact (xsd:decimal arithmetic).
              ;; REDUCE, not APPLY: a group large enough to exceed the
              ;; runtime's practical argument count exhausts the
              ;; control stack rather than signalling (measured: 200k
              ;; members fine, 2M crashes the process). Latent, not
              ;; observed in the corpus, but REDUCE has no such limit.
              ;;
              ;; No manual float coercion (removed 2026-08-26, guard 40
              ;; Deviation A): NUMS can now hold a genuine mix of
              ;; integer / rational / single-float / double-float, and
              ;; CL's own arithmetic contagion already implements the
              ;; SAME promotion lattice XPath wants — most general
              ;; wins. The old blanket `(coerce avg 'double-float)` was
              ;; redundant even before this fix (CL's `/` keeps a
              ;; double-float division double-float); it became
              ;; actively WRONG once a float-only group needed to stay
              ;; single-float rather than widen to double.
              (/ (reduce #'+ nums) (length nums))))))
        (:sample (first values))
        (:group-concat
         (with-output-to-string (s)
           (loop for v in values
                 for first = t then nil
                 do (unless first
                      (write-string (or sep " ") s))
                    (write-string (term-lexical-form v) s))))
        (t (error 'sparql-internal-error
                  :message (format nil "unknown aggregate op: ~S" op)))))))

(defun wrap-aggregate-result-for-output (form value &optional hint)
  "Per the SPARQL Results spec, aggregate results in solution
   bindings are typed literals. Wrap a CL-native compute-aggregate
   result back into an rdf:literal struct keyed by the aggregate op
   and the value's CL type. A VALUE of :error (returned by
   compute-aggregate for AVG / SUM on non-numeric inputs per
   SPARQL §17.4.4) maps to NIL so the projection leaves the binding
   unset.

   HINT is COMPUTE-AGGREGATE's secondary value, and its meaning is
   PER-OP rather than one fixed thing across every aggregate:
     :AVG      — T means the group was EMPTY: §17.4.4.4 mandates
                 xs:integer 0 there, where a COMPUTED (non-empty)
                 average is always xs:decimal / xs:double / xs:float,
                 NEVER xs:integer even when the CL value happens to be
                 whole (AVG(2,4) = 3, a CL integer, still prints as
                 \"3.0\"^^xs:decimal — hence deliberately no INTEGERP
                 arm in :AVG's cond below).
     :SUM      — T means every summed input was genuinely
                 xs:integer-typed (NUMERIC-MEMBERS-OR-ERROR's third
                 value, forwarded via WRAP-NUMERIC-AGGREGATE). NIL
                 means at least one input was decimal / float / double
                 / of unknown provenance, so a whole-valued SUM must
                 not be misread as xs:integer — guard 40 Deviation B.
     :MIN/:MAX — the SAME integer-typed-ness, but for the single
                 winning value (NUMERIC-COERCE-ONE's secondary value)
                 rather than an accumulated boolean.
     every other op — unused.

   All four numeric aggregates distinguish xs:double from xs:decimal
   (fixed 2026-08-25 — the engine used to disagree with itself:
   DATATYPE(AVG(?p)) reported xs:double for the same value AVG(?p) AS
   ?a bound as xs:decimal) and, since 2026-08-26, xs:float from both
   — the latter only became reachable once NUMERIC-COERCE-ONE stopped
   collapsing xs:float into CL double-float, which had made the
   (:MIN :MAX) arm's pre-existing single-float branch dead code.
   Fixed across all four together, not incrementally: leaving one
   aggregate's lattice behind recreates exactly the kind of
   self-contradiction this chain exists to remove."
  (when (eq value :error) (return-from wrap-aggregate-result-for-output nil))
  (let ((op (and (consp form) (eq (car form) :aggregate) (second form))))
    (case op
      (:count
       (rdf:typed-literal (princ-to-string value) rdf:+xsd-integer+))
      (:sum (wrap-numeric-aggregate value hint))
      (:avg
       (cond
         (hint
          (rdf:typed-literal (princ-to-string value) rdf:+xsd-integer+))
         ;; A COMPUTED average is never xs:integer (see the docstring
         ;; above), so there is deliberately no INTEGERP arm here —
         ;; an integer-valued CL result (AVG(2,4) = 3) falls through
         ;; to the decimal wrap below, same as any other rational.
         ((typep value 'double-float)
          (rdf:typed-literal (numeric-print-decimal value)
                             (concatenate 'string rdf:+xsd-namespace+ "double")))
         ((typep value 'single-float)
          (rdf:typed-literal (numeric-print-decimal value)
                             (concatenate 'string rdf:+xsd-namespace+ "float")))
         ((numberp value)
          (rdf:typed-literal (numeric-print-decimal value)
                             (concatenate 'string rdf:+xsd-namespace+ "decimal")))
         (t value)))
      (:group-concat
       (cond
         ((stringp value) (rdf:plain-literal value))
         (t value)))
      ;; v0.18: MIN/MAX may now return a bare CL number (per
      ;; compute-aggregate's :min/:max numeric-coerce branch — see
      ;; comment there for the compound-expression motivation).
      ;; Wrap numbers to typed literals.
      ((:min :max)
       (cond
         ;; HINT is authoritative on the integer/decimal axis: it
         ;; tells an xs:decimal that collapsed to a CL integer (HINT
         ;; NIL — guard 40 Deviation B) from a genuine xs:integer
         ;; (HINT T). No non-numeric guard is needed ahead of this
         ;; clause: INTEGERP is already NIL for any non-number, so a
         ;; string winner still falls through to the T catch-all
         ;; exactly as before. CL floats are never INTEGERP whatever
         ;; their value, so this clause only fires for CL integers,
         ;; and the float/double axis below needs no hint at all —
         ;; TYPEP tells single- from double-float correctly now that
         ;; NUMERIC-COERCE-ONE stopped collapsing them together.
         ((integerp value)
          (if hint
              (rdf:typed-literal (princ-to-string value) rdf:+xsd-integer+)
              (rdf:typed-literal (numeric-print-decimal value)
                                 (concatenate 'string rdf:+xsd-namespace+ "decimal"))))
         ((rationalp value)
          (rdf:typed-literal (numeric-print-decimal value)
                             (concatenate 'string rdf:+xsd-namespace+ "decimal")))
         ((typep value 'double-float)
          (rdf:typed-literal (numeric-print-decimal value)
                             (concatenate 'string rdf:+xsd-namespace+ "double")))
         ((typep value 'single-float)
          (rdf:typed-literal (numeric-print-decimal value)
                             (concatenate 'string rdf:+xsd-namespace+ "float")))
         (t value)))
      (:sample value)
      (t value))))

(defun wrap-numeric-aggregate (value &optional (all-integer-p t))
  "Tag a numeric SUM result with an XSD type. Per SPARQL §18.5.1,
   SUM of integer inputs is xsd:integer; SUM of decimal/float/double
   inputs takes the most-promoted type. Uses CL's number-class as a
   proxy, EXCEPT on the integer/decimal axis where CL's own type
   cannot tell the two apart:
     CL integer + ALL-INTEGER-P T   → xsd:integer
     CL integer + ALL-INTEGER-P NIL → xsd:decimal (guard 40 Deviation
        B: \"1.5\"^^xs:decimal + \"2.5\"^^xs:decimal = 4, and CL has no
        separate representation distinguishing that 4 from a genuine
        xs:integer sum. ALL-INTEGER-P is NUMERIC-MEMBERS-OR-ERROR's
        third value, threaded through COMPUTE-AGGREGATE's :SUM arm.
        The float/double axis needs no such flag — CL floats are never
        INTEGERP, so the collapse is specific to decimal/integer.)
     CL non-integer rational → xsd:decimal
     CL double-float         → xsd:double (fixed 2026-08-25 — was
        collapsed into the decimal arm below)
     CL single-float         → xsd:float (fixed 2026-08-26, same
        followup: NUMERIC-COERCE-ONE used to collapse xs:float into CL
        double-float, so this arm was unreachable until then)
     anything else numeric    → xsd:decimal, the same conservative
        fallback as before this fix.

   ALL-INTEGER-P defaults to T so the one-argument call shape stays
   valid for any caller that has no provenance to pass."
  (cond
    ((and all-integer-p (integerp value))
     (rdf:typed-literal (princ-to-string value) rdf:+xsd-integer+))
    ;; xpath-decimal from typed-math arithmetic (post-v0.16 substrate)
    ((cl-xml-vocabularies/xnum:xpath-decimal-p value)
     (rdf:typed-literal
      (cl-xml-vocabularies/xnum:xpath-decimal-to-string value)
      (concatenate 'string rdf:+xsd-namespace+ "decimal")))
    ((typep value 'double-float)
     (rdf:typed-literal (numeric-print-decimal value)
                        (concatenate 'string rdf:+xsd-namespace+ "double")))
    ((typep value 'single-float)
     (rdf:typed-literal (numeric-print-decimal value)
                        (concatenate 'string rdf:+xsd-namespace+ "float")))
    ((numberp value)
     (rdf:typed-literal (numeric-print-decimal value)
                        (concatenate 'string rdf:+xsd-namespace+ "decimal")))
    (t value)))

(defun numeric-print-decimal (value)
  "Print a number as an xsd:decimal lexical form: integer.fraction.
   Rationals print as exact decimals (since xsd:decimal arithmetic
   stays in CL rational space); floats print with trimmed CL
   float-marker suffixes."
  (cond
    ((integerp value) (concatenate 'string (princ-to-string value) ".0"))
    ((rationalp value) (rational-to-decimal-string value))
    (t
     (let ((s (princ-to-string value)))
       (let ((e-pos (position-if (lambda (c)
                                   (member c '(#\d #\f #\D #\F #\s #\S #\l #\L)))
                                 s)))
         (cond
           ((null e-pos) s)
           ((and e-pos (or (= (1+ e-pos) (length s))
                           (char= (char s (1+ e-pos)) #\0)))
            (subseq s 0 e-pos))
           (t s)))))))

(defun rational-to-decimal-string (r)
  "Convert a CL rational to an xsd:decimal-shaped string.
   `11/10 → \"11.1\"`, `1/3 → \"0.33...\"` (truncated to 18 digits
   if non-terminating)."
  (let* ((sign (signum r))
         (abs-r (abs r))
         (int-part (floor abs-r))
         (frac (- abs-r int-part)))
    (cond
      ((zerop frac)
       (cond
         ((minusp sign)
          (concatenate 'string "-" (princ-to-string int-part) ".0"))
         (t (concatenate 'string (princ-to-string int-part) ".0"))))
      (t
       ;; Multiply numerator/denominator by 10 until denom = 1 (exact)
       ;; or we hit a 18-digit cap.
       (let ((digits "")
             (current frac))
         (loop for _ from 0 below 18
               while (not (zerop current))
               for next = (* current 10)
               for d = (floor next)
               do (setf digits (concatenate 'string digits
                                             (princ-to-string d))
                        current (- next d)))
         (cond
           ((minusp sign)
            (format nil "-~A.~A" int-part digits))
           (t (format nil "~A.~A" int-part digits))))))))

(defun aggregate-distinct (values)
  "Distinct dedup for aggregate inputs."
  (let ((seen (make-hash-table :test 'equal))
        (out nil))
    (dolist (v values)
      (let ((key (path-render-term-key v)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push v out))))
    (nreverse out)))

(defun numeric-members-or-error (values)
  "The strict numeric fold SUM and AVG share. Returns (VALUES NUMS T)
   when every member of VALUES coerces to a CL number; stops at the
   first member that does not and returns (VALUES NIL NIL).

   Coercion itself is NUMERIC-COERCE-ONE's: xsd:decimal lexicals parse
   as exact rationals (so chains like 1.0+2.2+3.5 don't lose
   precision), xsd:integer as integer, xsd:double / xsd:float as
   double-float.

   Strict — and returning a FLAG rather than just a shorter list —
   because SPARQL §17.4.4.3 @sum-and-avg-are-folds (Sum) and §17.4.4.4 (Avg) are folds of
   op:numeric-add over the WHOLE multiset: one non-numeric member is a
   type error that leaves the group's binding UNSET. The predecessor
   NUMERIC-COERCE collected only the NUMBERP values and returned that
   shorter list, which is indistinguishable at the call site from a
   genuinely-numeric group — so a mixed group silently aggregated its
   numeric subset, and an all-non-numeric group came back 0 rather
   than unbound. Its docstring cited \"§18.5 … we treat as skip\" as
   deliberate policy; W3C agg-err-01 says otherwise. Both arms now
   refuse, and NUMERIC-COERCE is gone (this was its only caller).

   The EMPTY case is not an error: (VALUES NIL T), which both callers
   turn into Sum({}) = Avg({}) = 0 per the same two sections.

   THIRD value ALL-INTEGER-P (added 2026-08-26, guard 40 Deviation B):
   T iff every coerced member was genuinely xs:integer-typed, per
   NUMERIC-COERCE-ONE's own secondary value. SUM needs it because a
   whole-valued xs:decimal sum (\"1.5\" + \"2.5\" = 4) lands on a CL
   integer indistinguishable from a genuine xs:integer sum. It is
   vacuously T for the empty group, which is right: Sum({}) IS
   xs:integer 0 per §17.4.4.3 @empty-sum-is-integer-zero. AVG ignores it — a computed average is
   never xs:integer by construction (see WRAP-AGGREGATE-RESULT-FOR-
   OUTPUT), so its secondary slot carries emptiness instead."
  (let ((nums nil) (all-integer-p t))
    (dolist (v values)
      (multiple-value-bind (n integer-p) (numeric-coerce-one v)
        (unless (numberp n) (return-from numeric-members-or-error (values nil nil nil)))
        (unless integer-p (setf all-integer-p nil))
        (push n nums)))
    (values (nreverse nums) t all-integer-p)))

(defun numeric-coerce-one (v)
  "XNUM:PARSE-XNUM, not READ-FROM-STRING (2026-08-24, security — see
   equality.lisp's NUMERIC-TYPED-LITERAL->NUMBER). Returns NIL for
   anything that is not a finite CL number, non-finite results
   (NaN/INF) included.

   NOTE what that NIL now means to the SUM/AVG caller: it is the
   REFUSAL signal, not a skip signal. Until 2026-08-25 this fed
   NUMERIC-COERCE, which dropped such members; it now feeds
   NUMERIC-MEMBERS-OR-ERROR, which fails the whole aggregate. So
   widening this function to accept a new numeric shape no longer just
   adds a row to a sum — it converts an UNBOUND aggregate into a bound
   one. NaN/INF are deliberately still excluded (SPARQL has no
   xsd:double NaN in its numeric aggregate algebra); changing that is
   a spec decision, not a coercion tweak.

   XNUM:XPATH-DECIMAL clause added 2026-08-24 (task_2178bf17): an
   xsd:decimal whose lexical form reads as a CL rational (e.g. \"5\",
   not \"3.5\" — this file's own decimal branch below gates on
   RATIONALP, same reasoning as equality.lisp's NUMERIC-TYPED-
   LITERAL->NUMBER) atomizes to this struct rather than staying an
   rdf:literal, and neither NUMBERP nor RDF:LITERAL-P recognise it —
   without this clause such a value fell to the T catch-all and was
   silently excluded from SUM/AVG. Real but was NOT the cause of the
   originally-reported \"SUM(3.5) = 0\" symptom, which turned out to
   be EVAL-FORM-ON-SOLUTION never finding `?x` at all (see its own
   docstring) — that value never reached this function in the first
   place. Both gaps are fixed; this one on its own merits.

   xsd:float vs xsd:double SPLIT 2026-08-26 (guard 40 Deviation A):
   both used to share one branch coercing to CL double-float, so a
   genuine xs:float could never reach an aggregate as a CL
   single-float — confirmed by XNUM:PARSE-XNUM's own return contract
   (integer, double-float, :nan, :+inf, :-inf; no single-float case)
   and by measurement (MIN/MAX/SUM/AVG over two xs:float values all
   bound xs:double). The rest of the engine already preserves
   single-float for xs:float; this function's blanket coercion was
   the outlier, and it is confined to the four aggregates —
   NUMERIC-MEMBERS-OR-ERROR and COMPUTE-AGGREGATE's :MIN/:MAX arms
   are the only callers (verified by clgrep 2026-08-26; the
   `numeric-coerce` mention in equality.lisp's RDFTERM-EQUAL-P
   docstring is PROSE, not a call).

   Returns (values NUMBER INTEGER-TYPED-P) — INTEGER-TYPED-P is T iff
   the source was genuinely xs:integer-typed (or an already-bare CL
   integer, self-classified via INTEGERP: such a value arrived with no
   literal to consult and so has no other provenance to lose), NIL for
   decimal / float / double / unrecognised provenance. This exists
   because a bare CL value cannot carry the XSD type its input had: a
   whole-valued xs:decimal auto-simplifies to a CL integer that is
   indistinguishable from a genuine xs:integer (guard 40 Deviation B).
   Callers wanting only the number can ignore the secondary value."
  (cond
    ((numberp v) (values v (integerp v)))
    ((xnum:xpath-decimal-p v) (values (xnum:xpath-decimal-value v) nil))
    ((rdf:literal-p v)
     (let ((dt (rdf:literal-datatype v))
           (lex (rdf:literal-lexical-form v)))
       (cond
         ((and dt (search "decimal" dt))
          (values (parse-decimal-as-rational lex) nil))
         ((and dt (or (search "integer" dt) (search "Integer" dt)
                      (search "int" dt) (search "Int" dt)
                      (search "long" dt) (search "short" dt)
                      (search "byte" dt)))
          ;; XN:PARSE-INTEGER-STRING, not CL:PARSE-INTEGER (2026-08-27,
          ;; numeric/binary lexical census): the latter is Unicode-aware,
          ;; so `"١٢٣"^^xsd:integer` coerced to 123 here and compared
          ;; equal to the integer 123, while the same literal is
          ;; ill-typed everywhere the lexical space is actually judged.
          (values (nth-value 0 (xnum:parse-integer-string lex)) t))
         ((and dt (or (search "double" dt) (search "float" dt)))
          (multiple-value-bind (n ok) (parse-xsd-numeric-lexical lex)
            (values (and ok (numberp n) (double-or-float-coerce n dt)) nil)))
         (t (multiple-value-bind (n ok) (parse-xsd-numeric-lexical lex)
              (values (and ok (numberp n) n) nil))))))
    (t (values nil nil))))

(defun double-or-float-coerce (n dt)
  "Coerce N per DT, an xsd datatype IRI already known to contain
   \"double\" or \"float\". Split out of NUMERIC-COERCE-ONE so that
   function's decision count stays at its pre-fix shape — this
   one-line choice is the only new branch guard 40's Deviation A
   needed, and inlining it would have split an otherwise-identical
   COND clause in two."
  (coerce n (if (search "double" dt) 'double-float 'single-float)))

(defun parse-decimal-as-rational (lex)
  "Parse an xsd:decimal lexical form (e.g. \"1.0\", \"+2.5\",
   \"123.\") into an exact CL rational. Avoids float precision
   artefacts that show up in SUM/AVG over decimals."
  (let* ((trimmed (string-trim '(#\Space #\Tab) lex))
         (sign (cond ((eql (char trimmed 0) #\-) -1)
                     ((eql (char trimmed 0) #\+) 1)
                     (t 1)))
         (body (if (or (eql (char trimmed 0) #\-)
                       (eql (char trimmed 0) #\+))
                   (subseq trimmed 1)
                   trimmed))
         (dot (position #\. body)))
    (cond
      ((null dot)
       (* sign (handler-case (parse-integer body) (error () (return-from parse-decimal-as-rational nil)))))
      (t
       (let* ((int-part-str (subseq body 0 dot))
              (frac-part-str (subseq body (1+ dot)))
              (int-part (cond ((zerop (length int-part-str)) 0)
                              (t (parse-integer int-part-str))))
              (frac-part (cond ((zerop (length frac-part-str)) 0)
                               (t (parse-integer frac-part-str))))
              (denom (expt 10 (length frac-part-str))))
         (* sign (+ int-part (/ frac-part denom))))))))

(defun numeric-less-p (a b)
  "XNUM:PARSE-XNUM, not READ-FROM-STRING (2026-08-24, security — see
   equality.lisp's NUMERIC-TYPED-LITERAL->NUMBER). XNUM:XPATH-DECIMAL
   clause added the same day (task_2178bf17) — same reasoning as
   NUMERIC-COERCE-ONE just above: an atomized xsd:decimal with an
   integer-valued lexical form is this struct, not a bare number or
   an rdf:literal, and fell to the lexical-compare fallback below
   unrecognised."
  (let ((na (cond ((numberp a) a)
                  ((xnum:xpath-decimal-p a) (xnum:xpath-decimal-value a))
                  ((rdf:literal-p a)
                   (multiple-value-bind (n ok) (parse-xsd-numeric-lexical (rdf:literal-lexical-form a))
                     (and ok (numberp n) n)))
                  (t nil)))
        (nb (cond ((numberp b) b)
                  ((xnum:xpath-decimal-p b) (xnum:xpath-decimal-value b))
                  ((rdf:literal-p b)
                   (multiple-value-bind (n ok) (parse-xsd-numeric-lexical (rdf:literal-lexical-form b))
                     (and ok (numberp n) n)))
                  (t nil))))
    (cond
      ((and (numberp na) (numberp nb)) (< na nb))
      (t
       ;; Fallback: lexical compare
       (string< (princ-to-string a) (princ-to-string b))))))

;;; ===================================================================
;;; HAVING — filter on group results
;;; ===================================================================

(defun eval-having (having-expressions solutions)
  "Apply each HAVING expression as a filter over the post-aggregation
   solution set. Each expression is an XPath IR; a solution passes
   iff every HAVING expression evaluates truthy under it."
  (loop for sol in solutions
        when (every (lambda (expr)
                      (filter-passes-p (substitute-aggregates expr (list sol))
                                       sol))
                    having-expressions)
        collect sol))

(defun project-aggregated-solutions (solutions variables order-by)
  "SOLUTIONS, APPLY-AGGREGATION's for a SELECT whose projection is
   VARIABLES, ordered by ORDER-BY and then projected onto the SELECT's own
   names, each `(:var name)' and `(:proj name expr)'. An aggregated solution
   binds every key of its group (GROUP-KEY-BINDING: a variable key under its
   name, an expression key with no AS under `.gk' and a hash) beside the
   projection, and ORDER BY may name a key the SELECT does not: SPARQL 1.1
   Query, section 18.2.5.1 orders, then section 18.2.5.2 projects, `M :=
   Project(M, PV)'. Until internal record of 2026-11-27 (decision of 2026-11-26; internal record of 2026-11-27 F5) the rows
   kept every key, so DISTINCT compared them and a subquery's key joined
   outside it. VARIABLES :ALL (refused by the parser with GROUP BY) projects
   nothing away."
  (let ((ordered (if order-by (apply-order-by solutions order-by) solutions)))
    (if (eq variables :all)
        ordered
        (let ((names (mapcar (lambda (item)
                               (if (variable-form-p item) (variable-name item) (second item)))
                             variables)))
          (mapcar (lambda (sol)
                    (remove-if-not (lambda (binding) (member (car binding) names :test #'equal))
                                   sol))
                  ordered)))))

(defun project-solutions (solutions variables)
  "Restrict each solution to the requested VARIABLES. If VARIABLES
   is :ALL, pass through unchanged. Projection items can be:
     - (:var name)          → carry the variable's binding
     - (:proj name expr)    → bind name to the expr's value
   The :proj case lets non-aggregated `(expr AS ?x)` projection
   work in non-grouped queries (e.g. `SELECT (?a + ?b AS ?sum) {...}`).

   v0.18: rebind `*bnode-row-cache*` per row so BNODE(label) returns
   the same bnode within a row and distinct bnodes across rows
   (W3C bnode01 — §17.4.2.9 'BNODE returns the same node for the
   same string for the duration of one solution').

   @grammar/Scope-of-AS-in-projection — v0.18.11 (projexp03)
   Each (:proj name expr) binding is in lexical scope for SUBSEQUENT
   projection items, so `SELECT ?x ((?y+?z) AS ?sum) ((2*?sum) AS
   ?twice)` works.
   SITES: this accumulator, and main.lisp's
   SP-CHECK-AGGREGATE-PROJECTION, whose VISIBLE set must grow in the
   same order for the same reason — it rejects projections that name
   a non-group variable, and an earlier AS name is exactly such a
   name made legal by this rule. (Until 2026-08-25 this docstring
   claimed the accumulator was 'the only site — single-file topic';
   that stopped being true the moment the parser grew an opinion
   about which projected names are in scope.)"
  (cond
    ;; SELECT * projects the in-scope VARIABLES: a blank node's placeholder
    ;; (`[]', `_:b', a reified triple's or annotation's reifier, named
    ;; `.anonN' / `.bnode_b' by the parser) is none, so its binding goes.
    ;; Measured by internal record of 2026-12-07: every sparql12 eval-triple-terms SELECT * with
    ;; an anonymous reifier answered an extra ?.anonN column.
    ((eq variables :all)
     (if (some (lambda (sol) (some (lambda (b) (template-bnode-var-name-p (car b))) sol))
               solutions)
         (mapcar (lambda (sol)
                   (remove-if (lambda (b) (template-bnode-var-name-p (car b))) sol))
                 solutions)
         solutions))
    (t
     (mapcar
      (lambda (sol)
        (let ((*bnode-row-cache* (make-hash-table :test 'equal))
              (acc sol)
              (out nil))
          (dolist (item variables)
            (let ((binding
                    (cond
                      ((variable-form-p item)
                       (let ((name (variable-name item)))
                         (and (solution-bound-p acc name)
                              (cons name
                                    (solution-lookup acc name)))))
                      ((proj-form-p item)
                       (let ((name (second item))
                             (expr (third item)))
                         (let ((val (eval-form-on-solution expr acc)))
                           ;; v0.9.6: wrap CL-native result back to an
                           ;; RDF term before binding — same seam as
                           ;; eval-bind. Without this, function results
                           ;; (CONCAT, CEIL, IF, …) leak as bare CL
                           ;; values and fail SPARQL Results compare.
                           ;;
                           ;; v0.18: skip wrap when EXPR is bare
                           ;; `(:variable name)` — `(?v AS ?alias)`. The
                           ;; value came from the solution; an IRI's
                           ;; CL-string would be wrong-wrapped as a
                           ;; plain literal (subset-01).
                           (when val
                             (cons name
                                   (cond
                                     ((and (consp expr)
                                           (eq (first expr) :variable))
                                      val)
                                     (t (xpath-result-to-term val expr))))))))
                      (t nil))))
              (when binding
                (push binding out)
                ;; v0.18.11: thread newly-bound projection vars back
                ;; into the accumulator so later (proj …) items can
                ;; reference them — `SELECT ?x ((?y+?z) AS ?sum)
                ;;                      ((2*?sum) AS ?twice)`
                ;; (W3C projexp03). The spec calls this 'scope-of-AS'
                ;; — projection assignments are in lexical scope for
                ;; subsequent items in the same projection list.
                (setf acc (solution-bind acc (car binding) (cdr binding))))))
          (nreverse out)))
      solutions))))

(defun order-then-project-solutions (solutions variables order-by)
  "SOLUTIONS, a SELECT's with nothing aggregated, ordered by ORDER-BY and
   projected onto VARIABLES (PROJECT-SOLUTIONS). SPARQL 1.1 Query, section
   18.2.4.4 extends each solution by the SELECT's (expr AS ?v), section
   18.2.5.1 orders, and only then section 18.2.5.2 projects, `M := Project(M,
   PV)': so each projected row is ordered as itself laid over its whole
   solution, and ORDER BY reads an AS name and a variable the SELECT drops
   alike. Until internal record of 2026-11-27 (decision of 2026-11-27; internal record of 2026-11-27 F3) the projected rows
   were ordered, so an ORDER BY on a dropped variable sorted on an unbound
   value and the rows kept WHERE's order. An aggregated SELECT's counterpart
   is PROJECT-AGGREGATED-SOLUTIONS."
  (let ((rows (project-solutions solutions variables)))
    (if order-by
        (mapcar #'car
                (apply-order-by (mapcar (lambda (row solution) (cons row (append row solution)))
                                        rows solutions)
                                order-by :key #'cdr))
        rows)))

(defun apply-solution-modifiers (solutions offset limit)
  "Drop the first OFFSET, then take at most LIMIT."
  (let* ((after-offset (if (and offset (plusp offset))
                            (nthcdr offset solutions)
                            solutions))
         (after-limit (if limit
                          (subseq after-offset 0
                                   (min limit (length after-offset)))
                          after-offset)))
    after-limit))

;;; ===================================================================
;;; Group-pattern evaluation
;;; ===================================================================

(defun %always-bound-vars (solutions)
  "The variables every solution in SOLUTIONS binds (NIL for none)."
  (when solutions
    (let ((vars (mapcar #'car (first solutions))))
      (dolist (s (rest solutions) vars)
        (setf vars (remove-if-not (lambda (v) (solution-bound-p s v)) vars))
        (unless vars (return nil))))))

(defun %ask-join-rows (left-count right)
  "Ask the host's ledger (DOM:METER-ASK) for the rows LEFT-COUNT solutions
   joined with each of RIGHT may build, before they are built (internal record of 2026-12-17): a
   row's list cell, 16 bytes, and each binding merged into it, an alist entry
   of two cells, 32 — RIGHT's first solution taken as the measure of each.
   With no ledger, one test. HASH-JOIN and EVAL-VALUES ask it."
  (cl-xml-vocabularies/dom:meter-ask
   (* left-count (length right) (+ 16 (* 32 (length (first right)))))
   "a SPARQL join"))

(defun hash-join (left right merge)
  "Join(LEFT, RIGHT) — SPARQL 1.1 Query §18.5: `Join(Ω1, Ω2) = { merge(μ1,
   μ2) | μ1 in Ω1 and μ2 in Ω2, and μ1 and μ2 are compatible }' — with
   MERGE the caller's merge-or-NIL of two solutions, in nested-loop order
   (each LEFT solution's merges in RIGHT's order).

   Through a hash table on the variables BOTH sides bind in every
   solution: two solutions whose terms differ on one of those are
   incompatible (different RDF:TERM-KEYs are never RDF:TERM=), so only a
   pair sharing the key is offered to MERGE, which still decides. With no
   such variable it is the nested loop. Added 2026-10-22 (afl-tog T3):
   the test-outcome graph's latest-outcome subquery (58,579 rows) joined a
   2,043-row pattern by nested loop, 120 M pairs, 15 s; classes-by-corpus,
   91 s.

   The merges it may build are asked of the host's ledger first
   (%ASK-JOIN-ROWS, internal record of 2026-12-17): the nested loop's whole product before it
   starts, the keyed join's per left solution."
  (let ((keys (intersection (%always-bound-vars left) (%always-bound-vars right)
                            :test #'equal)))
    (flet ((key (solution)
             (mapcar (lambda (v) (rdf::term-key (solution-lookup solution v))) keys)))
      (if (null keys)
          (progn
            (%ask-join-rows (length left) right)
            (loop for la in left
                  nconc (loop for rb in right
                              for merged = (funcall merge la rb)
                              when merged collect merged)))
          (let ((table (make-hash-table :test 'equal)))
            (dolist (rb (reverse right))
              (push rb (gethash (key rb) table)))
            (loop for la in left
                  for candidates = (gethash (key la) table)
                  do (%ask-join-rows 1 candidates)
                  nconc (loop for rb in candidates
                              for merged = (funcall merge la rb)
                              when merged collect merged)))))))

(defun sparql-join (left right)
  "SPARQL Join: cross-product of LEFT × RIGHT keeping only
   compatible pairs (no conflicting variable bindings) and merging
   their bindings. Per SPARQL §18.5 — by HASH-JOIN since 2026-10-22."
  (hash-join left right #'merge-compatible-solutions))

(defun merge-compatible-solutions (a b)
  "Return the merged solution mapping if A and B are compatible
   (every shared variable binds to the same term), or NIL if
   incompatible."
  (let ((merged a))
    (dolist (binding b)
      (let* ((name (car binding))
             (val (cdr binding)))
        (cond
          ((solution-bound-p merged name)
           (unless (rdf:term= (solution-lookup merged name) val)
             (return-from merge-compatible-solutions nil)))
          (t (setf merged (solution-bind merged name val))))))
    merged))

(defun eval-group-pattern (clauses ds initial-solutions)
  "Process CLAUSES per SPARQL §18.2.2.2 — FILTERs are deferred to
   after all binding clauses are processed (they're scoped to the
   entire enclosing group, regardless of source position; W3C
   filter-placement-2 / filter-placement-3 are the canonical
   regression case). Non-filter clauses run left-to-right so BIND
   sees its dependencies and OPTIONAL's left-outer-join is properly
   anchored against earlier solutions."
  (let ((binding-solutions initial-solutions)
        (filters nil))
    (dolist (clause clauses)
      (cond
        ((filter-form-p clause)
         ;; Collect filters; apply after binding clauses.
         (push (second clause) filters))
        (t
         (setf binding-solutions
               (cond
                 ((bgp-form-p clause)
                  (eval-bgp (rest clause) ds binding-solutions))
                 ((and (consp clause) (eq (car clause) :group))
                  ;; Nested `{P}` whose inner contains a FILTER —
                  ;; evaluate as its own group (so the filter scopes
                  ;; to inner only), then join with running solutions.
                  ;; SPARQL §18.2.2.6 Translate Group Graph Pattern.
                  (let ((inner-solutions
                          (eval-group-pattern (second clause) ds (list nil))))
                    (sparql-join binding-solutions inner-solutions)))
                 ((optional-form-p clause)
                  (eval-optional (second clause) ds binding-solutions))
                 ((union-form-p clause)
                  (eval-union (second clause) (third clause) ds binding-solutions))
                 ((minus-form-p clause)
                  (eval-minus (second clause) ds binding-solutions))
                 ((bind-form-p clause)
                  (eval-bind (second clause) (third clause) binding-solutions))
                 ((values-form-p clause)
                  (eval-values (second clause) (third clause) binding-solutions))
                 ((subquery-form-p clause)
                  (eval-subquery (second clause) ds binding-solutions))
                 ((graph-clause-form-p clause)
                  (eval-graph-clause (second clause) (third clause) ds binding-solutions))
                 (t (error 'sparql-internal-error
                           :message (format nil
                                            "unknown group-pattern clause: ~S"
                                            (car clause)))))))))
    ;; Apply all deferred filters in source-document order (reverse
    ;; of the push-collected list). Multiple FILTERs combine as
    ;; conjunction — each restricts the running solution set further.
    (dolist (filter-expr (nreverse filters))
      (setf binding-solutions
            (eval-filter filter-expr ds binding-solutions)))
    binding-solutions))

;;; ===================================================================
;;; BGP — basic graph pattern
;;; ===================================================================

(defun eval-bgp (triple-patterns active-graph solutions)
  "For each pattern, extend each existing solution with consistent
   matches. Conjunctive — every pattern must be satisfied."
  (let ((current solutions))
    (dolist (pat triple-patterns current)
      (setf current (extend-solutions-by-pattern pat *current-graph* current)))))

(defun extend-solutions-by-pattern (pattern active-graph solutions)
  "For one triple pattern, generate the cross-product with current
   solutions: each existing solution × each compatible triple match."
  (loop for sol in solutions
        nconc (extend-one-solution-by-pattern pattern active-graph sol)))

(defun extend-one-solution-by-pattern (pattern active-graph solution)
  "Substitute SOLUTION's bindings into PATTERN, find matching
   triples, return the list of extended solutions (one per match)."
  (let* ((s-pat (first pattern))
         (p-pat (second pattern))
         (o-pat (third pattern))
         (s-bound (resolve-pattern-slot s-pat solution))
         (p-bound (resolve-pattern-slot p-pat solution))
         (o-bound (resolve-pattern-slot o-pat solution)))
    (cond
      ;; Property path predicate — dispatch to path evaluator
      ((path-form-p p-pat)
       (let ((pairs (eval-path-bindings p-pat s-bound o-bound active-graph)))
         (loop for pair in pairs
               nconc (multiple-value-bind (ok new-sol)
                         (try-extend-path solution s-pat o-pat
                                          (car pair) (cdr pair))
                       (when ok (list new-sol))))))
      (t
       (let ((matches (rdf:graph-match
                       active-graph
                       :subject   (slot-or-wildcard s-bound s-pat)
                       :predicate (slot-or-wildcard p-bound p-pat)
                       :object    (slot-or-wildcard o-bound o-pat))))
         ;; v0.18: try-extend returns (values OK? SOL). A ground BGP
         ;; triple match against a NIL solution returns (T NIL) —
         ;; legitimate empty mapping that must collect, NOT the
         ;; inconsistency signal.
         (loop for triple in matches
               nconc (multiple-value-bind (ok new-sol)
                         (try-extend solution
                                     pattern
                                     (rdf:triple-subject triple)
                                     (rdf:triple-predicate triple)
                                     (rdf:triple-object triple))
                       (when ok (list new-sol)))))))))

(defun try-extend-path (solution s-pat o-pat s-actual o-actual)
  "Like try-extend but for path patterns (no predicate slot — paths
   don't bind a predicate variable). Returns (values OK? SOL) — same
   contract as try-extend (v0.18 fix for ground-pattern-against-unit-
   solution). W3C pp08 / pp36 (ground-IRI to ground-IRI paths) hit
   this case."
  (multiple-value-bind (ok1 acc1) (extend-or-check solution s-pat s-actual)
    (unless ok1 (return-from try-extend-path (values nil nil)))
    (multiple-value-bind (ok2 acc2) (extend-or-check acc1 o-pat o-actual)
      (cond
        (ok2 (values t acc2))
        (t (values nil nil))))))

;;; ===================================================================
;;; Property-path evaluator (SPARQL 1.1 §18.1.7)
;;; ===================================================================
;;;
;;; eval-path-bindings(PATH, S-BOUND, O-BOUND, GRAPH) returns a list
;;; of (s . o) pairs satisfying PATH. S-BOUND / O-BOUND are concrete
;;; terms (when known) or NIL (wildcard).
;;;
;;; The implementation is the algebra-recursive form: each operator
;;; recurses into its children with the same / inverse / wildcard
;;; constraints, then composes the results. Transitive closures are
;;; computed via BFS with seen-set termination.

(defun eval-path-bindings (path s-bound o-bound active-graph)
  "Return list of (s . o) cons cells for PATH (using S-BOUND/O-BOUND
   constraints when given, NIL = wildcard)."
  (cond
    ((stringp path) (path-iri-pairs path s-bound o-bound active-graph))
    ((and (consp path) (eq (car path) :path-mod))
     (let ((sub (second path)) (mod (third path)))
       (case mod
         (:star (path-star-pairs sub s-bound o-bound active-graph))
         (:plus (path-plus-pairs sub s-bound o-bound active-graph))
         (:question (path-question-pairs sub s-bound o-bound active-graph))
         (t (error 'sparql-internal-error
                   :message (format nil "unknown path mod: ~S" mod))))))
    ((and (consp path) (eq (car path) :path-seq))
     (path-seq-pairs (rest path) s-bound o-bound active-graph))
    ((and (consp path) (eq (car path) :path-alt))
     (loop for branch in (rest path)
           nconc (eval-path-bindings branch s-bound o-bound active-graph)))
    ((and (consp path) (eq (car path) :path-inverse))
     (mapcar (lambda (pair) (cons (cdr pair) (car pair)))
             (eval-path-bindings (second path) o-bound s-bound active-graph)))
    ((and (consp path) (eq (car path) :path-neg))
     (path-neg-pairs (rest path) s-bound o-bound active-graph))
    (t (error 'sparql-internal-error
              :message (format nil "unsupported path form: ~S" path)))))

(defun path-iri-pairs (iri s-bound o-bound active-graph)
  "Single-hop predicate. Match triples (s, iri, o) consistent with
   bounds."
  (loop for tr in (rdf:graph-match active-graph
                                    :subject s-bound
                                    :predicate iri
                                    :object o-bound)
        collect (cons (rdf:triple-subject tr) (rdf:triple-object tr))))

(defun zero-length-path-pairs (s-bound o-bound active-graph)
  "Per SPARQL §18.1.7 ZeroLengthPath: emit (x, x) for every node x
   in the graph that is consistent with the bounds."
  (let ((out nil))
    (cond
      ((and s-bound o-bound)
       (when (rdf:term= s-bound o-bound)
         (push (cons s-bound s-bound) out)))
      (s-bound (push (cons s-bound s-bound) out))
      (o-bound (push (cons o-bound o-bound) out))
      (t
       (dolist (n (graph-all-nodes active-graph))
         (push (cons n n) out))))
    out))

(defun path-question-pairs (sub s-bound o-bound active-graph)
  "p? — zero-or-one. Zero-step pairs (x, x) for any x; plus one-step
   pairs from the sub-path. Per SPARQL §18.1.7 the result is a set
   of distinct (s, o) pairs — multiple distinct one-step paths to
   the same target collapse (W3C pp28a, the diamond-with-loop case
   has :a→:b→:z and :a→:c→:z both arriving at ?t=:z; the `?`
   answer set should have :z exactly once)."
  (let ((seen (make-hash-table :test 'equal))
        (out nil))
    (dolist (p (append (zero-length-path-pairs s-bound o-bound active-graph)
                       (eval-path-bindings sub s-bound o-bound active-graph)))
      (let ((key (path-pair-key p)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push p out))))
    (nreverse out)))

(defun path-star-pairs (sub s-bound o-bound active-graph)
  "p* — zero-or-more. Reflexive transitive closure."
  (let ((zero (zero-length-path-pairs s-bound o-bound active-graph))
        (more (path-plus-pairs sub s-bound o-bound active-graph))
        (seen (make-hash-table :test 'equal))
        (out nil))
    (dolist (p (append zero more))
      (let ((key (path-pair-key p)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push p out))))
    (nreverse out)))

(defun path-plus-pairs (sub s-bound o-bound active-graph)
  "p+ — one-or-more. Transitive closure (excluding zero-step).
   Per SPARQL §18.1.7 ArbitraryLengthPath, the result is a set of
   distinct (s, o) pairs — multiple distinct paths between the same
   endpoints collapse to a single pair (W3C pp12).

   With only the OBJECT bound it walks backward from the object:
   SPARQL 1.1 Query §18.4, Evaluation of OneOrMorePath,
   eval(Path(vx:var, OneOrMorePath(path), y:term)) = eval(Path(y:term,
   OneOrMorePath(inv(path)), vx)) — the subject-bound walk of the inverse
   path, each pair swapped back. Filtering the forward closure instead
   closed the whole relation (internal record of 2026-11-20, internal record of 2026-11-22). PATH-STAR-PAIRS
   reaches it through here."
  (when (and o-bound (not s-bound))
    (return-from path-plus-pairs
      (mapcar (lambda (pair) (cons (cdr pair) (car pair)))
              (path-plus-pairs (list :path-inverse sub) o-bound nil active-graph))))
  ;; BFS: start with one-step pairs, extend by sub at each step,
  ;; keep seen-set, terminate when no new pairs.
  (let* ((current (eval-path-bindings sub s-bound nil active-graph))
         (seen (make-hash-table :test 'equal))
         (frontier-by-source (make-hash-table :test 'equal))
         (out nil))
    ;; v0.18: dedup the seed `current` too — the path step can return
    ;; multiple paths between the same endpoints (e.g. `:p1/:p2` from
    ;; in:a to in:c via both in:b and in:d). Earlier we set seen but
    ;; didn't check it in this initial loop, so duplicates leaked
    ;; through.
    (dolist (p current)
      (let ((key (path-pair-key p)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push p out)
          (push (cdr p) (gethash (car p) frontier-by-source)))))
    ;; Iteratively extend each frontier mid → mid' via sub.
    (loop
      (let ((new-pairs nil))
        (loop for src being the hash-keys of frontier-by-source
              do (dolist (mid (gethash src frontier-by-source))
                   (let ((extensions (eval-path-bindings sub mid nil active-graph)))
                     (dolist (ext extensions)
                       (let* ((target (cdr ext))
                              (new-pair (cons src target))
                              (key (path-pair-key new-pair)))
                         (unless (gethash key seen)
                           (setf (gethash key seen) t)
                           (push new-pair new-pairs)))))))
        (when (null new-pairs) (return))
        (let ((next-frontier (make-hash-table :test 'equal)))
          (dolist (p new-pairs)
            (push p out)
            (push (cdr p) (gethash (car p) next-frontier)))
          (setf frontier-by-source next-frontier))))
    ;; Apply final filter for o-bound
    (cond
      (o-bound (remove-if-not (lambda (p) (rdf:term= (cdr p) o-bound)) out))
      (t (nreverse out)))))

(defun path-seq-pairs (paths s-bound o-bound active-graph)
  "p1/p2/... — sequence join via intermediate values.

   With only the OBJECT bound it walks right to left from the object: the
   last step with the object given, then the steps before it with each of
   that step's subjects as their object. SPARQL 1.1 Query §18.4, Evaluation
   of Sequence Property Path, defines the sequence as a Join of its steps'
   evaluations, which may be taken in either order: the same multiset of
   pairs, without scanning the first step's predicate whole (internal record of 2026-11-22's
   fourth finding, internal record of 2026-11-22). Every other binding joins left to right from
   the subject."
  (cond
    ((null paths) nil)
    ((null (rest paths))
     (eval-path-bindings (first paths) s-bound o-bound active-graph))
    ((and o-bound (not s-bound))
     (let ((right (eval-path-bindings (car (last paths)) nil o-bound active-graph))
           (out nil))
       (dolist (rp right)
         (dolist (lp (path-seq-pairs (butlast paths) nil (car rp) active-graph))
           (push (cons (car lp) (cdr rp)) out)))
       (nreverse out)))
    (t
     (let ((left (eval-path-bindings (first paths) s-bound nil active-graph))
           (out nil))
       (dolist (lp left)
         (let ((rights (path-seq-pairs (rest paths) (cdr lp) o-bound active-graph)))
           (dolist (rp rights)
             (push (cons (car lp) (cdr rp)) out))))
       (nreverse out)))))

(defun path-neg-pairs (forbidden-paths s-bound o-bound active-graph)
  "!(p1|p2|...) — a negated property set. Each member is a plain IRI or
   (:path-inverse iri) — no nested operators (the grammar's
   PathOneInPropertySet).

   SPARQL 1.1 Query §18.2.2.3, Translate Property Path Expressions:
   `!(:iri1|...|:irin)' is `NPS({:iri1 ... :irin})',
   `!(^:iri1|...|^:irin)' is `inv(NPS({:iri1 ... :irin}))', and
   `!(:iri1|...|:irii|^:irii+1|...|^:irim)' is `alt(NPS({:iri1 ...:irii}),
   inv(NPS({:irii+1, ..., :irim})) )'. So the forward members' NPS is asked
   with the bounds as given, the inverse members' with them exchanged and
   each pair swapped back, and a set holding both is the Union of the two.
   An inverse member is never a forward exclusion (internal record of 2026-11-22's fourth
   finding, internal record of 2026-11-22)."
  (let ((forward (remove-if-not #'stringp forbidden-paths))
        (inverse (loop for p in forbidden-paths
                       when (and (consp p) (eq (car p) :path-inverse)
                                 (stringp (second p)))
                         collect (second p))))
    (nconc (when (or forward (null inverse))
             (path-nps-pairs forward s-bound o-bound active-graph))
           (when inverse
             (mapcar (lambda (pair) (cons (cdr pair) (car pair)))
                     (path-nps-pairs inverse o-bound s-bound active-graph))))))

(defun path-nps-pairs (excluded s-bound o-bound active-graph)
  "NPS(EXCLUDED): the (s . o) pairs one hop joins by a predicate not in
   EXCLUDED, consistent with the bounds. SPARQL 1.1 Query §18.4, Evaluation
   of NegatedPropertySet: `eval(Path(x, NPS(S), y)) = { μ | ∃ triple(μ'(μ,x),
   p, μ'(μ,y)) in G, such that the IRI of p ∉ S }' — a SET: a pair two such
   predicates join comes once, in the order first found."
  (let ((seen (make-hash-table :test 'equal)))
    (loop for tr in (rdf:graph-match active-graph
                                      :subject s-bound
                                      :object o-bound)
          for pair = (cons (rdf:triple-subject tr) (rdf:triple-object tr))
          for key = (path-pair-key pair)
          unless (or (member (rdf:triple-predicate tr) excluded :test #'equal)
                     (gethash key seen))
            do (setf (gethash key seen) t)
            and collect pair)))

(defun path-pair-key (pair)
  "String key uniquely identifying (s . o) for dedup."
  (with-output-to-string (s)
    (path-render-term s (car pair))
    (write-char #\| s)
    (path-render-term s (cdr pair))))

(defun path-render-term (stream term)
  (cond
    ((stringp term) (format stream "<~A>" term))
    ((rdf:literal-p term)
     (format stream "\"~A\"^^~A@~A~@[--~A~]"   ; the base direction too (internal record of 2026-12-08)
             (rdf:literal-lexical-form term)
             (or (rdf:literal-datatype term) "")
             (or (rdf:literal-language term) "")
             (rdf:literal-direction term)))
    ((rdf:blank-node-p term)
     (format stream "_:~A" (rdf:blank-node-label term)))
    (t (format stream "~S" term))))

(defun graph-all-nodes (active-graph)
  "Every distinct node (subject or object) in GRAPH. Used by
   ZeroLengthPath when both endpoints are wildcards."
  (let ((seen (make-hash-table :test 'equal)))
    (rdf:do-triples (tr active-graph)
      (let ((s (rdf:triple-subject tr))
            (o (rdf:triple-object tr)))
        (setf (gethash (path-render-term-key s) seen) s)
        (setf (gethash (path-render-term-key o) seen) o)))
    (loop for v being the hash-values of seen collect v)))

(defun path-render-term-key (term)
  (with-output-to-string (s) (path-render-term s term)))

(defun resolve-pattern-slot (slot solution)
  "If SLOT is a variable bound in SOLUTION, return the bound term.
   If SLOT is a variable not yet bound, return NIL (signalling
   wildcard to the matcher). Otherwise (concrete term), return as-is.
   A triple-term pattern (:triple-term S P O) resolves to the triple term
   its components resolve to, or NIL while any of them is unbound — the
   match then checks it component-wise (EXTEND-OR-CHECK; internal record of 2026-12-07)."
  (cond
    ((variable-form-p slot)
     (let ((name (variable-name slot)))
       (if (solution-bound-p solution name)
           (solution-lookup solution name)
           nil)))
    ((triple-term-pattern-p slot)
     (destructuring-bind (s p o) (rest slot)
       (let ((rs (resolve-pattern-slot s solution))
             (rp (resolve-pattern-slot p solution))
             (ro (resolve-pattern-slot o solution)))
         (and rs (stringp rp) ro
              (rdf:make-triple :subject rs :predicate rp :object ro)))))
    (t slot)))

(defun slot-or-wildcard (resolved original)
  "Decide what to pass to graph-match for this slot. RESOLVED is
   the value returned by resolve-pattern-slot — either NIL (wildcard
   for unbound variable), or a term (concrete or substituted-bound).
   ORIGINAL is the pattern's original slot. A triple-term pattern is a
   variable's kind of slot: its resolved term, or the wildcard
   (internal record of 2026-12-07)."
  (cond
    ((variable-form-p original) resolved)  ; nil or substituted term
    ((triple-term-pattern-p original) resolved)
    (t original)))

(defun try-extend (solution pattern matched-s matched-p matched-o)
  "Given a triple that matched the pattern (under SOLUTION's
   substitution), return (values OK? NEW-SOLUTION). OK? is T to
   continue, NIL for inconsistency. NEW-SOLUTION is the (possibly
   extended) solution alist on success — possibly NIL when the
   match was fully-ground and the input solution was the unit
   mapping.

   Pre-v0.18 returned a single value (alist or NIL-for-inconsistent),
   which broke for ground BGP matches against a NIL input: caller's
   `(when new-sol ...)` filtered the match out. v0.18 makes the
   contract explicit (matching `extend-or-check`'s shape). Call sites
   that only need the consistency bit can ignore the second value."
  (let* ((s-pat (first pattern))
         (p-pat (second pattern))
         (o-pat (third pattern)))
    (multiple-value-bind (ok1 acc1) (extend-or-check solution s-pat matched-s)
      (unless ok1 (return-from try-extend (values nil nil)))
      (multiple-value-bind (ok2 acc2) (extend-or-check acc1 p-pat matched-p)
        (unless ok2 (return-from try-extend (values nil nil)))
        (multiple-value-bind (ok3 acc3) (extend-or-check acc2 o-pat matched-o)
          (cond
            (ok3 (values t acc3))
            (t (values nil nil))))))))

(defun extend-or-check (solution pattern-slot matched-term)
  "Returns (values OK? NEW-SOLUTION). OK? is T to continue, NIL
   for inconsistency."
  (cond
    ((variable-form-p pattern-slot)
     (let ((name (variable-name pattern-slot)))
       (cond
         ((solution-bound-p solution name)
          ;; Verify consistency with existing binding
          (let ((existing (solution-lookup solution name)))
            (cond
              ((rdf:term= existing matched-term)
               (values t solution))
              (t (values nil nil)))))
         (t
          ;; New binding
          (values t (solution-bind solution name matched-term))))))
    ;; A triple-term pattern (internal record of 2026-12-07): the matched term is a triple
    ;; term whose components extend or check the pattern's, in turn
    ((triple-term-pattern-p pattern-slot)
     (cond
       ((not (rdf:triple-p matched-term)) (values nil nil))
       (t
        ;; a concrete component inside the pattern was never matched by
        ;; an index, so it is compared here
        (flet ((component (sol slot term)
                 (if (or (variable-form-p slot) (triple-term-pattern-p slot))
                     (extend-or-check sol slot term)
                     (if (rdf:term= slot term) (values t sol) (values nil nil)))))
          (destructuring-bind (s p o) (rest pattern-slot)
            (multiple-value-bind (ok1 acc1)
                (component solution s (rdf:triple-subject matched-term))
              (unless ok1 (return-from extend-or-check (values nil nil)))
              (multiple-value-bind (ok2 acc2)
                  (component acc1 p (rdf:triple-predicate matched-term))
                (unless ok2 (return-from extend-or-check (values nil nil)))
                (component acc2 o (rdf:triple-object matched-term)))))))))
    ;; Concrete slot — graph-match already enforced equality at the
    ;; index level; nothing to bind, nothing to check
    (t (values t solution))))

;;; ===================================================================
;;; FILTER
;;; ===================================================================

(defvar *filter-passes-dataset* nil
  "Dataset bound by the filter caller so resolve-embedded-exists can
   evaluate inner group patterns. NIL when no embedded exists are
   present (the common case) — no functional impact then.

   Defined BEFORE EVAL-FILTER, its first binder. It used to follow
   it, so EVAL-FILTER's LET compiled LEXICAL (SBCL style-warning
   \"using the lexical binding\") and FILTER-PASSES-P read NIL there:
   an embedded EXISTS on that path answered false whatever the data.
   ALGEBRA-EVAL-FILTER, compiled later, always bound it dynamically.")

(defun eval-filter (expression ds solutions)
  "Restrict SOLUTIONS to those for which EXPRESSION evaluates true.
   EXPRESSION is normally an XPath IR (predicate over the running
   solution's bindings). v0.2 adds two sentinel shapes:
     (:exists group-pattern)      — keep iff inner has ≥1 solution
     (:not-exists group-pattern)  — keep iff inner has 0 solutions"
  (cond
    ((and (consp expression) (eq (car expression) :exists))
     (loop for sol in solutions
           when (eval-group-pattern (second expression) ds (list sol))
           collect sol))
    ((and (consp expression) (eq (car expression) :not-exists))
     (loop for sol in solutions
           unless (eval-group-pattern (second expression) ds (list sol))
           collect sol))
    (t
     (let ((*filter-passes-dataset* ds))
       (loop for sol in solutions
             when (filter-passes-p expression sol)
             collect sol)))))

;; @grammar/SPARQL-term-shadow — see main.lisp's SHADOW-ARG-IF-VARIABLE
;; for the canonical SITES list. Same bug, same fix: NAME is a symbol
;; for every real (unprefixed) SPARQL variable, not a string — the
;; STRINGP-only guard made this walk collect nothing for a real query,
;; so the NIL-prebinding below never ran (silently masked rather than
;; erroring, because an unbound variable that never got prebound just
;; stayed unbound in the env, which XPDY0002 would have caught — worth
;; confirming this class of case is still exercised after the fix
;; rather than assuming the mask was benign).
(defun collect-variable-references (expression)
  "Walk EXPRESSION (the parsed XPath IR) and collect every variable
   name referenced via (:variable name) forms, where NAME is a symbol
   or a (prefixed-XQuery-shape) string — normalised to a STRING here
   so callers (TERM-SHADOW-BASE-NAME, SOLUTION-BOUND-P) keep comparing
   against the same string-keyed solution alist they always have.
   Used to pre-bind unbound SPARQL variables to the empty sequence so
   XPath predicates like empty($x) / not(exists($x)) — the SPARQL
   !bound idiom — don't raise XPDY0002 on unbound variables."
  (let ((names nil))
    (labels ((walk (form)
               (cond
                 ((and (consp form) (eq (car form) :variable) (second form)
                       (or (symbolp (second form)) (stringp (second form))))
                  (pushnew (string (second form)) names :test #'string=))
                 ((consp form)
                  (walk (car form)) (walk (cdr form))))))
      (walk expression))
    names))

(defun resolve-embedded-exists (expression solution ds)
  "Walk EXPRESSION; for every embedded (:exists pattern) or
   (:not-exists pattern) sub-form, evaluate the pattern against the
   current SOLUTION and substitute a literal fn:true() / fn:false()
   IR node. Leaves the rest of the expression untouched.

   This lets EXISTS / NOT EXISTS appear anywhere inside a FILTER
   expression body (subset-02 shape: `FILTER ( ?s1 = ?s2 || NOT
   EXISTS { ... } )`) rather than only as the top-level form.
   §17.4.1.5."
  (cond
    ((atom expression) expression)
    ((and (consp expression) (eq (car expression) :exists))
     (let ((holds (and ds (eval-group-pattern (second expression) ds (list solution)))))
       (if holds
           '((:qfunc "fn" "true"))
           '((:qfunc "fn" "false")))))
    ((and (consp expression) (eq (car expression) :not-exists))
     (let ((holds (and ds (eval-group-pattern (second expression) ds (list solution)))))
       (if holds
           '((:qfunc "fn" "false"))
           '((:qfunc "fn" "true")))))
    (t
     (cons (resolve-embedded-exists (car expression) solution ds)
           (resolve-embedded-exists (cdr expression) solution ds)))))

(defun filter-passes-p (expression solution)
  "Evaluate EXPRESSION as XPath against an env that binds each of
   SOLUTION's variables. Variables referenced in the expression but
   unbound in the solution are bound to the empty sequence — that's
   how !bound(?x) is expressed in v0.1 (e.g. empty($x)).

   v0.13: cleanroom-audit applied. Layer 5 (SPARQL eval) catches
   only the spec-mandated drop-solution classes:
     - sparql-runtime-error  (SPARQL-side type / arity / domain / cast)
     - eval:xpath-evaluation-error  (XPath-side spec runtime errors:
                                     XPTY type errors, XPDY dynamic
                                     errors, FORG / FOAR / FOCA function
                                     errors). The XPath layer owns
                                     classifying these — guard moved
                                     down from the SPARQL boundary.

   Per SPARQL §17.2 @these-drop-the-solution these all drop the solution. Anything else
   (CL-level bugs, our internal errors) propagates.

   v0.18.10: embedded (:exists / :not-exists pattern) sentinels —
   produced by the parser for inline FILTER EXISTS / FILTER NOT EXISTS
   in expression context — get resolved per-solution before the XPath
   eval runs."
  (let ((resolved (resolve-embedded-exists expression solution
                                           *filter-passes-dataset*)))
    (handler-case
        (let ((eval:*arithmetic-strict-mode* t)
              ;; v0.18.18: bind EBV mode to :sparql so the
              ;; xt:xpath-effective-boolean-value dispatcher routes
              ;; NIL (unbound-variable result) through the SPARQL
              ;; extension, which signals sparql-type-error per
              ;; SPARQL 1.1 §17.2 @caught-by-handler-case. Caught by the handler-case below and used to
              ;; drop the solution. W3C dawg-bev-6.
              (cl-xml-vocabularies/types:*ebv-mode* :sparql)
              (env (build-sparql-xpath-env resolved solution)))
          ;; one solution: BNODE(label)'s table its own (internal record of 2026-11-25)
          (let ((result (with-solution-bnodes (eval:eval-xpath-ir resolved env))))
            (xpath-truthy-p result)))
      (sparql-runtime-error () nil)
      (eval:xpath-evaluation-error () nil))))

(defparameter +sparql-namespace-packages+
  ;; NECESSARY by name: com.afluentlife.sparql-fn is a code package, the
  ;; builtins' implementations, and no namespace's home (no URI to register)
  (list* (cons "sparql" (find-package "com.afluentlife.sparql-fn"))
         eval::+default-namespace-packages+)
  "BUILD-SPARQL-XPATH-ENV's prefix table: `sparql' the SPARQL builtins'
   package itself, then the engine's own default table — fn, math, map,
   array and the default function namespace by their namespace URIs, found
   through the registry when a call resolves
   (EVAL::FUNCTION-NAMESPACE-PACKAGE). ONE list for every FILTER, so the
   call-site memo's EQ guard on the table holds across solutions. Until
   internal record of 2026-11-20 (decision of 2026-11-19) a literal of seven rows naming every home by its
   package NAME, outside internal record of 2026-11-19's census. Until internal record of 2026-11-27 (decision of 2026-11-26)
   a row `xsd' named the builtins' package too, for the casts; nothing read
   it. A cast in query text is a call of an XML Schema IRI, which the parser
   makes sparql:cast (internal record of 2026-11-26); and an `xsd:' call that reaches the
   evaluator is cast by RESOLVE-FUNCTION, which consults no table for a
   prefix XSD-NAMESPACE-DESIGNATOR-P accepts. Measured: the row read 0
   times over internal record of 2026-11-27's cells and every DAWG case (its s1-labels.txt),
   and the builtins' package holds no constructor a lookup could find.")

(defun build-sparql-xpath-env (expression solution)
  "Build the XPath env for SPARQL FILTER / BIND expressions:
     - bind every SOLUTION variable to its atomised value
     - bind a shadow variable `name!term` to the original (un-
       atomized) RDF term, for SPARQL term-aware builtins
       (sameTerm / isLiteral / isURI / isIRI / isBlank / lang /
       datatype / str / isNumeric / regex). The IR-rewriter routes
       those builtins' variable args to the shadow so they see the
       full term-shape (lex form + datatype + language) rather than
       the atomized CL value where information has been collapsed
       (e.g. `\"1\"^^integer` and `\"01\"^^integer` both atomize to
       `1`, indistinguishable to a value-equal sameTerm).
     - pre-bind any variables the expression references but the
       solution doesn't, to NIL (empty sequence)
     - install the SPARQL builtin namespace at prefix \"sparql\"
       (+SPARQL-NAMESPACE-PACKAGES+; the `xsd' row it held until
       internal record of 2026-11-27 was read by nothing)"
  (let ((env (eval:make-environment
              :namespace-packages +sparql-namespace-packages+))
        (referenced (collect-variable-references expression)))
    ;; v0.11: NIL-bind referenced-but-unbound vars FIRST. The order
    ;; matters because env-bind-variable pushes to the front of the
    ;; alist and lookup finds the first match — solution bindings
    ;; coming after the NIL fallbacks correctly shadow them. The
    ;; shadow-name (`v!term`) is in REFERENCED whenever the IR-
    ;; rewriter routed a term-aware-builtin call to it; we must NOT
    ;; treat its un-suffixed name's solution presence as a reason to
    ;; skip the NIL — the shadow has its own binding written below.
    (dolist (name referenced)
      (let ((base (term-shadow-base-name name)))
        (unless (solution-bound-p solution base)
          (setf env (eval:env-bind-variable env name nil)))))
    ;; Solution bindings: each variable + its term-shadow.
    (dolist (binding solution)
      (setf env (eval:env-bind-variable env (car binding)
                                         (atomize-for-xpath
                                          (cdr binding))))
      (setf env (eval:env-bind-variable env
                                         (term-shadow-name (car binding))
                                         (cdr binding))))
    env))

(defun term-shadow-name (var-name)
  "Naming convention: `name!term` is the shadow that holds the
   original (pre-atomization) RDF term for SPARQL variable NAME.
   The `!` is illegal in a SPARQL variable name, so collisions
   with user variables are impossible."
  (concatenate 'string var-name "!term"))

(defun term-shadow-base-name (var-name)
  "If VAR-NAME ends in `!term`, return the base; otherwise return
   VAR-NAME unchanged."
  (let ((suffix "!term"))
    (cond
      ((and (> (length var-name) (length suffix))
            (string= var-name suffix
                     :start1 (- (length var-name) (length suffix))))
       (subseq var-name 0 (- (length var-name) (length suffix))))
      (t var-name))))

(defun atomize-for-xpath (term)
  "Convert an RDF term to a value the XPath evaluator can use.
   v0.3 strategy — preserve type info where possible:
     - Plain literal / xsd:string  → CL string
     - xsd:integer / xsd:long etc. → CL integer
     - xsd:decimal                 → CL rational
     - xsd:double / xsd:float      → CL double-float / single-float,
                                      or XNUM's :nan / :+inf / :-inf
                                      for a non-finite lexical form
     - xsd:boolean                 → :true / :false
     - Lang-tagged literal         → kept as rdf:literal struct so
                                      the SPARQL builtins (lang,
                                      datatype, sameTerm) can see it
     - Other-typed literal         → kept as rdf:literal struct
     - IRI                         → CL string (as-is)
     - Blank node                  → kept as rdf:blank-node struct
   The SPARQL parser rewrites FILTER `=` to sparql:eq and the SPARQL
   builtins (str, lang, datatype, etc.) to their sparql-fn package
   counterparts; both inspect the term shape directly."
  (cond
    ((stringp term) term)
    ((rdf:blank-node-p term) term)
    ((rdf:literal-p term)
     (cond
       ;; Lang-tagged: keep the struct so lang/datatype builtins work
       ((rdf:literal-language term) term)
       (t
        (let ((dt (rdf:literal-datatype term))
              (lex (rdf:literal-lexical-form term)))
          (cond
            ((or (null dt)
                 (string= dt rdf:+xsd-string+))
             lex)
            ;; One lexical door (2026-08-27 census); a form outside
            ;; the space stays an un-atomized TERM, as before.
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "boolean"))
             (or (xt:xsd-boolean-lexical lex) term))
            ((sparql-integer-datatype-p dt)
             (handler-case (parse-integer lex)
               (error () term)))
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "decimal"))
             ;; v0.16: wrap as xpath-decimal so arithmetic preserves
             ;; decimal-ness through xnum+. Bare rational (CL integer
             ;; from "1"^^xsd:decimal) collapses to xs:integer on
             ;; arithmetic. See type-closure audit + sparql10/type-
             ;; promotion/tP-decimal-*.
             ;;
             ;; PARSE-DECIMAL-AS-RATIONAL, not the generic numeric
             ;; reader (2026-09-08). xsd:decimal's value space IS the
             ;; rationals, and this arm used to read the lexical form
             ;; with PARSE-XSD-NUMERIC-LEXICAL and then GUARD ON
             ;; RATIONALP — a test the generic reader fails for every
             ;; decimal that HAS a decimal point, because it hands such
             ;; a form back as a FLOAT. So "13"^^xsd:decimal atomized
             ;; and "2.5"^^xsd:decimal did not: it fell to the `(t
             ;; term)' arm and stayed an un-atomized literal.
             ;;
             ;; MEASURED before the change:
             ;;   "2.5"^^xsd:decimal + 1      the binding is UNBOUND
             ;;   FILTER(?v > 1) on the same  the row is DROPPED
             ;;   "13"^^xsd:decimal + 1       14, correct
             ;;   SUM("2.5","1.5")            4.0, correct
             ;;
             ;; The last two are why it survived. The no-point case
             ;; works, and SUM works because NUMERIC-COERCE-ONE grew an
             ;; XPATH-DECIMAL clause on 2026-08-24 for exactly this
             ;; value — the symptom patched downstream while the source
             ;; kept declining. That docstring still records the
             ;; distinction (`e.g. "5", not "3.5"') as the way things
             ;; are, rather than as a defect.
             ;;
             ;; The exact reader was in THIS FILE the whole time, 800
             ;; lines up, whose own docstring says it exists to avoid
             ;; float artefacts in decimals. Same shape as
             ;; TERM-LEXICAL-FORM reaching for PRINC-TO-STRING while
             ;; FN:TO-XPATH-STRING sat one layer down: the type is
             ;; known, and a representation-level path is consulted
             ;; instead of the type's own.
             ;;
             ;; Still no READ-FROM-STRING (the 2026-08-24 security
             ;; note this comment replaces): PARSE-DECIMAL-AS-RATIONAL
             ;; is PARSE-INTEGER twice.
             ;; The SCALE is not optional in practice: omitting it
             ;; renders 5/2 as "5". See %DECIMAL-SCALE in builtins.lisp.
             (let ((n (parse-decimal-as-rational lex)))
               (cond
                 ((rationalp n)
                  (cl-xml-vocabularies/xnum:make-xpath-decimal n (%decimal-scale n)))
                 (t term))))
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "double"))
             ;; PARSE-XSD-NUMERIC-LEXICAL, not bare PARSE-XNUM — the
             ;; latter also accepts the Java-style "Infinity" spelling
             ;; XSD does not admit. See its docstring in equality.lisp.
             ;; 2026-08-24: PARSE-XNUM, not READ-FROM-STRING —
             ;; READ-FROM-STRING can't read "NaN" / "INF" / "-INF"
             ;; (valid xsd:double lexical forms, XSD 1.1), so those
             ;; silently failed to atomize and stayed the raw literal
             ;; struct, which %RDF-COMPARE then compared by LEX rather
             ;; than by value (equality.lisp's own NaN/INF fix, same
             ;; date). :NAN/:+INF/:-INF are returned bare, matching
             ;; src/reader/targets-numeric.lisp's own convention —
             ;; there is no separate single- vs double-float sentinel
             ;; for a non-finite value in this codebase.
             (multiple-value-bind (n ok) (parse-xsd-numeric-lexical lex)
               (cond ((not ok) term)
                     ((numberp n) (coerce n 'double-float))
                     (t n))))
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "float"))
             ;; v0.16: preserve single-float for xs:float. Was
             ;; coercing to double-float, violating type-closure
             ;; through arithmetic. See tP-float-* SPARQL DAWG.
             (multiple-value-bind (n ok) (parse-xsd-numeric-lexical lex)
               (cond ((not ok) term)
                     ((numberp n) (coerce n 'single-float))
                     (t n))))
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "dateTime"))
             ;; v0.16: parse to xpath-datetime so eq/ne/lt/gt over
             ;; dates work value-wise. Falls back to struct on parse
             ;; failure (lex-error in literal — let downstream catch).
             (or (handler-case
                     (cl-xml-vocabularies/datetime:parse-datetime lex)
                   (error () nil))
                 term))
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "date"))
             (or (handler-case
                     (cl-xml-vocabularies/datetime:parse-date lex)
                   (error () nil))
                 term))
            ((string= dt (concatenate 'string rdf:+xsd-namespace+ "time"))
             (or (handler-case
                     (cl-xml-vocabularies/datetime:parse-time-value lex)
                   (error () nil))
                 term))
            ;; Unknown type — keep struct
            (t term))))))
    (t term)))

(defun sparql-integer-datatype-p (iri)
  (or (string= iri (concatenate 'string rdf:+xsd-namespace+ "integer"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "int"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "long"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "short"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "byte"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "nonNegativeInteger"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "positiveInteger"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "negativeInteger"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "nonPositiveInteger"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "unsignedInt"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "unsignedLong"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "unsignedShort"))
      (string= iri (concatenate 'string rdf:+xsd-namespace+ "unsignedByte"))))

(defun xpath-truthy-p (value)
  "Effective Boolean Value of an XPath result, used at the FILTER
   boundary to decide keep/drop. Delegates to
   xt:xpath-effective-boolean-value so SPARQL §17.2 semantics apply
   uniformly (rdf:literal structs of unknown datatype raise a
   type-error via the registered EBV extension, which filter-passes-p
   catches → drops the solution).

   Pre-v0.17 this duplicated EBV with a `(t value)` fallback that
   silently treated rdf:literal-of-unknown-datatype as truthy — wrong
   per spec (boolean-effective-value/optional + /unknown types tests
   in DAWG)."
  (xt:xpath-effective-boolean-value value))

;;; ===================================================================
;;; OPTIONAL — left-outer-join
;;; ===================================================================

(defun eval-optional (inner-pattern ds solutions)
  "For each existing solution, try to extend via INNER-PATTERN.
   If the inner pattern produces matches, fan out to those extended
   solutions. If no matches, keep the existing solution unchanged
   (left-outer-join semantics)."
  (loop for sol in solutions
        for extensions = (eval-group-pattern inner-pattern ds
                                              (list sol))
        nconc (cond
                ;; If inner pattern produced any extensions, use them.
                ;; Even one extension that's identical to sol counts
                ;; (means inner pattern was a constraint that held).
                ((and extensions
                      (not (and (= 1 (length extensions))
                                (eq (first extensions) sol))))
                 extensions)
                ;; Inner pattern produced nothing — left-outer-join
                ;; preserves the original solution.
                (t (list sol)))))

;;; ===================================================================
;;; UNION — multiset union of two group patterns
;;; ===================================================================

(defun eval-union (left-pattern right-pattern ds solutions)
  "Evaluate LEFT and RIGHT independently against the running
   solutions; return the multiset union of their results.
   Per SPARQL §18.6 the algebra is Union(eval(L), eval(R)),
   evaluated in the same scope as the surrounding pattern."
  (let ((left (eval-group-pattern left-pattern ds solutions))
        (right (eval-group-pattern right-pattern ds solutions)))
    (append left right)))

;;; ===================================================================
;;; MINUS — left-anti-join
;;; ===================================================================

(defun eval-minus (inner-pattern ds solutions)
  "Drop a solution iff there's a *compatible* solution in the inner
   pattern's evaluation that shares at least one variable. Per SPARQL
   §18.5: 'M is the multiset of solution mappings μ of P1 such that
   for no μ' in P2 is μ and μ' compatible AND dom(μ) ∩ dom(μ') ≠ ∅.'"
  (let ((inner (eval-group-pattern inner-pattern ds (list nil))))
    (remove-if
     (lambda (sol)
       (some (lambda (inner-sol)
               (and (solutions-share-domain-p sol inner-sol)
                    (solutions-compatible-p sol inner-sol)))
             inner))
     solutions)))

(defun solutions-share-domain-p (a b)
  "T iff A and B both bind at least one common variable."
  (some (lambda (binding) (assoc (car binding) b :test #'string=)) a))

(defun solutions-compatible-p (a b)
  "T iff A and B agree on every shared variable."
  (every (lambda (binding)
           (let ((other (assoc (car binding) b :test #'string=)))
             (or (null other) (rdf:term= (cdr binding) (cdr other)))))
         a))

;;; ===================================================================
;;; GRAPH clause — evaluate inner pattern against a named graph (SPARQL 1.1 §13.3)
;;; ===================================================================

(defun eval-graph-clause (target inner-pattern ds solutions)
  "Per SPARQL §13.3: GRAPH iri evaluates INNER-PATTERN against the
   named graph at IRI; GRAPH ?var iterates over each named graph in
   DS, binding ?var to its IRI for each evaluation. The active graph
   for BGP/path matching is rebound to the named graph for the
   duration of the inner pattern."
  (cond
    ((variable-form-p target)
     (let ((var-name (variable-name target))
           (out nil))
       (dolist (entry (rdf:dataset-named-graphs ds))
         (let* ((iri (car entry))
                (named (cdr entry))
                (extended-solutions
                  (loop for sol in solutions
                        when (or (not (solution-bound-p sol var-name))
                                 (rdf:term= (solution-lookup sol var-name) iri))
                        collect (cond
                                  ((solution-bound-p sol var-name) sol)
                                  (t (solution-bind sol var-name iri))))))
         (let ((*current-graph* named))
           (dolist (s (eval-group-pattern inner-pattern ds extended-solutions))
             (push s out)))))
       (nreverse out)))
    (t
     ;; GRAPH <iri> { ... } — TARGET is a concrete IRI string
     (let ((named (rdf:dataset-named-graph ds target)))
       (cond
         ;; If the named graph isn't in the dataset, no solutions
         ((null named) nil)
         (t (let ((*current-graph* named))
              (eval-group-pattern inner-pattern ds solutions))))))))

;;; ===================================================================
;;; BIND — extend each solution with a computed value
;;; ===================================================================

(defun eval-bind (expression var-name solutions)
  "For each solution σ, compute EXPRESSION (an XPath IR) under σ's
   bindings, and extend σ with VAR-NAME → result. If the expression
   errors, the binding is unset (the solution passes through
   unchanged) per SPARQL §18.6 BIND error-handling.

   v0.12: layered error handling. The catch distinguishes the
   spec-mandated `runtime-error → unset binding` case from
   genuine bugs. XPath-runtime errors are also caught here for
   v0.12; v0.13 will pull them up explicitly."
  (loop for sol in solutions
        collect (handler-case
                    (let ((env (build-xpath-env expression sol)))
                      (let ((result (with-solution-bnodes (eval:eval-xpath-ir expression env))))
                        (cond
                          ((null result) sol)
                          (t (solution-bind sol var-name
                                            (xpath-result-to-term
                                             result expression))))))
                  (sparql-runtime-error () sol)
                  (eval:xpath-evaluation-error () sol))))

(defun build-xpath-env (expression solution)
  "Build the XPath env binding all SOLUTION variables. Same shape as
   build-sparql-xpath-env (FILTER) — we share that code path so BIND
   gets the SPARQL builtin namespace too."
  (build-sparql-xpath-env expression solution))

;;; ─── BIND / projection wrap-back ──────────────────────────────────
;;;
;;; v0.9.6: when an expression in BIND or `(expr AS ?var)` projection
;;; evaluates through XPath, the result is a CL-native value (number,
;;; string, :true/:false keyword) — that's the v0.3 atomization seam.
;;; We need to wrap it back to an RDF term before writing it into the
;;; solution-binding, so downstream consumers (SPARQL Results
;;; comparison, format dispatch, etc.) see typed-literal shape.
;;;
;;; This is the same architecture pattern as wrap-aggregate-result-
;;; for-output (v0.8.5) — CL-native-internal / RDF-typed-boundary,
;;; just at a different seam.

(defun xpath-result-to-term (result &optional form)
  "Wrap a CL-native XPath result into the RDF term that should sit in
   a solution-binding.

   Mapping:
     rdf:literal struct         → unchanged
     rdf:blank-node struct      → unchanged
     :true / :false keyword     → xsd:boolean typed literal
     CL integer                 → xsd:integer typed literal
     CL non-integer rational    → xsd:decimal typed literal
     CL double-float            → xsd:double typed literal
     CL single-float            → xsd:float typed literal
     CL string                  → xsd:string plain literal,
                                   UNLESS FORM's outer call is an
                                   IRI-/URI-returning SPARQL builtin,
                                   in which case the raw IRI string
                                   passes through (we represent IRIs
                                   as bare CL strings).
     anything else              → pass through (last-ditch)

   FORM is the IR being evaluated; we use it to spot IRI-returning
   calls (IRI / URI). If FORM is omitted, strings always wrap."
  (cond
    ((null result) nil)
    ((rdf:literal-p result) result)
    ((rdf:blank-node-p result) result)
    ((eq result :true)
     (rdf:typed-literal "true"
                        (concatenate 'string rdf:+xsd-namespace+ "boolean")))
    ((eq result :false)
     (rdf:typed-literal "false"
                        (concatenate 'string rdf:+xsd-namespace+ "boolean")))
    ((integerp result)
     (rdf:typed-literal (princ-to-string result) rdf:+xsd-integer+))
    ((cl-xml-vocabularies/xnum:xpath-decimal-p result)
     ;; v0.18: xpath-decimal preserved by arithmetic (per type-closure
     ;; audit) needs the same wrap as a CL rational — emit xsd:decimal
     ;; with the value's canonical lex form.
     (rdf:typed-literal
      (cl-xml-vocabularies/xnum:xpath-decimal-to-string result)
      (concatenate 'string rdf:+xsd-namespace+ "decimal")))
    ((rationalp result)
     (rdf:typed-literal (numeric-print-decimal result)
                        (concatenate 'string rdf:+xsd-namespace+ "decimal")))
    ((typep result 'double-float)
     (rdf:typed-literal (numeric-print-decimal result)
                        (concatenate 'string rdf:+xsd-namespace+ "double")))
    ((typep result 'single-float)
     (rdf:typed-literal (numeric-print-decimal result)
                        (concatenate 'string rdf:+xsd-namespace+ "float")))
    ((typep result 'cl-xml-vocabularies/datetime:xpath-datetime)
     (rdf:typed-literal
      (cl-xml-vocabularies/datetime:datetime-to-string result)
      (concatenate 'string rdf:+xsd-namespace+ "dateTime")))
    ((typep result 'cl-xml-vocabularies/datetime:xpath-date)
     (rdf:typed-literal
      (cl-xml-vocabularies/datetime:date-to-string result)
      (concatenate 'string rdf:+xsd-namespace+ "date")))
    ((typep result 'cl-xml-vocabularies/datetime:xpath-time)
     (rdf:typed-literal
      (cl-xml-vocabularies/datetime:time-to-string result)
      (concatenate 'string rdf:+xsd-namespace+ "time")))
    ((typep result 'cl-xml-vocabularies/datetime:xpath-duration)
     (rdf:typed-literal
      (cl-xml-vocabularies/datetime:duration-to-string result)
      (concatenate 'string rdf:+xsd-namespace+ "duration")))
    ((stringp result)
     (cond
       ((iri-returning-form-p form) result)
       (t (rdf:plain-literal result))))
    (t result)))

(defun iri-returning-form-p (form)
  "True iff FORM's outermost call is a SPARQL builtin that returns an
   IRI. The wrap-back must NOT wrap such results as a plain literal.

     IRI / URI       — §17.4.2.8  (relative or absolute → absolute IRI)
     UUID            — §17.4.2.12 (`urn:uuid:...` as an IRI)
     DATATYPE        — §17.4.2.7  (datatype IRI of a literal)
     STRUUID — wait, STRUUID returns string-shaped; keep out.

   Only the outermost call is inspected — nested IRI() inside IF() etc.
   is a deferred edge case (would need form-typing through the IR).

   v0.18.11: DATATYPE() added. Without this, the SPARQL builtin
   returned the IRI string and project-solutions' wrap-back collapsed
   it to a plain xs:string literal — projexp05 / projexp07 expected
   the IRI form."
  (and (consp form)
       (consp (first form))
       (eq (first (first form)) :qfunc)
       (let ((local (third (first form))))
         (and (stringp local)
              (or (string-equal local "IRI")
                  (string-equal local "URI")
                  (string-equal local "UUID")
                  (string-equal local "DATATYPE")
                  ;; SPARQL 1.2's triple-term accessors: a string they
                  ;; return is the component IRI, a literal stays its
                  ;; struct (internal record of 2026-12-07)
                  (string-equal local "SUBJECT")
                  (string-equal local "PREDICATE")
                  (string-equal local "OBJECT"))))))

;;; ===================================================================
;;; DESCRIBE — return a graph of triples about resources (§16.4)
;;; ===================================================================

(defun eval-describe-query (form ds)
  "Run WHERE (if any) to collect resources, plus any explicitly-
   listed RESOURCES; return a graph containing every triple where
   one of the resources appears as subject. v0.6 implements the
   simple-form description (outgoing triples only); Concise
   Bounded Description deferred. The WHERE is matched against the active
   regime's closure, as a SELECT's and an ASK's are
   (ENTAILMENT-AWARE-DATASET; internal record of 2026-12-08, decision of 2026-12-08); the description
   is still the asserted graph's (spec:sparql-query#describe “16.4
   DESCRIBE (Informative)”: `The description is determined by the query
   service').

   FROM / FROM NAMED build the dataset view as a CONSTRUCT's do
   (BUILD-USING-DATASET; spec:sparql-query#specifyingDataset “13.2
   Specifying RDF Datasets”: `If a query provides such a dataset
   description, then it is used in place of any dataset that the query
   service would use'), and the WHERE takes the algebra branch under
   *SPARQL-USE-ALGEBRA* (internal record of 2026-12-08, decision of 2026-12-08). With a FROM the
   description is read from the view's asserted default graph."
  (let* ((args (rest form))
         (resources (getf args :resources))
         (where (getf args :where))
         (datasets (getf args :datasets))
         (view (if datasets (build-using-dataset ds datasets) ds))
         (described (if datasets (rdf:dataset-default-graph view) *current-graph*))
         (terms nil)
         (out (rdf:make-graph))
         (seen (make-hash-table :test 'equal)))
    (dolist (r resources)
      (cond
        ((variable-form-p r)) ; vars resolved via WHERE solutions
        (t (push r terms))))
    (when where
      ;; the SolutionModifier, then the resources read (internal record of 2026-11-27)
      (let ((sols (apply-query-solution-modifier
                   (let* ((active-ds (entailment-aware-dataset view))
                          (*current-graph* (rdf:dataset-default-graph active-ds)))
                     (cond
                       ((and (boundp '*sparql-use-algebra*) *sparql-use-algebra*)
                        (eval-where-via-algebra where active-ds))
                       (t (eval-group-pattern where active-ds (list nil)))))
                   args)))
        (dolist (sol sols)
          (dolist (r resources)
            (when (variable-form-p r)
              (let ((bound (solution-lookup sol (variable-name r))))
                (when bound (push bound terms))))))))
    (dolist (term terms)
      (rdf:do-triples (tr described)
        (when (rdf:term= (rdf:triple-subject tr) term)
          (let ((key (triple-canonical-key
                      (list (rdf:triple-subject tr)
                            (rdf:triple-predicate tr)
                            (rdf:triple-object tr)))))
            (unless (gethash key seen)
              (setf (gethash key seen) t)
              (rdf:graph-add-triple out
                                    (rdf:triple-subject tr)
                                    (rdf:triple-predicate tr)
                                    (rdf:triple-object tr)))))))
    out))

;;; ===================================================================
;;; SPARQL Update — mutation of the dataset (SPARQL 1.1 Update §3)
;;; ===================================================================
;;;
;;; All update operations mutate DS in place and return DS. The
;;; default-graph receives most ops; named-graph mutations would
;;; need a `WITH iri` or `GRAPH iri { ... }` wrapper which is
;;; deferred to v0.9.5 (alongside LOAD/CLEAR/CREATE/DROP).
;;;
;;; The pattern parallels CONSTRUCT but writes back to the dataset
;;; instead of returning a fresh graph. Template instantiation +
;;; ground-triple emission reuse `instantiate-template-triple`.

(defun eval-update (form ds)
  "Dispatch on update operation kind. Returns DS.

   v0.18.24: thin shim over DISPATCH-UPDATE in eval/update.lisp. The
   full decision table for the 12 update ops lives there alongside
   the shared primitives (wipe-graph, resolve-graph-target,
   missing-named-source-p, signal-or-swallow). The pre-v0.18.24
   per-op eval-* functions are retained below as legacy entry points
   but are no longer called by this dispatcher."
  (dispatch-update form ds))

;;; ===================================================================
;;; v0.9.5: named-graph mutation + graph-management
;;; ===================================================================

(defun graph-template-form-p (form)
  (and (consp form) (eq (car form) :graph-template)))

;; ensure-named-graph migrated to update.lisp as resolve-graph-target
;; with :create-if-missing T. The classify-template-triples and
;; graph-template-form-p helpers stay here because they're used by
;; update.lisp via funcall — they're effectively shared internal API.

(defun classify-template-triples (template)
  "Walk a triples-template, separating top-level (default-graph)
   triples from `(:graph-template iri triples)` blocks. Returns
   (values DEFAULT-TRIPLES NAMED-ALIST) where NAMED-ALIST is
   `(iri . triples)` cells."
  (let ((default nil) (named nil))
    (dolist (item template)
      (cond
        ((graph-template-form-p item)
         (let ((iri (second item)) (its-triples (third item)))
           (dolist (tr its-triples)
             (push (cons iri tr) named))))
        (t (push item default))))
    (values (nreverse default) (nreverse named))))


(defun extract-delete-template (group-pattern)
  "Build the DELETE WHERE template items from a WHERE-pattern.
   Returns a list whose items are either plain triple-patterns
   (target the default graph) or `(:graph-template iri triples)`
   containers (target the named graph at iri). Same shape as the
   delete-template field of an explicit :modify form, so eval-
   modify's pattern can be reused."
  (let ((items nil))
    (dolist (clause group-pattern)
      (cond
        ((bgp-form-p clause)
         (dolist (tr (rest clause))
           (push tr items)))
        ;; (:graph target inner-clauses) — only handle constant-IRI
        ;; targets here. Variable graph targets in DELETE WHERE are
        ;; rare and would need per-solution graph resolution; defer.
        ((and (consp clause) (eq (first clause) :graph)
              (stringp (second clause)))
         (let ((iri (second clause))
               (inner-bgp-trs nil))
           (dolist (inner (third clause))
             (when (bgp-form-p inner)
               (dolist (tr (rest inner))
                 (push tr inner-bgp-trs))))
           (when inner-bgp-trs
             (push (list :graph-template iri (nreverse inner-bgp-trs))
                   items))))))
    (nreverse items)))

(defun %rdf-local-path (iri)
  "The local path IRI names, or NIL: a file: IRI's path (PARSE-FILE-IRI),
   or IRI itself when it is a bare absolute path. v0.14: bare absolute
   paths are accepted (no `file:' scheme) — the DAWG manifest loader stores
   resolved iris as bare paths (the `file://' prefix is stripped), and FROM
   clauses resolved against the test base produce the same shape; these
   load identically. Nothing is probed here: the trust door comes first
   (LOAD-IRI-AS-TRIPLES). Both tests are the engine's one rule for a local
   path (internal record of 2026-12-16, E4): a file: IRI's path read by
   DOM:FILE-URI-LOCAL-PATH-STRING (on Windows file:///C:/… is C:/…), and a
   bare path absolute when DOM:NATIVE-ABSOLUTE-PATH-STRING-P says so (on
   Windows C:/… too, which the leading-`/' test called an unsupported
   scheme)."
  (cond ((not (stringp iri)) nil)
        ((and (>= (length iri) 5) (string-equal "file:" iri :end2 5))
         (cl-xml-vocabularies/dom:file-uri-local-path-string (parse-file-iri iri)))
        ((cl-xml-vocabularies/dom:native-absolute-path-string-p iri) iri)
        (t nil)))

(defun load-iri-as-triples (iri)
  "Resolve IRI to a list of triples. Currently file: scheme only, and bare
   absolute paths (%RDF-LOCAL-PATH). The path is asked of the read cell
   before the file system is touched — DOM:*TRUST-LOCAL-FILES* through
   DOM:REFUSE-UNTRUSTED-PATH: NIL, or a path outside its root (`..' and links
   resolved), is err:FODC0016 (DOM:PATH-UNTRUSTED), so SPARQL FROM and LOAD
   read no local file a host has closed (decision of 2026-11-10, internal record of 2026-11-09)."
  (let ((path (%rdf-local-path iri)))
    (unless path
      (error "LOAD: unsupported scheme in ~A" iri))
    (cl-xml-vocabularies/dom:refuse-untrusted-path
     cl-xml-vocabularies/dom:*trust-local-files* path "SPARQL FROM / LOAD"
     'cl-xml-vocabularies/dom:*trust-local-files*)
    (%rdf-file-triples path)))

(defun %rdf-file-triples (path)
  "The triples of the RDF file at PATH, read by its extension: .ttl /
   .turtle, .rdf, .nt / .nq; any other is an error. Called only after the
   trust door (LOAD-IRI-AS-TRIPLES)."
  (cond
    ((or (search ".ttl" path) (search ".turtle" path))
     (let ((g (rdf:make-graph)))
       (with-open-file (s path :direction :input
                               :external-format :utf-8)
         (let ((g2 (rdf:read-turtle s)))
           (rdf:do-triples (tr g2)
             (rdf:graph-add-triple g
                                   (rdf:triple-subject tr)
                                   (rdf:triple-predicate tr)
                                   (rdf:triple-object tr)))))
       (let ((out nil))
         (rdf:do-triples (tr g) (push tr out))
         (nreverse out))))
    ((search ".rdf" path)
     (let ((g (rdf:read-rdfxml path)))
       (let ((out nil))
         (rdf:do-triples (tr g) (push tr out))
         (nreverse out))))
    ((or (search ".nt" path) (search ".nq" path))
     (with-open-file (s path :direction :input
                             :external-format :utf-8)
       (rdf:read-ntriples s)))
    (t (error "unrecognised RDF file extension: ~A" path))))

(defun parse-file-iri (iri)
  "Turn `file:///abs/path` or `file:rel/path` into a CL pathname-string."
  (cond
    ((and (>= (length iri) 8)
          (string-equal "file:///" iri :end2 8))
     ;; file:///abs/path — strip the file:// prefix, keep the leading /
     (subseq iri 7))
    ((and (>= (length iri) 5)
          (string-equal "file:" iri :end2 5))
     (subseq iri 5))
    (t iri)))

(defun build-using-dataset (ds using)
  "v0.10: Construct a temporary dataset view honouring USING / USING
   NAMED (analogous to FROM / FROM NAMED for queries). USING <iri>
   sets the WHERE's default graph to the union of those named graphs;
   USING NAMED <iri> exposes those named graphs at their IRI for
   GRAPH ?g blocks. The view shares graph references with DS so
   triples remain pointed at the underlying storage.

   Edge cases:
     - USING with multiple iris: union the triples into a fresh
       merged default-graph (read-only view of WHERE-side).
     - FROM NAMED / USING NAMED only: the default graph is EMPTY
       (spec:sparql-query#specifyingDataset “13.2 Specifying RDF
       Datasets”: `If there is no FROM clause, but there is one or more
       FROM NAMED clauses, then the dataset includes an empty graph for
       the default graph'; Update 3.1.3 reads USING / USING NAMED `in the
       same way as FROM and FROM NAMED'). Until internal record of 2026-12-08 (decision of 2026-12-08)
       it stayed DS's default graph, for every form.
     - USING with iris not present in DS: empty default-graph
       contribution from that iri (no error per SPARQL Update §3.1.3)."
  (let* ((default-iris (getf using :default))
         (named-iris (getf using :named))
         (new-default (cond
                        (default-iris (merge-graphs-by-iris ds default-iris))
                        (named-iris (rdf:make-graph))
                        (t (rdf:dataset-default-graph ds))))
         (new-named (loop for iri in named-iris
                          for g = (or (rdf:dataset-named-graph ds iri)
                                      ;; v0.14: load on demand if not
                                      ;; pre-loaded — supports FROM
                                      ;; NAMED <iri> with files.
                                      (try-load-iri-as-graph iri))
                          when g collect (cons iri g))))
    (rdf:make-dataset :default-graph new-default
                      :named-graphs new-named)))

(defvar *from-load-counter* 0
  "Bumped per try-load-iri-as-graph call so each FROM / FROM NAMED
   load scopes its blank-node labels uniquely. RDF semantics says
   bnodes are document-local; without per-load relabelling, the same
   `_:x` in default-graph and named-graph data files would alias and
   spuriously join across graph boundaries (W3C dataset-09b cluster).

   @grammar/Per-load-bnode-relabeling — see test/sparql-dawg/driver.lisp
   for the qt:data load-path counterpart (*graph-load-counter*) and the
   shared rewrite logic.")

(defun try-load-iri-as-graph (iri)
  "v0.14: if IRI is a loadable file (file:// or absolute path with
   recognised RDF extension), load it into a fresh graph and
   return it. Otherwise return NIL. Used by build-using-dataset
   when an iri isn't pre-loaded as a named graph in the dataset
   — supports FROM <iri> / FROM NAMED <iri> with files.

   v0.18.16: relabel bnodes per-load so two files using `_:x`
   produce distinct bnode terms (RDF document-scoping)."
  (handler-case
      (let* ((triples (load-iri-as-triples iri))
             (g (rdf:make-graph))
             (prefix (format nil "from~D-" (incf *from-load-counter*)))
             (cache (make-hash-table :test 'equal)))
        (labels ((re (term)
                   (cond
                     ((rdf:blank-node-p term)
                      (let* ((old (rdf:blank-node-label term))
                             (new (or (gethash old cache)
                                      (setf (gethash old cache)
                                            (concatenate 'string prefix old)))))
                        (rdf:make-blank-node :label new)))
                     (t term))))
          (dolist (tr triples g)
            (rdf:graph-add-triple g
                                  (re (rdf:triple-subject tr))
                                  (rdf:triple-predicate tr)
                                  (re (rdf:triple-object tr))))))
    ;; a TRUST refusal is not an unloadable IRI: it reaches the caller as
    ;; err:FODC0016, not as an empty graph (decision of 2026-11-10, internal record of 2026-11-09)
    (cl-xml-vocabularies/dom:path-untrusted (c) (error c))
    (error () nil)))

(defun merge-graphs-by-iris (ds iris)
  "Return a fresh graph containing all triples from the named graphs
   in DS whose IRIs appear in IRIS. Single-iri case returns the
   referenced graph directly (no copy). v0.14: falls back to
   try-load-iri-as-graph for iris that aren't pre-loaded."
  (cond
    ((null (rest iris))
     (or (rdf:dataset-named-graph ds (first iris))
         (try-load-iri-as-graph (first iris))
         (rdf:make-graph)))
    (t
     (let ((merged (rdf:make-graph)))
       (dolist (iri iris merged)
         (let ((g (or (rdf:dataset-named-graph ds iri)
                      (try-load-iri-as-graph iri))))
           (when g
             (rdf:do-triples (tr g)
               (rdf:graph-add-triple merged
                                     (rdf:triple-subject tr)
                                     (rdf:triple-predicate tr)
                                     (rdf:triple-object tr))))))))))

(defun extract-bgp-triples (group-pattern)
  "Pull all triple-patterns out of every :bgp clause in GROUP-PATTERN.
   Used by DELETE WHERE where the pattern doubles as the delete
   template. Non-BGP clauses (FILTER, OPTIONAL etc.) are ignored
   for the template extraction — only the conjunctive triple-
   pattern part contributes deletions."
  (let ((triples nil))
    (dolist (clause group-pattern)
      (when (bgp-form-p clause)
        (dolist (tr (rest clause))
          (push tr triples))))
    (nreverse triples)))

;;; ===================================================================
;;; Sub-queries — nested SELECT in a group pattern (SPARQL 1.1 §12)
;;; ===================================================================

(defun eval-subquery (inner-form ds solutions)
  "Evaluate INNER-FORM (a :select ast) and join its solutions with
   the surrounding running solutions. Per SPARQL §12: a sub-select
   evaluates against the same dataset; the returned multiset is
   joined with the surrounding pattern via shared variables."
  (let ((inner-results (eval-s-sparql inner-form :dataset ds)))
    (cond
      ((null solutions) nil)
      ;; HASH-JOIN on the variables both sides always bind (2026-10-22):
      ;; the nested loop it replaces is its fallback, in the same order
      (t (hash-join solutions inner-results #'join-compatible)))))

(defun join-compatible (a b)
  "Merge two solution-mappings if they agree on every shared
   variable; return the merged mapping or NIL on conflict."
  (let ((merged a))
    (dolist (binding b merged)
      (let ((var (car binding)) (val (cdr binding)))
        (cond
          ((solution-bound-p merged var)
           (unless (rdf:term= (solution-lookup merged var) val)
             (return-from join-compatible nil)))
          (t (setf merged (solution-bind merged var val))))))))

;;; ===================================================================
;;; VALUES — inline data binding (SPARQL 1.1 §10.2.1)
;;; ===================================================================

(defun eval-values (var-names rows solutions)
  "Cartesian-extend each running solution with each VALUES row.
   VAR-NAMES is a list of variable names; ROWS is a list of rows,
   each row a list of terms (or NIL for UNDEF) in VAR-NAMES order.
   Per SPARQL: VALUES is treated as an inline-data block; the
   resulting bindings are joined with the surrounding scope.
   Compatible bindings extend; incompatible bindings drop. The rows it may
   build are asked of the host's ledger first (%ASK-JOIN-ROWS, internal record of 2026-12-17)."
  (%ask-join-rows (length solutions) rows)
  (let ((out nil))
    (dolist (sol solutions)
      (dolist (row rows)
        (let ((extended sol)
              (compatible t))
          (loop for var in var-names
                for val in row
                ;; UNDEF (NIL) means the var stays unbound in this row.
                when val do
                  (cond
                    ((solution-bound-p extended var)
                     (let ((existing (solution-lookup extended var)))
                       (unless (rdf:term= existing val)
                         (setf compatible nil)
                         (return))))
                    (t
                     (setf extended (solution-bind extended var val)))))
          (when compatible (push extended out)))))
    (nreverse out)))

;;; ===================================================================
;;; ORDER BY — sort solutions per SPARQL §15.1
;;; ===================================================================

(defun apply-order-by (solutions order-comparators &key (key #'identity))
  "Sort SOLUTIONS by ORDER-COMPARATORS, a list of (:asc form) /
   (:desc form). FORM is an XPath IR — typically just (:variable
   \"name\") for the common ORDER BY ?x case. KEY gives the solution an
   element of SOLUTIONS is ordered by (ORDER-THEN-PROJECT-SOLUTIONS orders
   projected rows by their whole solutions, internal record of 2026-11-27)."
  (sort (copy-list solutions)
        (lambda (a b)
          (loop for comp in order-comparators
                for direction = (first comp)
                for form = (second comp)
                for cmp = (compare-by-comparator form a b)
                when (not (zerop cmp))
                  return (if (eq direction :desc)
                             (plusp cmp)
                             (minusp cmp))
                finally (return nil)))
        :key key))

(defun compare-by-comparator (form sol-a sol-b)
  "Compute -1 / 0 / 1 by evaluating FORM on each solution. Treats
   unbound (NIL / empty sequence) as ordering-before any value, per
   SPARQL §15.1."
  (let ((va (with-solution-bnodes (eval-form-on-solution form sol-a)))
        (vb (with-solution-bnodes (eval-form-on-solution form sol-b))))
    (sparql-term-compare va vb)))

(defun eval-form-on-solution (form solution)
  "AGGREGATE-EXPR / ORDER-BY-comparator entry point. Simple variable
   references (`AGG(?x)`, plain `ORDER BY ?x`) take the fast path
   below rather than the general XPath eval in the T clause.

   NAME NORMALIZATION (found 2026-08-24 investigating task_2178bf17,
   filed as \"SUM/AVG drop xsd:decimal\" — the real bug was upstream
   of that): a (:variable NAME) form's NAME is a SYMBOL for every
   unprefixed SPARQL variable (PARSE-XPATH interns it via
   EQNAME:NAME-SYMBOL — the same representation gap
   @grammar/SPARQL-term-shadow fixed for term-aware builtins), but
   SOLUTION is a plain alist keyed by the STRING spelling BGP matching
   produces (`(:VAR \"x\")`, not a symbol). SOLUTION-BOUND-P /
   SOLUTION-LOOKUP compare with EQUAL, which does not cross the
   symbol/string boundary — `(equal 'x \"x\")` is NIL — so this fast
   path silently found nothing for `?x`, in EVERY simple-variable
   aggregate expression: SUM/AVG answered 0, MIN/MAX answered NIL,
   COUNT(?x) undercounted to 0, GROUP_CONCAT answered \"\". Confirmed
   directly: `(EVAL-FORM-ON-SOLUTION '(:variable |x|) '((\"x\" . 42)))`
   -> NIL; the identical call with a STRING NAME -> 42.

   (STRING NAME) normalizes either shape to the string SOLUTION is
   actually keyed by — a no-op when NAME is already a string (the
   `$prefix:name` case parse-xpath still leaves as one), matching
   NAME-SYMBOL's own \"accepts a symbol or a string\" contract used
   throughout this codebase's naming substrate.

   Invisible to every W3C suite this project runs: SPARQL 1.0 (guard
   33's whole corpus) has no aggregates at all, and sparql11 — where
   the aggregate tests live — is not wired to the gate (RUN-MANIFEST
   cannot follow mf:include; see src/sparql/README.md)."
  (cond
    ((and (consp form) (eq (car form) :variable))
     (let ((name (string (second form))))
       (and (solution-bound-p solution name)
            (solution-lookup solution name))))
    (t
     ;; Arbitrary expression — eval via XPath. v0.13 layered catch:
     ;; spec-mandated runtime errors (SPARQL or XPath layer) → unset;
     ;; CL-level / internal errors propagate as bugs.
     ;; v0.17 adds arithmetic-error (covers division-by-zero) per
     ;; XPath F&O §4.2.1 (FOAR0001) — integer/decimal /0 should
     ;; leave the binding unset rather than crash the eval.
     ;; v0.18.11 binds *arithmetic-strict-mode* so non-numeric
     ;; operands raise XPTY0004 instead of silently producing NaN —
     ;; SPARQL §17.3 numeric-operator type-error semantics.
     (handler-case
         (let ((eval:*arithmetic-strict-mode* t)
               (env (build-xpath-env form solution)))
           (eval:eval-xpath-ir form env))
       (sparql-runtime-error () nil)
       (eval:xpath-evaluation-error () nil)
       (arithmetic-error () nil)))))

(defun sparql-term-compare (a b)
  "§15.1 ORDER BY comparator. Thin shim over sparql-order-compare
   (equality.lisp); the kind-rank + within-kind dispatch lives there
   alongside every other equality variant."
  (sparql-order-compare a b))
