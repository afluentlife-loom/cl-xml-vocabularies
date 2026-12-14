;;;; algebra.lisp — SPARQL 1.1 algebra translation + bottom-up evaluator.
;;;;
;;;; v0.18 reframe of the SPARQL evaluator. The pre-v0.18 evaluator
;;;; threaded a running solution-set through clauses left-to-right
;;;; (`eval-group-pattern` in eval.lisp). For well-formed queries the
;;;; two approaches agree; for non-well-formed nested OPTIONALs (the
;;;; canonical case is W3C DAWG `Nested Optionals - 1` per
;;;; Pérez/Arenas/Gutierrez "Semantics and Complexity of SPARQL"
;;;; ISWC 2006 / SPARQL 1.1 §18.2.2.6) they diverge. The spec sides
;;;; with the algebra interpretation.
;;;;
;;;; This module:
;;;;   1. TRANSLATES a parser-AST group-pattern into a tree of algebra
;;;;      operators (`:algebra/bgp`, `:algebra/leftjoin`, `:algebra/join`,
;;;;      `:algebra/filter`, `:algebra/union`, `:algebra/minus`,
;;;;      `:algebra/extend`, `:algebra/graph`, `:algebra/values`,
;;;;      `:algebra/subquery`).
;;;;   2. EVALUATES the algebra tree bottom-up: each node evaluates
;;;;      its children against the unit input `(NIL)` and combines
;;;;      results via the algebra operator's semantics. Crucially,
;;;;      Inner patterns of OPTIONAL / UNION / MINUS / GRAPH are NOT
;;;;      threaded through the outer's solution-set; they evaluate
;;;;      independently and combine at the algebra-op boundary.
;;;;
;;;; The eval entry point checks `*sparql-use-algebra*`. When NIL
;;;; (current default during v0.18 bring-up), `eval-select-query`
;;;; falls back to the linear walker. When T, the WHERE clauses are
;;;; translated to an algebra tree and evaluated via `eval-algebra`.

(in-package #:cl-xml-vocabularies/sparql)

;;; *SPARQL-USE-ALGEBRA*, the switch the header above describes, is
;;; defined in eval.lisp — ahead of EVAL-SELECT-QUERY / EVAL-ASK-QUERY,
;;; its readers, which load before this file (2026-08-22).

;;; ===================================================================
;;; Translator: parser-AST group-pattern  →  algebra tree
;;; ===================================================================

(defun translate-group-graph-pattern (clauses)
  "Per SPARQL 1.1 §18.2.2.6 (Translate Group Graph Pattern). CLAUSES
   is the list of group-pattern clauses produced by sp-parse-group-
   pattern. Returns an algebra operator tree.

   Algorithm:
     1. Partition clauses into FILTERs and the rest.
     2. Fold the non-FILTER clauses in source order into a running
        algebra expression G, starting from `:algebra/zero` (the unit
        multiset {μ_0}).
     3. If any FILTERs were collected, wrap G as
        `(:algebra/filter (and F1 F2 ...) G)`."
  (let ((filters nil)
        (binders nil))
    (dolist (c clauses)
      (cond
        ((eq (first c) :filter) (push (second c) filters))
        (t (push c binders))))
    (setf filters (nreverse filters)
          binders (nreverse binders))
    (let ((g '(:algebra/zero)))
      (dolist (c binders)
        (setf g (translate-clause g c)))
      ;; Each filter wraps separately as a :algebra/filter so the
      ;; evaluator's :exists / :not-exists sentinel dispatch can see
      ;; them at the top of each filter expression. Conjunction is
      ;; implicit in the nesting: Filter(F1, Filter(F2, ..., Filter(Fn, G))).
      (dolist (f filters)
        (setf g `(:algebra/filter ,f ,g)))
      g)))

(defun translate-clause (g clause)
  "Fold CLAUSE into the running algebra expression G."
  (case (first clause)
    (:bgp
     (join-algebra g `(:algebra/bgp ,@(rest clause))))
    (:optional
     ;; Per SPARQL 1.1 §18.2.2.6: when the OPTIONAL body translates
     ;; to Filter(F1, Filter(F2, ..., P)), pull ALL the top-stacked
     ;; filters out and combine as the LeftJoin's condition. The
     ;; inner Filter ops carry the FILTERs of the body (each one
     ;; emitted by translate-group-graph-pattern's per-filter wrap),
     ;; so the LeftJoin condition is conjunction of every top filter.
     ;; This is the spec's "FILTER inside OPTIONAL is the LeftJoin's
     ;; expr, not an inner-restricting Filter" rule (W3C
     ;; algebra/opt-filter-2: OPTIONAL { BGP FILTER(?v=2) FILTER(?w=3) }
     ;; needs both filters at the join seam, since ?v binds in outer
     ;; but ?w binds in inner).
     ;;
     ;; Only the body's OWN filters (its FILTER clauses, SPARQL 1.1 Query
     ;; §18.2.2.7's Filter(X, G) on top of its translation) are peeled.
     ;; A filter of a group nested in the braces — `OPTIONAL { { P
     ;; FILTER(F) } }' — reaches the top only because JOIN-ALGEBRA
     ;; replaces Join(Z, A) by A as it translates; SPARQL 1.1 Query
     ;; §18.2.2.6 sees Join(Z, Filter(F, P)), not of the form Filter, so
     ;; F stays scoped to the nested group. SPARQL 1.1 Query §18.2.2's
     ;; note: `Applying the simpification step after all the translation
     ;; of graph patterns is the preferred reading.' (internal record of 2026-11-23, W3C
     ;; dawg-optional-filter-005-not-simplified.)
     (multiple-value-bind (inner-stripped expr)
         (peel-filters (translate-group-graph-pattern (second clause))
                       (count :filter (second clause) :key #'first))
       `(:algebra/leftjoin ,g ,inner-stripped ,(or expr :true))))
    (:union
     (join-algebra g
                   `(:algebra/union
                     ,(translate-group-graph-pattern (second clause))
                     ,(translate-group-graph-pattern (third clause)))))
    (:minus
     `(:algebra/minus ,g ,(translate-group-graph-pattern (second clause))))
    (:bind
     ;; AST shape: (:bind expr var-name) per bind-clause constructor.
     `(:algebra/extend ,g ,(third clause) ,(second clause)))
    (:values
     ;; AST shape: (:values variables rows).
     (join-algebra g `(:algebra/values ,(second clause) ,(third clause))))
    (:graph
     ;; AST shape: (:graph target inner-clauses).
     (join-algebra g
                   `(:algebra/graph
                     ,(second clause)
                     ,(translate-group-graph-pattern (third clause)))))
    (:subquery
     ;; AST shape: (:subquery select-ast).
     (join-algebra g `(:algebra/subquery ,(second clause))))
    (:group
     ;; v0.17 wrapper introduced for FILTER-inside-nested-group; the
     ;; algebra translation handles scoping natively, so :group just
     ;; means "evaluate inner as its own algebra and join with outer".
     (join-algebra g (translate-group-graph-pattern (second clause))))
    (t (error 'sparql-internal-error
              :message (format nil "translate-clause: unknown clause ~S" clause)))))

(defun peel-filters (op &optional limit)
  "Strip off the top-stacked `(:algebra/filter F P)` wrappers from
   OP — all of them, or the outermost LIMIT — returning (values
   inner-op combined-expr). When multiple filters are stacked, the
   combined expr is the conjunction. Used by the OPTIONAL translator
   to fold the body's own filters into the LeftJoin's condition per
   SPARQL 1.1 Query §18.2.2.6; LIMIT is their count, so that a filter
   of a nested group is left inside (internal record of 2026-11-23)."
  (let ((conditions nil)
        (current op))
    (loop while (and (consp current)
                     (eq (first current) :algebra/filter)
                     (or (null limit) (< (length conditions) limit)))
          do (push (second current) conditions)
             (setf current (third current)))
    (values current
            (cond
              ((null conditions) nil)
              ((= 1 (length conditions)) (first conditions))
              (t
               ;; XPath's `:and` IR dispatch is binary (eval-xpath-ir
               ;; consumes second/third positions). Build a right-
               ;; folded chain instead of a flat n-ary form. Don't
               ;; call `nreverse` twice — it's destructive and the
               ;; second call would re-reverse to source order.
               (let ((source-order (reverse conditions)))
                 (reduce (lambda (acc f) `(:and ,f ,acc))
                         (rest source-order)
                         :initial-value (first source-order))))))))

(defun join-algebra (g sub)
  "Smart Join: if G is the unit `:algebra/zero`, the result is just
   SUB. Otherwise Join(G, SUB)."
  (cond
    ((equal g '(:algebra/zero)) sub)
    (t `(:algebra/join ,g ,sub))))

;;; ===================================================================
;;; Bottom-up evaluator
;;; ===================================================================

(defun eval-algebra (op ds)
  "Evaluate algebra operator tree OP against dataset DS. Returns a
   list of solution-mappings."
  (case (first op)
    (:algebra/zero
     ;; Unit multiset: a single empty solution mapping {μ_0}.
     (list nil))
    (:algebra/bgp
     ;; Evaluate against the current ACTIVE graph (default unless
     ;; wrapped by :algebra/graph).
     (eval-bgp (rest op) ds (list nil)))
    (:algebra/join
     (sparql-join (eval-algebra (second op) ds)
                  (eval-algebra (third op) ds)))
    (:algebra/leftjoin
     (algebra-eval-leftjoin (second op) (third op) (fourth op) ds))
    (:algebra/filter
     (algebra-eval-filter (second op) (third op) ds))
    (:algebra/union
     ;; Per §18.5: multiset union. The spec keeps both branches'
     ;; bindings; mismatched variables stay unbound on the side that
     ;; doesn't have them.
     (append (eval-algebra (second op) ds)
             (eval-algebra (third op) ds)))
    (:algebra/minus
     (algebra-eval-minus (second op) (third op) ds))
    (:algebra/extend
     (algebra-eval-extend (second op) (third op) (fourth op) ds))
    (:algebra/graph
     (algebra-eval-graph (second op) (third op) ds))
    (:algebra/values
     (eval-values (second op) (third op) (list nil)))
    (:algebra/subquery
     (algebra-eval-subquery (second op) ds))
    (t (error 'sparql-internal-error
              :message (format nil "eval-algebra: unknown op ~S" (first op))))))

(defun algebra-eval-leftjoin (left-op right-op expr ds)
  "LeftJoin(L, R, expr) per SPARQL §18.5: for each μ_L ∈ L,
     - if some μ_R ∈ R is compatible with μ_L AND expr(μ_L ⊕ μ_R)
       is true, emit μ_L ⊕ μ_R for each such μ_R
     - else emit μ_L unchanged
   EXPR = :TRUE means no filter (just compatibility)."
  (let ((left (eval-algebra left-op ds))
        (right (eval-algebra right-op ds)))
    (loop for ml in left
          for matches = (loop for mr in right
                              for merged = (merge-compatible-solutions ml mr)
                              when (and merged
                                        (algebra-leftjoin-expr-holds expr merged))
                              collect merged)
          nconc (cond
                  (matches matches)
                  (t (list ml))))))

(defun algebra-leftjoin-expr-holds (expr solution)
  "Evaluate the LeftJoin's EXPR against SOLUTION. EXPR is :TRUE
   when the OPTIONAL had no FILTER inside (typical case). Otherwise
   it's an XPath IR boolean expression — true iff filter-passes-p."
  (cond
    ((eq expr :true) t)
    (t (filter-passes-p expr solution))))

(defun algebra-eval-filter (expr inner-op ds)
  "Filter(F, P): evaluate P, then drop solutions where F is false /
   errors / unbound (effective boolean false).

   FILTER expressions can carry the :exists / :not-exists sentinels
   the parser embeds for FILTER (NOT) EXISTS { ... } syntax. Per
   §17.4.1.5 EXISTS evaluates the inner group-pattern against the
   current solution and returns true iff it produces ≥1 result.
   We dispatch the inner evaluation through the algebra path too —
   keeping scoping consistent with the rest of the algebra tree."
  (let ((inner-solutions (eval-algebra inner-op ds)))
    (cond
      ((and (consp expr) (eq (car expr) :exists))
       (loop for sol in inner-solutions
             when (exists-holds-p (second expr) sol ds)
             collect sol))
      ((and (consp expr) (eq (car expr) :not-exists))
       (loop for sol in inner-solutions
             unless (exists-holds-p (second expr) sol ds)
             collect sol))
      (t
       (let ((*filter-passes-dataset* ds))
         (loop for sol in inner-solutions
               when (filter-passes-p expr sol)
               collect sol))))))

(defun %exists-index (inner-group-pattern ds)
  "INNER-GROUP-PATTERN's solutions over DS in the active graph, as (ALL
   VARS TABLES): ALL the solutions; VARS the variables every one of them
   binds; TABLES, by key set, the solutions hashed on those of VARS an outer
   solution binds (%EXISTS-CANDIDATES builds each on first use). Memoised
   per pattern, dataset and active graph in *EXISTS-MEMO* while a query
   evaluates; computed afresh without one."
  (flet ((build ()
           (let ((all (eval-algebra (translate-group-graph-pattern inner-group-pattern) ds)))
             (list all (%always-bound-vars all) (make-hash-table :test 'equal)))))
    (if (null *exists-memo*)
        (build)
        (let* ((entries (gethash inner-group-pattern *exists-memo*))
               (context (cons ds *current-graph*))
               (hit (assoc context entries :test #'equal)))
          (if hit
              (cdr hit)
              (let ((index (build)))
                (push (cons context index) (gethash inner-group-pattern *exists-memo*))
                index))))))

(defun %exists-candidates (index outer-solution)
  "The inner solutions of INDEX (%EXISTS-INDEX) that can be compatible with
   OUTER-SOLUTION: those agreeing on every variable both bind which every
   inner solution binds — found by hash on that key set, the table built
   the first time the key set is asked; all of them when there is none."
  (destructuring-bind (all vars tables) index
    (let ((keys (remove-if-not (lambda (v) (solution-bound-p outer-solution v)) vars)))
      (if (null keys)
          all
          (let ((table (or (gethash keys tables)
                           (let ((table (make-hash-table :test 'equal)))
                             (dolist (inner (reverse all))
                               (push inner (gethash (mapcar (lambda (v) (rdf::term-key (solution-lookup inner v)))
                                                            keys)
                                                    table)))
                             (setf (gethash keys tables) table)))))
            (gethash (mapcar (lambda (v) (rdf::term-key (solution-lookup outer-solution v))) keys)
                     table))))))

(defun exists-holds-p (inner-group-pattern outer-solution ds)
  "Evaluate INNER-GROUP-PATTERN against OUTER-SOLUTION's bindings.
   Returns T iff the inner produces ≥1 result. Per §17.4.1.5 EXISTS
   joins outer's bindings into the inner: bound variables become
   ground in the inner pattern.

   The inner's solutions do not depend on OUTER-SOLUTION — it is evaluated
   alone and its solutions are checked for compatibility — so within one
   query they are computed ONCE (%EXISTS-INDEX, memoised in *EXISTS-MEMO*)
   and the candidates found by hash on the variables both sides bind
   (%EXISTS-CANDIDATES), where they were computed afresh for every outer
   solution (2026-10-22, afl-tog T5: a NOT EXISTS over 900 test sets took
   261 s). The answer is unchanged: MERGE-COMPATIBLE-SOLUTIONS still decides
   each candidate."
  ;; Filter inner solutions by compatibility with outer-solution.
  ;; A compatible inner solution exists iff the join would produce
  ;; ≥1 row. This implements EXISTS-as-LeftJoin-existence semantics.
  (and (some (lambda (inner) (merge-compatible-solutions outer-solution inner))
             (%exists-candidates (%exists-index inner-group-pattern ds) outer-solution))
       t))

(defun algebra-eval-minus (left-op right-op ds)
  "Minus(L, R) per §18.5: keep μ_L ∈ L unless some μ_R ∈ R is
   compatible AND dom(μ_L) ∩ dom(μ_R) is non-empty."
  (let ((right (eval-algebra right-op ds)))
    (loop for ml in (eval-algebra left-op ds)
          unless (some (lambda (mr)
                         (and (solutions-share-variables-p ml mr)
                              (merge-compatible-solutions ml mr)))
                       right)
          collect ml)))

(defun solutions-share-variables-p (a b)
  "True if A and B have at least one common bound variable."
  (some (lambda (binding-a)
          (let ((name (car binding-a)))
            (and (cdr binding-a)
                 (solution-bound-p b name))))
        a))

(defun algebra-eval-extend (inner-op var expr ds)
  "Extend(P, var, expr) per §18.5 @extend-is-bind = BIND. For each μ ∈ P, evaluate
   EXPR and bind result to VAR. If EXPR errors, VAR stays unbound.

   Arg order matches the algebra-tree shape `(:algebra/extend P var
   expr)` per §18.5 @operator-arity-order (the operator-arity is fixed in that order, so
   keeping the function signature aligned avoids transposed-arg bugs
   in the dispatch — W3C now01/rand01/uuid01 stumbled on this when
   var arrived in the expr slot and got force-passed to format which
   tries to string-coerce the QFUNC form)."
  (loop for sol in (eval-algebra inner-op ds)
        collect (let ((val (with-solution-bnodes (eval-form-on-solution expr sol))))
                  (cond
                    (val (solution-bind sol var
                                         (xpath-result-to-term val expr)))
                    (t sol)))))

(defun algebra-eval-graph (target inner-op ds)
  "Graph(target, P) per SPARQL §18.6: evaluate P with the ACTIVE
   graph rebound to TARGET's named graph. TARGET is an absolute IRI
   string, a (:variable name) form (iterate over all named graphs),
   or :default. The active graph is restored after evaluation."
  (cond
    ((variable-form-p target)
     ;; GRAPH ?g { P } — iterate over every named graph, binding ?g
     ;; for each, and union the results.
     (let ((var-name (variable-name target))
           (out nil))
       (dolist (entry (rdf:dataset-named-graphs ds))
         (let* ((iri (car entry))
                (named (cdr entry)))
           (let ((*current-graph* named))
             (dolist (sol (eval-algebra inner-op ds))
               ;; Extend each inner solution with ?g → IRI (if not
               ;; already bound and consistent).
               (cond
                 ((solution-bound-p sol var-name)
                  (when (rdf:term= (solution-lookup sol var-name) iri)
                    (push sol out)))
                 (t (push (solution-bind sol var-name iri) out)))))))
       (nreverse out)))
    (t
     (let ((named (rdf:dataset-named-graph ds target)))
       (cond
         ((null named) nil)
         (t (let ((*current-graph* named))
              (eval-algebra inner-op ds))))))))

(defun algebra-eval-subquery (select-ast ds)
  "Sub-SELECT inside a group. Evaluate the sub-query and return its
   solution list. INHERIT-ACTIVE-GRAPH so an enclosing GRAPH ?g
   continues to scope the sub-query's BGPs (W3C sq01-sq05).

   @grammar/SubSelect-at-group-top — see parser/main.lisp:1220 for
   the parser's two-branch detection; this is the algebra evaluator."
  (eval-select-query select-ast ds :inherit-active-graph t))

;;; ===================================================================
;;; Bridge: algebra path called from eval-select-query
;;; ===================================================================

(defun eval-where-via-algebra (where-clauses ds)
  "Public entry called from eval-select-query / -ask / -construct
   when *sparql-use-algebra* is non-NIL. Translates WHERE-CLAUSES to
   an algebra tree and evaluates it."
  (let ((tree (translate-group-graph-pattern where-clauses)))
    (eval-algebra tree ds)))
