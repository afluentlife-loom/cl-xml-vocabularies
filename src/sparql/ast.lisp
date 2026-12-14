;;;; ast.lisp — s-sparql AST constructors + predicates: SPARQL 1.1 §18's algebra
;;;; (an undeclared § or @grammar/ anchor here is SPARQL 1.1's).
;;;;
;;;; Same convention as s-xquery: keyword-tagged s-expressions are
;;;; the AST. These helpers are programmatic constructors for callers
;;;; that prefer building forms function-by-function rather than
;;;; quasi-quoting whole queries. Both produce identical AST.

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Variables and triple patterns
;;; ===================================================================

(defun var (name)
  "Build a SPARQL variable form. NAME is the variable name without
   the leading '?'. Used in triple patterns and projection lists.

   Named VAR rather than VARIABLE because the CL package locks
   reserve VARIABLE (it's a standardised documentation type; see
   `(documentation X 'variable)`). VAR is also closer to SPARQL
   surface-syntax intuition."
  `(:var ,name))

(defun triple-pattern (subject predicate object)
  "A triple pattern is a 3-element list. Subjects and objects can
   be IRI strings, (:var ...) forms, literal structs, or blank-node
   structs. Predicates can be IRI strings or (:var ...). The list-
   shape is deliberately bare — it makes the pattern look like a
   triple at the call site."
  (list subject predicate object))

(defparameter +rdf-reifies+
  (concatenate 'string rdf:+rdf-namespace+ "reifies")
  "rdf:reifies, the predicate a reified triple `<< s p o ~ r >>' and an
   annotation `{| … |}' stand for: r rdf:reifies <<( s p o )>> (the
   expectations of the sparql12 eval-triple-terms manifest, e.g.
   pattern-01.srj, bind it as ?q).")

(defun triple-term-pattern-p (form)
  "True iff FORM is a (:triple-term S P O) pattern — a triple term with a
   variable somewhere in it (TRIPLE-TERM-PATTERN)."
  (and (consp form) (eq (car form) :triple-term)))

(defun triple-term-pattern (subject predicate object)
  "A SPARQL 1.2 triple term `<<( s p o )>>' in a pattern or template
   (internal record of 2026-12-07, @grammar/triple-terms). A GROUND one — no (:var …) at any
   depth — is the RDF term itself, an RDF:TRIPLE in term position, the
   value the data reader gives `<<( s p o )>>'; one with a variable is the
   pattern (:triple-term S P O), which matching resolves component-wise
   (RESOLVE-PATTERN-SLOT, EXTEND-OR-CHECK). The authority is the W3C
   sparql12 test manifests and the draft, tracked since internal record of 2026-12-08:
   spec:sparql12-query#rTripleTerm “TripleTerm”."
  (flet ((ground-p (x)
           (not (or (variable-form-p x) (triple-term-pattern-p x)))))
    (if (and (ground-p subject) (ground-p predicate) (ground-p object))
        (rdf:make-triple :subject subject :predicate predicate :object object)
        (list :triple-term subject predicate object))))

;;; ===================================================================
;;; Group-pattern clauses
;;; ===================================================================

(defun bgp (&rest triple-patterns)
  "Build a basic graph pattern — a conjunctive group of triple
   patterns. All patterns must be satisfied jointly."
  `(:bgp ,@triple-patterns))

(defun filter-clause (expression)
  "Build a :filter clause. EXPRESSION is an XPath-evaluable boolean
   predicate over the current solution's bindings (SPARQL variables
   become $-prefixed XPath variables in the predicate's environment)."
  `(:filter ,expression))

(defun optional-clause (group-pattern)
  "Build an :optional clause. GROUP-PATTERN is a list of clauses
   evaluated as a left-outer-join against the running solutions."
  `(:optional ,group-pattern))

(defun union-clause (left-pattern right-pattern)
  "Build a :union clause. LEFT and RIGHT are group-patterns;
   evaluation produces the UNION of both branches' solutions
   (multiset union — duplicates preserved)."
  `(:union ,left-pattern ,right-pattern))

(defun minus-clause (group-pattern)
  "Build a :minus clause. GROUP-PATTERN is evaluated as a left-anti-
   join: drop solutions from the running set if they have a
   compatible match in the inner pattern's solutions."
  `(:minus ,group-pattern))

(defun bind-clause (expression var-name)
  "Build a :bind clause. The XPath-evaluable EXPRESSION is computed
   against each running solution and the result is bound to VAR-NAME."
  `(:bind ,expression ,var-name))

(defun exists-expression (group-pattern &key negated)
  "Build a (sentinel) form usable inside FILTER expressions to
   represent EXISTS / NOT EXISTS sub-queries. The evaluator detects
   this at FILTER time."
  `(,(if negated :not-exists :exists) ,group-pattern))

;;; ===================================================================
;;; SELECT query
;;; ===================================================================

(defun select (&key variables where (distinct nil) limit offset order-by
                    group-by having datasets values)
  "Build a :select query form.
     VARIABLES — list of projection items (each `(:var ...)` or
                 `(:proj name expr)`) or :all for SELECT *
     WHERE     — list of group-pattern clauses
     DISTINCT  — boolean
     LIMIT, OFFSET — solution modifiers
     ORDER-BY  — list of order-comparators, each (:asc form) or (:desc form)
     GROUP-BY  — list of grouping-keys (each variable or
                 (:group-expr name expr) or expr)
     HAVING    — list of XPath-IR filter expressions on group results
     DATASETS  — v0.12: FROM / FROM NAMED clauses; plist
                 `(:default (iri ...) :named (iri ...))` or NIL.
                 When non-NIL, eval-select-query builds a temp
                 dataset view (same shape as USING in updates).
     VALUES    — the trailing ValuesClause, a (:values variables rows)
                 form or NIL: joined after Group and HAVING, before ORDER
                 BY (SPARQL 1.1 Query, section 18.2.4.3). Until internal record of 2026-11-27
                 it was appended to WHERE, joined before grouping and
                 inside WHERE's FILTERs.
   @grammar/trailing-ValuesClause — SITES at SP-PARSE-SOLUTION-MODIFIER."
  `(:select
    ,@(when distinct (list :distinct t))
    :variables ,variables
    :where ,where
    ,@(when group-by (list :group-by group-by))
    ,@(when having (list :having having))
    ,@(when order-by (list :order-by order-by))
    ,@(when limit (list :limit limit))
    ,@(when offset (list :offset offset))
    ,@(when datasets (list :datasets datasets))
    ,@(when values (list :values values))))

(defun proj-expr (name expr)
  "Build a (expr AS ?name) projection item."
  `(:proj ,name ,expr))

(defun aggregate-call (op &key (distinct nil) expr separator)
  "Build an aggregate-call form. OP is :count :sum :min :max :avg
   :sample :group-concat. EXPR may be NIL (means COUNT(*)).
   SEPARATOR is for GROUP_CONCAT."
  `(:aggregate ,op
    ,@(when distinct (list :distinct t))
    ,@(when expr (list :expr expr))
    ,@(when separator (list :separator separator))))

(defun ask (&key where group-by having order-by limit offset datasets values)
  "Build an :ask query form. Returns boolean — true iff the WHERE
   group-pattern has at least one solution once its SolutionModifier is
   applied (GROUP-BY, HAVING, ORDER-BY, LIMIT, OFFSET as SELECT's: SPARQL
   1.1 Query, section 19.8, [12] AskQuery ends in [18] SolutionModifier;
   section 18.2.5 applies it before the query form).
   @grammar/SolutionModifier-every-form — SITES at SP-PARSE-SOLUTION-MODIFIER.
   VALUES is [2] Query's trailing ValuesClause, as SELECT's (internal record of 2026-11-27).
   @grammar/trailing-ValuesClause — SITES at SP-PARSE-SOLUTION-MODIFIER.
   DATASETS is [12]'s DatasetClause*, FROM / FROM NAMED, as CONSTRUCT's
   (internal record of 2026-12-08, decision of 2026-12-08)."
  `(:ask :where ,where
    ,@(when group-by (list :group-by group-by))
    ,@(when having (list :having having))
    ,@(when order-by (list :order-by order-by))
    ,@(when limit (list :limit limit))
    ,@(when offset (list :offset offset))
    ,@(when datasets (list :datasets datasets))
    ,@(when values (list :values values))))

(defun describe-query (&key resources where group-by having order-by limit offset datasets values)
  "Build a :describe query form. Named DESCRIBE-QUERY rather than
   DESCRIBE because the CL package locks reserve DESCRIBE (the
   inspector function); using it as a constructor name violates the
   COMMON-LISP package lock on SBCL — same constraint that made VAR
   the constructor name for `?variable` back in v0.1.
     RESOURCES — list of explicit IRIs / variables to describe
     WHERE     — optional group-pattern; each variable binding adds
                 a resource to the description set
   The resulting graph contains every triple where one of the
   identified resources is the subject (simple form — Concise
   Bounded Description deferred).
     GROUP-BY, HAVING, ORDER-BY, LIMIT, OFFSET — the SolutionModifier,
                 applied to WHERE's solutions before the resources are
                 read from them (SPARQL 1.1 Query, section 19.8, [11]
                 DescribeQuery; section 18.2.5)
   @grammar/SolutionModifier-every-form — SITES at SP-PARSE-SOLUTION-MODIFIER.
     DATASETS — [11]'s DatasetClause*, FROM / FROM NAMED, as CONSTRUCT's
                 (internal record of 2026-12-08, decision of 2026-12-08).
     VALUES — [2] Query's trailing ValuesClause, as SELECT's (internal record of 2026-11-27).
   @grammar/trailing-ValuesClause — SITES at SP-PARSE-SOLUTION-MODIFIER."
  `(:describe
    :resources ,resources
    :where ,where
    ,@(when group-by (list :group-by group-by))
    ,@(when having (list :having having))
    ,@(when order-by (list :order-by order-by))
    ,@(when limit (list :limit limit))
    ,@(when offset (list :offset offset))
    ,@(when datasets (list :datasets datasets))
    ,@(when values (list :values values))))

(defun construct (&key template where group-by having order-by limit offset datasets values)
  "Build a :construct query form. TEMPLATE is a list of triple-
   patterns; for each solution of WHERE, the template is instantiated
   by substituting variables with their bindings. Patterns with any
   unbound variable are dropped. The resulting triples form a graph
   (multiset; duplicates eliminated).

   DATASETS, when non-NIL, is the :default / :named plist parsed from
   FROM / FROM NAMED clauses; eval-construct-query builds a temp
   dataset view from it (constructwhere04 / similar).

   @grammar/CONSTRUCT-from-datasets — v0.18.14 (constructwhere04)
   SITES:
     parser/main.lisp     sp-parse-construct         (FROM clause capture)
     ast.lisp             construct                   (this — :datasets slot)
     eval/eval.lisp       eval-construct-query       (build-using-dataset)

   GROUP-BY, HAVING, ORDER-BY, LIMIT, OFFSET: the SolutionModifier, applied
   to WHERE's solutions before the template is (SPARQL 1.1 Query, section
   19.8, [10] ConstructQuery; section 18.2.5).
   @grammar/SolutionModifier-every-form — SITES at SP-PARSE-SOLUTION-MODIFIER.
   VALUES: [2] Query's trailing ValuesClause, as SELECT's (internal record of 2026-11-27).
   @grammar/trailing-ValuesClause — SITES at SP-PARSE-SOLUTION-MODIFIER."
  `(:construct
    :template ,template
    :where ,where
    ,@(when group-by (list :group-by group-by))
    ,@(when having (list :having having))
    ,@(when order-by (list :order-by order-by))
    ,@(when limit (list :limit limit))
    ,@(when offset (list :offset offset))
    ,@(when datasets (list :datasets datasets))
    ,@(when values (list :values values))))

(defun values-clause (variables rows)
  "Build a :values clause that introduces inline data.
     VARIABLES — list of variable names (strings, no leading ?)
     ROWS      — list of rows, each a list of terms (one per
                 variable, NIL marks UNDEF)"
  `(:values ,variables ,rows))

;;; ===================================================================
;;; Property paths (SPARQL 1.1)
;;; ===================================================================
;;;
;;;   plain IRI (string)            simple predicate match
;;;   (:path-mod p :star)           p*  (zero-or-more)
;;;   (:path-mod p :plus)           p+  (one-or-more)
;;;   (:path-mod p :question)       p?  (zero-or-one)
;;;   (:path-seq p1 p2 ...)         p1/p2/...
;;;   (:path-alt p1 p2 ...)         p1|p2|...
;;;   (:path-inverse p)             ^p
;;;   (:path-neg p1 ...)            !(p1|...)  — set of forbidden preds

(defun graph-clause (iri-or-var inner-pattern)
  "Build a :graph clause. IRI-OR-VAR selects the named graph;
   if a variable, the inner pattern is evaluated against EACH
   named graph in the dataset and the variable bound to that
   graph's IRI."
  `(:graph ,iri-or-var ,inner-pattern))

;;; ===================================================================
;;; SPARQL Update query forms (SPARQL 1.1 Update spec)
;;; ===================================================================
;;;
;;; Five top-level update forms are supported in v0.9:
;;;
;;;   (:insert-data     :triples (...))
;;;   (:delete-data     :triples (...))
;;;   (:delete-where    :where   (group-pattern))
;;;   (:modify          :delete (template) :insert (template) :where (group-pattern))
;;;   (:update-sequence :ops (op1 op2 ...))   — `;`-separated chain
;;;
;;; INSERT { ... } WHERE { ... } and DELETE { ... } WHERE { ... } both
;;; map to (:modify ...) with one or the other template empty.
;;;
;;; Graph-management forms (LOAD / CLEAR / CREATE / DROP / COPY /
;;; MOVE / ADD) are deferred to v0.9.5 — they need named-graph
;;; mutation primitives we haven't built yet.

(defun insert-data (triples)
  "INSERT DATA { triples } — append the literal triples to the
   default graph. No template variables; ground triples only."
  `(:insert-data :triples ,triples))

(defun delete-data (triples)
  "DELETE DATA { triples } — remove the literal triples from the
   default graph. Ground triples only."
  `(:delete-data :triples ,triples))

(defun delete-where (where)
  "DELETE WHERE { pattern } — for each solution to PATTERN, the
   pattern's instantiated triples become the deletion set. The
   delete template equals the pattern."
  `(:delete-where :where ,where))

(defun modify-update (&key delete insert where using)
  "DELETE { template } INSERT { template }
   USING <iri>* USING NAMED <iri>* WHERE { pattern }
   — run WHERE against the dataset overridden by USING (USING <iri>
   sets the active graph for the WHERE; USING NAMED <iri> binds a
   named graph for GRAPH ?g blocks). For each solution, the DELETE
   template's instantiated triples are removed and the INSERT
   template's are added. DELETE-only and INSERT-only forms pass
   NIL for the absent slot. USING is a plist (:default (iris...)
   :named (iris...)) or NIL."
  `(:modify
    ,@(when delete (list :delete delete))
    ,@(when insert (list :insert insert))
    ,@(when using (list :using using))
    :where ,where))

(defun load-update (iri &key into-graph silent)
  "LOAD [SILENT] <iri> [INTO GRAPH <iri>] — fetch the document at IRI
   and add its triples to the active graph (default if INTO-GRAPH
   not given). SILENT swallows fetch / parse errors."
  `(:load-update :iri ,iri
    ,@(when into-graph (list :into-graph into-graph))
    ,@(when silent (list :silent silent))))

(defun update-sequence (&rest ops)
  "Build an update-sequence from `;`-separated update ops. Each op
   is itself a complete update form. Per SPARQL Update §3.1.3,
   updates in a sequence run left-to-right against the cumulative
   dataset state."
  `(:update-sequence :ops ,ops))

;;; ===================================================================
;;; v0.9.5: graph-management + named-graph mutation forms
;;; ===================================================================

(defun graph-template (iri triples)
  "A `GRAPH iri { triples }` block inside an INSERT/DELETE template.
   Tags the triples with the destination named graph IRI."
  `(:graph-template ,iri ,triples))

(defun with-update (iri op)
  "WITH iri <update-op> — sets the active default graph for OP to
   the named graph at IRI. Per SPARQL Update §3.1.3, WITH applies to the
   scope of the immediately-following update operation."
  `(:with ,iri ,op))

(defun clear-update (target &key silent)
  "CLEAR target — empty the target graph(s) but keep their existence.
   TARGET is :default | :named | :all | iri-string."
  `(:clear ,target ,@(when silent (list :silent t))))

(defun drop-update (target &key silent)
  "DROP target — remove the target graph(s) entirely. TARGET shape
   matches CLEAR."
  `(:drop ,target ,@(when silent (list :silent t))))

(defun create-update (iri &key silent)
  "CREATE GRAPH iri — register an empty named graph."
  `(:create ,iri ,@(when silent (list :silent t))))

(defun copy-update (src dst &key silent)
  "COPY src TO dst — replace dst's contents with a copy of src's.
   src/dst shape: :default or iri-string."
  `(:copy ,src ,dst ,@(when silent (list :silent t))))

(defun move-update (src dst &key silent)
  "MOVE src TO dst — like COPY then CLEAR src."
  `(:move ,src ,dst ,@(when silent (list :silent t))))

(defun add-update (src dst &key silent)
  "ADD src TO dst — append src's triples to dst, leaving src in place."
  `(:add ,src ,dst ,@(when silent (list :silent t))))

(defun path-mod (p mod) `(:path-mod ,p ,mod))
(defun path-seq (&rest paths) `(:path-seq ,@paths))
(defun path-alt (&rest paths) `(:path-alt ,@paths))
(defun path-inverse (p) `(:path-inverse ,p))
(defun path-neg (&rest paths) `(:path-neg ,@paths))

;;; ===================================================================
;;; Predicates
;;; ===================================================================

(defun variable-form-p (form)
  "True iff FORM is a (:var ...) variable reference."
  (and (consp form) (eq (car form) :var)))

(defun variable-name (form)
  "Extract the variable name from a (:var name) form."
  (and (variable-form-p form) (second form)))

(defun bgp-form-p (form)
  (and (consp form) (eq (car form) :bgp)))

(defun filter-form-p (form)
  (and (consp form) (eq (car form) :filter)))

(defun optional-form-p (form)
  (and (consp form) (eq (car form) :optional)))

(defun union-form-p (form)
  (and (consp form) (eq (car form) :union)))

(defun minus-form-p (form)
  (and (consp form) (eq (car form) :minus)))

(defun bind-form-p (form)
  (and (consp form) (eq (car form) :bind)))

(defun graph-clause-form-p (form)
  (and (consp form) (eq (car form) :graph)))

(defun proj-form-p (form)
  (and (consp form) (eq (car form) :proj)))

(defun aggregate-form-p (form)
  (and (consp form) (eq (car form) :aggregate)))

(defun select-form-p (form)
  (and (consp form) (eq (car form) :select)))

(defun ask-form-p (form)
  (and (consp form) (eq (car form) :ask)))

(defun construct-form-p (form)
  (and (consp form) (eq (car form) :construct)))

(defun describe-form-p (form)
  (and (consp form) (eq (car form) :describe)))

(defun subquery-form-p (form)
  (and (consp form) (eq (car form) :subquery)))

(defun values-form-p (form)
  (and (consp form) (eq (car form) :values)))

(defun path-form-p (form)
  "True iff FORM is a property-path expression (vs a plain IRI/var
   predicate). Plain IRI strings and variable forms are NOT path-
   forms — they're handled by the existing graph-match path."
  (and (consp form)
       (member (car form) '(:path-mod :path-seq :path-alt
                            :path-inverse :path-neg))))

;;; ===================================================================
;;; Solution-mapping helpers (alist of var-name → term)
;;; ===================================================================

(defun solution-bind (solution var-name value)
  "Return a new solution with VAR-NAME bound to VALUE. If VAR-NAME
   was previously unbound, this is a fresh entry; if previously
   bound and the new value differs, this is INCONSISTENT — caller
   should have checked compatibility first via SOLUTION-COMPATIBLE-P."
  (acons var-name value solution))

(defun solution-lookup (solution var-name)
  "Return the value of VAR-NAME in SOLUTION (or NIL if unbound).
   Caller should use SOLUTION-BOUND-P if NIL is a possible value."
  (cdr (assoc var-name solution :test #'equal)))

(defun solution-bound-p (solution var-name)
  (assoc var-name solution :test #'equal))

(defun solution-canonical-key (sol)
  "Build a string key that uniquely identifies a solution-mapping
   under SPARQL DISTINCT semantics: same variables bound to the same
   terms, modulo binding-order. Each term is rendered with its
   distinguishing surface form — IRI string, blank-node label with a
   `_:` prefix, literal lexical form plus datatype/language tag —
   so distinct values produce distinct keys.
   We can't use cl:equal directly because rdf:literal is a struct,
   and CL struct equality is by identity rather than slot-wise."
  (let ((sorted (sort (copy-list sol) #'string<
                      :key (lambda (b) (princ-to-string (car b))))))
    (with-output-to-string (s)
      (loop for (var . val) in sorted
            do (format s "~A=" var)
               (cond
                 ((stringp val) (format s "<~A>" val))
                 ;; RDF's term accessors, called directly: this system
                 ;; requires /rdf, which loads first (internal record of 2026-12-04, decision
                 ;; 1276; until then each was looked up by name)
                 ((cl-xml-vocabularies/rdf:literal-p val)
                  ;; the base direction too (internal record of 2026-12-08)
                  (format s "\"~A\"^^~A@~A~@[--~A~]"
                          (cl-xml-vocabularies/rdf:literal-lexical-form val)
                          (or (cl-xml-vocabularies/rdf:literal-datatype val) "")
                          (or (cl-xml-vocabularies/rdf:literal-language val) "")
                          (cl-xml-vocabularies/rdf:literal-direction val)))
                 ((cl-xml-vocabularies/rdf:blank-node-p val)
                  (format s "_:~A" (cl-xml-vocabularies/rdf:blank-node-label val)))
                 (t (format s "~S" val)))
               (write-char #\; s)))))

(defun solutions-distinct (solutions)
  "Return the unique solutions per SPARQL DISTINCT semantics —
   solutions are equal iff they bind the same variables to the
   same values (modulo binding order). Implemented via a canonical
   string key per solution; see SOLUTION-CANONICAL-KEY."
  (let ((seen (make-hash-table :test 'equal))
        (result nil))
    (dolist (s solutions)
      (let ((key (solution-canonical-key s)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push s result))))
    (nreverse result)))

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition sparql-error (error)
  ((message :initarg :message :reader sparql-error-message))
  (:report (lambda (c s) (format s "SPARQL: ~A" (sparql-error-message c)))))

;;; ─── Layered error hierarchy (v0.12, 2026-05-10) ────────────────────
;;;
;;; Errors are classified by *recognition complexity* — the layer at
;;; which they're naturally caught. Outer layers do cheap broad
;;; classification; inner layers carry detail. Catch sites at each
;;; boundary catch by parent class; specific subclass + slots are
;;; preserved for inner-detail consumption (debugging, error
;;; reporting, dispatching open-world semantics correctly).
;;;
;;; The hierarchy:
;;;
;;;   sparql-error (root)
;;;     sparql-syntax-error      — Layer 2 (parse-time, in parser.lisp)
;;;     sparql-resolution-error  — Layer 3 (IR-rewrite / static)
;;;     sparql-runtime-error     — Layer 5 (eval of expressions)
;;;       sparql-type-error      — §17.4 @open-world-type-error open-world; FILTER drops solution
;;;       sparql-arity-error     — wrong arg count to a builtin
;;;       sparql-domain-error    — domain violation (log 0, sqrt -1, …)
;;;       sparql-cast-error      — failed xsd:type() cast
;;;     sparql-internal-error    — bugs in our impl; never silently swallow
;;;
;;; sparql-bgp-error and sparql-filter-error (above) are deprecated
;;; siblings retained for back-compat — they were never raised or
;;; caught and the use-case-bound naming is replaced by the
;;; complexity-class-bound hierarchy below.

;; Layer 3: resolution errors (function names, prefixes)
(define-condition sparql-resolution-error (sparql-error)
  ((name :initarg :name :reader sparql-resolution-error-name :initform nil))
  (:report (lambda (c s)
             (format s "SPARQL resolution error: ~A~@[ (~A)~]"
                     (sparql-error-message c)
                     (sparql-resolution-error-name c)))))

(define-condition sparql-unknown-function-error (sparql-resolution-error) ())
(define-condition sparql-undeclared-prefix-error (sparql-resolution-error) ())

;; Layer 5: runtime errors during expression evaluation
(define-condition sparql-runtime-error (sparql-error) ()
  (:report (lambda (c s)
             (format s "SPARQL runtime error: ~A" (sparql-error-message c)))))

(define-condition sparql-type-error (sparql-runtime-error)
  ;; The §17.4 @filter-drops-solution open-world type mismatch. FILTER drops the solution;
  ;; outer expressions (&&, ||) short-circuit per spec.
  ((argument :initarg :argument :reader sparql-type-error-argument
             :initform nil)
   (expected-type :initarg :expected-type
                  :reader sparql-type-error-expected-type :initform nil))
  (:report (lambda (c s)
             (format s "SPARQL type error: ~A~@[ (got ~S, expected ~A)~]"
                     (sparql-error-message c)
                     (sparql-type-error-argument c)
                     (sparql-type-error-expected-type c)))))

(define-condition sparql-arity-error (sparql-runtime-error)
  ((function-name :initarg :function-name
                  :reader sparql-arity-error-function-name :initform nil)
   (expected-arity :initarg :expected-arity
                   :reader sparql-arity-error-expected-arity :initform nil)
   (actual-arity :initarg :actual-arity
                 :reader sparql-arity-error-actual-arity :initform nil))
  (:report (lambda (c s)
             (format s "SPARQL arity error: ~A~@[ in ~A~]~@[ (expected ~A,~]~@[ got ~A)~]"
                     (sparql-error-message c)
                     (sparql-arity-error-function-name c)
                     (sparql-arity-error-expected-arity c)
                     (sparql-arity-error-actual-arity c)))))

(define-condition sparql-domain-error (sparql-runtime-error)
  ((argument :initarg :argument :reader sparql-domain-error-argument
             :initform nil))
  (:report (lambda (c s)
             (format s "SPARQL domain error: ~A~@[ (argument ~S)~]"
                     (sparql-error-message c)
                     (sparql-domain-error-argument c)))))

(define-condition sparql-cast-error (sparql-runtime-error)
  ((source-value :initarg :source-value
                 :reader sparql-cast-error-source-value :initform nil)
   (target-type :initarg :target-type
                :reader sparql-cast-error-target-type :initform nil))
  (:report (lambda (c s)
             (format s "SPARQL cast error: ~A~@[ (~S → ~A)~]"
                     (sparql-error-message c)
                     (sparql-cast-error-source-value c)
                     (sparql-cast-error-target-type c)))))

;; Layer 6: internal errors — bugs in our impl. Never silently swallow.
(define-condition sparql-internal-error (sparql-error) ()
  (:report (lambda (c s)
             (format s "SPARQL internal error (bug in implementation): ~A"
                     (sparql-error-message c)))))

;;; ─── Deprecated (kept for back-compat) ───
;;; These were defined and exported but never used; the v0.12 layered
;;; hierarchy above replaces them. Don't raise these in new code.
(define-condition sparql-bgp-error (sparql-error) ())
(define-condition sparql-filter-error (sparql-error) ())
