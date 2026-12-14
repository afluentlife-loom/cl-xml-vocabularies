;;;; owl-rl.lisp — OWL 2 RL entailment / saturation (Phase 2.1).
;;;;
;;;; UNREACHED LIBRARY CODE (internal record of 2026-12-08, decision of 2026-12-08; recorded by internal record of 2026-12-08). Kept, but nothing
;;;; runs it: its one call is ENTAILMENT-AWARE-DATASET's :owl-rl arm (src/sparql/eval/eval.lisp),
;;;; and nothing in the tree binds the regime to :owl-rl. The W3C DAWG driver, the only binder of
;;;; *SPARQL-ENTAILMENT-REGIME*, picks :simple, :rdf or :rdfs, and its RUN-ONE-QUERY-TEST was
;;;; compiled trusting PICK-SUPPORTED-REGIME's derived type (MEMBER :RDFS :SIMPLE :RDF), so even
;;;; a redefined picker cannot hand it :owl-rl. No test or tool names this file's functions; the
;;;; gate never runs it. A change here is untested by anything but its author.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this module is
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; OWL 2 RL ("Rule Language") is the profile of OWL 2 designed for
;;;; implementation by rule-based engines over RDF triples. The W3C
;;;; specification defines OWL 2 RL semantics as a Datalog-shaped
;;;; rule set:
;;;;   spec:owl2-profiles#Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules “Reasoning in OWL 2 RL and RDF Graphs using Rules” @overview
;;;; — 78 entailment rules in Tables 4–9, of which *OWL-RL-RULES* holds
;;;; Tables 5–7's.
;;;;
;;;; This module mirrors the shape of rdfs.lisp: per-rule application
;;;; functions, saturate-to-fixpoint driver, non-mutating closure for
;;;; the SPARQL query-eval boundary. The rule set is intentionally
;;;; smaller than the full OWL 2 RL profile — we ship rules in phases
;;;; aligned with concrete codebase needs surfaced by
;;;; (spec-cohesion:audit-ontology).
;;;;
;;;; Phase 2.1 (this file's initial ship): the two rules that
;;;; immediately retire the audit's :composes-with-symmetry finding:
;;;;
;;;;   prp-symp — symmetric-property rule
;;;;     IF (?p rdf:type owl:SymmetricProperty) AND (?x ?p ?y)
;;;;     THEN (?y ?p ?x)
;;;;
;;;;   prp-inv1 / prp-inv2 — inverse-property rules
;;;;     IF (?p1 owl:inverseOf ?p2) AND (?x ?p1 ?y) THEN (?y ?p2 ?x)
;;;;     IF (?p1 owl:inverseOf ?p2) AND (?x ?p2 ?y) THEN (?y ?p1 ?x)
;;;;
;;;; Follow-on phases 2.2 (range/domain strengthening), 2.3 (someValuesFrom),
;;;; 2.4 (TransitiveProperty), 2.5 (sameAs/differentFrom) ride the same
;;;; infrastructure — each adds rule functions to the registry below.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Decision-Table Consolidation pattern
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The spec defines OWL 2 RL as a *table of rules*. So this file mirrors
;;;; that — the rule registry sits at the top, the dispatcher walks it,
;;;; the per-rule functions live below. See docs/patterns/decision-table-
;;;; consolidation.md for the pattern; the spec-shape match makes this
;;;; the third decision-table consolidation outside SPARQL (after
;;;; equality, EBV, update).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Cleanroom contract
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Operates on a graph, produces a saturated graph (mutating or
;;;; copy-then-mutate via owl-rl-saturated-copy). Knows nothing about
;;;; SPARQL or the entailment-regime toggle that consults it — that
;;;; routing lives in src/sparql/eval/eval.lisp. Errors are classified
;;;; as owl-rl-error subclasses (inheriting from rdf-error like rdfs-).

(in-package #:cl-xml-vocabularies/rdf)

;;; ===================================================================
;;; OWL vocabulary IRIs
;;; ===================================================================

(defparameter +owl-namespace+
  "http://www.w3.org/2002/07/owl#"
  "OWL 2 vocabulary namespace.")

(defparameter +owl-symmetric-property+
  (concatenate 'string +owl-namespace+ "SymmetricProperty"))

(defparameter +owl-inverse-of+
  (concatenate 'string +owl-namespace+ "inverseOf"))

(defparameter +owl-transitive-property+
  (concatenate 'string +owl-namespace+ "TransitiveProperty")
  "Phase 2.2 — prp-trp rule. ?p type TransitiveProperty + (?x ?p ?y)
   + (?y ?p ?z) → (?x ?p ?z).")

(defparameter +owl-equivalent-property+
  (concatenate 'string +owl-namespace+ "equivalentProperty")
  "Phase 2.2 — prp-eqp1/2 rules. Bi-directional property aliasing.")

(defparameter +owl-equivalent-class+
  (concatenate 'string +owl-namespace+ "equivalentClass")
  "Phase 2.2 — cax-eqc1/2 rules. Bi-directional class aliasing.")

(defparameter +owl-restriction+
  (concatenate 'string +owl-namespace+ "Restriction")
  "Phase 2.3 — class of anonymous restriction classes. The OWL 2 RL
   restriction rules pivot on triples of shape (?r a owl:Restriction)
   carrying owl:onProperty + owl:someValuesFrom / owl:hasValue / etc.")

(defparameter +owl-on-property+
  (concatenate 'string +owl-namespace+ "onProperty")
  "Phase 2.3 — restriction → property being constrained.")

(defparameter +owl-some-values-from+
  (concatenate 'string +owl-namespace+ "someValuesFrom")
  "Phase 2.3 — cls-svf1/2 rules. Existential restriction: instances
   are things with at least one onProperty-edge whose value is of the
   restriction class.")

(defparameter +owl-all-values-from+
  (concatenate 'string +owl-namespace+ "allValuesFrom")
  "Phase 2.3 — cls-avf rule. Universal restriction: every onProperty-
   value of a restriction-instance must be of the restriction class.")

(defparameter +owl-has-value+
  (concatenate 'string +owl-namespace+ "hasValue")
  "Phase 2.3 — cls-hv1/2 rules. Value restriction: instances are
   exactly those with a specific onProperty-value.")

(defparameter +owl-thing+
  (concatenate 'string +owl-namespace+ "Thing")
  "Phase 2.3 — top class. Appears in cls-svf2 as the
   trivially-satisfied range case.")

(defparameter +owl-same-as+
  (concatenate 'string +owl-namespace+ "sameAs")
  "Reserved for Phase 2.5 (eq-* rules).")

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition owl-rl-error (rdf-error) ()
  (:documentation
   "Base for OWL 2 RL inference errors. Inherits from rdf-error so
    consumers (SPARQL evaluator) can catch the broader class."))

(define-condition owl-rl-saturation-bound-exceeded (owl-rl-error) ()
  (:documentation
   "OWL 2 RL saturation didn't reach fixpoint within the safety bound.
    Returned with the partially-saturated graph and a warning rather
    than looping forever."))

;;; ===================================================================
;;; Rule registry — Decision-Table Consolidation pattern
;;; ===================================================================
;;;
;;; Each entry: (rule-id apply-fn one-line-spec-text).
;;; The dispatcher walks the table and sums new triples added.
;;; Adding a Phase 2.2/2.3/2.4 rule = add an entry + write its apply-fn.
;;; This is the OWL 2 RL profile's rules, Tables 5–7 — the prp-, cls- and
;;; cax- rules — of
;;;   spec:owl2-profiles#Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules “Reasoning in OWL 2 RL and RDF Graphs using Rules” @rule-set
;;; as Lisp data.

(defparameter *owl-rl-rules*
  ;; rule-id          apply-fn                   spec note
  ;;
  ;; Phase 2.1 (shipped 2026-05-14):
  '((:prp-symp        apply-rule-prp-symp        "?p type SymmetricProperty, (?x ?p ?y) → (?y ?p ?x)")
    (:prp-inv1        apply-rule-prp-inv1        "(?p1 inverseOf ?p2), (?x ?p1 ?y) → (?y ?p2 ?x)")
    (:prp-inv2        apply-rule-prp-inv2        "(?p1 inverseOf ?p2), (?x ?p2 ?y) → (?y ?p1 ?x)")
    ;;
    ;; Phase 2.2 (shipped 2026-05-14) — property/class equivalence + transitive.
    ;; NOTE: prp-rng / prp-dom were originally listed for this phase; they
    ;; turn out to be identical to rdfs2/rdfs3 in the W3C OWL-2 RL spec
    ;; and are already covered by the rdfs-saturation-pass call above.
    ;; This phase ships the rules that actually add new derivations.
    (:prp-eqp1        apply-rule-prp-eqp1        "(?p1 equivalentProperty ?p2), (?x ?p1 ?y) → (?x ?p2 ?y)")
    (:prp-eqp2        apply-rule-prp-eqp2        "(?p1 equivalentProperty ?p2), (?x ?p2 ?y) → (?x ?p1 ?y)")
    (:cax-eqc1        apply-rule-cax-eqc1        "(?c1 equivalentClass ?c2), (?x type ?c1) → (?x type ?c2)")
    (:cax-eqc2        apply-rule-cax-eqc2        "(?c1 equivalentClass ?c2), (?x type ?c2) → (?x type ?c1)")
    (:prp-trp         apply-rule-prp-trp         "?p type TransitiveProperty, (?x ?p ?y), (?y ?p ?z) → (?x ?p ?z)")
    ;;
    ;; Phase 2.3 (shipped 2026-05-14) — owl:Restriction shapes.
    ;; Restrictions are anonymous classes (typically bnodes) carrying
    ;; owl:onProperty + one of someValuesFrom / allValuesFrom / hasValue.
    ;; These rules derive class membership FROM property usage, which
    ;; is the structural inverse of the rdfs:domain/range rules
    ;; (which derive class membership from property declarations).
    (:cls-svf1        apply-rule-cls-svf1        "(?r someValuesFrom ?y), (?r onProperty ?p), (?u ?p ?v), (?v type ?y) → (?u type ?r)")
    (:cls-svf2        apply-rule-cls-svf2        "(?r someValuesFrom owl:Thing), (?r onProperty ?p), (?u ?p ?v) → (?u type ?r)")
    (:cls-hv1         apply-rule-cls-hv1         "(?r hasValue ?y), (?r onProperty ?p), (?u ?p ?y) → (?u type ?r)")
    (:cls-hv2         apply-rule-cls-hv2         "(?r hasValue ?y), (?r onProperty ?p), (?u type ?r) → (?u ?p ?y)")
    (:cls-avf         apply-rule-cls-avf         "(?r allValuesFrom ?y), (?r onProperty ?p), (?u type ?r), (?u ?p ?v) → (?v type ?y)")
    ;;
    ;; Phase 2.5 hook: eq-sym, eq-trans, eq-rep-s, eq-rep-p, eq-rep-o (sameAs)
    ))

;;; ===================================================================
;;; Saturation API — mirrors rdfs.lisp shape exactly
;;; ===================================================================

(defun owl-rl-saturate (graph &key (max-iterations nil))
  "Apply OWL 2 RL entailment rules to GRAPH until fixpoint, mutating
   in place. Returns the same GRAPH (now saturated).

   MAX-ITERATIONS bounds the fixpoint loop; defaults to
   `(* 4 (graph-size graph))`. If exceeded, returns the partially-
   saturated graph and signals an `owl-rl-saturation-bound-exceeded`
   warning.

   v0.18.29 / Phase 2.1: ships prp-symp + prp-inv1 + prp-inv2. The
   fixpoint loop also re-runs RDFS rules (OWL 2 RL is a superset of
   RDFS entailment under the profile), so callers get a single
   saturation pass that covers both regimes."
  (let* ((size-bound (or max-iterations
                         (max 100 (* 4 (graph-size graph)))))
         (iteration 0))
    (loop
      (when (>= iteration size-bound)
        (warn 'owl-rl-saturation-bound-exceeded)
        (return graph))
      (let ((added (owl-rl-saturation-pass graph)))
        (incf iteration)
        (when (zerop added) (return graph))))))

(defun owl-rl-saturation-pass (graph)
  "Apply all registered OWL 2 RL rules once. Returns the number of
   new triples added. Zero means fixpoint reached.

   Per spec:owl2-profiles#Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules “Reasoning in OWL 2 RL and RDF Graphs using Rules”,
   OWL 2 RL entailment includes RDFS
   entailment — so this pass runs the RDFS rules too. The cost is
   amortised by the substrate's idempotent-add semantics."
  (let ((added 0))
    ;; RDFS subset (OWL 2 RL subsumes RDFS).
    (incf added (rdfs-saturation-pass graph))
    ;; OWL 2 RL additions — walk the rule registry.
    (dolist (rule *owl-rl-rules*)
      (let ((apply-fn (second rule)))
        (incf added (funcall apply-fn graph))))
    added))

;;; ===================================================================
;;; Phase 2.1 rule implementations
;;; ===================================================================

(defun apply-rule-prp-symp (graph)
  "prp-symp: ?p rdf:type owl:SymmetricProperty, ?x ?p ?y → ?y ?p ?x.

   Walk every owl:SymmetricProperty declaration; for each declared
   property P, walk every (x P y) triple and add (y P x). The
   substrate's idempotent semantics handle already-present reverse
   edges as no-ops, so the rule is stable under repeated passes.

   This rule retires the patterns.ttl convention of hand-mirroring
   :composesWith both directions. Declare :composesWith a
   owl:SymmetricProperty once; the inverse direction is derived."
  (let ((added 0))
    (dolist (sym-decl (collect-triples-matching
                       graph
                       :predicate +rdf-type+
                       :object +owl-symmetric-property+))
      (let ((p (triple-subject sym-decl)))
        (when (stringp p)
          (dolist (xpy (collect-triples-with-predicate graph p))
            (let ((x (triple-subject xpy))
                  (y (triple-object xpy)))
              ;; Only reverse if y is a resource (IRI or blank node).
              ;; Literal objects can't be subjects in RDF — silently
              ;; drop those reversal candidates.
              (when (and (or (stringp y) (blank-node-p y))
                         (rdfs-add-if-new graph y p x))
                (incf added)))))))
    added))

(defun apply-rule-prp-inv1 (graph)
  "prp-inv1: ?p1 owl:inverseOf ?p2, ?x ?p1 ?y → ?y ?p2 ?x.

   For each declared inverse pair (P1, P2), every (x P1 y) triple
   entails (y P2 x). The complementary direction is prp-inv2."
  (let ((added 0))
    (dolist (inv (collect-triples-with-predicate graph +owl-inverse-of+))
      (let ((p1 (triple-subject inv))
            (p2 (triple-object inv)))
        (when (and (stringp p1) (stringp p2))
          (dolist (xpy (collect-triples-with-predicate graph p1))
            (let ((x (triple-subject xpy))
                  (y (triple-object xpy)))
              (when (and (or (stringp y) (blank-node-p y))
                         (rdfs-add-if-new graph y p2 x))
                (incf added)))))))
    added))

(defun apply-rule-prp-inv2 (graph)
  "prp-inv2: ?p1 owl:inverseOf ?p2, ?x ?p2 ?y → ?y ?p1 ?x.

   Symmetric counterpart of prp-inv1: walks the P2-direction triples
   and derives the P1-direction. Without prp-inv2, the inverse-of
   declaration would be effectively one-way at saturation time."
  (let ((added 0))
    (dolist (inv (collect-triples-with-predicate graph +owl-inverse-of+))
      (let ((p1 (triple-subject inv))
            (p2 (triple-object inv)))
        (when (and (stringp p1) (stringp p2))
          (dolist (xpy (collect-triples-with-predicate graph p2))
            (let ((x (triple-subject xpy))
                  (y (triple-object xpy)))
              (when (and (or (stringp y) (blank-node-p y))
                         (rdfs-add-if-new graph y p1 x))
                (incf added)))))))
    added))

;;; ===================================================================
;;; Phase 2.2 rule implementations
;;; ===================================================================

(defun apply-rule-prp-eqp1 (graph)
  "prp-eqp1: ?p1 owl:equivalentProperty ?p2, ?x ?p1 ?y → ?x ?p2 ?y.

   For each declared equivalence pair (P1, P2), every (x P1 y) triple
   entails (x P2 y). The complementary direction is prp-eqp2. Together
   the pair makes equivalentProperty work like a stronger version of
   subPropertyOf — bi-directional, not just one-way."
  (let ((added 0))
    (dolist (eq (collect-triples-with-predicate graph +owl-equivalent-property+))
      (let ((p1 (triple-subject eq))
            (p2 (triple-object eq)))
        (when (and (stringp p1) (stringp p2))
          (dolist (xpy (collect-triples-with-predicate graph p1))
            (let ((x (triple-subject xpy))
                  (y (triple-object xpy)))
              (when (rdfs-add-if-new graph x p2 y)
                (incf added)))))))
    added))

(defun apply-rule-prp-eqp2 (graph)
  "prp-eqp2: ?p1 owl:equivalentProperty ?p2, ?x ?p2 ?y → ?x ?p1 ?y.

   Reverse direction of prp-eqp1. Both rules together make
   equivalentProperty a true equivalence relation at saturation time."
  (let ((added 0))
    (dolist (eq (collect-triples-with-predicate graph +owl-equivalent-property+))
      (let ((p1 (triple-subject eq))
            (p2 (triple-object eq)))
        (when (and (stringp p1) (stringp p2))
          (dolist (xpy (collect-triples-with-predicate graph p2))
            (let ((x (triple-subject xpy))
                  (y (triple-object xpy)))
              (when (rdfs-add-if-new graph x p1 y)
                (incf added)))))))
    added))

(defun apply-rule-cax-eqc1 (graph)
  "cax-eqc1: ?c1 owl:equivalentClass ?c2, ?x rdf:type ?c1 → ?x rdf:type ?c2.

   For each declared class-equivalence pair (C1, C2), every instance
   of C1 is also an instance of C2. The complementary direction is
   cax-eqc2. Together the pair makes equivalentClass bi-directional —
   stronger than subClassOf, which only goes one way.

   Either ?c1 or ?c2 may be a blank node — anonymous classes (e.g.
   owl:Restriction shapes from Phase 2.3) live as bnodes."
  (let ((added 0))
    (dolist (eq (collect-triples-with-predicate graph +owl-equivalent-class+))
      (let ((c1 (triple-subject eq))
            (c2 (triple-object eq)))
        (when (and (or (stringp c1) (blank-node-p c1))
                   (or (stringp c2) (blank-node-p c2)))
          (dolist (xc1 (collect-triples-matching graph
                                                 :predicate +rdf-type+
                                                 :object c1))
            (let ((x (triple-subject xc1)))
              (when (rdfs-add-if-new graph x +rdf-type+ c2)
                (incf added)))))))
    added))

(defun apply-rule-cax-eqc2 (graph)
  "cax-eqc2: ?c1 owl:equivalentClass ?c2, ?x rdf:type ?c2 → ?x rdf:type ?c1.

   Reverse direction of cax-eqc1. Both rules together make
   equivalentClass a true equivalence relation at saturation time.
   Same bnode-accepting guard as cax-eqc1."
  (let ((added 0))
    (dolist (eq (collect-triples-with-predicate graph +owl-equivalent-class+))
      (let ((c1 (triple-subject eq))
            (c2 (triple-object eq)))
        (when (and (or (stringp c1) (blank-node-p c1))
                   (or (stringp c2) (blank-node-p c2)))
          (dolist (xc2 (collect-triples-matching graph
                                                 :predicate +rdf-type+
                                                 :object c2))
            (let ((x (triple-subject xc2)))
              (when (rdfs-add-if-new graph x +rdf-type+ c1)
                (incf added)))))))
    added))

(defun apply-rule-prp-trp (graph)
  "prp-trp: ?p rdf:type owl:TransitiveProperty, ?x ?p ?y, ?y ?p ?z
                → ?x ?p ?z.

   For each declared owl:TransitiveProperty P, the saturator builds the
   transitive closure of P-edges. Naive O(n²) inner loop per pass —
   acceptable for the small-edges-per-property pattern (ontology
   sizes), would need indexing for million-edge graphs.

   Cost note: composition with prp-symp (e.g. if a property is both
   Symmetric AND Transitive) explodes nontrivially; the fixpoint loop
   converges but each pass may add many edges. The :composesWith
   property in patterns.ttl is intentionally NOT declared transitive —
   composition isn't a transitive relation semantically (LHR doesn't
   automatically compose with SMT just because both compose with BRC)."
  (let ((added 0))
    (dolist (trans-decl (collect-triples-matching
                         graph
                         :predicate +rdf-type+
                         :object +owl-transitive-property+))
      (let ((p (triple-subject trans-decl)))
        (when (stringp p)
          (let ((edges (collect-triples-with-predicate graph p)))
            (dolist (xpy edges)
              (let ((x (triple-subject xpy))
                    (y (triple-object xpy)))
                (when (or (stringp y) (blank-node-p y))
                  (dolist (ypz (collect-triples-matching graph
                                                         :subject y
                                                         :predicate p))
                    (let ((z (triple-object ypz)))
                      (when (and (or (stringp z) (blank-node-p z))
                                 (rdfs-add-if-new graph x p z))
                        (incf added)))))))))))
    added))

;;; ===================================================================
;;; Phase 2.3 rule implementations — owl:Restriction shapes
;;; ===================================================================
;;;
;;; Restrictions are typically anonymous classes (blank-node subjects)
;;; carrying two triples: (?r owl:onProperty ?p) plus one of the
;;; restriction-shape triples (someValuesFrom, hasValue, allValuesFrom).
;;; All five rules pivot the restriction's onProperty edge to find its
;;; ?p, then walk data triples mentioning ?p.
;;;
;;; The helper restriction-on-property below factors that pivot — given
;;; a restriction subject ?r, return the property IRI ?p (or NIL).

(defun restriction-on-property (graph restriction-subject)
  "Return the IRI value of (restriction-subject owl:onProperty _), or
   NIL if absent. Helper for Phase 2.3 rules — every restriction-shape
   pivots on this lookup."
  (let ((triples (collect-triples-matching graph
                                           :subject restriction-subject
                                           :predicate +owl-on-property+)))
    (when triples
      (let ((p (triple-object (first triples))))
        (when (stringp p) p)))))

(defun apply-rule-cls-svf1 (graph)
  "cls-svf1: (?r owl:someValuesFrom ?y), (?r owl:onProperty ?p),
             (?u ?p ?v), (?v rdf:type ?y) → (?u rdf:type ?r).

   For each someValuesFrom restriction ?r (with onProperty ?p, range
   ?y), find every (?u ?p ?v) where ?v is typed as ?y, and assert
   ?u is a member of ?r. This derives class-membership from property-
   value typing — the inverse of rdfs:domain reasoning.

   Special-cased: when ?y is owl:Thing, cls-svf2 (below) skips the
   ?v-type check entirely. Both rules run; the substrate's idempotent
   semantics absorb the overlap."
  (let ((added 0))
    (dolist (svf (collect-triples-with-predicate graph +owl-some-values-from+))
      (let ((r (triple-subject svf))
            (y (triple-object svf)))
        (when (and (or (stringp r) (blank-node-p r))
                   (or (stringp y) (blank-node-p y)))
          (let ((p (restriction-on-property graph r)))
            (when p
              (dolist (upv (collect-triples-with-predicate graph p))
                (let ((u (triple-subject upv))
                      (v (triple-object upv)))
                  (when (or (stringp v) (blank-node-p v))
                    (dolist (vty (collect-triples-matching
                                  graph
                                  :subject v
                                  :predicate +rdf-type+
                                  :object y))
                      (declare (ignore vty))
                      (when (rdfs-add-if-new graph u +rdf-type+ r)
                        (incf added)))))))))))
    added))

(defun apply-rule-cls-svf2 (graph)
  "cls-svf2: (?r owl:someValuesFrom owl:Thing), (?r owl:onProperty ?p),
             (?u ?p ?v) → (?u rdf:type ?r).

   Special case of cls-svf1 when the restriction's range is owl:Thing
   (the top class — vacuously satisfied by any value). Any onProperty-
   edge from ?u, regardless of value type, makes ?u a member of ?r."
  (let ((added 0))
    (dolist (svf (collect-triples-matching
                  graph
                  :predicate +owl-some-values-from+
                  :object +owl-thing+))
      (let ((r (triple-subject svf)))
        (when (or (stringp r) (blank-node-p r))
          (let ((p (restriction-on-property graph r)))
            (when p
              (dolist (upv (collect-triples-with-predicate graph p))
                (let ((u (triple-subject upv)))
                  (when (rdfs-add-if-new graph u +rdf-type+ r)
                    (incf added)))))))))
    added))

(defun apply-rule-cls-hv1 (graph)
  "cls-hv1: (?r owl:hasValue ?y), (?r owl:onProperty ?p),
            (?u ?p ?y) → (?u rdf:type ?r).

   hasValue is an *exact* value restriction: members of ?r are exactly
   those entities with onProperty value equal to ?y. The forward
   direction derives class-membership from the literal/IRI match."
  (let ((added 0))
    (dolist (hv (collect-triples-with-predicate graph +owl-has-value+))
      (let ((r (triple-subject hv))
            (y (triple-object hv)))
        (when (or (stringp r) (blank-node-p r))
          (let ((p (restriction-on-property graph r)))
            (when p
              (dolist (upy (collect-triples-matching
                            graph
                            :predicate p
                            :object y))
                (let ((u (triple-subject upy)))
                  (when (rdfs-add-if-new graph u +rdf-type+ r)
                    (incf added)))))))))
    added))

(defun apply-rule-cls-hv2 (graph)
  "cls-hv2: (?r owl:hasValue ?y), (?r owl:onProperty ?p),
            (?u rdf:type ?r) → (?u ?p ?y).

   Reverse direction of cls-hv1: hasValue is bi-directional, so
   membership in ?r entails having the value. The pair cls-hv1 +
   cls-hv2 makes hasValue a true equivalence (forward and reverse)."
  (let ((added 0))
    (dolist (hv (collect-triples-with-predicate graph +owl-has-value+))
      (let ((r (triple-subject hv))
            (y (triple-object hv)))
        (when (or (stringp r) (blank-node-p r))
          (let ((p (restriction-on-property graph r)))
            (when p
              (dolist (utr (collect-triples-matching
                            graph
                            :predicate +rdf-type+
                            :object r))
                (let ((u (triple-subject utr)))
                  (when (rdfs-add-if-new graph u p y)
                    (incf added)))))))))
    added))

(defun apply-rule-cls-avf (graph)
  "cls-avf: (?r owl:allValuesFrom ?y), (?r owl:onProperty ?p),
            (?u rdf:type ?r), (?u ?p ?v) → (?v rdf:type ?y).

   Universal restriction: if ?u is a member of ?r, then EVERY ?p-value
   ?u has must be of type ?y. This is a type-propagation rule — it
   carries class membership FROM the restriction-instance TO the
   property values. Dual to cls-svf1, which goes the other way."
  (let ((added 0))
    (dolist (avf (collect-triples-with-predicate graph +owl-all-values-from+))
      (let ((r (triple-subject avf))
            (y (triple-object avf)))
        (when (and (or (stringp r) (blank-node-p r))
                   (or (stringp y) (blank-node-p y)))
          (let ((p (restriction-on-property graph r)))
            (when p
              (dolist (utr (collect-triples-matching
                            graph
                            :predicate +rdf-type+
                            :object r))
                (let ((u (triple-subject utr)))
                  (dolist (upv (collect-triples-matching
                                graph
                                :subject u
                                :predicate p))
                    (let ((v (triple-object upv)))
                      (when (and (or (stringp v) (blank-node-p v))
                                 (rdfs-add-if-new graph v +rdf-type+ y))
                        (incf added)))))))))))
    added))

;;; ===================================================================
;;; Non-mutating closure — boundary helper for entailment-aware-dataset
;;; ===================================================================

(defun owl-rl-saturated-copy (graph &key (max-iterations nil))
  "Return a fresh graph containing GRAPH's triples plus the OWL 2 RL
   entailment closure (which subsumes RDFS). GRAPH is NOT mutated.

   Used by SPARQL entailment-aware BGP matching when
   *sparql-entailment-regime* is :owl-rl — the user's dataset stays
   unchanged; the matcher sees the closure.

   Pattern: 4th Strict-Mode-Toggle leaf helper. The boundary binding
   lives at the SPARQL query-eval entry point; this is what the leaf
   consults when the toggle reads :owl-rl."
  (let ((copy (make-graph)))
    (do-triples (tr graph)
      (graph-add-triple copy
                        (triple-subject tr)
                        (triple-predicate tr)
                        (triple-object tr)))
    (owl-rl-saturate copy :max-iterations max-iterations)))
