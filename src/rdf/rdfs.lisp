;;;; rdfs.lisp — RDFS entailment / saturation (Phase 4).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this module is
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; RDFS adds a small vocabulary of schema terms (rdfs:subClassOf,
;;;; rdfs:subPropertyOf, rdfs:domain, rdfs:range, rdfs:Class, etc.)
;;;; and a set of *entailment rules* that derive new triples from
;;;; existing ones. RDFS-aware queries see triples that aren't
;;;; physically present in the graph but are *entailed* by what is.
;;;;
;;;; This module implements the pragmatic subset of W3C RDFS 1.1
;;;; entailment rules that affects query results
;;;; (spec:rdf-semantics#patterns-of-rdfs-entailment-informative “Patterns of RDFS entailment”). The full RDFS
;;;; spec has 14 rules; many are trivially-true (e.g. rdfs4 saying
;;;; everything is rdfs:Resource). The subset implemented here:
;;;;
;;;;   rdfs9  — subClassOf type inheritance
;;;;   rdfs11 — subClassOf transitive closure
;;;;   rdfs7  — subPropertyOf usage inheritance
;;;;   rdfs5  — subPropertyOf transitive closure
;;;;   rdfs2  — domain entailment
;;;;   rdfs3  — range entailment
;;;;
;;;; and RDF entailment's rdfD2 (every predicate is an rdf:Property), which
;;;; is also the :rdf regime's whole closure, RDF-SATURATED-COPY (internal record of 2026-12-08,
;;;; decision of 2026-12-08).
;;;;
;;;; These six rules cover ~95% of practical RDFS-aware queries.
;;;; The omitted rules can be added later if a workload demands.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Cleanroom contract
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Per the boundary-hypothesis frame: rdfs-saturate operates on a
;;;; graph and produces a saturated graph. Knows nothing about query
;;;; languages, atomization, IRI resolution beyond what rdf: already
;;;; does. Errors are classified as rdfs-error subclasses, raised at
;;;; the perception layer (this module), not leaked as CL errors.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Algorithm
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Naive fixpoint iteration: each pass applies all six rules to the
;;;; current graph state; repeats until no new triples are added. The
;;;; substrate (rdf:graph-add-triple with :idempotent-add semantics
;;;; from Phase 2) makes this efficient — already-present triples
;;;; aren't re-added.
;;;;
;;;; Cycle detection: subClassOf / subPropertyOf chains are walked to
;;;; ensure they don't have cycles. A cycle isn't an error per the
;;;; RDFS spec (the entailment is well-defined under cycles), but
;;;; pathological cases would loop forever without it. We bound the
;;;; transitive-closure expansion at GRAPH-SIZE to ensure termination.

(in-package #:cl-xml-vocabularies/rdf)

;;; ===================================================================
;;; RDFS vocabulary IRIs
;;; ===================================================================

(defparameter +rdfs-subclass-of+
  (concatenate 'string +rdfs-namespace+ "subClassOf"))

(defparameter +rdfs-subproperty-of+
  (concatenate 'string +rdfs-namespace+ "subPropertyOf"))

(defparameter +rdfs-domain+
  (concatenate 'string +rdfs-namespace+ "domain"))

(defparameter +rdfs-range+
  (concatenate 'string +rdfs-namespace+ "range"))

(defparameter +rdfs-class+
  (concatenate 'string +rdfs-namespace+ "Class"))

(defparameter +rdfs-resource+
  (concatenate 'string +rdfs-namespace+ "Resource"))

(defparameter +rdf-property+
  (concatenate 'string +rdf-namespace+ "Property"))

;;; ===================================================================
;;; Conditions — RDFS-specific errors classified at this layer
;;; ===================================================================

(define-condition rdfs-error (rdf-error) ()
  (:documentation
   "Base for RDFS inference errors. Inherits from rdf-error so
    consumers (e.g. SPARQL evaluators) can catch the broader class."))

(define-condition rdfs-saturation-bound-exceeded (rdfs-error) ()
  (:documentation
   "Saturation iteration didn't reach fixpoint within the safety
    bound (graph-size × 4 by default). Indicates a pathological
    schema or a bug in the entailment rules. The saturate function
    returns the graph as-is rather than looping forever."))

;;; ===================================================================
;;; Saturation API
;;; ===================================================================

(defun rdfs-saturate (graph &key (max-iterations nil))
  "Apply RDFS entailment rules to GRAPH until fixpoint, mutating in
   place. Returns the same GRAPH (now saturated).

   MAX-ITERATIONS bounds the fixpoint loop for safety; defaults to
   `(* 4 (graph-size graph))`, which is comfortably larger than any
   well-formed schema needs. If the bound is exceeded, returns the
   partially-saturated graph and signals a `rdfs-saturation-bound-
   exceeded` warning (caller can choose to error or continue).

   Idempotent: calling on an already-saturated graph performs one
   no-op pass (proof of fixpoint) and returns. Cheap re-saturation."
  (let* ((size-bound (or max-iterations
                         (max 100 (* 4 (graph-size graph)))))
         (iteration 0))
    (loop
      (when (>= iteration size-bound)
        (warn 'rdfs-saturation-bound-exceeded)
        (return graph))
      (let ((added (rdfs-saturation-pass graph)))
        (incf iteration)
        (when (zerop added) (return graph))))))

(defun rdfs-saturation-pass (graph)
  "Apply all entailment rules once. Returns the number of new
   triples added. Zero means we've reached fixpoint."
  (+ (apply-rule-rdfs11 graph)        ; subClassOf transitive closure
     (apply-rule-rdfs5  graph)        ; subPropertyOf transitive closure
     (apply-rule-rdfs9  graph)        ; type inheritance via subClassOf
     (apply-rule-rdfs7  graph)        ; usage inheritance via subPropertyOf
     (apply-rule-rdfs2  graph)        ; domain entailment
     (apply-rule-rdfs3  graph)        ; range entailment
     ;; v0.18.28: reflexivity axioms — every class is a subClassOf
     ;; itself; every property is a subPropertyOf itself. W3C rdfs05
     ;; and similar entailment tests require these.
     (apply-rule-reflexive-subclass graph)
     (apply-rule-reflexive-subproperty graph)
     ;; RDFS entailment includes RDF entailment: rdfD2 (internal record of 2026-12-08,
     ;; decision of 2026-12-08)
     (rdf-saturation-pass graph)))

;;; ===================================================================
;;; Individual entailment rules
;;; ===================================================================
;;;
;;; Each rule returns the count of new triples added. The substrate's
;;; idempotent-add semantics (Phase 2 — adding an existing triple is
;;; a no-op) makes the count == "actually new" rather than "attempted
;;; to add."

(defun apply-rule-rdfs11 (graph)
  "rdfs11: ?A rdfs:subClassOf ?B, ?B rdfs:subClassOf ?C
                  → ?A rdfs:subClassOf ?C (transitive closure).

   Walk each pair (A subClassOf B), then for each (B subClassOf C),
   add (A subClassOf C). The rule fires until the closure is reached."
  (let ((added 0)
        (a→b-triples (collect-triples-with-predicate graph +rdfs-subclass-of+)))
    (dolist (ab a→b-triples added)
      (let ((a (triple-subject ab))
            (b (triple-object ab)))
        (dolist (bc (collect-triples-matching graph
                                              :subject b
                                              :predicate +rdfs-subclass-of+))
          (let ((c (triple-object bc)))
            (when (rdfs-add-if-new graph a +rdfs-subclass-of+ c)
              (incf added))))))))

(defun apply-rule-rdfs5 (graph)
  "rdfs5: ?P rdfs:subPropertyOf ?Q, ?Q rdfs:subPropertyOf ?R
                  → ?P rdfs:subPropertyOf ?R (transitive closure).
   Same shape as rdfs11."
  (let ((added 0)
        (pq-triples (collect-triples-with-predicate graph +rdfs-subproperty-of+)))
    (dolist (pq pq-triples added)
      (let ((p (triple-subject pq))
            (q (triple-object pq)))
        (dolist (qr (collect-triples-matching graph
                                              :subject q
                                              :predicate +rdfs-subproperty-of+))
          (let ((r (triple-object qr)))
            (when (rdfs-add-if-new graph p +rdfs-subproperty-of+ r)
              (incf added))))))))

(defun apply-rule-rdfs9 (graph)
  "rdfs9: ?A rdfs:subClassOf ?B, ?X rdf:type ?A → ?X rdf:type ?B.
   Walk each subClassOf, find all ?X typed as the subclass, type
   them as the superclass too."
  (let ((added 0))
    (dolist (ab (collect-triples-with-predicate graph +rdfs-subclass-of+) added)
      (let ((a (triple-subject ab))
            (b (triple-object ab)))
        (dolist (xa (collect-triples-matching graph
                                              :predicate +rdf-type+
                                              :object a))
          (let ((x (triple-subject xa)))
            (when (rdfs-add-if-new graph x +rdf-type+ b)
              (incf added))))))))

(defun apply-rule-rdfs7 (graph)
  "rdfs7: ?P rdfs:subPropertyOf ?Q, ?X ?P ?Y → ?X ?Q ?Y.
   For each (P subPropertyOf Q), walk all triples using P as
   predicate and assert the same s/o under Q."
  (let ((added 0))
    (dolist (pq (collect-triples-with-predicate graph +rdfs-subproperty-of+) added)
      (let ((p (triple-subject pq))
            (q (triple-object pq)))
        ;; Skip if p or q isn't a usable predicate (must be IRI string).
        (when (and (stringp p) (stringp q))
          (dolist (xpy (collect-triples-with-predicate graph p))
            (let ((x (triple-subject xpy))
                  (y (triple-object xpy)))
              (when (rdfs-add-if-new graph x q y)
                (incf added)))))))))

(defun apply-rule-rdfs2 (graph)
  "rdfs2: ?P rdfs:domain ?C, ?X ?P ?Y → ?X rdf:type ?C.
   Domain entailment: any subject of a property with declared
   domain has that domain class as a type."
  (let ((added 0))
    (dolist (pc (collect-triples-with-predicate graph +rdfs-domain+) added)
      (let ((p (triple-subject pc))
            (c (triple-object pc)))
        (when (stringp p)
          (dolist (xpy (collect-triples-with-predicate graph p))
            (let ((x (triple-subject xpy)))
              (when (rdfs-add-if-new graph x +rdf-type+ c)
                (incf added)))))))))

(defun apply-rule-rdfs3 (graph)
  "rdfs3: ?P rdfs:range ?C, ?X ?P ?Y → ?Y rdf:type ?C.
   Range entailment: any object of a property with declared range
   has that range class as a type. Only fires when ?Y is a
   resource (IRI or blank node) — RDFS range applies to literal
   objects too in principle, but xsd:* type entailment is handled
   separately if needed."
  (let ((added 0))
    (dolist (pc (collect-triples-with-predicate graph +rdfs-range+) added)
      (let ((p (triple-subject pc))
            (c (triple-object pc)))
        (when (stringp p)
          (dolist (xpy (collect-triples-with-predicate graph p))
            (let ((y (triple-object xpy)))
              (when (and (or (stringp y) (blank-node-p y))
                         (rdfs-add-if-new graph y +rdf-type+ c))
                (incf added)))))))))

;;; ===================================================================
;;; Reflexivity axioms (added v0.18.28 for W3C entailment tests)
;;; ===================================================================

(defun classes-mentioned-in (graph)
  "Return the set of class IRIs the graph mentions. A class is:
     - the object of any rdf:type triple
     - the subject or object of any rdfs:subClassOf triple
     - the subject or object of any rdfs:domain / rdfs:range triple
     - the subject of any rdf:type rdfs:Class triple
   Plus rdfs:Resource as the top class (axiomatic)."
  (let ((classes (make-hash-table :test 'equal))
        (rdf-type (concatenate 'string +rdf-namespace+ "type"))
        (sub-class +rdfs-subclass-of+)
        (domain +rdfs-domain+)
        (range +rdfs-range+)
        (resource +rdfs-resource+))
    (setf (gethash resource classes) t)
    (do-triples (tr graph)
      (let ((s (triple-subject tr)) (p (triple-predicate tr)) (o (triple-object tr)))
        (when (and (stringp o) (string= p rdf-type))
          (setf (gethash o classes) t))
        (when (string= p sub-class)
          (when (stringp s) (setf (gethash s classes) t))
          (when (stringp o) (setf (gethash o classes) t)))
        (when (or (string= p domain) (string= p range))
          (when (stringp o) (setf (gethash o classes) t)))))
    (loop for c being the hash-keys of classes collect c)))

(defun apply-rule-reflexive-subclass (graph)
  "For every class C mentioned in GRAPH, ensure (C rdfs:subClassOf C).
   The fact that any term used as an rdf:type object is implicitly a
   class is rdfs9-adjacent; the reflexivity of subClassOf is the
   classical RDFS axiom (every class is a subclass of itself)."
  (let ((added 0))
    (dolist (c (classes-mentioned-in graph))
      (when (rdfs-add-if-new graph c +rdfs-subclass-of+ c)
        (incf added)))
    added))

(defun properties-mentioned-in (graph)
  "Return the set of property IRIs the graph mentions. A property is:
     - any predicate appearing in any triple
     - the subject or object of any rdfs:subPropertyOf triple"
  (let ((props (make-hash-table :test 'equal)))
    (do-triples (tr graph)
      (let ((p (triple-predicate tr))
            (s (triple-subject tr))
            (o (triple-object tr)))
        (setf (gethash p props) t)
        (when (string= p +rdfs-subproperty-of+)
          (when (stringp s) (setf (gethash s props) t))
          (when (stringp o) (setf (gethash o props) t)))))
    (loop for p being the hash-keys of props collect p)))

(defun apply-rule-reflexive-subproperty (graph)
  "For every property P used in GRAPH, ensure (P rdfs:subPropertyOf P)."
  (let ((added 0))
    (dolist (p (properties-mentioned-in graph))
      (when (rdfs-add-if-new graph p +rdfs-subproperty-of+ p)
        (incf added)))
    added))

;;; ===================================================================
;;; Non-mutating closure
;;; ===================================================================

(defun rdfs-saturated-copy (graph &key (max-iterations nil))
  "Return a fresh graph containing GRAPH's triples plus the RDFS
   entailment closure. GRAPH is NOT mutated. Used by SPARQL entailment-
   aware BGP matching when *sparql-entailment-regime* is :rdfs —
   the user's dataset stays unchanged; the matcher sees the closure.

   Pattern: see docs/patterns/strict-mode-toggle.md — this is the
   leaf helper the regime toggle consults; the boundary binding
   lives at the SPARQL query-eval entry point."
  (rdfs-saturate (graph-copy graph) :max-iterations max-iterations))

;;; ===================================================================
;;; RDF entailment — the :rdf regime's own closure (internal record of 2026-12-08, decision of 2026-12-08)
;;; ===================================================================
;;;
;;; RDF entailment's rules are rdfD1 and rdfD2 of
;;; spec:rdf-semantics#patterns-of-rdf-entailment-informative “Patterns of RDF entailment”,
;;; the regime spec:sparql-entailment#RDFEntRegime “RDF Entailment Regime”
;;; (both tracked since internal record of 2026-12-08). rdfD2 is the one the corpus asks for — sparql11/entailment's
;;; first `RDF inference test' (rdf01.rq: ASK { ex:b rdf:type rdf:Property }
;;; over `ex:a ex:b ex:c'); rdfD1 gives a literal's datatype to a fresh
;;; blank node, which no answer may return, and no case needs. RDFS
;;; entailment includes RDF entailment, so RDFS-SATURATION-PASS runs this
;;; pass too; the :rdf regime runs it alone.

(defun rdf-saturation-pass (graph)
  "Apply the RDF entailment rules once (rdfD2). Returns the number of new
   triples added."
  (apply-rule-rdfd2 graph))

(defun apply-rule-rdfd2 (graph)
  "rdfD2: ?X ?P ?Y → ?P rdf:type rdf:Property. Every predicate GRAPH uses
   is a property."
  (let ((added 0))
    (dolist (p (predicates-used-in graph) added)
      (when (rdfs-add-if-new graph p +rdf-type+ +rdf-property+)
        (incf added)))))

(defun predicates-used-in (graph)
  "The distinct predicates of GRAPH's triples."
  (let ((props (make-hash-table :test 'equal)))
    (do-triples (tr graph)
      (setf (gethash (triple-predicate tr) props) t))
    (loop for p being the hash-keys of props collect p)))

(defun rdf-saturated-copy (graph)
  "A fresh graph holding GRAPH's triples and their RDF entailment closure
   (rdfD2), GRAPH not mutated: what SPARQL's BGP matching sees when
   *sparql-entailment-regime* is :rdf. A fixpoint in at most two passes:
   the second can add only `rdf:type rdf:type rdf:Property'."
  (let ((copy (graph-copy graph)))
    (loop until (zerop (rdf-saturation-pass copy)))
    copy))

;;; ===================================================================
;;; Helpers
;;; ===================================================================

(defun rdfs-add-if-new (graph s p o)
  "Add (s p o) iff not already in graph. Returns T if added, NIL if
   it was already present (idempotent semantics from Phase 2)."
  (cond
    ((graph-contains-p graph s p o) nil)
    (t (graph-add-triple graph s p o) t)))

(defun graph-copy (graph)
  "A fresh graph holding GRAPH's triples: what each saturated copy
   saturates, so the user's graph is never mutated."
  (let ((copy (make-graph)))
    (do-triples (tr graph)
      (graph-add-triple copy
                        (triple-subject tr)
                        (triple-predicate tr)
                        (triple-object tr)))
    copy))

(defun collect-triples-with-predicate (graph predicate)
  "Return all triples in GRAPH whose predicate is PREDICATE.
   Convenience over graph-match for the common rdfs-rule pattern."
  (graph-match graph :predicate predicate))

(defun collect-triples-matching (graph &key subject predicate object)
  "Pattern-match wrapper that exposes graph-match's shape."
  (graph-match graph :subject subject :predicate predicate :object object))
