;;;; package.lisp — cl-xml-vocabularies/rdf.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this module is
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Phase 0 of the RDF stack: data model + N-Triples I/O. Sibling
;;;; to cl-xml-vocabularies/xquery in the orient-stage tooling layer,
;;;; but operating on the RDF data model rather than the XML tree
;;;; data model.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Data model (this phase)
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A TRIPLE has SUBJECT / PREDICATE / OBJECT.
;;;;   SUBJECT   — IRI string OR blank-node struct
;;;;   PREDICATE — IRI string only
;;;;   OBJECT    — IRI string OR blank-node struct OR literal struct
;;;;
;;;; An IRI is, for now, a CL string. (The typed-URI / `#U\"...\"` work
;;;; in design_typed_uris_and_atoms.md will eventually intern these
;;;; into a per-URI keyword-symbol package; that's a swap that doesn't
;;;; change the data model.)
;;;;
;;;; A BLANK-NODE is a struct with a string label. Two blank nodes
;;;; with the same label refer to the same node within the same graph;
;;;; across graphs labels are independent. We don't enforce uniqueness
;;;; on construction — callers may pass any label they want, and
;;;; auto-gensym-style labels are produced by NEW-BLANK-NODE.
;;;;
;;;; A LITERAL is a struct with:
;;;;   :LEXICAL-FORM — the surface string (kept verbatim for round-
;;;;                   trip fidelity)
;;;;   :DATATYPE     — IRI string (defaults to xs:string per RDF 1.1)
;;;;   :LANGUAGE     — language tag string, optional. Mutually
;;;;                   exclusive with non-default datatype:
;;;;                   per RDF 1.1, language-tagged literals have
;;;;                   datatype rdf:langString implicitly.
;;;;
;;;; A GRAPH is, for Phase 0, a CL list of triples. Phase 2 will add
;;;; an indexed triple store (SPO/POS/OSP indexes) but the public API
;;;; is graph-agnostic — callers see operations like ADD-TRIPLE,
;;;; TRIPLES, MATCH that work against either representation.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What's not in this phase
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; - Turtle parser / serializer (Phase 1)
;;;; - Indexed triple store (Phase 2)
;;;; - RDF/XML parser / serializer (Phase 3)
;;;; - RDFS inference (Phase 4)
;;;; - SPARQL (Phase 5+)
;;;;
;;;; Each subsequent phase layers on this Phase-0 data model without
;;;; needing to revise it — same incremental approach as the XQuery
;;;; arc.

(defpackage #:cl-xml-vocabularies/rdf
  (:nicknames #:rdf)
  (:use #:cl)
  ;; The navigator, for the RDF/XML reader. `NAV` rather than `DOM`
  ;; deliberately: DOM is one of the two two-faced nicknames in this
  ;; project (CL-XML-VOCABULARIES/DOM vs FXML.DOM), and src/xslt
  ;; already spells the navigator NAV for the same reason.
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export
   ;; ─── Standard IRI vocabulary ─────────────────────────────────
   #:+rdf-namespace+              ; "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
   #:+rdfs-namespace+             ; "http://www.w3.org/2000/01/rdf-schema#"
   #:+xsd-namespace+              ; "http://www.w3.org/2001/XMLSchema#"
   #:+rdf-type+                   ; rdf:type
   #:+rdf-langString+             ; rdf:langString
   ;; XSD datatype IRIs — full set of types referenced by the SPARQL
   ;; stack. Lifted from inline string-concatenation v0.11.1 cleanup.
   #:+xsd-string+
   #:+xsd-integer+
   #:+xsd-boolean+
   #:+xsd-decimal+ #:+xsd-double+ #:+xsd-float+
   #:+xsd-int+ #:+xsd-long+ #:+xsd-short+ #:+xsd-byte+
   #:+xsd-non-negative-integer+ #:+xsd-non-positive-integer+
   #:+xsd-positive-integer+ #:+xsd-negative-integer+
   #:+xsd-unsigned-int+ #:+xsd-unsigned-long+
   #:+xsd-unsigned-short+ #:+xsd-unsigned-byte+
   #:+xsd-date-time+ #:+xsd-date+ #:+xsd-time+
   #:+xsd-day-time-duration+ #:+xsd-year-month-duration+
   #:+xsd-duration+
   #:+xsd-any-uri+

   ;; ─── Triple ──────────────────────────────────────────────────
   #:triple
   #:make-triple
   #:triple-subject
   #:triple-predicate
   #:triple-object
   #:triple-p
   #:triple=
   #:term=

   ;; ─── Blank node ──────────────────────────────────────────────
   #:blank-node
   #:make-blank-node
   #:blank-node-label
   #:blank-node-p
   #:new-blank-node

   ;; ─── Literal ─────────────────────────────────────────────────
   #:literal
   #:make-literal
   #:literal-lexical-form
   #:literal-datatype
   #:literal-language
   #:literal-p
   #:literal=
   #:plain-literal
   #:typed-literal
   #:lang-literal
   ;; RDF 1.2 base direction (internal record of 2026-12-08)
   #:+rdf-dirLangString+
   #:literal-direction
   #:split-lang-dir
   #:check-literal-datatype
   #:same-lang-dir-p

   ;; ─── Dataset (RDF 1.1 §4) ────────────────────────────────────
   #:dataset
   #:dataset-p
   #:make-dataset
   #:dataset-default-graph
   #:dataset-named-graphs
   #:dataset-named-graph
   #:dataset-add-named-graph

   ;; ─── Graph (Phase 2: indexed triple store) ──────────────────
   #:graph
   #:graph-p
   #:make-graph
   #:graph-triples
   #:graph-add
   #:graph-add-triple
   #:graph-remove
   #:graph-size
   #:graph-empty-p
   #:graph-from-list
   #:do-triples
   ;; Pattern matching (Phase 2)
   #:graph-match
   #:graph-find
   #:graph-contains-p
   #:graph-subjects
   #:graph-predicates
   #:graph-objects
   ;; Term key (used by callers building their own indexes)
   #:term-key

   ;; ─── N-Triples I/O ───────────────────────────────────────────
   #:read-ntriples
   #:read-ntriples-from-string
   #:read-nquads                        ; internal record of 2026-12-08
   #:write-ntriples
   #:write-ntriples-to-string
   #:emit-triple
   #:parse-triple

   ;; ─── Turtle I/O ──────────────────────────────────────────────
   #:read-turtle
   #:read-turtle-from-string
   #:read-trig
   #:write-turtle
   #:write-turtle-to-string

   ;; ─── RDF/XML I/O (Phase 3) ───────────────────────────────────
   #:read-rdfxml
   #:read-rdfxml-from-string
   #:rdfxml-syntax-error

   ;; ─── Conditions ──────────────────────────────────────────────
   #:rdf-error
   #:ntriples-syntax-error
   #:turtle-syntax-error

   ;; ─── RDFS inference (Phase 4) ────────────────────────────────
   #:+rdfs-subclass-of+
   #:+rdfs-subproperty-of+
   #:+rdfs-domain+
   #:+rdfs-range+
   #:+rdfs-class+
   #:+rdfs-resource+
   #:+rdf-property+
   #:rdfs-saturate
   #:rdfs-saturated-copy
   #:rdfs-saturation-pass
   ;; RDF entailment, the :rdf regime's closure (internal record of 2026-12-08, decision of 2026-12-08)
   #:rdf-saturated-copy
   #:rdf-saturation-pass
   #:rdfs-error
   #:rdfs-saturation-bound-exceeded

   ;; ─── OWL 2 RL inference (Phase 2.1 + 2.2 + 2.3) ───────────────
   ;; spec:owl2-profiles#Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules “Reasoning in OWL 2 RL and RDF Graphs using Rules”
   ;; — rule-based entailment subset.
   ;; Phase 2.1: prp-symp, prp-inv1, prp-inv2.
   ;; Phase 2.2: prp-eqp1/2, cax-eqc1/2, prp-trp.
   ;; Phase 2.3: cls-svf1/2, cls-hv1/2, cls-avf (owl:Restriction shapes).
   #:+owl-namespace+
   #:+owl-symmetric-property+
   #:+owl-inverse-of+
   #:+owl-transitive-property+
   #:+owl-equivalent-property+
   #:+owl-equivalent-class+
   #:+owl-restriction+
   #:+owl-on-property+
   #:+owl-some-values-from+
   #:+owl-all-values-from+
   #:+owl-has-value+
   #:+owl-thing+
   #:+owl-same-as+
   #:owl-rl-saturate
   #:owl-rl-saturated-copy
   #:owl-rl-saturation-pass
   #:owl-rl-error
   #:owl-rl-saturation-bound-exceeded))
