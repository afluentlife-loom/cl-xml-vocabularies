;;;; package.lisp — cl-xml-vocabularies/graph
;;;;
;;;; A property-graph BASE model over the layered-datum substrate
;;;; (cl-xml-vocabularies/layered), with pluggable PROJECTIONS to
;;;; concrete graph representations. This is ADR-0001 realised: the
;;;; canonical fact model is a property graph (a node/edge is a base
;;;; identity + property *layers*), and RDF / LPG / Cypher are
;;;; projections computed over it — not the substrate.
;;;;
;;;; The structural claim the ADR turns on — "an LPG element is a
;;;; layered datum" — is made literal here: a node's properties ARE a
;;;; layered datum whose base value is the node id; an edge's are a
;;;; layered datum whose base is the (src type dst) relation. Property
;;;; access goes through the layered value protocol, so a graph property
;;;; and a units/provenance annotation layer are the same kind of thing.
;;;;
;;;; The projection protocol is one generic function, PROJECT, dispatching
;;;; on a projector object. Adding a backend = adding a method — the same
;;;; pluggable-backend shape as the navigator (cxml/stp/sxml) and the
;;;; regex engine (pcre2/ppcre/native). Three ship:
;;;;   lpg-projector    -> relational-LPG rows (the JSONB-column shape)
;;;;   cypher-projector -> openCypher CREATE statements
;;;;   rdf-projector    -> RDF triples; edges WITH properties must be
;;;;                       reified (RDF's lossy corner, made concrete).

(defpackage #:cl-xml-vocabularies/graph
  (:use #:cl)
  (:local-nicknames (#:l #:cl-xml-vocabularies/layered))
  (:export
   ;; Properties (annotation layers)
   #:property-layer
   ;; Elements
   #:node #:node-p #:node-id #:node-label #:node-props
   #:node-datum #:node-property
   #:edge #:edge-p #:edge-src #:edge-dst #:edge-type #:edge-props
   #:edge-datum #:edge-property
   ;; Graph
   #:pgraph #:pgraph-p #:make-pgraph #:pgraph-nodes #:pgraph-edges
   #:add-node #:add-edge #:get-node #:graph-nodes #:graph-edges
   ;; Projection protocol + projectors
   #:project
   #:lpg-projector #:make-lpg-projector
   #:cypher-projector #:make-cypher-projector
   #:rdf-projector #:make-rdf-projector
   #:html-projector #:make-html-projector #:save-graph-html
   ;; Query algebra (one representation, two interpreters)
   #:traversal #:make-traversal
   #:traversal-direction #:traversal-type #:traversal-start #:traversal-transitive
   #:callers #:callees #:reaches #:ancestors
   #:eval-native #:to-cypher
   ;; Aggregates (the algebra's second shape)
   #:in-degree-ranking #:roots
   ;; Fact log (log is truth; the graph is its fold — see facts.lisp)
   #:map-facts #:graph->facts #:facts->graph #:apply-fact
   #:write-facts #:save-pgraph #:load-pgraph
   #:pgraph-equivalent-p))
