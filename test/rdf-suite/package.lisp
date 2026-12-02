;;;; package.lisp — RDF 1.1 test-suite conformance harness.
;;;;
;;;; Reads W3C rdf-tests manifests (Turtle, N-Triples, RDF/XML) using
;;;; our own Turtle parser as the manifest reader, dispatches each
;;;; test entry to the corresponding parser, and compares output to
;;;; expected graph via graph-isomorphism.
;;;;
;;;; Cleanroom contract:
;;;;   - Input: manifest path under *rdf-suite-root*.
;;;;   - Output: per-test status (:pass/:fail/:error) + per-suite totals.
;;;;   - Knows: manifest-graph traversal, rdftest test-type dispatch,
;;;;     bnode-isomorphic graph equality (delegated to sparql-dawg).
;;;;   - Doesn't know: SPARQL, evaluation, query semantics.

(defpackage #:cl-xml-vocabularies/rdf-suite
  (:use #:cl)
  (:local-nicknames
   (#:rdf  #:cl-xml-vocabularies/rdf)
   (#:dawg #:cl-xml-vocabularies/sparql-dawg))
  (:export
   #:*rdf-suite-root*
   #:run-turtle-suite
   #:run-ntriples-suite
   #:run-rdfxml-suite
   #:run-all-rdf-suites))
