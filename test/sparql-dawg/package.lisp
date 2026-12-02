;;;; package.lisp — DAWG conformance harness for cl-xml-vocabularies/sparql.
;;;;
;;;; Test corpus location: `test/rdf-tests/` inside the project
;;;; (gitignored — clone separately, same convention as qt3tests
;;;; and xslt30-test). To install:
;;;;
;;;;     cd cl-xml-vocabularies/test
;;;;     git clone --depth 1 https://github.com/w3c/rdf-tests.git
;;;;
;;;; The harness's *rdf-tests-root* defaults to that path. Rebind
;;;; before running if you have the corpus elsewhere.
;;;;
;;;; Originally curated-subset only (v0.1) — hand-translated .rq files
;;;; into s-sparql AST. v0.1 string-syntax parser unlocked the full
;;;; corpus via manifest.ttl reading; current versions run hundreds
;;;; of tests directly from the W3C corpus.

(defpackage #:cl-xml-vocabularies/sparql-dawg
  (:nicknames #:sparql-dawg)
  (:use #:cl)
  (:local-nicknames
   (#:rdf    #:cl-xml-vocabularies/rdf)
   (#:sparql #:cl-xml-vocabularies/sparql))
  (:export
   #:run-curated
   #:run-manifest
   #:run-manifest-ceilings
   #:*manifest-ceilings*
   #:read-manifest
   #:*rdf-tests-root*
   #:*curated-tests*
   #:test-result-pass-p
   ;; Exposed for cl-xml-vocabularies/rdf-suite. Future refactor:
   ;; relocate graphs-equal-p + helpers to src/rdf/graph-iso.lisp so
   ;; both consumers depend on RDF rather than this test package.
   #:graphs-equal-p))
