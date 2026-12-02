;;;; curated.lisp — hand-translated subset of W3C DAWG tests.
;;;;
;;;; Each entry is a plist:
;;;;   :id       — directory/test-name (matches DAWG layout)
;;;;   :s-sparql — the s-sparql AST equivalent of the .rq query
;;;;   :data     — relative path to the .ttl input graph
;;;;   :expected — relative path to the expected results
;;;;   :note     — optional caveat (e.g. "FILTER value-coercion edge")
;;;;
;;;; Translation conventions:
;;;;   - PREFIX expansion done at translation time: every IRI is fully
;;;;     written. The original prefix(es) are kept in :note when
;;;;     non-obvious.
;;;;   - SPARQL numeric literals like `1` translate to
;;;;     (rdf:typed-literal "1" xsd:integer) — matches our v0.1 BGP
;;;;     equality (lexical+datatype identity).
;;;;   - SPARQL `true` → (rdf:typed-literal "true" xsd:boolean).
;;;;   - FILTER expressions are XPath strings for the v0.1 evaluator.
;;;;     SPARQL variables `?x` become XPath `$x`. SPARQL `bound(?x)` —
;;;;     v0.1 has no SPARQL-builtins layer; we use the equivalent
;;;;     XPath idiom `not(empty($x))` for `bound`, `empty($x)` for
;;;;     `!bound`.

(in-package #:cl-xml-vocabularies/sparql-dawg)

;;; ===================================================================
;;; Convenience constants for common namespaces
;;; ===================================================================

(defparameter *xsd* "http://www.w3.org/2001/XMLSchema#")

(defparameter *foaf* "http://xmlns.com/foaf/0.1/")

(defun xsd (local) (concatenate 'string *xsd* local))
(defun foaf (local) (concatenate 'string *foaf* local))

;;; Local helper: shorthand for typed-integer literals
(defun int-lit (n)
  (rdf:typed-literal (princ-to-string n) (xsd "integer")))

;;; ===================================================================
;;; Curated entries
;;; ===================================================================

(defparameter *curated-tests*
  (list

   ;; ────────────────────────────────────────────────────────────
   ;; basic/
   ;; ────────────────────────────────────────────────────────────

   ;; basic/bgp-no-match — empty result
   (list :id "basic/bgp-no-match"
         :s-sparql
         (sparql:select
          :variables (list (sparql:var "x"))
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         (sparql:var "x") (foaf "name")
                         (rdf:plain-literal "John Smith"))
                        (sparql:triple-pattern
                         (sparql:var "x") (rdf-iri "type")
                         (foaf "Womble")))))
         :data "sparql/sparql10/basic/data-7.ttl"
         :expected "sparql/sparql10/basic/bgp-no-match.srx")

   ;; basic/spoo-1 — `?s :p1 1, 2 .` two-triple BGP, intersect on ?s
   (list :id "basic/spoo-1"
         :s-sparql
         (sparql:select
          :variables (list (sparql:var "s"))
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         (sparql:var "s") "http://example.org/ns#p1"
                         (int-lit 1))
                        (sparql:triple-pattern
                         (sparql:var "s") "http://example.org/ns#p1"
                         (int-lit 2)))))
         :data "sparql/sparql10/basic/data-6.ttl"
         :expected "sparql/sparql10/basic/spoo-1.srx")

   ;; basic/term-7 — typed-decimal literal in object position
   (list :id "basic/term-7"
         :s-sparql
         (sparql:select
          :variables :all
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         "http://example.org/ns#x"
                         (sparql:var "p")
                         (rdf:typed-literal "456." (xsd "decimal"))))))
         :data "sparql/sparql10/basic/data-4.ttl"
         :expected "sparql/sparql10/basic/term-7.srx")

   ;; ────────────────────────────────────────────────────────────
   ;; triple-match/
   ;; ────────────────────────────────────────────────────────────

   ;; dawg-tp-01 — :x ?p ?q
   (list :id "triple-match/dawg-tp-01"
         :s-sparql
         (sparql:select
          :variables :all
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         "http://example.org/data/x"
                         (sparql:var "p")
                         (sparql:var "q")))))
         :data "sparql/sparql10/triple-match/data-01.ttl"
         :expected "sparql/sparql10/triple-match/result-tp-01.ttl")

   ;; dawg-tp-02 — ?x :p ?q
   (list :id "triple-match/dawg-tp-02"
         :s-sparql
         (sparql:select
          :variables :all
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         (sparql:var "x")
                         "http://example.org/data/p"
                         (sparql:var "q")))))
         :data "sparql/sparql10/triple-match/data-01.ttl"
         :expected "sparql/sparql10/triple-match/result-tp-02.ttl")

   ;; dawg-tp-03 — ?a ?a ?b — same variable in subject + predicate
   (list :id "triple-match/dawg-tp-03"
         :s-sparql
         (sparql:select
          :variables :all
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         (sparql:var "a")
                         (sparql:var "a")
                         (sparql:var "b")))))
         :data "sparql/sparql10/triple-match/data-02.ttl"
         :expected "sparql/sparql10/triple-match/result-tp-03.ttl")

   ;; ────────────────────────────────────────────────────────────
   ;; optional/ — basic OPTIONAL
   ;; ────────────────────────────────────────────────────────────

   ;; q-opt-1 — { ?x foaf:mbox ?mbox  OPTIONAL { ?x foaf:name ?name } }
   (list :id "optional/q-opt-1"
         :s-sparql
         (sparql:select
          :variables (list (sparql:var "mbox") (sparql:var "name"))
          :where (list
                  (sparql:bgp
                   (sparql:triple-pattern
                    (sparql:var "x") (foaf "mbox")
                    (sparql:var "mbox")))
                  (sparql:optional-clause
                   (list (sparql:bgp
                          (sparql:triple-pattern
                           (sparql:var "x") (foaf "name")
                           (sparql:var "name")))))))
         :data "sparql/sparql10/optional/data.ttl"
         :expected "sparql/sparql10/optional/result-opt-1.ttl")

   ;; ────────────────────────────────────────────────────────────
   ;; optional-filter/
   ;; ────────────────────────────────────────────────────────────

   ;; expr-1 — books OPTIONAL { price . FILTER (?price < 15) }
   (list :id "optional-filter/expr-1"
         :s-sparql
         (sparql:select
          :variables (list (sparql:var "title") (sparql:var "price"))
          :where (list
                  (sparql:bgp
                   (sparql:triple-pattern
                    (sparql:var "book") "http://purl.org/dc/elements/1.1/title"
                    (sparql:var "title")))
                  (sparql:optional-clause
                   (list
                    (sparql:bgp
                     (sparql:triple-pattern
                      (sparql:var "book") "http://example.org/ns#price"
                      (sparql:var "price")))
                    (sparql:filter-clause
                     (cl-xml-vocabularies/parser:parse-xpath
                      "$price < 15"))))))
         :data "sparql/sparql10/optional-filter/data-1.ttl"
         :expected "sparql/sparql10/optional-filter/expr-1-result.ttl"
         :note "FILTER inside OPTIONAL")

   ;; ────────────────────────────────────────────────────────────
   ;; distinct/
   ;; ────────────────────────────────────────────────────────────

   ;; distinct-1 against data-num
   (list :id "distinct/distinct-1-num"
         :s-sparql
         (sparql:select
          :distinct t
          :variables (list (sparql:var "v"))
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         (sparql:var "x") (sparql:var "p")
                         (sparql:var "v")))))
         :data "sparql/sparql10/distinct/data-num.ttl"
         :expected "sparql/sparql10/distinct/distinct-num.srx")

   ;; no-distinct-1 against data-num — same query, no DISTINCT
   (list :id "distinct/no-distinct-1-num"
         :s-sparql
         (sparql:select
          :variables (list (sparql:var "v"))
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         (sparql:var "x") (sparql:var "p")
                         (sparql:var "v")))))
         :data "sparql/sparql10/distinct/data-num.ttl"
         :expected "sparql/sparql10/distinct/no-distinct-num.srx")

   ;; ────────────────────────────────────────────────────────────
   ;; algebra/
   ;; ────────────────────────────────────────────────────────────

   ;; filter-nested-1 — { :x :p ?v . FILTER(?v = 1) } against data
   ;; that includes :x :p 1, 2 — only ?v=1 should pass.
   (list :id "algebra/filter-nested-1"
         :s-sparql
         (sparql:select
          :variables (list (sparql:var "v"))
          :where (list (sparql:bgp
                        (sparql:triple-pattern
                         "http://example/x" "http://example/p"
                         (sparql:var "v")))
                       (sparql:filter-clause
                        (cl-xml-vocabularies/parser:parse-xpath
                         "$v = 1"))))
         :data "sparql/sparql10/algebra/data-1.ttl"
         :expected "sparql/sparql10/algebra/filter-nested-1.srx")
   ))
