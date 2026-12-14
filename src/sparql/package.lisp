;;;; package.lisp — cl-xml-vocabularies/sparql: SPARQL 1.1 §19 and §18, parsed and
;;;; evaluated (an undeclared § or @grammar/ anchor here is SPARQL 1.1's).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this module is
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; SPARQL 1.1 query evaluator over the RDF data model + indexed
;;;; triple store from cl-xml-vocabularies/rdf. Sibling to
;;;; cl-xml-vocabularies/xquery in the orient-stage tooling layer:
;;;; XQuery composes XML trees, SPARQL composes RDF graphs.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Scope this version (v0.1)
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; - SELECT queries with variable projection (or SELECT *)
;;;; - DISTINCT modifier
;;;; - Basic Graph Patterns (BGPs) — conjunctive triple-pattern joins
;;;;   over the indexed store
;;;; - FILTER expressions (boolean predicates over solution bindings)
;;;; - OPTIONAL clauses (left-outer-join semantics)
;;;; - LIMIT / OFFSET solution modifiers
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What's not in v0.1 (deferred)
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; - CONSTRUCT, ASK, DESCRIBE query forms (v0.2)
;;;; - ORDER BY, GROUP BY, HAVING (v0.2)
;;;; - Property paths (v0.3)
;;;; - UNION (v0.2), MINUS, EXISTS / NOT EXISTS (v0.3)
;;;; - Named-graph datasets via FROM / FROM NAMED (v0.3)
;;;; - SERVICE federation (v0.4)
;;;; - SPARQL Update Facility (separate W3C spec; mutation)
;;;; - String-syntax SPARQL parser — s-sparql is the canonical AST
;;;;   for v0.1; parser comes when first authoring need surfaces
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; s-sparql — the canonical AST shape
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; SELECT query:
;;;;
;;;;   (:select
;;;;     :distinct t-or-nil           ; optional, default nil
;;;;     :variables (var var ...)     ; or :all for SELECT *
;;;;     :where (group-pattern)
;;;;     :limit N                     ; optional
;;;;     :offset N)                   ; optional
;;;;
;;;; Group pattern = list of clauses, each one of:
;;;;
;;;;   (:bgp triple-pattern triple-pattern ...)
;;;;       basic graph pattern; conjunctive join over the patterns
;;;;
;;;;   (:filter expr)
;;;;       restrict solutions; expr is an XPath-evaluable predicate
;;;;       with $var-references for SPARQL variables
;;;;
;;;;   (:optional group-pattern)
;;;;       left-outer-join with the inner pattern's solutions
;;;;
;;;; Triple pattern = (subject predicate object) where each slot is:
;;;;
;;;;   - String — IRI (e.g. "http://example.com/Person")
;;;;   - Variable — (:var "name") matches any term, binds if unbound
;;;;   - Literal — rdf:literal struct (typed / lang-tagged / plain)
;;;;   - Blank node — rdf:blank-node struct (rare in queries; mostly
;;;;                  matches as anonymous subject)
;;;;
;;;; Variables = list of (:var "name") forms or :all for SELECT *.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Solution-mapping model
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A SPARQL query result is a SEQUENCE of solution-mappings. Each
;;;; solution-mapping is an alist of (VAR-NAME . TERM) for every
;;;; variable bound in that solution. OPTIONAL clauses can produce
;;;; solutions where some variables are unbound (no entry in the
;;;; alist).
;;;;
;;;; BGP evaluation: for each triple pattern in the BGP, substitute
;;;; already-bound variables, route through graph-match (Phase 2
;;;; index lookup), extend the running solution with new bindings
;;;; from each match. Join is conjunctive — solution from pattern
;;;; N+1 must be consistent with solution from pattern N.
;;;;
;;;; FILTER evaluation: each candidate solution is run through the
;;;; predicate; only those returning true survive. Predicates use
;;;; XPath-shape syntax: $x = $y, contains($x, "foo"), etc. The
;;;; XPath evaluator is the substrate (per the substrate-leverage
;;;; pattern observed across XQuery + RDF builds).
;;;;
;;;; OPTIONAL evaluation: evaluate the inner pattern starting from
;;;; each existing solution; if matches found, extend; if no
;;;; matches, keep the existing solution unchanged (left-outer-join).

(defpackage #:cl-xml-vocabularies/sparql
  (:nicknames #:sparql)
  (:use #:cl)
  (:local-nicknames
   (#:xm   #:cl-xml-vocabularies/xdm-map)
   (#:rdf  #:cl-xml-vocabularies/rdf)
   (#:eval #:cl-xml-vocabularies/eval)
   (#:fn   #:|com.afluentlife.fn|)
   (#:tm   #:cl-xml-vocabularies/typed-math)
   (#:xt   #:cl-xml-vocabularies/types)
   ;; xpath-decimal-p / xpath-decimal-value — equality.lisp's numeric
   ;; pre-coercion needs to unwrap the atomized-decimal struct
   ;; directly (declared-domain-tables item 1, 2026-08-24).
   (#:xnum #:cl-xml-vocabularies/xnum)
   ;; name-symbol — the term-shadow rewrite (@grammar/SPARQL-term-
   ;; shadow) needs to mint the `x!term` shadow variable the same way
   ;; the XPath lexer mints every other (:variable …) IR node, so the
   ;; binding and lookup sides intern to the identical EQ symbol
   ;; (2026-08-24, fixing the rewrite's stringp-only guard).
   (#:eqname #:cl-xml-vocabularies/eqname)
   ;; The navigator, for the SPARQL Results XML reader. NAV rather
   ;; than DOM for the reason src/xslt and src/rdf both use NAV: DOM
   ;; is two-faced in this project (CL-XML-VOCABULARIES/DOM vs
   ;; FXML.DOM), so the unambiguous spelling is the one to reach for.
   (#:nav  #:cl-xml-vocabularies/dom)
   ;; the implementation layer (decision of 2026-12-09): host:make-hash-table* (internal record of 2026-12-10)
   (#:host #:cl-xml-vocabularies/host))
  ;; NOTE: shadowing-import-from typed-math was attempted but reverted
  ;; because the SPARQL aggregate-pipeline has substantial CL idiom
  ;; dependencies (mod/floor/divide-as-integer in aggregate
  ;; computation paths) that would all need explicit `cl:` prefixes.
  ;; Future migration could shadow incrementally; for now SPARQL
  ;; uses `tm:` prefix where typed semantics are wanted.
  (:export
   ;; Public entry points
   #:eval-s-sparql               ; evaluate a query, return solutions
   #:evaluate-sparql             ; convenience: parse SPARQL text, then evaluate it

   ;; AST construction helpers
   #:select
   #:var                          ; renamed from VARIABLE — that name is
                                  ; a CL standard documentation type and
                                  ; is package-locked in SBCL.
   #:bgp
   #:triple-pattern
   #:filter-clause
   #:optional-clause

   ;; Predicates
   #:select-form-p
   #:variable-form-p
   #:bgp-form-p
   #:filter-form-p
   #:optional-form-p

   ;; Solution mapping accessors
   #:solution-bind
   #:solution-lookup
   #:solution-bound-p
   #:solutions-distinct

   ;; Results readers (SPARQL Results XML / JSON / Turtle result-set)
   #:read-sparql-results
   #:read-srx
   #:read-srx-from-string
   #:read-sparql-results-json
   #:read-sparql-results-json-from-string
   #:read-result-set-ttl

   ;; Solution-set equality (multiset, with bnode bijection; in order
   ;; where the expected result's order is relevant, internal record of 2026-11-28)
   #:solutions=
   #:solutions-in-order=
   #:solution=

   ;; String-syntax SPARQL parser (v0.1 subset)
   #:parse-sparql
   #:parse-sparql-from-stream
   #:parse-sparql-from-file

   ;; Conditions — root + layered hierarchy (v0.12)
   #:sparql-error
   #:sparql-error-message
   #:sparql-syntax-error
   ;; Layer 3: resolution
   #:sparql-resolution-error
   #:sparql-resolution-error-name
   #:sparql-unknown-function-error
   #:sparql-undeclared-prefix-error
   ;; Equality dispatch (src/sparql/dispatch/equality.lisp +
   ;; rdf-compare-table.lisp) — the four real entry points plus the
   ;; declared-domain-tables item 1 audit surface (2026-08-24),
   ;; exported rather than reached via `sparql::` per the review
   ;; lesson of items 2 and 4: a matrix/guard file is a real consumer.
   #:rdfterm-equal-p
   #:sparql-value-equal
   #:sparql-value-not-equal
   #:sparql-order-compare
   #:atomize-for-xpath
   #:rdf-declared-verdict
   #:rdf-requisite-variety
   #:rdf-term-shape
   #:+rdf-compare-rows+
   #:+rdf-compare-shapes+
   ;; Layer 5: runtime
   #:sparql-runtime-error
   #:sparql-type-error
   #:sparql-type-error-argument
   #:sparql-type-error-expected-type
   #:sparql-arity-error
   #:sparql-arity-error-function-name
   #:sparql-arity-error-expected-arity
   #:sparql-arity-error-actual-arity
   #:sparql-domain-error
   #:sparql-domain-error-argument
   #:sparql-cast-error
   #:sparql-cast-error-source-value
   #:sparql-cast-error-target-type
   ;; Layer 6: internal
   #:sparql-internal-error
   ;; Deprecated (kept for back-compat)
   #:sparql-bgp-error
   #:sparql-filter-error))
