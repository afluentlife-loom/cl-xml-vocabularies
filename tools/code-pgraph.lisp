;;;; code-pgraph.lisp — DIFFERENTIAL-TEST the permanent pgraph re-base.
;;;;
;;;; Since the re-base (tools/code-graph.lisp), cg:build populates BOTH
;;;; the RDF *graph* and the canonical property *pgraph*, and cg's query
;;;; functions dispatch on cg:*query-backend* (:pgraph default, :rdf
;;;; witness). This file proves the two backends — and an external
;;;; conforming Cypher engine — all agree on the codebase's own call
;;;; graph. Three genuinely independent implementations:
;;;;
;;;;   native  : eval-native over cg:*pgraph*        (production path)
;;;;   oracle  : to-cypher -> Neo4j (docker exec)    (conforming reference)
;;;;   witness : cg with *query-backend* = :rdf      (SPARQL over *graph*)
;;;;
;;;; The FRAGILE engine (Neo4j / AGE) lives only here on the test side.
;;;;
;;;;   (require :cl-xml-vocabularies/code-tools/differential)
;;;;   (cgd:verify)     ; => (:pass T …)

(defpackage #:cl-xml-vocabularies/code-tools/differential
  (:use #:cl)
  (:local-nicknames (#:g   #:cl-xml-vocabularies/graph)
                    (#:orc #:cl-xml-vocabularies/graph/oracle)
                    (#:cg  #:code-graph))
  (:export #:verify #:name->iri))

(in-package #:cl-xml-vocabularies/code-tools/differential)

(defparameter *calls-edge* "calls"
  "The pgraph edge type cg:build uses for a caller->callee edge.")

(defun name->iri (name)
  "Bare function NAME (\"PKG:SYM\", as cg:most-called returns) -> the node
IRI cg stores in the pgraph. cg's public fns take the BARE name and
resolve internally; eval-native/to-cypher want the IRI, so the two
sides are fed different id forms — the divergence differential testing
first surfaced."
  (concatenate 'string "urn:clfn:" name))

(defun %pgraph () (or cg:*pgraph* (progn (cg:build) cg:*pgraph*)))

(defun %rdf-count (fn name)
  "Cardinality of a cg query via the independent :rdf (SPARQL) witness."
  (let ((cg:*query-backend* :rdf)) (length (funcall fn name))))

(defun %trav-row (pg name label trav rdf-fn)
  "Three-way check of one traversal: native == oracle (via DIFFERENTIAL)
and native == rdf-witness. Returns a per-traversal plist."
  (let* ((d (orc:differential pg trav :loaded t))
         (rdf-n (%rdf-count rdf-fn name)))
    (list label (list :native (getf d :n-native) :oracle (getf d :n-oracle)
                      :rdf rdf-n
                      :agree (and (getf d :match) (= (getf d :n-native) rdf-n))))))

(defun verify (&key (top 8))
  "Load cg's canonical pgraph into the Neo4j oracle and check agreement
across native / oracle / rdf. For the TOP most-called nodes: callers,
reaches, impact (three-way). Globally: most-called and dead-code
(native pgraph vs rdf witness — no aggregate Cypher generator yet).
Returns (:pass BOOL :nodes N :edges E :per-node (…) :most-called BOOL
:dead-code BOOL)."
  (let* ((pg (%pgraph)))
    (orc:load-graph-to-oracle pg)              ; load once; reuse with :loaded t
    (let* ((per-node
             (loop for (name . nil) in (cg:most-called top)
                   for id = (name->iri name)
                   collect (list* :name name
                                  (append
                                   (%trav-row pg name :callers (g:callers id *calls-edge*) #'cg:callers)
                                   (%trav-row pg name :reaches (g:reaches id *calls-edge*) #'cg:reaches)
                                   (%trav-row pg name :impact  (g:ancestors id *calls-edge*) #'cg:impact)))))
           ;; Global aggregates: pgraph backend vs rdf witness.
           (mc-pg  (let ((cg:*query-backend* :pgraph)) (cg:most-called top)))
           (mc-rdf (let ((cg:*query-backend* :rdf))    (cg:most-called top)))
           (dc-pg  (let ((cg:*query-backend* :pgraph)) (cg:dead-code)))
           (dc-rdf (let ((cg:*query-backend* :rdf))    (cg:dead-code)))
           (mc-ok (equal (sort (copy-seq mc-pg) #'string< :key #'car)
                         (sort (copy-seq mc-rdf) #'string< :key #'car)))
           (dc-ok (equal dc-pg dc-rdf))
           (nodes-ok (every (lambda (row)
                              (and (getf (getf row :callers) :agree)
                                   (getf (getf row :reaches) :agree)
                                   (getf (getf row :impact) :agree)))
                            per-node)))
      (list :pass (and nodes-ok mc-ok dc-ok)
            :nodes (length (g:graph-nodes pg))
            :edges (length (g:graph-edges pg))
            :most-called mc-ok
            :dead-code dc-ok
            :dead-code-n (length dc-pg)
            :per-node per-node))))
