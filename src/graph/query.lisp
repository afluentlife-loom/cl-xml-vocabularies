;;;; query.lisp — a canonical graph-query representation with TWO
;;;; interpreters over the same value.
;;;;
;;;; This is the architecture ADR-0001 pointed at, in the small: one
;;;; query object, evaluated natively over the pgraph for PRODUCTION, and
;;;; rendered to Cypher text for a conforming ORACLE. Because both come
;;;; from the same TRAVERSAL, they can be differential-tested against
;;;; each other (see src/graph/oracle.lisp) — the generator side is the
;;;; inverse-of-parsing route: far cheaper than a conforming Cypher
;;;; parser, because it emits one canonical form per algebra node.
;;;;
;;;; The algebra is deliberately tiny — it covers exactly the code-map
;;;; traversals we already dogfood (callers / callees / reaches /
;;;; ancestors). It is the SEED of a larger s-expr query algebra, not a
;;;; finished one; growth is adding TRAVERSAL variants + a clause in each
;;;; interpreter, the same pluggable shape as PROJECT.

(in-package #:cl-xml-vocabularies/graph)

;;; ------------------------------------------------------------------
;;; The query object
;;; ------------------------------------------------------------------

(defstruct (traversal (:constructor make-traversal (direction type start
                                                    &key transitive))
                      (:copier nil))
  "A single-relation reachability query.
DIRECTION  :out (follow edges forward from START) or :in (backward).
TYPE       edge type to follow (matched with EQUAL).
START      id of the origin node.
TRANSITIVE NIL = exactly one hop; T = one-or-more hops (closure)."
  (direction :out :type (member :in :out))
  type
  start
  (transitive nil :type boolean))

;;; Named constructors in the code-map vocabulary. Note the direction
;;; convention: a CALLER points AT you (edge x -calls-> start), so
;;; callers walk :in; callees walk :out.

(defun callers (start type)   "Nodes with an edge of TYPE into START (one hop)."
  (make-traversal :in type start))
(defun callees (start type)   "Nodes START points at via TYPE (one hop)."
  (make-traversal :out type start))
(defun reaches (start type)   "Nodes reachable from START via TYPE (closure)."
  (make-traversal :out type start :transitive t))
(defun ancestors (start type) "Nodes that reach START via TYPE (closure)."
  (make-traversal :in type start :transitive t))

;;; ------------------------------------------------------------------
;;; Interpreter 1 — native evaluation over the pgraph (production path)
;;; ------------------------------------------------------------------

(defun %adjacency (graph type direction)
  "Index the edges of TYPE for O(1) neighbour lookup: a hash id -> list
of neighbour ids in DIRECTION (:out keys by src -> dsts; :in keys by
dst -> srcs). Built once per evaluation, turning traversal from
O(E·frontier·passes) into O(V+E)."
  (let ((adj (make-hash-table :test 'equal)))
    (dolist (e (graph-edges graph))
      (when (equal (edge-type e) type)
        (multiple-value-bind (k v)
            (if (eq direction :out)
                (values (edge-src e) (edge-dst e))
                (values (edge-dst e) (edge-src e)))
          (push v (gethash k adj)))))
    adj))

(defun eval-native (graph q)
  "Evaluate traversal Q over GRAPH, returning a de-duplicated list of
neighbour/reachable node ids. The pgraph is a multigraph (parallel
edges preserve call-site multiplicity); this collapses to the set of
endpoints, matching Cypher's DISTINCT-node semantics."
  (let ((adj (%adjacency graph (traversal-type q) (traversal-direction q)))
        (start (traversal-start q)))
    (if (traversal-transitive q)
        ;; Breadth-first closure over the index. START is excluded unless
        ;; a cycle re-reaches it (matches Cypher *1.. semantics); the SEEN
        ;; set guarantees termination on cyclic call graphs.
        (let ((seen (make-hash-table :test 'equal))
              (frontier (list start)))
          (loop while frontier do
            (setf frontier
                  (loop for id in frontier
                        nconc (loop for n in (gethash id adj)
                                    unless (gethash n seen)
                                      do (setf (gethash n seen) t)
                                      and collect n))))
          (loop for k being the hash-keys of seen collect k))
        (remove-duplicates (gethash start adj) :test #'equal))))

;;; ------------------------------------------------------------------
;;; Interpreter 2 — Cypher generator (oracle path; inverse of parsing)
;;; ------------------------------------------------------------------

(defun to-cypher (q)
  "Render traversal Q as one canonical openCypher query returning a
single column `id`. Uses %CY-VAL (shared with the cypher PROJECTOR) so
literal rendering is identical to the data we load into the oracle."
  (let* ((type (traversal-type q))
         (rel (if (traversal-transitive q)
                  (format nil "[:~A*1..]" type)
                  (format nil "[:~A]" type)))
         (origin (format nil "({id: ~A})" (%cy-val (traversal-start q)))))
    (ecase (traversal-direction q)
      (:out (format nil "MATCH ~A-~A->(x) RETURN DISTINCT x.id AS id;" origin rel))
      (:in  (format nil "MATCH (x)-~A->~A RETURN DISTINCT x.id AS id;" rel origin)))))

;;; ------------------------------------------------------------------
;;; The algebra's SECOND shape — graph-wide aggregates.
;;;
;;; TRAVERSALs are start-anchored; centrality/reachability-of-the-whole
;;; questions (most-called, dead-code) are not. These are folds over the
;;; edge/node sets. No Cypher generator ships for them yet — they are
;;; differential-tested against the RDF/SPARQL witness rather than the
;;; oracle (growth = adding an aggregate → Cypher clause, later).
;;; ------------------------------------------------------------------

(defun %edges-of-type (graph type)
  (loop for e in (graph-edges graph)
        when (equal (edge-type e) type) collect e))

(defun in-degree-ranking (graph type &optional n)
  "Nodes ranked by number of DISTINCT sources reaching them via one edge
of TYPE — call-graph in-degree centrality. Returns (id . count) pairs,
highest count first; the top N when N is given. Distinct-source counting
mirrors SPARQL `GROUP BY ?dst / COUNT(DISTINCT ?src)` over a triple set,
so the multigraph's parallel edges don't inflate the count."
  (let ((in (make-hash-table :test 'equal)))          ; dst -> list of distinct srcs
    (dolist (e (%edges-of-type graph type))
      (pushnew (edge-src e) (gethash (edge-dst e) in) :test #'equal))
    (let ((ranked (sort (loop for dst being the hash-keys of in using (hash-value srcs)
                              collect (cons dst (length srcs)))
                        #'> :key #'cdr)))
      (if n (subseq ranked 0 (min n (length ranked))) ranked))))

(defun roots (graph type &key among)
  "Node ids with NO incoming edge of TYPE (call-graph sources — the
dead-code shape). AMONG, when supplied, is a predicate on a NODE object
restricting which nodes are considered (e.g. only project functions, via
a property layer)."
  (let ((has-in (make-hash-table :test 'equal)))
    (dolist (e (%edges-of-type graph type))
      (setf (gethash (edge-dst e) has-in) t))
    (loop for node in (graph-nodes graph)
          when (and (not (gethash (node-id node) has-in))
                    (or (null among) (funcall among node)))
            collect (node-id node))))
