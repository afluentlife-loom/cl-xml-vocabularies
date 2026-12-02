;;;; project.lisp — pluggable projections of the base graph.
;;;;
;;;; The projection PROTOCOL is one generic function, PROJECT, dispatching
;;;; on a projector object. A new backend is a new method — the same
;;;; pluggable-backend shape used throughout this codebase. Three ship:
;;;;
;;;;   lpg-projector    -> relational-LPG rows: (:id :label :props …) and
;;;;                       (:src :type :dst :props …). Matches the Postgres
;;;;                       nodes/edges + JSONB-properties reference schema.
;;;;   cypher-projector -> openCypher CREATE statements (text).
;;;;   rdf-projector    -> RDF triples (s p o). A property-less edge is ONE
;;;;                       clean triple (edge = predicate); an edge WITH
;;;;                       properties must be REIFIED into 3 + N triples.
;;;;                       That asymmetry is the ADR's lossy corner in code:
;;;;                       LPG carries edge properties for free, RDF pays.

(in-package #:cl-xml-vocabularies/graph)

(defgeneric project (projector graph)
  (:documentation
   "Project GRAPH through PROJECTOR into a backend representation.
Extend by defining a method on a new projector type."))

(defun %props->plist (props)
  "Layered alist (layer . value) -> (property-name value …)."
  (loop for (layer . val) in props append (list (l:layer-name layer) val)))

;;; ------------------------------------------------------------------
;;; LPG (relational) — the JSONB-column reference shape
;;; ------------------------------------------------------------------

(defstruct lpg-projector)

(defmethod project ((p lpg-projector) g)
  (declare (ignore p))
  (list :nodes
        (loop for n in (graph-nodes g)
              collect (list :id (node-id n) :label (node-label n)
                            :props (%props->plist (node-props n))))
        :edges
        (loop for e in (graph-edges g)
              collect (list :src (edge-src e) :type (edge-type e) :dst (edge-dst e)
                            :props (%props->plist (edge-props e))))))

;;; ------------------------------------------------------------------
;;; Cypher — openCypher CREATE statements
;;; ------------------------------------------------------------------

(defstruct cypher-projector)

(defun %cy-val (v)
  "Render V as a Cypher literal. Strings escape embedded quotes
\(backslash-escape, per openCypher) instead of dropping them; symbols
\(provenance keywords etc.) render as quoted lowercase strings — bare
symbol names are not valid Cypher tokens."
  (typecase v
    (string (format nil "'~A'" (%cy-escape v)))
    (symbol (format nil "'~A'" (%cy-escape (string-downcase (symbol-name v)))))
    (t (princ-to-string v))))

(defun %cy-escape (s)
  (with-output-to-string (out)
    (loop for ch across s
          do (when (or (char= ch #\') (char= ch #\\)) (write-char #\\ out))
             (write-char ch out))))

(defun %cy-props (props &optional extra)
  "Render (layer . value) alist PROPS (plus an optional EXTRA alist of
name . value, e.g. the id) as a Cypher `{k: v, …}` body, or NIL if empty."
  (let ((pairs (append extra
                       (loop for (layer . val) in props
                             collect (cons (l:layer-name layer) val)))))
    (when pairs
      (format nil "~{~A~^, ~}"
              (loop for (k . v) in pairs
                    collect (format nil "~A: ~A" (string-downcase (string k)) (%cy-val v)))))))

(defmethod project ((p cypher-projector) g)
  (declare (ignore p))
  (append
   (loop for n in (graph-nodes g)
         collect (format nil "CREATE (:~A {~A});"
                         (node-label n)
                         (%cy-props (node-props n) (list (cons :id (node-id n))))))
   (loop for e in (graph-edges g)
         for body = (%cy-props (edge-props e))
         collect (format nil "MATCH (a {id: ~A}), (b {id: ~A}) CREATE (a)-[:~A~@[ {~A}~]]->(b);"
                         (%cy-val (edge-src e)) (%cy-val (edge-dst e)) (edge-type e) body))))

;;; ------------------------------------------------------------------
;;; RDF — triples; edge properties force reification (lossy corner)
;;; ------------------------------------------------------------------

(defstruct (rdf-projector (:constructor make-rdf-projector (&key (base "urn:g:"))))
  (base "urn:g:" :type string))

(defmethod project ((p rdf-projector) g)
  (let ((base (rdf-projector-base p))
        (triples nil)
        (stmt 0))
    (labels ((emit (s pr o) (push (list s pr o) triples))
             (pk (name) (format nil "~Aprop/~A" base (string-downcase (string name)))))
      (dolist (n (graph-nodes g))
        (emit (node-id n) "rdf:type" (node-label n))
        (loop for (layer . val) in (node-props n)
              do (emit (node-id n) (pk (l:layer-name layer)) val)))
      (dolist (e (graph-edges g))
        (if (null (edge-props e))
            ;; No edge properties: one clean triple, edge is the predicate.
            (emit (edge-src e) (edge-type e) (edge-dst e))
            ;; Edge properties: RDF has nowhere to hang them, so reify the
            ;; statement into a node and attach properties to it — 3 + N
            ;; triples where LPG needed one row.
            (let ((sid (format nil "~Astmt/~D" base (incf stmt))))
              (emit sid "rdf:subject"   (edge-src e))
              (emit sid "rdf:predicate" (edge-type e))
              (emit sid "rdf:object"    (edge-dst e))
              (loop for (layer . val) in (edge-props e)
                    do (emit sid (pk (l:layer-name layer)) val))))))
    (nreverse triples)))
