;;;; facts.lisp — the pgraph as a materialization of its own fact log.
;;;;
;;;; Loom-shaped persistence (see narrative graph-substrate-lessons-2026-08,
;;;; and xpath-stream for the pattern's first instance): the LOG is the
;;;; truth, the graph is a projection computed by a fold over it. A fact
;;;; is a SELF-DESCRIBING record — one s-expression carrying everything
;;;; needed to interpret it, no cross-record joins:
;;;;
;;;;   (:pgraph-log 1)                            ; header (file form only)
;;;;   (:node ID LABEL (NAME VALUE ...))          ; property layers by NAME
;;;;   (:edge SRC TYPE DST (NAME VALUE ...))
;;;;
;;;; The source protocol is one generic function, MAP-FACTS — the same
;;;; one-generic shape as xpath-stream's MAP-EVENTS. A file, an in-memory
;;;; list, the graph itself (its own log, recovered), and a live tail (a
;;;; closure pushing records) are all sources; adding a kind of source is
;;;; adding a method. Read-back is literally FACTS->GRAPH = a fold of
;;;; APPLY-FACT over the source.
;;;;
;;;; Discipline carried over from the stream work:
;;;;   - decisions as data: FACTS->GRAPH returns (values graph stats)
;;;;   - Jidoka, not best-effort: a malformed or unwritable record is an
;;;;     immediate error naming the record, never a silent skip
;;;;   - oracle: round-trip graph -> facts -> fold -> graph must be
;;;;     PGRAPH-EQUIVALENT-P to the original (exercised by the unit tests)
;;;;
;;;; Node facts are emitted in canonical id order (the pgraph keeps no
;;;; node insertion order — its node table is a set); edge facts keep
;;;; insertion order, which is meaningful (multigraph call-site
;;;; multiplicity). Property VALUES must be readable atoms (strings,
;;;; numbers, symbols, characters) or trees of them — the reader is the
;;;; parser (*READ-EVAL* nil), so anything else is rejected at write time.

(in-package #:cl-xml-vocabularies/graph)

(defconstant +pgraph-log-version+ 1)

;;; ------------------------------------------------------------------
;;; Source protocol — one generic away from a live tail
;;; ------------------------------------------------------------------

(defgeneric map-facts (source fn)
  (:documentation
   "Call FN once per fact record of SOURCE, in log order.
Sources: a LIST of records (replay), a PGRAPH (the graph as its own
recovered log), a STREAM / PATHNAME (one record per line, read with
*READ-EVAL* nil), or a FUNCTION of one argument — a live tail that is
handed FN and pushes records at it as they happen."))

(defmethod map-facts ((source list) fn)
  (dolist (fact source) (funcall fn fact)))

(defmethod map-facts ((source pgraph) fn)
  (let ((nodes (sort (graph-nodes source) #'string<
                     :key (lambda (n) (princ-to-string (node-id n))))))
    (dolist (n nodes)
      (funcall fn (list :node (node-id n) (node-label n)
                        (%props->plist (node-props n)))))
    (dolist (e (graph-edges source))
      (funcall fn (list :edge (edge-src e) (edge-type e) (edge-dst e)
                        (%props->plist (edge-props e)))))))

(defmethod map-facts ((source stream) fn)
  (let ((*read-eval* nil)
        (eof '#:eof))
    (loop for fact = (read source nil eof)
          until (eq fact eof)
          do (funcall fn fact))))

(defmethod map-facts ((source pathname) fn)
  (with-open-file (in source :direction :input)
    (map-facts in fn)))

(defmethod map-facts ((source function) fn)
  (funcall source fn))

(defun graph->facts (graph)
  "GRAPH's fact log as a list — the projection back from the
materialization, mirroring xpath-stream's tree->events."
  (let ((acc nil))
    (map-facts graph (lambda (fact) (push fact acc)))
    (nreverse acc)))

;;; ------------------------------------------------------------------
;;; Writing — the log's file form
;;; ------------------------------------------------------------------

(defun %writable-value-p (v)
  (typecase v
    ((or string real symbol character) t)
    (cons (and (%writable-value-p (car v)) (%writable-value-p (cdr v))))
    (t nil)))

(defun %check-writable (fact)
  (unless (%writable-value-p fact)
    (error "pgraph fact record contains a value the reader cannot ~
            round-trip: ~S" fact))
  fact)

(defun write-facts (source stream)
  "Write SOURCE's fact log to STREAM, one record per line, preceded by
the (:pgraph-log ~D) header. Unwritable values error immediately (with
the offending record) rather than producing an unreadable log."
  (with-standard-io-syntax
    (let ((*print-pretty* nil))
      (prin1 (list :pgraph-log +pgraph-log-version+) stream)
      (terpri stream)
      (map-facts source
                 (lambda (fact)
                   (prin1 (%check-writable fact) stream)
                   (terpri stream)))))
  (values))

(defun save-pgraph (graph path)
  "Serialize GRAPH's fact log to PATH (superseding). Returns PATH."
  (with-open-file (out path :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
    (write-facts graph out))
  path)

;;; ------------------------------------------------------------------
;;; Read-back — the fold
;;; ------------------------------------------------------------------

(defun %plist->prop-args (plist)
  "Record-form (NAME VALUE ...) -> ADD-NODE/ADD-EDGE (LAYER VALUE ...)
arguments, re-interning each layer by NAME."
  (loop for (name val) on plist by #'cddr
        append (list (property-layer name) val)))

(defun apply-fact (graph fact)
  "One step of the fold: apply FACT to GRAPH. Returns the fact's kind
\(:node / :edge / :header). Malformed records are an ERROR naming the
record — the log is truth, so a record we cannot interpret stops the
line rather than loading a graph that silently disagrees with its log."
  (flet ((malformed ()
           (error "malformed pgraph fact record: ~S" fact)))
    (unless (and (consp fact) (keywordp (car fact))) (malformed))
    (case (car fact)
      (:pgraph-log
       (unless (equal (cdr fact) (list +pgraph-log-version+))
         (error "unsupported pgraph log header ~S (this reader speaks ~
                 version ~D)" fact +pgraph-log-version+))
       :header)
      (:node
       (destructuring-bind (id label &optional props) (cdr fact)
         (unless id (malformed))
         (apply #'add-node graph id label (%plist->prop-args props)))
       :node)
      (:edge
       (destructuring-bind (src type dst &optional props) (cdr fact)
         (unless (and src dst) (malformed))
         (apply #'add-edge graph src dst type (%plist->prop-args props)))
       :edge)
      (t (malformed)))))

(defun facts->graph (source)
  "Fold SOURCE's fact log into a fresh pgraph. Returns
\(values GRAPH STATS) where STATS is (:records N :nodes N :edges N
:edge-provenance ((PROVENANCE . COUNT) ...)) — the decision surfaced as
data, per the stream discipline."
  (let ((graph (make-pgraph))
        (records 0) (nodes 0) (edges 0)
        (provenance nil))
    (map-facts source
               (lambda (fact)
                 (incf records)
                 (ecase (apply-fact graph fact)
                   (:header)
                   (:node (incf nodes))
                   (:edge
                    (incf edges)
                    (let* ((props (fifth fact))
                           (p (getf props :provenance :untagged))
                           (cell (or (assoc p provenance)
                                     (car (push (cons p 0) provenance)))))
                      (incf (cdr cell)))))))
    (values graph (list :records records :nodes nodes :edges edges
                        :edge-provenance (nreverse provenance)))))

(defun load-pgraph (path)
  "Read the fact log at PATH back into a pgraph.
Returns (values GRAPH STATS), as FACTS->GRAPH."
  (facts->graph (pathname path)))

;;; ------------------------------------------------------------------
;;; Round-trip oracle
;;; ------------------------------------------------------------------

(defun %canonical-props (props)
  (sort (loop for (layer . val) in props
              collect (list (l:layer-name layer) val))
        #'string< :key (lambda (p) (princ-to-string (first p)))))

(defun pgraph-equivalent-p (a b)
  "Structural equivalence: same node set (id, label, props by layer
name) and same edge multiset (src, type, dst, props), insertion order
of edges ignored. The acceptance oracle for the fact-log round trip."
  (flet ((node-forms (g)
           (sort (loop for n in (graph-nodes g)
                       collect (prin1-to-string
                                (list (node-id n) (node-label n)
                                      (%canonical-props (node-props n)))))
                 #'string<))
         (edge-forms (g)
           (sort (loop for e in (graph-edges g)
                       collect (prin1-to-string
                                (list (edge-src e) (edge-type e) (edge-dst e)
                                      (%canonical-props (edge-props e)))))
                 #'string<)))
    (and (equal (node-forms a) (node-forms b))
         (equal (edge-forms a) (edge-forms b)))))
