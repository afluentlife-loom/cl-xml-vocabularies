;;;; graph-test.lisp — Docker-free unit tests for the graph substrate.
;;;;
;;;; The three-way differential harness (tools/code-pgraph.lisp,
;;;; cgd:verify) remains the deep oracle for the query core, but it
;;;; needs a Neo4j container. These tests pin the algebra's semantics —
;;;; eval-native hop/closure/cycle behavior, aggregate counting, Cypher
;;;; rendering, property layers, and the fact-log round trip — with no
;;;; external engine, so the verify-everything gate can always run them.
;;;;
;;;; Runner: (run-graph-tests) -> (values pass fail), per gate convention.

(defpackage #:cl-xml-vocabularies/graph-test
  (:use #:cl)
  (:local-nicknames (#:g #:cl-xml-vocabularies/graph))
  (:export #:run-graph-tests))

(in-package #:cl-xml-vocabularies/graph-test)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok)
  (if ok (incf *pass*)
      (progn (incf *fail*)
             (format t "~&  FAIL: ~A~%" label)))
  ok)

(defun check-equal (label expected actual)
  (or (check label (equal expected actual))
      (format t "~&        expected ~S~%        actual   ~S~%"
              expected actual)))

(defun set-equal (a b) (and (subsetp a b :test #'equal)
                            (subsetp b a :test #'equal)))

;;; Fixture: a small call-shaped multigraph with a cycle and a
;;; provenance-tagged edge set.
;;;
;;;   a -> b (twice, parallel)   b -> c    c -> a (the cycle)
;;;   d -> b                     e         (e isolated)
(defun fixture ()
  (let ((pg (g:make-pgraph))
        (prov (g:property-layer :provenance))
        (pkg (g:property-layer :package)))
    (dolist (id '("a" "b" "c" "d" "e"))
      (g:add-node pg id "FN" pkg (string-upcase id)))
    (g:add-edge pg "a" "b" "calls" prov :xref)
    (g:add-edge pg "a" "b" "calls" prov :xref)   ; parallel (multigraph)
    (g:add-edge pg "b" "c" "calls" prov :xref)
    (g:add-edge pg "c" "a" "calls" prov :source-scan)
    (g:add-edge pg "d" "b" "calls" prov :xref)
    pg))

;;; ------------------------------------------------------------------
;;; eval-native — hops, closures, cycles, dedupe
;;; ------------------------------------------------------------------

(defun test-traversal ()
  (let ((pg (fixture)))
    (check "callees: one hop out, parallel edges deduped"
           (set-equal '("b") (g:eval-native pg (g:callees "a" "calls"))))
    (check "callers: one hop in"
           (set-equal '("a" "d") (g:eval-native pg (g:callers "b" "calls"))))
    (check "reaches: closure follows the cycle back to start"
           (set-equal '("b" "c" "a")
                      (g:eval-native pg (g:reaches "a" "calls"))))
    (check "reaches from d: no cycle back, start excluded"
           (set-equal '("b" "c" "a")
                      (g:eval-native pg (g:reaches "d" "calls"))))
    (check "ancestors (impact) of c"
           (set-equal '("a" "b" "c" "d")
                      (g:eval-native pg (g:ancestors "c" "calls"))))
    (check "isolated node: empty everything"
           (and (null (g:eval-native pg (g:callees "e" "calls")))
                (null (g:eval-native pg (g:callers "e" "calls")))
                (null (g:eval-native pg (g:reaches "e" "calls")))))
    (check "unknown edge type: empty"
           (null (g:eval-native pg (g:callees "a" "imports"))))))

;;; ------------------------------------------------------------------
;;; Aggregates
;;; ------------------------------------------------------------------

(defun test-aggregates ()
  (let ((pg (fixture))
        (pkg (g:property-layer :package)))
    (let ((ranked (g:in-degree-ranking pg "calls")))
      (check-equal "in-degree top: distinct sources (parallel edges don't inflate)"
                   '("b" . 2) (first ranked))
      (check "in-degree tail: ties in either order"
             (set-equal '(("a" . 1) ("c" . 1)) (rest ranked))))
    (check-equal "in-degree top-1"
                 '(("b" . 2))
                 (g:in-degree-ranking pg "calls" 1))
    (check "roots: no incoming calls"
           (set-equal '("d" "e") (g:roots pg "calls")))
    (check "roots with :among predicate"
           (set-equal '("d" "e")
                      (g:roots pg "calls"
                               :among (lambda (n) (g:node-property n pkg)))))))

;;; ------------------------------------------------------------------
;;; Cypher rendering — one canonical form per algebra node
;;; ------------------------------------------------------------------

(defun test-to-cypher ()
  (check-equal "to-cypher: out one-hop"
               "MATCH ({id: 'x'})-[:calls]->(x) RETURN DISTINCT x.id AS id;"
               (g:to-cypher (g:callees "x" "calls")))
  (check-equal "to-cypher: in one-hop"
               "MATCH (x)-[:calls]->({id: 'x'}) RETURN DISTINCT x.id AS id;"
               (g:to-cypher (g:callers "x" "calls")))
  (check-equal "to-cypher: out closure"
               "MATCH ({id: 'x'})-[:calls*1..]->(x) RETURN DISTINCT x.id AS id;"
               (g:to-cypher (g:reaches "x" "calls")))
  (check-equal "to-cypher: in closure"
               "MATCH (x)-[:calls*1..]->({id: 'x'}) RETURN DISTINCT x.id AS id;"
               (g:to-cypher (g:ancestors "x" "calls"))))

;;; ------------------------------------------------------------------
;;; Property layers + Cypher literal rendering
;;; ------------------------------------------------------------------

(defun test-properties ()
  (let* ((pg (fixture))
         (prov (g:property-layer :provenance))
         (missing (g:property-layer :never-set))
         (e (first (g:graph-edges pg))))
    (check-equal "edge provenance layer readable" :xref
                 (g:edge-property e prov))
    (check "absent property reads layer default (nil), not an error"
           (null (g:edge-property e missing)))
    (let ((cypher (g:project (g:make-cypher-projector) pg)))
      (check "cypher: keyword property renders as quoted string"
             (find-if (lambda (s) (search "{provenance: 'xref'}" s)) cypher))
      (check "cypher: no bare keyword leaks into statements"
             (notany (lambda (s) (search ": XREF" s)) cypher)))
    ;; escaping: quotes must survive as escapes, never vanish
    (let* ((qg (g:make-pgraph)))
      (g:add-node qg "o'brien" "FN")
      (let ((stmt (first (g:project (g:make-cypher-projector) qg))))
        (check "cypher: embedded quote is escaped, not dropped"
               (search "'o\\'brien'" stmt))))))

;;; ------------------------------------------------------------------
;;; Fact log — round trip, stats, Jidoka
;;; ------------------------------------------------------------------

(defun test-fact-log ()
  (let* ((pg (fixture))
         (text (with-output-to-string (s) (g:write-facts pg s))))
    (multiple-value-bind (loaded stats)
        (g:facts->graph (make-string-input-stream text))
      (check "round trip: loaded graph equivalent to original"
             (g:pgraph-equivalent-p pg loaded))
      (check-equal "round trip: stats records" 11 (getf stats :records))
      (check-equal "round trip: stats nodes" 5 (getf stats :nodes))
      (check-equal "round trip: stats edges" 5 (getf stats :edges))
      (check "round trip: provenance counts surfaced"
             (set-equal '((:xref . 4) (:source-scan . 1))
                        (getf stats :edge-provenance)))
      (check "round trip: queries agree on the fold"
             (set-equal (g:eval-native pg (g:reaches "a" "calls"))
                        (g:eval-native loaded (g:reaches "a" "calls")))))
    (check "graph->facts: list projection matches stream count"
           (= 10 (length (g:graph->facts pg))))   ; no header in the raw log
    (check "non-equivalence detected (dropped edge)"
           (multiple-value-bind (loaded)
               (g:facts->graph (butlast (g:graph->facts pg)))
             (not (g:pgraph-equivalent-p pg loaded))))
    ;; Jidoka: bad records stop the line, loudly
    (check "malformed record errors"
           (handler-case (progn (g:facts->graph (list '(:nonsense 1))) nil)
             (error () t)))
    (check "unsupported log version errors"
           (handler-case (progn (g:facts->graph (list '(:pgraph-log 99))) nil)
             (error () t)))
    (check "unwritable value rejected at write time"
           (handler-case
               (let ((bad (g:make-pgraph)))
                 (g:add-node bad "n" "FN"
                             (g:property-layer :fn) (lambda () nil))
                 (with-output-to-string (s) (g:write-facts bad s))
                 nil)
             (error () t)))
    ;; live tail: a closure pushing records is a source (Loom finding #2)
    (check "function source (live tail) folds"
           (multiple-value-bind (loaded)
               (g:facts->graph
                (lambda (sink)
                  (funcall sink '(:node "x" "FN" nil))
                  (funcall sink '(:node "y" "FN" nil))
                  (funcall sink '(:edge "x" "calls" "y" (:provenance :inferred)))))
             (and (g:get-node loaded "x")
                  (set-equal '("y") (g:eval-native loaded (g:callees "x" "calls"))))))))

;;; ------------------------------------------------------------------

(defun run-graph-tests ()
  "Run all graph-substrate unit tests. Returns (values pass fail)."
  (let ((*pass* 0) (*fail* 0))
    (test-traversal)
    (test-aggregates)
    (test-to-cypher)
    (test-properties)
    (test-fact-log)
    (format t "~&graph-test: ~D pass, ~D fail~%" *pass* *fail*)
    (values *pass* *fail*)))
