;;;; solution-compare.lisp — multiset equality of SPARQL solutions.
;;;;
;;;; SPARQL semantics treats a SELECT result as a *multiset* of
;;;; solution-mappings, not a sequence. Two result-sets are equal iff
;;;; they have the same multiset of mappings.
;;;;
;;;; Blank nodes complicate this: blank-node *labels* are arbitrary.
;;;; Two result-sets that bind the same variable to bnodes with
;;;; different labels are still equal iff there's a *bijection*
;;;; between the bnode label-sets that makes the multisets equal.
;;;; (See "RDF blank node isomorphism", DAWG test §5.)
;;;;
;;;; v0.1 implementation: brute-force isomorphism — try all pairings
;;;; of A's bnodes onto B's bnodes. Adequate for DAWG conformance
;;;; tests where the bnode count per result is small (typically 1-3).
;;;; If we ever need this on larger graphs, switch to the canonical-
;;;; labelling algorithm (RDF Dataset Canonicalization, RDF 1.2).

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Term-level equality (extends rdf:term= to language-tag handling
;;; per SPARQL §17.2.1 RDFterm-equal)
;;; ===================================================================

(defun result-term= (a b)
  "Equality between two solution-mapping terms. SPARQL Results-style
   comparison (looser than RDFterm-equal): two numeric typed literals
   are equal iff their parsed values are equal, even when their
   lexical forms differ (`2E-1` vs `2.0E-1`, `1` vs `+1`, `1.0` vs
   `01.0`). Other terms fall through to `rdf:term=` (lexical+datatype
   for literals, string equality for IRIs, label for bnodes).

   Why looser: DAWG result files are often canonicalised to one
   lexical form per value; query outputs preserve input lexical
   form. Strict `rdf:term=` would mark these as unequal even when
   they represent the same RDF value. SPARQL §17.2.1 RDFterm-equal
   is still available via `sparql:sameTerm` for tests that need it."
  (cond
    ((and (rdf:literal-p a) (rdf:literal-p b)
          (numeric-typed-literal-p a)
          (numeric-typed-literal-p b))
     (let ((va (parse-numeric-literal a))
           (vb (parse-numeric-literal b)))
       (cond
         ((and va vb (= va vb)) t)
         (t (rdf:term= a b)))))
    (t (rdf:term= a b))))

(defun numeric-typed-literal-p (lit)
  (let ((dt (rdf:literal-datatype lit)))
    (and dt
         (or (search "integer" dt)
             (search "decimal" dt)
             (search "double" dt)
             (search "float" dt)
             (search "Integer" dt)
             (search "long" dt)
             (search "short" dt)
             (search "byte" dt)))))

(defun parse-numeric-literal (lit)
  "Parse the literal's lexical form to a CL number. Returns NIL if
   the lexical isn't actually numeric (e.g. malformed `\"XYZ\"^^integer`
   — the datatype IRI says integer but the lexical can't parse).
   Important: open-world tests deliberately use ill-typed literals
   to probe the value-equal-vs-RDFterm-equal distinction; we must
   not treat them as comparable numerics.

   XNUM:PARSE-XNUM, not READ-FROM-STRING (2026-08-24, security — see
   equality.lisp's NUMERIC-TYPED-LITERAL->NUMBER)."
  (multiple-value-bind (parsed ok) (parse-xsd-numeric-lexical (rdf:literal-lexical-form lit))
    (and ok (numberp parsed) parsed)))

;;; ===================================================================
;;; Solution-level equality (modulo binding-order)
;;; ===================================================================

(defun solution= (sol-a sol-b &key bnode-map)
  "Two solution-mappings are equal iff they bind the same set of
   variables to the same terms. BNODE-MAP, if provided, is an alist
   (label-in-A . label-in-B) used to translate A's bnode labels
   before comparison."
  (and (= (length sol-a) (length sol-b))
       (every (lambda (binding)
                (let* ((var (car binding))
                       (val-a (cdr binding))
                       (val-b (cdr (assoc var sol-b :test #'string=))))
                  (and val-b
                       (terms-equal-under-map val-a val-b bnode-map))))
              sol-a)))

(defun terms-equal-under-map (a b bnode-map)
  (cond
    ((and (rdf:blank-node-p a) (rdf:blank-node-p b))
     (let ((mapped (cdr (assoc (rdf:blank-node-label a) bnode-map
                               :test #'string=))))
       (if mapped
           (string= mapped (rdf:blank-node-label b))
           ;; Unmapped — match by label (caller didn't supply mapping)
           (string= (rdf:blank-node-label a) (rdf:blank-node-label b)))))
    ;; RDF 1.2 triple term: component by component, under the same map
    ;; (internal record of 2026-12-07)
    ((and (rdf:triple-p a) (rdf:triple-p b))
     (and (terms-equal-under-map (rdf:triple-subject a) (rdf:triple-subject b) bnode-map)
          (string= (rdf:triple-predicate a) (rdf:triple-predicate b))
          (terms-equal-under-map (rdf:triple-object a) (rdf:triple-object b) bnode-map)))
    (t (result-term= a b))))

;;; ===================================================================
;;; Multiset-level equality
;;; ===================================================================

(defun solutions= (a b)
  "Multiset equality between two lists of solutions. Returns T if
   there's a 1-to-1 pairing of A's solutions to B's such that each
   pair is solution=. If any blank nodes appear, attempt a bijection
   between A's bnode labels and B's bnode labels."
  (cond
    ((not (= (length a) (length b))) nil)
    ((null a) t)
    (t
     (let ((a-bnodes (collect-bnode-labels a))
           (b-bnodes (collect-bnode-labels b)))
       (cond
         ;; No bnodes — direct multiset equality.
         ((and (null a-bnodes) (null b-bnodes))
          (multiset-pair a b nil))
         ;; Different bnode counts — can't be equal.
         ((not (= (length a-bnodes) (length b-bnodes))) nil)
         (t
          ;; Try every bijection of a-bnodes onto b-bnodes.
          (some (lambda (perm)
                  (let ((map (mapcar #'cons a-bnodes perm)))
                    (multiset-pair a b map)))
                (permutations b-bnodes))))))))

(defun solutions-in-order= (a b)
  "Sequence equality between two lists of solutions: the same length, and
   the Ith of A SOLUTION= the Ith of B for every I, under ONE bijection of
   A's blank-node labels onto B's (tried as SOLUTIONS= tries them). For an
   expected result whose order is relevant — the result-set vocabulary's
   rs:index, which READ-SPARQL-RESULTS reports as its ORDERED value — where
   SOLUTIONS= would pair rows in any order (internal record of 2026-11-28, decision of 2026-11-28)."
  (flet ((paired (map)
           (every (lambda (x y) (solution= x y :bnode-map map)) a b)))
    (cond
      ((not (= (length a) (length b))) nil)
      ((null a) t)
      (t
       (let ((a-bnodes (collect-bnode-labels a))
             (b-bnodes (collect-bnode-labels b)))
         (cond
           ((and (null a-bnodes) (null b-bnodes)) (paired nil))
           ((not (= (length a-bnodes) (length b-bnodes))) nil)
           (t (some (lambda (perm) (paired (mapcar #'cons a-bnodes perm)))
                    (permutations b-bnodes)))))))))

(defun collect-bnode-labels (solutions)
  "Distinct blank-node labels appearing as bound values anywhere in
   SOLUTIONS — inside an RDF 1.2 triple term too (internal record of 2026-12-07) — in
   encounter order."
  (let ((seen nil))
    (labels ((walk (v)
               (cond ((rdf:blank-node-p v)
                      (pushnew (rdf:blank-node-label v) seen :test #'string=))
                     ((rdf:triple-p v)
                      (walk (rdf:triple-subject v))
                      (walk (rdf:triple-object v))))))
      (dolist (sol solutions)
        (dolist (binding sol)
          (walk (cdr binding)))))
    (nreverse seen)))

(defun multiset-pair (a b bnode-map)
  "Greedy multiset pairing: for each solution in A, find a matching
   one in B (under BNODE-MAP) and remove it from B's pool. Uses
   POSITION+:test rather than FIND-IF because solution mappings
   can legitimately be NIL (empty mapping — e.g. `SELECT (IF(1/0,
   false, true) AS ?error) WHERE {}` produces one row with ?error
   unbound, which becomes a NIL solution). FIND-IF returning NIL
   would be ambiguous between 'not found' and 'matched NIL'."
  (let ((b-pool (copy-list b)))
    (dolist (sa a t)
      (let ((pos (position sa b-pool
                           :test (lambda (x y)
                                   (declare (ignore x))
                                   (solution= sa y :bnode-map bnode-map)))))
        (unless pos
          (return-from multiset-pair nil))
        ;; Remove element at POS (preserves rest of list)
        (setf b-pool (append (subseq b-pool 0 pos)
                             (subseq b-pool (1+ pos))))))))

(defun permutations (list)
  (if (null list)
      (list nil)
      (loop for x in list
            nconc (mapcar (lambda (p) (cons x p))
                          (permutations (remove x list :count 1))))))
