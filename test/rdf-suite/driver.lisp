;;;; driver.lisp — RDF 1.1 test-suite runner.
;;;;
;;;; Reads a W3C rdf-tests manifest using our own Turtle parser
;;;; (dogfood — manifest must round-trip through us before a single
;;;; test runs), classifies each test by rdf:type, dispatches to the
;;;; appropriate parser, and reports per-suite pass/fail/error counts.

(in-package #:cl-xml-vocabularies/rdf-suite)

;;; ===================================================================
;;; Roots and namespaces
;;; ===================================================================

(defparameter *rdf-suite-root*
  (corpus-cache:corpus-root :rdf-tests)
  "Root of the W3C rdf-tests checkout. Tests live under
   rdf/rdf11/rdf-{turtle,n-triples,xml}/.")

(defparameter +rdftest-ns+ "http://www.w3.org/ns/rdftest#")
(defparameter +mf-ns+ "http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#")
(defparameter +rdf-ns+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

(defun rdftest (local) (concatenate 'string +rdftest-ns+ local))
(defun mf      (local) (concatenate 'string +mf-ns+      local))
(defun rdf-iri (local) (concatenate 'string +rdf-ns+     local))

;;; ===================================================================
;;; Manifest reading — our Turtle parser as the dogfood seam
;;; ===================================================================

(defun extract-assumed-test-base (manifest-path)
  "Quick text scan for `mf:assumedTestBase <...>` so we can parse the
   manifest with that as the base IRI. The W3C convention is to give
   each test a stable IRI under the assumed base, and the test's
   expected results are written against that IRI. Without honouring
   it, every action IRI resolves to a file:// path and graph-isomorphism
   against the expected .nt graphs fails."
  (with-open-file (s manifest-path)
    (loop for line = (read-line s nil nil) while line do
      (let ((p (search "mf:assumedTestBase" line)))
        (when p
          (let* ((lt (position #\< line :start p))
                 (gt (and lt (position #\> line :start (1+ lt)))))
            (when (and lt gt)
              (return-from extract-assumed-test-base
                (subseq line (1+ lt) gt)))))))
    nil))

(defun load-manifest-graph (manifest-path)
  "Parse manifest.ttl into an RDF graph using our own Turtle parser.
   Base IRI is the manifest's mf:assumedTestBase if present, else
   the manifest file path. This ensures test entry IRIs (mf:action,
   mf:result) resolve to the W3C-defined base URLs the expected
   .nt graphs reference, not local file:// paths."
  (let ((base (or (extract-assumed-test-base manifest-path)
                  ;; the engine's rendering (internal record of 2026-12-16): on Windows file:///C:/…
                  (cl-xml-vocabularies/fn::path-to-file-uri manifest-path))))
    (with-open-file (s manifest-path)
      (rdf:read-turtle s :base-iri base))))

(defun graph-find-object (graph subject predicate)
  "Return the single object of (SUBJECT PREDICATE ?o), or NIL."
  (let ((tr (first (rdf:graph-match graph
                                    :subject subject
                                    :predicate predicate))))
    (and tr (rdf:triple-object tr))))

(defun term-iri (term)
  "Extract the IRI string from a term — bare-string IRIs come back
   as strings; struct forms have an :iri slot. Defensive against
   either shape."
  (cond
    ((stringp term) term)
    ((and (listp term) (eq (first term) :iri)) (second term))
    (t (princ-to-string term))))

(defun graph-find-tests (graph)
  "Return list of test plists: (:name ... :type ... :action ... :result ...)
   for every entry typed with an rdftest: subclass."
  (let ((entries nil))
    (dolist (tr (rdf:graph-match graph :predicate (rdf-iri "type")))
      (let* ((type-iri (term-iri (rdf:triple-object tr)))
             (subj     (rdf:triple-subject tr)))
        (when (and (stringp type-iri)
                   (eql 0 (search +rdftest-ns+ type-iri)))
          (push (list :name (graph-find-object graph subj (mf "name"))
                      :type type-iri
                      :action (term-iri (graph-find-object graph subj (mf "action")))
                      :result (let ((r (graph-find-object graph subj (mf "result"))))
                                (and r (term-iri r))))
                entries))))
    (nreverse entries)))

;;; ===================================================================
;;; IRI → local path
;;; ===================================================================

(defun iri-to-path (iri manifest-dir)
  "Resolve a relative test-file IRI against the manifest directory."
  (cond
    ((null iri) nil)
    ;; the engine's reading of a file: IRI (internal record of 2026-12-16, FN::PARSE-FILE-URI):
    ;; on Windows file:///C:/… is C:/…, where taking `file://' off left
    ;; /C:/… (the manifest base is written by the same rule, LOAD-MANIFEST-GRAPH)
    ((eql 0 (search "file:/" iri))
     (namestring (cl-xml-vocabularies/fn::parse-file-uri iri)))
    ((eql 0 (search "https://w3c.github.io/rdf-tests/" iri))
     ;; Remote IRI from mf:assumedTestBase — strip prefix, resolve local.
     (let ((tail (subseq iri (length "https://w3c.github.io/rdf-tests/"))))
       (merge-pathnames tail *rdf-suite-root*)))
    (t (merge-pathnames iri manifest-dir))))

;;; ===================================================================
;;; Per-test-type handlers
;;; ===================================================================

(defun parse-with (parser path &optional base-iri)
  "Uniform character-stream open across all RDF readers. BASE-IRI is
   passed through where the parser accepts it (read-turtle and
   read-rdfxml — read-ntriples ignores it since NT requires absolute
   IRIs)."
  (with-open-file (s path)
    (cond
      ((or (eq parser #'rdf:read-turtle)
           (eq parser #'rdf:read-trig)
           (eq parser #'rdf:read-rdfxml))
       (funcall parser s :base-iri base-iri))
      (t (funcall parser s)))))

(defun run-positive-syntax (entry manifest-dir parser)
  "Parse must succeed."
  (let ((path (iri-to-path (getf entry :action) manifest-dir))
        (base (getf entry :action)))
    (handler-case
        (progn (parse-with parser path base)
               (list :status :pass :name (getf entry :name)))
      (error (c)
        (list :status :fail :name (getf entry :name)
              :detail (format nil "expected parse to succeed but got: ~A"
                              (string-trim '(#\Space #\Newline)
                                           (princ-to-string c))))))))

(defun run-negative-syntax (entry manifest-dir parser)
  "Parse must fail."
  (let ((path (iri-to-path (getf entry :action) manifest-dir))
        (base (getf entry :action)))
    (handler-case
        (progn (parse-with parser path base)
               (list :status :fail :name (getf entry :name)
                     :detail "expected parse to fail but succeeded"))
      (error (c)
        (declare (ignore c))
        (list :status :pass :name (getf entry :name))))))

(defun run-eval (entry manifest-dir action-parser)
  "Parse action; parse expected (always N-Triples for these suites);
   compare via graph-isomorphism. The action IRI itself (resolved
   against `mf:assumedTestBase`) is used as the base IRI for the
   parse — the test's expected results are written against that base."
  (let ((action-path (iri-to-path (getf entry :action) manifest-dir))
        (expected-path (iri-to-path (getf entry :result) manifest-dir))
        (base (getf entry :action)))
    (handler-case
        (let* ((actual (parse-with action-parser action-path base))
               (expected (parse-with #'rdf:read-ntriples expected-path)))
          (if (dawg:graphs-equal-p actual expected)
              (list :status :pass :name (getf entry :name))
              (list :status :fail :name (getf entry :name)
                    :detail (format nil "graphs differ: actual=~D expected=~D"
                                    (rdf:graph-size actual)
                                    (rdf:graph-size expected)))))
      (error (c)
        (list :status :error :name (getf entry :name)
              :detail (format nil "raised: ~A"
                              (string-trim '(#\Space #\Newline)
                                           (princ-to-string c))))))))

(defparameter +in-graph-predicate+ "urn:cl-xml-vocabularies:rdf-suite:in-graph"
  "The predicate DATASET-AS-GRAPH puts between a graph name and the triple
   term of each of its triples; no corpus file uses it (internal record of 2026-12-08).")

(defun dataset-as-graph (dataset)
  "DATASET as one graph, so the Turtle eval's isomorphism
   (DAWG:GRAPHS-EQUAL-P) compares two datasets: the default graph's
   triples as they are, and each named graph's triple (s p o) as
   (NAME, +IN-GRAPH-PREDICATE+, <<( s p o )>>), NAME the graph's IRI or,
   for a key `_:label', the blank node — so one blank-node bijection spans
   every graph and the blank-node graph names. An empty named graph adds
   nothing, as N-Quads cannot write one (internal record of 2026-12-08)."
  (let ((g (rdf:make-graph nil)))
    (rdf:do-triples (tr (rdf:dataset-default-graph dataset))
      (rdf:graph-add g tr))
    (loop for (key . named) in (rdf:dataset-named-graphs dataset)
          for name = (if (eql 0 (search "_:" key))
                         (rdf:make-blank-node :label (subseq key 2))
                         key)
          do (rdf:do-triples (tr named)
               (rdf:graph-add g (rdf:make-triple :subject name
                                                 :predicate +in-graph-predicate+
                                                 :object tr))))
    g))

(defun run-trig-eval (entry manifest-dir)
  "Read the TriG action and its expected N-Quads; pass when the two
   datasets are isomorphic (DATASET-AS-GRAPH). The action IRI is the base,
   as RUN-EVAL's (internal record of 2026-12-08)."
  (let ((action-path (iri-to-path (getf entry :action) manifest-dir))
        (expected-path (iri-to-path (getf entry :result) manifest-dir)))
    (handler-case
        (let ((actual (dataset-as-graph (parse-with #'rdf:read-trig action-path (getf entry :action))))
              (expected (dataset-as-graph (parse-with #'rdf:read-nquads expected-path))))
          (if (dawg:graphs-equal-p actual expected)
              (list :status :pass :name (getf entry :name))
              (list :status :fail :name (getf entry :name)
                    :detail (format nil "datasets differ: actual=~D expected=~D quads"
                                    (rdf:graph-size actual) (rdf:graph-size expected)))))
      (error (c)
        (list :status :error :name (getf entry :name)
              :detail (format nil "raised: ~A"
                              (string-trim '(#\Space #\Newline) (princ-to-string c))))))))

;;; ===================================================================
;;; Test-type → handler dispatch
;;; ===================================================================

(defun dispatch-test (entry manifest-dir)
  "Classify ENTRY by rdftest type; run the appropriate handler."
  (let ((type (getf entry :type)))
    (cond
      ((string= type (rdftest "TestTurtleEval"))
       (run-eval entry manifest-dir #'rdf:read-turtle))
      ;; A NegativeEval names no mf:result: its action must be refused.
      ;; Until internal record of 2026-12-08 RUN-EVAL's error opening the absent result was
      ;; inverted to PASS, and turtle-eval-bad-01..03, which READ-TURTLE
      ;; accepted, passed for that reason
      ((string= type (rdftest "TestTurtleNegativeEval"))
       (run-negative-syntax entry manifest-dir #'rdf:read-turtle))
      ((or (string= type (rdftest "TestTurtlePositiveSyntax"))
           (string= type (rdftest "TestNTriplesPositiveSyntax")))
       (run-positive-syntax entry manifest-dir
                            (if (search "NTriples" type)
                                #'rdf:read-ntriples
                                #'rdf:read-turtle)))
      ((or (string= type (rdftest "TestTurtleNegativeSyntax"))
           (string= type (rdftest "TestNTriplesNegativeSyntax")))
       (run-negative-syntax entry manifest-dir
                            (if (search "NTriples" type)
                                #'rdf:read-ntriples
                                #'rdf:read-turtle)))
      ;; TriG syntax through READ-TRIG (internal record of 2026-12-07's reader; internal record of 2026-12-08)
      ((string= type (rdftest "TestTrigPositiveSyntax"))
       (run-positive-syntax entry manifest-dir #'rdf:read-trig))
      ((string= type (rdftest "TestTrigNegativeSyntax"))
       (run-negative-syntax entry manifest-dir #'rdf:read-trig))
      ;; a TriG eval's expected result is N-Quads (.nq), read by READ-NQUADS
      ;; and compared as a dataset (RUN-TRIG-EVAL); its NegativeEval as
      ;; Turtle's (internal record of 2026-12-08)
      ((string= type (rdftest "TestTrigEval"))
       (run-trig-eval entry manifest-dir))
      ((string= type (rdftest "TestTrigNegativeEval"))
       (run-negative-syntax entry manifest-dir #'rdf:read-trig))
      ((string= type (rdftest "TestNQuadsPositiveSyntax"))
       (run-positive-syntax entry manifest-dir #'rdf:read-nquads))
      ((string= type (rdftest "TestNQuadsNegativeSyntax"))
       (run-negative-syntax entry manifest-dir #'rdf:read-nquads))
      ((or (string= type (rdftest "TestXMLEval"))
           (string= type (rdftest "TestXMLNegativeSyntax")))
       (let ((expected-error-p (search "Negative" type)))
         (if expected-error-p
             (run-negative-syntax entry manifest-dir #'rdf:read-rdfxml)
             (run-eval entry manifest-dir #'rdf:read-rdfxml))))
      (t (list :status :skip :name (getf entry :name)
               :detail (format nil "unknown test type: ~A" type))))))

;;; ===================================================================
;;; Suite runners
;;; ===================================================================

(defun run-suite (manifest-rel-path &key (verbose t))
  "Read the manifest at *rdf-suite-root* / MANIFEST-REL-PATH; run every
   test entry; return per-test results. Prints a per-suite summary."
  (let* ((manifest-path (merge-pathnames manifest-rel-path *rdf-suite-root*))
         (manifest-dir  (make-pathname :name nil :type nil
                                       :defaults manifest-path)))
    (unless (probe-file manifest-path)
      (format t "~&NOT FOUND: ~A~%" manifest-path)
      (return-from run-suite nil))
    (when verbose
      (format t "~&~%================ ~A ================~%" manifest-rel-path))
    (let* ((graph (load-manifest-graph manifest-path))
           (tests (graph-find-tests graph))
           (results
             (mapcar (lambda (e)
                       (handler-case (dispatch-test e manifest-dir)
                         (error (c)
                           (list :status :error :name (getf e :name)
                                 :detail (format nil "dispatch raised: ~A" c)))))
                     tests))
           (pass (count :pass results :key (lambda (r) (getf r :status))))
           (fail (count :fail results :key (lambda (r) (getf r :status))))
           (err  (count :error results :key (lambda (r) (getf r :status))))
           (skip (count :skip results :key (lambda (r) (getf r :status)))))
      (when verbose
        (format t "  ~D total: ~D pass, ~D fail, ~D err, ~D skip~%"
                (length results) pass fail err skip))
      results)))

(defun run-turtle-suite (&key (verbose t))
  (run-suite "rdf/rdf11/rdf-turtle/manifest.ttl" :verbose verbose))

(defun run-ntriples-suite (&key (verbose t))
  (run-suite "rdf/rdf11/rdf-n-triples/manifest.ttl" :verbose verbose))

(defun run-rdfxml-suite (&key (verbose t))
  (run-suite "rdf/rdf11/rdf-xml/manifest.ttl" :verbose verbose))

(defun run-all-rdf-suites (&key (verbose t))
  "Run all three parser suites; print a combined summary."
  (let* ((nt (run-ntriples-suite :verbose verbose))
         (tt (run-turtle-suite :verbose verbose))
         (xx (run-rdfxml-suite :verbose verbose))
         (all (append nt tt xx)))
    (when verbose
      (let ((pass (count :pass all :key (lambda (r) (getf r :status))))
            (fail (count :fail all :key (lambda (r) (getf r :status))))
            (err  (count :error all :key (lambda (r) (getf r :status))))
            (skip (count :skip all :key (lambda (r) (getf r :status)))))
        (format t "~%================ COMBINED ================~%")
        (format t "  ~D tests: ~D pass (~D%) ~D fail ~D err ~D skip~%"
                (length all) pass
                (if (zerop (length all)) 0
                    (round (* 100.0 (/ pass (length all)))))
                fail err skip)))
    all))

;;; ===================================================================
;;; The RDF 1.2 parser suites, per-leaf ceilings (internal record of 2026-12-08)
;;; ===================================================================
;;;
;;; The rdf12 manifests (rdf/rdf12/rdf-turtle/manifest.ttl and its
;;; siblings) are mf:include wrappers, which RUN-SUITE does not follow, so
;;; the leaves are named. A CEILING IS MAX NON-PASSES (a fail, an error or
;;; a skip), the convention of SPARQL-DAWG's *MANIFEST-CEILINGS*: a leaf
;;; passes at or under its value, and under it advises TIGHTEN. The rdf11
;;; TriG manifest rides here because TriG syntax was dispatched by the
;;; same plan; internal record of 2026-12-08 added rdf12 TriG eval and the rdf12 / rdf11
;;; N-Quads syntax leaves. Not here: N-Triples and N-Quads c14n (a
;;; writer's tests), rdf-semantics, RDF/XML 1.2.

(defparameter *rdf12-suite-ceilings*
  '(;; 67 of 67 (57 before internal record of 2026-12-08's base direction refused its 2
    ;; negatives, 59 before internal record of 2026-12-08's VERSION)
    ("rdf/rdf12/rdf-turtle/syntax/manifest.ttl" . 0)
    ("rdf/rdf12/rdf-turtle/eval/manifest.ttl" . 0)   ; 29 of 29
    ;; 29 of 29 (24 before internal record of 2026-12-08's base direction and language-tag rule)
    ("rdf/rdf12/rdf-n-triples/syntax/manifest.ttl" . 0)
    ;; 35 of 35 (33 before internal record of 2026-12-08's base direction)
    ("rdf/rdf12/rdf-trig/syntax/manifest.ttl" . 0)
    ;; 25 of 25 since internal record of 2026-12-08's N-Quads reader (skipped before)
    ("rdf/rdf12/rdf-trig/eval/manifest.ttl" . 0)
    ;; 27 of 27 since internal record of 2026-12-08's N-Quads reader (skipped before)
    ("rdf/rdf12/rdf-n-quads/syntax/manifest.ttl" . 0)
    ;; 356 of 356 since internal record of 2026-12-08 (207 at internal record of 2026-12-08: 147 eval tests
    ;; skipped, trig-kw-graph-07 `GRAPH [] { }' and trig-syntax-minimal-
    ;; whitespace-01 `@prefix:' refused)
    ("rdf/rdf11/rdf-trig/manifest.ttl" . 0)
    ;; 87 of 87 since internal record of 2026-12-08's N-Quads reader (skipped before)
    ("rdf/rdf11/rdf-n-quads/manifest.ttl" . 0))
  "LEAF-MANIFEST -> MAX NON-PASSES, measured 2026-12-08 at internal record of 2026-12-08 S1
   (4ff295327 and TriG dispatch), tightened at its S5 (base direction) and
   at internal record of 2026-12-08 (VERSION, N-Quads, TriG eval), which added the TriG eval
   and N-Quads leaves. Tighten when a repair lands; never loosen without
   saying in the commit which cases were given up and why.")

(defun run-rdf12-ceilings (&key (verbose t))
  "Run every leaf of *RDF12-SUITE-CEILINGS* and hold its non-passes (fail,
   error or skip) to its ceiling. Returns (values PASS FAIL), one check a
   leaf: over its ceiling is a FAILURE naming the leaf and its non-passing
   cases; under it, advice to TIGHTEN."
  (let ((pass 0) (fail 0))
    (dolist (entry *rdf12-suite-ceilings*)
      (destructuring-bind (path . ceiling) entry
        (let* ((results (handler-case (run-suite path :verbose nil)
                          (error (c)
                            (format t "~&  FAIL rdf12-parser ~a: MANIFEST ERROR ~a~%" path c)
                            :error)))
               (misses (and (listp results)
                            (remove :pass results :key (lambda (r) (getf r :status)))))
               (n (if (listp results) (length misses) most-positive-fixnum)))
          (when (and verbose (listp results))
            (format t "~&  rdf12-parser ~a: ~d run, ~d not passing, ceiling ~d~%"
                    path (length results) n ceiling))
          (cond ((or (null results) (> n ceiling))
                 (incf fail)
                 (format t "~&  FAIL rdf12-parser ~a: ~d not passing, ceiling ~d~%"
                         path (if (null results) "no results:" n) ceiling)
                 (dolist (r misses)
                   (format t "~&    ~a ~a~%" (getf r :status) (getf r :name))))
                (t (incf pass)
                   (when (< n ceiling)
                     (format t "~&  rdf12-parser improved: ~a is ~d, ceiling ~d — TIGHTEN~%"
                             path n ceiling)))))))
    (values pass fail)))
