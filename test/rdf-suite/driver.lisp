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
                  (format nil "file://~A" manifest-path))))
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
    ((eql 0 (search "file:/" iri))
     (subseq iri (length "file://")))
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

;;; ===================================================================
;;; Test-type → handler dispatch
;;; ===================================================================

(defun dispatch-test (entry manifest-dir)
  "Classify ENTRY by rdftest type; run the appropriate handler."
  (let ((type (getf entry :type)))
    (cond
      ((or (string= type (rdftest "TestTurtleEval"))
           (string= type (rdftest "TestTurtleNegativeEval")))
       (let* ((negative-p (search "Negative" type))
              (result (run-eval entry manifest-dir #'rdf:read-turtle)))
         (cond
           ;; NegativeEval: parse must fail or produce non-isomorphic
           ;; graph. Invert :error / :fail → :pass; an actual :pass on
           ;; a NegativeEval is the failure case.
           (negative-p
            (case (getf result :status)
              ((:error :fail) (list :status :pass :name (getf result :name)))
              (:pass (list :status :fail :name (getf result :name)
                           :detail "expected eval to fail but it produced isomorphic graph"))
              (otherwise result)))
           (t result))))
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
      ((or (string= type (rdftest "TestNQuadsPositiveSyntax"))
           (string= type (rdftest "TestNQuadsNegativeSyntax"))
           (string= type (rdftest "TestTrigPositiveSyntax"))
           (string= type (rdftest "TestTrigNegativeSyntax"))
           (string= type (rdftest "TestTrigEval"))
           (string= type (rdftest "TestTrigNegativeEval")))
       (list :status :skip :name (getf entry :name)
             :detail "N-Quads / TriG parser not implemented"))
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
