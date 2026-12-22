;;;; tools/outcome-graph.lisp — the test-outcome graph: the gate's per-case
;;;; outcomes as RDF, joined to the specifications and the code, queried
;;;; with this engine's own SPARQL (afl-tog T3, 2026-10-22,
;;;; docs/backlog/test-outcome-graph.xhtml).
;;;;
;;;; David, 2026-10-22: "a graphing job or queryable database (integrated
;;;; into the testing process)" — "I like the idea of dogfooding". So every
;;;; step is the engine's:
;;;;
;;;;   a results file (tools/gate-results.lisp, one <cases> per corpus set)
;;;;     —results-to-ntriples.xsl, this engine's XSLT→   outcomes
;;;;   a test catalogue —catalogue-to-ntriples.xsl→      set → spec anchors
;;;;   data/reltable.xml —reltable-to-ntriples.xsl→      file → ASDF system
;;;;   docs/ontology/specs.ttl, or the citation graph    sections, citations
;;;;   the booking tables (this file, from Lisp data)    booked cases
;;;;   docs/ontology/patterns.ttl, when asked (:patterns) patterns, arcs
;;;;
;;;; loaded into ONE rdf:graph and asked the named queries in
;;;; tools/outcome-graph/queries/ with SPARQL. The SQL and Cypher oracles
;;;; (tools/outcome-oracle.lisp) ask the same questions of the same
;;;; outcomes in Postgres; a disagreement is a SPARQL engine bug.
;;;;
;;;;   (outcome-graph:store :results '("…/gate-results.xml"))  ; an rdf:graph
;;;;   (outcome-graph:query :lower-limit :graph g)             ; solutions
;;;;   (outcome-graph:lower-limit g)                           ; causes, cases
;;;;
;;;; Blank nodes: each projection's labels carry a prefix of their own
;;;; (STORE passes it), and a Turtle source's are relabelled when merged,
;;;; so two sources never share a blank node by label.

(defpackage #:outcome-graph
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:rdf #:cl-xml-vocabularies/rdf)
                    (#:sparql #:cl-xml-vocabularies/sparql))
  (:export #:+ontology+ #:+test-base+ #:encode-for-uri #:case-iri #:set-iri
           #:project-results #:project-catalogue #:project-reltable #:project-bookings
           #:store #:merge-ntriples #:query-text #:query #:value #:lower-limit
           #:runs))

(in-package #:outcome-graph)

(defparameter +ontology+ "https://afluentlife.com/cl-xml-vocabularies/ontology/"
  "The vocabulary's base: the ontology's, which specs.ttl and the citation
   graph use (src/spec-cohesion/ontology.lisp's +ONTOLOGY-BASE+).")

(defparameter +test-base+ "urn:cl-xml-vocabularies:test:"
  "Where the graph's resources live: corpus:, set:, case:, run:, cause:.")

(defun here (rel) (asdf:system-relative-pathname :cl-xml-vocabularies rel))

;;; ------------------------------------------------------------------
;;; IRIs, the stylesheets' own (fn:encode-for-uri, F&O 3.1 §6.2)

(defun encode-for-uri (string)
  "STRING as fn:encode-for-uri gives it: every character but A-Z a-z 0-9
   - _ . ~ percent-encoded from its UTF-8 octets, upper-case hex — so an
   IRI built here equals the one results-to-ntriples.xsl builds."
  (with-output-to-string (out)
    (loop for c across string
          do (if (or (alphanumericp c) (find c "-_.~"))
                 (if (< (char-code c) 128)
                     (write-char c out)
                     (loop for b across (sb-ext:string-to-octets (string c) :external-format :utf-8)
                           do (format out "%~2,'0X" b)))
                 (loop for b across (sb-ext:string-to-octets (string c) :external-format :utf-8)
                       do (format out "%~2,'0X" b))))))

(defun set-iri (corpus set)
  (format nil "~aset:~(~a~):~a" +test-base+ corpus (encode-for-uri set)))

(defun case-iri (corpus set case)
  (format nil "~acase:~(~a~):~a:~a" +test-base+ corpus (encode-for-uri set) (encode-for-uri case)))

;;; ------------------------------------------------------------------
;;; The projections

(defun stylesheet (name)
  "tools/outcome-graph/NAME, parsed afresh each call. Not cached: a parse
   costs nothing measurable, and a cache keyed by write date (one-second
   resolution) served a stylesheet edited and restored within the second
   — the T3 falsification's restore read the broken copy (2026-10-22)."
  (dom:parse-xml (here (format nil "tools/outcome-graph/~a" name))))

(defun project-results (file &key (bnode "r"))
  "FILE, a gate-results document, as N-Triples (results-to-ntriples.xsl)."
  (xslt:transform-to-string (stylesheet "results-to-ntriples.xsl")
                            (dom:parse-xml (pathname file))
                            :parameters (list (cons "bnode" bnode))))

(defparameter +catalogues+
  '((:qt3 :qt3tests) (:qt4 :qt4tests) (:xslt30 :xslt30-test) (:xslt40 :xslt40-test))
  "Each corpus and its corpus-cache name (data/corpora.sexp); every
   catalogue is the corpus root's catalog.xml.")

(defun corpus-directory (corpus)
  (let ((name (second (assoc corpus +catalogues+))))
    (and name (funcall (find-symbol "CORPUS-ROOT" "CORPUS-CACHE") name))))

(defun project-catalogue (corpus &key (bnode (format nil "k~(~a~)" corpus)))
  "CORPUS's catalogue spec references as N-Triples (catalogue-to-ntriples.xsl),
   or NIL when the corpus is not on this host."
  (let ((root (ignore-errors (corpus-directory corpus))))
    (when (and root (probe-file (merge-pathnames "catalog.xml" root)))
      (xslt:transform-to-string
       (stylesheet "catalogue-to-ntriples.xsl")
       (dom:parse-xml (merge-pathnames "catalog.xml" root))
       :parameters (list (cons "corpus" (string-downcase corpus))
                         (cons "root" (cl-xml-vocabularies/fn::path-to-file-uri (namestring (truename root))))
                         (cons "bnode" bnode))))))

(defun project-reltable ()
  "data/reltable.xml's systems and source files as N-Triples."
  (let ((file (here "data/reltable.xml")))
    (when (probe-file file)
      (xslt:transform-to-string (stylesheet "reltable-to-ntriples.xsl") (dom:parse-xml file)))))

(defun %test-value (name)
  (let ((s (and (find-package "CL-XML-VOCABULARIES/TEST")
                (find-symbol name "CL-XML-VOCABULARIES/TEST"))))
    (and s (boundp s) (symbol-value s))))

(defun booked-cases ()
  "Every booked case the gate knows, as (CORPUS SET CASE TABLE): the 4.0
   booking files' failing and unstable cases, the named +…-BOOKINGS+ tables
   (4.0 cases), the QT3 booked and misc bands, the XSLT 3.0 ceiling cases.
   Needs the test system (test/cause-classes.lisp's GATE-40-ROWS)."
  (let ((rows-fn (and (find-package "CL-XML-VOCABULARIES/TEST")
                      (find-symbol "GATE-40-ROWS" "CL-XML-VOCABULARIES/TEST")))
        (out '()))
    (when (and rows-fn (fboundp rows-fn))
      (dolist (corpus '(:qt4 :xslt40))
        (dolist (row (funcall rows-fn corpus))
          (dolist (case (append (getf (rest row) :fail) (getf (rest row) :unstable)))
            (push (list corpus (first row) case
                        (if (eq corpus :qt4) "qt4-gate.sexp" "xslt40-gate.sexp"))
                  out)))))
    (let ((named (%test-value "+NAMED-BOOKING-CAUSES+"))
          (xslt40-sets (and rows-fn (fboundp rows-fn)
                            (mapcar #'first (funcall rows-fn :xslt40)))))
      (dolist (entry named)
        (dolist (row (%test-value (first entry)))
          (when (and (consp row) (stringp (first row)) (stringp (second row)))
            (push (list (if (member (first row) xslt40-sets :test #'string=) :xslt40 :qt4)
                        (first row) (second row) (first entry))
                  out)))))
    (loop for (set . cases) in (%test-value "*QT3-XQUERY-BAND-BOOKED*")
          do (dolist (case cases) (push (list :qt3 set case "*QT3-XQUERY-BAND-BOOKED*") out)))
    (loop for (set case) in (%test-value "+QT3-MISC-BOOKED+")
          do (push (list :qt3 set case "+QT3-MISC-BOOKED+") out))
    (loop for (set case) in (%test-value "*XSLT30-CEILING-CASES*")
          do (push (list :xslt30 set case "*XSLT30-CEILING-CASES*") out))
    (nreverse out)))

(defun %nt-literal (s)
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across s
          do (case c
               (#\\ (write-string "\\\\" o)) (#\" (write-string "\\\"" o))
               (#\Newline (write-string "\\n" o)) (#\Return (write-string "\\r" o))
               (t (write-char c o))))
    (write-char #\" o)))

(defun project-bookings (&optional (booked (booked-cases)))
  "BOOKED as N-Triples: <case> :bookedIn \"TABLE\" ; :inSet <set>."
  (with-output-to-string (o)
    (loop for (corpus set case table) in booked
          for c = (case-iri corpus set case)
          do (format o "<~a> <~abookedIn> ~a .~%" c +ontology+ (%nt-literal table))
             (format o "<~a> <~ainSet> <~a> .~%" c +ontology+ (set-iri corpus set)))))

;;; ------------------------------------------------------------------
;;; The store

(defun merge-graph (store graph prefix)
  "Add GRAPH's triples to STORE, every blank node relabelled PREFIX+label."
  (let ((renamed (make-hash-table :test 'equal)))
    (flet ((term (x)
             (if (rdf:blank-node-p x)
                 (let ((label (rdf:blank-node-label x)))
                   (or (gethash label renamed)
                       (setf (gethash label renamed)
                             (rdf:make-blank-node :label (concatenate 'string prefix label)))))
                 x)))
      (rdf:do-triples (tr graph)
        (rdf:graph-add store (rdf:make-triple :subject (term (rdf:triple-subject tr))
                                              :predicate (rdf:triple-predicate tr)
                                              :object (term (rdf:triple-object tr)))))))
  store)

(defun merge-ntriples (store text)
  "Add N-Triples TEXT's triples to STORE as they are (the projections'
   blank-node labels are already prefixed apart)."
  (when text
    (rdf:do-triples (tr (rdf:read-ntriples-from-string text))
      (rdf:graph-add store tr)))
  store)

(defun store (&key results catalogues (reltable t) (specs t) citations (bookings t) patterns)
  "One graph: each results FILE in RESULTS (projected, labels prefixed apart),
   the catalogues of the CATALOGUES corpora (T for all four), the reltable,
   the specs (docs/ontology/specs.ttl) — or, with CITATIONS true, the
   citation graph, which carries the specs and every citation edge — the
   booked cases, and with PATTERNS true docs/ontology/patterns.ttl (read with
   its revision base, as docs/ontology/README.md reads it), which the pattern
   and arc queries ask (pattern-instances.rq and three more, docs/ontology/
   queries.rq's Q1, Q3, Q5 and Q7 retired into them by internal record of 2026-12-08, decision
   1794). Returns the rdf:graph."
  (let ((store (rdf:make-graph)))
    (loop for file in results for i from 0
          do (merge-ntriples store (project-results file :bnode (format nil "r~d" i))))
    (dolist (corpus (if (eq catalogues t) (mapcar #'first +catalogues+) catalogues))
      (merge-ntriples store (project-catalogue corpus)))
    (when reltable (merge-ntriples store (project-reltable)))
    (cond (citations
           (unless (find-package "CITATION-GRAPH")
             (asdf:load-system "cl-xml-vocabularies/citation-graph"))
           (merge-graph store (funcall (find-symbol "GRAPH" "CITATION-GRAPH")) "cg"))
          (specs
           (merge-graph store (rdf:read-turtle-from-string
                               (uiop:read-file-string (here "docs/ontology/specs.ttl")))
                        "sp")))
    (when bookings (merge-ntriples store (project-bookings)))
    (when patterns
      ;; the iri system named at run time: this file is loaded as a tool, and
      ;; its other sources do not need it; loaded by the helper, which reloads
      ;; no system already loaded (internal record of 2026-11-28, decision of 2026-11-28)
      (unless (find-package "CL-XML-VOCABULARIES/IRI")
        (unless (find-package "LOAD-WITHOUT-RELOAD")
          (load (here "tools/load-without-reload.lisp")))
        (uiop:symbol-call "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD" "cl-xml-vocabularies/iri"))
      (merge-graph store (rdf:read-turtle-from-string
                          (uiop:read-file-string (here "docs/ontology/patterns.ttl"))
                          :base-iri (concatenate 'string
                                                 (uiop:symbol-call "CL-XML-VOCABULARIES/IRI" "REVISION-BASE")
                                                 "docs/ontology/patterns.ttl"))
                   "pt"))
    store))

;;; ------------------------------------------------------------------
;;; Queries

(defun query-text (name)
  "The text of the named query tools/outcome-graph/queries/NAME.rq."
  (uiop:read-file-string (here (format nil "tools/outcome-graph/queries/~(~a~).rq" name))))

(defun %values-clause (bindings)
  "BINDINGS, ((VAR . IRI) …), as a trailing VALUES clause (SPARQL 1.1 Query
   §10.2.2, the ValuesClause after a query)."
  (format nil "~%VALUES (~{?~a~^ ~}) { (~{<~a>~^ ~}) }~%"
          (mapcar #'car bindings) (mapcar #'cdr bindings)))

(defun query (name-or-text &key graph bindings)
  "Evaluate a named query (a keyword or symbol naming queries/NAME.rq) or
   SPARQL text over GRAPH, BINDINGS appended as VALUES. Returns the
   solutions: a list of alists (VAR . TERM)."
  (let ((text (if (stringp name-or-text) name-or-text (query-text name-or-text))))
    (sparql:evaluate-sparql (if bindings (concatenate 'string text (%values-clause bindings)) text)
                            :graph graph)))

(defun value (solution var)
  "SOLUTION's binding of VAR as Lisp data: an integer literal's integer,
   another literal's lexical form, an IRI's string, NIL when unbound."
  (let ((term (cdr (assoc var solution :test #'string=))))
    (cond ((null term) nil)
          ((rdf:literal-p term)
           (let ((lex (rdf:literal-lexical-form term))
                 (dt (rdf:literal-datatype term)))
             (if (and dt (search "XMLSchema#integer" dt))
                 (parse-integer lex)
                 lex)))
          ((rdf:blank-node-p term) (concatenate 'string "_:" (rdf:blank-node-label term)))
          (t term))))

(defun lower-limit (graph)
  "(values CAUSES CASES): lower-limit.rq over GRAPH."
  (let ((row (first (query :lower-limit :graph graph))))
    (values (or (value row "causes") 0) (or (value row "cases") 0))))

(defun runs (graph)
  "The runs in GRAPH, oldest first: ((IRI KIND COMMIT STARTED) …)."
  (mapcar (lambda (s) (list (value s "run") (value s "kind") (value s "commit") (value s "started")))
          (query "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
                  SELECT ?run ?kind ?commit ?started WHERE {
                    ?run :runKind ?kind ; :started ?started . OPTIONAL { ?run :commit ?commit } }
                  ORDER BY ?started"
                 :graph graph)))
