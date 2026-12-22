;;;; tools/gate-model.lisp — THE GATE'S MODEL (internal record of 2026-12-16 S5): data/gate-model.ttl,
;;;; one RDF graph read by the engine's Turtle reader and queried with its
;;;; SPARQL, holding the landing machine's states and the gate's registries;
;;;; their flat files are VIEWS this writes, and the invariants tying them are
;;;; gm:Constraint resources in the graph — a SPARQL SELECT each, every row a
;;;; violation.
;;;;
;;;;   sbcl --load tools/gate-model.lisp --eval '(gate-model:write-views)'   ; render the views
;;;;   sbcl --load tools/gate-model.lisp --eval '(gate-model:check)'         ; the cells
;;;;
;;;; MIGRATED (the demonstrator): the generated-pages registry. Its view,
;;;; data/generated-pages.sexp, is rendered from the graph byte for byte in the
;;;; layout its readers (tools/generated-pages.lisp, tools/regenerate.lisp,
;;;; tools/process-measure.lisp) always read; a page is added in the graph,
;;;; never in the view. CHECK (the land-fix suite runs it): every constraint
;;;; has no violation; the view on disk is the graph's render; every writer
;;;; named exists; the model's landing states are the chart's, as the engine
;;;; reads data/landing-machine.scxml; and two planted faults are caught (a
;;;; page without a writer, an entry moved).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp" #.(or *compile-file-truename* *load-truename*))))

(handler-bind ((warning #'muffle-warning))
  (load-without-reload:load-without-reload "cl-xml-vocabularies/sparql")
  (load-without-reload:load-without-reload "cl-xml-vocabularies-scxml"))

(defpackage #:gate-model
  (:use #:cl)
  (:local-nicknames (#:rdf #:cl-xml-vocabularies/rdf)
                    (#:sparql #:cl-xml-vocabularies/sparql)
                    (#:scxml #:cl-xml-vocabularies-scxml)
                    (#:core #:cl-xml-vocabularies-scxml/core))
  (:export #:model #:select #:violations #:render-generated-pages #:write-views #:check
           #:+model-path+))

(in-package #:gate-model)

(defparameter *root*
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))
  "The tree this file was loaded from: the model and its views are read and written there.")

(defparameter +model-path+ "data/gate-model.ttl" "The model, from the tree's root.")

(defun model (&key (root *root*) text)
  "The gate's model as an RDF graph: TEXT (Turtle) when given, else ROOT's data/gate-model.ttl."
  (rdf:read-turtle-from-string (or text (uiop:read-file-string (merge-pathnames +model-path+ root)
                                                               :external-format :utf-8))))

(defun select (graph query)
  "QUERY, SPARQL SELECT text, over GRAPH: its rows, each an alist (VAR . STRING),
   a literal as its lexical form and an IRI as its text."
  (loop for solution in (sparql:evaluate-sparql query :graph graph)
        collect (loop for (var . term) in solution
                      collect (cons var (if (rdf:literal-p term)
                                            (rdf:literal-lexical-form term)
                                            (princ-to-string term))))))

(defun violations (graph)
  "Every gm:Constraint of GRAPH run: ((CONSTRAINT ROW ...) ...) for each with
   rows, CONSTRAINT its IRI's local name; NIL when every invariant holds."
  (loop for row in (select graph "PREFIX gm: <urn:cl-xml-vocabularies:gate-model#>
SELECT ?c ?q WHERE { ?c a gm:Constraint ; gm:query ?q } ORDER BY ?c")
        for name = (let ((c (cdr (assoc "c" row :test #'string=))))
                     (subseq c (1+ (or (position #\# c :from-end t) -1))))
        for rows = (select graph (cdr (assoc "q" row :test #'string=)))
        when rows collect (cons (string-right-trim ">" name) rows)))

(defparameter +pages-header+
  ";;;; data/generated-pages.sexp — the generated pages (internal record of 2026-12-08, decision of 2026-12-08;
;;;; docs/contributing/writing-standard.md rules 8 and 9): one entry a page,
;;;;   (:page PATH :writer TOOL :package NAME :render FORM :inputs (PATH ...))
;;;; PAGE is written by TOOL (loaded when NAME is not yet a package); FORM,
;;;; read in CL-USER and evaluated, returns the page's text; INPUTS are the
;;;; tracked data it is rendered from. tools/generated-pages.lisp (the gate
;;;; label `generated-pages') renders each one and compares: a page edited by
;;;; hand fails by name. Add a generated page here when its writer exists.
;;;; Each page ends with a provenance footer naming its writer; an entry may
;;;; say :FOOTER-MISSING REASON for a page whose writer does not emit one yet
;;;; (a mark that only falls: the label fails once the page has its footer).
"
  "The view's header as it was written by hand until internal record of 2026-12-16 (its bytes at aa8301a2f).")

(defparameter +generated-line+
  ";;;; GENERATED from data/gate-model.ttl by tools/gate-model.lisp (internal record of 2026-12-16):
;;;; \"Add a generated page here\" now means there, then (gate-model:write-views).
"
  "What the view says of itself since internal record of 2026-12-16, after the header.")

(defun render-generated-pages (graph &key (generated t))
  "data/generated-pages.sexp's text from GRAPH: the header (and, GENERATED,
   the line that says the file is this view), then one entry a page in its
   gm:order, its inputs in theirs — the layout written by hand until internal record of 2026-12-16."
  (let ((pages (select graph "PREFIX gm: <urn:cl-xml-vocabularies:gate-model#>
SELECT ?p ?path ?writer ?package ?render ?footer WHERE {
  gm:generated-pages gm:entry ?p . ?p a gm:GeneratedPage ; gm:order ?o ; gm:path ?path ;
     gm:writer ?writer ; gm:package ?package ; gm:render ?render .
  OPTIONAL { ?p gm:footerMissing ?footer } } ORDER BY ?o")))
    (with-output-to-string (o)
      (write-string +pages-header+ o)
      (when generated (write-string +generated-line+ o))
      (format o "(~%")
      (dolist (row pages)
        (flet ((v (k) (cdr (assoc k row :test #'string=))))
          (let ((inputs (mapcar (lambda (r) (cdr (assoc "path" r :test #'string=)))
                                (select graph (format nil "PREFIX gm: <urn:cl-xml-vocabularies:gate-model#>
SELECT ?path WHERE { <~a> gm:input ?i . ?i gm:order ?o ; gm:path ?path } ORDER BY ?o"
                                                      (string-trim "<>" (v "p")))))))
            (format o " (:page ~s~%  :writer ~s :package ~s~%  :render ~s~%~@[  :footer-missing ~s~%~]  :inputs (~{~s~^ ~}))~%"
                    (v "path") (v "writer") (v "package") (v "render") (v "footer") inputs))))
      (format o ")~%"))))

(defun write-views (&key (root *root*) (stream *standard-output*))
  "Write the model's views under ROOT (today: data/generated-pages.sexp) when
   they differ from their render; one GATE-MODEL line each, WROTE or SAME. A
   model with a violation writes nothing: GATE-MODEL REFUSED, naming them."
  (let* ((graph (model :root root))
         (bad (violations graph)))
    (when bad
      (format stream "~&GATE-MODEL REFUSED ~{~a~^; ~}~%"
              (mapcar (lambda (v) (format nil "~a: ~{~a~^, ~}" (car v)
                                          (mapcar (lambda (r) (cdr (first r))) (cdr v))))
                      bad))
      (return-from write-views nil))
    (let* ((path (merge-pathnames "data/generated-pages.sexp" root))
           (text (render-generated-pages graph))
           (old (and (probe-file path) (uiop:read-file-string path :external-format :utf-8))))
      (if (equal old text)
          (format stream "~&GATE-MODEL SAME data/generated-pages.sexp~%")
          (progn (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
                   (write-string text o))
                 (format stream "~&GATE-MODEL WROTE data/generated-pages.sexp~%")))
      t)))

(defun check (&key (root *root*) (stream *standard-output*))
  "The model's cells (the land-fix suite runs them): every constraint holds;
   data/generated-pages.sexp is the model's render, byte for byte, and reads
   as the model's pages in their order; every writer exists; the model's
   landing states are the chart's (data/landing-machine.scxml read by the
   engine), final where the chart's is; a planted page without a writer is
   named by its constraint; a planted reorder makes the render differ.
   (values PASS FAIL)."
  (let ((pass 0) (fail 0)
        (root (uiop:ensure-directory-pathname root)))
    (flet ((cell (ok fmt &rest args)
             (if ok (incf pass)
                 (progn (incf fail) (format stream "~&  [gate-model FAIL] ~?~%" fmt args)))))
      (let* ((text (uiop:read-file-string (merge-pathnames +model-path+ root) :external-format :utf-8))
             (graph (model :text text))
             (view (merge-pathnames "data/generated-pages.sexp" root))
             (pages (select graph "PREFIX gm: <urn:cl-xml-vocabularies:gate-model#>
SELECT ?path ?writer WHERE { gm:generated-pages gm:entry ?p . ?p gm:order ?o ; gm:path ?path ; gm:writer ?writer } ORDER BY ?o")))
        (cell (null (violations graph)) "the model's constraints hold: ~s" (violations graph))
        (cell (equal (render-generated-pages graph) (uiop:read-file-string view :external-format :utf-8))
              "data/generated-pages.sexp is the model's render (write it: (gate-model:write-views))")
        (let ((entries (with-open-file (in view :external-format :utf-8)
                         (let ((*read-eval* nil)) (read in)))))
          (cell (equal (mapcar (lambda (e) (getf e :page)) entries)
                       (mapcar (lambda (r) (cdr (assoc "path" r :test #'string=))) pages))
                "the view reads as the model's ~d pages, in order" (length pages)))
        (dolist (r pages)
          (let ((w (cdr (assoc "writer" r :test #'string=))))
            (cell (probe-file (merge-pathnames w root)) "the writer ~a exists" w)))
        ;; the landing states: the model's and the chart's, as the engine reads it
        (let* ((chart (scxml:read-scxml-file (merge-pathnames "data/landing-machine.scxml" root)))
               (chart-states (loop for s in (core:chart-all-states chart)
                                   unless (core:root-state-p s)
                                     collect (list (core:state-id s) (if (core:final-state-p s) "true" "false"))))
               (model-states (mapcar (lambda (r) (list (cdr (assoc "id" r :test #'string=))
                                                       (cdr (assoc "final" r :test #'string=))))
                                     (select graph "PREFIX gm: <urn:cl-xml-vocabularies:gate-model#>
SELECT ?id ?final WHERE { gm:landing gm:state ?s . ?s gm:stateId ?id ; gm:final ?final }"))))
          (cell (equal (sort (copy-list chart-states) #'string< :key #'first)
                       (sort (copy-list model-states) #'string< :key #'first))
                "the model's landing states are the chart's: ~s against ~s" model-states chart-states))
        ;; planted: a page without a writer; a reorder
        (let* ((at (search "gm:writer \"tools/specials-census.lisp\" ;" text))
               (planted (and at (concatenate 'string (subseq text 0 at)
                                             (subseq text (+ at (length "gm:writer \"tools/specials-census.lisp\" ;"))))))
               (bad (and planted (violations (model :text planted)))))
          (cell (equal (mapcar (lambda (r) (cdr (first r))) (cdr (assoc "every-page-has-a-writer" bad :test #'string=)))
                       '("docs/specials-census.md"))
                "a planted page without a writer is named by every-page-has-a-writer: ~s" bad))
        (let* ((a (search "gm:page-decisions-register a gm:GeneratedPage ; gm:order 1 ;" text))
               (b (search "gm:page-specification-choices a gm:GeneratedPage ; gm:order 2 ;" text))
               (planted (and a b
                             (let ((s (copy-seq text)))
                               (let ((one (+ a (length "gm:page-decisions-register a gm:GeneratedPage ; gm:order "))))
                                 (concatenate 'string (subseq s 0 one) "9" (subseq s (1+ one))))))))
          (cell (and planted (search "gm:order 9 ;" planted)
                     (null (violations (model :text planted)))
                     (string/= (render-generated-pages (model :text planted)) (render-generated-pages graph)))
                "a planted reorder (page 1 moved last) is a different render"))))
    (values pass fail)))
