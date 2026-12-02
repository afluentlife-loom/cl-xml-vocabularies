;;;; tools/citation-graph.lisp — the spec-citation graph, built on demand
;;;; FROM THE CITATION DOCUMENTS.
;;;;
;;;; WHY (narrative citation-graph-on-edit-2026-10). docs/ontology/
;;;; cohesion.ttl is a batch rebuild, committed, and inspected at the gate
;;;; for staleness — three gates red on that inspection alone in one day,
;;;; the last on a merge where each branch had regenerated for itself. The
;;;; graph here is a pure function of the source: each file's citation
;;;; document (tools/citation-document.lisp, valid against
;;;; tools/citation/citations.rnc) is read back into edges, spec-cohesion's
;;;; own emitter writes them as Turtle, and this engine's RDF store holds
;;;; them for SPARQL. Nothing is stored; the whole tree builds in seconds.
;;;;
;;;; WHAT CHANGES against the line-scanned graph: a citation's definition
;;;; is the one CONTAINING it (the document's site), not the last defun
;;;; line above it — 173 citations move, every one to the definition that
;;;; holds it. A definition that is not a function-like definer
;;;; (define-sa-rule, define-parser, …) is named by its revision-URI
;;;; pointer. And four facts the line scan never had: :inSite, :carrier,
;;;; :placement, :attribution.
;;;;
;;;;   (citation-graph:graph)                      ; an rdf:graph
;;;;   (citation-graph:query "SELECT …")           ; solutions
;;;;   (citation-graph:query :unattached)          ; a named query

(defpackage #:citation-graph
  (:use #:cl)
  (:local-nicknames (#:cd #:citation-document)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:ev #:cl-xml-vocabularies/eval)
                    (#:rdf #:cl-xml-vocabularies/rdf)
                    (#:sparql #:cl-xml-vocabularies/sparql)
                    (#:iri #:cl-xml-vocabularies/iri)
                    (#:ref #:cl-xml-vocabularies/reference))
  (:export #:document-edges #:edges #:graph-edges #:turtle #:graph #:query #:*queries*
           #:write-views #:compare-with-line-scan))

(in-package #:citation-graph)

(named-readtables:in-readtable :references)

;;; ── a document back into edges ─────────────────────────────────────

(defparameter +fields+
  '("pointer" "head" "name" "kind" "ref" "declared-spec" "document" "section"
    "role" "title" "slug" "carrier" "placement" "attribution" "package" "line"
    "file" "scope" "members" "spec" "revision")
  "What is read from each cite (and its site): the order of the XPath below.")

(defparameter +cite-xpath+
  (format nil "let $sep := codepoints-to-string(57344) return
   //Q{~A}cite ! string-join((string(../@pointer), string(../@head),
     string(../@name), string(@kind), string(@ref), string(@declared-spec),
     string(@document), string(@section), string(@role), string(@title),
     string(@slug), string(@carrier), string(@placement), string(@attribution),
     string(@package), string(@line), string(/*/@file),
     local-name(..), string-join(../Q{~A}member/@pointer, codepoints-to-string(57345)),
     string(@spec), (@revision ! concat('@', .), '')[1]),
   $sep)"
          cd::+namespace+ cd::+namespace+))

(defparameter +function-like+
  '("defun" "defmacro" "defgeneric" "defmethod" "defvar" "defparameter"
    "defconstant" "defstruct" "define-record" "defclass" "deftype" "define-condition")
  "Definers whose NAME is what :fromFunction has always carried. Any other
site is named by its pointer, which is its identity.")

(defun nonempty (s) (and s (plusp (length s)) s))

(defun keywordize (s) (and (nonempty s) (intern (string-upcase s) :keyword)))

(defun document-edges (document)
  "The edges of DOCUMENT (a citation document's text, or its parsed node):
spec-cohesion edge plists, with the definition taken from the site that
contains each citation, plus :site :carrier :placement :attribution."
  (let* ((doc (if (stringp document) (dom:parse-xml document) document))
         (rows (ev:evaluate-xpath +cite-xpath+
                                  :environment (ev:make-environment :context-item doc)))
         ;; U+E000 / U+E001, private use: valid XML characters no attribute holds
         (sep (string (code-char #xE000)))
         (member-sep (string (code-char #xE001))))
    (mapcar
     (lambda (row)
       (destructuring-bind (pointer head name kind ref declared document section role title
                            slug carrier placement attribution package line file
                            scope members spec revision)
           (uiop:split-string row :separator sep)
         ;; a SECTION's citation is about each member, not the first: no
         ;; single definition, so no :function — its :about lists them
         (let ((function (cond ((not (nonempty pointer)) nil)
                               ((string= scope "section") nil)
                               ((and (member head +function-like+ :test #'string=)
                                     (nonempty name))
                                name)
                               (t pointer))))
           (append
            (sc::make-edge :spec-id ref :kind (keywordize kind) :file file
                          :line (parse-integer line) :function function
                          :package (nonempty package)
                          :declared-spec (keywordize declared)
                          :document (nonempty document) :section (nonempty section)
                          :role (nonempty role) :title (nonempty title)
                          :slug (nonempty slug)
                          ;; the XPath writes a revision as `@REV' and none as
                          ;; "", so a revision written EMPTY (which the checks
                          ;; refuse) stays apart from no revision at all
                          :revision (and (nonempty revision) (subseq revision 1)))
            ;; a spec a SECTION or FILE declares: SC:EDGE-SPEC-KEY believes it
            ;; before the directory
            (when (member attribution '("section" "file") :test #'string=)
              (list :inherited-spec (keywordize spec)))
            (list :site (and (string= scope "site") (nonempty pointer))
                  :carrier (nonempty carrier)
                  :placement (nonempty placement) :attribution (nonempty attribution)
                  :scope (cond ((string= scope "site") "definition")
                               ((string= scope "section") "section")
                               ((string= scope "file-scope") "file"))
                  :about (and (nonempty members)
                              (uiop:split-string members :separator member-sep)))))))
     (if (listp rows) rows (list rows)))))

(defparameter +section-skeleton+
  #R"tools/derived-tables.lisp#function(derived-tables::markdown-section-skeleton)"
  "The producer of a markdown document's numbered-heading skeleton — the
   one doc-sections: serves and the reltable's doc-section targets read —
   as a REFERENCE (tools/reference.lisp): its file is what DOCUMENT-ANCHORS
   loads (derived-tables is no system) and its symbol what it calls. Until
   2026-10-04 these were two strings, a path and a FIND-SYMBOL name, which a
   rename would have broken at the first doc-section citation of a run;
   now loading this file checks the definition is still there.")

(defun document-anchors ()
  "A function (DOCUMENT SECTION) → (values DOCUMENT-IRI SECTION-IRI) for a
   :doc-section citation, by the rule reltable-complete's doc-section
   targets use, so the two meet by IRI equality: a document present in the
   tree is its iri:file-iri; a numbered markdown heading whose first token
   is SECTION (its `§' trimmed) is that IRI plus `#' and the heading's slug,
   read from +SECTION-SKELETON+ (derived-tables' skeleton) — the producer
   doc-sections: serves, one slug rule. A document not in the tree (a
   memory-dir design_*.md) has neither. One skeleton per document per call."
  (unless (ref:reference-symbol +section-skeleton+)
    (load (ref:reference-pathname +section-skeleton+)))
  (let ((skeletons (make-hash-table :test 'equal))
        (skeleton (fdefinition (ref:reference-symbol +section-skeleton+))))
    (flet ((xp (expr node)
             (ev:evaluate-xpath expr :environment (ev:make-environment :context-item node))))
      (lambda (document section)
        (when (and document (sc:document-present-p document))
          (let* ((file (iri:file-iri document))
                 (number (string-trim (list (code-char #x00A7) #\Space) (or section "")))
                 (headings
                   (multiple-value-bind (v found) (gethash document skeletons)
                     (if found
                         v
                         (setf (gethash document skeletons)
                               (and (search ".md" document :from-end t)
                                    (let ((doc (dom:parse-xml
                                                (coerce (funcall skeleton (merge-pathnames document (sc::project-root)))
                                                        '(simple-array character (*))))))
                                      (mapcar (lambda (s)
                                                (cons (princ-to-string (xp "substring-before(normalize-space(*[1]), ' ')" s))
                                                      (princ-to-string (xp "string(@id)" s))))
                                              (let ((v (xp "//*:section" doc))) (if (listp v) v (list v))))))))))
                 (slug (cdr (assoc number headings :test #'equal))))
            (values file (and slug (concatenate 'string file "#" (iri:encode slug))))))))))

(defun edges ()
  "Every citation in the tree, from each source file's citation document.
   A site's pointer is CANONICAL — each package qualifier expanded to the
   package's name in its file's scope — as the reltable writes it. The
   citation document writes it as the source does, nicknames and all
   (`method(nav::%sink-copy …)'), and minting from that gave a different IRI
   for the same definition: measured 2026-10-04, 129 of the 135
   :inDefinition IRIs the reltable could not match (narrative
   iri-minting-2026-10).
   ONE rev-uri:canonicaliser per call: it holds the working tree for its
   lifetime and owns the memos — one scan per file, one package index per
   SCOPE — that this function used to keep through rev-uri internals.
   Canonicalising per pointer had cost 26.4 s against the graph's 1.4 s."
  (let ((canonical (rev-uri:canonicaliser "cl-xml-vocabularies" :worktree))
        (anchors (document-anchors)))
    (loop for (abs . rel) in (sc::walk-source-files)
          nconc (mapcar (lambda (e)
                          (let ((site (getf e :site)))
                            (when site
                              (setf (getf e :site) (funcall canonical rel site)))
                            ;; a project document and its section as IRIs —
                            ;; reltable-complete's doc-section targets
                            (when (eq (sc:edge-kind e) :doc-section)
                              ;; the spec-id is `DOCUMENT §N' (SC::DOC-SECTION-SPEC-ID)
                              (multiple-value-bind (file section)
                                  (let ((id (sc:edge-spec-id e)))
                                    (funcall anchors (sc:edge-document e)
                                             (subseq id (1+ (or (position #\Space id :from-end t) -1)))))
                                (when file (setf (getf e :document-iri) file))
                                (when section (setf (getf e :section-iri) section))))
                            e))
                        (document-edges (cd:citation-document abs rel))))))

(defun graph-edges (&optional (edges (edges)))
  "EDGES as the graph's edges: a definition (or section, or the file)
citing one anchor is ONE edge, however many times its prose mentions it —
:MENTIONS counts them and :CARRIERS lists where they sit. Two mentions
making different claims (role, title) or told apart by slugs stay two.
David, 2026-10-02: \"one edge, mentions counted\"; until then every
repeat needed a slug, for the committed TTL's per-mention identity."
  (let ((table (make-hash-table :test 'equal))
        (order '()))
    (dolist (e edges)
      (let ((key (list (sc:edge-file e) (getf e :site) (getf e :scope) (getf e :about)
                       (getf e :placement) (sc:edge-kind e) (sc:edge-spec-id e)
                       (sc:edge-spec-key e) (sc:edge-slug e) (sc:edge-role e) (sc:edge-title e)
                       (sc:edge-revision e))))
        (let ((seen (gethash key table)))
          (if seen
              (progn (incf (getf (cdr seen) :mentions))
                     (pushnew (getf e :carrier) (getf (cdr seen) :carriers) :test #'equal))
              (let ((cell (list e :mentions 1 :carriers (list (getf e :carrier)))))
                (setf (gethash key table) cell)
                (push cell order))))))
    (mapcar (lambda (cell)
              (append (list :mentions (getf (cdr cell) :mentions)
                            :carriers (reverse (getf (cdr cell) :carriers)))
                      (car cell)))
            (nreverse order))))

;;; ── the graph ──────────────────────────────────────────────────────

(defparameter +tbox+
  "@prefix : <https://afluentlife.com/cl-xml-vocabularies/ontology/> .
@prefix rdf:  <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
:inSite a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"The definition holding the citation, by its revision-URI pointer.\" .
:carrier a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"docstring, comment, comment-above or string.\" .
:placement a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"For a citation outside every definition: header or detached.\" .
:attribution a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"Why its spec is believed: declared, document, path or none.\" .
:scope a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"What the citation is about: one definition, a section (a ;;; heading and the forms under it) or the file (a ;;;; comment).\" .
:mentions a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"How many times the citing prose mentions this anchor — one edge, its mentions counted.\" .
:about a rdf:Property ; rdfs:domain :Citation ;
    rdfs:comment \"For a section citation: each definition under the heading, by its revision-URI pointer.\" .
")

(defun turtle (&optional (edges (edges)))
  "The graph as Turtle: the specs and their sections, the citations — one
edge per anchor a definition cites (GRAPH-EDGES), its mentions counted."
  (with-output-to-string (s)
    (sc::emit-specs-ttl s)
    (sc::emit-cohesion-ttl s (graph-edges edges))
    (write-string +tbox+ s)))

(defun graph (&optional (edges (edges)))
  (rdf:read-turtle-from-string (turtle edges)))

;;; ── queries ────────────────────────────────────────────────────────

(defparameter *queries*
  '((:by-section
     "Every citation of a section, with its site — SPARQL 1.1 Query §17.3,
the example docs/ontology/queries.rq has carried since the graph was
first prototyped (its Q6, then by line)."
     "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
      SELECT ?file ?site ?carrier WHERE {
        ?c :citesSpecSection ?s ; :fromFile ?file ; :carrier ?carrier .
        OPTIONAL { ?c :inSite ?site }
        FILTER (STRENDS(STR(?s), \"-17-3\"))
      } ORDER BY ?file ?site")
    (:unattached
     "The repair worklist: citations outside every definition, by file."
     "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
      SELECT ?file (COUNT(?c) AS ?n) WHERE {
        ?c :placement ?p ; :fromFile ?file .
      } GROUP BY ?file ORDER BY DESC(?n) ?file")
    (:guessed-spec
     "Section citations whose spec comes from the directory alone, by file."
     "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
      SELECT ?file (COUNT(?c) AS ?n) WHERE {
        ?c :attribution \"path\" ; :citationKind \"SPEC-SECTION\" ; :fromFile ?file .
      } GROUP BY ?file ORDER BY DESC(?n) ?file")
    (:by-carrier
     "How many citations each carrier holds."
     "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
      SELECT ?carrier (COUNT(?c) AS ?n) WHERE { ?c :carrier ?carrier }
      GROUP BY ?carrier ORDER BY DESC(?n)"))
  "Named queries: (name description sparql).")

(defun query (q &key (graph (graph)))
  "Q — SPARQL text, or the name of one of *QUERIES* — over GRAPH."
  (let ((text (if (keywordp q)
                  (or (third (assoc q *queries*)) (error "No query named ~S" q))
                  q)))
    (sparql:evaluate-sparql text :graph graph)))

(defparameter +retired+
  '("docs/ontology/cohesion.ttl" "docs/ontology/citation-linkbase.xml"
    "docs/ontology/audit-report.md" "docs/spec-coverage.md")
  "The projections of the citation index that were COMMITTED until
2026-10-02 and inspected at the gate for staleness. WRITE-VIEWS renders
each, from the documents, into the untracked views directory; the gate
asserts none is tracked again.")

(defun write-views (&key (directory (merge-pathnames sc::*views-directory* (sc::project-root)))
                         (edges (edges)))
  "Render the four citation views from EDGES (the documents' by default)
into DIRECTORY — cohesion.ttl, citation-linkbase.xml, spec-coverage.md,
audit-report.md — for a reader who wants files. Never tracked. Returns
the pathnames written."
  (flet ((out (name fn)
           (let ((path (merge-pathnames name directory)))
             (ensure-directories-exist path)
             (with-open-file (s path :direction :output :if-exists :supersede
                                     :if-does-not-exist :create :external-format :utf-8)
               (funcall fn s))
             path)))
    (list (out "cohesion.ttl" (lambda (s) (sc::emit-cohesion-ttl s (graph-edges edges))
                                (write-string +tbox+ s)))
          (out "citation-linkbase.xml" (lambda (s) (sc::emit-linkbase-xml s (graph-edges edges))))
          (out "spec-coverage.md" (lambda (s) (sc::emit-coverage-stream s edges)))
          (out "audit-report.md"
               (lambda (s)
                 (let ((facts (sc::scan-patterns-ttl)))
                   (sc::write-audit-report s (sc::run-all-audits facts edges) facts edges)))))))

;;; ── against the line-scanned graph ─────────────────────────────────

(defun edge-key (e)
  (list (sc:edge-file e) (sc:edge-line e) (sc:edge-kind e) (sc:edge-spec-id e)
        (sc:edge-slug e)))

(defun compare-with-line-scan ()
  "Join the document edges with BUILD-INDEX's on (file line kind section
slug), in order. Every field must agree except the definition; a
definition that differs is classed as RENDERING (the same definition
named two ways) or MOVED (another definition). Returns a plist."
  (let ((old (make-hash-table :test 'equal))
        (unmatched '()) (field-diffs '()) (same 0) (rendering '()) (moved 0) (file-level 0))
    (dolist (e (sc:build-index)) (push e (gethash (edge-key e) old)))
    (maphash (lambda (k v) (setf (gethash k old) (nreverse v))) old)
    (dolist (e (edges))
      (let ((o (pop (gethash (edge-key e) old))))
        (cond
          ((null o) (push (edge-key e) unmatched))
          (t
           (dolist (field '(:declared-spec :document :section :role :title :package))
             (unless (equal (getf o field) (getf e field))
               (push (list field (edge-key e) (getf o field) (getf e field)) field-diffs)))
           (let ((of (sc:edge-qualified-function o)) (nf (sc:edge-qualified-function e)))
             (cond ((equal of nf) (incf same))
                   ((null (getf e :site))
                    ;; outside every definition: the line scan credited
                    ;; it to whatever defun came before
                    (incf file-level))
                   ((cd::same-definition-p (sc:edge-function o) (getf e :site))
                    (push (list (sc:edge-file e) of nf) rendering))
                   (t (incf moved))))))))
    (let ((left 0)) (maphash (lambda (k v) (declare (ignore k)) (incf left (length v))) old)
      (list :same same :moved moved :file-level file-level :rendering (length rendering)
            :rendering-sample (subseq rendering 0 (min 6 (length rendering)))
            :unmatched-new (length unmatched) :unmatched-old left
            :field-diffs (length field-diffs)
            :field-sample (subseq field-diffs 0 (min 6 (length field-diffs)))))))
