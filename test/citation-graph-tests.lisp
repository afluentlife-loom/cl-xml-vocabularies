;;;; test/citation-graph-tests.lisp — the citation graph built on demand
;;;; from the citation documents (tools/citation-graph.lisp).
;;;;
;;;;   JOIN      the document edges and the line scan's pair up one to one
;;;;             on (file line kind section slug), every field equal but
;;;;             the definition, and every changed definition is a MOVE
;;;;             (another definition, or none) — never the same definition
;;;;             named a second way.
;;;;   GRAPH     what SPARQL counts in the graph equals what the edges
;;;;             say: the citations, each carrier, the file-level ones,
;;;;             the ones whose spec is guessed from the directory. The
;;;;             Turtle emitter, the reader and the query engine all stand
;;;;             between the two, so agreement is not by construction.
;;;;   QUERIES   every named query runs; the section example finds rows.
;;;;   UNCHANGED the line scan's own Turtle carries none of the new
;;;;             properties, so the committed cohesion.ttl is not moved by
;;;;             the clause that emits them.

(defpackage #:citation-graph-tests
  (:use #:cl)
  (:local-nicknames (#:cg #:citation-graph)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion))
  (:export #:check))

(in-package #:citation-graph-tests)

(defparameter +prefix+ "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/> ")

(defun solution-integer (value)
  "A SPARQL integer as the solutions carry it — a term whose printed form
is \"N\"^^<…integer>, however it is quoted: its first run of digits."
  (let* ((s (princ-to-string value))
         (at (position-if #'digit-char-p s)))
    (parse-integer s :start at :junk-allowed t)))

(defun count-of (graph where)
  (let ((rows (cg:query (concatenate 'string +prefix+ "SELECT (COUNT(?c) AS ?n) WHERE { " where " }")
                        :graph graph)))
    (solution-integer (cdr (assoc "n" (first rows) :test #'string=)))))

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let ((pass 0) (fail 0))
    (flet ((note (ok fmt &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args))))
      ;; JOIN
      (destructuring-bind (&key same moved file-level rendering rendering-sample
                                unmatched-new unmatched-old field-diffs field-sample)
          (cg:compare-with-line-scan)
        (note (and (zerop unmatched-new) (zerop unmatched-old))
              "join: every edge pairs with one line-scan edge (~D, ~D unpaired)" unmatched-new unmatched-old)
        (note (zerop field-diffs) "join: every field but the definition agrees~@[; ~S~]" field-sample)
        (note (zerop rendering) "no definition is merely renamed~@[; ~S~]" rendering-sample)
        (format t "~&  definitions: ~D the same, ~D moved to the containing definition, ~D now file-level~%"
                same moved file-level))
      ;; GRAPH ≡ EDGES
      (let* ((edges (cg:edges))
             (gedges (cg:graph-edges edges))
             (graph (cg:graph edges)))
        ;; the graph holds ONE edge per anchor a site cites, its mentions
        ;; counted; every count below is against those edges
        (flet ((edges-where (pred) (count-if pred gedges)))
          (note (= (length gedges) (count-of graph "?c a :Citation"))
                "graph holds one edge per anchor a site cites: ~D (of ~D mentions)"
                (length gedges) (length edges))
          ;; collapsed: as many edges as distinct (site, anchor, claim) keys,
          ;; counted here independently of GRAPH-EDGES
          (let ((keys (remove-duplicates
                       (mapcar (lambda (e) (list (sc:edge-file e) (getf e :site) (getf e :scope)
                                                 (getf e :about) (getf e :placement) (sc:edge-kind e)
                                                 (sc:edge-spec-id e) (sc:edge-spec-key e) (sc:edge-slug e)
                                                 (sc:edge-role e) (sc:edge-title e)
                                                 ;; the cited revision, as GRAPH-EDGES keys it:
                                                 ;; `#id-JNodes' and `@2026-09-15#id-JNodes' are two claims
                                                 (sc:edge-revision e)))
                               edges)
                       :test #'equal)))
            (note (and (= (length keys) (length gedges)) (< (length gedges) (length edges)))
                  "one edge per (site, anchor, claim): ~D keys, ~D edges" (length keys) (length gedges)))
          ;; a claim is NAMED by its title: no titled citation is an ordinal
          (let ((ordinals (count-of graph "?c :linkTitle ?t ; :siteFragment ?f
                                            FILTER (REGEX(?f, \"/[0-9]+$\"))"))
                (titled (count-of graph "?c :linkTitle ?t")))
            (note (and (zerop ordinals) (plusp titled))
                  "titled citations are named by their titles, not ordinals: ~D of ~D ordinal"
                  ordinals titled))
          (let ((rows (cg:query (concatenate 'string +prefix+
                                             "SELECT (SUM(?m) AS ?n) WHERE { ?c :mentions ?m }")
                                :graph graph)))
            (note (= (length edges) (solution-integer (cdr (assoc "n" (first rows) :test #'string=))))
                  "the edges' mentions sum to every citation in the documents: ~D" (length edges)))
          (dolist (carrier '("docstring" "comment" "comment-above" "string"))
            (let ((want (edges-where (lambda (e) (member carrier (getf e :carriers) :test #'equal))))
                  (got (count-of graph (format nil "?c :carrier ~S" carrier))))
              (note (= want got) "carrier ~A: graph ~D, documents ~D" carrier got want)))
          (let ((want (edges-where (lambda (e) (getf e :placement))))
                (got (count-of graph "?c :placement ?p")))
            (note (= want got) "file-level: graph ~D, documents ~D" got want))
          (dolist (scope '("definition" "section" "file"))
            (let ((want (edges-where (lambda (e) (equal (getf e :scope) scope))))
                  (got (count-of graph (format nil "?c :scope ~S" scope))))
              (note (and (= want got) (plusp want)) "scope ~A: graph ~D, documents ~D" scope got want)))
          (let ((want (reduce #'+ gedges :key (lambda (e) (length (getf e :about)))))
                (got (count-of graph "?c :about ?m")))
            (note (and (= want got) (plusp want))
                  "a section citation is about each member: graph ~D, documents ~D" got want))
          (let ((want (edges-where (lambda (e) (and (equal (getf e :attribution) "path")
                                                    (member (sc:edge-kind e) '(:spec-section :grammar-anchor))))))
                (got (+ (count-of graph "?c :attribution \"path\" ; :citationKind \"SPEC-SECTION\"")
                        (count-of graph "?c :attribution \"path\" ; :citationKind \"GRAMMAR-ANCHOR\""))))
            (note (= want got) "spec guessed from the directory: graph ~D, documents ~D" got want)))
        ;; QUERIES
        (dolist (q cg:*queries*)
          (let ((rows (handler-case (cg:query (first q) :graph graph)
                        (error (e) (format nil "~A" e)))))
            (note (and (listp rows) (or (not (eq (first q) :by-section)) rows))
                  "query ~(~A~): ~:[~A~;~:*~D rows~]" (first q)
                  (if (listp rows) (length rows) nil) rows))))
      ;; ONE SENTENCE FROM TWO VERSIONS (internal record of 2026-10-30 S3): one anchor id and
      ;; one title on one definition, cited from F&O 3.1 and from 4.0 —
      ;; the "unchanged in 4.0" case — is two identities in both views,
      ;; neither an ordinal. Until 2026-10-30 the identity omitted the
      ;; document, and the pair was /1 and /2.
      (flet ((lines-with (text needle)
               (remove-if-not (lambda (l) (search needle l))
                              (uiop:split-string text :separator '(#\Newline))))
             (quoted-after (line marker)
               (let ((start (+ (search marker line) (length marker))))
                 (subseq line start (position #\" line :start start))))
             (ordinal-p (fragment)
               (let ((slash (position #\/ fragment :from-end t)))
                 (and slash (< (1+ slash) (length fragment))
                      (every #'digit-char-p (subseq fragment (1+ slash)))))))
        (let* ((pair (mapcar (lambda (key)
                               (sc::make-edge :spec-id "#func-normalize-unicode" :kind :spec-fragment
                                              :file "src/fn/plan-0062-pin.lisp" :function "pin-site"
                                              :package "CL-XML-VOCABULARIES/FN" :declared-spec key
                                              :role "implements" :title "may support normalization forms"))
                             '(:fn-31 :fn-40)))
               (ttl (with-output-to-string (s) (sc::emit-citation-edges s pair)))
               (lb (with-output-to-string (s) (sc::emit-linkbase-xml s pair)))
               (subjects (remove-duplicates (lines-with ttl " a :Citation") :test #'string=))
               (fragments (mapcar (lambda (l) (quoted-after l ":siteFragment \""))
                                  (lines-with ttl ":siteFragment")))
               (sites (remove-if (lambda (l) (search "xlink:role" l)) (lines-with lb "<locator")))
               (site-labels (remove-duplicates (mapcar (lambda (l) (quoted-after l "xlink:label=\"")) sites)
                                               :test #'string=))
               (hrefs (mapcar (lambda (l) (quoted-after l "xlink:href=\"")) sites)))
          (note (and (= 2 (length subjects)) (= 2 (length fragments)) (notany #'ordinal-p fragments))
                "one sentence cited from fn-31 and fn-40: two Turtle subjects, no ordinal~@[; ~S~]"
                (and (notevery (complement #'ordinal-p) fragments) fragments))
          (note (and (= 2 (length site-labels)) (= 2 (length hrefs)) (notany #'ordinal-p hrefs))
                "one sentence cited from fn-31 and fn-40: two linkbase sites, no ordinal~@[; ~S~]"
                (and (notevery (complement #'ordinal-p) hrefs) hrefs))))
      ;; RETIRED: the four committed projections stay gone, and each can
      ;; still be had as an untracked view
      (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
             (tracked (uiop:run-program (list* "git" "-C" (namestring root) "ls-files" "--"
                                               cg::+retired+)
                                        :output :lines :ignore-error-status t)))
        (note (null tracked) "retired artefacts are not tracked~@[; TRACKED ~{~A~^ ~}~]" tracked))
      (uiop:with-temporary-file (:pathname tmp)
        (let* ((dir (uiop:ensure-directory-pathname (format nil "~A.d" (namestring tmp))))
               (written (cg:write-views :directory dir))
               (ttl (uiop:read-file-string (first written))))
          (note (and (= 4 (length written))
                     (every (lambda (p) (plusp (with-open-file (s p) (file-length s)))) written))
                "write-views renders the four views~@[ (~{~A~^ ~})~]"
                (mapcar #'file-namestring written))
          (note (= (count-of (cl-xml-vocabularies/rdf:read-turtle-from-string ttl) "?c a :Citation")
                   (length (cg:graph-edges)))
                "the cohesion.ttl view reads back to every citation")
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))
      ;; UNCHANGED
      (let ((ttl (with-output-to-string (s) (sc::emit-cohesion-ttl s (sc:build-index)))))
        (note (notany (lambda (p) (search p ttl)) '(":inSite" ":carrier" ":placement" ":attribution"))
              "the line scan's Turtle carries none of the new properties")))
    (format t "~&  citation graph: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
