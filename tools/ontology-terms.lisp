;;;; tools/ontology-terms.lisp — every term an emitter writes is defined,
;;;; once, in the ontology (internal record of 2026-12-02, decision of 2026-12-02; internal record of 2026-12-02 F6, R5).
;;;;
;;;; THE FINDING THIS ANSWERS. internal record of 2026-12-02's census: the citation roles were
;;;; defined only as a Lisp list and a RELAX NG choice; :citesSectionNumber,
;;;; :inDefinition, :inFile and :shortName were written by emitters and
;;;; defined nowhere; the literate server's arcroles and the reltable's were
;;;; URNs with no definition. A term used and undefined is a claim with no
;;;; meaning on record — the hallucination the durable links are meant to
;;;; resist, inside the vocabulary that carries them.
;;;;
;;;; THE RULE. The ontology is the TBox of the two generated files
;;;; ontology-freshness already reads and regenerates,
;;;; docs/ontology/specs.ttl (spec-cohesion's *LINK-VOCABULARY*, rendered by
;;;; EMIT-SPECS-TTL) and docs/ontology/anchors.ttl (its stylesheet's). A
;;;; TERM is an IRI in the project's namespaces (+NAMESPACES+) that an
;;;; emitter writes as a predicate, as a class (an rdf:type, rdfs:domain,
;;;; rdfs:range, rdfs:subClassOf or rdfs:subPropertyOf object), or as an
;;;; XLink role or arcrole. Each must be defined (an rdf:type of a property
;;;; or a class) in exactly one of the two files, with an rdfs:comment and
;;;; the :emittedBy that names its emitter.
;;;;
;;;; WHAT IS READ, AND WHY THAT IS EVERY EMITTER. The terms are taken from
;;;; what the emitters WRITE, rendered here (SOURCES): specs.ttl and the
;;;; citation index's Turtle and linkbase (spec-cohesion), the citation
;;;; graph's Turtle (tools/citation-graph.lisp), the spec-links rows'
;;;; Turtle (tools/spec-links.lisp), anchors.ttl and data/reltable.xml (the
;;;; tracked outputs, each held to its generator by its own suite). An XLink
;;;; emitter can write a term its present output happens not to (the
;;;; reltable's `declines', with no declined capability today), so the two
;;;; XLink emitters DECLARE their vocabularies and refuse to write a term
;;;; outside them: the reltable's +TERMS+, the literate server's
;;;; +ARCROLES+ and +ROLES+, and the citation roles' +FRAGMENT-ROLES+ — read
;;;; here as data, the literate server's from its source text, since that
;;;; system needs the web stack to load.
;;;;
;;;; NOT A TERM: urn:x-cl-xml-vocabularies:spec:KEY, the linkbase's locator
;;;; role naming a cited document — an identity, as a :Spec instance is, not
;;;; a kind of link; and every IRI an emitter writes as a subject or an
;;;; object other than the five above (instances, files, anchors).

(defpackage #:ontology-terms
  (:use #:cl)
  (:export #:sources #:emitted-terms #:defined-terms #:problems #:written-form
           #:+namespaces+ #:+ontology-files+ #:*citation-turtle*))

(in-package #:ontology-terms)

(defun sym (name package)
  "NAME in PACKAGE, or NIL — every engine and tool call goes through this,
   so the file loads cold."
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun call (name package &rest args)
  (apply (or (sym name package) (error "ontology-terms: ~A::~A is not loaded" package name)) args))

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defparameter +ontology+ "https://afluentlife.com/cl-xml-vocabularies/ontology/"
  "The ontology's `:' — spec-cohesion's +ONTOLOGY-BASE+.")

(defparameter +namespaces+
  (list +ontology+ "urn:cl-xml-vocabularies:" "urn:x-cl-xml-vocabularies:role:")
  "The project's term namespaces: the ontology's, the XLink emitters'
   URNs (the reltable's, the literate server's) and the citation roles'
   arcroles. Not urn:x-cl-xml-vocabularies:spec: (a document's identity).")

(defparameter +ontology-files+ '("docs/ontology/specs.ttl" "docs/ontology/anchors.ttl")
  "Where a term is defined: the two generated files ontology-freshness
   regenerates and compares.")

(defun triples (text)
  "TEXT's Turtle as a list of (S P O): IRIs as strings, any other term (a
   literal, a blank node) as itself. Read with the project's own Turtle
   reader, never by matching text: a TBox line that declares a property
   is not a use of it."
  (let ((rdf "CL-XML-VOCABULARIES/RDF"))
    (loop for tr in (call "GRAPH-TRIPLES" rdf (call "READ-TURTLE-FROM-STRING" rdf text))
          collect (list (call "TRIPLE-SUBJECT" rdf tr) (call "TRIPLE-PREDICATE" rdf tr)
                        (call "TRIPLE-OBJECT" rdf tr)))))

(defparameter +rdf+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

(defparameter +rdfs+ "http://www.w3.org/2000/01/rdf-schema#")

(defun term-p (x)
  "Is X an IRI in one of the project's term namespaces?"
  (and (stringp x) (some (lambda (ns) (eql 0 (search ns x))) +namespaces+)))

(defun turtle-terms (text)
  "The terms TEXT's triples use: each predicate, and each object of
   rdf:type, rdfs:domain, rdfs:range, rdfs:subClassOf and
   rdfs:subPropertyOf, in the project's namespaces."
  (let ((class-places (list (concatenate 'string +rdf+ "type")
                            (concatenate 'string +rdfs+ "domain")
                            (concatenate 'string +rdfs+ "range")
                            (concatenate 'string +rdfs+ "subClassOf")
                            (concatenate 'string +rdfs+ "subPropertyOf")))
        (out '()))
    (loop for (nil p o) in (triples text)
          do (when (term-p p) (pushnew p out :test #'string=))
             (when (and (term-p o) (member p class-places :test #'string=))
               (pushnew o out :test #'string=)))
    out))

(defun xlink-terms (text)
  "The xlink:role and xlink:arcrole values TEXT (an XLink linkbase's
   markup) carries, in the project's namespaces."
  (let ((out '()))
    (dolist (attribute '("xlink:role=" "xlink:arcrole=") out)
      (loop with from = 0
            for at = (search attribute text :start2 from)
            while at
            do (let* ((q (+ at (length attribute)))
                      (end (and (< q (length text)) (position (char text q) text :start (1+ q))))
                      (value (and end (subseq text (1+ q) end))))
                 (when (term-p value) (pushnew value out :test #'string=))
                 (setf from (or end (1+ at))))))))

(defun read-declared (rel name)
  "The value of the top-level (defparameter NAME …) in the file REL, read
   as data without loading the file (its system may need what this image
   lacks) — a quoted list's elements. NIL when the file or the form is not
   there."
  (let* ((path (merge-pathnames rel (root)))
         (text (and (probe-file path) (uiop:read-file-string path :external-format :utf-8)))
         (head (format nil "(defparameter ~A" name))
         (at (and text (search head text :test #'char-equal))))
    (when at
      (let* ((*read-eval* nil)
             (scratch (or (find-package "ONTOLOGY-TERMS-SCRATCH")
                          (make-package "ONTOLOGY-TERMS-SCRATCH" :use '())))
             (*package* scratch)
             (form (read-from-string text t nil :start at))
             (value (third form)))
        (if (and (consp value) (string= (symbol-name (first value)) "QUOTE"))
            (second value)
            value)))))

(defun file-text (rel)
  (uiop:read-file-string (merge-pathnames rel (root)) :external-format :utf-8))

(defun declared (rel name namespace)
  "The vocabulary the XLink emitter REL declares as NAME, as IRIs under
   NAMESPACE. An error when it declares none — EMITTED-TERMS books it a
   problem, never a skip: an emitter whose terms cannot be enumerated is
   one whose terms cannot be held."
  (let ((terms (read-declared rel name)))
    (if terms
        (mapcar (lambda (term) (concatenate 'string namespace term)) terms)
        (error "~A declares no ~A, so the terms it writes cannot be enumerated" rel name))))

(defun term-char-p (c) (or (alphanumericp c) (char= c #\-)))

(defun marked-terms (text marker)
  "The term names TEXT writes after each MARKER — the namespace an emitter
   writes its terms under, or the variable or format directive that stands
   for it: a run of name characters (`supersedes'); a format conditional's
   alternatives, `~:[adds~;follows~]'; or, after `{', every single-quoted
   literal inside the braced expression (an XSLT attribute value template,
   `{if (…) then 'source-file' else 'definition'}')."
  (let ((out '()) (n (length text)))
    (loop with from = 0
          for at = (search marker text :start2 from)
          while at
          do (let ((i (+ at (length marker))))
               (cond
                 ((and (< (+ i 3) n) (string= "~:[" text :start2 i :end2 (+ i 3)))
                  (let ((end (search "~]" text :start2 i)))
                    (dolist (alt (uiop:split-string (subseq text (+ i 3) end) :separator '(#\~)))
                      (let ((name (string-left-trim ";" alt)))
                        (when (plusp (length name)) (pushnew name out :test #'string=))))))
                 ((and (< i n) (char= (char text i) #\{))
                  (let ((end (position #\} text :start i)))
                    (loop with j = i
                          for q = (position #\' text :start j :end end)
                          while q
                          do (let ((e (position #\' text :start (1+ q) :end end)))
                               (pushnew (subseq text (1+ q) e) out :test #'string=)
                               (setf j (1+ e))))))
                 (t
                  (let ((end (or (position-if-not #'term-char-p text :start i) n)))
                    (when (> end i) (pushnew (subseq text i end) out :test #'string=)))))
               (setf from (1+ at))))
    out))

(defun second-literal-terms (text head)
  "The single-quoted literal each call HEAD (`f:triple(') in TEXT takes as
   its SECOND argument — an XSLT function that writes the ontology's
   namespace before it: the first argument is skipped to its top-level
   comma, quotes and parentheses balanced."
  (let ((out '()) (n (length text)))
    (loop with from = 0
          for at = (search head text :start2 from)
          while at
          do (let ((i (+ at (length head))) (depth 0) (quote nil))
               (loop while (< i n)
                     do (let ((c (char text i)))
                          (cond (quote (when (char= c quote) (setf quote nil)))
                                ((member c '(#\' #\")) (setf quote c))
                                ((char= c #\() (incf depth))
                                ((char= c #\)) (if (zerop depth) (return) (decf depth)))
                                ((and (char= c #\,) (zerop depth)) (return))))
                        (incf i))
               (let ((j (and (< i n) (char= (char text i) #\,)
                             (position #\Space text :start (1+ i) :test-not #'char=))))
                 (when (and j (char= (char text j) #\'))
                   (let ((e (position #\' text :start (1+ j))))
                     (pushnew (subseq text (1+ j) e) out :test #'string=))))
               (setf from (1+ at))))
    out))

(defun from-text (rel marker namespace)
  "The terms the emitter REL writes after MARKER (MARKED-TERMS), as IRIs
   under NAMESPACE. An error when it writes none: a marker that no longer
   matches is a census that stopped seeing, not an emitter with nothing to
   say."
  (or (mapcar (lambda (name) (concatenate 'string namespace name))
              (marked-terms (file-text rel) marker))
      (error "~A writes no term after ~S: the census no longer reads it" rel marker)))

(defvar *citation-turtle* nil
  "The citation graph's Turtle as SOURCES last rendered it (CITATION-GRAPH:TURTLE,
   the whole graph: specs.ttl's part and every edge), or NIL. Kept so that
   ontology-freshness's inference-lint-citation-graph cell lints the graph
   terms-defined already built, instead of reading every citation document a
   second time (internal record of 2026-12-08, decision of 2026-12-08: the build is ~8 s, the render read
   back and linted ~1 s). The cell takes it and sets it back to NIL.")

(defun sources ()
  "The emitters, as (LABEL EMITTER THUNK). THUNK answers the terms that
   emitter writes (a list of IRIs, with (:PROBLEM WHY) for an emitter whose
   terms cannot be enumerated), or a string: why it cannot be read in this
   image, a skip naming it."
  (let ((sc "CL-XML-VOCABULARIES/SPEC-COHESION") (index nil))
    (labels ((render (name &rest args)
               (with-output-to-string (s) (apply #'call name sc s args)))
             (index () (or index (setf index (call "BUILD-INDEX" sc)))))
      (list
       (list "specs.ttl" "src/spec-cohesion/ontology.lisp EMIT-SPECS-TTL"
             (lambda () (turtle-terms (render "EMIT-SPECS-TTL"))))
       (list "anchors.ttl" "tools/spec-anchor-graph-ttl.xsl"
             (lambda () (turtle-terms (file-text "docs/ontology/anchors.ttl"))))
       (list "the citation index's Turtle" "src/spec-cohesion/ontology.lisp EMIT-COHESION-TTL"
             (lambda () (turtle-terms (render "EMIT-COHESION-TTL" (index)))))
       (list "the citation index's linkbase" "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML"
             (lambda ()
               (union (xlink-terms (render "EMIT-LINKBASE-XML" (index)))
                      (mapcar (lambda (role) (concatenate 'string "urn:x-cl-xml-vocabularies:role:" role))
                              (symbol-value (sym "+FRAGMENT-ROLES+" sc)))
                      :test #'equal)))
       (list "the citation graph's Turtle" "tools/citation-graph.lisp TURTLE"
             (lambda ()
               (if (sym "TURTLE" "CITATION-GRAPH")
                   ;; kept for the citation graph's inference lint, which
                   ;; reads this render rather than build the graph again
                   (turtle-terms (setf *citation-turtle* (call "TURTLE" "CITATION-GRAPH")))
                   "cl-xml-vocabularies/citation-graph is not loaded")))
       (list "the spec-links rows' Turtle" "tools/spec-links.lisp TURTLE"
             (lambda ()
               (if (sym "TURTLE" "SPEC-LINKS")
                   (turtle-terms (call "TURTLE" "SPEC-LINKS"))
                   "tools/spec-links.lisp is not loaded")))
       (list "the spec geometry's Turtle" "tools/spec-geometry.lisp TRIPLES"
             (lambda ()
               (if (sym "TRIPLES" "SPEC-GEOMETRY")
                   (turtle-terms (call "TRIPLES" "SPEC-GEOMETRY"))
                   "tools/spec-geometry.lisp is not loaded")))
       (list "the reltable" "tools/reltable.lisp RENDER"
             (lambda ()
               (union (xlink-terms (file-text "data/reltable.xml"))
                      (declared "tools/reltable.lisp" "+terms+" "urn:cl-xml-vocabularies:reltable:")
                      :test #'equal)))
       (list "the literate server's linkbase" "tools/literate-server.lisp LINKBASE"
             (lambda ()
               (append (declared "tools/literate-server.lisp" "+arcroles+"
                                 "urn:cl-xml-vocabularies:literate-server:")
                       (declared "tools/literate-server.lisp" "+roles+"
                                 "urn:cl-xml-vocabularies:literate-server:"))))
       ;; emitters whose output needs what no gate image holds (a session's
       ;; commits, the citation documents of the whole tree, a gate's
       ;; results, the corpora's catalogues): their terms read from their
       ;; text, where each writes a term after its namespace (MARKED-TERMS)
       (list "the changesets" "tools/changeset.lisp RENDER"
             (lambda () (from-text "tools/changeset.lisp" "urn:cl-xml-vocabularies:changeset:"
                                   "urn:cl-xml-vocabularies:changeset:")))
       (list "the reltable's complete view" "tools/reltable-complete.xsl"
             (lambda () (from-text "tools/reltable-complete.xsl" "{$term}"
                                   "urn:cl-xml-vocabularies:reltable:")))
       (list "the outcome graph's run results" "tools/outcome-graph/results-to-ntriples.xsl"
             (lambda () (from-text "tools/outcome-graph/results-to-ntriples.xsl" "f:p('" +ontology+)))
       (list "the outcome graph's catalogues" "tools/outcome-graph/catalogue-to-ntriples.xsl"
             (lambda ()
               (let ((text (file-text "tools/outcome-graph/catalogue-to-ntriples.xsl")))
                 (mapcar (lambda (name) (concatenate 'string +ontology+ name))
                         (union (second-literal-terms text "f:triple(") (marked-terms text "f:p('")
                                :test #'string=)))))
       (list "the outcome graph's systems" "tools/outcome-graph/reltable-to-ntriples.xsl"
             (lambda () (from-text "tools/outcome-graph/reltable-to-ntriples.xsl" "$o, '" +ontology+)))
       (list "the outcome graph's bookings" "tools/outcome-graph.lisp PROJECT-BOOKINGS"
             (lambda () (from-text "tools/outcome-graph.lisp" "<~a" +ontology+)))))))

(defun written-form (term)
  "TERM as the ontology writes it: `:local' in the ontology's namespace,
   else `<IRI>'."
  (if (eql 0 (search +ontology+ term))
      (concatenate 'string ":" (subseq term (length +ontology+)))
      (format nil "<~A>" term)))

(defun defined-terms ()
  "TERM -> (:FILES F… :COUNT N :COMMENT B :EMITTER B) over the tracked
   +ONTOLOGY-FILES+: each term typed there as a property or a class (any
   rdf:Property, rdfs:Class or owl: kind), the files that do it, how many
   definitions (`TERM a ' at a line's start) their text holds, and whether
   it carries an rdfs:comment and an :emittedBy."
  (let ((h (make-hash-table :test 'equal))
        (type (concatenate 'string +rdf+ "type"))
        (comment (concatenate 'string +rdfs+ "comment"))
        (emitted-by (concatenate 'string +ontology+ "emittedBy")))
    (flet ((kind-p (o)
             (and (stringp o)
                  (or (string= o (concatenate 'string +rdf+ "Property"))
                      (string= o (concatenate 'string +rdfs+ "Class"))
                      (eql 0 (search "http://www.w3.org/2002/07/owl#" o))))))
      (dolist (rel +ontology-files+)
        (let* ((text (file-text rel))
               (ts (triples text)))
          (loop for (s p o) in ts
                when (and (term-p s) (string= p type) (kind-p o)
                          (not (member rel (getf (gethash s h) :files) :test #'string=)))
                  do (push rel (getf (gethash s h) :files))
                     (incf (getf (gethash s h) :count 0)
                           (let ((needle (format nil "~%~A a " (written-form s))))
                             (loop with n = 0 and from = 0
                                   for at = (search needle text :start2 from)
                                   while at do (incf n) (setf from (1+ at))
                                   finally (return n)))))
          (loop for (s p nil) in ts
                when (gethash s h)
                  do (cond ((string= p comment) (setf (getf (gethash s h) :comment) t))
                           ((string= p emitted-by) (setf (getf (gethash s h) :emitter) t)))))))
    h))

(defun emitted-terms ()
  "(values TABLE READ SKIPPED PROBLEMS): TABLE maps each term an emitter
   writes to the (LABEL EMITTER) pairs that write it; READ lists (LABEL N)
   per emitter read, SKIPPED (LABEL WHY) per emitter this image cannot
   read; PROBLEMS the emitters whose terms cannot be enumerated or whose
   rendering failed — a failure, never a skip."
  (let ((table (make-hash-table :test 'equal)) (read '()) (skipped '()) (problems '()))
    (loop for (label emitter thunk) in (sources)
          for terms = (handler-case (funcall thunk)
                        (error (e) (list :problem (format nil "~A (~A) could not be rendered: ~A"
                                                          label emitter e))))
          do (if (stringp terms)
                 (push (list label terms) skipped)
                 (let ((n 0))
                   (loop for (term . rest) on terms
                         do (cond ((eq term :problem) (push (first rest) problems) (return))
                                  (t (incf n) (pushnew (list label emitter) (gethash term table)
                                                       :test #'equal))))
                   (push (list label n) read))))
    (values table (nreverse read) (nreverse skipped) (nreverse problems))))

(defun problems ()
  "(values PROBLEMS READ SKIPPED): every way the emitted terms and the
   ontology disagree, as strings sorted — an emitted term defined in no
   ontology file (naming who writes it), one defined more than once, one
   defined without an rdfs:comment or an :emittedBy, and an emitter whose
   terms cannot be enumerated or rendered. Empty when every term an
   emitter writes is defined once, with its definition and its emitter."
  (multiple-value-bind (emitted read skipped problems) (emitted-terms)
    (let ((defined (defined-terms)))
      (maphash (lambda (term writers)
                 (unless (gethash term defined)
                   (push (format nil "~A is written by ~{~A~^; ~} and defined in no ontology file"
                                 (written-form term)
                                 (mapcar (lambda (w) (format nil "~A (~A)" (second w) (first w)))
                                         (reverse writers)))
                         problems)))
               emitted)
      (maphash (lambda (term d)
                 (cond ((> (getf d :count 0) 1)
                        (push (format nil "~A is defined ~D times (~{~A~^, ~})"
                                      (written-form term) (getf d :count) (getf d :files))
                              problems))
                       ((not (getf d :comment))
                        (push (format nil "~A is defined in ~{~A~} without a definition (rdfs:comment)"
                                      (written-form term) (getf d :files))
                              problems))
                       ((not (getf d :emitter))
                        (push (format nil "~A is defined in ~{~A~} without its emitter (:emittedBy)"
                                      (written-form term) (getf d :files))
                              problems))))
               defined)
      (values (sort problems #'string<) read skipped))))
