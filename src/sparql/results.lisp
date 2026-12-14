;;;; results.lisp — readers for SPARQL Results formats.
;;;;
;;;; Three W3C-defined serializations of a query result-set, plus one
;;;; legacy vocabulary:
;;;;
;;;;   - SPARQL Query Results XML Format (.srx)
;;;;     spec:sparql-results-xml#definition “Definition”
;;;;
;;;;   - SPARQL 1.1 Query Results JSON Format (.srj)
;;;;     spec:sparql-results-json#json-result-object “JSON Results Object” @overview
;;;;
;;;;   - Result-set vocabulary in Turtle (.ttl) / RDF-XML (.rdf)
;;;;     http://www.w3.org/2001/sw/DataAccess/tests/result-set#
;;;;     (used by some DAWG conformance tests; we already have Turtle
;;;;     and RDF/XML readers so this is a graph-walk on top of them.)
;;;;
;;;; All readers normalise to the SAME internal shape — namely the
;;;; one already in use by the SPARQL evaluator's solution-mapping
;;;; model:
;;;;
;;;;   (values VARIABLES SOLUTIONS KIND ORDERED)
;;;;     VARIABLES — list of variable-name strings (head order)
;;;;     SOLUTIONS — list of solution-mappings (each is an alist of
;;;;                 (var-name . term) for bound variables only —
;;;;                 unbound variables in a solution are simply absent
;;;;                 per OPTIONAL semantics)
;;;;     KIND      — :select | :ask
;;;;     ORDERED   — T when the result marks its solutions' order as
;;;;                 relevant (the result-set vocabulary's rs:index; then
;;;;                 SOLUTIONS is in index order), else NIL. Only the rs:
;;;;                 readers can say T (internal record of 2026-11-28, decision of 2026-11-28): SRX and
;;;;                 SRJ carry no such mark.
;;;;     For :ask, SOLUTIONS is a single boolean (T or NIL) rather
;;;;     than a list — same shape SPARQL ASK queries return.
;;;;
;;;; Terms are the same RDF data-model types the evaluator emits:
;;;; IRI strings, rdf:literal structs, rdf:blank-node structs.

(in-package #:cl-xml-vocabularies/sparql)

;;; The navigator exposes attributes as an AXIS, not as a keyed
;;; lookup, so STP's ATTRIBUTE-VALUE gets a local equivalent. Kept
;;; here rather than promoted to src/dom for the same reason the
;;; RDF/XML reader keeps its own: two callers is not yet a protocol.
;;;
;;; The optional NAMESPACE-URI matches STP's two-and-three-argument
;;; shapes — .srx carries both plain attributes (`name`, `datatype`)
;;; and one namespaced one (`xml:lang`), and conflating them would
;;; make an `xml:lang` match a plain `lang`.

(defun srx-attribute-value (element local-name &optional namespace-uri)
  (let ((attr (find-if (lambda (a)
                         (and (string= (nav:local-name a) local-name)
                              (equal (or (nav:namespace-uri a) "")
                                     (or namespace-uri ""))))
                       (nav:axis-attribute element))))
    (and attr (nav:string-value attr))))

;;; ===================================================================
;;; SRX (SPARQL Query Results XML Format)
;;; ===================================================================

(defparameter +srx-namespace+
  "http://www.w3.org/2005/sparql-results#")

(defun read-srx (pathname)
  "Read a .srx file. Returns (values variables solutions kind)."
  (let ((doc (nav:parse-xml pathname)))
    (parse-srx-document doc)))

(defun read-srx-from-string (string)
  "Parse a .srx string. Returns (values variables solutions kind)."
  (let ((doc (nav:parse-xml string)))
    (parse-srx-document doc)))

(defun parse-srx-document (doc)
  (let ((root (nav:document-element doc)))
    (unless (and (string= (nav:local-name root) "sparql")
                 (string= (nav:namespace-uri root) +srx-namespace+))
      (error 'sparql-error
             :message (format nil "not a SPARQL Results XML document: <~A> in ~A"
                              (nav:local-name root)
                              (nav:namespace-uri root))))
    (let ((head (srx-find-child root "head"))
          (results (srx-find-child root "results"))
          (boolean (srx-find-child root "boolean")))
      (let ((variables (when head (srx-extract-variables head))))
        (cond
          (boolean
           ;; ASK form
           (values variables
                   (string= (nav:string-value boolean) "true")
                   :ask))
          (results
           (values variables
                   (mapcar #'srx-parse-result
                           (srx-find-children results "result"))
                   :select))
          (t
           ;; Empty <results/>
           (values variables nil :select)))))))

(defun srx-find-child (parent local-name)
  (find-if (lambda (c)
             (and (eq :element (nav:node-type c))
                  (string= (nav:local-name c) local-name)
                  (string= (nav:namespace-uri c) +srx-namespace+)))
           (nav:child-nodes parent)))

(defun srx-find-children (parent local-name)
  (remove-if-not
   (lambda (c)
     (and (eq :element (nav:node-type c))
          (string= (nav:local-name c) local-name)
          (string= (nav:namespace-uri c) +srx-namespace+)))
   (nav:child-nodes parent)))

(defun srx-extract-variables (head)
  (mapcar (lambda (e) (srx-attribute-value e "name"))
          (srx-find-children head "variable")))

(defun srx-parse-result (result-element)
  "<result> contains <binding name='x'> elements. Returns an alist
   ((var-name . term) ...). Unbound variables (no <binding> entry)
   are simply absent."
  (loop for binding in (srx-find-children result-element "binding")
        for name = (srx-attribute-value binding "name")
        for value = (srx-binding-value binding)
        collect (cons name value)))

(defun srx-binding-value (binding-element)
  "Extract the term from a <binding> child — <uri>, <literal>, or
   <bnode>."
  (let ((child (find-if (lambda (c) (eq :element (nav:node-type c)))
                        (nav:child-nodes binding-element))))
    (unless child
      (error 'sparql-error
             :message "<binding> with no value child"))
    (let ((local (nav:local-name child)))
      (cond
        ((string= local "uri")
         (nav:string-value child))
        ((string= local "bnode")
         (rdf:make-blank-node :label (nav:string-value child)))
        ((string= local "literal")
         (let ((datatype (srx-attribute-value child "datatype"))
               (lang (or (srx-attribute-value child "lang")
                         ;; xml:lang
                         (srx-attribute-value child "lang"
                                              "http://www.w3.org/XML/1998/namespace")))
               (lex (nav:string-value child)))
           (cond
             ;; RDF 1.2's base direction: `its:dir', the name the JSON
             ;; results give it, in the ITS namespace. No sparql12 .srx
             ;; carries one, so this arm is unexercised by the suite
             ;; (internal record of 2026-12-08, REPORT.md's question on it)
             (lang (rdf:lang-literal lex lang
                                     (srx-attribute-value child "dir"
                                                          "http://www.w3.org/2005/11/its")))
             (datatype (rdf:typed-literal lex datatype))
             (t (rdf:plain-literal lex)))))
        ;; SPARQL 1.2's triple term: <triple> with <subject>, <predicate>
        ;; and <object>, each holding a term (sparql12 eval-triple-terms
        ;; results-*-1.srx; internal record of 2026-12-07)
        ((string= local "triple")
         (flet ((part (name)
                  (let ((el (srx-find-child child name)))
                    (unless el
                      (error 'sparql-error
                             :message (format nil "<triple> with no <~A>" name)))
                    (srx-binding-value el))))
           (rdf:make-triple :subject (part "subject")
                            :predicate (part "predicate")
                            :object (part "object"))))
        (t
         (error 'sparql-error
                :message (format nil "unknown binding-value element: <~A>"
                                 local)))))))

;;; ===================================================================
;;; SPARQL 1.1 Query Results JSON Format (.srj)
;;; spec:sparql-results-json#json-result-object “JSON Results Object” @section
;;; ===================================================================
;;;
;;; The JSON parse is `fn:parse-json` — this project's own XPath 3.1
;;; F&O §17.5 reader (src/fn/json.lisp), already on the load path here
;;; (/sparql → /xpath → /xpath-fn) and already exercised by the QT3
;;; json sets in the gate. Reaching for an external JSON library was
;;; the first version of this code and was wrong twice over: a new
;;; dependency for a capability the engine already ships, and a weaker
;;; one — cl-json mangles object keys through
;;; *json-identifier-name-to-lisp* unless two dynamic variables are
;;; rebound around every call, and the keys of a `bindings` member ARE
;;; the SPARQL variable names, arbitrary by construction.
;;;
;;; What fn:parse-json yields, and why each shape suits this reader:
;;;
;;;   object              → EQUAL hash table, keyed by the VERBATIM
;;;                         source string (no name mangling to undo)
;;;   array               → simple-vector, source order preserved
;;;   true / false / null → :TRUE / :FALSE / NIL
;;;
;;; The keyword booleans are load-bearing: `"boolean": false` stays
;;; distinguishable from an absent member, so the ASK discriminant is
;;; an ordinary value test. (An alist decoder that renders JSON false
;;; as NIL forces a presence test instead — correct but a trap, since
;;; the two cases differ only in cons-vs-nil at the cdr.)
;;;
;;; Solution alists come out of a hash table, so their pair order is
;;; unspecified. That is safe here and only here: SOLUTION= matches
;;; bindings by name via ASSOC, never positionally.

(defun srj-member (object key)
  "Look up KEY in a JSON object. NIL when OBJECT is not an object or
   the member is absent — to every caller of THIS function those are
   one case. The document-level members (`boolean`, `results`,
   `bindings`) are NOT read through here: their absence must refuse,
   not default, so PARSE-SPARQL-RESULTS-JSON checks them explicitly."
  (and (xm:xdm-map-p object) (xm:map-lookup object key)))

(defun read-sparql-results-json (pathname)
  "Read a .srj file. Returns (values variables solutions kind)."
  (parse-sparql-results-json
   (fn:|parse-json| (uiop:read-file-string pathname :external-format :utf-8))))

(defun read-sparql-results-json-from-string (string)
  "Parse a .srj string. Returns (values variables solutions kind)."
  (parse-sparql-results-json (fn:|parse-json| string)))

(defun parse-sparql-results-json (doc)
  ;; The document-shape checks below are this reader's counterpart of
  ;; PARSE-SRX-DOCUMENT's root-element check, and they exist for the
  ;; same reason the SRX one does. Without them, a truncated or
  ;; corrupt .srj — `{}`, a bare array, an object missing both
  ;; `boolean` and `results` — reads as an EMPTY SELECT RESULT, which
  ;; compares equal to an empty expected set and can green a test that
  ;; should fail. That is the silent-emptiness bug class this module
  ;; keeps paying for (task_2178bf17: every simple-variable aggregate
  ;; silently empty, invisible to the gate); a wrong file must be a
  ;; refusal, not an empty answer. Measured before the fix
  ;; (2026-08-25): all four degenerate shapes above returned
  ;; (NIL NIL :SELECT), and `\"boolean\": \"true\"` — a string where
  ;; the spec requires a JSON boolean — reported ASK=false, silently
  ;; INVERTING the answer it failed to reject.
  (unless (xm:xdm-map-p doc)
    (error 'sparql-error
           :message "not a SPARQL Results JSON document: top level is not an object"))
  (let ((variables
          ;; `vars` is a JSON array — a vector. The contract at the top
          ;; of this file says VARIABLES is a LIST, and the SRX reader
          ;; delivers one; coerce rather than leak the shape difference
          ;; to every consumer of READ-SPARQL-RESULTS.
          (coerce (or (srj-member (srj-member doc "head") "vars") #()) 'list)))
    (multiple-value-bind (boolean booleanp) (xm:map-lookup doc "boolean")
      (multiple-value-bind (results resultsp) (xm:map-lookup doc "results")
        (cond
          (booleanp
           ;; ASK form. Presence-checked so that `\"boolean\": null`
           ;; lands here (and errors) rather than falling through to
           ;; the SELECT branch.
           (unless (member boolean '(:true :false))
             (error 'sparql-error
                    :message (format nil "SPARQL Results JSON: `boolean` must be ~
                                          a JSON boolean, got ~S" boolean)))
           (values variables (eq boolean :true) :ask))
          (resultsp
           (let ((bindings (srj-member results "bindings")))
             ;; spec:sparql-results-json#select-bindings “"bindings"”: `results` MUST contain `bindings` (an empty
             ;; array for zero solutions — agg-empty-group-count-1 is
             ;; exactly that shape and stays valid).
             (unless (vectorp bindings)
               (error 'sparql-error
                      :message "SPARQL Results JSON: `results` has no `bindings` array"))
             (values variables
                     (map 'list #'srj-parse-binding-set bindings)
                     :select)))
          (t
           (error 'sparql-error
                  :message "not a SPARQL Results JSON document: neither `boolean` nor `results` present")))))))

(defun srj-parse-binding-set (binding-set)
  "BINDING-SET is one member of `bindings` — a JSON object mapping
   variable name to value object. Returns an alist (var-name . term);
   variables unbound in this solution are simply absent, per OPTIONAL
   semantics, because the JSON object omits them."
  (unless (xm:xdm-map-p binding-set)
    (error 'sparql-error
           :message (format nil "SPARQL Results JSON: `bindings` member is not ~
                                 an object: ~S" binding-set)))
  (let ((alist '()))
    (xm:do-map (name value binding-set (nreverse alist))
      (push (cons name (srj-parse-value value)) alist))))

(defun srj-parse-value (value-object)
  "Extract the term from a binding value object — {type, value,
   [datatype], [xml:lang]}. `typed-literal` is the deprecated pre-1.1
   alias for `literal` + datatype; treated identically.

   EQUAL rather than STRING= on `type`: a missing or non-string type
   must fall through to the refusal below with its message, not signal
   a raw TYPE-ERROR inside the comparison."
  (unless (xm:xdm-map-p value-object)
    (error 'sparql-error
           :message (format nil "SPARQL Results JSON: binding value must be ~
                                 an object, got ~S" value-object)))
  (let ((type (srj-member value-object "type"))
        (val (srj-member value-object "value")))
    ;; SPARQL 1.2's triple term: {"type": "triple", "value": {"subject":
    ;; …, "predicate": …, "object": …}}, each a value object
    ;; (sparql12 eval-triple-terms *.srj; internal record of 2026-12-07)
    (when (and (equal type "triple") (xm:xdm-map-p val))
      (return-from srj-parse-value
        (rdf:make-triple :subject (srj-parse-value (srj-member val "subject"))
                         :predicate (srj-parse-value (srj-member val "predicate"))
                         :object (srj-parse-value (srj-member val "object")))))
    (unless (stringp val)
      (error 'sparql-error
             :message (format nil "SPARQL Results JSON: binding `value` must be ~
                                   a string, got ~S" val)))
    (cond
      ((equal type "uri") val)
      ((equal type "bnode") (rdf:make-blank-node :label val))
      ((or (equal type "literal") (equal type "typed-literal"))
       (let ((lang (srj-member value-object "xml:lang"))
             (datatype (srj-member value-object "datatype")))
         (cond
           ;; RDF 1.2's base direction, the member "its:dir" beside
           ;; "xml:lang" (sparql12 lang-basedir concat.srj, langdir-literal.srj,
           ;; strlangdir.srj; expression triple-on-str-literals.srj; internal record of 2026-12-08)
           (lang (rdf:lang-literal val lang (srj-member value-object "its:dir")))
           (datatype (rdf:typed-literal val datatype))
           (t (rdf:plain-literal val)))))
      (t
       (error 'sparql-error
              :message (format nil "unknown SPARQL Results JSON binding type: ~A"
                               type))))))

;;; ===================================================================
;;; Result-set Turtle vocabulary
;;; ===================================================================
;;;
;;; Many DAWG tests provide their expected results as a small Turtle
;;; graph using rs:ResultSet / rs:resultVariable / rs:solution /
;;; rs:binding / rs:variable / rs:value. We reuse the project's
;;; Turtle parser and walk the graph.

(defparameter +rs-namespace+
  "http://www.w3.org/2001/sw/DataAccess/tests/result-set#")

(defun rs-iri (local) (concatenate 'string +rs-namespace+ local))

(defun read-result-set-ttl (pathname &key base-iri)
  "Read a result-set Turtle file. Returns (values variables solutions kind
   ordered), as PARSE-RESULT-SET-GRAPH.
   BASE-IRI is the IRI to resolve relative IRIs against."
  (with-open-file (s pathname :direction :input
                              :external-format :utf-8)
    (let ((g (rdf:read-turtle s :base-iri base-iri)))
      (parse-result-set-graph g))))

(defun read-result-set-rdfxml (pathname &key base-iri)
  "Read a result-set RDF/XML file. Same shape as the Turtle form
   (rs:ResultSet vocabulary); the graph extraction afterward is
   identical. Routes .rdf result files through Phase 3's
   `rdf:read-rdfxml` instead of the Turtle parser."
  (let ((g (rdf:read-rdfxml pathname :base-iri base-iri)))
    (parse-result-set-graph g)))

(defun parse-result-set-graph (g)
  "Walk the rs:ResultSet structure in graph G. Returns (values
   variables solutions kind ordered): ORDERED is T when the solutions carry
   rs:index (RS-SOLUTION-INDICES), and they are then returned in index
   order — the result-set vocabulary's rs:index is `only to be used when
   order of solutions is relevant for passing the test' (internal record of 2026-11-28,
   decision of 2026-11-28). Until internal record of 2026-11-28 the index was not read and the
   solutions came in the graph's order."
  (let* ((rs-iri (rs-iri "ResultSet"))
         (rdf-type rdf:+rdf-type+)
         (resultset-node nil)
         (boolean-result nil))
    ;; Find the rs:ResultSet subject.
    (rdf:do-triples (tr g)
      (when (and (string= (rdf:triple-predicate tr) rdf-type)
                 (string= (rdf:triple-object tr) rs-iri))
        (setf resultset-node (rdf:triple-subject tr))))
    (unless resultset-node
      (error 'sparql-error
             :message "result-set Turtle has no rs:ResultSet"))
    ;; Collect rs:resultVariable values (head order isn't preserved
    ;; by graph storage; we use lexicographic order as a fallback).
    (let* ((variables (sort
                       (rs-collect-objects g resultset-node
                                           (rs-iri "resultVariable"))
                       #'string< :key #'rs-term-string))
           (var-names (mapcar #'rs-term-string variables)))
      ;; rs:boolean for ASK
      (let ((booleans (rs-collect-objects g resultset-node
                                          (rs-iri "boolean"))))
        (when booleans
          (setf boolean-result
                (cond
                  ((find "true" booleans :test #'rs-term-equal-string-p) t)
                  ((find "false" booleans :test #'rs-term-equal-string-p) nil)
                  (t nil)))
          (return-from parse-result-set-graph
            (values var-names boolean-result :ask))))
      ;; rs:solution — collect, in rs:index order when the solutions
      ;; are indexed (RS-SOLUTION-INDICES; internal record of 2026-11-28)
      (let* ((nodes (rs-collect-objects g resultset-node (rs-iri "solution")))
             (indices (rs-solution-indices g nodes))
             (solutions (mapcar (lambda (n) (rs-parse-solution g n)) nodes)))
        (if indices
            (values var-names
                    (mapcar #'cdr (sort (mapcar #'cons indices solutions) #'< :key #'car))
                    :select
                    t)
            (values var-names solutions :select nil))))))

(defun rs-collect-objects (g subject predicate)
  "Return all O for triples (S P O) in G."
  (let ((out nil))
    (rdf:do-triples (tr g)
      (when (and (rdf:term= (rdf:triple-subject tr) subject)
                 (string= (rdf:triple-predicate tr) predicate))
        (push (rdf:triple-object tr) out)))
    (nreverse out)))

(defun rs-term-string (term)
  (cond
    ((stringp term) term)
    ((rdf:literal-p term) (rdf:literal-lexical-form term))
    (t (princ-to-string term))))

(defun rs-term-equal-string-p (a b)
  (string= (rs-term-string a) (rs-term-string b)))

(defun rs-parse-solution (g sol-node)
  "Parse one rs:solution node into an alist of (var-name . term)."
  (let ((bindings (rs-collect-objects g sol-node (rs-iri "binding"))))
    (loop for b in bindings
          for var = (first (rs-collect-objects g b (rs-iri "variable")))
          for val = (first (rs-collect-objects g b (rs-iri "value")))
          when (and var val)
          collect (cons (rs-term-string var) val))))

(defun rs-solution-indices (g sol-nodes)
  "The rs:index of each of SOL-NODES (integers, in SOL-NODES' order), or NIL
   when none carries one. The result-set vocabulary
   (http://www.w3.org/2001/sw/DataAccess/tests/result-set#index): `this
   property is only to be used when order of solutions is relevant for
   passing the test. If one solution has an inex property all solutions must
   have it and solutions have to be indexed from 1 to n.' A result set that
   indexes some solutions only, or not 1 to n, is refused, as a wrong file
   is refused here rather than read as some other answer (internal record of 2026-11-28,
   decision of 2026-11-28)."
  (let ((indices
          (mapcar (lambda (n)
                    (let ((i (first (rs-collect-objects g n (rs-iri "index")))))
                      (and i (or (ignore-errors (parse-integer (rs-term-string i)))
                                 (error 'sparql-error
                                        :message (format nil "result-set rs:index ~s is not an integer"
                                                         (rs-term-string i)))))))
                  sol-nodes)))
    (cond ((notany #'identity indices) nil)
          ((and (every #'identity indices)
                (equal (sort (copy-list indices) #'<)
                       (loop for i from 1 to (length indices) collect i)))
           indices)
          (t (error 'sparql-error
                    :message (format nil "result-set rs:index must index every solution 1 to n, got ~s"
                                     indices))))))

;;; ===================================================================
;;; Format dispatch
;;; ===================================================================

(defun read-sparql-results (pathname &key base-iri)
  "Dispatch on extension. Returns (values variables solutions kind
   ordered); ORDERED, T only for an rs: result set whose solutions carry
   rs:index, says the solutions' order is relevant (internal record of 2026-11-28)."
  (let ((type (pathname-type pathname)))
    (cond
      ((or (string-equal type "srx")
           (string-equal type "xml"))
       (read-srx pathname))
      ((string-equal type "ttl")
       (read-result-set-ttl pathname :base-iri base-iri))
      ((string-equal type "rdf")
       (read-result-set-rdfxml pathname :base-iri base-iri))
      ((string-equal type "srj")
       (read-sparql-results-json pathname))
      (t
       (error 'sparql-error
              :message (format nil "unknown SPARQL Results format: ~A"
                               pathname))))))
