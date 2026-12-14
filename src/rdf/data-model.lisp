;;;; data-model.lisp — RDF Phase 0 data model.
;;;;
;;;; Triple, blank-node, literal, graph. Operations that are
;;;; representation-agnostic (graph-agnostic): ADD-TRIPLE, TRIPLES,
;;;; SIZE — so swapping the Phase-0 list-of-triples implementation
;;;; for an indexed triple store later is invisible to callers.

(in-package #:cl-xml-vocabularies/rdf)

;;; ===================================================================
;;; Standard vocabulary IRIs
;;; ===================================================================

(defparameter +rdf-namespace+
  "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
  "Namespace IRI for the RDF vocabulary (rdf:type, rdf:langString, …).")

(defparameter +rdfs-namespace+
  "http://www.w3.org/2000/01/rdf-schema#"
  "Namespace IRI for RDF Schema (rdfs:Class, rdfs:subClassOf, …).
   Built in Phase 4 (RDFS inference); declared here for use in tests.")

(defparameter +xsd-namespace+
  "http://www.w3.org/2001/XMLSchema#"
  "Namespace IRI for XML Schema datatypes — RDF reuses xs:string,
   xs:integer, xs:dateTime, etc. directly as literal datatype IRIs.")

(defparameter +rdf-type+
  (concatenate 'string +rdf-namespace+ "type")
  "The full IRI of rdf:type — the predicate that asserts class
   membership (the most-cited RDF predicate by a wide margin).")

(defparameter +rdf-langString+
  (concatenate 'string +rdf-namespace+ "langString")
  "The IRI of rdf:langString — the implicit datatype for
   language-tagged literals (RDF 1.1 §5).")

(defparameter +rdf-dirLangString+
  (concatenate 'string +rdf-namespace+ "dirLangString")
  "The IRI of rdf:dirLangString — RDF 1.2's datatype for a language-tagged
   literal with a base direction (sparql12 lang-basedir datatype.srj:
   DATATYPE(\"foo\"@en--ltr) is this IRI; internal record of 2026-12-08).")

(defparameter +xsd-string+
  (concatenate 'string +xsd-namespace+ "string")
  "The IRI of xs:string — the default datatype for plain literals
   without a language tag (RDF 1.1 §5).")

(defparameter +xsd-integer+
  (concatenate 'string +xsd-namespace+ "integer")
  "The IRI of xs:integer — convenience for aggregates and casts.")

;;; ─── XSD datatype IRIs (v0.11.1 cleanup, 2026-05-09) ─────────────
;;;
;;; The SPARQL evaluator and builtins module had ~42 inline
;;; `(concatenate 'string +xsd-namespace+ "X")` constructions across
;;; 19 distinct types. Each was a typo / namespace-inconsistency
;;; vector. Lifting to named constants is purely additive — new code
;;; uses the constant; existing call sites update opportunistically
;;; when touched. No required swap.
;;;
;;; The set below covers every type referenced in the SPARQL stack
;;; today. Add more here if a new XSD type comes into use.

;; Booleans
(defparameter +xsd-boolean+
  (concatenate 'string +xsd-namespace+ "boolean"))

;; Numerics — derived hierarchy
(defparameter +xsd-decimal+
  (concatenate 'string +xsd-namespace+ "decimal"))
(defparameter +xsd-double+
  (concatenate 'string +xsd-namespace+ "double"))
(defparameter +xsd-float+
  (concatenate 'string +xsd-namespace+ "float"))

;; Integer-derived numeric types
(defparameter +xsd-int+
  (concatenate 'string +xsd-namespace+ "int"))
(defparameter +xsd-long+
  (concatenate 'string +xsd-namespace+ "long"))
(defparameter +xsd-short+
  (concatenate 'string +xsd-namespace+ "short"))
(defparameter +xsd-byte+
  (concatenate 'string +xsd-namespace+ "byte"))
(defparameter +xsd-non-negative-integer+
  (concatenate 'string +xsd-namespace+ "nonNegativeInteger"))
(defparameter +xsd-non-positive-integer+
  (concatenate 'string +xsd-namespace+ "nonPositiveInteger"))
(defparameter +xsd-positive-integer+
  (concatenate 'string +xsd-namespace+ "positiveInteger"))
(defparameter +xsd-negative-integer+
  (concatenate 'string +xsd-namespace+ "negativeInteger"))
(defparameter +xsd-unsigned-int+
  (concatenate 'string +xsd-namespace+ "unsignedInt"))
(defparameter +xsd-unsigned-long+
  (concatenate 'string +xsd-namespace+ "unsignedLong"))
(defparameter +xsd-unsigned-short+
  (concatenate 'string +xsd-namespace+ "unsignedShort"))
(defparameter +xsd-unsigned-byte+
  (concatenate 'string +xsd-namespace+ "unsignedByte"))

;; Date / time
(defparameter +xsd-date-time+
  (concatenate 'string +xsd-namespace+ "dateTime"))
(defparameter +xsd-date+
  (concatenate 'string +xsd-namespace+ "date"))
(defparameter +xsd-time+
  (concatenate 'string +xsd-namespace+ "time"))
(defparameter +xsd-day-time-duration+
  (concatenate 'string +xsd-namespace+ "dayTimeDuration"))
(defparameter +xsd-year-month-duration+
  (concatenate 'string +xsd-namespace+ "yearMonthDuration"))
(defparameter +xsd-duration+
  (concatenate 'string +xsd-namespace+ "duration"))

;; Misc
(defparameter +xsd-any-uri+
  (concatenate 'string +xsd-namespace+ "anyURI"))

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition rdf-error (error)
  ((message :initarg :message :reader rdf-error-message))
  (:report (lambda (c s) (format s "RDF: ~A" (rdf-error-message c)))))

(define-condition ntriples-syntax-error (rdf-error)
  ((line :initarg :line :reader ntriples-syntax-error-line :initform nil))
  (:report (lambda (c s)
             (format s "N-Triples syntax error~@[ at line ~A~]: ~A"
                     (ntriples-syntax-error-line c)
                     (rdf-error-message c)))))

;;; ===================================================================
;;; Blank nodes
;;; ===================================================================

(defstruct (blank-node (:print-function
                        (lambda (b s d)
                          (declare (ignore d))
                          (format s "_:~A" (blank-node-label b)))))
  "A blank node — an existential resource without an IRI. The
   LABEL is a string identifier, scoped to the graph it appears
   in. Two blank-node values with the same label denote the same
   node ONLY within the same graph; across graphs labels are
   independent."
  (label "" :type string))

(let ((counter 0))
  (defun new-blank-node (&optional (prefix "b"))
    "Generate a fresh blank node with a unique label.
     Suitable for parsers and code that needs to mint new bnodes."
    (make-blank-node :label (format nil "~A~D" prefix (incf counter)))))

;;; ===================================================================
;;; Literals
;;; ===================================================================

(defstruct (literal (:print-function
                     (lambda (l s d)
                       (declare (ignore d))
                       (format s "~S" (literal-to-ntriples-string l)))))
  "An RDF literal. RDF 1.1 §5 specifies three shapes:
     - Plain literal: lexical form + datatype xs:string
     - Typed literal: lexical form + arbitrary datatype IRI
     - Language-tagged literal: lexical form + language tag +
       implicit datatype rdf:langString
   and RDF 1.2 a fourth, the directional language-tagged literal
   `\"x\"@en--ltr': a language tag and a base direction, \"ltr\" or \"rtl\",
   with the implicit datatype rdf:dirLangString (internal record of 2026-12-08).

   We store all four uniformly as (lexical-form, datatype, language,
   direction). For language-tagged literals, DATATYPE is rdf:langString
   (rdf:dirLangString when DIRECTION is given) and LANGUAGE is the BCP-47
   tag string. For plain literals, DATATYPE is xs:string and LANGUAGE is
   NIL. For typed literals, DATATYPE is the user-specified IRI and
   LANGUAGE is NIL. DIRECTION is NIL but for the fourth shape."
  (lexical-form "" :type string)
  (datatype     +xsd-string+ :type string)
  (language     nil :type (or null string))
  (direction    nil :type (or null string)))

(defun plain-literal (str)
  "Build a plain literal — datatype xs:string, no language."
  (make-literal :lexical-form str :datatype +xsd-string+ :language nil))

(defun typed-literal (lexical-form datatype-iri)
  "Build a typed literal."
  (make-literal :lexical-form lexical-form
                :datatype datatype-iri
                :language nil))

(defun lang-literal (lexical-form language-tag &optional direction)
  "Build a language-tagged literal. DATATYPE is implicitly
   rdf:langString, or rdf:dirLangString when DIRECTION (\"ltr\" or
   \"rtl\") is given."
  (make-literal :lexical-form lexical-form
                :datatype (if direction +rdf-dirLangString+ +rdf-langString+)
                :language language-tag
                :direction direction))

(defun split-lang-dir (token)
  "TOKEN is what follows `@' after a literal's quotes in Turtle, TriG,
   N-Triples or a SPARQL query: a language tag, then optionally `--' and a
   base direction. Returns (values LANGUAGE DIRECTION), DIRECTION NIL when
   there is none, or signals RDF-ERROR. The one reading every reader shares
   (internal record of 2026-12-08), as the rdf12 and sparql12 manifests have it:
     - the direction is exactly `ltr' or `rtl' — `@en--unk' and `@en--LTR'
       are refused (rdf12 N-Triples ntriples-langdir-bad-1 / -2, their Turtle
       and TriG twins; sparql12 lang-basedir langdir-literal-invalid's
       `@en--foo'); `@en--ltr' and `@en--rtl' are read (ntriples-langdir-1 / -2);
     - the tag is subtags joined by single hyphens, each 1 to 8 letters or
       digits, the first letters only — `@cantbethislong' is refused
       (ntriples-langdir-bad-4, `bad language tag'), the 8 the subtag length
       of BCP47, a normative reference of turtle-rec11 (E.1)."
  (let* ((cut (search "--" token))
         (tag (if cut (subseq token 0 cut) token))
         (dir (and cut (subseq token (+ cut 2)))))
    (flet ((bad (why)
             (error 'rdf-error :message (format nil "language tag @~A: ~A" token why))))
      (when (and dir (not (member dir '("ltr" "rtl") :test #'string=)))
        (bad "a base direction is `ltr' or `rtl'"))
      ;; UIOP:SPLIT-STRING of "" is NIL, no subtag to refuse: the empty tag
      ;; first (STRLANG("abc", "") read "abc"@ until this line)
      (when (zerop (length tag))
        (bad "the tag is empty"))
      (let ((subtags (uiop:split-string tag :separator "-")))
        (loop for sub in subtags
              for first = t then nil
              do (unless (<= 1 (length sub) 8)
                   (bad "each subtag has 1 to 8 characters"))
                 (unless (every (if first #'alpha-char-p #'alphanumericp) sub)
                   (bad (if first "the first subtag is letters" "a subtag is letters or digits")))))
      (values tag dir))))

(defun check-literal-datatype (datatype-iri)
  "Refuse DATATYPE-IRI as an explicit `^^' datatype when it is
   rdf:langString or rdf:dirLangString: a literal of those datatypes has a
   language tag, which `^^' cannot give it (rdf12 N-Triples
   ntriples-langdir-bad-3 `literal with missing language tag' and
   ntriples-langdir-bad-5 `… missing language tag and direction';
   internal record of 2026-12-08). Returns DATATYPE-IRI."
  (when (member datatype-iri (list +rdf-langString+ +rdf-dirLangString+) :test #'equal)
    (error 'rdf-error
           :message (format nil "a literal typed <~A> needs a language tag" datatype-iri)))
  datatype-iri)

(defun literal= (a b)
  "Two literals are equal iff their lexical-form, datatype, language
   and base direction all match (literal equality per RDF 1.1 §5.1; the
   direction RDF 1.2's, internal record of 2026-12-08)."
  (and (literal-p a) (literal-p b)
       (string= (literal-lexical-form a) (literal-lexical-form b))
       (string= (literal-datatype a) (literal-datatype b))
       (equal (literal-direction a) (literal-direction b))
       (or (and (null (literal-language a)) (null (literal-language b)))
           (and (literal-language a) (literal-language b)
                ;; Language tags compare case-insensitively per BCP-47
                (string-equal (literal-language a)
                              (literal-language b))))))

(defun same-lang-dir-p (a b)
  "True when literals A and B carry the same language tag (BCP-47,
   case-insensitive) and the same base direction, both absent included —
   the pair SPARQL's string functions and comparisons ask about where SPARQL
   1.1 asked about the tag alone: CONCAT keeps `@en--ltr' only from
   arguments that all have it, and gives a simple literal for `@en--ltr'
   with `@en--rtl' or `@en' (sparql12 lang-basedir concat.srj; internal record of 2026-12-08)."
  (and (equalp (literal-language a) (literal-language b))
       (equal (literal-direction a) (literal-direction b))))

(defun literal-to-ntriples-string (lit)
  "Internal helper for the LITERAL print-function. Avoids
   forward-reference to NTRIPLES.LISP by inlining a minimal
   formatter — the canonical formatter lives there."
  (with-output-to-string (s)
    (write-char #\" s)
    (loop for ch across (literal-lexical-form lit)
          do (case ch
               (#\\ (write-string "\\\\" s))
               (#\" (write-string "\\\"" s))
               (#\Newline (write-string "\\n" s))
               (#\Return (write-string "\\r" s))
               (#\Tab (write-string "\\t" s))
               (t (write-char ch s))))
    (write-char #\" s)
    (cond
      ((literal-language lit)
       (format s "@~A~@[--~A~]" (literal-language lit) (literal-direction lit)))
      ((not (string= (literal-datatype lit) +xsd-string+))
       (format s "^^<~A>" (literal-datatype lit))))))

;;; ===================================================================
;;; Triples
;;; ===================================================================

(defstruct (triple (:print-function
                    (lambda (tr s d)
                      (declare (ignore d))
                      (format s "#<TRIPLE ~A ~A ~A>"
                              (triple-subject tr)
                              (triple-predicate tr)
                              (triple-object tr)))))
  "RDF triple — subject, predicate, object. Predicate must be an
   IRI (string). Subject and object obey:
     SUBJECT — IRI or blank-node
     OBJECT  — IRI or blank-node or literal
   We don't enforce these constraints in the constructor (the
   parser populates the slots directly with whatever the input
   contains; constraint-checking can be a separate validate-graph
   pass)."
  (subject   nil)
  (predicate "" :type string)
  (object    nil))

(defun triple= (a b)
  "Triple equality: term-by-term. Subject and object can be
   strings (IRIs), blank-nodes, or literals; we dispatch on type."
  (and (triple-p a) (triple-p b)
       (term= (triple-subject a) (triple-subject b))
       (string= (triple-predicate a) (triple-predicate b))
       (term= (triple-object a) (triple-object b))))

(defun term= (x y)
  "Equality between two RDF terms — IRIs, blank nodes, or literals."
  (cond
    ((and (stringp x) (stringp y))
     (string= x y))
    ((and (blank-node-p x) (blank-node-p y))
     (string= (blank-node-label x) (blank-node-label y)))
    ((and (literal-p x) (literal-p y))
     (literal= x y))
    ;; RDF 1.2: a triple term is equal to another with equal components
    ;; (internal record of 2026-12-07)
    ((and (triple-p x) (triple-p y))
     (triple= x y))
    (t nil)))

;;; ===================================================================
;;; Graph — indexed triple store (Phase 2)
;;; ===================================================================
;;;
;;; A graph wraps both a master list of triples (insertion-order;
;;; do-triples iterates this) AND three two-level hash-table
;;; indexes that turn pattern lookups from O(n) into O(1) bucket-
;;; lookup + O(k) iteration over a (typically small) bucket:
;;;
;;;   SPO[s][p] = list of triples with subject s and predicate p
;;;   POS[p][o] = list of triples with predicate p and object o
;;;   OSP[o][s] = list of triples with object o and subject s
;;;
;;; These three together cover every partial-pattern shape:
;;;
;;;   (s, p, o)  → SPO[s][p] ∋? o          existence test
;;;   (s, p, ?)  → SPO[s][p]               iterate
;;;   (s, ?, o)  → OSP[o][s]               iterate
;;;   (s, ?, ?)  → SPO[s] (all p-buckets)  iterate
;;;   (?, p, o)  → POS[p][o]               iterate
;;;   (?, p, ?)  → POS[p] (all o-buckets)  iterate
;;;   (?, ?, o)  → OSP[o] (all s-buckets)  iterate
;;;   (?, ?, ?)  → master list             iterate
;;;
;;; Master list is the source of truth; indexes are projections
;;; maintained in lockstep on add/remove. Iteration order via
;;; DO-TRIPLES follows the master list (insertion order, after
;;; reversal — see below).
;;;
;;; Term keys: blank-nodes and literals are STRUCTs that don't
;;; hash by value with EQUAL — TERM-KEY canonicalises to a
;;; string, used as the hash-table key.

(defun term-key (term)
  "Return a canonical string key for an RDF term — used as the
   key into the SPO/POS/OSP indexes. IRIs (already strings)
   pass through; blank-nodes serialise to '_:label'; literals
   serialise to their N-Triples lexical form. Two terms are
   index-equal iff their term-keys are STRING= — which matches
   the TRIPLE= contract.

   Per RDF Concepts 1.1 §3.3: language tags match case-insensitively.
   For indexing we canonicalize the language tag to lowercase so
   `\"string\"@EN` and `\"string\"@en` produce identical keys (and
   thus match in BGP/graph-match)."
  (cond
    ((stringp term) term)
    ((blank-node-p term)
     (concatenate 'string "_:" (blank-node-label term)))
    ((literal-p term)
     (canonicalize-literal-key term))
    ;; RDF 1.2 triple term (internal record of 2026-12-07): its components' keys, so two
    ;; equal triple terms (TERM=) index alike
    ((triple-p term)
     (concatenate 'string "<<( " (term-key (triple-subject term))
                  " " (term-key (triple-predicate term))
                  " " (term-key (triple-object term)) " )>>"))
    ((null term) "")
    (t (princ-to-string term))))

(defun canonicalize-literal-key (lit)
  "Like literal-to-ntriples-string but lowercases the language tag
   for index-key canonicalization."
  (let ((lex (literal-lexical-form lit))
        (lang (literal-language lit))
        (dt (literal-datatype lit)))
    (with-output-to-string (s)
      (write-char #\" s)
      (escape-literal-for-key lex s)
      (write-char #\" s)
      (cond
        (lang (format s "@~A~@[--~A~]" (string-downcase lang) (literal-direction lit)))
        ((and dt (not (string= dt +xsd-string+)))
         (format s "^^<~A>" dt))))))

(defun escape-literal-for-key (str stream)
  "Minimal escape for canonical key — only the chars that change
   N-Triples form. Same shape as literal-to-ntriples-string's
   escape but inlined to keep term-key self-contained."
  (loop for c across str do
    (case c
      (#\\ (write-string "\\\\" stream))
      (#\" (write-string "\\\"" stream))
      (#\Newline (write-string "\\n" stream))
      (#\Return (write-string "\\r" stream))
      (#\Tab (write-string "\\t" stream))
      (t (write-char c stream)))))

(defstruct (graph (:constructor %make-graph)
                  (:print-function
                   (lambda (g s d)
                     (declare (ignore d))
                     (format s "#<RDF-GRAPH ~D triples>"
                             (graph-size g)))))
  "An RDF graph — Phase 2: master list + SPO/POS/OSP indexes.
   GRAPH-TRIPLES exposes the master list; treat as read-only
   from outside the graph API. GRAPH-SIZE is cached so it's O(1)."
  (triples nil :type list)
  ;; SPO[s][p] = list of triples
  (spo (make-hash-table :test 'equal) :type hash-table)
  ;; POS[p][o] = list of triples
  (pos (make-hash-table :test 'equal) :type hash-table)
  ;; OSP[o][s] = list of triples
  (osp (make-hash-table :test 'equal) :type hash-table)
  ;; Cached size — kept in sync with master list for O(1) lookup
  (size 0 :type fixnum))

(defun make-graph (&optional (initial-triples nil))
  "Create a new graph. INITIAL-TRIPLES, when supplied, populates
   the graph (and its indexes); the input list is not retained."
  (let ((g (%make-graph)))
    (dolist (tr initial-triples) (graph-add g tr))
    g))

(defun graph-from-list (triples)
  "Synonym for MAKE-GRAPH."
  (make-graph triples))

;;; -------------------------------------------------------------------
;;; Index maintenance helpers
;;; -------------------------------------------------------------------

(defun %index-get (top-key inner-key index)
  "Return the bucket (list of triples) at INDEX[top-key][inner-key],
   or NIL if absent."
  (let ((inner (gethash top-key index)))
    (and inner (gethash inner-key inner))))

(defun %index-add (top-key inner-key triple index)
  "Add TRIPLE to INDEX[top-key][inner-key], creating the inner
   hash-table if needed. Idempotent."
  (let ((inner (gethash top-key index)))
    (unless inner
      (setf inner (make-hash-table :test 'equal))
      (setf (gethash top-key index) inner))
    (let ((existing (gethash inner-key inner)))
      (unless (find triple existing :test #'triple=)
        (setf (gethash inner-key inner) (cons triple existing))))))

(defun %index-push (top-key inner-key triple index)
  "Add TRIPLE to INDEX[top-key][inner-key] WITHOUT the duplicate scan —
   for a caller that already knows TRIPLE is absent (GRAPH-ADD, whose SPO
   check decides it for all three indexes, which hold the same triples).
   The scan made GRAPH-ADD quadratic in a bucket's size: a graph whose
   triples share one predicate and object (100,000 test outcomes
   `:outcome \"pass\"') took 131 s to build where its parse took 0.95 s
   (afl-tog T3, 2026-10-22)."
  (let ((inner (gethash top-key index)))
    (unless inner
      (setf inner (make-hash-table :test 'equal))
      (setf (gethash top-key index) inner))
    (push triple (gethash inner-key inner))))

(defun %index-remove (top-key inner-key triple index)
  "Remove TRIPLE from INDEX[top-key][inner-key]. Cleans up empty
   buckets to keep the indexes from accumulating dead entries."
  (let ((inner (gethash top-key index)))
    (when inner
      (let ((existing (gethash inner-key inner)))
        (when existing
          (let ((reduced (remove triple existing :test #'triple=)))
            (cond
              ((null reduced) (remhash inner-key inner))
              (t (setf (gethash inner-key inner) reduced))))
          (when (zerop (hash-table-count inner))
            (remhash top-key index)))))))

(defun graph-add (graph triple)
  "Add TRIPLE to GRAPH. Idempotent — duplicates are silently
   dropped (RDF graphs are sets per RDF 1.1 §3.1). Maintains all
   three indexes. Returns the graph."
  (let* ((sk (term-key (triple-subject triple)))
         (pk (term-key (triple-predicate triple)))
         (ok (term-key (triple-object triple))))
    ;; Existence check via SPO — O(1) bucket lookup + O(k) scan. It
    ;; decides for all three indexes (they hold the same triples), so
    ;; the adds below do not scan again (%INDEX-PUSH, 2026-10-22).
    (unless (find triple (%index-get sk pk (graph-spo graph))
                  :test #'triple=)
      (push triple (graph-triples graph))
      (incf (graph-size graph))
      (%index-push sk pk triple (graph-spo graph))
      (%index-push pk ok triple (graph-pos graph))
      (%index-push ok sk triple (graph-osp graph))))
  graph)

(defun graph-add-triple (graph subject predicate object)
  "Convenience: build a triple and add to GRAPH."
  (graph-add graph (make-triple :subject subject
                                 :predicate predicate
                                 :object object)))

(defun graph-remove (graph triple)
  "Remove TRIPLE from GRAPH (no error if absent). Updates all
   three indexes. Returns the graph."
  (when (find triple (graph-triples graph) :test #'triple=)
    (let ((sk (term-key (triple-subject triple)))
          (pk (term-key (triple-predicate triple)))
          (ok (term-key (triple-object triple))))
      (setf (graph-triples graph)
            (remove triple (graph-triples graph) :test #'triple=))
      (decf (graph-size graph))
      (%index-remove sk pk triple (graph-spo graph))
      (%index-remove pk ok triple (graph-pos graph))
      (%index-remove ok sk triple (graph-osp graph))))
  graph)

(defun graph-empty-p (graph)
  "True iff GRAPH contains no triples."
  (zerop (graph-size graph)))

;;; ===================================================================
;;; Dataset (RDF 1.1 §4 / SPARQL §13.1)
;;; ===================================================================
;;;
;;; A dataset = exactly one default graph + zero-or-more named graphs.
;;; SPARQL queries match against the default graph by default; the
;;; GRAPH clause switches scope to a named graph (or iterates over
;;; all of them when bound to a variable). FROM / FROM NAMED query-
;;; level directives populate the dataset from external IRIs.
;;;
;;; The named graphs are stored as an alist `(iri-string . graph)`.
;;; v0.7 keeps it simple — a hash-table is the obvious upgrade once
;;; named-graph counts exceed a few dozen.

(defstruct (dataset (:constructor %make-dataset)
                    (:print-function
                     (lambda (ds s d)
                       (declare (ignore d))
                       (format s "#<RDF-DATASET default=~D triples, ~D named>"
                               (graph-size (dataset-default-graph ds))
                               (length (dataset-named-graphs ds))))))
  "An RDF dataset: a default graph plus a collection of named
   graphs. Per RDF 1.1 §4. Used by the SPARQL evaluator to thread
   query scope through GRAPH clauses."
  (default-graph (make-graph) :type graph)
  (named-graphs nil :type list))   ; alist of (iri-string . graph)

(defun make-dataset (&key default-graph named-graphs)
  "Build a dataset.
     DEFAULT-GRAPH — defaults to a fresh empty graph
     NAMED-GRAPHS  — alist of (iri-string . graph)"
  (%make-dataset :default-graph (or default-graph (make-graph))
                 :named-graphs (or named-graphs nil)))

(defun dataset-named-graph (ds iri)
  "Return the named graph at IRI in DS, or NIL if not present."
  (cdr (assoc iri (dataset-named-graphs ds) :test #'string=)))

(defun dataset-add-named-graph (ds iri graph)
  "Add a named-graph entry to DS. If IRI already exists, replaces."
  (setf (dataset-named-graphs ds)
        (acons iri graph (remove iri (dataset-named-graphs ds)
                                  :key #'car :test #'string=)))
  ds)

(defmacro do-triples ((var graph) &body body)
  "Iterate VAR over GRAPH's triples in insertion-reverse order
   (most-recently-added first; reverse if you want oldest-first).
   Independent of index representation."
  `(dolist (,var (graph-triples ,graph))
     ,@body))

;;; ===================================================================
;;; Pattern matching — the API the indexes were built for
;;; ===================================================================
;;;
;;; SUBJECT / PREDICATE / OBJECT may each be a term (string IRI,
;;; blank-node, or literal) or NIL (wildcard). The function picks
;;; the most-selective index for the given pattern shape and
;;; iterates the matching bucket.

(defun graph-match (graph &key subject predicate object)
  "Return a list of triples matching the (SUBJECT, PREDICATE,
   OBJECT) pattern. NIL on any slot means 'any'. Returns triples
   in no particular order — callers that care should sort.

   Selects the index for the pattern shape:
     S+P     → SPO[s][p]                exact two-key bucket
     P+O     → POS[p][o]                exact two-key bucket
     S+O     → OSP[o][s]                exact two-key bucket
     S only  → union of SPO[s] inner buckets
     P only  → union of POS[p] inner buckets
     O only  → union of OSP[o] inner buckets
     all NIL → master list
     S+P+O   → SPO[s][p] filtered by o  exact triple lookup"
  (let ((s (and subject (term-key subject)))
        (p (and predicate (term-key predicate)))
        (o (and object (term-key object))))
    (cond
      ((and s p o)
       (let ((bucket (%index-get s p (graph-spo graph))))
         (remove-if-not
          (lambda (tr) (string= (term-key (triple-object tr)) o))
          bucket)))
      ((and s p) (copy-list (%index-get s p (graph-spo graph))))
      ((and p o) (copy-list (%index-get p o (graph-pos graph))))
      ((and s o) (copy-list (%index-get o s (graph-osp graph))))
      (s (collect-from-outer-bucket s (graph-spo graph)))
      (p (collect-from-outer-bucket p (graph-pos graph)))
      (o (collect-from-outer-bucket o (graph-osp graph)))
      (t (copy-list (graph-triples graph))))))

(defun collect-from-outer-bucket (top-key index)
  "Internal: flatten the outer bucket INDEX[top-key] (a hash-table
   keyed by inner-key, valued by lists of triples) into a single
   list. Used for one-key match patterns."
  (let ((inner (gethash top-key index))
        (out nil))
    (when inner
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (dolist (tr v) (push tr out)))
               inner))
    out))

(defun graph-find (graph &key subject predicate object)
  "Return the first triple matching the pattern, or NIL."
  (first (graph-match graph :subject subject :predicate predicate
                       :object object)))

(defun graph-contains-p (graph subject predicate object)
  "True iff GRAPH contains the triple (SUBJECT, PREDICATE, OBJECT).
   All three slots are required (this is exact-match existence,
   not pattern match). O(1) bucket lookup + O(k) bucket scan."
  (let ((sk (term-key subject))
        (pk (term-key predicate))
        (ok (term-key object)))
    (let ((bucket (%index-get sk pk (graph-spo graph))))
      (find ok bucket
            :key (lambda (tr) (term-key (triple-object tr)))
            :test #'string=))))

(defun graph-subjects (graph)
  "Return the list of distinct subject term-keys in GRAPH."
  (loop for k being the hash-keys of (graph-spo graph) collect k))

(defun graph-predicates (graph)
  "Return the list of distinct predicate IRIs in GRAPH."
  (loop for k being the hash-keys of (graph-pos graph) collect k))

(defun graph-objects (graph)
  "Return the list of distinct object term-keys in GRAPH."
  (loop for k being the hash-keys of (graph-osp graph) collect k))
