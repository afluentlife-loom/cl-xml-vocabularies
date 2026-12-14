;;;; tools/ontology-lint.lisp — inference as a lint over the committed ontology (internal record of 2026-12-08,
;;;; decision of 2026-12-08; internal record of 2026-12-08 question 5).
;;;;
;;;; RDFS domain and range INFER types; they do not check them. So the one thing inference is
;;;; good for here is showing what the ontology's own TBox makes of its ABox: saturate the three
;;;; files once under :rdfs (RDF:RDFS-SATURATED-COPY) and read every rdf:type the closure adds.
;;;; An added type is a finding when it says something the ontology did not mean:
;;;;
;;;;   :class-as-instance  the node is a class (rdfs:Class or owl:Class, or either side of
;;;;                       rdfs:subClassOf) and is typed into a class that is not a metaclass —
;;;;                       a property meant for a class whose domain names an instance class;
;;;;   :outside-asserted   the node has an asserted type and the added class is not one of its
;;;;                       superclasses — a sibling, as the 253 sections typed :SpecAnchor beside
;;;;                       their :SpecSection were (internal record of 2026-12-08);
;;;;   :untyped            the node has no asserted type; inference alone types it — a spec typed
;;;;                       :Spec only by a range, as internal record of 2026-12-08 found five in the citation graph.
;;;;
;;;; A type that is a superclass of an asserted one, and any metaclass (rdfs:Class,
;;;; rdfs:Resource, rdf:Property, rdfs:Datatype, rdfs:Literal, owl:Class), is what RDFS is for and
;;;; is never a finding. ontology-freshness's inference-lint cell wants none over the three files,
;;;; and its inference-lint-control cell wants FIXTURE's three shapes each found, so the lint can
;;;; be seen to fail (internal record of 2026-12-08 s4-lint.txt holds the arms: the base's files and the citation
;;;; graph). Its inference-lint-citation-graph cell wants none over the citation graph, read from the
;;;; Turtle terms-defined already rendered (ONTOLOGY-TERMS:*CITATION-TURTLE*), so the graph is not
;;;; built twice; internal record of 2026-12-08 (decision of 2026-12-08) declared the five specs it found there.

(defpackage #:ontology-lint
  (:use #:cl)
  (:local-nicknames (#:rdf #:cl-xml-vocabularies/rdf) (#:iri #:cl-xml-vocabularies/iri))
  (:export #:+files+ #:+fixture+ #:ontology-graph #:findings #:summary))

(in-package #:ontology-lint)

(defparameter +files+ '("docs/ontology/patterns.ttl" "docs/ontology/specs.ttl" "docs/ontology/anchors.ttl")
  "The committed ontology, read as docs/ontology/README.md reads it.")

(defparameter +fixture+
  "@prefix : <urn:ontology-lint:> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
:Top a rdfs:Class . :A a rdfs:Class ; rdfs:subClassOf :Top . :B a rdfs:Class ; rdfs:subClassOf :Top .
:p rdfs:domain :B . :x a :A ; :p \"v\" .
:q rdfs:domain :A . :C a rdfs:Class ; :q \"w\" .
:r rdfs:range :Top . :y :r :z .
:w a :A ."
  "The control: one node of each finding — :x typed :B beside its :A (:outside-asserted), the
   class :C typed :A, and so :Top (:class-as-instance, twice), :z typed :Top by a range alone
   (:untyped) — and :w, typed :Top as :A's superclass, which is not a finding.")

(defun ontology-graph (root &optional (files +files+))
  "FILES (relative to ROOT, a directory pathname) read as docs/ontology/README.md reads them —
   each with its revision base, so patterns.ttl's relative IRIs resolve — into one graph."
  (let ((g (rdf:make-graph)))
    (dolist (rel files g)
      (with-open-file (s (merge-pathnames rel root) :external-format :utf-8)
        (rdf:do-triples (tr (rdf:read-turtle s :base-iri (concatenate 'string (iri:revision-base) rel)))
          (rdf:graph-add-triple g (rdf:triple-subject tr) (rdf:triple-predicate tr)
                                (rdf:triple-object tr)))))))

(defparameter +type+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")

(defparameter +sub-class+ "http://www.w3.org/2000/01/rdf-schema#subClassOf")

(defparameter +metaclasses+
  '("http://www.w3.org/2000/01/rdf-schema#Class" "http://www.w3.org/2000/01/rdf-schema#Resource"
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#Property" "http://www.w3.org/2000/01/rdf-schema#Datatype"
    "http://www.w3.org/2000/01/rdf-schema#Literal" "http://www.w3.org/2002/07/owl#Class")
  "The classes whose membership RDFS hands to everything of a kind: never a finding.")

(defun %asserted (graph)
  "(values TYPES CLASSES) of GRAPH as asserted: TYPES maps a node to its non-meta rdf:types,
   CLASSES holds every node typed by a metaclass or on either side of rdfs:subClassOf."
  (let ((types (make-hash-table :test 'equal)) (classes (make-hash-table :test 'equal)))
    (rdf:do-triples (tr graph)
      (let ((s (rdf:triple-subject tr)) (p (rdf:triple-predicate tr)) (o (rdf:triple-object tr)))
        (cond ((and (equal p +type+) (member o +metaclasses+ :test #'equal))
               (setf (gethash s classes) t))
              ((equal p +type+) (push o (gethash s types)))
              ((equal p +sub-class+) (setf (gethash s classes) t (gethash o classes) t)))))
    (values types classes)))

(defun %superclasses (closure)
  "A table from each class to its superclasses in CLOSURE (rdfs:subClassOf, closed)."
  (let ((sup (make-hash-table :test 'equal)))
    (rdf:do-triples (tr closure)
      (when (equal (rdf:triple-predicate tr) +sub-class+)
        (push (rdf:triple-object tr) (gethash (rdf:triple-subject tr) sup))))
    sup))

(defun findings (graph)
  "What RDFS inference invents over GRAPH: a list of (RULE NODE CLASS), RULE one of
   :class-as-instance, :outside-asserted, :untyped (the file header). GRAPH is not changed."
  (let ((closure (rdf:rdfs-saturated-copy graph)) (found nil))
    (multiple-value-bind (types classes) (%asserted graph)
      (let ((sup (%superclasses closure)))
        (flet ((under-asserted-p (x b)
                 (some (lambda (a) (or (equal a b) (member b (gethash a sup) :test #'equal)))
                       (gethash x types))))
          (rdf:do-triples (tr closure)
            (let ((x (rdf:triple-subject tr)) (b (rdf:triple-object tr)))
              (when (and (equal (rdf:triple-predicate tr) +type+)
                         (not (member b +metaclasses+ :test #'equal))
                         (not (rdf:graph-contains-p graph x +type+ b)))
                (cond ((gethash x classes) (push (list :class-as-instance x b) found))
                      ((null (gethash x types)) (push (list :untyped x b) found))
                      ((not (under-asserted-p x b)) (push (list :outside-asserted x b) found)))))))))
    found))

(defun summary (findings &key (examples 3))
  "FINDINGS grouped by rule and class, one string each: `RULE CLASS: N — node, node …'."
  (let ((groups (make-hash-table :test 'equal)) (lines nil))
    (dolist (f findings) (push (second f) (gethash (list (first f) (third f)) groups)))
    (maphash (lambda (key nodes)
               (push (format nil "~(~a~) ~a: ~d — ~{~a~^, ~}~:[~; …~]" (first key) (second key)
                             (length nodes) (subseq nodes 0 (min examples (length nodes)))
                             (> (length nodes) examples))
                     lines))
             groups)
    (sort lines #'string<)))
