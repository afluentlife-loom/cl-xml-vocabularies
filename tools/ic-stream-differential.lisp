;;;; ic-stream-differential.lisp — identity constraints over events against the tree code
;;;;
;;;; Streamed validation step K3 (docs/backlog/streamed-validation.xhtml, Step
;;;; K, 2026-10-20). Each instance is judged three ways for xs:unique, xs:key and
;;;; xs:keyref (XSD 1.1 Part 1 §3.11.4):
;;;;
;;;;   :ORACLE  XSD::CHECK-IDENTITY-CONSTRAINTS (identity-constraints.lisp) over the
;;;;            built tree, each declaring element after its subtree, as
;;;;            VALIDATE-INSTANCE calls it
;;;;   :TREE    XSD:IC-CHECK-TREE, the IC-VALIDATOR fold tap on the tree driver
;;;;   :STREAM  XSD:IC-CHECK-STREAM, the same tap on a stream source
;;;;
;;;; all three with the same declaration resolver (XSD:DEFAULT-IC-RESOLVER) and
;;;; untyped key values, so what is compared is identity-constraint checking
;;;; alone: the same violation messages in the same order.
;;;;
;;;; THE TYPED READING (W2a, 2026-10-20): step K driven from step X's frames
;;;; (XSD:XSD-IC-VALIDATING-TAP, the stream driver's default) against
;;;; VALIDATE-INSTANCE on the built tree, both whole validations with typed
;;;; keys: the verdict and document violations, in order (JUDGE-TYPED). Its
;;;; control: typing must change some identity-constraint verdict against
;;;; the untyped oracle (`typed-differs-from-untyped').
;;;;
;;;; THE CORPUS:
;;;;   - the W3C XSD test suite's identity-constraint instance tests (ibm
;;;;     identityConstraint and xpathDefaultNSonKeyKeyRefUnique, ms
;;;;     IdentityConstraint_w3c, sun IdConstrDefs), the optional :XSDTESTS
;;;;     corpus of data/corpora.sexp (w3c/xsdtests at 7bc3365c: W3C Document
;;;;     Notice and License, 00COPYRIGHT; cached, never committed), through
;;;;     CORPUS-CACHE:CORPUS-ROOT — `tools/corpus.sh fill' fills it, and an
;;;;     unfilled cache is a DIC-SUITE-ABSENT line, not a silent zero;
;;;;   - the conformance corpora's schemas that declare identity constraints,
;;;;     each with every XML file beside it.
;;;; THE CONTROL: the stream again with a KEY that makes every value one value;
;;;; it must disagree somewhere, or the comparison could not see a difference.
;;;;
;;;;   (asdf:load-system :cl-xml-vocabularies/impl)
;;;;   (load "tools/ic-stream-differential.lisp")
;;;;   (ic-stream-differential:run)   ; => disagreements

(defpackage #:ic-stream-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:xsd #:cl-xml-vocabularies/xsd))
  (:export #:run #:judge #:oracle))

(in-package #:ic-stream-differential)

(defun oracle (root vocabularies)
  "The tree code: CHECK-IDENTITY-CONSTRAINTS at each element whose declaration
   (the shared resolver's) declares a constraint, after its subtree, paths in
   the validator's /name[n] form. Untyped (*IC-NODE-TYPES* NIL). The messages."
  (let ((resolver (xsd:default-ic-resolver vocabularies)) (found '()) (tables (list nil))
        (xsd::*ic-node-types* nil))
    (labels ((walk (e parent-decl path)
               (let ((decl (funcall resolver e parent-decl)) (counts '()))
                 (dolist (c (nav:child-nodes e))
                   (when (eq (nav:node-type c) :element)
                     (let* ((name (nav:qualified-name c)) (cell (assoc name counts :test #'string=)))
                       (if cell (incf (cdr cell)) (push (cons name 1) counts))
                       (walk c decl (format nil "~a/~a[~d]" path name (if cell (cdr cell) 1))))))
                 (when (and decl (xsd::element-decl-identity-constraints decl))
                   (xsd::check-identity-constraints
                    e decl path (lambda (fmt &rest args) (push (apply #'format nil fmt args) found)) tables)))))
      (let ((r (nav:document-element root)))
        (when r (walk r nil (format nil "/~a[1]" (nav:qualified-name r))))))
    (reverse found)))

(defun %messages (violations) (mapcar #'nav::violation-message violations))

(defun %reading (thunk)
  (handler-case (funcall thunk) (error (e) (list :refused (princ-to-string e)))))

(defun %vocabularies (schema-paths)
  "SCHEMA-PATHS walked into a vocabulary scope of their own, or NIL when one
   cannot be read (a schema test the suite expects invalid, mostly)."
  (let ((xsd:*vocabulary-scope* (xsd:make-vocabulary-scope)))
    (handler-case
        (handler-bind ((warning #'muffle-warning))
          ;; WALK-XSD-ELEMENT runs the post-walk pipeline (canonical types,
          ;; the registry's declarations), as fn:xsd-validator's schemas are
          ;; read; WALK-XSD-FILE alone leaves the registry empty
          (values (mapcar (lambda (p)
                            (xsd:walk-xsd-element (nav:document-element (nav:parse-xml p)) :base-path p))
                          schema-paths)
                  xsd:*vocabulary-scope*))
      (error () nil))))

(defun judge (schema-paths instance-path &key key)
  "(values ORACLE TREE STREAM) for INSTANCE-PATH under SCHEMA-PATHS: each the
   list of messages, or (:REFUSED WHY); NIL for all three when the schemas
   cannot be read."
  (multiple-value-bind (vocabularies scope) (%vocabularies schema-paths)
    (when vocabularies
      (let ((xsd:*vocabulary-scope* scope))
        (values (%reading (lambda () (oracle (nav:parse-xml instance-path) vocabularies)))
                (%reading (lambda () (%messages (xsd:ic-check-tree (nav:parse-xml instance-path) vocabularies :key key))))
                (%reading (lambda () (%messages (xsd:ic-check-stream instance-path vocabularies :key key)))))))))

(defun judge-typed (schema-paths instance-path)
  "(values TREE STREAM) for INSTANCE-PATH under SCHEMA-PATHS, TYPED (W2a,
   2026-10-20): the whole validation, VALIDATE-INSTANCE's frames on the
   built tree (typed keys, *IC-NODE-TYPES*) against XSD-VALIDATE-STREAM's
   default tap, step K driven from step X's frames (XSD-IC-VALIDATING-TAP).
   Each (VIOLATIONS DOCUMENT-VIOLATIONS), or (:REFUSED WHY); NIL for both
   when the schemas cannot be read."
  (multiple-value-bind (vocabularies scope) (%vocabularies schema-paths)
    (when vocabularies
      (let ((xsd:*vocabulary-scope* scope))
        (flet ((two (thunk)
                 (%reading (lambda () (let ((r (multiple-value-list (funcall thunk))))
                                        (list (first r) (fourth r)))))))
          (values (two (lambda () (xsd:validate-instance (nav:parse-xml instance-path) vocabularies)))
                  (two (lambda () (xsd::xsd-validate-stream instance-path vocabularies)))))))))

(defun %ic-messages (reading)
  "The identity-constraint complaints of a typed READING's violations: those
   in CHECK-IDENTITY-CONSTRAINTS's four words (identity-constraints.lisp)."
  (and (consp reading) (not (eq (first reading) :refused))
       (remove-if-not (lambda (m)
                        (some (lambda (words) (search words m))
                              '("duplicate value" "is no value of the key"
                                "a selected element lacks a field" "a field selects more than one node")))
                      (first reading))))

(defun %attr (e local)
  (loop for a in (nav:attributes e) when (equal (nav:local-name a) local) return (nav:string-value a)))

(defun %children (e local)
  (loop for c in (nav:child-nodes e)
        when (and (eq (nav:node-type c) :element) (equal (nav:local-name c) local)) collect c))

(defparameter *suite-sets*
  '("ibmMeta/identityConstraint.testSet" "ibmMeta/xpathDefaultNSonKeyKeyRefUnique.testSet"
    "msMeta/IdentityConstraint_w3c.xml" "sunMeta/IdConstrDefs.testSet")
  "The identity-constraint test sets of the W3C XML Schema test suite.")

(defun suite-cases (&key (stream *standard-output*))
  "(NAME SCHEMA-PATHS INSTANCE-PATH EXPECTED) per identity-constraint instance test,
   from the :XSDTESTS corpus (data/corpora.sexp, an optional one); NIL, saying
   so on STREAM, when it has not been filled (tools/corpus.sh fill)."
  (let ((root (corpus-cache:corpus-root :xsdtests)) (out '()))
    (unless (probe-file (merge-pathnames (first *suite-sets*) root))
      (format stream "~&DIC-SUITE-ABSENT the :xsdtests corpus is not filled (~a); its ~d sets are not judged~%"
              (namestring root) (length *suite-sets*))
      (return-from suite-cases nil))
    (dolist (set *suite-sets* (nreverse out))
      (let* ((path (merge-pathnames set root)) (doc (nav:parse-xml path)))
        (dolist (g (%children (nav:document-element doc) "testGroup"))
          (let ((schemas (loop for st in (%children g "schemaTest")
                               append (loop for sd in (%children st "schemaDocument")
                                            collect (merge-pathnames (%attr sd "href") path)))))
            (dolist (it (%children g "instanceTest"))
              (let ((inst (first (%children it "instanceDocument")))
                    (expected (first (%children it "expected"))))
                (when inst
                  (push (list (%attr it "name") schemas (merge-pathnames (%attr inst "href") path)
                              (and expected (%attr expected "validity")))
                        out))))))))))

(defun %declares-identity-constraint-p (xsd-path)
  "Does the schema document at XSD-PATH hold an xs:unique, xs:key or xs:keyref?"
  (handler-case
      (labels ((walk (e)
                 (or (and (equal (nav:namespace-uri e) "http://www.w3.org/2001/XMLSchema")
                          (member (nav:local-name e) '("unique" "key" "keyref") :test #'equal))
                     (some (lambda (c) (and (eq (nav:node-type c) :element) (walk c))) (nav:child-nodes e)))))
        (walk (nav:document-element (nav:parse-xml xsd-path))))
    (error () nil)))

(defun corpus-cases ()
  "(NAME (SCHEMA) INSTANCE NIL) for each conformance-corpus schema declaring an
   identity constraint, with every XML file in its directory."
  (let ((out '()))
    (dolist (corpus '(:xslt30-test :qt3tests :qt4tests :xslt40-test) (nreverse out))
      (let ((d (corpus-cache:corpus-root corpus)))
        (dolist (xsd (directory (merge-pathnames "**/*.xsd" d)))
          (when (%declares-identity-constraint-p xsd)
            (dolist (xml (directory (make-pathname :name :wild :type "xml" :defaults xsd)))
              (push (list (format nil "~(~a~)/~a" corpus (enough-namestring xml d)) (list xsd) xml nil) out))))))))

(defparameter +typed-arbitrated+
  '("idF016.i" "idF017.i" "idG011.i" "idG012.i" "idZ011_a.i")
  "Typed-reading disagreements ARBITRATED for the stream (W2a, 2026-10-20):
   each instance is invalid in the W3C suite by a duplicate DEFAULTED
   attribute — `defaulted as described in Attribute Default Value' (XSD 1.1
   Part 1 §3.4.5.1), among E.[attributes] of the post-schema-validation
   infoset — which the stream's tap sees (its provisional annotation lets the
   schema-aware layer materialize the default) and VALIDATE-INSTANCE's
   CHECK-IDENTITY-CONSTRAINTS, run on an unannotated tree, does not. The tree
   is the side the suite contradicts; it is not changed here. RUN counts one
   apart only while the suite expects it invalid and the stream finds an
   identity-constraint violation in it.")

(defun run (&key (stream *standard-output*))
  "Every case three ways, then the control. Prints DIC lines and every
   disagreement; returns the number of disagreements (the control's not
   counted, but it must find one)."
  (let ((cases (append (suite-cases :stream stream) (corpus-cases)))
        (counts (make-hash-table :test 'equal)) (disagreements 0) (control 0) (judged 0) (with-findings 0)
        (suite (make-hash-table :test 'equal)) (typed-suite (make-hash-table :test 'equal)) (typed-differs 0))
    (dolist (c cases)
      (destructuring-bind (name schemas instance expected) c
        (multiple-value-bind (oracle tree streamed) (judge schemas instance)
          (cond
            ((and (null oracle) (null tree) (null streamed)
                  (null (%vocabularies schemas)))
             (incf (gethash :schema-unread counts 0)))
            (t
             (incf judged)
             (when (and (consp oracle) (not (eq (first oracle) :refused)) oracle) (incf with-findings))
             ;; informational: the tree code's identity-constraint findings
             ;; against the suite's own expected validity (an instance may be
             ;; invalid for a reason that is no identity constraint's)
             (when expected
               (let ((verdict (if (and (consp oracle) (not (eq (first oracle) :refused))) :ic-findings :none)))
                 (incf (gethash (list expected verdict) suite 0))
                 (when (or (and (equal expected "valid") (eq verdict :ic-findings))
                           (and (equal expected "invalid") (eq verdict :none)))
                   (format stream "~&DIC-SUITE-CASE ~a expected ~a, tree code ~(~a~)~@[: ~s~]~%"
                           name expected verdict (and (eq verdict :ic-findings) (first oracle))))))
             (dolist (side (list (cons :tree tree) (cons :stream streamed)))
               (if (equal oracle (cdr side))
                   (incf (gethash (list (car side) :agree) counts 0))
                   (progn (incf disagreements)
                          (incf (gethash (list (car side) :disagree) counts 0))
                          (format stream "~&DIC-DISAGREE ~(~a~) ~a~%  oracle ~s~%  ~(~a~) ~s~%"
                                  (car side) name oracle (car side) (cdr side)))))
             ;; the control: every key one value
             (multiple-value-bind (o tr st) (judge schemas instance :key (lambda (s n) (declare (ignore s n)) '(:one)))
               (declare (ignore tr))
               (unless (equal o st) (incf control)))
             ;; the typed reading (W2a): the whole validation, tree against stream
             (multiple-value-bind (tree-typed stream-typed) (judge-typed schemas instance)
               (cond
                 ((equal tree-typed stream-typed)
                  (incf (gethash (list :typed :agree) counts 0)))
                 ((and (member name +typed-arbitrated+ :test #'equal) (equal expected "invalid")
                       (%ic-messages stream-typed) (null (%ic-messages tree-typed)))
                  (incf (gethash (list :typed :arbitrated) counts 0))
                  (format stream "~&DIC-ARBITRATED typed ~a: the stream sees a defaulted attribute (+TYPED-ARBITRATED+) ~s~%"
                          name (first (%ic-messages stream-typed))))
                 (t (incf disagreements)
                          (incf (gethash (list :typed :disagree) counts 0))
                          (format stream "~&DIC-DISAGREE typed ~a~%  tree ~s~%  stream ~s~%"
                                  name tree-typed stream-typed)))
               (let ((typed-ic (%ic-messages tree-typed)))
                 ;; the typed reading's control: typing must change some
                 ;; verdict (the untyped oracle's paths are /name[n], the
                 ;; frames' /name, so verdicts are compared, not messages)
                 (unless (eq (null typed-ic)
                             (null (and (consp oracle) (not (eq (first oracle) :refused)) oracle)))
                   (incf typed-differs))
                 (when expected
                   (let ((verdict (if typed-ic :ic-findings :none)))
                     (incf (gethash (list expected verdict) typed-suite 0))
                     (when (or (and (equal expected "valid") (eq verdict :ic-findings))
                               (and (equal expected "invalid") (eq verdict :none)))
                       (format stream "~&DIC-TYPED-SUITE-CASE ~a expected ~a, typed ~(~a~)~@[: ~s~]~%"
                               name expected verdict (first typed-ic))))))))))))
    (maphash (lambda (k v) (format stream "~&DIC ~s ~d~%" k v)) counts)
    (maphash (lambda (k v) (format stream "~&DIC-SUITE expected ~a, tree code ~(~a~): ~d~%" (first k) (second k) v)) suite)
    (maphash (lambda (k v) (format stream "~&DIC-TYPED-SUITE expected ~a, typed ~(~a~): ~d~%" (first k) (second k) v)) typed-suite)
    (format stream "~&DIC-TOTAL cases ~d judged ~d with-findings ~d disagreements ~d control-disagrees ~d typed-differs-from-untyped ~d~%"
            (length cases) judged with-findings disagreements control typed-differs)
    (when (zerop control)
      (format stream "~&DIC-VACUOUS the control found no disagreement in ~d judged cases: 0 disagreements says nothing~%"
              judged))
    disagreements))
