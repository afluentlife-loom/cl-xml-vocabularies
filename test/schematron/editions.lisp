;;;; test/schematron/editions.lisp — what changed between Schematron
;;;; editions, read from the editions' own RELAX NG compact schemas
;;;; (test/schematron/editions/{2016,2020,2025}/) by this engine's RELAX NG
;;;; reader, and whether the delta ledger (src/schematron/deltas.xml) claims
;;;; every change.
;;;;
;;;; An element's MODEL is its content after RELAX NG simplification (§4),
;;;; with every reference to another element written as that element's
;;;; name — so a model changes only when what the element may contain or
;;;; carry changes, never because a define was renamed or reordered.
;;;; Choices and interleaves are sorted (a | b = b | a). One name can have
;;;; several models (2025's rule is a rule and an abstract rule): the set is
;;;; compared.
;;;;
;;;; The guard: every element ADDED, REMOVED or CHANGED between two
;;;; consecutive editions must be named by a ledger delta for that
;;;; transition (<touches element="…"/>). A claim that names an element the
;;;; transition did not change is reported too — a ledger that says more
;;;; than the schemas show is as stale as one that says less.

(defpackage #:schematron-editions
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:models #:transition #:check))

(in-package #:schematron-editions)

(defparameter *here* (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*)))
(defparameter *editions* '("2016" "2020" "2025"))
(defparameter *schemas* '("schematron" "svrl"))

(defun nc-string (nc)
  (case (first nc)
    (:name (if (string= (second nc) "") (third nc) (format nil "{~a}~a" (second nc) (third nc))))
    (t (format nil "~(~s~)" nc))))

(defun canon (p names)
  "P with element refs as their names, datatypes as (LIB NAME), commutative
   operators flattened and sorted."
  (labels ((flat (op p) (if (eq (first p) op) (append (flat op (second p)) (flat op (third p))) (list (c p))))
           (c (p)
             (case (first p)
               (:ref (list :element (gethash (second p) names)))
               ((:choice :interleave) (cons (first p) (sort (flat (first p) p) #'string< :key #'prin1-to-string)))
               (:group (list :group (c (second p)) (c (third p))))
               ((:one-or-more :list) (list (first p) (c (second p))))
               (:attribute (list :attribute (nc-string (second p)) (c (third p))))
               (:data (list :data (rng::dt-library (second p)) (rng::dt-name (second p))
                            (sort (copy-list (third p)) #'string< :key #'car) (and (fourth p) (c (fourth p)))))
               (:value (list :value (rng::dt-library (second p)) (rng::dt-name (second p)) (third p)))
               (t p))))
    (c p)))

(defun models (edition schema)
  "Hash: element name -> sorted list of its models, for SCHEMA of EDITION."
  (let* ((path (merge-pathnames (format nil "editions/~a/~a.rnc" edition schema) *here*))
         (out (make-hash-table :test 'equal)))
    (rng::with-schema-state
      (rng::simplify-schema (rng::compact-root (uiop:read-file-string path)) (namestring path))
      (let ((names (make-hash-table :test 'equal)))
        (maphash (lambda (k v) (setf (gethash k names) (nc-string (second v)))) rng::*element-defines*)
        (maphash (lambda (k v) (push (prin1-to-string (canon (third v) names)) (gethash (gethash k names) out)))
                 rng::*element-defines*)))
    (maphash (lambda (k v) (setf (gethash k out) (sort (remove-duplicates v :test #'string=) #'string<))) out)
    out))

(defun transition (from to schema)
  "(values ADDED REMOVED CHANGED) element names, FROM -> TO."
  (let ((a (models from schema)) (b (models to schema)) added removed changed)
    (maphash (lambda (k v) (multiple-value-bind (w found) (gethash k a)
                             (cond ((not found) (push k added))
                                   ((not (equal v w)) (push k changed)))))
             b)
    (maphash (lambda (k v) (declare (ignore v)) (unless (nth-value 1 (gethash k b)) (push k removed))) a)
    (values (sort added #'string<) (sort removed #'string<) (sort changed #'string<))))

(defun vocabulary (models)
  "(values ATTRIBUTES CHILDREN): the attribute and element names a set of
   model strings mention (element references are not descended into)."
  (let (atts kids)
    (labels ((walk (x) (when (consp x)
                         (case (first x)
                           (:attribute (pushnew (second x) atts :test #'equal) (walk (third x)))
                           (:element (pushnew (second x) kids :test #'equal))
                           (t (mapc #'walk (rest x)))))))
      (dolist (m models) (walk (read-from-string m))))
    (values (sort atts #'string<) (sort kids #'string<))))

(defun explain (from to schema)
  "For each changed element: attributes and children gained and lost, or
   :TYPE-ONLY when the names are the same and only a type or structure moved."
  (let ((a (models from schema)) (b (models to schema)))
    (multiple-value-bind (added removed changed) (transition from to schema)
      (declare (ignore removed))
      (loop for e in (append added changed)
            collect (multiple-value-bind (ab kb) (vocabulary (gethash e b))
                      (multiple-value-bind (aa ka) (vocabulary (gethash e a))
                        (let ((d (list :+att (set-difference ab aa :test #'equal) :-att (set-difference aa ab :test #'equal)
                                       :+child (set-difference kb ka :test #'equal) :-child (set-difference ka kb :test #'equal))))
                          (list* e (if (every #'null (loop for (nil v) on d by #'cddr collect v)) (list :type-only) d)))))))))

;;; ---------------------------------------------------------------------------
;;; The guard over src/schematron/deltas.xml

(defparameter +ledger-ns+ "urn:x-cl-xml-vocabularies:schematron-deltas")
(defparameter *prefixes* '(("sch" . "http://purl.oclc.org/dsdl/schematron") ("svrl" . "http://purl.oclc.org/dsdl/svrl")))

(defun xpath (expr node)
  (let ((v (ev:evaluate-xpath (coerce expr '(simple-array character (*)))
                              :environment (ev:make-environment :context-item node
                                                                :namespace-bindings (acons "d" +ledger-ns+ nil)))))
    (if (listp v) v (list v))))

(defun schema-uri (schema)
  "The namespace of SCHEMA's elements (schematron -> sch's, svrl -> svrl's)."
  (cdr (assoc (if (string= schema "schematron") "sch" schema) *prefixes* :test #'string=)))

(defun clark (prefixed)
  "sch:rule -> {uri}rule, the form MODELS keys by."
  (let* ((colon (position #\: prefixed)) (uri (cdr (assoc (subseq prefixed 0 colon) *prefixes* :test #'string=))))
    (format nil "{~a}~a" uri (subseq prefixed (1+ colon)))))

(defun check (&key (ledger (merge-pathnames "../../src/schematron/deltas.xml" *here*))
                   (cases (list (merge-pathnames "conformance/" *here*) (merge-pathnames "cases-2025/" *here*))) verbose)
  "(values PASS FAIL). One check per edition transition and schema (every
   change claimed, every claim a change), one per implemented row (its
   test cases exist), one per schema-evidence row (it claims something)."
  (let* ((doc (nav:parse-file-with-base-uri ledger)) (pass 0) (fail 0)
         (case-ids (loop for dir in cases append (mapcar #'pathname-name (directory (merge-pathnames "**/*.xml" dir))))))
    (flet ((note (ok fmt &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args))))
      (loop for (from to) on *editions* while to
            do (dolist (schema *schemas*)
                 (multiple-value-bind (added removed changed) (transition from to schema)
                   (let* ((moved (append added removed changed))
                          (claimed (remove-if-not (lambda (e) (search (format nil "~a}" (schema-uri schema)) e))
                                                  (mapcar #'clark
                                                          (xpath (format nil "distinct-values(//d:delta[@from='~a'][@to='~a'][@evidence='schema']/d:touches/@element/string())" from to) doc))))
                          (unclaimed (set-difference moved claimed :test #'string=))
                          (overclaimed (set-difference claimed moved :test #'string=)))
                     (note (and (null unclaimed) (null overclaimed))
                           "~a ~a->~a: ~d element(s) moved~@[; UNCLAIMED ~{~a~^ ~}~]~@[; CLAIMED BUT UNCHANGED ~{~a~^ ~}~]"
                           schema from to (length moved) unclaimed overclaimed)))))
      (dolist (row (xpath "//d:delta[d:status/@value='implemented']" doc))
        (let* ((id (first (xpath "string(@id)" row)))
               (tests (xpath "d:status/d:test/@case/string()" row))
               (missing (remove-if (lambda (c) (member c case-ids :test #'string=)) tests)))
          (note (and tests (null missing)) "~a: implemented, ~d test case(s)~@[; MISSING ~{~a~^ ~}~]" id (length tests) missing)))
      ;; every case of our own 2025 set is cited by the row it tests
      (let* ((own (mapcar #'pathname-name (directory (merge-pathnames "cases-2025/*.xml" *here*))))
             (cited (xpath "//d:test/@case/string()" doc))
             (uncited (remove-if (lambda (c) (member c cited :test #'string=)) own)))
        (note (null uncited) "~d cases-2025 case(s) cited by the ledger~@[; UNCITED ~{~a~^ ~}~]" (length own) uncited))
      (dolist (row (xpath "//d:delta[@evidence='schema']" doc))
        ;; :TRUE / :FALSE are both non-NIL: compare, never test Lisp truth
        (note (eq (first (xpath "exists(d:touches)" row)) :true)
              "~a: schema evidence claims its elements" (first (xpath "string(@id)" row)))))
    (format t "~&  Schematron edition deltas: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
