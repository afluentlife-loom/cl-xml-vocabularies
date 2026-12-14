;;;; walker-tests.lisp — Smoke tests for walk-schema.
;;;;
;;;; Each case builds an s-xsd tree by hand (rather than via the #X
;;;; reader) so the tests don't depend on the reader being loaded.
;;;; The tree shape mirrors what #X produces; if #X changes shape,
;;;; these tests will fail and flag the divergence.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Tree-building helpers — mirror what #X(...) produces
;;; ===================================================================

(defun xs (name)
  "Intern LOCAL in the xs vocabulary package (preserves case)."
  (let ((*readtable* (copy-readtable)))
    (setf (readtable-case *readtable*) :preserve)
    (intern name (find-package "com.afluentlife.xs"))))

(defun xmlns-sym (name)
  "Intern NAME in the xmlns package (for xmlns / xmlns:prefix attr keys)."
  (let ((*readtable* (copy-readtable)))
    (setf (readtable-case *readtable*) :preserve)
    (intern name (find-package "com.afluentlife.xmlns"))))

(defparameter +xs-uri+ "http://www.w3.org/2001/XMLSchema")
(defparameter +demo-uri+ "http://example.com/demo")

;;; ===================================================================
;;; Cases
;;; ===================================================================

;;; -------------------------------------------------------------------
;;; Step C bite 7 (sub-arc 4) — walker subsumption demonstration
;;; -------------------------------------------------------------------
;;;
;;; Tests that walk-xsd-form (symbol-walker via sxml-navigator)
;;; produces a canonical type registry equivalent to walker.lisp's
;;; walk-schema for the same s-xsd input. Restricted to schemas
;;; in the supported subset — no anonymous inline types,
;;; attributeGroup refs, group refs, wildcards, or cross-namespace
;;; element refs (all filed). Within that subset, the two paths
;;; should agree on type-set membership and per-type base
;;; resolution.

(defun build-test-s-xsd-form ()
  "Construct a small s-xsd tree exercising both simple and complex
   types in the symbol-walker-supported subset. Returns the tree."
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+demo-uri+))
    (,(xs "simpleType")
     ((,(xs "name") . "Percent"))
     (,(xs "restriction")
      ((,(xs "base") . "xs:decimal"))
      (,(xs "minInclusive") ((,(xs "value") . "0")))
      (,(xs "maxInclusive") ((,(xs "value") . "100")))))
    (,(xs "complexType")
     ((,(xs "name") . "Item"))
     (,(xs "sequence")
      (,(xs "element") ((,(xs "name") . "name")
                        (,(xs "type") . "xs:string"))))
     (,(xs "attribute") ((,(xs "name") . "id")
                         (,(xs "type") . "xs:string"))))))

(defun test-walk-xsd-form-builds-simple-type ()
  (format t "~%=== walk-xsd-form: simple type round-trips through canonical model ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((tree (build-test-s-xsd-form))
         (vocab (xsd:walk-xsd-form tree))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (percent (xsd:find-type registry
                                 (xsd:make-qname +demo-uri+ "Percent"))))
    (check "Percent reachable via per-vocab registry"
           (not (null percent)) t)
    (check "Percent is xsd-atomic-type"
           (typep percent 'xsd:xsd-atomic-type) t)
    (check "Percent's base is xs:decimal"
           (xsd:qname-local
             (xsd:xsd-type-qname (xsd:xsd-type-base percent)))
           "decimal")))

(defun test-walk-xsd-form-builds-complex-type ()
  (format t "~%=== walk-xsd-form: complex type with attribute + sequence ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((tree (build-test-s-xsd-form))
         (vocab (xsd:walk-xsd-form tree))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (item (xsd:find-type registry
                              (xsd:make-qname +demo-uri+ "Item"))))
    (check "Item reachable via per-vocab registry"
           (not (null item)) t)
    (check "Item is xsd-complex-type"
           (typep item 'xsd:xsd-complex-type) t)
    (check "Item has one attribute-use"
           (length (xsd:xsd-complex-type-attribute-uses item)) 1)
    (check "Item has a content-model particle"
           (typep (xsd:xsd-complex-type-content-model item)
                  'xsd:xsd-particle) t)))

(defun test-walk-xsd-form-matches-walk-schema ()
  (format t "~%=== walk-xsd-form ↔ walk-schema differential ===~%")
  ;; Same tree, walked two ways. The set of type local-names in
  ;; the target namespace should match between walker.lisp's
  ;; xsd-registry and symbol-walker's per-vocab registry. This is
  ;; the load-bearing subsumption proof — the new path produces
  ;; a registry equivalent to the old path's for the supported
  ;; subset.
  (xsd:clear-vocabulary-registry)
  (let* ((tree (build-test-s-xsd-form))
         (legacy-registry (xsd:walk-schema tree))
         (legacy-types
           (loop for qname being the hash-keys of
                   (xsd::registry-types legacy-registry)
                 when (equal (xsd:qname-namespace qname) +demo-uri+)
                   collect (xsd:qname-local qname))))
    (xsd:clear-vocabulary-registry)
    (let* ((vocab (xsd:walk-xsd-form tree))
           (new-registry (xsd:xsd-vocabulary-registry vocab))
           (new-types
             (loop for qname being the hash-keys of
                     (xsd::registry-types new-registry)
                   when (equal (xsd:qname-namespace qname) +demo-uri+)
                     collect (xsd:qname-local qname))))
      (check "legacy registry has Percent"
             (not (null (member "Percent" legacy-types :test #'equal))) t)
      (check "legacy registry has Item"
             (not (null (member "Item" legacy-types :test #'equal))) t)
      (check "new registry has Percent"
             (not (null (member "Percent" new-types :test #'equal))) t)
      (check "new registry has Item"
             (not (null (member "Item" new-types :test #'equal))) t)
      (check "type-set membership matches between paths"
             (and (subsetp legacy-types new-types :test #'equal)
                  (subsetp new-types legacy-types :test #'equal))
             t))))

(defun test-walk-simple-restriction ()
  (format t "~%=== walker: xs:simpleType / xs:restriction with facets ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "simpleType")
              ((,(xs "name") . "Percent"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:decimal"))
               (,(xs "minInclusive") ((,(xs "value") . "0")))
               (,(xs "maxInclusive") ((,(xs "value") . "100")))))))
         (registry (xsd:walk-schema tree))
         (percent (xsd:find-type registry
                                 (xsd:make-qname +demo-uri+ "Percent"))))
    (check "Percent registered" (not (null percent)) t)
    (check "Percent is atomic"
           (and percent (typep percent 'xsd:xsd-atomic-type)) t)
    (check "Percent base is xs:decimal"
           (and percent
                (xsd:qname= (xsd:xsd-type-qname
                             (xsd:xsd-type-base percent))
                            (xsd:xs-qname "decimal")))
           t)
    (check "Percent min-inclusive = \"0\""
           (and percent
                (cdr (assoc :min-inclusive
                            (xsd:xsd-atomic-type-facets percent))))
           "0")
    (check "Percent max-inclusive = \"100\""
           (and percent
                (cdr (assoc :max-inclusive
                            (xsd:xsd-atomic-type-facets percent))))
           "100")
    (check "Percent's primitive is xs:decimal (inherited via base)"
           (and percent
                (xsd:qname= (xsd:xsd-type-qname
                             (xsd:xsd-atomic-type-primitive percent))
                            (xsd:xs-qname "decimal")))
           t)
    (check "effective fraction-digits walks to xs:integer? NO — base is xs:decimal not xs:integer"
           (xsd:xsd-facet-effective percent :fraction-digits)
           nil)))

(defun test-walk-enumeration ()
  (format t "~%=== walker: enumeration facets collect as list ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "simpleType")
              ((,(xs "name") . "Status"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "enumeration") ((,(xs "value") . "active")))
               (,(xs "enumeration") ((,(xs "value") . "inactive")))
               (,(xs "enumeration") ((,(xs "value") . "pending")))))))
         (registry (xsd:walk-schema tree))
         (status (xsd:find-type registry
                                (xsd:make-qname +demo-uri+ "Status")))
         (enums (and status
                     (mapcar #'cdr
                             (remove :enumeration
                                     (xsd:xsd-atomic-type-facets status)
                                     :key #'car :test-not #'eq)))))
    (check "Status registered" (not (null status)) t)
    (check "three enumeration facets captured"
           (length enums) 3)
    (check "enumerations preserve lexical order"
           enums '("active" "inactive" "pending"))))

(defun test-walk-list ()
  (format t "~%=== walker: xs:list with itemType ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "simpleType")
              ((,(xs "name") . "IdList"))
              (,(xs "list")
               ((,(xs "itemType") . "xs:ID"))))))
         (registry (xsd:walk-schema tree))
         (idlist (xsd:find-type registry
                                (xsd:make-qname +demo-uri+ "IdList"))))
    (check "IdList registered" (not (null idlist)) t)
    (check "IdList is xsd-list-type"
           (and idlist (typep idlist 'xsd:xsd-list-type)) t)
    (check "IdList item-type is xs:ID"
           (and idlist
                (xsd:qname= (xsd:xsd-type-qname
                             (xsd:xsd-list-type-item-type idlist))
                            (xsd:xs-qname "ID")))
           t)))

(defun test-walk-union ()
  (format t "~%=== walker: xs:union with memberTypes ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "simpleType")
              ((,(xs "name") . "IntOrString"))
              (,(xs "union")
               ((,(xs "memberTypes") . "xs:integer xs:string"))))))
         (registry (xsd:walk-schema tree))
         (union (xsd:find-type registry
                               (xsd:make-qname +demo-uri+ "IntOrString"))))
    (check "IntOrString registered" (not (null union)) t)
    (check "IntOrString is xsd-union-type"
           (and union (typep union 'xsd:xsd-union-type)) t)
    (check "two member types"
           (and union (length (xsd:xsd-union-type-member-types union)))
           2)
    (check "first member is xs:integer"
           (and union
                (xsd:qname= (xsd:xsd-type-qname
                             (first (xsd:xsd-union-type-member-types union)))
                            (xsd:xs-qname "integer")))
           t)
    (check "second member is xs:string"
           (and union
                (xsd:qname= (xsd:xsd-type-qname
                             (second (xsd:xsd-union-type-member-types union)))
                            (xsd:xs-qname "string")))
           t)))

(defun test-walk-references-own-schema ()
  (format t "~%=== walker: declared types reference each other (same schema) ===~%")
  ;; `Score` restricts xs:decimal; `ScoreList` lists `Score`. Forward
  ;; reference avoided — Score is declared first.
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "simpleType")
              ((,(xs "name") . "Score"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:decimal"))
               (,(xs "minInclusive") ((,(xs "value") . "0")))
               (,(xs "maxInclusive") ((,(xs "value") . "100")))))
             (,(xs "simpleType")
              ((,(xs "name") . "ScoreList"))
              (,(xs "list")
               ((,(xs "itemType") . "demo:Score"))))))
         (registry (xsd:walk-schema tree))
         (score (xsd:find-type registry
                               (xsd:make-qname +demo-uri+ "Score")))
         (score-list (xsd:find-type registry
                                    (xsd:make-qname +demo-uri+ "ScoreList"))))
    (check "Score registered" (not (null score)) t)
    (check "ScoreList registered" (not (null score-list)) t)
    ;; Guarded so an unregistered ScoreList fails THIS check rather
    ;; than crashing the whole suite run with a no-applicable-method
    ;; on NIL (which is how the 2026-06-12 xmlns-bindings regression
    ;; presented — every other xsd test's result was lost with it).
    (check "ScoreList item-type is Score (same object)"
           (and score-list
                (typep score-list 'xsd:xsd-list-type)
                (eq (xsd:xsd-list-type-item-type score-list) score))
           t)))

;;; test-walk-error-cases removed in Step C bite 9b: walker.lisp's
;;; deep-walk machinery (which raised xsd-walk-error on malformed
;;; schemas) was deleted. walk-schema is now a thin wrapper around
;;; walk-xsd-form, which has lenient-walking semantics — malformed
;;; schemas yield empty / partial registries rather than fail-fast
;;; errors. The fail-fast contract was useful for development but
;;; not load-bearing for any production consumer; filed as a
;;; possible future "strict mode" if needed.

(defun test-walk-builtin-fallthrough ()
  (format t "~%=== walker: built-in registry accessible via parent fallthrough ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "simpleType")
              ((,(xs "name") . "SmallInt"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:short"))))))
         (registry (xsd:walk-schema tree)))
    (check "xs:short (built-in) resolvable via parent fallthrough"
           (not (null (xsd:find-type registry (xsd:xs-qname "short"))))
           t)
    (check "SmallInt's base IS the built-in xs:short object"
           (let ((small (xsd:find-type registry
                                       (xsd:make-qname +demo-uri+ "SmallInt")))
                 (builtin-short (xsd:find-type xsd:*builtin-registry*
                                               (xsd:xs-qname "short"))))
             (eq (xsd:xsd-type-base small) builtin-short))
           t)))

(defun test-w3c-src-resolve-clause-4-1 ()
  "XSD 1.1 Part 1 §3.17.6.2 QName resolution (Schema Document), clause
   4.1, gated by two W3C schemas (internal record of 2026-11-15, decision of 2026-11-14): a QName whose
   namespace name is absent resolves only in a document with no
   targetNamespace (4.1.1) or with an xs:import with no namespace (4.1.2).
   idC017a (msData/identityConstraint, the xsdtests corpus) has
   targetNamespace diffNS and refer=\"keyName\" with no default namespace;
   idC019, no targetNamespace, imports it and declares a no-namespace key
   keyName itself, and the W3C suite expects it invalid (bug 4057). Each
   is walked in a fresh scope: lenient, its keyref left out with clause
   4.1's words; under *STRICT-READINGS*, refused CXSR0002. Before
   internal record of 2026-11-14 (decision of 2026-11-14) idC017a said `names no key or unique', and
   idC019 read idC017a's refer against its own key and walked strict."
  (format t "~%=== src-resolve clause 4.1: W3C idC017a and idC019 ===~%")
  (flet ((walked (name)
           ;; (KINDS STRICT): the keyref words said lenient, then the strict
           ;; walk's answer, (:refused CODE) or :walked
           (let ((path (corpus-cache:corpus-root
                        :xsdtests (format nil "msData/identityConstraint/~a.xsd" name))))
             (flet ((walk (strict whys)
                      (let ((xsd:*vocabulary-scope* (xsd:make-vocabulary-scope))
                            (cl-xml-vocabularies/dom:*strict-readings* strict))
                        (handler-case
                            (handler-bind ((xsd:unread-identity-constraint
                                             (lambda (c)
                                               (push (xsd:unread-identity-constraint-why c)
                                                     (car whys))
                                               (muffle-warning c)))
                                           (warning #'muffle-warning))
                              (xsd:walk-xsd-pathname path)
                              :walked)
                          (cl-xml-vocabularies/dom:skipped-rec-feature-refused (e)
                            (list :refused
                                  (cl-xml-vocabularies/dom:skipped-rec-feature-refused-code e)))))))
               (let ((whys (list '())))
                 (walk nil whys)
                 (list (mapcar (lambda (why)
                                 (cond ((search "(src-resolve clause 4.1)" why) :clause-4.1)
                                       ((search "names no key or unique" why) :names-no-key)
                                       (t why)))
                               (reverse (car whys)))
                       (walk t (list '()))))))))
    (check "W3C idC017a: refer {}keyName under targetNamespace diffNS, no no-namespace xs:import — clause 4.1, left out lenient, CXSR0002 strict"
           (walked "idC017a") '((:clause-4.1) (:refused "CXSR0002")))
    (check "W3C idC019: imports idC017a, whose {}keyName clause 4.1 forbids though idC019 declares keyName — left out lenient, CXSR0002 strict (expected invalid)"
           (walked "idC019") '((:clause-4.1) (:refused "CXSR0002")))))
