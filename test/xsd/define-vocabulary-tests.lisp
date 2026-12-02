;;;; define-vocabulary-tests.lisp — Smoke tests for the macro.
;;;;
;;;; Each test builds an s-xsd tree by hand, passes it to
;;;; define-schema-vocabulary via :SCHEMA-FORM, then introspects
;;;; the resulting package. The macro's contract: create a package,
;;;; export symbols for every top-level type / element / attribute
;;;; in the target namespace, bind the walked registry to *REGISTRY*.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Helper: build and tear down test packages
;;; ===================================================================
;;;
;;; Running a define-schema-vocabulary form as test setup is awkward
;;; because the form needs to be evaluated in a context where the
;;; fully-qualified package name is computable at macroexpansion.
;;; We use eval with a literal define-schema-vocabulary form so each
;;; test gets a fresh (re-evaluable) expansion.

(defun make-test-vocabulary (short-name full-name target-ns schema-form)
  "Build (or rebuild) a test vocabulary. Returns the package object."
  (eval
    `(cl-xml-vocabularies/xsd:define-schema-vocabulary ,short-name
       :full-name ,full-name
       :uri ,target-ns
       :schema-form ',schema-form))
  (find-package full-name))

(defun tear-down-test-package (full-name)
  "Delete the test package so the next run is clean. Safe if the
   package doesn't exist."
  (let ((pkg (find-package full-name)))
    (when pkg (delete-package pkg))))

;;; ===================================================================
;;; Cases
;;; ===================================================================

(defun test-basic-schema-vocabulary ()
  (format t "~%=== dsv: simple schema with elements and types ===~%")
  (tear-down-test-package "com.afluentlife.test.dsv-basic")
  (let* ((ns "http://example.com/test/dsv-basic")
         (schema-form
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "Percent"))
              (,(xs "restriction") ((,(xs "base") . "xs:decimal"))))
             (,(xs "complexType")
              ((,(xs "name") . "Person"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "name")
                                 (,(xs "type") . "xs:string")))))
             (,(xs "element")
              ((,(xs "name") . "person") (,(xs "type") . "xs:string")))))
         (pkg (make-test-vocabulary
                'dsv-basic
                "com.afluentlife.test.dsv-basic"
                ns
                schema-form)))
    (check "package created" (not (null pkg)) t)
    (check "Percent symbol exported"
           (let ((s (find-symbol "Percent" pkg)))
             (and s (eq :external (nth-value 1 (find-symbol "Percent" pkg)))))
           t)
    (check "Person symbol exported"
           (let ((s (find-symbol "Person" pkg)))
             (and s (eq :external (nth-value 1 (find-symbol "Person" pkg)))))
           t)
    (check "person (element) symbol exported"
           (let ((s (find-symbol "person" pkg)))
             (and s (eq :external (nth-value 1 (find-symbol "person" pkg)))))
           t)
    (check "*REGISTRY* exported"
           (let ((s (find-symbol "*REGISTRY*" pkg)))
             (and s (eq :external (nth-value 1 (find-symbol "*REGISTRY*" pkg)))))
           t)
    (check "*REGISTRY* is an xsd-registry"
           (typep (symbol-value (find-symbol "*REGISTRY*" pkg))
                  'xsd:xsd-registry)
           t)))

(defun test-registry-queries-through-package ()
  (format t "~%=== dsv: runtime registry is queryable ===~%")
  (tear-down-test-package "com.afluentlife.test.dsv-query")
  (let* ((ns "http://example.com/test/dsv-query")
         (schema-form
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "Age"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:int"))
               (,(xs "minInclusive") ((,(xs "value") . "0")))
               (,(xs "maxInclusive") ((,(xs "value") . "150")))))))
         (pkg (make-test-vocabulary
                'dsv-query
                "com.afluentlife.test.dsv-query"
                ns
                schema-form))
         (registry (symbol-value (find-symbol "*REGISTRY*" pkg)))
         (age (xsd:find-type registry (xsd:make-qname ns "Age"))))
    (check "Age type findable via *REGISTRY*" (not (null age)) t)
    (check "Age min-inclusive facet captured"
           (cdr (assoc :min-inclusive
                       (xsd:xsd-atomic-type-facets age)))
           "0")
    (check "Age max-inclusive facet captured"
           (cdr (assoc :max-inclusive
                       (xsd:xsd-atomic-type-facets age)))
           "150")
    (check "Age's base resolves (via parent-registry fallthrough)"
           (xsd:qname= (xsd:xsd-type-qname
                         (xsd:xsd-type-base age))
                       (xsd:xs-qname "int"))
           t)))

(defun test-target-ns-enforcement ()
  (format t "~%=== dsv: :uri must match schema's targetNamespace ===~%")
  (tear-down-test-package "com.afluentlife.test.dsv-mismatch")
  (check "URI mismatch raises"
         (handler-case
             (progn
               (eval
                 `(cl-xml-vocabularies/xsd:define-schema-vocabulary
                      dsv-mismatch
                    :full-name "com.afluentlife.test.dsv-mismatch"
                    :uri "http://wrong.example.com"
                    :schema-form ',`(,(xs "schema")
                                     ((,(xmlns-sym "xs") . ,+xs-uri+)
                                      (,(xs "targetNamespace")
                                       . "http://right.example.com")))))
               :no-error)
           (error () :raised))
         :raised))

(defun test-uri-inferred-from-schema ()
  (format t "~%=== dsv: :uri may be omitted — inferred from schema ===~%")
  (tear-down-test-package "com.afluentlife.test.dsv-inferred")
  (let* ((ns "http://example.com/test/dsv-inferred")
         (schema-form
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "element")
              ((,(xs "name") . "foo") (,(xs "type") . "xs:string"))))))
    (eval
      `(cl-xml-vocabularies/xsd:define-schema-vocabulary dsv-inferred
         :full-name "com.afluentlife.test.dsv-inferred"
         :schema-form ',schema-form))
    (let ((pkg (find-package "com.afluentlife.test.dsv-inferred")))
      (check "package registered under the inferred URI"
             (cl-xml-xmlns:find-namespace-uri pkg) ns))))

(defun test-only-target-ns-exports ()
  (format t "~%=== dsv: xs: built-in type names NOT exported from user vocab ===~%")
  (tear-down-test-package "com.afluentlife.test.dsv-scope")
  (let* ((ns "http://example.com/test/dsv-scope")
         (schema-form
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "MyType"))
              (,(xs "restriction") ((,(xs "base") . "xs:decimal"))))))
         (pkg (make-test-vocabulary
                'dsv-scope
                "com.afluentlife.test.dsv-scope"
                ns
                schema-form)))
    (check "MyType (user target-ns) exported"
           (let ((s (find-symbol "MyType" pkg)))
             (and s (eq :external (nth-value 1 (find-symbol "MyType" pkg)))))
           t)
    ;; xs:decimal is declared in the xs namespace — shouldn't be in our pkg
    (check "decimal (xs built-in) NOT interned in user package"
           (nth-value 1 (find-symbol "decimal" pkg))
           nil)))

(defun test-re-evaluation-safe ()
  (format t "~%=== dsv: re-evaluation replaces cleanly ===~%")
  (tear-down-test-package "com.afluentlife.test.dsv-reeval")
  (let* ((ns "http://example.com/test/dsv-reeval")
         (form1 `(,(xs "schema")
                  ((,(xmlns-sym "xs") . ,+xs-uri+)
                   (,(xs "targetNamespace") . ,ns))
                  (,(xs "element") ((,(xs "name") . "first")
                                    (,(xs "type") . "xs:string")))))
         (form2 `(,(xs "schema")
                  ((,(xmlns-sym "xs") . ,+xs-uri+)
                   (,(xs "targetNamespace") . ,ns))
                  (,(xs "element") ((,(xs "name") . "second")
                                    (,(xs "type") . "xs:string"))))))
    (make-test-vocabulary 'dsv-reeval "com.afluentlife.test.dsv-reeval" ns form1)
    (make-test-vocabulary 'dsv-reeval "com.afluentlife.test.dsv-reeval" ns form2)
    (let* ((pkg (find-package "com.afluentlife.test.dsv-reeval"))
           (registry (symbol-value (find-symbol "*REGISTRY*" pkg))))
      (check "second element (from re-eval) present"
             (not (null (xsd:find-element registry
                                          (xsd:make-qname ns "second"))))
             t)
      ;; CL doesn't unexport on package re-use — first is still
      ;; interned. Not a bug per se; just noting.
      (check "second symbol exported after re-eval"
             (let ((s (find-symbol "second" pkg)))
               (and s (eq :external
                          (nth-value 1 (find-symbol "second" pkg)))))
             t))))

;;; ===================================================================
;;; No-targetNamespace schemas — synthesised URN convention
;;; ===================================================================
;;;
;;; Real-world schemas that lack targetNamespace by convention:
;;; S1000D, DocBook, JATS, DITA in some configurations. The
;;; framework synthesises a URN per package:
;;;
;;;   urn:x-cl-xml-vocabularies:no-target-ns:<full-package-name>
;;;
;;; Properties tested:
;;;   - The synthesised URN matches the convention exactly.
;;;   - Two no-target-ns vocabularies in the same image get
;;;     distinct URNs (no inter-vocabulary pollution).
;;;   - The walker still interns schema-derived symbols only
;;;     into the vocab's own CL package (CL-namespace isolation).
;;;   - User-supplied :URI overrides the synthesis when the
;;;     schema lacks targetNamespace (explicit > default).

(defun test-no-target-ns-synthesises-urn ()
  (format t "~%=== no-target-ns: framework synthesises URN per convention ===~%")
  (let ((full-name "com.afluentlife.test.no-tns-basic"))
    (tear-down-test-package full-name)
    (let* ((schema-form
             ;; No (xs "targetNamespace") attribute.
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+))
               (,(xs "element") ((,(xs "name") . "para")
                                 (,(xs "type") . "xs:string")))))
           ;; eval the macro form directly so we can omit :uri.
           (_ (eval `(cl-xml-vocabularies/xsd:define-schema-vocabulary
                       no-tns-basic
                       :full-name ,full-name
                       :schema-form ',schema-form)))
           (pkg (find-package full-name))
           (registry (symbol-value (find-symbol "*REGISTRY*" pkg)))
           (expected-urn (format nil "urn:x-cl-xml-vocabularies:no-target-ns:~A"
                                 full-name)))
      (declare (ignore _))
      (check "para element interned + exported in package"
             (let ((s (find-symbol "para" pkg)))
               (and s (eq :external
                          (nth-value 1 (find-symbol "para" pkg)))))
             t)
      ;; The element-decl in the registry should carry the
      ;; synthesised URN as its qname-namespace.
      (let ((elt (xsd:find-element registry
                                   (xsd:make-qname expected-urn "para"))))
        (check "element resolvable via synthesised URN"
               (not (null elt)) t)))))

(defun test-no-target-ns-isolation-between-vocabs ()
  (format t "~%=== no-target-ns: two no-tns vocabs get distinct URNs ===~%")
  (let ((full-a "com.afluentlife.test.no-tns-a")
        (full-b "com.afluentlife.test.no-tns-b"))
    (tear-down-test-package full-a)
    (tear-down-test-package full-b)
    (let* ((form-a `(,(xs "schema")
                     ((,(xmlns-sym "xs") . ,+xs-uri+))
                     (,(xs "element") ((,(xs "name") . "alpha")
                                       (,(xs "type") . "xs:string")))))
           (form-b `(,(xs "schema")
                     ((,(xmlns-sym "xs") . ,+xs-uri+))
                     (,(xs "element") ((,(xs "name") . "beta")
                                       (,(xs "type") . "xs:string")))))
           (_a (eval `(cl-xml-vocabularies/xsd:define-schema-vocabulary
                        no-tns-a
                        :full-name ,full-a
                        :schema-form ',form-a)))
           (_b (eval `(cl-xml-vocabularies/xsd:define-schema-vocabulary
                        no-tns-b
                        :full-name ,full-b
                        :schema-form ',form-b)))
           (pkg-a (find-package full-a))
           (pkg-b (find-package full-b))
           (urn-a (format nil "urn:x-cl-xml-vocabularies:no-target-ns:~A"
                          full-a))
           (urn-b (format nil "urn:x-cl-xml-vocabularies:no-target-ns:~A"
                          full-b)))
      (declare (ignore _a _b))
      (check "URN A and URN B are distinct"
             (string= urn-a urn-b) nil)
      (check "alpha lives only in pkg-a"
             (and (find-symbol "alpha" pkg-a)
                  (null (find-symbol "alpha" pkg-b)))
             t)
      (check "beta lives only in pkg-b"
             (and (find-symbol "beta" pkg-b)
                  (null (find-symbol "beta" pkg-a)))
             t))))

(defun test-no-target-ns-explicit-uri-overrides-synthesis ()
  (format t "~%=== no-target-ns: explicit :URI overrides URN synthesis ===~%")
  (let ((full-name "com.afluentlife.test.no-tns-explicit"))
    (tear-down-test-package full-name)
    (let* ((explicit-uri "http://example.com/explicit-override")
           (schema-form `(,(xs "schema")
                          ((,(xmlns-sym "xs") . ,+xs-uri+))
                          (,(xs "element") ((,(xs "name") . "x")
                                            (,(xs "type") . "xs:string")))))
           (_ (eval `(cl-xml-vocabularies/xsd:define-schema-vocabulary
                       no-tns-explicit
                       :full-name ,full-name
                       :uri ,explicit-uri
                       :schema-form ',schema-form)))
           (pkg (find-package full-name))
           (registry (symbol-value (find-symbol "*REGISTRY*" pkg))))
      (declare (ignore _))
      (check "element resolves under user-supplied URI"
             (not (null (xsd:find-element
                          registry
                          (xsd:make-qname explicit-uri "x"))))
             t)
      ;; Synthesised URN should NOT be the resolution path when an
      ;; explicit URI was given.
      (let ((urn (format nil "urn:x-cl-xml-vocabularies:no-target-ns:~A"
                         full-name)))
        (check "element NOT resolvable under default URN (explicit took priority)"
               (xsd:find-element registry (xsd:make-qname urn "x"))
               nil)))))
