;;;; mvp4-tests.lisp — define-schema-vocabulary with MOP classes.
;;;;
;;;; The headline MOP payoff: one define-schema-vocabulary form
;;;; produces a vocabulary package where every complex type is a
;;;; CLOS class, every top-level element is a function that
;;;; make-instance-s the corresponding class, and all slot-level
;;;; facet validation runs through the MOP automatically.
;;;;
;;;; Tests use :schema-form (inline s-xsd trees) for isolation —
;;;; same pattern as define-vocabulary-tests.lisp.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Helpers reused from define-vocabulary-tests.lisp
;;; ===================================================================
;;;
;;; make-test-vocabulary and tear-down-test-package already defined there.
;;; Re-use directly.

;;; ===================================================================
;;; Cases
;;; ===================================================================

(defun test-mvp4-class-installed ()
  (format t "~%=== MVP.4: schema-declared complex type → CLOS class ===~%")
  (let ((full-name "COM.EXAMPLE.MVP4.PERSONS"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/mvp4/persons")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "complexType")
                ((,(xs "name") . "Person"))
                (,(xs "attribute")
                 ((,(xs "name") . "id") (,(xs "type") . "xs:string")
                  (,(xs "use") . "required")))
                (,(xs "attribute")
                 ((,(xs "name") . "age") (,(xs "type") . "xs:int"))))))
           (pkg (make-test-vocabulary
                  'mvp4-persons full-name ns schema-form))
           (person-sym (find-symbol "Person" pkg))
           (person-class (find-class person-sym)))
      (check "Person class exists"
             (not (null person-class)) t)
      (check "class metaclass is xsd-complex-class"
             (typep person-class 'xsd:xsd-complex-class) t)
      (check "target-namespace preserved on class"
             (xsd:class-target-namespace person-class) ns))))

(defun test-mvp4-element-function ()
  (format t "~%=== MVP.4: top-level element → function calling make-instance ===~%")
  (let ((full-name "COM.EXAMPLE.MVP4.BOOKS"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/mvp4/books")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xmlns-sym "b") . ,ns)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "complexType")
                ((,(xs "name") . "Book"))
                (,(xs "attribute")
                 ((,(xs "name") . "title") (,(xs "type") . "xs:string")
                  (,(xs "use") . "required")))
                (,(xs "attribute")
                 ((,(xs "name") . "pages") (,(xs "type") . "xs:int"))))
               (,(xs "element")
                ((,(xs "name") . "book") (,(xs "type") . "b:Book")))))
           (pkg (make-test-vocabulary
                  'mvp4-books full-name ns schema-form))
           (book-elem-sym (find-symbol "book" pkg))
           (book-class-sym (find-symbol "Book" pkg))
           (title-key (intern "title" :keyword))
           (pages-key (intern "pages" :keyword)))
      (check "element function is fbound"
             (not (null (fboundp book-elem-sym))) t)
      (let ((inst (funcall book-elem-sym title-key "Gödel" pages-key 500)))
        (check "function returns make-instance of type class"
               (typep inst book-class-sym) t)
        (check "attributes propagated"
               (funcall (find-symbol "title" pkg) inst) "Gödel")
        (check "pages propagated"
               (funcall (find-symbol "pages" pkg) inst) 500)))))

(defun test-mvp4-required-enforced ()
  (format t "~%=== MVP.4: required attribute missing → error at make-instance ===~%")
  (let ((full-name "COM.EXAMPLE.MVP4.REQUIRED"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/mvp4/required")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xmlns-sym "r") . ,ns)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "complexType")
                ((,(xs "name") . "Widget"))
                (,(xs "attribute")
                 ((,(xs "name") . "id") (,(xs "type") . "xs:string")
                  (,(xs "use") . "required"))))
               (,(xs "element")
                ((,(xs "name") . "widget") (,(xs "type") . "r:Widget")))))
           (pkg (make-test-vocabulary
                  'mvp4-required full-name ns schema-form))
           (widget-elem-sym (find-symbol "widget" pkg))
           (id-key (intern "id" :keyword)))
      (check "calling element fn with :id succeeds"
             (progn (funcall widget-elem-sym id-key "w1") :ok) :ok)
      (check "calling element fn without :id → xsd-required-slot-missing"
             (handler-case
                 (progn (funcall widget-elem-sym) :no-error)
               (xsd:xsd-required-slot-missing () :raised))
             :raised))))

(defun test-mvp4-facet-validated ()
  (format t "~%=== MVP.4: user simple type facets enforced at slot-write ===~%")
  (let ((full-name "COM.EXAMPLE.MVP4.FACETS"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/mvp4/facets")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xmlns-sym "f") . ,ns)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "simpleType")
                ((,(xs "name") . "Percent"))
                (,(xs "restriction")
                 ((,(xs "base") . "xs:int"))
                 (,(xs "minInclusive") ((,(xs "value") . "0")))
                 (,(xs "maxInclusive") ((,(xs "value") . "100")))))
               (,(xs "complexType")
                ((,(xs "name") . "Reading"))
                (,(xs "attribute")
                 ((,(xs "name") . "pct") (,(xs "type") . "f:Percent")
                  (,(xs "use") . "required"))))
               (,(xs "element")
                ((,(xs "name") . "reading") (,(xs "type") . "f:Reading")))))
           (pkg (make-test-vocabulary
                  'mvp4-facets full-name ns schema-form))
           (reading-fn (find-symbol "reading" pkg))
           (pct-key (intern "pct" :keyword)))
      (check "pct = 50 accepted"
             (progn (funcall reading-fn pct-key 50) :ok) :ok)
      (check "pct = 100 accepted (inclusive bound)"
             (progn (funcall reading-fn pct-key 100) :ok) :ok)
      (check "pct = 101 REJECTED"
             (handler-case
                 (progn (funcall reading-fn pct-key 101) :no-error)
               (xsd:xsd-slot-validation-error () :raised))
             :raised)
      (check "pct = -1 REJECTED"
             (handler-case
                 (progn (funcall reading-fn pct-key -1) :no-error)
               (xsd:xsd-slot-validation-error () :raised))
             :raised))))

(defun test-mvp4-registry-still-introspectable ()
  (format t "~%=== MVP.4: *REGISTRY* still reachable for introspection ===~%")
  (let ((full-name "COM.EXAMPLE.MVP4.REGISTRY"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/mvp4/registry")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "complexType")
                ((,(xs "name") . "Thing"))
                (,(xs "attribute")
                 ((,(xs "name") . "n") (,(xs "type") . "xs:int"))))))
           (pkg (make-test-vocabulary
                  'mvp4-registry full-name ns schema-form)))
      (let ((registry (symbol-value (find-symbol "*REGISTRY*" pkg))))
        (check "*REGISTRY* bound"
               (typep registry 'xsd:xsd-registry) t)
        (check "registry finds Thing struct-based type"
               (not (null (xsd:find-type
                            registry
                            (xsd:make-qname ns "Thing"))))
               t)))))

(defun test-mvp4-inheritance ()
  (format t "~%=== MVP.4: extension inheritance via define-schema-vocabulary ===~%")
  (let ((full-name "COM.EXAMPLE.MVP4.INHERIT"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/mvp4/inherit")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xmlns-sym "i") . ,ns)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "complexType")
                ((,(xs "name") . "Animal"))
                (,(xs "attribute")
                 ((,(xs "name") . "name") (,(xs "type") . "xs:string")
                  (,(xs "use") . "required"))))
               (,(xs "complexType")
                ((,(xs "name") . "Dog"))
                (,(xs "complexContent")
                 (,(xs "extension")
                  ((,(xs "base") . "i:Animal"))
                  (,(xs "attribute")
                   ((,(xs "name") . "breed")
                    (,(xs "type") . "xs:string"))))))
               (,(xs "element")
                ((,(xs "name") . "dog") (,(xs "type") . "i:Dog")))))
           (pkg (make-test-vocabulary
                  'mvp4-inherit full-name ns schema-form))
           (dog-fn (find-symbol "dog" pkg))
           (animal-sym (find-symbol "Animal" pkg))
           (dog-sym (find-symbol "Dog" pkg))
           (name-key (intern "name" :keyword))
           (breed-key (intern "breed" :keyword)))
      (check "Dog subtypep Animal" (subtypep dog-sym animal-sym) t)
      (let ((d (funcall dog-fn name-key "Rex" breed-key "Lab")))
        (check "typep Dog" (typep d dog-sym) t)
        (check "typep Animal (inherited)" (typep d animal-sym) t)
        (check "inherited `name` accessor"
               (funcall (find-symbol "name" pkg) d) "Rex")
        (check "local `breed` accessor"
               (funcall (find-symbol "breed" pkg) d) "Lab")))))
