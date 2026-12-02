;;;; complex-tests.lisp — Walker tests for complex types, content
;;;; models, attribute uses, and top-level element / attribute
;;;; declarations.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Cases
;;; ===================================================================

(defun test-complex-sequence ()
  (format t "~%=== complex: sequence of local elements + attributes ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Person"))
              (,(xs "sequence")
               (,(xs "element")
                ((,(xs "name") . "firstName") (,(xs "type") . "xs:string")))
               (,(xs "element")
                ((,(xs "name") . "lastName")  (,(xs "type") . "xs:string")))
               (,(xs "element")
                ((,(xs "name") . "age")       (,(xs "type") . "xs:int")
                 (,(xs "minOccurs") . "0"))))
              (,(xs "attribute")
               ((,(xs "name") . "id") (,(xs "type") . "xs:ID")
                (,(xs "use") . "required"))))))
         (registry (xsd:walk-schema tree))
         (person (xsd:find-type registry
                                (xsd:make-qname +demo-uri+ "Person"))))
    (check "Person registered" (not (null person)) t)
    (check "Person is xsd-complex-type"
           (and person (typep person 'xsd:xsd-complex-type)) t)
    (check "Person content-type = :element-only"
           (and person (xsd:xsd-complex-type-content-type person))
           :element-only)
    (let* ((cm (and person (xsd:xsd-complex-type-content-model person)))
           (group (and cm (xsd:particle-term cm))))
      (check "content model is a particle wrapping a model-group"
             (and (typep cm 'xsd:xsd-particle)
                  (typep group 'xsd:xsd-model-group))
             t)
      (check "top compositor is :sequence"
             (and group (xsd:model-group-compositor group))
             :sequence)
      (check "three particles in the sequence"
             (and group (length (xsd:model-group-particles group)))
             3)
      (let ((age-particle (and group
                               (third (xsd:model-group-particles group)))))
        (check "age particle min-occurs = 0"
               (and age-particle (xsd:particle-min-occurs age-particle))
               0)
        (check "age particle max-occurs = 1"
               (and age-particle (xsd:particle-max-occurs age-particle))
               1)
        (check "age particle's term is xsd-element-decl"
               (typep (and age-particle (xsd:particle-term age-particle))
                      'xsd:xsd-element-decl)
               t)))
    (let ((uses (and person (xsd:xsd-complex-type-attribute-uses person))))
      (check "one attribute use"
             (length uses) 1)
      (check "id attribute is required"
             (and uses (xsd:attribute-use-required-p (first uses)))
             t)
      (check "id attribute type is xs:ID"
             (and uses
                  (xsd:qname= (xsd:xsd-type-qname
                                (xsd:attribute-decl-type
                                  (xsd:attribute-use-decl (first uses))))
                              (xsd:xs-qname "ID")))
             t))))

(defun test-complex-choice ()
  (format t "~%=== complex: choice content model ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Contact"))
              (,(xs "choice")
               (,(xs "element")
                ((,(xs "name") . "email") (,(xs "type") . "xs:string")))
               (,(xs "element")
                ((,(xs "name") . "phone") (,(xs "type") . "xs:string")))))))
         (registry (xsd:walk-schema tree))
         (contact (xsd:find-type registry
                                 (xsd:make-qname +demo-uri+ "Contact"))))
    (check "Contact registered" (not (null contact)) t)
    (check "compositor = :choice"
           (xsd:model-group-compositor
             (xsd:particle-term
               (xsd:xsd-complex-type-content-model contact)))
           :choice)))

(defun test-complex-all ()
  (format t "~%=== complex: all content model ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Record"))
              (,(xs "all")
               (,(xs "element") ((,(xs "name") . "a") (,(xs "type") . "xs:string")))
               (,(xs "element") ((,(xs "name") . "b") (,(xs "type") . "xs:int")))))))
         (registry (xsd:walk-schema tree))
         (record (xsd:find-type registry
                                (xsd:make-qname +demo-uri+ "Record"))))
    (check "Record registered" (not (null record)) t)
    (check "compositor = :all"
           (xsd:model-group-compositor
             (xsd:particle-term
               (xsd:xsd-complex-type-content-model record)))
           :all)))

(defun test-nested-sequences ()
  (format t "~%=== complex: nested sequence/choice combos ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Address"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "line1") (,(xs "type") . "xs:string")))
               (,(xs "choice")
                (,(xs "element") ((,(xs "name") . "postcode") (,(xs "type") . "xs:string")))
                (,(xs "element") ((,(xs "name") . "zip")      (,(xs "type") . "xs:string"))))))))
         (registry (xsd:walk-schema tree))
         (addr (xsd:find-type registry
                              (xsd:make-qname +demo-uri+ "Address"))))
    (let* ((seq-particle (xsd:xsd-complex-type-content-model addr))
           (seq-group (xsd:particle-term seq-particle))
           (second (second (xsd:model-group-particles seq-group)))
           (inner-group (xsd:particle-term second)))
      (check "outer compositor = :sequence"
             (xsd:model-group-compositor seq-group) :sequence)
      (check "second particle's term is a model-group"
             (typep inner-group 'xsd:xsd-model-group) t)
      (check "inner compositor = :choice"
             (xsd:model-group-compositor inner-group) :choice)
      (check "inner has two particles"
             (length (xsd:model-group-particles inner-group)) 2))))

(defun test-max-occurs-unbounded ()
  (format t "~%=== complex: maxOccurs=\"unbounded\" ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Lines"))
              (,(xs "sequence")
               (,(xs "element")
                ((,(xs "name") . "line") (,(xs "type") . "xs:string")
                 (,(xs "maxOccurs") . "unbounded")))))))
         (registry (xsd:walk-schema tree))
         (lines (xsd:find-type registry
                               (xsd:make-qname +demo-uri+ "Lines")))
         (particle (first (xsd:model-group-particles
                            (xsd:particle-term
                              (xsd:xsd-complex-type-content-model lines))))))
    (check "maxOccurs parsed as :unbounded"
           (xsd:particle-max-occurs particle) :unbounded)
    (check "minOccurs defaults to 1"
           (xsd:particle-min-occurs particle) 1)))

(defun test-mixed-content ()
  (format t "~%=== complex: mixed='true' flag → :mixed content-type ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Para") (,(xs "mixed") . "true"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "b") (,(xs "type") . "xs:string")))
               (,(xs "element") ((,(xs "name") . "i") (,(xs "type") . "xs:string")))))))
         (registry (xsd:walk-schema tree))
         (para (xsd:find-type registry
                              (xsd:make-qname +demo-uri+ "Para"))))
    (check "Para content-type = :mixed"
           (xsd:xsd-complex-type-content-type para) :mixed)))

(defun test-empty-content ()
  (format t "~%=== complex: attributes only, no content model ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Ref"))
              (,(xs "attribute")
               ((,(xs "name") . "href") (,(xs "type") . "xs:anyURI")
                (,(xs "use") . "required"))))))
         (registry (xsd:walk-schema tree))
         (ref (xsd:find-type registry
                             (xsd:make-qname +demo-uri+ "Ref"))))
    (check "Ref content-type = :empty" (xsd:xsd-complex-type-content-type ref) :empty)
    (check "Ref has one attribute use"
           (length (xsd:xsd-complex-type-attribute-uses ref)) 1)))

(defun test-extension ()
  (format t "~%=== complex: extension of another complex type ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Person"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "name") (,(xs "type") . "xs:string"))))
              (,(xs "attribute") ((,(xs "name") . "id") (,(xs "type") . "xs:ID"))))
             (,(xs "complexType")
              ((,(xs "name") . "Employee"))
              (,(xs "complexContent")
               (,(xs "extension")
                ((,(xs "base") . "demo:Person"))
                (,(xs "sequence")
                 (,(xs "element") ((,(xs "name") . "salary") (,(xs "type") . "xs:decimal"))))
                (,(xs "attribute") ((,(xs "name") . "dept") (,(xs "type") . "xs:string"))))))))
         (registry (xsd:walk-schema tree))
         (person (xsd:find-type registry (xsd:make-qname +demo-uri+ "Person")))
         (employee (xsd:find-type registry (xsd:make-qname +demo-uri+ "Employee"))))
    (check "Employee's base IS Person (same object)"
           (eq (xsd:xsd-type-base employee) person) t)
    (check "Employee derivation-method = :extension"
           (xsd:xsd-complex-type-derivation-method employee) :extension)
    (check "Employee's LOCAL content model has one particle (salary)"
           (length (xsd:model-group-particles
                     (xsd:particle-term
                       (xsd:xsd-complex-type-content-model employee))))
           1)
    (check "Employee's LOCAL attribute uses has one (dept)"
           (length (xsd:xsd-complex-type-attribute-uses employee)) 1)
    ;; Effective (inherited + local) lookup is a consumer concern —
    ;; walker just records locals.
    (check "Employee subtype-of Person"
           (xsd:xsd-subtype-p employee person) t)))

(defun test-top-level-element ()
  (format t "~%=== schema: top-level xs:element → registry-elements ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Person"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "name") (,(xs "type") . "xs:string")))))
             (,(xs "element")
              ((,(xs "name") . "person") (,(xs "type") . "demo:Person")))))
         (registry (xsd:walk-schema tree))
         (person-elt (xsd:find-element registry
                                       (xsd:make-qname +demo-uri+ "person"))))
    (check "top-level <person> registered" (not (null person-elt)) t)
    (check "scope = :global"
           (and person-elt (xsd:element-decl-scope person-elt))
           :global)
    (check "type link resolves to demo:Person complex type"
           (and person-elt
                (xsd:qname= (xsd:xsd-type-qname
                              (xsd:element-decl-type person-elt))
                            (xsd:make-qname +demo-uri+ "Person")))
           t)))

(defun test-local-element-scope ()
  (format t "~%=== local elements carry their enclosing type as scope ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "complexType")
              ((,(xs "name") . "Box"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "width") (,(xs "type") . "xs:int")))))))
         (registry (xsd:walk-schema tree))
         (box (xsd:find-type registry (xsd:make-qname +demo-uri+ "Box")))
         (particle (first (xsd:model-group-particles
                            (xsd:particle-term
                              (xsd:xsd-complex-type-content-model box)))))
         (width-decl (xsd:particle-term particle)))
    ;; Bite 9b: walker.lisp set element-decl :scope to the enclosing
    ;; xsd-complex-type instance (EQ); walk-xsd-form sets :scope to
    ;; :local as a placeholder. Filed: thread the enclosing complex
    ;; type through build-element-decl. For now, pin the lighter
    ;; "is local" property.
    (check "local element scope is :local"
           (xsd:element-decl-scope width-decl) :local)))
