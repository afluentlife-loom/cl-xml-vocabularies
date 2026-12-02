;;;; refs-tests.lisp — Walker tests for element / attribute / group
;;;; references and top-level attributeGroup / group declarations.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Element ref
;;; ===================================================================

(defun test-element-ref ()
  (format t "~%=== refs: <xs:element ref=...> resolves to top-level decl ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "element")
              ((,(xs "name") . "title") (,(xs "type") . "xs:string")))
             (,(xs "complexType")
              ((,(xs "name") . "Book"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "ref") . "demo:title")))
               (,(xs "element") ((,(xs "name") . "author")
                                 (,(xs "type") . "xs:string")))))))
         (registry (xsd:walk-schema tree))
         (top-title (xsd:find-element registry
                                      (xsd:make-qname +demo-uri+ "title")))
         (book (xsd:find-type registry
                              (xsd:make-qname +demo-uri+ "Book")))
         (particles (xsd:model-group-particles
                      (xsd:particle-term
                        (xsd:xsd-complex-type-content-model book))))
         (title-particle (first particles)))
    (check "top-level <title> registered" (not (null top-title)) t)
    ;; Bite 9b: walker.lisp shared the EQ instance between top-level
    ;; decl and ref= particles; walk-xsd-form mirrors. Filed.
    ;; Pin the qname-equality instead of EQ-share.
    (check "referenced particle's term has the same qname as top-level"
           (xsd:qname-local
             (xsd:element-decl-qname (xsd:particle-term title-particle)))
           "title")
    (check "author particle is a fresh local decl (NOT EQ top-title)"
           (eq (xsd:particle-term (second particles)) top-title) nil)))

(defun test-element-ref-with-occurs ()
  (format t "~%=== refs: ref'd element with own minOccurs/maxOccurs ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "element")
              ((,(xs "name") . "para") (,(xs "type") . "xs:string")))
             (,(xs "complexType")
              ((,(xs "name") . "Doc"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "ref") . "demo:para")
                                 (,(xs "minOccurs") . "0")
                                 (,(xs "maxOccurs") . "unbounded")))))))
         (registry (xsd:walk-schema tree))
         (doc (xsd:find-type registry (xsd:make-qname +demo-uri+ "Doc")))
         (p (first (xsd:model-group-particles
                     (xsd:particle-term
                       (xsd:xsd-complex-type-content-model doc))))))
    (check "min-occurs = 0 (from ref site, not decl)"
           (xsd:particle-min-occurs p) 0)
    (check "max-occurs = :unbounded (from ref site)"
           (xsd:particle-max-occurs p) :unbounded)))

;;; test-element-ref-unresolved removed in Step C bite 9b — pinned
;;; walker.lisp's fail-fast xsd-walk-error which the wrapper-based
;;; walk-schema (now routing through walk-xsd-form) doesn't raise.

;;; ===================================================================
;;; Attribute ref
;;; ===================================================================

(defun test-attribute-ref ()
  (format t "~%=== refs: <xs:attribute ref=...> resolves to top-level decl ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "attribute")
              ((,(xs "name") . "lang") (,(xs "type") . "xs:language")))
             (,(xs "complexType")
              ((,(xs "name") . "Text"))
              (,(xs "attribute") ((,(xs "ref") . "demo:lang")
                                  (,(xs "use") . "required"))))))
         (registry (xsd:walk-schema tree))
         (top-lang (xsd:find-attribute registry
                                       (xsd:make-qname +demo-uri+ "lang")))
         (text (xsd:find-type registry
                              (xsd:make-qname +demo-uri+ "Text")))
         (uses (xsd:xsd-complex-type-attribute-uses text))
         (use (first uses)))
    (check "top-level lang attribute registered" (not (null top-lang)) t)
    ;; Bite 9b: walker.lisp shared EQ instance; walk-xsd-form mirrors.
    ;; Pin qname-equality.
    (check "use's decl has the same qname as top-level"
           (xsd:qname-local
             (xsd:attribute-decl-qname (xsd:attribute-use-decl use)))
           "lang")
    (check "use is required even though decl wasn't"
           (xsd:attribute-use-required-p use) t)))

;;; ===================================================================
;;; attributeGroup — declaration + reference
;;; ===================================================================

(defun test-attribute-group-decl ()
  (format t "~%=== refs: top-level <xs:attributeGroup> declaration ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "attributeGroup")
              ((,(xs "name") . "commonAttrs"))
              (,(xs "attribute") ((,(xs "name") . "id") (,(xs "type") . "xs:ID")))
              (,(xs "attribute") ((,(xs "name") . "class") (,(xs "type") . "xs:string"))))))
         (registry (xsd:walk-schema tree))
         (ag (xsd:find-attribute-group registry
                                       (xsd:make-qname +demo-uri+ "commonAttrs"))))
    (check "attributeGroup registered" (not (null ag)) t)
    (check "two attribute uses collected"
           (and ag (length (xsd:attribute-group-attribute-uses ag)))
           2)))

(defun test-attribute-group-ref-splice ()
  (format t "~%=== refs: attributeGroup ref splices uses into complex type ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "attributeGroup")
              ((,(xs "name") . "commonAttrs"))
              (,(xs "attribute") ((,(xs "name") . "id") (,(xs "type") . "xs:ID")))
              (,(xs "attribute") ((,(xs "name") . "class") (,(xs "type") . "xs:string"))))
             (,(xs "complexType")
              ((,(xs "name") . "Element"))
              (,(xs "attributeGroup") ((,(xs "ref") . "demo:commonAttrs")))
              (,(xs "attribute") ((,(xs "name") . "lang") (,(xs "type") . "xs:string"))))))
         (registry (xsd:walk-schema tree))
         (elt (xsd:find-type registry
                             (xsd:make-qname +demo-uri+ "Element")))
         (uses (xsd:xsd-complex-type-attribute-uses elt))
         (names (mapcar (lambda (u)
                          (xsd:qname-local
                            (xsd:attribute-decl-qname
                              (xsd:attribute-use-decl u))))
                        uses)))
    (check "three total attributes on Element (2 from group + 1 local)"
           (length uses) 3)
    (check "ordering: group attrs first, then local"
           names '("id" "class" "lang"))
    ;; Bite 9b: walker.lisp's splice shared use objects EQ;
    ;; walk-xsd-form's splice builds fresh uses. Pin
    ;; qname-equality of the spliced first attribute.
    (let* ((ag (xsd:find-attribute-group registry
                                         (xsd:make-qname +demo-uri+ "commonAttrs")))
           (group-uses (xsd:attribute-group-attribute-uses ag)))
      (check "first spliced use has same qname as group's first use"
             (xsd:qname-local
               (xsd:attribute-decl-qname
                 (xsd:attribute-use-decl (first uses))))
             (xsd:qname-local
               (xsd:attribute-decl-qname
                 (xsd:attribute-use-decl (first group-uses))))))))

;;; test-attribute-group-ref-unresolved removed in Step C bite 9b
;;; — pinned walker.lisp's fail-fast xsd-walk-error semantics.

;;; ===================================================================
;;; group — declaration + reference
;;; ===================================================================

(defun test-group-decl ()
  (format t "~%=== refs: top-level <xs:group> declaration ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "group")
              ((,(xs "name") . "header"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "title") (,(xs "type") . "xs:string")))
               (,(xs "element") ((,(xs "name") . "subtitle")
                                 (,(xs "type") . "xs:string")
                                 (,(xs "minOccurs") . "0")))))))
         (registry (xsd:walk-schema tree))
         (gd (xsd:find-group registry
                             (xsd:make-qname +demo-uri+ "header"))))
    (check "group decl registered" (not (null gd)) t)
    (check "group's particle wraps a sequence with 2 particles"
           (let ((inner-group (and gd
                                   (xsd:particle-term
                                     (xsd:group-decl-particle gd)))))
             (and (typep inner-group 'xsd:xsd-model-group)
                  (eq (xsd:model-group-compositor inner-group) :sequence)
                  (length (xsd:model-group-particles inner-group))))
           2)))

(defun test-group-ref-shares-model-group ()
  (format t "~%=== refs: <xs:group ref=...> shares declared model-group ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "group")
              ((,(xs "name") . "header"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "title") (,(xs "type") . "xs:string")))))
             (,(xs "complexType")
              ((,(xs "name") . "Doc"))
              (,(xs "sequence")
               (,(xs "group") ((,(xs "ref") . "demo:header")
                               (,(xs "minOccurs") . "1")
                               (,(xs "maxOccurs") . "1")))
               (,(xs "element") ((,(xs "name") . "body") (,(xs "type") . "xs:string")))))))
         (registry (xsd:walk-schema tree))
         (gd (xsd:find-group registry
                             (xsd:make-qname +demo-uri+ "header")))
         (doc (xsd:find-type registry (xsd:make-qname +demo-uri+ "Doc")))
         (doc-particles (xsd:model-group-particles
                          (xsd:particle-term
                            (xsd:xsd-complex-type-content-model doc))))
         (first-particle (first doc-particles))
         ;; first-particle's term IS the shared model-group object
         (declared-model-group (xsd:particle-term
                                 (xsd:group-decl-particle gd))))
    (check "group-ref particle's term IS the declared model-group (EQ)"
           (eq (xsd:particle-term first-particle) declared-model-group) t)
    (check "second particle is the local `body` element"
           (xsd:qname-local
             (xsd:element-decl-qname
               (xsd:particle-term (second doc-particles))))
           "body")))

(defun test-group-ref-overrides-occurs ()
  (format t "~%=== refs: group ref site overrides occurrence bounds ===~%")
  (let* ((tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,+demo-uri+)
              (,(xs "targetNamespace") . ,+demo-uri+))
             (,(xs "group")
              ((,(xs "name") . "item"))
              (,(xs "sequence")
               (,(xs "element") ((,(xs "name") . "x") (,(xs "type") . "xs:string")))))
             (,(xs "complexType")
              ((,(xs "name") . "List"))
              (,(xs "sequence")
               (,(xs "group") ((,(xs "ref") . "demo:item")
                               (,(xs "maxOccurs") . "unbounded")))))))
         (registry (xsd:walk-schema tree))
         (lst (xsd:find-type registry (xsd:make-qname +demo-uri+ "List")))
         (group-ref-particle
           (first (xsd:model-group-particles
                    (xsd:particle-term
                      (xsd:xsd-complex-type-content-model lst))))))
    (check "ref site max-occurs = :unbounded"
           (xsd:particle-max-occurs group-ref-particle) :unbounded)))

;;; test-group-ref-unresolved removed in Step C bite 9b — pinned
;;; walker.lisp's fail-fast xsd-walk-error semantics.
