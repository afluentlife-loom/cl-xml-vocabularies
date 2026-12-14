;;;; install-tests.lisp — MVP.3: walker → CLOS classes.
;;;;
;;;; Builds s-xsd trees, walks them into a registry, then calls
;;;; install-xsd-clos-classes to emit CLOS classes. Verifies that
;;;; the classes behave like MVP.2's hand-written classes:
;;;; make-instance, facet enforcement, required-slot, inheritance,
;;;; CLOS introspection.
;;;;
;;;; If these pass, MVP.3 is done. MVP.4 wires the install into
;;;; define-schema-vocabulary.

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Per-test package setup helpers
;;; ===================================================================

(defun make-fresh-package (full-name)
  "Create (or recreate) a package for installing CLOS classes into.
   Deletes any existing package of the name — ensures test isolation."
  (let ((existing (find-package full-name)))
    (when existing (delete-package existing)))
  (make-package full-name :use nil))

(defun walk-and-install (tree full-name)
  "Walk TREE and install classes into a fresh FULL-NAME package.
   Returns the target package."
  (let ((pkg (make-fresh-package full-name))
        (registry (xsd:walk-schema tree)))
    (xsd:install-xsd-clos-classes registry pkg)
    pkg))

;;; ===================================================================
;;; Cases
;;; ===================================================================

(defun test-install-basic ()
  (format t "~%=== install: simple complex type → CLOS class ===~%")
  (let* ((ns "http://example.com/install-test-basic")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Person"))
                  (,(xs "attribute")
                   ((,(xs "name") . "id")
                    (,(xs "type") . "xs:string")
                    (,(xs "use") . "required")))
                  (,(xs "attribute")
                   ((,(xs "name") . "age")
                    (,(xs "type") . "xs:int"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-BASIC")))
    (let ((person-class (find-class (find-symbol "Person" pkg))))
      (check "Person class installed" (not (null person-class)) t)
      (check "metaclass is xsd-complex-class"
             (typep person-class 'xsd:xsd-complex-class) t)
      (check "target-namespace preserved"
             (xsd:class-target-namespace person-class) ns))))

(defun test-install-make-instance ()
  (format t "~%=== install: make-instance on installed class ===~%")
  (let* ((ns "http://example.com/install-test-make-inst")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Person"))
                  (,(xs "attribute")
                   ((,(xs "name") . "id")
                    (,(xs "type") . "xs:string")
                    (,(xs "use") . "required")))
                  (,(xs "attribute")
                   ((,(xs "name") . "age")
                    (,(xs "type") . "xs:int"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-MAKEINST"))
         (person-sym (find-symbol "Person" pkg))
         (id-sym (find-symbol "id" pkg))
         (age-sym (find-symbol "age" pkg)))
    (let ((p (make-instance person-sym
                            (intern "id" :keyword) "p1"
                            (intern "age" :keyword) 42)))
      (check "instance created" (not (null p)) t)
      (check "typep works" (typep p person-sym) t)
      (check "id accessor returns value"
             (funcall id-sym p) "p1")
      (check "age accessor returns value"
             (funcall age-sym p) 42))))

(defun test-install-required-attr ()
  (format t "~%=== install: required attribute enforced via MOP ===~%")
  (let* ((ns "http://example.com/install-test-required")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Widget"))
                  (,(xs "attribute")
                   ((,(xs "name") . "id")
                    (,(xs "type") . "xs:string")
                    (,(xs "use") . "required"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-REQUIRED"))
         (widget-sym (find-symbol "Widget" pkg)))
    (check "make-instance with :id OK"
           (progn (make-instance widget-sym (intern "id" :keyword) "w1") :ok)
           :ok)
    (check "make-instance without :id REJECTED"
           (handler-case
               (progn (make-instance widget-sym) :no-error)
             (xsd:xsd-required-slot-missing () :raised))
           :raised)))

(defun test-install-facet-enforcement ()
  (format t "~%=== install: facets from user simple type fire on slot-write ===~%")
  (let* ((ns "http://example.com/install-test-facets")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xmlns-sym "demo") . ,ns)
                  (,(xs "targetNamespace") . ,ns))
                 ;; Simple type: xs:int restricted to [0, 100]
                 (,(xs "simpleType")
                  ((,(xs "name") . "Percent"))
                  (,(xs "restriction")
                   ((,(xs "base") . "xs:int"))
                   (,(xs "minInclusive") ((,(xs "value") . "0")))
                   (,(xs "maxInclusive") ((,(xs "value") . "100")))))
                 ;; Complex type using Percent as attribute type
                 (,(xs "complexType")
                  ((,(xs "name") . "Reading"))
                  (,(xs "attribute")
                   ((,(xs "name") . "value")
                    (,(xs "type") . "demo:Percent")
                    (,(xs "use") . "required"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-FACETS"))
         (reading-sym (find-symbol "Reading" pkg))
         (value-kw (intern "value" :keyword)))
    (check "value = 50 accepted"
           (progn (make-instance reading-sym value-kw 50) :ok) :ok)
    (check "value = 0 accepted (inclusive bound)"
           (progn (make-instance reading-sym value-kw 0) :ok) :ok)
    (check "value = 100 accepted (inclusive bound)"
           (progn (make-instance reading-sym value-kw 100) :ok) :ok)
    (check "value = 101 REJECTED"
           (handler-case
               (progn (make-instance reading-sym value-kw 101) :no-error)
             (xsd:xsd-slot-validation-error () :raised))
           :raised)
    (check "value = -1 REJECTED"
           (handler-case
               (progn (make-instance reading-sym value-kw -1) :no-error)
             (xsd:xsd-slot-validation-error () :raised))
           :raised)))

(defun test-install-builtin-facet-inheritance ()
  (format t "~%=== install: slot inherits facets from xs:* chain ===~%")
  ;; xs:unsignedByte has max-inclusive 255 (via unsignedShort's
  ;; max-inclusive 65535, etc., narrowing to 255). The slot's facets
  ;; should include that constraint even though we declare the slot
  ;; directly with :type xs:unsignedByte without any explicit facets
  ;; at the slot site.
  (let* ((ns "http://example.com/install-test-builtin-chain")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Pixel"))
                  (,(xs "attribute")
                   ((,(xs "name") . "r")
                    (,(xs "type") . "xs:unsignedByte")
                    (,(xs "use") . "required"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-BUILTIN"))
         (pixel-sym (find-symbol "Pixel" pkg))
         (r-kw (intern "r" :keyword)))
    (check "r = 0 accepted" (progn (make-instance pixel-sym r-kw 0) :ok) :ok)
    (check "r = 255 accepted"
           (progn (make-instance pixel-sym r-kw 255) :ok) :ok)
    (check "r = 256 REJECTED (unsignedByte max)"
           (handler-case
               (progn (make-instance pixel-sym r-kw 256) :no-error)
             (xsd:xsd-slot-validation-error () :raised))
           :raised)
    (check "r = -1 REJECTED (unsignedByte min)"
           (handler-case
               (progn (make-instance pixel-sym r-kw -1) :no-error)
             (xsd:xsd-slot-validation-error () :raised))
           :raised)))

(defun test-install-extension-inheritance ()
  (format t "~%=== install: xs:complexContent/xs:extension → class inheritance ===~%")
  (let* ((ns "http://example.com/install-test-extension")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xmlns-sym "demo") . ,ns)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Person"))
                  (,(xs "attribute")
                   ((,(xs "name") . "id")
                    (,(xs "type") . "xs:string")
                    (,(xs "use") . "required"))))
                 (,(xs "complexType")
                  ((,(xs "name") . "Employee"))
                  (,(xs "complexContent")
                   (,(xs "extension")
                    ((,(xs "base") . "demo:Person"))
                    (,(xs "attribute")
                     ((,(xs "name") . "dept")
                      (,(xs "type") . "xs:string"))))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-EXTENSION"))
         (person-sym (find-symbol "Person" pkg))
         (employee-sym (find-symbol "Employee" pkg)))
    (check "Employee subtypep Person"
           (subtypep employee-sym person-sym) t)
    (let ((e (make-instance employee-sym
                            (intern "id" :keyword) "e1"
                            (intern "dept" :keyword) "eng")))
      (check "Employee instance created" (not (null e)) t)
      (check "typep Employee" (typep e employee-sym) t)
      (check "typep Person (via inheritance)" (typep e person-sym) t)
      (check "inherited id accessor"
             (funcall (find-symbol "id" pkg) e) "e1")
      (check "local dept accessor"
             (funcall (find-symbol "dept" pkg) e) "eng"))))

(defun test-install-idempotent ()
  (format t "~%=== install: re-install refreshes the class in place ===~%")
  (let* ((ns "http://example.com/install-test-idempotent")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Widget"))
                  (,(xs "attribute")
                   ((,(xs "name") . "id")
                    (,(xs "type") . "xs:string"))))))
         (pkg (make-fresh-package "COM.EXAMPLE.INSTALL-IDEMPOT")))
    (let ((r1 (xsd:walk-schema tree)))
      (xsd:install-xsd-clos-classes r1 pkg))
    (let ((first-class (find-class (find-symbol "Widget" pkg))))
      ;; Re-install — ensure-class should update in place, not error
      (let ((r2 (xsd:walk-schema tree)))
        (xsd:install-xsd-clos-classes r2 pkg))
      (let ((second-class (find-class (find-symbol "Widget" pkg))))
        (check "re-install returns same class object"
               (eq first-class second-class) t)))))

(defun test-install-exports-class-symbol ()
  (format t "~%=== install: class symbol is exported ===~%")
  (let* ((ns "http://example.com/install-test-exports")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Thing"))
                  (,(xs "attribute")
                   ((,(xs "name") . "n")
                    (,(xs "type") . "xs:int"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-EXPORTS")))
    (multiple-value-bind (sym status) (find-symbol "Thing" pkg)
      (declare (ignore sym))
      (check "Thing symbol is :external" status :external))))

(defun test-install-engine-initargs ()
  "The engine slots (XSD:CONTENT, XSD:SIMPLE-CONTENT, XSD:EXTENSION-ATTRS) take
   their own symbols as initargs, which no attribute's initarg can spell
   (internal record of 2026-11-20, decision of 2026-11-19). An attribute's initarg is the keyword of its
   local name as written, so `content' spells :|content| and never met the
   engine; the attributes named CONTENT, SIMPLE-CONTENT and EXTENSION-ATTRS
   spelled :CONTENT, :SIMPLE-CONTENT and :EXTENSION-ATTRS, the engine slots'
   own keywords until then, and MAKE-INSTANCE filled both slots."
  (format t "~%=== install: the engine slots' initargs (internal record of 2026-11-20) ===~%")
  (let* ((ns "http://example.com/install-test-engine-initargs")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "UpContent"))
                  (,(xs "sequence") ()
                   (,(xs "element")
                    ((,(xs "name") . "x")
                     (,(xs "type") . "xs:string")
                     (,(xs "minOccurs") . "0"))))
                  (,(xs "attribute")
                   ((,(xs "name") . "CONTENT")
                    (,(xs "type") . "xs:string")))
                  (,(xs "attribute")
                   ((,(xs "name") . "content")
                    (,(xs "type") . "xs:string"))))
                 (,(xs "complexType")
                  ((,(xs "name") . "UpSimple"))
                  (,(xs "simpleContent") ()
                   (,(xs "extension")
                    ((,(xs "base") . "xs:string"))
                    (,(xs "attribute")
                     ((,(xs "name") . "SIMPLE-CONTENT")
                      (,(xs "type") . "xs:string"))))))
                 (,(xs "complexType")
                  ((,(xs "name") . "UpExt"))
                  (,(xs "attribute")
                   ((,(xs "name") . "EXTENSION-ATTRS")
                    (,(xs "type") . "xs:string"))))))
         (pkg (walk-and-install tree "COM.EXAMPLE.INSTALL-ENGINE-INITARGS")))
    (flet ((attr-and-engine (type attr engine)
             (handler-case
                 (let ((i (make-instance (find-symbol type pkg)
                                         (intern attr :keyword) "attr-value")))
                   (list (slot-value i (find-symbol attr pkg))
                         (and (slot-boundp i engine) (slot-value i engine))))
               (error (e) (type-of e)))))
      (check "an attribute CONTENT takes :CONTENT; the content slot nothing"
             (attr-and-engine "UpContent" "CONTENT" 'xsd:content)
             '("attr-value" nil))
      (check "an attribute `content' takes :|content|; the content slot nothing"
             (attr-and-engine "UpContent" "content" 'xsd:content)
             '("attr-value" nil))
      (check "an attribute SIMPLE-CONTENT takes :SIMPLE-CONTENT; the engine slot nothing"
             (attr-and-engine "UpSimple" "SIMPLE-CONTENT" 'xsd:simple-content)
             '("attr-value" nil))
      (check "an attribute EXTENSION-ATTRS takes :EXTENSION-ATTRS; the engine slot nothing"
             (attr-and-engine "UpExt" "EXTENSION-ATTRS" 'xsd:extension-attrs)
             '("attr-value" nil)))
    (check "the content slot is constructed by its own symbol"
           (handler-case
               (slot-value (make-instance (find-symbol "UpContent" pkg) 'xsd:content (list "kid"))
                           'xsd:content)
             (error (e) (type-of e)))
           '("kid"))))

(defun test-install-constructor-name-reader ()
  "An attribute whose local name is also a top-level element of complex
   type shares that element constructor's home symbol, and gets no reader
   (internal record of 2026-11-20, decision of 2026-11-20): the constructor's SETF FDEFINITION replaced
   the reader (which then ran the constructor), and a second install
   failed on the ordinary function, leaving the classes half-reinstalled
   (the other readers' methods gone). The shape of cl-ooxml's wml
   `comments'; `solo', with no element of its name, keeps its reader."
  (format t "~%=== install: no reader where an element constructor holds the name (internal record of 2026-11-20) ===~%")
  (let* ((ns "http://example.com/install-test-constructor-name")
         (tree `(,(xs "schema")
                 ((,(xmlns-sym "xs") . ,+xs-uri+)
                  (,(xmlns-sym "t") . ,ns)
                  (,(xs "targetNamespace") . ,ns))
                 (,(xs "complexType")
                  ((,(xs "name") . "Leaf"))
                  (,(xs "attribute")
                   ((,(xs "name") . "v")
                    (,(xs "type") . "xs:string"))))
                 (,(xs "complexType")
                  ((,(xs "name") . "Doc"))
                  (,(xs "attribute")
                   ((,(xs "name") . "shared")
                    (,(xs "type") . "xs:string")))
                  (,(xs "attribute")
                   ((,(xs "name") . "solo")
                    (,(xs "type") . "xs:string"))))
                 (,(xs "element")
                  ((,(xs "name") . "shared") (,(xs "type") . "t:Leaf")))))
         (pkg (make-fresh-package "COM.EXAMPLE.INSTALL-CONSTRUCTOR-NAME"))
         (registry (xsd:walk-schema tree)))
    (xsd:install-xsd-clos-classes registry pkg)
    (xsd:install-element-functions registry pkg)
    (let ((shared (find-symbol "shared" pkg))
          (solo (find-symbol "solo" pkg))
          (doc (find-symbol "Doc" pkg)))
      (flet ((readers (slot-name)
               (let ((d (find slot-name (closer-mop:class-direct-slots (find-class doc))
                              :key #'closer-mop:slot-definition-name)))
                 (closer-mop:slot-definition-readers d)))
             (solo-read ()
               (handler-case
                   (let ((i (make-instance doc (intern "solo" :keyword) "O")))
                     (funcall solo i))
                 (error (e) (type-of e)))))
        (check "the shared attribute's slot has no reader"
               (readers shared) '())
        (check "the control `solo' keeps its reader"
               (readers solo) (list solo))
        (check "the element function makes the element's type"
               (handler-case (class-name (class-of (funcall shared)))
                 (error (e) (type-of e)))
               (find-symbol "Leaf" pkg))
        (check "the shared attribute is read by SLOT-VALUE"
               (handler-case
                   (slot-value (make-instance doc (intern "shared" :keyword) "S") shared)
                 (error (e) (type-of e)))
               "S")
        (check "a second install of the classes succeeds"
               (handler-case (progn (xsd:install-xsd-clos-classes registry pkg) :ok)
                 (error (e) (type-of e)))
               :ok)
        (check "…and the control's reader still answers"
               (solo-read) "O")))))
