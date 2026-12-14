;;;; install-classes.lisp — Walker output → CLOS classes via MOP.
;;;;
;;;; The walker (walker.lisp) produces an xsd-registry populated with
;;;; struct instances: xsd-complex-type, xsd-atomic-type, etc. This
;;;; module TURNS that struct representation into live CLOS classes
;;;; via `closer-mop:ensure-class`, one per complex type, using the
;;;; `xsd-complex-class` metaclass (mop.lisp).
;;;;
;;;; After install:
;;;;
;;;;   - `(find-class 'target-package:Person)` returns the class
;;;;   - `(make-instance 'target-package:Person :id ...)` constructs
;;;;     a validated instance
;;;;   - Slot writes go through slot-value-using-class and fire facet
;;;;     validators (set up via compute-effective-slot-definition)
;;;;   - Inheritance is CLOS-native (class-precedence-list, subtypep,
;;;;     typep all work for free)
;;;;
;;;; Scope for MVP.3:
;;;;   ✓ Complex types → CLOS classes
;;;;   ✓ Attribute uses → slots with :initarg, :readers, :required,
;;;;     :facets (flattened through the attr-type's base chain)
;;;;   ✓ xs:complexContent/xs:extension → direct-superclasses link
;;;;   ✗ Simple types → deftype (deferred to MVP.4)
;;;;   ✗ Element functions that make-instance (deferred to MVP.4)
;;;;   ✗ Content-model attached to classes (deferred — separate walker)
;;;;
;;;; The walker's struct-based registry stays live alongside the
;;;; installed CLOS classes — MVP.4 will switch the define-schema-
;;;; vocabulary macro to use this install path.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Facet collection — flatten through attr-type's base chain
;;; ===================================================================

(defun collect-type-facets-for-slot (type)
  "Walk TYPE's base chain, collecting the facets each atomic-type
   ancestor declares. First-declared-wins for non-enumeration kinds
   (matches XSD's restriction-narrows-base semantics). Enumerations
   are a special case: the first level with any enumeration entries
   owns the whole set — later (base-ward) levels' enumerations are
   ignored even if they name more values, because XSD restriction
   narrows and the derived's enum must be a subset of base's.
   Checking just the derived set suffices for spec-valid schemas.

   Returns an alist of (kind . raw-value) — same shape the
   compute-effective-slot-definition method expects for MERGE."
  (let ((seen-kinds '())
        (enum-level nil)
        (result '()))
    (loop for cur = type then (xsd-type-base cur)
          while cur
          when (typep cur 'xsd-atomic-type)
            do (dolist (f (xsd-atomic-type-facets cur))
                 (let ((kind (car f)))
                   (cond
                     ((eq kind :enumeration)
                      ;; Record enums only from the closest level
                      ;; that declares any.
                      (when (or (null enum-level) (eq enum-level cur))
                        (setf enum-level cur)
                        (push f result)))
                     ((not (member kind seen-kinds))
                      (push kind seen-kinds)
                      (push f result))))))
    (nreverse result)))

;;; ===================================================================
;;; Slot-spec construction
;;; ===================================================================

(defun build-slot-spec-from-attribute-use (use target-package
                                           &key constructor-names)
  "Build a canonical slot specifier (plist form, as expected by
   ensure-class's :direct-slots) from an xsd-attribute-use.

   The slot name is interned in TARGET-PACKAGE using the attribute's
   local-name (preserve-case). The :initarg is the keyword of that
   same name. Readers/writers are generated so callers can do
   `(slot-name obj)` and `(setf (slot-name obj) v)`.

   No reader when the local name is among CONSTRUCTOR-NAMES (the
   vocabulary's element constructors, ELEMENT-CONSTRUCTOR-NAMES): that
   symbol's function cell is the element's constructor, which replaced
   the reader and made a second install fail (internal record of 2026-11-20 H2; internal record of 2026-11-20,
   decision of 2026-11-20). The writer stays; SLOT-VALUE reads the slot.

   Custom initargs the xsd-complex-class metaclass recognises:
     :xsd-name  — the original XSD local-name (string, for
                  serialisation round-trip)
     :required  — whether XSD marked this attribute use=\"required\"
     :facets    — the flat facet alist for validation"
  (let* ((decl (attribute-use-decl use))
         (local-name (qname-local (attribute-decl-qname decl)))
         (slot-sym (intern local-name target-package))
         (initarg-kw (intern local-name :keyword)))
    (list :name slot-sym
          :initargs (list initarg-kw)
          :readers (unless (member local-name constructor-names :test #'string=)
                     (list slot-sym))
          :writers (list `(setf ,slot-sym))
          :xsd-name local-name
          :required (attribute-use-required-p use)
          :facets (collect-type-facets-for-slot
                    (attribute-decl-type decl)))))

;;; ===================================================================
;;; Per-complex-type class installation
;;; ===================================================================

(defun resolve-superclass (complex-type target-package)
  "Return the CLOS class that should be the direct superclass of
   COMPLEX-TYPE's generated class. If COMPLEX-TYPE has a base that
   is itself a complex-type AND that base's class is already
   installed (in TARGET-PACKAGE or elsewhere), return it. Otherwise
   return the class for standard-object — xsd-complex-class
   inherits from standard-class, so any root works.

   Returning standard-object is the right default for top-of-chain
   types (those whose base is xs:anyType or xs:anyComplexType —
   XSD roots that don't need explicit superclass representation)."
  (let ((base (xsd-type-base complex-type)))
    (cond
      ((and (typep base 'xsd-complex-type)
            ;; Only link if the base is also a USER-declared type
            ;; (has a concrete class we'll install). The walker
            ;; currently sets base = xs:anyType by default for
            ;; complex types without complexContent; those should
            ;; get standard-object, not a class for anyType.
            (let ((base-class (find-class
                                (intern (qname-local
                                          (xsd-type-qname base))
                                        target-package)
                                nil)))
              base-class))
       (find-class (intern (qname-local (xsd-type-qname base))
                           target-package)))
      (t (find-class 'standard-object)))))

(defun build-extension-attrs-slot-spec (target-package)
  "Build the slot spec for the extension-attrs slot. Every
   xsd-complex-class instance gets this slot to capture
   foreign-namespace attributes that don't map to any defined
   slot — Word 2010's w14:paraId / w14:textId on CT_P, xml:space
   on CT_Text, and various Microsoft / vendor extensions.

   Format: alist of (key-string . value-string). Keys are the
   raw attribute names (with namespace prefix preserved if it
   appeared so in the source). Round-trip preserves them
   verbatim.

   Without this slot, foreign-namespace attrs would silently drop
   during DOM→CLOS, making the round-trip lossy on real-world
   docx files (which use w14:* extensions extensively).

   The slot is named EXTENSION-ATTRS, this package's symbol, never one in
   TARGET-PACKAGE: there it would be the attribute or element of that local
   name, and an attribute `extension-attrs' merged with this slot (internal record of 2026-11-19,
   decision of 2026-11-19). Its initarg is that symbol too, never :EXTENSION-ATTRS: an
   attribute's initarg is the keyword of its local name as written, so an
   attribute named EXTENSION-ATTRS spelled this slot's (internal record of 2026-11-20).
   TARGET-PACKAGE is kept for the callers' symmetry."
  (declare (ignore target-package))
  (let ((sym 'extension-attrs))
    (list :name sym
          :initform 'nil
          :initfunction (lambda () nil)
          :initargs (list sym)
          :readers (list sym)
          :writers (list `(setf ,sym))
          :type 'list)))

(defun build-content-slot-spec (complex-type target-package)
  "Build a slot spec for COMPLEX-TYPE's child-content storage,
   returning NIL when no content slot is needed (:empty content).

   Three cases driven by the complex-type's content-type:

   :empty         → no slot (the type has no content)
   :element-only  → 'content slot, list of child instances in
                    document order
   :mixed         → 'content slot, list of (or string instance) —
                    interleaved text and child elements per the
                    document order
   :simple        → 'simple-content slot, holds the typed-value
                    of the simple-content (e.g. the xsd:string
                    value of CT_Text)

   The 'content slot keeps document-order intact so round-trip
   serialisation is correct without auxiliary metadata. Slot-level
   typing is loose (just 'list); per-child-type accessors are
   layered on top by callers when they need typed views.

   The slots are named CONTENT and SIMPLE-CONTENT, this package's symbols,
   never ones in TARGET-PACKAGE: there `content' is the vocabulary's element
   or attribute of that name — an attribute `content' merged with the
   content slot, and an element `content''s function replaced its reader
   (internal record of 2026-11-19, decision of 2026-11-19). Each slot's initarg is its own symbol, never
   :CONTENT or :SIMPLE-CONTENT: an attribute's initarg is the keyword of its
   local name as written, so an attribute named CONTENT spelled the content
   slot's and MAKE-INSTANCE filled both (internal record of 2026-11-20, decision of 2026-11-19). Every
   constructor here sets these slots by SLOT-VALUE."
  (declare (ignore target-package))
  (let ((ct (xsd-complex-type-content-type complex-type)))
    (case ct
      ((:element-only :mixed)
       (let ((sym 'content))
         (list :name sym
               :initform 'nil
               :initfunction (lambda () nil)
               :initargs (list sym)
               :readers (list sym)
               :writers (list `(setf ,sym))
               :type 'list)))
      (:simple
       (let ((sym 'simple-content))
         (list :name sym
               :initform 'nil
               :initfunction (lambda () nil)
               :initargs (list sym)
               :readers (list sym)
               :writers (list `(setf ,sym)))))
      (otherwise nil))))

(defun install-complex-class (complex-type target-package
                              &key constructor-names)
  "Create (or update) a CLOS class for COMPLEX-TYPE in
   TARGET-PACKAGE. Returns the class object.

   Slots:
   - One slot per attribute-use (built via
     build-slot-spec-from-attribute-use; no reader where
     CONSTRUCTOR-NAMES holds its local name)
   - One content slot when content-type is :element-only / :mixed
     ('content, list of children) or :simple ('simple-content,
     typed value). Built via build-content-slot-spec.

   ensure-class is idempotent — calling again with the same name
   updates the class in place (CLOS's class-redefinition machinery
   handles existing instances via update-instance-for-redefined-
   class). Re-walking a schema refreshes without breaking live
   instances."
  (let* ((qname (xsd-type-qname complex-type))
         (class-name (intern (qname-local qname) target-package))
         (superclass (resolve-superclass complex-type target-package))
         ;; Export the class symbol so it's discoverable via
         ;; find-symbol with :external status and shows in
         ;; do-external-symbols.
         (_ (export class-name target-package))
         (attribute-slot-specs
           (mapcar (lambda (use)
                     (build-slot-spec-from-attribute-use
                       use target-package
                       :constructor-names constructor-names))
                   (xsd-complex-type-attribute-uses complex-type)))
         (content-slot-spec
           (build-content-slot-spec complex-type target-package))
         (extension-slot-spec
           (build-extension-attrs-slot-spec target-package))
         (slot-specs (append attribute-slot-specs
                             (when content-slot-spec
                               (list content-slot-spec))
                             (list extension-slot-spec))))
    (declare (ignore _))
    (closer-mop:ensure-class
      class-name
      :direct-superclasses (list superclass)
      :direct-slots slot-specs
      :metaclass 'xsd-complex-class
      :target-namespace (qname-namespace qname)
      ;; Carry the xsd-complex-type onto the class for serialiser /
      ;; reflection use. (class-xsd-type instance-or-class) returns
      ;; this; from it the content-model, content-type, attribute-uses
      ;; etc. are reachable without registry lookup.
      :xsd-type complex-type)))

;;; ===================================================================
;;; Registry-wide entry point
;;; ===================================================================

(defun install-xsd-clos-classes (registry target-package)
  "Install CLOS classes for every complex type in REGISTRY into
   TARGET-PACKAGE.

   Returns a list of the class objects created. Order is dependency-
   sorted: a derived complex type's base is installed before the
   derived itself, so resolve-superclass can look up the base via
   find-class. The sort uses the xsd-type-base chain as the
   dependency edge.

   Idempotent — repeatable calls refresh existing classes in place.

   TARGET-PACKAGE must exist. The caller (typically define-schema-
   vocabulary) creates it; MVP.3 tests pass a pre-made package.

   An attribute whose local name is an element constructor's in REGISTRY
   (ELEMENT-CONSTRUCTOR-NAMES) gets no reader: both are one symbol in
   TARGET-PACKAGE, and its function cell is the constructor's (internal record of 2026-11-20,
   decision of 2026-11-20)."
  (let ((complex-types
          (loop for type being the hash-values of (registry-types registry)
                when (typep type 'xsd-complex-type)
                  collect type))
        (constructor-names (element-constructor-names registry)))
    (let ((sorted (topo-sort-complex-types complex-types)))
      (mapcar (lambda (ct)
                (install-complex-class ct target-package
                                       :constructor-names constructor-names))
              sorted))))

;;; ===================================================================
;;; Element functions
;;; ===================================================================
;;;
;;; For each top-level xs:element declaration whose type is a complex
;;; type, bind the element's local-name as a function in the target
;;; package — `(html:person :id "p1")` forwards to `(make-instance
;;; 'html:Person :id "p1")`. The element symbol is also usable as a
;;; tag in s-xml tree data; CL's separate function/value cells let
;;; one symbol play both roles.

(defun install-element-functions (registry target-package)
  "For each top-level xs:element declaration whose type is a complex
   type installed in TARGET-PACKAGE, define an element function.
   The function's fdefinition on the element symbol forwards all
   keyword arguments to make-instance of the corresponding type
   class.

   Returns the list of element-function symbols defined.

   For elements with simple types (or with types that didn't get a
   complex-class installed for any reason), no function is defined
   — authors hand-build those as bare s-xml. Rare in practice;
   top-level elements are usually wrappers around complex types."
  (let ((result '()))
    (loop for decl being the hash-values of (registry-elements registry)
          for type = (element-decl-type decl)
          when (element-constructor-p decl)
            do (let* ((elem-local (qname-local (element-decl-qname decl)))
                      (type-local (qname-local (xsd-type-qname type)))
                      (elem-sym (intern elem-local target-package))
                      (type-sym (intern type-local target-package)))
                 ;; Capture TYPE-SYM in the closure so later class
                 ;; redefinition (via re-install) is picked up
                 ;; through fresh find-class lookups.
                 (setf (fdefinition elem-sym)
                       (let ((captured-type-sym type-sym))
                         (lambda (&rest initargs)
                           (apply #'make-instance captured-type-sym
                                  initargs))))
                 (push elem-sym result)))
    (nreverse result)))

(defun element-constructor-p (decl)
  "Whether INSTALL-ELEMENT-FUNCTIONS makes a constructor for the
   top-level element DECL: its type is a complex type."
  (typep (element-decl-type decl) 'xsd-complex-type))

(defun element-constructor-names (registry)
  "The local names of REGISTRY's top-level elements that get an element
   constructor (ELEMENT-CONSTRUCTOR-P). Each is interned in the same home
   as an attribute slot of that local name, so INSTALL-XSD-CLOS-CLASSES
   gives such a slot no reader: the constructor's SETF FDEFINITION
   replaced it, and a second install then failed on the ordinary
   function (internal record of 2026-11-20 H2; internal record of 2026-11-20, decision of 2026-11-20)."
  (loop for decl being the hash-values of (registry-elements registry)
        when (element-constructor-p decl)
          collect (qname-local (element-decl-qname decl))))

(defun topo-sort-complex-types (types)
  "Sort TYPES so that every type's xsd-type-base (when also in
   TYPES) comes before the type. A simple forward-pass algorithm —
   for cycles (which XSD forbids) the loop terminates with a
   partial result since each pass marks progress."
  (let ((installed (make-hash-table :test 'eq))
        (result '())
        (remaining types))
    (loop while remaining
          for progress = nil
          do (setf remaining
                   (loop for type in remaining
                         for base = (xsd-type-base type)
                         for base-in-list = (and base (member base types))
                         if (or (null base-in-list)
                                (gethash base installed))
                           do (push type result)
                              (setf (gethash type installed) t
                                    progress t)
                         else collect type))
             (unless progress
               ;; Cycle — shouldn't happen for valid XSD; break out
               (return (nreverse result))))
    (nreverse result)))
