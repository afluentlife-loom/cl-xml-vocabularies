;;;; defclass-emit.lisp — Plain-defclass emission from canonical
;;;; xsd-complex-type instances. Instructive parallel path,
;;;; retained as reference; production schema-class generation
;;;; uses install-classes.lisp's MOP path (via define-schema-
;;;; vocabulary).
;;;;
;;;; STATUS (post-three-bite-arc, sessions 38-39): the vanilla
;;;; CLOS path covered by this file is NOT promoted as a
;;;; production option. The boundary between vanilla and MOP is
;;;; discrete (whole-class), not fluid (per-slot): once any
;;;; XSD construct in a class needs MOP-only features (pattern
;;;; facets, length facets, slot-write hooks, required-attr
;;;; enforcement at make-instance, choice-exclusivity), the
;;;; whole class needs the metaclass. Real-world schemas
;;;; cross this boundary at almost every class, so production
;;;; defaults to MOP universally.
;;;;
;;;; What this file documents: the EXTENT of vanilla CLOS reach
;;;; — which XSD constructs map cleanly to plain defclass and
;;;; which require the metaclass machinery. The seam is itself
;;;; informative. Future contributors thinking about adding
;;;; metaclass features should consult this file's coverage as
;;;; the floor of "what plain CLOS gives us for free."
;;;;
;;;; Reach (covered here):
;;;;   - Class shape (slots from attrs + element children)
;;;;   - Inheritance via :superclasses
;;;;   - (integer LO HI) and (member …) facets
;;;;   - Element constructor functions paired with classes
;;;;
;;;; MOP-only territory (NOT covered here):
;;;;   - Pattern facets (regex)
;;;;   - Length / fraction-digits / total-digits
;;;;   - Slot-write hooks for re-validation on (setf slot-value)
;;;;   - Required-attribute enforcement at make-instance
;;;;   - Choice-exclusivity (compositor flattening loses this)
;;;;
;;;; Callers wanting a vanilla class for a specific canonical
;;;; type can still invoke (defclass-form-for canonical pkg)
;;;; directly — that's the escape hatch. define-schema-vocabulary
;;;; doesn't offer a :class-emitter :vanilla keyword by design.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; XSD type → CL type mapping
;;; ===================================================================

(defun cl-type-for-xs-primitive (local)
  "Map an xs: primitive's local-name to a CL type specifier.
   Falls back to T (any-CL-value) for primitives we don't have a
   clean CL type for. The mapping is conservative — multiple XSD
   integer subtypes map to CL integer; XSD's range constraints
   are facet-driven and don't fit into the CL type system without
   the metaclass machinery in install-classes.lisp."
  (cond
    ((equal local "string")  'string)
    ((equal local "boolean") '(or (eql :true) (eql :false)))
    ((equal local "decimal") 'rational)
    ((equal local "double")  'double-float)
    ((equal local "float")   'single-float)
    ;; Integer family — all map to CL integer; range constraints
    ;; (xs:int's [-2^31, 2^31-1] etc.) live as facets, validated
    ;; via the canonical model rather than the slot :type.
    ((member local '("integer" "int" "long" "short" "byte"
                     "nonNegativeInteger" "positiveInteger"
                     "nonPositiveInteger" "negativeInteger"
                     "unsignedInt" "unsignedLong"
                     "unsignedShort" "unsignedByte")
             :test #'equal)
     'integer)
    (t t)))

(defun xsd-cl-type-of (xsd-type)
  "Map an xsd-type instance to a CL type specifier. Walks the
   base chain looking for the closest xs:-namespaced ancestor
   with a CL mapping. Returns T (any-CL-value) when no clean
   mapping is found.

   Why walk the chain rather than jump to xsd-atomic-type-
   primitive: xs:int's primitive is xs:decimal (per the XSD spec,
   the numeric tower's primitive is decimal). Mapping by primitive
   alone would put xs:int's slot type at `rational`, which is
   technically correct for decimal but loses the integer
   constraint. Walking the chain finds xs:int → integer first."
  (cond
    ((null xsd-type) t)
    ((typep xsd-type 'xsd-atomic-type)
     (loop for cur = xsd-type then (xsd-type-base cur)
           while cur
           when (and (typep cur 'xsd-atomic-type)
                     (let ((qn (xsd-type-qname cur)))
                       (and qn
                            (equal (qname-namespace qn)
                                   "http://www.w3.org/2001/XMLSchema"))))
             do (let ((mapped (cl-type-for-xs-primitive
                                (qname-local (xsd-type-qname cur)))))
                  (unless (eq mapped t) (return mapped)))
           finally (return t)))
    (t t)))

;;; ===================================================================
;;; Facet-refined CL type specifiers
;;; ===================================================================
;;;
;;; Some XSD facets map directly into CL's type system:
;;;   - min-inclusive / max-inclusive on integers → (integer MIN MAX)
;;;   - enumeration → (member val1 val2 …)
;;; Others (pattern, length, fraction-digits) don't fit cleanly
;;; into compile-time CL type specifiers without (satisfies …)
;;; predicates, which would need separate function definitions.
;;; The metaclass path in install-classes.lisp handles those at
;;; runtime via slot-write hooks; defclass-emit's vanilla path
;;; covers only the facets that round-trip through CL types.

(defun parse-numeric-bound (raw)
  "RAW is either a number (from builtin facets) or a string
   (from user-declared facets). Returns the parsed CL number or
   NIL if RAW isn't recognisable. NIL → no bound (CL's `*` in
   the (integer …) syntax)."
  (cond
    ((numberp raw) raw)
    ((stringp raw) (handler-case (parse-integer raw)
                     (error () nil)))
    (t nil)))

(defun collect-enumeration-values (xsd-type)
  "Walk XSD-TYPE's facets directly (not through the base chain
   — enumeration narrows, so the most-derived enum is the only
   one that applies) and return its enumeration values as a list,
   or NIL if no enumeration is declared."
  (when (typep xsd-type 'xsd-atomic-type)
    (loop for pair in (xsd-atomic-type-facets xsd-type)
          when (eq (car pair) :enumeration)
            collect (cdr pair))))

(defun xsd-cl-type-with-facets (xsd-type)
  "Return a CL type specifier that folds in XSD facet
   constraints when they fit cleanly. Falls back to the
   unfaceted xsd-cl-type-of when no facet-mapping applies.

   Currently handles:
     - Enumeration facets → (member val1 val2 …)
     - min-inclusive / max-inclusive on integer-mapped types →
       (integer MIN MAX) with `*` for unbounded ends
   Pattern, length, fraction-digits, and other facets fall back
   to the bare type — they'd need (satisfies …) predicates that
   defclass-emit doesn't try to generate."
  (let ((base-type (xsd-cl-type-of xsd-type)))
    (cond
      ((null xsd-type) t)
      (t
       (let* ((enums (collect-enumeration-values xsd-type))
              (min-inc (and (typep xsd-type 'xsd-atomic-type)
                            (xsd-facet-effective xsd-type :min-inclusive)))
              (max-inc (and (typep xsd-type 'xsd-atomic-type)
                            (xsd-facet-effective xsd-type :max-inclusive))))
         (cond
           ;; Enumeration is the most specific — it lists exact
           ;; permitted values. (member …) overrides any range
           ;; or base-type fallback.
           (enums
            `(member ,@enums))
           ;; Range constraints on integer-mapped types: emit
           ;; (integer LO HI). NIL bound → `*` (unbounded).
           ((and (eq base-type 'integer)
                 (or min-inc max-inc))
            (let ((lo (or (parse-numeric-bound min-inc) '*))
                  (hi (or (parse-numeric-bound max-inc) '*)))
              `(integer ,lo ,hi)))
           ;; No applicable facet refinement — fall back to the
           ;; bare type.
           (t base-type)))))))

;;; ===================================================================
;;; Slot-spec construction from attribute uses
;;; ===================================================================

(defun slot-spec-from-attribute-use (use target-package)
  "Build a CLOS slot spec for an xsd-attribute-use. Returns a
   plist-style spec suitable for inclusion in a defclass form's
   slot list:
     (slot-name :initarg :slot-name-keyword
                :accessor slot-name
                :type CL-TYPE
                [:initform nil])
   Required attributes get a bare :type; optional ones get
   `(or null TYPE)` plus :initform nil. The slot-name and
   accessor symbol are interned in TARGET-PACKAGE."
  (let* ((decl (attribute-use-decl use))
         (attr-name (qname-local (attribute-decl-qname decl)))
         (slot-sym (intern attr-name target-package))
         (kw-sym (intern attr-name :keyword))
         (cl-type (xsd-cl-type-with-facets (attribute-decl-type decl)))
         (required-p (attribute-use-required-p use))
         (default (attribute-use-default use))
         (effective-type (if required-p
                             cl-type
                             `(or null ,cl-type)))
         (spec (list slot-sym
                     :initarg kw-sym
                     :accessor slot-sym
                     :type effective-type)))
    ;; Initform: explicit default if declared; otherwise NIL for
    ;; optional, no-initform for required (slot stays unbound until
    ;; explicitly initialised — make-instance with the :initarg
    ;; binds it).
    (cond
      (default
       (append spec (list :initform default)))
      ((not required-p)
       (append spec (list :initform nil)))
      (t spec))))

;;; ===================================================================
;;; Slot-spec construction from element-decls in the content model
;;; ===================================================================

(defun slot-spec-from-element-decl (decl particle target-package)
  "Build a slot spec for an xsd-element-decl appearing inside
   PARTICLE (which carries the min/max-occurs bounds). The
   particle's bounds determine optional vs required (min-occurs)
   and scalar vs list (max-occurs).

   Cardinality handling: max-occurs > 1 (or :unbounded) means
   the slot holds a list of values; CL :type becomes `list`
   (the element type isn't expressed — for that we'd need
   `(satisfies list-of-X-p)` which YAGNIs for a proof of concept).
   max-occurs = 1 with min-occurs >= 1 → required scalar with
   bare :type. max-occurs = 1 with min-occurs = 0 → optional
   scalar with `(or null TYPE)` and :initform nil."
  (let* ((local (qname-local (element-decl-qname decl)))
         (slot-sym (intern local target-package))
         (kw-sym (intern local :keyword))
         (cl-type (xsd-cl-type-with-facets (element-decl-type decl)))
         (min-occurs (particle-min-occurs particle))
         (max-occurs (particle-max-occurs particle))
         (required-p (and (numberp min-occurs) (> min-occurs 0)))
         (multi-p (or (eq max-occurs :unbounded)
                      (and (numberp max-occurs) (> max-occurs 1))))
         (effective-type
           (cond
             (multi-p 'list)
             (required-p cl-type)
             (t `(or null ,cl-type))))
         (spec (list slot-sym
                     :initarg kw-sym
                     :accessor slot-sym
                     :type effective-type)))
    (cond
      (multi-p (append spec (list :initform nil)))
      ((not required-p) (append spec (list :initform nil)))
      (t spec))))

(defun slot-specs-from-content-model (particle target-package)
  "Walk PARTICLE recursively, collecting one slot-spec per
   xsd-element-decl encountered. PARTICLE is typically the top-
   level particle wrapping an xsd-model-group (sequence, choice,
   or all). Nested model-groups get flattened — compositor
   semantics aren't preserved (a sequence's children get the same
   slot shape as a choice's). Real-world consumers wanting
   choice-exclusivity enforcement reach for the metaclass path
   in install-classes.lisp; this proof of concept keeps the
   slot-set permissive.

   xsd-wildcard particles (xs:any) silently produce no slot —
   wildcards are extension points, not named fields. Consumers
   wanting an `:any` catch-all slot would need a dedicated
   emitter that decides on the slot's name and type.

   Returns a list of slot-specs ready for inclusion in a
   defclass form. NIL if PARTICLE is NIL (empty content model),
   holds no element-decls, or holds only wildcards."
  (when particle
    (let ((term (particle-term particle)))
      (cond
        ((typep term 'xsd-model-group)
         (loop for inner in (model-group-particles term)
               appending (slot-specs-from-content-model
                           inner target-package)))
        ((typep term 'xsd-element-decl)
         (list (slot-spec-from-element-decl term particle target-package)))
        ;; xsd-wildcard or unknown term type: no slot.
        (t nil)))))

;;; ===================================================================
;;; defclass-form-for — the headline emitter
;;; ===================================================================

(defun compute-superclasses (canonical-type target-package)
  "Return the list of CLOS superclass symbols for CANONICAL-TYPE's
   defclass form. Empty list when the base is xs:anyType (the
   implicit-extends-anyType convention) — produces a class with
   no specified superclasses, defaulting to standard-object.
   Single-element list (the base's class symbol in TARGET-PACKAGE)
   when the canonical-type has another xsd-complex-type as its
   base via xs:complexContent xs:extension or xs:restriction.

   Caller is responsible for ensuring the base class is defined
   before evaluating the derived defclass form — for batch
   emission across a vocab, dependency-sort first."
  (let ((base (xsd-type-base canonical-type)))
    (cond
      ((null base) nil)
      ((not (typep base 'xsd-complex-type)) nil)
      ((let ((qn (xsd-type-qname base)))
         (and qn
              (equal (qname-namespace qn)
                     "http://www.w3.org/2001/XMLSchema")
              (equal (qname-local qn) "anyType")))
       nil)
      (t
       (let* ((base-local (qname-local (xsd-type-qname base)))
              (base-sym (intern base-local target-package)))
         (list base-sym))))))

(defun defclass-form-for (canonical-type target-package)
  "Given CANONICAL-TYPE (an xsd-complex-type instance from the
   per-vocab registry), return a `(defclass …)` form that creates
   a vanilla CLOS class representing it. The class name is
   CANONICAL-TYPE's local-name interned in TARGET-PACKAGE.

   Slots derived from BOTH the type's attribute-uses (via
   slot-spec-from-attribute-use) AND its content-model element
   particles (via slot-specs-from-content-model). Element slots
   listed first, attributes after — readers tend to scan structural
   content before metadata.

   Superclass list comes from compute-superclasses: empty when
   the base is xs:anyType (the implicit case); the base's class
   symbol when the type extends another complex type. Inherited
   slots come along via CLOS class-precedence-list — the derived
   defclass only emits LOCAL slot additions, matching XSD's
   xs:complexContent xs:extension semantics where the body holds
   only the additions.

   The form returned can be EVAL'd directly:

     (eval (defclass-form-for canonical *some-package*))
     (make-instance class-symbol :attr1 value1 :child-elt …)

   For batch emission across multiple types, dependency-sort
   first so each base class is defined before any derived class
   tries to reference it as a superclass.

   Filed: name collisions between attribute and element slots,
   anonymous types as classes, element-function emission paired
   with the defclass."
  (let* ((local (qname-local (xsd-type-qname canonical-type)))
         (class-sym (intern local target-package))
         (superclasses (compute-superclasses canonical-type target-package))
         (element-slots
           (slot-specs-from-content-model
             (xsd-complex-type-content-model canonical-type)
             target-package))
         (attribute-slots
           (loop for use in (xsd-complex-type-attribute-uses canonical-type)
                 collect (slot-spec-from-attribute-use use target-package)))
         (slot-specs (append element-slots attribute-slots)))
    `(defclass ,class-sym ,superclasses
       ,slot-specs)))

;;; ===================================================================
;;; Element function emission
;;; ===================================================================
;;;
;;; install-classes.lisp's install-element-functions defines a
;;; function on each top-level xs:element symbol that forwards to
;;; make-instance of the element's type class. That gives consumers
;;; an authoring affordance: `(html:person :id 1 :name "alice")`
;;; reads more naturally than `(make-instance 'html:person :id 1
;;; :name "alice")`. defun-form-for-element emits the same shape
;;; without the install-classes machinery — paired with defclass-
;;; form-for, the two together produce a vanilla CLOS class plus
;;; its constructor function.

(defun defun-form-for-element (element-decl target-package)
  "Given ELEMENT-DECL (an xsd-element-decl), return a `(defun …)`
   form that constructs a fresh instance of ELEMENT-DECL's type
   via make-instance. The function name is the element's local
   name interned in TARGET-PACKAGE; the function takes &rest
   initargs and forwards them to make-instance.

   Returns NIL when the element's type isn't a complex type
   (simple-typed elements don't get class instances — they're
   bare values that map to CL strings, integers, etc.).

   Caller is responsible for ensuring the class is defined
   before evaluating this form — the captured type-symbol is
   resolved at function-call time via find-class indirectly
   (CL's symbol-as-class-name dispatch in make-instance)."
  (let* ((type (element-decl-type element-decl))
         (elem-local (qname-local (element-decl-qname element-decl))))
    (when (typep type 'xsd-complex-type)
      (let* ((type-local (qname-local (xsd-type-qname type)))
             (fn-sym (intern elem-local target-package))
             (class-sym (intern type-local target-package)))
        `(defun ,fn-sym (&rest initargs)
           (apply #'make-instance ',class-sym initargs))))))
