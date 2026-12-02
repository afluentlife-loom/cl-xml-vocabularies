;;;; mop.lisp — XSD types as CLOS via the MOP.
;;;;
;;;; See design_xsd_via_clos_mop.md for the full rationale. This file
;;;; implements MVP.1 (the metaclass skeleton) and provides the surface
;;;; used by MVP.2's hand-written-type tests.
;;;;
;;;; What's here:
;;;;
;;;;   xsd-complex-class           metaclass carrying schema metadata
;;;;                               (target-namespace, content-model,
;;;;                               xsd-annotation)
;;;;
;;;;   xsd-direct-slot-definition  per-slot XSD metadata at
;;;;                               declaration — facets alist, xsd-name
;;;;                               string, required-p flag
;;;;
;;;;   xsd-effective-slot-definition  post-CPL-merge slot with
;;;;                               facets accumulated from every
;;;;                               direct slot along the class
;;;;                               precedence list, plus the compiled
;;;;                               facet validator
;;;;
;;;;   MOP methods — direct-slot-definition-class,
;;;;                 effective-slot-definition-class,
;;;;                 compute-effective-slot-definition,
;;;;                 (setf slot-value-using-class),
;;;;                 shared-initialize :before
;;;;
;;;; Not here (future MVP stages):
;;;;
;;;;   Walker that emits defclass forms (MVP.3)
;;;;   define-schema-vocabulary using this metaclass (MVP.4)
;;;;   Simple-type deftype generation
;;;;   Element-as-function definitions
;;;;   Content-model walker / serialiser
;;;;
;;;; The existing struct-based code (model.lisp et al.) stays loaded
;;;; alongside; neither calls the other. The rewrite migrates one
;;;; concern at a time.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Metaclass
;;; ===================================================================

(defclass xsd-complex-class (standard-class)
  ((target-namespace :initarg :target-namespace
                     :initform nil
                     :documentation
                     "The XSD targetNamespace URI string for this
                      type's declaring schema. Authoritative per-class;
                      a package may host classes from multiple
                      namespaces in principle, though conventionally
                      one-namespace-per-package is the norm.")
   (content-model    :initarg :content-model
                     :initform nil
                     :documentation
                     "The ordered content-particle tree as produced by
                      the walker (sequence/choice/all with child
                      particles and occurrence bounds). Not a slot set
                      because XSD's content ordering doesn't map onto
                      CLOS's unordered slots. A separate content-model
                      walker consults this during (de)serialisation
                      and child validation.")
   (xsd-type         :initarg :xsd-type
                     :initform nil
                     :documentation
                     "The xsd-complex-type this class was generated
                      from. Provides full schema reflection — qname,
                      content-model, content-type, attribute-uses —
                      without requiring the schema's registry to be
                      looked up at runtime. Set by install-complex-
                      class. Powers the CLOS → DOM serialiser's
                      element-name lookup and downstream operations
                      that need schema info beyond what the slot list
                      carries.")
   (xsd-annotation   :initarg :xsd-annotation
                     :initform nil))
  (:documentation
   "Metaclass for schema-derived complex types. Subclasses STANDARD-
    CLASS; instances ARE regular standard-objects extended with
    facet-backed validation at slot-write time and required-slot
    enforcement at initialisation."))

;;; Readers unwrap single-element lists that CLOS wraps around class
;;; option values. `(:target-namespace "x")` as a class option passes
;;; `("x")` to the slot; the reader returns the scalar form the user
;;; expects. Falls through on nil or already-scalar values.
(defun unwrap-class-option (v)
  (cond ((null v) nil)
        ((and (consp v) (null (cdr v))) (first v))
        (t v)))

(defun class-target-namespace (class)
  (unwrap-class-option (slot-value class 'target-namespace)))

(defun class-content-model (class)
  (unwrap-class-option (slot-value class 'content-model)))

(defun class-xsd-type (class)
  "Return the xsd-complex-type this class was generated from, or
   NIL when the class isn't schema-derived (or wasn't installed
   with the new install-complex-class that passes :xsd-type)."
  (unwrap-class-option (slot-value class 'xsd-type)))

(defun class-xsd-annotation (class)
  (unwrap-class-option (slot-value class 'xsd-annotation)))

(defmethod closer-mop:validate-superclass
    ((class xsd-complex-class) (super standard-class))
  ;; xsd-complex-class may inherit from any standard-class (including
  ;; itself). Required for the metaclass to be instantiable with the
  ;; standard-object root.
  t)

(defmethod closer-mop:validate-superclass
    ((class standard-class) (super xsd-complex-class))
  ;; A standard-class cannot subclass an xsd-complex-class directly
  ;; (lose the metaclass) — but if the subclass is also an
  ;; xsd-complex-class the forward method below allows it.
  nil)

(defmethod closer-mop:validate-superclass
    ((class xsd-complex-class) (super xsd-complex-class))
  t)

;;; ===================================================================
;;; Slot definition subclasses
;;; ===================================================================

(defclass xsd-direct-slot-definition
          (closer-mop:standard-direct-slot-definition)
  ((facets     :initarg :facets     :accessor slot-facets     :initform nil)
   (xsd-name   :initarg :xsd-name   :accessor slot-xsd-name   :initform nil)
   (required-p :initarg :required   :accessor slot-required-p :initform nil))
  (:documentation
   "Direct slot — carries the XSD metadata declared at the slot
    site. FACETS is an alist of (kind . raw-value); compiled into
    closures only at effective-slot-definition time."))

(defclass xsd-effective-slot-definition
          (closer-mop:standard-effective-slot-definition)
  ((facets              :initarg :facets     :accessor slot-facets     :initform nil)
   (xsd-name            :initarg :xsd-name   :accessor slot-xsd-name   :initform nil)
   (required-p          :initarg :required   :accessor slot-required-p :initform nil)
   (compiled-validator  :accessor slot-compiled-validator :initform nil))
  (:documentation
   "Effective slot — post-CPL. FACETS is the APPEND of every direct
    slot's facets along the class precedence list, which implements
    XSD's restriction-narrows-base semantics automatically: a
    subclass refining a slot's facets adds its own checks on top of
    the inherited ones, not replacing them. COMPILED-VALIDATOR is a
    single closure that runs all effective facets sequentially;
    slot-value-using-class invokes it at write time."))

(defmethod closer-mop:direct-slot-definition-class
    ((class xsd-complex-class) &rest initargs)
  (declare (ignore initargs))
  (find-class 'xsd-direct-slot-definition))

(defmethod closer-mop:effective-slot-definition-class
    ((class xsd-complex-class) &rest initargs)
  (declare (ignore initargs))
  (find-class 'xsd-effective-slot-definition))

;;; ===================================================================
;;; Effective slot construction — merge facets through the CPL
;;; ===================================================================

(defmethod closer-mop:compute-effective-slot-definition
    ((class xsd-complex-class) name direct-slots)
  (declare (ignore name))
  (let ((effective (call-next-method)))
    ;; compute-effective-slot-definition is called with the list of
    ;; direct-slot-definitions from each class in the precedence list
    ;; that defines this slot name. append gives us their combined
    ;; facets; some/boolean-or gives us required-p; xsd-name
    ;; resolves to the most-derived declaration (car of direct-slots
    ;; per MOP convention).
    (let ((merged-facets
            (loop for d in direct-slots
                  when (typep d 'xsd-direct-slot-definition)
                    append (slot-facets d)))
          (merged-required
            ;; any direct slot flagged required makes the effective
            ;; required — SOME over a filtered list handles the
            ;; "conditional aggregate" cleanly without LOOP's
            ;; prohibited when+thereis combination.
            (some (lambda (d)
                    (and (typep d 'xsd-direct-slot-definition)
                         (slot-required-p d)))
                  direct-slots))
          (merged-name
            (loop for d in direct-slots
                  when (and (typep d 'xsd-direct-slot-definition)
                            (slot-xsd-name d))
                    return (slot-xsd-name d))))
      (setf (slot-facets effective) merged-facets
            (slot-required-p effective) merged-required
            (slot-xsd-name effective) merged-name
            (slot-compiled-validator effective)
            (when merged-facets
              (compile-slot-effective-validator
               (loop for d in direct-slots
                     when (and (typep d 'xsd-direct-slot-definition)
                               (slot-facets d))
                       collect (slot-facets d))))))
    effective))

(defun compile-slot-effective-validator (step-facets)
  "Given a slot's facet alists, ONE PER CLASS in the CPL that
   declares it, return a single closure that applies every facet of
   every step in sequence. Returns NIL on pass or (values :fail kind
   raw-value) on first violation.

   Each step is compiled on its own by compile-facets-for-type (reused
   verbatim — facet compilation stays in one place), because a step is
   the unit XSD 1.1 Part 2 §4.3.4.2 combines patterns over: `pattern
   facets specified on the same step in a type derivation are ORed
   together, while pattern facets specified on different steps of a
   type derivation are ANDed together'. One compile over the appended
   alist would OR the patterns of two classes."
  (let ((compiled (loop for facets in step-facets
                        append (mapcar (lambda (pair) (list* (car pair) facets (cdr pair)))
                                       (compile-facets-for-type facets)))))
    (lambda (value)
      (loop for (kind facets . validator) in compiled
            unless (funcall validator value)
              return (values :fail kind
                             (cdr (find kind facets :key #'car)))
            finally (return nil)))))

;;; ===================================================================
;;; Slot-write validation
;;; ===================================================================

(define-condition xsd-slot-validation-error (error)
  ((slot-name :initarg :slot-name :reader xsd-sv-err-slot-name)
   (value     :initarg :value     :reader xsd-sv-err-value)
   (kind      :initarg :kind      :reader xsd-sv-err-kind)
   (limit     :initarg :limit     :reader xsd-sv-err-limit))
  (:report (lambda (c stream)
             (format stream "XSD slot validation: ~A = ~S violates ~S~@[ (~S)~]"
                     (xsd-sv-err-slot-name c)
                     (xsd-sv-err-value c)
                     (xsd-sv-err-kind c)
                     (xsd-sv-err-limit c)))))

(defvar *skip-slot-validation* nil
  "When non-NIL, (setf slot-value) on xsd-complex-class instances
   skips the compiled facet validator. Useful when populating
   instances from already-validated source content (e.g. parsing
   a real-world document that passed its origin tool's validation
   and may use representation conventions our validators don't
   yet model — hexBinary in character-count vs byte-count, etc.)
   Bind dynamically around DOM→CLOS conversion or bulk loading.")

(defmethod (setf closer-mop:slot-value-using-class)
    (new-value
     (class xsd-complex-class)
     object
     (slot xsd-effective-slot-definition))
  (let ((validator (slot-compiled-validator slot)))
    (when (and validator (not *skip-slot-validation*))
      (multiple-value-bind (result kind limit) (funcall validator new-value)
        (declare (ignore result))
        (when kind
          (error 'xsd-slot-validation-error
                 :slot-name (or (slot-xsd-name slot)
                                (closer-mop:slot-definition-name slot))
                 :value new-value
                 :kind kind
                 :limit limit)))))
  (call-next-method))

;;; ===================================================================
;;; Required-slot enforcement
;;; ===================================================================

(define-condition xsd-required-slot-missing (error)
  ((slot-name :initarg :slot-name :reader xsd-req-err-slot-name)
   (class     :initarg :class     :reader xsd-req-err-class))
  (:report (lambda (c stream)
             (format stream "XSD required slot ~A unbound on ~A"
                     (xsd-req-err-slot-name c)
                     (class-name (xsd-req-err-class c))))))

(define-condition xsd-unknown-initarg (error)
  ((class   :initarg :class   :reader xsd-ui-err-class)
   (initarg :initarg :initarg :reader xsd-ui-err-initarg)
   (allowed :initarg :allowed :reader xsd-ui-err-allowed))
  (:report (lambda (c stream)
             (format stream
                     "XSD class ~S: unknown initarg ~S. Allowed: ~S"
                     (class-name (xsd-ui-err-class c))
                     (xsd-ui-err-initarg c)
                     (xsd-ui-err-allowed c)))))

(defun xsd-class-valid-initargs (class)
  "Collect every `:initarg` declared on any slot of CLASS (walking
   the CPL). This is the acceptable initarg set for
   (make-instance class ...) on a schema-derived class — we enforce
   it explicitly rather than rely on standard CLOS validation,
   which can be silently disabled by any method in the shared-
   initialize / initialize-instance GF chain adding
   `&allow-other-keys`."
  (let ((result '()))
    (dolist (slot (closer-mop:class-slots class))
      (dolist (ia (closer-mop:slot-definition-initargs slot))
        (pushnew ia result :test #'eq)))
    result))

;;; ===================================================================
;;; Unknown-initarg enforcement at make-instance time
;;; ===================================================================
;;;
;;; Standard CLOS validates initargs at initialize-instance time, raising
;;; SIMPLE-ERROR / PROGRAM-ERROR on unknown ones — BEFORE any
;;; shared-initialize :after methods run. So an :after method on
;;; shared-initialize can't surface our xsd-unknown-initarg condition;
;;; standard CLOS errors out first with its own (less informative)
;;; condition class.
;;;
;;; The fix: specialise make-instance on the metaclass and run our
;;; validation before delegating. make-instance's first arg is the
;;; class object; specialising on `(class xsd-complex-class)` dispatches
;;; only when the class's metaclass is ours, leaving other classes
;;; untouched. Our pre-check runs first, signals xsd-unknown-initarg
;;; with the offending key + the allowed set on rejection, and only
;;; calls call-next-method on the success path. Standard CLOS validation
;;; in the next-method then sees only known initargs (because we've
;;; already filtered) and passes through silently.
;;;
;;; This is the spec-compliant equivalent of the wider failure mode
;;; `&allow-other-keys` would produce — narrow opt-in for the metaclass's
;;; instances rather than global validation-disabling that propagates
;;; through the GF chain.

(defmethod make-instance ((class xsd-complex-class) &rest initargs &key &allow-other-keys)
  ;; Standard CLOS finalises a class lazily — at first make-instance.
  ;; The standard primary method handles finalisation as part of its
  ;; work, but our :around-style intercept runs BEFORE the primary, so
  ;; class-slots may not yet be populated. Force finalisation here so
  ;; xsd-class-valid-initargs has the effective slot list to read.
  (unless (closer-mop:class-finalized-p class)
    (closer-mop:finalize-inheritance class))
  (let ((allowed (xsd-class-valid-initargs class)))
    (loop for (k nil) on initargs by #'cddr
          unless (member k allowed :test #'eq)
            do (error 'xsd-unknown-initarg
                      :class class
                      :initarg k
                      :allowed allowed)))
  (apply #'call-next-method class initargs))

;;; Required-slot enforcement at shared-initialize :after.
;;;
;;; Runs after slot population so we can check each :required slot
;;; for boundp. Short-circuits on non-xsd-complex-class instances (zero
;;; cost). Unknown-initarg enforcement is now in the make-instance
;;; specialisation above; this method handles only the required-slot
;;; concern.

(defmethod shared-initialize :after
    ((instance standard-object) slot-names &rest initargs)
  (declare (ignore slot-names initargs))
  (let ((class (class-of instance)))
    (when (and (typep class 'xsd-complex-class)
               (not *skip-slot-validation*))
      (dolist (slot (closer-mop:class-slots class))
        (when (and (typep slot 'xsd-effective-slot-definition)
                   (slot-required-p slot)
                   (not (slot-boundp instance
                                     (closer-mop:slot-definition-name slot))))
          (error 'xsd-required-slot-missing
                 :slot-name (or (slot-xsd-name slot)
                                (closer-mop:slot-definition-name slot))
                 :class class))))))
