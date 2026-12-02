;;;; layered.lisp — cl-xml-vocabularies/layered
;;;;
;;;; CLOS translation of Software Design for Flexibility, ch.6.
;;;; The Scheme original represents layers, data, and procedures as
;;;; message-passing "bundles"; here they are structs, a funcallable
;;;; CLOS class, and ordinary functions — the idiomatic CL shape.
;;;;
;;;; This file was produced by a generator→verifier workflow and the
;;;; four numbered fixes below were folded in after an independent
;;;; model review against the book's Scheme:
;;;;   #1 handler resolution distinguishes an explicitly-suppressed
;;;;      layer (stored NIL) from an absent entry (fall back to the
;;;;      layer's own default handler) — an `(or ...)` cannot.
;;;;   #2 base values are keyed in the datum by the constant +BASE-KEY+,
;;;;      NOT by the *BASE-LAYER* object's identity, so recreating or
;;;;      redefining that object never orphans existing data.
;;;;   #3 a layered procedure is a funcallable CLOS instance carrying
;;;;      its metadata, so handlers/introspection are recoverable from
;;;;      the procedure alone (the book's set-layered-procedure-metadata!).
;;;;   #4 a layer with no default value SIGNALS when an absent value is
;;;;      read, rather than silently returning NIL; the handler table is
;;;;      weak on SBCL (the book uses a weak store).

(in-package #:cl-xml-vocabularies/layered)

;;; ------------------------------------------------------------------
;;; Sentinels
;;; ------------------------------------------------------------------

(defconstant +base-key+ :base
  "Constant key under which a layered datum stores its base value.
Decoupled from *BASE-LAYER* object identity on purpose — see fix #2.")

(defvar +no-default-value+ (make-symbol "NO-DEFAULT-VALUE")
  "Sentinel marking an annotation layer that has no default value.
Reading such a layer where it is absent signals NO-DEFAULT-VALUE.")

;;; ------------------------------------------------------------------
;;; Layers
;;; ------------------------------------------------------------------

(defstruct (layer (:constructor %make-layer) (:copier nil) (:predicate layer-p))
  "A named layer. BASEP marks the distinguished base layer. GET-PROCEDURE
is the layer's default handler generator: (funcall get-procedure name arity)
returns a handler function, or NIL if the layer supplies none for that
operation."
  (name nil)
  (default-value +no-default-value+)
  (get-procedure (constantly nil) :type function)
  (basep nil :type boolean))

(defun base-layer-p (layer) (layer-basep layer))

(defparameter *base-layer* (%make-layer :name :base :basep t)
  "The distinguished base layer. Its identity is NOT used as a datum
storage key (base values live under +BASE-KEY+), so this may be safely
recreated across image restarts or redefinitions.")

(defun make-annotation-layer (name &key (default-value +no-default-value+)
                                        (get-procedure (constantly nil)))
  "Create an annotation layer named NAME. DEFAULT-VALUE (if given) is
returned when the layer is absent from a datum; omitted, absence signals
NO-DEFAULT-VALUE. GET-PROCEDURE is the layer-level fallback handler
generator used by layered procedures that have no per-procedure handler
for this layer."
  (%make-layer :name name
               :default-value default-value
               :get-procedure get-procedure))

;;; ------------------------------------------------------------------
;;; Conditions
;;; ------------------------------------------------------------------

(define-condition no-default-value (error)
  ((layer  :initarg :layer  :reader no-default-value-layer)
   (object :initarg :object :reader no-default-value-object))
  (:report (lambda (c s)
             (format s "Layer ~S has no default value and is absent on ~S."
                     (layer-name (no-default-value-layer c))
                     (no-default-value-object c))))
  (:documentation
   "Signalled when a value is requested for a layer that is neither
present on the object nor supplied with a default value."))

;;; ------------------------------------------------------------------
;;; Layered data
;;; ------------------------------------------------------------------

(defstruct (layered-datum (:constructor %make-layered-datum) (:copier nil)
                          (:predicate layered-datum-p))
  "A base value plus an association of annotation layers to their values.
The base value is stored under +BASE-KEY+; annotation layers key by
layer object identity. Datums are immutable once constructed."
  (alist nil :type list))

(defun make-layered-datum (base-value alist)
  "Bundle BASE-VALUE with ALIST, an association list mapping annotation
LAYER objects to values. Returns BASE-VALUE unchanged when ALIST is empty,
so an operation that produces no annotations yields a bare value."
  (if (null alist)
      base-value
      (%make-layered-datum :alist (acons +base-key+ base-value alist))))

(defun datum-has-layer-p (object layer)
  "True when OBJECT is a layered datum carrying LAYER."
  (and (layered-datum-p object)
       (assoc layer (layered-datum-alist object)) ; eql: identity for structs
       t))

(defun datum-layer-value (object layer)
  "The value OBJECT carries for LAYER (unchecked; use LAYER-HAS-VALUE-P)."
  (cdr (assoc layer (layered-datum-alist object))))

(defun datum-annotation-layers (object)
  "The annotation layers present on OBJECT (excluding the base layer).
Filters +BASE-KEY+ explicitly rather than by position."
  (loop for (key . nil) in (layered-datum-alist object)
        unless (eql key +base-key+) collect key))

;;; ------------------------------------------------------------------
;;; Reading a value through a layer
;;; ------------------------------------------------------------------

(defun layer-has-value-p (layer object)
  "True when LAYER has a value for OBJECT. The base layer always does."
  (if (layer-basep layer)
      t
      (datum-has-layer-p object layer)))

(defun layer-value (layer object)
  "The value of OBJECT in LAYER. For the base layer this is OBJECT's base
value (OBJECT itself if it is not a layered datum). For an annotation
layer it is the carried value, else the layer's default, else a signalled
NO-DEFAULT-VALUE."
  (cond ((layer-basep layer)
         (if (layered-datum-p object)
             (cdr (assoc +base-key+ (layered-datum-alist object)))
             object))
        ((datum-has-layer-p object layer)
         (datum-layer-value object layer))
        (t
         (let ((default (layer-default-value layer)))
           (if (eq default +no-default-value+)
               (error 'no-default-value :layer layer :object object)
               default)))))

(defun layer-accessor (layer)
  "Return a one-argument function that reads its argument through LAYER."
  (lambda (object) (layer-value layer object)))

;;; ------------------------------------------------------------------
;;; Layered-procedure metadata
;;; ------------------------------------------------------------------

(defstruct (layered-metadata (:constructor %make-layered-metadata)
                             (:conc-name metadata-) (:copier nil))
  (name nil)
  (arity nil)
  (base-procedure nil :type function)
  ;; Weak on the key so a garbage-collected layer doesn't pin its handler.
  (handlers (make-hash-table :test 'eq
                             #+sbcl :weakness #+sbcl :key)))

(defun resolve-handler (metadata layer)
  "The effective handler for LAYER under METADATA, or NIL if none.
Fix #1: a per-procedure entry that is present but NIL SUPPRESSES the
layer (overriding the layer's fallback); only an absent entry falls
back to the layer's own GET-PROCEDURE."
  (multiple-value-bind (stored presentp)
      (gethash layer (metadata-handlers metadata))
    (if presentp
        stored                                    ; may be NIL => suppressed
        (funcall (layer-get-procedure layer)      ; fallback; may be NIL
                 (metadata-name metadata)
                 (metadata-arity metadata)))))

;;; ------------------------------------------------------------------
;;; Layered procedures (funcallable, metadata-carrying)
;;; ------------------------------------------------------------------

(defclass layered-procedure ()
  ((metadata :initarg :metadata :reader layered-procedure-metadata))
  (:metaclass closer-mop:funcallable-standard-class)
  (:documentation
   "A callable object that dispatches an operation across the base layer
and every annotation layer present on its arguments. Carries its own
metadata so handlers can be added and the name/arity introspected from
the procedure alone."))

(defun layered-procedure-p (object)
  (typep object 'layered-procedure))

(defun %dispatch (metadata args)
  "Run the base procedure on base values, then each contributing layer's
handler on the original arguments, bundling the results."
  (let ((base-value
          (apply (metadata-base-procedure metadata)
                 (mapcar (layer-accessor *base-layer*) args)))
        (layers
          (reduce (lambda (acc arg)
                    (if (layered-datum-p arg)
                        (union acc (datum-annotation-layers arg) :test #'eq)
                        acc))
                  args :initial-value '())))
    (make-layered-datum
     base-value
     (loop for layer in layers
           for handler = (resolve-handler metadata layer)
           when handler
             collect (cons layer (apply handler base-value args))))))

(defun make-layered-procedure (name arity base-procedure)
  "Create a layered procedure named NAME of ARITY wrapping BASE-PROCEDURE
\(any ordinary function — e.g. a type-promoting generic operator). Returns
a single funcallable object; add per-layer handlers with ADD-LAYER-HANDLER."
  (let* ((metadata (%make-layered-metadata
                    :name name :arity arity
                    :base-procedure (coerce base-procedure 'function)))
         (procedure (make-instance 'layered-procedure :metadata metadata)))
    (closer-mop:set-funcallable-instance-function
     procedure
     (lambda (&rest args) (%dispatch metadata args)))
    procedure))

;;; ------------------------------------------------------------------
;;; Handler management
;;; ------------------------------------------------------------------

(defun add-layer-handler (procedure layer handler)
  "Install HANDLER for LAYER on PROCEDURE. HANDLER is called as
\(funcall handler base-value . original-args) and returns the layer's
value for the result. Returns PROCEDURE."
  (setf (gethash layer (metadata-handlers (layered-procedure-metadata procedure)))
        (coerce handler 'function))
  procedure)

(defun suppress-layer (procedure layer)
  "Suppress LAYER on PROCEDURE: results carry no value for LAYER even if
the layer supplies a fallback handler. Returns PROCEDURE. (Stores an
explicit NIL entry — the case fix #1 distinguishes from absence.)"
  (setf (gethash layer (metadata-handlers (layered-procedure-metadata procedure)))
        nil)
  procedure)

(defun layer-handler (procedure layer)
  "The effective handler for LAYER on PROCEDURE, or NIL if none/suppressed."
  (resolve-handler (layered-procedure-metadata procedure) layer))
