;;;; model.lisp — property-graph base model over the layered substrate.
;;;;
;;;; A graph element's properties ARE a layered datum: the element's
;;;; identity is the base value, each property is an annotation layer.
;;;; This is the ADR's structural identity made literal — the same
;;;; layered machinery that carries units/provenance on an XPath value
;;;; carries call-count/package on a graph element.

(in-package #:cl-xml-vocabularies/graph)

;;; ------------------------------------------------------------------
;;; Properties as annotation layers
;;; ------------------------------------------------------------------

(defvar *property-layers* (make-hash-table :test 'eq)
  "Interned property layers, keyed by property name (a symbol/keyword),
so the same property is one layer object across the whole graph.")

(defun property-layer (name &optional (default nil))
  "Intern (or fetch) the property layer named NAME. Reads of an absent
property return DEFAULT (nil by default) rather than signalling —
friendlier than the layered module's signal-on-absent default, which
suits graph properties."
  (or (gethash name *property-layers*)
      (setf (gethash name *property-layers*)
            (l:make-annotation-layer name :default-value default))))

;;; ------------------------------------------------------------------
;;; Elements — each is (identity + property layers)
;;; ------------------------------------------------------------------

(defstruct (node (:constructor %make-node) (:predicate node-p) (:copier nil))
  id
  label
  (props nil :type list))   ; alist (layer . value), the layered-datum shape

(defstruct (edge (:constructor %make-edge) (:predicate edge-p) (:copier nil))
  src
  dst
  type
  (props nil :type list))

(defun node-datum (node)
  "NODE as a layered datum: base = id, annotation layers = properties.
\(Collapses to the bare id when the node has no properties — the layered
collapse rule; property access still works on the bare value.)"
  (l:make-layered-datum (node-id node) (node-props node)))

(defun edge-datum (edge)
  "EDGE as a layered datum: base = the (src type dst) relation,
annotation layers = properties."
  (l:make-layered-datum (list (edge-src edge) (edge-type edge) (edge-dst edge))
                        (edge-props edge)))

(defun node-property (node layer)
  "Value of NODE in the property LAYER (the layer's default if absent).
Goes through the layered value protocol — identical to reading any
annotation layer off any layered datum."
  (l:layer-value layer (node-datum node)))

(defun edge-property (edge layer)
  "Value of EDGE in the property LAYER (its default if absent)."
  (l:layer-value layer (edge-datum edge)))

;;; ------------------------------------------------------------------
;;; Graph
;;; ------------------------------------------------------------------

(defstruct (pgraph (:constructor make-pgraph) (:predicate pgraph-p) (:copier nil))
  (nodes (make-hash-table :test 'equal))   ; id -> node
  (edges nil :type list))                  ; list of edge, newest first

(defun %plist->props (plist)
  "Convert LAYER1 VALUE1 LAYER2 VALUE2 … into the layered alist shape."
  (loop for (layer val) on plist by #'cddr collect (cons layer val)))

(defun add-node (graph id label &rest prop-plist)
  "Add or replace a node keyed by ID with LABEL and optional properties.
PROP-PLIST is LAYER VALUE LAYER VALUE …, each LAYER a PROPERTY-LAYER.
Returns GRAPH."
  (setf (gethash id (pgraph-nodes graph))
        (%make-node :id id :label label :props (%plist->props prop-plist)))
  graph)

(defun add-edge (graph src dst type &rest prop-plist)
  "Add an edge SRC -TYPE-> DST with optional properties. Returns GRAPH."
  (push (%make-edge :src src :dst dst :type type :props (%plist->props prop-plist))
        (pgraph-edges graph))
  graph)

(defun get-node (graph id)
  (gethash id (pgraph-nodes graph)))

(defun graph-nodes (graph)
  (loop for n being the hash-values of (pgraph-nodes graph) collect n))

(defun graph-edges (graph)
  (reverse (pgraph-edges graph)))   ; insertion order
