;;;; reactive.lisp — Mutation event taxonomy + version cells.
;;;;
;;;; The reactive substrate over which map projections subscribe.
;;;; Mutations classify into four classes; each has a version cell;
;;;; map cells depend on the version cells whose mutation classes
;;;; affect them.
;;;;
;;;;   :structural    — children inserted/removed/reordered in a
;;;;                    content list (xs:sequence parent). Affects
;;;;                    document-order, ancestor counts, descendant
;;;;                    paths, all sibling-index queries.
;;;;
;;;;   :attribute     — attribute slot mutated. Affects attribute-
;;;;                    indexed queries; doesn't affect tree shape.
;;;;
;;;;   :text          — simple-content / mixed-content text changed.
;;;;                    Affects text-search projections; doesn't
;;;;                    affect tree shape.
;;;;
;;;;   :presentation  — children of an xs:all parent reordered.
;;;;                    No semantic effect; affects only canonical-
;;;;                    form serialisation maps.
;;;;
;;;; Coarse-grained: one set of version cells for the whole tree.
;;;; Refinements (per-subtree, per-actor) are possible but premature
;;;; absent measured cascade-scope problems.

(in-package #:cl-xml-vocabularies/clos-navigator)

(defparameter *structural-version* (lw:cell 0)
  "Bumped on every structural mutation (insert/remove/reorder of
   xs:sequence children). Map cells dependent on tree shape declare
   this as a dependency.")

(defparameter *attribute-version* (lw:cell 0)
  "Bumped on every attribute-slot mutation. Map cells filtering
   or indexing by attribute value declare this as a dependency.")

(defparameter *text-version* (lw:cell 0)
  "Bumped on every text-content mutation (simple-content slot or
   mixed-content text). Text-search / full-text projections
   declare this as a dependency.")

(defparameter *presentation-version* (lw:cell 0)
  "Bumped on xs:all children reorderings — semantically no-op but
   may affect canonical-form serialisation maps. Most maps don't
   subscribe to this.")

(defun bump-structural ()
  "Publish a structural mutation event. Invalidates dependent maps
   lazily; recompute fires when each map is next read."
  (setf (lw:cell-ref *structural-version*)
        (1+ (lw:cell-ref *structural-version*))))

(defun bump-attribute ()
  "Publish an attribute mutation event."
  (setf (lw:cell-ref *attribute-version*)
        (1+ (lw:cell-ref *attribute-version*))))

(defun bump-text ()
  "Publish a text mutation event."
  (setf (lw:cell-ref *text-version*)
        (1+ (lw:cell-ref *text-version*))))

(defun bump-presentation ()
  "Publish a presentation-only mutation event."
  (setf (lw:cell-ref *presentation-version*)
        (1+ (lw:cell-ref *presentation-version*))))

(defun reset-versions ()
  "Reset all four version counters to zero. Useful between test
   runs or when re-establishing a fresh tree-projection state."
  (setf (lw:cell-ref *structural-version*) 0)
  (setf (lw:cell-ref *attribute-version*) 0)
  (setf (lw:cell-ref *text-version*) 0)
  (setf (lw:cell-ref *presentation-version*) 0))

(defun versions-snapshot ()
  "Return an opaque snapshot of all four version counters as a list.
   Two snapshots are EQUAL iff no mutation occurred between them — this
   is the honest quiescence sensor (it measures actual navigator
   mutations, not an action's claimed return value)."
  (list (lw:cell-ref *structural-version*)
        (lw:cell-ref *attribute-version*)
        (lw:cell-ref *text-version*)
        (lw:cell-ref *presentation-version*)))
