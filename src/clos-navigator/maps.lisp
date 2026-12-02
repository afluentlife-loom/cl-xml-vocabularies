;;;; maps.lisp — Pre-defined map projections as lwcells cells.
;;;;
;;;; Maps are top-level cells whose formulas walk the actor tree
;;;; and depend on the per-class version cells from reactive.lisp.
;;;; Lazy-by-default: invalidation marks a map stale; recompute
;;;; happens on next read.
;;;;
;;;; Currently provided: document-order map. More land as use cases
;;;; emerge (attribute-by-name index, text-search index, …).
;;;;
;;;; Constructors return a cell; consumer holds it in a variable.
;;;; The cell's lifetime tracks the consumer's tree-projection
;;;; lifetime — disposing the cell is just letting it go out of
;;;; scope.

(in-package #:cl-xml-vocabularies/clos-navigator)

;;; -----------------------------------------------------------------
;;; Tree-walk helper
;;; -----------------------------------------------------------------

(defun walk-document-order (root)
  "Walk ROOT and return all nodes (CLOS instances + mixed-content
   strings) in document order, as a flat list. ROOT itself is the
   first element."
  (cond
    ((stringp root) (list root))
    ((typep root 'standard-object)
     (let* ((cls (class-of root))
            (slot (and (typep cls 'xsd:xsd-complex-class)
                       (navigator-content-slot cls))))
       (cond
         ;; Simple-content (e.g. CT_Text) — leaf, no recursion.
         ((null slot) (list root))
         ;; Element-only / mixed — recurse over content children.
         (t
          (cons root
                (loop for child in (and (slot-boundp root slot)
                                        (slot-value root slot))
                      append (walk-document-order child)))))))
    (t (list root))))

;;; -----------------------------------------------------------------
;;; Document-order map
;;; -----------------------------------------------------------------

(defun make-document-order-map (root)
  "Return an lwcells cell whose value is the document-order list of
   ROOT (and all descendants).

   The cell depends on *STRUCTURAL-VERSION* — bumping that version
   invalidates the map. Mutations that don't change tree shape
   (attribute, text, presentation-only) leave the map valid.

   Lazy: the formula doesn't run until the cell is first read; on
   each subsequent read after structural invalidation, the formula
   re-runs once and caches.

   Usage:
     (defparameter *doc-order* (make-document-order-map *root*))
     (lw:cell-ref *doc-order*)        → list in document order
     (insert-child cursor 0 new-p)    → bumps structural-version
     (lw:cell-ref *doc-order*)        → recomputed list"
  (lw:cell
    (progn
      (lw:cell-ref *structural-version*)  ; declare dependency
      (walk-document-order root))))

(defun document-order (map-cell)
  "Read MAP-CELL (an lwcells cell) and return its current document-
   order list. Convenience wrapper around lw:cell-ref."
  (lw:cell-ref map-cell))
