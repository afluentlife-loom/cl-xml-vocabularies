;;;; lattice.lisp — finite partial orders from a parent-pointer forest.
;;;;
;;;; A forest with one root is a tree order: every element has at most
;;;; one parent, the root is the top, and the join of two elements is
;;;; their least common ancestor. That is exactly how the engine's two
;;;; type tables are written — src/types/subtype-table.lisp lists
;;;; (kind . parent) edges and src/atomic-types lists (name base
;;;; primitive) rows — and it is how KIND-SUBTYPE-P and SUBTYPE-OF-P
;;;; both compute ⊑: walk the parent chain. This file is that walk,
;;;; once, with the algebra the walk implies (join, meet) and the laws
;;;; that say whether a given table IS an order.
;;;;
;;;; A chain (:motionless < :consuming < :free-ranging) is a forest in
;;;; which each element's parent is the next one up, so the same
;;;; representation carries the grade algebras of a streamability
;;;; classifier; MAKE-CHAIN-LATTICE is the constructor for that case.
;;;;
;;;; Elements are compared with EQUAL, so keywords (the kind table)
;;;; and strings (the atomic spine's local names) both serve as-is.
;;;;
;;;; MEET in a tree order is partial: two incomparable elements have no
;;;; common lower bound, and the honest answer is NIL rather than an
;;;; invented bottom. Callers that need a bottom add one to the forest.

(in-package #:cl-xml-vocabularies/typing-kernel)

(defstruct (lattice (:constructor %make-lattice))
  (parents (make-hash-table :test 'equal) :read-only t) ; element -> parent or NIL
  (elements '() :read-only t)                           ; declaration order
  (top nil :read-only t))

(defun make-forest-lattice (edges &key top)
  "A lattice from EDGES, an alist of (CHILD . PARENT). TOP names the
   single root; when omitted it is the one element that is a parent
   and never a child, and it is an error for there to be zero or
   several such elements — a forest with two roots is two orders, and
   the join of elements in different trees would be undefined.

   Every element named anywhere in EDGES is a member. Cycles are
   refused: a parent chain that revisits an element is not an order."
  (let ((parent (make-hash-table :test 'equal))
        (seen '()))
    (dolist (e edges)
      (destructuring-bind (child . par) e
        (when (gethash child parent)
          (error "make-forest-lattice: ~S declared with two parents" child))
        (setf (gethash child parent) par)
        (pushnew child seen :test #'equal) (pushnew par seen :test #'equal)))
    (let* ((elements (nreverse seen))
           (roots (remove-if (lambda (x) (gethash x parent)) elements))
           (top (or top
                    (if (= (length roots) 1)
                        (first roots)
                        (error "make-forest-lattice: ~D roots ~S; name :TOP"
                               (length roots) roots)))))
      (unless (member top elements :test #'equal) (push top elements))
      (dolist (r roots)
        (unless (equal r top)
          (error "make-forest-lattice: ~S is a root but TOP is ~S" r top)))
      ;; cycle check: every chain must end at TOP
      (dolist (x elements)
        (let ((walked '()))
          (loop for y = x then (gethash y parent)
                while y
                do (when (member y walked :test #'equal)
                     (error "make-forest-lattice: cycle through ~S" y))
                   (push y walked))))
      (%make-lattice :parents parent :elements elements :top top))))

(defun make-chain-lattice (elements)
  "A total order from ELEMENTS listed bottom first. The last is the top."
  (make-forest-lattice (loop for (a b) on elements while b collect (cons a b))
                       :top (car (last elements))))

(defun lattice-member-p (l x) (and (member x (lattice-elements l) :test #'equal) t))

(defun lattice-parent (l x) (values (gethash x (lattice-parents l))))

(defun lattice-ancestors (l x)
  "X's proper ancestors, nearest first, ending at the top."
  (loop for y = (lattice-parent l x) then (lattice-parent l y)
        while y collect y))

(defun lattice-leq (l a b)
  "A ⊑ B: B is A or one of A's ancestors. Elements outside the lattice
   are related to nothing but themselves and the top — the top admits
   everything by definition, and a name the table does not know is
   otherwise unjudgeable."
  (or (equal a b)
      (equal b (lattice-top l))
      (and (member b (lattice-ancestors l a) :test #'equal) t)))

(defun lattice-join (l a b)
  "Least upper bound: the nearest common ancestor. Total in a tree
   order, because the top is an ancestor of everything."
  (cond ((equal a b) a)
        ((lattice-leq l a b) b)
        ((lattice-leq l b a) a)
        (t (let ((up-b (cons b (lattice-ancestors l b))))
             (or (find-if (lambda (x) (member x up-b :test #'equal)) (lattice-ancestors l a))
                 (lattice-top l))))))

(defun lattice-meet (l a b)
  "Greatest lower bound, or NIL when A and B are incomparable — a tree
   order has no bottom unless the table declares one."
  (cond ((lattice-leq l a b) a)
        ((lattice-leq l b a) b)
        (t nil)))

;;; ---------------------------------------------------------------
;;; The laws — one function each, checked by CHECK-LAWS over ALL
;;; elements. The tables this serves have tens of elements, so the
;;; cubic walk is milliseconds.
;;; ---------------------------------------------------------------

(defun %lat-reflexive (l a) (lattice-leq l a a))
(defun %lat-top-greatest (l a) (lattice-leq l a (lattice-top l)))
(defun %lat-join-idempotent (l a) (equal (lattice-join l a a) a))
(defun %lat-antisymmetric (l a b)
  (or (equal a b) (not (and (lattice-leq l a b) (lattice-leq l b a)))))
(defun %lat-join-commutative (l a b)
  (equal (lattice-join l a b) (lattice-join l b a)))
(defun %lat-join-upper-bound (l a b)
  (let ((j (lattice-join l a b)))
    (and (lattice-leq l a j) (lattice-leq l b j))))
(defun %lat-transitive (l a b c)
  (or (not (and (lattice-leq l a b) (lattice-leq l b c))) (lattice-leq l a c)))
(defun %lat-join-associative (l a b c)
  (equal (lattice-join l (lattice-join l a b) c)
         (lattice-join l a (lattice-join l b c))))
(defun %lat-join-least (l a b c)
  "Any common upper bound is above the join."
  (or (not (and (lattice-leq l a c) (lattice-leq l b c)))
      (lattice-leq l (lattice-join l a b) c)))

(defparameter +lattice-laws+
  (list (list :reflexive 1 #'%lat-reflexive)
        (list :top-is-greatest 1 #'%lat-top-greatest)
        (list :join-idempotent 1 #'%lat-join-idempotent)
        (list :antisymmetric 2 #'%lat-antisymmetric)
        (list :join-commutative 2 #'%lat-join-commutative)
        (list :join-upper-bound 2 #'%lat-join-upper-bound)
        (list :transitive 3 #'%lat-transitive)
        (list :join-associative 3 #'%lat-join-associative)
        (list :join-least 3 #'%lat-join-least))
  "What makes a lattice a partial order whose join is a least upper bound.")

(defun lattice-law-violations (l)
  "Every violated law over ALL elements of L, as (LAW . WITNESS).
   Empty means L is a partial order whose join is a least upper bound."
  (check-laws +lattice-laws+ (lattice-elements l) :context l))
