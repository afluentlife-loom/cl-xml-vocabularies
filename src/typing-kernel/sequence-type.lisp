;;;; sequence-type.lisp — item × occurrence over a pluggable item order.
;;;;
;;;; A sequence type is (ITEM . OCC). What an ITEM is, and when one
;;;; item type is below another, is the instantiation's business and
;;;; arrives as a TYPE-SYSTEM: an item order (leq), an item join, and
;;;; the item top. This file supplies what every instantiation then
;;;; has in common and each had written for itself:
;;;;
;;;;   - subsumption: A ⊑ B iff item_A ⊑ item_B and occ_A ⊑ occ_B,
;;;;     with EMPTY below anything whose occurrence admits zero and
;;;;     above nothing else (SEQUENCE-TYPE-SUBTYPE-P in src/eval);
;;;;   - join: the union rule of a conditional — item join, occurrence
;;;;     hull, EMPTY joining to "the other side, made optional"
;;;;     (STATIC-TYPE-UNION in src/eval/static-type.lisp);
;;;;   - concatenation: item join, occurrences added (the :SEQUENCE
;;;;     rule in the same file);
;;;;   - UNKNOWN: a value that declines. It is absorbing — anything
;;;;     joined with unknown is unknown — and it is NOT a type, so
;;;;     SEQ-LEQ refuses to judge it rather than answering T.
;;;;
;;;; ▶ THE TRAP CARRIED OVER FROM static-type.lisp's header, restated
;;;; as a kernel contract: an instantiation's checker that treats an
;;;; absent type as unconstrained (SEQUENCE-TYPE-SUBTYPE-P returns T
;;;; for NIL) will pass every check on a subtree whose inference
;;;; produced nothing. The kernel therefore never produces NIL for a
;;;; type. A decline is +UNKNOWN+, explicit and countable, and
;;;; SEQ-LEQ signals on it, so the only way to be silent about a
;;;; subtree is to test UNKNOWN-P first, visibly.

(in-package #:cl-xml-vocabularies/typing-kernel)

(defstruct (type-system (:constructor make-type-system
                            (&key item-leq item-join item-top
                                  (name "anonymous"))))
  "An item order. ITEM-LEQ (a b) -> boolean. ITEM-JOIN (a b) -> an
   item above both; it may answer ITEM-TOP. ITEM-TOP is the item every
   item is below."
  (item-leq nil :type function :read-only t)
  (item-join nil :type function :read-only t)
  (item-top nil :read-only t)
  (name "anonymous" :read-only t))

(defun seq (item occ) (cons item occ))
(defun seq-item (s) (car s))
(defun seq-occ (s) (cdr s))
(defun seq-p (s) (and (consp s) (occ-p (cdr s))))

(defparameter +seq-empty+ (seq :empty +occ-zero+)
  "empty-sequence(): no item type, zero items. The one sequence type
   whose ITEM is a kernel constant rather than the instantiation's.")

(defun seq-empty-p (s) (and (consp s) (eq (seq-item s) :empty)))

(defparameter +unknown+ :unknown)
(defun unknown-p (x) (eq x +unknown+))

(defun %require-known (s where)
  (when (unknown-p s)
    (error "~A: asked to judge an UNKNOWN type. Test UNKNOWN-P first — ~
            declining is explicit, not a T." where)))

(defun seq-leq (ts a b)
  "A ⊑ B under TS. EMPTY is below anything admitting zero items and
   above nothing but itself. Signals on UNKNOWN."
  (%require-known a 'seq-leq) (%require-known b 'seq-leq)
  (cond ((seq-empty-p a) (or (seq-empty-p b) (occ-admits-zero-p (seq-occ b))))
        ((seq-empty-p b) nil)
        (t (and (occ-leq (seq-occ a) (seq-occ b))
                (funcall (type-system-item-leq ts) (seq-item a) (seq-item b))))))

(defun seq-join (ts a b)
  "Least common supertype — the conditional's rule. UNKNOWN absorbs."
  (cond ((or (unknown-p a) (unknown-p b)) +unknown+)
        ((seq-empty-p a) (if (seq-empty-p b) a (seq (seq-item b) (occ-join +occ-zero+ (seq-occ b)))))
        ((seq-empty-p b) (seq (seq-item a) (occ-join +occ-zero+ (seq-occ a))))
        (t (seq (funcall (type-system-item-join ts) (seq-item a) (seq-item b))
                (occ-join (seq-occ a) (seq-occ b))))))

(defun seq-concat (ts a b)
  "The type of (A, B): item join, occurrences added. UNKNOWN absorbs."
  (cond ((or (unknown-p a) (unknown-p b)) +unknown+)
        ((seq-empty-p a) b)
        ((seq-empty-p b) a)
        (t (seq (funcall (type-system-item-join ts) (seq-item a) (seq-item b))
                (occ-concat (seq-occ a) (seq-occ b))))))

;;; ---------------------------------------------------------------
;;; The laws — over the COMPOSITION. The item order's own laws are
;;; the lattice checker's business; these say that subsumption is an
;;; order, that join and concat are upper bounds, that EMPTY sits
;;; where the convention puts it, and that UNKNOWN absorbs.
;;; ---------------------------------------------------------------

(defun %seq-reflexive (ts a) (seq-leq ts a a))
(defun %seq-unknown-absorbs-join (ts a) (unknown-p (seq-join ts a +unknown+)))
(defun %seq-unknown-absorbs-concat (ts a) (unknown-p (seq-concat ts +unknown+ a)))
(defun %seq-concat-unit (ts a) (equal (seq-concat ts a +seq-empty+) a))
(defun %seq-empty-join-admits-empty (ts a)
  (seq-leq ts +seq-empty+ (seq-join ts +seq-empty+ a)))
(defun %seq-antisymmetric (ts a b)
  "Equivalence without equality is allowed only where EMPTY meets a
   zero-count type, which the join folds; anything else is a defect
   in the item order."
  (or (equal a b) (seq-empty-p a) (seq-empty-p b)
      (not (and (seq-leq ts a b) (seq-leq ts b a)))))
(defun %seq-join-commutative (ts a b) (equal (seq-join ts a b) (seq-join ts b a)))
(defun %seq-join-upper-bound (ts a b)
  (let ((j (seq-join ts a b))) (and (seq-leq ts a j) (seq-leq ts b j))))
(defun %seq-concat-occurrence (ts a b)
  "The concatenation's occurrence admits the sum of the parts'."
  (let ((c (seq-concat ts a b)))
    (or (seq-empty-p c)
        (occ-leq (occ-concat (seq-occ a) (seq-occ b)) (seq-occ c)))))
(defun %seq-transitive (ts a b c)
  (or (not (and (seq-leq ts a b) (seq-leq ts b c))) (seq-leq ts a c)))
(defun %seq-join-least (ts a b c)
  (or (not (and (seq-leq ts a c) (seq-leq ts b c)))
      (seq-leq ts (seq-join ts a b) c)))

(defparameter +sequence-type-laws+
  (list (list :reflexive 1 #'%seq-reflexive)
        (list :unknown-absorbs-join 1 #'%seq-unknown-absorbs-join)
        (list :unknown-absorbs-concat 1 #'%seq-unknown-absorbs-concat)
        (list :concat-unit 1 #'%seq-concat-unit)
        (list :empty-join-admits-empty 1 #'%seq-empty-join-admits-empty)
        (list :antisymmetric 2 #'%seq-antisymmetric)
        (list :join-commutative 2 #'%seq-join-commutative)
        (list :join-upper-bound 2 #'%seq-join-upper-bound)
        (list :concat-occurrence 2 #'%seq-concat-occurrence)
        (list :transitive 3 #'%seq-transitive)
        (list :join-least 3 #'%seq-join-least)))

(defun seq-law-violations (ts items &key (bound 2))
  "Violated laws over every (ITEM × occurrence) with occurrences
   bounded by BOUND, plus EMPTY, as (LAW . WITNESS). ITEMS should be
   the instantiation's whole item universe or a representative slice."
  (let ((os (all-occurrences-bounded-by bound)))
    (check-laws +sequence-type-laws+
                (cons +seq-empty+
                      (loop for i in items append (loop for o in os collect (seq i o))))
                :context ts)))
