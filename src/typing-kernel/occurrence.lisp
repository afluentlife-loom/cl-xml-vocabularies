;;;; occurrence.lisp — how many items a sequence may hold.
;;;;
;;;; An occurrence is an interval (MIN . MAX) of item counts, MAX
;;;; possibly :INF. XPath spells only five of them — exactly-one, ?,
;;;; *, + and the empty sequence — but the ALGEBRA is over intervals:
;;;; the union of two branches is the hull of their intervals, the
;;;; concatenation of two sequences is the sum, and a bounded interval
;;;; wider than one item ((2 . 3), say) is a legitimate intermediate
;;;; that XPath has no spelling for. src/eval/static-type.lisp carried
;;;; this privately as OCC->INTERVAL / INTERVAL->OCC; it moves here
;;;; because a streamability grade, a U-type and a sequence type all
;;;; need the same arithmetic.
;;;;
;;;; THE PROJECTION IS LOSSY AND MUST BE SAFE. OCC->INDICATOR maps an
;;;; interval to the nearest XPath spelling that ADMITS it — never a
;;;; narrower one — so that a type printed for a diagnostic or handed
;;;; to a checker that only knows the four indicators is an upper
;;;; approximation. The laws below assert that.
;;;;
;;;; Measured 2026-09-01 (docs/static-typing-scope.md §7): a caller
;;;; passed :EXACTLY-ONE where the indicator vocabulary spells it as
;;;; NIL, fell through an (eq a b) clause, and reported every
;;;; exactly-one argument as a cardinality failure — 64 spurious
;;;; refusals from one constant. Here the interval is the
;;;; representation and the indicator is a projection with one
;;;; reader, so there is no second spelling to get wrong.

(in-package #:cl-xml-vocabularies/typing-kernel)

(defun occ (min max) (cons min max))
(defun occ-min (o) (car o))
(defun occ-max (o) (cdr o))
(defun occ-p (o)
  (and (consp o)
       (integerp (car o)) (>= (car o) 0)
       (or (eq (cdr o) :inf) (and (integerp (cdr o)) (>= (cdr o) (car o))))))

(defparameter +occ-zero+     (occ 0 0))
(defparameter +occ-one+      (occ 1 1))
(defparameter +occ-optional+ (occ 0 1))
(defparameter +occ-star+     (occ 0 :inf))
(defparameter +occ-plus+     (occ 1 :inf))

(defun indicator->occ (indicator)
  "XPath's spelling to an interval. NIL is exactly-one — that is the
   grammar's own convention (an absent indicator) and the one every
   consumer in this engine already uses."
  (ecase indicator
    ((nil) +occ-one+)
    (:? +occ-optional+)
    (:* +occ-star+)
    (:+ +occ-plus+)
    (:zero +occ-zero+)))

(defun occ->indicator (o)
  "The nearest XPath indicator that ADMITS O — an upper approximation,
   never a narrower spelling. :ZERO is returned for the empty interval,
   which XPath writes as the type empty-sequence() rather than as an
   indicator."
  (let ((lo (occ-min o)) (hi (occ-max o)))
    (cond ((and (eql lo 0) (eql hi 0)) :zero)
          ((and (eql lo 1) (eql hi 1)) nil)
          ((and (eql lo 0) (eql hi 1)) :?)
          ((eql lo 0) :*)
          ((eq hi :inf) :+)
          ;; bounded, wider than one item: + admits it and is the
          ;; tightest spelling that does when lo >= 1
          ((>= lo 1) :+)
          (t :*))))

(defun %max (a b) (if (or (eq a :inf) (eq b :inf)) :inf (max a b)))
(defun %min (a b) (cond ((eq a :inf) b) ((eq b :inf) a) (t (min a b))))
(defun %add (a b) (if (or (eq a :inf) (eq b :inf)) :inf (+ a b)))
(defun %<= (a b) (cond ((eq b :inf) t) ((eq a :inf) nil) (t (<= a b))))

(defun occ-leq (a b)
  "A ⊑ B: every count A admits, B admits — interval inclusion."
  (and (>= (occ-min a) (occ-min b))
       (%<= (occ-max a) (occ-max b))))

(defun occ-join (a b)
  "The hull — the tightest interval admitting everything either does.
   The occurrence of `if` over two branches."
  (occ (min (occ-min a) (occ-min b)) (%max (occ-max a) (occ-max b))))

(defun occ-meet (a b)
  "The intersection, or NIL when the intervals are disjoint."
  (let ((lo (max (occ-min a) (occ-min b)))
        (hi (%min (occ-max a) (occ-max b))))
    (and (%<= lo hi) (occ lo hi))))

(defun occ-concat (a b)
  "A followed by B — counts add. The occurrence of `(A, B)`."
  (occ (+ (occ-min a) (occ-min b)) (%add (occ-max a) (occ-max b))))

(defun occ-admits-zero-p (o) (eql (occ-min o) 0))

(defun all-occurrences-bounded-by (n)
  "Every interval with MIN, MAX in 0..N or :INF — a finite universe the
   laws can be checked over exhaustively."
  (let ((bounds (append (loop for i from 0 to n collect i) '(:inf))))
    (loop for lo from 0 to n
          append (loop for hi in bounds
                       when (%<= lo hi) collect (occ lo hi)))))

;;; ---------------------------------------------------------------
;;; The laws
;;; ---------------------------------------------------------------

(defun %project (o) (indicator->occ (occ->indicator o)))

(defun %occ-reflexive (a) (occ-leq a a))
(defun %occ-projection-admits (a) (occ-leq a (%project a)))
(defun %occ-projection-idempotent (a)
  (eq (occ->indicator (%project a)) (occ->indicator a)))
(defun %occ-concat-unit (a) (equal (occ-concat a +occ-zero+) a))
(defun %occ-antisymmetric (a b)
  (or (equal a b) (not (and (occ-leq a b) (occ-leq b a)))))
(defun %occ-join-commutative (a b) (equal (occ-join a b) (occ-join b a)))
(defun %occ-join-upper-bound (a b)
  (let ((j (occ-join a b))) (and (occ-leq a j) (occ-leq b j))))
(defun %occ-concat-commutative (a b) (equal (occ-concat a b) (occ-concat b a)))
(defun %occ-meet-lower-bound (a b)
  (let ((m (occ-meet a b))) (or (null m) (and (occ-leq m a) (occ-leq m b)))))
(defun %occ-projection-monotone (a b)
  (or (not (occ-leq a b)) (occ-leq (%project a) (%project b))))
(defun %occ-transitive (a b c)
  (or (not (and (occ-leq a b) (occ-leq b c))) (occ-leq a c)))
(defun %occ-join-associative (a b c)
  (equal (occ-join (occ-join a b) c) (occ-join a (occ-join b c))))
(defun %occ-join-least (a b c)
  (or (not (and (occ-leq a c) (occ-leq b c))) (occ-leq (occ-join a b) c)))
(defun %occ-concat-associative (a b c)
  (equal (occ-concat (occ-concat a b) c) (occ-concat a (occ-concat b c))))
(defun %occ-concat-monotone (a b c)
  (or (not (occ-leq a b)) (occ-leq (occ-concat a c) (occ-concat b c))))

(defparameter +occurrence-laws+
  (list (list :reflexive 1 #'%occ-reflexive)
        (list :projection-admits 1 #'%occ-projection-admits)
        (list :projection-idempotent 1 #'%occ-projection-idempotent)
        (list :concat-unit 1 #'%occ-concat-unit)
        (list :antisymmetric 2 #'%occ-antisymmetric)
        (list :join-commutative 2 #'%occ-join-commutative)
        (list :join-upper-bound 2 #'%occ-join-upper-bound)
        (list :concat-commutative 2 #'%occ-concat-commutative)
        (list :meet-lower-bound 2 #'%occ-meet-lower-bound)
        (list :projection-monotone 2 #'%occ-projection-monotone)
        (list :transitive 3 #'%occ-transitive)
        (list :join-associative 3 #'%occ-join-associative)
        (list :join-least 3 #'%occ-join-least)
        (list :concat-associative 3 #'%occ-concat-associative)
        (list :concat-monotone 3 #'%occ-concat-monotone))
  "An order with a hull join, an associative and monotone
   concatenation with the empty interval as unit, and a projection
   onto XPath's indicators that is a safe upper approximation.")

(defun occ-law-violations (&key (bound 3))
  "Violated laws over every interval bounded by BOUND, as (LAW . WITNESS)."
  (check-laws +occurrence-laws+ (all-occurrences-bounded-by bound)))
