; The grouping property: the keys DISTINCT-VALUE-MEETING-KEYS gives two
; numbers meet whenever XPath deems the numbers equal.
;
; "Equal rationals round to the same double" is true of any function and
; says nothing.  What grouping and fn:distinct-values rely on is a PARTITION
; property of the engine's key function (src/fn/sequences.lisp): it may put
; unequal numbers under one key (the equality is asked again), but it must
; never give two equal numbers disjoint keys, or they are never compared and
; land in different groups.  That is the property modelled and proved here.
;
; THE MODEL OF THE KEYS (the engine's ROUNDED and its two calls): a number
; gets two keys, one per format.  At a format, a float infinity keys :+INF /
; :-INF; a magnitude at or above the format's largest finite value keys
; :BIG; any other number keys the exact value of its promotion to the format
; (XN:PROMOTE-TO-FLOAT: a decimal by the engine's rounding -- RTF-VALUE,
; whose properties rounding.lisp proves; a float widened to a double
; exactly; a double narrowed to a float by the host's COERCE, MODELLED here
; as round-to-nearest-even -- an assumption, tested by the differential, not
; proved).  -0 keys as 0 (the engine takes RATIONAL of the rounding).  Both
; formats' keys are mixed under the one tag :NUMBER, so a key from one
; format meets the same key from the other; the hash mixing itself is a
; function of the key and is not modelled.
;
; THE MODEL OF EQUALITY: XPath 3.1's promotion (B.1) as the distinct-values
; equality reads it for two numbers: two decimals compare exactly; if either
; is an xs:double both are promoted to double; otherwise (a decimal and a
; float, or two floats) both are promoted to float.  NaN is out of scope
; (the engine keys it :NAN alone, and NaN meets only NaN).  This is the
; SPECIFICATION's equality, not the engine's: the engine's is tested against
; it in the differential, and they part at the overflow edge (a finding).
;
; PROVED: GROUPING-PARTITION -- every equal pair shares a key, unless one is
; a decimal and the other an infinity.
; SHOWN FALSE BY EVALUATION: the excluded case.  A decimal that promotes to
; an infinity is equal to that infinity, but keys :BIG or a finite value,
; never :+INF (OVERFLOW-EDGE-FLOAT, OVERFLOW-EDGE-DOUBLE).

(in-package "RTL")

(include-book "rounding")

(defconst *max-double* (* (- (expt 2 53) 1) (expt 2 971)))
(defconst *max-single* (* (- (expt 2 24) 1) (expt 2 104)))

(defun inf-p (v) (or (eq v :+inf) (eq v :-inf)))

;; A number: (:DEC r), r rational (xs:decimal, xs:integer); (:DBL v), v a
;; finite double value or an infinity; (:FLT v) likewise for xs:float.
(defun num-p (a)
  (and (true-listp a)
       (equal (len a) 2)
       (let ((v (cadr a)))
         (case (car a)
           (:dec (rationalp v))
           (:dbl (or (inf-p v) (and (rationalp v) (rtf-finite-p v t))))
           (:flt (or (inf-p v) (and (rationalp v) (rtf-finite-p v nil))))
           (otherwise nil)))))

;; XN:PROMOTE-TO-FLOAT, the value only.
(defun promote (a double)
  (let ((v (cadr a)))
    (case (car a)
      (:dec (rtf-value v double))
      (:dbl (if (or double (inf-p v)) v (rtf-value v nil)))
      (otherwise v))))

;; The engine's ROUNDED, at one format.
(defun key-at (a double)
  (let ((v (cadr a)))
    (cond ((inf-p v) v)
          ((<= (if double *max-double* *max-single*) (abs v)) :big)
          (t (promote a double)))))

(defun keys (a) (list (key-at a t) (key-at a nil)))

(defun share-key (a b) (intersectp-equal (keys a) (keys b)))

;; XPath's equality of two numbers, by promotion to the wider type.
(defun num-eq (a b)
  (cond ((and (eq (car a) :dec) (eq (car b) :dec)) (equal (cadr a) (cadr b)))
        ((or (eq (car a) :dbl) (eq (car b) :dbl)) (equal (promote a t) (promote b t)))
        (t (equal (promote a nil) (promote b nil)))))

;; ------------------------------------------------------------------ lemmas

(defthm max-values-finite
  (and (rtf-finite-p *max-double* t)
       (rtf-finite-p (- *max-double*) t)
       (rtf-finite-p *max-single* nil)
       (rtf-finite-p (- *max-single*) nil)
       (rtf-finite-p *max-single* t)
       (rtf-finite-p (- *max-single*) t))
  :hints (("Goal" :in-theory (enable nrepp exactp2))))

(in-theory (disable rtf-finite-p))

(defthm value-cases
  (implies (rationalp r)
           (or (rationalp (rtf-value r double))
               (equal (rtf-value r double) :+inf)
               (equal (rtf-value r double) :-inf)))
  :hints (("Goal" :in-theory (disable rtf-value ieee-rne rtf-value-spec)
                  :use rtf-value-spec-all))
  :rule-classes nil)

;; Rounding cannot carry a magnitude across a representable bound M.
(defthm big-stays-big
  (implies (and (rationalp r) (rationalp m) (< 0 m)
                (rtf-finite-p m double) (<= m (abs r))
                (rationalp (rtf-value r double)))
           (<= m (abs (rtf-value r double))))
  :hints (("Goal" :in-theory (disable rtf-value rtf-value-monotone rtf-value-exact abs)
                  :cases ((< r 0))
                  :use ((:instance rtf-value-monotone (x m) (y r))
                        (:instance rtf-value-monotone (x r) (y (- m)))
                        (:instance rtf-value-exact (y m))
                        (:instance rtf-value-exact (y (- m)))))
          ("Subgoal 2" :in-theory (enable abs))
          ("Subgoal 1" :in-theory (enable abs)))
  :rule-classes nil)

(defthm small-stays-small
  (implies (and (rationalp r) (rationalp m) (< 0 m)
                (rtf-finite-p m double) (<= (abs r) m))
           (and (rationalp (rtf-value r double))
                (<= (abs (rtf-value r double)) m)))
  :hints (("Goal" :in-theory (disable rtf-value rtf-value-monotone rtf-value-exact)
                  :use ((:instance rtf-value-monotone (x r) (y m))
                        (:instance rtf-value-monotone (x (- m)) (y r))
                        (:instance rtf-value-exact (y m))
                        (:instance rtf-value-exact (y (- m)))
                        (:instance value-cases))))
  :rule-classes nil)

(defthm float-below-max-double
  (implies (and (rationalp f) (rtf-finite-p f nil))
           (< (abs f) *max-double*))
  :hints (("Goal" :use ((:instance finite-below-bound (y f) (double nil)))))
  :rule-classes :linear)

;; ---------------------------------------------------------------- theorems

;; A decimal and a double it is equal to share a key.
(defthm partition-dec-dbl
  (implies (and (rationalp r) (rationalp d) (rtf-finite-p d t)
                (equal (rtf-value r t) d))
           (share-key (list :dec r) (list :dbl d)))
  :hints (("Goal" :in-theory (disable rtf-value)
                  :use ((:instance big-stays-big (m *max-double*) (double t))
                        (:instance small-stays-small (m *max-single*) (double t))))))

;; A decimal and a float it is equal to share a key.
(defthm partition-dec-flt
  (implies (and (rationalp r) (rationalp f) (rtf-finite-p f nil)
                (equal (rtf-value r nil) f))
           (share-key (list :dec r) (list :flt f)))
  :hints (("Goal" :in-theory (disable rtf-value)
                  :use ((:instance big-stays-big (m *max-single*) (double nil))))))

;; A float and a double with the same value share a key (the double one).
(defthm partition-flt-dbl
  (implies (and (rationalp f) (rtf-finite-p f nil))
           (share-key (list :flt f) (list :dbl f))))

(defthm partition-inf
  (implies (inf-p v)
           (and (share-key (list :flt v) (list :dbl v))
                (share-key (list :dbl v) (list :flt v)))))

(defthm share-key-self
  (share-key a a))

(defthm share-key-commutes
  (implies (share-key a b) (share-key b a))
  :hints (("Goal" :in-theory (disable key-at))))

(defthm len2-shape
  (implies (and (true-listp a) (equal (len a) 2))
           (equal (list (car a) (cadr a)) a))
  :hints (("Goal" :expand ((len a) (len (cdr a)) (len (cddr a))
                           (true-listp a) (true-listp (cdr a)) (true-listp (cddr a)))))
  :rule-classes nil)

(defthm num-p-shape
  (implies (num-p a) (equal (list (car a) (cadr a)) a))
  :hints (("Goal" :in-theory (disable num-p) :use (len2-shape) :expand ((num-p a))))
  :rule-classes nil)

(in-theory (disable share-key keys key-at promote))

;; THE GROUPING PROPERTY.
(defthm grouping-partition
  (implies (and (num-p a) (num-p b) (num-eq a b)
                (not (and (eq (car a) :dec) (inf-p (cadr b))))
                (not (and (eq (car b) :dec) (inf-p (cadr a)))))
           (share-key a b))
  :hints (("Goal" :in-theory (e/d (promote)
                                  (rtf-value rtf-value-spec rtf-value-spec-all ieee-rne rnd-c-rne
                                   drnd-rne-is-rne ieee-rne-small ieee-rne-exact rtf-value-exact
                                   rtf-finite-p share-key-commutes partition-dec-dbl partition-dec-flt
                                   partition-flt-dbl partition-inf))
                  :use (num-p-shape
                        (:instance num-p-shape (a b))
                        (:instance share-key-commutes (a b) (b a))
                        (:instance partition-dec-dbl (r (cadr a)) (d (cadr b)))
                        (:instance partition-dec-dbl (r (cadr b)) (d (cadr a)))
                        (:instance partition-dec-flt (r (cadr a)) (f (cadr b)))
                        (:instance partition-dec-flt (r (cadr b)) (f (cadr a)))
                        (:instance partition-flt-dbl (f (cadr a)))
                        (:instance partition-flt-dbl (f (cadr b)))
                        (:instance partition-inf (v (cadr a)))))))

;; THE EXCLUDED CASE IS A REAL GAP: equal by promotion, keys disjoint.
(defthm overflow-edge-float
  (let ((a (list :dec (expt 10 39)))
        (b (list :flt :+inf)))
    (and (num-p a) (num-p b) (num-eq a b) (not (share-key a b))))
  :rule-classes nil)

(defthm overflow-edge-double
  (let ((a (list :dec (expt 10 309)))
        (b (list :dbl :+inf)))
    (and (num-p a) (num-p b) (num-eq a b) (not (share-key a b))))
  :rule-classes nil)
