;; Theorems about the model of the engine's rounding (model.lisp).
;;
;; WHAT IS PROVED, FOR THE MODEL (RTF-VALUE / RTF-CORE), both formats
;; (DOUBLE true: binary64; DOUBLE nil: binary32):
;;
;;   RTF-VALUE-SPEC        for a non-zero rational R, the model's value is
;;                         RTL's IEEE round-to-nearest-even -- (rne R 53) at
;;                         or above the least normal, (drnd R 'rne (dp))
;;                         below it (24 / (sp) for a float) -- unless that
;;                         rounding reaches 2^1024 (2^128), when it is
;;                         :+INF / :-INF by R's sign.
;;   RTF-VALUE-CORRECTLY-ROUNDED  no finite value of the format (zero, a
;;                         normal, a denormal) is nearer R than a finite
;;                         answer.
;;   RTF-CORE-TIE-EVEN     at an exact midpoint the significand kept is even.
;;   RTF-VALUE-EXACT       a finite value of the format rounds to itself.
;;   RTF-VALUE-MONOTONE    X <= Y gives value(X) <= value(Y), with -INF below
;;                         and +INF above every rational.
;;   RTF-VALUE-ODD         value(-R) is value(R) negated (infinities flip).
;;
;; WHAT IS NOT PROVED: that RTF-BITS' encoding decodes to RTF-VALUE (the
;; differential test compares the engine's bits with the model's, and the
;; host's float with the model's value), and the sign of a zero result
;; (RTF-BITS sets the sign bit for a negative R; tested, not proved).
;;
;; The route: the engine's exponent estimate (INTEGER-LENGTH, then one exact
;; comparison) is RTL's EXPO (E-RAW-EXPO); its floor-and-remainder step is
;; rounding X * 2^-E to an integer, ties to even (ROUND-E-RND-C); and that,
;; at E = expo(X) - n + 1, is RTL's (rne X n) for ANY integer n (RND-C-RNE),
;; which covers the normal, denormal and below-half-the-least-denormal
;; ranges in one lemma, because RTL's DRND is RNE at precision
;; prec + expo(X) - expo(spn).

(in-package "RTL")

(include-book "model")

(defthm ash-left
  (implies (and (integerp i) (natp c))
           (equal (ash i c) (* i (expt 2 c))))
  :hints (("Goal" :in-theory (enable ash))))

(encapsulate ()
  (local (defthm two-floor-half (implies (integerp p) (<= (* 2 (floor p 2)) p)) :rule-classes :linear))
  (local (defun il-ind (p) (if (or (zp p) (= p 1)) p (il-ind (floor p 2)))))
  (defthm integer-length-bounds
    (implies (posp p)
             (and (<= (expt 2 (integer-length p)) (* 2 p))
                  (< p (expt 2 (integer-length p)))))
    :hints (("Goal" :induct (il-ind p) :in-theory (enable integer-length)))
    :rule-classes :linear))

(defthm integer-length-expo
  (implies (posp p)
           (equal (integer-length p) (1+ (expo p))))
  :hints (("Goal" :in-theory (disable integer-length) :use (integer-length-bounds (:instance expo-unique (x p) (n (1- (integer-length p))))))))

(defthm mul-le-pos
  (implies (and (rationalp a) (rationalp b) (rationalp c) (< 0 c) (<= a b))
           (<= (* a c) (* b c)))
  :rule-classes nil)

(defthm mul-lt-pos
  (implies (and (rationalp a) (rationalp b) (rationalp c) (< 0 c) (< a b))
           (< (* a c) (* b c)))
  :rule-classes nil)

(defthm lt-div-swap
  (implies (and (rationalp p) (rationalp q) (rationalp m) (< 0 q) (< 0 m))
           (equal (< (* p (/ m)) q) (< (* p (/ q)) m)))
  :hints (("Goal" :use ((:instance mul-lt-pos (a (* p (/ m))) (b q) (c (* m (/ q))))
                        (:instance mul-lt-pos (a (* p (/ q))) (b m) (c (* q (/ m))))))))

(defthm le-div-swap
  (implies (and (rationalp p) (rationalp q) (rationalp m) (< 0 q) (< 0 m))
           (equal (< q (* p (/ m))) (< m (* p (/ q)))))
  :hints (("Goal" :use ((:instance mul-lt-pos (b (* p (/ m))) (a q) (c (* m (/ q))))
                        (:instance mul-lt-pos (b (* p (/ q))) (a m) (c (* q (/ m))))))))

(defthm rtf-below-correct
  (implies (and (posp p) (posp q) (integerp k))
           (equal (rtf-below p q k) (< (/ p q) (expt 2 k))))
  :hints (("Goal" :in-theory (enable rtf-below) :use ((:instance lt-div-swap (m (expt 2 k))) (:instance le-div-swap (m (expt 2 k)))
                        (:instance mul-lt-pos (a (* p (/ q))) (b (expt 2 k)) (c q))
                        (:instance mul-lt-pos (a p) (b (* q (expt 2 k))) (c (/ q)))))))

(defthm expo-quotient
  (implies (and (posp p) (posp q))
           (equal (expo (/ p q))
                  (if (< (/ p q) (expt 2 (- (expo p) (expo q))))
                      (+ -1 (expo p) (- (expo q)))
                    (- (expo p) (expo q)))))
  :hints (("Goal"
           :use ((:instance expo-prod-lower (x (/ p q)) (y q))
                 (:instance expo-prod-upper (x (/ p q)) (y q))
                 (:instance expo-lower-bound (x (/ p q)))
                 (:instance expo-upper-bound (x (/ p q)))))
          ("Goal'" :cases ((equal (expo (/ p q)) (+ -1 (expo p) (- (expo q))))
                           (equal (expo (/ p q)) (- (expo p) (expo q)))))))

;; Y rounded to an integer, ties to the even one.
(defun rnd-int (y)
  (let* ((c (fl y))
         (f (- y c)))
    (if (or (> f 1/2) (and (= f 1/2) (oddp c)))
        (+ c 1)
      c)))

;; Rounding X > 0 to a multiple of 2^E, ties to the even multiple: the
;; integer multiplier.
(defun rnd-c (x e)
  (rnd-int (* x (expt 2 (- e)))))

(defthmd floor-as-fl
  (implies (and (integerp a) (posp b))
           (equal (floor a b) (fl (/ a b))))
  :hints (("Goal" :in-theory (enable fl))))

(defthmd mod-as-frac
  (implies (and (integerp a) (posp b))
           (equal (mod a b) (* b (- (/ a b) (fl (/ a b))))))
  :hints (("Goal" :in-theory (e/d (mod) (fl)) :use floor-as-fl)))

(defthm rtf-e1
  (implies (and (posp p) (posp q))
           (equal (if (rtf-below p q (+ (rtf-width double)
                                        (+ (integer-length p) (- (integer-length q)) (- (rtf-width double)) 1)
                                        -1))
                      (- (+ (integer-length p) (- (integer-length q)) (- (rtf-width double)) 1) 1)
                    (+ (integer-length p) (- (integer-length q)) (- (rtf-width double)) 1))
                  (+ (expo (/ p q)) (- (rtf-width double)) 1))))

(defthm twice-gt
  (implies (and (rationalp d) (< 0 d) (rationalp f))
           (and (equal (< d (* 2 d f)) (< 1/2 f))
                (equal (equal (* 2 d f) d) (equal f 1/2))))
  :hints (("Goal" :cases ((< 1/2 f) (equal f 1/2))
                  :use ((:instance mul-lt-pos (a 1/2) (b f) (c (* 2 d)))
                        (:instance mul-le-pos (a f) (b 1/2) (c (* 2 d)))))))

(defthm round-step-generic
  (implies (and (integerp num) (posp den))
           (equal (if (or (> (* 2 (mod num den)) den)
                          (and (= (* 2 (mod num den)) den) (oddp (floor num den))))
                      (+ (floor num den) 1)
                    (floor num den))
                  (rnd-int (/ num den))))
  :hints (("Goal" :in-theory (e/d (floor-as-fl mod-as-frac) (fl))
                  :use ((:instance twice-gt (d den) (f (- (/ num den) (fl (/ num den)))))))))

;; The engine's body, cut into its two steps (proof-side only).
(defun e-raw (p q double)
  (let* ((width (rtf-width double))
         (e (+ (integer-length p) (- (integer-length q)) (- width) 1)))
    (if (rtf-below p q (+ width e -1)) (- e 1) e)))

(defun round-e (p q e)
  (let* ((den (if (< e 0) q (ash q e)))
         (num (if (< e 0) (ash p (- e)) p))
         (c (floor num den))
         (rem (mod num den)))
    (if (or (> (* 2 rem) den) (and (= (* 2 rem) den) (oddp c)))
        (+ c 1)
      c)))

(defun core-e (p q double e)
  (let* ((width (rtf-width double))
         (emin (rtf-emin double))
         (emax (rtf-emax double)))
    (if (> e emax)
        (mv t 0 0)
      (let* ((e (max e emin))
             (c (round-e p q e)))
        (if (>= c (ash 1 (+ width (- emax e))))
            (mv t 0 0)
          (mv nil c e))))))

(defthm rtf-core-split
  (equal (rtf-core p q double)
         (core-e p q double (e-raw p q double)))
  :hints (("Goal" :in-theory (union-theories '(rtf-core core-e e-raw round-e)
                                             (theory 'minimal-theory)))))

(defthm e-raw-expo
  (implies (and (posp p) (posp q))
           (equal (e-raw p q double)
                  (+ (expo (/ p q)) (- (rtf-width double)) 1)))
  :hints (("Goal" :in-theory (disable rtf-e1) :use rtf-e1)))

(defthm round-e-rnd-c
  (implies (and (posp p) (posp q) (integerp e))
           (equal (round-e p q e) (rnd-c (/ p q) e)))
  :hints (("Goal" :cases ((< e 0)) :in-theory (disable round-step-generic rnd-int))
          ("Subgoal 2" :use ((:instance round-step-generic (num p) (den (* q (expt 2 e))))))
          ("Subgoal 1" :use ((:instance round-step-generic (num (* p (expt 2 (- e)))) (den q))))))

(defthm rnd-c-rne
  (implies (and (rationalp x) (< 0 x) (integerp n))
           (equal (rne x n)
                  (* (rnd-c x (+ (expo x) (- n) 1))
                     (expt 2 (+ (expo x) (- n) 1)))))
  :hints (("Goal" :in-theory (enable rne rtz raz sgn sig)
                  :use ((:instance fl-cg (x (* x (expt 2 (+ n -1 (- (expo x)))))))))))

;; The specification, in RTL's terms.
(defun rtf-format (double) (if double (dp) (sp)))
(in-theory (enable (:e dp) (:e sp)))

(defun ieee-rne (x double)
  (if (< (abs x) (spn (rtf-format double)))
      (drnd x 'rne (rtf-format double))
    (rne x (prec (rtf-format double)))))

(defun rtf-overflow-bound (double)
  (expt 2 (+ (rtf-width double) (rtf-emax double))))

(defthm spn-prec-values
  (and (equal (spn (dp)) (expt 2 -1022))
       (equal (spn (sp)) (expt 2 -126))
       (equal (prec (dp)) 53)
       (equal (prec (sp)) 24)
       (equal (expo (spn (dp))) -1022)
       (equal (expo (spn (sp))) -126))
  :hints (("Goal" :in-theory (enable (:e dp) (:e sp) (:e spn) (:e prec) (:e expo)))))

(defthm drnd-rne-is-rne
  (equal (drnd x 'rne f)
         (rne x (+ (prec f) (expo x) (- (expo (spn f))))))
  :hints (("Goal" :in-theory (enable drnd rnd))))

(defthmd x-vs-spn
  (implies (and (rationalp x) (< 0 x) (integerp k))
           (equal (< x (expt 2 k)) (< (expo x) k)))
  :hints (("Goal" :use ((:instance expo-lower-bound) (:instance expo-upper-bound)
                        (:instance expo>= (n k)) (:instance expo<= (n (1- k)))))))

(in-theory (disable rtf-core e-raw round-e))

(defthm rtf-core-value-pos
  (implies (and (posp p) (posp q)
                (not (mv-nth 0 (rtf-core p q double))))
           (equal (* (mv-nth 1 (rtf-core p q double))
                     (expt 2 (mv-nth 2 (rtf-core p q double))))
                  (ieee-rne (/ p q) double)))
  :hints (("Goal" :cases ((< (expo (/ p q)) (expo (spn (rtf-format double)))))
                  :use ((:instance x-vs-spn (x (/ p q)) (k -1022))
                        (:instance x-vs-spn (x (/ p q)) (k -126)))
                  :in-theory (disable rnd-c))))

(defthm rnd-c-scaled-is-ieee-rne
  (implies (and (posp p) (posp q))
           (let* ((x (/ p q))
                  (e (max (+ (expo x) (- (rtf-width double)) 1) (rtf-emin double))))
             (equal (* (rnd-c x e) (expt 2 e))
                    (ieee-rne x double))))
  :hints (("Goal" :cases ((< (expo (/ p q)) (expo (spn (rtf-format double)))))
                  :use ((:instance x-vs-spn (x (/ p q)) (k -1022))
                        (:instance x-vs-spn (x (/ p q)) (k -126)))
                  :in-theory (disable rnd-c))))

(defthm rnd-int-ge-fl
  (implies (rationalp y) (<= (fl y) (rnd-int y)))
  :rule-classes :linear)

(defthm rnd-c-ge-pow
  (implies (and (rationalp x) (< 0 x) (integerp k) (integerp e) (<= e k)
                (<= (expt 2 k) x))
           (<= (expt 2 k) (* (rnd-c x e) (expt 2 e))))
  :hints (("Goal" :in-theory (disable rnd-int)
                  :use ((:instance n<=fl-linear (x (* x (expt 2 (- e)))) (n (expt 2 (- k e))))
                        (:instance rnd-int-ge-fl (y (* x (expt 2 (- e)))))
                        (:instance mul-le-pos (a (expt 2 (- k e))) (b (rnd-c x e)) (c (expt 2 e)))
                        (:instance mul-le-pos (a (expt 2 k)) (b x) (c (expt 2 (- e))))))))

(defthm pow-scale
  (implies (and (rationalp c) (integerp a) (integerp b))
           (equal (<= (expt 2 (+ a (- b))) c)
                  (<= (expt 2 a) (* c (expt 2 b)))))
  :hints (("Goal" :use ((:instance mul-le-pos (a (expt 2 (+ a (- b)))) (b c) (c (expt 2 b)))
                        (:instance mul-le-pos (a (expt 2 a)) (b (* c (expt 2 b))) (c (expt 2 (- b))))))))

(defthm pow-mono
  (implies (and (integerp a) (integerp b) (<= a b))
           (<= (expt 2 a) (expt 2 b)))
  :rule-classes nil)

(defthm rne-ge-pow
  (implies (and (rationalp x) (integerp k) (posp n) (<= (expt 2 k) x))
           (<= (expt 2 k) (rne x n)))
  :hints (("Goal" :in-theory (disable rnd-c-rne)
                  :use ((:instance rne-exactp-d (a (expt 2 k)))
                        (:instance exactp-2**n (m n) (n k))))))

(defthm big-x-overflows
  (implies (and (rationalp x) (< 0 x)
                (< (rtf-emax double) (+ (expo x) (- (rtf-width double)) 1)))
           (<= (rtf-overflow-bound double)
               (* (rnd-c x (+ (expo x) (- (rtf-width double)) 1))
                  (expt 2 (+ (expo x) (- (rtf-width double)) 1)))))
  :hints (("Goal" :in-theory (disable rnd-c rne-ge-pow)
                  :use ((:instance x-vs-spn (k (+ (rtf-width double) (rtf-emax double))))
                        (:instance rne-ge-pow (k (+ (rtf-width double) (rtf-emax double)))
                                   (n (rtf-width double)))))))

(defthm rtf-core-overflow-pos
  (implies (and (posp p) (posp q))
           (iff (mv-nth 0 (rtf-core p q double))
                (<= (rtf-overflow-bound double) (ieee-rne (/ p q) double))))
  :hints (("Goal" :in-theory (disable rnd-c rnd-int ieee-rne rnd-c-scaled-is-ieee-rne pow-scale
                                      big-x-overflows expo-quotient)
                  :use (rnd-c-scaled-is-ieee-rne
                        (:instance pow-scale
                                   (c (rnd-c (/ p q) (max (+ (expo (/ p q)) (- (rtf-width double)) 1) (rtf-emin double))))
                                   (a (+ (rtf-width double) (rtf-emax double)))
                                   (b (max (+ (expo (/ p q)) (- (rtf-width double)) 1) (rtf-emin double))))
                        (:instance big-x-overflows (x (/ p q)))))))

(defthm ieee-rne-minus
  (implies (rationalp x)
           (equal (ieee-rne (- x) double) (- (ieee-rne x double))))
  :hints (("Goal" :in-theory (e/d (flip-mode) (drnd-rne-is-rne rnd-c-rne))
                  :use ((:instance rne-minus (n (prec (rtf-format double))))
                        (:instance drnd-minus (mode 'rne) (f (rtf-format double)))))))

(defthm ieee-rne-nonneg
  (implies (and (rationalp x) (< 0 x))
           (<= 0 (ieee-rne x double)))
  :hints (("Goal" :in-theory (disable drnd-rne-is-rne rnd-c-rne)
                  :use ((:instance rne-positive (n (prec (rtf-format double))))
                        (:instance drnd-pos (mode 'rne) (f (rtf-format double))))))
  :rule-classes :linear)

(defthm abs-num-over-den
  (implies (rationalp r)
           (equal (/ (abs (numerator r)) (denominator r)) (abs r))))

(defthm rtf-value-spec
  (implies (and (rationalp r) (not (equal r 0)))
           (equal (rtf-value r double)
                  (if (<= (rtf-overflow-bound double) (abs (ieee-rne r double)))
                      (if (< r 0) :-inf :+inf)
                    (ieee-rne r double))))
  :hints (("Goal" :in-theory (e/d (sgn) (ieee-rne rtf-overflow-bound rtf-core-value-pos rtf-core-overflow-pos
                                         rtf-core-split core-e rnd-c rnd-int))
                  :cases ((< r 0))
                  :use ((:instance rtf-core-value-pos (p (abs (numerator r))) (q (denominator r)))
                        (:instance rtf-core-overflow-pos (p (abs (numerator r))) (q (denominator r)))
                        (:instance ieee-rne-minus (x r))
                        (:instance ieee-rne-nonneg (x r))
                        (:instance ieee-rne-nonneg (x (- r)))))))

;; Rounding to an integer: nearest, monotone, exact on integers, even at a tie.
(defthm rnd-int-nearest
  (implies (and (rationalp y) (integerp m))
           (<= (abs (- y (rnd-int y))) (abs (- y m))))
  :hints (("Goal" :cases ((<= m (fl y))))))

(defthm rnd-int-monotone
  (implies (and (rationalp y1) (rationalp y2) (<= y1 y2))
           (<= (rnd-int y1) (rnd-int y2)))
  :hints (("Goal" :cases ((< (fl y1) (fl y2)))))
  :rule-classes nil)

(defthm rnd-int-integer
  (implies (integerp y) (equal (rnd-int y) y)))

(defthm rnd-int-tie-even
  (implies (and (rationalp y) (equal (- y (fl y)) 1/2))
           (evenp (rnd-int y))))

(defthm abs-scale
  (implies (and (rationalp a) (integerp e))
           (equal (* (abs a) (expt 2 e)) (abs (* a (expt 2 e))))))

(defthm rationalp-abs
  (implies (rationalp a) (rationalp (abs a)))
  :rule-classes :type-prescription)

(defthm scale-le
  (implies (and (rationalp a) (rationalp b) (rationalp k) (< 0 k) (<= a b)
                (equal (* k a) l) (equal (* k b) r))
           (<= l r))
  :hints (("Goal" :use ((:instance mul-le-pos (c k)))))
  :rule-classes nil)

(defthm grid-nearest
  (implies (and (rationalp x) (rationalp y) (integerp e)
                (integerp (* y (expt 2 (- e)))))
           (<= (abs (- x (* (rnd-c x e) (expt 2 e)))) (abs (- x y))))
  :hints (("Goal" :in-theory (disable rnd-int rnd-int-nearest abs-scale abs)
                  :use ((:instance rnd-int-nearest (y (* x (expt 2 (- e)))) (m (* y (expt 2 (- e)))))
                        (:instance scale-le
                                   (a (abs (- (* x (expt 2 (- e))) (rnd-int (* x (expt 2 (- e)))))))
                                   (b (abs (- (* x (expt 2 (- e))) (* y (expt 2 (- e))))))
                                   (k (expt 2 e))
                                   (l (abs (- x (* (rnd-int (* x (expt 2 (- e)))) (expt 2 e)))))
                                   (r (abs (- x y))))
                        (:instance abs-scale (a (- (* x (expt 2 (- e))) (rnd-int (* x (expt 2 (- e)))))))
                        (:instance abs-scale (a (- (* x (expt 2 (- e))) (* y (expt 2 (- e))))))))))

;; The finite values of the format: zero, the normals, the denormals.
(defun rtf-finite-p (y double)
  (or (equal y 0)
      (nrepp y (rtf-format double))
      (drepp y (rtf-format double))))

(defthm format-values
  (and (equal (bias (dp)) 1023) (equal (bias (sp)) 127)
       (equal (expw (dp)) 11) (equal (expw (sp)) 8)
       (formatp (dp)) (formatp (sp)))
  :hints (("Goal" :in-theory (enable (:e dp) (:e sp) (:e bias) (:e expw) (:e formatp)))))

(defthm int-times-pow
  (implies (and (integerp a) (natp k)) (integerp (* a (expt 2 k))))
  :rule-classes nil)

(defthm finite-on-grid
  (implies (and (rationalp y) (rtf-finite-p y double))
           (integerp (* y (expt 2 (- (rtf-emin double))))))
  :hints (("Goal" :in-theory (enable nrepp drepp exactp2))
          ("Subgoal 2" :use ((:instance int-times-pow
                                        (a (* y (expt 2 (+ 52 (- (expo y))))))
                                        (k (+ 1022 (expo y))))))
          ("Subgoal 1" :use ((:instance int-times-pow
                                        (a (* y (expt 2 (+ 23 (- (expo y))))))
                                        (k (+ 126 (expo y))))))))

(defthm ieee-rne-small
  (implies (and (rationalp x) (< 0 x) (< x (spn (rtf-format double))))
           (equal (ieee-rne x double)
                  (* (rnd-c x (rtf-emin double)) (expt 2 (rtf-emin double)))))
  :hints (("Goal" :in-theory (disable rnd-c)
                  :use ((:instance x-vs-spn (k -1022)) (:instance x-vs-spn (k -126))))))

(defthm exactp-zero
  (exactp 0 n)
  :hints (("Goal" :in-theory (enable exactp sig))))

(defthm finite-exactp
  (implies (and (rationalp y) (rtf-finite-p y double))
           (exactp y (prec (rtf-format double))))
  :hints (("Goal" :in-theory (enable nrepp)
                  :use ((:instance drepp-exactp (x y) (f (dp)))
                        (:instance drepp-exactp (x y) (f (sp)))))))

(defthm ieee-rne-nearest-pos
  (implies (and (rationalp x) (< 0 x) (rationalp y) (rtf-finite-p y double))
           (<= (abs (- x (ieee-rne x double))) (abs (- x y))))
  :hints (("Goal" :cases ((< x (spn (rtf-format double))))
                  :in-theory (disable ieee-rne rtf-finite-p rnd-c grid-nearest finite-on-grid))
          ("Subgoal 2" :in-theory (e/d (ieee-rne) (rnd-c-rne drnd-rne-is-rne rtf-finite-p))
                       :use ((:instance rne-nearest (n (prec (rtf-format double))))
                             finite-exactp))
          ("Subgoal 1" :in-theory (disable ieee-rne rtf-finite-p rnd-c grid-nearest finite-on-grid)
                       :use ((:instance grid-nearest (e (rtf-emin double)))
                             finite-on-grid))))

(defthm finite-minus
  (implies (rationalp y)
           (equal (rtf-finite-p (- y) double) (rtf-finite-p y double)))
  :hints (("Goal" :in-theory (enable nrepp drepp))))

(defthm ieee-rne-zero
  (equal (ieee-rne 0 double) 0)
  :hints (("Goal" :in-theory (enable rne rtz raz sgn))))

(defthm ieee-rne-nearest
  (implies (and (rationalp x) (rationalp y) (rtf-finite-p y double))
           (<= (abs (- x (ieee-rne x double))) (abs (- x y))))
  :hints (("Goal" :cases ((< 0 x) (< x 0))
                  :in-theory (disable ieee-rne rtf-finite-p ieee-rne-nearest-pos ieee-rne-minus)
                  :use (ieee-rne-nearest-pos
                        (:instance ieee-rne-nearest-pos (x (- x)) (y (- y)))
                        (:instance ieee-rne-minus (x (- x)))
                        (:instance finite-minus)))))

(defthm rtf-value-zero
  (equal (rtf-value 0 double) 0))

;; THE MODEL IS CORRECTLY ROUNDED: when the model's answer is finite, no
;; finite value of the format is nearer R.
(defthm rtf-value-correctly-rounded
  (implies (and (rationalp r) (rationalp y) (rtf-finite-p y double)
                (rationalp (rtf-value r double)))
           (<= (abs (- r (rtf-value r double))) (abs (- r y))))
  :hints (("Goal" :cases ((equal r 0))
                  :in-theory (disable rtf-value ieee-rne rtf-finite-p rtf-value-spec ieee-rne-nearest)
                  :use (rtf-value-spec (:instance ieee-rne-nearest (x r))))))

;; TIES TO EVEN: when R lies exactly halfway between two neighbours on the
;; grid the engine rounds on, the significand it keeps is even.
(defthm rtf-core-tie-even
  (implies (and (posp p) (posp q)
                (not (mv-nth 0 (rtf-core p q double)))
                (equal (- (* (/ p q) (expt 2 (- (mv-nth 2 (rtf-core p q double)))))
                          (fl (* (/ p q) (expt 2 (- (mv-nth 2 (rtf-core p q double)))))))
                       1/2))
           (evenp (mv-nth 1 (rtf-core p q double))))
  :hints (("Goal" :in-theory (disable rnd-int rnd-int-tie-even)
                  :use ((:instance rnd-int-tie-even
                                   (y (* (/ p q) (expt 2 (- (mv-nth 2 (rtf-core p q double)))))))))))

(defthm finite-below-bound
  (implies (and (rationalp y) (rtf-finite-p y double))
           (< (abs y) (rtf-overflow-bound double)))
  :hints (("Goal" :in-theory (enable nrepp drepp)
                  :use ((:instance expo-upper-bound (x y))
                        (:instance pow-mono (a (+ 1 (expo y))) (b 1024))
                        (:instance pow-mono (a (+ 1 (expo y))) (b 128)))))
  :rule-classes :linear)

(defthm pow-chain
  (implies (and (integerp a) (integerp b) (<= a b) (rationalp z) (<= (expt 2 b) z))
           (<= (expt 2 a) z))
  :hints (("Goal" :use pow-mono))
  :rule-classes nil)

(defthm bias-integer
  (implies (formatp f) (integerp (bias f)))
  :hints (("Goal" :in-theory (enable bias formatp expw)))
  :rule-classes :type-prescription)

(defthm nrepp-ge-spn
  (implies (and (rationalp y) (nrepp y (rtf-format double)))
           (<= (spn (rtf-format double)) (abs y)))
  :hints (("Goal" :in-theory (enable nrepp)
                  :use ((:instance expo-lower-bound (x y))
                        (:instance pow-chain (a -1022) (b (expo y)) (z (abs y)))
                        (:instance pow-chain (a -126) (b (expo y)) (z (abs y)))))))

(defthm ieee-rne-exact
  (implies (and (rationalp y) (rtf-finite-p y double))
           (equal (ieee-rne y double) y))
  :hints (("Goal" :in-theory (disable drnd-rne-is-rne rnd-c-rne ieee-rne-small)
                  :use ((:instance drnd-exactp-b (x y) (mode 'rne) (f (rtf-format double)))
                        (:instance rne-exactp-b (x y) (n (prec (rtf-format double))))
                        (:instance drepp<spn (x y) (f (rtf-format double)))
                        nrepp-ge-spn
                        finite-exactp))))

;; EXACT FOR REPRESENTABLE VALUES.
(defthm rtf-value-exact
  (implies (and (rationalp y) (rtf-finite-p y double))
           (equal (rtf-value y double) y))
  :hints (("Goal" :cases ((equal y 0))
                  :in-theory (disable rtf-value ieee-rne rtf-finite-p rtf-value-spec)
                  :use (rtf-value-spec (:instance rtf-value-spec (r y)) finite-below-bound))))

(defthm rnd-c-monotone
  (implies (and (rationalp x) (rationalp y) (<= x y) (integerp e))
           (<= (* (rnd-c x e) (expt 2 e)) (* (rnd-c y e) (expt 2 e))))
  :hints (("Goal" :in-theory (disable rnd-int)
                  :use ((:instance rnd-int-monotone (y1 (* x (expt 2 (- e)))) (y2 (* y (expt 2 (- e)))))
                        (:instance mul-le-pos (a (rnd-c x e)) (b (rnd-c y e)) (c (expt 2 e)))
                        (:instance mul-le-pos (a x) (b y) (c (expt 2 (- e))))))))

(defthm small-le-spn
  (implies (and (rationalp x) (< 0 x) (< x (spn (rtf-format double))))
           (<= (ieee-rne x double) (spn (rtf-format double))))
  :hints (("Goal" :in-theory (disable rnd-c rnd-c-monotone)
                  :use ((:instance rnd-c-monotone (y (spn (rtf-format double))) (e (rtf-emin double)))))))

(defthm big-ge-spn
  (implies (and (rationalp y) (<= (spn (rtf-format double)) y))
           (<= (spn (rtf-format double)) (ieee-rne y double)))
  :hints (("Goal" :in-theory (disable rnd-c-rne rne-ge-pow)
                  :use ((:instance rne-ge-pow (x y) (k -1022) (n 53))
                        (:instance rne-ge-pow (x y) (k -126) (n 24))))))

(defthm mono-small
  (implies (and (rationalp x) (rationalp y) (< 0 x) (<= x y) (< y (spn (rtf-format double))))
           (<= (ieee-rne x double) (ieee-rne y double)))
  :hints (("Goal" :in-theory (disable rnd-c rnd-c-monotone)
                  :use ((:instance rnd-c-monotone (e (rtf-emin double)))))))

(defthm mono-big
  (implies (and (rationalp x) (rationalp y) (<= x y) (<= (spn (rtf-format double)) x))
           (<= (ieee-rne x double) (ieee-rne y double)))
  :hints (("Goal" :in-theory (disable rnd-c-rne)
                  :use ((:instance rne-monotone (n (prec (rtf-format double))))))))

(defthm ieee-rne-monotone-pos
  (implies (and (rationalp x) (rationalp y) (< 0 x) (<= x y))
           (<= (ieee-rne x double) (ieee-rne y double)))
  :hints (("Goal" :cases ((< y (spn (rtf-format double)))
                          (<= (spn (rtf-format double)) x))
                  :in-theory (disable ieee-rne rnd-c small-le-spn big-ge-spn mono-small mono-big)
                  :use (small-le-spn (:instance big-ge-spn) mono-small mono-big))))

(defthm ieee-rne-monotone
  (implies (and (rationalp x) (rationalp y) (<= x y))
           (<= (ieee-rne x double) (ieee-rne y double)))
  :hints (("Goal" :cases ((< 0 x) (< y 0))
                  :in-theory (disable ieee-rne ieee-rne-monotone-pos ieee-rne-minus ieee-rne-nonneg)
                  :use (ieee-rne-monotone-pos
                        (:instance ieee-rne-monotone-pos (x (- y)) (y (- x)))
                        (:instance ieee-rne-minus (x x))
                        (:instance ieee-rne-minus (x y))
                        (:instance ieee-rne-nonneg (x x))
                        (:instance ieee-rne-nonneg (x y))
                        (:instance ieee-rne-nonneg (x (- x)))
                        (:instance ieee-rne-nonneg (x (- y)))))))

(defthm rtf-value-spec-all
  (implies (rationalp r)
           (equal (rtf-value r double)
                  (if (<= (rtf-overflow-bound double) (abs (ieee-rne r double)))
                      (if (< r 0) :-inf :+inf)
                    (ieee-rne r double))))
  :hints (("Goal" :cases ((equal r 0)) :in-theory (disable rtf-value ieee-rne))))

;; The order of the extended values: -INF below every rational, +INF above.
(defun ext-le (a b)
  (cond ((eq a :-inf) t)
        ((eq b :+inf) t)
        ((or (eq a :+inf) (eq b :-inf)) nil)
        (t (<= a b))))

;; MONOTONIC, infinities included.
(defthm rtf-value-monotone
  (implies (and (rationalp x) (rationalp y) (<= x y))
           (ext-le (rtf-value x double) (rtf-value y double)))
  :hints (("Goal" :in-theory (disable rtf-value ieee-rne rtf-value-spec rtf-value-spec-all
                                      ieee-rne-monotone ieee-rne-nonneg ieee-rne-minus)
                  :use ((:instance rtf-value-spec-all (r x))
                        (:instance rtf-value-spec-all (r y))
                        ieee-rne-monotone
                        (:instance ieee-rne-nonneg (x x))
                        (:instance ieee-rne-nonneg (x y))
                        (:instance ieee-rne-nonneg (x (- x)))
                        (:instance ieee-rne-nonneg (x (- y)))
                        (:instance ieee-rne-minus (x x))
                        (:instance ieee-rne-minus (x y))))))

(defun ext-neg (a)
  (cond ((eq a :+inf) :-inf) ((eq a :-inf) :+inf) (t (- a))))

;; ODD: the model is symmetric in sign (an infinity flips with it).
(defthm rtf-value-odd
  (implies (rationalp r)
           (equal (rtf-value (- r) double) (ext-neg (rtf-value r double))))
  :hints (("Goal" :in-theory (disable rtf-value ieee-rne rtf-value-spec rtf-value-spec-all ieee-rne-minus)
                  :use ((:instance rtf-value-spec-all (r r))
                        (:instance rtf-value-spec-all (r (- r)))
                        (:instance ieee-rne-minus (x r))))))
