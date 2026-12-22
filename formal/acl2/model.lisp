; The engine's rational-to-IEEE rounding, as an ACL2 model.
;
; THE MODEL: RTF-CORE and RTF-BITS below are a transliteration of the
; engine's RATIONAL-TO-FLOAT (src/xnum/xnum.lisp), step for step, in the
; Common Lisp subset ACL2's logic is: the same integer-length estimate of the
; exponent, the same one-step correction by an exact comparison, the same
; overflow test before the clamp to the least exponent, the same floor and
; remainder test (ties to the even quotient), the same second overflow test,
; and the same bit assembly (biased exponent shifted over the significand,
; the hidden bit carried in by the addition, the sign OR-ed in).
;
; Where the engine branches on a DOUBLE flag (53/-1074/971 or 24/-149/104,
; sign bit 63 or 31), the model takes the same flag.  The only steps not
; transliterated are the host calls that turn the bits into a float
; (HOST:MAKE-DOUBLE-FLOAT / MAKE-SINGLE-FLOAT): the model stops at the bits,
; which is what the differential test compares.
;
; This book holds definitions only.  The theorems are in rounding.lisp.

(in-package "RTL")

(include-book "rtl/rel11/lib/top" :dir :system)

;; The engine's parameters, by its DOUBLE flag.
(defun rtf-width (double) (declare (xargs :guard t)) (if double 53 24))
(defun rtf-emin (double) (declare (xargs :guard t)) (if double -1074 -149))
(defun rtf-emax (double) (declare (xargs :guard t)) (if double 971 104))
(defun rtf-signbit (double) (declare (xargs :guard t)) (if double 63 31))

;; |R| < 2^K, exactly, for |R| = P/Q -- the engine's local BELOW.
(defun rtf-below (p q k)
  (declare (xargs :guard (and (natp p) (posp q) (integerp k))))
  (if (< k 0)
      (< (ash p (- k)) q)
    (< p (ash q k))))

;; The engine's steps for a magnitude P/Q > 0.  Returns (mv INF C E): INF
;; true when the engine answers an infinity; otherwise the rounded value is
;; C x 2^E, C the significand after rounding (possibly 2^WIDTH, carried).
(defun rtf-core (p q double)
  (declare (xargs :guard (and (posp p) (posp q))))
  (let* ((width (rtf-width double))
         (emin (rtf-emin double))
         (emax (rtf-emax double))
         ;; |R| lies in (2^(lp-lq-1), 2^(lp-lq+1)): e is this or one less
         ;; (the engine's (- lp lq width -1); ACL2's - takes two arguments)
         (e (+ (integer-length p) (- (integer-length q)) (- width) 1))
         (e (if (rtf-below p q (+ width e -1)) (- e 1) e)))
    (if (> e emax)
        (mv t 0 0)
      (let* ((e (max e emin))
             (den (if (< e 0) q (ash q e)))
             (num (if (< e 0) (ash p (- e)) p))
             (c (floor num den))
             (rem (mod num den))
             ;; c is the spec's c - 1; past the midpoint, or at it with c odd, c + 1
             (c (if (or (> (* 2 rem) den) (and (= (* 2 rem) den) (oddp c)))
                    (+ c 1)
                  c)))
        (if (>= c (ash 1 (+ width (- emax e))))
            (mv t 0 0)
          (mv nil c e))))))

;; What the engine returns, before the host turns bits into a float:
;; :+INF / :-INF, or the IEEE encoding as a natural number.
(defun rtf-bits (r double)
  (declare (xargs :guard (rationalp r)))
  (let* ((width (rtf-width double))
         (emin (rtf-emin double))
         (p (abs (numerator r)))
         (q (denominator r))
         (inf (if (< r 0) :-inf :+inf))
         (sign (if (< r 0) (ash 1 (rtf-signbit double)) 0)))
    (if (zerop p)
        (logior 0 sign)
      (mv-let (overflow c e) (rtf-core p q double)
        (if overflow
            inf
          (logior (+ (ash (- e emin) (1- width)) c) sign))))))

;; The value the model rounds R to: a rational, or :+INF / :-INF.  (A zero
;; result is the rational 0 here; its sign is the encoding's, in RTF-BITS.)
(defun rtf-value (r double)
  (declare (xargs :guard (rationalp r)))
  (if (or (not (rationalp r)) (= r 0))
      0
    (mv-let (overflow c e)
      (rtf-core (abs (numerator r)) (denominator r) double)
      (if overflow
          (if (< r 0) :-inf :+inf)
        (* (sgn r) c (expt 2 e))))))
