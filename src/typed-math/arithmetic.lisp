;;;; arithmetic.lisp — XPath/XSD-typed arithmetic operators.
;;;;
;;;; Operators are SHADOWED CL names. The implementations are
;;;; defgeneric methods that dispatch on operand types and produce
;;;; XSD-typed results.
;;;;
;;;; Implementation pattern (per the v0.16 type-closure cascade):
;;;;   - double-float dominates float dominates xpath-decimal/integer
;;;;   - xpath-decimal preserved when no float is involved
;;;;   - integer/integer division → xpath-decimal (per F&O §4.2.4)
;;;;   - NaN / ±∞ special-cased per IEEE 754 / XPath semantics

(in-package #:cl-xml-vocabularies/typed-math)

;;; ===================================================================
;;; Deprecation tripwire infrastructure
;;; ===================================================================
;;;
;;; When a legacy wrapper (xn:xnum+, xpath-add, etc.) delegates to
;;; typed-math, it calls `tripwire-deprecated-call` to record the
;;; call. The recording is once-per-caller (deduped by symbol+caller-
;;; PC if available) so the report stays bounded.
;;;
;;; Disable the warning with `(setf *warn-on-deprecated-call* nil)`.
;;; Inspect remaining work with `(report-deprecations)`.

(defvar *warn-on-deprecated-call* t
  "When non-NIL, the first call to a deprecated legacy wrapper from
   any given site emits a CL warning. Subsequent calls from the
   same site are recorded but don't re-warn.")

(defvar *deprecation-callers* (make-hash-table :test 'eql)
  "Hash table tracking deprecated-call firings. Key: the deprecated
   function name (symbol). Value: count of firings.")

(defun tripwire-deprecated-call (legacy-name)
  "Record a call to a deprecated legacy arithmetic wrapper. Emits
   a CL warning the first time each LEGACY-NAME is called (per
   image session); subsequent calls bump the counter silently.

   LEGACY-NAME is the function symbol whose call should eventually
   be replaced with the typed-math operator."
  (let ((prior (gethash legacy-name *deprecation-callers* 0)))
    (when (and (zerop prior) *warn-on-deprecated-call*)
      (warn "typed-math: deprecated call to ~S; replace with the ~
             shadowed operator from cl-xml-vocabularies/typed-math."
            legacy-name))
    (setf (gethash legacy-name *deprecation-callers*) (1+ prior))))

(defun report-deprecations ()
  "Return an alist of (LEGACY-NAME . CALL-COUNT) for every legacy
   wrapper invoked since last `clear-deprecations`. Empty alist
   means migration is complete (no legacy call sites active)."
  (let ((result nil))
    (maphash (lambda (name count) (push (cons name count) result))
             *deprecation-callers*)
    (sort result #'> :key #'cdr)))

(defun clear-deprecations ()
  "Reset the deprecation counter — useful at the start of a test
   run to measure migration progress between runs."
  (clrhash *deprecation-callers*))

;;; ===================================================================
;;; Scale inference for xpath-decimal results
;;; ===================================================================

(defun infer-decimal-scale (r)
  "XN:DECIMAL-SCALE-OF — the rule lives with the decimal constructor
   now, which defaults an omitted scale to it."
  (xn:decimal-scale-of r))

(defun wrap-decimal-result (r)
  "Wrap a CL rational arithmetic result as xpath-decimal with the
   inferred scale. Floats pass through unwrapped."
  (cond
    ((typep r 'float) r)
    ((rationalp r) (xn:make-xpath-decimal r (infer-decimal-scale r)))
    (t r)))

(defun %operand-scale (x)
  "The decimal SCALE of a numeric operand: a boxed decimal's own, a
   terminating rational's inferred one, 0 for an integer."
  (cond ((xn:xpath-decimal-p x) (xn:xpath-decimal-scale x))
        ((integerp x) 0)
        ((rationalp x) (infer-decimal-scale x))
        (t 0)))

(defun %decimal-ratio (digits scale)
  "DIGITS × 10^-SCALE as a normalized rational, without CL:/'s GCD. The
   only primes 10^SCALE has are 2 and 5, so the common factor is found
   by stripping those two — cheap — rather than by a bignum GCD, which
   was most of the cost left in the perf row `format-number($i div 7,
   …)` once a decimal quotient carried a 10^18 denominator."
  (if (or (zerop scale) (zerop digits))
      digits
      (let ((num digits) (twos scale) (fives scale))
        (loop while (and (plusp twos) (evenp num)) do (setf num (cl:ash num -1)) (decf twos))
        (loop while (and (plusp fives) (zerop (cl:rem num 5))) do (setf num (cl:truncate num 5)) (decf fives))
        (let ((den (cl:* (cl:ash 1 twos) (cl:expt 5 fives))))
          (if (eql den 1) num (host:%make-ratio num den))))))

(defun %decimal-division-scale (dividend)
  "The fraction digits decimal division rounds its quotient to: max(18,
   the DIVIDEND's scale) — the engine's xs:decimal division precision
   (%DECIMAL-QUOTIENT; F&O 3.1 §4.2.4 leaves it to the implementation),
   held here once for every quotient that must be an xs:decimal."
  (cl:max 18 (%operand-scale dividend)))

(defun %decimal-round (q scale)
  "The exact rational Q as an xs:decimal VALUE of at most SCALE fraction
   digits: exact when it terminates within them, else rounded there, a
   tie toward zero (HALF_DOWN). Returns (values RATIONAL MINIMAL-SCALE).
   Integer arithmetic and CL: throughout (%DECIMAL-QUOTIENT, whose body
   this was until internal record of 2026-12-08)."
  (let ((m (if (eql scale 18) 1000000000000000000 (cl:expt 10 scale))))
    (multiple-value-bind (whole remainder)
        (cl:floor (cl:* (cl:abs (numerator q)) m) (denominator q))
      (let ((digits (if (and (plusp remainder) (cl:> (cl:* 2 remainder) (denominator q)))
                        (cl:1+ whole)
                        whole))
            (s scale))
        ;; The minimal scale: strip the trailing zeros of the digits.
        (loop while (and (plusp s) (plusp digits) (zerop (cl:mod digits 10)))
              do (setf digits (cl:floor digits 10)) (decf s))
        (when (zerop digits) (setf s 0))
        (values (%decimal-ratio (if (cl:minusp q) (cl:- digits) digits) s) s)))))

(defun %decimal-quotient (a b)
  "A / B as an xs:decimal VALUE: exact when the quotient terminates
   within SCALE = max(18, scale(A)) fraction digits, else rounded there,
   a tie rounding toward zero (HALF_DOWN). Returns (values RATIONAL
   MINIMAL-SCALE), the scale computed here from the digits already in
   hand rather than re-derived by the caller.

   F&O 3.1 §4.2.4 leaves the precision of decimal division to the
   implementation, but the value must be a decimal — i × 10^-n. Until
   2026-09-19 the exact rational was kept (1 div 3 WAS 1/3, printed at
   18 digits), so `(2 div 3) * 3` answered 2 and `1 div 3 * 3 = 1` was
   true. SaxonJ-HE 13.0 rounds: 2.000000000000000001 and false; its tie
   rule is HALF_DOWN (3 div 524288 → 0.000005722045898437); its scale
   follows the DIVIDEND (`1 div 3.0000000000000000000000` has eighteen
   digits), and grows further than this for a long dividend
   (1.0000000000000000001 div 3), where these stop at its own scale.

   Integer arithmetic throughout, and CL: throughout — this package
   SHADOWS floor, >, max and their kin with the XPath operators, which
   answer doubles (the first cut did, through them). The perf row
   `format-number($i div 7, …)` is sixty thousand of these. The rounding
   is %DECIMAL-ROUND's, shared with the duration operators
   (ROUND-TO-DECIMAL-DIVISION, internal record of 2026-12-08)."
  (%decimal-round (cl:/ (unwrap-num a) (unwrap-num b)) (%decimal-division-scale a)))

(defun round-to-decimal-division (q dividend)
  "The exact rational Q — DIVIDEND divided or multiplied by an exact
   number — as the xs:decimal value decimal division rounds it to: at
   most %DECIMAL-DIVISION-SCALE of DIVIDEND fraction digits, a tie
   toward zero (%DECIMAL-ROUND). The rational value alone.

   The duration operators' seconds (internal record of 2026-12-08, decision of 2026-12-08): F&O 3.1
   §9.7.1 spec:fn-31#duration-limits “Limits and precision” makes
   dayTimeDuration's value space `xs:decimal seconds' and lets a
   processor limit their digits; op:divide-dayTimeDuration's PT1S div 3
   stored 1/3, which no decimal numeral states. DATETIME, below this
   system, takes it as the function it rounds its seconds by."
  (values (%decimal-round q (%decimal-division-scale dividend))))

(defmacro with-ieee-arithmetic (&body body)
  "BODY's float arithmetic under IEEE 754's rules rather than CL's
   traps: an overflow is an infinity (`1e308 * 10` is INF — until
   2026-09-19 the trap surfaced as XPTY0004), and an infinite or NaN
   result comes back as this engine's :+INF / :-INF / :NAN. The number
   layer's own door, XN:WITH-HOST-FLOAT (internal record of 2026-12-09): the traps masked
   and the result's bits read, where SB-EXT:FLOAT-INFINITY-P and
   FLOAT-NAN-P asked before."
  `(xn:with-host-float ,@body))

(declaim (inline %trap-free-double-pair-p))

(defun %trap-free-double-pair-p (a b)
  "Are A and B two xs:double values (double-floats) each zero or of
   magnitude in [1e-150, 1e150)? Then their sum, difference and product
   are finite normal numbers or exact zeros: no overflow (each result is
   under 2e300 in magnitude), no underflow (a product's magnitude is 1e-300
   or more, a sum of multiples of the smaller operand's unit in the last
   place cannot be subnormal), no invalid operation (no infinity or NaN is
   an operand) — so none of the traps WITH-IEEE-ARITHMETIC masks
   (:overflow, :invalid, :divide-by-zero, :inexact; :inexact and
   :underflow are never enabled in this engine) can fire, and the
   unmasked operation gives the same value. Asked first by BINARY+,
   BINARY- and BINARY* (internal record of 2026-12-02 R3): masking switches the floating-point
   modes twice an operation, 3.2% of xsltmark-prettyprint's samples."
  (flet ((in-range-p (x)
           (declare (double-float x))
           (let ((m (cl:abs x)))
             (or (cl:= m 0d0) (and (cl:>= m 1d-150) (cl:< m 1d150))))))
    (and (typep a 'double-float) (typep b 'double-float)
         (in-range-p a) (in-range-p b))))

(defmacro with-ieee-arithmetic-on ((a b) &body body)
  "BODY, an operation on the float operand pair A and B (variables), under
   IEEE 754's rules: unmasked when %TRAP-FREE-DOUBLE-PAIR-P says no trap can
   fire, else under WITH-IEEE-ARITHMETIC (internal record of 2026-12-02 R3). The one writing of
   that choice, for BINARY+, BINARY- and BINARY*."
  `(if (%trap-free-double-pair-p ,a ,b)
       (progn ,@body)
       (with-ieee-arithmetic ,@body)))

;;; ===================================================================
;;; Promotion lattice helpers
;;; ===================================================================

(defun unwrap-num (v)
  "Unwrap typed-value / xpath-decimal to its CL number for raw
   arithmetic. Pass-through for already-CL-numeric inputs."
  (cond
    ((xn:xpath-decimal-p v) (xn:xpath-decimal-value v))
    (t v)))

(defun promote-pair (a b)
  "An arithmetic operand pair converted to their common type — XPath
   3.1 B.2 by the kernel's B.1 table (CK:PROMOTE-OPERANDS): decimal-
   family with float → float, anything with double → double, one
   subtype chain (integer with decimal, integer with integer) →
   untouched, so B.2's own `hatsize + hatsize is xs:integer` holds.
   Returns (values a' b') as CL numbers.

   The same-representation fast path stays here: two rationals, two
   doubles or two singles — the perf ratchet's 300,000-addition row —
   never reach the kernel. Until 2026-09-10 this function held its own
   copy of the lattice as representation tests (double over single over
   rational); the B.2 arc made the kernel the one place it is written."
  (let ((ua (unwrap-num a)) (ub (unwrap-num b)))
    (if (or (and (rationalp ua) (rationalp ub))
            (and (typep ua 'double-float) (typep ub 'double-float))
            (and (typep ua 'single-float) (typep ub 'single-float)))
        (values ua ub)
        (cl-xml-vocabularies/coercion-kernel:promote-operands ua ub))))

(defmacro on-promoted-pair ((a b) redispatch op)
  "The promoted arm BINARY+, BINARY- and BINARY* share: A and B promoted by
   PROMOTE-PAIR, then OP (a CL operator) on the pair — under IEEE 754's
   rules when a float is in it — or, when promotion carried a rational past
   the float range (:+INF / :-INF, the engine's rounding, internal record of 2026-12-08),
   REDISPATCH (the operator itself) on the promoted pair, whose infinity
   arms answer it."
  (let ((pa (gensym "PA")) (pb (gensym "PB")))
    `(multiple-value-bind (,pa ,pb) (promote-pair ,a ,b)
       (cond ((or (keywordp ,pa) (keywordp ,pb)) (,redispatch ,pa ,pb))
             ((or (floatp ,pa) (floatp ,pb)) (with-ieee-arithmetic-on (,pa ,pb) (,op ,pa ,pb)))
             (t (,op ,pa ,pb))))))

(defun %decimal-p (x)
  "X is an xs:decimal — XN:DECIMAL-P, the representation's one definition."
  (xn:decimal-p x))

(defun decimal-shaped-p (a b)
  "True iff at least one operand is an xs:decimal and neither is float.

   An xs:decimal has TWO representations here: the XPATH-DECIMAL box, and
   a bare non-integer CL RATIO — how the parser reads `1.5' (3/2), never
   boxed. Until 2026-10-04 only the box counted, so `1.5 + 1.5' fell to
   plain CL arithmetic, CL normalised 3 to an integer, and the result was
   an xs:integer (F&O 3.1 §4.2: \"op:operation(xs:decimal, xs:decimal)
   xs:decimal\"; Saxon agrees). MOD had grown its own ratio arm for the
   same leak (fuzz, 2026-08-23) — converged here, the one place every
   binary operator asks (the numeric-result-types census)."
  (and (or (%decimal-p a) (%decimal-p b))
       (not (typep (unwrap-num a) 'float))
       (not (typep (unwrap-num b) 'float))))

(defun %arith-operand-p (x)
  "T iff X is a value these operators can interpret — a CL number, a
   boxed xpath-decimal, or one of the xnum special keywords.

   The special-value arms classify an operand by asking what it IS:
   is it NaN, is it infinite, is it positive, is it negative. Every
   one of those questions answers NIL for an xs:date, an xs:boolean,
   a QName or a string — not because the operand is an ordinary
   finite number, but because the predicate has no opinion about it
   at all. Without this guard the two cases are indistinguishable,
   and a non-numeric operand silently inherits whichever answer the
   arm's ELSE branch happens to carry."
  (or (numberp x) ; fast path, set-identical: a raw CL number always
                  ; satisfied FINITE-P; the XN: predicates below each
                  ; funcall the typed-value unwrapper, and this runs
                  ; twice per BINARY+ — 300k times in the var-for perf
                  ; row, which b75ecf4 moved 1.68x -> 2.00x (its exact
                  ; ceiling) with this and %SUMMABLE-P's fold check
                  ; combined (task_51d5b9fb, measured by pinned-clone
                  ; bisect over the full 78-commit range).
      (xn:finite-p x) (xn:infinite-p x) (xn:nan-p x)))

(defun %require-arith-operands (a b op)
  "Refuse an operand pair this arithmetic cannot interpret.

   Signals a plain CL TYPE-ERROR on purpose: the XPath perception
   layer for arithmetic is EVAL's `with-xpath-arith-error`, which
   translates exactly that into XPTY0004. Raising an xpath condition
   here instead would put spec vocabulary in a module that has no
   XPath dependency."
  (declare (ignorable op))
  (unless (%arith-operand-p a)
    (error 'type-error :datum a
                       :expected-type '(or number (member :nan :+inf :-inf))))
  (unless (%arith-operand-p b)
    (error 'type-error :datum b
                       :expected-type '(or number (member :nan :+inf :-inf)))))

(defun %sign-positive-p (x)
  "XN:POSITIVE-P, seeing THROUGH a boxed operand.

   XN:POSITIVE-P and XN:NEGATIVE-P test the raw object, so BOTH are
   false for an XPATH-DECIMAL: its sign is not unknown, it is simply
   never unwrapped. Measured 2026-08-25 —
   `xs:double('INF') * xs:decimal('2.5')` answered -INF, while the
   same expression written with the bare literal 2.5 (which the
   parser reads as a ratio, never boxed) answered +INF. Same class as
   the math-0103 signed-zero findings: sign inferred from a predicate
   that had no opinion."
  (let ((v (unwrap-num x)))
    (or (eq v :+inf) (and (numberp v) (plusp v)))))

(defun %sign-negative-p (x)
  "XN:NEGATIVE-P, seeing through a boxed operand. See %SIGN-POSITIVE-P."
  (let ((v (unwrap-num x)))
    (or (eq v :-inf) (and (numberp v) (minusp v)))))

(defun %finite-negative-p (x)
  "T iff finite X's sign bit is set. Unlike XN:NEGATIVE-P (a
   magnitude test — MINUSP), this also catches a negative FLOAT
   ZERO, whose magnitude comparison is false either way (-0.0 is
   numerically = 0.0)."
  (let ((v (unwrap-num x)))
    (if (and (floatp v) (zerop v))
        (minusp (cl:float-sign v))
        (minusp v))))

;;; ===================================================================
;;; The shadowed operators
;;; ===================================================================
;;;
;;; Each operator is implemented as a defun that dispatches on
;;; operand types. We use defuns (not defgenerics) for compatibility
;;; with the legacy callers that pass values directly and don't
;;; expect generic-function dispatch overhead.

(defun binary+ (a b)
  "Binary XPath addition with full promotion lattice. Variadic
   `+` reduces via this."
  ;; Same ordering rule as BINARY* / BINARY/ (review of 1f0d87e,
  ;; 2026-08-25): `date + INF` reached the INF-propagation arm
  ;; legitimately and answered +INF; `date + NaN` was caught by the
  ;; very first arm and answered NaN. Both are wrong VALUES for an
  ;; operand pair with no F&O mapping. Safe here because every
  ;; caller of BINARY+ that can hand it a non-numeric operand is
  ;; either EVAL.LISP's IR dispatch (wrapped in
  ;; WITH-XPATH-ARITH-ERROR, which turns this TYPE-ERROR into
  ;; XPTY0004) or FN/SEQUENCES.LISP's XPATH-ADD (fn:sum / fn:avg),
  ;; which now screens its own operand pair BEFORE ever calling
  ;; TM:+ — checked live before this change, since an uncaught
  ;; TYPE-ERROR escaping a function-call boundary would have been a
  ;; worse regression than the wrong value it replaces.
  (%require-arith-operands a b :+)
  (cond
    ((or (xn:nan-p a) (xn:nan-p b)) :nan)
    ((and (eq a :+inf) (eq b :-inf)) :nan)
    ((and (eq a :-inf) (eq b :+inf)) :nan)
    ((or (eq a :+inf) (eq b :+inf)) :+inf)
    ((or (eq a :-inf) (eq b :-inf)) :-inf)
    ;; a result past XN:*NUMERIC-DIGIT-LIMIT* is FOAR0002 (XN:WITHIN-DIGIT-LIMIT)
    ((decimal-shaped-p a b)
     (xn:within-digit-limit (wrap-decimal-result (cl:+ (unwrap-num a) (unwrap-num b)))))
    (t (xn:within-digit-limit (on-promoted-pair (a b) binary+ cl:+)))))

(defun + (&rest args)
  "XPath F&O numeric addition. Variadic per CL convention:
   `(+)` → 0; `(+ x)` → x; `(+ a b c ...)` → reduce by binary+."
  (cond
    ((null args) 0)
    ((null (rest args)) (first args))
    (t (reduce #'binary+ args))))

(defun unary- (a)
  (cond ((xn:nan-p a) :nan)
        ((eq a :+inf) :-inf)
        ((eq a :-inf) :+inf)
        ((xn:xpath-decimal-p a)
         (xn:make-xpath-decimal (cl:- (xn:xpath-decimal-value a))
                                (xn:xpath-decimal-scale a)))
        (t (cl:- a))))

(defun binary- (a b)
  ;; See BINARY+ for why this is safe: every caller either sits
  ;; behind EVAL.LISP's WITH-XPATH-ARITH-ERROR or FN/SEQUENCES.LISP's
  ;; own pre-check.
  (%require-arith-operands a b :-)
  (cond
    ((or (xn:nan-p a) (xn:nan-p b)) :nan)
    ((and (eq a :+inf) (eq b :+inf)) :nan)
    ((and (eq a :-inf) (eq b :-inf)) :nan)
    ((or (eq a :+inf) (eq b :-inf)) :+inf)
    ((or (eq a :-inf) (eq b :+inf)) :-inf)
    ;; a result past XN:*NUMERIC-DIGIT-LIMIT* is FOAR0002 (XN:WITHIN-DIGIT-LIMIT)
    ((decimal-shaped-p a b)
     (xn:within-digit-limit (wrap-decimal-result (cl:- (unwrap-num a) (unwrap-num b)))))
    (t (xn:within-digit-limit (on-promoted-pair (a b) binary- cl:-)))))

(defun - (a &rest more)
  "XPath F&O subtraction; variadic per CL.
   `(- x)` → negation; `(- a b c ...)` → left-fold (a - b - c - ...)."
  (cond
    ((null more) (unary- a))
    (t (reduce #'binary- (cons a more)))))

(defun binary* (a b)
  ;; The refusal comes FIRST, before any special-value arm. Gating
  ;; only the fallthrough is not enough: `date * INF` reaches the
  ;; sign-of-infinity arm legitimately (one operand really is
  ;; infinite), and `date * NaN` is caught by the very first arm —
  ;; so both answered a value (-INF, NaN) for an operand pair that
  ;; has no operator mapping in F&O B.2 at all. The type question
  ;; has to be settled before the value questions are asked.
  (%require-arith-operands a b :*)
  (cond
    ((or (xn:nan-p a) (xn:nan-p b)) :nan)
    ((and (xn:infinite-p a) (and (numberp b) (zerop b))) :nan)
    ((and (and (numberp a) (zerop a)) (xn:infinite-p b)) :nan)
    ((and (xn:finite-p a) (xn:finite-p b))
     ;; a result past XN:*NUMERIC-DIGIT-LIMIT* is FOAR0002: checked on
     ;; each product, so a loop of them (an exponentiation by repeated
     ;; multiplication) stops at the first that passes it, each step's
     ;; operands within it
     (xn:within-digit-limit
      (cond ((decimal-shaped-p a b)
             (wrap-decimal-result (cl:* (unwrap-num a) (unwrap-num b))))
            (t (on-promoted-pair (a b) binary* cl:*)))))
    ((or (xn:infinite-p a) (xn:infinite-p b))
     (if (or (and (%sign-positive-p a) (%sign-positive-p b))
             (and (%sign-negative-p a) (%sign-negative-p b)))
         :+inf :-inf))
    (t (multiple-value-call #'cl:* (promote-pair a b)))))

(defun * (&rest args)
  "XPath F&O multiplication; variadic per CL: `(*)` → 1; `(* x)` → x."
  (cond
    ((null args) 1)
    ((null (rest args)) (first args))
    (t (reduce #'binary* args))))

(defun binary/ (a b)
  "Binary XPath division with proper promotion.

   Per XPath F&O §4.2.1: integer/decimal division by zero raises
   FOAR0001 (we signal a CL `division-by-zero` so the FILTER /
   BIND boundary catches it and drops the solution / leaves the
   binding unset). Only xs:float / xs:double division by zero
   returns ±infinity (or NaN for 0/0)."
  ;; Same ordering rule as BINARY*: settle the operand TYPES before
  ;; asking any value question. `INF div date` reached the
  ;; sign-of-infinity arm and answered -INF; the finite fallthrough
  ;; already refused correctly via cl:/, which is why the leak was
  ;; invisible to a probe that only used a finite dividend.
  (%require-arith-operands a b :div)
  (cond
    ((or (xn:nan-p a) (xn:nan-p b)) :nan)
    ((and (xn:infinite-p a) (xn:infinite-p b)) :nan)
    ((and (numberp a) (zerop a) (numberp b) (zerop b))
     ;; 0/0 — for floats this is NaN; for integer/decimal it's
     ;; FOAR0001 (caller catches division-by-zero)
     (cond
       ((or (typep a 'float) (typep b 'float)) :nan)
       (t (error 'division-by-zero
                 :operation 'binary/
                 :operands (list a b)))))
    ((xn:infinite-p a)
     (if (or (and (%sign-positive-p a) (%sign-positive-p b))
             (and (%sign-negative-p a) (%sign-negative-p b)))
         :+inf :-inf))
    ((xn:infinite-p b)
     ;; IEEE 754 SS5.4.2 / F&O SS4.2.1: a finite value divided by an
     ;; infinity is a ZERO whose SIGN is dividend XOR divisor — the
     ;; magnitude is always zero, but B's sign still flows through.
     ;; This arm hard-coded positive zero regardless of either
     ;; operand's sign. The sibling zero-DIVISOR arm a few lines
     ;; below already gets this right (XN:NEGATIVE-ZERO-P,
     ;; math-0103, 2026-08-19) — this is the same rule, the other
     ;; direction, caught by tools/fuzz.lisp 2026-08-23:
     ;; `0.1 div xs:double('-INF')` gave 0 where Saxon gives -0.
     (if (eq (%finite-negative-p a) (xn:negative-p b))
         0.0d0
         -0.0d0))
    ((and (numberp b) (zerop b))
     ;; Per spec, only float/0 yields infinity.
     (cond
       ((or (typep a 'float) (typep b 'float))
        ;; IEEE 754: the result's sign is DIVIDEND XOR DIVISOR, and
        ;; that includes a zero DIVISOR's sign bit — 1 div -0.0 is
        ;; -INF, not +INF. The old test read only (XN:POSITIVE-P A),
        ;; ignoring B's sign entirely, so a float division by -0.0
        ;; always answered +INF regardless of what it was dividing
        ;; -0.0 into. XN:POSITIVE-P/NEGATIVE-P cannot see this on
        ;; their own — both PLUSP and MINUSP are false for a signed
        ;; float zero, since -0.0 compares numerically equal to 0 —
        ;; which is exactly why XN:NEGATIVE-ZERO-P (built on
        ;; FLOAT-SIGN) exists, and was already used for xs:double
        ;; POWER's identical sign rule three functions below; just
        ;; never reached here. Found via the Swift/Saxon/CL
        ;; differential, 2026-08-19 (math-0103): 1 div (-2e0 mod 2)
        ;; must be -INF because MOD's zero carries the dividend's
        ;; sign (see MOD's own fix above), and this is where that
        ;; sign was being thrown away one operator later.
        (if (eq (xn:negative-p a) (xn:negative-zero-p b))
            :+inf :-inf))
       (t (error 'division-by-zero
                 :operation 'binary/
                 :operands (list a b)))))
    (t
     (cond
       ;; a float on either side: the pair promoted by PROMOTE-PAIR (the
       ;; kernel's B.2: any double -> double, else float; a rational
       ;; rounded by the engine, internal record of 2026-12-08), an INF it makes re-dispatched
       ((or (floatp (unwrap-num a)) (floatp (unwrap-num b)))
        (multiple-value-bind (pa pb) (promote-pair a b)
          (if (or (keywordp pa) (keywordp pb))
              (binary/ pa pb)
              (with-ieee-arithmetic (cl:/ pa pb)))))
       ;; decimal or integer / integer → an xs:decimal, quantized
       ;; (%DECIMAL-QUOTIENT) so that it IS a decimal value.
       ;; a quotient past XN:*NUMERIC-DIGIT-LIMIT* is FOAR0002
       (t (multiple-value-bind (value scale) (%decimal-quotient a b)
            (xn:within-digit-limit (xn:make-xpath-decimal value scale))))))))

(defun / (a &rest more)
  "XPath F&O division; variadic per CL: `(/ x)` → reciprocal;
   `(/ a b c ...)` → left-fold."
  (cond
    ((null more) (binary/ 1 a))
    (t (reduce #'binary/ (cons a more)))))

(defun mod (a b)
  "XPath F&O xs:numeric mod.

   The float/double branch corrects CL:REM's zero sign: F&O SS6.2.9
   defines mod for xs:float/xs:double as IEEE 754 fmod, whose result
   takes the sign of the DIVIDEND even when the magnitude is exactly
   zero (fmod(-2.0, 2.0) = -0.0). CL:REM does not reliably preserve
   that — measured directly, even (rem -2.0d0 2.0d0) on this SBCL
   returns +0.0d0, positive, discarding the dividend's sign the one
   place it still mattered. `1 div (that zero)` is where the loss
   becomes visible: +INF instead of -INF. Decimal/integer mod is
   unaffected on purpose — negative zero is a FLOAT-ONLY concept, and
   CL:REM's sign-of-dividend rule already holds for the rational case.
   Found via the Swift/Saxon/CL differential, 2026-08-19 (math-0103)."
  ;; See BINARY+ for why this is safe. `date mod INF` used to return
  ;; the date itself, straight out of the `(xn:infinite-p b) a)` arm
  ;; below, written trusting A was already numeric.
  (%require-arith-operands a b :mod)
  (cond
    ((or (xn:nan-p a) (xn:nan-p b)) :nan)
    ((xn:infinite-p a) :nan)
    ((and (numberp b) (zerop b)) :nan)
    ((xn:infinite-p b) a)
    ;; DECIMAL-SHAPED-P recognises the bare-ratio decimal too (since
    ;; 2026-10-04). This arm used to be followed by MOD's own copy of
    ;; that test — `1.5 mod 0.5' had lost its decimal type (fuzz,
    ;; 2026-08-23) — converged into the predicate every operator asks.
    ((decimal-shaped-p a b)
     (wrap-decimal-result (cl:rem (unwrap-num a) (unwrap-num b))))
    (t (multiple-value-bind (pa pb) (promote-pair a b)
         (if (or (keywordp pa) (keywordp pb))
             (mod pa pb)                ; promoted past the range: INF (internal record of 2026-12-08)
             (let ((r (cl:rem pa pb)))
               (if (and (floatp r) (zerop r))
                   (cl:float-sign pa r)
                   r)))))))

(defun abs (x)
  "XPath F&O fn:abs."
  (cond
    ((xn:nan-p x) :nan)
    ((eq x :+inf) :+inf)
    ((eq x :-inf) :+inf)
    ((xn:xpath-decimal-p x)
     (xn:make-xpath-decimal (cl:abs (xn:xpath-decimal-value x))
                            (xn:xpath-decimal-scale x)))
    (t (cl:abs x))))
