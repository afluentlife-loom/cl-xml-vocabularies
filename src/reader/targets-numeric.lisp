;;;; reader/targets-numeric.lisp — numeric-family target methods.
;;;;
;;;; Each target is one method on READ-TYPED, dispatched via the
;;;; target-type symbol. Shared lexer in numeric-lexer.lisp; the
;;;; method here is the POLICY validator + the value constructor.
;;;;
;;;; First landing: xs:integer. Subsequent increments add xs:decimal,
;;;; xs:double, and wrapper shims for the legacy entry points.

(in-package #:cl-xml-vocabularies/reader)

;;; ===================================================================
;;; Shared validation helpers
;;; ===================================================================

;;; Inline the hot-path helpers.  `any-token-rejected-p` walks the
;;; token list for every numeric call; the lambda-call overhead of
;;; find-if is the largest per-call tax in the non-allocating case.
(declaim (inline tokens-contain-kind-p any-token-rejected-p))

(defun tokens-contain-kind-p (tokens kind)
  (some (lambda (tk) (eq (numeric-token-kind tk) kind)) tokens))

(defun any-token-rejected-p (tokens reject-kinds)
  "Return the first token whose kind is in REJECT-KINDS, or nil."
  (find-if (lambda (tk)
             (member (numeric-token-kind tk) reject-kinds))
           tokens))

;;; ===================================================================
;;; :xs-integer
;;; ===================================================================
;;;
;;; Grammar (XS Part 2 §3.3.13): optional sign, one or more digits.
;;; No dot, no exponent, no INF/NaN, no junk. Leading `+` allowed.
;;;
;;; Target names are keywords (`:xs-integer`) rather than QName
;;; symbols (`xs:integer`) so the reader module stays at the bottom
;;; of the load order — the xs: package is in src/vocab which loads
;;; later. When the vocab system is present, a later layer can
;;; register the QName symbol as a synonym.

(defmethod %read-typed ((target (eql :xs-integer)) string on-fail)
  (declare (ignore on-fail))
  (read-xs-integer string))

(defun read-xs-integer (string)
  "Parse STRING as xs:integer. Return (values value condition).

   The tokens list never escapes this frame — declared DYNAMIC-EXTENT
   so SBCL stack-allocates the cons cells on the success path. Tight
   arithmetic loops that parse integers (XPath value-of on a numeric
   attribute, inside a predicate, etc.) don't generate GC pressure."
  (multiple-value-bind (tokens lex-condition) (lex-numeric string)
    (declare (dynamic-extent tokens))
    (cond
      (lex-condition
       (values nil (adapt-condition lex-condition :xs-integer)))
      ;; Strip leading :sign if present — treat as multiplier.
      (t
       (let* ((sign +1)
              (rest tokens))
         (when (and (consp (car rest))
                    (eq (numeric-token-kind (car rest)) :sign))
           (setf sign (numeric-token-text (car rest))
                 rest (cdr rest)))
         (cond
           ;; Must have exactly one :int token and nothing else.
           ((null rest)
            (values nil
                    (make-read-type-error
                      :target :xs-integer :input string
                      :reason "no digits after sign")))
           ((any-token-rejected-p rest
                                   '(:dot :exp :inf :nan :junk :sign))
            (let ((bad (any-token-rejected-p
                         rest '(:dot :exp :inf :nan :junk :sign))))
              (values nil
                      (make-read-type-error
                        :target :xs-integer :input string
                        :reason (format nil
                                  "xs:integer rejects token ~S"
                                  (numeric-token-kind bad))))))
           ((and (consp (car rest))
                 (eq (numeric-token-kind (car rest)) :int)
                 (null (cdr rest)))
            ;; the digit cap first: PARSE-INTEGER is quadratic in the digits
            (values (* sign (parse-integer
                             (cl-xml-vocabularies/xnum:check-numeral-digits
                              (numeric-token-text (car rest))
                              "FOCA0003" "FOCA0003" "an xs:integer numeral")))
                    nil))
           (t (values nil
                      (make-read-type-error
                        :target :xs-integer :input string
                        :reason "expected a single digit run")))))))))

(defun adapt-condition (condition new-target)
  "Re-label a lexer-level condition so its :target reflects the caller
   (e.g. lexer says :numeric family, caller wanted 'xs:integer).
   Preserves the reason and position verbatim."
  (make-read-type-error
    :target new-target
    :input (read-type-error-input condition)
    :reason (read-type-error-reason condition)
    :position (read-type-error-position condition)))

;;; ===================================================================
;;; :xs-decimal
;;; ===================================================================
;;;
;;; Grammar (XS Part 2 §3.3.3): optional sign, then either
;;;   digits ('.' digits?)?       — integer-leading form
;;;   '.' digits                   — pure fractional form
;;; At least one digit must be present SOMEWHERE. No exponent. No
;;; INF/NaN. Trailing dot allowed (`5.`). Leading dot allowed (`.5`).
;;;
;;; Valid: 5  5.  5.0  .5  -3.14  +0.5
;;; Invalid: . (no digits) 5e2 (exponent) INF NaN abc 3,14
;;;
;;; Construction: we delegate the rational math to xnum:parse-decimal-
;;; string AFTER the lexer has validated policy. The lexer decides
;;; "is this decimal-shaped?"; xnum decides "what rational does this
;;; represent?". Two jobs, two places.

(defmethod %read-typed ((target (eql :xs-decimal)) string on-fail)
  (declare (ignore on-fail))
  (read-xs-decimal string))

(defun read-xs-decimal (string)
  "Parse STRING as xs:decimal. Return (values value condition)."
  (multiple-value-bind (tokens lex-condition) (lex-numeric string)
    (declare (dynamic-extent tokens))
    (cond
      (lex-condition
       (values nil (adapt-condition lex-condition :xs-decimal)))
      (t
       ;; Strip leading :sign — validated as "first token, if present".
       (let* ((has-sign (and (consp (car tokens))
                             (eq (numeric-token-kind (car tokens)) :sign)))
              (rest (if has-sign (cdr tokens) tokens)))
         (cond
           ;; Empty after sign.
           ((null rest)
            (values nil
                    (make-read-type-error
                      :target :xs-decimal :input string
                      :reason "no digits after sign")))
           ;; A second :sign or any disallowed token kind.
           ((any-token-rejected-p
              rest '(:sign :exp :inf :nan :junk))
            (let ((bad (any-token-rejected-p
                         rest '(:sign :exp :inf :nan :junk))))
              (values nil
                      (make-read-type-error
                        :target :xs-decimal :input string
                        :reason (format nil
                                  "xs:decimal rejects token ~S"
                                  (numeric-token-kind bad))))))
           ;; Must contain at least one :int token (else it's just `.`).
           ((not (some (lambda (tk)
                         (eq (numeric-token-kind tk) :int))
                       rest))
            (values nil
                    (make-read-type-error
                      :target :xs-decimal :input string
                      :reason "xs:decimal requires at least one digit")))
           ;; Policy checks OK — hand to xnum for rational construction.
           ;; Re-string form preserves signs and dots verbatim from the
           ;; whitespace-trimmed input; we trimmed in lex-numeric, so
           ;; pass the original string (xnum strips whitespace itself
           ;; but preserving that contract isn't our concern here).
           (t
            (handler-case
                (let ((value
                        (cl-xml-vocabularies/xnum:parse-decimal-string
                          (string-trim '(#\Space #\Tab #\Newline #\Return)
                                       string))))
                  (cond
                    (value (values value nil))
                    (t (values nil
                               (make-read-type-error
                                 :target :xs-decimal :input string
                                 :reason "xnum could not construct decimal")))))
              ;; the digit cap's refusal is not a lexical failure: it
              ;; carries its door's code (FOCA0001 / FOCA0006) out
              (cl-xml-vocabularies/xnum:numeric-digit-limit-exceeded (c)
                (error c))
              (error (c)
                (values nil
                        (make-read-type-error
                          :target :xs-decimal :input string
                          :reason (format nil
                                    "xnum signalled during construction: ~A"
                                    c))))))))))))

;;; ===================================================================
;;; :xs-double
;;; ===================================================================
;;;
;;; Grammar (XS Part 2 §3.3.5): xs:decimal's grammar plus exponent
;;; notation plus the three special values INF, -INF, NaN. The reader
;;; accepts essentially everything the numeric lexer emits EXCEPT
;;; :junk; a second :sign is still illegal (no `-+5`).
;;;
;;; Valid: 5  5.5  .5  5.  1e2  -1.5e-3  +0.0  INF  -INF  NaN
;;; Invalid: abc  3,14  1e  3 5  1 e 2
;;;
;;; Policy for :on-fail:
;;;   :signal (default) — caller handles the condition value.
;;;   :nan              — return xn:+nan+ with NO condition. This is
;;;                       fn:number's contract and the cast-as-xs:double?
;;;                       convention: failure produces NaN silently.
;;;   :empty            — return (values nil nil). Legacy callers that
;;;                       want a "parse or sentinel" shape without
;;;                       needing NaN semantics.
;;;
;;; Construction: xnum:parse-xnum does the CL-number / :+INF / :-INF /
;;; :NAN mapping already. We just validate policy first.

(defmethod %read-typed ((target (eql :xs-double)) string on-fail)
  (read-xs-double string on-fail))

(defun read-xs-double (string &optional (on-fail :signal))
  "Parse STRING as xs:double. Returns (values value condition).
   Honours ON-FAIL for the convenience policies legacy callers want."
  (multiple-value-bind (tokens lex-condition) (lex-numeric string)
    (declare (dynamic-extent tokens))
    (cond
      (lex-condition
       (shape-failure (adapt-condition lex-condition :xs-double)
                      on-fail))
      (t
       (let* ((has-sign (and (consp (car tokens))
                             (eq (numeric-token-kind (car tokens)) :sign)))
              (rest (if has-sign (cdr tokens) tokens)))
         (cond
           ((null rest)
            (shape-failure
              (make-read-type-error
                :target :xs-double :input string
                :reason "no value after sign")
              on-fail))
           ;; xs:double is permissive — the only outright rejections
           ;; are junk runs and a second :sign token. Everything else
           ;; (:int, :dot, :exp, :inf, :nan) is legal grammar-wise.
           ((any-token-rejected-p rest '(:junk :sign))
            (let ((bad (any-token-rejected-p rest '(:junk :sign))))
              (shape-failure
                (make-read-type-error
                  :target :xs-double :input string
                  :reason (format nil "xs:double rejects token ~S"
                                  (numeric-token-kind bad)))
                on-fail)))
           ;; Delegate construction to xnum. We call the INTERNAL
           ;; legacy impl, NOT the public parse-xnum wrapper — the
           ;; wrapper routes through this reader, which would cause
           ;; infinite recursion. See design_typed_reader_convergence.md
           ;; §Migration for the split.
           (t
            (let ((value (cl-xml-vocabularies/xnum:%parse-xnum-legacy
                           (string-trim '(#\Space #\Tab #\Newline #\Return)
                                        string))))
              (cond
                (value (values value nil))
                (t (shape-failure
                     (make-read-type-error
                       :target :xs-double :input string
                       :reason "xnum could not construct xs:double")
                     on-fail)))))))))))

(defun shape-failure (condition on-fail)
  "Translate a READ-TYPE-ERROR into the return shape the caller asked
   for via :on-fail. :signal and default → (values nil condition).
   :nan → (values xn:+nan+ nil) — silent failure, fn:number style.
   :empty → (values nil nil) — legacy silent failure without a NaN
   sentinel, matching the old shape of xn:parse-xnum when its own
   parse returned NIL."
  (case on-fail
    (:nan   (values cl-xml-vocabularies/xnum:+nan+ nil))
    (:empty (values nil nil))
    (t      (values nil condition))))

;;; ===================================================================
;;; Legacy wrapper — xn:parse-xnum routed through the reader
;;; ===================================================================
;;;
;;; The first legacy caller to migrate. Contract (from
;;; migration-parse-xnum.lisp's pinning tests):
;;;
;;;   success: (values result t) — result is CL int, double, :+inf,
;;;                                 :-inf, or :nan
;;;   failure: (values nil nil)
;;;
;;; Strategy:
;;;   1. Trim whitespace.
;;;   2. Handle "Infinity" / "-Infinity" as legacy alias before the
;;;      reader — spec-correct xs:double rejects them.
;;;   3. Everything else: run read-typed :xs-double :on-fail :empty.
;;;      Success → (values v t); reader's "empty" → (values nil nil).

;;; ------------------------------------------------------------------
;;; The fast path
;;;
;;; WHY IT EXISTS. Every string→number conversion in the engine funnels
;;; through PARSE-XNUM — fourteen call sites across eval (arithmetic,
;;; comparison, casts), fn (number, format-number, json), xsd (facet
;;; values) and xslt (sort keys, xsl:number). The general route below
;;; costs 286 ns per value: it trims (allocating), builds a LIST of
;;; token cons cells one per digit-run/dot/exponent, walks that list in
;;; a validator, and then parses the string a SECOND time to construct
;;; the value.
;;;
;;; That design is right and stays: one tokeniser serving xs:integer /
;;; xs:decimal / xs:double / xs:float, with accept-reject policy in the
;;; leaves, is why a lexer fix lands in one place. What follows is not
;;; a second opinion about what a number is — it is a shortcut for the
;;; shapes whose answer is not in doubt, and it DECLINES to everything
;;; below the moment it meets anything else.
;;;
;;; WHY THESE SHAPES. Measured 2026-08-19 over three corpora:
;;;
;;;   XT-Speedo (q11 excluded)  207,182 calls  95.1% plain decimal,
;;;                                            4.8% plain integer
;;;   xmark-q11 alone           786,360 calls  100% plain decimal
;;;   VOL04 outline (real)        5,192 calls  100% plain integer
;;;
;;; Zero exponents, zero INF/NaN, zero over-long values anywhere. The
;;; shape this handles is 99.9% of what actually arrives.
;;;
;;; WHY IT IS EXACT. With no dot the digits are accumulated into a
;;; fixnum and returned as an INTEGER — same as the general path, which
;;; is arbitrary-precision, so anything past 18 digits declines rather
;;; than risk the boundary. With a dot the digits form one integer
;;; significand N and a decimal exponent k, and the value is ONE
;;; division N / 10^k. Both operands are exactly representable (N < 2^53
;;; is enforced by the 15-digit cap, and 10^k is exact for k ≤ 22), and
;;; IEEE division is correctly rounded, so the quotient is the nearest
;;; double to the exact decimal — which is precisely what a correct
;;; parser must return. Anything wider declines.
;;;
;;; Whitespace is DETECTED during the scan rather than trimmed before
;;; it, so the clean case never allocates. (Saxon's StringToDouble does
;;; the same, for the same reason.)

(defconstant +fast-xnum-max-integer-digits+ 18
  "18 digits is 10^18-1, inside a 62-bit fixnum (~4.6·10^18). Past it,
   decline: the general path is arbitrary-precision and this must not
   differ from it at the boundary.")

(defconstant +fast-xnum-max-significand-digits+ 15
  "10^15 < 2^53, so the significand is exact as a double.")

(defun fast-parse-xnum (string)
  "(values value t) for the shapes named above, or (values nil nil)
   meaning DECLINED — not `invalid`. Every decline falls through to the
   general reader path, so this can never reject a number the engine
   used to accept; the worst it can do is fail to speed one up.

   That distinction is the whole safety argument, and it is why the
   guard suite asserts agreement rather than correctness in isolation."
  (declare (type string string) (optimize (speed 3) (safety 1)))
  (let ((n (length string))
        (i 0)
        (negative nil)
        (digits 0)
        (frac-digits 0)
        (dot nil)
        (value 0))
    (declare (type fixnum n i digits frac-digits) (type integer value))
    ;; leading whitespace
    (loop while (and (< i n)
                     (let ((c (char string i)))
                       (or (char= c #\Space) (char= c #\Tab)
                           (char= c #\Newline) (char= c #\Return))))
          do (incf i))
    ;; sign
    (when (< i n)
      (let ((c (char string i)))
        (cond ((char= c #\-) (setf negative t) (incf i))
              ((char= c #\+) (incf i)))))
    ;; digits, optionally one dot
    (loop while (< i n)
          do (let ((c (char string i)))
               (cond
                 ((char<= #\0 c #\9)
                  (setf value (+ (* value 10) (- (char-code c) 48)))
                  (incf digits)
                  (when dot (incf frac-digits))
                  ;; bail out early rather than build a bignum
                  (when (> digits +fast-xnum-max-integer-digits+)
                    (return-from fast-parse-xnum (values nil nil)))
                  (incf i))
                 ((char= c #\.)
                  (when dot (return-from fast-parse-xnum (values nil nil)))
                  (setf dot t)
                  (incf i))
                 (t (return)))))
    ;; trailing whitespace, and nothing else
    (loop while (and (< i n)
                     (let ((c (char string i)))
                       (or (char= c #\Space) (char= c #\Tab)
                           (char= c #\Newline) (char= c #\Return))))
          do (incf i))
    (cond
      ((/= i n) (values nil nil))            ; junk, exponent, INF, NaN …
      ((zerop digits) (values nil nil))      ; "", "-", ".", whitespace only
      ((not dot)
       (values (if negative (- value) value) t))
      ((> digits +fast-xnum-max-significand-digits+) (values nil nil))
      (t
       ;; xnum's own fast path (Clinger): one IEEE divide of two exact doubles
       (let ((d (cl-xml-vocabularies/xnum:decimal-to-float value (- frac-digits) 'double-float)))
         (values (if negative (- d) d) t))))))

(defun parse-xnum-via-reader (string)
  "Reader-routed replacement for xn:%parse-xnum-legacy. Preserves
   the legacy (values v t) / (values nil nil) contract while doing
   validation through the spec-correct xs:double reader.

   NO `Infinity' ALIAS. This used to accept the Java-style `Infinity' /
   `-Infinity' as INF, \"here rather than in the lexer so the lexer stays
   spec-faithful\" — inherited leniency with no caller that wanted it:
   XSD 1.1's xs:double lexical space is INF / +INF / -INF / NaN, and
   SPARQL's two callers already narrowed the alias AWAY by hand
   (%RDF-PRE-COERCE-VALUE-MODE, PARSE-XSD-NUMERIC-LEXICAL). Measured
   2026-09-24 against SaxonJ-HE 13.0, which answers FORG0001 / NaN /
   FOJS0006 where the alias made the engine answer INF: untypedAtomic
   arithmetic and aggregates, abs / floor, sort keys, xml-to-json, and
   XPath 1.0 compatibility's number()."
  ;; The shortcut, which declines to everything below. See above.
  (multiple-value-bind (value ok) (fast-parse-xnum string)
    (when ok (return-from parse-xnum-via-reader (values value t))))
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return)
                        string)))
    (multiple-value-bind (v c)
        (read-typed s :target :xs-double :on-fail :empty)
      (declare (ignore c))
      (if v (values v t) (values nil nil)))))

;; Install as the current implementation. Done at load time so any
;; code loaded afterward automatically uses the validated path.
;;
;; THIS IS THE ONLY WRITE to *parse-xnum-implementation* in the system,
;; and it needs to stay that way. xnum.lisp used to write it too, at
;; load time, so which implementation a process ended up with was
;; decided by which of the two files ASDF loaded last — and an ASDF
;; plan holding /xnum without /reader (/typed-math is one) left the
;; engine parsing Fullwidth and Devanagari digits as numbers. The
;; legacy default is now xn:parse-xnum's NIL fallback, so a re-load of
;; xnum.lisp no longer disturbs this install.
;;
;; REVERTING is (cl-xml-vocabularies/xnum:with-legacy-parse-xnum ...),
;; which unwinds — not a bare setf, which is the shape of the accident.
(cl-xml-vocabularies/xnum:install-parse-xnum-implementation
 #'parse-xnum-via-reader :reader)
