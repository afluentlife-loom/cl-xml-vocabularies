;;;; number.lisp — fn:number

(in-package #:cl-xml-vocabularies/fn)

(defun %number-of-string (s)
  "fn:number of the string S: S CAST to xs:double (F&O 3.1 §4.5.1), NaN
   where the cast fails.

   Read by the xs:double LEXER, not by XN:PARSE-XNUM: that shared reader
   accepts the Java-style `Infinity' / `-Infinity' as an alias, which the
   xs:double lexical space does not have — fn:number('Infinity') is NaN
   (SaxonJ-HE 13.0; XPath 1.0's number() had no such spelling either).
   And a NEGATIVE ZERO keeps its sign: both readers answer the integral
   `-0' as the integer 0, and fn:number('-0') is -0 (Saxon's answer, and
   the cast's). Both found by the Rust tier's arbitration, 2026-09-23;
   the shared reader, which has 22 callers, is left to its own arc. The
   lexer is called directly: /reader loads BEFORE this file, which /fn
   reaches through /types (it requires /reader). Until internal record of 2026-12-04 (decision
   1276) it was looked up at call time on the belief that /reader loaded
   after, with XN:PARSE-XNUM standing in when it was absent — a fallback no
   image of /fn could take."
  (let ((n (cl-xml-vocabularies/reader:read-typed s :target :xs-double :on-fail :empty)))
    (cond ((null n) xn:+nan+)
          ((and (numberp n) (zerop n)
                (eql (find-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) s)
                     #\-))
           -0.0d0)
          ;; an integral lexical form, rounded by xnum's own conversion (internal record of 2026-12-08)
          ((rationalp n) (xn:rational-to-float n 'double-float))
          (t n))))

(defun fn:|number| (&optional (x (focus-atomizable-default "number" t)))
  "fn:number($arg?) => xs:double
   Converts $arg to xs:double. Returns NaN if not convertible.
   0-arg form is fn:number(.) — context default in the signature
   per the focus-item-required convention (err:XPDY0002 when the
   focus is absent). Under 4.0 that default is FOCUS-ATOMIZABLE-DEFAULT's:
   spec:fn-40#func-number “fn:number” raises FOTY0014 for a map or a
   function item as the context value and atomizes an array (the tracked
   Error Conditions, internal record of 2026-11-23; XPTY0004 under the draft before,
   internal record of 2026-11-11). Under
   3.1 an array is atomized too (spec:fn-31#func-number “fn:number”:
   `fn:number() is equivalent to fn:number(.)'; internal record of 2026-11-12)."
  (let ((original x)
        (x (xt:unwrap x)))
    ;; A node (the 0-arg focus path bypasses the :numeric argument
    ;; convention) atomizes to its string value first (gap-35).
    (when (and x (cl-xml-vocabularies/dom:node-p x))
      (setf x (cl-xml-vocabularies/dom:string-value x)))
    (cond
      ((null x) xn:+nan+)
      ;; F&O 3.1 §4.5.1 @arg-is-any-atomic: $arg is xs:anyAtomicType?, so the argument is
      ;; ATOMIZED, and XPath 3.1 §2.4.2 makes atomizing a function item
      ;; or a map err:FOTY0013 — not NaN. The :numeric convention hands a
      ;; function item through untouched, so the refusal is asked here.
      ;; Until 2026-09-16 `number(local:f#1)' answered NaN (XSLT30TS
      ;; hof-056). An array atomizes to its members and is left to the
      ;; general rule above the door.
      ((or (xpath-function-item-p x) (functionp x))
       (error "err:FOTY0013 — fn:number: a function item has no typed value; it cannot be atomized"))
      ((xm:xdm-map-p x)
       (error "err:FOTY0013 — fn:number: a map has no typed value; it cannot be atomized"))
      ;; F&O 3.1 §4.5.1 @casts-to-double casts to xs:double, and xs:anyURI is NOT in the cast
      ;; lattice — so fn:number(xs:anyURI("1")) is NaN, not 1. It has
      ;; to be asked BEFORE the unwrap: an anyURI unwraps to a plain
      ;; string, at which point it looks exactly like a value that IS
      ;; castable, and the answer becomes 1.
      ((and (xt:typed-value-p original) (eq (xt:tv-type original) :ANYURI))
       xn:+nan+)
      ;; Booleans cast to 1 and 0. They fell through to the `(t NaN)`
      ;; arm, so fn:number(true()) was NaN.
      ((eq x :true) 1.0d0)
      ((eq x :false) 0.0d0)
      ((xn:nan-p x) xn:+nan+)
      ((xn:infinite-p x) x)
      ((numberp x) (xn:promote-to-float x 'double-float)) ; the engine rounds (internal record of 2026-12-08)
      ((stringp x) (%number-of-string x))
      (t xn:+nan+))))

;;; ── fn:random-number-generator (F&O 3.1 §4.9.1) ────────────────────
;;;
;;; A generator is a pure function of a 64-bit STATE, SplitMix64's: the
;;; state advances by a fixed odd increment and each step's output is a
;;; mix of the advanced state. So `next' is the generator of the advanced
;;; state, and calling the function twice with one seed gives one sequence
;;; — `Both forms of the function are ·deterministic·'.

(defun %splitmix-step (state)
  "(values NEXT-STATE OUTPUT), both 64-bit: SplitMix64's increment, then
its finaliser over the new state."
  (let* ((s (ldb (byte 64 0) (+ state #x9E3779B97F4A7C15)))
         (z (ldb (byte 64 0) (* (logxor s (ash s -30)) #xBF58476D1CE4E5B9)))
         (z (ldb (byte 64 0) (* (logxor z (ash z -27)) #x94D049BB133111EB))))
    (values s (logxor z (ash z -31)))))

(defun %rng-seed-form (seed)
  "The string %RNG-SEED-STATE hashes for SEED, or NIL for an integer (its own
state): a function of the seed's VALUE, whoever calls and however their
printer is set (spec:fn-40#func-random-number-generator
“fn:random-number-generator”: `Both forms of the function are deterministic:
calling the function twice with the same arguments, within a single execution
scope, produces the same results'). By the value SEED unwraps to:
  - a duration: its type and canonical lexical form, #<xs:DAYTIMEDURATION
    \"P1DT2H\"> (YEARMONTHDURATION, DURATION). Until internal record of 2026-11-09 it was the
    object's identity, #<…XPATH-DURATION {…}>, so one value made a new
    generator at each evaluation;
  - a non-whole decimal: the ratio in lowest terms, 3/2. A literal arrives
    as that ratio, a cast or arithmetic as a box that printed #<xs:DECIMAL
    1.5>: two generators for one value until internal record of 2026-11-09;
  - anything else: PRIN1 of SEED as it arrives, the string hashed before
    internal record of 2026-11-09, kept bit for bit.
The printer variables are bound to a fresh image's values (*PRINT-PRETTY* T,
no right margin, CL-USER, single-float reads, the initial pprint table): a
caller's own bindings moved a double's d0, a date's line breaks and package
prefixes, and the state with them. The Rust port's cl_seed_form reproduces
these strings."
  (let ((u (xt:unwrap seed)))
    (unless (integerp u)
      (let ((*print-array* t) (*print-base* 10) (*print-case* :upcase)
            (*print-circle* nil) (*print-escape* t) (*print-gensym* t)
            (*print-length* nil) (*print-level* nil) (*print-lines* nil)
            (*print-miser-width* nil) (*print-pretty* t) (*print-radix* nil)
            (*print-readably* nil) (*print-right-margin* nil)
            (*print-pprint-dispatch* (load-time-value (copy-pprint-dispatch nil) t))
            (*package* (find-package "COMMON-LISP-USER"))
            (*read-default-float-format* 'single-float))
        (typecase u
          (cl-xml-vocabularies/datetime:xpath-duration
           (format nil "#<xs:~a ~s>"
                   (typecase u
                     (cl-xml-vocabularies/datetime:xpath-year-month-duration "YEARMONTHDURATION")
                     (cl-xml-vocabularies/datetime:xpath-day-time-duration "DAYTIMEDURATION")
                     (t "DURATION"))
                   (cl-xml-vocabularies/datetime:duration-to-string u)))
          (ratio (prin1-to-string u))
          (t (prin1-to-string seed)))))))

(defun %rng-seed-state (seed)
  "A 64-bit state for SEED: an integer is its own (mod 2^64); any other
atomic value, FNV-1a over %RNG-SEED-FORM's string — `it may be an atomic value
of any type', and which state a value maps to is implementation-dependent;
that equal values map to one state is not."
  (let ((form (%rng-seed-form seed)))
    (if (null form)
        (ldb (byte 64 0) (xt:unwrap seed))
        (let ((h #xCBF29CE484222325))
          (loop for c across form
                do (setf h (ldb (byte 64 0) (* (logxor h (char-code c)) #x100000001B3))))
          h))))

(defun %rng-permute (state items)
  "ITEMS in an order drawn from STATE: Fisher-Yates, one SplitMix64 step
per swap. The same state permutes the same sequence the same way. Its
result asked for first (internal record of 2026-11-22; the port's permute, a function item and
no named builtin, so it asks here and not at the call door)."
  (cl-xml-vocabularies/dom:meter-ask (* 16 (length items)) "permute")
  (let ((v (coerce items 'vector)))
    (loop for i from (1- (length v)) downto 1
          do (multiple-value-bind (next out) (%splitmix-step state)
               (setf state next)
               (rotatef (aref v i) (aref v (mod out (1+ i))))))
    (coerce v 'list)))

(defparameter +rng-item*+ '(:seq-type (:kind-test :item) :*)
  "item()*, as a function item's parameter and return type.")

(defparameter +rng-map-type+
  '(:seq-type (:map-test (:atomic-type (:uri "http://www.w3.org/2001/XMLSchema") "string")
                         (:seq-type (:kind-test :item))))
  "map(xs:string, item()), the type `next' returns.")

(defun %rng-number (out)
  "The xs:double in [0, 1) a SplitMix64 output OUT gives: its top 53 bits,
scaled."
  (* (ash out -11) (scale-float 1d0 -53)))

(defun %rng-take (state count)
  "COUNT numbers from the generator for STATE: its own number, then each
following generator's (spec:fn-40#random-number-generator-record “Record fn:random-number-generator-record”, `take': `The first number is the
value of the number entry, and every further number is the number entry of
the random number generator obtained by calling the next function of the
generator that delivered the previous number')."
  (loop repeat count
        collect (multiple-value-bind (advanced out) (%splitmix-step state)
                  (setf state advanced)
                  (%rng-number out))))

(defun %rng-map (state)
  "The generator for STATE: the map of \"number\", \"next\" and \"permute\",
built through the XDM map protocol like every other map — and, under 4.0,
\"take\" (spec:fn-40#random-number-generator-record “Record fn:random-number-generator-record”, draft of 13 October 2026: `A take function has
been added to the result record', Issue 2919), which the built-in result
door (EVAL::BUILTIN-RESULT-DOOR) found missing when it coerced the result
to fn:random-number-generator-record. 3.1's record has three entries and no
more (appendix E entry 25), so 3.1 gets three."
  (multiple-value-bind (advanced out) (%splitmix-step state)
    (xm:map-from-pairs
     (list* (cons "number" (%rng-number out))
           (cons "next"
                 (make-xpath-function-item :arity 0 :param-types nil :return-type +rng-map-type+
                                           :body (lambda () (%rng-map advanced))))
           (cons "permute"
                 (make-xpath-function-item :arity 1 :param-types (list +rng-item*+)
                                           :return-type +rng-item*+
                                           ;; AS-XPATH-SEQUENCE, not LISTP: `1 to 100'
                                           ;; arrives as a range object, which LISTP
                                           ;; took for one item and returned unmoved
                                           :body (lambda (seq)
                                                   (%rng-permute advanced (as-xpath-sequence seq)))))
           (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                (list (cons "take"
                            (make-xpath-function-item
                             :arity 1
                             :param-types (list '(:seq-type (:atomic-type (:uri "http://www.w3.org/2001/XMLSchema") "nonNegativeInteger")))
                             :return-type '(:seq-type (:atomic-type (:uri "http://www.w3.org/2001/XMLSchema") "double") :*)
                             ;; this generator's state: its own number first.
                             ;; $count converted to xs:nonNegativeInteger here:
                             ;; the item declares the field's type, so function
                             ;; coercion leaves it unwrapped (internal record of 2026-11-08)
                             :body (lambda (count)
                                     (%rng-take state
                                                (xt:unwrap (first (record-field-arguments
                                                                   "random-number-generator-record" "take"
                                                                   (list count))))))))))))))

(defun fn:|random-number-generator| (&optional (seed nil seed-p))
  "fn:random-number-generator($seed as xs:anyAtomicType?) as map(xs:string,
   item()) — F&O 3.1 §4.9.1. \"number\" is an xs:double in [0, 1): the top
   53 bits of a SplitMix64 output, scaled. \"next\" is the generator of the
   advanced state; \"permute\" a Fisher-Yates shuffle from it. No extra
   entries (appendix E entry 25: :FO31-RANDOM-NUMBER-GENERATOR-ENTRIES).

   With no seed, or an empty one — `equivalent to calling the
   single-argument form of the function with an implementation-dependent
   seed' — the seed is fn:current-dateTime(), which is fixed for an
   execution scope: so the function stays deterministic within one, and
   `likely to be different from one execution scope to another', as the
   Notes recommend (and suggest this very seed for)."
  (declare (ignore seed-p))
  ;; An xs:untypedAtomic seed is the generator of its string: the two are
  ;; equal values (eq compares them as strings), and equal values map to one
  ;; state. The call door hands the untypedAtomic itself since internal record of 2026-11-09 S2
  ;; ($seed is xs:anyAtomicType?, which keeps it); the :ATOMIC convention cast
  ;; it to the string before, and the states the ports reproduce are those.
  (%rng-map (%rng-seed-state (cond ((null seed) (funcall 'fn:|current-dateTime|))
                                   ((and (xt:typed-value-p seed)
                                         (eq (xt:tv-type seed) :untypedatomic))
                                    (xt:tv-value seed))
                                   (t seed)))))
