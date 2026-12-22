;;;; sequences.lisp — XPath sequence functions.
;;;;
;;;; Most fn: sequence functions are thin wrappers around the
;;;; sequence protocol generics. The protocol handles dispatch
;;;; over lists, vectors, pipes, and future backing types.

(in-package #:cl-xml-vocabularies/fn)

;;; --- XPath sequence coercion ---
;;; In XPath, a single atomic value IS a sequence of one item.
;;; Strings and numbers are atoms, not sequences.

(defun as-xpath-sequence (x)
  "Coerce X to an XPath sequence (flat list).
   Ranges are materialized. Nested ranges within lists are flattened.
   Atomic values become 1-element lists.
   Note: XPath 3.1 arrays (CL vectors) are opaque items here — a single
   array is one item. Use ATOMIZE-TO-SEQUENCE in functions whose declared
   parameter type is xs:anyAtomicType* (sum/avg/min/max/etc.) to expand
   arrays into their flattened member sequence per 3.1 atomization rules."
  (cond ((null x) nil)
        ((consp x)
         ;; Flatten any ranges within the list
         (if (some #'seq:xpath-range-p x)
             (mapcan (lambda (item)
                       (if (seq:xpath-range-p item)
                           (seq:materialize item)
                           (list item)))
                     x)
             x))
        ;; a range or a lazy sequence (SEQ:SEQUENCE-CARRIER-P)
        ((seq:sequence-carrier-p x) (seq:materialize x))
        ;; Everything else is ONE item — a string, and an ARRAY too, which
        ;; the engine holds as a non-string vector: XDM 3.1 §2.8.3 Array
        ;; Items, `An array item is a value that represents an array.'
        ;; Until 2026-10-08 a vector was returned AS the sequence, so every
        ;; item()* function below read an array as its members:
        ;; fn:head([1,2,3]) was 1, count(fn:tail([1,2,3])) 1,
        ;; fn:reverse([1,2,3]) the members reversed (gap report lead L5).
        ;; F&O 3.1 §14.1.3 fn:head: `fn:head([1,2,3]) returns [1,2,3]'. A
        ;; parameter typed xs:anyAtomicType* is atomized — the array
        ;; flattened — by the function conversion rules before it gets here.
        (t (list x))))

(defun atomize-to-sequence (x)
  "Atomize X to a flat XPath sequence per XPath 3.1 atomization rules.
   XPath 3.1 arrays (CL vectors) are flattened recursively: their members
   are atomized and concatenated. Use this for aggregate functions whose
   declared parameter type is xs:anyAtomicType* (fn:sum, fn:avg, fn:min,
   fn:max, etc.) so `sum([1,2,3])` is 6 not a type error.
   Non-array values behave as in AS-XPATH-SEQUENCE."
  (labels ((expand (item)
             (cond ((and (vectorp item) (not (stringp item)))
                    (loop for m across item nconc (expand m)))
                   ((seq:xpath-range-p item) (seq:materialize item))
                   (t (list item)))))
    (cond ((null x) nil)
          ((consp x) (mapcan #'expand x))
          (t (expand x)))))

;;; --- Direct protocol delegations ---

(defun fn:|empty| (seq)
  "fn:empty($arg as item()*) => xs:boolean"
  (xt:xpath-bool
    (if (seq:xpath-range-p seq) (seq:empty seq)
        (null (as-xpath-sequence seq)))))

(defun fn:|exists| (seq)
  "fn:exists($arg as item()*) => xs:boolean"
  (xt:xpath-bool
    (if (seq:xpath-range-p seq) (not (seq:empty seq))
        (not (null (as-xpath-sequence seq))))))

(defun fn:|head| (seq)
  "fn:head($arg as item()*) => item()?"
  (if (seq:xpath-range-p seq) (unless (seq:empty seq) (seq:head seq))
      (let ((s (as-xpath-sequence seq)))
        (if (null s) nil (seq:head s)))))

(defun unwrap-single-range (x)
  "If X is a single-element range, return its value. Otherwise return X."
  (if (and (seq:xpath-range-p x) (= 1 (seq:count x)))
      (seq:head x)
      x))

(defun fn:|tail| (seq)
  "fn:tail($arg as item()*) => item()*"
  (unwrap-single-range
    (if (seq:xpath-range-p seq) (seq:tail seq)
        (let ((s (as-xpath-sequence seq)))
          (if (null s) nil (seq:tail s))))))

(defun fn:|count| (seq)
  "fn:count($arg as item()*) => xs:integer.
   Per XPath 3.1 $arg has type item()*, so atomization does NOT apply —
   an array is a single item (not its length), unlike fn:sum/min/max/avg."
  (cond ((null seq) 0)
        ((seq:range-carrier-p seq) (seq:count seq))
        ;; Bare array or map is one item — and so is a string
        ;; (string-safe: the vectorp branch gives the same answer
        ;; for strings, made explicit by the boundary lint).
        ((stringp seq) 1)
        ((vectorp seq) 1)
        ((xm:xdm-map-p seq) 1)
        ((listp seq) (length seq))
        ;; Single atomic value
        (t 1)))

(defun fn:|reverse| (seq)
  "fn:reverse($arg as item()*) => item()*"
  (if (seq:range-carrier-p seq) (seq:reverse seq)
      (seq:reverse (as-xpath-sequence seq))))

(defun gregorian-value-p (x)
  "Is X one of the five Gregorian types (gYear, gYearMonth, gMonth,
   gMonthDay, gDay) — the values compared by starting instant?"
  (typep x '(or cl-xml-vocabularies/datetime:xpath-gyear
                cl-xml-vocabularies/datetime:xpath-gyearmonth
                cl-xml-vocabularies/datetime:xpath-gmonth
                cl-xml-vocabularies/datetime:xpath-gmonthday
                cl-xml-vocabularies/datetime:xpath-gday)))

(defun %binary-pair-p (a b)
  "Are A and B two binary values the binary arms compare? Two xs:hexBinary
   or two xs:base64Binary always; one of each only under a 4.0 host —
   XPath 4.0's value-comparison summary: `In 4.0, xs:hexBinary and
   xs:base64Binary values are mutually comparable: they are equal if they
   represent the same sequence of octets' (and F&O 4.0's atomic-equal and
   deep-equal summaries say the same). A 3.1 host keeps them apart, the
   pair falling to the B.2 refusal (afl-fl C5, 2026-10-12)."
  (let ((ha (xt:hex-binary-p a)) (hb (xt:hex-binary-p b))
        (ba (xt:base64-binary-p a)) (bb (xt:base64-binary-p b)))
    (or (and ha hb) (and ba bb)
        (and (or ha ba) (or hb bb)
             (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))))

(defun xpath-special-eq (a b)
  "The g-family/binary/QName equality arm, extracted from
   XPATH-VALUE-COMPARE (src/eval/eval.lisp) into the one package both
   it and XPATH-VALUES-EQUAL can reach (item 4 of
   design_declared_domain_tables.md, 2026-08-24 -- EVAL already
   depends on FN, so this is the shared home rather than a new one).

   Returns (values ANSWER T) when A and B are a family this arm
   covers, (values NIL NIL) otherwise -- the second value distinguishes
   equal-family-but-unequal-value from not-this-arms-business, which
   a bare boolean cannot.

   Built because XPATH-VALUES-EQUAL (used by fn:index-of and
   fn:distinct-values) had its OWN hand-rolled equality cond that
   never got this arm: measured against the real eq operator across
   all 18 comparable families, xs:gYear, xs:gYearMonth, xs:gMonthDay
   and xs:QName each answered FALSE for SELF-equality -- the identical
   gap-31 shape XPATH-VALUE-COMPARE was built to close, in a second,
   independent implementation that drifted from the fix."
  (cond
    ;; The five Gregorian types: one arm, F&O 3.1 §9.4.10-§9.4.14 — equal
    ;; iff the STARTING INSTANTS are, a timezone-less value placed under the
    ;; implicit timezone (DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ over
    ;; DT:GREGORIAN-STARTING-SECONDS). Until 2026-10-08 these were five arms
    ;; comparing lexical forms or timezone slots, so `--12-25-14:00' and
    ;; `--12-26+10:00' (one instant) were unequal and `2015Z' and `2015'
    ;; under an implicit Z were too.
    ((and (gregorian-value-p a) (gregorian-value-p b))
     (values (and (eq (type-of a) (type-of b))
                  (= (datetime-to-seconds-with-implicit-tz a)
                     (datetime-to-seconds-with-implicit-tz b)))
             (eq (type-of a) (type-of b))))
    ;; same-type binary always, mixed under 4.0 (%BINARY-PAIR-P)
    ((%binary-pair-p a b)
     (values (equalp (xt:binary-octets a) (xt:binary-octets b)) t))
    ((and (xpath-qname-p a) (xpath-qname-p b))
     (values (and (equal (xpath-qname-namespace a) (xpath-qname-namespace b))
                 (equal (xpath-qname-local-name a) (xpath-qname-local-name b)))
             t))
    (t (values nil nil))))

(defun binary-octets-less-p (a-octets b-octets)
  "Octet-sequence order per F&O op:hexBinary-less-than /
   op:base64Binary-less-than (XPath 3.1's one ordering rule for the
   binary types -- XPATH-SPECIAL-EQ above already covers eq/ne for
   the same two types via the same XT:BINARY-OCTETS accessor).
   Compare octet by octet; where one is a proper prefix of the other,
   the shorter one is less."
  (let ((len (min (length a-octets) (length b-octets))))
    (dotimes (i len)
      (let ((av (aref a-octets i)) (bv (aref b-octets i)))
        (cond ((< av bv) (return-from binary-octets-less-p t))
              ((> av bv) (return-from binary-octets-less-p nil)))))
    (< (length a-octets) (length b-octets))))

(defun binary-op-order (op a-octets b-octets)
  (ecase op
    (:lt (binary-octets-less-p a-octets b-octets))
    (:gt (binary-octets-less-p b-octets a-octets))
    (:le (not (binary-octets-less-p b-octets a-octets)))
    (:ge (not (binary-octets-less-p a-octets b-octets)))))

(defun xpath-special-order (op a b)
  "The binary-type ordering arm, mirroring XPATH-SPECIAL-EQ's family
   split but for order comparisons (OP one of :lt :le :gt :ge).
   g-family and xs:QName have NO order in XPath 3.1 (appendix B.2)
   and are not handled here -- callers keep refusing those with
   XPTY0004 when this returns unmatched.

   Returns (values ANSWER T) when A and B are both xs:hexBinary or
   both xs:base64Binary; (values NIL NIL) otherwise, including a
   hexBinary-vs-base64Binary pair, which F&O also leaves unordered."
  (cond
    ;; same-type binary always, mixed under 4.0 (%BINARY-PAIR-P)
    ((%binary-pair-p a b)
     (values (binary-op-order op (xt:binary-octets a) (xt:binary-octets b)) t))
    (t (values nil nil))))

(defun xpath-values-equal-for-distinct (a b)
  "XPath equality for distinct-values. Like xpath-values-equal but
   NaN equals NaN (spec: NaN values are considered equal to each other)."
  (cond ((and (xn:nan-p a) (xn:nan-p b)) t)
        (t (xpath-values-equal a b))))

(defun %distinct-key-mix (&rest parts)
  "PARTS — a keyword or type naming a family, then the values that decide
   equality within it — as one non-negative fixnum, each part's SXHASH (a
   non-string vector's elements one by one) folded in and the result's bits
   mixed by MurmurHash3's 64-bit finaliser, so keys that differ only in
   their high bits still land in different buckets of an EQUAL table
   (DISTINCT-VALUE-MEETING-KEYS). Equal parts give one key; two keys that
   collide only make a bucket coarser, which the equality then decides."
  (flet ((fold (h x)
           (let ((h (ldb (byte 64 0) (+ (* h 31) x))))
             (setf h (ldb (byte 64 0) (* (logxor h (ash h -33)) #xff51afd7ed558ccd)))
             (setf h (ldb (byte 64 0) (* (logxor h (ash h -33)) #xc4ceb9fe1a85ec53)))
             (logxor h (ash h -33)))))
    (let ((h 0))
      (dolist (p parts)
        (if (and (vectorp p) (not (stringp p)))
            (loop for x across p do (setf h (fold h (sxhash x))))
            (setf h (fold h (sxhash p)))))
      (ldb (byte 61 0) h))))

(defun distinct-value-meeting-keys (item)
  "The hash keys under which ITEM can meet an item it is equal to by
   XPATH-VALUES-EQUAL-FOR-DISTINCT under the collation in force — a
   PARTITION, never a second equality: two equal items always share at
   least one key, and MAP-DISTINCT-VALUE-CLASSES still asks the equality
   of every candidate a key finds. A key coarser than the equality only
   costs a comparison; a key finer than it would lose a duplicate.

   - NaN: :NAN, the one class spec:fn-40#func-distinct-values “fn:distinct-values” names
     (`NaN is treated as equal to NaN').
   - A number: up to TWO keys, the exact values of its double and its
     single rounding (-0 is 0). The equality promotes a pair to the wider of their types
     (CK:COMPARE-OPERANDS), so 0.1 meets xs:double 0.1 at the double and
     meets xs:float 0.1 at the single, while the two floats meet nowhere:
     no one rounding is coarse enough for all three pairs. A magnitude past
     a rounding's range keys :BIG there — unless its rounding there IS an
     infinity, when it keys :+INF / :-INF, as the infinity itself does at
     both: B.1 casts a decimal to the infinity's type, so 10^39 is equal
     to xs:float('INF') and must meet it (internal record of 2026-12-15).
   - A string (xs:untypedAtomic and xs:anyURI unwrap to one: `compared as
     if they were of type xs:string'): its COLLATION-KEY-STRING, whose
     equality is the collation's (F&O 3.1 §5.3.8's contract).
   - A dateTime, date or time: its type and its instant as INSTANT-EQUAL-P
     reads it, under the implicit timezone; a Gregorian value its type and its starting instant under
     the implicit timezone (XPATH-SPECIAL-EQ's); a duration its months and
     seconds whatever its subtype (DURATION-EQUAL-P: equal across them); a
     QName its expanded name; a binary its octets (one key space, the
     coarser of 3.1's and 4.0's).
   - Anything else: itself when it is a keyword (xs:boolean), else :OTHER,
     compared pairwise.
   Every key but a string and a keyword is MIXED into a fixnum
   (%DISTINCT-KEY-MIX): SBCL's EQUAL table over the exact values of doubles
   such as i/7 put 20,000 of them in a few buckets (405 ms where the mixed
   keys take 3.3; internal record of 2026-11-23 S1).
   Added 2026-10-16 (afl-el EL1): fn:distinct-values and fn:duplicate-values
   compared every item with every earlier one, so 50,000 values never
   finished; the temporal, duration, QName and binary keys and the mixing
   2026-11-23 (internal record of 2026-11-23, decision of 2026-11-22: 20,000 dateTimes took 22 s)."
  (let ((v (xt:unwrap item)))
    (flet ((rounded (x type limit)
             ;; P: a rational as B.1 casts it to TYPE — rounded by the engine
             ;; (XN:PROMOTE-TO-FLOAT, decision of 2026-12-08), never the host's COERCE:
             ;; SBCL before 2.6.2 rounds a ratio wrongly (#2139007), so the
             ;; decimal 1.00000005960464477539062500001 keyed 1.0 at single
             ;; precision there and left xs:float('1.0000001') it is eq to
             ;; (internal record of 2026-12-13). Anything else, a float or an infinity keyword, as
             ;; it is. So past this point P is a keyword or a float, never a
             ;; rational, and the float tests need no FLOATP guard.
             (let ((p (if (rationalp x) (xn:promote-to-float x type) x)))
               (cond
                 ;; :+INF / :-INF — an infinity item, or a rational whose
                 ;; promotion to TYPE IS that infinity: it meets one of TYPE
                 ;; (B.1 casts it), so it keys as the infinity does, never
                 ;; :BIG (internal record of 2026-12-15: 10^39 keyed :BIG and xs:float('INF')
                 ;; :+INF, keys finer than the equality)
                 ((keywordp p) p)
                 ((host:float-nan-p p) :nan)
                 ((host:float-infinity-p p) (if (plusp p) :+inf :-inf))
                 ((>= (abs x) limit) :big)
                 ;; the rounding's exact value, -0 being 0
                 ((rationalp x) (rational p))
                 (t (rational (xn:promote-to-float x type)))))))
      (cond ((xn:nan-p v) '(:nan))
            ;; an infinity is a number here, keyed under :NUMBER as the
            ;; rationals that promote to it are (internal record of 2026-12-15)
            ((cl-xml-vocabularies/coercion-kernel:numeric-value-p v)
             (remove-duplicates
              (list (%distinct-key-mix :number (rounded v 'double-float most-positive-double-float))
                    (%distinct-key-mix :number (rounded v 'single-float most-positive-single-float)))))
            ((stringp v) (list (cl-xml-vocabularies/collation:collation-key-string v)))
            ((keywordp v) (list v))
            ((gregorian-value-p v)
             (list (%distinct-key-mix (type-of v) (rational (datetime-to-seconds-with-implicit-tz v)))))
            ((typep v '(or cl-xml-vocabularies/datetime:xpath-datetime
                           cl-xml-vocabularies/datetime:xpath-date
                           cl-xml-vocabularies/datetime:xpath-time))
             (list (%distinct-key-mix (type-of v)
                                      (rational (datetime-to-seconds-with-implicit-tz v)))))
            ((typep v 'cl-xml-vocabularies/datetime:xpath-duration)
             (list (%distinct-key-mix :duration
                                      (cl-xml-vocabularies/datetime:duration-total-months v)
                                      (rational (cl-xml-vocabularies/datetime:duration-total-seconds v)))))
            ((xpath-qname-p v)
             (list (%distinct-key-mix :qname (xpath-qname-namespace v) (xpath-qname-local-name v))))
            ((or (xt:hex-binary-p v) (xt:base64-binary-p v))
             (list (%distinct-key-mix :binary (xt:binary-octets v))))
            (t '(:other))))))

(defun map-distinct-value-classes (function items)
  "Call FUNCTION on each item of ITEMS, in order, with the item and how many
   EARLIER items of its class there are — the one walk behind
   fn:distinct-values (keep the item at 0: spec:fn-40#func-distinct-values “fn:distinct-values”'s formal
   equivalent, `empty(filter(subsequence($values, 1, $pos - 1), …))') and
   fn:duplicate-values (keep it at 1: spec:fn-40#func-duplicate-values “fn:duplicate-values”'s `contextually equal
   to exactly one item appearing earlier'). Equality is
   XPATH-VALUES-EQUAL-FOR-DISTINCT under the collation the caller bound;
   each class is represented by its first item.

   The representatives are an alist while they are few and are indexed by
   DISTINCT-VALUE-MEETING-KEYS once there are more than eight, so the walk
   is linear in ITEMS for the keyed kinds and a short call conses no hash
   table. Added 2026-10-16 (afl-el EL1), replacing REMOVE-DUPLICATES and an
   alist scan, each quadratic."
  (let ((reps '())                      ; (representative . count), newest first
        (nreps 0)
        (index nil))
    (labels ((index-rep (cell)
               (dolist (k (distinct-value-meeting-keys (car cell)))
                 (push cell (gethash k index))))
             (candidates (item)
               (if index
                   (loop for k in (distinct-value-meeting-keys item)
                         append (gethash k index))
                   reps)))
      (dolist (item items)
        (let ((cell (find item (candidates item) :key #'car
                                                 :test #'xpath-values-equal-for-distinct)))
          (cond (cell (funcall function item (cdr cell)) (incf (cdr cell)))
                (t (funcall function item 0)
                   (setf cell (cons item 1))
                   (push cell reps)
                   (incf nreps)
                   (cond (index (index-rep cell))
                         ((> nreps 8)
                          (setf index (make-hash-table :test #'equal))
                          (mapc #'index-rep (reverse reps)))))))))))

(defun require-supported-collation (collation)
  "F&O 3.1 §5.3.5 @choosing-a-collation Choosing a collation, verbatim:

     \"If the function specifies an explicit collation, CollationA
      (e.g., if the optional collation argument is specified in a call
      of the fn:compare function), then: If CollationA is supported by
      the implementation, then CollationA is used. Otherwise, a dynamic
      error is raised [err:FOCH0002].\"

   PARSE-COLLATION-URI already IS that judgment — it resolves the URI,
   applies F&O 3.1 §5.3.4's fallback rule, and signals FOCH0002 when the
   collation cannot be provided at all. NIL (no collation argument)
   passes through as the codepoint default.

   THIS EXISTS BECAUSE FOUR DOORS NEVER ASKED. Measured 2026-08-31
   across all fifteen F&O functions whose signature declares
   $collation — enumerated from the specification's own `proto`
   elements, not from a name list — TEN already refused an unsupported
   URI and four carried `(declare (ignore collation))` in so many
   words: fn:distinct-values, fn:index-of, fn:max and fn:min. Those
   four are exactly the four families the ten QT3 FOCH0002 cases are
   drawn from. (The fifteenth, fn:collation-key, is not implemented at
   all — a different gap, logged rather than papered over here.)

   ▶ VALIDATION IS NOT USE, and the difference is measured. Saxon HE
   12.9 also USES the collation in these four:
   `fn:distinct-values(('A','a'), <html-ascii-case-insensitive>)`
   answers one value there and two here, and fn:max/fn:min/fn:index-of
   differ the same way. This function closes the REFUSAL that F&O
   §5.3.5 @requires-supported-collation requires; making the four honour a SUPPORTED non-codepoint
   collation is a separate defect, declared rather than silently
   left — see docs/census-targets/unsupported-collation-foch0002.md."
  (cl-xml-vocabularies/collation:parse-collation-uri collation)
  (values))

(defun fn:|distinct-values| (seq &optional collation)
  "fn:distinct-values($arg as xs:anyAtomicType*, $collation?) => xs:anyAtomicType*

   The collation is USED, not merely validated (Arc 2 of the collation
   census, 2026-09-02): CALL-WITH-COLLATION binds the explicit one, or
   leaves the static context's default in force, and
   XPATH-VALUES-EQUAL's string arm compares under whichever is bound.
   The walk is MAP-DISTINCT-VALUE-CLASSES, shared with fn:duplicate-values
   (2026-10-16: it was REMOVE-DUPLICATES, quadratic, until then)."
  (cl-xml-vocabularies/collation:call-with-collation collation
    (lambda ()
      (let ((out '()))
        (map-distinct-value-classes (lambda (item earlier)
                                      (when (zerop earlier) (push item out)))
                                    (as-xpath-sequence seq))
        (nreverse out)))))

(defun instant-pair-p (a b)
  "Are A and B (unwrapped) two xs:dateTime, two xs:date or two xs:time
   values: a pair INSTANT-EQUAL-P and INSTANT-LESS-P compare?"
  (flet ((both (type) (and (typep a type) (typep b type))))
    (or (both 'cl-xml-vocabularies/datetime:xpath-datetime)
        (both 'cl-xml-vocabularies/datetime:xpath-date)
        (both 'cl-xml-vocabularies/datetime:xpath-time))))

(defun xpath-values-equal (a b)
  "XPath value equality for index-of, distinct-values, etc.
   NaN never equals anything including itself."
  (let ((a (xt:unwrap a)) (b (xt:unwrap b))
        (a-item a) (b-item b))
    (multiple-value-bind (special matched) (xpath-special-eq a b)
      (cond
        (matched special)
        ((or (xn:nan-p a) (xn:nan-p b)) nil)
        ;; `eq` semantics for the pair, B.2 by the kernel's table
        ;; (CK:PROMOTE-OPERANDS). The arms this replaced (2026-09-10)
        ;; coerced the OTHER operand DOWN to single-float whenever one
        ;; side was a float, so index-of((xs:float(0.1)), xs:double(0.1))
        ;; found a match and distinct-values counted the pair once,
        ;; while `xs:float(0.1) eq xs:double(0.1)` beside them answered
        ;; false — B.1 promotes the float UP to double, and at double
        ;; precision the two values differ. An infinity is a number here
        ;; and the ITEMS go to the kernel, so a decimal past the range
        ;; equals the infinity of the type it meets (CK:NUMERIC-EQUAL-P;
        ;; internal record of 2026-12-15: NUMBERP sent :+INF to EQUAL, and unwrapping read a
        ;; float INF as a double one).
        ((cl-xml-vocabularies/coercion-kernel:numeric-pair-p a b)
         (cl-xml-vocabularies/coercion-kernel:numeric-equal-p a-item b-item))
          ;; Strings: under the collation in force (XPath 3.1 §2.1.1's
          ;; default, or the explicit $collation CALL-WITH-COLLATION
          ;; bound). Codepoint is STRING=, unchanged.
          ((and (stringp a) (stringp b))
           (cl-xml-vocabularies/collation:collation-equal-p a b))
          ;; dateTime, date, time: eq's instant, the implicit timezone
          ;; placing a value without one (INSTANT-EQUAL-P)
          ((instant-pair-p a b) (instant-equal-p a b))
          ;; Duration
          ((and (typep a 'cl-xml-vocabularies/datetime:xpath-duration)
                (typep b 'cl-xml-vocabularies/datetime:xpath-duration))
           (cl-xml-vocabularies/datetime:duration-equal-p a b))
          ;; gDay/gMonth/gYear/gYearMonth/gMonthDay/QName/binary are
          ;; ALL handled by XPATH-SPECIAL-EQ at the top of this
          ;; function now (review of item 4, 2026-08-24) -- these arms
          ;; were dead the moment that consult was added and are
          ;; deleted rather than left as an unreachable second home.
          ((and (xn:xnum-p a) (xn:xnum-p b)) (xn:xnum= a b))
          (t (equal a b))))))

(defun fn:|index-of| (seq search &optional collation)
  "fn:index-of($seq, $search, $collation?) => xs:integer*
   Uses eq semantics: incompatible types (e.g. number vs string) never match.

   spec:fn-40#func-index-of “fn:index-of”'s change note (afl-fl C5, 2026-10-12): `the
   index-of function now defines equality to mean contextually equal. This
   has the implication that NaN is now considered equal to NaN' — under a 4.0
   host the comparison is fn:distinct-values' (XPATH-VALUES-EQUAL-FOR-
   DISTINCT, NaN equal to NaN); a 3.1 host keeps eq, where NaN equals
   nothing."
  (let ((equal-p (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                     #'xpath-values-equal-for-distinct
                     #'xpath-values-equal)))
    (cl-xml-vocabularies/collation:call-with-collation collation
      (lambda ()
        (let ((s (as-xpath-sequence seq)))
          (loop for item in s
                for i from 1
                when (funcall equal-p item search)
                  collect i))))))

(defun fn:|insert-before| (seq pos item)
  "fn:insert-before($target, $position as xs:integer, $inserts) => item()*"
  (let ((s (as-xpath-sequence seq))
        (items (as-xpath-sequence item))
        (p (if (numberp pos) (cl:round pos) 1)))
    (let ((idx (max 1 (min p (1+ (length s))))))
      (append (cl:subseq s 0 (1- idx))
              items
              (cl:subseq s (1- idx))))))

(defun fn:|remove| (seq pos)
  "fn:remove($target as item()*, $position as xs:integer) => item()*

   spec:fn-40#func-remove “fn:remove” (afl-fl C5, 2026-10-12): `$positions as xs:integer*' —
   `all items of $input whose 1-based position is not equal to any of the
   integers in $positions'; one out of range is ignored. POS arrives as the
   list the :INTEGER-LIST convention makes (a 3.1 host's declared
   xs:integer admits exactly one, so 3.1 answers as before) or a bare
   integer."
  (let ((s (as-xpath-sequence seq))
        (positions (remove-if-not #'integerp (if (listp pos) pos (list pos)))))
    (cond ((null positions) s)
          ((null (cdr positions))
           (let ((p (first positions)))
             (if (or (< p 1) (> p (length s)))
                 s  ; position out of range returns original
                 (seq:remove* s p))))
          (t (loop for item in s
                   for i from 1
                   unless (member i positions)
                     collect item)))))

(defun fn:|subsequence| (seq start &optional length)
  "fn:subsequence($sourceSeq, $startingLoc as xs:double, $length?) => item()*"
  (unwrap-single-range
    (if (seq:xpath-range-p seq)
        (seq:subsequence* seq start length)  ; O(1) on ranges
        (let ((s (as-xpath-sequence seq)))
          (seq:subsequence* s start length)))))

;;; --- Aggregation (via fold-left) ---

(defun promote-for-arithmetic (x)
  "Promote untypedAtomic (string) to double for arithmetic context.
   Unwraps typed-values first."
  (let ((x (xt:unwrap x)))
    (cond ((numberp x) x)
          ((xn:nan-p x) x)
          ((xn:infinite-p x) x)
          ((stringp x)
           (multiple-value-bind (n ok) (xn:parse-xnum-double x)
             (if ok
                 (if (numberp n) (xn:promote-to-float n 'double-float) n) ; internal record of 2026-12-08
                 xn:+nan+)))
          (t x))))

(defun %summable-p (x)
  "T iff X is a value FN:SUM/FN:AVG's fold can add — a duration, or
   finite/infinite/NaN per XN:. Neither a number NOR a duration is
   how F&O actually spells this (op:add is defined pairwise per
   family; there is no add(date, INF)), but the two-way split is all
   XPATH-ADD needs before dispatching.

   (NUMBERP X) first is a fast path, not a semantic arm: a raw CL
   number always satisfied XN:FINITE-P (whose unwrapper returns a
   non-typed-value unchanged), so the set is identical — but the
   XN: predicates each funcall *TYPED-VALUE-UNWRAPPER*, and this
   check sits at the TOP of fn:sum's fold, twice per step. Measured
   2026-08-25 (task_51d5b9fb): the guards b75ecf4 added here and in
   BINARY+ moved the var-for perf row 1.68x -> 2.00x, exactly its
   ceiling, on their own — every other commit in the 78-commit range
   since the ceiling was set measured neutral in a pinned clone."
  (or (numberp x)
      (typep x 'cl-xml-vocabularies/datetime:xpath-duration)
      (xn:finite-p x) (xn:infinite-p x) (xn:nan-p x)))

(defun %generic-duration-p (x)
  "T iff X is a BARE xs:duration — neither xs:yearMonthDuration nor
   xs:dayTimeDuration. F&O gives fn:sum/fn:avg no row for one: the
   function is defined over values sharing a primitive type, and a
   bare xs:duration has none of its own (the same reading XPATH-ADD's
   duration ladder below already applies to PAIRS).

   Unwraps first — a duration can arrive inside a typed-value."
  (let ((u (xt:unwrap x)))
    (and (typep u 'cl-xml-vocabularies/datetime:xpath-duration)
         (not (typep u 'cl-xml-vocabularies/datetime:xpath-year-month-duration))
         (not (typep u 'cl-xml-vocabularies/datetime:xpath-day-time-duration)))))

(defun %cast-untyped-for-aggregate (x)
  "F&O rule 1, shared verbatim by fn:sum, fn:avg, fn:min and fn:max:
   \"values of type xs:untypedAtomic in $arg are cast to xs:double\".
   A FAILED cast is err:FORG0001, the same error `xs:double('abc')`
   raises — not NaN, and not a string that keeps comparing as one.
   Any other value passes through untouched.

   Only implementable since 1c33e3f gave these four functions the
   `:ANYATOMIC*` argument convention: before it, the default
   `:atomic` convention cast a node's untypedAtomic straight back to
   a bare host string, so this function could not have told the
   untypedAtomic that MUST be cast from the xs:string that must NOT
   be (xs:string is legitimately ordered — `min(('b','a'))` is 'a',
   not an error). 1c33e3f supplied the tag and consumed it only in
   %REQUIRE-SUM-INPUT's refusals; this is the other half of the same
   rule, and its absence was measured as a live defect on review:

     min(xs:untypedAtomic('three'))            -> 'three' as xs:STRING
     max((xs:untypedAtomic('one'), 1, NaN))    -> FORG0006
     avg(/works/employee[1])                   -> NaN

   where the normative corpus demands FORG0001 for all three
   (K-SeqMINFunc-35, K-SeqMAXFunc-35, K-SeqMIN/MAXFunc-23 and -24,
   and fn-avg-mix-args-066)."
  (if (and (xt:typed-value-p x) (eq (xt:tv-type x) :untypedatomic))
      (let ((lex (xt:unwrap x)))
        (multiple-value-bind (n ok) (and (stringp lex) (xn:parse-xnum-double lex))
          (cond
            ((not ok)
             (error "err:FORG0001 — cannot cast xs:untypedAtomic ~s to ~
                     xs:double (fn:sum/avg/min/max cast every ~
                     untypedAtomic operand to xs:double)"
                    lex))
            ;; :NAN / :+INF / :-INF stay as the xnum keyword they
            ;; parse to; a real number becomes a genuine xs:double,
            ;; which is what makes `min(xs:untypedAtomic('3'))
            ;; instance of xs:double` true (K-SeqMINFunc-9).
            ;; rounded by the engine, INF past the range (internal record of 2026-12-08)
            ((numberp n) (xn:promote-to-float n 'double-float))
            (t n))))
      x))

(defun %require-sum-input (x)
  "Refuse an item FN:SUM/FN:AVG must not accept, checked BEFORE
   PROMOTE-FOR-ARITHMETIC runs, and returning X when it is legal.

   WHY BEFORE PROMOTION, and why this is separate from %SUMMABLE-P:
   PROMOTE-FOR-ARITHMETIC casts any string to xs:double and answers
   NaN when the parse fails — so by the time %SUMMABLE-P sees a
   non-numeric value it has ALREADY become a summable NaN, and the
   FORG0006 guard cannot fire. Measured 2026-08-25 (review of
   declared-domain-tables item 3): `sum(xs:anyURI(\"a string\"))`
   answered NaN where the normative corpus demands FORG0006
   (K-SeqSUMFunc-24, and -25/-26 mixing anyURI into a numeric
   sequence), and `sum(xs:duration(\"P1Y1M1D\"))` returned the
   duration where fn-sum-9/10 demand FORG0006 or XPTY0004.

   Three refusals, all decidable on the ORIGINAL value:

   - A bare generic xs:duration (%GENERIC-DURATION-P). fe3b102 added
     this kind-check to XPATH-ADD's PAIR ladder; a sequence of ONE
     never reaches a pair, and %REQUIRE-SUMMABLE's coarser
     %SUMMABLE-P admits any xpath-duration. The single-item path was
     left behind by the pair fix — 0cd4468's \"reachable before is
     not reachable after\" lesson, one function over.
   - A typed-value that is NOT untypedAtomic but unwraps to a string
     — xs:anyURI today. untypedAtomic is the one string-shaped type
     F&O DOES cast to xs:double here, so it must stay legal.
   - A BARE CL string (task_34326e91, 2026-08-25). Node atomization
     used to yield bare CL strings indistinguishable from a literal
     xs:string — the same representation collision ATOMIZE-FOR-
     ARITHMETIC's own comment in src/eval/eval.lisp records — so this
     arm could not exist without also rejecting every node sum.
     Fixed at the source instead of here: `sum`/`avg`/`min`/`max` now
     carry the `:ANYATOMIC*` argument convention (*FN-ARG-
     CONVENTIONS*, src/eval/eval.lisp), which atomizes a node to a
     TAGGED xs:untypedAtomic typed-value instead of casting the tag
     away — so a bare string reaching HERE can now only be a genuine
     xs:string literal, and K-SeqSUMFunc-23 (`sum(\"a string\")` ->
     FORG0006) is included rather than chipped."
  (when (%generic-duration-p x)
    (coded-error "err:FORG0006 — fn:sum/fn:avg: a bare xs:duration has no ~
            primitive type to sum over (needs xs:yearMonthDuration ~
            or xs:dayTimeDuration)"))
  (when (or (stringp x)
            (and (xt:typed-value-p x)
                 (not (eq (xt:tv-type x) :untypedatomic))
                 (stringp (xt:unwrap x))))
    (coded-error "err:FORG0006 — fn:sum/fn:avg: the sequence contains an ~
            item that is neither numeric nor a duration"))
  x)

(defun %require-summable (x)
  "Refuse a single item FN:SUM/FN:AVG cannot add, returning X when it
   can. See %SUMMABLE-P.

   XPATH-ADD screens operand PAIRS, which is enough for the fold but
   not for a sequence of ONE — fn:sum returns a lone item directly,
   and fn:avg's REDUCE never invokes its function for a single
   element. Both therefore skipped every type question. Measured
   2026-08-25: `fn:sum((true()))` answered :TRUE and
   `fn:sum((xs:date(...)))` answered the date struct, while
   `fn:avg((true()))` reached `cl:/` and raised a RAW, UNCAUGHT
   CL TYPE-ERROR out of the function-call boundary — the same class
   of escape this file's FORG0006 checks exist to prevent."
  (unless (%summable-p x)
    (coded-error "err:FORG0006 — fn:sum/fn:avg: the sequence contains an ~
            item that is neither numeric nor a duration"))
  x)

(defun %numeric-sum (a b)
  "A + B for two CL numbers, the fold's hot case. A same-representation
   pair (two rationals, two doubles, two singles) is added as it is; a
   MIXED pair is first promoted by the kernel's B.2 judgment
   (CK:PROMOTE-OPERANDS) rather than by CL's float contagion — the two
   agree on every pair today (single with double → double, rational
   with a float → that float), but the agreement is an accident of two
   specifications and the table is the one this engine answers to.
   Split out of XPATH-ADD so its ledger reading (25) does not move."
  (if (or (and (rationalp a) (rationalp b))
          (and (typep a 'double-float) (typep b 'double-float))
          (and (typep a 'single-float) (typep b 'single-float)))
      ;; a sum past XN:*NUMERIC-DIGIT-LIMIT* is FOAR0002, as TM:+'s
      (xn:within-digit-limit (+ a b))
      (multiple-value-bind (x y) (cl-xml-vocabularies/coercion-kernel:promote-operands a b)
        ;; a rational promoted past the range is INF: TM:+'s arms (internal record of 2026-12-08)
        (if (or (keywordp x) (keywordp y)) (tm:+ x y) (+ x y)))))

(defun %duration-sum (a b)
  "A + B for two durations of one kind, as fn:sum and fn:avg fold them —
   op:add-yearMonthDurations / op:add-dayTimeDurations — refused with
   err:FODT0002 when the sum is beyond the engine's duration limit
   (DATETIME:DURATION-OVER-LIMIT-P, the judgment the `+' operator's
   EVAL::DURATION-ARITHMETIC-RESULT asks). F&O 3.1 §9.7.1 Limits and
   precision: \"It must raise a dynamic error [err:FODT0002] in case of
   overflow.\" Until 2026-10-08 the sum was an unbounded bignum, so
   fn:avg((xs:yearMonthDuration('P768614336404564650Y'),
   xs:yearMonthDuration('P1Y'))) answered where `+' over the same two
   refused (QT3 cbcl-avg-003)."
  (let ((sum (cl-xml-vocabularies/datetime:duration-add a b)))
    (if (cl-xml-vocabularies/datetime:duration-over-limit-p sum)
        (error "err:FODT0002 — fn:sum/fn:avg: the sum of the durations ~
                overflows the implementation's duration limit")
        sum)))

(defun xpath-add (a b)
  "Add two XPath values — numbers, xnum specials, or durations.
   Promotes untypedAtomic strings to double before arithmetic.
   A float overflow is ±INF by XN:WITH-HOST-FLOAT (internal record of 2026-12-09; the trap
   was caught before)."
  (let ((a (promote-for-arithmetic a))
        (b (promote-for-arithmetic b)))
    ;; FN:SUM/FN:AVG requires every item to be numeric, or every item
    ;; a duration (F&O: "err:FORG0006 ... the sequence contains items
    ;; that are not comparable"). Checked BEFORE any dispatch, same
    ;; idiom as XPATH-MIN-MAX-IMPL's own FORG0006 fix a few functions
    ;; below — measured live 2026-08-25: without this,
    ;; `fn:sum((xs:date(...), 2))` silently answered NaN (fell to the
    ;; catch-all below), and `fn:sum((xs:date(...), xs:double('INF')))`
    ;; silently answered +INF (forwarded straight to TM:+, which — once
    ;; gated to refuse a non-numeric operand — would instead have let a
    ;; raw uncaught TYPE-ERROR escape this function-call boundary, a
    ;; worse regression than the wrong value it replaces). A duration
    ;; paired with a non-duration is equally not summable and hit the
    ;; same silent-NaN catch-all before this check.
    (unless (and (%summable-p a) (%summable-p b))
      (coded-error "err:FORG0006 — fn:sum/fn:avg: the sequence's items ~
              are not summable (must be all numeric, or all ~
              durations)"))
    (cond
      ;; Plain number pair FIRST — the fold's hot case (task_51d5b9fb):
      ;; two NUMBERP tests instead of four CLOS typeps plus four XN:
      ;; predicates (each funcalling the typed-value unwrapper) on the
      ;; way to the (t) arm below. Body identical to that arm's — a
      ;; number pair reached exactly this handler-case before, six
      ;; predicate calls later.
      ((and (numberp a) (numberp b))
       ;; A MIXED pair is promoted by the kernel's B.2 judgment
       ;; (CK:PROMOTE-OPERANDS) rather than by CL's float contagion —
       ;; the two agree on every pair today (single with double →
       ;; double, rational with a float → that float), but the
       ;; agreement is an accident of two specifications and the
       ;; table is the one this engine answers to. Same-representation
       ;; pairs, the fold's hot case, keep the plain `+`.
       ;; a float overflow is ±INF by XN:WITH-HOST-FLOAT, not a caught
       ;; trap (internal record of 2026-12-09), through TM:WITH-IEEE-ARITHMETIC-ON: two doubles
       ;; no trap can fire on switch no float mode (internal record of 2026-12-02 R3), nor do
       ;; two rationals
       (if (or (floatp a) (floatp b))
           (tm:with-ieee-arithmetic-on (a b) (%numeric-sum a b))
           (%numeric-sum a b)))
      ;; Durations — fn:sum/fn:avg requires every item to be the SAME
      ;; primitive type (F&O: "all xs:yearMonthDuration, or all
      ;; xs:dayTimeDuration" — a bare xs:duration has no primitive
      ;; type of its own). XPATH-ADD's CLOS twin in eval.lisp had the
      ;; identical gap (bug #8 / task_28c44be0): this plain function
      ;; called DURATION-ADD on any two xpath-duration operands with
      ;; no kind check, so `fn:sum((yearMonthDuration, dayTimeDuration))`
      ;; and `fn:sum((duration, duration))` silently combined instead
      ;; of raising FORG0006.
      ((and (typep a 'cl-xml-vocabularies/datetime:xpath-year-month-duration)
            (typep b 'cl-xml-vocabularies/datetime:xpath-year-month-duration))
       (%duration-sum a b))
      ((and (typep a 'cl-xml-vocabularies/datetime:xpath-day-time-duration)
            (typep b 'cl-xml-vocabularies/datetime:xpath-day-time-duration))
       (%duration-sum a b))
      ;; Two durations reaching here failed both same-kind checks
      ;; above: a mixed yearMonth/dayTime pair, or at least one bare
      ;; xs:duration operand. Neither has an F&O mapping.
      ((and (typep a 'cl-xml-vocabularies/datetime:xpath-duration)
            (typep b 'cl-xml-vocabularies/datetime:xpath-duration))
       (coded-error "err:FORG0006 — fn:sum/fn:avg: the sequence's durations ~
               are not all the same kind (must be all ~
               xs:yearMonthDuration or all xs:dayTimeDuration)"))
      ;; A duration paired with a non-duration has no F&O mapping —
      ;; %SUMMABLE-P admits either shape individually, so the mix
      ;; still has to be caught here.
      ((or (typep a 'cl-xml-vocabularies/datetime:xpath-duration)
           (typep b 'cl-xml-vocabularies/datetime:xpath-duration))
       (coded-error "err:FORG0006 — fn:sum/fn:avg: cannot mix a duration ~
               with a non-duration value"))
      ;; xnum special values (:nan, :+inf, :-inf)
      ((or (xn:nan-p a) (xn:nan-p b)
           (xn:infinite-p a) (xn:infinite-p b))
       (tm:+ a b))
      ;; Plain numbers — an overflow is ±INF (XN:WITH-HOST-FLOAT; internal record of 2026-12-09)
      ;; and past XN:*NUMERIC-DIGIT-LIMIT* FOAR0002, as TM:+'s
      (t (xn:within-digit-limit (xn:with-host-float (+ a b)))))))

;; Added 2026-10-04 (numeric-result-types census).
(defun %decimal-sum (decimal result)
  "RESULT, boxed when it is a WHOLE rational and DECIMAL — any atomized item
   was an xs:decimal (XN:DECIMAL-P), recorded by FN:SUM's promotion pass as
   it walks, so no second traversal. FN:SUM promotes every item — unwrapping
   a boxed `1.0' to the integer 1 — before it folds, so decimal-ness has to
   be read from the items, and CL's normalisation of a whole rational sum
   retyped it as xs:integer: `sum((1.0, 1.0)) instance of xs:integer' was
   true until 2026-10-04 (F&O 3.1 §4.2: decimal + decimal is xs:decimal;
   Saxon agrees). FN:AVG divides, and division boxes."
  ;; ONE PASS: the perf ratchet's var-for sums 300,000 integers, and a
  ;; second walk calling XN:DECIMAL-P on each cost it 6-7% (34.4 -> 36.3
  ;; ms, measured 2026-10-04); the flag now rides the promotion pass, with
  ;; INTEGERP ruling an integer out before any call.
  (if (and decimal (integerp result))
      (xn:make-xpath-decimal result)
      result))

(defun fn:|sum| (seq &optional (zero 0))
  "fn:sum($arg as xs:anyAtomicType*, $zero as xs:anyAtomicType?) => xs:anyAtomicType?"
  ;; O(1) for integer ranges: Gauss's formula
  (when (seq:xpath-range-p seq)
    (let ((n (seq:count seq))
          (a (seq:range-start seq))
          (b (seq:range-end seq)))
      ;; Gauss formula: n*(a+b)/2. Internal CL arithmetic on integers
      ;; — `cl:/` because we want integer result (n*(a+b) is always
      ;; even for integer range, so exact-division is integer-typed).
      ;; typed-math:/ would wrap as xpath-decimal per XPath F&O
      ;; op:numeric-divide(xs:integer, xs:integer) → xs:decimal,
      ;; but fn:sum of integers is spec'd as xs:integer.
      ;; A sum past XN:*NUMERIC-DIGIT-LIMIT* is FOAR0002, as TM:+'s.
      (return-from fn:|sum| (xn:within-digit-limit (cl:/ (* n (+ a b)) 2)))))
  (let ((s (atomize-to-sequence seq)))
    (cond
      ((null s) zero)
      ;; Single non-string element: return as-is (preserves typed-value
      ;; wrapper) — but only if it is something fn:sum could have
      ;; added had there been a second item. A lone xs:boolean / date
      ;; / QName is still FORG0006, not an identity.
      ((and (null (cdr s)) (not (stringp (xt:unwrap (car s)))))
       (%require-summable (%cast-untyped-for-aggregate (%require-sum-input (car s)))))
      ;; Multiple INTEGERS: folded by plain addition (internal record of 2026-11-30 R3). The
      ;; general fold below reaches exactly this for them — an integer is
      ;; its own promotion, no untypedAtomic, every %REQUIRE-SUM-INPUT
      ;; refusal is of a non-number, no xs:decimal to keep (%DECIMAL-SUM),
      ;; and XPATH-ADD's number arm is `+', which cannot overflow on
      ;; integers — after two list copies, two summability tests and a
      ;; handler a step: 650 instructions an item, 13% of XT-Speedo
      ;; micro-subscripting-160000. A boxed typed value is no INTEGERP and
      ;; takes the fold.
      ((every #'integerp s)
       (let ((total 0))
         ;; judged once, at the end: a running total passes the
         ;; operands' digits by at most the count's own
         (dolist (v s (xn:within-digit-limit total))
           (setf total (+ total (the integer v))))))
      ;; Multiple: promote and fold. %REQUIRE-SUM-INPUT rides the
      ;; promotion pass rather than adding a traversal of its own —
      ;; it has to run BEFORE the promotion of the item it screens
      ;; (see its docstring), not before the whole sequence.
      (t (let* ((decimal nil)
                (promoted (mapcar (lambda (v)
                                    (when (and (not decimal) (not (integerp v)) (xn:decimal-p v))
                                      (setf decimal t))
                                    (promote-for-arithmetic
                                     (%cast-untyped-for-aggregate
                                      (%require-sum-input v))))
                                  s))
                (first (car promoted))
                (rest (cdr promoted)))
           ;; a whole sum of decimals stays xs:decimal (%DECIMAL-SUM)
           (%decimal-sum decimal (reduce #'xpath-add rest :initial-value first)))))))

(defun avg-fold (seq total)
  "(values TOTAL COUNT): fn:avg's running sum of the items of SEQ added,
   in order, to TOTAL (NIL: none yet), and how many items SEQ held. The
   first half of FN:AVG, split out so a streamed kernel's values are
   summed as they arrive in chunks — the same left fold over the same
   promoted items, so the same total (G2, 2026-10-21)."
  (let ((s (atomize-to-sequence seq)))
    (if (null s)
        (values total 0)
        ;; Screen EVERY item, not just the pairs XPATH-ADD sees: REDUCE
        ;; never calls its function for a single-element list, so
        ;; `fn:avg((true()))` otherwise carried :TRUE straight into the
        ;; division in AVG-OF-TOTAL.
        (let ((promoted (mapcar (lambda (v)
                                  (promote-for-arithmetic
                                   (%cast-untyped-for-aggregate
                                    (%require-sum-input v))))
                                s)))
          (mapc #'%require-summable promoted)
          (values (if total
                      (reduce #'xpath-add promoted :initial-value total)
                      (reduce #'xpath-add promoted))
                  (length promoted))))))

(defun avg-of-total (total count)
  "fn:avg's value from the TOTAL of COUNT (> 0) items (AVG-FOLD)."
  (cond
    ;; NaN propagates
    ((xn:nan-p total) xn:+nan+)
    ;; Infinity propagates
    ((xn:infinite-p total) total)
    ;; Duration: its seconds rounded as decimal division rounds (internal record of 2026-12-08)
    ((typep total 'cl-xml-vocabularies/datetime:xpath-duration)
     (cl-xml-vocabularies/datetime:duration-divide-by-number
      total count #'tm:round-to-decimal-division))
    ;; Numeric — divide, preserving float type
    ;; the count, an xs:integer, promoted by the engine (internal record of 2026-12-08)
    ((typep total 'double-float) (/ total (xn:promote-to-float count 'double-float)))
    ((typep total 'single-float) (/ total (xn:promote-to-float count 'single-float)))
    ;; Integer/decimal → xs:decimal by the `div' operator's own
    ;; division (TM:/), which F&O 3.1 §14.4.2 defines avg as
    ;; ("sum($arg) div count($arg)"): the CL rational printed 30
    ;; digits where `7 div 3' and SaxonJ-HE 13.0 print 18
    ;; (expression-0909; found by the Rust tier's step 39).
    (t (tm:/ total count))))

(defun fn:|avg| (seq)
  "fn:avg($arg as xs:anyAtomicType*) => xs:anyAtomicType?"
  (multiple-value-bind (total count) (avg-fold seq nil)
    (when (plusp count)
      (avg-of-total total count))))

(defun promote-for-comparison (x)
  "Promote a value for min/max/index-of comparison. Unwraps typed-values.
   untypedAtomic (strings that look numeric) → double-float."
  (let ((x (xt:unwrap x)))
    (cond ((numberp x) x)
          ((xn:nan-p x) x)
          ((xn:infinite-p x) x)
          ((stringp x)
           (multiple-value-bind (n ok) (xn:parse-xnum-double x)
             (if ok
                 (if (numberp n) (xn:promote-to-float n 'double-float) n) ; internal record of 2026-12-08
                 x)))
          (t x))))

(defun %unorderable-for-minmax (u)
  "When atomic value U has no usable ordering for fn:min/fn:max, return
   its type name and WHY — :SPEC when XPath 3.1 defines no ordering
   operator for that type at all, :UNIMPLEMENTED when the spec defines
   one and this engine has not built it. NIL when U is orderable.

   The list is drawn from the corpus's own operator enumeration
   (test/qt3tests/op/, which has a *-less-than.xml per ordered type),
   NOT from memory: the memory-based version of this list got two
   entries backwards on 2026-08-26, and the `ls` that corrects it was
   one command away the whole time. And run that ls UNFILTERED: the
   first corrective pass grepped it down to the types already under
   suspicion, which is the same blind spot at a different layer. The
   full listing confirms the only other -equal-without-less-than type
   is xs:NOTATION, absent here because it is unreachable, measured
   not assumed.

   That constructor defect is now FIXED (2026-08-26) and the row is
   STILL not wanted — the conclusion held while its reason inverted,
   which is why this paragraph says what it says rather than carrying
   a TODO. Then: `xs:NOTATION('foo')` fell through to :NAN, so a
   NOTATION never existed to be compared. Now: F&O 3.6.9 gives
   xs:NOTATION no constructor function at all, so all four doors to
   one (the call, `#1`, `(?)`, and fn:function-lookup) refuse it with
   XPST0017 — no NOTATION can be built from XPath at all. Adding the
   row would be dead code, not defence.

   The condition that WOULD want it is therefore not `the constructor
   is fixed` (the shape this docstring used to name, and the reason
   the sentence is rewritten rather than ticked off) but `a NOTATION
   value reaches atomization by some other route` — schema-validated
   input being the only remaining one, which is exactly the shape
   op/NOTATION-equal.xml tests with its `import schema`. Add the row
   if that path ever delivers one here.

   - xs:QName has op:QName-equal and no -less-than at any version.
     K-SeqMINFunc-38 (single item) and -42 (mixed) demand FORG0006.
   - The g-family has *-equal ONLY through XPath 3.1, which is this
     engine's +ENGINE-XPATH-VERSION+. XPath 4.0 adds ordering for them
     (qt4tests fn-min-44/45 expect min() over xs:gYearMonth to
     SUCCEED, covers-40=PR2256), so these five rows are version-gated
     — to be revisited when the engine moves to 4.0, not deleted.
   - xs:hexBinary and xs:base64Binary had two :UNIMPLEMENTED rows here
     from 2026-08-26 to 2026-08-26 — the docstring called them 'a
     PLACEHOLDER for a missing operator', and the operator now exists
     (FN:BINARY-OCTETS-LESS-P / XPATH-SPECIAL-ORDER, wired through
     XPATH-VALUE-COMPARE; the four op/*Binary-*-than.xml sets are in
     *QT3-IMPLEMENTED-SETS*). Deleted per the original task's own
     step 3, exactly as its docstring promised: min/max now order
     binaries through their HAS-HEX-BINARY / HAS-BASE64-BINARY
     classification arms in XPATH-MIN-MAX-IMPL, and the FORG0006
     mutual-comparability check still refuses a hexBinary mixed with
     a base64Binary because the two are separate family flags. The
     :UNIMPLEMENTED reason keyword itself is retained in this
     docstring's contract for the next such placeholder."
  (cond ((xpath-qname-p u) (values "xs:QName" :spec))
        ((cl-xml-vocabularies/datetime:xpath-gyear-p u)
         (values "xs:gYear" :spec))
        ((cl-xml-vocabularies/datetime:xpath-gyearmonth-p u)
         (values "xs:gYearMonth" :spec))
        ((cl-xml-vocabularies/datetime:xpath-gmonth-p u)
         (values "xs:gMonth" :spec))
        ((cl-xml-vocabularies/datetime:xpath-gmonthday-p u)
         (values "xs:gMonthDay" :spec))
        ((cl-xml-vocabularies/datetime:xpath-gday-p u)
         (values "xs:gDay" :spec))))

(defun %require-orderable (s comparison-fn)
  "Refuse a min/max sequence whose items have no F&O ordering — ONE
   screen over ONE pass, covering both shapes of unorderability.

   (1) Per-item, via %UNORDERABLE-FOR-MINMAX: types with no ordering
   operator to reach at all (xs:QName and the g-family; the two
   binaries left this list when op:hexBinary-less-than /
   op:base64Binary-less-than were built — they are ordered by
   XPATH-MIN-MAX-IMPL's own family arms now).

   (2) Whole-sequence: durations are ordered only WITHIN
   xs:yearMonthDuration or within xs:dayTimeDuration. F&O defines
   op:yearMonthDuration-less-than and op:dayTimeDuration-less-than and
   NOTHING for a bare xs:duration or across the two kinds — which is
   why `xs:duration('P1Y') lt xs:duration('P2Y')` already raises
   XPTY0004 one layer down. typing-rung-scope.md §28's neighbour check confirmed the
   comparison OPERATORS were right and stopped there; these
   comparison-DERIVED functions were not checked. Measured 2026-08-25
   (review of items 3/5): `min(xs:duration('P1Y1M1D'))` returned the
   duration and `min((yearMonthDuration('P1Y'), dayTimeDuration
   ('P1D')))` returned the dayTime one, where the normative corpus
   demands FORG0006 — fn-min-9 / fn-max-9 and cbcl-min-008/016/017
   with their max twins. Unchecked, the reduce in XPATH-MIN-MAX-IMPL
   orders mixed durations by (months × 2629800 + seconds), an
   averaging fiction F&O does not define.

   Called BEFORE the single-item short-circuit, deliberately: a
   sequence of ONE never reaches the family scan, which is the same
   bypass that let a lone bare duration through fn:sum until
   %REQUIRE-SUM-INPUT — the single-item path is where this family of
   bug keeps living.

   The two checks were separate functions for one commit (2026-08-26)
   and that shape is exactly what let the per-item half ship covering
   only the three types the corpus happens to name, leaving the
   g-family live: `min((xs:gYear('2020'), 5))` set no family flag, so
   the exclusivity check saw only HAS-NUMERIC and the numeric reduce
   confidently answered 5. One screen so the next type is added in one
   place."
  (let ((ymd 0) (dtd 0) (generic 0))
    (dolist (v s)
      (let ((u (xt:unwrap v)))
        (multiple-value-bind (kind reason) (%unorderable-for-minmax u)
          (when kind
            (coded-error "err:FORG0006 — fn:~:[max~;min~]: ~A ~A"
                   (eq comparison-fn #'<) kind
                   (if (eq reason :spec)
                       "has no ordering operator in XPath 3.1"
                       "ordering is defined by XPath 3.1 but not implemented here"))))
        (cond ((typep u 'cl-xml-vocabularies/datetime:xpath-year-month-duration)
               (incf ymd))
              ((typep u 'cl-xml-vocabularies/datetime:xpath-day-time-duration)
               (incf dtd))
              ((typep u 'cl-xml-vocabularies/datetime:xpath-duration)
               (incf generic)))))
    (when (or (plusp generic) (and (plusp ymd) (plusp dtd)))
      (coded-error "err:FORG0006 — fn:~:[max~;min~]: durations are ordered ~
              only within xs:yearMonthDuration or within ~
              xs:dayTimeDuration (a bare xs:duration has no ordering, ~
              and the two kinds are not comparable to each other)"
             (eq comparison-fn #'<))))
  s)

(defun %min-max-string-result (winner promoted originals)
  "The item fn:min/fn:max RETURNS when the string arm wins. PROMOTED
   holds the unwrapped strings the comparison ran over, so WINNER is
   mapped back to its ORIGINAL by identity, annotation intact: F&O 3.1
   §14.4.4 fn:min — \"Version 3.1 requires that the returned value
   retains its original type. This does not apply, however, where type
   promotion is needed to convert all the values to a common primitive
   type.\" The one promotion in the string family is B.1's xs:anyURI to
   xs:string, so the bare string is returned exactly when the winner is
   an xs:anyURI among items that are not all xs:anyURI.

   Found by the B.1 matrix, 2026-09-10 (gap126), when only a sequence
   of ONE type kept its annotation (max of two anyURIs is an anyURI).
   Until 2026-10-08 any mixture lost it — min((xs:NCName('a'),
   xs:ID('b'), xs:token('c'))) answered an xs:string where every item
   is already an xs:string by subtype substitution, and
   min((xs:token('http'), xs:anyURI('http://b.com'))) answered an
   xs:string where only the xs:anyURI needed promoting (QT3 fn-min-13,
   fn-min-18, fn-max-13, fn-max-18). Split out so XPATH-MIN-MAX-IMPL's
   ledger reading (48) does not move."
  (flet ((uri-p (item) (xt:xpath-subtype-p (xt:xpath-type-of item) :anyURI)))
    (let ((original (nth (position winner promoted :test #'eq) originals)))
      (if (and (uri-p original) (notevery #'uri-p originals))
          winner
          original))))

(defun %min-max-nan (originals kinds)
  "fn:min/fn:max's answer when ORIGINALS (the sequence, untypedAtomic
   already cast) holds a NaN, KINDS their numeric kinds in order: `the
   value NaN is returned (as an xs:float or xs:double as appropriate)'.
   The kernel's B.2 fold (CK:COMMON-PROMOTED-TYPE*) says which; when it
   promoted nothing the NaN is the sequence's own, its type intact (an
   m:myFloat NaN stays one; 2026-12-16, until when a fresh NaN was built
   whatever the input's type)."
  (multiple-value-bind (common promoted-p)
      (cl-xml-vocabularies/coercion-kernel:common-promoted-type* kinds)
    (cond ((not promoted-p)
           (find-if (lambda (x) (xn:nan-p (xt:unwrap x))) originals))
          ((eq common :float)
           (xt:make-typed-value :type :float :value :nan))
          (t xn:+nan+))))

(defun xpath-min-max-impl (seq comparison-fn)
  "Common implementation for min/max with XPath type promotion rules.
   Returns the min or max value with correct result type."
  (let ((s (atomize-to-sequence seq)))
    (when (null s) (return-from xpath-min-max-impl nil))
    ;; F&O rule 1 FIRST, before the single-item short-circuit and
    ;; before the family classification below: an untypedAtomic that
    ;; cannot be cast to xs:double is FORG0001, not a string that
    ;; goes on to compare as one (and not the FORG0006 the family
    ;; scan would otherwise report for a mixed sequence).
    (setf s (mapcar #'%cast-untyped-for-aggregate s))
    (%require-orderable s comparison-fn)
    ;; Single non-string element: return as-is (preserves typed-value wrapper)
    (when (and (null (cdr s)) (not (stringp (xt:unwrap (car s)))))
      (return-from xpath-min-max-impl (car s)))
    ;; UNWRAP, never PROMOTE-FOR-COMPARISON: rule 1 above already cast
    ;; every untypedAtomic, so a string left here is an xs:string and
    ;; compares as one — min(('06','1')) is '06', not 1.0e0 (F&O 3.1
    ;; §14.4.3; SaxonJ-HE 13.0; expression-1201/1301, found by the Rust
    ;; tier's step 39). Booleans are NOT pre-promoted either —
    ;; op:boolean-less-than IS an F&O ordering (false < true), but a
    ;; DIFFERENT one from numeric-less-than, so booleans must stay their
    ;; own family below rather than being silently absorbed into numeric.
    (let ((promoted (mapcar #'xt:unwrap s))
          (numeric-kinds nil)
          (has-nan nil)
          (has-duration nil)
          (has-date nil)
          (has-datetime nil)
          (has-time nil)
          (has-numeric nil)
          (has-boolean nil)
          (has-string nil)
          (has-hex-binary nil)
          (has-base64-binary nil)
          (all-strings t))
      ;; Classify elements (iterate original + promoted in parallel for NaN type tracking)
      (loop for orig in s for v in promoted
            do (cond ((xn:nan-p v)
                      (setf has-nan t has-numeric t all-strings nil)
                      ;; Determine NaN type rank from original element:
                      ;; - typed-value :float → rank 2
                      ;; - string (untypedAtomic) → promoted to double → rank 3
                      ;; - bare :nan → double → rank 3
                      ;; The NaN's own type joins the B.2 fold below: a
                      ;; typed float NaN is :float, an untypedAtomic
                      ;; (string) was cast to xs:double, a bare :nan is
                      ;; the double NaN.
                      (push (if (stringp (xt:unwrap orig)) :double (xt:xpath-type-of orig))
                            numeric-kinds))
              ((typep v 'cl-xml-vocabularies/datetime:xpath-duration)
               (setf has-duration t all-strings nil))
              ((typep v 'cl-xml-vocabularies/datetime:xpath-datetime)
               (setf has-datetime t all-strings nil))
              ((typep v 'cl-xml-vocabularies/datetime:xpath-date)
               (setf has-date t all-strings nil))
              ((typep v 'cl-xml-vocabularies/datetime:xpath-time)
               (setf has-time t all-strings nil))
              ((numberp v)
               (setf all-strings nil has-numeric t)
               ;; Its KIND (the original's, so a typed xs:long stays in
               ;; the decimal chain) feeds the B.2 fold that decides the
               ;; result type; an untypedAtomic was cast to xs:double.
               (push (if (stringp (xt:unwrap orig)) :double (xt:xpath-type-of orig))
                     numeric-kinds))
              ((member v '(:true :false t) :test #'eq)
               (setf has-boolean t all-strings nil))
              ((stringp v) (setf has-string t))
              ;; gap-31's ordering half: hexBinary/base64Binary now
              ;; have an F&O order (octet-sequence comparison, wired
              ;; through XPATH-LESS-P), so min/max can reduce them
              ;; like any other ordered family instead of silently
              ;; falling through to the numeric branch below and
              ;; returning NIL for a multi-item binary sequence.
              ((xt:hex-binary-p v) (setf has-hex-binary t all-strings nil))
              ((xt:base64-binary-p v) (setf has-base64-binary t all-strings nil))
              (t (setf all-strings nil))))
      ;; FORG0006: fn:min/fn:max requires a sequence of MUTUALLY
      ;; COMPARABLE values — numeric types promote to a common
      ;; numeric type, strings compare as strings, and each of
      ;; duration/dateTime/date/time is comparable only within its
      ;; own family. A sequence spanning more than one family is not
      ;; comparable at all. Checked here, before any of the
      ;; category-specific branches below picks ONE family (via its
      ;; own HAS-X flag) and reduces every element through it — which
      ;; is what happened unchecked: error-FORG0006a's
      ;; (xs:dateTime(...), 23, 'brian') set HAS-DATETIME and reduced
      ;; the integer and the string through DATETIME-TOTAL-SECONDS,
      ;; a raw CL TYPE-ERROR ("23 is not of type XPATH-DATETIME")
      ;; standing in for the type error the spec actually calls for.
      (when (> (count t (list has-duration has-datetime has-date has-time
                              has-numeric has-boolean has-string
                              has-hex-binary has-base64-binary))
               1)
        (coded-error "err:FORG0006 — fn:~:[max~;min~]: the sequence's items ~
                are not all comparable to each other"
               (eq comparison-fn #'<)))
      ;; NaN propagates — result type is widest numeric type across all elements
      (when has-nan
        (return-from xpath-min-max-impl
          ;; "the value NaN is returned (as an xs:float or xs:double as
          ;; appropriate)" — the kernel's B.2 fold over every numeric
          ;; kind says which (CK:COMMON-PROMOTED-TYPE*, 2026-09-10; this
          ;; used to be a rank integer kept beside the table).
          ;; With nothing promoted, the sequence's own NaN (%MIN-MAX-NAN).
          (%min-max-nan s (reverse numeric-kinds))))
      ;; Durations: the one order of durations, lt's (DT:DURATION-ORDER).
      ;; Until 2026-12-15 this arm weighed a month as 2629800 seconds, which
      ;; agrees with lt only because 3.1 admits one subtype at a time.
      (when has-duration
        (return-from xpath-min-max-impl
          (reduce (lambda (a b)
                    (if (funcall comparison-fn (cl-xml-vocabularies/datetime:duration-order a b) 0)
                        a b))
                  promoted)))
      ;; Binary (hexBinary / base64Binary) comparison — F&O
      ;; octet-sequence order (gap-31's ordering half). The cross-kind
      ;; case (hexBinary mixed with base64Binary) is already excluded
      ;; by the FORG0006 check above, since the two are separate flags,
      ;; so BINARY-OCTETS-LESS-P below never sees a mismatched pair.
      (when (or has-hex-binary has-base64-binary)
        (return-from xpath-min-max-impl
          (reduce (lambda (a b)
                    (let ((a-lt-b (binary-octets-less-p
                                   (xt:binary-octets a) (xt:binary-octets b))))
                      (if (eq comparison-fn #'<)
                          (if a-lt-b a b)
                          (if a-lt-b b a))))
                  promoted)))
      ;; dateTime, date, time (one type: the check above refuses a mix): lt's
      ;; instant, the implicit timezone placing a value without one
      ;; (INSTANT-LESS-P). Until 2026-12-15 three arms read an absent
      ;; timezone as Z (DT:DATETIME-TOTAL-SECONDS and its siblings).
      (when (or has-datetime has-date has-time)
        (return-from xpath-min-max-impl
          (reduce (lambda (a b)
                    (if (if (eq comparison-fn #'<) (instant-less-p a b) (instant-less-p b a))
                        a b))
                  promoted)))
      ;; Boolean comparison — op:boolean-less-than orders false < true
      ;; (F&O B.2). Reduces over PROMOTED so the returned item is the
      ;; original :true/:false keyword, never a converted 0/1 — the
      ;; type-loss half of this task's bug report.
      (when has-boolean
        ;; The classification arm above admits exactly :true, :false and
        ;; t, so testing the single false spelling is complete.
        (flet ((boolean-rank (x) (if (eq x :false) 0 1)))
          (return-from xpath-min-max-impl
            (reduce (lambda (a b)
                      (if (funcall comparison-fn (boolean-rank a) (boolean-rank b)) a b))
                    promoted))))
      ;; String comparison (all strings, no promotion happened)
      (when all-strings
        ;; Under the collation in force — the static context's default
        ;; or fn:max/fn:min's own $collation (Arc 2, 2026-09-02).
        (let* ((str-cmp (if (eq comparison-fn #'<)
                            #'cl-xml-vocabularies/collation:collation-less-p
                            (lambda (a b) (cl-xml-vocabularies/collation:collation-less-p b a))))
               (winner (reduce (lambda (a b) (if (funcall str-cmp a b) a b))
                               promoted)))
          (return-from xpath-min-max-impl
            (%min-max-string-result winner promoted s))))
      ;; Numeric — find min/max then coerce to highest type
      (let* ((nums (remove-if-not #'numberp promoted))
             (result (when nums
                       (reduce (lambda (a b)
                                 (if (funcall comparison-fn a b) a b))
                               nums))))
        (if result
            ;; F&O 3.1 §14.4.3 @converted-winner's CONVERTED sequence: the winner converted to
            ;; the type every item reaches — B.2 by the kernel's fold —
            ;; and returned as it is inside one subtype chain.
            ;; Converted only when the fold took a rung (PROMOTED-P): a
            ;; value of a schema type derived from xs:float has the kind
            ;; :FLOAT, and the type alone made it plain xs:float here
            ;; until 2026-12-16.
            (multiple-value-bind (common promoted-p)
                (cl-xml-vocabularies/coercion-kernel:common-promoted-type*
                 (reverse numeric-kinds))
              (if (and promoted-p (member common '(:float :double)))
                  (cl-xml-vocabularies/coercion-kernel:promote-to result common)
                  ;; No promotion: "an item from the converted sequence"
                  ;; is the ORIGINAL item, annotation intact (an xs:long
                  ;; stays an xs:long), as the string arm already does.
                  (nth (position result promoted :test #'eq) s)))
            ;; S is non-empty (the empty case returned at the top), so an
            ;; empty NUMS here means every item fell through the family
            ;; scan unclassified — zero flags also passes the (> count 1)
            ;; exclusivity check above, and this tail used to manufacture
            ;; a silent NIL from it. That is how the QName/binary NIL of
            ;; task_4823c69c was made, and %UNORDERABLE-FOR-MINMAX is a
            ;; BLACKLIST: a type it has never heard of still lands here.
            ;; Refuse loudly so the next unlisted type is a message, not
            ;; a mystery. (Residue, stated honestly: a SINGLE unknown
            ;; item still leaks through the single-item short-circuit
            ;; above — only multi-item sequences reach this tail.)
            (coded-error "err:FORG0006 — fn:~:[max~;min~]: no item in the ~
                    sequence belongs to an orderable type family"
                   (eq comparison-fn #'<)))))))

(defun %min-max-40 (seq collation want name)
  "spec:fn-40#func-max “fn:max” (WANT 1) / spec:fn-40#func-min “fn:min” (WANT -1): `Any item in
   $values that is an instance of xs:untypedAtomic is first cast to
   xs:double'; a NaN is the answer; else the items are compared by
   fn:compare($a, $b, $collation) — its 4.0 total order — and the result
   is an item OF THE SEQUENCE, never a promoted copy (`when these
   functions are applied to a sequence of xs:integer or xs:decimal values,
   the result is an xs:integer or xs:decimal', the change note, PR 881).
   Two items of different fn:compare families are err:FORG0006.

   LEFT TO RIGHT, as the corpus reads the rules: each item is cast when it
   is reached, so a NaN met first answers before a later item can fail
   (QT4 K-SeqMAXFunc-21a `max((xs:float(\"NaN\"), 1, \"a string\"))' is
   NaN) while the same items the other way round fail first (-22,
   FORG0006; -24, an uncastable untypedAtomic, FORG0001); an untypedAtomic
   \"NaN\" is NaN once cast (-16). Comparability is decided by family
   BEFORE fn:compare is asked, so its own errors — an unsupported
   collation's FOCH0002 — are not mistaken for FORG0006."
  (let ((best nil) (best-family nil) (started nil))
    (dolist (raw (atomize-to-sequence seq) best)
      (let ((x (%cast-untyped-for-aggregate raw)))
        (cond ((xn:nan-p x) (return x))
              ((not started) (setf best x best-family (%compare-family x) started t))
              (t (let ((family (%compare-family x)))
                   (unless (and family (eq family best-family))
                     (coded-error "err:FORG0006 — fn:~a: ~A and ~A are not mutually comparable"
                            name (cl-xml-vocabularies/types:xpath-type-of best)
                            (cl-xml-vocabularies/types:xpath-type-of x)))
                   (when (eql (fn:|compare| best x collation) (- want))
                     (setf best x)))))))))

(defun fn:|min| (seq &optional collation)
  "fn:min($arg as xs:anyAtomicType*, $collation?) => xs:anyAtomicType?
   Under a 4.0 host, %MIN-MAX-40 (2026-10-12)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (%min-max-40 seq collation -1 "min")
      (cl-xml-vocabularies/collation:call-with-collation collation
        (lambda () (xpath-min-max-impl seq #'<)))))

(defun fn:|max| (seq &optional collation)
  "fn:max($arg as xs:anyAtomicType*, $collation?) => xs:anyAtomicType?
   Under a 4.0 host, %MIN-MAX-40 (2026-10-12)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (%min-max-40 seq collation 1 "max")
      (cl-xml-vocabularies/collation:call-with-collation collation
        (lambda () (xpath-min-max-impl seq #'>)))))

;;; --- Deep equal ---

(defun normalize-xpath-boolean (x)
  "Normalize XPath booleans: :true → t, :false → nil, else pass through."
  (cond ((eq x :true) t) ((eq x :false) nil) (t x)))

(defgeneric xpath-deep-equal-dispatch (a b)
  (:documentation "CLOS dispatch for deep-equal item comparison."))

;; Float type mismatch → not equal (xs:float ≠ xs:double)

;; Decimal (rational) vs float — coerce to the float's precision

;; Same-type numbers — compare by value

(defmethod xpath-deep-equal-dispatch ((a number) (b number))
  ;; F&O 3.1 §14.2.3: atomic items are deep-equal iff `eq` is true, and
  ;; `eq` promotes a mixed numeric pair by B.2 — the kernel's table
  ;; (CK:COMPARE-OPERANDS, the COMPARISON door since 2026-09-20 —
  ;; deep-equal is a comparison, and spec:xpath-40#id-value-comparisons “Value Comparisons” compares a mixed
  ;; decimal/double pair exactly where 3.1 widens it; under :3.1 the two
  ;; functions give the same answer): decimal with float at float precision, float
  ;; with double at double precision. One method for every numeric
  ;; pair since 2026-09-10; the six representation-specific methods it
  ;; replaced each spelled one cell of the same table.
  ;; The body is the kernel's one owner since internal record of 2026-12-15; the entries that
  ;; can see an infinity's wrapper ask it before they reach this method.
  (cl-xml-vocabularies/coercion-kernel:numeric-equal-p a b))

;; Strings — case-sensitive
(defmethod xpath-deep-equal-dispatch ((a string) (b string)) (string= a b))

;; Booleans — after normalization, t/nil
(defmethod xpath-deep-equal-dispatch ((a (eql t)) (b (eql t))) t)
(defmethod xpath-deep-equal-dispatch ((a null) (b null)) t)

;; DateTime/Date/Time — apply implicit timezone if one side has tz and other doesn't
(defun datetime-to-seconds-with-implicit-tz (dt)
  "Convert datetime to seconds, applying implicit timezone when tz is nil.

   F&O §9.4: a value with no timezone is placed on the timeline USING
   THE IMPLICIT TIMEZONE. Deep-equal has always done this; subtraction
   and comparison did not, and read an absent timezone as Z — which is
   why the two disagreed for any implicit timezone but UTC. Exported
   so there is one definition of \"where on the timeline is this\"
   rather than one per operator."
  (let* ((secs (cl-xml-vocabularies/datetime:any-datetime-to-seconds dt))
         (tz (cl-xml-vocabularies/datetime:dt-timezone dt)))
    (if tz
        secs
        ;; No timezone: apply implicit timezone (minutes east of UTC)
        (- secs (* (get-implicit-timezone-minutes) 60)))))

(defun instant-equal-p (a b)
  "Are the xs:dateTime, xs:date or xs:time values A and B (one type) the same
   instant? THE ONE SAMENESS of the timeline, a value without a timezone placed
   by the implicit timezone (DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ). Asked by
   eq and ne (EVAL's XPATH-EQUAL-P methods), fn:index-of and
   fn:distinct-values (XPATH-VALUES-EQUAL), fn:deep-equal and SPARQL's `='.
   Until 2026-12-15 every door but deep-equal read an absent timezone as Z
   (DT:DATETIME-EQUAL-P), so at an implicit timezone of -05:00
   xs:dateTime('2000-01-01T05:00:00Z') eq xs:dateTime('2000-01-01T00:00:00')
   was false while subtraction answered PT0S."
  (= (datetime-to-seconds-with-implicit-tz a)
     (datetime-to-seconds-with-implicit-tz b)))

(defun instant-less-p (a b)
  "Is the xs:dateTime, xs:date or xs:time value A before B (one type) on the
   timeline? THE ONE ORDER of instants, by the reader INSTANT-EQUAL-P uses.
   Asked by lt, le, gt and ge (EVAL's XPATH-LESS-P methods, so xsl:sort too),
   fn:min and fn:max, and SPARQL's ordering; fn:compare and the sort family
   reach the same reader through %COMPARE-ATOMIC-40. Until 2026-12-15 lt read
   an absent timezone as Z (DT:DATETIME-LESS-P) and fn:min/max had a third
   reading of their own (DT:DATETIME-TOTAL-SECONDS and its siblings)."
  (< (datetime-to-seconds-with-implicit-tz a)
     (datetime-to-seconds-with-implicit-tz b)))

(defmethod xpath-deep-equal-dispatch
    ((a cl-xml-vocabularies/datetime:xpath-datetime)
     (b cl-xml-vocabularies/datetime:xpath-datetime))
  (instant-equal-p a b))

(defmethod xpath-deep-equal-dispatch
    ((a cl-xml-vocabularies/datetime:xpath-date)
     (b cl-xml-vocabularies/datetime:xpath-date))
  (instant-equal-p a b))

(defmethod xpath-deep-equal-dispatch
    ((a cl-xml-vocabularies/datetime:xpath-time)
     (b cl-xml-vocabularies/datetime:xpath-time))
  (instant-equal-p a b))

;; Duration. DATETIME-EQUAL-P was here until the review that built
;; this comment (2026-08-24, declared-domain-tables item 4) — it
;; routes through ANY-DATETIME-TO-SECONDS, whose ETYPECASE has no
;; xpath-duration case, so `xs:duration('P1Y1D') deep-equal
;; xs:duration('P1Y1D')` crashed the engine outright on every
;; duration, self-comparison included. A copy-paste from the
;; date/time methods immediately above, never exercised: no gate
;; suite calls fn:deep-equal on a duration. DURATION-EQUAL-P is the
;; comparator XPATH-VALUE-COMPARE and XPATH-VALUES-EQUAL both already
;; use for this family.
(defmethod xpath-deep-equal-dispatch
    ((a cl-xml-vocabularies/datetime:xpath-duration)
     (b cl-xml-vocabularies/datetime:xpath-duration))
  (cl-xml-vocabularies/datetime:duration-equal-p a b))

;; gDay/gMonth (and gYear/gYearMonth/gMonthDay/QName/binary) deep-equal
;; through XPATH-SPECIAL-EQ's catch-all now (review of item 4,
;; 2026-08-24) -- dedicated methods here duplicated it with the
;; identical comparator, one more place the g-family fix would have
;; needed carrying separately. Deleted rather than kept as a
;; redundant-but-harmless second home for the same truth.

;; Collation threading — fn:deep-equal's third argument applies all the
;; way down into array members and map values. Rather than change the
;; CLOS dispatch signature, we use a dynamic variable the top-level
;; fn:deep-equal binds.
(defvar *deep-equal-collation-strength* nil
  "Collation strength in effect for the current deep-equal call, or NIL
   for codepoint equality. Propagates into nested array/map comparisons.")

(defstruct (deep-equal-options (:conc-name deo-) (:constructor %make-deep-equal-options))
  "fn:deep-equal's 4.0 $options map, read once (DEEP-EQUAL-OPTIONS-FROM-MAP)
   — spec:fn-40#func-deep-equal “fn:deep-equal”'s option table, each slot its option
   with the table's default. The collation is not here: it is
   *DEEP-EQUAL-COLLATION-STRENGTH*, as for the 3.1 string argument. DEBUG
   is read and has no effect (`implementation-dependent format and …
   destination'). Added 2026-10-17 (afl-fa FA4a)."
  base-uri comments id-property idrefs-property ignore-empty-entries
  in-scope-namespaces items-equal map-order namespace-prefixes nilled-property
  (normalization-form "") (ordered t) processing-instructions timezones
  type-annotations (type-variety t) (typed-values t) unordered-elements
  (whitespace "preserve"))

(defvar *deep-equal-options* nil
  "The DEEP-EQUAL-OPTIONS of the fn:deep-equal call in progress when it was
   given a 4.0 options map, else NIL. NIL is the 3.1 comparison exactly as
   it was; non-NIL, each decision of spec:fn-40#func-deep-equal “fn:deep-equal” that an
   option governs consults it — the item callback and atomic rules
   (DEEP-EQUAL-ITEM-WITH-COLLATION), map entries (the map method),
   nodes (DEEP-EQUAL-NODES-40-P) — at every level of the recursion: `where
   a recursive call on fn:deep-equal is made, this is assumed to use the
   same values of $options as the original call'. Bound by FN:|deep-equal|.
   Added 2026-10-17 (afl-fa FA4a).")

(defvar *deep-equal-pending* nil
  "The collector of the DEEP-EQUAL-WALK in progress — a cons whose car
   holds, most recent first, the comparisons the step being run DEFERRED
   (DEEP-EQUAL-LATER) — or NIL outside a walk. Bound once a walk; the
   walk empties it before each step. Added by internal record of 2026-11-28 (decision of 2026-11-27):
   until then each level of nested arrays, maps or elements was a level of
   the control stack, and 3,440 nested arrays ended the image.")

(defun deep-equal-walk (fn a b)
  "Run the comparison (FN A B) and every comparison it defers, on a heap
   worklist, never deeper on the control stack than one step: true when
   every one answered true, false at the FIRST that answered false, which
   stops the walk. A step's deferrals (DEEP-EQUAL-LATER) are put on top
   of the worklist in the order the step made them, so they are popped in
   the order the recursion they replace visited them — depth first, left
   to right — and the same comparisons run in the same order, an error
   raised where the recursion raised it. A work item is (FN A . B)."
  (let* ((holder (list nil))
         (*deep-equal-pending* holder)
         (stack '()))
    (and (funcall fn a b)
         (loop
           (setf stack (nreconc (car holder) stack)
                 (car holder) nil)
           (when (null stack) (return t))
           (let ((work (pop stack)))
             (unless (funcall (car work) (cadr work) (cddr work))
               (return nil)))))))

(defun deep-equal-later (fn a b)
  "The comparison (FN A B), from a CONJUNCTIVE position of a deep-equal
   step (its answer is AND-ed with the step's own): inside a walk it is
   deferred onto the walk's worklist and answers true for now (its own
   answer stops the walk when it comes); outside one it is run at once, in
   a walk of its own. A disjunctive position (SOME over attributes, a
   permutation) never defers: it calls an entry,
   DEEP-EQUAL-ITEM-WITH-COLLATION or DEEP-EQUAL-AS-SEQUENCES-P, whose walk
   is its own."
  (let ((holder *deep-equal-pending*))
    (if holder
        (progn (push (list* fn a b) (car holder)) t)
        (deep-equal-walk fn a b))))

(defun deep-equal-options-from-map (map)
  "MAP, fn:deep-equal's 4.0 $options, as (values DEEP-EQUAL-OPTIONS
   COLLATION): spec:fn-40#func-deep-equal “fn:deep-equal”'s option table read under the
   option parameter conventions (%OPTIONS-MAP-40: an undescribed key is
   XPTY0004 under 4.0; %OPTION-BOOLEAN / %OPTION-STRING: a value of the
   wrong type is XPTY0004). `items-equal' is `fn($item1 as item(), $item2
   as item()) as xs:boolean?' — a function of LOWER arity is coerced to
   it, ignoring the arguments it has no parameter for (XPath 4.0's
   function coercion; DEEP-EQUAL-CALLBACK passes only those) — and
   `unordered-elements'
   `xs:QName*': any other value is XPTY0004 too. COLLATION is the option's
   string or NIL."
  (let* ((fname "fn:deep-equal")
         (opts (%options-map-40 map "deep-equal" fname))
         (items-equal (%option-value opts "items-equal"))
         ;; `xs:QName*', converted by the converter every option shares (%OPTION-COERCED):
         ;; [q] and [[q]] are q, [] none, an xs:untypedAtomic or a node XPTY0117 (the type
         ;; is namespace-sensitive), a map or a function FOTY0013. Until 2026-12-06 the
         ;; value was unwrapped and checked by hand: an array, an untyped value, a map
         ;; XPTY0004 (internal record of 2026-12-06, decision of 2026-12-06)
         (unordered (let ((v (%option-coerced opts "unordered-elements" "xs:QName*" fname)))
                      (mapcar #'xt:unwrap (if (listp v) v (list v))))))
    (when (and items-equal
               (not (and (xpath-function-item-p items-equal)
                         (<= (xpath-function-item-arity items-equal) 2))))
      (coded-error "err:XPTY0004 — ~a: the option \"items-equal\" must be a function of arity 2 or less, not ~s"
             fname items-equal))
    (unless (every #'xpath-qname-p unordered)
      (coded-error "err:XPTY0004 — ~a: the option \"unordered-elements\" must be xs:QName*" fname))
    (flet ((flag (name default) (%option-boolean opts name fname default)))
      ;; read for its type alone: it changes no answer
      (flag "debug" nil)
      (values
       (%make-deep-equal-options
        :base-uri (flag "base-uri" nil) :comments (flag "comments" nil)
        :id-property (flag "id-property" nil) :idrefs-property (flag "idrefs-property" nil)
        :ignore-empty-entries (flag "ignore-empty-entries" nil)
        :in-scope-namespaces (flag "in-scope-namespaces" nil)
        :items-equal items-equal :map-order (flag "map-order" nil)
        :namespace-prefixes (flag "namespace-prefixes" nil)
        :nilled-property (flag "nilled-property" nil)
        :normalization-form (or (%option-string opts "normalization-form" fname) "")
        :ordered (flag "ordered" t)
        :processing-instructions (flag "processing-instructions" nil)
        :timezones (flag "timezones" nil) :type-annotations (flag "type-annotations" nil)
        :type-variety (flag "type-variety" t) :typed-values (flag "typed-values" t)
        :unordered-elements unordered
        :whitespace (or (%option-string opts "whitespace" fname '("preserve" "strip" "normalize"))
                        "preserve"))
       (%option-string opts "collation" fname)))))

(defun deep-equal-strings-p (s1 s2)
  "spec:fn-40#func-deep-equal “fn:deep-equal”'s equal-strings under *DEEP-EQUAL-OPTIONS*:
   `If the whitespace option is set to normalize, then each string is
   processed by calling the fn:normalize-space function. If the
   normalization-form option is a non-empty string, each string is then
   normalized by calling the fn:normalize-unicode function … The two
   strings are then compared for equality under the requested collation.'"
  (let ((o *deep-equal-options*))
    (flet ((prepared (s)
             (let ((s (if (equal (deo-whitespace o) "normalize") (fn:|normalize-space| s) s)))
               (if (plusp (length (deo-normalization-form o)))
                   (fn:|normalize-unicode| s (deo-normalization-form o))
                   s))))
      (cl-xml-vocabularies/collation:collation-equal-p
       (prepared s1) (prepared s2) *deep-equal-collation-strength*))))

(defun deep-equal-callback (x y)
  "The items-equal option's verdict on X and Y as (values DECIDED-P
   ANSWER). spec:fn-40#func-deep-equal “fn:deep-equal”: `The two items are first compared
   using the function supplied in the items-equal option. If this returns
   true then the items are deep-equal. If it returns false then the items
   are not deep-equal. If it returns the empty sequence … the two items are
   deep-equal if one or more of the following conditions are true' — so an
   empty answer, or no function, decides nothing."
  (let ((f (and *deep-equal-options* (deo-items-equal *deep-equal-options*))))
    (if (null f)
        (values nil nil)
        (let* ((r (let ((*deep-equal-pending* nil))
                    ;; the user's function sees no walk's deferral: a
                    ;; comparison it makes is its own (internal record of 2026-11-28)
                    (invoke-function-item
                     f (subseq (list x y) 0 (xpath-function-item-arity f)))))
               (v (xt:unwrap (if (and (consp r) (null (cdr r))) (car r) r))))
          (cond ((null v) (values nil nil))
                ((member v '(t :true)) (values t t))
                ((eq v :false) (values t nil))
                (t (coded-error "err:XPTY0004 — fn:deep-equal: the items-equal function returned ~s, not xs:boolean?"
                          r)))))))

(defun deep-equal-atomics-40-p (x y)
  "spec:fn-40#func-deep-equal “fn:deep-equal”'s rule for two atomic items X and Y (as
   supplied, before unwrapping) under *DEEP-EQUAL-OPTIONS*: `Either the
   type-annotations option is false, or both atomic items have the same
   type annotation' (the annotation as fn:type-of spells it,
   %ITEM-TYPE-STRING); strings, xs:untypedAtomic and xs:anyURI by
   equal-strings (DEEP-EQUAL-STRINGS-P), anything else as fn:compare
   would, and `If $i1 and $i2 are not comparable … the function returns
   false; it does not report an error'; with namespace-prefixes, two
   QNames `with the same namespace prefix'; with timezones, two date/time
   values `Neither … has a timezone component', or `Both … have a timezone
   component and the timezone components are equal'."
  (let ((o *deep-equal-options*)
        (ux (normalize-xpath-boolean (xt:unwrap x)))
        (uy (normalize-xpath-boolean (xt:unwrap y))))
    (flet ((zoned-p (v) (typep v '(or cl-xml-vocabularies/datetime:xpath-datetime
                                      cl-xml-vocabularies/datetime:xpath-date
                                      cl-xml-vocabularies/datetime:xpath-time
                                      cl-xml-vocabularies/datetime:xpath-gday
                                      cl-xml-vocabularies/datetime:xpath-gmonth
                                      cl-xml-vocabularies/datetime:xpath-gyear
                                      cl-xml-vocabularies/datetime:xpath-gyearmonth
                                      cl-xml-vocabularies/datetime:xpath-gmonthday))))
      (and (or (not (deo-type-annotations o))
               (string= (%item-type-string x) (%item-type-string y)))
           (if (and (stringp ux) (stringp uy))
               (deep-equal-strings-p ux uy)
               (ignore-errors
                (cond ((and (xn:nan-p ux) (xn:nan-p uy)) t)
                      ;; two numbers, the ITEMS to the one owner (internal record of 2026-12-15)
                      ((cl-xml-vocabularies/coercion-kernel:numeric-pair-p ux uy)
                       (cl-xml-vocabularies/coercion-kernel:numeric-equal-p x y))
                      (t (xpath-deep-equal-dispatch ux uy)))))
           (or (not (deo-namespace-prefixes o))
               (not (and (xpath-qname-p ux) (xpath-qname-p uy)))
               (string= (xpath-qname-prefix ux) (xpath-qname-prefix uy)))
           (or (not (deo-timezones o))
               (not (and (zoned-p ux) (zoned-p uy)))
               (equal (cl-xml-vocabularies/datetime:dt-timezone ux)
                      (cl-xml-vocabularies/datetime:dt-timezone uy)))))))

;; XPath 3.1: arrays compared member-by-member, each member as a sequence.
;; String is a subclass of vector in CL, but the (string string) method
;; above is more specific and pre-empts this one.

(defmethod xpath-deep-equal-dispatch ((a vector) (b vector))
  ;; the members DEFERRED in order (DEEP-EQUAL-LATER), the kinds and sizes
  ;; checked first: inside a walk each level of nesting costs heap, not
  ;; stack (internal record of 2026-11-28)
  (cond
    ;; One-sided strings: can't be deep-equal to a non-string vector
    ((or (stringp a) (stringp b)) nil)
    ((/= (length a) (length b)) nil)
    (t (loop for i from 0 below (length a)
             always (deep-equal-later #'deep-equal-sequences-step (aref a i) (aref b i))))))

;; XPath 3.1 map key equality: two keys are the "same key" if they
;; compare equal per the xs:anyAtomicType equality rules — so
;; map{1:x} and map{1.0e0:x} share the same key, even though CL
;; hash-tables keyed on #'equal would treat 1 ≠ 1.0d0.

(defun same-map-key-p (a b)
  "fn:deep-equal's map-key comparison: the map layer's own same-key test
   (XM:*MAP-KEY-TEST*, MAP:SAME-KEY-P over CANONICAL-KEY), the one
   map:contains, map:get and fn:atomic-equal ask — op:same-key under 3.1,
   fn:atomic-equal under 4.0 (spec:fn-31#func-same-key “op:same-key”:
   `Unlike the eq operator, this comparison has no dependency on the
   implicit timezone'; spec:fn-40#func-atomic-equal “fn:atomic-equal”).
   The hook, not a call: this package loads below the map layer, which
   installs it.

   Until internal record of 2026-12-18 this was its own dispatch, the `FOURTH independent
   hand-rolled equality dispatch' its docstring of 2026-08-24 named, and
   the census found it apart from map:contains on 8 of 138 cells: a
   dateTime, date or time compared by LEXICAL FORM, so 12:00:00Z and
   13:00:00+01:00 — one instant, both with a timezone, the same key by
   op:same-key's `Both $k1 and $k2 have a timezone' and fn:deep-equal —
   were two keys; and a Gregorian value fell to the value dispatch, which
   places a timezone-less one under the implicit timezone, so
   xs:gYear('2008') and xs:gYear('2008Z') were one key where `Neither has a
   timezone / Both have' makes them two. CANONICAL-KEY answered all of
   them as op:same-key does (QT3 fn-deep-equal-maps-16's case among them:
   a value and its implicit-timezone adjustment are two keys)."
  (funcall xm:*map-key-test* a b))

(defun find-map-entry (map key)
  "Return (values val present-p) for any key in MAP that is same-key as KEY."
  (xm:do-map (k v map (values nil nil))
    (when (same-map-key-p k key)
      (return (values v t)))))

(defun deep-equal-map-entry-step (entry b)
  "One entry ENTRY, (KEY . VALUE), of the first map against the map B, a
   deep-equal walk's step (3.1, no options map): B has an entry of the
   same key (FIND-MAP-ENTRY) and its value is deep-equal, as sequences, to
   VALUE."
  (multiple-value-bind (vb present) (find-map-entry b (car entry))
    (and present (deep-equal-sequences-step (cdr entry) vb))))

(defun deep-equal-map-entry-40-step (entry eb)
  "One significant entry ENTRY, (KEY . VALUE), of the first map against
   EB, the second map's significant entries, a deep-equal walk's step
   under *DEEP-EQUAL-OPTIONS* (DEEP-EQUAL-MAPS-40-P): an entry of the same
   key (SAME-MAP-KEY-P) whose value is deep-equal, as sequences, to
   VALUE."
  (let ((other (find (car entry) eb :key #'car :test #'same-map-key-p)))
    (and other (deep-equal-sequences-step (cdr entry) (cdr other)))))

(defun deep-equal-map-order-step (ea eb)
  "The map-order option's condition over two maps' significant entries EA
   and EB, a deep-equal walk's step run after every entry's
   (DEEP-EQUAL-MAPS-40-P): the keys in the same order."
  (every (lambda (x y) (same-map-key-p (car x) (car y))) ea eb))

;; XPath 3.1: maps compared as unordered key→value mappings.
;; Same entry count, same keys (via same-map-key-p), values deep-equal
;; (as sequences, with the active collation).

(defun deep-equal-maps-40-p (a b)
  "Two maps under *DEEP-EQUAL-OPTIONS*, spec:fn-40#func-deep-equal “fn:deep-equal”: `we
   consider an entry in a map to be significant unless (a) the
   ignore-empty-entries option is true, and (b) the entry is a key-value
   pair whose value part is the empty sequence. Both maps have the same
   number of significant entries. For every significant entry in the first
   map, there is a significant entry in the second map that: has the same
   key … and has the same associated value … Either map-order is false, or
   the signficant entries in both maps appear in the same order'."
  (let ((ignore-empty (deo-ignore-empty-entries *deep-equal-options*)))
    (flet ((significant (m)
             (let ((entries '()))
               (xm:do-map (k v m)
                 (unless (and ignore-empty (null (as-deep-equal-sequence v)))
                   (push (cons k v) entries)))
               (nreverse entries))))
      (let ((ea (significant a)) (eb (significant b)))
        ;; each entry, then the order, DEFERRED in that order
        ;; (DEEP-EQUAL-LATER; internal record of 2026-11-28)
        (and (= (length ea) (length eb))
             (every (lambda (entry) (deep-equal-later #'deep-equal-map-entry-40-step entry eb))
                    ea)
             (or (not (deo-map-order *deep-equal-options*))
                 (deep-equal-later #'deep-equal-map-order-step ea eb)))))))

(defmethod xpath-deep-equal-dispatch ((a xm:xdm-map) (b xm:xdm-map))
  ;; under a 4.0 options map, DEEP-EQUAL-MAPS-40-P (afl-fa FA4a)
  (if *deep-equal-options*
      (deep-equal-maps-40-p a b)
      ;; the size first, then each entry DEFERRED in the map's order
      ;; (DEEP-EQUAL-LATER; internal record of 2026-11-28)
      (and (= (xm:map-size a) (xm:map-size b))
           (xm:do-map (k va a t)
             (unless (deep-equal-later #'deep-equal-map-entry-step (cons k va) b)
               (return nil))))))

;; Cross-type: array vs non-array (and map vs non-map) are never deep-equal.
;; These methods keep cross-type pairings from falling through to the
;; generic (equal a b) fallback, which would wrongly compare by identity.
(defmethod xpath-deep-equal-dispatch ((a vector) (b t))
  (if (stringp a) (equal a b) nil))
(defmethod xpath-deep-equal-dispatch ((a t) (b vector))
  (if (stringp b) (equal a b) nil))

(defmethod xpath-deep-equal-dispatch ((a xm:xdm-map) (b t)) nil)

(defmethod xpath-deep-equal-dispatch ((a t) (b xm:xdm-map)) nil)

;; Default fallback. Tries XPATH-SPECIAL-EQ first (item 4 of
;; declared-domain-tables, 2026-08-24): xs:gYear, xs:gYearMonth and
;; xs:gMonthDay have NO dedicated method above -- only gDay and gMonth
;; do, an inconsistent partial fix predating this file's gap-31 note
;; -- so two DISTINCT, content-equal gYear structs fell through to
;; EQUAL, which degrades to EQL for structures: `deep-equal(xs:gYear
;; ('2020'), xs:gYear('2020'))` was FALSE for values that are equal by
;; every other measure, including the eq OPERATOR. Same for xs:QName,
;; which had no method here at all. The gDay/gMonth/hexBinary/
;; base64Binary methods that used to sit above (dedicated, but
;; identical to XPATH-SPECIAL-EQ's own arms) are gone -- deleted in
;; the review, not left as a redundant second home -- so ALL of
;; g-family/binary/QName now go through this ONE catch-all, which is
;; the SAME function XPATH-VALUE-COMPARE and XPATH-VALUES-EQUAL use.
(defmethod xpath-deep-equal-dispatch (a b)
  (multiple-value-bind (answer matched) (xpath-special-eq a b)
    (if matched answer (equal a b))))

(defun deep-equal-as-sequences-p (a b)
  "Deep-equal where each operand is coerced to a sequence first.
   Used for array members and map values (each is a sequence in 3.1).
   Uses AS-DEEP-EQUAL-SEQUENCE so nested arrays/maps remain single items.
   Honors *DEEP-EQUAL-COLLATION-STRENGTH* for nested string comparisons.
   An ENTRY: a walk of its own (DEEP-EQUAL-WALK) over
   DEEP-EQUAL-SEQUENCES-STEP, so the nesting below it costs heap, not
   stack (internal record of 2026-11-28)."
  (deep-equal-walk #'deep-equal-sequences-step a b))

(defun deep-equal-sequences-step (a b)
  "A and B, each coerced to a sequence (AS-DEEP-EQUAL-SEQUENCE), of one
   length, their items compared pairwise in order — a deep-equal walk's
   step: the lengths here, each pair of items DEFERRED
   (DEEP-EQUAL-ITEM-STEP by DEEP-EQUAL-LATER). Two non-empty atoms that
   are not ranges are the one-item sequences AS-DEEP-EQUAL-SEQUENCE would
   make of them, so they are deferred as they stand, no list made — the
   common member, kept as cheap as the recursion was."
  (if (and a b (atom a) (atom b)
           (not (seq:xpath-range-p a)) (not (seq:xpath-range-p b)))
      (deep-equal-later #'deep-equal-item-step a b)
      (let ((sa (as-deep-equal-sequence a))
            (sb (as-deep-equal-sequence b)))
        (and (= (length sa) (length sb))
             (every (lambda (x y) (deep-equal-later #'deep-equal-item-step x y)) sa sb)))))

(defun deep-equal-significant-children (parent)
  "spec:fn-40#func-deep-equal “fn:deep-equal”'s significant-children($parent) under
   *DEEP-EQUAL-OPTIONS*: `Comment nodes are discarded if the option
   comments is false. Processing instruction nodes are discarded if the
   option processing-instructions is false. Adjacent text nodes are merged.
   Whitespace-only text nodes are discarded if both the following
   conditions are true: The option whitespace is set to strip or normalize;
   and The text node is not within the scope of an element that has the
   attribute xml:space=\"preserve\".' A run of one text node is that node;
   a merged run is (:TEXT . STRING), compared by its string."
  (let* ((o *deep-equal-options*)
         (strip (member (deo-whitespace o) '("strip" "normalize") :test #'equal))
         (preserved (and strip (equal (%inherited-xml-attribute parent "space") "preserve")))
         (out '()) (run '()))
    (flet ((flush ()
             (when run
               (let ((text (apply #'concatenate 'string
                                  (mapcar #'cl-xml-vocabularies/dom:string-value (reverse run)))))
                 (unless (and strip (not preserved)
                              (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text))
                   (push (if (rest run) (cons :text text) (first run)) out)))
               (setf run '()))))
      (dolist (c (cl-xml-vocabularies/dom:child-nodes parent))
        (case (cl-xml-vocabularies/dom:node-type c)
          (:text (push c run))
          (:comment (when (deo-comments o) (flush) (push c out)))
          (:processing-instruction (when (deo-processing-instructions o) (flush) (push c out)))
          (t (flush) (push c out))))
      (flush)
      (nreverse out))))

(defun deep-equal-permutation-p (sa sb same)
  "True when the list SB is some permutation of the list SA under the item
   comparison SAME: each item of SA takes one partner out of a pool of SB's
   items, so duplicates count (a multiset, not a set). One greedy pass
   suffices because spec:fn-40#func-deep-equal “fn:deep-equal” requires the comparison
   to be reflexive, symmetric and transitive. The one owner of both
   permutation readings: the ordered option at the top level
   (DEEP-EQUAL-SEQUENCES-40-P) and the unordered-elements option over
   significant children (DEEP-EQUAL-CHILDREN-40-P)."
  (and (= (length sa) (length sb))
       (let ((pool (copy-list sb)))
         (every (lambda (x)
                  (let ((hit (find-if (lambda (y) (funcall same x y)) pool)))
                    (when hit (setf pool (remove hit pool :count 1 :test #'eq)) t)))
                sa))))

(defun deep-equal-child-40-step (x y)
  "Two significant children X and Y (DEEP-EQUAL-CHILDREN-40-P), a
   deep-equal walk's step: a merged text run (:TEXT . STRING) meets only
   text, by equal-strings (DEEP-EQUAL-STRINGS-P); two nodes are compared
   as items (DEEP-EQUAL-ITEM-STEP)."
  (flet ((text-of (n) (cond ((consp n) (cdr n))
                            ((eq (cl-xml-vocabularies/dom:node-type n) :text)
                             (cl-xml-vocabularies/dom:string-value n)))))
    (if (or (consp x) (consp y))
        (let ((sx (text-of x)) (sy (text-of y)))
          (and sx sy (deep-equal-strings-p sx sy)))
        (deep-equal-item-step x y))))

(defun deep-equal-children-40-p (ca cb &optional unordered)
  "Two significant-children sequences (DEEP-EQUAL-SIGNIFICANT-CHILDREN)
   deep-equal: in order, or — UNORDERED, an element named in the
   unordered-elements option — `deep-equal to some permutation'
   (DEEP-EQUAL-PERMUTATION-P). A merged text run (:TEXT . STRING) meets
   only text, by equal-strings (DEEP-EQUAL-CHILD-40-STEP). In order, each
   pair is DEFERRED (DEEP-EQUAL-LATER); a permutation's tries are
   disjunctive, each a walk of its own (internal record of 2026-11-28)."
  (if unordered
      (deep-equal-permutation-p
       ca cb (lambda (x y) (deep-equal-walk #'deep-equal-child-40-step x y)))
      (and (= (length ca) (length cb))
           (every (lambda (x y) (deep-equal-later #'deep-equal-child-40-step x y)) ca cb))))

(defun deep-equal-node-properties-p (a b)
  "The conditions of spec:fn-40#func-deep-equal “fn:deep-equal” that options switch on
   for two element or attribute nodes A and B of the same kind and name:
   `Either the option namespace-prefixes is false, or both … names have the
   same prefix'; `Either the option in-scope-namespaces is false, or both
   element nodes have the same in-scope namespace bindings'; `Either the
   option type-annotations is false, or both … have the same type
   annotation'; `Either the option nilled-property is false, or both …
   have the same value for their nilled property'; `Either the option
   id-property is false, or both … nodes have the same value for their
   is-id property', and the same of idrefs-property and is-idrefs. Until
   2026-10-08 those two were read and not applied, this docstring saying no
   backend carried the properties; the evaluator's is-id judgment
   (%NODE-ID-KIND) did, for fn:id and fn:idref (internal record of 2026-10-26 S4)."
  (let ((o *deep-equal-options*)
        (element-p (eq (cl-xml-vocabularies/dom:node-type a) :element)))
    (flet ((bindings (n)
             (sort (mapcar (lambda (p) (cons p (xt:unwrap (fn:|namespace-uri-for-prefix| p n))))
                           (mapcar #'xt:unwrap (fn:|in-scope-prefixes| n)))
                   #'string< :key #'car)))
      (and (or (not (deo-namespace-prefixes o))
               (string= (xpath-qname-prefix (fn:|node-name| a)) (xpath-qname-prefix (fn:|node-name| b))))
           (or (not (and element-p (deo-in-scope-namespaces o)))
               (equal (bindings a) (bindings b)))
           (or (not (deo-type-annotations o))
               (equal (cl-xml-vocabularies/dom:type-annotation a)
                      (cl-xml-vocabularies/dom:type-annotation b)))
           (or (not (deo-id-property o))
               (eq (eq (%node-id-kind a) :id) (eq (%node-id-kind b) :id)))
           (or (not (deo-idrefs-property o))
               (eq (eq (%node-id-kind a) :idref) (eq (%node-id-kind b) :idref)))
           (or (not (and element-p (deo-nilled-property o)))
               (eq (fn:|nilled| a) (fn:|nilled| b)))))))

(defun deep-equal-element-content-40-p (a b)
  "The content of two elements A and B under *DEEP-EQUAL-OPTIONS*,
   spec:fn-40#func-deep-equal “fn:deep-equal”: `One of the following conditions is true: The
   option type-variety is false. Both nodes are annotated as having simple
   content … Both nodes are annotated as having complex content'; then
   simple content is compared by typed value when typed-values is true and
   by equal-strings of the string values when it is false, and complex
   content (`Elements annotated as xs:untyped fall into this category') by
   the significant children — `deep-equal to some permutation' of them
   when the element's name is in unordered-elements."
  (let* ((o *deep-equal-options*)
         (va (cl-xml-vocabularies/dom:element-content-variety a))
         (vb (cl-xml-vocabularies/dom:element-content-variety b))
         (simple-a (eq va :simple)) (simple-b (eq vb :simple)))
    (and (or (not (deo-type-variety o)) (eq simple-a simple-b))
         (cond ((and simple-a simple-b)
                (if (deo-typed-values o)
                    (flet ((typed (n) (let ((v (cl-xml-vocabularies/dom:typed-value-of n)))
                                        (if (eq v :empty-typed-value) nil v))))
                      (deep-equal-as-sequences-p (typed a) (typed b)))
                    (deep-equal-strings-p (cl-xml-vocabularies/dom:string-value a)
                                          (cl-xml-vocabularies/dom:string-value b))))
               ((or simple-a simple-b) nil)
               (t (deep-equal-children-40-p
                   (deep-equal-significant-children a) (deep-equal-significant-children b)
                   (let ((name (fn:|node-name| a)))
                     (find-if (lambda (q) (and (equal (xpath-qname-local-name q) (xpath-qname-local-name name))
                                               (equal (xpath-qname-namespace q) (xpath-qname-namespace name))))
                              (deo-unordered-elements o)))))))))

(defun %same-node-name-p (x y)
  "Do nodes X and Y have the same expanded name (`node-name($i1) eq
   node-name($i2)')? The prefix is no part of it."
  (and (equal (cl-xml-vocabularies/dom:local-name x) (cl-xml-vocabularies/dom:local-name y))
       (equal (or (cl-xml-vocabularies/dom:namespace-uri x) "")
              (or (cl-xml-vocabularies/dom:namespace-uri y) ""))))

(defun deep-equal-elements-40-p (a b)
  "Two element nodes under *DEEP-EQUAL-OPTIONS*, spec:fn-40#func-deep-equal “fn:deep-equal”
   fn:deep-equal: the same name; the properties options switch on
   (DEEP-EQUAL-NODE-PROPERTIES-P); `The two nodes have the same number of
   attributes, and for every attribute $a1 in $i1/@* there exists an
   attribute $a2 in $i2/@* such that node-name($a1) eq node-name($a2) and
   $a1 and $a2 are deep-equal'; and their content
   (DEEP-EQUAL-ELEMENT-CONTENT-40-P)."
  (and (%same-node-name-p a b)
       (deep-equal-node-properties-p a b)
       (let ((aa (cl-xml-vocabularies/dom:axis-attribute a))
             (ab (cl-xml-vocabularies/dom:axis-attribute b)))
         (and (= (length aa) (length ab))
              (every (lambda (x)
                       (some (lambda (y) (and (%same-node-name-p x y) (deep-equal-item-with-collation x y)))
                             ab))
                     aa)))
       (deep-equal-element-content-40-p a b)))

(defun deep-equal-attributes-40-p (a b)
  "Two attribute nodes under *DEEP-EQUAL-OPTIONS*, spec:fn-40#func-deep-equal “fn:deep-equal”
   fn:deep-equal: the same name, the properties options switch on
   (DEEP-EQUAL-NODE-PROPERTIES-P), and `Let T be true if the option
   typed-value is true and both attributes $i1 and $i2 have a type
   annotation other than xs:untypedAtomic. Then either T is true and the
   typed value of $i1 is deep-equal to the typed value of $i2, or T is
   false and the equal-strings function returns true when applied to the
   string value of $i1 and the string value of $i2.'

   Whether an attribute is xs:untypedAtomic is asked of the dom layer,
   which owns that sentinel (UNTYPED-ANNOTATION-P), not read back as a
   type name's spelling (discipline guard 28, 2026-10-18)."
  (flet ((untyped-p (n) (cl-xml-vocabularies/dom:untyped-annotation-p n)))
    (and (%same-node-name-p a b)
         (deep-equal-node-properties-p a b)
         (if (and (deo-typed-values *deep-equal-options*) (not (untyped-p a)) (not (untyped-p b)))
             (deep-equal-as-sequences-p (cl-xml-vocabularies/dom:typed-value-of a)
                                        (cl-xml-vocabularies/dom:typed-value-of b))
             (deep-equal-strings-p (cl-xml-vocabularies/dom:string-value a)
                                   (cl-xml-vocabularies/dom:string-value b))))))

(defun deep-equal-nodes-40-p (a b)
  "spec:fn-40#func-deep-equal “fn:deep-equal” for two nodes under *DEEP-EQUAL-OPTIONS*:
   the same node kind; `Either the base-uri option is false, or both nodes
   have the same value for their base URI property, or both nodes have an
   absent base URI'; documents by their significant children; elements
   (DEEP-EQUAL-ELEMENTS-40-P) and attributes (DEEP-EQUAL-ATTRIBUTES-40-P)
   by their own rules; text and comments, and processing instructions of
   the same name, by equal-strings; namespace nodes by name and codepoint
   string."
  (let ((ka (cl-xml-vocabularies/dom:node-type a)))
    (flet ((strings-p ()
             (deep-equal-strings-p (cl-xml-vocabularies/dom:string-value a)
                                   (cl-xml-vocabularies/dom:string-value b))))
      (and (eq ka (cl-xml-vocabularies/dom:node-type b))
           (or (not (deo-base-uri *deep-equal-options*))
               (equal (xt:unwrap (fn:|base-uri| a)) (xt:unwrap (fn:|base-uri| b))))
           (ecase ka
             (:document (deep-equal-children-40-p (deep-equal-significant-children a)
                                                  (deep-equal-significant-children b)))
             (:element (deep-equal-elements-40-p a b))
             (:attribute (deep-equal-attributes-40-p a b))
             ((:text :comment) (strings-p))
             (:processing-instruction
              (and (equal (cl-xml-vocabularies/dom:local-name a) (cl-xml-vocabularies/dom:local-name b))
                   (strings-p)))
             (:namespace
              (and (equal (cl-xml-vocabularies/dom:local-name a) (cl-xml-vocabularies/dom:local-name b))
                   (string= (cl-xml-vocabularies/dom:string-value a)
                            (cl-xml-vocabularies/dom:string-value b)))))))))

(defun deep-equal-nodes-p (a b)
  "F&O 3.1 §14.2.3 fn:deep-equal for two NODES, verbatim in its parts:

     'If the two nodes are of different kinds, the result is false.'
     'If the two nodes are both document nodes, they are deep-equal if
      and only if the sequences $i1/(*|text()) and $i2/(*|text()) are
      deep-equal.'
     'If the two nodes are both element nodes, then they are
      deep-equal if and only if ... the two nodes have the same name
      ... the two nodes are both annotated as having simple content or
      both ... complex content ... the two nodes have the same number
      of attributes, and for every attribute $a1 in $i1/@* there
      exists an attribute $a2 in $i2/@* such that $a1 and $a2 are
      deep-equal ... [and] the sequences $i1/(*|text()) and
      $i2/(*|text()) are deep-equal'.
     'If the two nodes are both attribute nodes, ... same name ... and
      the typed values of the two attribute nodes are deep-equal.'
     'If the two nodes are both text nodes or comment nodes, then they
      are deep-equal if and only if their string-values are equal.'
     'If the two nodes are both processing instruction nodes or
      namespace bindings, then they are deep-equal if and only if they
      have the same name ... and their string-values are equal.'

   String values compare under the collation in force (the $collation
   argument, or the default): 'The $collation argument ... is used
   when comparing strings'. Untyped text, so the 'typed value' of an
   attribute is its string.

   ABSENT until 2026-09-02: XPATH-DEEP-EQUAL-DISPATCH had no node arm,
   so two distinct nodes fell to the (T T) method's EQUAL — identity —
   and `deep-equal(<a>x</a>, <a>x</a>)' answered false. XSLT30TS
   collations-0116 is the cell that found it (an explicit case-blind
   collation over two <word> elements), and its third cell — no
   collation, differing case, expected false — is the control."
  ;; a 4.0 options map: F&O 4.0's node rule (afl-fa FA4a, 2026-10-17)
  (when *deep-equal-options*
    (return-from deep-equal-nodes-p (deep-equal-nodes-40-p a b)))
  (let ((ka (cl-xml-vocabularies/dom:node-type a)) (kb (cl-xml-vocabularies/dom:node-type b)))
    (and (eq ka kb)
         (flet ((same-name-p ()
                  (and (equal (cl-xml-vocabularies/dom:local-name a) (cl-xml-vocabularies/dom:local-name b))
                       (equal (or (cl-xml-vocabularies/dom:namespace-uri a) "") (or (cl-xml-vocabularies/dom:namespace-uri b) ""))))
                (same-string-p ()
                  (cl-xml-vocabularies/collation:collation-equal-p
                   (cl-xml-vocabularies/dom:string-value a) (cl-xml-vocabularies/dom:string-value b) *deep-equal-collation-strength*))
                (content-nodes (n)
                  (remove-if-not (lambda (c) (member (cl-xml-vocabularies/dom:node-type c) '(:element :text)))
                                 (cl-xml-vocabularies/dom:child-nodes n))))
           (ecase ka
             (:document
              (let ((ca (content-nodes a)) (cb (content-nodes b)))
                ;; each pair DEFERRED in order (DEEP-EQUAL-LATER; internal record of 2026-11-28)
                (and (= (length ca) (length cb))
                     (every (lambda (x y) (deep-equal-later #'deep-equal-item-step x y)) ca cb))))
             (:element
              (and (same-name-p)
                   (let ((aa (cl-xml-vocabularies/dom:axis-attribute a)) (ab (cl-xml-vocabularies/dom:axis-attribute b)))
                     (and (= (length aa) (length ab))
                          (every (lambda (x) (some (lambda (y) (deep-equal-nodes-p x y)) ab)) aa)))
                   (deep-equal-element-content-p a b)))
             (:attribute (and (same-name-p) (same-string-p)))
             ((:text :comment) (same-string-p))
             ((:processing-instruction :namespace)
              (and (equal (cl-xml-vocabularies/dom:local-name a) (cl-xml-vocabularies/dom:local-name b)) (same-string-p))))))))

(defun deep-equal-element-content-p (a b)
  "The content half of F&O 3.1 §14.2.3's element rule, for elements A and
   B of the same name and attributes. The two must agree on their
   annotation's variety (DOM:ELEMENT-CONTENT-VARIETY) — `Either both nodes
   are annotated as having simple content or both nodes are annotated as
   having complex content' — and then one of:

     `Both element nodes are annotated as having simple content ..., and
      the typed value of $i1 is deep-equal to the typed value of $i2.'
     `Both element nodes have a type annotation that is a complex type
      with variety element-only, and the sequence $i1/* is deep-equal to
      the sequence $i2/*.'
     `... variety mixed, and the sequence $i1/(*|text()) is deep-equal to
      the sequence $i2/(*|text()).'
     `Both element nodes have a type annotation that is a complex type
      with variety empty.'

   Until 2026-10-09 every element took the mixed arm: an element validated
   as xs:integer equalled one validated as xs:gYear with the same text, and
   element-only, mixed and empty elements with no children were all equal
   (QT3 K2-SeqDeepEqualFunc-36, -38, -39, -42). An unvalidated element is
   mixed, so its answer is unchanged."
  (let ((variety (cl-xml-vocabularies/dom:element-content-variety a)))
    (flet ((children (n kinds)
             (remove-if-not (lambda (c) (member (cl-xml-vocabularies/dom:node-type c) kinds))
                            (cl-xml-vocabularies/dom:child-nodes n)))
           (typed-value (n)
             (let ((v (cl-xml-vocabularies/dom:typed-value-of n)))
               (if (eq v :empty-typed-value) nil v))))
      (and (eq variety (cl-xml-vocabularies/dom:element-content-variety b))
           (ecase variety
             (:simple (deep-equal-as-sequences-p (typed-value a) (typed-value b)))
             (:empty t)
             ((:element-only :mixed)
              (let* ((kinds (if (eq variety :mixed) '(:element :text) '(:element)))
                     (ca (children a kinds)) (cb (children b kinds)))
                ;; each pair DEFERRED in order (DEEP-EQUAL-LATER; internal record of 2026-11-28)
                (and (= (length ca) (length cb))
                     (every (lambda (x y) (deep-equal-later #'deep-equal-item-step x y)) ca cb)))))))))

(defun deep-equal-item-with-collation (x y)
  "Item-level comparison honoring the active deep-equal collation
   (DEEP-EQUAL-ITEM-STEP). An ENTRY: a walk of its own (DEEP-EQUAL-WALK),
   so arrays, maps and elements nested below X and Y cost heap, not
   stack — until internal record of 2026-11-28 (decision of 2026-11-27) each level was a level of the
   control stack and 3,440 nested arrays ended the image."
  (deep-equal-walk #'deep-equal-item-step x y))

(defun deep-equal-item-step (x y)
  "Item-level comparison honoring the active deep-equal collation, a
   deep-equal walk's step: the comparisons an array, map or node rule
   below it would recurse into are DEFERRED onto the walk
   (DEEP-EQUAL-LATER). Under a 4.0 options map (*DEEP-EQUAL-OPTIONS*,
   afl-fa FA4a) the items-equal callback is asked first
   (DEEP-EQUAL-CALLBACK) and two atomic items take the 4.0 rule
   (DEEP-EQUAL-ATOMICS-40-P)."
  (when *deep-equal-options*
    (multiple-value-bind (decided answer) (deep-equal-callback x y)
      (when decided (return-from deep-equal-item-step answer)))
    (flet ((atomic-p (v)
             (not (or (cl-xml-vocabularies/dom:node-p v) (xm:xdm-map-p v)
                      (and (vectorp v) (not (stringp v)))
                      (xpath-function-item-p v) (functionp v)))))
      (when (and (atomic-p (xt:unwrap x)) (atomic-p (xt:unwrap y)))
        (return-from deep-equal-item-step (deep-equal-atomics-40-p x y)))))
  (let ((strength *deep-equal-collation-strength*)
        (x-item x) (y-item y)
        ;; unwrapped FIRST, as XPATH-DEEP-EQUAL-ITEM does: a boolean of a
        ;; user type or of a complex type's simple content arrives
        ;; wrapped, and normalizing before unwrapping left it :TRUE
        ;; beside a T (2026-10-12)
        (x (normalize-xpath-boolean (xt:unwrap x)))
        (y (normalize-xpath-boolean (xt:unwrap y))))
    (cond
      ;; NaN = NaN in deep-equal
      ((and (xn:nan-p x) (xn:nan-p y)) t)
      ;; two numbers, the ITEMS to the one owner (internal record of 2026-12-15)
      ((cl-xml-vocabularies/coercion-kernel:numeric-pair-p x y)
       (cl-xml-vocabularies/coercion-kernel:numeric-equal-p x-item y-item))
      ;; Nodes — F&O 3.1 §14.2.3's structural rules (DEEP-EQUAL-NODES-P);
      ;; a node against a non-node is false by the same section.
      ((and (cl-xml-vocabularies/dom:node-p x) (cl-xml-vocabularies/dom:node-p y)) (deep-equal-nodes-p x y))
      ((or (cl-xml-vocabularies/dom:node-p x) (cl-xml-vocabularies/dom:node-p y)) nil)
      ;; String comparison under collation
      ((and strength (stringp x) (stringp y))
       (zerop (cl-xml-vocabularies/collation:collation-compare
                x y :strength strength)))
      (t (xpath-deep-equal-dispatch x y)))))

(defun xpath-deep-equal-item (a b)
  "Deep-equal comparison for single items. Case-sensitive for strings.
   Two numbers go to CK:NUMERIC-EQUAL-P AS SUPPLIED, before unwrapping
   (internal record of 2026-12-15: an xs:float infinity is typed only by its wrapper)."
  (let* ((a-item a) (b-item b)
         (a (normalize-xpath-boolean (xt:unwrap a)))
         (b (normalize-xpath-boolean (xt:unwrap b))))
    (cond
      ;; NaN = NaN under deep-equal (but NaN ≠ NaN under =)
      ((and (xn:nan-p a) (xn:nan-p b)) t)
      ((cl-xml-vocabularies/coercion-kernel:numeric-pair-p a b)
       (cl-xml-vocabularies/coercion-kernel:numeric-equal-p a-item b-item))
      (t (xpath-deep-equal-dispatch a b)))))

(defun as-deep-equal-sequence (x)
  "Coerce X to an item list for fn:deep-equal.
   Unlike AS-XPATH-SEQUENCE, a bare XPath array (CL vector) is a SINGLE
   item — the array itself — not its members spread out. Strings remain
   atomic, and only proper CL lists are treated as multi-item sequences."
  (cond ((null x) nil)
        ((seq:xpath-range-p x) (seq:materialize x))
        ((stringp x) (list x))
        ((vectorp x) (list x))           ; bare array = one item
        ((xm:xdm-map-p x) (list x))      ; bare map = one item
        ((consp x)
         (if (some #'seq:xpath-range-p x)
             (mapcan (lambda (item)
                       (if (seq:xpath-range-p item)
                           (seq:materialize item)
                           (list item)))
                     x)
             x))
        (t (list x))))

(defun fn:|collation-key| (key &optional collation)
  "fn:collation-key($key as xs:string, $collation as xs:string?) as
   xs:base64Binary — F&O 3.1 §5.3.8 @collation-key-verbatim, verbatim:

     'Given a string value and a collation, generates an internal
      value called a collation key, with the property that two
      collation keys are equal (as xs:base64Binary values) if and
      only if the two strings are equal under the specified
      collation'; and the ordering of two keys is the ordering of the
      two strings under the collation.

   ABSENT until 2026-09-02 (QT3 fn/collation-key 0 of 26; the
   tractability sheet's `absent -> fn:collation-key' row). The key is
   the collation module's own: the per-level DUCET weight vectors
   COLLATION-COMPARE consults, laid out so that octet order IS
   collation order — see COLLATION-KEY-STRING. An anyURI key is a
   string after XT:UNWRAP (F&O 3.1 §5.3.8 @anyuri-by-promotion admits xs:anyURI by promotion)."
  (let ((s (to-xpath-string key)))
    (cl-xml-vocabularies/collation:call-with-collation collation
      (lambda ()
        (xt:make-base64-binary
         (cl-xml-vocabularies/collation:collation-key-octets s))))))

(defun deep-equal-sequences-40-p (sa sb)
  "The top level of fn:deep-equal: SA and SB of the same length, pairwise
   deep-equal — or, under an options map whose ordered option is false
   (spec:fn-40#func-deep-equal “fn:deep-equal”), SB a PERMUTATION of SA under the item
   comparison (DEEP-EQUAL-PERMUTATION-P, duplicates counted).
   That section's sentence `the function returns false if and only if
   every item in the sequence $input1 is deep-equal to an item at some
   position in the sequence $input2, and vice versa' reads as a set; its
   own example (F&O 4.0 #func-deep-equal, Examples) `deep-equal((1, 1, 2,
   3), (1, 2, 3, 3), options := { 'ordered': false() })' → false() is a
   multiset, as is the unordered-elements rule's `deep-equal to some
   permutation'. David decided 2026-10-21 (the x86-64 Linux machine day2 Q01a): the
   permutation. Until then the set reading answered true there (QT4
   fo-test-fn-deep-equal-010)."
  (if (and *deep-equal-options* (not (deo-ordered *deep-equal-options*)))
      (deep-equal-permutation-p sa sb #'deep-equal-item-with-collation)
      (and (= (length sa) (length sb))
           (every #'deep-equal-item-with-collation sa sb))))

(defun fn:|deep-equal| (a b &optional collation)
  "fn:deep-equal($param1, $param2, $collation?) => xs:boolean.
   Collation propagates into nested array members and map values via
   the *deep-equal-collation-strength* dynamic variable.

   spec:fn-40#func-deep-equal “fn:deep-equal”: `$options as (xs:string | map(*))?' — `If
   it is supplied as a map, then the option parameter conventions apply.
   For backwards compatibility reasons, the $options argument can also be
   set to a string containing a collation name.' A map is read once
   (DEEP-EQUAL-OPTIONS-FROM-MAP) and bound as *DEEP-EQUAL-OPTIONS* for the
   whole comparison, its collation option taking the string's place; and
   `If the option [ordered] is set to false, the function returns false if
   and only if every item in the sequence $input1 is deep-equal to an item
   at some position in the sequence $input2, and vice versa' — read, as
   the section's own example reads it, as a permutation
   (DEEP-EQUAL-SEQUENCES-40-P; David 2026-10-21, the x86-64 Linux machine day2 Q01a).
   With no map, a 4.0 host still compares by the 4.0 rule, every option
   at its table default (a processing instruction between two text nodes
   is dropped and the text merged — QT4 K2-SeqDeepEqualFunc-20a); a 3.1
   host by the 3.1 rule, unchanged.
   Until 2026-10-17 (afl-fa FA4a) a map was atomized as a collation:
   FOTY0013 (QT4 fn/deep-equal, the 4.0 option cases)."
  (let ((map (let ((c (if (and (consp collation) (null (cdr collation))) (car collation) collation)))
               (and (xm:xdm-map-p c) c))))
    (multiple-value-bind (options collation)
        (if map
            (deep-equal-options-from-map map)
            ;; no map: under a 4.0 host, the 4.0 rule with every option at
            ;; its default; under 3.1, the 3.1 rule
            (values (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                         (%make-deep-equal-options))
                    (xt:unwrap (if (and (consp collation) (null (cdr collation)))
                                   (car collation)
                                   collation))))
      ;; `$options as (xs:string | map(*))?': anything else is the declared
      ;; type's XPTY0004 — the call door's plan admits it (the body is the
      ;; check, as fn:unparsed-text's is), and under 4.0 fn:for-each-pair
      ;; hands `deep-equal#3' a position here (QT4 for-each-pair-901)
      (unless (or (null collation) (stringp collation))
        (coded-error "err:XPTY0004 — fn:deep-equal: $options must be an xs:string or a map, not ~s"
               collation))
      (let* ((strength (cl-xml-vocabularies/collation:effective-collation-strength
                         collation))
             (*deep-equal-collation-strength* strength)
             (*deep-equal-options* options)
             (sa (as-deep-equal-sequence a))
             (sb (as-deep-equal-sequence b)))
        ;; F&O 3.1 §14.2.3 fn:deep-equal, error conditions: "A type error is
        ;; raised [err:FOTY0015] if either input sequence contains a function
        ;; item that is not a map or array." Maps and arrays are compared
        ;; below; any other function item — a named reference, an inline
        ;; function, a partial application — is refused before the
        ;; comparison, whichever position it sits in. Until 2026-09-16
        ;; `deep-equal((1,2,3,4,local:f#1), (1,2,3,4,local:f#1))' answered
        ;; false (XSLT30TS hof-054).
        ;; Under 4.0 there is no such error: spec:fn-40#func-deep-equal “fn:deep-equal”,
        ;; `Function items other than maps and arrays are compared for
        ;; equivalence (replacing the function-identity comparison of
        ;; issue 520)' — at every level, by the function-item method of
        ;; XPATH-DEEP-EQUAL-DISPATCH (EVAL::FUNCTION-ITEMS-EQUIVALENT-P).
        (unless (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
          (dolist (item (append sa sb))
            (when (or (xpath-function-item-p item) (functionp item))
              (error "err:FOTY0015 — fn:deep-equal: a function item that is ~
                      neither a map nor an array cannot be compared"))))
        (xt:xpath-bool (deep-equal-sequences-40-p sa sb))))))

(defun grouping-number-buckets (r)
  "The buckets of a real R for GROUPING-KEY-BUCKETS: its keys under BOTH
   its double and its float rounding (DISTINCT-VALUE-MEETING-KEYS, the one
   owner for fn:distinct-values), each as (:NUM . KEY). B.2 decides a pair
   at the wider of its types, so two eq numbers meet at the double (a
   decimal against a double, a float against a double) or at the float (a
   decimal against a float): every eq pair shares one bucket, though the
   relation is not transitive (decision of 2026-12-08, replacing the one
   single-float bucket under which 1 + 2^-24 as a double, rounding to 1,
   left the decimal 1.00000005960464477539062500001 it is eq to)."
  (mapcar (lambda (k) (cons :num k)) (distinct-value-meeting-keys r)))

(defun grouping-key-buckets (k)
  "The BUCKETS of an atomic grouping key K, and whether they are EXACT —
   (values BUCKETS EXACT-P), BUCKETS a list. The one owner of `which
   grouping keys can be equivalent' for XSLT's xsl:for-each-group group-by
   and group-adjacent (XSLT 3.0 §14.1) and XQuery's group by clause (XQuery
   3.1 §3.12.7), which both compare keys by fn:deep-equal — `eq` with B.2
   promotion, NaN equal to itself, strings under the collation in force, a
   timezone-less instant under the implicit timezone.

   That relation is NOT transitive across numeric precisions
   (xs:float(0.1) eq 0.1, 0.1 eq xs:double(0.1), xs:float(0.1) ne
   xs:double(0.1)), so no one hash key can BE the identity. A number has
   TWO buckets, its double and its float rounding (GROUPING-NUMBER-BUCKETS,
   decision of 2026-12-08), and every deep-equal pair shares at least one; a
   grouping looks in each and GROUPING-KEYS-EQUIVALENT-P confirms within
   them when EXACT-P is false. Where a key meets more than one group the
   callers take the FIRST in order of first appearance (XSLT 3.0 §14.5:
   `one of these groups is selected in an implementation-dependent way').
   Every other key has one bucket; EXACT-P is true where equal buckets ARE
   equal keys — strings through the collation key, instants, booleans,
   durations, names, octets.

   Moved here from XSLT's KEY-TO-HASH-KEY 2026-10-08, when XQuery's group
   by was found keying numbers by their exact value and dates by their
   lexical form — so xs:decimal('1.00000000000000001') and xs:double(1)
   were two groups, and so were a dateTime with the implicit timezone and
   one without (QT3 same-key-006, -013..-015). The Gregorian arm is new
   with the move: both callers had keyed xs:gYear and its kin by struct
   identity, so two equal values were never one group. Until 2026-12-09
   (internal record of 2026-12-09) it was GROUPING-KEY-BUCKET, one bucket, a number's at
   single-float precision."
  (flet ((one (bucket) (values (list bucket) t)))
    (cond
      ((null k) (one :empty-key))           ; empty sequence is its own bucket
      ;; a typed value buckets by what it wraps; a decimal LITERAL (the
      ;; XPATH-DECIMAL struct) by its exact value
      ((cl-xml-vocabularies/types:typed-value-p k)
       (grouping-key-buckets (cl-xml-vocabularies/types:tv-value k)))
      ((cl-xml-vocabularies/xnum:xpath-decimal-p k)
       (grouping-key-buckets (cl-xml-vocabularies/xnum:xpath-decimal-value k)))
      ;; NaN is equal to itself under deep-equal, whatever its type
      ((cl-xml-vocabularies/xnum:nan-p k) (one :nan))
      ;; Numbers, an infinity among them: the double and the float rounding
      ;; — B.2 decides any pair at one of them, so every eq pair shares a
      ;; bucket; deep-equal then separates what the buckets cannot. An
      ;; infinity had a bucket of its own until internal record of 2026-12-15, which no
      ;; decimal past the range could share although B.1 makes it equal.
      ((cl-xml-vocabularies/coercion-kernel:numeric-value-p k)
       (values (grouping-number-buckets k) nil))
      ((member k '(:true :false)) (one (cons :bool k)))
      ((xpath-qname-p k)
       (one (list :qname (xpath-qname-namespace k) (xpath-qname-local-name k))))
      ;; Strings through the COLLATION KEY of the collation in force — equal
      ;; under the collation iff equal as keys. An anyURI or untypedAtomic was
      ;; unwrapped to its string above, which is deep-equal's promotion.
      ((stringp k) (one (cons :str (cl-xml-vocabularies/collation:collation-key-string k))))
      ;; Instants: deep-equal places a timezone-less value on the timeline
      ;; under the implicit timezone, so the bucket is that instant — per
      ;; type, since a date and a dateTime (or a gYear and a gMonth) are
      ;; never deep-equal.
      ((or (typep k 'cl-xml-vocabularies/datetime:xpath-datetime)
           (typep k 'cl-xml-vocabularies/datetime:xpath-date)
           (typep k 'cl-xml-vocabularies/datetime:xpath-time)
           (gregorian-value-p k))
       (one (list :instant (type-of k) (datetime-to-seconds-with-implicit-tz k))))
      ;; Durations, and the two binaries, by the value deep-equal compares —
      ;; the same forms the map layer's CANONICAL-KEY uses.
      ((typep k 'cl-xml-vocabularies/datetime:xpath-duration)
       (one (list :duration
                  (cl-xml-vocabularies/datetime:duration-total-months k)
                  (cl-xml-vocabularies/datetime:duration-total-seconds k))))
      ;; The binary type stays in the bucket under 3.1, where a hexBinary and
      ;; a base64Binary are never deep-equal; under 4.0 they are, by octets
      ;; (%BINARY-PAIR-P). Until 2026-12-15 one bucket for both put
      ;; xs:hexBinary('00') and xs:base64Binary('AA==') in one 3.1 group.
      ((or (xt:hex-binary-p k) (xt:base64-binary-p k))
       (one (list* :octets
                   (cond ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0) :binary)
                         ((xt:hex-binary-p k) :hex)
                         (t :b64))
                   (coerce (xt:binary-octets k) 'list))))
      (t (one k)))))

(defun grouping-keys-equivalent-p (a b)
  "Are two ATOMIC grouping keys equivalent — fn:deep-equal, decided through
   GROUPING-KEY-BUCKETS: a bucket in common, and, unless the buckets are
   exact, deep-equal itself (XSLT 3.0 §14.1, XQuery 3.1 §3.12.7)."
  (multiple-value-bind (ha exact) (grouping-key-buckets a)
    (and (intersection ha (grouping-key-buckets b) :test #'equal)
         (or exact (eq :true (fn:|deep-equal| a b))))))

;;; --- Cardinality checks ---

(defun fn:|zero-or-one| (seq)
  "fn:zero-or-one($arg as item()*) => item()?
   Error if more than one item."
  (let ((s (as-xpath-sequence seq)))
    (cond ((null s) nil)
          ((null (cdr s)) (car s))
          (t (error "err:FORG0003 — fn:zero-or-one called with ~D items" (length s))))))

(defun fn:|one-or-more| (seq)
  "fn:one-or-more($arg as item()*) => item()+
   Error if empty — err:FORG0004, F&O 3.1 §14.2.3: \"A dynamic error is
   raised [err:FORG0004] if $arg is an empty sequence.\" Until 2026-09-15
   the raise carried no code, so `xsl:catch errors=\"*:FORG0004\"' did
   not catch it and the XSLT30TS's expected-error cases read it as an
   uncoded failure (sf-one-or-more-040..043, 050..053)."
  (let ((s (as-xpath-sequence seq)))
    (when (null s)
      (error "err:FORG0004 — fn:one-or-more called with an empty sequence"))
    s))

(defun fn:|exactly-one| (seq)
  "fn:exactly-one($arg as item()*) => item()
   Error if not exactly one item."
  (let ((s (as-xpath-sequence seq)))
    (cond ((null s)
           (error "err:FORG0005 — fn:exactly-one called with an empty sequence"))
          ((cdr s)
           (error "err:FORG0005 — fn:exactly-one called with ~D items" (length s)))
          (t (car s)))))

;;; --- Higher-order ---

;;; --- Higher-order function argument coercion (XPath 3.1) ---
;;;
;;; XPath 3.1 lets you pass maps and arrays where a function is expected:
;;; the map becomes $m → map:get($m, arg), the array becomes
;;; $a → array:get($a, arg). This coercion runs at the boundary of every
;;; fn: that takes a function argument — fn:for-each, fn:filter, fn:sort,
;;; fn:fold-*, etc. When proper function items (Phase 3b) land, this
;;; becomes their coercion layer too.

(defun %coercible-function-arity (f)
  "Best-effort declared arity of F (a function-item, symbol, CL
   function, map, or array), or NIL when it cannot be determined — a
   CL function with &rest/&optional/&key accepts a range, not a fixed
   count, so NIL means 'no arity to conflict with', not 'zero'.
   Shared with FN:FUNCTION-ARITY's own introspection, which stops at
   &rest only; this one is stricter because it feeds a REFUSAL, not a
   report — an &optional CL function passed as a stricter-looking
   XPath action is not this check's business to reject.

   A map or array used AS a function item has a well-defined XPath
   3.1 arity of exactly 1 (§3.11: item()->item()* / xs:integer->
   item()*) — passing one where a 2-argument action is required
   (`for-each-pair(..., a-map)`) is exactly as much an arity mismatch
   as passing a 1-arg named function reference."
  (cond
    ((xpath-function-item-p f) (xpath-function-item-arity f))
    ((and (symbolp f) (fboundp f)) (%coercible-function-arity (symbol-function f)))
    ((functionp f)
     (let ((args (host:function-lambda-list f)))
       (if (intersection args '(&rest &optional &key))
           nil
           (length args))))
    ((xm:xdm-map-p f) 1)
    ((and (vectorp f) (not (stringp f))) 1)
    (t nil)))

(defun function-result-as-boolean (v &optional empty-is-false)
  "Apply the FUNCTION CONVERSION RULES to V, one call's result from a
   higher-order function whose function parameter is declared
   `as xs:boolean`. Returns CL T or NIL; raises err:XPTY0004 when V is
   not convertible.

   EMPTY-IS-FALSE is the F&O 4.0 return type `as xs:boolean?' (afl-f4,
   2026-10-11): every 4.0 predicate callback — fn:index-where,
   fn:take-while, fn:every, fn:partition and the rest — declares it, and
   each says `A return value of () from the predicate function is treated
   as false.' The optional occurrence admits exactly the empty sequence
   AFTER atomization, so it is decided below at the cardinality check and
   nowhere else: a two-item result is still XPTY0004.

   F&O 3.0 §16.2.2 (fn:filter), Error Conditions, verbatim — the code
   shape below is this sentence:

     \"As a consequence of the function signature and the function
      calling rules, a type error occurs if the supplied function $f
      returns anything other than a single xs:boolean item; there is
      no conversion to an effective boolean value.\"

   and its Notes, in case the first sentence left room:

     \"the function $F is required to return a boolean; there is no
      special treatment for numeric predicate values, and no
      conversion to an effective boolean value.\"

   So: NOT EBV. `0` is a type error here, where EBV would call it
   false — which is precisely what this engine shipped between
   2026-08-27's EBV door repair and this correction, and what
   XT:XPATH-TRUTHY did before that. Three readings, one door.

   The conversion rules still apply, which is the part `no conversion
   to an effective boolean value` does NOT rule out and which QT3
   names explicitly: `filter((1 to 20), function($i){<a>{1 - ($i mod
   2)}</a>})` (fn/filter.xml filter-006, described as \"Filter returns
   an untyped node that can be cast to boolean\") returns the even
   numbers. So the value is ATOMIZED, and an xs:untypedAtomic result
   is CAST to xs:boolean. Only untypedAtomic is cast: xs:string is
   not (filter-901, `normalize-space#1`, is XPTY0004), and no numeric
   promotion reaches xs:boolean.

   Cardinality is exactly one: the empty sequence is XPTY0004
   (filter-902, fn-filter-015) and so is a two-item sequence
   (filter-903, fn-filter-021)."
  ;; ATOMIZE FIRST, then check cardinality — that is the conversion
  ;; rules' order, and it is not cosmetic: `[true()]` is ONE item
  ;; before atomization and ONE atomic value after, while `[(1,2)]` is
  ;; one item before and TWO after. Checking cardinality first (as
  ;; this did until 2026-08-27) counted array WRAPPERS instead of the
  ;; values inside them, so a predicate returning `[true()]` was
  ;; rejected as "not a boolean" — a diagnosis that named the wrapper.
  (let* ((items (let ((s (as-xpath-sequence v)))
                  (if (listp s) s (list s))))
         (atomized (loop for it in items
                         nconc (let ((d (fn:|data| it)))
                                 (cond ((null d) nil)
                                       ((listp d) (copy-list d))
                                       (t (list d))))))
         (n (length atomized)))
    (when (and empty-is-false (zerop n))
      (return-from function-result-as-boolean nil))
    (unless (= n 1)
      (coded-error "err:XPTY0004 — function returned ~[an empty sequence~:;~:*~D items~] ~
              where a single xs:boolean is required"
             n))
    (let ((a (first atomized)))
      (cond
        ;; xs:boolean — the engine's keyword-bool convention. Bare CL
        ;; T is accepted alongside it because the EBV core's own
        ;; `(eq x t)` arm does; the convention past the xt boundary is
        ;; :true/:false (gap-32, the leaky-boolean repair) and a T
        ;; here would be an internal leak, not a user value.
        ((eq a xt:xpath-true) t)
        ((eq a xt:xpath-false) nil)
        ((eq a t) t)
        ((xt:typed-value-p a)
         (case (xt:tv-type a)
           (:boolean (not (eq (xt:tv-value a) xt:xpath-false)))
           ;; The cast step of the conversion rules. An untypedAtomic
           ;; outside xs:boolean's lexical space is FORG0001 (a failed
           ;; CAST), not XPTY0004 (a type mismatch) — the rules reach
           ;; the cast precisely because the type DID match.
           (:untypedatomic
            (let ((b (xt:xsd-boolean-lexical (xt:tv-value a))))
              (cond ((eq b xt:xpath-true) t)
                    ((eq b xt:xpath-false) nil)
                    (t (error "err:FORG0001 — cannot cast untypedAtomic ~S ~
                               to xs:boolean"
                              (xt:tv-value a))))))
           (t (%not-a-boolean a))))
        (t (%not-a-boolean a))))))

(defun %not-a-boolean (a)
  (coded-error "err:XPTY0004 — function returned ~S where a single xs:boolean ~
          is required; there is no conversion to an effective boolean value"
         a))

(defun %converted-result-p (f local occurrences)
  "Is F the call door's FUNCTION-COERCION WRAPPER (EVAL::COERCE-FUNCTION-ITEM,
   marked by its `(:coerced …)' equivalence) whose declared return type is
   xs:LOCAL with an occurrence indicator in OCCURRENCES — so that every
   result it delivers has ALREADY been converted to that type, by the
   coercion rules, inside the wrapper (internal record of 2026-11-09 S2)?

   Then a higher-order body has nothing left to judge: internal record of 2026-11-09's census
   found every refusal of such a result raised in the wrapper's own
   conversion and none by the body's check (FUNCTION-RESULT-AS-BOOLEAN,
   ENSURE-KEY-SEQUENCE, the comparator's integer test), so the body only
   READS the result. Decided once per higher-order call, from the callback.
   Any other callable — a CL function an internal caller passes, a function
   item under XPath 1.0 compatibility (no declared conversion runs there) —
   answers NIL and keeps the body's check."
  (and (xpath-function-item-p f)
       (let ((equivalence (xpath-function-item-equivalence f))
             (ret (xpath-function-item-return-type f)))
         (and (consp equivalence) (consp (first equivalence))
              (eq (first (first equivalence)) :coerced)
              (consp ret) (eq (first ret) :seq-type)
              (consp (second ret)) (eq (first (second ret)) :atomic-type)
              (equal (second (second ret)) '(:uri "http://www.w3.org/2001/XMLSchema"))
              (equal (third (second ret)) local)
              (member (third ret) occurrences)
              t))))

(defun converted-key-p (f)
  "Is F a key callback whose results the function-coercion wrapper has
   already converted to its declared `xs:anyAtomicType*' — so a key is a
   flat sequence of atomic items and ENSURE-KEY-SEQUENCE's fn:data has
   nothing to do (%CONVERTED-RESULT-P; fn:sort, array:sort, fn:highest,
   fn:lowest, fn:sort-by's records, map:build's $key)?"
  (%converted-result-p f "anyAtomicType" '(nil :? :* :+)))

(defun converted-key-list (k)
  "K, a key result the wrapper has converted to `xs:anyAtomicType*' (one
   atomic item, a list of them, or the empty sequence), as the list
   SORT-KEY-LESS-P compares: only the shape, nothing atomized."
  (cond ((null k) nil)
        ((listp k) k)
        (t (list k))))

(defvar *map-or-array-caller* nil
  "The evaluator's EVAL::CALL-MAP-OR-ARRAY, (TARGET ARG) to map:get or
   array:get of TARGET with ARG converted at the built-in door: its symbol,
   filled by the evaluator, which loads after this layer. Until internal record of 2026-12-04
   (decision of 2026-12-04) looked up by name.")

(defun coerce-to-xpath-function (f &optional expected-arity expected-return)
  "Return a CL callable for F, which may be:
     - a CL function or fboundp symbol
     - an XPath 3.1 function-item (xpath-function-item struct)
     - an XPath map or array — coerced to map:get / array:get on itself,
       the argument converted at the built-in door (EVAL::CALL-MAP-OR-ARRAY)

   EXPECTED-ARITY, when given, is the arity the CALLER is about to
   invoke the result with. F&O types every HOF's function parameter
   with a FIXED arity — function(item()) as item()* for fn:for-each,
   function(item(),item()) as item()* for fn:for-each-pair, and so on
   — so a function-item whose OWN declared arity does not match is an
   err:XPTY0004 type mismatch, not a Lisp-level funcall arity crash.
   Checked here, the ONE chokepoint every caller already routes
   through (`for-each(seq, starts-with#2)` used to reach `(funcall f
   x)` with the 2-arg `starts-with#2` and raise a raw, UNCAUGHT
   SB-INT:SIMPLE-PROGRAM-ERROR instead — 7 gate cases passing on that
   escape, the QT3 case expecting *some* error and getting one, just
   the wrong one; task_8c75f7f5, 2026-08-25, found by
   task_b55fa495's code-mismatch census). Only checked when the
   arity of F is determinable — an &optional CL function is not this
   check's business (%COERCIBLE-FUNCTION-ARITY returns NIL for it); a
   map or array IS checked, at its well-defined implicit arity of 1.

   EXPECTED-RETURN is the other half of the same rules, added
   2026-08-27 and belonging in the same place for the same reason.
   F&O types a HOF's function parameter with a RETURN type as well as
   an arity, and the function calling rules convert each call's result
   to it. Pass :BOOLEAN where the declared parameter is
   `function(...) as xs:boolean`, and the returned callable applies
   FUNCTION-RESULT-AS-BOOLEAN to every result — so `filter(1 to 3,
   function($x){0})` is err:XPTY0004 and not an empty sequence.

   ENUMERATED, not assumed (F&O 3.0 §16.2 + 3.1 §17.3): exactly TWO
   functions in this engine declare an xs:boolean function-return —
   fn:filter and array:filter. Every other HOF here takes `as item()*`
   (for-each, for-each-pair, fold-left, fold-right, map:for-each) or
   `as xs:anyAtomicType*` (fn:sort, array:sort), and neither is a
   boolean constraint. So :BOOLEAN is the only value this parameter
   currently takes, and it is a keyword rather than a flag because the
   sort key's atomic-type constraint is the obvious next one."
  (when expected-arity
    (let ((actual (%coercible-function-arity f)))
      (when (and actual (/= actual expected-arity))
        (coded-error "err:XPTY0004 — function item has arity ~D, expected arity ~D"
               actual expected-arity))))
  (let ((base
          (cond ((functionp f) f)
                ((and (symbolp f) (fboundp f)) (symbol-function f))
                ((xpath-function-item-p f)
                 ;; Wrap so callers that funcall the returned value get
                 ;; the same shape regardless of whether F is a CL
                 ;; function or an XPath 3.1 function-item with an IR
                 ;; body.
                 (lambda (&rest args) (invoke-function-item f args)))
                ;; A map or an array is map:get / array:get with itself as
                ;; the first argument (XPath 3.1 #id-map-lookup,
                ;; #id-array-lookup), its one argument converted by that
                ;; built-in's declared type at the built-in door:
                ;; EVAL::CALL-MAP-OR-ARRAY, which a dynamic call reaches
                ;; too. Until internal record of 2026-11-09 S2 a map looked up the raw argument
                ;; and an array raised a Lisp SIMPLE-ERROR for every
                ;; non-integer, xs:untypedAtomic('1') included. The
                ;; evaluator loads after this layer and fills
                ;; *MAP-OR-ARRAY-CALLER*.
                ((or (xm:xdm-map-p f) (and (vectorp f) (not (stringp f))))
                 (let ((call (symbol-function *map-or-array-caller*)))
                   (lambda (x) (funcall call f x))))
                (t (error "cannot coerce ~S to a function" f)))))
    ;; The conversion is per CALL, not per coercion: fn/filter.xml's
    ;; fn-filter-017 returns 0 from a branch that is never taken and
    ;; expects all ten items back, while fn-filter-018 takes the same
    ;; branch once and expects XPTY0004. A check on the function's
    ;; DECLARED type would fail both or neither; only converting each
    ;; actual result tells them apart. (The pair that DOES want the
    ;; static answer, fn-filter-016/019/022, carries
    ;; `feature="staticTyping"`, which this engine does not claim.)
    ;;
    ;; …EXCEPT WHERE THE WRAPPER HAS ALREADY CONVERTED IT (internal record of 2026-11-09 S2). A
    ;; callback that reached the body through the call door is function
    ;; coercion's wrapper, whose result is the coercion rules' xs:boolean
    ;; (a node whose value is `true' included); the body then only reads the
    ;; keyword (%CONVERTED-RESULT-P). FUNCTION-RESULT-AS-BOOLEAN stays the
    ;; check for any other callable.
    (ecase (or expected-return :none)
      (:none base)
      (:boolean (if (%converted-result-p f "boolean" '(nil))
                    (lambda (&rest args) (eq (apply base args) xt:xpath-true))
                    (lambda (&rest args)
                      (function-result-as-boolean (apply base args)))))
      ;; F&O 4.0's predicate callbacks, `as xs:boolean?' (afl-f4)
      (:boolean? (if (%converted-result-p f "boolean" '(nil :?))
                     (lambda (&rest args) (eq (apply base args) xt:xpath-true))
                     (lambda (&rest args)
                       (function-result-as-boolean (apply base args) t)))))))

(defun coerce-to-xpath-callback (f arity &optional expected-return)
  "F, a function argument F&O 4.0 declares with ARITY parameters, as a CL
   callable taking exactly ARITY arguments — COERCE-TO-XPATH-FUNCTION
   under XPath 4.0's function coercion rather than 3.1's.

   spec:xpath-40#id-function-coercion “Function Coercion”: `If F has higher arity than T, a
   type error is raised [err:XPTY0004]. If F has lower arity than T, then
   F is wrapped in a new function that declares and ignores the
   additional argument'. That is what makes the 4.0 callbacks' position
   argument optional to the caller — `index-where($s, fn { . > 2 })' and
   `index-where($s, fn($x, $p) { $p > 2 })' are both well typed, and the
   draft's notes on fn:every and fn:some say so in as many words.

   ONE OWNER for `a predicate with position' (afl-f4, 2026-10-11): every
   4.0 function that takes such a callback — the sequence family,
   array:index-where, fn:partition, fn:scan, fn:do-until — asks here. The
   3.1 functions keep COERCE-TO-XPATH-FUNCTION's exact-arity check: this
   relaxation is 4.0's, and only a 4.0-only function, which a 3.1 host
   cannot call, reaches it.

   An arity this engine cannot determine (a CL function with &optional)
   is called with all ARITY arguments, as before. EXPECTED-RETURN is
   COERCE-TO-XPATH-FUNCTION's — :BOOLEAN? for an `as xs:boolean?' return."
  (let ((actual (%coercible-function-arity f)))
    (when (and actual (> actual arity))
      (coded-error "err:XPTY0004 — function item has arity ~D, expected arity ~D or fewer"
             actual arity))
    (let ((g (coerce-to-xpath-function f actual expected-return)))
      (if (and actual (< actual arity))
          (lambda (&rest args) (apply g (subseq args 0 actual)))
          g))))

(defun coerce-to-versioned-callback (f arity-31 arity-40 &optional return-31 return-40)
  "(values CALLABLE POSITION-P): the callback F of a function F&O 3.1
   already had, coerced by the language version in force. A 3.1 host:
   COERCE-TO-XPATH-FUNCTION at ARITY-31, exactly as before (RETURN-31 its
   expected return). A 4.0 host: COERCE-TO-XPATH-CALLBACK at ARITY-40
   (RETURN-40), spec:xpath-40#id-function-coercion “Function Coercion”'s coercion that wraps a function of
   LOWER arity — and POSITION-P true when ARITY-40 exceeds ARITY-31, the
   caller then passing the 1-based position last.

   F&O 4.0's change notes for these functions (H.1, PR 828): `The
   $predicate callback function accepts an optional position argument'
   (fn:filter, array:filter); `The $action callback function accepts an
   optional position argument' (fn:for-each, fn:for-each-pair,
   array:for-each, array:for-each-pair). fn:fold-left / fold-right and
   their array twins keep ARITY 2 but take a callback of lower arity
   under the 4.0 coercion; map:for-each's $action gains $pos (arity 3).
   One owner for the version split, so each function writes the call
   once (afl-b B3, 2026-10-12)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (values (coerce-to-xpath-callback f arity-40 return-40) (> arity-40 arity-31))
      (values (coerce-to-xpath-function f arity-31 return-31) nil)))

(defun fn:|for-each| (seq fn)
  "fn:for-each($seq as item()*, $action as function(item()) as item()*) => item()*
   The result is the concatenation of $action applied to each item, flattened
   one level (F&O 3.1 §16.2.1): a 1-to-many action expands, a 1-to-empty
   action drops out. (seq:for-each is a plain map and does NOT flatten, which
   nested 1-to-many results and leaked NILs for empty results.)"
  ;; Under 4.0 `fn($item, $pos)' (spec:fn-40#func-for-each “fn:for-each”): COERCE-TO-VERSIONED-CALLBACK.
  (let ((s (as-xpath-sequence seq)))
    (multiple-value-bind (f pos-p) (coerce-to-versioned-callback fn 1 2)
      (loop for x in s
            for i from 1
            append (as-xpath-sequence (if pos-p (funcall f x i) (funcall f x)))))))

(defun fn:|for-each-pair| (seq1 seq2 fn)
  "fn:for-each-pair($seq1 as item()*, $seq2 as item()*,
                    $action as function(item(), item()) as item()*) => item()*
   Applies $action to corresponding members of the two sequences, stopping
   at the end of the shorter, and returns the concatenation of the results
   (each an item()* — flattened one level). F&O 3.1 §16.2.5."
  ;; Under 4.0 `fn($item1, $item2, $pos)' (spec:fn-40#func-for-each-pair “fn:for-each-pair”):
  ;; COERCE-TO-VERSIONED-CALLBACK.
  (let ((s1 (as-xpath-sequence seq1))
        (s2 (as-xpath-sequence seq2)))
    (multiple-value-bind (f pos-p) (coerce-to-versioned-callback fn 2 3)
      (loop for a in s1
            for b in s2
            for i from 1
            append (as-xpath-sequence (if pos-p (funcall f a b i) (funcall f a b)))))))

(defun fn:|filter| (seq fn)
  "fn:filter($seq as item()*, $f as function(item()) as xs:boolean) => item()*

   The expected-arity hint here is NOT redundant with the callee's
   own parameter conversion, though a lazy probe suggests it is:
   `filter((1,2,3), starts-with#2)` already raised XPTY0004 — from
   starts-with's OWN xs:string? argument check, firing on the integer
   before the missing second argument mattered. Type-compatible
   items strip that accident away: `filter((\"a\",\"b\"),
   starts-with#2)` reached the funcall and crashed raw
   (SIMPLE-PROGRAM-ERROR, task_8c75f7f5 review #2, 2026-08-26). A
   coincidentally-right error code is still an unfixed site."
  ;; NOT the EBV door — F&O 3.0 §16.2.2 rules it out by name (\"there
  ;; is no conversion to an effective boolean value\"), and the
  ;; function conversion rules that DO apply live in
  ;; FUNCTION-RESULT-AS-BOOLEAN, reached by the :BOOLEAN expected
  ;; return below. `filter(1 to 3, function($x){0})` is err:XPTY0004.
  ;;
  ;; This site held all three readings in eight days: XT:XPATH-TRUTHY
  ;; (kept every item) until 2026-08-27, then EBV (dropped the falsy
  ;; ones) from the EBV door census repair, now the coercion. The
  ;; middle one shipped with a comment saying no QT3 case
  ;; distinguished the readings. Six do — filter-901/902/903 and
  ;; fn-filter-015/018/021 — and all six were already sitting in
  ;; *QT3-KNOWN-EXPECTED-ERROR-SKIPS* saying so.
  ;; Under 4.0 the predicate is `fn($item, $pos) as xs:boolean?' (
  ;; spec:fn-40#func-filter “fn:filter”): COERCE-TO-VERSIONED-CALLBACK, 2026-10-12.
  (let ((s (as-xpath-sequence seq))
        (i 0))
    (multiple-value-bind (fn pos-p) (coerce-to-versioned-callback fn 1 2 :boolean :boolean?)
      (seq:filter (lambda (x) (if pos-p (funcall fn x (incf i)) (funcall fn x))) s))))

(defun fn:|fold-left| (seq zero fn)
  "fn:fold-left($seq, $zero, $f) => item()*"
  (let ((s (as-xpath-sequence seq))
        ;; under 4.0 a callback of lower arity is wrapped (
        ;; spec:xpath-40#id-function-coercion “Function Coercion”) — COERCE-TO-VERSIONED-CALLBACK, 2026-10-12
        (fn (coerce-to-versioned-callback fn 2 2)))
    (seq:fold-left fn s zero)))

(defun fn:|fold-right| (seq zero fn)
  "fn:fold-right($seq, $zero, $f) => item()*"
  (let ((s (as-xpath-sequence seq))
        ;; as FN:|FOLD-LEFT| (COERCE-TO-VERSIONED-CALLBACK)
        (fn (coerce-to-versioned-callback fn 2 2)))
    (seq:fold-right fn s zero)))

(defun stored-function-qname (n)
  "The expanded name, an xs:QName, of a function name N in the shapes the
   engine stores one (a function item's NAME slot, a conversion error's
   FN-NAME), or NIL for none: an XPATH-QNAME as it is; `Q{uri}local' read as
   written; `prefix:local' with the prefix resolved against the registered
   vocabulary prefixes (no namespace when none knows it); a bare `local' in
   fn:, XPath's default function namespace. FN:|function-name|'s lift,
   factored out so a message naming a function by a stored name resolves it
   as the item's name is resolved (internal record of 2026-11-05 S1)."
  ;; A stylesheet function's item carries its name as an xs:QName
  ;; with the DECLARATION's prefix (EVAL-NAMED-FN-REF, 2026-09-25).
  (when (xpath-qname-p n)
    (return-from stored-function-qname n))
  (when (and (stringp n) (plusp (length n)))
    ;; A stylesheet function's item carries its EXPANDED name,
    ;; `Q{uri}local' (EVAL-NAMED-FN-REF, 2026-09-16): the
    ;; stylesheet's prefix is not a registered vocabulary prefix,
    ;; so a `local:scramble' spelling resolved to no namespace at
    ;; all and namespace-uri-from-QName answered "" (XSLT30TS
    ;; hof-020). The EQName is read here as written.
    (let ((close (and (> (length n) 2) (string= "Q{" n :end2 2)
                      (position #\} n))))
      (if close
          (make-xpath-qname (subseq n 2 close) (subseq n (1+ close)))
          (let* ((colon (position #\: n))
                 (prefix (if colon (subseq n 0 colon) "fn"))
                 (local (if colon (subseq n (1+ colon)) n))
                 (pkg (cl-xml-xmlns:find-prefix-package prefix))
                 (uri (or (and pkg (cl-xml-xmlns:find-namespace-uri pkg)) "")))
            ;; the prefix KEPT: concat#2 names fn:concat and
            ;; xs:integer#1 xs:integer (SaxonJ-HE 13.0; step 44)
            (make-xpath-qname uri local prefix))))))

;;; ===================================================================
;;; F&O 3.1 §16 — function-item reflection + dynamic apply
;;; ===================================================================

(defun fn:|function-name| (fi)
  "fn:function-name($func as function(*)) => xs:QName?

   Returns the name of a function-item as an xs:QName, or the empty
   sequence for anonymous (inline) functions. The item's :name slot
   is a display string (`prefix:local` or bare `local`); lift it
   here (STORED-FUNCTION-QNAME, internal record of 2026-11-05 S1), resolving the prefix
   against the registered vocabulary prefixes. A bare name is an fn:
   function per XPath's default function namespace."
  (cond
    ((xpath-function-item-p fi)
     (stored-function-qname (xpath-function-item-name fi)))
    (t nil)))

(defun fn:|function-arity| (fi)
  "fn:function-arity($func as function(*)) => xs:integer

   A map or an array IS a function (XPath 3.1 §2.5.5.7: function(*)
   matches any function, including maps and arrays) of arity 1 —
   %COERCIBLE-FUNCTION-ARITY already said so for the HOF doors, and
   until 2026-09-10 this function refused what that one accepted."
  (cond
    ((xpath-function-item-p fi) (xpath-function-item-arity fi))
    ((functionp fi)
     ;; CL function passed in directly — best-effort introspection.
     (let ((args (host:function-lambda-list fi)))
       (or (position '&rest args) (length args))))
    ((or (xm:xdm-map-p fi) (and (vectorp fi) (not (stringp fi)))) 1)
    (t (error "fn:function-arity: not a function-item: ~S" fi))))

(defvar *function-lookup-hook* nil
  "Late-bound dispatcher installed by the eval package. Takes a
   QName string and arity, returns a function-item or NIL. We need
   the late binding because fn can't depend on eval at compile time,
   but the function-lookup logic lives in eval (which knows how to
   resolve a QName via the environment).

   It holds the SYMBOL EVAL::LOOKUP-NAMED-FUNCTION-AS-ITEM, not its
   function object (decision of 2026-12-13), and is FUNCALLed through it: a call
   through the name is one a watcher's encapsulation sees, and the name
   is where an override is swapped. Guard41 (test/discipline-guards.lisp)
   fails if a function object is installed again.

   DEFVAR, NOT DEFPARAMETER — see the identical note on
   fn::*FUNCTION-INVOKE-HOOK* (src/fn/runtime.lisp) for why the
   distinction is load-bearing and what re-assigning on load cost.")

(defun fn:|function-lookup| (qname arity)
  "fn:function-lookup($name as xs:QName, $arity as xs:integer)
                  => function(*)?

   Returns a function-item bound to the named function in scope, or
   the empty sequence if no match. Per §15.5 the lookup uses the
   static context's in-scope functions — for our purposes, that's the
   union of vocabulary functions and any user xsl:function declared
   on the active stylesheet."
  (cond
    (*function-lookup-hook*
     (funcall *function-lookup-hook* qname arity))
    (t (%uninstalled-hook-error "fn:function-lookup"
                                "fn::*function-lookup-hook*"))))

(defun fn:|apply| (fi args-array)
  "fn:apply($function as function(*), $args as array(*)) => item()*

   Invokes FI with the items of the array ARGS-ARRAY as arguments.
   Wraps INVOKE-FUNCTION-ITEM so callers don't need to know about
   the function-item dispatch shape.

   F&O 3.1 §16.2.7: `A dynamic error is raised if the arity of the
   function $function is not the same as the size of the array $array
   ([err:FOAP0001]).' Judged here, before the call, for every kind of
   function item at once — the arity is %COERCIBLE-FUNCTION-ARITY's, the
   one reading the HOF doors already use (a built-in reference, an
   inline function, a partial application, a declared function, a map or
   an array, which is 1). Until 2026-10-08 nothing asked: a built-in
   reference crashed as a Lisp program error (XTDE0000 to a caller), and
   `apply(concat#3, ['a','b'])' or a declared local:f#1 given two members
   answered as if the call were well formed (QT3 fn-apply-12,
   d1e48709).

   spec:fn-40#func-apply “fn:apply” widens it, under a 4.0 host only (afl-fl C3,
   2026-10-12): `The arity of the supplied function $function must be less
   than or equal to the size of the array $arguments … excess arguments
   are ignored', and FOAP0001 `if the arity of the function $function is
   greater than the size of the array' — spec:xpath-40#id-function-coercion “Function Coercion”'s coercion of a
   function of lower arity."
  (let* ((args (cond
                 ;; a STRING is not an array — without the guard,
                 ;; apply(f, "ab") called f with two CHARACTERS
                 ;; (boundary-control lint find, first run)
                 ((and (vectorp args-array) (not (stringp args-array)))
                  (coerce args-array 'list))
                 ((and (listp args-array) args-array) args-array)
                 (t (error "fn:apply: $args must be an array, got ~S"
                           args-array))))
         (arity (%coercible-function-arity fi)))
    (when (and arity (< arity (length args))
               (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
      (setf args (subseq args 0 arity)))
    (when (and arity (/= arity (length args)))
      (error "err:FOAP0001 — fn:apply: a function of arity ~D applied to an array of ~D member~:P"
             arity (length args)))
    (cond
      ((xpath-function-item-p fi) (invoke-function-item fi args))
      (t (apply (coerce-to-xpath-function fi) args)))))

(defun %keys-precede-p (keys-a keys-b specs)
  "Does an item whose sort key VALUES are KEYS-A precede one whose values
   are KEYS-B, under SPECS (major to minor)? The first pair of values that
   are not equal decides: spec:fn-40#func-sort-by “fn:sort-by”, `$A precedes $B …
   if both the following conditions are true, or if both conditions are
   false: The sort key value for $A is less than the sort key value for
   $B … The order direction … is \"ascending\"'. All equal is NIL — the
   caller's STABLE-SORT then keeps input order."
  (loop for a in keys-a
        for b in keys-b
        for spec in specs
        for strength = (second spec)
        for descending = (third spec)
        do (cond ((sort-key-less-p a b strength) (return (not descending)))
                 ((sort-key-less-p b a strength) (return descending)))
        finally (return nil)))

(defun sort-by-key-specs (items specs)
  "ITEMS, a list, stably sorted by SPECS — sort key definitions in
   major-to-minor order, each (KEY-FN STRENGTH DESCENDING-P [CONVERTED-P]):
   KEY-FN maps an item to its sort key value (made a flat atomic list by
   ENSURE-KEY-SEQUENCE, or — CONVERTED-P, the key a function-coercion
   wrapper has already converted — by CONVERTED-KEY-LIST), STRENGTH is the collation's
   (EFFECTIVE-COLLATION-STRENGTH), and DESCENDING-P reverses that key.

   THE ONE OWNER OF `sort by keys' (afl-f4, 2026-10-11). F&O 4.0 defines
   fn:sort as `fn:sort-by($input, { 'key':$key, 'collation':$collation,
   'order':'ascending' })' and array:sort as array:sort-by likewise, so the
   four functions are one algorithm with four front doors; fn:sort and
   array:sort each carried their own copy of the decorate-and-stable-sort
   before this, and now pass one ascending spec.

   Every key value is computed once per item, before sorting (the
   decoration), and compared by SORT-KEY-LESS-P — op:lexicographic-compare
   over SORT-KEY-ITEM-LESS-P, unchanged."
  (let* ((keyed (mapcar (lambda (item)
                          (cons item
                                (mapcar (lambda (spec)
                                          ;; a fourth element true: the key comes
                                          ;; from a wrapper that converted it
                                          ;; (CONVERTED-KEY-P), only shaped here
                                          (if (fourth spec)
                                              (converted-key-list (funcall (first spec) item))
                                              (ensure-key-sequence (funcall (first spec) item))))
                                        specs)))
                        items))
         (sorted (cl:stable-sort keyed (lambda (a b)
                                         (%keys-precede-p (cdr a) (cdr b) specs)))))
    (mapcar #'car sorted)))

(defun fn:|sort| (seq &optional collation key-fn)
  "fn:sort($input as item()*, $collation as xs:string?,
           $key as function(item()) as xs:anyAtomicType*) => item()*

   XPath 3.1: the sort key for each item is computed by $key (default
   fn:data — atomization, which flattens arrays). Keys are sequences,
   compared lexicographically: empty < non-empty; else position-wise
   with the first differing position winning."
  (let* ((items (as-xpath-sequence seq))
         (strength (cl-xml-vocabularies/collation:effective-collation-strength
                     collation))
         ;; $key is function(item()) — arity 1. Without the hint a
         ;; wrong-arity key either crashed raw (starts-with#2 on
         ;; string items) or silently sorted by a garbage key
         ;; (concat#3, whose native accepts any count) — see
         ;; fn:|filter|'s note on why probing with type-mismatched
         ;; items hid both (task_8c75f7f5 review #2).
         (kfn (if key-fn
                  (coerce-to-xpath-function key-fn 1)
                  #'atomize-to-sequence)))
    ;; one ascending key: F&O 4.0's fn:sort-by with one sort key record
    (sort-by-key-specs items (list (list kfn strength nil (and key-fn (converted-key-p key-fn)))))))

(defun ensure-key-sequence (k)
  "A sort key K — whatever the key function returned: an atomic value, a
   list, an array, a node — as the flat list of ATOMIC items it is.

   A STRING is one item, never a character vector — the gap-23
   item/carrier bug class (2026-08-07 instance: fn:sort with
   fn:string#1 as key char-exploded every key, and the characters
   fell into sort-key-item-less-p's mixed-type fallback, which
   ignores the collation strength — so an explicit caseblind
   collation silently sorted codepoint-wise; QT3 fn-sort-collation-5).

   A NODE is its typed value, through fn:data: F&O 3.1 §16.2.6 sorts by
   $key, \"function(item()) as xs:anyAtomicType*\", fn:data#1 by default,
   so a key is atomized — an untyped element's key is an
   xs:untypedAtomic, which `lt' compares as an xs:string. Until
   2026-10-08 the node itself was the key, its family unnameable, and
   SORT-KEYS-COMPARABLE-P let it through: fn:sort((1, <a>1</a>)) sorted
   where it is XPTY0004 (QT3 fn-sort-error-4). Shared with array:sort."
  (let ((atoms (fn:|data| (atomize-to-sequence k))))
    (cond ((null atoms) nil)
          ((listp atoms) atoms)
          (t (list atoms)))))

(defun sort-key-less-p (as bs strength)
  "Lexicographic less-than on two key sequences. Empty < non-empty;
   otherwise position-wise via sort-key-item-less-p."
  (cond ((null as) (not (null bs)))
        ((null bs) nil)
        ;; the keys as supplied: an xs:float infinity is a float only by
        ;; its wrapper (CK:NUMERIC-LESS-P)
        (t (let ((a (car as))
                 (b (car bs)))
             (cond ((sort-key-item-less-p a b strength) t)
                   ((sort-key-item-less-p b a strength) nil)
                   (t (sort-key-less-p (cdr as) (cdr bs) strength)))))))

(defun sort-key-b2-family (v)
  "V's XPath 3.1 appendix B.2 family, for the sort-key comparability
   question. Durations BY CLASS rather than by value, for the reason
   B2-OPERAND-FAMILY gives on the eval side: XT:XPATH-TYPE-OF infers a
   duration's subtype from its FIELDS, so every zero-length duration
   reports as dayTime whatever it was constructed as."
  (cond
    ;; NIL FIRST, AND NOT AS A FAMILY. XPATH-TYPE-OF answers for NIL in
    ;; a way B2-FAMILY reads as :BOOLEAN, so an EMPTY key compared
    ;; against a number looked like an undeclared (boolean, numeric)
    ;; pair and was refused — `fn:sort(([()], 1))`, QT3 fn-sort-20/21,
    ;; where the empty array's key really is the empty sequence and the
    ;; sort is perfectly legal. Caught by the gate, not by the cells.
    ((null v) nil)
    ((typep v 'cl-xml-vocabularies/datetime:xpath-year-month-duration) :yearMonthDuration)
    ((typep v 'cl-xml-vocabularies/datetime:xpath-day-time-duration) :dayTimeDuration)
    ((typep v 'cl-xml-vocabularies/datetime:xpath-duration) :duration)
    (t (let ((f (xt:b2-family (xt:xpath-type-of v))))
         ;; :ANYATOMICTYPE is `I could not pin this down', not a family
         ;; B.2 has an opinion about — an untyped node's value and a
         ;; map both arrive as one. Answering NIL makes the caller fall
         ;; through to the behaviour it always had, which is how
         ;; `array:sort([map{},1])` keeps reaching its own FOTY0013 and
         ;; fn-sort-spec-6 keeps sorting element content.
         (unless (eq f :anyAtomicType) f)))))

(defun sort-keys-comparable-p (a b)
  "Does XPath 3.1 appendix B.2 order A against B — the `lt' question
   F&O §14.1.2 asks of a sort?

     \"If the set of computed sort keys contains values that are not
      comparable using the lt operator then the sort operation will
      fail with a type error [err:XPTY0004].\"

   B2-EFFECTIVE-FAMILY with :VALUE is what turns an xs:untypedAtomic
   key into the xs:string a value comparison casts it to, which is why
   `fn:sort((1, xs:untypedAtomic(\"2\")))' is a type error and not a
   numeric sort."
  (let ((fa (sort-key-b2-family a))
        (fb (sort-key-b2-family b)))
    ;; LENIENT WHEN EITHER FAMILY IS UNNAMEABLE — the same discipline
    ;; CHECK-B2-BINARY-ARITH and FN-DECLARED-ARG-TYPE-STRING carry: a
    ;; pair this table was not read to decide keeps the behaviour it
    ;; always had, so the refusal's blast radius is exactly the pairs
    ;; B.2 was consulted about.
    (or (null fa) (null fb)
        (and fa fb
             (xt:b2-defined-p (xt:b2-op-class :lt)
                              (xt:b2-effective-family fa fb :value)
                              (xt:b2-effective-family fb fa :value)
                              ;; 4.0 orders every duration and the two binary
                              ;; types against each other (afl-fl C5)
                              cl-xml-vocabularies/coercion-kernel:*language-version*)))))

(defun atomic-key-less-p (a b)
  "Is the atomic sort key A before B? THE ONE ORDER of two keys that are not
   both numbers nor both strings — those two keep their own arm in every door
   (B.2 promotion; the collation in force) — asked by fn:sort, array:sort,
   fn:sort-by, fn:highest and fn:lowest (SORT-KEY-ITEM-LESS-P) and by XQuery's
   order by (XQUERY::ORDER-LESS-P).

   Two keys of ONE family fn:compare orders (%COMPARE-FAMILY: boolean,
   binary, duration, each date/time type, QName) are ordered by fn:compare's
   own engine, %COMPARE-ATOMIC-40, which the 4.0 `lt' operator asks too
   (EVAL::%SPECIAL-ORDER), and whose duration arm is the 3.1 `lt''s
   (DT:DURATION-ORDER) — when the pair is ordered at all: under 3.1 only if
   B.2 orders it (SORT-KEYS-COMPARABLE-P), as spec:fn-31#func-sort “fn:sort”
   requires (`If the set of computed sort keys contains values that are not
   comparable using the lt operator then the sort operation will fail with a
   type error'); under 4.0 every pair of one family (spec:xpath-40#id-value-comparisons “Value Comparisons”:
   `An ordering is now defined for all data types'). A date, time or
   dateTime is placed by DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ there, the
   instant reader this function does not own.

   A pair B.2 orders whose family cannot be named (SORT-KEY-B2-FAMILY's
   NIL) keeps the string order it always had. Any other pair is XPTY0004.

   Until 2026-12-15 the sort family ordered two durations by their canonical
   strings (PT10H before PT9H, P1Y before P2M) and order by ordered every type
   without an arm by its PRINTED form — durations, the 4.0 Gregorian types
   and, silently, the 3.1 QName and Gregorian keys `gt' refuses. This
   replaced TEMPORAL-INSTANT-LESS-P (dates and times, both doors) and
   %SORT-KEY-ORDER-40 (4.0, the sort family)."
  (let ((family (%compare-family a)))
    (cond ((and family
                (not (member family '(:string :numeric)))
                (eq family (%compare-family b))
                (or (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                    (sort-keys-comparable-p a b)))
           (minusp (%compare-atomic-40 a b family)))
          ((sort-keys-comparable-p a b)
           (string< (to-xpath-string a) (to-xpath-string b)))
          (t (coded-error "err:XPTY0004 — sort keys ~A and ~A are not comparable ~
                     using the lt operator (F&O §14.1.2)"
                    (xt:xpath-type-of a) (xt:xpath-type-of b))))))

(defun sort-key-item-less-p (a b strength)
  "Less-than on two atomic sort-key items A and B, as supplied (wrapped or
   bare). NaN treated as least element per XPath spec. String comparison
   honors STRENGTH if given."
  (let ((ua (xt:unwrap a)) (ub (xt:unwrap b)))
    (cond
      ;; NaN sorts as least element (distinct from other NaNs of same type)
      ((xn:nan-p ua) (not (xn:nan-p ub)))
      ((xn:nan-p ub) nil)
      ;; `lt' on a numeric pair, infinities included: the kernel's, with
      ;; the ITEMS, so xs:float('INF') meets 10^39 as a float (B.2)
      ((cl-xml-vocabularies/coercion-kernel:numeric-pair-p a b)
       (cl-xml-vocabularies/coercion-kernel:numeric-less-p a b))
      ((and (stringp ua) (stringp ub))
       (if strength
           (minusp (cl-xml-vocabularies/collation:collation-compare
                     ua ub :strength strength))
           (string< ua ub)))
      ;; Every other pair: the one order (ATOMIC-KEY-LESS-P), order by's too —
      ;; binaries by octets (base64's alphabet is not order-preserving, so its
      ;; string order put the octet-252 value first, 2026-08-26), instants by
      ;; instant, durations by months then seconds (their strings put PT10H
      ;; first until 2026-12-15), and XPTY0004 for a pair `lt' refuses (an
      ;; unguarded string fallback ordered `fn:sort((1, \"a\"))' until
      ;; 2026-08-31; Saxon HE 12.9 agrees on all six QT3 cases).
      (t (atomic-key-less-p ua ub)))))

(defun fn:|unordered| (seq)
  "fn:unordered($sourceSeq as item()*) => item()*  The identity
   function with a license the optimizer doesn't currently use
   (gap-28 absent-function track)."
  seq)

;; hexBinary/base64Binary deep-equal: also through XPATH-SPECIAL-EQ's
;; catch-all now -- see the g-family note above this file's earlier
;; datetime block.
