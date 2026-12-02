;;;; facet-compiler.lisp — Turn raw facet alists into executable
;;;; validator closures.
;;;;
;;;; A facet in the walker is stored as (kind . raw-string) — the
;;;; value as it appeared in the schema source. At type-construction
;;;; time, compile-facets-for-type transforms that list into an
;;;; alist of (kind . closure), one per facet kind. Closures take a
;;;; CL value (already parsed to its base type's native form) and
;;;; return T on pass or NIL on fail.
;;;;
;;;; Coverage this iteration:
;;;;   Numeric ranges — :min-inclusive :max-inclusive
;;;;                    :min-exclusive :max-exclusive
;;;;   Length          — :length :min-length :max-length
;;;;   Enumeration     — :enumeration (multiple raw entries
;;;;                     collapse into one membership check)
;;;;   Pattern         — :pattern (cl-xml-vocabularies/regex protocol;
;;;;                                handles XSD-specific syntax via
;;;;                                the :pcre2-backend translator)
;;;;
;;;; Deferred (slotted for a follow-up):
;;;;   :white-space                    — transform not validate
;;;;   :explicit-timezone              — temporal
;;;;   :assertion                      — XPath expression evaluation

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Parsing facet values against a base type's CL repr
;;; ===================================================================
;;;
;;; Numeric facets hold string values in the schema source ("0",
;;; "100", "-9223372036854775808"). To compare, we need CL numbers.
;;; Route through xn:parse-xnum which handles integer / decimal /
;;; double / infinity / NaN uniformly. For explicit-int facets
;;; (:length, :min-length, :max-length) we always parse as integer.

(defun parse-facet-numeric (raw)
  "Parse a numeric facet value into a CL number. Returns the parsed
   value or signals an error if the string isn't a valid number.
   Accepts xnum keyword sentinels (:+inf / :-inf / :nan) — they're
   valid endpoints in XSD 1.1's extended numeric facets."
  (cond
    ((numberp raw) raw)                  ; already-parsed (from builtins)
    ((stringp raw)
     (or (cl-xml-vocabularies/xnum:parse-xnum raw)
         (error "Invalid numeric facet value: ~S" raw)))
    (t (error "Facet value must be string or number, got ~S" raw))))

(defun parse-facet-integer (raw)
  "Parse an integer facet value (length, min-length, max-length)."
  (cond
    ((integerp raw) raw)
    ((stringp raw)
     (handler-case (parse-integer raw)
       (error () (error "Invalid integer facet value: ~S" raw))))
    (t (error "Integer facet value must be string or integer, got ~S" raw))))

;;; ===================================================================
;;; Single-facet compilation
;;; ===================================================================
;;;
;;; Each method returns a closure of one argument that returns T on
;;; pass, NIL on fail. Closures assume their argument has already
;;; been parsed to the right CL type — callers (validate-against-
;;; type) don't coerce.

(defgeneric compile-single-facet (kind raw)
  (:documentation "Return a validator closure for a single facet.
    RAW is the schema-source value (usually a string). Numeric
    comparisons are done via CL generic = / < / >= etc., which
    handle rational-vs-double cross-types correctly."))

;;; -------------------------------------------------------------------
;;; The four ORDERED facets — numeric, temporal, and duration
;;; -------------------------------------------------------------------
;;;
;;; min/maxInclusive and min/maxExclusive constrain any type whose
;;; value space is ORDERED, which XSD does not limit to numbers: dates,
;;; times, dateTimes and durations carry the same four facets. These
;;; four used to parse their bound eagerly with PARSE-FACET-NUMERIC and
;;; test `(and (numberp x) ...)`, so a perfectly ordinary schema —
;;;
;;;   <xs:simpleType name="date2003">
;;;     <xs:restriction base="xs:date">
;;;       <xs:minInclusive value="2003-01-01"/>
;;;
;;; — did not merely mis-validate, it signalled "Invalid numeric facet
;;; value" while the type was being CONSTRUCTED, which aborted the
;;; whole schema load and took its other four types with it. Found
;;; 2026-08-20 the moment schema030.xsd's types could resolve at all.
;;;
;;; The bound is therefore parsed in the value space of the value being
;;; tested, not guessed at compile time: the numeric reading is
;;; pre-parsed when the lexical form admits one (the common case, and
;;; it keeps numeric validation allocation-free), and a temporal or
;;; duration bound is parsed on demand against the class of X.
;;; A value that cannot be compared with the bound REFUSES rather than
;;; passes — an ordering constraint no one can evaluate is not one that
;;; has been satisfied, and refusing keeps the old numeric behaviour
;;; exactly for every non-number that used to fail the NUMBERP guard.

(defun parse-temporal-bound-like (raw x)
  "Parse RAW into the same value space as X, or NIL when X is of a
   kind this comparison does not cover.

   The five gregorian types are here, compared by their starting
   instants as date and dateTime are (ANY-DATETIME-TO-SECONDS): XSD 1.1
   Part 2 §3.3.13.2 (gDay, and its four siblings verbatim): `Equality
   and order are as prescribed in The Seven-property Model (§D.2.1).
   Since gDay values (days) are ordered by their first moments …'. Until
   2026-10-21 they were left out as `only PARTIALLY ordered' — as date
   and dateTime are — so every gregorian min/max facet refused every
   value (QT3 cbcl-cast-derived-001, `\"---01\" cast as' a gDay in
   [---01, ---14])."
  (and (stringp raw)
       (ignore-errors
        (typecase x
          (cl-xml-vocabularies/datetime:xpath-gyear
           (cl-xml-vocabularies/datetime:parse-gyear raw))
          (cl-xml-vocabularies/datetime:xpath-gyearmonth
           (cl-xml-vocabularies/datetime:parse-gyearmonth raw))
          (cl-xml-vocabularies/datetime:xpath-gmonth
           (cl-xml-vocabularies/datetime:parse-gmonth raw))
          (cl-xml-vocabularies/datetime:xpath-gmonthday
           (cl-xml-vocabularies/datetime:parse-gmonthday raw))
          (cl-xml-vocabularies/datetime:xpath-gday
           (cl-xml-vocabularies/datetime:parse-gday raw))
          (cl-xml-vocabularies/datetime:xpath-datetime
           (cl-xml-vocabularies/datetime:parse-datetime raw))
          (cl-xml-vocabularies/datetime:xpath-date
           (cl-xml-vocabularies/datetime:parse-date raw))
          (cl-xml-vocabularies/datetime:xpath-time
           (cl-xml-vocabularies/datetime:parse-time-value raw))
          (cl-xml-vocabularies/datetime:xpath-year-month-duration
           (cl-xml-vocabularies/datetime:parse-ym-duration raw))
          (cl-xml-vocabularies/datetime:xpath-day-time-duration
           (cl-xml-vocabularies/datetime:parse-dt-duration raw))
          (cl-xml-vocabularies/datetime:xpath-duration
           (cl-xml-vocabularies/datetime:parse-duration raw))
          (t nil)))))

(defun %facet-comparable (x)
  "X as the facet comparisons see it: an xs:decimal arrives from the
   builtin parser as an XPATH-DECIMAL carrier (exact rational plus a
   scale for round-tripping), and the ordered facets and enumeration
   compare in the VALUE space (XSD 1.1 Part 2 §4.3.5, §4.3.7–10: the
   facet constrains the value space), so the carrier yields its
   rational. Until 2026-09-03 a decimal-based user type failed EVERY
   ordered facet and every enumeration — the carrier was neither a
   number nor a temporal, and FACET-ORDER answered NIL."
  (if (cl-xml-vocabularies/xnum:xpath-decimal-p x)
      (cl-xml-vocabularies/xnum:xpath-decimal-value x)
      x))

(defun facet-order (x raw numeric-bound)
  "Compare X against an ordered facet's bound. Returns -1, 0 or 1 for
   x < bound, x = bound, x > bound — or NIL when the two are not
   comparable, which every caller reads as a failed facet."
  (setf x (%facet-comparable x))
  (flet ((sign (a b) (cond ((< a b) -1) ((> a b) 1) (t 0))))
    (cond
      ;; The VALUE being validated is ±INF/NaN — the symmetric case
      ;; to the bound-side handling below, missing until the Opus
      ;; review of declared-domain-tables item 2 (2026-08-24) measured
      ;; it: PARSE-XNUM answers "INF"/"NaN" as keyword sentinels, not
      ;; CL numbers, so `(numberp x)` was false and every ordered
      ;; facet fell through to the temporal branch and refused --
      ;; `'INF' castable as` a type with minInclusive=0 answered FALSE
      ;; (a value XSD 1.1 explicitly admits) where Saxon says true.
      ((member x '(:+inf :-inf :nan))
       (cond
         ((eq x :nan) nil)                    ; NaN unordered against anything
         ((eq numeric-bound :nan) nil)        ; and anything is unordered against it
         ((eq x :+inf) (if (eq numeric-bound :+inf) 0 1))   ; +INF > every finite/-INF bound
         ((eq x :-inf) (if (eq numeric-bound :-inf) 0 -1)))) ; -INF < every finite/+INF bound
      ((numberp x)
       (case numeric-bound
         ;; XSD 1.1 admits ±INF as a bound on float/double. PARSE-XNUM
         ;; answers these as sentinels rather than numbers, and the
         ;; previous code handed the sentinel straight to CL `>=`,
         ;; which is a TYPE-ERROR at validation time — every finite
         ;; value is below +INF and above -INF, so say that instead.
         (:+inf -1)
         (:-inf 1)
         (:nan nil)   ; NaN is unordered against everything, itself included
         (t (and (numberp numeric-bound) (sign x numeric-bound)))))
      ((typep x 'cl-xml-vocabularies/datetime:xpath-duration)
       (let ((b (parse-temporal-bound-like raw x)))
         (and b (cond ((cl-xml-vocabularies/datetime:duration-less-p x b) -1)
                      ((cl-xml-vocabularies/datetime:duration-less-p b x) 1)
                      ((cl-xml-vocabularies/datetime:duration-equal-p x b) 0)
                      ;; Durations are only partially ordered; neither
                      ;; below, above nor equal means incomparable.
                      (t nil)))))
      (t
       (let ((b (parse-temporal-bound-like raw x)))
         (and b (ignore-errors
                 (sign (cl-xml-vocabularies/datetime:any-datetime-to-seconds x)
                       (cl-xml-vocabularies/datetime:any-datetime-to-seconds b)))))))))

(defmacro define-ordered-facet (kind test)
  "Define one of the four ordered facets. TEST names the accepted
   comparison outcomes against the bound."
  `(defmethod compile-single-facet ((kind (eql ,kind)) raw)
     ;; Pre-parsed when the lexical form is numeric; a temporal bound
     ;; simply has no numeric reading and is parsed per value instead.
     (let ((numeric-bound (if (numberp raw)
                              raw
                              (and (stringp raw)
                                   (ignore-errors
                                    (cl-xml-vocabularies/xnum:parse-xnum raw))))))
       (lambda (x)
         (let ((c (facet-order x raw numeric-bound)))
           (and c (funcall ,test c)))))))

(define-ordered-facet :min-inclusive (lambda (c) (>= c 0)))
(define-ordered-facet :max-inclusive (lambda (c) (<= c 0)))
(define-ordered-facet :min-exclusive (lambda (c) (> c 0)))
(define-ordered-facet :max-exclusive (lambda (c) (< c 0)))

(defun facet-value-length (x)
  "The length the three length facets measure X by. XSD 1.1 Part 2
   §4.3.1 length: `For hexBinary and base64Binary and datatypes derived
   from them, length is measured in octets (8 bits) of binary data. For
   datatypes constructed by list, length is measured in number of list
   items' — and a string's in characters; §4.3.2 minLength and §4.3.3
   maxLength say the same. A string and a list are CL sequences already; a
   binary value is a struct of its octets (CL-XML-VOCABULARIES/TYPES), and
   until 2026-10-08 LENGTH refused it, so every binary type with a length
   facet refused every value (QT3 cbcl-cast-derived-001: \"aaaaaaaaaaaa\",
   nine octets, cast to a base64Binary of maxLength 20)."
  (if (or (cl-xml-vocabularies/types:hex-binary-p x)
          (cl-xml-vocabularies/types:base64-binary-p x))
      (length (cl-xml-vocabularies/types:binary-octets x))
      (length x)))

(defmethod compile-single-facet ((kind (eql :length)) raw)
  (let ((n (parse-facet-integer raw)))
    (lambda (x) (and x (ignore-errors (= (facet-value-length x) n))))))

(defmethod compile-single-facet ((kind (eql :min-length)) raw)
  (let ((n (parse-facet-integer raw)))
    (lambda (x) (and x (ignore-errors (>= (facet-value-length x) n))))))

(defmethod compile-single-facet ((kind (eql :max-length)) raw)
  (let ((n (parse-facet-integer raw)))
    (lambda (x) (and x (ignore-errors (<= (facet-value-length x) n))))))

;;; -------------------------------------------------------------------
;;; Numeric precision — :fraction-digits / :total-digits
;;; -------------------------------------------------------------------
;;;
;;; Both work on the value's canonical decimal form. Rather than parse
;;; lexical strings (which would re-introduce the form-level coupling
;;; we're avoiding), we compute against the CL number directly:
;;;
;;;   - Convert floats to rationals via RATIONALIZE (exact rational
;;;     close to the float, not the bit-exact rational which would
;;;     report 17 fraction digits for 0.1).
;;;   - For an integer v: fraction-digits = 0 always; total-digits =
;;;     (length (princ-to-string (abs v))) — counts trailing zeros
;;;     (canonical lexical form of 100 is \"100\").
;;;   - For a rational v: find the smallest k such that v × 10^k is
;;;     an integer (= effective fraction-digits); total-digits =
;;;     digits of |v × 10^k|. This implements XSD's
;;;     leading-zeros-stripped, trailing-fractional-zeros-stripped
;;;     reading consistently.
;;;
;;; Both validators reject NaN / ±∞ — those have no digit count.

(defun finite-rational (x)
  "Return X as an exact rational if it represents a finite decimal,
   or NIL for NaN / ±∞ / non-numerics. Floats use RATIONALIZE so that
   3.14 → 157/50 rather than the bit-exact 1.6e16-denominator form."
  (cond
    ((integerp x) x)
    ((rationalp x) x)
    ;; The xs:decimal carrier (a rational and its scale): the digit
    ;; facets received it and answered NIL — `8888888.8888' against
    ;; totalDigits 11 / fractionDigits 4 was refused when a catalogue
    ;; source was validated (XSLT30TS match-136…150, 2026-09-04). The
    ;; enumeration and bound facets had learned the carrier on
    ;; 2026-09-03; these two had not.
    ((cl-xml-vocabularies/xnum:xpath-decimal-p x)
     (cl-xml-vocabularies/xnum:xpath-decimal-value x))
    ((and (floatp x) (not (or (cl-xml-vocabularies/xnum:nan-p x)
                              (cl-xml-vocabularies/xnum:infinite-p x))))
     (rationalize x))
    (t nil)))

(defun decimal-fraction-digits (r)
  "Return the minimal non-negative integer k such that R × 10^k is
   an integer. R must be a rational. Bounded conservatively at 30 to
   guard against pathological denominators in float-rounded inputs."
  (loop for k from 0 to 30
        for scaled = r then (* scaled 10)
        when (integerp scaled) return k
        finally (return 30)))

(defun decimal-total-digits (r)
  "Return the count of digits in R's canonical decimal lexical form,
   excluding leading integer zeros and trailing fractional zeros.
   R = 0 reports 1 (the digit zero itself)."
  (if (zerop r)
      1
      (let* ((k (decimal-fraction-digits r))
             (scaled (abs (* r (expt 10 k)))))
        ;; SCALED is a non-negative integer with no trailing zero
        ;; that came from the multiplication itself (those got
        ;; absorbed into k). Its digit count IS the canonical
        ;; total-digits.
        (length (princ-to-string scaled)))))

(defmethod compile-single-facet ((kind (eql :fraction-digits)) raw)
  (let ((bound (parse-facet-integer raw)))
    (lambda (x)
      (let ((r (finite-rational x)))
        (and r (<= (decimal-fraction-digits r) bound))))))

(defmethod compile-single-facet ((kind (eql :total-digits)) raw)
  (let ((bound (parse-facet-integer raw)))
    (lambda (x)
      (let ((r (finite-rational x)))
        (and r (<= (decimal-total-digits r) bound))))))

;; inline, so OCTETS-MATCH-PATTERNS-P's one can live on its stack: called
;; out of line it was made on the heap, 3% of validating 20,000 rows
(declaim (inline make-lexical-octets))

(defstruct (lexical-octets (:constructor make-lexical-octets (buffer start end)))
  "A lexical form as the UTF-8 octets BUFFER[START, END), where a
   document keeps them, not yet a string. A pattern facet's validator
   takes one in a string's place and matches the octets
   (RE:XPATH-REGEX-MATCH-RANGE-P); no other facet's does, so only a type
   whose facets are patterns is handed one (OCTETS-SETTLE-TYPE-P,
   instance-validator.lisp)."
  (buffer nil :type (simple-array (unsigned-byte 8) (*)))
  (start 0 :type fixnum)
  (end 0 :type fixnum))

(defun pattern-octets-matcher (compiled)
  "A function of (BUFFER START END): whether COMPILED, a pattern facet's
   regex, matches the UTF-8 octets BUFFER[START, END). heddle's own
   (HEDDLE:XPATH-REGEX-RANGE-MATCHER), made once for the regex: called
   with no generic dispatch, and for a facet it walks a value's ASCII
   octets itself. A date's facet over ten octets took 16.7 ns through
   RE:XPATH-REGEX-MATCH-RANGE-P and 8.3 through this (2026-10-10).

   Asked BY NAME, as FN::REGEX-READS-OCTETS-P asks: a heddle from before
   the function has no such symbol, and then the function made here calls
   the range entry, as the facet did."
  (let ((maker (load-time-value (find-symbol "XPATH-REGEX-RANGE-MATCHER" "HEDDLE"))))
    (if (and maker (fboundp maker))
        (funcall maker compiled)
        (lambda (buffer start end)
          (re:xpath-regex-match-range-p compiled buffer start end)))))

(defmethod compile-single-facet ((kind (eql :pattern)) raw)
  ;; XSD regex matches the whole value (anchored at both ends).
  ;; xpath-regex-match-p has the same anchoring contract — XPath
  ;; regex per XPath 2.0 F&O Appendix B is a refinement of XSD
  ;; regex (Schema Part 2 §F), so the syntax we accept is a
  ;; superset of what XSD requires.
  ;;
  ;; Pattern applies to the LEXICAL form. A parsed CL value (e.g.
  ;; the integer 42) has already passed its lexical gate at parse
  ;; time — applying the pattern to the post-parse representation
  ;; would double-gate and likely fail. The validator short-
  ;; circuits to PASS for non-string inputs, matching XSD's
  ;; lexical-space scoping.
  ;;
  ;; Routes through the regex protocol (cl-xml-vocabularies/regex)
  ;; rather than ppcre directly. The :pcre2 backend includes a
  ;; translation layer that handles XSD-specific syntax: char-
  ;; class subtraction `[X-[Y]]`, `\\i` / `\\c` for XML name char
  ;; classes, `\\p{IsBlock}` block names, dot/CR/anchor semantics.
  ;; Patterns that previously triggered the cl-ppcre permissive
  ;; fallback (243 instances on S1000D Issue 6 descript.xsd) now
  ;; compile through the translator.
  ;;
  ;; If compilation still fails (translator gap or genuinely
  ;; malformed pattern), we warn and substitute a permissive
  ;; validator — signal preserved for follow-up.
  ;;
  ;; Anchoring: xpath-regex-match-p uses partial-match semantics
  ;; (matching XPath fn:matches default — substring search). XSD
  ;; xs:pattern requires full-string match. Wrap with ^(?:…)$ so
  ;; the protocol's translator adds the equivalent \A…\z anchors.
  ;; Pre-compiled once at facet-compile time; ~10x faster than
  ;; re-anchoring on every validation call.
  ;;
  ;; THE DIALECT IS XSD'S, never the XPath language version's (RX1,
  ;; 2026-10-13): XSD 1.1 Part 2 Appendix F's regular expressions do not
  ;; change with XPath 4.0, so a facet must not read `\b' or `(?<n>…)'
  ;; under a 4.0 host. heddle has no XSD tier; :xpath-3.0 is the lowest
  ;; that reads the `^(?:…)$' wrapper above, and it adds no construct
  ;; XSD's grammar lacks that a facet could meet inside the wrapper
  ;; except `(?:…)', `^', `$' and back-references (a divergence of long
  ;; standing, not this change's). Bound here rather than inherited: the
  ;; ambient tier was heddle's default, and a harness's :xpath-2.0 made
  ;; the wrapper itself unreadable.
  (handler-case
      (let* ((compiled (let ((re:*regex-dialect* :xpath-3.0))
                         (re:compile-xpath-regex
                          (concatenate 'string "^(?:" raw ")$")
                          ;; a facet asks only WHETHER the value matches:
                          ;; no capture is read, so heddle keeps the
                          ;; pattern on its linear engine (routing by use)
                          :captures nil)))
             ;; made once for the facet, asked of every value of its type
             (octets-match (pattern-octets-matcher compiled)))
        (declare (type function octets-match))
        (lambda (x)
          (typecase x
            (string (re:xpath-regex-match-p compiled x))
            ;; the lexical form where a document keeps it: its octets,
            ;; matched as they lie (LEXICAL-OCTETS)
            (lexical-octets
             (funcall octets-match (lexical-octets-buffer x)
                      (lexical-octets-start x)
                      (lexical-octets-end x)))
            (t t))))                             ; pattern ≁ non-string
    (error (c)
      (warn "XSD pattern ~S did not compile via the regex protocol (~A); ~
             substituting a permissive validator."
            raw c)
      (constantly t))))

;; xs:whiteSpace — preserve / replace / collapse.
;;
;; This is a transform-not-validate facet: the schema declares how
;; the lexical form of a value is normalised before validation runs.
;; Three values:
;;   preserve  — leave whitespace unchanged
;;   replace   — substitute tab / LF / CR with space
;;   collapse  — replace + collapse runs of spaces + trim ends
;;
;; All non-string-derived primitive types use whiteSpace=collapse by
;; XSD-spec default; string-derived types use preserve unless
;; restricted. Numeric / date / etc. parsers collapse implicitly
;; (parse-integer rejects bare whitespace), so the practical effect
;; is mostly on xs:string and friends.
;;
;; Compiling to a no-op validator here is correct under our current
;; "validate the parsed value" semantics — the transform belongs at
;; the SAX boundary, before parse-typed-content. Filed for follow-up.
(defmethod compile-single-facet ((kind (eql :white-space)) raw)
  (declare (ignore raw))
  (constantly t))

;; xs:explicitTimezone — required / prohibited / optional.
;;
;; XSD 1.1 facet on the temporal types. Constrains whether instance
;; values may carry timezone offsets. Was "a no-op pending
;; temporal-type validator infrastructure" — that infrastructure
;; arrived 2026-08-27 when the temporal parsers joined
;; *XS-BUILTIN-PARSERS* (each parsed value carries a TIMEZONE slot,
;; nil = absent), so the facet became the three-line check below.
;;
;; This is the facet that MAKES xs:dateTimeStamp: it is declared as
;; xs:dateTime plus explicitTimezone="required" and nothing else, so
;; `1999-05-31T13:20:00` (no zone) validates as dateTime and FAILS as
;; dateTimeStamp — which was David's point about the temporal types:
;; the value semantics genuinely need the timezone story, and the
;; validation layer's share of that story is exactly this presence
;; check. (Implicit-timezone COMPARISON semantics stay where they
;; belong, in the XPath dynamic context — no environment is needed
;; here, because presence is a property of the lexical form.)
;;
;; DT-TIMEZONE dispatches across all eight /datetime structs, which is
;; now the whole temporal family: the XSD-DATE arm that used to sit
;; beside it went with the local xs:date parser on 2026-08-27. Values
;; of other shapes — a facet declared on a type whose ancestor parser
;; produces something non-temporal — pass, the same does-not-apply
;; posture as FACET-ORDER's NIL.
(defmethod compile-single-facet ((kind (eql :explicit-timezone)) raw)
  (flet ((tz-present-p (v)
           (handler-case
               (not (null (cl-xml-vocabularies/datetime:dt-timezone v)))
             (error () :not-temporal))))
    (cond
      ((equal raw "required")
       (lambda (v) (not (eq (tz-present-p v) nil))))
      ((equal raw "prohibited")
       (lambda (v) (not (eq (tz-present-p v) t))))
      (t (constantly t)))))

;; Fallback for facet kinds we haven't implemented yet — compile to
;; a no-op validator that always passes. This keeps
;; compile-facets-for-type total while leaving room for future
;; methods. Warning on compile so we at least know when a schema
;; uses an unsupported facet. Known-deferred facets (white-space,
;; explicit-timezone) have explicit no-op methods above; only
;; genuinely-unimplemented kinds reach this fallback.
(defmethod compile-single-facet (kind raw)
  (declare (ignore raw))
  (warn "Facet ~S not yet supported by compile-single-facet; ~
         treating as unconstrained."
        kind)
  (constantly t))

;;; ===================================================================
;;; Enumeration — multiple raw entries → one validator
;;; ===================================================================

(defun %facet-value-equal (a b)
  "Value-space equality for an enumeration member: numbers (and the
   xs:decimal carrier's rational) by =, strings by EQUAL, and every
   other parsed carrier — a duration, a date, a dateTime — by EQUALP,
   slot for slot: EQUAL on two structure instances is EQ, so an
   enumeration of durations parsed into carriers matched none of its
   own members (XSLT30TS type-expr-0301/0401's `P1Y3DT5M' and
   `2004-11-02', found by validating a catalogue source, 2026-09-04).
   EQUALP is kept off strings, where its case-folding would admit
   `abc' to an enumeration of `ABC'."
  (let ((a (%facet-comparable a)) (b (%facet-comparable b)))
    (cond ((and (numberp a) (numberp b)) (= a b))
          ((or (stringp a) (stringp b)) (equal a b))
          ;; A duration is a CLOS object, on which EQUALP is EQ too:
          ;; F&O op:duration-equal is the value-space test.
          ((and (typep a 'cl-xml-vocabularies/datetime:xpath-duration)
                (typep b 'cl-xml-vocabularies/datetime:xpath-duration))
           (cl-xml-vocabularies/datetime:duration-equal-p a b))
          (t (equalp a b)))))

(defun compile-enumeration-validator (raws &optional parser)
  "Build a membership validator from a list of enumeration raw
   values. XSD 1.1 Part 2 §4.3.5: `enumeration constrains the value
   space to a specified set of values' — the VALUE space, so each
   member is parsed with the same builtin PARSER the validated value
   went through and compared in the value space (a member whose
   lexical form the parser refuses stays a raw string and matches
   only a raw string). Without PARSER the members stay raw and the
   comparison is EQUAL, which is right for the string family and was,
   until 2026-09-03, all there was: `<xs:enumeration value=\"1\"/>'
   on an xs:integer base compared the integer 1 against the string
   \"1\" and rejected its own member. Same-level enumerations are
   disjunctive — any match passes."
  (let ((members (mapcar (lambda (raw)
                           (or (and parser (ignore-errors (funcall parser raw)))
                               raw))
                         raws)))
    (lambda (x)
      (not (null (member x members :test #'%facet-value-equal))))))

;;; ===================================================================
;;; Per-type facet-compilation entry point
;;; ===================================================================

(defun compile-facets-for-type (raw-facets &optional parser)
  "Transform a raw facet alist (kind . raw-value) into a compiled
   alist (kind . closure). Enumeration entries collapse into a
   single membership closure. Pattern entries collapse likewise into
   ONE closure that passes when any of them matches: RAW-FACETS is
   one derivation step, and XSD 1.1 Part 2 §4.3.4.2 joins a step's
   patterns into a single regular expression, `separated by '|', so
   forming a single regular expression with multiple ·branches·'.
   Each was its own entry until 2026-10-06, and the chain walk's
   most-derived-wins kept only the first, so `*:v2' failed
   xsl:nametest's `\\i\\c*:\\*' and never met its `\\*:\\i\\c*'
   (XSLT30TS catalog-005b). Unknown facet kinds fall through to the
   fallback method (a warning + a pass-through validator)."
  (let ((non-enum '())
        (enums '())
        (patterns '()))
    (dolist (pair raw-facets)
      (case (car pair)
        (:enumeration (push (cdr pair) enums))
        (:pattern (push (compile-single-facet :pattern (cdr pair)) patterns))
        (t (push (cons (car pair)
                       (compile-single-facet (car pair) (cdr pair)))
                 non-enum))))
    (let ((result (nreverse non-enum)))
      (when patterns
        (let ((branches (nreverse patterns)))
          (push (cons :pattern
                      (if (rest branches)
                          (lambda (x)
                            (some (lambda (branch) (funcall branch x)) branches))
                          (first branches)))
                result)))
      (when enums
        (push (cons :enumeration
                    (compile-enumeration-validator (nreverse enums) parser))
              result))
      result)))

;;; ===================================================================
;;; Top-level validation entry point
;;; ===================================================================

(defun validate-against-type (value type)
  "Check VALUE against TYPE, walking the base chain to apply every
   effective facet validator. For each facet KIND, the most-
   derived declaration wins (matches XSD-FACET-EFFECTIVE's
   semantics) — restrictions narrow, so the derived facet is the
   strictest and its check is sufficient.

   Returns three values:
     PASS-P          — T on success, NIL on first facet violation
     FAILURE-KIND    — the facet keyword that failed (or NIL)
     FAILURE-TYPE    — the xsd-type where that facet was declared
                       (or NIL). Useful for error reporting: says
                       'the min-inclusive on xs:positiveInteger
                       was violated', not just 'some min-inclusive
                       in the base chain'."
  (let ((seen-kinds '()))
    (loop for current = type then (xsd-type-base current)
          while current
          ;; List types carry validators too since arc 3 — their
          ;; facets count ITEMS, and callers validating a list value
          ;; hand the parsed item LIST as VALUE, whose CL length IS
          ;; the item count, so the same compiled closures apply.
          ;; A union restricted from a union carries pattern/enumeration
          ;; validators too (union-restriction, 2026-09-06); its caller
          ;; hands the LEXICAL form as VALUE — see the model class.
          for validators = (typecase current
                             (xsd-atomic-type
                              (xsd-atomic-type-validators current))
                             (xsd-list-type
                              (xsd-list-type-validators current))
                             (xsd-union-type
                              (xsd-union-type-validators current)))
          do (dolist (pair validators)
               (let ((kind (car pair))
                     (validator (cdr pair)))
                 ;; Every facet but pattern: the most-derived wins.
                 ;; Pattern: every step's applies — `pattern facets
                 ;; specified on different steps of a type derivation
                 ;; are ANDed together' (XSD 1.1 Part 2 §4.3.4.2).
                 (unless (and (member kind seen-kinds) (not (eq kind :pattern)))
                   (push kind seen-kinds)
                   (unless (funcall validator value)
                     (return-from validate-against-type
                       (values nil kind current))))))))
  (values t nil nil))

(defun collect-type-violations (value type)
  "Report ALL of VALUE's effective-facet violations against TYPE, not
   just the first. VALIDATE-AGAINST-TYPE fails fast — it returns on the
   first violated facet, which masks the rest (fix one, re-run, hit the
   next). A value is a GUARD SET: this walks the same base chain with
   the same most-derived-wins facet selection, but HARVESTS every
   failure via the issue-collector harvester. Returns a list of strings,
   empty when VALUE is valid — so `(null (collect-type-violations …))`
   is the pass predicate, and the list is the full report."
  (ic:with-issue-collector (issue)
    (let ((seen-kinds '()))
      (loop for current = type then (xsd-type-base current)
            while current
            when (typep current 'xsd-atomic-type)
              do (dolist (pair (xsd-atomic-type-validators current))
                   (let ((kind (car pair))
                         (validator (cdr pair)))
                     (unless (and (member kind seen-kinds) (not (eq kind :pattern)))
                       (push kind seen-kinds)
                       (unless (funcall validator value)
                         (issue "facet ~(~A~) violated (on ~A)" kind current)))))))))
