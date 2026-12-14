;;;; numeric-cast-representative.lisp — WHICH integer a float or double
;;;; casts to, above 2^63, where more than one decimal names the same value.
;;;;
;;;; THE JUDGMENT, and why it is not the cast-error-code census's.
;;;; That one decides WHICH CODE a failing cast owes. This one is about
;;;; a cast that SUCCEEDS: spec:fn-40#casting-to-integer “Casting to xs:integer” (spec:fn-40#casting-to-integer)
;;;; says the result is "SV with the fractional part discarded and the
;;;; value converted to xs:integer". Above 2^63 consecutive doubles are
;;;; more than 1 apart, so `xs:double('1e30')` has the exact value
;;;; 1000000000000000019884624838656 while its shortest round-trip name is
;;;; 1e30.
;;;;
;;;; WE TAKE THE EXACT VALUE: SV is the double's value, a dyadic rational,
;;;; and its integer part is one integer. David, 2026-10-28 (internal record of 2026-10-28):
;;;; "go ahead with the exact expansion".
;;;;
;;;; THE HISTORY, kept because it was a considered decision and its
;;;; reversal has a reason. From 2026-08-28 (02aa07ad) to 2026-10-28 this
;;;; file pinned the SHORTEST round-trip representative, matching SaxonC
;;;; (10^30): Saxon's `FormatNumber.adjustToDecimal' chooses "the one with
;;;; fewest non-zero digits" and verifies the round trip, and the argument
;;;; was that the exact expansion asserts 31 significant digits for a value
;;;; carrying 17. It rested on "THE CORPUS DOES NOT ARBITRATE THIS" (422
;;;; QT3 sets swept, no case pinned a large representative). The QT4 corpus
;;;; now does: xs-double-006/-007 and xs-float-005/-006 (Michael Kay,
;;;; 2026-05-01, "Saxon bug 7070") expect the exact expansion, and XSLT
;;;; 4.0's number-0807 was modified on 2026-05-05 to expect it for
;;;; xsl:number's 1e100 (internal record of 2026-10-27 S6 and R3).
;;;;
;;;; AND THE DECIMAL TARGET, which now AGREES. F&O 18.1.2.3: "TV is the
;;;; xs:decimal value, within the set of xs:decimal values that the
;;;; implementation is capable of representing, that is NUMERICALLY
;;;; CLOSEST TO SV." With an unbounded decimal the closest value to SV is
;;;; SV, so the decimal cast was always exact; now the integer cast
;;;; truncates the same rational, and xs:integer(D) is
;;;; xs:integer(xs:decimal(D)) for every finite D (internal record of 2026-10-28 H3).
;;;;
;;;; That half of this file began as a PINNED DIVERGENCE — "a decision
;;;; nobody has taken" — and taking it found a defect underneath rather
;;;; than a preference: the decimal arm stringified the value and parsed
;;;; the result, and for any non-integral double whose canonical form
;;;; carries an exponent the fallback dropped the fraction entirely.
;;;; `xs:decimal(xs:double('1234567.8'))` answered 6172839. See
;;;; +DECIMAL-CELLS+.

(defpackage #:numeric-cast-representative
  (:use #:cl)
  (:export #:check))

(in-package #:numeric-cast-representative)

(defun door (expr)
  (handler-case
      (princ-to-string
       (cl-xml-vocabularies/fn::to-xpath-string
        (cl-xml-vocabularies/eval:evaluate-xpath expr)))
    (error (c)
      (let ((m (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}" (princ-to-string c))))
        (format nil "ERR:~a" (or m "?"))))))

;;; ===================================================================
;;; Leg 1 — the representative, above the bound
;;; ===================================================================

(defparameter +representative-cells+
  '(("xs:integer(xs:double('1e30'))"                  "1000000000000000019884624838656")
    ("xs:integer(xs:double('1e38'))"                  "99999999999999997748809823456034029568")
    ("xs:integer(xs:double('1.5e20'))"                "150000000000000000000")
    ("xs:integer(xs:double('123456789012345678901'))" "123456789012345683968")
    ("xs:integer(xs:float('1e30'))"                   "1000000015047466219876688855040")
    ("xs:integer(xs:float('1e20'))"                   "100000002004087734272")
    ("xs:integer(xs:float('1.5e20'))"                 "150000003006131601408")
    ("xs:integer(xs:float('1e38'))"                   "99999996802856924650656260769173209088")
    ("xs:positiveInteger(xs:double('1e30'))"          "1000000000000000019884624838656")
    ("xs:negativeInteger(xs:double('-1e30'))"         "-1000000000000000019884624838656")
    ("xs:nonNegativeInteger(xs:double('1e30'))"       "1000000000000000019884624838656"))
  "Cells above 2^63, where the choice of representative is visible: the
   EXACT value of the double or float (internal record of 2026-10-28, 2026-10-28; each the
   CL truncation of the IEEE value, and QT4 xs-double-006/-007 and
   xs-float-005/-006 agree on the values they share in kind). Until then
   these were SaxonC's shortest names, arbitrated 2026-08-28.

   THE FLOAT ROWS ARE THE SHARP ONES. A float's exact value is its OWN:
   `xs:float('1e20')' is 100000002004087734272, neither 10^20 (the
   float's canonical string) nor 100000002004087730000 (the shortest
   name of the double it widens to, which is what the old rule answered).
   Widening a float to a double is exact, so the value does not change;
   only a string could.

   1.5e20 is a control: an exactly representable double whose exact
   value is already short, so it reads the same under either rule.

   The last three are the derived integer types, which reach the same
   sentence through F&O 18.3.4's step two and must answer the same
   integer as xs:integer itself.")

;;; ===================================================================
;;; Leg 2 — the bound, and where we deliberately differ from Saxon
;;; ===================================================================

(defparameter +boundary-cells+
  '(("xs:integer(xs:double('9.223372036854775E18'))"  "9223372036854774784")
    ("xs:integer(xs:double('9.223372036854776E18'))"  "9223372036854775808")
    ("xs:integer(xs:double('9.223372036854777E18'))"  "9223372036854777856")
    ("xs:integer(xs:double('-9.223372036854776E18'))" "-9223372036854775808")
    ("xs:integer(xs:double('-9.223372036854777E18'))" "-9223372036854777856")
    ("xs:integer(xs:float('9.223372036854776E18'))"   "9223372036854775808"))
  "2^63, both signs, and one double either side: since internal record of 2026-10-28
   (2026-10-28) there is NO switch here, and the three-cell run
   9223372036854774784 / 9223372036854775808 / 9223372036854777856 is
   exact, exact, exact. Until then the third was the shortest name
   9223372036854778000 — the rule changed representative above 2^63 —
   and these cells are where a revived bound would show.

   2^63 ITSELF stays a divergence from SaxonC, whose double->long cast
   saturates there (9223372036854775807 for a value exactly
   9223372036854775808); `cl:truncate' is exact, as F&O asks.")

;;; ===================================================================
;;; Leg 3 — the polarity companion
;;; ===================================================================

(defparameter +unchanged-cells+
  '(("xs:integer(xs:double('3.7'))"        "3")
    ("xs:integer(xs:double('-3.7'))"       "-3")
    ("xs:integer(xs:double('2.5'))"        "2")
    ("xs:integer(xs:double('-2.5'))"       "-2")
    ("xs:integer(xs:double('0.1'))"        "0")
    ("xs:integer(xs:double('-0.9'))"       "0")
    ("xs:integer(xs:double('1e17'))"       "100000000000000000")
    ("xs:integer(xs:decimal('5.5432'))"    "5")
    ("xs:integer(xs:decimal('-5.5432'))"   "-5")
    ("xs:integer('42')"                    "42")
    ("xs:byte(xs:double('100'))"           "100")
    ("xs:short(xs:double('-300'))"         "-300")
    ("xs:unsignedByte(xs:double('255'))"   "255")
    ("xs:long(xs:double('1e30'))"          "ERR:FORG0001")
    ("xs:unsignedLong(xs:double('1e30'))"  "ERR:FORG0001"))
  "Everything the representative rule must NOT reach.

   Truncation is toward ZERO, not floor and not round: -3.7 is -3 and
   -0.9 is 0. Those two, and the 2.5/-2.5 pair, are the cells that fail
   if someone reaches for ROUND or FLOOR while touching this path — a
   mistake the arm's own comment records having been made once already.

   The last two matter for a different reason: a BOUNDED subtype above
   the bound must still range-REFUSE. It would be easy to write a
   representative rule that returns a number where FORG0001 is owed,
   and these two cells are the difference between converting a value
   and accepting one.")

;;; ===================================================================
;;; Leg 4 — the decimal cast, which was a DEFECT rather than a choice
;;; ===================================================================

(defparameter +decimal-cells+
  '(("xs:decimal(xs:double('3.7'))"       "3.70000000000000017763568394002504646778106689453125")
    ("xs:decimal(xs:double('0.1'))"       "0.1000000000000000055511151231257827021181583404541015625")
    ("xs:decimal(xs:double('12345.678'))" "12345.677999999999883584678173065185546875")
    ("xs:decimal(xs:double('1234567.8'))" "1234567.80000000004656612873077392578125")
    ("xs:decimal(xs:float('3.7'))"        "3.7000000476837158203125")
    ("xs:decimal(xs:float('0.1'))"        "0.100000001490116119384765625")
    ("xs:decimal(xs:double('1e30'))"      "1000000000000000019884624838656")
    ("xs:decimal(xs:double('0.5'))"       "0.5")
    ("xs:decimal(xs:double('1e5'))"       "100000")
    ("xs:decimal(1)"                      "1")
    ("xs:decimal('3.70')"                 "3.7"))
  "A float or double cast to xs:decimal is answered EXACTLY, and this
   leg started life as a pinned divergence from SaxonC that turned out
   to be covering a defect.

   F&O 18.1.2.3 is not silent the way 18.1.2.4 is — TV is the
   xs:decimal value, WITHIN THE SET OF XS:DECIMAL VALUES THAT THE
   IMPLEMENTATION IS CAPABLE OF REPRESENTING, that is NUMERICALLY
   CLOSEST TO SV. Our decimal is an unbounded rational, so SV is in
   that set and the closest value to SV is SV. That clause exists for
   implementations whose decimal has limited precision; for one that
   does not, it means exactness. Saxon reads it the same way
   (`new BigDecimal(in)`, retaining more precision). Since internal record of 2026-10-28
   (2026-10-28) the integer cast truncates the same exact value, so
   `xs:decimal(xs:double('1e30'))' and `xs:integer(xs:double('1e30'))'
   are the same number.

   WHAT THE PIN WAS HIDING. The old answers were not a considered
   shortest-representative policy — there was no policy. The arm
   STRINGIFIED the value and parsed the result, XN:PARSE-DECIMAL-STRING
   does not read exponents, and the fallback handed a RATIO to
   MAKE-XPATH-DECIMAL with no SCALE, which silently dropped the
   fractional part. `xs:decimal(xs:double('1234567.8'))` answered
   **6172839**. The rule changed with the PRINTED FORM — 999999.9 kept
   its fraction, 1000000.1 became 10000001 — and that discontinuity is
   the tell that there was no rule.

   *A divergence recorded as a considered difference of opinion was a
   wrong answer wearing one.* The pin was right to exist — it stopped
   the answers drifting — but naming it a decision nobody had taken
   framed a defect as a preference, and nobody re-examines a
   preference.

   The last three cells are the controls that keep this honest: 0.5 is
   exactly representable and must stay SHORT, and the integer and
   string sources must not go anywhere near the float path.")

;;; ===================================================================

(defun run-cells (label cells)
  (let ((pass 0) (fail 0))
    (dolist (c cells)
      (destructuring-bind (expr want) c
        (let ((got (door expr)))
          (if (string= got want)
              (incf pass)
              (progn (incf fail)
                     (format t "  FAIL ~a ~a: want ~s, got ~s~%" label expr want got))))))
    (format t "  ~a: ~d pass, ~d fail~%" label pass fail)
    (values pass fail)))

(defun check (&key (verbose nil))
  "Which integer a float or double casts to, when more than one decimal
   names the same value.

   Four legs: the REPRESENTATIVE above 2^63 (exact, internal record of 2026-10-28), the
   BOUNDARY at 2^63 including the cell where we differ from Saxon, the
   UNCHANGED cells below it, and the DECIMAL cast, exact too.

   WHICH LEG INDICTS THE OLD CODE: only the first two. UNCHANGED and
   DECIMAL were green before internal record of 2026-10-28's change (as before the
   2026-08-28 one) and are green after — they catch a regression the
   change could introduce, not the rule it changed, and reporting them
   as evidence for it would be reading a constant as a measurement."
  (declare (ignorable verbose))
  (format t "~&numeric-cast-representative:~%")
  (let ((pass 0) (fail 0))
    (flet ((leg (label cells)
             (multiple-value-bind (p f) (run-cells label cells)
               (incf pass p) (incf fail f))))
      (leg "representative" +representative-cells+)
      (leg "boundary" +boundary-cells+)
      (leg "unchanged" +unchanged-cells+)
      (leg "decimal (exact, per 18.1.2.3)" +decimal-cells+))
    (format t "  numeric-cast-representative: ~d passed, ~d failed~%" pass fail)
    (values pass fail)))
