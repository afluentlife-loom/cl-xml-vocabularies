;;;; The function conversion rules as an algebra.
;;;;
;;;; XPath 3.1 §3.1.5.2 permits exactly three conversions and lexical
;;;; guessing is not among them: atomization, untypedAtomic casting,
;;;; and type promotion (F&O 3.1 appendix B.1). Everything here is one
;;;; of those three or a refusal.
(in-package #:cl-xml-vocabularies/coercion-kernel)

(defun promote-operands (a b)
  "The two operands of a B.2 operator, each converted to their
   COMMON-PROMOTED-TYPE — (values A' B'). Unchanged when the pair needs
   no conversion. Every operator site is meant to call this for a MIXED
   pair and keep its own same-representation fast path in front, since
   the hot rows of the perf ratchet (300,000 integer additions) should
   not pay two type lookups to learn they are integers."
  (let ((target (common-promoted-type (xt:xpath-type-of a) (xt:xpath-type-of b))))
    (if target
        (values (promote-to a target) (promote-to b target))
        (values a b))))

(defvar *language-version* :3.1
  "The XPath/XQuery/XSLT language version whose rules are in force, as
   :3.1 or :4.0. Bound by the host at its entry point and consulted by
   COMPARE-OPERANDS and, for a required named atomic type, by
   %CONVERT-TO-NAMED-TYPE (4.0's relabelling, and since internal record of 2026-11-06 S4 its
   Implicit Casting table, IMPLICITLY-CASTABLE-P) — never by the arithmetic
   door.

   IT IS NOT A GENERAL PROMOTION SWITCH, and that restraint is the whole
   design. spec:xpath-40#id-arithmetic “Arithmetic Expressions” @arithmetic-unchanged Arithmetic still says `if either of the items
   is of type xs:double, then both the values are cast to type
   xs:double' — the words 3.1 put in appendix B.2. ARITHMETIC PROMOTION
   DID NOT CHANGE. What changed is spec:xpath-40#id-value-comparisons “Value Comparisons”, and only
   that. A switch consulted by PROMOTE-OPERANDS would move both, and
   would be wrong in exactly the places b1-promotion-table-2026-09 and
   b2-operator-promotion-2026-09 made right.

   (XPath 4.0 has no appendix B at all: `type promotion' occurs zero
   times in the document, spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” carries a SYMMETRIC
   implicit-casting table in place of B.1's one-way lattice, and the B.2
   operator table is inlined into spec:xpath-40#id-arithmetic “Arithmetic Expressions” @b2-table-inlined unchanged. Measured 2026-09-20
   against the tracked draft.)

   Default :3.1, so every existing caller keeps its answer until a host
   binds this.

   THE 4.0 CITATIONS HERE NAME THEIR DOCUMENT — `spec:xpath-40#id-value-comparisons “Value Comparisons”',
   not a bare section — and that is load-bearing rather than tidy. A
   bare section number is resolved against the citing FILE'S directory,
   which for src/coercion-kernel/ is F&O 3.1; the rule implemented here
   is XPath 4.0's. When this function first landed (371961f) the
   document was in no registry, the declaration was therefore not
   recognised, the citations fell back to F&O 3.1, and
   `citation-targets' reported them as sections that document does not
   have. The six drafts are registered as citable now, so the
   declaration is believed and the deep link resolves.")

(defparameter *implemented-40-rules*
  '(("spec:xpath-40#id-value-comparisons “Value Comparisons”" . "value comparison is exact: the double converts to a
     decimal rather than the decimal widening, so comparison is transitive")
    ("spec:xpath-40#id-general-comparisons “General Comparisons”" . "an untypedAtomic compared with a numeric takes that
     numeric's primitive base type, not xs:double")
    ("spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”" . "the Implicit Casting table: an xs:string, an xs:double
     or a binary value is cast to xs:anyURI, xs:decimal or xs:float, or the
     other binary type, where 3.1 refuses it (IMPLICITLY-CASTABLE-P,
     internal record of 2026-11-06 S4)")
    ("spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: relabeling" . "the
     GENERAL rule: an atomic item of a primitive type P, not an instance of
     the expected type R derived from P, whose datum is in R's value space,
     is relabeled as an instance of R where 3.1 refuses it — an xs:decimal 2.0
     as xs:integer, an xs:integer 3 as xs:positiveInteger, an xs:string
     `a b' as xs:token (internal record of 2026-11-23, decision of 2026-11-23). Its owners, each for its own
     path: EVAL::RELABEL-ATOMIC at the 4.0 signature door, every argument a
     declared type converts (function arguments, lookups, dynamic calls; to
     any derived type, and to a schema's restriction); EVAL::RELABELED-INTEGER,
     the xs:integer case where none does: an operand of `to'
     (ATOMIZE-FOR-RANGE, internal record of 2026-11-22), an XSLT xs:integer parameter with no
     signature row (COERCE-INTEGER-ARG: fn:regex-group, fn:function-available)
     and an xs:integer* argument under XPath 1.0 compatibility
     (COERCE-INTEGER-LIST-ARG; internal record of 2026-11-23 S1). Its own key, apart from the
     Implicit Casting table's under the same section, so neither rule's cell
     vouches for the other (internal record of 2026-11-23, decision of 2026-11-23)"))
  "Every XPath/XQuery/XSLT 4.0 rule this engine actually implements,
   ENUMERATED — and it is deliberately short.

   WHY IT EXISTS. David, 2026-09-21, choosing how a host should select
   4.0: `separate opt-in but prioritise moving towards #1 so we get to
   #3', where

     #1 = `xsl:stylesheet version=\"4.0\"' selects 4.0 semantics,
     #2 = a separate opt-in, leaving version=\"4.0\" as XSLT's existing
          FORWARDS-COMPATIBLE mode,
     #3 = #1, once enough of 4.0 exists that honouring the declaration
          is not a lie.

   #2 is what LANGUAGE-VERSION-FOR builds. This list is what turns #3
   from a feeling into a TRIGGER: `enough of 4.0' is a count against
   the enumerated delta in docs/xpath40-delta-ledger.md — 103 new
   functions, 9 new xsl: elements, 50 new attributes, and the new
   syntax. Two comparison rules against that is why honouring
   version=\"4.0\" today would overpromise: a stylesheet declaring 4.0
   would get 4.0's comparison semantics and none of its features,
   which is a worse answer than forwards-compatible mode.

   ADD A LINE HERE WHEN A 4.0 RULE LANDS. The list is the measure, and
   a rule implemented without being listed is invisible to it — the
   same failure `enumeration-closed' exists to catch one level up.")

(defun language-version-for (requested &optional declared)
  "The language version to run under: :4.0 when DECLARED is :4.0; else
   REQUESTED when a host asked for one; else the version in force
   (*LANGUAGE-VERSION*, :3.1 unless a host bound it).

   REQUESTED is what an API caller passed: `(transform … :language-version
   :4.0)' or `(evaluate-xpath … :language-version :4.0)'. DECLARED is what
   the text itself asks for — for XSLT, CL-XML-VOCABULARIES/XSLT::
   STYLESHEET-LANGUAGE-VERSION, :4.0 for a stylesheet whose version
   XSLT-40-COMPILE-P admits, else NIL. Either selects 4.0 and neither
   deselects it: the rule an XQuery version declaration already follows
   (XQUERY:DECLARED-LANGUAGE-VERSION, 2026-10-11).

   THE DECISION, AND WHAT CHANGED (2026-10-14). David, 2026-09-21, chose
   `separate opt-in but prioritise moving towards #1 so we get to #3' —
   #1 being `xsl:stylesheet version=\"4.0\"' selects 4.0 semantics, #2 a
   separate opt-in, #3 #1 once enough of 4.0 exists (see
   *IMPLEMENTED-40-RULES*). Until 2026-10-14 this function was #2 and
   ignored DECLARED, because version=\"4.0\" already meant forwards
   compatible mode to an XSLT 3.0 processor and honouring it would have
   promised a 4.0 the engine did not have. On 2026-10-14 David decided:
   `we'll honour the version number in the stylesheet' — #3. A stylesheet
   declaring 3.0 keeps 3.1's rules (the 4.0 comparison rules would change
   its answers: sx-gc-eq-016 and its kin in the XSLT 4.0 corpus are
   version 3.0 stylesheets expecting 3.0's); one declaring 4.0 gets 4.0's.

   The other reading — a processor configured as 4.0 whatever the
   stylesheet says — is one edit, and not here: XSLT-40-COMPILE-P, the
   door every XSLT 4.0 behaviour asks, STYLESHEET-LANGUAGE-VERSION
   included."
  (if (eq declared :4.0)
      :4.0
      (or requested *language-version*)))

(defun %exact-rational (value)
  "VALUE's exact rational value, or NIL when it has none — a non-finite
   float, or a shape the kernel does not read as a number.

   A CL double-float IS a dyadic rational, so CL:RATIONAL is the exact
   conversion spec:xpath-40#id-value-comparisons “Value Comparisons” asks for and no new numeric tower is
   needed. CL:RATIONALIZE would be the WRONG function here: it returns
   the simplest rational that reads back as the same float, which is the
   opposite of what the REC wants — it would make 3.1e0 into 31/10 and
   `3.1 = 3.1e0' true again."
  (let* ((v (xt:unwrap value))
         (r (if (cl-xml-vocabularies/xnum:xpath-decimal-p v)
                (cl-xml-vocabularies/xnum:xpath-decimal-value v)
                v)))
    (cond ((rationalp r) r)
          ((and (floatp r) (cl-xml-vocabularies/xnum:finite-p r)) (rational r))
          (t nil))))

(defun %exactly-comparable-pair (a b)
  "For a mixed numeric pair, (values A' B' T) with both operands as
   EXACT CL rationals; otherwise (values A B NIL).

   spec:xpath-40#id-value-comparisons “Value Comparisons” @exact-conversion-rule, verbatim: `A decimal value is no longer converted
   to double, instead the double is converted to a decimal without loss
   of precision.' 3.1e0 becomes
   3.100000000000000088817841970012523233890533447265625, which is the
   number the REC prints when it explains why `3.1 = 3.1e0' is now
   false.

   WHY THE SPEC MADE THAT CHANGE, WHICH IS THE PART A READER OF THIS
   CODE CANNOT OTHERWISE RECOVER:
   spec:xpath-40#id-incompatibilities-31 (implements)
   “This change is made to ensure that comparison operations are fully
   transitive”.

   Widening is not transitive, and the counterexample is three lines.
   With a = the decimal 3.1, b = the double 3.1e0, and c = b's exact
   decimal value, XPath 3.1 answers a = b TRUE (both widen to the same
   double), b = c TRUE, and a = c FALSE — so equality is not an
   equivalence relation, and any algorithm that assumes one (sorting,
   grouping, distinct-values, a hash bucket) is built on sand. 4.0
   answers FALSE / TRUE / FALSE, which is transitive. Measured on this
   engine 2026-09-20, both versions, and pinned as a cell in
   tools/coercion-kernel-check.lisp — the cell tests the PROPERTY, not
   the mechanism.

   That rationale lived only in the check file and the narrative until
   2026-09-20, when a controlled reading experiment found that agents
   given this function could state WHAT it does and not WHY: the
   justification was one file away and therefore out of reach. See
   memory:narrative/block-documentation-experiments-2026-09.

   WHICH PAIRS: only decimal-family against float or double. That is not
   a simplification — it is the COMPLETE SET of lossy rungs in B.1.
   xs:float to xs:double is exact (IEEE binary32 widens to binary64
   without loss), a pair inside one family needs no conversion at all,
   and anyURI/string is not numeric. On every other pair 3.1 and 4.0
   agree, and returning NIL is how this says so rather than converting
   needlessly.

   NaN DECLINES; AN INFINITY IS KEPT. NaN and the infinities have no
   rational value and CL:RATIONAL signals on them. A comparison involving
   NaN is disposed of by an earlier step of spec:xpath-40#id-value-comparisons “Value Comparisons” @nonfinite-declines.
   An infinity against a decimal is returned AS ITSELF beside the
   decimal's exact rational — 4.0 converts both operands to xs:decimal
   `Except for the special values NaN and positive and negative
   infinity', and fn:compare's `Positive infinity is equal to itself and
   greater than any other value' — so the pair is unequal and ordered
   with the infinity outside. Until internal record of 2026-12-15 it declined, on the claim
   that the 3.1 widening decides it because the infinity stays an
   infinity; it does not at the overflow edge, where the widening casts
   10^39 to xs:float INF and answers equal."
  (let* ((ka (xt:xpath-type-of a))
         (kb (xt:xpath-type-of b))
         (a-dec (and ka (xt:xpath-subtype-p ka :decimal)))
         (b-dec (and kb (xt:xpath-subtype-p kb :decimal)))
         (a-flt (and ka (member ka '(:float :double))))
         (b-flt (and kb (member kb '(:float :double)))))
    (if (or (and a-dec b-flt) (and b-dec a-flt))
        (let ((ra (%exact-rational a))
              (rb (%exact-rational b)))
          (cond ((and ra rb) (values ra rb t))
                ((and ra (cl-xml-vocabularies/xnum:infinite-p b)) (values ra (xt:unwrap b) t))
                ((and rb (cl-xml-vocabularies/xnum:infinite-p a)) (values (xt:unwrap a) rb t))
                (t (values a b nil))))
        (values a b nil))))

(defun compare-operands (a b)
  "The two operands of a COMPARISON, reconciled under *LANGUAGE-VERSION*
   — (values A' B'). The comparison-purposed sibling of
   PROMOTE-OPERANDS, which remains the ARITHMETIC door.

   THE SPLIT BY PURPOSE CAME FIRST, AND HAD TO. Both doors were ONE
   function until 2026-09-20, deliberately, so there would be one place
   to be wrong. XPath 4.0 is what makes them two: it changed comparison
   (spec:xpath-40#id-value-comparisons “Value Comparisons”) and left arithmetic alone (spec:xpath-40#id-arithmetic “Arithmetic Expressions”). Making the shared
   function version-aware would have moved arithmetic too, silently, in
   the one direction the REC says not to move it.

   Measured at the split, PROMOTE-OPERANDS had SEVEN callers — five
   comparisons (XPATH-VALUE-COMPARE through PROMOTE-NUMERIC-PAIR,
   XPATH-VALUES-EQUAL, XPATH-DEEP-EQUAL-DISPATCH, SORT-KEY-ITEM-LESS-P,
   XQUERY:ORDER-LESS-P) and two arithmetic (FN:%NUMERIC-SUM,
   TYPED-MATH:PROMOTE-PAIR). The five moved here; the two did not. That
   enumeration is the claim this function makes about its own reach, and
   it is the one claim here that NOTHING CHECKS: a new caller of
   PROMOTE-OPERANDS that is really a comparison would be wrong in 4.0
   and this function cannot see it. The cells in
   tools/coercion-kernel-check.lisp (CHECK-VERSION-SWITCH) hold the
   behaviour of both doors; the PARTITION of callers between them is
   held by review, and by `cg:callers' on both names.

   UNDER :3.1 THIS IS PROMOTE-OPERANDS — it delegates, so selecting 3.1
   is not a second implementation of 3.1 that could drift from the
   first.

   UNDER :4.0 a decimal against a float or double is compared EXACTLY;
   every other pair falls through to the same widening, because every
   other rung is already exact and 4.0 changed nothing about them.

   THE OPERANDS MAY BE ITEMS AS SUPPLIED, AND THE RESULT IS BARE. An
   infinity is the keyword :+INF / :-INF, which XT:XPATH-TYPE-OF reads as
   xs:double; an xs:float infinity is a typed value wrapping that keyword,
   and unwrapping it first loses the one fact the overflow edge turns on.
   B.1 promotes a decimal to the type of the float it meets — `created by
   casting the original value to the required type' (spec:xpath-31#promotion
   “Type Promotion”) — and the engine's cast of a decimal past the float
   range is INF, so 10^39 against xs:float('INF') is INF against INF, while
   against xs:double('INF') it is a finite double against INF. A caller
   that hands the wrapped item gets that right; both answers come back
   unwrapped (XT:UNWRAP), so a caller compares bare values whichever it
   handed in (internal record of 2026-12-15)."
  (multiple-value-bind (x y)
      (if (eq *language-version* :4.0)
          (multiple-value-bind (a2 b2 exact) (%exactly-comparable-pair a b)
            (if exact
                (values a2 b2)
                (promote-operands a b)))
          (promote-operands a b))
    (values (xt:unwrap x) (xt:unwrap y))))

(defun numeric-value-p (item)
  "Is ITEM, unwrapped, a value of one of the four numeric types: a CL real
   (an xs:decimal struct unwraps to its rational) or an infinity, the
   keyword :+INF / :-INF? NaN is NOT one here: every door disposes of it
   first, by its own rule (NaN ne NaN for eq, NaN equal to NaN for
   deep-equal and distinct-values). The test the equality doors use to
   route a pair to NUMERIC-EQUAL-P; NUMBERP alone, their test until
   internal record of 2026-12-15, let an infinity fall through to EQUAL, so 10^309 was not
   deep-equal to xs:double('INF') although it is eq to it."
  (let ((v (xt:unwrap item)))
    (or (realp v) (eq v :+inf) (eq v :-inf))))

(defun numeric-pair-p (a b)
  "Are A and B, items as supplied or bare, BOTH numeric values
   (NUMERIC-VALUE-P)? The one test every equality door asks before it
   hands the pair to NUMERIC-EQUAL-P — fn:index-of's and distinct-values'
   (XPATH-VALUES-EQUAL) and fn:deep-equal's three entries
   (XPATH-DEEP-EQUAL-ITEM, DEEP-EQUAL-ITEM-STEP, DEEP-EQUAL-ATOMICS-40-P).
   Each door spelled it as its own conjunction when internal record of 2026-12-15 routed them
   here; one question, asked by name, is the plan's own design: one
   decision, many doors."
  (and (numeric-value-p a) (numeric-value-p b)))

(declaim (inline infinity-as-supplied))

(defun infinity-as-supplied (value item)
  "The operand to hand COMPARE-OPERANDS for VALUE, a bare operand a caller
   unwrapped from ITEM and may since have converted: ITEM itself when VALUE
   is an infinity and still ITEM's own unwrapped value, else VALUE. An
   infinity is the keyword :+INF / :-INF whatever its type, so only the
   wrapper says an xs:float infinity is a float — and B.1 casts 10^39 to
   xs:float INF but to a finite xs:double (COMPARE-OPERANDS, internal record of 2026-12-15). A
   VALUE the caller has converted (an untypedAtomic cast to the partner's
   type) is not ITEM's, and is handed over as it is. XPATH-VALUE-COMPARE
   asks it of both operands; it wrote the same guard twice until it was
   one question here.

   INLINE, AND ASKED OF VALUE AS IT IS (internal record of 2026-12-16). Every value and general
   comparison asks this twice, almost always of two finite numbers, and
   behind a full call that reached XNUM:INFINITE-P's unwrapper (a call
   through *TYPED-VALUE-UNWRAPPER*, then XT:UNWRAP) it cost ~136
   instructions a comparison: xslt-vars +1.2% and xslt-params +1.0% at
   033874cff. The answer is the same: a VALUE that is a WRAPPER round an
   infinity is never EQ to ITEM's unwrapped value (XT:UNWRAP strips every
   wrapper), so it was always handed over as itself; only a BARE :+INF /
   :-INF can be ITEM's own, and two EQ tests ask that."
  (if (and (or (eq value :+inf) (eq value :-inf)) (eq value (xt:unwrap item)))
      item
      value))

(defun numeric-equal-p (a b)
  "op:numeric-equal for two numeric items A and B AS SUPPLIED — wrapped or
   bare, never unwrapped first (COMPARE-OPERANDS says why: an xs:float
   infinity is typed only by its wrapper). The pair is reconciled by
   COMPARE-OPERANDS, B.2's comparison door, and compared: an infinity
   equals only the same infinity — `INF equals INF, and -INF equals -INF'
   (spec:fn-31#func-numeric-equal “op:numeric-equal”) — and a decimal that
   promotes past the range IS that infinity, so it is equal to it.

   THE ONE OWNER of numeric equality for every equality door: the value
   comparison's (XPATH-VALUE-COMPARE, through PROMOTE-NUMERIC-PAIR, asks
   COMPARE-OPERANDS itself), fn:index-of's and distinct-values'
   (XPATH-VALUES-EQUAL), and fn:deep-equal's at every entry
   (XPATH-DEEP-EQUAL-ITEM, DEEP-EQUAL-ITEM-STEP, DEEP-EQUAL-ATOMICS-40-P,
   the number method of XPATH-DEEP-EQUAL-DISPATCH), which grouping
   confirms with. Map keys are NOT a caller: op:same-key compares exactly
   (spec:fn-31#func-same-key “op:same-key”), so a finite decimal is never
   the same key as an infinity. Before internal record of 2026-12-15 each door spelled this
   body itself over unwrapped operands, and the pilot that proved the
   grouping keys a partition found the three judgments apart at the
   overflow edge: xs:float('INF') eq 10^39 false, deep-equal of
   xs:double('INF') and 10^309 false while eq was true."
  (multiple-value-bind (x y) (compare-operands a b)
    (if (or (keywordp x) (keywordp y)) (eq x y) (= x y))))

(defun numeric-less-p (a b)
  "op:numeric-less-than for two numeric items A and B AS SUPPLIED (NaN
   disposed of by the caller): the pair reconciled by COMPARE-OPERANDS, as
   NUMERIC-EQUAL-P reconciles it, and ordered with the infinities at the
   ends. THE ONE OWNER of numeric order for the ordering doors: the sort
   family (FN::SORT-KEY-ITEM-LESS-P: fn:sort, array:sort, fn:sort-by,
   fn:highest, fn:lowest) and XQuery's order by (XQUERY::ORDER-LESS-P). Until
   2026-12-15 the sort family unwrapped its keys first, so xs:float('INF')
   reached it as a bare infinity and 10^39 stayed a finite double: the sort
   put INF after 10^39, where lt (3.1) says the two are equal."
  (multiple-value-bind (x y) (compare-operands a b)
    (cl-xml-vocabularies/xnum:xnum< x y)))

(defun wildcard-instance-p (value wildcard host)
  "Is VALUE an instance of the bare wildcard item type WILDCARD —
   :MAP, :ARRAY or :FUNCTION (`map(*)`, `array(*)`, `function(*)`)?

   Maps and arrays ARE function items (XPath 3.1 §2.5.5.7), so
   :FUNCTION admits them; a narrower predicate here was caught by the
   XSLT-side matrix on first run, 2026-08-25."
  (ecase wildcard
    (:map (xm:xdm-map-p value))
    (:array (and (vectorp value) (not (stringp value))))
    (:function (or (funcall (host-function-item-p host) value)
                   (functionp value)
                   (xm:xdm-map-p value)
                   (and (vectorp value) (not (stringp value)))))))

(defun %qname-family-p (identity)
  "Is IDENTITY xs:QName or xs:NOTATION, or derived from one? These are
   the two atomic types xs:untypedAtomic does NOT cast to.
   XPath 3.1 §3.1.5.2, verbatim: `If the expected type is xs:QName or
   xs:NOTATION, or a type derived from one of these, and the value is
   xs:untypedAtomic, a type error is raised [err:XPTY0117]'."
  (or (xt:xpath-subtype-p identity :QName)
      (xt:xpath-subtype-p identity :NOTATION)))

(defun promotable-p (identity kind)
  "F&O 3.1 appendix B.1, the whole of it: the xs:decimal family
   (xs:integer included, by subtype) promotes to xs:float and to
   xs:double, xs:float promotes to xs:double, and xs:anyURI promotes
   to xs:string. Promotion applies to NUMERIC (and anyURI) VALUES —
   never a cast from a string, which is why KIND is the value's own
   type and not its lexical shape.

   EXPORTED since 2026-09-10 as THE promotion table: the XPath function
   door (CONVERT-FN-ITEM in the evaluator) consults it too, where it
   used to carry its own inline arms — and those arms lacked the
   xs:float → xs:double rung for as long as they existed, while this
   table had it. Two doors, one table; a rung added here is added at
   both."
  (case identity
    ((:float :double)
     (or (xt:xpath-subtype-p kind :decimal)
         (and (eq identity :double) (eq kind :float))))
    (:string (xt:xpath-subtype-p kind :anyURI))
    (t nil)))

(defparameter +implicit-casts-40+
  '((:double . :decimal) (:float . :decimal) (:double . :float)
    (:string . :anyURI)
    (:hexBinary . :base64Binary) (:base64Binary . :hexBinary))
  "XPath 4.0's Implicit Casting table, (FROM . TO), less the entries that
   are B.1's promotions already (PROMOTABLE-P: the decimal family to xs:float
   and xs:double, xs:float to xs:double, xs:anyURI to xs:string).
   spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: `If there is an entry
   (from, to) in the following table such that J is an instance of from,
   and to is R, then J is cast to type R.' A 4.0 rule: 3.1 refuses each of
   these. ONE TABLE for every door since internal record of 2026-11-06 S4: the evaluator's
   XPath door (EVAL::%IMPLICITLY-CAST-P) carried its own copy, and this
   kernel, which every XSLT as= door reaches, had none — so under XSLT 4.0
   `<xsl:variable as=\"xs:anyURI\" select=\"'a'\"/>' was XTTE0570 at run
   time while the static door (EVAL::+STATIC-IMPLICIT-CASTS-40+) and the
   XPath door both cast it.")

(defun implicitly-castable-p (identity kind)
  "Is there an entry (from, to) of +IMPLICIT-CASTS-40+ with TO the required
   type IDENTITY and KIND, the item's own type, an instance of FROM? TO is
   compared by identity and KIND through the type hierarchy, the table's
   note: `The item type in the to column must match R exactly; however, J
   may belong to a subtype of the type in the from column.' The CALLER asks
   it under 4.0 only (%CONVERT-TO-NAMED-TYPE, EVAL::%IMPLICITLY-CAST-P)."
  (and kind
       (loop for (from . to) in +implicit-casts-40+
               thereis (and (eq identity to) (xt:xpath-subtype-p kind from)))))

(defparameter +promotion-targets+ '(:float :double :string)
  "The types a MIXED operand pair can be converted to, least first —
   XPath 3.1 B.2's \"the first type in the ordered list into which all
   operands can be converted by subtype substitution and type
   promotion\". xs:integer and xs:decimal are deliberately not targets:
   a pair inside the decimal family needs no conversion at all (integer
   + integer is integer, B.2's own example) — a pair in one subtype
   chain, and since 2026-10-08 two siblings too, which are both
   xs:decimal by subtype substitution — and a pair that needs no
   conversion is COMMON-PROMOTED-TYPE's NIL.")

(defun %convert-to-named-type (value host type identity local-name)
  "VALUE against a required item type that NAMES an atomic type —
   IDENTITY being a keyword built-in or a host schema-type object.
   The four conversions XPath 3.1 §3.1.5.2 and F&O 3.1 appendix B.1
   permit, in the order they are tried: the identity (already an
   instance), the xs:QName/xs:NOTATION refusal, the xs:untypedAtomic
   cast, and promotion. Anything else is refused.

   Split out of CONVERT-ITEM so that each of the two reads as one
   judgment: CONVERT-ITEM decides WHICH KIND of required type it has,
   this decides what to do with a NAMED one."
  ;; UNTYPED is computed LAZILY: the overwhelmingly common case is
  ;; the first clause — the value is already an instance — and an
  ;; eager HOST-UNTYPED-ATOMIC-P call charges every one of those a
  ;; funcall it never reads. The first cut computed it eagerly, and
  ;; the original this was extracted from did not.
  ;;
  ;; Honesty about the number: this was written believing it fixed
  ;; an as-calls ratchet reading of 1.48/1.48 in the gate. It did
  ;; not — nine samples of the extracted build read 1.41-1.47 (mean
  ;; 1.439) against main's 1.44, so the gate reading was noise on a
  ;; ceiling that sits three hundredths above the mean, and the
  ;; whole extraction costs nothing measurable on this path. The
  ;; laziness is kept because it is the shape the original had and
  ;; is free; it is NOT a repair, and a comment claiming a
  ;; measurement it did not make is worse than no comment.
  (let* ((atom (funcall (host-atomize host) value))
         (schema-type-p (funcall (host-schema-type-p host) identity))
         (untyped :unset))
    (macrolet ((untyped-p ()
                 '(if (eq untyped :unset)
                      (setf untyped (funcall (host-untyped-atomic-p host) atom))
                      untyped)))
    (cond
      ;; Already an instance: the identity conversion.
      ((if schema-type-p
           (funcall (host-schema-type-instance-of-p host) value identity)
           (xt:xpath-subtype-p (xt:xpath-type-of atom) identity))
       value)
      ;; spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”'s relabeling, under 4.0 only: `If R is derived
      ;; from some primitive atomic type P, then J is relabeled as an
      ;; instance of R if … J is an instance of P. J is not an instance of
      ;; R. The datum of J is within the value space of R.' The host answers
      ;; it (HOST-RELABEL), as the XQuery door does through the same
      ;; evaluator judgment; NIL falls through to the 3.1 arms.
      ;; IDENTITY may be a schema's type: the host relabels to it too.
      ((and (eq *language-version* :4.0)
            (not (funcall (host-untyped-atomic-p host) atom))
            (funcall (host-relabel host) atom identity local-name type)))
      ;; The one untypedAtomic that does not cast.
      ((and (%qname-family-p identity) (not schema-type-p) (untyped-p))
       (funcall (host-refuse host) :untyped-to-qname type))
      ;; untypedAtomic casts — checked on the ATOMIZED value, not on
      ;; VALUE itself. A node only reveals it is untypedAtomic once
      ;; atomized; checking the raw node answered NIL for every
      ;; node-sourced value and refused the ordinary
      ;; as="xs:date" select="@date" (XSLT30TS accumulator-089).
      ((untyped-p)
       (let ((s (xt:tv-value atom)))
         (if schema-type-p
             (funcall (host-cast-to-schema-type host) s identity type)
             (funcall (host-cast host) s local-name type))))
      ;; Promotion, and ONLY promotion — never interconversion. A
      ;; first cut promoted in both directions (xs:double into
      ;; xs:decimal) to rescue one W3C case; Saxon-HE calls that a
      ;; type error, and the case failed on a different assertion
      ;; either way (review, 2026-08-23).
      ((promotable-p identity (xt:xpath-type-of atom))
       (funcall (host-promote host) (xt:unwrap atom) local-name type))
      ;; …and under 4.0 the rest of the Implicit Casting table
      ;; (IMPLICITLY-CASTABLE-P): `J is cast to type R' — the ATOM, not its
      ;; lexical form (a double's canonical lexical has an exponent no
      ;; xs:decimal lexical admits), and through the host's promotion, which
      ;; does not re-code: a value R cannot hold (NaN as xs:decimal) is the
      ;; cast's own error, as at the XPath door (internal record of 2026-11-06 S4)
      ((and (eq *language-version* :4.0)
            (implicitly-castable-p identity (xt:xpath-type-of atom)))
       (funcall (host-promote host) atom local-name type))
      (t (funcall (host-refuse host) :not-an-instance type))))))

(defun reaches-p (kind target)
  "Can a value of type KIND stand where TARGET is expected — by subtype
   substitution (it IS a TARGET) or by one rung of PROMOTABLE-P?"
  (or (xt:xpath-subtype-p kind target)
      (promotable-p target kind)))

(defun convert-item (value host type &key identity local-name name-shaped wildcard)
  "Convert one VALUE to a required item type, by the function
   conversion rules. Returns the converted value, or VALUE unchanged
   when it is already an instance. Never returns on a refusal: it
   calls HOST-REFUSE with a reason from *CONVERSION-REASONS*.

   TYPE is the caller's own designator for the required item type —
   a string on the XSLT side, anything at all elsewhere. The kernel
   NEVER inspects it; it is handed back to the host so that a refusal
   or a cast can name the type the way its own surface syntax spells
   it. The required item type itself arrives ALREADY RESOLVED, as the
   caller's parse of it:

     WILDCARD      :MAP / :ARRAY / :FUNCTION for a bare wildcard item
                   type, NIL otherwise.
     IDENTITY      the atomic type the item type names — a KEYWORD for
                   an XSD built-in, or a host schema-type object — and
                   NIL when it names no atomic type.
     LOCAL-NAME    that type's bare NCName, for the host's constructor
                   dispatch.
     NAME-SHAPED   whether the item type was an EQName at all. With
                   IDENTITY NIL this is the difference between `a name
                   that resolves to nothing' (refuse: :NOT-A-TYPE) and
                   `grammar the coercer has nothing to say about'
                   (pass VALUE through).

   The kernel does no PARSING and no string comparison: `item()' and
   `node()' never reach here, because they are the caller's grammar,
   not this algebra's. That division is the point — a host with a
   different surface syntax reuses every line below it."
  (cond
    (wildcard
     (if (wildcard-instance-p value wildcard host)
         value
         (funcall (host-refuse host) :not-an-instance type)))
    ;; A TAGGED xs:untypedAtomic — an explicit construction, or a node
    ;; whose atomization tags its string-value — casts to the declared
    ;; type through the host's validating pipeline, for EVERY keyword
    ;; identity, AHEAD of the instance test below. Without the
    ;; precedence, an untypedAtomic "maybe" bound to xs:boolean passed
    ;; its own instance test while every other type refused it.
    ;;
    ;; xs:anyAtomicType, xs:string and xs:anyURI are excluded: an
    ;; untypedAtomic item is already an instance of xs:anyAtomicType
    ;; and is retained as it is (XPath 3.1 §3.1.5.2 casts only "to
    ;; the expected atomic type", a concrete one). Casting it read the
    ;; text as a NUMBER — a template as="xs:anyAtomicType" answering a
    ;; duration printed NaN (XSLT30TS as-0142, 2026-09-06).
    ;;
    ;; The cheap pre-tests come first and are the caller's to keep:
    ;; the 1M-integer ratchet case pays 3 ns an item if this clause
    ;; atomizes every item before the instance test sees it.
    ((and (keywordp identity)
          (not (numberp value)) (not (stringp value))
          (or (xt:typed-value-p value) (funcall (host-node-p host) value))
          (funcall (host-untyped-atomic-p host) (funcall (host-atomize host) value))
          (not (member identity '(:string :anyURI :anyatomictype))))
     (if (%qname-family-p identity)
         (funcall (host-refuse host) :untyped-to-qname type)
         (funcall (host-cast host)
                  (xt:tv-value (funcall (host-atomize host) value))
                  local-name type)))
    (identity (%convert-to-named-type value host type identity local-name))
    ;; An EQName that resolves to no type at all.
    (name-shaped (funcall (host-refuse host) :not-a-type type))
    ;; Grammar this algebra has nothing to say about.
    (t value)))

(defun common-promoted-type (kind-a kind-b)
  "B.2 for an operand PAIR: the least type in +PROMOTION-TARGETS+ that
   both kinds reach, or NIL when no conversion applies — because one
   kind is already a subtype of the other (the value keeps its type:
   subtype substitution), or because no rung joins them (then the
   operator table decides, and usually refuses).

   Derived from PROMOTABLE-P and nothing else, so B.1's four rungs are
   the whole of this function's knowledge: decimal-family with float →
   :float; anything numeric with double → :double; anyURI-family with
   string-family → :string. §3.7.1 says the same in words for value
   comparison, F&O 3.1 §14.4.3 for min/max, B.2 for every operator.

   Until 2026-09-10 each operator site carried its own copy of this
   order as CL representation tests (double-float over single-float
   over rational), and one of them — the eq-family's — ran it the WRONG
   WAY, coercing a double DOWN to single-float so that
   index-of((xs:float(0.1)), xs:double(0.1)) found a match where `eq`
   beside it answered false."
  (cond ((or (null kind-a) (null kind-b)) nil)
        ((or (xt:xpath-subtype-p kind-a kind-b)
             (xt:xpath-subtype-p kind-b kind-a))
         nil)
        ;; Two SIBLINGS inside xs:decimal — xs:positiveInteger with
        ;; xs:unsignedShort, xs:nonPositiveInteger with xs:long — are not
        ;; one subtype chain, but both ARE xs:decimal: subtype
        ;; substitution joins them and no value is converted. Until
        ;; 2026-10-08 they fell to the rung search below, which found
        ;; :float (decimal-family reaches float), so
        ;; max((xs:positiveInteger(123), xs:unsignedShort(124))) answered
        ;; 124.0e0 and lost the type F&O 3.1 §14.4.3 fn:max says 3.1
        ;; retains (QT3 fn-max-14/15, fn-min-14/15).
        ((and (xt:xpath-subtype-p kind-a :decimal)
              (xt:xpath-subtype-p kind-b :decimal))
         nil)
        (t (find-if (lambda (target)
                      (and (reaches-p kind-a target) (reaches-p kind-b target)))
                    +promotion-targets+))))

(defun cardinality-of-marker (marker)
  "The occurrence indicator MARKER (\"?\", \"*\", \"+\", or none) as a
   keyword. An unmarked item type is EXACTLY ONE."
  (cond ((null marker) :exactly-one)
        ((equal marker "?") :zero-or-one)
        ((equal marker "*") :zero-or-more)
        ((equal marker "+") :one-or-more)
        (t :exactly-one)))

(defun common-promoted-type* (kinds)
  "B.2 over a whole sequence (fn:min, fn:max, fn:sum, fn:avg): the type
   every kind in KINDS reaches, folding pairwise — the wider of two
   kinds in one subtype chain, else their COMMON-PROMOTED-TYPE. NIL for
   no kinds. A kind no rung joins to the accumulated type is left
   where it is: the caller's operator table, not this fold, refuses
   it.

   The second value, PROMOTED-P, is true when some step took a rung of
   B.1 (a COMMON-PROMOTED-TYPE that converts), false when every kind
   joined the first by subtype substitution alone. Only then is a value
   converted: spec:fn-31#func-max casts `If the resulting sequence
   contains values that are instances of more than one primitive type',
   and its note — `Version 3.1 requires that the returned value retains
   its original type. This does not apply, however, where type promotion
   is needed to convert all the values to a common primitive type'. The
   type alone cannot say it: a value of a schema type derived from
   xs:float has the kind :FLOAT, so two of them fold to :FLOAT with
   nothing promoted, and fn:min/fn:max converted them to plain xs:float
   until 2026-12-16."
  (let ((acc (first kinds)) (promoted-p nil))
    (dolist (k (rest kinds) (values acc promoted-p))
      (let ((c (common-promoted-type acc k)))
        (cond (c (setf acc c promoted-p t))
              ((xt:xpath-subtype-p acc k) (setf acc k)))))))

(defun cardinality-admits-p (n cardinality)
  "Does CARDINALITY admit N items? TOTAL over the five keywords
   CARDINALITY-OF-MARKER can produce plus :EXACTLY-ZERO, which
   `empty-sequence()' carries in its NAME rather than in a marker."
  (ecase cardinality
    (:exactly-zero (zerop n))
    (:exactly-one (= n 1))
    (:zero-or-one (<= n 1))
    (:one-or-more (>= n 1))
    (:zero-or-more t)))

(defun promote-to (value target)
  "VALUE converted to TARGET as B.1 converts it, for the value shapes
   the kernel can see: a CL real, an xs:decimal struct or a typed value
   carrying one, to :float or :double (the decimal's exact value rounded
   once by the engine, :+INF / :-INF past the range; the float's own
   value — B.1's two rules). Any other VALUE, or any other TARGET, is
   returned unchanged — the kernel promotes the value space B.1 names
   and nothing else, so NaN and the infinities (which are already
   doubles) pass through.

   NO :STRING ARM. COMMON-PROMOTED-TYPE does name :string for an
   xs:anyURI with an xs:string (B.1's URI promotion), but no such pair
   reaches here: a comparison reads an xs:anyURI as the string it holds
   before its operands are promoted, fn:min and fn:max cast both to
   xs:string themselves (F&O 3.1 fn:max: `If each value is an instance
   of one of the types xs:string or xs:anyURI, then all the values are
   cast to type xs:string'), and arithmetic and fn:sum refuse the pair
   (XPTY0004, FORG0006). The arm that took an anyURI's string here was
   deleted on 2026-12-15, after cells showed each of those doors decides
   first and none entered this function."
  (let* ((v (xt:unwrap value))
         (r (if (cl-xml-vocabularies/xnum:xpath-decimal-p v)
                (cl-xml-vocabularies/xnum:xpath-decimal-value v)
                v)))
    (case target
      ;; a rational rounded by the engine (XNUM:PROMOTE-TO-FLOAT, internal record of 2026-12-08,
      ;; decision of 2026-12-08): :+INF / :-INF past the range, in the value space
      (:float (if (realp r) (cl-xml-vocabularies/xnum:promote-to-float r 'single-float) value))
      (:double (if (realp r) (cl-xml-vocabularies/xnum:promote-to-float r 'double-float) value))
      (t value))))
