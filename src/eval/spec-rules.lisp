;;;; spec-rules.lisp — normative SENTENCES as declared, checkable data.
;;;;
;;;; THE GAP THIS FILLS. `spec-codes.lisp` declares the error CODES this
;;;; engine can raise, and `tools/spec-code-conformance.lisp` checks the
;;;; declaration against the raise sites. Nothing does the equivalent
;;;; for the SENTENCES the engine implements. A spec quote in a
;;;; docstring is an unchecked claim, and this codebase has hundreds of
;;;; them — 2026-08-28 alone turned up three that had drifted:
;;;; `cast-source-kind` claiming strings subsume anyURI (an explicit
;;;; `:any-uri` early return had been added), `+SPEC-ERROR-CODES+`
;;;; glossing FOCA0002 as an fn:QName concern (which hid the cast door's
;;;; obligation and 93 failing cases), and `mechanism-key` asserting
;;;; that 256 rows sharing a key were one fix (160 of them were absent
;;;; features).
;;;;
;;;; WHY THE PROSE ADMITS THIS AT ALL. F&O's operative sentences are
;;;; already written in set language, which is David's observation and
;;;; the reason this is worth trying. F&O §19.1.2.3 is not description, it
;;;; is a specification of a selection:
;;;;
;;;;     TV is the xs:decimal value, WITHIN THE SET OF xs:decimal values
;;;;     that the implementation is capable of representing, that is
;;;;     NUMERICALLY CLOSEST TO SV. If two values are EQUALLY CLOSE,
;;;;     then the one that is CLOSEST TO ZERO is chosen.
;;;;
;;;; — a domain, a metric to minimise over it, and a tie-break. That is
;;;; the same shape as the declared-domain tables (a finite domain plus
;;;; a rule over it), which is why the pattern transfers.
;;;;
;;;; WHAT A RULE IS, AND WHAT IT IS NOT. It is NOT a parser of the REC
;;;; and not a derivation of code from prose; the prose is not formal
;;;; and pretending otherwise would be the paraphrase vector the
;;;; judgment-census skill exists to close. It is three things bound
;;;; together and kept honest by a gate:
;;;;
;;;;   1. the sentence, VERBATIM, so it can be mechanically compared
;;;;      with the local REC (tools/spec-rule-conformance.lisp);
;;;;   2. its OPERATIONAL SHAPE as data — domain, selector, tie-break —
;;;;      in the vocabulary the sentence itself uses;
;;;;   3. the FUNCTION the engine actually calls, so the declaration
;;;;      describes the live path rather than a parallel model of it.
;;;;
;;;; (3) is the part that stops this becoming documentation. The
;;;; declaration names the same symbol `cast-value` invokes. WHAT THE
;;;; GUARD ACTUALLY CHECKS IS EXISTENCE, NOT LINKAGE: a renamed-away
;;;; symbol fails (fboundp, or the reader — see below), but a function
;;;; the engine has QUIETLY STOPPED CALLING passes while its defun
;;;; survives as dead code. That is the measured shape of
;;;; task_6b5348c2 (env-implicit-timezone: defined, exported, zero
;;;; callers), and a textual occurrence count cannot close it — the
;;;; export line is an occurrence. The honest closure is cg:callers
;;;; per rule, chipped (task_f77564c7 [observed =0668b10]) rather than
;;;; half-built here.
;;;;
;;;; HOW A DANGLING :IMPLEMENTED-BY IS ACTUALLY CAUGHT — two layers,
;;;; measured 2026-08-28 by breaking each one, because they are not the
;;;; same mechanism and only one of them is the guard's:
;;;;
;;;;   · a symbol that no longer EXISTS (the function was renamed and
;;;;     nothing else refers to the old name) is a READ error at
;;;;     COMPILE-FILE — `Symbol "format-integer-XX" not found in the
;;;;     com.afluentlife.fn package` — so the build aborts and the
;;;;     guard never runs at all. Loud, but it is the reader's catch;
;;;;   · a symbol that still exists but is no longer FBOUND (renamed
;;;;     away while something keeps the name interned, or fmakunbound)
;;;;     reaches the guard, which reports it as a FAIL naming the rule.
;;;;
;;;; Worth writing down because the obvious falsification — point a
;;;; rule at a name that was never defined — tests the FIRST layer and
;;;; produces NO guard output at all, which reads like the check is
;;;; inert when it is the compiler getting there first.
;;;;
;;;; WHAT IT WOULD HAVE BOUGHT, measured rather than claimed. The
;;;; decimal cast was implemented by stringifying the value and parsing
;;;; the result, and answered 6172839 for `xs:decimal(xs:double("1234567.8"))`
;;;; (3c72548). Written as the rule below — argmin over the representable
;;;; decimals — the answer falls out of ONE fact about this engine
;;;; (its decimal is an unbounded rational, so SV is itself in the
;;;; domain and the minimiser is SV), and a stringify-and-parse
;;;; implementation is visibly not that. The rule does not prove the
;;;; code correct; it makes the distance between sentence and code
;;;; short enough to see.

(in-package #:cl-xml-vocabularies/eval)

(defstruct (spec-rule (:constructor %make-spec-rule))
  "One normative sentence, its operational shape, and the function that
   implements it.

   ID is a keyword naming the section. SPEC selects the document
   (:FO30, :FO20, :XSLT30, :XSLT20) — the four `spec-prose` carries;
   a rule citing anything else cannot be checked and is refused.
   QUOTES is a LIST of verbatim fragments, each of which must appear in
   that document with whitespace collapsed. SHAPE is the sentence's
   operational content as data. IMPLEMENTED-BY is the symbol the engine
   calls."
  id spec section quotes shape implemented-by notes
  ;; The CHOICE half, for F&O appendix D's implementation-defined
  ;; features. OPTIONS is the set the spec leaves open; OURS is the
  ;; element of it this engine picked; ENTAILS is what follows, as
  ;; terms a guard can discharge.
  options ours entails iff-table law
  ;; The ORDERED-PIPELINE half. STAGES is the sentence's own numbered
  ;; list, in order, each with what it delegates to and whether the
  ;; spec says it may raise. Structural documentation: everything
  ;; CHECKABLE about a pipeline lives in ENTAILS, so that this slot
  ;; cannot quietly become a claim nothing tests.
  stages)

(defparameter *spec-rules* (make-hash-table :test #'eq)
  "ID -> SPEC-RULE. Began as a one-rule pilot; now carries five shapes
   and all of F&O appendix D. Still NOT a conversion of the codebase's
   spec claims — the hundreds of docstring quotes remain unchecked, and
   nothing here says otherwise.")

(defun register-spec-rule (rule)
  (setf (gethash (spec-rule-id rule) *spec-rules*) rule))

(defmacro define-spec-rule (id &key spec section quotes shape
                                    implemented-by notes
                                    options ours entails stages iff-table law)
  "Declare a normative sentence as data.

   QUOTES are written across source lines for readability and compared
   with whitespace collapsed, exactly as `spec-prose:stripped-text`
   renders the document — so a quote may be re-indented freely and may
   NOT be paraphrased. That asymmetry is the point.

   A quote may also be a (FRAGMENT TEXT) pair: TEXT is then checked
   inside the text FRAGMENT resolves to in the tracked document (through
   tools/spec-queries.lisp's `pointer`), not anywhere in the document —
   the fragment-scoped rung, since a sentence from the wrong section
   cannot certify the right code. Without spec-queries loaded the pair
   is reported unchecked, never passed."
  `(register-spec-rule
    (%make-spec-rule :id ,id :spec ,spec :section ,section
                     :quotes (list ,@quotes) :shape ',shape
                     :implemented-by ',implemented-by :notes ,notes
                     :options ',options :ours ',ours :entails ',entails
                     :stages ',stages :iff-table ',iff-table :law ',law)))

;;; ===================================================================
;;; The pilot rule
;;; ===================================================================

(define-spec-rule :fo30-18.1.2.3-float-to-decimal
  :spec :fo30
  :section "18.1.2.3 Casting to xs:decimal"
  :quotes ("TV is the xs:decimal value, within the set of xs:decimal
            values that the implementation is capable of representing,
            that is numerically closest to SV"
           "If two values are equally close, then the one that is
            closest to zero is chosen")
  ;; The sentence's own vocabulary, as data. Read it beside the quote:
  ;; "within the set of X that the implementation is capable of
  ;; representing" -> :domain; "numerically closest to SV" -> :minimise
  ;; the absolute difference; "equally close ... closest to zero" ->
  ;; :tie-break on absolute magnitude.
  :shape (:select
          :domain    (:representable :xs-decimal)
          :minimise  (:abs-difference :candidate :sv)
          :tie-break (:minimise (:abs :candidate)))
  ;; The witness is the census's own defect value. Three implementations
  ;; separate on it: argmin-exactness answers the double's full expansion
  ;; (below, measured); stringify-and-parse answers "1234567.8" (the
  ;; canonical string is not the value); the pre-3c72548 rationalize bug
  ;; answered "6172839". The 0.5 control pins that a clean power of two
  ;; stays short — an engine printing every decimal at full width would
  ;; pass the first row for the wrong reason and fail here.
  :entails ((:evaluates "string(xs:decimal(xs:double('1234567.8')))"
                        "1234567.80000000004656612873077392578125")
            (:evaluates "string(xs:decimal(xs:double('0.5')))" "0.5"))
  :implemented-by float-to-exact-decimal
  :notes
  "THE DOMAIN IS THE WHOLE ARGUMENT, and it is a fact about this engine
   rather than about the spec: xs:decimal here is an unbounded CL
   rational, so (:representable :xs-decimal) contains every value with
   a finite decimal expansion. Every float's value is m/2^k and
   1/2 = 0.5 exactly, so SV always has one — SV is therefore IN the
   domain, the minimiser of |candidate - SV| is SV itself, and the
   tie-break never fires because the minimum is unique at distance 0.

   So the rule degenerates to exactness FOR THIS IMPLEMENTATION. An
   engine whose decimal had XSD's minimum 18 digits would read the same
   declaration and get rounding, which is what the clause is for. That
   is why the domain is written as a term rather than folded away: the
   sentence is the same, the answer is not.

   CONTRAST F&O §19.1.2.4 @contrast-not-this-rule, which this rule is NOT. That sentence says only
   `TV is SV with the fractional part discarded` — no domain, no
   metric, nothing to select: SV's integer part is one integer. Until
   2026-10-28 the integer cast read that silence as leaving the
   representative open above 2^63 and took the shortest round-trip name,
   as SaxonC did (02aa07ad); David reversed it on the QT4 corpus's
   evidence (internal record of 2026-10-28), so both casts now read the same exact rational
   and xs:integer(D) = xs:integer(xs:decimal(D)). The two sentences
   still differ in kind, one a selection and one not; they no longer
   differ in answer.")

;;; ===================================================================
;;; F&O appendix D — the implementation-defined CHOICES
;;; ===================================================================
;;;
;;; WHY THIS AND NOT MORE SELECTION RULES. F&O §19.1.2.3's @argmin-shape argmin shape is
;;; rare: counted over F&O 3.0's 682,024 characters of prose, "within
;;; the set of" occurs 3 times, "numerically closest" 2, "equally
;;; close" 2. Building out from that one instance would be a framework
;;; serving five cases. `implementation-defined` occurs 133 times, and
;;; F&O ENUMERATES them — appendix D, "Checklist of implementation-
;;; defined features", 52 entries across 30 sections, each closing with
;;; a `(See …)` back-reference. Every entry is a decision this engine
;;; has made, and until now made silently.
;;;
;;; A CHOICE IS AN ALGEBRAIC TERM, NOT A CHECKLIST BOX, and that is the
;;; whole reason this is worth the file. The spec supplies an OPTION
;;; SET; the engine picks an element; and CONSEQUENCES FOLLOW that a
;;; guard can discharge without asking anyone's opinion. Declaring
;;; `:ours :unbounded` for decimal precision ENTAILS that FOCA0006 is
;;; never raised — so if a raise site for it ever appears, the
;;; contradiction is mechanical and the guard names it. That is the
;;; same move as the declared-domain tables' leak/starvation
;;; obligations: derive, then check, rather than describe.
;;;
;;; THE ARC THAT PAID FOR THIS. Four of the entries below were live
;;; costs in August 2026, every one from a choice nobody had written
;;; down:
;;;
;;;   - The cast-error-code census scored K4 (float underflow ->
;;;     FOAR0002) as a DEFECT across two cells, because F&O §4.2's
;;;     underflow OPTIONS had not been read. Returning a value is
;;;     explicitly permitted.
;;;   - FOCA0001 / FOCA0003 are unowed here PRECISELY because the
;;;     "implementation-defined limits on numeric values" they hinge on
;;;     do not exist in this engine — established by probing SaxonC,
;;;     and recorded only as a comment nothing checked.
;;;   - FOCA0006 likewise: rounding-versus-error is the implementation's
;;;     choice, and ours makes the question moot.
;;;   - F&O §19.1.2.3's @capable-of-representing own "capable of representing" is one of the 133, and
;;;     the entire decimal-cast answer turned on it (3c72548).
;;;
;;; COVERAGE IS PARTIAL AND DELIBERATELY SO: the numeric and cast
;;; cluster (appendix entries 2, 8, 9/10, 11, 14, 27, 47, 48, 49),
;;; chosen because their consequences are already known to be live.
;;; The remaining entries — collations, format-integer, the picture
;;; string, fn:doc and friends — are real and undeclared. Nothing here
;;; claims otherwise.

(define-spec-rule :fo30-D-xsd-version
  :spec :fo30
  :section "Conformance / fn:number (appendix D entries 2, 14) [appendix XPath entry 9] [appendix E entries 2, 15] [appendix XQuery entry 19]"
  :quotes ("It is · implementation-defined · whether the type system is
            based on XML Schema 1.0 or XML Schema 1.1"
           "XSD 1.1 allows the string +INF as a representation of
            positive infinity; XSD 1.0 does not")
  :options (:xsd-1.0 :xsd-1.1)
  :ours :xsd-1.1
  ;; The entailment F&O states IN THE SAME BREATH, which is what makes
  ;; this pair worth declaring together: the version choice is abstract,
  ;; `+INF` is the observable it produces.
  :entails ((:evaluates "string(xs:double('+INF'))" "INF")
            ;; XPath 3.1's appendix names the SAME choice and states its
            ;; consequence in the same breath: an XSD 1.0 processor "is
            ;; not required to support the use of the xs:dateTimeStamp
            ;; constructor". We answer 1.1, so we ARE required to.
            (:evaluates "string(xs:dateTimeStamp('2020-01-01T00:00:00Z'))"
                        "2020-01-01T00:00:00Z")
            (:evaluates "xs:dateTimeStamp('2020-01-01T00:00:00')" "ERR:FORG0001")
            (:evaluates "'2020-01-01T00:00:00Z' castable as xs:dateTimeStamp" "true"))
  :implemented-by validate-xs-builtin-or-error
  :notes
  "Chosen 1.1, and the choice is load-bearing well beyond +INF: the QT3
   driver skips every case whose xsd-version dependency names another
   version, and test/lexical-census-miner.lisp holds the same constant
   for the same reason. Two files already agree about this; the third
   place it was true was nowhere a guard could see.

   WHAT THE XPATH 3.1 SWEEP FOUND HERE (2026-08-29). That appendix asks
   the same question and attaches a consequence: only an XSD 1.0
   processor is excused from `xs:dateTimeStamp`. This engine declares
   1.1 — so the excuse did not apply, and the constructor was BROKEN in
   two independent ways. It had no arm in APPLY-XS-CONSTRUCTOR, so it
   fell through to the numeric default and answered NaN for a perfectly
   valid timestamp; and once given an arm, the name was missing from
   the validity table, so an INVALID value answered the empty sequence
   where every sibling raises FORG0001. Both fixed, both entailed above.

   *A recorded choice is what turns a second specification\'s question
   into a defect report.* No new prose was needed — the sweep only had
   to ask what our own declared 1.1 already obliged us to do.")

(define-spec-rule :fo30-D-decimal-precision
  :spec :fo30
  :section "Arithmetic operators on numeric values (appendix D entries 9, 10)"
  :quotes ("For xs:decimal values the number of digits of precision
            returned by the numeric operators is · implementation-defined ·")
  :options (:bounded-digits :unbounded)
  :ours :bounded-digits
  :entails ((:code-owed "FOCA0006")
            (:evaluates "string(xs:decimal('1.00000000000000000000000000001'))"
                        "1.00000000000000000000000000001"))
  :implemented-by cl-xml-vocabularies/xnum:check-numeral-digits
  :notes
  "xs:decimal is a CL rational with a scale, bounded since 2026-12-15 by
   the numeric digit cap (XNUM:*NUMERIC-DIGIT-LIMIT*, 100,000 digits in
   the integer part and in the fraction, raisable by the host). Until then
   :UNBOUNDED, and the cap was added because an unbounded numeral is read
   in quadratic time. The 29-significant-digit round trip in the
   entailment still separates this bound from XSD's minimally-conforming
   18.")

(define-spec-rule :fo30-D-decimal-rounding-or-error
  :spec :fo30
  :section "Casting from xs:string and xs:untypedAtomic (appendix D entry 49) [appendix E entry 65]"
  :quotes ("the implementation may round to the nearest representable
            value or may raise a dynamic error"
           "The choice of rounding algorithm and the choice between
            rounding and error behavior and is · implementation-defined ·")
  :options (:round :raise-foca0006)
  :ours :raise-foca0006
  :entails ((:code-owed "FOCA0006"))
  :implemented-by cl-xml-vocabularies/xnum:check-numeral-digits
  :notes
  "RAISE, since the numeric digit cap (2026-12-15): a string whose
   fraction has more digits than XNUM:*NUMERIC-DIGIT-LIMIT* is refused
   with FOCA0006 before it is read. Rounding it instead would still read
   every digit, which is the cost the cap exists to refuse. Until then
   this entry answered :NEITHER-ARISES — both options are conditioned on
   a value that 'cannot be represented accurately with the number of
   decimal digits available', and an unbounded precision had none.

   Note this entails the same obligation as
   :FO30-D-DECIMAL-PRECISION. Two independent choices discharging one
   obligation is a CONSISTENCY CHECK, not redundancy — if a future
   change bounds the precision and forgets this entry, the two
   declarations contradict and the FOCA0006 obligation is left
   undischarged by one of them.

   (F&O's own sentence contains 'and is', a typo in the REC. It is
   quoted as written, because a quote that tidies its source is a
   paraphrase.)")

(define-spec-rule :fo30-D-decimal-magnitude-limit
  :spec :fo30
  :section "18.1.2.3 Casting to xs:decimal (appendix D entry 47) [appendix E entries 11, 63] [appendix XQuery entry 17]"
  :quotes ("If SV is too large to be accommodated as an xs:decimal ,
            (see [XML Schema Part 2: Datatypes Second Edition] for
            · implementation-defined · limits on numeric values) a
            dynamic error is raised")
  :options (:has-limit :no-limit)
  :ours :has-limit
  :entails ((:code-owed "FOCA0001")
            (:evaluates "string(xs:decimal(xs:double('1e30')))"
                        "1000000000000000019884624838656"))
  :implemented-by cl-xml-vocabularies/xnum:check-numeral-digits
  :notes
  "The limit is the numeric digit cap (XNUM:*NUMERIC-DIGIT-LIMIT*,
   100,000 integer digits by default, since 2026-12-15): a string past it
   is FOCA0001 at the cast door. No finite xs:double reaches it (the
   largest has 309 integer digits). SaxonC answers FOCA0002 rather than FOCA0001 for
   `xs:decimal(xs:double('1e400'))`, because 1e400 is already INF as a
   double and never reaches the magnitude test — which is how this was
   established without a limit to compare against.")

(define-spec-rule :fo30-D-integer-magnitude-limit
  :spec :fo30
  :section "18.1.2.4 Casting to xs:integer (appendix D entry 48) [appendix E entry 64]"
  :quotes ("If SV is too large to be accommodated as an integer, (see
            [XML Schema Part 2: Datatypes Second Edition] for
            · implementation-defined · limits on numeric values) a
            dynamic error is raised")
  :options (:has-limit :no-limit)
  :ours :has-limit
  :entails ((:code-owed "FOCA0003")
            (:evaluates "string(xs:integer(xs:double('1e30')))"
                        "1000000000000000019884624838656"))
  :implemented-by refuse-cast-past-digit-limit
  :notes
  "xs:integer is a CL bignum, limited since 2026-12-15 by the numeric
   digit cap (XNUM:*NUMERIC-DIGIT-LIMIT*, 100,000 digits by default): a
   numeral past it cast to the integer family is FOCA0003
   (REFUSE-CAST-PAST-DIGIT-LIMIT). The entailed value is the double's EXACT
   expansion (David, 2026-10-28, internal record of 2026-10-28; the shortest round-trip
   representative 10^30 until then) — which integer is F&O §19.1.2.4's @separate-silence separate
   question, not this choice, and the two are kept apart deliberately:
   this entry says only that no limit is exceeded.")

(define-spec-rule :fo30-D-integer-overflow-mechanism
  :spec :fo30
  :section "Arithmetic operators on numeric values (appendix D entry 8) [appendix E entry 10]"
  :quotes ("They · may · provide an · implementation-defined · mechanism
            that allows users to choose between raising an error and
            returning a result that is modulo the largest representable
            integer value")
  :options (:offer-modulo-mechanism :no-mechanism)
  :ours :no-mechanism
  :entails ((:code-owed "FOAR0002")
            (:evaluates "string(xs:integer('9999999999999999999999') + 1)"
                        "10000000000000000000000"))
  :implemented-by cl-xml-vocabularies/xnum:within-digit-limit
  :notes
  "The sentence is conditioned on 'implementations that support limited-
   precision integer operations'. Since 2026-12-15 this one does — at
   XNUM:*NUMERIC-DIGIT-LIMIT* digits, 100,000 by default — and it takes
   the option the same paragraph gives first, `They may choose to always
   raise a dynamic error [err:FOAR0002]', offering no modulo mechanism.
   The entailment shows that the limit is far away: an addition carries
   past 10^22 rather than wrapping or erroring.")

(define-spec-rule :fo30-D-ieee-exceptions-return-nan
  :spec :fo30
  :section "Arithmetic operators on numeric values (appendix D entry 11) [appendix E entry 12]"
  :quotes ("These IEEE exceptions do not cause a dynamic error at the
            application level; rather they result in the relevant
            function or operator returning NaN"
           "The underlying IEEE exception may be notified to the
            application or to the user by some · implementation-defined ·
            warning condition")
  :options (:warn :silent)
  :ours :silent
  :entails ((:evaluates "string(math:sqrt(-1))" "NaN")
            (:evaluates "string(math:log(0))" "-INF")
            (:evaluates "string(math:sqrt(4))" "2"))
  :implemented-by nil
  :notes
  "The choice is only about WARNING, and the observable behaviour is
   fixed by the spec: NaN, no dynamic error. `sqrt(4)` is the control —
   an entailment that only ever asserts NaN would pass on an engine
   whose sqrt was broken in every direction.

   :IMPLEMENTED-BY IS NIL, AND THAT IS A FINDING RATHER THAN AN
   OMISSION. There is no single site that decides this: math:sqrt and
   friends are dispatched through the function tables, and 'we do not
   raise a warning' is the ABSENCE of code rather than any particular
   line of it. A choice whose implementation is a non-event has nowhere
   to point, which is worth being able to SAY — the guard reports it as
   UNLOCATED and counts it apart from a rule whose named function has
   been renamed away, because those two want different responses.")

(define-spec-rule :fo30-D-year-limits
  :spec :fo30
  :section "Limits and precision (appendix D entries 27, 28) [appendix E entry 34]"
  :quotes ("conforming processors · may · set larger
            · implementation-defined · limits on the maximum number of
            digits they support"
           "Processors · may · also choose to support the year 0000 and
            years with negative values")
  :options (:minimal-4-digit-positive-years :extended)
  :ours :extended
  :entails ((:code-owed "FODT0001")
            (:evaluates "string(xs:date('-0012-12-03'))" "-0012-12-03")
            (:evaluates "string(xs:date('0000-01-01'))" "0000-01-01"))
  :implemented-by cast-implementation-limit
  :notes
  "The ONLY entry here that entails a code is OWED rather than unowed,
   and that asymmetry is the point of having both terms. Choosing
   :EXTENDED means the engine has a declared magnitude
   (+MAX-YEAR-MAGNITUDE+, 2147483647) and therefore something to
   exceed — so FODT0001 must have a raise site. An engine choosing
   :MINIMAL-4-DIGIT-POSITIVE-YEARS would entail the opposite.")

;;; ===================================================================
;;; F&O §19.3.4 — an ORDERED PIPELINE, the shape that did not fit
;;; ===================================================================
;;;
;;; The appendix D pass handled CHOICES (an option set, a selection,
;;; consequences). This is the pattern deliberately picked because it
;;; does NOT fit that mould: a sentence whose whole content is SEQUENCE.
;;;
;;; WHY THIS ONE. Getting its order wrong cost the cast-error-code
;;; census 72 of 84 cells. The repair for FOCA0002 was first written at
;;; the value-space raise site — which is stage 3's territory — and only
;;; 12 cells moved, because stage 3's facet validator was already
;;; refusing `:NAN` as violating xs:positiveInteger's :MIN-INCLUSIVE
;;; before stage 2 could speak. Nothing in the engine was WRONG in
;;; isolation; the stages ran 1-3-2. An algebra with no term for
;;; sequencing cannot express that defect, let alone catch it.
;;;
;;; HOW ORDER IS OBSERVED, which is the whole problem. A pipeline's
;;; order is invisible while at most one stage objects. It becomes
;;; observable exactly where TWO stages would both refuse the same value
;;; with DIFFERENT codes — then the surfacing code names the earlier
;;; stage. That is the discriminator.
;;;
;;; AND A DISCRIMINATOR ALONE IS NOT ENOUGH, which is why
;;; :STAGE-ORDER takes a mandatory CONTROL. If stage 3 could never
;;; raise at all, the discriminator would still yield stage 2's code and
;;; the entailment would pass — for the wrong reason, proving nothing
;;; about order. The control is a value stage 2 ACCEPTS and stage 3
;;; REFUSES, demonstrating the losing branch is live. The census skill
;;; calls this designing the oracle's blind side; here it is structural,
;;; because the term cannot be written without it.

(define-spec-rule :fo30-18.3.4-across-hierarchy
  :spec :fo30
  :section "18.3.4 Casting across the type hierarchy"
  :quotes ("Casting across the type hierarchy is logically equivalent to
            three separate steps performed in order"
           "Errors can occur in either of the latter two steps"
           "Cast the value to the primitive type of TT , as described in
            18.1 Casting from primitive types to primitive types"
           "Cast the value down to the TT , as described in 18.3.3
            Casting within a branch of the type hierarchy")
  :stages ((1 :does "cast SV up to the primitive type of the SOURCE"
              :delegates-to "18.3.2 Casting from derived types to parent types"
              :may-raise :per-summary-no :per-list-yes)
           (2 :does "cast to the primitive type of TT"
              :delegates-to "18.1 Casting from primitive types to primitive types"
              :may-raise t)
           (3 :does "cast the value down to TT"
              :delegates-to "18.3.3 Casting within a branch of the type hierarchy"
              :may-raise t))
  :entails ((:section-exists "18.3.2 Casting from derived types to parent types")
            (:section-exists "18.1 Casting from primitive types to primitive types")
            (:section-exists "18.3.3 Casting within a branch of the type hierarchy")
            ;; Stage 2 before stage 3, three ways. Each pair is
            ;; (discriminator -> earlier code, control -> later code):
            ;; the discriminator is refused by BOTH stages, the control
            ;; only by the later one.
            (:stage-order "xs:positiveInteger(xs:double('NaN'))"  "ERR:FOCA0002"
                          "xs:positiveInteger(xs:double('-5'))"   "ERR:FORG0001")
            (:stage-order "xs:byte(xs:double('INF'))"             "ERR:FOCA0002"
                          "xs:byte(xs:double('300'))"             "ERR:FORG0001")
            (:stage-order "xs:unsignedByte(xs:double('-INF'))"    "ERR:FOCA0002"
                          "xs:unsignedByte(xs:double('-1'))"      "ERR:FORG0001")
            ;; And neither stage refuses a value both accept — without
            ;; this the pair above is satisfied by an engine that
            ;; refuses everything.
            (:evaluates "string(xs:positiveInteger(xs:double('7')))" "7"))
  :implemented-by cast-value
  :notes
  "THE REC CONTRADICTS ITSELF HERE, and writing the pipeline down is
   what made it visible. The summary sentence says `Errors can occur in
   either of the latter two steps` — i.e. NOT in step 1. But the
   markup is unambiguous: three `<li>` steps in an `<ol>`, and the
   pattern-facet check that `raise[s] a dynamic error [err:FORG0001]`
   is a NESTED `<ol>` inside step 1's `<li>`, not a fourth step. So
   step 1 can raise, and the summary says it cannot.

   Recorded as :MAY-RAISE :PER-SUMMARY-NO :PER-LIST-YES rather than
   resolved, because both readings are in the document and choosing one
   silently is how a paraphrase starts. It does not affect this engine:
   the pattern-facet sub-item applies only to xs:string and
   xs:untypedAtomic sources, and the stage-order entailments here all
   use numeric sources, where step 1 is a no-op.

   WHAT THE ENTAILMENTS ACTUALLY PROVE. Stage 2 runs before stage 3.
   If the order were reversed, each discriminator would surface
   FORG0001 (stage 3's facet refusal) instead of FOCA0002 — which is
   precisely what this engine did until eaf2fbd/88bc29b, on 72 of the
   census's 84 cells. Three derived types rather than one because the
   facets differ (:MIN-INCLUSIVE for positiveInteger, :MAX-INCLUSIVE
   for byte, sign for unsignedByte) and a single type would leave the
   rule resting on one validator's behaviour.

   STAGE 1 IS NOT PROBED and that is a gap, stated rather than papered
   over: F&O §19.3.2 says casting up to a parent type `is always
   successful`, so there is no value for which stage 1 alone objects,
   and no discriminator can be built for the 1-before-2 edge by this
   method. Its order is unobserved here.")

;;; ===================================================================
;;; A BICONDITIONAL — the fourth shape, and partiality is its failure
;;; ===================================================================
;;;
;;; SELECTION (18.1.2.3) is an argmin over a domain. CHOICE (appendix D)
;;; is a pick from an option set plus what follows. SEQUENCE (18.3.4)
;;; needed disagreement as an observable. A biconditional needs
;;; something none of those did: COMPLETENESS.
;;;
;;; `P if and only if Q` is two implications, and checking one of them
;;; is worse than checking neither, because it looks like a result. The
;;; memory records this as the one-sided oracle: *the direction the
;;; oracle cannot see is the direction in which a defect is rewarded.*
;;; Here it is concrete — witness only the rows where P and Q AGREE and
;;; an engine that accepts everything passes; witness only the rows
;;; where they DISAGREE and an engine that refuses everything passes.
;;;
;;; So the term is a TRUTH TABLE, discharge REFUSES a partial one, and
;;; the expected outcome per cell is DERIVED (valid iff P <-> Q) rather
;;; than written — the census skill's rule that a hand-written
;;; expectation encodes the author's model, which is what was wrong the
;;; two times it went wrong.

(define-spec-rule :fo30-8.1-duration-t-designator
  :spec :fo30
  :section "8.1 Two totally ordered subtypes of duration — lexical representation"
  :quotes ("The designator 'T' · must · be absent if and only if all of
            the time items are absent")
  :iff-table
  (:subject "xs:duration"
   :left  "the T designator is present"
   :right "some time item (H, M-as-minutes, S) is present"
   ;; (lexical LEFT RIGHT). Validity is DERIVED as (LEFT <-> RIGHT),
   ;; never written per row.
   :cells (("P1D"     nil nil)   ; date items only
           ("P1Y2M"   nil nil)   ; M here is MONTHS
           ("P1M"     nil nil)   ; ...and alone, still months
           ("PT1H"    t   t)
           ("PT1M"    t   t)     ; M here is MINUTES — the pair with P1M
           ("PT0.5S"  t   t)
           ("P1DT2H"  t   t)
           ("P1DT"    t   nil)   ; T with nothing after it
           ("PT"      t   nil)
           ("P1H"     nil t)     ; time item with no T
           ("P1S"     nil t)))
  :entails ((:iff-complete))
  :implemented-by cl-xml-vocabularies/datetime:parse-duration
  :notes
  "THE P1M / PT1M PAIR IS THE WHOLE REASON THE RULE EXISTS. `M` is
   ambiguous — months before the T, minutes after it — so the
   designator is not decoration and `P1M` and `PT1M` are different
   durations, not spellings of one. Both are VALID and they sit in
   different quadrants of the table, which is why the pair is worth
   more than either row alone.

   ALL FOUR QUADRANTS ARE POPULATED, and the guard refuses the rule if
   they are not. That is the fourth shape's distinguishing check: a
   biconditional witnessed only where its two sides AGREE is satisfied
   by an engine that accepts everything, and one witnessed only where
   they DISAGREE is satisfied by an engine that accepts nothing.
   Neither partial table is a weaker result than the full one — each is
   NO result, while reading like one.

   Note the quote keeps F&O's own `· must ·` interpunct markers, which
   is how the RFC-2119 emphasis survives `spec-prose`'s tag stripping.
   Tidying them out would make the quote unfindable, which is the
   verbatim rule doing its job.")

;;; ===================================================================
;;; LAWS — the fifth shape: an equation between expression FORMS
;;; ===================================================================
;;;
;;; The four before this all constrain a single evaluation: what value
;;; comes out (SELECTION), which option is taken (CHOICE), which of two
;;; refusals surfaces (SEQUENCE), whether a form is admitted
;;; (BICONDITIONAL). A law constrains a RELATION BETWEEN TWO
;;; EVALUATIONS, universally quantified, and F&O states several
;;; outright:
;;;
;;;     The function call op:numeric-greater-than($A, $B) is defined to
;;;     return the same result as op:numeric-less-than($B, $A)
;;;
;;; — repeated verbatim for boolean, yearMonthDuration, dayTimeDuration,
;;; dateTime, date and time. One sentence, seven types.
;;;
;;; WHAT A LAW NEEDS THAT A TABLE DID NOT: A DECLARED RANGE. You cannot
;;; check a universal by enumeration, so a law is witnessed — and a
;;; witness set can satisfy an equation for the wrong reason. Feed the
;;; swap law nothing but NaN pairs and both sides are false everywhere:
;;; the equation "holds", and would hold just as well between two
;;; functions that always return false.
;;;
;;; So the author declares the law's RANGE and the guard checks the
;;; observed results EXACTLY match it — no more, no less:
;;;
;;;   :range (:true :false)  demands both outcomes be witnessed, so a
;;;                          set that only ever produces false is
;;;                          refused as vacuous;
;;;   :range (:false)        demands false AND FORBIDS true, which
;;;                          turns the range into a SCOPE check: a
;;;                          witness that does not belong to the law
;;;                          fails it.
;;;
;;; That second direction is what the NaN pair below is for, and it is
;;; the sharper half.

(define-spec-rule :fo30-4.3-comparison-swap-law
  :spec :fo30
  :section "4.3.3 op:numeric-greater-than (and its six restatements)"
  :quotes ("The function call op:numeric-greater-than($A, $B) is defined
            to return the same result as op:numeric-less-than($B, $A)"
           "The function call op:boolean-greater-than($A, $B) is defined
            to return the same result as op:boolean-less-than($B, $A)")
  :law (:name "A gt B  ==  B lt A"
        :range (:true :false)
        :pairs (("2 gt 1"                    "1 lt 2")
                ("1 gt 2"                    "2 lt 1")
                ("1 gt 1"                    "1 lt 1")
                ("xs:double('INF') gt 1"     "1 lt xs:double('INF')")
                ("xs:double('NaN') gt 1"     "1 lt xs:double('NaN')")
                ("1 gt xs:double('NaN')"     "xs:double('NaN') lt 1")
                ("xs:double('-0.0') gt xs:double('0.0')"
                 "xs:double('0.0') lt xs:double('-0.0')")
                ("true() gt false()"         "false() lt true()")
                ("'b' gt 'a'"                "'a' lt 'b'")
                ("xs:date('2004-12-26') gt xs:date('2004-12-25')"
                 "xs:date('2004-12-25') lt xs:date('2004-12-26')")
                ("xs:dayTimeDuration('PT2H') gt xs:dayTimeDuration('PT1H')"
                 "xs:dayTimeDuration('PT1H') lt xs:dayTimeDuration('PT2H')")
                ("xs:yearMonthDuration('P2Y') gt xs:yearMonthDuration('P1Y')"
                 "xs:yearMonthDuration('P1Y') lt xs:yearMonthDuration('P2Y')")))
  :entails ((:law-holds))
  :implemented-by xpath-greater-p
  :notes
  "THE NaN AND NEGATIVE-ZERO ROWS ARE THE ONES THAT EARN THEIR PLACE.
   Every ordinary pair is satisfied by any implementation that gets
   ordering roughly right. The swap law breaks where an implementation
   defines one operator as the NEGATION of the other — `gt(A,B) :=
   not(le(A,B))` is the classic — because then `NaN gt 1` becomes TRUE
   while `1 lt NaN` stays false. The law is stated by F&O precisely
   because that shortcut is available and wrong.

   Seven types in one table because the sentence is restated for seven
   and a law witnessed on one type is a law about that type.")

(define-spec-rule :fo30-4.3-nan-absorbs
  :spec :fo30
  :section "4.3 Comparison operators on numeric values"
  :quotes ("Each comparison operator returns a boolean value. If either,
            or both, operands are NaN , false is returned"
           "NaN does not equal itself")
  :law (:name "any comparison with NaN is false"
        :range (:false)
        :pairs (("xs:double('NaN') eq 1"                  "false()")
                ("1 eq xs:double('NaN')"                  "false()")
                ("xs:double('NaN') lt 1"                  "false()")
                ("xs:double('NaN') gt 1"                  "false()")
                ("xs:double('NaN') le 1"                  "false()")
                ("xs:double('NaN') ge 1"                  "false()")
                ("xs:double('NaN') eq xs:double('NaN')"   "false()")
                ("xs:float('NaN') lt xs:float('NaN')"     "false()")))
  :entails ((:law-holds))
  :implemented-by xpath-value-compare
  :notes
  "`:RANGE (:FALSE)` IS DOING TWO JOBS, and the second is the useful
   one. It requires false to be witnessed — trivial here — and it
   FORBIDS true, which makes the range a SCOPE check on the law's own
   membership.

   That matters because `ne` looks like it belongs and does not.
   `A ne B` is `fn:not(A eq B)`, so `NaN ne NaN` is TRUE — measured —
   and adding it to this table would fail the range rather than quietly
   widening the law. F&O's sentence is scoped to the comparison
   operators of F&O §4.3, which are eq / lt / gt; le and ge inherit the
   false because both of their disjuncts are false, and ne inverts it.
   The boundary is declared next door rather than left to be
   rediscovered.")

(define-spec-rule :fo30-4.3-ne-is-the-boundary
  :spec :fo30
  :section "4.3 Comparison operators on numeric values (the ne boundary)"
  :quotes ("NaN does not equal itself")
  :law (:name "ne is not(eq), so it INVERTS the NaN rule"
        :range (:true)
        :pairs (("xs:double('NaN') ne xs:double('NaN')" "true()")
                ("xs:double('NaN') ne 1"                "true()")
                ("1 ne xs:double('NaN')"                "true()")))
  :entails ((:law-holds))
  :implemented-by xpath-value-compare
  :notes
  "The companion to :FO30-4.3-NAN-ABSORBS, and it exists so that the
   exception is ASSERTED rather than merely excluded. A law whose
   boundary is only described in prose is a law whose boundary can move
   without anything noticing; declaring `ne` with `:RANGE (:TRUE)` means
   an engine that 'fixed' NaN handling by making ne false too would
   fail here instead of silently agreeing with the neighbouring rule.

   Two rules, opposite ranges, same operand — the pair pins the split
   that F&O states in one sentence and no single table could hold.")

;;; ===================================================================
;;; The REST of appendix D — the other 44 entries
;;; ===================================================================
;;;
;;; The first pass took 8 entries, chosen because their consequences
;;; were already known live from the cast arc. These are the remainder,
;;; and the sweep changed what the list looks like.
;;;
;;; 52 ENTRIES ARE NOT 52 CHOICES. Appendix D repeats itself — 9/10 and
;;; 27/28 are verbatim duplicates, 1/3/51 are three statements of the
;;; Unicode-version choice, 32 and 33 are identical — and it groups
;;; several degrees of freedom under one decision (six entries hang off
;;; fn:format-integer alone). Written as choices rather than as rows,
;;; the remainder is 20 rules.
;;;
;;; WHERE THE QUOTES CAME FROM. Every fragment below was extracted
;;; PROGRAMMATICALLY from the appendix and checked against the stripped
;;; document before being written into this file, so none of them is a
;;; transcription. Three entries (29, 30, 31) have no self-contained
;;; sentence in appendix D — they are mid-sentence fragments of the
;;; picture-string prose — and their rule says so and quotes entry 34
;;; instead, rather than quietly substituting.
;;;
;;; THREE THINGS THIS SWEEP FOUND THAT THE FIRST PASS DID NOT:
;;;
;;;   1. A CHOICE CAN BE INHERITED RATHER THAN MADE. The Unicode
;;;      version is the host Lisp's; we carry no table. `:OURS` names
;;;      the inheritance and `:IMPLEMENTED-BY` is NIL, because there is
;;;      no site at which anyone decided.
;;;   2. A CHOICE CAN BE UNWITNESSABLE HERE, and saying so beats
;;;      approximating. fn:collection's determinism and
;;;      fn:unparsed-text's encoding heuristics both need fixtures in
;;;      the dynamic context that this guard cannot install, so both
;;;      rules carry NO entailments and say why. An entailment that
;;;      tested something standing nearby would read as coverage.
;;;   3. AN ABSENT FEATURE'S CHOICE IS NOT MADE YET, AND CAN ARM
;;;      ITSELF. fn:parse-xml-fragment does not exist here, so its
;;;      XML-1.0-versus-1.1 choice is open. Its rule asserts the
;;;      function is UNAVAILABLE — so the day it is built, the rule
;;;      goes red and names the decision then owed. Appendix D as a
;;;      build checklist that arms on implementation.

(define-spec-rule :fo30-D-unicode-version
  :spec :fo30
  :section "Conformance / Strings, characters, and codepoints (D 1, 3, 51) [appendix XPath entry 1] [appendix E entries 1, 5, 32, 68] [appendix XQuery entry 1]"
  :quotes ("which version of Unicode is supported")
  :options (:some-unicode-version)
  :ours :whatever-the-host-lisp-provides
  :entails ((:evaluates "string-length('😀')" "1")
            (:evaluates "string-join(for $c in string-to-codepoints('é') return string($c),',')" "233"))
  :implemented-by nil
  :notes
  "INHERITED RATHER THAN CHOSEN, which is the honest description. The
   engine carries no Unicode table; it uses the host Lisp's, so the
   version is SBCL's and moves when SBCL does. The entailments pin the
   two properties that would actually break: an astral character must
   be ONE character (not a surrogate pair, the classic UTF-16 leak),
   and a Latin-1 letter must have its expected codepoint.

   :IMPLEMENTED-BY is NIL because there is no site — inheriting a table
   is the absence of a decision, which the guard reports as UNLOCATED
   rather than as a defect

   Covers appendix D entries 1, 3 and 51, which are three statements of one choice.")

(define-spec-rule :fo30-D-normalization-forms
  :spec :fo30
  :section "fn:normalize-unicode (D 25, 52) [appendix E entries 31, 67]"
  :quotes ("They may also support other normalization forms with ·
             implementation-defined · semantics")
  :options (:nfc-only :nfc-plus-others)
  :ours :nfc-plus-others
  :entails ((:evaluates "fn:normalize-unicode('a')" "a")
            (:evaluates "string-length(fn:normalize-unicode('café','NFD'))" "5")
            (:evaluates "string-length(fn:normalize-unicode('café','NFC'))" "4")
            (:evaluates "fn:normalize-unicode('a','XYZZY')" "ERR:FOCH0003"))
  :implemented-by fn-ns:|normalize-unicode|
  :notes
  "F&O requires NFC and permits the rest. We accept NFC, NFD, NFKC and
   NFKD and REFUSE an unrecognised form rather than passing it through
   — 'may also support other normalization forms with
   implementation-defined semantics' is a licence to accept, not a
   licence to ignore.

   THE FIRST DRAFT'S ENTAILMENTS COULD NOT SEE THE CHOICE: all three
   normalized 'a', which every form maps to itself, so an engine that
   IGNORED its form argument passed identically (the review's measured
   finding, 2026-08-28). The café pair is the discriminator — NFD
   decomposes é to two codepoints, NFC keeps one — and the XYZZY row
   witnesses the refusal, which until the same review was a raw
   uncoded CL error where F&O owes FOCH0003.

   Covers appendix D entries 25 and 52.")

(define-spec-rule :fo30-D-nondeterministic-ordering
  :spec :fo30
  :section "Properties of functions (D 4)"
  :quotes ("produce results in an · implementation-defined · or ·
             implementation-dependent · order")
  :options (:arbitrary-order :stable-order)
  :ours :stable-order
  :entails ((:evaluates "string-join(for $x in fn:distinct-values((3,1,2,2,1)) return string($x),',')" "3,1,2")
            (:evaluates "string-join(for $x in fn:unordered((3,1,2)) return string($x),',')" "3,1,2"))
  :implemented-by fn-ns:|distinct-values|
  :notes
  "F&O permits these to return results in any order and says repeated
   calls need not agree. We give input order and are stable — a
   STRONGER promise than required, declared as such because a caller
   relying on it relies on our choice and not on the spec, and an
   optimisation that reordered distinct-values would be conformant
   while breaking them

   Covers appendix D entry 4.")

(define-spec-rule :fo30-D-determinism-is-still-required
  :spec :fo30
  :section "Properties of functions (D 5) [appendix E entries 6, 7]"
  :quotes ("this does not by itself remove the requirement that the
             results should be deterministic")
  :options (:deterministic)
  :ours :deterministic
  :entails ((:evaluates "deep-equal(fn:distinct-values((3,1,2,2,1)), fn:distinct-values((3,1,2,2,1)))" "true")
            (:evaluates "deep-equal(fn:unordered((3,1,2)), fn:unordered((3,1,2)))" "true"))
  :implemented-by nil
  :notes
  "NOT A CHOICE AT ALL, and it sits in appendix D to say so: whatever an
   implementation picks elsewhere, repeated calls with the same
   arguments must still agree. Declared with a single option because
   the option set genuinely has one member — the alternative is
   non-conformance, not a different engine.

   DEEP-EQUAL, NOT `=`, and the difference is the whole entailment: the
   first draft wrote `distinct-values(x) = distinct-values(x)`, and `=`
   is the general comparison — existential, order-blind, TRUE between
   (3,1,2) and (2,1,3) (measured). Both original rows passed under
   arbitrary reordering, i.e. they witnessed nothing. deep-equal
   demands pairwise agreement in order, which is the strongest same-
   arguments-same-results observable a single expression can hold.

   Covers appendix D entry 5.")

(define-spec-rule :fo30-D-trace-destination
  :spec :fo30
  :section "fn:trace (D 7) [appendix E entry 9]"
  :quotes ("The destination of the trace output is ·
             implementation-defined ·")
  :options (:standard-output :log :discard :other)
  :ours :standard-output
  :entails ((:evaluates "fn:trace(1,'lbl')" "1"))
  :implemented-by fn-ns:|trace|
  :notes
  "The destination is ours; the RETURN VALUE is not. That is the
   entailment — a trace that consumed or altered its argument would be
   wrong however it logged

   Covers appendix D entry 7.")

(define-spec-rule :fo30-D-nan-quiet-vs-signaling
  :spec :fo30
  :section "Arithmetic operators on numeric values (D 12) [appendix E entry 13]"
  :quotes ("This does not prevent the implementation distinguishing
             them internally")
  :options (:distinguish-internally :single-nan)
  :ours :single-nan
  :entails ((:evaluates "xs:double('NaN') eq xs:double('NaN')" "false")
            (:evaluates "count(fn:distinct-values((xs:double('NaN'),xs:double('NaN'))))" "1"))
  :implemented-by nil
  :notes
  "XDM has one NaN, and F&O permits an implementation to distinguish
   quiet from signaling internally so long as nothing observable
   changes. We do not. The distinct-values row is the sharper of the
   two: it forces the two NaNs to be ONE value even though `eq` says
   they are not equal, which is exactly the corner where an internal
   distinction would leak

   Covers appendix D entry 12.")

(define-spec-rule :fo30-D-integer-divide-algorithm
  :spec :fo30
  :section "op:numeric-integer-divide (D 13) [appendix E entry 14]"
  :quotes ("The implementation may adopt a different algorithm
             provided that it is equivalent")
  :options (:as-formulated :equivalent-algorithm)
  :ours :equivalent-algorithm
  :entails ((:evaluates "10 idiv 3" "3")
            (:evaluates "-3 idiv 2" "-1")
            (:evaluates "3 idiv -2" "-1"))
  :implemented-by eval-idiv
  :notes
  "F&O licenses a different algorithm where implementation-defined
   behaviour does not affect the outcome. We use CL's TRUNCATE, which
   is not the spec's formulation and agrees with it. The two negative
   rows are why the entailment earns its place: idiv truncates toward
   ZERO, so -3 idiv 2 is -1 and not -2, and an implementation reaching
   for FLOOR would satisfy the positive case only

   Covers appendix D entry 13.")
(define-spec-rule :fo30-D-format-integer-sequences
  :spec :fo30
  :section "fn:format-integer (D 15-20) [appendix E entries 16, 17, 18, 19, 20, 21]"
  :quotes ("It is · implementation-defined · which numbering
             sequences, additional to those listed
             above, are supported"
           "The set of languages for which numbering is supported is
             · implementation-defined ·")
  :options (:decimal-only :plus-alphabetic-and-roman)
  :ours :plus-alphabetic-and-roman
  :entails ((:evaluates "fn:format-integer(123,'1')" "123")
            (:evaluates "fn:format-integer(4,'i')" "iv")
            (:evaluates "fn:format-integer(4,'I')" "IV")
            (:evaluates "fn:format-integer(4,'a')" "d")
            (:evaluates "fn:format-integer(4,'A')" "D"))
  :implemented-by fn-ns:|format-integer|
  :notes
  "Six appendix D entries hang off this one function — which sequences,
   what bounds, which languages, the a/t default, which combinations
   are supported, and the letter-sequence disambiguation. We support
   decimal, roman and alphabetic in both cases; the language set is
   English only.

   SIX ENTRIES, ONE RULE, and that is a judgement worth flagging. They
   are separate degrees of freedom and could be six declarations; they
   are one here because ONE decision was made — take the common
   sequences, add no languages — and splitting a single decision into
   six rows would suggest six were considered

   Covers appendix D entries 15, 16, 17, 18, 19 and 20.")

(define-spec-rule :fo30-D-unnamed-decimal-format
  :spec :fo30
  :section "Defining a decimal format (D 21) [appendix E entry 22]"
  :quotes ("There is always an unnamed decimal format available, but
             its contents are · implementation-defined ·")
  :options (:contents-are-implementation-defined)
  :ours :xsl-defaults
  :entails ((:evaluates "fn:format-number(1234.5,'#,##0.00')" "1,234.50")
            (:evaluates "fn:format-number(xs:double('NaN'),'#')" "NaN"))
  :implemented-by fn-ns:|format-number|
  :notes
  "The unnamed decimal format must exist and its contents are ours. We
   take the XSLT defaults: comma grouping, period decimal separator,
   the three letters 'NaN' for NaN. That last row is the one to look
   at — the format's NaN property is a STRING, so an engine returning
   a numeric NaN here would be wrong in a way the grouping row cannot
   see

   Covers appendix D entry 21.")

(define-spec-rule :fo30-D-trig-quantum-and-rounding
  :spec :fo30
  :section "Trigonometric and exponential functions (D 22, 23) [appendix E entries 23, 24]"
  :quotes ("IEEE states that the preferred quantum is
             language-defined. In this specification, it
             is · implementation-defined ·")
  :options (:ieee-default :other)
  :ours :ieee-default
  :entails ((:evaluates "math:pow(2,0.5)" "1.4142135623730951")
            (:evaluates "math:sqrt(2)" "1.4142135623730951")
            (:evaluates "math:atan2(1,1)" "0.7853981633974483"))
  :implemented-by nil
  :notes
  "IEEE leaves the preferred quantum and the rounding direction to the
   language; F&O passes both to the implementation. We take the host's
   IEEE double arithmetic unchanged — round-to-nearest-even, with no
   mechanism offered to influence it. The entailments pin exact
   doubles, so a change of rounding mode shows as a last-digit
   difference instead of passing unnoticed.

   pow(2,0.5) and sqrt(2) agreeing is not redundancy: they are
   different code paths that IEEE requires to land on the same value

   Covers appendix D entries 22 and 23.")

(define-spec-rule :fo30-D-collations
  :spec :fo30
  :section "Choosing a collation / substring matching / environment variables (D 24, 26, 43) [appendix XPath entry 2] [appendix E entries 26, 27, 28, 29, 30, 33, 51, 69] [appendix XQuery entries 2, 33]"
  :quotes ("Because the set of collations that are supported is ·
             implementation-defined ·"
           "It is possible to define collations that do not have the
             ability to decompose a string"
           "The collation used for matching names is ·
             implementation-defined ·")
  :options (:support-all-uris :support-a-declared-set)
  :ours :support-a-declared-set
  :entails ((:evaluates "fn:compare('a','b','http://www.w3.org/2005/xpath-functions/collation/codepoint')" "-1")
            (:evaluates "fn:contains('abc','b','http://www.w3.org/2005/xpath-functions/collation/codepoint')" "true")
            (:evaluates "fn:compare('a','b','http://example.com/no-such-collation')" "ERR:FOCH0002")
            (:code-owed "FOCH0002"))
  :implemented-by cl-xml-vocabularies/collation:parse-collation-uri
  :notes
  "F&O notes that an implementation supporting ALL collation URIs never
   raises FOCH0002. We support a declared set, so we do raise it — and
   that is why this rule entails :CODE-OWED where its neighbours entail
   :CODE-UNOWED. The choice and the code obligation are one fact stated
   twice, and an engine that later accepted every URI would have to
   retire both together.

   Entry 26 (collations that cannot decompose a string for substring
   matching) and entry 43 (the collation matching environment-variable
   names) fold in: both are consequences of WHICH collations exist, and
   codepoint — the one F&O requires and we guarantee — decomposes

   Covers appendix D entries 24, 26 and 43.")
(define-spec-rule :fo30-D-picture-string
  :spec :fo30
  :section "The picture string (D 29, 30, 31) [appendix E entries 35, 36, 37, 38]"
  :quotes ("The choice of the names and abbreviations used in any
             given language is · implementation-defined
             ·")
  :options (:minimal :named-components)
  :ours :named-components
  :entails ((:evaluates "fn:format-date(xs:date('2004-12-25'),'[Y0001]-[M01]-[D01]')" "2004-12-25")
            (:evaluates "fn:format-date(xs:date('2004-12-25'),'[MNn]')" "December")
            (:evaluates "fn:format-dateTime(xs:dateTime('2004-12-25T12:00:00'),'[H01]')" "12"))
  :implemented-by cl-xml-vocabularies/fn::%format-datetime-picture
  :notes
  "These entries govern which components may be output BY NAME, the
   alphabetic/traditional default, and how a single-digit format token
   constrains width. We support named month output.

   The quote carried here is entry 34's — the names-and-abbreviations
   sentence — because it is the one appendix D statement in this group
   that is self-contained; entries 29 to 31 are mid-sentence fragments
   of the picture-string prose and do not survive extraction as
   quotable units. Stated rather than silently substituted

   Covers appendix D entries 29, 30 and 31.")

(define-spec-rule :fo30-D-language-calendar-place
  :spec :fo30
  :section "The language, calendar, and place arguments (D 32-37) [appendix E entries 39, 40, 41, 42, 43, 70]"
  :quotes ("The set of languages, calendars, and places that are
             supported in the · date formatting
             functions · is · implementation-defined ·"
           "At least one of the above calendars must be supported.
             It is · implementation-defined · which
             calendars are supported")
  :options (:some-language-and-calendar-set)
  :ours :english-gregorian-only
  :entails ((:evaluates "fn:format-date(xs:date('2004-12-25'),'[MNn]','en',(),())" "December")
            (:evaluates "fn:format-date(xs:date('2004-12-25'),'[FNn]','en',(),())" "Saturday"))
  :implemented-by fn-ns:|format-dateTime|
  :notes
  "Six entries, one decision: English, Gregorian, no place support. F&O
   requires at least one calendar and leaves the set open; ours is the
   minimum it allows.

   WHAT THIS RULE DELIBERATELY DOES NOT ASSERT is the fallback for an
   UNSUPPORTED language, which entry 32 also governs — 'when any of
   these arguments is omitted or is an empty sequence, an
   implementation-defined default is used'. That is a real sub-choice
   and it is not pinned here, said plainly rather than left looking
   covered

   Covers appendix D entries 32, 33, 34, 35, 36 and 37.")

(define-spec-rule :fo30-D-doc-processing
  :spec :fo30
  :section "fn:doc (D 38, 39) [appendix E entries 44, 45, 46]"
  :quotes ("It is · implementation-defined · whether DTD validation
             and/or schema validation is applied to the
             source document")
  :options (:validate :no-validation)
  :ours :no-validation
  :entails ((:evaluates "fn:doc-available('nonesuch.xml')" "false"))
  :implemented-by fn-ns:|doc|
  :notes
  "Whether DTD or schema validation is applied to a document fn:doc
   retrieves is ours; we apply neither. ONE entailment, because the
   honest observable is thin: doc-available on a missing file being
   FALSE pins that a failure to retrieve is a false and not an error.
   Asserting anything about validation would need a fixture document,
   and a rule that gestures at a choice it cannot witness is the shape
   this registry exists to avoid

   Covers appendix D entries 38 and 39.")

(define-spec-rule :fo30-D-collection-determinism
  :spec :fo30
  :section "fn:collection (D 40) [appendix E entries 47, 48]"
  :quotes ("implementations may provide a user option")
  :options (:deterministic :user-option-for-instability)
  :ours :deterministic
  :entails ()
  :implemented-by fn-ns:|collection|
  :notes
  "F&O makes fn:collection deterministic by default and permits a user
   option to relax that for performance. We offer no such option.

   NO ENTAILMENTS, and that is a finding rather than laziness:
   witnessing collection determinism needs a configured collection in
   the dynamic context, which this registry cannot set up. The choice
   is recorded and UNWITNESSED, which is worth more than an entailment
   that tests something else standing nearby

   Covers appendix D entry 40.")

(define-spec-rule :fo30-D-unparsed-text-encoding
  :spec :fo30
  :section "fn:unparsed-text (D 41, 42) [appendix E entries 49, 50]"
  :quotes ("The fact that the resolution of URIs is defined by a
             mapping in the dynamic context means that
             in effect, various aspects of the behavior
             of this function are ·
             implementation-defined ·")
  :options (:heuristics :declared-default)
  :ours :declared-default
  :entails ()
  :implemented-by fn-ns:|unparsed-text|
  :notes
  "When $encoding is absent and the media type does not settle it, F&O
   permits implementation-defined heuristics. We do not guess — UTF-8
   is assumed. Unwitnessed for the same reason as fn:collection: it
   needs a fixture file, and the URI-resolution half (entry 42, quoted
   here) is a property of the dynamic context rather than of any
   expression this guard can evaluate

   Covers appendix D entries 41 and 42.")

(define-spec-rule :fo30-D-parse-xml
  :spec :fo30
  :section "fn:parse-xml (D 44)"
  :quotes ("The precise process used to construct the XDM instance
             is · implementation-defined ·")
  :options (:validate :no-validation)
  :ours :no-validation
  :entails ((:evaluates "string(fn:parse-xml('<a/>')/*/name())" "a")
            (:evaluates "count(fn:parse-xml('<a><b/></a>')//*)" "2"))
  :implemented-by fn-ns:|parse-xml|
  :notes
  "The construction process is ours: neither DTD nor schema validation
   is invoked, and an XML 1.0 parser is used. Both entailments go
   through the real function and read the resulting tree, so the rule
   is about the shipped parser rather than about a claim

   Covers appendix D entry 44.")

(define-spec-rule :fo30-D-parse-xml-fragment-parser-version
  :spec :fo30
  :section "fn:parse-xml-fragment (D 45) [appendix XPath entry 7] [appendix E entries 3, 52, 53] [appendix XQuery entry 7]"
  :quotes ("In particular, it is implementation-defined whether an
             XML 1.0 or XML 1.1 parser is used")
  :options (:xml-1.0-parser :xml-1.1-parser)
  :ours :xml-1.0-parser
  :entails (;; THE VERSION DISCRIMINATOR. 1.1 admits #x1-#x8, #xB, #xC
            ;; and #xE-#x1F as character references; 1.0 makes them
            ;; fatal. This row is what the choice MEANS.
            (:evaluates "fn:parse-xml-fragment('&#x1;')" "ERR:FODC0006")
            ;; THE SECOND AXIS, and it is a different production. A
            ;; LITERAL NEL survives as #x85 under 1.0; XML 1.1 §2.11
            ;; would normalise it to #xA. The CR row beside it is the
            ;; control: both versions normalise CR, so a scanner that
            ;; normalised NOTHING would pass the NEL row alone.
            (:evaluates "string-join(for $c in string-to-codepoints(string(fn:parse-xml-fragment(codepoints-to-string((60,97,62,120,133,121,60,47,97,62))))) return string($c),',')"
                        "120,133,121")
            (:evaluates "string-join(for $c in string-to-codepoints(string(fn:parse-xml-fragment(codepoints-to-string((60,97,62,120,13,121,60,47,97,62))))) return string($c),',')"
                        "120,10,121")
            ;; Illegal under BOTH versions — these were accepted before
            ;; the Char production was enforced, and are not what the
            ;; version choice is about.
            (:evaluates "fn:parse-xml-fragment('&#x0;')" "ERR:FODC0006")
            (:evaluates "fn:parse-xml-fragment('&#xFFFE;')" "ERR:FODC0006")
            ;; NOTE, measured by falsification: this row does NOT
            ;; guard the Char check. Removing the check entirely
            ;; leaves it passing, because CODE-CHAR's TYPE-ERROR is
            ;; caught by fn:parse-xml-fragment's own translation and
            ;; re-raised as FODC0006 either way. What the check bought
            ;; here is at the DOM layer — a well-formedness refusal
            ;; instead of a raw crash — which this rule cannot see.
            ;; Kept as a regression pin, not counted as evidence.
            (:evaluates "fn:parse-xml-fragment('&#x110000;')" "ERR:FODC0006")
            ;; And the positive control: a legal Char still passes, so
            ;; none of the above is satisfied by refusing everything.
            (:evaluates "count(fn:parse-xml-fragment('&#x9;')/node())" "1")
            ;; F&O §14.7.2's @input-production input production, enforced. A TEXT declaration
            ;; is not an XML declaration: encoding is MANDATORY, and
            ;; `standalone` is disallowed. A doctypedecl is never legal
            ;; in an external general parsed entity. All three answered
            ;; a document node until 2026-08-28 — the corpus tests each
            ;; (parse-xml-fragment-016/017/020) and fn/parse-xml-
            ;; fragment.xml is NOT in *QT3-IMPLEMENTED-SETS*, so these
            ;; rows are what makes the refusals gate-visible.
            (:evaluates "fn:parse-xml-fragment('<?xml version=\"1.0\"?><a/>')"
                        "ERR:FODC0006")
            (:evaluates "fn:parse-xml-fragment('<?xml version=\"1.0\" encoding=\"utf-8\" standalone=\"yes\"?><a/>')"
                        "ERR:FODC0006")
            (:evaluates "fn:parse-xml-fragment('<!DOCTYPE html><html/>')"
                        "ERR:FODC0006")
            ;; The controls: a WELL-FORMED text declaration must still
            ;; be accepted and stripped, or the three rows above are
            ;; satisfied by refusing every declaration.
            (:evaluates "count(fn:parse-xml-fragment('<?xml version=\"1.0\" encoding=\"utf-8\"?><a/>')/*)" "1")
            (:evaluates "count(fn:parse-xml-fragment('<?xml encoding=\"utf-8\"?><a/>')/*)" "1")
            ;; XML 1.0 §4.3.1 is an ORDERED production: VersionInfo? EncodingDecl.
            (:evaluates "fn:parse-xml-fragment('<?xml encoding=\"utf-8\" version=\"1.0\"?><a/>')"
                        "ERR:FODC0006")
            ;; A DOCUMENT that DECLARES 1.1 is read by 1.1's Char rule
            ;; (2026-10-06): the choice above is the version of an
            ;; undeclared input, not a refusal of 1.1.
            (:evaluates "string-length(string(fn:parse-xml('<?xml version=\"1.1\"?><a>&#x1;</a>')))" "1")
            (:evaluates "fn:parse-xml('<?xml version=\"1.0\"?><a>&#x1;</a>')" "ERR:FODC0006")
            ;; ... and its line ends: a literal NEL is LF in a declared
            ;; 1.1 document (XML 1.1 §2.11), NEL in a 1.0 one
            (:evaluates "string-join(for $c in string-to-codepoints(string(fn:parse-xml(concat('<?xml version=\"1.1\"?><a>x', codepoints-to-string(133), 'y</a>')))) return string($c), ',')"
                        "120,10,121")
            (:evaluates "string-join(for $c in string-to-codepoints(string(fn:parse-xml(concat('<?xml version=\"1.0\"?><a>x', codepoints-to-string(133), 'y</a>')))) return string($c), ',')"
                        "120,133,121")
            (:code-owed "FODC0006"))
  :implemented-by fn-ns:|parse-xml-fragment|
  :notes
  "THE CHOICE IS NOW MADE: XML 1.0. This rule has ARMED AND FIRED
   TWICE, which is the whole argument for writing choices down as
   checkable data.

   2026-10-06: the choice is the version of input that DECLARES none. A
   document whose XML declaration says version=\"1.1\" is read by XML
   1.1's Char production (C0 controls as references) and Namespaces 1.1's
   prefix undeclaration (*SCAN-XML-VERSION*), and by XML 1.1 §2.11's line
   ends: a literal NEL, LS or CR NEL is one LF there (%XML-1.1-LINE-ENDS),
   while the NEL row above still survives, being undeclared.

     · Written while fn:parse-xml-fragment was ABSENT, asserting the
       function was unavailable. Building it turned the rule red and
       made it name the decision owed (b322ca1).
     · Answered then with :NEITHER-CLEANLY, pinning two measured
       discriminators that pointed opposite ways. Enforcing the Char
       production turned it red a SECOND time, on the entailment that
       existed to detect exactly that repair.

   WHY 1.0, on evidence rather than preference: this scanner's
   LINE-ENDS were already 1.0 (CR and CRLF normalised, NEL and LS left
   alone — measured), so 1.1 would have meant changing the text
   content of every document carrying a NEL; and F&O §14.7.2 @cites-nel cites
   `extParsedEnt` from XML 1.0 Fifth Edition where it names a version
   at all.

   THE CHIP'S FRAMING WAS INCOMPLETE, and the inventory is what showed
   it. Asking `1.0 or 1.1?` implies a choice between two correct
   behaviours. In fact the scanner enforced NO Char production, so
   most of what it wrongly accepted — #x0, #xFFFE, #xFFFF, and
   anything above #x10FFFF, the last dying as a raw TYPE-ERROR rather
   than a refusal — is illegal under BOTH versions and no choice of
   version would have fixed it. One row of that list is the version
   question; the rest was a missing check.

   THE LITERAL-CHARACTER HALF IS NOW CLOSED TOO (chip task_561a6ec9),
   and the reasoning that deferred it was wrong in an instructive way.
   It assumed content is never walked per character. It IS: `scan-text`
   already loads every content byte and dispatches on it, and already
   tested each one for CR. So the check had a per-byte pass to fold
   into — `(< b #x20)` SUBSUMES the CR test at the same cost — rather
   than needing a new one. The same was true at the comment and
   attribute-value loops — and, corrected by the 2026-08-28 review,
   which measured the claim `three doors, closed together` and found
   it enumerated early: CDATA sections and PI content accepted literal
   #x1/#xB while the three named doors refused. FIVE content doors now
   share the production (text, comments, attribute values, CDATA, PI
   bodies). NAMES are closed too, by
   task_f845d39c — and the chip ASKED ABOUT CONTROLS when the whole
   Name production was missing: `<1a/>`, `<-a/>`, `<.a/>`, `<a$b/>`,
   `<a(b/>`, `<a,b/>` and `<a\'b/>` all parsed. The ASCII half of
   NameStartChar/NameChar is now enforced exactly at the one `qname`
   door every name passes through; bytes >= #x80 are accepted without
   decoding, a DECLARED deviation (the non-ASCII half is fourteen
   codepoint ranges, and every malformed name measured was ASCII). A production enforced at one door and not
   its siblings is the split these arcs keep repairing, and this rule
   has now recorded the same enumeration error twice — once in the
   original strip, once in the repair's own headline.

   Measured cost, since the deferral was a cost argument: 56.13 ms vs
   55.10 ms (three runs each, alternating) parsing a 7.3 MB
   newline-per-line document — **about 1.9%**, on the shape chosen to
   be the worst case for a per-content-byte test.

   UNWITNESSABLE FROM XPath, and stated rather than faked: every route
   to a literal control character in an XPath expression is itself
   correctly blocked — `fn:codepoints-to-string` raises FOCH0001 for
   #xB before any parse happens. That the XPath layer already enforced
   the Char production is what made the scanner the odd door out. The
   repair is pinned by test/ probes and by the corpus, not by an
   entailment here, because an entailment that cannot construct its
   own input would be a rule testing nothing.

   FALSIFIED, and the granularity is the result worth keeping:
   deleting the Char check fails THREE rows (`&#x1;`, `&#x0;`,
   `&#xFFFE;`) while flipping the range to XML 1.1 fails EXACTLY ONE —
   the version discriminator. A rule that could not separate `wrong
   version` from `no check at all` would have reported the same defect
   for both.

   Covers appendix D entry 45.")

(define-spec-rule :fo30-D-function-lookup
  :spec :fo30
  :section "fn:function-lookup (D 46) [appendix E entry 55]"
  :quotes ("the function will always return the same function that a
             static reference to this function would")
  :options (:same-function :may-differ)
  :ours :same-function
  :entails ((:evaluates "fn:function-lookup(xs:QName('fn:abs'),1)(-3)" "3")
            (:evaluates "count(fn:function-lookup(xs:QName('fn:nonesuch'),1))" "0")
            (:code-owed "XTDE1450"))
  :implemented-by fn-ns:|function-lookup|
  :notes
  "A looked-up function must be the one a static reference would find.
   The second row is the control: a name absent from the static context
   yields the EMPTY SEQUENCE rather than an error or a stub, and
   without it the first row is satisfied by an engine that fabricates a
   function for any name

   Covers appendix D entry 46.")

(define-spec-rule :fo30-D-tz-database-version
  :spec :fo30
  :section "Olson Timezone Database (D 50) [appendix E entry 66]"
  :quotes ("It is · implementation-defined · which version of the
             database is used")
  :options (:some-tz-version)
  :ours :not-used
  :entails ((:evaluates "string(fn:adjust-date-to-timezone(xs:date('2004-12-25Z'),xs:dayTimeDuration('-PT5H')))" "2004-12-24-05:00"))
  :implemented-by nil
  :notes
  "WE DO NOT USE THE DATABASE AT ALL, which is why :OURS is :NOT-USED
   rather than a version. XPath's timezone model is a fixed OFFSET, not
   a named zone, so nothing here consults tz. An entry whose answer is
   'the question does not arise' is worth recording precisely so that
   adding named-zone support is visibly a new obligation rather than a
   silent one

   Covers appendix D entry 50.")

(define-spec-rule :fo30-D-document-uri-round-trip
  :spec :fo30
  :section "fn:document-uri (D 6) [appendix E entry 8]"
  :quotes ("It is · implementation-defined · whether this guarantee
             also holds for document nodes obtained by other means")
  :options (:extend-guarantee-to-other-means :empty-uri-for-other-means)
  :ours :empty-uri-for-other-means
  :entails ((:evaluates "empty(fn:document-uri(fn:parse-xml('<a/>')))" "true")
            (:evaluates "fn:parse-xml('<a/>') instance of document-node()" "true"))
  :implemented-by fn-ns:|document-uri|
  :notes
  "F&O guarantees the fn:doc round trip — fn:doc(fn:document-uri($D)) is
   $D — for document nodes that came from fn:doc or fn:collection, and
   leaves it OPEN whether an implementation extends that guarantee to
   document nodes obtained by other means.

   We take the branch the sentence's own escape clause names: a
   document node obtained by other means has an EMPTY document-uri, so
   the guarantee holds VACUOUSLY rather than being extended. Measured,
   not assumed — fn:parse-xml yields a document-node whose
   fn:document-uri is the empty sequence, which is what the two
   entailments pin.

   THIS RULE WAS THE ONE APPENDIX D ENTRY THE FIRST PASS MISSED, and it
   was missed silently: 51 of 52 entries were claimed by some rule's
   :SECTION and nothing counted the union until it was asked for. That
   is the enumerate-before-quantifying rule landing on this registry
   itself — 'the remaining entries' is a SET, and a set is a thing you
   list, not a thing you feel finished with.

   Covers appendix D entry 6.")

;;; ===================================================================
;;; XSLT 3.0 appendix F — the SECOND specification enters the algebra
;;; ===================================================================
;;;
;;; MIGRATED TO THE RECOMMENDATION 2026-08-29. Every rule below was
;;; written against `xslt-lcwd30.xml`, a LAST CALL WORKING DRAFT, for
;;; the simple reason that it was the only XSLT 3.0 in the tree and its
;;; filename was the only thing that said so. The REC of 8 June 2017
;;; is now what `:xslt30` resolves to, and the move cost:
;;;
;;;   · 10 of 33 quotes rewritten — they were verbatim in the draft and
;;;     absent from the REC (0 went the other way);
;;;   · appendix F renumbered from 61 entries to 49, the checklist
;;;     having been CONSOLIDATED — so every citation was re-based by
;;;     READING all 49 and assigning each to a rule. Two automated
;;;     mappings were tried first and both were unreliable: token
;;;     overlap put implicit timezone on entry 1, and the structural
;;;     `(See §N)` back-reference resolved only 18 of 61 because the
;;;     section numbers moved too;
;;;   · two rules lost their subject entirely. Implicit timezone is no
;;;     longer XSLT's — it is XPath 3.1's, and the rule now cites
;;;     :XPATH31. system-property stopped being a choice at all: the
;;;     REC forbids additional properties in the XSLT namespace where
;;;     the draft left them implementation-defined.
;;;
;;; The rule IDs no longer carry entry numbers. They used to (F17, F55
;;; -F58 and so on), and the numbers in them were wrong the moment the
;;; appendix was renumbered — a label that has to be re-checked against
;;; the document is a label that will be stale and look authoritative.
;;; The numbers live in :SECTION, where the coverage check reads them.
;;;
;;; Every rule above this line cites F&O 3.0. That was never a decision,
;;; only where the work started, and the measurement says the larger
;;; surface was the one left out: XSLT 3.0 carries 177 statements of
;;; `implementation-defined` against F&O's 133, over 1.56 M characters
;;; against 682 K, and this engine implements it substantially — 1,412
;;; conformance tests sit in the gate.
;;;
;;; Appendix F, `Checklist of Implementation-Defined Features`, is the
;;; same instrument appendix D was: 61 entries, each closing with a
;;; `(See §…)` back-reference, which is what makes extraction
;;; mechanical rather than a transcription. Every fragment below was
;;; extracted programmatically and checked against the stripped REC
;;; before it was written here.
;;;
;;; THE FINDING THE SWEEP MADE BEFORE IT WROTE A RULE — two specs can
;;; ask the SAME question. F-17 (which versions of XML are supported)
;;; and F&O appendix D entry 45 (whether an XML 1.0 or 1.1 parser is
;;; used) are one engine decision, taken this morning as XML 1.0 and
;;; made true by enforcing the Char and Name productions. F-18 (limits
;;; on the value space of primitive datatypes) is the same decision as
;;; D-47/48 (no magnitude limit; bignum and unbounded rational).
;;;
;;; So a rule belongs to a DECISION, not to a document, and the
;;; registry had no way to say so while it carried one spec. These
;;; rules say it in prose and in :NOTES; giving it a slot is a design
;;; question this sweep deliberately does not answer, because one
;;; example is not enough to design a field from — the same restraint
;;; the five shapes were each built with.

(define-spec-rule :xslt30-referenced-spec-versions
  :spec :xslt30
  :section "4.1 XML Versions (appendix F entries 39, 41, 42) [appendix XPath entry 6] [appendix XQuery entry 6]"
  :quotes ("It is implementation-defined which versions and editions of
             XML and XML Namespaces")
  :options (:xml-1.0 :xml-1.1 :both)
  :ours :both
  :entails ((:evaluates "count(fn:parse-xml-fragment('<a/>')/*)" "1")
            ;; The SAME two discriminators the F&O rule carries, because
            ;; it is the same decision: a C0 character reference is
            ;; fatal under 1.0 and legal under 1.1. A fragment has no
            ;; XML declaration, so it is read as 1.0 (XML 1.1 §4.3.4: an
            ;; entity "not labeled with a version number" is 1.0).
            (:evaluates "fn:parse-xml-fragment('&#x1;')" "ERR:FODC0006")
            ;; BOTH, since 2026-10-15 (X11): a document that DECLARES 1.1
            ;; is read by 1.1's rules — the C0 reference admitted, a
            ;; literal NEL a line end — and by Namespaces 1.1's, a prefix
            ;; undeclared
            (:evaluates "string(string-to-codepoints(string(fn:parse-xml('<?xml version=\"1.1\"?><a>&#x1;</a>'))))" "1")
            (:evaluates "string-join(for $c in string-to-codepoints(string(fn:parse-xml(codepoints-to-string((60,63,120,109,108,32,118,101,114,115,105,111,110,61,39,49,46,49,39,63,62,60,97,62,120,133,121,60,47,97,62))))) return string($c),',')"
                        "120,10,121")
            (:evaluates "count(in-scope-prefixes(fn:parse-xml('<?xml version=\"1.1\"?><a xmlns:p=\"urn:p\"><b xmlns:p=\"\"/></a>')/a/b)[. = 'p'])" "0"))
  :implemented-by cl-xml-vocabularies/dom::%document-xml-version
  :notes
  "THREE ENTRIES, ONE OF WHICH IS DECIDED. The REC's appendix F asks
   which versions of three referenced specifications are supported:
   XML and XML Namespaces (entry 39), XPath later than 3.1 (41), and
   Serialization later than 3.1 (42). Only the XML half is settled
   below; for the other two this processor implements the 3.1 versions
   and no later ones, and there is no mechanism by which a caller
   could ask for a later one — recorded here rather than split into
   rules that would each say `not applicable`.

   ONE DECISION, TWO SPECIFICATIONS. This is F&O appendix D entry 45
   asked again in XSLT's vocabulary, and answering it differently in
   the two places would be incoherent rather than merely untidy — the
   same scanner serves fn:parse-xml, fn:doc and every stylesheet load.

   Settled 2026-08-28 as XML 1.0 and MADE TRUE the same day: the Char
   production is enforced at the character-reference door and at five
   content doors, and the ASCII half of the Name production at the one
   `qname` door. Before that the scanner was cleanly neither version —
   see :FO30-D-PARSE-XML-FRAGMENT-PARSER-VERSION, which carries the
   full measurement and the residue.

   XML NAMESPACES is the half this rule does NOT pin, said plainly: the
   entry names `XML and XML Namespaces (1.0 and/or 1.1)`, and only the
   XML half has been decided. Namespaces 1.1 adds undeclaration of
   prefixes, which is a separate question nobody has asked here.

   RE-DECIDED 2026-10-15 as BOTH, XML and XML Namespaces (David, the X11
   queue: `If we are calling ourselves xml-vocabularies you'd expect that
   we'd speak all xml'). The reader decides each DOCUMENT's version from
   its own declaration (dom::%DOCUMENT-XML-VERSION) and applies 1.1's
   rules to it and every entity it reads; the serializers write version
   1.1 and undeclare prefixes; Namespaces 1.1's undeclaration is read and
   its Prefix Declared constraint enforced. The measure is the W3C XML
   Conformance Test Suite (docs/xml-conformance.md). The 1.0 rows above
   still hold — 1.0 is what an unlabelled entity is.")

(define-spec-rule :xslt30-value-space-limits
  :spec :xslt30
  :section "4.7 Limits (appendix F entry 43)"
  :quotes ("Limits on the value space of primitive datatypes, where not
             fixed by")
  :options (:has-limits :no-limits)
  :ours :has-limits
  :entails ((:code-owed "FOAR0002")
            (:evaluates "string(xs:integer('123456789012345678901234567890') + 1)"
                        "123456789012345678901234567891")
            ;; The decimal half of the same choice: 29 significant
            ;; digits survive, which separates an unbounded rational
            ;; from XSD's minimally-conforming 18.
            (:evaluates "string(xs:decimal('1.00000000000000000000000000001'))"
                        "1.00000000000000000000000000001"))
  :implemented-by cl-xml-vocabularies/xnum:within-digit-limit
  :notes
  "The XSLT restatement of F&O appendix D entries 47 and 48, and it
   entails the same obligation from the other side. Since 2026-12-15
   xs:integer and xs:decimal are limited by the numeric digit cap
   (XNUM:*NUMERIC-DIGIT-LIMIT*, 100,000 digits by default, the host's to
   raise): an arithmetic result past it is FOAR0002, a cast past it
   FOCA0001 / FOCA0003 / FOCA0006. Until then this entry was :NO-LIMITS,
   with no limit to exceed. The entailments show how far away the limit
   is.

   TWO RULES, TWO SPECS, ONE OBLIGATION — which is a consistency check
   rather than duplication, exactly as :FO30-D-DECIMAL-ROUNDING-OR-ERROR
   and :FO30-D-DECIMAL-PRECISION both discharge FOCA0006. If a future
   change bounds the value space and updates only the F&O rules, this
   one contradicts them.

   A LIMITATION OF :CODE-UNOWED, found by trying to use it here and
   recorded rather than worked around. The first draft entailed
   `(:code-unowed \"FOAR0002\")` — no value-space limit, so no
   overflow — and the guard refused it, correctly: FOAR0002 IS
   declared and IS raised, by EVAL-IDIV for a NaN operand or an
   infinite dividend (F&O §4.4.4), which has nothing to do with value
   spaces.

   The term is WHOLE-CODE. It says `this engine never raises C`, and
   cannot say `never raises C FOR THIS REASON`. Every use of it so far
   has been on codes with a single reason (FOCA0001, FOCA0003,
   FOCA0006), where the distinction does not arise — so the limit was
   invisible until a second specification asked about a code that has
   two. Not fixed here: a per-reason term needs raise sites labelled
   by reason, which is a change to the code-conformance scanner and
   not to this rule. The entailment was replaced with an observable
   that witnesses the choice directly.")

(define-spec-rule :xquery31-surface-syntax-recognizes-none
  :spec :xquery31
  :section "3.22 Extension Expressions, 4.19 Option Declaration, 5.4 Syntax Extensions, 4.15 Annotations, 3.1.2 Variable References, 3.17 Try/Catch Expressions [appendix XQuery entries 10, 11, 18, 26, 27, 28, 29, 31]"
  ;; "( pragmas )" — tag-stripping leaves a space inside the
  ;; parentheses, the same shape that caught the RFC 7159 quote in the
  ;; F&O sweep. Quoted as the stripped text reads, not as the rendered
  ;; page does.
  :quotes ("The names and semantics of any extension expressions ( pragmas ) recognized by the implementation"
           "Any annotations defined by the implementation, and their associated behavior"
           "the option declaration is ignored")
  :options (:recognize-none :recognize-some)
  :ours :recognize-none
  ;; One XQuery observable per entry. :QUERIES because every one of them
  ;; is XQuery SURFACE syntax, which :EVALUATES (an XPath) cannot write.
  :entails (;; 10: no pragma is recognised, so an extension expression is
            ;; its braces' expression, and with none it is XQST0079
            (:queries "(# Q{urn:afl-cq-p}p #) { 1 + 1 }" "2")
            (:queries "(# Q{urn:afl-cq-p}p #) { }" "ERR:XQST0079")
            (:code-owed "XQST0079")
            ;; 11: no option namespace is recognised beyond the XQuery
            ;; family's own, which defines no option; both are ignored
            (:queries "declare option Q{urn:afl-cq-o}o 'v'; 1" "1")
            (:queries "declare option o 'v'; 1" "1")
            ;; 18: no syntax extension — 4.0 syntax under a 3.1 version
            ;; declaration is a syntax error, not an extension
            (:queries "xquery version '3.1'; 1 otherwise 2" "ERR:XPST0003")
            ;; 26: no annotation is defined; a foreign one is accepted and
            ;; inert, one in a reserved namespace is XQST0045
            (:queries "declare %Q{urn:afl-cq-a}a function local:f() { 1 }; local:f()" "1")
            (:queries "declare %Q{http://www.w3.org/2005/xpath-functions}x function local:f() { 1 }; local:f()" "ERR:XQST0045")
            ;; 27, 28: no function assertion is understood, so none
            ;; narrows subtype-assertions
            (:queries "(%Q{urn:afl-cq-a}a function() { 1 }) instance of %Q{urn:afl-cq-a}b function(*)" "true")
            ;; 29: no implementation-defined variable is in scope
            (:queries "count($Q{urn:afl-cq-v}v)" "ERR:XPST0008")
            ;; 31: err:additional carries nothing
            (:queries "try { 1 div 0 } catch * { count($err:additional) }" "0"))
  :implemented-by "cl-xml-vocabularies/xquery::extension-expression"
  :notes
  "EIGHT ENTRIES ABOUT XQUERY'S SURFACE SYNTAX, answered by measurement
   against the parser (afl-cq C4, 2026-10-21). Until then this rule was
   :XQUERY31-NO-SURFACE-SYNTAX, declaring :NO-XQUERY-PARSER on the fact
   that `evaluate-xquery' was exported and not defined (measured
   2026-08-29). By 2026-10-04 both EVALUATE-XQUERY and PARSE-XQUERY were
   defined and QT3's XQuery band was gated, so the premise no longer held
   (docs/backlog/xquery-parser-declaration.xhtml). Its one entailment, a
   function-lookup of a nonexistent function, passed either way and did
   not test the premise.

   The answer to all eight is the same choice, RECOGNISE NONE:
     10 pragmas — none recognised. XQuery 3.1 §3.22: an implementation
        that does not recognise a pragma evaluates the expression in its
        braces, and with no expression it is XQST0079 (EXTENSION-
        EXPRESSION, the one owner reader and translator share).
     11 option declarations — no namespace recognised beyond
        http://www.w3.org/2012/xquery, in which XQuery 3.1 §4.19 says
        \"XQuery does not currently define declaration options\". An
        unrecognised namespace is ignored, as that section requires; an
        unknown name in the XQuery namespace is ignored too, a choice the
        same section leaves to the implementation. The output namespace's
        declarations are the Serialization feature's (XQuery 3.1 §2.2.4),
        not an implementation-defined option.
     18 syntax extensions — none. XQuery 4.0 syntax is read under a 4.0
        version declaration as that grammar; under xquery version \"3.1\"
        it is XPST0003, so 3.1 text gains no extension from it.
     26 annotations — none defined. %public and %private are XQuery 3.1
        §4.15's own; a foreign annotation is kept on the IR (:ANNOTATIONS)
        and changes nothing; a reserved namespace is XQST0045.
     27, 28 function assertions — none understood, so subtype-assertions
        (XQuery 3.1 §2.5.6.3) is never narrowed by one: a function annotated
        %a is an instance of `%b function(*)'.
     29 implementation-defined variables — none in scope.
     31 err:additional — always the empty sequence. Under 4.0, the
        try/catch arc's err:map and err:stack-trace are the 4.0 draft's,
        not entry 31's.")

(define-spec-rule :xquery31-evaluation-defaults
  :spec :xquery31
  :section "3.12 FLWOR Expressions / 4.x prolog defaults [appendix XQuery entries 8, 9, 13, 30, 32, 34]"
  :quotes ("The default handling of empty sequences returned by an ordering key (orderspec) in an order by clause"
           "The ordering associated with fn:unordered in the implementation")
  :options (:empty-least :empty-greatest)
  :ours :empty-least
  ;; fn:unordered is the one an implementation is most tempted to make
  ;; clever: the spec permits ANY order, so returning the input order
  ;; is a choice, not an absence of one.
  :entails ((:evaluates "string-join(for $i in fn:unordered((3,1,2)) return string($i),',')" "3,1,2")
            (:evaluates "count(fn:static-base-uri())" "0")
            (:evaluates "fn:default-collation()"
                        "http://www.w3.org/2005/xpath-functions/collation/codepoint"))
  ;; A STRING, for the load-order reason %RESOLVE-IMPLEMENTED-BY
  ;; documents: this file compiles into the EVAL subsystem, which loads
  ;; BENEATH XQuery, so the literal symbol is a READ error. And it
  ;; names the READER rather than *DEFAULT-ORDER-EMPTY* itself — the
  ;; liveness check asks FBOUNDP, which a defvar can never satisfy.
  :implemented-by "cl-xml-vocabularies/xquery::order-key-less-p"
  :notes
  "THE DEFAULTS THE EVALUATOR ACTUALLY HAS, six entries' worth.

   `default order for empty` is LEAST — read from
   *DEFAULT-ORDER-EMPTY*, whose own docstring records that QT3's
   emptyorderdecl-22..29 arbitrate all four combinations of the
   declaration and the per-orderspec modifier. That is the rare case
   where the choice was already pinned by the corpus before this
   registry asked.

   `fn:unordered` returns its input ORDER-PRESERVED. The specification
   permits any order at all, which makes this a choice rather than a
   default — and the one most likely to change if the evaluator ever
   reorders for efficiency, which is why it is entailed.

   THERE IS NO DEFAULT BASE URI: fn:static-base-uri() is the empty
   sequence, entailed above as a count of zero. Entry 34 asks what it
   is, and `absent` is a permitted answer that a reader would otherwise
   have to discover.

   Entries 8 (context components the implementation overwrites or
   augments) and 32 (boundary-space policy) are recorded here as the
   evaluator's defaults rather than given rows of their own: the
   context table in src/xquery/context-table.lisp is the artefact that
   answers 8 component by component, and it has its own guard.")

(define-spec-rule :fo31-json-options
  :spec :fo31
  :section "17.5 Functions on JSON Data [appendix E entries 4, 61, 62]"
  :quotes ("It is not an error if the options map contains options with
             names other than those described in this specification"
           ;; Trimmed at the reference: the stripped text reads
           ;; "[RFC 7159] , which" — the link markup leaves a space
           ;; before the comma, and the verbatim check caught the
           ;; longer quote I first wrote from a truncated read.
           "The input may contain deviations from the grammar of [RFC 7159]")
  :options (:accept-deviations :reject-deviations)
  :ours :reject-deviations
  ;; THREE ROWS, THREE DIFFERENT OBLIGATIONS, and they are one sentence
  ;; apart in the specification — which is exactly why one of them was
  ;; implemented and its neighbour was not.
  :entails (;; an UNDEFINED key is accepted in silence (entry 4)
            (:evaluates "fn:parse-json('{\"a\":1}', map{'no-such-option':'anything'})?a" "1")
            ;; A DEFINED key whose value fails CONVERSION to the
            ;; option's required type is XPTY0004, not FOJS0005 — and
            ;; this entailment said FOJS0005 until 2026-09-08, when the
            ;; JSON options were actually typed. F&O 3.1: "the value
            ;; that is actually supplied in the map is converted to
            ;; this required type using the function conversion rules.
            ;; This will result in an error (typically [err:XPTY0004])
            ;; if conversion ... is not possible." The corpus says the
            ;; same in nine places, fn-parse-json-938 on this very
            ;; shape.
            ;;
            ;; FOJS0005 REMAINS OWED and is still raised, for the other
            ;; half of the sentence: an invalid ENTRY rather than an
            ;; unconvertible value — a `duplicates' value outside its
            ;; enumeration, and the escape/fallback mutual exclusion.
            ;; Two different faults that had been sharing one code.
            (:evaluates "fn:parse-json('{\"a\":1}', map{'liberal':'not-a-boolean'})" "ERR:XPTY0004")
            ;; and the deviation choice itself: liberal is honoured as a
            ;; VALUE but changes no answer, because we accept none
            (:evaluates "fn:parse-json('{a:1}', map{'liberal':true()})" "ERR:FOJS0001")
            (:code-owed "FOJS0005"))
  :implemented-by fn-ns:|parse-json|
  :notes
  "NO DEVIATIONS FROM RFC 7159 ARE ACCEPTED. The `liberal` option is a
   permitted value and changes nothing — the specification says
   deviations are handled in an implementation-defined way, and
   refusing them all is a way. Declared rather than left to be
   discovered, because `liberal:true()` looks like it should do
   something.

   WHAT THE SWEEP FOUND (2026-08-29). Entry 4's two sentences pull in
   opposite directions: an option name this specification does NOT
   define must be accepted in silence, and an option name it DOES
   define must have its value checked (err:FOJS0005). This engine had
   implemented the first and, for the boolean options, not the second:
   `duplicates` refused its bad values while `liberal` and `escape`
   took anything at all. Fixed, and all three rows above are entailed
   so the pair cannot drift apart again.

   *Two rules one sentence apart is how you end up implementing one of
   them twice and the other never* — the same shape as xsl:sort, where
   one attribute was read and five were not.")

(define-spec-rule :fo31-random-number-generator-entries
  :spec :fo31
  :section "4.9.1 fn:random-number-generator [appendix E entry 25]"
  :quotes ("The map returned by the fn:random-number-generator function
             may contain additional entries beyond those specified here")
  :options (:no-additional-entries :additional-entries)
  :ours :no-additional-entries
  :entails ((:evaluates "count(fn:function-lookup(xs:QName('fn:random-number-generator'),0))" "1")
            (:evaluates "count(fn:function-lookup(xs:QName('fn:random-number-generator'),1))" "1")
            (:evaluates "map:size(fn:random-number-generator(42))" "3")
            (:evaluates "string-join(sort(map:keys(fn:random-number-generator())),',')" "next,number,permute"))
  :implemented-by nil
  :notes
  "Appendix E's entry 25, answered now that the function exists (src/fn/
   number.lisp, 2026-10-03): the map holds exactly the three entries the
   section specifies — \"number\", \"next\", \"permute\" — and nothing
   else.

   This rule was :FO31-FUNCTIONS-NOT-PROVIDED until then: a rule for the
   entries of functions this engine did not provide, whose entailment
   (function-lookup finds nothing) was built to FAIL when one was
   implemented. It did so three times — fn:transform (2026-09-27, entries
   58-60, now :FO31-TRANSFORM-IMPLEMENTATION-DEFINED), fn:load-xquery-module
   (2026-10-02, entries 56-57, :FO31-LOAD-XQUERY-MODULE-IMPLEMENTATION-
   DEFINED), and this one. With entry 25 answered it carried nothing, so it
   is gone rather than kept empty; every appendix E entry about a function
   is now answered by the function's own rule.")

(define-spec-rule :fo31-load-xquery-module-implementation-defined
  :spec :fo31
  :section "16.3.1 fn:load-xquery-module [appendix E entries 56, 57]"
  :quotes ("Values for vendor-defined configuration options for the XQuery
             processor used to process the request")
  :options (:vendor-options-ignored :vendor-options-recognized)
  :ours :vendor-options-ignored
  :entails ((:evaluates "count(fn:function-lookup(xs:QName('fn:load-xquery-module'),1))" "1")
            (:evaluates "count(fn:function-lookup(xs:QName('fn:load-xquery-module'),2))" "1"))
  :implemented-by nil
  :notes
  "fn:load-xquery-module's two implementation-defined questions, answered
   (src/xquery/eval.lisp, LOAD-LIBRARY-MODULE and FIND-LIBRARY-MODULE,
   2026-10-02).

   56, location-hints: USED. Each hint is resolved against the static
   base URI and tried first; then the processor's own knowledge of
   modules (*MODULE-LOCATIONS*, which a host sets — QT3's driver from a
   test case's <module> elements). The first text that reads as a library
   module with the requested target namespace is loaded; none is FOQM0002.

   57, vendor-options: this processor recognises NO vendor option, so
   every entry is in an unrecognized namespace and is ignored, as the
   entry says implementations should. The library module runs in the
   caller's own image and thread.")

(define-spec-rule :fo31-transform-implementation-defined
  :spec :fo31
  :section "16.3.2 fn:transform [appendix E entries 58, 59, 60]"
  :quotes ("Calls to fn:transform can potentially have side-effects even in
             the absence of the post-processing option"
           "Values for vendor-defined configuration options for the XSLT
             processor used to process the request")
  :options (:vendor-options-ignored :vendor-options-recognized)
  :ours :vendor-options-ignored
  :entails ((:evaluates "count(fn:function-lookup(xs:QName('fn:transform'),1))" "1")
            (:evaluates "contains(fn:transform(map{'stylesheet-text': '<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"><xsl:template name=\"main\"><o/></xsl:template></xsl:stylesheet>', 'initial-template': QName('', 'main'), 'vendor-options': map{QName('urn:elsewhere', 'x'): 1}, 'delivery-format': 'serialized'})?output, '<o/>')" "true"))
  :implemented-by nil
  :notes
  "fn:transform's three implementation-defined questions, answered
   (src/xslt/fn-transform.lisp, 2026-09-27).

   60, vendor-options: this processor recognises NO vendor option, so
   every entry is in an unrecognized namespace and is ignored, as the
   entry says implementations should. The second entailment passes one
   and the transformation runs.

   58, side-effects of post-process: the post-process function is called
   once per result with (key, value) and its return is what the map
   holds. The engine offers no XPath-callable function with side-effects
   (no EXPath File, no HTTP), so a post-process function has none beyond
   what an extension function (below) might have.

   59, side-effects without post-process: the invoked stylesheet runs in
   the caller's own image, in the same thread, and anything an extension
   function does happens then, once, in call order. The engine writes
   nothing itself: secondary results come back in the map (keyed by
   absolute URI) and are not delivered to their URIs.")

(define-spec-rule :xpath31-namespace-axis
  :spec :xpath31
  :section "3.3.2.1 Axes [appendix XPath entry 8]"
  :quotes ("Whether the implementation supports the namespace axis")
  :options (:supported :not-supported)
  :ours :supported
  ;; The axis is not merely PRESENT: it yields the in-scope bindings,
  ;; which is what a processor answering :NOT-SUPPORTED would leave
  ;; empty. Two nodes for one declared prefix — the prefix and the
  ;; implicit `xml` binding every element carries.
  :entails ((:evaluates "count(fn:parse-xml('<a xmlns:p=\"urn:x\"/>')/*/namespace::*)" "2")
            (:evaluates "name(fn:parse-xml('<a xmlns:p=\"urn:x\"/>')/*/namespace::*[1])" "p"))
  :implemented-by nil
  :notes
  "SUPPORTED. XPath 3.1 deprecates the namespace axis and makes support
   for it implementation-defined; this engine keeps it, and the second
   entailment is the one that matters — an axis that existed but
   answered nothing would satisfy a bare `count() ge 0` and satisfy
   nobody else.

   :IMPLEMENTED-BY is NIL because the axis is not one function: it is a
   case in the axis dispatch, reached by a keyword the parser produces.
   Naming any single site would be naming a fragment of the mechanism.")

(define-spec-rule :xpath31-environment-variables
  :spec :xpath31
  :section "2.1.2 Dynamic Context [appendix XPath entry 11] [appendix XQuery entry 21]"
  :quotes ("Any environment variables provided by the implementation")
  :options (:none :the-process-environment)
  :ours :the-process-environment
  ;; NOT a count: the number of variables is a property of whoever
  ;; started the process, so entailing it would make the registry fail
  ;; on a different machine. What IS ours, and stable, is that an
  ;; UNKNOWN name answers the empty sequence rather than raising or
  ;; inventing a value.
  :entails ((:evaluates "count(fn:environment-variable('NO_SUCH_VAR_XYZ'))" "0"))
  :implemented-by fn-ns:|environment-variable|
  :notes
  "The process environment is exposed as-is; we add nothing and hide
   nothing. F&O leaves a processor free to supply an empty set, and a
   security-conscious host might — this one does not, and says so here
   rather than leaving the answer to be discovered.

   The entailment deliberately pins the UNKNOWN-NAME behaviour and not
   the variable count. A count is true of a machine, not of an
   implementation, and a rule that fails when run somewhere else is
   measuring the wrong thing.")

(define-spec-rule :xpath31-implicit-timezone
  :spec :xpath31
  :section "2.1.2 Dynamic Context — the implicit timezone [appendix XPath entry 3] [appendix XQuery entry 3]"
  :quotes ("The implicit timezone is an implementation-defined value of type xs:dayTimeDuration")
  :options (:host-timezone :declared-utc)
  :ours :declared-utc
  :entails ((:evaluates "string(fn:implicit-timezone())" "PT0S"))
  :implemented-by fn-ns:|implicit-timezone|
  :notes
  "UTC, declared — PT0S, not the host's offset. This is the rule that
   would have caught a defect the hard way: the engine ONCE derived
   this from the host clock, which made a transformation's answers
   depend on where it ran. That fallback was deleted in d242357 and
   the chip recording it (task_6b5348c2) was found DEAD by the
   chip-staleness convention a day later.

   Written now because the entry exists and the choice is real, and
   because a declared constant with no check is exactly how the host
   fallback survived unnoticed the first time.")

(define-spec-rule :xslt30-known-documents-collections
  :spec :xslt30
  :section "5.3.1 Initializing the Static Context — statically known documents and collections (appendix F entry 7)"
  :quotes ("The set of statically known documents XP30 is implementation-defined"
           "The set of statically known collections XP30 is implementation-defined")
  :options (:preloaded-set :empty-unless-configured)
  :ours :empty-unless-configured
  :entails ((:evaluates "fn:doc-available('nonesuch.xml')" "false")
            (:evaluates "count(fn:collection())" "ERR:FODC0002"))
  :implemented-by fn-ns:|collection|
  :notes
  "Three entries, one decision: nothing is known until the caller
   supplies it. The observable is thin on purpose — `doc-available`
   answering FALSE rather than raising is what pins that an unknown
   document is absent and not an error, and the default collection's
   FODC0002 is what pins that none is configured.

   CHANGED 2026-10-07 (narrative qt3-frontier-2026-10): the default
   collection read as the EMPTY sequence here, while fn:uri-collection
   treated the same unconfigured default as ABSENT and raised FODC0002 —
   one engine, two answers. F&O 3.1 §14.6.3: FODC0002 \"if no URI is
   supplied and the value of the default collection is absent\"; QT3
   collection-901/903 (\"Unknown default collection\") expect it. Both
   functions now answer absent.

   The COMPANION F&O rule (:FO30-D-COLLECTION-DETERMINISM) carries NO
   entailments at all, because witnessing determinism needs a
   configured collection the guard cannot install. This one can at
   least witness the empty default, which is why the two are worth
   having side by side: same subject, different observable, neither
   sufficient alone.")

(define-spec-rule :xslt30-system-property
  :spec :xslt30
  :section "20.4.4 fn:system-property — no appendix F entry in the REC"
  :quotes ("Implementations must not define additional system properties in the XSLT namespace")
  :options (:no-additional-properties :additional-in-other-namespaces)
  :ours :no-additional-properties
  :entails ((:evaluates "string(fn:system-property('xsl:version'))" "3.0")
            (:evaluates "string(fn:system-property('xsl:vendor'))" "cl-xml-vocabularies")
            ;; The control: an unrecognised property must be the EMPTY
            ;; STRING, not an error and not a fabricated value. Without
            ;; it the rows above pass on an engine that answers
            ;; something for every name it is handed.
            (:evaluates "string(fn:system-property('xsl:no-such-property'))" ""))
  :implemented-by fn-ns:|system-property|
  :notes
  "THE REC REMOVED A CHOICE THE DRAFT OFFERED, which is why this rule
   changed shape in the 2026-08-29 migration and why it no longer
   carries an appendix F entry. The Last Call draft listed \"The values
   returned by the system-property function, and the names of
   additional properties\" as implementation-defined, entry 46. The
   Recommendation drops that entry and says instead:
   \"Implementations must not define additional system properties in
   the XSLT namespace.\" What remains open is other namespaces, which
   is what :OPTIONS now names.

   The values are ours and the NAMES we additionally recognise are
   ours; we add none at all, in any namespace. `xsl:version` answering
   3.0 is a conformance claim this rule now pins — an engine that
   silently reported 2.0 would change which backwards-compatible
   behaviour applies.

   The third row is the one that earns its place: an unrecognised
   property must answer the empty string. F&O requires exactly that,
   and it is the direction a permissive implementation gets wrong.")

(define-spec-rule :xslt30-extension-streamability
  :spec :xslt30
  :section "6.6.4 Streamable Templates / 19.8.4.2 Streamability of extension instructions / 19.8.5 Classifying Stylesheet Functions (appendix F entries 9, 25, 26)"
  :quotes ("Additional streamability categories for stylesheet functions may be defined by an implementation"
           "The posture and sweep of extension functions (and references to extension functions) and extension instructions are implementation-defined"
           "Additional streamability categories for stylesheet functions
             may be defined by an implementation")
  :options (:implementation-defined :none-added-general-rules-apply)
  :ours :none-added-general-rules-apply
  :entails (;; A motionless xsl:fallback under a streamable mode is
            ;; ACCEPTED and its body RUNS — the "1" is the fallback's
            ;; own output, so this witnesses both halves.
            (:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:ext='http://example.com/ext' version='3.0' extension-element-prefixes='ext'><xsl:mode streamable='yes'/><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><xsl:for-each select='a/b'><ext:thing><xsl:fallback><xsl:value-of select='1'/></xsl:fallback></ext:thing></xsl:for-each></xsl:template></xsl:stylesheet>"
             "<a><b>x</b><c>y</c></a>" "1")
            ;; THE DISCRIMINATOR. The same wrapper whose fallback body
            ;; consumes the streamed node TWICE is refused — so the
            ;; fallback's usage TRANSMITS through the extension
            ;; instruction. Under :IMPLEMENTATION-DEFINED the processor
            ;; could legally answer motionless here and accept it; that
            ;; is the option this cell rejects, and it is why the pair
            ;; above and below is an entailment where
            ;; `<xsl:mode streamable="yes"/> runs` was not.
            (:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:ext='http://example.com/ext' version='3.0' extension-element-prefixes='ext'><xsl:mode streamable='yes'/><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><xsl:for-each select='a'><ext:thing><xsl:fallback><xsl:value-of select='string-join(b)'/><xsl:value-of select='string-join(c)'/></xsl:fallback></ext:thing></xsl:for-each></xsl:template></xsl:stylesheet>"
             "<a><b>x</b><c>y</c></a>" "ERR:XTSE3430")
            ;; No xsl:fallback at all: classified STREAMABLE (no
            ;; XTSE3430 — the refusal is the DYNAMIC one), which is the
            ;; section's own Note.
            (:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:ext='http://example.com/ext' version='3.0' extension-element-prefixes='ext'><xsl:mode streamable='yes'/><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><xsl:for-each select='a/b'><ext:thing/></xsl:for-each></xsl:template></xsl:stylesheet>"
             "<a><b>x</b><c>y</c></a>" "ERR:XTDE1450"))
  :implemented-by nil
  :notes
  "THREE ENTRIES ASKING `does this implementation define its own X?`,
   and the answer to all three is NO — but for three different reasons,
   which is why the previous grouping no longer holds.

   THIS RULE USED TO SAY `:no-streamability-analysis`, and until
   a228703 (2026-09-07) that was true: posture and sweep were
   properties of an analysis the engine did not have, so the rule
   recorded itself as UNWITNESSED rather than dressed up, and argued —
   correctly for its day — that `<xsl:mode streamable=\"yes\"/>` running
   successfully witnesses nothing, because a genuinely streaming
   processor runs the same stylesheet too. The analysis landed that
   morning and the declaration became false the same day. Re-measured
   and re-declared here rather than patched: a :SECTION is a pointer,
   a :OURS is a claim.

   Its own closing sentence — `the day streamability analysis lands,
   the posture and sweep of extension instructions become a decision
   this entry already names` — is what made this arc findable.

   ENTRY 9 (XSLT 3.0 §6.6.4). Streamed processing MAY be initiated with an
   initial mode declared streamable, the initial match selection being
   supplied as a streamed document in an implementation-defined way.
   We supply no such way: a streamable initial mode is honoured and the
   source is an ordinary, fully-built tree. The analysis runs; the
   input does not stream. `xsl:source-document` is implemented and
   likewise does not stream.

   ENTRY 25 (XSLT 3.0 §19.8.4.2). Posture and sweep of extension functions and
   instructions are implementation-defined ONLY for a processor that
   RECOGNIZES them. We recognize none (:XSLT30-EXTENSION-MECHANISMS
   declares :NO-EXTENSIONS), so the section's SECOND branch governs and
   the general streamability rules decide — with the sequence
   constructors of any xsl:fallback children as an operand of usage
   transmission. So the entry is ANSWERED, not vacant: the spec hands a
   no-extension processor a determinate rule and we follow it.

   The three entailments are that rule, measured with controls
   2026-09-07. A motionless fallback is accepted and its body runs; the
   SAME wrapper whose fallback consumes the streamed node twice is
   refused XTSE3430 — which is what shows the fallback TRANSMITS rather
   than hiding behind a motionless wrapper; and with no fallback at all
   the construct is classified streamable and fails only DYNAMICALLY,
   XTDE1450, which is the section's own Note. THAT PAIR IS THE
   DISCRIMINATION the note above said was unavailable: under
   :IMPLEMENTATION-DEFINED a processor may answer motionless for the
   consuming case and accept it, so the cell can fail under the
   rejected option — the property `the stylesheet runs` never had.

   ENTRY 26 (XSLT 3.0 §19.8.5). No additional streamability categories. The
   engine recognises exactly the section's seven and reads anything
   else — including a category in an implementation-defined namespace,
   which is what the section anticipates — as unclassified. Measured:
   `streamability=\"ex:mine\"` and a bare unknown value both behave
   exactly as `unclassified` does.

   NOT ENTRY 9, THOUGH IT READS LIKE IT: `*stream-extensions*`
   (src/xslt/streamability.lisp) is cited at XSLT 3.0 §19.10 Streamability
   Guarantees — latitude in the RULES, not an additional CATEGORY and
   not a way of supplying streamed input. Two extensions are declared
   there and they belong to whatever rule covers that section, not to this
   one.")

;;; ------------------------------------------------------------------
;;; Appendix F, the remainder — 52 entries, 16 rules, coverage 61/61
;;; ------------------------------------------------------------------
;;;
;;; THE HARNESS BOUNDARY IS THE STORY OF THIS TRANCHE. Appendix D's
;;; entries are mostly about FUNCTIONS, which an expression evaluator
;;; can call; appendix F's are mostly about STYLESHEET PROCESSING —
;;; invocation, module resolution, serialization, modes, packages —
;;; which it cannot. Every choice below was MEASURED, several through
;;; real transforms; but a `:evaluates` row can only carry the ones an
;;; XPath expression reaches, so many rules here record their
;;; measurement in the note and carry no entailment.
;;;
;;; That asymmetry is declared rather than hidden, because the
;;; alternative — an entailment that tests something adjacent and
;;; passes — is the shape this registry exists to refuse. Where a
;;; measurement needed a stylesheet, the note says so and says what it
;;; found.
;;;
;;; TWO DEFECTS FOUND WHILE MEASURING, both chipped, neither dressed as
;;; a choice: an unimplemented extension instruction is copied to the
;;; output where XSLT 3.0 §23 requires XTDE1450, and an unknown
;;; xsl:sort data-type surfaces a raw CL CASE-FAILURE rather than a
;;; coded error.

(define-spec-rule :xslt30-static-type-errors
  :spec :xslt30
  :section "2.14 Error Handling (appendix F entry 45) [appendix XPath entry 12] [appendix XQuery entry 22]"
  :quotes ("It is implementation-defined whether type errors are signaled statically")
  :options (:statically :dynamically)
  :ours :dynamically
  :entails ((:evaluates "1 + 'x'" "ERR:XPTY0004"))
  :implemented-by nil
  :notes
  "Type errors are raised when the expression is EVALUATED, not when
   the stylesheet is compiled. The discriminator is a type error on a
   branch that never executes: under static signalling the stylesheet
   is refused regardless, under dynamic signalling it runs. Measured
   2026-08-28 through xsl:choose with a false test — the transform
   returned `ok`, so this engine is dynamic.

   THE ENTAILMENT HERE IS THE WEAKER ONE, and that is stated rather
   than hidden: an XPath expression can witness that the error IS
   XPTY0004, but not that it was deferred, because the guard evaluates
   expressions rather than compiling stylesheets. The discriminating
   observation lives in this note and in the arc, not in a row.")
(define-spec-rule :xslt30-backwards-compatible
  :spec :xslt30
  :section "3.9 Backwards Compatible Processing (appendix F entries 36, 46)"
  :quotes ("It is implementation-defined whether an XSLT 3.0 processor supports backwards compatible behavior")
  :options (:supported :not-supported)
  :ours :supported
  ;; THE PAIR IS THE DISCRIMINATOR, and neither row means anything
  ;; alone: one expression, two version declarations, opposite
  ;; answers. `(1,2)` takes the first item under 1.0 rules and the
  ;; whole sequence under 3.0, so a processor that dropped
  ;; backwards-compatible behaviour would return "1 2" for both and
  ;; fail the first row while still passing the second.
  :entails ((:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='1.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><out><xsl:value-of select='(1,2)'/></out></xsl:template></xsl:stylesheet>"
             "<doc/>" "<out>1</out>")
            (:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><out><xsl:value-of select='(1,2)'/></out></xsl:template></xsl:stylesheet>"
             "<doc/>" "<out>1 2</out>"))
  :implemented-by nil
  :notes
  "BACKWARDS-COMPATIBLE BEHAVIOUR IS SUPPORTED, measured: a stylesheet
   declaring version='1.0' evaluates `<xsl:value-of select='(1,2)'/>`
   to `1` — the 1.0 rule of taking the first item — where the same
   stylesheet at version='3.0' yields `1 2`. One expression, two
   versions, opposite answers: that is what makes the support real
   rather than claimed.

   NO ENTAILMENT, because the observation needs two STYLESHEETS and
   this guard evaluates XPath expressions. The same boundary as entry
   5's, and it recurs across this appendix: XSLT's choices are mostly
   about stylesheet processing, while the guard's instrument is an
   expression evaluator. Recorded as a limit of the harness, not
   dressed up as coverage.")
(define-spec-rule :xslt30-xsl-number-localization
  :spec :xslt30
  :section "12.4 Number to String Conversion Attributes (appendix F entries 29, 30, 31)"
  :quotes ("There may be implementation-defined upper bounds on the numbers that can be formatted"
           "There may be implementation-defined upper bounds on the numbers that can be formatted"
           "The combinations of languages and numbering sequences recognized by the xsl:number instruction")
  :options (:decimal-only :plus-alphabetic-and-roman)
  :ours :plus-alphabetic-and-roman
  :entails ((:evaluates "fn:format-integer(4,'i')" "iv")
            (:evaluates "fn:format-integer(4,'I')" "IV")
            (:evaluates "fn:format-integer(4,'a')" "d")
            (:evaluates "fn:format-integer(1234,'1')" "1234"))
  :implemented-by fn-ns:|format-integer|
  :notes
  "Four entries, one decision, and it is the SAME decision F&O
   appendix D entries 15-20 record for fn:format-integer — xsl:number
   and fn:format-integer share the numbering machinery, so a sequence
   supported by one is supported by the other. The entailments go
   through fn:format-integer because that is what an expression can
   reach; the xsl:number spelling was measured separately (format='i'
   -> iv, 'I' -> IV, 'a' -> d).

   NO UPPER BOUND (entry 33): xs:integer is a bignum, the same fact
   :xslt30-value-space-limits declares.

   THE LANGUAGE SET IS EMPTY IN THE SENSE THAT MATTERS (entry 34), and
   this is a measured negative rather than an assumption: `format='w'`
   with lang='en' answers `4`, not `four`, and lang='fr' likewise. Word
   numbering is not implemented in ANY language, so `the set of
   languages for which numbering is supported` is best read here as
   the digits-and-letters sequences only.")
(define-spec-rule :xslt30-sort-collations
  :spec :xslt30
  :section "13.1.3 Sorting Using Collations / 13.4 The Unicode Collation Algorithm (appendix F entries 5, 32, 33, 34, 35)"
  :quotes ("The facilities for defining collations and allocating URIs to identify them are largely implementation-defined")
  :options (:support-all-uris :support-a-declared-set)
  :ours :support-a-declared-set
  :entails ((:evaluates "fn:default-collation()" "http://www.w3.org/2005/xpath-functions/collation/codepoint")
            (:evaluates "fn:compare('a','b')" "-1")
            (:code-owed "FOCH0002")
            (:code-owed "XTDE1035"))
  :implemented-by cl-xml-vocabularies/collation:parse-collation-uri
  :notes
  "Four entries hang off one decision, the same one F&O appendix D
   entries 24/26/43 record: a DECLARED set of collations, so
   FOCH0002 is owed for anything outside it.

   When xsl:sort carries none of collation, lang or case-order (entry
   39), the collation is the default collation — codepoint here, which
   the first entailment pins. That is why the F&O rule and this one
   are not redundant: they name the same set from the function side
   and the instruction side, and an engine that changed one without
   the other would break exactly one of them.

   ONE DECLARED SET, TWO CODES. The resolver decides recognition once;
   what differs is who asked. A function gets FOCH0002, xsl:sort gets
   XSLT 3.0 §13.1's @xtde1035 XTDE1035 — same condition, translated at the single point
   xsl:sort resolves a collation (REQUIRE-RECOGNISED-SORT-COLLATION)
   rather than at every caller. Both codes are entailed above, so
   losing either translation fails this rule.")
(define-spec-rule :xslt30-document-media-types
  :spec :xslt30
  :section "20.1 fn:document (appendix F entry 6)"
  :quotes ("the media types that are supported")
  :options (:many-media-types :xml-only)
  :ours :xml-only
  :entails ((:evaluates "fn:doc-available('nosuch.xml')" "false")
            (:code-owed "FODC0002"))
  :implemented-by fn-ns:|doc|
  :notes
  "Which media types fn:document recognises, and how a fragment
   identifier is interpreted for each, is ours: we recognise XML and
   nothing else, and a retrieval failure is FODC0002 — measured
   through xsl:value-of select='count(document(...))' on a missing
   file.

   `doc-available` answering FALSE rather than raising is the
   companion observable, and it is the one that distinguishes `absent`
   from `broken`.")
(define-spec-rule :xslt30-messages-assertions
  :spec :xslt30
  :section "23.1 Messages / 23.2 Assertions (appendix F entries 11, 49)"
  :quotes ("The destination and formatting of messages written using the xsl:message instruction"
           "The detail of any external mechanism allowing a processor to enable or disable checking of assertions is implementation-defined")
  :options (:standard-error :log :discard)
  :ours :standard-error
  :entails ()
  :implemented-by "cl-xml-vocabularies/xslt::exec-assert"
  :notes
  "The destination and formatting of xsl:message output is ours, and
   so is the mechanism that enables or disables xsl:assert: the special
   XSLT::*XSL-ASSERTIONS-ENABLED*, which EXEC-ASSERT reads. It is T for a
   transformation the engine runs itself, fn:transform binds it from its
   enable-assertions option, and a host binds it as the XSLT 3.0 test
   driver does for enable_assertions (internal record of 2026-11-09 S2; until then this note
   said `we provide none'). XSLT 3.0 §23.2 also says `By default,
   assertions are disabled': the engine's own default is the other way,
   a choice internal record of 2026-11-09 left to David (its QUESTIONS).

   MEASURED, NOT ENTAILED: a transform containing xsl:message returns
   its result unchanged, and one containing a passing xsl:assert does
   likewise. Both observations need a stylesheet, which is this
   guard's standing boundary in this appendix. The RETURN VALUE being
   unaffected is the property worth having — a message that consumed
   or altered the result would be wrong however it was formatted, the
   same argument :FO30-D-TRACE-DESTINATION makes for fn:trace.")
(define-spec-rule :xslt30-serialization-defaults
  :spec :xslt30
  :section "26 Serialization (appendix F entries 40, 44) [appendix XPath entry 13] [appendix E entry 54] [appendix XQuery entries 14, 15, 23, 24]"
  :quotes ("The default value of the encoding attribute of the xsl:output element is implementation-defined"
           "Where the encoding is UTF-8, the default for the byte-order-mark attribute is implementation-defined")
  :options (:utf-8 :other-encoding)
  :ours :utf-8
  :entails ()
  :implemented-by cl-xml-vocabularies/dom::piece-to-xml-octets
  :notes
  "The default output encoding is UTF-8 and the default byte-order-mark
   is `no`, both measured from the serialised result of a transform.

   THE POINTER WAS WRONG FOR A DAY, and the way it was wrong is worth
   keeping: this rule first named `serialize-xml`, the cxml-stp
   backend's serializer — a function in the OPTIONAL xslt-stp system,
   loaded by nothing in the default graph, reached only under
   `:result-sink :tree`. The measurement above went through the piece
   serializer, so the pointer and the measurement named different
   doors. And the guard still passed, because the TEST system declares
   xslt-stp as its own dependency for STP boundary interop — in the
   gate image the symbol resolves and has a caller. A pointer into an
   optional system can pass the liveness check on the strength of a
   dependency the default graph does not have (found by resolving it
   in an image withOUT the test system, 2026-08-28 review).
   PIECE-TO-XML-OCTETS is the door a default transform actually exits
   through, and its `(encoding \"UTF-8\")` keyword default is the
   answer to entry 55.

   TWO OBSERVATIONS RECORDED HERE THAT ARE NOT CHOICES, and they are
   the reason this rule carries no entailment claiming conformance:
   an explicit `<xsl:output encoding='iso-8859-1'/>` still produced a
   declaration reading UTF-8, and `byte-order-mark='yes'` produced no
   mark. Whether those are serializer gaps or an artifact of returning
   a Lisp string rather than octets was NOT established here, so they
   are chipped rather than asserted — the entry asks about the
   DEFAULT, which is answerable, and the handling of an explicit
   non-default value is a different question this rule does not
   pretend to settle.")
(define-spec-rule :xslt30-disable-output-escaping
  :spec :xslt30
  :section "26.2 Disabling Output Escaping (appendix F entry 38)"
  :quotes ("It is implementation-defined whether, and under what circumstances, disabling output escaping is supported")
  :options (:supported :not-supported)
  :ours :supported
  ;; d-o-e is HONOURED when the final result is serialized: the markup
  ;; comes out as written. Under :not-supported this row would read
  ;; <out>&lt;b/&gt;</out>.
  :entails ((:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><out><xsl:value-of select=\"'&lt;b/&gt;'\" disable-output-escaping='yes'/></out></xsl:template></xsl:stylesheet>"
             "<doc/>" "<out><b/></out>"))
  ;; the XSLT layer loads after this file: %WITH-DISABLE-ESCAPING and
  ;; EXEC-DISABLE-ESCAPING (src/xslt), named in the notes
  :implemented-by nil
  :notes
  "SUPPORTED since 2026-10-06 (narrative xslt30-skips-2026-10). It was
   :NOT-SUPPORTED, which the entry permits, until David asked for the
   disabling_output_escaping cases. The final result tree carries the
   section's disable-escaping property per text record (PD-RAW-TEXT); the
   serializers write it unescaped and outside CDATA. Implemented by
   XSLT::%WITH-DISABLE-ESCAPING (compile) and XSLT::EXEC-DISABLE-ESCAPING
   (run); a copy carries the property (PB-COPY-TEXT-OR-COMMENT,
   %O-COPY-TEXT). The request is
   ignored in temporary output state and by every sink that is not a
   final result being serialized (the sink protocol's default), as the
   section requires.")

(define-spec-rule :xslt30-mode-warnings
  :spec :xslt30
  :section "6.6.1 Declaring Modes (appendix F entries 47, 48) [appendix XPath entry 4] [appendix XQuery entry 4]"
  :quotes ("The default values for the warning-on-no-match and warning-on-multiple-match attributes")
  :options (:warn-by-default :silent-by-default)
  :ours :silent-by-default
  ;; warning-on-no-match='yes' is ACCEPTED — no XTSE0090 — and still
  ;; produces nothing, which is a sharper witness for :silent-by-default
  ;; than a bare no-match would be: the attribute asking for the
  ;; warning is honoured syntactically and ignored in effect. PINS THE
  ;; RESULT, not a message channel; a processor that warned on stderr
  ;; would still pass this, and the note says so rather than the
  ;; entailment pretending otherwise.
  :entails ((:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:mode warning-on-no-match='yes'/><xsl:template match='/'><out><xsl:apply-templates select='nosuch'/></out></xsl:template></xsl:stylesheet>"
             "<doc><a/></doc>" "<out/>"))
  :implemented-by nil
  :notes
  "Silent. A template rule that matches nothing invokes the built-in
   rule without a warning, and the form of any warning is moot while
   none is produced. Measured through a transform whose
   xsl:apply-templates selects an absent node: the result is the
   surrounding text, unannotated.")
(define-spec-rule :xslt30-packages
  :spec :xslt30
  :section "3.5 Packages (appendix F entry 4)"
  :quotes ("It is implementation-defined how a package is located given its name and version")
  :options (:resolver-configured :no-resolution)
  :ours :no-resolution
  ;; THE TWO HALVES OF ONE ANSWER: a package SUPPLIED as the stylesheet
  ;; root runs, and a package NAMED by xsl:use-package cannot be found
  ;; — which is what ":no-resolution" means. A resolver-configured
  ;; processor would satisfy the second row instead of refusing it.
  :entails ((:transforms
             "<xsl:package xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0' name='http://x/p' package-version='1.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:mode/><xsl:template match='/'><out>p</out></xsl:template></xsl:package>"
             "<doc/>" "<out>p</out>")
            (:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:use-package name='http://x/p' package-version='1.0'/><xsl:template match='/'><out>u</out></xsl:template></xsl:stylesheet>"
             "<doc/>" "ERR:XTSE3000")
            (:code-owed "XTSE3000"))
  :implemented-by nil
  :notes
  "xsl:package IS implemented as a stylesheet root — measured, a
   package with a template produces its result — but NO MECHANISM
   LOCATES a package by name and version, and none locates the source
   or executable code of one. So the answer to entries 6 and 7 is that
   the question does not arise: a package must be supplied, never
   found.

   Entry 8 (how XQuery library packages reconcile differing static
   contexts) does not arise either, XQuery library packages not being
   supported. Recorded together because they are one absence, and an
   absence with three entries pointing at it is worth one honest rule
   rather than three hollow ones.")
(define-spec-rule :xslt30-extension-mechanisms
  :spec :xslt30
  :section "24 Extensibility and Fallback (appendix F entries 15, 16, 17, 18, 19, 23, 27, 28) [appendix XPath entries 10, 14] [appendix XQuery entries 12, 16, 20, 25]"
  ;; The first quote is FRAGMENT-SCOPED: (fragment text) is checked
  ;; inside the section the fragment resolves to (#extension is XSLT 3.0
  ;; §24 Extensibility and Fallback), not anywhere in the document — the
  ;; rung above a verbatim quote, added 2026-09-04 with the XLink-shaped
  ;; citations; the second stays document-wide, as most quotes may.
  :quotes ('("extension" "This specification does not define any mechanism for creating or binding implementations of extension")
           "The way in which external objects are represented in the type system is implementation-defined")
  :options (:extensions-provided :no-extensions)
  :ours :no-extensions
  :entails ((:evaluates "count(fn:function-lookup(xs:QName('fn:nonesuch'),1))" "0")
            ;; XSLT 3.0 §24.2.3's @no-extensions-consequence consequence of :no-extensions, owed since
            ;; 81ce8cb implemented the fallback mechanism: an
            ;; extension instruction with no xsl:fallback children
            ;; raises XTDE1450. Pinned the same way the sort rule
            ;; pins its codes — a revert to copying the element
            ;; through to the output un-declares the code and fails
            ;; here.
            (:code-owed "XTDE1450"))
  :implemented-by nil
  :notes
  "NO EXTENSION MECHANISM, which the specification anticipates by
   defining none itself. A call to a function in an unbound namespace
   raises XPST0017, measured; there are therefore no external objects
   to represent in the type system (entry 51), no dynamic context
   available within extension functions (entry 25). The extension
   functions in the static context of an xsl:evaluate target expression
   (entry 30) are those of the systems loaded — an API host's declared
   functions, XQUF's fn:put while its system is loaded — declared as their
   own choice, :XSLT30-EVALUATE-EXTENSION-FUNCTIONS (decision of 2026-12-07,
   internal record of 2026-12-07; until then this note said there were none).

   THE FALLBACK MECHANISM IS IMPLEMENTED, and finding that it was not
   is what entry 4 bought. Until 2026-08-28 an element in a namespace
   named by extension-element-prefixes was COPIED TO THE OUTPUT as a
   literal result element: the compiler's body dispatch was a two-way
   branch, XSLT-namespace or literal, with no notion of an extension
   instruction at all. XSLT 3.0 §24.2.3 @requires-fallback requires the xsl:fallback
   children to run, and err:XTDE1450 when there are none — measured,
   neither happened, and xsl:fallback itself raised
   `not a recognized XSLT element`. (That sentence, and this rule's own
   :section, carried the Last Call draft's numbering until 2026-09-07 —
   left behind by the draft-to-REC registration of 2026-08-29. The
   superseded numbers are in narrative/xslt30-rec-registration-2026-09,
   deliberately NOT repeated here: a §-token written in prose IS a
   citation to the extractor, whatever the sentence around it means,
   and naming the old number cost this arc a citation-targets failure
   for a section XPath 3.1 does not have.)

   Now: extension namespaces are resolved from BOTH spellings
   (`extension-element-prefixes` on an XSLT element,
   `xsl:extension-element-prefixes` on a literal one), accumulated
   across ancestors rather than shadowed; fallback children are
   compiled as an ordinary sequence constructor; and a standalone
   xsl:fallback whose parent IS available compiles to nothing, per
   XSLT 3.0 §24.2.3 @five-dispatch-sites. The five body-dispatch sites that each wrote the two-way
   branch by hand now share ONE door — the per-door split this
   codebase keeps repairing, closed before it could open a sixth time.

   The choice itself is unchanged and is what the entry asks about: NO
   extension mechanism is supplied, so every extension instruction is
   unavailable. What changed is that being unavailable now behaves the
   way the specification says.")

(define-spec-rule :xslt30-evaluate-extension-functions
  :spec :xslt30
  :section "10.4.1 Static context for the target expression (appendix F, its xsl:evaluate entry)"
  ;; the first quote FRAGMENT-SCOPED to XSLT 3.0 §10.4.1's own list of the
  ;; target's function signatures; the second is appendix F's checklist row
  :quotes ('("evaluate-static-context" "An implementation-defined set of extension functions.")
           "The set of extension functions available in the static context for the target expression of xsl:evaluate is implementation-defined")
  :options (:none :loaded-systems)
  :ours :loaded-systems
  ;; what the choice owes in ANY image: a target calling a function no
  ;; loaded system offers is refused, XTDE3160. Which side fn:put is on
  ;; depends on the image — the label image's run-all has xquery-update on by
  ;; the time this suite runs (internal record of 2026-12-07 S2: function-lookup of fn:put#2
  ;; answered 1 there, 0 in a bare impl image) — so the pins hold it, each
  ;; in an image of known state: engine-gap-regressions' (off) and
  ;; qt4-extension-pins' child (on)
  :entails ((:code-owed "XTDE3160"))
  :implemented-by static-function-resolvable-p
  :notes
  "WHAT IS LOADED IS WHAT IS OFFERED (decision of 2026-12-07, internal record of 2026-12-07). The
   extension functions in the static context of an xsl:evaluate target are
   exactly those of the systems loaded in the image: the static walk
   (%REFUSE-TARGET-CALL, internal record of 2026-12-07) asks STATIC-FUNCTION-RESOLVABLE-P,
   which asks the declared channel (an API host's
   REGISTER-DECLARED-FUNCTION-PROVIDER) and the optional extensions'
   channel (*EXTENSION-FUNCTION-PROVIDERS*). XQUF 3.0's fn:put is offered
   only while cl-xml-vocabularies/xquery-update is loaded and on
   (*LOADED-EXTENSIONS*): then a target calling it, evaluated or not,
   compiles; otherwise the call is XPST0017 in the target and so XTDE3160
   (internal record of 2026-12-07 cells E25, E26: 2 loaded, XTDE3160 not; internal record of 2026-12-07's E25).
   No user mechanism adds others beyond those two channels, and a target
   sees no stylesheet-level extension declaration — this engine has none
   (:XSLT30-EXTENSION-MECHANISMS). Pinned both ways:
   TEST-PLAN-0860-EVALUATE-EXTENSION-SET-ABSENT in engine-gap-regressions
   (the gate's image), TEST-PLAN-0860-EVALUATE-EXTENSION-SET-LOADED in
   qt4-extension-pins (the child that loads the extensions).")

(define-spec-rule :xslt30-stylesheet-vocabulary
  :spec :xslt30
  :section "3.7 Stylesheet Element / 3.11 Combining Stylesheet Modules — stylesheet vocabulary and module resolution (appendix F entries 6, 20, 21, 22)"
  :quotes ("The set of namespaces that are specially recognized by the implementation"
           "It is implementation-defined what forms of URI reference are acceptable in the href attribute of the xsl:include and xsl:import elements"
           "An implementation may define mechanisms, above and beyond xsl:import-schema")
  :options (:vendor-namespaces :none-recognized)
  :ours :none-recognized
  :entails ((:evaluates "fn:default-collation()" "http://www.w3.org/2005/xpath-functions/collation/codepoint"))
  :implemented-by nil
  :notes
  "Six entries, one posture: we recognise no vendor namespaces, define
   no user-data semantics beyond ignoring them, add no schema-component
   mechanism beyond xsl:import-schema, and resolve xsl:include and
   xsl:import URIs as ordinary relative references against the module's
   base URI.

   MEASURED for entries 10 and 11: a top-level element in an unknown
   namespace is IGNORED, and the stylesheet runs — which is what the
   specification requires of a user-defined data element and what an
   implementation that `specially recognized` its namespace would not
   do.

   Entry 9's default-collation attribute is honoured; the entailment
   pins the resulting default, though it cannot discriminate a
   honoured attribute from the standing default while both name the
   codepoint collation — said rather than left implied.")
(define-spec-rule :xslt30-collection-context
  :spec :xslt30
  :section "5.3 The Static and Dynamic Context — collections in the XPath context (appendix F entry 8)"
  :quotes ("The statically known default collection type XP30 is implementation-defined")
  :options (:declared-type :node-star)
  :ours :node-star
  ;; No default collection is configured, and an ABSENT default is
  ;; FODC0002 (F&O 3.1 §14.6.3) — see :XSLT30-KNOWN-DOCUMENTS-COLLECTIONS.
  :entails ((:evaluates "count(fn:collection())" "ERR:FODC0002"))
  :implemented-by fn-ns:|collection|
  :notes
  "The statically known default collection type is node()*, the
   specification's own default, and we offer NO user option relaxing
   the stability requirement for fn:doc or fn:collection (entry 22) —
   the same answer :FO30-D-COLLECTION-DETERMINISM gives from the F&O
   side, where it carries no entailment at all. This one can at least
   pin the unconfigured default collection — absent, FODC0002, since
   2026-10-07 (it read as empty before; see
   :XSLT30-KNOWN-DOCUMENTS-COLLECTIONS).")
(define-spec-rule :xslt30-xml-id-normalization
  :spec :xslt30
  :section "11.9.1 Shallow Copy (appendix F entry 37)"
  :quotes ("If an xml:id attribute that has not been subjected to attribute value normalization is copied")
  :options (:normalize-on-copy :copy-verbatim)
  :ours :copy-verbatim
  ;; Since 2026-10-07 the PARSER normalises xml:id (an xml:id processor),
  ;; so the source attribute is already `a' before any copy: the copy
  ;; choice has no unnormalised xml:id left to act on. The row pins that.
  :entails ((:transforms
             "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:output method='xml' omit-xml-declaration='yes'/><xsl:template match='/'><xsl:apply-templates/></xsl:template><xsl:template match='e'><xsl:copy><xsl:copy-of select='@*'/></xsl:copy></xsl:template></xsl:stylesheet>"
             "<e xml:id='  a  '/>" "<e xml:id=\"a\"/>"))
  :implemented-by nil
  :notes
  "VACUOUS SINCE 2026-10-07 (narrative qt3-frontier-2026-10). The
   parser is now an xml:id processor (%XML-ID-NORMALIZED) and XSLT 3.0 §11.3 has
   every CONSTRUCTED xml:id normalised (%CONSTRUCTED-ATTRIBUTE-VALUE), so
   no xml:id `that has not been subjected to attribute value
   normalization' exists to be copied. The choice below still stands —
   a copy does not normalise — but has nothing to act on. Decided by
   David over an index-only fix and a raw-bytes enclave: the copy blits
   pass every accessor, so only a value fixed at parse is one value
   everywhere. QT3 fn-doc-37 had matched neither of its answers.

   Before: an xml:id attribute is copied VERBATIM, without applying the
   normalization the XML ID specification would impose — measured:
   `xml:id='  a  '` survived a shallow copy with its spaces intact.

   The entry makes this explicitly implementation-defined, so verbatim
   copying is conformant. Declared because the alternative is
   plausible enough that a reader might assume it.")
(define-spec-rule :xslt30-sort-data-type
  :spec :xslt30
  :section "13.1.2 Comparing Sort Key Values (appendix F entry 24)"
  :quotes ("If the data-type attribute of the xsl:sort element has a value other than text or number")
  :options (:extended-types :refuse)
  :ours :refuse
  :entails ((:code-owed "XTSE0020")
            (:code-owed "XTDE0030"))
  :implemented-by "cl-xml-vocabularies/xslt::xsl-sort-attribute-valid-p"
  :notes
  "A data-type outside text|number is REFUSED rather than given an
   extended meaning, which the entry permits. The refusal is now
   CODED, and which code depends on when the value became knowable:
   XTSE0020 for a literal, XTDE0030 for an AVT whose effective value
   is only known once the sort runs. Both are entailed above, so a
   revert to an uncoded refusal fails this rule.

   WHAT THE CHIP GOT WRONG, and it is worth keeping. It reported
   `data-type='urn:x'` surfacing a raw CL CASE-FAILURE and asked for a
   code (task_fbe7d68d [observed =f034d11]). Coding it was the smaller
   half. The corpus cases actually hitting that ECASE were sort-012
   and sort-041, whose stylesheets are VALID — `data-type='{$typer}'`,
   an attribute value template XSLT 3.0 §13.1 @declares-an-avt declares and this engine did not
   implement. Coding the refusal alone would have turned two valid
   stylesheets from a crash into a conformant-looking ERROR, which is
   harder to notice than the crash was. A crash and a refusal look
   alike from outside; before coding a refusal, ask whether the input
   was valid.")
(define-spec-rule :xslt30-outside-the-harness
  :spec :xslt30
  :section "Processor invocation and result delivery (appendix F entries 1, 2, 3, 10, 12, 13, 14) [appendix XPath entry 5] [appendix XQuery entry 5]"
  :quotes ("The way in which an XSLT processor is invoked"
           "The way in which the results of the transformation are delivered to an application")
  :options (:some-invocation-and-delivery-mechanism)
  :ours :host-language-defined
  :entails ()
  :implemented-by nil
  :notes
  "NINE ENTRIES THAT THIS REGISTRY CANNOT WITNESS, gathered into ONE
   rule so that appendix F reaches 61 of 61 with an honest boundary
   rather than a silent gap.

   They ask how a processor is invoked, how parameter values and the
   source document are supplied, how a base output URI is established,
   how results are delivered, what restrictions apply to secondary
   result URIs, and whether the processor works with the streaming or
   serialization conformance features. Every one is a property of the
   HOST APPLICATION's contract with the engine — `xslt:transform` and
   `xslt:transform-string` in this case — and none is observable from
   an XPath expression or a stylesheet.

   ONE RULE, NOT NINE, and not zero. Nine rules each carrying no
   entailment and no implementation site would be nine checklist
   boxes; omitting them would leave the appendix silently 52/61.
   Naming them together says exactly what is true: these are real
   choices, made by whoever embeds this engine, and outside what a
   spec-rule can check.")

(define-spec-rule :xquery31-3.21-not-known-attribute-untyped-atomic
  :spec :xquery31
  :section "3.21 Validate Expressions"
  :quotes ("any attribute information items whose validity property is notKnown are
            converted into attribute nodes with type annotation xs:untypedAtomic"
           '("id-validate" "any element information items whose validity property is notKnown
            are converted into element nodes with type annotation xs:anyType"))
  ;; The general rule and its refinement, the two readings of one PSVI fact.
  :options (:xs-untypedatomic :xs-anysimpletype)
  :ours :xs-untypedatomic
  ;; A lax validate with no schema: the element and its attribute are both
  ;; notKnown. xs:untypedAtomic derives from xs:anySimpleType, so the
  ;; discriminating test is the narrower annotation, and an engine that
  ;; read XDM's sentence (xs:anySimpleType) answers false to it.
  :entails ((:queries "(validate lax { document { <a b='1'/> } })/a/@b instance of attribute(*, xs:untypedAtomic)"
                      "true")
            (:queries "(validate lax { document { <a b='1'/> } })/a instance of element(*, xs:anyType)"
                      "true"))
  :implemented-by "cl-xml-vocabularies/xquery::eval-validate"
  :notes
  "A REFINEMENT BOOKED, NOT A DEPARTURE (internal record of 2026-12-07, decision of 2026-12-07; rule
   1495(b)). The general rule is XDM 3.1 §3.3.1.1 Element and Attribute
   Node Types, spec:xdm-31#PSVI2NodeTypes `The [validity] property exists
   and is \" notKnown \", the schema type of an element is xs:anyType and
   the type of an attribute is xs:anySimpleType.' (XDM 4.0's
   spec:xdm-40#PSVI2NodeTypes “Element and Attribute Node Types” says the
   same). Every host
   language that validates refines it for the attribute, and says so in its
   own sentence: XQuery 3.1 §3.21 (quoted above, citing the XDM section `as
   described in'), F&O 4.0's spec:fn-40#xsd-validation (the same sentence,
   for fn:xsd-validator and the xsd-validation option of fn:doc and
   fn:parse-xml) and XSLT 3.0 §25.4.1.1,
   spec:xslt-30#validating-using-validation-attribute `Any nodes whose
   validation outcome is a validity property of notKnown are annotated as
   xs:anyType in the case of an element, and xs:untypedAtomic in the case of
   an attribute.' This engine reads the host's sentence, which is the more
   specific and the one each entry point states: a lax notKnown attribute
   is xs:untypedAtomic at every door — the validator never annotates an
   attribute no declaration governs (XSD::NOTE-LAX-ATTRIBUTE-CONSTRAINTS
   assesses only the declared ones), and the switch internal record of 2026-12-06 and internal record of 2026-12-07
   bind (XSD:*ANNOTATE-NOT-KNOWN-ELEMENTS*) is the element's alone.

   OBSERVED BY NO W3C CASE: internal record of 2026-12-07's census found nine QT3/QT4 cases that
   reach such an attribute and none that asserts its annotation, so no
   catalogue booking carries this; the rule and its entailments do, beside
   TEST-PLAN-0849-NOT-KNOWN-VALIDATE's attribute cells (engine-gap-
   regressions), which pin it at each door. David's ruling: decision of 2026-12-07
   (internal record of 2026-12-07's question 1), yes.")
