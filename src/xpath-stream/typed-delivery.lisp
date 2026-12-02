;;;; typed-delivery.lisp — the consumer's DEMAND, routed to the bytes.
;;;;
;;;; David's observation (2026-08-20): a consumer usually knows what
;;;; kind of value it wants before it looks at one — `<xsl:variable
;;;; select="w:t[1]" as="xs:integer"/>` says so outright, and an
;;;; arithmetic operator says it implicitly. That demand is known at
;;;; COMPILE time, earlier than a schema and far earlier than any
;;;; learned statistic, and it costs nothing to obtain.
;;;;
;;;; What it buys, on the streaming path only: the borrowed bytes go
;;;; straight to the demanded type with no string in between.
;;;;
;;;; WHY ONLY THE STREAMING PATH. Measured first, built second
;;;; (narrative streamed-executor-2026-08). On the SCAFFOLD path the
;;;; same idea has a ceiling of 0.08% of a transform, because
;;;; `sd-content-at` memoises the decoded string per record — 14.0 M
;;;; cache hits across XT-Speedo, so by the time anyone asks for a
;;;; number the string already exists. A cache had already won that
;;;; fight, paid for in memory. The event path has no cache to win it:
;;;; a run is borrowed and discarded. Isolated, over the 81,629 numeric
;;;; runs of the corpora:
;;;;
;;;;     string + parse-xnum   9.3 ms/rep   20.38 MB/rep
;;;;     demand -> bytes       2.9 ms/rep    0.28 MB/rep
;;;;
;;;; 3.2x the time, 73x the garbage. The allocation is the half that
;;;; matters: bounded memory is the whole premise of streaming, and
;;;; 20 MB of per-pass garbage is not bounded in any useful sense.
;;;;
;;;; ══ THE GOVERNING INVARIANT ══
;;;;
;;;;   The fast path may only ever return an answer the SLOW path
;;;;   would also return. When it cannot be sure, it DECLINES, and
;;;;   the caller runs the ordinary decode-and-parse.
;;;;
;;;; This is what keeps a performance change from becoming a semantics
;;;; change, and it is not decoration — it is load-bearing twice here:
;;;;
;;;;   - XNUM:PARSE-XNUM returns a DOUBLE-FLOAT for a decimal lexical
;;;;     form, not a decimal object. An earlier draft of this code
;;;;     built an XPATH-DECIMAL and the benchmark's counts matched
;;;;     anyway, because counting how many values were produced cannot
;;;;     see that they were the wrong values.
;;;;   - Digits beyond 2^53 cannot be turned into a double by
;;;;     accumulate-then-divide without double rounding, so those
;;;;     DECLINE. Within 2^53 both operands are exactly representable
;;;;     and IEEE division is correctly rounded, so the result is the
;;;;     nearest double to the exact decimal value — identical to
;;;;     parsing the string, and identical for a reason rather than by
;;;;     observation.
;;;;
;;;; ══ WHEN THE DEMAND MISSES, :typed COSTS MORE ══
;;;;
;;;; The win above assumes the consumer's demand is usually RIGHT. It
;;;; is worth stating the other side, because it is larger than the
;;;; win and it is not obvious (measured on xmark4 / db10000, scanner
;;;; source, 10 reps):
;;;;
;;;;   //row/*  (20,000 of 70,000 items convert)
;;;;     :string-value  42.2 ms   61.45 MB
;;;;     :typed         57.1 ms   76.18 MB
;;;;   //text   (0 of 4,296 convert — prose)
;;;;     :string-value  65.0 ms   86.19 MB
;;;;     :typed        112.8 ms  143.74 MB
;;;;
;;;; Every miss pays for BOTH paths: the byte pass declines, then the
;;;; string is built and parsed anyway, and the parse fails. So :typed
;;;; is `:string-value plus a failed parse` for every item that is not
;;;; the demanded type.
;;;;
;;;; That is the wrong-prior cost, and it is the consumer's
;;;; declaration that is wrong — asking for xs:integer over prose is a
;;;; type error being reported slowly, not a performance defect. It is
;;;; recorded rather than optimised away on purpose: the obvious
;;;; mitigation, a cheap `this cannot possibly be numeric` pre-reject,
;;;; means re-deriving PARSE-XNUM's grammar here, and the last time a
;;;; lexical space was re-derived by hand in this codebase it produced
;;;; the lone-dot bug that two implementations shared. If that
;;;; mitigation is ever wanted, it must be built FROM the parser, not
;;;; beside it.
;;;;
;;;; SCOPE: xs:integer, xs:decimal / xs:double (as a double, matching
;;;; PARSE-XNUM), and xs:boolean. Anything else — signs, exponents,
;;;; INF/NaN, dates, durations, whitespace-padded forms — declines by
;;;; construction, because the classifier's own lexical spaces do not
;;;; admit them. Declining is cheap and always correct.

(in-package :cl-xml-vocabularies/xpath-stream)

(defconstant +exact-double+ (expt 2 53)
  "Above this an integer is not exactly representable as a double, so
   accumulate-then-divide would round twice. The decimal fast path
   declines rather than differ from the string parser in the last bit.")

(defun demand-mask (as)
  "The classifier prior for a declared type AS (a string like
   \"xs:integer\", or NIL for `no demand — infer`).

   This is the whole of the schema/demand seam: a declared type starts
   the mask at a single bit, so the same one-pass classifier that
   INFERS a type is instead VALIDATING one, and a cleared mask is a
   type error rather than an unknown. NIL starts it wide."
  (cond
    ;; NO DEMAND MEANS NUMERIC INFERENCE, NOT `anything`. The wide
    ;; +LEX-ANY+ prior was the obvious choice and it was wrong: it let
    ;; the byte path infer xs:boolean from "true" while the string
    ;; path (PARSE-XNUM) returned nothing, so the SAME demand produced
    ;; different answers depending on which source fed it — 14
    ;; violations, found by the parser oracle after both differentials
    ;; passed, because no selected element in either corpus slice
    ;; happened to contain the word `true`.
    ;;
    ;; Narrow inference is also the better semantics on its own terms:
    ;; untyped text "true" is xs:untypedAtomic in XDM, not xs:boolean,
    ;; so inferring a boolean from it would invent a rule this engine
    ;; does not otherwise have. Booleans convert only when ASKED for.
    ((null as) (logior xsd:+lex-integer+ xsd:+lex-decimal+))
    ((or (string= as "xs:integer") (string= as "integer")) xsd:+lex-integer+)
    ((or (string= as "xs:decimal") (string= as "xs:double")
         (string= as "xs:float") (string= as "decimal") (string= as "double"))
     ;; A decimal demand admits an integer lexical form too: "42" is a
     ;; perfectly good xs:decimal, and declining it would send the
     ;; commonest case down the slow path for no reason.
     (logior xsd:+lex-decimal+ xsd:+lex-integer+))
    ((or (string= as "xs:boolean") (string= as "boolean")) xsd:+lex-boolean+)
    ;; A demand this module cannot serve from bytes. Returning 0 makes
    ;; every classification decline immediately, which is exactly the
    ;; contract: unknown demand => slow path.
    (t 0)))

(defun demand-tags (as)
  "The TAG-set counterpart of DEMAND-MASK, for the stepper classifier
   (stage C, 2026-08-20) — same demand semantics, same asymmetries
   (decimal admits an integer lexical form; NIL infers numerics only,
   never boolean), stated as tags a tagged-alternation machine can be
   asked about instead of bits a bitmask classifier tests.

   Kept as a SEPARATE function from DEMAND-MASK rather than derived
   from it, because DEMAND-MASK remains CLASSIFY-LEXICAL's own prior
   (D6 of the scope brief: classify-lexical is not touched in this
   arc, and TOOLS/TYPED-DELIVERY-DIFFERENTIAL.LISP still exercises it
   for ongoing drop-in-parity tracking). The two are independent
   statements of the same demand table, and TYPED-DELIVERY-
   DIFFERENTIAL:*DEMANDS* is generated FROM this one rather than
   hand-duplicated, so there is exactly one place the demand table can
   drift from — this function."
  (cond
    ((null as) '(:integer :decimal))
    ((or (string= as "xs:integer") (string= as "integer")) '(:integer))
    ((or (string= as "xs:decimal") (string= as "xs:double")
         (string= as "xs:float") (string= as "decimal") (string= as "double"))
     '(:integer :decimal))
    ((or (string= as "xs:boolean") (string= as "boolean")) '(:true :false))
    ((or (string= as "xs:date") (string= as "date")) '(:date))
    (t '())))

(defparameter *lex-machine*
  (let ((re:*regex-backend* :thompson))
    (re:compile-tagged-alternation xsd:+lex-patterns+))
  "ONE fused machine over every verified lexical space
   (XSD:+LEX-PATTERNS+), compiled once at load time. D3 of the scope
   brief recommended a machine PER DEMAND, memoised; this is the
   simpler v1 the brief explicitly permitted deferring — five patterns
   fused is already small, filtering a handful of returned tags down
   to the admissible set (see DEMAND-TAGS) costs nothing next to the
   match itself, and per-demand compilation is exactly the kind of
   speculative optimisation this codebase defers until a measurement
   asks for it (docs/typed-delivery-stepper-scope.md's own D3 note).
   :THOMPSON explicitly, not :AUTO — tagged alternation is a Thompson-
   only capability; :AUTO's routing predicate does not know about it.")

(declaim (inline %ascii-run-p))
(defun %ascii-run-p (buffer start end)
  "T iff every byte in [START,END) is < 128 — the byte seam (D2 of
   the scope brief). Every lexical space this classifier serves is
   pure ASCII, so a single non-ASCII byte is a VERDICT, not a decoding
   problem: no character in the run could ever satisfy any pattern
   here, and the whole classification is skipped rather than merely
   declined after work. This is the fast half of the miss-cost
   collapse the brief pre-registered — most misses in real corpora are
   prose, and prose is where non-ASCII bytes concentrate."
  (declare (type fixnum start end) (optimize (speed 3) (safety 1)))
  (loop for i of-type fixnum from start below end
        always (< (aref buffer i) 128)))

(defun %classify-run (buffer start end)
  "Tags *LEX-MACHINE* assigns to BUFFER[START,END), or NIL if the run
   is empty or contains a non-ASCII byte (see %ASCII-RUN-P).

   Builds ONE short string to drive MATCH-TAGGED-ALL — the tagged-
   alternation query protocol takes a string, and these runs are
   short (numbers, dates, booleans), so this is not the full decode
   BYTES->STRING performs for the whole miss path today, and it is
   built only for RUNS THAT PASS THE BYTE SEAM, which is where most of
   the miss cost lived (see the header's //text measurement). Genuine
   zero-allocation classification — feeding the stepper directly from
   bytes without this string — is D2's stated ambition and is left for
   a numbers-driven follow-on; see the narrative for the reasoning."
  (declare (type fixnum start end))
  (when (and (> end start) (%ascii-run-p buffer start end))
    (let ((s (make-string (- end start))))
      (declare (type simple-string s))
      (loop for i of-type fixnum from start below end
            for j of-type fixnum from 0
            do (setf (schar s j) (code-char (aref buffer i))))
      (values (re:match-tagged-all *lex-machine* s) s))))

(defun %date-from-bytes (buffer start end)
  "The xs:date BUFFER[START, END) holds, read from ONE statement of its
   lexical grammar — or NIL when the range is not one. Regex-engine C7, the
   capture-to-slot pilot (docs/regex-engine-scope.md N10, P-N6).

   The pattern is XSD Part 2's dateLexicalRep with its fragments exact:

     [56] yearFrag     '-'? (([1-9] digit digit digit+) | ('0' digit digit digit))
     [57] monthFrag    ('0' [1-9]) | ('1' [0-2])
     [58] dayFrag      ('0' [1-9]) | ([12] digit) | ('3' [01])
     [63] timezoneFrag 'Z' | ('+'|'-') (('0' digit | '1' [0-3]) ':' minuteFrag | '14:00')

   — tighter than +LEX-PATTERN-DATE+'s `-?[0-9]{4,}`, which admits `01999`.
   Its capture names ARE DT::XPATH-DATE's slot names, and WITH-RANGE-CAPTURES
   checks that through the MOP when this function compiles. Each slot is
   read by accumulating digits over its byte extent — no string is built —
   and the one rule a regular grammar cannot state, the Day-of-month
   constraint (`2002-02-29` is not a date 2002 has), is applied here, as
   %PARSE-DATE-FIELDS applies it. DT:PARSE-DATE is the oracle."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer) (type fixnum start end))
  (flet ((digits (from to)
           (declare (type fixnum from to))
           (let ((n 0))
             (declare (type integer n))
             (loop for i of-type fixnum from from below to
                   do (setf n (+ (* n 10) (- (aref buffer i) 48))))
             n)))
    (re:with-range-captures ((dt::year :required) (dt::month :required) (dt::day :required)
                             dt::timezone)
        ('(:sequence
           :modeless-start-anchor
           (:named-register dt::year
            (:sequence (:greedy-repetition 0 1 #\-)
                       (:alternation (:sequence (:char-class (:range #\1 #\9)) (:greedy-repetition 3 nil :digit-class))
                                     (:sequence #\0 (:greedy-repetition 3 3 :digit-class)))))
           #\-
           (:named-register dt::month
            (:alternation (:sequence #\0 (:char-class (:range #\1 #\9)))
                          (:sequence #\1 (:char-class (:range #\0 #\2)))))
           #\-
           (:named-register dt::day
            (:alternation (:sequence #\0 (:char-class (:range #\1 #\9)))
                          (:sequence (:char-class #\1 #\2) :digit-class)
                          (:sequence #\3 (:char-class #\0 #\1))))
           (:greedy-repetition 0 1
            (:named-register dt::timezone
             (:alternation #\Z
                           (:sequence (:char-class #\+ #\-)
                                      (:alternation
                                       (:sequence (:alternation (:sequence #\0 :digit-class)
                                                                (:sequence #\1 (:char-class (:range #\0 #\3))))
                                                  #\: (:char-class (:range #\0 #\5)) :digit-class)
                                       "14:00")))))
           :modeless-end-anchor-no-newline)
         buffer start end :slots-of dt::xpath-date)
      (let* ((negative (= (aref buffer (car dt::year)) 45))
             (year (let ((magnitude (digits (if negative (1+ (car dt::year)) (car dt::year))
                                            (cdr dt::year))))
                     (if negative (- magnitude) magnitude)))
             (month (digits (car dt::month) (cdr dt::month)))
             (day (digits (car dt::day) (cdr dt::day))))
        (when (<= day (dt::%days-in-month year month))
          (dt::%make-date
           :year year :month month :day day
           :timezone (when dt::timezone
                       (let ((at (car dt::timezone)))
                         (if (= (aref buffer at) 90)   ; Z
                             0
                             (* (if (= (aref buffer at) 45) -1 1)
                                (+ (* 60 (digits (+ at 1) (+ at 3)))
                                   (digits (+ at 4) (+ at 6)))))))))))))

(defun bytes->atomic (buffer start end &optional as)
  "(values VALUE T) when the demanded type can be produced from the
   bytes directly; (values NIL NIL) when it cannot and the caller must
   decode and use the ordinary parser.

   AS is the demand. Producing NIL as a legitimate value (xs:boolean
   false) is why the second return value exists and why callers must
   test it rather than the value.

   TWO TIERS — stage D's remediation (2026-08-20), after the stage-C
   wiring FAILED its registered benchmark (see the scope doc's
   verdict). Stage C ran every classification through the tagged
   stepper machine, which measured 9x SLOWER than the bitmask it
   replaced (23.8ms/16MB vs 2.6ms/0MB over 123k real prose runs),
   because %CLASSIFY-RUN builds a string per ASCII run where
   CLASSIFY-LEXICAL reads the bytes in place. So:

     1. Any demand CLASSIFY-LEXICAL can serve (integer/decimal/
        boolean, and NIL's numeric inference) takes the ORIGINAL
        bitmask path — zero-alloc, in-place, unchanged from
        pre-stage-C.
     2. Only a demand the bitmask CANNOT serve (:date today) pays for
        the stepper machine — where the alternative is not a faster
        classifier but NO fast path at all.

   The stepper is not the wrong tool; it is the wrong FIRST tool for
   types a 50-line bitmask already classifies at memory speed. OPEN
   5's classify-lexical-retirement question now has its honest answer
   for this path: NOT retired, RE-INSTATED after measurement."
  (declare (type fixnum start end) (optimize (speed 3) (safety 1)))
  (let ((mask-prior (demand-mask as)))
    (if (plusp mask-prior)
        ;; ── Tier 1: the bitmask path, verbatim pre-stage-C ──
        (let ((mask (xsd:classify-lexical buffer start end mask-prior)))
          (declare (type fixnum mask))
          (cond
            ((zerop mask) (values nil nil))
            ;; Boolean needs NO second pass: the classifier already
            ;; separated the two literals onto their own bits, so the
            ;; answer is the bit.
            ((logtest mask xsd:+lex-true+)  (values t t))
            ((logtest mask xsd:+lex-false+) (values nil t))
            ((logtest mask xsd:+lex-integer+)
             ;; Exact for any magnitude — CL integers are unbounded and
             ;; this is the same value PARSE-XNUM produces, including
             ;; for leading-zero forms.
             (let ((n 0))
               (declare (type integer n))
               (loop for i of-type fixnum from start below end
                     do (setf n (+ (* n 10) (- (aref buffer i) 48))))
               (values n t)))
            ((logtest mask xsd:+lex-decimal+)
             (let ((n 0) (scale 1) (dot nil))
               (declare (type integer n scale))
               (loop for i of-type fixnum from start below end
                     do (let ((c (aref buffer i)))
                          (if (= c 46)
                              (setf dot t)
                              (progn (setf n (+ (* n 10) (- c 48)))
                                     (when dot (setf scale (* scale 10)))))))
               ;; The decline that keeps the invariant true. See header.
               (if (or (> n +exact-double+) (> scale +exact-double+))
                   (values nil nil)
                   (values (/ (float n 1d0) (float scale 1d0)) t))))
            (t (values nil nil))))
        ;; ── Tier 2: the stepper machine, ONLY for demands the bitmask
        ;; cannot serve ──
        (let ((admissible (demand-tags as)))
          (if (null admissible)
              (values nil nil)
              (multiple-value-bind (tags run-string)
                  (%classify-run buffer start end)
                (if (not (find-if (lambda (tag) (member tag admissible)) tags))
                    (values nil nil)
                    (cond
                      ((member :date admissible)
                       ;; Construction can still decline a lexically-
                       ;; matching string (calendar-invalid date) —
                       ;; propagates as this function's own decline,
                       ;; like the +EXACT-DOUBLE+ case above.
                       (let ((d (handler-case (dt:parse-date run-string)
                                  (error () nil))))
                         (if d (values d t) (values nil nil))))
                      (t (values nil nil))))))))))

(defun string->atomic (string &optional as)
  "The SLOW path, named so the fast one has something to be compared
   against. This is what a caller does when BYTES->ATOMIC declines,
   and what the differential checks every accepted answer against."
  (cond
    ((and as (or (string= as "xs:boolean") (string= as "boolean")))
     (cond ((string= string "true") (values t t))
           ((string= string "false") (values nil t))
           (t (values nil nil))))
    ;; xs:date, ADDED stage C (2026-08-20) — typed-delivery-stepper-
    ;; scope.md's stage-B finding: BYTES->ATOMIC could not gain a date
    ;; fast path until THIS branch existed, because the governing
    ;; invariant makes slow-path completeness a precondition of
    ;; fast-path optimisation. Before this, as="xs:date" produced no
    ;; items at all — not a slow answer, no answer.
    ;;
    ;; DT:PARSE-DATE returns NIL for a calendar-invalid date (April
    ;; 31st) but SIGNALS AN ERROR for a lexically malformed string
    ;; (missing separator, non-digit) — it was written for callers
    ;; that pre-validate the shape. STRING->ATOMIC takes arbitrary
    ;; strings, so the malformed case is caught here exactly as
    ;; READ-XPATH-DATE-OR-DATETIME in src/types/reader.lisp already
    ;; does, rather than re-deriving that contract.
    ((and as (or (string= as "xs:date") (string= as "date")))
     (let ((d (handler-case (dt:parse-date string) (error () nil))))
       (if d (values d t) (values nil nil))))
    (t (let ((n (xnum:parse-xnum string)))
         (if n (values n t) (values nil nil))))))
