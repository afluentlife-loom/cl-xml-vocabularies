;;;; compare-table.lisp — XPath 3.1 appendix B.2, the operator
;;;; mapping table, as data.
;;;;
;;;; THE REQUISITE VARIETY OF THE COMPARISON OPERATORS. B.2 names, for
;;;; every (operand-type-pair, operator-class), the F&O function that
;;;; implements it — or names nothing, which is XPTY0004. That is the
;;;; whole specification of which comparisons EXIST; everything else
;;;; in the dispatch is how they are computed, not whether they are
;;;; defined.
;;;;
;;;; Counted: 22 eq rows + 12 order rows + the 2 untypedAtomic rules
;;;; = 36 behaviours. test/compare-matrix.lisp expands this into the
;;;; 1,444-cell truth table whose predictions Saxon arbitrated at
;;;; zero spec-wrong (docs/typing-rung-scope.md §19), and it IMPORTS
;;;; this table rather than holding a second copy — one transcription,
;;;; or two that drift, which is the naming rung's founding lesson.
;;;;
;;;; Item 24 phase 1 (branch typing-rung-item24, 2026-08-24). Phase 1
;;;; is MECHANISM ONLY: the table moves in and the dispatch consults
;;;; it, with every current answer preserved — the divergence ledger
;;;; must still read exactly 658. The buckets that make the dispatch
;;;; AGREE with the table are phases 2-6, one commit each.

(in-package #:cl-xml-vocabularies/types)

(defparameter +b2-eq+
  '((:numeric :numeric) (:string :string) (:string :anyURI) (:anyURI :anyURI)
    (:boolean :boolean) (:date :date) (:time :time) (:dateTime :dateTime)
    ;; Any two durations are eq-comparable: op:duration-equal takes
    ;; xs:duration, and yearMonth/dayTime are its subtypes. So
    ;; `P1Y eq P365D` is FALSE, not an error — comparable and unequal.
    (:duration :duration) (:duration :yearMonthDuration) (:duration :dayTimeDuration)
    (:yearMonthDuration :yearMonthDuration) (:yearMonthDuration :dayTimeDuration)
    (:dayTimeDuration :dayTimeDuration)
    (:gYear :gYear) (:gYearMonth :gYearMonth) (:gMonth :gMonth)
    (:gMonthDay :gMonthDay) (:gDay :gDay)
    (:hexBinary :hexBinary) (:base64Binary :base64Binary)
    (:QName :QName))
  "B.2's eq rows: UNORDERED family pairs for which eq/ne (and the
   general = / !=) are defined between TYPED operands.
   xs:untypedAtomic is deliberately absent — its comparability is a
   RULE (§3.7.1 / §3.7.2), not a row; see B2-EFFECTIVE-FAMILY.")

(defparameter +b2-ord+
  '((:numeric :numeric) (:string :string) (:string :anyURI) (:anyURI :anyURI)
    (:boolean :boolean) (:date :date) (:time :time) (:dateTime :dateTime)
    ;; The two SPECIFIC durations are ordered; xs:duration itself is
    ;; NOT (P1Y and P30D have no defined order), and neither are the
    ;; g-family or QName.
    (:yearMonthDuration :yearMonthDuration) (:dayTimeDuration :dayTimeDuration)
    ;; New in XPath 3.1 / F&O 3.1: op:hexBinary-less-than and
    ;; op:base64Binary-less-than. This engine does not implement them
    ;; yet — 8 declared cells, item 25.
    (:hexBinary :hexBinary) (:base64Binary :base64Binary))
  "B.2's order rows: family pairs for which lt/le/gt/ge (and < <= > >=)
   are defined.")

(defparameter +b2-40-additions+
  '((:eq (:hexBinary :base64Binary))
    (:ord (:duration :duration) (:duration :yearMonthDuration) (:duration :dayTimeDuration)
          (:yearMonthDuration :dayTimeDuration) (:hexBinary :base64Binary)))
  "The rows XPath / F&O 4.0 ADD to the tables above, consulted only when
   B2-DEFINED-P is asked for the 4.0 language version (afl-fl C5,
   2026-10-12). spec:fn-40#comp.duration “Comparing durations”: `all xs:duration values
   are mutually comparable: comparison operations are no longer restricted
   to the two subtypes' — months the primary key, seconds the secondary;
   XPath 4.0's value-comparison summary: `In 4.0, xs:hexBinary and
   xs:base64Binary values are mutually comparable: they are equal if they
   represent the same sequence of octets'. The 3.1 tables, and the matrix
   test/compare-matrix.lisp builds from them, are untouched.")

(defparameter +b2-families+
  '(:numeric :string :anyURI :boolean :date :time :dateTime
    :yearMonthDuration :dayTimeDuration :duration
    :gYear :gYearMonth :gMonth :gMonthDay :gDay
    :hexBinary :base64Binary :QName :untypedAtomic)
  "Every atomic family the comparison operators distinguish. Coarser
   than the type keywords on purpose: xs:int and xs:double are one
   family here because B.2 gives them one row.")

(defun b2-family (type-keyword)
  "The B.2 family of a dynamic type KEYWORD, or NIL when the keyword
   names nothing the comparison table covers."
  (cond
    ((null type-keyword) nil)
    ((xpath-subtype-p type-keyword :numeric) :numeric)
    ((eq type-keyword :untypedAtomic) :untypedAtomic)
    ((eq type-keyword :anyURI) :anyURI)
    ;; The string family: xs:string and its restrictions (NCName,
    ;; language, token …) all compare as strings. anyURI is tested
    ;; FIRST because B.2 gives it its own rows.
    ((xpath-subtype-p type-keyword :string) :string)
    ((eq type-keyword :boolean) :boolean)
    ((eq type-keyword :date) :date)
    ((eq type-keyword :time) :time)
    ((eq type-keyword :dateTime) :dateTime)
    ((eq type-keyword :yearMonthDuration) :yearMonthDuration)
    ((eq type-keyword :dayTimeDuration) :dayTimeDuration)
    ((eq type-keyword :duration) :duration)
    ((member type-keyword '(:gYear :gYearMonth :gMonth :gMonthDay :gDay
                            :hexBinary :base64Binary :QName))
     type-keyword)
    (t nil)))

(defun b2-effective-family (family partner kind)
  "FAMILY as the comparison rules see it against PARTNER, under KIND
   (:value or :general). Only xs:untypedAtomic moves:

     VALUE   (§3.7.1 step 2) — cast to xs:string, unconditionally.
     GENERAL (§3.7.2)        — numeric partner: cast to xs:double;
                               string/anyURI/untypedAtomic partner:
                               xs:string; otherwise the PARTNER'S own
                               type.

   Conflating these two rules is the defect item 19 found built into
   the dispatch, so they are one function with KIND as a parameter
   rather than two paths that can drift apart."
  (if (not (eq family :untypedAtomic))
      family
      (ecase kind
        (:value :string)
        (:general
         (case partner
           (:numeric :numeric)
           ((:string :anyURI :untypedAtomic) :string)
           (t partner))))))

(defun %b2-defined-p-by-search (op-class family-a family-b version)
  "B2-DEFINED-P's answer read off the tables by search: the DEFINITION.
   B2-DEFINED-P reads the matrix %B2-MATRIX builds from this function,
   and falls back to it for a family outside +B2-FAMILIES+, so the two
   cannot disagree. Called per comparison before 2026-12-15, it was
   6.8% of the CPU of a QT3 slice (two conses and up to four MEMBER
   :TEST EQUAL scans per pair): a fact about two families and a
   language version, re-derived for every pair of values."
  (flet ((in (table)
           (or (member (list family-a family-b) table :test #'equal)
               (member (list family-b family-a) table :test #'equal))))
    (let ((table (ecase op-class (:eq +b2-eq+) (:ord +b2-ord+))))
      (and family-a family-b
           (or (in table)
               (and (eq version :4.0)
                    (or (in (cdr (assoc :ord +b2-40-additions+)))
                        (and (eq op-class :eq)
                             (in (cdr (assoc :eq +b2-40-additions+)))))))
           t))))

(defvar *b2-matrix* nil
  "B2-DEFINED-P's answers for every (class, version, family, family) over
   +B2-FAMILIES+, built once by %BUILD-B2-MATRIX: a SIMPLE-VECTOR of the
   four tables it was built from and the bits. %B2-MATRIX rebuilds it
   when any of those tables is no longer the object it was built from (a
   reload of this file), so it can never answer from a stale table.")

(declaim (inline %b2-matrix-index %b2-matrix))

(defun %b2-matrix-index (class-bit v4 ia ib n)
  "The bit for (CLASS-BIT 0 eq / 1 ord, V4 true under 4.0, family index
   IA, family index IB) in a matrix over N families. Inline (declaimed
   above): it is on every general comparison."
  (declare (type (integer 0 1) class-bit) (type (integer 0 1024) ia ib n))
  (+ (* (+ (* 2 class-bit) (if v4 1 0)) n n) (* ia n) ib))

(defun %build-b2-matrix ()
  "The matrix *B2-MATRIX* holds, every bit asked of %B2-DEFINED-P-BY-SEARCH:
   plane 0 eq 3.1, 1 eq 4.0, 2 ord 3.1, 3 ord 4.0. Slot 5 is the family
   count, so a reader never walks +B2-FAMILIES+ for it."
  (let* ((n (length +b2-families+))
         (bits (make-array (* 4 n n) :element-type 'bit :initial-element 0)))
    (dotimes (i (length bits))
      (multiple-value-bind (plane cell) (floor i (* n n))
        (multiple-value-bind (ia ib) (floor cell n)
          (when (%b2-defined-p-by-search (if (< plane 2) :eq :ord)
                                         (nth ia +b2-families+) (nth ib +b2-families+)
                                         (and (oddp plane) :4.0))
            (setf (sbit bits i) 1)))))
    (vector +b2-eq+ +b2-ord+ +b2-40-additions+ +b2-families+ bits n)))

(defun %b2-matrix ()
  "*B2-MATRIX* (tables, bits in slot 4, family count in slot 5), built on
   first use and again whenever a table it was built from has been
   replaced. Inline (declaimed above)."
  (let ((m *b2-matrix*))
    (if (and m (eq (svref m 0) +b2-eq+) (eq (svref m 1) +b2-ord+)
             (eq (svref m 2) +b2-40-additions+) (eq (svref m 3) +b2-families+))
        m
        (setf *b2-matrix* (%build-b2-matrix)))))

(defun b2-defined-p (op-class family-a family-b &optional version)
  "T iff B.2 defines OP-CLASS (:eq or :ord) between FAMILY-A and
   FAMILY-B. The families must already be EFFECTIVE (untypedAtomic
   resolved) — this function reads the table and nothing else. VERSION
   :4.0 also reads +B2-40-ADDITIONS+ (an ORDER row is an eq row too, as
   +B2-ORD+ ⊆ +B2-EQ+ holds for the 3.1 tables); any other VERSION, and
   the default, is the 3.1 table alone (afl-fl C5, 2026-10-12).

   The answer is a fact about two families and a version, not about the
   values compared, so it is read from a matrix built once from the
   tables (%B2-MATRIX) by their definition, %B2-DEFINED-P-BY-SEARCH; a
   family outside +B2-FAMILIES+ is asked of the definition directly."
  ;; The family index by an open-coded EQ walk of the list the matrix was
  ;; built over (POSITION with :TEST is a generic call, and on the
  ;; commonest pair, numeric against numeric, it cost more than the old
  ;; search's first-row hit: perf-ratchet xslt-vars +3.1% in instructions).
  (let ((class-bit (ecase op-class (:eq 0) (:ord 1))))
    (when (and family-a family-b)
      (let* ((m (%b2-matrix))
             (families (svref m 3))
             (ia (loop for f in families for i of-type fixnum from 0
                       when (eq f family-a) return i))
             (ib (loop for f in families for i of-type fixnum from 0
                       when (eq f family-b) return i)))
        (if (and ia ib)
            (= 1 (sbit (the simple-bit-vector (svref m 4))
                       (%b2-matrix-index class-bit (eq version :4.0) ia ib
                                         (the (integer 0 1024) (svref m 5)))))
            (%b2-defined-p-by-search op-class family-a family-b version))))))

(defun b2-op-class (op)
  "The B.2 row class of a comparison operator keyword."
  (ecase op
    ((:eq :ne) :eq)
    ((:lt :le :gt :ge) :ord)))

;;; ===================================================================
;;; THE COMPOSITION ALGEBRA — declared vs. natural domains, and the leak
;;; ===================================================================
;;;
;;; Twelve comparison operators, but only TWO primitives: value-eq
;;; (domain +B2-EQ+) and value-lt (domain +B2-ORD+). Every other
;;; operator is a COMPOSITION of those two under NOT, SWAP, and OR:
;;; ne=not(eq), gt=lt(swap), le=eq-OR-lt, ge=eq-OR-lt(swap). (The
;;; general/value split is a separate, prior composition — the
;;; untypedAtomic effective-family resolution in B2-EFFECTIVE-FAMILY —
;;; applied uniformly to all six of these, not modelled again here.)
;;;
;;; A composition's NATURAL domain is DERIVED structurally: NOT and
;;; SWAP preserve their operand's domain; OR unions its operands'.
;;; B.2 also DECLARES a domain for each operator directly (eq/ne share
;;; +B2-EQ+; lt/le/gt/ge all share +B2-ORD+ — B2-DECLARED-DOMAIN below
;;; is exactly what B2-OP-CLASS + B2-DEFINED-P already implement,
;;; named here as a first-class quantity rather than left implicit).
;;;
;;; Where natural exceeds declared, the composed IMPLEMENTATION would
;;; accept a pair the SPEC refuses — unless something guards it. That
;;; difference is the LEAK: B2-LEAK computes it structurally, and it
;;; is a PROOF OBLIGATION, not a suggestion. For le/ge, natural =
;;; +B2-EQ+ ∪ +B2-ORD+ = +B2-EQ+ (since +B2-ORD+ ⊆ +B2-EQ+ pairwise
;;; here), declared = +B2-ORD+, and the leak is exactly the ten pairs
;;; where B.2 defines eq but not order: the four duration pairs
;;; test/compare-matrix.lisp's review of item 24 bucket 2 (2026-08-24)
;;; found LIVE — `xs:duration('P1Y') le xs:duration('P1Y')` answered
;;; TRUE while every verification the bucket ran stayed green, because
;;; the matrix compared a lo value against a hi one and could never
;;; take the equality arm — plus five g-family self-pairs and QName,
;;; already guarded by the dispatch's special-eq block.
;;;
;;; This is the algebra David proposed the same day: a flat operator
;;; set where a subset are compositions of the rest generates a
;;; closed, provable function set — PROVIDED each composed operator
;;; also carries a DECLARED domain to prove the composition against.
;;; Without one you can still generate le; you just generate it with
;;; the wrong domain and have no way to notice, which is what
;;; happened. See docs/typing-rung-scope.md §20 review-of-bucket-2.

(defparameter +b2-op-composition+
  '((:eq . :primitive)
    (:ne . (:not :eq))
    (:lt . :primitive)
    (:gt . (:swap :lt))
    (:le . (:or :eq :lt))
    (:ge . (:or :eq (:swap :lt))))
  "Each of the six comparison operators' composition from the two
   primitives (:EQ domain +B2-EQ+, :LT domain +B2-ORD+) under :NOT,
   :SWAP (both domain-preserving) and :OR (domain-unioning).")

(defun b2-declared-domain (op)
  "The domain B.2 ASSIGNS to OP directly — eq/ne share the eq table,
   lt/le/gt/ge all share the ord table. Equivalent to what
   B2-OP-CLASS + B2-DEFINED-P already check per pair; this returns
   the table itself, for use by B2-LEAK."
  (ecase op
    ((:eq :ne) +b2-eq+)
    ((:lt :le :gt :ge) +b2-ord+)))

(defun b2-canonical-pair (pair)
  "PAIR with its two families in a fixed order. B.2's rows are
   UNORDERED pairs, and B2-DEFINED-P honours that by testing both
   spellings — so the tables are free to write (:anyURI :string) or
   (:string :anyURI) interchangeably, and both are correct input.
   The SET operations below are not so forgiving: raw EQUAL treats
   the two spellings as different elements, so an un-normalised
   SET-DIFFERENCE reports a pair present in both tables as a leak.

   Measured (review of the algebra build, 2026-08-24): flipping the
   single ord row (:string :anyURI) to (:anyURI :string) — legal per
   B2-DEFINED-P's own contract, which still answered T — pushed
   B2-LEAK from 10 to 11 with (STRING ANYURI) as a FALSE POSITIVE:
   a demand to guard a pair the spec defines. Guard 29 would then
   have failed for want of a confirming cell, a symptom two files
   away from its cause. Two functions reading one table under
   different assumptions about orientation is the defect; this is
   the single normalisation both now share."
  (sort (copy-list pair) #'string< :key #'symbol-name))

(defun b2-canonical-domain (domain)
  "DOMAIN with every pair canonicalised — the form the set
   operations in B2-NATURAL-DOMAIN and B2-LEAK require."
  (mapcar #'b2-canonical-pair domain))

(defun b2-natural-domain (op)
  "The domain OP's COMPOSITION structurally implies, derived from
   +B2-OP-COMPOSITION+. For a :PRIMITIVE op this equals its declared
   domain — a primitive has no composition to leak from."
  (labels ((domain-of (form)
             (cond
               ((eq form :eq) (b2-canonical-domain +b2-eq+))
               ((eq form :lt) (b2-canonical-domain +b2-ord+))
               ((and (consp form) (eq (car form) :not)) (domain-of (second form)))
               ((and (consp form) (eq (car form) :swap)) (domain-of (second form)))
               ((and (consp form) (eq (car form) :or))
                (union (domain-of (second form)) (domain-of (third form)) :test #'equal))
               (t (error "B2-NATURAL-DOMAIN: malformed composition form ~S" form)))))
    (let ((comp (cdr (assoc op +b2-op-composition+))))
      (if (eq comp :primitive)
          (b2-canonical-domain (b2-declared-domain op))
          (domain-of comp)))))

(defun b2-leak (op)
  "The MUST-BE-GUARDED set for OP: pairs in its natural domain but
   not its declared one. Every pair here needs an explicit refusal
   somewhere in the dispatch — none may reach the composed
   implementation unchecked. Empty for a :PRIMITIVE op and for any
   composition whose natural domain does not exceed its declared one
   (ne and gt, here — NOT and SWAP alone never grow past their
   primitive's own domain)."
  (set-difference (b2-natural-domain op)
                  (b2-canonical-domain (b2-declared-domain op))
                  :test #'equal))

(defun b2-leaky-operators ()
  "Every operator whose leak is non-empty, DERIVED from
   +B2-OP-COMPOSITION+ rather than enumerated. The first consumer
   (CHECK-LEAK-COVERAGE in test/compare-matrix.lisp) initially
   hardcoded '(:le :ge) — correct today, but the same defect shape
   the Opus review found in that very function one level down: a
   scope the docstring implies is derived while the code merely
   lists it. If a composition is ever edited so a different operator
   leaks, an enumerated list goes stale silently; this one cannot."
  (remove-if (lambda (op) (null (b2-leak op)))
             (mapcar #'car +b2-op-composition+)))

(defun b2-starvation (op)
  "The leak's DUAL, and the second half of the proof obligation
   (Fable review of the algebra, 2026-08-24). B2-LEAK asks where the
   composed implementation would accept MORE than B.2 declares. This
   asks where it would deliver LESS: pairs B.2 DECLARES for OP that
   some unconditionally-evaluated component cannot handle.

   Concretely: le is (or (xpath-equal-p a b) (xpath-less-p a b)),
   and the eq arm runs FIRST, unconditionally. A pair declared
   ordered but absent from +B2-EQ+ would signal NO-APPLICABLE-METHOD
   in that arm — XPTY0004 on a comparison the spec DEFINES. Today
   +B2-ORD+ is pairwise a subset of +B2-EQ+, so the answer is NIL
   for every operator — but that subset relation is load-bearing and
   was previously an unchecked accident of the tables' content. A
   future row ordering a type without equating it (or a transcription
   slip doing the same) breaks conformance in the quiet direction:
   nothing over-accepts, tests that probe only leak pairs stay green,
   and a defined comparison errors.

   Returns canonicalised pairs; NIL when the composition starves
   nothing (primitives and NOT/SWAP compositions cannot starve —
   their single component's domain IS the declared domain)."
  (let ((comp (cdr (assoc op +b2-op-composition+))))
    (if (or (eq comp :primitive)
            (not (and (consp comp) (eq (car comp) :or))))
        '()
        ;; For (:or f g): f evaluates unconditionally, and g evaluates
        ;; whenever f answers false — so every DECLARED pair must lie
        ;; in BOTH components' domains.
        (labels ((domain-of (form)
                   (cond
                     ((eq form :eq) (b2-canonical-domain +b2-eq+))
                     ((eq form :lt) (b2-canonical-domain +b2-ord+))
                     ((and (consp form) (member (car form) '(:not :swap)))
                      (domain-of (second form)))
                     (t (error "B2-STARVATION: malformed component ~S" form)))))
          (let ((declared (b2-canonical-domain (b2-declared-domain op))))
            (remove-duplicates
             (append (set-difference declared (domain-of (second comp)) :test #'equal)
                     (set-difference declared (domain-of (third comp)) :test #'equal))
             :test #'equal))))))

(defun b2-requisite-variety ()
  "(values RULES EQ-ROWS ORD-ROWS) — the precise requisite-variety
   count of the comparison dispatch: every distinct behaviour a
   minimal conformant implementation must encode. This is the number
   XPATH-VALUE-COMPARE's cyclomatic complexity is answerable to
   (docs/typing-rung-scope.md §18-§19)."
  (values (+ (length +b2-eq+) (length +b2-ord+) 2)
          (length +b2-eq+)
          (length +b2-ord+)))
