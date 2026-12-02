;;;; migration-narrow-integer-constructors.lisp — pinning test for
;;;; the narrow integer xs: constructor functions.
;;;;
;;;; Migration target: src/eval/eval.lisp `apply-xs-constructor`
;;;; lines ~605-616, the dispatch arm covering xs:int, xs:short,
;;;; xs:byte, xs:long, the four unsigned variants, and the four
;;;; integer-with-sign-constraint variants (positiveInteger,
;;;; nonNegativeInteger, nonPositiveInteger, negativeInteger).
;;;;
;;;; Pre-migration contract (observed 2026-04-27 against current
;;;; eval.lisp HEAD): every input round-trips through val-to-number
;;;; → cl:round and gets wrapped in a typed-value with the keyword
;;;; tag matching the constructor name. NO RANGE CHECK is performed.
;;;; xs:byte(1000) silently produces #<xs:BYTE 1000>; xs:positive-
;;;; Integer(-5) silently produces #<xs:POSITIVEINTEGER -5>; etc.
;;;;
;;;; Post-migration contract: each constructor consults the matching
;;;; xsd-atomic-type's compiled validators (via xsd:validate-against-
;;;; type) AFTER rounding. Out-of-range values raise FORG0001 (caught
;;;; here as :error), in-range values are returned unchanged.
;;;;
;;;; Cases divided into three groups:
;;;;
;;;;   A. PRESERVED — :legacy-values match :values; behaviour is
;;;;      already correct. Migration must not regress these.
;;;;   B. CHANGES — :legacy-values capture the current bug,
;;;;      :values capture the spec-correct post-migration behaviour.
;;;;      The diff between the two columns IS the migration's
;;;;      intentional contract change.
;;;;   C. INVARIANTS — meta-properties (rounding, type-tag identity,
;;;;      string-input handling) that the migration must preserve.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *narrow-integer-constructor-contract*
  '(;; ============================================================
    ;; A. PRESERVED — in-range values, behaviour stays the same.
    ;; ============================================================
    ;; xs:int — 32-bit signed [-2147483648, 2147483647]
    (:input ("int" 0)             :values (:ok :int 0))
    (:input ("int" 42)            :values (:ok :int 42))
    (:input ("int" -42)           :values (:ok :int -42))
    (:input ("int" 2147483647)    :values (:ok :int 2147483647))
    (:input ("int" -2147483648)   :values (:ok :int -2147483648))
    ;; xs:short — 16-bit signed [-32768, 32767]
    (:input ("short" 0)           :values (:ok :short 0))
    (:input ("short" 100)         :values (:ok :short 100))
    (:input ("short" 32767)       :values (:ok :short 32767))
    (:input ("short" -32768)      :values (:ok :short -32768))
    ;; xs:byte — 8-bit signed [-128, 127]
    (:input ("byte" 0)            :values (:ok :byte 0))
    (:input ("byte" 100)          :values (:ok :byte 100))
    (:input ("byte" 127)          :values (:ok :byte 127))
    (:input ("byte" -128)         :values (:ok :byte -128))
    ;; xs:unsignedByte — [0, 255]
    (:input ("unsignedByte" 0)    :values (:ok :unsignedbyte 0))
    (:input ("unsignedByte" 255)  :values (:ok :unsignedbyte 255))
    ;; xs:positiveInteger — [1, ∞)
    (:input ("positiveInteger" 1)
     :values (:ok :positiveinteger 1))
    (:input ("positiveInteger" 999999999999)
     :values (:ok :positiveinteger 999999999999))
    ;; xs:nonNegativeInteger — [0, ∞)
    (:input ("nonNegativeInteger" 0)
     :values (:ok :nonnegativeinteger 0))
    (:input ("nonNegativeInteger" 42)
     :values (:ok :nonnegativeinteger 42))
    ;; xs:negativeInteger — (-∞, -1]
    (:input ("negativeInteger" -1)
     :values (:ok :negativeinteger -1))

    ;; ============================================================
    ;; B. CHANGES — out-of-range values currently silently pass.
    ;;    Post-migration these must raise FORG0001 (= :error here).
    ;; ============================================================
    ;; xs:int overflow
    (:input ("int" 9999999999)
     :values        (:error nil nil)
     :legacy-values (:ok :int 9999999999)
     :bug "out-of-range silently passes; spec requires FORG0001")
    (:input ("int" -9999999999)
     :values        (:error nil nil)
     :legacy-values (:ok :int -9999999999)
     :bug "out-of-range silently passes")
    ;; xs:short overflow
    (:input ("short" 100000)
     :values        (:error nil nil)
     :legacy-values (:ok :short 100000)
     :bug "out-of-range silently passes")
    (:input ("short" -100000)
     :values        (:error nil nil)
     :legacy-values (:ok :short -100000)
     :bug "out-of-range silently passes")
    (:input ("short" 32768)        ; one past max
     :values        (:error nil nil)
     :legacy-values (:ok :short 32768)
     :bug "off-by-one boundary; spec excludes")
    ;; xs:byte overflow
    (:input ("byte" 1000)
     :values        (:error nil nil)
     :legacy-values (:ok :byte 1000)
     :bug "out-of-range silently passes")
    (:input ("byte" 128)           ; one past max
     :values        (:error nil nil)
     :legacy-values (:ok :byte 128)
     :bug "off-by-one boundary; spec excludes")
    (:input ("byte" -129)          ; one past min
     :values        (:error nil nil)
     :legacy-values (:ok :byte -129)
     :bug "off-by-one boundary; spec excludes")
    ;; xs:unsignedByte sign / overflow
    (:input ("unsignedByte" 256)
     :values        (:error nil nil)
     :legacy-values (:ok :unsignedbyte 256)
     :bug "off-by-one max; spec excludes")
    (:input ("unsignedByte" -1)
     :values        (:error nil nil)
     :legacy-values (:ok :unsignedbyte -1)
     :bug "negative passed to unsigned type")
    ;; xs:positiveInteger — must be ≥ 1
    (:input ("positiveInteger" 0)
     :values        (:error nil nil)
     :legacy-values (:ok :positiveinteger 0)
     :bug "zero accepted by positiveInteger")
    (:input ("positiveInteger" -5)
     :values        (:error nil nil)
     :legacy-values (:ok :positiveinteger -5)
     :bug "negative accepted by positiveInteger")
    ;; xs:nonNegativeInteger — must be ≥ 0
    (:input ("nonNegativeInteger" -1)
     :values        (:error nil nil)
     :legacy-values (:ok :nonnegativeinteger -1)
     :bug "negative accepted by nonNegativeInteger")
    ;; xs:negativeInteger — must be ≤ -1
    (:input ("negativeInteger" 0)
     :values        (:error nil nil)
     :legacy-values (:ok :negativeinteger 0)
     :bug "zero accepted by negativeInteger")
    (:input ("negativeInteger" 5)
     :values        (:error nil nil)
     :legacy-values (:ok :negativeinteger 5)
     :bug "positive accepted by negativeInteger")

    ;; String inputs that overflow — current behaviour parses to
    ;; integer then wraps unchecked; post-migration the integer is
    ;; range-validated identically to numeric inputs.
    (:input ("int" "9999999999")
     :values        (:error nil nil)
     :legacy-values (:ok :int 9999999999)
     :bug "string-shaped overflow silently passes")
    (:input ("byte" "1000")
     :values        (:error nil nil)
     :legacy-values (:ok :byte 1000)
     :bug "string-shaped overflow silently passes")

    ;; ============================================================
    ;; C. INVARIANTS — properties the migration must preserve.
    ;; ============================================================
    ;; CORRECTED 2026-08-08 (gap 46). This block previously pinned
    ;; ROUNDING as an invariant to preserve — (:int 4.7) => 5. That
    ;; was never spec-correct: F&O 19.1.2 says casting a numeric to
    ;; xs:integer DISCARDS the fractional part, i.e. truncates toward
    ;; zero, and QT3 CastAs240 asserts xs:decimal("5.5432") cast as
    ;; xs:integer is 5, not 6. The migration captured the behaviour
    ;; the engine happened to have and labelled it an invariant; a
    ;; pin records what IS, and only a spec citation makes it what
    ;; OUGHT to be. Truncation is now the pinned contract.
    (:input ("int" 4.7)           :values (:ok :int 4))
    (:input ("int" -4.7)          :values (:ok :int -4))
    (:input ("byte" 2.7)          :values (:ok :byte 2))
    ;; With truncation there is no rounding-out-of-range case left:
    ;; 127.6 truncates to 127, which is IN byte range, so this row
    ;; now asserts success. The old :error expectation existed only
    ;; because rounding lifted the value to 128.
    (:input ("byte" 127.6)        :values (:ok :byte 127))
    ;; String inputs in range are accepted with type tag matching
    ;; the constructor — preserved across migration.
    (:input ("int" "42")          :values (:ok :int 42))
    (:input ("short" "100")       :values (:ok :short 100))))

(defun run-narrow-integer-constructor-migration (&key (mode :strict))
  "Run the pinning case set against
   cl-xml-vocabularies/eval::apply-xs-constructor in MODE.

   MODE is :strict (default — post-migration contract; FAILS until
   migration ships) or :legacy (pre-migration contract; should pass
   GREEN against the current HEAD)."
  (run-case-set "narrow-integer-constructors"
                #'probe-xs-constructor
                *narrow-integer-constructor-contract*
                :mode mode))
