;;;; migration-parse-xpath-double.lisp — pinning test for
;;;; cl-xml-vocabularies/types::parse-xpath-double.
;;;;
;;;; Unlike parse-xnum (pure contract-preserving migration), this
;;;; migration INTENTIONALLY fixes two footguns inherited from the
;;;; old read-from-string-based implementation:
;;;;
;;;;   1. CL-reader ratio acceptance:  "1/2"  → 0.5d0  (bug)
;;;;                                    "1/2"  → :NAN   (post-fix)
;;;;   2. read-from-string precision loss on "3.14"-style inputs —
;;;;      the reader defaults to single-float then coerces to
;;;;      double, so "3.14" returns 3.140000104904175d0. The strict
;;;;      lexer-based path produces the correct 3.14d0.
;;;;
;;;; The :legacy-values field pins the old (buggy) behaviour; the
;;;; :values field pins the new (correct) behaviour. Running the
;;;; test in :legacy mode against the pre-migration function passes;
;;;; running in :strict mode against the post-migration wrapper
;;;; passes. The *difference* between the two sets is the exhaustive
;;;; enumeration of what this migration actually changed.
;;;;
;;;; Return shape: a single value, not (values v t). Callers check
;;;; `(xn:nan-p result)` to detect failure — :NAN is the failure
;;;; sentinel, every other return is a usable double-float or an
;;;; infinity keyword.

(in-package #:cl-xml-vocabularies/reader-migration-test)

(defparameter *parse-xpath-double-contract*
  '(;; === Canonical successes — value preserved exactly ===
    (:input "0"          :values (0.0d0))
    (:input "42"         :values (42.0d0))
    (:input "-7"         :values (-7.0d0))
    (:input "0.0"        :values (0.0d0))
    (:input "-0.0"       :values (-0.0d0))
    ;; Exponent forms — unambiguous double syntax, no precision issue.
    (:input "1e2"        :values (100.0d0))
    (:input "1.5e3"      :values (1500.0d0))
    ;; Special values.
    (:input "NaN"        :values (:nan))
    (:input "INF"        :values (:+inf))
    (:input "+INF"       :values (:+inf))
    (:input "-INF"       :values (:-inf))

    ;; === Precision fix — legacy read-from-string → single-float ===
    ;; "3.14" gets read as 3.14 (single-float, ~7 digits), then
    ;; coerced to double — producing a 15-digit double with garbage
    ;; bits. The strict lexer path reads the lexical form directly
    ;; as a double (1.0d0 * 3.14 = 3.14d0 exactly, within double
    ;; precision).
    (:input "3.14"
     :values        (3.14d0)
     :legacy-values (3.140000104904175d0)
     :bug "read-from-string defaults to single-float, coerce loses precision")
    (:input "-3.14"
     :values        (-3.14d0)
     :legacy-values (-3.140000104904175d0))
    (:input "2.0E-4"
     :values        (2.0d-4)
     :legacy-values (1.9999999494757503d-4))
    (:input "1.5"
     :values        (1.5d0)
     :legacy-values (1.5d0)
     :legacy "happens to be exactly representable in both precisions")
    (:input ".5"
     :values        (0.5d0)
     :legacy-values (0.5d0))
    (:input "5."
     :values        (5.0d0)
     :legacy-values (5.0d0))

    ;; === Footgun fix — CL reader accepts ratios ===
    ;; "1/2" is not a valid xs:double lexical form. Legacy impl's
    ;; read-from-string yielded 1/2 (a CL ratio), then coerced to
    ;; 0.5d0 — silently producing a plausible-looking value from
    ;; garbage input. Strict path rejects and returns :NAN.
    (:input "1/2"
     :values        (:nan)
     :legacy-values (0.5d0)
     :bug "CL reader ratio footgun — read-from-string accepts `1/2`")

    ;; === Negative-zero preservation ===
    ;; "-0" legacy parses to 0.0d0 (sign lost). IEEE 754 distinguishes
    ;; +0 and -0, and the lexer has the sign information available;
    ;; preserving it is correct and costs nothing.
    (:input "-0"
     :values        (-0.0d0)
     :legacy-values (0.0d0)
     :bug "sign lost for integer-shaped -0; IEEE 754 distinguishes +0/-0")

    ;; === Whitespace — legacy handled via read-from-string ===
    ;; The strict wrapper keeps accepting surrounding whitespace by
    ;; trimming before validation; behaviour preserved.
    (:input "  3.14  "
     :values        (3.14d0)
     :legacy-values (3.140000104904175d0)
     :legacy "same precision bug as unpadded 3.14")

    ;; === Junk inputs — legacy behaviour preserved ===
    (:input ""           :values (:nan))
    (:input " "          :values (:nan))
    (:input "abc"        :values (:nan))
    (:input "1.5.3"      :values (:nan))
    (:input "1e"         :values (:nan))
    (:input ".e5"        :values (:nan))
    ;; Case-sensitive per spec — legacy also rejected.
    (:input "inf"        :values (:nan))
    (:input "nan"        :values (:nan))
    ;; xn:parse-xnum accepts "Infinity" but parse-xpath-double does
    ;; NOT (the legacy read-from-string path returned it as a CL
    ;; symbol, which then failed the numberp check → :NAN). We
    ;; preserve this boundary — the XSD-strict double should reject.
    (:input "Infinity"   :values (:nan)
                         :legacy "distinct from xn:parse-xnum which accepts")
    (:input "-Infinity"  :values (:nan))))

(defun run-parse-xpath-double-migration (&key (mode :strict))
  "Run every parse-xpath-double contract case against the current
   binding of types::parse-xpath-double. MODE selects :strict (the
   post-migration contract) or :legacy (the pre-migration contract);
   baseline runs pass in :legacy mode, migration runs pass in
   :strict."
  (let ((fn (find-symbol "PARSE-XPATH-DOUBLE" :cl-xml-vocabularies/types)))
    (run-case-set "parse-xpath-double"
                  (lambda (input) (funcall fn input))
                  *parse-xpath-double-contract*
                  :mode mode)))
