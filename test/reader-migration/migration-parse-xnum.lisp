;;;; migration-parse-xnum.lisp — pinning test for xn:parse-xnum.
;;;;
;;;; Captures the PRE-migration contract of `cl-xml-vocabularies/xnum:
;;;; parse-xnum` as explicit (input → values) assertions. Every case
;;;; here was probed from the current implementation on 2026-04-17
;;;; before any wrapper was introduced. The cases exist to:
;;;;
;;;;   1. prove the migration preserves every observable behaviour;
;;;;   2. lock in the known legacy extensions (`"Infinity"`,
;;;;      `"-Infinity"`) that spec-correct xs:double rejects;
;;;;   3. serve as a permanent regression guard if anyone later
;;;;      refactors either the wrapper or the underlying reader.
;;;;
;;;; Return shape: (values result success-p). On success result is
;;;; an integer / double-float / :+inf / :-inf / :nan; success-p is
;;;; T. On failure both are NIL — NOT (values nil condition) — so
;;;; legacy callers' `(when (parse-xnum s) …)` idiom stays correct.

(in-package #:cl-xml-vocabularies/reader-migration-test)

(defparameter *parse-xnum-contract*
  '(;; === Canonical successes ===
    ;; Integer-shaped inputs return CL integers, not doubles.
    (:input "0"          :values (0 t))
    (:input "42"         :values (42 t))
    (:input "-7"         :values (-7 t))
    (:input "+9"         :values (9 t))
    ;; Decimal-shaped inputs return CL doubles.
    (:input "3.14"       :values (3.14d0 t))
    (:input "-3.14"      :values (-3.14d0 t))
    (:input ".5"         :values (0.5d0 t))
    (:input "5."         :values (5.0d0 t))
    ;; Exponent forms return doubles.
    (:input "1e2"        :values (100.0d0 t))
    (:input "2.0E-4"     :values (2.0d-4 t))
    (:input "-1.5e-3"    :values (-0.0015d0 t))
    ;; Special values return keywords.
    (:input "INF"        :values (:+inf t))
    (:input "+INF"       :values (:+inf t))
    (:input "-INF"       :values (:-inf t))
    (:input "NaN"        :values (:nan t))
    ;; === The Java-style spellings (NOT in XS Part 2 §3.3.5) ===
    ;; `Infinity` / `-Infinity` were accepted here as a legacy extension,
    ;; marked :legacy in advance of the day it was decided. Decided
    ;; 2026-09-24: no caller wanted it (SPARQL's two narrowed it away by
    ;; hand), and SaxonJ-HE 13.0 answers FORG0001 / NaN wherever the
    ;; alias made this engine answer INF. Rejected, as xs:double does.
    ;; %PARSE-XNUM-LEGACY, kept for differential runs, still accepts.
    (:input "Infinity"   :values (nil nil))
    (:input "-Infinity"  :values (nil nil))
    ;; === Whitespace tolerance ===
    ;; XS §3 allows surrounding whitespace; parse-xnum strips it and
    ;; preserves the inner value's type (integer-shaped stays integer).
    (:input "  5  "      :values (5 t))
    ;; === Failure — always (values nil nil), never a condition ===
    (:input ""           :values (nil nil))
    (:input "abc"        :values (nil nil))
    (:input "."          :values (nil nil))
    (:input "1/2"        :values (nil nil)
                         :bug "previously the CL reader would accept as 1/2")
    ;; Case-sensitive per spec.
    (:input "inf"        :values (nil nil))
    (:input "nan"        :values (nil nil))))

(defun run-parse-xnum-migration ()
  "Run every parse-xnum contract case against the current binding
   of xn:parse-xnum (whichever implementation is loaded). Returns
   (values pass fail).

   Called both BEFORE migration (proves baseline) and AFTER migration
   (proves wrapper preserves contract). The case list doesn't change
   between the two runs — only the function being tested does."
  (run-case-set "parse-xnum"
                (lambda (input) (xn:parse-xnum input))
                *parse-xnum-contract*))
